/*
 * A builder's start, and the start of another program, on a Linux kernel
 * that refuses close_range, as one before Linux 5.9 or a container's
 * filter does, so that the child which starts the program finds the
 * descriptors to close by reading /proc/self/fd.  The test's own child
 * refuses itself the call, holds more descriptors than one read of that
 * directory names, numbered past its soft limit on open files, and starts
 * ls on /dev/fd, as a builder or as another program.  The refusal is also
 * what the count of a child's closes (close_calls.c) puts on.
 */

/* glibc declares syscall only past strict C99. */
#define _GNU_SOURCE

#include <errno.h>

#if defined(__linux__)

#include <fcntl.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <stddef.h>
#include <sys/prctl.h>
#include <sys/resource.h>
#include <sys/syscall.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include "nn_buildusers.h"
#include "nn_filter.h"
#include "nn_process.h"

/* close_range is newer than some kernel headers, and has one number on
 * every architecture. */
#define CLOSE_RANGE 436

/* The first descriptor the child holds, to which its soft limit is
 * lowered, and how many it holds from there up: more than one read of the
 * descriptor directory names. */
#define FIRST_HELD 1024
#define HELD_COUNT 300

/* How the test's child ends: ls has listed, there is nothing to test, or
 * a step failed. */
#define CHILD_LISTED 0
#define CHILD_UNTESTABLE 2
#define CHILD_FAILED 1

/* Answer ENOSYS to close_range, as a kernel without it does, and let every
 * other call through. */
static const struct sock_filter refuse_close_range[] = {LOAD(CALL_NUMBER), IF_EQUAL(CLOSE_RANGE, 0, 1),
                                                        REFUSE(ENOSYS), ANSWER(SECCOMP_RET_ALLOW)};

/* How the test's child starts ls: as a builder (nn_buildusers.c), or as
 * another program (nn_process.c). */
enum start_kind { START_BUILDER, START_PROGRAM };

/* Put on the calling process, for the rest of its life, a filter that
 * answers close_range with ENOSYS, and check that the call is refused.
 * Answers 1 once it is, 0 where the kernel takes no filter, and -1 where
 * the call is still answered otherwise.  For a child forked from the
 * threaded runtime: it makes only async-signal-safe calls. */
int nova_test_refuse_close_range(void)
{
    /* The kernel copies the program and writes nothing to it, though the
     * field that names it is not const. */
    const struct sock_fprog program = {sizeof refuse_close_range / sizeof refuse_close_range[0],
                                       (struct sock_filter *)refuse_close_range};
    if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) < 0 || prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &program, 0, 0) < 0)
        return 0;
    return syscall(CLOSE_RANGE, ~0U, ~0U, 0U) < 0 && errno == ENOSYS ? 1 : -1;
}

/* The test's child: refuse close_range, hold the descriptors, start ls as
 * KIND says, writing to LISTING_PATH, and end as CHILD_LISTED once it has
 * listed.  It is forked from the threaded runtime, so it takes no lock
 * another thread may have held at the fork but the allocator's, which the
 * start of another program takes to allocate the shell's arguments:
 * glibc's fork holds the allocator's locks across the fork and makes them
 * anew in the child, so the child of a threaded process may allocate. */
static void list_without_close_range(const char *listing_path, enum start_kind kind)
{
    static char name[] = "ls";
    static char directory[] = "/dev/fd/";
    char *arguments[] = {name, directory, NULL};
    char *environment[] = {NULL};
    struct rlimit limit;
    int null_fd;
    int output;
    int i;
    int started;
    int step;
    const char *failed;
    int status;

    if (getrlimit(RLIMIT_NOFILE, &limit) < 0
        || (limit.rlim_max != RLIM_INFINITY && limit.rlim_max < (rlim_t)(FIRST_HELD + HELD_COUNT)))
        _exit(CHILD_UNTESTABLE);
    switch (nova_test_refuse_close_range()) {
    case 1: break;
    case 0: _exit(CHILD_UNTESTABLE);
    default: _exit(CHILD_FAILED);
    }

    output = open(listing_path, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
    null_fd = open("/dev/null", O_RDONLY);
    if (output < 0 || null_fd < 0)
        _exit(CHILD_FAILED);
    limit.rlim_cur = (rlim_t)(FIRST_HELD + HELD_COUNT);
    if (setrlimit(RLIMIT_NOFILE, &limit) < 0)
        _exit(CHILD_FAILED);
    for (i = 0; i < HELD_COUNT; i++)
        if (dup2(null_fd, FIRST_HELD + i) < 0)
            _exit(CHILD_FAILED);
    limit.rlim_cur = (rlim_t)FIRST_HELD;
    if (setrlimit(RLIMIT_NOFILE, &limit) < 0)
        _exit(CHILD_FAILED);

    if (kind == START_BUILDER
            ? nn_spawn_as_invoker("/bin/ls", arguments, environment, "/", null_fd, output, 0, 0, 0, &started, &step) != 0
            : nn_process_start("/bin/ls", arguments, environment, "/", NULL, null_fd, output, output, &started, &failed) != 0)
        _exit(CHILD_FAILED);
    while (waitpid(started, &status, 0) < 0)
        if (errno != EINTR)
            _exit(CHILD_FAILED);
    _exit(WIFEXITED(status) && WEXITSTATUS(status) == 0 ? CHILD_LISTED : CHILD_FAILED);
}

/* Start ls on /dev/fd as KIND says, writing its listing to LISTING_PATH,
 * from a child of this process that refuses itself close_range and holds
 * HELD_COUNT descriptors on the null device from FIRST_HELD up, past its
 * soft limit on open files, beside the one the program's input is opened
 * from.  Answers 1 once ls has listed, 0 where this kernel takes no
 * filter or the hard limit leaves no room for the descriptors, so there is
 * nothing to test, and -1 where anything else failed. */
static int list_in_child(const char *listing_path, enum start_kind kind)
{
    pid_t child = fork();
    int status;
    if (child < 0)
        return -1;
    if (child == 0)
        list_without_close_range(listing_path, kind);
    while (waitpid(child, &status, 0) < 0)
        if (errno != EINTR)
            return -1;
    if (!WIFEXITED(status))
        return -1;
    switch (WEXITSTATUS(status)) {
    case CHILD_LISTED: return 1;
    case CHILD_UNTESTABLE: return 0;
    default: return -1;
    }
}

/* list_in_child for ls started as a builder. */
int nova_test_list_without_close_range(const char *listing_path)
{
    return list_in_child(listing_path, START_BUILDER);
}

/* list_in_child for ls started as another program. */
int nova_test_program_list_without_close_range(const char *listing_path)
{
    return list_in_child(listing_path, START_PROGRAM);
}

#else

/* Linux's alone: elsewhere no filter refuses close_range, so there is
 * nothing to test, and nothing to start. */
int nova_test_refuse_close_range(void)
{
    return 0;
}

int nova_test_list_without_close_range(const char *listing_path)
{
    (void)listing_path;
    errno = ENOSYS;
    return -1;
}

int nova_test_program_list_without_close_range(const char *listing_path)
{
    (void)listing_path;
    errno = ENOSYS;
    return -1;
}

#endif
