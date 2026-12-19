/*
 * A builder's start on a Linux kernel that refuses close_range, as one
 * before Linux 5.9 or a container's filter does, so that the child which
 * starts the builder finds the descriptors to close by reading
 * /proc/self/fd.  The test's own child refuses itself the call, holds
 * more descriptors than one read of that directory names, numbered past
 * its soft limit on open files, and starts ls on /dev/fd as a builder.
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

/* The test's child: refuse close_range, hold the descriptors, start ls as
 * a builder writing to LISTING_PATH, and end as CHILD_LISTED once it has
 * listed.  It is forked from the threaded runtime, so it makes only
 * async-signal-safe calls. */
static void list_without_close_range(const char *listing_path)
{
    /* The kernel copies the program and writes nothing to it, though the
     * field that names it is not const. */
    const struct sock_fprog program = {sizeof refuse_close_range / sizeof refuse_close_range[0],
                                       (struct sock_filter *)refuse_close_range};
    static char name[] = "ls";
    static char directory[] = "/dev/fd/";
    char *arguments[] = {name, directory, NULL};
    char *environment[] = {NULL};
    struct rlimit limit;
    int null_fd;
    int output;
    int i;
    int builder;
    int step;
    int status;

    if (getrlimit(RLIMIT_NOFILE, &limit) < 0
        || (limit.rlim_max != RLIM_INFINITY && limit.rlim_max < (rlim_t)(FIRST_HELD + HELD_COUNT)))
        _exit(CHILD_UNTESTABLE);
    if (prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) < 0 || prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &program, 0, 0) < 0)
        _exit(CHILD_UNTESTABLE);
    if (syscall(CLOSE_RANGE, ~0U, ~0U, 0U) == 0 || errno != ENOSYS)
        _exit(CHILD_FAILED);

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

    if (nn_spawn_as_invoker("/bin/ls", arguments, environment, "/", null_fd, output, 0, 0, 0, &builder, &step) != 0)
        _exit(CHILD_FAILED);
    while (waitpid(builder, &status, 0) < 0)
        if (errno != EINTR)
            _exit(CHILD_FAILED);
    _exit(WIFEXITED(status) && WEXITSTATUS(status) == 0 ? CHILD_LISTED : CHILD_FAILED);
}

/* Start ls on /dev/fd as a builder, writing its listing to LISTING_PATH,
 * from a child of this process that refuses itself close_range and holds
 * HELD_COUNT descriptors on the null device from FIRST_HELD up, past its
 * soft limit on open files, beside the one the builder's input is opened
 * from.  Answers 1 once ls has listed, 0 where this kernel takes no
 * filter or the hard limit leaves no room for the descriptors, so there is
 * nothing to test, and -1 where anything else failed. */
int nova_test_list_without_close_range(const char *listing_path)
{
    pid_t child = fork();
    int status;
    if (child < 0)
        return -1;
    if (child == 0)
        list_without_close_range(listing_path);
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

#else

/* Linux's alone: -1 with errno ENOSYS elsewhere. */
int nova_test_list_without_close_range(const char *listing_path)
{
    (void)listing_path;
    errno = ENOSYS;
    return -1;
}

#endif
