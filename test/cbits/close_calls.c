/*
 * The calls a child forked from the suite makes to close the descriptors
 * it is not to keep (nn_close_extra_fds in cbits/nn_descriptors.c), which
 * a child that starts a builder or another program makes: counted while
 * it holds a number of descriptors of its own past the standard ones,
 * given the top of the range it would close by number, so the suite can
 * hold their cost to the descriptors open rather than to the limit.  On
 * Linux the child can refuse itself close_range first
 * (close_range_refused.c), so that the count is of the walk of
 * /proc/self/fd.  Windows, where nothing forks, compiles a stub.
 */

#if defined(__linux__)
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif

#include <errno.h>

#if !defined(_WIN32)

#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#include "nn_descriptors.h"
#include "nn_pipe.h"

/* How the counting child ends: it reported, a step failed, or it was to
 * refuse itself close_range and the kernel takes no filter. */
#define CHILD_REPORTED 0
#define CHILD_FAILED 1
#define CHILD_UNTESTABLE 2

/* In close_range_refused.c. */
int nova_test_refuse_close_range(void);

/* What the child reports: the calls its count made, and how many of the
 * descriptors it held are still open after them. */
struct close_report {
    int calls;
    int open;
};

/* In a forked child, refuse itself close_range where REFUSE is 1, close
 * what the suite holds, then open HELD descriptors on the null device,
 * close them as a child that starts a program does with TOP as the top of
 * its range, and report through REPORT, the one descriptor it keeps.
 * Makes only async-signal-safe calls, with every signal blocked. */
static void count_in_child(int report, int held, int top, int refuse)
{
    struct close_report answer;
    int fd;
    int i;
    ssize_t written;
    if (refuse) {
        switch (nova_test_refuse_close_range()) {
        case 1: break;
        case 0: _exit(CHILD_UNTESTABLE);
        default: _exit(CHILD_FAILED);
        }
    }
    (void)nn_close_extra_fds(report, top);
    for (i = 0; i < held; i++) {
        if (open("/dev/null", O_RDONLY) < 0)
            _exit(CHILD_FAILED);
    }
    answer.calls = nn_close_extra_fds(report, top);
    answer.open = 0;
    /* The descriptors opened took the lowest numbers past standard error
     * but the report's. */
    for (fd = 3; fd <= held + 3; fd++) {
        if (fd != report && fcntl(fd, F_GETFD) >= 0)
            answer.open++;
    }
    do {
        written = write(report, &answer, sizeof answer);
    } while (written < 0 && errno == EINTR);
    _exit(written == (ssize_t)sizeof answer ? CHILD_REPORTED : CHILD_FAILED);
}

/* Count, in a child, the calls that close HELD descriptors of its own
 * given TOP, with close_range refused first where REFUSE_CLOSE_RANGE is 1.
 * Answers 1 with the count in *CALLS and the descriptors still open after
 * them in *OPEN_AFTER, 0 where close_range was to be refused and the
 * kernel takes no filter, as no kernel but Linux does, so there is
 * nothing to count, or -1 with errno set where anything else failed. */
int nova_test_close_calls(int held, int top, int refuse_close_range, int *calls, int *open_after)
{
    int report[2];
    struct close_report answer;
    sigset_t all;
    sigset_t original;
    pid_t child;
    ssize_t got;
    int status;
    int saved;
    if (nn_cloexec_pipe(report) < 0)
        return -1;
    sigfillset(&all);
    pthread_sigmask(SIG_SETMASK, &all, &original);
    child = fork();
    if (child == 0) {
        close(report[0]);
        count_in_child(report[1], held, top, refuse_close_range);
    }
    saved = errno;
    pthread_sigmask(SIG_SETMASK, &original, NULL);
    close(report[1]);
    if (child < 0) {
        close(report[0]);
        errno = saved;
        return -1;
    }
    do {
        got = read(report[0], &answer, sizeof answer);
    } while (got < 0 && errno == EINTR);
    saved = errno;
    close(report[0]);
    while (waitpid(child, &status, 0) < 0) {
        if (errno != EINTR)
            return -1;
    }
    if (got == (ssize_t)sizeof answer) {
        *calls = answer.calls;
        *open_after = answer.open;
        return 1;
    }
    if (got == 0 && WIFEXITED(status) && WEXITSTATUS(status) == CHILD_UNTESTABLE)
        return 0;
    errno = got < 0 ? saved : EIO;
    return -1;
}

#else

int nova_test_close_calls(int held, int top, int refuse_close_range, int *calls, int *open_after)
{
    (void)held;
    (void)top;
    (void)refuse_close_range;
    (void)calls;
    (void)open_after;
    errno = ENOSYS;
    return -1;
}

#endif
