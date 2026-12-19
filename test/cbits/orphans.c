/*
 * The orphans of a build: a process a build leaves behind when its parent
 * ends, as the processes a sandbox helper starts do when it is killed, is
 * adopted on Linux by its nearest ancestor that is a child subreaper.  A
 * test that is one keeps such a process among its descendants, where it
 * looks for it, and nothing else reaps it, so one that has ended stays as
 * an unreaped process does, until the test reaps it.
 */

#if defined(__linux__)
#define _GNU_SOURCE
#endif

#include <errno.h>

#if defined(__linux__)
#include <sys/prctl.h>
#include <sys/types.h>
#include <sys/wait.h>

#ifndef PR_SET_CHILD_SUBREAPER
#define PR_SET_CHILD_SUBREAPER 36
#endif
#endif

/* Make this process the reaper of its descendants' orphans, or stop it
 * being one, as ON says.  Answers 0, or -1 with errno set, ENOSYS where
 * the system has no such reaper. */
int nova_test_set_subreaper(int on)
{
#if defined(__linux__)
    return prctl(PR_SET_CHILD_SUBREAPER, (unsigned long)(on != 0), 0UL, 0UL, 0UL);
#else
    (void)on;
    errno = ENOSYS;
    return -1;
#endif
}

/* Reap the child PID if it has ended, without waiting for it.  Answers PID
 * once it is reaped, with its exit status in *EXIT_CODE, or -1 where a
 * signal killed it, and that signal in *SIGNAL_NUMBER, or 0 where it
 * exited; 0 while it runs; or -1 with errno set. */
int nova_test_reap_ended(int pid, int *exit_code, int *signal_number)
{
#if defined(__linux__)
    int status = 0;
    pid_t reaped;
    do {
        reaped = waitpid((pid_t)pid, &status, WNOHANG);
    } while (reaped < 0 && errno == EINTR);
    if (reaped > 0) {
        *exit_code = WIFEXITED(status) ? WEXITSTATUS(status) : -1;
        *signal_number = WIFSIGNALED(status) ? WTERMSIG(status) : 0;
    }
    return (int)reaped;
#else
    (void)pid;
    (void)exit_code;
    (void)signal_number;
    errno = ENOSYS;
    return -1;
#endif
}
