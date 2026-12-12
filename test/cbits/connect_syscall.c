/*
 * The number Linux gives the connect system call, which is how its
 * /proc/PID/task/TID/syscall names the call a thread is asleep in: a test
 * of a connect that waits looks for a thread asleep in this one, rather
 * than taking a connect that has not returned yet for one that waits.
 */

#if defined(__linux__)
#include <sys/syscall.h>
#endif

/* The connect system call's number, or -1 off Linux, and on Linux where
 * the architecture's headers name no such call. */
long nova_test_connect_syscall(void)
{
#if defined(__linux__) && defined(SYS_connect)
    return SYS_connect;
#else
    return -1;
#endif
}
