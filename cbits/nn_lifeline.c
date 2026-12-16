/* glibc declares syscall only past strict C99. */
#define _GNU_SOURCE

#include "nn_lifeline.h"

#if defined(__linux__)

#include <errno.h>
#include <signal.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/syscall.h>
#include <sys/types.h>
#include <sys/uio.h>
#include <unistd.h>

/* pidfd_send_signal, from Linux 5.1, whose number a C library's headers may
 * lack; an architecture this file does not know has none to call, and the
 * helper there opens no pidfd. */
#if defined(SYS_pidfd_send_signal)
#define PIDFD_SEND_SIGNAL SYS_pidfd_send_signal
#elif defined(__x86_64__) || defined(__i386__) || defined(__aarch64__) || defined(__arm__) || defined(__riscv)
#define PIDFD_SEND_SIGNAL 424
#endif

/* Room for the control message that carries one descriptor, aligned as its
 * header is. */
union descriptor_message {
  struct cmsghdr header;
  char room[CMSG_SPACE(sizeof(int))];
};

int nn_lifeline_pair(int ends[2]) {
  return socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, ends);
}

int nn_lifeline_read(int lifeline, int *builder) {
  char byte;
  struct iovec bytes = {&byte, sizeof byte};
  union descriptor_message control;
  struct msghdr message;
  const struct cmsghdr *carried;
  ssize_t got;

  *builder = -1;
  memset(&message, 0, sizeof message);
  message.msg_iov = &bytes;
  message.msg_iovlen = 1;
  message.msg_control = control.room;
  message.msg_controllen = sizeof control.room;
  got = recvmsg(lifeline, &message, MSG_DONTWAIT | MSG_CMSG_CLOEXEC);
  if (got < 0) {
    /* A peer that closes with bytes unread resets the connection, which a
     * helper that ends before it has read the plan does. */
    return errno == ECONNRESET ? 0 : -1;
  }
  if (got == 0) {
    return 0;
  }
  /* The kernel drops a descriptor the process has no room for, or that a
   * security module keeps from it, and says only that the control message
   * was cut short.  The first is the likelier, so it is the reason given. */
  if (message.msg_flags & MSG_CTRUNC) {
    errno = EMFILE;
    return -1;
  }
  carried = CMSG_FIRSTHDR(&message);
  if (carried != NULL && carried->cmsg_level == SOL_SOCKET && carried->cmsg_type == SCM_RIGHTS) {
    memcpy(builder, CMSG_DATA(carried), sizeof *builder);
  }
  return 1;
}

int nn_builder_kill(int builder) {
#if defined(PIDFD_SEND_SIGNAL)
  return syscall(PIDFD_SEND_SIGNAL, builder, SIGKILL, NULL, 0U) < 0 ? errno : 0;
#else
  (void)builder;
  return ENOSYS;
#endif
}

#endif
