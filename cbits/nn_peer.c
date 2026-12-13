/* A peer's credentials are past POSIX on every system: glibc declares
 * struct ucred only to a GNU source, and a BSD hides its own from a source
 * that asks for a level of POSIX, so there none is asked for. */
#if defined(__linux__)
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif

#include "nn_peer.h"

#if !defined(_WIN32)

#include <sys/socket.h>
#include <sys/types.h>
#include <sys/un.h>
#if defined(__APPLE__) || defined(__FreeBSD__)
#include <sys/ucred.h>
#endif

/* The level a local socket's options are at, which not every system that
 * has LOCAL_PEERCRED names. */
#if defined(LOCAL_PEERCRED) && !defined(SOL_LOCAL)
#define SOL_LOCAL 0
#endif

int nn_peer_info(int fd, uint32_t *process, uint32_t *user, uint32_t *group) {
  int known = 0;

#if defined(SO_PEERCRED)

#if defined(__OpenBSD__)
  struct sockpeercred cred;
#else
  struct ucred cred;
#endif
  socklen_t cred_length = sizeof cred;

  if (getsockopt(fd, SOL_SOCKET, SO_PEERCRED, &cred, &cred_length) == 0) {
    *process = (uint32_t)cred.pid;
    *user = (uint32_t)cred.uid;
    *group = (uint32_t)cred.gid;
    known = NN_PEER_PROCESS | NN_PEER_USER | NN_PEER_GROUP;
  }

#elif defined(LOCAL_PEERCRED)

  struct xucred cred;
  socklen_t cred_length = sizeof cred;
#if defined(LOCAL_PEERPID)
  pid_t pid;
  socklen_t pid_length = sizeof pid;
#endif

  if (getsockopt(fd, SOL_LOCAL, LOCAL_PEERCRED, &cred, &cred_length) == 0) {
    *user = (uint32_t)cred.cr_uid;
    *group = (uint32_t)cred.cr_gid;
    known |= NN_PEER_USER | NN_PEER_GROUP;
  }
#if defined(LOCAL_PEERPID)
  if (getsockopt(fd, SOL_LOCAL, LOCAL_PEERPID, &pid, &pid_length) == 0) {
    *process = (uint32_t)pid;
    known |= NN_PEER_PROCESS;
  }
#else
  (void)process;
#endif

#else

  /* The system has neither. */
  (void)fd;
  (void)process;
  (void)user;
  (void)group;

#endif

  return known;
}

#else /* _WIN32 */

/* The daemon on Windows serves a named pipe, whose client its token
 * names. */
int nn_peer_info(int fd, uint32_t *process, uint32_t *user, uint32_t *group) {
  (void)fd;
  (void)process;
  (void)user;
  (void)group;
  return 0;
}

#endif
