#if defined(__linux__)
/* glibc declares pipe2 only past POSIX. */
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_pipe.h"

#include <errno.h>

#if !defined(_WIN32)

#include <fcntl.h>
#include <unistd.h>

int nn_cloexec_pipe(int ends[2]) {
#if defined(__linux__)
  return pipe2(ends, O_CLOEXEC);
#else
  if (pipe(ends) < 0) {
    return -1;
  }
  if (fcntl(ends[0], F_SETFD, FD_CLOEXEC) < 0 || fcntl(ends[1], F_SETFD, FD_CLOEXEC) < 0) {
    int saved = errno;
    close(ends[0]);
    close(ends[1]);
    errno = saved;
    return -1;
  }
  return 0;
#endif
}

#else /* _WIN32 */

int nn_cloexec_pipe(int ends[2]) {
  (void)ends;
  errno = ENOSYS;
  return -1;
}

#endif
