/* openat is POSIX.1-2008, which -std=c99 leaves undeclared unless it is
 * asked for; O_PATH, AT_EMPTY_PATH and O_SYMLINK are past POSIX. */
#if defined(__linux__)
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_handback.h"

#if !defined(_WIN32)

#include <fcntl.h>
#include <unistd.h>

int nn_handback_open(int dir, const char *name) {
#if defined(__linux__)
  return openat(dir, name, O_PATH | O_NOFOLLOW | O_CLOEXEC);
#elif defined(__APPLE__)
  /* There is no O_PATH: the node is opened for reading, which root may, and
   * O_NONBLOCK keeps a pipe from being waited for. */
  return openat(dir, name, O_RDONLY | O_SYMLINK | O_NONBLOCK | O_CLOEXEC);
#else
  return openat(dir, name, O_RDONLY | O_NOFOLLOW | O_NONBLOCK | O_CLOEXEC);
#endif
}

int nn_handback_own(int node, uint32_t uid, uint32_t gid) {
#if defined(__linux__)
  return fchownat(node, "", (uid_t)uid, (gid_t)gid, AT_EMPTY_PATH);
#else
  return fchown(node, (uid_t)uid, (gid_t)gid);
#endif
}

#endif
