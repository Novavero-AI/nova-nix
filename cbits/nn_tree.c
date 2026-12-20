/* fstatat, unlinkat, fchmodat and F_DUPFD_CLOEXEC are POSIX.1-2008, which
 * a strict C99 source gets only when it asks; glibc declares syscall,
 * O_PATH and AT_EMPTY_PATH, which the Linux branch uses, only past POSIX. */
#if defined(__linux__)
#define _GNU_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_tree.h"

#if !defined(_WIN32)

#include <errno.h>
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>

#if defined(__linux__)
#include <linux/capability.h>
#include <stdio.h>
#include <string.h>
#include <sys/syscall.h>
#endif

/* The permission bits of a mode: the owner's, group's and others' and
 * the set-user-ID, set-group-ID and sticky bits. */
#define PERMISSION_BITS 07777

int nn_tree_entry(int dir, const char *name, int *directory, int64_t *size, uint64_t *names) {
  struct stat status;

  if (fstatat(dir, name, &status, AT_SYMLINK_NOFOLLOW) != 0)
    return -1;
  *directory = S_ISDIR(status.st_mode) ? 1 : 0;
  *size = (int64_t)status.st_size;
  *names = (uint64_t)status.st_nlink;
  return 0;
}

int nn_tree_unlink(int dir, const char *name, int directory) {
  return unlinkat(dir, name, directory ? AT_REMOVEDIR : 0);
}

#if defined(__linux__)

/* Give the directory a descriptor opened with O_PATH holds its owner's
 * access, keeping its other bits, as upstream changes a node it holds
 * that way: fchmodat2 on the descriptor itself (AT_EMPTY_PATH), and where
 * that is refused, chmod of the descriptor's /proc entry, which names the
 * node it holds and not the name it was opened by.  fchmod refuses such a
 * descriptor.  The node is held, so neither step can find it gone, and
 * an ENOENT from either means something else: from fchmodat2, a kernel
 * that took the empty name as a name, which the /proc step goes past, and
 * from chmod, a /proc that is not mounted, answered with EOPNOTSUPP, as
 * glibc answers it there, so the caller does not take the directory for
 * one that is gone.  A kernel without the call answers ENOSYS, and one
 * without the flag EINVAL, and both go on to /proc too. */
static int grant_held_owner(int node) {
  struct stat status;
  mode_t bits;
  char entry[64];

  if (fstat(node, &status) != 0)
    return -1;
  bits = (mode_t)((status.st_mode & PERMISSION_BITS) | S_IRWXU);
#if defined(__NR_fchmodat2)
  if (syscall(__NR_fchmodat2, node, "", bits, AT_EMPTY_PATH) == 0)
    return 0;
  if (errno != ENOSYS && errno != EINVAL && errno != ENOENT)
    return -1;
#endif
  snprintf(entry, sizeof entry, "/proc/self/fd/%d", node);
  if (chmod(entry, bits) == 0)
    return 0;
  if (errno == ENOENT)
    errno = EOPNOTSUPP;
  return -1;
}

#endif

/* On Linux the directory is held first by a descriptor that opens it as
 * itself without the right to read it (O_PATH with O_DIRECTORY and
 * O_NOFOLLOW), so a link or any node not a directory put at the name
 * fails with ENOTDIR, and what is changed is the directory held whatever
 * is put at the name afterwards.  An ENOENT from the open is the
 * directory gone.
 *
 * Other systems have no such descriptor, so there the directory is read
 * by its name and changed by it, the change not following a link
 * (fchmodat with AT_SYMLINK_NOFOLLOW).  What is read must be a directory
 * the process owns, or the change is refused with ENOTDIR or EPERM: only
 * a node's owner may change its mode, and a process that may change any,
 * root, changes none (nn_tree_bypasses_modes).  A process that may write
 * the directory holding the name can still put another node there
 * between the reading and the change, a hard link to a file the process
 * owns among them, which is then changed in its place; so the bait has
 * to be a directory the process owns.  Upstream changes such a directory
 * by its name too, with no check of its owner, which leaves any directory
 * a process may write next to as the bait. */
int nn_tree_grant_owner(int dir, const char *name) {
#if defined(__linux__)
  int node;
  int changed;
  int error;

  node = openat(dir, name, O_PATH | O_DIRECTORY | O_NOFOLLOW | O_CLOEXEC);
  if (node < 0)
    return -1;
  changed = grant_held_owner(node);
  error = errno;
  close(node);
  errno = error;
  return changed;
#else
  struct stat status;

  if (fstatat(dir, name, &status, AT_SYMLINK_NOFOLLOW) != 0)
    return -1;
  if (!S_ISDIR(status.st_mode)) {
    errno = ENOTDIR;
    return -1;
  }
  if (status.st_uid != geteuid()) {
    errno = EPERM;
    return -1;
  }
  return fchmodat(dir, name, (mode_t)((status.st_mode & PERMISSION_BITS) | S_IRWXU), AT_SYMLINK_NOFOLLOW);
#endif
}

/* As upstream decides it: on macOS root may read, write and search any
 * directory, and on Linux a thread whose effective capabilities hold
 * CAP_DAC_OVERRIDE may, which being root does not by itself make it; a
 * capget that fails answers no, so modes are changed.  Elsewhere the
 * answer is no. */
int nn_tree_bypasses_modes(void) {
#if defined(__APPLE__)
  return geteuid() == 0 ? 1 : 0;
#elif defined(__linux__)
  struct __user_cap_header_struct header;
  struct __user_cap_data_struct caps[_LINUX_CAPABILITY_U32S_3];

  memset(&header, 0, sizeof header);
  memset(caps, 0, sizeof caps);
  header.version = _LINUX_CAPABILITY_VERSION_3;
  header.pid = 0;
  if (syscall(SYS_capget, &header, caps) != 0)
    return 0;
  return (caps[CAP_TO_INDEX(CAP_DAC_OVERRIDE)].effective & CAP_TO_MASK(CAP_DAC_OVERRIDE)) != 0 ? 1 : 0;
#else
  return 0;
#endif
}

int nn_tree_dup(int fd) {
  return fcntl(fd, F_DUPFD_CLOEXEC, 0);
}

#endif
