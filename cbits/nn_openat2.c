/* syscall(), O_PATH and O_DIRECTORY are extensions <unistd.h> and
 * <fcntl.h> declare only when asked. */
#define _GNU_SOURCE

#include "nn_openat2.h"

#if defined(__linux__)
#include <sys/syscall.h>
#endif

#if defined(__linux__) && defined(__NR_openat2)

#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <string.h>
#include <unistd.h>

/* openat2's argument and the two resolve flags upstream passes, from the
 * kernel's UAPI at Linux 5.6 (include/uapi/linux/openat2.h).  They are
 * spelled out here so that the build needs the call's number alone and
 * not a kernel header of that release. */
struct openat2_how {
  uint64_t flags;
  uint64_t mode;
  uint64_t resolve;
};

#define OPENAT2_RESOLVE_NO_SYMLINKS ((uint64_t)0x04)
#define OPENAT2_RESOLVE_BENEATH ((uint64_t)0x08)

int nn_openat2_answers(void) {
  struct openat2_how how;
  long opened;

  /* The flags upstream opens the directory above a path with
   * (unix::traversableDirAccessMode | O_DIRECTORY | O_CLOEXEC in
   * PosixDirectorySourceAccessor::openParent). */
  memset(&how, 0, sizeof how);
  how.flags = O_PATH | O_DIRECTORY | O_CLOEXEC;
  how.resolve = OPENAT2_RESOLVE_BENEATH | OPENAT2_RESOLVE_NO_SYMLINKS;
  opened = syscall(__NR_openat2, AT_FDCWD, ".", &how, sizeof how);
  if (opened >= 0) {
    close((int)opened);
    return 1;
  }
  return errno != ENOSYS;
}

#else /* no openat2 */

int nn_openat2_answers(void) {
  return 0;
}

#endif
