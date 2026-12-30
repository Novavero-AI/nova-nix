/* getfsstat and the _np calls of an ACL are past POSIX, which -std=c99 leaves
 * undeclared unless they are asked for. */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE
#endif

#include "nn_darwinhost.h"

#if !defined(_WIN32)

#include <errno.h>

#if defined(__APPLE__)

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/acl.h>
#include <sys/mount.h>
#include <sys/param.h>
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>

/* The mounts that may appear between counting them and reading them. */
#define NN_MOUNT_SLACK 8
/* The digits of a user id and the NUL after them. */
#define NN_UID_TEXT 12

int nn_acl_has(int fd) {
  acl_t acl = acl_get_fd_np(fd, ACL_TYPE_EXTENDED);
  acl_entry_t entry;
  int held;

  if (acl == NULL) {
    return errno == ENOENT ? 0 : -1;
  }
  held = acl_get_entry(acl, ACL_FIRST_ENTRY, &entry) == 0;
  acl_free(acl);
  return held;
}

int nn_acl_clear(int fd) {
  acl_t none = acl_init(0);
  int answered;
  int failure;

  if (none == NULL) {
    return -1;
  }
  answered = acl_set_fd_np(fd, none, ACL_TYPE_EXTENDED);
  failure = errno;
  acl_free(none);
  errno = failure;
  return answered;
}

int nn_acl_allows(const char *path) {
  acl_t acl = acl_get_link_np(path, ACL_TYPE_EXTENDED);
  acl_entry_t entry;
  acl_tag_t tag;
  int which = ACL_FIRST_ENTRY;
  int allows = 0;

  if (acl == NULL) {
    return errno == ENOENT ? 0 : -1;
  }
  /* acl_get_entry answers -1 once there is no further entry. */
  while (allows == 0 && acl_get_entry(acl, which, &entry) == 0) {
    which = ACL_NEXT_ENTRY;
    if (acl_get_tag_type(entry, &tag) != 0) {
      allows = -1;
    } else if (tag == ACL_EXTENDED_ALLOW) {
      allows = 1;
    }
  }
  acl_free(acl);
  return allows;
}

int nn_flags_clear(int fd) {
  const unsigned int held = UF_IMMUTABLE | UF_APPEND;
  struct stat node;

  if (fstat(fd, &node) != 0) {
    return -1;
  }
  if ((node.st_flags & held) == 0) {
    return 0;
  }
  return fchflags(fd, node.st_flags & ~held);
}

static size_t nn_append(char *out, size_t at, const char *text) {
  size_t size = strlen(text) + 1;

  memcpy(out + at, text, size);
  return at + size;
}

int nn_mounts(char **out, size_t *length) {
  struct statfs *mounts;
  char *text;
  size_t at = 0;
  int counted;
  int room;
  int each;

  counted = getfsstat(NULL, 0, MNT_NOWAIT);
  if (counted < 0) {
    return -1;
  }
  room = counted + NN_MOUNT_SLACK;
  mounts = calloc((size_t)room, sizeof *mounts);
  if (mounts == NULL) {
    return -1;
  }
  counted = getfsstat(mounts, (int)((size_t)room * sizeof *mounts), MNT_NOWAIT);
  /* A table that fills the room may be cut short. */
  if (counted < 0 || counted >= room) {
    int failure = counted < 0 ? errno : EAGAIN;

    free(mounts);
    errno = failure;
    return -1;
  }
  text = malloc((size_t)room * (MAXPATHLEN + MFSTYPENAMELEN + NN_UID_TEXT));
  if (text == NULL) {
    free(mounts);
    errno = ENOMEM;
    return -1;
  }
  for (each = 0; each < counted; each++) {
    char owner[NN_UID_TEXT];

    snprintf(owner, sizeof owner, "%u", (unsigned)mounts[each].f_owner);
    at = nn_append(text, at, mounts[each].f_mntonname);
    at = nn_append(text, at, mounts[each].f_fstypename);
    at = nn_append(text, at, owner);
  }
  free(mounts);
  *out = text;
  *length = at;
  return 0;
}

#else

int nn_acl_has(int fd) {
  (void)fd;
  errno = ENOSYS;
  return -1;
}

int nn_acl_clear(int fd) {
  (void)fd;
  errno = ENOSYS;
  return -1;
}

int nn_acl_allows(const char *path) {
  (void)path;
  errno = ENOSYS;
  return -1;
}

int nn_flags_clear(int fd) {
  (void)fd;
  errno = ENOSYS;
  return -1;
}

int nn_mounts(char **out, size_t *length) {
  (void)out;
  (void)length;
  errno = ENOSYS;
  return -1;
}

#endif

#endif
