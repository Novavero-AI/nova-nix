/* O_NOFOLLOW and O_CLOEXEC are POSIX.1-2008, which -std=c99 leaves undeclared
 * unless it is asked for; the lists of macOS are past POSIX. */
#if defined(__APPLE__)
#define _DARWIN_C_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_access_list.h"

#if !defined(_WIN32)

#include <errno.h>
#include <fcntl.h>
#include <stddef.h>
#include <sys/stat.h>
#include <sys/types.h>

/* How a new file is opened: made here or not at all. */
#define NN_NEW_FILE (O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC)

/* The mode of a file for its owner alone. */
#define NN_OWNER_ONLY (S_IRUSR | S_IWUSR)

#endif

#if defined(__linux__)

#include <stdlib.h>
#include <sys/xattr.h>

/* The attribute the kernel keeps a file's list as. */
#define NN_LIST_ATTRIBUTE "system.posix_acl_access"

/* Whether a call on a list failed only for want of one: the file has none, or
 * its file system keeps none. */
static int no_list(void) { return errno == ENODATA || errno == ENOTSUP; }

/* The entries that the folder gives the new file are held to its mode by
 * their mask, which is the mode's group bits: no other account is let in. */
int nn_access_list_new_file(const char *folder, const char *path) {
  (void)folder;
  return open(path, NN_NEW_FILE, NN_OWNER_ONLY);
}

int nn_access_list_masks(int file) {
  if (fgetxattr(file, NN_LIST_ATTRIBUTE, NULL, 0) >= 0) {
    return 1;
  }
  return no_list() ? 0 : -1;
}

int nn_access_list_copy(int from, int to) {
  ssize_t size = fgetxattr(from, NN_LIST_ATTRIBUTE, NULL, 0);
  void *list;
  int outcome = -1;
  int reason;

  if (size < 0) {
    return no_list() ? nn_access_list_clear(to) : -1;
  }
  list = malloc(size > 0 ? (size_t)size : 1);
  if (list == NULL) {
    return -1;
  }
  size = fgetxattr(from, NN_LIST_ATTRIBUTE, list, (size_t)size);
  if (size >= 0) {
    outcome = fsetxattr(to, NN_LIST_ATTRIBUTE, list, (size_t)size, 0);
  }
  reason = errno;
  free(list);
  errno = reason;
  return outcome;
}

int nn_access_list_clear(int file) {
  return fremovexattr(file, NN_LIST_ATTRIBUTE) == 0 || no_list() ? 0 : -1;
}

/* Removing a file is its folder's to allow. */
int nn_access_list_let_remove(int file) {
  (void)file;
  return 0;
}

#elif defined(__APPLE__)

#include <sys/acl.h>
#include <unistd.h>

/* The list that lets every account remove the file and do nothing else with
 * it.  The identifier is the one macOS gives the group everyone. */
#define NN_LET_REMOVE                                                          \
  "!#acl 1\n"                                                                  \
  "group:ABCDEFAB-CDEF-ABCD-EFAB-CDEF0000000C:everyone:12:allow:delete\n"

/* Whether a call on a list failed only for want of one: the file has none, or
 * its file system keeps none. */
static int no_list(void) { return errno == ENOENT || errno == ENOTSUP; }

/* Make SECURITY that of a new file for its owner alone, whose LIST is empty
 * and takes no entry from the folder. */
static int describe_new_file(filesec_t security, acl_t list) {
  mode_t mode = NN_OWNER_ONLY;
  acl_flagset_t flags;

  return acl_get_flagset_np(list, &flags) == 0 &&
                 acl_add_flag_np(flags, ACL_FLAG_NO_INHERIT) == 0 &&
                 filesec_set_property(security, FILESEC_MODE, &mode) == 0 &&
                 filesec_set_property(security, FILESEC_ACL, &list) == 0
             ? 0
             : -1;
}

int nn_access_list_new_file(const char *folder, const char *path) {
  filesec_t security;
  acl_t list;
  int file = -1;
  int reason;

  /* A volume that keeps no lists, as one of FAT, refuses to make a file with
   * one, and gives a file none. */
  if (pathconf(folder, _PC_EXTENDED_SECURITY_NP) == 0) {
    return open(path, NN_NEW_FILE, NN_OWNER_ONLY);
  }
  security = filesec_init();
  list = acl_init(1);
  if (security != NULL && list != NULL &&
      describe_new_file(security, list) == 0) {
    file = openx_np(path, NN_NEW_FILE, security);
  }
  reason = errno;
  if (list != NULL) {
    acl_free(list);
  }
  if (security != NULL) {
    filesec_free(security);
  }
  errno = reason;
  return file;
}

/* The mode of a file with a list says what its group may do all the same. */
int nn_access_list_masks(int file) {
  (void)file;
  return 0;
}

/* Give FILE the list, which is freed. */
static int give_list(int file, acl_t list) {
  int outcome = acl_set_fd(file, list);
  int reason = errno;

  acl_free(list);
  errno = reason;
  return outcome;
}

int nn_access_list_copy(int from, int to) {
  acl_t list = acl_get_fd(from);

  if (list == NULL) {
    return no_list() ? nn_access_list_clear(to) : -1;
  }
  return give_list(to, list);
}

/* An empty list in place of the one there would still be a list. */
int nn_access_list_clear(int file) {
  acl_t list = acl_get_fd(file);
  filesec_t security;
  int outcome = -1;
  int reason;

  if (list == NULL) {
    return no_list() ? 0 : -1;
  }
  acl_free(list);
  security = filesec_init();
  if (security == NULL) {
    return -1;
  }
  if (filesec_set_property(security, FILESEC_ACL, _FILESEC_REMOVE_ACL) == 0) {
    outcome = fchmodx_np(file, security);
  }
  reason = errno;
  filesec_free(security);
  errno = reason;
  return outcome;
}

/* The mode goes first: what the old list denied is allowed again once it is
 * replaced. */
int nn_access_list_let_remove(int file) {
  acl_t list;

  if (fchmod(file, NN_OWNER_ONLY) != 0) {
    return -1;
  }
  list = acl_from_text(NN_LET_REMOVE);
  return list == NULL ? -1 : give_list(file, list);
}

#elif !defined(_WIN32)

int nn_access_list_new_file(const char *folder, const char *path) {
  (void)folder;
  return open(path, NN_NEW_FILE, NN_OWNER_ONLY);
}

int nn_access_list_masks(int file) {
  (void)file;
  return 0;
}

int nn_access_list_copy(int from, int to) {
  (void)from;
  (void)to;
  return 0;
}

int nn_access_list_clear(int file) {
  (void)file;
  return 0;
}

int nn_access_list_let_remove(int file) {
  (void)file;
  return 0;
}

#endif
