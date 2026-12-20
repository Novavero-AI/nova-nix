/* The calls the removal of a tree on POSIX makes that the unix package
 * does not make: reading what an entry of a directory it holds open is,
 * removing the entry, and giving a directory entry its owner's access,
 * each by the entry's name and none following a link; duplicating a
 * directory's descriptor to list it; and asking whether the process may
 * read, write and search a directory whatever its mode.  Those that act
 * on an entry answer 0, or -1 with errno set by the call that failed, or
 * by a check of nn_tree_grant_owner's own, which says why.
 *
 * Only POSIX has them.  The file is built on every platform, since the
 * Windows build compiles every file under cbits, and holds nothing there;
 * the stdint.h it includes keeps that from being an empty translation
 * unit. */
#ifndef NN_TREE_H
#define NN_TREE_H

#include <stdint.h>

#if !defined(_WIN32)

/* What the entry NAME of the directory open at DIR is, read as itself, a
 * link not followed (fstatat with AT_SYMLINK_NOFOLLOW): *directory is 1
 * for a directory and 0 for any other node, *size its size in bytes,
 * which for a link is its target's length, and *names its number of
 * names, its hard links. */
int nn_tree_entry(int dir, const char *name, int *directory, int64_t *size, uint64_t *names);

/* Remove the entry NAME of the directory open at DIR (unlinkat): an empty
 * directory where DIRECTORY is nonzero, and any other node, a link as
 * itself, where it is 0. */
int nn_tree_unlink(int dir, const char *name, int directory);

/* Give the directory that is the entry NAME of the directory open at DIR
 * read, write and search for its owner, keeping its other bits, without
 * opening it to read it, which its mode may refuse.  A link or another
 * node at the name fails with ENOTDIR, and ENOENT means nothing is there.
 * On Linux the directory is changed through a descriptor that holds it
 * (O_PATH), by fchmodat2 or through /proc, and where the kernel takes
 * neither fchmodat2 nor the flag and /proc is not mounted, the change
 * fails with EOPNOTSUPP; elsewhere it is changed by its name (fchmodat
 * with AT_SYMLINK_NOFOLLOW), and a directory the process does not own
 * fails with EPERM. */
int nn_tree_grant_owner(int dir, const char *name);

/* Whether the process may read, write and search any directory whatever
 * its mode, so a removal changes no mode: 1 for root on macOS and for a
 * thread with CAP_DAC_OVERRIDE among its effective capabilities on Linux,
 * and 0 otherwise. */
int nn_tree_bypasses_modes(void);

/* A duplicate of the descriptor FD that a program the process runs does
 * not inherit (fcntl with F_DUPFD_CLOEXEC), made in one call so no
 * program another thread starts meanwhile inherits it either: the
 * descriptor, or -1 with errno set. */
int nn_tree_dup(int fd);

#endif

#endif
