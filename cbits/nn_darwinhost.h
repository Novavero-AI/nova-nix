/* The calls of macOS that an install of the daemon makes: a node's access
 * control list and flags, and the table of mounts with who made each.  Each
 * answers -1 with errno set where it fails, and on any other system, where
 * errno is ENOSYS. */
#ifndef NN_DARWINHOST_H
#define NN_DARWINHOST_H

#include <stddef.h>

#if !defined(_WIN32)

/* 1 where the node open at FD has an access control list with an entry, and 0
 * where it has none. */
int nn_acl_has(int fd);

/* Take every entry of the access control list of the node open at FD away. */
int nn_acl_clear(int fd);

/* 1 where the node at PATH, a link as itself, has an access control list
 * entry that allows something, and 0 where it has none. */
int nn_acl_allows(const char *path);

/* Clear the flags that keep the owner of the node open at FD, and root, from
 * changing it: immutable and append-only.  Answers 0. */
int nn_flags_clear(int fd);

/* Every mount, each as its mount point, its file system and the id of the
 * user who made it, the three each ended by a NUL.  On success *OUT holds
 * *LENGTH bytes, which the caller frees. */
int nn_mounts(char **out, size_t *length);

#endif

#endif
