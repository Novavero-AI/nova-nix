/* The calls handing a store back on POSIX makes that the unix package does
 * not make: opening an entry of a directory held open as itself, and giving
 * the node a descriptor holds to an owner.  A node held this way is the one
 * judged and the one changed, whatever is put at its name in between.  Each
 * answers -1 with errno set by the call that failed.
 *
 * Only POSIX has them.  The file holds nothing on Windows, where the build
 * of the C99 checks compiles it too; the stdint.h it includes keeps that
 * from being an empty translation unit. */
#ifndef NN_HANDBACK_H
#define NN_HANDBACK_H

#include <stdint.h>

#if !defined(_WIN32)

/* A descriptor of the entry NAME of the directory open at DIR, a link as
 * itself.  On Linux it opens nothing of the node (O_PATH), so it serves
 * fstat and nn_handback_own alone.  The caller closes it. */
int nn_handback_open(int dir, const char *name);

/* Give the node the descriptor NODE holds to the user UID and the group
 * GID.  Answers 0. */
int nn_handback_own(int node, uint32_t uid, uint32_t gid);

#endif

#endif
