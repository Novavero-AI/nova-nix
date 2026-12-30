/* The access control list of a file that takes another's place: a POSIX.1e
 * list on Linux and an extended one on macOS.  Every file is given by a
 * descriptor, so that a link put at its name in between is not followed.  On
 * any other POSIX system lists are neither kept nor noticed.
 *
 * Only POSIX has them.  The file holds nothing on Windows, whose lists are
 * read and written through a handle (nn_winfs.h); the stdint.h it includes
 * keeps that from being an empty translation unit. */
#ifndef NN_ACCESS_LIST_H
#define NN_ACCESS_LIST_H

#include <stdint.h>

#if !defined(_WIN32)

/* Make the file PATH in the folder FOLDER, where nothing is to be there, for
 * its owner alone, and open it to write.  It has no list that lets another
 * account in, whatever its folder gives each new file, from its first moment.
 * Returns the descriptor, which the caller closes, or -1 with errno set. */
int nn_access_list_new_file(const char *folder, const char *path);

/* Whether the group bits of the mode of FILE are the mask of its list, as
 * those of a file with a list are on Linux, and not what its group may do.
 * Returns 1 or 0, or -1 with errno set. */
int nn_access_list_masks(int file);

/* Give TO the list of FROM in place of its own, or no list where FROM has
 * none.  Returns 0, or -1 with errno set. */
int nn_access_list_copy(int from, int to);

/* Take the list of FILE away.  Returns 0, or -1 with errno set. */
int nn_access_list_clear(int file);

/* Let FILE be removed, whatever its list or that of its folder says of it.
 * On macOS, where the two can forbid it, the file is closed to all but its
 * owner first and its list, with whatever that denies, is given up.  Returns
 * 0, or -1 with errno set. */
int nn_access_list_let_remove(int file);

#endif

#endif
