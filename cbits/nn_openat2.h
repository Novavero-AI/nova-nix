/* Whether the kernel has the openat2 system call, which upstream Nix
 * opens a directory with where it can and does without where it cannot
 * (linux::openat2 in unix/file-system-at.cc at 2.36.0).  Only Linux has
 * the call.  Every other platform compiles the constant 0 because the
 * cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux. */
#ifndef NN_OPENAT2_H
#define NN_OPENAT2_H

/* Asks the kernel as upstream asks it: one openat2 of a directory under
 * RESOLVE_BENEATH | RESOLVE_NO_SYMLINKS, which upstream takes for
 * unsupported exactly when it fails with ENOSYS.  Returns 1 when the
 * kernel answers the call, whatever the answer, and 0 when it answers
 * ENOSYS, when the C library's headers give the call no number (upstream
 * built against them does not make it either), and on a host that is not
 * Linux. */
int nn_openat2_answers(void);

#endif
