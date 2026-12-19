/* The descriptors a child forked from nova-nix closes before it executes
 * a program, as upstream's child closes them: a builder's start
 * (nn_buildusers.c) and every other program's (nn_process.c).  POSIX
 * only, since nothing forks on Windows, where the file compiles to these
 * declarations alone. */
#ifndef NN_DESCRIPTORS_H
#define NN_DESCRIPTORS_H

/* The top of the range nn_close_extra_fds closes by number where it
 * cannot list the open descriptors: the soft limit on open files, or 1024
 * where that is not finite.  Read before the fork, since the child makes
 * only async-signal-safe calls. */
int nn_descriptor_top(void);

/* Close every descriptor from 3 up but KEEP, which a caller keeps its
 * report pipe in, or none past standard error for a KEEP below 3.  Only
 * async-signal-safe calls, for a child forked from the threaded runtime.
 * As upstream's child does, it closes them a range at a time on Linux
 * where the kernel can, and otherwise those the system lists as open, so
 * its cost follows how many are open and not the limit, which may be in
 * the millions, and one numbered past the limit, opened before the limit
 * was lowered, is closed too.  Only where no list can be had is every
 * number below TOP closed.  Answers how many calls it made that close
 * descriptors, a range or one at a time. */
int nn_close_extra_fds(int keep, int top);

#endif
