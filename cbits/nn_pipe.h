/* The pipe a forked child answers its parent on, as upstream's Pipe makes
 * one (file-descriptor.cc at 2.36.0).  Windows compiles a stub that
 * answers ENOSYS, because the cabal c-sources entry is unconditional and
 * nothing there forks. */
#ifndef NN_PIPE_H
#define NN_PIPE_H

/* Make a pipe whose ends close at an exec: on Linux in one call, pipe2,
 * so a fork in another thread cannot inherit an end, and elsewhere by
 * marking each end once the pipe is made.  Returns 0 with the read end in
 * ENDS[0] and the write end in ENDS[1], or -1 with errno set and no
 * descriptor left open. */
int nn_cloexec_pipe(int ends[2]);

#endif
