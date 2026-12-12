/* A Unix socket's address: the room it has for a path, and a socket made,
 * bound and connected at a path as upstream Nix makes, binds and connects
 * one (unix-domain-socket.cc at 2.36.0), a path the address has no room
 * for included.  Windows compiles the room alone and stubs that answer
 * ENOSYS for the rest, because the cabal c-sources entry is
 * unconditional; the daemon there serves a named pipe (Nix.Daemon.Pipe). */
#ifndef NN_UNIXSOCK_H
#define NN_UNIXSOCK_H

#include <stddef.h>

/* The size of struct sockaddr_un's sun_path, which a socket's path and
 * its terminating zero must fit in: curl's Curl_unix2addr refuses a
 * longer path before it connects.  network's SockAddrUnix fails a path
 * too long for it with a call to error. */
size_t nn_unix_path_size(void);

/* Make a Unix stream socket as upstream makes one: closed on exec, and
 * blocking, so a connect to a listener whose queue is full waits for
 * room where the system makes it wait, as Linux does.  Returns the
 * descriptor, or -1 with errno set. */
int nn_unix_socket(void);

/* What nn_unix_address answers. */
enum nn_unix_outcome {
  /* The socket is bound or connected. */
  NN_UNIX_DONE = 0,
  /* The bind or the connect failed, the child that makes it could not
   * change into the socket's directory, or the directory's name could not
   * be copied (ENOMEM), with the errno in *ERROR. */
  NN_UNIX_FAILED = 1,
  /* The socket's file name alone has no room in the address, which Linux
   * finds before anything else. */
  NN_UNIX_NAME_TOO_LONG = 2,
  /* The child failed with no errno: the socket's file name alone has no
   * room in the address, or the child ended without an answer. */
  NN_UNIX_CHILD_FAILED = 3,
  /* The pipe the child answers on could not be made, with *ERROR. */
  NN_UNIX_PIPE_FAILED = 4,
  /* The child could not be forked, with *ERROR. */
  NN_UNIX_FORK_FAILED = 5
};

/* Bind FD to PATH, or with CONNECTING nonzero connect it to the socket at
 * PATH, as upstream's bindConnectProcHelper does.  A path the address has
 * room for is given as it is.  A longer one is reached through its
 * directory: on Linux by the link /proc/self/fd gives a descriptor of the
 * directory, and where that cannot be done, as everywhere else, by a
 * child that changes into the directory and gives FD the file name alone.
 * A bind or a connect a signal interrupts is made again.  The signals
 * upstream's signal thread waits for are blocked in all its threads, so
 * none of those interrupts its own; the threads of GHC's runtime leave
 * unblocked the signals the runtime handles, which land on whichever
 * thread the system picks and are not sent to interrupt the call.
 * Returns an nn_unix_outcome, with the errno in *ERROR where the outcome
 * has one. */
int nn_unix_address(int fd, int connecting, const char *path, int *error);

#endif
