/* Who is at the other end of a daemon's connection: what the system says
 * of a connected Unix socket's peer, read as upstream Nix's daemon reads
 * it (getPeerInfo in libcmd/unix/unix-socket-server.cc at 2.36.0).
 * Windows compiles a stub that knows nothing, because the cabal c-sources
 * entry is unconditional; the daemon there serves a named pipe
 * (Nix.Daemon.Pipe), whose client its token names. */
#ifndef NN_PEER_H
#define NN_PEER_H

#include <stdint.h>

/* What nn_peer_info read of a peer, a bit for each. */
enum nn_peer_known {
  NN_PEER_PROCESS = 1,
  NN_PEER_USER = 2,
  NN_PEER_GROUP = 4
};

/* Read the process, the user and the group of the peer of the connected
 * socket FD, each where the system gives it.  Where the system has
 * SO_PEERCRED, as Linux has, all three come from it.  Where it has
 * LOCAL_PEERCRED in its place, as macOS and FreeBSD have, the user and
 * the group come from that, and the process from LOCAL_PEERPID where the
 * system has one, as macOS has.  A read that fails leaves what it would
 * have given unknown, and is no error.  Returns the nn_peer_known bits of
 * what was read, each of which is then in its argument. */
int nn_peer_info(int fd, uint32_t *process, uint32_t *user, uint32_t *group);

#endif
