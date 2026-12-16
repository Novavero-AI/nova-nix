/* nova-nix's side of the lifeline between it and the sandbox helper on
 * Linux, a Unix stream socket the helper has as its standard input
 * (Nix.Builder.Sandbox.Spawn).  nova-nix writes the plan on it and holds
 * it open while the build runs; the helper answers with one message, which
 * carries a pidfd for the builder where the kernel has pidfds
 * (hand_over_builder in sandbox/linux.c).  The functions exist on Linux
 * alone, since the helper has a pipe everywhere else. */
#ifndef NN_LIFELINE_H
#define NN_LIFELINE_H

/* Make the lifeline's two ends, each closed at an exec.  Answers 0 with
 * them in ENDS, or -1 with errno set. */
int nn_lifeline_pair(int ends[2]);

/* Read one message from the end LIFELINE without waiting for one.  Answers
 * 1 for a message, with the descriptor it carried in *BUILDER, closed at
 * an exec, or -1 there for none; 0 once the helper has gone, whether or
 * not it read all it was sent; or -1 with errno set, EAGAIN for no message
 * yet and EMFILE for a descriptor this process did not get. */
int nn_lifeline_read(int lifeline, int *builder);

/* Send SIGKILL to the process the pidfd BUILDER names.  Answers 0, or an
 * errno value, ESRCH for one that has ended and been reaped. */
int nn_builder_kill(int builder);

#endif
