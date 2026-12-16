#ifndef NN_PROTECT_H
#define NN_PROTECT_H

/* What every Linux builder is held to, in a sandbox or out of one, put on
 * the process that becomes the builder between its fork and its exec.  The
 * library's own child and the sandbox helper's share it, so a build is held
 * to the same rules whichever starts it.
 *
 * Both functions make only async-signal-safe calls and take no memory, as a
 * child forked from the threaded GHC runtime needs. */

/* Which protections a build has, each 1 or 0. */
struct nn_protection {
  /* The filter-syscalls setting. */
  int filter_syscalls;
  /* The allow-new-privileges setting. */
  int allow_new_privileges;
  /* Whether the derivation's system expects Linux's 32-bit personality. */
  int personality_32_bit;
};

/* The protection that could not be put on. */
enum nn_protect_step {
  NN_PROTECT_DONE = 0,
  NN_PROTECT_NO_NEW_PRIVILEGES,
  /* This architecture has no filter, with errno ENOSYS. */
  NN_PROTECT_NO_FILTER,
  NN_PROTECT_FILTER,
  NN_PROTECT_RULESET,
  NN_PROTECT_LANDLOCK,
  NN_PROTECT_PERSONALITY
};

/* Put PROTECTION on the calling process, for it and every process it
 * starts: no privileges gained through an exec, unless they are allowed;
 * the system call filter, when it is on; no way to the abstract Unix
 * sockets of processes outside the build, where the kernel can refuse it;
 * and the 32-bit personality, when it is asked for, with addresses not
 * randomised.  Answers NN_PROTECT_DONE, or the step that failed with errno
 * set.  It exists on Linux alone. */
enum nn_protect_step nn_protect(const struct nn_protection *protection);

/* Give the calling process Linux's 32-bit personality, under which uname
 * names the 32-bit machine.  Answers 0, or -1 with errno set, ENOSYS on
 * every other system. */
int nn_set_32_bit_personality(void);

#endif
