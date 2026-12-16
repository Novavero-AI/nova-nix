/* glibc declares syscall only past strict C99. */
#define _GNU_SOURCE

#include "nn_protect.h"

#ifdef __linux__

#include <errno.h>
#include <linux/filter.h>
#include <linux/seccomp.h>
#include <stddef.h>
#include <stdint.h>
#include <sys/personality.h>
#include <sys/prctl.h>
#include <sys/syscall.h>
#include <unistd.h>

#include "nn_filter.h"

/* ------------------------------------------------------------------------
 * The system call filter
 * ------------------------------------------------------------------------ */

/* The program for the kernel this is built for, a constant, since this runs
 * where no memory can be taken.  Each is for a little-endian machine. */
#if defined(__x86_64__)
#define FILTER X86_64_FILTER
#elif defined(__i386__)
#define FILTER I386_FILTER
#elif defined(__arm__) && defined(__ARMEL__)
#define FILTER ARM_FILTER
#elif defined(__aarch64__) && defined(__AARCH64EL__)
#define FILTER AARCH64_FILTER
#elif defined(__riscv) && __riscv_xlen == 64
#define FILTER RISCV64_FILTER
#endif

static enum nn_protect_step filter_syscalls(void) {
#ifdef FILTER
  static const struct sock_filter filter_program[] = {FILTER};
  /* The kernel copies the program and writes nothing to it, though the
   * field that names it is not const. */
  const struct sock_fprog program = {sizeof filter_program / sizeof filter_program[0],
                                     (struct sock_filter *)filter_program};
  return prctl(PR_SET_SECCOMP, SECCOMP_MODE_FILTER, &program, 0, 0) < 0 ? NN_PROTECT_FILTER : NN_PROTECT_DONE;
#else
  errno = ENOSYS;
  return NN_PROTECT_NO_FILTER;
#endif
}

/* ------------------------------------------------------------------------
 * Landlock
 * ------------------------------------------------------------------------ */

/* Landlock's calls and the scope that covers abstract Unix sockets, from
 * the kernel's interface at Linux 6.12, the first with the scope.  They are
 * spelled out because the headers of a system whose kernel is older lack
 * them, and the program may run on a newer one.  Every architecture but
 * Alpha gives the calls these numbers. */
#if defined(SYS_landlock_create_ruleset) && defined(SYS_landlock_restrict_self)
#define LANDLOCK_CREATE_RULESET SYS_landlock_create_ruleset
#define LANDLOCK_RESTRICT_SELF SYS_landlock_restrict_self
#elif !defined(__alpha__)
#define LANDLOCK_CREATE_RULESET 444
#define LANDLOCK_RESTRICT_SELF 446
#endif

#define RULESET_VERSION_QUERY 1U
#define SCOPE_ABSTRACT_UNIX_SOCKET ((uint64_t)1)
#define SCOPE_ABSTRACT_UNIX_SOCKET_VERSION 6

struct ruleset_attributes {
  uint64_t handled_access_fs;
  uint64_t handled_access_net;
  uint64_t scoped;
};

/* Refuse the abstract Unix sockets of processes outside the build, which a
 * build that shares the host's network namespace could otherwise connect
 * to, where the kernel has the scope.  A kernel asks for no new privileges
 * or CAP_SYS_ADMIN first, so one that has neither, as where
 * allow-new-privileges is set for a build outside the sandbox, goes
 * without. */
static enum nn_protect_step scope_abstract_sockets(void) {
#ifdef LANDLOCK_CREATE_RULESET
  const struct ruleset_attributes attributes = {0, 0, SCOPE_ABSTRACT_UNIX_SOCKET};
  long restricted;
  int ruleset;
  int error;

  if (syscall(LANDLOCK_CREATE_RULESET, NULL, (size_t)0, RULESET_VERSION_QUERY) < SCOPE_ABSTRACT_UNIX_SOCKET_VERSION) {
    return NN_PROTECT_DONE;
  }
  ruleset = (int)syscall(LANDLOCK_CREATE_RULESET, &attributes, sizeof attributes, 0U);
  if (ruleset < 0) {
    return errno == EPERM ? NN_PROTECT_DONE : NN_PROTECT_RULESET;
  }
  restricted = syscall(LANDLOCK_RESTRICT_SELF, ruleset, 0U);
  error = errno;
  close(ruleset);
  if (restricted < 0 && error != EPERM) {
    errno = error;
    return NN_PROTECT_LANDLOCK;
  }
#endif
  return NN_PROTECT_DONE;
}

/* ------------------------------------------------------------------------
 * The personality
 * ------------------------------------------------------------------------ */

/* The argument that asks personality for the current one. */
#define PERSONALITY_QUERY 0xffffffffUL

int nn_set_32_bit_personality(void) {
  return personality(PER_LINUX32) < 0 ? -1 : 0;
}

/* Place a program at the same addresses in every run, so that none it
 * writes out or orders by differs between two builds.  A kernel that
 * refuses leaves them randomised, which fails no build. */
static void fix_addresses(void) {
  int current = personality(PERSONALITY_QUERY);
  if (current >= 0) {
    personality((unsigned long)current | ADDR_NO_RANDOMIZE);
  }
}

/* ------------------------------------------------------------------------
 * All of them
 * ------------------------------------------------------------------------ */

enum nn_protect_step nn_protect(const struct nn_protection *protection) {
  enum nn_protect_step step;

  /* First, since without CAP_SYS_ADMIN the kernel takes a filter or a
   * Landlock ruleset only from a process that can gain no privileges. */
  if (!protection->allow_new_privileges && prctl(PR_SET_NO_NEW_PRIVS, 1, 0, 0, 0) < 0) {
    return NN_PROTECT_NO_NEW_PRIVILEGES;
  }
  if (protection->filter_syscalls && (step = filter_syscalls()) != NN_PROTECT_DONE) {
    return step;
  }
  if ((step = scope_abstract_sockets()) != NN_PROTECT_DONE) {
    return step;
  }
  if (protection->personality_32_bit && nn_set_32_bit_personality() < 0) {
    return NN_PROTECT_PERSONALITY;
  }
  fix_addresses();
  return NN_PROTECT_DONE;
}

#else

#include <errno.h>

int nn_set_32_bit_personality(void) {
  errno = ENOSYS;
  return -1;
}

#endif
