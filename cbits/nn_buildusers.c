/* glibc declares setgroups, syscall and strsignal only past strict C99. */
#define _GNU_SOURCE

#include "nn_buildusers.h"
#include "nn_pipe.h"
#include "nn_protect.h"

#ifndef _WIN32

#include <errno.h>
#include <fcntl.h>
#include <grp.h>
#include <limits.h>
#include <pthread.h>
#include <signal.h>
#include <stdlib.h>
#include <string.h>
#include <sys/resource.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#if defined(__linux__) || defined(__APPLE__)
#include <sys/syscall.h>
#endif

#if defined(__linux__)
#include <stdint.h>
#elif defined(__APPLE__)
#include <libproc.h>
#endif

/* Every call here forks nova-nix's own process, which the GHC runtime
 * runs threaded, so each child makes only async-signal-safe calls before
 * it executes or exits: whatever another thread held at the fork, a lock of
 * the allocator's or of the name service's among them, stays held in the
 * child.  The process library can start a program as another user only
 * by looking that user up in its child, with getpwuid_r and initgroups;
 * here the caller looks the groups up beforehand and the child only sets
 * them.  Every signal is blocked across the fork, so none runs a handler
 * of the runtime's in the child before the child has put each back to
 * its default. */

/* How far up descriptors are closed where the descriptor limit is not
 * finite. */
#define CLOSE_FALLBACK_TOP 1024

#if defined(__linux__)
/* The directory whose entries name this process's open descriptors. */
#define DESCRIPTOR_DIRECTORY "/proc/self/fd"

/* The bytes one read of that directory fills. */
#define LISTING_BYTES 2048
#elif defined(__APPLE__)
/* The most descriptors one listing names: far more than the four a child
 * keeps, so a listing that names only those has named every one. */
#define LISTING_COUNT 256
#endif

/* What a child that failed to start its program tells its parent. */
struct spawn_failure {
  int step;
  int error;
};

/* The ids a builder that runs as a build user drops to between the fork
 * and the exec, the groups already as setgroups takes them. */
struct build_ids {
  uid_t uid;
  gid_t gid;
  int group_count;
  const gid_t *groups;
};

/* The descriptor limit, read before the fork: the top of the range a
 * child closes where it cannot list its descriptors. */
static int descriptor_top(void) {
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur != RLIM_INFINITY &&
      limit.rlim_cur < (rlim_t)INT_MAX) {
    return (int)limit.rlim_cur;
  }
  return CLOSE_FALLBACK_TOP;
}

#if defined(__linux__)
/* An entry of a directory as getdents64 reads it: the name follows the
 * fixed fields and ends with a NUL, and the next entry starts LENGTH
 * bytes from this one's start, at a multiple of 8 bytes. */
struct directory_entry {
  uint64_t inode;
  int64_t offset;
  unsigned short length;
  unsigned char type;
  char name[];
};

/* Room for the entries one read of a directory gives, aligned as an entry
 * is. */
union directory_entries {
  uint64_t alignment;
  char bytes[LISTING_BYTES];
};

/* The descriptor NAME is the decimal number of, or -1 for any other name,
 * such as "." and "..".  Read by hand, since strtol is not
 * async-signal-safe. */
static int descriptor_named(const char *name) {
  int fd = 0;
  if (*name == '\0') {
    return -1;
  }
  for (; *name != '\0'; name++) {
    if (*name < '0' || *name > '9' || fd > (INT_MAX - (*name - '0')) / 10) {
      return -1;
    }
    fd = fd * 10 + (*name - '0');
  }
  return fd;
}

/* Close every descriptor from 3 up but KEEP that the descriptor directory
 * names, reading it from the start again after a pass that closed any,
 * since closing changes what it names, until a pass closes none.  The
 * entries are read with the system call into the child's stack, as
 * opendir, which allocates, cannot be called here.  Answers 0, or -1
 * where the directory cannot be read, as where /proc is not mounted. */
static int close_listed(int keep) {
  union directory_entries entries;
  long got = 0;
  int closed = 1;
  int directory = open(DESCRIPTOR_DIRECTORY, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (directory < 0) {
    return -1;
  }
  while (closed && got == 0) {
    closed = 0;
    if (lseek(directory, 0, SEEK_SET) < 0) {
      got = -1;
      break;
    }
    while ((got = syscall(SYS_getdents64, directory, entries.bytes, sizeof entries.bytes)) > 0) {
      long at = 0;
      while (at < got) {
        const struct directory_entry *entry = (const struct directory_entry *)(entries.bytes + at);
        int fd = descriptor_named(entry->name);
        if (fd >= 3 && fd != keep && fd != directory) {
          close(fd);
          closed = 1;
        }
        at += entry->length;
      }
    }
  }
  close(directory);
  return got < 0 ? -1 : 0;
}
#elif defined(__APPLE__)
/* Close every descriptor from 3 up but KEEP that the kernel lists as this
 * process's, listing them again after a pass that closed any, until a
 * pass closes none: a listing names as many of the open descriptors as
 * it has room for.  proc_pidinfo only makes the system call, taking no
 * lock and allocating nothing, and the listing is in the child's stack.
 * Answers 0, or -1 where the kernel gives no listing. */
static int close_listed(int keep) {
  struct proc_fdinfo listed[LISTING_COUNT];
  pid_t self = getpid();
  int closed = 1;
  while (closed) {
    int got;
    int i;
    closed = 0;
    /* libproc answers 0 for a call that failed, with errno set. */
    errno = 0;
    got = proc_pidinfo(self, PROC_PIDLISTFDS, 0, listed, (int)sizeof listed);
    if (got <= 0) {
      return errno == 0 ? 0 : -1;
    }
    for (i = 0; i < got / (int)sizeof listed[0]; i++) {
      if (listed[i].proc_fd >= 3 && listed[i].proc_fd != keep) {
        close(listed[i].proc_fd);
        closed = 1;
      }
    }
  }
  return 0;
}
#endif

/* Close every descriptor from 3 up but KEEP, as upstream's child closes
 * them before it executes the builder: a build user is not to hold a
 * descriptor of the process that started it.  As upstream's child does,
 * it closes them a range at a time on Linux where the kernel can, and
 * otherwise those the system lists as open, so the cost follows how many
 * are open and not the limit, which may be in the millions, and one
 * numbered past the limit, opened before the limit was lowered, is closed
 * too.  Only where no list can be had is every number below TOP closed. */
static void close_descriptors(int keep, int top) {
  int fd;
#if defined(__linux__) && defined(SYS_close_range)
  if ((keep <= 3 || syscall(SYS_close_range, 3U, (unsigned int)keep - 1U, 0U) == 0) &&
      syscall(SYS_close_range, (unsigned int)keep + 1U, ~0U, 0U) == 0) {
    return;
  }
#endif
#if defined(__linux__) || defined(__APPLE__)
  if (close_listed(keep) == 0) {
    return;
  }
#endif
  for (fd = 3; fd < top; fd++) {
    if (fd != keep) {
      close(fd);
    }
  }
}

/* Put every signal a handler catches back to its default, and SIGPIPE,
 * which the GHC runtime ignores and an exec would leave ignored, so the
 * program starts with the dispositions a program expects. */
static void default_signals(void) {
  struct sigaction found;
  struct sigaction default_action;
  int signal_number;
  default_action.sa_handler = SIG_DFL;
  default_action.sa_flags = 0;
  sigemptyset(&default_action.sa_mask);
  for (signal_number = 1; signal_number < NSIG; signal_number++) {
    if (signal_number == SIGKILL || signal_number == SIGSTOP) {
      continue;
    }
    if (sigaction(signal_number, NULL, &found) == 0 &&
        (signal_number == SIGPIPE || (found.sa_handler != SIG_DFL && found.sa_handler != SIG_IGN))) {
      sigaction(signal_number, &default_action, NULL);
    }
  }
}

/* Make FD the descriptor TARGET, open across the exec.  dup2 of a
 * descriptor onto itself changes nothing, so one that is already TARGET,
 * as it is when this process had TARGET closed, has its close-on-exec flag
 * cleared instead. */
static int move_descriptor(int fd, int target) {
  int flags;
  if (fd != target) {
    return dup2(fd, target);
  }
  flags = fcntl(fd, F_GETFD);
  return flags < 0 ? -1 : fcntl(fd, F_SETFD, flags & ~FD_CLOEXEC);
}

/* Tell the parent which step failed, then end. */
static void child_fail(int report, int step) {
  struct spawn_failure failure;
  ssize_t written;
  failure.step = step;
  failure.error = errno;
  do {
    written = write(report, &failure, sizeof failure);
  } while (written < 0 && errno == EINTR);
  _exit(127);
}

#if defined(__linux__)
/* The step of a start that a protection's failure is. */
static int protection_step(enum nn_protect_step step) {
  switch (step) {
    case NN_PROTECT_NO_NEW_PRIVILEGES:
      return NN_SPAWN_NO_NEW_PRIVILEGES;
    case NN_PROTECT_NO_FILTER:
      return NN_SPAWN_NO_FILTER;
    case NN_PROTECT_FILTER:
      return NN_SPAWN_FILTER;
    case NN_PROTECT_RULESET:
      return NN_SPAWN_RULESET;
    case NN_PROTECT_LANDLOCK:
      return NN_SPAWN_LANDLOCK;
    case NN_PROTECT_PERSONALITY:
      return NN_SPAWN_PERSONALITY;
    case NN_PROTECT_DONE:
      break;
  }
  return 0;
}
#endif

/* Start PROGRAM in the forked child as upstream's child starts a builder,
 * with PROTECTION on it, dropping to IDS first where there are any. */
static void child_run(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                      int output_fd, const struct nn_protection *protection, const struct build_ids *ids, int report,
                      int top) {
  sigset_t none;
#if defined(__linux__)
  enum nn_protect_step unprotected;
#endif
  /* No core dumps, with upstream's own call, whose failure it ignores: a
   * hard limit already finite, which only root may raise again, leaves
   * the call refused and the soft limit as it was. */
  struct rlimit core = {0, RLIM_INFINITY};

  /* No controlling terminal, and no terminal signals, as upstream's child
   * makes a session of its own. */
  if (setsid() < 0) {
    child_fail(report, NN_SPAWN_SESSION);
  }
  if (move_descriptor(input_fd, STDIN_FILENO) < 0) {
    child_fail(report, NN_SPAWN_INPUT);
  }
  if (move_descriptor(output_fd, STDOUT_FILENO) < 0 || move_descriptor(output_fd, STDERR_FILENO) < 0) {
    child_fail(report, NN_SPAWN_OUTPUT);
  }

#if defined(__linux__)
  /* Before the ids are dropped, as upstream's child has it: root may put on
   * every protection whatever allow-new-privileges says. */
  unprotected = nn_protect(protection);
  if (unprotected != NN_PROTECT_DONE) {
    child_fail(report, protection_step(unprotected));
  }
#else
  (void)protection;
#endif
  close_descriptors(report, top);

  setrlimit(RLIMIT_CORE, &core);

  if (chdir(cwd) < 0) {
    child_fail(report, NN_SPAWN_CHDIR);
  }

  /* The supplementary groups first, then the group, then the user, which
   * gives up the right to change the other two; setuid as root sets the
   * real, effective and saved ids, each checked as upstream checks them. */
  if (ids != NULL) {
    if (setgroups(ids->group_count, ids->groups) < 0) {
      child_fail(report, NN_SPAWN_GROUPS);
    }
    if (setgid(ids->gid) < 0 || getgid() != ids->gid || getegid() != ids->gid) {
      child_fail(report, NN_SPAWN_GID);
    }
    if (setuid(ids->uid) < 0 || getuid() != ids->uid || geteuid() != ids->uid) {
      child_fail(report, NN_SPAWN_UID);
    }
  }

  default_signals();
  sigemptyset(&none);
  sigprocmask(SIG_SETMASK, &none, NULL);
  execve(program, argv, envp);
  child_fail(report, NN_SPAWN_EXEC);
}

/* Fork a child that starts PROGRAM with PROTECTION on it, as IDS where there
 * are any, and wait until it has executed the program or failed to. */
static int spawn_builder(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                         int output_fd, const struct nn_protection *protection, const struct build_ids *ids, int *pid,
                         int *step) {
  int report[2];
  int top = descriptor_top();
  pid_t child;
  struct spawn_failure failure;
  ssize_t got;
  int wait_status;
  sigset_t all;
  sigset_t original;

  /* The report pipe closes at the exec, so a read that finds its end
   * means the program started. */
  if (nn_cloexec_pipe(report) < 0) {
    *step = NN_SPAWN_PIPE;
    return errno;
  }

  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &original);
  child = fork();
  if (child == 0) {
    close(report[0]);
    child_run(program, argv, envp, cwd, input_fd, output_fd, protection, ids, report[1], top);
    /* Not reached: child_run executes the program or ends the child
     * through child_fail.  Were it to return, the child would run the
     * parent's code below, wait for a child it does not have, and return
     * into the runtime as a second nova-nix; it ends instead, with the
     * status child_fail gives. */
    _exit(127);
  }
  pthread_sigmask(SIG_SETMASK, &original, NULL);
  if (child < 0) {
    int error = errno;
    close(report[0]);
    close(report[1]);
    *step = NN_SPAWN_FORK;
    return error;
  }

  close(report[1]);
  do {
    got = read(report[0], &failure, sizeof failure);
  } while (got < 0 && errno == EINTR);
  close(report[0]);
  if (got == 0) {
    *pid = (int)child;
    return 0;
  }

  while (waitpid(child, &wait_status, 0) < 0 && errno == EINTR) {
  }
  if (got != (ssize_t)sizeof failure) {
    *step = NN_SPAWN_FORK;
    return EIO;
  }
  *step = failure.step;
  return failure.error;
}

int nn_spawn_as_user(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                     int output_fd, int filter_syscalls, int allow_new_privileges, int personality_32_bit,
                     unsigned int uid, unsigned int gid, int group_count, const unsigned int *groups, int *pid,
                     int *step) {
  const struct nn_protection protection = {filter_syscalls, allow_new_privileges, personality_32_bit};
  struct build_ids ids;
  gid_t *group_ids = NULL;
  int answer;
  int i;

  if (uid == 0) {
    *step = NN_SPAWN_UID;
    return EINVAL;
  }
  if (geteuid() != 0) {
    *step = NN_SPAWN_UID;
    return EPERM;
  }

  /* The groups as setgroups takes them, copied before the fork. */
  if (group_count > 0) {
    group_ids = malloc((size_t)group_count * sizeof *group_ids);
    if (group_ids == NULL) {
      *step = NN_SPAWN_FORK;
      return ENOMEM;
    }
    for (i = 0; i < group_count; i++) {
      group_ids[i] = (gid_t)groups[i];
    }
  }

  ids.uid = (uid_t)uid;
  ids.gid = (gid_t)gid;
  ids.group_count = group_count;
  ids.groups = group_ids;
  answer = spawn_builder(program, argv, envp, cwd, input_fd, output_fd, &protection, &ids, pid, step);
  free(group_ids);
  return answer;
}

int nn_spawn_as_invoker(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                        int output_fd, int filter_syscalls, int allow_new_privileges, int personality_32_bit, int *pid,
                        int *step) {
  const struct nn_protection protection = {filter_syscalls, allow_new_privileges, personality_32_bit};
  return spawn_builder(program, argv, envp, cwd, input_fd, output_fd, &protection, NULL, pid, step);
}

/* Send SIGKILL to every process the caller may signal but the caller
 * itself.  Linux's kill(-1) leaves the caller out; macOS's libc kill
 * takes it in, so there the call passes the argument that leaves it out,
 * as upstream's does, through the system call the SDK marks deprecated
 * and offers no other way to. */
static int kill_all_others(void) {
#if defined(__APPLE__)
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
  return syscall(SYS_kill, -1, SIGKILL, 0);
#pragma clang diagnostic pop
#else
  return kill(-1, SIGKILL);
#endif
}

int nn_kill_user(unsigned int uid, int *status) {
  pid_t child;
  int wait_status;
  pid_t waited;

  if (uid == 0) {
    return EINVAL;
  }
  /* Only root may become another user, so only root's child can be the
   * build user alone: a caller that is not root is refused before any
   * child exists, since a setuid to its own uid would succeed and the
   * kill would end the caller's every other process. */
  if (geteuid() != 0) {
    return EPERM;
  }
  child = fork();
  if (child < 0) {
    return errno;
  }
  if (child == 0) {
    if (setuid((uid_t)uid) < 0 || getuid() != (uid_t)uid || geteuid() != (uid_t)uid) {
      _exit(1);
    }
    /* A user with no other process is no failure. */
    while (kill_all_others() < 0) {
      if (errno == ESRCH || errno == EPERM) {
        _exit(0);
      }
      if (errno != EINTR) {
        _exit(1);
      }
    }
    _exit(0);
  }

  do {
    waited = waitpid(child, &wait_status, 0);
  } while (waited < 0 && errno == EINTR);
  if (waited < 0) {
    return errno;
  }
  if (WIFEXITED(wait_status)) {
    *status = WEXITSTATUS(wait_status);
  } else if (WIFSIGNALED(wait_status)) {
    *status = 256 + WTERMSIG(wait_status);
  } else {
    *status = 1;
  }
  return 0;
}

const char *nn_signal_text(int signal) { return strsignal(signal); }

#else /* _WIN32 */

#include <errno.h>

int nn_spawn_as_user(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                     int output_fd, int filter_syscalls, int allow_new_privileges, int personality_32_bit,
                     unsigned int uid, unsigned int gid, int group_count, const unsigned int *groups, int *pid,
                     int *step) {
  (void)program;
  (void)argv;
  (void)envp;
  (void)cwd;
  (void)input_fd;
  (void)output_fd;
  (void)filter_syscalls;
  (void)allow_new_privileges;
  (void)personality_32_bit;
  (void)uid;
  (void)gid;
  (void)group_count;
  (void)groups;
  (void)pid;
  *step = NN_SPAWN_FORK;
  return ENOSYS;
}

int nn_spawn_as_invoker(const char *program, char *const argv[], char *const envp[], const char *cwd, int input_fd,
                        int output_fd, int filter_syscalls, int allow_new_privileges, int personality_32_bit, int *pid,
                        int *step) {
  (void)program;
  (void)argv;
  (void)envp;
  (void)cwd;
  (void)input_fd;
  (void)output_fd;
  (void)filter_syscalls;
  (void)allow_new_privileges;
  (void)personality_32_bit;
  (void)pid;
  *step = NN_SPAWN_FORK;
  return ENOSYS;
}

int nn_kill_user(unsigned int uid, int *status) {
  (void)uid;
  *status = 1;
  return ENOSYS;
}

const char *nn_signal_text(int signal) {
  (void)signal;
  return "";
}

#endif
