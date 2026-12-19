#if defined(__linux__)
/* glibc declares environ only past strict C99. */
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_process.h"

#ifndef _WIN32

#include "nn_descriptors.h"
#include "nn_pipe.h"

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

#if defined(__APPLE__)
#include <paths.h>
#endif

/* The environment a program is started with where it is given none. */
extern char **environ;

/* The shell a file the system cannot execute is run by, as a script. */
#define SCRIPT_SHELL "/bin/sh"

/* A start forks nova-nix's own process, which the GHC runtime runs
 * threaded, so the child makes only async-signal-safe calls before it
 * executes the program or exits: whatever another thread held at the
 * fork, a lock of the allocator's among them, stays held in the child.
 * What needs more, the standard search path, is read before the fork.
 * Every signal is blocked across the fork, so none runs a handler of the
 * runtime's in the child before the child has put each back to its
 * default. */

/* The steps of a start the child can fail at. */
enum start_step { STEP_FCNTL, STEP_CHDIR, STEP_DUP2, STEP_CLOSE, STEP_EXEC, STEP_COUNT };

/* The call each step makes, which a failure names, as the process
 * library's fork names it: its exec execvp for a program given this
 * process's environment, and EXEC_WITH_ENVIRONMENT for one given another,
 * as that fork names the call it makes where the system has execvpe and
 * where it does not. */
static const char *const step_calls[STEP_COUNT] = {"fcntl", "chdir", "dup2", "close", "execvp"};
#if defined(__linux__)
#define EXEC_WITH_ENVIRONMENT "execvpe"
#else
#define EXEC_WITH_ENVIRONMENT "execve"
#endif

/* What a child that failed to start its program tells its parent. */
struct start_failure {
  int step;
  int error;
};

/* Tell the parent which step failed, then end. */
static void child_fail(int report, int step) {
  struct start_failure failure;
  ssize_t written;
  failure.step = step;
  failure.error = errno;
  do {
    written = write(report, &failure, sizeof failure);
  } while (written < 0 && errno == EINTR);
  _exit(127);
}

/* The descriptor FD the standard stream STREAM comes from, copied past
 * the standard descriptors where it is another of them, so that making
 * one stream cannot replace the descriptor another comes from.  The copy
 * closes at the exec. */
static int unshadowed(int fd, int stream, int report) {
  int moved;
  if (fd < 0 || fd == stream || fd > STDERR_FILENO) {
    return fd;
  }
  moved = fcntl(fd, F_DUPFD_CLOEXEC, STDERR_FILENO + 1);
  if (moved < 0) {
    child_fail(report, STEP_FCNTL);
  }
  return moved;
}

/* Make FD the standard stream STREAM, open across the exec; or close the
 * stream for NN_PROCESS_STREAM_CLOSED, and leave it as it is, open or
 * closed and closing at the exec or not, for NN_PROCESS_STREAM_KEPT.  dup2
 * of a descriptor onto itself changes nothing, so one given that is
 * already STREAM has its close-on-exec flag cleared instead. */
static void make_stream(int fd, int stream, int report) {
  int flags;
  if (fd == NN_PROCESS_STREAM_KEPT) {
    return;
  }
  if (fd == NN_PROCESS_STREAM_CLOSED) {
    if (close(stream) < 0 && errno != EBADF) {
      child_fail(report, STEP_CLOSE);
    }
    return;
  }
  if (fd != stream) {
    if (dup2(fd, stream) < 0) {
      child_fail(report, STEP_DUP2);
    }
    return;
  }
  flags = fcntl(fd, F_GETFD);
  if (flags < 0 || fcntl(fd, F_SETFD, flags & ~FD_CLOEXEC) < 0) {
    child_fail(report, STEP_FCNTL);
  }
}

/* Put every signal this process catches back to its default before the
 * mask is lifted, so that none runs a handler of the runtime's in the
 * child; the exec would put each there anyway.  A signal this process
 * ignores stays ignored, as it does across an exec. */
static void default_handlers(void) {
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
    if (sigaction(signal_number, NULL, &found) == 0 && found.sa_handler != SIG_DFL && found.sa_handler != SIG_IGN) {
      sigaction(signal_number, &default_action, NULL);
    }
  }
}

/* Execute PATH, and where the system cannot execute it, run it as a
 * script of the shell's instead, with SCRIPT_ARGV, whose second entry is
 * set to PATH, as execvp runs one.  Returns only where nothing was
 * executed, with errno set, answering whether the shell was tried. */
static int exec_or_script(const char *path, char *const argv[], char *const envp[], char **script_argv) {
  execve(path, argv, envp);
  if (errno != ENOEXEC) {
    return 0;
  }
  /* The path is the child's own, and the shell only reads it. */
  script_argv[1] = (char *)path;
  execve(SCRIPT_SHELL, script_argv, envp);
  return 1;
}

#if defined(__APPLE__)

/* The directory an empty entry of a search path stands for, as macOS's
 * posix_spawnp reads one. */
#define EMPTY_ENTRY "."

/* Whether a search goes on past CANDIDATE, which failed with ERROR after
 * the shell was tried for it or not as SHELL_TRIED says, as macOS's
 * posix_spawnp decides: not once the shell was tried, whose failure is
 * the search's, nor past a program too large to start or a system out of
 * room; past one that is not there or whose path cannot be followed; and
 * past any other failure only where CANDIDATE is not there to stat,
 * noting a refusal in *DENIED where it is. */
static int search_goes_on(int error, const char *candidate, int shell_tried, int *denied) {
  struct stat found;
  if (shell_tried) {
    return 0;
  }
  switch (error) {
    case E2BIG:
    case ENOMEM:
    case ETXTBSY:
      return 0;
    case ELOOP:
    case ENAMETOOLONG:
    case ENOENT:
    case ENOTDIR:
      return 1;
    default:
      if (stat(candidate, &found) != 0) {
        return 1;
      }
      if (error == EACCES) {
        *denied = 1;
        return 1;
      }
      return 0;
  }
}

/* What a search that found nothing to execute fails with, given the last
 * candidate's failure: ENOENT, as macOS's posix_spawnp answers. */
static int search_exhausted(int last) {
  (void)last;
  return ENOENT;
}

/* Whether a search goes on past a candidate whose path is too long:
 * macOS's posix_spawnp stops there. */
#define SEARCH_PASSES_LONG_PATHS 0

#else

/* The directory an empty entry of a search path stands for: none, so the
 * candidate is the file's name alone, as glibc's execvpe makes it. */
#define EMPTY_ENTRY ""

/* Whether a search goes on past CANDIDATE, which failed with ERROR, as
 * glibc's execvpe decides, the shell tried or not: past one that is not
 * there or cannot be reached, and past one this process may not execute,
 * noting the refusal in *DENIED. */
static int search_goes_on(int error, const char *candidate, int shell_tried, int *denied) {
  (void)candidate;
  (void)shell_tried;
  switch (error) {
    case EACCES:
      *denied = 1;
      return 1;
    case ENOENT:
    case ENOTDIR:
    case ESTALE:
    case ENODEV:
    case ETIMEDOUT:
      return 1;
    default:
      return 0;
  }
}

/* What a search that found nothing to execute fails with, given the last
 * candidate's failure: that failure, as glibc's execvpe leaves it. */
static int search_exhausted(int last) {
  return last;
}

/* Whether a search goes on past a candidate whose path is too long:
 * glibc's execvpe skips it. */
#define SEARCH_PASSES_LONG_PATHS 1

#endif

/* Execute FILE, looked for where it has no slash as the system's own
 * search looks (search_goes_on): in each directory SEARCH names, an empty
 * name standing for EMPTY_ENTRY, and failing with EACCES where a
 * candidate was refused and nothing was executed.  A file the system
 * cannot execute is run as a script of the shell's (exec_or_script).  Each
 * candidate's path is made in the child's stack.  Returns only where
 * nothing was executed, with errno set. */
static void exec_searching(const char *file, char *const argv[], char *const envp[], const char *search,
                           char **script_argv) {
  char candidate[PATH_MAX];
  size_t file_length = strlen(file);
  const char *entry = search;
  int denied = 0;
  int last = ENOENT;
  if (strchr(file, '/') != NULL) {
    (void)exec_or_script(file, argv, envp, script_argv);
    return;
  }
  if (file_length == 0) {
    errno = ENOENT;
    return;
  }
  for (;;) {
    const char *end = strchr(entry, ':');
    size_t length = end != NULL ? (size_t)(end - entry) : strlen(entry);
    const char *directory = entry;
    if (length == 0) {
      directory = EMPTY_ENTRY;
      length = strlen(EMPTY_ENTRY);
    }
    if (length + 1 + file_length < sizeof candidate) {
      size_t at = 0;
      int shell_tried;
      if (length > 0) {
        memcpy(candidate, directory, length);
        candidate[length] = '/';
        at = length + 1;
      }
      memcpy(candidate + at, file, file_length + 1);
      shell_tried = exec_or_script(candidate, argv, envp, script_argv);
      last = errno;
      if (!search_goes_on(last, candidate, shell_tried, &denied)) {
        errno = last;
        return;
      }
    } else if (SEARCH_PASSES_LONG_PATHS) {
      last = ENAMETOOLONG;
    } else {
      errno = ENAMETOOLONG;
      return;
    }
    if (end == NULL) {
      break;
    }
    entry = end + 1;
  }
  errno = denied ? EACCES : search_exhausted(last);
}

/* Start PROGRAM in the forked child as nn_process_start describes, telling
 * the parent through REPORT, which closes at the exec, why it could not. */
static void child_start(const char *program, char *const argv[], char *const envp[], const char *cwd,
                        const char *search, char **script_argv, const int streams[3], const sigset_t *mask,
                        int report, int top) {
  int sources[3];
  int stream;
  for (stream = STDIN_FILENO; stream <= STDERR_FILENO; stream++) {
    sources[stream] = unshadowed(streams[stream], stream, report);
  }
  if (cwd != NULL && chdir(cwd) < 0) {
    child_fail(report, STEP_CHDIR);
  }
  for (stream = STDIN_FILENO; stream <= STDERR_FILENO; stream++) {
    make_stream(sources[stream], stream, report);
  }
  (void)nn_close_extra_fds(report, top);
  default_handlers();
  sigprocmask(SIG_SETMASK, mask, NULL);
  exec_searching(program, argv, envp, search, script_argv);
  child_fail(report, STEP_EXEC);
}

/* Move each end of the report pipe ENDS past the standard descriptors
 * where a standard stream this process has closed left it among them, as
 * the process library moves its own, so that the child takes neither for
 * a stream.  Answers 0, or -1 with errno set and both ends closed. */
static int ends_past_standard(int ends[2]) {
  int i;
  for (i = 0; i < 2; i++) {
    if (ends[i] <= STDERR_FILENO) {
      int moved = fcntl(ends[i], F_DUPFD_CLOEXEC, STDERR_FILENO + 1);
      int error = errno;
      close(ends[i]);
      if (moved < 0) {
        close(ends[1 - i]);
        errno = error;
        return -1;
      }
      ends[i] = moved;
    }
  }
  return 0;
}

/* The arguments the shell is given to run a file the system cannot
 * execute, made before the fork: the shell's own name, a place for the
 * file's path, which the child fills in, and ARGV's past its first.  The
 * shell's name is its path on Linux, as glibc's execvpe gives it, and the
 * program's own first argument elsewhere, as macOS's posix_spawnp gives
 * it.  Answers NULL with errno set where they cannot be allocated; the
 * caller frees them. */
static char **script_arguments(char *const argv[]) {
#if defined(__linux__)
  static char shell_name[] = SCRIPT_SHELL;
#else
  static char shell_name[] = "sh";
#endif
  char **script_argv;
  size_t count = 0;
  size_t i;
  while (argv[count] != NULL) {
    count++;
  }
  /* Room for the shell's name, the path, the arguments past the first
   * and the NULL that ends them, with no first argument as well. */
  if (count > SIZE_MAX / sizeof *script_argv - 3) {
    errno = ENOMEM;
    return NULL;
  }
  script_argv = malloc((count + 3) * sizeof *script_argv);
  if (script_argv == NULL) {
    return NULL;
  }
#if defined(__linux__)
  script_argv[0] = shell_name;
#else
  script_argv[0] = count > 0 ? argv[0] : shell_name;
#endif
  script_argv[1] = NULL;
  for (i = 1; i < count; i++) {
    script_argv[i + 1] = argv[i];
  }
  script_argv[count > 0 ? count + 1 : 2] = NULL;
  return script_argv;
}

/* Set *SEARCH to the search path a program named without a slash is
 * looked for in where PATH is unset, as the system's own search takes it,
 * allocating it in *ALLOCATED where it must be made, which the caller
 * frees.  Answers 0, or the errno of the call that failed, named in
 * *FAILED. */
#if defined(__APPLE__)
/* macOS's posix_spawnp takes its default path, which leaves out the sbin
 * directories the system's standard path names. */
static int default_search(const char **search, char **allocated, const char **failed) {
  (void)allocated;
  (void)failed;
  *search = _PATH_DEFPATH;
  return 0;
}
#else
/* glibc's execvpe takes the system's standard path. */
static int default_search(const char **search, char **allocated, const char **failed) {
  size_t length = confstr(_CS_PATH, NULL, 0);
  if (length == 0) {
    *failed = "confstr";
    return EINVAL;
  }
  *allocated = malloc(length);
  if (*allocated == NULL) {
    *failed = "malloc";
    return ENOMEM;
  }
  confstr(_CS_PATH, *allocated, length);
  *search = *allocated;
  return 0;
}
#endif

int nn_process_start(const char *program, char *const argv[], char *const envp[], const char *cwd,
                     const char *search, int input_fd, int output_fd, int error_fd, int *pid, const char **failed) {
  const int streams[3] = {input_fd, output_fd, error_fd};
  char *const *environment = envp != NULL ? envp : environ;
  char *standard_search = NULL;
  char **script_argv;
  int top = nn_descriptor_top();
  int report[2];
  pid_t child;
  struct start_failure failure;
  ssize_t got;
  int error;
  sigset_t all;
  sigset_t original;

  if (search == NULL && strchr(program, '/') == NULL) {
    error = default_search(&search, &standard_search, failed);
    if (error != 0) {
      return error;
    }
  }

  script_argv = script_arguments(argv);
  if (script_argv == NULL) {
    error = errno;
    free(standard_search);
    *failed = "malloc";
    return error;
  }

  /* The report pipe closes at the exec, so a read that finds its end
   * means the program started. */
  if (nn_cloexec_pipe(report) < 0 || ends_past_standard(report) < 0) {
    error = errno;
    free(script_argv);
    free(standard_search);
    *failed = "pipe";
    return error;
  }

  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &original);
  child = fork();
  if (child == 0) {
    close(report[0]);
    child_start(program, argv, environment, cwd, search, script_argv, streams, &original, report[1], top);
    /* Not reached: child_start executes the program or ends the child
     * through child_fail.  Were it to return, the child would run the
     * parent's code below and return into the runtime as a second
     * nova-nix; it ends instead, with the status child_fail gives. */
    _exit(127);
  }
  error = errno;
  pthread_sigmask(SIG_SETMASK, &original, NULL);
  free(script_argv);
  free(standard_search);
  if (child < 0) {
    close(report[0]);
    close(report[1]);
    *failed = "fork";
    return error;
  }

  close(report[1]);
  do {
    got = read(report[0], &failure, sizeof failure);
  } while (got < 0 && errno == EINTR);
  error = errno;
  close(report[0]);
  if (got == 0) {
    *pid = (int)child;
    return 0;
  }

  /* A child that reported reaches its exit at once; one whose report
   * could not be read may have started the program, so it is ended. */
  if (got != (ssize_t)sizeof failure || failure.step < 0 || failure.step >= STEP_COUNT) {
    kill(child, SIGKILL);
  }
  while (waitpid(child, NULL, 0) < 0 && errno == EINTR) {
  }
  if (got < 0) {
    *failed = "read";
    return error;
  }
  if (got != (ssize_t)sizeof failure || failure.step < 0 || failure.step >= STEP_COUNT) {
    *failed = "read";
    return EIO;
  }
  *failed = failure.step == STEP_EXEC && envp != NULL ? EXEC_WITH_ENVIRONMENT : step_calls[failure.step];
  return failure.error;
}

#endif
