#if defined(__linux__)
/* glibc declares O_PATH only past POSIX. */
#define _GNU_SOURCE
#elif defined(__APPLE__)
#define _DARWIN_C_SOURCE
#elif !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_unixsock.h"
#include "nn_pipe.h"

#include <errno.h>

#if defined(_WIN32)
#include <winsock2.h>
#include <afunix.h>
#else
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <unistd.h>
#if defined(__linux__)
#include <sys/prctl.h>
#endif
#endif

size_t nn_unix_path_size(void) {
  return sizeof(((struct sockaddr_un *)0)->sun_path);
}

#if !defined(_WIN32)

/* What a way of reaching a long path answers where it cannot reach this
 * one, leaving it to the next way. */
#define NOT_THIS_WAY (-1)

int nn_unix_socket(void) {
  int fd;
#if defined(SOCK_CLOEXEC)
  fd = socket(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0);
#else
  fd = socket(AF_UNIX, SOCK_STREAM, 0);
  if (fd >= 0 && fcntl(fd, F_SETFD, FD_CLOEXEC) < 0) {
    int saved = errno;
    close(fd);
    errno = saved;
    return -1;
  }
#endif
  return fd;
}

/* ADDRESS holding PATH, of LENGTH bytes, which with its zero fits. */
static void fill_address(struct sockaddr_un *address, const char *path, size_t length) {
  memset(address, 0, sizeof *address);
  address->sun_family = AF_UNIX;
  memcpy(address->sun_path, path, length + 1);
}

/* Bind FD to ADDRESS, or connect it, making either again where a signal
 * interrupts it.  Upstream blocks in every thread the signals its signal
 * thread waits for (startSignalHandlerThread in signals.cc at 2.36.0), so
 * none of those interrupts its bind or its connect; one it leaves
 * unblocked under a handler does, as NIX_SIG_MULTI_INT is (initNix in
 * libmain/shared.cc), which upstream sends by pthread_kill to the thread
 * it means to interrupt.  A worker thread of GHC's runtime, which this
 * runs on, leaves unblocked the signals the runtime handles, so one lands
 * on whichever thread the system picks, this call's among them, and is
 * not sent to interrupt the call. */
static int operate(int fd, int connecting, const struct sockaddr_un *address) {
  int answer;
  do {
    answer = connecting ? connect(fd, (const struct sockaddr *)address, sizeof *address)
                        : bind(fd, (const struct sockaddr *)address, sizeof *address);
  } while (answer < 0 && errno == EINTR);
  return answer;
}

#if defined(__linux__)
/* Bind or connect FD by the link /proc/self/fd gives a descriptor of
 * DIRECTORY, opened as a path alone, which needs no right to read it.
 * NOT_THIS_WAY where the directory cannot be opened so, where the link
 * and NAME have no room in the address, as a long name and a descriptor
 * of several digits may not, and where the link is not there, as without
 * /proc. */
static int through_proc(int fd, int connecting, const char *directory, const char *name, int *error) {
  struct sockaddr_un address;
  int directory_fd;
  int length;
  int answer;
  int saved;

  directory_fd = open(directory, O_PATH | O_DIRECTORY | O_CLOEXEC);
  if (directory_fd < 0) {
    return NOT_THIS_WAY;
  }
  memset(&address, 0, sizeof address);
  address.sun_family = AF_UNIX;
  length = snprintf(address.sun_path, sizeof address.sun_path, "/proc/self/fd/%d/%s", directory_fd, name);
  if (length < 0 || (size_t)length + 1 >= sizeof address.sun_path) {
    close(directory_fd);
    return NOT_THIS_WAY;
  }
  answer = operate(fd, connecting, &address);
  saved = errno;
  close(directory_fd);
  if (answer == 0) {
    return NN_UNIX_DONE;
  }
  if (saved == ENOENT || saved == ENOTDIR) {
    return NOT_THIS_WAY;
  }
  *error = saved;
  return NN_UNIX_FAILED;
}
#endif

/* In the forked child: change into DIRECTORY, give FD the file name NAME,
 * of LENGTH bytes, and tell ANSWER 0, the errno of the step that failed,
 * or -1 for a name the address has no room for.  On Linux the child first
 * asks to be killed when the thread that forked it ends, as upstream's
 * child does by default, and ends without an answer where it cannot.
 * Every call here is a system call or async-signal-safe, as a child of a
 * threaded process must keep to. */
static void child_run(int fd, int connecting, const char *directory, const char *name, size_t length, int answer) {
  struct sockaddr_un address;
  int told = 0;
  ssize_t written;

#if defined(__linux__)
  if (prctl(PR_SET_PDEATHSIG, (unsigned long)SIGKILL) < 0) {
    _exit(1);
  }
#endif
  if (chdir(directory) < 0) {
    told = errno;
  } else if (length + 1 >= sizeof address.sun_path) {
    told = -1;
  } else {
    fill_address(&address, name, length);
    if (operate(fd, connecting, &address) < 0) {
      told = errno;
    }
  }
  do {
    written = write(answer, &told, sizeof told);
  } while (written < 0 && errno == EINTR);
  _exit(0);
}

/* Bind or connect FD from a child that changes into DIRECTORY first, as
 * upstream does where nothing else reaches the path.  The process is the
 * GHC runtime's, threaded, so every signal is blocked across the fork and
 * stays blocked in the child, which runs no handler of the runtime's.
 * The parent waits for the child's answer, then kills and reaps it, as
 * upstream's does. */
static int through_child(int fd, int connecting, const char *directory, const char *name, int *error) {
  int answer[2];
  size_t length = strlen(name);
  sigset_t all;
  sigset_t original;
  pid_t child;
  int told = -1;
  size_t have = 0;
  ssize_t got;
  int status;

  if (nn_cloexec_pipe(answer) < 0) {
    *error = errno;
    return NN_UNIX_PIPE_FAILED;
  }
  sigfillset(&all);
  pthread_sigmask(SIG_SETMASK, &all, &original);
  child = fork();
  if (child == 0) {
    close(answer[0]);
    child_run(fd, connecting, directory, name, length, answer[1]);
    /* Not reached: child_run ends the child.  Were it to return, the child
     * would run the parent's code below with CHILD 0, which kill takes for
     * the caller's whole process group. */
    _exit(1);
  }
  if (child < 0) {
    *error = errno;
  }
  pthread_sigmask(SIG_SETMASK, &original, NULL);
  if (child < 0) {
    close(answer[0]);
    close(answer[1]);
    return NN_UNIX_FORK_FAILED;
  }

  close(answer[1]);
  while (have < sizeof told) {
    got = read(answer[0], (char *)&told + have, sizeof told - have);
    if (got > 0) {
      have += (size_t)got;
    } else if (got == 0 || errno != EINTR) {
      break;
    }
  }
  close(answer[0]);
  kill(child, SIGKILL);
  while (waitpid(child, &status, 0) < 0 && errno == EINTR) {
  }

  if (have != sizeof told || told < 0) {
    return NN_UNIX_CHILD_FAILED;
  }
  if (told > 0) {
    *error = told;
    return NN_UNIX_FAILED;
  }
  return NN_UNIX_DONE;
}

int nn_unix_address(int fd, int connecting, const char *path, int *error) {
  struct sockaddr_un address;
  size_t length = strlen(path);
  size_t name_start = length;
  const char *name;
  char *directory;
  size_t directory_length;
  int outcome;

  if (length + 1 < sizeof address.sun_path) {
    fill_address(&address, path, length);
    if (operate(fd, connecting, &address) < 0) {
      *error = errno;
      return NN_UNIX_FAILED;
    }
    return NN_UNIX_DONE;
  }

  /* The file name and the directory as upstream's filename and
   * parent_path give them: what comes after the last slash, and what comes
   * before it, the root itself where that slash is the first byte, and
   * nothing where there is no slash. */
  while (name_start > 0 && path[name_start - 1] != '/') {
    name_start--;
  }
  name = path + name_start;
  directory_length = name_start <= 1 ? name_start : name_start - 1;
  directory = malloc(directory_length + 1);
  if (directory == NULL) {
    *error = ENOMEM;
    return NN_UNIX_FAILED;
  }
  memcpy(directory, path, directory_length);
  directory[directory_length] = '\0';

#if defined(__linux__)
  if (strlen(name) + 1 >= sizeof address.sun_path) {
    outcome = NN_UNIX_NAME_TOO_LONG;
  } else {
    outcome = through_proc(fd, connecting, directory, name, error);
  }
  if (outcome == NOT_THIS_WAY) {
    outcome = through_child(fd, connecting, directory, name, error);
  }
#else
  outcome = through_child(fd, connecting, directory, name, error);
#endif

  free(directory);
  return outcome;
}

#else /* _WIN32 */

/* The daemon on Windows serves a named pipe, which uses neither. */
int nn_unix_socket(void) {
  errno = ENOSYS;
  return -1;
}

int nn_unix_address(int fd, int connecting, const char *path, int *error) {
  (void)fd;
  (void)connecting;
  (void)path;
  *error = ENOSYS;
  return NN_UNIX_FAILED;
}

#endif
