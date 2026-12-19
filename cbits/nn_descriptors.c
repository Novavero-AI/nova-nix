/* glibc declares syscall only past strict C99. */
#define _GNU_SOURCE

#include "nn_descriptors.h"

#ifndef _WIN32

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <sys/resource.h>
#include <sys/types.h>
#include <unistd.h>

#if defined(__linux__)
#include <stdint.h>
#include <sys/syscall.h>
#elif defined(__APPLE__)
#include <libproc.h>
#endif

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
 * keeps, so a full listing always names some to close. */
#define LISTING_COUNT 256
#endif

int nn_descriptor_top(void) {
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur != RLIM_INFINITY &&
      limit.rlim_cur < (rlim_t)INT_MAX) {
    return (int)limit.rlim_cur;
  }
  return CLOSE_FALLBACK_TOP;
}

/* Count one more call in *CALLS, which stops at the largest int rather
 * than overflow. */
static void count_call(int *calls) {
  if (*calls < INT_MAX) {
    (*calls)++;
  }
}

#if defined(__linux__)
#if defined(SYS_close_range)
/* Close every descriptor from FIRST to LAST in one call, counted in
 * *CALLS where it succeeds.  Answers 0, or -1 where the kernel refuses
 * it, as before Linux 5.9 or under a container's filter. */
static int close_range_counted(unsigned int first, unsigned int last, int *calls) {
  if (syscall(SYS_close_range, first, last, 0U) != 0) {
    return -1;
  }
  count_call(calls);
  return 0;
}
#endif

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
 * names, each as it is read and counted in *CALLS.  The directory names
 * the descriptors in order of their numbers, and a read goes on from the
 * number past the last one the read before it gave, so closing those
 * already read hides none of the rest, and one pass over it closes every
 * one.  The entries are read with the system call into the child's stack,
 * as opendir, which allocates, cannot be called here.  Answers 0, or -1
 * where the directory cannot be read, as where /proc is not mounted. */
static int close_listed(int keep, int *calls) {
  union directory_entries entries;
  long got;
  int directory = open(DESCRIPTOR_DIRECTORY, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (directory < 0) {
    return -1;
  }
  while ((got = syscall(SYS_getdents64, directory, entries.bytes, sizeof entries.bytes)) > 0) {
    long at = 0;
    while (at < got) {
      const struct directory_entry *entry = (const struct directory_entry *)(entries.bytes + at);
      int fd = descriptor_named(entry->name);
      if (fd >= 3 && fd != keep && fd != directory) {
        close(fd);
        count_call(calls);
      }
      at += entry->length;
    }
  }
  close(directory);
  return got < 0 ? -1 : 0;
}
#elif defined(__APPLE__)
/* Close every descriptor from 3 up but KEEP that the kernel lists as this
 * process's, each close counted in *CALLS.  A listing names as many of
 * the open descriptors as it has room for, so one with room to spare
 * names every one, and after a full one, once what it named is closed,
 * the rest are listed again.  proc_pidinfo only makes the system call,
 * taking no lock and allocating nothing, and the listing is in the
 * child's stack.  Answers 0, or -1 where the kernel gives no listing. */
static int close_listed(int keep, int *calls) {
  struct proc_fdinfo listed[LISTING_COUNT];
  pid_t self = getpid();
  int count;
  do {
    int got;
    int i;
    /* libproc answers 0 for a call that failed, with errno set. */
    errno = 0;
    got = proc_pidinfo(self, PROC_PIDLISTFDS, 0, listed, (int)sizeof listed);
    if (got <= 0) {
      return errno == 0 ? 0 : -1;
    }
    count = got / (int)sizeof listed[0];
    for (i = 0; i < count; i++) {
      if (listed[i].proc_fd >= 3 && listed[i].proc_fd != keep) {
        close(listed[i].proc_fd);
        count_call(calls);
      }
    }
  } while (count == LISTING_COUNT);
  return 0;
}
#endif

int nn_close_extra_fds(int keep, int top) {
  int calls = 0;
  int fd;
#if defined(__linux__) && defined(SYS_close_range)
  if (keep < 3 ? close_range_counted(3U, ~0U, &calls) == 0
               : (keep == 3 || close_range_counted(3U, (unsigned int)keep - 1U, &calls) == 0) &&
                     close_range_counted((unsigned int)keep + 1U, ~0U, &calls) == 0) {
    return calls;
  }
#endif
#if defined(__linux__) || defined(__APPLE__)
  if (close_listed(keep, &calls) == 0) {
    return calls;
  }
#endif
  for (fd = 3; fd < top; fd++) {
    if (fd != keep) {
      close(fd);
      count_call(&calls);
    }
  }
  return calls;
}

#endif
