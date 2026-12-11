#if !defined(__APPLE__) && !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include "nn_unixsock.h"

#if defined(_WIN32)
#include <winsock2.h>
#include <afunix.h>
#else
#include <sys/un.h>
#endif

size_t nn_unix_path_size(void) {
  return sizeof(((struct sockaddr_un *)0)->sun_path);
}
