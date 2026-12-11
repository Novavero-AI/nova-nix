/* The room a Unix socket's address has for its path. */
#ifndef NN_UNIXSOCK_H
#define NN_UNIXSOCK_H

#include <stddef.h>

/* The size of struct sockaddr_un's sun_path, which a socket's path and
 * its terminating zero must fit in: curl's Curl_unix2addr refuses a
 * longer path before it connects.  network's SockAddrUnix fails a path
 * too long for it with a call to error. */
size_t nn_unix_path_size(void);

#endif
