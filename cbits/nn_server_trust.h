/* Windows' own judgement of a TLS server's certificate chain
 * (Nix.Http.SystemTrust).  Windows ships few of the roots it trusts and
 * adds each of the others when a chain that needs one is first verified
 * through it, so the roots a system store holds at any moment are not all
 * the roots the system trusts.  Only Windows builds the function. */
#ifndef NN_SERVER_TRUST_H
#define NN_SERVER_TRUST_H

#include <stddef.h>
#include <wchar.h>

/* What Windows answers of a chain. */
enum {
  /* The chain leads to a trusted root and names the host. */
  NN_SERVER_TRUSTED = 0,
  /* The chain is refused: the code is the SSL policy's error. */
  NN_SERVER_REFUSED = 1,
  /* No judgement was made: the code is GetLastError()'s. */
  NN_SERVER_UNJUDGED = 2
};

/* Judge the chain a server sent for the host it was reached as: count
 * certificates as DER, the server's own first, the i-th of lengths[i]
 * bytes.  Answers one of the outcomes above, and writes to code 0 where
 * the chain is trusted and the outcome's code otherwise.  No revocation is
 * checked.  Windows may fetch a root or an issuer's certificate over the
 * network, so the call can block.
 *
 * The trusted roots are the system's where root is NULL.  Otherwise the
 * certificate of root_length bytes at root, as DER, is the one trusted
 * root, and no system store is changed.
 *
 * Nothing the call is given is kept once it returns. */
int nn_server_trust(const unsigned char *const *certificates,
                    const size_t *lengths, size_t count, const wchar_t *host,
                    const unsigned char *root, size_t root_length,
                    unsigned long *code);

#endif
