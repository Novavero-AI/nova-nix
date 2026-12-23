#ifdef _WIN32
/* A chain engine's exclusive root is Windows 7's, and the toolchains'
 * default version may be older, so the version is told before any header
 * names it.  CERT_CHAIN_PARA has its time limit only where the second is
 * defined. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0601
#endif
#define CERT_CHAIN_PARA_HAS_EXTRA_FIELDS
#endif

#include "nn_server_trust.h"

#ifdef _WIN32

#include <windows.h>
#include <wincrypt.h>
#include <string.h>

/* The longest Windows waits for one URL it retrieves while it builds a
 * chain. */
#define URL_RETRIEVAL_TIMEOUT_MS 15000

/* Add a certificate's DER to a store, giving its context where asked for,
 * which the caller frees.  Answers FALSE with GetLastError() set. */
static BOOL add_certificate(HCERTSTORE store, const unsigned char *der,
                            size_t length, PCCERT_CONTEXT *context) {
  if (length > MAXDWORD) {
    SetLastError(ERROR_INVALID_PARAMETER);
    return FALSE;
  }
  return CertAddEncodedCertificateToStore(store, X509_ASN_ENCODING, der,
                                          (DWORD)length, CERT_STORE_ADD_ALWAYS,
                                          context);
}

/* A store in memory, or NULL with GetLastError() set. */
static HCERTSTORE memory_store(void) {
  return CertOpenStore(CERT_STORE_PROV_MEMORY, 0, 0, 0, NULL);
}

int nn_server_trust(const unsigned char *const *certificates,
                    const size_t *lengths, size_t count, const wchar_t *host,
                    const unsigned char *root, size_t root_length,
                    unsigned long *code) {
  HCERTSTORE sent = NULL;
  HCERTSTORE roots = NULL;
  /* NULL is the current user's engine, which trusts the system's roots. */
  HCERTCHAINENGINE engine = NULL;
  PCCERT_CONTEXT server = NULL;
  PCCERT_CHAIN_CONTEXT chain = NULL;
  char server_authentication[] = szOID_PKIX_KP_SERVER_AUTH;
  LPSTR usages[] = {server_authentication};
  CERT_CHAIN_PARA sought;
  SSL_EXTRA_CERT_CHAIN_POLICY_PARA ssl;
  CERT_CHAIN_POLICY_PARA policy;
  CERT_CHAIN_POLICY_STATUS status;
  int outcome = NN_SERVER_UNJUDGED;
  size_t i;

  if (count == 0) {
    *code = ERROR_INVALID_PARAMETER;
    return NN_SERVER_UNJUDGED;
  }

  sent = memory_store();
  if (sent == NULL) {
    goto failed;
  }
  for (i = 0; i < count; i++) {
    if (!add_certificate(sent, certificates[i], lengths[i],
                         i == 0 ? &server : NULL)) {
      goto failed;
    }
  }

  if (root != NULL) {
    CERT_CHAIN_ENGINE_CONFIG config;
    roots = memory_store();
    if (roots == NULL ||
        !add_certificate(roots, root, root_length, NULL)) {
      goto failed;
    }
    memset(&config, 0, sizeof(config));
    config.cbSize = sizeof(config);
    config.hExclusiveRoot = roots;
    if (!CertCreateCertificateChainEngine(&config, &engine)) {
      goto failed;
    }
  }

  memset(&sought, 0, sizeof(sought));
  sought.cbSize = sizeof(sought);
  sought.RequestedUsage.dwType = USAGE_MATCH_TYPE_AND;
  sought.RequestedUsage.Usage.cUsageIdentifier = 1;
  sought.RequestedUsage.Usage.rgpszUsageIdentifier = usages;
  sought.dwUrlRetrievalTimeout = URL_RETRIEVAL_TIMEOUT_MS;
  if (!CertGetCertificateChain(engine, server, NULL, sent, &sought, 0, NULL,
                               &chain)) {
    goto failed;
  }

  memset(&ssl, 0, sizeof(ssl));
  ssl.cbSize = sizeof(ssl);
  ssl.dwAuthType = AUTHTYPE_SERVER;
  /* The structure's field is not const, and the call only reads it. */
  ssl.pwszServerName = (wchar_t *)host;
  memset(&policy, 0, sizeof(policy));
  policy.cbSize = sizeof(policy);
  policy.pvExtraPolicyPara = &ssl;
  memset(&status, 0, sizeof(status));
  status.cbSize = sizeof(status);
  if (!CertVerifyCertificateChainPolicy(CERT_CHAIN_POLICY_SSL, chain, &policy,
                                        &status)) {
    goto failed;
  }
  *code = status.dwError;
  outcome = status.dwError == 0 ? NN_SERVER_TRUSTED : NN_SERVER_REFUSED;
  goto released;

failed:
  *code = GetLastError();
released:
  if (chain != NULL) {
    CertFreeCertificateChain(chain);
  }
  if (engine != NULL) {
    CertFreeCertificateChainEngine(engine);
  }
  if (server != NULL) {
    CertFreeCertificateContext(server);
  }
  if (roots != NULL) {
    CertCloseStore(roots, 0);
  }
  if (sent != NULL) {
    CertCloseStore(sent, 0);
  }
  return outcome;
}

#endif /* _WIN32 */
