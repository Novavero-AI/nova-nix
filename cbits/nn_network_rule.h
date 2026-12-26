/* The Windows network rule (Nix.Daemon.NetworkRule): the filters that keep
 * the build accounts of the group nixbld off the network, which a daemon
 * install adds and a daemon uninstall removes.  A build that is not
 * fixed-output runs as one of those accounts, whose sockets may not bind,
 * connect out, accept a connection or talk over the loopback interface,
 * where upstream gives such a build a private network of its own; a
 * fixed-output build runs as an account of another group and reaches the
 * network.
 *
 * The rule is a provider and a sub-layer of nova-nix's own, both persistent,
 * and at each of six layers (a connection made, a connection or datagram
 * accepted, and a local address bound, each for IPv4 and for IPv6) a pair of
 * persistent filters.  Each filter has one condition, a match of the account
 * behind the socket against a security descriptor: the engine grants the
 * match where an access check of the account's token against the descriptor
 * grants the match right.  The permit filter has the higher weight.  Its
 * descriptor denies the group first and then allows the principals that may
 * open the socket driver, so every token that holds the group, as an
 * enabled group or as a deny-only one, fails the check and is not permitted,
 * and any other token that can make a socket is.  The block filter's
 * descriptor allows those principals and then the group, so the token that
 * failed the permit's check matches it and is blocked.  A token that could
 * not open the socket driver could not make a socket, so the principals are
 * all that have a socket to block.  No address or port is named, so the
 * loopback interface is blocked too.  The permit decides only within the
 * rule's sub-layer: a block of any other sub-layer still stands.  The
 * filters persist across restarts and apply whether or not the service runs,
 * so the rule is the account's, and a service that crashes leaves it in
 * place.
 *
 * Each object has a key of its own that is fixed, so every call finds the
 * rule's objects by their keys and no other, and an object that another
 * party made is never touched.  A call that changes the engine does so in
 * one transaction, which is aborted where any part of it fails, so the rule
 * is whole or as it was.  A filter that is there under one of the rule's
 * keys but is not what an install adds (another action, layer, sub-layer,
 * weight or condition, a descriptor that differs in its owner, system access
 * list or entries, or disabled) is reported as changed, so that nothing
 * takes it for the rule.
 *
 * The provider names the service that keeps the rule, so that the engine
 * keeps its filters in force at startup only where that service starts
 * automatically: a provider whose service does not is disabled, with its
 * filters, when the engine starts.  A survey reports a disabled provider,
 * one that is not persistent or names another service, and a sub-layer of
 * another weight or provider or that is not persistent.  It reports the
 * filters of a disabled provider as they stand but for being disabled.
 *
 * The objects carry a security descriptor that gives the service's account
 * the right to read them, since the engine's default gives an account that is
 * not an administrator no more than the right to open it, and the service
 * only reads the rule.  An install checks each object's descriptor entry by
 * entry against what it writes.
 *
 * Each call answers 0, or the error of the call that failed (a Win32 error,
 * an NTSTATUS where the call is of the native interface, or an error of the
 * filtering platform, whose codes are 0x8032xxxx), with *failed naming that
 * call (a static string).  The engine is not available where the Base
 * Filtering Engine service is stopped or disabled, which makes nn_net_survey
 * fail with the error of FwpmEngineOpen0.
 *
 * Only the Windows side of the Haskell imports these calls, so they are
 * declared and defined on Windows alone, and cabal lists the file under its
 * Windows conditional. */
#ifndef NN_NETWORK_RULE_H
#define NN_NETWORK_RULE_H

#include <wchar.h>

#ifdef _WIN32

/* The layers the rule has filters in: connections made and accepted and
 * local addresses bound, each for IPv4 and for IPv6. */
#define NN_NET_LAYER_CONNECT_V4 0
#define NN_NET_LAYER_CONNECT_V6 1
#define NN_NET_LAYER_ACCEPT_V4 2
#define NN_NET_LAYER_ACCEPT_V6 3
#define NN_NET_LAYER_BIND_V4 4
#define NN_NET_LAYER_BIND_V6 5
#define NN_NET_LAYER_COUNT 6

/* The two filters of a layer: the permit that every token without the group
 * matches, and the block that every token with it does. */
#define NN_NET_ROLE_PERMIT 0
#define NN_NET_ROLE_BLOCK 1
#define NN_NET_ROLE_COUNT 2

/* The filters of the rule, numbered NN_NET_ROLE_* times NN_NET_LAYER_COUNT
 * plus NN_NET_LAYER_*, which is the index of a filter in the arrays the
 * calls below take. */
#define NN_NET_FILTER_COUNT 12

/* How a filter stands, as nn_net_survey reports it: there is none under the
 * rule's key, there is one that is what an install adds for its role, or
 * there is one that is not. */
#define NN_NET_FILTER_ABSENT 0
#define NN_NET_FILTER_STANDS 1
#define NN_NET_FILTER_CHANGED 2

/* The rule's two containers, the provider and the sub-layer, which index the
 * defects nn_net_survey reports, and what can be wrong with one of them:
 * the engine disabled the provider, which it does at startup for one whose
 * service does not start automatically; it is not persistent; it names a
 * service other than the one asked for; the sub-layer has another weight;
 * the sub-layer belongs to another provider; the descriptor of the object
 * differs from the one an install writes. */
#define NN_NET_CONTAINER_PROVIDER 0
#define NN_NET_CONTAINER_SUBLAYER 1
#define NN_NET_CONTAINER_COUNT 2
#define NN_NET_DEFECT_DISABLED 0x01
#define NN_NET_DEFECT_NOT_PERSISTENT 0x02
#define NN_NET_DEFECT_SERVICE 0x04
#define NN_NET_DEFECT_WEIGHT 0x08
#define NN_NET_DEFECT_PROVIDER 0x10
#define NN_NET_DEFECT_SECURITY 0x20

/* The room, in wide characters with the terminating NUL, of one SID in its
 * string form: more than a SID's string form has, which has at most fifteen
 * sub-authorities. */
#define NN_NET_SID_CHARS 200

/* The room, in wide characters with the terminating NUL, of a list of SIDs
 * in their string form, each followed by a semicolon but the last. */
#define NN_NET_LIST_CHARS 4096

/* Read who may open the socket driver, \Device\Afd, which every token that
 * makes a socket must be able to do: the SIDs, in the string form, that the
 * allow entries of its access list name, each once and in the list's order,
 * written to LIST, which has NN_NET_LIST_CHARS wide characters, with a
 * semicolon between two.  An entry that is inherit-only, or grants no right,
 * names no one.  A list too long for LIST, one that names no principal, one
 * that is absent (which allows every account, so names none), an allow entry
 * of a kind other than the plain one, which this cannot read, and a list
 * that does not lie in the descriptor the system gave, are errors. */
unsigned long nn_net_principals(wchar_t *list, const char **failed);

/* Look at the rule as the engine holds it: whether the provider is there
 * (*provider is 1 or 0), whether the sub-layer is (*sublayer), what is
 * wrong with each that is there (defects[NN_NET_CONTAINER_*], a set of
 * NN_NET_DEFECT_* bits, 0 for none; DEFECTS has NN_NET_CONTAINER_COUNT
 * elements), and for each filter how it stands, as NN_NET_FILTER_ABSENT,
 * NN_NET_FILTER_STANDS or NN_NET_FILTER_CHANGED in states[filter].  For a
 * filter that stands, groups[filter * NN_NET_SID_CHARS] holds the SID of the
 * group its descriptor names (the one a permit denies, the one a block
 * allows last) and lists[filter * NN_NET_LIST_CHARS] the SIDs it allows
 * besides, in the string form with a semicolon between two; for any other
 * the two are empty strings.  STATES has NN_NET_FILTER_COUNT elements,
 * GROUPS NN_NET_FILTER_COUNT * NN_NET_SID_CHARS and LISTS
 * NN_NET_FILTER_COUNT * NN_NET_LIST_CHARS.
 *
 * SERVICE is the name of the service the provider is to name.  Where READER
 * is not NULL, a SID in the string form, the access list of each object that
 * is there must be exactly what an install writes for that reader, and one
 * that is not is a filter that is changed, or the defect
 * NN_NET_DEFECT_SECURITY; reading an access list takes a right that only an
 * administrator holds, so a caller that is none passes NULL.  Nothing is
 * changed. */
unsigned long nn_net_survey(const wchar_t *reader, const wchar_t *service,
                            int *provider, int *sublayer, int *defects,
                            int *states, wchar_t *groups, wchar_t *lists,
                            const char **failed);

/* Add to the engine what the rule has not yet, in one transaction: the
 * provider, naming the service SERVICE, and the sub-layer where they are not
 * there, and each filter that has none under the rule's key, for the group
 * with the SID GROUP, in the string form, and the principals PRINCIPALS, a
 * list of SIDs in the string form with a semicolon between two, as
 * nn_net_principals writes it.  A filter whose element of REPLACE is not 0
 * (it has NN_NET_FILTER_COUNT elements) is deleted first where it is there
 * and added again in the same transaction, so that no moment has none.  Each
 * object this call makes carries an access list that gives administrators
 * and SYSTEM every right and the account with the SID READER, in the string
 * form, the right to read it.  A part that was there and is not replaced is
 * left as it is.  *provider, *sublayer and filters[filter] are 1 for each
 * part this call made where there was none and 0 for each it did not,
 * which includes a filter it replaced (FILTERS has NN_NET_FILTER_COUNT
 * elements); all are 0 where the call fails, which leaves the engine as it
 * was. */
unsigned long nn_net_add(const wchar_t *group, const wchar_t *principals,
                         const wchar_t *reader, const wchar_t *service,
                         const int *replace, int *provider, int *sublayer,
                         int *filters, const char **failed);

/* Remove from the engine, in one transaction, the filters whose element of
 * FILTERS is not 0 (it has NN_NET_FILTER_COUNT elements), then the sub-layer
 * where SUBLAYER is not 0, then the provider where PROVIDER is not 0, each by
 * the rule's key, so that nothing else is removed.  A part that is not there
 * is no failure.  Where the call fails the engine is as it was. */
unsigned long nn_net_remove(int provider, int sublayer, const int *filters,
                            const char **failed);

/* Whether the machine's setting EveryoneIncludesAnonymous, under the key of
 * the Local Security Authority, puts Everyone in the token of an anonymous
 * logon: *INCLUDED is 1 for a value other than 0, and 0 for the value 0 and
 * where the value is absent, which is the setting's default.  A value that
 * is not a DWORD, or a key that cannot be read, is an error, and FAILED names
 * the call. */
unsigned long nn_net_anonymous_includes_everyone(int *included,
                                                 const char **failed);

#endif /* _WIN32 */

#endif
