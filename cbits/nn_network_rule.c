#ifdef _WIN32
/* The filtering platform's calls are Windows Vista's, which is the oldest
 * version that has the headers' declarations of them, and the toolchains'
 * default may be older, so the version is told before any header names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#ifndef NTDDI_VERSION
#define NTDDI_VERSION 0x06000000
#endif
#endif

#include "nn_network_rule.h"

#ifdef _WIN32

#include <winsock2.h>
#include <ws2tcpip.h>
#include <windows.h>
#include <rpc.h>
#include <sddl.h>
#include <fwpmu.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

/* The Windows SDK's names for the flags of the engine's objects and for the
 * rights its access lists grant, each defined here only where the
 * toolchain's headers lack it: the flag that keeps a provider, a sub-layer
 * or a filter across restarts, the flag the engine sets on a provider it
 * disabled, the flag of a filter that is set aside, the flag that makes a
 * filter's permit one no later sub-layer may block, the right to read an
 * object, the right that makes a condition on an account match (the SDDL
 * right CC of the descriptors below is that bit). */
#ifndef FWP_ACTRL_MATCH_FILTER
#define FWP_ACTRL_MATCH_FILTER 0x00000001UL
#endif
#ifndef FWPM_PROVIDER_FLAG_PERSISTENT
#define FWPM_PROVIDER_FLAG_PERSISTENT 0x00000001UL
#endif
#ifndef FWPM_PROVIDER_FLAG_DISABLED
#define FWPM_PROVIDER_FLAG_DISABLED 0x00000010UL
#endif
#ifndef FWPM_SUBLAYER_FLAG_PERSISTENT
#define FWPM_SUBLAYER_FLAG_PERSISTENT 0x00000001UL
#endif
#ifndef FWPM_FILTER_FLAG_PERSISTENT
#define FWPM_FILTER_FLAG_PERSISTENT 0x00000001UL
#endif
#ifndef FWPM_FILTER_FLAG_DISABLED
#define FWPM_FILTER_FLAG_DISABLED 0x00000020UL
#endif
#ifndef FWPM_FILTER_FLAG_CLEAR_ACTION_RIGHT
#define FWPM_FILTER_FLAG_CLEAR_ACTION_RIGHT 0x00000008UL
#endif
#ifndef FWPM_ACTRL_READ
#define FWPM_ACTRL_READ 0x00000080UL
#endif

/* The weight of the rule's sub-layer, the highest a sub-layer can have, and
 * the weights of its filters, which are ranges: a filter of a higher range
 * is evaluated before one of a lower, so a token that the permit matches is
 * decided before the block is looked at.  Sub-layers are evaluated from the
 * highest weight, and a hard permit (a permit no later sub-layer may block)
 * of one evaluated before this would win over its block, so the rule takes
 * the top weight, which puts it ahead of every sub-layer but one of the same
 * weight, whose order against this is not documented.  A block in it stands
 * against every permit that is not a hard one, and the filters do not make
 * one. */
#define SUBLAYER_WEIGHT 0xFFFF
#define PERMIT_WEIGHT 15
#define BLOCK_WEIGHT 14

/* The objects of the rule, numbered as nn_net_survey's callers number them
 * inside this file: the provider (0), the sub-layer (1) and then each
 * filter by its number (2 and on). */
#define OBJECT_PROVIDER 0
#define OBJECT_SUBLAYER 1
#define OBJECT_FIRST_FILTER 2

/* The room the security descriptor text of an object takes besides the SID
 * of the reader in it. */
#define OBJECT_SDDL_CHARS 512

/* The bytes of a SID before its sub-authorities: the revision, their count
 * and the identifier authority. */
#define SID_HEADER_BYTES 8

/* The errors of the filtering platform that say what is asked for is not
 * there, in any of its forms, and that it is there already.  The
 * toolchains' headers do not all carry them. */
#define ENGINE_ALREADY_EXISTS 0x80320009UL
#define ENGINE_FILTER_NOT_FOUND 0x80320003UL
#define ENGINE_PROVIDER_NOT_FOUND 0x80320005UL
#define ENGINE_SUBLAYER_NOT_FOUND 0x80320007UL
#define ENGINE_NOT_FOUND 0x80320008UL

/* The text a condition's descriptor is made from: the owner is the local
 * service; the entry that denies the group, where the role is the permit's,
 * comes first; each principal has an entry that allows it the match right;
 * the entry that allows the group, where the role is the block's, comes
 * last.  The descriptor has no system access list, and so no mandatory
 * label: the engine refuses a filter whose condition's descriptor has one,
 * of any level, with ERROR_NOT_SUPPORTED. */
static const wchar_t descriptor_head[] = L"O:LSD:";
static const wchar_t deny_head[] = L"(D;;CC;;;";
static const wchar_t allow_head[] = L"(A;;CC;;;";
static const wchar_t entry_tail[] = L")";

/* The SIDs a descriptor of the rule names besides the group and the
 * principals: the local service that owns a condition's descriptor, and
 * administrators and SYSTEM, which an object's descriptor gives every
 * right. */
static const wchar_t sid_local_service[] = L"S-1-5-19";
static const wchar_t sid_administrators[] = L"S-1-5-32-544";
static const wchar_t sid_system[] = L"S-1-5-18";

/* The text of the descriptor of each object the rule makes: protected,
 * giving administrators and SYSTEM every right, and the reader the right to
 * read; the SID of the reader goes between the two parts. */
static const wchar_t object_head[] = L"D:P(A;;GA;;;BA)(A;;GA;;;SY)(A;;0x80;;;";
static const wchar_t object_tail[] = L")";

/* The names the rule's objects have in tools that list the engine's. */
static const wchar_t rule_name[] = L"nova-nix build accounts network rule";
static const wchar_t *const filter_names[NN_NET_FILTER_COUNT] = {
    L"nova-nix build accounts network rule: outgoing IPv4 connections, "
    L"permit",
    L"nova-nix build accounts network rule: outgoing IPv6 connections, "
    L"permit",
    L"nova-nix build accounts network rule: incoming IPv4 connections, "
    L"permit",
    L"nova-nix build accounts network rule: incoming IPv6 connections, "
    L"permit",
    L"nova-nix build accounts network rule: local IPv4 addresses bound, "
    L"permit",
    L"nova-nix build accounts network rule: local IPv6 addresses bound, "
    L"permit",
    L"nova-nix build accounts network rule: outgoing IPv4 connections, block",
    L"nova-nix build accounts network rule: outgoing IPv6 connections, block",
    L"nova-nix build accounts network rule: incoming IPv4 connections, block",
    L"nova-nix build accounts network rule: incoming IPv6 connections, "
    L"block",
    L"nova-nix build accounts network rule: local IPv4 addresses bound, "
    L"block",
    L"nova-nix build accounts network rule: local IPv6 addresses bound, "
    L"block"};

/* The text of a macro's expansion, as a string literal. */
#define TEXT_OF(value) #value
#define EXPANDED_TEXT_OF(value) TEXT_OF(value)

/* What the call that adds each filter is named when it fails: the engine's
 * error does not say which filter it refused, so the name gives its role, its
 * layer and its weight, in the order of the filters' numbers. */
#define ADD_CALL(role, layer, weight) \
  "FwpmFilterAdd0 for the " role " filter at " layer ", weight " \
      EXPANDED_TEXT_OF(weight)
static const char *const add_calls[NN_NET_FILTER_COUNT] = {
    ADD_CALL("permit", "FWPM_LAYER_ALE_AUTH_CONNECT_V4", PERMIT_WEIGHT),
    ADD_CALL("permit", "FWPM_LAYER_ALE_AUTH_CONNECT_V6", PERMIT_WEIGHT),
    ADD_CALL("permit", "FWPM_LAYER_ALE_AUTH_RECV_ACCEPT_V4", PERMIT_WEIGHT),
    ADD_CALL("permit", "FWPM_LAYER_ALE_AUTH_RECV_ACCEPT_V6", PERMIT_WEIGHT),
    ADD_CALL("permit", "FWPM_LAYER_ALE_RESOURCE_ASSIGNMENT_V4", PERMIT_WEIGHT),
    ADD_CALL("permit", "FWPM_LAYER_ALE_RESOURCE_ASSIGNMENT_V6", PERMIT_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_AUTH_CONNECT_V4", BLOCK_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_AUTH_CONNECT_V6", BLOCK_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_AUTH_RECV_ACCEPT_V4", BLOCK_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_AUTH_RECV_ACCEPT_V6", BLOCK_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_RESOURCE_ASSIGNMENT_V4", BLOCK_WEIGHT),
    ADD_CALL("block", "FWPM_LAYER_ALE_RESOURCE_ASSIGNMENT_V6", BLOCK_WEIGHT)};

/* The keys of the rule's provider, sub-layer and filters, which are fixed,
 * so that the rule's objects are found by them and by nothing else. */
static const GUID provider_key = {
    0x8BD7EEB1,
    0x4951,
    0x4920,
    {0x85, 0x22, 0xDD, 0x0A, 0x43, 0xA5, 0x84, 0x0C}};
static const GUID sublayer_key = {
    0x4877A5CE,
    0x2B9E,
    0x4CC8,
    {0xB5, 0xB4, 0x8C, 0xAB, 0x9D, 0x27, 0xC0, 0x1E}};
static const GUID filter_keys[NN_NET_FILTER_COUNT] = {
    {0x49C668FE,
     0xD682,
     0x4F63,
     {0xA7, 0xF9, 0x97, 0x92, 0x42, 0xAB, 0x68, 0x8F}},
    {0x2B194A9A,
     0x1B67,
     0x4F8B,
     {0xA4, 0x76, 0xD5, 0x1C, 0x7A, 0x33, 0x34, 0xB9}},
    {0xF15381AC,
     0x3380,
     0x49FE,
     {0xB0, 0x60, 0xAA, 0x83, 0x0E, 0xEE, 0x55, 0x2B}},
    {0x5E7EC84F,
     0x0913,
     0x46B2,
     {0xA0, 0x85, 0xFB, 0xE5, 0xD1, 0xDC, 0x76, 0x05}},
    {0xE620371C,
     0x9F5B,
     0x4B2C,
     {0x92, 0x9F, 0xB8, 0xE1, 0x8A, 0x82, 0x70, 0x5B}},
    {0x151E4B5C,
     0x9550,
     0x42AA,
     {0xAA, 0xCA, 0xBD, 0x0B, 0x3F, 0x97, 0xC7, 0xBB}},
    {0x4D117BC2,
     0x7091,
     0x4CC4,
     {0x8F, 0x60, 0xD5, 0xB9, 0x48, 0x43, 0x5C, 0x29}},
    {0x2D69B59F,
     0x1C4E,
     0x4A27,
     {0xB2, 0x21, 0xAC, 0xDA, 0x53, 0xD9, 0x3E, 0xC7}},
    {0x7F66745D,
     0x274F,
     0x4515,
     {0xAD, 0x3E, 0xFD, 0x73, 0xE8, 0x07, 0xBD, 0x49}},
    {0xD51670E0,
     0x3A15,
     0x4DE2,
     {0xB4, 0xDF, 0xD6, 0xE9, 0x71, 0x1B, 0xF6, 0x81}},
    {0xE96FCE72,
     0x1428,
     0x496C,
     {0xAA, 0x47, 0xAF, 0x04, 0xDD, 0x2D, 0xC9, 0x35}},
    {0x985BD213,
     0x779F,
     0x48C9,
     {0xAF, 0xC4, 0xE1, 0xB0, 0xE1, 0x15, 0x46, 0x87}}};

/* The engine's layers where a socket's use is authorised, in the order of
 * the NN_NET_LAYER_ codes: a connection made, a connection or datagram
 * accepted, and a local address assigned to a socket, which a bind and an
 * implicit bind both go through.  And the condition that names the account
 * behind a socket.  The toolchains' headers do not carry these. */
static const GUID layer_keys[NN_NET_LAYER_COUNT] = {
    {0xC38D57D1,
     0x05A7,
     0x4C33,
     {0x90, 0x4F, 0x7F, 0xBC, 0xEE, 0xE6, 0x0E, 0x82}},
    {0x4A72393B,
     0x319F,
     0x44BC,
     {0x84, 0xC3, 0xBA, 0x54, 0xDC, 0xB3, 0xB6, 0xB4}},
    {0xE1CD9FE7,
     0xF4B5,
     0x4273,
     {0x96, 0xC0, 0x59, 0x2E, 0x48, 0x7B, 0x86, 0x50}},
    {0xA3B42C97,
     0x9F04,
     0x4672,
     {0xB8, 0x7E, 0xCE, 0xE9, 0xC4, 0x83, 0x25, 0x7F}},
    {0x1247D66D,
     0x0B60,
     0x4A15,
     {0x8D, 0x44, 0x71, 0x55, 0xD0, 0xF5, 0x3A, 0x0C}},
    {0x55A650E1,
     0x5F0A,
     0x4ECA,
     {0xA6, 0x53, 0x88, 0xF5, 0x3B, 0x26, 0xAA, 0x8C}}};
static const GUID condition_user = {
    0xAF043A0A,
    0xB34D,
    0x4F86,
    {0x97, 0x9C, 0xC9, 0x03, 0x71, 0xAF, 0x6E, 0x66}};

/* The role and the layer of a filter, from its number. */
static int role_of(int filter) { return filter / NN_NET_LAYER_COUNT; }
static int layer_of(int filter) { return filter % NN_NET_LAYER_COUNT; }

/* The key of an object, from its number: the provider, the sub-layer or a
 * filter. */
static const GUID *object_key(int object) {
  if (object == OBJECT_PROVIDER) {
    return &provider_key;
  }
  if (object == OBJECT_SUBLAYER) {
    return &sublayer_key;
  }
  return &filter_keys[object - OBJECT_FIRST_FILTER];
}

/* ------------------------------------------------------------------ */
/* The engine                                                          */
/* ------------------------------------------------------------------ */

/* Whether ERROR says that what was asked for is not in the engine. */
static int is_absent(unsigned long error) {
  return error == ENGINE_FILTER_NOT_FOUND ||
         error == ENGINE_PROVIDER_NOT_FOUND ||
         error == ENGINE_SUBLAYER_NOT_FOUND || error == ENGINE_NOT_FOUND;
}

/* Open a session with the filter engine. */
static unsigned long engine_open(HANDLE *engine, const char **failed) {
  unsigned long error =
      FwpmEngineOpen0(NULL, RPC_C_AUTHN_WINNT, NULL, NULL, engine);
  if (error != ERROR_SUCCESS) {
    *engine = NULL;
    *failed = "FwpmEngineOpen0";
  }
  return error;
}

/* Begin a transaction, which the session's changes are made in and which
 * commits them together. */
static unsigned long engine_begin(HANDLE engine, const char **failed) {
  unsigned long error = FwpmTransactionBegin0(engine, 0);
  if (error != ERROR_SUCCESS) {
    *failed = "FwpmTransactionBegin0";
  }
  return error;
}

/* Commit the transaction, or abort it where ERROR says something failed in
 * it or the commit fails, so that none of it is kept; answer the error. */
static unsigned long engine_finish(HANDLE engine, unsigned long error,
                                   const char **failed) {
  if (error == ERROR_SUCCESS) {
    error = FwpmTransactionCommit0(engine);
    if (error != ERROR_SUCCESS) {
      *failed = "FwpmTransactionCommit0";
    }
  }
  if (error != ERROR_SUCCESS) {
    FwpmTransactionAbort0(engine);
  }
  return error;
}

/* ------------------------------------------------------------------ */
/* Reading access lists                                                */
/* ------------------------------------------------------------------ */

/* A walk over the entries of an access list that lies in a buffer of known
 * extent: where the next entry starts, where the list ends and how many
 * entries are left.  A list or an entry that does not lie wholly in the
 * buffer, or is not aligned for what it holds, is malformed, so nothing past
 * what the system gave is read. */
struct acl_walk {
  const BYTE *next;
  const BYTE *end;
  WORD left;
};

enum walk_step { WALK_ENTRY, WALK_END, WALK_MALFORMED };

/* Start a walk over ACL, which is to lie before LIMIT.  Answers 1, or 0 where
 * the list is not wholly inside. */
static int walk_start(struct acl_walk *walk, const ACL *acl,
                      const BYTE *limit) {
  const BYTE *start = (const BYTE *)acl;

  if (acl == NULL || start > limit || (size_t)(limit - start) < sizeof(ACL) ||
      (uintptr_t)start % sizeof(DWORD) != 0 || acl->AclSize < sizeof(ACL) ||
      acl->AclSize > (size_t)(limit - start)) {
    return 0;
  }
  walk->next = start + sizeof(ACL);
  walk->end = start + acl->AclSize;
  walk->left = acl->AceCount;
  return 1;
}

/* Take the next entry of the walk, which is a header and whatever follows
 * it in the entry's size, into *ENTRY. */
static enum walk_step walk_next(struct acl_walk *walk,
                                const ACCESS_ALLOWED_ACE **entry) {
  const ACE_HEADER *header;

  if (walk->left == 0) {
    return WALK_END;
  }
  if ((size_t)(walk->end - walk->next) < sizeof(ACE_HEADER) ||
      (uintptr_t)walk->next % sizeof(DWORD) != 0) {
    return WALK_MALFORMED;
  }
  header = (const ACE_HEADER *)walk->next;
  if (header->AceSize < sizeof(ACE_HEADER) ||
      header->AceSize % sizeof(DWORD) != 0 ||
      header->AceSize > (size_t)(walk->end - walk->next)) {
    return WALK_MALFORMED;
  }
  *entry = (const ACCESS_ALLOWED_ACE *)header;
  walk->next += header->AceSize;
  walk->left--;
  return WALK_ENTRY;
}

/* The SID that starts at AT, if it lies wholly before END and is valid, or
 * NULL. */
static PSID sid_within(const BYTE *at, const BYTE *end) {
  size_t room;

  if (at == NULL || at > end || (uintptr_t)at % sizeof(DWORD) != 0) {
    return NULL;
  }
  room = (size_t)(end - at);
  if (room < SID_HEADER_BYTES ||
      SID_HEADER_BYTES +
              (size_t)((const SID *)at)->SubAuthorityCount * sizeof(DWORD) >
          room) {
    return NULL;
  }
  return IsValidSid((PSID)at) ? (PSID)at : NULL;
}

/* The SID of an entry of the plain allow or deny type, or NULL where it does
 * not lie in the entry's size or is not valid. */
static PSID entry_sid(const ACCESS_ALLOWED_ACE *entry) {
  const BYTE *start = (const BYTE *)entry;

  if (entry->Header.AceSize < offsetof(ACCESS_ALLOWED_ACE, SidStart)) {
    return NULL;
  }
  return sid_within(start + offsetof(ACCESS_ALLOWED_ACE, SidStart),
                    start + entry->Header.AceSize);
}

/* Whether SID is the one that TEXT, a SID in its string form, writes. */
static int sid_is(PSID sid, const wchar_t *text) {
  PSID wanted = NULL;
  int same;

  if (!ConvertStringSidToSidW(text, &wanted)) {
    return 0;
  }
  same = EqualSid(sid, wanted) ? 1 : 0;
  LocalFree(wanted);
  return same;
}

/* Whether the LENGTH characters at TEXT are fit to be a SID in its string
 * form: only the characters a SID is written with, so that putting them in
 * the text of a descriptor can neither add an entry nor end one. */
static int is_sid_text(const wchar_t *text, size_t length) {
  size_t index;

  if (length == 0 || length >= NN_NET_SID_CHARS) {
    return 0;
  }
  for (index = 0; index < length; index++) {
    wchar_t c = text[index];
    if (!((c >= L'0' && c <= L'9') || (c >= L'A' && c <= L'Z') ||
          (c >= L'a' && c <= L'z') || c == L'-')) {
      return 0;
    }
  }
  return 1;
}

/* Write the string form of SID to OUT, which has NN_NET_SID_CHARS wide
 * characters.  Answers 0 or the error, naming the call in *FAILED. */
static unsigned long sid_text(PSID sid, wchar_t *out, const char **failed) {
  wchar_t *text = NULL;
  size_t length;

  if (!ConvertSidToStringSidW(sid, &text)) {
    *failed = "ConvertSidToStringSidW";
    return GetLastError();
  }
  length = wcslen(text);
  if (length >= NN_NET_SID_CHARS) {
    LocalFree(text);
    *failed = "the string form of a SID";
    return ERROR_INSUFFICIENT_BUFFER;
  }
  memcpy(out, text, (length + 1) * sizeof(wchar_t));
  LocalFree(text);
  return ERROR_SUCCESS;
}

/* Append TEXT, a SID in its string form, to LIST after a semicolon where it
 * has an entry, unless it names the SID already.  Answers 0, or 1 where the
 * list has no room. */
static int list_append(wchar_t *list, const wchar_t *text) {
  size_t used = wcslen(list);
  size_t length = wcslen(text);
  const wchar_t *seen = list;

  while (seen != NULL && *seen != L'\0') {
    const wchar_t *end = wcschr(seen, L';');
    size_t span = end != NULL ? (size_t)(end - seen) : wcslen(seen);
    if (span == length && wcsncmp(seen, text, length) == 0) {
      return 0;
    }
    seen = end != NULL ? end + 1 : NULL;
  }
  if (used + length + 2 > NN_NET_LIST_CHARS) {
    return 1;
  }
  if (used > 0) {
    list[used++] = L';';
  }
  memcpy(list + used, text, (length + 1) * sizeof(wchar_t));
  return 0;
}

/* Whether an entry's type allows rights in a form other than the plain one,
 * which the principals of an access list are not read from. */
static int is_other_allow_type(BYTE type) {
  return type == ACCESS_ALLOWED_COMPOUND_ACE_TYPE ||
         type == ACCESS_ALLOWED_OBJECT_ACE_TYPE ||
         type == ACCESS_ALLOWED_CALLBACK_ACE_TYPE ||
         type == ACCESS_ALLOWED_CALLBACK_OBJECT_ACE_TYPE;
}

/* ------------------------------------------------------------------ */
/* Who may make a socket                                               */
/* ------------------------------------------------------------------ */

/* The native interface's calls, which the system's own library exports and
 * the toolchains' headers do not all declare, and the shapes they take. */
typedef struct {
  unsigned short length;
  unsigned short maximum_length;
  wchar_t *buffer;
} native_string;

typedef struct {
  unsigned long length;
  HANDLE root;
  native_string *name;
  unsigned long attributes;
  void *descriptor;
  void *quality;
} native_attributes;

typedef struct {
  long status;
  ULONG_PTR information;
} native_status;

typedef long(NTAPI *native_open_file)(HANDLE *, ACCESS_MASK,
                                      native_attributes *, native_status *,
                                      ULONG, ULONG);

/* The case-insensitive attribute of an object name, and the sharing a file
 * open that changes nothing takes. */
#define NATIVE_CASE_INSENSITIVE 0x40UL
#define NATIVE_SHARE_ALL 0x7UL

/* The socket driver's device, which every token that makes a socket opens. */
static const wchar_t socket_device[] = L"\\Device\\Afd";

/* Look up the native call that opens a file by its object name, or NULL. */
static native_open_file find_open_file(void) {
  HMODULE library = GetModuleHandleW(L"ntdll.dll");
  FARPROC found;

  if (library == NULL) {
    return NULL;
  }
  found = GetProcAddress(library, "NtOpenFile");
  return (native_open_file)(void (*)(void))found;
}

/* Read the principals the allow entries of ACL name, which lies before
 * LIMIT, into LIST.  Answers 0, or the error naming what could not be read
 * in *FAILED. */
static unsigned long read_principals(wchar_t *list, const ACL *acl,
                                     const BYTE *limit, const char **failed) {
  struct acl_walk walk;
  const ACCESS_ALLOWED_ACE *entry = NULL;
  enum walk_step step;
  wchar_t text[NN_NET_SID_CHARS];
  unsigned long error;
  PSID sid;

  if (!walk_start(&walk, acl, limit)) {
    *failed =
        "the access list of \\Device\\Afd, which is not in its descriptor";
    return ERROR_INVALID_ACL;
  }
  while ((step = walk_next(&walk, &entry)) == WALK_ENTRY) {
    if ((entry->Header.AceFlags & INHERIT_ONLY_ACE) != 0) {
      continue;
    }
    if (is_other_allow_type(entry->Header.AceType)) {
      *failed =
          "an entry of the access list of \\Device\\Afd of a kind that is read "
          "by no one";
      return ERROR_NOT_SUPPORTED;
    }
    if (entry->Header.AceType != ACCESS_ALLOWED_ACE_TYPE || entry->Mask == 0) {
      continue;
    }
    sid = entry_sid(entry);
    if (sid == NULL) {
      *failed = "an entry of the access list of \\Device\\Afd, whose SID is "
                "not valid";
      return ERROR_INVALID_SID;
    }
    error = sid_text(sid, text, failed);
    if (error != ERROR_SUCCESS) {
      return error;
    }
    if (list_append(list, text) != 0) {
      *failed = "the list of the principals of \\Device\\Afd";
      return ERROR_INSUFFICIENT_BUFFER;
    }
  }
  if (step == WALK_MALFORMED) {
    *failed = "the access list of \\Device\\Afd, which is malformed";
    return ERROR_INVALID_ACL;
  }
  if (list[0] == L'\0') {
    *failed = "the access list of \\Device\\Afd, which allows no one";
    return ERROR_NOT_FOUND;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_net_principals(wchar_t *list, const char **failed) {
  native_open_file open_file = find_open_file();
  native_string name;
  native_attributes attributes;
  native_status status;
  HANDLE device = NULL;
  SECURITY_DESCRIPTOR *descriptor = NULL;
  DWORD needed = 0;
  BOOL present = FALSE;
  BOOL defaulted = FALSE;
  PACL acl = NULL;
  unsigned long error = ERROR_SUCCESS;
  long opened;

  *failed = NULL;
  list[0] = L'\0';
  if (open_file == NULL) {
    *failed = "the lookup of NtOpenFile";
    return ERROR_PROC_NOT_FOUND;
  }
  name.length = (unsigned short)(wcslen(socket_device) * sizeof(wchar_t));
  name.maximum_length = name.length;
  name.buffer = (wchar_t *)socket_device;
  memset(&attributes, 0, sizeof attributes);
  attributes.length = sizeof attributes;
  attributes.name = &name;
  attributes.attributes = NATIVE_CASE_INSENSITIVE;
  memset(&status, 0, sizeof status);
  opened = open_file(&device, READ_CONTROL, &attributes, &status,
                     NATIVE_SHARE_ALL, 0);
  if (opened < 0) {
    *failed = "NtOpenFile of \\Device\\Afd";
    return (unsigned long)opened;
  }
  if (GetKernelObjectSecurity(device, DACL_SECURITY_INFORMATION, NULL, 0,
                              &needed) ||
      GetLastError() != ERROR_INSUFFICIENT_BUFFER ||
      needed < sizeof(SECURITY_DESCRIPTOR_RELATIVE)) {
    *failed = "GetKernelObjectSecurity of \\Device\\Afd";
    error = GetLastError();
    CloseHandle(device);
    return error != ERROR_SUCCESS ? error : ERROR_INVALID_DATA;
  }
  descriptor = (SECURITY_DESCRIPTOR *)malloc(needed);
  if (descriptor == NULL) {
    CloseHandle(device);
    *failed = "the room for the access list of \\Device\\Afd";
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (!GetKernelObjectSecurity(device, DACL_SECURITY_INFORMATION, descriptor,
                               needed, &needed)) {
    *failed = "GetKernelObjectSecurity of \\Device\\Afd";
    error = GetLastError();
  } else if (!GetSecurityDescriptorDacl(descriptor, &present, &acl,
                                        &defaulted)) {
    *failed = "GetSecurityDescriptorDacl of \\Device\\Afd";
    error = GetLastError();
  } else if (!present || acl == NULL) {
    /* An absent list grants every account every right, and names none of
     * them, so there is no list of principals to give the rule. */
    *failed = "the access list of \\Device\\Afd, which is absent";
    error = ERROR_NOT_FOUND;
  } else {
    error =
        read_principals(list, acl, (const BYTE *)descriptor + needed, failed);
  }
  free(descriptor);
  CloseHandle(device);
  return error;
}

/* ------------------------------------------------------------------ */
/* Looking at the rule                                                 */
/* ------------------------------------------------------------------ */

/* The offsets, in the header of a self-relative descriptor, of the fields
 * that hold the offsets of its owner, system access list and access list,
 * and of the control flags, and the header's size. */
#define RELATIVE_CONTROL_OFFSET 2
#define RELATIVE_OWNER_OFFSET 4
#define RELATIVE_SACL_OFFSET 12
#define RELATIVE_DACL_OFFSET 16
#define RELATIVE_HEADER_BYTES 20

/* Where the part of a self-relative descriptor of SIZE bytes at BASE whose
 * offset is in the field at FIELD starts, or NULL where there is no such
 * part or it starts outside. */
static const BYTE *part_at(const BYTE *base, size_t size, size_t field) {
  DWORD offset;

  memcpy(&offset, base + field, sizeof offset);
  if (offset < RELATIVE_HEADER_BYTES || offset >= size) {
    return NULL;
  }
  return base + offset;
}

/* Read the entries of the access list at AT, which lies before LIMIT, as a
 * filter of ROLE has them: for a permit filter an entry that denies one
 * group the match right and then entries that allow it to principals, for a
 * block filter entries that allow it to principals and then one that allows
 * it to the group.  An entry that is inherit-only has no effect and is not
 * counted.  The SID of the group goes to GROUP, which has NN_NET_SID_CHARS
 * wide characters, and the SIDs of the principals to LIST, which has
 * NN_NET_LIST_CHARS, a semicolon between two.  Answers 1 where the list is
 * so, and 0 where it holds anything else. */
static int condition_entries(const BYTE *at, const BYTE *limit, int role,
                             wchar_t *group, wchar_t *list) {
  struct acl_walk walk;
  const ACCESS_ALLOWED_ACE *entry = NULL;
  enum walk_step step;
  wchar_t held[NN_NET_SID_CHARS];
  const char *ignored = NULL;
  int counted = 0;
  int allowed = 0;

  held[0] = L'\0';
  if (!walk_start(&walk, (const ACL *)at, limit)) {
    return 0;
  }
  while ((step = walk_next(&walk, &entry)) == WALK_ENTRY) {
    PSID sid;
    if ((entry->Header.AceFlags & INHERIT_ONLY_ACE) != 0) {
      continue;
    }
    sid = entry_sid(entry);
    if (entry->Header.AceFlags != 0 || entry->Mask != FWP_ACTRL_MATCH_FILTER ||
        sid == NULL) {
      return 0;
    }
    if (entry->Header.AceType == ACCESS_DENIED_ACE_TYPE) {
      if (role != NN_NET_ROLE_PERMIT || counted != 0 ||
          sid_text(sid, group, &ignored) != ERROR_SUCCESS) {
        return 0;
      }
    } else if (entry->Header.AceType == ACCESS_ALLOWED_ACE_TYPE) {
      if (role == NN_NET_ROLE_BLOCK && held[0] != L'\0' &&
          list_append(list, held) != 0) {
        return 0;
      }
      if (role == NN_NET_ROLE_BLOCK) {
        if (sid_text(sid, held, &ignored) != ERROR_SUCCESS) {
          return 0;
        }
      } else {
        wchar_t text[NN_NET_SID_CHARS];
        if (sid_text(sid, text, &ignored) != ERROR_SUCCESS ||
            list_append(list, text) != 0) {
          return 0;
        }
      }
      allowed++;
    } else {
      return 0;
    }
    counted++;
  }
  if (step == WALK_MALFORMED || list[0] == L'\0' ||
      (role == NN_NET_ROLE_PERMIT && group[0] == L'\0')) {
    return 0;
  }
  if (role == NN_NET_ROLE_BLOCK) {
    memcpy(group, held, (wcslen(held) + 1) * sizeof(wchar_t));
  }
  return allowed > 0 && group[0] != L'\0';
}

/* Whether the descriptor in BLOB is what an install writes for a filter of
 * ROLE: self-relative, owned by the local service, with an access list that
 * condition_entries reads and no system access list.  Where it is, GROUP and
 * LIST are what condition_entries gives; where it is not, they are empty.
 * Nothing outside the BLOB's size is read. */
static int descriptor_entries(const FWP_BYTE_BLOB *blob, int role,
                              wchar_t *group, wchar_t *list) {
  const BYTE *base = blob->data;
  const BYTE *limit;
  const BYTE *owner_at;
  const BYTE *dacl_at;
  WORD control;
  DWORD sacl_offset;
  PSID owner;

  group[0] = L'\0';
  list[0] = L'\0';
  if (base == NULL || blob->size < RELATIVE_HEADER_BYTES) {
    return 0;
  }
  limit = base + blob->size;
  memcpy(&control, base + RELATIVE_CONTROL_OFFSET, sizeof control);
  owner_at = part_at(base, blob->size, RELATIVE_OWNER_OFFSET);
  dacl_at = part_at(base, blob->size, RELATIVE_DACL_OFFSET);
  memcpy(&sacl_offset, base + RELATIVE_SACL_OFFSET, sizeof sacl_offset);
  if ((control & SE_SELF_RELATIVE) == 0 || (control & SE_DACL_PRESENT) == 0 ||
      (control & SE_SACL_PRESENT) != 0 || sacl_offset != 0 ||
      owner_at == NULL || dacl_at == NULL) {
    return 0;
  }
  owner = sid_within(owner_at, limit);
  if (owner == NULL || !sid_is(owner, sid_local_service) ||
      !condition_entries(dacl_at, limit, role, group, list)) {
    group[0] = L'\0';
    list[0] = L'\0';
    return 0;
  }
  return 1;
}

/* Whether a filter found under the key of FILTER's number is what an install
 * adds for its role: the rule's provider and sub-layer, the layer, a permit
 * or a block that is persistent, not disabled and not a hard permit, the
 * weight of its role, and the one condition on the account behind the
 * socket, whose descriptor holds what its role's holds.  Where it is, GROUP
 * and LIST are what descriptor_entries gives.  PROVIDER_DISABLED is not 0
 * where the engine disabled the provider, and every filter with it. */
static int filter_is_the_rule(const FWPM_FILTER0 *filter, int number,
                              int provider_disabled, wchar_t *group,
                              wchar_t *list) {
  const FWPM_FILTER_CONDITION0 *condition;
  int role = role_of(number);
  int permit = role == NN_NET_ROLE_PERMIT;

  group[0] = L'\0';
  list[0] = L'\0';
  if (filter->providerKey == NULL ||
      !IsEqualGUID(filter->providerKey, &provider_key) ||
      !IsEqualGUID(&filter->subLayerKey, &sublayer_key) ||
      !IsEqualGUID(&filter->layerKey, &layer_keys[layer_of(number)])) {
    return 0;
  }
  if (filter->action.type != (permit ? FWP_ACTION_PERMIT : FWP_ACTION_BLOCK) ||
      (filter->flags & FWPM_FILTER_FLAG_PERSISTENT) == 0 ||
      ((filter->flags & FWPM_FILTER_FLAG_DISABLED) != 0 &&
       !provider_disabled) ||
      (filter->flags & FWPM_FILTER_FLAG_CLEAR_ACTION_RIGHT) != 0 ||
      filter->weight.type != FWP_UINT8 ||
      filter->weight.uint8 != (permit ? PERMIT_WEIGHT : BLOCK_WEIGHT) ||
      filter->numFilterConditions != 1 || filter->filterCondition == NULL) {
    return 0;
  }
  condition = filter->filterCondition;
  if (!IsEqualGUID(&condition->fieldKey, &condition_user) ||
      condition->matchType != FWP_MATCH_EQUAL ||
      condition->conditionValue.type != FWP_SECURITY_DESCRIPTOR_TYPE ||
      condition->conditionValue.sd == NULL) {
    return 0;
  }
  return descriptor_entries(condition->conditionValue.sd, role, group, list);
}

/* The access list of an object, found by its number: the list, or NULL where
 * the object has none, and the descriptor it is in, which the caller frees
 * with FwpmFreeMemory0. */
static unsigned long object_dacl(HANDLE engine, int object, ACL **dacl,
                                 PSECURITY_DESCRIPTOR *descriptor,
                                 const char **failed) {
  unsigned long error;

  if (object == OBJECT_PROVIDER) {
    *failed = "FwpmProviderGetSecurityInfoByKey0";
    error = FwpmProviderGetSecurityInfoByKey0(engine, &provider_key,
                                              DACL_SECURITY_INFORMATION, NULL,
                                              NULL, dacl, NULL, descriptor);
  } else if (object == OBJECT_SUBLAYER) {
    *failed = "FwpmSubLayerGetSecurityInfoByKey0";
    error = FwpmSubLayerGetSecurityInfoByKey0(engine, &sublayer_key,
                                              DACL_SECURITY_INFORMATION, NULL,
                                              NULL, dacl, NULL, descriptor);
  } else {
    *failed = "FwpmFilterGetSecurityInfoByKey0";
    error = FwpmFilterGetSecurityInfoByKey0(engine, object_key(object),
                                            DACL_SECURITY_INFORMATION, NULL,
                                            NULL, dacl, NULL, descriptor);
  }
  return error;
}

/* Whether the access list DACL, which lies before LIMIT, is what an install
 * gives an object: an entry that allows administrators, one that allows
 * SYSTEM, each with some right, and one that allows READER the right to read
 * and no other, in that order and with no flag, and no entry besides. */
static int is_object_list(const ACL *dacl, const BYTE *limit, PSID reader) {
  const wchar_t *const fixed[2] = {sid_administrators, sid_system};
  struct acl_walk walk;
  const ACCESS_ALLOWED_ACE *entry = NULL;
  int index;

  if (!walk_start(&walk, dacl, limit)) {
    return 0;
  }
  for (index = 0; index < 3; index++) {
    PSID sid;
    if (walk_next(&walk, &entry) != WALK_ENTRY) {
      return 0;
    }
    sid = entry_sid(entry);
    if (entry->Header.AceType != ACCESS_ALLOWED_ACE_TYPE ||
        entry->Header.AceFlags != 0 || sid == NULL) {
      return 0;
    }
    if (index < 2 ? entry->Mask == 0 || !sid_is(sid, fixed[index])
                  : entry->Mask != FWPM_ACTRL_READ || !EqualSid(sid, reader)) {
      return 0;
    }
  }
  return walk_next(&walk, &entry) == WALK_END;
}

/* Whether the access list of an object, found by its number, is what an
 * install gives it for READER: *EXACT is 1 or 0.  Where the list cannot be
 * read, the error. */
static unsigned long object_exact(HANDLE engine, int object, PSID reader,
                                  int *exact, const char **failed) {
  ACL *dacl = NULL;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  unsigned long error = object_dacl(engine, object, &dacl, &descriptor, failed);

  *exact = 0;
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (dacl != NULL) {
    *exact = is_object_list(dacl,
                            (const BYTE *)descriptor +
                                GetSecurityDescriptorLength(descriptor),
                            reader);
  }
  FwpmFreeMemory0((void **)&descriptor);
  return ERROR_SUCCESS;
}

/* Look at the provider: whether it is there, and which of the defects it
 * has.  Where READER is not NULL its access list is checked too. */
static unsigned long survey_provider(HANDLE engine, const wchar_t *service,
                                     PSID reader, int *present, int *defects,
                                     const char **failed) {
  FWPM_PROVIDER0 *found = NULL;
  unsigned long error = FwpmProviderGetByKey0(engine, &provider_key, &found);
  int exact = 1;

  *present = 0;
  *defects = 0;
  if (error != ERROR_SUCCESS) {
    if (is_absent(error)) {
      return ERROR_SUCCESS;
    }
    *failed = "FwpmProviderGetByKey0";
    return error;
  }
  *present = 1;
  if ((found->flags & FWPM_PROVIDER_FLAG_DISABLED) != 0) {
    *defects |= NN_NET_DEFECT_DISABLED;
  }
  if ((found->flags & FWPM_PROVIDER_FLAG_PERSISTENT) == 0) {
    *defects |= NN_NET_DEFECT_NOT_PERSISTENT;
  }
  if (found->serviceName == NULL ||
      lstrcmpiW(found->serviceName, service) != 0) {
    *defects |= NN_NET_DEFECT_SERVICE;
  }
  FwpmFreeMemory0((void **)&found);
  if (reader != NULL) {
    error = object_exact(engine, OBJECT_PROVIDER, reader, &exact, failed);
    if (error == ERROR_SUCCESS && !exact) {
      *defects |= NN_NET_DEFECT_SECURITY;
    }
  }
  return error;
}

/* Look at the sub-layer, as survey_provider looks at the provider. */
static unsigned long survey_sublayer(HANDLE engine, PSID reader, int *present,
                                     int *defects, const char **failed) {
  FWPM_SUBLAYER0 *found = NULL;
  unsigned long error = FwpmSubLayerGetByKey0(engine, &sublayer_key, &found);
  int exact = 1;

  *present = 0;
  *defects = 0;
  if (error != ERROR_SUCCESS) {
    if (is_absent(error)) {
      return ERROR_SUCCESS;
    }
    *failed = "FwpmSubLayerGetByKey0";
    return error;
  }
  *present = 1;
  if ((found->flags & FWPM_SUBLAYER_FLAG_PERSISTENT) == 0) {
    *defects |= NN_NET_DEFECT_NOT_PERSISTENT;
  }
  if (found->weight != SUBLAYER_WEIGHT) {
    *defects |= NN_NET_DEFECT_WEIGHT;
  }
  if (found->providerKey == NULL ||
      !IsEqualGUID(found->providerKey, &provider_key)) {
    *defects |= NN_NET_DEFECT_PROVIDER;
  }
  FwpmFreeMemory0((void **)&found);
  if (reader != NULL) {
    error = object_exact(engine, OBJECT_SUBLAYER, reader, &exact, failed);
    if (error == ERROR_SUCCESS && !exact) {
      *defects |= NN_NET_DEFECT_SECURITY;
    }
  }
  return error;
}

/* Look at the filter with this number: how it stands, and where it stands
 * the group and principals it names.  Where READER is not NULL, a filter
 * whose access list is not what an install gives it is changed. */
static unsigned long survey_filter(HANDLE engine, int number, PSID reader,
                                   int provider_disabled, int *state,
                                   wchar_t *group, wchar_t *list,
                                   const char **failed) {
  FWPM_FILTER0 *found = NULL;
  unsigned long error =
      FwpmFilterGetByKey0(engine, &filter_keys[number], &found);
  int exact = 1;

  *state = NN_NET_FILTER_ABSENT;
  if (error != ERROR_SUCCESS) {
    if (is_absent(error)) {
      return ERROR_SUCCESS;
    }
    *failed = "FwpmFilterGetByKey0";
    return error;
  }
  *state = filter_is_the_rule(found, number, provider_disabled, group, list)
               ? NN_NET_FILTER_STANDS
               : NN_NET_FILTER_CHANGED;
  FwpmFreeMemory0((void **)&found);
  if (reader != NULL) {
    error = object_exact(engine, OBJECT_FIRST_FILTER + number, reader, &exact,
                         failed);
    if (error == ERROR_SUCCESS && !exact) {
      *state = NN_NET_FILTER_CHANGED;
      group[0] = L'\0';
      list[0] = L'\0';
    }
  }
  return error;
}

unsigned long nn_net_survey(const wchar_t *reader, const wchar_t *service,
                            int *provider, int *sublayer, int *defects,
                            int *states, wchar_t *groups, wchar_t *lists,
                            const char **failed) {
  HANDLE engine = NULL;
  PSID reader_sid = NULL;
  unsigned long error;
  int number;

  *failed = NULL;
  *provider = 0;
  *sublayer = 0;
  for (number = 0; number < NN_NET_CONTAINER_COUNT; number++) {
    defects[number] = 0;
  }
  for (number = 0; number < NN_NET_FILTER_COUNT; number++) {
    states[number] = NN_NET_FILTER_ABSENT;
    groups[(size_t)number * NN_NET_SID_CHARS] = L'\0';
    lists[(size_t)number * NN_NET_LIST_CHARS] = L'\0';
  }
  if (reader != NULL && !ConvertStringSidToSidW(reader, &reader_sid)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  error = engine_open(&engine, failed);
  if (error == ERROR_SUCCESS) {
    error = survey_provider(engine, service, reader_sid, provider,
                            &defects[NN_NET_CONTAINER_PROVIDER], failed);
  }
  if (error == ERROR_SUCCESS) {
    error = survey_sublayer(engine, reader_sid, sublayer,
                            &defects[NN_NET_CONTAINER_SUBLAYER], failed);
  }
  for (number = 0; error == ERROR_SUCCESS && number < NN_NET_FILTER_COUNT;
       number++) {
    error = survey_filter(engine, number, reader_sid,
                          defects[NN_NET_CONTAINER_PROVIDER] &
                              NN_NET_DEFECT_DISABLED,
                          &states[number],
                          groups + (size_t)number * NN_NET_SID_CHARS,
                          lists + (size_t)number * NN_NET_LIST_CHARS, failed);
  }
  if (engine != NULL) {
    FwpmEngineClose0(engine);
  }
  if (reader_sid != NULL) {
    LocalFree(reader_sid);
  }
  return error;
}

/* ------------------------------------------------------------------ */
/* Changing the rule                                                   */
/* ------------------------------------------------------------------ */

/* Add LENGTH to *TOTAL.  Answers 1, or 0 where the sum would not fit. */
static int grow(size_t *total, size_t length) {
  if (length > SIZE_MAX - *total) {
    return 0;
  }
  *total += length;
  return 1;
}

/* The place the characters of a descriptor's text are written, and the room
 * left in it, with the terminating NUL counted. */
struct text_builder {
  wchar_t *at;
  size_t room;
};

/* Append the LENGTH characters at TEXT.  Answers 1, or 0 where there is no
 * room for them and the NUL. */
static int builder_add(struct text_builder *builder, const wchar_t *text,
                       size_t length) {
  if (length >= builder->room) {
    return 0;
  }
  memcpy(builder->at, text, length * sizeof(wchar_t));
  builder->at += length;
  builder->room -= length;
  *builder->at = L'\0';
  return 1;
}

/* Append one entry of a descriptor's text: the head that says its type, the
 * LENGTH characters at SID, and the tail. */
static int builder_entry(struct text_builder *builder, const wchar_t *head,
                         const wchar_t *sid, size_t length) {
  return builder_add(builder, head, wcslen(head)) &&
         builder_add(builder, sid, length) &&
         builder_add(builder, entry_tail, wcslen(entry_tail));
}

/* The length of the SID text that starts at CURSOR, a list of SIDs with a
 * semicolon between two. */
static size_t span_of(const wchar_t *cursor) {
  const wchar_t *end = wcschr(cursor, L';');
  return end != NULL ? (size_t)(end - cursor) : wcslen(cursor);
}

/* The text of the descriptor of a filter of ROLE: the owner, the entry that
 * denies the group where the role is the permit's, an entry that allows each
 * principal of PRINCIPALS, a list with a semicolon between two SIDs, and the
 * entry that allows the group where the role is the block's.  The text is in
 * memory the caller frees, or NULL where a SID is not made of the characters
 * of one, the list names no principal, or there is no memory.  The room is
 * the length the text has, worked out before it is written. */
static wchar_t *condition_text(int role, const wchar_t *group,
                               const wchar_t *principals) {
  const wchar_t *group_head =
      role == NN_NET_ROLE_PERMIT ? deny_head : allow_head;
  size_t group_length = wcslen(group);
  size_t entry_extra = wcslen(allow_head) + wcslen(entry_tail);
  size_t total = wcslen(descriptor_head) + 1;
  size_t entries = 0;
  const wchar_t *cursor = principals;
  struct text_builder builder;
  wchar_t *text;

  if (wcslen(principals) >= NN_NET_LIST_CHARS ||
      !is_sid_text(group, group_length) ||
      !grow(&total, wcslen(group_head) + wcslen(entry_tail) + group_length)) {
    return NULL;
  }
  while (*cursor != L'\0') {
    size_t span = span_of(cursor);
    if (span > 0) {
      if (!is_sid_text(cursor, span) || !grow(&total, entry_extra + span)) {
        return NULL;
      }
      entries++;
    }
    cursor += span;
    if (*cursor == L';') {
      cursor++;
    }
  }
  if (entries == 0 || total > SIZE_MAX / sizeof(wchar_t)) {
    return NULL;
  }
  text = (wchar_t *)malloc(total * sizeof(wchar_t));
  if (text == NULL) {
    return NULL;
  }
  builder.at = text;
  builder.room = total;
  *text = L'\0';
  if (!builder_add(&builder, descriptor_head, wcslen(descriptor_head)) ||
      (role == NN_NET_ROLE_PERMIT &&
       !builder_entry(&builder, group_head, group, group_length))) {
    free(text);
    return NULL;
  }
  for (cursor = principals; *cursor != L'\0';) {
    size_t span = span_of(cursor);
    if (span > 0 && !builder_entry(&builder, allow_head, cursor, span)) {
      free(text);
      return NULL;
    }
    cursor += span;
    if (*cursor == L';') {
      cursor++;
    }
  }
  if (role == NN_NET_ROLE_BLOCK &&
      !builder_entry(&builder, group_head, group, group_length)) {
    free(text);
    return NULL;
  }
  return text;
}

/* Make a security descriptor from the text of one; answers 0 or the error.
 * The descriptor is released with LocalFree. */
static unsigned long descriptor_from(const wchar_t *text,
                                     PSECURITY_DESCRIPTOR *descriptor,
                                     ULONG *size, const char **failed) {
  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          text, SDDL_REVISION_1, descriptor, size)) {
    *failed = "ConvertStringSecurityDescriptorToSecurityDescriptorW";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* Add the rule's provider, which names the service SERVICE, and its
 * sub-layer, which are persistent and the filters' container, each with the
 * security descriptor SD; *PROVIDER and *SUBLAYER say which of them this
 * made. */
static unsigned long add_containers(HANDLE engine, PSECURITY_DESCRIPTOR sd,
                                    const wchar_t *service, int *provider,
                                    int *sublayer, const char **failed) {
  FWPM_PROVIDER0 new_provider;
  FWPM_SUBLAYER0 new_sublayer;
  unsigned long error;

  memset(&new_provider, 0, sizeof new_provider);
  new_provider.providerKey = provider_key;
  new_provider.displayData.name = (wchar_t *)rule_name;
  new_provider.flags = FWPM_PROVIDER_FLAG_PERSISTENT;
  new_provider.serviceName = (wchar_t *)service;
  error = FwpmProviderAdd0(engine, &new_provider, sd);
  if (error == ERROR_SUCCESS) {
    *provider = 1;
  } else if (error != ENGINE_ALREADY_EXISTS) {
    *failed = "FwpmProviderAdd0";
    return error;
  }
  memset(&new_sublayer, 0, sizeof new_sublayer);
  new_sublayer.subLayerKey = sublayer_key;
  new_sublayer.displayData.name = (wchar_t *)rule_name;
  new_sublayer.flags = FWPM_SUBLAYER_FLAG_PERSISTENT;
  new_sublayer.providerKey = (GUID *)&provider_key;
  new_sublayer.weight = SUBLAYER_WEIGHT;
  error = FwpmSubLayerAdd0(engine, &new_sublayer, sd);
  if (error == ERROR_SUCCESS) {
    *sublayer = 1;
  } else if (error != ENGINE_ALREADY_EXISTS) {
    *failed = "FwpmSubLayerAdd0";
    return error;
  }
  return ERROR_SUCCESS;
}

/* Add the filter with this number, which matches the account behind the
 * socket against the descriptor in BLOB and permits or blocks by its role,
 * with the security descriptor SD; *MADE says whether this made it. */
static unsigned long add_filter(HANDLE engine, int number,
                                const FWP_BYTE_BLOB *blob,
                                PSECURITY_DESCRIPTOR sd, int *made,
                                const char **failed) {
  FWPM_FILTER_CONDITION0 condition;
  FWPM_FILTER0 filter;
  UINT64 id = 0;
  int permit = role_of(number) == NN_NET_ROLE_PERMIT;
  unsigned long error;

  memset(&condition, 0, sizeof condition);
  condition.fieldKey = condition_user;
  condition.matchType = FWP_MATCH_EQUAL;
  condition.conditionValue.type = FWP_SECURITY_DESCRIPTOR_TYPE;
  condition.conditionValue.sd = (FWP_BYTE_BLOB *)blob;
  memset(&filter, 0, sizeof filter);
  filter.filterKey = filter_keys[number];
  filter.displayData.name = (wchar_t *)filter_names[number];
  filter.flags = FWPM_FILTER_FLAG_PERSISTENT;
  filter.providerKey = (GUID *)&provider_key;
  filter.layerKey = layer_keys[layer_of(number)];
  filter.subLayerKey = sublayer_key;
  filter.weight.type = FWP_UINT8;
  filter.weight.uint8 = permit ? PERMIT_WEIGHT : BLOCK_WEIGHT;
  filter.numFilterConditions = 1;
  filter.filterCondition = &condition;
  filter.action.type = permit ? FWP_ACTION_PERMIT : FWP_ACTION_BLOCK;
  error = FwpmFilterAdd0(engine, &filter, sd, &id);
  if (error == ERROR_SUCCESS) {
    *made = 1;
  } else if (error == ENGINE_ALREADY_EXISTS) {
    error = ERROR_SUCCESS;
  } else {
    *failed = add_calls[number];
  }
  return error;
}

/* Delete the filter with this number where it is there; one that is not is
 * no failure. */
static unsigned long delete_filter(HANDLE engine, int number,
                                   const char **failed) {
  unsigned long error = FwpmFilterDeleteByKey0(engine, &filter_keys[number]);

  if (error != ERROR_SUCCESS && !is_absent(error)) {
    *failed = "FwpmFilterDeleteByKey0";
    return error;
  }
  return ERROR_SUCCESS;
}

/* The descriptors of the rule's objects and of its two roles' conditions. */
struct rule_descriptors {
  PSECURITY_DESCRIPTOR object;
  FWP_BYTE_BLOB condition[NN_NET_ROLE_COUNT];
};

/* Add each filter that is missing, in one transaction with the containers,
 * after deleting each that REPLACE names.  A replaced filter is not one this
 * made, whatever it is now. */
static unsigned long add_all(HANDLE engine,
                             const struct rule_descriptors *descriptors,
                             const wchar_t *service, const int *replace,
                             int *provider, int *sublayer, int *filters,
                             const char **failed) {
  unsigned long error = ERROR_SUCCESS;
  int number;

  for (number = 0; error == ERROR_SUCCESS && number < NN_NET_FILTER_COUNT;
       number++) {
    if (replace[number] != 0) {
      error = delete_filter(engine, number, failed);
    }
  }
  if (error == ERROR_SUCCESS) {
    error = add_containers(engine, descriptors->object, service, provider,
                           sublayer, failed);
  }
  for (number = 0; error == ERROR_SUCCESS && number < NN_NET_FILTER_COUNT;
       number++) {
    error = add_filter(engine, number, &descriptors->condition[role_of(number)],
                       descriptors->object, &filters[number], failed);
    if (replace[number] != 0) {
      filters[number] = 0;
    }
  }
  return error;
}

unsigned long nn_net_add(const wchar_t *group, const wchar_t *principals,
                         const wchar_t *reader, const wchar_t *service,
                         const int *replace, int *provider, int *sublayer,
                         int *filters, const char **failed) {
  wchar_t object_text[OBJECT_SDDL_CHARS];
  wchar_t *condition_texts[NN_NET_ROLE_COUNT];
  PSECURITY_DESCRIPTOR condition_sds[NN_NET_ROLE_COUNT];
  ULONG condition_sizes[NN_NET_ROLE_COUNT];
  struct rule_descriptors descriptors;
  ULONG ignored = 0;
  HANDLE engine = NULL;
  unsigned long error;
  int role;
  int number;

  *failed = NULL;
  *provider = 0;
  *sublayer = 0;
  for (number = 0; number < NN_NET_FILTER_COUNT; number++) {
    filters[number] = 0;
  }
  descriptors.object = NULL;
  for (role = 0; role < NN_NET_ROLE_COUNT; role++) {
    condition_texts[role] = NULL;
    condition_sds[role] = NULL;
    condition_sizes[role] = 0;
  }
  if (!is_sid_text(reader, wcslen(reader)) ||
      wcslen(reader) + wcslen(object_head) + wcslen(object_tail) >=
          OBJECT_SDDL_CHARS) {
    *failed = "the reader's SID";
    return ERROR_INVALID_PARAMETER;
  }
  wcscpy(object_text, object_head);
  wcscat(object_text, reader);
  wcscat(object_text, object_tail);
  for (role = 0; role < NN_NET_ROLE_COUNT; role++) {
    condition_texts[role] = condition_text(role, group, principals);
    if (condition_texts[role] == NULL) {
      error = ERROR_INVALID_PARAMETER;
      *failed = "the group or the list of principals";
      goto done;
    }
  }
  error = descriptor_from(object_text, &descriptors.object, &ignored, failed);
  for (role = 0; error == ERROR_SUCCESS && role < NN_NET_ROLE_COUNT; role++) {
    error = descriptor_from(condition_texts[role], &condition_sds[role],
                            &condition_sizes[role], failed);
    descriptors.condition[role].size = condition_sizes[role];
    descriptors.condition[role].data = (UINT8 *)condition_sds[role];
  }
  if (error == ERROR_SUCCESS) {
    error = engine_open(&engine, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = engine_begin(engine, failed);
    if (error == ERROR_SUCCESS) {
      error = add_all(engine, &descriptors, service, replace, provider,
                      sublayer, filters, failed);
      error = engine_finish(engine, error, failed);
    }
  }
done:
  if (error != ERROR_SUCCESS) {
    *provider = 0;
    *sublayer = 0;
    for (number = 0; number < NN_NET_FILTER_COUNT; number++) {
      filters[number] = 0;
    }
  }
  if (engine != NULL) {
    FwpmEngineClose0(engine);
  }
  LocalFree(descriptors.object);
  for (role = 0; role < NN_NET_ROLE_COUNT; role++) {
    free(condition_texts[role]);
    LocalFree(condition_sds[role]);
  }
  return error;
}

/* Delete the filters whose element of FILTERS is not 0, then the sub-layer
 * and the provider where they are asked for, each by its key; one that is not
 * there is no failure. */
static unsigned long delete_parts(HANDLE engine, int provider, int sublayer,
                                  const int *filters, const char **failed) {
  unsigned long error;
  int number;

  for (number = 0; number < NN_NET_FILTER_COUNT; number++) {
    if (filters[number] != 0) {
      error = delete_filter(engine, number, failed);
      if (error != ERROR_SUCCESS) {
        return error;
      }
    }
  }
  if (sublayer != 0) {
    error = FwpmSubLayerDeleteByKey0(engine, &sublayer_key);
    if (error != ERROR_SUCCESS && !is_absent(error)) {
      *failed = "FwpmSubLayerDeleteByKey0";
      return error;
    }
  }
  if (provider != 0) {
    error = FwpmProviderDeleteByKey0(engine, &provider_key);
    if (error != ERROR_SUCCESS && !is_absent(error)) {
      *failed = "FwpmProviderDeleteByKey0";
      return error;
    }
  }
  return ERROR_SUCCESS;
}

unsigned long nn_net_remove(int provider, int sublayer, const int *filters,
                            const char **failed) {
  HANDLE engine = NULL;
  unsigned long error;

  *failed = NULL;
  error = engine_open(&engine, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = engine_begin(engine, failed);
  if (error == ERROR_SUCCESS) {
    error = delete_parts(engine, provider, sublayer, filters, failed);
    error = engine_finish(engine, error, failed);
  }
  FwpmEngineClose0(engine);
  return error;
}

/* The machine's setting that puts Everyone in the token of an anonymous
 * logon, a DWORD under the key of the Local Security Authority, which is 0
 * where it is absent.  The 64-bit view is the one the Authority reads. */
static const wchar_t lsa_key[] = L"SYSTEM\\CurrentControlSet\\Control\\Lsa";
static const wchar_t anonymous_value[] = L"EveryoneIncludesAnonymous";

unsigned long nn_net_anonymous_includes_everyone(int *included,
                                                 const char **failed) {
  HKEY key = NULL;
  DWORD type = 0;
  DWORD data = 0;
  DWORD size = sizeof data;
  LONG error;

  *failed = NULL;
  *included = 0;
  error = RegOpenKeyExW(HKEY_LOCAL_MACHINE, lsa_key, 0,
                        KEY_QUERY_VALUE | KEY_WOW64_64KEY, &key);
  if (error != ERROR_SUCCESS) {
    *failed = "RegOpenKeyExW of the key of the Local Security Authority";
    return (unsigned long)error;
  }
  error =
      RegQueryValueExW(key, anonymous_value, NULL, &type, (BYTE *)&data, &size);
  RegCloseKey(key);
  if (error == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    *failed = "RegQueryValueExW of EveryoneIncludesAnonymous";
    return (unsigned long)error;
  }
  if (type != REG_DWORD || size != sizeof data) {
    *failed = "the type of EveryoneIncludesAnonymous";
    return ERROR_INVALID_DATA;
  }
  *included = data != 0;
  return ERROR_SUCCESS;
}

#endif /* _WIN32 */
