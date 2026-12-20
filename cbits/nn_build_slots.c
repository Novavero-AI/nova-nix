/* The Windows build slots: see nn_build_slots.h. */
#ifdef _WIN32
/* The calls and types below are Windows 2000's, Vista's and, for a
 * container's token, Windows 8's, so a toolchain whose default is older is
 * told the version before any header names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0602
#endif
#endif

#include "nn_build_slots.h"

#ifdef _WIN32

#include <windows.h>
#include <lmaccess.h>
#include <lmapibuf.h>
#include <lmerr.h>
#include <ntsecapi.h>
#include <sddl.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>

#include "nn_assert.h"
#include "nn_sweep.h"

/* The exit code a process of a slot is ended with by the service's sweep:
 * 1, as the sandbox helper ends the processes of a build. */
#define SWEEP_EXIT_CODE 1

/* The privileges the service's account is granted besides the one every
 * token holds, which the service holds disabled: the two that start a
 * process as another account, and the one that creates a symbolic link.
 * winnt.h spells them narrow without UNICODE. */
static const wchar_t *const SERVICE_PRIVILEGES[] = {
    L"SeAssignPrimaryTokenPrivilege", L"SeIncreaseQuotaPrivilege",
    L"SeCreateSymbolicLinkPrivilege"};
#define SERVICE_PRIVILEGE_COUNT                                                \
  (sizeof SERVICE_PRIVILEGES / sizeof SERVICE_PRIVILEGES[0])

/* The privileges a standard user's token holds, which a slot's may hold
 * and no others: an account that was given more by hand could act outside
 * its own build. */
static const wchar_t *const STANDARD_PRIVILEGES[] = {
    L"SeChangeNotifyPrivilege", L"SeIncreaseWorkingSetPrivilege",
    L"SeShutdownPrivilege", L"SeUndockPrivilege", L"SeTimeZonePrivilege"};
#define STANDARD_PRIVILEGE_COUNT                                               \
  (sizeof STANDARD_PRIVILEGES / sizeof STANDARD_PRIVILEGES[0])

/* The groups, other than the account's own, its primary group and the build
 * accounts' group, that the token of a batch logon of a local account
 * holds, as the SIDs' string form: Users, Everyone, Authenticated Users,
 * BATCH, LOCAL, CONSOLE LOGON, This Organization, Local account, the NTLM
 * authentication SID and the Medium mandatory label.  LOCAL and CONSOLE
 * LOGON describe the logon itself and no account can be made a member of
 * either.  A slot's token may hold no other group: one the account was put
 * in by hand could give it access to what a build must not reach.  The
 * logon's own SID is told by its attribute. */
static const wchar_t *const STANDARD_GROUP_SIDS[] = {
    L"S-1-5-32-545", L"S-1-1-0",     L"S-1-5-11",    L"S-1-5-3",
    L"S-1-2-0",      L"S-1-2-1",     L"S-1-5-15",    L"S-1-5-113",
    L"S-1-5-64-10",  L"S-1-16-8192"};
#define STANDARD_GROUP_COUNT                                                   \
  (sizeof STANDARD_GROUP_SIDS / sizeof STANDARD_GROUP_SIDS[0])

/* The room a privilege's name is given, in UTF-16 units with its NUL: the
 * longest name Windows defines is under half of it. */
#define PRIVILEGE_NAME_CHARS 64

/* The room a group's name is given, in UTF-16 units with its NUL: a
 * group's name is at most 256 units, and its domain's at most 255. */
#define GROUP_NAME_CHARS 520

/* The domain a local account is logged on in: this machine. */
#define LOCAL_DOMAIN L"."

/* How many SIDs the default DACL of a slot's token names: SYSTEM, the
 * service, the build's logon and OWNER RIGHTS, and the container's own
 * beside them for a container's token. */
#define DEFAULT_DACL_GRANTEES 4
#define CONTAINER_DACL_GRANTEES 5

/* The most capabilities a container is given: the multi-string the caller
 * passes holds no more. */
#define CONTAINER_CAPABILITIES_MAX 8

/* CreateAppContainerToken, which kernelbase exports and no import library
 * names: it makes the token of an AppContainer from a token and makes the
 * container's directory of named objects. */
typedef BOOL(WINAPI *nn_create_app_container_token)(HANDLE,
                                                     PSECURITY_CAPABILITIES,
                                                     PHANDLE);

/* A token's user: a TOKEN_USER and the SID it points at, which follows it
 * in the buffer and is at most SECURITY_MAX_SID_SIZE bytes, so one call
 * fills it.  The union aligns the buffer for the structure. */
union token_user {
  TOKEN_USER user;
  BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
};

/* The information of kind KIND of TOKEN, in a buffer for the caller to
 * free, or NULL with *ERROR the Win32 error and *FAILED the call that
 * failed. */
static void *token_buffer(HANDLE token, TOKEN_INFORMATION_CLASS kind,
                          DWORD *error, const char **failed) {
  DWORD size = 0;
  void *buffer;

  /* Asked of no buffer, the call fails and answers the size it needs. */
  if (!GetTokenInformation(token, kind, NULL, 0, &size)) {
    *error = GetLastError();
    if (*error != ERROR_INSUFFICIENT_BUFFER) {
      *failed = "GetTokenInformation";
      return NULL;
    }
  }
  buffer = malloc(size);
  if (buffer == NULL) {
    *failed = "malloc";
    *error = ERROR_NOT_ENOUGH_MEMORY;
    return NULL;
  }
  if (!GetTokenInformation(token, kind, buffer, size, &size)) {
    /* free may change the thread's last error. */
    *error = GetLastError();
    free(buffer);
    *failed = "GetTokenInformation";
    return NULL;
  }
  *error = ERROR_SUCCESS;
  return buffer;
}

/* An account an ACL grants rights to. */
struct grant {
  PSID sid;
  DWORD rights;
};

/* An ACL granting each of the COUNT GRANTS its rights, in order, in a
 * buffer of its own, or NULL. */
static PACL grant_rights(const struct grant *grants, size_t count) {
  DWORD size = (DWORD)sizeof(ACL);
  PACL acl;
  size_t i;

  for (i = 0; i < count; i++) {
    size += (DWORD)(sizeof(ACCESS_ALLOWED_ACE) - sizeof(DWORD)) +
            GetLengthSid(grants[i].sid);
  }
  acl = malloc(size);
  if (acl == NULL) {
    return NULL;
  }
  if (!InitializeAcl(acl, size, ACL_REVISION)) {
    free(acl);
    return NULL;
  }
  for (i = 0; i < count; i++) {
    if (!AddAccessAllowedAce(acl, ACL_REVISION, grants[i].rights,
                             grants[i].sid)) {
      free(acl);
      return NULL;
    }
  }
  return acl;
}

/* Whether the token holds the group SID, enabled or not, as a deny-only
 * group included: *found is 1 or 0. */
static DWORD holds_group(HANDLE token, PSID group, int *found,
                         const char **failed) {
  DWORD error = ERROR_SUCCESS;
  TOKEN_GROUPS *groups = token_buffer(token, TokenGroups, &error, failed);
  DWORD i;

  *found = 0;
  if (groups == NULL) {
    return error;
  }
  for (i = 0; i < groups->GroupCount; i++) {
    if (EqualSid(groups->Groups[i].Sid, group)) {
      *found = 1;
    }
  }
  free(groups);
  return ERROR_SUCCESS;
}

/* Give the slot's token LOGGED the default DACL described at
 * nn_slot_logon, given the SIDs of this process's user, of the build's
 * logon and, for a container's token, of the container, or NULL. */
static DWORD set_default_dacl(HANDLE logged, PSID own, PSID logon,
                              PSID container, const char **failed) {
  BYTE system_bytes[SECURITY_MAX_SID_SIZE];
  DWORD system_size = sizeof system_bytes;
  BYTE owner_rights_bytes[SECURITY_MAX_SID_SIZE];
  DWORD owner_rights_size = sizeof owner_rights_bytes;
  struct grant grants[CONTAINER_DACL_GRANTEES];
  size_t count = DEFAULT_DACL_GRANTEES;
  TOKEN_DEFAULT_DACL dacl;
  DWORD error = ERROR_SUCCESS;

  if (!CreateWellKnownSid(WinLocalSystemSid, NULL, system_bytes,
                          &system_size) ||
      !CreateWellKnownSid(WinCreatorOwnerRightsSid, NULL, owner_rights_bytes,
                          &owner_rights_size)) {
    *failed = "CreateWellKnownSid";
    return GetLastError();
  }
  grants[0].sid = system_bytes;
  grants[0].rights = GENERIC_ALL;
  grants[1].sid = own;
  grants[1].rights = GENERIC_ALL;
  grants[2].sid = logon;
  grants[2].rights = GENERIC_ALL;
  grants[3].sid = owner_rights_bytes;
  grants[3].rights = READ_CONTROL;
  if (container != NULL) {
    grants[4].sid = container;
    grants[4].rights = GENERIC_ALL;
    count = CONTAINER_DACL_GRANTEES;
  }
  dacl.DefaultDacl = grant_rights(grants, count);
  if (dacl.DefaultDacl == NULL) {
    *failed = "grant_rights";
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (!SetTokenInformation(logged, TokenDefaultDacl, &dacl, sizeof dacl)) {
    *failed = "SetTokenInformation";
    error = GetLastError();
  }
  free(dacl.DefaultDacl);
  return error;
}

/* Whether NAME is one of the privileges a standard user's token holds. */
static int is_standard_privilege(const wchar_t *name) {
  size_t i;

  for (i = 0; i < STANDARD_PRIVILEGE_COUNT; i++) {
    if (wcscmp(name, STANDARD_PRIVILEGES[i]) == 0) {
      return 1;
    }
  }
  return 0;
}

/* A copy of NAME in a buffer for the caller to release with LocalFree, or
 * NULL. */
static wchar_t *copy_name(const wchar_t *name) {
  size_t chars = wcslen(name) + 1;
  wchar_t *copy = LocalAlloc(LMEM_FIXED, chars * sizeof(wchar_t));

  if (copy != NULL) {
    wmemcpy(copy, name, chars);
  }
  return copy;
}

/* Check that the token LOGGED holds no privilege but a standard user's.
 * A privilege it holds beyond them answers NN_SLOT_PRIVILEGED, with its
 * name in *WHY. */
static DWORD check_privileges(HANDLE logged, wchar_t **why,
                              const char **failed) {
  DWORD error = ERROR_SUCCESS;
  TOKEN_PRIVILEGES *privileges =
      token_buffer(logged, TokenPrivileges, &error, failed);
  DWORD i;

  if (privileges == NULL) {
    return error;
  }
  for (i = 0; i < privileges->PrivilegeCount; i++) {
    wchar_t name[PRIVILEGE_NAME_CHARS];
    DWORD chars = PRIVILEGE_NAME_CHARS;

    if (!LookupPrivilegeNameW(NULL, &privileges->Privileges[i].Luid, name,
                              &chars)) {
      error = GetLastError();
      free(privileges);
      *failed = "LookupPrivilegeNameW";
      return error;
    }
    if (!is_standard_privilege(name)) {
      *why = copy_name(name);
      free(privileges);
      *failed = "the account's token holds a privilege a standard user's does "
                "not";
      return NN_SLOT_PRIVILEGED;
    }
  }
  free(privileges);
  return ERROR_SUCCESS;
}

/* Whether the group of a token, given by its SID and attributes, is one a
 * slot's token may hold: the account itself, the account's primary group
 * PRIMARY (a local account's is the machine's None group), the group of
 * build accounts BUILDERS, the logon's own, or one of the standard groups.
 * *ALLOWED is 1 or 0. */
static DWORD group_allowed(const SID_AND_ATTRIBUTES *group, PSID slot,
                           PSID primary, PSID builders, int *allowed,
                           const char **failed) {
  wchar_t *text = NULL;
  size_t i;

  *allowed = 0;
  if (EqualSid(group->Sid, slot) || EqualSid(group->Sid, primary) ||
      EqualSid(group->Sid, builders) ||
      (group->Attributes & SE_GROUP_LOGON_ID) == SE_GROUP_LOGON_ID) {
    *allowed = 1;
    return ERROR_SUCCESS;
  }
  if (!ConvertSidToStringSidW(group->Sid, &text)) {
    *failed = "ConvertSidToStringSidW";
    return GetLastError();
  }
  for (i = 0; i < STANDARD_GROUP_COUNT; i++) {
    if (wcscmp(text, STANDARD_GROUP_SIDS[i]) == 0) {
      *allowed = 1;
    }
  }
  LocalFree(text);
  return ERROR_SUCCESS;
}

/* DOMAIN\NAME, in a buffer for the caller to release with LocalFree, or
 * NULL. */
static wchar_t *qualified_name(const wchar_t *domain, const wchar_t *name) {
  size_t domain_chars = wcslen(domain);
  size_t name_chars = wcslen(name);
  wchar_t *full = LocalAlloc(
      LMEM_FIXED, (domain_chars + 1 + name_chars + 1) * sizeof(wchar_t));

  if (full != NULL) {
    wmemcpy(full, domain, domain_chars);
    full[domain_chars] = L'\\';
    wmemcpy(full + domain_chars + 1, name, name_chars + 1);
  }
  return full;
}

/* The name of the group with the SID, as DOMAIN\NAME, in a buffer for the
 * caller to release with LocalFree; the SID's string form where Windows
 * names none; or NULL. */
static wchar_t *group_name(PSID group) {
  wchar_t name[GROUP_NAME_CHARS];
  wchar_t domain[GROUP_NAME_CHARS];
  DWORD name_chars = GROUP_NAME_CHARS;
  DWORD domain_chars = GROUP_NAME_CHARS;
  SID_NAME_USE use;
  wchar_t *text = NULL;
  wchar_t *copy;

  if (LookupAccountSidW(NULL, group, name, &name_chars, domain, &domain_chars,
                        &use)) {
    return domain[0] == L'\0' ? copy_name(name)
                              : qualified_name(domain, name);
  }
  if (!ConvertSidToStringSidW(group, &text)) {
    return NULL;
  }
  copy = copy_name(text);
  LocalFree(text);
  return copy;
}

/* What the group of a slot's pool must be in the token: a group the token
 * cannot drop (mandatory) and that is enabled, so that the filters and the
 * entries that name the group apply to every process of the slot. */
#define POOL_GROUP_ATTRIBUTES (SE_GROUP_MANDATORY | SE_GROUP_ENABLED)

/* Check that the token LOGGED, whose user is SLOT, holds no group but the
 * account's own, its primary group, the group of build accounts BUILDERS,
 * the logon's and the standard ones (STANDARD_GROUP_SIDS), and that it holds
 * BUILDERS as a mandatory, enabled group.  A group it holds beyond the
 * allowed ones answers NN_SLOT_GROUP, and one that lacks BUILDERS
 * NN_SLOT_LACKS_GROUP, each with the group's name in *WHY. */
static DWORD check_groups(HANDLE logged, PSID slot, PSID builders,
                          wchar_t **why, const char **failed) {
  DWORD error = ERROR_SUCCESS;
  TOKEN_PRIMARY_GROUP *primary =
      token_buffer(logged, TokenPrimaryGroup, &error, failed);
  TOKEN_GROUPS *groups;
  DWORD i;
  int holds_builders = 0;

  if (primary == NULL) {
    return error;
  }
  groups = token_buffer(logged, TokenGroups, &error, failed);
  if (groups == NULL) {
    free(primary);
    return error;
  }
  for (i = 0; i < groups->GroupCount; i++) {
    int allowed = 0;

    error = group_allowed(&groups->Groups[i], slot, primary->PrimaryGroup,
                          builders, &allowed, failed);
    if (error != ERROR_SUCCESS) {
      free(groups);
      free(primary);
      return error;
    }
    if (!allowed) {
      *why = group_name(groups->Groups[i].Sid);
      free(groups);
      free(primary);
      *failed = "the account's token holds a group a build account's does not";
      return NN_SLOT_GROUP;
    }
    if (EqualSid(groups->Groups[i].Sid, builders) &&
        (groups->Groups[i].Attributes & POOL_GROUP_ATTRIBUTES) ==
            POOL_GROUP_ATTRIBUTES) {
      holds_builders = 1;
    }
  }
  free(groups);
  free(primary);
  if (!holds_builders) {
    *why = group_name(builders);
    *failed = "the account's token lacks the group of its pool";
    return NN_SLOT_LACKS_GROUP;
  }
  return ERROR_SUCCESS;
}

/* The integrity level of the token LOGGED, the last part of its label's
 * SID, in *LEVEL. */
static DWORD integrity_level(HANDLE logged, DWORD *level,
                             const char **failed) {
  DWORD error = ERROR_SUCCESS;
  TOKEN_MANDATORY_LABEL *label =
      token_buffer(logged, TokenIntegrityLevel, &error, failed);
  DWORD parts;

  if (label == NULL) {
    return error;
  }
  parts = *GetSidSubAuthorityCount(label->Label.Sid);
  if (parts == 0) {
    free(label);
    *failed = "the account's integrity level is not a SID";
    return ERROR_INVALID_SID;
  }
  *level = *GetSidSubAuthority(label->Label.Sid, parts - 1);
  free(label);
  return ERROR_SUCCESS;
}

/* Check that the token LOGGED runs at the Medium integrity level or
 * below. */
static DWORD check_integrity(HANDLE logged, const char **failed) {
  DWORD level = 0;
  DWORD error = integrity_level(logged, &level, failed);

  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (level > SECURITY_MANDATORY_MEDIUM_RID) {
    *failed = "the account's token runs above the Medium integrity level";
    return NN_SLOT_INTEGRITY;
  }
  return ERROR_SUCCESS;
}

/* The SID of the Low mandatory label, S-1-16-4096, in its string form. */
#define LOW_INTEGRITY_SID L"S-1-16-4096"

/* Lower the token LOGGED to the Low integrity level.  A process at Low
 * cannot write what is labelled above it (the store's paths, the profile
 * of any user, the registry's machine keys) whatever an access list grants
 * its account, and cannot open a process of higher integrity for anything
 * but reading. */
static DWORD lower_integrity(HANDLE logged, const char **failed) {
  PSID low = NULL;
  TOKEN_MANDATORY_LABEL label;
  DWORD error = ERROR_SUCCESS;

  if (!ConvertStringSidToSidW(LOW_INTEGRITY_SID, &low)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  label.Label.Sid = low;
  label.Label.Attributes = SE_GROUP_INTEGRITY;
  if (!SetTokenInformation(logged, TokenIntegrityLevel, &label,
                           (DWORD)(sizeof label + GetLengthSid(low)))) {
    *failed = "SetTokenInformation";
    error = GetLastError();
  }
  LocalFree(low);
  return error;
}

/* Check that the token LOGGED runs at the Low integrity level exactly, as
 * it does once lower_integrity has set it. */
static DWORD check_low(HANDLE logged, const char **failed) {
  DWORD level = 0;
  DWORD error = integrity_level(logged, &level, failed);

  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (level != SECURITY_MANDATORY_LOW_RID) {
    *failed = "the account's token does not run at the Low integrity level";
    return NN_SLOT_NOT_LOW;
  }
  return ERROR_SUCCESS;
}

/* The logon session of the token LOGGED, its locally unique identifier as
 * one number, the high part above the low. */
static DWORD logon_session(HANDLE logged, uint64_t *session,
                           const char **failed) {
  TOKEN_STATISTICS statistics;
  DWORD size = 0;

  if (!GetTokenInformation(logged, TokenStatistics, &statistics,
                           sizeof statistics, &size)) {
    *failed = "GetTokenInformation";
    return GetLastError();
  }
  *session = ((uint64_t)(uint32_t)statistics.AuthenticationId.HighPart << 32) |
             (uint64_t)statistics.AuthenticationId.LowPart;
  return ERROR_SUCCESS;
}

/* Check that the token LOGGED, whose user is SLOT, may be a slot's: not
 * this process's own account, not a member of Administrators, holding no
 * privilege but a standard user's and no group but the account's own, its
 * primary group, the build accounts' group BUILDERS, the logon's and the
 * standard ones, and at
 * the Medium integrity level or below.  The privileges are checked before
 * the integrity level, since one of them, SeBackupPrivilege for one, raises
 * the level a logon is given, and the refusal names the privilege that did
 * it. */
static DWORD check_slot(HANDLE logged, PSID own, PSID slot, PSID builders,
                        wchar_t **why, const char **failed) {
  BYTE administrators[SECURITY_MAX_SID_SIZE];
  DWORD administrators_size = sizeof administrators;
  int member = 0;
  DWORD error;

  if (EqualSid(own, slot)) {
    *failed = "the account is the service's own";
    return NN_SLOT_OWN_ACCOUNT;
  }
  if (!CreateWellKnownSid(WinBuiltinAdministratorsSid, NULL, administrators,
                          &administrators_size)) {
    *failed = "CreateWellKnownSid";
    return GetLastError();
  }
  error = holds_group(logged, administrators, &member, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (member) {
    *failed = "the account's token holds Administrators";
    return NN_SLOT_ADMINISTRATOR;
  }
  error = check_privileges(logged, why, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = check_groups(logged, slot, builders, why, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  return check_integrity(logged, failed);
}

/* The SID of the logon session the token LOGGED belongs to, which the system
 * puts among the token's groups with the attribute SE_GROUP_LOGON_ID, in
 * the buffer *GROUPS for the caller to free: the SID points into it, and is
 * NULL with *ERROR the Win32 error and *FAILED the call that failed where
 * the token has none. */
static PSID logon_sid(HANDLE logged, TOKEN_GROUPS **groups, DWORD *error,
                      const char **failed) {
  DWORD i;

  *groups = token_buffer(logged, TokenGroups, error, failed);
  if (*groups == NULL) {
    return NULL;
  }
  for (i = 0; i < (*groups)->GroupCount; i++) {
    if (((*groups)->Groups[i].Attributes & SE_GROUP_LOGON_ID) ==
        SE_GROUP_LOGON_ID) {
      return (*groups)->Groups[i].Sid;
    }
  }
  free(*groups);
  *groups = NULL;
  *failed = "the account's token holds no logon SID";
  *error = ERROR_NO_SUCH_LOGON_SESSION;
  return NULL;
}

/* Release the SIDs a container's capabilities were read into. */
static void free_capabilities(SID_AND_ATTRIBUTES *capabilities, DWORD count) {
  DWORD i;

  for (i = 0; i < count; i++) {
    LocalFree(capabilities[i].Sid);
  }
}

/* Read the capabilities of the multi-string TEXT, each a SID's string form
 * ended by a NUL, the list ended by another, into CAPABILITIES, enabled,
 * and their number into *count.  Answers 0, ERROR_INVALID_PARAMETER for
 * more than CONTAINER_CAPABILITIES_MAX, or the error of a SID that does not
 * read, with what was read released. */
static DWORD read_capabilities(const wchar_t *text,
                               SID_AND_ATTRIBUTES *capabilities, DWORD *count,
                               const char **failed) {
  const wchar_t *at;

  *count = 0;
  for (at = text; *at != L'\0'; at += wcslen(at) + 1) {
    DWORD error;

    if (*count == CONTAINER_CAPABILITIES_MAX) {
      free_capabilities(capabilities, *count);
      *count = 0;
      *failed = "more capabilities than a container is given";
      return ERROR_INVALID_PARAMETER;
    }
    if (!ConvertStringSidToSidW(at, &capabilities[*count].Sid)) {
      error = GetLastError();
      free_capabilities(capabilities, *count);
      *count = 0;
      *failed = "ConvertStringSidToSidW";
      return error;
    }
    capabilities[*count].Attributes = SE_GROUP_ENABLED;
    (*count)++;
  }
  return ERROR_SUCCESS;
}

/* Make the token of the less privileged AppContainer whose SID is CONTAINER
 * from LOGGED, the logon's token before it is lowered, with the
 * capabilities of the multi-string CAPABILITIES, and give it the default
 * DACL of a slot's token with the container beside the grantees, given
 * this process's user OWN and the logon's SID LOGON: *contained is the
 * token, not inheritable.  CreateAppContainerToken refuses a token at the
 * Low integrity level, and a caller that does not answer for the token's
 * account, as it makes the container's directory of named objects for
 * that account, so the call is made impersonating LOGGED.  The container
 * token runs at Low whatever its source's level. */
static DWORD make_container_token(HANDLE logged, PSID own, PSID logon,
                                  const wchar_t *container,
                                  const wchar_t *capabilities,
                                  HANDLE *contained, const char **failed) {
  HMODULE kernelbase = GetModuleHandleW(L"kernelbase.dll");
  nn_create_app_container_token create =
      kernelbase == NULL ? NULL
                         : (nn_create_app_container_token)GetProcAddress(
                               kernelbase, "CreateAppContainerToken");
  SID_AND_ATTRIBUTES granted[CONTAINER_CAPABILITIES_MAX];
  SECURITY_CAPABILITIES security;
  PSID package = NULL;
  DWORD count = 0;
  DWORD error = ERROR_SUCCESS;
  BOOL made;
  BOOL reverted;

  *contained = NULL;
  if (create == NULL) {
    *failed = "CreateAppContainerToken";
    return ERROR_PROC_NOT_FOUND;
  }
  if (!ConvertStringSidToSidW(container, &package)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  error = read_capabilities(capabilities, granted, &count, failed);
  if (error != ERROR_SUCCESS) {
    LocalFree(package);
    return error;
  }
  security.AppContainerSid = package;
  security.Capabilities = count > 0 ? granted : NULL;
  security.CapabilityCount = count;
  security.Reserved = 0;
  if (!ImpersonateLoggedOnUser(logged)) {
    *failed = "ImpersonateLoggedOnUser";
    error = GetLastError();
  } else {
    made = create(logged, &security, contained);
    if (!made) {
      error = GetLastError();
      *failed = "CreateAppContainerToken";
      *contained = NULL;
    }
    reverted = RevertToSelf();
    /* A thread that cannot stop answering for the slot would go on to act
     * as it in the next call it is handed, so the process ends. */
    NN_ASSERT(reverted, "RevertToSelf failed after impersonating a slot");
  }
  free_capabilities(granted, count);
  if (error == ERROR_SUCCESS) {
    error = set_default_dacl(*contained, own, logon, package, failed);
  }
  if (error == ERROR_SUCCESS &&
      !SetHandleInformation(*contained, HANDLE_FLAG_INHERIT, 0)) {
    *failed = "SetHandleInformation";
    error = GetLastError();
  }
  LocalFree(package);
  if (error != ERROR_SUCCESS && *contained != NULL) {
    CloseHandle(*contained);
    *contained = NULL;
  }
  return error;
}

/* Make LOGGED the token nn_slot_logon answers: refuse an account that
 * may not be a slot's, given the build accounts' group BUILDERS, make the
 * container's token in *contained where CONTAINER is not NULL, give the
 * token its default DACL and make it not inheritable, and write the
 * account's SID to *sid, the logon's to *logon and its session to
 * *session.  A failure may leave a container's token in *contained, for
 * the caller to close. */
static DWORD prepare_token(HANDLE logged, PSID builders,
                           const wchar_t *container,
                           const wchar_t *capabilities, wchar_t **sid,
                           wchar_t **logon, uint64_t *session,
                           HANDLE *contained, wchar_t **why,
                           const char **failed) {
  union token_user own;
  union token_user slot;
  TOKEN_GROUPS *groups = NULL;
  PSID logon_group;
  HANDLE self = NULL;
  DWORD size = 0;
  DWORD error;

  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &self)) {
    *failed = "OpenProcessToken";
    return GetLastError();
  }
  if (!GetTokenInformation(self, TokenUser, &own, sizeof own, &size)) {
    *failed = "GetTokenInformation";
    error = GetLastError();
    CloseHandle(self);
    return error;
  }
  CloseHandle(self);
  if (!GetTokenInformation(logged, TokenUser, &slot, sizeof slot, &size)) {
    *failed = "GetTokenInformation";
    return GetLastError();
  }
  error = check_slot(logged, own.user.User.Sid, slot.user.User.Sid, builders,
                     why, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  logon_group = logon_sid(logged, &groups, &error, failed);
  if (logon_group == NULL) {
    return error;
  }
  if (container != NULL) {
    error = make_container_token(logged, own.user.User.Sid, logon_group,
                                 container, capabilities, contained, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = lower_integrity(logged, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = check_low(logged, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = logon_session(logged, session, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = set_default_dacl(logged, own.user.User.Sid, logon_group, NULL,
                             failed);
  }
  if (error == ERROR_SUCCESS && !SetHandleInformation(logged,
                                                      HANDLE_FLAG_INHERIT, 0)) {
    *failed = "SetHandleInformation";
    error = GetLastError();
  }
  if (error == ERROR_SUCCESS &&
      !ConvertSidToStringSidW(logon_group, logon)) {
    *logon = NULL;
    *failed = "ConvertSidToStringSidW";
    error = GetLastError();
  }
  free(groups);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!ConvertSidToStringSidW(slot.user.User.Sid, sid)) {
    *sid = NULL;
    *failed = "ConvertSidToStringSidW";
    error = GetLastError();
    LocalFree(*logon);
    *logon = NULL;
    return error;
  }
  return ERROR_SUCCESS;
}

uint32_t nn_slot_logon(const wchar_t *name, const wchar_t *password,
                       const wchar_t *group, const wchar_t *container,
                       const wchar_t *capabilities, wchar_t **sid,
                       wchar_t **logon, uint64_t *session, void **token,
                       void **contained, wchar_t **why, const char **failed) {
  HANDLE logged = NULL;
  HANDLE made = NULL;
  PSID builders = NULL;
  DWORD error;

  *sid = NULL;
  *logon = NULL;
  *session = 0;
  *token = NULL;
  *contained = NULL;
  *why = NULL;
  *failed = NULL;
  if (container != NULL && capabilities == NULL) {
    *failed = "a container with no list of capabilities";
    return ERROR_INVALID_PARAMETER;
  }
  if (!ConvertStringSidToSidW(group, &builders)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  if (!LogonUserW(name, LOCAL_DOMAIN, password, LOGON32_LOGON_BATCH,
                  LOGON32_PROVIDER_DEFAULT, &logged)) {
    *failed = "LogonUserW";
    error = GetLastError();
    LocalFree(builders);
    return error;
  }
  error = prepare_token(logged, builders, container, capabilities, sid, logon,
                        session, &made, why, failed);
  LocalFree(builders);
  if (error != ERROR_SUCCESS) {
    if (made != NULL) {
      CloseHandle(made);
    }
    CloseHandle(logged);
    return error;
  }
  *token = logged;
  *contained = made;
  return ERROR_SUCCESS;
}

uint32_t nn_slot_lock_open(const wchar_t *path, void **lock,
                           const char **failed) {
  HANDLE file;

  *lock = NULL;
  *failed = NULL;
  /* A share mode of 0 refuses every other open of the file, for read as
   * well as for write, while any handle to it is open. */
  file = CreateFileW(path, GENERIC_READ | GENERIC_WRITE, 0, NULL,
                     OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
  if (file == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  *lock = file;
  return ERROR_SUCCESS;
}

uint32_t nn_slot_duplicate_into(void *process, void *source, void **copy,
                                const char **failed) {
  HANDLE duplicate = NULL;

  *copy = NULL;
  *failed = NULL;
  if (!DuplicateHandle(GetCurrentProcess(), (HANDLE)source, (HANDLE)process,
                       &duplicate, 0, FALSE, DUPLICATE_SAME_ACCESS)) {
    *failed = "DuplicateHandle";
    return GetLastError();
  }
  *copy = duplicate;
  return ERROR_SUCCESS;
}

uint32_t nn_slot_privileges(wchar_t **names, const char **failed) {
  HANDLE self = NULL;
  TOKEN_PRIVILEGES *privileges;
  DWORD error = ERROR_SUCCESS;
  size_t count;
  size_t units;
  size_t at = 0;
  DWORD i;

  *names = NULL;
  *failed = NULL;
  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &self)) {
    *failed = "OpenProcessToken";
    return GetLastError();
  }
  privileges = token_buffer(self, TokenPrivileges, &error, failed);
  CloseHandle(self);
  if (privileges == NULL) {
    return error;
  }
  /* Each name takes at most PRIVILEGE_NAME_CHARS units with its NUL, and the
   * list ends with one more NUL. */
  count = privileges->PrivilegeCount;
  if (count > (SIZE_MAX / sizeof(wchar_t) - 1) / PRIVILEGE_NAME_CHARS) {
    free(privileges);
    *failed = "the privileges' names";
    return ERROR_ARITHMETIC_OVERFLOW;
  }
  units = count * PRIVILEGE_NAME_CHARS + 1;
  *names = LocalAlloc(LMEM_FIXED, units * sizeof(wchar_t));
  if (*names == NULL) {
    /* free may change the thread's last error. */
    error = GetLastError();
    free(privileges);
    *failed = "LocalAlloc";
    return error;
  }
  for (i = 0; i < privileges->PrivilegeCount; i++) {
    DWORD chars = PRIVILEGE_NAME_CHARS;

    if (!LookupPrivilegeNameW(NULL, &privileges->Privileges[i].Luid,
                              *names + at, &chars)) {
      error = GetLastError();
      LocalFree(*names);
      *names = NULL;
      free(privileges);
      *failed = "LookupPrivilegeNameW";
      return error;
    }
    /* On success CHARS is the name's length without its NUL. */
    at += (size_t)chars + 1;
  }
  (*names)[at] = L'\0';
  free(privileges);
  return ERROR_SUCCESS;
}

uint32_t nn_slot_disable_service_privileges(const char **failed) {
  HANDLE self = NULL;
  DWORD error = ERROR_SUCCESS;
  size_t wanted;

  *failed = NULL;
  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES, &self)) {
    *failed = "OpenProcessToken";
    return GetLastError();
  }
  for (wanted = 0; wanted < SERVICE_PRIVILEGE_COUNT && error == ERROR_SUCCESS;
       wanted++) {
    TOKEN_PRIVILEGES change;

    change.PrivilegeCount = 1;
    change.Privileges[0].Attributes = 0;
    if (!LookupPrivilegeValueW(NULL, SERVICE_PRIVILEGES[wanted],
                               &change.Privileges[0].Luid)) {
      *failed = "LookupPrivilegeValueW";
      error = GetLastError();
    } else if (!AdjustTokenPrivileges(self, FALSE, &change, 0, NULL, NULL)) {
      *failed = "AdjustTokenPrivileges";
      error = GetLastError();
    } else {
      /* The call succeeds for a privilege the token does not hold, and says
       * so in the thread's last error alone: that one has nothing to
       * disable. */
      error = GetLastError();
      if (error == ERROR_NOT_ALL_ASSIGNED) {
        error = ERROR_SUCCESS;
      } else if (error != ERROR_SUCCESS) {
        *failed = "AdjustTokenPrivileges";
      }
    }
  }
  CloseHandle(self);
  return error;
}

/* A logon session's identifier as the number nn_slot_logon answers. */
static uint64_t luid_value(const LUID *luid) {
  return ((uint64_t)(uint32_t)luid->HighPart << 32) | (uint64_t)luid->LowPart;
}

uint32_t nn_slot_session_present(uint64_t session, int *present,
                                 const char **failed) {
  ULONG count = 0;
  PLUID sessions = NULL;
  NTSTATUS status;
  ULONG i;

  *present = 0;
  *failed = NULL;
  status = LsaEnumerateLogonSessions(&count, &sessions);
  if (status < 0) {
    *failed = "LsaEnumerateLogonSessions";
    return LsaNtStatusToWinError(status);
  }
  for (i = 0; i < count; i++) {
    if (luid_value(&sessions[i]) == session) {
      *present = 1;
    }
  }
  LsaFreeReturnBuffer(sessions);
  return ERROR_SUCCESS;
}

uint64_t nn_slot_uptime_milliseconds(void) { return GetTickCount64(); }

/* Check that the impersonation this thread is under lets it act as the
 * account it impersonates and not only name it.  A process that may not
 * impersonate gets a token that identifies the account, which the system
 * answers no question for, and a question answered with silence would read
 * as there being nothing to find. */
static DWORD check_impersonating(const char **failed) {
  HANDLE thread = NULL;
  SECURITY_IMPERSONATION_LEVEL level = SecurityAnonymous;
  DWORD size = 0;
  DWORD error = ERROR_SUCCESS;

  if (!OpenThreadToken(GetCurrentThread(), TOKEN_QUERY, TRUE, &thread)) {
    *failed = "OpenThreadToken";
    return GetLastError();
  }
  if (!GetTokenInformation(thread, TokenImpersonationLevel, &level,
                           sizeof level, &size)) {
    *failed = "GetTokenInformation";
    error = GetLastError();
  } else if (level < SecurityImpersonation) {
    *failed = "this process may impersonate a build account to identify it only";
    error = ERROR_BAD_IMPERSONATION_LEVEL;
  }
  CloseHandle(thread);
  return error;
}

/* Whether the logon session SESSION answers, to the impersonation this
 * thread is under, with the SID ACCOUNT as its user: *of is 1 or 0.  An
 * answer that the system refuses or that is for a session that has ended
 * is the error the system gave, which the caller reads for what it means. */
static DWORD session_is_of(PLUID session, PSID account, int *of,
                           const char **failed) {
  PSECURITY_LOGON_SESSION_DATA data = NULL;
  NTSTATUS status;

  *of = 0;
  status = LsaGetLogonSessionData(session, &data);
  if (status < 0) {
    *failed = "LsaGetLogonSessionData";
    return LsaNtStatusToWinError(status);
  }
  if (data == NULL) {
    *failed = "LsaGetLogonSessionData answered no data";
    return ERROR_INVALID_DATA;
  }
  *of = data->Sid != NULL && EqualSid(data->Sid, account);
  LsaFreeReturnBuffer(data);
  return ERROR_SUCCESS;
}

/* Look through the sessions SESSIONS lists, COUNT of them, for one other
 * than OWN and ALSO that answers, to the impersonation this thread is under,
 * with the SID ACCOUNT.  A session of another account is refused to the
 * impersonation, and one that ended since the listing is gone: neither is
 * an answer. */
static DWORD find_other_logon(PLUID sessions, ULONG count, uint64_t own,
                              uint64_t also, PSID account, int *found,
                              uint64_t *other, const char **failed) {
  ULONG i;

  for (i = 0; i < count && !*found; i++) {
    int of;
    DWORD error;
    uint64_t id = luid_value(&sessions[i]);

    if (id == own || id == also) {
      continue;
    }
    error = session_is_of(&sessions[i], account, &of, failed);
    if (error == ERROR_ACCESS_DENIED || error == ERROR_NO_SUCH_LOGON_SESSION) {
      *failed = NULL;
      continue;
    }
    if (error != ERROR_SUCCESS) {
      return error;
    }
    if (of) {
      *found = 1;
      *other = id;
    }
  }
  return ERROR_SUCCESS;
}

uint32_t nn_slot_other_logon(void *token, uint64_t own, uint64_t also,
                             const wchar_t *account, int *found,
                             uint64_t *other, const char **failed) {
  ULONG count = 0;
  PLUID sessions = NULL;
  PSID slot = NULL;
  NTSTATUS status;
  DWORD error;
  BOOL reverted;

  *found = 0;
  *other = 0;
  *failed = NULL;
  if (!ConvertStringSidToSidW(account, &slot)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  status = LsaEnumerateLogonSessions(&count, &sessions);
  if (status < 0) {
    LocalFree(slot);
    *failed = "LsaEnumerateLogonSessions";
    return LsaNtStatusToWinError(status);
  }
  if (!ImpersonateLoggedOnUser((HANDLE)token)) {
    error = GetLastError();
    *failed = "ImpersonateLoggedOnUser";
  } else {
    error = check_impersonating(failed);
    if (error == ERROR_SUCCESS) {
      error = find_other_logon(sessions, count, own, also, slot, found, other,
                               failed);
    }
    reverted = RevertToSelf();
    /* A thread that cannot stop answering for the slot would go on to act
     * as it in the next call it is handed, so the process ends. */
    NN_ASSERT(reverted, "RevertToSelf failed after impersonating a slot");
  }
  LsaFreeReturnBuffer(sessions);
  LocalFree(slot);
  return error;
}

uint32_t nn_slot_session_of(void *token, uint64_t session,
                            const wchar_t *account, int *of,
                            const char **failed) {
  PSID slot = NULL;
  LUID luid;
  DWORD error;
  BOOL reverted;

  *of = 0;
  *failed = NULL;
  if (!ConvertStringSidToSidW(account, &slot)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  luid.LowPart = (DWORD)(session & 0xffffffffu);
  luid.HighPart = (LONG)(uint32_t)(session >> 32);
  if (!ImpersonateLoggedOnUser((HANDLE)token)) {
    error = GetLastError();
    *failed = "ImpersonateLoggedOnUser";
  } else {
    error = check_impersonating(failed);
    if (error == ERROR_SUCCESS) {
      error = session_is_of(&luid, slot, of, failed);
    }
    reverted = RevertToSelf();
    /* A thread that cannot stop answering for the slot would go on to act
     * as it in the next call it is handed, so the process ends. */
    NN_ASSERT(reverted, "RevertToSelf failed after impersonating a slot");
  }
  LocalFree(slot);
  return error;
}

uint32_t nn_slot_end_processes(const wchar_t *account, uint32_t wait_seconds,
                               uint64_t *ended, uint32_t *pid,
                               const char **failed) {
  PSID slot = NULL;
  struct nn_sweep sweep;

  *ended = 0;
  *pid = 0;
  *failed = NULL;
  if (!ConvertStringSidToSidW(account, &slot)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  sweep = nn_sweep_account(slot, SWEEP_EXIT_CODE, wait_seconds);
  LocalFree(slot);
  *ended = sweep.ended > 0 ? (uint64_t)sweep.ended : 0;
  *pid = sweep.pid;
  switch (sweep.outcome) {
  case NN_SWEEP_DONE:
    return ERROR_SUCCESS;
  case NN_SWEEP_UNLISTED:
    *failed = "listing the processes";
    return sweep.error;
  case NN_SWEEP_UNENDED:
    *failed = "ending a process";
    return sweep.error;
  case NN_SWEEP_LINGERING:
    *failed = "waiting for the processes to end";
    return ERROR_TIMEOUT;
  }
  return ERROR_GEN_FAILURE;
}

/* The name a member is known by without its domain: what follows the last
 * backslash. */
static const wchar_t *bare_name(const wchar_t *name) {
  const wchar_t *slash = wcsrchr(name, L'\\');

  return slash == NULL ? name : slash + 1;
}

/* The UTF-16 units the names of the READ members that are users take as a
 * multi-string, each with its NUL and the list's closing NUL, in
 * *CHARS; whether the count fits a buffer's size. */
static int members_size(const LOCALGROUP_MEMBERS_INFO_1 *members, DWORD read,
                        size_t *chars) {
  const size_t most = SIZE_MAX / sizeof(wchar_t);
  size_t total = 1;
  DWORD i;

  for (i = 0; i < read; i++) {
    size_t needed;

    if (members[i].lgrmi1_sidusage != SidTypeUser) {
      continue;
    }
    needed = wcslen(bare_name(members[i].lgrmi1_name)) + 1;
    if (needed > most - total) {
      return 0;
    }
    total += needed;
  }
  *chars = total;
  return 1;
}

uint32_t nn_slot_members(const wchar_t *group, wchar_t **names,
                         const char **failed) {
  LOCALGROUP_MEMBERS_INFO_1 *members = NULL;
  DWORD read = 0;
  DWORD total = 0;
  DWORD_PTR resume = 0;
  NET_API_STATUS status;
  size_t chars = 1;
  size_t at = 0;
  DWORD error;
  DWORD i;

  *names = NULL;
  *failed = NULL;
  status = NetLocalGroupGetMembers(NULL, group, 1, (LPBYTE *)&members,
                                   MAX_PREFERRED_LENGTH, &read, &total,
                                   &resume);
  if (status == NERR_GroupNotFound || status == ERROR_NO_SUCH_ALIAS) {
    return ERROR_SUCCESS;
  }
  if (status != NERR_Success) {
    *failed = "NetLocalGroupGetMembers";
    return status;
  }
  if (!members_size(members, read, &chars)) {
    NetApiBufferFree(members);
    *failed = "the members' names";
    return ERROR_ARITHMETIC_OVERFLOW;
  }
  *names = LocalAlloc(LMEM_FIXED, chars * sizeof(wchar_t));
  if (*names == NULL) {
    /* NetApiBufferFree may change the thread's last error. */
    error = GetLastError();
    NetApiBufferFree(members);
    *failed = "LocalAlloc";
    return error;
  }
  for (i = 0; i < read; i++) {
    if (members[i].lgrmi1_sidusage == SidTypeUser) {
      const wchar_t *name = bare_name(members[i].lgrmi1_name);
      size_t length = wcslen(name) + 1;

      wmemcpy(*names + at, name, length);
      at += length;
    }
  }
  (*names)[at] = L'\0';
  NetApiBufferFree(members);
  return ERROR_SUCCESS;
}

#else /* !_WIN32 */

uint32_t nn_slot_logon(const wchar_t *name, const wchar_t *password,
                       const wchar_t *group, const wchar_t *container,
                       const wchar_t *capabilities, wchar_t **sid,
                       wchar_t **logon, uint64_t *session, void **token,
                       void **contained, wchar_t **why, const char **failed) {
  (void)name;
  (void)password;
  (void)group;
  (void)container;
  (void)capabilities;
  *sid = NULL;
  *logon = NULL;
  *session = 0;
  *token = NULL;
  *contained = NULL;
  *why = NULL;
  *failed = NULL;
  return NN_SLOT_NOT_ON_WINDOWS;
}

uint32_t nn_slot_lock_open(const wchar_t *path, void **lock,
                           const char **failed) {
  (void)path;
  *lock = NULL;
  *failed = NULL;
  return NN_SLOT_NOT_ON_WINDOWS;
}

#endif
