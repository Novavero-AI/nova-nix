#ifdef _WIN32
/* SHGetKnownFolderPath and the account and policy calls below are Windows
 * Vista's, and the system-preferred generator BCryptGenRandom is asked for
 * needs Vista with its second service pack, so a toolchain whose default
 * is older is told the version before any header names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#endif

#include "nn_build_accounts.h"
#include "nn_winfs.h"

#ifdef _WIN32

#include <windows.h>
#include <aclapi.h>
#include <bcrypt.h>
#include <lmaccess.h>
#include <lmapibuf.h>
#include <lmerr.h>
#include <ntsecapi.h>
#include <sddl.h>
#include <shlobj.h>
#include <stddef.h>
#include <stdlib.h>
#include <string.h>

/* The flags of an account the build accounts are: its logon script flag,
 * which Windows asks of every account, and its password never expiring;
 * and then that it cannot change its password. */
#define ACCOUNT_BASE_FLAGS (UF_SCRIPT | UF_DONT_EXPIRE_PASSWD)
#define ACCOUNT_FLAGS (ACCOUNT_BASE_FLAGS | UF_PASSWD_CANT_CHANGE)

/* The key whose values name the accounts the sign-in screen does not list,
 * each with the value 0, and the value an account that is hidden has. */
#define HIDDEN_ACCOUNTS_KEY                                                    \
  L"SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion\\Winlogon\\"               \
  L"SpecialAccounts\\UserList"
#define HIDDEN_ACCOUNT_VALUE 0

/* How many characters the list of account names starts with room for; it
 * doubles when it is full. */
#define NAME_LIST_INITIAL_CHARS 256

/* The system's temporary directory, below the Windows directory. */
#define WINDOWS_TEMP_SUFFIX L"\\Temp"

/* The most bytes a password file may have: far more than the file of the
 * most accounts an install makes, so a file of any other size is not one
 * nova-nix wrote. */
#define PASSWORD_FILE_MAX_BYTES (1024UL * 1024UL)

/* What a call that finds a group or an account other than the one it was
 * given the SID of answers: Windows' ERROR_INVALID_DATA. */
#define CHANGED_ERROR ERROR_INVALID_DATA

/* The folders the known-folder calls name, FOLDERID_ProgramData and
 * FOLDERID_Public of knownfolders.h, whose symbols a library of their own
 * defines; their values are fixed ABI, defined locally. */
static const GUID PROGRAM_DATA_FOLDER = {
    0x62AB5D82, 0xFDC1, 0x4DC3,
    {0xA9, 0xDD, 0x07, 0x0D, 0x1D, 0x49, 0x5D, 0x97}};
static const GUID PUBLIC_FOLDER = {
    0xDFDF76A2, 0xC82A, 0x4D63,
    {0x90, 0x6A, 0x56, 0x44, 0xAC, 0x45, 0x73, 0x85}};

/* A right of the build accounts' group, or a privilege of the service's
 * account, which the policy holds alike: its bit in a mask and its name,
 * which ntsecapi.h and winnt.h spell narrow without UNICODE. */
struct right {
  unsigned long bit;
  const wchar_t *name;
};

static const struct right RIGHTS[] = {
    {NN_BUILD_RIGHT_BATCH, L"SeBatchLogonRight"},
    {NN_BUILD_RIGHT_DENY_INTERACTIVE, L"SeDenyInteractiveLogonRight"},
    {NN_BUILD_RIGHT_DENY_NETWORK, L"SeDenyNetworkLogonRight"},
    {NN_BUILD_RIGHT_DENY_REMOTE_INTERACTIVE,
     L"SeDenyRemoteInteractiveLogonRight"},
    {NN_BUILD_RIGHT_DENY_SERVICE, L"SeDenyServiceLogonRight"},
    {NN_BUILD_PRIVILEGE_ASSIGN_PRIMARY_TOKEN, L"SeAssignPrimaryTokenPrivilege"},
    {NN_BUILD_PRIVILEGE_INCREASE_QUOTA, L"SeIncreaseQuotaPrivilege"},
    {NN_BUILD_PRIVILEGE_CREATE_SYMBOLIC_LINK, L"SeCreateSymbolicLinkPrivilege"},
};
#define RIGHT_COUNT (sizeof RIGHTS / sizeof RIGHTS[0])

unsigned long nn_build_random(unsigned char *bytes, unsigned long length,
                              const char **failed) {
  NTSTATUS status;

  *failed = NULL;
  status = BCryptGenRandom(NULL, bytes, length, BCRYPT_USE_SYSTEM_PREFERRED_RNG);
  if (status != 0) {
    *failed = "BCryptGenRandom";
    return LsaNtStatusToWinError(status);
  }
  return ERROR_SUCCESS;
}

/* A copy of the text SOURCE, an empty one where it is NULL, in *COPY for
 * the caller to LocalFree. */
static DWORD copy_text(const wchar_t *source, wchar_t **copy,
                       const char **failed) {
  size_t chars = source == NULL ? 0 : wcslen(source);

  *copy = LocalAlloc(LMEM_FIXED, (chars + 1) * sizeof(wchar_t));
  if (*copy == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (chars != 0) {
    wmemcpy(*copy, source, chars);
  }
  (*copy)[chars] = L'\0';
  return ERROR_SUCCESS;
}

/* The binary SID the text SID is, in *SID for the caller to LocalFree. */
static DWORD sid_from_text(const wchar_t *text, PSID *sid,
                           const char **failed) {
  if (!ConvertStringSidToSidW(text, sid)) {
    *sid = NULL;
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* Whether the account or group NAME, of the KIND nn_account_sid takes, is
 * there, in *FOUND, and has the SID EXPECTED, in *SAME.  The name is looked
 * up among this machine's accounts alone. */
static DWORD name_has_sid(const wchar_t *name, int kind,
                          const wchar_t *expected, int *found, int *same,
                          const char **failed) {
  wchar_t *sid = NULL;
  DWORD error = nn_account_sid(name, kind, &sid, failed);

  *found = 0;
  *same = 0;
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (sid != NULL) {
    *found = 1;
    *same = _wcsicmp(sid, expected) == 0;
    LocalFree(sid);
  }
  return ERROR_SUCCESS;
}

/* The SID of the account or group NAME that a call has just made or just
 * seen made, in *SID: the name is there, or the call fails. */
static DWORD sid_of_name(const wchar_t *name, int kind, wchar_t **sid,
                         const char **failed) {
  DWORD error = nn_account_sid(name, kind, sid, failed);

  if (error == ERROR_SUCCESS && *sid == NULL) {
    *failed = "nn_account_sid";
    return ERROR_NONE_MAPPED;
  }
  return error;
}

/* Check that the local group GROUP is the one with the SID SID: the call
 * fails for one that is another or is gone. */
static DWORD check_group(const wchar_t *group, const wchar_t *sid,
                         const char **failed) {
  int found = 0;
  int same = 0;
  DWORD error = name_has_sid(group, NN_ACCOUNT_GROUP, sid, &found, &same,
                             failed);

  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!found || !same) {
    *failed = "the group is not the one nova-nix looked at";
    return CHANGED_ERROR;
  }
  return ERROR_SUCCESS;
}

/* ------------------------------------------------------------------ */
/* The machine and the names                                           */
/* ------------------------------------------------------------------ */

unsigned long nn_build_domain_controller(int *controller, const char **failed) {
  OSVERSIONINFOEXW version;
  ULONGLONG condition;
  DWORD error;

  *controller = 0;
  *failed = NULL;
  memset(&version, 0, sizeof version);
  version.dwOSVersionInfoSize = sizeof version;
  version.wProductType = VER_NT_DOMAIN_CONTROLLER;
  condition = VerSetConditionMask(0, VER_PRODUCT_TYPE, VER_EQUAL);
  if (VerifyVersionInfoW(&version, VER_PRODUCT_TYPE, condition)) {
    *controller = 1;
    return ERROR_SUCCESS;
  }
  error = GetLastError();
  if (error == ERROR_OLD_WIN_VERSION) {
    /* The answer for a product type that is another. */
    return ERROR_SUCCESS;
  }
  *failed = "VerifyVersionInfoW";
  return error;
}

/* RtlGetVersion of ntdll, which is always loaded but not on the link line:
 * it answers the system's own version, where the version calls of kernel32
 * answer the one the process's manifest names. */
typedef LONG(NTAPI *nn_rtl_get_version)(OSVERSIONINFOW *);

unsigned long nn_build_windows_build(unsigned long *build, const char **failed) {
  HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
  nn_rtl_get_version get_version =
      ntdll == NULL
          ? NULL
          : (nn_rtl_get_version)GetProcAddress(ntdll, "RtlGetVersion");
  OSVERSIONINFOW version;

  *build = 0;
  *failed = NULL;
  if (get_version == NULL) {
    *failed = "RtlGetVersion";
    return ERROR_PROC_NOT_FOUND;
  }
  memset(&version, 0, sizeof version);
  version.dwOSVersionInfoSize = sizeof version;
  if (get_version(&version) != 0) {
    *failed = "RtlGetVersion";
    return ERROR_GEN_FAILURE;
  }
  *build = version.dwBuildNumber;
  return ERROR_SUCCESS;
}

/* Give the SID and the comment of the account or group NAME, of the kind
 * nn_account_sid takes, whose comment the Network Management call gave. */
static DWORD describe(const wchar_t *name, int kind, const wchar_t *source,
                      wchar_t **sid, wchar_t **comment, const char **failed) {
  DWORD error = sid_of_name(name, kind, sid, failed);

  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = copy_text(source, comment, failed);
  if (error != ERROR_SUCCESS) {
    LocalFree(*sid);
    *sid = NULL;
  }
  return error;
}

unsigned long nn_build_name_info(const wchar_t *name, int *kind,
                                 wchar_t **sid, wchar_t **comment,
                                 const char **failed) {
  USER_INFO_1 *user = NULL;
  LOCALGROUP_INFO_1 *group = NULL;
  NET_API_STATUS status;
  DWORD error;

  *kind = NN_BUILD_NAME_FREE;
  *sid = NULL;
  *comment = NULL;
  *failed = NULL;
  status = NetUserGetInfo(NULL, name, 1, (LPBYTE *)&user);
  if (status == NERR_Success) {
    error = describe(name, NN_ACCOUNT_USER, user->usri1_comment, sid, comment,
                     failed);
    NetApiBufferFree(user);
    if (error == ERROR_SUCCESS) {
      *kind = NN_BUILD_NAME_USER;
    }
    return error;
  }
  if (status != NERR_UserNotFound) {
    *failed = "NetUserGetInfo";
    return status;
  }
  status = NetLocalGroupGetInfo(NULL, name, 1, (LPBYTE *)&group);
  if (status == NERR_Success) {
    error = describe(name, NN_ACCOUNT_GROUP, group->lgrpi1_comment, sid,
                     comment, failed);
    NetApiBufferFree(group);
    if (error == ERROR_SUCCESS) {
      *kind = NN_BUILD_NAME_GROUP;
    }
    return error;
  }
  if (status != NERR_GroupNotFound && status != ERROR_NO_SUCH_ALIAS) {
    *failed = "NetLocalGroupGetInfo";
    return status;
  }
  return ERROR_SUCCESS;
}

/* Append NAME and its NUL to the list of names in *TEXT, which holds
 * *CAPACITY characters and *USED of them, with room kept for the NUL that
 * ends the list.  The list is the C library's, grown as it needs. */
static DWORD append_name(wchar_t **text, size_t *used, size_t *capacity,
                         const wchar_t *name) {
  size_t chars = wcslen(name) + 1;

  if (*used + chars + 1 > *capacity) {
    size_t grown = *capacity == 0 ? NAME_LIST_INITIAL_CHARS : *capacity;
    wchar_t *bigger;

    while (*used + chars + 1 > grown) {
      grown *= 2;
    }
    bigger = realloc(*text, grown * sizeof(wchar_t));
    if (bigger == NULL) {
      return ERROR_NOT_ENOUGH_MEMORY;
    }
    *text = bigger;
    *capacity = grown;
  }
  wmemcpy(*text + *used, name, chars);
  *used += chars;
  return ERROR_SUCCESS;
}

/* Append to the list the name of each of the COUNT accounts in ENTRIES
 * that starts with the PREFIX_CHARS characters of PREFIX, in any case. */
static DWORD append_matches(const USER_INFO_0 *entries, DWORD count,
                            const wchar_t *prefix, size_t prefix_chars,
                            wchar_t **text, size_t *used, size_t *capacity) {
  DWORD i;
  DWORD error = ERROR_SUCCESS;

  for (i = 0; i < count && error == ERROR_SUCCESS; i++) {
    if (_wcsnicmp(entries[i].usri0_name, prefix, prefix_chars) == 0) {
      error = append_name(text, used, capacity, entries[i].usri0_name);
    }
  }
  return error;
}

unsigned long nn_build_account_names(const wchar_t *prefix, wchar_t **names,
                                     const char **failed) {
  size_t prefix_chars = wcslen(prefix);
  wchar_t *text = NULL;
  size_t used = 0;
  size_t capacity = 0;
  DWORD resume = 0;
  NET_API_STATUS status;
  DWORD error = ERROR_SUCCESS;

  *names = NULL;
  *failed = NULL;
  do {
    USER_INFO_0 *entries = NULL;
    DWORD read = 0;
    DWORD total = 0;

    status = NetUserEnum(NULL, 0, FILTER_NORMAL_ACCOUNT, (LPBYTE *)&entries,
                         MAX_PREFERRED_LENGTH, &read, &total, &resume);
    if (status != NERR_Success && status != ERROR_MORE_DATA) {
      *failed = "NetUserEnum";
      error = status;
      break;
    }
    error = append_matches(entries, read, prefix, prefix_chars, &text, &used,
                           &capacity);
    if (entries != NULL) {
      NetApiBufferFree(entries);
    }
    if (error != ERROR_SUCCESS) {
      *failed = "realloc";
    }
  } while (status == ERROR_MORE_DATA && error == ERROR_SUCCESS);
  if (error == ERROR_SUCCESS) {
    /* The list ends with a NUL after the last name's, and an empty list
     * is that NUL alone. */
    *names = LocalAlloc(LMEM_FIXED, (used + 1) * sizeof(wchar_t));
    if (*names == NULL) {
      *failed = "LocalAlloc";
      error = GetLastError();
    } else {
      if (used != 0) {
        wmemcpy(*names, text, used);
      }
      (*names)[used] = L'\0';
    }
  }
  free(text);
  return error;
}

/* ------------------------------------------------------------------ */
/* The group and the accounts                                          */
/* ------------------------------------------------------------------ */

unsigned long nn_build_group_make(const wchar_t *name, const wchar_t *comment,
                                  wchar_t **sid, const char **failed) {
  LOCALGROUP_INFO_1 info;
  DWORD bad_field = 0;
  NET_API_STATUS status;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  info.lgrpi1_name = (LPWSTR)name;
  info.lgrpi1_comment = (LPWSTR)comment;
  status = NetLocalGroupAdd(NULL, 1, (LPBYTE)&info, &bad_field);
  if (status != NERR_Success) {
    *failed = "NetLocalGroupAdd";
    return status;
  }
  error = sid_of_name(name, NN_ACCOUNT_GROUP, sid, failed);
  if (error != ERROR_SUCCESS) {
    /* A group whose SID is not known is one nothing could be told to
     * delete later, so the group made a moment ago is deleted now. */
    NetLocalGroupDel(NULL, name);
  }
  return error;
}

unsigned long nn_build_group_remove(const wchar_t *name, const wchar_t *sid,
                                    const char **failed) {
  int found = 0;
  int same = 0;
  NET_API_STATUS status;
  DWORD error;

  *failed = NULL;
  error = name_has_sid(name, NN_ACCOUNT_GROUP, sid, &found, &same, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!found) {
    return ERROR_SUCCESS;
  }
  if (!same) {
    *failed = "the group is not the one nova-nix looked at";
    return CHANGED_ERROR;
  }
  status = NetLocalGroupDel(NULL, name);
  if (status != NERR_Success && status != NERR_GroupNotFound &&
      status != ERROR_NO_SUCH_ALIAS) {
    *failed = "NetLocalGroupDel";
    return status;
  }
  return ERROR_SUCCESS;
}

/* Hide the account NAME from the sign-in screen: the entry that names it,
 * with the value 0, in the key of the accounts the screen does not list.
 * The key is made where the machine has none. */
static DWORD hide_account(const wchar_t *name, const char **failed) {
  HKEY key = NULL;
  DWORD hidden = HIDDEN_ACCOUNT_VALUE;
  LONG status;

  status = RegCreateKeyExW(HKEY_LOCAL_MACHINE, HIDDEN_ACCOUNTS_KEY, 0, NULL,
                           REG_OPTION_NON_VOLATILE, KEY_SET_VALUE, NULL, &key,
                           NULL);
  if (status != ERROR_SUCCESS) {
    *failed = "RegCreateKeyExW";
    return (DWORD)status;
  }
  status = RegSetValueExW(key, name, 0, REG_DWORD, (const BYTE *)&hidden,
                          sizeof hidden);
  if (status != ERROR_SUCCESS) {
    *failed = "RegSetValueExW";
  }
  RegCloseKey(key);
  return (DWORD)status;
}

/* Take the entry that hides the account NAME away, and only that entry:
 * the keys it is in may be the machine's before this and stay.  An entry
 * or a key that is not there is taken away. */
static DWORD unhide_account(const wchar_t *name, const char **failed) {
  HKEY key = NULL;
  LONG status;

  status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, HIDDEN_ACCOUNTS_KEY, 0,
                         KEY_SET_VALUE, &key);
  if (status == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  if (status != ERROR_SUCCESS) {
    *failed = "RegOpenKeyExW";
    return (DWORD)status;
  }
  status = RegDeleteValueW(key, name);
  RegCloseKey(key);
  if (status == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  if (status != ERROR_SUCCESS) {
    *failed = "RegDeleteValueW";
  }
  return (DWORD)status;
}

unsigned long nn_build_account_make(const wchar_t *name,
                                    const wchar_t *password,
                                    const wchar_t *comment, wchar_t **sid,
                                    const char **failed) {
  USER_INFO_1 user;
  DWORD bad_field = 0;
  NET_API_STATUS status;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  memset(&user, 0, sizeof user);
  user.usri1_name = (LPWSTR)name;
  user.usri1_password = (LPWSTR)password;
  user.usri1_priv = USER_PRIV_USER;
  user.usri1_comment = (LPWSTR)comment;
  user.usri1_flags = ACCOUNT_BASE_FLAGS;
  status = NetUserAdd(NULL, 1, (LPBYTE)&user, &bad_field);
  if (status != NERR_Success) {
    *failed = "NetUserAdd";
    return status;
  }
  error = sid_of_name(name, NN_ACCOUNT_USER, sid, failed);
  if (error != ERROR_SUCCESS) {
    /* An account whose SID is not known is one nothing could be told to
     * delete later, so the account made a moment ago is deleted now. */
    NetUserDel(NULL, name);
  }
  return error;
}

unsigned long nn_build_account_verify(const wchar_t *name, const wchar_t *sid,
                                      const wchar_t *comment,
                                      const char **failed) {
  USER_INFO_1 *user = NULL;
  NET_API_STATUS status;
  int found = 0;
  int same = 0;
  int marked;
  DWORD error;

  *failed = NULL;
  status = NetUserGetInfo(NULL, name, 1, (LPBYTE *)&user);
  if (status != NERR_Success) {
    *failed = "NetUserGetInfo";
    return status;
  }
  marked = comment == NULL ||
           wcscmp(user->usri1_comment == NULL ? L"" : user->usri1_comment,
                  comment) == 0;
  NetApiBufferFree(user);
  if (!marked) {
    *failed = "the account's comment is not the one nova-nix looked at";
    return CHANGED_ERROR;
  }
  error = name_has_sid(name, NN_ACCOUNT_USER, sid, &found, &same, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!found || !same) {
    *failed = "the account is not the one nova-nix looked at";
    return CHANGED_ERROR;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_build_account_password(const wchar_t *name,
                                        const wchar_t *password,
                                        const char **failed) {
  USER_INFO_1003 reset;
  DWORD bad_field = 0;
  NET_API_STATUS status;

  *failed = NULL;
  reset.usri1003_password = (LPWSTR)password;
  status = NetUserSetInfo(NULL, name, 1003, (LPBYTE)&reset, &bad_field);
  if (status != NERR_Success) {
    *failed = "NetUserSetInfo(password)";
  }
  return status;
}

unsigned long nn_build_account_configure(const wchar_t *name,
                                         const wchar_t *sid,
                                         const wchar_t *group,
                                         const wchar_t *group_sid,
                                         const char **failed) {
  USER_INFO_1008 flags;
  LOCALGROUP_MEMBERS_INFO_0 member;
  PSID account = NULL;
  DWORD bad_field = 0;
  NET_API_STATUS status;
  DWORD error;

  *failed = NULL;
  error = nn_build_account_verify(name, sid, NULL, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = check_group(group, group_sid, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* The flag that stops the account changing its password is set on the
   * account once it is there. */
  flags.usri1008_flags = ACCOUNT_FLAGS;
  status = NetUserSetInfo(NULL, name, 1008, (LPBYTE)&flags, &bad_field);
  if (status != NERR_Success) {
    *failed = "NetUserSetInfo(flags)";
    return status;
  }
  error = sid_from_text(sid, &account, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  member.lgrmi0_sid = account;
  status = NetLocalGroupAddMembers(NULL, group, 0, (LPBYTE)&member, 1);
  LocalFree(account);
  if (status != NERR_Success && status != ERROR_MEMBER_IN_ALIAS) {
    *failed = "NetLocalGroupAddMembers";
    return status;
  }
  return hide_account(name, failed);
}

unsigned long nn_build_account_remove(const wchar_t *name, const wchar_t *sid,
                                      const char **failed) {
  NET_API_STATUS status;
  int found = 0;
  int same = 0;
  DWORD error;

  *failed = NULL;
  error = name_has_sid(name, NN_ACCOUNT_USER, sid, &found, &same, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (found && !same) {
    *failed = "the account is not the one nova-nix looked at";
    return CHANGED_ERROR;
  }
  /* The account is deleted before its entry is taken from the sign-in
   * screen's list, so that an account that could not be deleted stays
   * hidden, and an entry whose account is gone is taken by a run again,
   * which finds no account. */
  if (found) {
    status = NetUserDel(NULL, name);
    if (status != NERR_Success && status != NERR_UserNotFound) {
      *failed = "NetUserDel";
      return status;
    }
  }
  return unhide_account(name, failed);
}

/* ------------------------------------------------------------------ */
/* Rights                                                              */
/* ------------------------------------------------------------------ */

/* The local security policy, opened to look accounts up and grant them
 * rights. */
static DWORD open_policy(LSA_HANDLE *policy, const char **failed) {
  LSA_OBJECT_ATTRIBUTES attributes;
  DWORD error;

  memset(&attributes, 0, sizeof attributes);
  *policy = NULL;
  error = LsaNtStatusToWinError(LsaOpenPolicy(
      NULL, &attributes, POLICY_CREATE_ACCOUNT | POLICY_LOOKUP_NAMES, policy));
  if (error != ERROR_SUCCESS) {
    *failed = "LsaOpenPolicy";
    *policy = NULL;
  }
  return error;
}

/* The LSA strings of the rights in MASK, in STRINGS, which holds
 * RIGHT_COUNT of them, and how many there are, in *COUNT. */
static void right_strings(unsigned long mask, LSA_UNICODE_STRING *strings,
                          ULONG *count) {
  size_t i;

  *count = 0;
  for (i = 0; i < RIGHT_COUNT; i++) {
    if ((mask & RIGHTS[i].bit) != 0) {
      LSA_UNICODE_STRING *string = &strings[*count];

      string->Buffer = (PWSTR)RIGHTS[i].name;
      string->Length = (USHORT)(wcslen(RIGHTS[i].name) * sizeof(WCHAR));
      string->MaximumLength = (USHORT)(string->Length + sizeof(WCHAR));
      (*count)++;
    }
  }
}

/* The bit of the right the LSA string NAME names, 0 for another. */
static unsigned long right_bit(const LSA_UNICODE_STRING *name) {
  size_t i;

  for (i = 0; i < RIGHT_COUNT; i++) {
    size_t length = wcslen(RIGHTS[i].name) * sizeof(WCHAR);

    if (name->Length == length &&
        _wcsnicmp(name->Buffer, RIGHTS[i].name, wcslen(RIGHTS[i].name)) == 0) {
      return RIGHTS[i].bit;
    }
  }
  return 0;
}

unsigned long nn_build_rights_held(const wchar_t *sid, unsigned long *held,
                                   unsigned long *total, const char **failed) {
  PSID group = NULL;
  LSA_HANDLE policy = NULL;
  LSA_UNICODE_STRING *rights = NULL;
  ULONG count = 0;
  ULONG i;
  DWORD error;

  *held = 0;
  *total = 0;
  *failed = NULL;
  error = sid_from_text(sid, &group, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = open_policy(&policy, failed);
  if (error != ERROR_SUCCESS) {
    LocalFree(group);
    return error;
  }
  error = LsaNtStatusToWinError(
      LsaEnumerateAccountRights(policy, group, &rights, &count));
  if (error == ERROR_FILE_NOT_FOUND) {
    /* A group that holds no right is not known to the policy at all. */
    error = ERROR_SUCCESS;
  } else if (error != ERROR_SUCCESS) {
    *failed = "LsaEnumerateAccountRights";
  } else {
    for (i = 0; i < count; i++) {
      *held |= right_bit(&rights[i]);
    }
    *total = count;
    LsaFreeMemory(rights);
  }
  LsaClose(policy);
  LocalFree(group);
  return error;
}

/* Grant the account or group with the SID BINARY the COUNT rights of
 * STRINGS. */
static DWORD grant_rights(PSID binary, LSA_UNICODE_STRING *strings, ULONG count,
                          const char **failed) {
  LSA_HANDLE policy = NULL;
  DWORD error = open_policy(&policy, failed);

  if (error == ERROR_SUCCESS) {
    error = LsaNtStatusToWinError(
        LsaAddAccountRights(policy, binary, strings, count));
    if (error != ERROR_SUCCESS) {
      *failed = "LsaAddAccountRights";
    }
    LsaClose(policy);
  }
  return error;
}

unsigned long nn_build_rights_add(const wchar_t *group, const wchar_t *sid,
                                  unsigned long mask, const char **failed) {
  PSID binary = NULL;
  LSA_UNICODE_STRING strings[RIGHT_COUNT];
  ULONG count;
  DWORD error;

  *failed = NULL;
  right_strings(mask, strings, &count);
  if (count == 0) {
    return ERROR_SUCCESS;
  }
  error = check_group(group, sid, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = sid_from_text(sid, &binary, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = grant_rights(binary, strings, count, failed);
  LocalFree(binary);
  return error;
}

unsigned long nn_build_rights_grant(const wchar_t *sid, unsigned long mask,
                                    const char **failed) {
  PSID binary = NULL;
  LSA_UNICODE_STRING strings[RIGHT_COUNT];
  ULONG count;
  DWORD error;

  *failed = NULL;
  right_strings(mask, strings, &count);
  if (count == 0) {
    return ERROR_SUCCESS;
  }
  error = sid_from_text(sid, &binary, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = grant_rights(binary, strings, count, failed);
  LocalFree(binary);
  return error;
}

/* Take rights from the group with the SID SID: the COUNT rights of STRINGS,
 * or, where ALL_RIGHTS is TRUE, every right the group holds, which also
 * removes the policy's record of the group (STRINGS and COUNT are then not
 * read). */
static DWORD withdraw_rights(const wchar_t *sid, BOOLEAN all_rights,
                             LSA_UNICODE_STRING *strings, ULONG count,
                             const char **failed) {
  PSID binary = NULL;
  LSA_HANDLE policy = NULL;
  DWORD error = sid_from_text(sid, &binary, failed);

  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = open_policy(&policy, failed);
  if (error == ERROR_SUCCESS) {
    error = LsaNtStatusToWinError(
        LsaRemoveAccountRights(policy, binary, all_rights, strings, count));
    if (error == ERROR_FILE_NOT_FOUND) {
      /* A group the policy does not know holds no right to lose. */
      error = ERROR_SUCCESS;
    } else if (error != ERROR_SUCCESS) {
      *failed = "LsaRemoveAccountRights";
    }
    LsaClose(policy);
  }
  LocalFree(binary);
  return error;
}

/* The undo of an install takes back the rights the install granted and no
 * others: where the group or the account stays, a right it holds that the
 * install did not grant is not the install's to take. */
unsigned long nn_build_rights_remove(const wchar_t *sid, unsigned long mask,
                                     const char **failed) {
  LSA_UNICODE_STRING strings[RIGHT_COUNT];
  ULONG count;

  *failed = NULL;
  right_strings(mask, strings, &count);
  if (count == 0) {
    return ERROR_SUCCESS;
  }
  return withdraw_rights(sid, FALSE, strings, count, failed);
}

/* An uninstall takes every right the group or the account holds, those of
 * other parties included, and the policy's record of it.  A group is deleted
 * next, and a right left on the SID of a group that is gone would stay in
 * the policy with nothing to name it.  The service's account is the one its
 * SID names, which no uninstall deletes: its rights are taken so that a
 * machine that has no service holds none for it. */
unsigned long nn_build_rights_remove_all(const wchar_t *sid,
                                         const char **failed) {
  *failed = NULL;
  return withdraw_rights(sid, TRUE, NULL, 0, failed);
}

/* ------------------------------------------------------------------ */
/* Directories and the entries that deny the group                     */
/* ------------------------------------------------------------------ */

/* A copy of the folder the known-folder call gave, in *PATH for the caller
 * to LocalFree.  The call's own buffer is released whether it succeeded or
 * not, as the call requires. */
static DWORD take_known_folder(HRESULT result, PWSTR known, wchar_t **path,
                               const char **failed) {
  DWORD error;

  if (FAILED(result)) {
    *failed = "SHGetKnownFolderPath";
    /* A Win32 error as an HRESULT carries its code in the low word. */
    error = HRESULT_FACILITY(result) == FACILITY_WIN32 ? HRESULT_CODE(result)
                                                       : ERROR_GEN_FAILURE;
  } else {
    error = copy_text(known, path, failed);
  }
  CoTaskMemFree(known);
  return error;
}

/* The Windows directory, in WINDOWS, which holds MAX_PATH characters. */
static DWORD windows_directory(wchar_t *windows, const char **failed) {
  UINT chars = GetSystemWindowsDirectoryW(windows, MAX_PATH);

  if (chars == 0 || chars >= MAX_PATH) {
    *failed = "GetSystemWindowsDirectoryW";
    return chars == 0 ? GetLastError() : ERROR_INSUFFICIENT_BUFFER;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_build_directory(int which, wchar_t **path,
                                 const char **failed) {
  wchar_t windows[MAX_PATH];
  wchar_t composed[MAX_PATH + sizeof WINDOWS_TEMP_SUFFIX / sizeof(wchar_t)];
  PWSTR known = NULL;
  HRESULT result;
  DWORD error;

  *path = NULL;
  *failed = NULL;
  switch (which) {
  case NN_BUILD_DIR_PROGRAM_DATA:
    result = SHGetKnownFolderPath(&PROGRAM_DATA_FOLDER, 0, NULL, &known);
    return take_known_folder(result, known, path, failed);
  case NN_BUILD_DIR_PUBLIC:
    result = SHGetKnownFolderPath(&PUBLIC_FOLDER, 0, NULL, &known);
    return take_known_folder(result, known, path, failed);
  case NN_BUILD_DIR_DRIVE_ROOT:
    error = windows_directory(windows, failed);
    if (error != ERROR_SUCCESS) {
      return error;
    }
    if (!GetVolumePathNameW(windows, composed, MAX_PATH)) {
      *failed = "GetVolumePathNameW";
      return GetLastError();
    }
    return copy_text(composed, path, failed);
  case NN_BUILD_DIR_WINDOWS_TEMP:
    error = windows_directory(windows, failed);
    if (error != ERROR_SUCCESS) {
      return error;
    }
    wcscpy(composed, windows);
    wcscat(composed, WINDOWS_TEMP_SUFFIX);
    return copy_text(composed, path, failed);
  default:
    *failed = "the directory's number";
    return ERROR_INVALID_PARAMETER;
  }
}

/* The directory PATH, opened to read and to change its access control
 * list and nothing more, in *DIRECTORY.  A link is opened as itself, not
 * through, so that a link is no directory: ERROR_DIRECTORY for it and for
 * a file, with *failed NULL. */
static DWORD open_directory(const wchar_t *path, HANDLE *directory,
                            const char **failed) {
  BY_HANDLE_FILE_INFORMATION information;

  *directory = CreateFileW(
      path, READ_CONTROL | WRITE_DAC,
      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
      OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT,
      NULL);
  if (*directory == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  if (!GetFileInformationByHandle(*directory, &information)) {
    DWORD error = GetLastError();

    *failed = "GetFileInformationByHandle";
    CloseHandle(*directory);
    return error;
  }
  if ((information.dwFileAttributes & FILE_ATTRIBUTE_DIRECTORY) == 0 ||
      (information.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0) {
    CloseHandle(*directory);
    return ERROR_DIRECTORY;
  }
  return ERROR_SUCCESS;
}

/* The DACL of the open directory, in *DACL, inside the descriptor in
 * *DESCRIPTOR for the caller to LocalFree, and the descriptor's control
 * bits.  A directory with no DACL is open to everyone, and a DACL of its
 * own that held only the entry that denies the group would close the
 * directory to every account, so a directory with none is no directory to
 * add an entry to. */
static DWORD read_dacl(HANDLE directory, PSECURITY_DESCRIPTOR *descriptor,
                       PACL *dacl, SECURITY_DESCRIPTOR_CONTROL *control,
                       const char **failed) {
  DWORD revision = 0;
  DWORD error;

  *dacl = NULL;
  *descriptor = NULL;
  error = GetSecurityInfo(directory, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION,
                          NULL, NULL, dacl, NULL, descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  if (*dacl == NULL) {
    *failed = "GetSecurityInfo";
    LocalFree(*descriptor);
    *descriptor = NULL;
    return ERROR_NO_SECURITY_ON_OBJECT;
  }
  if (!GetSecurityDescriptorControl(*descriptor, control, &revision)) {
    *failed = "GetSecurityDescriptorControl";
    error = GetLastError();
    LocalFree(*descriptor);
    *descriptor = NULL;
    return error;
  }
  return ERROR_SUCCESS;
}

/* Whether the entry ACE is the one that denies the group SID, with no
 * inheritance flag, the access in MASK. */
static int is_denial(const ACE_HEADER *header, PSID group, DWORD mask) {
  const ACCESS_DENIED_ACE *ace;

  if (header->AceType != ACCESS_DENIED_ACE_TYPE || header->AceFlags != 0) {
    return 0;
  }
  ace = (const ACCESS_DENIED_ACE *)header;
  return ace->Mask == mask && EqualSid((PSID)&ace->SidStart, group);
}

/* Whether the entry at INDEX of the list is the entry is_denial describes. */
static int denial_at(PACL dacl, WORD index, PSID group, DWORD mask) {
  void *ace = NULL;

  return GetAce(dacl, index, &ace) &&
         is_denial((const ACE_HEADER *)ace, group, mask);
}

/* Whether the entry at INDEX of the list denies some account something. */
static int is_any_denial(PACL dacl, WORD index) {
  void *ace = NULL;

  return GetAce(dacl, index, &ace) &&
         ((const ACE_HEADER *)ace)->AceType == ACCESS_DENIED_ACE_TYPE;
}

/* Whether the entry that denies the group the access in MASK has effect: it
 * is in the list and every entry before it denies, as an entry after one
 * that allows the group has none.  An entry that denies another account
 * takes nothing from it, so the entries of two groups sit one behind the
 * other. */
static int denial_has_effect(PACL dacl, PSID group, DWORD mask) {
  WORD i;

  for (i = 0; i < dacl->AceCount; i++) {
    if (denial_at(dacl, i, group, mask)) {
      return 1;
    }
    if (!is_any_denial(dacl, i)) {
      return 0;
    }
  }
  return 0;
}

/* Whether the list holds the entry that denies the group the access in
 * MASK anywhere. */
static int has_denial(PACL dacl, PSID group, DWORD mask) {
  WORD i;

  for (i = 0; i < dacl->AceCount; i++) {
    if (denial_at(dacl, i, group, mask)) {
      return 1;
    }
  }
  return 0;
}

/* Copy the entries of OLD, which holds COUNT, to REBUILT in their order,
 * each as it is whatever its kind, leaving out the entry that denies GROUP
 * the access in MASK wherever it is. */
static DWORD copy_entries(PACL old, DWORD count, PACL rebuilt, BYTE revision,
                          PSID group, DWORD mask, const char **failed) {
  DWORD i;

  for (i = 0; i < count; i++) {
    void *ace = NULL;

    if (!GetAce(old, i, &ace)) {
      *failed = "GetAce";
      return GetLastError();
    }
    if (!is_denial((const ACE_HEADER *)ace, group, mask) &&
        !AddAce(rebuilt, revision, MAXDWORD, ace,
                ((const ACE_HEADER *)ace)->AceSize)) {
      *failed = "AddAce";
      return GetLastError();
    }
  }
  return ERROR_SUCCESS;
}

/* A list of the entries of OLD in their order, without the entry that
 * denies GROUP the access in MASK, and with it before them when ADD is not
 * 0.  It has the revision OLD has, and is for the caller to LocalFree. */
static DWORD rebuild_dacl(PACL old, PSID group, DWORD mask, int add,
                          PACL *rebuilt, const char **failed) {
  ACL_SIZE_INFORMATION size;
  DWORD bytes;
  DWORD error = ERROR_SUCCESS;
  BYTE revision = old->AclRevision;

  *rebuilt = NULL;
  if (!GetAclInformation(old, &size, sizeof size, AclSizeInformation)) {
    *failed = "GetAclInformation";
    return GetLastError();
  }
  bytes = size.AclBytesInUse;
  if (add) {
    bytes += sizeof(ACCESS_DENIED_ACE) - sizeof(DWORD) + GetLengthSid(group);
  }
  /* A list's length is a multiple of the DWORD. */
  bytes = (bytes + sizeof(DWORD) - 1) & ~(DWORD)(sizeof(DWORD) - 1);
  *rebuilt = LocalAlloc(LMEM_FIXED, bytes);
  if (*rebuilt == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (!InitializeAcl(*rebuilt, bytes, revision)) {
    *failed = "InitializeAcl";
    error = GetLastError();
  } else if (add && !AddAccessDeniedAceEx(*rebuilt, revision, 0, mask, group)) {
    *failed = "AddAccessDeniedAceEx";
    error = GetLastError();
  } else {
    error = copy_entries(old, size.AceCount, *rebuilt, revision, group, mask,
                         failed);
  }
  if (error != ERROR_SUCCESS) {
    LocalFree(*rebuilt);
    *rebuilt = NULL;
  }
  return error;
}

/* The control bits of a descriptor that a list's protection and its
 * inherited entries are kept by. */
#define DACL_INHERITANCE_CONTROL (SE_DACL_PROTECTED | SE_DACL_AUTO_INHERITED)

/* Give the open directory the list DACL in place of its own, and nothing
 * else of its security.  SetKernelObjectSecurity writes the list to the
 * directory the handle is open to and passes none of its entries to the
 * children, whose inherited entries the system only freezes as their own,
 * with their lists protected.  Neither SetNamedSecurityInfo nor
 * SetSecurityInfo is used, since both propagate the inheritable entries of
 * the list they set to the existing children of the directory and so rewrite
 * the inherited entries of everything below it, which on the root of the
 * drive is the whole volume.  CONTROL is the
 * control of the directory's own descriptor: the new list is protected
 * where the directory's was and unprotected where it was not, and takes
 * the flag that its entries were inherited where the directory's did, so
 * that a directory that took its entries from its parent still does.  Both
 * are set on the descriptor itself, and the matching protection flag is
 * passed too, so that neither the descriptor's bits nor the call's flags
 * alone decide whether the directory comes to be protected.  The system
 * keeps the inherited flag on a set only where the descriptor also carries
 * SE_DACL_AUTO_INHERIT_REQ, and clears it otherwise, so the request goes
 * with the flag; it changes no entry of the list. */
static DWORD write_dacl(HANDLE directory, PACL dacl,
                        SECURITY_DESCRIPTOR_CONTROL control,
                        const char **failed) {
  SECURITY_DESCRIPTOR descriptor;
  SECURITY_DESCRIPTOR_CONTROL kept = control & DACL_INHERITANCE_CONTROL;
  SECURITY_DESCRIPTOR_CONTROL requested =
      (kept & SE_DACL_AUTO_INHERITED) != 0 ? kept | SE_DACL_AUTO_INHERIT_REQ
                                           : kept;
  SECURITY_INFORMATION information = DACL_SECURITY_INFORMATION;

  if (!InitializeSecurityDescriptor(&descriptor, SECURITY_DESCRIPTOR_REVISION) ||
      !SetSecurityDescriptorDacl(&descriptor, TRUE, dacl, FALSE)) {
    *failed = "SetSecurityDescriptorDacl";
    return GetLastError();
  }
  if (!SetSecurityDescriptorControl(
          &descriptor, DACL_INHERITANCE_CONTROL | SE_DACL_AUTO_INHERIT_REQ,
          requested)) {
    *failed = "SetSecurityDescriptorControl";
    return GetLastError();
  }
  information |= (kept & SE_DACL_PROTECTED) != 0
                     ? PROTECTED_DACL_SECURITY_INFORMATION
                     : UNPROTECTED_DACL_SECURITY_INFORMATION;
  if (!SetKernelObjectSecurity(directory, information, &descriptor)) {
    *failed = "SetKernelObjectSecurity";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_build_deny_present(const wchar_t *path, const wchar_t *sid,
                                    unsigned long mask, int *present,
                                    const char **failed) {
  PSID group = NULL;
  HANDLE directory = INVALID_HANDLE_VALUE;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  PACL dacl = NULL;
  SECURITY_DESCRIPTOR_CONTROL control = 0;
  DWORD error;

  *present = 0;
  *failed = NULL;
  error = open_directory(path, &directory, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = read_dacl(directory, &descriptor, &dacl, &control, failed);
  CloseHandle(directory);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (sid != NULL) {
    error = sid_from_text(sid, &group, failed);
    if (error == ERROR_SUCCESS) {
      *present = denial_has_effect(dacl, group, (DWORD)mask)
                     ? NN_BUILD_DENY_EFFECTIVE
                     : has_denial(dacl, group, (DWORD)mask)
                           ? NN_BUILD_DENY_SHADOWED
                           : NN_BUILD_DENY_NONE;
      LocalFree(group);
    }
  }
  LocalFree(descriptor);
  return error;
}

/* Put the entry that denies the group SID the access in MASK first in the
 * list of the directory PATH where ADD is not 0 and the list has none that
 * has effect, wherever the list has it, and take it from the list where ADD
 * is 0.  A list that is as it should be is not written. */
static unsigned long edit_denial(const wchar_t *path, const wchar_t *sid,
                                 unsigned long mask, int add,
                                 const char **failed) {
  PSID group = NULL;
  HANDLE directory = INVALID_HANDLE_VALUE;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  PACL dacl = NULL;
  PACL rebuilt = NULL;
  SECURITY_DESCRIPTOR_CONTROL control = 0;
  DWORD error;

  *failed = NULL;
  error = sid_from_text(sid, &group, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = open_directory(path, &directory, failed);
  if (error == ERROR_SUCCESS) {
    error = read_dacl(directory, &descriptor, &dacl, &control, failed);
    if (error == ERROR_SUCCESS) {
      int needed = add ? !denial_has_effect(dacl, group, (DWORD)mask)
                       : has_denial(dacl, group, (DWORD)mask);

      if (needed) {
        error = rebuild_dacl(dacl, group, (DWORD)mask, add, &rebuilt, failed);
        if (error == ERROR_SUCCESS) {
          error = write_dacl(directory, rebuilt, control, failed);
          LocalFree(rebuilt);
        }
      }
      LocalFree(descriptor);
    }
    CloseHandle(directory);
  }
  LocalFree(group);
  return error;
}

unsigned long nn_build_deny_add(const wchar_t *path, const wchar_t *sid,
                                unsigned long mask, const char **failed) {
  return edit_denial(path, sid, mask, 1, failed);
}

unsigned long nn_build_deny_remove(const wchar_t *path, const wchar_t *sid,
                                   unsigned long mask, const char **failed) {
  return edit_denial(path, sid, mask, 0, failed);
}

/* ------------------------------------------------------------------ */
/* The machine-wide COM limits                                         */
/* ------------------------------------------------------------------ */

/* The registry view COM reads the limits in, which every key is opened in. */
#define COM_REGISTRY_VIEW KEY_WOW64_64KEY

/* The most bytes a limit's value may have: far more than any descriptor
 * COM can use, so a value of any other size is not one. */
#define COM_LIMIT_MAX_BYTES (1024UL * 1024UL)

/* Open the key PATH of the local machine with ACCESS in the registry view
 * COM uses.  A key that is not there is ERROR_FILE_NOT_FOUND. */
static DWORD open_com_key(const wchar_t *path, REGSAM access, HKEY *key,
                          const char **failed) {
  LONG status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, path, 0,
                              access | COM_REGISTRY_VIEW, key);

  if (status != ERROR_SUCCESS) {
    *failed = "RegOpenKeyExW";
  }
  return (DWORD)status;
}

unsigned long nn_build_com_read(const wchar_t *key_path, const wchar_t *name,
                                int *status, unsigned long *type,
                                unsigned char **bytes, unsigned long *length,
                                const char **failed) {
  HKEY key = NULL;
  DWORD kind = 0;
  DWORD size = 0;
  DWORD error;
  LONG queried;
  unsigned char *held;

  *failed = NULL;
  *status = NN_BUILD_COM_ABSENT;
  *type = 0;
  *bytes = NULL;
  *length = 0;
  error = open_com_key(key_path, KEY_QUERY_VALUE, &key, failed);
  if (error == ERROR_FILE_NOT_FOUND) {
    *failed = NULL;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  queried = RegQueryValueExW(key, name, NULL, &kind, NULL, &size);
  if (queried == ERROR_FILE_NOT_FOUND) {
    RegCloseKey(key);
    return ERROR_SUCCESS;
  }
  if (queried != ERROR_SUCCESS) {
    *failed = "RegQueryValueExW";
    RegCloseKey(key);
    return (DWORD)queried;
  }
  if (kind != REG_BINARY) {
    *status = NN_BUILD_COM_OTHER;
    *type = kind;
    RegCloseKey(key);
    return ERROR_SUCCESS;
  }
  if (size > COM_LIMIT_MAX_BYTES) {
    *failed = "RegQueryValueExW";
    RegCloseKey(key);
    return ERROR_FILE_TOO_LARGE;
  }
  /* A value of no bytes is a binary value with nothing in it, which is no
   * descriptor, and is given as bytes of length 0. */
  held = size > 0 ? LocalAlloc(LMEM_FIXED, size) : NULL;
  if (size > 0 && held == NULL) {
    *failed = "LocalAlloc";
    RegCloseKey(key);
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (size > 0) {
    queried = RegQueryValueExW(key, name, NULL, &kind, held, &size);
    if (queried != ERROR_SUCCESS) {
      /* The value changed between the two calls, or went. */
      *failed = "RegQueryValueExW";
      LocalFree(held);
      RegCloseKey(key);
      return (DWORD)queried;
    }
  }
  RegCloseKey(key);
  *status = NN_BUILD_COM_BINARY;
  *type = REG_BINARY;
  *bytes = held;
  *length = size;
  return ERROR_SUCCESS;
}

/* RtlValidRelativeSecurityDescriptor of ntdll, resolved as RtlGetVersion is:
 * it checks a self-relative descriptor against the number of bytes given,
 * where IsValidSecurityDescriptor takes no length and reads the parts at the
 * offsets of the header wherever they lead. */
typedef BOOLEAN(NTAPI *nn_rtl_valid_relative)(PSECURITY_DESCRIPTOR, ULONG,
                                              SECURITY_INFORMATION);

unsigned long nn_build_com_write(const wchar_t *key_path, const wchar_t *name,
                                 const unsigned char *bytes,
                                 unsigned long length, const char **failed) {
  HMODULE ntdll;
  nn_rtl_valid_relative valid_relative;
  HKEY key = NULL;
  DWORD error;
  LONG status;

  *failed = NULL;
  /* A descriptor that Windows does not accept, or whose parts or whose own
   * size reach past the bytes given, is never written: the value is what
   * every COM server on the machine is checked against.  The parts are
   * checked within the bytes before the calls that follow the header's
   * offsets without a length are made. */
  if (bytes == NULL || length < sizeof(SECURITY_DESCRIPTOR_RELATIVE)) {
    *failed = "the descriptor is shorter than a security descriptor's header";
    return ERROR_INVALID_SECURITY_DESCR;
  }
  ntdll = GetModuleHandleW(L"ntdll.dll");
  valid_relative = ntdll == NULL ? NULL
                                 : (nn_rtl_valid_relative)GetProcAddress(
                                       ntdll,
                                       "RtlValidRelativeSecurityDescriptor");
  if (valid_relative == NULL) {
    *failed = "RtlValidRelativeSecurityDescriptor";
    return ERROR_PROC_NOT_FOUND;
  }
  /* No part is required: which parts a limit must hold is for the caller. */
  if (!valid_relative((PSECURITY_DESCRIPTOR)bytes, length, 0)) {
    *failed = "RtlValidRelativeSecurityDescriptor";
    return ERROR_INVALID_SECURITY_DESCR;
  }
  if (!IsValidSecurityDescriptor((PSECURITY_DESCRIPTOR)bytes)) {
    *failed = "IsValidSecurityDescriptor";
    return ERROR_INVALID_SECURITY_DESCR;
  }
  /* The parts may overlap, so the sum of their sizes can say the descriptor
   * is longer than the bytes given where each part lies within them.  Such a
   * value is refused too: a reader that copies as many bytes as the
   * descriptor says it has would read past it. */
  if (GetSecurityDescriptorLength((PSECURITY_DESCRIPTOR)bytes) > length) {
    *failed = "the descriptor is longer than the bytes given";
    return ERROR_INVALID_SECURITY_DESCR;
  }
  /* The key is opened, never made: a machine without it has no limits to
   * edit. */
  error = open_com_key(key_path, KEY_SET_VALUE, &key, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  status = RegSetValueExW(key, name, 0, REG_BINARY, bytes, length);
  RegCloseKey(key);
  if (status != ERROR_SUCCESS) {
    *failed = "RegSetValueExW";
  }
  return (DWORD)status;
}

unsigned long nn_build_com_policy(const wchar_t *key_path, const wchar_t *name,
                                  int *present, const char **failed) {
  HKEY key = NULL;
  DWORD error;
  LONG status;

  *failed = NULL;
  *present = 0;
  error = open_com_key(key_path, KEY_QUERY_VALUE, &key, failed);
  if (error == ERROR_FILE_NOT_FOUND) {
    *failed = NULL;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* A value of any type counts, so no data is asked for. */
  status = RegQueryValueExW(key, name, NULL, NULL, NULL, NULL);
  RegCloseKey(key);
  if (status == ERROR_SUCCESS) {
    *present = 1;
    return ERROR_SUCCESS;
  }
  if (status == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  *failed = "RegQueryValueExW";
  return (DWORD)status;
}

/* ------------------------------------------------------------------ */
/* The password file                                                   */
/* ------------------------------------------------------------------ */

/* The most characters a name on the way to the state directory has: the
 * most a name of an NTFS directory has. */
#define STATE_NAME_MAX_CHARS 255

/* The separator of the names of the walk to the state directory. */
#define STATE_NAME_SEPARATOR L'\\'

/* The rights each directory on the way to the state directory is opened
 * with: to read its attributes, which say whether it is a link, and to
 * open the entries of it, which asks no right of the handle that is the
 * directory they are relative to. */
#define STATE_WALK_ACCESS (FILE_TRAVERSE | FILE_READ_ATTRIBUTES)

/* How many 64-bit values make an identity (nn_node_identity): the volume's
 * serial number and the two halves of the file's ID. */
#define IDENTITY_PARTS 3

/* Whether two identities are one file's. */
static int same_identity(const unsigned long long *first,
                         const unsigned long long *second) {
  return first[0] == second[0] && first[1] == second[1] &&
         first[2] == second[2];
}

/* The identity of the open node, in IDENTITY, which has IDENTITY_PARTS
 * values. */
static DWORD identity_of(void *node, unsigned long long *identity,
                         const char **failed) {
  return nn_node_identity(node, &identity[0], &identity[1], &identity[2],
                          failed);
}

/* Whether the open node is a directory that is no link, which is
 * ERROR_DIRECTORY where it is not. */
static DWORD require_plain_directory(void *node, const char **failed) {
  unsigned long attributes = 0;
  unsigned long links = 0;
  unsigned long long id = 0;
  DWORD error = nn_node_info(node, &attributes, &links, &id, failed);

  if (error == ERROR_SUCCESS &&
      ((attributes & FILE_ATTRIBUTE_DIRECTORY) == 0 ||
       (attributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0)) {
    *failed = "a directory on the way to the state directory is a link or no directory";
    error = ERROR_DIRECTORY;
  }
  return error;
}

/* Whether the NAME of CHARS characters is no name of a directory entry: one
 * that is empty, or that is a directory's own or its parent's. */
static int is_no_entry_name(const wchar_t *name, size_t chars) {
  return chars == 0 || chars > STATE_NAME_MAX_CHARS ||
         (chars == 1 && name[0] == L'.') ||
         (chars == 2 && name[0] == L'.' && name[1] == L'.');
}

/* The state directory, in *DIRECTORY for the caller to CloseHandle: the
 * directory ROOT, which is opened by its path, and then each name of BELOW,
 * which is the names of the directories from the root to the state
 * directory joined by backslashes, opened as an entry of the directory
 * before it through that directory's handle.  Every directory is opened as
 * itself and is refused where it is a link or no directory
 * (ERROR_DIRECTORY), so that nothing below the root is reached by a path
 * that a link could redirect, and the volume it is on must be NTFS
 * (ERROR_NOT_SUPPORTED), whose descriptors and hard links the password file
 * relies on, and local: a volume of a file server is refused as well.  A directory above the root is not looked at. */
static DWORD open_state(const wchar_t *root, const wchar_t *below,
                        void **directory, const char **failed) {
  void *current = NULL;
  const wchar_t *rest = below;
  int volume = NN_VOLUME_OTHER;
  DWORD error = nn_node_open(root, &current, failed);

  *directory = NULL;
  if (error == ERROR_SUCCESS) {
    error = require_plain_directory(current, failed);
  }
  while (error == ERROR_SUCCESS && *rest != L'\0') {
    wchar_t name[STATE_NAME_MAX_CHARS + 1];
    size_t chars = wcscspn(rest, L"\\");
    void *next = NULL;

    if (is_no_entry_name(rest, chars)) {
      *failed = "a name on the way to the state directory";
      error = ERROR_INVALID_NAME;
      break;
    }
    wmemcpy(name, rest, chars);
    name[chars] = L'\0';
    error = nn_node_entry(current, name, NN_ENTRY_OPEN_DIRECTORY,
                          STATE_WALK_ACCESS, NULL, &next, failed);
    CloseHandle(current);
    current = next;
    if (error == ERROR_SUCCESS) {
      error = require_plain_directory(current, failed);
    }
    rest += chars;
    if (*rest == STATE_NAME_SEPARATOR) {
      rest++;
    }
  }
  if (error == ERROR_SUCCESS) {
    error = nn_node_volume(current, &volume, failed);
    if (error == ERROR_SUCCESS && volume != NN_VOLUME_NTFS) {
      *failed = volume == NN_VOLUME_REMOTE
                    ? "the state directory is on a remote volume"
                    : "the volume of the state directory is not NTFS";
      error = ERROR_NOT_SUPPORTED;
    }
  }
  if (error != ERROR_SUCCESS) {
    if (current != NULL) {
      CloseHandle(current);
    }
    return error;
  }
  *directory = current;
  return ERROR_SUCCESS;
}

/* What a node that was opened is, as the NN_BUILD_FILE_ value that says it
 * is or is not a regular file with one name.  A link comes first, for a link
 * to a directory is both. */
static int classify(void *node, const char **failed, DWORD *error) {
  unsigned long attributes = 0;
  unsigned long links = 0;
  unsigned long long id = 0;

  *error = nn_node_info(node, &attributes, &links, &id, failed);
  if (*error != ERROR_SUCCESS) {
    return NN_BUILD_FILE_NOT_OPENABLE;
  }
  if ((attributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0) {
    return NN_BUILD_FILE_IS_LINK;
  }
  if ((attributes & FILE_ATTRIBUTE_DIRECTORY) != 0) {
    return NN_BUILD_FILE_IS_DIRECTORY;
  }
  return links == 1 ? NN_BUILD_FILE_PRESENT : NN_BUILD_FILE_HAS_NAMES;
}

/* Whether the error says that an entry or the directory it is in is not
 * there. */
static int is_not_found(DWORD error) {
  return error == ERROR_FILE_NOT_FOUND || error == ERROR_PATH_NOT_FOUND;
}

/* Check that the open node is a regular file with one name that has the
 * identity EXPECTED, which is NN_BUILD_NOT_STAGED_FILE where it is not. */
static DWORD require_staged(void *node, const unsigned long long *expected,
                            const char **failed) {
  unsigned long long found[IDENTITY_PARTS];
  DWORD error = ERROR_SUCCESS;
  int kind = classify(node, failed, &error);

  if (error == ERROR_SUCCESS) {
    error = identity_of(node, found, failed);
  }
  if (error == ERROR_SUCCESS &&
      (kind != NN_BUILD_FILE_PRESENT || !same_identity(found, expected))) {
    *failed = "the file is not the one that was written";
    error = NN_BUILD_NOT_STAGED_FILE;
  }
  return error;
}

/* Release the bytes of a password file that a read allocated, in *BYTES, and
 * leave *BYTES NULL.  They hold passwords, so they are zeroed first, in the
 * whole of the block the allocation gave. */
static void discard_bytes(unsigned char **bytes) {
  if (*bytes != NULL) {
    SecureZeroMemory(*bytes, LocalSize(*bytes));
    LocalFree(*bytes);
    *bytes = NULL;
  }
}

/* Read the whole of the open file, in *BYTES for the caller to LocalFree,
 * LENGTH long.  A file past PASSWORD_FILE_MAX_BYTES is not one nova-nix
 * wrote.  Where the read fails, nothing is left in *BYTES.  *FILE_FAULT is 1
 * where the failure is the file's own, that it is too long or that reading
 * it failed, and 0 for any other, which is the call's: the file's size could
 * not be read or no memory was left. */
static DWORD read_all(HANDLE file, unsigned char **bytes, unsigned long *length,
                      int *file_fault, const char **failed) {
  LARGE_INTEGER size;
  unsigned long done = 0;

  *bytes = NULL;
  *length = 0;
  *file_fault = 0;
  if (!GetFileSizeEx(file, &size)) {
    *failed = "GetFileSizeEx";
    return GetLastError();
  }
  if (size.QuadPart > (LONGLONG)PASSWORD_FILE_MAX_BYTES) {
    *file_fault = 1;
    *failed = "the password file's size";
    return ERROR_FILE_TOO_LARGE;
  }
  /* An empty file still gets a buffer, so that the caller has one to free. */
  *bytes = LocalAlloc(LMEM_FIXED, (SIZE_T)size.QuadPart + 1);
  if (*bytes == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  while (done < (unsigned long)size.QuadPart) {
    DWORD read = 0;
    BOOL read_ok = ReadFile(file, *bytes + done,
                            (DWORD)((unsigned long)size.QuadPart - done),
                            &read, NULL);
    /* The error is read at once, before another call can change it. */
    DWORD error = read_ok ? ERROR_SUCCESS : GetLastError();

    if (read_ok && read == 0) {
      /* The file ended before the length it had when its size was read. */
      error = ERROR_HANDLE_EOF;
    }
    if (error != ERROR_SUCCESS) {
      *file_fault = 1;
      *failed = "ReadFile";
      discard_bytes(bytes);
      return error;
    }
    done += read;
  }
  *length = done;
  return ERROR_SUCCESS;
}

/* The SID of the owner of the file the handle is open to, in the string form
 * ConvertSidToStringSidW writes, in *OWNER for the caller to LocalFree; it is
 * NULL for a file that has no owner.  The handle holds READ_CONTROL. */
static DWORD owner_of(HANDLE file, wchar_t **owner, const char **failed) {
  PSECURITY_DESCRIPTOR descriptor = NULL;
  PSID sid = NULL;
  DWORD error;

  *owner = NULL;
  error = GetSecurityInfo(file, SE_FILE_OBJECT, OWNER_SECURITY_INFORMATION,
                          &sid, NULL, NULL, NULL, &descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  if (sid != NULL && !ConvertSidToStringSidW(sid, owner)) {
    *owner = NULL;
    *failed = "ConvertSidToStringSidW";
    error = GetLastError();
  }
  LocalFree(descriptor);
  return error;
}

/* The entry NAME of the open directory, which has been seen to be a
 * regular file with one name, opened again to be read in order, with the
 * right to read its owner, and with the right to delete it, which a process
 * that holds the file open without sharing its deletion refuses, and as the
 * replacement of it needs; looked at again, so that what is read, who owns
 * it and what its identity is are the file that the handle has.  *STATUS and
 * *DETAIL say how it stands where it cannot be opened, and where it is a
 * regular file whose bytes cannot be had, which is no error of the call: the
 * file is too long or reading it failed. */
static DWORD read_present(void *directory, const wchar_t *name, int *status,
                          unsigned long *detail, unsigned char **bytes,
                          unsigned long *length, wchar_t **owner,
                          unsigned long long *identity, const char **failed) {
  void *entry = NULL;
  int file_fault = 0;
  DWORD error = nn_node_entry(
      directory, name, NN_ENTRY_OPEN,
      FILE_READ_DATA | FILE_READ_ATTRIBUTES | READ_CONTROL | DELETE |
          SYNCHRONIZE,
      NULL, &entry, failed);

  if (is_not_found(error)) {
    *failed = NULL;
    *status = NN_BUILD_FILE_ABSENT;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    *failed = NULL;
    *status = NN_BUILD_FILE_NOT_OPENABLE;
    *detail = error;
    return ERROR_SUCCESS;
  }
  *status = classify(entry, failed, &error);
  if (error == ERROR_SUCCESS && *status == NN_BUILD_FILE_PRESENT) {
    error = read_all(entry, bytes, length, &file_fault, failed);
    if (error != ERROR_SUCCESS && file_fault) {
      *failed = NULL;
      *status = NN_BUILD_FILE_UNREADABLE;
      *detail = error;
      error = ERROR_SUCCESS;
    } else if (error == ERROR_SUCCESS) {
      error = identity_of(entry, identity, failed);
      if (error == ERROR_SUCCESS) {
        error = owner_of(entry, owner, failed);
      }
      if (error != ERROR_SUCCESS) {
        /* The caller is given the error and no bytes, so the passwords that
         * were read are not left in memory for no one to release. */
        discard_bytes(bytes);
        *length = 0;
      }
    }
  }
  CloseHandle(entry);
  return error;
}

unsigned long nn_build_file_state(const wchar_t *root, const wchar_t *below,
                                  const wchar_t *name, int read, int *status,
                                  unsigned long *detail, unsigned char **bytes,
                                  unsigned long *length, wchar_t **owner,
                                  unsigned long long *identity,
                                  const char **failed) {
  void *directory = NULL;
  void *entry = NULL;
  DWORD error;

  *status = NN_BUILD_FILE_ABSENT;
  *detail = 0;
  *bytes = NULL;
  *length = 0;
  *owner = NULL;
  memset(identity, 0, IDENTITY_PARTS * sizeof *identity);
  *failed = NULL;
  error = open_state(root, below, &directory, failed);
  if (is_not_found(error)) {
    *failed = NULL;
    *status = NN_BUILD_FILE_STATE_MISSING;
    return ERROR_SUCCESS;
  }
  if (error == ERROR_DIRECTORY) {
    *failed = NULL;
    *status = NN_BUILD_FILE_STATE_NOT_DIRECTORY;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* The entry is looked at once to say what it is, with the one right
   * that a link, a directory and a file nothing else may be read of all
   * allow. */
  error = nn_node_entry(directory, name, NN_ENTRY_OPEN, FILE_READ_ATTRIBUTES,
                        NULL, &entry, failed);
  if (error == ERROR_SUCCESS) {
    *status = classify(entry, failed, &error);
    if (error == ERROR_SUCCESS && *status == NN_BUILD_FILE_PRESENT && !read) {
      error = identity_of(entry, identity, failed);
    }
    CloseHandle(entry);
    if (error == ERROR_SUCCESS && *status == NN_BUILD_FILE_PRESENT && read) {
      error = read_present(directory, name, status, detail, bytes, length,
                           owner, identity, failed);
    }
  } else if (!is_not_found(error)) {
    *failed = NULL;
    *status = NN_BUILD_FILE_NOT_OPENABLE;
    *detail = error;
    error = ERROR_SUCCESS;
  } else {
    *failed = NULL;
    error = ERROR_SUCCESS;
  }
  CloseHandle(directory);
  return error;
}

/* Write the LENGTH bytes at BYTES to the open FILE and flush them. */
static DWORD write_all(HANDLE file, const unsigned char *bytes,
                       unsigned long length, const char **failed) {
  unsigned long done = 0;

  while (done < length) {
    DWORD written = 0;

    if (!WriteFile(file, bytes + done, (DWORD)(length - done), &written,
                   NULL)) {
      *failed = "WriteFile";
      return GetLastError();
    }
    done += written;
  }
  if (!FlushFileBuffers(file)) {
    *failed = "FlushFileBuffers";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* Delete the entry NAME of the open directory, as itself: opened with the
 * two rights its directory grants whatever the file's own access list says,
 * to read its attributes and to delete it.  Where EXPECTED is not NULL, it
 * is the identity of a regular file with one name, and an entry that is not
 * that file is not deleted (NN_BUILD_NOT_STAGED_FILE).  An entry that is not
 * there is deleted, and one that another process holds an oplock on and does
 * not let go of is not (NN_NODE_HELD). */
static DWORD delete_entry(void *directory, const wchar_t *name,
                          const unsigned long long *expected,
                          const char **failed) {
  void *entry = NULL;
  DWORD error = nn_node_entry(directory, name, NN_ENTRY_OPEN,
                              FILE_READ_ATTRIBUTES | DELETE, NULL, &entry,
                              failed);

  if (is_not_found(error)) {
    *failed = NULL;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (expected != NULL) {
    error = require_staged(entry, expected, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = nn_node_delete(entry, failed);
  }
  CloseHandle(entry);
  return error;
}

unsigned long nn_build_file_remove(const wchar_t *root, const wchar_t *below,
                                   const wchar_t *name,
                                   const unsigned long long *expected,
                                   const char **failed) {
  void *directory = NULL;
  DWORD error;

  *failed = NULL;
  error = open_state(root, below, &directory, failed);
  if (is_not_found(error)) {
    /* A directory that is not there holds nothing to delete. */
    *failed = NULL;
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = delete_entry(directory, name, expected, failed);
  CloseHandle(directory);
  return error;
}

unsigned long nn_build_file_stage(const wchar_t *root, const wchar_t *below,
                                  const wchar_t *name, const wchar_t *sddl,
                                  const unsigned char *bytes,
                                  unsigned long length,
                                  unsigned long long *identity,
                                  const char **failed) {
  void *descriptor = NULL;
  void *directory = NULL;
  void *file = NULL;
  DWORD error;

  memset(identity, 0, IDENTITY_PARTS * sizeof *identity);
  *failed = NULL;
  error = nn_descriptor_from_sddl(sddl, &descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "ConvertStringSecurityDescriptorToSecurityDescriptorW";
    return error;
  }
  error = open_state(root, below, &directory, failed);
  if (error == ERROR_SUCCESS) {
    error = delete_entry(directory, name, NULL, failed);
  }
  if (error == ERROR_SUCCESS) {
    /* The entry is made through the directory's handle with the descriptor
     * in the one call that makes it, and a name that is taken fails, so the
     * file has its descriptor from its first moment and is never one that
     * was there before.  It is written in order, which asks to wait on it. */
    error = nn_node_entry(directory, name, NN_ENTRY_CREATE,
                          FILE_GENERIC_WRITE | FILE_READ_ATTRIBUTES | DELETE,
                          descriptor, &file, failed);
  }
  if (error == ERROR_SUCCESS) {
    error = write_all(file, bytes, length, failed);
    if (error == ERROR_SUCCESS) {
      error = identity_of(file, identity, failed);
    }
    if (error != ERROR_SUCCESS) {
      const char *ignored = NULL;

      memset(identity, 0, IDENTITY_PARTS * sizeof *identity);
      nn_node_delete(file, &ignored);
    }
    if (!CloseHandle(file) && error == ERROR_SUCCESS) {
      *failed = "CloseHandle";
      error = GetLastError();
    }
  }
  if (directory != NULL) {
    CloseHandle(directory);
  }
  LocalFree(descriptor);
  return error;
}

unsigned long nn_build_file_replace(const wchar_t *root, const wchar_t *below,
                                    const wchar_t *staged, const wchar_t *name,
                                    const unsigned long long *expected,
                                    const char **failed) {
  void *directory = NULL;
  void *file = NULL;
  DWORD error;

  *failed = NULL;
  error = open_state(root, below, &directory, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* The file is opened as itself with the two rights its directory grants,
   * and must be the one that was written; the rename is then made through
   * this handle, so that no other file takes its place between the check
   * and the rename. */
  error = nn_node_entry(directory, staged, NN_ENTRY_OPEN,
                        FILE_READ_ATTRIBUTES | DELETE, NULL, &file, failed);
  if (error == ERROR_SUCCESS) {
    error = require_staged(file, expected, failed);
  }
  if (error == ERROR_SUCCESS) {
    /* The new name is relative to the directory's handle, the one the file
     * was staged in, and a file of that name is replaced by this one in the
     * one operation. */
    error = nn_node_rename(file, directory, name, failed);
  }
  if (file != NULL) {
    CloseHandle(file);
  }
  CloseHandle(directory);
  return error;
}

#else /* !_WIN32 */

unsigned long nn_build_random(unsigned char *bytes, unsigned long length,
                              const char **failed) {
  (void)bytes;
  (void)length;
  *failed = NULL;
  return NN_BUILD_NOT_ON_WINDOWS;
}

#endif
