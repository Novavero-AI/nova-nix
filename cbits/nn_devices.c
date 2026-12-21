#include "nn_devices.h"

#ifdef _WIN32

#include <stddef.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>
#include <sddl.h>

/* The access the lists of Windows 11 build 26300 grant ALL RESTRICTED
 * APPLICATION PACKAGES on each device, which the capability is given as
 * well: the null device is opened to read and to write, and the mount point
 * manager to ask it for the path of a handle, which is the right to execute
 * a device control. */
#define NULL_DEVICE_MASK                                                       \
  (FILE_GENERIC_READ | FILE_GENERIC_WRITE | FILE_GENERIC_EXECUTE)
#define MOUNT_POINT_MANAGER_MASK FILE_GENERIC_EXECUTE

/* The SID ALL RESTRICTED APPLICATION PACKAGES in its string form, which a
 * less privileged container holds. */
#define RESTRICTED_PACKAGES_SID L"S-1-15-2-2"

/* The bytes of a SID before its sub-authorities: its revision, their count
 * and its identifier authority. */
#define SID_HEADER_BYTES 8

/* The most room an access list takes: its size is a 16-bit count of bytes. */
#define ACL_MAX_BYTES 0xFFFFUL

/* The case-insensitive attribute of an object name, and the sharing a file
 * open that changes nothing takes: every kind, so that no holder of the
 * device blocks the open. */
#define NATIVE_CASE_INSENSITIVE 0x40UL
#define NATIVE_SHARE_ALL 0x7UL

/* The status Windows' mapping of a native status to a Win32 error answers
 * for one it has no error for: ERROR_MR_MID_NOT_FOUND. */
#define NO_MAPPED_ERROR ERROR_MR_MID_NOT_FOUND

struct device {
  const wchar_t *name;
  DWORD mask;
};

static const struct device devices[NN_DEVICE_COUNT] = {
    {L"\\Device\\Null", NULL_DEVICE_MASK},
    {L"\\Device\\MountPointManager", MOUNT_POINT_MANAGER_MASK}};

unsigned long nn_devices_mask(unsigned device) {
  return device < NN_DEVICE_COUNT ? devices[device].mask : 0;
}

const wchar_t *nn_devices_name(unsigned device) {
  return device < NN_DEVICE_COUNT ? devices[device].name : NULL;
}

/* ------------------------------------------------------------------ */
/* The calls of the native interface                                   */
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
typedef ULONG(NTAPI *native_to_error)(long);

/* The two calls the opens need, looked up once per call that makes them. */
struct native_calls {
  native_open_file open_file;
  native_to_error to_error;
};

/* Look up the calls, or answer the error of the lookup. */
static unsigned long find_native_calls(struct native_calls *calls) {
  HMODULE library = GetModuleHandleW(L"ntdll.dll");

  if (library == NULL) {
    return GetLastError();
  }
  calls->open_file =
      (native_open_file)(void (*)(void))GetProcAddress(library, "NtOpenFile");
  calls->to_error = (native_to_error)(void (*)(void))GetProcAddress(
      library, "RtlNtStatusToDosError");
  if (calls->open_file == NULL || calls->to_error == NULL) {
    return ERROR_PROC_NOT_FOUND;
  }
  return ERROR_SUCCESS;
}

/* Open DEVICE by its NT name for ACCESS, in *HANDLE.  A native status that
 * has no Win32 error is ERROR_SERVICE_SPECIFIC_ERROR. */
static unsigned long open_device(const struct native_calls *calls,
                                 unsigned device, ACCESS_MASK access,
                                 HANDLE *handle) {
  native_string name;
  native_attributes attributes;
  native_status status;
  long opened;
  unsigned long error;

  name.length = (unsigned short)(wcslen(devices[device].name) * sizeof(wchar_t));
  name.maximum_length = name.length;
  name.buffer = (wchar_t *)devices[device].name;
  memset(&attributes, 0, sizeof attributes);
  attributes.length = sizeof attributes;
  attributes.name = &name;
  attributes.attributes = NATIVE_CASE_INSENSITIVE;
  memset(&status, 0, sizeof status);
  opened = calls->open_file(handle, access, &attributes, &status,
                            NATIVE_SHARE_ALL, 0);
  if (opened >= 0) {
    return ERROR_SUCCESS;
  }
  error = calls->to_error(opened);
  return error == NO_MAPPED_ERROR ? ERROR_SERVICE_SPECIFIC_ERROR : error;
}

/* ------------------------------------------------------------------ */
/* Reading an access list                                              */
/* ------------------------------------------------------------------ */

unsigned long nn_devices_capability(void **sid) {
  typedef BOOL(WINAPI * derive_capabilities)(LPCWSTR, PSID **, DWORD *,
                                             PSID **, DWORD *);
  derive_capabilities derive;
  HMODULE library = GetModuleHandleW(L"kernelbase.dll");
  PSID *groups = NULL;
  PSID *capabilities = NULL;
  DWORD group_count = 0;
  DWORD capability_count = 0;
  DWORD i;
  DWORD length;
  unsigned long error = ERROR_SUCCESS;

  *sid = NULL;
  derive = library == NULL ? NULL
                           : (derive_capabilities)(void (*)(void))GetProcAddress(
                                 library, "DeriveCapabilitySidsFromName");
  if (derive == NULL) {
    return ERROR_PROC_NOT_FOUND;
  }
  if (!derive(NN_DEVICES_CAPABILITY_NAME, &groups, &group_count, &capabilities,
              &capability_count)) {
    return GetLastError();
  }
  if (capability_count == 0) {
    error = ERROR_NOT_FOUND;
  } else {
    length = GetLengthSid(capabilities[0]);
    *sid = LocalAlloc(LMEM_FIXED, length);
    if (*sid == NULL) {
      error = GetLastError();
    } else if (!CopySid(length, *sid, capabilities[0])) {
      error = GetLastError();
      LocalFree(*sid);
      *sid = NULL;
    }
  }
  for (i = 0; i < group_count; i++) {
    LocalFree(groups[i]);
  }
  for (i = 0; i < capability_count; i++) {
    LocalFree(capabilities[i]);
  }
  LocalFree(groups);
  LocalFree(capabilities);
  return error;
}

/* The SID an entry of the plain layout holds, a header, a mask and then the
 * SID, which lies wholly inside the entry's size, or NULL where the entry
 * is of a type with another layout or its SID is not inside it or not
 * valid. */
static PSID plain_entry_sid(const ACE_HEADER *entry) {
  const size_t start = offsetof(ACCESS_ALLOWED_ACE, SidStart);
  const BYTE *at = (const BYTE *)entry + start;
  size_t room;

  switch (entry->AceType) {
  case ACCESS_ALLOWED_ACE_TYPE:
  case ACCESS_DENIED_ACE_TYPE:
  case SYSTEM_AUDIT_ACE_TYPE:
  case SYSTEM_ALARM_ACE_TYPE:
  case ACCESS_ALLOWED_CALLBACK_ACE_TYPE:
  case ACCESS_DENIED_CALLBACK_ACE_TYPE:
  case SYSTEM_AUDIT_CALLBACK_ACE_TYPE:
  case SYSTEM_ALARM_CALLBACK_ACE_TYPE:
    break;
  default:
    return NULL;
  }
  if (entry->AceSize < start + SID_HEADER_BYTES) {
    return NULL;
  }
  room = entry->AceSize - start;
  if (SID_HEADER_BYTES + (size_t)((const SID *)at)->SubAuthorityCount *
                             sizeof(DWORD) >
      room) {
    return NULL;
  }
  return IsValidSid((PSID)at) ? (PSID)at : NULL;
}

/* What an entry names, as the decision whether a list grants needs it. */
enum naming { NAMES_NEITHER, NAMES_ONE, NAMES_UNKNOWN };

/* Whether the entry names the capability or the group of the restricted
 * packages.  An entry whose SID is not read, as its type has another
 * layout, may name either. */
static enum naming entry_names(const ACE_HEADER *entry, PSID capability,
                               PSID restricted) {
  PSID sid = plain_entry_sid(entry);

  if (sid == NULL) {
    return NAMES_UNKNOWN;
  }
  return EqualSid(sid, capability) || EqualSid(sid, restricted) ? NAMES_ONE
                                                                : NAMES_NEITHER;
}

unsigned long nn_devices_acl_grants(const void *acl, const void *capability,
                                    unsigned long mask, int *grants) {
  PSID restricted = NULL;
  DWORD granted = 0;
  int blocked = 0;
  WORD i;
  ACL_SIZE_INFORMATION size;

  *grants = 0;
  if (acl == NULL) {
    *grants = 1;
    return ERROR_SUCCESS;
  }
  if (!IsValidAcl((PACL)acl) ||
      !GetAclInformation((PACL)acl, &size, sizeof size, AclSizeInformation)) {
    return ERROR_INVALID_ACL;
  }
  if (!ConvertStringSidToSidW(RESTRICTED_PACKAGES_SID, &restricted)) {
    return GetLastError();
  }
  for (i = 0; i < size.AceCount && !blocked; i++) {
    void *entry = NULL;
    const ACE_HEADER *header;
    enum naming names;

    if (!GetAce((PACL)acl, i, &entry)) {
      unsigned long error = GetLastError();

      LocalFree(restricted);
      return error;
    }
    header = (const ACE_HEADER *)entry;
    if ((header->AceFlags & INHERIT_ONLY_ACE) != 0) {
      continue;
    }
    names = entry_names(header, (PSID)capability, restricted);
    if (names == NAMES_ONE && header->AceType == ACCESS_ALLOWED_ACE_TYPE) {
      granted |= ((const ACCESS_ALLOWED_ACE *)entry)->Mask;
    } else if (names != NAMES_NEITHER) {
      blocked = 1;
    }
  }
  LocalFree(restricted);
  *grants = !blocked && (granted & mask) == mask;
  return ERROR_SUCCESS;
}

/* Read the access list of the device opened as HANDLE into a buffer this
 * allocates, in *DESCRIPTOR, which the caller releases with free, the list
 * it holds in *ACL, which is inside the buffer, or NULL for a null list,
 * and the descriptor's control flags in *CONTROL. */
static unsigned long read_list(HANDLE handle, PSECURITY_DESCRIPTOR *descriptor,
                               PACL *acl,
                               SECURITY_DESCRIPTOR_CONTROL *control) {
  DWORD needed = 0;
  DWORD revision = 0;
  BOOL present = FALSE;
  BOOL defaulted = FALSE;
  unsigned long error;

  *descriptor = NULL;
  *acl = NULL;
  *control = 0;
  /* A query for no bytes that succeeds answers nothing: the error to read
   * belongs to a call that failed. */
  if (GetKernelObjectSecurity(handle, DACL_SECURITY_INFORMATION, NULL, 0,
                              &needed)) {
    return ERROR_INVALID_DATA;
  }
  error = GetLastError();
  if (error != ERROR_INSUFFICIENT_BUFFER) {
    return error;
  }
  *descriptor = malloc(needed);
  if (*descriptor == NULL) {
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (!GetKernelObjectSecurity(handle, DACL_SECURITY_INFORMATION, *descriptor,
                               needed, &needed) ||
      !GetSecurityDescriptorDacl(*descriptor, &present, acl, &defaulted) ||
      !GetSecurityDescriptorControl(*descriptor, control, &revision)) {
    error = GetLastError();
    free(*descriptor);
    *descriptor = NULL;
    *acl = NULL;
    return error;
  }
  if (!present) {
    *acl = NULL;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_devices_read(unsigned device, void *buffer,
                              unsigned long size, unsigned long *needed,
                              unsigned long *step) {
  struct native_calls calls;
  HANDLE handle = NULL;
  DWORD length = 0;
  unsigned long error;

  *needed = 0;
  *step = NN_DEVICES_STEP_NONE;
  if (device >= NN_DEVICE_COUNT) {
    return ERROR_INVALID_PARAMETER;
  }
  error = find_native_calls(&calls);
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP(NN_DEVICES_STEP_LOOKUP, device);
    return error;
  }
  error = open_device(&calls, device, READ_CONTROL, &handle);
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP(NN_DEVICES_STEP_OPEN, device);
    return error;
  }
  if (!GetKernelObjectSecurity(handle, DACL_SECURITY_INFORMATION, buffer, size,
                               &length)) {
    error = GetLastError();
    *step = NN_DEVICES_STEP(NN_DEVICES_STEP_READ, device);
  }
  *needed = length;
  CloseHandle(handle);
  return error;
}

/* ------------------------------------------------------------------ */
/* Changing an access list                                             */
/* ------------------------------------------------------------------ */

/* Whether the list holds an entry for the capability, as far as the
 * entries' layouts are read, written to *HOLDS.  ACL is a valid list. */
static unsigned long holds_entry(const ACL *acl, PSID capability,
                                 int *holds) {
  ACL_SIZE_INFORMATION size;
  WORD i;

  *holds = 0;
  if (!GetAclInformation((PACL)acl, &size, sizeof size, AclSizeInformation)) {
    return GetLastError();
  }
  for (i = 0; i < size.AceCount && !*holds; i++) {
    void *entry = NULL;
    PSID sid;

    if (!GetAce((PACL)acl, i, &entry)) {
      return GetLastError();
    }
    sid = plain_entry_sid((const ACE_HEADER *)entry);
    *holds = sid != NULL && EqualSid(sid, capability);
  }
  return ERROR_SUCCESS;
}

/* Write into *REWRITTEN, which the caller releases with free, an access
 * list that holds the entries of OLD that are not for CAPABILITY, in
 * order, and then, where MASK is not 0, one allow entry for CAPABILITY with
 * MASK.  OLD is a valid list. */
static unsigned long rewrite_acl(const ACL *old, PSID capability, DWORD mask,
                                 ACL **rewritten) {
  ACL_REVISION_INFORMATION revision;
  ACL_SIZE_INFORMATION size;
  size_t bytes = sizeof(ACL);
  WORD i;
  BYTE level;
  unsigned long error = ERROR_SUCCESS;

  *rewritten = NULL;
  if (!GetAclInformation((PACL)old, &size, sizeof size, AclSizeInformation) ||
      !GetAclInformation((PACL)old, &revision, sizeof revision,
                         AclRevisionInformation)) {
    return GetLastError();
  }
  level = (BYTE)(revision.AclRevision > ACL_REVISION ? revision.AclRevision
                                                     : ACL_REVISION);
  for (i = 0; i < size.AceCount; i++) {
    void *entry = NULL;
    PSID sid;

    if (!GetAce((PACL)old, i, &entry)) {
      return GetLastError();
    }
    sid = plain_entry_sid((const ACE_HEADER *)entry);
    if (sid == NULL || !EqualSid(sid, capability)) {
      bytes += ((const ACE_HEADER *)entry)->AceSize;
    }
  }
  if (mask != 0) {
    bytes += offsetof(ACCESS_ALLOWED_ACE, SidStart) + GetLengthSid(capability);
  }
  bytes = (bytes + sizeof(DWORD) - 1) & ~(size_t)(sizeof(DWORD) - 1);
  if (bytes > ACL_MAX_BYTES) {
    return ERROR_INSUFFICIENT_BUFFER;
  }
  *rewritten = malloc(bytes);
  if (*rewritten == NULL) {
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (!InitializeAcl(*rewritten, (DWORD)bytes, level)) {
    error = GetLastError();
  }
  for (i = 0; i < size.AceCount && error == ERROR_SUCCESS; i++) {
    void *entry = NULL;
    PSID sid;

    if (!GetAce((PACL)old, i, &entry)) {
      error = GetLastError();
      break;
    }
    sid = plain_entry_sid((const ACE_HEADER *)entry);
    if ((sid == NULL || !EqualSid(sid, capability)) &&
        !AddAce(*rewritten, level, MAXDWORD, entry,
                ((const ACE_HEADER *)entry)->AceSize)) {
      error = GetLastError();
    }
  }
  if (error == ERROR_SUCCESS && mask != 0 &&
      !AddAccessAllowedAce(*rewritten, level, mask, capability)) {
    error = GetLastError();
  }
  if (error != ERROR_SUCCESS) {
    free(*rewritten);
    *rewritten = NULL;
  }
  return error;
}

/* The control flag of a list that a change of its entries keeps: that the
 * list is protected from inheritance.  The flag that says a list holds
 * entries it inherited is not carried, since the kernel clears it where a
 * list is written through a device's handle. */
#define DACL_CONTROL_KEPT SE_DACL_PROTECTED

/* Write ACL as the access list of the device opened as HANDLE, with the
 * protection of the list it replaces, as CONTROL says it, so that giving the
 * access and taking it off again leaves the descriptor as it was.  The
 * device's owner, group and system access list stay as they are. */
static unsigned long write_acl(HANDLE handle, ACL *acl,
                               SECURITY_DESCRIPTOR_CONTROL control) {
  SECURITY_DESCRIPTOR descriptor;

  if (!InitializeSecurityDescriptor(&descriptor,
                                    SECURITY_DESCRIPTOR_REVISION) ||
      !SetSecurityDescriptorDacl(&descriptor, TRUE, acl, FALSE) ||
      !SetSecurityDescriptorControl(
          &descriptor, DACL_CONTROL_KEPT,
          (SECURITY_DESCRIPTOR_CONTROL)(control & DACL_CONTROL_KEPT)) ||
      !SetKernelObjectSecurity(handle, DACL_SECURITY_INFORMATION,
                               &descriptor)) {
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* What a change to the devices' lists is: give the capability each
 * device's access, or take its entries off. */
enum change { CHANGE_GIVE, CHANGE_TAKE_OFF };

/* Whether the list needs the change, written to *NEEDED: a list that does
 * not grant the device's access needs it for the capability to be given
 * the access, and one that holds an entry for the capability does for the
 * entries to be taken off.  A null list needs neither: it grants everyone
 * everything and holds no entry. */
static unsigned long needs_change(enum change change, unsigned device,
                                  const ACL *acl, PSID capability,
                                  int *needed) {
  int grants = 0;
  unsigned long error;

  *needed = 0;
  if (acl == NULL) {
    return ERROR_SUCCESS;
  }
  if (change == CHANGE_TAKE_OFF) {
    return holds_entry(acl, capability, needed);
  }
  error = nn_devices_acl_grants(acl, capability, devices[device].mask, &grants);
  *needed = !grants;
  return error;
}

/* Make CHANGE to the access list of DEVICE where the list needs it.  A
 * failure names its step in *STEP. */
static unsigned long change_device(const struct native_calls *calls,
                                   unsigned device, PSID capability,
                                   enum change change, unsigned long *step) {
  HANDLE handle = NULL;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  PACL acl = NULL;
  SECURITY_DESCRIPTOR_CONTROL control = 0;
  ACL *rewritten = NULL;
  int needed = 0;
  unsigned long error;

  error = open_device(calls, device, READ_CONTROL | WRITE_DAC, &handle);
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP(NN_DEVICES_STEP_OPEN, device);
    return error;
  }
  error = read_list(handle, &descriptor, &acl, &control);
  if (error == ERROR_SUCCESS) {
    error = needs_change(change, device, acl, capability, &needed);
  }
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP(NN_DEVICES_STEP_READ, device);
  } else if (needed) {
    error = rewrite_acl(acl, capability,
                        change == CHANGE_GIVE ? devices[device].mask : 0,
                        &rewritten);
    if (error != ERROR_SUCCESS) {
      *step = NN_DEVICES_STEP(NN_DEVICES_STEP_REWRITE, device);
    } else {
      error = write_acl(handle, rewritten, control);
      if (error != ERROR_SUCCESS) {
        *step = NN_DEVICES_STEP(NN_DEVICES_STEP_WRITE, device);
      }
    }
  }
  free(rewritten);
  free(descriptor);
  CloseHandle(handle);
  return error;
}

/* Make CHANGE to every device of the table and answer the first failure,
 * with its step in *STEP.  Giving a container the access to one device is
 * of no use where it fails for another, so a failure ends it; taking the
 * access off goes on to the devices after one that fails, so that what can
 * be taken off is. */
static unsigned long change_devices(enum change change, unsigned long *step) {
  struct native_calls calls;
  void *capability = NULL;
  unsigned device;
  unsigned long error;

  *step = NN_DEVICES_STEP_NONE;
  error = find_native_calls(&calls);
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP_LOOKUP;
    return error;
  }
  error = nn_devices_capability(&capability);
  if (error != ERROR_SUCCESS) {
    *step = NN_DEVICES_STEP_CAPABILITY;
    return error;
  }
  for (device = 0; device < NN_DEVICE_COUNT; device++) {
    unsigned long device_step = NN_DEVICES_STEP_NONE;
    unsigned long device_error =
        change_device(&calls, device, (PSID)capability, change, &device_step);

    if (device_error != ERROR_SUCCESS && error == ERROR_SUCCESS) {
      error = device_error;
      *step = device_step;
    }
    if (error != ERROR_SUCCESS && change == CHANGE_GIVE) {
      break;
    }
  }
  LocalFree(capability);
  return error;
}

unsigned long nn_devices_grant(unsigned long *step) {
  return change_devices(CHANGE_GIVE, step);
}

unsigned long nn_devices_revoke(unsigned long *step) {
  return change_devices(CHANGE_TAKE_OFF, step);
}

#endif
