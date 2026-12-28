#ifdef _WIN32
/* Opening a file by its ID, listing a directory by ID and reading a volume
 * through a handle are Windows Vista's, and the unbiased interrupt time the
 * calls that wait are timed by is Windows 7's, so a toolchain whose default
 * is older is told the version before any header names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0601
#endif
#endif

#include "nn_winfs.h"
#include "nn_assert.h"

#ifdef _WIN32

#include <windows.h>
#include <aclapi.h>
#include <authz.h>
#include <sddl.h>
#include <limits.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <winternl.h>

/* The file information classes that winternl.h does not list:
 * FileCaseSensitiveInformation, which older SDK and MinGW headers lack with
 * its flag, FileRenameInformation, which renames, FileRenameInformationEx,
 * which renames with flags, FileLinkInformation, which gives a file another
 * name, and FileIdInfo of GetFileInformationByHandleEx, whose enumeration
 * the headers give only for newer Windows versions.  The values are fixed
 * ABI, defined locally. */
enum {
  NN_FILE_CASE_SENSITIVE_INFORMATION = 71,
  NN_FILE_RENAME_INFORMATION = 10,
  NN_FILE_LINK_INFORMATION = 11,
  NN_FILE_RENAME_INFORMATION_EX = 65,
  NN_FILE_ID_INFO = 18
};

typedef struct nn_file_case_sensitive_info {
  ULONG flags;
} nn_file_case_sensitive_info;

typedef NTSTATUS(NTAPI *nn_nt_set_information_file)(HANDLE, PIO_STATUS_BLOCK,
                                                    PVOID, ULONG, ULONG);

int nn_dir_set_case_sensitive(const wchar_t *path) {
  HMODULE ntdll;
  nn_nt_set_information_file set_information_file;
  HANDLE dir;
  nn_file_case_sensitive_info info;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;

  /* NtSetInformationFile is the documented route to the per-directory
   * flag (fsutil and WSL use it); resolved dynamically because it lives
   * in ntdll, which is always loaded but not in the link line. */
  ntdll = GetModuleHandleW(L"ntdll.dll");
  if (ntdll == NULL) {
    return 0;
  }
  set_information_file =
      (nn_nt_set_information_file)GetProcAddress(ntdll, "NtSetInformationFile");
  if (set_information_file == NULL) {
    return 0;
  }

  dir = CreateFileW(path, FILE_WRITE_ATTRIBUTES,
                    FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                    NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
  if (dir == INVALID_HANDLE_VALUE) {
    return 0;
  }

  info.flags = FILE_CS_FLAG_CASE_SENSITIVE_DIR;
  status = set_information_file(dir, &iosb, &info, sizeof info,
                                NN_FILE_CASE_SENSITIVE_INFORMATION);
  CloseHandle(dir);
  return status >= 0 ? 1 : 0;
}

/* The user of the token, in the string form ConvertSidToStringSidW
 * writes, written to *sid for the caller to release with LocalFree. */
static DWORD token_user_sid(HANDLE token, wchar_t **sid,
                            const char **failed) {
  /* A TOKEN_USER is followed in the buffer by the SID it points at, which
   * is at most SECURITY_MAX_SID_SIZE bytes, so one call fills it.  The
   * union aligns the buffer for the structure. */
  union {
    TOKEN_USER user;
    BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
  } buffer;
  DWORD size;

  if (!GetTokenInformation(token, TokenUser, &buffer, sizeof buffer, &size)) {
    *failed = "GetTokenInformation";
    return GetLastError();
  }
  if (!ConvertSidToStringSidW(buffer.user.User.Sid, sid)) {
    *failed = "ConvertSidToStringSidW";
    *sid = NULL;
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_token_user_sid(wchar_t **sid, const char **failed) {
  HANDLE token;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token)) {
    *failed = "OpenProcessToken";
    return GetLastError();
  }
  error = token_user_sid(token, sid, failed);
  CloseHandle(token);
  return error;
}

unsigned long nn_dir_create_sddl(const wchar_t *path, const wchar_t *sddl) {
  PSECURITY_DESCRIPTOR descriptor = NULL;
  SECURITY_ATTRIBUTES attributes;
  DWORD error = ERROR_SUCCESS;

  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          sddl, SDDL_REVISION_1, &descriptor, NULL)) {
    return GetLastError();
  }
  attributes.nLength = sizeof attributes;
  attributes.lpSecurityDescriptor = descriptor;
  attributes.bInheritHandle = FALSE;
  if (!CreateDirectoryW(path, &attributes)) {
    error = GetLastError();
  }
  LocalFree(descriptor);
  return error;
}

unsigned long nn_file_create_sddl(const wchar_t *path, const wchar_t *sddl,
                                  int *created) {
  PSECURITY_DESCRIPTOR descriptor = NULL;
  SECURITY_ATTRIBUTES attributes;
  HANDLE file;
  DWORD error = ERROR_SUCCESS;

  *created = 0;
  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          sddl, SDDL_REVISION_1, &descriptor, NULL)) {
    return GetLastError();
  }
  attributes.nLength = sizeof attributes;
  attributes.lpSecurityDescriptor = descriptor;
  attributes.bInheritHandle = FALSE;
  /* OPEN_ALWAYS applies the descriptor only to a file it creates, and
   * sets ERROR_ALREADY_EXISTS when it opens one already there. */
  file = CreateFileW(path, GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE,
                     &attributes, OPEN_ALWAYS, FILE_ATTRIBUTE_NORMAL, NULL);
  if (file == INVALID_HANDLE_VALUE) {
    error = GetLastError();
  } else {
    *created = GetLastError() != ERROR_ALREADY_EXISTS;
    CloseHandle(file);
  }
  LocalFree(descriptor);
  return error;
}

/* The owner and DACL of the open node, as the self-relative descriptor
 * GetSecurityInfo returns, in *descriptor for the caller to LocalFree, and
 * its length in *length.  The handle holds READ_CONTROL. */
static unsigned long read_owner_dacl(HANDLE node, void **descriptor,
                                     unsigned long *length,
                                     const char **failed) {
  PSECURITY_DESCRIPTOR read = NULL;
  DWORD error =
      GetSecurityInfo(node, SE_FILE_OBJECT,
                      OWNER_SECURITY_INFORMATION | DACL_SECURITY_INFORMATION,
                      NULL, NULL, NULL, NULL, &read);

  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  *descriptor = read;
  *length = GetSecurityDescriptorLength(read);
  return ERROR_SUCCESS;
}

unsigned long nn_entry_security(const wchar_t *path, void **descriptor,
                                unsigned long *length, const char **failed) {
  HANDLE entry;
  DWORD error;

  *descriptor = NULL;
  *length = 0;
  *failed = NULL;
  /* READ_CONTROL is the one right reading an owner and a DACL takes.
   * FILE_FLAG_BACKUP_SEMANTICS lets a directory be opened at all, and
   * FILE_FLAG_OPEN_REPARSE_POINT opens a link itself, not what it leads
   * to. */
  entry = CreateFileW(path, READ_CONTROL,
                      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                      NULL, OPEN_EXISTING,
                      FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT,
                      NULL);
  if (entry == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  error = read_owner_dacl(entry, descriptor, length, failed);
  CloseHandle(entry);
  return error;
}

unsigned long nn_entry_attributes(const wchar_t *path,
                                  unsigned long *attributes,
                                  const char **failed) {
  HANDLE entry;
  BY_HANDLE_FILE_INFORMATION info;
  DWORD error = ERROR_SUCCESS;

  *attributes = 0;
  *failed = NULL;
  /* No right is asked for, since reading the attributes takes none, so
   * no other open's sharing refuses this one.  FILE_FLAG_BACKUP_SEMANTICS
   * lets a directory be opened at all, and FILE_FLAG_OPEN_REPARSE_POINT
   * opens a link itself, not what it leads to. */
  entry = CreateFileW(path, 0,
                      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                      NULL, OPEN_EXISTING,
                      FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT,
                      NULL);
  if (entry == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  if (GetFileInformationByHandle(entry, &info)) {
    *attributes = info.dwFileAttributes;
  } else {
    *failed = "GetFileInformationByHandle";
    error = GetLastError();
  }
  CloseHandle(entry);
  return error;
}

/* Whether this process's token is granted access by the owner and DACL of
 * a descriptor, as AccessCheck decides.  AccessCheck takes an impersonation
 * token, so the process's is duplicated as one.  *granted is set only when
 * the check is made. */
static unsigned long descriptor_grants(PSECURITY_DESCRIPTOR descriptor,
                                       DWORD access, int *granted,
                                       const char **failed) {
  HANDLE process_token = NULL;
  HANDLE token = NULL;
  GENERIC_MAPPING mapping;
  PRIVILEGE_SET privileges;
  DWORD privileges_length = sizeof privileges;
  DWORD granted_access = 0;
  BOOL allowed = FALSE;
  DWORD error = ERROR_SUCCESS;

  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_DUPLICATE,
                        &process_token)) {
    *failed = "OpenProcessToken";
    return GetLastError();
  }
  if (!DuplicateToken(process_token, SecurityImpersonation, &token)) {
    *failed = "DuplicateToken";
    error = GetLastError();
    CloseHandle(process_token);
    return error;
  }
  CloseHandle(process_token);
  mapping.GenericRead = FILE_GENERIC_READ;
  mapping.GenericWrite = FILE_GENERIC_WRITE;
  mapping.GenericExecute = FILE_GENERIC_EXECUTE;
  mapping.GenericAll = FILE_ALL_ACCESS;
  if (AccessCheck(descriptor, token, access, &mapping, &privileges,
                  &privileges_length, &granted_access, &allowed)) {
    *granted = allowed ? 1 : 0;
  } else {
    *failed = "AccessCheck";
    error = GetLastError();
  }
  CloseHandle(token);
  return error;
}

unsigned long nn_dir_access(const wchar_t *path, unsigned long access,
                            int *granted, const char **failed) {
  HANDLE directory;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  DWORD error;

  *granted = 0;
  *failed = NULL;
  /* READ_CONTROL is the one right reading the owner, group and DACL takes,
   * and AccessCheck wants the owner and the group both.
   * FILE_FLAG_BACKUP_SEMANTICS lets a directory be opened at all. */
  directory = CreateFileW(path, READ_CONTROL,
                          FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                          NULL, OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
  if (directory == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  error = GetSecurityInfo(directory, SE_FILE_OBJECT,
                          OWNER_SECURITY_INFORMATION |
                              GROUP_SECURITY_INFORMATION |
                              DACL_SECURITY_INFORMATION,
                          NULL, NULL, NULL, NULL, &descriptor);
  CloseHandle(directory);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  error = descriptor_grants(descriptor, access, granted, failed);
  LocalFree(descriptor);
  return error;
}

/* A local account's name, qualified by the computer's NetBIOS name so
 * the lookup searches this machine's accounts alone and never a domain's,
 * fits in this many characters with room to spare: a NetBIOS name is at
 * most 15 and a local account's name at most 256. */
enum { NN_QUALIFIED_NAME_CHARS = 300 };

/* Write name qualified by the computer's name (COMPUTER\name) to
 * qualified, which holds NN_QUALIFIED_NAME_CHARS characters.  Returns
 * ERROR_INSUFFICIENT_BUFFER, leaving *failed alone, where the qualified
 * name is longer than any account's, which so names none. */
static DWORD qualified_local_name(const wchar_t *name, wchar_t *qualified,
                                  const char **failed) {
  DWORD computerChars = MAX_COMPUTERNAME_LENGTH + 1;
  size_t nameChars = wcslen(name);

  if (!GetComputerNameW(qualified, &computerChars)) {
    *failed = "GetComputerNameW";
    return GetLastError();
  }
  if (computerChars + 1 + nameChars + 1 > NN_QUALIFIED_NAME_CHARS) {
    return ERROR_INSUFFICIENT_BUFFER;
  }
  qualified[computerChars] = L'\\';
  wmemcpy(qualified + computerChars + 1, name, nameChars + 1);
  return ERROR_SUCCESS;
}

unsigned long nn_local_group_sid(const wchar_t *name, wchar_t **sid,
                                 const char **failed) {
  wchar_t qualified[NN_QUALIFIED_NAME_CHARS];
  union {
    SID sid;
    BYTE bytes[SECURITY_MAX_SID_SIZE];
  } found;
  DWORD sidSize = sizeof found;
  wchar_t domain[MAX_COMPUTERNAME_LENGTH + 1];
  DWORD domainChars = MAX_COMPUTERNAME_LENGTH + 1;
  SID_NAME_USE use;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  error = qualified_local_name(name, qualified, failed);
  if (error == ERROR_INSUFFICIENT_BUFFER) {
    *failed = "nn_local_group_sid";
    return ERROR_INVALID_PARAMETER;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!LookupAccountNameW(NULL, qualified, &found.sid, &sidSize, domain,
                          &domainChars, &use)) {
    error = GetLastError();
    if (error == ERROR_NONE_MAPPED) {
      return ERROR_SUCCESS;
    }
    *failed = "LookupAccountNameW";
    return error;
  }
  if (use != SidTypeAlias) {
    return ERROR_SUCCESS;
  }
  if (!ConvertSidToStringSidW(&found.sid, sid)) {
    *failed = "ConvertSidToStringSidW";
    *sid = NULL;
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_descriptor_from_sddl(const wchar_t *sddl, void **descriptor) {
  PSECURITY_DESCRIPTOR made = NULL;

  *descriptor = NULL;
  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          sddl, SDDL_REVISION_1, &made, NULL)) {
    return GetLastError();
  }
  *descriptor = made;
  return ERROR_SUCCESS;
}

/* The owner, NULL where the descriptor names none, and the DACL of a
 * security descriptor. */
static unsigned long descriptor_parts(void *descriptor, PSID *owner, PACL *dacl,
                                      const char **failed) {
  BOOL present = FALSE;
  BOOL defaulted = FALSE;

  *owner = NULL;
  *dacl = NULL;
  if (!GetSecurityDescriptorOwner(descriptor, owner, &defaulted)) {
    *failed = "GetSecurityDescriptorOwner";
    return GetLastError();
  }
  if (!GetSecurityDescriptorDacl(descriptor, &present, dacl, &defaulted)) {
    *failed = "GetSecurityDescriptorDacl";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* The system access list of a security descriptor, NULL where it holds none:
 * the list a mandatory label is in. */
static unsigned long descriptor_label(void *descriptor, PACL *label,
                                      const char **failed) {
  BOOL present = FALSE;
  BOOL defaulted = FALSE;

  *label = NULL;
  if (!GetSecurityDescriptorSacl(descriptor, &present, label, &defaulted)) {
    *failed = "GetSecurityDescriptorSacl";
    return GetLastError();
  }
  if (!present) {
    *label = NULL;
  }
  return ERROR_SUCCESS;
}

/* Give the open node the DACL, protected, and the owner where there is one,
 * and the mandatory label the system access list holds where there is one.
 * The handle holds WRITE_DAC, and WRITE_OWNER where an owner or a label is
 * given. */
static unsigned long write_owner_dacl(HANDLE node, PSID owner, PACL dacl,
                                      PACL label, const char **failed) {
  DWORD error = SetSecurityInfo(node, SE_FILE_OBJECT,
                                (owner ? OWNER_SECURITY_INFORMATION : 0) |
                                    DACL_SECURITY_INFORMATION |
                                    PROTECTED_DACL_SECURITY_INFORMATION |
                                    (label ? LABEL_SECURITY_INFORMATION : 0),
                                owner, NULL, dacl, label);

  if (error != ERROR_SUCCESS) {
    *failed = "SetSecurityInfo";
  }
  return error;
}

unsigned long nn_entry_set_owner_dacl(const wchar_t *path, void *descriptor,
                                      const char **failed) {
  PSID owner = NULL;
  PACL dacl = NULL;
  PACL label = NULL;
  HANDLE entry;
  DWORD error;

  *failed = NULL;
  error = descriptor_parts(descriptor, &owner, &dacl, failed);
  if (error == ERROR_SUCCESS) {
    error = descriptor_label(descriptor, &label, failed);
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* WRITE_DAC is the right the DACL's write takes, and WRITE_OWNER the
   * owner's and a label's, asked for only when there is an owner or a label
   * to write: an owner other than the caller is one only some accounts may
   * write.
   * READ_CONTROL lets the write read what it keeps.  The flags open a
   * directory, and a link itself rather than what it leads to. */
  entry = CreateFileW(path,
                      READ_CONTROL | WRITE_DAC |
                          ((owner || label) ? WRITE_OWNER : 0),
                      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                      NULL, OPEN_EXISTING,
                      FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT,
                      NULL);
  if (entry == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  error = write_owner_dacl(entry, owner, dacl, label, failed);
  CloseHandle(entry);
  return error;
}

unsigned long nn_node_set_tree_dacl(void *node, void *descriptor,
                                    const char **failed) {
  PSID owner = NULL;
  PACL dacl = NULL;
  DWORD error;

  *failed = NULL;
  error = descriptor_parts(descriptor, &owner, &dacl, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  return write_owner_dacl(node, NULL, dacl, NULL, failed);
}

unsigned long nn_job_die_on_unhandled_exception(void *job, const char **failed) {
  JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits;

  *failed = NULL;
  /* The limits are set as a whole, so the job's own, the process
   * library's KILL_ON_JOB_CLOSE among them, are read first and kept. */
  if (!QueryInformationJobObject(job, JobObjectExtendedLimitInformation,
                                 &limits, sizeof limits, NULL)) {
    *failed = "QueryInformationJobObject";
    return GetLastError();
  }
  limits.BasicLimitInformation.LimitFlags |=
      JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION;
  if (!SetInformationJobObject(job, JobObjectExtendedLimitInformation,
                               &limits, sizeof limits)) {
    *failed = "SetInformationJobObject";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* The message that wakes a drain or a wait on an end's port and says
 * nothing of the job, a number no message of a job's has. */
#define NN_JOB_END_WAKE 0

/* A process of a job an end has learned of: its ID, by which the job's
 * messages name it, and the end's handle of it. */
struct nn_job_process {
  DWORD pid;
  HANDLE handle;
};

struct nn_job_end {
  /* Held over every use of what follows but the port, which the drain and
   * the wait both take messages from. */
  CRITICAL_SECTION lock;
  HANDLE job;
  /* NULL where one could not be attached. */
  HANDLE port;
  /* Each process learned whose handle has not been seen signalled. */
  struct nn_job_process *processes;
  size_t count;
  size_t capacity;
  /* How many processes held have the end look at each one's handle, and
   * let go of those that have exited: twice as many as it held after it
   * last looked, so looking costs each process learned a constant share. */
  size_t prune_at;
  /* Set once the job has been ended: a process learned from then on is
   * one a process of the job started as the job was being ended, and the
   * job is ended again. */
  int ended;
  /* The first failure to watch the job, which the end goes on without. */
  unsigned long error;
  const char *failed;
};

static void job_end_keep_failure(struct nn_job_end *end, unsigned long error,
                                 const char *failed) {
  if (end->error == ERROR_SUCCESS) {
    end->error = error;
    end->failed = failed;
  }
}

/* Let go of each process held whose handle is signalled, which has exited.
 * The lock is held. */
static void job_end_prune(struct nn_job_end *end) {
  size_t i = 0;

  while (i < end->count) {
    if (WaitForSingleObject(end->processes[i].handle, 0) == WAIT_OBJECT_0) {
      CloseHandle(end->processes[i].handle);
      end->processes[i] = end->processes[end->count - 1];
      end->count--;
    } else {
      i++;
    }
  }
  end->prune_at = end->count > SIZE_MAX / 2 ? SIZE_MAX : end->count * 2;
  if (end->prune_at < 64) {
    end->prune_at = 64;
  }
}

/* Hold a handle of the process the ID given names, to wait on, where it is
 * a process of the end's job not already held: an ID whose process has
 * gone, or names another process by now, is passed over, as is a process
 * this one may not open, which the job's count alone then waits for.  A
 * process held cannot share its ID with another, since a held handle keeps
 * its process, and with it the ID, from being released.  That
 * IsProcessInJob answers TRUE for a process of the job however far its
 * exit has gone is an assumption, not documented: no call removes a
 * process from its job, whether it may break away is settled as it is
 * created, and in the Windows Research Kernel a process keeps its job until
 * it is deleted.  Were it to answer FALSE for one mid-exit, that process
 * would be left to the job's count.  The lock is held. */
static void job_end_learn(struct nn_job_end *end, DWORD pid) {
  HANDLE process;
  BOOL in_job = FALSE;
  size_t i;

  for (i = 0; i < end->count; i++) {
    if (end->processes[i].pid == pid) {
      return;
    }
  }
  process =
      OpenProcess(SYNCHRONIZE | PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);
  if (process == NULL) {
    return;
  }
  if (!IsProcessInJob(process, end->job, &in_job) || !in_job) {
    CloseHandle(process);
    return;
  }
  if (end->count == end->capacity) {
    size_t capacity;
    struct nn_job_process *grown;
    if (end->capacity > SIZE_MAX / 2 / sizeof *grown) {
      CloseHandle(process);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
    capacity = end->capacity == 0 ? 16 : end->capacity * 2;
    grown = realloc(end->processes, capacity * sizeof *grown);
    if (grown == NULL) {
      CloseHandle(process);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
    end->processes = grown;
    end->capacity = capacity;
  }
  end->processes[end->count].pid = pid;
  end->processes[end->count].handle = process;
  end->count++;
  if (end->ended) {
    TerminateJobObject(end->job, 1);
  }
  if (end->count >= end->prune_at) {
    job_end_prune(end);
  }
}

/* Learn each process in the job's list.  The lock is held. */
static void job_end_learn_listed(struct nn_job_end *end) {
  DWORD room = 64;
  JOBOBJECT_BASIC_PROCESS_ID_LIST *list = NULL;
  DWORD i;

  for (;;) {
    size_t size;
    JOBOBJECT_BASIC_PROCESS_ID_LIST *grown;
    unsigned long error;
    if ((size_t)room - 1 >
        (SIZE_MAX - sizeof *list) / sizeof list->ProcessIdList[0]) {
      free(list);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
    size = sizeof *list + ((size_t)room - 1) * sizeof list->ProcessIdList[0];
    if (size > MAXDWORD) {
      free(list);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
    grown = realloc(list, size);
    if (grown == NULL) {
      free(list);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
    list = grown;
    if (QueryInformationJobObject(end->job, JobObjectBasicProcessIdList, list,
                                  (DWORD)size, NULL)) {
      break;
    }
    error = GetLastError();
    if (error != ERROR_MORE_DATA) {
      free(list);
      job_end_keep_failure(end, error, "QueryInformationJobObject");
      return;
    }
    if (list->NumberOfAssignedProcesses > room) {
      room = list->NumberOfAssignedProcesses;
    } else if (room <= MAXDWORD / 2) {
      room *= 2;
    } else {
      free(list);
      job_end_keep_failure(end, ERROR_NOT_ENOUGH_MEMORY, "realloc");
      return;
    }
  }
  for (i = 0; i < list->NumberOfProcessIdsInList; i++) {
    job_end_learn(end, (DWORD)list->ProcessIdList[i]);
  }
  free(list);
}

/* Take what a message of the job's says: a process the job starts is in
 * JOB_OBJECT_MSG_NEW_PROCESS, and one that has begun to exit in
 * JOB_OBJECT_MSG_EXIT_PROCESS or JOB_OBJECT_MSG_ABNORMAL_EXIT_PROCESS, each
 * with its ID as the message's detail.  An exiting process is learned too:
 * one the end has not held is otherwise unknown once it has left the list.
 * Messages of a job a process of the build makes, which nests in this one,
 * can reach this port too, its processes being this one's.  The lock is
 * held. */
static void job_end_note(struct nn_job_end *end, DWORD message,
                         LPOVERLAPPED detail) {
  switch (message) {
  case JOB_OBJECT_MSG_NEW_PROCESS:
  case JOB_OBJECT_MSG_EXIT_PROCESS:
  case JOB_OBJECT_MSG_ABNORMAL_EXIT_PROCESS:
    job_end_learn(end, (DWORD)(ULONG_PTR)detail);
    break;
  default:
    break;
  }
}

unsigned long nn_job_end_open(void *job, struct nn_job_end **end,
                              const char **failed) {
  HANDLE self = GetCurrentProcess();
  struct nn_job_end *made;
  JOBOBJECT_ASSOCIATE_COMPLETION_PORT association;
  HANDLE port;

  *end = NULL;
  *failed = NULL;
  made = calloc(1, sizeof *made);
  if (made == NULL) {
    *failed = "calloc";
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  /* A handle of the end's own, so the job outlives the end whoever closes
   * the handle given. */
  if (!DuplicateHandle(self, job, self, &made->job, 0, FALSE,
                       DUPLICATE_SAME_ACCESS)) {
    unsigned long error = GetLastError();
    free(made);
    *failed = "DuplicateHandle";
    return error;
  }
  InitializeCriticalSection(&made->lock);
  /* The port is attached now, while the job is young, so the messages of
   * each process it starts reach it; attaching it has the job send
   * JOB_OBJECT_MSG_NEW_PROCESS for each process it already holds.  A job
   * takes one port, and the process library attaches none.  Without one
   * the end still learns from the job's list as it ends the job, and waits
   * on the job's count. */
  port = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, 1);
  if (port == NULL) {
    job_end_keep_failure(made, GetLastError(), "CreateIoCompletionPort");
  } else {
    association.CompletionKey = made->job;
    association.CompletionPort = port;
    if (SetInformationJobObject(made->job,
                                JobObjectAssociateCompletionPortInformation,
                                &association, sizeof association)) {
      made->port = port;
    } else {
      job_end_keep_failure(made, GetLastError(), "SetInformationJobObject");
      CloseHandle(port);
    }
  }
  /* The delivery of a job's messages is not assured, and the list is the
   * backstop for those that do not come. */
  EnterCriticalSection(&made->lock);
  job_end_learn_listed(made);
  LeaveCriticalSection(&made->lock);
  *end = made;
  return ERROR_SUCCESS;
}

unsigned long nn_job_end_drain(struct nn_job_end *end, unsigned long timeout_ms,
                               int *woken, const char **failed) {
  DWORD message = 0;
  ULONG_PTR key = 0;
  LPOVERLAPPED detail = NULL;
  unsigned long error;

  *woken = 0;
  *failed = NULL;
  if (end->port == NULL) {
    return ERROR_INVALID_HANDLE;
  }
  if (GetQueuedCompletionStatus(end->port, &message, &key, &detail,
                                (DWORD)timeout_ms)) {
    if (message == NN_JOB_END_WAKE) {
      *woken = 1;
      return ERROR_SUCCESS;
    }
    EnterCriticalSection(&end->lock);
    job_end_note(end, message, detail);
    LeaveCriticalSection(&end->lock);
    return ERROR_SUCCESS;
  }
  error = GetLastError();
  EnterCriticalSection(&end->lock);
  if (detail == NULL && error == WAIT_TIMEOUT) {
    job_end_prune(end);
    error = ERROR_SUCCESS;
  } else {
    job_end_keep_failure(end, error, "GetQueuedCompletionStatus");
    *failed = "GetQueuedCompletionStatus";
  }
  LeaveCriticalSection(&end->lock);
  return error;
}

void nn_job_end_terminate(struct nn_job_end *end) {
  EnterCriticalSection(&end->lock);
  /* The list is read before the job is ended: a process whose exit has
   * begun is no longer listed, and its ID would be known only from a
   * message.  A job whose processes have all exited may refuse to be
   * terminated, which is no failure. */
  job_end_learn_listed(end);
  end->ended = 1;
  TerminateJobObject(end->job, 1);
  LeaveCriticalSection(&end->lock);
}

void nn_job_end_wake(struct nn_job_end *end) {
  if (end->port != NULL) {
    PostQueuedCompletionStatus(end->port, NN_JOB_END_WAKE, 0, NULL);
  }
}

unsigned long nn_job_end_await(struct nn_job_end *end, unsigned long timeout_ms,
                               int *ended, const char **failed) {
  JOBOBJECT_BASIC_ACCOUNTING_INFORMATION accounting;
  DWORD message = 0;
  ULONG_PTR key = 0;
  LPOVERLAPPED detail = NULL;
  unsigned long error;
  size_t i;

  *ended = 0;
  *failed = NULL;
  /* The messages already sent are taken first. */
  while (end->port != NULL) {
    detail = NULL;
    if (!GetQueuedCompletionStatus(end->port, &message, &key, &detail, 0)) {
      error = GetLastError();
      if (detail == NULL && error == WAIT_TIMEOUT) {
        break;
      }
      *failed = "GetQueuedCompletionStatus";
      return error;
    }
    EnterCriticalSection(&end->lock);
    job_end_note(end, message, detail);
    LeaveCriticalSection(&end->lock);
  }
  if (!QueryInformationJobObject(end->job, JobObjectBasicAccountingInformation,
                                 &accounting, sizeof accounting, NULL)) {
    *failed = "QueryInformationJobObject";
    return GetLastError();
  }
  if (accounting.ActiveProcesses != 0) {
    /* A message of the job's, the one it sends as it empties among them,
     * or the time, ends the wait.  Without a port, which the end could not
     * attach and reports, the time alone does, the count being looked at
     * again after it. */
    if (end->port == NULL) {
      Sleep((DWORD)timeout_ms);
      return ERROR_SUCCESS;
    }
    detail = NULL;
    if (GetQueuedCompletionStatus(end->port, &message, &key, &detail,
                                  (DWORD)timeout_ms)) {
      EnterCriticalSection(&end->lock);
      job_end_note(end, message, detail);
      LeaveCriticalSection(&end->lock);
      return ERROR_SUCCESS;
    }
    error = GetLastError();
    if (detail == NULL && error == WAIT_TIMEOUT) {
      return ERROR_SUCCESS;
    }
    *failed = "GetQueuedCompletionStatus";
    return error;
  }
  /* The job's count is 0: each process has begun to exit, and has exited
   * once its handle is signalled. */
  EnterCriticalSection(&end->lock);
  for (i = 0; i < end->count; i++) {
    DWORD waited = WaitForSingleObject(end->processes[i].handle,
                                       (DWORD)timeout_ms);
    if (waited == WAIT_TIMEOUT) {
      LeaveCriticalSection(&end->lock);
      return ERROR_SUCCESS;
    }
    if (waited != WAIT_OBJECT_0) {
      error = GetLastError();
      LeaveCriticalSection(&end->lock);
      *failed = "WaitForSingleObject";
      return error;
    }
  }
  job_end_prune(end);
  LeaveCriticalSection(&end->lock);
  *ended = 1;
  return ERROR_SUCCESS;
}

unsigned long nn_job_end_failure(struct nn_job_end *end, const char **failed) {
  unsigned long error;

  EnterCriticalSection(&end->lock);
  error = end->error;
  *failed = end->failed;
  LeaveCriticalSection(&end->lock);
  return error;
}

void nn_job_end_close(struct nn_job_end *end) {
  size_t i;

  for (i = 0; i < end->count; i++) {
    CloseHandle(end->processes[i].handle);
  }
  free(end->processes);
  if (end->port != NULL) {
    CloseHandle(end->port);
  }
  CloseHandle(end->job);
  DeleteCriticalSection(&end->lock);
  free(end);
}

unsigned long nn_process_watch(void *process, void **watched,
                               const char **failed) {
  HANDLE self = GetCurrentProcess();

  *failed = NULL;
  if (!DuplicateHandle(self, process, self, watched, 0, FALSE,
                       DUPLICATE_SAME_ACCESS)) {
    *watched = NULL;
    *failed = "DuplicateHandle";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_process_await_exit(void *process, unsigned long timeout_ms,
                                    int *exited, const char **failed) {
  DWORD waited = WaitForSingleObject(process, (DWORD)timeout_ms);

  *exited = 0;
  *failed = NULL;
  if (waited == WAIT_OBJECT_0) {
    *exited = 1;
    return ERROR_SUCCESS;
  }
  if (waited == WAIT_TIMEOUT) {
    return ERROR_SUCCESS;
  }
  *failed = "WaitForSingleObject";
  return GetLastError();
}

void nn_process_unwatch(void *watched) { CloseHandle(watched); }

/* What each direction of a pipe instance holds before a write waits for
 * the reader. */
enum { NN_PIPE_BUFFER_BYTES = 65536 };

/* How long, in milliseconds, a client waits for an instance of the pipe
 * while every one is busy, and how long after its first open it goes on
 * waiting again.  The daemon makes its next instance as soon as a client
 * connects to the last, so a wait runs out only where the daemon has stopped
 * making them.  Clients that wait together, as those do that came while the
 * daemon started, race for each instance, and one that loses waits again,
 * but not for ever. */
enum { NN_PIPE_BUSY_WAIT_MS = 5000, NN_PIPE_OPEN_LIMIT_MS = 60000 };

/* An account's or a domain's name fits in this many characters with its
 * NUL: a user's or a group's name is at most 256 (UNLEN, GNLEN), and a
 * domain's DNS name at most 255. */
enum { NN_ACCOUNT_CHARS = 257 };

/* Begin an overlapped operation's record, with the manual-reset event the
 * system sets as the operation ends. */
static DWORD overlapped_begin(OVERLAPPED *overlapped, const char **failed) {
  memset(overlapped, 0, sizeof *overlapped);
  overlapped->hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
  if (overlapped->hEvent == NULL) {
    *failed = "CreateEventW";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* Wait for the overlapped operation begun on handle to end, or for stop to
 * be set, which cancels it.  The operation is waited for to its end
 * either way, since the system writes its record until then; one that
 * ended before the cancel keeps its result.  *transferred gets the bytes
 * it moved.  An operation that failed leaves *failed as the caller set it,
 * naming the operation. */
static DWORD overlapped_finish(HANDLE handle, OVERLAPPED *overlapped,
                               HANDLE stop, DWORD *transferred,
                               const char **failed) {
  HANDLE events[2];
  DWORD woken;
  DWORD waitError = ERROR_SUCCESS;

  events[0] = overlapped->hEvent;
  events[1] = stop;
  woken = WaitForMultipleObjects(2, events, FALSE, INFINITE);
  if (woken == WAIT_FAILED) {
    waitError = GetLastError();
  }
  if (woken != WAIT_OBJECT_0) {
    (void)CancelIoEx(handle, overlapped);
  }
  if (!GetOverlappedResult(handle, overlapped, transferred, TRUE)) {
    if (waitError != ERROR_SUCCESS) {
      *failed = "WaitForMultipleObjects";
      return waitError;
    }
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_pipe_create(const wchar_t *name, int first,
                             const wchar_t *sddl, void **pipe,
                             const char **failed) {
  PSECURITY_DESCRIPTOR descriptor = NULL;
  SECURITY_ATTRIBUTES attributes;
  DWORD openMode = PIPE_ACCESS_DUPLEX | FILE_FLAG_OVERLAPPED;
  HANDLE made;
  DWORD error = ERROR_SUCCESS;

  *pipe = NULL;
  *failed = NULL;
  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          sddl, SDDL_REVISION_1, &descriptor, NULL)) {
    *failed = "ConvertStringSecurityDescriptorToSecurityDescriptorW";
    return GetLastError();
  }
  /* Not inheritable, so no process the daemon starts, a builder among
   * them, holds a client's connection open. */
  attributes.nLength = sizeof attributes;
  attributes.lpSecurityDescriptor = descriptor;
  attributes.bInheritHandle = FALSE;
  if (first) {
    openMode |= FILE_FLAG_FIRST_PIPE_INSTANCE;
  }
  made = CreateNamedPipeW(
      name, openMode,
      PIPE_TYPE_BYTE | PIPE_READMODE_BYTE | PIPE_WAIT |
          PIPE_REJECT_REMOTE_CLIENTS,
      PIPE_UNLIMITED_INSTANCES, NN_PIPE_BUFFER_BYTES, NN_PIPE_BUFFER_BYTES,
      NN_PIPE_BUSY_WAIT_MS, &attributes);
  if (made == INVALID_HANDLE_VALUE) {
    *failed = "CreateNamedPipeW";
    error = GetLastError();
  } else {
    *pipe = made;
  }
  LocalFree(descriptor);
  return error;
}

unsigned long nn_pipe_accept(void *pipe, void *stop, const char **failed) {
  OVERLAPPED overlapped;
  DWORD unused;
  DWORD error;

  *failed = NULL;
  error = overlapped_begin(&overlapped, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  for (;;) {
    *failed = "ConnectNamedPipe";
    (void)ResetEvent(overlapped.hEvent);
    if (ConnectNamedPipe(pipe, &overlapped)) {
      error = ERROR_SUCCESS;
    } else {
      error = GetLastError();
      if (error == ERROR_IO_PENDING) {
        error = overlapped_finish(pipe, &overlapped, stop, &unused, failed);
      } else if (error == ERROR_PIPE_CONNECTED) {
        /* The client connected between the instance's making and this
         * call. */
        error = ERROR_SUCCESS;
      }
    }
    if (error != ERROR_NO_DATA) {
      break;
    }
    /* The client closed its end before the instance waited for it, and
     * the instance takes no other client until it is disconnected. */
    if (!DisconnectNamedPipe(pipe)) {
      *failed = "DisconnectNamedPipe";
      error = GetLastError();
      break;
    }
  }
  CloseHandle(overlapped.hEvent);
  if (error == ERROR_SUCCESS) {
    *failed = NULL;
  }
  return error;
}

unsigned long nn_pipe_read(void *pipe, void *buffer, unsigned long size,
                           void *stop, unsigned long *got,
                           const char **failed) {
  OVERLAPPED overlapped;
  DWORD read = 0;
  DWORD error;

  *got = 0;
  *failed = NULL;
  error = overlapped_begin(&overlapped, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  *failed = "ReadFile";
  /* A read that ends at once and one that is pending alike leave their
   * result in the record, which overlapped_finish reads. */
  if (ReadFile(pipe, buffer, size, NULL, &overlapped) ||
      (error = GetLastError()) == ERROR_IO_PENDING) {
    error = overlapped_finish(pipe, &overlapped, stop, &read, failed);
  }
  CloseHandle(overlapped.hEvent);
  *got = read;
  if (error == ERROR_SUCCESS) {
    *failed = NULL;
  }
  return error;
}

unsigned long nn_pipe_write(void *pipe, const void *buffer,
                            unsigned long size, void *stop,
                            const char **failed) {
  OVERLAPPED overlapped;
  const char *rest = buffer;
  DWORD left = size;
  DWORD written;
  DWORD error;

  *failed = NULL;
  error = overlapped_begin(&overlapped, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  while (error == ERROR_SUCCESS && left > 0) {
    written = 0;
    *failed = "WriteFile";
    if (WriteFile(pipe, rest, left, NULL, &overlapped) ||
        (error = GetLastError()) == ERROR_IO_PENDING) {
      error = overlapped_finish(pipe, &overlapped, stop, &written, failed);
    }
    /* A write that takes nothing would leave the loop running forever. */
    if (error == ERROR_SUCCESS && written == 0) {
      error = ERROR_WRITE_FAULT;
    }
    rest += written;
    left -= written;
  }
  CloseHandle(overlapped.hEvent);
  if (error == ERROR_SUCCESS) {
    *failed = NULL;
  }
  return error;
}

unsigned long nn_pipe_peer_closed(void *pipe, int *closed,
                                  const char **failed) {
  DWORD error;

  *closed = 0;
  *failed = NULL;
  if (PeekNamedPipe(pipe, NULL, 0, NULL, NULL, NULL)) {
    return ERROR_SUCCESS;
  }
  error = GetLastError();
  /* The other end's close shows as a broken pipe, and a pipe whose
   * instance has been disconnected as one that is not connected. */
  if (error == ERROR_BROKEN_PIPE || error == ERROR_PIPE_NOT_CONNECTED) {
    *closed = 1;
    return ERROR_SUCCESS;
  }
  *failed = "PeekNamedPipe";
  return error;
}

/* Whether a token's group is one an access check grants by: enabled, and
 * not held for deny only, as a filtered administrator's token holds
 * Administrators. */
static int group_grants(DWORD attributes) {
  return (attributes & SE_GROUP_ENABLED) != 0 &&
         (attributes & SE_GROUP_USE_FOR_DENY_ONLY) == 0;
}

/* Every group, for a list of groups that is kept whole. */
static int group_any(DWORD attributes) {
  (void)attributes;
  return 1;
}

/* Put the string form of sid, NUL included, at out + *at, within the
 * capacity characters out holds, or with out NULL only count it; either
 * way *at moves past it. */
static DWORD sid_put(PSID sid, wchar_t *out, DWORD capacity, DWORD *at,
                     const char **failed) {
  wchar_t *text;
  DWORD length;

  if (!ConvertSidToStringSidW(sid, &text)) {
    *failed = "ConvertSidToStringSidW";
    return GetLastError();
  }
  length = (DWORD)wcslen(text) + 1;
  if (out != NULL) {
    if (length > capacity - *at) {
      LocalFree(text);
      *failed = "nn_pipe_client";
      return ERROR_INSUFFICIENT_BUFFER;
    }
    wmemcpy(out + *at, text, length);
  }
  *at += length;
  LocalFree(text);
  return ERROR_SUCCESS;
}

/* Each of the token's groups the test keeps, through sid_put. */
static DWORD groups_put(const TOKEN_GROUPS *groups, int (*keep)(DWORD),
                        wchar_t *out, DWORD capacity, DWORD *at,
                        const char **failed) {
  DWORD index;
  DWORD error = ERROR_SUCCESS;

  for (index = 0; error == ERROR_SUCCESS && index < groups->GroupCount;
       index++) {
    if (keep(groups->Groups[index].Attributes)) {
      error = sid_put(groups->Groups[index].Sid, out, capacity, at, failed);
    }
  }
  return error;
}

/* The token's user and each of its groups group_grants keeps, through
 * sid_put. */
static DWORD sids_put(const TOKEN_USER *user, const TOKEN_GROUPS *groups,
                      wchar_t *out, DWORD capacity, DWORD *at,
                      const char **failed) {
  DWORD error = sid_put(user->User.Sid, out, capacity, at, failed);

  if (error == ERROR_SUCCESS) {
    error = groups_put(groups, group_grants, out, capacity, at, failed);
  }
  return error;
}

/* The token's groups, in a buffer for the caller to release with
 * LocalFree. */
static DWORD token_groups(HANDLE token, TOKEN_GROUPS **groups,
                          const char **failed) {
  DWORD size = 0;
  DWORD error;

  *groups = NULL;
  /* The groups take as much room as the token has groups, which the
   * first call asks. */
  if (!GetTokenInformation(token, TokenGroups, NULL, 0, &size)) {
    error = GetLastError();
    if (error != ERROR_INSUFFICIENT_BUFFER) {
      *failed = "GetTokenInformation";
      return error;
    }
  }
  *groups = LocalAlloc(LMEM_FIXED, size);
  if (*groups == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (!GetTokenInformation(token, TokenGroups, *groups, size, &size)) {
    *failed = "GetTokenInformation";
    error = GetLastError();
    LocalFree(*groups);
    *groups = NULL;
    return error;
  }
  return ERROR_SUCCESS;
}

/* The SIDs a token names its holder by, as nn_pipe_client writes them,
 * and whether the token is restricted. */
static DWORD token_sids(HANDLE token, int *restricted, wchar_t **sids,
                        unsigned long *chars, const char **failed) {
  /* A TOKEN_USER is followed in the buffer by the SID it points at, as in
   * token_user_sid. */
  union {
    TOKEN_USER user;
    BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
  } user;
  TOKEN_GROUPS *groups;
  wchar_t *out;
  DWORD size = 0;
  DWORD total = 0;
  DWORD written = 0;
  DWORD error;

  if (!GetTokenInformation(token, TokenUser, &user, sizeof user, &size)) {
    *failed = "GetTokenInformation";
    return GetLastError();
  }
  *restricted = IsTokenRestricted(token) ||
                (user.user.User.Attributes & SE_GROUP_USE_FOR_DENY_ONLY) != 0;
  error = token_groups(token, &groups, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = sids_put(&user.user, groups, NULL, 0, &total, failed);
  if (error == ERROR_SUCCESS) {
    out = LocalAlloc(LMEM_FIXED, total * sizeof(wchar_t));
    if (out == NULL) {
      *failed = "LocalAlloc";
      error = GetLastError();
    } else {
      error = sids_put(&user.user, groups, out, total, &written, failed);
      if (error == ERROR_SUCCESS) {
        *sids = out;
        *chars = written;
      } else {
        LocalFree(out);
      }
    }
  }
  LocalFree(groups);
  return error;
}

unsigned long nn_pipe_client(void *pipe, unsigned long *process,
                             int *restricted, wchar_t **sids,
                             unsigned long *chars, const char **failed) {
  ULONG client;
  HANDLE token = NULL;
  DWORD error = ERROR_SUCCESS;

  *process = 0;
  *restricted = 0;
  *sids = NULL;
  *chars = 0;
  *failed = NULL;
  if (!GetNamedPipeClientProcessId(pipe, &client)) {
    *failed = "GetNamedPipeClientProcessId";
    return GetLastError();
  }
  if (!ImpersonateNamedPipeClient(pipe)) {
    *failed = "ImpersonateNamedPipeClient";
    return GetLastError();
  }
  /* Opened as the process rather than as the client, whose token a client
   * that lets itself be identified but not impersonated cannot open. */
  if (!OpenThreadToken(GetCurrentThread(), TOKEN_QUERY, TRUE, &token)) {
    *failed = "OpenThreadToken";
    error = GetLastError();
  }
  /* The thread goes on to run the caller's code, none of which may run as
   * the client, and Windows' guidance for a thread that cannot stop
   * impersonating is to end the process. */
  if (!RevertToSelf()) {
    abort();
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = token_sids(token, restricted, sids, chars, failed);
  CloseHandle(token);
  if (error == ERROR_SUCCESS) {
    *process = client;
  }
  return error;
}

unsigned long nn_pipe_open(const wchar_t *name, unsigned long access,
                           void **pipe, int *waited, const char **failed) {
  const ULONGLONG deadline = GetTickCount64() + NN_PIPE_OPEN_LIMIT_MS;
  HANDLE opened;
  DWORD error;

  *pipe = NULL;
  *waited = 0;
  *failed = NULL;
  for (;;) {
    /* SECURITY_IDENTIFICATION lets the daemon read who the client is, and
     * not act as it. */
    opened = CreateFileW(name, access, 0, NULL, OPEN_EXISTING,
                         FILE_FLAG_OVERLAPPED | SECURITY_SQOS_PRESENT |
                             SECURITY_IDENTIFICATION,
                         NULL);
    if (opened != INVALID_HANDLE_VALUE) {
      *pipe = opened;
      return ERROR_SUCCESS;
    }
    error = GetLastError();
    if (error != ERROR_PIPE_BUSY || GetTickCount64() >= deadline) {
      *failed = "CreateFileW";
      return error;
    }
    /* Another client may take the instance that frees before this one
     * opens it, which only sends this one back to wait.  A wait that runs
     * out says that every instance stayed busy, which is the open's
     * failure. */
    if (!WaitNamedPipeW(name, NMPWAIT_USE_DEFAULT_WAIT)) {
      error = GetLastError();
      *waited = 1;
      if (error == ERROR_SEM_TIMEOUT) {
        *failed = "CreateFileW";
        return ERROR_PIPE_BUSY;
      }
      *failed = "WaitNamedPipeW";
      return error;
    }
  }
}

unsigned long nn_pipe_owner(void *pipe, wchar_t **sid, const char **failed) {
  PSID owner = NULL;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  /* The owner the pipe's creator gave it. */
  error = GetSecurityInfo(pipe, SE_KERNEL_OBJECT, OWNER_SECURITY_INFORMATION,
                          &owner, NULL, NULL, NULL, &descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  if (owner != NULL && !ConvertSidToStringSidW(owner, sid)) {
    *failed = "ConvertSidToStringSidW";
    *sid = NULL;
    error = GetLastError();
  }
  LocalFree(descriptor);
  return error;
}

/* The integrity level the mandatory label in SACL gives, written to *LEVEL:
 * the last subauthority of the SID of the label's entry that applies to the
 * object itself, or Medium where the list holds none, as Windows reads an
 * object with no label.  An entry for what the object holds alone, which
 * is inherit-only, gives the object itself no label.  The list was read for
 * the label alone, so it holds no other kind of entry. */
static unsigned long sacl_integrity(PACL sacl, unsigned long *level,
                                    const char **failed) {
  DWORD index;

  *level = SECURITY_MANDATORY_MEDIUM_RID;
  for (index = 0; sacl != NULL && index < sacl->AceCount; index++) {
    void *entry;
    SYSTEM_MANDATORY_LABEL_ACE *label;
    PSID sid;

    if (!GetAce(sacl, index, &entry)) {
      *failed = "GetAce";
      return GetLastError();
    }
    label = entry;
    if (label->Header.AceType == SYSTEM_MANDATORY_LABEL_ACE_TYPE &&
        (label->Header.AceFlags & INHERIT_ONLY_ACE) == 0) {
      sid = (PSID)&label->SidStart;
      *level = *GetSidSubAuthority(
          sid, (DWORD)(*GetSidSubAuthorityCount(sid) - 1));
      break;
    }
  }
  return ERROR_SUCCESS;
}

unsigned long nn_pipe_integrity(void *pipe, unsigned long *level,
                                const char **failed) {
  PACL sacl = NULL;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  DWORD error;

  *level = SECURITY_MANDATORY_MEDIUM_RID;
  *failed = NULL;
  error = GetSecurityInfo(pipe, SE_KERNEL_OBJECT, LABEL_SECURITY_INFORMATION,
                          NULL, NULL, NULL, &sacl, &descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  error = sacl_integrity(sacl, level, failed);
  LocalFree(descriptor);
  return error;
}

unsigned long nn_entry_integrity(const wchar_t *path, unsigned long *level,
                                 const char **failed) {
  HANDLE entry;
  PACL sacl = NULL;
  PSECURITY_DESCRIPTOR descriptor = NULL;
  DWORD error;

  *level = SECURITY_MANDATORY_MEDIUM_RID;
  *failed = NULL;
  /* READ_CONTROL is the one right reading a label takes, and the open is
   * of the entry itself, as nn_entry_security's is. */
  entry = CreateFileW(path, READ_CONTROL,
                      FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE,
                      NULL, OPEN_EXISTING,
                      FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT,
                      NULL);
  if (entry == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  error = GetSecurityInfo(entry, SE_FILE_OBJECT, LABEL_SECURITY_INFORMATION,
                          NULL, NULL, NULL, &sacl, &descriptor);
  CloseHandle(entry);
  if (error != ERROR_SUCCESS) {
    *failed = "GetSecurityInfo";
    return error;
  }
  error = sacl_integrity(sacl, level, failed);
  LocalFree(descriptor);
  return error;
}

/* Whether the token holds the group enabled, not for deny only, and with
 * the right to own objects as it: the way an elevated administrator's
 * token holds Administrators, and a filtered one, which holds the group
 * for deny only, does not. */
static int token_owns_as_group(const TOKEN_GROUPS *groups, PSID group) {
  DWORD index;
  DWORD attributes;

  for (index = 0; index < groups->GroupCount; index++) {
    if (EqualSid(groups->Groups[index].Sid, group)) {
      attributes = groups->Groups[index].Attributes;
      return (attributes & SE_GROUP_ENABLED) != 0 &&
             (attributes & SE_GROUP_OWNER) != 0 &&
             (attributes & SE_GROUP_USE_FOR_DENY_ONLY) == 0;
    }
  }
  return 0;
}

unsigned long nn_token_pipe_owner(void *token, wchar_t **sid,
                                  const char **failed) {
  HANDLE opened = NULL;
  union {
    SID sid;
    BYTE bytes[SECURITY_MAX_SID_SIZE];
  } administrators;
  DWORD administratorsSize = sizeof administrators;
  TOKEN_GROUPS *groups = NULL;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  if (token == NULL) {
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &opened)) {
      *failed = "OpenProcessToken";
      return GetLastError();
    }
    token = opened;
  }
  if (!CreateWellKnownSid(WinBuiltinAdministratorsSid, NULL,
                          &administrators.sid, &administratorsSize)) {
    *failed = "CreateWellKnownSid";
    error = GetLastError();
  } else {
    error = token_groups(token, &groups, failed);
  }
  if (error == ERROR_SUCCESS) {
    if (!token_owns_as_group(groups, &administrators.sid)) {
      error = token_user_sid(token, sid, failed);
    } else if (!ConvertSidToStringSidW(&administrators.sid, sid)) {
      *failed = "ConvertSidToStringSidW";
      *sid = NULL;
      error = GetLastError();
    }
    LocalFree(groups);
  }
  if (opened != NULL) {
    CloseHandle(opened);
  }
  return error;
}

unsigned long nn_pipe_present(const wchar_t *path, const wchar_t *name,
                              int *present, const char **failed) {
  WIN32_FIND_DATAW found;
  HANDLE search;
  DWORD error = ERROR_SUCCESS;

  *present = 0;
  *failed = NULL;
  /* A search of the pipes' namespace lists the pipes whose names match;
   * opening the pipe or asking its attributes would connect to an
   * instance.  A name holding a wildcard matches others, so each found
   * name is compared with the one asked for. */
  search = FindFirstFileW(path, &found);
  if (search == INVALID_HANDLE_VALUE) {
    /* The pipes' namespace answers a search that matches nothing with
     * ERROR_NO_MORE_FILES, where a directory on disk answers
     * ERROR_FILE_NOT_FOUND. */
    error = GetLastError();
    if (error == ERROR_FILE_NOT_FOUND || error == ERROR_NO_MORE_FILES) {
      return ERROR_SUCCESS;
    }
    *failed = "FindFirstFileW";
    return error;
  }
  do {
    if (CompareStringOrdinal(found.cFileName, -1, name, -1, TRUE) ==
        CSTR_EQUAL) {
      *present = 1;
    }
  } while (!*present && FindNextFileW(search, &found));
  if (!*present) {
    error = GetLastError();
    if (error == ERROR_NO_MORE_FILES) {
      error = ERROR_SUCCESS;
    } else {
      *failed = "FindNextFileW";
    }
  }
  FindClose(search);
  return error;
}

/* Whether an account whose name resolved to this type is of the kind
 * asked for.  SYSTEM, LOCAL SERVICE and a service's virtual account are
 * filed as well-known groups yet are the users processes run as, so a user
 * may be one. */
static int use_fits(SID_NAME_USE use, int kind) {
  if (kind == NN_ACCOUNT_USER) {
    return use == SidTypeUser || use == SidTypeWellKnownGroup;
  }
  return use == SidTypeGroup || use == SidTypeAlias ||
         use == SidTypeWellKnownGroup;
}

unsigned long nn_account_sid(const wchar_t *name, int kind, wchar_t **sid,
                             const char **failed) {
  wchar_t qualified[NN_QUALIFIED_NAME_CHARS];
  const wchar_t *searched = name;
  union {
    SID sid;
    BYTE bytes[SECURITY_MAX_SID_SIZE];
  } found;
  DWORD sidSize = sizeof found;
  wchar_t domain[NN_ACCOUNT_CHARS];
  DWORD domainChars = NN_ACCOUNT_CHARS;
  SID_NAME_USE use;
  DWORD error;

  *sid = NULL;
  *failed = NULL;
  /* A name that names no domain is searched for among this machine's
   * accounts alone: handed to LookupAccountNameW bare, it falls through to
   * the domain the machine belongs to. */
  if (wcspbrk(name, L"\\@") == NULL) {
    error = qualified_local_name(name, qualified, failed);
    if (error == ERROR_INSUFFICIENT_BUFFER) {
      return ERROR_SUCCESS;
    }
    if (error != ERROR_SUCCESS) {
      return error;
    }
    searched = qualified;
  }
  if (!LookupAccountNameW(NULL, searched, &found.sid, &sidSize, domain,
                          &domainChars, &use)) {
    error = GetLastError();
    if (error == ERROR_NONE_MAPPED) {
      return ERROR_SUCCESS;
    }
    *failed = "LookupAccountNameW";
    return error;
  }
  if (!use_fits(use, kind)) {
    return ERROR_SUCCESS;
  }
  if (!ConvertSidToStringSidW(&found.sid, sid)) {
    error = GetLastError();
    *failed = "ConvertSidToStringSidW";
    *sid = NULL;
    return error;
  }
  return ERROR_SUCCESS;
}

/* The groups of the account whose SID is given, from the access check's
 * own source for them, in a buffer for the caller to release with
 * LocalFree. */
static DWORD account_context_groups(PSID user, TOKEN_GROUPS **groups,
                                    const char **failed) {
  AUTHZ_RESOURCE_MANAGER_HANDLE manager = NULL;
  AUTHZ_CLIENT_CONTEXT_HANDLE context = NULL;
  LUID identifier = {0, 0};
  DWORD size = 0;
  DWORD error = ERROR_SUCCESS;

  *groups = NULL;
  /* No audit event is made for a context that only reads groups. */
  if (!AuthzInitializeResourceManager(AUTHZ_RM_FLAG_NO_AUDIT, NULL, NULL, NULL,
                                      NULL, &manager)) {
    *failed = "AuthzInitializeResourceManager";
    return GetLastError();
  }
  if (!AuthzInitializeContextFromSid(0, user, manager, NULL, identifier, NULL,
                                     &context)) {
    *failed = "AuthzInitializeContextFromSid";
    error = GetLastError();
  } else {
    /* The first call asks how much room the groups take. */
    (void)AuthzGetInformationFromContext(context, AuthzContextInfoGroupsSids,
                                         0, &size, NULL);
    *groups = LocalAlloc(LMEM_FIXED, size);
    if (*groups == NULL) {
      *failed = "LocalAlloc";
      error = GetLastError();
    } else if (!AuthzGetInformationFromContext(
                   context, AuthzContextInfoGroupsSids, size, &size,
                   *groups)) {
      *failed = "AuthzGetInformationFromContext";
      error = GetLastError();
      LocalFree(*groups);
      *groups = NULL;
    }
    AuthzFreeContext(context);
  }
  AuthzFreeResourceManager(manager);
  return error;
}

unsigned long nn_account_groups(const wchar_t *sid, wchar_t **sids,
                                unsigned long *chars, const char **failed) {
  PSID user = NULL;
  TOKEN_GROUPS *groups = NULL;
  wchar_t *out;
  DWORD total = 0;
  DWORD written = 0;
  DWORD error;

  *sids = NULL;
  *chars = 0;
  *failed = NULL;
  if (!ConvertStringSidToSidW(sid, &user)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  error = account_context_groups(user, &groups, failed);
  LocalFree(user);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = groups_put(groups, group_any, NULL, 0, &total, failed);
  if (error == ERROR_SUCCESS) {
    /* One more than the groups' text, so an account in no group still gets
     * a buffer to release. */
    out = LocalAlloc(LMEM_FIXED, ((size_t)total + 1) * sizeof(wchar_t));
    if (out == NULL) {
      *failed = "LocalAlloc";
      error = GetLastError();
    } else {
      error = groups_put(groups, group_any, out, total, &written, failed);
      if (error == ERROR_SUCCESS) {
        *sids = out;
        *chars = written;
      } else {
        LocalFree(out);
      }
    }
  }
  LocalFree(groups);
  return error;
}

unsigned long nn_account_name(const wchar_t *sid, wchar_t **name,
                              const char **failed) {
  PSID binary = NULL;
  wchar_t account[NN_ACCOUNT_CHARS];
  DWORD accountChars = NN_ACCOUNT_CHARS;
  wchar_t domain[NN_ACCOUNT_CHARS];
  DWORD domainChars = NN_ACCOUNT_CHARS;
  SID_NAME_USE use;
  size_t accountLength;
  size_t domainLength;
  size_t prefix;
  wchar_t *joined;
  DWORD error;

  *name = NULL;
  *failed = NULL;
  if (!ConvertStringSidToSidW(sid, &binary)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  if (!LookupAccountSidW(NULL, binary, account, &accountChars, domain,
                         &domainChars, &use)) {
    error = GetLastError();
    LocalFree(binary);
    if (error == ERROR_NONE_MAPPED) {
      return ERROR_SUCCESS;
    }
    *failed = "LookupAccountSidW";
    return error;
  }
  LocalFree(binary);
  accountLength = wcslen(account);
  domainLength = wcslen(domain);
  prefix = domainLength > 0 ? domainLength + 1 : 0;
  joined = LocalAlloc(LMEM_FIXED,
                      (prefix + accountLength + 1) * sizeof(wchar_t));
  if (joined == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (domainLength > 0) {
    wmemcpy(joined, domain, domainLength);
    joined[domainLength] = L'\\';
  }
  wmemcpy(joined + prefix, account, accountLength + 1);
  *name = joined;
  return ERROR_SUCCESS;
}

unsigned long nn_account_is_administrator(const wchar_t *sid, int *member,
                                          const char **failed) {
  union {
    SID sid;
    BYTE bytes[SECURITY_MAX_SID_SIZE];
  } administrators;
  DWORD administratorsSize = sizeof administrators;
  PSID user = NULL;
  TOKEN_GROUPS *groups = NULL;
  DWORD error;
  DWORD index;

  *member = 0;
  *failed = NULL;
  if (!CreateWellKnownSid(WinBuiltinAdministratorsSid, NULL, &administrators,
                          &administratorsSize)) {
    *failed = "CreateWellKnownSid";
    return GetLastError();
  }
  if (!ConvertStringSidToSidW(sid, &user)) {
    *failed = "ConvertStringSidToSidW";
    return GetLastError();
  }
  error = account_context_groups(user, &groups, failed);
  LocalFree(user);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  for (index = 0; index < groups->GroupCount && !*member; index++) {
    if (EqualSid(groups->Groups[index].Sid, &administrators)) {
      *member = 1;
    }
  }
  LocalFree(groups);
  return ERROR_SUCCESS;
}

/* The rights a node is opened with, once, for the whole of what a handover
 * does to it: reading its attributes, its owner and DACL, and writing both,
 * and for a directory listing it.  They are named and no more, and none is a
 * right to its data or to delete it, which another opener's share mode
 * would refuse to a handle opened beside it: a store file the daemon holds
 * open, a database among them, is opened like any other.  A node that
 * refuses one of them is refused to the handover. */
#define NODE_ACCESS                                                            \
  (READ_CONTROL | WRITE_DAC | WRITE_OWNER | FILE_READ_ATTRIBUTES)
#define NODE_SHARE (FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE)

/* The size of the buffer a directory's listing is read through. */
#define CHILD_LIST_BUFFER_BYTES 65536

/* One entry of the listing nn_node_children returns is padded to a
 * multiple of this many bytes, so each starts aligned for its 64-bit ID. */
#define CHILD_RECORD_ALIGN 8

/* How many bytes of an entry come before its name: the 64-bit ID, the
 * attributes, 32 bits, and the name's length, 32 bits. */
#define CHILD_RECORD_HEADER_BYTES 16

/* The information class of NtQueryInformationFile that lists the names of
 * a file's hard links (FileHardLinkInformation), and where its parts are:
 * a FILE_LINKS_INFORMATION is the bytes needed and the entries returned,
 * 32 bits each, then the entries; a FILE_LINK_ENTRY_INFORMATION is the
 * offset of the next entry, 32 bits, the file ID of the directory the name
 * is in, 64 bits and aligned to 8, the name's length in bytes, 32 bits, and
 * the name.  The layout is the kernel's, which no header gives. */
enum { NN_FILE_HARD_LINK_INFORMATION = 46 };
#define LINKS_ENTRY_COUNT_OFFSET 4
#define LINKS_FIRST_ENTRY_OFFSET 8
#define LINK_NEXT_OFFSET 0
#define LINK_PARENT_OFFSET 8
#define LINK_MINIMUM_BYTES 20

/* The first size, and the most, the answer for a file's links, its streams
 * or its extended attributes is asked for: a name is at most 32767 wide
 * characters and a file at most 1023 names, and a file's extended
 * attributes are at most 64 KiB, so the most is well past what a file can
 * hold. */
#define LINKS_INITIAL_BYTES 4096
#define LINKS_MAXIMUM_BYTES (16 * 1024 * 1024)

/* NTSTATUS values, which only the DDK headers name: the answers that say
 * the buffer given was too small, and those that say a file has no
 * extended attributes or its volume has none. */
#define NN_STATUS_BUFFER_OVERFLOW ((NTSTATUS)0x80000005L)
#define NN_STATUS_INFO_LENGTH_MISMATCH ((NTSTATUS)0xC0000004L)
#define NN_STATUS_BUFFER_TOO_SMALL ((NTSTATUS)0xC0000023L)
#define NN_STATUS_NO_EAS_ON_FILE ((NTSTATUS)0xC0000052L)
#define NN_STATUS_EAS_NOT_SUPPORTED ((NTSTATUS)0xC000004FL)
#define NN_STATUS_NO_MORE_EAS ((NTSTATUS)0x80000012L)

typedef NTSTATUS(NTAPI *nn_nt_query_information_file)(HANDLE, PIO_STATUS_BLOCK,
                                                      PVOID, ULONG, ULONG);
typedef ULONG(NTAPI *nn_rtl_nt_status_to_dos_error)(NTSTATUS);

/* The export of ntdll, which is always loaded but not on the link line,
 * called NAME, or NULL. */
static FARPROC ntdll_export(const char *name) {
  HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");

  return ntdll == NULL ? NULL : GetProcAddress(ntdll, name);
}

/* The Win32 error an NTSTATUS stands for. */
static unsigned long dos_error(NTSTATUS status) {
  nn_rtl_nt_status_to_dos_error convert =
      (nn_rtl_nt_status_to_dos_error)ntdll_export("RtlNtStatusToDosError");

  return convert == NULL ? ERROR_GEN_FAILURE : convert(status);
}

/* The options every open of a node asks for: a link is opened as itself,
 * never followed (FILE_OPEN_REPARSE_POINT), and the open is made for backup
 * intent (FILE_OPEN_FOR_BACKUP_INTENT), which a token that holds the backup
 * or restore privilege, enabled, uses to pass the node's access list and
 * which a token without them does not: it is the same for every open of a
 * node, of an entry of a directory and of a stream of a file among them.
 * NODE_OPEN_OPTIONS adds the file position a handle read or written in
 * order keeps, which needs SYNCHRONIZE among its rights. */
#define NODE_OPEN_BASE_OPTIONS                                                 \
  (FILE_OPEN_REPARSE_POINT | FILE_OPEN_FOR_BACKUP_INTENT)
#define NODE_OPEN_OPTIONS (NODE_OPEN_BASE_OPTIONS | FILE_SYNCHRONOUS_IO_NONALERT)

typedef NTSTATUS(NTAPI *nn_nt_create_file)(PHANDLE, ACCESS_MASK,
                                           POBJECT_ATTRIBUTES, PIO_STATUS_BLOCK,
                                           PLARGE_INTEGER, ULONG, ULONG, ULONG,
                                           ULONG, PVOID, ULONG);
typedef NTSTATUS(NTAPI *nn_rtl_dos_path_to_nt_path)(PCWSTR, PUNICODE_STRING,
                                                    PWSTR *, PVOID);
typedef VOID(NTAPI *nn_rtl_free_unicode_string)(PUNICODE_STRING);

/* Open or make the object NAME names, relative to the handle ROOT where it
 * is not NULL, as DISPOSITION (FILE_OPEN or FILE_CREATE) and OPTIONS say,
 * with every share mode.  FILE_COMPLETE_IF_OPLOCKED is always asked for: an
 * open that conflicts with an oplock another process holds then completes
 * while the break is pending, where it would otherwise wait until the
 * holder acknowledges it.  STATUS_OPLOCK_BREAK_IN_PROGRESS, the answer to
 * that, is a success.  That is all the flag does, and only for the open: a
 * call on the handle that conflicts with the oplock, such as a deletion, a
 * rename, a read, a write, the deletion of a stream or the setting of a
 * security descriptor, may wait until the holder acknowledges the break, and
 * the system sets no limit to that wait.  Each of those calls bounds the
 * wait (nn_winfs.h).  A made object is given DESCRIPTOR, a self-relative
 * security descriptor, where it is not NULL. */
static unsigned long open_object(HANDLE root, PUNICODE_STRING name,
                                 ULONG object_flags, ACCESS_MASK access,
                                 void *descriptor, ULONG disposition,
                                 ULONG options, HANDLE *node,
                                 const char **failed) {
  nn_nt_create_file create_file =
      (nn_nt_create_file)ntdll_export("NtCreateFile");
  OBJECT_ATTRIBUTES attributes;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;

  if (create_file == NULL) {
    *failed = "NtCreateFile";
    return ERROR_PROC_NOT_FOUND;
  }
  memset(&attributes, 0, sizeof attributes);
  attributes.Length = sizeof attributes;
  attributes.RootDirectory = root;
  attributes.ObjectName = name;
  attributes.Attributes = object_flags;
  attributes.SecurityDescriptor = descriptor;
  memset(&iosb, 0, sizeof iosb);
  status = create_file(node, access, &attributes, &iosb, NULL,
                       FILE_ATTRIBUTE_NORMAL, NODE_SHARE, disposition,
                       options | FILE_COMPLETE_IF_OPLOCKED, NULL, 0);
  if (status < 0) {
    *failed = "NtCreateFile";
    return dos_error(status);
  }
  return ERROR_SUCCESS;
}

/* Open the node at PATH, a link not followed, for ACCESS with OPTIONS, the
 * path converted to the NT form as nn_node_open_access says. */
static unsigned long open_path(const wchar_t *path, ACCESS_MASK access,
                               ULONG options, void **node,
                               const char **failed) {
  nn_rtl_dos_path_to_nt_path to_nt_path =
      (nn_rtl_dos_path_to_nt_path)ntdll_export(
          "RtlDosPathNameToNtPathName_U_WithStatus");
  nn_rtl_free_unicode_string release =
      (nn_rtl_free_unicode_string)ntdll_export("RtlFreeUnicodeString");
  UNICODE_STRING name;
  HANDLE opened = NULL;
  NTSTATUS status;
  unsigned long error;

  *node = NULL;
  *failed = NULL;
  if (to_nt_path == NULL || release == NULL) {
    *failed = "RtlDosPathNameToNtPathName_U_WithStatus";
    return ERROR_PROC_NOT_FOUND;
  }
  /* The status says why a path could not be converted (a name Windows
   * cannot hold, no memory), which is no answer about whether anything is
   * at the path. */
  status = to_nt_path(path, &name, NULL, NULL);
  if (status < 0) {
    *failed = "RtlDosPathNameToNtPathName_U_WithStatus";
    return dos_error(status);
  }
  error = open_object(NULL, &name, OBJ_CASE_INSENSITIVE, access, NULL,
                      FILE_OPEN, options, &opened, failed);
  release(&name);
  if (error == ERROR_SUCCESS) {
    *node = opened;
  }
  return error;
}

unsigned long nn_node_open_access(const wchar_t *path, unsigned long access,
                                  void **node, const char **failed) {
  return open_path(path, (ACCESS_MASK)access | SYNCHRONIZE, NODE_OPEN_OPTIONS,
                   node, failed);
}

unsigned long nn_node_open_to_move(const wchar_t *path, void **node,
                                   const char **failed) {
  return open_path(path, DELETE, NODE_OPEN_BASE_OPTIONS, node, failed);
}

unsigned long nn_node_open(const wchar_t *path, void **node,
                           const char **failed) {
  return nn_node_open_access(path, NODE_ACCESS | FILE_LIST_DIRECTORY, node,
                             failed);
}

unsigned long nn_node_open_child(void *parent, unsigned long long id,
                                 int directory, void **node,
                                 const char **failed) {
  UNICODE_STRING name;
  HANDLE opened = NULL;
  ACCESS_MASK access =
      (directory ? NODE_ACCESS | FILE_LIST_DIRECTORY : NODE_ACCESS) |
      SYNCHRONIZE;
  unsigned long error;

  *node = NULL;
  *failed = NULL;
  /* The file ID is the name, given as the eight bytes of the number. */
  name.Buffer = (PWSTR)&id;
  name.Length = (USHORT)sizeof id;
  name.MaximumLength = name.Length;
  error = open_object(parent, &name, 0, access, NULL, FILE_OPEN,
                      NODE_OPEN_OPTIONS | FILE_OPEN_BY_FILE_ID, &opened,
                      failed);
  if (error == ERROR_SUCCESS) {
    *node = opened;
  }
  return error;
}

unsigned long nn_node_open_child_read(void *parent, unsigned long long id,
                                      void **node, const char **failed) {
  UNICODE_STRING name;
  HANDLE opened = NULL;
  unsigned long error;

  *node = NULL;
  *failed = NULL;
  /* The file ID is the name, given as the eight bytes of the number. */
  name.Buffer = (PWSTR)&id;
  name.Length = (USHORT)sizeof id;
  name.MaximumLength = name.Length;
  error = open_object(parent, &name, 0, READ_CONTROL | FILE_READ_ATTRIBUTES,
                      NULL, FILE_OPEN,
                      NODE_OPEN_BASE_OPTIONS | FILE_OPEN_BY_FILE_ID, &opened,
                      failed);
  if (error == ERROR_SUCCESS) {
    *node = opened;
  }
  return error;
}

/* The most characters a name is given to NtCreateFile with: its length in
 * bytes is a 16-bit field. */
#define ENTRY_NAME_MAX_CHARS (0xFFFF / sizeof(WCHAR))

/* The characters no single entry name has: the two path separators, and the
 * colon, which names a stream of an entry. */
#define ENTRY_NAME_FORBIDDEN_CHARS L"\\/:"

/* Whether the NAME of CHARS characters is the name of one entry of a
 * directory: not empty, not longer than a name can be given, and with no
 * separator or colon in it, so that it cannot name a path or a stream. */
static int is_entry_name(const wchar_t *name, size_t chars) {
  return chars != 0 && chars <= ENTRY_NAME_MAX_CHARS &&
         wcscspn(name, ENTRY_NAME_FORBIDDEN_CHARS) == chars;
}

unsigned long nn_node_entry(void *parent, const wchar_t *name, int mode,
                            unsigned long access, void *descriptor,
                            void **node, const char **failed) {
  size_t chars = wcslen(name);
  int kind = mode & ~(NN_ENTRY_EXACT_CASE | NN_ENTRY_WRITE_THROUGH);
  int makes = kind == NN_ENTRY_CREATE || kind == NN_ENTRY_CREATE_DIRECTORY;
  ULONG options = NODE_OPEN_BASE_OPTIONS;
  UNICODE_STRING entry;
  HANDLE opened = NULL;
  unsigned long error;

  *node = NULL;
  *failed = NULL;
  if (!is_entry_name(name, chars)) {
    *failed = "the entry's name";
    return ERROR_INVALID_NAME;
  }
  if (kind == NN_ENTRY_CREATE) {
    options |= FILE_NON_DIRECTORY_FILE;
  } else if (kind == NN_ENTRY_OPEN_DIRECTORY ||
             kind == NN_ENTRY_CREATE_DIRECTORY) {
    options |= FILE_DIRECTORY_FILE;
  }
  /* NtCreateFile refuses the flag that keeps a file position without the
   * right to wait on the handle, and a handle that is not read or written
   * in order has no use for either. */
  if ((access & SYNCHRONIZE) != 0) {
    options |= FILE_SYNCHRONOUS_IO_NONALERT;
  }
  if ((mode & NN_ENTRY_WRITE_THROUGH) != 0) {
    options |= FILE_WRITE_THROUGH;
  }
  entry.Buffer = (PWSTR)name;
  entry.Length = (USHORT)(chars * sizeof(WCHAR));
  entry.MaximumLength = entry.Length;
  error = open_object(parent, &entry,
                      (mode & NN_ENTRY_EXACT_CASE) != 0 ? 0
                                                        : OBJ_CASE_INSENSITIVE,
                      (ACCESS_MASK)access,
                      makes ? descriptor : NULL,
                      makes ? FILE_CREATE : FILE_OPEN, options, &opened,
                      failed);
  if (error == ERROR_SUCCESS) {
    *node = opened;
  }
  return error;
}

/* Bounding the calls that can wait on another process.  A deletion, a
 * rename, a read, a write, the deletion of a stream or the setting of a
 * security descriptor can wait for the holder of an oplock on the node to
 * acknowledge its break, and the system sets no limit to that wait: a
 * process that never acknowledges would hold the calling thread for ever.
 * Each such system call is therefore run, whether or not it is known to
 * wait, between held_wait_begin and held_wait_end, which register the
 * calling thread with a watchdog thread and a deadline.  The watchdog
 * cancels the thread's synchronous I/O (CancelSynchronousIo) once
 * the deadline has passed, and again at every HELD_NODE_RETRY_MILLISECONDS
 * until the call is deregistered, so that a cancel that finds nothing
 * pending, because the call had not yet reached the system, is made again.
 * held_wait_end says whether the watchdog cancelled the call, and a call
 * that failed and was cancelled answers NN_NODE_HELD whatever error the
 * system gave it (a cancelled call gives ERROR_OPERATION_ABORTED).  A call
 * that succeeded stays a success: a cancel that comes as a call is about to
 * complete may find nothing to cancel or let the call complete normally, and
 * the caller is then told what the call did.
 *
 * The bound is the system call's, and a read or a write is bounded once for
 * each chunk it moves, so that a slow transfer of a large file is not taken
 * for a held node.  The work is done by this thread and no Haskell timer, so
 * it holds however the Haskell caller's exceptions are masked, and it costs
 * one registration, not a timer that outlives the call, however large the
 * tree.  Deadlines are counted in unbiased interrupt time, which leaves out
 * the time the machine spends asleep or hibernating, as the timeout of a
 * wait does, so that a machine that resumes does not find every call in
 * flight past its deadline.  The clock advances in steps of 16 milliseconds
 * or less, so a call may be cancelled that much before the bound. */
#define HELD_NODE_RETRY_MILLISECONDS 250ULL
#define HELD_UNITS_PER_MILLISECOND 10000ULL
#define HELD_NODE_WAIT_UNITS \
  (NN_HELD_NODE_WAIT_SECONDS * 1000ULL * HELD_UNITS_PER_MILLISECOND)
#define HELD_NODE_RETRY_UNITS \
  (HELD_NODE_RETRY_MILLISECONDS * HELD_UNITS_PER_MILLISECOND)

/* A call registered with the watchdog.  It lives on the calling thread's
 * stack between held_wait_begin and held_wait_end, and the list it is on is
 * read by the watchdog only under the lock.  Its deadline is in unbiased
 * interrupt time, in units of 100 nanoseconds. */
struct held_wait {
  struct held_wait *next;
  HANDLE thread;
  ULONGLONG deadline;
  int cancelled;
};

/* The watchdog's state.  It is global because one thread serves every
 * bounded call in the process, whichever thread makes it: the calls come
 * from every thread of the service, and a thread per call would cost more
 * than the calls it watches.  It is started on the first bounded call, and
 * lives until the process ends, which is why nothing here is released: its
 * event and lock are the process's own.  IDLE says that the watchdog is
 * asleep with no deadline to wake it, which it sets under the lock before
 * it sleeps, and that a call that registers is to signal the event: a call
 * that registers while the watchdog is awake, or asleep until a deadline
 * that is no later than its own, wakes nothing. */
static struct {
  INIT_ONCE started;
  CRITICAL_SECTION lock;
  HANDLE wake;
  struct held_wait *waits;
  int idle;
} watchdog = {.started = INIT_ONCE_STATIC_INIT};

/* The unbiased interrupt time now, in units of 100 nanoseconds.  The call
 * fails for a null pointer alone, which this does not pass. */
static ULONGLONG held_clock(void) {
  ULONGLONG now = 0;
  BOOL queried = QueryUnbiasedInterruptTime(&now);

  NN_ASSERT(queried, "QueryUnbiasedInterruptTime");
  return now;
}

/* The watchdog thread: cancel the calls whose time has passed, then sleep
 * until the next time that is due, or until a call registers when none was
 * registered. */
static DWORD WINAPI watch_held_waits(LPVOID unused) {
  (void)unused;
  for (;;) {
    ULONGLONG now;
    ULONGLONG nearest = 0;
    DWORD result;
    int pending = 0;
    struct held_wait *wait;

    EnterCriticalSection(&watchdog.lock);
    now = held_clock();
    for (wait = watchdog.waits; wait != NULL; wait = wait->next) {
      if (wait->deadline <= now) {
        wait->cancelled = 1;
        (void)CancelSynchronousIo(wait->thread);
        wait->deadline = now + HELD_NODE_RETRY_UNITS;
      }
      if (!pending || wait->deadline < nearest) {
        nearest = wait->deadline;
        pending = 1;
      }
    }
    watchdog.idle = !pending;
    LeaveCriticalSection(&watchdog.lock);
    /* The nearest deadline is after now and at most the bound away, so the
     * wait in milliseconds, rounded up so that the thread does not wake
     * before it, fits a DWORD and is not INFINITE. */
    result = WaitForSingleObject(
        watchdog.wake,
        pending ? (DWORD)((nearest - now + HELD_UNITS_PER_MILLISECOND - 1) /
                          HELD_UNITS_PER_MILLISECOND)
                : INFINITE);
    /* A wait that fails (WAIT_FAILED, which a handle that is not valid
     * gives) would leave every later call with no thread to cancel it, and
     * a loop that went on would spin, so the process stops: the event is
     * this file's own and lives as long as the process, so a wait on it
     * that fails is a defect.  NN_ASSERT's message goes to standard error,
     * which a service has no console for, so it may be seen nowhere; the
     * abort that follows is what ends the process, and what the service's
     * recovery settings then act on. */
    NN_ASSERT(result == WAIT_OBJECT_0 || result == WAIT_TIMEOUT,
              "the watchdog's wait for its event failed");
  }
}

/* Make the lock and the event and start the watchdog, once.  A failure
 * undoes what was made, so that the next bounded call tries again, and says
 * its error in *PARAMETER, which is a DWORD. */
static BOOL CALLBACK start_watchdog(PINIT_ONCE once, PVOID parameter,
                                    PVOID *context) {
  HANDLE thread;
  DWORD error;

  (void)once;
  (void)context;
  InitializeCriticalSection(&watchdog.lock);
  watchdog.wake = CreateEventW(NULL, FALSE, FALSE, NULL);
  if (watchdog.wake == NULL) {
    *(DWORD *)parameter = GetLastError();
    DeleteCriticalSection(&watchdog.lock);
    return FALSE;
  }
  thread = CreateThread(NULL, 0, watch_held_waits, NULL, 0, NULL);
  if (thread == NULL) {
    error = GetLastError();
    CloseHandle(watchdog.wake);
    watchdog.wake = NULL;
    DeleteCriticalSection(&watchdog.lock);
    *(DWORD *)parameter = error;
    return FALSE;
  }
  /* The thread is never joined, so nothing needs its handle. */
  CloseHandle(thread);
  return TRUE;
}

/* Register the calling thread, for the call it is about to make, with a
 * deadline NN_HELD_NODE_WAIT_SECONDS from now.  Returns 0 once the call
 * is registered, for the caller to deregister with held_wait_end, and the
 * Win32 error of the step that failed otherwise, with *FAILED naming it:
 * the call is then not made, since it could not be bounded.  The watchdog
 * is woken only where it sleeps with no deadline: where it sleeps until
 * one, that deadline is no later than this call's, since every deadline is
 * the time of a registration or of a retry plus a wait no longer than this
 * call's. */
static unsigned long held_wait_begin(struct held_wait *wait,
                                     const char **failed) {
  DWORD error = ERROR_SUCCESS;
  int wakes;

  if (!InitOnceExecuteOnce(&watchdog.started, start_watchdog, &error, NULL)) {
    *failed = "starting the thread that bounds the calls that wait";
    return error != ERROR_SUCCESS ? error : ERROR_GEN_FAILURE;
  }
  /* CancelSynchronousIo asks for THREAD_TERMINATE on the handle it is
   * given, and the pseudo handle GetCurrentThread answers is no handle
   * another thread can use. */
  if (!DuplicateHandle(GetCurrentProcess(), GetCurrentThread(),
                       GetCurrentProcess(), &wait->thread, THREAD_TERMINATE,
                       FALSE, 0)) {
    *failed = "DuplicateHandle";
    return GetLastError();
  }
  wait->cancelled = 0;
  EnterCriticalSection(&watchdog.lock);
  wait->deadline = held_clock() + HELD_NODE_WAIT_UNITS;
  wait->next = watchdog.waits;
  watchdog.waits = wait;
  wakes = watchdog.idle;
  watchdog.idle = 0;
  LeaveCriticalSection(&watchdog.lock);
  if (wakes) {
    /* The event is the watchdog's own and valid for the life of the
     * process, so a SetEvent that fails is a defect and stops the process
     * as a failed wait of the watchdog does: the call that registered
     * would otherwise be one nothing will cancel. */
    BOOL signalled = SetEvent(watchdog.wake);

    NN_ASSERT(signalled, "the watchdog's event could not be set");
  }
  return ERROR_SUCCESS;
}

/* The status an open that completes in spite of an oplock it would break
 * answers (FILE_COMPLETE_IF_OPLOCKED), a success; the DDK headers name it. */
#define NN_STATUS_OPLOCK_BREAK_IN_PROGRESS ((NTSTATUS)0x00000108L)

/* A drive's root as a path the system takes literally: the \\?\ prefix,
 * then the letter, a colon, a backslash and the end. */
#define WALK_ROOT_PREFIX L"\\\\?\\"
#define WALK_ROOT_PREFIX_CHARS 4
#define WALK_DRIVE_CHARS 4
#define WALK_ROOT_CHARS (WALK_ROOT_PREFIX_CHARS + WALK_DRIVE_CHARS)

/* The flags the root of a drive is opened with: for backup intent, as every
 * node is, and itself, never what it links to. */
#define WALK_ROOT_FLAGS                                                        \
  (FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT)

/* Whether the character is the letter of a drive. */
static int is_drive_letter(wchar_t letter) {
  return (letter >= L'A' && letter <= L'Z') ||
         (letter >= L'a' && letter <= L'z');
}

unsigned long nn_walk_root(wchar_t letter, void **node, const char **failed) {
  wchar_t root[WALK_ROOT_CHARS];
  wchar_t drive[WALK_DRIVE_CHARS];
  HANDLE opened;

  *node = NULL;
  *failed = NULL;
  if (!is_drive_letter(letter)) {
    *failed = "the drive letter";
    return ERROR_INVALID_DRIVE;
  }
  drive[0] = letter;
  drive[1] = L':';
  drive[2] = L'\\';
  drive[3] = L'\0';
  /* A drive the system does not report as fixed, a network, removable,
   * optical or RAM drive or one that is not there, is not opened.  The
   * report is a query of the drive letter and not a proof that the disk is
   * this machine's own: a USB disk, a virtual disk or a substituted folder
   * reports fixed too, and what is trusted of each part is what its owner and
   * access list say. */
  if (GetDriveTypeW(drive) != DRIVE_FIXED) {
    *failed = "GetDriveTypeW";
    return ERROR_INVALID_DRIVE;
  }
  wcscpy(root, WALK_ROOT_PREFIX);
  wcscat(root, drive);
  /* The drive letter is resolved by the object manager through the device
   * map of the account that opens it, so a link there, which only that
   * account and administrators can make (the service's own virtual account,
   * or for a daemon run in a console the user, whom the checks trust), leads
   * the walk elsewhere.  Everything below the root is opened by one name
   * relative to the handle before it, and is never resolved through a path.
   * The two rights asked take no part in sharing, so the share mode given
   * keeps nothing from any other opener. */
  opened = CreateFileW(root, READ_CONTROL | FILE_READ_ATTRIBUTES, NODE_SHARE,
                       NULL, OPEN_EXISTING, WALK_ROOT_FLAGS, NULL);
  if (opened == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  *node = opened;
  return ERROR_SUCCESS;
}

unsigned long nn_walk_entry(void *parent, const wchar_t *name, int read_data,
                            void **node, const char **failed) {
  nn_nt_create_file create_file =
      (nn_nt_create_file)ntdll_export("NtCreateFile");
  size_t chars = wcslen(name);
  ACCESS_MASK access = READ_CONTROL | FILE_READ_ATTRIBUTES;
  ULONG options = FILE_OPEN_REPARSE_POINT;
  UNICODE_STRING entry;
  OBJECT_ATTRIBUTES attributes;
  IO_STATUS_BLOCK iosb;
  HANDLE opened = NULL;
  NTSTATUS status;

  *node = NULL;
  *failed = NULL;
  if (create_file == NULL) {
    *failed = "NtCreateFile";
    return ERROR_PROC_NOT_FOUND;
  }
  if (!is_entry_name(name, chars)) {
    *failed = "the entry's name";
    return ERROR_INVALID_NAME;
  }
  if (read_data) {
    /* The file is read through the handle, in order, which it needs
     * SYNCHRONIZE for.  An oplock on the file that this open would break
     * ends the open at once, and is reported as the file being held open,
     * so that its holder cannot keep the service waiting. */
    access |= FILE_READ_DATA | SYNCHRONIZE;
    options |= FILE_SYNCHRONOUS_IO_NONALERT | FILE_COMPLETE_IF_OPLOCKED;
  }
  entry.Buffer = (PWSTR)name;
  entry.Length = (USHORT)(chars * sizeof(WCHAR));
  entry.MaximumLength = entry.Length;
  memset(&attributes, 0, sizeof attributes);
  attributes.Length = sizeof attributes;
  attributes.RootDirectory = parent;
  attributes.ObjectName = &entry;
  attributes.Attributes = OBJ_CASE_INSENSITIVE;
  memset(&iosb, 0, sizeof iosb);
  /* The name is one entry of the directory the handle is open to, and a link
   * is opened as the link itself (FILE_OPEN_REPARSE_POINT), so nothing is
   * resolved through one; its attributes say that it is one. */
  status = create_file(&opened, access, &attributes, &iosb, NULL,
                       FILE_ATTRIBUTE_NORMAL, NODE_SHARE, FILE_OPEN,
                       options, NULL, 0);
  if (status == NN_STATUS_OPLOCK_BREAK_IN_PROGRESS) {
    CloseHandle(opened);
    *failed = "NtCreateFile";
    return ERROR_SHARING_VIOLATION;
  }
  if (status < 0) {
    *failed = "NtCreateFile";
    return dos_error(status);
  }
  *node = opened;
  return ERROR_SUCCESS;
}

/* Deregister a call registered by held_wait_begin and release its thread
 * handle.  Answers whether the watchdog cancelled the call.  The error of
 * the call itself is read before this, which may change it. */
static int held_wait_end(struct held_wait *wait) {
  struct held_wait **link;
  int cancelled;

  EnterCriticalSection(&watchdog.lock);
  for (link = &watchdog.waits; *link != NULL; link = &(*link)->next) {
    if (*link == wait) {
      *link = wait->next;
      break;
    }
  }
  cancelled = wait->cancelled;
  LeaveCriticalSection(&watchdog.lock);
  /* Nothing in the watchdog can reach the handle now: it is read only under
   * the lock, from the list the call has left. */
  CloseHandle(wait->thread);
  wait->thread = NULL;
  return cancelled;
}

/* The error a bounded call answers: the one the system gave it, or
 * NN_NODE_HELD where it failed and the watchdog had cancelled it. */
static unsigned long held_error(int cancelled, unsigned long error) {
  return cancelled && error != ERROR_SUCCESS ? NN_NODE_HELD : error;
}

/* SetFileInformationByHandle, bounded: the status of the node's deletion
 * and the like, which can wait on the holder of an oplock.  CALL names it in
 * a failure. */
static unsigned long
set_information_held(void *node, FILE_INFO_BY_HANDLE_CLASS information_class,
                     void *information, DWORD size, const char *call,
                     const char **failed) {
  struct held_wait wait;
  unsigned long error = held_wait_begin(&wait, failed);
  BOOL done;

  if (error != ERROR_SUCCESS) {
    return error;
  }
  done = SetFileInformationByHandle(node, information_class, information, size);
  error = done ? ERROR_SUCCESS : GetLastError();
  error = held_error(held_wait_end(&wait), error);
  if (error != ERROR_SUCCESS) {
    *failed = call;
  }
  return error;
}

/* SetKernelObjectSecurity, bounded: it can wait for the holder of an oplock
 * on the node, as a deletion can. */
static unsigned long set_security_held(void *node,
                                       SECURITY_INFORMATION information,
                                       void *descriptor, const char **failed) {
  struct held_wait wait;
  unsigned long error = held_wait_begin(&wait, failed);
  BOOL done;

  if (error != ERROR_SUCCESS) {
    return error;
  }
  done = SetKernelObjectSecurity(node, information, descriptor);
  error = done ? ERROR_SUCCESS : GetLastError();
  error = held_error(held_wait_end(&wait), error);
  if (error != ERROR_SUCCESS) {
    *failed = "SetKernelObjectSecurity";
  }
  return error;
}

/* The flags of a rename that replaces: an entry of the new name is replaced,
 * and one that is read-only is too, which needs the right to write its
 * attributes, and with POSIX semantics, so that the replaced name goes at
 * once where another process that holds that file open shares delete access
 * (a holder that does not refuses the rename).  The values are those of the
 * FILE_RENAME_* flags of the Windows SDK's ntifs.h, fixed ABI, which MinGW's
 * headers lack. */
#define NN_FILE_RENAME_REPLACE_IF_EXISTS 0x00000001UL
#define NN_FILE_RENAME_POSIX_SEMANTICS 0x00000002UL
#define NN_FILE_RENAME_IGNORE_READONLY_ATTRIBUTE 0x00000040UL

/* The argument NtSetInformationFile takes to rename or to link: the layout
 * of FILE_RENAME_INFORMATION_EX, whose flags are the first field, and of
 * FILE_RENAME_INFORMATION and FILE_LINK_INFORMATION, whose first field is
 * the one byte that says whether an entry of the name is replaced, so that
 * the same flags value of 1 asks for that and 0 refuses a name that is
 * taken.  MinGW's headers have none of them.  The name is taken relative to
 * root_directory. */
typedef struct nn_file_rename_information {
  ULONG flags;
  HANDLE root_directory;
  ULONG file_name_length;
  WCHAR file_name[1];
} nn_file_rename_information;

/* Give the file the node is the entry NAME of DIRECTORY, by a rename or by
 * a new link as the information class says, with the flags given, which
 * CALL names in a failure. */
static unsigned long name_with(void *node, void *directory,
                                 const wchar_t *name, ULONG flags,
                                 ULONG information_class, const char *call,
                                 const char **failed) {
  nn_nt_set_information_file set_information_file =
      (nn_nt_set_information_file)ntdll_export("NtSetInformationFile");
  size_t chars = wcslen(name);
  /* The structure holds the first character of the name, so the buffer is
   * its size and the bytes of the name, which is one character more than
   * the name needs. */
  size_t bytes = sizeof(nn_file_rename_information) + chars * sizeof(WCHAR);
  nn_file_rename_information *information;
  struct held_wait wait;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;
  unsigned long error;
  int held;

  *failed = NULL;
  if (set_information_file == NULL) {
    *failed = "NtSetInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  if (!is_entry_name(name, chars)) {
    *failed = "the entry's name";
    return ERROR_INVALID_NAME;
  }
  information = LocalAlloc(LMEM_FIXED | LMEM_ZEROINIT, bytes);
  if (information == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  information->flags = flags;
  information->root_directory = directory;
  information->file_name_length = (ULONG)(chars * sizeof(WCHAR));
  wmemcpy(information->file_name, name, chars);
  error = held_wait_begin(&wait, failed);
  if (error != ERROR_SUCCESS) {
    LocalFree(information);
    return error;
  }
  memset(&iosb, 0, sizeof iosb);
  status = set_information_file(node, &iosb, information, (ULONG)bytes,
                                 information_class);
  held = held_wait_end(&wait);
  LocalFree(information);
  if (status < 0) {
    *failed = call;
    return held_error(held, dos_error(status));
  }
  return ERROR_SUCCESS;
}

unsigned long nn_node_rename(void *node, void *directory, const wchar_t *name,
                             const char **failed) {
  return name_with(node, directory, name,
                   NN_FILE_RENAME_REPLACE_IF_EXISTS |
                       NN_FILE_RENAME_POSIX_SEMANTICS |
                       NN_FILE_RENAME_IGNORE_READONLY_ATTRIBUTE,
                   NN_FILE_RENAME_INFORMATION_EX,
                   "NtSetInformationFile(FileRenameInformationEx)", failed);
}

unsigned long nn_node_rename_plain(void *node, void *directory,
                                   const wchar_t *name, const char **failed) {
  return name_with(node, directory, name, NN_FILE_RENAME_REPLACE_IF_EXISTS,
                   NN_FILE_RENAME_INFORMATION,
                   "NtSetInformationFile(FileRenameInformation)", failed);
}

unsigned long nn_node_rename_new(void *node, void *directory,
                                 const wchar_t *name, const char **failed) {
  return name_with(node, directory, name, 0, NN_FILE_RENAME_INFORMATION,
                   "NtSetInformationFile(FileRenameInformation)", failed);
}

unsigned long nn_node_link(void *node, void *directory, const wchar_t *name,
                           const char **failed) {
  return name_with(node, directory, name, 0, NN_FILE_LINK_INFORMATION,
                   "NtSetInformationFile(FileLinkInformation)", failed);
}

/* The class of SetFileInformationByHandle that takes a
 * FILE_DISPOSITION_INFO_EX, which asks for a deletion with flags, and the
 * flags of its Flags field: MinGW's headers define them only for a
 * _WIN32_WINNT that names Windows 10, and this file names Vista.  The
 * values are those of the Windows SDK's winbase.h, fixed ABI. */
enum { NN_FILE_DISPOSITION_INFO_EX_CLASS = 21 };
#define NN_FILE_DISPOSITION_FLAG_DELETE 0x00000001UL
#define NN_FILE_DISPOSITION_FLAG_POSIX_SEMANTICS 0x00000002UL
#define NN_FILE_DISPOSITION_FLAG_IGNORE_READONLY_ATTRIBUTE 0x00000010UL

typedef struct nn_file_disposition_info_ex {
  DWORD flags;
} nn_file_disposition_info_ex;

unsigned long nn_node_delete(void *node, const char **failed) {
  nn_file_disposition_info_ex disposition;

  *failed = NULL;
  disposition.flags = NN_FILE_DISPOSITION_FLAG_DELETE |
                      NN_FILE_DISPOSITION_FLAG_POSIX_SEMANTICS |
                      NN_FILE_DISPOSITION_FLAG_IGNORE_READONLY_ATTRIBUTE;
  return set_information_held(
      node, (FILE_INFO_BY_HANDLE_CLASS)NN_FILE_DISPOSITION_INFO_EX_CLASS,
      &disposition, sizeof disposition,
      "SetFileInformationByHandle(FileDispositionInfoEx)", failed);
}

unsigned long nn_node_delete_plain(void *node, const char **failed) {
  BY_HANDLE_FILE_INFORMATION information;
  FILE_DISPOSITION_INFO disposition;
  unsigned long error;
  int cleared = 0;

  *failed = NULL;
  if (!GetFileInformationByHandle(node, &information)) {
    *failed = "GetFileInformationByHandle";
    return GetLastError();
  }
  /* A read-only node is refused the plain deletion, so the attribute is
   * cleared first, through the handle, on a node that has it. */
  if ((information.dwFileAttributes & FILE_ATTRIBUTE_READONLY) != 0) {
    error = nn_node_set_read_only(node, 0, failed);
    if (error != ERROR_SUCCESS) {
      return error;
    }
    cleared = 1;
  }
  disposition.DeleteFile = TRUE;
  error = set_information_held(
      node, FileDispositionInfo, &disposition, sizeof disposition,
      "SetFileInformationByHandle(FileDispositionInfo)", failed);
  if (error != ERROR_SUCCESS && cleared) {
    const char *ignored = NULL;

    /* A node that stays is left as it was found: the attribute is put back,
     * and a failure to do that is not what the caller is told. */
    (void)nn_node_set_read_only(node, 1, &ignored);
  }
  return error;
}

/* The most bytes one ReadFile or WriteFile is asked for: each takes a
 * 32-bit count. */
#define NODE_IO_CHUNK_BYTES (1UL << 20)

/* The attributes a call can set on a node, whether it is a file or a
 * directory: the others (directory, reparse point, compression and the
 * like) describe what the node is and are refused to a call that sets them. */
#define NODE_SETTABLE_ATTRIBUTES                                               \
  (FILE_ATTRIBUTE_READONLY | FILE_ATTRIBUTE_HIDDEN | FILE_ATTRIBUTE_SYSTEM |   \
   FILE_ATTRIBUTE_ARCHIVE | FILE_ATTRIBUTE_TEMPORARY |                         \
   FILE_ATTRIBUTE_OFFLINE | FILE_ATTRIBUTE_NOT_CONTENT_INDEXED)

unsigned long nn_node_reopen(void *node, unsigned long access,
                             void **reopened, const char **failed) {
  /* An empty name relative to a node's handle names that node: this is the
   * open ReOpenFile makes, made through open_object so that it completes
   * on an oplock as every other open does, which ReOpenFile does not ask
   * for. */
  UNICODE_STRING itself;
  HANDLE again = NULL;
  unsigned long error;

  *reopened = NULL;
  *failed = NULL;
  itself.Buffer = L"";
  itself.Length = 0;
  itself.MaximumLength = 0;
  error = open_object(node, &itself, 0, (ACCESS_MASK)access | SYNCHRONIZE,
                      NULL, FILE_OPEN, NODE_OPEN_OPTIONS, &again, failed);
  if (error == ERROR_SUCCESS) {
    *reopened = again;
  }
  return error;
}

unsigned long nn_node_size(void *node, unsigned long long *size,
                           const char **failed) {
  LARGE_INTEGER bytes;

  *size = 0;
  *failed = NULL;
  if (!GetFileSizeEx(node, &bytes)) {
    *failed = "GetFileSizeEx";
    return GetLastError();
  }
  if (bytes.QuadPart < 0) {
    *failed = "GetFileSizeEx";
    return ERROR_INVALID_DATA;
  }
  *size = (unsigned long long)bytes.QuadPart;
  return ERROR_SUCCESS;
}

unsigned long nn_node_read_into(void *node, void *buffer,
                                unsigned long long length,
                                unsigned long long *got, const char **failed) {
  unsigned char *into = buffer;
  unsigned long long done = 0;
  LARGE_INTEGER start;

  *got = 0;
  *failed = NULL;
  /* A handle keeps a file position, which another call through it may have
   * moved, so a read says where it starts. */
  start.QuadPart = 0;
  if (!SetFilePointerEx(node, start, NULL, FILE_BEGIN)) {
    *failed = "SetFilePointerEx";
    return GetLastError();
  }
  while (done < length) {
    unsigned long long left = length - done;
    DWORD want = left > NODE_IO_CHUNK_BYTES ? NODE_IO_CHUNK_BYTES : (DWORD)left;
    DWORD read_now = 0;
    struct held_wait wait;
    unsigned long error = held_wait_begin(&wait, failed);
    BOOL done_now;

    if (error != ERROR_SUCCESS) {
      return error;
    }
    done_now = ReadFile(node, into + (size_t)done, want, &read_now, NULL);
    error = done_now ? ERROR_SUCCESS : GetLastError();
    error = held_error(held_wait_end(&wait), error);
    if (error != ERROR_SUCCESS) {
      *failed = "ReadFile";
      return error;
    }
    if (read_now == 0) {
      break;
    }
    done += read_now;
  }
  *got = done;
  return ERROR_SUCCESS;
}

/* SetEndOfFile at the position of the handle, bounded: it can wait for the
 * holder of an oplock as a write can. */
static unsigned long set_end_of_file_held(void *node, const char **failed) {
  struct held_wait wait;
  unsigned long error = held_wait_begin(&wait, failed);
  BOOL done;

  if (error != ERROR_SUCCESS) {
    return error;
  }
  done = SetEndOfFile(node);
  error = done ? ERROR_SUCCESS : GetLastError();
  error = held_error(held_wait_end(&wait), error);
  if (error != ERROR_SUCCESS) {
    *failed = "SetEndOfFile";
  }
  return error;
}

unsigned long nn_node_write(void *node, const void *bytes,
                            unsigned long long length, const char **failed) {
  const unsigned char *from = bytes;
  unsigned long long done = 0;
  LARGE_INTEGER start;

  *failed = NULL;
  start.QuadPart = 0;
  if (!SetFilePointerEx(node, start, NULL, FILE_BEGIN)) {
    *failed = "SetFilePointerEx";
    return GetLastError();
  }
  while (done < length) {
    unsigned long long left = length - done;
    DWORD want = left > NODE_IO_CHUNK_BYTES ? NODE_IO_CHUNK_BYTES : (DWORD)left;
    DWORD written = 0;
    struct held_wait wait;
    unsigned long error = held_wait_begin(&wait, failed);
    BOOL done_now;

    if (error != ERROR_SUCCESS) {
      return error;
    }
    done_now = WriteFile(node, from + (size_t)done, want, &written, NULL);
    error = done_now ? ERROR_SUCCESS : GetLastError();
    error = held_error(held_wait_end(&wait), error);
    if (error != ERROR_SUCCESS) {
      *failed = "WriteFile";
      return error;
    }
    /* A write that succeeds and takes nothing would repeat for ever. */
    if (written == 0) {
      *failed = "WriteFile";
      return ERROR_WRITE_FAULT;
    }
    done += written;
  }
  /* The file ends where the write did, so a shorter content than the file
   * had leaves none of the old tail. */
  return set_end_of_file_held(node, failed);
}

/* Write the LENGTH bytes at FROM at the position of the handle, a chunk at a
 * time, each bounded. */
static unsigned long write_chunks(void *node, const unsigned char *from,
                                  DWORD length, const char **failed) {
  DWORD done = 0;

  while (done < length) {
    DWORD written = 0;
    struct held_wait wait;
    unsigned long error = held_wait_begin(&wait, failed);
    BOOL done_now;

    if (error != ERROR_SUCCESS) {
      return error;
    }
    done_now = WriteFile(node, from + done, length - done, &written, NULL);
    error = done_now ? ERROR_SUCCESS : GetLastError();
    error = held_error(held_wait_end(&wait), error);
    if (error != ERROR_SUCCESS) {
      *failed = "WriteFile";
      return error;
    }
    /* A write that succeeds and takes nothing would repeat for ever. */
    if (written == 0) {
      *failed = "WriteFile";
      return ERROR_WRITE_FAULT;
    }
    done += written;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_node_copy_data(void *source, void *destination,
                                const char **failed) {
  unsigned char *chunk;
  LARGE_INTEGER start;
  unsigned long error = ERROR_SUCCESS;
  int more = 1;

  *failed = NULL;
  start.QuadPart = 0;
  if (!SetFilePointerEx(source, start, NULL, FILE_BEGIN)) {
    *failed = "SetFilePointerEx";
    return GetLastError();
  }
  if (!SetFilePointerEx(destination, start, NULL, FILE_BEGIN)) {
    *failed = "SetFilePointerEx";
    return GetLastError();
  }
  chunk = LocalAlloc(LMEM_FIXED, NODE_IO_CHUNK_BYTES);
  if (chunk == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  while (more && error == ERROR_SUCCESS) {
    DWORD read_now = 0;
    struct held_wait wait;
    BOOL done_now;

    error = held_wait_begin(&wait, failed);
    if (error != ERROR_SUCCESS) {
      break;
    }
    done_now = ReadFile(source, chunk, NODE_IO_CHUNK_BYTES, &read_now, NULL);
    error = done_now ? ERROR_SUCCESS : GetLastError();
    error = held_error(held_wait_end(&wait), error);
    if (error != ERROR_SUCCESS) {
      *failed = "ReadFile";
      break;
    }
    more = read_now != 0;
    if (more) {
      error = write_chunks(destination, chunk, read_now, failed);
    }
  }
  LocalFree(chunk);
  return error;
}

unsigned long nn_node_set_read_only(void *node, int read_only,
                                    const char **failed) {
  BY_HANDLE_FILE_INFORMATION information;
  FILE_BASIC_INFO basic;
  DWORD attributes;

  *failed = NULL;
  if (!GetFileInformationByHandle(node, &information)) {
    *failed = "GetFileInformationByHandle";
    return GetLastError();
  }
  attributes = information.dwFileAttributes & NODE_SETTABLE_ATTRIBUTES;
  if (read_only) {
    attributes |= FILE_ATTRIBUTE_READONLY;
  } else {
    attributes &= ~(DWORD)FILE_ATTRIBUTE_READONLY;
  }
  /* A set of none is FILE_ATTRIBUTE_NORMAL, and a zero would leave the
   * attributes as they are. */
  if (attributes == 0) {
    attributes = FILE_ATTRIBUTE_NORMAL;
  }
  /* The times, left zero, are not changed. */
  memset(&basic, 0, sizeof basic);
  basic.FileAttributes = attributes;
  if (!SetFileInformationByHandle(node, FileBasicInfo, &basic, sizeof basic)) {
    *failed = "SetFileInformationByHandle(FileBasicInfo)";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_node_set_write_time(void *node, unsigned long long ticks,
                                     const char **failed) {
  FILE_BASIC_INFO basic;

  *failed = NULL;
  if (ticks > (unsigned long long)INT64_MAX) {
    *failed = "the modification time";
    return ERROR_INVALID_PARAMETER;
  }
  /* The attributes and the other times, left zero, are not changed. */
  memset(&basic, 0, sizeof basic);
  basic.LastWriteTime.QuadPart = (LONGLONG)ticks;
  if (!SetFileInformationByHandle(node, FileBasicInfo, &basic, sizeof basic)) {
    *failed = "SetFileInformationByHandle(FileBasicInfo)";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* The answer to FileIdInfo, laid out as FILE_ID_INFO of the Windows SDK's
 * winbase.h, whose FILE_ID_128 of winnt.h is the 16 bytes: MinGW's headers
 * give both for newer Windows versions only. */
typedef struct nn_file_id_info {
  ULONGLONG volume_serial_number;
  BYTE file_id[16];
} nn_file_id_info;

unsigned long nn_node_identity(void *node, unsigned long long *volume,
                               unsigned long long *id_low,
                               unsigned long long *id_high,
                               const char **failed) {
  nn_file_id_info information;

  *volume = 0;
  *id_low = 0;
  *id_high = 0;
  *failed = NULL;
  memset(&information, 0, sizeof information);
  if (!GetFileInformationByHandleEx(node, (FILE_INFO_BY_HANDLE_CLASS)NN_FILE_ID_INFO,
                                    &information, sizeof information)) {
    *failed = "GetFileInformationByHandleEx(FileIdInfo)";
    return GetLastError();
  }
  /* The halves are only ever compared, so the byte order they are read in
   * does not matter. */
  memcpy(id_low, information.file_id, sizeof *id_low);
  memcpy(id_high, information.file_id + sizeof *id_low, sizeof *id_high);
  *volume = information.volume_serial_number;
  return ERROR_SUCCESS;
}

unsigned long nn_node_info(void *node, unsigned long *attributes,
                           unsigned long *links, unsigned long long *id,
                           const char **failed) {
  BY_HANDLE_FILE_INFORMATION information;

  *attributes = 0;
  *links = 0;
  *id = 0;
  *failed = NULL;
  if (!GetFileInformationByHandle(node, &information)) {
    *failed = "GetFileInformationByHandle";
    return GetLastError();
  }
  *attributes = information.dwFileAttributes;
  *links = information.nNumberOfLinks;
  *id = ((unsigned long long)information.nFileIndexHigh << 32) |
        information.nFileIndexLow;
  return ERROR_SUCCESS;
}

unsigned long nn_node_is_link(void *node, int *link, const char **failed) {
  FILE_ATTRIBUTE_TAG_INFO tag;

  *link = 0;
  *failed = NULL;
  if (!GetFileInformationByHandleEx(node, FileAttributeTagInfo, &tag,
                                    sizeof tag)) {
    *failed = "GetFileInformationByHandleEx";
    return GetLastError();
  }
  *link = (tag.FileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0 &&
          IsReparseTagNameSurrogate(tag.ReparseTag);
  return ERROR_SUCCESS;
}

/* The layout of the reparse data of a symbolic link and of a junction, which
 * ntifs.h gives and the headers this builds with lack, as the system writes
 * it: a 32-bit tag, the 16-bit length of the data after the first eight
 * bytes, 16 reserved bits, and then the offset and the length in bytes of the
 * substitute name and of the printed name, 16 bits each, into the path
 * buffer that follows.  A symbolic link has 32 bits of flags between the
 * lengths and the path buffer, which a junction does not.  The values are
 * fixed ABI. */
#define REPARSE_TAG_OFFSET 0
#define REPARSE_DATA_LENGTH_OFFSET 4
#define REPARSE_HEADER_BYTES 8
#define REPARSE_SUBSTITUTE_OFFSET_OFFSET 8
#define REPARSE_SUBSTITUTE_LENGTH_OFFSET 10
#define SYMLINK_PATH_BUFFER_OFFSET 20
#define MOUNT_POINT_PATH_BUFFER_OFFSET 16

/* The prefix the system puts on the substitute name of an absolute target. */
#define REPARSE_NT_PREFIX L"\\??\\"
#define REPARSE_NT_PREFIX_CHARS 4

/* The substitute name in the USED bytes of reparse data at DATA, without the
 * prefix of an NT path, in a new buffer *TARGET of *CHARS characters and a
 * NUL, for LocalFree. */
static unsigned long link_target(const BYTE *data, size_t used,
                                 wchar_t **target, unsigned long *chars,
                                 const char **failed) {
  ULONG tag = 0;
  USHORT data_length = 0;
  USHORT name_offset = 0;
  USHORT name_length = 0;
  size_t path_offset;
  size_t whole;
  size_t available;
  size_t skip = 0;
  size_t name_chars;
  const BYTE *name;
  wchar_t *copied;

  *failed = "FSCTL_GET_REPARSE_POINT";
  if (used < REPARSE_HEADER_BYTES) {
    return ERROR_INVALID_REPARSE_DATA;
  }
  memcpy(&tag, data + REPARSE_TAG_OFFSET, sizeof tag);
  if (tag == IO_REPARSE_TAG_SYMLINK) {
    path_offset = SYMLINK_PATH_BUFFER_OFFSET;
  } else if (tag == IO_REPARSE_TAG_MOUNT_POINT) {
    path_offset = MOUNT_POINT_PATH_BUFFER_OFFSET;
  } else {
    return ERROR_REPARSE_TAG_INVALID;
  }
  memcpy(&data_length, data + REPARSE_DATA_LENGTH_OFFSET, sizeof data_length);
  whole = (size_t)data_length + REPARSE_HEADER_BYTES;
  if (whole > used || whole < path_offset) {
    return ERROR_INVALID_REPARSE_DATA;
  }
  memcpy(&name_offset, data + REPARSE_SUBSTITUTE_OFFSET_OFFSET,
         sizeof name_offset);
  memcpy(&name_length, data + REPARSE_SUBSTITUTE_LENGTH_OFFSET,
         sizeof name_length);
  available = whole - path_offset;
  if (name_length % sizeof(WCHAR) != 0 || name_offset > available ||
      name_length > available - name_offset) {
    return ERROR_INVALID_REPARSE_DATA;
  }
  name = data + path_offset + name_offset;
  name_chars = name_length / sizeof(WCHAR);
  if (name_chars >= REPARSE_NT_PREFIX_CHARS &&
      memcmp(name, REPARSE_NT_PREFIX,
             REPARSE_NT_PREFIX_CHARS * sizeof(WCHAR)) == 0) {
    skip = REPARSE_NT_PREFIX_CHARS;
  }
  copied = LocalAlloc(LMEM_FIXED, (name_chars - skip + 1) * sizeof(WCHAR));
  if (copied == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  memcpy(copied, name + skip * sizeof(WCHAR),
         (name_chars - skip) * sizeof(WCHAR));
  copied[name_chars - skip] = L'\0';
  *target = copied;
  *chars = (unsigned long)(name_chars - skip);
  *failed = NULL;
  return ERROR_SUCCESS;
}

unsigned long nn_node_reparse_target(void *node, wchar_t **target,
                                     unsigned long *chars,
                                     const char **failed) {
  BYTE *buffer;
  DWORD returned = 0;
  unsigned long error;

  *target = NULL;
  *chars = 0;
  *failed = NULL;
  buffer = LocalAlloc(LMEM_FIXED, MAXIMUM_REPARSE_DATA_BUFFER_SIZE);
  if (buffer == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (!DeviceIoControl(node, FSCTL_GET_REPARSE_POINT, NULL, 0, buffer,
                       MAXIMUM_REPARSE_DATA_BUFFER_SIZE, &returned, NULL)) {
    error = GetLastError();
    *failed = "DeviceIoControl(FSCTL_GET_REPARSE_POINT)";
    LocalFree(buffer);
    return error;
  }
  error = link_target(buffer, returned, target, chars, failed);
  LocalFree(buffer);
  return error;
}

/* The most characters a volume's name and its terminator take, as the
 * documentation of GetVolumeNameForVolumeMountPointW gives them. */
#define NN_VOLUME_NAME_CHARS 50

unsigned long nn_mount_point_volume(const wchar_t *folder, wchar_t **volume,
                                    const char **failed) {
  wchar_t *name;

  *volume = NULL;
  *failed = NULL;
  name = LocalAlloc(LMEM_FIXED, NN_VOLUME_NAME_CHARS * sizeof(wchar_t));
  if (name == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  if (!GetVolumeNameForVolumeMountPointW(folder, name, NN_VOLUME_NAME_CHARS)) {
    DWORD error = GetLastError();

    LocalFree(name);
    *failed = "GetVolumeNameForVolumeMountPointW";
    return error;
  }
  *volume = name;
  return ERROR_SUCCESS;
}

/* Whether the NTSTATUS says the buffer was too small for the answer. */
static int buffer_too_small(NTSTATUS status) {
  return status == NN_STATUS_BUFFER_OVERFLOW ||
         status == NN_STATUS_INFO_LENGTH_MISMATCH ||
         status == NN_STATUS_BUFFER_TOO_SMALL;
}

/* Ask for the node's information of the class given in a buffer of SIZE
 * bytes, in *BUFFER for the caller to release with LocalFree, doubling SIZE
 * and asking again until the answer fits.  *USED is the bytes of the
 * answer.  A status other than one that says the buffer is too small is
 * left in *STATUS with the error that stands for it as the result. */
static unsigned long query_information(void *node,
                                       nn_nt_query_information_file query,
                                       ULONG information_class, BYTE **buffer,
                                       size_t *used, NTSTATUS *status,
                                       const char **failed) {
  size_t size = LINKS_INITIAL_BYTES;

  *buffer = NULL;
  *used = 0;
  *status = 0;
  while (1) {
    IO_STATUS_BLOCK iosb;

    *buffer = LocalAlloc(LMEM_FIXED, size);
    if (*buffer == NULL) {
      *failed = "LocalAlloc";
      return GetLastError();
    }
    memset(&iosb, 0, sizeof iosb);
    *status = query(node, &iosb, *buffer, (ULONG)size, information_class);
    if (*status >= 0) {
      *used = (size_t)iosb.Information;
      return ERROR_SUCCESS;
    }
    LocalFree(*buffer);
    *buffer = NULL;
    if (!buffer_too_small(*status)) {
      *failed = "NtQueryInformationFile";
      return dos_error(*status);
    }
    if (size >= LINKS_MAXIMUM_BYTES) {
      *failed = "NtQueryInformationFile";
      return ERROR_INSUFFICIENT_BUFFER;
    }
    size *= 2;
  }
}

unsigned long nn_node_link_parents(void *node, unsigned long long **parents,
                                   unsigned long *count,
                                   const char **failed) {
  nn_nt_query_information_file query =
      (nn_nt_query_information_file)ntdll_export("NtQueryInformationFile");
  BYTE *buffer = NULL;
  size_t used = 0;
  NTSTATUS status = 0;
  size_t offset = LINKS_FIRST_ENTRY_OFFSET;
  ULONG entries = 0;
  ULONG next = 0;
  ULONG at;
  unsigned long long *ids;
  unsigned long error;

  *parents = NULL;
  *count = 0;
  *failed = NULL;
  if (query == NULL) {
    *failed = "NtQueryInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  error = query_information(node, query, NN_FILE_HARD_LINK_INFORMATION, &buffer,
                            &used, &status, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (used < LINKS_FIRST_ENTRY_OFFSET) {
    LocalFree(buffer);
    *failed = "NtQueryInformationFile";
    return ERROR_INVALID_DATA;
  }
  memcpy(&entries, buffer + LINKS_ENTRY_COUNT_OFFSET, sizeof entries);
  ids = LocalAlloc(LMEM_FIXED, (entries == 0 ? 1 : entries) * sizeof *ids);
  if (ids == NULL) {
    *failed = "LocalAlloc";
    error = GetLastError();
    LocalFree(buffer);
    return error;
  }
  for (at = 0; at < entries; at++) {
    if (offset + LINK_MINIMUM_BYTES > used) {
      LocalFree(ids);
      LocalFree(buffer);
      *failed = "NtQueryInformationFile";
      return ERROR_INVALID_DATA;
    }
    memcpy(&ids[at], buffer + offset + LINK_PARENT_OFFSET, sizeof ids[at]);
    memcpy(&next, buffer + offset + LINK_NEXT_OFFSET, sizeof next);
    if (next == 0 && at + 1 < entries) {
      LocalFree(ids);
      LocalFree(buffer);
      *failed = "NtQueryInformationFile";
      return ERROR_INVALID_DATA;
    }
    offset += next;
  }
  LocalFree(buffer);
  *parents = ids;
  *count = entries;
  return ERROR_SUCCESS;
}

/* The information class of NtQueryVolumeInformationFile that says what
 * kind of device a volume is on (FileFsDeviceInformation), and its answer's
 * layout and the characteristic that marks a remote file system: a
 * network share, whose file system name is that of the server's, an NTFS
 * one among them.  The values are those of the Windows SDK's ntifs.h and
 * wdm.h, fixed ABI. */
enum { NN_FILE_FS_DEVICE_INFORMATION = 4 };
#define NN_FILE_REMOTE_DEVICE 0x00000010UL

typedef struct nn_file_fs_device_information {
  ULONG device_type;
  ULONG characteristics;
} nn_file_fs_device_information;

typedef NTSTATUS(NTAPI *nn_nt_query_volume_information_file)(HANDLE,
                                                             PIO_STATUS_BLOCK,
                                                             PVOID, ULONG,
                                                             ULONG);

/* Whether the volume the node is on is a remote one, to *remote. */
static unsigned long volume_is_remote(void *node, int *remote,
                                      const char **failed) {
  nn_nt_query_volume_information_file query =
      (nn_nt_query_volume_information_file)ntdll_export(
          "NtQueryVolumeInformationFile");
  nn_file_fs_device_information device;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;

  *remote = 0;
  if (query == NULL) {
    *failed = "NtQueryVolumeInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  memset(&iosb, 0, sizeof iosb);
  status = query(node, &iosb, &device, sizeof device,
                 NN_FILE_FS_DEVICE_INFORMATION);
  if (status < 0) {
    *failed = "NtQueryVolumeInformationFile";
    return dos_error(status);
  }
  *remote = (device.characteristics & NN_FILE_REMOTE_DEVICE) != 0;
  return ERROR_SUCCESS;
}

unsigned long nn_node_volume(void *node, int *kind, const char **failed) {
  /* A volume's file system name is at most MAX_PATH characters. */
  WCHAR name[MAX_PATH + 1];
  int remote = 0;
  unsigned long error;

  *kind = NN_VOLUME_OTHER;
  *failed = NULL;
  error = volume_is_remote(node, &remote, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (remote) {
    *kind = NN_VOLUME_REMOTE;
    return ERROR_SUCCESS;
  }
  if (!GetVolumeInformationByHandleW(node, NULL, 0, NULL, NULL, NULL, name,
                                     sizeof name / sizeof name[0])) {
    *failed = "GetVolumeInformationByHandleW";
    return GetLastError();
  }
  if (lstrcmpiW(name, L"NTFS") == 0) {
    *kind = NN_VOLUME_NTFS;
  } else if (lstrcmpiW(name, L"ReFS") == 0) {
    *kind = NN_VOLUME_REFS;
  }
  return ERROR_SUCCESS;
}

/* Whether a listed name is the directory's own or its parent's entry. */
static int dot_entry(const WCHAR *name, size_t chars) {
  return (chars == 1 && name[0] == L'.') ||
         (chars == 2 && name[0] == L'.' && name[1] == L'.');
}

/* Add the listed entry, given the length of its name in characters, to the
 * records at *RECORDS, which hold *USED of *CAPACITY bytes, growing them
 * when they are full. */
static unsigned long append_child(BYTE **records, size_t *used,
                                  size_t *capacity,
                                  const FILE_ID_BOTH_DIR_INFO *entry,
                                  size_t chars) {
  size_t size = CHILD_RECORD_HEADER_BYTES + chars * sizeof(WCHAR);
  BYTE *at;
  ULONGLONG id = (ULONGLONG)entry->FileId.QuadPart;
  DWORD attributes = entry->FileAttributes;
  DWORD length = (DWORD)chars;

  size = (size + CHILD_RECORD_ALIGN - 1) / CHILD_RECORD_ALIGN *
         CHILD_RECORD_ALIGN;
  if (*used + size > *capacity) {
    size_t grown = *capacity == 0 ? CHILD_LIST_BUFFER_BYTES : *capacity * 2;
    BYTE *bigger;

    while (grown < *used + size) {
      grown *= 2;
    }
    bigger = LocalAlloc(LMEM_FIXED, grown);
    if (bigger == NULL) {
      return GetLastError();
    }
    if (*records != NULL) {
      memcpy(bigger, *records, *used);
      LocalFree(*records);
    }
    *records = bigger;
    *capacity = grown;
  }
  at = *records + *used;
  memset(at, 0, size);
  memcpy(at, &id, sizeof id);
  memcpy(at + sizeof id, &attributes, sizeof attributes);
  memcpy(at + sizeof id + sizeof attributes, &length, sizeof length);
  memcpy(at + CHILD_RECORD_HEADER_BYTES, entry->FileName,
         chars * sizeof(WCHAR));
  *used += size;
  return ERROR_SUCCESS;
}

unsigned long nn_node_children(void *directory, void **list,
                               unsigned long *bytes, const char **failed) {
  BYTE *buffer;
  BYTE *records = NULL;
  size_t used = 0;
  size_t capacity = 0;
  FILE_INFO_BY_HANDLE_CLASS request = FileIdBothDirectoryRestartInfo;
  unsigned long error = ERROR_SUCCESS;
  int more = 1;

  *list = NULL;
  *bytes = 0;
  *failed = NULL;
  buffer = LocalAlloc(LMEM_FIXED, CHILD_LIST_BUFFER_BYTES);
  if (buffer == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  while (more && error == ERROR_SUCCESS) {
    const FILE_ID_BOTH_DIR_INFO *entry;
    int last = 0;

    if (!GetFileInformationByHandleEx(directory, request, buffer,
                                      CHILD_LIST_BUFFER_BYTES)) {
      error = GetLastError();
      more = 0;
      if (error == ERROR_NO_MORE_FILES) {
        error = ERROR_SUCCESS;
      } else {
        *failed = "GetFileInformationByHandleEx";
      }
      continue;
    }
    request = FileIdBothDirectoryInfo;
    entry = (const FILE_ID_BOTH_DIR_INFO *)buffer;
    while (!last && error == ERROR_SUCCESS) {
      size_t chars = entry->FileNameLength / sizeof(WCHAR);

      if (!dot_entry(entry->FileName, chars)) {
        error = append_child(&records, &used, &capacity, entry, chars);
        if (error != ERROR_SUCCESS) {
          *failed = "LocalAlloc";
        }
      }
      last = entry->NextEntryOffset == 0;
      if (!last) {
        entry = (const FILE_ID_BOTH_DIR_INFO *)((const BYTE *)entry +
                                                entry->NextEntryOffset);
      }
    }
  }
  LocalFree(buffer);
  if (error != ERROR_SUCCESS) {
    if (records != NULL) {
      LocalFree(records);
    }
    return error;
  }
  *list = records;
  *bytes = (unsigned long)used;
  return ERROR_SUCCESS;
}

unsigned long nn_node_security(void *node, void **descriptor,
                               unsigned long *length, const char **failed) {
  *descriptor = NULL;
  *length = 0;
  *failed = NULL;
  return read_owner_dacl(node, descriptor, length, failed);
}

/* Whether the descriptor, which the caller says is LENGTH bytes long, is a
 * self-relative security descriptor that holds together and fills those
 * bytes exactly, so that what is read from it lies inside them. */
static int is_whole_descriptor(void *descriptor, unsigned long length) {
  SECURITY_DESCRIPTOR_CONTROL control = 0;
  DWORD revision = 0;

  return length >= sizeof(SECURITY_DESCRIPTOR_RELATIVE) &&
         GetSecurityDescriptorControl(descriptor, &control, &revision) &&
         (control & SE_SELF_RELATIVE) != 0 &&
         IsValidSecurityDescriptor(descriptor) &&
         GetSecurityDescriptorLength(descriptor) == length;
}

/* The privilege that lets a process give a node any owner, and the one that
 * lets it read a node whatever its access list says. */
#define NN_RESTORE_PRIVILEGE L"SeRestorePrivilege"
#define NN_BACKUP_PRIVILEGE L"SeBackupPrivilege"

/* The call a privilege that cannot be put back is reported as failing at. */
#define NN_PUT_BACK_FAILED \
  "AdjustTokenPrivileges, putting back the token's privileges"

/* Enable the privilege NAME on the process token, and say in *PREVIOUS what
 * to put back: the privileges whose state this changed, none where the
 * privilege was held enabled or is not held.  Returns the token, or NULL
 * where there is none to adjust, in which case the work goes on as the
 * caller's own rights allow.  The token is for restore_privilege.  It is the
 * process token and not a thread's because what needs a privilege is an
 * install or an uninstall, which does its work on one thread, and the
 * privilege is on only for the work it names. */
static HANDLE enable_privilege(const wchar_t *name,
                               TOKEN_PRIVILEGES *previous) {
  TOKEN_PRIVILEGES wanted;
  DWORD previous_bytes = sizeof *previous;
  HANDLE token = NULL;

  previous->PrivilegeCount = 0;
  if (!OpenProcessToken(GetCurrentProcess(),
                        TOKEN_ADJUST_PRIVILEGES | TOKEN_QUERY, &token)) {
    return NULL;
  }
  wanted.PrivilegeCount = 1;
  wanted.Privileges[0].Attributes = SE_PRIVILEGE_ENABLED;
  if (!LookupPrivilegeValueW(NULL, name, &wanted.Privileges[0].Luid)) {
    CloseHandle(token);
    return NULL;
  }
  /* A call that succeeds says the privilege is not held by setting the
   * error ERROR_NOT_ALL_ASSIGNED, so the error is cleared before it. */
  SetLastError(ERROR_SUCCESS);
  if (!AdjustTokenPrivileges(token, FALSE, &wanted, sizeof *previous,
                             previous, &previous_bytes)) {
    CloseHandle(token);
    return NULL;
  }
  /* A privilege that is not held leaves nothing changed to put back. */
  if (GetLastError() == ERROR_NOT_ALL_ASSIGNED) {
    previous->PrivilegeCount = 0;
  }
  return token;
}

/* Put the token's privileges back as enable_privilege found them, and
 * release the token.  Returns the error where they could not be put back,
 * which leaves the privilege enabled for the rest of the process, so that
 * the caller says so. */
static unsigned long restore_privilege(HANDLE token,
                                       TOKEN_PRIVILEGES *previous) {
  unsigned long error = ERROR_SUCCESS;

  if (token == NULL) {
    return error;
  }
  if (previous->PrivilegeCount > 0 &&
      !AdjustTokenPrivileges(token, FALSE, previous, 0, NULL, NULL)) {
    error = GetLastError();
  }
  CloseHandle(token);
  return error;
}

/* What nn_walk_privileges_enable changed, for nn_walk_privileges_restore:
 * for each of the two privileges, the token it was enabled on and the state
 * to put back. */
struct walk_privileges {
  HANDLE tokens[2];
  TOKEN_PRIVILEGES previous[2];
};

unsigned long nn_walk_privileges_enable(void **held) {
  struct walk_privileges *privileges =
      LocalAlloc(LMEM_FIXED, sizeof *privileges);

  *held = NULL;
  if (privileges == NULL) {
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  privileges->tokens[0] =
      enable_privilege(NN_BACKUP_PRIVILEGE, &privileges->previous[0]);
  privileges->tokens[1] =
      enable_privilege(NN_RESTORE_PRIVILEGE, &privileges->previous[1]);
  *held = privileges;
  return ERROR_SUCCESS;
}

unsigned long nn_walk_privileges_restore(void *held, const char **failed) {
  struct walk_privileges *privileges = held;
  unsigned long error = ERROR_SUCCESS;
  unsigned long put_back;
  size_t i;

  *failed = NULL;
  for (i = 0; i < 2; i++) {
    put_back =
        restore_privilege(privileges->tokens[i], &privileges->previous[i]);
    if (error == ERROR_SUCCESS) {
      error = put_back;
    }
  }
  LocalFree(privileges);
  if (error != ERROR_SUCCESS) {
    *failed = NN_PUT_BACK_FAILED;
  }
  return error;
}

unsigned long nn_node_restore_security(void *node, void *descriptor,
                                       unsigned long length,
                                       const char **failed) {
  PSID owner = NULL;
  PACL dacl = NULL;
  SECURITY_DESCRIPTOR_CONTROL control = 0;
  DWORD revision = 0;
  SECURITY_INFORMATION information;
  TOKEN_PRIVILEGES previous;
  HANDLE token = NULL;
  unsigned long error;
  unsigned long put_back;

  *failed = NULL;
  previous.PrivilegeCount = 0;
  if (!is_whole_descriptor(descriptor, length)) {
    *failed = "the saved security descriptor";
    return ERROR_INVALID_SECURITY_DESCR;
  }
  error = descriptor_parts(descriptor, &owner, &dacl, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!GetSecurityDescriptorControl(descriptor, &control, &revision)) {
    *failed = "GetSecurityDescriptorControl";
    return GetLastError();
  }
  /* The kernel call stores the DACL as given, inherited entries included,
   * and only the protection flag it is told says whether the list takes
   * entries from the parent, so the node has the list it was read with.
   * The system keeps the flag that the list's entries were inherited on a
   * set only where the descriptor also carries SE_DACL_AUTO_INHERIT_REQ,
   * and clears it otherwise, so the request goes with the flag; it changes
   * no entry of the list. */
  if ((control & SE_DACL_AUTO_INHERITED) != 0 &&
      !SetSecurityDescriptorControl(descriptor, SE_DACL_AUTO_INHERIT_REQ,
                                    SE_DACL_AUTO_INHERIT_REQ)) {
    *failed = "SetSecurityDescriptorControl";
    return GetLastError();
  }
  information = DACL_SECURITY_INFORMATION;
  /* Only an owner takes the privilege: WRITE_DAC on the handle is all that
   * the list takes. */
  if (owner != NULL) {
    information |= OWNER_SECURITY_INFORMATION;
    token = enable_privilege(NN_RESTORE_PRIVILEGE, &previous);
  }
  if ((control & SE_DACL_PROTECTED) != 0) {
    information |= PROTECTED_DACL_SECURITY_INFORMATION;
  } else {
    information |= UNPROTECTED_DACL_SECURITY_INFORMATION;
  }
  error = set_security_held(node, information, descriptor, failed);
  put_back = restore_privilege(token, &previous);
  if (error == ERROR_SUCCESS && put_back != ERROR_SUCCESS) {
    error = put_back;
    *failed = NN_PUT_BACK_FAILED;
  }
  return error;
}

unsigned long nn_node_clear_label(void *node, const char **failed) {
  void *descriptor = NULL;
  unsigned long error;

  *failed = NULL;
  /* A system access list with no entry, written as the label alone, takes
   * the label away.  nn_node_set_security cannot do it by itself: it always
   * writes the DACL, and a descriptor with no DACL would give the node a
   * list that grants every account every right. */
  error = nn_descriptor_from_sddl(L"S:", &descriptor);
  if (error != ERROR_SUCCESS) {
    *failed = "ConvertStringSecurityDescriptorToSecurityDescriptorW";
    return error;
  }
  if (!SetKernelObjectSecurity(node, LABEL_SECURITY_INFORMATION, descriptor)) {
    error = GetLastError();
    *failed = "SetKernelObjectSecurity";
  }
  LocalFree(descriptor);
  return error;
}

unsigned long nn_node_set_security(void *node, void *descriptor,
                                   const char **failed) {
  PSID owner = NULL;
  PACL dacl = NULL;
  PACL label = NULL;
  unsigned long error;

  *failed = NULL;
  error = descriptor_parts(descriptor, &owner, &dacl, failed);
  if (error == ERROR_SUCCESS) {
    error = descriptor_label(descriptor, &label, failed);
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* The kernel call writes the list to the node the handle is open to and
   * passes none of its entries to the node's existing children, where
   * SetSecurityInfo passes the inheritable entries of a DACL on to them by
   * walking them itself: the entries of a directory are handed over through
   * handles of their own, so the walk must be the only thing that writes
   * them.  What the system does to a child is to freeze the entries it
   * inherited from the directory: they become the child's own and its list
   * is protected, with no entry added or removed, so a walk that changes a
   * directory's children reaches each child before it changes the
   * directory.  Microsoft advises against this call for file system
   * objects because it skips the inheritance handling of the other two:
   * merging the parent's inheritable entries, passing them down and
   * marking the DACL as inherited.  Each DACL written here is protected and
   * holds no inherited entry, and nothing is to be passed down, so none of
   * that applies.  The owner, the DACL and the label are set by this one
   * call, so there is no moment at which a node has one and not another.  A
   * system access list with no entry, as the label alone, takes the node's
   * mandatory label away and leaves its audit entries, which this call does
   * not touch, as they were. */
  return set_security_held(node,
                           (owner ? OWNER_SECURITY_INFORMATION : 0) |
                               DACL_SECURITY_INFORMATION |
                               PROTECTED_DACL_SECURITY_INFORMATION |
                               (label ? LABEL_SECURITY_INFORMATION : 0),
                           descriptor, failed);
}

/* The information class that lists a file's streams (FileStreamInformation)
 * and the layout of an entry of the answer: the offset of the next entry and
 * the length of the name in bytes, 32 bits each, the stream's size and its
 * allocation size, 64 bits each, and the name, which is a colon, the stream's
 * name, a colon and its type, as ":nova.exec:$DATA", and "::$DATA" for the
 * data of the file itself.  The layout is the kernel's, which no header
 * gives. */
enum { NN_FILE_STREAM_INFORMATION = 22 };
#define STREAM_NEXT_OFFSET 0
#define STREAM_NAME_LENGTH_OFFSET 4
#define STREAM_NAME_OFFSET 24

/* The type a stream of data has in the name the listing gives it. */
#define STREAM_DATA_TYPE L"$DATA"
#define STREAM_DATA_TYPE_CHARS 5

/* Whether the stream the listing names with the CHARS characters of NAME is
 * a named stream of data, and how many characters its own name has, to
 * *OWN, where the first is the colon after the name's start: the file's
 * unnamed data and a directory's index are no stream a file has to lose. */
static int named_data_stream(const WCHAR *name, size_t chars, size_t *own) {
  size_t end = 1;

  if (chars < 2 || name[0] != L':') {
    return 0;
  }
  while (end < chars && name[end] != L':') {
    end++;
  }
  if (end == 1 || end >= chars ||
      chars - end - 1 != STREAM_DATA_TYPE_CHARS ||
      wmemcmp(name + end + 1, STREAM_DATA_TYPE, STREAM_DATA_TYPE_CHARS) != 0) {
    return 0;
  }
  *own = end - 1;
  return 1;
}

/* Delete the stream the listing names with the CHARS characters of NAME, a
 * stream of the file the node is, through a handle opened relative to the
 * node and by no path: a POSIX deletion, or the plain one where the system
 * lacks it. */
static unsigned long delete_stream(void *node, const WCHAR *name,
                                   size_t chars, const char **failed) {
  UNICODE_STRING stream;
  HANDLE opened = NULL;
  unsigned long error;

  stream.Buffer = (PWSTR)name;
  stream.Length = (USHORT)(chars * sizeof(WCHAR));
  stream.MaximumLength = stream.Length;
  error = open_object(node, &stream, 0, DELETE | SYNCHRONIZE, NULL, FILE_OPEN,
                      NODE_OPEN_OPTIONS | FILE_NON_DIRECTORY_FILE, &opened,
                      failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = nn_node_delete(opened, failed);
  if (error == ERROR_NOT_SUPPORTED || error == ERROR_INVALID_FUNCTION ||
      error == ERROR_INVALID_PARAMETER) {
    FILE_DISPOSITION_INFO disposition;

    disposition.DeleteFile = TRUE;
    error = set_information_held(
        opened, FileDispositionInfo, &disposition, sizeof disposition,
        "SetFileInformationByHandle(FileDispositionInfo)", failed);
  }
  CloseHandle(opened);
  return error;
}

/* Make the stream the listing names with the CHARS characters of NAME, a
 * stream of the file the node is, hold exactly the LENGTH bytes of CONTENT,
 * through a handle opened relative to the node and by no path. */
static unsigned long rewrite_stream(void *node, const WCHAR *name,
                                    size_t chars, const void *content,
                                    unsigned long long length,
                                    const char **failed) {
  UNICODE_STRING stream;
  HANDLE opened = NULL;
  unsigned long error;

  stream.Buffer = (PWSTR)name;
  stream.Length = (USHORT)(chars * sizeof(WCHAR));
  stream.MaximumLength = stream.Length;
  error = open_object(node, &stream, 0, FILE_WRITE_DATA | SYNCHRONIZE, NULL,
                      FILE_OPEN, NODE_OPEN_OPTIONS | FILE_NON_DIRECTORY_FILE,
                      &opened, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = nn_node_write(opened, content, length, failed);
  CloseHandle(opened);
  return error;
}

/* Whether the NAME of OWN characters is the name of the stream KEEP: NTFS
 * names streams without regard to case. */
static int is_kept_stream(const wchar_t *keep, const WCHAR *name, size_t own) {
  return keep != NULL && wcslen(keep) == own && own <= (size_t)INT_MAX &&
         CompareStringOrdinal(keep, (int)own, name, (int)own, TRUE) ==
             CSTR_EQUAL;
}

/* Delete every named stream of data of the file the node is but the one
 * called KEEP (NULL for none), as the listing gives them, and make that one
 * hold exactly the LENGTH bytes of CONTENT. */
static unsigned long delete_streams(void *node, const wchar_t *keep,
                                    const void *content,
                                    unsigned long long length,
                                    const char **failed) {
  nn_nt_query_information_file query =
      (nn_nt_query_information_file)ntdll_export("NtQueryInformationFile");
  BYTE *buffer = NULL;
  size_t used = 0;
  size_t offset = 0;
  NTSTATUS status = 0;
  unsigned long error;
  int more = 1;

  if (query == NULL) {
    *failed = "NtQueryInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  error = query_information(node, query, NN_FILE_STREAM_INFORMATION, &buffer,
                            &used, &status, failed);
  if (error == ERROR_NOT_SUPPORTED || error == ERROR_INVALID_FUNCTION ||
      error == ERROR_INVALID_PARAMETER) {
    /* A volume without streams has none to delete. */
    return ERROR_SUCCESS;
  }
  if (error != ERROR_SUCCESS) {
    return error;
  }
  while (more && error == ERROR_SUCCESS && offset + STREAM_NAME_OFFSET <= used) {
    ULONG next = 0;
    ULONG name_bytes = 0;
    const WCHAR *name;
    size_t chars;
    size_t own = 0;

    memcpy(&next, buffer + offset + STREAM_NEXT_OFFSET, sizeof next);
    memcpy(&name_bytes, buffer + offset + STREAM_NAME_LENGTH_OFFSET,
           sizeof name_bytes);
    if (name_bytes % sizeof(WCHAR) != 0 ||
        name_bytes > used - offset - STREAM_NAME_OFFSET) {
      *failed = "NtQueryInformationFile";
      error = ERROR_INVALID_DATA;
      break;
    }
    chars = name_bytes / sizeof(WCHAR);
    /* The buffer is aligned for a wide character, and the name sits at a
     * multiple of 8 from its start. */
    name = (const WCHAR *)(buffer + offset + STREAM_NAME_OFFSET);
    if (named_data_stream(name, chars, &own)) {
      error = is_kept_stream(keep, name + 1, own)
                  ? rewrite_stream(node, name, chars, content, length, failed)
                  : delete_stream(node, name, chars, failed);
    }
    more = next != 0;
    if (more && (next < STREAM_NAME_OFFSET || next > used - offset)) {
      *failed = "NtQueryInformationFile";
      error = ERROR_INVALID_DATA;
    }
    offset += next;
  }
  LocalFree(buffer);
  return error;
}

/* The layout of an entry of a file's extended attributes, which
 * NtQueryEaFile lists and NtSetEaFile takes (FILE_FULL_EA_INFORMATION): the
 * offset of the next entry, 32 bits, flags, one byte, the length of the
 * name, one byte, the length of the value, 16 bits, and the name, ended by a
 * NUL, then the value.  Each entry starts at a multiple of 4 bytes.  An
 * attribute is deleted by setting it with a value of no length. */
#define EA_NEXT_OFFSET 0
#define EA_NAME_LENGTH_OFFSET 5
#define EA_NAME_OFFSET 8
#define EA_ALIGN 4

typedef NTSTATUS(NTAPI *nn_nt_query_ea_file)(HANDLE, PIO_STATUS_BLOCK, PVOID,
                                             ULONG, BOOLEAN, PVOID, ULONG,
                                             PULONG, BOOLEAN);
typedef NTSTATUS(NTAPI *nn_nt_set_ea_file)(HANDLE, PIO_STATUS_BLOCK, PVOID,
                                           ULONG);

/* The names that start the extended attributes only the kernel sets and
 * deletes: user mode is refused both, and code integrity tags a file that
 * has run with one.  They are not a build's to leave nor the service's to
 * remove. */
#define EA_KERNEL_PREFIX "$KERNEL."

/* Whether the extended attribute named by the NAME_CHARS bytes of NAME is
 * one the kernel's (EA_KERNEL_PREFIX), compared without regard to case. */
static int kernel_attribute(const BYTE *name, size_t name_chars) {
  static const char prefix[] = EA_KERNEL_PREFIX;
  size_t prefix_chars = sizeof prefix - 1;
  size_t at;

  if (name_chars < prefix_chars) {
    return 0;
  }
  for (at = 0; at < prefix_chars; at++) {
    BYTE letter = name[at];

    if (letter >= 'a' && letter <= 'z') {
      letter = (BYTE)(letter - 'a' + 'A');
    }
    if (letter != (BYTE)prefix[at]) {
      return 0;
    }
  }
  return 1;
}

/* The size of a deleting entry for a name of NAME_CHARS bytes: what the
 * layout above holds, up to a multiple of EA_ALIGN. */
static size_t ea_delete_size(size_t name_chars) {
  return (EA_NAME_OFFSET + name_chars + 1 + EA_ALIGN - 1) / EA_ALIGN *
         EA_ALIGN;
}

/* Delete every extended attribute of the file the node is but those of the
 * kernel (kernel_attribute).  A file or a volume that has none is not an
 * error. */
static unsigned long delete_extended_attributes(void *node,
                                                const char **failed) {
  nn_nt_query_ea_file query =
      (nn_nt_query_ea_file)ntdll_export("NtQueryEaFile");
  nn_nt_set_ea_file set = (nn_nt_set_ea_file)ntdll_export("NtSetEaFile");
  BYTE *listing = NULL;
  BYTE *deleting;
  size_t size = LINKS_INITIAL_BYTES;
  size_t used = 0;
  size_t capacity;
  size_t offset = 0;
  size_t written = 0;
  size_t last = 0;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;
  unsigned long error = ERROR_SUCCESS;
  int more = 1;

  if (query == NULL || set == NULL) {
    *failed = "NtQueryEaFile";
    return ERROR_PROC_NOT_FOUND;
  }
  while (1) {
    listing = LocalAlloc(LMEM_FIXED, size);
    if (listing == NULL) {
      *failed = "LocalAlloc";
      return GetLastError();
    }
    memset(&iosb, 0, sizeof iosb);
    status = query(node, &iosb, listing, (ULONG)size, FALSE, NULL, 0, NULL,
                   TRUE);
    if (status >= 0) {
      used = (size_t)iosb.Information;
      break;
    }
    LocalFree(listing);
    listing = NULL;
    if (status == NN_STATUS_NO_EAS_ON_FILE ||
        status == NN_STATUS_EAS_NOT_SUPPORTED ||
        status == NN_STATUS_NO_MORE_EAS) {
      return ERROR_SUCCESS;
    }
    if (!buffer_too_small(status)) {
      *failed = "NtQueryEaFile";
      return dos_error(status);
    }
    if (size >= LINKS_MAXIMUM_BYTES) {
      *failed = "NtQueryEaFile";
      return ERROR_INSUFFICIENT_BUFFER;
    }
    size *= 2;
  }
  /* An entry that deletes is no larger than the entry it is made from, but
   * for the padding of the last, which is less than EA_ALIGN bytes. */
  capacity = used + EA_ALIGN;
  deleting = LocalAlloc(LMEM_FIXED | LMEM_ZEROINIT, capacity);
  if (deleting == NULL) {
    *failed = "LocalAlloc";
    error = GetLastError();
    LocalFree(listing);
    return error;
  }
  while (more && offset + EA_NAME_OFFSET <= used) {
    ULONG next = 0;
    size_t name_chars = listing[offset + EA_NAME_LENGTH_OFFSET];
    size_t entry = ea_delete_size(name_chars);

    memcpy(&next, listing + offset + EA_NEXT_OFFSET, sizeof next);
    if (offset + EA_NAME_OFFSET + name_chars + 1 > used ||
        written + entry > capacity ||
        (next != 0 && (next < EA_NAME_OFFSET || next > used - offset))) {
      *failed = "NtQueryEaFile";
      error = ERROR_INVALID_DATA;
      break;
    }
    /* The flags and the value's length stay zero, and so does the NUL that
     * ends the name, in the zeroed buffer. */
    if (!kernel_attribute(listing + offset + EA_NAME_OFFSET, name_chars)) {
      if (written > 0) {
        ULONG distance = (ULONG)(written - last);

        memcpy(deleting + last + EA_NEXT_OFFSET, &distance, sizeof distance);
      }
      deleting[written + EA_NAME_LENGTH_OFFSET] = (BYTE)name_chars;
      memcpy(deleting + written + EA_NAME_OFFSET,
             listing + offset + EA_NAME_OFFSET, name_chars);
      last = written;
      written += entry;
    }
    more = next != 0;
    offset += next;
  }
  if (error == ERROR_SUCCESS && written > 0) {
    struct held_wait wait;
    int held;

    error = held_wait_begin(&wait, failed);
    if (error == ERROR_SUCCESS) {
      memset(&iosb, 0, sizeof iosb);
      status = set(node, &iosb, deleting, (ULONG)written);
      held = held_wait_end(&wait);
      if (status < 0) {
        *failed = "NtSetEaFile";
        error = held_error(held, dos_error(status));
      }
    }
  }
  LocalFree(deleting);
  LocalFree(listing);
  return error;
}

unsigned long nn_node_strip(void *node, const wchar_t *keep,
                            const void *content, unsigned long long length,
                            const char **failed) {
  unsigned long error;

  *failed = NULL;
  error = delete_streams(node, keep, content, length, failed);
  if (error == ERROR_SUCCESS) {
    error = delete_extended_attributes(node, failed);
  }
  /* A volume without streams or extended attributes is no failure, though
   * the call that found so named itself. */
  if (error == ERROR_SUCCESS) {
    *failed = NULL;
  }
  return error;
}

/* Open the named stream of data called NAME of the file the node is,
 * relative to the node and by no path, for ACCESS as DISPOSITION says
 * (FILE_OPEN or FILE_CREATE), into *OPENED.  The name is looked up without
 * regard to case, as a stream's is by a path. */
static unsigned long open_named_stream(void *node, const wchar_t *name,
                                       ACCESS_MASK access, ULONG disposition,
                                       HANDLE *opened, const char **failed) {
  static const WCHAR data_suffix[] = L":" STREAM_DATA_TYPE;
  size_t chars = wcslen(name);
  size_t suffix = sizeof data_suffix / sizeof(WCHAR) - 1;
  size_t total;
  WCHAR *full;
  UNICODE_STRING stream;
  unsigned long error;

  /* The length of a name an object's name can hold, in bytes, is 16 bits. */
  if (chars == 0 || chars > (USHRT_MAX / sizeof(WCHAR)) - suffix - 1) {
    *failed = "NtCreateFile";
    return ERROR_INVALID_NAME;
  }
  total = 1 + chars + suffix;
  full = LocalAlloc(LMEM_FIXED, total * sizeof(WCHAR));
  if (full == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  full[0] = L':';
  memcpy(full + 1, name, chars * sizeof(WCHAR));
  memcpy(full + 1 + chars, data_suffix, suffix * sizeof(WCHAR));
  stream.Buffer = full;
  stream.Length = (USHORT)(total * sizeof(WCHAR));
  stream.MaximumLength = stream.Length;
  error = open_object(node, &stream, OBJ_CASE_INSENSITIVE, access, NULL,
                      disposition, NODE_OPEN_OPTIONS | FILE_NON_DIRECTORY_FILE,
                      opened, failed);
  LocalFree(full);
  return error;
}

unsigned long nn_node_has_stream(void *node, const wchar_t *name,
                                 int *present, const char **failed) {
  HANDLE opened = NULL;
  unsigned long error;

  *present = 0;
  *failed = NULL;
  error = open_named_stream(node, name, FILE_READ_ATTRIBUTES | SYNCHRONIZE,
                            FILE_OPEN, &opened, failed);
  if (error == ERROR_SUCCESS) {
    CloseHandle(opened);
    *present = 1;
    return ERROR_SUCCESS;
  }
  if (error == ERROR_FILE_NOT_FOUND || error == ERROR_PATH_NOT_FOUND) {
    *failed = NULL;
    return ERROR_SUCCESS;
  }
  return error;
}

unsigned long nn_node_make_stream(void *node, const wchar_t *name,
                                  const void *content,
                                  unsigned long long length,
                                  const char **failed) {
  HANDLE opened = NULL;
  unsigned long error;

  *failed = NULL;
  error = open_named_stream(node, name, FILE_WRITE_DATA | SYNCHRONIZE,
                            FILE_CREATE, &opened, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  error = nn_node_write(opened, content, length, failed);
  CloseHandle(opened);
  return error;
}

unsigned long nn_node_case_sensitive(void *node, int *sensitive,
                                     const char **failed) {
  nn_nt_query_information_file query =
      (nn_nt_query_information_file)ntdll_export("NtQueryInformationFile");
  nn_file_case_sensitive_info information;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;
  unsigned long error;

  *sensitive = 0;
  *failed = NULL;
  if (query == NULL) {
    *failed = "NtQueryInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  memset(&iosb, 0, sizeof iosb);
  memset(&information, 0, sizeof information);
  status = query(node, &iosb, &information, sizeof information,
                 NN_FILE_CASE_SENSITIVE_INFORMATION);
  if (status < 0) {
    error = dos_error(status);
    /* A volume or a Windows that keeps no such flag has no directory that is
     * case sensitive. */
    if (error == ERROR_NOT_SUPPORTED || error == ERROR_INVALID_FUNCTION ||
        error == ERROR_INVALID_PARAMETER) {
      return ERROR_SUCCESS;
    }
    *failed = "NtQueryInformationFile(FileCaseSensitiveInformation)";
    return error;
  }
  *sensitive = (information.flags & FILE_CS_FLAG_CASE_SENSITIVE_DIR) != 0;
  return ERROR_SUCCESS;
}

unsigned long nn_node_set_case_sensitive(void *node, int sensitive,
                                         const char **failed) {
  nn_nt_set_information_file set_information_file =
      (nn_nt_set_information_file)ntdll_export("NtSetInformationFile");
  nn_file_case_sensitive_info information;
  IO_STATUS_BLOCK iosb;
  NTSTATUS status;

  *failed = NULL;
  if (set_information_file == NULL) {
    *failed = "NtSetInformationFile";
    return ERROR_PROC_NOT_FOUND;
  }
  memset(&iosb, 0, sizeof iosb);
  information.flags = sensitive ? FILE_CS_FLAG_CASE_SENSITIVE_DIR : 0;
  status = set_information_file(node, &iosb, &information, sizeof information,
                                NN_FILE_CASE_SENSITIVE_INFORMATION);
  if (status < 0) {
    *failed = "NtSetInformationFile(FileCaseSensitiveInformation)";
    return dos_error(status);
  }
  return ERROR_SUCCESS;
}

/* The final name of the file or directory the handle is open to, as the
 * system spells it with its drive and the \\?\ prefix, in *FINAL for the
 * caller to LocalFree.  The handle holds FILE_READ_ATTRIBUTES, the one right
 * a handle needs to be asked its name. */
static unsigned long final_name(HANDLE file, wchar_t **final,
                                const char **failed) {
  DWORD chars;
  DWORD written;
  DWORD error;
  WCHAR *name;

  chars = GetFinalPathNameByHandleW(file, NULL, 0,
                                    FILE_NAME_NORMALIZED | VOLUME_NAME_DOS);
  if (chars == 0) {
    *failed = "GetFinalPathNameByHandleW";
    return GetLastError();
  }
  name = LocalAlloc(LMEM_FIXED, chars * sizeof(WCHAR));
  if (name == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  written = GetFinalPathNameByHandleW(file, name, chars,
                                      FILE_NAME_NORMALIZED | VOLUME_NAME_DOS);
  if (written == 0) {
    error = GetLastError();
    *failed = "GetFinalPathNameByHandleW";
    LocalFree(name);
    return error;
  }
  if (written >= chars) {
    /* The name grew between the two calls. */
    *failed = "GetFinalPathNameByHandleW";
    LocalFree(name);
    return ERROR_INSUFFICIENT_BUFFER;
  }
  *final = name;
  return ERROR_SUCCESS;
}

unsigned long nn_paths_equal(const wchar_t *left, const wchar_t *right,
                             int *equal, const char **failed) {
  int order;

  *equal = 0;
  *failed = NULL;
  order = CompareStringOrdinal(left, -1, right, -1, TRUE);
  if (order == 0) {
    *failed = "CompareStringOrdinal";
    return GetLastError();
  }
  *equal = order == CSTR_EQUAL;
  return ERROR_SUCCESS;
}

unsigned long nn_final_path(const wchar_t *path, wchar_t **final,
                            const char **failed) {
  HANDLE file;
  unsigned long error;

  *final = NULL;
  *failed = NULL;
  /* The open follows every link on the way and the last. */
  file = CreateFileW(path, FILE_READ_ATTRIBUTES, NODE_SHARE, NULL,
                     OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
  if (file == INVALID_HANDLE_VALUE) {
    *failed = "CreateFileW";
    return GetLastError();
  }
  error = final_name(file, final, failed);
  CloseHandle(file);
  return error;
}

unsigned long nn_node_final_path(void *node, wchar_t **final,
                                 const char **failed) {
  *final = NULL;
  *failed = NULL;
  return final_name((HANDLE)node, final, failed);
}

unsigned long nn_node_read(void *node, void **bytes, unsigned long *length,
                           const char **failed) {
  LARGE_INTEGER size;
  BYTE *buffer;
  DWORD wanted;
  DWORD done = 0;

  *bytes = NULL;
  *length = 0;
  *failed = NULL;
  if (!GetFileSizeEx(node, &size)) {
    *failed = "GetFileSizeEx";
    return GetLastError();
  }
  if (size.QuadPart < 0 || size.QuadPart > (LONGLONG)MAXDWORD) {
    *failed = "GetFileSizeEx";
    return ERROR_FILE_TOO_LARGE;
  }
  wanted = (DWORD)size.QuadPart;
  /* A file of no bytes still gets a buffer, which is released as any other
   * is. */
  buffer = LocalAlloc(LMEM_FIXED, wanted == 0 ? 1 : wanted);
  if (buffer == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  while (done < wanted) {
    DWORD got = 0;
    OVERLAPPED position;

    /* Each read says where it starts, so that it does not depend on where
     * the handle's file pointer was left.  The handle is not overlapped, so
     * the call still returns when the read is done. */
    memset(&position, 0, sizeof position);
    position.Offset = done;
    if (!ReadFile(node, buffer + done, wanted - done, &got, &position)) {
      DWORD error = GetLastError();

      if (error == ERROR_HANDLE_EOF) {
        /* The file got shorter after its size was read. */
        break;
      }
      *failed = "ReadFile";
      LocalFree(buffer);
      return error;
    }
    if (got == 0) {
      break;
    }
    done += got;
  }
  *bytes = buffer;
  *length = done;
  return ERROR_SUCCESS;
}

#else /* !_WIN32 */

/* Per-directory case sensitivity is an NTFS feature; APFS decides at
 * volume creation and Linux filesystems are case-sensitive by nature. */
int nn_dir_set_case_sensitive(const wchar_t *path) {
  (void)path;
  return 0;
}

#endif
