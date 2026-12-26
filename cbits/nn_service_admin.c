#ifdef _WIN32
/* GetTickCount64 and the service configuration levels below are Windows
 * Vista's, so a toolchain whose default is older is told the version
 * before any header names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#endif

#include "nn_service_admin.h"

#ifdef _WIN32

#include <string.h>
#include <windows.h>
#include <sddl.h>

/* How long, in milliseconds, the Service Control Manager waits before it
 * starts a failed service again: after the first failure, after the second,
 * and after the third and each later one. */
#define RESTART_FIRST_DELAY_MS 5000
#define RESTART_SECOND_DELAY_MS 30000
#define RESTART_LATER_DELAY_MS 60000

/* The failure count returns to none once the service has run this many
 * seconds, a day, with no failure. */
#define FAILURE_RESET_SECONDS 86400

/* The rights the handle of a service that is installed is opened with:
 * changing its configuration, and starting it, which the restart actions
 * ask of the handle that sets them. */
#define INSTALL_ACCESS (SERVICE_CHANGE_CONFIG | SERVICE_START)

/* The rights the handle of the devices service is opened with when it is
 * installed: changing its configuration, and replacing its access list,
 * which a service that is installed again has set before. */
#define DEVICES_INSTALL_ACCESS (SERVICE_CHANGE_CONFIG | WRITE_DAC)

/* The account the devices service runs as, which has no password, and the
 * one privilege its token keeps: the right to be told of changes to files
 * and directories, which every token's access check of a path needs.  The
 * rights to change the devices' access lists come from the devices' own
 * entries for the account. */
#define DEVICES_ACCOUNT L"LocalSystem"
#define DEVICES_PRIVILEGES L"SeChangeNotifyPrivilege\0"

/* The start trigger of a service, SERVICE_TRIGGER_INFO of the Windows SDK's
 * winsvc.h and the two structures it points into: MinGW's winsvc.h has the
 * level and the kinds of a trigger and none of the structures.  Windows reads
 * them as they are laid out here, so the names are this file's own. */
struct nn_trigger_data {
  DWORD kind;
  DWORD size;
  BYTE *bytes;
};

struct nn_trigger {
  DWORD kind;
  DWORD action;
  GUID *event;
  DWORD data_count;
  struct nn_trigger_data *data;
};

struct nn_trigger_info {
  DWORD count;
  struct nn_trigger *triggers;
  BYTE *reserved;
};

/* What a trigger does, SERVICE_TRIGGER_ACTION_SERVICE_START, and the network
 * event that is a client's open of a named pipe, NAMED_PIPE_EVENT_GUID. */
#define TRIGGER_STARTS_SERVICE 1
#define NAMED_PIPE_EVENT                                                       \
  {0x1f81d131, 0x3fac, 0x4537, {0x9e, 0x0c, 0x7e, 0x7b, 0x0c, 0x2f, 0x4b, 0x55}}

/* How often, in milliseconds, a service that was started is asked whether it
 * runs yet, or has stopped: the Service Control Manager has no handle to wait
 * on. */
#define RUN_POLL_MS 100

/* The largest a service's configuration, QUERY_SERVICE_CONFIGW and the
 * strings it points into, can be, as QueryServiceConfig documents. */
#define QUERY_CONFIG_BYTES 8192

/* How often, in milliseconds, a service that is to stop is asked how it is
 * doing: the Service Control Manager has no handle to wait on. */
#define STOP_POLL_MS 250

/* The Application log's Event Log sources are the keys of this one, named
 * for the source, and the values each holds.  The message file is the one
 * that gives each event id from 1 to 1000 the message "%1", its first
 * insertion string alone, so a program with no message resource of its
 * own writes its text as the message.  Its types are every level the
 * service writes at: error, warning and information. */
#define EVENT_SOURCES_KEY L"SYSTEM\\CurrentControlSet\\Services\\EventLog\\Application\\"
#define EVENT_MESSAGE_FILE_VALUE L"EventMessageFile"
#define EVENT_MESSAGE_FILE L"%SystemRoot%\\System32\\EventCreate.exe"
#define EVENT_TYPES_VALUE L"TypesSupported"
#define EVENT_TYPES                                                            \
  (EVENTLOG_ERROR_TYPE | EVENTLOG_WARNING_TYPE | EVENTLOG_INFORMATION_TYPE)

/* The room a source's key path takes: the Application log's keys and the
 * longest name, with the NUL. */
#define EVENT_KEY_CHARS                                                        \
  ((sizeof EVENT_SOURCES_KEY / sizeof(WCHAR)) + NN_SERVICE_ADMIN_NAME_CHARS)

/* Where the environment a service starts with is kept: the machine's
 * variables in the Session Manager's key, one value each, and the service's
 * own in its key, as one multi-string value of NAME=value strings.  A
 * variable the service's own value sets takes the place of the machine's. */
#define SERVICES_KEY L"SYSTEM\\CurrentControlSet\\Services\\"
#define SERVICE_ENVIRONMENT_VALUE L"Environment"
#define MACHINE_ENVIRONMENT_KEY                                                \
  L"SYSTEM\\CurrentControlSet\\Control\\Session Manager\\Environment"

/* The room a service's key path takes. */
#define SERVICE_KEY_CHARS                                                      \
  ((sizeof SERVICES_KEY / sizeof(WCHAR)) + NN_SERVICE_ADMIN_NAME_CHARS)

/* The most a registry value that holds an environment may hold, in bytes:
 * a process's whole environment block is far smaller. */
#define ENVIRONMENT_VALUE_MAX_BYTES (1UL << 20)

/* The Administrators group's SID, in *ADMINISTRATORS, for the caller to
 * release with FreeSid.  A failure names its call in *FAILED. */
static unsigned long administrators_sid(PSID *administrators,
                                        const char **failed) {
  SID_IDENTIFIER_AUTHORITY authority = SECURITY_NT_AUTHORITY;

  *administrators = NULL;
  if (!AllocateAndInitializeSid(&authority, 2, SECURITY_BUILTIN_DOMAIN_RID,
                                DOMAIN_ALIAS_RID_ADMINS, 0, 0, 0, 0, 0, 0,
                                administrators)) {
    *failed = "AllocateAndInitializeSid";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_service_admin_elevated(int *elevated, const char **failed) {
  PSID administrators = NULL;
  BOOL member = FALSE;
  unsigned long error;

  *elevated = 0;
  *failed = NULL;
  error = administrators_sid(&administrators, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  /* The token's enabled groups are the ones that count: a filtered token
   * an administrator runs with unelevated holds Administrators for deny
   * only, and is no member. */
  if (CheckTokenMembership(NULL, administrators, &member)) {
    *elevated = member != FALSE;
  } else {
    *failed = "CheckTokenMembership";
    error = GetLastError();
  }
  FreeSid(administrators);
  return error;
}

unsigned long nn_service_admin_own(const char **failed) {
  TOKEN_OWNER owner = {NULL};
  HANDLE token = NULL;
  unsigned long error;

  *failed = NULL;
  error = administrators_sid(&owner.Owner, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_DEFAULT, &token)) {
    *failed = "OpenProcessToken";
    error = GetLastError();
  } else {
    if (!SetTokenInformation(token, TokenOwner, &owner, sizeof owner)) {
      *failed = "SetTokenInformation(TokenOwner)";
      error = GetLastError();
    }
    CloseHandle(token);
  }
  FreeSid(owner.Owner);
  return error;
}

/* The Service Control Manager, opened for ACCESS, in *MANAGER.  A failure
 * names its call in *FAILED. */
static unsigned long open_manager(DWORD access, SC_HANDLE *manager,
                                  const char **failed) {
  *manager = OpenSCManagerW(NULL, NULL, access);
  if (*manager == NULL) {
    *failed = "OpenSCManagerW";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

/* The service NAME, opened for ACCESS, in *SERVICE, and the manager it was
 * opened through, in *MANAGER; both are closed by close_service, whatever
 * this answered. */
static unsigned long open_service(const wchar_t *name, DWORD access,
                                  SC_HANDLE *manager, SC_HANDLE *service,
                                  const char **failed) {
  unsigned long error = open_manager(SC_MANAGER_CONNECT, manager, failed);

  *service = NULL;
  if (error != ERROR_SUCCESS) {
    return error;
  }
  *service = OpenServiceW(*manager, name, access);
  if (*service == NULL) {
    *failed = "OpenServiceW";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

static void close_service(SC_HANDLE manager, SC_HANDLE service) {
  if (service != NULL) {
    CloseServiceHandle(service);
  }
  if (manager != NULL) {
    CloseServiceHandle(manager);
  }
}

/* One step of a service's optional configuration: its level and the
 * structure that sets it, and the call to name where it fails. */
struct optional_step {
  DWORD level;
  void *info;
  const char *call;
};

/* Set what the service has beside its start: its description, that its
 * start is delayed, that its SID is in its token, the privileges its token
 * keeps, and what the Service Control Manager does when it fails.  Without
 * a list of privileges the Service Control Manager gives the token every
 * privilege a service has by default, SeImpersonatePrivilege and
 * SeCreateGlobalPrivilege among them; with one, the token keeps these
 * alone.  The daemon reads a client's identity from the pipe without acting
 * as the client, which needs none of the default privileges.  The list can
 * only take privileges from a token, so the account must hold the two that
 * start a process as another account and the one that creates a symbolic
 * link by the policy as well, which the install grants it.
 *
 * Once it is enabled a client that opens PIPE starts the service, so it is
 * disabled when this is called, and enabled as the last step. */
static unsigned long configure_service(SC_HANDLE service,
                                       const wchar_t *description,
                                       const wchar_t *pipe,
                                       const char **failed) {
  SC_ACTION restarts[] = {{SC_ACTION_RESTART, RESTART_FIRST_DELAY_MS},
                          {SC_ACTION_RESTART, RESTART_SECOND_DELAY_MS},
                          {SC_ACTION_RESTART, RESTART_LATER_DELAY_MS}};
  SERVICE_DESCRIPTIONW described = {(LPWSTR)description};
  SERVICE_DELAYED_AUTO_START_INFO delayed = {TRUE};
  SERVICE_SID_INFO sid_info = {SERVICE_SID_TYPE_UNRESTRICTED};
  SERVICE_REQUIRED_PRIVILEGES_INFOW privileges = {
      (LPWSTR)NN_SERVICE_PRIVILEGES};
  SERVICE_FAILURE_ACTIONSW failures = {FAILURE_RESET_SECONDS, NULL, NULL,
                                       sizeof restarts / sizeof restarts[0],
                                       restarts};
  /* Without the flag a service counts as failed only when it ends without
   * saying it has stopped, and one that stops with an error, as a daemon
   * that cannot start does, is not restarted. */
  SERVICE_FAILURE_ACTIONS_FLAG on_error = {TRUE};
  GUID opened = NAMED_PIPE_EVENT;
  struct nn_trigger_data pipe_name = {
      SERVICE_TRIGGER_DATA_TYPE_STRING,
      (DWORD)((wcslen(pipe) + 1) * sizeof(WCHAR)), (BYTE *)pipe};
  struct nn_trigger on_open = {SERVICE_TRIGGER_TYPE_NETWORK_ENDPOINT,
                               TRIGGER_STARTS_SERVICE, &opened, 1, &pipe_name};
  struct nn_trigger_info triggers = {1, &on_open, NULL};
  struct optional_step steps[] = {
      {SERVICE_CONFIG_DESCRIPTION, &described,
       "ChangeServiceConfig2W(description)"},
      {SERVICE_CONFIG_DELAYED_AUTO_START_INFO, &delayed,
       "ChangeServiceConfig2W(delayed auto start)"},
      {SERVICE_CONFIG_SERVICE_SID_INFO, &sid_info,
       "ChangeServiceConfig2W(service SID type)"},
      {SERVICE_CONFIG_REQUIRED_PRIVILEGES_INFO, &privileges,
       "ChangeServiceConfig2W(required privileges)"},
      {SERVICE_CONFIG_FAILURE_ACTIONS, &failures,
       "ChangeServiceConfig2W(failure actions)"},
      {SERVICE_CONFIG_FAILURE_ACTIONS_FLAG, &on_error,
       "ChangeServiceConfig2W(failure actions on error)"},
      {SERVICE_CONFIG_TRIGGER_INFO, &triggers,
       "ChangeServiceConfig2W(start trigger)"}};
  size_t i;

  for (i = 0; i < sizeof steps / sizeof steps[0]; i++) {
    if (!ChangeServiceConfig2W(service, steps[i].level, steps[i].info)) {
      *failed = steps[i].call;
      return GetLastError();
    }
  }
  if (!ChangeServiceConfigW(service, SERVICE_NO_CHANGE, SERVICE_AUTO_START,
                            SERVICE_NO_CHANGE, NULL, NULL, NULL, NULL, NULL,
                            NULL, NULL)) {
    *failed = "ChangeServiceConfigW(automatic start)";
    return GetLastError();
  }
  return ERROR_SUCCESS;
}

unsigned long nn_service_install(const wchar_t *name,
                                 const wchar_t *display_name,
                                 const wchar_t *description,
                                 const wchar_t *command,
                                 const wchar_t *account,
                                 const wchar_t *pipe, int *created,
                                 const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  unsigned long error;

  *created = 0;
  *failed = NULL;
  error = open_manager(SC_MANAGER_CONNECT | SC_MANAGER_CREATE_SERVICE,
                       &manager, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  service = CreateServiceW(manager, name, display_name, INSTALL_ACCESS,
                           SERVICE_WIN32_OWN_PROCESS, SERVICE_DISABLED,
                           SERVICE_ERROR_NORMAL, command, NULL, NULL, NULL,
                           account, NULL);
  if (service != NULL) {
    *created = 1;
  } else if (GetLastError() == ERROR_SERVICE_EXISTS) {
    service = OpenServiceW(manager, name, INSTALL_ACCESS);
    if (service == NULL) {
      *failed = "OpenServiceW";
      error = GetLastError();
    } else if (!ChangeServiceConfigW(
                   service, SERVICE_WIN32_OWN_PROCESS, SERVICE_DISABLED,
                   SERVICE_ERROR_NORMAL, command, NULL, NULL, NULL, account,
                   NULL, display_name)) {
      *failed = "ChangeServiceConfigW";
      error = GetLastError();
    }
  } else {
    *failed = "CreateServiceW";
    error = GetLastError();
  }
  if (error == ERROR_SUCCESS) {
    error = configure_service(service, description, pipe, failed);
  }
  close_service(manager, service);
  return error;
}

/* Set what the devices service has beside its start: its description, the
 * privileges its token keeps and its access list, which grants the
 * accounts the SDDL ACCESS_LIST names the rights it gives.  A failure
 * names its call in *FAILED. */
static unsigned long configure_devices_service(SC_HANDLE service,
                                               const wchar_t *description,
                                               const wchar_t *access_list,
                                               const char **failed) {
  SERVICE_DESCRIPTIONW described = {(LPWSTR)description};
  SERVICE_REQUIRED_PRIVILEGES_INFOW privileges = {(LPWSTR)DEVICES_PRIVILEGES};
  struct optional_step steps[] = {
      {SERVICE_CONFIG_DESCRIPTION, &described,
       "ChangeServiceConfig2W(description)"},
      {SERVICE_CONFIG_REQUIRED_PRIVILEGES_INFO, &privileges,
       "ChangeServiceConfig2W(required privileges)"}};
  PSECURITY_DESCRIPTOR descriptor = NULL;
  unsigned long error = ERROR_SUCCESS;
  size_t i;

  for (i = 0; i < sizeof steps / sizeof steps[0]; i++) {
    if (!ChangeServiceConfig2W(service, steps[i].level, steps[i].info)) {
      *failed = steps[i].call;
      return GetLastError();
    }
  }
  if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
          access_list, SDDL_REVISION_1, &descriptor, NULL)) {
    *failed = "ConvertStringSecurityDescriptorToSecurityDescriptorW";
    return GetLastError();
  }
  if (!SetServiceObjectSecurity(service, DACL_SECURITY_INFORMATION,
                                descriptor)) {
    *failed = "SetServiceObjectSecurity";
    error = GetLastError();
  }
  LocalFree(descriptor);
  return error;
}

unsigned long nn_service_install_devices(const wchar_t *name,
                                         const wchar_t *display_name,
                                         const wchar_t *description,
                                         const wchar_t *command,
                                         const wchar_t *access_list,
                                         int *created, const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  unsigned long error;

  *created = 0;
  *failed = NULL;
  error = open_manager(SC_MANAGER_CONNECT | SC_MANAGER_CREATE_SERVICE,
                       &manager, failed);
  if (error != ERROR_SUCCESS) {
    return error;
  }
  service = CreateServiceW(manager, name, display_name, DEVICES_INSTALL_ACCESS,
                           SERVICE_WIN32_OWN_PROCESS, SERVICE_DEMAND_START,
                           SERVICE_ERROR_NORMAL, command, NULL, NULL, NULL,
                           NULL, NULL);
  if (service != NULL) {
    *created = 1;
  } else if (GetLastError() == ERROR_SERVICE_EXISTS) {
    service = OpenServiceW(manager, name, DEVICES_INSTALL_ACCESS);
    if (service == NULL) {
      *failed = "OpenServiceW";
      error = GetLastError();
    } else if (!ChangeServiceConfigW(service, SERVICE_WIN32_OWN_PROCESS,
                                     SERVICE_DEMAND_START, SERVICE_ERROR_NORMAL,
                                     command, NULL, NULL, NULL,
                                     DEVICES_ACCOUNT, NULL, display_name)) {
      *failed = "ChangeServiceConfigW";
      error = GetLastError();
    }
  } else {
    *failed = "CreateServiceW";
    error = GetLastError();
  }
  if (error == ERROR_SUCCESS) {
    error = configure_devices_service(service, description, access_list,
                                      failed);
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_command(const wchar_t *name, wchar_t **command,
                                 const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  /* The union aligns the buffer for the structure at its start. */
  union {
    QUERY_SERVICE_CONFIGW config;
    BYTE bytes[QUERY_CONFIG_BYTES];
  } buffer;
  DWORD needed = 0;
  size_t chars;
  unsigned long error;

  *command = NULL;
  *failed = NULL;
  error = open_service(name, SERVICE_QUERY_CONFIG, &manager, &service, failed);
  if (error == ERROR_SUCCESS &&
      !QueryServiceConfigW(service, &buffer.config, sizeof buffer, &needed)) {
    *failed = "QueryServiceConfigW";
    error = GetLastError();
  }
  if (error == ERROR_SUCCESS) {
    chars = wcslen(buffer.config.lpBinaryPathName) + 1;
    *command = LocalAlloc(LMEM_FIXED, chars * sizeof(WCHAR));
    if (*command == NULL) {
      *failed = "LocalAlloc";
      error = GetLastError();
    } else {
      memcpy(*command, buffer.config.lpBinaryPathName, chars * sizeof(WCHAR));
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_set_start_type(const wchar_t *name,
                                        unsigned long start,
                                        unsigned long *before,
                                        const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  /* The union aligns the buffer for the structure at its start. */
  union {
    QUERY_SERVICE_CONFIGW config;
    BYTE bytes[QUERY_CONFIG_BYTES];
  } buffer;
  DWORD needed = 0;
  unsigned long error;

  *before = start;
  *failed = NULL;
  error = open_service(name, SERVICE_QUERY_CONFIG | SERVICE_CHANGE_CONFIG,
                       &manager, &service, failed);
  if (error == ERROR_SUCCESS &&
      !QueryServiceConfigW(service, &buffer.config, sizeof buffer, &needed)) {
    *failed = "QueryServiceConfigW";
    error = GetLastError();
  }
  if (error == ERROR_SUCCESS) {
    *before = buffer.config.dwStartType;
    if (!ChangeServiceConfigW(service, SERVICE_NO_CHANGE, start,
                              SERVICE_NO_CHANGE, NULL, NULL, NULL, NULL, NULL,
                              NULL, NULL) &&
        GetLastError() != ERROR_SERVICE_MARKED_FOR_DELETE) {
      *failed = "ChangeServiceConfigW";
      error = GetLastError();
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_stop(const wchar_t *name, unsigned long timeout_ms,
                              int *ran, const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  SERVICE_STATUS status;
  ULONGLONG deadline;
  int asked = 0;
  int stopped = 0;
  unsigned long error;

  *ran = 0;
  *failed = NULL;
  error = open_service(name, SERVICE_STOP | SERVICE_QUERY_STATUS, &manager,
                       &service, failed);
  deadline = GetTickCount64() + timeout_ms;
  while (error == ERROR_SUCCESS && !stopped) {
    if (!QueryServiceStatus(service, &status)) {
      *failed = "QueryServiceStatus";
      error = GetLastError();
    } else if (status.dwCurrentState == SERVICE_STOPPED) {
      stopped = 1;
    } else if (!asked && (status.dwControlsAccepted & SERVICE_ACCEPT_STOP)) {
      /* A service that is starting accepts no control until it says it
       * does, so it is asked once it accepts one.  One that stopped, or
       * changed state, since the status was read is read again: it either
       * is stopped now, or accepts the control or does not as its new
       * state says. */
      if (ControlService(service, SERVICE_CONTROL_STOP, &status)) {
        asked = 1;
      } else if (GetLastError() != ERROR_SERVICE_NOT_ACTIVE &&
                 GetLastError() != ERROR_SERVICE_CANNOT_ACCEPT_CTRL) {
        *failed = "ControlService";
        error = GetLastError();
      }
    }
    if (error == ERROR_SUCCESS && !stopped) {
      *ran = 1;
      if (GetTickCount64() >= deadline) {
        error = ERROR_TIMEOUT;
      } else {
        Sleep(STOP_POLL_MS);
      }
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_admin_start(const wchar_t *name,
                                     unsigned long timeout_ms,
                                     unsigned long *win32_code,
                                     unsigned long *specific_code,
                                     const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  SERVICE_STATUS status;
  ULONGLONG deadline;
  int asked = 0;
  int running = 0;
  unsigned long error;

  *win32_code = 0;
  *specific_code = 0;
  *failed = NULL;
  error = open_service(name, SERVICE_START | SERVICE_QUERY_STATUS, &manager,
                       &service, failed);
  deadline = GetTickCount64() + timeout_ms;
  while (error == ERROR_SUCCESS && !running) {
    if (!QueryServiceStatus(service, &status)) {
      *failed = "QueryServiceStatus";
      error = GetLastError();
    } else if (status.dwCurrentState == SERVICE_RUNNING) {
      running = 1;
    } else if (status.dwCurrentState == SERVICE_STOPPED && asked) {
      *win32_code = status.dwWin32ExitCode;
      *specific_code = status.dwServiceSpecificExitCode;
      error = ERROR_SERVICE_NOT_ACTIVE;
    } else if (GetTickCount64() >= deadline) {
      error = ERROR_TIMEOUT;
    } else if (status.dwCurrentState == SERVICE_STOPPED) {
      if (StartServiceW(service, 0, NULL)) {
        asked = 1;
      } else {
        error = GetLastError();
        if (error == ERROR_SERVICE_ALREADY_RUNNING) {
          /* Something else started it since, or the process of the stopped
           * service has yet to end: the status says which. */
          error = ERROR_SUCCESS;
          Sleep(RUN_POLL_MS);
        } else {
          *failed = "StartServiceW";
        }
      }
    } else {
      Sleep(RUN_POLL_MS);
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_run(const wchar_t *name, unsigned long timeout_ms,
                             unsigned long *win32_code,
                             unsigned long *specific_code,
                             const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  SERVICE_STATUS status;
  ULONGLONG deadline;
  int stopped = 0;
  unsigned long error;

  *win32_code = 0;
  *specific_code = 0;
  *failed = NULL;
  error = open_service(name, SERVICE_START | SERVICE_QUERY_STATUS, &manager,
                       &service, failed);
  deadline = GetTickCount64() + timeout_ms;
  /* A service that is running already, as another start of it made it, is
   * waited for as one this started. */
  if (error == ERROR_SUCCESS && !StartServiceW(service, 0, NULL) &&
      GetLastError() != ERROR_SERVICE_ALREADY_RUNNING) {
    *failed = "StartServiceW";
    error = GetLastError();
  }
  while (error == ERROR_SUCCESS && !stopped) {
    if (!QueryServiceStatus(service, &status)) {
      *failed = "QueryServiceStatus";
      error = GetLastError();
    } else if (status.dwCurrentState == SERVICE_STOPPED) {
      *win32_code = status.dwWin32ExitCode;
      *specific_code = status.dwServiceSpecificExitCode;
      stopped = 1;
    } else if (GetTickCount64() >= deadline) {
      error = ERROR_TIMEOUT;
    } else {
      Sleep(RUN_POLL_MS);
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_admin_running(const wchar_t *name, int *running,
                                       const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  SERVICE_STATUS status;
  unsigned long error;

  *running = 0;
  *failed = NULL;
  error = open_service(name, SERVICE_QUERY_STATUS, &manager, &service, failed);
  if (error == ERROR_SUCCESS) {
    if (QueryServiceStatus(service, &status)) {
      *running = status.dwCurrentState != SERVICE_STOPPED;
    } else {
      *failed = "QueryServiceStatus";
      error = GetLastError();
    }
  }
  close_service(manager, service);
  return error;
}

unsigned long nn_service_installed(const wchar_t *name, int *installed,
                                   const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  unsigned long error;

  *failed = NULL;
  error = open_service(name, SERVICE_QUERY_STATUS, &manager, &service, failed);
  /* Only an account that is signed in at the machine may open the service,
   * and the refusal of any other says that it is there.  One that the Service
   * Control Manager itself refuses is a sandboxed process's, which the
   * service does not serve. */
  *installed = service != NULL ||
               (manager != NULL && error == ERROR_ACCESS_DENIED);
  close_service(manager, service);
  if (error == ERROR_ACCESS_DENIED || error == ERROR_SERVICE_DOES_NOT_EXIST) {
    return ERROR_SUCCESS;
  }
  return error;
}

unsigned long nn_service_delete(const wchar_t *name, const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  unsigned long error;

  *failed = NULL;
  error = open_service(name, DELETE, &manager, &service, failed);
  if (error == ERROR_SUCCESS && !DeleteService(service) &&
      GetLastError() != ERROR_SERVICE_MARKED_FOR_DELETE) {
    *failed = "DeleteService";
    error = GetLastError();
  }
  close_service(manager, service);
  return error;
}

/* The registry path of the source NAME's key, in KEY, which holds
 * EVENT_KEY_CHARS.  A name that is empty, too long, or holds a path
 * separator, which would make the key a subkey of another or none, is
 * ERROR_INVALID_NAME. */
static unsigned long source_key(const wchar_t *name, WCHAR *key) {
  size_t length = wcslen(name);

  if (length == 0 || length > NN_SERVICE_ADMIN_NAME_CHARS ||
      wcschr(name, L'\\') != NULL || wcschr(name, L'/') != NULL) {
    return ERROR_INVALID_NAME;
  }
  memcpy(key, EVENT_SOURCES_KEY, sizeof EVENT_SOURCES_KEY);
  memcpy(key + sizeof EVENT_SOURCES_KEY / sizeof(WCHAR) - 1, name,
         (length + 1) * sizeof(WCHAR));
  return ERROR_SUCCESS;
}

unsigned long nn_event_source_add(const wchar_t *name, const char **failed) {
  WCHAR key[EVENT_KEY_CHARS];
  HKEY source = NULL;
  DWORD types = EVENT_TYPES;
  LONG status;

  *failed = NULL;
  status = (LONG)source_key(name, key);
  if (status != ERROR_SUCCESS) {
    *failed = "the source's name";
    return (unsigned long)status;
  }
  status = RegCreateKeyExW(HKEY_LOCAL_MACHINE, key, 0, NULL,
                           REG_OPTION_NON_VOLATILE, KEY_SET_VALUE, NULL,
                           &source, NULL);
  if (status != ERROR_SUCCESS) {
    *failed = "RegCreateKeyExW";
    return (unsigned long)status;
  }
  status = RegSetValueExW(source, EVENT_MESSAGE_FILE_VALUE, 0, REG_EXPAND_SZ,
                          (const BYTE *)EVENT_MESSAGE_FILE,
                          sizeof EVENT_MESSAGE_FILE);
  if (status != ERROR_SUCCESS) {
    *failed = "RegSetValueExW(EventMessageFile)";
  } else {
    status = RegSetValueExW(source, EVENT_TYPES_VALUE, 0, REG_DWORD,
                            (const BYTE *)&types, sizeof types);
    if (status != ERROR_SUCCESS) {
      *failed = "RegSetValueExW(TypesSupported)";
    }
  }
  RegCloseKey(source);
  return (unsigned long)status;
}

unsigned long nn_event_source_remove(const wchar_t *name,
                                     const char **failed) {
  WCHAR key[EVENT_KEY_CHARS];
  LONG status;

  *failed = NULL;
  status = (LONG)source_key(name, key);
  if (status != ERROR_SUCCESS) {
    *failed = "the source's name";
    return (unsigned long)status;
  }
  status = RegDeleteKeyW(HKEY_LOCAL_MACHINE, key);
  if (status == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  if (status != ERROR_SUCCESS) {
    *failed = "RegDeleteKeyW";
  }
  return (unsigned long)status;
}

unsigned long nn_event_source_present(const wchar_t *name, int *present,
                                      const char **failed) {
  WCHAR key[EVENT_KEY_CHARS];
  HKEY source = NULL;
  LONG status;

  *present = 0;
  *failed = NULL;
  status = (LONG)source_key(name, key);
  if (status != ERROR_SUCCESS) {
    *failed = "the source's name";
    return (unsigned long)status;
  }
  status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, key, 0, KEY_READ, &source);
  if (status == ERROR_SUCCESS) {
    RegCloseKey(source);
    *present = 1;
    return ERROR_SUCCESS;
  }
  if (status == ERROR_FILE_NOT_FOUND) {
    return ERROR_SUCCESS;
  }
  *failed = "RegOpenKeyExW";
  return (unsigned long)status;
}

/* The value NAME of the key PATH under HKEY_LOCAL_MACHINE, in *DATA, which
 * the caller releases with LocalFree, with its registry type in *TYPE.  The
 * value is followed by two NUL characters that it does not own, so a string
 * is terminated whatever the registry held.  ERROR_FILE_NOT_FOUND where the
 * key or the value is not there, with *DATA NULL. */
static unsigned long registry_value(const wchar_t *path, const wchar_t *name,
                                    DWORD *type, WCHAR **data,
                                    const char **failed) {
  HKEY key = NULL;
  DWORD bytes = 0;
  SIZE_T padded;
  LONG status;

  *data = NULL;
  status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, path, 0, KEY_QUERY_VALUE, &key);
  if (status != ERROR_SUCCESS) {
    if (status != ERROR_FILE_NOT_FOUND) {
      *failed = "RegOpenKeyExW";
    }
    return (unsigned long)status;
  }
  status = RegQueryValueExW(key, name, NULL, type, NULL, &bytes);
  if (status == ERROR_SUCCESS && bytes > ENVIRONMENT_VALUE_MAX_BYTES) {
    status = ERROR_INVALID_DATA;
    *failed = "the size of an environment value";
  } else if (status == ERROR_SUCCESS) {
    /* A value of an odd length is rounded up to a whole number of
     * characters, then two zero characters follow, so that a string or the
     * list of strings the value holds ends inside the buffer whatever the
     * registry stored. */
    padded = (SIZE_T)bytes + (bytes % sizeof(WCHAR));
    *data = LocalAlloc(LPTR, padded + 2 * sizeof(WCHAR));
    if (*data == NULL) {
      status = (LONG)GetLastError();
      *failed = "LocalAlloc";
    } else {
      status = RegQueryValueExW(key, name, NULL, type, (LPBYTE)*data, &bytes);
      if (status != ERROR_SUCCESS) {
        *failed = "RegQueryValueExW";
        LocalFree(*data);
        *data = NULL;
      }
    }
  } else if (status != ERROR_FILE_NOT_FOUND) {
    *failed = "RegQueryValueExW";
  }
  RegCloseKey(key);
  return (unsigned long)status;
}

/* A copy of the string S, in *VALUE for the caller to release with
 * LocalFree. */
static unsigned long copy_string(const WCHAR *s, wchar_t **value,
                                 const char **failed) {
  size_t chars = wcslen(s) + 1;

  *value = LocalAlloc(LMEM_FIXED, chars * sizeof(WCHAR));
  if (*value == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  memcpy(*value, s, chars * sizeof(WCHAR));
  return ERROR_SUCCESS;
}

/* What the variable VARIABLE is set to in the multi-string ENTRIES, a list of
 * NAME=value strings ended by an empty one, in *VALUE where it is set, or
 * NULL.  Names compare without regard to case, as Windows compares them. */
static unsigned long entry_value(const WCHAR *entries, const wchar_t *variable,
                                 wchar_t **value, const char **failed) {
  size_t name_chars = wcslen(variable);
  const WCHAR *entry;

  *value = NULL;
  for (entry = entries; *entry != L'\0'; entry += wcslen(entry) + 1) {
    if (wcslen(entry) > name_chars && entry[name_chars] == L'=' &&
        CompareStringOrdinal(entry, (int)name_chars, variable, (int)name_chars,
                             TRUE) == CSTR_EQUAL) {
      return copy_string(entry + name_chars + 1, value, failed);
    }
  }
  return ERROR_SUCCESS;
}

/* The string DATA, a registry value of TYPE REG_SZ or REG_EXPAND_SZ, as a
 * process that is given it sees it: a REG_EXPAND_SZ value has the
 * environment variables it names replaced, as this process knows them. */
static unsigned long string_value(DWORD type, const WCHAR *data,
                                  wchar_t **value, const char **failed) {
  DWORD chars;
  DWORD written;

  if (type == REG_SZ) {
    return copy_string(data, value, failed);
  }
  if (type != REG_EXPAND_SZ) {
    *failed = "the type of the machine's environment value";
    return ERROR_INVALID_DATA;
  }
  chars = ExpandEnvironmentStringsW(data, NULL, 0);
  if (chars == 0) {
    *failed = "ExpandEnvironmentStringsW";
    return GetLastError();
  }
  *value = LocalAlloc(LMEM_FIXED, (SIZE_T)chars * sizeof(WCHAR));
  if (*value == NULL) {
    *failed = "LocalAlloc";
    return GetLastError();
  }
  written = ExpandEnvironmentStringsW(data, *value, chars);
  if (written == 0 || written > chars) {
    DWORD error = written == 0 ? GetLastError() : ERROR_INSUFFICIENT_BUFFER;

    *failed = "ExpandEnvironmentStringsW";
    LocalFree(*value);
    *value = NULL;
    return error;
  }
  return ERROR_SUCCESS;
}

unsigned long nn_service_variable(const wchar_t *service,
                                  const wchar_t *variable, wchar_t **value,
                                  const char **failed) {
  WCHAR path[SERVICE_KEY_CHARS];
  WCHAR *data = NULL;
  DWORD type = REG_NONE;
  size_t service_chars = wcslen(service);
  size_t variable_chars = wcslen(variable);
  unsigned long error;

  *value = NULL;
  *failed = NULL;
  if (service_chars == 0 || service_chars > NN_SERVICE_ADMIN_NAME_CHARS ||
      wcschr(service, L'\\') != NULL || wcschr(service, L'/') != NULL) {
    *failed = "the service's name";
    return ERROR_INVALID_NAME;
  }
  if (variable_chars == 0 || variable_chars > NN_SERVICE_ADMIN_NAME_CHARS) {
    *failed = "the variable's name";
    return ERROR_INVALID_NAME;
  }
  memcpy(path, SERVICES_KEY, sizeof SERVICES_KEY);
  memcpy(path + sizeof SERVICES_KEY / sizeof(WCHAR) - 1, service,
         (service_chars + 1) * sizeof(WCHAR));
  error = registry_value(path, SERVICE_ENVIRONMENT_VALUE, &type, &data, failed);
  if (error == ERROR_SUCCESS && type == REG_MULTI_SZ) {
    error = entry_value(data, variable, value, failed);
  }
  LocalFree(data);
  if (error != ERROR_SUCCESS && error != ERROR_FILE_NOT_FOUND) {
    return error;
  }
  if (*value != NULL) {
    return ERROR_SUCCESS;
  }
  data = NULL;
  error = registry_value(MACHINE_ENVIRONMENT_KEY, variable, &type, &data,
                         failed);
  if (error == ERROR_SUCCESS) {
    error = string_value(type, data, value, failed);
  }
  LocalFree(data);
  return error == ERROR_FILE_NOT_FOUND ? ERROR_SUCCESS : error;
}

#else /* !_WIN32 */

unsigned long nn_service_admin_elevated(int *elevated, const char **failed) {
  *elevated = 0;
  *failed = NULL;
  return NN_SERVICE_ADMIN_NOT_ON_WINDOWS;
}

#endif
