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

/* The largest a service's configuration, QUERY_SERVICE_CONFIGW and the
 * strings it points into, can be, as QueryServiceConfig documents. */
#define QUERY_CONFIG_BYTES 8192

/* The privileges the service's token keeps, as a multi-string: each name
 * ends with a NUL and the list with another, the one the literal's own
 * terminator makes.  Without a list the Service Control Manager gives the
 * token every privilege a service has by default, SeImpersonatePrivilege
 * and SeCreateGlobalPrivilege among them; with one, the token keeps these
 * alone.  The daemon reads a client's identity from the pipe without
 * acting as the client, which needs none of the default privileges.
 * SeChangeNotifyPrivilege, which lets a process reach a file below a
 * directory it cannot list, is the one it keeps. */
#define SERVICE_PRIVILEGES L"SeChangeNotifyPrivilege\0"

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

unsigned long nn_service_admin_elevated(int *elevated, const char **failed) {
  SID_IDENTIFIER_AUTHORITY authority = SECURITY_NT_AUTHORITY;
  PSID administrators = NULL;
  BOOL member = FALSE;
  unsigned long error = ERROR_SUCCESS;

  *elevated = 0;
  *failed = NULL;
  if (!AllocateAndInitializeSid(&authority, 2, SECURITY_BUILTIN_DOMAIN_RID,
                                DOMAIN_ALIAS_RID_ADMINS, 0, 0, 0, 0, 0, 0,
                                &administrators)) {
    *failed = "AllocateAndInitializeSid";
    return GetLastError();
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
 * keeps, and what the Service Control Manager does when it fails. */
static unsigned long configure_service(SC_HANDLE service,
                                       const wchar_t *description,
                                       const char **failed) {
  SC_ACTION restarts[] = {{SC_ACTION_RESTART, RESTART_FIRST_DELAY_MS},
                          {SC_ACTION_RESTART, RESTART_SECOND_DELAY_MS},
                          {SC_ACTION_RESTART, RESTART_LATER_DELAY_MS}};
  SERVICE_DESCRIPTIONW described = {(LPWSTR)description};
  SERVICE_DELAYED_AUTO_START_INFO delayed = {TRUE};
  SERVICE_SID_INFO sid_info = {SERVICE_SID_TYPE_UNRESTRICTED};
  SERVICE_REQUIRED_PRIVILEGES_INFOW privileges = {(LPWSTR)SERVICE_PRIVILEGES};
  SERVICE_FAILURE_ACTIONSW failures = {FAILURE_RESET_SECONDS, NULL, NULL,
                                       sizeof restarts / sizeof restarts[0],
                                       restarts};
  /* Without the flag a service counts as failed only when it ends without
   * saying it has stopped, and one that stops with an error, as a daemon
   * that cannot start does, is not restarted. */
  SERVICE_FAILURE_ACTIONS_FLAG on_error = {TRUE};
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
       "ChangeServiceConfig2W(failure actions on error)"}};
  size_t i;

  for (i = 0; i < sizeof steps / sizeof steps[0]; i++) {
    if (!ChangeServiceConfig2W(service, steps[i].level, steps[i].info)) {
      *failed = steps[i].call;
      return GetLastError();
    }
  }
  return ERROR_SUCCESS;
}

unsigned long nn_service_install(const wchar_t *name,
                                 const wchar_t *display_name,
                                 const wchar_t *description,
                                 const wchar_t *command,
                                 const wchar_t *account, int *created,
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
                           SERVICE_WIN32_OWN_PROCESS, SERVICE_AUTO_START,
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
                   service, SERVICE_WIN32_OWN_PROCESS, SERVICE_AUTO_START,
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
    error = configure_service(service, description, failed);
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

unsigned long nn_service_stop(const wchar_t *name, unsigned long timeout_ms,
                              const char **failed) {
  SC_HANDLE manager = NULL;
  SC_HANDLE service = NULL;
  SERVICE_STATUS status;
  ULONGLONG deadline;
  int asked = 0;
  int stopped = 0;
  unsigned long error;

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

#else /* !_WIN32 */

unsigned long nn_service_admin_elevated(int *elevated, const char **failed) {
  *elevated = 0;
  *failed = NULL;
  return NN_SERVICE_ADMIN_NOT_ON_WINDOWS;
}

#endif
