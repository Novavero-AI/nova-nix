/* Administering the daemon's Windows service (Nix.Daemon.ServiceInstall):
 * registering and removing the service with the Service Control Manager,
 * and the Event Log source its messages are written under.  The process
 * that calls these is an administrator's, elevated, but for nn_service_run,
 * which the daemon calls to start the service that gives a build's
 * container its devices, and nn_service_installed, which any user's command
 * calls.  Each other call is a step of an install, an uninstall or an upgrade
 * that the Haskell side orders, so that a step that fails leaves a state the
 * next run of it carries on from.
 *
 * The cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux, so every other platform compiles a
 * stub of nn_service_admin_elevated that answers
 * NN_SERVICE_ADMIN_NOT_ON_WINDOWS; the Haskell side picks the platform's
 * behaviour at compile time and never calls it.  The other calls are
 * declared and defined on Windows alone, the only platform that calls
 * them.  Each answers 0, or the Win32 error code of the call that failed,
 * with *failed naming that call (a static string). */
#ifndef NN_SERVICE_ADMIN_H
#define NN_SERVICE_ADMIN_H

#include <wchar.h>

/* What nn_service_admin_elevated answers where there are no Windows
 * services: the value of Windows' ERROR_CALL_NOT_IMPLEMENTED. */
#define NN_SERVICE_ADMIN_NOT_ON_WINDOWS 120UL

/* Whether this process runs with an administrator's full rights, written
 * to *elevated as 1 or 0: the Administrators group is enabled in its token,
 * as it is in an elevated token and not in the filtered one an
 * administrator's process runs with until it is approved. */
unsigned long nn_service_admin_elevated(int *elevated, const char **failed);

#ifdef _WIN32

/* Have the Administrators group own what this process makes from now on, where
 * no owner is named: an administrator's token can name the administrator's own
 * account, whose file the service does not trust as its program.  The process
 * is elevated, since only then may the group be its token's owner. */
unsigned long nn_service_admin_own(const char **failed);

/* The privileges the token of a service that starts builds as build
 * accounts (Nix.Builder.BuildUser) keeps, as a multi-string: each name ends
 * with a NUL and the list with another, the one the literal's own
 * terminator makes.  They are the one every service keeps, which lets a
 * process reach a file below a directory it cannot list, the two that start
 * a process as another account, and the one that creates a symbolic link,
 * which the service needs to store a path that holds a symbolic link.  The
 * service holds that privilege disabled, and no build account's token has
 * it.  The list names no SeImpersonatePrivilege, which a service holds
 * unless its required privileges leave it out.  The install registers the
 * service with all four, and the Windows sandbox tests
 * (test/cbits/nn_test_sandbox_windows.c) register theirs with the same, so
 * that what they show of a build slot's start is shown under exactly the
 * privileges the installed service has. */
#define NN_SERVICE_PRIVILEGES                                                \
  L"SeChangeNotifyPrivilege\0SeAssignPrimaryTokenPrivilege\0"                \
  L"SeIncreaseQuotaPrivilege\0SeCreateSymbolicLinkPrivilege\0"

/* The service's name in a registry key, as the Event Log source's is, and
 * in the Service Control Manager's database, is at most this many UTF-16
 * units; a name with a path separator in it names no such key. */
#define NN_SERVICE_ADMIN_NAME_CHARS 256

/* Register the service NAME, or where one of that name exists, change it
 * to what this registers.  It is a service of a process of its own that
 * starts at boot, delayed until the system has settled, and, while it is
 * stopped, when a client opens the named pipe PIPE, a name without the path
 * before it.  It runs COMMAND as the account ACCOUNT, which has no password
 * because it is a virtual account, and has the display name DISPLAY_NAME and
 * the description DESCRIPTION.  Its security identifier is in its token
 * whatever the account, its token keeps the privileges NN_SERVICE_PRIVILEGES
 * names and no other, and a service that fails, or stops with an error, is
 * started again after a delay that grows over its first failures, the last
 * of which the Service Control Manager repeats for each failure after them,
 * counting from none again after a day with none (the delays and the
 * period are the RESTART_*_DELAY_MS and FAILURE_RESET_SECONDS in
 * nn_service_admin.c).  *created is 1 where the service was made and 0
 * where it existed.  The service is not started.  A change to a service
 * that runs takes effect when it next starts.  The service is disabled until
 * the rest is set, so a failure leaves it disabled. */
unsigned long nn_service_install(const wchar_t *name,
                                 const wchar_t *display_name,
                                 const wchar_t *description,
                                 const wchar_t *command,
                                 const wchar_t *account,
                                 const wchar_t *pipe, int *created,
                                 const char **failed);

/* Register the service NAME that gives a build's container the access to
 * the devices (Nix.Builder.Devices), or where one of that name exists,
 * change it to what this registers.  It is a service of a process of its
 * own that starts only when it is asked to, runs COMMAND as LocalSystem, and
 * has the display name DISPLAY_NAME and the description DESCRIPTION.  Its
 * token keeps the privilege to be told of changes to files and no other,
 * and its access list is the SDDL string ACCESS_LIST, which says who may
 * start it and read its status.  *created is 1 where the service was made
 * and 0 where it existed.  The service is not started. */
unsigned long nn_service_install_devices(const wchar_t *name,
                                         const wchar_t *display_name,
                                         const wchar_t *description,
                                         const wchar_t *command,
                                         const wchar_t *access_list,
                                         int *created, const char **failed);

/* Start the service NAME and wait, for at most TIMEOUT_MS milliseconds,
 * until it has stopped, then write the exit code it reported to
 * *WIN32_CODE and its service-specific exit code to *SPECIFIC_CODE.  A
 * service that is running already is waited for.  The process needs only the
 * right to start the service and to read its status, which is all the
 * daemon's account holds on the devices service.  ERROR_TIMEOUT for one that
 * has not stopped within the time, with *failed NULL. */
unsigned long nn_service_run(const wchar_t *name, unsigned long timeout_ms,
                             unsigned long *win32_code,
                             unsigned long *specific_code,
                             const char **failed);

/* The command line the service NAME is registered with, written to
 * *command for the caller to release with LocalFree.
 * ERROR_SERVICE_DOES_NOT_EXIST where there is no such service. */
unsigned long nn_service_command(const wchar_t *name, wchar_t **command,
                                 const char **failed);

/* Give the service NAME the start type START, SERVICE_DISABLED or another of
 * CreateServiceW's, and answer the one it had in *BEFORE.  A service that runs
 * is left running.  One that is marked for deletion takes no start type and is
 * not started again, which is no failure.  ERROR_SERVICE_DOES_NOT_EXIST where
 * there is no such service. */
unsigned long nn_service_set_start_type(const wchar_t *name,
                                        unsigned long start,
                                        unsigned long *before,
                                        const char **failed);

/* Stop the service NAME and wait, for at most TIMEOUT_MS milliseconds,
 * until it has.  A service that is starting accepts no stop until it
 * reports that it does, so it is asked once it accepts one, within the
 * same time.  0 for a service that is stopped, as one that was asked to is,
 * and ERROR_TIMEOUT for one that is not within the time: *failed is NULL
 * for it.  ERROR_SERVICE_DOES_NOT_EXIST where there is no such service.
 * Where this answers 0, *ran is 1 for a service that was not stopped when its
 * status was first read, and 0 for one that was. */
unsigned long nn_service_stop(const wchar_t *name, unsigned long timeout_ms,
                              int *ran, const char **failed);

/* Start the service NAME and wait, for at most TIMEOUT_MS milliseconds, until
 * it says that it runs.  0 for one that does, as one that ran already is, and
 * one that is stopping is started once it has stopped.
 * ERROR_SERVICE_NOT_ACTIVE for one that stopped as it started, with the exit
 * code it reported in *WIN32_CODE and its service-specific exit code in
 * *SPECIFIC_CODE, and ERROR_TIMEOUT for one that does not run within the time:
 * *failed is NULL for both. */
unsigned long nn_service_admin_start(const wchar_t *name,
                                     unsigned long timeout_ms,
                                     unsigned long *win32_code,
                                     unsigned long *specific_code,
                                     const char **failed);

/* Whether the service NAME is not stopped, written to *running as 1 or 0: a
 * service that is starting or stopping is running here, as a stop of it has
 * something to wait for.  Nothing is changed.  ERROR_SERVICE_DOES_NOT_EXIST
 * where there is no such service. */
unsigned long nn_service_admin_running(const wchar_t *name, int *running,
                                       const char **failed);

/* Whether the service NAME is installed, written to *installed as 1 or 0,
 * for any account; 0 for a process that may not ask the Service Control
 * Manager.  Nothing is changed. */
unsigned long nn_service_installed(const wchar_t *name, int *installed,
                                   const char **failed);

/* Delete the service NAME from the Service Control Manager's database,
 * which Windows does once the service has stopped and every handle to it is
 * closed.  A service already marked for deletion is deleted.
 * ERROR_SERVICE_DOES_NOT_EXIST where there is no such service. */
unsigned long nn_service_delete(const wchar_t *name, const char **failed);

/* What the service NAME is started with as the variable VARIABLE, written to
 * *value for the caller to release with LocalFree, or NULL where it is
 * set in neither place: the value of the service's own Environment, a list
 * of NAME=value strings in its registry key, which takes the place of the
 * machine's, or the machine's, in the Session Manager's Environment key,
 * where a REG_EXPAND_SZ value has the variables it names replaced as this
 * process knows them.  A variable is compared by name without regard to
 * case.  This is the registry as it stands now, and not the environment of a
 * service that is running, which the Service Control Manager made when it
 * started it. */
unsigned long nn_service_variable(const wchar_t *name,
                                  const wchar_t *variable, wchar_t **value,
                                  const char **failed);

/* Register the Event Log source NAME in the Application log, with the
 * message file that gives event 1, the one id nn_service_log writes, its
 * insertion string alone as its message, so that the event viewer shows
 * what the service wrote and no note that the source has no description.
 * A source already registered is registered again. */
unsigned long nn_event_source_add(const wchar_t *name, const char **failed);

/* Remove the Event Log source NAME.  A source that is not registered is
 * removed. */
unsigned long nn_event_source_remove(const wchar_t *name, const char **failed);

/* Whether the Event Log source NAME is registered, written to *present as 1
 * or 0, so that a caller can tell whether nn_event_source_remove has a source
 * to remove.  Nothing is changed. */
unsigned long nn_event_source_present(const wchar_t *name, int *present,
                                      const char **failed);

#endif

#endif
