/* The daemon as a Windows service (Nix.Daemon.Service): the process's
 * connection to the Service Control Manager, the state it reports to it,
 * the stop and shutdown requests it receives, and the Application event log
 * it writes to.  The dispatcher runs on a thread of this file's own, which
 * is also the thread the Service Control Manager's control requests are
 * handled on, and the service's main function runs on a thread the
 * dispatcher makes, so no Haskell code ever runs on either: they touch this
 * file's state and kernel events alone.  One service runs in a process, and
 * the process connects to the Service Control Manager once, so its state is
 * the file's.
 *
 * The cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux, so every other platform compiles a
 * stub of nn_service_start that answers NN_SERVICE_NOT_A_SERVICE; the
 * Haskell side picks the platform's behaviour at compile time and never
 * calls it.  The other calls are declared and defined on Windows alone,
 * the only platform that calls them. */
#ifndef NN_SERVICE_H
#define NN_SERVICE_H

#include <wchar.h>

/* What nn_service_start answers where the Service Control Manager did not
 * start this process, as when a user runs it in a console: the value of
 * Windows' ERROR_FAILED_SERVICE_CONTROLLER_CONNECT. */
#define NN_SERVICE_NOT_A_SERVICE 1063UL

/* Connect this process to the Service Control Manager as the service NAME
 * and wait until it has started the service, which it has reported as
 * starting by then.  NAME is the dispatch table's, which the Service Control
 * Manager ignores for a service with a process of its own, and the event
 * source nn_service_log writes under.  STOP_WAIT_MS is how long, in
 * milliseconds, the Service Control Manager is told to wait for the service
 * to stop once it is asked to, which the caller works out from the time a
 * stop takes (Nix.Daemon.Service.stopWaitSeconds).  A process connects
 * once, as Windows allows no more.  Answers
 *   0 once the service has started;
 *   NN_SERVICE_NOT_A_SERVICE where the Service Control Manager did not
 *     start this process, and for every later call, without connecting
 *     again;
 *   ERROR_SERVICE_ALREADY_RUNNING for a call while a service runs, after
 *     one has run, or after a connection failed in another way;
 *   ERROR_INVALID_NAME for a name that is empty or longer than 256
 *     characters;
 *   or the Win32 error code of the step that failed.
 * Where it answers anything but 0 the service is not running: one whose
 * start failed after its control handler was registered has been reported
 * stopped, with the error as its exit code, and the connection has ended, bar one that does not end
 * within ten seconds, which is left to end by itself. */
unsigned long nn_service_start(const wchar_t *name, unsigned long stop_wait_ms);

#ifdef _WIN32

/* Report the service as running, accepting stop and shutdown requests.
 * Answers 0, or the Win32 error code of the report that failed,
 * ERROR_SERVICE_NOT_ACTIVE where no service has started. */
unsigned long nn_service_running(void);

/* Wait until the service is asked to stop, by a stop request or a system
 * shutdown, or until nn_service_work_ended.  Answers 0 once the work has
 * ended, and 1 for a request to stop, which the wait failing also counts
 * as, since a service that cannot hear its requests is not one to leave
 * running. */
int nn_service_wait_stop(void);

/* Say that the work the service does has ended, which ends
 * nn_service_wait_stop. */
void nn_service_work_ended(void);

/* What nn_service_stopped answers where the dispatcher did not return in
 * time: the value of Windows' ERROR_TIMEOUT. */
#define NN_SERVICE_JOIN_TIMEOUT 1460UL

/* Report the service as stopped, with WIN32_CODE as its exit code and
 * SPECIFIC_CODE as its service-specific exit code, which Windows reads only
 * where the exit code is ERROR_SERVICE_SPECIFIC_ERROR (1066), and wait for
 * the dispatcher to return, which closes the connection to the Service
 * Control Manager.  A request to stop is reported as pending first, by the thread
 * that reports the service stopped, so the report that the service has
 * stopped is the one report after it and comes once.  The Service Control
 * Manager may end the process once the service is reported stopped, so
 * everything the service does, the event log included, comes first.
 * Answers 0, the Win32 error code of the report that the service has
 * stopped where that failed, or the code of the step that failed:
 * NN_SERVICE_JOIN_TIMEOUT where the dispatcher did not return in time, in
 * which case what it uses is left open. */
unsigned long nn_service_stopped(unsigned long win32_code,
                                 unsigned long specific_code);

/* The levels nn_service_log reports a message at, as the event log's
 * information, warning and error types. */
enum nn_service_log_level {
  NN_SERVICE_LOG_INFORMATION = 0,
  NN_SERVICE_LOG_WARNING = 1,
  NN_SERVICE_LOG_ERROR = 2
};

/* Write MESSAGE to the Application event log as the event source
 * nn_service_start was given, at LEVEL, as event 1 with the message its
 * one string.  The message file the service's install registers for the
 * source renders that id as its one string, so the event viewer shows the
 * message as written; a source nothing registered, as one a service run by
 * hand has, shows it after a note that the source has no description.  A
 * message the log does not take is dropped, as a logger drops one it
 * cannot deliver. */
void nn_service_log(int level, const wchar_t *message);

#endif

#endif
