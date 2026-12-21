#include "nn_service.h"

#ifdef _WIN32

#include <string.h>
#include <windows.h>

/* The header's NN_SERVICE_NOT_A_SERVICE is the error the dispatcher answers
 * a process the Service Control Manager did not start with, and its
 * NN_SERVICE_JOIN_TIMEOUT the one finish answers a dispatcher that does not
 * return; the size of each array is negative, which does not compile, where
 * the value is not the one the header says. */
#define SAME_ERROR (ERROR_FAILED_SERVICE_CONTROLLER_CONNECT == NN_SERVICE_NOT_A_SERVICE)
typedef char not_a_service_is_the_dispatchers_error[SAME_ERROR ? 1 : -1];
#define SAME_TIMEOUT (ERROR_TIMEOUT == NN_SERVICE_JOIN_TIMEOUT)
typedef char join_timeout_is_error_timeout[SAME_TIMEOUT ? 1 : -1];

/* The longest a service's name can be, in UTF-16 units, as the Service
 * Control Manager takes one. */
#define SERVICE_NAME_CHARS 256

/* How long, in milliseconds, the Service Control Manager is told to wait
 * for the service to start before it counts it as hung, as the wait hint of
 * the pending state it reports.  Its own default wait for a start is 30
 * seconds.  The wait for a stop is the one nn_service_start is given. */
#define START_WAIT_HINT_MS 30000

/* The check point of a pending state: the service reports each pending
 * state once and makes no progress to report in it. */
#define PENDING_CHECK_POINT 1

/* How long, in milliseconds, nn_service_stopped waits for the dispatcher
 * to return once the service is reported stopped.  The Service Control
 * Manager may end the process at any time after that report, so the wait
 * is bounded. */
#define DISPATCHER_JOIN_MS 10000

/* The controls the running service accepts. */
#define ACCEPTED_CONTROLS (SERVICE_ACCEPT_STOP | SERVICE_ACCEPT_SHUTDOWN)

/* The one event id every message is written under: the message file the
 * install registers for the event source renders it as the event's one
 * string, so ids need no text of their own. */
#define EVENT_ID 1

/* Where the process stands as to the one call it may make to
 * StartServiceCtrlDispatcherW: a second call fails with
 * ERROR_SERVICE_ALREADY_RUNNING, whatever the first answered, so what the
 * first found is remembered.  Fresh is before the call, and busy while a
 * service starts, runs or stops.  A console is a process the Service
 * Control Manager did not start, which every later start answers as the
 * first did without calling again.  Spent is a process that has run a
 * service, or whose call failed in another way, and takes no other. */
enum { PHASE_FRESH = 0, PHASE_BUSY, PHASE_CONSOLE, PHASE_SPENT };

/* The service as it runs.  The name is the dispatch table's and the event
 * source's.  Five manual-reset events carry what the threads tell one
 * another: that the service has started or failed to, that it was asked to
 * stop, that the work it does has ended, that it may report itself
 * stopped, and that it has made that report.  start_error is what started says of the start, exit_win32 and
 * exit_specific the exit code of the stop, and stopped_error the result of
 * the report that the service has stopped, which only service_main makes.
 * stop_wait_hint is the wait the report that the service is stopping tells
 * the Service Control Manager to allow, which nn_service_start is given.
 * Three kinds of thread meet here: the callers of nn_service_*, the
 * dispatcher thread this file makes, on which the Service Control Manager
 * calls service_control, and the thread the dispatcher makes for
 * service_main. */
static wchar_t service_name[SERVICE_NAME_CHARS + 1];
static LONG volatile phase;
static HANDLE dispatcher;
static HANDLE started;
static HANDLE stop_requested;
static HANDLE work_ended;
static HANDLE released;
static HANDLE reported;
static SERVICE_STATUS_HANDLE status_handle;
static DWORD start_error;
static DWORD exit_win32;
static DWORD exit_specific;
static DWORD stopped_error;
static DWORD stop_wait_hint;

/* Set EVENT, one of the events above.  SetEvent fails only for a handle
 * that is no event, which none of these is while it is open. */
static void set_event(HANDLE event) { (void)SetEvent(event); }

/* Report the service's STATE to the Service Control Manager, with WAIT_HINT
 * where the state is pending, and the exit code of the stop where it is
 * stopped.  Only the running service takes controls, as a service that is
 * starting or stopping is not to be handed one.  Answers 0, or the Win32
 * error code of the report. */
static DWORD report_status(DWORD state, DWORD wait_hint) {
  SERVICE_STATUS status;
  int pending = state == SERVICE_START_PENDING || state == SERVICE_STOP_PENDING;
  int stopped = state == SERVICE_STOPPED;

  if (status_handle == NULL) {
    return ERROR_SERVICE_NOT_ACTIVE;
  }
  memset(&status, 0, sizeof status);
  status.dwServiceType = SERVICE_WIN32_OWN_PROCESS;
  status.dwCurrentState = state;
  status.dwControlsAccepted = state == SERVICE_RUNNING ? ACCEPTED_CONTROLS : 0;
  status.dwWin32ExitCode = stopped ? exit_win32 : NO_ERROR;
  status.dwServiceSpecificExitCode = stopped ? exit_specific : 0;
  status.dwCheckPoint = pending ? PENDING_CHECK_POINT : 0;
  status.dwWaitHint = pending ? wait_hint : 0;
  return SetServiceStatus(status_handle, &status) ? NO_ERROR : GetLastError();
}

/* Answer a control the Service Control Manager sends, on the dispatcher
 * thread.  A stop or a shutdown is told to the service and answered with
 * NO_ERROR, as a handler of either must; the handler reports no state of
 * its own, so that the reports of the stop, pending then stopped, come in
 * order from service_main alone, the stopped one once. */
static DWORD WINAPI service_control(DWORD control, DWORD type, LPVOID data,
                                    LPVOID context) {
  (void)type;
  (void)data;
  (void)context;
  switch (control) {
  case SERVICE_CONTROL_STOP:
  case SERVICE_CONTROL_SHUTDOWN:
    set_event(stop_requested);
    return NO_ERROR;
  case SERVICE_CONTROL_INTERROGATE:
    return NO_ERROR;
  default:
    return ERROR_CALL_NOT_IMPLEMENTED;
  }
}

/* Hold the service until nn_service_stopped has recorded how it ended,
 * reporting the service as stopping first where it was asked to stop.
 * Answers 0, or the Win32 error code of the wait that failed. */
static DWORD await_release(void) {
  HANDLE events[2];
  DWORD woken;

  events[0] = stop_requested;
  events[1] = released;
  woken = WaitForMultipleObjects(2, events, FALSE, INFINITE);
  if (woken == WAIT_OBJECT_0) {
    (void)report_status(SERVICE_STOP_PENDING, stop_wait_hint);
    return WaitForSingleObject(released, INFINITE) == WAIT_OBJECT_0
               ? NO_ERROR
               : GetLastError();
  }
  return woken == WAIT_OBJECT_0 + 1 ? NO_ERROR : GetLastError();
}

/* The service's main function, which the dispatcher starts on a thread of
 * its own as the Service Control Manager starts the service.  It registers
 * the control handler under the name the Service Control Manager gave it,
 * reports the service as starting, tells nn_service_start, and holds the
 * service until nn_service_stopped has recorded how it ended, which it then
 * reports, once: the first report that the service has stopped closes the
 * connection the reports go over.  A step of the start that fails after the
 * handler is registered enters the stopped state with the error as its exit
 * code, so that the dispatcher can return. */
static VOID WINAPI service_main(DWORD argc, LPWSTR *argv) {
  const wchar_t *registered =
      argc > 0 && argv[0] != NULL ? argv[0] : service_name;
  DWORD error;

  status_handle =
      RegisterServiceCtrlHandlerExW(registered, service_control, NULL);
  if (status_handle == NULL) {
    start_error = GetLastError();
    set_event(started);
    return;
  }
  start_error = report_status(SERVICE_START_PENDING, START_WAIT_HINT_MS);
  set_event(started);
  if (start_error != NO_ERROR) {
    exit_win32 = start_error;
    stopped_error = report_status(SERVICE_STOPPED, 0);
    set_event(reported);
    return;
  }
  error = await_release();
  if (error != NO_ERROR) {
    exit_win32 = ERROR_SERVICE_SPECIFIC_ERROR;
    exit_specific = error;
  }
  stopped_error = report_status(SERVICE_STOPPED, 0);
  set_event(reported);
}

/* The dispatcher thread: connect to the Service Control Manager, which
 * runs service_main and does not answer until it has returned.  A failure
 * to connect, as a user's console run has, ends the start; so does an
 * answer without service_main having run. */
static DWORD WINAPI dispatcher_main(LPVOID context) {
  SERVICE_TABLE_ENTRYW table[2];
  DWORD error;

  (void)context;
  table[0].lpServiceName = service_name;
  table[0].lpServiceProc = service_main;
  table[1].lpServiceName = NULL;
  table[1].lpServiceProc = NULL;
  if (!StartServiceCtrlDispatcherW(table)) {
    error = GetLastError();
    start_error = error;
    set_event(started);
    return error;
  }
  if (WaitForSingleObject(started, 0) != WAIT_OBJECT_0) {
    start_error = ERROR_SERVICE_NOT_ACTIVE;
    set_event(started);
  }
  return NO_ERROR;
}

/* Close a handle this file opened, once. */
static void close_handle(HANDLE *handle) {
  if (*handle != NULL) {
    CloseHandle(*handle);
    *handle = NULL;
  }
}

/* Close everything the service holds. */
static void close_all(void) {
  close_handle(&dispatcher);
  close_handle(&started);
  close_handle(&stop_requested);
  close_handle(&work_ended);
  close_handle(&released);
  close_handle(&reported);
  status_handle = NULL;
}

/* Wait for the dispatcher to return, which it does once service_main has,
 * close everything the service holds and leave the process in the phase
 * SETTLED.  Where the dispatcher does not return in time, it and the events
 * stay open, as it may still use them, and the process stays busy.  Answers
 * 0, or the Win32 error code of the wait: ERROR_TIMEOUT where it timed
 * out. */
static DWORD finish(LONG settled) {
  DWORD waited = WaitForSingleObject(dispatcher, DISPATCHER_JOIN_MS);

  if (waited == WAIT_OBJECT_0) {
    close_all();
    InterlockedExchange(&phase, settled);
    return NO_ERROR;
  }
  return waited == WAIT_TIMEOUT ? ERROR_TIMEOUT : GetLastError();
}

/* Make the five events, each as a manual-reset event that is not set.
 * Answers 0, or the Win32 error code of the first that could not be made. */
static DWORD make_events(void) {
  HANDLE *events[5];
  size_t i;

  events[0] = &started;
  events[1] = &stop_requested;
  events[2] = &work_ended;
  events[3] = &released;
  events[4] = &reported;
  for (i = 0; i < sizeof events / sizeof events[0]; i++) {
    *events[i] = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (*events[i] == NULL) {
      return GetLastError();
    }
  }
  return NO_ERROR;
}

unsigned long nn_service_start(const wchar_t *name,
                               unsigned long stop_wait_ms) {
  size_t length = wcslen(name);
  LONG before;
  DWORD error;

  if (length == 0 || length > SERVICE_NAME_CHARS) {
    return ERROR_INVALID_NAME;
  }
  before = InterlockedCompareExchange(&phase, PHASE_BUSY, PHASE_FRESH);
  if (before == PHASE_CONSOLE) {
    return NN_SERVICE_NOT_A_SERVICE;
  }
  if (before != PHASE_FRESH) {
    return ERROR_SERVICE_ALREADY_RUNNING;
  }
  memcpy(service_name, name, (length + 1) * sizeof *name);
  stop_wait_hint = stop_wait_ms;
  status_handle = NULL;
  start_error = NO_ERROR;
  exit_win32 = NO_ERROR;
  exit_specific = 0;
  stopped_error = NO_ERROR;
  error = make_events();
  if (error == NO_ERROR) {
    dispatcher = CreateThread(NULL, 0, dispatcher_main, NULL, 0, NULL);
    if (dispatcher == NULL) {
      error = GetLastError();
    }
  }
  if (error != NO_ERROR) {
    close_all();
    InterlockedExchange(&phase, PHASE_FRESH);
    return error;
  }
  /* The thread is running and may use every handle, so a wait that fails
   * leaves them open. */
  if (WaitForSingleObject(started, INFINITE) != WAIT_OBJECT_0) {
    return GetLastError();
  }
  error = start_error;
  if (error != NO_ERROR) {
    (void)finish(error == NN_SERVICE_NOT_A_SERVICE ? PHASE_CONSOLE
                                                    : PHASE_SPENT);
  }
  return error;
}

unsigned long nn_service_running(void) {
  return report_status(SERVICE_RUNNING, 0);
}

int nn_service_wait_stop(void) {
  HANDLE events[2];

  events[0] = stop_requested;
  events[1] = work_ended;
  return WaitForMultipleObjects(2, events, FALSE, INFINITE) !=
         WAIT_OBJECT_0 + 1;
}

void nn_service_work_ended(void) { set_event(work_ended); }

unsigned long nn_service_stopped(unsigned long win32_code,
                                 unsigned long specific_code) {
  DWORD waited;
  DWORD report;

  exit_win32 = (DWORD)win32_code;
  exit_specific = (DWORD)specific_code;
  if (!SetEvent(released)) {
    return GetLastError();
  }
  /* The dispatcher may return as soon as the Service Control Manager has
   * the report, before service_main has stored its result, so the result is
   * read once service_main says it has made the report, within the bound
   * the join has.  A report that failed leaves the dispatcher waiting, so
   * its error is answered without the join. */
  waited = WaitForSingleObject(reported, DISPATCHER_JOIN_MS);
  if (waited != WAIT_OBJECT_0) {
    return waited == WAIT_TIMEOUT ? ERROR_TIMEOUT : GetLastError();
  }
  report = stopped_error;
  return report != NO_ERROR ? report : finish(PHASE_SPENT);
}

void nn_service_log(int level, const wchar_t *message) {
  HANDLE source;
  WORD type;

  if (service_name[0] == L'\0') {
    return;
  }
  switch (level) {
  case NN_SERVICE_LOG_ERROR:
    type = EVENTLOG_ERROR_TYPE;
    break;
  case NN_SERVICE_LOG_WARNING:
    type = EVENTLOG_WARNING_TYPE;
    break;
  default:
    type = EVENTLOG_INFORMATION_TYPE;
    break;
  }
  /* A source of its own for each message, so that threads logging at once
   * share nothing, and the source is closed with the message. */
  source = RegisterEventSourceW(NULL, service_name);
  if (source == NULL) {
    return;
  }
  (void)ReportEventW(source, type, 0, EVENT_ID, NULL, 1, 0, &message, NULL);
  (void)DeregisterEventSource(source);
}

#else /* !_WIN32 */

unsigned long nn_service_start(const wchar_t *name,
                               unsigned long stop_wait_ms) {
  (void)name;
  (void)stop_wait_ms;
  return NN_SERVICE_NOT_A_SERVICE;
}

#endif
