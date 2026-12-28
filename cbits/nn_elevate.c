#include "nn_elevate.h"

#ifdef _WIN32

#include "nn_console.h"

#include <windows.h>
/* After windows.h, which these two need. */
#include <objbase.h>
#include <shellapi.h>

/* Name the call that failed, and answer its error, which is read before
 * anything else can change it. */
static unsigned long failure_of(const char **failed, const char *call) {
  DWORD error = GetLastError();
  *failed = call;
  return error;
}

/* Wait for the process to end, give its exit status and close its handle. */
static unsigned long ended(HANDLE process, unsigned long *status,
                           const char **failed) {
  unsigned long outcome = 0;

  if (WaitForSingleObject(process, INFINITE) != WAIT_OBJECT_0) {
    outcome = failure_of(failed, "WaitForSingleObject");
  } else if (!GetExitCodeProcess(process, status)) {
    outcome = failure_of(failed, "GetExitCodeProcess");
  }
  (void)CloseHandle(process);
  return outcome;
}

unsigned long nn_elevate_ask(const wchar_t *program, const wchar_t *arguments,
                             unsigned long *status, const char **failed) {
  SHELLEXECUTEINFOW asked;
  HRESULT com;
  unsigned long outcome;

  outcome = nn_console_hold_interrupts();
  if (outcome != 0) {
    *failed = "nn_console_hold_interrupts";
    return outcome;
  }
  /* A shell extension that ShellExecuteExW loads may need COM.  A thread that
   * has it already, in another mode, has it for this too. */
  com = CoInitializeEx(NULL,
                       COINIT_APARTMENTTHREADED | COINIT_DISABLE_OLE1DDE);
  ZeroMemory(&asked, sizeof asked);
  asked.cbSize = sizeof asked;
  /* NOASYNC: the call is over when it returns, so this thread may go. */
  asked.fMask =
      SEE_MASK_NOCLOSEPROCESS | SEE_MASK_NOASYNC | SEE_MASK_FLAG_NO_UI;
  /* The prompt comes to the front for the window that asked. */
  asked.hwnd = GetConsoleWindow();
  asked.lpVerb = L"runas";
  asked.lpFile = program;
  asked.lpParameters = arguments;
  asked.nShow = SW_HIDE;
  if (!ShellExecuteExW(&asked)) {
    outcome = failure_of(failed, "ShellExecuteExW");
  }
  /* COM is for that call alone, and not for the wait that follows. */
  if (SUCCEEDED(com)) {
    CoUninitialize();
  }
  if (outcome == 0 && asked.hProcess == NULL) {
    *failed = "ShellExecuteExW";
    outcome = ERROR_INVALID_HANDLE;
  } else if (outcome == 0) {
    outcome = ended(asked.hProcess, status, failed);
  }
  nn_console_release_interrupts();
  return outcome;
}

unsigned long nn_elevate_relay(const wchar_t *program, wchar_t *line,
                               const char **failed) {
  STARTUPINFOW startup;
  PROCESS_INFORMATION process;
  unsigned long status = 0;
  unsigned long outcome;

  (void)FreeConsole();
  if (!AttachConsole(ATTACH_PARENT_PROCESS)) {
    return failure_of(failed, "AttachConsole");
  }
  /* After the console is joined, since leaving one drops its handlers. */
  outcome = nn_console_hold_interrupts();
  if (outcome != 0) {
    *failed = "nn_console_hold_interrupts";
    return outcome;
  }
  ZeroMemory(&startup, sizeof startup);
  startup.cb = sizeof startup;
  /* No handle is passed on: the program gets those of the console. */
  if (!CreateProcessW(program, line, NULL, NULL, FALSE, 0, NULL, NULL,
                      &startup, &process)) {
    return failure_of(failed, "CreateProcessW");
  }
  (void)CloseHandle(process.hThread);
  outcome = ended(process.hProcess, &status, failed);
  if (outcome != 0) {
    return outcome;
  }
  ExitProcess(status);
}

#endif /* _WIN32 */
