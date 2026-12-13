#include "nn_console.h"

#ifdef _WIN32

#include <windows.h>

/* The header's NN_CONSOLE_UNSUPPORTED is the error the other platforms
 * answer with; the size of the array is negative, which does not compile,
 * where the value is not the one the header says. */
#define SAME_ERROR (ERROR_CALL_NOT_IMPLEMENTED == NN_CONSOLE_UNSUPPORTED)
typedef char unsupported_is_the_not_implemented_error[SAME_ERROR ? 1 : -1];

/* The handler Windows runs, on a thread it makes, for each console event.
 * Answering TRUE for the two interrupt keys ends the walk down the list of
 * handlers there, and so keeps the runtime's, which would interrupt the
 * program.  Answering FALSE for the others, among them the console's
 * closing and the user's logging off, leaves them to the handlers before
 * this one and in the end to the default, which ends the process. */
static BOOL WINAPI interrupt_handler(DWORD event) {
  switch (event) {
  case CTRL_C_EVENT:
  case CTRL_BREAK_EVENT:
    return TRUE;
  default:
    return FALSE;
  }
}

unsigned long nn_console_hold_interrupts(void) {
  if (!SetConsoleCtrlHandler(interrupt_handler, TRUE)) {
    return GetLastError();
  }
  return 0;
}

void nn_console_release_interrupts(void) {
  (void)SetConsoleCtrlHandler(interrupt_handler, FALSE);
}

#else /* !_WIN32 */

unsigned long nn_console_hold_interrupts(void) {
  return NN_CONSOLE_UNSUPPORTED;
}

void nn_console_release_interrupts(void) {}

#endif
