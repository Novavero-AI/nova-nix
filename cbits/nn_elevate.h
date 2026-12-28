/* How a command of nova-nix gets administrator rights in the window it was
 * started in (Nix.Cli.Self.Elevate).  Windows gives rights to a new process
 * only, after its own prompt, and gives that process a console of its own.
 * So the program starts itself with rights, hidden, and that process leaves
 * its console, joins the one of the program that asked, and starts the
 * program again there.  The one that does the work then begins with the right
 * console and the right standard handles, which a process that changes its
 * own console does not get.
 *
 * Ctrl+C and Ctrl+Break reach every process on the console.  The two that
 * only wait hold them (nn_console.h), so that the one that works answers
 * them.
 *
 * A failure is the Win32 error code of the call that failed, with *failed
 * naming that call, and 0 is none.  Windows only, and imported there alone. */
#ifndef NN_ELEVATE_H
#define NN_ELEVATE_H

#include <wchar.h>

/* Ask Windows to start the program with administrator rights and these
 * arguments, hidden, wait for it to end, and give its exit status.  Where the
 * user says no, the error is ERROR_CANCELLED. */
unsigned long nn_elevate_ask(const wchar_t *program, const wchar_t *arguments,
                             unsigned long *status, const char **failed);

/* What the process that was started with rights does: join the console of its
 * parent, and run the program there with the command line, which CreateProcessW
 * may write in.  It ends this process with that program's exit status, without
 * returning: the runtime's console handlers went with the console that was
 * left, and it would warn of that as it shuts down.  It returns on failure
 * alone. */
unsigned long nn_elevate_relay(const wchar_t *program, wchar_t *line,
                               const char **failed);

#endif
