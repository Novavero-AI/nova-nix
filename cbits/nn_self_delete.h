/* How a program removes itself on Windows (Nix.Cli.Self.Windows).  Windows
 * renames a running program but does not delete it.  So the program renames
 * itself out of the way and has a copy of itself, which waits for it to end,
 * delete it.  The copy cannot delete itself either: Windows does that, since
 * the copy is opened to be deleted once the last handle of that opening is
 * closed.
 *
 * That handle has to outlive the copy's process.  Windows closes the handles
 * of a process that ends before it takes the program out of memory, and a
 * program that is still in memory is not deleted.  So a cmd.exe holds the
 * handle, starts the copy and waits for it, which it does until the copy's
 * process is over.  Nothing needs an administrator's rights.
 *
 * A failure is the Win32 error code of the call that failed, with *failed
 * naming that call, and 0 is none.  Windows only, and imported there alone. */
#ifndef NN_SELF_DELETE_H
#define NN_SELF_DELETE_H

#include <wchar.h>

/* Copy the file program to copy, which has nothing, and have cmd.exe start the
 * copy with the arguments verb, the name of program, and the two handles
 * nn_self_delete_finish takes.  Both files are in folder, where the copy starts
 * without a window, and their names and verb hold only letters, digits, dots
 * and hyphens, since cmd.exe reads them.  It answers once the copy runs.  On
 * failure no copy is left, but where half a minute was not enough for it to
 * run: cmd.exe then still waits for it, and it does its work once it does. */
unsigned long nn_self_delete_start(const wchar_t *program, const wchar_t *copy,
                                   const wchar_t *verb, const wchar_t *folder,
                                   const char **failed);

/* What the copy does, given the arguments that followed the verb: set the event
 * running, wait for the process of the handle caller to end, and delete
 * program.  A file that another process has open is tried again for about ten
 * seconds.  The copy goes once this process has ended, however it ends. */
unsigned long nn_self_delete_finish(const wchar_t *program,
                                    const wchar_t *caller,
                                    const wchar_t *running,
                                    const char **failed);

#endif
