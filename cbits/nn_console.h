/* The console's interrupt keys while a child program owns the terminal
 * (Nix.Process): nova-nix waits for the program it runs on Windows, such as
 * a develop shell, and Ctrl+C and Ctrl+Break reach every process on the
 * console, so nova-nix must outlive them while the child answers them as it
 * chooses.  The handler is a function of this file's own, since Windows runs
 * it on a thread it makes, where no Haskell code may run.
 *
 * The cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux, so every other platform compiles a
 * stub that answers NN_CONSOLE_UNSUPPORTED; the Haskell side picks the
 * platform's behaviour at compile time and never calls it. */
#ifndef NN_CONSOLE_H
#define NN_CONSOLE_H

/* What nn_console_hold_interrupts answers where there is no console
 * handler to install: the value of Windows' ERROR_CALL_NOT_IMPLEMENTED. */
#define NN_CONSOLE_UNSUPPORTED 120UL

/* Make this process answer Ctrl+C and Ctrl+Break itself, which leaves it
 * running and keeps the event from the handlers registered before this
 * one, among them the runtime's, whose answer is to interrupt the program.
 * Every other event keeps its default.  The answer is a handler routine,
 * which a child process does not inherit, so a child started afterwards
 * receives both events as it would without this call; the process-wide
 * ignore attribute, which a child does inherit, is not set.  Answers 0, or
 * the Win32 error code of the call that failed.  A hold is followed by its
 * release before the next hold. */
unsigned long nn_console_hold_interrupts(void);

/* Undo nn_console_hold_interrupts: Ctrl+C and Ctrl+Break are answered as
 * they were before it.  Does nothing where they are not held. */
void nn_console_release_interrupts(void);

#endif
