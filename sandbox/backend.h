/*
 * What nova-nix-sandbox's core and its backend give each other.
 *
 * The core (nova-nix-sandbox.c) is the program as every OS runs it: the
 * command line, the plan read from standard input, and the record a step
 * that fails writes on the status channel.  A backend is the sandbox of
 * one OS (linux.c, darwin.c, windows.c): it starts the builder there as
 * the plan says, waits for it, ends it when the lifeline closes, and has
 * the helper end as the builder ended, or fail where it cannot see the
 * build out (backend_run).  The executable links the core with the one
 * backend for the OS it is built for.  The core reads and writes its
 * channels through the backend, since each OS has its own calls for them;
 * the POSIX backends share theirs (posix.h).
 */

#ifndef NOVA_NIX_SANDBOX_BACKEND_H
#define NOVA_NIX_SANDBOX_BACKEND_H

#include <stddef.h>

#include "plan.h"

/* ------------------------------------------------------------------------
 * The core, for a backend
 * ------------------------------------------------------------------------ */

/* The index a record carries when the failure is of no plan entry. */
#define NO_INDEX (-1L)

/* Marks a function that never returns, for compilers that take the GNU
 * attribute, so that each file calling status_fail knows the step after
 * a failure is not reached.  C99 has no keyword for it. */
#if defined(__GNUC__)
#define NO_RETURN __attribute__((noreturn))
#else
#define NO_RETURN
#endif

/* Write the one record a failure reports, "STAGE ERROR INDEX\n", on the
 * status channel: the step, the errno it failed with or 0, and the plan
 * entry or process it concerns.  The Windows backend's steps report the
 * Win32 error code of the call that failed in place of an errno. */
void status_report(const char *stage, int error, long index);

/* Report a failure and end the process that saw it. */
void status_fail(const char *stage, int error, long index) NO_RETURN;

/* Write on the build log that the builder's sandbox is set up, as the last
 * step before the builder runs, so that its clocks start there, as
 * upstream's start once its child has set the sandbox up; a write that
 * fails is reported, and ends the process that saw it. */
void log_ready(void);

/* ------------------------------------------------------------------------
 * A backend, for the core
 * ------------------------------------------------------------------------ */

/* The backend a plan must be for; the core refuses a plan for another. */
extern const enum plan_backend backend_plan;

/* Prepare this process for either command, as the first thing main does,
 * before it reads its command line.  Answers 0, or the error code of a
 * preparation that failed, an errno value or on Windows a Win32 error,
 * which main reports as a record of the stage "init", on standard output as
 * every record is before backend_prepare_run, and ends the process.  On
 * Windows it limits the directories this process loads a library from at
 * run time to System32 and its executable's folder: it holds privileges
 * that start a process as any account, so a library found in a directory
 * another account can write would run with them. */
int backend_init(void);

/* Ready this process to run a builder, before the core reads the plan.
 * Once it answers 0 the status channel takes records, and nothing the
 * builder writes reaches it.  Answers -1 when there is no status channel,
 * so that nothing can be reported; a step that fails once there is one
 * reports and ends the process. */
int backend_prepare_run(void);

/* Read exactly LENGTH bytes from standard input, taking nothing past them,
 * since what follows the plan is the lifeline.  Answers 0, or an errno
 * value; EPIPE for input that ends early. */
int backend_read_input(char *bytes, size_t length);

/* Write the LENGTH bytes at BYTES on the status channel, as far as it
 * takes them: standard output, unless backend_prepare_run moved it. */
void backend_write_status(const char *bytes, size_t length);

/* Write the LENGTH bytes at BYTES on the build log, standard error.
 * Answers 0, or the error code of the write that failed, an errno value or
 * on Windows a Win32 error. */
int backend_write_log(const char *bytes, size_t length);

/* Run the program ARGV[0] names with the arguments ARGV and the plan's
 * environment, in the sandbox PLAN describes, the program's own first
 * argument being its base name; on Windows, run the plan's command line,
 * ARGV naming the program as the core read it.
 * Standard input, past the plan, is the lifeline: when it closes, the
 * builder is killed.  A step that fails before the builder starts reports
 * and ends the process.  Otherwise the helper ends as the builder ended:
 * this answers the builder's exit status, or a failure when how it ended
 * cannot be known or, on macOS and Windows, when the build's processes
 * cannot all be ended or, on macOS, when its output does not end, or does
 * not return when the backend ends the helper by the signal that ended
 * the builder or, on macOS, reports a failure to watch the build log. */
int backend_run(const struct plan *plan, char **argv);

/* Check that this system can make the sandbox.  Answers NULL when it can,
 * or the stage of the check that failed, with the errno it failed with,
 * or 0, in *ERROR. */
const char *backend_probe(int *error);

#endif
