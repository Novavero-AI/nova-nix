/*
 * nova-nix-sandbox's Windows backend (backend.h): runs the builder as the
 * build slot's account whose primary token the helper is given, on the
 * window station Windows makes for that token's logon, attached to a
 * pseudoconsole the helper owns, in a job that lets none of the build's
 * processes break away, and ends every process running as the slot's
 * account before the builder starts and after the build.  The job caps
 * the memory each process may commit where the plan names a cap.
 *
 * The helper runs as the service that logs each slot on, which duplicates
 * the slot's token into the helper's process once it has started, and
 * names the handle's value in the plan, with the slot's SID.  No handle is
 * inherited.  The token must be a primary token whose user is that SID;
 * the helper keeps it from every process it starts but the builder, which
 * runs as it.  Starting a process under another logon's token takes
 * SeAssignPrimaryTokenPrivilege and SeIncreaseQuotaPrivilege, which the
 * helper enables in its own token for that call alone and disables again,
 * and which the probe checks it can enable and disable.  The service holds
 * them disabled, and the helper disables them as the run's first step as
 * well rather than rely on that.  A console host the system starts as this
 * process's own account takes a copy of its token as it is at that moment.
 * The helper is started with no console, since its standard streams are
 * pipes and nothing else of it needs one, so it has no console host.  The
 * one console host it starts is the pseudoconsole's, which serves the
 * builder, and it starts with both disabled.
 *
 * The helper holds those privileges, so once it runs it loads libraries
 * only from System32 and its own folder (backend_init), and it starts in its
 * own folder, not in the build directory the slot owns.  The libraries it
 * imports are loaded before backend_init runs, and one the system finds in
 * none of the folders it looks in first is looked for last in the current
 * directory, since the helper's empty environment leaves no PATH to look in
 * after it: the build directory as the current directory would put that in
 * the slot's hands.  The builder starts in the build directory the plan
 * names.
 *
 * The builder starts with an empty window station and desktop name, which
 * puts it on the window station Windows makes for its token's logon
 * session and that station's default desktop: a station of that logon
 * alone.  The helper makes none, since a service running as a virtual
 * account may not name a window station, and the service's own is not the
 * slot's to open.
 *
 * CreateProcessAsUserW opens the builder's image with the access of the
 * thread that calls it, not of the token it starts the builder with.  So
 * the helper calls it impersonating the slot, and reverts after, so that
 * a derivation cannot have the slot run an image only the service may
 * read.  The service holds no SeImpersonatePrivilege: Windows lets a
 * process impersonate a token that a logon it made itself gave, in the
 * logon session it runs in, and where it does not the build fails at the
 * step "impersonate".
 *
 * A process started with a console of its own, as libiberty starts gcc's
 * subprograms when gcc has none, fails to start under a build account's
 * token, where one sharing a console its parent owns starts.  So the
 * builder is attached to a pseudoconsole the helper owns, which what it
 * starts shares.  The pseudoconsole's output is the console's screen as
 * terminal sequences, not the build log, so a thread of the helper's
 * reads it and drops it, which also keeps the console from waiting on a
 * full pipe.  The build log is the builder's standard output and
 * standard error, the helper's own standard error, as on Linux, and its
 * standard input is NUL; those two handles are all it inherits.
 *
 * The builder starts suspended, is assigned to the build's job and is
 * then resumed, so no process it starts runs outside the job.  The job
 * kills its processes when its last handle closes, the helper's, so the
 * build ends with the helper however the helper ends.  It caps the memory
 * each process may commit where the plan names a cap, ends a process at an
 * unhandled exception at once, and grants no breakaway, so no process in
 * it can break away from it.  It nests in any job the helper is in, the
 * process library's among them.  The helper waits until the job holds no
 * process and each process of it the helper could open has exited, much as
 * nova-nix waits for an unsandboxed build's job, and exits with the
 * builder's exit code.  Standard input, past the plan, is the lifeline: a
 * thread of the helper's reads it, and when it ends terminates the job,
 * after which the helper sweeps the slot's processes and exits as it does
 * when the build ends by itself.
 *
 * A build can still have a process started for it outside the job, as
 * WMI's Win32_Process.Create starts one, which then outlives the build,
 * holding what it copied from the build, the build log among them.  So,
 * as upstream ends every process of its build user before a build and
 * after it, the helper ends every process running as the slot's account
 * before the builder starts and once the build's wait has ended.  A listing
 * of the processes misses one started after it, so the helper lists them
 * again until a listing finds none of the slot's still running.  It can
 * end a process whose DACL grants it, as the DACL of every process the
 * slot starts does that keeps the default DACL the service gives the
 * slot's token; a process given a security descriptor that grants it
 * nothing is beyond the reach of any account without
 * SeDebugPrivilege, the helper's included.  A process of the slot's
 * account that is running when no build of it is, found before the build or
 * once the build's wait has ended, was started outside the job.  The sweep
 * ends it and reports it on the status channel, before the build with no
 * builder started and after it with the build failed, and the service sets
 * the slot aside.  A sweep that cannot end a process or come to a listing
 * that finds none in time is reported the same way, and one that cannot
 * list the processes is too where it follows a build, said in the build log
 * as well, since a process of the build may be left running.  A listing
 * that cannot be made before a build says nothing of the slot, and is
 * reported as a step of the setup that failed, so that the build fails and
 * the slot stays: the cause that fails it for one slot fails it for every
 * slot.
 *
 * The status channel is the helper's standard output, which no process
 * of the build inherits, so a builder that starts leaves it empty.  A
 * record's error is the Win32 error code of the call that failed, but
 * for the plan's, which the core reports with errno values; a failure
 * once the builder runs goes to the build log.
 *
 * The plan's text is UTF-8, which the helper turns to UTF-16.  The
 * builder's command line is the plan's, which names the program as
 * CreateProcess reads a command line and quotes the arguments as the
 * builder reads them: the C runtime's argv holds the helper's own command
 * line in the system's code page, which loses what that cannot hold, and
 * cannot carry a command line the builder parses by rules of its own, as
 * cmd.exe parses what follows its /c.
 */

/* Windows 10 1809, the first with pseudoconsoles, which the headers
 * declare from that version on. */
#define _WIN32_WINNT 0x0A00
#define NTDDI_VERSION 0x0A000006

#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

#include <windows.h>
#include <sddl.h>

#include "backend.h"
#include "nn_sweep.h"
#include "plan.h"

/* The exit code the build's processes are ended with when the lifeline
 * ends or the helper cannot watch them: the process library's, which
 * ends an unsandboxed build's job with it. */
#define ENDED_BUILD_EXIT_CODE 1

/* The pseudoconsole's size, and the room its output pipe has. */
#define CONSOLE_COLUMNS 80
#define CONSOLE_ROWS 25
#define CONSOLE_PIPE_BYTES 65536

/* How much of the pseudoconsole's output, and of the lifeline, one read
 * takes. */
#define DRAIN_READ_BYTES 4096

/* The attributes the builder starts with: its handle list and its
 * pseudoconsole. */
#define START_ATTRIBUTE_COUNT 2

/* How many handles of the build's processes the helper first has room
 * for. */
#define HELD_FIRST_ROOM 16

/* How long a sweep of the slot's processes may take, in all, to end those
 * it finds and come to a listing that finds none still running. */
#define SWEEP_WAIT_SECONDS 10

/* The Win32 error a sweep that outlasts its wait is reported with. */
#define SWEEP_TIMEOUT_ERROR ERROR_TIMEOUT

/* The memory cap is a SIZE_T in the job's limits; on every Windows this
 * backend builds for, a SIZE_T holds any cap a plan names. */
typedef char memory_cap_fits_size[sizeof(SIZE_T) >= sizeof(unsigned long long) ? 1 : -1];

/* The backend this file is. */
const enum plan_backend backend_plan = PLAN_WINDOWS;

/* The privileges a process needs to start a process under another
 * logon's token (CreateProcessAsUserW).  winnt.h spells their names
 * narrow without UNICODE, so they are spelled here. */
static const WCHAR *const start_privileges[] = {L"SeAssignPrimaryTokenPrivilege", L"SeIncreaseQuotaPrivilege"};

/* A token's mandatory label: a TOKEN_MANDATORY_LABEL and the SID it points
 * at, as nn_token_user holds a user. */
union token_label {
    TOKEN_MANDATORY_LABEL label;
    BYTE bytes[sizeof(TOKEN_MANDATORY_LABEL) + SECURITY_MAX_SID_SIZE];
};

/* The pseudoconsole and its pipes: the write end of its input, the read
 * end of its output, and the thread that reads that output and drops
 * it. */
struct console {
    HPCON console;
    HANDLE input;
    HANDLE output;
    HANDLE drain;
};

/* A process of the build the helper holds a handle of, to wait on, and its
 * ID, by which the job's messages name it. */
struct held_process {
    DWORD pid;
    HANDLE handle;
};

/* The build's processes the helper holds: a process leaves its job's count
 * of processes as its exit begins, and its handle is signalled only once
 * that exit is done, each handle it held closed and its memory given
 * back. */
struct held_processes {
    struct held_process *processes;
    size_t count;
    size_t room;
};

/* The window station and desktop name the builder starts with: an empty
 * one, which starts it on the window station of its token's logon, on that
 * station's default desktop.  CreateProcessAsUserW takes the name as a
 * string it may write to. */
static WCHAR logon_desktop[] = L"";
/* ------------------------------------------------------------------------
 * The channels
 * ------------------------------------------------------------------------ */

void backend_write_status(const char *bytes, size_t length)
{
    HANDLE status = GetStdHandle(STD_OUTPUT_HANDLE);
    while (length > 0) {
        DWORD written = 0;
        DWORD chunk = length > MAXDWORD ? MAXDWORD : (DWORD)length;
        if (!WriteFile(status, bytes, chunk, &written, NULL) || written == 0)
            return;
        bytes += written;
        length -= written;
    }
}

int backend_read_input(char *bytes, size_t length)
{
    HANDLE input = GetStdHandle(STD_INPUT_HANDLE);
    size_t got = 0;
    while (got < length) {
        DWORD read_now = 0;
        DWORD want = length - got > MAXDWORD ? MAXDWORD : (DWORD)(length - got);
        if (!ReadFile(input, bytes + got, want, &read_now, NULL))
            return GetLastError() == ERROR_BROKEN_PIPE ? EPIPE : EIO;
        if (read_now == 0)
            return EPIPE;
        got += read_now;
    }
    return 0;
}

/* The folders a library loaded without a full path is looked for in once
 * this process has started: System32 and the folder this executable is in,
 * which is where only administrators can write, and no folder the process
 * is in or its PATH names. */
int backend_init(void)
{
    return SetDefaultDllDirectories(LOAD_LIBRARY_SEARCH_SYSTEM32 | LOAD_LIBRARY_SEARCH_APPLICATION_DIR)
               ? 0
               : (int)GetLastError();
}

/* The status channel is standard output as the helper was given it: the
 * builder inherits only the handles its start lists, so nothing it
 * writes reaches the channel, and nothing needs moving first. */
int backend_prepare_run(void)
{
    HANDLE status = GetStdHandle(STD_OUTPUT_HANDLE);
    return status == NULL || status == INVALID_HANDLE_VALUE ? -1 : 0;
}

/* ------------------------------------------------------------------------
 * Text
 * ------------------------------------------------------------------------ */

/* TEXT, UTF-8, as UTF-16 in a buffer of its own.  A failure fails the
 * process at STAGE, for INDEX. */
static WCHAR *widened(const char *text, const char *stage, long index)
{
    int length = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, text, -1, NULL, 0);
    WCHAR *wide;
    if (length <= 0)
        status_fail(stage, (int)GetLastError(), index);
    wide = malloc((size_t)length * sizeof *wide);
    if (wide == NULL)
        status_fail(stage, ERROR_NOT_ENOUGH_MEMORY, index);
    if (MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, text, -1, wide, length) != length)
        status_fail(stage, (int)GetLastError(), index);
    return wide;
}

/* The plan's environment as the block CreateProcessAsUserW takes with
 * CREATE_UNICODE_ENVIRONMENT: each entry in UTF-16 and NUL-terminated, in
 * the plan's order, then a NUL that ends the block, which with no entry
 * is two NULs.  An empty entry would end the block early, so it fails, as
 * one that is not UTF-8 does. */
static WCHAR *environment_block(const struct plan *plan)
{
    size_t total = 0;
    size_t i;
    WCHAR *block;
    WCHAR *at;
    for (i = 0; i < plan->environment_count; i++) {
        int length;
        if (plan->environment[i][0] == '\0')
            status_fail("environment", ERROR_INVALID_PARAMETER, (long)i);
        length = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, plan->environment[i], -1, NULL, 0);
        if (length <= 0)
            status_fail("environment", (int)GetLastError(), (long)i);
        total += (size_t)length;
    }
    /* Zeroed, so the NULs that end the block are there already. */
    block = calloc(total + 2, sizeof *block);
    if (block == NULL)
        status_fail("environment", ERROR_NOT_ENOUGH_MEMORY, NO_INDEX);
    at = block;
    for (i = 0; i < plan->environment_count; i++) {
        int length = MultiByteToWideChar(CP_UTF8, MB_ERR_INVALID_CHARS, plan->environment[i], -1, at,
                                         (int)(total - (size_t)(at - block)));
        if (length <= 0)
            status_fail("environment", (int)GetLastError(), (long)i);
        at += length;
    }
    return block;
}

/* ------------------------------------------------------------------------
 * The tokens
 * ------------------------------------------------------------------------ */

/* Set each of the start privileges in TOKEN to ATTRIBUTES, which is
 * SE_PRIVILEGE_ENABLED to enable it and 0 to disable it.  Answers 0, or the
 * Win32 error of the step that failed: ERROR_NOT_ALL_ASSIGNED for a
 * privilege the token does not hold. */
static DWORD set_privileges(HANDLE token, DWORD attributes)
{
    size_t i;
    for (i = 0; i < sizeof start_privileges / sizeof start_privileges[0]; i++) {
        TOKEN_PRIVILEGES wanted;
        DWORD outcome;
        wanted.PrivilegeCount = 1;
        wanted.Privileges[0].Attributes = attributes;
        if (!LookupPrivilegeValueW(NULL, start_privileges[i], &wanted.Privileges[0].Luid))
            return GetLastError();
        if (!AdjustTokenPrivileges(token, FALSE, &wanted, 0, NULL, NULL))
            return GetLastError();
        /* The call succeeds for a privilege the token does not hold, and
         * says so in the thread's last error alone. */
        outcome = GetLastError();
        if (outcome != ERROR_SUCCESS)
            return outcome;
    }
    return 0;
}

/* Set each of the start privileges in this process's own token, the
 * service's, to ATTRIBUTES.  Answers as set_privileges does. */
static DWORD set_own_privileges(DWORD attributes)
{
    HANDLE own = NULL;
    DWORD error;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES, &own))
        return GetLastError();
    error = set_privileges(own, attributes);
    CloseHandle(own);
    return error;
}

/* Whether TOKEN runs at the Low integrity level exactly, which the service
 * makes every slot's token before it hands it over.  A token that was not
 * lowered, or that was given back its level, would let the builder write
 * where only a Medium process may. */
static int runs_at_low(HANDLE token)
{
    union token_label label;
    DWORD size = 0;
    DWORD parts;
    if (!GetTokenInformation(token, TokenIntegrityLevel, &label, sizeof label, &size))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    parts = *GetSidSubAuthorityCount(label.label.Label.Sid);
    return parts != 0 && *GetSidSubAuthority(label.label.Label.Sid, parts - 1) == SECURITY_MANDATORY_LOW_RID;
}

/* The slot's token the plan names, kept from every process this one
 * starts but the builder, once it is known to be a primary token whose
 * user is the plan's slot and that runs at the Low integrity level, whose
 * SID goes in *SLOT for the caller to release with LocalFree. */
static HANDLE slot_token(const struct plan *plan, PSID *slot)
{
    HANDLE token = (HANDLE)(ULONG_PTR)plan->token_handle;
    union nn_token_user user;
    TOKEN_TYPE type;
    DWORD size = 0;
    WCHAR *slot_text;
    if (!SetHandleInformation(token, HANDLE_FLAG_INHERIT, 0))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    if (!GetTokenInformation(token, TokenType, &type, sizeof type, &size))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    if (type != TokenPrimary)
        status_fail("token", ERROR_BAD_TOKEN_TYPE, NO_INDEX);
    if (!GetTokenInformation(token, TokenUser, &user, sizeof user, &size))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    slot_text = widened(plan->slot_sid, "slot-sid", NO_INDEX);
    if (!ConvertStringSidToSidW(slot_text, slot))
        status_fail("slot-sid", (int)GetLastError(), NO_INDEX);
    free(slot_text);
    if (!EqualSid(user.user.User.Sid, *slot))
        status_fail("token-user", 0, NO_INDEX);
    if (!runs_at_low(token))
        status_fail("token-integrity", 0, NO_INDEX);
    return token;
}

/* ------------------------------------------------------------------------
 * The slot's processes
 * ------------------------------------------------------------------------ */

/* End every process running as SLOT until a listing finds none still
 * running, for up to SWEEP_WAIT_SECONDS.  The service's own sweep of a slot
 * is the same function (nn_sweep_account), so one rule says which processes
 * are the slot's. */
static struct nn_sweep sweep_slot(PSID slot)
{
    return nn_sweep_account(slot, ENDED_BUILD_EXIT_CODE, SWEEP_WAIT_SECONDS);
}

/* End every process running as SLOT before the builder starts, and report on
 * the status channel a sweep that could not end one, one that outlasted its
 * wait and one that ended a process, with the error 0 and the process: no
 * builder is started in any, and the service sets the slot aside, as an
 * account that had a process running when no build of it was is not one to
 * build as.  A listing of the processes that cannot be made is reported as
 * the failure of a setup step, which does not set the slot aside, since it
 * says nothing of the slot. */
static void sweep_before_build(PSID slot)
{
    struct nn_sweep sweep = sweep_slot(slot);
    if (sweep.outcome == NN_SWEEP_UNLISTED)
        status_fail("process-list", (int)sweep.error, NO_INDEX);
    if (sweep.outcome == NN_SWEEP_UNENDED)
        status_fail("sweep", (int)sweep.error, (long)sweep.pid);
    if (sweep.outcome == NN_SWEEP_LINGERING)
        status_fail("sweep", SWEEP_TIMEOUT_ERROR, NO_INDEX);
    if (sweep.ended > 0) {
        fprintf(stderr, "nova-nix-sandbox: process %lu (%ls) was running as the build's account before the build and was ended\n",
                (unsigned long)sweep.pid, sweep.program);
        status_fail("sweep", 0, (long)sweep.pid);
    }
}

/* End every process running as SLOT once the build has ended.  Answers
 * whether none was running, saying in the build log why one may be.  A
 * process that was running, since the build's job held none, was started
 * outside the job, and one that could not be ended or outlasted the wait is
 * still running, and a listing that fails leaves it unknown whether any
 * is: each is reported on the status channel as the "survivors" record,
 * so that the service sets the slot aside, no later build is run as an
 * account whose processes may outlive a build, and fails the build.  A
 * process the sweep cannot open, or whose token it cannot query, is
 * passed over, as whose it is cannot be told, so it is not reported. */
static int sweep_after_build(PSID slot)
{
    struct nn_sweep sweep = sweep_slot(slot);
    switch (sweep.outcome) {
    case NN_SWEEP_DONE:
        if (sweep.ended == 0)
            return 1;
        fprintf(stderr,
                "nova-nix-sandbox: process %lu (%ls) was running as the build's account after the build's job held no process, so it was started outside the job; it was ended\n",
                (unsigned long)sweep.pid, sweep.program);
        status_report("survivors", 0, (long)sweep.pid);
        return 0;
    case NN_SWEEP_UNLISTED:
        fprintf(stderr, "nova-nix-sandbox: cannot list the processes running as the build's account: Win32 error %lu\n",
                (unsigned long)sweep.error);
        status_report("survivors", (int)sweep.error, NO_INDEX);
        return 0;
    case NN_SWEEP_UNENDED:
        fprintf(stderr,
                "nova-nix-sandbox: cannot end process %lu (%ls), which runs as the build's account: Win32 error %lu\n",
                (unsigned long)sweep.pid, sweep.program, (unsigned long)sweep.error);
        status_report("survivors", (int)sweep.error, (long)sweep.pid);
        return 0;
    case NN_SWEEP_LINGERING:
        fprintf(stderr, "nova-nix-sandbox: processes were still running as the build's account %d seconds after it ended\n",
                SWEEP_WAIT_SECONDS);
        status_report("survivors", SWEEP_TIMEOUT_ERROR, NO_INDEX);
        return 0;
    }
    return 0;
}

/* ------------------------------------------------------------------------
 * The pseudoconsole
 * ------------------------------------------------------------------------ */

/* Read the pseudoconsole's output, whose read end PARAMETER is, and drop
 * it, until the pseudoconsole closes its end, which fails the read: a
 * pipe's read answers no bytes, and succeeds, for a write of none. */
static DWORD WINAPI drain_console(LPVOID parameter)
{
    char discard[DRAIN_READ_BYTES];
    DWORD got = 0;
    while (ReadFile(parameter, discard, sizeof discard, &got, NULL))
        ;
    return 0;
}

/* The Win32 error an HRESULT carries, or ERROR_GEN_FAILURE for one that
 * carries none. */
static int hresult_error(HRESULT result)
{
    return HRESULT_FACILITY(result) == FACILITY_WIN32 ? HRESULT_CODE(result) : ERROR_GEN_FAILURE;
}

/* Make the pseudoconsole and start the thread that drains it.  Its pipes'
 * ends here are not inheritable, so no process of the build holds one. */
static void make_console(struct console *made)
{
    HANDLE input_read = NULL;
    HANDLE output_write = NULL;
    COORD size;
    HRESULT result;
    if (!CreatePipe(&input_read, &made->input, NULL, 0)
        || !CreatePipe(&made->output, &output_write, NULL, CONSOLE_PIPE_BYTES))
        status_fail("console", (int)GetLastError(), NO_INDEX);
    size.X = CONSOLE_COLUMNS;
    size.Y = CONSOLE_ROWS;
    result = CreatePseudoConsole(size, input_read, output_write, 0, &made->console);
    /* The pseudoconsole holds copies of the ends it was given. */
    CloseHandle(input_read);
    CloseHandle(output_write);
    if (FAILED(result))
        status_fail("console", hresult_error(result), NO_INDEX);
    made->drain = CreateThread(NULL, 0, drain_console, made->output, 0, NULL);
    if (made->drain == NULL)
        status_fail("console", (int)GetLastError(), NO_INDEX);
}

/* Close the pseudoconsole once the build has ended.  Before build 26100
 * (Windows 11 24H2 and Windows Server 2025), ClosePseudoConsole waits until
 * its last output has been read, which the drain goes on reading, until the
 * pseudoconsole closes its end of the pipe.  The read end closes only then:
 * closing a handle another thread is reading would not end that read. */
static void close_console(struct console *made)
{
    CloseHandle(made->input);
    ClosePseudoConsole(made->console);
    WaitForSingleObject(made->drain, INFINITE);
    CloseHandle(made->drain);
    CloseHandle(made->output);
}

/* ------------------------------------------------------------------------
 * The job
 * ------------------------------------------------------------------------ */

/* Make the build's job and the completion port it reports on, with the
 * plan's memory cap on each process where it names one.  The port is
 * attached before any process joins the job, so that the job's messages of
 * each process of the build go to it, where the system delivers them. */
static void make_job(const struct plan *plan, HANDLE *job, HANDLE *port)
{
    JOBOBJECT_ASSOCIATE_COMPLETION_PORT association;
    JOBOBJECT_EXTENDED_LIMIT_INFORMATION limits;
    *job = CreateJobObjectW(NULL, NULL);
    if (*job == NULL)
        status_fail("job", (int)GetLastError(), NO_INDEX);
    *port = CreateIoCompletionPort(INVALID_HANDLE_VALUE, NULL, 0, 1);
    if (*port == NULL)
        status_fail("job", (int)GetLastError(), NO_INDEX);
    memset(&association, 0, sizeof association);
    association.CompletionKey = *job;
    association.CompletionPort = *port;
    memset(&limits, 0, sizeof limits);
    limits.BasicLimitInformation.LimitFlags =
        JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE | JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION;
    if (plan->memory_capped) {
        limits.BasicLimitInformation.LimitFlags |= JOB_OBJECT_LIMIT_PROCESS_MEMORY;
        limits.ProcessMemoryLimit = (SIZE_T)plan->memory_cap;
    }
    if (!SetInformationJobObject(*job, JobObjectAssociateCompletionPortInformation, &association, sizeof association)
        || !SetInformationJobObject(*job, JobObjectExtendedLimitInformation, &limits, sizeof limits))
        status_fail("job", (int)GetLastError(), NO_INDEX);
}

/* Read the lifeline, standard input past the plan, until it ends, then
 * end the build, whose job PARAMETER is.  A read that answers no bytes is
 * its end, as at the end of a file.  The job's handle stays open until
 * this process ends, since this thread may end the job until then. */
static DWORD WINAPI watch_lifeline(LPVOID parameter)
{
    HANDLE input = GetStdHandle(STD_INPUT_HANDLE);
    char discard[DRAIN_READ_BYTES];
    DWORD got = 0;
    while (ReadFile(input, discard, sizeof discard, &got, NULL) && got > 0)
        ;
    TerminateJobObject(parameter, ENDED_BUILD_EXIT_CODE);
    return 0;
}

/* Let go of each process HELD holds that has exited. */
static void let_go_of_exited(struct held_processes *held)
{
    size_t kept = 0;
    size_t i;
    for (i = 0; i < held->count; i++) {
        if (WaitForSingleObject(held->processes[i].handle, 0) == WAIT_OBJECT_0)
            CloseHandle(held->processes[i].handle);
        else
            held->processes[kept++] = held->processes[i];
    }
    held->count = kept;
}

/* Hold a handle of the process PID names in HELD, where it is not held
 * already, opens and is one of JOB's: an ID whose process has gone may name
 * another by now, but not while a handle of it is held.  That
 * IsProcessInJob answers TRUE for a process of the job however far its exit
 * has gone is assumed, not documented.  A process this one may not open, or
 * finds no room for, is left to the job's count.  A full room first lets go
 * of the processes that have exited, and doubles only where half of it is
 * still held, so what the helper holds grows with the processes running or
 * exiting at once, not with every one the build has started. */
static void hold_process(struct held_processes *held, HANDLE job, DWORD pid)
{
    HANDLE process;
    BOOL in_job = FALSE;
    size_t i;
    for (i = 0; i < held->count; i++)
        if (held->processes[i].pid == pid)
            return;
    process = OpenProcess(SYNCHRONIZE | PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);
    if (process == NULL)
        return;
    if (!IsProcessInJob(process, job, &in_job) || !in_job) {
        CloseHandle(process);
        return;
    }
    if (held->count == held->room) {
        let_go_of_exited(held);
        if (held->count >= held->room / 2) {
            struct held_process *grown = NULL;
            size_t room = held->room == 0 ? HELD_FIRST_ROOM : held->room * 2;
            if (held->room <= SIZE_MAX / 2 / sizeof *grown)
                grown = realloc(held->processes, room * sizeof *grown);
            if (grown != NULL) {
                held->processes = grown;
                held->room = room;
            }
        }
        if (held->count == held->room) {
            CloseHandle(process);
            return;
        }
    }
    held->processes[held->count].pid = pid;
    held->processes[held->count].handle = process;
    held->count++;
}

/* Wait until the job holds no process and each process of it the helper
 * holds has exited, saying in the build log of each process the plan's
 * memory cap stopped, where it has one, that it did.  The port's messages
 * name each process as it joins the job and as it begins to exit, and the
 * helper holds a handle of each it can open; the system does not assure
 * their delivery.  They wake the wait, ACTIVE_PROCESS_ZERO among them, but
 * the job's own count of its processes says when each has begun to exit: a
 * job a process of the build makes nests in the build's, and its messages
 * can reach the build's port too.  The messages already sent are then
 * taken without waiting, as one may name a process not yet held, and the
 * wait ends once each held handle is signalled.  Answers 0, or the Win32
 * error of a wait that failed. */
static DWORD wait_for_build(HANDLE job, HANDLE port, const struct plan *plan)
{
    struct held_processes held = {NULL, 0, 0};
    DWORD wait_ms = INFINITE;
    DWORD error = 0;
    size_t i;
    for (;;) {
        JOBOBJECT_BASIC_ACCOUNTING_INFORMATION accounting;
        DWORD message = 0;
        ULONG_PTR key = 0;
        LPOVERLAPPED detail = NULL;
        if (!GetQueuedCompletionStatus(port, &message, &key, &detail, wait_ms)) {
            error = GetLastError();
            if (wait_ms == 0 && detail == NULL && error == WAIT_TIMEOUT)
                error = 0;
            break;
        }
        /* The message's detail is the process's ID. */
        if (message == JOB_OBJECT_MSG_NEW_PROCESS || message == JOB_OBJECT_MSG_EXIT_PROCESS
            || message == JOB_OBJECT_MSG_ABNORMAL_EXIT_PROCESS)
            hold_process(&held, job, (DWORD)(ULONG_PTR)detail);
        if (key == (ULONG_PTR)job && message == JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT)
            fprintf(stderr, "nova-nix-sandbox: process %lu of the build reached its memory limit of %llu bytes\n",
                    (unsigned long)(ULONG_PTR)detail, plan->memory_cap);
        if (wait_ms == INFINITE) {
            if (!QueryInformationJobObject(job, JobObjectBasicAccountingInformation, &accounting, sizeof accounting,
                                           NULL)) {
                error = GetLastError();
                break;
            }
            if (accounting.ActiveProcesses == 0)
                wait_ms = 0;
        }
    }
    for (i = 0; i < held.count; i++) {
        if (error == 0 && WaitForSingleObject(held.processes[i].handle, INFINITE) == WAIT_FAILED)
            error = GetLastError();
        CloseHandle(held.processes[i].handle);
    }
    free(held.processes);
    return error;
}

/* ------------------------------------------------------------------------
 * The run
 * ------------------------------------------------------------------------ */

/* The attributes the builder starts with: the handles it inherits, which
 * must stay where they are until the list is deleted, and the
 * pseudoconsole it attaches to. */
static LPPROC_THREAD_ATTRIBUTE_LIST start_attributes(HANDLE *inherited, size_t count, HPCON console)
{
    SIZE_T size = 0;
    LPPROC_THREAD_ATTRIBUTE_LIST list;
    /* Asked of no list, the call fails, answering the size a list takes. */
    InitializeProcThreadAttributeList(NULL, START_ATTRIBUTE_COUNT, 0, &size);
    list = malloc(size);
    if (list == NULL)
        status_fail("attributes", ERROR_NOT_ENOUGH_MEMORY, NO_INDEX);
    if (!InitializeProcThreadAttributeList(list, START_ATTRIBUTE_COUNT, 0, &size))
        status_fail("attributes", (int)GetLastError(), NO_INDEX);
    if (!UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, inherited, count * sizeof *inherited,
                                   NULL, NULL)
        || !UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, console, sizeof console, NULL,
                                      NULL))
        status_fail("attributes", (int)GetLastError(), NO_INDEX);
    return list;
}

/* An inheritable handle to NUL, the builder's standard input, and an
 * inheritable copy of the build log, this process's standard error, for
 * its standard output and error. */
static void builder_handles(HANDLE *nul, HANDLE *log)
{
    SECURITY_ATTRIBUTES inheritable;
    inheritable.nLength = sizeof inheritable;
    inheritable.lpSecurityDescriptor = NULL;
    inheritable.bInheritHandle = TRUE;
    *nul = CreateFileW(L"NUL", GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE, &inheritable, OPEN_EXISTING, 0, NULL);
    if (*nul == INVALID_HANDLE_VALUE)
        status_fail("stdin", (int)GetLastError(), NO_INDEX);
    if (!DuplicateHandle(GetCurrentProcess(), GetStdHandle(STD_ERROR_HANDLE), GetCurrentProcess(), log, 0, TRUE,
                         DUPLICATE_SAME_ACCESS))
        status_fail("log", (int)GetLastError(), NO_INDEX);
}

/* Start the builder suspended, as SLOT's TOKEN, impersonating the slot
 * for the call so that the builder's image is opened with the slot's
 * access, and revert after it, on every path.  The start privileges are
 * enabled in this process's token before the impersonation and disabled
 * after the revert.  A start that fails, or a revert or a disabling that
 * does, fails this process. */
static PROCESS_INFORMATION start_builder(HANDLE token, WCHAR *command, WCHAR *environment, const WCHAR *build_dir,
                                         STARTUPINFOEXW *startup)
{
    PROCESS_INFORMATION process;
    BOOL started;
    DWORD error;
    DWORD disabled;
    memset(&process, 0, sizeof process);
    if ((error = set_own_privileges(SE_PRIVILEGE_ENABLED)) != 0)
        status_fail("privileges", (int)error, NO_INDEX);
    if (!ImpersonateLoggedOnUser(token))
        status_fail("impersonate", (int)GetLastError(), NO_INDEX);
    started = CreateProcessAsUserW(token, NULL, command, NULL, NULL, TRUE,
                                   CREATE_SUSPENDED | CREATE_UNICODE_ENVIRONMENT | EXTENDED_STARTUPINFO_PRESENT,
                                   environment, build_dir, &startup->StartupInfo, &process);
    error = started ? 0 : GetLastError();
    if (!RevertToSelf()) {
        DWORD revert_error = GetLastError();
        if (started)
            TerminateProcess(process.hProcess, ENDED_BUILD_EXIT_CODE);
        status_fail("revert", (int)revert_error, NO_INDEX);
    }
    /* After the revert: while the thread impersonates the slot, this
     * process's own token cannot be opened for the change. */
    disabled = set_own_privileges(0);
    if (!started)
        status_fail("exec", (int)error, NO_INDEX);
    if (disabled != 0) {
        TerminateProcess(process.hProcess, ENDED_BUILD_EXIT_CODE);
        status_fail("privileges", (int)disabled, NO_INDEX);
    }
    return process;
}

int backend_run(const struct plan *plan, char **argv)
{
    PSID slot = NULL;
    HANDLE token;
    struct console console;
    HANDLE job = NULL;
    HANDLE port = NULL;
    HANDLE inherited[2];
    WCHAR *environment;
    WCHAR *build_dir;
    WCHAR *command;
    LPPROC_THREAD_ATTRIBUTE_LIST attributes;
    STARTUPINFOEXW startup;
    PROCESS_INFORMATION process;
    HANDLE watcher;
    DWORD error;
    DWORD code = 0;
    int status;

    /* The builder's command line is the plan's; argv holds this process's
     * own, in the system's code page, which the core needs only to know
     * that a program was named. */
    (void)argv;

    /* The pseudoconsole's host starts as this process's account with a copy
     * of its token, so the privileges are disabled before it starts, whatever
     * the token's default, and enabled only for the call that starts the
     * builder. */
    if ((error = set_own_privileges(0)) != 0)
        status_fail("privileges", (int)error, NO_INDEX);
    token = slot_token(plan, &slot);
    sweep_before_build(slot);
    make_console(&console);
    make_job(plan, &job, &port);
    builder_handles(&inherited[0], &inherited[1]);
    environment = environment_block(plan);
    build_dir = widened(plan->build_dir, "build-dir", NO_INDEX);
    command = widened(plan->command_line, "command-line", NO_INDEX);
    attributes = start_attributes(inherited, sizeof inherited / sizeof inherited[0], console.console);

    memset(&startup, 0, sizeof startup);
    startup.StartupInfo.cb = sizeof startup;
    startup.StartupInfo.lpDesktop = logon_desktop;
    startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    startup.StartupInfo.hStdInput = inherited[0];
    startup.StartupInfo.hStdOutput = inherited[1];
    startup.StartupInfo.hStdError = inherited[1];
    startup.lpAttributeList = attributes;
    process = start_builder(token, command, environment, build_dir, &startup);
    if (!AssignProcessToJobObject(job, process.hProcess)) {
        error = GetLastError();
        TerminateProcess(process.hProcess, ENDED_BUILD_EXIT_CODE);
        status_fail("assign", (int)error, NO_INDEX);
    }
    /* From here a failure that ends this process ends the job's last
     * handle with it, and so the builder. */
    watcher = CreateThread(NULL, 0, watch_lifeline, job, 0, NULL);
    if (watcher == NULL)
        status_fail("lifeline", (int)GetLastError(), NO_INDEX);
    CloseHandle(watcher);
    if (ResumeThread(process.hThread) == (DWORD)-1)
        status_fail("resume", (int)GetLastError(), NO_INDEX);

    CloseHandle(process.hThread);
    CloseHandle(inherited[0]);
    CloseHandle(inherited[1]);
    CloseHandle(token);
    DeleteProcThreadAttributeList(attributes);
    free(attributes);
    free(command);
    free(build_dir);
    free(environment);

    error = wait_for_build(job, port, plan);
    CloseHandle(port);
    /* The builder's own handle, held since it started, is waited on too,
     * whatever came of its messages, so the exit code read is its last. */
    if (error == 0 && WaitForSingleObject(process.hProcess, INFINITE) == WAIT_FAILED)
        error = GetLastError();
    if (error != 0) {
        TerminateJobObject(job, ENDED_BUILD_EXIT_CODE);
        fprintf(stderr, "nova-nix-sandbox: cannot wait for the build's processes: Win32 error %lu\n",
                (unsigned long)error);
        status = EXIT_FAILURE;
    } else if (!GetExitCodeProcess(process.hProcess, &code)) {
        fprintf(stderr, "nova-nix-sandbox: cannot get exit status of process %lu: Win32 error %lu\n",
                (unsigned long)process.dwProcessId, (unsigned long)GetLastError());
        status = EXIT_FAILURE;
    } else {
        /* main's status reaches ExitProcess as these same 32 bits. */
        status = (int)code;
    }
    CloseHandle(process.hProcess);
    if (!sweep_after_build(slot))
        status = EXIT_FAILURE;
    close_console(&console);
    LocalFree(slot);
    return status;
}

/* ------------------------------------------------------------------------
 * The probe
 * ------------------------------------------------------------------------ */

const char *backend_probe(int *error)
{
    DWORD failed = set_own_privileges(SE_PRIVILEGE_ENABLED);
    /* Disabled again at once, as a run leaves them, so that the probe shows
     * the helper can do both and holds neither enabled while it ends. */
    if (failed == 0)
        failed = set_own_privileges(0);
    *error = (int)failed;
    return failed != 0 ? "privileges" : NULL;
}
