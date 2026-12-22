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
 * A plan that names a container hands the helper a token of that less
 * privileged AppContainer, which the service made from the slot's logon:
 * the helper checks that the token is of an AppContainer whose SID is the
 * plan's, and starts the builder opted out of ALL APPLICATION PACKAGES,
 * which is what makes the container a less privileged one, so that only
 * what grants the container's own SID, one of its capabilities or ALL
 * RESTRICTED APPLICATION PACKAGES lets the build in, on top of what the
 * slot's account may.  A plan that names none takes a token of no
 * AppContainer, which the helper checks too, so that a build never runs in
 * a container it was not planned in, or outside one it was.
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
 * puts it on the window station Windows makes for its token's logon session
 * and that station's default desktop.  A process that loads user32 or gdi32
 * connects to its window station, and Windows checks each connection but
 * the one that makes the station against the access lists of the station
 * and of the desktop.  The lists it makes grant the logon's account and
 * Administrators and never a container, so in a container every process of
 * the build but the one that makes the station would end with 0xC0000142
 * when it loaded either library.  For a container the helper therefore
 * makes the station and its default desktop itself, before the builder
 * starts and before it starts any thread, impersonating the container's
 * token, whose logon the station is named for.  The lists grant the logon
 * and the container the rights a connection takes and nothing else, and
 * are labelled Low.  Once the desktop is made the helper takes the right to
 * make a desktop from the logon's and the container's entries, so that no
 * process of the build can make one, and it holds both objects until after
 * the build.  Windows gives the owner of an object the right to read and
 * change its list unless the list has an OWNER RIGHTS entry, so the desktop's
 * list and the list the station ends with grant OWNER RIGHTS the right to
 * read the list and no other.  The list the station is made with has no such
 * entry: the helper's own handle to the station is made with the right to
 * change the list, which it takes from that ownership, and narrowing the
 * list needs it.  A build in no container takes the station Windows makes,
 * which its account may connect to.
 *
 * CreateProcessAsUserW opens the builder's image with the access of the
 * thread that calls it, not of the token it starts the builder with.  So
 * the helper calls it impersonating the token it was given, the slot's or
 * its container's, and reverts after, so that a derivation cannot have the
 * build run an image only the service may read.  The service holds no
 * SeImpersonatePrivilege: Windows lets a process impersonate a token that a
 * logon it made itself gave, in the logon session it runs in, and where it
 * does not the build fails at the step "impersonate".
 *
 * The builder is attached to a pseudoconsole the helper owns, which what it
 * starts shares unless it asks for a console of its own.  The
 * pseudoconsole's output is the console's screen as terminal sequences, not
 * the build log, so a thread of the helper's reads it and drops it, which
 * also keeps the console from waiting on a full pipe.  The build log is the
 * builder's standard output and standard error, the helper's own standard
 * error, as on Linux, and its standard input is NUL; those two handles are
 * all it inherits.
 *
 * The builder starts suspended, is assigned to the build's job and is
 * then resumed, so no process it starts runs outside the job.  The job
 * kills its processes when its last handle closes, the helper's, so the
 * build ends with the helper however the helper ends.  It caps the memory
 * each process may commit where the plan names a cap, ends a process at an
 * unhandled exception at once, and grants no breakaway, so no process in
 * it can break away from it.  It nests in any job the helper is in, the
 * process library's among them.  The helper waits until the job holds no
 * process, as nova-nix waits for an unsandboxed build's job, and exits
 * with the builder's exit code.  Standard input, past the plan, is the
 * lifeline: a thread of the helper's reads it, and when it ends
 * terminates the job, after which the helper sweeps the slot's processes
 * and exits as it does when the build ends by itself.
 *
 * A build can still have a process started for it outside the job, as
 * WMI's Win32_Process.Create starts one, which then outlives the build,
 * holding what it copied from the build, the build log among them.  So,
 * as upstream ends every process of its build user before a build and
 * after it, the helper ends every process running as the slot's account
 * before the builder starts and once the job holds no process.  A listing
 * of the processes misses one started after it, so the helper lists them
 * again until a listing finds none of the slot's still running.  It can
 * end a process whose DACL grants it, as the DACL of every process the
 * slot starts does that keeps the default DACL the service gives the
 * slot's token; a process given a security descriptor that grants it
 * nothing is beyond the reach of any account without
 * SeDebugPrivilege, the helper's included.  A process of the slot's
 * account that is running when no build of it is, found before the build or
 * once the job held no process, was started outside the job.  The sweep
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
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

#include <windows.h>
#include <aclapi.h>
#include <sddl.h>

#include "backend.h"
#include "nn_container_token.h"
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
 * pseudoconsole, and, in a container, the opt-out of ALL APPLICATION
 * PACKAGES. */
#define START_ATTRIBUTE_COUNT 2
#define CONTAINED_ATTRIBUTE_COUNT 3

/* How long a sweep of the slot's processes may take, in all, to end those
 * it finds and come to a listing that finds none still running. */
#define SWEEP_WAIT_SECONDS 10

/* The Win32 error a sweep that outlasts its wait is reported with. */
#define SWEEP_TIMEOUT_ERROR ERROR_TIMEOUT

/* The name of the desktop a container's build runs on, the one a process
 * started with an empty desktop name is put on. */
#define DEFAULT_DESKTOP_NAME L"Default"

/* The rights a window station and a desktop grant for a connection: the set
 * with which the processes tried start, programs that load user32 and
 * shell32 and the command interpreter.  Which right each of them is needed
 * for has not been tried one by one.  The station's: READ_CONTROL reads
 * its access list, WINSTA_READATTRIBUTES its attributes,
 * WINSTA_ACCESSCLIPBOARD the clipboard and WINSTA_ACCESSGLOBALATOMS its
 * atom table.  The desktop's: READ_CONTROL reads its access list,
 * DESKTOP_READOBJECTS reads what is on it, DESKTOP_CREATEWINDOW and
 * DESKTOP_CREATEMENU make windows and menus, DESKTOP_ENUMERATE lists its
 * windows and DESKTOP_WRITEOBJECTS changes what is on it. */
#define STATION_CONNECT_RIGHTS \
    (READ_CONTROL | WINSTA_READATTRIBUTES | WINSTA_ACCESSCLIPBOARD | WINSTA_ACCESSGLOBALATOMS)
#define DESKTOP_CONNECT_RIGHTS                                                                        \
    (READ_CONTROL | DESKTOP_READOBJECTS | DESKTOP_CREATEWINDOW | DESKTOP_CREATEMENU | DESKTOP_ENUMERATE \
     | DESKTOP_WRITEOBJECTS)

/* The station's rights while the desktop is made: the connection's and
 * WINSTA_CREATEDESKTOP, which the container's token needs to make the
 * desktop and which the helper takes away once it has. */
#define STATION_MAKING_RIGHTS (STATION_CONNECT_RIGHTS | WINSTA_CREATEDESKTOP)

/* The rights the helper's own handle to the station is made with: all of
 * the station's, and the right to change its access list. */
#define STATION_HELD_RIGHTS (WINSTA_ALL_ACCESS | READ_CONTROL | WRITE_DAC)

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

int backend_write_log(const char *bytes, size_t length)
{
    HANDLE build_log = GetStdHandle(STD_ERROR_HANDLE);
    while (length > 0) {
        DWORD written = 0;
        DWORD chunk = length > MAXDWORD ? MAXDWORD : (DWORD)length;
        if (!WriteFile(build_log, bytes, chunk, &written, NULL))
            return (int)GetLastError();
        if (written == 0)
            return ERROR_WRITE_FAULT;
        bytes += written;
        length -= written;
    }
    return 0;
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

/* The SID of the container the plan names, for the caller to release with
 * LocalFree.  A plan that names none has no SID to answer, which no caller
 * asks. */
static PSID planned_container_sid(const struct plan *plan)
{
    PSID container = NULL;
    WCHAR *text = widened(plan->container_sid, "token-container", NO_INDEX);
    if (!ConvertStringSidToSidW(text, &container))
        status_fail("token-container", (int)GetLastError(), NO_INDEX);
    free(text);
    return container;
}

/* Whether TOKEN is of the AppContainer the plan names, or of none where
 * it names none.  An AppContainer's token runs at Low by construction, so
 * the integrity check holds for it too. */
static int of_planned_container(HANDLE token, const struct plan *plan)
{
    DWORD contained = 0;
    DWORD size = 0;
    union {
        TOKEN_APPCONTAINER_INFORMATION information;
        BYTE bytes[sizeof(TOKEN_APPCONTAINER_INFORMATION) + SECURITY_MAX_SID_SIZE];
    } container;
    PSID planned;
    int same;
    if (!GetTokenInformation(token, TokenIsAppContainer, &contained, sizeof contained, &size))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    if (plan->container_sid == NULL)
        return contained == 0;
    if (contained == 0)
        return 0;
    if (!GetTokenInformation(token, TokenAppContainerSid, &container, sizeof container, &size))
        status_fail("token", (int)GetLastError(), NO_INDEX);
    planned = planned_container_sid(plan);
    same = container.information.TokenAppContainer != NULL && EqualSid(container.information.TokenAppContainer, planned);
    LocalFree(planned);
    return same;
}

/* The slot's token the plan names, kept from every process this one
 * starts but the builder, once it is known to be a primary token whose
 * user is the plan's slot, that runs at the Low integrity level and that is
 * of the plan's container or of none as the plan says, whose SID goes in
 * *SLOT for the caller to release with LocalFree. */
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
    if (!of_planned_container(token, plan))
        status_fail("token-container", 0, NO_INDEX);
    return token;
}

/* ------------------------------------------------------------------------
 * The window station and desktop of a container
 * ------------------------------------------------------------------------ */

/* The window station and desktop the helper makes for a container's build
 * and holds from before the builder starts until after the build. */
struct window_objects {
    HWINSTA station;
    HDESK desktop;
};

/* The entries of the access list of a window object: the logon's, the
 * container's and OWNER RIGHTS'. */
#define WINDOW_ACL_ENTRIES 3

/* The rights the entry for OWNER RIGHTS grants: the owner of a window object
 * may read its access list and not change it.  Without the entry an owner
 * holds both, whatever the list grants.  A list's entry is given as a
 * pointer to its rights, and a list that has none as NULL, since an entry
 * that grants nothing is one too: it takes the owner's implicit rights and
 * gives none back. */
static const DWORD owner_rights_granted = READ_CONTROL;

/* An access list of WINDOW_ACL_ENTRIES allow entries, and the room the
 * largest SIDs take. */
union window_acl {
    ACL acl;
    BYTE bytes[sizeof(ACL) + WINDOW_ACL_ENTRIES * (sizeof(ACCESS_ALLOWED_ACE) + SECURITY_MAX_SID_SIZE)];
};

/* An access list of one entry, the mandatory label's. */
union label_acl {
    ACL acl;
    BYTE bytes[sizeof(ACL) + sizeof(SYSTEM_MANDATORY_LABEL_ACE) + SECURITY_MAX_SID_SIZE];
};

/* The security a window object is made with: its descriptor and the two
 * lists and the label's SID that the descriptor points at, which stay
 * where they are for as long as the descriptor is used. */
struct window_security {
    SECURITY_DESCRIPTOR descriptor;
    union window_acl dacl;
    union label_acl sacl;
    BYTE label[SECURITY_MAX_SID_SIZE];
};

/* A token's logon SID: a TOKEN_GROUPS of the one group, and the SID it
 * points at, which follows it in the buffer. */
union logon_sid {
    TOKEN_GROUPS groups;
    BYTE bytes[sizeof(TOKEN_GROUPS) + SECURITY_MAX_SID_SIZE];
};

/* Fill ACL with an allow entry of RIGHTS for each of LOGON and CONTAINER,
 * and, where OWNER_GRANTED is not NULL, one of *OWNER_GRANTED for OWNER
 * RIGHTS.  Answers 0, or the Win32 error of the call that failed. */
static DWORD fill_window_acl(union window_acl *acl, PSID logon, PSID container, DWORD rights,
                             const DWORD *owner_granted)
{
    BYTE owner_rights[SECURITY_MAX_SID_SIZE];
    DWORD owner_rights_size = sizeof owner_rights;
    if (!InitializeAcl(&acl->acl, sizeof *acl, ACL_REVISION)
        || !AddAccessAllowedAce(&acl->acl, ACL_REVISION, rights, logon)
        || !AddAccessAllowedAce(&acl->acl, ACL_REVISION, rights, container))
        return GetLastError();
    if (owner_granted == NULL)
        return 0;
    if (!CreateWellKnownSid(WinCreatorOwnerRightsSid, NULL, owner_rights, &owner_rights_size)
        || !AddAccessAllowedAce(&acl->acl, ACL_REVISION, *owner_granted, owner_rights))
        return GetLastError();
    return 0;
}

/* Fill SECURITY with the descriptor of a window object: a list that grants
 * RIGHTS to the logon and to the container, *OWNER_GRANTED to OWNER RIGHTS
 * unless that is NULL, and nothing to any other, and the Low integrity level
 * with no write up.  Answers 0, or the Win32 error of the call that
 * failed. */
static DWORD fill_window_security(struct window_security *security, PSID logon, PSID container, DWORD rights,
                                  const DWORD *owner_granted)
{
    DWORD label_size = sizeof security->label;
    DWORD error = fill_window_acl(&security->dacl, logon, container, rights, owner_granted);
    if (error != 0)
        return error;
    if (!CreateWellKnownSid(WinLowLabelSid, NULL, security->label, &label_size)
        || !InitializeAcl(&security->sacl.acl, sizeof security->sacl, ACL_REVISION)
        || !AddMandatoryAce(&security->sacl.acl, ACL_REVISION, 0, SYSTEM_MANDATORY_LABEL_NO_WRITE_UP, security->label)
        || !InitializeSecurityDescriptor(&security->descriptor, SECURITY_DESCRIPTOR_REVISION)
        || !SetSecurityDescriptorDacl(&security->descriptor, TRUE, &security->dacl.acl, FALSE)
        || !SetSecurityDescriptorSacl(&security->descriptor, TRUE, &security->sacl.acl, FALSE))
        return GetLastError();
    return 0;
}

/* Close what HELD holds, the desktop before the station it is on. */
static void close_window_objects(struct window_objects *held)
{
    if (held->desktop != NULL)
        CloseDesktop(held->desktop);
    if (held->station != NULL)
        CloseWindowStation(held->station);
    held->desktop = NULL;
    held->station = NULL;
}

static void fail_window_objects(struct window_objects *held, const char *stage, DWORD error) NO_RETURN;

/* Close what HELD holds, then fail the process at STAGE with ERROR. */
static void fail_window_objects(struct window_objects *held, const char *stage, DWORD error)
{
    close_window_objects(held);
    status_fail(stage, (int)error, NO_INDEX);
}

/* Make the default desktop of STATION with ATTRIBUTES, which is made on the
 * window station of the process that makes it, so the process is moved to
 * STATION for the call and back.  Answers the desktop, or NULL with the
 * Win32 error of the call that failed in *ERROR. */
static HDESK make_desktop(HWINSTA station, SECURITY_ATTRIBUTES *attributes, DWORD *error)
{
    HWINSTA previous = GetProcessWindowStation();
    HDESK desktop;
    *error = 0;
    if (previous == NULL || !SetProcessWindowStation(station)) {
        *error = GetLastError();
        return NULL;
    }
    desktop = CreateDesktopW(DEFAULT_DESKTOP_NAME, NULL, NULL, 0, GENERIC_ALL, attributes);
    if (desktop == NULL)
        *error = GetLastError();
    if (!SetProcessWindowStation(previous) && desktop != NULL) {
        *error = GetLastError();
        CloseDesktop(desktop);
        return NULL;
    }
    return desktop;
}

/* Make the window station of TOKEN's logon and its default desktop, for a
 * build in the container whose SID is CONTAINER and whose token TOKEN is:
 * the station and then the desktop, each with a list that grants the logon
 * and the container the rights a connection takes and nothing else.  The
 * thread impersonates the token while it makes them, since a window station
 * made with no name takes its caller's logon's name, and only a container's
 * token may make a desktop on a station that grants the container the right
 * to.  That right, which the station grants while the desktop is made, is
 * taken from the logon's and the container's entries once it is: no process
 * of the build can make a desktop.  The list the station is narrowed to and
 * the desktop's list also grant OWNER RIGHTS the right to read the list; the
 * list the station is made with does not, since the helper's handle to the
 * station is made with the right to change the list, which it holds through
 * ownership, and the narrowing needs it.  CWF_CREATE_ONLY fails the call
 * where a station of that name exists, which for a logon the service has
 * just made means that another process made it, and a build on a station
 * another made is not on one the lists above describe.  A step that fails
 * closes what is made and fails the process, as every step before the
 * builder starts does, at the stage that names it.  The station and the
 * desktop are left in *MADE, for close_window_objects. */
static void make_window_objects(HANDLE token, PSID container, struct window_objects *made)
{
    union logon_sid logon;
    struct window_security station_security;
    struct window_security desktop_security;
    union window_acl narrowed;
    SECURITY_ATTRIBUTES station_attributes;
    SECURITY_ATTRIBUTES desktop_attributes;
    DWORD size = 0;
    DWORD error;
    DWORD station_error = 0;
    DWORD desktop_error = 0;

    made->station = NULL;
    made->desktop = NULL;
    if (!GetTokenInformation(token, TokenLogonSid, &logon, sizeof logon, &size))
        fail_window_objects(made, "station", GetLastError());
    if (logon.groups.GroupCount != 1)
        fail_window_objects(made, "station", ERROR_NO_SUCH_LOGON_SESSION);
    if ((error = fill_window_security(&station_security, logon.groups.Groups[0].Sid, container, STATION_MAKING_RIGHTS,
                                      NULL))
            != 0
        || (error = fill_window_security(&desktop_security, logon.groups.Groups[0].Sid, container,
                                         DESKTOP_CONNECT_RIGHTS, &owner_rights_granted))
               != 0
        || (error = fill_window_acl(&narrowed, logon.groups.Groups[0].Sid, container, STATION_CONNECT_RIGHTS,
                                    &owner_rights_granted))
               != 0)
        fail_window_objects(made, "station", error);
    station_attributes.nLength = sizeof station_attributes;
    station_attributes.lpSecurityDescriptor = &station_security.descriptor;
    station_attributes.bInheritHandle = FALSE;
    desktop_attributes = station_attributes;
    desktop_attributes.lpSecurityDescriptor = &desktop_security.descriptor;

    if (!ImpersonateLoggedOnUser(token))
        fail_window_objects(made, "station", GetLastError());
    made->station = CreateWindowStationW(NULL, CWF_CREATE_ONLY, STATION_HELD_RIGHTS, &station_attributes);
    if (made->station == NULL)
        station_error = GetLastError();
    else
        made->desktop = make_desktop(made->station, &desktop_attributes, &desktop_error);
    if (!RevertToSelf())
        fail_window_objects(made, "revert", GetLastError());
    if (made->station == NULL)
        fail_window_objects(made, "station", station_error);
    if (made->desktop == NULL)
        fail_window_objects(made, "desktop", desktop_error);
    error = SetSecurityInfo(made->station, SE_WINDOW_OBJECT, DACL_SECURITY_INFORMATION, NULL, NULL, &narrowed.acl,
                            NULL);
    if (error != ERROR_SUCCESS)
        fail_window_objects(made, "station-access", error);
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
 * plan's memory cap on each process where it names one. */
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

/* Wait until the job holds no process, saying in the build log of each
 * process the plan's memory cap stopped, where it has one, that it did.
 * The port's messages wake
 * the wait, ACTIVE_PROCESS_ZERO among them, but the job's own count of
 * its processes says whether the build is over: a job a process of the
 * build makes nests in the build's, and its messages can reach the
 * build's port too.  Answers 0, or the Win32 error of a wait that
 * failed. */
static DWORD wait_for_build(HANDLE job, HANDLE port, const struct plan *plan)
{
    for (;;) {
        JOBOBJECT_BASIC_ACCOUNTING_INFORMATION accounting;
        DWORD message = 0;
        ULONG_PTR key = 0;
        LPOVERLAPPED detail = NULL;
        if (!GetQueuedCompletionStatus(port, &message, &key, &detail, INFINITE))
            return GetLastError();
        /* The message's detail is the process's ID. */
        if (key == (ULONG_PTR)job && message == JOB_OBJECT_MSG_PROCESS_MEMORY_LIMIT)
            fprintf(stderr, "nova-nix-sandbox: process %lu of the build reached its memory limit of %llu bytes\n",
                    (unsigned long)(ULONG_PTR)detail, plan->memory_cap);
        if (!QueryInformationJobObject(job, JobObjectBasicAccountingInformation, &accounting, sizeof accounting, NULL))
            return GetLastError();
        if (accounting.ActiveProcesses == 0)
            return 0;
    }
}

/* ------------------------------------------------------------------------
 * The run
 * ------------------------------------------------------------------------ */

/* The attributes the builder starts with: the handles it inherits, the
 * pseudoconsole it attaches to, and, where the plan names a container, the
 * policy that opts it out of ALL APPLICATION PACKAGES.  The list points at
 * the handles and the policy, which must stay where they are until it is
 * deleted. */
static LPPROC_THREAD_ATTRIBUTE_LIST start_attributes(HANDLE *inherited, size_t count, HPCON console,
                                                     const struct plan *plan, DWORD *packages_policy)
{
    DWORD attributes = plan->container_sid != NULL ? CONTAINED_ATTRIBUTE_COUNT : START_ATTRIBUTE_COUNT;
    SIZE_T size = 0;
    LPPROC_THREAD_ATTRIBUTE_LIST list;
    /* Asked of no list, the call fails, answering the size a list takes. */
    InitializeProcThreadAttributeList(NULL, attributes, 0, &size);
    list = malloc(size);
    if (list == NULL)
        status_fail("attributes", ERROR_NOT_ENOUGH_MEMORY, NO_INDEX);
    if (!InitializeProcThreadAttributeList(list, attributes, 0, &size))
        status_fail("attributes", (int)GetLastError(), NO_INDEX);
    if (!UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, inherited, count * sizeof *inherited,
                                   NULL, NULL)
        || !UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_PSEUDOCONSOLE, console, sizeof console, NULL,
                                      NULL))
        status_fail("attributes", (int)GetLastError(), NO_INDEX);
    if (plan->container_sid != NULL
        && !UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_ALL_APPLICATION_PACKAGES_POLICY,
                                      packages_policy, sizeof *packages_policy, NULL, NULL))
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

/* Start the builder suspended, as SLOT's TOKEN, impersonating the token
 * for the call so that the builder's image is opened with the slot's
 * access, and in a container with the container's too, and revert after
 * it, on every path.  The start privileges are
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

/* Why a builder's token is refused, for the error of the build. */
static const char *container_refusal(enum nn_container_verdict verdict)
{
    switch (verdict) {
    case NN_CONTAINER_NONE:
        return "is of no AppContainer";
    case NN_CONTAINER_NOT_LESS_PRIVILEGED:
        return "is of an AppContainer that is not a less privileged one";
    case NN_CONTAINER_OTHER:
        return "is of another AppContainer than the plan's";
    case NN_CONTAINER_UNREAD:
        return "cannot be read";
    case NN_CONTAINER_PLANNED:
        break;
    }
    return "is the plan's";
}

/* Refuse the builder PROCESS, which is started and suspended, unless the
 * token it runs with is of the less privileged AppContainer whose SID is
 * CONTAINER, the plan's.  The helper checks the token it hands the start,
 * but a builder's container is what the system made of that token and of the
 * start's attributes, which is what the build runs in; one that is not the
 * plan's, or whose token cannot be read, is ended, and waited for, and the
 * process fails at "container". */
static void check_builder_container(const PROCESS_INFORMATION *process, PSID container)
{
    HANDLE token = NULL;
    DWORD error = 0;
    enum nn_container_verdict verdict;
    if (OpenProcessToken(process->hProcess, TOKEN_QUERY, &token)) {
        verdict = nn_token_container(token, container, &error);
        CloseHandle(token);
    } else {
        error = GetLastError();
        verdict = NN_CONTAINER_UNREAD;
    }
    if (verdict == NN_CONTAINER_PLANNED)
        return;
    fprintf(stderr, "nova-nix-sandbox: the builder's token %s", container_refusal(verdict));
    if (verdict == NN_CONTAINER_UNREAD)
        fprintf(stderr, ": Win32 error %lu", (unsigned long)error);
    fputc('\n', stderr);
    if (TerminateProcess(process->hProcess, ENDED_BUILD_EXIT_CODE))
        WaitForSingleObject(process->hProcess, INFINITE);
    status_fail("container", (int)error, NO_INDEX);
}

int backend_run(const struct plan *plan, char **argv)
{
    PSID slot = NULL;
    PSID container = NULL;
    HANDLE token;
    struct window_objects objects;
    struct console console;
    HANDLE job = NULL;
    HANDLE port = NULL;
    HANDLE inherited[2];
    DWORD packages_policy = PROCESS_CREATION_ALL_APPLICATION_PACKAGES_OPT_OUT;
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
    /* Before the pseudoconsole's thread starts, so that no other code of
     * this process touches window stations while its own is switched, which
     * make_desktop undoes before the builder starts. */
    objects.station = NULL;
    objects.desktop = NULL;
    if (plan->container_sid != NULL) {
        container = planned_container_sid(plan);
        make_window_objects(token, container, &objects);
    }
    make_console(&console);
    make_job(plan, &job, &port);
    builder_handles(&inherited[0], &inherited[1]);
    environment = environment_block(plan);
    build_dir = widened(plan->build_dir, "build-dir", NO_INDEX);
    command = widened(plan->command_line, "command-line", NO_INDEX);
    attributes = start_attributes(inherited, sizeof inherited / sizeof inherited[0], console.console, plan,
                                  &packages_policy);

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
    if (container != NULL)
        check_builder_container(&process, container);
    log_ready();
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
    close_window_objects(&objects);
    close_console(&console);
    LocalFree(container);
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
