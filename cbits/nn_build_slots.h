/* The Windows build slots (Nix.Builder.BuildUser): the calls a service makes
 * to take a build account for one build and to hand it to the sandbox
 * helper.  A slot is a member of the build accounts' local group; its
 * lock is a file in the user pool that the service opens with no sharing,
 * which Windows refuses to every other open for as long as one handle to
 * the file exists, the helper's duplicate included; its token is a batch
 * logon of the account, made for one build.
 *
 * Each call answers 0, or the Win32 error code of the call that failed (a
 * 32-bit value), with *failed naming that call (a static string).  A text
 * a call returns is for the caller to release with LocalFree.
 *
 * The cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux, and the suite imports the logon and
 * the lock on every platform, so every other platform compiles a stub of
 * those two that answers NN_SLOT_NOT_ON_WINDOWS; the Haskell side picks
 * the platform's behaviour at compile time and never calls them there.
 * The other calls are declared and defined on Windows alone, the only
 * platform whose Haskell imports them. */
#ifndef NN_BUILD_SLOTS_H
#define NN_BUILD_SLOTS_H

#include <stdint.h>
#include <wchar.h>

#include "nn_status.h"

/* What a call answers where there is no Windows: the value of Windows'
 * ERROR_CALL_NOT_IMPLEMENTED. */
#define NN_SLOT_NOT_ON_WINDOWS 120UL

/* NN_SLOT_OWN_ACCOUNT, NN_SLOT_ADMINISTRATOR, NN_SLOT_PRIVILEGED,
 * NN_SLOT_INTEGRITY, NN_SLOT_GROUP, NN_SLOT_LACKS_GROUP and NN_SLOT_NOT_LOW
 * (nn_status.h) are the errors nn_slot_logon answers for an account it logged
 * on and will not give.  The account is the service's own, or its token is a
 * member of Administrators, a group that can change the store; or it holds a
 * privilege a standard user's token does not (*why names the first), or a
 * group other than the ones a batch logon of a local account holds and the
 * build accounts' group (*why names the first), or runs above the Medium
 * integrity level, as a process that may act outside its own build could.
 * No slot may be any of them.  A token that is not at the Low integrity
 * level once nn_slot_logon has lowered it there answers NN_SLOT_NOT_LOW. */

/* Log the local account NAME on with PASSWORD as a batch job, as one
 * build's logon, given the SID, in the string form, of the build accounts'
 * group GROUP the account was taken from, and give the primary token in
 * *token, the account's SID, in the string form ConvertSidToStringSidW
 * writes, in *sid, the SID of the logon session, which the token holds as
 * a group, in *logon, and the session's identifier, its high part above
 * its low part, in *session.  The token is lowered to the Low integrity
 * level.  Its default DACL grants all access to SYSTEM, to the user this
 * process runs as and to the logon session, and read access to its own
 * DACL to OWNER RIGHTS, which every process started with the token takes
 * for what it makes: a process of the account in another logon session
 * holds none of them, and can open nothing the build made.  The token is
 * not inheritable and no profile is loaded.
 *
 * Where CONTAINER, the SID of an AppContainer in the string form, is not
 * NULL, *contained is also the primary token of that container, made from
 * the logon before it is lowered, with the capabilities CAPABILITIES names,
 * a multi-string of SIDs in the string form, each ended by a NUL and the
 * list by another, at most eight; the token runs at Low, as every
 * container's does, and has the default DACL above with the container
 * granted all access beside the others, so that a process of the
 * container opens what it made again.  It is not inheritable, and NULL
 * where CONTAINER is.  A container with no list is
 * ERROR_INVALID_PARAMETER.  An account that is the one this process runs
 * as answers NN_SLOT_OWN_ACCOUNT; one whose token holds
 * Administrators as a group, whether or not the group is enabled,
 * NN_SLOT_ADMINISTRATOR; one whose token holds a privilege other than a
 * standard user's, enabled or not, NN_SLOT_PRIVILEGED, with the
 * privilege's name in *why; one whose token holds a group other than the
 * account's own, its primary group, GROUP, the logon's own, and Users,
 * Everyone, Authenticated Users, BATCH, LOCAL, CONSOLE LOGON, This
 * Organization, Local account, the NTLM authentication SID and the Medium
 * mandatory label, NN_SLOT_GROUP, with the group's name in *why; one whose
 * token does not hold GROUP as a mandatory, enabled group,
 * NN_SLOT_LACKS_GROUP, with its name in *why; and one whose token's
 * integrity level is above Medium NN_SLOT_INTEGRITY.  The
 * privileges are checked before the integrity level, which a privilege can
 * raise.  *token, *contained, *sid and *logon are NULL for every failure,
 * and *why is too but for NN_SLOT_PRIVILEGED, NN_SLOT_GROUP and
 * NN_SLOT_LACKS_GROUP.  *sid and *logon are released with LocalFree. */
uint32_t nn_slot_logon(const wchar_t *name, const wchar_t *password,
                       const wchar_t *group, const wchar_t *container,
                       const wchar_t *capabilities, wchar_t **sid,
                       wchar_t **logon, uint64_t *session, void **token,
                       void **contained, wchar_t **why, const char **failed);

/* Open, making it where it is missing, the lock file at PATH, with no
 * sharing at all, and give the handle in *lock.  A file that another open
 * holds answers ERROR_SHARING_VIOLATION: the slot is taken.  The handle
 * is not inheritable. */
uint32_t nn_slot_lock_open(const wchar_t *path, void **lock,
                           const char **failed);

#ifdef _WIN32

/* Duplicate the handle SOURCE of this process into the process PROCESS,
 * which must have been opened with the right to duplicate into it, with
 * the access SOURCE has and not inheritable, and give the handle's value
 * in that process in *copy.  The value means nothing in this one. */
uint32_t nn_slot_duplicate_into(void *process, void *source, void **copy,
                                const char **failed);

/* Whether the logon session whose identifier is SESSION is listed by the
 * system: *present is 1 or 0.  A session ends within moments of the last
 * handle to its token closing and the last process in it ending, so a
 * session that is still listed some time after is held by something. */
uint32_t nn_slot_session_present(uint64_t session, int *present,
                                 const char **failed);

/* How long the machine has run since it started, in milliseconds, the time
 * it slept included.  A session's identifier is unique only until the
 * machine restarts, so a caller that kept one from before tells it from a
 * later session of the same identifier by when the machine started. */
uint64_t nn_slot_uptime_milliseconds(void);

/* Whether the account with the SID ACCOUNT, in the string form, is logged
 * on in a session other than OWN, the session of the primary token TOKEN,
 * which is the account's, and ALSO, a second session to leave out, which a
 * caller with none gives as OWN: *found is 1 or 0, and *other the first such
 * session's identifier.  The sessions are asked of the system while this
 * thread answers for the account, and a session whose user the system will
 * not tell to that impersonation, which it is taken to refuse for every
 * account but this one's, is passed over as another account's.  An answer
 * of none is worth only as much as that: nn_slot_session_of asks the same of
 * a session known to be the account's, to show at run time that the system
 * does tell it. */
uint32_t nn_slot_other_logon(void *token, uint64_t own, uint64_t also,
                             const wchar_t *account, int *found,
                             uint64_t *other, const char **failed);

/* Whether the logon session SESSION is the account's, the account with the
 * SID ACCOUNT in the string form, as the system tells it to a thread that
 * impersonates the primary token TOKEN: *of is 1 or 0.  A session the
 * system refuses to tell, or that has ended, is the system's error, since
 * the question was about a session known to be the account's, and one it
 * does not tell of is an answer that nn_slot_other_logon cannot be relied
 * on for. */
uint32_t nn_slot_session_of(void *token, uint64_t session,
                            const wchar_t *account, int *of,
                            const char **failed);

/* End every process that runs as the account with the SID ACCOUNT, in the
 * string form, that this process may end, as the sandbox helper's sweep
 * does (nn_sweep.h), waiting up to WAIT_SECONDS in all: *ended is how many
 * it ended.  Answers 0 where a listing found none left running, and
 * otherwise the Win32 error of what it could not do, with *failed naming it
 * and *pid the process it concerns, or ERROR_TIMEOUT where processes were
 * still running when the wait ran out. */
uint32_t nn_slot_end_processes(const wchar_t *account, uint32_t wait_seconds,
                               uint64_t *ended, uint32_t *pid,
                               const char **failed);

/* The names of the privileges this process's token holds, enabled or not, in
 * the order the token lists them, as a multi-string: each name ends with a
 * NUL and the list with another.  *names is for the caller to release with
 * LocalFree, and is NULL where the call failed. */
uint32_t nn_slot_privileges(wchar_t **names, const char **failed);

/* Disable SeAssignPrimaryTokenPrivilege and SeIncreaseQuotaPrivilege, the
 * privileges that start a process as another account, and
 * SeCreateSymbolicLinkPrivilege, in this process's own token, where the token
 * holds them: they stay held, and a process this one starts afterwards has
 * them disabled too.  A privilege the token does not hold is left as it is.
 * Answers 0, or the Win32 error of the step that failed, with *failed naming
 * it. */
uint32_t nn_slot_disable_service_privileges(const char **failed);

/* The names of the accounts that are members of the local group GROUP, in
 * the order Windows lists them, without any domain, as a multi-string:
 * each name ends with a NUL and the list with another.  *names is NULL
 * where there is no such group. */
uint32_t nn_slot_members(const wchar_t *group, wchar_t **names,
                         const char **failed);

#endif

#endif
