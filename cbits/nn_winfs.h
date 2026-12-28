/* Platform calls the library makes on Windows: the filesystem
 * capabilities the store layer uses, the limits of a builder's job, and
 * the daemon's named pipe with the accounts its clients are named by.
 * The cabal c-sources entry is unconditional and the C99 strict job
 * lints every C file under cbits on Linux, so every other platform
 * compiles a constant 0 stub of the case-sensitivity call; the Haskell
 * side picks the platform's answer at compile time and never calls it.
 * The access-control, job, pipe and account calls are declared and
 * defined on Windows alone, the only platform that calls them. */
#ifndef NN_WINFS_H
#define NN_WINFS_H

#include <wchar.h>

#include "nn_status.h"

/* Make an EMPTY directory's namespace case-sensitive (the NTFS
 * per-directory flag, the same mechanism WSL uses to host Linux trees).
 * Returns 1 on success, 0 when refused or unsupported - a non-NTFS
 * volume, policy, a non-empty directory, or a non-Windows build - and
 * the caller falls back to the case-hack.  The check guards external
 * input (NAR trees choose which directories need it), so the failure
 * path is a live branch, never an assert. */
int nn_dir_set_case_sensitive(const wchar_t *path);

#ifdef _WIN32

/* The SID of the user this process runs as, its token's user, in the
 * string form ConvertSidToStringSidW writes ("S-1-5-21-..."), written to
 * *sid for the caller to release with LocalFree.  Returns 0, or the
 * Win32 error code of the call that failed, with *failed naming that
 * call (a static string) and *sid NULL. */
unsigned long nn_token_user_sid(wchar_t **sid, const char **failed);

/* Create the directory at path with the security descriptor the SDDL
 * string describes, in the one CreateDirectoryW call that makes it, so
 * the directory never exists with the access control list its parent
 * would pass down.  Returns 0, or the Win32 error code (a DWORD) of the
 * step that failed: ERROR_ALREADY_EXISTS when anything already has the
 * name, a file as well as a directory. */
unsigned long nn_dir_create_sddl(const wchar_t *path, const wchar_t *sddl);

/* Create the file at path with the security descriptor the SDDL string
 * describes, in the one call that makes it, so the file never exists with
 * the access control list its directory would pass down, and set
 * *created to 1.  A file already there is opened instead, keeps its own
 * list, and *created is 0.  The file is opened for writing, with reading
 * and writing shared, and closed again.  One attempt: an open another
 * process's refuses for sharing is ERROR_SHARING_VIOLATION, for the
 * caller to try again.  Returns 0, or the Win32 error code of the step
 * that failed. */
unsigned long nn_file_create_sddl(const wchar_t *path, const wchar_t *sddl,
                                  int *created);

/* The owner and DACL of the entry at path itself, a link read as itself
 * and not followed, as the self-relative security descriptor
 * GetSecurityInfo returns, written to *descriptor for the caller to
 * release with LocalFree, with its length in bytes in *length.  Returns
 * 0, or the Win32 error code of the call that failed, with *failed naming
 * that call (a static string) and *descriptor NULL: ERROR_FILE_NOT_FOUND
 * or ERROR_PATH_NOT_FOUND from CreateFileW when nothing has the name. */
unsigned long nn_entry_security(const wchar_t *path, void **descriptor,
                                unsigned long *length, const char **failed);

/* The attributes of the entry at path itself, a link read as itself and
 * not followed, as GetFileInformationByHandle gives them, written to
 * *attributes: FILE_ATTRIBUTE_REPARSE_POINT is set for any reparse point,
 * a link among them.  Returns 0, or the Win32 error code of the call that
 * failed, with *failed naming that call (a static string) and *attributes
 * 0: ERROR_FILE_NOT_FOUND or ERROR_PATH_NOT_FOUND from CreateFileW when
 * nothing has the name, and ERROR_INVALID_NAME when it is a name Windows
 * cannot hold. */
unsigned long nn_entry_attributes(const wchar_t *path,
                                  unsigned long *attributes,
                                  const char **failed);

/* Whether this process's token is granted the access rights given
 * (winnt.h's FILE_LIST_DIRECTORY, FILE_ADD_FILE and the like, ORed) by the
 * owner and DACL of the directory at path, a link followed.  The rights
 * are checked against the descriptor and the directory is not opened for
 * them, since an open made for backup intent passes whatever the DACL says
 * for a token whose backup or restore privilege is enabled, and a write
 * does not.  Returns 0 and sets *granted to 1 or 0, or returns the Win32
 * error code of the call that failed, named in *failed (ERROR_FILE_NOT_FOUND
 * or ERROR_PATH_NOT_FOUND where nothing has the name). */
unsigned long nn_dir_access(const wchar_t *path, unsigned long access,
                            int *granted, const char **failed);

/* The SID of the local group the name names on this machine, in the
 * string form ConvertSidToStringSidW writes, written to *sid for the
 * caller to release with LocalFree; *sid is NULL where the machine has no
 * local group of that name, none at all or an account of another kind.
 * Returns 0, or the Win32 error code of the call that failed, with
 * *failed naming that call (a static string) and *sid NULL. */
unsigned long nn_local_group_sid(const wchar_t *name, wchar_t **sid,
                                 const char **failed);

/* The self-relative security descriptor the SDDL string describes,
 * written to *descriptor for the caller to release with LocalFree.
 * Returns 0, or the Win32 error code. */
unsigned long nn_descriptor_from_sddl(const wchar_t *sddl, void **descriptor);

/* Give the entry at path itself, a link not followed, the DACL,
 * protected, of the security descriptor given, and its owner when it
 * names one; an entry given no owner keeps its own.  A mandatory label
 * in the descriptor's system access list is written too, which needs the
 * caller's integrity level to be at least the label's.  Returns 0, or
 * the Win32 error code of the call that failed, with *failed naming that
 * call (a static string). */
unsigned long nn_entry_set_owner_dacl(const wchar_t *path, void *descriptor,
                                      const char **failed);

/* Give the open node the DACL, protected, of the security descriptor
 * given, and pass its entries on to everything below the node, as
 * nn_entry_set_owner_dacl does by path.  The owner and the label stay.
 * The handle holds READ_CONTROL and WRITE_DAC.  Returns 0, or the Win32
 * error code of the call that failed, with *failed naming that call (a
 * static string). */
unsigned long nn_node_set_tree_dacl(void *node, void *descriptor,
                                    const char **failed);

/* Add JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION to the limits of the
 * job whose handle is given, keeping the others, so that a process of
 * the job that meets an unhandled exception ends with the exception's
 * code as its exit code, and Windows Error Reporting is not invoked.
 * Returns 0, or the Win32 error code of the call that failed, with
 * *failed naming that call (a static string). */
unsigned long nn_job_die_on_unhandled_exception(void *job, const char **failed);

/* The end of a job: its own handle of the job, the completion port the
 * job reports to, and a handle of each process of the job the end has
 * learned of and not yet seen exit, which it waits on.  A process leaves
 * the job's count of its active processes, and the job's list of them,
 * while its exit is under way, before its handle is signalled, which
 * Windows does only once the process has closed every handle it held.
 * The end learns each process from the port's messages, which name each
 * process the job starts and each that begins to exit, and from the job's
 * list as it is made and as it ends the job, the backstop for messages
 * Windows does not assure the delivery of.  Its calls may be made from two
 * threads at once, one draining it and one ending it. */
struct nn_job_end;

/* Make the end of the job whose handle is given, for nn_job_end_close,
 * with its port attached and its list read.  A failure to attach the port
 * or to read the list is kept for nn_job_end_failure, and the end goes on
 * without.  Returns 0, or the Win32 error code of the call that failed,
 * with *failed naming that call (a static string). */
unsigned long nn_job_end_open(void *job, struct nn_job_end **end,
                              const char **failed);

/* Take one message of the job's, waiting up to timeout_ms milliseconds for
 * it, or, where none comes, let go of each process held that has exited.
 * *woken is 1 where the message taken is nn_job_end_wake's, which ends the
 * draining, and 0 otherwise.  Returns 0, or the Win32 error code of the
 * call that failed, with *failed naming that call (a static string), a
 * failure the end keeps for nn_job_end_failure, which ends the draining
 * too.  An end with no port answers ERROR_INVALID_HANDLE with *failed
 * NULL. */
unsigned long nn_job_end_drain(struct nn_job_end *end, unsigned long timeout_ms,
                               int *woken, const char **failed);

/* End the job: learn each process in its list, then terminate it, as the
 * process library's terminateProcess does, with exit code 1.  The job is
 * terminated whatever the learning came to; a failure of it is kept for
 * nn_job_end_failure.  A process learned from then on is one a process of
 * the job started as it was being ended, and the job is terminated again.
 * A job whose processes have all exited may refuse to be terminated, which
 * is no failure. */
void nn_job_end_terminate(struct nn_job_end *end);

/* Wake a drain or a wait on the end's port with a message that says
 * nothing of the job: a drain that takes it says so, and stops; a wait
 * passes over it. */
void nn_job_end_wake(struct nn_job_end *end);

/* Wait up to timeout_ms milliseconds for the job an end has terminated to
 * be over: *ended is 1 once its count of active processes is 0 and every
 * process the end learned of has exited, and 0 when a message of the
 * job's, or the time, ended the wait first.  Returns 0, or the Win32 error
 * code of the call that failed, with *failed naming that call (a static
 * string). */
unsigned long nn_job_end_await(struct nn_job_end *end, unsigned long timeout_ms,
                               int *ended, const char **failed);

/* The first failure to watch the job the end went on without, 0 where
 * there was none, with *failed naming the call that failed (a static
 * string). */
unsigned long nn_job_end_failure(struct nn_job_end *end, const char **failed);

/* Close an end's handles and free it, once no call on it is under way. */
void nn_job_end_close(struct nn_job_end *end);

/* Watch the process whose handle is given: *watched is a handle of the
 * process of the watch's own, for nn_process_unwatch.  Returns 0, or the
 * Win32 error code of the call that failed, with *failed naming that call
 * (a static string). */
unsigned long nn_process_watch(void *process, void **watched,
                               const char **failed);

/* Wait up to timeout_ms milliseconds for the process a watch is on to
 * exit: *exited is 1 once it has, and 0 when the time ended the wait
 * first.  Returns 0, or the Win32 error code of the call that failed,
 * with *failed naming that call (a static string). */
unsigned long nn_process_await_exit(void *process, unsigned long timeout_ms,
                                    int *exited, const char **failed);

/* Close a watch's handle of its process. */
void nn_process_unwatch(void *watched);

/* The daemon's named pipe.  Every handle is opened for overlapped I/O, so
 * one connection can be read and written at once from two threads, and
 * every call that waits also wakes when the event stop is set, which
 * cancels what it waited on: the caller sets stop to interrupt it.  Each
 * returns 0, or the Win32 error code of the call that failed with *failed
 * naming that call (a static string): ERROR_OPERATION_ABORTED when stop
 * was set first. */

/* Create an instance of the pipe at name (\\.\pipe\NAME): duplex, in byte
 * mode, refusing clients on other machines, with the security descriptor
 * the SDDL string describes.  With first nonzero it is created with
 * FILE_FLAG_FIRST_PIPE_INSTANCE, so it fails with ERROR_ACCESS_DENIED
 * where the pipe already exists.  *pipe gets the instance's handle. */
unsigned long nn_pipe_create(const wchar_t *name, int first,
                             const wchar_t *sddl, void **pipe,
                             const char **failed);

/* Wait until a client connects to the instance.  A client that connected
 * and closed its end before the wait is dropped and waited past. */
unsigned long nn_pipe_accept(void *pipe, void *stop, const char **failed);

/* Read up to size bytes into buffer, waiting until some arrive; *got gets
 * how many.  ERROR_BROKEN_PIPE once the other end has closed and all it
 * wrote has been read. */
unsigned long nn_pipe_read(void *pipe, void *buffer, unsigned long size,
                           void *stop, unsigned long *got,
                           const char **failed);

/* Write all size bytes of buffer, waiting until the pipe takes them. */
unsigned long nn_pipe_write(void *pipe, const void *buffer,
                            unsigned long size, void *stop,
                            const char **failed);

/* Whether the other end of the pipe has closed: *closed gets 1 if it has
 * and 0 if it is still open.  It is a peek at the pipe, which reads
 * nothing, and it does not wait. */
unsigned long nn_pipe_peer_closed(void *pipe, int *closed,
                                  const char **failed);

/* Who the client connected to the instance is, read from its token by
 * impersonating it, which the pipe allows as soon as the client has
 * connected, before it has sent anything: *process gets its process ID;
 * *restricted is nonzero for a restricted token or one whose user is held
 * for deny only; and *sids gets the token's user and then each group the
 * token holds enabled and not for deny only, each SID in the string form
 * ConvertSidToStringSidW writes and ended by a NUL, *chars wide characters
 * in all, for the caller to release with LocalFree.  The impersonation and
 * its end are this one call, so the calling thread runs nothing else as
 * the client. */
unsigned long nn_pipe_client(void *pipe, unsigned long *process,
                             int *restricted, wchar_t **sids,
                             unsigned long *chars, const char **failed);

/* Open a client's end of the pipe at name, asking for the access given,
 * and letting the daemon identify the client but not act as it.  While
 * every instance is busy it waits for one, for as long as the daemon's
 * instances say, and again where another client took it, going back to wait
 * for about a minute, and gives ERROR_PIPE_BUSY if none frees.  Windows says busy as well
 * of a pipe that is not there while it starts the service that makes it, and
 * a wait for that pipe ends after 30 seconds.  *waited is 1 where it was a
 * wait that failed, so that ERROR_FILE_NOT_FOUND with 0 says that Windows
 * starts nothing that makes the pipe, and with 1 that what was to make it has
 * not. */
unsigned long nn_pipe_open(const wchar_t *name, unsigned long access,
                           void **pipe, int *waited, const char **failed);

/* The SID of the account that owns the pipe the handle is open to, in the
 * string form ConvertSidToStringSidW writes, written to *sid for the
 * caller to release with LocalFree; *sid is NULL where the pipe has no
 * owner.  Reading it takes READ_CONTROL on the handle, which the access
 * nn_pipe_open is given includes. */
unsigned long nn_pipe_owner(void *pipe, wchar_t **sid, const char **failed);

/* The integrity level of the pipe the handle is open to, its mandatory
 * label's RID (0x2000 for Medium, 0x1000 for Low), written to *level: that
 * of its label where it has one, and Medium where it has none, as Windows
 * reads an object with no label.  A pipe a process running at Low makes
 * has the Low label, and one a process running at Medium or above makes
 * has none, so the level says whether a process below Medium made it.
 * Reading it takes READ_CONTROL on the handle. */
unsigned long nn_pipe_integrity(void *pipe, unsigned long *level,
                                const char **failed);

/* The integrity level of the entry at path itself, a link read as itself
 * and not followed, as nn_pipe_integrity reads a pipe's: its mandatory
 * label's RID, or Medium where it has none.  A label that is inherit-only,
 * an entry for what a directory holds, is not the directory's own and
 * counts as none.  Returns 0, or the Win32 error
 * code of the call that failed, with *failed naming that call (a static
 * string). */
unsigned long nn_entry_integrity(const wchar_t *path, unsigned long *level,
                                 const char **failed);

/* The SID a daemon running with the token makes its pipe's owner, in the
 * string form ConvertSidToStringSidW writes, written to *sid for the
 * caller to release with LocalFree: BUILTIN\Administrators where the token
 * holds that group enabled, not for deny only, and with the right to own
 * objects as it, which is how an elevated administrator's token holds it,
 * and the token's user otherwise.  A process without the restore
 * privilege can give an object it makes no other owner than its token's
 * user or a group its token holds that way.  The token is the handle of
 * one opened for TOKEN_QUERY, or NULL for this process's. */
unsigned long nn_token_pipe_owner(void *token, wchar_t **sid,
                                  const char **failed);

/* Whether the pipe at path (\\.\pipe\NAME, NAME given apart as name)
 * exists, read from the listing of the machine's pipes, which connects to
 * no instance and does not wait: *present gets 1 or 0.  The name is
 * compared as Windows compares a pipe's, ignoring case. */
unsigned long nn_pipe_present(const wchar_t *path, const wchar_t *name,
                              int *present, const char **failed);

/* Which kind of account nn_account_sid is to find: a user, among which
 * the well-known accounts that run processes (SYSTEM, a service's virtual
 * account), or a group, local, global or well-known. */
enum { NN_ACCOUNT_USER = 0, NN_ACCOUNT_GROUP = 1 };

/* The SID an account's name names, as LookupAccountNameW finds one, in the
 * string form ConvertSidToStringSidW writes, to *sid for the caller to
 * release with LocalFree.  A name with no backslash and no @ is an account
 * of this machine alone, which a domain's accounts of the same name never
 * answer, so a domain does not decide who a bare name is; NAME@DOMAIN and
 * DOMAIN\NAME name the domain.  *sid is NULL where no account of the kind
 * has the name: ERROR_NONE_MAPPED, a name too long for any account, and an
 * account of another kind.  Any other failure is returned as one, so a
 * lookup that could not be made is not taken for an answer. */
unsigned long nn_account_sid(const wchar_t *name, int kind, wchar_t **sid,
                             const char **failed);

/* Every group the account whose SID is given in string form belongs to, as
 * Windows computes them for a logon of the account (local groups, domain
 * groups they nest in, and the well-known groups of every logon), from the
 * account itself and so whatever token a client presents: each SID in the
 * string form ConvertSidToStringSidW writes and ended by a NUL, *chars
 * wide characters in all, written to *sids for the caller to release with
 * LocalFree.  Returns the Win32 error code of the call that failed where
 * Windows cannot say, as for an account it does not know. */
unsigned long nn_account_groups(const wchar_t *sid, wchar_t **sids,
                                unsigned long *chars, const char **failed);

/* The name of the account whose SID is given in string form, DOMAIN\NAME
 * or NAME where the account has no domain, to *name for the caller to
 * release with LocalFree; *name is NULL where no account has the SID. */
unsigned long nn_account_name(const wchar_t *sid, wchar_t **name,
                              const char **failed);

/* Whether the account whose SID is given in string form is a member of the
 * local Administrators group, directly or through a group it nests in, as
 * Windows computes the groups of a logon of the account (the source
 * nn_account_groups reads), so *member gets 1 or 0.  Returns the Win32 error
 * code of the call that failed where Windows cannot say, as for an account
 * it does not know or a domain it cannot reach; *member is 0 then. */
unsigned long nn_account_is_administrator(const wchar_t *sid, int *member,
                                          const char **failed);

/* A filesystem node is opened once and everything a handover does to it is
 * done through that handle, so what is read and what is written are one
 * file even where a name changes between the two.  Each returns 0, or the
 * Win32 error code of the call that failed, with *failed naming that call
 * (a static string).  A node's handle is released with CloseHandle.
 *
 * Every open of a node, nn_node_reopen's included, asks for
 * FILE_COMPLETE_IF_OPLOCKED, so an open that conflicts with an oplock
 * another process holds completes while the break is pending, in place of
 * waiting for the holder to acknowledge it.  That is all it does, and only
 * for the open: a call on the handle that conflicts with the oplock, such
 * as a deletion (nn_node_delete, nn_node_delete_plain), a rename
 * (nn_node_rename, nn_node_rename_plain, nn_node_rename_new), a link
 * (nn_node_link), a read (nn_node_read_into), a write (nn_node_write), a
 * copy of a file's data (nn_node_copy_data), the deletion of a stream
 * (nn_node_strip) or the setting of a security descriptor
 * (nn_node_set_security, nn_node_restore_security), may wait for the holder
 * to acknowledge the break, and the system sets no limit to that wait.
 * Which of them do depends on the level of the oplock and on the call, so
 * each of these calls is bounded here whether or not it is known to wait:
 * each system call that can wait is given NN_HELD_NODE_WAIT_SECONDS, a read
 * or a write once for each chunk it moves, and one that has not ended by
 * then is cancelled and, where it failed, answers NN_NODE_HELD whatever
 * error the cancel gave it; a call that completes in spite of the cancel is
 * a success.  The bound is also set on the setting of an extended
 * attribute.  A call cut off may have changed the node in part (a write
 * leaves the bytes of the chunks before it), and the caller treats the node
 * as one another process holds open and does not let go.
 *
 * Every open is made for backup intent, so that a token that holds the
 * backup or restore privilege, enabled, passes a node's access list on every
 * open of it, and one without them is checked against the list on every
 * open of it. */

/* NN_NODE_HELD (nn_status.h) is the status of a call that was cancelled
 * for waiting longer than NN_HELD_NODE_WAIT_SECONDS on another process. */

/* How long each system call that can wait on another process is given, in
 * seconds: the time a Windows file server gives a client to acknowledge an
 * oplock break by default (the server's OplockBreakWait), so that a holder
 * that answers a break within what Windows itself allows is not cut off. */
#define NN_HELD_NODE_WAIT_SECONDS 35

/* Open the node at path, a link not followed, to read its attributes and
 * its owner and DACL, to write both, and to list it where it is a
 * directory.  No right to its data or to delete it is asked for, so what
 * another process holds open for those, as a running daemon holds a store's
 * database, does not refuse the open. */
unsigned long nn_node_open(const wchar_t *path, void **node,
                           const char **failed);

/* Open the node at path, a link not followed, as nn_node_open does, for the
 * access given (winnt.h's rights, ORed) in place of the access that asks
 * for, and SYNCHRONIZE, which a handle needs to keep a file position.  No
 * other right is added: CreateFileW adds FILE_READ_ATTRIBUTES to the access
 * it is given and an NtCreateFile open does not, so a handle that is to be
 * asked for its attributes (nn_node_info, nn_node_size, a deletion that
 * reads them) is opened with FILE_READ_ATTRIBUTES named.  The path is
 * converted to the NT form the system opens by as CreateFileW converts it,
 * and a path that cannot be converted fails with the system's reason, which
 * is no answer about whether anything is at the path. */
unsigned long nn_node_open_access(const wchar_t *path, unsigned long access,
                                  void **node, const char **failed);

/* Open the node at path, a link not followed, for DELETE alone, and not for
 * synchronous I/O, so that no SYNCHRONIZE is asked for.  DELETE is granted
 * by the node's directory where it lets the caller delete what it holds
 * (FILE_DELETE_CHILD), whatever the node's own access list grants, and
 * SYNCHRONIZE only by that list: the store's directory gives the service
 * the first over an entry a build account made with a list that grants the
 * service nothing.  The handle is for nn_node_rename and
 * nn_node_rename_plain: the system finishes a rename before the call
 * returns on such a handle as on any other. */
unsigned long nn_node_open_to_move(const wchar_t *path, void **node,
                                   const char **failed);

/* Open the entry of the directory whose handle is parent that has the file
 * ID given, as listed by nn_node_children, a link not followed, with the
 * rights nn_node_open asks for; the right to list is asked for only where
 * directory is nonzero.  The entry is found by its ID in the volume the
 * parent is on, and no name is looked up, so what is opened is the file
 * that was listed, whatever the names have become.  An entry removed since
 * it was listed answers ERROR_FILE_NOT_FOUND or ERROR_INVALID_PARAMETER. */
unsigned long nn_node_open_child(void *parent, unsigned long long id,
                                 int directory, void **node,
                                 const char **failed);

/* nn_node_open_child with the rights to read the entry's attributes and its
 * owner and DACL and no more (FILE_READ_ATTRIBUTES and READ_CONTROL), so
 * that an entry an install only looks at is opened with nothing it could
 * be refused for but the right to read its list.  Listing the parent grants
 * neither right: an account that does not own the entry, and whose list the
 * entry's own gives no READ_CONTROL, is refused with ERROR_ACCESS_DENIED. */
unsigned long nn_node_open_child_read(void *parent, unsigned long long id,
                                      void **node, const char **failed);

/* What nn_node_entry does with the entry: open one of either kind, open
 * one that must be a directory, make a file, or make a directory.
 * NN_ENTRY_EXACT_CASE, ORed with one of them, does not ask for a
 * case-insensitive lookup of the name.  Whether that gives an exact match
 * is the system's to say: it does in a directory whose per-directory
 * case-sensitivity flag is set, and where the system-wide setting that
 * makes every lookup insensitive is off, and otherwise the volume's own
 * case rules apply.  NN_ENTRY_WRITE_THROUGH, ORed with one of them, opens a
 * handle by which NTFS puts each change on the disk before the call that
 * makes it returns: bytes, a rename, a link and a deletion alike. */
#define NN_ENTRY_OPEN 0
#define NN_ENTRY_OPEN_DIRECTORY 1
#define NN_ENTRY_CREATE 2
#define NN_ENTRY_CREATE_DIRECTORY 3
#define NN_ENTRY_EXACT_CASE 0x100
#define NN_ENTRY_WRITE_THROUGH 0x200

/* Open the entry called name of the directory whose handle is parent, as
 * mode says (NN_ENTRY_*), through the handle and by no path.  A link is
 * never followed: an entry that is a link is opened as the link itself,
 * and its attributes say so (nn_node_info), a link to a directory being a
 * directory to NN_ENTRY_OPEN_DIRECTORY; an entry that is no directory is
 * ERROR_DIRECTORY for it.  The handle is opened for exactly the access
 * given (winnt.h's rights, ORed), with every share mode, so that the handle
 * refuses no other open.  The open itself is refused, as any open is, by a
 * process that holds the entry open without sharing the access asked for:
 * an open that asks for DELETE needs every holder to share delete access.
 * Reads and writes in order, which need the handle to keep a file position,
 * are asked for by adding SYNCHRONIZE to the access; a handle without it is
 * for attributes, a rename, a deletion or a directory to open entries of.
 * name is one name of the directory: a name with a backslash, a slash or a
 * colon in it (a colon names a stream) is ERROR_INVALID_NAME, as is an empty
 * one.  A made entry, a file or a directory, has the security descriptor
 * given, a self-relative one such as nn_descriptor_from_sddl makes, from
 * its first moment, and a name that is taken, by an entry of any kind and
 * a link included, is ERROR_ALREADY_EXISTS: nothing is opened or replaced
 * in its place, and nothing is made through a link.  The handle of a made
 * directory is open to the rights asked for, and the next entry can be
 * made relative to it.  descriptor is ignored for the other modes.  An
 * entry that is not there is ERROR_FILE_NOT_FOUND. */
unsigned long nn_node_entry(void *parent, const wchar_t *name, int mode,
                            unsigned long access, void *descriptor,
                            void **node, const char **failed);

/* Rename the file whose handle is node, which was opened with DELETE, to
 * the entry called name of the directory whose handle is directory,
 * through the two handles and by no path, replacing an entry of that name
 * in the one operation, a read-only one included, with POSIX semantics: the
 * replaced name goes at once where every other process that holds that file
 * open shares delete access, and a holder that does not refuses the rename.
 * Replacing a read-only file needs the right to write its attributes, which
 * the caller has where it owns the entry, and the operation is Windows 10
 * version 1809's.  name is one name of the directory, under the rule of
 * nn_node_entry: a path or a stream is ERROR_INVALID_NAME.  A volume or a
 * system that lacks the operation answers ERROR_NOT_SUPPORTED,
 * ERROR_INVALID_FUNCTION or ERROR_INVALID_PARAMETER, for which
 * nn_node_rename_plain is the rename. */
unsigned long nn_node_rename(void *node, void *directory, const wchar_t *name,
                             const char **failed);

/* Rename the file whose handle is node, which was opened with DELETE, as
 * nn_node_rename does, by the plain rename every volume supports: an entry
 * of the name is replaced where it is a file that is not read-only and no
 * other process holds open, and a holder that does not share delete access
 * refuses it. */
unsigned long nn_node_rename_plain(void *node, void *directory,
                                   const wchar_t *name, const char **failed);

/* Rename the file whose handle is node, which was opened with DELETE, as
 * nn_node_rename_plain does, but to a name that nothing has: an entry of the
 * name, of any kind, is left as it is and answers ERROR_ALREADY_EXISTS. */
unsigned long nn_node_rename_new(void *node, void *directory,
                                 const wchar_t *name, const char **failed);

/* Give the file whose handle is node, which was opened with
 * FILE_WRITE_ATTRIBUTES, another name: the entry called name of the
 * directory whose handle is directory, through the two handles and by no
 * path, the hard link CreateHardLinkW makes.  An entry of that name is not
 * replaced: the link is refused with ERROR_ALREADY_EXISTS.  A file with as
 * many names as its volume allows refuses it with ERROR_TOO_MANY_LINKS, and
 * a volume that has no hard links with ERROR_NOT_SUPPORTED or
 * ERROR_INVALID_FUNCTION.  name is one name of the directory, under the rule
 * of nn_node_entry: a path or a stream is ERROR_INVALID_NAME. */
unsigned long nn_node_link(void *node, void *directory, const wchar_t *name,
                           const char **failed);

/* Delete the node, which was opened with DELETE, as a POSIX unlink does: the
 * name leaves its directory at once where every other process that holds
 * the file open shares delete access (a holder that does not refuses the
 * deletion), and a read-only node is deleted as it is, its attribute never
 * written.  The mark is on the file the handle is open to: a link is deleted
 * as itself and nothing it leads to is.  A directory must be empty.  The
 * operation is Windows 10 version 1809's, and a volume or a system that
 * lacks it answers ERROR_NOT_SUPPORTED, ERROR_INVALID_FUNCTION or
 * ERROR_INVALID_PARAMETER, for which nn_node_delete_plain is the
 * deletion. */
unsigned long nn_node_delete(void *node, const char **failed);

/* Delete the node, which was opened with DELETE, FILE_READ_ATTRIBUTES and
 * FILE_WRITE_ATTRIBUTES, by the plain disposition every volume supports: a
 * read-only attribute is cleared through the handle first, and put back
 * where the deletion is refused, and the name leaves its directory when
 * the last handle to the file is closed, so a name that is deleted may be
 * seen until then.  The same node and the same emptiness rule as
 * nn_node_delete. */
unsigned long nn_node_delete_plain(void *node, const char **failed);

/* Open the file the node is again, for the access given (winnt.h's rights,
 * ORed) and SYNCHRONIZE, through the handle and by no name, as an open of
 * an empty name relative to the handle does: what is opened is the one file
 * the node is, whatever its names have become since.  The access is
 * refused as any open's is, a read-only file's write access included. */
unsigned long nn_node_reopen(void *node, unsigned long access,
                             void **reopened, const char **failed);

/* The length in bytes of the file the node is.  The node was opened with
 * FILE_READ_ATTRIBUTES. */
unsigned long nn_node_size(void *node, unsigned long long *size,
                           const char **failed);

/* Read up to length bytes of the file the node is, from its start whatever
 * the handle's position was, into buffer, and say in *got how many were
 * read: fewer than length where the file ends first.  The node was opened
 * to read in order, which is to say with SYNCHRONIZE as well.  The whole of
 * a file is read by nn_node_read. */
unsigned long nn_node_read_into(void *node, void *buffer,
                                unsigned long long length,
                                unsigned long long *got, const char **failed);

/* Make the file the node is hold the length bytes at bytes and nothing
 * else: they are written from its start, and it ends where they do.  The
 * node was opened to write in order. */
unsigned long nn_node_write(void *node, const void *bytes,
                            unsigned long long length, const char **failed);

/* Set or clear the read-only attribute of the node, whose other attributes
 * stay as they are.  The node was opened with FILE_READ_ATTRIBUTES and
 * FILE_WRITE_ATTRIBUTES. */
unsigned long nn_node_set_read_only(void *node, int read_only,
                                    const char **failed);

/* Set the modification time of the node, as a Windows file time (100
 * nanosecond ticks from 1601), leaving every other time and attribute as it
 * is.  The node was opened with FILE_WRITE_ATTRIBUTES. */
unsigned long nn_node_set_write_time(void *node, unsigned long long ticks,
                                     const char **failed);

/* The identity of the file the node is: the serial number of its volume
 * and its 128-bit file ID, as two 64-bit halves, which together tell it
 * from every other file of the machine for as long as it exists.  An
 * identity is for comparing, and no more is said of its parts. */
unsigned long nn_node_identity(void *node, unsigned long long *volume,
                               unsigned long long *id_low,
                               unsigned long long *id_high,
                               const char **failed);

/* The attributes (winnt.h's FILE_ATTRIBUTE_*) of the node, the number of
 * names it has, a directory's and a link's own being one, and its 64-bit
 * file ID.  The node was opened with FILE_READ_ATTRIBUTES. */
unsigned long nn_node_info(void *node, unsigned long *attributes,
                           unsigned long *links, unsigned long long *id,
                           const char **failed);

/* Whether the node is a link, which names another place and is never
 * followed: a reparse point whose tag is a name surrogate (a symbolic link or
 * a junction), written to *link as zero or one.  Any other reparse point, a
 * cloud file's placeholder or a deduplicated file among them, is the file
 * itself. */
unsigned long nn_node_is_link(void *node, int *link, const char **failed);

/* Where the link the node is leads, as the link says it, to *target for the
 * caller to release with LocalFree, *chars wide characters long and ended by
 * a NUL besides: the substitute name of a symbolic link or a junction, with
 * the NT path prefix (a backslash, two question marks and a backslash) that
 * the system gives an absolute target taken off, read from the node's
 * reparse data through the handle, so no path is followed.  A
 * reparse point of another tag has no target: it is
 * ERROR_REPARSE_TAG_INVALID, and data that does not hold the names it says
 * is ERROR_INVALID_REPARSE_DATA.  The node was opened as itself, a link not
 * followed, with FILE_READ_ATTRIBUTES. */
unsigned long nn_node_reparse_target(void *node, wchar_t **target,
                                     unsigned long *chars,
                                     const char **failed);

/* The volume the mount manager reports mounted in the folder at the path,
 * which ends in a separator, as \\?\Volume{GUID}\, written to *volume for
 * the caller to release with LocalFree.  A folder no volume is mounted in
 * fails, as GetVolumeNameForVolumeMountPointW does. */
unsigned long nn_mount_point_volume(const wchar_t *folder, wchar_t **volume,
                                    const char **failed);

/* Whether the file the node is has a named stream of data called name (the
 * name alone, no colon, compared without regard to case), to *present as
 * one or zero: the stream is opened relative to the node, and an open that
 * finds no such stream is no failure.  Any other failure is returned, since
 * an answer that was not given must not be taken for "no stream".  The node
 * was opened with FILE_READ_ATTRIBUTES. */
unsigned long nn_node_has_stream(void *node, const wchar_t *name,
                                 int *present, const char **failed);

/* Make a named stream of data called name on the file the node is, which has
 * none of that name, hold exactly the length bytes at content, through a
 * stream opened relative to the node, as the node's stream the kept one of
 * nn_node_strip is.  A stream that is there is ERROR_ALREADY_EXISTS.  The
 * node was opened with FILE_WRITE_DATA. */
unsigned long nn_node_make_stream(void *node, const wchar_t *name,
                                  const void *content,
                                  unsigned long long length,
                                  const char **failed);

/* Whether the directory the node is is case sensitive, NTFS's per-directory
 * flag, to *sensitive as one or zero: a directory that is holds names that
 * differ in case only as distinct entries.  A volume or a Windows that keeps
 * no such flag answers zero.  *failed is NULL where the answer is 0.  The
 * node was opened with FILE_READ_ATTRIBUTES. */
unsigned long nn_node_case_sensitive(void *node, int *sensitive,
                                     const char **failed);

/* Make the directory the node is case sensitive where sensitive is not zero,
 * and case insensitive where it is zero, which NTFS allows only of a
 * directory with no entry.  The node was opened with FILE_WRITE_ATTRIBUTES. */
unsigned long nn_node_set_case_sensitive(void *node, int sensitive,
                                         const char **failed);

/* Copy the whole of the data of the file the source node is, from its start,
 * into the file the destination node is, from its start, a chunk at a time,
 * so that nothing of the file is held whole.  The destination is a new,
 * empty file: it ends where the copy does.  The source was opened to read in
 * order (FILE_READ_DATA and SYNCHRONIZE) and the destination to write in
 * order (FILE_WRITE_DATA and SYNCHRONIZE).  Each read and each write is
 * bounded as nn_node_read_into and nn_node_write are. */
unsigned long nn_node_copy_data(void *source, void *destination,
                                const char **failed);

/* The file IDs of the directories that hold a name of the file the node
 * is, one for each name, as an array of *count 64-bit IDs written to
 * *parents for the caller to release with LocalFree. */
unsigned long nn_node_link_parents(void *node, unsigned long long **parents,
                                   unsigned long *count, const char **failed);

/* Which file system the volume the node is on has, to *kind: NTFS, whose
 * 64-bit file IDs nn_node_open_child opens by, ReFS, whose IDs are 128
 * bits and which a Dev Drive is, or another.  A volume on a remote file
 * system, a share of a file server, is NN_VOLUME_REMOTE whatever file
 * system the server has: its files are another machine's, and what the
 * server does is not what a local volume does. */
enum {
  NN_VOLUME_NTFS = 0,
  NN_VOLUME_REFS = 1,
  NN_VOLUME_OTHER = 2,
  NN_VOLUME_REMOTE = 3
};
unsigned long nn_node_volume(void *node, int *kind, const char **failed);

/* Delete every named stream of data and every extended attribute of the
 * file or directory the node is, so that what is left is its own data and
 * its attributes: but for the stream called keep (the name alone, no
 * colon, compared without regard to case), which a file's marker of
 * executability is, or none where keep is NULL.  The stream kept is made to
 * hold exactly the length bytes at content, so that nothing a build wrote
 * to it is left; content is not read where keep is NULL.  The extended
 * attributes whose names begin $KERNEL. are left: only the kernel sets and
 * deletes them, and code integrity tags a file that has run with one.
 * Each is opened relative to the node, so no path is followed, and deleted
 * as a POSIX deletion does, or by the plain one where the system lacks
 * that.  A volume that has no streams or none of the attributes has none to
 * delete.  *failed is NULL where the answer is 0.  The node was opened with
 * FILE_READ_ATTRIBUTES, FILE_READ_EA and FILE_WRITE_EA; a stream is opened
 * for DELETE, and the one kept for FILE_WRITE_DATA, which the node's own
 * access list grants or refuses. */
unsigned long nn_node_strip(void *node, const wchar_t *keep,
                            const void *content, unsigned long long length,
                            const char **failed);

/* The entries of the directory, other than itself and its parent, as one
 * block for the caller to release with LocalFree, *bytes long, or NULL
 * where there are none.  Each entry is a 64-bit file ID, the attributes as
 * 32 bits, the length of the name in wide characters as 32 bits, and the
 * name, padded to a multiple of 8 bytes, in this machine's byte order. */
unsigned long nn_node_children(void *directory, void **list,
                               unsigned long *bytes, const char **failed);

/* The owner and DACL of the node as nn_entry_security writes them, through
 * the node's handle. */
unsigned long nn_node_security(void *node, void **descriptor,
                               unsigned long *length, const char **failed);

/* Give the node, through its handle, the DACL, protected, of the security
 * descriptor given, its owner when it names one, and its mandatory label
 * when it holds a system access list, which an access list with no entry
 * takes away, in one call, as nn_entry_set_owner_dacl does by path, except
 * that no entry of the list is passed on to the node's children.  Where the
 * node is a directory Windows freezes the entries its children inherited:
 * they become the children's own and their lists are protected, with no
 * entry added or removed.  The handle holds WRITE_DAC, and WRITE_OWNER
 * where an owner or a label is given. */
unsigned long nn_node_set_security(void *node, void *descriptor,
                                   const char **failed);

/* Give the node, through its handle, the owner and the DACL of the security
 * descriptor given, which one read from a node returned and which is length
 * bytes, and keep the DACL protected or not, and its entries inherited or
 * not, as that descriptor says, so that the node has the owner and list it
 * was read with.  A descriptor that names no owner leaves the node's owner as
 * it is.  The handle holds WRITE_DAC, and WRITE_OWNER where an owner is given.
 * A descriptor that is not a whole self-relative one of that length is
 * ERROR_INVALID_SECURITY_DESCR.
 * SeRestorePrivilege, which lets a process give a node an owner it could not
 * assign itself, is enabled on the process token for this one call where the
 * descriptor names an owner, and put back as it was after it, so a caller
 * that gives one makes the call on the one thread of its process that opens
 * nodes.  Where it cannot be put back, the call says so after the node has its
 * security, naming AdjustTokenPrivileges.  No entry of
 * the list is passed on to the node's children, and the entries they
 * inherited are frozen as nn_node_set_security says. */
unsigned long nn_node_restore_security(void *node, void *descriptor,
                                       unsigned long length,
                                       const char **failed);

/* Enable SeBackupPrivilege and SeRestorePrivilege on the process token, for
 * a walk of a tree a build closed to every account, the installing
 * administrator's among them.  Every open of a node is made for backup
 * intent, which a token that holds either privilege, enabled, uses to pass
 * the node's access list: the first lets the walk list and read it, the
 * second change its owner and access list and delete it.  A privilege the
 * token does not hold, or cannot be adjusted for, is left as it is, and the
 * walk goes on as the caller's own rights allow.  *held is what
 * nn_walk_privileges_restore is given, and the call returns 0, or the Win32
 * error where there was no room for it, with *held NULL.  The privileges are
 * the process's, so exactly one thread of it opens nodes until they are put
 * back. */
unsigned long nn_walk_privileges_enable(void **held);

/* Put the privileges nn_walk_privileges_enable changed back as it found
 * them, and release what it made, held being what it gave.  Returns 0, or
 * the Win32 error of the call that could not put one back, which leaves it
 * enabled for the rest of the process, with *failed naming that call (a
 * static string), as nn_node_restore_security names it; each is tried
 * whatever the others answered. */
unsigned long nn_walk_privileges_restore(void *held, const char **failed);

/* Take the mandatory label of the node, through its handle, away, so that it
 * has none and counts as Medium, and change nothing else of its security.
 * The handle holds WRITE_OWNER.  Returns 0, or the Win32 error code of the
 * call that failed, with *failed naming that call (a static string). */
unsigned long nn_node_clear_label(void *node, const char **failed);

/* The whole of the file the node is, read from offset zero, each read naming
 * its offset, through the handle, which was opened to read its data
 * (nn_walk_entry with read_data), written to *bytes for the caller to release
 * with LocalFree, *length long.  A file larger than a 32-bit length is
 * ERROR_FILE_TOO_LARGE. */
unsigned long nn_node_read(void *node, void **bytes, unsigned long *length,
                           const char **failed);

/* A path is walked from its drive's root, one entry at a time, each opened
 * through the handle of the directory before it by one name and by no path,
 * and a link on the way is opened as the link and not followed, so nothing
 * that is not on the walked path is opened.  The only name the system
 * resolves is the drive's letter, in the device map of the account that
 * opens it.  The opens ask for rights that no share mode refuses, so a
 * handle held on a directory of the walk does not keep it from being renamed
 * or removed: that is kept from an account by its access list. */

/* Open the root of the drive whose letter is given, with the rights to read
 * its attributes and its owner and DACL.  A drive the system does not report
 * as fixed (a drive-type query), a network, removable, optical or RAM drive
 * or none, is ERROR_INVALID_DRIVE, and nothing is opened.  A drive that
 * reports fixed may be a USB disk or a virtual one. */
unsigned long nn_walk_root(wchar_t letter, void **node, const char **failed);

/* Open the entry called name of the directory whose handle is parent.  An
 * entry that is itself a link is opened as the link, and its attributes say
 * so (nn_node_info).  The rights are those to read its attributes and its
 * owner and DACL, and with read_data nonzero its data too, in order
 * (nn_node_read).  A data open that would break an oplock another process
 * holds on the file completes at once and is closed, as
 * ERROR_SHARING_VIOLATION, so that the holder cannot keep the caller
 * waiting.  name is one name of the directory: a name with a backslash, a
 * slash or a colon in it, or an empty one, is ERROR_INVALID_NAME.  An entry
 * that is not there is ERROR_FILE_NOT_FOUND, and one another process holds
 * open without sharing what is asked for is ERROR_SHARING_VIOLATION. */
unsigned long nn_walk_entry(void *parent, const wchar_t *name, int read_data,
                            void **node, const char **failed);

/* Whether two names or paths are spelled alike without regard to case, as
 * Windows compares the names of a volume's entries, one character against
 * the other: *equal gets 1 or 0.  Returns the Win32 error code where a name
 * is not one the comparison takes. */
unsigned long nn_paths_equal(const wchar_t *left, const wchar_t *right,
                             int *equal, const char **failed);

/* The final name of the file or directory at path, every link on the way
 * and the last followed, as the system spells it with its drive and the
 * \\?\ prefix, written to *final for the caller to release with
 * LocalFree. */
unsigned long nn_final_path(const wchar_t *path, wchar_t **final,
                            const char **failed);

/* The final name of the file or directory the node is open to, as
 * nn_final_path spells it, written to *final for the caller to release with
 * LocalFree.  A node opened by a short 8.3 name is answered by the long name
 * it stands for.  The node must have been opened with FILE_READ_ATTRIBUTES. */
unsigned long nn_node_final_path(void *node, wchar_t **final,
                                 const char **failed);

#endif

#endif
