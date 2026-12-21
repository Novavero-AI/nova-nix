/* The Windows build accounts (Nix.Daemon.BuildAccounts): the local group
 * and accounts a daemon install makes, the rights the group is granted,
 * the entries that deny it creating a file or a subdirectory (the access
 * mask FILE_ADD_FILE | FILE_ADD_SUBDIRECTORY, 6) in each of four
 * directories that every account may create in, the machine-wide COM limits
 * the group is denied in, and the file that holds the accounts' passwords.
 * An entry applies to the top level of its directory alone and is
 * inherited by nothing below it, so a subdirectory keeps the access its own
 * list grants Users, which the group's accounts hold.  The process that
 * calls these is an administrator's, elevated, and each call is one step of
 * an install or an uninstall that the Haskell side orders, so that a step
 * that fails is undone by the calls that remove what it made.
 *
 * What an install changes is named by what it made: a call that makes a
 * group or an account fails where the name is taken and answers the SID of
 * what it made, and a call that changes or deletes one is given the SID it
 * expects and fails where the name now belongs to another account, so that
 * nothing that appeared after the machine was looked at is taken for
 * nova-nix's.
 *
 * The password file is reached through handles.  Each call opens the root
 * of the store's handover by its path, which is not looked behind: a
 * directory above the root may be a link.  Below the root, each directory
 * down to the state directory is opened as an entry of the one before it,
 * as itself, and is refused where it is a link or no directory, and the
 * volume must be NTFS.  The files of the state directory are opened as its
 * entries and acted on as themselves, so that a link in the place of one is
 * deleted or refused and what it leads to is never opened.  A staged file
 * is told by the identity of the file that was written (the volume's
 * serial number and the file's 128-bit ID), which is checked on the handle
 * that is deleted or renamed, so that another file in its place is left
 * alone.  Only an account that can write the state directory can put another
 * file in the place of one between two calls.
 *
 * The cabal c-sources entry is unconditional and the C99 strict job lints
 * every C file under cbits on Linux, so every other platform compiles a
 * stub of nn_build_random that answers NN_BUILD_NOT_ON_WINDOWS; the
 * Haskell side picks the platform's behaviour at compile time and never
 * calls it.  The other calls are declared and defined on Windows alone,
 * the only platform that calls them.  Each answers 0, or the Win32 error
 * code of the call that failed, with *failed naming that call (a static
 * string).  A text a call returns is for the caller to release with
 * LocalFree. */
#ifndef NN_BUILD_ACCOUNTS_H
#define NN_BUILD_ACCOUNTS_H

#include <wchar.h>

#include "nn_status.h"

/* What nn_build_random answers where there is no Windows: the value of
 * Windows' ERROR_CALL_NOT_IMPLEMENTED. */
#define NN_BUILD_NOT_ON_WINDOWS 120UL

/* Fill LENGTH bytes at BYTES from the system's random number generator. */
unsigned long nn_build_random(unsigned char *bytes, unsigned long length,
                              const char **failed);

#ifdef _WIN32

/* What a name is taken by, as nn_build_name_info reports it. */
#define NN_BUILD_NAME_FREE 0
#define NN_BUILD_NAME_USER 1
#define NN_BUILD_NAME_GROUP 2

/* The rights the build accounts' group is granted, and the privileges the
 * service's account is granted, as the bits of the masks the
 * nn_build_rights_ calls take: a batch logon, which a slot's logon is, the
 * denial of the four kinds of logon that reach a desktop, the network or the
 * Service Control Manager, the two privileges that start a process as
 * another account, and the one that creates a symbolic link. */
#define NN_BUILD_RIGHT_BATCH 0x1UL
#define NN_BUILD_RIGHT_DENY_INTERACTIVE 0x2UL
#define NN_BUILD_RIGHT_DENY_NETWORK 0x4UL
#define NN_BUILD_RIGHT_DENY_REMOTE_INTERACTIVE 0x8UL
#define NN_BUILD_RIGHT_DENY_SERVICE 0x10UL
#define NN_BUILD_PRIVILEGE_ASSIGN_PRIMARY_TOKEN 0x20UL
#define NN_BUILD_PRIVILEGE_INCREASE_QUOTA 0x40UL
#define NN_BUILD_PRIVILEGE_CREATE_SYMBOLIC_LINK 0x80UL

/* The directories the group is denied creating a file or a subdirectory in
 * (mask 6, at the top level of each and inherited by nothing below), as
 * WHICH of nn_build_directory takes: the root of the system drive, the
 * folder of the data programs share (ProgramData), the public profile's
 * folder, and the system's temporary directory (Windows\Temp). */
#define NN_BUILD_DIR_DRIVE_ROOT 0
#define NN_BUILD_DIR_PROGRAM_DATA 1
#define NN_BUILD_DIR_PUBLIC 2
#define NN_BUILD_DIR_WINDOWS_TEMP 3

/* Where in the access control list of a directory the entry that denies
 * the group is, as nn_build_deny_present reports it: nowhere, with only
 * entries that deny before it, where it has effect, or after an entry that
 * does not, which can allow the group what it denies and so leaves the
 * entry without effect. */
#define NN_BUILD_DENY_NONE 0
#define NN_BUILD_DENY_EFFECTIVE 1
#define NN_BUILD_DENY_SHADOWED 2

/* NN_BUILD_NOT_STAGED_FILE (nn_status.h) is the error of a call that finds
 * that the file it was to act on is not the file this library wrote. */

/* How many 64-bit values the identity of a file has, as the calls that give
 * or take one do. */
#define NN_BUILD_IDENTITY_PARTS 3

/* How the password file stands, as nn_build_file_state reports it: the
 * directory it is in is not there, or it or a directory on the way to it is
 * a file or a link; the directory is there and the file is not; the file
 * is there, a regular file with one name; or something is in its place that
 * is not that: a directory, a link, a file with more than one name, or an
 * entry that cannot be opened (to read it, where it is read, and to delete
 * it), as one does that another process holds open without sharing its
 * deletion.  A regular file with one name whose bytes cannot be had, as it
 * is longer than a password file is or reading it fails, is
 * NN_BUILD_FILE_UNREADABLE, which is not an error of the call: the file is
 * there and is not one this library wrote. */
#define NN_BUILD_FILE_STATE_MISSING 0
#define NN_BUILD_FILE_STATE_NOT_DIRECTORY 1
#define NN_BUILD_FILE_ABSENT 2
#define NN_BUILD_FILE_PRESENT 3
#define NN_BUILD_FILE_IS_DIRECTORY 4
#define NN_BUILD_FILE_IS_LINK 5
#define NN_BUILD_FILE_HAS_NAMES 6
#define NN_BUILD_FILE_NOT_OPENABLE 7
#define NN_BUILD_FILE_UNREADABLE 8

/* Whether this machine is a domain controller, where a local account is a
 * domain's: *controller is 1 or 0. */
unsigned long nn_build_domain_controller(int *controller, const char **failed);

/* The build number of this system's Windows, the number that follows "OS
 * Build" in winver, in *build.  It is the system's own, from RtlGetVersion:
 * the version calls that follow a manifest answer the version the manifest
 * names. */
unsigned long nn_build_windows_build(unsigned long *build, const char **failed);

/* What the local name NAME is taken by, written to *kind as one of the
 * NN_BUILD_NAME_ values: an account, a group, or neither.  *sid gets the
 * SID, in the string form ConvertSidToStringSidW writes, and *comment the
 * comment, an empty text for one with none, of the account or group that
 * has the name; both are NULL for a name that is free. */
unsigned long nn_build_name_info(const wchar_t *name, int *kind,
                                 wchar_t **sid, wchar_t **comment,
                                 const char **failed);

/* The names of the local accounts that start with PREFIX, in any case, as
 * a multi-string: each name ends with a NUL and the list with another. */
unsigned long nn_build_account_names(const wchar_t *prefix, wchar_t **names,
                                     const char **failed);

/* Make the local group NAME with the comment COMMENT, and give its SID in
 * *sid.  A name that is taken, by a group or an account, fails, and *sid is
 * NULL: nothing was made. */
unsigned long nn_build_group_make(const wchar_t *name, const wchar_t *comment,
                                  wchar_t **sid, const char **failed);

/* Delete the local group NAME, which must have the SID SID.  A group that
 * is not there is deleted; a name that has another SID fails. */
unsigned long nn_build_group_remove(const wchar_t *name, const wchar_t *sid,
                                    const char **failed);

/* Make the local account NAME with the password PASSWORD, which never
 * expires, and the comment COMMENT, and give its SID in *sid.  A name that
 * is taken fails, and nothing was made.  *sid is NULL for every failure:
 * an account whose SID could not be read is deleted again by the call. */
unsigned long nn_build_account_make(const wchar_t *name,
                                    const wchar_t *password,
                                    const wchar_t *comment, wchar_t **sid,
                                    const char **failed);

/* Check that the local account NAME is the one with the SID SID, and has
 * the comment COMMENT where that is not NULL.  An account that is another
 * or has another comment fails. */
unsigned long nn_build_account_verify(const wchar_t *name, const wchar_t *sid,
                                      const wchar_t *comment,
                                      const char **failed);

/* Give the local account NAME the password PASSWORD. */
unsigned long nn_build_account_password(const wchar_t *name,
                                        const wchar_t *password,
                                        const char **failed);

/* Give the local account NAME, whose SID is SID, what a build account is
 * besides its password: a password it cannot change, membership of the
 * local group GROUP, which must have the SID GROUP_SID, and an entry that
 * keeps it off the sign-in screen.  The account stays in the groups
 * Windows puts it in; a logon of any account carries Users. */
unsigned long nn_build_account_configure(const wchar_t *name,
                                         const wchar_t *sid,
                                         const wchar_t *group,
                                         const wchar_t *group_sid,
                                         const char **failed);

/* Delete the local account NAME, which must have the SID SID, and the
 * entry that hides it.  An account or an entry that is not there is
 * deleted; a name that has another SID fails. */
unsigned long nn_build_account_remove(const wchar_t *name, const wchar_t *sid,
                                      const char **failed);

/* Which of the NN_BUILD_RIGHT_ rights and NN_BUILD_PRIVILEGE_ privileges the
 * group or account with the SID SID holds, as a mask in *held, and in
 * *total how many rights of every kind the policy holds for it, those no
 * bit names included. */
unsigned long nn_build_rights_held(const wchar_t *sid, unsigned long *held,
                                   unsigned long *total, const char **failed);

/* Grant the local group GROUP, which must have the SID SID, the rights in
 * MASK. */
unsigned long nn_build_rights_add(const wchar_t *group, const wchar_t *sid,
                                  unsigned long mask, const char **failed);

/* Grant the account with the SID SID, which need not be one the system can
 * name, the rights in MASK.  The service's account is granted its privileges
 * here, by its SID, since the service it is the account of may not be
 * registered yet. */
unsigned long nn_build_rights_grant(const wchar_t *sid, unsigned long mask,
                                    const char **failed);

/* Take the rights in MASK from the group or account with the SID SID, which
 * need not be there still; one that does not hold a right has nothing to
 * lose.  No other right it holds is taken: this is the undo of an install,
 * which takes back what it granted. */
unsigned long nn_build_rights_remove(const wchar_t *sid, unsigned long mask,
                                     const char **failed);

/* Take every right from the group or account with the SID SID, those of
 * other parties included, and the policy's record of it, which need not be
 * there still.  This is the uninstall's: it deletes a group next, so that no
 * right is left on the SID of a group that is gone, and takes the rights of
 * the service's account, which is never deleted, so that none is left for a
 * service that is not there. */
unsigned long nn_build_rights_remove_all(const wchar_t *sid,
                                         const char **failed);

/* The path of the directory WHICH, one of the NN_BUILD_DIR_ values. */
unsigned long nn_build_directory(int which, wchar_t **path,
                                 const char **failed);

/* Where in the access control list of the directory PATH the entry is that
 * denies the group with the SID SID the access in MASK, written to
 * *present as one of the NN_BUILD_DENY_ values; SID may be NULL, for a
 * group that is not there, and *present is NN_BUILD_DENY_NONE.  An entry
 * after one that does not deny is reported as such, as it has no effect
 * where that entry allows the group what it denies, and
 * nn_build_deny_remove takes it from where it is.  The directory is opened
 * for reading and changing its access control list, as nn_build_deny_add and
 * nn_build_deny_remove open it, so that a directory they could not change
 * is reported here.  ERROR_FILE_NOT_FOUND or ERROR_PATH_NOT_FOUND for a
 * directory that is not there, and ERROR_DIRECTORY for a path that is a
 * file or a link, which is not opened through; *failed is NULL for that
 * last one alone. */
unsigned long nn_build_deny_present(const wchar_t *path, const wchar_t *sid,
                                    unsigned long mask, int *present,
                                    const char **failed);

/* Put the entry that denies the group with the SID SID the access in MASK
 * first in the access control list of the directory PATH: where the same
 * entry is behind an entry that does not deny, it is moved, and where only
 * entries that deny are before it, the list is as it was.  It applies to the
 * directory alone: it is passed to nothing inside it, and no other entry of
 * the list or of anything inside is changed. */
unsigned long nn_build_deny_add(const wchar_t *path, const wchar_t *sid,
                                unsigned long mask, const char **failed);

/* Take that entry from the list wherever it is, and no other; one that is
 * not there has nothing to take. */
unsigned long nn_build_deny_remove(const wchar_t *path, const wchar_t *sid,
                                   unsigned long mask, const char **failed);

/* The machine-wide COM limits, the registry values MachineLaunchRestriction
 * and MachineAccessRestriction of HKLM\\SOFTWARE\\Microsoft\\Ole, each a
 * binary security descriptor, which Nix.Daemon.ComLimit edits as bytes.
 * KEY_PATH is the path, below HKEY_LOCAL_MACHINE, of the key that holds the
 * value, which is opened in the 64-bit registry view; the keys the product
 * reads are named in Nix.Daemon.ComLimit.  NAME is the name of the value.
 *
 * nn_build_com_read gives how the value stands in *status, as one of the
 * NN_BUILD_COM_ values: absent (the key or the value is not there), binary,
 * with its LENGTH bytes in *bytes for the caller to release with LocalFree,
 * or of another registry type, which *type gives.  A binary value of no
 * bytes is NN_BUILD_COM_BINARY with *bytes NULL and *length 0.  A value
 * longer than any descriptor COM can use is ERROR_FILE_TOO_LARGE.
 *
 * nn_build_com_write sets the value to the LENGTH bytes at BYTES, as a
 * binary value, in a key that is there: a key that is not is
 * ERROR_FILE_NOT_FOUND, and is never made.  Bytes that are not a valid
 * security descriptor are refused with ERROR_INVALID_SECURITY_DESCR before
 * anything is changed: bytes shorter than a descriptor's header, bytes whose
 * owner, group or lists lie past the LENGTH bytes given, and bytes shorter
 * than the length the descriptor itself says it has, are refused likewise.
 * No byte past the LENGTH bytes is read.  A machine whose ntdll does not
 * export RtlValidRelativeSecurityDescriptor is ERROR_PROC_NOT_FOUND.
 *
 * nn_build_com_policy says in *present whether the key KEY_PATH holds a
 * value of that name, of any type.  A key that is not there holds none. */
#define NN_BUILD_COM_ABSENT 0
#define NN_BUILD_COM_BINARY 1
#define NN_BUILD_COM_OTHER 2

unsigned long nn_build_com_read(const wchar_t *key_path, const wchar_t *name,
                                int *status, unsigned long *type,
                                unsigned char **bytes, unsigned long *length,
                                const char **failed);

unsigned long nn_build_com_write(const wchar_t *key_path, const wchar_t *name,
                                 const unsigned char *bytes,
                                 unsigned long length, const char **failed);

unsigned long nn_build_com_policy(const wchar_t *key_path, const wchar_t *name,
                                  int *present, const char **failed);

/* The state directory the next calls take, as the pair ROOT and BELOW:
 * ROOT is the path of the directory the store's handover is rooted at, and
 * BELOW the names of the directories from it to the state directory, each
 * one name and no path, joined by backslashes: the store's directory, where
 * the root is above it, and the state directory.  NAME is a name of the
 * state directory and no path.  Every call walks from the root as the
 * comment above says.  A directory on the way that is not there is
 * ERROR_FILE_NOT_FOUND, one that is a link or no directory is
 * ERROR_DIRECTORY, and a volume that is not NTFS is ERROR_NOT_SUPPORTED,
 * where a call does not say otherwise. */

/* How the file NAME of the state directory stands: *status is one of the
 * NN_BUILD_FILE_ values, *detail the Win32 error that says why a file that
 * is there cannot be opened (NN_BUILD_FILE_NOT_OPENABLE) or why its bytes
 * cannot be had (NN_BUILD_FILE_UNREADABLE: ERROR_FILE_TOO_LARGE for one
 * longer than a password file is, otherwise the error of the read), and, for
 * a file that is a regular file with one name, *identity its identity
 * (NN_BUILD_IDENTITY_PARTS values) and, where READ is not 0, *bytes the
 * LENGTH bytes in it, for the caller to release with LocalFree, and *owner
 * the SID of the account that owns it, in the string form
 * ConvertSidToStringSidW writes, for the caller to release with LocalFree;
 * *owner is NULL where READ is 0 or the file has no owner.  The owner is
 * read through the handle the bytes are read from, so that the owner and the
 * bytes are those of one file.  A call that fails gives none of them, and the
 * bytes it had read are zeroed.  A file is opened to be read, and to be
 * deleted, only where READ is not 0.  A state directory that is not there
 * is NN_BUILD_FILE_STATE_MISSING, and one that is a link or no directory, or
 * a directory on the way to it is, NN_BUILD_FILE_STATE_NOT_DIRECTORY. */
unsigned long nn_build_file_state(const wchar_t *root, const wchar_t *below,
                                  const wchar_t *name, int read, int *status,
                                  unsigned long *detail, unsigned char **bytes,
                                  unsigned long *length, wchar_t **owner,
                                  unsigned long long *identity,
                                  const char **failed);

/* Make the file NAME of the state directory holding the LENGTH bytes at
 * BYTES, created with the security descriptor SDDL, so that no other
 * account has had access to it from its creation, and give its identity in
 * *identity (NN_BUILD_IDENTITY_PARTS values).  An entry already called NAME,
 * left by a run that stopped, is deleted first, as itself, and never what a
 * link leads to; the file is then created and a name that is taken since
 * fails, so that no file that was there is opened or replaced.  A file that
 * fails to be written is deleted and *identity is zero. */
unsigned long nn_build_file_stage(const wchar_t *root, const wchar_t *below,
                                  const wchar_t *name, const wchar_t *sddl,
                                  const unsigned char *bytes,
                                  unsigned long length,
                                  unsigned long long *identity,
                                  const char **failed);

/* Rename the file STAGED of the state directory to NAME, and replace an
 * entry of that name, a read-only file included, in one operation, with
 * POSIX semantics: the replaced name goes at once where every other process
 * that holds that file open shares delete access, and a holder that does not
 * refuses the rename.  STAGED is opened as itself and must be a regular
 * file with one name that has the identity EXPECTED, which
 * nn_build_file_stage gave; otherwise nothing is renamed and the error is
 * NN_BUILD_NOT_STAGED_FILE.  The rename is made through the handle that was
 * checked.  A file that another process holds an oplock on, and does not let
 * go of within NN_HELD_NODE_WAIT_SECONDS (nn_winfs.h), is left where it is
 * and the error is NN_NODE_HELD. */
unsigned long nn_build_file_replace(const wchar_t *root, const wchar_t *below,
                                    const wchar_t *staged, const wchar_t *name,
                                    const unsigned long long *expected,
                                    const char **failed);

/* Delete the entry NAME of the state directory, itself and never what a
 * link leads to, whether it is a file, a link or a directory; its name goes
 * at once where every other process that holds it open shares delete access
 * (a holder that does not refuses the deletion), and the read-only attribute
 * does not stop the deletion, which writes no attribute of the entry.  One
 * that is not there, in a state directory that is not there either, is
 * deleted.  Where EXPECTED is not NULL, it is the identity of a regular file
 * with one name, and an entry that is not that file is left alone with the
 * error NN_BUILD_NOT_STAGED_FILE.  An entry that another process holds an
 * oplock on, and does not let go of within NN_HELD_NODE_WAIT_SECONDS
 * (nn_winfs.h), is left where it is and the error is NN_NODE_HELD. */
unsigned long nn_build_file_remove(const wchar_t *root, const wchar_t *below,
                                   const wchar_t *name,
                                   const unsigned long long *expected,
                                   const char **failed);

#endif

#endif
