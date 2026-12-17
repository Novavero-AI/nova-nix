/* The sweep of a build slot's processes: see nn_sweep.h. */
#ifdef _WIN32
/* GetTickCount64 and PROCESS_QUERY_LIMITED_INFORMATION are Vista's, so a
 * toolchain whose default is older is told the version before any header
 * names it. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#endif

#include "nn_sweep.h"

#ifdef _WIN32

#include <string.h>
#include <tlhelp32.h>

/* Whether PROCESS, open to query, runs as ACCOUNT.  A process whose token
 * this one may not query counts as another account's, since the sweep reads
 * whose a process is from its token and cannot tell it from one it may not
 * end. */
static int runs_as(HANDLE process, PSID account) {
  HANDLE token = NULL;
  union nn_token_user user;
  DWORD size = 0;
  int same;

  if (!OpenProcessToken(process, TOKEN_QUERY, &token)) {
    return 0;
  }
  same = GetTokenInformation(token, TokenUser, &user, sizeof user, &size) &&
         EqualSid(user.user.User.Sid, account);
  CloseHandle(token);
  return same;
}

/* Whether the process PROCESS, open to query, has not ended.  One whose
 * exit code cannot be read counts as running, and so does one that ended
 * with STILL_ACTIVE's value as its code, which the sweep cannot tell from
 * one running. */
static int still_running(HANDLE process) {
  DWORD code = 0;

  return !GetExitCodeProcess(process, &code) || code == STILL_ACTIVE;
}

/* Record in *SWEEP that the process ENTRY names, which runs as the
 * account, could not be ended, for the Win32 error ERROR. */
static void unended(struct nn_sweep *sweep, const PROCESSENTRY32W *entry,
                    DWORD error) {
  sweep->outcome = NN_SWEEP_UNENDED;
  sweep->error = error;
  sweep->pid = entry->th32ProcessID;
  memcpy(sweep->program, entry->szExeFile, sizeof sweep->program);
}

/* End the process ENTRY names, which runs as the account and which QUERY,
 * the caller's handle to it, keeps from giving its ID to another, with the
 * exit code EXIT_CODE, and wait until DEADLINE for it to end where this
 * process may wait on it.  Answers 1 when it was running, 0 when it had
 * already ended, or -1 with *SWEEP saying why it could not be ended or did
 * not end in time.  The rights to end a process and to wait on it are asked
 * for apart, as a process's DACL can grant the one and not the other; one
 * this process may end but not wait on is counted running, for the next
 * listing to find ended. */
static int end_process(HANDLE query, const PROCESSENTRY32W *entry,
                       UINT exit_code, ULONGLONG deadline,
                       struct nn_sweep *sweep) {
  HANDLE ending;
  HANDLE waitable;

  if (!still_running(query)) {
    return 0;
  }
  ending = OpenProcess(PROCESS_TERMINATE, FALSE, entry->th32ProcessID);
  if (ending == NULL) {
    unended(sweep, entry, GetLastError());
    return -1;
  }
  /* With a handle that may end the process, TerminateProcess refuses only
   * one that has ended or is ending. */
  if (!TerminateProcess(ending, exit_code) &&
      GetLastError() != ERROR_ACCESS_DENIED) {
    unended(sweep, entry, GetLastError());
    CloseHandle(ending);
    return -1;
  }
  CloseHandle(ending);
  waitable = OpenProcess(SYNCHRONIZE, FALSE, entry->th32ProcessID);
  if (waitable != NULL) {
    ULONGLONG now = GetTickCount64();
    DWORD waited =
        WaitForSingleObject(waitable, now < deadline ? (DWORD)(deadline - now) : 0);
    DWORD error = GetLastError();

    CloseHandle(waitable);
    if (waited == WAIT_TIMEOUT) {
      sweep->outcome = NN_SWEEP_LINGERING;
      return -1;
    }
    if (waited != WAIT_OBJECT_0) {
      unended(sweep, entry, error);
      return -1;
    }
  }
  return 1;
}

/* List the processes and end each that runs as ACCOUNT, waiting until
 * DEADLINE for each to end.  Answers how many were running, or -1 with
 * *SWEEP saying why the pass failed. */
static long sweep_pass(PSID account, UINT exit_code, ULONGLONG deadline,
                       struct nn_sweep *sweep) {
  HANDLE snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
  PROCESSENTRY32W entry;
  long running = 0;
  BOOL listed;

  if (snapshot == INVALID_HANDLE_VALUE) {
    sweep->outcome = NN_SWEEP_UNLISTED;
    sweep->error = GetLastError();
    return -1;
  }
  entry.dwSize = sizeof entry;
  for (listed = Process32FirstW(snapshot, &entry); listed;
       listed = Process32NextW(snapshot, &entry)) {
    HANDLE process =
        OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, entry.th32ProcessID);
    int ended;

    /* The account a process runs as is read from its token, which a process
     * this one may not open does not give. */
    if (process == NULL) {
      continue;
    }
    ended = runs_as(process, account)
                ? end_process(process, &entry, exit_code, deadline, sweep)
                : 0;
    CloseHandle(process);
    if (ended < 0) {
      CloseHandle(snapshot);
      return -1;
    }
    if (ended > 0 && sweep->ended == 0) {
      sweep->pid = entry.th32ProcessID;
      memcpy(sweep->program, entry.szExeFile, sizeof sweep->program);
    }
    sweep->ended += ended;
    running += ended;
  }
  if (GetLastError() != ERROR_NO_MORE_FILES) {
    sweep->outcome = NN_SWEEP_UNLISTED;
    sweep->error = GetLastError();
    CloseHandle(snapshot);
    return -1;
  }
  CloseHandle(snapshot);
  return running;
}

struct nn_sweep nn_sweep_account(PSID account, UINT exit_code,
                                 DWORD wait_seconds) {
  struct nn_sweep sweep;
  ULONGLONG deadline = GetTickCount64() + wait_seconds * 1000ULL;

  memset(&sweep, 0, sizeof sweep);
  sweep.outcome = NN_SWEEP_DONE;
  for (;;) {
    long running = sweep_pass(account, exit_code, deadline, &sweep);

    if (running <= 0) {
      return sweep;
    }
    if (GetTickCount64() >= deadline) {
      sweep.outcome = NN_SWEEP_LINGERING;
      return sweep;
    }
  }
}

#endif
