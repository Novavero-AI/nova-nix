/* The sweep of a build slot's processes, which the sandbox helper makes
 * before and after a build and the service makes where it sets a slot aside
 * or a build's session outlives it: end every process that runs as the
 * slot's account.
 *
 * Both are built from this file, so one rule says which process is the
 * slot's and which the sweep may end.  A process is the slot's when its
 * token's user is the slot's account, read from the token a process this
 * one may open to query gives; one it may not open, or whose token it
 * cannot query, is passed over, since whose it is cannot be told.  A
 * process is ended when its access list grants this process the right to
 * terminate it, as every process the slot's token starts does that keeps
 * the default access list the service gives the token; one whose list
 * grants it nothing is out of reach, and is reported as one that could not
 * be ended where the sweep can tell it is the slot's.
 *
 * The file is built on every platform and holds code on Windows alone: the
 * C99 strict job lints every C file under cbits on Linux.  The sandbox
 * helper's Windows build lists it among its sources. */
#ifndef NN_SWEEP_H
#define NN_SWEEP_H

/* Declares something on every platform, so that nn_sweep.c is not an empty
 * translation unit where the rest of the file is not built. */
#include <stddef.h>

#ifdef _WIN32

#include <windows.h>

/* A token's user: a TOKEN_USER and the SID it points at, which follows it
 * in the buffer and is at most SECURITY_MAX_SID_SIZE bytes, so one call
 * fills it.  The union aligns the buffer for the structure. */
union nn_token_user {
  TOKEN_USER user;
  BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
};

/* How a sweep ended. */
enum nn_sweep_outcome {
  /* A listing found none of the account's processes still running. */
  NN_SWEEP_DONE,
  /* The processes could not be listed. */
  NN_SWEEP_UNLISTED,
  /* A process running as the account could not be ended. */
  NN_SWEEP_UNENDED,
  /* Listings still found the account's processes running when the wait
   * the sweep was given ran out. */
  NN_SWEEP_LINGERING
};

/* What a sweep came to: how it ended, the Win32 error behind
 * NN_SWEEP_UNLISTED or NN_SWEEP_UNENDED, how many processes running as the
 * account its passes ended in all, and the process that matters: the one
 * NN_SWEEP_UNENDED concerns, otherwise the first one ended, its ID and its
 * program's name. */
struct nn_sweep {
  enum nn_sweep_outcome outcome;
  DWORD error;
  long ended;
  DWORD pid;
  WCHAR program[MAX_PATH];
};

/* End every process running as the account with the SID ACCOUNT, with the
 * exit code EXIT_CODE: list them and end each, until a listing finds none
 * still running, for up to WAIT_SECONDS in all.  A process of the account
 * that starts after a listing is found by the next. */
struct nn_sweep nn_sweep_account(PSID account, UINT exit_code,
                                 DWORD wait_seconds);

#endif

#endif
