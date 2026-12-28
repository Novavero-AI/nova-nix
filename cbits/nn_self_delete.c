#ifdef _WIN32
/* The thread attribute list, which names the handles a child inherits, is
 * of Windows Vista. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0600
#endif
#endif

#include "nn_self_delete.h"

#ifdef _WIN32

#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <windows.h>

/* The most UTF-16 units, the NUL included, of a command line that cmd.exe
 * reads. */
#define COMMAND_LINE_UNITS 8192

/* How long the copy may take until it runs, in milliseconds.  It takes a
 * fraction of a second unless something keeps it or cmd.exe from running. */
#define COPY_STARTS_WITHIN_MS 30000

/* The waits between the tries of a deletion that another process's hold on the
 * file refuses, in milliseconds: about ten seconds in all. */
static const DWORD DELETE_WAITS_MS[] = {100, 200, 400, 800, 1600, 3200, 3200};

/* Name the call that failed, and answer its error, which is read before
 * anything else can change it. */
static unsigned long failure_of(const char **failed, const char *call) {
  DWORD error = GetLastError();
  *failed = call;
  return error;
}

/* Start application with the command line, in folder and without a window,
 * inheriting the count handles given and no other, and answer its process,
 * which the caller closes.  It gets no standard handles. */
static unsigned long start_with(const wchar_t *application, wchar_t *line,
                                const wchar_t *folder, HANDLE *handles,
                                size_t count, HANDLE *started,
                                const char **failed) {
  SIZE_T size = 0;
  LPPROC_THREAD_ATTRIBUTE_LIST list;
  unsigned long outcome = 0;

  /* The first call answers the size and fails. */
  (void)InitializeProcThreadAttributeList(NULL, 1, 0, &size);
  list = malloc(size);
  if (list == NULL) {
    *failed = "malloc";
    return ERROR_NOT_ENOUGH_MEMORY;
  }
  if (!InitializeProcThreadAttributeList(list, 1, 0, &size)) {
    outcome = failure_of(failed, "InitializeProcThreadAttributeList");
    free(list);
    return outcome;
  }
  if (!UpdateProcThreadAttribute(list, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST,
                                 handles, count * sizeof *handles, NULL,
                                 NULL)) {
    outcome = failure_of(failed, "UpdateProcThreadAttribute");
  } else {
    STARTUPINFOEXW startup;
    PROCESS_INFORMATION process;

    ZeroMemory(&startup, sizeof startup);
    startup.StartupInfo.cb = sizeof startup;
    startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    startup.lpAttributeList = list;
    if (!CreateProcessW(application, line, NULL, NULL, TRUE,
                        CREATE_NO_WINDOW | EXTENDED_STARTUPINFO_PRESENT, NULL,
                        folder, &startup.StartupInfo, &process)) {
      outcome = failure_of(failed, "CreateProcessW");
    } else {
      (void)CloseHandle(process.hThread);
      *started = process.hProcess;
    }
  }
  DeleteProcThreadAttributeList(list);
  free(list);
  return outcome;
}

/* The full path of cmd.exe, which the caller frees, or NULL with the error in
 * *outcome. */
static wchar_t *shell_path(unsigned long *outcome, const char **failed) {
  static const wchar_t name[] = L"\\cmd.exe";
  UINT room = GetSystemDirectoryW(NULL, 0);
  UINT length;
  wchar_t *path;

  if (room == 0) {
    *outcome = failure_of(failed, "GetSystemDirectoryW");
    return NULL;
  }
  path = malloc((size_t)room * sizeof *path + sizeof name);
  if (path == NULL) {
    *failed = "malloc";
    *outcome = ERROR_NOT_ENOUGH_MEMORY;
    return NULL;
  }
  length = GetSystemDirectoryW(path, room);
  if (length != 0 && length < room) {
    memcpy(path + length, name, sizeof name);
    return path;
  }
  *outcome = failure_of(failed, "GetSystemDirectoryW");
  if (length != 0) {
    /* Asking for more room is no failure that Windows records. */
    *outcome = ERROR_INSUFFICIENT_BUFFER;
  }
  free(path);
  return NULL;
}

/* The name of the file a path leads to. */
static const wchar_t *name_in(const wchar_t *path) {
  const wchar_t *separator = wcsrchr(path, L'\\');

  return separator == NULL ? path : separator + 1;
}

/* Start cmd.exe with the copy's command line and the handles, the first of
 * which is to this process and the second an event the copy sets, and wait
 * until the copy runs. */
static unsigned long start_copy(const wchar_t *program, const wchar_t *copy,
                                const wchar_t *verb, const wchar_t *folder,
                                HANDLE handles[3], const char **failed) {
  wchar_t line[COMMAND_LINE_UNITS];
  wchar_t *shell;
  HANDLE either[2];
  DWORD first;
  int written;
  unsigned long outcome = 0;

  /* The files go by their names, since cmd.exe takes a percent sign or an
   * ampersand of a path for its own.  /d keeps it from running what the
   * registry has every cmd.exe run first. */
  written = _snwprintf(line, COMMAND_LINE_UNITS,
                       L"cmd.exe /d /c .\\%ls %ls %ls %llu %llu",
                       name_in(copy), verb, name_in(program),
                       (unsigned long long)(uintptr_t)handles[0],
                       (unsigned long long)(uintptr_t)handles[1]);
  if (written < 0 || written >= COMMAND_LINE_UNITS) {
    *failed = "_snwprintf";
    return ERROR_FILENAME_EXCED_RANGE;
  }
  shell = shell_path(&outcome, failed);
  if (shell == NULL) {
    return outcome;
  }
  either[0] = handles[1];
  outcome = start_with(shell, line, folder, handles, 3, &either[1], failed);
  free(shell);
  if (outcome != 0) {
    return outcome;
  }
  /* cmd.exe outlives the copy, which outlives this process.  So where cmd.exe
   * ends first, the copy did not start: a policy or a virus scanner may keep
   * either from running, or hold it up for good. */
  first = WaitForMultipleObjects(2, either, FALSE, COPY_STARTS_WITHIN_MS);
  if (first == WAIT_FAILED) {
    outcome = failure_of(failed, "WaitForMultipleObjects");
  } else if (first == WAIT_TIMEOUT) {
    *failed = "cmd.exe";
    outcome = ERROR_TIMEOUT;
  } else if (first != WAIT_OBJECT_0) {
    *failed = "cmd.exe";
    outcome = ERROR_PROCESS_ABORTED;
  }
  (void)CloseHandle(either[1]);
  return outcome;
}

unsigned long nn_self_delete_start(const wchar_t *program, const wchar_t *copy,
                                   const wchar_t *verb, const wchar_t *folder,
                                   const char **failed) {
  SECURITY_ATTRIBUTES inherited = {sizeof inherited, NULL, TRUE};
  HANDLE handles[3];
  unsigned long outcome;

  if (!CopyFileW(program, copy, TRUE)) {
    return failure_of(failed, "CopyFileW");
  }
  /* A read-only file cannot be opened to be deleted on close. */
  if (!SetFileAttributesW(copy, FILE_ATTRIBUTE_NORMAL)) {
    outcome = failure_of(failed, "SetFileAttributesW");
    (void)DeleteFileW(copy);
    return outcome;
  }
  handles[2] = CreateFileW(copy, GENERIC_READ,
                           FILE_SHARE_READ | FILE_SHARE_DELETE, &inherited,
                           OPEN_EXISTING, FILE_FLAG_DELETE_ON_CLOSE, NULL);
  if (handles[2] == INVALID_HANDLE_VALUE) {
    outcome = failure_of(failed, "CreateFileW");
    (void)DeleteFileW(copy);
    return outcome;
  }
  handles[1] = CreateEventW(&inherited, TRUE, FALSE, NULL);
  if (handles[1] == NULL) {
    outcome = failure_of(failed, "CreateEventW");
  } else {
    if (!DuplicateHandle(GetCurrentProcess(), GetCurrentProcess(),
                         GetCurrentProcess(), &handles[0], SYNCHRONIZE, TRUE,
                         0)) {
      outcome = failure_of(failed, "DuplicateHandle");
    } else {
      outcome = start_copy(program, copy, verb, folder, handles, failed);
      (void)CloseHandle(handles[0]);
    }
    (void)CloseHandle(handles[1]);
  }
  /* cmd.exe holds its own handle of the copy by now.  Where it did not start,
   * this is the last one, and closing it deletes the copy. */
  (void)CloseHandle(handles[2]);
  return outcome;
}

/* Read a handle from the decimal digits an argument holds. */
static int read_handle(const wchar_t *text, HANDLE *handle) {
  wchar_t *end = NULL;
  unsigned long long value;

  errno = 0;
  value = wcstoull(text, &end, 10);
  if (errno != 0 || end == text || *end != L'\0' || value == 0 ||
      value > UINTPTR_MAX) {
    return 0;
  }
  *handle = (HANDLE)(uintptr_t)value;
  return 1;
}

/* Delete the file, waiting for whoever has it open. */
static unsigned long delete_patiently(const wchar_t *path,
                                      const char **failed) {
  size_t tries = sizeof DELETE_WAITS_MS / sizeof DELETE_WAITS_MS[0];
  size_t tried;

  for (tried = 0;; tried++) {
    unsigned long outcome;

    /* A read-only file is not deleted.  A failure here shows in the
     * deletion. */
    (void)SetFileAttributesW(path, FILE_ATTRIBUTE_NORMAL);
    if (DeleteFileW(path)) {
      return 0;
    }
    outcome = failure_of(failed, "DeleteFileW");
    if (outcome == ERROR_FILE_NOT_FOUND) {
      return 0;
    }
    if (tried == tries) {
      return outcome;
    }
    Sleep(DELETE_WAITS_MS[tried]);
  }
}

unsigned long nn_self_delete_finish(const wchar_t *program,
                                    const wchar_t *caller,
                                    const wchar_t *running,
                                    const char **failed) {
  HANDLE waited;
  HANDLE told;

  if (!read_handle(caller, &waited) || !read_handle(running, &told)) {
    *failed = "wcstoull";
    return ERROR_INVALID_PARAMETER;
  }
  if (!SetEvent(told)) {
    return failure_of(failed, "SetEvent");
  }
  (void)CloseHandle(told);
  if (WaitForSingleObject(waited, INFINITE) != WAIT_OBJECT_0) {
    return failure_of(failed, "WaitForSingleObject");
  }
  (void)CloseHandle(waited);
  return delete_patiently(program, failed);
}

#endif /* _WIN32 */
