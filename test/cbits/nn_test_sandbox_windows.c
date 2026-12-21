/*
 * The Windows calls the sandbox helper's Windows tests make
 * (test/Test/WindowsSandbox.hs).  As an administrator: the build accounts
 * and the test service the tests make and remove.  As the test service,
 * which stands in for the service that logs each build slot on: the
 * service's own dispatch, the directories and files the tests lay out,
 * and a process started as a slot; the slots' logons and locks are the
 * production calls (cbits/nn_build_slots.h).  In a builder, run
 * as a slot's account: what the builder is, and what it may reach.  Each
 * answers 0 or the Win32 error code of the call that failed.  An
 * unsandboxed builder's test (test/Test/Builder.hs) reads the limits of
 * the job it runs in here too, and the build accounts' tests
 * (test/Test/BuildAccounts.hs) make accounts and directories with it, and
 * the scratch registry key their COM limit checks read and write.  The
 * suite compiles this file on every OS; off Windows each call answers
 * NOT_ON_WINDOWS, and the tests never make one there.
 */

#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <wchar.h>

/* The error each call answers off Windows (ERROR_CALL_NOT_IMPLEMENTED's
 * value). */
#define NOT_ON_WINDOWS 120UL

#if defined(_WIN32)

#include <windows.h>
#include <aclapi.h>
#include <bcrypt.h>
#include <tlhelp32.h>
#include <lmaccess.h>
#include <lmerr.h>
#include <ntsecapi.h>
#include <objbase.h>
#include <oleauto.h>
#include <sddl.h>
#include <wbemcli.h>
#include <winternl.h>

#include "nn_service_admin.h"
#include "nn_winfs.h"

/* The right a build account's batch logon needs.  ntsecapi.h and winnt.h
 * spell the right's and the privileges' names narrow without UNICODE. */
#define BATCH_LOGON_RIGHT L"SeBatchLogonRight"

/* The privileges the test service's token keeps and its account is
 * granted, the multi-string nn_service_admin.h gives a service that starts
 * builds as another account.  SERVICE_PRIVILEGE_MAX is the room for the
 * names it lists: a name takes at least a character and its NUL, so the
 * list's length in units holds every name, however many it names. */
static const WCHAR service_privileges[] = NN_SERVICE_PRIVILEGES;
#define SERVICE_PRIVILEGE_MAX (sizeof service_privileges / sizeof service_privileges[0])

/* The two of those that starting a process as another account takes,
 * which a process enables in its token first. */
static const WCHAR *const start_privileges[] = {L"SeAssignPrimaryTokenPrivilege", L"SeIncreaseQuotaPrivilege"};
#define START_PRIVILEGE_COUNT (sizeof start_privileges / sizeof start_privileges[0])

/* The account a service runs as when it runs as its virtual account:
 * this prefix, then the service's name. */
#define VIRTUAL_ACCOUNT_PREFIX L"NT SERVICE\\"

/* A password: an upper-case letter, a lower-case letter, a digit and a
 * symbol, which the password complexity policy asks one to hold, then
 * random letters and digits. */
#define PASSWORD_PREFIX L"Aa1!"
#define PASSWORD_RANDOM_CHARS 24

/* The class and the interface of WMI's locator, and the namespace the
 * test connects to.  The GUIDs are spelled out so that the test links no
 * library of them. */
static const GUID wbem_locator_class = {0x4590f811, 0x1d3a, 0x11d0, {0x89, 0x1f, 0x00, 0xaa, 0x00, 0x4b, 0x2e, 0x24}};
static const GUID wbem_locator_interface = {0xdc12a687, 0x737f, 0x11cf, {0x88, 0x4d, 0x00, 0xaa, 0x00, 0x4b, 0x2e, 0x24}};
#define WBEM_NAMESPACE L"ROOT\\CIMV2"

/* The room a domain name and a window station's or desktop's name are
 * given. */
#define NAME_CHARS 256

/* FSCTL_REQUEST_OPLOCK (winioctl.h), the oplock levels it takes and its
 * request flag, spelled here so that the file does not depend on the
 * version of the headers it is built with; and the two buffers the call
 * takes and fills, laid out as winioctl.h lays them out. */
#define NOVA_FSCTL_REQUEST_OPLOCK 0x00090240UL
#define NOVA_OPLOCK_READ_WRITE_HANDLE 0x7UL
#define NOVA_OPLOCK_REQUEST 0x1UL
#define NOVA_OPLOCK_STRUCTURE_VERSION 1

struct oplock_input {
    WORD version;
    WORD length;
    DWORD level;
    DWORD flags;
};

struct oplock_output {
    WORD version;
    WORD length;
    DWORD original;
    DWORD granted;
    DWORD flags;
    DWORD access;
    WORD share;
};

/* How often a call is made again where the file is open for another, as a
 * scanner's handle on a file just made leaves it, and how long between
 * calls. */
#define SHARING_RETRY_ATTEMPTS 20
#define SHARING_RETRY_MILLISECONDS 100

/* An oplock a test holds: the file it is on, opened for overlapped I/O, and
 * the request, which stays pending until the oplock breaks or the handle
 * closes, so its overlapped structure and output stay where they are until
 * then. */
struct held_oplock {
    OVERLAPPED overlapped;
    struct oplock_output output;
    HANDLE file;
};

/* A code a builder's crash raises: a customer code (bit 29), with the
 * severity of an error, which no runtime the test suite links handles. */
#define CRASH_EXCEPTION_CODE 0xE04E4E01UL

/* The exit code a process the test service's stop ends is given. */
#define STOPPED_EXIT_CODE ERROR_PROCESS_ABORTED

/* A token's user: a TOKEN_USER and the SID it points at, which follows it
 * in the buffer and is at most SECURITY_MAX_SID_SIZE bytes, so one call
 * fills it.  The union aligns the buffer for the structure. */
union token_user {
    TOKEN_USER user;
    BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
};

/* Fill PASSWORD, PASSWORD_PREFIX and PASSWORD_RANDOM_CHARS random
 * letters and digits and a NUL. */
static unsigned long make_password(WCHAR *password)
{
    static const WCHAR alphabet[] = L"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789";
    size_t prefix = wcslen(PASSWORD_PREFIX);
    unsigned char bytes[PASSWORD_RANDOM_CHARS];
    size_t i;
    if (BCryptGenRandom(NULL, bytes, sizeof bytes, BCRYPT_USE_SYSTEM_PREFERRED_RNG) != 0)
        return ERROR_GEN_FAILURE;
    memcpy(password, PASSWORD_PREFIX, prefix * sizeof *password);
    for (i = 0; i < PASSWORD_RANDOM_CHARS; i++)
        password[prefix + i] = alphabet[bytes[i] % (sizeof alphabet / sizeof alphabet[0] - 1)];
    password[prefix + PASSWORD_RANDOM_CHARS] = L'\0';
    return 0;
}

/* The local security policy, opened to look accounts up and grant them
 * rights. */
static unsigned long open_policy(LSA_HANDLE *policy)
{
    LSA_OBJECT_ATTRIBUTES attributes;
    memset(&attributes, 0, sizeof attributes);
    return LsaNtStatusToWinError(LsaOpenPolicy(NULL, &attributes, POLICY_CREATE_ACCOUNT | POLICY_LOOKUP_NAMES, policy));
}

/* NAME's SID, in SID, SECURITY_MAX_SID_SIZE bytes. */
static unsigned long account_sid(const wchar_t *name, PSID sid)
{
    DWORD sid_size = SECURITY_MAX_SID_SIZE;
    WCHAR domain[NAME_CHARS];
    DWORD domain_size = NAME_CHARS;
    SID_NAME_USE use;
    return LookupAccountNameW(NULL, name, sid, &sid_size, domain, &domain_size, &use) ? 0 : GetLastError();
}

/* An LSA string for TEXT, which it points into. */
static LSA_UNICODE_STRING lsa_string(const WCHAR *text)
{
    LSA_UNICODE_STRING string;
    string.Buffer = (PWSTR)text;
    string.Length = (USHORT)(wcslen(text) * sizeof(WCHAR));
    string.MaximumLength = (USHORT)(string.Length + sizeof(WCHAR));
    return string;
}

/* Make the local account NAME, a member of Users alone, with a password
 * generated for it, and grant it the batch logon right, as the service's
 * install makes each slot's account.  *PASSWORD gets the password, for
 * LocalFree, which the test service logs the account on with.  A failure
 * names its call in *FAILED; what was made by then,
 * nova_test_account_remove removes. */
unsigned long nova_test_account_make(const wchar_t *name, wchar_t **password, const char **failed)
{
    WCHAR generated[sizeof PASSWORD_PREFIX / sizeof(WCHAR) + PASSWORD_RANDOM_CHARS];
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    USER_INFO_1 user;
    LSA_UNICODE_STRING right = lsa_string(BATCH_LOGON_RIGHT);
    LSA_HANDLE policy = NULL;
    DWORD bad_field = 0;
    unsigned long error;

    *password = NULL;
    *failed = NULL;
    if ((error = make_password(generated)) != 0) {
        *failed = "BCryptGenRandom";
        return error;
    }
    memset(&user, 0, sizeof user);
    user.usri1_name = (LPWSTR)name;
    user.usri1_password = generated;
    user.usri1_priv = USER_PRIV_USER;
    user.usri1_flags = UF_SCRIPT | UF_DONT_EXPIRE_PASSWD;
    if ((error = NetUserAdd(NULL, 1, (LPBYTE)&user, &bad_field)) != NERR_Success) {
        *failed = "NetUserAdd";
        goto done;
    }
    if ((error = account_sid(name, sid_bytes)) != 0) {
        *failed = "LookupAccountNameW";
        goto done;
    }
    if ((error = open_policy(&policy)) != 0) {
        *failed = "LsaOpenPolicy";
        policy = NULL;
        goto done;
    }
    if ((error = LsaNtStatusToWinError(LsaAddAccountRights(policy, sid_bytes, &right, 1))) != 0) {
        *failed = "LsaAddAccountRights";
        goto done;
    }
    *password = LocalAlloc(LMEM_FIXED, sizeof generated);
    if (*password == NULL) {
        error = GetLastError();
        *failed = "LocalAlloc";
        goto done;
    }
    memcpy(*password, generated, sizeof generated);
done:
    SecureZeroMemory(generated, sizeof generated);
    if (policy != NULL)
        LsaClose(policy);
    return error;
}

/* Remove the local account NAME, its rights first, while its name still
 * finds its SID; an account or a right already gone is no failure.  A
 * failure names its call in *FAILED. */
unsigned long nova_test_account_remove(const wchar_t *name, const char **failed)
{
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    LSA_HANDLE policy = NULL;
    unsigned long error;
    *failed = NULL;
    error = account_sid(name, sid_bytes);
    if (error == ERROR_NONE_MAPPED)
        return 0;
    if (error != 0) {
        *failed = "LookupAccountNameW";
        return error;
    }
    if ((error = open_policy(&policy)) != 0) {
        *failed = "LsaOpenPolicy";
        return error;
    }
    /* An account holding no right has none to remove. */
    error = LsaNtStatusToWinError(LsaRemoveAccountRights(policy, sid_bytes, TRUE, NULL, 0));
    LsaClose(policy);
    if (error != 0 && error != ERROR_FILE_NOT_FOUND) {
        *failed = "LsaRemoveAccountRights";
        return error;
    }
    error = NetUserDel(NULL, name);
    if (error != NERR_Success && error != NERR_UserNotFound) {
        *failed = "NetUserDel";
        return error;
    }
    return 0;
}

/* Grant the local account NAME the privilege or right PRIVILEGE, which
 * nova_test_account_remove removes with the account's others.  A failure
 * names its call in *FAILED. */
unsigned long nova_test_account_grant(const wchar_t *name, const wchar_t *privilege, const char **failed)
{
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    LSA_UNICODE_STRING right = lsa_string(privilege);
    LSA_HANDLE policy = NULL;
    unsigned long error;
    *failed = NULL;
    if ((error = account_sid(name, sid_bytes)) != 0) {
        *failed = "LookupAccountNameW";
        return error;
    }
    if ((error = open_policy(&policy)) != 0) {
        *failed = "LsaOpenPolicy";
        return error;
    }
    error = LsaNtStatusToWinError(LsaAddAccountRights(policy, sid_bytes, &right, 1));
    LsaClose(policy);
    if (error != 0)
        *failed = "LsaAddAccountRights";
    return error;
}

/* The virtual account the service NAME runs as, NT SERVICE\NAME, for
 * free. */
static WCHAR *virtual_account(const wchar_t *name)
{
    size_t prefix = wcslen(VIRTUAL_ACCOUNT_PREFIX);
    size_t length = wcslen(name) + 1;
    WCHAR *account = malloc((prefix + length) * sizeof *account);
    if (account == NULL)
        return NULL;
    memcpy(account, VIRTUAL_ACCOUNT_PREFIX, prefix * sizeof *account);
    memcpy(account + prefix, name, length * sizeof *account);
    return account;
}

/* Make the service NAME, which COMMAND starts and which runs as its
 * virtual account with service_privileges as its token's privileges, and
 * grant that account the rights to them.  *SID gets
 * the account's SID's string, for LocalFree.  A failure names its call in
 * *FAILED; what was made by then, nova_test_service_remove removes. */
unsigned long nova_test_service_install(const wchar_t *name, const wchar_t *command, wchar_t **sid,
                                        const char **failed)
{
    WCHAR *account = virtual_account(name);
    SC_HANDLE manager = NULL;
    SC_HANDLE service = NULL;
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    LSA_HANDLE policy = NULL;
    LSA_UNICODE_STRING rights[SERVICE_PRIVILEGE_MAX];
    SERVICE_REQUIRED_PRIVILEGES_INFOW required = {(LPWSTR)service_privileges};
    const WCHAR *privilege;
    size_t right_count = 0;
    unsigned long error = 0;

    *sid = NULL;
    *failed = NULL;
    if (account == NULL) {
        *failed = "malloc";
        return ERROR_NOT_ENOUGH_MEMORY;
    }
    manager = OpenSCManagerW(NULL, NULL, SC_MANAGER_CREATE_SERVICE);
    if (manager == NULL) {
        error = GetLastError();
        *failed = "OpenSCManagerW";
        goto done;
    }
    service = CreateServiceW(manager, name, name, SERVICE_QUERY_STATUS | SERVICE_CHANGE_CONFIG,
                             SERVICE_WIN32_OWN_PROCESS, SERVICE_DEMAND_START, SERVICE_ERROR_NORMAL, command, NULL, NULL,
                             NULL, account, NULL);
    if (service == NULL) {
        error = GetLastError();
        *failed = "CreateServiceW";
        goto done;
    }
    /* The service's token keeps these privileges and no other, as the
     * install's keeps its own. */
    if (!ChangeServiceConfig2W(service, SERVICE_CONFIG_REQUIRED_PRIVILEGES_INFO, &required)) {
        error = GetLastError();
        *failed = "ChangeServiceConfig2W";
        goto done;
    }
    /* The virtual account's name finds its SID once the service exists. */
    if ((error = account_sid(account, sid_bytes)) != 0) {
        *failed = "LookupAccountNameW";
        goto done;
    }
    if ((error = open_policy(&policy)) != 0) {
        *failed = "LsaOpenPolicy";
        policy = NULL;
        goto done;
    }
    for (privilege = service_privileges; *privilege != L'\0'; privilege += wcslen(privilege) + 1)
        rights[right_count++] = lsa_string(privilege);
    if ((error = LsaNtStatusToWinError(LsaAddAccountRights(policy, sid_bytes, rights, (ULONG)right_count))) != 0) {
        *failed = "LsaAddAccountRights";
        goto done;
    }
    if (!ConvertSidToStringSidW(sid_bytes, sid)) {
        error = GetLastError();
        *failed = "ConvertSidToStringSidW";
        *sid = NULL;
    }
done:
    if (policy != NULL)
        LsaClose(policy);
    if (service != NULL)
        CloseServiceHandle(service);
    if (manager != NULL)
        CloseServiceHandle(manager);
    free(account);
    return error;
}

/* The service NAME, opened with ACCESS, in *SERVICE, and the service
 * manager it was opened through, in *MANAGER, for CloseServiceHandle. */
static unsigned long open_service(const wchar_t *name, DWORD access, SC_HANDLE *manager, SC_HANDLE *service)
{
    *service = NULL;
    *manager = OpenSCManagerW(NULL, NULL, SC_MANAGER_CONNECT);
    if (*manager == NULL)
        return GetLastError();
    *service = OpenServiceW(*manager, name, access);
    return *service != NULL ? 0 : GetLastError();
}

static void close_service(SC_HANDLE manager, SC_HANDLE service)
{
    if (service != NULL)
        CloseServiceHandle(service);
    if (manager != NULL)
        CloseServiceHandle(manager);
}

unsigned long nova_test_service_start(const wchar_t *name)
{
    SC_HANDLE manager = NULL;
    SC_HANDLE service = NULL;
    unsigned long error = open_service(name, SERVICE_START, &manager, &service);
    if (error == 0 && !StartServiceW(service, 0, NULL))
        error = GetLastError();
    close_service(manager, service);
    return error;
}

/* The state of the service NAME, a SERVICE_* state, in *STATE, and the
 * code it reported when it stopped, in *CODE: its own, where it reported
 * one, or else the Win32 error it stopped with. */
unsigned long nova_test_service_state(const wchar_t *name, unsigned long *state, unsigned long *code)
{
    SC_HANDLE manager = NULL;
    SC_HANDLE service = NULL;
    SERVICE_STATUS status;
    unsigned long error = open_service(name, SERVICE_QUERY_STATUS, &manager, &service);
    *state = 0;
    *code = 0;
    if (error == 0 && !QueryServiceStatus(service, &status))
        error = GetLastError();
    if (error == 0) {
        *state = status.dwCurrentState;
        *code = status.dwWin32ExitCode == ERROR_SERVICE_SPECIFIC_ERROR ? status.dwServiceSpecificExitCode
                                                                        : status.dwWin32ExitCode;
    }
    close_service(manager, service);
    return error;
}

/* Remove the account rights of the service NAME's virtual account, while
 * the service exists and so its name finds its SID.  A failure names its
 * call in *FAILED. */
static unsigned long remove_service_rights(const wchar_t *name, const char **failed)
{
    WCHAR *account = virtual_account(name);
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    LSA_HANDLE policy = NULL;
    unsigned long error;
    if (account == NULL) {
        *failed = "malloc";
        return ERROR_NOT_ENOUGH_MEMORY;
    }
    error = account_sid(account, sid_bytes);
    free(account);
    if (error != 0) {
        *failed = "LookupAccountNameW";
        return error;
    }
    if ((error = open_policy(&policy)) != 0) {
        *failed = "LsaOpenPolicy";
        return error;
    }
    /* An account holding no right has none to remove. */
    error = LsaNtStatusToWinError(LsaRemoveAccountRights(policy, sid_bytes, TRUE, NULL, 0));
    LsaClose(policy);
    if (error != 0 && error != ERROR_FILE_NOT_FOUND) {
        *failed = "LsaRemoveAccountRights";
        return error;
    }
    return 0;
}

/* Remove the service NAME: its account's rights first, then the service,
 * asked to stop if it runs, which goes once it has stopped.  Each step is
 * tried whatever the one before came to, and a service already gone is no
 * failure.  The first failure names its call in *FAILED. */
unsigned long nova_test_service_remove(const wchar_t *name, const char **failed)
{
    SC_HANDLE manager = NULL;
    SC_HANDLE service = NULL;
    SERVICE_STATUS status;
    unsigned long error;

    *failed = NULL;
    error = open_service(name, SERVICE_STOP | DELETE, &manager, &service);
    if (error != 0) {
        close_service(manager, service);
        if (error == ERROR_SERVICE_DOES_NOT_EXIST)
            return 0;
        *failed = "OpenServiceW";
        return error;
    }
    error = remove_service_rights(name, failed);
    if (!ControlService(service, SERVICE_CONTROL_STOP, &status) && GetLastError() != ERROR_SERVICE_NOT_ACTIVE
        && error == 0) {
        error = GetLastError();
        *failed = "ControlService";
    }
    if (!DeleteService(service) && GetLastError() != ERROR_SERVICE_MARKED_FOR_DELETE && error == 0) {
        error = GetLastError();
        *failed = "DeleteService";
    }
    close_service(manager, service);
    return error;
}

/* The test service as it runs: its name, the command line of the checks
 * it starts, the event its control handler sets when it is asked to
 * stop, and the handle it reports its state through. */
static const WCHAR *service_name;
static WCHAR *service_checks;
static HANDLE service_stop;
static SERVICE_STATUS_HANDLE service_status;

/* Report the test service's STATE, and, once it has stopped, CODE: 0, or
 * the checks' exit code, or the error that kept them from starting. */
static void report_service(DWORD state, DWORD code)
{
    SERVICE_STATUS status;
    memset(&status, 0, sizeof status);
    status.dwServiceType = SERVICE_WIN32_OWN_PROCESS;
    status.dwCurrentState = state;
    status.dwControlsAccepted = state == SERVICE_RUNNING ? SERVICE_ACCEPT_STOP : 0;
    status.dwWin32ExitCode = code == 0 ? NO_ERROR : ERROR_SERVICE_SPECIFIC_ERROR;
    status.dwServiceSpecificExitCode = code;
    SetServiceStatus(service_status, &status);
}

static DWORD WINAPI service_control(DWORD control, DWORD type, LPVOID data, LPVOID context)
{
    (void)type;
    (void)data;
    (void)context;
    switch (control) {
    case SERVICE_CONTROL_STOP:
        SetEvent(service_stop);
        return NO_ERROR;
    case SERVICE_CONTROL_INTERROGATE:
        return NO_ERROR;
    default:
        return ERROR_CALL_NOT_IMPLEMENTED;
    }
}

/* Run the checks as a process of the service's own, which runs as its
 * account with its token, wait until they end or the service is asked to
 * stop, which ends them, and stop with their exit code. */
static VOID WINAPI service_main(DWORD argc, LPWSTR *argv)
{
    STARTUPINFOW startup;
    PROCESS_INFORMATION checks;
    HANDLE waits[2];
    DWORD code = 0;
    (void)argc;
    (void)argv;
    service_status = RegisterServiceCtrlHandlerExW(service_name, service_control, NULL);
    if (service_status == NULL)
        return;
    report_service(SERVICE_RUNNING, 0);
    memset(&startup, 0, sizeof startup);
    startup.cb = sizeof startup;
    if (!CreateProcessW(NULL, service_checks, NULL, NULL, FALSE, 0, NULL, NULL, &startup, &checks)) {
        report_service(SERVICE_STOPPED, GetLastError());
        return;
    }
    CloseHandle(checks.hThread);
    waits[0] = checks.hProcess;
    waits[1] = service_stop;
    if (WaitForMultipleObjects(2, waits, FALSE, INFINITE) != WAIT_OBJECT_0) {
        TerminateProcess(checks.hProcess, STOPPED_EXIT_CODE);
        WaitForSingleObject(checks.hProcess, INFINITE);
    }
    if (!GetExitCodeProcess(checks.hProcess, &code))
        code = GetLastError();
    CloseHandle(checks.hProcess);
    report_service(SERVICE_STOPPED, code);
}

/* Run as the service NAME, which the service manager started, until it
 * stops: it runs the command line CHECKS and stops when that ends.
 * Answers once the service has stopped. */
unsigned long nova_test_service_dispatch(const wchar_t *name, const wchar_t *checks)
{
    SERVICE_TABLE_ENTRYW table[2];
    size_t length = wcslen(checks) + 1;
    unsigned long error = 0;
    service_checks = malloc(length * sizeof *service_checks);
    if (service_checks == NULL)
        return ERROR_NOT_ENOUGH_MEMORY;
    memcpy(service_checks, checks, length * sizeof *service_checks);
    service_name = name;
    service_stop = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (service_stop == NULL) {
        error = GetLastError();
        free(service_checks);
        return error;
    }
    table[0].lpServiceName = (LPWSTR)name;
    table[0].lpServiceProc = service_main;
    table[1].lpServiceName = NULL;
    table[1].lpServiceProc = NULL;
    if (!StartServiceCtrlDispatcherW(table))
        error = GetLastError();
    CloseHandle(service_stop);
    free(service_checks);
    return error;
}

/* The names of the file and of the directory a creation probe makes in
 * each directory, and the room the path of one takes. */
#define PROBE_FILE L"nova-nix-creation-file"
#define PROBE_DIRECTORY L"nova-nix-creation-directory"
#define PROBE_PATH_CHARS 1024

/* What an entry of the errors a creation probe fills is until the probe has
 * tried the creation it is for: no Win32 error has this value. */
#define PROBE_UNTRIED 0xFFFFFFFFUL

/* The SID of the Users group, which every logon's token carries. */
#define USERS_SID L"S-1-5-32-545"

/* The path of the entry LEAF in the directory DIRECTORY, in PATH of
 * PROBE_PATH_CHARS wide characters: 0 where it fits. */
static int probe_path(const wchar_t *directory, const wchar_t *leaf, wchar_t *path)
{
    size_t length = wcslen(directory);
    int separator = length > 0 && directory[length - 1] != L'\\';
    if (length + (size_t)separator + wcslen(leaf) + 1 > PROBE_PATH_CHARS)
        return -1;
    wcscpy(path, directory);
    if (separator)
        wcscat(path, L"\\");
    wcscat(path, leaf);
    return 0;
}

/* Log the account NAME on with PASSWORD as a batch job, which is how the
 * service logs a build account on, act as the account, and try to create
 * a file and a directory in each of the COUNT directories DIRECTORIES
 * names: ERRORS[2 * i] is the Win32 error of the file's creation in
 * directory i and ERRORS[2 * i + 1] that of the directory's, 0 where it
 * was made.  What was made, and nothing else, is removed afterwards by this
 * process itself, not as the account: an entry of a probe's name that was
 * there is left, as its creation failed.  *IN_USERS is 1 where the
 * account's token holds the Users group.  0 where the logon and the probes
 * were made, whatever the probes answered, and the Win32 error of the call
 * that failed otherwise, which for a thread that could not be returned to
 * this process's own identity is the failure of that, with nothing
 * removed. */
unsigned long nova_test_batch_creation(const wchar_t *name, const wchar_t *password,
                                       const wchar_t *const *directories, unsigned long count,
                                       unsigned long *errors, int *in_users)
{
    HANDLE token = NULL;
    HANDLE identification = NULL;
    PSID users = NULL;
    BOOL member = FALSE;
    unsigned long error = 0;
    unsigned long index;
    wchar_t path[PROBE_PATH_CHARS];
    *in_users = 0;
    for (index = 0; index < 2 * count; index++)
        errors[index] = PROBE_UNTRIED;
    if (!LogonUserW(name, L".", password, LOGON32_LOGON_BATCH, LOGON32_PROVIDER_DEFAULT, &token))
        return GetLastError();
    if (!ConvertStringSidToSidW(USERS_SID, &users)) {
        error = GetLastError();
        CloseHandle(token);
        return error;
    }
    /* CheckTokenMembership reads an impersonation token.  Given none while
     * the thread impersonates the account, it opens the thread's token as
     * the account, which a token the runner was handed need not let it
     * query; so the runner reads an identification copy before the thread
     * impersonates. */
    if (!DuplicateToken(token, SecurityIdentification, &identification)
        || !CheckTokenMembership(identification, users, &member))
        error = GetLastError();
    if (identification != NULL)
        CloseHandle(identification);
    LocalFree(users);
    if (error != 0) {
        CloseHandle(token);
        return error;
    }
    *in_users = member ? 1 : 0;
    if (!ImpersonateLoggedOnUser(token)) {
        error = GetLastError();
        CloseHandle(token);
        return error;
    }
    for (index = 0; error == 0 && index < count; index++) {
        HANDLE file;
        if (probe_path(directories[index], PROBE_FILE, path) != 0) {
            error = ERROR_BUFFER_OVERFLOW;
            break;
        }
        file = CreateFileW(path, GENERIC_WRITE, 0, NULL, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, NULL);
        if (file == INVALID_HANDLE_VALUE) {
            errors[2 * index] = GetLastError();
        } else {
            errors[2 * index] = 0;
            CloseHandle(file);
        }
        if (probe_path(directories[index], PROBE_DIRECTORY, path) != 0) {
            error = ERROR_BUFFER_OVERFLOW;
            break;
        }
        errors[2 * index + 1] = CreateDirectoryW(path, NULL) ? 0 : GetLastError();
    }
    if (!RevertToSelf()) {
        /* The thread is still the account, and the removal below is the
         * runner's to make: nothing is removed from here. */
        if (error == 0)
            error = GetLastError();
        CloseHandle(token);
        return error;
    }
    for (index = 0; index < count; index++) {
        if (errors[2 * index] == 0 && probe_path(directories[index], PROBE_FILE, path) == 0)
            DeleteFileW(path);
        if (errors[2 * index + 1] == 0 && probe_path(directories[index], PROBE_DIRECTORY, path) == 0)
            RemoveDirectoryW(path);
    }
    CloseHandle(token);
    return error;
}

/* Give the file or directory PATH the DACL of the security descriptor
 * SDDL describes, protected from what its directory passes down. */
unsigned long nova_test_set_sddl(const wchar_t *path, const wchar_t *sddl)
{
    PSECURITY_DESCRIPTOR descriptor = NULL;
    PACL dacl = NULL;
    BOOL present = FALSE;
    BOOL defaulted = FALSE;
    unsigned long error;
    if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &descriptor, NULL))
        return GetLastError();
    if (!GetSecurityDescriptorDacl(descriptor, &present, &dacl, &defaulted))
        error = GetLastError();
    else
        error = SetNamedSecurityInfoW((LPWSTR)path, SE_FILE_OBJECT,
                                      DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION, NULL, NULL, dacl,
                                      NULL);
    LocalFree(descriptor);
    return error;
}

/* Give the directory PATH the protected DACL of the security descriptor
 * SDDL describes through a handle opened to it, as SetKernelObjectSecurity
 * does, which passes none of the list's entries to the directory's children:
 * 0 or the Win32 error of the step that failed. */
unsigned long nova_test_kernel_set_dacl(const wchar_t *path, const wchar_t *sddl)
{
    PSECURITY_DESCRIPTOR descriptor = NULL;
    HANDLE directory;
    unsigned long error = 0;
    if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &descriptor, NULL))
        return GetLastError();
    directory = CreateFileW(path, WRITE_DAC, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL, OPEN_EXISTING,
                            FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    if (directory == INVALID_HANDLE_VALUE) {
        error = GetLastError();
    } else {
        if (!SetKernelObjectSecurity(directory, DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION,
                                     descriptor))
            error = GetLastError();
        CloseHandle(directory);
    }
    LocalFree(descriptor);
    return error;
}

/* The system access list that holds the Low mandatory label alone, as a
 * directory a build writes in is given it: no process of a lower level than
 * Medium may write what has none. */
#define LOW_LABEL_SDDL L"S:(ML;;NW;;;LW)"

/* The same label as an entry for what a directory holds alone, which gives
 * the directory itself no label, so that it is read at Medium. */
#define LOW_LABEL_FOR_CHILDREN_SDDL L"S:(ML;OICIIO;NW;;;LW)"

/* Give the file or directory PATH the system access list the SDDL describes,
 * a mandatory label alone, and leave its access list as it is. */
static unsigned long set_label(const wchar_t *path, const wchar_t *sddl)
{
    PSECURITY_DESCRIPTOR descriptor = NULL;
    PACL label = NULL;
    BOOL present = FALSE;
    BOOL defaulted = FALSE;
    unsigned long error;
    if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &descriptor, NULL))
        return GetLastError();
    if (!GetSecurityDescriptorSacl(descriptor, &present, &label, &defaulted))
        error = GetLastError();
    else
        error = SetNamedSecurityInfoW((LPWSTR)path, SE_FILE_OBJECT, LABEL_SECURITY_INFORMATION, NULL, NULL, NULL, label);
    LocalFree(descriptor);
    return error;
}

/* Give the file or directory PATH the Low mandatory label, which a process
 * at the Low integrity level needs on whatever it is to write, and leave
 * its access list as it is. */
unsigned long nova_test_label_low(const wchar_t *path)
{
    return set_label(path, LOW_LABEL_SDDL);
}

/* Give the directory PATH the Low mandatory label as an entry for what it
 * holds alone, in place of the label it has. */
unsigned long nova_test_label_children_only(const wchar_t *path)
{
    return set_label(path, LOW_LABEL_FOR_CHILDREN_SDDL);
}

/* Set each of the start privileges in this process's token to ATTRIBUTES,
 * SE_PRIVILEGE_ENABLED to enable it and 0 to disable it.  Answers 0, or the
 * Win32 error of the step that failed. */
static unsigned long set_start_privileges(DWORD attributes)
{
    HANDLE self = NULL;
    unsigned long error = 0;
    size_t i;

    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES, &self))
        return GetLastError();
    for (i = 0; i < START_PRIVILEGE_COUNT && error == 0; i++) {
        TOKEN_PRIVILEGES wanted;
        wanted.PrivilegeCount = 1;
        wanted.Privileges[0].Attributes = attributes;
        if (!LookupPrivilegeValueW(NULL, start_privileges[i], &wanted.Privileges[0].Luid)
            || !AdjustTokenPrivileges(self, FALSE, &wanted, 0, NULL, NULL))
            error = GetLastError();
        /* The call succeeds for a privilege the token does not hold, and
         * says so in the thread's last error alone. */
        else if (GetLastError() != ERROR_SUCCESS)
            error = GetLastError();
    }
    CloseHandle(self);
    return error;
}

/* Start COMMAND as the account whose primary TOKEN this is, with no
 * console, as a process a build left running is, outside the build's
 * job; *PID gets its ID.  The privileges that takes are enabled in this
 * process's token for the call alone, as the sandbox helper enables them,
 * since the process that runs the checks holds them disabled otherwise. */
unsigned long nova_test_start_as(void *token, const wchar_t *command, unsigned long *pid)
{
    static WCHAR logon_desktop[] = L"";
    STARTUPINFOW startup;
    PROCESS_INFORMATION started;
    size_t length = wcslen(command) + 1;
    WCHAR *line;
    unsigned long error;
    unsigned long disabled;

    *pid = 0;
    line = malloc(length * sizeof *line);
    if (line == NULL)
        return ERROR_NOT_ENOUGH_MEMORY;
    memcpy(line, command, length * sizeof *line);
    memset(&startup, 0, sizeof startup);
    startup.cb = sizeof startup;
    startup.lpDesktop = logon_desktop;
    error = set_start_privileges(SE_PRIVILEGE_ENABLED);
    if (error == 0) {
        if (CreateProcessAsUserW(token, NULL, line, NULL, NULL, FALSE, DETACHED_PROCESS, NULL, NULL, &startup,
                                 &started)) {
            CloseHandle(started.hThread);
            CloseHandle(started.hProcess);
            *pid = started.dwProcessId;
        } else {
            error = GetLastError();
        }
    }
    disabled = set_start_privileges(0);
    if (error == 0)
        error = disabled;
    free(line);
    return error;
}

/* Start COMMAND as a process of the logon session the process PID is in,
 * outside that process's job, as one it started with a copy of its own
 * token would be: the primary token of PID is duplicated and the command
 * started with the copy.  *STARTED gets the new process's ID. */
unsigned long nova_test_start_as_process_of(unsigned long pid, const wchar_t *command, unsigned long *started)
{
    HANDLE process = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);
    HANDLE token = NULL;
    HANDLE primary = NULL;
    unsigned long error = 0;

    *started = 0;
    if (process == NULL)
        return GetLastError();
    if (!OpenProcessToken(process, TOKEN_DUPLICATE | TOKEN_QUERY, &token))
        error = GetLastError();
    else if (!DuplicateTokenEx(token, MAXIMUM_ALLOWED, NULL, SecurityImpersonation, TokenPrimary, &primary))
        error = GetLastError();
    else
        error = nova_test_start_as(primary, command, started);
    if (primary != NULL)
        CloseHandle(primary);
    if (token != NULL)
        CloseHandle(token);
    CloseHandle(process);
    return error;
}

/* Open the file PATH for writing, sharing it for reading, writing and
 * deletion, and keep the handle open until this process ends: *HELD gets
 * it.  The write handle a process keeps to a file it was handed. */
unsigned long nova_test_open_for_writing(const wchar_t *path, void **held)
{
    HANDLE file = CreateFileW(path, GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                              OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL, NULL);
    *held = NULL;
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    *held = file;
    return 0;
}

/* Write the LENGTH bytes at BYTES at the start of the file the handle HELD
 * is open on. */
unsigned long nova_test_write_through(void *held, const char *bytes, unsigned long length)
{
    DWORD written = 0;
    if (SetFilePointer((HANDLE)held, 0, NULL, FILE_BEGIN) == INVALID_SET_FILE_POINTER && GetLastError() != NO_ERROR)
        return GetLastError();
    if (!WriteFile((HANDLE)held, bytes, length, &written, NULL))
        return GetLastError();
    return written == length ? 0 : ERROR_WRITE_FAULT;
}

/* What this process may do to each process running as the account whose
 * SID's string SID_TEXT is: entries of its program's name and what opening
 * it to end it and to wait on it answer, NAME:TERMINATE:SYNCHRONIZE, each
 * ended by a semicolon, in TEXT, CAPACITY characters; one that does not
 * fit is left out, and *COUNT gets how many processes there are. */
unsigned long nova_test_account_processes(const wchar_t *sid_text, wchar_t *text, unsigned long capacity,
                                          unsigned long *count)
{
    PSID sid = NULL;
    HANDLE snapshot;
    PROCESSENTRY32W entry;
    size_t used = 0;
    BOOL listed;
    unsigned long error = 0;
    *count = 0;
    if (capacity == 0)
        return ERROR_INSUFFICIENT_BUFFER;
    text[0] = L'\0';
    if (!ConvertStringSidToSidW(sid_text, &sid))
        return GetLastError();
    snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if (snapshot == INVALID_HANDLE_VALUE) {
        error = GetLastError();
        LocalFree(sid);
        return error;
    }
    entry.dwSize = sizeof entry;
    for (listed = Process32FirstW(snapshot, &entry); listed; listed = Process32NextW(snapshot, &entry)) {
        HANDLE process = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, entry.th32ProcessID);
        HANDLE token = NULL;
        union token_user user;
        DWORD size = 0;
        if (process == NULL)
            continue;
        if (OpenProcessToken(process, TOKEN_QUERY, &token)
            && GetTokenInformation(token, TokenUser, &user, sizeof user, &size) && EqualSid(user.user.User.Sid, sid)) {
            HANDLE ending = OpenProcess(PROCESS_TERMINATE, FALSE, entry.th32ProcessID);
            unsigned long terminate = ending != NULL ? 0 : GetLastError();
            HANDLE waitable = OpenProcess(SYNCHRONIZE, FALSE, entry.th32ProcessID);
            unsigned long synchronize = waitable != NULL ? 0 : GetLastError();
            WCHAR line[MAX_PATH + 32];
            int length = swprintf(line, sizeof line / sizeof line[0], L"%ls:%lu:%lu;", entry.szExeFile, terminate,
                                  synchronize);
            if (length > 0 && used + (size_t)length < capacity) {
                memcpy(text + used, line, ((size_t)length + 1) * sizeof *text);
                used += (size_t)length;
            }
            (*count)++;
            if (ending != NULL)
                CloseHandle(ending);
            if (waitable != NULL)
                CloseHandle(waitable);
        }
        if (token != NULL)
            CloseHandle(token);
        CloseHandle(process);
    }
    CloseHandle(snapshot);
    LocalFree(sid);
    return 0;
}

typedef NTSTATUS(NTAPI *nova_nt_query_process)(HANDLE, PROCESSINFOCLASS, PVOID, ULONG, PULONG);

/* NtQueryInformationProcess, which ntdll exports and no import library
 * names, or NULL where it cannot be found. */
static nova_nt_query_process nt_query_process(void)
{
    HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");
    return ntdll == NULL ? NULL : (nova_nt_query_process)GetProcAddress(ntdll, "NtQueryInformationProcess");
}

/* The class of NtQueryInformationProcess that answers the ID of the console
 * host serving a process (ProcessConsoleHostProcess), which winternl.h
 * leaves out.  The answer carries flags in its low two bits, which a process
 * ID, a multiple of four, does not have. */
#define PROCESS_CONSOLE_HOST_CLASS 49
#define CONSOLE_HOST_FLAG_MASK 3

/* The ID of the console host that serves this process's console, in *PID. */
unsigned long nova_test_console_host(unsigned long *pid)
{
    nova_nt_query_process query = nt_query_process();
    ULONG_PTR answer = 0;
    ULONG returned = 0;
    *pid = 0;
    if (query == NULL)
        return ERROR_PROC_NOT_FOUND;
    if (query(GetCurrentProcess(), (PROCESSINFOCLASS)PROCESS_CONSOLE_HOST_CLASS, &answer, sizeof answer, &returned)
        != 0)
        return ERROR_GEN_FAILURE;
    *pid = (unsigned long)(answer & ~(ULONG_PTR)CONSOLE_HOST_FLAG_MASK);
    return 0;
}

/* Leave this process's console and attach to the console of the process
 * PID: 0 where it attached, and the Win32 error where it did not. */
unsigned long nova_test_attach_console(unsigned long pid)
{
    FreeConsole();
    return AttachConsole(pid) ? 0 : GetLastError();
}

/* The most processes descended from this one that are looked at. */
#define DESCENDANT_LIMIT 64

/* Whether PID is one of the COUNT IDs in PIDS. */
static int pid_listed(const DWORD *pids, size_t count, DWORD pid)
{
    size_t i;
    for (i = 0; i < count; i++)
        if (pids[i] == pid)
            return 1;
    return 0;
}

/* Put this process's ID, then the IDs of the processes descended from it as
 * the snapshot's parent IDs say, up to DESCENDANT_LIMIT, in PIDS, and
 * answer how many there are. */
static size_t collect_descendants(HANDLE snapshot, DWORD *pids)
{
    size_t count = 0;
    int grew = 1;
    pids[count++] = GetCurrentProcessId();
    while (grew) {
        PROCESSENTRY32W entry;
        BOOL listed;
        grew = 0;
        entry.dwSize = sizeof entry;
        for (listed = Process32FirstW(snapshot, &entry); listed; listed = Process32NextW(snapshot, &entry)) {
            if (count < DESCENDANT_LIMIT && !pid_listed(pids, count, entry.th32ProcessID)
                && pid_listed(pids, count, entry.th32ParentProcessID)) {
                pids[count++] = entry.th32ProcessID;
                grew = 1;
            }
        }
    }
    return count;
}

/* The state of the privilege named NAME in the token TOKEN: 0 when the
 * token lacks it, 1 when it holds it disabled, 2 when it holds it enabled,
 * and -1 when that cannot be told. */
static int privilege_state(HANDLE token, const WCHAR *name)
{
    union {
        TOKEN_PRIVILEGES privileges;
        BYTE bytes[4096];
    } held;
    DWORD size = 0;
    LUID wanted;
    DWORD i;
    if (!LookupPrivilegeValueW(NULL, name, &wanted)
        || !GetTokenInformation(token, TokenPrivileges, &held, sizeof held, &size))
        return -1;
    for (i = 0; i < held.privileges.PrivilegeCount; i++) {
        const LUID_AND_ATTRIBUTES *entry = &held.privileges.Privileges[i];
        if (entry->Luid.LowPart == wanted.LowPart && entry->Luid.HighPart == wanted.HighPart)
            return (entry->Attributes & SE_PRIVILEGE_ENABLED) != 0 ? 2 : 1;
    }
    return 0;
}

/* When the process PROCESS began, as the 64-bit count of 100-nanosecond
 * intervals Windows gives, which no running process has as 0.  Answers 0, or
 * the Win32 error that kept it from being read. */
static unsigned long process_created(HANDLE process, unsigned long long *created)
{
    FILETIME began;
    FILETIME ended;
    FILETIME kernel;
    FILETIME user;
    if (!GetProcessTimes(process, &began, &ended, &kernel, &user))
        return GetLastError();
    *created = ((unsigned long long)began.dwHighDateTime << 32) | began.dwLowDateTime;
    return 0;
}

/* What the token of the running process with the ID PID holds of the two
 * privileges that start a process as another account: *ASSIGN and *QUOTA
 * get 0 for a privilege the token lacks, 1 for one it holds disabled, 2 for
 * one it holds enabled and -1 where that cannot be told.  A process ID is
 * reused once its process has ended, so where *CREATED is not 0 the process
 * must have begun then, as a listing gave it, and any other process with the
 * ID is no process found; one that cannot be opened is such a process, since
 * every process of this process's account can be.  *CREATED gets when the
 * process began.  Answers 0, or ERROR_NOT_FOUND where no process with that
 * ID and creation time runs, or the Win32 error that kept it from being
 * read. */
unsigned long nova_test_process_privileges(unsigned long pid, unsigned long long *created, int *assign, int *quota)
{
    HANDLE process;
    HANDLE token = NULL;
    unsigned long long began = 0;
    unsigned long error = 0;
    *assign = -1;
    *quota = -1;
    process = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION | SYNCHRONIZE, FALSE, pid);
    if (process == NULL) {
        error = GetLastError();
        return error == ERROR_INVALID_PARAMETER || error == ERROR_ACCESS_DENIED ? ERROR_NOT_FOUND : error;
    }
    error = process_created(process, &began);
    if (error == 0 && *created != 0 && *created != began)
        error = ERROR_NOT_FOUND;
    /* A process that has ended stays open while anything holds a handle to it. */
    if (error == 0 && WaitForSingleObject(process, 0) == WAIT_OBJECT_0)
        error = ERROR_NOT_FOUND;
    if (error == 0 && !OpenProcessToken(process, TOKEN_QUERY, &token))
        error = GetLastError();
    if (error == 0) {
        *created = began;
        *assign = privilege_state(token, start_privileges[0]);
        *quota = privilege_state(token, start_privileges[1]);
        CloseHandle(token);
    }
    CloseHandle(process);
    return error;
}

/* Enable the privilege named NAME in this process's own token where
 * ENABLED is not 0, and disable it where it is 0.  Answers 0, or the Win32
 * error of the step that failed, ERROR_NOT_ALL_ASSIGNED for a privilege the
 * token lacks. */
unsigned long nova_test_set_own_privilege(const wchar_t *name, int enabled)
{
    HANDLE self = NULL;
    TOKEN_PRIVILEGES wanted;
    unsigned long error = 0;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_ADJUST_PRIVILEGES, &self))
        return GetLastError();
    wanted.PrivilegeCount = 1;
    wanted.Privileges[0].Attributes = enabled != 0 ? SE_PRIVILEGE_ENABLED : 0;
    if (!LookupPrivilegeValueW(NULL, name, &wanted.Privileges[0].Luid)
        || !AdjustTokenPrivileges(self, FALSE, &wanted, 0, NULL, NULL))
        error = GetLastError();
    /* The call succeeds for a privilege the token does not hold, and says
     * so in the thread's last error alone. */
    else if (GetLastError() != ERROR_SUCCESS)
        error = GetLastError();
    CloseHandle(self);
    return error;
}

/* The state of the privilege named NAME in this process's own token, as
 * privilege_state gives it: 0 where the token lacks it, 1 where it holds it
 * disabled, 2 where it holds it enabled and -1 where that cannot be told. */
int nova_test_own_privilege_state(const wchar_t *name)
{
    HANDLE token = NULL;
    int state;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return -1;
    state = privilege_state(token, name);
    CloseHandle(token);
    return state;
}

/* What the processes descended from this one that run as this process's
 * account hold of the two privileges that start a process as another
 * account: entries of the program's name, its ID, its parent's ID, the state
 * of each privilege and when the process began (as process_created gives
 * it, which with the ID names the process while it runs), NAME:ID:PARENT:
 * ASSIGN:QUOTA:CREATED, each ended by a semicolon, in TEXT, CAPACITY
 * characters; a state is 0 for a privilege the token lacks, 1 for one it
 * holds disabled, 2 for one it holds enabled and -1 for one that cannot be
 * told, and an entry that does not fit is left out. */
unsigned long nova_test_descendant_privileges(wchar_t *text, unsigned long capacity)
{
    DWORD pids[DESCENDANT_LIMIT];
    union token_user own;
    HANDLE snapshot;
    HANDLE own_token = NULL;
    DWORD size = 0;
    PROCESSENTRY32W entry;
    BOOL listed;
    size_t count;
    size_t used = 0;
    unsigned long error = 0;
    if (capacity == 0)
        return ERROR_INSUFFICIENT_BUFFER;
    text[0] = L'\0';
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &own_token))
        return GetLastError();
    if (!GetTokenInformation(own_token, TokenUser, &own, sizeof own, &size)) {
        error = GetLastError();
        CloseHandle(own_token);
        return error;
    }
    snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    if (snapshot == INVALID_HANDLE_VALUE) {
        error = GetLastError();
        CloseHandle(own_token);
        return error;
    }
    count = collect_descendants(snapshot, pids);
    entry.dwSize = sizeof entry;
    for (listed = Process32FirstW(snapshot, &entry); listed; listed = Process32NextW(snapshot, &entry)) {
        HANDLE process;
        HANDLE token = NULL;
        union token_user user;
        if (entry.th32ProcessID == pids[0] || !pid_listed(pids, count, entry.th32ProcessID))
            continue;
        process = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, entry.th32ProcessID);
        if (process == NULL)
            continue;
        if (OpenProcessToken(process, TOKEN_QUERY, &token)
            && GetTokenInformation(token, TokenUser, &user, sizeof user, &size)
            && EqualSid(user.user.User.Sid, own.user.User.Sid)) {
            WCHAR line[MAX_PATH + 64];
            unsigned long long began = 0;
            int length = 0;
            unsigned long timed = process_created(process, &began);
            if (timed != 0)
                error = timed;
            else
                length = swprintf(line, sizeof line / sizeof line[0], L"%ls:%lu:%lu:%d:%d:%llu;", entry.szExeFile,
                                  (unsigned long)entry.th32ProcessID, (unsigned long)entry.th32ParentProcessID,
                                  privilege_state(token, start_privileges[0]),
                                  privilege_state(token, start_privileges[1]), began);
            if (length > 0 && used + (size_t)length < capacity) {
                memcpy(text + used, line, ((size_t)length + 1) * sizeof *text);
                used += (size_t)length;
            }
        }
        if (token != NULL)
            CloseHandle(token);
        CloseHandle(process);
    }
    CloseHandle(snapshot);
    CloseHandle(own_token);
    return error;
}

/* Where the parameters a process was started with keep its current
 * directory, the DosPath of a UNICODE_STRING: winternl.h leaves their
 * layout out, and this is the 64-bit one, which Windows does not change. */
#define PARAMETERS_CURRENT_DIRECTORY_OFFSET 0x38
typedef char process_is_64_bit[sizeof(void *) == 8 ? 1 : -1];

/* The current directory of the process PID as it is when this reads it, as
 * the text its parameters hold (the PEB's current directory), in TEXT,
 * CAPACITY characters: a process of this process's account is read from its
 * memory.  It is where the process started unless the process has changed
 * directory since. */
unsigned long nova_test_process_directory(unsigned long pid, wchar_t *text, unsigned long capacity)
{
    nova_nt_query_process query = nt_query_process();
    HANDLE process;
    PROCESS_BASIC_INFORMATION basic;
    PEB peb;
    UNICODE_STRING directory;
    ULONG returned = 0;
    SIZE_T got = 0;
    unsigned long error = 0;
    if (capacity == 0)
        return ERROR_INSUFFICIENT_BUFFER;
    text[0] = L'\0';
    if (query == NULL)
        return ERROR_PROC_NOT_FOUND;
    process = OpenProcess(PROCESS_QUERY_INFORMATION | PROCESS_VM_READ, FALSE, pid);
    if (process == NULL)
        return GetLastError();
    if (query(process, ProcessBasicInformation, &basic, sizeof basic, &returned) != 0)
        error = ERROR_GEN_FAILURE;
    else if (!ReadProcessMemory(process, basic.PebBaseAddress, &peb, sizeof peb, &got))
        error = GetLastError();
    else if (!ReadProcessMemory(process, (const BYTE *)peb.ProcessParameters + PARAMETERS_CURRENT_DIRECTORY_OFFSET,
                                &directory, sizeof directory, &got))
        error = GetLastError();
    else if (directory.Length / sizeof(WCHAR) >= capacity)
        error = ERROR_INSUFFICIENT_BUFFER;
    else if (!ReadProcessMemory(process, directory.Buffer, text, directory.Length, &got))
        error = GetLastError();
    else
        text[directory.Length / sizeof(WCHAR)] = L'\0';
    CloseHandle(process);
    return error;
}

unsigned long nova_test_close_handle(void *handle)
{
    return CloseHandle(handle) ? 0 : GetLastError();
}

/* Release what a call here allocated for LocalFree: a SID's string or a
 * password. */
void nova_test_local_free(wchar_t *text)
{
    LocalFree(text);
}

/* Make the directory PATH with the security descriptor SDDL describes. */
unsigned long nova_test_directory_with_sddl(const wchar_t *path, const wchar_t *sddl)
{
    PSECURITY_DESCRIPTOR descriptor = NULL;
    SECURITY_ATTRIBUTES attributes;
    unsigned long error = 0;
    if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &descriptor, NULL))
        return GetLastError();
    attributes.nLength = sizeof attributes;
    attributes.lpSecurityDescriptor = descriptor;
    attributes.bInheritHandle = FALSE;
    if (!CreateDirectoryW(path, &attributes))
        error = GetLastError();
    LocalFree(descriptor);
    return error;
}

/* Start the command line COMMAND as a process that holds none of this
 * process's handles, and *PID its ID.  It inherits one handle, the null
 * device opened for it alone, which is each of its standard handles, the
 * list of handles it inherits naming that one and no other; it has no
 * console.  A process started in a job joins the job.  Answers 0, or the
 * Win32 error of the call that failed. */
unsigned long nova_test_start_holding_nothing(const wchar_t *command, unsigned long *pid)
{
    SECURITY_ATTRIBUTES inheritable;
    STARTUPINFOEXW startup;
    PROCESS_INFORMATION started;
    SIZE_T size = 0;
    size_t length = wcslen(command) + 1;
    WCHAR *line;
    HANDLE null_device;
    unsigned long error = 0;

    *pid = 0;
    memset(&inheritable, 0, sizeof inheritable);
    inheritable.nLength = sizeof inheritable;
    inheritable.bInheritHandle = TRUE;
    null_device = CreateFileW(L"NUL", GENERIC_READ | GENERIC_WRITE, FILE_SHARE_READ | FILE_SHARE_WRITE, &inheritable,
                              OPEN_EXISTING, 0, NULL);
    if (null_device == INVALID_HANDLE_VALUE)
        return GetLastError();
    memset(&startup, 0, sizeof startup);
    startup.StartupInfo.cb = sizeof startup;
    startup.StartupInfo.dwFlags = STARTF_USESTDHANDLES;
    startup.StartupInfo.hStdInput = null_device;
    startup.StartupInfo.hStdOutput = null_device;
    startup.StartupInfo.hStdError = null_device;
    /* Asked of no list, the call fails, answering the size a list takes. */
    InitializeProcThreadAttributeList(NULL, 1, 0, &size);
    startup.lpAttributeList = (LPPROC_THREAD_ATTRIBUTE_LIST)malloc(size);
    line = malloc(length * sizeof *line);
    if (startup.lpAttributeList == NULL || line == NULL) {
        error = ERROR_NOT_ENOUGH_MEMORY;
    } else if (!InitializeProcThreadAttributeList(startup.lpAttributeList, 1, 0, &size)) {
        error = GetLastError();
    } else {
        memcpy(line, command, length * sizeof *line);
        if (!UpdateProcThreadAttribute(startup.lpAttributeList, 0, PROC_THREAD_ATTRIBUTE_HANDLE_LIST, &null_device,
                                       sizeof null_device, NULL, NULL)) {
            error = GetLastError();
        } else if (CreateProcessW(NULL, line, NULL, NULL, TRUE, EXTENDED_STARTUPINFO_PRESENT | DETACHED_PROCESS, NULL,
                                  NULL, &startup.StartupInfo, &started)) {
            CloseHandle(started.hThread);
            CloseHandle(started.hProcess);
            *pid = started.dwProcessId;
        } else {
            error = GetLastError();
        }
        DeleteProcThreadAttributeList(startup.lpAttributeList);
    }
    free(line);
    free(startup.lpAttributeList);
    CloseHandle(null_device);
    return error;
}

/* Have this process hold COUNT more handles, each a copy of one of an
 * event, which it never closes, so that its exit, which closes every
 * handle it holds before its handle is signalled, takes long; *HELD is how
 * many it holds.  Answers 0, or the Win32 error of the call that failed
 * before every copy was made. */
unsigned long nova_test_hold_handles(unsigned long count, unsigned long *held)
{
    HANDLE self = GetCurrentProcess();
    HANDLE event = CreateEventW(NULL, TRUE, FALSE, NULL);
    unsigned long i;
    *held = 0;
    if (event == NULL)
        return GetLastError();
    for (i = 0; i < count; i++) {
        HANDLE copy;
        if (!DuplicateHandle(self, event, self, &copy, 0, FALSE, DUPLICATE_SAME_ACCESS))
            return GetLastError();
        *held = i + 1;
    }
    return 0;
}

/* Open the process PID to wait on, for nova_test_process_exited and
 * nova_test_close_handle; the handle keeps the ID from naming another
 * process until it is closed.  Answers 0 or the Win32 error of the call
 * that failed. */
unsigned long nova_test_process_watch(unsigned long pid, void **process)
{
    HANDLE opened = OpenProcess(SYNCHRONIZE, FALSE, pid);

    *process = NULL;
    if (opened == NULL)
        return GetLastError();
    *process = opened;
    return 0;
}

/* Have this process commit BYTES of memory, writing each page of it, which
 * it never frees, so that its exit, which takes its address space down
 * before its handle is signalled, takes long.  Answers 0, or the Win32
 * error of the call that failed. */
unsigned long nova_test_hold_memory(size_t bytes)
{
    SYSTEM_INFO system;
    unsigned char *memory;
    size_t at;

    GetSystemInfo(&system);
    memory = VirtualAlloc(NULL, bytes, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
    if (memory == NULL)
        return GetLastError();
    for (at = 0; at < bytes; at += system.dwPageSize)
        memory[at] = 1;
    return 0;
}

/* Whether the process a handle names has exited, which is when its handle
 * is signalled: 1 when it has, 0 when it has not, and -1 when it cannot be
 * told. */
int nova_test_process_exited(void *process)
{
    DWORD waited = WaitForSingleObject(process, 0);
    if (waited == WAIT_OBJECT_0)
        return 1;
    return waited == WAIT_TIMEOUT ? 0 : -1;
}

/* Whether the process PID is running: 1 when it is, 0 when it has ended
 * or no process has the ID, and -1 when it cannot be told. */
int nova_test_process_running(unsigned long pid)
{
    HANDLE process = OpenProcess(SYNCHRONIZE, FALSE, pid);
    DWORD waited;
    if (process == NULL)
        return GetLastError() == ERROR_INVALID_PARAMETER ? 0 : -1;
    waited = WaitForSingleObject(process, 0);
    CloseHandle(process);
    if (waited == WAIT_TIMEOUT)
        return 1;
    return waited == WAIT_OBJECT_0 ? 0 : -1;
}

/* The SID of the user this process runs as, its token's user, for
 * LocalFree. */
unsigned long nova_test_token_user(wchar_t **sid)
{
    union token_user buffer;
    HANDLE token = NULL;
    DWORD size = 0;
    unsigned long error = 0;
    *sid = NULL;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (!GetTokenInformation(token, TokenUser, &buffer, sizeof buffer, &size)
        || !ConvertSidToStringSidW(buffer.user.User.Sid, sid))
        error = GetLastError();
    CloseHandle(token);
    return error;
}

/* The user object WHICH names, this process's window station for 0 and
 * its thread's desktop for anything else.  Neither handle is closed. */
static HANDLE user_object(int which)
{
    return which == 0 ? (HANDLE)GetProcessWindowStation() : (HANDLE)GetThreadDesktop(GetCurrentThreadId());
}

/* The name of this process's window station or desktop, as WHICH says,
 * in NAME, CAPACITY characters. */
unsigned long nova_test_user_object_name(int which, wchar_t *name, unsigned long capacity)
{
    DWORD needed = 0;
    return GetUserObjectInformationW(user_object(which), UOI_NAME, name, capacity * sizeof *name, &needed)
               ? 0
               : GetLastError();
}

/* The ID of the logon session this process's token belongs to, its high
 * and low parts, which name the window station Windows makes for it. */
unsigned long nova_test_logon_id(unsigned long *high, unsigned long *low)
{
    TOKEN_STATISTICS statistics;
    HANDLE token = NULL;
    DWORD size = 0;
    unsigned long error = 0;
    *high = 0;
    *low = 0;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (GetTokenInformation(token, TokenStatistics, &statistics, sizeof statistics, &size)) {
        *high = (unsigned long)statistics.AuthenticationId.HighPart;
        *low = statistics.AuthenticationId.LowPart;
    } else {
        error = GetLastError();
    }
    CloseHandle(token);
    return error;
}

/* Open the window station NAME with whatever access its DACL grants this
 * process, and close it: a refusal says it grants none. */
unsigned long nova_test_open_station(const wchar_t *name)
{
    HWINSTA station = OpenWindowStationW(name, FALSE, MAXIMUM_ALLOWED);
    if (station == NULL)
        return GetLastError();
    CloseWindowStation(station);
    return 0;
}

/* The DACL of STATION, a window station, in SDDL, for LocalFree. */
static unsigned long station_sddl(HWINSTA station, wchar_t **sddl)
{
    SECURITY_INFORMATION wanted = DACL_SECURITY_INFORMATION;
    PSECURITY_DESCRIPTOR descriptor;
    DWORD needed = 0;
    unsigned long error = 0;
    GetUserObjectSecurity(station, &wanted, NULL, 0, &needed);
    if (needed == 0)
        return GetLastError();
    descriptor = LocalAlloc(LMEM_FIXED, needed);
    if (descriptor == NULL)
        return GetLastError();
    if (!GetUserObjectSecurity(station, &wanted, descriptor, needed, &needed)
        || !ConvertSecurityDescriptorToStringSecurityDescriptorW(descriptor, SDDL_REVISION_1, DACL_SECURITY_INFORMATION,
                                                                 sddl, NULL))
        error = GetLastError();
    LocalFree(descriptor);
    return error;
}

/* The DACL of this process's window station, NAME, in SDDL, for
 * LocalFree: read through the handle the process was given to it, or,
 * where that may not read it, through one opened by name to read it. */
unsigned long nova_test_station_dacl(const wchar_t *name, wchar_t **sddl)
{
    HWINSTA opened;
    unsigned long error;
    *sddl = NULL;
    if (station_sddl(GetProcessWindowStation(), sddl) == 0)
        return 0;
    *sddl = NULL;
    opened = OpenWindowStationW(name, FALSE, READ_CONTROL);
    if (opened == NULL)
        return GetLastError();
    error = station_sddl(opened, sddl);
    CloseWindowStation(opened);
    return error;
}

/* The value of this process's standard output handle, as another process
 * names it to copy it. */
unsigned long nova_test_stdout_value(void)
{
    return (unsigned long)(ULONG_PTR)GetStdHandle(STD_OUTPUT_HANDLE);
}

/* Copy the handle VALUE of the process PID into this one, which keeps the
 * copy until it ends, as a process holding what it copied from a build
 * does. */
unsigned long nova_test_hold_handle(unsigned long pid, unsigned long value)
{
    HANDLE source = OpenProcess(PROCESS_DUP_HANDLE, FALSE, pid);
    HANDLE copy = NULL;
    unsigned long error = 0;
    if (source == NULL)
        return GetLastError();
    if (!DuplicateHandle(source, (HANDLE)(ULONG_PTR)value, GetCurrentProcess(), &copy, 0, FALSE, DUPLICATE_SAME_ACCESS))
        error = GetLastError();
    CloseHandle(source);
    return error;
}

/* Whether this process is in a job: 1 when it is, 0 when it is not, and
 * -1 when it cannot be told. */
int nova_test_in_job(void)
{
    BOOL in_job = FALSE;
    if (!IsProcessInJob(GetCurrentProcess(), NULL, &in_job))
        return -1;
    return in_job ? 1 : 0;
}

/* The limit flags of the job this process is in, the innermost when jobs
 * nest, in *flags. */
unsigned long nova_test_job_limits(unsigned long *flags)
{
    JOBOBJECT_BASIC_LIMIT_INFORMATION limits;
    if (!QueryInformationJobObject(NULL, JobObjectBasicLimitInformation, &limits, sizeof limits, NULL))
        return GetLastError();
    *flags = limits.LimitFlags;
    return 0;
}

/* Whether this process has a console to write: CONOUT$ opens, which
 * libiberty asks of gcc's console before it lets gcc's subprograms share
 * it. */
unsigned long nova_test_console(void)
{
    HANDLE console = CreateFileW(L"CONOUT$", GENERIC_WRITE, FILE_SHARE_WRITE, NULL, OPEN_EXISTING, 0, NULL);
    if (console == INVALID_HANDLE_VALUE)
        return GetLastError();
    CloseHandle(console);
    return 0;
}

/* Commit BYTES of memory and release them. */
unsigned long nova_test_commit(unsigned long long bytes)
{
    void *block = VirtualAlloc(NULL, (SIZE_T)bytes, MEM_RESERVE | MEM_COMMIT, PAGE_READWRITE);
    if (block == NULL)
        return GetLastError();
    VirtualFree(block, 0, MEM_RELEASE);
    return 0;
}

/* Start COMMAND with CreateProcessW's FLAGS, inheriting no handle, so it
 * shares this process's console; *PID gets its ID and *PROCESS its handle,
 * for nova_test_wait. */
unsigned long nova_test_start(const wchar_t *command, unsigned long flags, unsigned long *pid, void **process)
{
    STARTUPINFOW startup;
    PROCESS_INFORMATION started;
    size_t length = wcslen(command) + 1;
    WCHAR *line = malloc(length * sizeof *line);
    unsigned long error = 0;
    *pid = 0;
    *process = NULL;
    if (line == NULL)
        return ERROR_NOT_ENOUGH_MEMORY;
    memcpy(line, command, length * sizeof *line);
    memset(&startup, 0, sizeof startup);
    startup.cb = sizeof startup;
    if (CreateProcessW(NULL, line, NULL, NULL, FALSE, flags, NULL, NULL, &startup, &started)) {
        CloseHandle(started.hThread);
        *pid = started.dwProcessId;
        *process = started.hProcess;
    } else {
        error = GetLastError();
    }
    free(line);
    return error;
}

/* Wait for PROCESS, from nova_test_start, to end, put its exit code in
 * *CODE and close it. */
unsigned long nova_test_wait(void *process, unsigned long *code)
{
    DWORD exit_code = 0;
    unsigned long error = 0;
    if (WaitForSingleObject(process, INFINITE) != WAIT_OBJECT_0 || !GetExitCodeProcess(process, &exit_code))
        error = GetLastError();
    *code = exit_code;
    CloseHandle(process);
    return error;
}

/* Raise CRASH_EXCEPTION_CODE with no handler left to take it: the test
 * suite's runtime installs a filter for unhandled exceptions, which this
 * takes out first, so the crash ends the process as a crash ends one with
 * none. */
void nova_test_crash(void)
{
    SetUnhandledExceptionFilter(NULL);
    RaiseException(CRASH_EXCEPTION_CODE, EXCEPTION_NONCONTINUABLE, 0, NULL);
}

/* Open PATH with ACCESS, a file or a directory, and close it. */
unsigned long nova_test_open(const wchar_t *path, unsigned long access)
{
    HANDLE file = CreateFileW(path, access, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                              OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS, NULL);
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    CloseHandle(file);
    return 0;
}

/* Create the file PATH, which must not exist. */
unsigned long nova_test_create(const wchar_t *path)
{
    HANDLE file = CreateFileW(path, GENERIC_WRITE, 0, NULL, CREATE_NEW, FILE_ATTRIBUTE_NORMAL, NULL);
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    CloseHandle(file);
    return 0;
}

unsigned long nova_test_delete(const wchar_t *path)
{
    return DeleteFileW(path) ? 0 : GetLastError();
}

/* List the first entry PATTERN, such as DIRECTORY\*, finds. */
unsigned long nova_test_list(const wchar_t *pattern)
{
    WIN32_FIND_DATAW found;
    HANDLE search = FindFirstFileW(pattern, &found);
    if (search == INVALID_HANDLE_VALUE)
        return GetLastError();
    FindClose(search);
    return 0;
}

/* Open the key PATH beneath HKEY_USERS to read it. */
unsigned long nova_test_open_key(const wchar_t *path)
{
    HKEY key;
    LSTATUS status = RegOpenKeyExW(HKEY_USERS, path, 0, KEY_READ, &key);
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    RegCloseKey(key);
    return 0;
}

/* The keys below are scratch keys of the COM limit checks, each beneath
 * HKEY_LOCAL_MACHINE in the 64-bit registry view the build accounts read the
 * limits in, so that a check meets a key where the product does. */

/* Say in *EXISTS whether the key PATH is there. */
unsigned long nova_test_key_exists(const wchar_t *path, int *exists)
{
    HKEY key = NULL;
    LONG status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, path, 0, KEY_QUERY_VALUE | KEY_WOW64_64KEY, &key);

    *exists = 0;
    if (status == ERROR_SUCCESS) {
        *exists = 1;
        RegCloseKey(key);
        return 0;
    }
    return status == ERROR_FILE_NOT_FOUND ? 0 : (unsigned long)status;
}

/* Make the key PATH.  It succeeds only where the call made PATH new: a key
 * that is there already (the root itself, where PATH is empty) is
 * ERROR_ALREADY_EXISTS and is left as it is, so that nova_test_key_delete is
 * only ever given a key this made.  Keys above PATH that are missing are made
 * as well and are not deleted, so the caller gives a key whose parent is
 * there. */
unsigned long nova_test_key_make(const wchar_t *path)
{
    HKEY key = NULL;
    DWORD disposition = 0;
    LONG status = RegCreateKeyExW(HKEY_LOCAL_MACHINE, path, 0, NULL, REG_OPTION_NON_VOLATILE,
                                  KEY_CREATE_SUB_KEY | KEY_WOW64_64KEY, NULL, &key, &disposition);

    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    RegCloseKey(key);
    return disposition == REG_CREATED_NEW_KEY ? 0 : ERROR_ALREADY_EXISTS;
}

/* Set the value NAME of the key PATH, which is there, to a text: a value
 * whose type is not binary. */
unsigned long nova_test_key_plant_text(const wchar_t *path, const wchar_t *name)
{
    static const wchar_t text[] = L"not a security descriptor";
    HKEY key = NULL;
    LONG status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, path, 0, KEY_SET_VALUE | KEY_WOW64_64KEY, &key);

    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    status = RegSetValueExW(key, name, 0, REG_SZ, (const BYTE *)text, (DWORD)sizeof text);
    RegCloseKey(key);
    return (unsigned long)status;
}

/* Delete the key PATH with every subkey and value under it, whatever it
 * holds, so a caller gives only a key nova_test_key_make made.  A key that is
 * not there is deleted already. */
unsigned long nova_test_key_delete(const wchar_t *path)
{
    HKEY key = NULL;
    LONG status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, path, 0,
                                DELETE | KEY_ENUMERATE_SUB_KEYS | KEY_QUERY_VALUE | KEY_SET_VALUE | KEY_WOW64_64KEY, &key);

    if (status == ERROR_FILE_NOT_FOUND)
        return 0;
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    /* Deleting the tree leaves the key itself, which is deleted next. */
    status = RegDeleteTreeW(key, NULL);
    RegCloseKey(key);
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    status = RegDeleteKeyExW(HKEY_LOCAL_MACHINE, path, KEY_WOW64_64KEY, 0);
    return status == ERROR_SUCCESS || status == ERROR_FILE_NOT_FOUND ? 0 : (unsigned long)status;
}

/* Open the process PID to read its memory. */
unsigned long nova_test_open_process(unsigned long pid)
{
    HANDLE process = OpenProcess(PROCESS_VM_READ, FALSE, pid);
    if (process == NULL)
        return GetLastError();
    CloseHandle(process);
    return 0;
}

/* Open the process PID for the access ACCESS. */
unsigned long nova_test_open_process_for(unsigned long pid, unsigned long access)
{
    HANDLE process = OpenProcess(access, FALSE, pid);
    if (process == NULL)
        return GetLastError();
    CloseHandle(process);
    return 0;
}

/* The ID of the process that started this one, in *PARENT. */
unsigned long nova_test_parent_pid(unsigned long *parent)
{
    PROCESSENTRY32W entry;
    DWORD own = GetCurrentProcessId();
    HANDLE snapshot = CreateToolhelp32Snapshot(TH32CS_SNAPPROCESS, 0);
    unsigned long error = ERROR_NOT_FOUND;
    *parent = 0;
    if (snapshot == INVALID_HANDLE_VALUE)
        return GetLastError();
    entry.dwSize = sizeof entry;
    if (!Process32FirstW(snapshot, &entry)) {
        error = GetLastError();
    } else {
        do {
            if (entry.th32ProcessID == own) {
                *parent = entry.th32ParentProcessID;
                error = 0;
                break;
            }
        } while (Process32NextW(snapshot, &entry));
    }
    CloseHandle(snapshot);
    return error;
}

/* Describe this process's token as one line of text in TEXT, CAPACITY
 * characters: its integrity level's last SID part as "integrity=N", then
 * the entries of its default DACL, each as the SID and the access mask,
 * as ";SID/MASK", in the order the list holds them. */
unsigned long nova_test_token_report(wchar_t *text, unsigned long capacity)
{
    HANDLE token = NULL;
    union token_label {
        TOKEN_MANDATORY_LABEL label;
        BYTE bytes[sizeof(TOKEN_MANDATORY_LABEL) + SECURITY_MAX_SID_SIZE];
    } label;
    BYTE *buffer = NULL;
    DWORD size = 0;
    DWORD parts;
    unsigned long error = 0;
    size_t used;
    int wrote;
    WORD i;
    ACL *acl;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (!GetTokenInformation(token, TokenIntegrityLevel, &label, sizeof label, &size)) {
        error = GetLastError();
        CloseHandle(token);
        return error;
    }
    parts = *GetSidSubAuthorityCount(label.label.Label.Sid);
    if (parts == 0) {
        CloseHandle(token);
        return ERROR_INVALID_SID;
    }
    wrote = swprintf(text, capacity, L"integrity=%lu", (unsigned long)*GetSidSubAuthority(label.label.Label.Sid, parts - 1));
    if (wrote < 0) {
        CloseHandle(token);
        return ERROR_INSUFFICIENT_BUFFER;
    }
    used = (size_t)wrote;
    GetTokenInformation(token, TokenDefaultDacl, NULL, 0, &size);
    buffer = malloc(size);
    if (buffer == NULL) {
        CloseHandle(token);
        return ERROR_NOT_ENOUGH_MEMORY;
    }
    if (!GetTokenInformation(token, TokenDefaultDacl, buffer, size, &size)) {
        error = GetLastError();
    } else if (((TOKEN_DEFAULT_DACL *)buffer)->DefaultDacl != NULL) {
        acl = ((TOKEN_DEFAULT_DACL *)buffer)->DefaultDacl;
        for (i = 0; i < acl->AceCount && error == 0; i++) {
            ACCESS_ALLOWED_ACE *ace = NULL;
            WCHAR *sid_text = NULL;
            if (!GetAce(acl, i, (void **)&ace)) {
                error = GetLastError();
            } else if (!ConvertSidToStringSidW((PSID)&ace->SidStart, &sid_text)) {
                error = GetLastError();
            } else {
                wrote = swprintf(text + used, capacity - used, L";%ls/%lu", sid_text, (unsigned long)ace->Mask);
                LocalFree(sid_text);
                if (wrote < 0)
                    error = ERROR_INSUFFICIENT_BUFFER;
                else
                    used += (size_t)wrote;
            }
        }
    }
    free(buffer);
    CloseHandle(token);
    return error;
}

/* Make a named pipe NAME (\\.\pipe\...) with the access list SDDL
 * describes, and give its server end in *PIPE, for nova_test_close_handle.
 * The pipe's label is the one a pipe made by this process is given. */
unsigned long nova_test_pipe_make(const wchar_t *name, const wchar_t *sddl, void **pipe)
{
    SECURITY_ATTRIBUTES attributes;
    HANDLE handle;
    *pipe = NULL;
    memset(&attributes, 0, sizeof attributes);
    attributes.nLength = sizeof attributes;
    if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &attributes.lpSecurityDescriptor, NULL))
        return GetLastError();
    handle = CreateNamedPipeW(name, PIPE_ACCESS_DUPLEX, PIPE_TYPE_BYTE | PIPE_WAIT, 1, 512, 512, 0, &attributes);
    LocalFree(attributes.lpSecurityDescriptor);
    if (handle == INVALID_HANDLE_VALUE)
        return GetLastError();
    *pipe = handle;
    return 0;
}

/* Start the command line COMMAND through the Secondary Logon service with
 * credentials that are used for the network only, which starts it as the
 * caller's own account and outside the caller's job: its process ID in
 * *PID, or the Win32 error that kept it from starting.  The process is not
 * waited for. */
unsigned long nova_test_secondary_logon(const wchar_t *command, unsigned long *pid)
{
    STARTUPINFOW startup;
    PROCESS_INFORMATION process;
    WCHAR line[MAX_PATH * 2];
    size_t length = wcslen(command);
    *pid = 0;
    if (length >= sizeof line / sizeof line[0])
        return ERROR_INSUFFICIENT_BUFFER;
    memcpy(line, command, (length + 1) * sizeof line[0]);
    memset(&startup, 0, sizeof startup);
    startup.cb = sizeof startup;
    if (!CreateProcessWithLogonW(L"nova-nix-network-only", L".", L"unused", LOGON_NETCREDENTIALS_ONLY, NULL, line, 0, NULL, NULL,
                                 &startup, &process))
        return GetLastError();
    *pid = process.dwProcessId;
    CloseHandle(process.hThread);
    CloseHandle(process.hProcess);
    return 0;
}

/* Connect to WMI's root\cimv2 namespace as the caller does, through COM
 * and nothing else: the HRESULT of the connection, 0 for S_OK.  The
 * locator is in this process, and ConnectServer asks the WMI service, which
 * COM activates and calls as the machine's launch and access limits allow
 * the caller.  The connection is dropped, and COM left, on every path. */
uint32_t nova_test_wbem_connect(void)
{
    HRESULT result = CoInitializeEx(NULL, COINIT_MULTITHREADED);
    IWbemLocator *locator = NULL;
    if (FAILED(result))
        return (uint32_t)result;
    result = CoCreateInstance(&wbem_locator_class, NULL, CLSCTX_INPROC_SERVER, &wbem_locator_interface, (void **)&locator);
    if (SUCCEEDED(result)) {
        BSTR path = SysAllocString(WBEM_NAMESPACE);
        if (path == NULL) {
            result = E_OUTOFMEMORY;
        } else {
            IWbemServices *services = NULL;
            result = locator->lpVtbl->ConnectServer(locator, path, NULL, NULL, NULL, 0, NULL, NULL, &services);
            if (SUCCEEDED(result))
                services->lpVtbl->Release(services);
            SysFreeString(path);
        }
        locator->lpVtbl->Release(locator);
    }
    CoUninitialize();
    return (uint32_t)result;
}

/* Make the local group NAME, which the build accounts are made members
 * of; one already there is a failure, ERROR_ALIAS_EXISTS, so a machine's
 * own group is never taken for the tests'. */
unsigned long nova_test_group_make(const wchar_t *name)
{
    LOCALGROUP_INFO_0 group;
    DWORD bad_field = 0;
    group.lgrpi0_name = (LPWSTR)name;
    return NetLocalGroupAdd(NULL, 0, (LPBYTE)&group, &bad_field);
}

/* Make the local account MEMBER a member of the local group GROUP, before
 * it is logged on, so its token holds the group. */
unsigned long nova_test_group_add(const wchar_t *group, const wchar_t *member)
{
    LOCALGROUP_MEMBERS_INFO_3 entry;
    entry.lgrmi3_domainandname = (LPWSTR)member;
    return NetLocalGroupAddMembers(NULL, group, 3, (LPBYTE)&entry, 1);
}

/* Remove the local group NAME; one already gone is no failure. */
unsigned long nova_test_group_remove(const wchar_t *name)
{
    NET_API_STATUS status = NetLocalGroupDel(NULL, name);
    return status == NERR_Success || status == NERR_GroupNotFound || status == ERROR_NO_SUCH_ALIAS ? 0 : status;
}

/* The SID of the account NAME, in the string form ConvertSidToStringSidW
 * writes, to *SID for LocalFree. */
unsigned long nova_test_account_sid(const wchar_t *name, wchar_t **sid)
{
    BYTE sid_bytes[SECURITY_MAX_SID_SIZE];
    unsigned long error = account_sid(name, sid_bytes);
    *sid = NULL;
    if (error != 0)
        return error;
    if (!ConvertSidToStringSidW(sid_bytes, sid)) {
        *sid = NULL;
        return GetLastError();
    }
    return 0;
}

/* Make the directory PATH with no security descriptor of its own, as a
 * builder makes one: it takes what its parent passes down, or the
 * token's default DACL where the parent passes nothing down. */
unsigned long nova_test_mkdir(const wchar_t *path)
{
    return CreateDirectoryW(path, NULL) ? 0 : GetLastError();
}

/* Give PATH a protected DACL granting this process's user alone full
 * control, passed down, as a build would to keep its output from the
 * service. */
unsigned long nova_test_lock(const wchar_t *path)
{
    union {
        TOKEN_USER user;
        BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
    } buffer;
    union {
        ACL acl;
        BYTE bytes[sizeof(ACL) + sizeof(ACCESS_ALLOWED_ACE) + SECURITY_MAX_SID_SIZE];
    } list;
    HANDLE token;
    DWORD size;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (!GetTokenInformation(token, TokenUser, &buffer, sizeof buffer, &size)) {
        DWORD error = GetLastError();
        CloseHandle(token);
        return error;
    }
    CloseHandle(token);
    if (!InitializeAcl(&list.acl, sizeof list, ACL_REVISION))
        return GetLastError();
    if (!AddAccessAllowedAceEx(&list.acl, ACL_REVISION, OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, FILE_ALL_ACCESS,
                               buffer.user.User.Sid))
        return GetLastError();
    return SetNamedSecurityInfoW((LPWSTR)path, SE_FILE_OBJECT, DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION,
                                 NULL, NULL, &list.acl, NULL);
}

/* Give PATH a protected DACL granting full control, passed down, to this
 * process's user, to the account whose SID is the string SERVICE and to
 * the one whose SID is the string OTHER: as a build would to let another
 * account change what it made, the service left able to read the DACL. */
unsigned long nova_test_open_to(const wchar_t *path, const wchar_t *service, const wchar_t *other)
{
    union {
        TOKEN_USER user;
        BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
    } buffer;
    union {
        ACL acl;
        BYTE bytes[sizeof(ACL) + 3 * (sizeof(ACCESS_ALLOWED_ACE) + SECURITY_MAX_SID_SIZE)];
    } list;
    PSID service_sid = NULL;
    PSID other_sid = NULL;
    HANDLE token;
    DWORD size;
    unsigned long error = 0;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (!GetTokenInformation(token, TokenUser, &buffer, sizeof buffer, &size)) {
        error = GetLastError();
        CloseHandle(token);
        return error;
    }
    CloseHandle(token);
    if (!ConvertStringSidToSidW(service, &service_sid))
        return GetLastError();
    if (!ConvertStringSidToSidW(other, &other_sid)) {
        error = GetLastError();
        LocalFree(service_sid);
        return error;
    }
    if (!InitializeAcl(&list.acl, sizeof list, ACL_REVISION)
        || !AddAccessAllowedAceEx(&list.acl, ACL_REVISION, OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, FILE_ALL_ACCESS,
                                  buffer.user.User.Sid)
        || !AddAccessAllowedAceEx(&list.acl, ACL_REVISION, OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, FILE_ALL_ACCESS,
                                  service_sid)
        || !AddAccessAllowedAceEx(&list.acl, ACL_REVISION, OBJECT_INHERIT_ACE | CONTAINER_INHERIT_ACE, FILE_ALL_ACCESS,
                                  other_sid))
        error = GetLastError();
    if (error == 0)
        error = SetNamedSecurityInfoW((LPWSTR)path, SE_FILE_OBJECT,
                                      DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION, NULL, NULL, &list.acl,
                                      NULL);
    LocalFree(service_sid);
    LocalFree(other_sid);
    return error;
}

/* Restrict this process's own access list so that the account whose SID is
 * the string SERVICE has only the rights SERVICE_RIGHTS in it, none at all
 * where they are 0, as a build that has set its own process's DACL to keep
 * the service from ending it, or from opening it, would: this process's
 * user keeps every right. */
unsigned long nova_test_restrict_process(const wchar_t *service, unsigned long service_rights)
{
    union {
        TOKEN_USER user;
        BYTE bytes[sizeof(TOKEN_USER) + SECURITY_MAX_SID_SIZE];
    } buffer;
    union {
        ACL acl;
        BYTE bytes[sizeof(ACL) + 2 * (sizeof(ACCESS_ALLOWED_ACE) + SECURITY_MAX_SID_SIZE)];
    } list;
    PSID service_sid = NULL;
    HANDLE token;
    DWORD size;
    unsigned long error = 0;
    if (!OpenProcessToken(GetCurrentProcess(), TOKEN_QUERY, &token))
        return GetLastError();
    if (!GetTokenInformation(token, TokenUser, &buffer, sizeof buffer, &size)) {
        error = GetLastError();
        CloseHandle(token);
        return error;
    }
    CloseHandle(token);
    if (!ConvertStringSidToSidW(service, &service_sid))
        return GetLastError();
    if (!InitializeAcl(&list.acl, sizeof list, ACL_REVISION)
        || !AddAccessAllowedAce(&list.acl, ACL_REVISION, PROCESS_ALL_ACCESS, buffer.user.User.Sid)
        || (service_rights != 0 && !AddAccessAllowedAce(&list.acl, ACL_REVISION, service_rights, service_sid)))
        error = GetLastError();
    if (error == 0)
        error = SetSecurityInfo(GetCurrentProcess(), SE_KERNEL_OBJECT,
                                DACL_SECURITY_INFORMATION | PROTECTED_DACL_SECURITY_INFORMATION, NULL, NULL, &list.acl,
                                NULL);
    LocalFree(service_sid);
    return error;
}

/* The key, beneath HKEY_LOCAL_MACHINE, that holds the COM limits. */
#define OLE_KEY_PATH L"SOFTWARE\\Microsoft\\Ole"

/* The control flags of a key's access list that nova_test_ole_grant and
 * nova_test_ole_restore keep: that it is protected from inheritance, and
 * that automatic inheritance made it. */
#define OLE_KEPT_CONTROL (SE_DACL_PROTECTED | SE_DACL_AUTO_INHERITED)

/* Write LIST as the access list of KEY, with the control flags of CONTROL
 * that OLE_KEPT_CONTROL names.  A write marks the list as made by automatic
 * inheritance only where it asks for automatic inheritance too, so a list
 * that was marked is written with SE_DACL_AUTO_INHERIT_REQ as well.  The
 * error, or 0. */
static unsigned long write_key_list(HKEY key, PACL list, SECURITY_DESCRIPTOR_CONTROL control)
{
    SECURITY_DESCRIPTOR written;
    SECURITY_DESCRIPTOR_CONTROL kept = control & OLE_KEPT_CONTROL;
    SECURITY_DESCRIPTOR_CONTROL asked = (kept & SE_DACL_AUTO_INHERITED) ? SE_DACL_AUTO_INHERIT_REQ : 0;
    LONG status;

    if (!InitializeSecurityDescriptor(&written, SECURITY_DESCRIPTOR_REVISION)
        || !SetSecurityDescriptorDacl(&written, TRUE, list, FALSE)
        || !SetSecurityDescriptorControl(&written, OLE_KEPT_CONTROL | SE_DACL_AUTO_INHERIT_REQ,
                                         (SECURITY_DESCRIPTOR_CONTROL)(kept | asked)))
        return GetLastError();
    status = RegSetKeySecurity(key, DACL_SECURITY_INFORMATION, &written);
    return status == ERROR_SUCCESS ? 0 : (unsigned long)status;
}

/* Give the account whose SID is the string SID the right to set values in
 * the key that holds the machine's COM limits, as the test service needs to
 * add and remove the entry that denies the build accounts' group.  *SAVED
 * gets the key's access list as it was, which nova_test_ole_restore puts
 * back, entry for entry, and frees.  The key's own entries and the control
 * flags OLE_KEPT_CONTROL names are kept. */
unsigned long nova_test_ole_grant(const wchar_t *sid_text, void **saved)
{
    HKEY key = NULL;
    DWORD length = 0;
    SECURITY_DESCRIPTOR *original = NULL;
    SECURITY_DESCRIPTOR_CONTROL control = 0;
    DWORD revision = 0;
    PACL current = NULL;
    PACL wider = NULL;
    PSID grantee = NULL;
    BOOL present = FALSE;
    BOOL defaulted = FALSE;
    EXPLICIT_ACCESSW access;
    LONG status;
    unsigned long error = 0;

    *saved = NULL;
    status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, OLE_KEY_PATH, 0, READ_CONTROL | WRITE_DAC, &key);
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    status = RegGetKeySecurity(key, DACL_SECURITY_INFORMATION, NULL, &length);
    if (status != ERROR_INSUFFICIENT_BUFFER) {
        error = status == ERROR_SUCCESS ? ERROR_INVALID_DATA : (unsigned long)status;
        goto done;
    }
    original = malloc(length);
    if (original == NULL) {
        error = ERROR_NOT_ENOUGH_MEMORY;
        goto done;
    }
    status = RegGetKeySecurity(key, DACL_SECURITY_INFORMATION, original, &length);
    if (status != ERROR_SUCCESS) {
        error = (unsigned long)status;
        goto done;
    }
    if (!GetSecurityDescriptorDacl(original, &present, &current, &defaulted)
        || !GetSecurityDescriptorControl(original, &control, &revision) || !ConvertStringSidToSidW(sid_text, &grantee)) {
        error = GetLastError();
        goto done;
    }
    if (!present || current == NULL) {
        error = ERROR_INVALID_DATA;
        goto done;
    }
    memset(&access, 0, sizeof access);
    access.grfAccessPermissions = KEY_SET_VALUE;
    access.grfAccessMode = GRANT_ACCESS;
    access.grfInheritance = NO_INHERITANCE;
    access.Trustee.TrusteeForm = TRUSTEE_IS_SID;
    access.Trustee.TrusteeType = TRUSTEE_IS_UNKNOWN;
    access.Trustee.ptstrName = (LPWSTR)grantee;
    error = SetEntriesInAclW(1, &access, current, &wider);
    if (error != ERROR_SUCCESS)
        goto done;
    error = write_key_list(key, wider, control);
    if (error != 0)
        goto done;
    *saved = original;
    original = NULL;
done:
    free(original);
    if (wider != NULL)
        LocalFree(wider);
    if (grantee != NULL)
        LocalFree(grantee);
    RegCloseKey(key);
    return error;
}

/* The index of the first entry at which two access lists differ, or -1 where
 * they hold the same entries in the same order, each byte for byte, and are
 * of one revision.  A list that is longer than the other differs at the
 * index of its first entry past the other's. */
static long first_acl_difference(PACL first, PACL second)
{
    WORD i;

    if (first == NULL || second == NULL)
        return first == second ? -1 : 0;
    if (first->AclRevision != second->AclRevision)
        return 0;
    for (i = 0; i < first->AceCount && i < second->AceCount; i++) {
        void *one = NULL;
        void *two = NULL;
        WORD size;

        if (!GetAce(first, i, &one) || !GetAce(second, i, &two))
            return i;
        size = ((ACE_HEADER *)one)->AceSize;
        if (size != ((ACE_HEADER *)two)->AceSize || memcmp(one, two, size) != 0)
            return i;
    }
    return first->AceCount == second->AceCount ? -1 : (long)i;
}

/* Put back the access list nova_test_ole_grant saved, and free it, then read
 * the key's access list again: ERROR_INVALID_DATA where its entries are not
 * the saved ones, byte for byte, or the flags OLE_KEPT_CONTROL names are
 * not the saved list's.  DETAIL, which holds DETAIL_CHARS characters, says
 * what the two reads were: their control flags, the number of entries in
 * each and the first entry that differs. */
unsigned long nova_test_ole_restore(void *saved, wchar_t *detail, unsigned long detail_chars)
{
    SECURITY_DESCRIPTOR *original = saved;
    SECURITY_DESCRIPTOR *now = NULL;
    SECURITY_DESCRIPTOR_CONTROL control_original = 0;
    SECURITY_DESCRIPTOR_CONTROL control_now = 0;
    PACL list_original = NULL;
    PACL list_now = NULL;
    BOOL present = FALSE;
    BOOL defaulted = FALSE;
    DWORD revision = 0;
    HKEY key = NULL;
    DWORD length = 0;
    LONG status;
    long difference;
    unsigned long error = 0;

    if (detail_chars > 0)
        detail[0] = L'\0';
    status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, OLE_KEY_PATH, 0, READ_CONTROL | WRITE_DAC, &key);
    if (status != ERROR_SUCCESS) {
        free(original);
        return (unsigned long)status;
    }
    if (!GetSecurityDescriptorControl(original, &control_original, &revision)
        || !GetSecurityDescriptorDacl(original, &present, &list_original, &defaulted))
        error = GetLastError();
    if (error == 0)
        error = write_key_list(key, list_original, control_original);
    if (error == 0) {
        status = RegGetKeySecurity(key, DACL_SECURITY_INFORMATION, NULL, &length);
        if (status != ERROR_INSUFFICIENT_BUFFER)
            error = status == ERROR_SUCCESS ? ERROR_INVALID_DATA : (unsigned long)status;
    }
    if (error == 0) {
        now = malloc(length);
        if (now == NULL)
            error = ERROR_NOT_ENOUGH_MEMORY;
    }
    if (error == 0) {
        status = RegGetKeySecurity(key, DACL_SECURITY_INFORMATION, now, &length);
        if (status != ERROR_SUCCESS)
            error = (unsigned long)status;
    }
    if (error == 0
        && (!GetSecurityDescriptorControl(now, &control_now, &revision)
            || !GetSecurityDescriptorDacl(now, &present, &list_now, &defaulted)))
        error = GetLastError();
    if (error == 0) {
        difference = first_acl_difference(list_original, list_now);
        if (difference >= 0 || (control_original & OLE_KEPT_CONTROL) != (control_now & OLE_KEPT_CONTROL))
            error = ERROR_INVALID_DATA;
        if (detail_chars > 0)
            swprintf(detail, detail_chars, L"control flags 0x%lx before and 0x%lx after, %u entries before and %u after, first difference at entry %ld",
                     (unsigned long)control_original, (unsigned long)control_now,
                     list_original == NULL ? 0U : (unsigned)list_original->AceCount,
                     list_now == NULL ? 0U : (unsigned)list_now->AceCount, difference);
    }
    free(now);
    free(original);
    RegCloseKey(key);
    return error;
}

/* Write the value NAME of the COM limits' key as the binary form of the
 * security descriptor the SDDL text gives, where the key holds no value of
 * that name, and say with *PLANTED whether it did. */
unsigned long nova_test_ole_plant(const wchar_t *name, const wchar_t *sddl, int *planted)
{
    HKEY key = NULL;
    PSECURITY_DESCRIPTOR descriptor = NULL;
    ULONG length = 0;
    LONG status;
    unsigned long error = 0;

    *planted = 0;
    status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, OLE_KEY_PATH, 0, KEY_QUERY_VALUE | KEY_SET_VALUE, &key);
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    status = RegQueryValueExW(key, name, NULL, NULL, NULL, NULL);
    if (status == ERROR_FILE_NOT_FOUND) {
        if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(sddl, SDDL_REVISION_1, &descriptor, &length))
            error = GetLastError();
        else {
            status = RegSetValueExW(key, name, 0, REG_BINARY, (const BYTE *)descriptor, length);
            if (status == ERROR_SUCCESS)
                *planted = 1;
            else
                error = (unsigned long)status;
            LocalFree(descriptor);
        }
    } else if (status != ERROR_SUCCESS)
        error = (unsigned long)status;
    RegCloseKey(key);
    return error;
}

/* Delete the value NAME of the COM limits' key; one already gone is no
 * failure. */
unsigned long nova_test_ole_unplant(const wchar_t *name)
{
    HKEY key = NULL;
    LONG status = RegOpenKeyExW(HKEY_LOCAL_MACHINE, OLE_KEY_PATH, 0, KEY_SET_VALUE, &key);
    if (status != ERROR_SUCCESS)
        return (unsigned long)status;
    status = RegDeleteValueW(key, name);
    RegCloseKey(key);
    return status == ERROR_SUCCESS || status == ERROR_FILE_NOT_FOUND ? 0 : (unsigned long)status;
}

/* Log the account NAME on as a batch logon and leave its token as the
 * logon made it: at the Medium integrity level a standard account's token
 * has, which a slot's token, lowered, does not.  The token in *TOKEN, for
 * the caller to close. */
unsigned long nova_test_logon_medium(const wchar_t *name, const wchar_t *password, void **token)
{
    HANDLE logon = NULL;
    *token = NULL;
    if (!LogonUserW(name, L".", password, LOGON32_LOGON_BATCH, LOGON32_PROVIDER_DEFAULT, &logon))
        return GetLastError();
    *token = logon;
    return 0;
}

/* While impersonating the account the token TOKEN belongs to, log on with
 * credentials that are used for the network only, naming the account NAME:
 * no password is checked, and the logon session it makes belongs to the
 * account impersonated, which the logon takes as its identity, not to the
 * one named.  The new token in *MADE, which the caller closes, and its
 * session's identifier in *SESSION, as nn_slot_logon answers one. */
unsigned long nova_test_new_credentials(void *token, const wchar_t *name, void **made, uint64_t *session)
{
    HANDLE logon = NULL;
    TOKEN_STATISTICS statistics;
    DWORD size = 0;
    unsigned long error = 0;

    *made = NULL;
    *session = 0;
    if (!ImpersonateLoggedOnUser(token))
        return GetLastError();
    if (!LogonUserW(name, L".", L"unused", LOGON32_LOGON_NEW_CREDENTIALS, LOGON32_PROVIDER_WINNT50, &logon))
        error = GetLastError();
    if (!RevertToSelf()) {
        unsigned long reverting = GetLastError();
        if (logon != NULL)
            CloseHandle(logon);
        return reverting;
    }
    if (error != 0)
        return error;
    if (!GetTokenInformation(logon, TokenStatistics, &statistics, sizeof statistics, &size)) {
        error = GetLastError();
        CloseHandle(logon);
        return error;
    }
    *session = ((uint64_t)(uint32_t)statistics.AuthenticationId.HighPart << 32) | statistics.AuthenticationId.LowPart;
    *made = logon;
    return 0;
}

/* Request a read-write-handle oplock on the file at PATH and keep it,
 * acknowledging no break, until nova_test_oplock_release.  *HELD gets what
 * to release.  Answers 0 where the oplock was granted, which the request
 * pending says, ERROR_OPLOCK_NOT_GRANTED where it was not after the
 * attempts, or the error of the call that failed. */
unsigned long nova_test_oplock_request(const wchar_t *path, void **held)
{
    struct held_oplock *oplock = calloc(1, sizeof *oplock);
    struct oplock_input input;
    unsigned long error = ERROR_OPLOCK_NOT_GRANTED;
    int attempt;

    *held = NULL;
    if (oplock == NULL)
        return ERROR_NOT_ENOUGH_MEMORY;
    oplock->file = INVALID_HANDLE_VALUE;
    oplock->overlapped.hEvent = CreateEventW(NULL, TRUE, FALSE, NULL);
    if (oplock->overlapped.hEvent == NULL) {
        error = GetLastError();
        free(oplock);
        return error;
    }
    memset(&input, 0, sizeof input);
    input.version = NOVA_OPLOCK_STRUCTURE_VERSION;
    input.length = sizeof input;
    input.level = NOVA_OPLOCK_READ_WRITE_HANDLE;
    input.flags = NOVA_OPLOCK_REQUEST;
    for (attempt = 0; attempt < SHARING_RETRY_ATTEMPTS; attempt++) {
        oplock->file = CreateFileW(path, GENERIC_READ, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                                   OPEN_EXISTING, FILE_FLAG_OVERLAPPED, NULL);
        if (oplock->file == INVALID_HANDLE_VALUE) {
            error = GetLastError();
            break;
        }
        if (!DeviceIoControl(oplock->file, NOVA_FSCTL_REQUEST_OPLOCK, &input, sizeof input, &oplock->output,
                             sizeof oplock->output, NULL, &oplock->overlapped)
            && GetLastError() == ERROR_IO_PENDING) {
            *held = oplock;
            return 0;
        }
        error = GetLastError();
        CloseHandle(oplock->file);
        oplock->file = INVALID_HANDLE_VALUE;
        if (error != ERROR_OPLOCK_NOT_GRANTED)
            break;
        Sleep(SHARING_RETRY_MILLISECONDS);
    }
    CloseHandle(oplock->overlapped.hEvent);
    free(oplock);
    return error == 0 ? ERROR_OPLOCK_NOT_GRANTED : error;
}

/* The status nn_winfs.c answers for a call it cancelled, and the seconds it
 * gives each call before it does: what the Haskell side checks its own
 * values against. */
unsigned long nova_test_held_limits(unsigned long *status, unsigned long *seconds)
{
    *status = NN_NODE_HELD;
    *seconds = NN_HELD_NODE_WAIT_SECONDS;
    return 0;
}

/* End an oplock nova_test_oplock_request granted: cancel its request, wait
 * for it to complete, then close its file, which acknowledges a break. */
void nova_test_oplock_release(void *held)
{
    struct held_oplock *oplock = held;
    DWORD ignored;

    if (oplock == NULL)
        return;
    CancelIoEx(oplock->file, &oplock->overlapped);
    GetOverlappedResult(oplock->file, &oplock->overlapped, &ignored, TRUE);
    CloseHandle(oplock->file);
    CloseHandle(oplock->overlapped.hEvent);
    free(oplock);
}

/* Whether the oplock nova_test_oplock_request granted has broken or ended,
 * which its request completing says.  Answers 0 while it holds, and 1 once
 * the request has completed, with *STATUS the status it completed with and,
 * as the system filled them in for a break, the level the oplock had in
 * *ORIGINAL, the level it was broken to in *GRANTED and the flags in
 * *FLAGS. */
int nova_test_oplock_broken(void *held, unsigned long *status, unsigned long *original, unsigned long *granted,
                            unsigned long *flags)
{
    struct held_oplock *oplock = held;

    *status = 0;
    *original = 0;
    *granted = 0;
    *flags = 0;
    if (oplock == NULL || !HasOverlappedIoCompleted(&oplock->overlapped))
        return 0;
    *status = (unsigned long)oplock->overlapped.Internal;
    *original = oplock->output.original;
    *granted = oplock->output.granted;
    *flags = oplock->output.flags;
    return 1;
}

/* Open the process PID to query it, which keeps its ID from naming another
 * process until the handle is closed, for nova_test_process_exit_code.  The
 * right is the one a process's access list can grant a service that may
 * not end or wait on it. */
unsigned long nova_test_process_open(unsigned long pid, void **process)
{
    HANDLE opened = OpenProcess(PROCESS_QUERY_LIMITED_INFORMATION, FALSE, pid);

    *process = NULL;
    if (opened == NULL)
        return GetLastError();
    *process = opened;
    return 0;
}

/* The exit code of the process nova_test_process_open opened, which is
 * STILL_ACTIVE while it runs. */
unsigned long nova_test_process_exit_code(void *process, unsigned long *code)
{
    DWORD exit_code = 0;

    *code = 0;
    if (!GetExitCodeProcess(process, &exit_code))
        return GetLastError();
    *code = exit_code;
    return 0;
}

/* Make a hard link at LINK to the file TARGET names.  A caller at the Low
 * integrity level needs the right to write the file's attributes, which
 * takes a grant in the file's access list and the Low label. */
unsigned long nova_test_hard_link(const wchar_t *link, const wchar_t *target)
{
    return CreateHardLinkW(link, target, NULL) ? 0 : GetLastError();
}

/* What the system says of the file at PATH, read through a handle opened for
 * its attributes alone: how many names it has (*LINKS), its index on its
 * volume, which every name of one file shares (*INDEX), and the name of the
 * volume's file system, written to FILE_SYSTEM, which holds
 * FILE_SYSTEM_CHARS characters.  Answers 0 or the Win32 error of the step
 * that failed. */
unsigned long nova_test_file_facts(const wchar_t *path, unsigned long *links, unsigned long long *index,
                                   wchar_t *file_system, unsigned long file_system_chars)
{
    BY_HANDLE_FILE_INFORMATION information;
    wchar_t volume[MAX_PATH + 1];
    HANDLE file;
    unsigned long error = 0;

    *links = 0;
    *index = 0;
    if (file_system_chars > 0)
        file_system[0] = L'\0';
    file = CreateFileW(path, FILE_READ_ATTRIBUTES, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                       OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    if (!GetFileInformationByHandle(file, &information))
        error = GetLastError();
    CloseHandle(file);
    if (error != 0)
        return error;
    *links = information.nNumberOfLinks;
    *index = ((unsigned long long)information.nFileIndexHigh << 32) | information.nFileIndexLow;
    if (!GetVolumePathNameW(path, volume, MAX_PATH + 1))
        return GetLastError();
    if (!GetVolumeInformationW(volume, NULL, 0, NULL, NULL, NULL, file_system, file_system_chars))
        return GetLastError();
    return 0;
}

/* FSCTL_SET_REPARSE_POINT (winioctl.h), the tag of a junction's reparse
 * data and the layout of that data as ntifs.h gives it: the tag, the length
 * of what follows the first eight bytes, then the offset and the length of
 * the two names a junction holds, each in bytes into the buffer that
 * follows these fields, the name the system follows (the target's NT path)
 * and the name shown; each name is ended by a NUL character, which its
 * length leaves out.  The values are fixed ABI. */
#define NOVA_FSCTL_SET_REPARSE_POINT 0x000900A4UL
#define NOVA_REPARSE_TAG_MOUNT_POINT 0xA0000003UL
#define NOVA_REPARSE_PREFIX_BYTES 8
#define NOVA_MOUNT_POINT_HEADER_BYTES 16
#define NOVA_REPARSE_BUFFER_BYTES 16384
#define NOVA_NT_PATH_PREFIX L"\\??\\"
#define NOVA_NT_PATH_PREFIX_CHARS 4
#define NOVA_JUNCTION_PATH_CHARS 1024

struct mount_point_header {
    ULONG tag;
    USHORT data_length;
    USHORT reserved;
    USHORT substitute_offset;
    USHORT substitute_length;
    USHORT print_offset;
    USHORT print_length;
};

/* The header is the bytes the layout above gives it. */
typedef char mount_point_header_is_sixteen_bytes[sizeof(struct mount_point_header) == NOVA_MOUNT_POINT_HEADER_BYTES ? 1 : -1];

union mount_point_data {
    struct mount_point_header header;
    BYTE bytes[NOVA_REPARSE_BUFFER_BYTES];
};

/* Make a junction at LINK to the directory TARGET names, as mklink /J does
 * and as a build may: the directory is made, which takes the right to add
 * to the one it is in, and given the reparse data, which takes no privilege.
 * A caller at the Low integrity level also needs the right to write the
 * target directory, which the system checks as it sets the data, so it can
 * point a junction only at a directory it may write.  Answers 0 or the
 * Win32 error of the step that failed, and leaves no directory behind where
 * it failed. */
unsigned long nova_test_junction(const wchar_t *link, const wchar_t *target)
{
    union mount_point_data data;
    WCHAR full[NOVA_JUNCTION_PATH_CHARS];
    DWORD length = GetFullPathNameW(target, NOVA_JUNCTION_PATH_CHARS, full, NULL);
    size_t substitute_bytes;
    size_t print_bytes;
    size_t data_length;
    HANDLE directory;
    DWORD returned = 0;
    unsigned long error = 0;

    if (length == 0)
        return GetLastError();
    if (length >= NOVA_JUNCTION_PATH_CHARS)
        return ERROR_FILENAME_EXCED_RANGE;
    substitute_bytes = ((size_t)NOVA_NT_PATH_PREFIX_CHARS + length) * sizeof(WCHAR);
    print_bytes = (size_t)length * sizeof(WCHAR);
    data_length = (NOVA_MOUNT_POINT_HEADER_BYTES - NOVA_REPARSE_PREFIX_BYTES) + substitute_bytes + sizeof(WCHAR)
                  + print_bytes + sizeof(WCHAR);
    memset(&data, 0, sizeof data);
    data.header.tag = NOVA_REPARSE_TAG_MOUNT_POINT;
    data.header.data_length = (USHORT)data_length;
    data.header.substitute_offset = 0;
    data.header.substitute_length = (USHORT)substitute_bytes;
    data.header.print_offset = (USHORT)(substitute_bytes + sizeof(WCHAR));
    data.header.print_length = (USHORT)print_bytes;
    memcpy(data.bytes + NOVA_MOUNT_POINT_HEADER_BYTES, NOVA_NT_PATH_PREFIX,
           NOVA_NT_PATH_PREFIX_CHARS * sizeof(WCHAR));
    memcpy(data.bytes + NOVA_MOUNT_POINT_HEADER_BYTES + NOVA_NT_PATH_PREFIX_CHARS * sizeof(WCHAR), full, print_bytes);
    memcpy(data.bytes + NOVA_MOUNT_POINT_HEADER_BYTES + data.header.print_offset, full, print_bytes);
    if (!CreateDirectoryW(link, NULL))
        return GetLastError();
    directory = CreateFileW(link, GENERIC_WRITE, 0, NULL, OPEN_EXISTING,
                            FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    if (directory == INVALID_HANDLE_VALUE) {
        error = GetLastError();
        RemoveDirectoryW(link);
        return error;
    }
    if (!DeviceIoControl(directory, NOVA_FSCTL_SET_REPARSE_POINT, data.bytes,
                         (DWORD)(NOVA_REPARSE_PREFIX_BYTES + data_length), NULL, 0, &returned, NULL))
        error = GetLastError();
    CloseHandle(directory);
    if (error != 0)
        RemoveDirectoryW(link);
    return error;
}

/* The tag of the reparse point the node at PATH is, as the system lists it
 * without following it, into *TAG, and 0 for a node that is none. */
unsigned long nova_test_reparse_tag(const wchar_t *path, unsigned long *tag)
{
    WIN32_FIND_DATAW found;
    HANDLE listing = FindFirstFileW(path, &found);

    *tag = 0;
    if (listing == INVALID_HANDLE_VALUE)
        return GetLastError();
    FindClose(listing);
    if ((found.dwFileAttributes & FILE_ATTRIBUTE_REPARSE_POINT) != 0)
        *tag = found.dwReserved0;
    return 0;
}

/* The attributes the system lists for the node at PATH without following
 * it, into *ATTRIBUTES. */
unsigned long nova_test_node_attributes(const wchar_t *path, unsigned long *attributes)
{
    WIN32_FIND_DATAW found;
    HANDLE listing = FindFirstFileW(path, &found);

    *attributes = 0;
    if (listing == INVALID_HANDLE_VALUE)
        return GetLastError();
    FindClose(listing);
    *attributes = found.dwFileAttributes;
    return 0;
}

/* Delete the node at PATH, a file or a directory, which nn_node_open_access
 * opens for ACCESS, by nn_node_delete_plain. */
static unsigned long delete_plain_once(const wchar_t *path, unsigned long access)
{
    void *node = NULL;
    const char *failed = NULL;
    unsigned long error = nn_node_open_access(path, access, &node, &failed);

    if (error != 0)
        return error;
    error = nn_node_delete_plain(node, &failed);
    CloseHandle(node);
    return error;
}

/* Delete the node at PATH as delete_plain_once does, again where a scanner
 * that holds the file leaves it open for another. */
unsigned long nova_test_node_delete_plain(const wchar_t *path, unsigned long access)
{
    unsigned long error = ERROR_SHARING_VIOLATION;
    int attempt;

    for (attempt = 0; attempt < SHARING_RETRY_ATTEMPTS && error == ERROR_SHARING_VIOLATION; attempt++) {
        if (attempt > 0)
            Sleep(SHARING_RETRY_MILLISECONDS);
        error = delete_plain_once(path, access);
    }
    return error;
}

/* Rename the file at PATH, opened for DELETE, to NAME in the directory at
 * DIRECTORY, opened to add a file, by nn_node_rename_plain. */
static unsigned long rename_plain_once(const wchar_t *path, const wchar_t *directory, const wchar_t *name)
{
    void *node = NULL;
    void *parent = NULL;
    const char *failed = NULL;
    unsigned long error = nn_node_open_access(path, DELETE | SYNCHRONIZE, &node, &failed);

    if (error != 0)
        return error;
    error = nn_node_open_access(directory, FILE_ADD_FILE | SYNCHRONIZE, &parent, &failed);
    if (error == 0) {
        error = nn_node_rename_plain(node, parent, name, &failed);
        CloseHandle(parent);
    }
    CloseHandle(node);
    return error;
}

/* Rename the file as rename_plain_once does, again where a scanner that
 * holds the file, or the one it replaces, leaves it open for another. */
unsigned long nova_test_node_rename_plain(const wchar_t *path, const wchar_t *directory, const wchar_t *name)
{
    unsigned long error = ERROR_SHARING_VIOLATION;
    int attempt;

    for (attempt = 0; attempt < SHARING_RETRY_ATTEMPTS && error == ERROR_SHARING_VIOLATION; attempt++) {
        if (attempt > 0)
            Sleep(SHARING_RETRY_MILLISECONDS);
        error = rename_plain_once(path, directory, name);
    }
    return error;
}

/* The information class that answers the size of a file's extended
 * attributes (FileEaInformation), the layout of one extended attribute as
 * NtSetEaFile takes it (FILE_FULL_EA_INFORMATION: the offset of the next
 * entry, flags, the name's length, the value's length, then the name, a NUL
 * and the value), and the most bytes the name and the value are each given
 * here.  The values are those of the Windows SDK's ntifs.h, fixed ABI. */
#define NOVA_FILE_EA_INFORMATION 7
#define NOVA_EA_NAME_LENGTH_OFFSET 5
#define NOVA_EA_VALUE_LENGTH_OFFSET 6
#define NOVA_EA_NAME_OFFSET 8
#define NOVA_EA_PART_MAX_BYTES 64

/* One extended attribute as NtSetEaFile takes it, which the call needs
 * aligned for a ULONG: the union aligns the bytes. */
union ea_entry {
    ULONG align;
    BYTE bytes[NOVA_EA_NAME_OFFSET + NOVA_EA_PART_MAX_BYTES + 1 + NOVA_EA_PART_MAX_BYTES];
};

typedef NTSTATUS(NTAPI *set_ea_file)(HANDLE, PIO_STATUS_BLOCK, PVOID, ULONG);
typedef NTSTATUS(NTAPI *query_information_file)(HANDLE, PIO_STATUS_BLOCK, PVOID, ULONG, ULONG);
typedef ULONG(NTAPI *status_to_dos_error)(NTSTATUS);

/* The export of ntdll called NAME, or NULL. */
static FARPROC ntdll_entry(const char *name)
{
    HMODULE ntdll = GetModuleHandleW(L"ntdll.dll");

    return ntdll == NULL ? NULL : GetProcAddress(ntdll, name);
}

/* The Win32 error an NTSTATUS stands for. */
static unsigned long dos_error_of(NTSTATUS status)
{
    status_to_dos_error convert = (status_to_dos_error)ntdll_entry("RtlNtStatusToDosError");

    return convert == NULL ? ERROR_GEN_FAILURE : convert(status);
}

/* Open the file at PATH, as itself, for ACCESS. */
static HANDLE open_for_extended_attributes(const wchar_t *path, DWORD access)
{
    return CreateFileW(path, access | SYNCHRONIZE, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                       OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
}

/* Give the file at PATH the extended attribute NAME, holding VALUE. */
unsigned long nova_test_set_extended_attribute(const wchar_t *path, const char *name, const char *value)
{
    union ea_entry entry;
    size_t name_length = strlen(name);
    size_t value_length = strlen(value);
    set_ea_file set = (set_ea_file)ntdll_entry("NtSetEaFile");
    IO_STATUS_BLOCK iosb;
    NTSTATUS status;
    HANDLE file;

    if (set == NULL)
        return ERROR_PROC_NOT_FOUND;
    if (name_length > NOVA_EA_PART_MAX_BYTES || value_length > NOVA_EA_PART_MAX_BYTES)
        return ERROR_INVALID_PARAMETER;
    memset(&entry, 0, sizeof entry);
    entry.bytes[NOVA_EA_NAME_LENGTH_OFFSET] = (BYTE)name_length;
    entry.bytes[NOVA_EA_VALUE_LENGTH_OFFSET] = (BYTE)value_length;
    memcpy(entry.bytes + NOVA_EA_NAME_OFFSET, name, name_length);
    memcpy(entry.bytes + NOVA_EA_NAME_OFFSET + name_length + 1, value, value_length);
    file = open_for_extended_attributes(path, FILE_WRITE_EA);
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    memset(&iosb, 0, sizeof iosb);
    status = set(file, &iosb, &entry, (ULONG)(NOVA_EA_NAME_OFFSET + name_length + 1 + value_length));
    CloseHandle(file);
    return status < 0 ? dos_error_of(status) : 0;
}

/* The size in bytes of the extended attributes of the file at PATH, to
 * *BYTES, which is 0 where it has none. */
unsigned long nova_test_extended_attribute_bytes(const wchar_t *path, unsigned long *bytes)
{
    query_information_file query = (query_information_file)ntdll_entry("NtQueryInformationFile");
    ULONG size = 0;
    IO_STATUS_BLOCK iosb;
    NTSTATUS status;
    HANDLE file;

    *bytes = 0;
    if (query == NULL)
        return ERROR_PROC_NOT_FOUND;
    file = open_for_extended_attributes(path, FILE_READ_EA);
    if (file == INVALID_HANDLE_VALUE)
        return GetLastError();
    memset(&iosb, 0, sizeof iosb);
    status = query(file, &iosb, &size, sizeof size, NOVA_FILE_EA_INFORMATION);
    CloseHandle(file);
    if (status < 0)
        return dos_error_of(status);
    *bytes = size;
    return 0;
}

/* How many entries the system access list of the node at PATH holds when
 * only its mandatory label is read, a link read as itself and not followed,
 * to *ENTRIES: 0 for a node with no label, 1 for one that has the label. */
unsigned long nova_test_label_entries(const wchar_t *path, unsigned long *entries)
{
    PSECURITY_DESCRIPTOR descriptor = NULL;
    PACL sacl = NULL;
    HANDLE node;
    DWORD error;

    *entries = 0;
    node = CreateFileW(path, READ_CONTROL, FILE_SHARE_READ | FILE_SHARE_WRITE | FILE_SHARE_DELETE, NULL,
                       OPEN_EXISTING, FILE_FLAG_BACKUP_SEMANTICS | FILE_FLAG_OPEN_REPARSE_POINT, NULL);
    if (node == INVALID_HANDLE_VALUE)
        return GetLastError();
    error = GetSecurityInfo(node, SE_FILE_OBJECT, LABEL_SECURITY_INFORMATION, NULL, NULL, NULL, &sacl, &descriptor);
    CloseHandle(node);
    if (error != ERROR_SUCCESS)
        return error;
    if (sacl != NULL)
        *entries = sacl->AceCount;
    LocalFree(descriptor);
    return 0;
}

#else

unsigned long nova_test_secondary_logon(const wchar_t *command, unsigned long *pid)
{
    (void)command;
    *pid = 0;
    return NOT_ON_WINDOWS;
}

uint32_t nova_test_wbem_connect(void)
{
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_process_for(unsigned long pid, unsigned long access)
{
    (void)pid;
    (void)access;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_parent_pid(unsigned long *parent)
{
    *parent = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_descendant_privileges(wchar_t *text, unsigned long capacity)
{
    (void)capacity;
    text[0] = L'\0';
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_process_directory(unsigned long pid, wchar_t *text, unsigned long capacity)
{
    (void)pid;
    (void)capacity;
    text[0] = L'\0';
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_token_report(wchar_t *text, unsigned long capacity)
{
    (void)capacity;
    text[0] = L'\0';
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_pipe_make(const wchar_t *name, const wchar_t *sddl, void **pipe)
{
    (void)name;
    (void)sddl;
    *pipe = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_group_make(const wchar_t *name)
{
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_group_add(const wchar_t *group, const wchar_t *member)
{
    (void)group;
    (void)member;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_group_remove(const wchar_t *name)
{
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_account_sid(const wchar_t *name, wchar_t **sid)
{
    (void)name;
    *sid = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_mkdir(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_lock(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_to(const wchar_t *path, const wchar_t *service, const wchar_t *other)
{
    (void)path;
    (void)service;
    (void)other;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_restrict_process(const wchar_t *service, unsigned long service_rights)
{
    (void)service;
    (void)service_rights;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_ole_grant(const wchar_t *sid_text, void **saved)
{
    (void)sid_text;
    *saved = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_ole_restore(void *saved, wchar_t *detail, unsigned long detail_chars)
{
    (void)saved;
    if (detail_chars > 0)
        detail[0] = L'\0';
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_ole_plant(const wchar_t *name, const wchar_t *sddl, int *planted)
{
    (void)name;
    (void)sddl;
    *planted = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_ole_unplant(const wchar_t *name)
{
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_logon_medium(const wchar_t *name, const wchar_t *password, void **token)
{
    (void)name;
    (void)password;
    *token = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_new_credentials(void *token, const wchar_t *name, void **made, uint64_t *session)
{
    (void)token;
    (void)name;
    *made = NULL;
    *session = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_account_make(const wchar_t *name, wchar_t **password, const char **failed)
{
    (void)name;
    *password = NULL;
    *failed = "nova_test_account_make";
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_account_remove(const wchar_t *name, const char **failed)
{
    (void)name;
    *failed = "nova_test_account_remove";
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_account_grant(const wchar_t *name, const wchar_t *privilege, const char **failed)
{
    (void)name;
    (void)privilege;
    *failed = "nova_test_account_grant";
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_close_handle(void *handle)
{
    (void)handle;
    return NOT_ON_WINDOWS;
}

void nova_test_local_free(wchar_t *text)
{
    (void)text;
}

unsigned long nova_test_service_install(const wchar_t *name, const wchar_t *command, wchar_t **sid,
                                        const char **failed)
{
    (void)name;
    (void)command;
    *sid = NULL;
    *failed = "nova_test_service_install";
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_service_start(const wchar_t *name)
{
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_service_state(const wchar_t *name, unsigned long *state, unsigned long *code)
{
    (void)name;
    *state = 0;
    *code = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_service_remove(const wchar_t *name, const char **failed)
{
    (void)name;
    *failed = "nova_test_service_remove";
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_service_dispatch(const wchar_t *name, const wchar_t *checks)
{
    (void)name;
    (void)checks;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_batch_creation(const wchar_t *name, const wchar_t *password,
                                       const wchar_t *const *directories, unsigned long count,
                                       unsigned long *errors, int *in_users)
{
    (void)name;
    (void)password;
    (void)directories;
    (void)count;
    (void)errors;
    *in_users = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_set_sddl(const wchar_t *path, const wchar_t *sddl)
{
    (void)path;
    (void)sddl;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_kernel_set_dacl(const wchar_t *path, const wchar_t *sddl)
{
    (void)path;
    (void)sddl;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_label_low(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_label_children_only(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_start_as(void *token, const wchar_t *command, unsigned long *pid)
{
    (void)token;
    (void)command;
    *pid = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_start_as_process_of(unsigned long pid, const wchar_t *command, unsigned long *started)
{
    (void)pid;
    (void)command;
    *started = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_for_writing(const wchar_t *path, void **held)
{
    (void)path;
    *held = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_write_through(void *held, const char *bytes, unsigned long length)
{
    (void)held;
    (void)bytes;
    (void)length;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_directory_with_sddl(const wchar_t *path, const wchar_t *sddl)
{
    (void)path;
    (void)sddl;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_start_holding_nothing(const wchar_t *command, unsigned long *pid)
{
    (void)command;
    *pid = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_hold_handles(unsigned long count, unsigned long *held)
{
    (void)count;
    *held = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_process_watch(unsigned long pid, void **process)
{
    (void)pid;
    *process = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_hold_memory(size_t bytes)
{
    (void)bytes;
    return NOT_ON_WINDOWS;
}

int nova_test_process_exited(void *process)
{
    (void)process;
    return -1;
}

int nova_test_process_running(unsigned long pid)
{
    (void)pid;
    return -1;
}

unsigned long nova_test_token_user(wchar_t **sid)
{
    *sid = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_user_object_name(int which, wchar_t *name, unsigned long capacity)
{
    (void)which;
    (void)name;
    (void)capacity;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_logon_id(unsigned long *high, unsigned long *low)
{
    *high = 0;
    *low = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_station(const wchar_t *name)
{
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_station_dacl(const wchar_t *name, wchar_t **sddl)
{
    (void)name;
    *sddl = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_console_host(unsigned long *pid)
{
    *pid = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_attach_console(unsigned long pid)
{
    (void)pid;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_process_privileges(unsigned long pid, unsigned long long *created, int *assign, int *quota)
{
    (void)pid;
    (void)created;
    *assign = -1;
    *quota = -1;
    return NOT_ON_WINDOWS;
}

int nova_test_own_privilege_state(const wchar_t *name)
{
    (void)name;
    return -1;
}

unsigned long nova_test_set_own_privilege(const wchar_t *name, int enabled)
{
    (void)name;
    (void)enabled;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_account_processes(const wchar_t *sid_text, wchar_t *text, unsigned long capacity,
                                          unsigned long *count)
{
    (void)sid_text;
    if (capacity > 0)
        text[0] = L'\0';
    *count = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_stdout_value(void)
{
    return 0;
}

unsigned long nova_test_hold_handle(unsigned long pid, unsigned long value)
{
    (void)pid;
    (void)value;
    return NOT_ON_WINDOWS;
}

int nova_test_in_job(void)
{
    return -1;
}

unsigned long nova_test_job_limits(unsigned long *flags)
{
    *flags = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_console(void)
{
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_commit(unsigned long long bytes)
{
    (void)bytes;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_start(const wchar_t *command, unsigned long flags, unsigned long *pid, void **process)
{
    (void)command;
    (void)flags;
    *pid = 0;
    *process = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_wait(void *process, unsigned long *code)
{
    (void)process;
    *code = 0;
    return NOT_ON_WINDOWS;
}

void nova_test_crash(void)
{
}

unsigned long nova_test_open(const wchar_t *path, unsigned long access)
{
    (void)path;
    (void)access;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_create(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_delete(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_list(const wchar_t *pattern)
{
    (void)pattern;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_key(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_key_exists(const wchar_t *path, int *exists)
{
    (void)path;
    *exists = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_key_make(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_key_plant_text(const wchar_t *path, const wchar_t *name)
{
    (void)path;
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_key_delete(const wchar_t *path)
{
    (void)path;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_open_process(unsigned long pid)
{
    (void)pid;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_oplock_request(const wchar_t *path, void **held)
{
    (void)path;
    *held = NULL;
    return NOT_ON_WINDOWS;
}

void nova_test_oplock_release(void *held)
{
    (void)held;
}

int nova_test_oplock_broken(void *held, unsigned long *status, unsigned long *original, unsigned long *granted,
                            unsigned long *flags)
{
    (void)held;
    *status = 0;
    *original = 0;
    *granted = 0;
    *flags = 0;
    return 0;
}

unsigned long nova_test_process_open(unsigned long pid, void **process)
{
    (void)pid;
    *process = NULL;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_process_exit_code(void *process, unsigned long *code)
{
    (void)process;
    *code = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_hard_link(const wchar_t *link, const wchar_t *target)
{
    (void)link;
    (void)target;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_file_facts(const wchar_t *path, unsigned long *links, unsigned long long *index,
                                   wchar_t *file_system, unsigned long file_system_chars)
{
    (void)path;
    *links = 0;
    *index = 0;
    if (file_system_chars > 0)
        file_system[0] = L'\0';
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_junction(const wchar_t *link, const wchar_t *target)
{
    (void)link;
    (void)target;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_reparse_tag(const wchar_t *path, unsigned long *tag)
{
    (void)path;
    *tag = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_node_attributes(const wchar_t *path, unsigned long *attributes)
{
    (void)path;
    *attributes = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_node_delete_plain(const wchar_t *path, unsigned long access)
{
    (void)path;
    (void)access;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_node_rename_plain(const wchar_t *path, const wchar_t *directory, const wchar_t *name)
{
    (void)path;
    (void)directory;
    (void)name;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_set_extended_attribute(const wchar_t *path, const char *name, const char *value)
{
    (void)path;
    (void)name;
    (void)value;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_extended_attribute_bytes(const wchar_t *path, unsigned long *bytes)
{
    (void)path;
    *bytes = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_label_entries(const wchar_t *path, unsigned long *entries)
{
    (void)path;
    *entries = 0;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_held_limits(unsigned long *status, unsigned long *seconds)
{
    *status = 0;
    *seconds = 0;
    return NOT_ON_WINDOWS;
}

#endif
