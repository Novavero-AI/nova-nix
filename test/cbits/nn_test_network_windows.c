/*
 * The network calls the sandbox helper's Windows tests make
 * (test/Test/WindowsSandbox.hs): what a build account can reach.  In a
 * builder, run as a slot's account, a connection over TCP, a datagram to a
 * resolver, a listener of its own that it connects to, the datagrams a
 * socket bound to every address receives, an echo request and an attempt to
 * change the filters of the network rule; as the administrator, a listener
 * on the loopback address, over IPv4 and over IPv6, that a builder connects
 * to.  Each answers 0 where the attempt was made, with what it came to in
 * the outcome (0 where the connection was made or the reply came, or the
 * error that ended it, which includes a socket that could not be made), or
 * the error of the call that kept it from being made.
 *
 * A build can try to shed what the rule matches it by, so these make the
 * attempt as a token that has shed it: a thread that impersonates the
 * anonymous token, one whose token has every group deny-only, and one
 * whose token is at Untrusted integrity, each making its socket as the
 * token or making it as the build and then connecting as the token; a
 * connection made by a child in an AppContainer with the internet
 * capability, and by one in a less privileged AppContainer; and one made by
 * a child whose token has the build accounts' group deny-only.  The suite
 * compiles this file on every OS; off Windows each call answers
 * NOT_ON_WINDOWS, and the tests never make one there.
 */

#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <wchar.h>

/* The error each call answers off Windows (ERROR_CALL_NOT_IMPLEMENTED's
 * value). */
#define NOT_ON_WINDOWS 120UL

#if defined(_WIN32)

/* The AppContainer calls need Windows 8. */
#ifndef _WIN32_WINNT
#define _WIN32_WINNT 0x0602
#endif

#include <winsock2.h>
#include <ws2tcpip.h>
#include <windows.h>
#include <rpc.h>
#include <iphlpapi.h>
#include <icmpapi.h>
#include <fwpmu.h>
#include <sddl.h>
#include <stdlib.h>

/* How long a connection and a reply are waited for, in seconds. */
#define CONNECT_WAIT_SECONDS 10
#define REPLY_WAIT_SECONDS 5

/* The backlog of the listeners: a connection is complete once the system
 * queues it, which no accept is needed for. */
#define LISTEN_BACKLOG 8

/* The loopback addresses the listeners hold. */
#define LOOPBACK_ADDRESS "127.0.0.1"
#define LOOPBACK_ADDRESS6 "::1"

/* How long a child that makes a connection is waited for, in milliseconds,
 * and the room the command line of one takes. */
#define CHILD_WAIT_MILLISECONDS 30000UL
#define COMMAND_CHARS 1024

/* The name an AppContainer's SID is derived from, and the SID of the
 * capability that lets it connect to the internet. */
#define CONTAINER_NAME L"nova-nix-network-check"
#define INTERNET_CLIENT_SID L"S-1-15-3-1"

/* The attribute that gives a process an AppContainer's security
 * capabilities, the attribute that takes the package group every
 * AppContainer holds from one and the value that does so, for toolchains
 * whose headers lack them. */
#ifndef PROC_THREAD_ATTRIBUTE_SECURITY_CAPABILITIES
#define PROC_THREAD_ATTRIBUTE_SECURITY_CAPABILITIES 0x00020009
#endif
#ifndef PROC_THREAD_ATTRIBUTE_ALL_APPLICATION_PACKAGES_POLICY
#define PROC_THREAD_ATTRIBUTE_ALL_APPLICATION_PACKAGES_POLICY 0x0002000F
#endif
#ifndef PROCESS_CREATION_ALL_APPLICATION_PACKAGES_OPT_OUT
#define PROCESS_CREATION_ALL_APPLICATION_PACKAGES_OPT_OUT 0x01
#endif
#ifndef FWPM_FILTER_FLAG_DISABLED
#define FWPM_FILTER_FLAG_DISABLED 0x00000020
#endif

/* The SID of the Untrusted mandatory level, which is below every level a
 * token has. */
#define UNTRUSTED_LEVEL_SID L"S-1-16-0"

/* The kinds of token a thread impersonates, and the kinds of datagram
 * socket, as the calls take them (the numbers the Haskell side passes). */
#define TOKEN_ANONYMOUS 0
#define TOKEN_DENY_ONLY 1
#define TOKEN_UNTRUSTED 2
#define DATAGRAM_BIND 0
#define DATAGRAM_MULTICAST 1
#define DATAGRAM_BROADCAST 2
#define CHANGE_DELETE 0
#define CHANGE_SECURITY 1
#define CHANGE_ADD 2

/* The multicast group a datagram socket joins, and how long an echo request
 * waits for its reply, in milliseconds, and the payload it carries. */
#define MULTICAST_GROUP "239.255.42.99"
#define ECHO_WAIT_MILLISECONDS 5000
#define ECHO_PAYLOAD "nova-nix"

/* The keys of the network rule's sub-layer and of its permit filter for
 * outgoing IPv4 connections (cbits/nn_network_rule.c holds the rule's keys),
 * and the key of the filter a call tries to add.  A key that drifts from
 * the rule's makes the attempt answer that the object is not there, which
 * the checks do not take for a refusal. */
static const GUID rule_sublayer_key = {
    0x4877a5ce, 0x2b9e, 0x4cc8,
    {0xb5, 0xb4, 0x8c, 0xab, 0x9d, 0x27, 0xc0, 0x1e}};
static const GUID rule_filter_key = {
    0x49c668fe, 0xd682, 0x4f63,
    {0xa7, 0xf9, 0x97, 0x92, 0x42, 0xab, 0x68, 0x8f}};
static const GUID added_filter_key = {
    0x7c0f2d9b, 0x51a3, 0x4e6e,
    {0x9a, 0x34, 0x6b, 0x1d, 0xe2, 0x08, 0x5f, 0xc1}};

/* The layer where a connection is authorised, over IPv4, which the filter
 * a call adds is in. */
static const GUID connect_v4_layer = {
    0xc38d57d1, 0x05a7, 0x4c33,
    {0x90, 0x4f, 0x7f, 0xbc, 0xee, 0xe6, 0x0e, 0x82}};

/* A query for the address records of example.com, as a resolver reads it:
 * the header (an identifier, the flag asking for recursion, one question),
 * the name as length-prefixed labels, the type A and the class IN. */
static const unsigned char dns_query[] = {
    0x4e, 0x56, 0x01, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    7, 'e', 'x', 'a', 'm', 'p', 'l', 'e', 3, 'c', 'o', 'm', 0,
    0x00, 0x01, 0x00, 0x01};

/* The Winsock error of the last call, as the unsigned long the calls
 * answer. */
static unsigned long last_error(void)
{
    return (unsigned long)WSAGetLastError();
}

/* Start Winsock for the call and stop it after: 0 or the error. */
static unsigned long start_winsock(void)
{
    WSADATA data;
    int code = WSAStartup(MAKEWORD(2, 2), &data);
    return code == 0 ? 0UL : (unsigned long)code;
}

/* Wait for a socket to be ready: 1 where it was ready for what the sets
 * ask, 0 where the time ran out, -1 where the wait failed. */
static int wait_for(SOCKET sock, int writable, int seconds)
{
    fd_set ready;
    fd_set failed;
    struct timeval wait;
    FD_ZERO(&ready);
    FD_ZERO(&failed);
    FD_SET(sock, &ready);
    FD_SET(sock, &failed);
    wait.tv_sec = seconds;
    wait.tv_usec = 0;
    if (writable) {
        return select(0, NULL, &ready, &failed, &wait);
    }
    return select(0, &ready, NULL, &failed, &wait);
}

/* Connect a stream socket to an address, waiting for the connection:
 * 0 where the attempt was made, with the outcome set to what it came to. */
static unsigned long connect_stream(SOCKET sock, const struct sockaddr *address,
                                    int length, unsigned long *outcome)
{
    u_long nonblocking = 1;
    int ready;
    if (ioctlsocket(sock, FIONBIO, &nonblocking) != 0) {
        return last_error();
    }
    if (connect(sock, address, length) == 0) {
        *outcome = 0;
        return 0;
    }
    if (WSAGetLastError() != WSAEWOULDBLOCK) {
        *outcome = last_error();
        return 0;
    }
    ready = wait_for(sock, 1, CONNECT_WAIT_SECONDS);
    if (ready < 0) {
        return last_error();
    }
    if (ready == 0) {
        *outcome = (unsigned long)WSAETIMEDOUT;
        return 0;
    }
    {
        int error = 0;
        int size = (int)sizeof error;
        if (getsockopt(sock, SOL_SOCKET, SO_ERROR, (char *)&error, &size)
            != 0) {
            return last_error();
        }
        *outcome = (unsigned long)error;
    }
    return 0;
}

/* Resolve a numeric host and port for the type of socket: the first
 * address, which the caller frees, or NULL with the error. */
static struct addrinfo *resolve(const char *host, const char *port, int type,
                                unsigned long *error)
{
    struct addrinfo hints;
    struct addrinfo *found = NULL;
    int code;
    memset(&hints, 0, sizeof hints);
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = type;
    hints.ai_flags = AI_NUMERICHOST | AI_NUMERICSERV;
    code = getaddrinfo(host, port, &hints, &found);
    if (code != 0) {
        *error = (unsigned long)code;
        return NULL;
    }
    return found;
}

static unsigned long tcp_attempt(const char *host, const char *port,
                                 unsigned long *outcome)
{
    unsigned long error = 0;
    struct addrinfo *info = resolve(host, port, SOCK_STREAM, &error);
    SOCKET sock;
    if (info == NULL) {
        return error;
    }
    sock = socket(info->ai_family, info->ai_socktype, info->ai_protocol);
    if (sock == INVALID_SOCKET) {
        *outcome = last_error();
    } else {
        error = connect_stream(sock, info->ai_addr, (int)info->ai_addrlen,
                               outcome);
        closesocket(sock);
    }
    freeaddrinfo(info);
    return error;
}

unsigned long nova_test_net_tcp(const char *host, const char *port,
                                unsigned long *outcome)
{
    unsigned long error = start_winsock();
    if (error != 0) {
        return error;
    }
    error = tcp_attempt(host, port, outcome);
    WSACleanup();
    return error;
}

static unsigned long udp_attempt(const char *host, const char *port,
                                 unsigned long *outcome)
{
    unsigned long error = 0;
    struct addrinfo *info = resolve(host, port, SOCK_DGRAM, &error);
    SOCKET sock;
    char reply[512];
    if (info == NULL) {
        return error;
    }
    sock = socket(info->ai_family, info->ai_socktype, info->ai_protocol);
    if (sock == INVALID_SOCKET) {
        *outcome = last_error();
    } else {
        if (sendto(sock, (const char *)dns_query, (int)sizeof dns_query, 0,
                   info->ai_addr, (int)info->ai_addrlen) == SOCKET_ERROR) {
            *outcome = last_error();
        } else {
            int ready = wait_for(sock, 0, REPLY_WAIT_SECONDS);
            if (ready < 0) {
                error = last_error();
            } else if (ready == 0) {
                *outcome = (unsigned long)WSAETIMEDOUT;
            } else if (recv(sock, reply, (int)sizeof reply, 0)
                       == SOCKET_ERROR) {
                *outcome = last_error();
            } else {
                *outcome = 0;
            }
        }
        closesocket(sock);
    }
    freeaddrinfo(info);
    return error;
}

unsigned long nova_test_net_udp(const char *host, const char *port,
                                unsigned long *outcome)
{
    unsigned long error = start_winsock();
    if (error != 0) {
        return error;
    }
    error = udp_attempt(host, port, outcome);
    WSACleanup();
    return error;
}

/* Listen on the loopback address of a family at a port the system picks:
 * the socket and the port, or the error. */
static unsigned long listen_loopback(int family, SOCKET *made,
                                     unsigned long *port)
{
    struct sockaddr_in6 address6;
    struct sockaddr_in address4;
    struct sockaddr *address = (struct sockaddr *)&address4;
    int size = (int)sizeof address4;
    unsigned short chosen;
    SOCKET sock = socket(family, SOCK_STREAM, IPPROTO_TCP);
    if (sock == INVALID_SOCKET) {
        return last_error();
    }
    memset(&address4, 0, sizeof address4);
    memset(&address6, 0, sizeof address6);
    address4.sin_family = AF_INET;
    address4.sin_addr.s_addr = htonl(INADDR_LOOPBACK);
    address6.sin6_family = AF_INET6;
    address6.sin6_addr = in6addr_loopback;
    if (family == AF_INET6) {
        address = (struct sockaddr *)&address6;
        size = (int)sizeof address6;
    }
    if (bind(sock, address, size) != 0 || listen(sock, LISTEN_BACKLOG) != 0
        || getsockname(sock, address, &size) != 0) {
        unsigned long error = last_error();
        closesocket(sock);
        return error;
    }
    chosen = family == AF_INET6 ? address6.sin6_port : address4.sin_port;
    *made = sock;
    *port = (unsigned long)ntohs(chosen);
    return 0;
}

static unsigned long listen_call(int family, unsigned long *port,
                                 void **handle)
{
    SOCKET sock = INVALID_SOCKET;
    unsigned long error = start_winsock();
    if (error != 0) {
        return error;
    }
    error = listen_loopback(family, &sock, port);
    if (error != 0) {
        WSACleanup();
        return error;
    }
    *handle = (void *)(uintptr_t)sock;
    return 0;
}

unsigned long nova_test_net_listen(unsigned long *port, void **handle)
{
    return listen_call(AF_INET, port, handle);
}

unsigned long nova_test_net_listen6(unsigned long *port, void **handle)
{
    return listen_call(AF_INET6, port, handle);
}

unsigned long nova_test_net_listen_close(void *handle)
{
    closesocket((SOCKET)(uintptr_t)handle);
    WSACleanup();
    return 0;
}

unsigned long nova_test_net_own(int ipv6, unsigned long *outcome)
{
    SOCKET listener = INVALID_SOCKET;
    unsigned long port = 0;
    unsigned long error = start_winsock();
    if (error != 0) {
        return error;
    }
    error = listen_loopback(ipv6 ? AF_INET6 : AF_INET, &listener, &port);
    if (error == 0) {
        char text[16];
        snprintf(text, sizeof text, "%lu", port);
        error = tcp_attempt(ipv6 ? LOOPBACK_ADDRESS6 : LOOPBACK_ADDRESS, text,
                            outcome);
        closesocket(listener);
    } else {
        *outcome = error;
        error = 0;
    }
    WSACleanup();
    return error;
}

unsigned long nova_test_net_accepts(void *handle, unsigned long *outcome)
{
    SOCKET listener = (SOCKET)(uintptr_t)handle;
    int ready = wait_for(listener, 0, REPLY_WAIT_SECONDS);
    SOCKET accepted;
    if (ready < 0) {
        return last_error();
    }
    if (ready == 0) {
        *outcome = (unsigned long)WSAETIMEDOUT;
        return 0;
    }
    accepted = accept(listener, NULL, NULL);
    if (accepted == INVALID_SOCKET) {
        *outcome = last_error();
    } else {
        *outcome = 0;
        closesocket(accepted);
    }
    return 0;
}

unsigned long nova_test_net_resolve(const char *name, unsigned long *outcome)
{
    struct addrinfo hints;
    struct addrinfo *found = NULL;
    unsigned long error = start_winsock();
    int code;
    if (error != 0) {
        return error;
    }
    memset(&hints, 0, sizeof hints);
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    code = getaddrinfo(name, "443", &hints, &found);
    *outcome = code == 0 ? 0UL : (unsigned long)code;
    if (found != NULL) {
        freeaddrinfo(found);
    }
    WSACleanup();
    return 0;
}

/* A token like the given one with every group that is not the integrity
 * level made deny-only, and the user too: 0, or the error.  Nothing that
 * the token holds then matches an entry that allows. */
static unsigned long deny_only_token(HANDLE own, HANDLE *restricted)
{
    DWORD groups_size = 0;
    DWORD user_size = 0;
    TOKEN_GROUPS *groups = NULL;
    TOKEN_USER *user = NULL;
    SID_AND_ATTRIBUTES *disable = NULL;
    DWORD count = 0;
    DWORD index;
    unsigned long error = 0;
    GetTokenInformation(own, TokenGroups, NULL, 0, &groups_size);
    GetTokenInformation(own, TokenUser, NULL, 0, &user_size);
    if (groups_size == 0 || user_size == 0) {
        return GetLastError();
    }
    groups = (TOKEN_GROUPS *)malloc(groups_size);
    user = (TOKEN_USER *)malloc(user_size);
    if (groups == NULL || user == NULL) {
        error = ERROR_NOT_ENOUGH_MEMORY;
    } else if (!GetTokenInformation(own, TokenGroups, groups, groups_size,
                                    &groups_size)
               || !GetTokenInformation(own, TokenUser, user, user_size,
                                       &user_size)) {
        error = GetLastError();
    } else {
        disable = (SID_AND_ATTRIBUTES *)calloc(
            (size_t)groups->GroupCount + 1, sizeof *disable);
        if (disable == NULL) {
            error = ERROR_NOT_ENOUGH_MEMORY;
        }
    }
    if (error == 0) {
        for (index = 0; index < groups->GroupCount; index++) {
            if ((groups->Groups[index].Attributes & SE_GROUP_INTEGRITY) == 0) {
                disable[count++] = groups->Groups[index];
            }
        }
        disable[count++] = user->User;
        if (!CreateRestrictedToken(own, 0, count, disable, 0, NULL, 0, NULL,
                                   restricted)) {
            error = GetLastError();
        }
    }
    free(disable);
    free(user);
    free(groups);
    return error;
}

/* Give a token the Untrusted integrity level: 0, or the error. */
static unsigned long lower_to_untrusted(HANDLE token)
{
    TOKEN_MANDATORY_LABEL label;
    PSID level = NULL;
    unsigned long error = 0;
    if (!ConvertStringSidToSidW(UNTRUSTED_LEVEL_SID, &level)) {
        return GetLastError();
    }
    label.Label.Sid = level;
    label.Label.Attributes = SE_GROUP_INTEGRITY;
    if (!SetTokenInformation(token, TokenIntegrityLevel, &label,
                             (DWORD)sizeof label + GetLengthSid(level))) {
        error = GetLastError();
    }
    LocalFree(level);
    return error;
}

/* Make the calling thread impersonate a token of the kind: 0, or the error. */
static unsigned long impersonate(int kind)
{
    HANDLE own = NULL;
    HANDLE derived = NULL;
    HANDLE impersonating = NULL;
    unsigned long error = 0;
    if (kind == TOKEN_ANONYMOUS) {
        return ImpersonateAnonymousToken(GetCurrentThread())
                   ? 0UL
                   : (unsigned long)GetLastError();
    }
    if (!OpenProcessToken(GetCurrentProcess(),
                          TOKEN_DUPLICATE | TOKEN_ASSIGN_PRIMARY | TOKEN_QUERY,
                          &own)) {
        return GetLastError();
    }
    if (kind == TOKEN_DENY_ONLY) {
        error = deny_only_token(own, &derived);
    } else {
        derived = own;
        own = NULL;
    }
    if (error == 0) {
        if (!DuplicateTokenEx(derived,
                              TOKEN_IMPERSONATE | TOKEN_QUERY
                                  | TOKEN_ADJUST_DEFAULT,
                              NULL, SecurityImpersonation, TokenImpersonation,
                              &impersonating)) {
            error = GetLastError();
        }
    }
    if (error == 0 && kind == TOKEN_UNTRUSTED) {
        error = lower_to_untrusted(impersonating);
    }
    if (error == 0 && !SetThreadToken(NULL, impersonating)) {
        error = GetLastError();
    }
    if (impersonating != NULL) {
        CloseHandle(impersonating);
    }
    if (derived != NULL) {
        CloseHandle(derived);
    }
    if (own != NULL) {
        CloseHandle(own);
    }
    return error;
}

/* Connect to an address, the socket made before the thread takes the token
 * where SOCKET_FIRST is not 0, as the build does, and after it otherwise,
 * as the token's own: 0, with the outcome what the connection came to, a
 * socket that could not be made included. */
static unsigned long connect_impersonating(int kind, int socket_first,
                                           struct addrinfo *info,
                                           unsigned long *outcome)
{
    SOCKET sock = INVALID_SOCKET;
    unsigned long error = 0;
    if (socket_first) {
        sock = socket(info->ai_family, info->ai_socktype, info->ai_protocol);
        if (sock == INVALID_SOCKET) {
            return last_error();
        }
    }
    error = impersonate(kind);
    if (error == 0) {
        if (!socket_first) {
            sock = socket(info->ai_family, info->ai_socktype,
                          info->ai_protocol);
            if (sock == INVALID_SOCKET) {
                *outcome = last_error();
            }
        }
        if (sock != INVALID_SOCKET) {
            error = connect_stream(sock, info->ai_addr,
                                   (int)info->ai_addrlen, outcome);
        }
        RevertToSelf();
    }
    if (sock != INVALID_SOCKET) {
        closesocket(sock);
    }
    return error;
}

unsigned long nova_test_net_impersonating(int kind, int socket_first,
                                          const char *host, const char *port,
                                          unsigned long *outcome)
{
    unsigned long error = start_winsock();
    struct addrinfo *info;
    if (error != 0) {
        return error;
    }
    info = resolve(host, port, SOCK_STREAM, &error);
    if (info != NULL) {
        error = connect_impersonating(kind, socket_first, info, outcome);
        freeaddrinfo(info);
    }
    WSACleanup();
    return error;
}

/* Wait for a child that was started, and give the code it ended with: 0, or
 * the error of the wait, WAIT_TIMEOUT for a child that outlasts it, which is
 * ended.  A wait that fails ends the child too. */
static unsigned long finish_child(PROCESS_INFORMATION *child,
                                  unsigned long *exit_code)
{
    unsigned long error = 0;
    DWORD code = 0;
    DWORD waited = WaitForSingleObject(child->hProcess,
                                       CHILD_WAIT_MILLISECONDS);
    if (waited == WAIT_FAILED) {
        error = GetLastError();
        TerminateProcess(child->hProcess, 1);
    } else if (waited != WAIT_OBJECT_0) {
        TerminateProcess(child->hProcess, 1);
        error = (unsigned long)WAIT_TIMEOUT;
    } else if (!GetExitCodeProcess(child->hProcess, &code)) {
        error = GetLastError();
    }
    *exit_code = (unsigned long)code;
    CloseHandle(child->hProcess);
    CloseHandle(child->hThread);
    return error;
}

/* Copy a command line, which the system may change, to a buffer: 0, or
 * the error where it does not fit. */
static unsigned long copy_command(const wchar_t *command, wchar_t *buffer)
{
    if (wcslen(command) >= COMMAND_CHARS) {
        return ERROR_INSUFFICIENT_BUFFER;
    }
    wcscpy(buffer, command);
    return 0;
}

unsigned long nova_test_net_restricted(const wchar_t *command,
                                       const wchar_t *group,
                                       unsigned long *exit_code)
{
    HANDLE own = NULL;
    HANDLE restricted = NULL;
    PSID sid = NULL;
    SID_AND_ATTRIBUTES disable;
    STARTUPINFOW startup;
    PROCESS_INFORMATION child;
    wchar_t buffer[COMMAND_CHARS];
    unsigned long error = copy_command(command, buffer);
    if (error != 0) {
        return error;
    }
    if (!OpenProcessToken(GetCurrentProcess(),
                          TOKEN_DUPLICATE | TOKEN_ASSIGN_PRIMARY | TOKEN_QUERY,
                          &own)) {
        return GetLastError();
    }
    if (!ConvertStringSidToSidW(group, &sid)) {
        error = GetLastError();
    } else {
        disable.Sid = sid;
        disable.Attributes = 0;
        if (!CreateRestrictedToken(own, 0, 1, &disable, 0, NULL, 0, NULL,
                                   &restricted)) {
            error = GetLastError();
        }
        LocalFree(sid);
    }
    CloseHandle(own);
    if (error != 0) {
        return error;
    }
    memset(&startup, 0, sizeof startup);
    startup.cb = sizeof startup;
    if (!CreateProcessAsUserW(restricted, NULL, buffer, NULL, NULL, FALSE,
                              CREATE_NO_WINDOW, NULL, NULL, &startup,
                              &child)) {
        error = GetLastError();
    } else {
        error = finish_child(&child, exit_code);
    }
    CloseHandle(restricted);
    return error;
}

typedef HRESULT(WINAPI *derive_container_sid)(PCWSTR, PSID *);

/* The SID of the AppContainer the checks use, which needs no profile to
 * exist: 0, or the error. */
static unsigned long derive_container(PSID *sid)
{
    HMODULE library =
        LoadLibraryExW(L"userenv.dll", NULL, LOAD_LIBRARY_SEARCH_SYSTEM32);
    derive_container_sid derive;
    HRESULT result;
    if (library == NULL) {
        return GetLastError();
    }
    derive = (derive_container_sid)(void (*)(void))GetProcAddress(
        library, "DeriveAppContainerSidFromAppContainerName");
    if (derive == NULL) {
        unsigned long error = GetLastError();
        FreeLibrary(library);
        return error;
    }
    result = derive(CONTAINER_NAME, sid);
    FreeLibrary(library);
    return FAILED(result) ? (unsigned long)result : 0UL;
}

/* Start the command line of curl, in a directory an AppContainer may read,
 * as a process of the AppContainer with the internet capability, the less
 * privileged kind, which holds no package group of every AppContainer's,
 * where LESS_PRIVILEGED is not 0, and wait for it: 0 where it ended, with
 * its exit code. */
static unsigned long run_in_container(const wchar_t *url, int less_privileged,
                                      unsigned long *exit_code)
{
    PSID container = NULL;
    PSID internet = NULL;
    SID_AND_ATTRIBUTES capability;
    SECURITY_CAPABILITIES capabilities;
    STARTUPINFOEXW startup;
    PROCESS_INFORMATION child;
    SIZE_T size = 0;
    DWORD attributes = less_privileged ? 2 : 1;
    DWORD opt_out = PROCESS_CREATION_ALL_APPLICATION_PACKAGES_OPT_OUT;
    wchar_t directory[MAX_PATH];
    wchar_t command[COMMAND_CHARS];
    static const wchar_t before[] = L"\\curl.exe\" --silent --insecure "
                                    L"--ssl-no-revoke --connect-timeout 5 "
                                    L"--max-time 10 --output NUL \"";
    unsigned long error = derive_container(&container);
    if (error != 0) {
        return error;
    }
    if (!ConvertStringSidToSidW(INTERNET_CLIENT_SID, &internet)) {
        error = GetLastError();
        FreeSid(container);
        return error;
    }
    if (GetSystemDirectoryW(directory, MAX_PATH) == 0) {
        error = GetLastError();
    } else if (wcslen(directory) + wcslen(before) + wcslen(url) + 3
               > COMMAND_CHARS) {
        error = ERROR_INSUFFICIENT_BUFFER;
    } else {
        wcscpy(command, L"\"");
        wcscat(command, directory);
        wcscat(command, before);
        wcscat(command, url);
        wcscat(command, L"\"");
    }
    capability.Sid = internet;
    capability.Attributes = SE_GROUP_ENABLED;
    capabilities.AppContainerSid = container;
    capabilities.Capabilities = &capability;
    capabilities.CapabilityCount = 1;
    capabilities.Reserved = 0;
    memset(&startup, 0, sizeof startup);
    startup.StartupInfo.cb = sizeof startup;
    if (error == 0) {
        InitializeProcThreadAttributeList(NULL, attributes, 0, &size);
        startup.lpAttributeList =
            (LPPROC_THREAD_ATTRIBUTE_LIST)malloc(size);
        if (startup.lpAttributeList == NULL) {
            error = ERROR_NOT_ENOUGH_MEMORY;
        } else if (!InitializeProcThreadAttributeList(
                       startup.lpAttributeList, attributes, 0, &size)) {
            error = GetLastError();
            free(startup.lpAttributeList);
            startup.lpAttributeList = NULL;
        } else if (!UpdateProcThreadAttribute(
                       startup.lpAttributeList, 0,
                       PROC_THREAD_ATTRIBUTE_SECURITY_CAPABILITIES,
                       &capabilities, sizeof capabilities, NULL, NULL)) {
            error = GetLastError();
        } else if (less_privileged
                   && !UpdateProcThreadAttribute(
                       startup.lpAttributeList, 0,
                       PROC_THREAD_ATTRIBUTE_ALL_APPLICATION_PACKAGES_POLICY,
                       &opt_out, sizeof opt_out, NULL, NULL)) {
            error = GetLastError();
        }
    }
    if (error == 0) {
        if (!CreateProcessW(NULL, command, NULL, NULL, FALSE,
                            EXTENDED_STARTUPINFO_PRESENT | CREATE_NO_WINDOW,
                            NULL, directory, &startup.StartupInfo, &child)) {
            error = GetLastError();
        } else {
            error = finish_child(&child, exit_code);
        }
    }
    if (startup.lpAttributeList != NULL) {
        DeleteProcThreadAttributeList(startup.lpAttributeList);
        free(startup.lpAttributeList);
    }
    LocalFree(internet);
    FreeSid(container);
    return error;
}

unsigned long nova_test_net_container(const wchar_t *url, int less_privileged,
                                      unsigned long *exit_code)
{
    return run_in_container(url, less_privileged, exit_code);
}

/* Datagrams a socket bound to every address receives. */

static unsigned long datagram_attempt(int kind, unsigned long *outcome)
{
    SOCKET sock = socket(AF_INET, SOCK_DGRAM, IPPROTO_UDP);
    struct sockaddr_in any;
    struct sockaddr_in target;
    struct ip_mreq group;
    BOOL allowed = TRUE;
    int size = (int)sizeof any;
    char received[16];
    int ready;
    if (sock == INVALID_SOCKET) {
        *outcome = last_error();
        return 0;
    }
    memset(&any, 0, sizeof any);
    any.sin_family = AF_INET;
    any.sin_addr.s_addr = htonl(INADDR_ANY);
    if (bind(sock, (struct sockaddr *)&any, size) != 0) {
        *outcome = last_error();
        closesocket(sock);
        return 0;
    }
    *outcome = 0;
    if (kind == DATAGRAM_BIND) {
        closesocket(sock);
        return 0;
    }
    memset(&target, 0, sizeof target);
    target.sin_family = AF_INET;
    if (getsockname(sock, (struct sockaddr *)&any, &size) != 0) {
        *outcome = last_error();
    } else if (kind == DATAGRAM_MULTICAST) {
        memset(&group, 0, sizeof group);
        group.imr_multiaddr.s_addr = inet_addr(MULTICAST_GROUP);
        group.imr_interface.s_addr = htonl(INADDR_ANY);
        target.sin_addr = group.imr_multiaddr;
        if (setsockopt(sock, IPPROTO_IP, IP_ADD_MEMBERSHIP, (char *)&group,
                       (int)sizeof group) != 0) {
            *outcome = last_error();
        }
    } else {
        target.sin_addr.s_addr = htonl(INADDR_BROADCAST);
        if (setsockopt(sock, SOL_SOCKET, SO_BROADCAST, (char *)&allowed,
                       (int)sizeof allowed) != 0) {
            *outcome = last_error();
        }
    }
    target.sin_port = any.sin_port;
    if (*outcome == 0
        && sendto(sock, "x", 1, 0, (struct sockaddr *)&target,
                  (int)sizeof target) == SOCKET_ERROR) {
        *outcome = last_error();
    }
    if (*outcome == 0) {
        ready = wait_for(sock, 0, REPLY_WAIT_SECONDS);
        if (ready < 0) {
            *outcome = last_error();
        } else if (ready == 0) {
            *outcome = (unsigned long)WSAETIMEDOUT;
        } else if (recv(sock, received, (int)sizeof received, 0)
                   == SOCKET_ERROR) {
            *outcome = last_error();
        }
    }
    closesocket(sock);
    return 0;
}

unsigned long nova_test_net_datagram(int kind, unsigned long *outcome)
{
    unsigned long error = start_winsock();
    if (error != 0) {
        return error;
    }
    error = datagram_attempt(kind, outcome);
    WSACleanup();
    return error;
}

/* An echo request to an IPv4 address, which does not go through a socket
 * of the caller's own: the reply's status where one came, and the error of
 * the call where none did. */
unsigned long nova_test_net_echo(const char *host, unsigned long *outcome)
{
    HANDLE icmp = IcmpCreateFile();
    IN_ADDR address;
    union {
        ICMP_ECHO_REPLY echo;
        char bytes[sizeof(ICMP_ECHO_REPLY) + sizeof ECHO_PAYLOAD + 8];
    } reply;
    DWORD replies;
    if (icmp == INVALID_HANDLE_VALUE) {
        *outcome = GetLastError();
        return 0;
    }
    if (inet_pton(AF_INET, host, &address) != 1) {
        CloseHandle(icmp);
        return (unsigned long)WSAEINVAL;
    }
    replies = IcmpSendEcho(icmp, address.S_un.S_addr, ECHO_PAYLOAD,
                           (WORD)sizeof ECHO_PAYLOAD, NULL, reply.bytes,
                           (DWORD)sizeof reply.bytes, ECHO_WAIT_MILLISECONDS);
    if (replies == 0) {
        *outcome = GetLastError();
    } else {
        *outcome = reply.echo.Status;
    }
    IcmpCloseHandle(icmp);
    return 0;
}

/* An attempt to change the network rule as the caller: the rule's filter
 * for outgoing IPv4 connections deleted, its access list replaced by one
 * that gives everyone every right, or a filter, one that does nothing,
 * added in the rule's sub-layer.  Each is made in a transaction that is
 * never committed, so that the rule is as it was whatever the engine
 * answers.  0 where the attempt was made, with the outcome the engine's
 * answer: 0 where it would have been done, the error otherwise. */
unsigned long nova_test_net_change(int kind, unsigned long *outcome)
{
    HANDLE engine = NULL;
    PSECURITY_DESCRIPTOR everyone = NULL;
    PACL list = NULL;
    BOOL present = FALSE;
    BOOL defaulted = FALSE;
    FWPM_FILTER0 added;
    UINT64 id = 0;
    unsigned long error = FwpmEngineOpen0(NULL, RPC_C_AUTHN_WINNT, NULL, NULL,
                                          &engine);
    if (error != 0) {
        *outcome = error;
        return 0;
    }
    error = FwpmTransactionBegin0(engine, 0);
    if (error != 0) {
        *outcome = error;
        FwpmEngineClose0(engine);
        return 0;
    }
    if (kind == CHANGE_DELETE) {
        *outcome = FwpmFilterDeleteByKey0(engine, &rule_filter_key);
    } else if (kind == CHANGE_SECURITY) {
        if (!ConvertStringSecurityDescriptorToSecurityDescriptorW(
                L"D:(A;;GA;;;WD)", SDDL_REVISION_1, &everyone, NULL)
            || !GetSecurityDescriptorDacl(everyone, &present, &list,
                                          &defaulted)) {
            error = GetLastError();
        } else {
            *outcome = FwpmFilterSetSecurityInfoByKey0(
                engine, &rule_filter_key, DACL_SECURITY_INFORMATION, NULL,
                NULL, list, NULL);
        }
    } else {
        memset(&added, 0, sizeof added);
        added.filterKey = added_filter_key;
        added.displayData.name = L"nova-nix network rule test";
        added.flags = FWPM_FILTER_FLAG_DISABLED;
        added.layerKey = connect_v4_layer;
        added.subLayerKey = rule_sublayer_key;
        added.weight.type = FWP_UINT8;
        added.weight.uint8 = 1;
        added.action.type = FWP_ACTION_PERMIT;
        *outcome = FwpmFilterAdd0(engine, &added, NULL, &id);
    }
    FwpmTransactionAbort0(engine);
    FwpmEngineClose0(engine);
    if (everyone != NULL) {
        LocalFree(everyone);
    }
    return error;
}

#else

unsigned long nova_test_net_tcp(const char *host, const char *port,
                                unsigned long *outcome)
{
    (void)host;
    (void)port;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_udp(const char *host, const char *port,
                                unsigned long *outcome)
{
    (void)host;
    (void)port;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_listen(unsigned long *port, void **handle)
{
    (void)port;
    (void)handle;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_listen6(unsigned long *port, void **handle)
{
    (void)port;
    (void)handle;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_listen_close(void *handle)
{
    (void)handle;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_resolve(const char *name, unsigned long *outcome)
{
    (void)name;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_impersonating(int kind, int socket_first,
                                          const char *host, const char *port,
                                          unsigned long *outcome)
{
    (void)kind;
    (void)socket_first;
    (void)host;
    (void)port;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_restricted(const wchar_t *command,
                                       const wchar_t *group,
                                       unsigned long *exit_code)
{
    (void)command;
    (void)group;
    (void)exit_code;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_container(const wchar_t *url, int less_privileged,
                                      unsigned long *exit_code)
{
    (void)url;
    (void)less_privileged;
    (void)exit_code;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_own(int ipv6, unsigned long *outcome)
{
    (void)ipv6;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_accepts(void *handle, unsigned long *outcome)
{
    (void)handle;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_datagram(int kind, unsigned long *outcome)
{
    (void)kind;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_echo(const char *host, unsigned long *outcome)
{
    (void)host;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

unsigned long nova_test_net_change(int kind, unsigned long *outcome)
{
    (void)kind;
    (void)outcome;
    return NOT_ON_WINDOWS;
}

#endif
