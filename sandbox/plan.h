/*
 * The plan nova-nix-sandbox carries out, as Nix.Builder.Sandbox renders it,
 * parsed without IO.  It is portable C, so the test suite links it too and
 * checks it against the plans the renderer writes.
 *
 * After the header the plan holds tokens, each its length in decimal, a
 * colon, that many bytes and a NUL, so a token's bytes cannot end it early
 * or start another.  The tokens are keys and their values in one fixed
 * shape.  The first is backend, naming the backend the plan is for; the
 * rest are that backend's:
 *
 *   linux: root, build-dir, dev-shm-size, sandbox-uid, sandbox-gid,
 *   host-uid, host-gid, network, drop-groups, system-calls,
 *   new-privileges and personality, each once and in that order, where a
 *   network of pasta is followed, before drop-groups, by pasta, the count
 *   of pasta's command line and that many tokens, which are the line; then
 *   any number of binds;
 *
 *   darwin: build-dir, profile, build-uid and build-gid, each once and in
 *   that order, then any number of params, each a name and its value;
 *
 *   windows: build-dir, token, slot-sid, command-line and container, each
 *   once and in that order, then memory-cap, once, or not at all for a plan
 *   that puts no limit on a process's memory;
 *
 * then, for any of them, any number of environment entries.
 */

#ifndef NOVA_NIX_SANDBOX_PLAN_H
#define NOVA_NIX_SANDBOX_PLAN_H

#include <stddef.h>

/* The first line of every plan; a plan of another version is refused.  The
 * version covers the channels around the plan too, so that a helper and a
 * nova-nix that do not agree on them never run a build. */
#define PLAN_VERSION_LINE "nova-nix-sandbox-plan 9\n"

/* The backend a plan is for, named as the OS that backend runs on. */
enum plan_backend {
    PLAN_LINUX,
    PLAN_DARWIN,
    PLAN_WINDOWS
};

/* The network namespace a Linux build runs in. */
enum plan_network {
    /* One of its own, its loopback interface brought up. */
    PLAN_NETWORK_PRIVATE,
    /* The host's. */
    PLAN_NETWORK_HOST,
    /* One of its own, which pasta connects to the host's network. */
    PLAN_NETWORK_PASTA,
    /* One of its own, with no interface brought up. */
    PLAN_NETWORK_UNCONNECTED
};

struct bind {
    const char *target;
    const char *source;
    int read_only;
    int optional;
    int canonical;
};

struct plan {
    enum plan_backend backend;
    const char *build_dir;

    /* Linux's.  The builder runs as SANDBOX_UID and SANDBOX_GID in its
     * user namespace, which map to HOST_UID and HOST_GID outside it: a
     * build user's ids, or the invoking user's. */
    const char *root;
    const char *dev_shm_size;
    unsigned long sandbox_uid;
    unsigned long sandbox_gid;
    unsigned long host_uid;
    unsigned long host_gid;
    enum plan_network network;
    int require_drop_groups;
    int filter_syscalls;
    int allow_new_privileges;
    int personality_32_bit;
    struct bind *binds;
    size_t bind_count;

    /* pasta's command line, for a network of pasta, NULL-terminated: its
     * program, then its arguments, to which the helper adds the build's
     * namespaces. */
    char **pasta_argv;
    size_t pasta_argc;

    /* Darwin's: the profile's text; the build user the builder runs as,
     * when AS_BUILD_USER is set, which a plan gives as "-" for both ids
     * otherwise; and the profile's parameters as
     * sandbox_init_with_parameters takes them, each name followed by its
     * value, the whole NULL-terminated. */
    const char *profile;
    int as_build_user;
    unsigned long build_uid;
    unsigned long build_gid;
    const char **parameters;
    size_t parameter_count;

    /* Windows's: the value of the helper's handle to the primary token of
     * the build slot's account, which the process that started the helper
     * duplicated into it, that account's SID in its S-1-... form, the
     * builder's command line as CreateProcess reads one, the SID of the
     * less privileged AppContainer the token is of, in its S-1-15-2-... form,
     * or NULL for a token of none, which a plan gives as "-", and, when
     * MEMORY_CAPPED is set, the most memory, in bytes, each process of the
     * build may commit. */
    unsigned long token_handle;
    const char *slot_sid;
    const char *command_line;
    const char *container_sid;
    int memory_capped;
    unsigned long long memory_cap;

    /* NAME=VALUE entries, NULL-terminated, for the builder's execve, or
     * on Windows its environment block. */
    char **environment;
    size_t environment_count;
};

/* Parse the LENGTH bytes of tokens at BYTES into PLAN, whose strings point
 * into BYTES.  Answers 0, ENOMEM, or EINVAL for tokens of any other shape,
 * a token holding a NUL among them, since each is used as a C string.  On
 * failure nothing is left to release. */
int plan_parse(char *bytes, size_t length, struct plan *plan);

/* Release what a parsed plan holds, apart from the bytes it points into. */
void plan_release(struct plan *plan);

#endif
