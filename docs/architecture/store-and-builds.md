# The store and builds

The store holds every package as an immutable path named by a hash, and a
database of which paths are valid and what each refers to. To realise a
derivation is to make its outputs valid there: each output a binary cache holds
is downloaded, and the rest are built.

Both follow upstream Nix closely enough to share its store paths, its binary
caches and its daemon protocol. So what nova-nix computes can be checked
against upstream byte for byte, and on Linux and macOS it downloads what
cache.nixos.org has built.

## Store paths

A store path's hash is fixed before anything is built, by what the path will
hold or by how it will be made:

| Path | Named by |
| --- | --- |
| A `.drv` file, or a file `builtins.toFile` writes | its contents and references |
| A source tree | the hash of its NAR, the archive format Nix serializes a tree to |
| An output of a fixed-output derivation, such as a download | the hash the derivation declares |
| An output of any other derivation | a hash of the derivation's own rendering, with each input derivation replaced by that input's hash, as upstream does |

The paths of the last kind depend on everything under the derivation, so one
path that matches upstream's checks a whole closure.

The store directory is part of the string that is hashed, and nova-nix always
hashes `/nix/store` there, whatever directory the store is in and on every
platform. Expressions see `/nix/store/...` too. So a derivation has the same
paths on Windows as on Linux, wherever each store is. The exception is a source
tree copied from outside the store that holds executable files, which Windows
reads as not executable ([Windows](windows.md#the-executable-bit)).

The store's real directory is spelled only where a path meets the machine: a
file opened, a builder started, a database row, a path printed.

Hashing the real directory instead would give every store location its own
paths, and a Windows store none of anyone else's. The cost of hashing
`/nix/store` is in the bytes of an output. A builder is told its paths under
the store's real directory and may write that directory into what it makes. So
a build in a store away from its platform's directory can make an output that
differs from upstream's at the same path.

## The database

The database is SQLite, with upstream's tables:

- a row for each valid path, with its NAR hash and size, its deriver, its
  signatures and its content address
- a row for each reference
- the outputs of each valid derivation

It lives inside the store directory, in `.nova-nix/`, so a store is one
self-contained directory, and `--store` can put one anywhere. A row names its
path under the directory the store was opened at, so a store moved away from
where it was made is refused when it is opened rather than read as empty.

A path is valid when it has a row, and the order of writes keeps that
honest. A tree is complete on disk, with its metadata made canonical,
before its row is written, and a delete removes the row before the tree.
A tree with no row is debris, which the collector removes; a row with no
tree would be believed.

nova-nix has no rows for the paths upstream Nix registers in its own database,
and would take each of them for debris. So every operation that could replace
or delete a path refuses, before it touches anything, a store directory that
upstream's database also manages. So does the optimisation, which would link
none of those paths' files.

## Realisation

Outputs are asked for before inputs. A package a cache holds brings in
only what it refers to, never what it was built from.

A build first writes the whole closure of `.drv` files evaluation recorded,
then reads the graph back from the store and orders it, refusing a cycle. Each
derivation is then taken as upstream's goals take it:

- Each output asked for is substituted on its own, so those a cache holds
  arrive though another has to be built, and the build leaves them as the store
  holds them.
- A substituted path's references, as the cache that serves it declares them,
  are realised before the path itself, so the store holds the closure of every
  path at every step.
- A derivation is built only once its inputs are realised.

A cache that lacks a path is told apart from one that fails, as upstream tells
them apart:

- What no cache holds is built.
- A cache that opened and then fails a query is reported, and the caches after
  it are asked. The failure of the last cache stops the build, unless
  `fallback` is on.
- A path the caches offer and none of them delivers stops the build too, unless
  `fallback` is on.

A derivation that sets `allowSubstitutes = false` is built even when a cache
holds it, unless `always-allow-substitutes` is on. With `substitute` off every
derivation is built, with no cache asked.

These decisions are pure. Every effect they need, from asking a cache to
running a build, is a field of a record, so the decision logic runs in
tests over a fake cache and store, and the builder supplies the real
effects.

## Substitution and trust

The caches come from the `substituters` setting: cache.nixos.org and its key on
Linux and macOS, as upstream's default is, and cache.novavero.ai and its key on
Windows.

A command opens every cache the first time it needs one, reading each cache's
`nix-cache-info` for its store directory and priority. It keeps what it found
for the rest of the command, or of a daemon connection. A cache that cannot be
opened is dropped with a warning, and what no other cache holds is built;
[Realisation](#realisation) says what happens when one fails after it opened.

Two things vouch for what arrives:

- The narinfo, the file that describes a path, must carry a signature a trusted
  key verifies, unless its content address makes the path or `require-sigs` is
  off. As upstream does, a key is trusted for any cache, not bound to one.
- The NAR hash binds the bytes to that narinfo.

The NAR streams from the cache through decompression, hashing and unpacking in
one bounded pass, and its hash and size are checked against the narinfo's. The
tree on disk is then serialized and checked again before the path is registered
with the references the narinfo declares.

A path is fetched under its own lock, taken before anything is deleted
or downloaded and held until its row is committed. Validity is checked
again once the lock is held, so a path another process finished in the
meantime is adopted rather than fetched twice.

What a build or a substitution is planned to substitute is fetched before its
[realisation](#realisation) starts, up to `max-substitution-jobs` paths at once,
each once every path it references is valid. No fetch begins after one has
failed, and none is made of a path whose lock is held, of an output of a
derivation to be built, or of what references any of these. A check, and a plan
of a single path, fetch nothing first. The realisation takes what is left, and
input sources, one at a time, and tries a failed path again. A failed download is
reported before the next cache is tried, and the last cache's by the realisation.
The plan asks the caches about many paths at once, those wanted and then those
they need, until a query fails; with `fallback` set, a path whose last cache
fails counts as not offered, and the plan goes on. What the caches answered about
a path, a failure included, answers the realisation the first time it asks.

The narinfo and NAR formats and the signatures come from
[nova-cache](https://github.com/Novavero-AI/nova-cache/blob/main/README.md), the
library nova-nix shares with the cache server. nova-nix keeps no
narinfo cache on disk, so every command reads each cache's
`nix-cache-info` again.

## Building a derivation

A derivation whose inputs are valid is built under the locks of all its
outputs, taken in one fixed order so that two processes building the
same derivation cannot each hold a lock the other waits for. Validity is
checked again under the locks, and outputs another process built are
adopted.

### The build directory

The build gets a directory of its own in the store's state directory, named for
its first output's hash and open to the user nova-nix runs as alone. The call
that makes it fails if anything already has the name. The first output's lock
keeps the name to one build at a time, so anything found there was left by a
build that was killed or kept by `keep-failed`, and is removed.

In `/tmp` the name would be one any local user could create first. Under the
state directory it is open to no one the store is not, since whoever can write
there can already rewrite the database.

### The builder's environment

The builder starts with the derivation's environment and the standard build
variables, so a build does not depend on the shell that started it. Of
nova-nix's own environment it gets nothing but the variables a fixed-output
derivation lists in `impureEnvVars`, and on Windows the few the system needs.
Its store paths are rewritten to the store's real directory.

On Linux and macOS the environment is upstream's, sandboxed or not. It is set
in this order, and a later variable wins over an earlier one:

1. `PATH` (`/path-not-set`), `HOME` (`/homeless-shelter`), `NIX_STORE` and
   `NIX_BUILD_CORES`
2. the derivation's own variables
3. the build directory's variables (`NIX_BUILD_TOP`, `TMPDIR`, `TEMPDIR`,
   `TMP`, `TEMP` and `PWD`) and, for a fixed-output derivation,
   `NIX_OUTPUT_CHECKED` (`1`)
4. a fixed-output derivation's `impureEnvVars`
5. `NIX_LOG_FD` (`2`) and `TERM` (`xterm-256color`)

No `SOURCE_DATE_EPOCH` is set. A builder's first argument is the base name of
its program.

A build that shares the host's filesystem, which is every build but a Linux
sandbox's, is refused before it starts while `/homeless-shelter` exists. It
would otherwise see the host's home directory settings. The error is `home
directory "/homeless-shelter" exists; please remove it to assure purity of
builds without sandboxing`.

On Windows the derivation's variables win over every standard one, and
`SOURCE_DATE_EPOCH` is `315532800`.
[Windows](windows.md#the-builders-environment) lists the rest.

### The system a derivation is for

A derivation runs directly when its system is nova-nix's own or one
`extra-platforms` names. For any other system it is refused unless
`--exec-wrapper` names a launcher for it.

### The build log

A builder's standard output and standard error reach the build log together, a
line at a time.

A line that begins with `@nix ` is treated apart:

- If it is a JSON object, it is a message for the logger, as it is to upstream,
  and no line of the build log or of the tail a failed build reports. A `msg`
  is shown at its level up to info, the text of a file transfer's `start` is
  shown, and the other actions are read and ignored.
- If it is not a message upstream can read, it is reported, and is a line of
  the build log as well.

### Time limits

A builder that has run for `timeout` seconds, or written nothing to its log for
`max-silent-time` seconds, is killed with everything it started:

- its process group and, when it runs as a build user, every process of that
  user
- its sandbox
- on Windows, its job or its build slot's processes

Its build fails with `timed out after N seconds`, as upstream's does, and a
command exits from it with status 101. A builtin, which runs in nova-nix's own
process, is not held to either limit.

The clocks start once the builder's process has started, or once the sandbox
helper has set the sandbox up and said so, as upstream's start once its child
has set it up. Any bytes the builder writes to its log start its silence over
from the moment they are read, as upstream's worker counts them. So the time a
slow logger takes to take them counts, and what the builder wrote meanwhile is
read as output before its silence is looked at again.

On Windows outside the sandbox both limits hold until the log has ended and the
builder's own process has exited, whichever is later. Then its job is ended, so
a process the builder left running ends, as upstream ends a build's leftover
processes.

The build goes on only once every process of the job has exited, however it
ended. The job's count of its processes does not show that. A process leaves
the count as it begins to exit, before its handle is signalled, which Windows
does only once the process has closed every handle it held.

### The outputs

When the builder exits, each output is scanned for references by the
32-character hash of each path it may refer to, which finds a reference however
the build spelled the store directory. The outputs are ordered so that each
follows those it refers to, and a cycle among them fails the build.

Each output is made canonical and, for a fixed-output derivation, checked
against the declared hash. All of them are registered together in one
transaction, each signed with the key in every file `secret-key-files` names,
as upstream Nix signs what it builds. A failure or an interrupt before then
removes what the builder wrote.

### Builtin builders

A derivation whose builder is `builtin:fetchurl`, `builtin:fetchzip`,
`builtin:unpack` or `builtin:buildenv` runs in nova-nix's own process, not in a
sandbox.

Such a builtin could read whatever that process can. So the two that read files
read only the closure of the derivation's inputs, resolving each path one link
at a time, whether the sandbox is on or off. Each builtin creates its output
exclusively, so an entry that appears at the output's path first fails the
build rather than being written through.

## The sandbox

`sandbox` is on by default on Linux, as upstream's is, and in a Windows
process that can start one as another account, as the installed service can.
Elsewhere it is off.

### On Linux

A sandboxed build runs in new user, mount, PID, IPC and UTS namespaces, with a
root holding only the closure of its inputs, the paths `sandbox-paths` binds
and its build directory. It gets a network namespace with nothing but loopback
unless the derivation is fixed-output, since a fixed-output build is checked by
its hash and a download needs the network.

### The network of a fixed-output build

Where `pasta-path` names the `pasta` program, from passt, a fixed-output build
gets a namespace of its own too, which `pasta` connects to the host's network.
It is by default the `pasta` a Linux release archive carries, where the
`/dev/net/tun` device `pasta` needs opens. With `pasta-path` empty, as it is by
default without either, the build shares the host's network namespace, as
upstream's does. A build whose `pasta` cannot run fails, as it does where only
root may open the device and builds run as build users.

With `pasta`, the build reaches what a process of `pasta`'s user reaches,
through the sockets `pasta` opens for it, and its `/etc/resolv.conf` names
`pasta`'s DNS forwarders in place of the host's nameservers. They forward to the
first IPv4 and the first IPv6 nameserver the host's file names, and to no other.
The build has IPv6 where the host's kernel does. It ends up to a second after
its builder, since `pasta` looks once a second whether the build has ended.

What the host's namespace holds besides is out of reach: the host's interfaces
and routes, and the abstract Unix sockets of host processes. A host process
cannot reach such a socket in the build either. Where `pasta-path` is set and
the host has no `/dev/net/tun`, such a build reaches no network at all.

`pasta` runs with its defaults, as Lix's does, so three ways between the build
and the host stay open:

- The build reaches the host's loopback at its gateway.
- A port a host process listens on is forwarded from the build's loopback to
  the host's (`-T auto` and `-U auto`).
- A port the builder listens on is bound by `pasta` on every address of the
  host, on all its interfaces, and forwarded into the build (`-t auto` and
  `-u auto`). So another machine that reaches the host can connect to it, as it
  can to a builder in the host's namespace that listens on every address.

`--no-map-gw`, `-t none`, `-u none`, `-T none` and `-U none` would close those,
which nova-nix does not give it.

### How the helper runs pasta

The helper starts `pasta` as the build's user once the namespaces are made. It
runs the builder once `pasta` has configured its interface, which `pasta` says
by writing its process ID to its standard error, a pipe the helper reads. A
`pasta` that ends first, or that has not configured the interface within two
minutes and is ended, fails the build. The error gives the step that failed or
how `pasta` ended, and what `pasta` and the helper wrote before it.

The helper keeps a process of its own in the build's namespaces. `pasta` is
given the build's network namespace by its path in that process's `/proc`
directory, as `pasta` joins any process's, and ends on its own within a second
of that process's end. The process has no capabilities, so `pasta` sees it end
even where nothing reaps it, as when the helper is killed and its orphans go to
an init that does not reap them.

The build's user namespace is `pasta`'s standard output, since `pasta` opens
the user namespace before it has joined any, and a build user may not open
another process's in a namespace root made.

Once the builder has ended, the helper ends `pasta` by ending the process it
kept, and signals `pasta` only where it has not ended five seconds later.
Ubuntu's AppArmor profile for `pasta`, which covers the one it installs and not
one a release archive carries, takes signals only from unconfined processes and
from `pasta` itself. A helper under a profile of its own, which making the
namespaces takes on Ubuntu, is neither. Ubuntu's profile lets `pasta` open those
namespaces and the pipe, so a host needs no rule beyond the helper's own.

Where the builder runs all the same, what `pasta` warned of is in the build
log. Where `pasta` ends during the build, or does not end once the builder has,
the helper notes there how far it got, when, and how it ended.

### On macOS

A profile of macOS's sandbox holds the build to reading its inputs and
`sandbox-paths`, writing its outputs and build directory, and reaching the
network only when it is fixed-output or asks for local networking.

### The sandbox helper

Either sandbox has to be set up inside the process that becomes the builder,
between its creation and the exec of the builder. nova-nix cannot run code
there: GHC's process library offers no hook between fork and exec, and a child
forked from GHC's threaded runtime may make only async-signal-safe calls before
it execs. So a small C program, `nova-nix-sandbox`, does it.

nova-nix starts the helper with an empty environment, so the dynamic loader
reads nothing the derivation set, and sends it the build's plan on its standard
input. The helper reports a step that fails as one record on its standard
output. It writes a line on the build log once the sandbox is set up, just
before the builder runs, which starts the build's clocks and is not logged.
Nor is what it writes on the log before that line, but for `pasta`'s warnings:
upstream logs such lines only at debug verbosity.

A build whose sandbox could not be set up gives those lines in its error, after
the step that failed. A helper that ends before the line with no step reported,
as one does on a profile macOS's sandbox refuses, fails the build with
upstream's error for a child that ends so, which gives them too.

The helper keeps its standard input open as a lifeline: when nova-nix closes
it, by ending or by dying, the builder is killed.

On Linux it works the other way too. The lifeline there is a Unix socket, on
which the helper hands nova-nix a pidfd for the builder before the builder
runs. Once the helper has gone, killed or not, nova-nix ends the builder
through the pidfd and waits until it has ended. A kernel before Linux 5.3 has
no pidfds, and an older container may refuse them. There a builder that clears
its parent-death signal outlives a helper that is killed.

### Where a sandbox cannot be made

A Linux system that cannot make the namespaces builds unsandboxed after a
warning, or refuses with `sandbox-fallback` off. Ubuntu is such a system for an
unprivileged user, unless an AppArmor profile with a `userns` rule covers
`nova-nix-sandbox`. On macOS a sandbox that cannot be made fails the build, as
upstream's does.

A sandboxed build as root with no build users is refused outright, since the
builder would run as root.

### What every Linux builder is held to

Every Linux builder that is a program is held to upstream's four protections,
in the sandbox or out of it:

- It gains no privileges by running a setuid program, unless
  `allow-new-privileges` is set.
- A seccomp filter, which `filter-syscalls` turns off, refuses the system calls
  listed below.
- Where the kernel's Landlock can refuse it, from Linux 6.12, it cannot connect
  to the abstract Unix sockets of processes outside the build. An unsandboxed
  build, or a fixed-output one with `pasta-path` empty, otherwise shares a
  network namespace with those. An unsandboxed build with
  `allow-new-privileges` set goes without this, unless nova-nix runs as root.
- It has the personality of the derivation's system, 32-bit for an `i686-linux`
  one on x86_64, and its addresses are not randomised.

The filter refuses:

- the `chmod` calls that make a file setuid or setgid
- the `getxattr`, `setxattr` and `listxattr` calls, so the builder takes the
  filesystem for one without extended attributes
- the three calls that reach the kernel's keyrings, which upstream's filter
  allows: a builder that runs as the invoking user owns that user's keyrings
  and could read the keys they hold

Where nothing takes the filter, every build fails until `filter-syscalls` is
off, as upstream's do. qemu's user-mode emulation, which runs a container made
for another processor, is such a place.

`cbits/nn_protect.c` puts the protections on the process that becomes the
builder, in the helper for a sandboxed build and in nova-nix's own child for
any other. The filter is a constant table in that file and not one libseccomp
builds, because nova-nix's own child, forked from GHC's threaded runtime, may
take no memory before it executes.

### On Windows

A process that can start one as another account runs each build through the
helper as a build account, and a sandboxed one in a container of its own ([the
Windows sandbox](windows-sandbox.md)). Any other process runs a build as its
own user, in a job object with no sandbox
([Windows](windows.md#how-a-build-runs)).

## Build users

nova-nix running as root on Linux or macOS builds as the members of
`build-users-group`, `nixbld` by default, as upstream does, so that a builder
can change neither the store nor another build.

Each build takes a free member from the pool of locks in upstream's state
directory, which upstream's daemon locks too, so the two never run two builds
as one user. Every process of the member is killed before the build and again
after it, so nothing a builder leaves behind outlives its build or reaches the
next one. An output must belong to the member before it is made root's and
read-only.

The Windows service builds as the members of two groups, one of them for
fixed-output builds ([Build slots](windows-sandbox.md#build-slots)). Anyone
else builds as themselves.

## Garbage collection

A root keeps a store path and everything it refers to. The collector removes
the rest, and runs only when asked.

### Roots

`build` links its output from `./result` and records the link under the store's
`.nova-nix/gcroots/auto` as a regular file named by the SHA-256 of the link's
path. A regular file can be written on every platform the store runs on, where
a symbolic link on Windows needs Developer Mode or elevation. A record whose
link is gone is removed by the next collection.

A link that the collector cannot look at is not gone. Where the system refuses
the look, or the Windows service does not have the link's drive, since Windows
gives each sign-in its own drive letters, the collection reports the record and
leaves it. The path is collected all the same, since only the link says which
path it is. Where the look fails in another way, the collection ends before it
deletes anything, and names the record and the link.

The Windows service has no access to a user's own folder, and a right to read
every file would give it far more than a collection needs. So whoever makes a
link through the service lets it read that link alone ([What the install
makes](../reference/store.md#what-the-install-makes)). It cannot read a link
that another program puts in the place of that one.

A record can name a file in place of a link. The file is empty, and its own name
is the name of the store path it keeps, such as `HASH-cmake-4.5.0`. Making it
takes no right to make links, and it keeps its path even where the collector may
not look at it.

For a store at `/nix/store`, the roots upstream's clients keep under
`/nix/var/nix` count too. The collector keeps no roots for files a running
program has open, and does not keep a live output's `.drv`.

### What a collection removes

The collector walks the references in the database from the roots, and then:

1. It removes every path it did not reach, one at a time, referrers first: its
   row and with it the path's lock file, and then its tree.
2. It removes anything else in the store directory that no row names, but for
   `.nova-nix`, `.links` and a live path's lock file.
3. It removes each file in `.links` that no path uses any more, as upstream's
   does.

A registered path keeps its lock file, where upstream deletes it once the path
is valid, so a collection names and counts none of those. It names and counts
the lock file a failed build left beside the output it did not make, as
upstream's does. On Windows the lock files are in `.nova-nix\locks`, and a
collection removes that one too without naming or counting it.

A collection that stops at the byte limit a daemon client gave leaves the paths
past it valid and on disk. The exception is the rest of a cycle of dead paths
it stopped in, whose rows go with the cycle's and whose trees the next
collection removes.

### When a collection runs

A collection runs only while no other process has the store open, and a process
that opens the store during one waits. Every open store handle holds a
store-wide lock shared, and the collector takes it exclusively. That is coarser
than upstream's collector, which keeps a socket through which running writers
register roots with it. No other process writes during a collection here, so
none needs one.

One process collects a store. The daemon holds `daemon.lock` in the store's
`.nova-nix` directory while it runs, and a command's collection or delete
beside it is refused, so the user collects through the daemon.

Inside the daemon every request that writes holds a gate shared and a
collection holds it exclusively. So a collection runs when no write is in
flight, a write that arrives during one waits for it, and an upload holds the
gate from its beginning to its end.

A request that reads a store file, a path's NAR or a derivation's outputs,
holds the gate too. A file held open can make the sweep's removal fail on
Windows, and a tree deleted while it is streamed can leave a NAR partial. A
request that only queries does not take the gate, and may see a path a running
collection then deletes.

A collection that finds another process with the store open lets the gate go
and asks again after a few seconds, so no client waits behind another process.
It stops asking once its client has gone. The derivations and outputs a request
was asked to realise are temporary roots of its connection before it ends, so a
collection keeps them and their closures.

## Optimisation

`store optimise` replaces each file of a valid path that holds the same bytes
as another by a hard link to one copy, as upstream's `nix-store --optimise`
does. With `auto-optimise-store` each path is optimised once it is registered.

The copy has a name in the store's `.links` directory, the nix-base32 SHA-256
of the file's NAR, so an executable file is linked only to an executable copy
and a plain file only to a plain one. A new name of the copy is made beside the
store's paths and renamed over the file, so the file is never missing, and its
directory is made canonical again after.

A collection counts the bytes of a file it removes a name of as freed where the
file has one name or two just before, as upstream's counts them. The second is
taken to be its copy in `.links`, which the collection then removes. So a file
another path still shares counts for nothing.

On Windows the links are made through the handles of the file and of the
directory. Only the store's keeper and administrators can change `.links`, as
only they can change `.nova-nix`, so no build account can put a file in it.

## The daemon

A user who cannot write the store reaches it through `nova-nix daemon`, which
owns the store and adds, builds and substitutes for its clients. It speaks
upstream's worker protocol, over a Unix socket at upstream's path on Linux and
macOS and over a named pipe on Windows, and a nova-nix command can go through
upstream's daemon as well as its own. On the wire every path is named under
`/nix/store`, wherever the store's files are.

On Windows the installed service runs a program for every client, as a build
account, and a daemon run in a console only for a client `trusted-users` names.
Neither runs a builtin that decodes data the client supplies for a client that
setting does not name ([Windows](windows.md#the-daemon-and-the-service)).

A command does not hold an open store. It runs over a record of what it asks of
a store, so the same command runs against a store in a directory, a store
reached through a daemon, or a fake in tests.

Which one a command gets follows upstream's `store` setting: `--store`, else
the `store` setting, else `NIX_REMOTE`, else `auto`. `auto` opens the store
directly when the process can write its state directory, and otherwise goes
through the daemon when something is at the daemon's address. On Windows it
starts nova-nix's service where the service is stopped.

Collection, deletion and listing the roots go through the daemon too, which
collects as upstream's daemon does.

The daemon's encoding is tested against upstream's own worker-protocol
test data, the bytes upstream's serializer tests read and write.

## Profiles and develop

A profile is a link to its current generation, and each generation a link to a
store path holding the packages' files linked into one tree and a
`manifest.json`, in upstream's layout. A generation is not a derivation: its
tree is added to the store as a content-addressed path whose references are its
packages.

A change makes the new generation's path first, then takes the profile's lock,
and starts again if the profile moved meanwhile. So two changes at once cannot
both build on one manifest and lose what the earlier one added.

`develop` and `print-dev-env` capture a derivation's build environment as
upstream does. They build a copy of the derivation whose builder runs
upstream's `get-env.sh`, which sources the standard environment's setup and
writes bash's variables and functions as JSON. `develop` then starts a shell
with that environment, and `print-dev-env` prints it. They need a derivation
whose builder is bash. On Windows the shell is that builder
([Windows](windows.md#shells-and-bash) says more).

## Checked against upstream

Besides the derivation paths the [evaluator](evaluator.md) is checked on, CI's
[Parity workflow](../../.github/workflows/parity.yml) holds these parts to
upstream on Linux:

- `instantiate` must print the lines `nix-instantiate` prints, and
  `derivation show` the JSON upstream's prints.
- Upstream Nix must download from a cache that `push` writes under the key that
  signed it, and refuse it under another.
- A profile must go through the generations upstream's does, step for step, and
  `builtin:buildenv` must make the tree upstream's makes.
- `print-dev-env` and `develop` must capture, print and enter the same
  variables, arrays and functions upstream's do for a derivation of nixpkgs'
  stdenv, with and without structured attributes.
- A build that fails must exit with the status upstream's does, whether its
  builder failed, its fixed output has another hash or a check found an output
  different. So must an evaluation whose import from derivation fails to build.
- Upstream's client must add a file through nova-nix's daemon at a socket path
  too long for a socket address. A socket whose file name alone is too long
  must be refused, to a client and to a daemon, in the words of the newest
  release the parity jobs pin.

[nova-nix and upstream Nix](../concepts/upstream-differences.md#how-it-is-checked)
says how the parity jobs are pinned.

## Where to read more

- [Windows](windows.md): how the store and builds work there.
- [The store](../reference/store.md): choosing a store directory and
  setting one up on each platform.
- [Daemon reference](../reference/daemon.md): whom a daemon admits and what it
  does for them.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli):
  every command, flag and setting, the store's among them.
- [The API reference](https://novavero.ai/docs/nova-nix/reference/): the
  store, builder, substituter and daemon modules.
