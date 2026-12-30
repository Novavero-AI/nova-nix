# nova-nix and upstream Nix

nova-nix is a separate implementation of Nix for Windows, macOS and Linux,
written in Haskell. This page calls the C++ program most people run upstream
Nix. It says what nova-nix is held to, how CI checks it, and where nova-nix
differs.

## What nova-nix matches

Upstream Nix is the specification for everything you can observe. nova-nix is
held to it in five places:

- **Expressions.** An expression gives the same value, or fails with the same
  message, as it does in upstream Nix, unless it uses what
  [nova-nix does not implement](#what-nova-nix-does-not-implement).
- **Derivations and store paths.** A derivation has the `.drv` path and the
  output paths upstream Nix computes. A path's hash covers the hashes of the
  derivation's inputs, so one matching derivation path vouches for a whole
  closure. Paths are hashed as `/nix/store/...` wherever the store is, so a
  derivation has the same paths on every platform. [Windows](#windows) has two
  exceptions.
- **The binary cache format.** nova-nix reads the narinfo and NAR files a
  cache serves, and their signatures, so on Linux and macOS it downloads what
  cache.nixos.org has built. `push` writes a directory cache that upstream Nix
  downloads from.
- **The daemon protocol.** `nova-nix daemon` serves clients that speak
  upstream Nix's worker protocol, and a nova-nix command can go through a
  daemon of upstream's.
- **What you see.** `eval` prints a value as `nix-instantiate --eval` does, and
  an output of a flake as `nix eval` does. `derivation show` prints the JSON
  that `nix derivation show` prints. A profile keeps its generations as
  `nix profile` does. A failed build exits with status 100, 101, 102 or 104 as
  upstream's worker gives. Settings come from `nix.conf` and `NIX_CONFIG`.
  nova-nix uses upstream's wording for the errors and warnings it shares.

Upstream's releases do not always agree. Where they differ, nova-nix follows
the newest of the releases the parity jobs pin, in behaviour and in messages. A
few cases still follow an older one, such as the quotes around the path in some
build refusals.

For example, `"${./link}"` copies a symlink into the store as the link from
2.34.9, where 2.24.9 copied what the link points to, and nova-nix copies the
link. The [changelog](../../CHANGELOG.md) says where behaviour differs from
upstream's.

## How it is checked

CI runs upstream Nix beside nova-nix. The
[Parity workflow](../../.github/workflows/parity.yml) installs a pinned release
of upstream Nix on Linux, the one place a real Nix exists to compare with, and
has both programs evaluate the same pinned nixpkgs tree. It runs three
pairings of a Nix release and a nixpkgs tree: the oldest held, the 26.05
channel, and the newest of both.

Its main check is
[`drvpath-cases.txt`](../../.github/parity/drvpath-cases.txt), a list of
packages from the pinned trees, a NixOS system, cross-compiled packages and
macOS packages. Each case fails unless nova-nix's derivation path equals
upstream's byte for byte.

[`eval-cases.sh`](../../.github/parity/eval-cases.sh) runs smaller expressions
through both programs, and a difference fails the pairing on its own and names
the expression. It runs in every pairing whose nova-nix build succeeded,
whether or not the derivation path cases passed.

Other steps compare:

- the lines `instantiate` prints and the JSON `derivation show` prints
- the derivation graph of the nova-pkgs package set
- a profile's generations
- the build environment `print-dev-env` captures and `develop` enters
- the store paths `store add` and `store add-fixed` add files at
- how `flake:` entries of the search path that carry a `narHash` are answered
- which builds succeed, and the status a failed one exits with
- what `store gc`, `store delete` and `store optimise` leave in a store and
  print
- a daemon's socket at a path too long for a socket address
- a cache that `push` writes, which upstream Nix must download from under the
  key that signed it and refuse under another

Both programs run as they are installed, nova-nix from the tree a Linux release
archive holds, so each builds in its own sandbox.

The [scoreboard](../../.github/workflows/scoreboard.yml) measures the same
agreement over all of nixpkgs. It walks each pinned tree with both programs and
counts the packages nova-nix evaluates and, of those, the ones whose derivation
path is upstream's. It is a measurement and not a gate: it runs when
dispatched, or when a change to the scoreboard itself is proposed, and each
run's summary holds its counts, on
[the workflow's page](https://github.com/Novavero-AI/nova-nix/actions/workflows/scoreboard.yml).

Not every check runs upstream's program. The test suite reads upstream's own
worker-protocol test data. On Linux a CI job downloads GNU Hello's inputs from
cache.nixos.org, builds Hello again in nova-nix's sandbox and compares the
result with the cache's own output byte for byte.

## Where nova-nix differs

### Command names

nova-nix is one program that runs one command per invocation. Its commands
take the place of upstream's:

| nova-nix | Upstream Nix |
| --- | --- |
| `eval` | `nix-instantiate --eval` |
| `instantiate` | `nix-instantiate` |
| `build` | `nix-build` |
| `develop`, `print-dev-env` | `nix develop`, `nix print-dev-env` |
| `derivation show` | `nix derivation show` |
| `profile` | `nix profile` |
| `registry list`, `add`, `remove`, `pin`, `resolve` | `nix registry list`, `add`, `remove`, `pin`, `resolve` |
| `store add` | `nix store add` |
| `store add-fixed` | `nix-store --add-fixed` |
| `store gc` | `nix-store --gc` |
| `store delete` | `nix-store --delete` |
| `store optimise` | `nix-store --optimise` |
| `key generate-secret`, `key convert-secret-to-public` | `nix key generate-secret`, `nix key convert-secret-to-public` |
| `daemon` | `nix daemon` |
| `self upgrade` | `nix upgrade-nix` |

`push` writes the directory layout that `nix copy --to file://` writes, and
`trust` is described in [Trust and rebuild checks](trust-and-rebuilds.md).
`init` writes a project's `default.nix`, and `pc` sets up a Windows user's own
programs and settings from one file. Upstream has neither. `bundle` makes a
folder of Windows programs that runs without a store. It is not `nix bundle`,
which by default packs a Linux program into one executable. The
[command-line reference](https://novavero.ai/docs/nova-nix/cli) has every
command and flag.

### The store

Upstream Nix keeps its database in `/nix/var/nix/db`, outside the store.
nova-nix keeps its own in `.nova-nix/` inside the store directory, with
upstream's tables, so a store is one self-contained directory.

That database has no rows for the paths upstream Nix registers, and nova-nix
would take them for debris. So in a store directory that upstream Nix's
database also manages, such as `/nix/store` where upstream Nix is installed, a
command that would add, replace or delete a path refuses before it writes
anything. So does `store optimise`, which would optimise none of upstream's
paths.

One process collects a store. Upstream's root can collect directly while its
daemon runs. `nova-nix daemon` holds the store's `daemon.lock` while it runs,
and a `store gc` or `store delete` that opens the store directly beside it is
refused, in words that say to run it with `--store daemon`.

A root outside the store can be a file. A record in `gcroots/auto` that names a
regular file keeps the store path whose name the file has, where upstream takes
a link alone. `nova-nix pc` keeps the packages of a PC this way, since Windows
lets a user make links only in Developer Mode or with an administrator's rights.

`store gc --dry-run` prints the paths that `nix-store --gc --print-dead` prints,
and with them the `.drv` files that upstream's `keep-derivations` keeps and the
paths whose files a running program has open ([What nova-nix does not
implement](#what-nova-nix-does-not-implement)). Then, on stderr, it says how many
they are and their total NAR size, which upstream does not say. It leaves the
record of a root whose link is gone, which upstream removes, as its daemon does
when `store gc --dry-run` goes through it. Upstream's `nix store gc --dry-run`
prints how many they are and does not list them.

`store gc --dry-run` is refused through the daemon of upstream Nix before 2.36.0,
or of Lix. Asked for the dead paths, such a daemon deletes every entry of the
store directory whose name is no store path's.

`store delete` deletes the paths it names as `nix-store --delete` does, with
these differences:

- It also takes the name of an entry of the store that is no store path's, such
  as the debris an interrupted operation leaves, and deletes it where the store
  holds one of that name.
- It takes names and not links. A link to a store path, such as `result`, is
  not followed to the path, as upstream's is: name the path the link points to.
- It refuses a path a root keeps, or that a path not named references, with
  upstream's sentence, `Cannot delete path 'PATH' since it is still alive.`,
  and then says why in its own words. For a path a root keeps it names
  `nova-nix store gc --print-roots`, and for the other it names the path that
  references it. Upstream names `nix-store --query --roots` and
  `nix-store --query --referrers` instead, which nova-nix does not have.

Through `nova-nix daemon` the refusal is upstream's, whole, as its client may
be upstream's.

A collection through `nova-nix daemon` waits where upstream's does not ([When a
collection runs](../architecture/store-and-builds.md#when-a-collection-runs)):

- It waits for the writes in flight to end and holds new writes while it runs,
  where upstream's collector runs beside them. It treats a request for a path's
  NAR or a derivation's outputs, which holds a store file open while it reads,
  in the same way. Other reads may see a path that a running collection then
  deletes, as upstream's may.
- It runs only while no other process has the store open, asking again every
  five seconds until none has, where upstream's runs whatever other processes
  hold. It stops asking once its client has gone.

Give nova-nix a store of its own with `--store`, or go through upstream's
daemon, which owns that store. A store in another directory has the same store
paths, but a build there can write that directory into its output. The output's
bytes then differ from upstream's at the same path. A program from
cache.nixos.org keeps `/nix/store` inside it and finds its libraries only in a
store there. The [store reference](../reference/store.md) has the details.

### Profiles

A profile's manifest records the flake a package came from. nova-nix keeps the
flake references in it as they were written. Upstream writes them again in its
own release's spelling, so one that another release wrote can differ:

| As it was written, and in nova-nix | Upstream 2.36.1 |
| --- | --- |
| `git+https://h/o/tool?ref=refs%2fheads%2fmain` | `git+https://h/o/tool?ref=refs/heads/main` |
| `github:o/tool/release/1.0` | `github:o/tool/release%2F1.0` |

A manifest of version 1 or 2 does not name its packages. Where a flake gives no
short name for one, both programs name it by the whole reference with its
attribute, each in its own spelling.

### Builds

nova-nix does not enforce a derivation's checks of its outputs. A build whose
output breaks `allowedReferences`, `allowedRequisites`, `disallowedReferences`,
`disallowedRequisites` or a check in `outputChecks`, its size limits included,
succeeds, where upstream fails it. So none of them keeps a build tool or a
secret out of an output that nova-nix builds.

`requiredSystemFeatures` is not read either: nova-nix starts a build that asks
for a feature the machine lacks, such as `kvm`, where upstream refuses it.

A build of an output that is already valid, as `--check` and the build of a
derivation's missing outputs make, writes that output at a stand-in path of the
same length. nova-nix then rewrites the path's hash in what the builder wrote.
Upstream does so only outside its Linux sandbox. An output that holds its own
path where the rewrite does not see it, as in compressed data, then differs
from the valid one, and `--check` reports it.

A builder on Linux and macOS writes its log to a pipe, where upstream gives it a
pseudo-terminal, so a tool that asks whether its output is a terminal is told it
is not.

A builtin builder, such as `builtin:fetchurl`, runs in nova-nix's own process,
where upstream runs it in a child process as it runs a program. So `timeout`
and `max-silent-time` stop a builder that is a program, and not a builtin,
which upstream stops as it stops a program.

`build --dry-run` passes over a path in a cache that no trusted key signed,
since the build would, and lists its derivation as one to build.
`nix-build --dry-run` says the path will be fetched, and so does nova-nix
through upstream's daemon, which makes the lists itself.

### Linux builds

A builder cannot reach the kernel's keyrings. Upstream's system call filter
allows that, and the builds of its multi-user installs run as a user of their
own; a nova-nix build can run as you, whose keyrings hold your keys.
`filter-syscalls = false` turns the whole filter off.

`pasta-path` gives a sandboxed fixed-output build a network namespace of its
own, which the `pasta` program it names connects to the host's network ([The
network of a fixed-output
build](../architecture/store-and-builds.md#the-network-of-a-fixed-output-build)).
It is by default the `pasta` a Linux release archive carries, where the machine
has `/dev/net/tun`. Upstream's releases have no such setting, and their
fixed-output builds share the host's network namespace, as nova-nix's do with
`pasta-path` empty.

Lix has the setting too, and sets it to the `pasta` it is packaged with, as
upstream's proposal in review does. nova-nix ends `pasta` by ending a
process `pasta` watches, and kills it only where it has not ended five seconds
later, since an AppArmor profile that confines `pasta` may refuse the helper
the signal. Lix kills it at once.

### Windows

The parity jobs run on Linux, so on Windows nova-nix's own choices are the
behaviour. [Windows](../architecture/windows.md) describes each one. A
derivation has the paths it has everywhere else, with two exceptions:

- Nix source reads its line endings, CRLF and a bare CR, as LF. An expression
  saved with Windows line endings evaluates as its LF copy does, where on other
  systems an indented string keeps each CR.
- A source tree copied from outside the store that holds executable files has a
  different path than on Linux, since Windows reads each file nova-nix did not
  write as not executable.

The evaluator and the hashing of store paths are otherwise the same code on
every platform, so the Linux checks cover what they compute. CI also builds and
tests nova-nix on Windows, and runs nova-pkgs' own checks with it before a
change lands ([How Windows is
checked](../architecture/windows.md#how-windows-is-checked)).

#### Paths, links and settings

- The store is `C:\nix\store`. Paths are hashed as `/nix/store/...`, and the
  `C:\nix\store` spelling appears only where a path meets the machine.
- Symbolic links are native, and Windows allows them only in Developer Mode or
  an elevated shell, so a nova-nix you run yourself needs one of the two. The
  installed service needs neither.
- The default cache is cache.novavero.ai, which holds the Windows packages
  nova-pkgs publishes, with its key. cache.nixos.org is not listed.
- `<nova-pkgs>` names the Windows package set with no flag, because the default
  lookup path ends with an entry for it.
- `NIX_PATH` keeps a drive's colon in its entry, so `nixpkgs=C:\src\nixpkgs`
  is one entry, where upstream cuts every colon that does not follow a URL's
  scheme or `flake:`. An entry keeps the whitespace inside it too, where
  upstream cuts every entry at whitespace.
- A flake reference that starts with a drive is a path, with either separator:
  `C:/src/tool` as well as `C:\src\tool`. Upstream reads the `C` of the first as
  a URL's scheme and refuses it.
- `nix.conf` is `%ProgramData%\nix\nix.conf` and `%APPDATA%\nix\nix.conf`, and
  the daemon listens on the named pipe `\\.\pipe\nova-nix-daemon`.
- A UTF-8 byte-order mark at the start of `nix.conf` is skipped. Upstream reads
  one as part of the first setting's name.
- A Nix file that starts with a UTF-8 or UTF-16 byte-order mark is read in that
  encoding, on every system. Upstream does not parse one.

#### Builds on Windows

- The service `nova-nix daemon install` registers runs a builder as a build
  account, as upstream's root runs one as a build user, and sandboxes it by
  default in a container of its own. A nova-nix you run yourself runs a builder
  as you, in a Win32 job object, with no sandbox.
- A sandboxed build can read every valid path in the store, where upstream's
  Linux sandbox shows a build its inputs' closure alone. So a build can depend
  on a path its derivation does not name, and succeed only where that path
  happens to be in the store.
- A socket of a build that is not fixed-output cannot bind, connect, accept or
  receive, loopback included, where the service builds as a build account.
  Upstream's sandbox gives it a loopback of its own, which its processes can
  use to reach each other. A filter on a build account cannot tell that from
  the machine's loopback, so the filters that stop the sockets stop all of it
  ([The network rule](../reference/windows-sandbox.md#the-network-rule)).
- A sandboxed build that is not fixed-output cannot resolve a name either. For
  one that is not sandboxed the system still resolves names, which carries data
  both ways.

On Windows the network follows the derivation's kind alone:

| Build | Its build account | Its container, where it runs in one |
| --- | --- | --- |
| Fixed-output | is of the group `nixfod`, which is not filtered | holds `internetClient` |
| Any other | is of the group `nixbld`, which is filtered | holds no network capability |

Upstream also gives the network to a build under `sandbox = false`, to one
relaxed with `__noChroot` and to an `__impure` one, which on Windows get none.
The difference fails closed: no build is given a network that upstream
withholds.

#### The daemon on Windows

- A daemon on Windows ignores a client's `build-users-group`, trusted or not,
  and warns of it. Upstream's daemon applies a trusted client's, which would
  let a client change who builds.
- The installed service runs a program for every client it admits, as
  upstream's daemon does. Any other daemon on Windows runs none for a client
  `trusted-users` does not name. No daemon on Windows runs, for such a client, a
  builtin that decodes data the client supplies, since a builtin runs in the
  daemon's own process. The [daemon
  reference](../reference/daemon.md#what-a-client-it-does-not-trust-may-do)
  says what such a client is served.
- A Windows service that holds the privileges that start a process as another
  account runs no program for any client, one it trusts included, where its own
  configuration sets `build-users-group` to nothing. It says it builds only as
  build accounts. Upstream's daemon, run as root with the setting empty, builds
  as root.

A builder of the service's own account could take from its token a privilege
that starts a process as any account. [Who builds as a
slot](../reference/windows-sandbox.md#who-builds-as-a-slot) says what a
service whose token lacks one of the two privileges does.

### Restricted and pure evaluation

A read that follows a symbolic link whose target passes through a directory
that may not be read and leaves it again with `..`, such as
`../other/../src/data.txt`, is refused, and the message names that directory.
Upstream reads the file. An `import` of the link itself takes the target by
name, and reads the file here too.

### Reading a flake reference

A path that leads through a loop of symlinks is refused with the path in the
message. Upstream writes there what was left of it to follow, often nothing.

An attribute is looked for in several places, such as `packages` and
`legacyPackages`. An evaluation that fails on the way to one of them fails the
command, also where another has the attribute. Upstream passes over a type
error there, as if that place did not have it.

### Fetching a Git work tree

`builtins.fetchGit` of a local repository named with neither a ref nor a
revision reads its work tree. It tells whether the tree is dirty as upstream's
git library does, but from the content of every tracked file. Upstream first
trusts the stat data git's index keeps: a file whose stat matches is unchanged
without being read, and a file whose size differs is changed without being
read. So the two can differ:

| Work tree | nova-nix | Upstream |
| --- | --- | --- |
| Its stored blobs differ from its files in a way git's own conversions do not undo, though the index's stat data matches the files: a Git LFS or git-crypt checkout, or one whose `.gitattributes` gained `* text eol=lf` without the files being renormalised | dirty | clean |
| A file's content changed while its stat did not | dirty | clean |
| A file's size changed while the content git stores did not, as where its line endings alone were rewritten | clean | dirty |

In the first case nova-nix gives a `rev` of zeros, the dirty warning and a
`revCount` of 0, where upstream gives HEAD's revision and count.
`builtins.fetchTree` of a work tree differs in the same cases: nova-nix gives a
`dirtyRev` and no `rev` in the first.

With `allow-dirty = false` nova-nix therefore refuses a tree of the first two
rows, which upstream fetches, and fetches one of the third, which upstream
refuses.

#### Git's own settings

`core.eol` can hold a value upstream's git library cannot read: any but `lf`,
`crlf`, `native` or a false one, all of which git takes. The library then
converts every CRLF of a file it hashes, whatever the attributes say. Where
`core.safecrlf` is also true, it refuses a file that is not empty and holds an
LF no CR comes before, failing the fetch.

nova-nix applies both to every tracked file whose content decides, and upstream
only to a file whose stat it cannot trust. So under both settings the two
differ:

- nova-nix fails the fetch over any tracked file that is not empty and holds an
  LF no CR comes before, where upstream fetches a tree whose every stat
  matches. The two agree on a tree whose every file's stat has changed.
- Where several files are refused, nova-nix names the first in the order git
  lists the index, by bytes. Upstream names the first it hashes, in an order
  that ignores case where `core.ignorecase` is true, as git sets it by default
  on macOS and Windows.
- Rarely the reverse holds. A file the index records with a size of 0 that is
  not empty is hashed upstream even when its executable bit changed, and so
  refused there. nova-nix takes the changed bit for a change without reading
  the file.

nova-nix asks git for HEAD and the index, and git refuses any core setting it
reads as a Boolean whose value is no Boolean, even where a later value of the
setting overrides it. `core.autocrlf`, `core.filemode`, `core.symlinks`,
`core.safecrlf`, `core.trustctime` and `core.ignorecase` are such settings. The
fetch then fails with git's refusal, where upstream reads the tree with its git
library.

#### Submodules and the stored tree

A work tree fetched with `submodules = true` is read from its HEAD commit, each
submodule at the commit that commit records, where upstream reads each
submodule's own work tree. So it is never dirty: nova-nix does not warn of it,
and `allow-dirty = false` does not refuse it. Files `.gitattributes` marks
`export-ignore` are kept, in a work tree as in a commit.

Upstream 2.36.0 does not copy a work tree it fetches into its store until
something needs the copy: it reads the store path through the work tree itself,
mounted there. nova-nix stores the tree.

Upstream's `builtins.readDir` then lists a merged submodule's path with the
type of the file or link the disk holds there, where `builtins.readFileType` of
that path, and the NAR hash, give the empty directory the tree holds. nova-nix
lists that path as `directory`, as upstream does once the path is in its store.

#### Partial clones

A partial clone fetches nothing while nova-nix reads its work tree only where
git reads `GIT_NO_LAZY_FETCH`: from 2.45.0, and from 2.39.4, 2.40.2, 2.41.1,
2.42.2, 2.43.4 and 2.44.1 in those older series. An older git fetches a blob
the clone lacks from its remote when an automatic end-of-line conversion asks
whether that blob holds a carriage return, where upstream fetches nothing.

### Fetching a Git commit

A commit of a remote or a bare repository is fetched by git, as upstream
fetches one, with git's report of the fetch on standard error. Upstream keeps
the commits it fetched in a cache, and while that cache is fresh
(`tarball-ttl`) it fetches a ref again without running git, so shows no report.
nova-nix keeps no such cache for a ref, so each evaluation that fetches one runs
git for it and shows its report.

A pinned revision nova-nix fetched before is answered from its own cache, with
no git run, as upstream answers one.

Where the call names no ref, the branch the remote's HEAD names is
fetched. A branch whose name is no UTF-8 is refused, since nova-nix cannot
hand git such a name as an argument, where upstream fetches it.

nova-nix holds git to the transports a fetch may use, as it does for
every fetch, with settings it passes to the fetch and to `git ls-remote`.
Upstream passes none and leaves the transports to git's defaults.

With `submodules = true`, nova-nix fetches some submodules upstream refuses:

- one whose URL is relative, in a repository fetched from a `file:` URL, as a
  bare repository on this machine is, or whose default remote has one. Upstream
  makes a URL of it that it then cannot read
- one whose URL is relative, in a repository whose branch tracks another branch
  of its own. nova-nix starts from `origin`, or from the repository's path
- the first of two given one path, when it cannot be fetched. nova-nix fetches
  the second alone, the one both take

An `include` in a commit's `.gitmodules`, which could name a file on this
machine, is not read, where upstream reads it.

### Fetching a tarball

A server can name, in a `Link` header with `rel="immutable"`, the URL a tarball
stays at. `builtins.fetchTree` heeds it as upstream does, and
`builtins.fetchTarball` does not read it. So the tree has the `name` it was
asked for, where upstream 2.36.1 stores it as `source`, and a tarball whose
header names something else than a tarball is fetched, where upstream refuses it.
A search path entry that is a plain URL does not read the header either: one
whose header names something else than a tarball is found, where upstream warns
and passes it over.

### Fetching a flake of the search path

A `flake:` search path entry that has a `narHash` is held to it, unless it names
a path, and is not fetched where the store holds that tree already. Newer
upstream releases hold only a tarball and a file to it there, and fetch each. A
`narHash` in the URL of a Git repository is a part of that URL and is not read,
as in upstream; one that a registry gives the repository is.

### Fetching from GitHub, GitLab and SourceHut

The owner of a GitLab repository can be a group and the groups below it, with a
slash or `%2F` between them, so `gitlab:group%2Fbelow/repo` is fetched. Newer
upstream releases read the `%2F` as a slash and ask GitLab for a page it does
not have.

Every character of a repository's, a branch's or a tag's name is part of the
name. Upstream puts the names into a page's address as they are, so a `#` cuts
one short, and looks for a SourceHut branch or tag by a pattern, so `v1.0` can
find `v1x0`.

A token of `access-tokens` goes to the forge it is for, and stays behind where
the forge redirects to another host, to another port or to plain HTTP. Upstream
sends GitLab's `Private-Token` header on to wherever a redirect leads.

What nova-nix says of a token that `access-tokens` sets names its host alone.
Upstream's warning about a GitLab token of a kind that is not `PAT` or `OAuth2`
shows what is before the colon, or the whole token where there is none. That
last is not sent, since it says nothing to GitLab. nova-nix gives the warning
even where its cache holds the archive and nothing is asked of the forge. A
syntax error in a configuration file with `access-tokens` in its text or its
name gives the number of the line, where upstream shows the line.

A line that sets `access-tokens` after another setting, as when the lines of
`NIX_CONFIG` are folded into one, is a syntax error. Upstream takes the rest of
the line for the first setting's value, and can show the token with it.

An entry of `access-tokens` with nothing after its equals sign is passed over.
Upstream takes `github.com=` for an empty token, which GitHub refuses, and after
`github.com/owner/repo=` it uses the token of `github.com` itself for that
repository, and not one of `github.com/owner`. A slash between the groups of a
GitLab owner can be `%2F` in `access-tokens` too.

### Flake lock files

A message about a `flake.lock` shows a control character in a name from it as an
escape such as `\u001b`, where upstream writes it as it is. The file may be
someone else's, and a name could hide the next line of what is shown, or end a
line and begin a false one.

An input with a relative path, such as `path:./sub`, is shown as updated only
where its path changed. Upstream also shows it as updated from its path to the
same path, whenever it is locked anew and another input changed.

As in upstream, an entry is locked once for each path of inputs that leads to
it, so locking does not end over a `flake.lock` of 40 entries that each lead to
the next one twice.

An input's input that a flake gave a relative path, as with
`inputs.a.inputs.b.url = "path:./near"`, is locked again from the `flake.nix` of
`a` once the flake gives it no more. Upstream keeps `./near` and writes that it
starts at `a`, which has no such directory, so what it locks does not evaluate.
In the same way, a relative input that comes from the lock file of an input is
read from the flake that has it. Upstream looks for it in the input whose lock
file it is, and fails to lock where that has no such directory. Where a flake
above gives the same path, as in `inputs.a.inputs.b.url = "path:./sub"` over an
`a` that has `b` at its own `./sub`, upstream can take the one for the other.
And where the flake in the middle gives the path, and still does, upstream
locks once and then fails, since it no longer reads that flake.

Some lock files that no version of upstream writes are read differently. An
entry whose `locked` has the attribute `__final` is refused with a message,
where upstream aborts. An entry whose `original` has a `type` nobody knows and
a `url` that is no string is locked again, where upstream fails.

Of several inputs that are not locked, a message names the first in the order of
the file. Which one upstream names can change from run to run.

A flake's `flake.lock` is replaced whole, so that a write cut short leaves the
one that was there. So it is refused where a write in place would do: where it
belongs to another user, also in a checkout whose group may write to it, and
where its folder takes no new file.

A `flake.lock` that is a link, or that a link in the flake's tree leads to, is
refused. Upstream writes the file the link leads to where Git does not track it.

A flake in the store has no place for a `flake.lock`, as one that is not on this
machine has none. Upstream writes one into the store path where it may, as it may
for root, and the path is then no longer what the store has recorded of it.

A `flake.lock` in conflict is written and stays in conflict until it is added.
During a merge or a cherry-pick Git refuses `--commit-lock-file`, as it refuses
any commit of some files alone; after a conflict of another command, such as a
rebase, the new lock file is committed. Upstream makes the file known to Git
again, which ends the conflict without a lock file, and the next commit has none.

No command takes the flags about a lock file that upstream deprecates.
`flake update` does what `--recreate-lock-file` and `--update-input` do, and
`use-registries = false` what `--no-registries` does.

### Evaluating a flake

The `flake.nix` of a flake is read as upstream reads it, and its inputs are
passed to its outputs as upstream passes them. These differ:

- an input that would be beside the flake's tree in the store, such as
  `path:../other` or `./../..`, is refused, whether the `flake.nix` or the lock
  file names it. Upstream reads what is there, except in pure evaluation
- a relative `path:` input has the same `outPath` and `sourceInfo` whether its
  entry was just made or was in `flake.lock`: its path as the flake writes it,
  and all that is known of the tree. Upstream gives a shorter spelling of the
  path and nothing but `outPath` until the entry is written
- the `outPath` of an input that is no flake ends in the directory that its
  reference gives with `?dir=`, whether its entry was just made or was in
  `flake.lock`. Upstream leaves the directory out until the entry is written
- reading a `flake.nix` computes a name of its own set that is not written out,
  the `__overrides` of a recursive set there, and the `publicKeys` of an input,
  as upstream does. In every mode of evaluation it can then read the flake's own
  source, what it fetches by a hash or a revision, and what it copies to the
  store itself. It fetches nothing else, a search path entry among them, and
  builds nothing. Upstream lets it do all that the evaluation may
- a flake with `inputs.self.submodules = true` in a Git work tree is evaluated
  from the last commit, so its `flake.lock` counts once it is committed, as
  `flake lock --commit-lock-file` does. A warning says so where the repository
  itself has changes that are not committed, but not for changes in a
  submodule's own work tree. Upstream evaluates the flake with all of them
  ([Submodules](#submodules-and-the-stored-tree))
- a path in the `nixConfig` of a flake is copied to the store for a command that
  uses the setting, and only from the flake's source, where a link is followed.
  Upstream copies it whenever the flake is read, from anywhere, and a link as a
  link
- a `flake.nix` that is a link to `/real.nix`, or that climbs above the flake's
  source with `..`, is the file that is there if the source is the whole file
  system. Upstream looks for that file on the host
- a message shows a control character in a name of the flake's source, or in one
  that its `flake.nix` gives, as an escape such as `\u001b`. Where `git add`
  would make a file visible, the command is left out for a name that a shell
  does not read as it is written
- the source of an input that `flake.lock` locks is taken from the store where it
  is there, and is fetched otherwise. Upstream asks the binary caches for it
  first, so a flake with an input that is gone still evaluates there while a
  cache has the source
- the tree of a Git input that is refused for its hash stays in the store
- a lock file with an entry that leads back to itself is refused, where upstream
  runs out of stack

Under `restrict-eval`, `builtins.getFlake` fetches the flake it is given, and an
input it has to lock, whether or not `allowed-uris` has them. An input that
`flake.lock` locks has to be allowed. Upstream does the same.

### A flake as a target

A target names a flake where it holds a `#` or starts as only a flake reference
does, such as `github:`. Any other target is a file or a directory, as it is to
`nix-build`, where the `nix` commands read it as a flake reference: `build .` is
the directory's `default.nix`, and `build '.#'` its flake. With no target `eval`,
`instantiate`, `build`, `bundle` and `trust` read the `default.nix`, and
`develop`, `print-dev-env`, `derivation show` and `profile add` the flake.

A flake is evaluated as the `nix` commands evaluate one, and these differ:

- `build` prints the path of each output it built, as it does for a file, where
  `nix build` prints them only with `--print-out-paths`
- a flag about a lock file, such as `--no-write-lock-file`, is refused beside a
  target that is no flake. Upstream takes it and has no use for it there
- `develop` starts the `bash` on `PATH` and not one from the flake's nixpkgs
- a package whose attribute's name holds a dot is recorded in a profile with the
  name in quotes, though it is named as upstream names it, by what follows the
  dot. Upstream records it without them, and then looks for another attribute
  when it upgrades the profile
- `profile upgrade` leaves the profile as it is where no package changed.
  Upstream can make a generation then, after a rollback or for a manifest of
  version 1 or 2
- `profile upgrade` does not lock or evaluate a flake for a package that was made
  from the tree it still is. Upstream does both before it leaves the package, and
  so can write a lock file or stop at an error there
- `profile upgrade` refuses a package whose attribute has become a path, or a
  string that names a store path, where upstream stops at a failed assertion
- `profile upgrade --dry-run` takes `--json`, which upstream does not, and prints
  what there is to upgrade

The settings a flake asks for in its `nixConfig` can give it the user's rights,
so these are stricter than upstream's:

- a control character, or one that shows as nothing or as a blank, is written as
  an escape such as `\x{1b}` in the question whether a setting is allowed.
  Upstream prints it as it is, so a flake can hide what it asks for
- a question is asked only where both standard input and standard error are a
  terminal, so an answer cannot be piped in
- `flake-registry` is asked about like any other setting, since it says which
  flake a name leads to. Upstream uses it without asking
- each setting is asked about by itself. Upstream asks about none that follows
  `accept-flake-config = true` once the user has allowed that
- the settings of one flake hold for its own packages alone. Where
  `profile upgrade` reads several, upstream sets those of each for the flakes
  after it and for every build, and takes every setting of the flakes that follow
  one whose `accept-flake-config = true` the user has allowed. nova-nix reads and
  builds each flake under the user's own settings and that flake's, asks for
  each, and names the flake in the question
- `store` and `pure-eval` are not asked about, since no flake changes the store
  that a command uses or turns pure evaluation off, and a warning says so
- a setting that is allowed stands over `nix.conf` and the command line's flags,
  as upstream's does, but for `--pure-eval`, `--restrict-eval` and
  `--no-allow-import-from-derivation`, which hold whatever the flake asks for
- an answer about a setting that is a path is kept for that path in the flake's
  source, so it is asked again when the source changes. Upstream keeps it for the
  copy of the file, whose path changes only with the file
- the folder of `trusted-settings.json`, which keeps the answers, has to be
  absolute: a relative `NIX_DATA_HOME` or `XDG_DATA_HOME` counts as unset

### Checking and showing a flake's outputs

In what `flake check` says and in the lines of `flake show`, a control character
in an attribute's name, a description or a template's path is written as an
escape such as `\u001b`, and so is a character that ends a line or sets the
direction of text. Upstream writes most of them to a terminal as they are. A
flake could otherwise change the terminal, show a name in another order than it
has, or make a line that looks like one of the command's own. JSON is written as
upstream writes it.

`flake check` goes on after a failure where `--keep-going` is given. Upstream
also reads the setting `keep-going` from `nix.conf`.

`flake show --legacy` leaves out a package that fails to evaluate. It ends at a
`builtins.fetchurl` whose file has another hash than the one given, where
upstream leaves that package out.

### What is known of a flake

`flake metadata` writes the description of a flake and the names of its inputs
with the same escapes, a line feed among them, so that a description is always
one line. Upstream writes them as they are.

Where the revisions of a flake cannot be counted, as in a shallow clone,
`flake metadata` prints the reason alone. Upstream prints the lines before the
count first.

`flake clone` refuses to copy a tree in which two names would be one file on
this machine. Upstream stops at the second of them, with a part of the tree
written.

`flake prefetch-inputs` fetches one input after another. Upstream fetches several
at once, and names them in no fixed order.

### Making a flake from a template

A template is someone else's tree, written among your files, so `flake init` and
`flake new` are stricter with it than upstream:

- a link that is there in the place of a directory of the template is not
  followed. It is named, as a file with other contents is, and the rest is
  written. Upstream writes through the link, wherever it leads
- anything else of another kind than the template has is named the same way,
  where upstream stops with an error and leaves the rest unwritten
- a template with a name that this machine cannot give a file, or with two that
  would be one file, is refused before anything is written. On a Linux volume
  that folds case, nova-nix does not know that they would, and the second of the
  two fails instead
- a `.git` in a template is left out, with everything below it and with a
  warning. It says which programs Git runs. Upstream copies it
- in a Git repository only the files and links that were written are made known
  to Git. Upstream names their directories too, and Git then takes in every other
  file there, those it is told to ignore among them, which the next
  `git commit --all` commits. This takes Git 2.25 or later
- the `welcomeText` is evaluated, and Git is asked whether it takes the files,
  before anything is written. Upstream does both afterwards, so where one fails
  the files are there

A `welcomeText` is printed as it is written, and not rendered as Markdown.

These commands and `flake clone` and `flake prefetch` do not take the flags that
say how a flake is locked, as they lock none for you.

### Flake registries

`registry add`, `registry remove` and `registry pin` change the file they read:

- A relative `--registry` is a path from the working directory. Upstream
  refuses a file name on its own. It reads a path such as `./registry.json` from
  the root of the file system and writes it in the working directory, so the
  entries the file had are lost.
- A file that does not hold a registry, or that has an entry nova-nix cannot
  read, is refused and left as it is. Upstream warns of it and writes over it
  with the entries it could read.
- The file is replaced whole, by a new file renamed over it, and a link to it
  stays a link. Upstream writes in the file that is there, so it can change one
  that nova-nix refuses: a file you may write to in a folder you may not, a file
  that is a mount point, or another user's file. Who may read and write the file
  stays as it was. Its extended attributes are lost, and another hard link to it
  keeps the old entries.

`registry pin` keeps the directory of the flake that it pins, such as `sub` of
`github:owner/repo?dir=sub`. Upstream writes only a directory that the reference
being pinned names, so otherwise the entry names the flake at the root of the
repository. A reference with a `narHash` that its tree does not have is refused,
where upstream pins a path, a Git repository or a forge's flake to it.

A global registry at a URL is kept for `tarball-ttl` seconds in the download
cache, and used after that, with a warning, when it cannot be downloaded again.
Upstream adds it to the store and keeps it there with a root.

### What nova-nix does not implement

- `nix flake archive --to`, `nix-shell` and `nix-env`.
- `builtins.fetchMercurial`, and the Mercurial inputs of `builtins.fetchTree`
  and of flakes.
- The checks of a build's outputs ([Builds](#builds)).
- Content-addressed and impure derivations (`__contentAddressed` and
  `__impure`), which are refused.
- `lfs = true` in `builtins.fetchGit`, `builtins.fetchTree` and the `inputs.self`
  of a flake, and the check of a commit's signature, which are refused.
- Builds on other machines (`builders`), and more than one build at a time in
  one command (`max-jobs`).
- A sandbox on Windows for a process that cannot start a build as another
  account.
- The system call filter on Linux for processors other than x86, ARM and
  64-bit RISC-V. A build there is refused unless `filter-syscalls` is off.
- A plain URL as a target. A target is an output of a flake, a file, a
  directory, a `<NAME>` the search path finds, `-` for standard input, or an
  expression given with `--expr`.
- More than one attribute path beside `--file` or `--expr`, each of which
  upstream builds. A second one is refused.
- Automatic garbage collection, roots for the files a running program has open,
  and `keep-derivations` and `keep-outputs`: a collection deletes the `.drv` of
  an output it keeps, unless a live path refers to it.
- Through the daemon, a collection within given paths, a delete that also
  takes the referrers of the paths it names, and adding signatures to a path.
- Upstream's `--verbose` (`-v`) and the messages it shows, such as the hash
  inodes `store optimise` loads, each file it links, each unused link a
  collection deletes and each line written as a build's sandbox is set up.

The [roadmap](https://github.com/orgs/Novavero-AI/projects/1) tracks the
planned work.

## Where to go next

- [Trust and rebuild checks](trust-and-rebuilds.md): what a cache, `trust` and
  `build --check` each tell you.
- [Architecture](../architecture/README.md): how the parts of nova-nix work
  together.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command, flag and setting.
