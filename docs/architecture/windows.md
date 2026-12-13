# Windows

On Windows nova-nix is a native x64 program with no POSIX layer under
it, and Windows 11 on Arm runs the same executable under x64 emulation.
The evaluator, the store and the builder are the code they are on Linux
and macOS. What Windows decides is where they meet the machine: where the
store lives and who may change it, how a path is spelled, what NTFS
cannot hold that a NAR records, how a builder starts, and how a client
reaches the daemon.

Two properties hold through every choice below. A derivation evaluated
on Windows has the store paths it has everywhere else, and a path
unpacked on Windows serializes back to the exact NAR it came from, so
its hash still checks. The first has one exception: a source tree
copied from outside the store that holds executable files has a
different path than on Linux, since each of its files reads as not
executable ([The executable bit](#the-executable-bit)).

The Windows packages come from
[nova-pkgs](https://github.com/Novavero-AI/nova-pkgs#readme), a package
set built with nova-nix whose toolchain is built from a seed.
[Get started on Windows](../get-started/windows.md) installs nova-nix,
and [the store reference](../reference/store.md#windows) says what a
Windows store needs.

## The store's location and access

The store is `C:\nix\store`, with its database in its `.nova-nix`
folder as on every platform. Store paths are hashed as `/nix/store/...`
and expressions see that spelling
([Store paths](store-and-builds.md#store-paths)), so `C:\nix\store`
appears only where a path meets the machine: a file opened, a builder
started, a database row, a path printed.

Builds are the reason the directory is fixed. A builder sees
its store paths under the store's real directory and writes them into
what it makes, so the compilers cache.novavero.ai serves name
`C:/nix/store`. A store at another directory computes the same paths,
so it downloads those compilers from the default cache all the same, and
they name `C:/nix/store` rather than its own directory. To build the
toolchain in such a store, set `substituters =` in `nix.conf`
([Configuration](../reference/configuration.md)), as
[nova-pkgs' bootstrap guide](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md)
explains.

A directory created with no security descriptor takes the access list
its parent passes down, and a drive root passes down modify for every
signed-in user. A store made that way would let any user replace store
paths or the database. So nova-nix creates each directory of a store
with a protected access list, one that inherits nothing, in the same
`CreateDirectoryW` call that makes it, and the directory never exists
with the list its parent would pass down:

| Directory | Full control | Read and execute |
| --- | --- | --- |
| The store and `.nova-nix` | the user, SYSTEM, Administrators | Users |
| A parent made on the way, such as `C:\nix` | the user, SYSTEM, Administrators | nobody else |
| A build directory | the user | nobody else |

The user is the one nova-nix runs as, and what is made below each
directory inherits its grants.
[install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#readme)
gives `C:\nix` the store's list. A directory that already exists keeps
the list it has, and is used only when no account but the user, SYSTEM
and Administrators can change it: where the installer never ran, another
user can make `C:\nix` first, and as its owner move the store aside and
put a store and database of their own in its place.

A lock file is created with a protected access list of its own, full
control for the user, SYSTEM and Administrators and nothing for anyone
else, since a lock can be taken through a handle opened only to read. A
lock file already there that one of those accounts owns is given the
same list when it is locked.

When a path is added, each file and directory in it gets the read-only
attribute and one modification time. On a directory the attribute does
not stop entries being added or removed; only an access list does. So
registration also gives each node an owner and a protected list that no
build account may change. An access list is no part of a NAR, so the
path's hash is unchanged. On a machine with build accounts the store's
lists are laid out for them, as
[the Windows sandbox](windows-sandbox.md#the-stores-access-lists)
describes.

## Path spellings

A path value is `/`-separated text, led by a drive such as `C:` when it
names one. A rooted path with no drive, such as `/src/default.nix`,
names that path on the store's drive, so it reads the same file whatever
drive is current, and text under `/nix/store` resolves into the store
directory. The evaluation policy checks the spelling the read then
opens, so the path checked is the path read.

A builder gets its derivation's strings with `/nix/store/` rewritten to
the store's directory, so it sees `C:\nix\store/<hash>-<name>`. Whatever
spelling a build then writes into its outputs, references are found by
the 32-character hash alone.

Text crosses into Windows in UTF-16, and a Nix string is bytes. An
environment variable or a command-line argument becomes the UTF-8 bytes
of its UTF-16, and one holding an unpaired surrogate, which has no UTF-8
form, is refused rather than approximated. A `.nix` file that begins
with a UTF-16 or UTF-8 byte-order mark is read in that encoding. The
store's own Win32 calls take paths in the `\\?\` form, so a path longer
than `MAX_PATH` opens there as it does through GHC's file functions. The
call that sets a directory's case sensitivity takes the path as given,
and past `MAX_PATH` it fails, which falls back to the case-hack
([below](#names-that-differ-only-by-case)).

## What NTFS does not hold

A NAR records three things that a Windows file system does not hold as a
Linux one does: symbolic links, an executable bit, and sibling names that
differ only by case. For each, nova-nix keeps the NAR's meaning on disk
rather than an approximation of it.

A NAR can also name an entry Windows cannot hold at all, which nova-nix
refuses before it writes anything. A directory entry name is refused when
it holds a character Win32 reserves (`<`, `>`, `:`, `"`, `\`, `|`, `?`,
`*` or a control), is a Windows device name, ends in a dot or a space, or
has no UTF-16 form, and a link target with no UTF-16 form is refused too.
A path that holds one does not unpack, whichever way it arrives.

### Symbolic links

nova-nix makes native symbolic links: those a NAR holds, the `result`
link a build makes, and a profile's links. Windows lets a process make
one only in Developer Mode or elevated. Without either, downloading a
path that holds a link fails with an error naming the link, and a build
whose own tool makes a link fails with that tool's error. Storing a copy
of the target in its place would store content that does not match the
path's own address.

A Windows link is either a file link or a directory link, and a NAR's
link is made as whichever its target is. So a NAR's links are made after
the rest of its tree, each after the links its target resolves through,
and each link's kind is read off the real target. A profile's links all
lead to directories, and a rename cannot replace a directory link, so a
profile switch removes the old link and makes the new one, putting the
old one back if that fails. The switch is not atomic as a rename over a
POSIX link is: the profile is absent while it runs.

Where nova-nix needs no link it makes none, so less depends on Developer
Mode. A garbage-collector root for an out-link is a regular file holding
the link's path, and `builtin:unpack` copies the target of an archive's
symbolic and hard links, on every platform, so its output does not
depend on whether the machine can make links.

### The executable bit

A NAR records whether each file is executable. Windows has no such bit,
and what GHC's directory library reports comes from the file's
extension, so a NAR read back through it would lose the bit and fail its
hash. nova-nix keeps the bit as an NTFS alternate data stream named
`nova.exec`, whose presence is the bit. It is set before a path is made
read-only and carried across copies. A file that nova-nix did not write
has no stream, so when evaluation copies a source tree from outside the
store, every file in it reads as not executable, so the tree's store
path differs from its Linux path when a file in it is executable there.

### Names that differ only by case

Windows compares names without regard to case, and a NAR can hold two
siblings whose names differ only by case. When one does, the directory
being unpacked gets NTFS's per-directory case-sensitivity flag while it
is still empty, the mechanism WSL uses, and both names are kept as
spelled. Where the flag is refused, as on a volume that is not NTFS, the
later sibling takes upstream's case-hack suffix, `~nix~case~hack~<N>`,
which serializing strips again. Either way the path serializes back to
the NAR it came from.

## How a build runs

A build takes the same steps as on any platform
([Building a derivation](store-and-builds.md#building-a-derivation)),
in a build directory only the user can open. The builder is started
through GHC's process library, which calls `CreateProcess`, and its
whole process tree runs in a Win32 job object:

- An interrupt ends the builder's descendants too: terminating the
  builder terminates the job, and so every process in it, and the build
  waits until every process in the tree has exited, not only the builder.
- A process in the job that meets an unhandled exception, as a configure
  test does when it divides by zero to see whether that raises
  `SIGFPE`, ends at once with the exception's code. Otherwise Windows
  Error Reporting would start `WerFault.exe` inside it, a program from
  outside the store that can wait on a dialog no one answers. A job
  limit holds for every process; an error mode would not, since each
  process may replace the one it inherits, as busybox-w32 does.

The builder's environment holds the build's variables and, from
nova-nix's own environment, only `SystemRoot`, `SystemDrive` and
`windir`, with `COMSPEC` made from `SystemRoot` and `PATHEXT` fixed at
`.COM;.EXE;.BAT;.CMD`. A fixed-output derivation's `impureEnvVars` also
reach the builder, with the values nova-nix's environment holds, and win
over the derivation's own. Names compare without regard to case, so two
spellings of one name never both reach the builder. Unless the
derivation sets them, `USERPROFILE` is the build directory and `PATH`
is the builder's directory, its sibling `usr\bin`, then
`C:\Windows\System32` and `C:\Windows`. A builder named relative to the
working directory adds none of its own directories, since the working
directory is the build directory, and a file the build writes there
would otherwise resolve ahead of every tool.

A `cmd.exe /c` builder gets its command as one string, since `cmd.exe`
does not split its arguments as other programs do. An `i686-windows`
derivation runs directly, through WoW64, and on ARM64 Windows, which runs
the x64 nova-nix under emulation, so does an `aarch64-windows` one:
`extra-platforms` names both by default.

Nothing else contains a build. A builder can read and write whatever the
user can, and reach the network whether or not the derivation is
fixed-output. [The Windows sandbox](windows-sandbox.md) is the design
that closes both, and says which of it is built.

### Shells and bash

nova-nix starts whatever program a derivation names and brings no shell
of its own. nova-pkgs' standard environment runs busybox-w32's `sh` as
its builder. Its setup script respells the store paths it hands on with
forward slashes, since a backslash starts an escape in a `sed` script, a
C string and a word `sh` reads twice, while busybox and the Windows API
take `/` as well. nova-pkgs also builds GNU Bash for Windows, but with no
`fork` its subshells and command substitutions fail, so the standard
environment keeps busybox's `sh`, as
[the bootstrap guide](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md#bash)
explains.

`develop` and `print-dev-env` replay the environment a bash builder sets
up, captured through upstream's `get-env.sh`, and then start a shell with
it. On Windows that shell is the derivation's builder, the program the
capture ran when it built the environment, and the builder must be `bash`
or `bash.exe`, so a derivation built with busybox's `sh`, as nova-pkgs'
standard environment is, is refused. So is a derivation for a system this
machine does not run itself, since the shell is started directly where a
build would start its builder through a launcher. Windows has no exec, so
`develop` starts the shell as a child, ignores Ctrl+C and Ctrl+Break while
it runs, removes its temporary files when it ends, and exits with its
status.

## The daemon and the service

Windows has no Unix socket that names its peer, so the daemon listens on
a named pipe, `\\.\pipe\nova-nix-daemon`. It names each client by the
token the client connected with: it impersonates the client as it
connects, before reading anything from it, and matches the token's user
and groups against `trusted-users` and `allowed-users`. Windows has no
root, so `trusted-users` defaults to the machine's Administrators group,
named by its SID. Whether a client belongs to `build-users-group` is read
from its account, not from the token it presents, which it can shape.

The daemon creates the pipe's first instance, so it does not start where
another process already has the pipe. The pipe refuses clients on other
machines, and its access list lets Users read and write data but not
create an instance, so while the daemon runs no other user can take a
client in its place.

Where no daemon has the pipe, any user can create it. So a client reads
the pipe's owner and integrity label before it sends anything, and
trusts a pipe owned by its own account, SYSTEM, Administrators or
`NT SERVICE\nova-nix`, made at Medium integrity or above. A process can
own what it creates only as its own account or as a group its token
holds enabled for ownership, as an elevated administrator's holds
Administrators, unless it holds the restore privilege. So another user
who is not elevated cannot make a pipe a client trusts.

Started by the Service Control Manager, the daemon runs as a Windows
service: it reports its state, stops when it is asked to stop or the
machine shuts down, and writes what it says to the Application event log
under the source `nova-nix`. Started any other way, it runs in the
console as whoever starts it. `nova-nix daemon install`, from an elevated
session, registers it as the service `nova-nix`, which starts at boot
and runs as the virtual account `NT SERVICE\nova-nix`, and
`nova-nix daemon uninstall` removes it. The install also makes the local
group `nixbld` and the build accounts in it, which the uninstall removes
([The build accounts the install makes](windows-sandbox.md#the-build-accounts-the-install-makes)).

The service keeps the store in place of the user who installed. The
store's root is the directory that holds the store directory, `C:\nix` for
the default store, or the store directory itself where it sits directly in a
drive's root. The install replaces that user with the service in the owner
and the access list of the root and of every node under it, and gives a
node the user owned to Administrators, which an elevated administrator may
assign where the service's SID is one only a process with the restore
privilege may. A node another account owns keeps its owner. Every other
entry of a node it changes stays, in a protected list of the node's own,
and the service is then the one account that writes the store: a user who
cannot write it reads it and has paths added to it through the service,
and builds through it if `trusted-users` names them.
Nothing above the root is changed. Each directory above it, the drive's
root apart, must already be changeable by no account but the service,
SYSTEM and Administrators, since an account that could change one could
replace the root. The root holds the store directory alone, so that
handing over everything in it hands over nothing else; any other entry is
refused by name. The store must exist, which the install does not make: use
the store once with nova-nix first. The root, the store directory and its
state directory must pass the service's own check of a store as the install
leaves them, so that an install cannot leave a store the service refuses.

Each node is opened once, for reading its attributes and its owner and
access list, for changing the last two, and for listing a directory, and
for nothing else: no right to its data or to delete it, which a process that
holds the file open could refuse to share, as the daemon holds a store's
database. Its security is read, listed and written through that handle, by
the call that changes the node alone, since the usual one passes the
inheritable entries of an access list on to the node's existing children,
which the walk writes itself. A directory's entries are opened by the file
IDs it lists them with, so no path is resolved twice and a link swapped in
during the walk is not followed; an entry listed and gone when it is opened
is passed over, and one it is refused is a refusal. A link is handed over as
itself and never followed. The install refuses a node it cannot open for
that, naming it, a node with an entry that is not a plain allow entry, a
file with a name in a directory outside the root, since its access is one
for every name (a file whose every name is under the root is handed over), a
store on a volume that is not NTFS, a Dev Drive among them, whose file IDs
are 128 bits wide, and a run as SYSTEM, Administrators or the service
itself. Every node is read and every refusal found before the first node is
written, and the pass that writes holds to the directories the first pass
found, so a name made outside the root in between is refused too. The
service is registered last, so a refusal changes nothing. A run that fails
while writing leaves nodes handed over, and running it again finishes them,
since a node already handed over is left as it is. A service already
installed is stopped before the first node is written.

The service runs the executable that `daemon install` is run from, found
through any link to its final path, which is the path registered. The
install refuses it unless it and each directory above it, the drive's root
apart, are owned by SYSTEM, Administrators or TrustedInstaller, changeable
by no other account, and readable and runnable by the service or a group its
token holds (Users, Everyone, Authenticated Users or SERVICE), since an
account that could replace it could replace the program that holds the
store. nova-nix installed under Program Files meets that. A folder an
elevated administrator makes can be owned by that administrator's own
account, one under Program Files included, which is refused as any owner
but those three is; the refusal says who owns it, or which account may
change it and how, and a directory must be owned by Administrators or SYSTEM.
The service makes the same check of its own executable each time it starts,
and when it fails writes the refusal to the event log and stops with the
service-specific exit code 3. A path with a percent sign in it is refused,
since the Service Control Manager expands environment variable references in
a service's command line.

The uninstall checks the store as the install does, stops the service,
waiting up to 30 seconds, hands the store to the user who runs it, not
whoever installed, because nothing records who that was, deletes the
service and removes its Event Log source. A node the service owns becomes
that user's, and a node another account owns keeps its owner. It hands back
the store the service's command line names, or the one `--store` names,
which is how a store is handed back once its service is gone. A store whose
root does not exist has nothing to hand back, and the service is deleted all
the same.

The service's token keeps SeChangeNotifyPrivilege and no other privilege;
the daemon reads a client's identity from the pipe and acts as no client. A
service that fails is started again after 5 seconds, then 30, then 60, also
when it stopped with an error. The install registers the Event Log source with `EventCreate.exe`
as its message file, which gives each event the text of its one string, so
the event viewer shows the daemon's messages as written. An install over a
service installed for the same store updates it, so that moving or
upgrading nova-nix is one more install; one installed for another store is
refused until it is uninstalled.

A build through the daemon runs as the daemon's own account, since
Windows has no build users yet. So a client `trusted-users` does not name
has no program run for it. A builtin runs in the daemon's own process as
that account, where upstream runs one in a sandboxed child as a build user,
so a builtin that decodes data the client supplies is refused to such a
client as a program is, until builds run as build accounts: `builtin:unpack`,
`builtin:fetchzip`, and `builtin:fetchurl` with `unpack` set. The daemon
refuses a build or a build with results of a derivation whose builder is a
program or one of those builtins at the point the build would run it, once
the outputs are found neither valid nor substitutable, as upstream refuses a
build it will not run: the build fails with `Cannot build` and the
derivation, a reason that only a user in `trusted-users` may have the daemon
run a builder, and a hint, and the connection goes on. A derivation that
needs an input so refused fails as a derivation with a failed dependency
does upstream. A check builds again, so it is refused. Such a client is
served every output that is valid already or that a cache holds, a build
whose builder is `builtin:fetchurl` without `unpack` or `builtin:buildenv`,
the queries, the paths it adds, and a store path named as a path, which is
substituted. Upstream's daemon builds for every client it admits, whatever
its builds run as. Once builds run as the build accounts of
[the Windows sandbox](windows-sandbox.md), an untrusted client's build is
served here too.

## How Windows is checked

The parity checks run on Linux, where CI has upstream Nix to compare
with. The evaluator and the hashing of store paths are the same code on
Windows, apart from the spellings above. The rest is checked on Windows
itself: CI builds nova-nix there and runs its test suite, checks
that a new store and its build directories are closed to other users and
that a store under a directory another account could change is refused,
runs the sandbox helper as build accounts under a test service, runs the
daemon as a service that `sc start` and `sc stop` control, installs it as
the service `daemon install` registers and checks the build accounts it
makes, has a standard user read and add to the store through it and
uninstalls it, and with each
change that lands builds the start of nova-pkgs' bootstrap chain,
from its seed to `kaem`, on x64 and Arm, and GNU Hello on x64. A pull
request that changes only light paths, such as documentation and the
evaluator, skips those builds, and the merge queue runs them. The Hello
check passes without building Hello when the cache lacks a rung of the
toolchain that a change altered.

## Where to read more

- [The Windows sandbox](windows-sandbox.md): how builds are to run as
  build accounts, and which of it is built.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli):
  the daemon's settings, and where Windows keeps `nix.conf` and profiles.
- [The API reference](https://novavero.ai/docs/nova-nix/reference/): the
  library's modules, the Windows-only ones among them.
