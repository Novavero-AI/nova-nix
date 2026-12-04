# Windows

On Windows nova-nix is a native x64 program with no POSIX layer under it,
and on Windows on Arm the same executable runs under x64 emulation. The
evaluator, the store and the builder are the code they are on Linux and
macOS. This page says where Windows changes how they work, and
[The Windows bootstrap](windows-bootstrap.md) how
[`pkgs/windows`](../../pkgs/windows) builds a toolchain on Windows itself
from a seed. The README's [Set up](../../README.md#set-up) section says
what a user needs to do.

## The store's location and access

The store is `C:\nix\store` ([`platformStoreDir`][path]), with its state in
`C:\nix\store\.nova-nix` as on every platform
([The store and builds](store-and-builds.md#layout)). Store paths are
hashed with `/nix/store` and expressions see `/nix/store/...`, so a
derivation evaluated on Windows has the paths it has elsewhere; the
`C:\nix\store` spelling appears only where a path meets the machine: a
file opened, a builder spawned, a database row, a path printed.

A directory created with no security descriptor takes the access list its
parent passes down, and a drive root passes down modify for every
signed-in user. So nova-nix creates each directory of a store with a
protected access list, which inherits nothing, in the same
`CreateDirectoryW` call that makes it ([`src/Nix/Store/Access.hs`],
[`cbits/nn_winfs.c`]):

| Directory | Full control | Read and execute |
| --- | --- | --- |
| The store and `.nova-nix` | the user, SYSTEM, Administrators | Users |
| A parent made on the way, such as `C:\nix` | the user, SYSTEM, Administrators | nobody else |
| A build directory | the user | nobody else |

The user is the one nova-nix runs as, and every grant is inherited by
what is made below. [install-nova-nix] gives `C:\nix` the same list as
the store's, and accepts a `C:\nix` nova-nix made. A directory that
already exists keeps the list it has, and is refused when any account
but the user, SYSTEM and Administrators can change it.

When a path is added, each file and directory in it gets the read-only
attribute and one modification time ([`src/Nix/Store/Metadata.hs`]). On a
directory the attribute does not stop entries being added or removed;
only an access list can. Registration gives each node one that no build
account may change, and where the machine has a local `nixbld` group the
store directory's list is laid out for build accounts in place of the
table's
([The Windows sandbox](windows-sandbox.md#the-stores-access-lists)).

## Links and Developer Mode

nova-nix makes native symbolic links: the symlinks a NAR holds, when it
is unpacked into a store path, the out-link `build` makes, and a
profile's links. Windows lets a process make one only in Developer Mode
or elevated. Without either, a path that holds a symlink fails to build
or download, with an error naming the link, rather than being stored in
a form whose NAR hash would differ ([`src/Nix/Store/Symlink.hs`]).

A Windows link is a file link or a directory link. A NAR's link is made
as what its target is, so a NAR's links are made after the rest of its
tree, each once its target exists. A profile's links all lead to
directories, and a rename cannot replace a directory link, so switching a
profile removes its link and makes it again
([`src/Nix/Profile/Generation.hs`]).

Where nova-nix needs no link it makes none. A record under
`gcroots/auto` is a regular file holding the out-link's path, a permanent
root can be a regular file named for its path, and `builtin:unpack` copies
an archive's symlink and hard-link entries ([`src/Nix/Builder/Unpack.hs`]).

## Path spellings

A path value is `/`-separated text, led by a drive such as `C:` where it
names one. A path rooted with no drive, such as
`/src/default.nix`, names that path on the store's drive, `C:` for the
default store, so it reads the same file from any current drive
([`qualifyPathText`][path]), and text under `/nix/store` resolves into the
store directory. The evaluation policy checks the same spelling the read
opens.

A builder gets its derivation's strings with `/nix/store/` rewritten to
the store directory followed by `/` ([`storeRewrite`][builder]), so it
sees `C:\nix\store/<hash>-<name>`. The seed stdenv's `setup.sh` respells
the paths it hands to configure and make with forward slashes,
`C:/nix/store/...`, since a backslash starts an escape in a sed script, a
C string and a word `sh` reads twice, and busybox and every Windows API
take `/` as well. For the same reason the bootstrap recipes hand store
paths to Mes and TinyCC in environment variables instead of compiling
them into strings. An output's references are found by the 32-character
hash alone ([`scanReferences`][store]), whichever spelling the build
wrote.

The store's own Win32 calls use the `\\?\` form, so a path longer than
`MAX_PATH` opens there as it does through GHC's I/O
([`src/Nix/Store/Win32Path.hs`]). An environment variable or argument,
UTF-16 on Windows, is read as the UTF-8 bytes a Nix string holds, and one
with an unpaired surrogate, which has no UTF-8 form, is refused
([`src/Nix/Environment.hs`]). A `.nix` file that begins with a UTF-16 or
UTF-8 byte-order mark, as Windows PowerShell's `>` writes one, is read in
that encoding.

## Case sensitivity

Windows compares names without regard to case, and a NAR can hold two
siblings whose names differ only by case. When one does, the directory
being unpacked is given NTFS's per-directory case-sensitivity flag while
it is still empty, the mechanism WSL uses, and both names are kept as
spelled ([`src/Nix/Store/CaseSensitive.hs`], [`src/Nix/Store.hs`]). Where
the flag is refused (a volume that is not NTFS, or a policy), the later
sibling takes upstream's case-hack suffix, `~nix~case~hack~<N>`, which
serialising strips again. Either way the path serialises back to the NAR
it was unpacked from. A source outside the store is read with the
case-hack on, as on macOS.

## The executable bit

A NAR records whether each file is executable, and Windows has no such
bit: what `System.Directory` reports comes from the file's extension.
nova-nix keeps the bit as an NTFS alternate data stream, `nova.exec`,
whose presence is the bit, set before a path is made read-only and
carried across copies ([`src/Nix/Store/ExecBit.hs`]). A file `tar.exe`
unpacks or `git` checks out has no stream, so an executable among them
hashes as a plain file when evaluation copies it to the store.

## How a build runs

A build takes the same steps as anywhere
([Building a derivation](store-and-builds.md#building-a-derivation)), in
`C:\nix\store\.nova-nix\builds\<hash>`, which only the user can open. The
builder is spawned through the process library, which calls
`CreateProcess`:

- The builder's whole process tree runs in a Win32 job object that kills
  it when closed, so an interrupt ends the builder's descendants too, and
  the build waits until every process in the tree has exited, not only
  the builder. The job also ends a process that meets an unhandled
  exception without starting Windows Error Reporting
  ([The Windows bootstrap](windows-bootstrap.md#the-process-audit) says
  why).
- Its environment holds, besides the build's variables, `SystemRoot`,
  `SystemDrive` and `windir` from nova-nix's own environment, `COMSPEC`
  made from `SystemRoot`, and `PATHEXT` fixed at `.COM;.EXE;.BAT;.CMD`
  ([`scrubAmbient`][builder]). Names compare without regard to case, so
  two spellings of one name never both reach the builder.
- Unless the derivation sets them, `PATH` is the builder's directory, its
  sibling `usr\bin`, `C:\Windows\System32` and `C:\Windows`, the first
  two left out for a builder named relative to the working directory, and
  `USERPROFILE` is the build directory.
- A `cmd.exe /c` builder gets its command as one string, unquoted, since
  `cmd.exe` does not split arguments as other programs do.
- An `i686-windows` derivation runs directly on x64 Windows, through
  WoW64.

Nothing else contains a build: a builder can read and write whatever the
user can and reach the network. No rule decides yet which builds may
reach the network, and the sandbox a build is to run in is
[below](#the-service-and-the-sandbox).

## The Windows package set

[`pkgs/windows/default.nix`](../../pkgs/windows/default.nix) is a package
set laid out as nixpkgs' is: a `by-name/<shard>/<name>/package.nix` per
package, each called with its dependencies from the set itself. It has
two stdenvs with one `mkDerivation` interface, both made only of tools
built from the seed:

- `stdenv` ([`pkgs/windows/stdenv`]): the seed stdenv's shell and tools
  with the ladder's native x86_64 GCC and binutils behind compiler and
  linker wrappers, building for `x86_64-windows`. Its fixup phase copies
  each DLL an output's programs and libraries import, and Windows does
  not provide, beside them. [`hello.nix`](../../pkgs/windows/hello.nix)
  and the set's other packages build with it.
- `seedStdenv`, the seed stdenv ([`pkgs/windows/seed-stdenv`]):
  busybox-w32's `sh` and applets, GNU make and TinyCC. binutils,
  MinGW-w64's headers and runtimes, and the ladder's GCC rungs but
  `gcc46` build with it, as `i686-windows` derivations
  ([how a rung is written](windows-bootstrap.md#how-a-rung-is-written)).

`rustPlatform` ([`pkgs/windows/rust`](../../pkgs/windows/rust)) builds Rust
programs with the `stdenv`, from a `Cargo.lock`: each crates.io crate it
names is a fixed-output fetch, and cargo runs `--frozen`. A dependency from
anywhere but crates.io, or one whose build script compiles C, is not
supported yet. Its `rustc` and `cargo` are
upstream's prebuilt binaries, which the ladder does not build ([how they
link](windows-bootstrap.md#rust)).
[`ripgrep`](../../pkgs/windows/by-name/ri/ripgrep/package.nix) is built
with it.

Sources are fixed-output fetches, and the first archives are unpacked
inside nova-nix; [The Windows bootstrap](windows-bootstrap.md#sources)
says how.

## The bootstrap from the seed

The seed ladder builds the set's toolchains on Windows itself from
[stage0-pe32]'s 1,623-byte seed, each rung an ordinary derivation built
by the rungs below it, through GNU Mes, TinyCC and GCC 4.6.4, 10 and 16
to the native x86_64 GCC the `stdenv` wraps.
[The Windows bootstrap](windows-bootstrap.md) says how it is written,
run and checked, and what remains.

## The service and the sandbox

- **The daemon** listens on the named pipe `\\.\pipe\nova-nix-daemon`
  ([`src/Nix/Daemon/Pipe.hs`]). It creates the pipe's first instance, so
  it does not start where another process already has the pipe; the
  pipe refuses clients on other machines, and its DACL gives SYSTEM and
  Administrators full control and Users the right to read and write
  data, not to create an instance. A daemon whose token holds
  Administrators enabled owns the pipe as Administrators and names no
  entry for its own account, so a process of that account that is not
  elevated cannot create an instance or rewrite the DACL; any other
  daemon owns the pipe as its account, which may create the next
  instance and no more. The daemon names a client by impersonating it as
  it connects, before reading from it, and matches the user and group
  SIDs of the client's token against `trusted-users` and `allowed-users`
  ([`src/Nix/Daemon/Auth.hs`]); a client is refused for
  `build-users-group` by the groups Windows holds for its account, not
  by the token it presents. A bare name in those settings is an account
  of the machine, and `trusted-users` defaults to the machine's
  administrators, by SID. Where no daemon has the pipe any user can make
  it, so a client reads the pipe's owner and integrity label before it
  sends anything and refuses a pipe that its own account, SYSTEM,
  Administrators or `NT SERVICE\nova-nix` does not own, or that a
  process below Medium integrity made. A process owns a pipe it makes as
  its own account, or as Administrators when its token holds that group
  enabled, as an elevated administrator's does, and as no other account
  unless it holds the restore privilege, which an elevated
  administrator's token also holds. So another user who is not
  elevated cannot make a pipe a client trusts, and any user can check a
  daemon that is elevated or a service.
- **The service** is not built: the daemon runs as whoever starts it. It
  is designed to run as a Windows service under the virtual account
  `NT SERVICE\nova-nix`, which would keep the store in place of the
  installing user, so that a user who cannot write the store builds into
  it through the service.
- **The sandbox.** Builds are to run as local build accounts, one per
  build slot, which the service logs on and starts through
  `nova-nix-sandbox`'s Windows backend.
  [The Windows sandbox](windows-sandbox.md) says how it works, why, and
  which of it is built.

[install-nova-nix]: https://github.com/Novavero-AI/install-nova-nix
[stage0-pe32]: https://github.com/Novavero-AI/stage0-pe32
[builder]: ../../src/Nix/Builder.hs
[path]: ../../src/Nix/Store/Path.hs
[store]: ../../src/Nix/Store.hs
[`cbits/nn_winfs.c`]: ../../cbits/nn_winfs.c
[`pkgs/windows/seed-stdenv`]: ../../pkgs/windows/seed-stdenv
[`pkgs/windows/stdenv`]: ../../pkgs/windows/stdenv
[`src/Nix/Builder/Unpack.hs`]: ../../src/Nix/Builder/Unpack.hs
[`src/Nix/Daemon/Auth.hs`]: ../../src/Nix/Daemon/Auth.hs
[`src/Nix/Daemon/Pipe.hs`]: ../../src/Nix/Daemon/Pipe.hs
[`src/Nix/Environment.hs`]: ../../src/Nix/Environment.hs
[`src/Nix/Profile/Generation.hs`]: ../../src/Nix/Profile/Generation.hs
[`src/Nix/Store.hs`]: ../../src/Nix/Store.hs
[`src/Nix/Store/Access.hs`]: ../../src/Nix/Store/Access.hs
[`src/Nix/Store/CaseSensitive.hs`]: ../../src/Nix/Store/CaseSensitive.hs
[`src/Nix/Store/ExecBit.hs`]: ../../src/Nix/Store/ExecBit.hs
[`src/Nix/Store/Metadata.hs`]: ../../src/Nix/Store/Metadata.hs
[`src/Nix/Store/Symlink.hs`]: ../../src/Nix/Store/Symlink.hs
[`src/Nix/Store/Win32Path.hs`]: ../../src/Nix/Store/Win32Path.hs
