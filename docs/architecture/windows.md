# Windows

On Windows nova-nix is a native x64 program with no POSIX layer under it, and
Windows 11 on Arm runs the same executable under x64 emulation. The evaluator,
the store and the builder are the code they are on Linux and macOS. What
Windows decides is where they meet the machine:

- where the store lives and who may change it
- how a path is spelled
- what NTFS cannot hold that a NAR records
- how a builder starts
- how a client reaches the daemon

Two properties hold through every choice below. A path unpacked on Windows
serializes back to the exact NAR it came from, so its hash still checks. And a
derivation evaluated on Windows has the store paths it has everywhere else,
with two exceptions:

- Nix source reads its line endings as LF. An expression saved with Windows
  line endings evaluates as its LF copy does, where on other systems an
  indented string keeps each CR. A file it copies into the store or reads keeps
  its bytes ([below](#path-spellings)).
- A source tree copied from outside the store that holds executable files has a
  different path than on Linux, since each of its files reads as not executable
  ([The executable bit](#the-executable-bit)).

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
appears only where a path meets the machine.

Builds are the reason the directory is fixed. A builder sees its store paths
under the store's real directory and writes them into what it makes, so the
compilers cache.novavero.ai serves name `C:/nix/store`. A store at another
directory computes the same paths, so it downloads those compilers from the
default cache all the same, and they name `C:/nix/store` rather than its own
directory.

To build the toolchain in a store at another directory, set `substituters =` in
`nix.conf` ([Configuration](../reference/configuration.md)), as [nova-pkgs'
bootstrap
guide](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md)
explains.

### The access lists of a store

A directory created with no security descriptor takes the access list its
parent passes down, and a drive root passes down modify for every signed-in
user. A store made that way would let any user replace store paths or the
database. So nova-nix gives each directory of a store a protected access list,
one that inherits nothing. The `CreateDirectoryW` call that makes the directory
sets the list, so the directory never exists with the one its parent would pass
down:

| Directory | Full control | Read and execute |
| --- | --- | --- |
| The store and `.nova-nix` | the user, SYSTEM, Administrators | Users |
| A parent made on the way, such as `C:\nix` | the user, SYSTEM, Administrators | Users, on the parent itself and nothing it holds |
| A build directory | the user | nobody else |

The user is the one nova-nix runs as. What is made below each directory
inherits its grants, except the read and execute that a parent gives Users,
which its entries do not inherit.

Users can list a parent because the C runtime that GNU bash, make and gcc link
against finds a directory for `stat` by listing the directory above it. A build
that resolves a path below `C:\nix` therefore needs to list `C:\nix`.
`nova-nix self install` gives `C:\nix` the store's list.

A directory that already exists keeps the list it has, and is used only when no
account but the user, SYSTEM and Administrators can change it. Where
nova-nix is not installed, another user can make `C:\nix` first, and as its owner
move the store aside and put a store and database of their own in its place.

A lock can be taken through a handle opened only to read. So a lock file is
created with a protected access list of its own: full control for the user,
SYSTEM and Administrators, and nothing for anyone else. A lock file already
there that one of those accounts owns is given the same list when it is locked.

The lock files of store paths are in the `locks` directory of `.nova-nix`, not
beside the paths as upstream keeps them: a build account may create an entry in
the store directory, and could take a lock file's name first.

When a path is added, each file and directory in it gets the read-only
attribute and one modification time. On a directory the attribute does not stop
entries being added or removed; only an access list does. So registration also
gives each node an owner and a protected list that no build account may change.
An access list is no part of a NAR, so the path's hash is unchanged.

On a machine with build accounts the store's lists are laid out for them, as
[the Windows sandbox
reference](../reference/windows-sandbox.md#the-stores-access-lists) describes.

## Path spellings

A path value is `/`-separated text, led by a drive such as `C:` when it names
one:

- A rooted path with no drive, such as `/src/default.nix`, names that path on
  the store's drive, so it reads the same file whatever drive is current. Text
  under `/nix/store` resolves into the store directory.
- In such a path, a first component spelled like a drive is that drive's root.
  So `/. + "C:\\x"` is `C:/x`, the value the path has when nova-nix makes it
  from a native spelling, and `/. + "C:"` is `C:/`.
- A component spelled like a drive anywhere else in a path value is a name, so
  `C:/D:/x` is read where Windows reads `C:\D:\x`.
- A search path entry rooted with no drive, such as `-I /C:/x`, is read as a
  path value is.
- A link whose target is rooted and led by a component spelled like a drive
  (`\D:\x`) is left for Windows to resolve, as a link to a UNC path or a device
  is. A volume mount point is a mount, entered as a directory.

The evaluation policy checks the spelling the read then opens, so the path
checked is the path read.

`NIX_PATH` is cut at its colons, as upstream cuts it, but for a colon after a
drive's letter that `/` or `\` follows. That colon stays in its entry, so
`nixpkgs=C:\src\nixpkgs` is one entry. Upstream, and nova-nix on Linux and
macOS, cut it there.

An entry also keeps the whitespace inside it, so `C:\Program Files\x` is one
entry. Upstream, and nova-nix on Linux and macOS, cut every entry at
whitespace.

A builder gets its derivation's strings with `/nix/store/` rewritten to the
store's directory, so it sees an input as `C:\nix\store/<hash>-<name>`, a
backslash and then a slash. The paths of its own outputs, in `$out` and in the
placeholders, are `C:\nix\store\<hash>-<name>`, with backslashes throughout.
Whatever spelling a build then writes into its outputs, references are found by
the 32-character hash alone.

Text crosses into Windows in UTF-16, and a Nix string is bytes:

- An environment variable or a command-line argument becomes the UTF-8 bytes of
  its UTF-16. One holding an unpaired surrogate, which has no UTF-8 form, is
  refused rather than approximated.
- A `.nix` file that begins with a UTF-16 or UTF-8 byte-order mark is read in
  that encoding. Every source's line endings, CRLF or a bare CR, read as LF.

The store's own Win32 calls take paths in the `\\?\` form, so a path longer
than `MAX_PATH` opens there as it does through GHC's file functions. The call
that sets a directory's case sensitivity takes the path as given. Past
`MAX_PATH` it fails, which falls back to the case-hack
([below](#names-that-differ-only-by-case)).

## What NTFS does not hold

A NAR records three things that a Windows file system does not hold as a
Linux one does: symbolic links, an executable bit, and sibling names that
differ only by case. For each, nova-nix keeps the NAR's meaning on disk
rather than an approximation of it.

A NAR can also name an entry Windows cannot hold at all. nova-nix refuses such
a path whichever way it arrives, and never writes that entry. It refuses a
link target with no UTF-16 form, and a directory entry name that:

- holds a character Win32 reserves (`<`, `>`, `:`, `"`, `\`, `|`, `?`, `*` or a
  control)
- is a Windows device name
- ends in a dot or a space
- has no UTF-16 form

### Symbolic links

nova-nix makes native symbolic links: those a NAR holds, the `result` link a
build makes, and a profile's links. Windows lets a process make one only in
Developer Mode, elevated, or with the privilege to create symbolic links.
`nova-nix daemon install` grants the service's account that privilege, so the
service stores a path that holds a link with Developer Mode off. A build
account does not have it.

Without Developer Mode, elevation or the privilege, downloading a path that
holds a link fails with an error naming the link, and a build whose own tool
makes a link fails with that tool's error. Storing a copy of the target in its
place would store content that does not match the path's own address.

A Windows link is either a file link or a directory link, and a NAR's link is
made as whichever its target is. So a NAR's links are made after the rest of
its tree, each after the links its target resolves through, and each link's
kind is read off the real target.

A profile's links all lead to directories, and a rename cannot replace a
directory link. So a profile switch removes the old link and makes the new one,
putting the old one back if that fails. The switch is not atomic as a rename
over a POSIX link is: the profile is absent while it runs.

Where nova-nix needs no link it makes none, so less depends on Developer Mode.
A garbage-collector root for an out-link is a regular file holding the link's
path. `builtin:unpack` copies the target of an archive's symbolic and hard
links, on every platform, so its output does not depend on whether the machine
can make links.

### The executable bit

A NAR records whether each file is executable. Windows has no such bit, and
what GHC's directory library reports comes from the file's extension, so a NAR
read back through it would lose the bit and fail its hash. nova-nix keeps the
bit as an NTFS alternate data stream named `nova.exec`, whose presence is the
bit. It is set before a path is made read-only and carried across copies.

A file that nova-nix did not write has no stream. So when evaluation copies a
source tree from outside the store, every file in it reads as not executable.
The tree's store path then differs from its Linux path when a file in it is
executable there.

### Names that differ only by case

Windows compares names without regard to case, and a NAR can hold two siblings
whose names differ only by case. How both are kept depends on how the path
arrives:

- When the whole tree is known before it is written, the directory gets NTFS's
  per-directory case-sensitivity flag while it is still empty, the mechanism
  WSL uses, and both names are kept as spelled.
- When the NAR is unpacked as it arrives, as a download is, the later sibling
  takes upstream's case-hack suffix, `~nix~case~hack~<N>`. The flag can be set
  only on an empty directory, and a stream does not say which names follow.

Where the flag is refused, as on a volume that is not NTFS, the later sibling
takes the suffix too. Serializing strips the suffix again, so either way the
path serializes back to the NAR it came from.

## How a build runs

This section describes a build by a process that cannot start one as another
account, such as a `nova-nix` you run yourself. The installed service can, and
runs each build as a build account, by default in a container ([The Windows
sandbox](windows-sandbox.md)). The environment below is the same for both.

A build takes the same steps as on any platform ([Building a
derivation](store-and-builds.md#building-a-derivation)), in a build directory
only the user can open. The builder is started through GHC's process library,
which calls `CreateProcess`, and its whole process tree runs in a Win32 job
object:

- An interrupt ends the builder's descendants too. Terminating the builder
  terminates the job, and so every process in it, and the build waits until
  every process in the tree has exited, not only the builder.
- A process in the job that meets an unhandled exception ends at once with the
  exception's code. A configure test meets one when it divides by zero to see
  whether that raises `SIGFPE`.

Without that second rule Windows Error Reporting would start `WerFault.exe`
inside the job, a program from outside the store that can wait on a dialog no
one answers. It is a job limit, which holds for every process; an error mode
would not, since each process may replace the one it inherits, as busybox-w32
does.

Nothing else contains such a build. A builder can read and write whatever the
user can, and reach the network whether or not the derivation is fixed-output.

### The builder's environment

The builder's environment holds the build's variables and those in the table.
From nova-nix's own environment it gets only the table's first row and, for a
fixed-output derivation, the variables `impureEnvVars` lists:

| Variable | Value |
| --- | --- |
| `SystemRoot`, `SystemDrive` and `windir` | the values nova-nix's environment holds |
| `COMSPEC` | made from `SystemRoot` |
| `PATHEXT` | `.COM;.EXE;.BAT;.CMD` |
| `USERPROFILE`, unless the derivation sets it | the build directory |
| `PATH`, unless the derivation sets it | the builder's directory, its sibling `usr\bin`, then `C:\Windows\System32` and `C:\Windows` |

The variables of `impureEnvVars` win over the derivation's own. Names compare
without regard to case, so two spellings of one name never both reach the
builder.

`PATH` does not decide every program. Where one starts another by its bare name
through `CreateProcess`, Windows looks in `System32` and the Windows directory
before `PATH`. Build tools share the names `curl`, `expand`, `find`, `sort`,
`tar`, `timeout` and `whoami` with programs there, and `bash` too on a machine
with WSL. nova-nix does not hide them from a build: every program loads its
libraries from `System32`, and a program whose folder can be read is found in
it. So where a Rust build script or a Python script starts one of these tools,
the derivation has to give it the tool's full path. bash, busybox-w32 and make
search `PATH` themselves.

A builder named relative to the working directory adds none of its own
directories to `PATH`. The working directory is the build directory, and a file
the build writes there would otherwise resolve ahead of every tool.

A `cmd.exe /c` builder gets its command as one string, since `cmd.exe` does not
split its arguments as other programs do.

An `i686-windows` derivation runs directly, through WoW64. On ARM64 Windows,
which runs the x64 nova-nix under emulation, so does an `aarch64-windows` one.
`extra-platforms` names both by default.

### Shells and bash

nova-nix starts whatever program a derivation names and brings no shell of its
own. nova-pkgs' standard environment runs every package's build with GNU Bash,
whose builder is `bash.exe`. busybox-w32's `sh` runs only the seed and
bootstrap environments, which come before Bash.

The standard environment's setup script respells the store paths it hands on
with forward slashes. A backslash starts an escape in a `sed` script, a C
string and a word a shell reads twice, while busybox and the Windows API take
`/` as well.

Windows has no `fork`, so that Bash starts a program as a new process and runs
a subshell or a command substitution in a copy of itself, as [the bootstrap
guide](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md#bash)
explains.

`develop` and `print-dev-env` replay the environment a bash builder sets up,
captured through upstream's `get-env.sh`. `develop` then starts a shell with
it. On Windows that shell is the derivation's builder, the program the capture
ran when it built the environment.

Both commands therefore refuse a derivation whose builder is not `bash` or
`bash.exe`, such as busybox's `sh`. `develop` also refuses one for a system
this machine does not run itself, since the shell is started directly where a
build would start its builder through a launcher.

Windows has no exec, so `develop` starts the shell as a child, ignores Ctrl+C
and Ctrl+Break while it runs, removes its temporary files when it ends, and
exits with its status.

## The daemon and the service

### The daemon's pipe

Windows has no Unix socket that names its peer, so the daemon listens on a
named pipe, `\\.\pipe\nova-nix-daemon`, and names each client by the token the
client connected with. It impersonates the client as it connects, before
reading anything from it, and matches the token's user and groups against
`trusted-users` and `allowed-users`.

Windows has no root, so `trusted-users` defaults to the machine's
Administrators group, named by its SID. Whether a client belongs to
`build-users-group` is read from its account, not from the token it presents,
which it can shape. [Who may
connect](../reference/daemon.md#who-may-connect) says how those settings name
accounts.

While the daemon runs, no other user can take a client in its place. The daemon
creates the pipe's first instance, so it does not start where another process
already has the pipe. The pipe's access list lets Users read and write data but
not create an instance.

Where no daemon has the pipe, any user can create it. So a client reads the
pipe's owner and integrity label before it sends anything. It trusts a pipe
owned by its own account, SYSTEM, Administrators or `NT SERVICE\nova-nix`, made
at Medium integrity or above.

A process can own what it creates only as its own account or as a group its
token holds enabled for ownership, as an elevated administrator's holds
Administrators, unless it holds the restore privilege. So another user who is
not elevated cannot make a pipe a client trusts.

### The service

Started by the Service Control Manager, the daemon runs as a Windows service.
It reports its state, stops when it is asked to stop or the machine shuts down,
and writes what it says to the Application event log under the source
`nova-nix`. Started any other way, it runs in the console as whoever starts it.

`nova-nix daemon install`, from an elevated session, registers it as the
service `nova-nix`, which starts at boot and runs as the virtual account
`NT SERVICE\nova-nix`. A start trigger on the daemon's pipe has the Service
Control Manager start it for a client that finds it stopped, as systemd starts
upstream's daemon for a client of its socket. A disabled service is not started,
which is how an install, an upgrade and an uninstall keep it stopped.
`nova-nix daemon uninstall` removes it. [The Windows
service](../reference/daemon.md#the-windows-service) lists what it is
registered with.

| The install makes | The uninstall |
| --- | --- |
| the local groups `nixbld` and `nixfod`, the build accounts in them and the filters that stop the sockets of `nixbld` ([The build accounts the install makes](../reference/windows-sandbox.md#the-build-accounts-the-install-makes)) | removes them |
| the service `nova-nix-devices`, which the service starts to give a build's container the access to `NUL` and the mount point manager that Windows Server's lists do not grant it ([The devices a container opens](../reference/windows-sandbox.md#the-devices-a-container-opens)) | deletes it |
| `%ProgramData%\nix`, the folder of the system `nix.conf`, which the service checks before it reads the file ([Configuration](../reference/configuration.md#the-system-file-on-windows)) | leaves it |
| the store, where there is none | hands it back and keeps it |

### The store the service keeps

The service keeps the store in place of the user who installed. The store's
root is the directory that holds the store directory, `C:\nix` for the default
store, or the store directory itself where it sits directly in a drive's root.
The install hands over the root and every node under it, but for System Volume
Information in a mounted volume's root:

- It replaces that user with the service in each access list.
- It replaces every other administrator who can change the root, the store
  directory or the state directory in the same way. The one who ran an uninstall
  that kept the store is one, so another administrator can install over it.
- It gives a node one of these users owned to Administrators, not to the
  service. An elevated administrator may assign Administrators as an owner, where
  the service's SID is one only a process with the restore privilege may.
- A node another account owns keeps its owner.

The service is then the one account that writes the store. A user who cannot
write it reads it and has paths added to it through the service, and builds
through it, as a build slot, whether or not `trusted-users` names them.

A build's programs need to list the root to resolve a path below it ([The
access lists of a store](#the-access-lists-of-a-store)). So a root that is not
the store directory also gets read and execute for Users on itself, where none
of its entries gives it.

The service checks that Users can list the root each time it starts. Where they
cannot, as on a root whose install gave Users no entry, it says so in the event
log, naming `nova-nix daemon install`, and runs on. The install gives the root
the entry.

The containers builds run in need the same of each directory on the way to the
build. Each directory from the drive's root to the one that holds the build
directories gets an entry of its own that lets them list it, which the
uninstall takes off again ([The directories on the way to the
store](../reference/windows-sandbox.md#the-directories-on-the-way-to-the-store)).

### The path of the service's store

The store's path must be the volume's own, as upstream Nix requires of a store
and its parent directories, which it refuses as symlinks. nova-nix has no
`allow-symlinked-store` setting, so a link is always refused, but for the one
exception below. The path must keep these rules:

- It begins with a drive letter, so a network, extended-length or device path
  is refused as given.
- Neither the drive nor any directory on the path from the drive's root down
  may be a link. nova-nix counts what plays a symlink's part on Windows as one:
  a symbolic link, a junction, a volume mount point, and a drive letter made by
  `subst` or `net use`. The first found is refused in upstream's words, naming
  it and where it leads. The one exception is a root, other than the store
  directory itself, that is the folder a volume is mounted in, which the mount
  manager must report mounted there: the handover goes down from the volume's
  root and hands over the folder as well.
- No part of the path may end in a space or a dot. Windows drops either from
  the end of the last part of a path and, but for a single dot, keeps it in the
  others. A check of the path up to a directory and an open of the path through
  it would then not look at the same directory.

To find a link, each directory below the drive's root is opened as itself and
asked whether it is one. The drive's root is asked for its final path, which is
the drive's own only where the drive is a volume's root.

A directory of the path that exists is first taken by the name its volume gives
it, and the service is registered for the path so spelled. So a short 8.3 name
is the long name it stands for, the entries of the root are compared by the
names a listing of it shows, and no directory is made under a short spelling.

### The root and the directories above it

The install makes no directory above the root. It changes those there only by
the entries it adds to their access lists for the containers and, on the system
drive's root, for the build accounts' groups. It refuses a store unless these
hold:

- Each directory above the root exists, and no account but the service, SYSTEM
  and Administrators can change it, since an account that could change one
  could replace the root. Making it changeable by administrators alone, keeping
  Users' read and execute, mends one that is not.
- The drive's root and every directory above the root let Everyone,
  Authenticated Users or Users list them. The programs of a build find each
  directory on the way to a path by listing the one above it, so a store below
  one the build accounts cannot list would install and could build nothing. The
  refusal names the directory and says to give Users read and execute on it.
- The root holds the store directory alone, so that handing over everything in
  it hands over nothing else. A mounted volume's root may hold System Volume
  Information too, which is not handed over.
- The root and the state directory pass the service's own check of a store as
  the install leaves them, so that an install cannot leave a store the service
  refuses.

The drive's root is not closed by default, since any account may create a
folder in it, and the install does not close it. But an account that could
delete or rename an entry of it, change its list or its owner, or own it, could
replace the first directory the install makes or keeps there. So only these
accounts may be able to do any of that:

- SYSTEM, Administrators and TrustedInstaller
- the service's own account, `NT SERVICE\nova-nix`
- an account that is a member of Administrators

The default lists of the root of the system volume of Windows Server 2025, and
of a volume just formatted there, meet this.

### The store directory the install finds

A store directory below the root is given the owner, list and label of a
service's store whatever its list was. Where it was there before the install:

- Only the accounts the drive's root is held to may be able to delete or rename
  an entry of it, delete it, or change its list or its owner. Any other could
  replace the state directory in it.
- The user who installs, the service, SYSTEM or Administrators must own it,
  since a handover leaves what another account owns in it that account's.

A store directory directly in a drive's root is itself the root. Any user can
make a directory there, and it takes the list the drive's root passes down, so
that other accounts can add entries to it and rename it away.

Such a store directory must therefore pass the service's check as the install
leaves it. The list an earlier install gave it passes, and the list a drive's
root passes down does not. The refusal says to remove the directory, where it
holds no store, for the install to make it.

### A store the install makes

Where a store does not exist, the install makes the root, the store directory
and the state directory `.nova-nix`, whichever are missing, each inside the one
before.

Each is made by its own name through the handle of the directory that holds it.
The call gives it its owner, Administrators, and a protected access list, so it
never exists with the list its parent would pass down. These are the owner and
list a handover leaves on a directory the user made:

- The service, SYSTEM and Administrators alone can change the root. Users can
  list it: read and execute on the root itself, passed down to nothing it
  holds.
- The state directory and the store directory add read and execute for Users to
  what they hold. The install then gives the store directory the list of a
  service's store, as it does for one that was there.

The parent of a root the install makes must be a directory, not a link, on an
NTFS volume. The database is not made: the service makes it when it first
starts.

What is to be made is found before the first change, so a store the install
cannot make is refused before anything is written. It is made before anything
that exists is handed over, so a name that something takes between the check
and the call that makes it fails the install with nothing of the store changed.

That name is left as it is, nothing is made in it, and the message says to
inspect it and to remove it if it is not the user's.

A failure after a directory is made, of a later directory or of a node, names
the directories made. They stay closed to every account but the service, SYSTEM
and Administrators, and `nova-nix daemon uninstall --store` hands them back.

### The walk of the handover

The account that runs the install must be a user's, as an elevated
administrator's is. SYSTEM, Administrators and the service are refused, since a
store already trusts them and the handover would replace their entries.

The install walks the root twice. The first pass reads every node and finds
every refusal, before the second writes the first node. The service is
registered last, so a refusal changes nothing. A run that fails while writing
leaves nodes handed over and directories made, which running it again finishes.

Each node is opened once, for reading its attributes and its owner and access
list, for changing the last two, and for listing a directory. It is opened for
nothing else, with no right to its data or to delete it: a process that holds
the file open could refuse to share those, as the daemon holds a store's
database.

A node's security is read, listed and written through that handle, by the call
that changes the node alone. The usual call passes the inheritable entries of
an access list on to the node's existing children, which the walk writes
itself.

A directory's entries are opened by the file IDs it lists them with, so no path
is resolved twice and a link swapped in during the walk is not followed. That
is why the store must be on NTFS: a Dev Drive's file IDs are 128 bits wide. A
link is handed over as itself and never followed.

A file has one security for all its names. So a file with a name in a directory
outside the root is refused, since handing it over would hand over that name
too. The directories the first pass entered say which names are inside the
root, so a name made outside the root in between is refused as well.

A node with an entry the install cannot carry over, or with no access list, is
refused only where the install would have to change it. A node that names the
user neither as its owner nor in its access list keeps its owner and its
entries, and one in a store path is given the entry for the builds' containers
where it lacks it.

The pass that writes holds to the directories the first pass found. Before it
writes any node below, it holds the root, the store directory and the state
directory each to the directory the first pass entered at its path, by its file
ID. It checks the root as it is opened, and the other two in the listing of the
directory that holds each.

A slot a build set aside is marked by a file ending in `.quarantine` in the
build accounts' directory. The pass that writes gives the slots back as it
enters that directory, removing each file through the directory's handle once
the three directories are held. So such a file is not among what the handover
changes, and no path is followed to it.

### The service's executable

An account that could replace the service's executable could replace the
program that holds the store. So the install refuses the executable, and each
directory above it but the drive's root, unless all of these hold:

- SYSTEM, Administrators or TrustedInstaller owns it
- it has an access list, and no other account can change it
- the service, or a group its token holds, can read and run it

nova-nix installed under Program Files meets that. A folder an elevated
administrator makes can be owned by that administrator's own account, one under
Program Files included. That is refused, as any owner but those three is. The
service makes the same check of its own executable each time it starts.

### What the uninstall hands back

The uninstall hands the store to the user who runs it, not whoever installed,
because nothing records who that was. It hands back the store the service's
command line names, or the one `--store` names, which is how a store is handed
back once its service is gone. Nothing then records which store it served, so
`--store` is taken as given, and another store that exists is handed back in
its place.

It makes the install's checks of the account that runs it, of the root's
entries, of every node and of the volume. It does not check the directories
above the root or make the service's own check of a store, since nothing is
handed to the service. A root that does not exist has nothing to hand back.

Where a group of the build accounts that an install made is still there (a
domain controller has none), two kinds of store directory are refused:

- one that is not there or cannot be read, since nothing then shows whether the
  store still has entries for the groups
- one that is a link, since the hand back does not enter a link

### The service's privileges

The service's token keeps SeChangeNotifyPrivilege and the three privileges the
install grants its account, and no other:

| Privilege | What it allows | Who enables it |
| --- | --- | --- |
| SeAssignPrimaryTokenPrivilege and SeIncreaseQuotaPrivilege | starting a process as another account | the sandbox helper, for the call that starts a builder alone |
| SeCreateSymbolicLinkPrivilege | creating a symbolic link | `CreateSymbolicLinkW`, for the length of the call, where its caller's token holds it |

The service disables all three in its own token as it starts. It creates a
symbolic link wherever it writes one into the store:

- for a path it substitutes or imports that holds one
- for an output it copies
- for a link of an output whose target it rewrites
- for the output of `builtin:buildenv`

A service the install registers does not start where its account lacks one of
the three, as where Group Policy defines the right and leaves the account out
([A service that does not
start](../reference/windows-sandbox.md#a-service-that-does-not-start) says how
to mend it).

A service an earlier release registered, whose token lacks
SeCreateSymbolicLinkPrivilege, says so in the event log each time it starts,
naming `nova-nix daemon install`, and runs on. It fails to store a path that
holds a symbolic link until the install runs again.

The daemon reads a client's identity from the pipe and acts as no client.

### Builds through the service

A service that holds the privileges that start a process as another account
runs a program only as a build slot. The one `daemon install` registers holds
them, as a daemon run as SYSTEM, LocalService or NetworkService does. What a
service does with a program depends on its token and its own configuration
([Who builds as a slot](../reference/windows-sandbox.md#who-builds-as-a-slot)):

| The service's token | Its `build-users-group` | A program |
| --- | --- | --- |
| holds both privileges | names a group | runs as a slot |
| holds both privileges | is set to nothing | is run for no client, and the service says it builds only as build accounts |
| holds SeChangeNotifyPrivilege alone | is set to nothing | runs as the service's own account, for a client it trusts |
| lacks one of the two, as an earlier release's does, in any other case | either | is run for no client, one it trusts included; the service says to run `nova-nix daemon install`, naming any privilege its token holds besides SeChangeNotifyPrivilege |

A client's `build-users-group` is ignored. A client `trusted-users` does not
name has its programs built as a slot too, in a container of the build's own
under `sandbox = true`, the default here, which it cannot change ([The
container](windows-sandbox.md#the-container)).

A builtin runs in the daemon's own process as its account, which holds the
privileges, where upstream runs one in a sandboxed child as a build user. Every
builtin runs for a client the daemon trusts, `builtin:unpack` and
`builtin:fetchzip` among them. One that decodes data the client supplies is
refused to a client it does not trust.

The daemon refuses such a build at the point it would run it, once the outputs
are found neither valid nor substitutable, as upstream refuses a build it will
not run. It serves such a client what is valid already or that a cache holds.
[What a client it does not trust may
do](../reference/daemon.md#what-a-client-it-does-not-trust-may-do) lists the
builtins. Upstream's daemon builds for every client it admits.

## How Windows is checked

The parity checks run on Linux, where CI has upstream Nix to compare with. The
evaluator and the hashing of store paths are the same code on Windows, apart
from the spellings above. The rest is checked on Windows itself, where CI:

- builds nova-nix and runs its test suite
- checks that a new store and its build directories are closed to other users,
  and that a store under a directory another account could change is refused
- runs the sandbox helper as build accounts under a test service
- runs the daemon as a service started and stopped through the Service Control
  Manager
- installs it as the service `daemon install` registers, checks the build
  accounts it makes, and uninstalls it
- installs, upgrades and uninstalls nova-nix with its `self` commands, for one
  user and for every user, and sets up a store on a volume mounted at `C:\nix`
- has a standard user read the store, add to it, substitute into it and build
  GNU Hello through the service, with Developer Mode off, both as a user the
  service trusts and as one it does not
- builds, with each change that lands, the start of nova-pkgs' bootstrap chain,
  from its seed to `kaem`, on x64 and Arm, and GNU Hello on x64

A pull request that changes only light paths, such as documentation and the
evaluator, skips the nova-pkgs builds, and the merge queue runs them. The Hello
check passes without building Hello when the cache lacks a rung of the
toolchain that a change altered.

## Where to read more

- [The Windows sandbox](windows-sandbox.md): how the service runs a build
  as a build account in a container, why, and what that does not stop.
- [Windows sandbox reference](../reference/windows-sandbox.md): every rule,
  access list, limit and gap of it.
- [Daemon reference](../reference/daemon.md): whom the daemon admits, what it
  does for them, and how the service is registered.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli):
  the daemon's settings, and where Windows keeps `nix.conf` and profiles.
- [The API reference](https://novavero.ai/docs/nova-nix/reference/): the
  library's modules, the Windows-only ones among them.
