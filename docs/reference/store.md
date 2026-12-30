# The store

nova-nix keeps what it builds and downloads in a store directory, with its own
database inside it under `.nova-nix/`. Every command takes `--store DIR` to use
another directory, and nix.conf's `store` setting and `NIX_REMOTE` choose one
too.

Give nova-nix a store of its own: where upstream Nix is installed, name another
directory with `--store`. nova-nix does not read upstream Nix's database, so in
a store upstream Nix also manages, `nova-nix store gc` would delete upstream's
paths, and a build would replace the upstream paths it builds or downloads. A
command that opens such a store itself refuses it before writing to it, and the
[command-line reference](https://novavero.ai/docs/nova-nix/cli) says when each
command does.

For a store at `/nix/store`, nova-nix does read the roots upstream's clients
keep under `/nix/var/nix`, but a root keeps only a path nova-nix's own database
holds.

The files of a store path can name a store directory:

- A build in a store other than `/nix/store` or `C:\nix\store` may write that
  store's directory into its output, as an output that records its own path
  does. The output then differs from upstream's at the same store path.
- A path substituted from a cache is unpacked as the cache built it, since
  nova-nix rewrites nothing in a NAR. A program built for `/nix/store`
  (`C:/nix/store` for cache.novavero.ai) keeps that path inside it, and finds
  what it refers to only in a store at that directory.

A `nova-nix` command opens the store itself where its process can write it.
Otherwise it goes through a daemon, nova-nix's or upstream's, when one is
there. On Windows it starts nova-nix's service where the service is stopped.
`--store` chooses, and `nova-nix --help` says how.

`nova-nix daemon` serves the store to other users' clients in upstream Nix's
protocol, over a Unix socket as `nix daemon` does, or on Windows over the named
pipe `\\.\pipe\nova-nix-daemon`. The [daemon reference](daemon.md) says which
clients it admits and trusts, and what it does for them.

## Windows

The store is `C:\nix\store`. Installing nova-nix creates `C:\nix` so that only
you, SYSTEM and Administrators can change it, and nova-nix creates a store
directory with the same permissions. A `C:\nix` that nova-nix creates as it
makes a store, where it is not installed, lets other users list it and nothing
more; an install accepts it and gives it its own permissions.

nova-nix refuses a store when the store directory, or a directory on the way to
it below the drive root, is owned by another account or lets one change it. The
error names the directory to move aside.

Turn on Developer Mode (Settings, For developers). nova-nix makes native
symlinks, inside store paths and for the `result` link a build makes, and
Windows allows them only in Developer Mode or an elevated shell. Without
either, building or downloading a path that holds a symlink fails, and so does
a build's `result` link, unless `--no-out-link` is given.

### The service

To let users who cannot write the store use it, install the daemon as a
service. [Install nova-nix for every
user](https://github.com/Novavero-AI/install-nova-nix/blob/main/docs/guides/multi-user.md#on-windows)
does it with the installer. By hand, from a terminal started as an
administrator, run the copy of nova-nix that only administrators can change,
such as one under Program Files:

```powershell
nova-nix daemon install
```

The service `nova-nix` starts at boot, and when a command needs it, and runs as
`NT SERVICE\nova-nix`; start it now with `Start-Service nova-nix`. The install
gives that account the store, so other users read it and add to it through the
daemon's pipe and cannot write it themselves.

The install hands over the directory that holds the store directory, `C:\nix`
for the default store, and everything in it. It makes whichever of that
directory, the store directory and `.nova-nix` is missing, so a store that was
never used can be installed. It is refused unless:

- the directory it hands over holds nothing but the store directory, and System
  Volume Information where a volume is mounted there
- the store is on NTFS, which a ReFS Dev Drive is not
- each directory above `C:\nix` already exists
- `nova-nix-sandbox.exe`, through which the service runs every program a build
  starts, sits beside `nova-nix.exe`, where only administrators can change it
  and the directories above it

| Command, from an elevated terminal | What it does |
| --- | --- |
| `nova-nix daemon install --store DIR` | installs the service for the store `DIR` |
| `nova-nix daemon uninstall` | removes the service and gives the store back to you |
| `nova-nix daemon uninstall --store DIR` | gives back the store of a service that is already removed |

Everything that can refuse either command is checked before the first change.
[A dry run](daemon.md#a-dry-run) makes the checks alone. These pages list what
is checked and changed:

- the store and the folders above it: [The daemon and the
  service](../architecture/windows.md#the-daemon-and-the-service)
- the build accounts, the filters and the access lists: [Windows sandbox
  reference](windows-sandbox.md#the-build-accounts-the-install-makes)
- the system `nix.conf`:
  [Configuration](configuration.md#the-system-file-on-windows)
- the service itself: [Daemon reference](daemon.md#the-windows-service)

### What the install makes

The install makes two local groups and the accounts in them, which run the
builds:

| Group | Accounts | Builds | How many |
| --- | --- | --- | --- |
| `nixbld` | `nixbld1`, `nixbld2` and on | those that are not fixed-output | `--build-accounts`, or at least 32 |
| `nixfod` | `nixfod1` and on | the fixed-output ones | `--fixed-output-accounts`, or at least 8 |

It also makes these changes:

- The accounts' passwords are written to `.nova-nix\build-account-passwords` in
  the store directory, readable by Administrators, SYSTEM and the service
  alone.
- Filters added to the Windows Filtering Platform stop the sockets of `nixbld`,
  so a build that is not fixed-output cannot bind, connect, accept or receive.
  They do not stop name resolution or what the system does for a build.
- The service's account is granted three privileges. Two start a process as
  another account, so the service runs each build as one of the build accounts.
  One creates a symbolic link, so the service can store a path that holds one
  without Developer Mode.
- A second service, `nova-nix-devices`, is registered. It opens to a build's
  container the devices it needs, and `nova-nix` starts it when it needs it.
- The store directory gets the owner, the access list and the label of a store
  the service keeps, which name the build accounts' groups, whatever it had
  before ([The store's access
  lists](windows-sandbox.md#the-store-directory)).
- `%ProgramData%\nix`, the folder of the system `nix.conf`, is made. The
  service stops rather than read a system `nix.conf` that another account can
  change, or reach through a link ([Configuration](configuration.md)).

Each command that makes a link to keep a path through the service, such as
`result` or the link of a profile's generation, adds an entry to the access
list of that link. It grants `NT SERVICE\nova-nix` the right to read the link's
attributes and where it leads, and nothing on what it leads to or on the folder
it is in. A command that changes a profile, rolls it back or deletes its old
generations adds the entry to the link of each generation that stays and lacks
it, and records the link as a root again. An uninstall leaves the entry.

The service can read the link only on a local drive. A link on a share, or on a
drive letter mapped to one, gets no entry, and the command warns. A letter that
`subst` made exists for the sign-in that made it alone, so the service does not
have it.

By default each build runs in a container of its own as well, and `sandbox`
changes that. [The Windows sandbox](../architecture/windows-sandbox.md)
explains the design, and the [Windows sandbox reference](windows-sandbox.md) has
every rule, limit and gap.

A domain controller, a group or an account of those names that nova-nix did not
make, and a machine whose Base Filtering Engine is not running, are refused
before anything changes.

### The store on another disk

Another disk can hold the store in two ways:

- An NTFS volume of the disk can be mounted at `C:\nix`. The store keeps its
  path, so what you build stays the same as what the binary cache holds. The
  [installer's
  README](https://github.com/Novavero-AI/install-nova-nix#the-store-on-another-disk)
  gives the steps.
- With the service, `daemon install` takes a store on another drive with
  `--store DIR`.

`nova-nix daemon install` holds the folder a volume is mounted in and the
volume's root to the same checks and gives both to the service. It leaves out
System Volume Information, which Windows keeps in every volume's root. It
refuses:

- a junction at `C:\nix`, since it leads to a directory rather than to a volume
- a volume mounted anywhere else on the store's path

Every command checks the volume's root as it checks the folder, so a store of
your own on a mounted volume is refused where another account can change that
root. The error then says who may own and change the root, since a volume's root
cannot be moved aside. The volume's permissions protect the store only while
the disk is attached to this machine.

On Windows Server 2025 a sandboxed build is refused the drive letter of a file
on some local NVMe disks, such as the `D:` of some Azure machines, and a
program GHC built then fails as it starts. A store on the system drive is not
affected.

### Paths on Windows

Expressions see store paths as `/nix/store/...` on Windows too, so a derivation
has the same store path whichever platform evaluates it. The exception is one
that copies a source tree from outside the store that holds executable files:
Windows reads each file nova-nix did not write as not executable. A build
prints the path under `C:\nix\store`.

A path with a root but no drive, such as `/src/default.nix`, names that path on
the store's drive: `C:` for the default store, or the drive of the directory
`--store` names.

## Linux

The store is `/nix/store`, which nova-nix creates when `/nix` is
yours. Installing nova-nix for yourself gives you `/nix`. An install for every
user gives it to root and [the daemon](daemon.md). To set up `/nix` alone:

```sh
nova-nix self install --store-only
```

## macOS

The store is `/nix/store` too. The root volume is read-only, so
`/nix` exists only if macOS is told to make it as it starts. Installing nova-nix
does that, with an APFS volume of its own for the store, and
`nova-nix self install --store-only` does that part alone.
[Upstream Nix's installer](https://nix.dev/manual/nix/latest/installation/installing-binary.html#macos-installation)
sets one up too. Without either, a command that writes to the store, such as a
build or an evaluation that computes a nixpkgs package's store path, fails:

```text
error: /nix: createDirectory: permission denied (Read-only file system)
```

In that case, give those commands a store in your home directory,
`--store ~/nix/store`. A program substituted from cache.nixos.org keeps
`/nix/store` inside it, so it finds what it refers to only in a store at
`/nix/store`.
