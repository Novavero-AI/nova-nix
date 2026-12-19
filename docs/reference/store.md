# The store

nova-nix keeps what it builds and downloads in a store directory, with its own
database inside it under `.nova-nix/`. Every command takes `--store DIR` to use
another directory, and nix.conf's `store` setting and `NIX_REMOTE` choose one
too.

Give nova-nix a store of its own. It does not read upstream Nix's database,
so in a store upstream Nix also manages, `nova-nix store gc` would delete
upstream's paths, and a build would replace the upstream paths it builds or
downloads. For a store at `/nix/store` it does read the roots upstream's
clients keep under `/nix/var/nix`, but a root keeps only a path nova-nix's own
database holds. A command that opens such a store itself refuses it before
writing to it, and the [command-line reference](https://novavero.ai/docs/nova-nix/cli)
says when each command does. Where upstream Nix is installed, give nova-nix
another directory with `--store`. A build in a store other than
`/nix/store` or `C:\nix\store` may write that store's directory into its
output, as an output that records its own path does, and then the output
differs from upstream's at the same store path. A path substituted from a
cache is unpacked as the cache built it, since nova-nix rewrites nothing in a
NAR, so a program built for `/nix/store` (`C:/nix/store` for
cache.novavero.ai) keeps that path inside it and finds what it refers to only
in a store at that directory.

A `nova-nix` command opens the store itself where its process can write it, and
otherwise goes through a daemon, nova-nix's or upstream's, when one is there;
`--store` chooses, and `nova-nix --help` says how. `nova-nix daemon` serves the
store to other users' clients in upstream Nix's protocol, over a Unix socket as
`nix daemon` does, or on Windows over the named pipe `\\.\pipe\nova-nix-daemon`.
The [command-line reference](https://novavero.ai/docs/nova-nix/cli) says which
clients it admits and trusts, and what it adds, builds and substitutes for them.

## Windows

The store is `C:\nix\store`. The installer creates `C:\nix` so
that only you, SYSTEM and Administrators can change it, and nova-nix creates a
store directory with the same permissions. A `C:\nix` that nova-nix creates
itself grants other users nothing; the installer accepts it and gives it its
own permissions. nova-nix refuses a store when the store directory, or a
directory on the way to it below the drive root, is owned by another account or
lets one change it, and the error names the directory to move aside.
Turn on Developer Mode (Settings, For developers): nova-nix makes native
symlinks, inside store paths and for the `result` link a build makes, and
Windows allows them only in Developer Mode or an elevated shell. Without
either, building or downloading a path that holds a symlink fails, and so does
a build's `result` link, unless `--no-out-link` is given.

The store can be on another disk and keep its path, so that what it builds
and downloads matches the binary cache: mount an NTFS volume of that disk at
`C:\nix`, with no drive letter of its own, since Windows names a volume's
files by its drive letter where it has one.
[install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#the-store-on-another-disk)
says how to make the volume and sets the store up on it, and nova-nix uses the
store through the mount as any other. A new volume's root belongs to the
account that formatted it and lets other accounts create in it and own what
they create, so the installer and nova-nix, which checks the root of a
volume mounted on the way to a store as it checks the folder it is mounted
in, refuse it until it is given to Administrators and those grants are taken
off, which that page also shows. A
junction at `C:\nix` leads to a directory rather than a volume's root, and
the installer and `nova-nix daemon install` refuse it. The volume's permissions protect the
store only while the disk is attached to this machine: anyone who attaches it
to another machine can change what it holds, so carry builds between machines
on a removable disk as a [binary cache](../guides/binary-caches.md) rather
than as the store.

To let users who cannot write the store use it, install the daemon as a
service from a terminal started as an administrator, running the copy of
nova-nix that only administrators can change, such as one under Program
Files:

```powershell
nova-nix daemon install
```

The service `nova-nix` starts at boot and runs as `NT SERVICE\nova-nix`; start
it now with `Start-Service nova-nix`. The install gives that account the store, so
other users read it and add to it through the daemon's pipe and cannot write it
themselves. It hands over the directory that holds the store directory, `C:\nix`
for the default store, which must hold nothing else, and everything in it.
Where a volume is mounted at `C:\nix`, that is the folder it is mounted in
and the volume's root, and System Volume Information, which Windows keeps in
every volume's root, is left as it is. The
store must exist already, so use it once before installing, and be on NTFS (a
ReFS Dev Drive is not). `nova-nix daemon install --store DIR` installs it for
the store `DIR`. `nova-nix daemon uninstall`, from an elevated terminal,
removes the service and gives the store back to you, and with `--store DIR` gives back the store of a service that is
already removed. The [command-line reference](https://novavero.ai/docs/nova-nix/cli)
says what each command checks, refuses and changes.

The install also makes the local groups `nixbld` and `nixfod` and the accounts
in them, `nixbld1`, `nixbld2` and on for builds that are not fixed-output and
`nixfod1` and on for fixed-output builds, which builds are to run as;
`--build-accounts` and `--fixed-output-accounts` set how many of each. Their
passwords are in `.nova-nix\build-account-passwords` in the store directory,
readable by Administrators, SYSTEM and the service alone. It adds filters to
the Windows Filtering Platform that stop the sockets of `nixbld`, so that
where a build that is not fixed-output runs as one of these accounts, its
sockets cannot bind, connect, accept or receive; name resolution and what the
system does for a build are not stopped. A domain controller, a group or an account of those names that
nova-nix did not make, and a machine whose Base Filtering Engine is not
running, are refused before anything changes. Builds do not yet run as these accounts
([The Windows sandbox](../architecture/windows-sandbox.md#the-build-accounts-the-install-makes)).
The install also gives the store directory the owner, the access list and the
label of a store the service keeps, which name the build accounts' groups,
whatever it had before
([The store's access lists](../architecture/windows-sandbox.md#the-store-directory)).

The install also makes `%ProgramData%\nix`, the folder of the system `nix.conf`,
and the service stops rather than read a system `nix.conf` that another account
can change, or reach through a link ([Configuration](configuration.md)).

Expressions see store paths as `/nix/store/...` on Windows too, so a
derivation has the same store path whichever platform evaluates it, except
where it copies a source tree from outside the store that holds executable
files: Windows reads each file nova-nix did not write as not executable. A
build prints the path under `C:\nix\store`. A path with a root but no drive,
such as `/src/default.nix`, names that path on the store's drive: `C:` for the
default store, or the drive of the directory `--store` names.

## Linux

The store is `/nix/store`, which nova-nix creates when `/nix` is
yours. The installer gives you `/nix`; by hand:

```sh
sudo mkdir -p /nix
sudo chown "$USER" /nix
```

## macOS

The store is `/nix/store` too. The root volume is read-only, so
`/nix` exists only if `/etc/synthetic.conf` creates it. The installer does, on
an APFS volume of its own, and
[upstream Nix's installer](https://nix.dev/manual/nix/latest/installation/installing-binary.html#macos-installation)
sets one up too. Without either, a command that writes to the store, such as a
build or an evaluation that computes a nixpkgs package's store path, fails:

```text
error: /nix: createDirectory: permission denied (Read-only file system)
```

In that case, give those commands a store in your home directory,
`--store ~/nix/store`. A program substituted from cache.nixos.org keeps
`/nix/store` inside it, so it finds what it refers to only in a store at
`/nix/store`.
