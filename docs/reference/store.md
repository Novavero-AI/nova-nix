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
differs from upstream's at the same store path.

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
`--store ~/nix/store`.
