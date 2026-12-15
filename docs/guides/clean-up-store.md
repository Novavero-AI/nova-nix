# Clean up the store

The store keeps every path a build or a download made. `nova-nix store gc`
deletes the paths nothing keeps. This page lists what keeps a path, frees the
space of old builds and old profile generations, keeps a path you want, and
deletes one path by name.

## What keeps a path

The collector keeps a path that a root names, and everything that path
references. The roots are:

- The links `build` makes to its outputs: `./result`, or the path that
  `--out-link` (`-o`) gives. `build --no-out-link` makes none. `instantiate
  --add-root PATH` links a `.drv` the same way.
- Each generation of a profile, while its `profile-N-link` stays.
- The links and files in the store's `.nova-nix/gcroots` directory.
- For a store at `/nix/store`, the roots upstream Nix's clients keep: the links
  in the `gcroots` and `profiles` directories under `/nix/var/nix`.

A path a running program has open is not a root, and a rooted output does not
keep the `.drv` that built it.

To see why a path stays, list the roots:

```sh
nova-nix store gc --print-roots
```

Each line is `LINK -> PATH`: the link that names a root, and the store path it
keeps. Nothing is deleted.

## Free space

First remove what keeps paths you no longer need.

Remove the `result` links of builds you are done with. On Linux and macOS:

```sh
rm result
```

On Windows, `Remove-Item` in Windows PowerShell offers to delete what the link
leads to, so remove the link with `cmd`. `rmdir` removes a link to a directory
and `del` a link to a file:

```powershell
cmd /c rmdir result
cmd /c del result
```

Delete old profile generations. `--dry-run` says which would go:

```sh
nova-nix profile wipe-history --older-than 30d --dry-run
nova-nix profile wipe-history --older-than 30d
```

That keeps the generations made in the last 30 days, the newest one made before
that, and the current one. Without `--older-than` it keeps the current
generation alone. Another profile takes `--profile PATH`, as
[Manage a profile](profiles.md) describes.

Then collect:

```sh
nova-nix store gc
```

Progress goes to stderr: `finding garbage collector roots...`, then
`deleting garbage...`, then a `deleting 'PATH'` line for each entry. The last
line goes to stdout and has the form `N store paths deleted, X MiB freed`. `N`
counts every entry removed from the store directory, a path's lock file
included.

A collection waits while another process has the store open. That includes
`nova-nix daemon`, which holds the store open while it runs.

## Keep a path

A regular file in `.nova-nix/gcroots`, named by a store path's base name,
roots that path. The directory is in the store: `/nix/store/.nova-nix/gcroots`
on Linux and macOS. `HASH-NAME` stands for the base name:

```sh
mkdir -p /nix/store/.nova-nix/gcroots
touch /nix/store/.nova-nix/gcroots/HASH-NAME
```

On Windows, in PowerShell:

```powershell
New-Item -ItemType File -Force C:\nix\store\.nova-nix\gcroots\HASH-NAME
```

A symbolic link to the path, made in the same directory, roots it too. The
file form works on Windows without Developer Mode. Delete the file or link to
make the path collectable again.

## Delete one path

`store delete` takes store paths, in full or as base names, and deletes each in
the order given. It prints `deleted NAME` for each:

```sh
nova-nix store delete HASH-hello
```

A path a root keeps is refused with `Cannot delete path`, which names
`nova-nix store gc --print-roots` as the way to find the root. A path another
valid path references is refused with `is referenced by:` and the referrers.
The first refusal stops the command, so name a path before the paths it
references: when the app references the library,
`nova-nix store delete HASH-app HASH-lib` deletes both, and the order
`HASH-lib HASH-app` is refused.

The next build or download of a deleted path makes it again.

## When the store is reached through a daemon

`store gc` and `store delete` refuse a store that a command reaches through a
daemon, and say to give `--store local` where the store can be written. Run
them where the store can be written:

```sh
nova-nix store gc --store local
```

In a store directory that upstream Nix also manages, such as `/nix/store`
where upstream Nix is installed, collecting and deleting refuse as well, and
`store gc --print-roots` still lists the roots.
[The store](../reference/store.md) says why, and how to give nova-nix a store
of its own.

## Where to go next

- [Manage a profile](profiles.md): the generations that keep paths.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag of `store gc`, `store delete` and `profile wipe-history`.
