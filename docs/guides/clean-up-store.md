# Clean up the store

The store keeps every path a build or a download made. `nova-nix store gc`
deletes the paths nothing keeps. This page lists what keeps a path, frees the
space of old builds and old profile generations, shares the space of identical
files, keeps a path you want, and deletes one path by name.

## What keeps a path

The collector keeps a path that a root names, and everything that path
references. The roots are:

- The links `build` makes to its outputs: `./result`, or the path that
  `--out-link` (`-o`) gives. `build --no-out-link` makes none. `instantiate
  --add-root PATH` links a `.drv` the same way.
- Each generation of a profile, while its `profile-N-link` stays.
- On Windows, the packages of each generation of
  [`nova-nix pc`](windows-settings.md), until `pc remove` has given everything
  back.
- The links and files in the store's `.nova-nix/gcroots` directory.
- For a store at `/nix/store`, the roots upstream Nix's clients keep: the links
  in the `gcroots` and `profiles` directories under `/nix/var/nix`.

A path a running program has open is not a root, and a rooted output does not
keep the `.drv` that built it.

With the [Windows service](../reference/store.md#what-the-install-makes), a link
in a folder of your own keeps its path when nova-nix made the link through the
service, on a local drive. A link that another program put in the place of one
that nova-nix made, or that nova-nix made before the service was installed, does
not. The collection then says `cannot read potential root` and deletes the path.
The file it names holds the link's path.

Build again to make such a link anew. Changing a profile, rolling it back or
deleting its old generations once makes every generation that stays keep its
path again. A package that is already deleted has to be added again.

To see why a path stays, list the roots:

```sh
nova-nix store gc --print-roots
```

Each line is `LINK -> PATH`: the link or file that names a root, and the store
path it keeps. Nothing is deleted.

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

On Windows, `nova-nix pc` lets go of the packages of all its generations
together, once `pc remove` has given your settings back. Switch again before you
collect to have those of your file kept:

```powershell
nova-nix pc remove
nova-nix pc switch
```

See what a collection would delete:

```sh
nova-nix store gc --dry-run
```

It prints one store path on each line of stdout and deletes nothing. The line
after them goes to stderr and has the form `N store paths would be deleted, with
a total NAR size of SIZE`. The NAR size is the size the store recorded for a path
when it registered it. A path it never registered, such as the tree an
interrupted build left, has none, and `(no size recorded for N)` says how many
those are. The space a collection frees is less where another path shares a
path's files. A collection also removes entries of the store directory that are
no store paths, which this list leaves out. On Windows it skips a path that a
program holds open, which this list has.

Then collect:

```sh
nova-nix store gc
```

Progress goes to stderr: `finding garbage collector roots...`, then
`deleting garbage...`, then a `deleting '/nix/store/NAME'` line for each entry,
which names the path under `/nix/store` wherever the store keeps its files,
then `deleting unused links...` and `note: hard linking is currently saving SIZE`
for the store's hard links (see the next section). The last line goes to stdout
and has the form `N store paths deleted, SIZE freed`. `N` counts those
entries. Each `SIZE` is a number of bytes to one decimal place in KiB, MiB, GiB
or a larger unit, the first in which they are 1024 whole units or fewer, so
1536 bytes is `1.5 KiB` and a mebibyte is `1024.0 KiB`.

On Windows a path whose node another process holds open and does not let go
of is skipped: the collection waits for that process at most 35 seconds for
each node of it that is held, removes what it reached before that node,
warns that what is left is removed by a later collection, does not count
the path as deleted, and goes on to the next. The path is no longer
registered by then, and the rest of its tree stays on disk until a later
collection removes it as a tree with no registration. The bytes of the
nodes removed before the held one are not counted. A delete of named
paths (`store delete`) fails with the held node's error instead, naming the
node.

A collection and its dry run wait while another process has the store open. A
daemon is the exception: where `nova-nix daemon` serves the store, a collection
opened directly is refused, and the daemon collects, as the last section
describes.

## Share identical files

Different store paths often hold files with the same bytes. `store optimise`
replaces each such file by a hard link to one copy, as upstream's
`nix-store --optimise` does, and says how much space that freed:

```sh
nova-nix store optimise
```

The copies have a name in the store's `.links` directory. A collection removes
each one no store path uses any more, and a file another path still shares
does not count toward the space a collection frees. To link the files of each
path as it is added, turn on `auto-optimise-store` in `nix.conf`:

```text
auto-optimise-store = true
```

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

`store delete` takes store paths, in full or as base names, and deletes them as
`nix-store --delete` does:

```sh
nova-nix store delete HASH-hello
```

The last line goes to stdout, `N store paths deleted, SIZE freed`, as for
`store gc`.

A path a root keeps, or that a path you did not name references, is refused
with `Cannot delete path 'PATH' since it is still alive.` The command ends
there: what it deleted before stays deleted, and it deletes nothing more. For a
path a root keeps, `nova-nix store gc --print-roots` finds the root. For one
that another path references, the message names that path. Name both to delete
both, in either order:

```sh
nova-nix store delete HASH-lib HASH-app
```

A link to a store path, such as `result`, is not followed: name the path the
link points to.

The next build or download of a deleted path makes it again.

## When the store is reached through a daemon

A user who cannot write the store collects it through the daemon, which
`--store` chooses as it does for other commands, and then `store gc` and
`store delete` ask the daemon to do the work, as upstream's client does. The
daemon serves them to every user it lets connect. It refuses a client that asks
to ignore liveness.

```sh
nova-nix store gc
nova-nix store delete HASH-hello
```

Each prints how many paths the daemon deleted and the space it freed.

A collection through the daemon keeps what its clients are using: the
derivations and outputs of the builds and downloads they asked for, and the
paths they uploaded. It waits for the writes in flight to end and holds new
writes until it ends. When another process has the store open, the daemon says
so and asks again every five seconds.

A collection, its dry run or a delete opened directly, where a daemon serves the
store, is refused with `a daemon serves the store at DIR; collect through it with
--store daemon`, with `list through it` for the dry run, or `delete through it`
for `store delete`; run it again with `--store daemon`.
`store gc --print-roots` goes through the daemon too, and lists the temporary
roots of its connections as `{temp:N}`, or `{censored}` where the daemon does
not trust the client. So does `store gc --dry-run`, which is refused where the
daemon is upstream Nix's before 2.36.0, or Lix's, since it would delete files to
answer.

In a store directory that upstream Nix also manages, such as `/nix/store`
where upstream Nix is installed, a collection, its dry run and a delete refuse
as well, and `store gc --print-roots` still lists the roots. `store optimise`
refuses there too, since it would optimise none of the paths upstream registers;
upstream's `nix-store --optimise` optimises them.
[The store](../reference/store.md) says why, and how to give nova-nix a store
of its own.

## Where to go next

- [Manage a profile](profiles.md): the generations that keep paths.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag of `store gc`, `store delete` and `profile wipe-history`, and what each
  refuses.
