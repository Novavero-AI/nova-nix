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
`deleting garbage...`, then a `deleting '/nix/store/NAME'` line for each entry,
which names the path under `/nix/store` wherever the store keeps its files,
then `deleting unused links...` and `note: hard linking is currently saving SIZE`
for the store's hard links (see the next section). The last line goes to stdout
and has the form `N store paths deleted, SIZE freed`. `N` counts those
entries. Each `SIZE` is a number of bytes to one decimal place in KiB, MiB, GiB
or a larger unit, the first in which they are 1024 whole units or fewer, so
1536 bytes is `1.5 KiB` and a mebibyte is `1024.0 KiB`.

A path's lock file is beside it, or on Windows in `.nova-nix\locks`. nova-nix
keeps it once the path is registered, where upstream Nix deletes it then, so
a collection removes the lock file of each path it deletes with the path,
without naming or counting it, and so does `store delete`. A build that
fails leaves the lock file of the output it did not make, as upstream's
does, and a collection deletes, names and counts that file as an entry of
its own, as upstream's does. On Windows that lock file is not in the store
directory, and a collection removes it, without naming or counting it, once
its path is neither live nor registered.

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

A collection waits while another process has the store open. A daemon is the
exception: where `nova-nix daemon` serves the store, a collection opened
directly is refused, and the daemon collects, as the last section describes.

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

Progress goes to stderr: `finding garbage collector roots...`, then
`deleting specified paths...`, then a `deleting '/nix/store/NAME'` line for
each path. Once it has deleted them all, it removes the copies in `.links` that
no path uses any more, as a collection does, and says so with
`deleting unused links...` and `note: hard linking is currently saving SIZE`.
The last line goes to stdout, `N store paths deleted, SIZE freed`, as for
`store gc`. It is printed when a refusal, a failure or an interrupt stops the
command partway too, and counts the paths deleted before it; a delete stopped
so does not clean up `.links`. A store refused before anything is deleted, one
that upstream Nix's database also manages or one a daemon serves, prints no
such line.

The paths are taken as a set, in the order of their names whatever order you
give them in, and a path named twice is deleted once. Each is deleted with the
paths you named that reference it, those first, so when the app references the
library, `nova-nix store delete HASH-lib HASH-app` deletes both, in either
order. A path a root keeps, or that a path you did not name references, is
refused with upstream's sentence,
`Cannot delete path 'PATH' since it is still alive.` After it comes, for a
path a root keeps, `nova-nix store gc --print-roots` as the way to find the
root, and for one a path you did not name references, that path:
`It is referenced by 'PATH', which is not named.` Paths that would be deleted
together and reference one another in a cycle, which only an imported or old
store's registrations can hold, are refused in upstream's words,
`cycle detected in the references of 'PATH' from 'PATH'`, before any of them is
deleted. A refusal ends the command there: what it deleted before stays
deleted, and it deletes nothing more.

A store path with nothing in the store is deleted too, as upstream deletes it:
it gets its `deleting` line and counts, freeing nothing. A name that is no
store path's is deleted only where the store holds an entry of that name, the
debris an interrupted operation can leave; otherwise it is refused before
anything is deleted, with no summary, as upstream refuses it. Where several
arguments name no store entry, the first you gave is the one refused. A link
to a store path, such as `result`, is not followed to the path: name the path
the link points to.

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

`store gc` prints how many paths the daemon deleted and the space it freed.
`store delete` sends every path in one request and prints how many paths the
daemon deleted and the space it freed, the line it prints without a daemon. It
counts what the daemon answers, which is nothing when the daemon refuses a
path, even where it deleted the paths before that one, as upstream's client
counts. The daemon refuses a path a root keeps, or that a path you did not
name references, in upstream's words,
`Cannot delete path 'PATH' since it is still alive`, and takes the paths as a
set, as `store delete` does without a daemon. The daemon deletes store paths,
so a name that is none is refused.

The daemon keeps the temporary roots of every connection to it: the
derivations and outputs its builds and substitutions were asked for, which keeps
their closures, and the paths its uploads made. A collection does not delete
what a client is using. It waits for the writes in flight to end, and says so
to the client that asked, and holds new writes until it ends, where upstream's
daemon collects beside them; reads are not held. When another process has the
store open, the daemon says so, lets its other clients go on, and asks again
every five seconds.

A collection or a delete opened directly, where a daemon serves the store, is
refused with `a daemon serves the store at DIR; collect through it with --store
daemon`, or `delete through it` for `store delete`; run it again with `--store
daemon`.
`store gc --print-roots` goes through the daemon too, and lists the temporary
roots of its connections as `{temp:N}`, or `{censored}` where the daemon does
not trust the client.

In a store directory that upstream Nix also manages, such as `/nix/store`
where upstream Nix is installed, collecting and deleting refuse as well, and
`store gc --print-roots` still lists the roots. `store optimise` refuses there
too, since it would optimise none of the paths upstream registers; upstream's
`nix-store --optimise` optimises them.
[The store](../reference/store.md) says why, and how to give nova-nix a store
of its own.

## Where to go next

- [Manage a profile](profiles.md): the generations that keep paths.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag of `store gc`, `store delete` and `profile wipe-history`.
