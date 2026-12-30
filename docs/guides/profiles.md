# Manage a profile

A profile holds the programs you add to it and links them into one `bin`
directory. Each change makes a new generation, so a change can be undone. This
page adds, removes and upgrades packages, reads a profile's history, rolls back,
deletes old generations, and works on a profile other than the default.

## What you need

- nova-nix, installed as a Get started page describes:
  [Windows](../get-started/windows.md), [Linux](../get-started/linux.md) or
  [macOS](../get-started/macos.md). Each shows a first `profile add`, `remove`,
  `history` and `rollback`.
- On Windows, Developer Mode or an elevated PowerShell. Every link of a profile
  is a symbolic link.

## Add a package

`profile add` takes the target forms `build` takes, and a store path as well.
With no target it adds the default package of the working directory's flake,
where `build` reads the `default.nix` there. A path in
the store, or a link that leads into it such as the `./result` a build makes,
adds that store path:

```sh
nova-nix profile add ./result
```

Any other target is evaluated and built, and the package it names is added. A
folder whose `default.nix` is a package, as in
[Pin a package set in a project](use-in-a-project.md), adds that package. `-A`
selects an attribute of a set:

```sh
nova-nix profile add .
nova-nix profile add . -A hello
```

A package of a flake, as in [Build a project with a flake](flakes.md), is named
by the flake's reference and an attribute, with the experimental feature `flakes`
turned on in `nix.conf` (`extra-experimental-features = flakes`):

```sh
nova-nix profile add '.#hello'
```

A package of a flake is named after its attribute, and any other after the names
of its store paths without their versions, with `-1`, `-2` and so on added to a
name the profile already holds.

Where two packages hold a file at one path, the profile links the one with the
lower priority number. A package has priority 5 unless `--priority` gives
another:

```sh
nova-nix profile add --priority 4 ./result
```

Two packages with one number fail the command, which names both files and the
commands that would resolve it.

## List and remove

`profile list` prints each package's name and store paths. With `--json` it
prints the profile's `manifest.json`:

```sh
nova-nix profile list
nova-nix profile list --json --pretty
```

`profile remove` takes packages off a profile by name, or by a store path they
hold. It reports each package it removed on stderr:

```sh
nova-nix profile remove hello
```

`--regex PATTERN` removes the packages whose identifier a POSIX extended
regular expression matches, ignoring case. A package's identifier is the names
of its store paths without their versions, such as `hello` for
`hello-2.12`. The expression must match the whole identifier, so `gree.*`
matches `greeting` and `gree` does not. `--all` removes every package:

```sh
nova-nix profile remove --regex 'gree.*'
nova-nix profile remove --all
```

A selector that matches nothing warns. When none of the selectors match, the
profile is left as it is, and otherwise the others still change it. A number
in place of a name is refused.

Removing a package leaves its files in the store. [Clean up the
store](clean-up-store.md) frees them.

## Upgrade

`profile upgrade` upgrades packages that were added from a flake to what the
flake has now, and takes the packages `profile remove` would: names, store
paths, `--regex PATTERN` or `--all`. `--dry-run` says what there is to upgrade
and leaves the profile as it is:

```sh
nova-nix profile upgrade --all --dry-run
nova-nix profile upgrade --all
nova-nix profile upgrade hello
```

It says `upgrading 'ATTRIBUTE' from flake 'OLD' to 'NEW'` for each package whose
flake has changed, and all of them go into one new generation. A package that was
not added from a flake, or was added by a reference with a revision, cannot be
upgraded, and is warned of. When a package cannot be evaluated or built, or has a
file that another package has at the same priority, the command says which, and
the profile is left as it is.

For a package of a flake, `--regex` matches its flake reference and attribute,
such as `flake:nixpkgs#legacyPackages.x86_64-linux.hello`, so `--regex '.*hello'`
selects it.

With `--dry-run --json` it prints the packages that would change, each with its
`version` and its `newVersion`:

```sh
nova-nix profile upgrade --all --dry-run --json --pretty
```

## Read the history

```sh
nova-nix profile history
```

`history` prints each generation in order of number as `Version N (DATE):`,
or `Version N (DATE) <- M:` after the first,
and under each the packages that differ from the generation listed before it,
one to a line as `NAME: OLD -> NEW`, or `No changes.`. The
[command-line reference](https://novavero.ai/docs/nova-nix/cli) gives the full
format, the colour included.

## Roll back

`rollback` switches the profile to the newest generation older than the
current one. `--to N` switches to generation `N`, which can be newer than the
current one, so a rollback can be undone:

```sh
nova-nix profile rollback
nova-nix profile rollback --to 3
```

Each prints `switching profile from version A to B`. With `--dry-run` it says
where it would switch and switches nothing. A change made after a rollback
makes a generation numbered after the newest.

## Delete old generations

`wipe-history` deletes every generation but the current one, so none of them
can be rolled back to. `--older-than Nd` deletes only the generations made more
than `N` days ago, and keeps the newest of them, which the profile held at that
time. `N` is a whole number of days from 1.

```sh
nova-nix profile wipe-history --older-than 30d --dry-run
nova-nix profile wipe-history --older-than 30d
```

`--dry-run` prints `would remove profile version N` for each generation it
would delete, and deletes none. A deleted generation keeps its files in the
store until a collection: `nova-nix store gc` takes what only those
generations held, as [Clean up the store](clean-up-store.md) describes.

## Use another profile

Each profile command takes `--profile PATH` and works on the profile at `PATH`
in place of the default. The profile is a link at `PATH`, with its generations
beside it as `PATH-1-link`, `PATH-2-link` and so on. Its programs are in
`PATH/bin`, which is on your `PATH` only if you put it there:

```sh
nova-nix profile add --profile ./tools ./result
nova-nix profile list --profile ./tools
./tools/bin/hello
```

On Windows, the program is `.\tools\bin\hello.exe`.

## Where the default profile is

| | Linux and macOS | Windows |
| --- | --- | --- |
| State directory | `$NIX_STATE_HOME`, else `$XDG_STATE_HOME/nix`, else `~/.local/state/nix` | `%NIX_STATE_HOME%`, else `nix\state` in the Local AppData folder |
| Default profile | `profiles/profile` in it | `profiles\profile` in it |
| Generations | `profiles/profile-N-link` | `profiles\profile-N-link` |
| Link to the profile | `~/.nix-profile` | `%USERPROFILE%\.nix-profile` |
| Its `bin` | `~/.nix-profile/bin` | `%USERPROFILE%\.nix-profile\bin` |

The installer puts the profile's `bin` on `PATH` ahead of nova-nix's own, so a
program you add runs by its name. With `use-xdg-base-directories` on in
`nix.conf`, the link is `profile` in the state directory in place of
`~/.nix-profile`.

nova-nix changes a profile only when its current generation is in the store the
command uses. A profile whose generation is in another store, such as one
upstream Nix keeps in `/nix/store` while nova-nix uses another store, is
refused, and the error names `--store` and `--profile`.

## Where to go next

- [Clean up the store](clean-up-store.md): delete the paths that no profile or
  link keeps.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag of the `profile` commands.
