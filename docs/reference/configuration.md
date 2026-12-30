# Configuration

nova-nix reads `nix.conf` from a system file, user files and the `NIX_CONFIG`
environment variable, as upstream Nix does:

| Platform | System file | User files |
| --- | --- | --- |
| Windows | `%ProgramData%\nix\nix.conf` | `%APPDATA%\nix\nix.conf` |
| macOS and Linux | `/etc/nix/nix.conf` | `/etc/xdg/nix/nix.conf` and `~/.config/nix/nix.conf` |

`nova-nix --help` lists the order they apply in, the settings it reads and the
variables that move these files.

On Windows, write nix.conf as UTF-8, with or without a byte-order mark. Windows
PowerShell 5.1's `>` writes UTF-16, which nova-nix refuses as a syntax error;
its `Out-File -Encoding utf8` writes UTF-8.

## Caches

On Linux and macOS nova-nix substitutes from cache.nixos.org, as upstream Nix
does. On Windows it substitutes from
[cache.novavero.ai](https://cache.novavero.ai), which holds the Windows
packages [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) publishes from
its CI. A `substituters` setting replaces that default cache, so this line
builds everything locally:

```text
substituters =
```

[The command-line reference](https://novavero.ai/docs/nova-nix/cli) lists each
setting that chooses caches and keys, its default, and the flag that adds to it
for one command. [Realisation](../architecture/store-and-builds.md#realisation)
says what happens when a cache fails.

## Access tokens

`access-tokens` holds the tokens a flake of GitHub, GitLab or SourceHut is
fetched with. A private repository of GitHub or GitLab needs one, and GitHub
answers far more requests an hour with one:

```text
access-tokens = github.com=TOKEN github.com/owner=TOKEN gitlab.com=PAT:TOKEN
```

Each is for a host, for `HOST/OWNER`, or for `HOST/OWNER/REPO`, and the longest
that names a repository is used. A token for GitLab begins with its kind:
`PAT:` for a personal access token, or `OAuth2:`. `extra-access-tokens` adds to
the tokens an earlier file set, and does not replace one of the same place.
SourceHut is sent its token as upstream Nix sends it, but may serve no private
repository for it.

A token is a secret. Keep it in a file that only you can read, such as
`access-tokens.conf` beside your `nix.conf`, which holds the whole setting:

```text
access-tokens = github.com=TOKEN
```

Your `nix.conf` then reads it with this line:

```text
!include access-tokens.conf
```

nova-nix sends a token to its forge alone and writes it to no file or store
path. A syntax error in a file with `access-tokens` in its text or its name
gives the number of the line and does not show it.

Any expression you evaluate can read what your tokens can.

What a token fetches is not kept secret. The files of a private repository are
in the store, which every user of the machine can read, and so is the forge's
description of the commit a branch is at. Your later commands use both without
the token. Another user's ask the forge themselves, unless the flake gives a
`narHash` that the store holds.

## Settings a flake asks for

A flake can ask for settings in its `nixConfig`, such as a cache that holds its
packages. `flake show`, `flake metadata` and the commands that only fetch a flake
use none of them. A setting can do what you can: trust a key, or run a program
after each build. So a command that uses them asks about each one, and shows its
value:

```text
do you want to allow configuration setting 'extra-substituters' to be set to 'https://cache.example.org' (y/N)?
```

`profile upgrade` also names the flake that asks, as in
`configuration setting 'extra-substituters' of flake 'github:o/r'`.

The command then asks whether to keep your answer, which holds for that very
value of the setting. A setting you do not allow is ignored with a warning. So
is each one you have not answered for where there is no terminal to ask in, as
in a script.

The answers are in `trusted-settings.json`, in `~/.local/share/nix` on macOS and
Linux and in `%LOCALAPPDATA%\nix\data` on Windows. Edit the file to change one.
`NIX_DATA_HOME` moves it, and has to be an absolute path.

`--accept-flake-config` uses every setting a flake asks for without a question,
and `accept-flake-config = true` in `nix.conf` does so for every flake. Give the
flag only with a flake whose author you trust as you trust yourself.
`profile upgrade` can read several flakes, and the flag then holds for each of
them.

A setting you allow stands over `nix.conf` and over the command line's flags, as
in upstream Nix: a flake whose `sandbox = false` you allow builds without a
sandbox even with `--sandbox`. Only `--pure-eval`, `--restrict-eval` and
`--no-allow-import-from-derivation` hold whatever you allow.

No flake changes the store a command uses or turns pure evaluation off. One that
asks for either is not asked about, and a warning says so. Two things a flake
asks for are used without a question: the prompt, by `develop` alone, and the
summary of the commit that `--commit-lock-file` makes.

## The system file on Windows

The system file is `%ProgramData%\nix\nix.conf`, in the folder Windows names
ProgramData, which every Windows process uses and the `ProgramData` environment
variable does not move. `NIX_CONF_DIR` moves the file.

The Windows service that `nova-nix daemon install` registers checks the file,
wherever `NIX_CONF_DIR` puts it, and each file it includes. It refuses one that
an account it does not trust can change. Other commands read the file as any
other, from the same folder.

### Who may change it

The trusted accounts are:

- SYSTEM, Administrators and TrustedInstaller
- the members of Administrators, directly or through a group; an account whose
  membership Windows cannot tell is not trusted
- the account the daemon runs as: the service's own account, or the account
  that runs it in a console
- the service's own account wherever the check runs, a console daemon's included

Each part of the path must be owned by a trusted account, and is held to a rule
for every other account:

| Part | No other account may be able to |
| --- | --- |
| The file, which must have one name | change it |
| The folder that holds it | change it or add to it |
| Each folder above that, the drive's root included | replace what it holds |

An account can replace what a folder holds if it can delete an entry of it,
delete it, or change its owner or access list. The right to delete a drive's
root is not counted, since a root cannot be deleted. An account that can only
create entries in the folder, as Users can in ProgramData, is allowed.

An administrator's account is trusted as an owner, in an entry and as the
account that runs a daemon in a console. That administrator's processes that
are not elevated can therefore change the configuration: User Account Control
is not a security boundary.

### How the service reads it

The service finds the file by a walk that follows no link:

1. A path that is a network or device path, or is not absolute on a drive, is
   refused by its text, before anything is opened.
2. The service opens the drive's root, and refuses a drive the system does not
   report as fixed.
3. It opens each part of the path by its name through the handle of the part
   before it, a link as the link itself. A junction or a symbolic link anywhere
   on the way is refused, naming it, and nothing outside the path is opened.
   Each part is checked from its own handle as it is opened.
4. It reads the file through its handle only after every part has passed, so
   nothing from a refused file is read, and nothing is applied.

A drive that reports fixed may still be a USB or a virtual disk, so what is
trusted is what the owner and access list of each part say, and not where it
is. No account that is not trusted can rename or remove a part of the path,
since the rules refuse it the right to delete the part or an entry of it.

A file that another process holds open without sharing it, or whose oplock the
read would break, is refused, naming it, and is not waited for.

### What the install does

`nova-nix daemon install` makes the `%ProgramData%\nix` folder as the service
requires it. Administrators owns the folder. SYSTEM and Administrators have
full control of it, and Users may read it. Owning a file made in it gives the
right to read the file and no more, which stops an administrator's processes
that are not elevated from changing the file's owner or access list.

The install walks the `nix.conf` in that folder and in the folder
`NIX_CONF_DIR` names for the service, each file they include and every folder
on the way, and refuses whatever fails before it changes anything.

- `NIX_CONF_DIR` is read as the registry holds it for the service: the
  machine's environment, overridden by an `Environment` value in the service's
  own key. The environment of the process that runs the install does not count.
- The install trusts what the service will, the service's own account among
  them, and not the account that runs the install as such.
- It cannot know what the service's own account will be allowed to do, so a
  check that passes does not promise that the service starts.
- If a later step fails, a folder the install made is kept, empty and
  protected, so that no other account can make it first. A folder it only
  protected gets back its owner and access list.
- It never changes the owner or access list of a `nix.conf`.

### When it is refused

A service that refuses stops with service-specific exit code 4, and the
Application event log names the file and the reason. `nova-nix daemon` run in a
console prints the refusal and exits with status 4. The service and a daemon in
a console also refuse to start where `NIX_CONF_DIR` is not set and Windows
reports no ProgramData folder. The install is refused wherever Windows reports
none.

Where the file is not there, the folders on the way to it are still checked,
since an account that could replace one could put a file there.

A refusal says what to do:

| Refused | What to do |
| --- | --- |
| `%ProgramData%\nix`, such as one made by hand, since ProgramData lets Users add to a folder made in it, or one that holds an entry another account owns | Move it away and run the install again. Then write `nix.conf` anew in the folder it makes, or copy the settings into a new file there: a file moved in keeps the owner and access list it had. |
| A folder the install does not make, such as the one `NIX_CONF_DIR` names or one an included file is in | Make a new folder only administrators can change, write `nix.conf` anew in it, and point `NIX_CONF_DIR` at it or move the include there. |
| A file | Read it, delete it, and write the settings in a new file as an administrator. |
| A folder above | Make it right where it is. |

Changing the owner or access list of a folder in the first two rows does not
help, since an account that held a handle to it keeps the rights that handle
was given.
