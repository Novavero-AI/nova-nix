# Configuration

nova-nix reads `nix.conf` from a system file, user files and the
`NIX_CONFIG` environment variable, as upstream Nix does. On Windows the files
are `%ProgramData%\nix\nix.conf` and `%APPDATA%\nix\nix.conf`; on macOS and
Linux they are `/etc/nix/nix.conf`, `/etc/xdg/nix/nix.conf` and
`~/.config/nix/nix.conf`. `nova-nix --help` lists the order they apply in, the
settings it reads and the variables that move these files.

On Linux and macOS nova-nix substitutes from cache.nixos.org, as upstream Nix
does, and on Windows from [cache.novavero.ai](https://cache.novavero.ai), which
holds the Windows packages [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) publishes from its CI. A `substituters`
setting replaces that default cache, so this line builds everything locally:

```text
substituters =
```

[The command-line reference](https://novavero.ai/docs/nova-nix/cli) lists
each setting that chooses caches and keys, its default, and the flag that adds
to it for one command. [Realisation](../architecture/store-and-builds.md#realisation)
says what happens when a cache fails.

On Windows, write nix.conf as UTF-8 without a byte-order mark: after one,
nova-nix ignores the first setting, or refuses the file when its first line is
a comment. Windows PowerShell 5.1's `>` writes UTF-16, which nova-nix refuses
as a syntax error.

The Windows service that `nova-nix daemon install` registers refuses a system
`nix.conf`, and any file it includes, that an account other than SYSTEM,
Administrators, TrustedInstaller and the members of Administrators can change.
The file must have one name and be owned by one of those three or by a member of
Administrators, and no other account may be able to change it. Its folder must
be owned the same way, and no other account may be able to change it or add to
it. Each folder above that, the drive's root included, must be owned the same
way, and no other account may be able to replace what it holds, by deleting an
entry of it, deleting it (not counted for a drive's root, which cannot be
deleted) or changing its owner or access list; an account that can only create
entries in it, as Users can in ProgramData, is allowed. The
account a daemon runs as, which is the service's own account or the account
that runs it in a console, counts as one of the trusted accounts, and so does
the service's own account wherever the check runs, a console daemon's included.
The install trusts what the service will, the service's own account among them,
and not the account that runs the install as such.

The service finds the file by a walk. It opens the drive's root, then each part
of the path by its name through the handle of the part before it, a link as the
link itself, so a junction or a symbolic link anywhere on the way is refused,
naming it, and nothing outside the path is opened. A path that is a network or
device path or is not absolute on a drive is refused by its text, before
anything is opened, and a drive the system does not report as fixed is refused
when the walk reaches it; a drive that reports fixed may still be a USB or a
virtual disk, so what is trusted is what the owner and access list of each part
say, and not where it is. No account that is not trusted can rename or remove a
part of the path, since the rules refuse it the right to delete the part or an
entry of it. Each part is checked from its own handle as it is opened, and the
file is read through its handle only after every part has passed, so nothing
from a refused file is read, and nothing is applied. A file that another
process holds open without sharing it, or whose oplock the read would break, is
refused, naming it, and is not waited for.

An administrator's account is trusted as an owner, in an entry and as the
account that runs a daemon in a console, so that administrator's processes that
are not elevated can change the configuration: User Account Control is not a
security boundary.

The system file is `%ProgramData%\nix\nix.conf`, in the folder Windows names
ProgramData, which every Windows process uses and the `ProgramData` environment
variable does not move. `NIX_CONF_DIR` moves it, and the service checks the file
it names. `nova-nix daemon install` makes the folder as the service requires it.
It walks the `nix.conf` in that folder and in the folder `NIX_CONF_DIR` names
for the service, each file they include and every folder on the way, and refuses
whatever fails before it changes anything. `NIX_CONF_DIR` is read as the
registry holds it for the service: the machine's environment, overridden by an
`Environment` value in the service's own key, and not the environment of the
process that runs the install. The install cannot know what the service's own
account will be allowed to do, so a check that passes does not promise that the
service starts. If a later step fails, the folder the install made is kept,
empty and protected, so that no other account can make it first, and the owner
and access list of a folder it only protected are put back.

A refusal says what to do. A folder the install does not make, such as the one
`NIX_CONF_DIR` names or one an included file is in, is replaced: make a new
folder only administrators can change, write `nix.conf` anew in it, and point
`NIX_CONF_DIR` at it or move the include there. Changing the owner or access
list of the folder that is there does not help, since an account that held a
handle to it keeps the rights that handle was given. A file is replaced by
reading it, deleting it and writing the settings in a new file as an
administrator. A folder above can be made right where it is. A service that
refuses stops with service-specific exit code 4, and the Application event log
names the file and the reason; `nova-nix daemon` run in a console prints the
refusal and exits with status 4. Other commands read the file as any other, from
the same folder.
What the install checks and changes is in
[the command-line reference](https://novavero.ai/docs/nova-nix/cli).
