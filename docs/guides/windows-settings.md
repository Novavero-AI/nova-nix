# Set up a Windows PC from a file

`nova-nix pc` brings your own settings on a Windows PC to what one file says:
programs, files in your profile folder, environment variables, entries of your
`Path`, and registry values below `HKEY_CURRENT_USER`. It changes nothing of
other users or of the system and needs no administrator rights. One command
gives everything back.

## What you need

- nova-nix on Windows, installed as [the Get started page](../get-started/windows.md)
  describes.
- A PowerShell window that does not run as administrator.

## Write the file

`nova-nix pc` reads `nova-nix\pc.nix` in your Roaming AppData folder. Create
the folder and open the file:

```powershell
mkdir $env:APPDATA\nova-nix
notepad $env:APPDATA\nova-nix\pc.nix
```

The file takes `pkgs.pc` of [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs)
and gives it your settings:

```nix
let
  pkgs = import (builtins.fetchTarball {
    url = "https://github.com/Novavero-AI/nova-pkgs/archive/<commit>.tar.gz";
    sha256 = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  }) { };
in
pkgs.pc {
  packages = [ pkgs.cmake pkgs.ninja ];

  files.".gitconfig" = ./gitconfig;
  files.".config/app.toml".text = "colour = true\n";

  environment.variables.EDITOR = "code --wait";
  environment.path = [ "%USERPROFILE%\\bin" ];

  explorer.showFileExtensions = true;
  theme.dark = true;

  registry."HKCU\\Software\\Example"."Setting" = 1;
}
```

Replace `<commit>` and the hash as
[Pin a package set in a project](use-in-a-project.md) describes. Here
`nova-nix pc switch --dry-run` is the command that stops and prints the hash.
Keep the settings you want and take out the rest. In a Nix string each
backslash is written twice.

`./gitconfig` is a file beside `pc.nix`, which you make. This copies the
`.gitconfig` you have:

```powershell
copy $HOME\.gitconfig $env:APPDATA\nova-nix\gitconfig
```

`packages` takes packages of nova-pkgs, and puts the `bin` folder of each on
your `Path`. They need no Developer Mode, which [a profile](profiles.md) does.
Each has to have a program there, and two with a program of the same name are
refused. A program that is also in a folder earlier on the `Path`, such as one
of your profile or of the system, is found there first. A Windows service that
an older nova-nix installed has to be installed again first, as [The
service](../reference/store.md#the-service) says, since its `store gc` deletes
the packages.

`files` takes a folder too, as in `files.".config/app" = ./app;`. Each file in
it is set by itself, and your own files beside them stay. A link to a folder is
refused, and so is a folder that a cloud service such as OneDrive keeps: use a
plain folder with the same files, in a place that no cloud service keeps.

The settings are described at the top of
[`default.nix`](https://github.com/Novavero-AI/nova-pkgs/blob/main/pc/default.nix),
and those with a name, such as `theme.dark`, in
[`named-settings.nix`](https://github.com/Novavero-AI/nova-pkgs/blob/main/pc/named-settings.nix).
The named ones cover File Explorer, the mouse, Start, the taskbar and dark
mode, and each is `true` or `false`.

`nova-nix pc` refuses to set a file outside your profile folder or in
nova-nix's own folder there, and a registry value that belongs to Windows or to
whoever manages the PC, such as one below `Software\Policies` or the default app
of a file type. `environment.path` sets your `Path`, and
`environment.variables` refuses it.

Settings that belong together can go in a file of their own, which
`imports = [ ./work.nix ];` adds. Lists are joined, the imported ones first.
Two files that give one setting different values are refused, with both places
named.

Put nothing secret in these files. nova-nix keeps the contents of each file it
sets, and a new file can be read by whoever can read nova-nix's own folder,
also where the folder it goes in is a stricter one.

Another file is read when you name it, as in `nova-nix pc switch .\laptop.nix`.
A `pc.nix` in the folder you are in is never read by itself.

## Look, then switch

With `--dry-run`, `pc switch` prints what would change, which packages would
first be fetched or built, and what would make the switch refuse, but for what
only shows once a package is fetched or built. It changes none of your settings
and builds none of the packages:

```powershell
nova-nix pc switch --dry-run
```

`pc switch` fetches or builds the packages, and then makes the changes, all of
them or none. Where a package does not build, nothing is changed:

```powershell
nova-nix pc switch
```

A file that is in the way is kept. A new `Path` entry goes behind those that
are there, the ones of earlier switches among them, so the order on your `Path`
can differ from the one in the file.

Programs you start from then on see the variables, and the window you are in
does not. A terminal that is already open keeps the old `Path` until you close
it and open it again: there a new program is not found, and one that has a new
version still runs as the old one.

A file that a sync service such as OneDrive keeps can make the switch refuse,
and then nothing is changed. Documents and Desktop are often kept by one.

Edit the file and switch again to change something. A setting you take out of
the file goes back to what it was before nova-nix first set it, and a package
you take out is no longer on your `Path`.

## When you changed something by hand

If you edit a file or a value that nova-nix set, the next switch names it and
changes nothing. Put the change into `pc.nix`, or replace it:

```powershell
nova-nix pc switch --force
```

A file that is replaced this way is kept aside, and the command says where.

## Go back

Each switch that changes something makes a generation:

```powershell
nova-nix pc history
nova-nix pc rollback
nova-nix pc rollback --to 2
```

`pc rollback --dry-run` and `pc remove --dry-run` say what each would change,
and change nothing.

`pc remove` gives back everything there was before nova-nix, and removes what
was not there:

```powershell
nova-nix pc remove
```

`nova-nix self uninstall` does this itself, as its first step, and leaves what
you changed by hand as it is. It names that before it asks. To have back what
was there before in place of your change, run `nova-nix pc remove --force`
first. Removing nova-nix from Settings leaves what `pc` changed as it is, so run
`pc remove` before you remove it there.

The packages of a generation are kept in the store for a rollback until then.
Once everything is given back, `nova-nix store gc` deletes those that nothing
else uses.

Something you changed by hand stays, is named, and makes the command exit with
status 1. The packages stay kept then. `pc remove --force` gives that back too.

The generations stay after that, in `nova-nix\pc` in your Local AppData folder,
with the contents of the files they set. `pc rollback --to 2` still brings one
back, and fetches a package that `store gc` has deleted. Where no cache has the
package, the rollback is refused and changes nothing. A switch with the file as
it was then builds it.

`nova-nix self uninstall --remove-store` deletes that folder, unless it still
holds a setting or a file of yours. Once `pc remove` has given everything back
you can delete it yourself. Look in its `originals` folder first: a file of
yours that `--force` replaced may be there and nowhere else.

## Where to go next

- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command and flag.
- [Manage a profile](profiles.md): install programs.
