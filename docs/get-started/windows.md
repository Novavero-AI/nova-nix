# Get started on Windows

nova-nix runs natively on Windows: no WSL, no other Nix installation, and no
compiler, git or toolchain of your own. Packages come from
[nova-pkgs](https://github.com/Novavero-AI/nova-pkgs), a Windows package set
whose toolchain is built from source, and download from cache.novavero.ai
rather than building on your machine.

## What you need

- Windows 10 or 11 on x64, or Windows 11 on Arm, which runs the x64 build
  under emulation.
- Developer Mode on (in Settings, under For developers), or an elevated
  PowerShell. nova-nix makes symbolic links, which Windows allows only in one
  of the two, and the installer says so when neither is on.

## Install

In PowerShell, as yourself:

```powershell
irm https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1/install.ps1 | iex
```

This checks the release against its published checksums and runs it. nova-nix
says what it will do and asks before it does it: it puts itself in
`%LOCALAPPDATA%\Programs\nova-nix`, creates the store in `C:\nix`, adds an
entry to Installed apps and adds its folder to your user `Path`. Check that it
runs:

```console
> nova-nix eval --expr '1 + 2'
3
```

## Build a package

```console
> nova-nix build '<nova-pkgs>' -A hello
> .\result\bin\hello.exe
Hello, world!
```

`<nova-pkgs>` names the package set, and `-A hello` picks GNU Hello from it.
nova-nix downloads what cache.novavero.ai holds, builds anything it lacks,
and links the output from `.\result` in the current folder.

## Keep a program on your Path

A profile holds the programs you add to it, and its `bin` folder is on your
`Path` ahead of nova-nix's own:

```console
> nova-nix profile add ./result
> hello
Hello, world!
```

Each change to a profile makes a new generation, so a change can be undone:

```console
> nova-nix profile remove hello
> nova-nix profile history
> nova-nix profile rollback
> hello
Hello, world!
```

`rollback` returns to the generation before the current one, here the one
that held hello. `nova-nix profile rollback --to N` returns to generation `N`,
as `history` numbers them.

## Uninstall

```powershell
nova-nix self uninstall
```

It says what it would remove and asks before it does. If you
[set up this PC](../guides/windows-settings.md) with `nova-nix pc`, it gives
those settings back first. It keeps the store in
`C:\nix`, so a later install finds everything you built or downloaded. To
remove the store, your profiles and what nova-nix has downloaded as well:

```powershell
nova-nix self uninstall --remove-store
```

`nova-nix self uninstall --help` says what each removes and what it leaves.
Uninstall in Settings, Apps, Installed apps (Apps & features on Windows 10)
runs `nova-nix self uninstall` in a window of its own, so it keeps the store
too.

After `--remove-store`, the `result` link the build left in the current folder
leads into a store that is gone. This removes the link alone:

```console
> cmd /c rmdir result
```

## Where to go next

- [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs#readme): the package
  set, pinning it in a project, and how its toolchain is built.
- [Pin a package set in a project](../guides/use-in-a-project.md),
  [build a project with a flake](../guides/flakes.md),
  [manage a profile](../guides/profiles.md),
  [run a program on a PC without nova-nix](../guides/run-without-a-store.md),
  [set up a PC from a file](../guides/windows-settings.md),
  [use binary caches](../guides/binary-caches.md),
  [clean up the store](../guides/clean-up-store.md),
  [upgrade nova-nix](../guides/upgrade.md) and
  [install by hand](../guides/install-by-hand.md): guides to one task each.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command and flag.
- [install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#readme):
  installing for every user of a machine, other versions, and GitHub Actions.
