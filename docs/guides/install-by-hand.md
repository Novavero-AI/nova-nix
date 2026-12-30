# Install by hand

The installers on the [Get started](../get-started/windows.md) pages
are the usual way to install nova-nix. This page installs a release archive
yourself, without the installer's script.

## What you need

The Windows executable is x64, and runs under emulation on Windows 11 on
Arm. The macOS executable needs macOS 26 or newer on Apple silicon. The Linux
executable needs glibc 2.38 or newer, and the GMP and zlib libraries
(`libgmp.so.10` and `libz.so.1`).

The program installs itself and sets up the store. On Windows, turn on
Developer Mode or work in an elevated shell, since nova-nix makes symbolic
links; [the Windows section of the store](../reference/store.md#windows) says
more. On Linux and macOS it asks for root through `sudo` where it needs it, to
make `/nix`.

## The archives

Each [release](https://github.com/Novavero-AI/nova-nix/releases/latest) has an
archive per platform:

| Platform | Archive |
| --- | --- |
| Windows x86_64 | [`nova-nix-windows-x64.zip`](https://github.com/Novavero-AI/nova-nix/releases/latest/download/nova-nix-windows-x64.zip) |
| macOS arm64 | [`nova-nix-macos-arm64.tar.gz`](https://github.com/Novavero-AI/nova-nix/releases/latest/download/nova-nix-macos-arm64.tar.gz) |
| Linux x86_64 | [`nova-nix-linux-x64.tar.gz`](https://github.com/Novavero-AI/nova-nix/releases/latest/download/nova-nix-linux-x64.tar.gz) |

An archive unpacks to one directory named after it, holding `bin/`,
`share/nova-nix/`, the README, the license files and
`THIRD-PARTY-NOTICES.txt`, which holds the licenses of the software the
executables are built from. On Linux and macOS it also holds
`etc/profile.d/`, with the scripts that put nova-nix on a shell's `PATH`, and
on Linux `libexec/nova-nix/`, which holds the shell a sandboxed build runs as
`/bin/sh` and the `pasta` that connects a sandboxed fixed-output build to the
network. The executable finds the Nix expressions it bundles in
`share/nova-nix/` from its own location, so keep the directory together.
`SHA256SUMS`, attached to the same release, lists each archive's checksum.

## Windows

In PowerShell, download the archive and check it:

```powershell
curl.exe -fsSLO https://github.com/Novavero-AI/nova-nix/releases/latest/download/nova-nix-windows-x64.zip
curl.exe -fsSLO https://github.com/Novavero-AI/nova-nix/releases/latest/download/SHA256SUMS
(Get-FileHash nova-nix-windows-x64.zip).Hash
Select-String nova-nix-windows-x64.zip SHA256SUMS
```

The two hashes printed should match, apart from case. Then unpack it and have
the program install itself:

```powershell
Expand-Archive nova-nix-windows-x64.zip -DestinationPath .
.\nova-nix-windows-x64\bin\nova-nix.exe self install
```

To install for every user of the machine, run it with `--daemon`. Windows then
asks for an administrator's rights:

```powershell
.\nova-nix-windows-x64\bin\nova-nix.exe self install --daemon
```

Either way it says what it would do and asks first; with `--help` it says more.
Open a new terminal afterwards. The unpacked folder and the two downloads can
then be deleted.

```console
> nova-nix eval --expr '1 + 2'
3
```

## macOS and Linux

```sh
curl -fsSLO https://github.com/Novavero-AI/nova-nix/releases/latest/download/nova-nix-macos-arm64.tar.gz
curl -fsSLO https://github.com/Novavero-AI/nova-nix/releases/latest/download/SHA256SUMS
shasum -a 256 --ignore-missing -c SHA256SUMS
tar -xzf nova-nix-macos-arm64.tar.gz
./nova-nix-macos-arm64/bin/nova-nix self install
```

On Linux, the archive is `nova-nix-linux-x64.tar.gz`, it unpacks to
`nova-nix-linux-x64`, and `sha256sum` checks it in place of `shasum -a 256`.

To install for every user of the machine, run it with `--daemon`, without
`sudo`, which it asks for itself:

```sh
./nova-nix-macos-arm64/bin/nova-nix self install --daemon
```

Either way it says what it would do and asks first; with `--help` it says more.
Open a new terminal afterwards. The unpacked folder and the two downloads can
then be deleted.

```console
$ nova-nix eval --expr '1 + 2'
3
```
