# Upgrade nova-nix

`nova-nix self upgrade` puts another release of nova-nix in the place of the
one you run. It works on an install for you alone or for every user, which the
installer of the [Get started](../get-started/windows.md) pages or
[`nova-nix self install`](install-by-hand.md) made. The store, your
profiles and `nix.conf` stay as they are.

The new release installs itself, with its
[`self install`](install-by-hand.md), so an upgrade does what an
install does, and puts back what of the install is missing. On Windows that
includes your `Path` or Installed apps, the access list of `C:\nix` for one
user, and Windows' long path setting for every user. An upgrade to the release
you run does the same without a download.

## Go to the newest release

`--dry-run` says what an upgrade would change, and changes nothing:

```sh
nova-nix self upgrade --dry-run
nova-nix self upgrade
```

A nova-nix that is running does not stop the upgrade. A build that is running
may fail, since it starts the helpers of the other release. Start it again.

Files of your own in nova-nix's folder, which is
`%LOCALAPPDATA%\Programs\nova-nix` on Windows and `~/.nova-nix` elsewhere, go
with the old release, as they do with the installer.

## Upgrade an install for every user on Linux and macOS

Run the same commands, without `sudo`. The new release asks for root through
`sudo`, shows what it changes and does it. It stops the daemon, which ends the
builds it is running, so choose a time when nobody builds, and starts it with
the new release. If the daemon does not answer then, the old release and its
service go back, and the upgrade says why.

nova-nix's folder is `/nix/var/nova-nix` for such an install.

## Upgrade an install for every user on Windows

Run the same commands. Where there is something to do and the terminal has no
administrator rights, the upgrade says which release it goes to, and Windows
asks for those rights.

The upgrade stops the service `nova-nix` if it runs, which ends the builds it
is running, so choose a time when nobody builds. The new release then sets the
service up for the same store, with as many build accounts as there are, and
starts it. If the service does not start, or is not the new release, the
upgrade brings the old release and its service back and says why.

The upgrade does not start a service that was stopped, and one that Windows was
to start meanwhile stays stopped too. The next command that needs it starts it
with the new release. To start it now:

```powershell
Start-Service nova-nix
```

nova-nix's folder is `%ProgramFiles%\nova-nix` for such an install.

## Go to another release

Name one of the [releases](https://github.com/Novavero-AI/nova-nix/releases).
It can be an older one:

```sh
nova-nix self upgrade VERSION
```

The release has to have `self install`, which on Windows 0.25.0.0 and the
releases before it do not, and on Linux and macOS 0.26.0.0 and the releases
before it. Version 1.9.2 of the installer goes to one of them. On Linux and
macOS, with `--daemon` for an install for every user:

```sh
curl --proto '=https' --tlsv1.2 -fsSL https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1.9.2/install.sh | sh -s -- --version 0.26.0.0
```

On macOS it does not install over a store that nova-nix 0.27.0.0 or later set
up. Remove that store first, with `nova-nix self uninstall --remove-store`, and
`--daemon` for an install for every user.

On Windows, with `-Daemon` for an install for every user, in a PowerShell window
that runs as administrator:

```powershell
& ([scriptblock]::Create((irm https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1.9.2/install.ps1))) -Version 0.25.0.0
```

## When an upgrade stops

An upgrade that is refused leaves nova-nix as it was. On Windows it is refused
where a program has one of nova-nix's files open, or a terminal is in one of
its folders other than `bin`. The message names the file or folder. Close the
program or the terminal, and run the command again.

If the machine goes off or the terminal is closed during an upgrade, run
`nova-nix self upgrade` again. It puts a whole release in, even one of the
version that is installed. If `nova-nix` no longer runs, run the installer,
with `-Daemon` on Windows or `--daemon` elsewhere for an install for every user.
On Windows the service of such an install may be disabled until then.

## The old release on Windows

Windows does not delete a program that is running, so the old `nova-nix.exe`
stays in the folder `previous` of nova-nix's folder after an upgrade. The next
upgrade removes it. You can delete `previous` yourself before that.

## Other installs

- From an archive: unpack the new one, as [Install by hand](install-by-hand.md)
  says. Its `nova-nix self install` makes an install that `self upgrade` works
  on.
