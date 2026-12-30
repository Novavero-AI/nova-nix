# Daemon reference

`nova-nix daemon` serves a store to other users' Nix clients in upstream Nix's
worker protocol. This page lists where it listens, whom it admits, what it does
for a client and how its service is registered. [The command-line
reference](https://novavero.ai/docs/nova-nix/cli) has the commands, flags and
settings, and [the store reference](store.md#the-service) says how to install
the Windows service.

## Where it listens

| System | Address |
| --- | --- |
| Linux and macOS | the Unix socket `daemon-socket/socket` in `$NIX_STATE_DIR`, or in `/nix/var/nix` where that is not set |
| Windows | the named pipe `\\.\pipe\nova-nix-daemon` |

`--socket-path` names another address, and `$NIX_DAEMON_SOCKET_PATH` does where
the flag is not given. On Windows either names a pipe, `\\.\pipe\NAME`. A client
reaches a daemon at another address with `--store unix://PATH`.

Every user can write to the socket, so the directory it is in decides who
reaches it. The pipe refuses clients on other machines. [The daemon's
pipe](../architecture/windows.md#the-daemons-pipe) says what other accounts of
the machine may do with it.

## Who may connect

The daemon trusts a client that `trusted-users` names. It admits one that it
trusts or that `allowed-users` names. Whatever the two settings say, it refuses:

- on Linux and macOS, a client whose primary group is `build-users-group`
- on Windows, a client whose account belongs to that group, or whose membership
  cannot be looked up

With `--force-trusted` or `--force-untrusted` none of this applies. The daemon
admits every client without asking who it is, and trusts all of them or none.

Each setting is a list separated by spaces. Its entries are `*`, for everyone,
and:

| Entry | On Linux and macOS | On Windows |
| --- | --- | --- |
| `NAME` | the user | the account of this machine |
| `DOMAIN\NAME` or `NAME@DOMAIN` | | the account of that domain |
| a SID, such as `S-1-5-18` | | the account with that SID |
| `@GROUP` | the group's members | the clients whose token holds the group enabled; the group is named in any of the three ways above |

- An account or a group whose name or domain holds a space is named by its SID.
  SYSTEM, which is `NT AUTHORITY\SYSTEM`, is `S-1-5-18`.
- A group of the `BUILTIN` domain is named with it, as
  `@BUILTIN\Administrators` is. Any other group Windows defines is named by its
  SID.
- An administrator's process that is not elevated holds Administrators for deny
  only, so an entry for that group does not match it.

## What a client it does not trust may do

| What | The limit |
| --- | --- |
| Settings | It may set `cores`, `fallback`, `keep-failed`, `substitute`, `timeout`, `max-silent-time`, `connect-timeout` and `build-poll-interval`, how much is logged, and `builders` to nothing. Of the `substituters` it names, the daemon keeps those it already uses and those in `trusted-substituters`. It ignores any other setting, most with a warning |
| Paths it adds | A path must be signed by a trusted key or be content-addressed, unless the daemon's own `require-sigs` is off |
| Builds on Linux and macOS | None: its builds run as a trusted client's do |
| Programs on Windows | The installed service runs them as build accounts, and a daemon in a console refuses them ([Who builds as a slot](windows-sandbox.md#who-builds-as-a-slot)) |
| Builtins on Windows | `builtin:unpack`, `builtin:fetchzip` and `builtin:fetchurl` with `unpack` are refused, since they decode data the client supplies. `builtin:fetchurl` without `unpack` and `builtin:buildenv` run |
| Roots | It is not told which connection holds a temporary root |

A build the daemon refuses fails, and the connection goes on. It is refused
only where the build would run: an output that is valid, or that a cache holds,
is still served, and so is a store path the client asks for by name.

## What it does for every client

- It answers queries of the store and lists its roots.
- It collects garbage and deletes paths ([When the store is reached through a
  daemon](../guides/clean-up-store.md#when-the-store-is-reached-through-a-daemon)).
- It optimises the store when a client asks. It optimises each path it adds
  where `auto-optimise-store` is on in its own settings or in those of a client
  it trusts.

No client, one it trusts included, can have the daemon:

- ignore liveness in a collection
- collect within given paths, or delete the referrers of the paths it names
- repair a path or verify the store
- add signatures to a path

A client must speak version 1.18 of the protocol or later. To add a path as a
NAR it must speak 1.23, and to add one in any other way 1.25.

The daemon stops with an error where it cannot take the store's lock again
after a collection.

## The Linux service

[`nova-nix self install --daemon`](../guides/install-by-hand.md#macos-and-linux)
installs nova-nix for every user, and sets up and starts this service.
`nova-nix daemon install`, run as root, sets up the service alone: the build
users `nixbld1` to `nixbld32` in the group `nixbld`, a store that root and
they alone write, and the systemd service `nova-nix-daemon`. It enables the
service and does not start it:

```console
$ sudo nova-nix daemon install --owner "$(id -u)"
$ sudo systemctl start nova-nix-daemon
```

The service runs the copy of nova-nix that ran the command, so first put it
where only root can change it, outside your home folder. `--owner` names the
user whose store in `/nix` the install may take for root.

## The macOS service

`nova-nix self install --daemon` and `sudo nova-nix daemon install` do on macOS
what they do on Linux, with the build users `_nixbld1` to `_nixbld32` and these
parts:

| Part | Value |
| --- | --- |
| Job | `ai.novavero.nova-nix.daemon`, in `/Library/LaunchDaemons`, which starts with the machine and again when it ends |
| Script | `/Library/Application Support/nova-nix/nova-nix-daemon`, which waits for the program and runs it |
| Log | `/var/log/nova-nix-daemon.log` |

`daemon install` writes and enables the job and does not load it:

```console
$ sudo nova-nix daemon install --owner "$(id -u)"
$ sudo launchctl bootstrap system /Library/LaunchDaemons/ai.novavero.nova-nix.daemon.plist
```

launchd starts a job again as it loaded it, so a job that is loaded takes up
a change after `sudo launchctl bootout system/ai.novavero.nova-nix.daemon` and
a new `bootstrap`.

## The Windows service

[`nova-nix self install --daemon`](../guides/install-by-hand.md#windows)
installs nova-nix for every user with this service.
`nova-nix daemon install` registers the service alone, as `nova-nix`:

| Part | Value |
| --- | --- |
| Command | `"PATH\nova-nix.exe" daemon --store DIR`. Neither path may hold a percent sign, which Windows would expand there |
| Account | `NT SERVICE\nova-nix`, a virtual account. It has no password, and no one can log on as it |
| Privileges | those in [The service's privileges](../architecture/windows.md#the-services-privileges) |
| Start | automatic, after the other automatic services, and, while it is stopped, when a client opens the pipe `\\.\pipe\nova-nix-daemon` |
| Restart | 5 seconds after a first failure, 30 after a second and 60 after each later one, whether it crashed or stopped with an error. A day without a failure starts the count again |
| Event log | the Application log, under the source `nova-nix`, each message as event 1 |

It registers `nova-nix-devices` beside it ([The devices a container
opens](windows-sandbox.md#the-devices-a-container-opens)).

A command of any user that goes through the service starts it where it is
stopped. Where the start fails, the command says so after 30 seconds. An
administrator then starts the service with `Start-Service nova-nix`, once what
the event log names is put right.

To keep the service stopped, disable it first, as an administrator:

```powershell
Set-Service nova-nix -StartupType Disabled
Stop-Service nova-nix
```

To use it again, run `nova-nix daemon install` with the `--store` it was
installed with. Setting the start type back is not enough after a restart: Windows
disables the filters that keep the build accounts off the network where it starts
with the service disabled.

### When the service stops or does not start

The daemon's message in the event log says why. Windows reports error 1297
itself.

| What Windows shows | Cause | What to do |
| --- | --- | --- |
| service-specific exit code 3 | the executable, or a folder above it, is no longer one the service trusts ([The service's executable](../architecture/windows.md#the-services-executable)) | put nova-nix where only administrators can change it, and run the install from there |
| service-specific exit code 4 | the service cannot trust the system `nix.conf` | see [Configuration](configuration.md#when-it-is-refused) |
| service-specific exit code 1 | any other failure, such as a `nix.conf` that does not parse | what the message says |
| error 1058 | the service is disabled, as it is while an upgrade, an install or an uninstall changes it, and after one that was cut short or left it half changed | run that command again |
| error 1297 | the service's account lacks a privilege | see [A service that does not start](windows-sandbox.md#a-service-that-does-not-start) |

A service whose command line was edited by hand, and is refused, logs nothing:
Windows reports only that it did not start. The install, run again, writes the
command line anew.

### A dry run

`--dry-run` on `daemon install` and `daemon uninstall` makes every check the
command makes before its first change, the walk of the whole store included.
It exits 0 where the command would go on. On Windows:

- The install checks the executable it is run as and the sandbox helper beside
  it. So an installer first puts nova-nix where the service is to run it, then
  runs the dry run from there, and changes nothing else unless it passes.
- The install names each build account it would make, remove or give a new
  password ([How many accounts](windows-sandbox.md#how-many-accounts)).
- The uninstall leaves the service running. It prints what an uninstall would
  leave as `warning:` lines on stderr.
- The uninstall's dry run does not find a password file that another process
  holds open. The uninstall finds it as it removes the file, after it has
  stopped the service.
