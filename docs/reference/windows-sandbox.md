# Windows sandbox reference

This page lists what a build may do in nova-nix's Windows sandbox, what stops
it from doing more, and every limit, refusal and gap. [The Windows
sandbox](../architecture/windows-sandbox.md) explains the design.

It describes the service `nova-nix daemon install` registers, unless it names
another process. Its words say how a claim about a running system is known:

- A check shows it: a check in [`test/Test/WindowsSandbox.hs`][checks] that CI
  runs on Windows ([How this is checked](#how-this-is-checked)).
- It was measured: it was seen in a measurement, and no check repeats it.
- It is not shown, not tried or not measured: it is not known.

## What a build may reach

A builder is a derivation's program. The sandbox treats it and everything it
starts as untrusted. A sandboxed build may:

- read and run what Windows grants both its account, a member of Users, and its
  container, System32 included
- read every valid store path, not only its inputs, where the Linux sandbox
  holds the closure of the inputs alone
- create entries in the store directory and write what it creates there, its
  outputs
- write its build directory
- connect to the network as a client, if it is fixed-output

A build that is not sandboxed runs as a slot in no container, as upstream's
runs as a build user, and may read whatever Users may.

| A build cannot | In a container, kept out by | In no container |
| --- | --- | --- |
| change, rename or delete a valid path, the one it built included | the owner and access list each node of the path has ([A valid path](#a-valid-path)) | the same |
| read, add to or delete another build's outputs while they are built | the default access list of its token, which grants no other slot and no other logon of its own account ([A build's new entries](#a-builds-new-entries)) | the same |
| write an object labelled above Low, whatever the object's list grants: a file, a registry key, or a process of the service, which it may open for reading alone | its token's Low integrity level ([The token](#the-token)) | the same |
| have a process started for its account outside its job, through WMI, DCOM, the Task Scheduler or Secondary Logon | the container, which is refused COM and Secondary Logon | the Low integrity level, in part ([Starting a process outside the job](#starting-a-process-outside-the-job)) |
| try a password of any account, which would count against a lockout threshold | the container ([What the container refuses](#what-the-container-refuses)) | not stopped ([What is open](#what-is-open)) |
| open a named object that a process outside its container made in the session's namespace | the container; a check shows it for an event, and no other kind of object is tried | not stopped |
| leave behind a process of its account, a logon session, or a copy of its token, and still have its slot used again | the checks of the account's sessions after the build ([The session checks](#the-session-checks)) | the same |
| open the user's TEMP, profile or APPDATA, a file only the user may read, the user's registry hive or the user's processes | running as an account that is not the user | the same |
| leave a tree at another derivation's output path that stops a later build of it | the service, which moves the tree aside before it builds there ([A tree a slot controls](#a-tree-a-slot-controls)) | the same |
| open another build's window station or desktop | a station and desktop whose lists grant its own build alone ([The window station and the desktop](#the-window-station-and-the-desktop)) | a station of its own for each logon |
| leave a process running once it ends | the job, and the sweep within its limit ([The sweep](#the-sweep)) | the same |
| use a socket, loopback included, or resolve a name, unless it is fixed-output | the container, which has no socket without `internetClient`, and beneath it the filters on `nixbld` ([The network rule](#the-network-rule)) | the filters alone; names still resolve ([What is open](#what-is-open)) |
| create in the system drive's root, ProgramData, Public or `Windows\Temp` | the container, which none of them grants the right to create, and the entries that deny each build group | those entries |
| create in another folder that lets Users create | the container, which no such folder grants | the Low integrity level, where the folder has no Low label ([What is open](#what-is-open)) |

The user is whoever asked for the build. In the checks that is the CI runner's
own user, whose process runs at High integrity. Whether a process at Medium is
refused by its access list is not shown.

The network row holds for a build that runs as a slot where the install has
added the filters. The deny entries hold in the four directories they are on,
and nowhere below them.

## Build slots

A build slot is a local account that one build at a time runs as. The install
makes the accounts ([The build accounts the install
makes](#the-build-accounts-the-install-makes)).

### Who builds as a slot

A process whose token holds `SeAssignPrimaryTokenPrivilege` and
`SeIncreaseQuotaPrivilege`, enabled or not, can start a process as another
account. It is Windows' counterpart of root, whom upstream's build users are
for ([Build users](../architecture/store-and-builds.md#build-users)). These
processes hold both:

- the service `nova-nix daemon install` registers
- SYSTEM, LocalService and NetworkService, and a service that runs as one

An elevated administrator's token holds `SeIncreaseQuotaPrivilege` and not the
other, so an administrator's console builds as the user.

Such a process has a `build-users-group` of `nixbld` by default. It runs every
program as a slot of that group, whatever `sandbox` says, since the group
decides the account and `sandbox` only the container.

| The process | Its own `build-users-group` | A derivation's program |
| --- | --- | --- |
| a service that holds both privileges, whatever else it holds | names a group | runs as a slot, for every client it admits, trusted or not |
| a service that holds both privileges, whatever else it holds | is set to nothing | runs for no client, trusted ones included; the refusal to a trusted one names the setting |
| a service that holds `SeChangeNotifyPrivilege` alone | is set to nothing | runs as the service's own account, for a client it trusts |
| a service that holds `SeChangeNotifyPrivilege` alone | is anything else | runs for no client, trusted ones included |
| a service that lacks one or both and holds any other privilege | either | runs for no client, trusted ones included |
| any other process that holds both | names a group | runs as a slot |
| any other process that holds both | is set to nothing | runs as the process itself; `sandbox = true` finds no sandbox, and `sandbox-fallback` says whether that warns or fails |
| any other process | either | runs as the user in a job object, with no sandbox ([Windows](../architecture/windows.md#how-a-build-runs)) |

A process's own configuration is its `nix.conf`, `NIX_CONFIG` or command line.

- A service that holds the privileges never builds a program as itself. Its
  account holds the store, and a builder of that account could take from the
  service's token the privilege that starts a process as any account.
- A trusted client's refusal for missing privileges names
  `nova-nix daemon install`, and any privilege the token holds besides
  `SeChangeNotifyPrivilege`. Any other client's says only that the daemon runs
  a builder for a user in `trusted-users`.
- A build in the last row warns under `sandbox = true` alone, and fails with
  `sandbox-fallback = false`. Either message names the missing privileges.
- A client never sets the group. A Windows client does not send
  `build-users-group`, and a daemon on Windows ignores one with a warning, from
  a trusted client too ([Where nova-nix
  differs](../concepts/upstream-differences.md#windows)).
- A group that does not exist, has no members, or has none that is a build
  account fails the build. The message names the privileges and `nova-nix
  daemon install`.

#### Builtins

A builtin runs in the service's own process and takes no slot. Trust decides
which run, in every service:

| Client | Builtins that run |
| --- | --- |
| trusted | every one, `builtin:unpack` and `builtin:fetchzip` included |
| not trusted | those that do not decode what the client supplies ([which they are](daemon.md#what-a-client-it-does-not-trust-may-do)) |

#### A service that does not start

The registration names the three privileges the install grants, and
`SeChangeNotifyPrivilege`, as required. Windows starts a service only while its
account holds each of them. Otherwise the Service Control Manager reports error
1297, which the event log shows.

| Cause | Remedy |
| --- | --- |
| an uninstall that failed after it took the privileges back | run `nova-nix daemon uninstall` again to remove the service, or `nova-nix daemon install` to restore it |
| an install that failed after it registered the service, whose undo took the privileges back and left the service | the same |
| Group Policy that defines the right to create symbolic links, to replace a process level token or to adjust memory quotas for a process, and leaves the account out | add `NT SERVICE\nova-nix` to each of the three the policy defines |

Such a policy replaces the account's local grant at each refresh. A
registration that names fewer privileges, as an earlier release's or one edited
by hand can, does start. The table under [Who builds as a
slot](#who-builds-as-a-slot) then goes by what the token holds.

#### The helper a slot needs

The service runs each builder through `nova-nix-sandbox`, and only the one
beside its own executable. Before each build it checks the file and every
directory on its path below the drive's root, as `nova-nix daemon install`
checks the service's executable:

- the path, resolved through links, is on a local drive
- SYSTEM, Administrators or TrustedInstaller owns each node, and it has an
  access list
- no other account is granted a right that changes a node
- the service, or a group its token holds, may read and run it

A helper that fails this check is neither probed nor run. The build fails with
the reason, and so it does for a helper that is missing, cannot run or fails
its probe. A build that is to run as a slot never falls back to another way.

### Which builds run in a container

`sandbox` is `true` by default for a process that builds as slots. A build that
runs in no container is still a slot's.

| `sandbox` | For a client the daemon trusts | For one it does not |
| --- | --- | --- |
| `true` | in a container; a derivation that sets `__noChroot` is refused, as upstream refuses it | the same |
| `relaxed` | in a container, except a build that is fixed-output or sets `__noChroot` | as under `true` |
| `false` in the machine's configuration | in none | in none |
| `false` from the client, as with `--no-sandbox` | in none | ignored, since only a trusted client may send `sandbox` |

Under upstream's `relaxed` a derivation can take its own build out of the
sandbox. That is why `relaxed` reads as `true` for a client the daemon does not
trust.

### The pool

| | |
| --- | --- |
| Which pool | a fixed-output build takes a slot of the group `nixfod`, always; any other takes one of the group `build-users-group` names. Neither waits for the other's |
| Its slots | the members of the group named for it, `nixbldN` or `nixfodN`, that have a password in the password file, in the order Windows lists them |
| Any other member | passed over and never logged on, an administrator's own account put there included |
| Where it is | the directory `userpool` in the store's state directory, which only the service, SYSTEM and Administrators may open |
| How a slot is taken | by opening the file named for its account's SID there with no sharing |
| How long it is held | while any handle to that file exists, the service's or the helper's duplicate, so while the helper runs even if the service ends |
| When every slot is taken | the build says "waiting for a free build user ID" once and looks again every 5 seconds |

One service serves one store on a machine. The services of two stores would
share the accounts and take no lock of each other's.

Before it logs a slot on, the service refuses the build where:

- the network rule is not in place, for a build that is not fixed-output ([The
  network rule](#the-network-rule))
- the store directory was not laid out for slots ([The store
  directory](#the-store-directory))

### The logon

The service logs the slot's account on for each build with `LogonUserW`, as a
batch logon that loads no profile. It reads the password from the password file
each time and does not keep it past the call. Copies stay in the service's
memory until its runtime reclaims them.

The logon is refused, each with an error of its own, for an account:

- that the service itself runs as
- that is not the one whose slot was taken, as after a rename
- whose token has Administrators as a group, enabled or not
- whose token holds a privilege a standard user's does not; the error names it
- that runs above the Medium integrity level
- whose token lacks its pool's group as a mandatory, enabled group, or holds
  the other pool's
- whose token holds any other group; the error names it

| A slot's token may hold | |
| --- | --- |
| Privileges | `SeChangeNotifyPrivilege`, `SeIncreaseWorkingSetPrivilege`, `SeShutdownPrivilege`, `SeUndockPrivilege`, `SeTimeZonePrivilege` |
| Groups | its own, its primary group's, its logon's, its pool's, Users, Everyone, Authenticated Users, BATCH, LOCAL, CONSOLE LOGON, This Organization, Local account, NTLM Authentication and the Medium integrity label |

A logon that fails fails the build, naming the account and Windows' reason, and
no other slot is tried. An account that is locked out is the exception:

- the slot is skipped for this build and logged, and is not set aside
- the build fails, naming the lockout, only where every slot that is not set
  aside is locked out
- the slot is skipped until the lockout ends

### The token

The service makes the builder's token from that logon's.

| | In no container | In a container |
| --- | --- | --- |
| Made by | lowering the logon's token | `CreateAppContainerToken`; the logon is refused where the system lacks the call |
| Integrity level | Low, which the service reads back | Low |
| Full control in its default access list | the service, SYSTEM and the build's logon session | those and the container |
| Read control in it, to read an object's list | OWNER RIGHTS, the entry that stands for an object's owner | the same |

What a build makes in the store takes that default list. So another logon of
the same account can open nothing the build made. It can read a node's access
list, which shows the build's logon SID, and that is accepted.

No process inherits the token or the slot's lock. The service duplicates both
into the helper's process once it has started. A helper that ends first is
given neither, and the build fails with the reason.

A process at Low cannot write an object labelled higher, whatever its list
grants. An object with no label counts as Medium. So a slot's writes are those
of the build directory and the store directory, which carry the Low label, and
of what it makes there.

### The session checks

A logon session lasts while a process runs in it or a handle holds its token. A
session that stays after a build says that something outlived it.

| When | The service asks | If not |
| --- | --- | --- |
| before the token is handed over | whether the account has no session but the build's | the slot is set aside, and the build is made in the next free one |
| after the helper exits, in a second batch logon | whether the build's own session is the account's | the build fails |
| after it closes the build's token | whether the build's session ends within 5 seconds | the service sweeps the account's processes ([A slot set aside](#a-slot-set-aside)) |
| then | whether the account has no session but the build's and the second logon's | the build fails, and the slot is set aside |
| after it closes the second logon | whether that logon's session ends | the build fails |

- The system tells a session's account only to a thread that answers for that
  account. So the service asks while it impersonates the slot's token, and
  passes over a session it is refused as another account's. The second question
  checks that the system answers at all.
- Each question is asked again for up to 5 seconds before it fails. All of them
  take at most 25 seconds with the sweep, and the second logon beside.
- They run on every way out of a build, an exception or a stop included, and
  such a build registers nothing.
- They are skipped where the helper already reported processes that remained,
  or refused the slot. A token that was never handed over has nothing to check.
- The build directory is removed or kept after them, and the slot's lock is
  released last.

A session was measured to end within 59 ms of the last process and handle that
held it.

### A slot set aside

To set a slot aside, the service writes a file named for the account's SID and
ending in `.quarantine` in `userpool`, which holds the reason. The pool passes
over the slot from then on. The service also ends the processes of the account,
one after another, and stops at the first it cannot end, which the reason
names.

Before the builder starts:

| What is found | The build | The slot |
| --- | --- | --- |
| a process of the account, one that cannot be ended, or a sweep past its 10 seconds | is made in the next free slot | is set aside |
| another logon session of the account | is made in the next free slot | is set aside |
| the processes cannot be listed, or the sessions cannot be asked about | fails | stays in the pool |

After the build:

| What is found | The build | The slot |
| --- | --- | --- |
| a process of the account once the job holds none, one that cannot be ended, a sweep past its 10 seconds, or processes that cannot be listed | fails | is set aside |
| the build's own session still listed after 5 seconds, and the service's sweep finds a process of the account, cannot end one, or cannot list them | fails | is set aside |
| the same session still listed, and no such process | stands | waits ([A slot that waits](#a-slot-that-waits)) |
| another session of the account: a process in a logon of its own, or a copy of the token held by a process of another account | fails, naming the session | is set aside |
| the second logon fails, the system does not say the build's own session is the account's, the second logon's session stays, or a wait cannot be recorded | fails | stays in the pool |
| a node of the build directory that a process holds open, so the directory cannot be removed | keeps its outcome, with a warning | is set aside |

A build that fails for any of these registers no output.

- Where every slot is set aside, a build fails at once, saying so, and does not
  wait.
- Where the file cannot be written, the slot stays in the pool, and the reason
  is logged.
- To give slots back, run `nova-nix daemon install`, which does so before it
  hands the store over, or delete the `.quarantine` files in the `userpool`
  directory of the store's `.nova-nix`.

A user allowed to build can set every slot aside, but only by getting a process
started for each slot's account outside its job. The container and the Low
integrity level refuse that through the ways the checks try ([Starting a
process outside the job](#starting-a-process-outside-the-job)). Builds then
fail until the slots are given back.

Setting a slot aside is a check on the account and does not confine it. A
process that opened a node of an output before the node was made canonical
keeps the access it was given, since access is checked when a node is opened.
Two things protect later builds and registered outputs from it:

- the service ends the processes of the account that it can open, up to the
  first it cannot end
- one it cannot open leaves its session listed, so the slot takes no build
  while it runs, and the output is registered from a copy

### A slot that waits

A slot waits when its build's own session stays listed and the service finds no
process that holds it. Windows itself keeps the session of a large build for
minutes after its last process ends. A process that left the job and gave
itself an access list granting the service nothing keeps it for as long as it
runs. The service does not tell these apart.

- The build stands, and its log names the session the slot waits for.
- The service writes a file named for the account's SID and ending in
  `.waiting` in `userpool`. It holds the session's identifier, when the wait
  began and when the machine had started.
- The pool passes over the slot as over a taken one, so a build takes another
  or waits. The next build that locks the slot asks the system about the
  session:

| The session | The slot |
| --- | --- |
| is no longer listed, or the machine has restarted since | is free, and is checked before the build as any slot is |
| is listed, less than 30 minutes after the build ended | is passed over |
| is listed 30 minutes after it or later | is set aside, for a reason that names the session |

Session identifiers start again after a restart, so one listed then is another
session's. A restart is told from the system's clock and the machine's uptime,
so a clock set forward by more than 30 seconds can end a wait early. The checks
before the next build then find the session.

Thirty minutes is three times the ten for which Windows keeps the session of a
large build. A `.waiting` file the service cannot read fails the build that
took the slot. The install leaves these files, since the session is the
system's to end.

A process that hides from the sweep is not ended. It runs as the slot's
account, with what a live build has, until it ends of itself.

### The copy an output is registered from

Every output of a build in a slot is registered from a copy, however its
session ended, and the build's log says so. A process the sweep could not open,
or one of another account, can have held a handle to the output since before
the build ended. It can also turn a directory into a junction, a link to
another directory, while the tree is read.

The service makes the copy once the output has been checked and made canonical,
which reads no file, and before anything reads the output:

- The root is opened once, as the node it is. Each node below it is opened by
  name relative to its directory's handle, as itself and never followed.
- Each node is judged on that handle before it is read. The service must own
  it, and its list must be exactly the one canonicalization gave it. Any other
  node was made or changed since, so the copy fails naming it.
- A directory turned into a junction meanwhile fails in that way. Nothing the
  junction names is read.
- An entry that has gone is passed over.
- The copy is made in a directory whose list grants the service alone, which
  the copy's nodes inherit.
- The original is removed and the copy moved to its name, both through handles.
  A file may replace a file, and a directory an empty directory. Over anything
  else that a slot made there meanwhile, the move fails.

Where the copy or the move fails, the build fails and registers nothing.

| In the output | In the copy |
| --- | --- |
| a file | its bytes, and its executable stream if it has one |
| a file with several names | a file under each name |
| a directory | a directory with the same case sensitivity |
| a link, dangling or not | a link of the same kind, to a file or to a directory, with the same target |
| a junction | a link; nothing it names is in the copy |
| a reparse point that is no link | the copy fails, naming it |

When the copy is moved into place, no process of the slot has a handle to it,
and no build account may change it. It then gets a valid path's access list,
under which every user may open it for reading. The rewrite of its store paths,
the scan for references and the hash read it after that ([What is
open](#what-is-open) says what that leaves).

A fixed output of a build that is not in a slot is replaced by a copy made by
its path, as upstream replaces it.

### Who may connect

The daemon refuses a client whose account Windows puts in the build users'
group, through nested groups too, whatever `trusted-users` says. Upstream's
daemon refuses a client whose primary group is the build users'. nova-nix goes
by the groups Windows holds for the account, not those the client's token
shows, which its holder can shape. It refuses an account whose groups it cannot
read.

## The container

A sandboxed build runs in a less privileged AppContainer (LPAC) of its own.
Windows grants its token access to an object only where the object's list
grants both the slot's account and the container. A container is granted by its
own SID, by one of its capabilities, or as ALL RESTRICTED APPLICATION PACKAGES
(`S-1-15-2-2`). A less privileged one is not in ALL APPLICATION PACKAGES, which
much of the system grants.

Each container is named for a number drawn for the build, so its SID and its
directory of named objects are no other build's. It has no profile.

| Capability | Held by | What it is for |
| --- | --- | --- |
| `registryRead` | every build | starting a child process or a 32-bit image |
| `novaNixStore`, nova-nix's own | every build | the grants of the store, of the directories on the way to it, and of two devices |
| `internetClient` | a fixed-output build | connecting and resolving names as a client |

### What grants the container

| Object | What it grants |
| --- | --- |
| the store directory | the capability, to create entries and to list it ([The store directory](#the-store-directory)) |
| a valid path | the capability, read and execute ([A valid path](#a-valid-path)) |
| each directory from the drive's root to the build directory | the capability, to list it ([The directories on the way to the store](#the-directories-on-the-way-to-the-store)) |
| the build directory | the container's SID, full control ([The build directory](#the-build-directory)) |
| what the build makes, until it is registered | the container's SID, full control |
| the build's window station and desktop | the container's SID, the rights of a connection |
| System32 and the other folders Windows' own processes load from | ALL RESTRICTED APPLICATION PACKAGES |
| `NUL` and the mount point manager | ALL RESTRICTED APPLICATION PACKAGES or the capability ([The devices a container opens](#the-devices-a-container-opens)) |

### What the container refuses

| Refused | What is known |
| --- | --- |
| any socket, without `internetClient`: to connect, listen or resolve a name, loopback included | a check shows it |
| the port of the WinHTTP proxy service, without `internetClient` | it was measured |
| the loopback address, with `internetClient` | a check shows it |
| a password of any account, by a batch or network logon, Secondary Logon, a change of the password or an NTLM exchange, each before the password is checked | a check shows it, so a build cannot bring an account to its lockout threshold |
| COM: `CoInitializeEx` itself fails, and with it WMI, DCOM, the Task Scheduler and BITS | a check shows it. Windows' own COM limits grant ALL APPLICATION PACKAGES and the `lpacCom` capability, and the container has neither |
| an event made outside any container under a `Global\` name with no access list | a check shows it answered as access denied, where a build in no container opens it |
| the name of the account it runs as, looked up from its SID, so `whoami` fails | a check shows it |
| creating in a folder that lets Users create and carries the Low label | a check shows it, where a build in no container can |
| reading where a link points (`FSCTL_GET_REPARSE_POINT`), whatever its list grants | it was measured on build 26100, where an AppContainer that is not a less privileged one may. Windows still follows the link, and `GetFinalPathNameByHandle` gives the path it leads to. A program that reads its own link to find itself fails, as busybox-w32's applets do when they start another program |

An object a build in a container names is made in the container's own
directory. A check shows that the service does not find such an event in the
session's namespace.

A container with `internetClient` can reach a private address too. It was
measured on a machine that is not joined to a domain: a connection to its
default gateway succeeded, and was refused without the capability. Upstream's
fixed-output build shares the machine's network in the same way.

### Programs that do not run in a container

- An image with no base relocation table, since Windows relocates every image a
  container loads. nova-pkgs' stages that cannot be built with one, kaem,
  stage0 and Mes, declare `__noChroot`. They build for a client the daemon
  trusts where the machine's `nix.conf` sets `sandbox = relaxed`, and otherwise
  come from a cache.
- MSYS2's runtime, which makes a directory in the global namespace of named
  objects.

### The window station and the desktop

A window station holds a clipboard, an atom table and desktops, which the
processes on it share. A process that loads user32 or gdi32 connects to one,
and Windows checks each connection but the first against the station's and the
desktop's lists.

A build in no container runs on the station Windows makes for its logon, named
`Service-0x<high>-<low>$` for the logon's ID. Each build's logon is new, and so
is its station. A build may open its own by name, though not for
`GENERIC_READ`, and another slot's build may not open it at all.

The lists Windows makes never grant a container. So for a build in one, the
helper makes the station of that name and its `Default` desktop, impersonating
the container's token:

| Object | Granted to the logon and the container |
| --- | --- |
| the station | `READ_CONTROL`, `WINSTA_READATTRIBUTES`, `WINSTA_ACCESSCLIPBOARD`, `WINSTA_ACCESSGLOBALATOMS` |
| the desktop | `READ_CONTROL`, `DESKTOP_READOBJECTS`, `DESKTOP_CREATEWINDOW`, `DESKTOP_CREATEMENU`, `DESKTOP_ENUMERATE`, `DESKTOP_WRITEOBJECTS` |

- Both carry the Low label with no write up, and an entry that grants OWNER
  RIGHTS `READ_CONTROL` alone. Windows documents that such an entry takes the
  place of the rights an owner holds without a grant.
- The station also grants `WINSTA_CREATEDESKTOP` until the desktop is made. The
  helper then takes it away, before the builder starts.
- A station of that name that another process made fails the build.
- The helper holds both objects until the build is over.
- Checks show each list and its entries. They show a process of the build
  refused a desktop on its station, and refused opening the station by name,
  even to read its list.
- The checks do not show what the OWNER RIGHTS entry does. Whether it keeps a
  process outside the container that owns either object from changing its list
  has not been tried.
- These rights are a set with which the command interpreter and a program GHC
  built start. Which program needs which right has not been tried one by one.

### The devices a container opens

| Device | Opened by | Access |
| --- | --- | --- |
| `\Device\Null`, as `NUL` | bash for `/dev/null`, git, configure scripts | `0x001201bf`: generic read, write and execute |
| `\Device\MountPointManager` | a program that asks `GetFinalPathNameByHandleW` for a path with its drive letter: a GHC program's `getExecutablePath`, git, Rust's `canonicalize`, C++'s `weakly_canonical` | `0x001200a0`: generic execute, to run a device control |

In a container that can open neither, a tool that opens `NUL` fails, and so
does a program that asks for a path's drive letter.

| System | What its two lists grant ALL RESTRICTED APPLICATION PACKAGES |
| --- | --- |
| Windows 11 build 26300 | both accesses, as a reading of the lists shows |
| Windows Server 2025 build 26100 | neither: they name Everyone, Restricted Code, SYSTEM and Administrators |
| any other, Windows 10 22H2 and Windows Server 2022 among them | not known; no check has read them |

The service `nova-nix-devices` gives the capability the access where the lists
do not. Windows builds both lists again at every boot, and only SYSTEM and
Administrators may change them. So `nova-nix` starts it when it starts, before
it serves, and again before a build of a program in a container that finds
either list lacking. It starts it at most once for a build, and waits up to 30
seconds for it to stop.

Where a list still lacks the access after that, the build is refused. The
message names `nova-nix-devices`, the exit code it last stopped with and
`nova-nix daemon install`. A build in no container and a builtin are not
affected.

This service is the one place nova-nix changes a system object that only SYSTEM
and Administrators may change:

| | |
| --- | --- |
| Account | `LocalSystem` |
| Command | `"nova-nix.exe" daemon grant-devices`, the executable the service `nova-nix` runs. It takes no other argument, and fails at once where the Service Control Manager did not start it |
| What it reads | no file, no registry value, and no environment variable but `GHCRTS`, which the Haskell runtime reads for every command |
| Privileges | `SeChangeNotifyPrivilege` alone. Its right to change a list is the device's own entry for SYSTEM |
| What it opens | each device by its NT name, for `READ_CONTROL` and `WRITE_DAC` alone |
| What it writes | the access list alone, with one allow entry for the capability in place of any it had. Every entry of another SID, the owner, the group, the audit list and the list's protection stay |
| When it writes nothing | where the list already grants ALL RESTRICTED APPLICATION PACKAGES or the capability every right of the mask |

| Who | May do to the service |
| --- | --- |
| Administrators | anything |
| SYSTEM | start and stop it, and read it |
| the service `nova-nix` | start it and read its state |
| any authenticated user | read its configuration, state and list, interrogate it, and send it a user-defined control, which it refuses as not implemented |

`nova-nix daemon uninstall` stops and deletes the service and takes every entry
for the capability off both lists. It leaves the entries of every other SID. A
list it cannot read or change keeps its entry until the machine restarts, which
the uninstall says, and it still does the other. A restart takes the entries
away too, and `nova-nix` puts them back when it next starts.

## The helper

The service starts `nova-nix-sandbox run` as itself for each build, and the
helper makes the sandbox and runs the builder in it. It keeps nothing between
builds.

The helper runs with the service's rights, so:

- Its current directory is its own folder, which only administrators can
  change, and never the build directory, where a slot could plant a library for
  it to load. Its environment is empty.
- It limits the folders it loads libraries from at run time to System32 and its
  own, before it reads its plan. It ends where that fails.
- It keeps the builder's token uninheritable, so no process of the build holds
  it.
- The builder inherits two handles: `NUL` as its standard input, and the build
  log as its standard output and error.

`SeAssignPrimaryTokenPrivilege`, `SeIncreaseQuotaPrivilege` and
`SeCreateSymbolicLinkPrivilege` are held disabled. The service disables them
once it has checked its own executable, and stops if it cannot. Every process
it starts has them disabled. The helper enables the first two for the call that
starts the builder alone, and in `nova-nix-sandbox probe`, to show that it can.

### What the helper checks

| Before | It checks | Otherwise |
| --- | --- | --- |
| it makes anything | that the token is a primary token of the plan's slot, at the Low integrity level, and of the plan's container, or of none where the plan names none | the build fails |
| it makes anything | that no process runs as the slot, which it ends ([The sweep](#the-sweep)) | the slot is set aside |
| the builder runs its first instruction | in a container, that the started builder's token is of the plan's container and carries `WIN://NOALLAPPPKG`, the mark of a process opted out of ALL APPLICATION PACKAGES | the builder is ended, and the build fails |

The helper opens the builder's image while it impersonates the slot's token, or
the container's. So a derivation cannot name as its builder a file its slot, or
its container, may not read. A failure to stop impersonating ends the builder
and the helper.

A step that fails before the builder runs fails the build with a message that
names the step and the error. A later failure goes to the build log. The helper
exits with the builder's exit code.

The builder gets the command line the service wrote. The arguments of a `.bat`
or `.cmd` file are quoted for `cmd.exe`. A derivation that names a `cmd.exe` as
its builder runs that file, and not the one `ComSpec` names, which a build that
runs as the user does.

### The job

The builder starts suspended and runs once it is in the build's job, so nothing
it starts is outside it. The job nests in any job the helper is in.

| Limit of the job | Effect |
| --- | --- |
| kill on close | the build ends with the helper, however the helper ends |
| the lifeline, the helper's standard input past its plan | when the service closes it, the job is ended |
| no breakaway | no process of the job can start one outside it |
| death at an unhandled exception | a process that crashes ends at once, with the exception's code |
| a memory cap for each process | none for a build, so a process may commit what the machine allows. The checks give the helper a plan with one: past it a commit fails, and the build log says which process reached it |

### The console

The helper has no console, so it gives the builder a pseudoconsole. Every
process of the build shares it, unless the process asks for one of its own,
which checks show starts in a container and in none. What the pseudoconsole
shows is dropped, and the build log holds the bytes the build wrote. Its host
process, `conhost.exe`, runs as the service, outside the job ([What is
open](#what-is-open)).

### The sweep

The helper ends every process that runs as the slot's account, before the
builder starts and once the job holds no process. It lists the processes again
until a listing finds none of the slot's, for up to 10 seconds. A process it
finds was started outside the job, so it reports that one, and one it could not
end. What follows is under [A slot set aside](#a-slot-set-aside).

The sweep finds a process's account by opening the process and querying its
token.

- A process that keeps the default access list the service gives the slot's
  token can be opened.
- A process it cannot open, or whose token it cannot query, it passes over as
  another account's. So one that gives itself a list granting the service
  nothing is neither found nor ended. The session it holds keeps the slot out
  of use.
- Windows' listing of processes by session, `WTSEnumerateProcessesExW`, was
  measured to name no account for a process its caller could not open, with one
  that ran under a restricted token. A process of a slot's own account whose
  list grants the service nothing was not measured.

### Starting a process outside the job

A service that a build asks can start a process for it. That process is in no
job of the build and can outlive it.

| Way | In a container | In no container, at Low integrity | At Medium integrity, as a plain batch logon runs |
| --- | --- | --- | --- |
| WMI, `Win32_Process.Create` | refused, with all COM | a check shows WMI's own access denied, `0x80041003` | checks show it starts a process, and connects to WMI through COM |
| Secondary Logon | a check shows it refused | a check shows Win32 error 5, access denied | a check shows it starts a process |
| the Task Scheduler, for the account's own principal | refused, with all COM | a check shows it refused, with an access denied or folder not found error | a check shows the task is taken |
| the Task Scheduler, with no password (an S4U task) | refused, with all COM | a check shows it refused | was measured refused too, so the Low level is not shown to be what refuses it |
| DCOM | refused, with all COM | its session to the machine is a network logon, which the install denies each build group; no check shows it | not tried |
| BITS, by the command a job runs when it ends | refused, with all COM | not tried | not tried |
| a call to one of these services, or another, by none of the tools above | not tried | not tried | not tried |

A process at Low also cannot open one of a higher level for the rights that
start a child under it or copy a handle from it. A check shows that for the
helper and the service.

What finds a process one of these ways starts is the sweep and the [session
checks](#the-session-checks). Checks start three such processes while a build
runs:

| The process | What the check shows |
| --- | --- |
| in a session of its own, with a list that grants the service nothing | the build fails naming a logon session, and the slot is set aside |
| in the build's session, outside the job, with a write handle to an output | the build stands with its slot waiting, and what the process then writes does not reach the registered output |
| one the sweep may query and not end | the build fails for it, and the slot is set aside |

## The store's access lists

The service lays a store out for slots where the machine has the group `nixbld`
and the service runs as `NT SERVICE\nova-nix`. The lists name each of `nixbld`
and `nixfod` that the machine has, and treat them alike. A machine without the
group has a single-user store, and so does a user's own store on a machine with
it ([Windows](../architecture/windows.md#the-stores-location-and-access)).

[`src/Nix/Store/Access.hs`][access] makes these lists, and
[`test/Test/Store.hs`][store-tests] holds them as SDDL strings. Every list
below is protected, so it takes nothing from the directory above. Users covers
every slot, since each slot's token holds it. An empty cell is no entry.

| | The service | SYSTEM and Administrators | Users | Each build group | The containers' capability |
| --- | --- | --- | --- | --- | --- |
| [The store directory](#the-store-directory) | full | full | read, execute | create entries | create entries; list |
| [A valid path](#a-valid-path) | full, and owns it | full | read, execute | read, execute | read, execute |
| The state directory, `.nova-nix` | full | full | read, execute | | list |
| The directory that holds the build directories | full | full | read, execute | | list |
| [A build directory](#the-build-directory) | full, and owns it | | | | |
| `userpool`, which holds the slots' locks | full | full | | | |
| `build-account-passwords`, which Administrators own | read | full | | | |
| The directory an output's copy is made in | full | | | | |

A store path's lock file is in the `locks` directory of the state directory,
which the service, SYSTEM and Administrators alone may write. Upstream keeps it
beside the path, where a slot could take its name, hold it open or put a link
in its place. A nova-nix release that keeps the lock beside the path and one
that keeps it here do not exclude each other, so only one of the two may use a
store at a time.

The store must be on a local NTFS volume. The install refuses one on a file
server's share, whose server decides who may open what, and one on a ReFS
volume.

### The store directory

Its list applies to the directory alone and passes nothing down:

| Principal | Right |
| --- | --- |
| the service, SYSTEM and Administrators | full control |
| Users | read and execute |
| each build group | create files and directories, `0x1000a6`: `FILE_ADD_FILE`, `FILE_ADD_SUBDIRECTORY`, traverse, read attributes and synchronize |
| the containers' capability | the same, and in an entry of its own the right to list the directory, `0x100081` |

Administrators own it, and it carries the Low label on itself alone, which lets
a token at Low create in it. The system labels what a slot creates Low, and
registration takes that label away.

So a build can add its output. It cannot delete, rename or change another
entry, or change the directory.

`nova-nix daemon install` gives the store directory this owner, list and label
whatever they were. In the store, it is the one directory whose list the
install replaces whole. A later step that fails puts all three back.

The service refuses to log a slot on, saying the store was not handed over by
`nova-nix daemon install`, where the directory lacks any of these:

- the group's right to create, for the pool the build takes its slot from
- the capability's right to create, whether or not the build runs in a
  container
- the Low label

So a store of its own that SYSTEM, LocalService or NetworkService keeps is
refused.

#### What the install refuses

A store directory below the store's root that is there before the install is
refused where:

- its list lets another account delete or rename an entry of it, delete the
  directory, or change its list or its owner, since that account could replace
  what the service keeps there. SYSTEM, Administrators, TrustedInstaller, the
  service and a member of Administrators may be granted those rights
- whether such an account is a member of Administrators cannot be found out
- it has no access list, or an entry of a kind nova-nix cannot read
- its owner is not the user who installs, the service, SYSTEM or Administrators

An entry that only lets an account read the directory or add to it is no reason
to refuse, and neither is one that applies only to what the directory holds. An
entry an earlier install made for a group that is gone is such an entry. The
install replaces them all.

A store directory directly in a drive's root is held to the service's own check
instead, as the install leaves it
([Windows](../architecture/windows.md#the-daemon-and-the-service)).

A single-user store whose directory grants the group rights to change it is
refused when it is opened. The message names the entry and the `icacls` command
that removes it.

#### Paths that were there before

The install gives each path in the store, told by its name, the capability's
entry that a registered path has. It does so in a store the service already
keeps too, so a build in a container can read a path registered before.

#### What the uninstall takes off

- From the store directory, the groups' entries, the capability's and the
  label, where it still has exactly what the install gave it, with or without
  the capability's entry. One that has changed keeps its label.
- From every node under the root, the entries that allow the groups and the
  capability, while it replaces the service's entry with the user's. The groups
  are deleted after that.
- What a build left becomes yours alone, with full control and no mandatory
  label: what a build account owns, and what is in `builds` of the state
  directory. A file in `builds` that has another name gets the access list of
  a registered path of your own store.

The entry that lets Users list the root stays.

An uninstall is refused before anything changes in two cases, where the groups
are still there, neither of them over an entry of what a build left. The
refusal names the node or the directory:

| Refused | What to do |
| --- | --- |
| A node has an entry that may name a group and is no plain allow entry | Remove the entry: `icacls NODE /remove:d GROUP` does it for one that denies. An inherited entry goes from the directory that sets it. Where no directory sets it any more, `icacls NODE /reset` gives the node what its directory passes down |
| The store directory is a link | Name the directory the link leads to with `--store` |

#### The walk of the store

The install and the uninstall walk the store with `SeBackupPrivilege` and
`SeRestorePrivilege` enabled in their own process, for the walk alone. A build
can close a tree to every account but its own, and these open it like any
other. A process that does not hold them walks as far as its rights allow.

The walk's refusals, of a link, a file with a name outside the root, or a node
it cannot carry over, are made of the node once it is open.

### The directories on the way to the store

A program finds each part of a path by listing the directory that holds it.
Bash in POSIX mode, make and a C runtime's `stat` call `FindFirstFileW` on
every prefix of a path. A container that may not list one of those directories
fails the lookup, even of a path it may read.

So the containers' capability may list each directory on the way to the build
directory. Its entry grants `FILE_LIST_DIRECTORY`, `FILE_READ_ATTRIBUTES` and
`SYNCHRONIZE`, `0x100081`, on the directory itself and nothing below, and no
right that changes a directory. The directories are:

| Directory | Who gives it the entry |
| --- | --- |
| the drive's root, and each directory above the store's root | the install, which changes nothing else of them |
| the store's root, where it is not the store directory, or the root of a volume mounted there | the install, once it has handed the store over |
| the state directory | the install, once it has handed the store over |
| the store directory | the install, beside the right to create |
| the directory that holds the build directories | the service, which makes it, or the install where one is there |

The install adds the entry after a directory's own entries, where none already
lets the capability list it. Nothing is passed down, and every other entry and
flag stays. A directory the install cannot open to read and change its list, or
that is a link, refuses the install before anything changes. The folder a
volume is mounted in is not opened for this: the volume's root gets the entry.

The uninstall takes off the entry that is exactly the install's, and no other,
so the drive's root has the list it had before. An uninstall with no service
and no `--store` does not know which directories these are. It leaves the
entries and says so, and a run that names the store takes them off. The hand
back takes the capability's entries off every node under the root.

### The build directory

Each build has a directory of its own under the state directory, which is its
`TEMP` and `TMP`. Before the builder starts, the service gives it this list,
passed down to what is made in it, and the Low label:

| Principal | Right |
| --- | --- |
| the service, which owns it | full control |
| the build's logon session, by its logon SID | full control |
| the build's container, where it runs in one | full control |
| OWNER RIGHTS | read control |

No other account is granted anything, the slot's own, SYSTEM and Administrators
included. The slot's account owns what the build makes, and an owner may change
a list unless an entry for OWNER RIGHTS is there. So that entry keeps another
logon of the account from changing those lists, and from reading what the build
makes.

The service writes the files it hands a builder, structured attributes and
`passAsFile` files, through a handle on the directory. It refuses a directory
that is a link, and makes each file new. A name the slot has already taken
fails the write, and nothing is written through a link.

Where `keep-failed` keeps a failed build's directory, the service opens it to
every user, giving each node a valid path's owner and list. It leaves these as
they are:

- a link
- a file with more than one name, whose other names may be elsewhere; it keeps
  the entries it had, as its own
- a node whose list the slot protected, or that the service may not open

A directory that cannot be opened so is kept, and a warning says so.

### A build's new entries

What a build creates in the store directory, and inside it, takes the default
access list of its token ([The token](#the-token)). No other slot is granted,
and no other logon of the slot's account.

Checks show another slot's build refused reading, creating in and deleting from
an output while it is built, and the same in a directory made for one slot.
They show another logon of the slot's own account refused opening, to change
its list, what a build made in the directory it was given.

### A valid path

Registering a path changes each of its nodes through a handle, a link not
followed and a directory before its entries:

- Each file and directory gets the read-only attribute and the store's
  modification time.
- Each node then gets its owner, its list and an empty label list in one call.
  The empty list takes away the Low label a slot's node carries, so no node is
  ever open to Users with that label.

| Principal | Right |
| --- | --- |
| the service, which owns it | full control |
| SYSTEM and Administrators | full control |
| Users, each build group and the containers' capability | read and execute |
| OWNER RIGHTS | read control, in place of what an owner otherwise holds |

A directory passes its entries down. A list and a label are no part of a NAR,
so the path's hash is unchanged. A check shows every build, the one that made
the path included, refused each change it tries, and able to read it.

Registering also removes each node's extended attributes and alternate data
streams. An attribute whose name begins with `$KERNEL.` stays, since a process
cannot set one. A regular file's executable stream stays, with its content
replaced. An output whose stream or attribute cannot be removed fails the
build.

### An output a slot made

Before the service changes a node of an output, it checks the node on the same
handle. It requires all of these:

- The slot owns the node, whatever its number of names.
- No entry grants a right that changes it to an account other than the build's
  logon session, its container, the service, SYSTEM and Administrators. Those
  rights are writing, appending, deleting and changing the list or the owner.
  An entry that only passes down counts, and so does one for the slot's own
  account or OWNER RIGHTS. One for CREATOR OWNER does not.
- An entry for OWNER RIGHTS applies to the node and grants read control alone.

A file with several names in the output is checked and changed at the name the
service reaches first, which makes it the service's. Its other names pass,
since the service knows the file by its volume and file ID, and only while its
owner and list are as the service left them. A link to any other file the slot
does not own is refused.

| What fails | The refusal, in upstream's words |
| --- | --- |
| the output's root | `suspicious ownership or permission on` its path `for output` its name `; rejecting this build output` |
| a node in it | `invalid ownership on file` and the node's path |

Nothing is registered then. A node the service may not read counts as
another's. A tool that gives a node a list granting a group write, as a POSIX
emulation's `chmod` does, is refused for it. The Low label is not read, so it
does not count.

A build can lock its output against the service with a list that grants the
slot alone. The service holds no take-ownership or restore privilege, so
registration fails naming the node, and the tree is moved aside. Holding one of
them would serve only a build that had already locked its output. The check of
a locked output passes where registration takes it or fails naming a node of
it, and in CI it fails.

### A tree a slot controls

A slot makes everything in its build directory, its scratch directory and its
outputs, and can swap a node for a link at any moment. So the service works on
such a tree through the handles of its nodes, and never by a path below its
root:

- The root is opened without following a link. The directories above it are
  resolved by path, so a root must be under a directory only the service
  controls.
- Each entry is opened by name relative to its directory's handle, without
  following a link. A link, a junction and any other reparse point is acted on
  as itself and never entered.
- A walk goes no deeper than half of the 32,767 units a path may hold.

A check shows that a slot at Low integrity cannot make a junction to a
directory it may not write.

| What uses the walk | What it does with a node it cannot take |
| --- | --- |
| removing a build directory, a scratch directory or an output | fails, naming the node |
| making an output canonical | refuses the output, or fails the build |
| rewriting an output's store paths, in files and names | fails the build. A link's target is replaced by path, once the output is canonical |
| copying an output ([The copy an output is registered from](#the-copy-an-output-is-registered-from)) | fails the build |
| opening a kept build directory | leaves the node |
| telling whether an unregistered tree at a store path is the service's own | removes the tree, or moves it aside |
| clearing the paths a build writes, before it runs and after it fails | moves the tree aside |

An unregistered tree is the service's own only where the service, SYSTEM or
Administrators own every node, no other account may change one, and no file has
another name.

#### Trees moved aside

A slot can create an entry at any name in the store directory, another
derivation's output path included, with a list that grants the service nothing.
The store directory lets the service delete what it holds, whatever the entry's
own list says. So the service moves such a tree, whole, to the `leftover`
directory of the state directory, and the path is free.

When the service reports running, a thread of its own tries to remove each
entry of `leftover`. One it cannot remove stays, and a warning names it. A
directory it cannot list is a warning too, and the service goes on.

A file the service places at a store path, such as a derivation file, is
written under a new name and renamed over the path, so nothing is written into
what a slot put there.

#### A node another process holds open

An oplock lets a process that holds a file open delay others that use it. The
service opens nodes without waiting for one. A deletion, a rename, a read, a
write, the removal of a stream or a change of owner and list can each wait for
the holder, and the system sets no limit. So the service cancels each such call
after 35 seconds, the time a Windows file server gives a client by default.

The limit is for one call: each node of a removal, and each megabyte of a read
or write. A tree with many held nodes waits that long on each. The call then
fails, naming the node and saying that another process holds it open and did
not let go.

| What was being done | What follows |
| --- | --- |
| removing a tree | it fails, and leaves the node and what it had not reached. The tree is not moved aside, since the move waits for the holder too |
| writing a file | a partial file is left, in a tree the service then refuses or removes |
| removing a build directory | a warning; a build that ran as a slot has its slot set aside |
| collecting garbage | the path is skipped with a warning, unregistered, with none of its bytes counted. A later collection removes the rest |
| deleting named paths | the delete fails, as upstream's does |

Checks show such calls end within the limit, for a file a slot holds and for
one the service's own account holds. A call is shown to fail, naming the file,
only for one the service's own account holds. Whether the system or the limit
ends a call on a file a slot holds is not shown.

## The build accounts the install makes

The header of [`src/Nix/Daemon/BuildAccounts.hs`][build-accounts] gives the
steps. An install makes:

| What | Details |
| --- | --- |
| The groups `nixbld` and `nixfod` | `nixbld` for builds that are not fixed-output, `nixfod` for those that are. Each has the comment `nova-nix build accounts` |
| Five rights for each group | [below](#rights-and-privileges) |
| Four entries for each group | they deny it creating a file or a subdirectory in the root of the system drive, ProgramData, `C:\Users\Public` and `%SystemRoot%\Temp` |
| Twelve filters for `nixbld` | they stop its sockets ([The network rule](#the-network-rule)), and are added before its accounts |
| The accounts `nixbld1` to `nixbldN` and `nixfod1` to `nixfodM` | as many as `--build-accounts` and `--fixed-output-accounts` say, or without them [those that are there, and at least 32 and 8](#how-many-accounts); the second pool is the smaller because its builds are downloads. Each is in its pool's group and kept off the sign-in screen |
| A random password for each account | in `build-account-passwords` in the state directory |
| Three privileges for the service's account | [below](#rights-and-privileges). They come after every part that confines a slot, so the account never holds them while one is missing. The service is registered after them |

It does this for `nixbld` and then for `nixfod`. It also gives back the slots
that were set aside, and changes nothing in the machine's COM limits.

Windows puts each account in Users, and every logon carries Users and
Authenticated Users. So only an entry that names a slot's group keeps the slot
out of what Users may use, and a slot cannot shed its group.

An entry that denies creating comes before every entry that allows, and applies
to its directory alone. A subdirectory of ProgramData, `Windows\Temp` or Public
keeps the right to create that it inherited for Users ([What is
open](#what-is-open)).

### How many accounts

Each pool has a count of its own:

| The install is given | Accounts of the pool afterwards |
| --- | --- |
| a count | that many. Those above it are removed, and those missing are made |
| no count | 1 to the highest number there is, and at least 32 of `nixbld` and 8 of `nixfod`. None is removed, and one missing below the highest is made |

- An install that is to leave fewer than 32 or 8 is given the count each time.
- Every account that stays gets a new password.
- Only accounts with the comment `nova-nix build account` count. An install
  makes at most 1024 in a pool, and removes one numbered above that.

### Rights and privileges

| Held by | Right or privilege | Effect |
| --- | --- | --- |
| each build group | `SeBatchLogonRight` | a slot logs on as a batch job |
| each build group | `SeDenyInteractiveLogonRight`, `SeDenyNetworkLogonRight`, `SeDenyRemoteInteractiveLogonRight`, `SeDenyServiceLogonRight` | and in no other way, and no service can start as a slot |
| the service's account | `SeAssignPrimaryTokenPrivilege`, `SeIncreaseQuotaPrivilege` | starting a process as another account |
| the service's account | `SeCreateSymbolicLinkPrivilege` | creating a symbolic link in the store, with the privilege held disabled, as a check shows |

All are set in the local security policy. On a machine joined to a domain, a
Group Policy that defines a user right replaces the local setting at its next
refresh, so it can undo the groups' rights too.

The service's privileges are granted to the SID Windows computes from its name,
so no service need be registered. Only those it lacks are granted, and an undo
takes back only those. No slot's token has any of them, since a logon whose
token does is refused.

### The password file

Each line is an account's name, a tab and its password, the `nixbld` accounts
first. The file has its owner and list from the call that creates it, so it
never has another. Administrators own it because the owner of a file could
otherwise change its list.

The service has full control of the directory the file is in, so a name there
may be a link the service's account made. The install reaches the file through
handles that follow no link, and replaces it by a rename through a handle on
the file it wrote. No password is logged, put on a command line or written in a
message.

### When an install is refused

Everything that refuses is found before the first change:

- The sandbox helper beside the executable is missing, or an account other than
  administrators could change it.
- Windows is older than build 17763, that of Windows 10 version 1809 and
  Windows Server 2019, the first that can replace and remove a read-only file
  as the install does.
- The machine is a domain controller, whose accounts are the domain's.
- The Base Filtering Engine cannot be asked, who may open the socket driver
  cannot be read, or an object under the network rule's keys is not what an
  install makes.
- A group or an account has one of these names, and its comment does not say
  nova-nix made it.
- One of the four directories the deny entries go on is missing, or is no
  directory.
- What is at the password file's place is a link, is not a file nova-nix wrote,
  or is not owned by Administrators.
- The folder of the system `nix.conf`, that file or a file it includes is one
  the service would refuse to read ([Configuration](configuration.md)).
- The state directory is a file or a link, or a link is above it in the store.

A step that fails undoes itself and each step before it, the last first, and
says what it could not undo. The SID of each group and account is checked just
before each change, so one that appears after the install looked is not taken
for nova-nix's. A service the install had stopped stays registered and is left
stopped. It may not start until the install is run again.

### What an uninstall does

It stops the service first. One that does not stop in time ends the uninstall
there, with the service and the store left as they are. Then:

1. It removes the password file, and what a stopped install left at its
   temporary name. A file it cannot remove stops it here. The failure names the
   file and says to close what holds it, or remove it, and run the uninstall
   again. The service is left stopped, and `Start-Service nova-nix` starts it. A
   link or a directory holds no password, so one it cannot remove is said and
   left.
2. It takes every right the policy holds for the service's account, others'
   grants included. It finds the account by its SID, whether or not the service
   is there.
3. It hands the store back.
4. For each pool it removes the deny entries, the accounts, the filters for
   `nixbld`, and every right the group holds, others' grants included.
5. It deletes the groups.

It leaves a group or an account that nova-nix did not make. On a domain
controller, where an install makes neither, it hands the store back and removes
the files of step 1. Run again, it carries on from where it stopped. A failure
once step 3 has begun says that the store may have been handed back in whole or
in part, and to run the uninstall again. The service does not start meanwhile,
since its account no longer holds the privileges it starts with.

With no service and no `--store` the store is not known. The uninstall then
leaves the password file, and keeps the groups with nothing of their own, since
the store may still have entries for them. It says so, and a run that names the
store finishes the work.

It is refused where:

- the Base Filtering Engine cannot be asked, and the group `nixbld` or an
  account of it is nova-nix's, since the filters are removed through the engine
- the store it names has a directory that is not there or cannot be read, and a
  group an install made is still there, since nothing then shows whether the
  store has entries for it. Name the store the service serves, or make an empty
  directory there if the store is gone. A domain controller has no such group

## The network rule

A build that is not fixed-output runs as a member of `nixbld`, whose sockets
the filters stop: they cannot bind, connect, accept or receive. A fixed-output
build runs as a member of `nixfod`, which no filter names. For a build in no
container the filters are the whole rule. For one in a container they are a
second layer, since without `internetClient` it has no socket.

What they do not stop is under [What is open](#what-is-open).

### What the filters stop

| What a build that is not fixed-output tries | Result |
| --- | --- |
| to connect over TCP to a public address, or to a listener on the loopback address, its own included | stopped, over IPv4 and IPv6 |
| to accept a connection, or receive a datagram | stopped |
| to bind, and so to receive a broadcast or multicast datagram | stopped |
| to send from a socket it never bound | stopped, since a send binds |
| to connect in a thread that impersonates the anonymous token | stopped at the connection, for a socket made before. The system refuses to make one under that token, and under one whose every group is deny-only |
| to use a socket in a process that left the job | stopped, until the sweep ends the process |

A fixed-output build is under no filter, and reaches the network as upstream's
does. In a container it still cannot reach the loopback address ([What the
container refuses](#what-the-container-refuses)).

The system, and not the rule, closes two other ways. Checks show both for each
pool:

- An echo request, by `IcmpCreateFile` and `IcmpSendEcho`, fails with access
  denied. The service's own is answered.
- A build cannot start a child in an AppContainer with the internet capability,
  of either kind. That fails with access denied too.

### What the filters are

| | |
| --- | --- |
| Filters | twelve, a permit and a block at each of six layers: a connection made, a connection or datagram accepted, and a local address bound, each for IPv4 and IPv6 |
| The permit, of weight 15 | matches a token that does not hold `nixbld` and is of a principal that may open the socket driver, `\Device\Afd` |
| The block, of weight 14 | matches what the permit did not: a token that holds the group in any form, a deny-only one included |
| Principals | the ones the driver's own list allows, which the install reads and prints |
| Sub-layer | nova-nix's own, of the highest weight there is |
| Provider | nova-nix's own. It names the service `nova-nix`: the engine disables a provider's filters at its start unless the service named starts automatically |
| Name | `nova-nix build accounts network rule`, to which each filter's adds what it matches; each object has a fixed key |
| Lifetime | persistent: they hold whether the service runs or not, and the engine loads them again when it starts |
| Access list of each object | Administrators and SYSTEM all rights, the service `FWPM_ACTRL_READ` |

A permit decides only within the sub-layer, so a block of another still stands.

The engine refuses a mandatory label in a filter's descriptor, so it checks a
token against the descriptor as against a Medium object. A slot's token is Low,
and checks show that the block holds for it.

### Who changes them

| | |
| --- | --- |
| The install | adds what is missing in one transaction, and replaces a filter whose principals are not the ones the driver allows now. It removes a rule whose provider is disabled and adds it anew. An undo removes only what it added |
| It is refused where | an object under the rule's keys was changed, its access list included, names another group or service, or has another weight, provider or persistence |
| It is refused too where | the driver's list is absent, allows no one, or has an allow entry that is not a plain one |
| The uninstall | removes every object under the rule's keys, a changed one too, after the accounts of `nixbld` and before the group, so no account is ever without the rule |
| The service | only reads them. A check shows a slot's build and the service each refused deleting a filter, replacing its list and adding one to the sub-layer |

### When the service refuses a build for it

The service reads the rule when it starts and before it logs a slot of `nixbld`
on. It refuses a build that is not fixed-output, saying why, where:

- a part of the rule is missing or was changed
- a filter names another group, or other principals than the driver allows now
- the provider is disabled, or the sub-layer is not as an install makes it
- the engine cannot be asked
- the machine's setting `EveryoneIncludesAnonymous`, under
  `HKLM\SYSTEM\CurrentControlSet\Control\Lsa`, is on or cannot be read. It puts
  Everyone in the token of an anonymous logon, which the permit matches, so a
  build that impersonates one could use the network

A fixed-output build is not asked about the rule.

### Where it differs from upstream

- Upstream's sandbox gives a build that is not fixed-output a loopback of its
  own. A filter on the account cannot tell that from the machine's, so here no
  such build's socket reaches the loopback address.
- Which builds get the network follows the derivation's kind alone. Upstream
  also gives it to a build under `sandbox = false`, to one relaxed with
  `__noChroot` and to one marked `__impure`, which here run as `nixbld` and get
  none.

## Limits and waits

| Limit | On what | When it is reached |
| --- | --- | --- |
| every 5 seconds | looking again for a free slot | the build keeps waiting |
| 5 seconds | each question about the account's logon sessions, asked every 50 milliseconds | the answer stands ([The session checks](#the-session-checks)) |
| 10 seconds | the helper's sweep, before a build and after it | the slot is set aside |
| 10 seconds | the service's sweep, where a build's session stays listed | the build fails, and the slot is set aside |
| 25 seconds | the session questions and that sweep together | none of its own: it is the sum of the waits in it |
| 30 minutes | a slot's wait for a session, from the build's end | the slot is set aside |
| 30 seconds | how far the clock is set forward before it reads as a restart | the wait ends |
| 30 seconds | the helper's end once the service closes its lifeline | the service terminates the helper, which ends the build's job and sweeps nothing |
| 30 seconds | a run of `nova-nix-devices` | a build in a container is refused, where a list still lacks the access |
| 35 seconds | each system call on a node another process holds open | the call is cancelled ([A node another process holds open](#a-node-another-process-holds-open)) |
| 95 seconds | the service's stop, which the Service Control Manager, `daemon install` and `daemon uninstall` allow it: 30 for the helper, 35 for a held node, 25 for the session checks and 5 for the second logon | they stop waiting |
| half of 32,767 | the depth of a walk of a tree | the walk fails |
| 1,024 | the accounts of a pool | the install refuses the number |
| none | the memory a build commits | |

When a build ends early, by an interrupt or a stop of the service, the service
closes the helper's lifeline. The helper then ends the build, sweeps the slot's
account and exits, for which it has the 30 seconds above.

## What is open

These gaps are open in an installed service.

### In every build

- A builtin runs in the service's own process, which holds the two privileges
  that start a process as another account and the one that creates a symbolic
  link wherever the service may write. A flaw in a builtin would run with them.
  - Every client can have a fetch that is not unpacked and `builtin:buildenv`
    run. A trusted one can also have `builtin:unpack`, `builtin:fetchzip` and a
    fetch that unpacks run, which decode what the client supplies.
  - Upstream runs a builtin as a build user. Running one as a slot is planned,
    and is not built.
- A service that holds `SeAssignPrimaryTokenPrivilege` can start a process
  under any token it can obtain. So a compromised service can reach SYSTEM by
  known local techniques. Upstream's daemon runs as root and has the same
  reach.
- A build's console host, `conhost.exe`, runs as the service, at its integrity
  level, outside the build's job and the slot's logon. What a build writes to
  its console and the console calls it makes reach that process, so a flaw in
  how it handles them would run as the service. It holds the two privileges
  disabled, and code that runs in it could enable them.
- A running build can deny another derivation's output path. After the service
  has moved a tree aside, the build can make the entry again, or hold it open
  without sharing delete. The other derivation's build then fails. Nothing the
  build makes there is used, since the owner check refuses it. The denial lasts
  as long as the build does.
- A process that holds oplocks can delay the service for the 35-second bound,
  as often as it has nodes to hold.
  - Any local account can request one on a store file, since every user may
    read those. The service may then wait on each file a collection deletes,
    holding the daemon's exclusive gate, and on each existing derivation file
    that is written again.
  - A slot can plant a file at a store path and hold it, so that the path
    cannot be cleared.
  - A holder that renews its oplock costs each collection the bound again.
- The scan for references has no bound of its own. It opens each file by path,
  and that open waits while an exclusive oplock on the file is not
  acknowledged.
  - It reads the copy the output is registered from. When the copy is moved
    into place no process of the slot has a handle to it, and no build account
    can change it.
  - Once the copy has a valid path's access list, every user may open it for
    reading. Whether an account that can only read a file can stall the scan
    with an oplock has not been tried.
- A fixed-output build that runs at the same time can carry data for one that
  is not. The filters see sockets, and not a named pipe in the service's
  session or a Unix domain socket between two accounts. Whether two containers
  can reach each other's pipes is not measured.
- The network rule decides within its own sub-layer. That has the highest
  weight there is, so a hard permit of a sub-layer evaluated before it cannot
  win. Another product may add one of the same weight, whose order against it
  is not documented.
- The sweep passes over a process it cannot open or whose token it cannot
  query. A process of the build that gives itself a list granting the service
  nothing runs on until it ends of itself, as the slot's account with what a
  live build has.
  - Its slot waits and takes no build, and is set aside after 30 minutes. The
    outputs are registered from a copy it holds no handle to.
  - A sweep that counted such a process as unknown would set every slot aside
    wherever the helper cannot query the token of another account's process.
    That has not been measured on a machine's stock processes.
- On Windows Server 2025 the mount point manager answers a container access
  denied for a file on some local NVMe disks, such as the `D:` of some Azure
  machines, though its list grants the access. `GetFinalPathNameByHandleW` then
  fails, and a program GHC built ends as it starts. So a store on such a disk
  cannot run those builds in a container. A store on the system drive is not
  affected. No check runs on such a disk.
- A store handed to the service without the containers' grants lacks what a
  container needs until `nova-nix daemon install` runs again. The service
  refuses to build in it for the missing right to create, and its paths lack
  the right to read.

### In a build in no container

- It can send data out and take data in through name resolution. The DNS Client
  service resolves a name as itself, which the filters do not stop. Data goes
  out in the names, and comes back in text records and addresses. Checks show
  that a name resolves from a slot in no container, and that a build in a
  container without `internetClient` resolves none.
- The system acts for it in other ways that are not a socket of its own. The
  WebClient service, where it runs, reaches a server for WebDAV. The WinHTTP
  proxy auto-discovery service fetches a script for a caller that asks.
- It can lock any slot's account out, its own included, by logging on with a
  wrong password where the machine's policy has a lockout threshold. The pool
  passes over a slot that is locked out. A build already running in one fails
  at its second logon, naming the logon, and the slot stays in the pool.
- It shares session 0's namespace for named objects and pipes with every other
  such build. One that a tool makes with a permissive access list is reachable
  by a concurrent build, whatever the Low token refuses.

### Not handled

- A group deleted by hand. The uninstall finds each group by name. If an
  administrator deleted `nixbld` or `nixfod`, its deny entries and rights stay
  on a SID that names nothing, and the network rule's filters stay on that of
  `nixbld`.
- A directory other than the four that lets Users create, for a build in no
  container. A slot's token holds Users, and the deny entries cover the four
  alone.
  - The Low integrity level stops it where the directory has no Low label,
    since a token at Low creates only in an object labelled Low. A directory
    that has the label and lets Users write is open to a slot. No check lists
    the directories that have it.
  - The subdirectories of ProgramData, `Windows\Temp` and Public inherit the
    right to create for Users. `Windows\Tasks`, `Windows\tracing` and
    `Windows\System32\spool\drivers\color` are known to grant it. That none of
    these has the Low label is unverified, and no check has created in one as a
    slot.

### Not shown

| Not shown | What it affects |
| --- | --- |
| that no other service starts a process for a slot outside its job. The checks try WMI, the Task Scheduler and Secondary Logon, and none tries DCOM or BITS | what a build in no container can leave behind |
| that DCOM is refused a build in no container for its network logon. No check tries it, and the checks' accounts lack the denied network logon right that would refuse it | the same |
| what BITS or the Task Scheduler could carry over the network for a build in no container. No check tries BITS. The Task Scheduler refuses the tasks the checks try, and what refuses one with no password is not shown | the network rule, for a build in no container |
| that a pipe a build makes is out of reach of a concurrent build. No check has a build make one | data passed between builds |
| that a container is refused the system's own named objects, or one of any kind but an event | what a sandboxed build may open |
| that a process outside the container cannot open what it names by a full path | the same |
| what refuses a slot of either pool a file read over SMB from the loopback address. A check shows the refusal, as network access denied. The filters are not what refuses it, since `nixfod` has none, and the checks' accounts lack the denied network logon right. A read from another machine is not tried | what the system may carry for a build |
| that the filters hold across a restart of the machine. The provider names the service so that the engine keeps them enabled, and nothing checks that it does | the network rule after a restart |
| that the system tells whose session an S4U task or Secondary Logon made, as it does for the service's own batch logons. The Low token refuses a slot making one, so no check meets it | the session checks |
| that the check of the builder's token recognises a less privileged container on a Windows build older than 26100, which the checks ran on, back to 17763, which the install accepts | a build in a container there |
| that a container with `internetClient` reaches a private address on a machine joined to a domain, or on a network classed as private | fixed-output builds there |
| that the user's processes at Medium integrity are refused by their access lists. The one the checks try runs at High, which refuses a build first | the user's processes |
| that a build's tools need the pseudoconsole, and not only a console of their own | whether the console host is needed |
| what would let the service end a process that grants it nothing. `SeDebugPrivilege`, the owner's own rights, acting as the slot with its password, and `SeTakeOwnershipPrivilege` are each untried | the sweep |

## How this is checked

Two steps of [`ci.yml`][ci] run on Windows Server 2025. The first, "The sandbox
helper runs builds as build accounts, checked as a service (Windows)", runs the
checks in [`test/Test/WindowsSandbox.hs`][checks], each named for what it
shows. As the runner's administrator it makes:

- a group `nixbld` with `nixbld1` and `nixbld2`, and a group `nixfod` with
  `nixfod1` and `nixfod2`, each with the batch logon right, two more accounts
  in `nixbld` and one more in `nixfod`
- the network rule's filters, a listener on the loopback address over IPv4 and
  IPv6, and a file shared through the machine's own SMB server
- accounts a logon must refuse: an administrator, two that each hold a
  privilege a standard user does not, and one in a group of its own
- a test service with a virtual account, which holds the privileges the
  installed one holds and runs the helper from a folder only administrators can
  change

The test service runs builds through the helper, with the test suite as the
builder, and then builds derivations as the installed service does, in a store
of its own. The step removes everything it made.

The second step, "The installed service takes the store, serves a standard
user, and the uninstall gives the store back (Windows)", installs the service.
A standard user then builds GNU Hello from nova-pkgs through it, once as a user
the service trusts and once as one it does not. For the second, a build also
reports the account and the container it ran in.

[access]: ../../src/Nix/Store/Access.hs
[build-accounts]: ../../src/Nix/Daemon/BuildAccounts.hs
[checks]: ../../test/Test/WindowsSandbox.hs
[ci]: ../../.github/workflows/ci.yml
[store-tests]: ../../test/Test/Store.hs
