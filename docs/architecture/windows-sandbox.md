# The Windows sandbox

In the Windows sandbox a build runs in a less privileged AppContainer of
its own, as a local account of its own, a build slot's, with a token at the
Low integrity level, in a job none of its processes can break away from,
with every process of that account ended before and after it and the logon
sessions of that account checked for a process of it that outlived the
build, against a store whose access lists let it add new paths and change
no valid one. A build that is not sandboxed runs as the slot in no
container, as upstream's build that is not sandboxed runs as a build user.
This page says how that sandbox works, why it is built that way, and which
of it is built.

The sandbox helper's Windows backend ([`sandbox/windows.c`]) is built, and
a `nova-nix` process that holds the two privileges that start a process as
another account runs every spawned builder through it, as a build slot, in
a container where the build is sandboxed ([Who builds as a
slot](#who-builds-as-a-slot), [The container](#the-container)); the service `nova-nix
daemon install` registers holds them, and Windows CI runs the installed
service and a test service that holds them. A process without them runs a
build as [Windows](windows.md#how-a-build-runs) describes, in a job object
as the user, after a warning under `sandbox = true` alone, or fails with
`sandbox-fallback = false` ([`placementFor`][builder]). The store's access lists
([`src/Nix/Store/Access.hs`]) are built and in use: every path nova-nix
registers on Windows gets a valid path's owner and list, and a store
directory the service creates, as its virtual account, on a machine with a
local `nixbld` group gets the layout for build accounts
([The store's access lists](#the-stores-access-lists)). The daemon runs
as a Windows service when the Service Control Manager starts it, and
`nova-nix daemon install` registers it as one that runs as
`NT SERVICE\nova-nix`, keeps the store
([Windows](windows.md#the-daemon-and-the-service)), and makes the groups
`nixbld` and `nixfod`, the build accounts in them and the filters that stop
the sockets of `nixbld`, grants the service's account the two
privileges ([The build accounts the install
makes](#the-build-accounts-the-install-makes), [The network
rule](#the-network-rule)), and registers the service that gives a build's
container the access to `NUL` and the mount point manager ([The devices a
container opens](#the-devices-a-container-opens)), so the installed service
builds as a build slot
([What is open](#what-is-open) lists what the sandbox does not close).

## What a build may reach

A builder is a derivation's program, and the sandbox treats it and
everything it starts as untrusted. A sandboxed build may read and run what
Windows lets any member of Users read, System32 among it, and every valid
store path, since a valid path is readable by Users and by the build
accounts' group: where the Linux sandbox's root holds only the closure of
the build's inputs, a Windows build can read the whole store. It may
create new entries in the store directory and write what it creates
there, its outputs.

What it may not reach, and what keeps it out:

| A build cannot | Kept out by |
| --- | --- |
| change, rename or delete a valid path, the one it built included | the owner and access list registration gives each node ([A valid path](#a-valid-path)) |
| read, add to or delete another build's outputs while they are built | the default access list of each build's token, which grants no other slot and no other logon of the slot's own account ([A build's new entries](#a-builds-new-entries)) |
| write an object labelled above Low, whatever its access list grants the account: a file or a registry key of the system's or the user's, or a process of the service, which it may open for reading alone | the Low integrity level of its token ([The logon and the handover](#the-logon-and-the-handover)) |
| have a process started for its account outside its job, through WMI, DCOM, the Task Scheduler or Secondary Logon | in a container, which holds no COM capability, Windows' own COM limits, which refuse it COM altogether, and the container's refusal of Secondary Logon; in no container, the Low integrity level, which refuses WMI, Secondary Logon and a Task Scheduler task of the account's own principal, where a task with no password is shown refused and not why. BITS is not tried ([Starting a process outside the job](#starting-a-process-outside-the-job)) |
| give a password of any account a try, which would count against the account's lockout threshold | the container, which refuses a batch and a network logon, Secondary Logon, a change of the password and an NTLM exchange before the password is checked ([The container](#the-container)); a build in no container is not kept from it ([What is open](#what-is-open)) |
| open a named object that a process outside its container made in the session's namespace, whatever the object's access list grants | the container, whose named objects are in a directory of its own ([The container](#the-container)); a check shows it for an event with no access list under a `Global\` name, and no check tries another kind of object ([What is open](#what-is-open)) |
| leave a process of its account, a logon session of its own, or a copy of its token held by one, behind | the checks of the account's logon sessions after the build, which fail the build and set the slot aside for another session of the account or a process of it that the service can open; a build's own session that the system still lists with no such process leaves the slot waiting for Windows to end it, and registers the outputs from a copy no process of the account has open ([A slot set aside](#a-slot-set-aside)) |
| reach the user's TEMP, profile or APPDATA, a file only the user may read, the user's registry hive or the user's processes | running as an account that is not the user |
| leave a tree at another derivation's output path before that derivation's build starts, whatever the tree's list grants the service | the service's move of a tree it cannot remove aside, through the store directory's right to delete what it holds, before the path is built ([A tree a slot controls](#a-tree-a-slot-controls)) |
| open another build's window station or desktop | each logon having a station of its own, and for a build in a container a station and desktop whose lists grant that build's logon and container alone ([The slot's logon](#the-slots-logon-and-its-window-station)) |
| leave a process running once it ends | the job, and the sweep of the slot's processes, within its limit ([The sweep](#the-sweep)) |
| bind, connect, accept or receive on a socket of its own, loopback included, or resolve a name, unless it is fixed-output | the container, which has no socket at all without the `internetClient` capability, and, beneath it, persistent filters on the `nixbld` group, which the accounts of fixed-output builds are not in ([The network rule](#the-network-rule)); a build in no container resolves names through the DNS Client service ([What is open](#what-is-open)) |
| create a file or a directory at the system drive's root, in ProgramData, in Public or in `Windows\Temp`, or in another folder that lets Users create in it | in a container, the container, which none of those folders grants the right to create (the drive's root grants the capability every container holds the right to list it, and no more); and deny entries for `nixbld` on the four ([The build accounts the install makes](#the-build-accounts-the-install-makes)) |

The user is whoever asked for the build. The Windows account checks run a
builder as a slot account against the CI runner's own user ([How a build
runs](#how-a-build-runs) says how CI runs them), and each check's name in
[`test/Test/WindowsSandbox.hs`][checks] says what it pins; the user's
processes are kept out only at High integrity ([What is
open](#what-is-open)). The network's row holds for a build that runs as a
slot, which the service `nova-nix daemon install` registers does, and where
the install has added the filters; the last row holds where it has
added the entries, and in the four directories they name alone: a build
account may create in any other directory whose list lets Users create there
([What is open](#what-is-open)).

## Why build accounts

Windows decides what a process may open by its token. A build needs a
token that starts processes, loads the system's DLLs and writes the store,
and reaches nothing of the user's. Each token Windows can derive from the
user's own fails one of those:

- **A restricted token**, with RESTRICTED (S-1-5-12) and a per-build SID
  as its restricting SIDs, starts no process. `CreateProcessW` fails with
  access denied, though the kernel creates a process under the same token,
  so a read in `CreateProcessW`'s user-mode work is refused. It also loads
  no DLL outside the KnownDlls closure: System32's DLLs grant read to Users and
  the two application-package groups, never to RESTRICTED, so
  `cryptbase.dll` fails, and MSYS2's runtime with it. The
  application-package SIDs cannot be restricting SIDs at all.
- **A write-restricted token** checks `DELETE` and `FILE_DELETE_CHILD`
  against the user's own SIDs alone, so a build deletes any file the user
  can, another build's output included, and reads everything the user
  can, the profile and the registry hive included.
- **A write-restricted token at Low integrity** is refused those deletes
  and the user's process memory, but still reads the profile and cannot
  write the store. **With the user's SID deny-only** it is refused reads
  and deletes, but opens the user's other processes for reading, and
  cannot write the store either.
- **An AppContainer**, or a less privileged one (LPAC), made from the
  user's own token still runs as the user: an object that grants the user
  and ALL RESTRICTED APPLICATION PACKAGES, as a number of the system's do,
  is the build's, and every build of the user shares the account, so
  neither the store's access lists nor a build's own files tell one build
  from another. Made from a build account's token it is the sandbox ([The
  container](#the-container)).
- **The limited token** (RESTRICTED, the build's SID, Users and Everyone
  as restricting SIDs, Chromium's `USER_LIMITED` less the logon SID)
  starts processes and compiles when gcc has a console, but reads the
  user's hive, since `HKCU\Software` grants RESTRICTED read, and creates
  directories in ProgramData and files in `Windows\Temp`. MSYS2 does not
  start under it: the session's directory of named objects lets only the
  logon SID, the user, Administrators, SYSTEM and the window manager
  create in it. So it is not a fallback either.

**A build account** starts processes, loads the system's DLLs, runs MSYS2's
bash, runs gcc when gcc has a console, writes the store through its group's
entry, and is refused everything of the user's and of other builds' that
the table names. Its token is lowered to the Low integrity level, and still
runs MSYS2's bash, gcc and Python there. It is a local account per build
slot in a local group, `nixbld` for a build that is not fixed-output and
`nixfod` for a fixed-output one, as upstream's Linux builds run as `nixbld`
users ([Build users](store-and-builds.md#build-users)), named `nixbld1` to
`nixbldN` and `nixfod1` to `nixfodM`. The service logs a slot on with `LogonUserW`, as a
batch logon with the slot's password, which takes the batch logon right on
the slot's account. Starting the builder under the token that returns
(`CreateProcessAsUserW`) takes `SeAssignPrimaryTokenPrivilege` and
`SeIncreaseQuotaPrivilege`, which a virtual service account can be granted.
An S4U logon, which needs no password, would need `SeTcbPrivilege`, and so
LocalSystem. `CreateProcessWithTokenW`, which has the Secondary Logon
service start the process and so asks no `SeAssignPrimaryTokenPrivilege` of
its caller, is no way around that, since it does not run a build account's
process. A build runs under a pseudoconsole, which its processes share
([The pseudoconsole](#the-pseudoconsole)).

## How a build runs

![The processes of one sandboxed build. The service, which runs as NT SERVICE\nova-nix once daemon install has registered it and is played in CI by a test service, logs the build slot on and starts nova-nix-sandbox run as itself, handing it the slot's token. The helper starts conhost, the pseudoconsole's host, which runs as the service outside the build's job and the slot's logon. It starts the builder as the slot, nixbld1 in the install's naming, inside the slot's logon, on its window station, and inside the build's job; the builder and the processes it starts share the pseudoconsole. A process another service starts for the build runs as the slot, in no job of the build. The helper's sweep ends every process running as the slot, the builder, the processes it starts and the one the other service started, before the build and after it.](windows-sandbox-build.svg)

The service runs as the virtual account `NT SERVICE\nova-nix` once
`nova-nix daemon install` has registered it. It takes a free slot for each
build ([The pool](#the-pool)), logs it on, starts the helper,
`nova-nix-sandbox run`, as itself, and hands it the slot's token by
duplicating it into the helper's process ([The logon and the
handover](#the-logon-and-the-handover)), closing its own copy after the
build. The helper makes the sandbox and runs the
builder in it, and keeps nothing between builds. Making the sandbox in
the helper keeps it where every platform's is
([The sandbox](store-and-builds.md#the-sandbox)), which is why the
service does not start builders itself.

The CI step "The sandbox helper runs builds as build accounts, checked as
a service (Windows)" in [`ci.yml`][ci] plays the service's part. As the
runner's administrator it makes a `nixbld` group, two slot accounts in it
named `nixbld1` and `nixbld2` with the batch logon right, a `nixfod` group
with two such accounts, `nixfod1` and `nixfod2`, one more account in each
group, which only the checks of what the system does for a build use, since
the system's services may keep a logon session of an account they acted
for, the filters that stop the sockets of `nixbld`, a listener on the loopback address over IPv4
and over IPv6, which CI's runner has, a file shared through the machine's
own SMB server, an administrator account in no group of build accounts, two accounts in none that each hold
a privilege a standard user does not (one that raises a logon's integrity
level and one that does not), an account in a group of its own, and a
test service running as its virtual account, which runs the helper from a
copy under Program Files that only administrators can change, and whose
token keeps the two privileges that start a process as another account,
`SeCreateSymbolicLinkPrivilege` and `SeChangeNotifyPrivilege` and no other
(`NN_SERVICE_PRIVILEGES` in [`cbits/nn_service_admin.h`][admin]), and
starts the service, whose checks log each slot on as the service does, hand its token
to the helper by duplication and run the helper over the plans
[`renderWindowsPlan`][sandbox-hs] writes, with the test suite itself as
the builder, and then build a derivation through `Nix.Builder` as the
service does, in a store of their own with the slots' passwords in its
password file. It removes the service, the accounts, their rights, the
filters and the groups however the checks end. The checks,
`accountCheckList`, `storeAccountChecks`, `slotChecks`, `networkChecks`,
`systemChecks` and `buildChecks` in
[`test/Test/WindowsSandbox.hs`][checks], pin each behaviour of the helper,
the service's part and the store below.

The service starts the helper in the helper's own folder, which only
administrators can change, and not in the build directory, which the slot
owns. The helper holds the privileges that start a process as any account,
so a library it loaded from the slot's directory would run with them. A
library the system finds in none of the folders it looks in first is looked
for last in the current directory, and the helper's empty environment leaves
no `PATH` to look in after it, so the build directory as the current
directory would let the slot plant one. Before it reads its plan the helper
limits the directories it loads libraries from at run time to System32 and
its own folder (`SetDefaultDllDirectories`), and it ends with a record that
names the step where that fails. The builder starts in the build directory
the plan names.

The service holds `SeAssignPrimaryTokenPrivilege`,
`SeIncreaseQuotaPrivilege` and `SeCreateSymbolicLinkPrivilege` disabled: once
it has checked its own executable it disables them in its own token, and it
stops if it cannot. They stay held, so what the service may do about the
accounts builds run as is as it was, and the service, its builtins and every
process it starts have them disabled, the helper's probe included, which
enables the two that start a process as another account to show it can and
disables them again. The helper starts with them disabled and disables those
two again before the steps below, enables them for the call that starts the
builder alone and disables them after it. The service starts the helper with no
console, since its standard streams are pipes, so no console host starts with
it.

The helper reads its plan from its standard input: the build directory,
the value of the token's handle, the slot's SID, the builder's command
line, the SID of the build's container or none, a memory cap where the plan
names one and the builder's environment ([`sandbox/plan.h`]). Then
`backend_run` in [`sandbox/windows.c`] takes these steps:

1. It checks that the token is a primary token at the Low integrity level
   whose user is the plan's slot, and that it is a token of the plan's
   container, or of none where the plan names none (the stage
   `token-container`), and makes its handle uninheritable, so that no
   process of the build holds it.
2. It ends every process running as the slot ([The sweep](#the-sweep)).
3. For a build in a container, it makes the window station and the
   desktop the builder runs on ([The slot's logon and its window
   station](#the-slots-logon-and-its-window-station); the stages `station`,
   `desktop` and `station-access`). It makes the pseudoconsole and the
   thread that drains it, then the build's job. The pseudoconsole's host process starts as the service,
   with a copy of the helper's token in which the two privileges are
   disabled, and the builder runs on it ([What is open](#what-is-open)).
4. It enables the two privileges in its own token, the service's, for the
   call that starts the builder alone. The helper's probe,
   `nova-nix-sandbox probe`, checks only that it can enable them and
   disable them again.
5. It starts the builder suspended, impersonating the token it was given,
   on the window station of the slot's logon, which for a build in a
   container is the one the helper made, attached to the
   pseudoconsole, opted out of ALL APPLICATION PACKAGES where the plan
   names a container, with `NUL` as its standard input and the build log
   as its standard output and error, the only two handles it inherits, and
   disables the two privileges again.
6. It puts the builder in the job and starts the thread that watches the
   lifeline. For a build in a container it reads the token of the builder it
   has started, which has not yet run, and ends the builder, failing the
   build at the stage `container`, unless that token is of an AppContainer
   with the SID the plan names and carries the security attribute
   `WIN://NOALLAPPPKG`, which the system gives the token of a process
   started opted out of ALL APPLICATION PACKAGES and no other token of an
   AppContainer, or if it cannot read the token. It then resumes the
   builder.
7. It waits until the job holds no process, ends every process running as
   the slot again, closes the window station and the desktop and the
   pseudoconsole, and exits with the builder's exit code.

A step that fails before the builder runs writes one record on the status
channel, the helper's standard output, which no process of the build
inherits: the step, an error code (a Win32 code for every step but
reading the plan), and the plan entry or process it concerns, if any
([`WindowsStage`][sandbox-hs]). A failure after that goes to the build
log. The builder's command line is the plan's, which the service writes
as `CreateProcessW` would from the program and its arguments, and the
helper starts the builder with it as it stands, since the C runtime's
`argv` holds the helper's own in the system's code page and loses what that
cannot hold. The program of a `.bat` or `.cmd` file has its arguments
quoted for `cmd.exe`, as the process library quotes them; the `cmd.exe`
a derivation names as its builder runs as that file, not the one `ComSpec`
names, which an unsandboxed build runs.

### The slot's logon and its window station

A window station holds a clipboard, an atom table and desktops, which
the processes on it share. A process that loads user32 or gdi32 connects to
a window station and a desktop, and the helper starts the builder with an
empty desktop name, which puts it on the station Windows makes for its
token's logon session, named for the logon's ID, `Service-0x<high>-<low>$`,
and that station's `Default` desktop. The service logs the slot on for each
build, so that each build's logon, and with it its station, is new. While a
build runs it may open its own station by name, though not for
`GENERIC_READ`, and another slot's build may not open it at all.

Windows checks every connection but the first against the access lists of the
station and the desktop, and the lists it gives them grant the slot's account
and Administrators and never a container. In no container the slot connects.
In a container every process of the build that loads either library, except
one that makes the station, would end with `0xC0000142`, among them a program
GHC built that the build starts. So for a build in a container the helper
makes the station and the desktop itself, before it makes the pseudoconsole,
while it impersonates the container's token: the station is made for no name,
which takes the logon's name, with a list that grants the logon's SID and the
container's the rights a connection takes (`READ_CONTROL`,
`WINSTA_READATTRIBUTES`, `WINSTA_ACCESSCLIPBOARD`, `WINSTA_ACCESSGLOBALATOMS`)
and `WINSTA_CREATEDESKTOP`, and the Low mandatory label with no write up; the
`Default` desktop is made on it, as the helper's own station is switched to it
for that call, with a list that grants both `READ_CONTROL`,
`DESKTOP_READOBJECTS`, `DESKTOP_CREATEWINDOW`, `DESKTOP_CREATEMENU`,
`DESKTOP_ENUMERATE` and `DESKTOP_WRITEOBJECTS` and carries the same label. No
other code of the helper touches window stations while its own is switched,
and the switch is undone before the builder starts. The helper then takes
`WINSTA_CREATEDESKTOP` from both entries, so that no process of the build can
make a desktop, and holds both objects until the build is over. The list the
station ends with and the desktop's list also hold an entry that grants OWNER
RIGHTS (`S-1-3-4`) `READ_CONTROL` and nothing else. Windows documents that an
entry for OWNER RIGHTS takes the place of the rights the owner of an object
holds without the list's granting them, `READ_CONTROL` and `WRITE_DAC`, so
that the owner holds the rights the entry grants and no others. CI's checks
show that each list holds the entry; they do not show what the entry does, and
whether it keeps a process outside the container that owns either object from
changing its list has not been tried. The list the station is made with has no
such entry, because the helper's own handle to the station is made with the
right to change the list, which it holds through ownership, and narrowing the
list needs it: with the entry in that list the narrowing is refused with
`ERROR_ACCESS_DENIED`. CI's checks also show a process of the build in the
container refused a desktop on its station, and refused opening the station by
its name, even to read its list. A step that fails is the stage `station`,
`desktop` or `station-access`. The rights of a connection are the set with
which the processes tried start: the command interpreter, and a program GHC
built, which loads user32. Which right each of them needs has not been tried
one by one. The station's name is the logon's, so the station Windows would
have made for the logon is not: the call that makes it fails where one of the
name exists.

A virtual service account may not name a window station, which is why
the helper makes none for a build in no container, and the station it makes
for a container is the logon's own, which the token it impersonates is of.
The service's own station is no alternative, since user32 does not load
there.

### The image, opened as the slot

`CreateProcessAsUserW` opens the builder's image with the access of the
thread that calls it, not of the token it starts the builder with: called
as the service, it runs as the slot an image only the service may read.
So the helper calls it while impersonating the token it was given
(`ImpersonateLoggedOnUser`) and reverts after, on every path, and a
derivation cannot name as its builder a file its slot may not read, nor,
in a container, a file the container may not read. A
revert that fails ends the builder and the helper. A launcher, the
helper's own image started as the slot to start the builder with
`CreateProcessW`, would open the image as the slot too, but adds a process
to every build and needs a pipe of its own to report a failed start.

### The job

The build's job is made with:

- **Kill on close.** Its last handle is the helper's, so the build ends
  with the helper however the helper ends. The lifeline, the helper's
  standard input past the plan, ends the job when it closes.
- **A memory cap, where the plan names one.** Past the cap a process's
  commit fails, and the helper says in the build log which process reached
  it. A build's plan names none, so a process of a build may commit what the
  machine allows; the checks give the helper one.
- **Death at an unhandled exception.** A crashing process ends at once,
  with the exception's code.
- **No breakaway.** No process in the job can start one that breaks away
  from it.
- **A completion port.** The helper waits on it until the job holds no
  process. A job a process of the build makes nests in the build's, and
  its messages can reach the same port, so the helper reads the job's
  count of its processes rather than trusting a message.

The builder starts suspended and runs only once it is in the job, so
nothing it starts is ever outside it. The job nests in any job the helper
is in.

### The pseudoconsole

The helper has no console, since the service starts it with pipes for its
standard streams, so it gives the builder one: the builder is attached to a
pseudoconsole the helper owns, which every process the build starts shares
unless it asks for one of its own, so that gcc and the bash of MSYS2 compile
and run on it. A process started with a console of its own, as libiberty
starts gcc's subprograms when gcc has none, starts under a build account,
in a container and in none; CI's checks show both. That a build needs the
pseudoconsole to run its tools, and not only to have a console to share, is
not shown ([What is open](#what-is-open)).

The pseudoconsole's output is the console's screen rendered as terminal
sequences, not the build log, so a thread of the helper reads it and drops
it, which also keeps the console from waiting on a full pipe. The
builder's standard output and error are the helper's own standard error,
the build log, as on Linux, so the log holds the bytes the build wrote.
Before build 26100 (Windows 11 24H2 and Windows Server 2025)
`ClosePseudoConsole` waits until its last output has been read, so the
helper closes the console while the drain still reads, and closes the
drain's end only after.

### The sweep

A build can have a process started for it outside its job: a service the
build asks starts it, as WMI's `Win32_Process.Create` does, so it is in no
job of the build and outlives the build. So the helper ends every process
running as the slot's account before the builder starts and once the job
holds no process, as upstream ends every process of its build user before
and after a build ([Build users](store-and-builds.md#build-users)).
DCOM, the Task Scheduler (a task for the account that runs with no
password, an S4U task), Secondary Logon and BITS are other ways to have a
process started for an account, and what is shown to keep a slot from them
is [below](#starting-a-process-outside-the-job).

A listing of the processes misses one started after it, so the helper
lists them again until a listing finds none of the slot's running, for up
to ten seconds in all. It asks for the right to end a process and the
right to wait on it apart, since a process's access list can grant one and
not the other, and leaves a process it may end but not wait on to the next
listing. A process of the slot's account found running when no build of
it is, before the builder starts or once the job holds none, was started
outside the job, so the sweep ends it and reports it, and reports one it
could not end as well: the helper writes the record `sweep` before the
build, with no builder started, and `survivors` after it, which fails the
build. A sweep that still finds one running after ten seconds is reported
the same way, and so is a listing of the processes that cannot be made
after a build, whose error the record carries, which is said in the build
log too. The service sets the slot aside on each of these records ([A slot
set aside](#a-slot-set-aside)). A listing that cannot be made before a
build says nothing of the slot, and a cause that fails it for one slot
fails it for every slot, so the helper reports it as a step of the setup
that failed, with the record `process-list`, and the build fails with the
error and the slot stays in the pool.

The sweep finds a process's account by opening the process and querying
its token, which works for a process whose access list grants the
service, as the list of every process the slot starts does while it keeps
the default the service gives the slot's token. A process it cannot open
or whose token it cannot query it passes over as another account's, so a
process of the build that gives itself a list granting the service
nothing is not found, and not ended. The logon session it holds is listed
once the build ended, which keeps the slot out of use ([A slot set
aside](#a-slot-set-aside)). Windows' listing of processes by
session, `WTSEnumerateProcessesExW`, named no account for a process a
restricted token stood in for, one its caller could not open, in the
measurement made; a process of a slot's own account whose list grants the
service nothing was not measured.

### Starting a process outside the job

WMI, DCOM, the Task Scheduler and Secondary Logon each start a process for
a caller: a service the caller asks, running as SYSTEM or as the caller's
account, makes it, so it is in no job of the build. BITS can too, through
the command a transfer job runs when it ends, and no check tries it.

A build in a container is refused all of them: WMI, DCOM, the Task
Scheduler and BITS are COM servers, and COM is refused to a less privileged
container altogether, and the container refuses Secondary Logon ([The
container](#the-container)). nova-nix writes nothing in the machine's COM
limits for it: Windows' own limits grant no such container anything.

A build in no container, as a build is under `sandbox = false`, or under
`relaxed` for a client the daemon trusts where it is fixed-output or sets
`__noChroot`, is held by its token's Low integrity level, as CI's checks
show it:

- **WMI.** A slot's token that asks WMI's `Win32_Process.Create` for a
  process is answered access denied by WMI's own namespace security
  (`WBEM_E_ACCESS_DENIED`, `0x80041003`), which CI observed and a check
  requires. A process of the account at the Medium integrity level, as a
  plain batch logon gives it, is not refused, and connects to WMI through
  COM. DCOM's session to the machine is a network logon, which the denied
  network logon right an install gives the group refuses, which no check
  shows.
- **Secondary Logon.** A process of a slot's account at Low integrity is
  refused a process started through the service, with Win32 error 5 (access
  denied), and one at Medium integrity, as a plain batch logon gives it, is
  not. A process at Low also cannot open a process of a higher level for
  the rights that start a child under it or take a handle from it
  (`PROCESS_CREATE_PROCESS` and `PROCESS_DUP_HANDLE`), so it cannot make the
  helper's process or the service's the parent of a process of its own.
- **The Task Scheduler.** A task for the account is refused, with an access
  denied or a folder not found error. A task that names the account's own
  principal is refused at Low integrity and taken at Medium, which the
  checks show side by side, so the Low token is what refuses it. A task
  that runs with no password (an S4U task, `schtasks /ru` the slot `/np`)
  is refused at Low integrity in the checks, and was refused with access
  denied at Medium in a measurement, so the Low token is not shown to be
  what refuses it.

CI's checks have a build in no container ask WMI, the Task Scheduler and
Secondary Logon for a process as a slot, and a build in a container connect
to WMI through COM, and require the refusal each is said to give above and
that the slot has no process running afterward. A process started anyway is ended by the sweep and sets the slot
aside ([A slot set aside](#a-slot-set-aside)), and one that
holds a logon session of its own is found by the checks of the account's
sessions ([The logon and the handover](#the-logon-and-the-handover)). One
whose access list grants the service nothing, which the sweep does not see,
holds the logon session it runs in. A check starts such a process in a
session of its own, as the slot's account, while a build runs, and requires
the build to fail naming a logon session and the slot to be set aside.
Another starts one in the build's own session, outside the job, with a write
handle to an output, and requires the build to stand with its slot waiting
and the registered output not to change when the process writes through the
handle after the build. A third starts a process the sweep may query and not
end, and requires the build to fail for it and the slot to be set aside. A
launcher no check tries, BITS among them, and a call that reaches the Task
Scheduler's or another service's interface without the tools the four name,
is not shown to be stopped by anything: what finds a process it starts is the
sweep and the same session check.

### The container

A sandboxed build runs in a less privileged AppContainer (LPAC) of its own,
layered on the slot. An AppContainer's token holds the account's SID and
groups as any token does, and a container's SID and capabilities beside
them, and Windows grants such a token access to an object only where the
object's access list grants both the account and the container: the
container's SID, one of its capabilities, ALL APPLICATION PACKAGES or ALL
RESTRICTED APPLICATION PACKAGES. A less privileged container does not hold
ALL APPLICATION PACKAGES, which much of the system grants, so only what
grants it by its SID, a capability or ALL RESTRICTED APPLICATION PACKAGES
lets it in. Upstream sandboxes a build in namespaces of its own on Linux;
the container is the Windows counterpart, and the slot is the build user.

The service makes the container's token when it logs the slot on
(`nn_slot_logon` in [`cbits/nn_build_slots.c`][slots]). Windows'
`CreateAppContainerToken`, which kernelbase exports and no import library
names, so the service looks it up at run time and refuses the logon where
the system lacks it, makes the token from another, and makes the
directory of named objects the container gets; it refuses a token at the
Low integrity level, and a caller that does not answer for the token's
account, so the service calls it with the logon's token before it lowers
it, while it impersonates that token. A container's token runs at Low
whatever its source's level. The service then gives it the default access
list of a slot's token with the container's SID granted all access beside
the others, so that a process of the build opens again what it made, and
lowers its own copy of the logon's token as it does for every slot. It
keeps that copy for its questions about the account's logon sessions,
which the system answers no container, and hands the helper the
container's token alone; the helper starts the builder with the
attribute `PROC_THREAD_ATTRIBUTE_ALL_APPLICATION_PACKAGES_POLICY`, which
opts it out of ALL APPLICATION PACKAGES and makes the container a less
privileged one. Each build's container is named for a number drawn for the
build (`containerName`), so that its SID, and its directory of named
objects, is no other build's. No profile is made for it.

The container holds `registryRead`, which a process in a less privileged
container needs to start a child process or a 32-bit image, and nova-nix's
own capability `novaNixStore` ([`storeCapability`][access]), which a store
the service keeps grants, and a fixed-output build's holds `internetClient`
too (`containerCapabilities` in
[`src/Nix/Builder/BuildUser.hs`][build-user]). What grants the container:

- **The store.** The store's directory grants the capability the right to
  create entries in it and, in an entry of its own, to list it, beside the
  groups' grant, and a
  valid path grants it read and execute, beside Users and the groups ([The
  store's access lists](#the-stores-access-lists)). The install's handover
  of a store gives each path in it that entry too, a store the service
  already keeps among them, so that a path registered before is readable to
  a container, and an uninstall takes it off again.
- **The way to the build directory.** The capability may list each directory
  from the drive's root to the build directory, each on itself alone. The
  programs of a build find a path by listing the directory that holds each
  part of it, as bash, make and the C runtime's `stat` do, which a container
  refuses where it may not list the directory, so a path every account may
  read is not found without it ([The directories on the way to the
  store](#the-directories-on-the-way-to-the-store)).
- **The build directory.** The service grants the container full control
  of it beside the build's logon session ([The build
  directory](#the-build-directory)).
- **What the build makes.** The token's default access list grants the
  container, so an output carries an entry for it until it is registered,
  which the check of a slot's output accepts as it accepts the logon
  session's ([An output a slot made](#an-output-a-slot-made)).
- **The window station and the desktop.** The helper makes the station and
  the desktop the builder runs on, with lists that grant the container and
  the slot's logon the rights of a connection, so that a process of the
  build that loads user32 or gdi32 starts ([The slot's logon and its window
  station](#the-slots-logon-and-its-window-station)).
- **The system.** System32 and the other folders Windows' own processes
  load from grant ALL RESTRICTED APPLICATION PACKAGES, so the system's
  libraries load.
- **`NUL` and the mount point manager.** A system whose lists for the two
  devices do not grant ALL RESTRICTED APPLICATION PACKAGES, Windows Server
  among them, has an entry added that grants the capability the access
  ([The devices a container opens](#the-devices-a-container-opens)).

What a container refuses a build, as CI's checks and the measurements that
chose the container show it:

- **The network.** A container without `internetClient` has no socket at
  all: it cannot connect, listen or resolve a name, the loopback address
  included, and the WinHTTP proxy service's port is closed to it.
  `internetClient` lets a fixed-output build connect and resolve as a
  client, and still not reach the loopback address. It lets it reach a
  private address too: on the machine the checks ran on, which is not
  joined to a domain, a connection to its default gateway succeeded on the
  ports the gateway answers on and the same container without
  `internetClient` was refused. That is as upstream's fixed-output build,
  which shares the machine's network. No check does it, since a CI runner has
  no private host that answers.
- **A password of any account.** A batch logon and a network logon, the
  Secondary Logon service, a change of an account's password and an NTLM
  exchange are each refused before the password is checked, so no build
  can bring an account to the machine's lockout threshold.
- **COM.** Windows' own COM limits grant ALL APPLICATION PACKAGES and the
  `lpacCom` capability, and a less privileged container holds neither, so
  `CoInitializeEx` itself is refused it, and with it WMI, DCOM, the Task
  Scheduler and BITS.
- **Named objects.** What the build makes as a named object is in its
  container's own directory, out of reach of the session's namespace and of
  every other build's, and an event a process outside any container made in
  the session's namespace with no access list, under a `Global\` name, is
  refused it as access denied, where a build in no container opens it.
- **An account's name.** The lookup of an account's name from its SID is
  refused as access denied, as a check shows for the account the build runs
  as, so a program that asks for one, as `whoami` does, fails.
- **Folders that let Users create in them.** A folder that grants Users
  the right to create and carries the Low label, which a slot in no
  container may create in, grants the container nothing.

An image runs in a container only where it has a base relocation table,
since Windows relocates every image a container loads, and an image built
to load at one address keeps one base across every process that loads it.
nova-pkgs' stages that cannot be built so, kaem, stage0 and Mes, declare
`__noChroot`; they build in no container, for a client the daemon trusts,
where the machine's own `nix.conf` sets `sandbox = relaxed`, and are
substituted from a cache otherwise. MSYS2's runtime does not start in a
container, since it makes a directory in the global namespace of named
objects.

### The devices a container opens

A device grants a container what its access list grants the container's
SID, one of its capabilities, or ALL RESTRICTED APPLICATION PACKAGES
(`S-1-15-2-2`), which a less privileged container holds, as
[The container](#the-container) says. Two devices need that access to run
the programs a build starts:

- **`\Device\Null`, which a program opens as `NUL`.** nova-pkgs' bash
  opens it for `/dev/null`, as git and a configure script do. The access is
  `0x001201bf`, `FILE_GENERIC_READ`, `FILE_GENERIC_WRITE` and
  `FILE_GENERIC_EXECUTE`: the build opens it to read and to write.
- **`\Device\MountPointManager`.** A program that asks for the path of an
  open file with its drive letter, `GetFinalPathNameByHandleW` with the DOS
  volume name, asks this device. A GHC program's `getExecutablePath`, git's
  lookup of its working directory, Rust's `canonicalize` and the C++
  library's `weakly_canonical` do. The access is `0x001200a0`,
  `FILE_GENERIC_EXECUTE`: the build runs a device control on it.

The lists of Windows 11 build 26300 grant ALL RESTRICTED APPLICATION
PACKAGES both, which a reading of them shows. Windows Server 2025, build
26100, grants neither: each list names Everyone, Restricted Code, SYSTEM and
Administrators, and a container's token matches only an entry for ALL
RESTRICTED APPLICATION PACKAGES, its own SID or a capability it holds. No
check has read the lists of another build, Windows 10 22H2 and Windows
Server 2022 among them. A container on a system whose lists grant neither
can open neither device, so a tool that opens `NUL` fails, and so does a
program that asks for a path's drive letter.

Each device's access list is built again at every boot, and only SYSTEM and
Administrators may change it. The service `nova-nix-devices`, which
`nova-nix daemon install` registers, runs as `LocalSystem` and puts one
allow entry for nova-nix's store capability (`novaNixStore`,
[`storeCapability`][access]) on each list, with the mask above, so that
every build's container opens both. The service `nova-nix` starts it when it
starts, before it serves, and waits up to 30 seconds for it to stop. Before
each build of a program in a container, it reads the two lists again and
starts the service once more where either lacks the access, since a list
kept since the boot may have been replaced; where the lists grant the access
it starts nothing. A build in a container whose lists still lack the access
after that is refused as a value with a message that names
`nova-nix-devices`, the exit code it last stopped with and `nova-nix daemon
install`. A build in no container and a builtin are not affected.

The service is the one place nova-nix changes a system object that only
SYSTEM may change, and it is kept to the change above:

- **Its command.** `"nova-nix.exe" daemon grant-devices`, the executable
  the service `nova-nix` runs, which takes no other argument, reads no
  file or registry value, and no environment variable but `GHCRTS`, which
  the Haskell runtime reads for every command, and fails at once, changing
  nothing, where the Service Control Manager did not start it
  ([`grantDevices`][devices]).
- **Its token.** It holds `SeChangeNotifyPrivilege` and no other
  privilege. The right to change a device's list is the device's own entry
  for SYSTEM, which the token's user holds, so it needs no privilege for it.
- **What it opens and writes.** It opens each device by its NT name with
  `READ_CONTROL` and `WRITE_DAC` alone, which no DOS link stands in for, and
  writes the device's access list, the list alone: the owner, the group, the
  audit list, whether the list is protected from inheritance, and every
  entry of another SID stay as they are. Where the list already grants ALL
  RESTRICTED APPLICATION PACKAGES or the capability every right of the mask,
  it writes nothing. Otherwise it writes the list with
  every entry for the capability taken off and one allow entry for it with
  the mask added.
- **Who may start it.** SYSTEM and Administrators, and the service `nova-nix`
  to start it and read its state, by the service's own access list; any
  authenticated user may read its configuration, state and access list,
  interrogate it, and send it a user-defined control, which it refuses as
  not implemented. An account that could change its registration to run
  another program is an administrator.

`nova-nix daemon uninstall` stops and deletes the service and takes every
entry for the capability off both lists, which it tries on each list whether
or not it saw an entry, and leaves the entries of every other SID. A list
that cannot be read or changed keeps its entry until the machine restarts,
which the uninstall says, and the other list is done. A machine restart
takes the entries away too, since the lists are built again then, and
the service `nova-nix` puts them back when it next starts.

## Build slots

### Who builds as a slot

A process whose token holds `SeAssignPrimaryTokenPrivilege` and
`SeIncreaseQuotaPrivilege`, enabled or not, can start a process as another
account. It is Windows' counterpart of root, whom upstream's build users
are for ([Build users](store-and-builds.md#build-users)): its
`build-users-group` defaults to `nixbld`, and it runs every spawned
builder as a slot of that group, through the helper's Windows backend,
whatever `sandbox` says, since what a build runs as is the account. SYSTEM,
LocalService, NetworkService and a service running as one of them are such
processes, as is the service `nova-nix daemon install` registers, whose
account the install grants the two privileges that start a process as another
account and whose token keeps them, and CI's test service, which is granted
them. `sandbox` says whether the slot's build runs in a container of its own
([The container](#the-container)), as upstream's says whether a build user's
build runs in namespaces, and it is `true` by default for such a process, as
upstream's is on Linux. A derivation that sets `__noChroot` is refused under
`sandbox = true`, as upstream refuses it. Under `relaxed` a client the daemon
trusts has such a build run as a slot in no container, for a build that asks
to be outside the sandbox is still not to run as the service; so is its
fixed-output build, and so is every build under `sandbox = false`, a
`--no-sandbox` included. A client the daemon does not trust cannot send
`sandbox`, and `relaxed` reads as `true` for its builds: a fixed-output build
runs in a container with the host's network, as under `true`, and a
derivation that sets `__noChroot` is refused in upstream's words for `true`,
since upstream's `relaxed` would let that derivation take its own build out of
the container. Only the machine's own `sandbox = false` puts a build of such a
client in none.

A daemon that runs as a service and builds as slots runs a program for
every client it admits, one it does not trust included, as upstream's daemon
runs every client's builds as build users, and holds them all to the same
slot and container. What differs by trust is the builtins: a builtin runs
in the service's own process, so a client the daemon does not trust has
none run that decodes what it supplies ([What is open](#what-is-open)).

Such a process that is not a service builds a program as itself only where
its own configuration sets `build-users-group` to nothing (`nix.conf`,
`NIX_CONFIG` or its own command line), as upstream's root builds with the
setting empty. There is then no account to sandbox a build in, so
`sandbox = true` finds the sandbox unavailable, and `sandbox-fallback` says
whether the build runs without one after a warning or fails. A daemon's
client never sets the group: a Windows client does not send
`build-users-group`, and a daemon on Windows ignores one a client sends,
trusted or not, with a warning, where upstream applies a trusted client's,
so that no client changes who builds or points the pool at other accounts
([Windows](../concepts/upstream-differences.md#windows) in the departures
from upstream). A group that does not exist, has no members or has none that
is a build account fails the build, naming the privileges and `nova-nix
daemon install`, which makes the accounts.

A daemon that runs as a service and holds the two privileges that start a
process as another account builds a program only as a slot, where upstream's
daemon, as root with the setting empty, builds as root. The service's own
account holds the store and those privileges, and its token is at the
integrity level of the service, so a builder that ran as that account could
open the service's process or duplicate its token and reach
`SeAssignPrimaryTokenPrivilege`, which starts a process as any account. So where the service's own configuration sets
`build-users-group` to nothing, the service runs no program for any client,
one it trusts included, and the refusal says the service builds only as
build accounts and names the setting. A client it trusts has every builtin
run, `builtin:unpack` and `builtin:fetchzip` included, and a client it does
not trust has the builtins that decode nothing a client supplies run, and no
other. The refusal offers no build as the service's own account.

A service that holds `SeAssignPrimaryTokenPrivilege` can start a process
under any token it can obtain, so a compromised service can reach SYSTEM by
known local techniques. Upstream's daemon runs as root and has the same
reach. A builtin runs inside the service process, which holds those two
privileges and the one that creates a symbolic link, for every client it
serves, one it does not trust included, so a flaw in the code of a builtin
that decodes what a client supplies would run with them. Running a builtin
as a slot, as upstream runs one as a build user, is the planned remedy.

Windows starts a service only while its account holds each privilege the
service's registration names as required. The registration the install
makes names the three privileges its account is granted beside
`SeChangeNotifyPrivilege`, so a service whose account has had one taken back
does not start at all: the Service Control
Manager reports error 1297 and the event log shows it. That is the state
`nova-nix daemon uninstall` leaves a service in where it fails after it took
the privileges back, and the one an install's undo leaves where it fails
after it registered the service. Running `nova-nix daemon uninstall` again
removes the service, and `nova-nix daemon install` restores it.

Group Policy that defines the right to create symbolic links, to replace a
process level token or to adjust memory quotas for a process replaces the
account's local grant of that right with the policy's list at each refresh,
so the service then fails to start with the same error, 1297, unless that
list names `NT SERVICE\nova-nix`. Where the policy defines any of the three,
add the service's account to it.

A registration an earlier release made names `SeChangeNotifyPrivilege`
alone, and a list edited by hand can leave out the two privileges that start a
process as another account, name one, or name others, such as
`SeImpersonatePrivilege` or `SeDebugPrivilege`. Each
starts, and the rule follows what the service's token holds, whatever its
account holds in the policy. A token that holds the two privileges builds a
program only as a slot, whatever else it holds. A token that holds nothing
besides `SeChangeNotifyPrivilege`, which is what an earlier release's
registration leaves, has nothing a builder of the service's own account could
take, so such a service builds as that account only where its own
configuration sets `build-users-group` to nothing, and otherwise runs no
program for any client, one it trusts included. A token that holds any other
privilege, one of the two included, runs no program for any client, whatever
its configuration says, since a builder of the service's own account could use
the privilege. The refusal names `nova-nix daemon install`, and, where the
token holds any, the privileges it holds besides `SeChangeNotifyPrivilege`. A
client it trusts has every builtin run, and a client it does not trust has the
builtins that decode nothing a client supplies run, and no other.

A helper that is missing, cannot run or fails its probe fails the build
with the reason, where a fallback would run the build with the service's
own rights. The process runs only the helper beside its own executable and
looks nowhere else for it, and before each build checks the file and every
directory on its path below the drive's root as `nova-nix daemon install`
checks the service's executable: the path is resolved through links and is
on a local drive, each node is owned by SYSTEM, Administrators or
TrustedInstaller and has an access list, no other account is granted a
right that changes it, and the service or a group its token holds may read
and run it. A helper that fails the check is not probed or run, and the
build fails with the reason. A builtin runs in the process itself and takes
no slot. A process that does not hold the two privileges builds as the user,
after the warning `sandbox = true` gives or the refusal
`sandbox-fallback = false` makes; there the helper is probed too, and the
warning and the refusal name the missing privileges, not an unsupported
platform. An elevated administrator's token holds
`SeIncreaseQuotaPrivilege` and not the other, so a console of an
administrator builds as the user.

### The pool

A build takes its slot from the pool its derivation's kind names: a
fixed-output derivation from the local group `nixfod`, and every other
from the group `build-users-group` names, `nixbld` by default, so that
neither kind waits for the other's slots. The fixed-output pool's group is
always `nixfod`, and `build-users-group` names the other's alone. A pool's
slots are the members of its group that are build accounts, in the order
Windows lists them, as upstream's build users are the members of its group:
those named for the group, `nixbldN` or `nixfodN`, that the password file
holds a password for. A member of the group that is neither, an
administrator's own account put there, is passed over and never logged
on. The pool is the directory `userpool` in the store's state directory,
beside the password file, which only the service, SYSTEM and
Administrators may open. It is the store's: one service serves one store
on a machine, and the services of two stores would share the accounts and
take no lock of each other's. A slot is taken by opening the file named for its account's SID there with
no sharing at all, which Windows refuses to every other open for as long
as any handle to the file exists: the service's, and the helper's
duplicate of it, so a slot stays taken while the helper runs even if the
service ends. A build takes the first member whose file it can open, and
while every member is taken says "waiting for a free build user ID" once
and looks again every five seconds, as upstream does.

### A slot set aside

A slot whose account had a process running when no build of it was is set
aside. The helper says so on its status channel: the record `survivors`
after a build, which also fails the build, for a process that was running
once the build's job held none, was started outside it or could not be
ended, and the record `sweep` before one, for a process found, or one that
could not be ended, or a sweep that outlasted its wait, when no builder has
started. A build directory that cannot be removed because a process holds a
node of it open and does not let go sets the slot aside too, since a process
of the slot outside the build holds it. The service then writes a file
named for the account's SID and ending in `.quarantine` in the pool, which
holds the reason, and the pool passes over that slot from then on, so that
no later build runs as an account that has a process outside a build.

A build refused before its builder started is made again in the next free
slot, so one slot with a process left does not fail every build, and a slot
found set aside once its lock is held is let go for the next. A build
finding every slot set aside fails at once, saying so, and does not wait.

A slot is set aside too when the system lists another logon session of the
slot's account once its account is logged on and before the build starts,
when the build is made again in the next free slot, and when a second logon
of the account, made once the build ended, lists a session other than the
build's own and its own ([The logon and the
handover](#the-logon-and-the-handover)): a process of the account that was
started in a logon of its own, or a copy of the build's token, outlived the
build. The build fails, saying which, and no output is registered. So is a
slot whose build's own session the system still lists after the wait while
the service's sweep finds a process of the account running, or cannot end
one or list them: the build fails the same way.

A build's own session the system still lists after the wait, with no process
of the account that the service can open running, does not fail the build.
Something holds the session that the service does not find: Windows keeps
the session of a large build for minutes after its last process has ended,
and a process of the build that gave itself an access list granting the
service nothing, and left the job, holds it for as long as it runs. The
build stands, and says in its log that its slot waits for the session,
naming it. The service writes a file named for the account's SID and ending
in `.waiting` in the pool, which holds the session's identifier, the time
the wait began and when the machine had started by then, so that every
process that takes slots, and the service after a restart, finds it. The
pool passes over a slot that waits, as it passes over a taken slot, and does
not set it aside: a build takes another slot, or waits for one, as it does
while every slot is taken. Once the lock of a slot is held, and before its account is
logged on, the pool asks the system whether the session is still listed.
Where it is not, or the machine has started since the file was written,
since identifiers start again after a restart and one that is listed is
another session's, the file is removed and the slot is free, and the checks
before a build apply to it as to any slot.
Where it is still listed thirty minutes after the build ended, three times
the ten minutes for which Windows keeps the session of a large build,
something holds it that does not let go, and the slot is set aside, for a
reason that names the session, and the file is removed. The install leaves
these files where it removes the ones that set a slot aside, since the
session they wait for is the system's to end. A file the service cannot read
fails the build that took the slot, saying why. Setting a slot aside ends
every process of its account that the service can open for ending, and the
file's reason says which it could not end. The checks after the build run on
every way out of it, a build whose action threw included: an exception
registers no output, and the slot is set aside as it is where the build
returned.

What holds the session is not found, so a process the sweep could not open
can have held a handle to an output since before the build ended, and a
handle is checked when it is opened and not at each write. A process of
another account can hold one just the same: the sweep ends the processes of
the slot's account alone, and a session that has gone says nothing of a
process of any other. Such a process can also change the tree while it is
read: it can make a junction of an empty directory it holds open, or put one
where it renamed a directory from, and a read of the tree by its paths then
reaches whatever the junction names, which the service may read and the
slot may not. A build in a slot therefore registers each output from a
copy, whatever became of its session, made as soon as the output has been
checked and made canonical, which reads no file, and before anything reads
the output. The copy is read
through handles, as [a tree a slot controls](#a-tree-a-slot-controls) is: the
output's root is opened once, as the node it is, each node below it is
opened by its name relative to the handle of the directory that lists it,
as itself and never followed, and what a node is, a file, a directory or a
link, is read from the node that was opened. The copy then judges that node
on the same handle, before anything is read from it: the service must own
it, and its access list must be the protected one that making the output
canonical gave a node of its kind, which names no account of a build. A
node that is not so was made, or had its list changed, after the output was
made canonical, by a process that held a node of it open; the copy fails,
naming the node, and nothing is registered. An entry that has gone when the
copy opens it is passed over, as one the build's own process removed. A
directory that was made a junction after it was listed is, when the copy
opens it, a node of its own made after the output was canonical, so it fails
the copy in that way, and its handle never reaches anything the junction
names. A directory is made in the copy with the case sensitivity of the
directory it copies, read through its handle, as an unpacked archive's
directory is made, so that names that differ in case alone stay two; a
file's bytes are read through its own handle into a new file, and its
executable stream, if it has one, is made on the new file; a link is copied
as a link, its target read from its reparse data through its handle, and the
link is made once the copy lies where it stays, as the links of an unpacked
archive are, as a link to a directory where the link node says it is one and
as a link to a file where it does not, whether or not its target is there,
so that a junction in the output is a link in the copy and nothing it names
is in the copy. A reparse point that is no link has no target, and fails the
copy, naming it. Every node of the copy is made inside a directory of the
store that only the service can create in or open, with the access list
that directory passes down, which names no account but the service, so the
copy's files are new ones, no process of the slot has a handle to any of
them, and no account of a build may change a node of the copy, in that
directory or after the copy is moved. The original is then removed through
handles, and the copy is moved to the output's name through handles, which
never merges the copy into a node a slot made there in between: a file
replaces a file and a directory an empty directory, and a directory over a
file, or either over a directory with an entry, fails the move, so that what
is registered is the copy, and a build whose output name a slot made such a
node at fails and registers nothing. The metadata walk, the rewrite of the
output's store paths, the scan for references and the hash that registers it
all read the copy, which no process of the slot can reach. A process that
turns a directory of the output into a junction while it is copied makes the
build fail, naming the junction, and nothing is registered. The
build says in its log that the output is registered from a copy. A fixed
output of a build that is not in a slot is still replaced by a copy of
itself made by its path, as upstream replaces it; the output of a build in a
slot is replaced by this copy and takes no second one. A process
that hides from the sweep is not ended: it runs as the slot's account, with
what a live build has, until it ends of itself. The slot takes no build
until the session the process holds ends, and is set aside at the limit if
it does not.

A user allowed to build sets every slot aside only by getting a process
started for each slot's account outside its job, which [the container and
the Low integrity level](#starting-a-process-outside-the-job) refuse a slot
through the ways the checks try; builds then fail until the slots are given
back. Giving them back is `nova-nix daemon install`, which does so before
it hands the store over, or deleting the files that end in `.quarantine` in
the `userpool` directory of the store's `.nova-nix` directory, which is all
the install does. A slot is not set aside when the file cannot be written:
it stays in the pool and the reason is logged. A slot set aside is a check
on the account and no confinement of it: a process of the slot that opened
a node of an output before the service made the node canonical keeps the
access it was given then, since access is checked when a node is opened and
not at each write, so what keeps a slot's integrity across builds and after
the output is registered is that no process of the account that the service
can open outlives the build ([Starting a process outside the
job](#starting-a-process-outside-the-job)), and that a process it cannot
open leaves the session listed, so that the slot takes no build while it
runs and the output it held a node of is registered from a copy.

### The logon and the handover

The service reads the slot's password from the password file for each build
and logs the account on with `LogonUserW` as a batch logon, loading no
profile. It does not keep the password past the call, but the password
lives in the service's memory as text and as the wide string the logon
takes, and the runtime reclaims its copies when it does. The token's
default access list grants full control to SYSTEM, the service and the
logon session's own SID, which the token holds as a group, and read control
to its own list alone to OWNER RIGHTS, which what the build creates in the
store takes ([A build's new entries](#a-builds-new-entries)): a process of
the same account in another logon session holds none of those and opens
nothing the build made, except for read control, which the entry for OWNER
RIGHTS leaves the owner, and which shows the build's logon SID. A launcher
that makes a new logon of the account can read that much and no more, and
that is accepted. The logon is refused, with an error of its own, for
an account that is the one the service runs as, whose token has
Administrators as a group, enabled or not, or holds a privilege a standard
user's does not, or runs above the Medium integrity level, and for an
account that is not the one whose slot was taken, which renaming an account
while a build waited would make. A privilege is refused before the
integrity level, so that a privilege that raises it is named. A token that
holds a group beyond the account's own, its primary group, its logon's, the
build accounts', and the ones a batch logon of a local account holds
(Users, Everyone, Authenticated Users, BATCH, LOCAL, CONSOLE LOGON, This
Organization, Local account, NTLM Authentication and the Medium integrity
label) is refused too, naming the group, so that no slot is more than a
standard user. A logon that fails fails the build, naming the account and
Windows' reason, without trying another slot, except one refused because the
account is locked out: that skips the slot for this build, logs it, and sets
nothing aside, and the build fails, naming the lockout, only where every slot
that is not set aside is locked out. A build can lock its own account out,
by logging on as it with a wrong password, where the machine's policy has a
lockout threshold; the slot is skipped until the lockout ends.

The service then lowers the token to the Low integrity level
(`SetTokenInformation`, through a label it builds from the system's own
Low SID), and checks the level it reads back. A process at Low cannot write
an object labelled higher whatever the object's access list grants its
account, and an object with no label counts as Medium, as nearly
everything the system makes has none, so a slot's writes are the build directory's and the store directory's, which carry the
Low label ([The build directory](#the-build-directory), [The store
directory](#the-store-directory)), and what the build makes there. The
helper refuses a token that is not at Low (the stage `token-integrity`).

The token and the lock are never inherited: a process the service starts
inherits every inheritable handle it holds when its standard handles are
redirected, which is how the helper is started. The service starts the
helper first, duplicates the token and the lock into its process
(`DuplicateHandle`, not inheritable), and only then writes the plan, which
names the token's value there. Once the account is logged on, and before
the token is handed over, the service asks the system for the logon sessions
it lists (`LsaEnumerateLogonSessions`): the account is to have none but the
build's. The service looks up the account of each session while
impersonating the slot's token, and takes the system to answer for a session
of the slot's own account and to refuse for another account's, passing over
a session it is refused as another account's. That is checked at run time,
not assumed: the check after the build asks about the build's own session
first, and fails the build where the system does not say that it is the
account's. A session that is there is a process of the account from outside
a build, so the slot is set aside and the build runs in the next one.

A token that was never handed to the helper has nothing to check, since only
the service held it: its release closes the token and asks nothing. After
the helper that was given the token exits, the service logs the account on a
second time, as a batch logon with no profile and the same password, while
it still holds the build's token, and asks that logon whether the build's
own session is the account's. It then closes the build's token and waits for
the build's session to end, which it did within 59 ms of the last process
and handle that held the token in a measurement. A session still listed
after five seconds is held by something, and the service sweeps the
processes of the account that it can end to tell what. A process of the
account found running, one it cannot end, or a listing it cannot make is a
process the build started outside its job: the build fails naming the
session, registers no output and sets the slot aside. Where the sweep finds
none, the build stands and its slot waits for the session ([A slot set
aside](#a-slot-set-aside)). Where the
build's session is gone, or waited for, the second logon asks for a session
of the account other than the build's own and its own, so that a session
made after the first question and before the token closed is found too. One
found means a process the build started in a logon of its own, or a copy of
the token held by a process of another account, outlived the build: the
build fails naming the session, registers no output and sets the slot
aside. The second logon is then closed and its session waited for. Each
question is asked again for up to five seconds before it fails, so the
checks take at most 25 seconds, the sweep of the account's processes
included, and the second logon. The questions are skipped where the helper
already reported processes that remained or refused the slot, which would
hold the session as well. They run when the slot is given back, on every way
out of the build, an exception included, with asynchronous exceptions masked
and each wait bounded, so a build that threw sets its slot aside as one that
returned does, and registers nothing. The service then removes the build
directory, or keeps it, and releases the lock last. A helper that ends
before it is given them takes none with it, and the build fails with the
reason.

A build that ends early, an interrupt included, ends the helper through
its lifeline: the service closes it, which the helper answers by ending
the build, sweeping the slot's account and exiting, waits for that for
thirty seconds, and terminates the helper only past them, which ends the
build's job and sweeps nothing. A service that is stopped waits for each
build's release too: the helper's thirty seconds, the removal of the build
directory, which gives up at the first node a process holds after 35
seconds, the slot's release, at most 25 seconds, and the 5 seconds a logon
is allowed, so it tells the Service Control Manager to wait 95 seconds, and
`daemon install` and `daemon uninstall` wait that long for it to stop.

### The build directory

The build directory is where it is for any build, under the store's state
directory, and the service owns it. The directory that holds every build
directory is made with its own list, the state directory's with the
capability's right to list it ([The directories on the way to the
store](#the-directories-on-the-way-to-the-store)), and not with the list the
state directory passes down. Before the builder starts the service
gives it a protected access list that grants full control to the service,
to the build's logon session, by its logon SID, and, for a build in a
container, to the container, by its SID, and read control alone to OWNER
RIGHTS, each passed down to what the directory holds, and nothing to any
other account, the slot's own account, SYSTEM and Administrators
included, and the Low label, which the directory and what is made below it
carry. What the build makes is owned by the slot's account, whose owner
holds the right to rewrite an access list unless an entry for OWNER RIGHTS
is there, so that entry keeps another logon of the account from changing
the lists of what the build makes, and from reading it, while it runs. The
builder's `TEMP` and `TMP` are the directory. Where `keep-failed` keeps a
failed build's directory, the service then opens it to the user who asked,
by the walk [below](#a-tree-a-slot-controls): each node, the entries of a
directory before the directory, gets a valid path's owner and list ([A
valid path](#a-valid-path)), so that every user and every slot, not the one
that built alone, read and run it and the slot that built holds nothing in
it. Entries come before their directory because setting a directory's list
changes the lists of what it holds: Windows turns the entries each node in
it inherited into the node's own and protects its list, with none added or
removed, as a file in a directory that inherits its list shows when the
directory is given a protected list through its handle. Read after that,
every node would look protected. Read first, a node whose list is protected
is one a slot gave it, as a slot may to keep a node from the service, and
the node is left as it is, as is a node the service may not open; the rest
of the directory is opened. A link among them is left as it is, and so is a
file with more than one name, whose other names lie where the walk did not
look, so a link or a file with several names keeps the slot as its owner.
When its directory is set, such a file keeps the entries it inherited as
entries of its own in a protected list, and none is added, so it is not
opened to every user. A directory that cannot be opened so is kept and said
so in a warning.

### A tree a slot controls

A slot makes everything in its build directory, its scratch directory and
its outputs, so it can put a link or a junction among the nodes, or
replace one with a link, between the service's check of a node and its use.
The service therefore reads, writes and deletes such a tree through the
handles of its nodes and never by path past the root. The root is opened
without following a link, and each entry is opened by its name relative to
the handle of the directory that lists it, again without following a link
and without asking for a case-insensitive lookup, which matters only in a
directory marked case sensitive, where the volume then matches the name as
it is spelled, so a node that was swapped for a link between the listing
and the open is opened as the link. An open that an oplock held by a slot
would hold up is completed at once and not waited for. The calls that
follow are not: a deletion or a rename, a read, a write, the removal of a
stream, and the setting of a node's owner and access list can each wait for
the holder of an oplock on the node to acknowledge the break, which of them
do depending on the oplock's level and on the call, and the system sets no
limit to that wait. So that a slot cannot hold the service for as long as
it likes, a thread of the service's own cancels each of those system calls
when the holder has not answered in 35 seconds, the time a Windows file server gives
a client by default to acknowledge a break (the server's `OplockBreakWait`),
so that a holder that answers within what Windows allows on a file server
is not cut off and one that never answers costs the service that long and
no more. One watchdog thread, started by the first such call, keeps a
deadline for each call in flight and cancels the synchronous I/O of the
thread that made it, again every quarter of a second until the call ends,
and a call that failed answers a status of its own, whatever error the
cancel gave it, so the result does not depend on whether the calling thread
masks asynchronous exceptions. The bound is a call's and not an operation's: a
removal gives each node 35 seconds, and a read or a write gives each
megabyte it moves 35 seconds, so a slow transfer is not taken for a held
node and a tree with many held nodes waits that long on each. The call
then fails, naming the node and saying that another process holds it open and
did not let go, and what follows is the caller's: a removal leaves the node
and what it has not yet reached in place and fails naming the node, and a
tree with such a node is not moved aside to clear its path, since the move
waits for the holder too; a write that is cut off leaves a partial file, in
a tree the service then refuses or removes; a build directory removed so
sets the slot aside, as a process of the slot outside the build holds a
node of it, and warns in every build, with a slot or without; a collection
skips the dead path with a warning and carries on, leaving the path
unregistered and the rest of its tree on disk for a later collection to
remove as a tree with no registration, and counting none of its bytes; and
a delete of named paths fails with the held node's error, as upstream's
delete fails.
A tree a slot closed to the service is moved aside by a rename on a handle
opened for the right to delete alone, which is not made for synchronous I/O,
and the watchdog bounds a rename on it as it does on any other: a check
holds an oplock the service's own account never acknowledges the break of
on a file and moves it aside through that handle: the oplock breaks and the call
fails naming the file, after the 35 seconds the watchdog allows. A slot that
holds an oplock on a file and never acknowledges the break has each call a
check makes on that file end within the wait the watchdog allows, and the
check asserts nothing of whether the call succeeds or fails; it is shown to
fail, naming the file, only for a file the service's own account holds.
Whether the system, and not the watchdog, ends a call on a file a slot holds
is not shown.
A link, a junction and any other reparse point is a node of its own, acted
on and never entered. A slot at Low integrity can lead a junction only to a
directory it may write, which the system checks as it sets the junction's
data, and CI's checks show a junction to a directory it may not write
refused. The root's own ancestors are resolved by path, so a root is
to lie under a directory only the service controls. A walk goes no deeper
than half the 32,767 units a path may hold, since each level takes two at
least.
A node is deleted with POSIX semantics, and where the volume does not
support them, with the plain disposition after clearing the read-only
attribute through the handle.
Six things use that walk
([`src/Nix/Store/TreeWalk.hs`](../../src/Nix/Store/TreeWalk.hs) holds the
walk and
[`src/Nix/Store/NodeTree.hs`](../../src/Nix/Store/NodeTree.hs) its Windows
drivers):

- **Removing a tree**, which is a build directory, a scratch directory or
  an output. A directory is deleted after its entries, each node by its
  handle, and a link is deleted as itself with what it led to left alone.
  A node that cannot be deleted fails the removal, naming it, and so does
  one that another process holds open and does not let go of within the
  wait above, which is left where it is.
- **Making an output canonical** when it is registered, which removes each
  node's extended attributes and alternate data streams and sets its time,
  read-only attribute, owner and list, all through its handle, a directory
  before its entries are listed. The extended attributes whose names begin
  with `$KERNEL.` stay, since a process cannot set them and the system may
  tag a file that ran, and a regular file's executable stream stays with its
  content replaced by the marker's own, since only its presence says
  anything and what a build wrote to it must not survive. An output whose
  stream or attribute cannot be removed is refused where the removal is
  denied, and fails the build otherwise. A slot's output is checked on that
  same handle, node by node, before the node is changed ([An output a
  slot made](#an-output-a-slot-made)).
- **Rewriting an output's store paths**, in the bytes of its files and in
  the names of its entries; a symbolic link's target is read and, where it
  changes, replaced by path, which the creation of a link cannot avoid,
  after the output is canonical and so no longer the slot's to change.
- **Copying an output** of a build in a slot, which a process of another
  account may hold a node of ([A slot set aside](#a-slot-set-aside)): each
  node is judged on its handle, a directory is made in the copy with the
  case sensitivity of the one it copies, a file's bytes are read through its
  handle into a new file with its executable stream if it has one, and a
  link is copied as a link of its kind, its target read through its handle.
- **Opening a kept build directory**, above.
- **Telling whether a tree at a store path is the service's own**, where
  nothing has registered the path. A slot can create an entry in the store
  directory, so a tree found at the path of a derivation file or a source
  that is not registered is taken as the service's only where every node
  is owned by the service, SYSTEM or Administrators, no other account may
  change one, and no file has another name. One that is not is removed, and
  one the service cannot remove is moved, whole, to the store state
  directory's `leftover` directory, so a planted root does not block its
  path, unless another process holds a node of it open and does not let go,
  which fails the removal, naming the node.
- **Clearing the paths a build writes**, before the builder runs and after
  a build that fails. A slot can create an entry at any name in the store
  directory, the path of another derivation's output included, and give it
  a list that grants the service nothing as it creates it, which needs no
  right to change a list. A tree there that the service cannot remove is
  moved, whole, to the same `leftover` directory: the service opens its
  root for the right to delete it alone, which the store directory grants
  the service whatever the root's own list says, so the derivation it
  blocked builds. Once the service reports running, a thread of its own
  tries to remove each entry of the `leftover` directory, so that a removal
  that waits on a held file does not hold up the service's start. An entry it
  cannot remove, because the slot that made it closed it, stays, and a
  warning names it; a directory it cannot list is a warning that names it,
  and the service goes on.

The service writes the files it puts in a build directory for the builder
(structured attributes and `passAsFile` files) through a handle on the
directory, which is opened without following a link and refused when it is
one. A file is made new there, so a name the slot has already taken, a link
in its place included, fails the write and nothing is written through it.
A file the service places at a store path, such as a derivation file, is
written the same way to a new name made exclusively in the store directory
and renamed over the path, so a node planted there is replaced and nothing
is written into it.


### Who may connect

The daemon refuses a client whose account Windows puts in the build users'
group, nested groups included, whatever `trusted-users` says, as upstream's
daemon refuses a client whose primary group is the build users', since a
build account is whom a build runs as. It goes by the groups Windows holds
for the account, not by those the client's token shows, which its holder
can shape, and refuses an account whose groups it cannot read.

## The store's access lists

A machine with no local group `nixbld` has a single-user store, laid out
as [Windows](windows.md#the-stores-location-and-access) describes, and so
does a user's own store on a machine that has one. Where the machine has
the group and nova-nix runs as the service's virtual account, the service
keeps the store, and a store directory it creates is laid out for build
accounts ([`StoreAccounts`][access]). Every registered path gets a
valid path's owner and list on either kind of machine. The lists name each
of the groups `nixbld` and `nixfod` that the machine has, and treat them
alike. The descriptors are golden SDDL strings in
[`test/Test/Store.hs`][store-tests].

### The store directory

Its protected access list applies to the directory alone and passes nothing
down: full control for the service, SYSTEM and Administrators, read and
execute for Users, and for each build group the right to create files and
directories and nothing else (`FILE_ADD_FILE`, `FILE_ADD_SUBDIRECTORY`,
traverse, read attributes and synchronize, `0x1000a6`), and the same for the
capability of the builds' containers, which also has the right to list the
directory in an entry of its own (`0x100081`; [The directories on the way to
the store](#the-directories-on-the-way-to-the-store)). A build can add an
entry, its output, but cannot delete, rename or change another's, nor
change the directory. The check that refuses a store directory another
account can change ([`securityDistrust`][access]) accepts those grants, on
the store directory alone and only as they are written there. The group's
entry is the only one that lets a slot create in the directory, so a slot
making its output there shows a group's entry standing for its members'.
The directory carries the Low label, on itself alone, which lets a token at
Low integrity create there: the system labels what it creates Low, and
registration takes the label away ([A valid path](#a-valid-path)). The
group's entry and the label are the layout of a store directory the service
creates, as its virtual account, and no other: a user's own store on a
machine where the service is installed has the single-user layout, whatever
groups the machine holds. `nova-nix daemon install` gives the store
directory that layout whatever it was before: the owner Administrators, the
list above with an entry for the group of each pool, and the label, so a
store made before a group, or before the label, has them, and so does a store
directory the install makes. It is the one
directory whose list the install rewrites. The install's handover of the
store gives each path in it, by its name, the entry a registered path has
for the containers' capability, as it hands the path to the service, so that
a path registered before the install is readable to a build in a container,
as it is to a slot, which holds Users; a path of a store the service already
keeps is given it too. A later step of the install that fails puts the
owner, the list and the label back. An uninstall takes the groups' entries,
the capability's and the label off the directory where it still has exactly
what the install gave it, with or without the capability's entry, and hands
the store back by replacing the service's entry with the user's on every
node under the store's root, taking off every node the entries that allow
the groups and the capability too, the registered paths' among them, before
it deletes the groups. A node with an entry
that may name a group and is anything but a plain allow entry, and a store
directory that is a link, refuse the uninstall before anything changes. The
next install replaces the owner, the list and the label whatever the
directory holds, and does not refuse the store for what it holds.
Both commands walk the store with `SeBackupPrivilege` and
`SeRestorePrivilege` enabled on the process's token, which every open of a
node uses through its backup intent, for the walk alone and put back as
they were found. A build can close a tree to every account, the
administrator who installs among them, with a protected list that grants its
own account alone, and a tree closed so is opened, listed, handed over and
handed back like any other. Each refusal the walk makes, of a link, of a
file with a name outside the root and of a node the handover cannot carry, is
made of the node once it is open, so it holds for a node opened that way. A
token that does not hold a privilege is left as it is, and the walk goes on
as its rights allow.
The service checks for both before it logs a slot
on, and refuses the build, saying the store was not handed to
a service by `nova-nix daemon install`, where either is missing: an account
that holds the privileges that start a build
as another account but keeps a store of its own, SYSTEM, LocalService or
NetworkService, is refused so, and not by a build that cannot create its
output. A single-user store whose directory grants the group rights to
change it is refused for that entry when it is opened, and the message
names the entry and the `icacls` command that removes it.

The store is to lie on a local NTFS volume: a handover refuses one on a
share of a file server, whose server decides who may open what, as it
refuses a ReFS volume. A store path's lock file is in the `locks` directory
of the state directory, which the service alone may write, and not beside
the path as upstream keeps it, so that a slot cannot take the name of a lock
file in the store directory, hold it open, or put a link in its place. A
nova-nix release that keeps the lock beside the path and one that keeps it
here do not exclude each other on a path, so a store is used by one or the
other at a moment.

### The directories on the way to the store

A program in a build's container looks up each part of a path by listing the
directory that holds it: bash in POSIX mode, make and a C runtime's `stat`
call `FindFirstFileW` on every prefix of a path, and a container that may not
list the directory fails the lookup, though the path itself is readable to
it. The capability every build's container holds ([The
container](#the-container)) is therefore given the right to list each
directory on the way to the build directory, in an entry of its own that
applies to the directory itself and nothing it holds: `FILE_LIST_DIRECTORY`,
`FILE_READ_ATTRIBUTES` and `SYNCHRONIZE`, `0x100081`. It grants no right that
changes a directory, which is why the check of a directory another account can
change ([`securityDistrust`][access]) accepts it on every directory it
reads. The directories are:

- the drive's root and each directory above the store's root, which exist
  before the install and are not otherwise changed: the install opens each,
  without following a link, for reading and changing its access list, reads
  the list, adds the entry after the entries it has where none already lets the
  capability list it, and writes the list back through that handle, with the
  kernel call that stores a list as given, so that nothing is passed to what
  the directory holds and every entry and flag it had stays. A directory that
  cannot be opened so, or is a link, refuses the install before anything
  changes. The uninstall takes off the entry that is exactly the one the
  install adds, from each, and no other entry, so the drive's root has the
  list it had before the install, while the service that names the store is
  still registered; an uninstall that names no store, with no service to
  name one, does not know which directories those are, leaves the entries
  and says so, whether or not it has any account to remove, as a run after
  one that stopped once the service was deleted has none, and one that names
  the store takes them off;
- the root where it is not the store directory, and the state directory,
  which the install gives the entry the same way once it has handed the store
  over;
- the store directory, in an entry of its own beside the capability's right
  to create entries in it, since the check accepts the capability's grant on
  that directory only as the create entry is written
  ([The store directory](#the-store-directory));
- the directory that holds the build directories, which the service makes with
  the state directory's list and the capability's right to list it, and which
  the install gives the entry where one is already there.

The uninstall's hand back takes the capability's entries off every node under
the root, those of the root, the state directory and the build directory
among them.

### A build's new entries

What a build creates in the store directory takes nothing from it, so it
gets the default access list of the build's token, and what the build makes
inside it gets the same. The service sets that default to full control for
itself, SYSTEM, the build's logon session and, for a build in a container,
the container, and read control to its own list for OWNER RIGHTS ([The logon
and the handover](#the-logon-and-the-handover)). No other slot is granted,
and no other logon of the slot's account, so another build can neither read, add
to nor delete an output while it is built.

A slot's build directory is the service's and the build's logon session's
alone ([The build directory](#the-build-directory)). CI's checks give each
slot a directory of its own whose list grants SYSTEM, Administrators, the
service and that slot full control, and another slot's build is refused
reading, creating and deleting in it, as is a second logon of the slot's own
account in the directory a build was given.

### A valid path

Registering a path ([`canonicalizeMetadata`][metadata]) walks each of its
nodes through their handles ([A tree a slot
controls](#a-tree-a-slot-controls)), a link not followed and a directory
before its entries. Each file and directory gets the read-only attribute
and the store's modification time, and then each node, in one call through
its handle, the service as its owner, a protected access list and an empty
label list ([`validPathSddl`][access]). The list is full control for the
service, SYSTEM and Administrators, read and execute for Users, each build
group and, where there is a group, the capability every build's container
holds, and read-control alone for OWNER RIGHTS, which takes the place of the
rights a node's owner otherwise holds whatever its list says. A
directory's entries pass down; a file's or a link's carry no inheritance
flags, which Windows keeps on no such node. The empty label list takes away
the Low label a node a slot at Low integrity made carries, which no other
node of a store path has; it is written with the list, so no moment has the
node open to Users that still carries the label, and the call is bounded as
the walk's others are ([A tree a slot controls](#a-tree-a-slot-controls)).
An access list and a label are no part of a NAR, so the path's hash is
unchanged. Every build, the one that made the path included, is refused
each change the checks try, and each may read it.

### An output a slot made

Before an output of a slot's build is registered, the service checks each
node on the handle it then changes it through, before the change, and
requires every node to be the slot's: the slot owns it, whatever its number
of names, and no entry of its access list grants a right that changes it
(writing, appending, deleting, changing the list or the owner, in an entry
that applies to the node or that it passes down) to an account but the
build's logon session, its container where it runs in one, the service,
SYSTEM and Administrators, so an entry that names the slot's own account,
or `OWNER RIGHTS`, which stands for it, fails where it grants such a right.
The entry `CREATOR OWNER` grants
another account nothing and is not counted, and the `OWNER RIGHTS` entry
the token's default list gives, to read the list, grants no such right.
The node's owner holds the right to rewrite its list unless an entry for
`OWNER RIGHTS` applies to the node, so the node is to have one that grants
read control alone: one that does not apply to it, because it only passes
down to the node's entries, does not count, and a node with none is refused
whatever else its list says, as one with an entry that grants more is. A
mandatory label is no part of what is read, so the Low label a slot's node
carries does not count. Another account may have made the node or may write
it after the build, and a node another account owns may be a link to a file
the build had no business changing, so a node swapped for another after a
separate check cannot be taken over. An output that fails is refused in
upstream's words, `suspicious ownership or permission on` the output's path
`for output` its name `; rejecting this build output` for its root, and
`invalid ownership on file` and the node's path for a node in it, and
nothing is registered. A node the service may not read is another's. A tool
that gives a node a list granting a group write, as a POSIX emulation's
`chmod` does, is refused for it.

### An output the service cannot read

The service takes a node through the access the build's default list
gives it, and holds no take-ownership or restore privilege. A build can
lock its output against it by giving a node a list that grants the slot
alone, and clearing the path moves such a tree aside ([A tree a slot
controls](#a-tree-a-slot-controls)). The service then cannot list it, and registration fails, naming
the node, rather than passing it over with the access its build gave it.
The slot that owns the output can still remove it, and the design has
the service remove it as that slot. Holding `SeTakeOwnershipPrivilege`
or `SeRestorePrivilege` would let the service take such a node, but
would serve only a build that had already locked its output against it.

The check of a locked output passes when registration either takes it or
fails naming a node of it; on Windows CI it fails, as the design
records.

## The build accounts the install makes

`nova-nix daemon install` makes the groups and the accounts of the slots
and the filters that stop one group's sockets, and `nova-nix daemon
uninstall` removes what it made. The header of
[`src/Nix/Daemon/BuildAccounts.hs`][build-accounts] says what an install
makes and how one goes wrong, and its `installPlan` and `uninstallPlan` give
the steps in order; the
[command-line reference](https://novavero.ai/docs/nova-nix/cli) says what
each command checks and refuses. A build runs as one of them where the
process holds the two privileges ([Who builds as a
slot](#who-builds-as-a-slot)). An install makes:

- **The groups `nixbld` and `nixfod`**, each with the comment `nova-nix
  build accounts`: `nixbld` for the builds that are not fixed-output and
  `nixfod` for the fixed-output ones ([The pool](#the-pool)). A machine with
  a group lays out a store directory nova-nix creates for its build accounts
  ([The store's access lists](#the-stores-access-lists)).
- **The accounts `nixbld1` to `nixbldN` and `nixfod1` to `nixfodM`**, as
  many as `--build-accounts` and `--fixed-output-accounts` set, 32 and 8 by
  default: a fixed-output build holds its slot for a download and not for a
  compile, so its pool is the smaller. Each is a member of the group of its
  pool and is kept off the sign-in screen. Windows puts each account in
  Users too, and every logon carries Users and Authenticated Users, so a
  slot's token holds both: what keeps a slot out of a place is an entry that
  names its group, which a slot cannot shed.
- **A password for each account**, random, in the file
  `build-account-passwords` in the store's state directory, `.nova-nix`, one
  line for each account of both pools, the `nixbld` accounts first: its
  name, a tab and its password. The file is
  created owned by Administrators, with a protected access list that gives
  SYSTEM and Administrators full control and `NT SERVICE\nova-nix` read
  access, and no other account anything. The list is the file's from the call
  that creates it, so no other list has been the file's; the owner is named
  because a file with none is owned by its creator, whose account would keep
  the owner's right to change the list. The service has full control of the
  state directory, so a name in it may be a link the service's account made:
  the install reaches the file through handles that follow no link, and
  replaces it by a rename made through a handle on the file it wrote. No
  password is logged, put on a command line or written in a message.
- **Five rights for each group**, set in the local security policy:
  `SeBatchLogonRight`, which a build's logon is, and
  `SeDenyInteractiveLogonRight`, `SeDenyNetworkLogonRight`,
  `SeDenyRemoteInteractiveLogonRight` and `SeDenyServiceLogonRight`, so that
  a slot logs on as a batch job and in no other way, and the Service
  Control Manager cannot start a service as a slot. A domain-joined machine can undo this: a Group
  Policy that defines these user rights replaces the local setting at its
  next refresh.
- **Four entries that deny each group creating**, one in the access list of
  each of the root of the system drive, ProgramData, `C:\Users\Public` and
  `%SystemRoot%\Temp`: creating a file and creating a subdirectory, both.
  An entry is ahead of every entry that allows, since one after an entry
  that allows the group has no effect, and behind only entries that deny,
  which the other group's are; it applies to its directory alone and passes
  nothing down; it is written through a handle to the directory, as the kernel's
  call that changes the directory and nothing below it, and the list keeps
  the protection and the inherited entries the directory's had. The entry
  covers the directory itself: a subdirectory of ProgramData, of
  `Windows\Temp` or of Public keeps the right to create that it inherited
  for Users from that directory, which a slot holds through Users.
- **Twelve filters in the Windows Filtering Platform**, a permit and a block
  at each of six layers, which stop the sockets of `nixbld` ([The network
  rule](#the-network-rule)). They are added after the group's entries and
  before its accounts, in one transaction, with the principals the socket
  driver allows, which the install reads and prints, and each object's
  access list lets the service read it.
- **Three privileges for the service's account**,
  `SeAssignPrimaryTokenPrivilege`, `SeIncreaseQuotaPrivilege` and
  `SeCreateSymbolicLinkPrivilege`, set in the
  local security policy for the account's SID, which Windows computes from
  the service's name, so the grant needs no service to be registered. The
  first two start a process as another account. The third lets the service
  create a symbolic link, which it does wherever it writes a link into the
  store: to store a path it substitutes or imports that holds one, to copy an
  output, to rewrite the target of a link an output holds, and for the
  output of `builtin:buildenv`. The service holds it disabled, which is
  enough, since `CreateSymbolicLinkW` enables a privilege its caller's token
  holds for the length of the call, so no code of the service runs with it
  enabled; the sandbox accounts step copies a tree that holds links, with
  the privilege held disabled in the process that copies it, and finds the
  links made. No slot's token has it, since a slot's logon is refused where its
  token holds a privilege a standard user's does not. The service is registered with all three and `SeChangeNotifyPrivilege` as its
  required privileges, a list that can only take privileges from a token, so
  the grant is what puts them there. Only the privileges the account lacks
  are granted. They are the last
  change an install makes to the build accounts, after every part that
  confines a slot, so that the account never holds them while one is missing,
  and the service's registration and its Event Log source follow. An undo takes
  back only what the install granted. Where it takes the grant back and the
  service stays registered with the privileges required, the service does not
  start (error 1297) until `nova-nix daemon install` gives them back or
  `nova-nix daemon uninstall` removes it.

An install also gives back the slots a build set aside ([A slot set
aside](#a-slot-set-aside)), which is no change to the machine to undo. An
install changes nothing in the machine's COM limits, which refuse a build's
container COM as Windows sets them ([Starting a process outside the
job](#starting-a-process-outside-the-job)). The service reads the network
rule's filters before it logs a slot of `nixbld` on ([The network
rule](#the-network-rule)).

Everything that refuses is found before the first change, and a step that
fails undoes itself and each step before it, the last first, and the failure
says what could not be undone. An install is refused where the sandbox
helper beside the executable is missing or an account other than
administrators could change it, as the service runs every builder through it;
on a Windows build older than 17763, that of Windows 10 version 1809 and
Windows Server 2019, the first whose rename and deletion can replace and
remove a read-only file with its attribute left as it is; on a domain
controller, whose accounts are the domain's; where
the Base Filtering Engine, through which the filters are added, cannot be
asked, who may open the socket driver cannot be read where the filters are to
be added, or an object under the rule's keys is not what an install makes; and
where a group or an account of these names exists that nova-nix did not make:
the comment is what says who made one, and the SID of each group and account
is checked just before each change, so one that appears after the install
looked is not taken for nova-nix's. An uninstall removes what an install that
stopped left at the password file's temporary name, a file, a link or a
directory, then the password file, before anything of the store changes: a
file that cannot be removed stops the uninstall there, and the failure says
which, and to close whatever holds it or remove it and run the uninstall
again. A link or a directory holds no password, so one that cannot be removed
is said and left, and the uninstall goes on. It then takes every right the
policy holds for the service's account, those of other kinds too, which it
finds by the SID the service's name gives, so that it does so where the
service is already gone, and before the store is handed back and before any
part that confines a slot is removed. The account is the one that SID names,
which no uninstall deletes. It then hands the store back, and then removes,
for each pool, the entries, the accounts, the filters of the network rule
and the rights, and last the groups, and leaves a group or an
account of these names that nova-nix did not make. It is refused where the
Base Filtering Engine cannot be asked and the group `nixbld` or an account of
it is nova-nix's, since the filters are removed through it. It is refused too
where the store it names has a directory that is not there or cannot be read
and a group that an install made is still there (a domain controller has
none), since nothing then shows whether the store still has entries for the
group. It takes every right the group holds, those other parties gave it too,
so that none stays on a group that is then deleted or kept, and carries on
from where an earlier run stopped when it is run again; a failure once the
hand back has begun says the store may have been handed back, in whole or in
part, and to run the uninstall again, and the service does not start
meanwhile, since its account no longer holds the privileges it starts with.
With no service and no `--store` the store is not known, so the password file
is left in the store's state directory and the groups stay, with nothing of
their own, since the store's directory and the paths registered in it may
carry an entry for each, and the uninstall says so; a run that names the store
hands it back, takes those entries off and deletes the groups.

## The network rule

Upstream gives a build the network only when it is fixed-output, as the
Linux sandbox does here ([The sandbox](store-and-builds.md#the-sandbox)).
On Windows the rule is the account's: a build that is not fixed-output runs
as a member of `nixbld`, which twelve persistent filters in the Windows
Filtering Platform keep from using sockets, and a fixed-output build runs as
a member of `nixfod`, which no filter names ([The pool](#the-pool)). The
install adds the filters ([The build accounts the install
makes](#the-build-accounts-the-install-makes)) and the uninstall removes
them. What the filters do is stop the build's own sockets: they cannot bind,
connect, accept or receive. A sandboxed build's container has no socket at
all unless it is fixed-output ([The container](#the-container)), so the
filters are the rule for a build in no container and a second layer for one
in a container. What they do not stop is under [What is
open](#what-is-open).

There are two filters at each of the six layers where the system authorises
the use of a socket: a connection made, a connection or datagram accepted,
and a local address bound, which an implicit bind by a connect or a send
goes through as well, each for IPv4 and for IPv6. The condition on the
account behind a socket checks the token against a security descriptor, so a
token that holds the group fails a check that denies it, in whatever form
the group takes, a deny-only group of a restricted token included, which an
entry that allows the group does not match. The two filters are a pair:

- the permit, of the higher weight, matches a descriptor that denies
  `nixbld` and then allows the principals that may open the socket driver
  (`\Device\Afd`), so any token that can make a socket and does not hold
  the group is permitted;
- the block matches a descriptor that allows those principals and then
  `nixbld`, so a token that failed the permit's check passes this one and is
  blocked, and so is a token that holds the group enabled, whatever the
  list of principals says.

Neither descriptor carries a mandatory label, which the engine refuses in a
condition's descriptor, so the check treats it as one of Medium integrity.
The token of a slot's build is of Low integrity, and the tests that run
builds as a slot assert that the block holds for it.

Binding is filtered as well as connecting, so a socket of a build cannot
bind to receive a broadcast or a multicast datagram, or be bound implicitly
by a send, and the loopback interface is closed to it whole.

The principals are the ones the driver's own access list allows, which the
install reads from the driver and prints, and which it writes into every
descriptor, so that a token the driver admits to open a socket is one the
block's descriptor matches. An access list that is absent, one with an allow
entry that is not a plain one (a callback, an object or a compound entry),
and one that allows no one are not read, and the install is refused. A filter
that stands with other principals than the driver allows now is replaced in
the same transaction, and the service refuses a build that is not
fixed-output for as long as they differ. The permit decides only within the
rule's sub-layer, and a block in another sub-layer still stands against it.
The sub-layer has the highest weight there is, so that a hard permit of a
sub-layer evaluated before it cannot win over its block.

The objects are nova-nix's own, a provider and a sub-layer found by fixed
keys and listed under the name `nova-nix build accounts network rule`. The
provider names the service `nova-nix`: the engine disables the filters of a
provider at its start unless the service the provider names starts
automatically. The permit's weight is 15 and the block's 14, so within the
sub-layer the permit is evaluated first. Persistent filters outlive a
restart: the Base Filtering Engine loads them when it starts, and the service
refuses a build that is not fixed-output while it cannot read them. They are
the account's and not the job's, so they hold whether the service runs or
not, and for a process that left its build's job, until the sweep ends it.

The engine's default security lets an account that is not an administrator
open the engine and have a connection classified, and read nothing. So each
object the install makes carries an access list that lets the service read
it (`FWPM_ACTRL_READ`) beside Administrators and SYSTEM, which have all
rights, and an object whose list is anything else counts as changed.

The install adds what is missing in one engine transaction, so that a
failure leaves the engine as it was, and the undo of the step removes only
what it added. It is refused where an object under the rule's keys is not
what an install makes: a filter that was changed, one that names another
group, a provider that names another service or is disabled, or a sub-layer
of another weight, provider or persistence. The uninstall removes every
object under the rule's keys, one that was changed too, after the accounts of
`nixbld` and before the group, so that no account is ever without it; where
the engine cannot be asked, it is refused if the group or an account of it is
nova-nix's, and goes on otherwise.

The service never modifies the engine. It opens it as itself and reads each
object by its key, at start and before it logs a slot of `nixbld` on, and
refuses a build that is not fixed-output,
saying why, where a part of the rule is missing or was changed, where a
filter names another group or allows other principals than the driver does
now, where the provider is disabled or the sub-layer is not as an install
makes it, or where the engine cannot be asked, saying access denied where
that is what it answered. It refuses the build too where the machine's
setting `EveryoneIncludesAnonymous`, under
`HKLM\SYSTEM\CurrentControlSet\Control\Lsa`, is on, or cannot be read: the
setting puts Everyone in the token of an anonymous logon, which the permit
matches and the filters take for no build account's, so a build that
impersonates one could use the network, and the refusal names the setting. A
slot's logon is refused unless its token holds the group of its pool as a
mandatory, enabled group and no group of the other pool. A fixed-output build
is not asked about the rule.

What a build that is not fixed-output cannot do is make a socket of its own
bind, connect over TCP to a public address or to a listener on the loopback
address, over IPv4 or IPv6, its own included, accept a connection, or receive
a datagram, and a thread of it that impersonates the anonymous token
connects no more: a socket made before the impersonation is blocked at the
connection, and the system refuses to make one under that token, as under
one whose every group is deny-only. A fixed-output build is under no filter:
it reaches the network as upstream's does.

Two other ways to the network are closed by the system and not by the rule.
An echo request, made through `IcmpCreateFile` and `IcmpSendEcho`, fails with
access denied for a slot of either pool, a slot of `nixfod` included, and
the call that creates a child in an AppContainer with the internet
capability, of either kind, answers it the same, so a build cannot start
one to use the capability. The checks assert both answers for each pool,
and the service's own request is answered.

Where this differs from upstream: upstream's sandbox gives a build that is
not fixed-output a network namespace of its own, whose loopback its processes
can use to reach each other. A filter on the account cannot tell a build's
own loopback from the machine's or another account's, so no socket of a build
that is not fixed-output on Windows reaches the loopback address. What other
accounts do for a build is not stopped ([What is open](#what-is-open)).
Which builds get the network is also the pool's, and so the derivation's kind
alone: upstream gives it too to a build under `sandbox = false`, one relaxed
with `__noChroot` and one marked `__impure`, which on Windows run as
`nixbld` and get none.

Rejected:

- **One pool, with the service adding and removing a filter for each
  build.** The service would need rights on the filtering engine enough
  to add any filter for any traffic on the machine, and the rule would
  live in the service's state: a dynamic session's filters go when the
  service ends, even mid-build, and a persistent one has to be put back
  after a crash.
- **Windows Firewall rules.** They act only while the firewall's profiles
  are on, which the engine's own filters do not depend on.
- **A single block per layer on the group.** A restricted token in which the
  group is deny-only does not match a filter that allows the group, so the
  process it was made for would not be blocked.
- **An AppContainer alone**, which denies the network unless a capability
  grants it, and so holds a sandboxed build ([The container](#the-container)),
  but not a build in no container, which the rule holds too.

## What is open

The install grants the service's account the privileges that start a process
as another account, so a shipped install builds as a slot, and the gaps below
are open in it:

- **A builtin runs inside the service process, which holds the two
  privileges that start a process as another account and the one that creates
  a symbolic link.** A fetch that is not unpacked and `builtin:buildenv` run
  there for every client the service serves, one it does not trust
  included, and so do `builtin:unpack`, `builtin:fetchzip` and a fetch that
  unpacks, which decode what a client supplies, for a client it trusts; a
  client it does not trust is refused those. A flaw in one of them would
  run with `SeAssignPrimaryTokenPrivilege` and `SeIncreaseQuotaPrivilege`,
  and with `SeCreateSymbolicLinkPrivilege`, which creates a link wherever
  the service may write. Running a builtin as a slot is the planned remedy.

- **The console host of a build runs as the service.** `conhost.exe`
  starts as the account that owns the console, the helper's, which is the
  service's, outside the build's job and the slot's logon, with a copy of
  the token of the process that starts it and so the service's integrity
  level. The helper has no console, so the one console host a build has is
  the one the pseudoconsole's creation starts. It serves the builder, and
  every process of the build shares its console, so what a build writes to
  it and the console calls it makes reach it, and a flaw in its handling of
  them would run as the service. The helper disables the two privileges
  before it makes the pseudoconsole, so that host holds both disabled, as the
  helper does while the builder runs. A privilege that is held and disabled
  can be enabled by any code that runs in the process, so a flaw in that host
  would still let its code enable them.

- **A running build can deny another derivation's output path.** The
  service moves a tree it finds at an output's path aside before it builds
  there, but a build that runs while that derivation is built can make the
  entry again after the move, or hold it open without sharing delete, so
  that the service's move or the registration of the output fails and the
  derivation's build fails with it. The owner check refuses a tree that is
  not the service's, so nothing the build makes there is used, and the
  denial lasts as long as the build does.
- **A holder of an oplock can hold the service up for the bound, as often
  as it has nodes to hold.** Any local account can request a read-handle
  oplock on a store file, since store files are readable by everyone, and
  the service may wait up to 35 seconds for each such file a collection has
  to delete, holding the daemon's exclusive gate meanwhile, and for each
  existing derivation file that writing the same derivation again makes
  canonical, which sets its owner and access list. A slot can also plant a
  file at a store path and hold it, so that the path cannot be cleared.
  Neither is closed: the bound makes the cost finite, and a collection that
  finds a held node skips it, but a holder that renews its oplock costs each
  collection the bound again.
- **An output's files are read by path, with no bound.** The scan for
  references reads each file of an output by an open of its path, which
  does not ask for the open to complete while an oplock break is pending, so
  an exclusive oplock that a process of the slot holds on the file stalls
  the scan until the holder acknowledges the break. A process of the slot
  holds one after the build only where it survives the build, and a
  survivor fails the build before its outputs are scanned ([A slot set
  aside](#a-slot-set-aside)), so the stall is possible only for a holder
  those checks miss.
- **A build in no container can send data out and take data in through
  name resolution.** The filters do not stop it: the DNS Client service
  resolves a name as itself, so a build that is not fixed-output reaches the
  machine's resolver through it, and a name it asks for goes to the network.
  A build can send data out in the names, and the answers carry data back,
  in the text records and in the addresses. A check asserts that a name
  resolves from a slot in no container, so that a change in what is open
  shows, and another that a build in a container resolves none.
- **The system acts for a build in no container in a few ways that are not
  a socket of its own.** The WebClient service reaches a server for WebDAV,
  where it runs, and the WinHTTP proxy auto-discovery service fetches a
  script for a caller that asks; the service's port is closed to a
  container, which a measurement showed and no check does. A check asserts that a file read over SMB from the loopback
  address is refused to a slot of either pool, as network access denied. The
  rule is not what refuses it, since a slot of `nixfod` is refused alike.
  What does is not shown: the denied network logon right an install gives
  each group is not among what the checks' accounts hold. A read from
  another machine is not tried. The Background Intelligent Transfer Service and the
  Task Scheduler are shown to refuse a process for a build, and not why
  ([Starting a process outside the job](#starting-a-process-outside-the-job)),
  so what they could carry for it is not known.
- **A fixed-output build that runs at the same time can carry data for a
  build that is not.** The filters see sockets, and a named pipe in the
  session of the service or a Unix domain socket between two accounts is not
  one, so a slot of `nixfod` that has the network can relay it for a slot of
  `nixbld`. Whether two containers can reach each other's pipes is not
  measured.
- **The filters decide within their own sub-layer.** Its weight is the
  highest a sub-layer has, so a hard permit of a sub-layer evaluated before it
  cannot win, and a sub-layer of the same weight, which another product may
  add, has no documented order against it. Whether the filters hold across a
  restart of the machine is not tested: the provider names the service so that
  the engine keeps them enabled, and nothing checks that it does.
- **The sweep passes over a process it cannot open or whose token it cannot
  query.** A process of the build that gives itself an access list granting
  the service nothing is not ended ([The sweep](#the-sweep)): the logon
  session it holds is listed once the build ended, so the slot waits for it
  and takes no build, and is set aside at the limit, and the process runs
  until it ends of itself, as the slot's account with what a live build has.
  The outputs of the build it outlived are registered from a copy it holds no
  handle to, which is read through handles ([A slot set
  aside](#a-slot-set-aside)). A sweep that
  counted such a process as of unknown account would set every slot aside
  wherever the helper cannot query the token of a process of another
  account, which has not been measured on a machine's stock processes; until
  it is, the sweep passes such a process over.
- **Whose a logon session is, as the system tells it, is shown for the
  batch logons the service makes.** The system tells a session's account
  only to a thread that answers for the account, so the check that a build
  left no logon session impersonates the slot's token, and first asks that
  the system tells the build's own session, a batch logon, to be the
  account's. That it tells a session an S4U task or Secondary Logon makes
  the same way has not been seen: the Low token refuses a slot making one,
  so no check meets it.
- **A build in no container can lock any slot's account out.** A slot's
  process outside a container can log on to any slot's account with a wrong
  password, which counts against the machine's lockout threshold where it
  sets one; a container refuses it ([The container](#the-container)), so
  this is open only for a build in no container: under `sandbox = false`,
  which the machine's own configuration sets for every client and a client
  the daemon trusts sets for its own builds, or under `relaxed` for a build of
  a client the daemon trusts that is fixed-output or sets `__noChroot`. A
  client the daemon does not trust cannot send `sandbox`, and `relaxed` reads
  as `true` for its builds, so only the machine's `sandbox = false` puts one
  in none. The service passes over a slot whose account is locked out when
  a build is to take it, and a build already running as a slot whose
  account is locked out fails at its second logon, which asks about the
  account's other sessions, naming the logon that failed, and the slot
  stays in the pool.
- **A store handed to the service without the containers' grants lacks
  what a container needs until `nova-nix daemon install` is run again.**
  Its directory lacks the capability's grant to create, which the service
  refuses a build for, and its paths the capability's grant to read; the
  install gives both.

Not built: a builtin that decodes data a client supplies, run as a slot for
a client the daemon does not trust, which the service refuses; the probe
that the service and its slots are there; and a build of nova-pkgs in the
sandbox.

Not designed:

- **A group deleted by hand.** The uninstall finds each group by name, so if
  an administrator deleted `nixbld` or `nixfod` by hand, its deny entries and
  rights stay on the unresolvable SID, and the filters of the network rule
  stay on `nixbld`'s.
- **A directory other than the four that grants Users the right to
  create.** A slot's token carries Users, and the deny entries are in the
  access lists of four directories and apply to each alone, so a directory
  whose list lets Users create is open to a slot's creating as it is to any
  other account's, unless the Low integrity level stops it: a token at Low
  creates only in an object labelled Low, and an object with no label counts
  as Medium, so the slot's token is refused creating in a directory that
  carries none, whatever its list grants Users. The subdirectories of
  ProgramData, of `Windows\Temp` and of Public keep the right to create that
  they inherited for Users from that directory, and so do other directories
  that grant Users the right to create, such as `Windows\Tasks`,
  `Windows\tracing` and `Windows\System32\spool\drivers\color`. That
  none of them carries the Low label, so that none is open to a slot, is
  unverified: these three are named from the lists Windows is known to give
  them, and no check has created in one as a slot. A directory that carries
  the Low label and whose list lets Users write is open to a slot in the same
  way, and no check lists the directories that carry it.
- **An entry planted at an output's path.** The `nixbld` group's
  create-only right lets a build create an entry at the path another
  derivation's output will have, and lock it against the service. What the
  service writes at a derivation's or a source's path is made new and a
  node found there that is not its own is removed or moved aside ([A tree a
  slot controls](#a-tree-a-slot-controls)); the design covers an output
  whose registration fails, not an entry found at an output's path before
  the build that is to write it.

Not yet shown, among others:

- that no other service starts a process for a slot outside its job: the
  checks try WMI, DCOM, the Task Scheduler and Secondary Logon, and none
  tries BITS
  ([Starting a process outside the job](#starting-a-process-outside-the-job));
- that DCOM is refused a build in no container for its network logon,
  which the checks' accounts, holding no denied network logon right, cannot
  show;
- that a pipe a build makes is out of reach of a concurrent build: builds
  in no container share session 0's namespace for named objects and pipes,
  so one a tool creates with a permissive access list is reachable by a
  concurrent build, whatever the Low token refuses; a named object a build
  in a container makes is its container's alone, which a check shows, and
  no check makes a pipe;
- that a build's tools need the pseudoconsole, and not merely a console of
  their own, to run;
- that the check of the builder's token, which reads a token security
  attribute and not a flag, reads a less privileged container's token on a
  Windows build older than 26100, the one the checks ran on, back to the
  build 17763 the install accepts;
- that a container is refused every named object of the system's, which no
  check tries, and a named object of any kind but an event;
- that a container with `internetClient` reaches a private address on a
  machine joined to a domain or one whose network is classed as private,
  which no check has been run on;
- that the user's processes at Medium integrity are refused by their
  access lists, since the process CI's checks try runs elevated, at High
  integrity, which refuses a build before its access list does;
- that a name in a directory marked case sensitive is matched as it is
  spelled, which the walk's opens leave to the volume and no test on such a
  directory has run;
- that an extended attribute is removed from an output's node, which no
  test sets;
- which account could end a process that grants the service nothing:
  the design names `SeDebugPrivilege`, and the owner's own rights,
  acting as the slot with its password and `SeTakeOwnershipPrivilege` are
  untried.

[access]: ../../src/Nix/Store/Access.hs
[devices]: ../../src/Nix/Builder/Devices.hs
[build-user]: ../../src/Nix/Builder/BuildUser.hs
[slots]: ../../cbits/nn_build_slots.c
[build-accounts]: ../../src/Nix/Daemon/BuildAccounts.hs
[admin]: ../../cbits/nn_service_admin.h
[builder]: ../../src/Nix/Builder.hs
[checks]: ../../test/Test/WindowsSandbox.hs
[ci]: ../../.github/workflows/ci.yml
[metadata]: ../../src/Nix/Store/Metadata.hs
[sandbox-hs]: ../../src/Nix/Builder/Sandbox.hs
[store-tests]: ../../test/Test/Store.hs
[`sandbox/plan.h`]: ../../sandbox/plan.h
[`sandbox/windows.c`]: ../../sandbox/windows.c
[`src/Nix/Store/Access.hs`]: ../../src/Nix/Store/Access.hs
