# The Windows sandbox

In the Windows sandbox a build runs as a local account of its own, a
build slot's, in a job none of its processes can break away from, with
every process of that account ended before and after it, against a
store whose access lists let it add new paths and change no valid one.
This page says how that sandbox works, why it is built that way, and
which of it is built.

On main the sandbox helper's Windows backend ([`sandbox/windows.c`]) is
built, and Windows CI runs it through a test service the way the service
is to run it, but no `nova-nix` build runs through it:
[`hostSandboxBackend`][sandbox-hs] names no Windows backend, so under
`sandbox = true` a Windows build runs after a warning as
[Windows](windows.md#how-a-build-runs) describes, in a job object as the
user, or fails with `sandbox-fallback = false`
([`placementFor`][builder]). The store's access lists
([`src/Nix/Store/Access.hs`]) are built and in use: every path nova-nix
registers on Windows gets a valid path's owner and list, and a store
directory nova-nix creates on a machine with a local `nixbld` group gets
the layout for build accounts
([The store's access lists](#the-stores-access-lists)). The daemon runs
as a Windows service when the Service Control Manager starts it, and
`nova-nix daemon install` registers it as one that runs as
`NT SERVICE\nova-nix` and keeps the store
([Windows](windows.md#the-daemon-and-the-service)); its pools of build
accounts and the network rule are designed and not built, and a slot's
build directory is not designed yet ([What is open](#what-is-open)).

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
| read, add to or delete another build's outputs while they are built | the default access list of each build's token, which grants no other slot ([A build's new entries](#a-builds-new-entries)) |
| reach the user's TEMP, profile or APPDATA, a file only the user may read, the user's registry hive or the user's processes | running as an account that is not the user |
| open another build's window station | each logon having a station of its own ([The slot's logon](#the-slots-logon-and-its-window-station)) |
| leave a process running once it ends | the job, and the sweep of the slot's processes, within its limit ([The sweep](#the-sweep)) |
| reach the network, unless it is fixed-output | filters on the `nixbld` group (designed, [The network rule](#the-network-rule)) |
| create directories at the system drive's root or in ProgramData, or files in Public or `Windows\Temp` | deny entries for the build accounts' groups (designed) |

The user is whoever asked for the build. The first five rows are pinned
by the Windows account checks, which a builder runs as a slot account
against the CI runner's own user ([How a build runs](#how-a-build-runs)
says how CI runs them); the user's processes only at High integrity
([What is open](#what-is-open)). Until the deny entries exist, a build
account may do what the last row names: the design records a build
account creating directories at the system drive's root and in
ProgramData and files in Public and `Windows\Temp`.

## Why build accounts

Windows decides what a process may open by its token. A build needs a
token that starts processes, loads the system's DLLs and writes the store,
and reaches nothing of the user's. Each token Windows can derive from the
user's own fails one of those, as runs on Windows Server 2025 and Windows
11 measured:

- **A restricted token**, with RESTRICTED (S-1-5-12) and a per-build SID
  as its restricting SIDs, starts no process. `CreateProcessW` fails with
  access denied for every image tried, with a job and without, though the
  kernel creates a process under the same token, so a read in
  `CreateProcessW`'s user-mode work is refused. It also loads no DLL
  outside the KnownDlls closure: System32's DLLs grant read to Users and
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
- **An AppContainer**, or a less privileged one (LPAC), runs no image
  without a base relocation table. No program TinyCC links has one, nor
  have the stage0-pe32 seeds, so nova-pkgs' bootstrap cannot run in one.
- **The limited token** (RESTRICTED, the build's SID, Users and Everyone
  as restricting SIDs, Chromium's `USER_LIMITED` less the logon SID)
  starts processes and compiles when gcc has a console, but reads the
  user's hive, since `HKCU\Software` grants RESTRICTED read, and creates
  directories in ProgramData and files in `Windows\Temp`. MSYS2 does not
  start under it: the session's directory of named objects lets only the
  logon SID, the user, Administrators, SYSTEM and the window manager
  create in it. So it is not a fallback either.

**A build account** starts processes, loads the system's DLLs, runs
MSYS2's bash, runs gcc when gcc has a console, writes the store through
its group's entry, and is refused everything of the user's and of other
builds' that the table names. It is a local account per build slot in
the local group `nixbld`, as upstream's Linux builds run as `nixbld`
users ([Build users](store-and-builds.md#build-users)); the design names
the slots `nixbld1` to `nixbldN`. The service is to log a slot on with
`LogonUserW`, as a batch logon with the slot's password, which takes the
batch logon right on the slot's account. Starting the builder under the
token that returns (`CreateProcessAsUserW`) takes
`SeAssignPrimaryTokenPrivilege` and `SeIncreaseQuotaPrivilege`, which a
virtual service account can be granted. An S4U logon, which needs no
password, would need `SeTcbPrivilege`, and so LocalSystem.
`CreateProcessWithTokenW`, which has the Secondary Logon service start the
process and so asks no `SeAssignPrimaryTokenPrivilege` of its caller, is
no way around that: it put the build accounts' processes in their jobs and
none of them ran. One thing a build account cannot do that the user can,
start a process with a new console of its own, is why a build runs under
a pseudoconsole ([The pseudoconsole](#the-pseudoconsole)).

## How a build runs

![The processes of one sandboxed build, as designed. The service, designed to run as NT SERVICE\nova-nix and played in CI by a test service, logs the build slot on and starts nova-nix-sandbox run as itself, handing it the slot's token. The helper starts conhost, the pseudoconsole's host, which runs as the service outside the build's job and the slot's logon. It starts the builder as the slot, nixbld1 in the design's naming, inside the slot's logon, on its window station, and inside the build's job; the builder and the processes it starts share the pseudoconsole. A process WMI starts for the build runs as the slot in session 0, in no job. The helper's sweep ends every process running as the slot, the builder, the processes it starts and the one WMI started, before the build and after it.](windows-sandbox-build.svg)

The service runs as the virtual account `NT SERVICE\nova-nix` once
`nova-nix daemon install` has registered it. As the design has it, the
service takes a free slot for each build, logs it
on and starts the helper, `nova-nix-sandbox run`, as itself, handing it
the slot's token as an inherited handle and closing its own copy after
the build. The helper makes the sandbox and runs the
builder in it, and keeps nothing between builds. Making the sandbox in
the helper keeps it where every platform's is
([The sandbox](store-and-builds.md#the-sandbox)), which is why the
service does not start builders itself.

On main the CI step "The sandbox helper runs builds as build accounts,
checked as a service (Windows)" in [`ci.yml`][ci] plays the service's
part. As the runner's administrator it makes a `nixbld` group, two slot
accounts of its own in it with the batch logon right, and a test service
running as its virtual account, granted the two privileges, and starts the
service, whose checks log each slot on and run the helper over the plans
[`renderWindowsPlan`][sandbox-hs] writes, with the test suite itself as
the builder. It removes the service, the accounts, their rights and the
group however the checks end. The checks, `accountCheckList` and
`storeAccountChecks` in [`test/Test/WindowsSandbox.hs`][checks], pin each
behaviour of the helper and the store below.

The helper reads its plan from its standard input: the build directory,
the value of the token's handle, the slot's SID, the memory cap and the
builder's environment ([`sandbox/plan.h`]). Then `backend_run` in
[`sandbox/windows.c`] takes these steps:

1. It enables the two privileges in its own token, the service's. The
   helper's probe, `nova-nix-sandbox probe`, checks only that it can.
2. It checks that the token is a primary token whose user is the plan's
   slot, and makes its handle uninheritable, so that no process of the
   build holds it.
3. It ends every process running as the slot ([The sweep](#the-sweep)).
4. It makes the pseudoconsole and the thread that drains it, then the
   build's job.
5. It starts the builder suspended, impersonating the slot, on the window
   station of the slot's logon, attached to the pseudoconsole, with `NUL`
   as its standard input and the build log as its standard output and
   error, the only two handles it inherits.
6. It puts the builder in the job, starts the thread that watches the
   lifeline, and resumes the builder.
7. It waits until the job holds no process, ends every process running as
   the slot again, closes the pseudoconsole, and exits with the builder's
   exit code.

A step that fails before the builder runs writes one record on the status
channel, the helper's standard output, which no process of the build
inherits: the step, an error code (a Win32 code for every step but
reading the plan), and the plan entry or process it concerns, if any
([`WindowsStage`][sandbox-hs]). A failure after that goes to the build
log. The builder's command line is the helper's own past its program's
name and the `run` verb, as its caller wrote it, since the C runtime's
`argv` holds it in the system's code page and loses what that cannot
hold.

### The slot's logon and its window station

A window station holds a clipboard, an atom table and desktops, which
the processes on it share. A build gets the station Windows makes for its
token's logon session, named for the logon's ID,
`Service-0x<high>-<low>$`, and that station's `Default` desktop: the
helper starts the builder with an empty desktop name, which is how a
process gets that station. The service is to log the slot on for each
build, so that each build's logon, and with it its station, is new.
While a build runs it may open its own station by name, though not for
`GENERIC_READ`, and another slot's build may not open it at all.

The helper makes no station, because it cannot: a virtual service account
may not create a named window station, asking for an unnamed one returns
its own, and it may not change the access list of its own, so no station
it made could be opened to the slot. A desktop on the service's own
station starts the builder, but user32 does not load there.

### The image, opened as the slot

`CreateProcessAsUserW` opens the builder's image with the access of the
thread that calls it, not of the token it starts the builder with: called
as the service, it runs as the slot an image only the service may read.
So the helper calls it while impersonating the slot
(`ImpersonateLoggedOnUser`) and reverts after, on every path, and a
derivation cannot name as its builder a file its slot may not read. A
revert that fails ends the builder and the helper. A launcher, the
helper's own image started as the slot to start the builder with
`CreateProcessW`, would open the image as the slot too, but adds a process
to every build and needs a pipe of its own to report a failed start.

### The job

The build's job is made with:

- **Kill on close.** Its last handle is the helper's, so the build ends
  with the helper however the helper ends. The lifeline, the helper's
  standard input past the plan, ends the job when it closes.
- **A memory cap per process.** Past the plan's cap a process's commit
  fails, and the helper says in the build log which process reached it.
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

A process started with a console of its own, as libiberty starts gcc's
subprograms when gcc has none, ends at once with `0xC0000142` (a DLL's
initialisation failed) under every build token tried, the build
accounts' included, and starts under the user's own; why is not known. A
process attached to a console its parent owns shares it and starts. So
the builder is attached to a pseudoconsole the helper owns, which every
process the build starts shares; gcc compiles there, and MSYS2's bash
runs there.

The pseudoconsole's output is the console's screen rendered as terminal
sequences, not the build log, so a thread of the helper reads it and drops
it, which also keeps the console from waiting on a full pipe. The
builder's standard output and error are the helper's own standard error,
the build log, as on Linux, so the log holds the bytes the build wrote.
Before Windows 11 24H2 `ClosePseudoConsole` waits until its last output
has been read, so the helper closes the console while the drain still
reads, and closes the drain's end only after.

### The sweep

A build can have a process started for it outside its job. WMI's
`Win32_Process.Create` starts one as the slot, in session 0 and in no job,
which holds what it copied from the build, the build log among it, and
outlives the build and the service. So the helper ends every process
running as the slot's account before the builder starts and once the job
holds no process, as upstream ends every process of its build user before
and after a build ([Build users](store-and-builds.md#build-users)).
Windows' Task Scheduler and a per-user COM class, two other ways to have a
process started, refuse a slot account.

A listing of the processes misses one started after it, so the helper
lists them again until a listing finds none of the slot's running, for up
to ten seconds in all. It asks for the right to end a process and the
right to wait on it apart, since a process's access list can grant one and
not the other, and leaves a process it may end but not wait on to the next
listing. The sweep fails when it cannot list the processes, cannot end
one it found running as the slot, or still finds one running after ten
seconds: before the build that is reported on the status channel, and
after it, said in the build log, and the build fails.

The sweep finds a process's account by opening the process and querying
its token, which works for a process whose access list grants the
service, as the list of every process the slot starts does while it keeps
the default the service gives the slot's token. A process it cannot open
or whose token it cannot query it passes over as another account's, so a
process of the build that gives itself a list granting the service
nothing is left running, and the build still succeeds
([What is open](#what-is-open)).

## The store's access lists

A machine with no local group `nixbld` has a single-user store, laid out
as [Windows](windows.md#the-stores-location-and-access) describes. Where
the machine has one, the account nova-nix runs as is the service that
keeps the store, and a store directory nova-nix creates is laid out for
build accounts ([`StoreAccounts`][access]). Every registered path gets a
valid path's owner and list on either kind of machine. The lists name
`nixbld` alone; `nixfod` is the network rule's
([The network rule](#the-network-rule)). The descriptors
are golden SDDL strings in [`test/Test/Store.hs`][store-tests].

### The store directory

Its protected access list applies to the directory alone and passes
nothing down: full control for the service, SYSTEM and Administrators,
read and execute for Users, and for `nixbld` the right to create files
and directories and nothing else (`FILE_ADD_FILE`,
`FILE_ADD_SUBDIRECTORY`, traverse, read attributes and synchronize,
`0x1000a6`). A build can add an entry, its output, but cannot delete,
rename or change another's, nor change the directory. The check that
refuses a store directory another account can change
([`securityDistrust`][access]) accepts that grant, on the store directory
alone and only as it is written there. The group's entry is the only one
that lets a slot create in the directory, so a slot making its output
there shows a group's entry standing for its members'.

### A build's new entries

What a build creates in the store directory takes nothing from it, so it
gets the default access list of the build's token, and what the build
makes inside it gets the same. The design has the service set that
default to full control for itself and SYSTEM and read, write, execute and
delete for the slot; CI's checks give full control to SYSTEM, the service
and the slot. No other slot is granted, so another build can neither
read, add to nor delete an output while it is built.

Nothing makes a slot's build directory yet. nova-nix's build directory is
the user's alone ([`OwnerAccess`][access]), and the design says only
that a build's TEMP and TMP are its build directory. CI's checks give
each slot a directory of its own, whose list grants SYSTEM,
Administrators, the service and that slot full control, and another
slot's build is refused reading, creating and deleting in it.

### A valid path

Registering a path ([`canonicalizeMetadata`][metadata]) walks each of its
nodes, a link not followed and a directory after its entries. Each file
and directory gets the read-only attribute and the store's modification
time, and then each node, in one call, the service as its owner and a
protected access list ([`validPathSddl`][access]): full control for the
service, SYSTEM and Administrators, read and execute for Users and
`nixbld`, and read-control alone for OWNER RIGHTS, which takes the place
of the rights a node's owner otherwise holds whatever its list says. A
directory's entries pass down; a file's or a link's carry no inheritance
flags, which Windows keeps on no such node. An access list is no part of
a NAR, so the path's hash is unchanged. Every build, the one that made
the path included, is refused each change the checks try, and each may
read it.

### An output the service cannot read

The service takes a node through the access the build's default list
gives it, and holds no take-ownership or restore privilege. A build can
lock its output against it by giving a node a list that grants the slot
alone. The service then cannot list it, and registration fails, naming
the node, rather than passing it over with the access its build gave it.
The slot that owns the output can still remove it, and the design has
the service remove it as that slot. Holding `SeTakeOwnershipPrivilege`
or `SeRestorePrivilege` would let the service take such a node, but
would serve only a build that had already locked its output against it.

The check of a locked output passes when registration either takes it or
fails naming a node of it; on Windows CI it fails, as the design
records.

## The network rule

The rule is designed and not built. Upstream gives a build the
network only when it is fixed-output, as the Linux sandbox does here
([The sandbox](store-and-builds.md#the-sandbox)). On Windows nothing
decides it: a build account reaches the network, loopback included, as
any local account does.

The slots are to come in two pools: `nixbld1` to `nixbldN` in `nixbld`
for builds that are not fixed-output, and `nixfod1` to `nixfodN` in
`nixfod` for fixed-output ones, N being the `max-jobs` slots so neither
kind waits on the other's pool. Both groups get the store's entries and
the deny entries. The install adds persistent Windows Filtering Platform
block filters keyed on `nixbld`'s SID, at the ALE connect and
receive-accept layers for IPv4 and IPv6, leaving loopback alone, in a
provider and sublayer of nova-nix's own, and the uninstall removes them.
The service picks a slot from the pool the derivation's kind names, and
never touches the filtering engine. The rule is the account's, not the
job's, so it holds whether the service runs or not, and is to hold for a
process that left its build's job as well, until the sweep ends it.

Measured: under such a filter on a slot's SID a build's TCP is refused,
by address and by name, its UDP is dropped and its loopback stays open,
and the same filter keyed on the slots' group blocks the same. Two gaps
were measured too, with no fix tried. A `nixbld` build still reaches
every loopback listener on the machine, other accounts' included, since a
filter on the far end's account blocks nothing, where upstream's private
network namespace gives a build a loopback of its own. And name
resolution stays open: the DNS Client service resolves a name as itself,
so a build learns addresses and can put data in the names it asks for.

Rejected:

- **One pool, with the service adding and removing a filter for each
  build.** The service would need rights on the filtering engine enough
  to add any filter for any traffic on the machine, and the rule would
  live in the service's state: a dynamic session's filters go when the
  service ends, even mid-build, and a persistent one has to be put back
  after a crash.
- **Windows Firewall rules.** Their interfaces are for administrators,
  which the service is not, a rule takes 74 to 91 ms to add and 441 to
  505 ms to remove, and they act only while the firewall's profiles are
  on.
- **An AppContainer**, which denies the network unless a capability grants
  it, but runs no TinyCC image ([Why build accounts](#why-build-accounts)).

## What is open

Not built: the install's part in the slots, which is to make their groups
and accounts and the network rule's filters, and the uninstall's, which is
to remove them; a build through the daemon as a slot's account, until which
the daemon runs no program, and no builtin that decodes data the client
supplies, for a client it does not trust; the probe that the service and its
slots are there; the pool a build's kind names; a Windows test that pins the
fallback; a build of nova-pkgs in the sandbox; and the network rule.

Not designed:

- **A slot's build directory**: what makes it, and its access list.
- **An entry planted in the store directory.** The `nixbld` group's
  create-only right lets a build create an entry at the path another
  derivation's output will have, and lock it against the service. The
  design covers an output whose registration fails, not an entry found
  at an output's path before the build that is to write it.

Not yet shown, among others:

- why a new console fails under a build token;
- that the user's processes at Medium integrity are refused by their
  access lists, since the process CI's checks try runs elevated, at High
  integrity, which refuses a build before its access list does;
- which account could end a process that grants the service nothing:
  the design names `SeDebugPrivilege`, and the owner's own rights,
  acting as the slot with its password and `SeTakeOwnershipPrivilege` are
  untried.

[access]: ../../src/Nix/Store/Access.hs
[builder]: ../../src/Nix/Builder.hs
[checks]: ../../test/Test/WindowsSandbox.hs
[ci]: ../../.github/workflows/ci.yml
[metadata]: ../../src/Nix/Store/Metadata.hs
[sandbox-hs]: ../../src/Nix/Builder/Sandbox.hs
[store-tests]: ../../test/Test/Store.hs
[`sandbox/plan.h`]: ../../sandbox/plan.h
[`sandbox/windows.c`]: ../../sandbox/windows.c
[`src/Nix/Store/Access.hs`]: ../../src/Nix/Store/Access.hs
