# The Windows sandbox

A Nix build runs programs nobody on the machine has checked. On Windows,
nova-nix runs each one as a local account made for builds, inside an
AppContainer, Windows' own kind of sandbox, against a store it can add to and
not change. This page explains the parts of that sandbox, why it is built from
them, and what it does not stop.

The [Windows sandbox reference](../reference/windows-sandbox.md) has every
rule, access list, limit and gap. It also says which of them a check in CI
shows.

The sandbox comes with the service that `nova-nix daemon install` registers. A
build made without the service, from a user's console, runs as the user in no
sandbox ([How a build runs](windows.md#how-a-build-runs)).

Upstream Nix, as of 2.36.0, has no build sandbox on Windows: a build there runs
as the user who ran Nix, with no isolation of files or network.

## What a build can and cannot do

A sandboxed build can:

- run the system's programs, and read every path in the store
- write its own build directory and its own outputs
- use the network as a client, if it is fixed-output (its result's hash is
  known in advance, as a download's is)

It cannot:

- change, rename or delete a path already in the store
- read or change what another build is making
- open the user's profile, registry or private files
- use a socket or resolve a name, unless it is fixed-output
- try the password of any account
- ask a Windows service to start a process for it, by the ways nova-nix's
  checks try

One difference from the Linux sandbox matters for purity. On Linux the store a
build sees holds only its inputs and what they need. On Windows it can read the
whole store, so a build that uses an input it did not declare is not stopped.

Each line of these lists has conditions, which [What a build may
reach](../reference/windows-sandbox.md#what-a-build-may-reach) gives with what
enforces them. A build that is not sandboxed, as under `sandbox = false`, still
runs as a build account, but in no container. It is held by fewer of the layers
below.

## The layers

Windows decides what a process may open by its token, the record of who the
process is. Each file, registry key or other object has an access list, which
says what each account may do with it. The first three layers shape the token.
The others cover what a token cannot.

### Build slots

A build slot is a local account that one build at a time runs as. The install
makes two groups of them: `nixbld` for ordinary builds, and `nixfod` for
fixed-output ones. They are the counterpart of upstream's [build
users](store-and-builds.md#build-users).

The account keeps a build away from the user. A file that only the user may
read is closed to it, because it is not the user. Because each running build
has an account to itself, the service can also find a build's processes by
their account and end them.

A new logon for each build separates two builds that use the same account one
after the other. What a build makes is granted to that logon and not to the
account, so a process left from an earlier build cannot open it.

The account alone is not enough. Windows puts it in the group Users, so it
could read what Users may read, create files in the folders that let Users
create, use the network, and ask Windows services to act for it.

### The container

The build runs in an AppContainer, which Windows made for Store apps. For a
process in one, an access list must grant the container as well as the account.
nova-nix uses the stricter form, a less privileged AppContainer, which is
refused even much of what Windows grants to every app.

So the container removes most of what the account gets as a member of Users. It
has no network unless it is given that capability, which only a fixed-output
build is. It cannot use COM, the system by which programs call many Windows
services. Windows refuses its password attempts before it checks the password.

Each build gets a container of its own, so the names it gives to events and
other shared objects are apart from the session's.

A few things must be granted to the container for builds to work at all: the
store, the directories on the way to it, `NUL` and one other device. The
install and the service add these grants, and [The
container](../reference/windows-sandbox.md#the-container) lists them.

The container does not replace the account. Made from the user's own token, a
container still runs as the user, and all of that user's builds would share one
account.

### The integrity level

Windows gives each process an integrity level, and refuses a write to an object
of a higher level whatever its access list grants. A build runs at Low. Nearly
everything on the system is Medium or above, so a build is refused nearly
everywhere but its build directory and the store directory, which are labelled
Low.

A container always runs at Low. The level matters most for a build in no
container, where it is what makes WMI and Secondary Logon, two services that
start processes for a caller, refuse the build.

### The job and the sweep

A job is a group of processes that Windows can limit and end together. The
builder is put in one before its first instruction, and nothing it starts can
leave. When the build ends, or the process that supervises it does, everything
in the job ends too.

A job cannot hold a process that some service started for the build, because
that process is the service's child. So before and after each build a sweep
ends every process that runs as the slot's account.

The sweep can miss a process that hides from the service with an access list of
its own. For that case the service asks Windows whether the build's logon is
still in use:

- If another logon of the account is found, the build fails, and the slot is
  set aside: no build uses it until an administrator gives it back.
- If only the build's own logon remains, and no process of the account is
  found, the build stands. The slot waits until Windows ends the logon, and is
  set aside after 30 minutes. Windows itself keeps the logon of a large build
  for minutes, and the service cannot tell that from a hidden process.

Outputs are always registered from a copy. No process of the slot has a handle
to it when it is moved into place, and no build account can change it.

### The network rule

Windows' own packet filter, the Windows Filtering Platform, refuses every
socket of the group `nixbld`, the loopback address included. The install adds
the filters, and they stay in force whether or not the service runs.

For a sandboxed build the container already has no network, so this is a second
barrier. For a build in no container it is the only one, and it stops sockets
alone.

### The store's access lists

The layers above keep a build away from the rest of the machine. The store is
the one shared place it must write, so the store's own access lists protect it:

- The store directory lets a build account create an entry, and not change or
  delete one.
- What a build creates is open to that build, the service and SYSTEM only,
  until it is registered.
- Registering an output makes the service its owner and gives every build, the
  one that made it included, read access alone.

Before it registers an output, the service checks that the slot owns every node
of it and that no other account could change it. A build controls that tree and
could swap a file for a link while the service works. So the service checks and
changes each node through the handle of the directory that holds it, without
following a link.

## One build from start to end

![The processes of one sandboxed build. The service, which runs as NT SERVICE\nova-nix once daemon install has registered it and is played in CI by a test service, logs the build slot on and starts nova-nix-sandbox run as itself, handing it the slot's token. The helper starts conhost, the pseudoconsole's host, which runs as the service outside the build's job and the slot's logon. It starts the builder as the slot, nixbld1 in the install's naming, in a container of the build's own, inside the slot's logon, on its window station, and inside the build's job; the builder and the processes it starts share the pseudoconsole. A process another service starts for the build runs as the slot, in no job of the build. The helper's sweep ends every process running as the slot, the builder, the processes it starts and the one the other service started, before the build and after it.](windows-sandbox-build.svg)

1. The service takes a free slot of the group for the build's kind, and holds a
   lock on it. It refuses an ordinary build if the network rule is not in
   place.
2. It logs the account on with a password only the service, SYSTEM and
   administrators can read. It makes the container's token from that logon, and
   checks that the account has no other logon.
3. It makes the build directory, open to itself, this logon and this container
   alone.
4. It starts the helper, `nova-nix-sandbox`, as itself, and hands it the slot's
   token. The helper keeps nothing between builds.
5. The helper ends any process of the slot's account, then makes the window
   station (the set of desktops that programs with a user interface connect
   to), the console and the job.
6. It starts the builder suspended, as the slot and in the container. It puts
   the builder in the job and checks that Windows did put it in the container.
   It then writes on the build log that the sandbox is set up, which starts the
   build's clocks, and lets the builder run.
7. When the job is empty, the helper sweeps the account again and exits with
   the builder's exit code.
8. The service logs the account on once more to ask which logons remain, and
   sets the slot aside or makes it wait if one does.
9. If the build succeeded, the service checks each output, makes it read-only,
   copies it, scans the copy for references and registers it.

If a step before the builder fails, the build fails with a message that names
the step. A process or a logon left from outside the build, found at step 2 or
5, sets that slot aside, and the build starts again in another.

## Why this design

### Why an account, and not the user's own token

Windows can derive a restricted token from the user's own, which would need no
accounts and no install. Each kind lacks something a build needs, or gives it
something of the user's:

| Token | Why it fails |
| --- | --- |
| Restricted: every access must also pass a second list of identities | `CreateProcessW` fails, so it starts no process. It loads only the libraries Windows keeps ready for every process (KnownDlls), since System32's files do not grant it, and MSYS2's runtime needs others. The groups they do grant to apps cannot be on the second list |
| Write-restricted: only writes must pass the second list | It can read everything the user can. It can also delete any file the user can, since a deletion is checked against the first list alone |
| Write-restricted, at Low integrity | It still reads the user's profile, and cannot write the store |
| The same, with the user's identity used only to deny | It can open the user's other processes for reading, and cannot write the store |
| A restricted token with Users and Everyone on the second list, close to one Chromium uses | It starts processes, but reads the user's registry, since `HKCU\Software` grants it. It creates directories in ProgramData and files in `Windows\Temp`. MSYS2 does not start, since the token may not create in the session's directory of named objects |
| A container made from the user's token | It still runs as the user, so it may open what grants the user and all such containers, as some system objects do. Nothing tells one build from another |

A build account's token has none of these faults. It starts processes, loads
the system's libraries, runs compilers and writes the store, and it is not the
user.

### Why a service with a password file

Starting a process as another account takes two privileges, which a service's
account can be granted. The service logs a slot on with its password, so it
keeps a file of random ones.

A logon without a password exists, but it needs a privilege that in practice
means running as `LocalSystem`, the most powerful account on the machine.
`CreateProcessWithTokenW`, the Windows call that does not ask its caller for
the first of the two privileges, does not run a build account's process.

### Why a helper process

The helper makes the sandbox on every platform, so the service does not start
builders itself. On Windows it also acts as the slot at the moment it opens the
builder's program, so a derivation cannot name a program that its slot may not
read. A small launcher running as the slot would do that too. It would add a
process to every build, and need a channel of its own to report a failed start.

The helper makes a window station only for a build in a container, because
Windows' own never lets a container in. For a build in no container, Windows
makes one that works. The helper could not name one there, since a service's
virtual account may not. The service's own is no use either: user32, a library
many programs load, does not load on it.

### Why the network rule follows the account

| Alternative | Why not |
| --- | --- |
| One pool, with a filter added and removed for each build | The service would need the right to add any filter for any traffic on the machine. A filter tied to the service would go when it ends, even during a build, and one that outlives it would need repair after a crash |
| Windows Firewall rules | They act only while the firewall's profiles are on |
| A single block on the group | A process can turn its group into one that only denies, and the block then does not match it. A permit for everyone else, with a block for the rest, does |
| The container alone | It does not cover a build in no container |

The cost is that the rule goes by the kind of derivation alone. An ordinary
build's sockets are stopped even under `sandbox = false`, where upstream gives
it the network, and it cannot use the loopback address to talk to itself.

## What it does not stop

Read this before you rely on the sandbox against a hostile build. The full
list, with what has not been shown, is under [What is
open](../reference/windows-sandbox.md#what-is-open).

In any build:

- Builtins, which are fetches and a few other steps, run in the service's own
  process and not in a slot. A flaw in one would run with the service's
  privileges, which can start a process as another account. A client the daemon
  does not trust can use only those that do not decode what it supplies.
- The console host, Windows' `conhost.exe`, runs as the service, outside the
  sandbox. A flaw in how it handles what the build writes would run as the
  service.
- A compromised service can become SYSTEM. Upstream's daemon runs as root, and
  has the same reach.
- A process that leaves the job and closes itself to the service is not ended.
  It keeps running as the slot's account, with what a live build has. Its slot
  takes no other build meanwhile, and it cannot change the registered outputs.
- A running build can block another derivation's output path, so that the other
  build fails.
- A process that holds files open can delay the service, by up to 35 seconds
  for each call. The scan of an output for references has no such limit.
  Whether an account that can only read the output can stall it has not been
  tried.
- A fixed-output build that runs at the same time could relay the network to an
  ordinary build through a pipe. Whether two containers can reach each other's
  pipes has not been measured.

A build in no container also:

- can send data out and take data in through name resolution, which Windows
  does for it
- can have other services act for it, since the network rule stops sockets and
  not a service that fetches something on request. No check tries to start a
  process through DCOM or BITS
- can read what Windows lets any member of Users read, and create in a folder
  that lets Users create and is labelled Low. No check lists the folders that
  are
- can lock build accounts out with wrong passwords, where the machine has a
  lockout threshold
- can be reached by another such build through a pipe or an object made with an
  open access list

Some of the protection is not shown by any check. No check restarts the machine
to see that the network filters still hold, and none tries the system's own
named objects from a container.

## Where to read more

- [Windows sandbox reference](../reference/windows-sandbox.md): every rule,
  access list, limit and gap
- [Windows](windows.md): the service, the store's location, and builds without
  the service
- [Stores and builds](store-and-builds.md): build users and the sandbox on
  Linux and macOS
