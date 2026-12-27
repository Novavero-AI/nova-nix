# Architecture

nova-nix is an implementation of Nix for Windows that also runs on Linux
and macOS. On the expressions and derivations CI checks, over pinned pairs
of Nix and nixpkgs, it evaluates the same values as the C++ Nix most people
run and computes the same derivations and store paths, and it downloads from
binary caches in the same format. The difference is inside: a Haskell
program whose evaluator keeps its values in C, and on Windows a native
program that needs neither WSL nor another Nix installation.

Upstream Nix is the specification for everything a user can observe. CI
evaluates [packages from pinned nixpkgs trees and a NixOS
system](../../.github/parity/drvpath-cases.txt) with both programs, and
fails unless their derivation paths match byte for byte.

## A build, end to end

Every part takes a turn in `nova-nix build ./default.nix -A hello`.

![The parts of nova-nix and the path of one build through them. The
command line hands the source to the parser, the parser hands an
expression tree to the evaluator, which runs over the C data layer, and
derivationStrict turns what it evaluates into derivations, which are
added to the store once evaluation ends. Below the store, the
substituter adds the outputs a binary cache holds, from its narinfo and
NAR files, and the builder adds the rest, running a sandboxed build
through nova-nix-sandbox.](overview.svg)

*Evaluation puts derivations into the store; realisation fills in their
outputs, from a binary cache where one holds them and by building the
rest.*

## The command line

`nova-nix` runs one command per process. It reads its arguments and
`nix.conf`, settles on a store directory, and runs the parts the command
needs: `eval` stops at a value, and `build` goes on to realise it. The
[command-line reference](https://novavero.ai/docs/nova-nix/cli)
describes every command and flag, with each command's description and
examples. `--help` prints the commands' summaries, the flags and the
settings from the same source.

## The parser

The [parser](evaluator.md#parsing) is hand-written recursive descent
over a lexer that reads the source as bytes. It binds each variable it
can to a position before anything is evaluated, so a name nothing binds
fails at once.

Parsing is pure, and that is one place nova-nix differs inside while
matching outside. Upstream's parser expands a `~/` path itself, so it
reads `HOME` mid-parse and must guard that read in pure evaluation mode.
nova-nix leaves the path for the evaluator to expand.

## The evaluator

Evaluation is lazy, as in any Nix. A binding, an attribute, a list
element or a function argument becomes a thunk. A thunk runs its code
the first time its value is needed, which is called forcing it, and
keeps the value from then on. nova-nix compiles the expression tree into
bytecode, 16-byte instructions in C memory, for the
[evaluator](evaluator.md) to run.
That is what lets thunks live in C: a pending thunk is an instruction's
index and an environment's address, or a deferred application of a
function, so code waiting to run takes nothing on GHC's heap.

The evaluator reaches files, processes and the store only through
`MonadEval`, a class of the effects it needs, so the tests run the same
evaluator with no filesystem at all.

## The C data layer

Everything evaluation makes lives in C: thunks, environments, attribute
sets, lists, lambdas and strings. GHC's garbage collector never sees
this graph, and C packs it tighter: a list is an array of 8-byte
pointers, where a Haskell list spends about 48 bytes on each element.

An evaluation session frees its whole arena when it ends, and `build`
ends its session before the build starts. Until then the
[region collector](evaluator.md#regions) frees garbage as evaluation
goes. A region is everything one force of a thunk allocates. When the
force returns, the region can be reached only through pointers the force
wrote into older objects, or through roots it registered. The collector
keeps a record of both, as a generational collector records pointers
from old objects into young ones. At the end of a large enough force, it
marks from those records and frees garbage the force made. The mark
stops at older objects, so its cost follows what the force allocated,
not the size of the heap.

## Derivations

A derivation is a build recipe: the builder to run, its arguments and
environment, and what it needs. `builtins.derivationStrict` renders one
as a `.drv` file and computes its
[store paths](store-and-builds.md#store-paths), hashing exactly as C++
Nix does. Each derivation's paths depend on the hashes of its inputs, so
one matching derivation path checks a whole closure.

## The store

The [store](store-and-builds.md) is a directory of immutable paths and a
SQLite database of the valid ones and their references. The database
has upstream's tables, but it lives inside the store directory, in
`.nova-nix/`, so a store is one self-contained directory. nova-nix has
no rows for the paths upstream Nix registers and would take them for
debris, so it will not add or remove paths in a store that upstream's
database also manages. A command opens the store itself where its process can
write it, and otherwise goes through a daemon when one is there. On Windows it
starts nova-nix's service where the service is stopped.

## Realisation

To realise a derivation is to make its outputs valid in the store.
nova-nix asks about a derivation's outputs before its inputs, so a
package a cache holds never pulls in what it was built from.

The [substituter](store-and-builds.md#substitution-and-trust) accepts a
narinfo when a trusted key verifies its signature or its content address
makes its path, or any narinfo when `require-sigs` is off, then streams
the NAR into the store, checking its hash and size as it unpacks. The
formats and signatures come from the
[nova-cache](https://github.com/Novavero-AI/nova-cache/blob/main/README.md) library. A fresh
nova-nix substitutes from cache.nixos.org on Linux and macOS, as upstream
does, and from cache.novavero.ai on Windows;
[Configuration](../reference/configuration.md) says how to change it.

## Builds and the sandbox

What no cache holds is built. The builder runs the derivation's builder,
then scans each output for references to other store paths, makes it
read-only and registers it.

Builds are [sandboxed](store-and-builds.md#the-sandbox) by default on
Linux, and on macOS when `sandbox = true`, as upstream's are. On Linux a
build gets its own namespaces and a chroot holding its inputs, and it
reaches the host's network only when it is fixed-output, as a download
is. On macOS a profile of macOS's sandbox confines it. A small C
program, `nova-nix-sandbox`, sets either up and starts the builder,
because the setup has to run in the builder's process before the
builder starts, where GHC's process library runs no code of ours. On
Windows the service `nova-nix daemon install` registers runs each build
through the same program, as a build account and by default in a
container ([the Windows sandbox](windows-sandbox.md)).

## Windows

On Windows nova-nix is a [native program](windows.md) with no POSIX
layer under it. Its store is `C:\nix\store`, but paths are hashed as
`/nix/store/...`, so a derivation has the same paths there as anywhere,
except a source tree copied from outside the store that holds executable
files ([Windows](windows.md#the-executable-bit)).
A builder you start without the service runs as you in a Win32 job object,
unsandboxed.

The Windows package set is [nova-pkgs], built with nova-nix.
Its [bootstrap guide][bootstrap] says how it builds a toolchain from a
seed.

## Where to read more

The other pages take each part further: [the evaluator](evaluator.md), [the
store and builds](store-and-builds.md), and for Windows [how nova-nix runs
there](windows.md) and [its sandbox](windows-sandbox.md), whose rules and
limits are in the [Windows sandbox reference](../reference/windows-sandbox.md).
The [daemon reference](../reference/daemon.md) has what a daemon does for its
clients, the [command-line reference](https://novavero.ai/docs/nova-nix/cli)
has every command and flag, the [API
reference](https://novavero.ai/docs/nova-nix/reference/) the library's modules
and types, and the [roadmap](https://github.com/orgs/Novavero-AI/projects/1)
what is not built yet.

[nova-pkgs]: https://github.com/Novavero-AI/nova-pkgs
[bootstrap]: https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/bootstrap.md
