# The evaluator

The evaluator turns Nix source into values: the sets, lists, strings and
functions an expression denotes, and the derivations it describes. Two
demands shape it. Everything a user can see has to match upstream Nix:
the values, the errors, which of two failures is reported, and the
derivations down to their store paths. And it has to evaluate nixpkgs,
where one evaluation makes millions of thunks and environments, without
handing that graph to the Haskell runtime's garbage collector.

So an expression takes three steps. The parser reads the source into a
tree and binds its variables. The compiler flattens the tree into
bytecode. The evaluator runs the bytecode lazily, and every value it
makes lives in a C data layer under it, which a region collector frees
as evaluation goes. The [overview](README.md) shows where the evaluator
sits in a whole build.

## Parsing

The lexer reads the source as bytes, as upstream's does. Every token
class is ASCII, and a string literal holds whatever bytes the source
holds, so a Nix string is a byte string from the first step, and a
column in an error message counts bytes, as upstream's columns do.
Decoding the source as Unicode text first would change both: what a
string can hold, and where an error points after a character that takes
more than one byte. A source that starts with a UTF-8 or UTF-16
byte-order mark, as Windows PowerShell's `>` writes one, is read in that
encoding first. On Windows every source's line endings, CRLF and a bare
CR, then read as LF, as [Windows](windows.md#path-spellings) describes.

The parser is hand-written recursive descent over slices of the source,
which keeps what parsing allocates small. Beyond the tree, it does four
things later steps depend on.

It records each name where upstream's parser interns one, in the same
order. A name's symbol is its place in the order names were interned,
and an attribute set keeps its attributes in symbol order. That order
rarely shows, but it decides which failure wins wherever a walk over a
set stops at the first one, such as comparing two sets or calling a
function with arguments it does not take, and which values such a walk
forces before it stops. Interning in upstream's order gives upstream's
answer in each case. The compiler could not do this alone: it never
interns the name of a variable bound in scope, and by the time it runs,
the parser has merged an attribute path written in several places. For
the same reason a string value is never interned, so making a string
never moves the place of a name interned after it.

It binds every variable before anything is evaluated, as upstream does.
A variable bound by a lambda, or by a `let` or recursive set whose
bindings all have static names, becomes a pair of numbers: how many
scopes up, and which slot. Looking it up is one indexed read rather than
a search by name. A name only a `with` could supply is looked up in the
`with` scopes, and the rest by name. A variable that nothing binds and
that no enclosing `with` could supply fails the whole expression at
once, even on a branch evaluation would never take, and
`builtins.tryEval` cannot catch it. Under a `with`, a name that no scope
holds fails only when it is evaluated.

It trims closures. A lambda, `let` or recursive set that refers to an
outer scope and holds no variable looked up by name, even one bound
inside it, records the slots it uses, and the evaluator gives it a flat
environment of those slots alone, with the `with` scopes it sees where it
holds a name a `with` supplies. A scope that holds a variable looked up
by name keeps its parent chain. Without this, a function that uses three
names from the nixpkgs scope would keep the whole scope, and every
environment above it, alive for as long as the function lives.

Last, a relative path literal becomes absolute against the directory of
the file it is written in, so what it names does not depend on which
file is being evaluated when it is forced. A `<name>` path becomes the
call `__findFile __nixPath "name"`, which the search path answers.

## Compilation

The compiler turns the tree into bytecode in C memory: one 16-byte
instruction per expression node, each child compiled before its parent.
Operands of variable length, such as a set's bindings or a lambda's
formals, go in a separate buffer of 32-bit words, and the bytes of
literals in a string table the code owns. A value made from a literal
points at those bytes rather than copying them, since the code outlives
every value made from it.

Bytecode is what lets a thunk live in C. A thunk waiting to run is the
index of an instruction and the address of the environment to run it
in, two plain numbers. A thunk made as a Haskell closure over the
expression tree would instead put every pending computation in nixpkgs
on GHC's heap.

## Thunks and environments

A binding, an attribute, a list element and a function argument become
thunks, and a thunk runs only when its value is needed, which is called
forcing it. A thunk is a 16-byte cell in one of four states:

- Pending, it holds code and an environment, or a deferred application
  of a function to an argument, which a builtin such as `map` makes for
  each element instead of applying the function there and then.
- Being forced, it is a black hole. Forcing it again before the first
  force ends is infinite recursion, which aborts evaluation, past any
  `tryEval`, as upstream's does.
- Computed, it holds its value: a number, a boolean or null inline, or
  a pointer to a C object.
- Failed, it holds the failure its force ended in.

A force that fails leaves the cell failed, holding the failure, before
the failure travels on, as upstream's does from 2.34.0. So when
`tryEval` catches the failure and something forces the same thunk
again, the failure is raised again and nothing is evaluated: what the
thunk traced is traced once. Every cell a failure travels out of holds
the one failure, which gains each line of context added to it until
something catches it, so a later force reports the lines the first one
gathered. The force that finds a black hole leaves the cell failed too,
holding the infinite recursion, so a force while the first one still
runs, once something has caught the recursion, raises it again; the
first force writes over it as it ends. A deferred application is never
a black hole, as upstream's is not, so a force while the first one runs
applies the function again, and the first force writes its own failure
or value over whatever that left as it ends. A force that is
interrupted, or stopped by anything else that is no failure of the
evaluation, puts the cell back to pending, to be evaluated again.

An environment is a word followed by its slots. For a call and nearly
every other frame, the word is the parent's address with the slot count
in its low bits, so the environment costs one word and one pointer a
slot, the shape upstream's environments have.

## The C data layer

Every value lives in C: thunks, environments, attribute sets, lists,
lambdas, builtins applied to some of their arguments, strings and the
bytecode. Haskell holds pointers into it and copies out only what it
reads, such as a string's bytes. Two things follow. GHC's collector
never walks the value graph, however large it grows. And the graph is
packed tighter than Haskell data would pack it: a list is an array of
8-byte pointers where a Haskell list spends about 48 bytes on each
element, and an attribute set is sorted arrays of names, positions and
values, searched by bisection, where a `Data.Map` spends about 48 bytes
on each node.

Two things avoid a copy, as upstream's evaluator does. `a // b` with a
small `b` is a layer of `b`'s entries over `a`, as upstream's attribute
sets layer, rather than a new set holding both. And a string passed from
cell to cell points at one copy of its bytes.

Every read of, write to and allocation in the layer is an action in the
evaluator's monad, run where evaluation reaches it and in order with the
actions around it. No lazily deferred read can look at a cell at a
moment evaluation cannot see, and that is what lets a collector free
memory while evaluation runs. Evaluation is single-threaded, and so is
the layer.

The layer is strict C99. A CI job syntax-checks the C sources with
`-std=c99 -Wall -Wextra -pedantic -Werror`, and the cabal build uses the
same flags without `-Werror`. CI also runs the whole test suite with the
layer built under AddressSanitizer and UndefinedBehaviorSanitizer on
Linux.

### Sessions

An evaluation session owns the layer's memory. The outermost session
sets up the symbol table and the arenas as it starts and frees them
whole as it ends, so a command's values go in one teardown rather than
one by one. `build` ends its session before the build starts, keeping
only what it read out: what to realise, the output paths, and what
evaluation made for the store. Outside a session the allocators refuse,
and the Haskell side raises an error rather than touch memory that does
not exist.

A pointer Haskell keeps past one evaluation step is a root, registered
as it is made: the session's base environment, each imported file's
cell in the import cache, and each value `--arg` gives.

### Regions

A session frees everything when it ends, but a large evaluation needs
memory back long before then. A collector that traced the whole value
graph would spend time in proportion to everything still alive. The
region collector spends it in proportion to what one force allocated.

A region is everything one force of a thunk allocates, from its start to
the store of its value, inner forces included. When the force returns,
an object it allocated can be reached from outside it in only two ways:
through a pointer the force wrote into an older object (the forced cell,
a cell an inner force memoized, a `with` scope resolved to its set), or
through a root registered during the force. The collector records every
such write, as a generational collector records pointers from old
objects into young ones. At the close of a region it marks from those
records and roots, stops at anything older than the region, and frees
what it did not reach.

Age is allocation order. Objects are bumped from blocks handed out in
numbered spans, and an object allocated on its own keeps its place in a
tracker for its kind, so whether an object is younger than a region is a
comparison of two numbers.

The collector marks only at the close of a region that allocated at
least 16 KiB; a smaller region's allocations pass to the region around
it unexamined. What a close finds reached is tenured: later closes do
not mark it again until one marks its whole region, which the outermost
close does, and so does any close whose region holds 1 MiB tenured since
its last whole mark. Both numbers trade the work of marking against the
memory held, so garbage can outlive the force that made it until a
region around it is marked whole. An object allocated on its own is
freed on its own. Memory bumped from a block goes back by 128-byte line,
once nothing in the line is reached, and an allocator whose block is
full bumps next from a run of freed lines.

The collector checks its premise as it runs. A mark that reaches
something already freed aborts the process rather than read freed
memory, until the line or address is handed out again, when the mark
takes it for the new object. Under AddressSanitizer a freed line is
poisoned and a freed address is held back from reuse, which is what
catches a read of either. When one of its tables cannot grow, it stops
freeing and leaves the rest to the session's end. Regions can also run as a
census, which frees nothing and reports what collectors at a range of
thresholds would mark and hold.

## Effects

The evaluator is written against `MonadEval`, a class of the effects
evaluation needs: raising and catching evaluation errors, reading files
and directories, importing, running processes and reaching the store.
`EvalIO` is the instance the commands run. `PureEval` runs the same
evaluator with only the C data layer under it: no filesystem, no store,
and a force that evaluates without memoizing. So the evaluator's tests
of the language need no files and no store, and they exercise the code
the commands run.

## String context

A string carries a context: the store paths its bytes name, so that a
derivation built from the string depends on them. An element of a
context is a plain store path, such as a source copied to the store; one
output of a derivation, which `"${pkgs.hello}"` carries; or every output
of a derivation, which a `drvPath` carries. Concatenation and
interpolation merge contexts.

A builtin that reads a path, such as `import` or `builtins.readFile`,
first realises the path's context: each output it names is substituted
or built then. That is import from derivation, and it goes through the
same store operations as a build. With `allow-import-from-derivation`
off, a context that names an output is refused before anything is built,
even when the output is valid already.

## Derivations

`derivation` is Nix source over the `derivationStrict` builtin, as
upstream's is, and its `drvPath` and `outPath` are lazy, so reading a
derivation's attributes computes no path. Forcing either one runs
`derivationStrict`, which forces every attribute into the builder's
environment, takes the inputs from the contexts of what it forced, and
computes the output paths and the `.drv` file's path from each input
derivation's hash ([Store paths](store-and-builds.md#store-paths)).
Inputs are forced before their dependents, so by the time a derivation is
recorded, every derivation it depends on that the session evaluated has
been recorded too.

`derivationStrict` renders each `.drv` once and records its bytes in the
session rather than writing them. A build writes the whole recorded
closure to the store before it builds anything, so what is built is
exactly what its paths were computed from, and an evaluation that only
computes paths has nothing to write.

## Where evaluation meets the store

A session's store is one of two kinds. `eval` uses a read-only one
unless asked otherwise, as `nix-instantiate --eval` does: it asks the
database what is valid, names the paths evaluation makes without writing
them, and writes only what a fetcher downloads (`builtins.fetchGit` runs
`git` from `PATH`), a copy `builtins.path` or `builtins.filterSource`
makes of a store path with references that a string with context names,
and what it builds for an import from derivation: an output that may not
be substituted, which is every one under `substitute = false` and
otherwise one whose derivation sets `allowSubstitutes = false`, unless
`always-allow-substitutes` is on. It substitutes nothing.
`build`, `derivation show` and the other commands that add what they
evaluate to the store use a read-write one, as `nix-build` and
`nix derivation show` evaluate read-write, and once evaluation ends they
add everything it made, references first, before anything is realised or
printed. Such a copy of a store path with references is added with them as
it is made, in either kind, as upstream adds it.

In a read-write session `builtins.storePath` and `builtins.appendContext`
make the store path they name valid as they run, as upstream's do unless
its store is read-only: a path the store holds, or evaluation made, is
valid already, another is substituted from the caches, and one no cache
has fails the evaluation. A read-only session leaves the path as it is.

Coercing a path to a string, as `"${./src}"` does, hashes the tree and
names its store path without copying it. The session records the copy,
and when its objects are added to the store, the copy is made from the
same tree that was hashed.

## Pure and restricted evaluation

`restrict-eval` and `pure-eval` confine what evaluation can read. Under
either, every file read passes an allow list: a path is readable when it
lies under an allowed prefix or is an ancestor of one, and the list
starts as the search path's roots and grows by each store object
evaluation copies, fetches or writes. `builtins.getEnv` answers empty
under either. `restrict-eval` also holds every fetch to `allowed-uris`.
`pure-eval` empties the search path, removes `builtins.currentTime` and
`builtins.currentSystem`, refuses `builtins.storePath`, and makes the
fetchers demand a hash or a revision.

The rules are pure functions, the walk of a path through its symbolic
links included, so each one is tested on its own, and the IO evaluator
hands them the filesystem. A command-line flag can turn `restrict-eval`
on and import from derivation off, but not the reverse, so a machine
configured for confinement stays confined whatever a command line says.
Only pure evaluation has a flag that turns it off, `--impure`, as
upstream's does, and only `derivation show` takes it. Only `derivation show
--expr` evaluates purely by default, as `nix derivation show` does; every
other command, and `derivation show` of a file, `-` or `<NAME>`, evaluates
purely only when asked to.

## Checked against upstream

CI's [Parity workflow](../../.github/workflows/parity.yml) runs both
evaluators on the same pinned nixpkgs trees, with three pinned upstream
releases, and fails on any difference. The
[derivation path cases](../../.github/parity/drvpath-cases.txt) compare
whole closures: a derivation's path depends on every input's hash, so
one matching path checks every derivation under it. The
[expression cases](../../.github/parity/eval-cases.sh) say where a
difference lives: each runs a small expression through both evaluators
and compares what each prints, errors included, and how it exits.
[nova-nix and upstream Nix](../concepts/upstream-differences.md#how-it-is-checked)
lists the other checks. Parity runs on Linux, the one place CI has
upstream Nix to compare with. The evaluator is the same code on every
platform but for where paths and the environment meet the machine, which
[Windows](windows.md#path-spellings) describes.

## Where to read more

- [The store and builds](store-and-builds.md): what happens to the
  derivations evaluation records.
- [The API reference](https://novavero.ai/docs/nova-nix/reference/): the
  evaluator's modules and types, `MonadEval` among them.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli):
  `eval` and its flags, and the variables that make it report a census
  of the C data layer.
