# Contributing to nova-nix

Bug reports, questions and pull requests are welcome. Use
[GitHub issues](https://github.com/Novavero-AI/nova-nix/issues) for bugs and
questions. Planned work is on the
[Nova roadmap](https://github.com/orgs/Novavero-AI/projects/1).

## Reporting a bug

Search the existing issues first. Include:

- the output of `nova-nix --version`, and your operating system
- the command you ran, with the smallest expression or file that reproduces
  the problem
- the full output, and what you expected

nova-nix aims to behave exactly as upstream Nix does. If the two differ,
include the upstream version you compared against and its output.

## Reporting a security issue

Do not open a public issue for a vulnerability. Report it privately through
[GitHub's vulnerability reporting](https://github.com/Novavero-AI/nova-nix/security/advisories/new).

## Submitting a pull request

Set up as [Building from source](README.md#building-from-source) describes,
then run these checks, which CI also runs, before you push:

```console
$ cabal build --enable-tests --ghc-options="-Werror"
$ cabal test
$ git ls-files '*.hs' | xargs ormolu --mode check
$ hlint src cli app test
```

CI pins the ormolu and hlint versions in
[`ci.yml`](.github/workflows/ci.yml). Format with that ormolu, since its
output differs between releases. CI fails on hlint warnings but not on
suggestions.

Cabal recompiles a C file only when the `.c` file itself changes, not when a
header it includes does. After changing only a header in `cbits/`, `sandbox/`
or `test/cbits/`, run `cabal clean` before you build. Touching the `.c` file is
not enough, since cabal-install compares file contents.

- Keep each pull request to one change, written as [Code style](#code-style)
  says.
- A fix comes with a test that fails without it, and new behaviour comes
  with tests of it.
- CI builds and tests on Linux, macOS and Windows, on macOS once the pull
  request is in the merge queue. Draft pull requests do not run CI; mark
  yours ready for review to run it.
- Give a new dependency PVP bounds, lower and upper. A lower bound raised
  above the oldest release that builds names the API that needs it, in a
  comment in `nova-nix.cabal`.
- Document a new command, flag or `nix.conf` setting in
  `cli/Nix/Cli/Reference.hs`, which `--help` prints.
- Keep source files ASCII. CI's ASCII source job checks them.
- CI checks workflow files with actionlint.
- For a user-visible change, add a file to `changelog.d/` with one bullet: a
  bold summary sentence, then the reason. A library API change adds a second
  bullet that starts with `**Library API:**`.
- CI also tests [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) at the
  commit `.github/nova-pkgs.json` pins. If your change needs a change in
  nova-pkgs, that lands in nova-pkgs first, and the pin then moves to a
  nova-pkgs commit whose Seed ladder run passed.
- Pull requests are rebase-merged, so each commit lands on `main` as written
  and builds and passes the tests on its own. Write commit subjects as
  `Area: summary`, with an area such as `Eval`, `Store` or `CI`.

## Code style

ormolu sets the layout of Haskell code and hlint flags common mistakes.
Review also holds a change to the rules below.

### Comments and documentation

- A comment says why, or what the code cannot show: an upstream quirk, a
  format constraint, why the obvious way is wrong. Haddock says what a
  function does for its caller. A comment that restates the code is
  removed.
- Comments are in the present tense and carry no history, issue numbers or
  line numbers. Where code matches upstream Nix, the comment says what
  upstream does in plain words; upstream's file, function or version
  belongs in the commit message or pull request.
- Every module opens with a Haddock overview, and every name the published
  library exports has Haddock. CI fails on a missing one in the library's
  exposed modules, and on a reference that does not name exactly one
  identifier.
- A long module is divided into sections, each headed by its name between
  two lines of `-- ` and dashes to column 78.

### Haskell

- **Functional core, imperative shell.** Logic is pure and IO stays at the
  edges. An effect reaches pure code as a function argument or a capability
  class, so the core runs in tests without IO. Mutable state (an `IORef`,
  the C layer, a cache) exists only at a deliberate boundary that says why,
  and state that several threads change goes through `atomicModifyIORef'`,
  an `MVar` or STM, never a read followed by a write. `unsafePerformIO` and
  `unsafeDupablePerformIO` appear only at such a boundary, with a comment
  saying why the result does not depend on when or how often it runs, and a
  top-level cell made with one is `NOINLINE`. `unsafeCoerce` and
  `unsafeInterleaveIO` do not appear at all.
- **Small functions that compose.** Transformations are folds, maps and
  traversals. A long do-block or deep nesting is a sign to split.
- **Total functions only.** No `head`, `tail`, `init`, `last`, `!!`,
  `fromJust`, `read`, `toEnum`, `Map.!` or their `Text` and `ByteString`
  kin, and no `maximum`, `minimum`, `foldr1` or `foldl1` on a list that can
  be empty. No `error` or `undefined`: an impossible case is made
  unrepresentable. No field selector on a type with more than one
  constructor, and no incomplete pattern in a `let` or a lambda. Use pattern
  matching, `NonEmpty`, `maybe`, `either`, `Map.lookup`, `readMaybe` and
  `BS.uncons`.
- **Strict by default.** Bang patterns on data fields and accumulators; a
  lazy field says why in a comment. A bang forces only the outermost
  constructor, so a structure that accumulates (a map of lists, a
  long-lived state record) is strict all the way down. Use
  `Data.Map.Strict`, `foldl'` and `modifyIORef'`, strict `ByteString` and
  `Text` unless streaming, and no lazy IO (Prelude's `readFile`,
  `getContents` and `hGetContents`).
- **Types encode invariants.** Use newtypes for domain concepts and match
  exhaustively. An illegal state is unrepresentable: a validated value has a
  smart constructor and a data constructor its module does not export (an
  `.Internal` module that exports one says in its header who may import
  it), and a choice between two behaviours is a two-constructor type, never
  a `Bool` parameter.
- **Failures are values.** An expected failure is an `Either` or a `Maybe`,
  not an exception. Catch the specific exception the code expects
  (`IOException` for a read that may fail), never `SomeException` without
  rethrowing asynchronous exceptions: an interrupt or a killed thread never
  turns into a fallback value. Resources go through `bracket` or `finally`.
- **Threads are resources.** The owner of a forked thread waits for it or
  ends it on every path, and the thread's exception reaches its owner.
- **Bytes, text and paths are different things.** `ByteString` for bytes
  and `Text` for text, decoded once at a stated boundary. A value that names
  a file or comes from the environment keeps its bytes from source to use,
  as a `ByteString` or an `OsPath`; decoding it lossily is a bug, except to
  show it in a message.
- **Narrowing is checked.** `fromIntegral` wraps silently, so where a value
  may not fit its target (an `Int` length going to a `CUInt`, a `Word32` or
  a `CInt`), use `toIntegralSized` or check the bound first.
- **Mind the cost on large inputs.** No `nub`, no `elem` on a list inside a
  traversal, and no `acc ++ [x]` accumulation on input whose size a user
  controls; use `nubOrd`, a `Set`, a `Map` or a builder.
- **Named constants for meaning.** A value with domain meaning gets a name:
  a limit, a size, a setting or file name, a protocol token, an externally
  defined string, and any value that must agree in more than one place. A
  self-describing literal stays inline, and a message used once stays at
  the condition that raises it.
- **No prime-mark names.** No `x'` or `s'`; the next state is named for
  what it is (`rest`, `updated`, `deeper`). Library names such as `foldl'`
  are fine.
- **Guards and matches.** Guards over nested `if`, and pattern matching over
  Boolean tests.
- **Explicit interfaces.** Every module has an explicit export list, and
  every import is qualified or has an explicit import list. An open import
  is only for `Nix.Expr.Types`, the package's core types, and for a module
  the importing module re-exports whole.
- **Laws are tested as properties.** A pure function with a law (a round
  trip, idempotence, an ordering, an inverse) gets a QuickCheck property
  over generated inputs, not only hand-picked examples.
- **Conservative extensions.** Each component's language and default
  extensions are those `nova-nix.cabal` gives it. A module may enable by
  pragma an extension from GHC2021 or one the package already enables;
  anything else (type-level programming, `TemplateHaskell`, overlapping or
  undecidable instances) is justified in its pull request.
- **No warnings.** Code compiles without warnings under the `ghc-options` in
  `nova-nix.cabal`, which CI makes errors. No warning is suppressed except
  the pattern namespace specifier's, whose comment in `nova-nix.cabal` says
  when it goes.

### C

- **Strict C99.** The C in `cbits/`, `sandbox/` and `test/cbits/` is C99 and
  compiles without warnings under the flags of CI's C99 Strict job and its
  macOS and Windows build steps. CI runs the test suite with the C layer
  under AddressSanitizer and UndefinedBehaviorSanitizer on Linux.
- **Layout.** C follows the layout of the file it is in.
- **Each file compiles wherever the cabal file builds it.** In a file built
  on every OS, code for one OS sits under its preprocessor test. A function
  the Haskell side calls on every OS is defined on every OS and, where the
  OS lacks the feature, answers as its header says, as `nn_build_random`
  does; a function only one OS's Haskell code imports exists only there. A
  file for one OS is listed under that OS's conditional in `nova-nix.cabal`.
  A Windows branch uses the Win32 API and standard C headers, not the POSIX
  headers MinGW also ships.
- **No undefined behaviour.** No null pointer goes to a standard library
  function, even with a length of zero (`memcpy`, `memcmp`, `memset`,
  `qsort`): C99 makes it undefined, glibc's `nonnull` attributes let GCC
  optimise on it, and UBSan on Linux reports it where macOS does not. Size
  arithmetic is checked for overflow before it allocates or indexes, signed
  arithmetic never overflows, a shift stays within its type's width, and
  memory read as another type is aligned for it.
- **Invariants abort, expected failures return.** A broken invariant is a
  defect and aborts through `NN_ASSERT`, which holds in every build;
  `cbits/nn_assert.h` says which invariants assert and which answer `NULL`
  for the Haskell side to report. A failure the process cannot safely
  continue past, such as an allocation the evaluator cannot start without or
  a thread that cannot stop impersonating a client, also aborts, with a
  comment saying why. Any other failure, an allocation or a system call
  among them, is a return value the caller checks, with `errno` or
  `GetLastError()` read before anything can change it.
- **Release what you acquire.** Every allocation and handle is released on
  every path, failure paths included, and a function that hands one to its
  caller says who releases it.
- **Names.** A function in `cbits/` that Haskell imports takes the `nn_`
  prefix, and a function only its own file uses is `static`.
- **The foreign import matches the C.** `unsafe` only for a call that
  returns promptly and never blocks or calls back into Haskell; a call on a
  local file counts as prompt. `safe` for one that may wait on a process, a
  pipe, a socket, a lock or the network. `capi` for a macro, a variadic
  function, or a function whose types differ between platforms; `ccall`
  otherwise. Each argument and result has the Haskell type of its C type:
  `Foreign.C.Types` for C's own types (`CInt`, `CSize`, `CULong`),
  `Data.Word` and `Data.Int` for `<stdint.h>` types, and `Ptr` for pointers.
- **Pointers into a `ByteString`.** A pointer from `unsafeUseAsCString` or
  `unsafeUseAsCStringLen` goes only to a C function that neither writes
  through it nor keeps it after the call.
- **Global state only at a deliberate boundary.** The evaluator's session
  state is global and used by one thread at a time, and the Windows service
  keeps what the Service Control Manager's callbacks need, since a process
  runs one service. Any other mutable global has a comment saying why it is
  one.

## Matching upstream Nix

Upstream Nix is the specification for everything a user can observe: values,
store paths, output and error messages.
[nova-nix and upstream Nix](docs/concepts/upstream-differences.md) describes
what nova-nix is held to and where it differs.

- Where upstream releases disagree, follow the newest release the
  [Parity workflow](.github/workflows/parity.yml) pins.
- Check upstream's behaviour by running that release or reading its source at
  that tag.
- A fix for a difference adds a case to the matching script or case file in
  `.github/parity/`, which the Parity workflow runs against upstream. Each
  script's header says what it needs. For example, with upstream's
  `nix-instantiate` on `PATH`:

  ```console
  $ NOVA_NIX_BIN=$(cabal list-bin exe:nova-nix) .github/parity/eval-cases.sh
  ```
- `flake-cases.sh` there can also compare with recorded answers, on a machine
  that has no upstream Nix. A run of the
  [Flake answers workflow](.github/workflows/flake-answers.yml) records those of
  each pinned release as artifacts:

  ```console
  $ NOVA_NIX_BIN=$(cabal list-bin exe:nova-nix) .github/parity/flake-cases.sh --answers flake-answers-2.36.1.txt lookup
  ```

## Generated files

The test suite fails if either of these is out of date. Edit the source,
then regenerate:

- `docs/cli.json`, from `cli/Nix/Cli/Reference.hs`:
  `cabal run --enable-tests -v0 nova-nix-test -- --write-cli-json`
- `src/Nix/Logger/CharacterWidth.hs`, from
  `test/data/widecharwidth/widechar_width.h`:
  `cabal run --enable-tests -v0 nova-nix-test -- --write-character-widths`

## Documentation

- Docs describe `main` as it is and link to the reference rather than
  repeat it. They carry no history, issue numbers or line numbers.
- Pages under `docs/` follow the [Diataxis](https://diataxis.fr/)
  framework and are grouped by kind: `get-started/` for a first success,
  `guides/` for one task, `reference/` for facts, and `concepts/` and
  `architecture/` for how things work.
- CI runs the `console` blocks of the pages under `docs/get-started/` with
  the [docs-page action](.github/actions/docs-page/action.yml), so the output
  shown under a command must match exactly. The Windows page uses `> `
  prompts for Windows PowerShell, and the others `$ ` prompts for bash.
- Links within the repository are relative. The README is also rendered on
  Hackage, so its links are absolute GitHub URLs.

## AI-assisted contributions

AI-assisted contributions are welcome. You are responsible for everything
you submit, however it was produced.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE). If you add material copied from another
project, list it in [NOTICE](NOTICE) with its source and license.
