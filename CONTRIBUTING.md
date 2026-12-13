# Contributing to nova-nix

nova-nix is a project of Novavero AI Inc. Issues and pull requests are
welcome.

## Ground rules

- One change per pull request.
- Run `cabal build --enable-tests --ghc-options="-Werror"`, then
  `cabal test`, before you push. CI runs the same build and test suite.
- A draft pull request runs no CI, and its CI passed and Parity checks fail, until it is marked ready for review.
- Format with ormolu 0.9.0.0 and lint with hlint 3.10.
- Source and docs files are ASCII only.
- C in `cbits/` builds with `gcc -std=c99 -Wall -Wextra -pedantic -Werror`,
  and CI runs the tests with it under ASan and UBSan.
- Commands, flags and nix.conf settings are documented in
  `cli/Nix/Cli/Reference.hs`. After changing them, regenerate
  `docs/cli.json` with
  `cabal run --enable-tests -v0 nova-nix-test -- --write-cli-json`.
- `src/Nix/Logger/CharacterWidth.hs` is generated from
  `test/data/widecharwidth/widechar_width.h`, widecharwidth's header as
  Nix keeps it. After replacing the header, regenerate the module with
  `cabal run --enable-tests -v0 nova-nix-test -- --write-character-widths`.

## The locked nova-pkgs

CI tests nova-nix against one revision of the
[nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) package set, the one
`.github/nova-pkgs.json` locks: `rev`, the commit, and `hash`, the SRI hash
nova-nix's `fetchTarball` gives the unpacked tree of the archive GitHub
serves for it. `.github/nova-pkgs/fetch.sh` fetches that tree with the
nova-nix under test. The Build and ASan/UBSan jobs run the set's
`tests/run.sh` on it, Parity runs its `tests/parity.sh` on the row of Nix
2.36.0, and Stage0 and E2E (Windows) run its Windows scripts.

To move the lock, choose a nova-pkgs main commit whose Seed ladder run on
main passed, never the head of a pull request, since a rebase merge gives
that commit another hash. Set `rev`, put an empty string in `hash`, and run

```console
> bash .github/nova-pkgs/fetch.sh nova-nix "$(mktemp -d)" "$(mktemp -d)/pkgs"
```

whose error names the tree's hash as the one it got. Put that in `hash`.

A fix that belongs to the package set lands in nova-pkgs first, and then the
lock moves to it. So does a change to what a script's header states of its
arguments or environment, with the matching change to the workflows.

## Commit messages

The subject is `Area: summary`, such as `Eval:`, `Store:` or `CI:`. The body
says why.

## Changelog

A user-visible change gets a file in `changelog.d/`, named after it, with one
bullet: a bold lead sentence, then why. A library API change adds a second
bullet led by `**Library API:**`.

## Docs

Docs say what is true on main, link to the reference instead of repeating
it, and carry no history, issue numbers or line numbers.

A page under `docs/` is one kind, and its folder says which:
`get-started/` takes a newcomer from nothing to a first success, `guides/`
gives the steps for one task, `reference/` states facts, and `concepts/` and
`architecture/` explain how the parts work and why.

CI runs the `console` blocks of each page under `docs/get-started/` on its
operating system, in order and in one shell, with the docs-page action in
`.github/actions/docs-page`. A command starts with `> ` on a Windows page,
which runs in Windows PowerShell, and with `$ ` on a macOS or Linux page,
which runs in bash. The lines under a command are what it must print,
exactly; a command whose output varies shows none. A code block whose fence
names a file, as in `` ```c file="src/hello.c" ``, is saved to that path when
the session reaches it.

A link to a page or file in this repository is relative. A link to another
repository, and every link in the README, is its GitHub URL on main. A page
that exists only on novavero.ai, such as the command-line reference, is
linked by its site URL.

## License

Contributions are licensed under Apache-2.0, as the project is (Section 5 of
the license). You keep the copyright to your work. AI-assisted work is
welcome; you are responsible for what you submit.
