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

## License

Contributions are licensed under Apache-2.0, as the project is (Section 5 of
the license). You keep the copyright to your work. AI-assisted work is
welcome; you are responsible for what you submit.
