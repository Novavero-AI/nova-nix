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
then run the checks CI runs before you push:

```console
$ cabal build --enable-tests --ghc-options="-Werror"
$ cabal test
$ git ls-files '*.hs' | xargs ormolu --mode check
$ hlint src cli app test
```

CI uses ormolu 0.9.0.0 and hlint 3.10, and fails on hlint warnings but not
on suggestions.

- Keep each pull request to one change.
- Comments say what the code does and why. A reference to another
  project's source, which goes stale as that project changes, belongs in
  the commit message or pull request, not in a comment.
- CI builds and tests on Linux, macOS and Windows. Draft pull requests do
  not run CI; mark yours ready for review to run it.
- Document every exported name with Haddock. CI fails on a missing one and
  on a reference that does not name exactly one identifier.
- C code in `cbits/` and `sandbox/` must compile with
  `gcc -std=c99 -Wall -Wextra -pedantic -Werror`. CI also runs the tests
  under ASan and UBSan.
- Give a new dependency PVP bounds, lower and upper.
- Document a new command, flag or `nix.conf` setting in
  `cli/Nix/Cli/Reference.hs`, which `--help` prints.
- Keep files ASCII. CI checks `.hs`, `.c`, `.h`, `.nix`, `.sh`, `.cabal`,
  `.md`, `.ps1` and `.rc` files.
- CI checks workflow files with actionlint.
- For a user-visible change, add a file to `changelog.d/` with one bullet: a
  bold summary sentence, then the reason. A library API change adds a second
  bullet that starts with `**Library API:**`.
- CI also tests [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) at the
  commit `.github/nova-pkgs.json` pins. If your change needs a change in
  nova-pkgs, that lands in nova-pkgs first, and the pin then moves to a
  nova-pkgs commit whose Seed ladder run passed.
- Pull requests are rebase-merged, so each commit lands on `main` as written.
  Write commit subjects as `Area: summary`, with an area such as `Eval`,
  `Store` or `CI`.

## Matching upstream Nix

Upstream Nix is the specification for everything a user can observe: values,
store paths, output and error messages.
[nova-nix and upstream Nix](docs/concepts/upstream-differences.md) describes
what nova-nix is held to and where it differs.

- Where upstream releases disagree, follow the newest release the
  [Parity workflow](.github/workflows/parity.yml) pins.
- Check upstream's behavior by running that release or reading its source at
  that tag.
- A fix for a difference adds a case to the matching script or case file in
  `.github/parity/`, which the Parity workflow runs against upstream. Each
  script's header says what it needs. For example, with upstream's
  `nix-instantiate` on `PATH`:

  ```console
  $ NOVA_NIX_BIN=$(cabal list-bin exe:nova-nix) .github/parity/eval-cases.sh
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
