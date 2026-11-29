# Contributing to nova-nix

nova-nix is a project of Novavero AI Inc. Thanks for your interest. Issues
and pull requests are welcome.

## Ground rules

- Keep PRs focused; one change per PR.
- Code must build warning-clean and pass the test suite. CI runs
  `cabal build --enable-tests --ghc-options="-Werror"`, then the test suite
  (`cabal test` locally).
- A draft pull request runs no CI. Marking it ready for review runs all
  of it.
- Match the existing style: ormolu 0.9.0.0 and hlint 3.10, the versions CI
  pins.
- Source is ASCII only: CI rejects any other byte in a tracked `.hs`, `.c`,
  `.h`, `.nix`, `.sh`, `.cabal` or `.md` file.
- C in `cbits/` compiles under `gcc -std=c99 -Wall -Wextra -pedantic
  -Werror`, and CI also runs the test suite with it built under ASan and
  UBSan.
- The README says what nova-nix is and how to use it, and links to what
  owns each detail rather than repeating it: Haddock for the library,
  `nova-nix --help` for the CLI, the parity case lists for what CI checks.
  A copy drifts from its source; a link cannot.
- The CLI's commands, flags and nix.conf settings are documented once, in
  `cli/Nix/Cli/Reference.hs`. `--help` prints that reference, and
  `docs/cli.json` holds it as JSON for the project's site, which renders
  it as the command-line reference. The test suite fails while
  `docs/cli.json` differs from the reference; regenerate it from the
  repository root with
  `cabal run --enable-tests -v0 nova-nix-test -- --write-cli-json`.

## Commit messages

- The subject is `Area: summary`, such as `Eval:`, `Store:`, `Parser:`,
  `Builder:`, `Pkgs:`, `CI:` or `Toolchain:`.
- The body says why, not what. What changed is in the diff; the message is for
  whoever reads `git log` later asking why a line looks the way it does.

## Changelog

User-visible changes get a bullet in a new file under `changelog.d/`, named
after the change (`changelog.d/fetchgit-pinned-rev.md`): a bold lead sentence,
then the why (the upstream behavior matched, the hazard closed, the reason the
obvious approach does not work) in full sentences.

The bold lead is what someone scanning a release reads. Everything after it is
for whoever needs the reasoning, and it is worth the space. Match the entries
already in `CHANGELOG.md`; they are the specification. A change to the
library API gets a second bullet in the same file, led by `**Library API:**`,
naming what a library user has to change.

One file per entry rather than one shared section, because every branch
appending to the same section collides there and nowhere else. Two branches
adding entries touch two different files, so they cannot conflict.

`CHANGELOG.md` stays the record of what shipped. At release,
`scripts/assemble-changelog.sh` prints the fragments in the order they were
added, they go under the new version heading, and the fragments are deleted,
so nothing is written twice.

## Writing docs

Reference is generated and never restated in prose: Haddock for the
library, `cli/Nix/Cli/Reference.hs` for the command line. The pages under
`docs/architecture/` explain how nova-nix works and why, for an engineer
new to the code: few pages, each short, linking down into the reference
with the term itself as the link text. A module tour, a file list, a test
list or a flag table in prose does not belong there.

- Open with what the thing is and why it exists, in two or three plain
  sentences. Never describe the page itself.
- Where there is structure to show, follow with one diagram of the parts
  and how work flows through them, right after the paragraph that needs
  it, with a one-line caption that states its point.
- Then a section per part: what it does, the one or two decisions that
  shape it, and why, with the alternative it beat. Stop when the reader
  understands; no summary.
- Name the standard term first and gloss it in plain words where it first
  appears. Name upstream Nix where matching it explains a choice, once.
- Short, active, present-tense sentences, one idea each. Prose by
  default, bullets only for a real list. Say a fact once and link to the
  page that owns it.
- No history ("first", "used to", "now"), no issue or pull request
  numbers, no run ids, commit hashes or line numbers, no hedging and no
  superlatives.
- A link earns its place: the module a reader would open next, or the
  page that owns a fact. API details link to the API reference on
  novavero.ai and command details to its command-line reference.
- A diagram is an SVG beside its page with its own dark background
  (`#0d1117` canvas, `#151b23` boxes, `#3d444d` lines, `#f0f6fc` labels,
  `#9198a1` secondary text, `#7ea8f8` accent), at most about 640 wide,
  with labels of at least 15px, and plain shapes and text only: no
  scripts, links or embedded objects.
- Every claim is checked against the code on main; a fact that cannot be
  checked does not go in.

## Licensing of contributions

nova-nix is licensed under Apache-2.0. Per Section 5 of the license, any
contribution intentionally submitted for inclusion in this project is licensed
under Apache-2.0, without additional terms or conditions. You keep the
copyright to your work. Submit only work you have the right to license.

This is the standard inbound=outbound arrangement: you contribute under the
same terms you received the project under, nothing more.

Tooling does not change this. AI-assisted work is fine here, and noting it in
a commit is optional; you are responsible for what you submit either way.
Code is judged on review, and how it was written is not evidence in either
direction.
