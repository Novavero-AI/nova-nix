# nova-nix

[![CI](https://github.com/Novavero-AI/nova-nix/actions/workflows/ci.yml/badge.svg?branch=main&event=push)](https://github.com/Novavero-AI/nova-nix/actions/workflows/ci.yml)
[![Hackage](https://img.shields.io/hackage/v/nova-nix.svg)](https://hackage.haskell.org/package/nova-nix)
[![License](https://img.shields.io/badge/license-Apache--2.0-blue)](https://github.com/Novavero-AI/nova-nix/blob/main/LICENSE)

nova-nix is an implementation of [Nix](https://nixos.org) for Windows, macOS
and Linux. It evaluates Nix expressions, builds derivations into a Nix store
and downloads from binary caches. Its commands are its own: `nova-nix eval`,
`nova-nix instantiate` and `nova-nix build` take the place of
`nix-instantiate --eval`, `nix-instantiate` and `nix-build`, and
`nova-nix profile` that of `nix profile`.

- **Native on Windows.** No WSL and no other Nix. It builds
  [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs), a Windows package set
  whose toolchain is built from source, from a 1,623-byte seed, and downloads
  it from cache.novavero.ai.
- **Upstream's derivations.** On the nixpkgs trees
  [the scoreboard](https://github.com/Novavero-AI/nova-nix/actions/workflows/scoreboard.yml)
  walks, every package `nix-env -qa` lists for x86_64-linux that upstream Nix
  evaluates gets the same derivation path from nova-nix, and CI checks chosen
  aarch64-darwin packages the same way. So on Linux and macOS it downloads
  what cache.nixos.org has built.
- **Recipes and settings from one command.** On Windows, `init` writes the
  `default.nix` of a Rust or CMake project, and `pc` sets up your programs
  and Windows settings from one file and gives the old settings back.
- **Checks you can run.** `build --check` rebuilds a package and compares it
  with the store's copy, and `trust` lists the fixed-output derivations a
  closure's build rests on, and which of them run as builders or hold prebuilt
  code.
- **Caches of your own.** `push` uploads a closure to a
  [nova-cache](https://github.com/Novavero-AI/nova-cache/blob/main/README.md)
  server, or writes it to a directory as a signed binary cache.

## Install

Windows, in PowerShell, with Developer Mode on (Settings, For developers) or as
administrator:

```powershell
irm https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1/install.ps1 | iex
```

macOS and Linux:

```sh
curl --proto '=https' --tlsv1.2 -fsSL https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1/install.sh | sh
```

Then, in a new terminal, build GNU Hello. On Windows:

```console
> nova-nix build '<nova-pkgs>' -A hello
> .\result\bin\hello.exe
Hello, world!
```

Get started on [Windows](https://github.com/Novavero-AI/nova-nix/blob/main/docs/get-started/windows.md),
[macOS](https://github.com/Novavero-AI/nova-nix/blob/main/docs/get-started/macos.md) or
[Linux](https://github.com/Novavero-AI/nova-nix/blob/main/docs/get-started/linux.md) walks through
installing, a first build, profiles and uninstalling.

## Documentation

The documentation is at [novavero.ai/docs](https://novavero.ai/docs/), in four
parts:

- **Get started:** a first build on each operating system.
- **Guides:** how to do one task with nova-nix.
- **Concepts:** how nova-nix works, how it differs from upstream Nix, and
  what its builds rest on.
- **Reference:** every command, flag and setting, the store, configuration,
  and the Haskell library on [Hackage](https://hackage.haskell.org/package/nova-nix).

[CHANGELOG.md](https://github.com/Novavero-AI/nova-nix/blob/main/CHANGELOG.md)
says what each release changed.

## Status

nova-nix is experimental. Commands take a flake, as in
`nova-nix build '.#hello'`, and `builtins.getFlake` evaluates one; of the `flake`
commands only `flake check`, `flake lock`, `flake metadata`, `flake show` and
`flake update` are implemented, and `nix-shell` is not. Builds are sandboxed by
default on Linux,
and on Windows where nova-nix's service runs them, which an
[install for every user](https://github.com/Novavero-AI/install-nova-nix/blob/main/docs/guides/multi-user.md#on-windows)
sets up. A build on Windows without the service runs as you, with no sandbox,
and on macOS a build is sandboxed only with `sandbox = true`.
[nova-nix and upstream Nix](https://github.com/Novavero-AI/nova-nix/blob/main/docs/concepts/upstream-differences.md)
lists what else is not implemented.

## Building from source

You need this only to work on nova-nix itself, not to use a release. It needs
GHC and cabal-install, and on Linux zlib's development files (`zlib1g-dev` on
Debian and Ubuntu); `tested-with` in `nova-nix.cabal` names the GHC version CI
uses.

```bash
git clone https://github.com/Novavero-AI/nova-nix.git
cd nova-nix
cabal update
cabal build
cabal test
```

## Contributing

See [CONTRIBUTING.md](https://github.com/Novavero-AI/nova-nix/blob/main/CONTRIBUTING.md).
Planned work is on the [Nova roadmap](https://github.com/orgs/Novavero-AI/projects/1).
Report security issues privately through
[GitHub's vulnerability reporting](https://github.com/Novavero-AI/nova-nix/security/advisories/new),
not in a public issue.

## License

Apache-2.0. See [LICENSE](https://github.com/Novavero-AI/nova-nix/blob/main/LICENSE)
and [NOTICE](https://github.com/Novavero-AI/nova-nix/blob/main/NOTICE).
