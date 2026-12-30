# Build a project with a flake

A flake names what a project is built from in `flake.nix`, and nova-nix writes
the exact versions to `flake.lock` beside it. Whoever builds the project then
builds the same thing, with no hash to write by hand. This page builds a
project from a flake, moves it to newer versions, and starts one from a
template.

## What you need

- nova-nix, installed as a Get started page describes:
  [Windows](../get-started/windows.md), [Linux](../get-started/linux.md) or
  [macOS](../get-started/macos.md).
- [Git](https://git-scm.com).
- The experimental feature `flakes`, turned on in `nix.conf`:

  ```text
  extra-experimental-features = flakes
  ```

  The file is `~/.config/nix/nix.conf`, or `%APPDATA%\nix\nix.conf` on Windows.
  Make it if it is not there, on Windows as UTF-8.
  [Configuration](../reference/configuration.md) says where else it is read.

## Write flake.nix

Make a folder for the project and run `git init` in it. On Windows, save this
there as `flake.nix`:

```nix
{
  description = "GNU Hello, built with a flake";
  inputs.nova-pkgs = {
    url = "github:Novavero-AI/nova-pkgs/nova-pkgs-unstable";
    flake = false;
  };
  outputs =
    { self, nova-pkgs }:
    {
      packages.x86_64-windows.default = (import nova-pkgs { }).hello;
    };
}
```

On Linux, save this. On a Mac, write `aarch64-darwin` in both places where it
has `x86_64-linux`:

```nix
{
  description = "GNU Hello, built with a flake";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  outputs =
    { self, nixpkgs }:
    {
      packages.x86_64-linux.default = nixpkgs.legacyPackages.x86_64-linux.hello;
    };
}
```

`inputs` are what the project is built from. `outputs` is a function of them,
and `packages.SYSTEM.default` is the package that `.#default` names. nova-pkgs
is not a flake, and `flake = false` says so.

Tell Git about the file. In a Git repository a flake is made of the files that
Git knows, so a file you have not added is not there for the build:

```sh
git add flake.nix
```

## Build

```sh
nova-nix build '.#default'
./result/bin/hello
```

On Windows, run `.\result\bin\hello.exe`. The first build looks up which commit
each input is at, writes it to `flake.lock`, and makes that file known to Git.
Commit both files:

```sh
git add flake.nix flake.lock
git commit -m "Build GNU Hello with a flake"
```

From then on every build takes the inputs from the lock file.

nova-nix warns that the Git tree is dirty while a file has changes you have not
committed. The build takes the files as they are.

## See what is in a flake

```sh
nova-nix flake show
nova-nix flake metadata
nova-nix flake check
```

`flake show` lists what the flake offers, `flake metadata` the versions of its
inputs, and `flake check` says whether each output is what its name promises,
and builds its `checks`. Each takes another flake too, such as
`nova-nix flake metadata github:NixOS/patchelf`.

## Move to newer versions

```sh
nova-nix flake update
```

It looks up every input again, writes the new versions to `flake.lock` and says
what changed. `nova-nix flake update nixpkgs` does so for the input `nixpkgs`
alone. On Windows, the input above is `nova-pkgs`.

Build, and commit the new `flake.lock` when the build works.
`git restore flake.lock` brings back the one you committed last.

## Start from a template

A flake can offer templates, which are files to start a project with. In an
empty folder:

```sh
nova-nix flake init --template 'github:NixOS/templates#trivial'
```

`nova-nix flake new --template 'github:NixOS/templates#trivial' hello` makes the
folder as well. Files that are there already stay as they are. Most templates
are written for Linux and macOS.

## Someone else's flake

Look at the `inputs` in its `flake.nix` first. Evaluating a flake reads the
flake and its inputs, and an input can be a folder on your machine. A build runs
the flake's programs, and evaluation can start a build unless you give
`--no-allow-import-from-derivation`.

Builds are sandboxed by default on Linux, and nova-nix warns where the system
cannot make a sandbox. On macOS they are sandboxed only with `sandbox = true`,
and on Windows only after an
[install for every user](https://github.com/Novavero-AI/install-nova-nix/blob/main/docs/guides/multi-user.md#on-windows).
Without a sandbox, a build that runs as you can do whatever you can.

A flake can also ask for settings, such as a cache of its own. nova-nix asks
you about each one, and
[Settings a flake asks for](../reference/configuration.md#settings-a-flake-asks-for)
says what a yes allows.

## Where to go next

- [Manage a profile](profiles.md): add a flake's package to your `PATH`, and
  upgrade it.
- [Pin a package set in a project](use-in-a-project.md): the same without
  flakes.
- [nova-nix and upstream Nix](../concepts/upstream-differences.md): where nova-nix
  differs, for flakes too.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command and flag.
