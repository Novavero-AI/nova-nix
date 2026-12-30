# Pin a package set in a project

A `default.nix` that fetches its package set by URL and hash builds the same
packages whenever it is built, however far the set has moved since. This page
pins [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) on Windows and
nixpkgs on Linux and macOS, builds the project, and moves the pin to a newer
commit.

## What you need

- nova-nix, installed as a Get started page describes:
  [Windows](../get-started/windows.md), [Linux](../get-started/linux.md) or
  [macOS](../get-started/macos.md).
- A project folder to hold `default.nix`.

## Choose the commit

The pin names one commit of the package set.

On Windows, pin a commit of the `nova-pkgs-unstable` branch of nova-pkgs. The
branch follows `main` to each commit whose toolchain cache.novavero.ai holds,
so a build at one of its commits downloads the toolchain. A commit of `main`
the branch has not reached can name a toolchain the cache does not hold yet,
and building that from the seed takes hours. The cache holds what CI builds for
a store at `C:\nix\store`. In PowerShell, the commit the branch points at:

```powershell
(Invoke-RestMethod https://api.github.com/repos/Novavero-AI/nova-pkgs/commits/nova-pkgs-unstable).sha
```

On Linux and macOS, pin a revision of nixpkgs. nova-nix downloads a package
from cache.nixos.org when the cache holds it and builds the package otherwise.
The cache holds Hello for revision `6f06d204d8f2d8761d9da78778745974a3216381`,
which the Get started pages build from. The revision the `nixpkgs-unstable`
branch points at:

```sh
curl -fsSL -H "Accept: application/vnd.github.sha" https://api.github.com/repos/NixOS/nixpkgs/commits/nixpkgs-unstable
```

## Write default.nix

For a Rust or CMake project on Windows, `nova-nix init` writes this file, with
the commit and the hash in it, as
[Build a Rust program on Windows](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/guides/rust-on-windows.md)
and
[Build a CMake project on Windows](https://github.com/Novavero-AI/nova-pkgs/blob/main/docs/guides/cmake-on-windows.md)
show. For another project, write it by hand.

Save this as `default.nix` in the project folder. On Windows, replace
`<commit>` with the commit:

```nix
let
  pkgs = import (builtins.fetchTarball {
    url = "https://github.com/Novavero-AI/nova-pkgs/archive/<commit>.tar.gz";
    sha256 = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  }) { };
in
pkgs.hello
```

On Linux and macOS, replace `<revision>` with the revision:

```nix
let
  pkgs = import (builtins.fetchTarball {
    url = "https://github.com/NixOS/nixpkgs/archive/<revision>.tar.gz";
    sha256 = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=";
  }) { };
in
pkgs.hello
```

`sha256` holds a placeholder, which the next step replaces. `pkgs.hello` is a
package of the set to build. Write the project's own packages against `pkgs`
the same way.

## Get the hash

A build with the placeholder prints the hash. With the experimental feature
`flakes` on, `nova-nix flake prefetch URL` prints it too. In the project folder:

```sh
nova-nix build .
```

The build stops with `NAR hash mismatch in input`, and the message ends with
`but got 'sha256-...'`. Put that hash in `sha256`, without the quotes. It is
the hash of the unpacked tree, so a checksum of the downloaded archive is a
different value.

## Build

```sh
nova-nix build .
./result/bin/hello
```

On Windows, run `.\result\bin\hello.exe`. The first build downloads the set
and what the cache holds of it. Later builds find both in the store.

## Move the pin

To move to a newer commit:

1. Choose the commit as above.
2. Put the new commit in `url` and the placeholder back in `sha256`.
3. Run `nova-nix build .` and put the hash it prints in `sha256`.
4. Run `nova-nix build .` again.

The placeholder is not optional. A `sha256` the store already holds is
answered from the store without reading the URL, so a new commit under the old
hash builds the old set.

A commit of nova-pkgs can need a newer nova-nix than the one you run. nova-pkgs
checks for a list of builtins by name, and when nova-nix lacks any of them the
set stops with `This version of Nix lacks builtins the Windows package set
calls`, naming each builtin. A feature outside that list is not checked.
[install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#readme)
installs other versions.

## Where to go next

- [Build a project with a flake](flakes.md): nova-nix writes the versions and the
  hashes for you.
- [Manage a profile](profiles.md): keep what you built on your `PATH`.
- [Run a program on a PC without nova-nix](run-without-a-store.md): on Windows,
  make a folder to copy to another PC.
- [Use binary caches](binary-caches.md): the caches a build downloads from, and
  adding your own.
- [Clean up the store](clean-up-store.md): free the space old builds hold.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command and flag.
