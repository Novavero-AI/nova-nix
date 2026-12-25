# Get started on macOS

nova-nix runs natively on macOS, on Apple silicon. Its store paths are
upstream Nix's, so it downloads what cache.nixos.org holds, checked against
the cache's signature, rather than building it on your machine. Nothing here
needs another Nix installation, a compiler or git.

## What you need

- macOS 26 or newer on Apple silicon.
- Your password. The installer uses `sudo` to create the store volume and asks
  for it.
- No other Nix installation. Where upstream Nix manages `/nix/store`, nova-nix
  needs a store of its own, which this page does not set up.

## Install

In Terminal, as yourself:

```console
$ curl --proto '=https' --tlsv1.2 -fsSL https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1/install.sh | sh
```

The installer checks the release against its published checksums, puts
nova-nix in `~/.nova-nix`, creates the store at `/nix` and adds nova-nix to
`PATH` in your shell's startup files, including `~/.zshenv`. The store is a
case-sensitive APFS volume of its own, named `nova-nix Store`, that is not
encrypted even when FileVault is on. Open a new terminal, so your shell reads
the changed startup files, and check that nova-nix runs:

```console
$ nova-nix eval --expr '1 + 2'
3
```

## Build a package

```console
$ nova-nix build -I nixpkgs=https://github.com/NixOS/nixpkgs/archive/6f06d204d8f2d8761d9da78778745974a3216381.tar.gz '<nixpkgs>' -A hello
$ ./result/bin/hello
Hello, world!
```

A new install has no channels, so `-I nixpkgs=...` says where `<nixpkgs>` is:
one revision of nixpkgs, which nova-nix downloads and unpacks into the store.
`-A hello` picks GNU Hello from it. cache.nixos.org holds Hello for that
revision, so nova-nix downloads Hello rather than building it, and links the
output from `./result` in the current folder. Downloading and unpacking
nixpkgs takes a while.

## Keep a program on your PATH

A profile holds the programs you add to it, and its `bin` folder,
`~/.nix-profile/bin`, is on your `PATH` ahead of nova-nix's own:

```console
$ nova-nix profile add ./result
$ hello
Hello, world!
```

Each change to a profile makes a new generation, so a change can be undone:

```console
$ nova-nix profile remove hello
$ nova-nix profile history
$ nova-nix profile rollback
$ hello
Hello, world!
```

`rollback` returns to the generation before the current one, here the one
that held hello. `nova-nix profile rollback --to N` returns to generation `N`,
as `history` numbers them.

## Uninstall

Run the installer with `--uninstall` and `--remove-store`. That removes
nova-nix, the lines the installer added to your startup files, the store and
your profiles. It may ask for your password again, to
delete the `nova-nix Store` volume, and macOS then removes the empty `/nix` at
its next restart:

```console
$ curl --proto '=https' --tlsv1.2 -fsSL https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1/install.sh | sh -s -- --uninstall --remove-store
```

Leave out `--remove-store` to keep the store, so a later install finds
everything you built or downloaded.

The `result` link the build left in the current folder leads into the store
that is gone. `rm result` removes the link alone:

```console
$ rm result
```

## Where to go next

- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  command and flag.
- [The store](../reference/store.md): where it is and how to set it up.
- [Pin a package set in a project](../guides/use-in-a-project.md),
  [manage a profile](../guides/profiles.md),
  [use binary caches](../guides/binary-caches.md),
  [clean up the store](../guides/clean-up-store.md) and
  [upgrade nova-nix](../guides/upgrade.md): guides to one task each.
- [Configuration](../reference/configuration.md): where `nix.conf` is and how
  nova-nix reads it.
- [nova-nix and upstream Nix](../concepts/upstream-differences.md): what
  nova-nix matches and where it differs.
- [install-nova-nix](https://github.com/Novavero-AI/install-nova-nix#readme):
  installing for every user of a machine, other versions, and GitHub Actions.
