# Use binary caches

nova-nix downloads a path from a binary cache when a cache holds it and a
trusted key signed it, and builds the path otherwise. This page names the
default cache, adds a cache or replaces the defaults, builds with no cache,
makes a signing key, pushes a closure to a cache, and substitutes from a
directory.

## What you need

- nova-nix, installed as a Get started page describes:
  [Windows](../get-started/windows.md), [Linux](../get-started/linux.md) or
  [macOS](../get-started/macos.md).
- To push to a directory, a signing key. [Make a signing key](#make-a-signing-key)
  makes one.

## The default cache

| | Cache | Key |
| --- | --- | --- |
| Windows | `https://cache.novavero.ai` | `cache.novavero.ai-1:9gQ7tLWMM+2tdC9H5sKMJltDIPfD7X2GWlZe8Aa8hHQ=` |
| Linux and macOS | `https://cache.nixos.org/` | `cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=` |

cache.novavero.ai holds the Windows packages that
[nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) publishes from its CI. On
Windows no other cache is listed.

A path is accepted when a trusted key signed it, or when its content address
makes its path. A cache that cannot be opened is passed over with a warning,
and the build goes on locally.

## Add a cache

A cache needs two settings: its URL and its public key, a name and a colon and
base64. In your user `nix.conf` (`~/.config/nix/nix.conf`, or
`%APPDATA%\nix\nix.conf` on Windows), `extra-` adds to the defaults:

```text
extra-substituters = https://cache.example.org
extra-trusted-public-keys = cache.example.org-1:BASE64
```

`BASE64` stands for the rest of the cache's public key. On Windows, save the
file as UTF-8 without a byte-order mark.
[Configuration](../reference/configuration.md) says where else `nix.conf` is
read.

For one command, `--substituter URL` and `--trusted-key KEY` add a cache and a
key on top of what is configured:

```sh
nova-nix build --substituter https://cache.example.org --trusted-key cache.example.org-1:BASE64 .
```

Both flags go to `build` and the other commands that evaluate. `NIX_CONFIG` in
the environment takes the same lines as `nix.conf` and applies over the files.

A cache that fails a query after it opened is reported, and the caches after it
are asked; the failure stops the build when no cache comes after it. A download
that fails goes to the caches after it, and stops the build when none of them
delivers the path. With `--fallback`, or `fallback = true` in `nix.conf`,
nova-nix builds from source instead.

## Replace the defaults

A plain `substituters` or `trusted-public-keys` setting replaces the default,
where `extra-` adds to it. This `nix.conf` asks one cache and trusts one key:

```text
substituters = https://cache.example.org
trusted-public-keys = cache.example.org-1:BASE64
```

## Build with no cache

An empty `substituters` asks no cache, so every path is built:

```text
substituters =
```

`substitute = false` asks no cache whatever `substituters` holds, and goes
further: `eval` without `--read-write-mode` then builds an output an import
needs, where under an empty `substituters` it refuses to substitute it. For
one command, `--no-substitute` turns substitution off:

```sh
nova-nix build --no-substitute .
```

On Windows, a nova-pkgs build with no cache starts from the seed and takes
hours.

## Make a signing key

A key has a name, conventionally the cache's host and a number, as in
`cache.example.org-1`. On Linux and macOS:

```sh
nova-nix key generate-secret --key-name cache.example.org-1 > cache-secret-key
nova-nix key convert-secret-to-public < cache-secret-key
```

The first command writes the secret key to `cache-secret-key`. Keep the file
private, and out of any repository. The second prints the public key, which is
what machines that substitute from the cache trust.

On Windows, let `cmd` redirect the files, which keeps the key's bytes as
nova-nix prints them. Windows PowerShell 5.1's `>` writes UTF-16:

```powershell
cmd /c "nova-nix key generate-secret --key-name cache.example.org-1 > cache-secret-key"
cmd /c "nova-nix key convert-secret-to-public < cache-secret-key"
```

A key from upstream Nix's `nix key generate-secret` works as well.

## Push to a nova-cache server

A [nova-cache](https://github.com/Novavero-AI/nova-cache/blob/main/README.md)
server signs what it receives, with its own key, and takes pushes that carry
its API key. [Run a
binary cache](https://github.com/Novavero-AI/nova-cache/blob/main/docs/guides/run-a-cache.md)
starts one and makes the API key. `build` prints the output's path, and `push`
uploads its closure:

```sh
out=$(nova-nix build . --no-out-link)
nova-nix push --cache https://cache.example.org --key-file cache-api-key "$out"
```

In PowerShell:

```powershell
$out = nova-nix build . --no-out-link
nova-nix push --cache https://cache.example.org --key-file cache-api-key $out
```

`--key-file` names the file holding the API key. A path is a store path in full
or as its base name. `--all` in place of the paths pushes every valid path
except derivations, and `--compression zstd` compresses the NARs. `push` skips
what the cache holds, reads a narinfo back to check that the server signed it,
and ends by printing how many paths it pushed and how many the cache already
held.

A narinfo `push` sends carries the signatures the store holds of its path, as
the narinfo upstream's `nix copy` writes does, and the server adds its own
signature after them. [The command-line reference](https://novavero.ai/docs/nova-nix/cli)
says what else a narinfo carries and which signatures `push` leaves out.

## Push to a directory

A `file://` URL in place of the server's makes `push` write a directory as a
signed binary cache. The secret key from
[Make a signing key](#make-a-signing-key) takes the place of the API key:

```sh
out=$(nova-nix build . --no-out-link)
nova-nix push --cache file:///srv/cache --secret-key-file cache-secret-key "$out"
```

On Windows, a drive path takes a slash before the drive:

```powershell
$out = nova-nix build . --no-out-link
nova-nix push --cache file:///D:/cache --secret-key-file cache-secret-key $out
```

The URL names an absolute directory, which `push` creates when it is missing.
The directory gets a `nix-cache-info` file, a narinfo for each path, signed
with the secret key, and the NARs under `nar/`. The key's signature joins the
signatures the store holds of the path, and the narinfo carries the path's
content address too, as the narinfo upstream's `nix copy` writes does. nova-nix
and upstream Nix substitute from the directory through its `file://` URL, and
any static web server or file share can serve it. `push` refuses
`--secret-key-file` with a server URL and `--key-file` with a `file://` URL.

## Substitute from a directory

A machine that substitutes from the directory lists its URL and trusts the
public key of the secret key that signed it. For one build:

```sh
nova-nix build --substituter file:///srv/cache --trusted-key cache.example.org-1:BASE64 .
```

Or in `nix.conf`, for every build:

```text
extra-substituters = file:///srv/cache
extra-trusted-public-keys = cache.example.org-1:BASE64
```

`BASE64` stands for the rest of the public key that `key convert-secret-to-public`
printed. On Windows the URL is `file:///D:/cache` for the directory `D:\cache`.

Without the key, nova-nix warns `ignoring substitute for 'PATH' from 'URL', as
it's not signed by any of the keys in 'trusted-public-keys'` and builds the
path itself. With it, nova-nix says `copying path 'PATH' from 'URL'...` as it
copies each path the directory holds, and a derivation whose outputs came from
it shows as `[subst]` in the build's progress.

## Where to go next

- [Run a binary cache](https://github.com/Novavero-AI/nova-cache/blob/main/docs/guides/run-a-cache.md):
  the server that `push --cache https://...` uploads to.
- [Configuration](../reference/configuration.md): where `nix.conf` is read.
- [The command-line reference](https://novavero.ai/docs/nova-nix/cli): every
  flag of `push`, `key` and the build commands, and every setting.
