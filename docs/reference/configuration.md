# Configuration

nova-nix reads `nix.conf` from a system file, user files and the
`NIX_CONFIG` environment variable, as upstream Nix does. On Windows the files
are `%ProgramData%\nix\nix.conf` and `%APPDATA%\nix\nix.conf`; on macOS and
Linux they are `/etc/nix/nix.conf`, `/etc/xdg/nix/nix.conf` and
`~/.config/nix/nix.conf`. `nova-nix --help` lists the order they apply in, the
settings it reads and the variables that move these files.

On Linux and macOS nova-nix substitutes from cache.nixos.org, as upstream Nix
does, and on Windows from [cache.novavero.ai](https://cache.novavero.ai), which
holds the Windows packages [nova-pkgs](https://github.com/Novavero-AI/nova-pkgs) publishes from its CI. A `substituters`
setting replaces that default cache, so this line builds everything locally:

```text
substituters =
```

A `trusted-public-keys` setting replaces the default key in the same way, and
`extra-substituters` and `extra-trusted-public-keys` add to the defaults
instead. `NIX_CONFIG` takes the same settings and applies over the files, and
`--substituter URL` and `--trusted-key KEY` add a cache and a key for one
command, on top of what is configured. `substitute = false`, or
`--no-substitute` for one command, asks no cache whatever `substituters`
holds, and `--substitute` turns substitution back on. A cache that cannot be
opened is passed over with a warning and the build goes on locally; one that
opened and then fails a query is reported and the caches after it are asked,
and the failure of the last cache asked, or a download that no cache delivers,
stops the build, unless `fallback` is on.

On Windows, write nix.conf as UTF-8 without a byte-order mark: after one,
nova-nix ignores the first setting, or refuses the file when its first line is
a comment. Windows PowerShell 5.1's `>` writes UTF-16, which nova-nix refuses
as a syntax error.
