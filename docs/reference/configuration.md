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

[The command-line reference](https://novavero.ai/docs/nova-nix/cli) lists
each setting that chooses caches and keys, its default, and the flag that adds
to it for one command. [Realisation](../architecture/store-and-builds.md#realisation)
says what happens when a cache fails.

On Windows, write nix.conf as UTF-8 without a byte-order mark: after one,
nova-nix ignores the first setting, or refuses the file when its first line is
a comment. Windows PowerShell 5.1's `>` writes UTF-16, which nova-nix refuses
as a syntax error.
