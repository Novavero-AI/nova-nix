#!/usr/bin/env bash
# Install nova-nix's executables and copy to a directory the ones a release
# ships on this runner's OS.
#
# cabal install packs the package and copies every executable it has,
# whatever targets it names, so the ones that ship are copied by name:
# nova-nix, and on Linux and macOS the sandbox's helper, which nova-nix finds
# beside itself.  On Windows nova-nix runs no build through the helper.
#
# The install directory is relative, so the path cabal receives is the same
# on every runner and Git Bash on Windows has no POSIX path to translate.
#
# Usage: .github/executables/stage.sh DEST
#   DEST   the directory the executables are copied to, made if missing
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
dest=$1

installed=$(mktemp -d ./installed.XXXXXX)
trap 'rm -rf "$installed"' EXIT

cabal install exe:nova-nix exe:nova-nix-sandbox --install-method=copy --installdir="$installed" --overwrite-policy=always
mkdir -p "$dest"
case "${RUNNER_OS:-}" in
  Windows) cp "$installed/nova-nix.exe" "$dest/" ;;
  *) cp "$installed/nova-nix" "$installed/nova-nix-sandbox" "$dest/" ;;
esac
