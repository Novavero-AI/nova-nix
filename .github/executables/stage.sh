#!/usr/bin/env bash
# Lay out the tree nova-nix runs from, in a directory: bin/ holds the
# executables a release ships on this runner's OS, and share/nova-nix/ the
# data files they read, which is the layout resolveDataDir looks for.  CI's
# executable artifact and Stage0's are this tree, Parity runs nova-nix from
# it, and a release archive is this tree with the license files, the README
# and the third-party notices (third-party-notices.sh) beside it and, on
# Linux, the sandbox's programs in libexec/ (linux-programs.sh).
#
# cabal install packs the package and copies every executable it has,
# whatever targets it names, so the ones that ship are copied by name:
# nova-nix and the sandbox's helper, which nova-nix finds beside itself and
# which a Windows service runs every build through.
#
# Where the OS is not Windows, etc/profile.d/ holds the scripts that a shell's
# startup file reads to set PATH, from data/profile.d/.
#
# share/nova-nix/ holds the files nova-nix.cabal lists as data-files, from
# data/: <nix/fetchurl.nix>, which the package set's sources are fetched
# through, and the get-env.sh with its license that develop and print-dev-env
# capture a build environment with.
#
# The install directory is relative, so the path cabal receives is the same
# on every runner and Git Bash on Windows has no POSIX path to translate.
#
# Usage: .github/executables/stage.sh DEST
#   DEST   the directory the tree is laid out in, made if missing
# Run from the repository root, where data/ is.
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
dest=$1
bin=$dest/bin
share=$dest/share/nova-nix

installed=$(mktemp -d ./installed.XXXXXX)
trap 'rm -rf "$installed"' EXIT

cabal install exe:nova-nix exe:nova-nix-sandbox --install-method=copy --installdir="$installed" --overwrite-policy=always
mkdir -p "$bin" "$share/nix" "$share/develop"
case "${RUNNER_OS:-}" in
  Windows) cp "$installed/nova-nix.exe" "$installed/nova-nix-sandbox.exe" "$bin/" ;;
  *)
    cp "$installed/nova-nix" "$installed/nova-nix-sandbox" "$bin/"
    mkdir -p "$dest/etc/profile.d"
    cp data/profile.d/nova-nix*.sh data/profile.d/nova-nix*.fish "$dest/etc/profile.d/"
    ;;
esac
cp data/nix/fetchurl.nix "$share/nix/"
cp data/develop/get-env.sh data/develop/COPYING "$share/develop/"
