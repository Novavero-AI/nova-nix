#!/usr/bin/env bash
# Fetch the package set that .github/nova-pkgs.json locks, and copy it to a
# directory a job can build in.
#
# The fetch is nova-nix's own fetchTarball, so the lock's hash is checked as
# nova-nix computes it, as the NAR hash of the unpacked tree, and the job
# that builds the package set also exercises the fetcher.  A tree that does
# not match the hash stops the job, naming both hashes.  The archive is the
# one GitHub serves for the lock's rev, so the lock holds no URL that could
# name another revision.  nova-nix reads the lock too (builtins.fromJSON), so
# no other tool has to be on the runner.
#
# The tree is copied out of the store because the store holds it read-only,
# and `nova-nix build` links each output from ./result in the directory it
# runs in, which is the package set's root for every script and build the
# jobs run from it.
#
# Usage: .github/nova-pkgs/fetch.sh NOVA_NIX STORE DEST
#   NOVA_NIX   the nova-nix executable
#   STORE      the store directory to fetch into, as --store names it
#   DEST       the directory to copy the package set to, which must not exist
# Run from the repository root: the lock is read from there.
set -euo pipefail

nova_nix=${1:?the nova-nix executable}
store=${2:?the store directory}
dest=${3:?the directory to copy the package set to}

# The ${...} is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
readonly FETCH='let lock = builtins.fromJSON (builtins.readFile ./.github/nova-pkgs.json); in builtins.fetchTarball { url = "https://github.com/Novavero-AI/nova-pkgs/archive/${lock.rev}.tar.gz"; sha256 = lock.hash; }'
# fetchTarball names the tree it stores source, and a store path's hash is
# 32 characters of Nix's base-32 alphabet, which has no e, o, t or u.
readonly TREE_PATTERN='^[0-9a-df-np-sv-z]{32}-source$'

if [ -e "$dest" ]; then
  echo "::error::$dest exists, so the package set would be copied into what is there" >&2
  exit 1
fi

# What `nova-nix eval` prints for a string, less its quotes: the tree's store
# path as a nova-nix value spells it, /nix/store/HASH-source whatever the
# store directory is.
printed=$("$nova_nix" eval --store "$store" --expr "$FETCH" | tr -d '"')
tree=${printed##*/}
if [[ ! $tree =~ $TREE_PATTERN ]]; then
  echo "::error::fetching the locked package set printed $printed, which is no store path named source" >&2
  exit 1
fi

cp -R "$store/$tree" "$dest"
chmod -R u+w "$dest"
echo "the locked package set is in $dest"
