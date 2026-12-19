#!/usr/bin/env bash
# Collect garbage with nova-nix's `store gc` and with upstream's
# `nix-store --gc`, each in a store of its own that holds the same source
# paths, and compare the space each says it freed in the line it ends with
# on stdout, `N store paths deleted, SIZE freed`.
#
# Each row adds its files to both stores as source paths: `nix-store --add`
# upstream, a strict evaluation of builtins.path with --read-write-mode
# here.  Nothing roots them, so each collection deletes every one and
# counts the bytes of its file.  Both collections must succeed and print
# that one line, the same from the comma on.  The count before it is not
# compared: nova-nix keeps the lock file of each path it adds beside the
# path (Nix.Store.Lock says why), and its collection deletes and counts
# that too, where upstream's add deletes its lock file once the path is
# valid (PathLocks::setDeletion in LocalStore::addToStoreFromDump,
# local-store.cc), so nova-nix counts twice the entries upstream counts
# here.  A lock file is empty, so the space freed is the same.
#
# The rows run from 2.33.0, the first release whose summary writes the size
# with renderSize: to one decimal place in KiB, MiB, GiB or a larger unit,
# the first in which it is 1024 whole units or fewer (PrintFreed in
# shared.cc, and printFreed there from 2.34.0).  Up to 2.32 it was showBytes
# in util.cc, MiB to two places, which 2.24.9 writes; nova-nix follows the
# newest release.
#
# Upstream's store is rooted in the scratch directory, its files under
# ROOT/nix/store (StoreReference::parse in store-reference.cc and
# LocalFSStoreConfig::realStoreDir in local-fs-store.hh), so neither its
# daemon nor the runner's store takes part; nova-nix's is a store directory
# of its own beside it.
#
# NOVA_NIX_BIN names the executable under test; nix-store comes from PATH.
# Portable to bash 3.2, which is what macOS ships: no mapfile, no
# associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
command -v nix-store >/dev/null 2>&1 || {
  echo "nix-store is not on PATH; this script needs a real Nix to diff against" >&2
  exit 1
}

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it.
scratch=$(mktemp -d) || exit 1
trap 'chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT

checked=0
failures=0

upstreamRoot=$scratch/upstream
novaStore=$scratch/nova
fixture=$scratch/fixture
mkdir -p "$upstreamRoot/nix/store" "$novaStore" "$fixture"

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-store --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# Stop with a step that failed and what it said.
fail() {
  echo "FAILED: $1" >&2
  sed 's/^/  /' "$2" >&2
  exit 1
}

# Make a file of the fixture, of the name and the number of bytes given,
# and add it to both stores.
addBoth() {
  local name=$1 bytes=$2
  head -c "$bytes" /dev/zero >"$fixture/$name"
  nix-store --store "$upstreamRoot" --add "$fixture/$name" >/dev/null 2>"$scratch/add.log" ||
    fail "upstream adding $name" "$scratch/add.log"
  "$novaBin" eval --strict --read-write-mode --store "$novaStore" \
    --expr "builtins.path { path = /. + \"$fixture/$name\"; }" >/dev/null 2>"$scratch/add.log" ||
    fail "nova-nix adding $name" "$scratch/add.log"
}

# The space a collection's stdout says it freed, from the comma of its
# one line on, or nothing where it printed anything else.
freedIn() {
  [ "$(wc -l <"$1")" -eq 1 ] && sed -n 's/^[0-9][0-9]* store paths deleted\(, .* freed\)$/\1/p' "$1"
}

# Collect both stores, and compare the space each says it freed, for a row
# with the label given.
collectBoth() {
  checked=$((checked + 1))
  local label=$1
  nix-store --store "$upstreamRoot" --gc >"$scratch/upstream.out" 2>"$scratch/upstream.err"
  local upstreamStatus=$?
  "$novaBin" store gc --store "$novaStore" >"$scratch/nova.out" 2>"$scratch/nova.err"
  local novaStatus=$?
  local upstreamFreed novaFreed
  upstreamFreed=$(freedIn "$scratch/upstream.out")
  novaFreed=$(freedIn "$scratch/nova.out")
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -n "$upstreamFreed" ] &&
    [ "$upstreamFreed" = "$novaFreed" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          upstream    (exit %s)\n' "$upstreamStatus"
    sed 's/^/            /' "$scratch/upstream.out" "$scratch/upstream.err"
    printf '          nova-nix    (exit %s)\n' "$novaStatus"
    sed 's/^/            /' "$scratch/nova.out" "$scratch/nova.err"
  fi
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

if upstreamAtLeast 2.33.0; then
  echo "== the space a collection freed =="
  addBoth parity-gc-kib-one 1024
  addBoth parity-gc-kib-two 512
  collectBoth "paths that hold 1.5 KiB"
  addBoth parity-gc-mib-one 1572864
  addBoth parity-gc-mib-two 1024
  collectBoth "paths that hold more than 1024 KiB"
  addBoth parity-gc-unit 1048576
  collectBoth "a path that holds 1024 KiB"
  collectBoth "nothing to delete"
  echo
fi

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
