#!/usr/bin/env bash
# Optimise a store with nova-nix's `store optimise` and with upstream's
# `nix-store --optimise`, delete from it and collect it with each one's
# collector, and compare what each leaves in its store and says.
#
# Both stores are given the same source paths, made from directories in the
# scratch directory: `nix-store --add` upstream, a strict evaluation of
# builtins.path with --read-write-mode here.  Among their files are three
# with the same bytes, an executable file and a plain one with the same
# bytes, which must not be linked, two files with the same bytes deeper in
# their trees, and two symlinks to the same target, which upstream built for
# Linux links and nova-nix links on Linux.  After each step the two stores
# must agree on the names in their .links directories, each the nix-base32
# hash of the NAR of a file linked, and on the number of names each file of
# each path has.  The optimisation runs a second time, and must link
# nothing more.
#
# What each says is compared from 2.33.0, the first release whose
# optimisation ends with `%s freed by hard-linking %d files` in
# renderSize's units and whose collection ends with `note: hard linking is
# currently saving %s` (optimise-store.cc and gc.cc); 2.24.9 says both in
# MiB to two places, and nova-nix follows the newest release.  The lines a
# delete and a collection end with are compared, not the summary
# `nix-store --gc` prints, whose units nova-nix does not follow yet.
#
# Upstream's store is rooted in the scratch directory, its files under
# ROOT/nix/store (StoreReference::parse in store-reference.cc and
# LocalFSStoreConfig::realStoreDir in local-fs-store.hh), so neither its
# daemon nor the runner's store takes part; nova-nix's is a store directory
# of its own beside it, on the same file system, so the two links
# directories take the same blocks.
#
# NOVA_NIX_BIN names the executable under test; nix-store and
# nix-instantiate come from PATH.  Portable to bash 3.2, which is what macOS
# ships: no mapfile, no associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix-store nix-instantiate; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs a real Nix to diff against" >&2
    exit 1
  }
done

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it.
scratch=$(mktemp -d) || exit 1
trap 'chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT

checked=0
failures=0

upstreamRoot=$scratch/upstream
upstreamStore=$upstreamRoot/nix/store
novaStore=$scratch/nova
fixture=$scratch/fixture

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-instantiate --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# Stop with a step that failed and what it said.
fail() {
  echo "FAILED: $1" >&2
  sed 's/^/  /' "$2" >&2
  exit 1
}

# The source trees, each a directory of the fixture.
mkdir -p "$fixture/one/sub" "$fixture/two" "$fixture/three" "$fixture/four"
printf 'shared\n' >"$fixture/one/f"
printf 'shared\n' >"$fixture/two/f"
printf 'shared\n' >"$fixture/three/f"
printf '#!/bin/sh\n' >"$fixture/one/x"
chmod +x "$fixture/one/x"
printf '#!/bin/sh\n' >"$fixture/two/x"
printf 'deeper\n' >"$fixture/one/sub/g"
printf 'deeper\n' >"$fixture/two/h"
ln -s target "$fixture/three/link"
ln -s target "$fixture/four/link"
names="one two three four"

# Add the trees to each store.
mkdir -p "$upstreamStore" "$novaStore"
for name in $names; do
  nix-store --store "$upstreamRoot" --add "$fixture/$name" >/dev/null 2>"$scratch/add.log" ||
    fail "upstream adding $name" "$scratch/add.log"
done
added=
for name in $names; do
  added="$added (builtins.path { path = /. + \"$fixture/$name\"; })"
done
"$novaBin" eval --strict --read-write-mode --store "$novaStore" --expr "[$added ]" >/dev/null 2>"$scratch/add.log" ||
  fail "nova-nix adding the trees" "$scratch/add.log"

# The names in a store's links directory, sorted.
linkNames() {
  find "$1/.links" -mindepth 1 -maxdepth 1 -exec basename {} \; | LC_ALL=C sort
}

# Each file of each of the paths a store holds, by its path under the
# store, with the number of names it has, sorted.
nameCounts() {
  (
    cd "$1" || exit 1
    for name in $names; do
      for path in ./*-"$name"; do
        [ -e "$path" ] || continue
        find "$path" \( -type f -o -type l \) -print
      done
    done | LC_ALL=C sort | while read -r file; do
      printf '%s %s\n' "$file" "$(stat -c %h "$file")"
    done
  )
}

# Compare what is left in the two stores, for a row with the label given.
storesAgree() {
  checked=$((checked + 1))
  linkNames "$upstreamStore" >"$scratch/upstream.links"
  linkNames "$novaStore" >"$scratch/nova.links"
  nameCounts "$upstreamStore" >"$scratch/upstream.names"
  nameCounts "$novaStore" >"$scratch/nova.names"
  if cmp -s "$scratch/upstream.links" "$scratch/nova.links" && cmp -s "$scratch/upstream.names" "$scratch/nova.names"; then
    printf '  ok    %s\n' "$1"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$1"
    printf '          upstream .links and names\n'
    sed 's/^/            /' "$scratch/upstream.links" "$scratch/upstream.names"
    printf '          nova-nix .links and names\n'
    sed 's/^/            /' "$scratch/nova.links" "$scratch/nova.names"
  fi
}

# Compare the lines two logs hold that match a pattern, for a row with the
# label given, both commands having succeeded.
saidAlike() {
  checked=$((checked + 1))
  local label=$1 pattern=$2 upstreamLog=$3 novaLog=$4
  grep -E "$pattern" "$upstreamLog" >"$scratch/upstream.said"
  grep -E "$pattern" "$novaLog" >"$scratch/nova.said"
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -s "$scratch/upstream.said" ] &&
    cmp -s "$scratch/upstream.said" "$scratch/nova.said"; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          upstream    (exit %s)\n' "$upstreamStatus"
    sed 's/^/            /' "$upstreamLog"
    printf '          nova-nix    (exit %s)\n' "$novaStatus"
    sed 's/^/            /' "$novaLog"
  fi
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo

echo "== before the optimisation =="
storesAgree "each file has one name and nothing is linked"
echo

echo "== the optimisation =="
nix-store --store "$upstreamRoot" --optimise 2>"$scratch/upstream-optimise.log"
upstreamStatus=$?
"$novaBin" store optimise --store "$novaStore" 2>"$scratch/nova-optimise.log"
novaStatus=$?
storesAgree "identical files are linked to one copy, named for its NAR hash in .links"
if upstreamAtLeast 2.33.0; then
  saidAlike "it says what it freed" ' freed by hard-linking ' "$scratch/upstream-optimise.log" "$scratch/nova-optimise.log"
fi
nix-store --store "$upstreamRoot" --optimise 2>"$scratch/upstream-optimise.log"
upstreamStatus=$?
"$novaBin" store optimise --store "$novaStore" 2>"$scratch/nova-optimise.log"
novaStatus=$?
storesAgree "a second optimisation links nothing more"
if upstreamAtLeast 2.33.0; then
  saidAlike "a second optimisation says it freed nothing" ' freed by hard-linking ' "$scratch/upstream-optimise.log" "$scratch/nova-optimise.log"
fi
echo

echo "== deleting and collecting =="
set -- "$upstreamStore"/*-one
one=${1##*/}
nix-store --store "$upstreamRoot" --delete "/nix/store/$one" >/dev/null 2>"$scratch/upstream-delete.log"
upstreamStatus=$?
"$novaBin" store delete --store "$novaStore" "$one" >/dev/null 2>"$scratch/nova-delete.log"
novaStatus=$?
storesAgree "a delete keeps the links the other paths use"
if upstreamAtLeast 2.33.0; then
  saidAlike "a delete ends with what the links save" '^(deleting unused links|note: hard linking)' "$scratch/upstream-delete.log" "$scratch/nova-delete.log"
fi
nix-store --store "$upstreamRoot" --gc >/dev/null 2>"$scratch/upstream-gc.log"
upstreamStatus=$?
"$novaBin" store gc --store "$novaStore" >/dev/null 2>"$scratch/nova-gc.log"
novaStatus=$?
storesAgree "a collection of every path removes every link"
if upstreamAtLeast 2.33.0; then
  saidAlike "a collection ends with what the links save" '^(deleting unused links|note: hard linking)' "$scratch/upstream-gc.log" "$scratch/nova-gc.log"
fi
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
