#!/usr/bin/env bash
# Collect garbage with nova-nix's `store gc` and with upstream's
# `nix-store --gc`, each in a store of its own that holds the same paths,
# and compare the line each ends with on stdout,
# `N store paths deleted, SIZE freed`: the paths each deleted and the space
# it freed.
#
# Most rows add their files to both stores as source paths: `nix-store
# --add` upstream, a strict evaluation of builtins.path with
# --read-write-mode here.  Nothing roots them, so each collection deletes
# every one and counts the bytes of its file.  Both collections must
# succeed and print that one line, the same.  nova-nix keeps the lock file
# of each path it adds beside the path (Nix.Store.Lock says why), where
# upstream's add deletes its lock file once the path is valid
# (PathLocks::setDeletion in LocalStore::addToStoreFromDump,
# local-store.cc), so its collection finds a lock file upstream's does not:
# it removes it with the path without counting it, and the counts are the
# same.
#
# The last row builds a derivation whose builder fails, with both, and then
# collects.  Upstream's build leaves the lock file of the output it did not
# make, as PathLocks::setDeletion is called only once the outputs are valid
# (DerivationBuildingGoal::buildLocally in derivation-building-goal.cc),
# and its collection takes that file for a store path, which it deletes
# and counts with the derivation (maybeDeleteReferrersClosure and
# deleteFromStore in gc.cc).  nova-nix's build leaves the same file beside
# the derivation it registered, so its collection must count both, as
# upstream's does.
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
# of its own beside it.  Upstream builds in a store whose files are not
# under its store directory only in a sandbox (makeDerivationBuilder in
# unix-derivation-builder.cc), whose namespaces the runner lets root alone
# make, so upstream runs as root, through passwordless sudo, on that store
# throughout, and nova-nix as this user.
#
# NOVA_NIX_BIN names the executable under test; nix-store and nix-build
# come from PATH.  Linux only, where the parity workflow runs: upstream
# builds in such a store on Linux and FreeBSD alone.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix-store nix-build sudo; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done
sudo -n true 2>/dev/null || {
  echo "this script needs passwordless sudo to run upstream as root" >&2
  exit 1
}
# sudo resets PATH, so root is given each tool by its path.
nixStore=$(command -v nix-store)
nixBuild=$(command -v nix-build)

# Root owns upstream's store, so root makes and removes the scratch tree.
# Upstream's sandbox makes its mounts as the build's account, which must be
# able to pass through every directory above the store, and refuses a build
# whose chroot has a directory above it that any account may write or that
# is a link.  A runner's own temporary directory and the home it is in are
# closed to other accounts, and /tmp is open to every account's writes, so
# the tree is a directory root makes in /var/lib, which every account may
# pass through and only root may change, and the parts this user writes,
# nova-nix's store, the fixture and the logs, are this user's.
scratch=$(sudo -n mktemp -d /var/lib/nova-nix-parity-gc.XXXXXXXX) || exit 1
trap 'sudo -n rm -rf "$scratch"' EXIT
sudo -n chmod 0755 "$scratch" || exit 1

checked=0
failures=0
config="substituters ="

upstreamRoot=$scratch/upstream
novaStore=$scratch/nova
fixture=$scratch/fixture
logs=$scratch/logs
sudo -n install -d -m 0755 "$upstreamRoot" "$upstreamRoot/nix" "$upstreamRoot/nix/store" || exit 1
sudo -n install -d -m 0755 -o "$(id -u)" -g "$(id -g)" "$novaStore" "$fixture" "$logs" || exit 1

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

# Run an upstream tool as root on upstream's store, with no substituter.
# sudo puts the command it runs, with its arguments, in SUDO_COMMAND, and
# upstream's collector takes a store path in any process's environment for
# a root, its own included (findRuntimeRoots), so the tool runs without
# that variable.
upstream() {
  local tool=$1
  shift
  sudo -n env -u SUDO_COMMAND NIX_CONFIG="$config" "$tool" --store "$upstreamRoot" "$@"
}

# Make a file of the fixture, of the name and the number of bytes given,
# and add it to both stores.
addBoth() {
  local name=$1 bytes=$2
  head -c "$bytes" /dev/zero >"$fixture/$name"
  upstream "$nixStore" --add "$fixture/$name" >/dev/null 2>"$logs/add.log" ||
    fail "upstream adding $name" "$logs/add.log"
  "$novaBin" eval --strict --read-write-mode --store "$novaStore" \
    --expr "builtins.path { path = /. + \"$fixture/$name\"; }" >/dev/null 2>"$logs/add.log" ||
    fail "nova-nix adding $name" "$logs/add.log"
}

# Build a derivation whose builder runs the script given with both, which
# must fail it as a builder that fails, with the status 100 each gives
# such a build (status-cases.sh compares those).  Its name is the run's, so
# no run finds its output in a store.
failBoth() {
  local expr
  expr='derivation { name = "parity-gc-failed-'$$'"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "'$1'" ]; }'
  upstream "$nixBuild" --no-out-link -E "$expr" >/dev/null 2>"$logs/build.log"
  [ $? -eq 100 ] || fail "upstream failing a build in its builder" "$logs/build.log"
  NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$novaStore" --expr "$expr" >/dev/null 2>"$logs/build.log"
  [ $? -eq 100 ] || fail "nova-nix failing a build in its builder" "$logs/build.log"
}

# The one line of a collection's stdout, or nothing where it printed
# anything else.
summaryIn() {
  [ "$(wc -l <"$1")" -eq 1 ] && sed -n '/^[0-9][0-9]* store paths deleted, .* freed$/p' "$1"
}

# Collect both stores, and compare the line each ends with, for a row with
# the label given.
collectBoth() {
  checked=$((checked + 1))
  local label=$1
  upstream "$nixStore" --gc >"$logs/upstream.out" 2>"$logs/upstream.err"
  local upstreamStatus=$?
  "$novaBin" store gc --store "$novaStore" >"$logs/nova.out" 2>"$logs/nova.err"
  local novaStatus=$?
  local upstreamSummary novaSummary
  upstreamSummary=$(summaryIn "$logs/upstream.out")
  novaSummary=$(summaryIn "$logs/nova.out")
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -n "$upstreamSummary" ] &&
    [ "$upstreamSummary" = "$novaSummary" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          upstream    (exit %s)\n' "$upstreamStatus"
    sed 's/^/            /' "$logs/upstream.out" "$logs/upstream.err"
    printf '          nova-nix    (exit %s)\n' "$novaStatus"
    sed 's/^/            /' "$logs/nova.out" "$logs/nova.err"
  fi
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

if upstreamAtLeast 2.33.0; then
  echo "== the line a collection ends with =="
  addBoth parity-gc-kib-one 1024
  addBoth parity-gc-kib-two 512
  collectBoth "paths that hold 1.5 KiB"
  addBoth parity-gc-mib-one 1572864
  addBoth parity-gc-mib-two 1024
  collectBoth "paths that hold more than 1024 KiB"
  addBoth parity-gc-unit 1048576
  collectBoth "a path that holds 1024 KiB"
  collectBoth "nothing to delete"
  failBoth "exit 1"
  collectBoth "a derivation whose build failed, and the lock file of its output"
  echo
fi

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
