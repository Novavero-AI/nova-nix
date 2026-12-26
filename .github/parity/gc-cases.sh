#!/usr/bin/env bash
# Collect garbage with nova-nix's `store gc` and with upstream's
# `nix-store --gc`, each in a store of its own that holds the same paths,
# and compare the line each ends with on stdout,
# `N store paths deleted, SIZE freed`: the paths each deleted and the space
# it freed.  Then delete named paths with nova-nix's `store delete` and
# upstream's `nix-store --delete`, and compare that line, the outcome, the
# line each says for each path it deletes and the sentence each refuses a
# path left alive with.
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
# Two rows list what a collection would delete, with nova-nix's `store gc
# --dry-run` and upstream's `nix-store --gc --print-dead`: before that last
# collection, which then deletes and counts what both listed, and once the
# deletes have left paths that roots keep beside paths nothing keeps.  Both
# must print the same store paths on stdout and nothing else there; the
# total nova-nix says on stderr is its own.
#
# A delete names the same paths to both, in the order the row gives them:
# upstream's in full and nova-nix's by base name.  Upstream deletes the
# paths it is named as a set: in the order of their names, a path named
# twice once, each with the named paths that reference it, the referrers
# first, and a path that is not there as any other, which frees nothing; a
# path a root keeps, or that a path not named references, ends the delete
# with its refusal.  So rows name paths out of that order, twice, before
# the paths that reference them and not in the store.  Both must end with
# the same line and the same outcome, and
# say the same `deleting '...'` line for each path they delete, in the same
# order, and from 2.35.0, the first release that says it,
# `deleting specified paths...` before them.  A delete refused for a path
# left alive must refuse the same path with the same sentence, up to
# `since it is still alive.`; the hint after it names the commands each
# tool has to find out why, upstream's `nix-store --query` and nova-nix's
# `store gc --print-roots`.  Upstream prints the summary
# however its delete ends, so a delete refused for a path a root keeps ends
# with it too, counting what was deleted before the refusal; a root is a
# regular file named for the path in the roots directory of each, which
# both read as a root.  nova-nix's delete removes the lock file of a path
# it deletes without counting it, as upstream's store has none for a valid
# path, and deletes and counts the lock file a failed build left when it is
# named, as upstream's does, whose name is a store path's that no row
# bears.
#
# The rows run from 2.33.0, the first release whose summary writes the size
# with renderSize: to one decimal place in KiB, MiB, GiB or a larger unit,
# the first in which it is 1024 whole units or fewer (PrintFreed in
# shared.cc, and printFreed there from 2.34.0).  Up to 2.32 it was showBytes
# in util.cc, MiB to two places, which 2.24.9 writes; nova-nix follows the
# newest release.
#
# The last rows, on the look at a root, run for every release.  Each roots one
# derivation in a second pair of stores by a link that `nix-instantiate
# --add-root` makes upstream and `instantiate --add-root` here, in one
# directory, which the row then changes before it collects both.  Upstream
# takes a link for gone only where the system says that nothing is there or
# that something on the way is no directory (maybeLstat in file-system.cc):
# the record of the link goes, and the derivation.  Where the system refuses
# the look, upstream says that it cannot read the root and keeps the record,
# and the derivation goes, as only the link names it.  Any other failure ends
# the collection before it deletes anything (findRoots in gc.cc).  Each row
# names what both must come to.  Root may look anywhere, so both run as this
# user, who owns both stores.
#
# In the other rows upstream's store is rooted in the scratch directory, its
# files under ROOT/nix/store (StoreReference::parse in store-reference.cc
# and LocalFSStoreConfig::realStoreDir in local-fs-store.hh), so neither its
# daemon nor the runner's store takes part; nova-nix's is a store directory
# of its own beside it.  Upstream builds in a store whose files are not
# under its store directory only in a sandbox (makeDerivationBuilder in
# unix-derivation-builder.cc), whose namespaces the runner lets it make only
# as root, so upstream runs as root, through passwordless sudo, on that
# store, and nova-nix as this user.
#
# NOVA_NIX_BIN names the executable under test; nix-store, nix-build and
# nix-instantiate come from PATH.  Linux only, where the parity workflow
# runs: upstream builds in such a store on Linux and FreeBSD alone.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix-store nix-build nix-instantiate sudo; do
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
nixInstantiate=$(command -v nix-instantiate)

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

# This user's own pair of stores, and the directory whose links are their
# roots, for the rows on the look at a root.
own=$scratch/own
ownUpstream=$own/upstream
ownNova=$own/nova
links=$own/links
sudo -n install -d -m 0755 -o "$(id -u)" -g "$(id -g)" "$own" || exit 1
mkdir "$ownUpstream" "$ownNova" "$links" || exit 1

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
# and add it to both stores, keeping the path upstream printed for it.
addBoth() {
  local name=$1 bytes=$2
  head -c "$bytes" /dev/zero >"$fixture/$name"
  upstream "$nixStore" --add "$fixture/$name" >"$logs/path-$name" 2>"$logs/add.log" ||
    fail "upstream adding $name" "$logs/add.log"
  "$novaBin" eval --strict --read-write-mode --store "$novaStore" \
    --expr "builtins.path { path = /. + \"$fixture/$name\"; }" >/dev/null 2>"$logs/add.log" ||
    fail "nova-nix adding $name" "$logs/add.log"
}

# A derivation whose builder runs the script given.  Its name is the run's,
# so no run finds its output in a store.
failingDerivation() {
  printf 'derivation { name = "parity-gc-failed-%s"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "%s" ]; }' "$$" "$1"
}

# Build the derivation whose builder runs the script given with both, which
# must fail it as a builder that fails, with the status 100 each gives
# such a build (status-cases.sh compares those).
failBoth() {
  local expr
  expr=$(failingDerivation "$1")
  upstream "$nixBuild" --no-out-link -E "$expr" >/dev/null 2>"$logs/build.log"
  [ $? -eq 100 ] || fail "upstream failing a build in its builder" "$logs/build.log"
  NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$novaStore" --expr "$expr" >/dev/null 2>"$logs/build.log"
  [ $? -eq 100 ] || fail "nova-nix failing a build in its builder" "$logs/build.log"
}

# Keep, under the name given, the path of the output of the derivation
# whose builder runs the script given, with the suffix given: for a build
# of it that failed, the lock file it leaves beside the output with
# `.lock`, and for a derivation no row builds, a path in neither store
# with none.  Upstream's evaluator names the output without writing to a
# store.
keepOutputOf() {
  local output
  output=$(nix-instantiate --eval -E "($(failingDerivation "$2")).outPath" 2>"$logs/eval.log" | tr -d '"')
  [ -n "$output" ] || fail "upstream naming the output of a failing derivation" "$logs/eval.log"
  printf '%s%s\n' "$output" "$3" >"$logs/path-$1"
}

# Add to both stores a file of the name given that references the path of
# the fixture's file of the second name, with builtins.toFile and that
# file's path in its text, and keep its path, which both must make the
# same.
addReferrerBoth() {
  local name=$1 expr upstreamPath novaPath
  expr="builtins.toFile \"$name\" \"\${/. + \"$fixture/$2\"}\""
  upstreamPath=$(upstream "$nixInstantiate" --eval --read-write-mode -E "$expr" 2>"$logs/add.log" | tr -d '"')
  [ -n "$upstreamPath" ] || fail "upstream adding $name" "$logs/add.log"
  novaPath=$("$novaBin" eval --strict --read-write-mode --store "$novaStore" --expr "$expr" 2>"$logs/add.log" | tr -d '"')
  [ "$novaPath" = "$upstreamPath" ] || fail "nova-nix adding $name as $upstreamPath, not $novaPath" "$logs/add.log"
  printf '%s\n' "$upstreamPath" >"$logs/path-$name"
}

# The names given, in the order of the paths kept under them, on one line.
inPathOrder() {
  local name
  for name in "$@"; do
    printf '%s %s\n' "$(cat "$logs/path-$name")" "$name"
  done | LC_ALL=C sort | cut -d ' ' -f 2 | paste -sd ' ' -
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

# List what a collection of each store would delete, for a row with the
# label given: both must succeed and print the same paths, one or more.
listDeadBoth() {
  checked=$((checked + 1))
  local label=$1
  upstream "$nixStore" --gc --print-dead >"$logs/upstream.out" 2>"$logs/upstream.err"
  local upstreamStatus=$?
  "$novaBin" store gc --dry-run --store "$novaStore" >"$logs/nova.out" 2>"$logs/nova.err"
  local novaStatus=$?
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -s "$logs/upstream.out" ] &&
    cmp -s "$logs/upstream.out" "$logs/nova.out"; then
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

# The one line of a command's stdout, or nothing where it printed anything
# else.
onlyLine() {
  [ "$(wc -l <"$1")" -eq 1 ] && cat "$1"
}

# Whether an exit status is the outcome named: deleted or refused.
endedAs() {
  case $1 in
  deleted) [ "$2" -eq 0 ] ;;
  refused) [ "$2" -ne 0 ] ;;
  esac
}

# Root the path kept under a name in both stores, as a regular file named
# for the path in each one's roots directory.
rootBoth() {
  local path
  path=$(cat "$logs/path-$1")
  sudo -n install -d -m 0755 "$upstreamRoot/nix/var/nix/gcroots" || exit 1
  sudo -n install -m 0644 /dev/null "$upstreamRoot/nix/var/nix/gcroots/${path##*/}" || exit 1
  mkdir -p "$novaStore/.nova-nix/gcroots"
  : >"$novaStore/.nova-nix/gcroots/${path##*/}"
}

# The lines a delete's stderr says for the paths it deletes: the line for
# a delete of named paths, where the release under comparison says it, and
# the line for each path.
deletingLines() {
  if upstreamAtLeast 2.35.0; then
    grep -E "^(deleting specified paths\.\.\.|deleting ')" "$1"
  else
    grep "^deleting '" "$1"
  fi
}

# The sentence a delete's stderr refuses a path left alive with, up to
# `since it is still alive.`, without any colour, or nothing where it
# refuses none.
refusalIn() {
  sed 's/\x1b\[[0-9;]*m//g' "$1" | grep -o "Cannot delete path '[^']*' since it is still alive\."
}

# Delete the paths kept under the names given from both stores, and compare
# the line each ends with, the lines each says for the paths it deletes and
# the sentence each refuses a path left alive with, for a row with the label
# and the outcome given; a refused row must refuse one.
deleteBoth() {
  checked=$((checked + 1))
  local label=$1 outcome=$2
  shift 2
  local upstreamPaths=() novaNames=() name path
  for name in "$@"; do
    path=$(cat "$logs/path-$name")
    upstreamPaths+=("$path")
    novaNames+=("${path##*/}")
  done
  upstream "$nixStore" --delete "${upstreamPaths[@]}" >"$logs/upstream.out" 2>"$logs/upstream.err"
  local upstreamStatus=$?
  "$novaBin" store delete --store "$novaStore" "${novaNames[@]}" >"$logs/nova.out" 2>"$logs/nova.err"
  local novaStatus=$?
  local upstreamLine novaLine
  upstreamLine=$(onlyLine "$logs/upstream.out")
  novaLine=$(onlyLine "$logs/nova.out")
  deletingLines "$logs/upstream.err" >"$logs/upstream.said"
  deletingLines "$logs/nova.err" >"$logs/nova.said"
  local upstreamRefusal novaRefusal
  upstreamRefusal=$(refusalIn "$logs/upstream.err")
  novaRefusal=$(refusalIn "$logs/nova.err")
  if endedAs "$outcome" "$upstreamStatus" && endedAs "$outcome" "$novaStatus" && [ -n "$upstreamLine" ] &&
    [ "$upstreamLine" = "$novaLine" ] && cmp -s "$logs/upstream.said" "$logs/nova.said" &&
    { [ "$outcome" = deleted ] || [ -n "$upstreamRefusal" ]; } && [ "$upstreamRefusal" = "$novaRefusal" ]; then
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

# Root the derivation whose builder runs the script given in this user's
# pair of stores, by a link for each in the directory of links, and keep the
# derivation's name, which both must make the same.
rootOwn() {
  local expr upstreamName novaName
  expr=$(failingDerivation "$1")
  NIX_CONFIG=$config "$nixInstantiate" --store "$ownUpstream" --add-root "$links/upstream" -E "$expr" >/dev/null 2>"$logs/add.log" ||
    fail "upstream rooting a derivation by a link" "$logs/add.log"
  "$novaBin" instantiate --store "$ownNova" --add-root "$links/nova" --expr "$expr" >/dev/null 2>"$logs/add.log" ||
    fail "nova-nix rooting a derivation by a link" "$logs/add.log"
  upstreamName=$(readlink "$links/upstream")
  novaName=$(readlink "$links/nova")
  rootedName=${upstreamName##*/}
  [ "${novaName##*/}" = "$rootedName" ] || fail "nova-nix rooting $rootedName, not ${novaName##*/}" "$logs/add.log"
}

# What a collection came to, given its exit status, what it said, the
# directory its store keeps its paths in and the one that holds the records
# of links: whether it ended well, whether the rooted derivation and the
# record are there, and whether it said that it cannot read a root or, where
# it failed, named a link in the directory of links.
cameTo() {
  local ended="fails" path="path deleted" record="record removed" said=""
  [ "$1" -eq 0 ] && ended="succeeds"
  [ -e "$3/$rootedName" ] && path="path kept"
  [ -n "$(ls -A "$4")" ] && record="record kept"
  grep -q "cannot read potential root" "$2" && said=", root not read"
  [ "$1" -ne 0 ] && grep -qF "$links/" "$2" && said=", link named"
  printf '%s, %s, %s%s' "$ended" "$path" "$record" "$said"
}

# Collect this user's pair of stores, for a row with the label given, and
# hold what each collection came to to the outcome given.
lookBoth() {
  checked=$((checked + 1))
  local label=$1 outcome=$2 upstreamCame novaCame
  NIX_CONFIG=$config "$nixStore" --store "$ownUpstream" --gc >"$logs/upstream.out" 2>"$logs/upstream.err"
  upstreamCame=$(cameTo $? "$logs/upstream.err" "$ownUpstream/nix/store" "$ownUpstream/nix/var/nix/gcroots/auto")
  "$novaBin" store gc --store "$ownNova" >"$logs/nova.out" 2>"$logs/nova.err"
  novaCame=$(cameTo $? "$logs/nova.err" "$ownNova" "$ownNova/.nova-nix/gcroots/auto")
  if [ "$upstreamCame" = "$outcome" ] && [ "$novaCame" = "$outcome" ]; then
    printf '  ok    %s: %s\n' "$label" "$outcome"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s, which must come to: %s\n' "$label" "$outcome"
    printf '          upstream    (%s)\n' "$upstreamCame"
    sed 's/^/            /' "$logs/upstream.out" "$logs/upstream.err"
    printf '          nova-nix    (%s)\n' "$novaCame"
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
  listDeadBoth "what a collection would delete after a failed build"
  collectBoth "a derivation whose build failed, and the lock file of its output"
  echo
  echo "== the line a delete of named paths ends with =="
  addBoth parity-delete-kib-one 1024
  addBoth parity-delete-kib-two 512
  deleteBoth "two paths that hold 1.5 KiB" deleted parity-delete-kib-one parity-delete-kib-two
  addBoth parity-delete-rooted 2048
  rootBoth parity-delete-rooted
  deleteBoth "a path a root keeps" refused parity-delete-rooted
  failBoth "exit 1"
  keepOutputOf parity-delete-failed-lock "exit 1" .lock
  deleteBoth "the lock file a failed build left" deleted parity-delete-failed-lock
  addBoth parity-delete-order-one 1024
  addBoth parity-delete-order-two 1024
  read -r first second < <(inPathOrder parity-delete-order-one parity-delete-order-two)
  rootBoth "$first"
  deleteBoth "two paths named out of path order, the first in path order rooted" refused "$second" "$first"
  addBoth parity-delete-twice 1024
  deleteBoth "a path named twice" deleted parity-delete-twice parity-delete-twice
  addBoth parity-delete-dep 1024
  addReferrerBoth parity-delete-user parity-delete-dep
  deleteBoth "a path named before the path that references it" deleted parity-delete-dep parity-delete-user
  addBoth parity-delete-held 1024
  addReferrerBoth parity-delete-holder parity-delete-held
  deleteBoth "a path that a path not named references" refused parity-delete-held
  keepOutputOf parity-delete-absent "exit 2" ""
  deleteBoth "a path that is not in the store" deleted parity-delete-absent
  listDeadBoth "what a collection would delete beside paths roots keep"
  echo
fi

echo "== the look at a root =="
rootOwn "exit 3"
chmod 0000 "$links" || exit 1
lookBoth "a link in a directory that refuses the look" "succeeds, path deleted, record kept, root not read"
chmod 0755 "$links" || exit 1
rootOwn "exit 3"
rm -r "$links" && ln -s links "$links" || exit 1
lookBoth "a link in a directory that is a link to itself" "fails, path kept, record kept, link named"
rm "$links" && : >"$links" || exit 1
lookBoth "a link in a directory that is now a file" "succeeds, path deleted, record removed"
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
