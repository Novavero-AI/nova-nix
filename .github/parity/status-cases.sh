#!/usr/bin/env bash
# Fail builds with nova-nix and with upstream, one at a time, and compare
# the status each exits with and the line each says as a build or a check
# starts.  Upstream's worker composes the status from what failed
# (Worker::failingExitStatus in worker.cc at 2.24.9, ExitStatusFlags in
# build-result.cc at 2.36.0): 100 when the builder of a derivation that is
# not fixed-output fails, 101 when a builder runs past timeout or
# max-silent-time, 102 when a fixed output is not the one its derivation
# fixes, 104 when a check finds an output different, and 1 for a failure
# it records nothing of, such as a fixed-output builder's.  A build that
# fails beneath another, or beneath an import from derivation, gives the
# status of what failed.
#
# Upstream reports these statuses only from a store it opens itself: through
# its daemon every failed build is 1, as the daemon's error carries no
# status.  So upstream runs as root, through passwordless sudo, on the local
# store, which root opens directly beside the daemon.  nova-nix gets a store
# of its own, as in build-cases.sh.  Only the row of a cache that holds an
# input source names a substituter, so every other row is built and not
# looked for.
#
# Where the pinned releases differ there is no row: a fixed output that
# references a store path is 102 from 2.32.0 and 1 before it, and a system
# the machine does not build for is 100 at 2.34.9 and 2.36.0 and 1 at
# 2.24.9.  The rows of a derivation's options, which nova-nix refuses as
# 2.36.0 does, run from the release that refuses them in its words, and so
# does the row of an input source no substituter holds.
#
# NOVA_NIX_BIN names the executable under test; nix-build, nix-instantiate
# and nix-store come from PATH.  Linux only, where the parity workflow
# runs: the check's builder reads /proc.  Bash 4.4 or newer, for a named
# descriptor and the process a process substitution starts.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
#
# $out, $uuid and ${...} in the expressions are the builder's and the
# evaluator's, not the shell's.
# shellcheck disable=SC2016
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix-build nix-instantiate nix-store sudo python3; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done
sudo -n true 2>/dev/null || {
  echo "this script needs passwordless sudo to run upstream on a store it opens itself" >&2
  exit 1
}
# sudo resets PATH, so root is given each tool by its path.
nixBuild=$(command -v nix-build)
nixInstantiate=$(command -v nix-instantiate)
nixStore=$(command -v nix-store)
python=$(command -v python3)

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it.
scratch=$(mktemp -d) || exit 1
server=
cleanup() {
  [ -z "$server" ] || {
    kill "$server" 2>/dev/null
    wait "$server" 2>/dev/null
  }
  chmod -R u+w "$scratch" 2>/dev/null
  rm -rf "$scratch"
}
trap cleanup EXIT
mkdir "$scratch/store" "$scratch/served"

checked=0
failures=0
config="substituters ="

# A file builtin:fetchurl downloads, served on a loopback port the server
# picks and prints as it starts, so the script waits as long as that takes.
echo served >"$scratch/served/file"
exec {serverOut}< <(exec python3 -I -u -c '
import functools, http.server, sys
handler = functools.partial(http.server.SimpleHTTPRequestHandler, directory=sys.argv[1])
server = http.server.HTTPServer(("127.0.0.1", 0), handler)
print(server.server_address[1], flush=True)
server.serve_forever()
' "$scratch/served" 2>/dev/null)
server=$!
read -r port <&"$serverOut"
[ -n "$port" ] || {
  echo "the file server did not start" >&2
  exit 1
}

# Run an upstream tool as root, on the local store.  sudo puts the command
# it runs, with its arguments, in SUDO_COMMAND, and upstream's collector
# takes a store path in any process's environment for a root, its own
# included (findRuntimeRoots), so the tool runs without that variable:
# with it, `nix-store --delete PATH` finds PATH alive.
asRoot() {
  local tool=$1
  shift
  sudo -n env -u SUDO_COMMAND NIX_CONFIG="$config" "$tool" --store local "$@"
}

# A derivation of the run's, so no row finds its output built, from a name
# of the row's, the builder's script and any further attributes.
derivationOf() {
  printf 'derivation { name = "parity-status-%s-%s"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "%s" ]; %s }' \
    "$$" "$1" "$2" "${3:-}"
}

# A fixed output's attributes, under a hash nothing hashes to.
fixedOutput='outputHashMode = "flat"; outputHashAlgo = "sha256"; outputHash = "0000000000000000000000000000000000000000000000000000";'

# Build an expression with both, with any flags after it.
buildBoth() {
  local expr=$1
  shift
  asRoot "$nixBuild" --no-out-link -E "$expr" "$@" >/dev/null 2>"$scratch/upstream.log"
  upstreamStatus=$?
  NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$scratch/store" --expr "$expr" "$@" >/dev/null 2>"$scratch/nova.log"
  novaStatus=$?
}

# Delete the output an expression stands for from both stores.
deleteBoth() {
  local path
  path=$("$nixInstantiate" --eval -E "($1).outPath" | tr -d '"')
  asRoot "$nixStore" --delete "$path" >/dev/null 2>"$scratch/upstream.log"
  upstreamStatus=$?
  NIX_CONFIG=$config "$novaBin" store delete --store "$scratch/store" "$path" >/dev/null 2>"$scratch/nova.log"
  novaStatus=$?
}

# Evaluate an expression with both, read-only, with any flags after it.
evalBoth() {
  local expr=$1
  shift
  asRoot "$nixInstantiate" --eval -E "$expr" "$@" >/dev/null 2>"$scratch/upstream.log"
  upstreamStatus=$?
  NIX_CONFIG=$config "$novaBin" eval --store "$scratch/store" --expr "$expr" "$@" >/dev/null 2>"$scratch/nova.log"
  novaStatus=$?
}

# Run a command with substitute = false beside the script's settings.  The
# functions it runs see this config because bash scopes a local
# dynamically, to every function called while it is in scope.
withoutSubstitutes() {
  local config="$config"$'\n'"substitute = false"
  "$@"
}

# Run a command with timeout = 2 beside the script's settings, as
# withoutSubstitutes runs one with substitute = false.
withTimeout() {
  local config="$config"$'\n'"timeout = 2"
  "$@"
}

# Write an expression's derivations with both.
instantiateBoth() {
  asRoot "$nixInstantiate" -E "$1" >/dev/null 2>"$scratch/upstream.log"
  upstreamStatus=$?
  NIX_CONFIG=$config "$novaBin" instantiate --store "$scratch/store" --expr "$1" >/dev/null 2>"$scratch/nova.log"
  novaStatus=$?
}

# Whether both said the same of the builds and checks they started: a line as
# each one's builder runs, and none for one refused before.
saidAlike() {
  local started="^(building|checking outputs of) '"
  cmp -s <(grep -E "$started" "$scratch/upstream.log") <(grep -E "$started" "$scratch/nova.log")
}

# A label, the status both must have exited with, having said the same of
# what they started, and any text both must have printed, where another
# failure could exit with the same status.
exits() {
  checked=$((checked + 1))
  local said=${3:-}
  if [ "$upstreamStatus" -eq "$2" ] && [ "$novaStatus" -eq "$2" ] && saidAlike &&
    { [ -z "$said" ] || { grep -qFw -- "$said" "$scratch/upstream.log" && grep -qFw -- "$said" "$scratch/nova.log"; }; }; then
    printf '  ok    %s (exit %s)\n' "$1" "$2"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s, which must exit %s%s\n' "$1" "$2" "${said:+, saying \"$said\"}"
    printf '          upstream    (exit %s)\n' "$upstreamStatus"
    sed 's/^/            /' "$scratch/upstream.log"
    printf '          nova-nix    (exit %s)\n' "$novaStatus"
    sed 's/^/            /' "$scratch/nova.log"
  fi
}

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-build --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

echo "upstream: $(nix-build --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

echo "== a build that fails =="
buildBoth "$(derivationOf failing 'exit 1')"
exits "the builder of a derivation that is not fixed-output" 100
buildBoth "$(derivationOf fixed-failing 'exit 1' "$fixedOutput")"
# 1 is also the status of a failure of anything else, so both must say the
# builder failed.
exits "the builder of a fixed-output derivation" 1 "failed with exit code 1"
buildBoth "$(derivationOf mismatched 'echo built > $out' "$fixedOutput")"
exits "a fixed output of another hash" 102
buildBoth "derivation { name = \"parity-status-$$-fetched\"; system = \"builtin\"; builder = \"builtin:fetchurl\"; url = \"http://127.0.0.1:$port/file\"; $fixedOutput }"
exits "a builtin:fetchurl download of another hash" 102
buildBoth "let failing = $(derivationOf beneath-failing 'exit 1'); in $(derivationOf above-failing 'echo ${failing} > $out')"
exits "a failing builder beneath the derivation asked for" 100
buildBoth "let mismatched = $(derivationOf beneath-mismatched 'echo built > $out' "$fixedOutput"); in $(derivationOf above-mismatched 'echo ${mismatched} > $out')"
exits "a fixed output of another hash beneath the derivation asked for" 102
echo

echo "== a builder past its limit =="
# Upstream's worker kills a builder that has run for timeout seconds, or
# written nothing to its log for max-silent-time seconds, and fails its
# build in words of its own.  2.24.9 names the derivation before them, and
# after them says a silence was of silence, so each row matches the words
# the three releases share.  The builders loop in the shell, since the
# shell the sandbox holds may have no sleep, and end by themselves long
# after the limit.
silentLoop='i=0; while [ $i -lt 30000000 ]; do i=$((i + 1)); done; echo late > $out'
writingLoop='i=0; while [ $i -lt 30000000 ]; do i=$((i + 1)); [ $((i % 100000)) -ne 0 ] || echo $i; done; echo late > $out'
buildBoth "$(derivationOf timed-out "$writingLoop")" --timeout 2
exits "a builder that writes all the while, past --timeout" 101 "timed out after 2 seconds"
buildBoth "$(derivationOf silent "$silentLoop")" --max-silent-time 2
exits "a builder silent past --max-silent-time" 101 "timed out after 2 seconds"
withTimeout buildBoth "$(derivationOf timed-out-setting "$writingLoop")"
exits "a builder past the timeout setting" 101 "timed out after 2 seconds"
echo

echo "== a check of the output selected =="
# nix-build asks a check of the output it selected alone, and upstream's
# goal for it needs that output valid and no other (checkPathValidity in
# derivation-goal.cc at 2.24.9 and 2.36.0).  Each store deletes dev once
# both outputs are built.
pair=$(derivationOf pair 'echo out > $out; echo dev > $dev' 'outputs = [ "out" "dev" ];')
buildBoth "($pair).dev"
exits "the first build" 0
deleteBoth "($pair).dev"
exits "the deletion of dev" 0
buildBoth "$pair" --check
exits "a check of out" 0
buildBoth "($pair).dev" --check
exits "a check of dev" 1 "are not valid, so checking is not possible"
echo

echo "== a check that finds an output different =="
# The kernel gives each read a new UUID, in a sandbox and out of one.
random=$(derivationOf random 'read -r uuid < /proc/sys/kernel/random/uuid; echo $uuid > $out')
buildBoth "$random"
exits "the first build" 0
buildBoth "$random" --check
exits "its check" 104
echo

echo "== an import from derivation whose build fails =="
instantiateBoth "let failing = $(derivationOf imported-failing 'exit 1'); in $(derivationOf importing '${import failing}')"
exits "a failing builder" 100
instantiateBoth "let mismatched = $(derivationOf imported-mismatched 'echo built > $out' "$fixedOutput"); in $(derivationOf importing-mismatched '${import mismatched}')"
exits "a fixed output of another hash" 102
echo

echo "== an import from derivation in a read-only evaluation =="
# nix-instantiate --eval runs read-only (main_nix_instantiate in
# nix-instantiate.cc), so the substitution goal of an output that is not
# valid refuses it before any cache is asked, an error that exits 1
# (PathSubstitutionGoal::init in substitution-goal.cc at 2.24.9,
# PathSubstitutionGoal::substitute at 2.36.0).
# Under substitute = false no substitution goal starts for a derivation's
# outputs, so the output is built, and its builder's failure exits 100
# (DerivationGoal::haveDerivation in derivation-goal.cc).  The derivation
# is written first, as a read-only evaluation does not write it.
readOnly=$(derivationOf read-only-failing 'exit 1')
instantiateBoth "$readOnly"
exits "the derivation written" 0
evalBoth "import ($readOnly)"
exits "a substitution refused" 1 "no write access to the Nix store"
evalBoth "import ($readOnly)" --no-substitute
exits "a build under --no-substitute" 100
withoutSubstitutes evalBoth "import ($readOnly)"
exits "a build under substitute = false" 100
withoutSubstitutes evalBoth "import ($readOnly)" --substitute
exits "a substitution refused under --substitute over substitute = false" 1 "no write access to the Nix store"
echo

echo "== a derivation's options of the wrong type =="
# From 2.27.0 upstream reads every option of a derivation as the goal for
# it starts, whatever substitute and always-allow-substitutes say and
# whether or not its outputs are valid, and from 2.34.0 it refuses a
# structured one of the wrong type in the words these rows look for, an
# error that exits 1; 2.24.9 reads allowSubstitutes only where a substitute
# could be used, so it finds this output valid.  The derivation is
# fixed-output, whose options evaluation does not read.  2.36.0 refuses it
# in the same words as its store registers it, and nova-nix's goal refuses
# it, as its store registers it unread.  A twin that sets no such option
# makes the output valid first, as a fixed output's path is the one its
# name and hash make.
if upstreamAtLeast 2.34.0; then
  optionsHash='outputHashMode = "flat"; outputHashAlgo = "sha256"; outputHash = "sha256-LXEWQrcmsEQBYnyp+6wy9chTD7GQPMTbAiWHF5IaSIE=";'
  buildBoth "$(derivationOf mistyped-option 'printf x > $out' "$optionsHash")"
  exits "the output, built by a twin that sets no option" 0
  mistypedOption=$(derivationOf mistyped-option 'printf x > $out' "$optionsHash __structuredAttrs = true; allowSubstitutes = \"no\";")
  buildBoth "$mistypedOption"
  exits "a structured allowSubstitutes that is no Boolean, its output valid" 1 "Expected JSON value to be of type 'boolean' but it is of type 'string'"
  withoutSubstitutes buildBoth "$mistypedOption"
  exits "the same under substitute = false" 1 "Expected JSON value to be of type 'boolean' but it is of type 'string'"
fi
echo

echo "== a derivation whose input source the store does not hold =="
# Upstream's goal for a build substitutes each input source its store
# does not hold once the derivation's inputs are built: with substitute =
# false it stops with an error that exits 1; with no substituter that
# holds the source it fails the build as a dependency that failed, which
# exits 1; and with one that holds it, it builds.  2.24.9 words that
# failure otherwise, so its row runs from 2.29.0, whose words these are.
# Neither store registers a derivation without the sources it names, so
# each loses the source once the derivation is written: the source's row
# and the references to it are deleted from the store's database,
# upstream's by root, and its file is removed, which leaves the derivation
# valid.  Each build imports the derivation from its store.  nova-nix
# pushes the source to the cache first, as build-cases.sh pushes an
# output.
cache=$scratch/cache
sourceName=parity-status-$$-source
sourced=$(derivationOf sourced 'read -r line < $src; echo $line > $out' "src = builtins.toFile \"$sourceName\" \"source\";")
sourcedDrv=$("$nixInstantiate" --eval -E "($sourced).drvPath" | tr -d '"')
sourcePath=$("$nixInstantiate" --eval -E "($sourced).src" | tr -d '"')
# Delete the store path named by its base name from a database, with its
# references and the references to it, as the database of a store that
# lost it holds it.
forgetPath='
import sqlite3, sys
db = sqlite3.connect(sys.argv[1])
with db:
    (row,) = db.execute("select id from ValidPaths where path like ?", ("%/" + sys.argv[2],)).fetchone()
    db.execute("delete from Refs where referrer = ? or reference = ?", (row, row))
    db.execute("delete from ValidPaths where id = ?", (row,))
'
loseSource() {
  local base=${sourcePath##*/}
  sudo -n "$python" -I -c "$forgetPath" /nix/var/nix/db/db.sqlite "$base" 2>"$scratch/upstream.log" &&
    sudo -n rm -f "/nix/store/$base" 2>>"$scratch/upstream.log"
  upstreamStatus=$?
  "$python" -I -c "$forgetPath" "$scratch/store/.nova-nix/db.sqlite" "$base" 2>"$scratch/nova.log" &&
    rm -f "$scratch/store/$base" 2>>"$scratch/nova.log"
  novaStatus=$?
}
# Push the source from nova-nix's store to the cache, signed with a key
# made for the run, and set cacheConfig to the settings that read it, or
# report the row that cannot run without them.
cacheConfig=
pushSource() {
  local publicKey
  if "$novaBin" key generate-secret --key-name parity-status-1 >"$scratch/secret-key" 2>"$scratch/setup.log" &&
    publicKey=$("$novaBin" key convert-secret-to-public <"$scratch/secret-key" 2>"$scratch/setup.log") &&
    "$novaBin" push --store "$scratch/store" --cache "file://$cache" --secret-key-file "$scratch/secret-key" "${sourcePath##*/}" >/dev/null 2>"$scratch/setup.log"; then
    cacheConfig="substituters = file://$cache"$'\n'"trusted-public-keys = $publicKey"
  else
    checked=$((checked + 1))
    failures=$((failures + 1))
    printf '  DIFF  a build from a cache that holds the source: nova-nix did not push the source to the cache\n'
    sed 's/^/            /' "$scratch/setup.log"
    return 1
  fi
}
# Run a command with the cache's settings beside the script's, as
# withoutSubstitutes runs one with substitute = false.
fromCache() {
  local config="$config"$'\n'"$cacheConfig"
  "$@"
}
instantiateBoth "$sourced"
exits "the derivation written" 0
pushSource
pushed=$?
loseSource
exits "the source lost from both stores" 0
withoutSubstitutes buildBoth "import $sourcedDrv"
exits "a build under substitute = false" 1 "does not exist, and substitution is disabled"
if upstreamAtLeast 2.29.0; then
  buildBoth "import $sourcedDrv"
  exits "a build with no substituter" 1 "Reason: 1 dependency failed."
fi
if [ "$pushed" -eq 0 ]; then
  fromCache buildBoth "import $sourcedDrv"
  exits "a build from a cache that holds the source" 0
fi
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
