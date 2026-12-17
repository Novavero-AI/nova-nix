#!/usr/bin/env bash
# Build derivations with nova-nix's `build` and upstream's `nix-build`, one
# at a time, and compare what each makes of it: both must build it, to the
# same store path with the same contents, or both must refuse it.
#
# The rows hold the systems a machine runs besides its own, extra-platforms:
# its default, which on x86_64 Linux, where the parity workflow runs, has
# i686-linux and each x86-64 level libcpuid gives the processor, and what a
# value makes of that.  The builder is /bin/sh whatever system a row names,
# so a row fails only where the system is refused.  Two more have the builder
# write what the kernel holds it to, which must be the same from both.
#
# nova-nix gets a store of its own, as in drvpath-cases.sh, and upstream
# builds through its daemon, which takes extra-platforms from a trusted user
# alone.  No substituter is named, so a row is built and not looked for.
#
# NOVA_NIX_BIN names the executable under test; nix-build comes from PATH.
# Portable to bash 3.2, which is what macOS ships: no mapfile, no associative
# arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
if ! command -v nix-build >/dev/null 2>&1; then
  echo "nix-build is not on PATH; this script needs a real Nix to diff against" >&2
  exit 1
fi

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it.
scratch=$(mktemp -d) || exit 1
trap 'chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT
mkdir "$scratch/store"

checked=0
failures=0
newline=$'\n'

# What a builder writes unless its row says otherwise.  $out is the
# builder's, not the shell's.
# shellcheck disable=SC2016
writesBuilt='echo built > $out'

# Build a derivation for a system under a setting with both, whose builder
# runs a script, which holds no double quote.  Each row's derivation has a
# name of its own, so no row finds its output built, and the run's as well,
# so no row finds it in upstream's store from a run before.
buildBoth() {
  label=$1
  system=$2
  local config="substituters =$newline$3"
  local script=${4:-$writesBuilt}
  local name="parity-build-$$-$checked"
  local expr='derivation { name = "'$name'"; system = "'$system'"; builder = "/bin/sh"; args = [ "-c" "'$script'" ]; }'
  checked=$((checked + 1))
  upstreamPath=$(NIX_CONFIG=$config nix-build --no-out-link -E "$expr" 2>"$scratch/upstream.log")
  upstreamStatus=$?
  novaPath=$(NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$scratch/store" --expr "$expr" 2>"$scratch/nova.log")
  novaStatus=$?
  novaPath=$(printf '%s\n' "$novaPath" | tail -n1)
}

differs() {
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "$label"
  printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstreamPath"
  sed 's/^/            /' "$scratch/upstream.log"
  printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$novaPath"
  sed 's/^/            /' "$scratch/nova.log"
}

# A label, a system, a setting under which both must build and, when it is
# not the usual one, the builder's script.
builds() {
  buildBoth "$@"
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] &&
    [ "${upstreamPath##*/}" = "${novaPath##*/}" ] && cmp -s "$upstreamPath" "$novaPath"; then
    printf '  ok    %s\n' "$label"
  else
    differs
  fi
}

# A label, a system and a setting under which both must refuse to build,
# each naming the system.
refuses() {
  buildBoth "$@"
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] &&
    grep -qF "$system" "$scratch/upstream.log" && grep -qF "$system" "$scratch/nova.log"; then
    printf '  ok    %s\n' "$label"
  else
    differs
  fi
}

echo "upstream: $(nix-build --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

echo "== the systems a machine runs besides its own =="
refuses "a system nothing names" parity-none ""
builds "a system extra-platforms names" parity-none "extra-platforms = parity-none"
builds "one of several" parity-none "extra-platforms = parity-other parity-none"
builds "a system extra-extra-platforms names" parity-none "extra-extra-platforms = parity-none"
builds "the default's" i686-linux ""
refuses "the default's, which a value replaces" i686-linux "extra-platforms = parity-none"
refuses "the default's, which an empty value replaces" i686-linux "extra-platforms ="
builds "the default's, which extra-extra-platforms adds to" i686-linux "extra-extra-platforms = parity-none"
# libcpuid gives every processor a runner has x86-64-v2.
builds "an x86-64 level libcpuid gives the processor" x86_64-v2-linux ""
refuses "an x86-64 level, which a value replaces" x86_64-v2-linux "extra-platforms = parity-none"
echo

echo "== what a builder is held to =="
# Whether it can gain privileges, whether its system calls are filtered, and
# its personality, read with nothing but the shell, since the sandbox's has
# no other program.
# shellcheck disable=SC2016
writesProtections='while read -r name value; do case $name in NoNewPrivs:|Seccomp:) echo $name $value ;; esac; done < /proc/self/status > $out; read -r personality < /proc/self/personality; echo $personality >> $out'
builds "a builder for the machine's own system" x86_64-linux "" "$writesProtections"
builds "a builder for a 32-bit system" i686-linux "" "$writesProtections"
echo

# Build a derivation whose requiredSystemFeatures attribute asks for the
# feature given, on the machine's own system so the build is refused
# only for the feature and not for the system.  Both nova-nix and
# upstream refuse the build under upstream's 'missing system features'
# block ('reject' in src/libstore/build/derivation-building-goal.cc at
# 2.36.0); both logs name the required feature.
buildFeature() {
  label=$1
  local required=$2
  local config=$3
  local name="parity-build-$$-$checked"
  # shellcheck disable=SC2016
  local expr='derivation { name = "'$name'"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo built > $out" ]; requiredSystemFeatures = [ "'$required'" ]; }'
  checked=$((checked + 1))
  upstreamPath=$(NIX_CONFIG=$config nix-build --no-out-link -E "$expr" 2>"$scratch/upstream.log")
  upstreamStatus=$?
  novaPath=$(NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$scratch/store" --expr "$expr" 2>"$scratch/nova.log")
  novaStatus=$?
  novaPath=$(printf '%s\n' "$novaPath" | tail -n1)
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] &&
    grep -qF "$required" "$scratch/upstream.log" && grep -qF "$required" "$scratch/nova.log"; then
    printf '  ok    %s\n' "$label"
  else
    system=$required
    differs
  fi
}

echo "== the features a machine advertises =="
buildFeature "a feature nothing advertises is required" parity-none-feature ""
echo

# Both upstream and nova-nix refuse every local build when max-jobs = 0
# with upstream's 'local builds are disabled (max-jobs = 0)' block, and
# both logs name 'max-jobs'.
buildDisabled() {
  label=$1
  local name="parity-build-$$-$checked"
  # shellcheck disable=SC2016
  local expr='derivation { name = "'$name'"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo built > $out" ]; }'
  local config="max-jobs = 0"
  checked=$((checked + 1))
  upstreamPath=$(NIX_CONFIG=$config nix-build --no-out-link -E "$expr" 2>"$scratch/upstream.log")
  upstreamStatus=$?
  novaPath=$(NIX_CONFIG=$config "$novaBin" build --no-out-link --store "$scratch/store" --expr "$expr" 2>"$scratch/nova.log")
  novaStatus=$?
  novaPath=$(printf '%s\n' "$novaPath" | tail -n1)
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] &&
    grep -qF "max-jobs" "$scratch/upstream.log" && grep -qF "max-jobs" "$scratch/nova.log"; then
    printf '  ok    %s\n' "$label"
  else
    system=max-jobs
    differs
  fi
}

echo "== local builds disabled =="
buildDisabled "max-jobs = 0 refuses every local build"
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
