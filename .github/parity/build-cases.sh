#!/usr/bin/env bash
# Build derivations with nova-nix's `build` and upstream's `nix-build`, one
# at a time, and compare what each makes of it: both must build it, to the
# same store path with the same contents, or both must refuse it, and each
# must say the same of the builds it starts.
#
# The rows hold the systems a machine runs besides its own, extra-platforms:
# its default, which on x86_64 Linux, where the parity workflow runs, has
# i686-linux and each x86-64 level libcpuid gives the processor, and what a
# value makes of that.  The builder is /bin/sh whatever system a row names,
# so a row fails only where the system is refused.  Three more have the
# builder write what the kernel holds it to, which must be the same from
# both.  Two more, from 2.30.0, build from a cache that nova-nix pushes
# outputs to: an output whose closure the cache holds whole, which both
# must take from it, and one whose input the cache lacks, which both must
# build rather than take the one pushed.
#
# The rows of a dry run compare what both say with --dry-run of one
# derivation to build, of several, and, from 2.33.0, of each output the cache
# holds: the same lines on stderr, and nothing built, downloaded or linked.
#
# nova-nix gets a store of its own, as in drvpath-cases.sh, and upstream
# builds through its daemon, which takes extra-platforms, substituters and
# trusted-public-keys from a trusted user alone.  Only the cache's rows name
# a substituter, so every other row is built and not looked for.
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

# Whether both said the same of the builds they started: a line as each one's
# builder runs, and none for a derivation refused before.
saidAlike() {
  cmp -s <(grep "^building '" "$scratch/upstream.log") <(grep "^building '" "$scratch/nova.log")
}

differs() {
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "$label"
  printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstreamPath"
  sed 's/^/            /' "$scratch/upstream.log"
  printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$novaPath"
  sed 's/^/            /' "$scratch/nova.log"
}

# A label, a system, a setting under which both must build, saying so alike,
# and, when it is not the usual one, the builder's script.
builds() {
  buildBoth "$@"
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && saidAlike &&
    [ "${upstreamPath##*/}" = "${novaPath##*/}" ] && cmp -s "$upstreamPath" "$novaPath"; then
    printf '  ok    %s\n' "$label"
  else
    differs
  fi
}

# A label, a setting, a name and an expression whose derivations' names
# start with it, none of whose outputs either has: both must say the same,
# and all of it on stderr, of what building it would take, and neither may
# link anything.  nova-nix's store may gain the derivations and the lock
# files it keeps beside its paths, and nothing else.
plans() {
  label=$1
  local config=$2 name=$3 expr=$4
  local link=$scratch/dry-result
  local made
  checked=$((checked + 1))
  upstreamPath=$(NIX_CONFIG=$config nix-build --dry-run -o "$link" -E "$expr" 2>"$scratch/upstream.log")
  upstreamStatus=$?
  novaPath=$(NIX_CONFIG=$config "$novaBin" build --dry-run -o "$link" --store "$scratch/store" --expr "$expr" 2>"$scratch/nova.log")
  novaStatus=$?
  made=$(find "$scratch/store" -maxdepth 1 -name "*-$name*" ! -name '*.drv' ! -name '*.lock')
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -z "$upstreamPath$novaPath$made" ] &&
    [ ! -L "$link" ] && [ -s "$scratch/upstream.log" ] && cmp -s "$scratch/upstream.log" "$scratch/nova.log"; then
    printf '  ok    %s\n' "$label"
  else
    differs
    rm -f "$link"
  fi
}

# A label, a system and a setting under which both must refuse to build,
# each naming the system and neither saying it builds.
refuses() {
  buildBoth "$@"
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] && saidAlike &&
    grep -qF "$system" "$scratch/upstream.log" && grep -qF "$system" "$scratch/nova.log"; then
    printf '  ok    %s\n' "$label"
  else
    differs
  fi
}

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-build --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# The cache of the rows of an output a cache holds: a directory nova-nix
# pushes each row's closure to, signed with a key made for the run, and the
# settings that substitute from it and trust that key.
cache=$scratch/cache
cacheConfig=

# Make the key that signs the cache and the settings that read it, or
# report the row that cannot run without them.
makeCacheKey() {
  local publicKey
  if "$novaBin" key generate-secret --key-name parity-build-1 >"$scratch/secret-key" 2>"$scratch/setup.log" &&
    publicKey=$("$novaBin" key convert-secret-to-public <"$scratch/secret-key" 2>"$scratch/setup.log"); then
    cacheConfig="substituters = file://$cache${newline}trusted-public-keys = $publicKey"
  else
    checked=$((checked + 1))
    failures=$((failures + 1))
    printf '  DIFF  the key that signs the cache: nova-nix did not make it\n'
    sed 's/^/            /' "$scratch/setup.log"
    return 1
  fi
}

# Whether a path, given whether the cache held its closure whole or short,
# holds the bytes pushed exactly when the closure was whole.
heldAsPushed() {
  [ -e "$3" ] || return 1
  if cmp -s "$2" "$3"; then [ "$1" = whole ]; else [ "$1" = short ]; fi
}

# A label, and whether the cache holds the closure of a derivation's output
# whole or short of the input the output references: both must take the
# output pushed from a whole closure, and build the output again from a
# short one.  nova-nix builds the output and its input into a store of the
# row's own and pushes the two to the cache, and for a short closure
# removes the input's narinfo there.  Each row's derivations have names of
# their own, so what one row substitutes into upstream's store does not
# make another row's output valid.  The output's builder writes a UUID the
# kernel gives it, so an output built again differs from the one pushed.
# Both must make the output at the path pushed.  Before they do, and from
# 2.33.0, which writes sizes as nova-nix does, both must say the same of
# what it would take.
fromCache() {
  local row=$1
  local closure=$2
  local name="parity-build-$$-$checked"
  # $out, $uuid and ${input} are the builders' and the evaluator's, not the
  # shell's.
  # shellcheck disable=SC2016
  local expr='let input = derivation { name = "'$name'-input"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo input > $out" ]; }; in derivation { name = "'$name'"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "read -r uuid < /proc/sys/kernel/random/uuid; echo ${input} $uuid > $out" ]; }'
  local pushed=$scratch/pushed-$checked
  local pushedPath input
  label=$row
  checked=$((checked + 1))
  if ! {
    pushedPath=$(NIX_CONFIG="substituters =" "$novaBin" build --no-out-link --store "$pushed" --expr "$expr" | tail -n1) &&
      "$novaBin" push --store "$pushed" --cache "file://$cache" --secret-key-file "$scratch/secret-key" "${pushedPath##*/}" >/dev/null &&
      set -- "$pushed"/*-"$name"-input && [ "$#" -eq 1 ] &&
      input=${1##*/} &&
      { [ "$closure" = whole ] || rm "$cache/${input%%-*}.narinfo"; }
  } 2>"$scratch/setup.log"; then
    failures=$((failures + 1))
    printf '  DIFF  %s: nova-nix did not push the closure to the cache\n' "$label"
    sed 's/^/            /' "$scratch/setup.log"
    return 1
  fi
  if upstreamAtLeast 2.33.0; then
    plans "$row: a dry run" "$cacheConfig" "$name" "$expr"
    label=$row
  fi
  upstreamPath=$(NIX_CONFIG=$cacheConfig nix-build --no-out-link -E "$expr" 2>"$scratch/upstream.log")
  upstreamStatus=$?
  novaPath=$(NIX_CONFIG=$cacheConfig "$novaBin" build --no-out-link --store "$scratch/store" --expr "$expr" 2>"$scratch/nova.log")
  novaStatus=$?
  novaPath=$(printf '%s\n' "$novaPath" | tail -n1)
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] &&
    [ "${upstreamPath##*/}" = "${pushedPath##*/}" ] && [ "${novaPath##*/}" = "${pushedPath##*/}" ] &&
    heldAsPushed "$closure" "$pushedPath" "$upstreamPath" && heldAsPushed "$closure" "$pushedPath" "$novaPath"; then
    printf '  ok    %s\n' "$label"
  else
    differs
    return 1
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

echo "== what a dry run says a build would take =="
dryName=parity-dry-$$
dryAttrs='system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "exit 1" ];'
plans "one derivation to build" "substituters =" "$dryName-one" 'derivation { name = "'$dryName'-one"; '"$dryAttrs"' }'
# ${name} is the evaluator's, not the shell's.
# shellcheck disable=SC2016
plans "several to build, each after those it depends on" "substituters =" "$dryName-many" 'let
  recipe = name: inputs: derivation { name = "'$dryName'-many-${name}"; inherit inputs; '"$dryAttrs"' };
  low = recipe "low" [ ];
  middle = recipe "middle" [ low ];
  other = recipe "other" [ ];
in recipe "top" [ other middle low ]'
echo

if upstreamAtLeast 2.30.0; then
  echo "== an output a cache holds, short of what it references =="
  # A closure the cache holds whole comes first, and both must take it from
  # the cache, which shows that both read the cache and trust its key; the
  # closure short of its input is not checked otherwise, since a cache that
  # is never read would have both build it too.  For that one upstream's
  # goal for the output ends for want of a substitute for what it
  # references, and the derivation builds once its input is built, without
  # asking the cache again.  Releases before 2.30.0 substitute the output
  # once the input is built, so the rows start there.
  shortRow="an output the cache holds short of its input is built after the input"
  if makeCacheKey && fromCache "an output the cache holds whole is taken from it" whole; then
    fromCache "$shortRow" short
  else
    checked=$((checked + 1))
    failures=$((failures + 1))
    printf '  DIFF  %s: not run, since the cache was not shown to be read by both\n' "$shortRow"
  fi
  echo
fi

echo "== what a builder is held to =="
# Whether it can gain privileges, whether its system calls are filtered, and
# its personality, read with nothing but the shell, since the sandbox's has
# no other program.
# shellcheck disable=SC2016
writesProtections='while read -r name value; do case $name in NoNewPrivs:|Seccomp:) echo $name $value ;; esac; done < /proc/self/status > $out; read -r personality < /proc/self/personality; echo $personality >> $out'
builds "a builder for the machine's own system" x86_64-linux "" "$writesProtections"
builds "a builder for a 32-bit system" i686-linux "" "$writesProtections"
# Whether its soft limit on open files is its hard limit, with both
# commands started under a soft limit of 256.  Upstream's builder inherits
# the limits of its daemon, whose service sets the soft limit to the hard
# one, and nova-nix raises its own soft limit to its hard limit as it
# starts, so the soft limit a command starts under reaches neither builder.
# shellcheck disable=SC2016
writesFileLimit='soft=$(ulimit -S -n); hard=$(ulimit -H -n); if [ $soft = $hard ]; then echo at the hard limit; else echo $soft under $hard; fi > $out'
startingFileLimit=$(ulimit -S -n)
ulimit -S -n 256
builds "a builder's soft limit on open files, under a command started with a lower one" x86_64-linux "" "$writesFileLimit"
ulimit -S -n "$startingFileLimit"
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
