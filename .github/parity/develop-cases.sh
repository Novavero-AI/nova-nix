#!/usr/bin/env bash
# Compare what nova-nix's `print-dev-env` and `develop` make of a derivation
# with what upstream Nix's make of it.
#
# develop.nix beside this script holds three derivations over nixpkgs'
# stdenv, one with structured attributes and one for i686-linux.  For each,
# both sides capture the build environment, which is the derivation's own
# builder running get-env.sh after the stdenv's setup, so each side's
# builder, and not only its develop, is in the comparison.  Upstream
# captures through its daemon, as a user runs it.  nova-nix captures in a
# mount namespace with a scratch directory bound over /nix, as
# profile-cases.sh runs it: its store is /nix/store, so a builder from
# cache.nixos.org runs where its libraries are, and no store path is
# rewritten into another directory's.  Each side then reads the capture it
# built six ways, and the two readings must be the same bytes:
#
#   json    `print-dev-env --json`: every variable, with whether bash
#           exports it and whether it is a string, an array or an
#           associative array, every function and, under structured
#           attributes, the two files the builder read.  That is the
#           environment the builder had, as bash held it.
#   script  `print-dev-env`: the bash script that sets that environment
#           again, which is where the variables the shell keeps are left
#           out, each value is quoted, and each output moves to a directory.
#   shell   `develop --ignore-env --keep-env-var PATH --command env -0`:
#           the environment of the shell once its rcfile has run, sorted,
#           which holds what the script exported and what the shell added.
#           Only exported variables reach a command, so the script's text
#           covers the arrays and functions the shell keeps to itself.
#   machine `develop --command uname -m`: what the shell's programs take
#           the machine for, which follows the derivation's system.
#   tmpdir  `develop --command uname -m` with TMPDIR a directory the side
#           may make one in but not read, so the directory it makes there
#           for the structured attributes' files cannot be removed: upstream
#           never removes it once its shell has started, and the shell runs.
#   ignored `print-dev-env` with TMPDIR a directory the side may make one
#           in but not read, so the directory it makes there cannot be
#           removed: a failure upstream reports as an error it ignores,
#           printing the script all the same.  Each side must print one
#           `error (ignored): ` line, the same: both name the TMPDIR, its
#           links resolved, as the directory they could not open.
#
# What is not compared byte for byte is rewritten first, the same way on
# both sides, and only in these three ways:
#
#   - The build directory.  Upstream's daemon builds in a sandbox that shows
#     the builder /build.  nova-nix finds no sandbox helper beside the
#     executable this job built, so it builds unsandboxed, after a warning,
#     in a directory under its state directory.  Each side's own
#     NIX_BUILD_TOP, read from its json output, becomes /build wherever it
#     appears, so the two sides must still agree that TMPDIR, TMP, TEMP,
#     TEMPDIR and the structured attributes' files are under it, and on
#     everything else, HOME, TERM and NIX_LOG_FD included: upstream's
#     builder sets each of those whether or not it is sandboxed.
#   - The directory of the structured attributes' files, which both sides
#     name after a process id and a counter: nix-dev-env-PID-N for
#     print-dev-env and nix-develop-PID-N for develop.  Both make it under
#     their TMPDIR, which is the same directory for both sides.
#   - The directory the script makes with `mktemp -d -t nix-shell.XXXXXX`,
#     whose last six characters are random.
#
# Nothing else varies between two runs: the capture's output paths follow
# from its derivation, the working directory is the same for both, and
# bash's own variables that change are left out of the capture by
# get-env.sh or have a type it writes no value for.
#
# A DIFF row shows the two views of the output that differ, upstream's
# first: one line per variable or function for json, the text for script
# and ignored, one line per variable for shell, the machine for machine and
# tmpdir.
#
# NOVA_NIX_BIN names the executable under test and NIXPKGS the nixpkgs tree
# both read; nix comes from PATH, with the nix-command feature that
# `nix develop` needs.  Linux only: nova-nix's side needs passwordless sudo,
# unshare and setpriv for its namespace, and the comparison needs GNU sort's
# -z, jq and perl.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

# The PATH each side's shell starts with, and so the one it is kept: the
# shell is the first bash on it.
shellPath=/usr/local/bin:/usr/bin:/bin
# The attributes of develop.nix.
attrs=(plain structured i686)

# Run one command from the working directory with its standard input
# closed, keeping its standard output, standard error and status as
# DIR/NAME.out, DIR/NAME.err and DIR/NAME.status.
runTo() {
  local dir=$1 name=$2
  shift 2
  printf '  running %s\n' "${dir##*/} $name"
  (cd "$work" && "$@" </dev/null >"$dir/$name.out" 2>"$dir/$name.err")
  echo "$?" >"$dir/$name.status"
}

# nova-nix's side, run in the namespace by the part below this one, as this
# user: each attribute in each form.
if [ "${1:-}" = "--nova-side" ]; then
  scratch=$2
  novaBin=$3
  repoRoot=$4
  nixpkgs=$5
  work=$scratch/work
  for attr in "${attrs[@]}"; do
    target=("$repoRoot/.github/parity/develop.nix" -A "$attr" -I "nixpkgs=$nixpkgs")
    runTo "$scratch/nova" "$attr.json" "$novaBin" print-dev-env "${target[@]}" --json
    runTo "$scratch/nova" "$attr.script" "$novaBin" print-dev-env "${target[@]}"
    runTo "$scratch/nova" "$attr.shell" "$novaBin" develop "${target[@]}" \
      --ignore-env --keep-env-var PATH --command env -0
    runTo "$scratch/nova" "$attr.machine" "$novaBin" develop "${target[@]}" --command uname -m
    runTo "$scratch/nova" "$attr.ignored" env TMPDIR="$scratch/unreadable" "$novaBin" print-dev-env "${target[@]}"
    runTo "$scratch/nova" "$attr.tmpdir" env TMPDIR="$scratch/unreadable" "$novaBin" develop "${target[@]}" --command uname -m
  done
  exit 0
fi

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
nixpkgs=${NIXPKGS:?set NIXPKGS to the nixpkgs tree both programs read}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
for tool in nix jq perl sort sudo unshare setpriv; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done
sudo -n true 2>/dev/null || {
  echo "this script needs passwordless sudo to make a mount namespace" >&2
  exit 1
}
# The shell that runs nova-nix's side again is this one, found by its path
# since the namespace's environment holds only a PATH of its own.
bashBin=$BASH
# nix is run by its path, since the PATH it runs with is the shell's.
nixBin=$(command -v nix)

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable, and the TMPDIR of the ignored and tmpdir forms readable,
# before removing it.
scratch=$(mktemp -d) || exit 1
trap 'chmod u+r "$scratch/unreadable" 2>/dev/null; chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT
work=$scratch/work
mkdir "$work" "$scratch/upstream" "$scratch/nova" "$scratch/nova-root" \
  "$scratch/upstream-home" "$scratch/nova-home" "$scratch/nova-conf" "$scratch/tmp" "$scratch/unreadable"
chmod u-r "$scratch/unreadable"

echo "upstream: $("$nixBin" --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo "nixpkgs:  $nixpkgs"
echo

# Upstream's side, as the user the job runs as, through its daemon.  Each
# side is given the same TMPDIR, since upstream's keeps the runner's and
# nova-nix's starts with none.
upstreamIn() {
  local tmp=$1
  shift
  env PATH="$shellPath" HOME="$scratch/upstream-home" XDG_CACHE_HOME="$scratch/upstream-home/cache" \
    TMPDIR="$tmp" "$nixBin" --extra-experimental-features nix-command "$@"
}
upstream=(upstreamIn "$scratch/tmp")
for attr in "${attrs[@]}"; do
  target=(-I "nixpkgs=$nixpkgs" -f "$repoRoot/.github/parity/develop.nix" "$attr")
  runTo "$scratch/upstream" "$attr.json" "${upstream[@]}" print-dev-env "${target[@]}" --json
  runTo "$scratch/upstream" "$attr.script" "${upstream[@]}" print-dev-env "${target[@]}"
  runTo "$scratch/upstream" "$attr.shell" "${upstream[@]}" develop "${target[@]}" \
    --ignore-env --keep-env-var PATH --command env -0
  runTo "$scratch/upstream" "$attr.machine" "${upstream[@]}" develop "${target[@]}" --command uname -m
  runTo "$scratch/upstream" "$attr.ignored" upstreamIn "$scratch/unreadable" print-dev-env "${target[@]}"
  runTo "$scratch/upstream" "$attr.tmpdir" upstreamIn "$scratch/unreadable" develop "${target[@]}" --command uname -m
done

# nova-nix's side reads no nix.conf of the runner's, so its settings are
# nova-nix's own defaults, cache.nixos.org among them.  An executable run
# from dist-newstyle has no share/ beside it, so NIX_DATA_DIR names the
# bundled <nix/*> files and get-env.sh.
sudo -n unshare --mount --propagation private -- \
  sh -c 'root=$1; uid=$2; gid=$3; shift 3; mount --bind "$root" /nix && exec setpriv --reuid="$uid" --regid="$gid" --init-groups -- "$@"' \
  sh "$scratch/nova-root" "$(id -u)" "$(id -g)" \
  env -i PATH="$shellPath" HOME="$scratch/nova-home" XDG_CACHE_HOME="$scratch/nova-home/cache" TMPDIR="$scratch/tmp" \
  NIX_STATE_HOME="$scratch/nova-home/state" NIX_CONF_DIR="$scratch/nova-conf" \
  XDG_CONFIG_HOME="$scratch/nova-home/config" XDG_CONFIG_DIRS="$scratch/nova-conf" \
  NIX_DATA_DIR="$repoRoot/data" \
  "$bashBin" "$repoRoot/.github/parity/develop-cases.sh" --nova-side "$scratch" "$novaBin" "$repoRoot" "$nixpkgs" ||
  {
    echo "nova-nix's side failed in its mount namespace" >&2
    exit 1
  }
echo

# What a side's output is once the three rewrites the header lists are made,
# given the build directory the side's own json output names.  perl, since
# the shell form's output holds NUL bytes.
normalise() {
  BUILD_DIR=$1 perl -0777 -pe '
    s/\Q$ENV{BUILD_DIR}\E/\/build/g if length $ENV{BUILD_DIR};
    s{/nix-(dev-env|develop)-[0-9]+-[0-9]+/}{/nix-$1-PID-N/}g;
    s{/nix-shell\.[A-Za-z0-9]{6}(?![A-Za-z0-9])}{/nix-shell.XXXXXX}g;
  '
}

# The build directory a side's json output names, or nothing.
buildDirectory() {
  jq -r '.variables.NIX_BUILD_TOP.value // empty' "$1" 2>/dev/null
}

# What a view of an output shows: for json, a line for each variable,
# function and file, with the value as JSON; for script, the text; for
# shell, a line for each variable.  An output that is not what the form
# prints is shown as it is.
viewJson() {
  jq -r '
    (.variables // {} | to_entries | sort_by(.key)[] | "variable \(.key) \(.value.type) \(.value.value | tojson)"),
    (.bashFunctions // {} | to_entries | sort_by(.key)[] | "function \(.key) \(.value | tojson)"),
    (.structuredAttrs // {} | to_entries | sort_by(.key)[] | "structuredAttrs \(.key) \(.value | tojson)")
  ' "$1" 2>/dev/null || cat "$1"
}
viewScript() { cat "$1"; }
viewShell() { tr '\0' '\n' <"$1"; }
viewMachine() { cat "$1"; }

rowFormat='%-12s %-8s %s\n'
checked=0
failures=0

# Report a row that differs, with the lines of why.
differs() {
  local attr=$1 form=$2
  failures=$((failures + 1))
  # shellcheck disable=SC2059 # the format is the table's, defined once above
  printf "$rowFormat" "$attr" "$form" DIFF
  if [ "${GITHUB_ACTIONS:-}" = true ]; then
    echo "::error title=develop mismatch::nova-nix and upstream Nix disagree on the $form of '$attr'"
  fi
}

# A side's status, and the end of what it printed to standard error.
failedWith() {
  local side=$1 base=$2
  printf '      %s exit %s\n' "$side" "$(cat "$base.status" 2>/dev/null || echo '?')"
  tail -n 20 "$base.err" 2>/dev/null | sed 's/^/        /'
}

# One comparison: an attribute and a form, whose view function shows where
# the two normalised outputs differ.
compareForm() {
  local attr=$1 form=$2 view=$3
  local upBase=$scratch/upstream/$attr.$form novaBase=$scratch/nova/$attr.$form
  local upDir novaDir
  checked=$((checked + 1))

  # An empty output is a failure of either side, not agreement.
  if [ "$(cat "$upBase.status" 2>/dev/null)" != 0 ] || [ "$(cat "$novaBase.status" 2>/dev/null)" != 0 ] ||
    [ ! -s "$upBase.out" ] || [ ! -s "$novaBase.out" ]; then
    differs "$attr" "$form"
    failedWith upstream "$upBase"
    failedWith nova-nix "$novaBase"
    return
  fi
  if [ "$form" = ignored ] && { [ "$(grep -c '^error (ignored): ' "$upBase.err")" != 1 ] ||
    [ "$(grep '^error (ignored): ' "$upBase.err")" != "$(grep '^error (ignored): ' "$novaBase.err")" ]; }; then
    differs "$attr" "$form"
    failedWith upstream "$upBase"
    failedWith nova-nix "$novaBase"
    return
  fi

  upDir=$(buildDirectory "$scratch/upstream/$attr.json.out")
  novaDir=$(buildDirectory "$scratch/nova/$attr.json.out")
  normalise "$upDir" <"$upBase.out" >"$upBase.normal"
  normalise "$novaDir" <"$novaBase.out" >"$novaBase.normal"
  # The order bash lists an environment in is not compared.
  if [ "$form" = shell ]; then
    LC_ALL=C sort -z <"$upBase.normal" >"$upBase.sorted" && mv "$upBase.sorted" "$upBase.normal"
    LC_ALL=C sort -z <"$novaBase.normal" >"$novaBase.sorted" && mv "$novaBase.sorted" "$novaBase.normal"
  fi

  if cmp -s "$upBase.normal" "$novaBase.normal"; then
    # shellcheck disable=SC2059
    printf "$rowFormat" "$attr" "$form" "ok  $(wc -c <"$upBase.normal" | tr -d ' ') bytes"
    return
  fi
  differs "$attr" "$form"
  "$view" "$upBase.normal" >"$upBase.view"
  "$view" "$novaBase.normal" >"$novaBase.view"
  if cmp -s "$upBase.view" "$novaBase.view"; then
    # The same variables and functions, written another way.
    printf '      the same content, laid out differently: first difference at byte %s\n' \
      "$(cmp "$upBase.normal" "$novaBase.normal" 2>&1 | sed -n 's/.*differ: [a-z]* \([0-9][0-9]*\).*/\1/p')"
  else
    # Each line cut, since a function's body is one line.
    diff -u --label upstream --label nova-nix "$upBase.view" "$novaBase.view" | cut -c1-300 | head -n 80
  fi
}

echo "upstream and nova-nix, each reading the environment it captured:"
# shellcheck disable=SC2059
printf "$rowFormat" attribute form result
for attr in "${attrs[@]}"; do
  compareForm "$attr" json viewJson
  compareForm "$attr" script viewScript
  compareForm "$attr" shell viewShell
  compareForm "$attr" machine viewMachine
  compareForm "$attr" ignored viewScript
  compareForm "$attr" tmpdir viewMachine
done

echo
printf '%d compared, %d differing\n' "$checked" "$failures"
if [ "$checked" -eq 0 ]; then
  echo "no case was compared" >&2
  exit 2
fi
[ "$failures" -eq 0 ]
