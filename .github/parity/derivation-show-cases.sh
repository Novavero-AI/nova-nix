#!/usr/bin/env bash
# Compare nova-nix's `derivation show` against upstream Nix's for every case
# in a case file (derivation-show-cases.txt beside this script unless one is
# named).
#
# Each case line is a label, any flags the case takes, and an expression for
# a derivation; `pkgs` is bound to the nixpkgs tree in NIXPKGS for
# x86_64-linux with no user config or overlays.  Both commands evaluate
# purely unless a case gives --impure, which is what reading the search path
# takes.  Both print the JSON of the derivation twice: alone, in the layout a
# pipe gets, and with --recursive and --pretty.  Both evaluate read-write, so
# each writes the derivation and its closure to its store, and both then
# print the derivation a third time, read back from the store by its path,
# with --recursive and --pretty.  Their stdout must match byte for byte, and
# both must exit 0.
#
# A case that takes --refused is run once, with its other flags, and both
# commands must fail with the same final line of stderr, the message the
# error ends in, whatever trace comes before it.
#
# Both run from the case file's directory, so a relative path in an
# expression names the same file for each.  NOVA_NIX_BIN names the executable
# under test; nix comes from PATH, with the nix-command feature that
# `nix derivation show` needs.  Portable to bash 3.2, which is what macOS
# ships: no mapfile, no associative arrays, no EPOCHREALTIME (the time
# keyword measures instead).
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
nixpkgs=${NIXPKGS:?set NIXPKGS to the nixpkgs tree both commands read}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
caseFile=${1:-$repoRoot/.github/parity/derivation-show-cases.txt}
if [ ! -r "$caseFile" ]; then
  echo "cannot read the case file $caseFile" >&2
  exit 2
fi
caseDir=$(cd "$(dirname "$caseFile")" && pwd)
if ! command -v nix >/dev/null 2>&1; then
  echo "nix is not on PATH; this script needs a real Nix to diff against" >&2
  exit 1
fi

# nova-nix gets a store of its own, as in drvpath-cases.sh: /nix/store
# belongs to the Nix daemon, and store paths keep the logical /nix/store
# prefix either way.  Both get a fresh cache directory, so a fetch is a fetch
# and never a hit left behind by an earlier run.
scratch=$(mktemp -d) || exit 1
trap 'rm -rf "$scratch"' EXIT
export XDG_CACHE_HOME="$scratch/cache"
mkdir -p "$scratch/store"
# No case substitutes anything, so neither command is given a cache, and a
# path a case needs valid that no cache has is refused without the network.
NIX_CONFIG="${NIX_CONFIG:+$NIX_CONFIG$'\n'}substituters ="
export NIX_CONFIG

pkgsBinding='pkgs = import <nixpkgs> { system = "x86_64-linux"; config = { }; overlays = [ ]; };'

TIMEFORMAT=%R

# Run one command from the case directory, its stdout and stderr to files,
# and print the wall-clock seconds it took.  Returns the command's status.
timed() {
  local outFile=$1
  local errFile=$2
  shift 2
  { time (cd "$caseDir" && "$@" </dev/null >"$outFile" 2>"$errFile"); } 2>&1
}

# What went wrong in a run that differs: the last lines of stderr for a run
# that failed, and for two runs that both printed, the first byte where
# stdout differs with 120 bytes of each side from there.
explain() {
  local upStatus=$1
  local novaStatus=$2
  local offset start
  if [ "$upStatus" -ne 0 ]; then
    printf '      upstream exit %s\n%s\n' "$upStatus" "$(tail -n 20 "$scratch/up.err" | sed 's/^/        /')"
  fi
  if [ "$novaStatus" -ne 0 ]; then
    printf '      nova-nix exit %s\n%s\n' "$novaStatus" "$(tail -n 20 "$scratch/nova.err" | sed 's/^/        /')"
  fi
  if [ "$upStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ]; then
    # cmp prints "FILE FILE differ: byte N, line M", where BSD's says char
    # for byte; when one file is the start of the other it says EOF instead,
    # and the offset stays empty.
    offset=$(cmp "$scratch/up.out" "$scratch/nova.out" 2>&1 | sed -n 's/.*differ: [a-z]* \([0-9][0-9]*\).*/\1/p')
    printf '      first difference at byte %s of %s (upstream) and %s (nova-nix)\n' \
      "${offset:-?}" "$(wc -c <"$scratch/up.out" | tr -d ' ')" "$(wc -c <"$scratch/nova.out" | tr -d ' ')"
    if [ -n "$offset" ]; then
      start=$((offset > 60 ? offset - 60 : 1))
      printf '        upstream: %s\n' "$(tail -c +"$start" "$scratch/up.out" | head -c 120 | tr '\n' ' ')"
      printf '        nova-nix: %s\n' "$(tail -c +"$start" "$scratch/nova.out" | head -c 120 | tr '\n' ' ')"
    fi
  fi
}

rowFormat='%-14s %-10s %9s %9s  %-6s %s\n'
checked=0
failures=0

echo "upstream: $(nix --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo "nixpkgs:  $nixpkgs"
echo
# shellcheck disable=SC2059 # the format is the table's, defined once above
printf "$rowFormat" case scope upstream nova-nix result bytes

# One comparison: the case's label, a name for the scope, the case's
# expression, and the flags both commands take.
compare() {
  local label=$1
  local scope=$2
  local expr=$3
  local wrapped="let $pkgsBinding in ($expr)"
  local upSecs upStatus novaSecs novaStatus
  shift 3
  checked=$((checked + 1))

  upSecs=$(timed "$scratch/up.out" "$scratch/up.err" \
    nix derivation show --extra-experimental-features nix-command \
    -I "nixpkgs=$nixpkgs" "$@" --expr "$wrapped")
  upStatus=$?
  novaSecs=$(timed "$scratch/nova.out" "$scratch/nova.err" \
    "$novaBin" derivation show --store "$scratch/store" \
    -I "nixpkgs=$nixpkgs" -I "nix=$repoRoot/data/nix" "$@" --expr "$wrapped")
  novaStatus=$?

  # An empty stdout is a failure of either side, not agreement.
  if [ "$upStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -s "$scratch/up.out" ] && cmp -s "$scratch/up.out" "$scratch/nova.out"; then
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" "$scope" "${upSecs}s" "${novaSecs}s" ok "$(wc -c <"$scratch/up.out" | tr -d ' ')"
  else
    failures=$((failures + 1))
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" "$scope" "${upSecs}s" "${novaSecs}s" DIFF "$expr"
    explain "$upStatus" "$novaStatus"
    if [ "${GITHUB_ACTIONS:-}" = true ]; then
      echo "::error title=derivation show mismatch::nova-nix and upstream Nix disagree on case '$label' ($scope)"
    fi
  fi
}

# One comparison of a derivation read back from the store by its path: the
# case's label and the derivation's base name, which both evaluating runs
# wrote to their stores with its closure.  Upstream's store is the one its
# nix opens, whose store directory is /nix/store, and nova-nix's is its own,
# as in compare.
compareStored() {
  local label=$1
  local name=$2
  local upSecs upStatus novaSecs novaStatus
  checked=$((checked + 1))

  upSecs=$(timed "$scratch/up.out" "$scratch/up.err" \
    nix derivation show --extra-experimental-features nix-command \
    --recursive --pretty "/nix/store/$name")
  upStatus=$?
  novaSecs=$(timed "$scratch/nova.out" "$scratch/nova.err" \
    "$novaBin" derivation show --store "$scratch/store" \
    --recursive --pretty "$scratch/store/$name")
  novaStatus=$?

  if [ "$upStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -s "$scratch/up.out" ] && cmp -s "$scratch/up.out" "$scratch/nova.out"; then
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" stored "${upSecs}s" "${novaSecs}s" ok "$(wc -c <"$scratch/up.out" | tr -d ' ')"
  else
    failures=$((failures + 1))
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" stored "${upSecs}s" "${novaSecs}s" DIFF "$name"
    explain "$upStatus" "$novaStatus"
    if [ "${GITHUB_ACTIONS:-}" = true ]; then
      echo "::error title=derivation show mismatch::nova-nix and upstream Nix disagree on case '$label' (stored)"
    fi
  fi
}

# The message an error ends in: the last non-empty line of a stderr file,
# without its indentation.
lastLine() {
  grep -v '^[[:space:]]*$' "$1" | tail -n 1 | sed 's/^[[:space:]]*//'
}

# One refusal: the case's label and expression, which both commands must
# fail on, ending in the same message, and the flags both take.
compareRefusal() {
  local label=$1
  local expr=$2
  local wrapped="let $pkgsBinding in ($expr)"
  local upSecs upStatus upMessage novaSecs novaStatus novaMessage
  shift 2
  checked=$((checked + 1))

  upSecs=$(timed "$scratch/up.out" "$scratch/up.err" \
    nix derivation show --extra-experimental-features nix-command \
    -I "nixpkgs=$nixpkgs" "$@" --expr "$wrapped")
  upStatus=$?
  novaSecs=$(timed "$scratch/nova.out" "$scratch/nova.err" \
    "$novaBin" derivation show --store "$scratch/store" \
    -I "nixpkgs=$nixpkgs" -I "nix=$repoRoot/data/nix" "$@" --expr "$wrapped")
  novaStatus=$?
  upMessage=$(lastLine "$scratch/up.err")
  novaMessage=$(lastLine "$scratch/nova.err")

  if [ "$upStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] && [ -n "$upMessage" ] && [ "$upMessage" = "$novaMessage" ]; then
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" refused "${upSecs}s" "${novaSecs}s" ok "${upMessage}"
  else
    failures=$((failures + 1))
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" refused "${upSecs}s" "${novaSecs}s" DIFF "$expr"
    printf '      upstream exit %s: %s\n' "$upStatus" "$upMessage"
    printf '      nova-nix exit %s: %s\n' "$novaStatus" "$novaMessage"
    if [ "${GITHUB_ACTIONS:-}" = true ]; then
      echo "::error title=derivation show mismatch::nova-nix and upstream Nix disagree on the refusal in case '$label'"
    fi
  fi
}

# The text without the whitespace before it.
trimLeft() {
  printf '%s' "${1#"${1%%[![:space:]]*}"}"
}

# The || clause keeps a last line that has no newline.
while read -r label rest <&3 || [ -n "$label" ]; do
  case "$label" in
    '' | '#'*) continue ;;
  esac
  # The words after the label that begin with -- are the case's flags, and
  # the rest is its expression.  The array is expanded with the + form below
  # because bash 3.2 treats an empty one as unset under set -u.
  flags=()
  refused=
  expr=$rest
  while :; do
    case "$expr" in
      '--refused '*)
        refused=1
        expr=$(trimLeft "${expr#--refused }")
        ;;
      '--'*' '*)
        flags+=("${expr%% *}")
        expr=$(trimLeft "${expr#* }")
        ;;
      *) break ;;
    esac
  done
  if [ -z "$expr" ]; then
    echo "$caseFile: case '$label' has no expression" >&2
    exit 2
  fi
  if [ -n "$refused" ]; then
    compareRefusal "$label" "$expr" ${flags[@]+"${flags[@]}"}
  else
    compare "$label" alone "$expr" ${flags[@]+"${flags[@]}"}
    # The one derivation upstream printed alone, by its base name, which is
    # the first member of the document's derivations.
    stored=$(sed -n 's/^{"derivations":{"\([^"]*\.drv\)".*/\1/p' "$scratch/up.out")
    compare "$label" closure "$expr" --recursive --pretty ${flags[@]+"${flags[@]}"}
    if [ -n "$stored" ]; then
      compareStored "$label" "$stored"
    fi
  fi
done 3<"$caseFile"

echo
printf '%d compared, %d differing\n' "$checked" "$failures"
if [ "$checked" -eq 0 ]; then
  echo "$caseFile holds no cases, so nothing was compared" >&2
  exit 2
fi
[ "$failures" -eq 0 ]
