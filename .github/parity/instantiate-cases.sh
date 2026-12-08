#!/usr/bin/env bash
# Compare what nova-nix's `instantiate` prints with what upstream's
# `nix-instantiate` prints, for every case in a case file
# (instantiate-cases.txt beside this script unless one is named).
#
# Each case line is a label, optionally -A and an attribute path, and an
# expression.  Both commands write the derivations the expression holds to
# a store and print a line for each: the path of its .drv, which hashes the
# recipe and so every input derivation it names, and !NAME after the path
# for an output other than out.  Their stdout must match line for line, and
# both must exit 0 having printed.  Neither is given --add-root, so each
# warns on stderr that nothing roots what it wrote; that is not compared,
# and no link is made.
#
# nova-nix gets a store of its own, as in drvpath-cases.sh: /nix/store
# belongs to the Nix daemon.  It prints the path of a .drv in that
# directory, which is compared as the same name in /nix/store, the path
# upstream prints.
#
# NOVA_NIX_BIN names the executable under test; nix-instantiate comes from
# PATH.  Portable to bash 3.2, which is what macOS ships: no mapfile, no
# associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
caseFile=${1:-$repoRoot/.github/parity/instantiate-cases.txt}
if [ ! -r "$caseFile" ]; then
  echo "cannot read the case file $caseFile" >&2
  exit 2
fi
if ! command -v nix-instantiate >/dev/null 2>&1; then
  echo "nix-instantiate is not on PATH; this script needs a real Nix to diff against" >&2
  exit 1
fi

# The scratch directory under the spelling nova-nix prints its paths in,
# which resolves symlinks.
scratch=$(mktemp -d) || exit 1
trap 'rm -rf "$scratch"' EXIT
scratch=$(cd "$scratch" && pwd -P) || exit 1
mkdir "$scratch/store"

# The text without the whitespace before it.
trimLeft() {
  printf '%s' "${1#"${1%%[![:space:]]*}"}"
}

# nova-nix's lines as upstream's: a path in nova-nix's store directory is
# the same name in /nix/store.
logical() {
  local line
  while IFS= read -r line || [ -n "$line" ]; do
    case "$line" in
      "$scratch/store/"*) printf '/nix/store/%s\n' "${line#"$scratch/store/"}" ;;
      *) printf '%s\n' "$line" ;;
    esac
  done
}

# The stdout of a run, or the last lines of its stderr when it failed.
describe() {
  local status=$1
  local outFile=$2
  local errFile=$3
  if [ "$status" -eq 0 ]; then
    cat "$outFile"
  else
    tail -n 20 "$errFile"
  fi
}

rowFormat='%-14s %-6s %s\n'
checked=0
failures=0

echo "upstream: $(nix-instantiate --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo
# shellcheck disable=SC2059 # the format is the table's, defined once above
printf "$rowFormat" case result lines

# The || clause keeps a last line that has no newline.
while read -r label rest <&3 || [ -n "$label" ]; do
  case "$label" in
    '' | '#'*) continue ;;
  esac
  args=()
  expr=$rest
  case "$expr" in
    '-A '*)
      expr=$(trimLeft "${expr#-A }")
      args+=(-A "${expr%% *}")
      expr=$(trimLeft "${expr#* }")
      ;;
  esac
  if [ -z "$expr" ]; then
    echo "$caseFile: case '$label' has no expression" >&2
    exit 2
  fi
  args+=(--expr "$expr")
  checked=$((checked + 1))

  nix-instantiate "${args[@]}" </dev/null >"$scratch/up.out" 2>"$scratch/up.err"
  upStatus=$?
  "$novaBin" instantiate --store "$scratch/store" --nix-path "nix=$repoRoot/data/nix" "${args[@]}" \
    </dev/null >"$scratch/nova.raw" 2>"$scratch/nova.err"
  novaStatus=$?
  logical <"$scratch/nova.raw" >"$scratch/nova.out"

  upstream=$(describe "$upStatus" "$scratch/up.out" "$scratch/up.err")
  nova=$(describe "$novaStatus" "$scratch/nova.out" "$scratch/nova.err")
  # An empty stdout is a failure of either side, not agreement.
  if [ "$upStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ -s "$scratch/up.out" ] && [ "$upstream" = "$nova" ]; then
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" ok "$(wc -l <"$scratch/up.out" | tr -d ' ')"
  else
    failures=$((failures + 1))
    # shellcheck disable=SC2059
    printf "$rowFormat" "$label" DIFF "$expr"
    printf '      upstream (exit %s)\n%s\n' "$upStatus" "$(printf '%s\n' "$upstream" | sed 's/^/        /')"
    printf '      nova-nix (exit %s)\n%s\n' "$novaStatus" "$(printf '%s\n' "$nova" | sed 's/^/        /')"
    if [ "${GITHUB_ACTIONS:-}" = true ]; then
      echo "::error title=instantiate mismatch::nova-nix and upstream Nix disagree on case '$label'"
    fi
  fi
done 3<"$caseFile"

echo
printf '%d checked, %d differing\n' "$checked" "$failures"
if [ "$checked" -eq 0 ]; then
  echo "$caseFile holds no cases, so nothing was compared" >&2
  exit 2
fi
[ "$failures" -eq 0 ]
