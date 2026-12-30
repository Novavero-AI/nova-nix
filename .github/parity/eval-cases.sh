#!/usr/bin/env bash
# Diff nova-nix's evaluation against upstream Nix's, one expression at a time.
#
# The drvPath cases beside this prove the two agree on whole closures.  What
# they cannot do is say WHERE inside one a disagreement lives.  This runs a
# small set of expressions through both evaluators and names the ones that
# differ, so a divergence arrives as the expression that demonstrates it.
#
# NOVA_NIX_BIN names the executable under test; nix-instantiate comes from
# PATH, and is compared at upstream's default show-trace and experimental
# features, as the parity workflow configures it, so a local run wants a
# nix.conf that changes neither.  Portable to bash 3.2, which is what macOS
# ships: no mapfile, no associative arrays.  The rows of a GitHub flake
# fetch it from github.com.
#
# No set -e: a mismatch is the output, not a reason to stop before the rest
# of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
if ! command -v nix-instantiate >/dev/null 2>&1; then
  echo "nix-instantiate is not on PATH; this script needs a real Nix to diff against" >&2
  exit 1
fi

# A tree, because path literals are only interesting relative to something.
# Both evaluators run with this as the working directory, so an absolute
# path in one output is the same absolute path in the other.
# nova-nix's store under it holds read-only trees, so the cleanup makes it
# writable before removing it, and a directory a section left unsearchable
# searchable and one it left unreadable readable first.  What checkValue's
# evaluators print on stderr is kept apart, outside the tree.  A section
# that runs a nova-nix daemon names its process in daemonPid while it
# runs, and one that runs a server in serverPid, so each stops with the
# script.
fixture=$(mktemp -d)
streams=$(mktemp -d)
daemonPid=""
serverPid=""
trap '[ -z "$daemonPid" ] || kill "$daemonPid" 2>/dev/null; [ -z "$serverPid" ] || kill "$serverPid" 2>/dev/null; chmod u+x "$fixture/locked" 2>/dev/null; chmod u+r "$fixture/unreadable" 2>/dev/null; chmod -R u+w "$fixture" 2>/dev/null; rm -rf "$fixture" "$streams"' EXIT
mkdir -p "$fixture/sub"
printf 'outer\n' >"$fixture/data.txt"
printf 'inner\n' >"$fixture/sub/data.txt"
printf 'q\n' >"$fixture/sub/useq.nix"
printf './data.txt\n' >"$fixture/sub/inner.nix"
printf '{ p = ./data.txt; }\n' >"$fixture/sub/attrs.nix"
printf 'p: p\n' >"$fixture/sub/id.nix"
printf 'builtins.readFile q\n' >"$fixture/sub/readq.nix"
printf '[ true null ]\n' >"$fixture/usetrue.nix"
printf '[ (1 - 2) (-3) (2 * 3) (6 / 2) (1 < 2) (1 > 2) ]\n' >"$fixture/operators.nix"
# A position names a file: an expression given on the command line has none.
printf 'let s = { a = 1; }; in s // { b = 2; }\n' >"$fixture/layered.nix"
# Indented strings whose whitespace upstream strips.  Tabs and
# newlines are printf escapes so each fixture's exact bytes are visible.
printf "''\n\n        ''\n" >"$fixture/ind-blank-then-spaces.nix"
printf "''\n   ''\n" >"$fixture/ind-spaces-only.nix"
printf "''   ''\n" >"$fixture/ind-spaces-same-line.nix"
printf "''\n  a\n\n    ''\n" >"$fixture/ind-closer-spaces.nix"
printf "''\n  \${\"v\"}\n   ''\n" >"$fixture/ind-closer-after-interp.nix"
printf "''\n\t\ta\n\t\tb\n''\n" >"$fixture/ind-tabs.nix"
printf "''   \n  a\n''\n" >"$fixture/ind-opener-spaces.nix"
# A string holding a byte that is not UTF-8, and a name past ASCII.
printf 'a\374b' >"$fixture/latin1.txt"
printf '\303\251' >"$fixture/e-acute.txt"
# A file named like a bundled expression, which findFile answers from a search
# path entry before the bundled one.
printf '{ }\n' >"$fixture/fetchurl.nix"
# What --xml gives a position to: attributes and functions written in a file.
printf '{ a = 1;\n  f = x: x;\n  g = { b, c ? 2 }: b;\n  h = args@{ d }: d;\n  n = { e = 3; };\n}\n' >"$fixture/located.nix"
# The positions a file gives: __curPos, and the position of an attribute.
printf '\n  __curPos\n' >"$fixture/curpos.nix"
printf 'builtins.unsafeGetAttrPos "a" {\n  a = 1;\n}\n' >"$fixture/attrpos.nix"
printf '{ a\n, b ? 1\n}@args: a\n' >"$fixture/formals.nix"
# A function written after a character past ASCII, whose column counts bytes.
printf 'let a = "\303\251"; in x: x\n' >"$fixture/lambda-after-e-acute.nix"

# Outputs are compared byte for byte, markers included: this evaluator
# prints an unforced element and a function with the markers upstream's
# printAmbiguous uses (<CODE>, <LAMBDA>, <PRIMOP>, <PRIMOP-APP>).
checked=0
failures=0

# Count a row and print its verdict: ok when both evaluators succeeded and
# printed the same, the expression and each side's exit and output when
# not, returning 1.
verdict() {
  checked=$((checked + 1))
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ "$upstream" = "$nova" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstream"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$nova"
    return 1
  fi
}

# The flags both evaluators are given, the output flags (--json, --xml,
# --raw, --no-location, --strict), --read-write-mode and -A, for the row a
# withFlags call runs.  They are split into words where they are used.
evalFlags=""
withFlags() {
  local evalFlags=$1
  shift
  "$@"
}

# An expression both evaluators must print the same for, stderr included.
check() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  upstream=$(cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" -E "$expr" 2>&1)
  upstreamStatus=$?
  # shellcheck disable=SC2086
  nova=$(cd "$fixture" && "$novaBin" eval $evalFlags ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>&1)
  novaStatus=$?
  verdict
}

# check for an expression both evaluators read from standard input, given
# `-` in place of a file: both must exit with the same status and print the
# same, stderr included, so a refusal is compared whole.
checkStdin() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  upstream=$(cd "$fixture" && printf '%s' "$expr" | nix-instantiate --eval -I "nix=$repoRoot/data/nix" - 2>&1)
  upstreamStatus=$?
  nova=$(cd "$fixture" && printf '%s' "$expr" | "$novaBin" eval ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" - 2>&1)
  novaStatus=$?
  if [ "$novaStatus" -eq "$upstreamStatus" ] && [ "$upstream" = "$nova" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstream"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$nova"
  fi
}

# check with none of the colour variables upstream's logger reads set but
# those given, each as NAME=VALUE (shouldANSI in terminal.cc at 2.36.0).
checkColoured() {
  label=$1
  settings=$2
  expr=$3
  # shellcheck disable=SC2086
  upstream=$(cd "$fixture" && env -u NO_COLOR -u NOCOLOR -u CLICOLOR_FORCE -u FORCE_COLOR $settings nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" 2>&1)
  upstreamStatus=$?
  # shellcheck disable=SC2086
  nova=$(cd "$fixture" && env -u NO_COLOR -u NOCOLOR -u CLICOLOR_FORCE -u FORCE_COLOR $settings "$novaBin" eval ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>&1)
  novaStatus=$?
  verdict
}

# An expression both evaluators must give the same value for, compared on
# stdout alone, for a row about the value where upstream also reports its
# own progress on stderr: a fetch that unpacks into its Git cache says so,
# and nova-nix has no such cache.  What each printed on stderr is shown
# when the row differs.
checkValue() {
  label=$1
  expr=$2
  upstream=$(cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" 2>"$streams/upstream")
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>"$streams/nova")
  novaStatus=$?
  verdict || {
    printf '          upstream stderr  %s\n' "$(cat "$streams/upstream")"
    printf '          nova-nix stderr  %s\n' "$(cat "$streams/nova")"
  }
}

# checkValue for a row where each evaluator must also print one line that
# starts `error (ignored): `, as upstream reports a temporary it cannot
# remove; what follows on that line is not compared.
checkIgnoredOnce() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  upstream=$(cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" 2>"$streams/upstream")
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>"$streams/nova")
  novaStatus=$?
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && [ "$upstream" = "$nova" ] &&
    [ "$(grep -c '^error (ignored): ' "$streams/upstream")" = 1 ] && [ "$(grep -c '^error (ignored): ' "$streams/nova")" = 1 ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstream"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$nova"
    printf '          upstream stderr  %s\n' "$(cat "$streams/upstream")"
    printf '          nova-nix stderr  %s\n' "$(cat "$streams/nova")"
  fi
}

# The bytes both evaluators write on stdout for an expression, compared
# exactly: both must succeed.  A command substitution drops the newlines
# that end its output, and whether a trailing newline is written is what
# --raw is about, so the output is kept in files and compared as they are.
checkBytes() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" -E "$expr" >"$streams/upstream.out" 2>"$streams/upstream.err")
  upstreamStatus=$?
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" --expr "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  bytesVerdict
}

# checkBytes for a file in the fixture, which gives its attributes and
# functions a position that names it.
checkFileBytes() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" "$expr" >"$streams/upstream.out" 2>"$streams/upstream.err")
  upstreamStatus=$?
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  bytesVerdict
}

# checkBytes for an expression both evaluators fail on: they must exit with
# the same status, a failure, and leave the same bytes on stdout, which is
# the part of the output written before the failure.
checkPartialBytes() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" -E "$expr" >"$streams/upstream.out" 2>"$streams/upstream.err")
  upstreamStatus=$?
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" --expr "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  checked=$((checked + 1))
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -eq "$upstreamStatus" ] && cmp -s "$streams/upstream.out" "$streams/nova.out"; then
    printf '  ok    %s\n' "$label"
  else
    bytesDiff
  fi
}

# An expression both evaluators must refuse with the same status and the
# same report on stderr, byte for byte, the position and the lines of
# source under it included.  For a failure that carries no line of
# context, whose report holds nothing show-trace changes.
refusedReport() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" -E "$expr" >"$streams/upstream.out" 2>"$streams/upstream.err")
  upstreamStatus=$?
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" --expr "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  reportVerdict
}

# refusedReport for a file in the fixture, which the report names.
refusedFileReport() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" "$expr" >"$streams/upstream.out" 2>"$streams/upstream.err")
  upstreamStatus=$?
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  reportVerdict
}

# refusedReport for an import of a file with an undefined variable in it,
# from the report's message on.  Above the report upstream prints a line of
# context, with its position and source lines, for each builtin call the
# failure passes through, the import's among them, which nova-nix does not
# print, and indents the message's line under them; the lines below the
# message are nova-nix's.  Where upstream prints no such message, its whole
# stderr is shown.
refusedImportReport() {
  label=$1
  expr=$2
  # shellcheck disable=SC2086
  (cd "$fixture" && nix-instantiate --eval $evalFlags -I "nix=$repoRoot/data/nix" -E "$expr" >"$streams/upstream.out" 2>"$streams/upstream.whole")
  upstreamStatus=$?
  awk 'reported { print; next } /^ *error: undefined variable / { sub(/^ +/, ""); print; reported = 1 }' "$streams/upstream.whole" >"$streams/upstream.err"
  [ -s "$streams/upstream.err" ] || cp "$streams/upstream.whole" "$streams/upstream.err"
  # shellcheck disable=SC2086
  (cd "$fixture" && "$novaBin" eval $evalFlags -I "nix=$repoRoot/data/nix" --expr "$expr" >"$streams/nova.out" 2>"$streams/nova.err")
  novaStatus=$?
  reportVerdict
}

# Count a row of refusedReport and print its verdict, each side's report
# with its control characters spelled out and its end marked when the two
# differ.
reportVerdict() {
  checked=$((checked + 1))
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -eq "$upstreamStatus" ] && cmp -s "$streams/upstream.err" "$streams/nova.err"; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s<end>\n' "$upstreamStatus" "$(cat -v "$streams/upstream.err")"
    printf '          nova-nix    (exit %s) %s<end>\n' "$novaStatus" "$(cat -v "$streams/nova.err")"
  fi
}

# Count a row of checkBytes and print its verdict.
bytesVerdict() {
  checked=$((checked + 1))
  if [ "$upstreamStatus" -eq 0 ] && [ "$novaStatus" -eq 0 ] && cmp -s "$streams/upstream.out" "$streams/nova.out"; then
    printf '  ok    %s\n' "$label"
  else
    bytesDiff
  fi
}

# Count a differing row of bytes, showing each side's output with its
# control characters spelled out and its end marked.
bytesDiff() {
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "$label"
  printf '          expression  %s\n' "$expr"
  printf '          upstream    (exit %s) %s<end>\n' "$upstreamStatus" "$(cat -v "$streams/upstream.out")"
  printf '          upstream stderr  %s\n' "$(cat "$streams/upstream.err")"
  printf '          nova-nix    (exit %s) %s<end>\n' "$novaStatus" "$(cat -v "$streams/nova.out")"
  printf '          nova-nix stderr  %s\n' "$(cat "$streams/nova.err")"
}

# An expression both evaluators must refuse, where what upstream says is not
# compared.
refusedByBoth() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  upstream=$(cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" 2>&1)
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>&1)
  novaStatus=$?
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstream"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$nova"
  fi
}

# The lines of the input that end in the text given.
endingIn() {
  awk -v suffix="$1" 'length($0) >= length(suffix) && substr($0, length($0) - length(suffix) + 1) == suffix'
}

# The final line of an evaluator's output, unindented.
finalLine() {
  printf '%s\n' "$1" | tail -n1 | sed 's/^ *//'
}

# The line of an evaluator's output that states its error: the last that
# starts with `error: ` once unindented.
messageLine() {
  printf '%s\n' "$1" | sed 's/^ *//' | grep '^error: ' | tail -n1
}

# The lines of the input that are an evaluator's lines of context, in order
# and unindented: each starts with an ellipsis (printTrace in error.cc),
# spelled here by the bytes of U+2026.
ellipsis=$'\342\200\246'
contextLines() {
  sed 's/^ *//' | grep "^$ellipsis "
}

# An expression both evaluators must refuse, on the same final line.  What
# comes before it is upstream's trace, which nova-nix reproduces only for
# the lines that have no position: given a marker, the line ending in it
# must be in upstream's output and the same in nova-nix's.
refused() {
  refusedOn finalLine "$@"
}

# refused, where the two exit with the same status too: for a failure upstream
# gives a status of its own, as it gives one of a hash 102.
refusedWithStatus() {
  failuresBefore=$failures
  refused "$@"
  if [ "$failures" -eq "$failuresBefore" ] && [ "$upstreamStatus" -ne "$novaStatus" ]; then
    failures=$((failures + 1))
    printf '  DIFF  %s: the exit status\n' "$1"
    printf '          upstream    exit %s\n' "$upstreamStatus"
    printf '          nova-nix    exit %s\n' "$novaStatus"
  fi
}

# An expression both evaluators must refuse with the same message, where
# upstream reports the error at a position: it follows the message with the
# source there and any suggestion, of which nova-nix prints the source
# only under an undefined variable and an error raised while parsing
# (refusedReport, unparsedLines), and some reports carry lines of context
# nova-nix does not print.  A marker is checked as refused checks it.
refusedAtPosition() {
  refusedOn messageLine "$@"
}

# refused and refusedAtPosition, the first argument naming the function
# that picks the line the two outputs must agree on.  Upstream runs with
# show-trace off, its default, as the parity workflow configures it: under
# show-trace upstream adds a line of context for each function call a
# failure passes through, and nova-nix has no show-trace.  Each evaluator
# reads the store a caller names in upstreamStore and novaStore, and its
# default store when none is named.
refusedOn() {
  if [ -n "${4-}" ]; then
    refusedComparing "$1" "$2" "$3" endingIn " $4"
  else
    refusedComparing "$1" "$2" "$3"
  fi
}

# An expression both evaluators must refuse with the same message, under
# the same lines of context in the same order, of which there is at least
# one.  For a failure whose every line upstream prints nova-nix prints too:
# it passes through no builtin's call, whose line nova-nix does not print,
# and has no more lines than upstream prints before it cuts a trace short.
refusedUnderLines() {
  refusedComparing messageLine "$1" "$2" contextLines
}

# The run and the comparison refusedOn and refusedUnderLines share.  Both
# evaluators must refuse the expression and agree on the line the function
# named first picks from an output.  What follows the expression is a
# filter and its arguments: given one, the lines of an output it keeps must
# be the same from both, and upstream's must have one.
refusedComparing() {
  pick=$1
  label=$2
  expr=$3
  shift 3
  checked=$((checked + 1))
  # shellcheck disable=SC2086
  upstream=$(cd "$fixture" && nix-instantiate --eval $evalFlags ${upstreamStore:+--store "$upstreamStore"} -I "nix=$repoRoot/data/nix" -E "$expr" 2>&1)
  upstreamStatus=$?
  # shellcheck disable=SC2086
  nova=$(cd "$fixture" && "$novaBin" eval $evalFlags ${novaStore:+--store "$novaStore"} -I "nix=$repoRoot/data/nix" --expr "$expr" 2>&1)
  novaStatus=$?
  upstreamError=$("$pick" "$upstream")
  novaError=$("$pick" "$nova")
  upstreamContext=""
  novaContext=""
  if [ $# -gt 0 ]; then
    upstreamContext=$(printf '%s\n' "$upstream" | "$@")
    novaContext=$(printf '%s\n' "$nova" | "$@")
  fi
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] && [ -n "$upstreamError" ] && [ "$upstreamError" = "$novaError" ] &&
    [ "$upstreamContext" = "$novaContext" ] && { [ $# -eq 0 ] || [ -n "$upstreamContext" ]; }; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstreamError"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$novaError"
    if [ $# -gt 0 ]; then
      printf '          upstream    context %s\n' "$upstreamContext"
      printf '          nova-nix    context %s\n' "$novaContext"
    fi
  fi
}

# An expression both evaluators must refuse to parse, at the same line and
# column.  The two word a syntax error differently, so only its place is
# compared, which both print as "at <origin>:LINE:COLUMN:" under the
# message (error.cc).
unparsed() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  upstream=$(cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" 2>&1)
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval -I "nix=$repoRoot/data/nix" --expr "$expr" 2>&1)
  novaStatus=$?
  placeVerdict
}

# unparsed for a file in the fixture, for source no command line can hold:
# a NUL byte.
unparsedFile() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  refusingFile "$expr"
  placeVerdict
}

# Run both evaluators on a file in the fixture, keeping each one's exit and
# output without the NUL bytes its lines of source may hold, which a
# command substitution would drop with a warning.
refusingFile() {
  upstream=$(cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" "$1" 2>&1 | tr -d '\000')
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval -I "nix=$repoRoot/data/nix" "$1" 2>&1 | tr -d '\000')
  novaStatus=$?
}

# The line and column of an evaluator's output that its failure is at,
# which both print as "at <origin>:LINE:COLUMN:" under the message
# (error.cc).
placeIn() {
  printf '%s\n' "$1" | sed -n 's/^ *at [^ ]*:\([0-9][0-9]*\):\([0-9][0-9]*\):$/\1:\2/p' | head -n1
}

# Count a row of unparsed and print its verdict: both evaluators must fail
# at the same place.
placeVerdict() {
  upstreamAt=$(placeIn "$upstream")
  novaAt=$(placeIn "$nova")
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] && [ -n "$upstreamAt" ] && [ "$upstreamAt" = "$novaAt" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) at %s: %s\n' "$upstreamStatus" "$upstreamAt" "$(printf '%s\n' "$upstream" | head -n1)"
    printf '          nova-nix    (exit %s) at %s: %s\n' "$novaStatus" "$novaAt" "$(printf '%s\n' "$nova" | head -n1)"
  fi
}

# nova-nix's store for one call.
withNovaStore() {
  local novaStore="$fixture/nova-store"
  "$@"
}

# An expression both evaluators must refuse to parse, with the same lines
# after the message, byte for byte: the position and the lines of source
# under it (printPosMaybe in error.cc).  The two word a syntax error
# differently, so the message is not compared; a refusal both word the same
# is compared whole (refusedReport).
unparsedLines() {
  label=$1
  expr=$2
  (cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" -E "$expr" >"$streams/upstream.out" 2>"$streams/upstream.whole")
  upstreamStatus=$?
  (cd "$fixture" && "$novaBin" eval -I "nix=$repoRoot/data/nix" --expr "$expr" >"$streams/nova.out" 2>"$streams/nova.whole")
  novaStatus=$?
  linesVerdict
}

# unparsedLines for a file in the fixture, which the position names.
unparsedFileLines() {
  label=$1
  expr=$2
  (cd "$fixture" && nix-instantiate --eval -I "nix=$repoRoot/data/nix" "$expr" >"$streams/upstream.out" 2>"$streams/upstream.whole")
  upstreamStatus=$?
  (cd "$fixture" && "$novaBin" eval -I "nix=$repoRoot/data/nix" "$expr" >"$streams/nova.out" 2>"$streams/nova.whole")
  novaStatus=$?
  linesVerdict
}

# The lines of a report after the line that states its error: the last
# that starts with `error: ` once unindented.  Above that line upstream
# prints a line of context for each builtin call the failure passes
# through, an import's among them, which nova-nix does not print.
linesAfterMessage() {
  awk '/^ *error: / { message = NR } { line[NR] = $0 } END { for (i = message + 1; i <= NR; i++) print line[i] }' "$1"
}

# Count a row of unparsedLines and print its verdict: ok when both failed
# with the same status and upstream's lines after its message, of which it
# has some, are nova-nix's.  Each side's whole report is shown, its control
# characters spelled out and its end marked, when the two differ.
linesVerdict() {
  linesAfterMessage "$streams/upstream.whole" >"$streams/upstream.err"
  linesAfterMessage "$streams/nova.whole" >"$streams/nova.err"
  checked=$((checked + 1))
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -eq "$upstreamStatus" ] && [ -s "$streams/upstream.err" ] && cmp -s "$streams/upstream.err" "$streams/nova.err"; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          expression  %s\n' "$expr"
    printf '          upstream    (exit %s) %s<end>\n' "$upstreamStatus" "$(cat -v "$streams/upstream.whole")"
    printf '          nova-nix    (exit %s) %s<end>\n' "$novaStatus" "$(cat -v "$streams/nova.whole")"
  fi
}

# A file in the fixture both evaluators must refuse with the same message
# at the same place, for a failure worded as upstream words it whose source
# no command line can hold.
refusedFileAtPosition() {
  label=$1
  expr=$2
  checked=$((checked + 1))
  refusingFile "$expr"
  upstreamError="$(messageLine "$upstream") at $(placeIn "$upstream")"
  novaError="$(messageLine "$nova") at $(placeIn "$nova")"
  if [ "$upstreamStatus" -ne 0 ] && [ "$novaStatus" -ne 0 ] && [ -n "$(messageLine "$upstream")" ] && [ "$upstreamError" = "$novaError" ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    printf '          file        %s\n' "$expr"
    printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$upstreamError"
    printf '          nova-nix    (exit %s) %s\n' "$novaStatus" "$novaError"
  fi
}

# A setting added to whatever NIX_CONFIG already holds, for one call.
newline=$'\n'
withConfig() {
  local NIX_CONFIG="${NIX_CONFIG:+$NIX_CONFIG$newline}$1"
  export NIX_CONFIG
  shift
  "$@"
}

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-instantiate --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

echo "fixture: $fixture"
echo "upstream: $(nix-instantiate --version 2>&1 | head -n1)"
echo

echo "== where a path literal resolves =="
check "literal in an imported file" 'import ./sub/inner.nix'
check "literal deferred in an imported attrset" '(import ./sub/attrs.nix).p'
check "literal passed into an import" '(import ./sub/id.nix) ./data.txt'
check "literal forced inside scopedImport" 'builtins.scopedImport { q = ./data.txt; } ./sub/useq.nix'
check "literal read through scopedImport" 'builtins.scopedImport { q = ./data.txt; } ./sub/readq.nix'
check "literal against the working directory" './data.txt'
echo

echo "== how the text of a path with an interpolation is read =="
# Upstream's lexer cuts the text into tokens at a slash that no name
# follows.  A path that ends in a slash is refused at the character that
# ends it, and at its last token where the input ends with it.  The rows
# marked coverage hold however the text is cut.
# shellcheck disable=SC2016
unparsed "a slash ending a path after an interpolation, at the space" './sub/${"x"}/a/ '
# shellcheck disable=SC2016
unparsed "two slashes ending a path after an interpolation, at the space" './sub/${"x"}/a// '
# shellcheck disable=SC2016
unparsed "a slash ending a path in a list, at the bracket" '[ ./sub/${"x"}/a/]'
unparsed "a slash ending a plain path, at the space" './sub/ '
unparsed "two slashes ending the input, at the second" './sub//'
unparsed "two slashes ending a plain path, at the space" './sub// '
# Coverage.
# shellcheck disable=SC2016
check "two slashes after an interpolation" './sub/${"x"}//data.txt'
# shellcheck disable=SC2016
check "two slashes before the first interpolation" './sub//${"data.txt"}'
# shellcheck disable=SC2016
refusedAtPosition "a slash ending a path after an interpolation" './sub/${"x"}/a/ '
# shellcheck disable=SC2016
unparsed "a slash ending the input after an interpolation, at the last token" './sub/${"x"}/a/'
unparsed "a slash ending the input, at the path" './sub/'
echo

echo "== what a NUL byte in the source reads as =="
# Outside a string or a comment upstream's scanner returns a NUL as the
# token it is, zero, which bison reads as end of file (lexer.l), and it
# places an unexpected end of file past the NUL.  From 2.26.0 a string
# that holds one is refused at the token of its text that holds it, its
# text quoted with each NUL as U+2400 (unescapeStr and the IND_STR rule);
# a NUL a backslash escapes is kept, and 2.24 cut a string at its first.
printf 'let\n  a = \000 1;\nin a\n' >"$fixture/nul-in-let.nix"
printf '1\000garbage "\n' >"$fixture/nul-after-value.nix"
printf '# \000\n/* \000 */ 2\n' >"$fixture/nul-in-comments.nix"
# Each ${ is Nix's.
# shellcheck disable=SC2016
printf './sub/${"data.txt"}\000' >"$fixture/nul-after-path.nix"
# shellcheck disable=SC2016
printf '"a${"c"}b\000d"\n' >"$fixture/nul-in-string.nix"
printf "''\n  a\000b''\n" >"$fixture/nul-in-indented.nix"
printf '"a\000b' >"$fixture/nul-in-unclosed-string.nix"
printf '"a\\\000b"\n' >"$fixture/nul-escaped.nix"
unparsedFile "a NUL where the parse needs more ends the input, past the NUL" nul-in-let.nix
checkFileBytes "a NUL after a value ends the input, whatever follows" nul-after-value.nix
checkFileBytes "a NUL in a comment is the comment's" nul-in-comments.nix
checkFileBytes "a NUL after a path's interpolation ends the path and the input" nul-after-path.nix
if upstreamAtLeast 2.26.0; then
  refusedFileAtPosition "a NUL in a string, at the text after an interpolation" nul-in-string.nix
  refusedFileAtPosition "a NUL in an indented string, at its text" nul-in-indented.nix
  refusedFileAtPosition "a NUL in a string the input ends in, before the end" nul-in-unclosed-string.nix
  checkFileBytes "a NUL a backslash escapes is the string's" nul-escaped.nix
fi
echo

echo "== what a block comment that is never closed reads as =="
# Upstream's comment rules match only a closed comment (lexer.l), so at an
# opener no close follows its scanner reads the slash as the token it is
# and the star as the next, and the parse fails at whichever of the two
# the grammar refuses, before anything after them is read.
unparsed "after an operand, at the star" '1 /* a'
unparsed "at the start, at the slash" '/* a'
unparsed "in a list, at the slash" '[ 1 /* ]'
unparsed "after a closed one, at the star" '1 /* a */ /* b'
unparsed "a quote after it that starts no token, at the star" "1 /* 'a"
unparsed "a string after it that is never closed, at the star" '1 /* "a'
echo

echo "== what baseNameOf makes of a trailing slash =="
check "baseNameOf drops one trailing slash, not every one" 'let v = [ (baseNameOf "a/") (baseNameOf "a//") (baseNameOf "/") (baseNameOf "/a/") ]; in builtins.deepSeq v v'
echo

echo "== what a value shows before it is forced =="
check "int literals in a list" '[ 1 2 3 ]'
check "float literals in a list" '[ 1.5 2.5 ]'
check "string literals in a list" '[ "a" "b" ]'
# A string the parser makes one value of is a value where it is held, an
# indented one too, and a concatenation is not, pieces of text alone
# included (ExprString::maybeThunk in eval.cc).
check "which strings in a list are values" "[ ''a'' ''a''\$b'' ''\${\"c\"}'' '''' ''  '' \"d\${\"e\"}\" \"\" ]"
check "bool and null in a list" '[ true false null ]'
check "path literal in a list" '[ ./data.txt ]'
check "a nested list" '[ [ 1 2 ] ]'
check "an empty list as an element" '[ [ ] ]'
check "attrset values" '{ a = 1; b = "s"; }'
withFlags '-A a.b' check "an attribute selected in what a function gives" '{ a = { x ? 1 }: { b = [ 1 x ]; }; }'
for path in 0 01 +1 '"1".b'; do
  withFlags "-A $path" check "a list selected at $path" '[ { b = 1; } { b = 2; } ]'
done
for path in 2 b -1 4294967296; do
  withFlags "-A $path" refusedReport "a list selected at $path, where it has nothing" '[ { b = 1; } { b = 2; } ]'
done
withFlags '-A 0' refusedReport "a set selected at a number" '{ "0" = 1; }'
withFlags '-A -1' check "a set selected at a name that is a number below zero" '{ "-1" = 1; }'
check "map over a list" 'builtins.map (x: x * x) [ 1 2 3 ]'
echo

echo "== which sets print as repeated =="
check "an update with an empty operand is the other operand" 'let a = { x = 1; }; l = [ a (a // { }) ({ } // a) ]; in builtins.deepSeq l l'
check "a layered set printed twice and beside the set under it" 'let b = { x = 1; y = 2; }; l = b // { z = 3; }; v = [ l l b ]; in builtins.deepSeq v v'
echo

echo "== whether a message on stderr keeps its colour =="
# stderr is a pipe here.  From 2.36.0 upstream's logger keeps colour on it
# whatever it is while CLICOLOR_FORCE or FORCE_COLOR is set, whatever the
# value, and never while NO_COLOR or NOCOLOR is (shouldANSI in
# terminal.cc); before it no variable kept colour.  The escapes of a traced
# message show which.  The JSON escapes are the evaluators', not the
# shell's.
colouredTrace='builtins.trace (builtins.fromJSON "\"\\u001b[1mx\\u001b[0m\"") null'
checkColoured "a traced message's colour is dropped on a pipe" "" "$colouredTrace"
checkColoured "NO_COLOR drops a traced message's colour whatever forces it" "FORCE_COLOR=1 NO_COLOR=" "$colouredTrace"
checkColoured "NOCOLOR drops a traced message's colour whatever forces it" "CLICOLOR_FORCE=1 NOCOLOR=1" "$colouredTrace"
if upstreamAtLeast 2.36.0; then
  checkColoured "FORCE_COLOR keeps a traced message's colour on a pipe" "FORCE_COLOR=1" "$colouredTrace"
  checkColoured "an empty CLICOLOR_FORCE keeps a traced message's colour on a pipe" "CLICOLOR_FORCE=" "$colouredTrace"
fi
echo

echo "== what the logger drops from a message, and where its tabs stop =="
# The logger drops an escape sequence with all it holds, colour included off
# a terminal, and a carriage return and a bell (filterANSIEscapes in
# terminal.cc).  A sequence cut short goes as far as it is written.
esc=$'\033'
bel=$'\007'
check "a colour sequence and a screen clear are dropped" "builtins.trace \"a${esc}[31mred${esc}[0m${esc}[2Jb\" 1"
check "an escape sequence cut short is dropped as far as it goes" "builtins.trace \"a${esc}[31\" (builtins.trace \"b${esc}\" (builtins.trace \"c${esc}cd${esc}Me\" 1))"
check "a carriage return and a bell are dropped" "builtins.trace \"a\\rb${bel}c\" 1"
# An operating system command, a terminal's hyperlink among them, runs to
# the ESC or the bell that ends it, with the backslash after that ESC, or
# to the end of the text where nothing ends it.  2.24.12 and 2.25.3 are the
# first to read one, up to an ESC, and 2.28.4 and 2.29.0 the first to end
# one at a bell and with its ESC; before, the ESC and the byte after it
# were dropped and what the command holds was printed.  The backslash is
# written twice, for a Nix string.
linkBackslash="${esc}]8;;http://x${esc}\\\\link${esc}]8;;${esc}\\\\"
linkBell="${esc}]8;;http://x${bel}link${esc}]8;;${bel}"
if upstreamAtLeast 2.25.3; then
  check "a traced hyperlink ended by ESC and a backslash is dropped" "builtins.trace \"a${linkBackslash}b\" 1"
  refused "a thrown hyperlink ended by ESC and a backslash is dropped" "throw \"a${linkBackslash}b\""
  check "an operating system command nothing ends takes the rest of the message" "builtins.trace \"a${esc}]8;;http://x
b\" 1"
fi
printf '{\n  a = "\033]8;;http://x\007link\033]8;;\007";\n  b = y; # \033]8;;http://x\033\\link\033]8;;\033\\\n}\n' >"$fixture/undefined-after-hyperlinks.nix"
if upstreamAtLeast 2.29.0; then
  check "a traced hyperlink ended by a bell is dropped" "builtins.trace \"a${linkBell}b\" 1"
  refused "a thrown hyperlink ended by a bell is dropped" "throw \"a${linkBell}b\""
  check "the ESC that ends an operating system command takes a backslash after it and no other byte" "builtins.trace \"a${esc}]0;t${esc}[31mb\" 1"
  check "what an operating system command holds takes no column" "builtins.trace \"a${esc}]0;\\tt${bel}\\tb\" 1"
  refusedFileReport "the lines of source under a position lose the hyperlinks they hold" undefined-after-hyperlinks.nix
fi
# A tab stops at the next multiple of eight columns, and from 2.26.0 a
# character takes the columns widecharwidth's tables give it
# (charWidthUTF8Helper in terminal.cc): none for a control character or a
# combining mark, two for a wide character.  Before, each took one.
controlCharacter=$'\001'
combiningAcute=$(printf '\314\201')
wideCharacter=$(printf '\346\274\242')
if upstreamAtLeast 2.26.0; then
  check "a control character before a tab takes no column" "builtins.trace \"a${controlCharacter}\\tb\" 1"
  check "a combining mark before a tab takes no column" "builtins.trace \"e${combiningAcute}\\tb\" 1"
  check "a wide character before a tab takes two columns" "builtins.trace \"${wideCharacter}\\tb\" 1"
fi
echo

echo "== what builtins.trace prints, and when it forces its message =="
check "a traced list that holds itself" 'let l = [ l ]; in builtins.trace l null'
check "a traced list that holds itself after another element" 'let l = [ 1 l ]; in builtins.trace l null'
check "a partial application of trace leaves its message unforced" 'builtins.typeOf (builtins.trace (throw "a"))'
echo

# A builtin's deferred application (map, genList, mapAttrs, zipAttrsWith)
# is not marked while it is forced, as upstream's app value is not: one
# whose function forces it again applies the function again until the
# call depth runs out, and it prints as a thunk meanwhile.
echo "== a deferred application while it is forced =="
refusedAtPosition "a map element that forces itself runs out of call depth" 'let xs = map (x: builtins.elemAt xs 0) [ 1 ]; in builtins.elemAt xs 0'
refusedAtPosition "a genList element that forces itself runs out of call depth" 'let xs = builtins.genList (x: builtins.elemAt xs 0) 1; in builtins.elemAt xs 0'
refusedAtPosition "a mapAttrs value that forces itself runs out of call depth" 'let s = builtins.mapAttrs (n: v: s.a) { a = 1; }; in s.a'
refusedAtPosition "a zipAttrsWith value that forces itself runs out of call depth" 'let s = builtins.zipAttrsWith (n: vs: s.a) [ { a = 1; } ]; in s.a'
check "a map element traced while it is forced shows as a thunk" 'let xs = map (x: builtins.trace xs x) [ 1 ]; in builtins.elemAt xs 0'
refusedAtPosition "a type error shows a map element being forced as a thunk" 'let xs = map (x: builtins.attrNames xs) [ 1 ]; in builtins.elemAt xs 0'
# A re-entry finishes first only where evaluation is impure: here the
# outer force writes the store path the re-entry then finds, and the outer
# force's value replaces the re-entry's, as 2.36.0's callFunction writes
# its result over the app value.  2.24.9 and 2.34.9 fail before any
# re-entry, toFile reporting that the path it has just written does not
# exist: their file accessor keeps for the process what lstat found at a
# path, and pathExists found it absent (posix-source-accessor.cc).
# The path is the one toFile gives in /nix/store, so the row wants stores
# that do not hold it yet: nova-nix's is the fixture's, made for the run,
# and the path is deleted from upstream's after the row, so a second run
# on that store answers as the first did.
if upstreamAtLeast 2.36.0; then
  withNovaStore withFlags "--read-write-mode" check "an application a re-entry finished first takes its outer force's value" 'let p = "/nix/store/1mypdr8kvdgj61xa0hbaxm1mh9x69jn9-marker573"; xs = map (x: if builtins.pathExists p then 1 else builtins.seq (builtins.toFile "marker573" "x") (builtins.elemAt xs 0 + 10)) [ 0 ]; in builtins.seq (builtins.elemAt xs 0) xs'
  deleted=$(nix-store --delete /nix/store/1mypdr8kvdgj61xa0hbaxm1mh9x69jn9-marker573 2>&1) || printf '%s\n' "$deleted" >&2
fi
echo

# 2.34 layers a right operand of at most 16 attributes on the left, eight
# sets to a chain, and 2.24 copies both: a read of the result answers the
# same either way.  Eight updates on one set layer seven times, then merge.
echo "== what // makes of a small right operand =="
chain='let s = { a = 0; b = 0; c = 0; }; l = ((((((((s // { a = 1; }) // { d = 1; }) // { b = 2; }) // { e = 1; }) // { a = 3; }) // { f = 1; }) // { c = 4; g = 1; }) // { d = 5; }); in'
check "a chain of eight updates prints as one set" "$chain builtins.deepSeq l l"
check "a chain of eight updates names its attributes" "$chain builtins.attrNames l"
check "a chain of eight updates lists its values" "$chain builtins.attrValues l"
check "an attribute keeps its position, from the set under a layer and from the layer" 'let l = import ./layered.nix; p = n: let q = builtins.unsafeGetAttrPos n l; in [ q.line q.column ]; v = [ (p "a") (p "b") ]; in builtins.deepSeq v v'
check "functionArgs gives each formal its position" 'let f = builtins.functionArgs (import ./formals.nix); p = n: let q = builtins.unsafeGetAttrPos n f; in [ q.line q.column ]; v = [ (p "a") (p "b") ]; in builtins.deepSeq v v'
check "a layered set equals the set it reads as" 'let s = { a = 1; b = 2; }; v = [ (s // { c = 3; } == { a = 1; b = 2; c = 3; }) (s // { b = 3; } == { a = 1; b = 3; }) (s // { b = 3; } == s) ]; in builtins.deepSeq v v'
check "builtins that read a layered set" 'let l = { a = 1; b = 2; } // { b = 3; c = 4; }; v = [ (builtins.removeAttrs l [ "b" ]) (builtins.intersectAttrs l { a = 0; c = 0; z = 0; }) (builtins.intersectAttrs { b = 0; } l) (builtins.mapAttrs (n: x: x * 10) l) (builtins.listToAttrs (builtins.attrValues (builtins.mapAttrs (name: value: { inherit name value; }) l))) ]; in builtins.deepSeq v v'
check "with a layered set" 'let a = { x = 1; y = 2; }; v = with (a // { y = 3; }); [ x y ]; in builtins.deepSeq v v'
refusedAtPosition "an unexpected argument a layered set holds" '({ a }: a) ({ a = 1; } // { zz = 2; })' "from call site"
refused "deepSeq forces the set under a layer by its names" 'let b = { za = throw "base"; }; l = b // { zb = throw "layer"; }; in builtins.deepSeq l null'
refused "deepSeq forces a layer by its names" 'let early = { zg = 0; }; b = { zh = throw "base"; }; l = b // { zg = throw "layer"; }; in builtins.deepSeq l null'
check "a chain of updates reads the same however it nests" 'let a = { x = 1; y = 1; }; v = [ (a // { y = 2; } // { z = 3; } // { x = 4; }) (((a // { y = 2; }) // { z = 3; }) // { x = 4; }) ]; in builtins.deepSeq v v'
# 2.24.9 evaluates a chain's operands first to last, and 2.34.9 and later
# last to first (ExprOpUpdate::evalForUpdate in eval.cc), as nova-nix
# does.  Each of these holds one operand that fails, so every release
# agrees; the two after them hold two, and run from 2.34.0.
refused "a chain of updates fails at its first operand" 'throw "first" // { a = 1; } // { b = 2; }'
refused "a chain of updates fails at a middle operand" '{ a = 1; } // throw "middle" // { b = 2; }'
refused "a chain of updates fails at its last operand" '{ a = 1; } // { b = 2; } // throw "last"'
refused "a chain of updates refuses an operand that is not a set" '{ a = 1; } // 1 // { b = 2; }'
if upstreamAtLeast 2.34.0; then
  refused "a chain of updates fails at the last of two operands that fail" 'throw "first" // { a = 1; } // throw "last"'
  refused "an update of two operands that are not sets refuses the right" '1 // "x"'
fi
echo

echo "== what a string and an attribute name print as =="
check "a byte that is not UTF-8" 'builtins.readFile ./latin1.txt'
# The ${ is Nix's, escaped in the string under test, not the shell's.
# shellcheck disable=SC2016
check "the characters a string escapes" '"\" \\ \n \r \t \${ $"'
check "names the lexer cannot read bare" '{ "a b" = 1; "if" = 2; "" = 3; "1x" = 4; or = 5; _x = 6; }'
check "a name past ASCII" 'builtins.listToAttrs [ { name = builtins.readFile ./e-acute.txt; value = 1; } ]'
echo

echo "== true, false and null are names =="
# Upstream's lexer reads them as identifiers its base environment binds, so
# any binding shadows them and a with does not (lexer.l, createBaseEnv in
# primops.cc).
check "a let shadows true" 'let true = 1; in true'
check "a recursive set shadows false" 'rec { false = 3; x = false; }.x'
check "a lambda's formal named true" '(true: true) 6'
check "a with does not shadow true" 'with { true = 4; }; true'
check "a scopedImport scope shadows true" 'builtins.scopedImport { true = 5; } ./usetrue.nix'
echo

echo "== which keys written as a string are names =="
# Each ${ is Nix's, not the shell's.
# shellcheck disable=SC2016
{
  check "a plain string binds in a let" 'let "a" = 1; in a'
  check "an interpolated plain string binds in a let" 'let ${"a"} = 1; in a'
  check "a parenthesized plain string binds in a let" 'let ${("a")} = 1; in a'
  check "a URI binds in a let" 'let ${a:b} = 1; in 2'
  check "an interpolated plain string is inherited" 'let a = 1; in { inherit ${"a"}; }.a'
  check "an interpolated plain string is in a rec set's scope" '(rec { ${"a"} = 1; b = a; }).b'
  check "a path through one merges with the name written bare" 'builtins.attrNames { ${"a"}.b = 1; a.c = 2; }.a'
}
# An indented string is a plain string when stripping its indentation
# leaves no more than one piece of it, its text or an interpolation of a
# plain string (stripIndentation in parser-state.hh); each token the lexer
# makes of the string is a piece, and a dollar before a quote or a quote
# before a dollar is a token of its own (lexer.l).  A key that stays
# dynamic is refused where a let or an inherit takes a name alone.
check "an indented string binds in a let" "let \${''a''} = 1; in a"
check "an indented string is the name stripping its indentation leaves" "builtins.attrNames { \${''  a''}.b = 1; a.c = 2; }.a"
check "an indented string of nothing is the empty name" "let \${''''} = 1; in { \${''''} = 3; }.\"\""
check "an indented string of one escape is a name" "let \${''''\$''} = 1; in 2"
check "an indented string interpolating a plain string alone is a name" "let \${''  \${\"a\"}''} = 1; in a"
check "an indented string is inherited" "let a = 1; in { inherit \${''a''}; }.a"
check "an indented string of a dollar and a quote that pair with other bytes is a name" "let \${''a\$\$'b''} = 1; in 2"
unparsed "an indented string naming an attribute twice" "{ \${''a''} = 1; a = 2; }"
unparsed "an indented string with an escape in its text is no name" "let \${''a''\$b''} = 1; in 1"
unparsed "an indented string with a dollar before a quote is no name" "let \${''a\$'b''} = 1; in 1"
unparsed "an indented string with a quote before a dollar is no name" "let \${''a'\$b''} = 1; in 1"
unparsed "an indented string with text beside an interpolation is no name" "let \${''\${\"a\"}  ''} = 1; in 1"
unparsed "an inherited indented string that is no name" "let a = 1; in { inherit \${''a\${\"\"}b''}; }"
echo

echo "== what binds an operator's builtin is what the operator calls =="
# Upstream's parser makes -, * and / calls of __sub, __mul and __div, -a
# the call __sub 0 a, and the comparisons calls of __lessThan, <= and >=
# the negation of one (parser.y), each name read as a variable.  So the
# innermost let, recursive set, function argument or scopedImport scope
# binding the name, by inherit or not, is what the operator calls, the
# operands passed unevaluated in the order the call passes them; a set that
# is not recursive binds nothing, and a with cannot, as the builtins bind
# before any with is looked at.  A call of a binding that is no function,
# or that takes one argument, is refused at the operator's position.
check "a let binding __sub is what - calls" 'let __sub = a: b: [ a b ]; in 1 - 2'
check "a let binding __sub is what negation calls, from 0" 'let __sub = a: b: [ a b ]; in -5'
check "a function's argument named __mul is what * calls" '(__mul: 2 * 3) (a: b: [ a b ])'
check "a set pattern's formal named __div is what / calls" '({ __div }: 6 / 2) { __div = a: b: [ a b ]; }'
check "a recursive set binding __lessThan is what < calls" 'rec { __lessThan = a: b: [ a b ]; x = 1 < 2; }.x'
check "> calls a binding of __lessThan with its right operand first" 'let __lessThan = a: b: [ a b ]; in 1 > 2'
check "<= is the negation of a call of a binding of __lessThan, its right operand first" 'let __lessThan = a: b: a == 2; in 1 <= 2'
check ">= is the negation of a call of a binding of __lessThan, its left operand first" 'let __lessThan = a: b: a == 2; in 2 >= 1'
check "a scopedImport scope binding the builtins is what the operators of its file call" 'builtins.toJSON (builtins.scopedImport { __sub = a: b: [ a b ]; __mul = a: b: [ a b ]; __div = a: b: [ a b ]; __lessThan = a: b: [ a b ]; } ./operators.nix)'
check "a recursive set's __overrides replaces the binding an operator calls" 'rec { __overrides = { __sub = a: b: 8; }; __sub = a: b: 7; x = 1 - 2; }.x'
check "a set that is not recursive binds nothing an operator calls" '{ __sub = a: b: 7; x = 1 - 2; }.x'
check "a binding of __sub in an enclosing scope is what - calls" '(__sub: x: x - 1) (a: b: [ a b ]) 5'
check "the innermost binding of __sub is what - calls" 'let __sub = a: b: "outer"; in let __sub = a: b: "inner"; in 1 - 2'
check "a set pattern's name for the whole argument named __mul is what * calls" '(__mul@{ __functor, ... }: 2 * 3) { __functor = self: a: b: [ a b ]; }'
check "a binding of __sub is what - calls in a formal's default" '({ __sub ? (a: b: [ a b ]), x ? 1 - 2 }: x) { }'
check "a let inheriting __sub from a set is what - calls" 'let inherit ({ __sub = a: b: [ a b ]; }) __sub; in 1 - 2'
check "a let inheriting __sub from an enclosing scope is what - calls" 'let __sub = a: b: [ a b ]; in let inherit __sub; in 1 - 2'
check "the operands are passed to a binding unevaluated" 'let __sub = a: b: 7; in 1 - throw "x"'
check "an application of an operator adds to the call of a binding" 'let __sub = a: b: c: [ a b c ]; in (1 - 2) 3'
check "a with binding __sub is not what - calls" 'with { __sub = a: b: 9; }; 5 - 1'
check "a function's argument bound to the builtin is what - calls" '(__sub: 1 - 2) builtins.sub'
refusedAtPosition "a binding of __sub that is no function" 'let __sub = 1; in 1 - 2'
refusedAtPosition "a binding of __sub that takes one argument" 'let __sub = a: a; in 1 - 2'
refused "a binding of __sub that throws" 'let __sub = a: b: throw "x"; in 1 - 2'
refusedAtPosition "a binding of __lessThan giving <= no Boolean" 'let __lessThan = a: b: "hi"; in 1 <= 2'
if upstreamAtLeast 2.36.0; then
  refusedAtPosition "a binding of __lessThan giving <= no Boolean, under the argument of !" 'let __lessThan = a: b: "hi"; in 1 <= 2' "in the argument of '!'"
fi
echo

echo "== which operand of a comparison is evaluated first =="
# a > b is __lessThan b a and a <= b its negation (parser.y), and the
# builtin forces its first argument first (prim_lessThan in primops.cc), so
# of two operands that fail, > and <= report the right and < and >= the
# left, and of two that trace, > and <= trace the right first.  A name only
# a with could supply is looked up as its operand is evaluated.
refused "of two operands of > that fail, the right" '(throw "x") > (throw "y")'
refused "of two operands of <= that fail, the right" '(throw "x") <= (throw "y")'
refused "of two operands of < that fail, the left" '(throw "x") < (throw "y")'
refused "of two operands of >= that fail, the left" '(throw "x") >= (throw "y")'
check "> evaluates its right operand first" '(builtins.trace "L" 1) > (builtins.trace "R" 2)'
check "<= evaluates its right operand first" '(builtins.trace "L" 1) <= (builtins.trace "R" 2)'
refusedAtPosition "of two names a with lacks in a >, the right" 'with { }; x > y'
refusedAtPosition "of two names a with lacks in a <=, the right" 'with { }; x <= y'
echo

echo "== the lines a failure in a condition or a select is under =="
# The condition of an if and of an assert is evaluated through evalBool
# (eval.cc), so any failure in it gains the line naming it, and a name a
# select or a ? computes that is not a string is refused under the line
# getName gives it, in every pinned release.  From 2.36.0 ExprSelect::eval
# evaluates the value it selects from under "while selecting an
# attribute", and gives any failure after that the line naming the path,
# each name it computes printed as it evaluates or, failing that, as
# written, and inside it, once a name is found where source outside the
# wrapper of derivation defines it, the line naming the path up to that
# name.  Before 2.36.0 the path's line comes only once a name is found and
# the definition's not at all, so those are compared from 2.36.0.  A
# marker that is a path in quotes compares every line ending in it, in
# order: the path's line and the definition's where both name the same
# path, and the path's alone where the definition has none.  show-trace,
# which nova-nix does not have, keeps upstream from cutting a deeper line
# off.
refused "a failure in an if condition" 'if throw "x" then 1 else 2' "while evaluating a branch condition"
refusedAtPosition "a failed assert in an if condition" 'if (assert false; true) then 1 else 2' "while evaluating a branch condition"
refused "an if condition in an if condition, under the line of each" 'if (if throw "x" then true else false) then 1 else 2' "while evaluating a branch condition"
refused "a failure in an assert condition" 'assert throw "x"; 1' "in the condition of the assert statement"
refusedAtPosition "a failed assert in an assert condition" 'assert (assert false; true); 1' "in the condition of the assert statement"
refusedAtPosition "a missing attribute in an if condition" 'if { }.a then 1 else 2' "while evaluating a branch condition"
refused "a failure in the value a select reads" '(throw "x").a'
refused "a failure in an attribute's value" '{ a = throw "x"; }.a'
refused "a failure in the default of a select" '{ }.a or (throw "d")'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refused "a failure in a name a select computes" '{ a = { }; }.a.${throw "n"}'
# shellcheck disable=SC2016
refusedAtPosition "a name a select computes that is not a string" '{ }.${null}' "while evaluating an attribute name"
# shellcheck disable=SC2016
refusedAtPosition "a name a ? computes that is not a string" '{ a = 1; } ? ${null}' "while evaluating an attribute name"
if upstreamAtLeast 2.36.0; then
  refused "a failure in the value a select reads, under its line" '(throw "x").a' "while selecting an attribute"
  refused "a failure in the value a select with a default reads, under its line" '(throw "x").a.b or 1' "while selecting an attribute"
  refused "a failure in an attribute's value, under the path and its definition" '{ a = throw "x"; }.a' "'a'"
  refused "a failure deeper in a path, under the path" '{ a = { b = throw "x"; }; }.a.b.c' "'a.b.c'"
  refused "a failure deeper in a path, under the definition of the name found last" '{ a = { b = throw "x"; }; }.a.b.c' "'a.b'"
  refusedAtPosition "a missing attribute, under the path" '{ }.a' "'a'"
  refusedAtPosition "a missing attribute deeper in a path, under the path" '{ a = { }; }.a.b' "'a.b'"
  refusedAtPosition "a missing attribute deeper in a path, under the definition of the name before it" '{ a = { }; }.a.b' "of 'a'"
  withConfig "show-trace = true" refused "a value deeper in a path that is not a set, under the select's line" '{ a = 1; }.a.b' "while selecting an attribute"
  refused "a failure in the default of a select, under the path" '{ }.a or (throw "d")' "'a'"
  refused "a failure in the default of a select deeper in a path, under the definition of the name before it" '{ a = { b = 1; }; }.a.c or (throw "d")' "of 'a'"
  refused "a name that is no identifier, in quotes" '{ "a b" = throw "x"; }."a b"' "'\"a b\"'"
  # shellcheck disable=SC2016
  refused "a computed name, as it evaluates" 'let n = "a"; in { a = throw "x"; }.${n}' "'a'"
  # shellcheck disable=SC2016
  refused "a computed name that fails, as written" '{ a = { }; }.a.${throw "n"}' "while evaluating the attribute 'a.\"\${(throw \"n\")}\"'"
  # shellcheck disable=SC2016
  refused "a computed name that fails to coerce, as written" '{ }."a${ { } }"' "while evaluating the attribute '\"\${(\"a\" + { })}\"'"
  # shellcheck disable=SC2016
  refusedAtPosition "a computed name that is not a string, as written" '{ }.${null}' "while evaluating the attribute '\"\${null}\"'"
  refused "an attribute derivation defines, under the path alone" '(derivation { name = "x"; system = "s"; builder = throw "b"; }).drvPath' "'drvPath'"
  refused "an attribute a derivation takes from its argument, under the path and its definition" '(derivation { name = "x"; system = "s"; builder = "b"; foo = throw "f"; }).foo' "'foo'"
  refused "an attribute a builtin makes without a position, under the path alone" '(builtins.mapAttrs (n: v: throw "x") { a = 1; }).a' "'a'"
  withConfig "show-trace = true" refused "an inherited attribute, under the line of the select it is" '{ inherit (throw "x") a; }.a' "while selecting an attribute"
  refused "an inherited variable, under the line of the select it is" 'let inherit (throw "x") a; in a' "while selecting an attribute"
  withConfig "show-trace = true" refused "a select in the value of another, under its own lines" 'let s = { a = s.b; b = throw "x"; }; in s.a' "'b'"
fi
echo

echo "== the line naming an operand that fails =="
# A failure while an operand is evaluated gains the line naming the operand
# (evalBool, evalAttrs and Expr::eval with an error context, eval.cc).
# 2.36.0 names so the operands of each operator its parser keeps as one,
# where -, *, / and the comparisons are calls of builtins and <= and >= the
# negation of one; before it only those of the logical operators, ! and //
# gain one, worded otherwise, so the lines are compared from 2.36.0.
refused "a failure in an && operand" '(throw "x") && true'
refused "a failure in an || operand" 'false || (throw "x")'
refused "a failure in a -> operand" '(throw "x") -> true'
refused "a failure in a ! argument" '!(throw "x")'
refused "a failure in an == operand" '(throw "x") == 1'
refused "a failure in a != operand" '1 != (throw "x")'
refused "a failure in a // operand" '{ } // (throw "x") // { }'
refused "a // operand that is not a set" '{ } // 1'
refused "a failure in a ++ operand" '[ ] ++ (throw "x")'
refused "a failure in an operand of +" '(throw "x") + 1 + 2'
# shellcheck disable=SC2016
refused "a failure in an interpolated piece" '"a${throw "x"}"'
refused "a failure in the argument of ?" '(throw "x") ? a'
refused "a failure in an operand of <=" '(throw "x") <= 1'
if upstreamAtLeast 2.36.0; then
  refused "a failure in an && operand, under its line" '(throw "x") && true' "in the left operand of '&&'"
  refused "a failure in an || operand, under its line" 'false || (throw "x")' "in the right operand of '||'"
  refused "a failure in a -> operand, under its line" '(throw "x") -> true' "in the left operand of '->'"
  refused "a failure in a ! argument, under its line" '!(throw "x")' "in the argument of '!'"
  refused "a failure in an == operand, under its line" '(throw "x") == 1' "in the left operand of '=='"
  refused "a failure in a != operand, under its line" '1 != (throw "x")' "in the right operand of '!='"
  refused "a failure in a // operand, under the line it has in its own update" '{ } // (throw "x") // { }' "operand of '//'"
  refused "a // operand that is not a set, under its line" '{ } // 1' "in the right operand of '//'"
  refused "a failure in a ++ operand, under its line" '[ ] ++ (throw "x")' "in the right operand of '++'"
  refused "a failure in an operand of +, under a line for each +" '(throw "x") + 1 + 2' "in an operand of '+'"
  # shellcheck disable=SC2016
  refused "a failure in an interpolated piece, under the + line" '"a${throw "x"}"' "in an operand of '+'"
  refused "a failure in the argument of ?, under its line" '(throw "x") ? a' "in the argument of '?'"
  refused "a failure in an operand of <=, under the argument of !" '(throw "x") <= 1' "in the argument of '!'"
  refused "a refusal to compare with >=, under the argument of !" '1 >= "a"' "in the argument of '!'"
fi
echo

echo "== the lines a coercion gains where it takes a set's outPath or calls its __toString =="
# From 2.36.0 peelToStringOutPath (eval-inline.hh), which the coercions to
# a string and to a path and the JSON writer share, adds a line naming the
# attribute a failure reached it at: the outPath it was evaluating, or
# using once that had evaluated, and the __toString it was calling, or
# whose result it was using, each outside the lines gathered below it.
# The releases before add none of them, and coerce what a __toString gives
# under a line of their own in place of the caller's.  Without show-trace
# upstream stops printing a failure's lines once their count passes three,
# a line with a position counting twice, where nova-nix prints them all,
# so a row whose lines upstream would cut short sets show-trace, which
# nova-nix does not have.
# The ${ is Nix's interpolation and the ` a line's, not the shell's.
# shellcheck disable=SC2016
if upstreamAtLeast 2.36.0; then
  refusedUnderLines "an outPath that fails to evaluate" '"a" + { outPath = assert false; 1; }'
  refusedUnderLines "an outPath no coercion takes, outside the path segment's line" '"a" + { outPath = 1; }'
  refusedUnderLines "a __toString that fails" '"a" + { __toString = self: assert false; 1; }'
  refusedUnderLines "a __toString that is no function" '"a" + { __toString = 1; }'
  refusedUnderLines "a __toString result no coercion takes, outside the path segment's line" '"a" + { __toString = self: 1; }'
  refusedUnderLines "an interpolated set's outPath" '"a${ { outPath = { }; } }"'
  refusedUnderLines "a set added to a path" './a + { __toString = self: { }; }'
  refusedUnderLines "an outPath that is a path that is not there, under its line alone" '"${ { outPath = ./missing; } }"'
  withConfig "show-trace = true" refusedUnderLines "an outPath below an outPath" '"a" + { outPath = { outPath = 1; }; }'
  withConfig "show-trace = true" refusedUnderLines "a __toString below an outPath" '"a" + { outPath = { __toString = self: 1; }; }'
  withConfig "show-trace = true" refusedUnderLines "an outPath that fails below a __toString" '"a" + { __toString = self: { outPath = assert false; 1; }; }'
  withConfig "show-trace = true" refusedUnderLines "a set in an operand of an outer +" '("a" + { outPath = 1; }) + "b"'
  # A builtin's call has a line of its own upstream, which nova-nix does
  # not print, so the rows from here compare the attribute's lines alone.
  refused "toString of an element's outPath" 'toString [ { outPath = { }; } ]' 'the `outPath` attribute'
  refused "toString of a __toString result" 'toString { __toString = self: { }; }' 'the `__toString` attribute'
  withConfig "show-trace = true" refused "toString of an outPath below a __toString" 'toString { __toString = self: { outPath = { }; }; }' "attribute"
  withConfig "show-trace = true" refused "a derivation attribute's outPath" '(derivation { name = "x"; system = "s"; builder = "b"; a = { outPath = { }; }; }).drvPath' 'the `outPath` attribute'
  withConfig "show-trace = true" refusedAtPosition "a structured attribute's __toString result" '(derivation { name = "x"; system = "s"; builder = "b"; __structuredAttrs = true; a = { __toString = self: 1; }; }).drvPath' 'the `__toString` attribute'
  refusedAtPosition "stringLength of a __toString that fails" 'builtins.stringLength { __toString = self: assert false; 1; }' 'the `__toString` attribute'
  refused "a path builtin's outPath no coercion takes" 'builtins.pathExists { outPath = 1; }' 'the `outPath` attribute'
  refused "a path builtin's __toString result that is no absolute path" 'import { __toString = self: "rel"; }' 'the `__toString` attribute'
  refusedAtPosition "toJSON of an outPath that fails to evaluate" 'builtins.toJSON { outPath = assert false; 1; }' 'the `outPath` attribute'
  refusedAtPosition "toJSON of a __toString result that is no string" 'builtins.toJSON { __toString = self: 1; }' 'the `__toString` attribute'
  withFlags "--json" refusedAtPosition "--json of a __toString result that is no string" '{ __toString = self: 1; }' 'the `__toString` attribute'
  withFlags "--raw" refused "--raw of an outPath no coercion takes" '{ outPath = 1; }' 'the `outPath` attribute'
fi
echo

echo "== the lines the JSON writer is under for each list element and set member =="
# The JSON writer, the same from 2.24 to 2.36.0, writes each element of a
# list under "while evaluating list element at index N" and each member of a
# set under "while evaluating attribute 'name'", around the part's force and
# its write, so a failure gains the line outside whatever it gathered below
# it and inside the lines of what holds the part.  Members are written by
# name, so of two that fail the first is the failure.  --json --strict
# writes a value as builtins.toJSON does, without a builtin's call, whose
# line nova-nix does not print, so those rows compare every line; the rows
# through builtins.toJSON and a structured-attributes derivation compare the
# lines of the writer alone.  Without show-trace upstream stops printing a
# failure's lines once their count passes three, a line with a position
# counting twice, where nova-nix prints them all, so a row of three lines or
# more sets show-trace, which nova-nix does not have.
withFlags "--json --strict" refusedUnderLines "a member that fails to evaluate" '{ a = assert false; 1; }'
withFlags "--json --strict" refusedUnderLines "of two members that fail, the first by name" '{ b = assert false; 1; a = assert false; 1; }'
withFlags "--json --strict" refusedUnderLines "a member that is a function" '{ a = x: x; }'
withFlags "--json --strict" refusedUnderLines "an element that fails to evaluate" '[ 1 (assert false; 1) ]'
withConfig "show-trace = true" withFlags "--json --strict" refusedUnderLines "a member of an element of a member, each under its line" '{ a = [ 1 { b = assert false; 1; } ]; }'
withFlags "--json" refusedUnderLines "a member nothing has forced" '{ a = builtins.add 1 1; }'
withFlags "--json" refusedUnderLines "an element nothing has forced" '[ 1 (builtins.add 1 1) ]'
withConfig "show-trace = true" refusedAtPosition "toJSON of a member" 'builtins.toJSON { a = [ 1 (assert false; 1) ]; }' "evaluating attribute 'a'"
withConfig "show-trace = true" refusedAtPosition "toJSON of an element" 'builtins.toJSON { a = [ 1 (assert false; 1) ]; }' "evaluating list element at index 1"
withConfig "show-trace = true" refusedAtPosition "a structured attribute's element" '(derivation { name = "x"; system = "s"; builder = "b"; __structuredAttrs = true; a = [ 1 (assert false; 1) ]; }).drvPath' "evaluating list element at index 1"
# From 2.36.0 the writer peels a set to the string it stands for under the
# lines of the previous section, so a part's line is outside them, and the
# members of a set an outPath gives are inside the outPath's.  Before it a
# set with an outPath is written as the outPath, under no line of its own.
if upstreamAtLeast 2.36.0; then
  withFlags "--json --strict" refusedUnderLines "a member's outPath that fails to evaluate" '{ a = { outPath = assert false; 1; }; }'
  withFlags "--json --strict" refusedUnderLines "a member's __toString result that is no string" '{ a = { __toString = self: 1; }; }'
  withFlags "--json --strict" refusedUnderLines "an element's outPath that is a function" '[ { outPath = x: x; } ]'
  withFlags "--json --strict" refusedUnderLines "a member of the set an outPath gives" '{ outPath = { a = assert false; 1; }; }'
  withConfig "show-trace = true" withFlags "--json --strict" refusedUnderLines "an outPath below a __toString that is no string, under a member's line" '{ a = { __toString = self: { outPath = 1; }; }; }'
fi
echo

echo "== the line a refusal to coerce a piece of a concatenation is under =="
# ExprConcatStrings::eval coerces each operand of a + whose sum is no
# number, and each piece a string or path interpolates, under "while
# evaluating a path segment" (eval.cc), which coerceToString adds to its
# refusal of a value, that of what a set's outPath gives included, and
# from 2.36.0 that of what its __toString gives.  A path that cannot be
# copied to the store is refused under no line.
refused "a set after a string" '"a" + { }' "while evaluating a path segment"
refused "a set before a string" '{ } + "a"' "while evaluating a path segment"
refused "a set after a path" './a + { }' "while evaluating a path segment"
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refused "a set a string interpolates" '"a${ { } }"' "while evaluating a path segment"
# shellcheck disable=SC2016
refused "a set a path interpolates" './a${ { } }' "while evaluating a path segment"
# shellcheck disable=SC2016
refused "a set an attribute name interpolates" '{ "a${ { } }" = 1; }' "while evaluating a path segment"
refused "an integer after a string" '"a" + 1' "while evaluating a path segment"
refused "a list after a string" '"a" + [ ]' "while evaluating a path segment"
refused "a set whose outPath does not coerce" '"a" + { outPath = 1; }' "while evaluating a path segment"
refused "a set in an operand of an outer +" '("a" + { }) + "b"' "while evaluating a path segment"
refusedReport "a path after a string that is not there, under no line" '"a" + ./missing'
if upstreamAtLeast 2.36.0; then
  refused "a set whose __toString gives what does not coerce" '"a" + { __toString = self: 1; }' "while evaluating a path segment"
fi
echo

echo "== how an operator refuses an operand of the wrong type =="
# evalBool and concatLists' forceList (eval-inline.hh, eval.cc), under the
# line naming the operand, which 2.36.0 words anew.  Before 2.36.0 evalBool
# reports the Boolean refusals at the operator's position, so the message
# line is the one compared.
refusedAtPosition "an && operand that is not a Boolean" '1 && true'
refusedAtPosition "an || operand that is not a Boolean" 'false || 1'
refusedAtPosition "an -> operand that is not a Boolean" 'true -> 1'
refused "a ! argument that is not a Boolean" '!1'
refused "a ++ operand that is not a list, the left first, under its line" '"a" ++ 1' "elements to concatenate"
if upstreamAtLeast 2.36.0; then
  refused "an && operand that is not a Boolean, under its line" '1 && true' "operand of '&&'"
  refused "a ! argument that is not a Boolean, under its line" '!1' "argument of '!'"
fi
echo

echo "== what the legacy let reads as =="
# let { ...; body = e; } is the select of body from the recursive set of
# its bindings (the LET '{' binds '}' rule of expr_simple in parser.y): a
# simple expression, which is applied, selected from and an element of a
# list as one.
check "its body, its bindings recursive" 'let { body = x + 1; x = 2; }'
check "applied" 'let { body = f; f = x: x; } 1'
check "an argument" '(x: x) let { body = 2; }'
check "selected from" 'let { body = { a = 3; }; }.a'
check "selected from with a default" 'let { body = 0; }.a or 4'
check "an operand" '4 + let { body = 1; }'
check "an element of a list" 'builtins.length [ let { body = 1; } let { body = 2; } ]'
check "nested, with an inherit" 'let x = 1; in let { inherit x; body = let { inherit (builtins) add; body = add x 1; }; }'
check "__overrides replaces its body" 'let { __overrides = { body = 4; }; body = 0; }'
# Upstream refuses a dynamic attribute in a let ... in alone.  Each ${ is
# Nix's.
# shellcheck disable=SC2016
check "a dynamic attribute" 'let { ${"a" + "b"} = 0; body = 1; }'
# shellcheck disable=SC2016
check "a dynamic attribute that evaluates to body" 'let { ${"bo" + "dy"} = 2; }'
refused "without a body, as a select of a missing attribute" 'let { x = 1; }'
refusedAtPosition "a failed assert prints it as the select" 'assert let { body = false; a = 1; }; 1'
unparsed "a binding defined twice" 'let { body = 1; body = 2; }'
echo

echo "== what a recursive set's __overrides does =="
# Forced as the set is evaluated, each of its attributes replaces the one
# the set binds, for the set and its siblings, or is added; then the
# dynamic names (ExprAttrs::eval in eval.cc).
check "__overrides replaces a binding for the set and its siblings, and adds the others" 'builtins.toJSON (rec { __overrides = { a = 2; c = 5; }; a = 1; b = a; })'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
check "__overrides applies before a dynamic name" 'builtins.toJSON (rec { __overrides = { a = 2; }; a = 1; b = a; ${"d" + ""} = a; e = with { }; a; })'
check "__overrides reaches what is made while it is forced" '(rec { __overrides = with { }; { a = 2; c = a + 0; }; a = 1; }).c'
refused "a throwing __overrides, whatever is read" '(rec { __overrides = throw "o"; a = 1; }).a'
# shellcheck disable=SC2016
refused "an __overrides that is not a set, under its line" '(rec { __overrides = 1; a = 1; }).a' 'the `__overrides` attribute'
echo

echo "== which keywords are attribute names =="
check "true, false and null, which upstream reads as identifiers" 'let s = { true = 1; false = 2; null = 3; }; in s.true + s.false + s.null'
unparsed "if as a binding's name" '{ if = 1; }'
unparsed "then after a dot" 'x.then'
unparsed "else in a has-attribute path" 'x ? else'
unparsed "rec as an inherited name" '{ inherit rec; }'
unparsed "inherit in an attribute path" '{ a.inherit = 1; }'
# A dynamic key at the top of a let is refused at the let once the body
# parses, so a syntax error in the body comes first.  Each ${ is Nix's.
# shellcheck disable=SC2016
unparsed "a dynamic key in a let" 'let ${"a" + ""} = 1; in a'
# shellcheck disable=SC2016
unparsed "a let's body, before its dynamic key" 'let ${"a" + ""} = 1; in ('
echo

echo "== what a function prints as in a message =="
# Upstream's printFunction (print.cc) prints a lambda's name, which a
# binding gives it as the source is parsed, or a dynamic attribute each
# time its set is evaluated, and where its first token is written.
check "a traced lambda" 'builtins.trace (x: x) null'
check "a traced set pattern" 'builtins.trace ({ a }: a) null'
check "traced @-patterns, at their first token" 'let l = [ (a@{ b }: a) ({ b }@a: a) ]; in builtins.deepSeq l (builtins.trace l null)'
check "a traced lambda after a comment" 'builtins.trace ( /* c */ x: x) null'
check "a traced lambda in a set a let binds" 'let s = { f = x: x; }; in builtins.seq s.f (builtins.trace s null)'
# printFunction filters the position for the terminal before it writes
# it (filterANSIEscapes), so a tab in a file's name stops at a multiple
# of eight columns of the position's text, not of the line's.
printf 'x: x\n' >"$fixture/lambda"$'\t'"tab"$'\e'"[2Kcleared.nix"
check "a traced lambda in a file whose name holds a tab and an escape" $'builtins.trace (import (./. + "/lambda\\ttab\e[2Kcleared.nix")) null'
refused "toString of a lambda" 'builtins.toString (x: x)'
refused "a lambda in a file, after a character past ASCII" 'builtins.toString (import ./lambda-after-e-acute.nix)'
refused "a lambda a let binds" 'let f = x: x; in builtins.toString f'
# shellcheck disable=SC2016
refused "a lambda an inherit binds" 'let f = x: x; in builtins.seq f "${{ inherit f; }}"'
refused "a lambda an attribute path binds, by its last name" 'let s = { a.b = x: x; }; in builtins.toString s.a.b'
refused "a lambda a binding's lambda returns" 'let f = x: y: x; in builtins.toString (f 1)'
refused "a lambda a let in a binding's lambda returns" 'let f = x: let g = 1; in y: x; in builtins.toString (f 1)'
refused "a lambda passed as an argument" 'builtins.toString ((g: g) (x: x))'
refused "a lambda bound to a name that is not an identifier" 'let s = { "a b" = x: x; }; in builtins.toString s."a b"'
# shellcheck disable=SC2016
refused "a lambda a dynamic attribute binds" 'let n = "q"; s = { ${n} = x: x; }; in builtins.toString s.q'
# shellcheck disable=SC2016
refused "a lambda under the name a later evaluation of its set gives it" 'let mk = n: { ${n} = x: x; }; a = mk "a"; b = mk "b"; in builtins.seq a.a (builtins.seq b.b (builtins.toString a.a))'
# shellcheck disable=SC2016
refusedAtPosition "a call under the name a later evaluation of its set gives the function" 'let mk = n: { ${n} = { a }: a; }; a = mk "a"; b = mk "b"; in builtins.seq a.a (builtins.seq b.b (a.a { }))'
refused "an assertion's operand that is a lambda" 'let f = x: x; in assert f == 1; 1'
echo

echo "== what a float and a function print as =="
check "floats in a default ostream's six-digit form" '[ 1.0 1.5 0.1 1.0e20 1.23456789 1234567.0 0.00001 ]'
check "a negative zero" 'builtins.fromJSON "-0.0"'
check "a lambda" 'x: x'
check "a primop" 'builtins.map'
check "a partially applied primop" 'builtins.map (x: x)'
echo

echo "== what + makes of a path it coerces =="
check "an outPath left of + is its own text, not a store copy" 'let s = { outPath = ./data.txt; } + "x"; in builtins.toJSON [ s (builtins.getContext s) ]'
echo

echo "== which strings a path is coerced from =="
# coerceToPath (eval.cc) takes a string for an absolute path only when it
# starts with a slash, before it makes the path canonical, at every pinned
# release: on Linux a drive's spelling roots nothing, wherever it stands.
refused "a string led by a drive's spelling" 'builtins.toPath "C:/x"'
refused "a string whose collapse leaves a drive's spelling first" 'builtins.toPath "x/../C:/x"'
echo

echo "== the order builtins.path calls its filter in =="
# A copy's dump walks a directory's entries in the byte order of their
# names, calling the filter on each, and walks a kept directory before the
# entry after it (dumpPath in archive.cc), so the filter is called in that
# order whatever order the directory lists them in, and of two entries it
# fails on, the first in that order fails.  The entries are made out of
# that order.  The filter's answer must be a Boolean (callPathFilter in
# primops.cc).
mkdir -p "$fixture/ord/mm.d"
for entry in r f zz mm.d/b mm.d/a aa mm; do
  printf '%s\n' "$entry" >"$fixture/ord/$entry"
done
check "builtins.path" 'builtins.path { path = ./ord; filter = p: t: builtins.trace (baseNameOf p) true; }'
check "filterSource" 'builtins.filterSource (p: t: builtins.trace (baseNameOf p) true) ./ord'
check "a directory the filter refuses is not walked" 'builtins.path { path = ./ord; filter = p: t: builtins.trace (baseNameOf p) (baseNameOf p != "mm.d"); }'
refused "of two entries the filter fails on, the first in name order" 'builtins.path { path = ./ord; filter = p: t: if baseNameOf p == "zz" || baseNameOf p == "aa" then throw (baseNameOf p) else true; }'
refused "an answer that is no Boolean" 'builtins.path { path = ./ord; filter = p: t: 1; }' "while evaluating the return value of the path filter function"
echo

echo "== what builtins.path copies =="
# nix-instantiate --eval runs read-only (main_nix_instantiate in
# nix-instantiate.cc), so it computes a copy's path without writing it
# (FetchMode::DryRun in primops.cc's addPath) and a toFile result's without
# adding the text (prim_toFile); nova-nix's eval computes them the same
# way, writing nothing to the store, which upstream manages here.
check "a file, by its NAR" 'builtins.path { path = ./data.txt; }'
check "a file, flat" 'builtins.path { path = ./data.txt; recursive = false; }'
check "a directory, by its NAR" 'builtins.path { path = ./sub; }'
check "a directory, filtered" 'builtins.path { path = ./sub; filter = p: t: baseNameOf p != "useq.nix"; }'
check "a toFile result" 'builtins.toFile "parity-text" "some text\n"'
# The directory accessor refuses a directory read as a file from 2.35.0
# (PosixDirectorySourceAccessor::readFile); 2.34.9 and 2.24.9 word it
# otherwise.
if upstreamAtLeast 2.35.0; then
  refused "a directory, flat" 'builtins.path { path = ./sub; recursive = false; }'
fi
# An attribute fromJSON makes has no position, so the refusal is the last
# line in both.  2.26.0 names 'builtins.path' where 2.24.9 names addPath,
# and quotes it in the refusal of a missing path.
if upstreamAtLeast 2.26.0; then
  refused "an argument it does not take" 'builtins.path ({ path = ./data.txt; } // builtins.fromJSON "{\"foo\": 1}")'
  refused "a missing path" 'builtins.path { name = "x"; }'
fi
echo

echo "== what is read of a source that is no regular file =="
# readFileType gives a device, a FIFO and a socket as unknown
# (fileTypeToString in primops.cc), readDir gives them as their listing
# types them, and so does the type a path filter is handed, at every
# release.  A tree walk refuses one as its dump does (dumpPath in
# archive.cc).  From 2.35.0 a read opens the file and refuses it when what
# opened is no regular file (PosixDirectorySourceAccessor::readFile in
# posix-source-accessor.cc), where 2.34.9 and 2.24.9 read it.  A FIFO is not read here: the open
# waits for a writer, in both evaluators.  The socket is bound by Python,
# which the runners have.
mkdir -p "$fixture/nonregular" "$fixture/lone"
printf 'f\n' >"$fixture/nonregular/f"
mkfifo "$fixture/nonregular/pipe" "$fixture/lone/pipe"
python3 -I -c 'import socket, sys; socket.socket(socket.AF_UNIX).bind(sys.argv[1])' "$fixture/nonregular/sock"
check "readFileType of a device" 'builtins.readFileType /dev/null'
check "readFileType of a FIFO" 'builtins.readFileType ./nonregular/pipe'
check "readFileType of a socket" 'builtins.readFileType ./nonregular/sock'
check "readDir of a directory holding a FIFO and a socket" 'builtins.readDir ./nonregular'
# shellcheck disable=SC2016
check "a path filter is handed a FIFO and a socket as unknown" 'builtins.path { path = ./nonregular; filter = p: t: if t != { f = "regular"; pipe = "unknown"; sock = "unknown"; }.${baseNameOf p} then throw "${baseNameOf p} is typed ${t}" else t == "regular"; }'
refused "filterSource of a device" 'builtins.filterSource (p: t: true) /dev/null' "while adding path '/dev/null'"
refused "filterSource of a FIFO" 'builtins.filterSource (p: t: true) ./nonregular/pipe'
refused "a filtered copy of a directory holding a FIFO" 'builtins.path { path = ./lone; filter = p: t: true; }'
if upstreamAtLeast 2.35.0; then
  refused "readFile of a device" 'builtins.readFile /dev/null'
  refused "hashFile of a device" 'builtins.hashFile "sha256" /dev/null'
  refused "import of a device" 'import /dev/null'
  refused "scopedImport of a device" 'builtins.scopedImport { } /dev/null'
  refused "readFile of a device with no end, before a byte is read" 'builtins.readFile /dev/zero'
  refused "a flat copy of a device" 'builtins.path { path = /dev/null; recursive = false; }' "while adding path '/dev/null'"
  NIX_PATH="x=/dev/null" refused "a lookup that finds a device" 'import <x>'
  refusedFileReport "a FILE that is a device" '/dev/null'
fi
rm -rf "$fixture/nonregular" "$fixture/lone"
echo

echo "== how a read of a source path fails =="
# PosixDirectorySourceAccessor's words (posix-source-accessor.cc): an absent
# path from 2.34.0, the rest from 2.35.0.
if upstreamAtLeast 2.34.0; then
  refused "readFile of an absent file" 'builtins.readFile ./absent'
  refused "readDir of an absent directory" 'builtins.readDir ./absent'
fi
if upstreamAtLeast 2.35.0; then
  refused "readFile of a directory" 'builtins.readFile ./sub'
  refused "readDir of a file" 'builtins.readDir ./data.txt'
fi
# A read is exactly the size the file's status gave (copyFdRange in
# file-descriptor.cc at 2.36.0): a status of size zero over a file that
# holds bytes reads as empty (Linux's /proc files report size zero and
# hold bytes), and a status of a size the file falls short of fails with
# upstream's end-of-file line (a sysfs attribute's status reports 4096
# where the attribute holds fewer bytes).  Each row runs where its file
# is readable: a host with neither /proc nor /sys, as macOS and a
# container without them, has both evaluators refuse the open and the
# row passes without reaching either path.
if upstreamAtLeast 2.36.0 && [ -r /proc/self/stat ]; then
  check "readFile of a Linux proc file whose status gives size zero" 'builtins.readFile /proc/self/stat'
fi
if upstreamAtLeast 2.36.0 && [ -r /sys/class/net/lo/mtu ]; then
  refused "readFile of a sysfs attribute whose status gives a size the file falls short of" 'builtins.readFile /sys/class/net/lo/mtu'
fi
echo

echo "== a read below a directory that cannot be searched =="
# The accessor opens the directory above a path (openParentAndUpsert in
# posix-source-accessor.cc): for reading from 2.35.0, with O_PATH on Linux
# from 2.35.2, and from 2.35.5 for traversal alone (traversableDirAccessMode
# in unix-modes.hh, O_SEARCH where the host has it).  From 2.35.5 a
# directory that cannot be searched stops a read there in the words the
# host's traversal gives; on macOS earlier releases fail the lstat of the
# entry in it.  readDir types the entries of such a directory from its
# listing from 2.30.0, where 2.24.9 lstats each.  A search path entry's
# own path is looked for as what is below it is (resolveLookupPathPath in
# eval.cc), so an entry below the directory stops a lookup there, though
# a later entry holds the name, and restricted evaluation, which looks for
# each root as it starts, fails the start on one.  A path flake's tree is
# read through an accessor made over its path, which opens it by its
# whole path (makeFSSourceAccessor in posix-source-accessor.cc).  Root is
# refused no search, so nothing is compared under it.  The directory is
# searchable again, and gone, before the next section.
if [ "$(id -u)" -ne 0 ]; then
  mkdir -p "$fixture/locked/sub" "$fixture/locked/d" "$fixture/beside-locked"
  printf 'f\n' >"$fixture/locked/f"
  printf 'f\n' >"$fixture/locked/sub/f"
  printf 'g\n' >"$fixture/beside-locked/g"
  ln -s "$fixture/locked/sub" "$fixture/into-locked"
  chmod u-x "$fixture/locked"
  if upstreamAtLeast 2.30.0; then
    check "readDir of it types its entries" 'builtins.readDir ./locked'
  fi
  if upstreamAtLeast 2.35.5; then
    refused "readFile of an entry" 'builtins.readFile ./locked/f'
    refused "readFile deeper down" 'builtins.readFile ./locked/sub/f'
    refused "readDir of an entry" 'builtins.readDir ./locked/d'
    refused "pathExists of an entry" 'builtins.pathExists ./locked/f'
    refused "a copy of an entry" 'builtins.path { path = ./locked/f; }'
    refused "readFileType deeper down" 'builtins.readFileType ./locked/sub/f'
    refused "findFile of an entry" 'builtins.findFile [ { prefix = "x"; path = ./locked; } ] "x/f"'
    refused "findFile through an entry below it, though a later one holds the name" "builtins.findFile [ { prefix = \"x\"; path = \"$fixture/locked/sub\"; } { prefix = \"x\"; path = \"$fixture/beside-locked\"; } ] \"x/g\""
    refused "findFile through an entry that is a link into it" "builtins.findFile [ { prefix = \"x\"; path = \"$fixture/into-locked\"; } { prefix = \"x\"; path = \"$fixture/beside-locked\"; } ] \"x/g\""
    NIX_PATH="x=$fixture/locked/sub:x=$fixture/beside-locked" refused "a lookup through a root below it" '<x/g>'
    # Restricted evaluation allows a root as it is spelled, so the roots
    # are spelled with the fixture's own symlinks resolved (macOS keeps
    # temporary directories under /var, a link), as a lookup reaches them.
    physical=$(cd "$fixture" && pwd -P)
    NIX_PATH="x=$physical/locked/f" withConfig "restrict-eval = true" refused "under restrict-eval a root below it fails the start" '1'
    NIX_PATH="x=$physical/locked" withConfig "restrict-eval = true" check "under restrict-eval a root that is the directory itself starts" '1'
    withConfig "experimental-features = nix-command flakes${newline}flake-registry =" refused "a path flake below it is refused as its path is opened" "builtins.findFile [ { prefix = \"x\"; path = \"flake:path:$fixture/locked/sub\"; } ] \"x\""
  fi
  chmod u+x "$fixture/locked"
  rm -rf "$fixture/locked" "$fixture/beside-locked" "$fixture/into-locked"
fi
echo

echo "== what a copy to the store refuses =="
# copyPathToStore in eval.cc refuses a name ending in .drv before it
# reads the path, so the file need not exist.
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refused "a path whose name ends in .drv" '"${./x.drv}"'
echo

echo "== what a path inside a store path coerces to =="
# A path value is copied to the store under its base name wherever it is
# (copyPathToStore in eval.cc): one inside a store path too, and a store path
# itself under its <hash>-<name> base name.  The tree is added as a fetch or a
# channel leaves one, and drv.nix is a derivation in a file imported from it,
# as nixpkgs' are once nixpkgs is fetched; read-only, both evaluators compute
# each copy's path without writing it.
mkdir -p "$fixture/in-store"
printf 'in the store\n' >"$fixture/in-store/data.txt"
printf "\"\${./data.txt}\"\n" >"$fixture/in-store/use.nix"
printf 'derivation { name = "parity-in-store"; system = "x86_64-linux"; builder = "/bin/sh"; args = [ ./data.txt ]; src = ./.; }\n' >"$fixture/in-store/drv.nix"
ln -s data.txt "$fixture/in-store/link"
mkdir -p "$fixture/in-store/sub"
printf 'below a link\n' >"$fixture/in-store/sub/inner.txt"
ln -s sub "$fixture/in-store/dirlink"
inStore=$(nix-store --add "$fixture/in-store")
check "a path inside it, interpolated" "\"\${$inStore/data.txt}\""
check "the store path itself, interpolated" "\"\${$inStore}\""
check "a path inside it, in concatStringsSep" "builtins.concatStringsSep \":\" [ $inStore/data.txt \"y\" ]"
check "a path inside it, in toJSON" "builtins.toJSON [ $inStore/data.txt ]"
check "a path literal in a file imported from it" "import $inStore/use.nix"
check "a derivation in a file imported from it, naming path literals in its args and environment" "(import $inStore/drv.nix).drvPath"
# A link inside it is followed as one outside it is.  builtins.path copies
# what the link points to at every tag (addPath in primops.cc), storePath
# resolves a path inside a store path in full (prim_storePath in
# primops.cc), and a coerced path has the links among its ancestors
# followed at every tag.
check "builtins.path of a link inside it" "builtins.path { path = $inStore/link; }"
check "storePath of a link inside it" "builtins.storePath $inStore/link"
check "a path below a link inside it, interpolated" "\"\${$inStore/dirlink/inner.txt}\""
echo

echo "== what storePath keeps of its argument's context =="
# Each ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
check "storePath of a derivation's output keeps the output's context" 'let drv = derivation { name = "d"; system = "x86_64-linux"; builder = "/bin/sh"; }; v = builtins.getContext (builtins.storePath "${drv}"); in builtins.deepSeq v v'
# shellcheck disable=SC2016
check "a derivation naming that result depends on the derivation" 'let drv = derivation { name = "d"; system = "x86_64-linux"; builder = "/bin/sh"; }; in (derivation { name = "e"; system = "x86_64-linux"; builder = "/bin/sh"; src = builtins.storePath "${drv}"; }).drvPath'
echo

echo "== what a coerced path that is a symlink is copied as =="
# From 2.34.9 copyPathToStore in eval.cc resolves only a path's ancestors
# (SymlinkResolution::Ancestors) and copies a path that is a link as the
# link, which nova-nix follows.  2.24.9 resolved the path in full
# (path.resolveSymlinks()) and copied what the link points to, so its row
# has none of these.
ln -s data.txt "$fixture/link-to-file"
ln -s sub "$fixture/link-to-dir"
if upstreamAtLeast 2.34.0; then
  check "a link inside a store path, interpolated" "\"\${$inStore/link}\""
  # Each ${ is Nix's, not the shell's.
  # shellcheck disable=SC2016
  {
    check "a link to a file, interpolated" '"${./link-to-file}"'
    check "a link to a directory, interpolated" '"${./link-to-dir}"'
  }
fi
echo

echo "== how far a reader follows the links of its path =="
# A reader resolves the links of its path itself before it reads
# (SourceAccessor::resolveSymlinks, as realisePath and prim_pathExists in
# primops.cc run it), so a query that answers a Boolean refuses a loop
# too, and a chain is followed past the links a host follows in one path
# (40 on Linux, 32 on macOS), up to upstream's bound of 1024: walk-0 is a
# link too, so walk-1023 goes through 1024 and walk-1024 through one more.
# A link's target is the bytes the link holds, so one no text spells is
# followed like any other.
ln -s walk-loop "$fixture/walk-loop"
mkdir -p "$fixture/walk-end"
printf 'hi\n' >"$fixture/walk-end/f"
ln -s walk-end "$fixture/walk-0"
for link in $(seq 1 1024); do
  ln -s "walk-$((link - 1))" "$fixture/walk-$link"
done
ln -s "$(printf 'walk-end/caf\351')" "$fixture/walk-bytes"
ln -s walk-bytes/../f "$fixture/walk-bytes-back"
ln -s "$(printf 'walk-bytes-loop/caf\351')" "$fixture/walk-bytes-loop"
refused "pathExists of a path that must be a directory, through a loop" 'builtins.pathExists (toString ./walk-loop + "/")'
refused "pathExists below a loop" 'builtins.pathExists ./walk-loop/x'
check "pathExists below a chain longer than a host follows" 'builtins.pathExists ./walk-70/f'
check "pathExists of the directory such a chain leads to" 'builtins.pathExists (toString ./walk-70 + "/")'
check "readFile below such a chain" 'builtins.readFile ./walk-70/f'
check "readDir of the directory such a chain leads to" 'builtins.readDir ./walk-70'
check "hashFile below such a chain" 'builtins.hashFile "sha256" ./walk-70/f'
check "readFile below a chain of 1024 links" 'builtins.readFile ./walk-1023/f'
check "pathExists below a chain of 1024 links" 'builtins.pathExists ./walk-1023/f'
refused "pathExists below a chain of 1025 links" 'builtins.pathExists ./walk-1024/f'
check "readDir of the directory a chain of 1024 links leads to" 'builtins.readDir ./walk-1023'
check "hashFile below a chain of 1024 links" 'builtins.hashFile "sha256" ./walk-1023/f'
check "readFile through a link whose target has no UTF-8 reading, and back out of it" 'builtins.readFile ./walk-bytes-back'
refused "pathExists below a loop through such a target" 'builtins.pathExists ./walk-bytes-loop/x'
# The other side of a rule above, which a host that follows the links
# itself answers alike: a loop is an entry where it is not followed, and
# one link past the bound is refused.
check "pathExists of a loop" 'builtins.pathExists ./walk-loop'
refused "readFile below a chain of 1025 links" 'builtins.readFile ./walk-1024/f'
refused "readDir of a chain of 1025 links" 'builtins.readDir ./walk-1024'
refused "hashFile below a chain of 1025 links" 'builtins.hashFile "sha256" ./walk-1024/f'
# At 2.34.9 a search path entry's root is resolved as a reader's path is
# (resolveLookupPathPath in eval.cc); 2.24.14 hands the host the entry.
# From 2.34.9 too the lstat of a prefix that fails otherwise than for an
# absent name is the stat of that name in its directory, the path quoted
# as maybeFstatat quotes it (file-system-at.cc), where 2.24.14 quotes it
# another way.  No release between the two was run, so these are held to
# 2.34.9 and later.
if upstreamAtLeast 2.34.9; then
  refused "a search path entry that is a loop" 'builtins.findFile [ { prefix = "s"; path = toString ./walk-loop; } ] "s/x"'
  check "a search path entry that is such a chain" 'builtins.findFile [ { prefix = "s"; path = toString ./walk-70; } ] "s/f"'
  check "a search path entry that is a chain of 1024 links" 'builtins.findFile [ { prefix = "s"; path = toString ./walk-1023; } ] "s/f"'
  refused "a search path entry that is a chain of 1025 links" 'builtins.findFile [ { prefix = "s"; path = toString ./walk-1024; } ] "s/f"'
  # A name longer than a file system takes: the walk fails at the name,
  # where a host handed the whole path fails its own access to the file.
  tooLong=$(printf 'x%.0s' $(seq 1 300))
  refused "pathExists of a name too long" 'builtins.pathExists (./. + "/'"$tooLong"'")'
  refused "pathExists below a name too long" 'builtins.pathExists (./. + "/'"$tooLong"'/x")'
  refused "readFile below a name too long" 'builtins.readFile (./. + "/'"$tooLong"'/x")'
  refused "readDir of a name too long" 'builtins.readDir (./. + "/'"$tooLong"'")'
fi
echo

echo "== which links an import follows in its path =="
# import follows its path while the path is itself a link and no further
# (resolveExprPath in eval.cc): the directories above keep the names they
# were given, so a file is named, and its relative paths start, where the
# import reached it; a link's relative target starts beside the link as it
# is named; and the links are counted against a bound of the import's own,
# refused in its words.  The file read is then walked as a reader's path
# is, so a default.nix that loops is a walk's loop under the name the
# import gave it, one that leads through a chain is read, and one that
# dangles is named where it leads.
mkdir -p "$fixture/walk-end/looped" "$fixture/exprlink-deep" "$fixture/walk-through" "$fixture/walk-dangling"
printf '{ here = ./.; pos = __curPos.file; }\n' >"$fixture/walk-end/here.nix"
printf '7\n' >"$fixture/walk-end/v.nix"
ln -s ../walk-70/v.nix "$fixture/walk-through/default.nix"
ln -s nowhere "$fixture/walk-dangling/default.nix"
printf '9\n' >"$fixture/exprlink-v.nix"
printf '11\n' >"$fixture/exprlink-deep/exprlink-v.nix"
ln -s ../exprlink-v.nix "$fixture/walk-end/exprlink-up.nix"
ln -s ../walk-end "$fixture/exprlink-deep/dl"
ln -s default.nix "$fixture/walk-end/looped/default.nix"
ln -s exprlink-b "$fixture/exprlink-a"
ln -s exprlink-a "$fixture/exprlink-b"
ln -s walk-end/v.nix "$fixture/exprlink-1"
for link in $(seq 2 1023); do
  ln -s "exprlink-$((link - 1))" "$fixture/exprlink-$link"
done
check "import of a path that is a chain of 1022 links" 'import ./exprlink-1022'
refused "import of a path that is a chain of 1023 links" 'import ./exprlink-1023'
refused "import of a link to itself" 'import ./walk-loop'
refused "scopedImport of a link to itself" 'builtins.scopedImport { } ./walk-loop'
refused "import of two links to each other" 'import ./exprlink-a'
refused "import below a link to itself" 'import ./walk-loop/x'
check "import of a link whose relative target climbs out of a linked directory" 'import ./exprlink-deep/dl/exprlink-up.nix'
check "a position and a relative path in a file imported below a chain of links" 'let f = import ./walk-70/here.nix; in "${toString f.here} ${f.pos}"'
refused "import of a directory below a link whose default.nix is a loop" 'import ./walk-0/looped'
check "import of a directory whose default.nix leads through a chain longer than a host follows" 'import ./walk-through'
if upstreamAtLeast 2.34.9; then
  refused "import of a directory whose default.nix dangles, the file it leads to" 'import ./walk-dangling'
fi
echo

echo "== which symlinked ancestor a read in place names =="
# readFileType lstats its path where it is, and from 2.35.0 the accessor
# opens the directory above the path with no symlink on the way and
# refuses one as the path "(or its ancestor)"
# (PosixDirectorySourceAccessor::openParent in posix-source-accessor.cc).
# Which path it names is the host's: the first link from the root where
# the open goes a component at a time, the directory itself where one
# openat2 opens it, which is every Linux whose kernel does not answer
# that call with ENOSYS (openFileEnsureBeneathNoSymlinks in
# file-system-at.cc).  Before 2.35.0 assertNoSymlinks named the deepest
# link, in other words.
mkdir -p "$fixture/ancestor-twice"
ln -s ancestor-twice "$fixture/ancestor-outer"
ln -s ../sub "$fixture/ancestor-twice/inner"
if upstreamAtLeast 2.35.0; then
  refused "readFileType below a link" 'builtins.readFileType ./link-to-dir/f'
  refused "readFileType below a link, of a path that is not there" 'builtins.readFileType ./link-to-dir/nope/deeper'
  refused "readFileType below two links" 'builtins.readFileType ./ancestor-outer/inner/f'
  refused "readFileType below a link in a directory that is none" 'builtins.readFileType ./ancestor-twice/inner/f'
fi
# The other side of the rule above: a link at the end of the path is no
# ancestor, and is named a symlink.
check "readFileType of a link" 'builtins.readFileType ./link-to-dir'
check "readFileType of a link in a directory that is none" 'builtins.readFileType ./ancestor-twice/inner'
echo

echo "== what an if or assert condition that is not a Boolean refuses =="
# evalBool's message under the line each construct gives, in the same
# words at every release (eval.cc).  Some releases report the message at a
# position, so the message line is the one compared.
refusedAtPosition "an if condition that is not a Boolean" 'if 1 then 1 else 2' "branch condition"
refusedAtPosition "an assert condition that is not a Boolean" 'assert "a"; 1' "assert statement"
echo

echo "== what a failed assert says =="
# The message names the condition as Expr::show prints the tree the parser
# built of it (nixexpr.cc): every compound expression in parentheses, a
# set's names in order, and an operator the parser has no node for as the
# call it makes of it.  The conditions here are never evaluated, each the
# right operand of an && whose left is false.
refusedAtPosition "a false condition is named" 'assert false; 1'
refusedAtPosition "a call that gives false is named" 'let f = x: x; in assert f false; 1'
refusedAtPosition "arithmetic and ordering print as calls" 'with { }; assert false && (a - b < c * d || -e >= f / g || h > i || j <= k); 1'
refusedAtPosition "the other operators print as written" 'with { }; assert false && (!a -> b // c == d ++ e || f != g + h + i); 1'
refusedAtPosition "a call of a call is one call" 'with { }; assert false && ((f x) y == (a - b) c); 1'
refusedAtPosition "a function's formals are in the order of their names" 'with { }; assert false && ({ b ? 2, a, ... }@args: a) == (x: { }: x); 1'
refusedAtPosition "let, if, with and assert" 'with { }; assert false && [ (let b = 1; a = 2; in a) (if a then b else c) (with a; b) (assert a; b) ] == [ ]; 1'
refusedAtPosition "numbers, a URI-like string and a search path" 'with { }; assert false && [ 1 1.5 1234567.0 .5 null true <nix/fetchurl.nix> __curPos ] == [ ]; 1'
refusedAtPosition "a path is the path its literal holds" 'with { }; assert false && [ ./a/../b /c/d ] == [ ]; 1'
# The ${ and the $e are Nix's, not the shell's.
# shellcheck disable=SC2016
{
  refusedAtPosition "selections and tests for an attribute" 'with { }; assert false && [ a.b.c (a.b or c) (a ? b.c) a."b c".${d} ] == [ ]; 1'
  refusedAtPosition "a set's attributes are in the order of their names" 'with { }; assert false && { b = 1; a.c = 2; inherit d; inherit (e) g f; ${h} = 3; "i j" = 4; } == rec { }; 1'
  refusedAtPosition "a string with an interpolation is a concatenation" 'with { }; assert false && [ "a\nb" "" "a${b}c" "${d}" ] == [ ]; 1'
  refusedAtPosition "an interpolated path keeps the slash of its head" 'with { }; assert false && /a/${b}/c == /d; 1'
  refusedAtPosition "each token of an interpolated path's text is a string" 'with { }; assert false && /a/${b}//c == /d; 1'
  refusedAtPosition "a token of text before a path's first interpolation is one too" 'with { }; assert false && /a//${b} == /d; 1'
  refusedAtPosition "a head that ends in a name has no slash" 'with { }; assert false && ./a${b} == /d; 1'
  refusedAtPosition "the root alone before an interpolation gains no slash" 'with { }; assert false && /${b} == /d; 1'
  refusedAtPosition "a home path before an interpolation keeps its slash" 'with { }; assert false && ~/${b} == /d; 1'
  refusedAtPosition "a path in an assert inside the condition" 'with { }; assert false && (assert ./p == ./q; 1) == 2; 1'
  refusedAtPosition "an indented string is the pieces it is stripped to" "with { }; assert false && [ ''a'' ''a\${b}'' ''\${\"c\"}'' ''d''\$e'' ] == [ ]; 1"
}
# A condition that is an == is evaluated again to say where its operands
# differ (assertEqValues in eval.cc), under a line naming the condition.
# Upstream cuts the lines after it short without --show-trace, so that
# line and the message are the ones compared.
refusedAtPosition "two integers" 'assert 1 == 2; 1' "the assertion '(1 == 2)'"
refusedAtPosition "an integer and a float" 'assert 1 == 1.5; 1' "the assertion '(1 == 1.5)'"
refusedAtPosition "two values of different types" 'assert 1 == "a"; 1' "the assertion '(1 == \"a\")'"
refusedAtPosition "a builtin and an integer" 'assert builtins.add == 1; 1' "the assertion '((builtins).add == 1)'"
refusedAtPosition "two Booleans" 'assert true == false; 1' "the assertion '(true == false)'"
refusedAtPosition "two strings" 'assert "a" == "b"; 1' "the assertion '(\"a\" == \"b\")'"
refusedAtPosition "two paths" 'assert /a == /b; 1' "the assertion '(/a == /b)'"
refusedAtPosition "two paths against the working directory" 'assert ./a == ./b; 1'
refusedAtPosition "two floats" 'assert 1.5 == 2.5; 1' "the assertion '(1.5 == 2.5)'"
refusedAtPosition "a list's element that is not forced" 'assert [ (1 + 1) ] == [ ]; 1' "the assertion '([ ((1 + 1)) ] == [ ])'"
refusedAtPosition "two lists of different lengths" 'assert [ 1 ] == [ 1 2 ]; 1' "the assertion '([ (1) ] == [ (1) (2) ])'"
refusedAtPosition "an element of an element" 'assert [ 1 [ 2 3 ] ] == [ 1 [ 2 4 ] ]; 1' "the assertion '([ (1) ([ (2) (3) ]) ] == [ (1) ([ (2) (4) ]) ])'"
refusedAtPosition "an attribute" 'assert { a = 1; } == { a = 2; }; 1' "the assertion '({ a = 1; } == { a = 2; })'"
refusedAtPosition "two sets of different sizes" 'assert { a = 1; b = 2; } == { a = 1; }; 1' "the assertion '({ a = 1; b = 2; } == { a = 1; })'"
# Two sets of one size are walked in the order of their names' symbols,
# the order the names were first read in.
refusedAtPosition "a name the right set lacks" 'assert { beta = 1; gamma = 1; } == { alpha = 1; beta = 1; }; 1' "the assertion '({ beta = 1; gamma = 1; } == { alpha = 1; beta = 1; })'"
refusedAtPosition "a name the left set lacks, read before the left set's names" 'let alpha = 1; in assert { beta = 1; gamma = 1; } == { alpha = 1; beta = 1; }; 1' "the assertion '({ beta = 1; gamma = 1; } == { alpha = 1; beta = 1; })'"
refusedAtPosition "two functions" 'assert (x: x) == (x: x); 1' "the assertion '((x: x) == (x: x))'"
refusedAtPosition "two derivations, by their outPaths" 'assert { type = "derivation"; outPath = "/a"; x = 1; } == { type = "derivation"; outPath = "/b"; }; 1' "by its 'outPath' attribute"
refusedAtPosition "a derivation and a set that is none, as two sets" 'assert { type = "derivation"; outPath = "/a"; } == { outPath = "/a"; }; 1' "== { outPath = \"/a\"; })'"
refusedAtPosition "an assert inside the condition" 'assert (assert 1 == 1; 1) == 2; 1' "the assertion '(assert (1 == 1); 1 == 2)'"
refusedAtPosition "a condition that is not an == is not explained" 'assert !(1 == 1); 1'
refusedAtPosition "a != is not explained" 'assert 1 != 1; 1'
refusedAtPosition "an == under an && is not explained" 'assert true && 1 == 2; 1'
check "the operands of an == are evaluated again to explain it" '(builtins.tryEval (assert builtins.trace "L" 1 == builtins.trace "R" 2; 1)).success'
# Coverage.
check "the operands of a != are evaluated once" '(builtins.tryEval (assert builtins.trace "L" 1 != builtins.trace "R" 1; 1)).success'
check "tryEval catches a failed assert" '(builtins.tryEval (assert false; 1)).success'
check "tryEval catches one that is explained" '(builtins.tryEval (assert 1 == 2; 1)).success'
# The comparison takes a level of call depth for each pair, and from
# 2.34.0 on one more to compare two numbers.
sixOf() { printf '[ [ [ [ [ [ %s ] ] ] ] ] ]' "$1"; }
withConfig "max-call-depth = 6" refusedAtPosition "a difference between two strings six lists deep is explained" "assert $(sixOf '"a"') == $(sixOf '"b"'); 1"
if upstreamAtLeast 2.34.0; then
  withConfig "max-call-depth = 6" refusedAtPosition "a difference between two integers six lists deep runs out of call depth" "assert $(sixOf 1) == $(sixOf 2); 1"
fi
echo

echo "== what - reads from standard input =="
# Given - in place of a file, upstream reads the expression from standard
# input to its end, its relative paths against the working directory, and
# names it stdin in guillemets in a position, which no file stands behind
# (parseStdin in eval.cc, Pos::Stdin in position.cc).
checkStdin "an expression read from standard input" '{ x = 1 + 2; }.x'
checkStdin "a relative path read from standard input resolves against the working directory" './data.txt'
checkStdin "__curPos in standard input names no file" '__curPos'
checkStdin "an attribute's position in standard input names no file" 'builtins.unsafeGetAttrPos "a" { a = 1; }'
checkStdin "a function's position in standard input, as a trace prints it" 'let f = x: x; in builtins.trace f null'
checkStdin "an undefined variable in standard input, at its position above its line" 'let a = 1; in a + b'
echo

echo "== where an undefined variable is reported =="
# Binding refuses a variable nothing binds at the position its name is
# written (ExprVar::bindVars in nixexpr.cc), and the error printer follows
# the message with the position and the lines of source around it
# (printPosMaybe in error.cc), so the whole report is compared.  The lines
# of a source end at an LF, a CRLF or a bare CR, and one that ends in a
# line ending has an empty line after it.
printf 'let\n  a = 1;\nin\n  a + b\n' >"$fixture/undefined-in-let.nix"
printf '{\r\n  a = 1;\r  b = y;\n}' >"$fixture/undefined-line-endings.nix"
refusedReport "an undefined variable in an expression" 'let a = 1; in a + b'
refusedReport "an undefined variable on a later line of an expression" '{ a = 1;
  b = y; }'
refusedReport "an undefined inherited variable" '{ a = 1; inherit x; }'
refusedFileReport "an undefined variable in a file, the file's last line after it" undefined-in-let.nix
refusedFileReport "an undefined variable in a file whose lines end three ways" undefined-line-endings.nix
# The logger expands a tab to the next multiple of eight columns, counting
# the columns of the whole report, a line feed taking none from 2.26.0
# (filterANSIEscapes in terminal.cc), as nova-nix's logger counts them.
printf '{\n\ta = 1;\tb = y;\n}\n' >"$fixture/undefined-after-tabs.nix"
if upstreamAtLeast 2.26.0; then
  refusedFileReport "an undefined variable on a line with tabs" undefined-after-tabs.nix
fi
echo

echo "== the lines of source under a syntax error =="
# The error printer follows a syntax error's position with the lines of
# source around it and a caret under its column, as it follows any
# position (printPosMaybe and printCodeLines in error.cc): the line before,
# the position's own and the line after, of those the source has.  An end
# of input is placed past the last character, on the empty line after a
# final line ending where the source has one, and an empty source has no
# line to print.
printf '{\n  a = 1;\n  b = ;\n  c = 3;\n}\n' >"$fixture/syntax-later.nix"
printf '1 +' >"$fixture/syntax-end.nix"
printf '1 +\n' >"$fixture/syntax-end-newline.nix"
printf '{\r\n  a = 1;\r\n  b = ;\r\n}\r\n' >"$fixture/syntax-crlf.nix"
printf '\n\n' >"$fixture/syntax-blank.nix"
: >"$fixture/syntax-empty.nix"
unparsedLines "a syntax error at the end of an expression" '1 +'
unparsedLines "a syntax error on the first line of an expression of two" '{ a = ;
  b = 1; }'
unparsedLines "a syntax error on the last line of an expression of two" '{ a = 1;
  b = ; }'
unparsedFileLines "a syntax error in a file, a line before it and a line after" syntax-later.nix
unparsedFileLines "a syntax error at the end of a file" syntax-end.nix
unparsedFileLines "a syntax error after a file's final line ending" syntax-end-newline.nix
unparsedFileLines "a syntax error in a file whose lines end in CRLF" syntax-crlf.nix
unparsedFileLines "a syntax error in a file of blank lines" syntax-blank.nix
unparsedFileLines "a syntax error in an empty file, which has no line" syntax-empty.nix
unparsedLines "a syntax error in an imported file" 'import ./syntax-later.nix'
unparsedLines "a syntax error in a file imported in a scope" 'builtins.scopedImport { } ./syntax-later.nix'
# A duplicate attribute and a duplicate formal are refused while parsing,
# in words both evaluators share, so the whole report is compared.
printf '{\n  a = 1;\n  a = 2;\n}\n' >"$fixture/duplicate-attribute.nix"
refusedReport "a duplicate attribute, above its line" '{ a = 1; a = 2; }'
refusedReport "a duplicate formal, above its line" '{ a, a }: 1'
refusedFileReport "a duplicate attribute in a file, above the lines around it" duplicate-attribute.nix
# The logger runs a tab to the next multiple of eight columns, counting
# the columns of the whole report from 2.26.0 (filterANSIEscapes in
# terminal.cc), the message's among them, so a line with tabs is compared
# under a message both word the same.
printf '{\n\ta = 1;\ta = 2;\n}\n' >"$fixture/duplicate-after-tabs.nix"
if upstreamAtLeast 2.26.0; then
  refusedFileReport "a duplicate attribute on a line with tabs" duplicate-after-tabs.nix
fi
echo

echo "== where a duplicate attribute is refused =="
# A duplicate is refused at its second definition (dupAttr in
# parser-state.hh), as each binding is added, so the first duplicate
# read is the one refused.
unparsed "a duplicate attribute, at its second definition" '{ b = 1; b = 2; }'
unparsed "a duplicate attribute path" '{ a.b = 1; a.b = 2; }'
unparsed "a path through a value that is not a set" '{ a = 1; a.b = 2; }'
unparsed "a duplicate before a later one in a nested set" '{ a = 1; a = 2; b = { c = 1; c = 2; }; }'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
unparsed "a duplicate in a let before a later dynamic name" 'let a = 1; a = 2; ${"x" + ""} = 3; in a'
# Two merged sets are merged through addAttr itself from 2.24.12 and
# 2.25.4, so a duplicate inside them is refused at its second definition;
# before, at its first.
unparsed "a duplicate before a later syntax error" '{ a = 1; a = 2; b = ; }'
if upstreamAtLeast 2.25.4; then
  unparsed "a duplicate inside merged sets" '{ a = { b = 1; }; a = { b = 2; }; }'
  # A merge reads the merged literal's names in the order they were first
  # interned, its map's.
  unparsed "of two duplicates in a merge, the one interned first" '{ a = { qq = 1; pp = 1; }; a = { pp = 2; qq = 2; }; }'
  unparsed "of two duplicates in a merge, the one interned first, before the set" '{ zz = 0; a = { qq = 1; zz = 1; }; a = { qq = 2; zz = 2; }; }'
  # The evaluator interns its startup names before it parses anything.
  unparsed "of two duplicates in a merge, one named at startup" '{ a = { zz = 1; name = 1; }; a = { zz = 2; name = 2; }; }'
  unparsed "of two duplicates in a merge, one a builtin's name" '{ a = { zz = 1; map = 1; }; a = { zz = 2; map = 2; }; }'
  # An inherited name is read on its own, in its symbol's place.
  unparsed "of two inherited duplicates in a merge, the one interned first" '{ a = { p = 1; q = 1; }; a = { inherit ({}) q p; }; }'
  # A file is parsed into the symbol table the evaluation has filled so
  # far, so a name interned before the import, parsed or evaluated, comes
  # before one the file names first.
  printf '{ a = { pp = 1; zz = 1; }; a = { pp = 2; zz = 2; }; }\n' >"$fixture/merged-twice.nix"
  refusedAtPosition "of two duplicates in an imported merge, the one parsed before the import" 'let s = { zz = 1; }; in import ./merged-twice.nix'
  refusedAtPosition "of two duplicates in an imported merge, the one evaluated before the import" 'builtins.seq (builtins.listToAttrs [ { name = "zz"; value = 1; } ]) (import ./merged-twice.nix)'
  refusedAtPosition "of two duplicates in an imported merge, the file's first" 'import ./merged-twice.nix'
  # Under pure-eval the impure-only constants are not installed, so their
  # names are not interned as the evaluator starts (addConstant in eval.cc).
  withConfig "pure-eval = true" unparsed "of two duplicates in a merge under pure-eval, the program's before currentTime" '{ a = { zz = 1; currentTime = 1; }; a = { zz = 2; currentTime = 2; }; }'
  unparsed "of two duplicates in a merge, currentTime named at startup" '{ a = { zz = 1; currentTime = 1; }; a = { zz = 2; currentTime = 2; }; }'
fi
# Binding reads a set's, a let's and a set pattern's names in the same
# order, so of several undefined variables the one refused is in the binding
# whose name was interned first, after the source of each inherit (...) and
# before each dynamic name (ExprAttrs::bindVars in nixexpr.cc).
refusedReport "of two undefined variables in a set, the one in the binding named at startup" '{ zz = x1; name = x2; }'
refusedReport "of two undefined variables in a recursive set, the one named at startup" 'rec { zz = x1; name = x2; }'
refusedReport "of two undefined variables in a let, the one named at startup" 'let zz = x1; name = x2; in 1'
refusedReport "of two undefined defaults in a set pattern, the one named at startup" '({ zz ? x1, name ? x2 }: 1) { }'
refusedReport "an undefined inherit source before an undefined value" '{ name = x2; inherit (y1) zz; }'
refusedReport "an inherited name named at startup before a value" '{ zz = x1; inherit name; }'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refusedReport "an undefined value before an undefined dynamic one" '{ ${toString "d"} = d1; zz = x2; }'
refusedReport "of two undefined variables in a merged set, the one named at startup" '{ a.zz = x1; b = x3; a.name = x2; }'
refusedReport "a formal whose name a default writes first is bound first" '({ a ? (b: x1), b ? x2 }: 1) { }'
# a > b is b < a and a <= b is !(b < a) (parser.y), so their right
# operands are bound first, and a select binds its default before its
# dynamic names (ExprSelect::bindVars).
refusedReport "the right operand of > is bound first" 'x1 > x2'
refusedReport "the right operand of <= is bound first" 'x1 <= x2'
refusedReport "the left operand of < is bound first" 'x1 < x2'
refusedReport "the left operand of >= is bound first" 'x1 >= x2'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refusedReport "a select's default is bound before its dynamic names" '{}.${x2}.${x3} or x4'
printf '{ zq = parityUndefinedFirst; zr = parityUndefinedSecond; }\n' >"$fixture/undefined-twice.nix"
refusedImportReport "of two undefined variables in an imported set, the one named before the import" 'let zr = 1; in import ./undefined-twice.nix'
refusedImportReport "of two undefined variables in an imported set, the one evaluation named before the import" 'builtins.seq (builtins.listToAttrs [ { name = "z" + "r"; value = 1; } ]) (import ./undefined-twice.nix)'
refusedImportReport "of two undefined variables in an imported set, the file's first" 'import ./undefined-twice.nix'
echo

echo "== where a duplicate formal is refused =="
# A lambda's formals are checked once its body has parsed, so an error in
# the body is the one reported.  Of the names written twice, the refused one
# is the name whose symbol was interned first, at its second formal.
unparsed "a duplicate formal, after a duplicate attribute in the body" '{ a, a }: { b = 1; b = 2; }'
unparsed "a duplicate formal, after an inner lambda's" '{ a, a }: { b, b }: 1'
refusedAtPosition "of two names written twice in formals, the one interned first" '{ zz, qq, qq, zz }: 1'
unparsed "of two names written twice in formals, at the second formal of the one interned first" '{ zz, qq, qq, zz }: 1'
refusedAtPosition "of two names written twice in formals, one interned before the lambda" 'let qq = 1; in { zz, qq, zz, qq }: 1'
refusedAtPosition "of two names written twice in formals, one named at startup" '{ zz, map, map, zz }: 1'
refusedAtPosition "an @-name that is also a formal" 'x: { a }@a: a'
unparsed "an @-name after the set that is also a formal, at the lambda" 'x: { a }@a: a'
unparsed "an @-name before the set that is also a formal, at the lambda" 'x: a@{ a }: a'
echo

echo "== where let, if, with and assert are read =="
# Upstream's grammar reads let ... in, with and assert as expr_function and
# if as expr_if (parser.y), above its operators, calls and lists, so each is
# a whole expression: what the top, a parenthesis, an interpolation, a
# binding's value, a formal's default, a function's body and each part of
# the four read.  As an operand, an argument, an element of a list or the
# default of a select each is a syntax error: an if, a with or an assert
# where it stands, and a let at the token after it, where only the brace of
# the legacy let, a simple expression, goes.  An expression that would
# start with a dash is wrapped in a let, since nix-instantiate reads a
# leading dash as a flag.
check "an if in parentheses, as an operand" '1 + (if true then 1 else 2)'
check "a let in parentheses, as an argument" '(x: x) (let x = 1; in x)'
check "a with in parentheses, as an element of a list" 'builtins.toJSON [ (with { x = 1; }; x) ]'
check "an assert in parentheses, after a negation" 'let y = -(assert true; 1); in y'
check "an if in parentheses, selected from" '(if true then { a = 1; } else { }).a'
# Each ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
check "each interpolated" '"${if true then "a" else "b"}${let x = "c"; in x}${with { x = "d"; }; x}${assert true; "e"}"'
check "each a binding's value" 'builtins.toJSON { a = if true then 1 else 2; b = let x = 3; in x; c = with { x = 4; }; x; d = assert true; 5; }'
check "an if as a formal's default" '({ a ? if true then 1 else 2 }: a) { }'
check "each in the parts of the others" 'if let a = true; in a then with with { }; { x = assert assert true; true; 1; }; x else 2'
check "the body of each runs over an operator after it" 'builtins.toJSON [ (if false then 1 else 2 + 1) (let x = 1; in x * 3) (with { x = 2; }; x - 1) (assert true; [ 1 ] ++ [ 2 ]) ]'
check "a legacy let starts an operator expression" 'let { body = 1; } + 1'
check "a legacy let after a negation and as the default of a select" 'builtins.toJSON [ (!let { body = false; }) ({ }.a or let { body = 2; }) ]'
unparsed "an if as an operand" '1 + if true then 1 else 2'
unparsed "a with as the right operand of ->" 'true -> with { }; true'
unparsed "an assert as an operand of ++" '[ ] ++ assert true; [ ]'
unparsed "a let as an operand, at the token after it" '2 * let x = 1; in x'
unparsed "an if as an argument" '(x: x) if true then 1 else 2'
unparsed "a let as an argument" '(x: x) let x = 1; in x'
unparsed "a with as an argument" '(x: x) with { }; 1'
unparsed "an assert as an argument" '(x: x) assert true; 1'
unparsed "an if as an element of a list" '[ if true then 1 else 2 ]'
unparsed "a let as an element of a list" '[ let x = 1; in x ]'
unparsed "a with as an element of a list" '[ with { }; 1 ]'
unparsed "an assert as an element of a list" '[ assert true; 1 ]'
unparsed "an if after !" '!if true then true else false'
unparsed "a let after a negation" 'let y = -let x = 1; in x; in y'
unparsed "a with as the default of a select" '{ }.a or with { }; 1'
unparsed "a let with no brace and no binding, as an element of a list" '[ let ]'
unparsed "an if inside a branch, as an operand" 'if true then 1 + if true then 1 else 2 else 3'
# Each runs to the end of the expression it is, so what follows its body is
# read by what encloses it, an or among it.
check "a call with or ends the branch of an if" 'let or = 1; f = x: x; in if true then f or else 2'
unparsed "a select from a call with or that ends the body of a let" 'let f = x: x; or = 2; in f or.x'
unparsed "a second or after a call with or that ends a branch of an if" 'let f = x: x; or = 1; in if true then f else f or or'
unparsed "a second or after a call with or that ends the body of a with" 'f: with { }; f or or'
unparsed "a select from a call with or that ends the body of an assert" 'f: assert true; f or.x'
echo

echo "== what or reads as =="
# or is a token of its own (OR_KW in lexer.l) that upstream's grammar reads
# in three places: as an attribute name, before the default of a select,
# and after a simple expression, which it calls with the variable or at the
# expression's position (the expr_simple OR_KW rule of expr_select in
# parser.y).  It is no expression and no name of an argument or a formal.
check "an attribute name: bound, selected, asked for and inherited" 'let s = { or = 1; a.or = 2; }; in builtins.toJSON [ s.or s.a.or (s ? or) (s.a ? or) { inherit (s) or; }.or (let or = 3; in { inherit or; }.or) (s.b or 4) ]'
check "after a function, which is called with the variable or" 'let or = 1; f = x: x + 1; in f or'
check "after a function, before its other arguments" 'let or = 1; f = x: y: x + y; in f or 10'
check "a variable a with binds" 'with { or = 3; }; (x: x) or'
refusedAtPosition "a failed assert prints the call" 'let or = false; f = x: x; in assert f or; 1'
# A call with or is a call of its own around what stands before the or, so a
# call there is a call of a call and what follows the or joins the outer one.
refusedAtPosition "a failed assert prints a call of a call as two calls" 'let or = false; f = x: y: y; in assert (f 1) or; 1'
refusedAtPosition "a failed assert prints what follows the or in the outer call" 'let or = false; f = x: y: z: z; in assert (f 1) or false; 1'
refusedAtPosition "an expression that is a call, an operator or a search path, called with or" 'with { }; assert false && [ ((f a) or) ((f or) or) ((a - b) or) (<nix/fetchurl.nix> or) ]; 1'
refusedReport "an or nothing binds, at the expression it follows" 'let f = x: x; in f or'
unparsed "or alone" 'or'
unparsed "or as an operand" '1 + or'
unparsed "or as an element of a list" '[ or ]'
unparsed "or in parentheses" 'f: f (or)'
unparsed "or as a binding's value" '{ a = or; }'
unparsed "or as an argument's name" 'or: 1'
unparsed "or as a formal" '{ or }: 1'
unparsed "or as a formal with a default" '{ or ? 1 }: 1'
unparsed "or as the name before a set pattern" 'or@{ }: 1'
unparsed "or as the name after a set pattern" '{ }@or: 1'
unparsed "or as a formal of a set pattern after a name" 'x@{ or }: 1'
unparsed "or as a formal's default" '{ a ? or }: 1'
unparsed "or selected from" 'or.x'
unparsed "or as the default of a select" '{ }.a or or'
unparsed "a second or after a call with or" 'f: f or or'
unparsed "a select from a call with or" 'f: f or.x'
unparsed "or after a has-attribute path" 's: s ? a or 1'
# The rule takes the one simple expression before the or, so after an
# argument, an element of a list or the default of a select the or calls
# that expression: f g or is f (g or).  Every release gives that value.
# From 2.25.0 upstream also warns that a later release will read the or as
# an identifier, (f g) or (ExprCall::warnIfCursedOr in nixexpr.cc), each
# warning as its rule is read, and nova-nix warns as 2.36.0 does, so
# stderr is compared from there.
orCalls() {
  if upstreamAtLeast 2.25.0; then check "$@"; else checkValue "$@"; fi
}
printf 'let or = 1; in [ (x:\r\n\tx) or (y:\ry) or ]\n' >"$fixture/or-lines.nix"
printf 'let or = 1; in [ 1 or ]\n' >"$fixture/or-called.nix"
printf 'let or = 1; in [ "\377" or ]\n' >"$fixture/or-byte.nix"
orCalls "after an argument, which is the one called" 'let or = 10; f = x: y: y; g = x: x; in builtins.isFunction (f g or)'
orCalls "after an argument, before the next" 'let or = 1; f = x: y: x + y; g = x: x + 1; in f g or 10'
orCalls "after an element of a list, which it is no element of" 'let or = 1; g = x: x + 1; in builtins.toJSON [ g or 5 ]'
orCalls "after the default of a select, not the select" 'let or = 1; g = x: x + 1; in builtins.isFunction ({ a = x: 5; }.a or g or)'
orCalls "after a parenthesis, a set and a string, each quoted whole" 'let or = 1; f = x: y: z: 0; in f (x: x) or { a = 1; } or "s" or'
orCalls "a call inside a call, warned of first" 'let or = 1; in builtins.length [ [ (x: x) or ] or ]'
orCalls "in a file whose lines end three ways and hold a tab, quoted with line feeds and the tab as spaces" 'builtins.length (import ./or-lines.nix)'
orCalls "a byte that is not UTF-8, quoted as it is" $'let or = 1; f = x: 2; in f "\377" or'
orCalls "a byte that is not UTF-8 in an imported file, quoted as it is" 'builtins.length (import ./or-byte.nix)'
orCalls "import warns of a file once and scopedImport each time" 'builtins.length (import ./or-called.nix) + builtins.length (import ./or-called.nix) + builtins.length (builtins.scopedImport { } ./or-called.nix) + builtins.length (builtins.scopedImport { } ./or-called.nix)'
if upstreamAtLeast 2.25.0; then
  refusedReport "the warning, then a variable that fails to bind" '[ g or ]'
  refusedReport "each warning, then an or nothing binds" 'f: [ f or f or ]'
fi
echo

echo "== how tightly operators bind =="
# Inside a let, since an expression that starts with a dash reads as a flag
# on the command line.
check "negation binds tighter than ?" 'let x = -5 ? a; in x'
check "a second ? applies to the first's whole" '{ a = { }; } ? a ? b'
# 1 * ([ ] ++ throw "c") reaches the throw; (1 * [ ]) ++ throw "c" would
# fail on the product first, which tryEval does not catch.
check "++ binds tighter than *" 'builtins.tryEval (1 * [ ] ++ throw "c")'
check "! as the operand of a tighter operator parses" 'let x = 1 + !true; in 2'
check "! takes in the tighter operators after it" '!{ } ? a'
unparsed "== does not chain" '1 == 2 == 3'
unparsed "< does not chain" '1 < 2 > 3'
echo

echo "== what ? reads first =="
# Each ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refused "? reads a dynamic name before it checks for a set" '1 ? ${throw "k"}'
# shellcheck disable=SC2016
refused "? reads a dynamic name below a value that is not a set" '{ a = 1; } ? a.${throw "k"}'
echo

echo "== arithmetic and comparison as upstream's primops do them =="
check "unary minus is 0 - e, so a float zero negates to positive zero" '[ (-(0.0)) (-(-0.0)) ]'
check "division by a float, and integer division truncating toward zero" '[ (1 / 4.0) (7 / 2) ((-7) / 2) ]'
check "a list comparison passes over equal elements of an unordered type" '[ ([ { } ] < [ { } ]) ([ { } 1 ] < [ { } 2 ]) ]'
# Two sets of one size compare pair by pair in the order their names were
# interned, which for these names, interned by neither evaluator at
# startup, is the order the expression gives them.
check "a set comparison decides at the pair whose name was interned first" '{ zb = 1; za = throw "a"; } == { zb = 2; za = 1; }'
refused "a set comparison compares a pair's values before a later pair's names" '{ zq1 = throw "x"; zq2 = 1; } == { zq1 = 1; zq3 = 1; }'
echo

echo "== what a comparison, ceil and floor refuse =="
# forceFloat's message at every release; 2.33.0 appends the two values a
# comparison refuses (CompareValues in primops.cc).  Some releases report
# these at a position, so the message line is the one compared.
refusedAtPosition "ceil of a string" 'builtins.ceil "a"'
# From 2.29.0 a result outside [-2^63, 2^63) is refused, a float printed as
# a default ostream prints it, and so is an integer a float cannot hold,
# whose message runs on to a second line (prim_ceil and prim_floor).  The
# message for an integer that lost precision spells "occurred" from 2.30.0.
if upstreamAtLeast 2.29.0; then
  refused "ceil of a float past the integer range" 'builtins.ceil 1.0e300'
  refused "ceil of infinity" 'builtins.ceil (1.0e308 * 10)'
  refused "floor of minus infinity" 'builtins.floor (-1.0e308 * 10)'
  refused "ceil of a float that is 2^63" 'builtins.ceil 9223372036854775807.0'
  refusedAtPosition "ceil of the largest integer" 'builtins.ceil 9223372036854775807'
  refused "the second line of a refused integer" 'builtins.floor 9007199254740993'
fi
if upstreamAtLeast 2.30.0; then
  refusedAtPosition "floor of an integer a float cannot hold" 'builtins.floor 9007199254740993'
  refusedAtPosition "ceil of an integer that rounds to -2^63" 'builtins.ceil (-9223372036854775807)'
fi
if upstreamAtLeast 2.33.0; then
  refusedAtPosition "a comparison of two types" 'builtins.lessThan 1 "a"'
  refusedAtPosition "a comparison of an incomparable type" 'true < false'
fi
echo

echo "== what ceil and floor give at the ends of the integer range =="
check "floor of -2^63" 'builtins.floor (-9223372036854775808.0)'
check "ceil of the largest float below 2^63" 'builtins.ceil 9223372036854774784.0'
echo

echo "== which argument a builtin checks first =="
# The earlier argument is of the wrong type and the later one throws, so
# the error says which one the builtin checked first.
for call in 'builtins.hasAttr 1' 'builtins.getAttr 1' 'builtins.catAttrs 1' 'builtins.match 1' \
  'builtins.split 1' 'builtins.compareVersions 1' 'builtins.toFile 1' 'builtins.concatStringsSep 1' \
  'builtins.appendContext 1' 'builtins.bitAnd "x"' 'builtins.bitOr "x"' 'builtins.bitXor "x"' \
  'builtins.removeAttrs 1' 'builtins.intersectAttrs 1' 'builtins.findFile [ 1 ]' 'builtins.substring 0 "x"' \
  'builtins.replaceStrings [ ] [ "a" ]' 'builtins.concatMap 1' 'builtins.any 1' 'builtins.all 1' \
  'builtins.partition 1' 'builtins.groupBy 1' "builtins.foldl' 1 0"; do
  refused "$call, before the argument after it" "$call (throw \"later\")"
done
refused "substring checks its start before it forces the length" 'builtins.substring (-1) (throw "later") "s"'
refused "concatMap checks its function for an empty list" 'builtins.concatMap 1 [ ]'
refused "concatMap checks each result as its call returns, ahead of a later call's throw" 'builtins.tryEval (builtins.concatMap (x: if x == 1 then 5 else throw "b") [ 1 2 ])'
refused "concatMap refuses a result that is not a list" 'builtins.concatMap (x: 5) [ 1 ]' "while evaluating the return value of the function passed to builtins.concatMap"
refused "foldl' checks its function for an empty list" "builtins.foldl' 1 0 [ ]"
refused "findFile reads an entry with no prefix" 'builtins.findFile [ { path = throw "path"; } ] "x"'
echo

echo "== what a partial application of a builtin forces =="
# A primop runs only once it has every argument, and until then its
# application holds the arguments it has been given unevaluated, so a
# partial application forces none of them, and the call that gives the
# last forces them as the primop does.
check "a partial application forces none of its arguments" 'builtins.isFunction (builtins.zipAttrsWith (throw "a"))'
check "a partial application of two arguments forces neither" "builtins.isFunction (builtins.foldl' (throw \"a\") (throw \"b\"))"
check "a partial application foldl' makes of its accumulator and an element forces neither" "builtins.isFunction (builtins.foldl' builtins.foldl' (throw \"a\") [ (throw \"b\") ])"
refused "the call that gives the last argument forces the one held first" 'let f = builtins.add (throw "a"); in f (throw "b")'
check "a held argument is evaluated once across two calls that give the last" 'let f = builtins.add (builtins.trace "x" 1); in f 2 + f 3'
check "a held argument is evaluated by no force of the partial application" 'let f = builtins.add (builtins.trace "x" 1); in builtins.seq f 0'
check "a partial application holds a list without forcing its elements" 'builtins.seq (builtins.replaceStrings [ (throw "a") ]) true'
# shellcheck disable=SC2016
check "a partial application holds an interpolated string without forcing it" 'builtins.isFunction (builtins.getAttr "${throw "a"}")'
echo

echo "== how a builtin refuses a list or set of the wrong type =="
refused "a list argument that is not a list" 'builtins.map (x: x) 1'
refused "a set argument that is not a set" 'builtins.attrNames [ ]'
refused "a list element that is not a set" 'builtins.catAttrs "a" [ 1 ]'
echo

echo "== which builtins call a set with __functor =="
check "a set with __functor is a function to the builtins that call one" 'let f = { __functor = self: x: x > 1; }; v = [ (builtins.filter f [ 1 2 ]) (builtins.any f [ 2 ]) (builtins.partition f [ 1 2 ]) ]; in builtins.deepSeq v v'
# A functor is forced inside the call it makes (callFunction in eval.cc), so
# one that takes calls of its own to force has them two levels below the
# caller's.
withConfig "max-call-depth = 6" check "a functor that takes three calls to force is called" '{ __functor = (let f = n: if n == 0 then (self: x: x) else f (n - 1); in f 3); } 1'
withConfig "max-call-depth = 6" refusedAtPosition "a functor that takes four calls to force is refused" '{ __functor = (let f = n: if n == 0 then (self: x: x) else f (n - 1); in f 4); } 1'
echo

echo "== what partition forces =="
refused "partition forces each element" 'builtins.partition (x: true) [ (throw "element") ]'
echo

# A mapAttrs or zipAttrsWith value is upstream's app value of an inner
# one, the function applied to the name, which holds its value once
# forced, so a value retried after that value's application failed, or
# forced again while it is applied, applies the function to the name no
# more.
echo "== what a mapAttrs or zipAttrsWith value retried applies again =="
# shellcheck disable=SC2016
check "a mapAttrs value retried after a failure applies the function to the name once" 'let s = builtins.mapAttrs (n: builtins.trace "inner ${n}" (v: throw "x")) { a = 1; }; v = [ (builtins.tryEval s.a).success (builtins.tryEval s.a).success ]; in builtins.deepSeq v v'
# shellcheck disable=SC2016
check "a zipAttrsWith value retried after a failure applies the function to the name once" 'let s = builtins.zipAttrsWith (n: builtins.trace "inner ${n}" (vs: throw "x")) [ { a = 1; } ]; v = [ (builtins.tryEval s.a).success (builtins.tryEval s.a).success ]; in builtins.deepSeq v v'
# shellcheck disable=SC2016
refusedAtPosition "a mapAttrs value forced again while its function's value is applied applies the function to the name once" 'let s = builtins.mapAttrs (n: builtins.trace "inner ${n}" (v: s.a)) { a = 1; }; in s.a' "inner a"
# shellcheck disable=SC2016
refusedAtPosition "a zipAttrsWith value forced again while its function's value is applied applies the function to the name once" 'let s = builtins.zipAttrsWith (n: builtins.trace "inner ${n}" (vs: s.a)) [ { a = 1; } ]; in s.a' "inner a"
echo

echo "== what a list builtin refuses =="
# A negative genList length, in the same words at every release; an empty
# head or tail and an index out of bounds name the builtin from 2.26.0
# (primops.cc).  Some releases report these at a position, so the message
# line is the one compared.
refusedAtPosition "genList of a negative length" 'builtins.genList (x: x) (-1)'
if upstreamAtLeast 2.26.0; then
  refusedAtPosition "head of an empty list" 'builtins.head [ ]'
  refusedAtPosition "tail of an empty list" 'builtins.tail [ ]'
  refusedAtPosition "elemAt past the end" 'builtins.elemAt [ 1 ] 5'
fi
echo

echo "== what a call, a select and abort refuse =="
refusedAtPosition "a missing argument is reported before an unexpected one" '({ a }: a) { b = 1; }' "from call site"
refusedAtPosition "a missing argument names an anonymous function" '({ a }: a) { }' "from call site"
refusedAtPosition "a function a let binds is named by its binding" 'let f = { a }: a; in f { }' "from call site"
refusedAtPosition "a function a set binds names the function its body is too" '{ f = x: { a }: a; }.f 1 { }' "from call site"
refusedAtPosition "a function under an assert is anonymous" 'let f = assert true; { a }: a; in f { }' "from call site"
refusedAtPosition "a function a formal defaults to is anonymous" '({ g ? { a }: a }: g { }) { }' "from call site"
refused "an argument that is not a set" '({ a }: a) 1' "while evaluating the value passed for the lambda argument"
refusedAtPosition "a select names the attribute its set lacks" '{ a = 1; }.b'
refused "a select into a value that is not a set" 'let v = 1; in v.a' "while selecting an attribute"
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
refused "a select reads a name before the value it selects from" '{ a = throw "x"; }.a.${throw "y"}'
refused "abort reports the message it was given" 'abort "boom"'
refusedAtPosition "a call of a value that is not a function" '1 2'
refusedAtPosition "a call of a set without __functor" '{ a = 1; } 2'
refusedAtPosition "a functor that gives a value that is not a function, its argument unforced" 'builtins.any { __functor = self: 1; } [ (throw "elem") ]'
echo

echo "== what the one overflowing division refuses =="
# 2.25.0 names the operands, as for any overflow (prim_div in primops.cc);
# 2.24.9 words its own check.  Some releases report it at a position, so the
# message line is the one compared.
if upstreamAtLeast 2.25.0; then
  refusedAtPosition "minBound divided by -1" 'builtins.div (-9223372036854775807 - 1) (-1)'
fi
echo

# Upstream prints a function's name as its binding spells it, and an
# argument's or attribute's name as it prints a symbol: bare when it is an
# identifier, otherwise as a string literal.  A formal is always an
# identifier.
echo "== how a call and a select print a name =="
refusedAtPosition "a function is named by its binding as written" '{ "a b" = { a }: a; }."a b" { }' "from call site"
refusedAtPosition "a missing argument prints bare" "({ a'-b }: 1) { }" "from call site"
refusedAtPosition "an unexpected argument that is not an identifier prints as a string" '({ }: null) { "a b" = 1; }' "from call site"
refusedAtPosition "an unexpected argument that starts with a digit prints as a string" '({ }: null) { "1x" = 1; }' "from call site"
refusedAtPosition "an unexpected argument that is a keyword prints as a string" '({ }: null) { "if" = 1; }' "from call site"
# The \${ is Nix's escaped interpolation, not the shell's.
# shellcheck disable=SC2016
refusedAtPosition "an unexpected argument prints with its quote and interpolation escaped" '({ }: null) { "a\"b\${c" = 1; }' "from call site"
refusedAtPosition "a select names a missing attribute that is not an identifier as a string" '{ a = 1; }."b c"'
refusedAtPosition "a select names a missing keyword attribute as a string" '{ a = 1; }."if"'
# shellcheck disable=SC2016
refusedAtPosition "a select names a missing dynamic attribute as a string" '{ a = 1; }.${"1x"}'
echo

echo "== what builtins holds =="
# addConstant installs builtins in the set it is building too (eval.cc).
check "builtins holds itself" 'builtins.builtins == builtins && builtins.builtins.builtins ? map'
echo

# The argument a call names is the first of its kind in symbol order, and
# a name's place there is where the evaluator first interned it: these
# names at startup, in another order than the source gives them and, but
# for x and the empty name, than their own.
echo "== the order upstream interns names as it starts =="
refusedAtPosition "a name of the derivation wrapper before a program's" '({ }: null) { zzz = 1; x = 2; }' "from call site"
refusedAtPosition "a static symbol before a primop's name" '({ }: null) { map = 1; outPath = 2; }' "from call site"
refusedAtPosition "a static symbol of the parser's before a constant's name" '({ }: null) { null = 1; or = 2; }' "from call site"
refusedAtPosition "primops in the order a file registers them" '({ }: null) { seq = 1; throw = 2; }' "from call site"
# A file's primops register as its static initializers run.  The release
# builds of 2.27.0 through 2.34 compile libexpr's files apart and link
# them under GCC's link-time optimization, which merges every file's
# initializers into one function that runs them in the reverse of link
# order (compare_ctor, gcc/ipa.cc): 2.34.9 registers fetchTree.cc's
# primops, then fetchMercurial.cc's, then context.cc's, then primops.cc's.
# 2.24.9 links the files without it, and 2.35.0 compiles them as one unity
# build, both in the order nova-nix follows.
if ! upstreamAtLeast 2.27.0 || upstreamAtLeast 2.35.0; then
  refusedAtPosition "primops.cc's primops before primops/context.cc's" '({ }: null) { getContext = 1; toString = 2; }' "from call site"
  refusedAtPosition "primops/context.cc's primops before fetchMercurial.cc's" '({ }: null) { fetchMercurial = 1; unsafeDiscardStringContext = 2; }' "from call site"
  refusedAtPosition "fetchMercurial.cc's primop before fetchTree.cc's" '({ }: null) { fetchGit = 1; fetchMercurial = 2; }' "from call site"
fi
refusedAtPosition "a primop's name before the derivation wrapper's" '({ }: null) { commonAttrs = 1; toString = 2; }' "from call site"
refusedAtPosition "the empty name as a static symbol" '({ }: null) { zz = 1; "" = 2; }' "from call site"
refusedAtPosition "the first missing argument in symbol order" '({ aa, value }: 1) { }' "from call site"
# addConstant installs an impure-only constant, and interns its names,
# only outside pure-eval (eval.cc).
refusedAtPosition "an impure-only constant's name at startup" '({ zz, currentTime }: 1) { }' "from call site"
withConfig "pure-eval = true" refusedAtPosition "no impure-only constant's name at startup under pure-eval" '({ zz, currentTime }: 1) { }' "from call site"
# __json is a static symbol from 2.30.0, requiredSystemFeatures from 2.36.0.
# Each comes after a name that precedes it in name order, so only symbol
# order puts it first.
if upstreamAtLeast 2.30.0; then
  refusedAtPosition "__json as a static symbol" '({ }: null) { A = 1; __json = 2; }' "from call site"
fi
if upstreamAtLeast 2.36.0; then
  refusedAtPosition "requiredSystemFeatures as a static symbol" '({ }: null) { aaa = 1; requiredSystemFeatures = 2; }' "from call site"
fi
echo

# listToAttrs, groupBy and fromJSON intern each name of the set they build as
# they meet it, rather than in name order, so the argument a call names and
# the pair a set comparison decides at are the first the builtin met.
# Neither evaluator interns these names at startup.
echo "== the order a builtin interns the names of a set it builds =="
refusedAtPosition "listToAttrs in list order" '({ }: null) (builtins.listToAttrs [ { name = "zb"; value = 1; } { name = "za"; value = 2; } ])' "from call site"
# From 2.30.0 every name is read before any element's value.
if upstreamAtLeast 2.30.0; then
  refused "listToAttrs reads every name before an element's value" 'builtins.listToAttrs [ { name = "a"; } { name = throw "x"; value = 1; } ]'
fi
refusedAtPosition "groupBy in the order its function names the groups" '({ }: null) (builtins.groupBy (x: x) [ "zb" "za" ])' "from call site"
refusedAtPosition "fromJSON in document order" '({ }: null) (builtins.fromJSON "{\"zb\": 1, \"za\": 2}")' "from call site"
refusedAtPosition "fromJSON a member's name before the names in its value" '({ }: null) (let j = builtins.fromJSON "{\"zb\": {\"za\": 1}}"; in j // builtins.head (builtins.attrValues j))' "from call site"
# catAttrs interns its name before it forces its list (prim_catAttrs in
# primops.cc), whatever the list holds.
refusedAtPosition "catAttrs its name, given an empty list too" '({ }: null) (builtins.seq (builtins.catAttrs "zb" [ ]) (builtins.listToAttrs [ { name = "za"; value = 1; } { name = "zb"; value = 2; } ]))' "from call site"
refused "a set comparison over two sets listToAttrs built" 'builtins.listToAttrs [ { name = "zb"; value = throw "b"; } { name = "za"; value = 1; } ] == builtins.listToAttrs [ { name = "zb"; value = 1; } { name = "za"; value = throw "a"; } ]'
echo

echo "== a value whose force failed fails again without evaluating again =="
# From 2.34.0 a value whose force threw keeps what it threw, a thunk and an
# application a builtin made alike, and a later force throws that again
# without evaluating (handleEvalExceptionForThunk, handleEvalExceptionForApp
# and handleEvalFailed in eval.cc), so what the value traces is traced once,
# where 2.24.9 evaluates it again.  The kept error has the lines of context
# its first failure gathered until something caught it.
if upstreamAtLeast 2.34.0; then
  check "a thunk forced twice through tryEval" 'let x = builtins.trace "t" (throw "x"); l = [ (builtins.tryEval x).success (builtins.tryEval x).success ]; in builtins.deepSeq l l'
  check "an attribute forced twice through tryEval" 'let s = { a = builtins.trace "t" (throw "x"); }; l = [ (builtins.tryEval s.a).success (builtins.tryEval s.a).success ]; in builtins.deepSeq l l'
  check "a call bound to a name forced twice" 'let f = x: builtins.trace "t" (throw "x"); y = f 1; l = [ (builtins.tryEval y).success (builtins.tryEval y).success ]; in builtins.deepSeq l l'
  check "an element map applies forced twice" 'let m = map (x: builtins.trace "t" (throw "x")) [ 1 ]; l = [ (builtins.tryEval (builtins.head m)).success (builtins.tryEval (builtins.head m)).success ]; in builtins.deepSeq l l'
  check "an attribute mapAttrs applies forced twice" 'let s = builtins.mapAttrs (n: v: builtins.trace "t" (throw "x")) { a = 1; }; l = [ (builtins.tryEval s.a).success (builtins.tryEval s.a).success ]; in builtins.deepSeq l l'
  check "an attribute a with supplies forced twice" 'with { x = builtins.trace "t" (throw "x"); }; let l = [ (builtins.tryEval x).success (builtins.tryEval x).success ]; in builtins.deepSeq l l'
  check "a formal's default forced twice" '({ a ? builtins.trace "t" (throw "x") }: let l = [ (builtins.tryEval a).success (builtins.tryEval a).success ]; in builtins.deepSeq l l) { }'
  check "a failed assert forced twice" 'let x = builtins.trace "t" (assert false; 1); l = [ (builtins.tryEval x).success (builtins.tryEval x).success ]; in builtins.deepSeq l l'
  refused "an abort forced again for the message of an error context" 'let x = builtins.trace "traced-once" (abort "a"); in builtins.addErrorContext (builtins.seq x "m") x' traced-once
  refused "infinite recursion forced again for the message of an error context" 'let x = builtins.seq (builtins.trace "traced-once" 1) x; in builtins.addErrorContext (builtins.seq x "m") x' traced-once
  refusedAtPosition "the call depth's ceiling forced again for the message of an error context" 'let f = n: f (n + 1); x = builtins.trace "traced-once" (f 0); in builtins.addErrorContext (builtins.seq x "m") x' traced-once
  refused "a failure forced again carries the lines its first force gathered" 'let x = builtins.addErrorContext "inner" (throw "boom"); a = builtins.tryEval (builtins.addErrorContext "first-ctx" x); in builtins.seq a.success (builtins.addErrorContext "second-ctx" x)' first-ctx
  withFlags "--json" refusedAtPosition "--json names a value whose force failed an error" 'let s = { b = throw "a"; }; in builtins.seq (builtins.tryEval s.b).success s'
  # The force that finds a value forced again while the value's own force
  # runs makes it failed too, so once something inside that force has
  # caught the recursion, a later force throws it again with the lines it
  # gathered, and the value's own force writes over it as it ends.  Only
  # 2.36.0's builtins.addErrorContext, keeping the value's error whatever
  # its message does, lets the force go on past the recursion.
  if upstreamAtLeast 2.36.0; then
    refused "a value forced again while its force runs, the recursion caught, throws it again with its lines" 'let x = let a = builtins.tryEval (builtins.addErrorContext (builtins.addErrorContext "inner" (builtins.seq x "m")) (throw "v")); in builtins.seq a.success (builtins.addErrorContext "second" x); in x' inner
    check "a value forced again while its force runs, the recursion caught, has the value its force gives" 'let x = let a = builtins.tryEval (builtins.addErrorContext (builtins.seq x "m") (throw "v")); in builtins.seq a.success 1; in x + x'
    # An element map makes is not marked while it is forced, so a force
    # that re-enters it applies the function again.  At the call depth's
    # ceiling the deepest of those fails and leaves the element failed,
    # which the error context's message drops, and each force above writes
    # its value over what the force below left.
    withConfig "max-call-depth = 10" check "an element a re-entry at the call depth's ceiling left failed has the value its force gives" 'let xs = map (x: (builtins.tryEval (builtins.addErrorContext (builtins.seq (builtins.elemAt xs 0) "m") (throw "v"))).success) [ 0 ]; in builtins.elemAt xs 0'
    # The same, reached while a mapAttrs value's function is applied to the
    # name: each force above the deepest keeps its own value for the name
    # though the attribute is failed, and goes on to the attribute's value.
    withConfig "max-call-depth = 10" check "an attribute mapAttrs makes, which a re-entry at the call depth's ceiling left failed, has the value its force gives" 'let s = builtins.mapAttrs (n: builtins.seq (builtins.tryEval (builtins.addErrorContext (builtins.seq s.a "m") (throw "v"))) (v: v)) { a = 1; }; in s.a'
  fi
fi
echo

echo "== an imported file is evaluated once, whatever its evaluation does =="
# From 2.34.0 every import of a file forces the one thunk fileEvalCache
# holds for it (evalFile in eval.cc), so a file whose evaluation failed
# throws that failure again without evaluating, and one imported while its
# evaluation runs is infinite recursion, where 2.24.9 evaluates the file
# again at each import and recurses until the call depth's ceiling.
printf 'builtins.trace "t" (throw "x")\n' >"$fixture/traced-throw.nix"
printf 'builtins.addErrorContext "inner" (throw "boom")\n' >"$fixture/context-throw.nix"
printf 'import ./self-import.nix\n' >"$fixture/self-import.nix"
printf 'import ./cycle-b.nix\n' >"$fixture/cycle-a.nix"
printf '1 + import ./cycle-a.nix\n' >"$fixture/cycle-b.nix"
if upstreamAtLeast 2.34.0; then
  check "a file whose evaluation failed, imported twice through tryEval" '(builtins.tryEval (import ./traced-throw.nix)).success || (builtins.tryEval (import ./traced-throw.nix)).success'
  refused "a failed file imported again carries the lines its first import gathered" 'let a = builtins.tryEval (builtins.addErrorContext "first-ctx" (import ./context-throw.nix)); in builtins.seq a.success (builtins.addErrorContext "second-ctx" (import ./context-throw.nix))' first-ctx
  refusedAtPosition "a file that imports itself" 'import ./self-import.nix'
  refusedAtPosition "a file imported back while its evaluation runs" 'import ./cycle-a.nix'
fi
echo

echo "== where an infinite recursion starts =="
# From 2.36.0 the force running a value whose black hole is forced again
# adds a line with no position, entering the infinite recursion, printed
# without --show-trace too (handleEvalExceptionForThunk in eval.cc), so the
# trace parts the cycle, the lines under it, from the code that led into
# it.  A force the error only passes through adds none, and a value that
# keeps the error raises it again with the one line.  A copy of the error
# thrown again names the value as the error did, so inside the force of
# that value, once something there has caught the recursion, the copy
# gets the line.  A row whose other lines have a position or name a
# builtin's call, which nova-nix does not print, compares the line alone.
printf 'let t = builtins.tryEval (builtins.addErrorContext (builtins.seq (import ./kept-b.nix) "m") (throw "v")); in builtins.seq t.success (import ./kept-b.nix)\n' >"$fixture/kept-a.nix"
printf 'builtins.addErrorContext "in-kb" (import ./kept-a.nix)\n' >"$fixture/kept-b.nix"
if upstreamAtLeast 2.36.0; then
  refusedUnderLines "a binding that is itself" 'let x = x; in x'
  refusedUnderLines "a binding that is its own operand, the line above the operand's" 'let x = x + 1; in x'
  refusedAtPosition "an attribute that selects itself" 'let s = { a = s.a; }; in s.a' "the infinite recursion"
  refusedAtPosition "a recursive set's attribute that is itself" 'rec { a = a; }.a' "the infinite recursion"
  refusedUnderLines "a cycle through two bindings, entered at the one forced first" 'let a = builtins.addErrorContext "in-a" b; b = builtins.addErrorContext "in-b" a; in builtins.addErrorContext "outer" a'
  refusedAtPosition "infinite recursion inside tryEval" 'builtins.tryEval (let x = x; in x)' "the infinite recursion"
  refusedAtPosition "a genericClosure element that is the closure's own, entered at the closure" 'let s = builtins.genericClosure { startSet = [ (builtins.head s) ]; operator = x: [ ]; }; in s' "the infinite recursion"
  refusedUnderLines "a kept infinite recursion forced again for an error context's message" 'let x = x; in builtins.addErrorContext (builtins.seq x "m") x'
  refusedAtPosition "a cycle whose error context's message forces again a value the failure left failed, entered once" 'let x = builtins.addErrorContext (builtins.seq y "m") y; y = x; in x' "the infinite recursion"
  refusedAtPosition "a kept infinite recursion forced again past tryEval, with its one line" 'let x = x; a = builtins.tryEval (builtins.addErrorContext (builtins.seq x "m") (throw "v")); in builtins.seq a.success (builtins.addErrorContext "second" x)' "the infinite recursion"
  refusedAtPosition "a file that imports itself, entered at its first import" 'import ./self-import.nix' "the infinite recursion"
  refusedAtPosition "a file imported back while its evaluation runs, entered at its first import" 'import ./cycle-a.nix' "the infinite recursion"
  refusedAtPosition "a value forced again inside its own force, the recursion caught, entered once" 'let x = let a = builtins.tryEval (builtins.addErrorContext (builtins.addErrorContext "inner" (builtins.seq x "m")) (throw "v")); in builtins.seq a.success (builtins.addErrorContext "second" x); in x' "the infinite recursion"
  refusedAtPosition "a kept recursion thrown again inside the force of the value it names, by a value keeping it" 'let x = let a = builtins.tryEval (builtins.addErrorContext (builtins.seq y "m") (throw "v")); in builtins.seq a.success y; y = builtins.addErrorContext "in-y" x; in x' "the infinite recursion"
  refusedAtPosition "a kept recursion thrown again by a value keeping what another threw again" 'let x = let a = builtins.tryEval (builtins.addErrorContext (builtins.seq y "m") (throw "v")); b = builtins.tryEval (builtins.addErrorContext (builtins.seq z "m") (throw "w")); in builtins.seq a.success (builtins.seq b.success z); y = builtins.addErrorContext "in-y" x; z = builtins.addErrorContext "in-z" y; in x' "the infinite recursion"
  refusedAtPosition "a file whose recursion is thrown again inside its first import" 'import ./kept-a.nix' "the infinite recursion"
fi
echo

echo "== when builtins.addErrorContext forces its message =="
check "not when its value evaluates" 'builtins.addErrorContext (throw "a") 1'
check "a throw inside it stays catchable" '(builtins.tryEval (builtins.addErrorContext "c" (throw "x"))).success'
refused "a throw inside it is the failure, with the message a line of its trace" 'builtins.addErrorContext "ctx-marker" (throw "x")' ctx-marker
# 2.36.0 keeps the value's failure whatever evaluating the message does,
# with a line naming the message's own failure (prim_addErrorContext in
# primops.cc), as nova-nix does; earlier releases let the message's failure
# escape in its place.
if upstreamAtLeast 2.36.0; then
  refused "a message that throws leaves the failure, with a line naming its own" 'builtins.addErrorContext (throw "a") (throw "b")' "another error occurred: a"
  check "a message that does not coerce leaves a throw catchable" 'builtins.tryEval (builtins.addErrorContext 1 (throw "x"))'
fi
echo

echo "== what getAttr, toJSON and a regex refuse =="
# In the same words at every release (primops.cc, value-to-json.cc).  Some
# releases report them at a position, so the message line is the one
# compared.
refusedAtPosition "getAttr of a missing attribute, under its line" 'builtins.getAttr "x" { }' "set under consideration"
refusedAtPosition "getAttr of a missing name that needs quoting" 'builtins.getAttr "a b" { }'
refusedAtPosition "toJSON of a function" 'builtins.toJSON (x: x)'
refusedAtPosition "toJSON of a built-in function" 'builtins.toJSON [ builtins.map ]'
refusedAtPosition "an invalid regular expression" 'builtins.match "(" "a"'
echo

echo "== what a builtin refuses of an attribute it requires =="
# Refused as getAttr refuses it, under the line each builtin gives it
# (EvalState::getAttr in eval.cc, primops.cc); genericClosure looks up its
# operator only once its start set is not empty.
refused "genericClosure without a start set" 'builtins.genericClosure { operator = x: [ ]; }' "argument to builtins.genericClosure"
refused "genericClosure without an operator" 'builtins.genericClosure { startSet = [ { key = 1; } ]; }' "argument to builtins.genericClosure"
check "genericClosure of an empty start set needs no operator" 'builtins.genericClosure { startSet = [ ]; }'
# The operator is forced as a function under a line of its own
# (forceFunction), once the start set is not empty.
refused "genericClosure of an operator that is not a function, under its line" 'builtins.genericClosure { startSet = [ 1 ]; operator = 1; }' "'operator' attribute passed as argument to builtins.genericClosure"
check "genericClosure of an empty start set does not force its operator" 'builtins.genericClosure { startSet = [ ]; operator = 1; }'
refused "derivationStrict without a name" 'derivationStrict { }' "argument to builtins.derivationStrict"
refused "a search path entry without a path" 'builtins.findFile [ { prefix = "x"; } ] "x"' "the __nixPath"
# genericClosure's line printing the element is 2.33.0's; 2.32.0 and
# earlier word it otherwise.
if upstreamAtLeast 2.33.0; then
  refused "a genericClosure element without a key, under its line" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: [ { a = 1; } ]; }' "element { a = 1; }"
  refused "a genericClosure element that is not a set, under its line" 'builtins.genericClosure { startSet = [ 1 ]; operator = x: [ ]; }' "element 1"
fi
echo

echo "== which keys genericClosure takes as one =="
# The keys seen are held in a map ordered as lessThan orders values
# (CompareValues in primops.cc), so keys that order the same are one key,
# and two it cannot order are refused where an insertion compares them:
# with the key at the root of the map first, and under the element of the
# least key the new one cannot be ordered with.  The values in the message
# and the lines naming the two elements are 2.33.0's.
check "genericClosure takes an integer and the float equal to it as one key, the first it met" 'let kept = map (e: builtins.typeOf e.key) (builtins.genericClosure { startSet = [ { key = 1; } { key = 1.0; } { key = 2.0; } { key = 2; } ]; operator = x: [ ]; }); in builtins.deepSeq kept kept'
check "genericClosure takes one key of a type that has no order" 'builtins.genericClosure { startSet = [ { key = null; } ]; operator = x: [ ]; }'
# The last two keys cannot be ordered, the float equal to the integer past
# 2^53 before a number and a string, and are never compared: the third
# goes left of the first, where the second went right.
check "genericClosure takes a key it cannot order with one it is not compared with" 'builtins.genericClosure { startSet = [ { key = [ 9007199254740992 7 ]; } { key = [ 9007199254740993 "s" ]; } { key = [ 9007199254740992.0 5 ]; } ]; operator = x: [ ]; }'
if upstreamAtLeast 2.33.0; then
  refused "genericClosure refuses keys of two types, under the element compared" 'builtins.genericClosure { startSet = [ { key = 1; } { key = "a"; } ]; operator = x: [ ]; }' 'comparing element { key = "a"; }'
  refused "genericClosure refuses keys of two types, under the element compared with" 'builtins.genericClosure { startSet = [ { key = 1; } { key = "a"; } ]; operator = x: [ ]; }' "with element { key = 1; }"
  refused "genericClosure refuses two keys of a type that has no order" 'builtins.genericClosure { startSet = [ { key = { }; } { key = { }; } ]; operator = x: [ ]; }' "with element { key = { }; }"
  refused "genericClosure compares a key with the root of its map, and names the least key" 'builtins.genericClosure { startSet = [ { key = 1; } { key = 2; } { key = 3; } { key = "a"; } ]; operator = x: [ ]; }' "with element { key = 1; }"
  refused "genericClosure compares a key with the root a rotation to the right left" 'builtins.genericClosure { startSet = [ { key = 3; } { key = 2; } { key = 1; } { key = "a"; } ]; operator = x: [ ]; }' "with element { key = 1; }"
  refused "genericClosure compares a key with the root a rotation right then left left" 'builtins.genericClosure { startSet = [ { key = 1; } { key = 3; } { key = 2; } { key = "a"; } ]; operator = x: [ ]; }' "with element { key = 1; }"
  refused "genericClosure compares a key with the root a rotation left then right left" 'builtins.genericClosure { startSet = [ { key = 3; } { key = 1; } { key = 2; } { key = "a"; } ]; operator = x: [ ]; }' "with element { key = 1; }"
  refused "genericClosure prints the elements once it has compared the key with each key seen" 'builtins.genericClosure { startSet = [ { key = [ { a = 9007199254740992; } 1 ]; } { key = [ { a = 9007199254740992.0; } 0 ]; } { key = [ { a = 9007199254740993; } (1 + 1) ]; } ]; operator = x: [ ]; }' "comparing element { key = [ { a = 9007199254740993; } 2 ]; }"
  refused "genericClosure compares a key with the keys on its way down the map" 'builtins.genericClosure { startSet = [ { key = [ 2 1 ]; } { key = [ 1 "x" ]; } { key = [ 3 1 ]; } { key = [ 1 5 ]; } ]; operator = x: [ ]; }' 'with element { key = [ 1 "x" ]; }'
fi
echo

echo "== the lines genericClosure gives its failures =="
# The argument and the start set are forced as a set and a list under a
# line each, which a value of another type gains and a failure to evaluate
# does not (forceAttrs and forceList, prim_genericClosure in primops.cc).
refused "genericClosure of an argument that is not a set, under its line" 'builtins.genericClosure 1' "the first argument passed to builtins.genericClosure"
refused "genericClosure of a start set that is not a list, under its line" 'builtins.genericClosure { startSet = 1; }' "the 'startSet' attribute passed as argument to builtins.genericClosure"
refused "genericClosure of an operator's result that is not a list, under its line" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: 1; }' 'the return value of the `operator` passed to builtins.genericClosure'
# Each element an operator returns is forced as it returns, before the
# operator is called on the next element.
refused "genericClosure forces the elements an operator returns before it calls the operator again" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: if x.key == 1 then [ { key = 2; } (throw "second") ] else throw "first"; }'
# The lines printing an element are 2.33.0's: the element an operator was
# called on, as it is once the failure reaches the line, and an element
# that fails, which prints as a thunk.  Upstream brackets its
# marker for a thunk in guillemets (U+00AB, U+00BB), written as escapes
# to keep this file ASCII.
if upstreamAtLeast 2.33.0; then
  thunkMarker=$(printf '\302\253thunk\302\273')
  refused "genericClosure calls its operator under a line printing the element" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: throw "op"; }' "operator on genericClosure element { key = 1; }"
  refused "genericClosure prints the element as the operator left it" 'builtins.genericClosure { startSet = [ { key = 1; a = 1 + 1; b = 1 + 1; } ]; operator = x: builtins.seq x.a (throw "op"); }' "element { a = 2; b = $thunkMarker; key = 1; }"
  refused "genericClosure forces the elements an operator returns under the operator's line" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: [ (throw "e") ]; }' "operator on genericClosure element { key = 1; }"
  refused "genericClosure forces an element an operator returns after one whose key it has seen" 'builtins.genericClosure { startSet = [ { key = 1; } ]; operator = x: [ { key = 1; } (throw "after") ]; }' "operator on genericClosure element { key = 1; }"
  refused "a genericClosure element that fails, under its line" 'builtins.genericClosure { startSet = [ (throw "x") ]; operator = x: [ ]; }' "in genericClosure element $thunkMarker"
fi
echo

echo "== the lines builtins.toString gives its failures =="
# A value no coercion takes gains a line naming the argument, and so does a
# failure to evaluate an element of a list; a refused element is under its
# own line as well.  A failure to evaluate the argument itself gains none.
# Without --show-trace upstream stops printing a failure's lines once their
# count passes three, a line with a position counting twice, where nova-nix
# prints them all.  From 2.36.0 upstream gives a set's outPath a line with a
# position, which pushes the argument's line past that count, so there the
# outPath row compares the outPath's line.
refused "toString of a set no coercion takes, under the argument's line" 'toString { }' "while evaluating the first argument passed to builtins.toString"
if upstreamAtLeast 2.36.0; then
  # The ` is the line's, not the shell's.
  # shellcheck disable=SC2016
  refused "toString of a set whose outPath no coercion takes, under the outPath's line" 'toString { outPath = { }; }' 'the `outPath` attribute'
else
  refused "toString of a set whose outPath no coercion takes, under the argument's line" 'toString { outPath = { }; }' "while evaluating the first argument passed to builtins.toString"
fi
refused "toString of an element no coercion takes, under the argument's line" 'toString [ { } ]' "while evaluating the first argument passed to builtins.toString"
refused "toString of an element no coercion takes, under the element's line" 'toString [ { } ]' "while evaluating one element of the list"
refused "toString of an element that fails to evaluate, under the argument's line" 'toString [ (throw "e") ]' "while evaluating the first argument passed to builtins.toString"
echo

echo "== what fromJSON reads =="
check "every escape JSON defines" 'builtins.toJSON (builtins.fromJSON "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u00e9\\ud83d\\ude00\"")'
check "numbers at the Nix integer bounds" 'builtins.fromJSON "[ -0, 1E2, -9223372036854775808, 9223372036854775807, 18446744073709551616, 1.5e-3 ]"'
# 2.24.9 wraps these to negative ints.
if upstreamAtLeast 2.25.0; then
  refused "an unsigned number past the Nix integer range" 'builtins.fromJSON "18446744073709551615"'
  refused "the first such number in the document, not in key order" 'builtins.fromJSON "{ \"b\": 18446744073709551615, \"a\": 9223372036854775808 }"'
  refused "such a number ahead of a later syntax error" 'builtins.fromJSON "[ 18446744073709551615, nonsense"'
fi
echo

echo "== what fromJSON refuses =="
# nlohmann's exception text, with the line and column its lexer stopped at,
# under the line prim_fromJSON adds, the same at every release.
refused "a trailing comma" 'builtins.fromJSON "[1,]"' "decoding a JSON string"
refused "a missing name separator" 'builtins.fromJSON "{\"a\" 1}"'
refused "an escape JSON does not define" 'builtins.fromJSON "\"\\x\""'
refused "a second line" 'builtins.fromJSON "[1,\n x]"'
refused "a lone surrogate" 'builtins.fromJSON "\"\\ud800\""'
refused "a float past the double range" 'builtins.fromJSON "1e999"'
refused "an empty document" 'builtins.fromJSON ""'
echo

echo "== where parseDrvName splits a name =="
# Upstream splits at the first dash that a byte other than a letter
# follows (DrvName in names.cc), not only a digit.
check "a dash before a byte that is neither a letter nor a digit" 'let v = map builtins.parseDrvName [ "foo-.bar" "foo--bar" "foo-_1" "foo-+x-1" "foo- 1" ]; in builtins.deepSeq v v'
echo

echo "== what a predicate's result or an argument of the wrong type refuses =="
# forceBool, forceString and forceInt name the type wanted and the value
# found, in the same words at every release (eval.cc).  Some releases
# report them at a position, so the message line is the one compared.
refusedAtPosition "a filter predicate's result that is not a Boolean" 'builtins.filter (x: 1) [ 1 ]'
refusedAtPosition "a sort comparator's result that is not a Boolean" 'builtins.sort (a: b: null) [ 1 2 ]'
refusedAtPosition "hashString of an integer" 'builtins.hashString "sha256" 1'
refusedAtPosition "genList of a float length" 'builtins.genList (x: x) 1.5'
echo

echo "== what throw and abort make of their message =="
check "throw coerces a set's __toString, and stays catchable" '(builtins.tryEval (throw { __toString = self: "m"; })).success'
refused "throw coerces a set's outPath" 'throw { outPath = "from outPath"; }'
refused "abort coerces a set's __toString" 'abort { __toString = self: "m"; }'
refused "throw refuses a message that does not coerce" 'throw 1'
refused "throw coerces a path to the store path of its copy" 'throw ./data.txt'
refused "abort coerces a path to the store path of its copy" 'abort ./data.txt'
echo

echo "== what builtins.toFile refuses =="
toFileDrv='(derivation { name = "d"; system = "x86_64-linux"; builder = "/bin/sh"; })'
refused "toFile refuses an output of a derivation, naming it" "builtins.toFile \"x\" \"\${$toFileDrv}\""
refused "toFile refuses a derivation's every output, ahead of one output" "builtins.toFile \"x\" \"\${$toFileDrv}\${$toFileDrv.drvPath}\""
echo

echo "== what fromTOML makes of a date =="
refused "fromTOML refuses a date" 'builtins.fromTOML "d = 1979-05-27"'
refused "fromTOML refuses a time" 'builtins.fromTOML "t = 07:32:00"'
echo

echo "== how fromTOML reads strings, keys and headers =="
# A document from a file, so that each row holds the TOML as written.
tomlCase() {
  printf '%s\n' "$2" >"$fixture/case.toml"
  check "$1" 'builtins.fromTOML (builtins.readFile ./case.toml)'
}
tomlCase "an apostrophe between escaped quotes" 'x = ["say \"it'\''s\" now", "b"]
t = { d = "the \"user'\''s\" x", v = "1" }'
tomlCase "multi-line strings in an array" "x = [\"\"\"it's\"\"\", '''a \"b\"''', \"c\"]"
tomlCase "a # inside strings" "x = ['C# lib', 'a # b'] # c
y = \"a 3.5\\\" disk # tool\""
tomlCase "the \\u and \\U escapes" 'x = "\U0001F980\u00e9"'
tomlCase "quoted keys in headers" "[target.'cfg(windows)'.dependencies]
a = 1
[[ b . \"c.d]#\" ]] # e"
tomlCase "a table under an array of tables" '[[p]]
name = "a"
[p.q]
r = 1
[[p]]
name = "b"'
# An older release's parser wants a newline there.
if upstreamAtLeast 2.32.0; then
  tomlCase "a header after a value on its line" 'a = 1 [b]'
fi
tomlCase "dotted keys of an inline table" 'x = { a.b = 1, a.c = 2 }'
tomlCase "quotes before the closing quotes" 'x = """"a""""'
tomlCase "a backslash that ends a line" 'x = """a\

  b"""'
# Upstream's message is its parser's own report of the place, so only that
# both refuse is compared.
tomlRefused() {
  printf '%s\n' "$2" >"$fixture/case.toml"
  refusedByBoth "$1" 'builtins.fromTOML (builtins.readFile ./case.toml)'
}
tomlRefused "a second pair on a line" 'x = 1 y = 2'
tomlRefused "a trailing comma in an inline table" 'x = { a = 1, }'
tomlRefused "an inline table over two lines" 'x = { a = 1
}'
tomlRefused "a leading zero" 'x = 01'
tomlRefused "a surrogate escape" 'x = "\uD800"'
tomlRefused "an array of tables over an array written as a value" 'a = []
[[a]]'
tomlRefused "a header into an inline table" 'a = {}
[a.b]'
tomlRefused "a table header naming an array of tables" '[[a]]
[a]'
tomlRefused "an array header naming a table" '[a]
[[a]]'
tomlRefused "a dotted key into an array of tables" '[[t.a]]
[t]
a.c = 2'
tomlRefused "a value over a table of dotted keys" 'a.b = 1
a = 2'
tomlRefused "a value over a table under a header" '[x.y]
[x]
y = 3'
tomlRefused "a value over an array of tables" '[[x.y]]
[x]
y = 3'
tomlRefused "a value over a dotted table of an inline table" 'x = { a.b = 1, a = 2 }'
echo

echo "== what convertHash reads first =="
# Upstream refuses an unknown format as a usage error, printing a hint after
# the message, so the message line is the one compared.
refusedAtPosition "an unknown toHashFormat, ahead of a hash that does not decode" 'builtins.convertHash { hash = "nonsense"; toHashFormat = "bogus"; }'
# A missing hash or toHashFormat is refused as getAttr refuses it, under the
# line locating it (eval.cc).
refused "a missing hash, under its line" 'builtins.convertHash { toHashFormat = "base16"; }' "attribute 'hash'"
refused "a missing toHashFormat, under its line" 'builtins.convertHash { hash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="; }' "attribute 'toHashFormat'"
echo

echo "== what a hash that decodes to the wrong length is refused as =="
# parseLowLevel names the spelling it decoded, the length it decoded to and
# the length the algorithm has (hash.cc); 2.24.14 names the spelling
# otherwise and gives no lengths.  A character outside the alphabet decodes
# to nothing, and a nix32 digest with a bit past its end to a byte too
# many, whatever the algorithm.  A derivation's outputHash, a fetch's
# sha256 and fetchGit's rev are parsed alike.
if upstreamAtLeast 2.34.0; then
  wholeBase64=47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU
  md5Past="md5:8$(printf 'z%.0s' $(seq 25))"
  sha512Past="sha512:4$(printf 'z%.0s' $(seq 102))"
  for hash in 'sha256-AAAA' 'sha256-' 'sha512-AAAA' 'sha1-AAAAAAAAAAAAAAAAAAAAAAAAAAAA' 'md5-AAAA' 'sha256-47DEQpj8HBSa+_TImW+5JCeuQeRkm5NMpJWZG3hSuFU=' "sha256-${wholeBase64}AA" \
    'sha256:e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b85z' 'sha256:0mdqa9w1p6cmli6976v4wi0sw9r4p5prkj7lzfd1877wk11c9c7e' 'sha256:zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz' \
    "sha256:${wholeBase64}A" 'sha256:============================================' "$md5Past" "$sha512Past"; do
    refused "convertHash of $hash" "builtins.convertHash { hash = \"$hash\"; toHashFormat = \"base16\"; }"
  done
  refused "an outputHash of the wrong length" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = "sha256-AAAA"; outputHashAlgo = "sha256"; }).drvPath'
  refused "a fetchurl sha256 of the wrong length, ahead of the download" 'builtins.fetchurl { url = "file:///nonexistent-parity/x"; sha256 = "sha256-AAAA"; }'
  refused "a fetchTarball sha256 of the wrong length, ahead of the download" 'builtins.fetchTarball { url = "file:///nonexistent-parity/x.tar"; sha256 = "sha256-AAAA"; }'
  refused "a fetchGit rev of the wrong length, ahead of the fetch" 'builtins.fetchGit { url = "file:///nonexistent-parity"; rev = "sha1-AAAA"; }'
fi
echo

echo "== what a deprecated hash format name warns of =="
# parseHashFormat warns of base32 as it parses it (hash.cc), and the hash
# is nix32's.
check "base32, which is warned of as a deprecated alias of nix32" 'builtins.convertHash { hash = "sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU="; toHashFormat = "base32"; }'
echo

echo "== what appendContext refuses of its context set =="
# prim_appendContext (context.cc) reads the set with forceAttrs, interns
# path and allOutputs, of which only allOutputs is not interned as the
# evaluator starts, then walks the keys in symbol order.  It refuses a key
# that is not a store path, naming it as a symbol prints, then reads the
# key's value with forceAttrs, its path and allOutputs with forceBool, its
# outputs with forceList and each output name with forceStringNoCtx, in
# that order whatever order they are written in, and refuses all-outputs
# context, or any output context, of a key that does not end in .drv,
# before it reads an output name.  forceBool and forceStringNoCtx give
# their line of context to any failure, forceAttrs and forceList to their
# own refusal alone.  The refusal of a key, of a flag or an output name
# that is of the wrong type and of a key that is not a derivation is
# reported at a position.  The same at every release, but for the context
# an output name may not have, which 2.24.9 names by its encoding.
contextOf() { printf 'builtins.appendContext "x" { "%s" = { %s }; }' "$1" "$2"; }
plainKey="/nix/store/00000000000000000000000000000000-parity-context"
drvKey="/nix/store/00000000000000000000000000000000-parity-context.drv"
refused "a second argument that is not a set" 'builtins.appendContext "x" 1' "builtins.appendContext"
refused "a second argument that fails to evaluate" 'builtins.appendContext "x" (throw "s")'
refusedAtPosition "a key that is not a store path, named as a symbol prints" 'builtins.appendContext "x" { "/tmp/x" = { path = true; }; }'
refused "a value that is not a set" "builtins.appendContext \"x\" { \"$plainKey\" = 1; }" "string context"
refused "a value that fails to evaluate" "builtins.appendContext \"x\" { \"$plainKey\" = throw \"v\"; }"
refusedAtPosition "a path that is not a Boolean" "$(contextOf "$plainKey" 'path = 1;')" "string context"
refusedAtPosition "a path that is a string" "$(contextOf "$plainKey" 'path = "true";')" "string context"
refused "a path that fails to evaluate" "$(contextOf "$plainKey" 'path = throw "p";')" "string context"
refusedAtPosition "an allOutputs that is not a Boolean" "$(contextOf "$drvKey" 'allOutputs = 1;')" "string context"
refused "an allOutputs that fails to evaluate" "$(contextOf "$drvKey" 'allOutputs = throw "a";')" "string context"
refusedAtPosition "allOutputs of a path that is not a derivation" "$(contextOf "$plainKey" 'allOutputs = true;')"
check "allOutputs of a derivation" "builtins.getContext ($(contextOf "$drvKey" 'allOutputs = true;'))"
refused "an outputs that is not a list" "$(contextOf "$drvKey" 'outputs = "out";')" "string context"
refused "an outputs that fails to evaluate" "$(contextOf "$drvKey" 'outputs = throw "o";')"
refusedAtPosition "outputs of a path that is not a derivation" "$(contextOf "$plainKey" 'outputs = [ "out" ];')"
refusedAtPosition "outputs of a path that is not a derivation, before an output name is read" "$(contextOf "$plainKey" 'outputs = [ 1 (throw "e") ];')"
refusedAtPosition "an output name that is not a string" "$(contextOf "$drvKey" 'outputs = [ 1 ];')" "string context"
refused "an output name that fails to evaluate" "$(contextOf "$drvKey" 'outputs = [ (throw "e") ];')" "string context"
if upstreamAtLeast 2.34.0; then
  refused "an output name with context" "$(contextOf "$drvKey" "outputs = [ (builtins.appendContext \"out\" { \"$plainKey\" = { path = true; }; }) ];")" "string context"
fi
check "false flags and no outputs of a path that is not a derivation" "builtins.getContext ($(contextOf "$plainKey" 'path = false; allOutputs = false; outputs = [ ];'))"
check "the output names of a derivation, each once" "builtins.getContext ($(contextOf "$drvKey" 'outputs = [ "out" "dev" "out" ];'))"
refusedAtPosition "path is read before allOutputs and outputs" "$(contextOf "$plainKey" 'outputs = "o"; allOutputs = 1; path = "s";')" "string context"
refusedAtPosition "allOutputs is read before outputs" "$(contextOf "$plainKey" 'outputs = "o"; allOutputs = true;')"
refusedAtPosition "of two keys refused, the first in symbol order" "builtins.appendContext \"x\" { \"$drvKey\" = { path = 1; }; \"$plainKey\" = { path = \"s\"; }; }" "string context"
refusedAtPosition "allOutputs is interned before a key is read" 'builtins.seq (builtins.appendContext "x" { }) (({ }: null) (builtins.listToAttrs [ { name = "zz"; value = 1; } { name = "allOutputs"; value = 1; } ]))'
check "tryEval catches a path that throws" "builtins.tryEval ($(contextOf "$plainKey" 'path = throw "p";'))"
refusedAtPosition "tryEval does not catch the refusal of a path" "builtins.tryEval ($(contextOf "$plainKey" 'path = 1;'))"
if upstreamAtLeast 2.34.0; then
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "a key is made valid before its path is read, under --read-write-mode" "$(contextOf "$plainKey" 'path = 1;')"
fi
echo

echo "== what storePath and appendContext make valid =="
# Unless the store is read-only, each makes the path it names valid,
# substituting it, and fails when no substituter has it (ensurePath in
# prim_storePath, primops.cc, and in prim_appendContext, context.cc).
# nix-instantiate --eval runs read-only unless given --read-write-mode
# (main_nix_instantiate in nix-instantiate.cc), so a read-only evaluation
# returns the path the store does not hold.  No substituter is configured
# for the rows that write.  2.34.0 reports the substitution goal's failure
# (Worker::ensurePath in entry-points.cc), where 2.24.9 says the path does
# not exist and cannot be created.  appendContext takes its keys in symbol
# order, the order in which their names were first interned, which here is
# the order they are written in, and makes each valid before it forces the
# key's value.
unheld="/nix/store/00000000000000000000000000000000-parity-ensure-unheld"
unheldToo="/nix/store/11111111111111111111111111111111-parity-ensure-unheld-too"
check "storePath of a path the store does not hold, read-only" "builtins.storePath \"$unheld\""
check "appendContext naming a path the store does not hold, read-only" "builtins.appendContext \"x\" { \"$unheld\" = { path = true; }; }"
refusedAtPosition "appendContext forces its values in symbol order" "builtins.appendContext \"x\" { \"$unheldToo\" = throw \"forced first\"; \"$unheld\" = throw \"forced second\"; }"
if upstreamAtLeast 2.34.0; then
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "storePath of a path no substituter has, under --read-write-mode" "builtins.storePath \"$unheld\""
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "appendContext naming a path no substituter has, under --read-write-mode" "builtins.appendContext \"x\" { \"$unheld\" = { path = true; }; }"
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "appendContext makes its keys valid in symbol order, under --read-write-mode" "builtins.appendContext \"x\" { \"$unheldToo\" = { path = true; }; \"$unheld\" = { path = true; }; }"
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "appendContext makes a key valid before it forces the value, under --read-write-mode" "builtins.appendContext \"x\" { \"$unheld\" = throw \"forced\"; }"
  # prim_tryEval catches an AssertionError alone (primops.cc).
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "tryEval does not catch storePath's failure, under --read-write-mode" "builtins.tryEval (builtins.storePath \"$unheld\")"
  withConfig "substituters =" withFlags --read-write-mode refusedAtPosition "tryEval does not catch appendContext's failure, under --read-write-mode" "builtins.tryEval (builtins.appendContext \"x\" { \"$unheld\" = { path = true; }; })"
fi
echo

echo "== what storePath refuses of a name that is no store path =="
# The StorePath constructor's refusals (path.cc): 2.35.2 refuses a hash not
# followed by a dash, and 2.36.0 calls the name a basename in the others.
if upstreamAtLeast 2.35.2; then
  refused "a hash not followed by a dash" 'builtins.storePath "/nix/store/g1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q_foo"'
fi
if upstreamAtLeast 2.36.0; then
  refused "a name too short for a hash" 'builtins.storePath "/nix/store/x"'
  refused "a hash outside nix-base32" 'builtins.storePath "/nix/store/e1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q-foo"'
  refused "the hash's alphabet before the dash after it" 'builtins.storePath "/nix/store/e1w7hy3qg1w7hy3qg1w7hy3qg1w7hy3q_foo"'
fi
echo

echo "== what a builtin reading a plain string makes of string context =="
withContext='builtins.appendContext "a" { "/nix/store/00000000000000000000000000000000-a" = { path = true; }; }'
# 2.34.0 names the refused context element as it displays one
# (NixStringContextElem::display): a path by its store path, a
# derivation's outputs by its store path and " (deep)", and one output by
# its store path, "^" and the output, as nova-nix does.  2.24.9 names each
# by its encoding instead.
if upstreamAtLeast 2.34.0; then
  refused "a regex with context" "builtins.match ($withContext) \"a\""
  refused "a toFile name with context" "builtins.toFile ($withContext) \"x\""
  refused "a second version with context" "builtins.compareVersions \"1\" ($withContext)"
  refused "a regex with a derivation output's context" "builtins.match \"\${$toFileDrv}\" \"a\""
  refused "a regex with a derivation's whole context" "builtins.match $toFileDrv.drvPath \"a\""
  refused "a convertHash attribute with context" "builtins.convertHash { hash = ($withContext); toHashFormat = \"base16\"; }"
  refused "convertHash's hashAlgo with context, under its line" "builtins.convertHash { hash = \"sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=\"; hashAlgo = ($withContext); toHashFormat = \"base16\"; }" "attribute 'hashAlgo'"
  refused "convertHash's toHashFormat with context, under its line" "builtins.convertHash { hash = \"sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=\"; toHashFormat = ($withContext); }" "attribute 'toHashFormat'"
  refused "a builtins.path sha256 with context" "builtins.path { path = ./data.txt; sha256 = ($withContext); }"
fi
check "split gives back a string its regex does not match, context and all" "builtins.hasContext (builtins.head (builtins.split \"x\" ($withContext)))"
check "the pieces of a string split matches carry no context" "builtins.toJSON (builtins.map builtins.hasContext (builtins.filter builtins.isString (builtins.split \"a\" ($withContext))))"
echo

echo "== whitespace an indented string strips =="
check "blank line then a spaces-only line" 'import ./ind-blank-then-spaces.nix'
check "spaces-only line" 'import ./ind-spaces-only.nix'
check "spaces between opener and closer" 'import ./ind-spaces-same-line.nix'
check "closing indentation after a blank line" 'import ./ind-closer-spaces.nix'
check "closing indentation after an interpolation" 'import ./ind-closer-after-interp.nix'
check "tabs are content" 'import ./ind-tabs.nix'
check "spaces before the opener's newline" 'import ./ind-opener-spaces.nix'
echo

echo "== what builtins.toXML writes =="
check "nesting and the escapes of a value" 'builtins.toXML { s = "a<b>&\"q\n\tz"; l = [ 1 2.5 null true [ ] { } ]; }'
check "argument patterns and primops" 'builtins.toXML [ (x: x) (args@{ z, ... }: 1) ({ b, a ? 1 }: a) ({ ... }: 1) builtins.map (builtins.map (x: x)) builtins.derivation ]'
check "a derivation in full once, then repeated" 'let d = derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "out" "dev" ]; }; in builtins.toXML { inherit d; again = d; dev = [ d.dev ]; }'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
check "the contexts of the strings it writes" 'let d = derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; }; in builtins.getContext (builtins.toXML { s = "${d}"; inherit d; })'
echo

echo "== how deep a value may nest where it is compared, coerced or written =="
# From 2.34.0 upstream adds a level of its call depth for each value these
# walks come to, and forces the value after it has (eqValues, coerceToString
# and forceValueDeep in eval.cc, printValueAsJSON in value-to-json.cc,
# printValueAsXML in value-to-xml.cc), so a value that reaches itself runs
# out of levels; before it such a value crashed the evaluator.  Upstream
# reports the refusal at a position, so the message line is the one
# compared.
check "elem finds a function that is the element's own cell" 'let f = x: x; in builtins.elem f [ f ]'
if upstreamAtLeast 2.34.0; then
  refusedAtPosition "two sets that each hold themselves, compared" 'let x = { a = x; }; y = { a = y; }; in x == y'
  refusedAtPosition "two lists that each hold themselves, compared" 'let x = [ x ]; y = [ y ]; in x == y'
  refusedAtPosition "two sets that each hold themselves, asserted equal" 'let x = { a = x; }; y = { a = y; }; in assert x == y; 1'
  refusedAtPosition "two lists that each hold themselves, ordered" 'let x = [ x ]; y = [ y ]; in x < y'
  # The ${ is Nix's interpolation, not the shell's.
  # shellcheck disable=SC2016
  refusedAtPosition "a set that is its own outPath, interpolated" 'let x = { outPath = x; }; in "${x}"'
  # shellcheck disable=SC2016
  refusedAtPosition "a set whose __toString gives it back, interpolated" 'let x = { __toString = s: x; }; in "${x}"'
  refusedAtPosition "a list that holds itself, coerced" 'let x = [ x ]; in toString x'
  refusedAtPosition "a set that is its own outPath, as a path" 'let x = { outPath = x; }; in builtins.pathExists x'
  refusedAtPosition "a set that holds itself, as JSON" 'let x = { a = x; }; in builtins.toJSON x'
  refusedAtPosition "a list that holds itself, as JSON" 'let x = [ x ]; in builtins.toJSON x'
  refusedAtPosition "a set that holds itself, as XML" 'let x = { a = x; }; in builtins.toXML x'
  refusedAtPosition "tryEval does not catch the refusal" '(builtins.tryEval (let x = [ x ]; y = [ y ]; in x == y)).success'
  check "a set that holds itself is forced deeply, each value once" 'let x = { a = x; }; in builtins.deepSeq x 1'
  # Under a ceiling of 6, the deepest value each walk takes and the value
  # one level deeper: a value nested in itself, then a value that takes
  # that many calls to force, which the walk forces below its own level.
  five='[ [ [ [ [ [ ] ] ] ] ] ]'
  six="[ $five ]"
  seven="[ $six ]"
  threeCalls='(let f = n: if n == 0 then 1 else f (n - 1); in f 3)'
  fourCalls='(let f = n: if n == 0 then 1 else f (n - 1); in f 4)'
  withConfig "max-call-depth = 6" check "a list six deep compares" "$six == $six"
  withConfig "max-call-depth = 6" refusedAtPosition "a list seven deep does not" "$seven == $seven"
  withConfig "max-call-depth = 6" check "elem takes a list five deep" "builtins.elem $five [ $five ]"
  withConfig "max-call-depth = 6" refusedAtPosition "elem refuses a list six deep" "builtins.elem $six [ $six ]"
  withConfig "max-call-depth = 6" check "toString takes a list five deep" "toString $five"
  withConfig "max-call-depth = 6" refusedAtPosition "toString refuses a list six deep" "toString $six"
  withConfig "max-call-depth = 6" check "toJSON takes a list five deep" "builtins.toJSON $five"
  withConfig "max-call-depth = 6" refusedAtPosition "toJSON refuses a list six deep" "builtins.toJSON $six"
  withConfig "max-call-depth = 6" check "toXML takes a list five deep" "builtins.toXML $five"
  withConfig "max-call-depth = 6" refusedAtPosition "toXML refuses a list six deep" "builtins.toXML $six"
  withConfig "max-call-depth = 6" check "deepSeq takes a list five deep" "builtins.deepSeq $five 1"
  withConfig "max-call-depth = 6" refusedAtPosition "deepSeq refuses a list six deep" "builtins.deepSeq $six 1"
  withConfig "max-call-depth = 6" check "== forces an element three calls deep" "[ $threeCalls ] == [ 1 ]"
  withConfig "max-call-depth = 6" refusedAtPosition "== refuses an element four calls deep" "[ $fourCalls ] == [ 1 ]"
  withConfig "max-call-depth = 6" check "elem forces its needle three calls deep" "builtins.elem $threeCalls [ 1 ]"
  withConfig "max-call-depth = 6" refusedAtPosition "elem refuses a needle four calls deep" "builtins.elem $fourCalls [ 1 ]"
  withConfig "max-call-depth = 6" check "toString forces its argument three calls deep" "toString $threeCalls"
  withConfig "max-call-depth = 6" refusedAtPosition "toString refuses an argument four calls deep" "toString $fourCalls"
  withConfig "max-call-depth = 6" check "toJSON forces its argument three calls deep" "builtins.toJSON $threeCalls"
  withConfig "max-call-depth = 6" refusedAtPosition "toJSON refuses an argument four calls deep" "builtins.toJSON $fourCalls"
  withConfig "max-call-depth = 6" check "toXML forces its argument three calls deep" "builtins.toXML $threeCalls"
  withConfig "max-call-depth = 6" refusedAtPosition "toXML refuses an argument four calls deep" "builtins.toXML $fourCalls"
  withConfig "max-call-depth = 6" check "deepSeq forces its argument three calls deep" "builtins.deepSeq $threeCalls 1"
  withConfig "max-call-depth = 6" refusedAtPosition "deepSeq refuses an argument four calls deep" "builtins.deepSeq $fourCalls 1"
  withConfig "max-call-depth = 6" check "a derivation forces an attribute three calls deep" "(derivation { name = \"x\"; system = \"x\"; builder = \"x\"; a = $threeCalls; }).drvPath != \"\""
  withConfig "max-call-depth = 6" refusedAtPosition "a derivation refuses an attribute four calls deep" "(derivation { name = \"x\"; system = \"x\"; builder = \"x\"; a = $fourCalls; }).drvPath != \"\""
  # A concatenation coerces each piece before it evaluates the next, a
  # piece of text like any other (ExprConcatStrings::eval in eval.cc), and
  # a string its parser makes one value of takes no level.  Inside six
  # calls a tryEval runs at the ceiling, so what it is given is refused
  # where its first coercion comes before anything a tryEval catches.
  insideSix() { printf 'let f = x: x; in f (f (f (f (f (f (%s))))))' "$1"; }
  insideSeven() { printf 'let f = x: x; in f (f (f (f (f (f (f (%s)))))))' "$1"; }
  # The ${ and the $b are Nix's, not the shell's.
  # shellcheck disable=SC2016
  {
    withConfig "max-call-depth = 6" refusedAtPosition "a string that starts with text is refused before its interpolation" "$(insideSix '(builtins.tryEval "a ${assert false; "x"}").success')"
    withConfig "max-call-depth = 6" check "a string that starts with an interpolation evaluates it" "$(insideSix '(builtins.tryEval "${assert false; "x"} a").success')"
    withConfig "max-call-depth = 6" refusedAtPosition "an indented string that starts with text is refused before its interpolation" "$(insideSix "(builtins.tryEval ''a \${assert false; \"x\"}'').success")"
    withConfig "max-call-depth = 6" check "an indented string whose leading text is stripped evaluates its interpolation" "$(insideSix "(builtins.tryEval ''  \${assert false; \"x\"}'').success")"
    withConfig "max-call-depth = 6" refusedAtPosition "a path is coerced before what is added to it is evaluated" "$(insideSix '(builtins.tryEval (/a + (assert false; "x"))).success')"
    withConfig "max-call-depth = 6" refusedAtPosition "the head of an interpolated path is coerced before its interpolation" "$(insideSix '(builtins.tryEval /a/${assert false; "x"}).success')"
    withConfig "max-call-depth = 6" check "an indented string of one plain interpolation is a value where it is held" "$(insideSeven "''\${\"a\"}''")"
    withConfig "max-call-depth = 6" check "an indented string of one plain interpolation takes no level where it is evaluated" "$(insideSeven "if true then ''\${\"a\"}'' else null")"
    withConfig "max-call-depth = 6" refusedAtPosition "a double-quoted string of one plain interpolation is coerced where it is evaluated" "$(insideSeven 'if true then "${"a"}" else null')"
    withConfig "max-call-depth = 6" refusedAtPosition "a double-quoted string of one plain interpolation is coerced" "$(insideSeven '"${"a"}"')"
    withConfig "max-call-depth = 6" check "pieces of text are coerced at the ceiling" "$(insideSix "''a''\$b''")"
    withConfig "max-call-depth = 6" refusedAtPosition "pieces of text are refused past it" "$(insideSeven "''a''\$b''")"
  }
  withConfig "max-call-depth = 6" check "a substring of no length does not coerce a string" "$(insideSix 'builtins.substring 0 0 "x"')"
  withConfig "max-call-depth = 6" refusedAtPosition "a substring with a length coerces it" "$(insideSix 'builtins.substring 0 1 "x"')"
  withConfig "max-call-depth = 6" check "a substring of no length forces its string four calls deep" 'builtins.substring 0 0 (let f = n: if n == 0 then "x" else f (n - 1); in f 4)'
  withConfig "max-call-depth = 6" refusedAtPosition "a substring of no length refuses a string five calls deep" 'builtins.substring 0 0 (let f = n: if n == 0 then "x" else f (n - 1); in f 5)'
fi
# From 2.36.0 one function peels a set for the coercions and the JSON
# writer (peelToStringOutPath in eval-inline.hh): each __toString or
# outPath it replaces the set by is a level, what is left is coerced or
# written a level below the last, and for the JSON writer a __toString on
# the way must end in a string or a path.
if upstreamAtLeast 2.36.0; then
  outPaths4='{ outPath = { outPath = { outPath = { outPath = "x"; }; }; }; }'
  outPaths5="{ outPath = $outPaths4; }"
  outPaths6="{ outPath = $outPaths5; }"
  withConfig "max-call-depth = 6" check "a string takes an outPath five deep" "\"\" + $outPaths5"
  withConfig "max-call-depth = 6" refusedAtPosition "a string refuses an outPath six deep" "\"\" + $outPaths6"
  withConfig "max-call-depth = 6" check "toJSON takes an outPath four deep" "builtins.toJSON $outPaths4"
  withConfig "max-call-depth = 6" refusedAtPosition "toJSON refuses an outPath five deep" "builtins.toJSON $outPaths5"
  withConfig "max-call-depth = 6" check "a string forces an outPath four calls deep" "\"\" + { outPath = (let f = n: if n == 0 then \"x\" else f (n - 1); in f 4); }"
  withConfig "max-call-depth = 6" refusedAtPosition "a string refuses an outPath five calls deep" "\"\" + { outPath = (let f = n: if n == 0 then \"x\" else f (n - 1); in f 5); }"
  refusedAtPosition "toJSON of a __toString that gives an integer" 'builtins.toJSON { __toString = self: 1; }'
  refusedAtPosition "toJSON of a __toString whose outPath is an integer" 'builtins.toJSON { __toString = self: { outPath = 1; }; }'
  refusedAtPosition "toJSON of a __toString that gives a set with nothing to peel" 'builtins.toJSON { __toString = self: { a = 1; }; }'
  check "toJSON of an outPath that is no string" 'builtins.toJSON { outPath = 1; }'
  check "toJSON of a path a __toString gives" 'builtins.toJSON { __toString = self: /a/b; }'
fi
echo

echo "== what __contentAddressed and __impure ask for =="
caDrv='derivation { name = "d"; system = "x86_64-linux"; builder = "/bin/sh"; '
refused "__contentAddressed set to true needs ca-derivations" "($caDrv __contentAddressed = true; }).drvPath"
refused "__impure set to true needs impure-derivations" "($caDrv __impure = true; }).drvPath"
refused "__contentAddressed is read as a Boolean" "($caDrv __contentAddressed = 1; }).drvPath"
# 2.32.0 reads both at their keys and leaves them out of the environment;
# earlier releases pass a false one through as an empty entry.
if upstreamAtLeast 2.32.0; then
  check "__contentAddressed and __impure set to false are left out" "($caDrv __contentAddressed = false; __impure = false; }).drvPath"
fi
echo

echo "== what a derivation and appendContext refuse =="
# The same at every release (primops.cc, context.cc).  Some releases report
# them at a position, so the message line is the one compared.
refusedAtPosition "a derivation name ending in .drv" '(derivation { name = "a.drv"; system = "x"; builder = "/bin/sh"; }).drvPath'
refusedAtPosition "args that are not a list" '(derivation { name = "a"; system = "x"; builder = "/bin/sh"; args = 1; }).drvPath'
refusedAtPosition "a context key that is not a store path" 'builtins.appendContext "x" { "not-a-store-path" = { path = true; }; }'
echo

echo "== a derivation's options of the wrong type =="
# From 2.36.0 upstream reads every option of an input-addressed derivation
# as it fills in the output paths, before it names any of them, and refuses
# a structured one of the wrong type under a line naming it; a release
# before it reads them only as a build starts.  It reads a fixed-output
# derivation's only once a store registers it, which a read-only
# evaluation never does.  An attribute named __json sets structured
# attributes as __structuredAttrs does, and from 2.31.0 upstream reads its
# JSON as evaluation passes it.  Upstream also warns that __json is
# deprecated, which nova-nix does not, so those rows compare the final line
# and, for an option, the line naming it, alone.  Upstream cuts its lines
# short without show-trace, so the refusals of an option set it.
if upstreamAtLeast 2.36.0; then
  withConfig "show-trace = true" refused "a structured allowSubstitutes that is no Boolean" '(derivation { name = "x"; system = "s"; builder = "b"; __structuredAttrs = true; allowSubstitutes = "no"; }).drvPath' 'attribute "allowSubstitutes"'
  withConfig "show-trace = true" refused "the options before an output's name" '(derivation { name = "x"; system = "s"; builder = "b"; __structuredAttrs = true; allowSubstitutes = "no"; outputs = [ "a b" ]; }).drvPath' 'attribute "allowSubstitutes"'
  withConfig "show-trace = true" refused "a structured allowSubstitutes that a __json attribute sets" '(derivation { name = "x"; system = "s"; builder = "b"; __json = builtins.toJSON { allowSubstitutes = "no"; }; }).drvPath' 'attribute "allowSubstitutes"'
fi
if upstreamAtLeast 2.31.0; then
  refused "a __json attribute that is not JSON" '(derivation { name = "x"; system = "s"; builder = "b"; __json = "{"; }).drvPath'
fi
check "a fixed-output derivation's structured allowSubstitutes that is no Boolean" '(derivation { name = "x"; system = "s"; builder = "b"; __structuredAttrs = true; allowSubstitutes = "no"; outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }).drvPath'
echo

echo "== an input whose outputs make no kind of derivation =="
# Upstream works out the kind of derivation an input is before it hashes the
# input for the derivation that takes it (hashInput in
# derivation/masked.cc at 2.36.0, hashDerivationModulo in derivations.cc at
# 2.24.9), reading the input's file whether or not the path is valid, and a
# read-only evaluation does not ask whether a path a context names is.  So
# each evaluator reads a store of its own, the same file at the same path
# in each.  Upstream refuses a store under a symbolic link, as macOS's
# temporary directory is, so the stores are under the fixture's resolved
# path.  A fixed output's path is the one its hash makes, which upstream's
# reader checks.  These are outputs a derivation the evaluator makes never
# has: derivationStrict refuses them sooner, as the next section shows.
untypedRoot="$(cd "$fixture" && pwd -P)/untyped"
untypedDrv=11111111111111111111111111111111-x.drv
untypedHash=e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855
mkdir -p "$untypedRoot/upstream/nix/store" "$untypedRoot/nova"
# refused, for a derivation that takes as an input the .drv of one with the
# outputs given, each evaluator reading its store.
refusedInput() {
  local upstreamStore="$untypedRoot/upstream" novaStore="$untypedRoot/nova"
  local aterm="Derive([$2],[],[],\"x86_64-linux\",\"/bin/sh\",[],[])"
  printf '%s' "$aterm" >"$upstreamStore/nix/store/$untypedDrv"
  printf '%s' "$aterm" >"$novaStore/$untypedDrv"
  refused "$1" "(derivation { name = \"t\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; dep = builtins.appendContext \"x\" { \"/nix/store/$untypedDrv\" = { outputs = [ \"out\" ]; }; }; }).drvPath"
}
refusedInput "a fixed output beside an input-addressed one" "(\"dev\",\"/nix/store/00000000000000000000000000000000-x-dev\",\"\",\"\"),(\"out\",\"/nix/store/9zicq1m4wy4bv50xa4l1jk4kpyy41kih-x\",\"sha256\",\"$untypedHash\")"
refusedInput "two fixed outputs" "(\"out\",\"/nix/store/9zicq1m4wy4bv50xa4l1jk4kpyy41kih-x\",\"sha256\",\"$untypedHash\"),(\"z\",\"/nix/store/8ca4k5mg6j3294zycgf7acl4vm1zn769-x-z\",\"sha256\",\"$untypedHash\")"
refusedInput "one fixed output not named out" "(\"dev\",\"/nix/store/pk1cnwg5nak36775nf7nn4iy32gj8qdh-x-dev\",\"sha256\",\"$untypedHash\")"
refusedInput "no output" ""
echo

echo "== a derivation a store refuses as it registers it =="
# A store checks a derivation it registers, and from 2.33.0 upstream puts a
# line that names the derivation above each refusal the check makes
# (checkInvariants in derivations.cc); a release before it adds no line and
# names the derivation in some of the messages.  A read-write
# builtins.toFile registers the text it writes, and a daemon's client prints
# the line its daemon sent as the error's trace.  nova-nix checks a
# derivation its daemon is handed, so its side of each row is a daemon of
# its own over a scratch store: its evaluation against upstream's on a local
# store, by the message and the line, and upstream's own client through that
# daemon against the same client on the local store, by the whole report.
# The line names the path the text makes, which a read-only evaluation
# computes without writing it.  The stores are under the fixture's resolved
# path, as the section above says why.  The daemon's socket is there from
# its bind, before it listens, so the daemon is taken as up once an add
# through it succeeds, and the wait ends early if it exits; what it logged
# is shown when it does not come up or a row differs.
checkedRoot="$(cd "$fixture" && pwd -P)/checked"
checkedSocket="$checkedRoot/socket"
mkdir -p "$checkedRoot/upstream" "$checkedRoot/files"
"$novaBin" daemon --store "$checkedRoot/nova" --socket-path "$checkedSocket" >"$streams/daemon.log" 2>&1 &
daemonPid=$!
checkedUp=false
waited=0
while [ "$waited" -lt 100 ] && kill -0 "$daemonPid" 2>/dev/null; do
  if "$novaBin" eval --read-write-mode --store "unix://$checkedSocket" --expr 'builtins.toFile "ready" ""' >/dev/null 2>&1; then
    checkedUp=true
    break
  fi
  sleep 0.1
  waited=$((waited + 1))
done
checkedFailures=$failures
# The .drv of a derivation named x with the outputs and the environment
# given.
checkedAterm() {
  printf 'Derive([%s],[],[],"x86_64-linux","/bin/sh",[],[%s])' "$1" "$2"
}
# refused, for a read-write builtins.toFile of such a .drv: nova-nix through
# its daemon and upstream on its local store, under the line that names the
# file where upstream adds one.
refusedRegistering() {
  local upstreamStore="$checkedRoot/upstream" novaStore="unix://$checkedSocket"
  local written line=""
  written="builtins.toFile \"x.drv\" ''$(checkedAterm "$2" "$3")''"
  if upstreamAtLeast 2.33.0; then
    line="while checking derivation '$(nix-instantiate --eval --store "$upstreamStore" -E "$written" 2>/dev/null | tr -d '"')'"
  fi
  withFlags "--read-write-mode" refused "$1" "$written" "$line"
}
# The whole report, and the status, of upstream's nix-store adding such a
# .drv as a file to nova-nix's daemon and to upstream's local store.
refusedOfUpstreamClient() {
  label=$1
  expr="nix-store --add $checkedRoot/files/x.drv"
  checkedAterm "$2" "$3" >"$checkedRoot/files/x.drv"
  nix-store --store "$checkedRoot/upstream" --add "$checkedRoot/files/x.drv" >"$streams/upstream.out" 2>"$streams/upstream.err"
  upstreamStatus=$?
  nix-store --store "unix://$checkedSocket" --add "$checkedRoot/files/x.drv" >"$streams/nova.out" 2>"$streams/nova.err"
  novaStatus=$?
  reportVerdict
}
# Each fixed output is at the path its hash makes and each output is named
# in the environment, so every release comes to the check of the kind.
checkedDev='("dev","/nix/store/00000000000000000000000000000000-x-dev","","")'
checkedOut="(\"out\",\"/nix/store/9zicq1m4wy4bv50xa4l1jk4kpyy41kih-x\",\"sha256\",\"$untypedHash\")"
checkedMixed="$checkedDev,$checkedOut"
checkedMixedEnv='("dev","/nix/store/00000000000000000000000000000000-x-dev"),("out","/nix/store/9zicq1m4wy4bv50xa4l1jk4kpyy41kih-x")'
checkedWrong='("out","/nix/store/00000000000000000000000000000000-x","","")'
checkedWrongEnv='("out","/nix/store/00000000000000000000000000000000-x")'
if [ "$checkedUp" = true ]; then
  # Before 2.33.0 these two compare the message alone, as they would
  # without the line: they keep the older release's shape.
  refusedRegistering "a fixed output beside an input-addressed one" "$checkedMixed" "$checkedMixedEnv"
  refusedRegistering "no output" "" ""
  # The message names the derivation before 2.33.0, and leaves it to the
  # line from then on.
  if upstreamAtLeast 2.33.0; then
    refusedRegistering "an output that is not the path its inputs make" "$checkedWrong" "$checkedWrongEnv"
    refusedOfUpstreamClient "upstream's client is sent the line: a fixed output beside an input-addressed one" "$checkedMixed" "$checkedMixedEnv"
    refusedOfUpstreamClient "upstream's client is sent the line: no output" "" ""
    refusedOfUpstreamClient "upstream's client is sent the line: an output that is not the path its inputs make" "$checkedWrong" "$checkedWrongEnv"
  fi
else
  checked=$((checked + 1))
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "nova-nix's daemon over a scratch store did not come up"
fi
if [ "$failures" -ne "$checkedFailures" ]; then
  printf '          daemon.log  %s<end>\n' "$(cat -v "$streams/daemon.log")"
fi
kill "$daemonPid" 2>/dev/null
wait "$daemonPid" 2>/dev/null
daemonPid=""
echo

echo "== what makes a derivation fixed-output, and what its hash reads as =="
# An outputHash makes a derivation fixed-output whatever it holds; an empty
# one is the all-zero hash of outputHashAlgo's algorithm, with a warning.
check "an empty outputHash and its warning" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = ""; outputHashAlgo = "sha256"; }).drvPath'
check "a null outputHash coerced to the empty one" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = null; outputHashAlgo = "sha256"; }).drvPath'
check "a fixed output whose outputs are out alone" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "out" ]; outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }).drvPath'
refused "an empty outputHash with no algorithm" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = ""; }).drvPath'
refused "an integer outputHash read as its decimal" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = 5; outputHashAlgo = "sha256"; }).drvPath'
refused "an integer outputHash with no algorithm" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHash = 5; }).drvPath'
refused "a fixed output with a second output" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "out" "dev" ]; outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }).drvPath'
refused "a fixed output whose one output is not out" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "dev" ]; outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }).drvPath'
echo

echo "== what an outputHashMode names =="
# nar and recursive hash a NAR and flat the bytes.  The mode is read for
# every derivation, so one with no outputHash refuses a mode too.
check "nar, recursive and flat" 'builtins.toJSON (map (mode: (derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHashMode = mode; outputHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }).outPath) [ "nar" "recursive" "flat" ])'
refused "an unknown mode with no outputHash" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHashMode = "foo"; }).drvPath'
refused "git, behind its experimental feature" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHashMode = "git"; }).drvPath'
# 2.33.0 adds the derivation and its mode to this refusal.
if upstreamAtLeast 2.33.0; then
  refused "text, behind its experimental feature" '(derivation { name = "t"; system = "x86_64-linux"; builder = "/bin/sh"; outputHashMode = "text"; }).drvPath'
fi
echo

echo "== what import makes of a store derivation =="
# import of a derivation the store holds gives the set upstream's
# imported-drv-to-derivation.nix makes of it, its first output's by name
# (derivationToValue in primops.cc).  Upstream writes the derivation.
importedDrv=$(cd "$fixture" && nix-instantiate -E 'derivation { name = "parity-import-drv"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "out" "dev" ]; }' 2>/dev/null)
check "import of a derivation the store holds" "let d = import $importedDrv; in builtins.toJSON { names = builtins.attrNames d; inherit (d) outputName drvPath type name; all = map (o: o.outputName) d.all; out = d.out.outPath; }"
check "the context of an imported derivation's paths" "let d = import $importedDrv; in builtins.toJSON [ (builtins.getContext d.drvPath) (builtins.getContext d.out.outPath) ]"
# scopedImport reads its scope only for a path that is no derivation.
check "scopedImport of a derivation reads no scope" "(builtins.scopedImport (throw \"s\") $importedDrv).outputName"
echo

echo "== a path reader realises its argument's context =="
# nix-instantiate --eval runs read-only (main_nix_instantiate in
# nix-instantiate.cc), so derivationStrict computes a derivation's path
# without writing it, and an import of its output finds the derivation not
# valid (EvalState::realiseContext in primops.cc).  The name is the case's
# own, so no other case has made the derivation valid.  2.34.9 names the
# path by its base name alone (the InvalidPathError constructor in
# eval-error.cc at 2.34.9), where 2.24.9 and 2.35.4 name the whole store
# path, as nova-nix does.
if ! upstreamAtLeast 2.34.0 || upstreamAtLeast 2.35.0; then
  refused "an import from a derivation in a read-only evaluation" 'import (derivation { name = "parity-ifd-read-only"; system = "x86_64-linux"; builder = "/bin/sh"; })'
fi
echo

echo "== what a string readFile reads from the store refers to =="
# A string read from a store file carries each reference of its store path
# whose hash part occurs in it (prim_readFile in primops.cc): the file
# refers to two paths and names one.  Upstream writes it first and reads its
# references from its database; nova-nix knows none in a store upstream's
# database manages, so each row makes the file with toFile, whose
# references nova-nix's session records.
# The ${ are Nix's interpolations, not the shell's.
# shellcheck disable=SC2016
namesOne='let b = builtins.toFile "parity-read-b" "b"; c = builtins.toFile "parity-read-c" "c"; in builtins.toFile "parity-read-a" (builtins.appendContext "${b}" { ${builtins.unsafeDiscardStringContext c} = { path = true; }; })'
nix-instantiate --read-write-mode --eval -E "$namesOne" >/dev/null
check "a string read from the store carries the references it names" "builtins.attrNames (builtins.getContext (builtins.readFile ($namesOne)))"
check "a derivation given such a string depends on what it names" "(derivation { name = \"parity-read\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; t = builtins.readFile ($namesOne); }).drvPath"
echo

echo "== what fetchurl and fetchTarball read of their argument =="
# The argument is read as fetch reads it (fetchTree.cc): a set's attributes
# in symbol order, url, sha256 and name each with forceStringNoCtx under its
# line of context and any other name refused, then a url required, and any
# other argument as the URL, the same way.  So a value that is not a string
# is refused, in the same words at every release, and so is a string with
# context, which names its context as 2.36.0 displays it from 2.34.0.  The
# store name is refused, before anything is fetched, in words that say how
# the argument was given.  A row that names a URL runs under pure-eval, so
# a fetch it should refuse cannot reach the network.
refused "fetchurl of an integer" 'builtins.fetchurl 1' "the url we should fetch"
refused "fetchTarball of null" 'builtins.fetchTarball null' "the url we should fetch"
if upstreamAtLeast 2.34.0; then
  NIX_CONFIG="pure-eval = true" refused "fetchurl of a string with context" 'builtins.fetchurl (builtins.toFile "u" "https://example.invalid/x")' "the url we should fetch"
  NIX_CONFIG="pure-eval = true" refused "a name with context" 'builtins.fetchTarball { url = "https://example.invalid/x"; name = builtins.toFile "n" "x"; }' "the name of the content we should fetch"
fi
refusedAtPosition "a url that is not a string" 'builtins.fetchurl { url = 1; }' "the url we should fetch"
NIX_CONFIG="pure-eval = true" refusedAtPosition "a sha256 that is not a string" 'builtins.fetchTarball { url = "https://example.invalid/x"; sha256 = 5; }' "the sha256 of the content we should fetch"
refused "a url that throws" 'builtins.fetchurl { url = throw "parity"; }' "the url we should fetch"
NIX_CONFIG="pure-eval = true" refused "an argument fetchurl does not take" 'builtins.fetchurl { url = "https://example.invalid/x"; parityUnknown = 1; }'
NIX_CONFIG="pure-eval = true" refused "an argument fetchTarball does not take" 'builtins.fetchTarball { url = "https://example.invalid/x"; parityUnknown = 1; }'
refused "a name the source holds first is read first" 'builtins.fetchurl { parityFirst = 1; url = 1; }'
refused "a set without a url" 'builtins.fetchurl { }'
NIX_CONFIG="pure-eval = true" refused "a name no store path may have" 'builtins.fetchTarball { url = "https://example.invalid/x"; name = "a b"; }'
NIX_CONFIG="pure-eval = true" refused "an empty name is the base name of the URL" 'builtins.fetchTarball { url = "https://example.invalid/a%b"; name = ""; }'
NIX_CONFIG="pure-eval = true" refused "a base name no store path may have, from a set" 'builtins.fetchurl { url = "https://example.invalid/a%b"; }'
NIX_CONFIG="pure-eval = true" refused "a base name no store path may have, from a URL" 'builtins.fetchurl "https://example.invalid/a%b"'
# fetchTarball resolves a channel: URL before it checks or names it, in
# channels.nixos.org's form at 2.34.9 and nixos.org's at 2.24.14, and
# fetchurl does not.
NIX_CONFIG="pure-eval = true" refused "fetchurl resolves no channel URL" 'builtins.fetchurl { url = "channel:parity"; name = "a b"; }'
if upstreamAtLeast 2.34.0; then
  NIX_CONFIG="pure-eval = true" refused "fetchTarball resolves a channel URL" 'builtins.fetchTarball { url = "channel:parity"; name = "a b"; }'
fi
# A URL with no scheme is refused as the file transfer refuses one, before
# any download (VerbatimURL::scheme in url.hh); 2.24.14 hands it to curl.
if upstreamAtLeast 2.34.0; then
  refused "fetchurl of a URL with no scheme" 'builtins.fetchurl "nonexistent-parity"'
  refused "fetchurl of a set whose URL has no scheme" 'builtins.fetchurl { url = "nonexistent-parity/x"; name = "x"; }'
fi
echo

echo "== what a download that fails says =="
# The file transfer's words (filetransfer.cc): unable to download the URL,
# then curl's text, number and words for what failed, for none of which a
# file URL is tried again.  2.24.14 gives no words of curl's after the
# number, which 2.25.0 adds.
if upstreamAtLeast 2.25.0; then
  refused "fetchurl of a file that is not there" 'builtins.fetchurl "file:///nonexistent-parity/x"'
  refused "fetchurl of a file URL naming another host" 'builtins.fetchurl "file://parity.invalid/x"'
fi
# A transfer that moves less than a byte a second for
# stalled-download-timeout fails as curl's low-speed check fails it: once
# a response's status has arrived, as an HTTP error of that status with
# curl's text, and before it, in curl's text, number and words, which
# 2.24.9 does not give.  2.24.9 and 2.34.9 try such a transfer again and
# fail with the last attempt's words, which are the same.  The server, on
# a loopback port it picks and prints as it starts, reads each request
# and then holds the connection, sending nothing for /silent and for
# /stalled the start of a body.
python3 -I -u -c '
import socketserver
class Holding(socketserver.BaseRequestHandler):
    def handle(self):
        request = b""
        while b"\r\n\r\n" not in request:
            chunk = self.request.recv(4096)
            if not chunk:
                return
            request += chunk
        if request.split(b" ")[1] == b"/stalled":
            self.request.sendall(b"HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\npart")
        while self.request.recv(4096):
            pass
socketserver.ThreadingTCPServer.daemon_threads = True
server = socketserver.ThreadingTCPServer(("127.0.0.1", 0), Holding)
print(server.server_address[1], flush=True)
server.serve_forever()
' >"$streams/holding-port" 2>/dev/null &
serverPid=$!
holdingPort=""
waited=0
while [ -z "$holdingPort" ] && [ "$waited" -lt 100 ] && kill -0 "$serverPid" 2>/dev/null; do
  sleep 0.1
  waited=$((waited + 1))
  holdingPort=$(head -n1 "$streams/holding-port")
done
NIX_CONFIG="stalled-download-timeout = 1" refused "fetchurl of a body that stops part way" "builtins.fetchurl \"http://127.0.0.1:$holdingPort/stalled\""
if upstreamAtLeast 2.25.0; then
  NIX_CONFIG="stalled-download-timeout = 1" refused "fetchurl of a server that never answers" "builtins.fetchurl \"http://127.0.0.1:$holdingPort/silent\""
fi
kill "$serverPid" 2>/dev/null
wait "$serverPid" 2>/dev/null
serverPid=""
echo

echo "== what a fetcher returns =="
# A fetched store path is a string carrying itself as context
# (allowAndSetStorePathString in fetchTree.cc's fetch), and so is fetchGit's
# outPath (mkStorePathString in emitTreeAttrs): it prints quoted, and a
# coercion names the store path rather than copying it again as it would a
# path.  A fetcher writes in any mode, and nova-nix refuses to write into a
# store upstream's database manages, so it fetches into a store of its own;
# both print the logical /nix/store path.  Each row compares the value alone:
# upstream's first fetch of the tarball prints "unpacking '<url>' into the Git
# cache..." on stderr at 2.24.9, 2.34.9 and 2.35.4.
printf 'fetched\n' >"$fixture/parity-fetched"
printf 'spaced\n' >"$fixture/parity spaced"
# Files a file URL's dot segments decide between: dots/a%2fb/../c is
# dots/c to a reader that removes them before it decodes the path and
# dots/a/c to one that decodes first.
mkdir -p "$fixture/dots/a" "$fixture/dots/real/sub"
printf 'viaDecode\n' >"$fixture/dots/a/c"
printf 'viaDedot\n' >"$fixture/dots/c"
printf 'real-f\n' >"$fixture/dots/real/f"
ln -s real/sub "$fixture/dots/link"
mkdir -p "$fixture/tarball/tree"
printf 'in a tarball\n' >"$fixture/tarball/tree/f"
tar -C "$fixture/tarball" -czf "$fixture/parity.tar.gz" tree
git init --quiet "$fixture/repo"
printf 'in a repository\n' >"$fixture/repo/f"
git -C "$fixture/repo" add f
git -C "$fixture/repo" -c user.name=parity -c user.email=parity@localhost commit --quiet -m f
fetchedFile="builtins.fetchurl \"file://$fixture/parity-fetched\""
fetchedTarball="builtins.fetchTarball \"file://$fixture/parity.tar.gz\""
fetchedRepo="(builtins.fetchGit { url = \"$fixture/repo\"; }).outPath"
withNovaStore checkValue "what fetchurl returns" "$fetchedFile"
withNovaStore checkValue "the type of what fetchurl returns" "builtins.typeOf ($fetchedFile)"
withNovaStore checkValue "fetchurl names the file by its name attribute" "builtins.fetchurl { url = \"file://$fixture/parity-fetched\"; name = \"renamed\"; }"
# A file URL's path is percent-decoded, and its authority may name this
# machine, as curl reads one for upstream's transfer layer.
withNovaStore checkValue "fetchurl of a file URL whose path is percent-encoded" "builtins.fetchurl { url = \"file://$fixture/parity%20spaced\"; name = \"spaced\"; }"
withNovaStore checkValue "fetchurl of a file URL naming localhost" "builtins.fetchurl \"file://localhost$fixture/parity-fetched\""
# A file URL is read as curl reads it: its dot segments go as the path is
# spelled, so a .. takes a segment an escape would make two, and one after
# an empty segment takes only that; what is left is decoded and opened as
# it is, so the file system resolves a .. an escape decodes to.
fetchedText() {
  printf 'builtins.readFile (builtins.fetchurl { url = "file://%s"; name = "%s"; })' "$fixture/$1" "$2"
}
withNovaStore checkValue "a file URL loses its dot segments before its path is decoded" "$(fetchedText 'dots/a%2fb/../c' dots)"
withNovaStore checkValue "a .. after an empty segment takes that segment alone" "$(fetchedText 'dots/a//../c' dots)"
withNovaStore checkValue "a .. an escape decodes to is resolved by the file system" "$(fetchedText 'dots/link%2f..%2ff' dots)"
withNovaStore checkValue "what fetchTarball returns" "$fetchedTarball"
withNovaStore checkValue "the type of what fetchTarball returns" "builtins.typeOf ($fetchedTarball)"
withNovaStore checkValue "fetchGit's outPath" "$fetchedRepo"
withNovaStore checkValue "the type of fetchGit's outPath" "builtins.typeOf $fetchedRepo"
withNovaStore checkValue "fetchGit of a path, the repository it names" "(builtins.fetchGit ./repo).outPath"
# A rev is read as a hash in any spelling, one with its algorithm named or
# a SHA-1 (Input::getRev in fetchers.cc), and the result names it in hex.
# One of an algorithm Git does not have is refused as the fetch starts
# (getRepoInfo in git.cc).
fetchedRev=$(git -C "$fixture/repo" rev-parse HEAD)
for format in base16 nix32 base64 sri; do
  spelled="builtins.convertHash { hash = \"$fetchedRev\"; hashAlgo = \"sha1\"; toHashFormat = \"$format\"; }"
  withNovaStore checkValue "fetchGit of a rev in $format" "(builtins.fetchGit { url = \"$fixture/repo\"; rev = $spelled; }).rev"
  if [ "$format" != sri ]; then
    withNovaStore checkValue "fetchGit of a rev in $format after its algorithm" "(builtins.fetchGit { url = \"$fixture/repo\"; rev = \"sha1:\" + $spelled; }).rev"
  fi
done
refused "fetchGit of a rev of an algorithm Git does not have, under the line naming the input" "builtins.fetchGit { url = \"$fixture/repo\"; rev = \"md5:d41d8cd98f00b204e9800998ecf8427e\"; }" "'git+file://$fixture/repo?exportIgnore=1&rev=d41d8cd98f00b204e9800998ecf8427e'"
refused "fetchGit of a rev that is no hash" "builtins.fetchGit { url = \"$fixture/repo\"; rev = \"main\"; }"
# The algorithm is the first thing the fetch checks, as 2.34.9 and 2.36.0
# check it; 2.24 reads the NAR hash before it, and has no lfs attribute.
if upstreamAtLeast 2.34.0; then
  withNovaStore refusedWithStatus "fetchGit of a revision of another NAR hash" "builtins.fetchGit { url = \"$fixture/repo\"; rev = \"$fetchedRev\"; narHash = \"sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=\"; }"
  refused "fetchGit refuses a rev's algorithm before it reads the NAR hash" "builtins.fetchGit { url = \"$fixture/repo\"; narHash = \"x\"; rev = \"md5:d41d8cd98f00b204e9800998ecf8427e\"; }"
  refused "fetchGit refuses a rev's algorithm before it reads lfs" "builtins.fetchGit { url = \"$fixture/repo\"; lfs = true; rev = \"md5:d41d8cd98f00b204e9800998ecf8427e\"; }"
fi
# A lastModified and revCount the call gives stand for a commit's, as a
# lock file states them, unchecked, from 2.35.0; 2.24.9 and 2.34.9 hold
# them to the commit's and refuse one that differs.  A work tree's are its
# own whatever is given, but for the revCount of a shallow fetch, which
# counts none.  A ref names a commit as a rev does, and a bare repository
# has no work tree, so one named with neither a ref nor a rev is read as a
# commit.  exportIgnore is the scheme's own, and a fetch refuses it with
# submodules as it starts, under the line naming the input, at every
# release.
if upstreamAtLeast 2.35.0; then
  git clone --quiet --bare "$fixture/repo" "$fixture/bare.git"
  withNovaStore checkValue "fetchGit takes a commit's lastModified and revCount as given" "let r = builtins.fetchGit { url = \"$fixture/repo\"; rev = \"$fetchedRev\"; lastModified = 5; revCount = 7; }; in [ r.lastModified r.lastModifiedDate r.revCount ]"
  withNovaStore checkValue "fetchGit takes the lastModified and revCount given with a ref" "let r = builtins.fetchGit { url = \"$fixture/repo\"; ref = \"HEAD\"; lastModified = 5; revCount = 7; }; in [ r.lastModified r.revCount ]"
  withNovaStore checkValue "fetchGit reads a work tree's lastModified and revCount over given ones" "let r = builtins.fetchGit { url = \"$fixture/repo\"; lastModified = 5; revCount = 7; }; in [ r.lastModified r.revCount ]"
  withNovaStore checkValue "fetchGit takes the revCount given for a shallow fetch of a work tree" "(builtins.fetchGit { url = \"$fixture/repo\"; shallow = true; revCount = 7; }).revCount"
  withNovaStore checkValue "fetchGit takes the lastModified and revCount given for a bare repository" "let r = builtins.fetchGit { url = \"$fixture/bare.git\"; lastModified = 5; revCount = 7; }; in [ r.lastModified r.revCount ]"
fi
# A branch can be named by the digits of a commit and stand at another,
# though git makes none of that name itself.
git clone --quiet --bare "$fixture/repo" "$fixture/misnamed.git"
emptyTree=$(git -C "$fixture/misnamed.git" hash-object -t tree -w --stdin </dev/null)
otherCommit=$(git -C "$fixture/misnamed.git" -c user.name=parity -c user.email=parity@localhost commit-tree -p "$fetchedRev" -m other "$emptyTree")
git -C "$fixture/misnamed.git" update-ref "refs/heads/$fetchedRev" "$otherCommit"
withNovaStore checkValue "fetchGit takes a rev for the commit it names where a branch of its name is at another" "let r = builtins.fetchGit { url = \"$fixture/misnamed.git\"; rev = \"$fetchedRev\"; allRefs = true; }; in [ r.rev r.narHash ]"
# A branch can have any name Git takes for a ref.  One the repository does
# not have, and a revision it does not, are refused in the words of the
# library upstream reads the repository with, whose error's class the
# releases from 2.34 on name.
git -C "$fixture/misnamed.git" update-ref 'refs/heads/a#b' "$otherCommit"
withNovaStore checkValue "fetchGit takes a branch whose name holds a number sign" "(builtins.fetchGit { url = \"$fixture/misnamed.git\"; ref = \"a#b\"; }).rev"
if upstreamAtLeast 2.34.0; then
  refused "fetchGit refuses a ref the repository does not have" "builtins.fetchGit { url = \"$fixture/repo\"; ref = \"absent\"; }" "'git+file://$fixture/repo?exportIgnore=1&ref=absent'"
  refused "fetchGit refuses a revision the repository does not have" "builtins.fetchGit { url = \"$fixture/repo\"; rev = \"0123456789abcdef0123456789abcdef01234567\"; }"
fi
# A shallow clone does not say how many revisions there are, which only
# asking for the count fails for.
if upstreamAtLeast 2.36.0; then
  git clone --quiet --depth 1 --branch 'a#b' "file://$fixture/misnamed.git" "$fixture/shallow"
  withNovaStore checkValue "fetchGit takes a shallow clone" "(builtins.fetchGit \"$fixture/shallow\").outPath"
  refused "fetchGit has no revCount for a shallow clone" "(builtins.fetchGit \"$fixture/shallow\").revCount"
fi
withNovaStore checkValue "fetchGit takes exportIgnore" "(builtins.fetchGit { url = \"$fixture/repo\"; exportIgnore = false; }).outPath"
refused "fetchGit refuses exportIgnore with submodules, under the line naming the input" "builtins.fetchGit { url = \"$fixture/repo\"; exportIgnore = true; submodules = true; }" "'git+file://$fixture/repo?exportIgnore=1&submodules=1'"
# A file URL with a relative path names the repository there under the
# current directory, with a warning (getRepoInfo in git.cc), as 2.34.9 and
# 2.24.14 do; 2.24.9, which CI runs, comes before the warning, and what it
# does with such a URL is unobserved.
if upstreamAtLeast 2.34.0; then
  withNovaStore check "fetchGit of a file URL relative to the current directory" '(builtins.fetchGit "file:repo").outPath'
fi
echo

echo "== what fetchGit reads of a work tree =="
# A repository's work tree, named with neither a ref nor a revision, is
# read where it is: each file git tracks as it is on disk, and none git
# does not track.  One whose status differs from its HEAD commit's,
# untracked files aside, is dirty: it is warned of, has the null
# revision, a revCount of 0 unless the call gives one, which it may from
# 2.35.0, and its HEAD commit's lastModified, and names that commit as
# dirty.  A repository with no commit is read too, its tree empty until a
# file is added, which makes it dirty with no commit to name.  Each row
# compares stderr, where the warning is, and the NAR hash of what was
# read.  In pure mode a NAR hash lets the unlocked work tree be fetched,
# with the warning 2.34.0 words for an unlocked input first.
git init --quiet "$fixture/dirty"
for name in modified deleted kept; do
  printf 'committed\n' >"$fixture/dirty/$name"
done
git -C "$fixture/dirty" add modified deleted kept
git -C "$fixture/dirty" -c user.name=parity -c user.email=parity@localhost commit --quiet -m dirty
cp -R "$fixture/dirty" "$fixture/clean"
printf 'loose\n' >"$fixture/clean/untracked"
printf 'changed\n' >"$fixture/dirty/modified"
rm "$fixture/dirty/deleted"
printf 'staged\n' >"$fixture/dirty/staged"
git -C "$fixture/dirty" add staged
printf 'loose\n' >"$fixture/dirty/untracked"
git init --quiet "$fixture/nocommit"
# The interpolation is Nix's, not the shell's.
# shellcheck disable=SC2016
readTree='r: builtins.toJSON [ r.rev r.shortRev r.revCount r.lastModified (r.dirtyRev or null) (r.dirtyShortRev or null) r.narHash (builtins.mapAttrs (name: type: builtins.readFile (r.outPath + "/${name}")) (builtins.readDir r.outPath)) ]'
withNovaStore check "fetchGit of a dirty work tree" "($readTree) (builtins.fetchGit \"$fixture/dirty\")"
withNovaStore check "fetchGit of a clean work tree beside an untracked file" "($readTree) (builtins.fetchGit \"$fixture/clean\")"
# warn-dirty silences the warning, and allow-dirty fails the fetch in its
# words, of a dirty tree alone.
withConfig "warn-dirty = false" withNovaStore check "fetchGit of a dirty work tree with warn-dirty off" "($readTree) (builtins.fetchGit \"$fixture/dirty\")"
withConfig "allow-dirty = false" withNovaStore refused "fetchGit of a dirty work tree with allow-dirty off" "(builtins.fetchGit \"$fixture/dirty\").rev"
withConfig "allow-dirty = false" withNovaStore check "fetchGit of a clean work tree with allow-dirty off" "($readTree) (builtins.fetchGit \"$fixture/clean\")"
withNovaStore check "fetchGit of a repository with no commit" "builtins.toJSON (builtins.removeAttrs (builtins.fetchGit \"$fixture/nocommit\") [ \"outPath\" ])"
printf 'foo\n' >"$fixture/nocommit/x"
withNovaStore check "fetchGit of a repository with no commit beside an untracked file" "builtins.toJSON (builtins.removeAttrs (builtins.fetchGit \"$fixture/nocommit\") [ \"outPath\" ])"
git -C "$fixture/nocommit" add x
withNovaStore check "fetchGit of a repository with no commit and a file added" "builtins.toJSON (builtins.removeAttrs (builtins.fetchGit \"$fixture/nocommit\") [ \"outPath\" ])"
if upstreamAtLeast 2.35.0; then
  withNovaStore check "fetchGit takes the revCount given for a dirty work tree" "let r = builtins.fetchGit { url = \"$fixture/dirty\"; lastModified = 5; revCount = 7; }; in builtins.toJSON [ r.lastModified r.revCount ]"
fi
if upstreamAtLeast 2.34.0; then
  dirtyHash=$(cd "$fixture" && nix-instantiate --eval -E "(builtins.fetchGit \"$fixture/dirty\").narHash" 2>/dev/null | tr -d '"')
  withConfig "pure-eval = true" withNovaStore check "fetchGit of a dirty work tree in pure mode, which a NAR hash checks" "(builtins.fetchGit { url = \"$fixture/dirty\"; narHash = \"$dirtyHash\"; }).rev"
fi
# The status is git's library's, which walks the work tree and runs no
# program over its files: a tracked file a directory has replaced, one a
# link to a directory now leads to, and one skipped in the work tree that
# is gone are deleted, while one assumed unchanged is unchanged, there or
# not; a name is read as its bytes, one that is no UTF-8 among them where
# the file system holds one; a file is held against the index as the
# library's own conversions clean it, and a filter the configuration names
# never runs, so one it requires where no program is there fails nothing,
# though git runs it for a file whose stat it no longer matches; a file
# git wrote in place of a link where core.symlinks is false is held
# against the link and read as the file it is; a file in a submodule's
# place is a change; and neither a commit refs/replace puts in HEAD's
# place, nor the variables git names to a hook it runs, nor a signature
# git would check before it shows a commit's time changes what is read.
commitAll() {
  git -C "$1" add -A
  git -C "$1" -c user.name=parity -c user.email=parity@localhost commit --quiet -m "$1"
}
listTree='r: builtins.toJSON [ r.rev r.lastModified r.narHash (builtins.readDir r.outPath) ]'
git init --quiet "$fixture/replaced"
mkdir "$fixture/replaced/a" "$fixture/replaced/elsewhere"
printf 'file\n' >"$fixture/replaced/x"
printf 'b\n' >"$fixture/replaced/a/b"
printf 'kept\n' >"$fixture/replaced/keep"
commitAll "$fixture/replaced"
rm "$fixture/replaced/x"
mkdir "$fixture/replaced/x"
printf 'secret\n' >"$fixture/replaced/x/secret"
mv "$fixture/replaced/a/b" "$fixture/replaced/elsewhere/b"
rmdir "$fixture/replaced/a"
ln -s elsewhere "$fixture/replaced/a"
withNovaStore check "fetchGit leaves out a tracked file a directory or a linked directory has replaced" "($listTree) (builtins.fetchGit \"$fixture/replaced\")"
git init --quiet "$fixture/sparse"
printf 'one\n' >"$fixture/sparse/kept"
printf 'one\n' >"$fixture/sparse/skipped"
commitAll "$fixture/sparse"
git -C "$fixture/sparse" update-index --skip-worktree skipped
rm "$fixture/sparse/skipped"
withNovaStore check "fetchGit takes a file skipped in the work tree and gone as deleted" "($listTree) (builtins.fetchGit \"$fixture/sparse\")"
git init --quiet "$fixture/names"
printf 'accented\n' >"$fixture/names/$(printf '\303\251').txt"
printf 'unspelled\n' 2>/dev/null >"$fixture/names/$(printf '\377').txt" || true
commitAll "$fixture/names"
withNovaStore check "fetchGit reads a tracked file's name as its bytes" "let r = builtins.fetchGit \"$fixture/names\"; in builtins.toJSON [ r.rev r.narHash (builtins.length (builtins.attrNames (builtins.readDir r.outPath))) ]"
git init --quiet "$fixture/standin"
printf 'one\n' >"$fixture/standin/a"
ln -s a "$fixture/standin/link"
commitAll "$fixture/standin"
git -C "$fixture/standin" config core.symlinks false
rm "$fixture/standin/link"
printf 'a' >"$fixture/standin/link"
withNovaStore check "fetchGit reads a file git wrote for a link as that file" "($listTree) (builtins.fetchGit \"$fixture/standin\")"
git init --quiet "$fixture/filters"
printf '*.big filter=required\n' >"$fixture/filters/.gitattributes"
printf 'big\n' >"$fixture/filters/a.big"
commitAll "$fixture/filters"
git -C "$fixture/filters" config filter.required.clean 'nova-nix-parity-no-such-filter clean -- %f'
git -C "$fixture/filters" config filter.required.required true
# A second on, so the stat git keeps of the file no longer matches.
sleep 1
touch "$fixture/filters/a.big"
withNovaStore check "fetchGit runs no filter the repository's configuration names" "($listTree) (builtins.fetchGit \"$fixture/filters\")"
GIT_INDEX_FILE="$fixture/clean/.git/index.lock" GIT_DIR="$fixture/dirty/.git" withNovaStore check "fetchGit reads the repository it is handed whatever git's variables name" "($listTree) (builtins.fetchGit \"$fixture/clean\")"
# A commit a ref or a revision names is read alike: upstream reads it from
# the repository with its git library, which reads none of the variables.
# The HEAD of a bare repository it fetches with git, which inherits them,
# under a git directory named on its command line, which none of them
# overrides (from 2.27.0), its progress shown on standard error with the
# rest compared (from 2.33.0; earlier releases fetch quietly).
cleanRev=$(git -C "$fixture/clean" rev-parse HEAD)
git clone --quiet --bare "$fixture/clean" "$fixture/clean.git"
GIT_INDEX_FILE="$fixture/clean/.git/index.lock" GIT_DIR="$fixture/dirty/.git" withNovaStore check "fetchGit of a ref reads the repository it is handed whatever git's variables name" "($listTree) (builtins.fetchGit { url = \"$fixture/clean\"; ref = \"HEAD\"; })"
GIT_INDEX_FILE="$fixture/clean/.git/index.lock" GIT_DIR="$fixture/dirty/.git" withNovaStore check "fetchGit of a revision reads the repository it is handed whatever git's variables name" "($listTree) (builtins.fetchGit { url = \"$fixture/clean\"; rev = \"$cleanRev\"; })"
if upstreamAtLeast 2.33.0; then
  GIT_INDEX_FILE="$fixture/clean/.git/index.lock" GIT_DIR="$fixture/dirty/.git" withNovaStore check "fetchGit of a bare repository reads it whatever git's variables name" "($listTree) (builtins.fetchGit \"$fixture/clean.git\")"
fi
# A commit's files are the bytes its blobs hold: upstream reads each with
# its git library, which converts none, whatever the attributes ask a
# checkout to convert.  The files are committed before the attributes,
# and the attributes alone after them, so each is held as it is written:
# adding every file again would convert one whose stat git cannot trust.
git init --quiet "$fixture/converted"
printf 'one\n\044Id\044\n' >"$fixture/converted/a"
printf 'two\n' >"$fixture/converted/w"
commitAll "$fixture/converted"
printf '* text eol=crlf ident\nw working-tree-encoding=UTF-16LE\n' >"$fixture/converted/.gitattributes"
git -C "$fixture/converted" add -- .gitattributes
git -C "$fixture/converted" -c user.name=parity -c user.email=parity@localhost commit --quiet -m attributes
convertedRev=$(git -C "$fixture/converted" rev-parse HEAD)
withNovaStore check "fetchGit of a revision keeps the bytes of a commit whose attributes ask a checkout to convert them" "($readTree) (builtins.fetchGit { url = \"$fixture/converted\"; rev = \"$convertedRev\"; })"
if command -v ssh-keygen >/dev/null 2>&1; then
  git init --quiet "$fixture/signed"
  printf 'one\n' >"$fixture/signed/a"
  git -C "$fixture/signed" add a
  ssh-keygen -q -t ed25519 -N '' -C parity -f "$fixture/signing-key"
  git -C "$fixture/signed" -c user.name=parity -c user.email=parity@localhost -c gpg.format=ssh -c user.signingkey="$fixture/signing-key.pub" commit --quiet -S -m signed
  git -C "$fixture/signed" config log.showSignature true
  withNovaStore check "fetchGit reads a signed HEAD commit's time" "($listTree) (builtins.fetchGit \"$fixture/signed\")"
  # A commit a revision names is read from the commit too, where the
  # global configuration, not the repository's, asks git to show a
  # signature.
  signedRev=$(git -C "$fixture/signed" rev-parse HEAD)
  printf '[log]\n\tshowSignature = true\n' >"$fixture/show-signature.gitconfig"
  GIT_CONFIG_GLOBAL="$fixture/show-signature.gitconfig" withNovaStore check "fetchGit of a revision reads a signed commit's time" "($listTree) (builtins.fetchGit { url = \"$fixture/signed\"; rev = \"$signedRev\"; })"
fi
git init --quiet "$fixture/assumed"
printf 'one\n' >"$fixture/assumed/kept"
printf 'one\n' >"$fixture/assumed/gone"
commitAll "$fixture/assumed"
git -C "$fixture/assumed" update-index --assume-unchanged gone
rm "$fixture/assumed/gone"
printf 'added\n' >"$fixture/assumed/added"
git -C "$fixture/assumed" add added
git -C "$fixture/assumed" update-index --assume-unchanged added
withNovaStore check "fetchGit takes a file assumed unchanged as unchanged, there or not" "($listTree) (builtins.fetchGit \"$fixture/assumed\")"
git init --quiet "$fixture/converted"
printf '*.txt text eol=crlf\n*.auto text=auto eol=crlf\n*.id ident\n' >"$fixture/converted/.gitattributes"
printf 'a\nb\n' >"$fixture/converted/t.txt"
printf 'a\nb\n' >"$fixture/converted/t.auto"
# The ident keyword is git's, not the shell's.
# shellcheck disable=SC2016
printf '$Id$\n' >"$fixture/converted/v.id"
commitAll "$fixture/converted" 2>/dev/null
rm "$fixture/converted/t.txt" "$fixture/converted/t.auto" "$fixture/converted/v.id"
git -C "$fixture/converted" checkout -- t.txt t.auto v.id
# A core.eol git's library cannot read, which git takes whatever it is,
# leaves every path's conversion undecided: every CRLF is converted,
# whatever the attributes say.
git init --quiet "$fixture/eolunread"
printf '*.txt -text\n' >"$fixture/eolunread/.gitattributes"
printf 'a\r\nb\r\n' >"$fixture/eolunread/t.txt"
commitAll "$fixture/eolunread"
git -C "$fixture/eolunread" config core.eol sometimes
git init --quiet "$fixture/safecrlf"
printf 'a\nb\n' >"$fixture/safecrlf/a.txt"
commitAll "$fixture/safecrlf"
git -C "$fixture/safecrlf" config core.eol sometimes
git -C "$fixture/safecrlf" config core.safecrlf true
# A second on, so the content decides rather than the stat git keeps.
sleep 1
touch "$fixture/converted/t.txt" "$fixture/converted/t.auto" "$fixture/converted/v.id" "$fixture/eolunread/t.txt" "$fixture/safecrlf/a.txt"
withNovaStore check "fetchGit holds a file against the index as git's conversions clean it" "($listTree) (builtins.fetchGit \"$fixture/converted\")"
withNovaStore check "fetchGit converts every CRLF where git's library cannot read core.eol" "($listTree) (builtins.fetchGit \"$fixture/eolunread\")"
# 2.24.9 words the failure without the library's error code.
if upstreamAtLeast 2.34.0; then
  withNovaStore refused "fetchGit fails as git's library does where core.eol cannot be read and core.safecrlf is true" "builtins.fetchGit \"$fixture/safecrlf\""
fi
git init --quiet "$fixture/replacement"
printf 'one\n' >"$fixture/replacement/a"
commitAll "$fixture/replacement"
replacedRev=$(git -C "$fixture/replacement" rev-parse HEAD)
printf 'two\n' >"$fixture/replacement/a"
commitAll "$fixture/replacement"
git -C "$fixture/replacement" replace HEAD "$replacedRev"
withNovaStore check "fetchGit reads HEAD as git's library reads it, whatever refs/replace names" "($listTree) (builtins.fetchGit \"$fixture/replacement\")"
# 2.24.9 and 2.34.9 read the file now at the submodule's path into the
# tree, as a type change is no deletion and no .gitmodules names a
# submodule there, where 2.36.0 mounts an empty directory for every
# submodule the index holds as merged.  2.36.0 reads the tree it fetched
# through the work tree it mounts at the store path, and its listing of a
# directory gives the type of what the disk holds at a mount, where the
# path itself is the empty directory its NAR holds, so the tree is read
# here by each entry's own type.
if upstreamAtLeast 2.36.0; then
  git init --quiet "$fixture/displaced"
  printf 'one\n' >"$fixture/displaced/a"
  commitAll "$fixture/displaced"
  git -C "$fixture/displaced" update-index --add --cacheinfo "160000,$(git -C "$fixture/displaced" rev-parse HEAD),sub"
  git -C "$fixture/displaced" -c user.name=parity -c user.email=parity@localhost commit --quiet -m sub
  printf 'a file\n' >"$fixture/displaced/sub"
  # The ${ is Nix's interpolation, not the shell's.
  # shellcheck disable=SC2016
  typedTree='r: builtins.toJSON [ r.rev r.lastModified r.narHash (builtins.mapAttrs (name: _: builtins.readFileType "${r.outPath}/${name}") (builtins.readDir r.outPath)) ]'
  withNovaStore check "fetchGit takes a file in a submodule's place for a change" "($typedTree) (builtins.fetchGit \"$fixture/displaced\")"
fi
# A submodule a merge left unresolved: a three-way read of trees whose
# submodule commits all differ leaves its three sides in the index.  It
# is a change, and its path is read as the disk holds it, as no release
# mounts a submodule the index does not hold as merged.
git init --quiet "$fixture/torn"
printf 'one\n' >"$fixture/torn/a"
commitAll "$fixture/torn"
for step in one two three; do
  git -C "$fixture/torn" update-index --add --cacheinfo "160000,$(git -C "$fixture/torn" rev-parse HEAD),sub"
  git -C "$fixture/torn" -c user.name=parity -c user.email=parity@localhost commit --quiet -m "$step"
done
git -C "$fixture/torn" read-tree -m HEAD~2 HEAD HEAD~1
mkdir "$fixture/torn/sub"
printf 'inside\n' >"$fixture/torn/sub/inside"
withNovaStore check "fetchGit takes a submodule a merge left unresolved for a change, and reads what the disk holds there" "($listTree) (builtins.fetchGit \"$fixture/torn\")"
# A commit fetched with its submodules, held to its NAR hash: the tree each
# relative URL leads to, from the repository's path while it has no remote
# and from its origin once it has one, a submodule's own submodule, one
# whose settings tell git to update none, and a commit .gitmodules does not
# name, which is an empty directory.
recordSubmodules() {
  local dir=$1 commit
  shift
  git -C "$dir" add -- .gitmodules
  for commit in "$@"; do
    git -C "$dir" update-index --add --cacheinfo "160000,$commit"
  done
  git -C "$dir" -c user.name=parity -c user.email=parity@localhost commit --quiet -m submodules
}
for place in parts elsewhere; do
  git init --quiet "$fixture/$place/inner"
  printf 'inner of %s\n' "$place" >"$fixture/$place/inner/i"
  commitAll "$fixture/$place/inner"
  git init --quiet "$fixture/$place/sub"
  printf 'sub of %s\n' "$place" >"$fixture/$place/sub/s"
  commitAll "$fixture/$place/sub"
  printf '[submodule "inner"]\n\tpath = in/ner\n\turl = ../inner\n' >"$fixture/$place/sub/.gitmodules"
  recordSubmodules "$fixture/$place/sub" "$(git -C "$fixture/$place/inner" rev-parse HEAD),in/ner"
done
git init --quiet "$fixture/parts/super"
printf 'super\n' >"$fixture/parts/super/a"
commitAll "$fixture/parts/super"
printf '[submodule "sub"]\n\tpath = sub\n\turl = ../sub\n\tupdate = none\n' >"$fixture/parts/super/.gitmodules"
subRev=$(git -C "$fixture/parts/sub" rev-parse HEAD)
recordSubmodules "$fixture/parts/super" "$subRev,sub" "$subRev,unnamed"
withSubmodules() {
  printf 'let r = builtins.fetchGit { url = "%s"; rev = "%s"; submodules = true; }; in builtins.toJSON [ r.rev r.narHash r.submodules ]' "$1" "$(git -C "$1" rev-parse HEAD)"
}
withNovaStore check "fetchGit fetches a commit's submodules by URLs relative to its path" "$(withSubmodules "$fixture/parts/super")"
git -C "$fixture/parts/super" remote add origin "$fixture/elsewhere/super"
recordSubmodules "$fixture/parts/super" "$(git -C "$fixture/elsewhere/sub" rev-parse HEAD),sub"
withNovaStore check "fetchGit fetches a commit's submodules by URLs relative to its origin" "$(withSubmodules "$fixture/parts/super")"
printf '[include]\n\tpath = other\n[submodule "sub"]\n\tpath = sub\n\turl = ../sub\n' >"$fixture/parts/super/.gitmodules"
recordSubmodules "$fixture/parts/super"
withNovaStore check "fetchGit fetches the submodules of a .gitmodules that includes a file by a relative path" "$(withSubmodules "$fixture/parts/super")"
printf '\357\273\277[submodule "sub"]\n\tpath = sub\n\turl = ../sub\n' >"$fixture/parts/super/.gitmodules"
recordSubmodules "$fixture/parts/super"
withNovaStore check "fetchGit fetches the submodules of a .gitmodules that starts with a byte order mark" "$(withSubmodules "$fixture/parts/super")"
printf '[submodule "sub"]\n\tpath = sub\n' >"$fixture/parts/super/.gitmodules"
recordSubmodules "$fixture/parts/super"
withNovaStore refused "fetchGit refuses a submodule with no URL" "$(withSubmodules "$fixture/parts/super")"
echo

echo "== what fetchTarball refuses of its URL =="
# The tarball fetcher parses its URL before it reads anything
# (downloadTarball_ in tarball.cc), with the parser every input's URL is
# read by (parseURL in url.cc), and what the parser refuses is refused
# under no line naming the input; the rows compare the final line, since
# upstream's report also holds the frame of the builtin's call, which
# nova-nix does not print.  A file URL whose authority names a host is
# refused, the names curl reads as this machine among them, though the
# archive is there, and whatever application stands before the
# transport.  fetchurl hands its URL to curl unparsed, so it reads the
# file such a URL names (the localhost row among the fetcher rows
# above).  A search path entry upstream downloads goes through the same
# fetcher, so it is warned of as one that cannot be downloaded and then
# looked for as a path.  2.24.9 names the authority as it is written; from
# 2.34.0 it is named as it renders, its escapes decoded, so a drive where
# the authority stands is named by its letter on every platform, and a URL
# the grammar does not read is refused with Boost.URL's reason.
refused "fetchTarball of a file URL with a host" 'builtins.fetchTarball "file://host/nonexistent-parity.tar"'
refused "fetchTarball of a file URL naming localhost" "builtins.fetchTarball \"file://localhost$fixture/parity.tar.gz\""
refused "fetchTarball of a file URL naming 127.0.0.1" "builtins.fetchTarball \"file://127.0.0.1$fixture/parity.tar.gz\""
refused "fetchTarball of a file URL naming an IPv6 address" 'builtins.fetchTarball "file://[::1]/nonexistent-parity.tar"'
refused "a user and a port are part of the authority named" 'builtins.fetchTarball "file://user@host:80/nonexistent-parity.tar"'
refused "an application before the file transport" 'builtins.fetchTarball "tarball+file://host/nonexistent-parity.tar"'
refused "a pinned fetchTarball of a file URL with a host" 'builtins.fetchTarball { url = "file://host/nonexistent-parity.tar"; sha256 = "0000000000000000000000000000000000000000000000000000"; }'
NIX_PATH="t=file://localhost$fixture/parity.tar.gz" refused "a search path entry whose file URL names a host is not downloaded" '<t>' "ignoring"
if upstreamAtLeast 2.34.0; then
  refused "the authority is named with its escapes decoded" 'builtins.fetchTarball "file://h%6Fst/nonexistent-parity.tar"'
  refused "fetchTarball of a file URL with a drive where its authority stands" 'builtins.fetchTarball "file://C:/nonexistent-parity.tar"'
  refused "fetchTarball of a URL with no scheme" 'builtins.fetchTarball "nonexistent-parity"'
  refused "fetchTarball of a URL the grammar stops short in" 'builtins.fetchTarball "file:///nonexistent parity.tar"'
  refused "fetchTarball of a URL the grammar does not read" 'builtins.fetchTarball "http://[::1"'
fi
echo

echo "== what fetchGit makes of its arguments =="
# fetchTree collects each value in symbol order, the URL as fixGitURL makes
# it, sets exportIgnore unless submodules are asked for, and reads the input
# from them as the git scheme reads one, refusing the first name it does not
# take, by name (fetchTree.cc, fetchers.cc, git.cc), and nothing is fetched.
# 2.25.0 passes over __final as over type, and 2.27.0 rewords the type and
# per-value refusals.  fixGitURL refuses a URL with a scheme it cannot parse
# at 2.34.9 and not at 2.24.14, and one with no scheme at 2.35.6 and not at
# 2.34.9.  An input that says it is final is refused, named by its URL,
# once its URI is checked, at 2.34.9 and 2.36.0.  A URL argument is read
# as a set's url, under a line 2.34.9 words as 2.36.0 does.  2.34.9
# refuses a ref of one level that starts with a dash.  A row that names a
# remote runs under restrict-eval, and one that must pass the URI gate
# names a local repository that is not there, so a fetch it should refuse
# cannot reach the network.
refused "an argument is forced before an unknown name" 'builtins.fetchGit { url = "https://example.org/r.git"; parityB = throw "b"; parityA = throw "a"; }'
refused "the first unknown name by name" 'builtins.fetchGit { url = "https://example.org/r.git"; parityD = 1; parityC = 2; }'
NIX_CONFIG="restrict-eval = true" refused "submodules is read as a Boolean before any name is refused" 'builtins.fetchGit { url = "https://example.invalid/r.git"; submodules = "yes"; parityF = 1; }'
NIX_CONFIG="restrict-eval = true" refused "a ref that is not a string" 'builtins.fetchGit { url = "https://example.invalid/r.git"; ref = 5; }'
refused "a url that is not a string" 'builtins.fetchGit { url = 5; }'
refused "a set without a url" 'builtins.fetchGit { name = "parity"; }'
NIX_CONFIG="restrict-eval = true" refused "a ref git does not take" 'builtins.fetchGit { url = "https://example.invalid/r.git"; ref = "a..b"; }'
if upstreamAtLeast 2.25.0; then
  refused "__final is passed over by the scheme's check" 'builtins.fetchGit { url = "https://example.org/r.git"; __final = true; parityE = 1; }'
fi
if upstreamAtLeast 2.27.0; then
  refused "a value fetchTree does not take" 'builtins.fetchGit { url = "https://example.org/r.git"; rev = [ ]; }'
  refused "a negative integer" 'builtins.fetchGit { url = "https://example.org/r.git"; revCount = -1; }'
  refused "a type" 'builtins.fetchGit { type = "git"; url = "https://example.org/r.git"; }'
fi
# URLs Boost.URL's grammar takes, so they end at the throw and nothing is
# fetched: a fragment takes a #, a query takes brackets and an IPv6 host
# may name a zone.  2.24.14 does not parse a URL as it reads the
# arguments, so they end there at every release.  The last three, a
# lower-case v, a dotted tail after an IPv6 prefix and a name of five
# numbers, are the other side of those rules.
for url in \
  'http://h/a#b#c' \
  'http://h/a?b[c]=[d]' \
  'http://[fe80::1%25en0]/' \
  'http://[v1.x]/' \
  'http://[::ffff:1.2.3.4]:80/' \
  'http://1.2.3.4.5/'; do
  NIX_CONFIG="restrict-eval = true" refused "the URL $url is taken by the grammar" "builtins.fetchGit { url = \"$url\"; parityLater = throw \"later\"; }"
done
if upstreamAtLeast 2.34.0; then
  NIX_CONFIG="restrict-eval = true" refused "a url is parsed at its turn" 'builtins.fetchGit { url = "https://example.invalid/a b"; parityLater = throw "later"; }'
  # A URL the grammar refuses carries Boost.URL's reason: mismatch where
  # neither a URI nor a relative reference reads the string at all, and
  # leftover where one reads the front of it and stops (parseURL in
  # url.cc).  An IPvFuture host starts with a lower-case v, so one with
  # an upper-case V is refused.
  for url in \
    'http://[::1' \
    'http://[::g]/' \
    'http://[V1.x]/' \
    'http://[::1%25]/' \
    'http://[1:2:3:4:5:6:7]/' \
    'http://h%zz/' \
    'http://u%zz@h/' \
    'http://h/%zz' \
    'http://h/a#b%zz' \
    '1http://h/a'; do
    NIX_CONFIG="restrict-eval = true" refused "the URL $url is read as the grammar reads it" "builtins.fetchGit { url = \"$url\"; parityLater = throw \"later\"; }"
  done
  # The other side of those rules: URLs that a check of the whole string
  # against RFC 3986 answers as the rules read one at a time do, a
  # leftover among them.  They mark where the rows above stop.
  for url in \
    'http://[::1]x/' \
    'http://h:x/' \
    'http://1.2.3.4%zz' \
    'http://u@@h/' \
    'http://h/a?b%zz' \
    'http://h/a#b c'; do
    NIX_CONFIG="restrict-eval = true" refused "the URL $url, on the other side of a rule, is read as the grammar reads it" "builtins.fetchGit { url = \"$url\"; parityLater = throw \"later\"; }"
  done
  refused "a URL argument, under its line" 'builtins.fetchGit 1' "the first argument passed to 'fetchGit'"
  NIX_CONFIG="restrict-eval = true" refused "a URL argument is parsed as a set's url is" 'builtins.fetchGit "https://example.invalid/a b"'
  NIX_CONFIG="restrict-eval = true" refused "a ref of one level that starts with a dash" 'builtins.fetchGit { url = "https://example.invalid/r.git"; ref = "-x"; }'
  refused "a final input, named by its URL" 'builtins.fetchGit { url = "file:///nonexistent-parity"; __final = true; submodules = true; }'
  refused "a __final that is not a Boolean" 'builtins.fetchGit { url = "file:///nonexistent-parity"; __final = "parity"; }'
fi
if upstreamAtLeast 2.35.0; then
  refused "a url with no scheme is refused at its turn" 'builtins.fetchGit { url = "parity"; parityLater = throw "later"; }'
  refused "a URL argument with no scheme" 'builtins.fetchGit "./parity"'
fi
echo

echo "== zips unpacked as upstream unpacks them =="
# libarchive removes each compression an archive's bytes announce, up to
# 24 of them, before it tells a zip from a tar, and reads a zip inside one
# forward, as an archive it cannot seek in, so the mode only the central
# directory holds is lost where a zip a .zip URL names keeps it.  It reads
# entries that bzip2, xz and zstd compress, refusing one zstd compresses
# whose last decode call fills its output buffer, and refuses an extended
# timestamp field with no flags and an AES field under six bytes.  It
# passes over a directory whose sizes follow its data without checking
# them, a failure of that skip it does not report standing when the
# archive then ends, and refuses the entry after an encrypted directory.
# zip writes none of these, so the archives that hold them are written
# byte by byte, a zstd entry's data by the zstd tool.  Each row compares
# the value alone, as the tarball rows below do.
zips="$fixture/zips"
mkdir -p "$zips/tree/pkg"
printf 'alpha\n' >"$zips/tree/pkg/a"
printf '#!/bin/sh\n' >"$zips/tree/pkg/run"
chmod +x "$zips/tree/pkg/run"
(cd "$zips/tree" && zip -q -X -r "$zips/plain.zip" pkg)
gzip -c "$zips/plain.zip" >"$zips/plain.zip.gz"
bzip2 -c "$zips/plain.zip" >"$zips/plain.zip.bz2"
xz -c "$zips/plain.zip" >"$zips/plain.zip.xz"
zstd -q -c "$zips/plain.zip" >"$zips/plain.zip.zst"
xz -c "$zips/plain.zip.gz" >"$zips/plain.zip.gz.xz"
cp "$zips/plain.zip" "$zips/layered.gz"
for _ in $(seq 1 25); do
  gzip -c "$zips/layered.gz" >"$zips/layered.next" && mv "$zips/layered.next" "$zips/layered.gz"
done
printf 'gamma gamma gamma\n' >"$zips/gamma"
zstd -q -c "$zips/gamma" >"$zips/gamma.zst"
head -c 131072 /dev/zero | tr '\0' 'z' >"$zips/whole"
zstd -q -c "$zips/whole" >"$zips/whole.zst"
head -c 262144 /dev/zero | tr '\0' 'z' >"$zips/twice"
zstd -q -c "$zips/twice" >"$zips/twice.zst"
python3 -I - "$zips" <<'EOF'
import bz2, gzip, lzma, os, struct, sys, zlib
zips = sys.argv[1]
def crc(data):
    return zlib.crc32(data) & 0xffffffff
def entry(name, body, method=0, data=None, extra=b"", trailing=False, checksum=None, mode=0o100644):
    data = body if data is None else data
    checksum = crc(body) if checksum is None else checksum
    sizes = (0, 0, 0) if trailing else (checksum, len(data), len(body))
    local = b"PK\x03\x04" + struct.pack("<HHHHHIIIHH", 20, 8 if trailing else 0, method, 0, 0x21, *sizes, len(name), len(extra)) + name + extra + data
    if trailing:
        local += b"PK\x07\x08" + struct.pack("<III", checksum, len(data), len(body))
    central = struct.pack("<HHHHHHIIIHHHHHI", 0x0314, 20, 8 if trailing else 0, method, 0, 0x21, checksum, len(data), len(body), len(name), 0, 0, 0, 0, mode << 16)
    return local, central, name
def archive(entries):
    out, directory = b"", b""
    for local, central, name in entries:
        directory += b"PK\x01\x02" + central + struct.pack("<I", len(out)) + name
        out += local
    return out + directory + b"PK\x05\x06" + struct.pack("<HHHHIIH", 0, 0, len(entries), len(entries), len(directory), len(out), 0)
def write(name, data):
    with open(os.path.join(zips, name), "wb") as f:
        f.write(data)
alpha, beta = b"alpha alpha alpha\n", b"beta beta beta\n"
with open(os.path.join(zips, "gamma"), "rb") as f:
    gamma = f.read()
with open(os.path.join(zips, "gamma.zst"), "rb") as f:
    gammaZstd = f.read()
xzOf = lambda data: lzma.compress(data, format=lzma.FORMAT_XZ)
methods = archive([entry(b"pkg/a", alpha, 12, bz2.compress(alpha)), entry(b"pkg/b", beta, 95, xzOf(beta)), entry(b"pkg/c", gamma, 93, gammaZstd)])
write("methods.zip", methods)
write("methods.zip.gz", gzip.compress(methods))
write("trailing.zip.gz", gzip.compress(archive([entry(b"pkg/a", alpha, 12, bz2.compress(alpha), trailing=True), entry(b"pkg/b", beta, 95, xzOf(beta), trailing=True)])))
write("trailing-zstd.zip.gz", gzip.compress(archive([entry(b"pkg/c", gamma, 93, gammaZstd, trailing=True)])))
write("times.zip", archive([entry(b"pkg/a", alpha, extra=b"\x55\x54\x00\x00")]))
write("aes.zip", archive([entry(b"pkg/a", alpha, extra=b"\x01\x99\x05\x00\x02\x00AE\x03")]))
write("skipped.zip.gz", gzip.compress(archive([entry(b"pkg/d/", b"junk", trailing=True, checksum=0x1234, mode=0o040755), entry(b"pkg/a", alpha)])))
# A directory whose Zip64 field has libarchive pass a descriptor of 24
# bytes, in an archive that ends after the 16 written; and an encrypted
# directory followed by no signature.  Neither has a central directory.
first, _, _ = entry(b"pkg/a", alpha)
cut, _, _ = entry(b"pkg/d/", b"junk", extra=b"\x01\x00\x00\x00", trailing=True, mode=0o040755)
write("wide-cut.zip.gz", gzip.compress(first + cut))
encrypted = b"PK\x03\x04" + struct.pack("<HHHHHIIIHH", 20, 9, 0, 0, 0x21, 0, 0, 0, 6, 0) + b"pkg/d/" + b"0123456789abjunkjunk"
write("encrypted.zip.gz", gzip.compress(first + encrypted))
# An entry zstd compresses whose output is exactly libarchive's 128 KiB
# output buffer, which its last decode call fills.
with open(os.path.join(zips, "whole"), "rb") as f:
    whole = f.read()
with open(os.path.join(zips, "whole.zst"), "rb") as f:
    wholeZstd = f.read()
filled = archive([entry(b"pkg/w", whole, 93, wholeZstd)])
write("filled.zip", filled)
write("filled.zip.gz", gzip.compress(filled))
# And one whose output is two of those buffers.
with open(os.path.join(zips, "twice"), "rb") as f:
    twice = f.read()
with open(os.path.join(zips, "twice.zst"), "rb") as f:
    twiceZstd = f.read()
filledTwice = archive([entry(b"pkg/w", twice, 93, twiceZstd)])
write("filled-twice.zip", filledTwice)
write("filled-twice.zip.gz", gzip.compress(filledTwice))
EOF
zipOf() {
  printf 'builtins.fetchTarball "file://%s"' "$zips/$1"
}
withNovaStore checkValue "a zip at a .zip URL keeps the modes its central directory gives" "$(zipOf plain.zip)"
for compressed in plain.zip.gz plain.zip.bz2 plain.zip.xz plain.zip.zst plain.zip.gz.xz; do
  withNovaStore checkValue "a zip inside the compressions of $compressed is read forward" "$(zipOf "$compressed")"
done
refused "a zip inside 25 compressions" "$(zipOf layered.gz)"
withNovaStore checkValue "entries bzip2, xz and zstd compress, read through the central directory" "$(zipOf methods.zip)"
withNovaStore checkValue "entries bzip2, xz and zstd compress, read forward" "$(zipOf methods.zip.gz)"
withNovaStore checkValue "the contents of an entry zstd compresses" "builtins.readFile \"\${$(zipOf methods.zip)}/c\""
refused "an extended timestamp field with no flags" "$(zipOf times.zip)"
refused "an AES field under six bytes" "$(zipOf aes.zip)"
withNovaStore checkValue "a directory whose sizes follow its data is passed over unchecked" "$(zipOf skipped.zip.gz)"
refused "a Zip64 descriptor passed over that the archive ends inside" "$(zipOf wide-cut.zip.gz)"
refused "an encrypted directory that no entry follows" "$(zipOf encrypted.zip.gz)"
# Each libarchive the releases link refuses a zstd entry whose last decode
# call fills its output buffer: 3.7.4 in 2.24.9, 3.8.4 in 2.34.9 and 3.8.10
# in 2.36.0.  2.24.9 words a file it cannot read without libarchive's
# reason.
if upstreamAtLeast 2.34.0; then
  refused "an entry zstd compresses whose last call fills the output buffer, read through the central directory" "$(zipOf filled.zip)"
  refused "an entry zstd compresses whose last call fills the output buffer, read forward" "$(zipOf filled.zip.gz)"
  refused "an entry zstd compresses whose output is two buffers, read through the central directory" "$(zipOf filled-twice.zip)"
  refused "an entry zstd compresses whose output is two buffers, read forward" "$(zipOf filled-twice.zip.gz)"
fi
# libarchive reads an entry bzip2, xz or zstd compresses whose sizes follow
# its data from 3.8.9: the 2.36.0 release links 3.8.10.  Before, it cuts
# the decoder's input to the compressed size the header gives, which for
# such an entry is nothing, and refuses the entry, as truncated for bzip2
# and zstd and with an xz error for xz, as the 3.8.4 that the 2.34.9
# release links does.
if upstreamAtLeast 2.36.0; then
  withNovaStore checkValue "entries bzip2 and xz compress, whose sizes follow their data" "$(zipOf trailing.zip.gz)"
  withNovaStore checkValue "an entry zstd compresses, whose sizes follow its data" "$(zipOf trailing-zstd.zip.gz)"
fi
echo

echo "== a temporary a fetch cannot remove =="
# With TMPDIR a directory the evaluator may make a directory in but not
# read, a temporary made there cannot be removed, as its removal opens
# TMPDIR.  Upstream downloads a zip a .zip URL names to a temporary file
# there, reports the failure to remove it
# as an error it ignores, and goes on; nova-nix unpacks the zip in a
# scratch directory there and must do the same.  Upstream reads a commit
# of a repository on this machine where it is, with no temporary, and
# prints no such line, so the row of fetchGit, whose clone nova-nix cannot
# remove there, compares the value alone.  The zip's URL and the
# repository are ones no other row fetches, so neither side answers them
# from what it remembers.  Root reads the directory all the same, so
# nothing is compared under it.  The directory is readable again, and
# gone, after the section.
if [ "$(id -u)" -ne 0 ]; then
  unreadable="$fixture/unreadable"
  mkdir "$unreadable"
  cp "$zips/plain.zip" "$zips/unremoved.zip"
  git init --quiet "$fixture/clone-repo"
  printf 'in a clone\n' >"$fixture/clone-repo/f"
  git -C "$fixture/clone-repo" add f
  git -C "$fixture/clone-repo" -c user.name=parity -c user.email=parity@localhost commit --quiet -m f
  cloneRev=$(git -C "$fixture/clone-repo" rev-parse HEAD)
  chmod u-r "$unreadable"
  TMPDIR="$unreadable" withNovaStore checkIgnoredOnce "a zip whose temporary cannot be removed" "$(zipOf unremoved.zip)"
  TMPDIR="$unreadable" withNovaStore checkValue "a commit fetchGit clones where the clone cannot be removed" "(builtins.fetchGit { url = \"$fixture/clone-repo\"; rev = \"$cloneRev\"; }).outPath"
  chmod u+r "$unreadable"
  chmod -R u+w "$unreadable"
  rm -rf "$unreadable"
fi
echo

echo "== tarballs unpacked as upstream unpacks them =="
# The tree is the archive's own: a lone top-level directory is its root,
# and anything else at the top stays.  A macOS archive's AppleDouble
# entries are files, as upstream reads them.  GNU tar writes a long name
# as a long-name entry.  Each row compares the value alone, as the
# fetcher rows above do.
tarballs="$fixture/tarballs"
mkdir -p "$tarballs/two/a" "$tarballs/two/b" "$tarballs/mac/pkg" "$tarballs/kinds/top/bin" "$tarballs/kinds/top/$(printf 'n%.0s' $(seq 1 120))"
printf 'f\n' >"$tarballs/two/a/f"
printf 'g\n' >"$tarballs/two/b/g"
tar -C "$tarballs/two" -czf "$tarballs/two.tar.gz" a b
printf 'appledouble\n' >"$tarballs/mac/._pkg"
printf 'appledouble\n' >"$tarballs/mac/pkg/._run"
printf 'appledouble\n' >"$tarballs/mac/pkg/._data"
printf '#!/bin/sh\n' >"$tarballs/mac/pkg/run"
chmod +x "$tarballs/mac/pkg/run"
printf 'data\n' >"$tarballs/mac/pkg/data"
tar -C "$tarballs/mac" -czf "$tarballs/mac.tar.gz" ._pkg pkg
printf '#!/bin/sh\n' >"$tarballs/kinds/top/bin/run"
chmod +x "$tarballs/kinds/top/bin/run"
printf 'long\n' >"$tarballs/kinds/top/$(printf 'n%.0s' $(seq 1 120))/f"
ln -s bin/run "$tarballs/kinds/top/link"
tar -C "$tarballs/kinds" -cJf "$tarballs/kinds.tar.xz" top
tar -C "$tarballs/kinds" -cjf "$tarballs/kinds.tar.bz2" top
tar -C "$tarballs/kinds" -cf "$tarballs/kinds.tar" top
fetchTarballOf() {
  printf 'builtins.fetchTarball "file://%s"' "$tarballs/$1"
}
withNovaStore checkValue "a tarball with two top-level directories keeps both" "$(fetchTarballOf two.tar.gz)"
withNovaStore checkValue "a macOS tarball's AppleDouble entries are files" "$(fetchTarballOf mac.tar.gz)"
withNovaStore checkValue "an xz tarball's executable, symlink and long name" "$(fetchTarballOf kinds.tar.xz)"
withNovaStore checkValue "a bzip2 tarball is the same tree" "$(fetchTarballOf kinds.tar.bz2)"
withNovaStore checkValue "an uncompressed tarball is the same tree" "$(fetchTarballOf kinds.tar)"
withNovaStore checkValue "what a tarball holds, read through its store path" "builtins.readDir (builtins.fetchTarball \"file://$tarballs/mac.tar.gz\")"
# From 2.36.0 an archive is unpacked into a Git tree, which keeps an empty
# directory; a hard link names what its target is where the link is in the
# archive, so a target appended again later leaves the link as it was,
# with a warning on stderr.  A local tarball that is missing or a
# directory is refused before it is read, and a pin the tree does not
# match is refused in its NAR hash words.
if upstreamAtLeast 2.36.0; then
  mkdir -p "$tarballs/hollow/top/empty" "$tarballs/linked/top" "$tarballs/plain-directory"
  printf 'kept\n' >"$tarballs/hollow/top/f"
  tar -C "$tarballs/hollow" -czf "$tarballs/hollow.tar.gz" top
  printf 'before\n' >"$tarballs/linked/top/target"
  ln "$tarballs/linked/top/target" "$tarballs/linked/top/link"
  tar -C "$tarballs/linked" -cf "$tarballs/linked.tar" top/target top/link
  rm "$tarballs/linked/top/target"
  printf 'after\n' >"$tarballs/linked/top/target"
  tar -C "$tarballs/linked" -rf "$tarballs/linked.tar" top/target
  withNovaStore checkValue "an empty directory in a tarball is kept" "$(fetchTarballOf hollow.tar.gz)"
  withNovaStore checkValue "a hard link keeps what its target was when the target is appended again" "$(fetchTarballOf linked.tar)"
  withNovaStore checkValue "the hard link's contents" "builtins.readFile \"\${$(fetchTarballOf linked.tar)}/link\""
  # An entry that continues a file of an earlier volume has the type its mode
  # holds, and none where the mode holds only permissions.  Python's tarfile
  # writes only those, so the mode goes into the header it made.
  python3 -I - "$tarballs" <<'EOF'
import sys, tarfile
for name, mode in (("untyped", 0o644), ("typed", 0o100644)):
    entry = tarfile.TarInfo("top/f")
    entry.type = b"M"
    entry.size = len(b"rest\n")
    header = bytearray(entry.tobuf(tarfile.GNU_FORMAT))
    header[100:108] = b"%07o\0" % mode
    header[148:156] = b" " * 8
    header[148:156] = b"%06o\0 " % sum(header)
    with open(f"{sys.argv[1]}/{name}.tar", "wb") as archive:
        archive.write(header + b"rest\n".ljust(512, b"\0") + bytes(1024))
EOF
  refused "a tarball that continues a file, with no type in its mode" "$(fetchTarballOf untyped.tar)" "unsupported file type 0"
  withNovaStore checkValue "a tarball that continues a file, with a file's type in its mode" "$(fetchTarballOf typed.tar)"
  refused "a tarball that is not there" "$(fetchTarballOf absent.tar.gz)"
  refused "a directory given as a tarball" "$(fetchTarballOf plain-directory)"
  refusedWithStatus "a tarball whose tree is not its pin" "builtins.fetchTarball { url = \"file://$tarballs/two.tar.gz\"; sha256 = \"0000000000000000000000000000000000000000000000000000\"; }"
  refusedWithStatus "a file that is not its pin" "builtins.fetchurl { url = \"file://$tarballs/two.tar.gz\"; sha256 = \"0000000000000000000000000000000000000000000000000000\"; }"
fi
# From 2.34.7 the parser refuses a symlink whose target is empty, so a
# tarball holding one is refused where its tree is written to the store,
# as a read-write evaluation writes it; from 2.36.0 a read-only one reads
# the tree without writing it.  Linux's symlink call refuses an empty
# target, so tar cannot archive such a link and Python's tarfile writes it.
if upstreamAtLeast 2.34.7; then
  python3 -I - "$tarballs/emptylink.tar" <<'EOF'
import sys, tarfile
with tarfile.open(sys.argv[1], "w", format=tarfile.USTAR_FORMAT) as archive:
    for name, kind, mode in (("top", tarfile.DIRTYPE, 0o755), ("top/l", tarfile.SYMTYPE, 0o777)):
        entry = tarfile.TarInfo(name)
        entry.type = kind
        entry.mode = mode
        archive.addfile(entry)
EOF
  withNovaStore withFlags --read-write-mode refused "a tarball holding a symlink with an empty target, written to the store" "$(fetchTarballOf emptylink.tar)"
fi
echo

echo "== what a copy of a store path refers to =="
# builtins.path and filterSource of a store path a string with context names
# record the references the store holds for it, the copy's path is the one
# they make, and the copy is added in any mode, so a read-only evaluation
# reads it (addPath in primops.cc, from 2.33.0; 2.24.9 drops them).  Each
# evaluator makes the source in a read-write evaluation first: upstream in
# its store, and nova-nix in a store of its own, since it refuses to write
# into one upstream's database manages.  nova-nix reads no references from
# that database either, so in upstream's store it names a copy of a store
# path whose references only that database records without them, at
# 2.24.9's path.  It knows the references of a text it wrote from its
# session, so the flat row, which is refused before anything is written,
# can read the source from upstream's store.
if upstreamAtLeast 2.33.0; then
  # The ${ is Nix's interpolation, not the shell's.
  # shellcheck disable=SC2016
  referring='let dep = builtins.toFile "parity-copy-dep" "x"; in builtins.toFile "parity-copy-src" "refers to ${dep}"'
  referringPath=$(nix-instantiate --read-write-mode --eval -E "$referring" | tr -d '"')
  (cd "$fixture" && "$novaBin" eval --store "$fixture/nova-store" --read-write-mode --expr "$referring" >/dev/null)
  referringPin=$(nix-store --query --hash "$referringPath")
  withNovaStore check "builtins.path of a store path with references" "builtins.path { path = ($referring); }"
  withNovaStore check "filterSource of one" "builtins.filterSource (p: t: true) ($referring)"
  withNovaStore check "a pinned builtins.path of one" "builtins.path { path = ($referring); name = \"parity-copy-pinned\"; sha256 = \"$referringPin\"; }"
  withNovaStore check "a read-only evaluation reads such a copy" "builtins.readFile (builtins.path { path = ($referring); name = \"parity-copy-read\"; })"
  refusedAtPosition "a flat copy of one" "builtins.path { path = ($referring); recursive = false; }"
fi
echo

echo "== a pinned fetch the store holds already =="
# A pinned fetch whose path is valid returns it without downloading or
# writing anything (the pinned early exit of fetch in fetchTree.cc).  2.34.9
# ensures the path instead, which for a valid one returns at once without
# asking a substituter (Store::ensurePath in build/entry-points.cc at
# 2.34.9, LocalBuilder::ensurePath at 2.36.0).  nix-store --add-fixed makes
# the path valid with nothing fetched, and the URL names no file, so a
# download would fail.
pinnedFile="$fixture/parity-pinned"
printf 'pinned\n' >"$pinnedFile"
pinnedHash=$(nix-hash --type sha256 --flat "$pinnedFile")
nix-store --add-fixed sha256 "$pinnedFile" >/dev/null
check "a pinned fetchurl whose path is valid" "builtins.fetchurl { url = \"file://$fixture/absent/parity-pinned\"; sha256 = \"$pinnedHash\"; }"
# builtins.path has the same early exit (addPath in primops.cc): the path
# names no file, so only the early exit answers.
check "a pinned builtins.path whose path is valid" "builtins.path { path = $fixture/absent/parity-pinned; recursive = false; sha256 = \"$pinnedHash\"; }"
echo

echo "== what allow-import-from-derivation and trace-import-from-derivation say =="
# The settings act once the derivation is valid, so it has to be in the store
# already: a fixed-output one, whose .drv nix-instantiate writes (it runs
# read-write without --eval, main_nix_instantiate in nix-instantiate.cc) and
# whose output nix-store --add-fixed adds where outputHash says it goes, with
# nothing built.  nova-nix's store here is upstream's, where a tree that
# exists counts as valid.  Each row passes its setting through NIX_CONFIG,
# which both evaluators read.
ifdOutput="$fixture/parity-ifd-settings"
printf '"read from a derivation"' >"$ifdOutput"
ifdHash=$(nix-hash --type sha256 --flat "$ifdOutput")
ifdDrv="derivation { name = \"parity-ifd-settings\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"$ifdHash\"; }"
(cd "$fixture" && nix-instantiate -E "$ifdDrv" >/dev/null)
nix-store --add-fixed sha256 "$ifdOutput" >/dev/null
# With the derivation and its output valid, both evaluators import from it
# and build nothing.
check "an import from a derivation whose output is valid" "import ($ifdDrv)"
# The refusal comes after the validity checks and before any build, so an
# output already valid is refused too (EvalState::realiseContext in
# primops.cc).
withConfig "allow-import-from-derivation = false" refused "an import from a derivation whose output is valid, with allow-import-from-derivation off" "import ($ifdDrv)"
# trace-import-from-derivation arrives after 2.24.9 (EvalState::realiseContext
# in primops.cc), which names it an unknown setting.
if upstreamAtLeast 2.34.0; then
  withConfig "trace-import-from-derivation = true" check "an import from a derivation, warned of under trace-import-from-derivation" "import ($ifdDrv)"
fi
echo

# 2.36.0's nix adds getFlake, parseFlakeRef and flakeRefToString to every
# evaluator whatever the experimental features (configureEvalSettings in
# libflake's settings.cc), and registers the internal fetchFinalTree with
# none, so each name is interned as the evaluator starts, ahead of a
# program's.  Earlier releases register them with flakes on only.  Each row
# sets experimental-features through NIX_CONFIG, whatever the oracle's
# nix.conf turns on.
if upstreamAtLeast 2.36.0; then
  echo "== flake references =="
  noFeatures="experimental-features ="
  flakes="experimental-features = flakes"
  withConfig "$noFeatures" check "parseFlakeRef and flakeRefToString are builtins with no feature on" 'let v = [ (builtins ? parseFlakeRef) (builtins ? flakeRefToString) (builtins ? fetchTree) ]; in builtins.deepSeq v v'
  # fetchTree needs a feature of its own, which flakes implies, and its name
  # is interned before fetchFinalTree's only while it is on.  Its argument is
  # refused before anything is fetched.
  withConfig "experimental-features = fetch-tree" check "fetchTree is a builtin and a global under fetch-tree" 'let v = [ (builtins ? fetchTree) (builtins.typeOf fetchTree) ]; in builtins.deepSeq v v'
  withConfig "$flakes" check "flakes turns fetch-tree on" 'builtins ? fetchTree'
  withConfig "$noFeatures" refused "fetchTree is no global with no feature on" 'fetchTree { }'
  withConfig "$flakes" refusedAtPosition "fetchTree's name precedes fetchFinalTree's" '({ }: null) { fetchFinalTree = 1; fetchTree = 2; }' "from call site"
  withConfig "$flakes" refused "fetchTree needs a type" 'builtins.fetchTree { url = "https://example.org/r.git"; }'
  withConfig "$flakes" refused "fetchTree takes no name" 'builtins.fetchTree { type = "git"; url = "https://example.org/r.git"; name = "r"; }'
  withConfig "$flakes" refused "fetchTree takes no negative number" 'builtins.fetchTree { type = "git"; url = "https://example.org/r.git"; revCount = -1; }'
  withConfig "$flakes" refused "fetchTree takes no list" 'builtins.fetchTree { type = "git"; url = "https://example.org/r.git"; rev = [ ]; }'
  withConfig "$flakes" refused "fetchTree takes no relative path" 'builtins.fetchTree { type = "path"; path = "a"; }'
  withConfig "$flakes" refused "fetchTree takes no final input" 'builtins.fetchTree { type = "path"; path = "/a"; __final = true; }'
  withConfig "experimental-features = fetch-tree" refused "fetchTree of a string needs flakes" 'builtins.fetchTree "path:/a"'
  withConfig "experimental-features = fetch-tree" refused "fetchTree of a path input needs flakes" 'builtins.fetchTree { type = "path"; path = "/a"; }'
  withConfig "$flakes${newline}pure-eval = true" refused "fetchTree in pure mode of an input that names no tree for good" 'builtins.fetchTree "git+https://example.org/r.git"'
  # A forge's revision alone names its tree unless the setting says otherwise.
  # The restriction stops the first of the two where it would be fetched.
  forgeRevision='builtins.fetchTree "github:NixOS/nixpkgs/2aae6c35c94fcfb415dbe95f408b9ce91ee846ed"'
  withConfig "$flakes${newline}pure-eval = true${newline}restrict-eval = true" refused "fetchTree in pure mode of a forge's revision is fetched, but for the restriction" "$forgeRevision"
  withConfig "$flakes${newline}pure-eval = true${newline}restrict-eval = true${newline}trust-tarballs-from-git-forges = false" refused "fetchTree in pure mode of a forge's revision is refused where the forge is not trusted" "$forgeRevision"
  withConfig "$flakes${newline}restrict-eval = true" refused "fetchTree in restricted mode of a URL that is not allowed" 'builtins.fetchTree { type = "git"; url = "https://example.org/r.git"; }'
  withConfig "$noFeatures" refusedAtPosition "getFlake's name is interned as the evaluator starts" '({ }: null) { zzz = 1; getFlake = 2; }' "from call site"
  withConfig "$noFeatures" refusedAtPosition "fetchFinalTree's name is interned as the evaluator starts" '({ }: null) { zzz = 1; fetchFinalTree = 2; }' "from call site"
  withConfig "$noFeatures" refusedAtPosition "fetchFinalTree's name precedes fetchurl's" '({ }: null) { fetchurl = 1; fetchFinalTree = 2; }' "from call site"
  withConfig "$noFeatures" refusedAtPosition "the flake primops' names follow fromTOML's" '({ }: null) { getFlake = 1; fromTOML = 2; }' "from call site"
  withConfig "$noFeatures" refusedAtPosition "parseFlakeRef's name precedes flakeRefToString's" '({ }: null) { flakeRefToString = 1; parseFlakeRef = 2; }' "from call site"
  withConfig "$noFeatures" refused "a GitHub reference needs flakes" 'builtins.parseFlakeRef "github:NixOS/nixpkgs"'
  withConfig "$noFeatures" refused "a flake ID needs flakes" 'builtins.parseFlakeRef "nixpkgs"'
  withConfig "$noFeatures" refused "a path reference needs flakes" 'builtins.parseFlakeRef "/tmp/flake"'
  withConfig "$noFeatures" refused "GitHub attributes need flakes" 'builtins.flakeRefToString { type = "github"; owner = "NixOS"; repo = "nixpkgs"; }'
  withConfig "$noFeatures" check "a Git reference needs no feature" 'let v = builtins.parseFlakeRef "git+https://example.org/repo?ref=main"; in builtins.deepSeq v v'
  withConfig "$noFeatures" check "a tarball reference needs no feature" 'builtins.flakeRefToString (builtins.parseFlakeRef "https://example.org/nixexprs.tar.xz")'
  rev=2aae6c35c94fcfb415dbe95f408b9ce91ee846ed
  narHash='sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU='
  for ref in \
    "nixpkgs" \
    "nixpkgs/nixos-24.05" \
    "nixpkgs/nixos-24.05/$rev" \
    "nixpkgs/branch///$rev///" \
    "flake:nixpkgs" \
    "flake:/nixpkgs///branch////" \
    "flake:nixpkgs/$rev" \
    "github:NixOS/nixpkgs" \
    "github:NixOS/nixpkgs/nixos-unstable" \
    "github:NixOS/nixpkgs/$rev" \
    "github:NixOS/nixpkgs?ref=nixos-unstable&dir=lib" \
    "github:NixOS/nixpkgs?rev=$rev&narHash=$narHash" \
    "github:nixos/nix//master///something/" \
    "github://////owner%42/////repo%41///branch%43////" \
    "gitlab:/owner%252Fsubgroup/////repo%41///branch%43////" \
    "gitlab:veloren/veloren?host=gitlab.example.org" \
    "sourcehut:~misterio/nix-colors" \
    "git+https://example.org/repo?ref=main&rev=$rev" \
    "git+ssh://git@github.com/NixOS/nix?ref=master&shallow=1" \
    "git+file:///tmp/repo?dir=sub&submodules=1&keep=me" \
    "git://example.org/repo?ref=branch" \
    "hg+https://example.org/repo?ref=default&rev=$rev" \
    "https://example.org/nixexprs.tar.xz" \
    "https://example.org/nixexprs.tar.xz?narHash=$narHash&lastModified=123&name=x" \
    "tarball+https://example.org/archive" \
    "file+https://example.org/notes.txt" \
    "http://localhost:8181/test/+3d.tar.gz" \
    "path:/tmp/flake?lastModified=123&rev=$rev" \
    "path:./relative" \
    "/tmp/flake/sub?revCount=123" \
    "/tmp/foo bar/baz?dir=bla space" \
    "/tmp/flake/"; do
    withConfig "$flakes" check "parseFlakeRef $ref" "let v = builtins.parseFlakeRef \"$ref\"; in builtins.deepSeq v v"
    withConfig "$flakes" check "flakeRefToString of parseFlakeRef $ref" "builtins.flakeRefToString (builtins.parseFlakeRef \"$ref\")"
  done
  withConfig "$flakes" check "a query parameter with no value is dropped with a warning" 'let v = builtins.parseFlakeRef "github:NixOS/nixpkgs?x&ref=main"; in builtins.deepSeq v v'
  withConfig "$flakes" check "flakeRefToString of GitHub attributes" 'builtins.flakeRefToString { type = "github"; owner = "NixOS"; repo = "nixpkgs"; ref = "23.05"; dir = "lib"; }'
  withConfig "$flakes" check "flakeRefToString of a Git path" 'builtins.flakeRefToString { type = "git"; url = "/tmp/repo"; ref = "main"; }'
  withConfig "$flakes" check "flakeRefToString of an empty NAR hash" 'builtins.flakeRefToString { type = "tarball"; url = "https://example.org/x.tar.gz"; narHash = ""; }'
  withConfig "$flakes" check "flakeRefToString of a path's attributes as they are" 'builtins.flakeRefToString { type = "path"; path = "/tmp/a"; narHash = ""; revCount = 3; }'
  withConfig "$flakes" check "flakeRefToString of an upper-case revision" "builtins.flakeRefToString { type = \"indirect\"; id = \"nixpkgs\"; rev = \"2AAE6C35C94FCFB415DBE95F408B9CE91EE846ED\"; }"
  withConfig "$flakes" refused "a GitHub reference with no repo" 'builtins.parseFlakeRef "github:NixOS"'
  withConfig "$flakes" refused "a GitHub reference with an unknown parameter" 'builtins.parseFlakeRef "github:a/b?xyzzy=1"'
  withConfig "$flakes" refused "a GitHub reference with two refs" 'builtins.parseFlakeRef "github:a/b/c?ref=d"'
  withConfig "$flakes" refused "a GitHub reference with a ref and a revision" "builtins.parseFlakeRef \"github:a/b?ref=x&rev=$rev\""
  withConfig "$flakes" refused "a relative path" 'builtins.parseFlakeRef "./relative"'
  withConfig "$flakes" refused "a fragment" 'builtins.parseFlakeRef "nixpkgs#hello"'
  withConfig "$flakes" refused "a scheme no input has" 'builtins.parseFlakeRef "foo:bar"'
  withConfig "$flakes" refused "file+git for git+file" 'builtins.parseFlakeRef "file+git:///tmp/repo"'
  withConfig "$flakes" refused "a path parameter no path input has" 'builtins.parseFlakeRef "path:/a?foo=1"'
  withConfig "$flakes" refused "a path count that is not a number" 'builtins.parseFlakeRef "path:/a?revCount=x"'
  withConfig "$flakes" refused "a flake ID with too many segments" 'builtins.parseFlakeRef "flake:nixpkgs/a/b/c"'
  withConfig "$flakes" refused "an ID that is not a flake ID" 'builtins.parseFlakeRef "flake:1abc"'
  # An SCP-style Git URL's IPv6 host is printed as Boost.URL prints an
  # address: the longest run of zero groups elided, one group long too,
  # and an address that maps an IPv4 one with its last two groups dotted.
  # 2.34.9 refuses a bracketed host with no user before it.
  for host in '1:0:2:3:4:5:6:7' '1:2:3:4:5:6:7:0' '1:0:2:0:3:0:4:0' 'A:B:C:D:E:F:0:1' '::ffff:102:304' '0:0:0:0:0:ffff:0:0'; do
    withConfig "$flakes" check "the SCP-style host [$host] is printed as Boost.URL prints it" "builtins.flakeRefToString { type = \"git\"; url = \"[$host]:/p\"; }"
  done
  # The other side: a run of two zero groups is elided over one of one, and
  # an address that only ends as a mapped one does, or has no ffff group,
  # keeps its last two groups in hex, as eliding runs of two or more and
  # never dotting gives too.
  for host in '1:0:2:0:0:3:4:5' '1::ffff:1.2.3.4' '::1.2.3.4'; do
    withConfig "$flakes" check "the SCP-style host [$host], on the other side of a rule, is printed as Boost.URL prints it" "builtins.flakeRefToString { type = \"git\"; url = \"[$host]:/p\"; }"
  done
  withConfig "$flakes" refused "an attribute the scheme does not allow" 'builtins.flakeRefToString { type = "github"; owner = "a"; repo = "b"; foo = "c"; }'
  withConfig "$flakes" refused "attributes with no type" 'builtins.flakeRefToString { owner = "a"; }'
  withConfig "$flakes" refused "a type no scheme has" 'builtins.flakeRefToString { type = "unknown"; x = 1; }'
  withConfig "$flakes" refused "a revision that is not a string" 'builtins.flakeRefToString { type = "github"; owner = "a"; repo = "b"; rev = 1; }'
  withConfig "$flakes" refused "a negative attribute" 'builtins.flakeRefToString { type = "path"; path = "/a"; revCount = -1; }'
  withConfig "$flakes" refused "an attribute that is a list" 'builtins.flakeRefToString { type = "path"; path = [ ]; }'
  echo
fi

# A flake reference's URL is read by Boost.URL's grammar at 2.34.9 as at
# 2.36.0, with the flakes feature on: it is written back from its parts, a
# query's brackets and a fragment's # encoded and an IPv6 zone under its
# %25, and a reference's own fragment is split off first and decoded,
# refused with Boost.URL's reason for a percent sign without two hex
# digits.
if upstreamAtLeast 2.34.0; then
  echo "== what a flake reference's URL is read as =="
  flakes="experimental-features = flakes"
  withConfig "$flakes" check "a URL's query brackets and IPv6 zone are written back encoded" 'builtins.flakeRefToString (builtins.parseFlakeRef "tarball+http://[fe80::1%25en0]/a?b[c]=[d]")'
  withConfig "$flakes" check "a URL attribute's fragment keeps its second #, encoded" 'builtins.flakeRefToString { type = "tarball"; url = "http://h/a#b#c"; }'
  withConfig "$flakes" refused "a reference's fragment holds every later #" 'builtins.parseFlakeRef "tarball+http://h/a#b#c"'
  withConfig "$flakes" refused "a fragment's percent sign with one hex digit" 'builtins.parseFlakeRef "tarball+http://h/a#f%4"'
  withConfig "$flakes" refused "a fragment's percent sign with no hex digits" 'builtins.parseFlakeRef "tarball+http://h/a#f%zz"'
  withConfig "$flakes" refused "a URL attribute no rule reads" 'builtins.flakeRefToString { type = "tarball"; url = "http://[::1"; }'
  # The other side: a query and an authority the grammar reads the front
  # of, which a check of the whole string against RFC 3986 refuses in the
  # same words.
  withConfig "$flakes" refused "a query the grammar reads the front of, on the other side of a rule" 'builtins.parseFlakeRef "tarball+http://h/a?b%zz"'
  withConfig "$flakes" refused "a URL attribute a rule reads the front of, on the other side of a rule" 'builtins.flakeRefToString { type = "tarball"; url = "http://[::1]x/"; }'
  echo
fi

echo "== what a search path entry resolves to =="
# An entry's path is resolved before anything below it is looked for
# (resolveLookupPathPath in eval.cc): a relative one against the working
# directory, and one that names nothing is passed over with a warning.
# Restricted evaluation resolves every root as it starts, as upstream's
# constructor resolves each as it allows it.
check "a relative entry is read against the working directory" 'builtins.findFile [ { prefix = "s"; path = "sub"; } ] "s/data.txt"'
check "an entry that is not there is passed over with a warning" "builtins.readFile (builtins.findFile [ { path = \"$fixture/absent-entry\"; } { prefix = \"sub\"; path = \"$fixture/sub\"; } ] \"sub/data.txt\")"
check "a relative entry that is not there is warned of as it is written" 'builtins.readFile (builtins.findFile [ { path = "absent-entry"; } { prefix = "sub"; path = "sub"; } ] "sub/data.txt")'
NIX_PATH="$fixture/absent-root" withConfig "restrict-eval = true" check "restricted evaluation warns of a root that is not there as it starts" '1'
# The answer is kept, so an evaluation looks for an entry, and warns of
# it, once, as 2.24.14, 2.34.9, 2.35.6 and 2.36.0 do; 2.24.9 keeps no
# answer for an entry that is not there and warns at each lookup.
if upstreamAtLeast 2.24.14; then
  check "an absent entry is passed over with one warning for two lookups" "let sp = [ { path = \"$fixture/absent-entry\"; } { prefix = \"sub\"; path = \"$fixture/sub\"; } ]; in builtins.readFile (builtins.findFile sp \"sub/data.txt\") + builtins.readFile (builtins.findFile sp \"sub/data.txt\")"
  NIX_PATH="$fixture/absent-root:sub=$fixture/sub" withConfig "restrict-eval = true" check "a root warned of as restricted evaluation starts is not warned of again by a lookup" 'builtins.readFile <sub/data.txt>'
fi
# An entry restricted evaluation does not allow is refused, there or not,
# as 2.34.9, 2.35.6 and 2.36.0 refuse it; 2.24.9 and 2.24.14 check no
# access there and pass it over.
if upstreamAtLeast 2.34.9; then
  withConfig "restrict-eval = true" refused "under restrict-eval a relative entry is checked against the working directory" 'builtins.findFile [ { path = "absent-entry"; } ] "x"'
fi
# What a lookup finds below an entry is the rest of the name read from its
# root and every symlink followed, refused under restrict-eval when that
# leads out of the allowed paths, there or not, as 2.34.9, 2.35.6 and
# 2.36.0 find it; 2.24.14 lets a .. climb out, keeps the links and checks
# no access.
mkdir -p "$fixture/lookup-root"
ln -s ../sub "$fixture/lookup-root/esc"
if upstreamAtLeast 2.34.9; then
  check "a .. in the name stays below the entry's root" "builtins.readFile (builtins.findFile [ { prefix = \"s\"; path = \"$fixture/sub\"; } ] \"s/../data.txt\")"
  check "what a lookup finds below an entry has its symlinks followed" "builtins.findFile [ { prefix = \"s\"; path = \"$fixture\"; } ] \"s/link-to-dir/data.txt\""
  check "an entry that is a symlink finds what it leads to" "builtins.findFile [ { prefix = \"s\"; path = \"$fixture/link-to-dir\"; } ] \"s/data.txt\""
  NIX_PATH="s=$fixture/lookup-root" withConfig "restrict-eval = true" refused "under restrict-eval a lookup leading out of the roots is refused where it leads" '<s/esc/data.txt>'
  NIX_PATH="s=$fixture/lookup-root" withConfig "restrict-eval = true" refused "under restrict-eval a lookup leading out of the roots is refused though nothing is there" '<s/esc/absent.txt>'
fi
# A flake: entry goes to upstream's lookup path hook in place of a path,
# which needs the flakes feature and then finds a flake ID in a flake
# registry; with no global registry and none of the user's or the
# system's, none holds the ID.  The reference is read as parseFlakeRef
# reads one, whose refusal of a malformed one 2.34.9 words otherwise.
flakeEntry="builtins.findFile [ { path = \"flake:nova-probe-nonexistent\"; } { prefix = \"sub\"; path = \"sub\"; } ] \"sub/data.txt\""
withConfig "experimental-features = nix-command" refused "a flake: entry needs the flakes feature" "$flakeEntry"
withConfig "experimental-features = nix-command flakes${newline}flake-registry =" refused "a flake: entry naming a flake ID no registry holds is refused" "$flakeEntry"
check "a flake: entry no lookup reaches is not read" 'builtins.findFile [ { prefix = "zz"; path = "flake:nova-probe-nonexistent"; } { prefix = "sub"; path = "sub"; } ] "sub/data.txt"'
if upstreamAtLeast 2.36.0; then
  withConfig "experimental-features = nix-command flakes${newline}flake-registry =" refused "a flake: entry is read as a flake reference" 'builtins.findFile [ { path = "flake:github:"; } ] "x"'
fi
# A flake ID the user's registry, beside the user's nix.conf, maps to a
# path is that tree copied to the store as source.
mkdir -p "$fixture/xdg/nix"
printf '{"version": 2, "flakes": [{"from": {"type": "indirect", "id": "parity"}, "to": {"type": "path", "path": "%s"}}]}\n' "$fixture/sub" >"$fixture/xdg/nix/registry.json"
XDG_CONFIG_HOME="$fixture/xdg" withConfig "experimental-features = nix-command flakes${newline}flake-registry =" withNovaStore checkValue "a flake ID the user's registry maps to a path is that tree in the store" 'builtins.findFile [ { prefix = "p"; path = "flake:parity"; } ] "p/data.txt"'
# A URL entry is downloaded and unpacked into the store, and one whose
# download fails is passed over; what upstream prints of the download on
# stderr is its own, so the value alone is compared.
NIX_PATH="t=file://$fixture/parity.tar.gz" withNovaStore checkValue "a URL entry is downloaded and unpacked" '<t>'
NIX_PATH="t=file://$fixture/absent.tar.gz" withNovaStore checkValue "a URL entry whose download fails is passed over" '(builtins.tryEval <t>).success'
# A path flake is fetched as upstream's path input fetches it: a relative
# one is refused.  From 2.36.0 one that is not there is refused before
# anything is read, one below a symlink loop as the open of the directory
# above it, and one that is a symlink is archived as the link, so
# what is found through an absolute one is its target on the host and a
# relative one leads nowhere from the store; 2.24.14 words the first
# otherwise and copies the target's tree.  A file: URL in a flake: entry
# names a file, downloaded into the store.
flakesOn="experimental-features = nix-command flakes${newline}flake-registry ="
withConfig "$flakesOn" refused "a relative path flake is refused" 'builtins.findFile [ { prefix = "p"; path = "flake:path:user"; } ] "p"'
if upstreamAtLeast 2.36.0; then
  withConfig "$flakesOn" refused "a path flake that is not there is refused" "builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$fixture/absent-flake\"; } ] \"p\""
  ln -s flake-loop "$fixture/flake-loop"
  withConfig "$flakesOn" refused "a path flake below a symlink loop is refused as the open above it" "builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$fixture/flake-loop/x\"; } ] \"p\""
  rm "$fixture/flake-loop"
  ln -s "$fixture/sub" "$fixture/absolute-link-to-sub"
  withConfig "$flakesOn" withNovaStore checkValue "a path flake that is a symlink is archived as the link" "toString (builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$fixture/absolute-link-to-sub\"; } ] \"p\")"
  withConfig "$flakesOn" refused "a path flake that is a relative symlink leads nowhere from the store" "builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$fixture/link-to-dir\"; } ] \"p\""
  # A root in the store directory names a store path, and one that cannot
  # fails the start; 2.24.14 words the refusal otherwise.
  NIX_PATH="r=/nix/store/short" withConfig "restrict-eval = true" refused "under restrict-eval a root in the store directory that names no store path fails the start" '1'
fi
withConfig "$flakesOn" withNovaStore checkValue "a flake: entry's file URL names a file" "builtins.readFile (builtins.findFile [ { prefix = \"p\"; path = \"flake:file://$fixture/data.txt\"; } ] \"p\")"
# A Git flake is fetched as fetchGit fetches its input, and a GitHub one as
# the archive GitHub makes of the commit, so its path is that of the
# archive's tree.  Its repository holds a few small files.  Newer upstream
# releases do not hold the tree a lookup fetches to its NAR hash, as
# nova-nix does.
withConfig "$flakesOn" withNovaStore checkValue "a Git flake is fetched at the revision it names" "toString (builtins.findFile [ { prefix = \"p\"; path = \"flake:git+file://$fixture/repo?rev=$fetchedRev\"; } ] \"p\")"
withConfig "$flakesOn" withNovaStore checkValue "a GitHub flake is fetched as the archive of its commit" 'toString (builtins.findFile [ { prefix = "p"; path = "flake:github:NixOS/flake-registry/0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94"; } ] "p")'
upstreamAtLeast 2.34.9 || withConfig "$flakesOn" refused "a GitHub flake of another NAR hash is refused" 'builtins.findFile [ { prefix = "p"; path = "flake:github:NixOS/flake-registry/0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94?narHash=sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA%3D"; } ] "p"'
# Each evaluator asks GitHub for the archive with the token of the repository,
# here one GitHub does not take, and without one where the only token is
# another owner's.  Their caches are new ones, so neither has the archive
# already.
tokenFlake='toString (builtins.findFile [ { prefix = "p"; path = "flake:github:NixOS/flake-registry/0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94"; } ] "p")'
XDG_CACHE_HOME="$fixture/token-cache" withConfig "$flakesOn${newline}access-tokens = github.com=no-token" withNovaStore refusedByBoth "a GitHub flake is refused with a token GitHub does not take" "$tokenFlake"
XDG_CACHE_HOME="$fixture/token-cache" withConfig "$flakesOn${newline}access-tokens = github.com/other=no-token" withNovaStore checkValue "a GitHub flake is fetched without the token of another owner" "$tokenFlake"
# A path flake's path is made canonical lexically before anything is read
# (getAbsPath), so a .. is not read through a link before it, a trailing
# separator is dropped, and a directory that is not there may be passed
# on the way; from 2.36.0 a link reached with a trailing separator is
# archived as the link, and a path that is not there is named lexically.
lexical="$fixture/lexical"
mkdir -p "$lexical/deep/sib" "$lexical/far/inner" "$lexical/far/sib" "$lexical/a"
printf 'lexical\n' >"$lexical/deep/sib/which.txt"
printf 'physical\n' >"$lexical/far/sib/which.txt"
printf 'A\n' >"$lexical/a/who.txt"
ln -s "$lexical/far/inner" "$lexical/deep/l"
ln -s "$fixture/sub" "$lexical/link-to-sub"
lexicalRead() {
  printf 'builtins.readFile (builtins.findFile [ { prefix = "p"; path = "flake:%s"; } ] "p%s")' "$1" "$2"
}
withConfig "$flakesOn" withNovaStore checkValue "a path flake's .. after a link is taken lexically" "$(lexicalRead "path:$lexical/deep/l/../sib" /which.txt)"
withConfig "$flakesOn" withNovaStore checkValue "a bare path flake's .. after a link is taken lexically" "$(lexicalRead "$lexical/deep/l/../sib" /which.txt)"
# 2.24.14 refuses, under restrict-eval, a read below a store path a
# lookup found.
if upstreamAtLeast 2.34.9; then
  withConfig "$flakesOn${newline}restrict-eval = true" withNovaStore checkValue "under restrict-eval a path flake's .. after a link is taken lexically" "$(lexicalRead "path:$lexical/deep/l/../sib" /which.txt)"
fi
withConfig "$flakesOn" withNovaStore checkValue "a path flake's trailing separator is dropped" "$(lexicalRead "path:$lexical/a/who.txt/" "")"
withConfig "$flakesOn" withNovaStore checkValue "a path flake's .. past a directory that is not there is taken lexically" "$(lexicalRead "path:$lexical/nonexistent/../a" /who.txt)"
if upstreamAtLeast 2.36.0; then
  withConfig "$flakesOn" withNovaStore checkValue "a path flake reaching a link with a trailing separator archives the link" "toString (builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$lexical/link-to-sub/\"; } ] \"p\")"
  withConfig "$flakesOn" refused "a path flake that is not there is named by its lexical path" "builtins.findFile [ { prefix = \"p\"; path = \"flake:path:$lexical/deep/../nothere/\"; } ] \"p\""
fi
# A registry is read as Registry::read reads it through nlohmann's JSON,
# what it refuses warned of and the entries before the refusal kept.  The
# user's registry maps the ID each row looks up, and the global one is the
# case, so each row finds the ID and shows the warning.
mkdir -p "$fixture/registries"
registryRow() {
  printf '%s\n' "$2" >"$fixture/registries/$1.json"
  XDG_CONFIG_HOME="$fixture/xdg" withConfig "experimental-features = nix-command flakes${newline}flake-registry = $fixture/registries/$1.json" withNovaStore check "$3" 'builtins.readFile (builtins.findFile [ { prefix = "p"; path = "flake:parity"; } ] "p/data.txt")'
}
registryEntry='{"from": {"type": "indirect", "id": "x"}, "to": {"type": "path", "path": "/x"}}'
registryRow top-array '[]' "a registry that is no object is warned of in nlohmann's words"
registryRow version-string '{"version": "2"}' "a registry whose version is no number is warned of in nlohmann's words"
registryRow version-bool '{"version": true}' "a registry whose version is a Boolean has it as a number"
registryRow flakes-string '{"version": 2, "flakes": "s"}' "a registry whose flakes is a string reads it as one entry"
registryRow version-wrapped '{"version": 4294967298}' "a registry's version is converted to a C int, wrapping"
registryRow version-wrapped-negative '{"version": -4294967294}' "a registry's negative version is converted to a C int, wrapping"
registryRow version-past-int '{"version": 2147483650}' "a registry's version past an int's range wraps negative"
registryRow entry-null "{\"version\": 2, \"flakes\": [$registryEntry, null]}" "a registry entry that is null is refused, the entries before it kept"
registryRow exact-string "{\"version\": 2, \"flakes\": [{\"from\": {\"type\": \"indirect\", \"id\": \"x\"}, \"to\": {\"type\": \"path\", \"path\": \"/x\"}, \"exact\": \"yes\"}]}" "a registry entry whose exact is no Boolean is warned of in nlohmann's words"
registryRow to-first '{"version": 2, "flakes": [{"to": {"x": null}, "from": {"nope": 1}}]}' "a registry entry's to is read before its from"
registryRow from-input-first '{"version": 2, "flakes": [{"to": {"type": 5}, "from": {"nope": 1}}]}' "a registry entry's from input is made before its to input"
# What a lookup through a registry refuses: a dir that is no string, a
# path flake's narHash that is no hash, and a ref or rev the input it maps
# to cannot take.  A forge input takes either and drops the other, as the
# cycle it then comes back to shows.
rev=0123456789abcdef0123456789abcdef01234567
lookupRow() {
  printf '{"version": 2, "flakes": [%s]}\n' "$2" >"$fixture/registries/$1.json"
  withConfig "experimental-features = nix-command flakes${newline}flake-registry = $fixture/registries/$1.json" refused "$4" "builtins.findFile [ { prefix = \"p\"; path = \"flake:$3\"; } ] \"p\""
}
mapsFoo() {
  printf '{"from": {"type": "indirect", "id": "foo"}, "to": %s}' "$1"
}
subWith() {
  printf '{"type": "path", "path": "%s", %s}' "$fixture/sub" "$1"
}
toDirNumber=$(subWith '"dir": 5')
toNarHashNumber=$(subWith '"narHash": 1')
toNarHashText=$(subWith '"narHash": "1"')
toRepo=$(printf '{"type": "git", "url": "file://%s"}' "$fixture/repo")
toTarball=$(printf '{"type": "tarball", "url": "file://%s"}' "$fixture/parity.tar.gz")
lookupRow dir-number "$(mapsFoo "$toDirNumber")" foo "a registry's dir that is no string is refused"
lookupRow narhash-number "$(mapsFoo "$toNarHashNumber")" foo "a path flake's narHash that is no string is refused"
lookupRow narhash-sri "$(mapsFoo "$toNarHashText")" foo "a path flake's narHash that is no hash is refused"
lookupRow git-rev "$(mapsFoo "$toRepo")" "foo/$rev" "a Git flake given a rev and no ref is refused"
lookupRow github-both "$(mapsFoo '{"type": "github", "owner": "o", "repo": "r"}')" "foo/main/$rev" "a GitHub flake given a ref and a rev is refused"
lookupRow tarball-ref "$(mapsFoo "$toTarball")" foo/main "a tarball flake given a ref is refused"
githubBack='{"from": {"type": "github", "owner": "o", "repo": "r"}, "to": {"type": "github", "owner": "o", "repo": "r"}}'
lookupRow github-drops-ref "$(mapsFoo '{"type": "github", "owner": "o", "repo": "r", "ref": "x"}'), $githubBack" "foo/$rev" "a GitHub flake given a rev drops its ref"
# A registry URL with no scheme is refused as the file transfer refuses
# one, before any download (VerbatimURL::scheme in url.hh); 2.24.14 hands
# it to curl.
if upstreamAtLeast 2.34.0; then
  withConfig "experimental-features = nix-command flakes${newline}flake-registry = nonexistent-parity/r.json" refused "a registry URL with no scheme is refused before any download" 'builtins.findFile [ { prefix = "p"; path = "flake:parity"; } ] "p"'
fi
# flake-registry is a setting the flakes feature gates: set while the
# feature is off it is ignored, with a warning.
withConfig "experimental-features = nix-command${newline}flake-registry = /nova-parity-registry.json" check "flake-registry set while flakes is off is ignored with a warning" '1'
# Each warning comes as the setting that gives it is applied, a source's
# experimental features first.
withConfig "experimental-features = bogus${newline}flake-registry = /nova-parity-registry.json" check "an unknown feature is warned of before a setting it leaves ignored" '1'
# From 2.36.0 a registry that is no regular file, a device included, is
# warned of as such, and one in a symlink loop fails the lookup; 2.24.14
# parses a device and warns of a loop.
if upstreamAtLeast 2.36.0; then
  XDG_CONFIG_HOME="$fixture/xdg" withConfig "experimental-features = nix-command flakes${newline}flake-registry = /dev/null" withNovaStore check "a registry that is a device is warned of as no regular file" 'builtins.readFile (builtins.findFile [ { prefix = "p"; path = "flake:parity"; } ] "p/data.txt")'
  ln -s "$fixture/registries/loop2" "$fixture/registries/loop1"
  ln -s "$fixture/registries/loop1" "$fixture/registries/loop2"
  withConfig "experimental-features = nix-command flakes${newline}flake-registry = $fixture/registries/loop1" refused "a registry in a symlink loop fails the lookup" 'builtins.findFile [ { prefix = "p"; path = "flake:nope"; } ] "p"'
fi
echo

echo "== where the lookup path comes from =="
# builtins.nixPath, and lookups, under the flags and the environment of each
# row, which both evaluators are given as they are.  Nothing adds the bundled
# files' entry here, so the path is what its sources give: the -I entries,
# then the nix-path setting (nix.conf and NIX_CONFIG's, replaced by a
# NIX_PATH that is set, then --nix-path and --extra-nix-path in the order
# given), then the default entries that exist, which restrict-eval leaves
# out.  Each row names a home of its own, so the runner's channels are no
# entry; the state directory is the machine's, and both evaluators look for
# root's channels in it alike.  A NIX_PATH of the runner's is dropped: it
# would replace the nix.conf rows' setting on both sides and let them pass
# with no setting read, and a row that wants one gives it.
unset NIX_PATH
checkPath() {
  label=$1
  expr=$2
  shift 2
  upstream=$(cd "$fixture" && nix-instantiate --eval --strict "$@" -E "$expr" 2>&1)
  upstreamStatus=$?
  nova=$(cd "$fixture" && "$novaBin" eval --strict "$@" --expr "$expr" 2>&1)
  novaStatus=$?
  verdict
}

# A call with the home, shell and configuration directories of the one given.
withHome() {
  local HOME=$1 ZDOTDIR=$1 XDG_CONFIG_HOME=$1/.config
  export HOME ZDOTDIR XDG_CONFIG_HOME
  shift
  "$@"
}

emptyHome=$fixture/empty-home
channelsHome=$fixture/channels-home
mkdir -p "$emptyHome" "$channelsHome/.nix-defexpr/channels/parity-chan"
printf 'channel\n' >"$channelsHome/.nix-defexpr/channels/parity-chan/data.txt"
paths='builtins.nixPath'

NIX_PATH="n=$fixture/sub" withHome "$emptyHome" checkPath "-I entries come before NIX_PATH's" "$paths" -I "i=$fixture/sub" -I "$fixture"
withHome "$emptyHome" checkPath "-I takes its value attached before a character that is no letter" "$paths" "-I$fixture/sub"
withConfig "nix-path = c=$fixture/sub d=$fixture" withHome "$emptyHome" checkPath "nix.conf's nix-path gives the entries, cut at whitespace" "$paths"
withConfig "nix-path = c=$fixture/sub${newline}extra-nix-path = d=$fixture" withHome "$emptyHome" checkPath "nix.conf's extra-nix-path adds to its nix-path" "$paths"
NIX_PATH="n=$fixture/sub" withConfig "nix-path = c=$fixture${newline}extra-nix-path = d=$fixture" withHome "$emptyHome" checkPath "a NIX_PATH replaces nix.conf's nix-path and extra-nix-path" "$paths"
NIX_PATH="" withConfig "nix-path = c=$fixture" withHome "$emptyHome" checkPath "an empty NIX_PATH replaces nix.conf's nix-path with no entry" "$paths"
NIX_PATH=" " withHome "$emptyHome" checkPath "a NIX_PATH of whitespace gives no entry" "$paths"
NIX_PATH="n=$fixture/sub $fixture" withHome "$emptyHome" checkPath "a NIX_PATH entry is cut at whitespace inside it" "$paths"
NIX_PATH="n=$fixture/sub" withHome "$emptyHome" checkPath "--nix-path replaces NIX_PATH's entries, and is cut at whitespace" "$paths" --nix-path "a=$fixture/sub b=$fixture"
# Upstream keeps a colon in a NIX_PATH entry only after a pseudo-URL's
# scheme or flake:, so on Linux an entry spelled like a drive's path is cut
# at its colon.
NIX_PATH="C:/x:n=$fixture/sub" withHome "$emptyHome" checkPath "a NIX_PATH entry spelled like a drive's path is cut at its colon" "$paths"
NIX_PATH="n=$fixture/sub" withHome "$emptyHome" checkPath "--extra-nix-path adds to NIX_PATH's entries" "$paths" --extra-nix-path "e=$fixture"
NIX_PATH="n=$fixture/sub" withHome "$emptyHome" checkPath "--nix-path and --extra-nix-path apply in the order given" "$paths" --extra-nix-path "x=$fixture" --nix-path "y=$fixture/sub" --extra-nix-path "z=$fixture"
withConfig "nix-path = c=$fixture/sub" withHome "$emptyHome" checkPath "--extra-nix-path adds to nix.conf's nix-path" "$paths" --extra-nix-path "e=$fixture"
NIX_PATH="n=$fixture/sub" withConfig "nix-path = c=$fixture" withHome "$emptyHome" checkPath "under --pure-eval no source gives an entry" "$paths" --pure-eval -I "i=$fixture" --nix-path "a=$fixture"

NIX_PATH="n=$fixture/sub" withHome "$channelsHome" checkPath "an existing channels directory ends the path, after -I and NIX_PATH's entries" "$paths" -I "i=$fixture"
NIX_PATH="n=$fixture/sub" withHome "$channelsHome" checkPath "--nix-path of nothing leaves the default entries" "$paths" --nix-path ""
NIX_PATH="n=$fixture/sub" withHome "$channelsHome" checkPath "restrict-eval leaves the default entries out" "$paths" --restrict-eval
withConfig "restrict-eval = true" withHome "$channelsHome" checkPath "restrict-eval in nix.conf leaves them out too" "$paths"
withHome "$channelsHome" checkPath "pure-eval leaves no entry at all" "$paths" --pure-eval
withHome "$channelsHome" checkPath "a name is found in a default entry" 'builtins.readFile <parity-chan/data.txt>'
withHome "$channelsHome" checkPath "an -I entry is looked in before a default entry" 'builtins.readFile <parity-chan/data.txt>' -I "parity-chan=$fixture/sub"
# A link that leads nowhere is an entry to older releases, which ask as lstat
# does, and none to newer ones, which ask as stat does; the row is for the
# newer.
if upstreamAtLeast 2.34.9; then
  danglingHome=$fixture/dangling-home
  mkdir -p "$danglingHome/.nix-defexpr"
  ln -s "$fixture/nowhere" "$danglingHome/.nix-defexpr/channels"
  withHome "$danglingHome" checkPath "a channels directory that is a link leading nowhere is no entry" "$paths"
fi
echo

echo "== what a lookup finds after every search path entry =="
# Upstream's <nix/*> expressions, its built-in corepkgs, are no search path
# entry: after every entry findFile gives a name below nix/ their file,
# without looking for it, the rest of the name read from their root, and
# nothing else is found (EvalState::findFile in eval.cc).  nova-nix's are
# the files under its data directory's nix directory, the checkout's here,
# and a path among upstream's prints as <nix/...>, so a row compares what
# is read through one.
check "builtins.nixPath holds only the entries given" 'builtins.nixPath'
withConfig "pure-eval = true" check "under pure-eval builtins.nixPath is empty" 'builtins.nixPath'
NIX_DATA_DIR="$repoRoot/data" check "a name below nix/ that no entry holds is the bundled file" 'builtins.typeOf (import (builtins.findFile [ ] "nix/fetchurl.nix"))'
NIX_DATA_DIR="$repoRoot/data" check "an entry not holding the name is passed for the bundled file" "builtins.typeOf (import (builtins.findFile [ { prefix = \"nix\"; path = \"$fixture/sub\"; } ] \"nix/fetchurl.nix\"))"
NIX_DATA_DIR="$repoRoot/data" check "an entry holding the name answers it first" "builtins.hashFile \"sha256\" (builtins.findFile [ { prefix = \"nix\"; path = \"$fixture\"; } ] \"nix/fetchurl.nix\")"
NIX_DATA_DIR="$repoRoot/data" check "the bundled file is given without being looked for" 'builtins.pathExists (builtins.findFile [ ] "nix/missing.nix")'
NIX_DATA_DIR="$repoRoot/data" check "a .. in the name stays among the bundled files" 'builtins.pathExists (builtins.findFile [ ] "nix/../develop/get-env.sh")'
NIX_DATA_DIR="$repoRoot/data" refused "the rest of the data directory is not found" '<develop/get-env.sh>'
NIX_DATA_DIR="$repoRoot/data" refused "the bundled files' directory is not found as nix" 'builtins.findFile (builtins.filter (entry: entry.prefix != "nix") builtins.nixPath) "nix"'
NIX_DATA_DIR="$repoRoot/data" withConfig "pure-eval = true" check "under pure-eval the bundled file reads" 'builtins.typeOf (import <nix/fetchurl.nix>)'
NIX_DATA_DIR="$repoRoot/data" withConfig "restrict-eval = true" check "under restrict-eval the bundled file reads" 'builtins.typeOf (import (builtins.findFile [ ] "nix/fetchurl.nix"))'
echo

echo "== how a path is named that restricted or pure evaluation refuses =="
# 2.34.9 and 2.36.1 name the whole path, and follow no link in a directory
# that may not be read.  2.24.9 names the first such directory.
if upstreamAtLeast 2.34.9; then
  for mode in restrict-eval pure-eval; do
    withConfig "$mode = true" refused "under $mode a file outside is named by its path" "builtins.readFile $fixture/sub/data.txt"
    withConfig "$mode = true" refused "under $mode a directory outside is named by its path" "builtins.readDir $fixture/sub"
    withConfig "$mode = true" refused "under $mode an import from outside is named by its file" "import $fixture/sub/inner.nix"
    withConfig "$mode = true" refused "under $mode a copy from outside is named by its file" "\"\${$fixture/sub/data.txt}\""
    withConfig "$mode = true" refused "under $mode a file outside behind a link is named by the link" "builtins.readFile $fixture/link-to-dir/data.txt"
  done
  NIX_PATH="s=$fixture/lookup-root" withConfig "restrict-eval = true" refused "under restrict-eval a file is named by where a link leads out of the roots" "builtins.readFile $fixture/lookup-root/esc/data.txt"
fi
echo

echo "== what the fetchers check under restricted and pure evaluation =="
# fetchTarball checks the URL a channel: URL resolves to, and names the
# tree by that URL's base name when the name given is empty.
if upstreamAtLeast 2.34.0; then
  withConfig "restrict-eval = true" refused "fetchTarball checks the URL a channel resolves to" 'builtins.fetchTarball "channel:parity"'
fi
withConfig "pure-eval = true" refused "fetchTarball names a channel by the tarball it resolves to" 'builtins.fetchTarball { url = "channel:parity"; name = ""; }'
# fetchGit names its input by its URL as fixGitURL makes it, and reads its
# name, its NAR hash and an attribute nova-nix does not implement only once
# the lock check, the URI gate and the final input's refusal are passed
# (fetchTree.cc, git.cc).  2.34.9 takes a git+ transport, encodes a path as
# it parses it, and takes lfs, and 2.35.6 reads a helper's syntax as an
# SCP-style URL.
withConfig "restrict-eval = true" refused "fetchGit names an SCP-style input by its SSH URL" 'builtins.fetchGit { url = "git@example.invalid:r.git"; }'
withConfig "restrict-eval = true" refused "fetchGit checks a helper's URI before anything else" 'builtins.fetchGit "https::http://example.invalid/r"'
withConfig "restrict-eval = true" refused "fetchGit checks the URI before it reads the name" 'builtins.fetchGit { url = "https://example.invalid/r.git"; name = 1; }'
withConfig "restrict-eval = true" refused "fetchGit checks the URI before it reads the NAR hash" 'builtins.fetchGit { url = "https://example.invalid/r.git"; narHash = 5; }'
withConfig "restrict-eval = true" refused "fetchGit refuses an exportIgnore that is not a Boolean as it names the input" 'builtins.fetchGit { url = "https://example.invalid/r.git"; exportIgnore = "parity"; }'
# A file URL naming a host is refused, and one whose path starts with two
# slashes is named as it is; 2.35.6 reads a path's doubled leading slash
# as one root, where 2.34.9 keeps it.
withConfig "restrict-eval = true" refused "fetchGit refuses a file URL naming a host" 'builtins.fetchGit { url = "file://parity/share/repo"; }'
withConfig "restrict-eval = true" refused "fetchGit names a file URL whose path starts with two slashes as it is" 'builtins.fetchGit { url = "file:////parity/share/repo"; }'
if upstreamAtLeast 2.35.0; then
  withConfig "restrict-eval = true" refused "fetchGit reads a doubled leading slash as one root" 'builtins.fetchGit { url = "//parity/repo"; }'
fi
if upstreamAtLeast 2.34.0; then
  withConfig "restrict-eval = true" refused "fetchGit takes a git+https URL" 'builtins.fetchGit { url = "git+https://example.invalid/r.git"; }'
  withConfig "restrict-eval = true" refused "fetchGit names an input by its URL as upstream encodes it" 'builtins.fetchGit { url = "https://example.invalid/a%2fb"; }'
  withConfig "restrict-eval = true" refused "fetchGit checks the URI before it refuses lfs" 'builtins.fetchGit { url = "https://example.invalid/r.git"; lfs = true; }'
  withConfig "pure-eval = true" refused "fetchGit refuses a final input before it reads the name or lfs" 'builtins.fetchGit { url = "file:///nonexistent-parity"; rev = "0123456789abcdef0123456789abcdef01234567"; __final = true; lfs = true; name = 1; }'
fi
if upstreamAtLeast 2.35.0; then
  withConfig "restrict-eval = true" refused "fetchGit reads a helper transport as an SSH URL" 'builtins.fetchGit { url = "ext::printf parity"; }'
fi
# In pure mode an unlocked input is refused in 2.34.9's words, or, when a
# NAR hash checks it, fetched with a warning, the NAR hash read first; from
# 2.34.9 the null revision locks nothing.
if upstreamAtLeast 2.34.0; then
  withConfig "pure-eval = true" refused "fetchGit refuses an unlocked input in pure mode" 'builtins.fetchGit { url = "https://example.invalid/r.git"; }'
  withConfig "pure-eval = true" refused "fetchGit reads the NAR hash before it refuses an unlocked input" 'builtins.fetchGit { url = "https://example.invalid/r.git"; narHash = "parity"; }'
  withConfig "pure-eval = true" refused "fetchGit takes a digest of zeros under another algorithm as a locked revision" 'builtins.fetchGit { url = "https://example.invalid/r.git"; rev = "md5:00000000000000000000000000000000"; }'
  withConfig "pure-eval = true" withConfig "restrict-eval = true" refused "fetchGit refuses the null revision as unlocked" 'builtins.fetchGit { url = "https://example.invalid/r.git"; rev = "0000000000000000000000000000000000000000"; }'
  withConfig "pure-eval = true" withConfig "restrict-eval = true" refused "fetchGit warns of the null revision a NAR hash checks" 'builtins.fetchGit { url = "https://example.invalid/r.git"; rev = "0000000000000000000000000000000000000000"; narHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }' "when shared."
  withConfig "pure-eval = true" withConfig "restrict-eval = true" refused "fetchGit warns of an unlocked input a NAR hash checks" 'builtins.fetchGit { url = "https://example.invalid/r.git"; narHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="; }' "when shared."
fi
echo

echo "== what restricted evaluation lists and copies =="
# Under restrict-eval a directory lists, and a copy of it holds, only the
# entries the allow list admits (FilteringSourceAccessor::readDirectory in
# filtering-source-accessor.cc): with sub on the search path, the fixture
# shows sub alone.
NIX_PATH="sub=$fixture/sub" withConfig "restrict-eval = true" check "readDir lists only the allowed entries" 'builtins.attrNames (builtins.readDir ./.)'
# The ${ is Nix's interpolation, not the shell's.
# shellcheck disable=SC2016
NIX_PATH="sub=$fixture/sub" withConfig "restrict-eval = true" check "a copy holds only the allowed entries" '"${./.}"'
# The archive's depth limit counts from the copy's root through the
# directories it lists, so one allowed path 66 levels down refuses the copy
# (dumpPath in archive.cc, from 2.34.0).
deepLeaf="$fixture/deep$(printf '/d%.0s' $(seq 66))"
mkdir -p "$deepLeaf"
if upstreamAtLeast 2.34.0; then
  # shellcheck disable=SC2016
  NIX_PATH="leaf=$deepLeaf" withConfig "restrict-eval = true" refused "a restricted copy 64 levels below its root" '"${./deep}"'
fi
echo

echo "== what eval writes under --json, --xml and --raw =="
# nix-instantiate --eval gives these outputs the same flags: the last of
# --raw, --xml and --json given picks the output, --no-location leaves the
# positions out of the XML, and --strict forces what the output reaches.  A
# result is forced as far as its first constructor and no further, so a
# value an attribute or an element holds is written only where something
# forced it already: a literal is a value, a call is not.  What a writer
# looks at to write a set it forces whatever the flags: the __toString of a
# set to JSON, and the type of each to XML.  JSON forces the outPath of a
# set too from 2.36.0, whose writer peels a set to the string it stands for;
# before it, an outPath nothing forced is refused as a thunk, and nova-nix
# follows the newest release.  A part nothing has evaluated is refused as
# upstream names it: a thunk, or a function application, which is what
# builtins.map makes of each element.  A function is a call until forced, so
# a row that wants one written as a function is --strict.  --raw is from
# 2.26.0.
withFlags "--json" checkBytes "--json of the literals a set holds" '{ a = 1; b = "x\ty"; c = 1.5; d = true; e = null; f = [ ]; }'
withFlags "--json --strict" checkBytes "--json --strict forces what it reaches" '{ a = builtins.add 1 1; b = [ (builtins.add 1 2) "\"q\"" ]; c = { d = null; }; }'
withFlags "--json --strict" checkBytes "--json --strict copies a path to the store" '[ ./data.txt ./sub ]'
withFlags "--json --strict" checkBytes "--json --strict writes what an outPath or a __toString gives" '[ { outPath = "/nix/store/x"; } { __toString = self: "s"; } ]'
withFlags "--json" checkBytes "--json of a string" '"a\nb"'
withFlags "--json" refusedAtPosition "--json refuses a call it has not forced" '{ a = builtins.add 1 1; }'
withFlags "--json" refusedAtPosition "--json refuses a list element it has not forced" '[ (builtins.add 1 1) ]'
withFlags "--json" refusedAtPosition "--json names an element that is a function application as one" 'builtins.map (x: x) [ 1 ]'
withFlags "--json --strict" checkBytes "--json --strict writes the elements of a map" 'builtins.map (x: x) [ 1 ]'
withFlags "--json" refusedAtPosition "--json refuses a function" 'x: x'
withFlags "--json --strict" refusedAtPosition "--json --strict refuses a function in a set" '{ a = x: x; }'
withFlags "--xml --no-location" checkBytes "--xml --no-location of the literals a set holds" '{ a = 1; b = "x<&"; c = 1.5; d = true; e = null; f = [ ]; }'
withFlags "--xml --no-location" checkBytes "--xml --no-location writes a call it has not forced as unevaluated" '{ a = 1; b = builtins.add 1 1; c = [ (builtins.add 1 1) ]; }'
withFlags "--xml --no-location --strict" checkBytes "--xml --strict forces what it reaches" '{ a = builtins.add 1 1; b = [ (builtins.add 1 2) { c = x: x; } ]; }'
withFlags "--xml --no-location --strict" checkBytes "--xml of a function and a primop" '[ (x: x) ({ a, b ? 1, ... }: a) builtins.map ]'
withFlags "--xml --no-location" checkBytes "--xml writes a path as it is" '[ ./data.txt ]'
withFlags "--xml --no-location" checkBytes "--xml forces the type of a set, and writes its other attributes as they are" '{ a = builtins.add 1 1; type = builtins.substring 0 1 "tx"; }'
if upstreamAtLeast 2.36.0; then
  withFlags "--json" checkBytes "--json forces the outPath of a set to write it" '{ outPath = builtins.substring 0 1 "tx"; }'
fi
withFlags "--json" checkBytes "--json forces the __toString of a set to write it" '{ __toString = self: builtins.substring 0 1 "tx"; }'
withFlags "--xml --no-location --strict" checkBytes "--xml --strict writes a derivation in full once, then repeated" 'let d = derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; }; in { inherit d; again = d; }'
withFlags "--xml --no-location --strict" checkPartialBytes "--xml --strict leaves the document written up to a failure, in a set" '{ a = 1; b = throw "x"; }'
withFlags "--xml --no-location --strict" checkPartialBytes "--xml --strict leaves the document written up to a failure, in a list" '[ 1 (throw "x") ]'
withFlags "--xml --no-location" checkPartialBytes "--xml leaves the document written up to a failure of the type it forces" 'let s = { type = throw "x"; }; in builtins.seq s { inherit s; }'
withFlags "--json --strict" checkPartialBytes "--json --strict writes nothing when a part fails" '{ a = 1; b = throw "x"; }'
withFlags "--xml" checkBytes "--xml gives a position to a set's attributes" '{ a = 1;
  b = 2; }'
withFlags "--xml" checkFileBytes "--xml names the file of an attribute, and writes its functions as unevaluated" located.nix
withFlags "--xml --strict" checkFileBytes "--xml --strict names the file of every attribute and function" located.nix
withFlags "--xml --no-location" checkFileBytes "--xml --no-location leaves the positions out" located.nix
withFlags "--xml --strict --no-location" checkFileBytes "--no-location and --strict together" located.nix
# The line and column of a position __curPos or builtins.unsafeGetAttrPos
# gives are applications nothing has forced, as upstream defers them: JSON
# refuses one as a function application, XML writes it as unevaluated, and
# a plain eval prints it as a thunk until --strict forces it.  Only a file
# has a position, so each row imports one.
withFlags "--json" refusedAtPosition "--json refuses the line and column of an attribute's position" 'import ./attrpos.nix'
withFlags "--json" refusedAtPosition "--json refuses the line and column of __curPos" 'import ./curpos.nix'
withFlags "--json --strict" checkBytes "--json --strict writes the position of an attribute" 'import ./attrpos.nix'
withFlags "--json --strict" checkBytes "--json --strict writes __curPos" 'import ./curpos.nix'
withFlags "--xml --no-location" checkBytes "--xml writes the line and column of a position as unevaluated" 'import ./attrpos.nix'
withFlags "--xml --no-location --strict" checkBytes "--xml --strict writes the line and column of a position" 'import ./attrpos.nix'
check "an attribute's position prints its line and column as thunks" 'import ./attrpos.nix'
check "__curPos prints its line and column as thunks" 'import ./curpos.nix'
check "builtins.trace prints the line and column of a position as thunks" 'builtins.trace (import ./attrpos.nix) null'
withFlags "--strict" checkBytes "--strict prints the position of an attribute" 'import ./attrpos.nix'
withFlags "--strict" checkBytes "--strict prints __curPos" 'import ./curpos.nix'

# The derivation wrapper is upstream's own text, so the function and each
# attribute a derivation defines are at the positions upstream gives them.
# From 2.36.0 upstream reads the text as it is; earlier releases read it with
# a line before it, so each position is a line later there, and nova-nix
# follows the newest.
if upstreamAtLeast 2.36.0; then
  withFlags "--xml --strict" checkBytes "--xml --strict gives the derivation function its position" 'derivation'
  withFlags "--xml --strict" checkBytes "--xml --strict gives a derivation's attributes the positions of the wrapper" 'derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; }'
fi
withFlags "--json --xml" checkBytes "the last of --json and --xml gives the output: --xml" '{ a = 1; }'
withFlags "--xml --json" checkBytes "the last of --xml and --json gives the output: --json" '{ a = 1; }'
withFlags "--no-location --json" checkBytes "--no-location does not change JSON" '{ a = 1; }'
withFlags "--json --strict" checkBytes "--json --strict forces only what it writes, so an outPath stands for its set" '{ outPath = "/o"; x = throw "no"; }'
if upstreamAtLeast 2.26.0; then
  withFlags "--raw" checkBytes "--raw of a string has no newline" '"a\nb"'
  # The ${ is Nix's interpolation, not the shell's.
  # shellcheck disable=SC2016
  withFlags "--raw" checkBytes "--raw of a string with a context" '"${derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; }}"'
  withFlags "--raw" checkBytes "--raw of a path copies it to the store" './data.txt'
  withFlags "--raw" checkBytes "--raw of a directory copies it to the store" './sub'
  withFlags "--raw" checkBytes "--raw of a set with an outPath" '{ outPath = "/nix/store/x"; }'
  withFlags "--raw" checkBytes "--raw of a set with a __toString" '{ __toString = self: "s"; }'
  withFlags "--raw" checkBytes "--raw of a string that is not UTF-8" 'builtins.readFile ./latin1.txt'
  withFlags "--raw" checkBytes "--raw of a string past ASCII" 'builtins.readFile ./e-acute.txt'
  withFlags "--raw --strict" checkBytes "--raw --strict forces only what its coercion needs" '{ outPath = "/o"; x = throw "no"; }'
  withFlags "--json --raw" checkBytes "the last of --json and --raw gives the output: --raw" '"s"'
  withFlags "--raw --xml" checkBytes "the last of --raw and --xml gives the output: --xml" '"s"'
  withFlags "--raw" refusedAtPosition "--raw refuses an integer" '1' "generating the nix-instantiate output"
  withFlags "--raw" refusedAtPosition "--raw refuses a list" '[ "a" ]' "generating the nix-instantiate output"
  withFlags "--raw" refusedAtPosition "--raw refuses a set that is no string" '{ a = 1; }' "generating the nix-instantiate output"
fi
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
