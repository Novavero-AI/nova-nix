#!/usr/bin/env bash
# The verdict called-permissions.sh gives on small sets of workflows, one
# case per rule.  Actionlint's job runs these before the check itself, since
# a check that cannot fail passes every change.
#
# Portable to bash 3.2, which is what macOS ships.
#
# No set -e: a mismatch is the output, not a reason to stop before the rest
# of the cases have run.
set -uo pipefail

script=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/called-permissions.sh
checked=0
failures=0
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# A workflow calling called.yml from its job `call', with PERMS (a
# `permissions:' block or nothing) at its top and CALL_PERMS on the job.
caller() {
  printf 'on: push\n%s\njobs:\n  call:\n%s\n    uses: ./.github/workflows/called.yml\n' "$1" "$2"
}

# A called workflow with TOP_PERMS at its top and one job, `verdict', with
# JOB_PERMS.
called() {
  printf 'on: workflow_call\n%s\njobs:\n  verdict:\n    runs-on: ubuntu-latest\n%s\n    steps:\n      - run: "true"\n' "$1" "$2"
}

readonly READ='permissions:
  contents: read'
readonly READ_ACTIONS='permissions:
  contents: read
  actions: read'
readonly JOB_READ_ACTIONS='    permissions:
      contents: read
      actions: read'
readonly JOB_ACTIONS='    permissions:
      actions: read'

# matches WANT STATUS OUT: whether a run that exited STATUS and printed the
# file OUT is what WANT, as expect takes it, describes.
matches() {
  case $1 in
    pass) [ "$2" -eq 0 ] ;;
    refused\ *) [ "$2" -eq 2 ] && grep -qxF "${1#refused }" "$3" ;;
    *) [ "$2" -eq 1 ] && grep -qxF "$1" "$3" ;;
  esac
}

# expect WANT LABEL CALLER CALLED [NESTED]: WANT is "pass", a line the check
# prints when it fails, or "refused " and the line it prints when it refuses
# a permissions value; CALLER, CALLED and NESTED are caller.yml's,
# called.yml's and nested.yml's text.
expect() {
  local want=$1 label=$2 root status
  root=$(mktemp -d "$tmp/case.XXXXXX")
  mkdir -p "$root/.github/workflows"
  printf '%s\n' "$3" > "$root/.github/workflows/caller.yml"
  printf '%s\n' "$4" > "$root/.github/workflows/called.yml"
  if [ $# -gt 4 ]; then printf '%s\n' "$5" > "$root/.github/workflows/nested.yml"; fi
  bash "$script" "$root" > "$root/out" 2>&1
  status=$?
  checked=$((checked + 1))
  if matches "$want" "$status" "$root/out"; then
    printf 'ok    %s\n' "$label"
  else
    printf 'FAIL  %s (exit %s, expected %s), printed:\n' "$label" "$status" "$want"
    sed 's/^/        /' "$root/out"
    failures=$((failures + 1))
  fi
}

expect '.github/workflows/caller.yml: job call calls .github/workflows/called.yml, whose job verdict asks for actions: read; the call grants actions: none' \
  "a called job asks for a scope its caller's workflow does not name" \
  "$(caller "$READ" '')" "$(called "$READ" "$JOB_ACTIONS")"

expect pass "the calling job grants the scope" \
  "$(caller "$READ" "$JOB_READ_ACTIONS")" "$(called "$READ" "$JOB_ACTIONS")"

expect pass "the calling job grants write where the called job asks for read" \
  "$(caller "$READ" '    permissions:
      actions: write')" "$(called "$READ" "$JOB_ACTIONS")"

expect '.github/workflows/caller.yml: job call calls .github/workflows/called.yml, whose job verdict asks for contents: write; the call grants contents: read' \
  "a called workflow asks at its top for write where the call grants read" \
  "$(caller "$READ" '')" "$(called 'permissions:
  contents: write' '')"

expect pass "a called job naming no permissions takes the call's" \
  "$(caller "$READ" '')" "$(called '' '')"

expect pass "read-all grants every scope read" \
  "$(caller 'permissions: read-all' '')" "$(called "$READ" "$JOB_READ_ACTIONS")"

expect '.github/workflows/caller.yml: job call calls .github/workflows/called.yml, whose job verdict asks for contents: write; the call grants contents: read' \
  "read-all grants no scope write" \
  "$(caller 'permissions: read-all' '')" "$(called 'permissions:
  contents: write' '')"

expect '.github/workflows/caller.yml: job call calls .github/workflows/called.yml, whose job verdict asks for contents: read; the call grants contents: none' \
  "an empty map grants nothing" \
  "$(caller 'permissions: {}' '')" "$(called "$READ" '')"

expect '.github/workflows/caller.yml: job call calls .github/workflows/called.yml, whose job verdict asks for read-all; the call grants neither read-all nor write-all' \
  "a called job asking for read-all needs a call granting it" \
  "$(caller "$READ_ACTIONS" '')" "$(called '' '    permissions: read-all')"

expect pass "write-all grants read-all" \
  "$(caller 'permissions: write-all' '')" "$(called '' '    permissions: read-all')"

expect pass "a caller naming no permissions is not checked" \
  "$(caller '' '')" "$(called '' "$JOB_ACTIONS")"

expect pass "a call to another repository's workflow is not checked" \
  'on: push
permissions:
  contents: read
jobs:
  call:
    uses: octo-org/example/.github/workflows/called.yml@v1' "$(called '' "$JOB_ACTIONS")"

# called.yml's job `inner' names no permissions and calls nested.yml, so it
# passes on what caller.yml grants it.
readonly INNER='on: workflow_call
jobs:
  inner:
    uses: ./.github/workflows/nested.yml'
readonly NESTED='on: workflow_call
jobs:
  verdict:
    runs-on: ubuntu-latest
    permissions:
      actions: read
    steps:
      - run: "true"'

expect '.github/workflows/called.yml: job inner calls .github/workflows/nested.yml, whose job verdict asks for actions: read; the call grants actions: none' \
  "a nested call passes on what its caller grants it" \
  "$(caller "$READ" '')" "$INNER" "$NESTED"

expect pass "a nested call that its first caller grants enough" \
  "$(caller "$READ_ACTIONS" '')" "$INNER" "$NESTED"

expect 'refused .github/workflows/caller.yml: permissions: read is not read-all, write-all or a map' \
  "a permissions value that names no permissions is refused" \
  "$(caller 'permissions: read' '')" "$(called '' '')"

expect 'refused .github/workflows/called.yml: job verdict: permissions: write is not read-all, write-all or a map' \
  "a called job's permissions value that names no permissions is refused" \
  "$(caller "$READ" '')" "$(called '' '    permissions: write')"

echo "$checked cases, $failures failed"
[ "$failures" -eq 0 ]
