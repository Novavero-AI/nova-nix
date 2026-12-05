#!/usr/bin/env bash
# The verdict gate.sh gives on the results of the jobs CI passed needs, one
# case per rule.  The Actionlint job runs these, since CI passed is the check
# branch protection requires, and a check that cannot fail passes every
# change.
#
# Needs jq.  Portable to bash 3.2, which is what macOS ships.
#
# No set -e: a mismatch is the output, not a reason to stop before the rest
# of the cases have run.
set -uo pipefail

script=$(dirname "${BASH_SOURCE[0]}")/gate.sh
checked=0
failures=0

# Every job CI passed needs, as gate.sh judges them.
readonly JOBS="ascii actionlint changelog tier hlint ormolu c99-lint cabal-check sdist sanitizers build e2e-windows stage0-nova-nix stage0-windows e2e-loop"

# The needs object in which every job succeeded, Tier among them, without the
# Tier job's output: needs TIER adds it.
base='{}'
for job in $JOBS; do
  base=$(jq -c --arg job "$job" '.[$job] = {result: "success", outputs: {}}' <<< "$base")
done

# report WANT GOT LABEL
report() {
  checked=$((checked + 1))
  if [ "$2" = "$1" ]; then
    printf 'ok    %-5s %s\n' "$2" "$3"
  else
    printf 'FAIL  %-5s %s (expected %s)\n' "${2:-nothing}" "$3" "$1"
    failures=$((failures + 1))
  fi
}

# needs TIER [JOB=RESULT ...]: the needs object in which every job succeeded
# but for these, with TIER as the Tier job's output: light or full, or empty
# for an output the job set to nothing, or none for no output at all, which
# is what a Tier job that was skipped or failed leaves.
needs() {
  local tier=$1 json=$base pair
  shift
  if [ "$tier" != none ]; then
    json=$(jq -c --arg tier "$tier" '.tier.outputs.tier = $tier' <<< "$json")
  fi
  for pair in "$@"; do
    json=$(jq -c --arg job "${pair%%=*}" --arg result "${pair#*=}" '.[$job].result = $result' <<< "$json")
  done
  printf '%s' "$json"
}

# expect WANT TIER [JOB=RESULT ...]: pass or fail, for the Tier job's output
# TIER, as needs takes it, and these results.
expect() {
  local want=$1 tier=$2 got=pass label
  shift 2
  needs "$tier" "$@" | bash "$script" > /dev/null 2>&1 || got=fail
  label="tier ${tier:-empty}"
  if [ $# -gt 0 ]; then label="$label, $*"; fi
  report "$want" "$got" "$label"
}

# Everything succeeded, on every kind of change.
expect pass full
expect pass light
expect pass ''
expect pass none

# A light pull request may skip the jobs the Tier job gates, and the ones
# that follow from them, all or some.
expect pass light e2e-windows=skipped stage0-nova-nix=skipped stage0-windows=skipped e2e-loop=skipped
expect pass light e2e-windows=skipped
expect pass light stage0-windows=skipped
expect pass light e2e-loop=skipped

# It may skip nothing else.
expect fail light build=skipped
expect fail light hlint=skipped
expect fail light cabal-check=skipped
expect fail light sdist=skipped
expect fail light e2e-windows=skipped hlint=skipped
expect fail light tier=skipped build=skipped

# Any other change may skip nothing, the gated jobs included.
expect fail full e2e-windows=skipped
expect fail full stage0-nova-nix=skipped
expect fail full stage0-windows=skipped
expect fail full e2e-loop=skipped
expect fail full build=skipped
expect fail '' e2e-windows=skipped
expect fail '' stage0-windows=skipped
expect fail none e2e-windows=skipped
expect fail none stage0-windows=skipped

# A job that did not succeed fails it, on every kind of change.
expect fail full build=failure
expect fail full e2e-windows=failure
expect fail light e2e-windows=failure
expect fail light e2e-loop=cancelled
expect fail light stage0-windows=failure
expect fail light actionlint=failure
expect fail full sdist=cancelled
expect fail none sanitizers=cancelled
expect fail full ormolu=timed_out
expect fail full hlint=unknown

# The Tier job is not judged, and its output alone matters: a Tier job that
# failed or was skipped leaves the output empty or missing, so every job has
# to run.
expect pass '' tier=skipped
expect pass none tier=skipped
expect pass '' tier=failure
expect pass none tier=failure
expect pass none tier=cancelled
expect fail '' tier=failure e2e-windows=skipped
expect fail none tier=failure e2e-windows=skipped
expect fail none tier=failure stage0-windows=skipped

# What gate.sh says about a job.
verdict=$(needs light e2e-windows=skipped build=failure | bash "$script" 2> /dev/null)
report yes "$(grep -qx 'ok   e2e-windows: skipped, a light pull request skips it' <<< "$verdict" && echo yes || echo no)" 'a skip a light pull request may make is said so'
report yes "$(grep -qx 'FAIL build: failure, it did not succeed' <<< "$verdict" && echo yes || echo no)" 'a failure is named'
verdict=$(needs full build=skipped | bash "$script" 2> /dev/null)
report yes "$(grep -qx 'FAIL build: skipped, it was skipped and the pull request is not light' <<< "$verdict" && echo yes || echo no)" 'a skip on a pull request that is not light is named'
verdict=$(needs none | bash "$script" 2> /dev/null)
report yes "$(grep -qx 'tier: none' <<< "$verdict" && echo yes || echo no)" 'a missing tier is printed as none'
verdict=$(needs '' | bash "$script" 2> /dev/null)
report yes "$(grep -qx 'tier: none' <<< "$verdict" && echo yes || echo no)" 'an empty tier is printed as none'
verdict=$(needs light build=failure | bash "$script" 2> /dev/null)
report yes "$(grep -qx '::error::build: failure, it did not succeed' <<< "$verdict" && echo yes || echo no)" 'a failure is annotated as an error naming the job'
verdict=$(needs light | bash "$script" 2> /dev/null)
report no "$(grep -q '^::error::' <<< "$verdict" && echo yes || echo no)" 'a pass is annotated with no error'
verdict=$(printf 'not json' | bash "$script" 2> /dev/null)
report yes "$(grep -qx 'FAIL the needs are no JSON object of jobs, so there is nothing to judge' <<< "$verdict" && echo yes || echo no)" 'input that is no JSON says so'

# Input it cannot judge fails: no job, a job with no result, no JSON and no
# object at all, and an argument, which it does not take.
outcome() {
  local got=pass
  "$@" > /dev/null 2>&1 || got=fail
  echo "$got"
}
report fail "$(printf '{}' | outcome bash "$script")" 'no job at all'
report fail "$(printf '{"tier":{"result":"success","outputs":{"tier":"full"}}}' | outcome bash "$script")" 'no job but the Tier job'
report fail "$(printf '{"build":{"outputs":{}}}' | outcome bash "$script")" 'a job with no result'
report fail "$(printf 'not json' | outcome bash "$script")" 'input that is no JSON'
report fail "$(printf '[]' | outcome bash "$script")" 'an array, which is no needs object'
report fail "$(printf '{"tier":"light"}' | outcome bash "$script")" 'a Tier job that is no object'
report fail "$(printf '' | outcome bash "$script")" 'empty input'
report fail "$(needs full | outcome bash "$script" full)" 'an argument'

echo "$checked cases, $failures failed"
[ "$failures" -eq 0 ]
