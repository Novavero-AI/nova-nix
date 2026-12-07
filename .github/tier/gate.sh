#!/usr/bin/env bash
# The verdict of ci.yml's CI passed job on the jobs it needs.
#
# Every job must have succeeded, except that on a light pull request, one
# whose Tier job output is light, a job the Tier job gates may have been
# skipped.  A job that failed, was cancelled or was skipped on any other
# change fails the verdict, and so does a job that is none of those.  The
# Tier job is not judged: its result only supplies the tier, and a Tier job
# that was skipped or failed has no output, which runs the jobs it gates.
#
# Prints the tier, then a line for each job: ok or FAIL, the job, its result
# and the reason, and an error annotation for each FAIL.  Exits 0 when every
# job passes and 1 otherwise: when a job does not pass, when there is no job
# to judge and when the needs are no JSON object.  Exits 2 on bad usage.
#
# Usage: gate.sh < NEEDS
#   NEEDS   the needs context of CI passed, as toJSON(needs) prints it
#
# Needs jq.  Portable to bash 3.2, which is what macOS ships.
set -euo pipefail

if [ $# -ne 0 ]; then
  echo "usage: gate.sh < NEEDS" >&2
  exit 2
fi

# The jobs a light pull request skips: Stage0 (nova-nix) and E2E (substitute
# loop), which the Tier job gates, and E2E (Windows), Stage0 (Windows) and
# Stage0 (Windows ARM64), which need Stage0 (nova-nix).  test/Test/Pkgs.hs
# holds the list to the jobs that follow the Tier job and that the gate
# needs.
readonly LIGHT_SKIPS="e2e-windows stage0-nova-nix stage0-windows e2e-loop"

# What the verdict says when it cannot read the needs.
unreadable() {
  echo "FAIL the needs are no JSON object of jobs, so there is nothing to judge"
  echo "::error::CI passed could not read the results of the jobs it needs"
  exit 1
}

needs=$(cat)

tier=$(jq -r '.tier.outputs.tier // ""' <<< "$needs") || unreadable
verdicts=$(
  jq -r --arg tier "$tier" --arg skips "$LIGHT_SKIPS" '
    ($skips | split(" ")) as $light_skips
    | to_entries[]
    | select(.key != "tier")
    | .key as $job
    | (.value.result // "unknown") as $result
    | (if $result == "success" then {ok: true, why: "it succeeded"}
       elif $result != "skipped" then {ok: false, why: "it did not succeed"}
       elif $tier != "light" then {ok: false, why: "it was skipped and the pull request is not light"}
       elif any($light_skips[]; . == $job) then {ok: true, why: "a light pull request skips it"}
       else {ok: false, why: "it was skipped and a light pull request does not skip it"}
       end) as $verdict
    | "\(if $verdict.ok then "ok  " else "FAIL" end) \($job): \($result), \($verdict.why)"
  ' <<< "$needs"
) || unreadable

echo "tier: ${tier:-none}"
if [ -z "$verdicts" ]; then
  echo "FAIL there is no job to judge"
  echo "::error::CI passed found no job to judge"
  exit 1
fi
printf '%s\n' "$verdicts"

failed=0
while IFS= read -r line; do
  case $line in
    FAIL*)
      echo "::error::${line#FAIL }"
      failed=1
      ;;
  esac
done <<< "$verdicts"
exit "$failed"
