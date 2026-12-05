#!/usr/bin/env bash
# Decide how a Seed ladder run's jobs come by the seed ladder, from the
# event that started the run, its ref, and for a pull request the files it
# changes.  The merge queue and a draft pull request run no ladder job,
# Ladder (mode) among them, so this is not asked about either.
#
# Prints one mode:
#   skip         the ladder jobs do not run: a pull request that is light,
#                whose every changed file is one of the light paths
#                (.github/tier/light-paths.txt)
#   substitute   the x64 leg takes each rung the public cache holds from it
#                and builds the ones it lacks: a pull request that is not
#                light, and every push to main, whatever it changes, so
#                that a push after one whose run was cancelled while it
#                waited publishes what that one would have
#   seed         both legs build every rung from the seed and name no
#                substituter but the handoff each stage leaves the next:
#                any other event or ref, which is the daily run seed.yml
#                calls, a dispatched run and a release's tag
#
# A pull request with no changed file at all is substitute: skip rests on
# the list, and an empty list is also what a diff that went wrong looks
# like.  The classifier, classify.sh, decides what is light and prints each
# path on stderr with its class, so the job log shows what decided the
# mode.  A classifier that fails fails this script, and the run's job with
# it.
#
# Usage: ladder-mode.sh EVENT REF < PATHS
#   EVENT   the event that started the run, as github.event_name names it
#   REF     the ref the run is on, as github.ref names it
#   PATHS   for a pull request, the changed files, each ended by a NUL, as
#           changed-paths.sh prints them.  Read for a pull request alone.
#
# Portable to bash 3.2, which is what macOS ships.
set -euo pipefail

if [ $# -ne 2 ]; then
  echo "usage: ladder-mode.sh EVENT REF < PATHS" >&2
  exit 1
fi
event=$1
ref=$2

readonly MAIN_REF=refs/heads/main

classifier=$(dirname "${BASH_SOURCE[0]}")/../tier/classify.sh

# skip when the change is light, substitute otherwise.
pull_request_mode() {
  local tier
  tier=$(bash "$classifier")
  case $tier in
    light) echo skip ;;
    *) echo substitute ;;
  esac
}

case $event in
  pull_request) pull_request_mode ;;
  push)
    if [ "$ref" = "$MAIN_REF" ]; then
      echo substitute
    else
      echo seed
    fi
    ;;
  *) echo seed ;;
esac
