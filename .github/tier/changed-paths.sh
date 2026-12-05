#!/usr/bin/env bash
# Print the files a pull request changes, each ended by a NUL, for
# classify.sh and ladder-mode.sh to read.
#
# A pull_request run checks out the merge commit GitHub makes of the pull
# request and its base, and that commit's first parent is the base, so the
# diff from it to the checkout is what the change does to the tree the jobs
# build.  It is read from git, which needs no token and has no page limit,
# and the checkout is two commits deep, the merge commit and its parents.
#
# --no-renames lists a renamed file under both of its names.  Git's default
# lists the new one alone, and a source file renamed to a document would
# pass for documentation.  A checkout that is no merge commit is refused:
# its first parent is the commit before it, not the base, and the diff would
# be of the last commit alone.
#
# Usage: changed-paths.sh
set -euo pipefail

# The annotation goes to stderr, since stdout is the list of paths.
if ! git rev-parse --verify --quiet HEAD^2 > /dev/null; then
  echo "::error::the checkout is not a pull request's merge commit, so its first parent is not the base" >&2
  exit 1
fi

git diff --name-only --no-renames -z HEAD^1 HEAD
