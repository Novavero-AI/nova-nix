#!/usr/bin/env bash
# Check that each workflow in .github/workflows that calls another grants the
# GITHUB_TOKEN permissions the called workflow's jobs ask for.
#
# A called workflow's jobs can lower the token's permissions but not raise
# them, and GitHub checks this only when the caller's run starts, refusing
# the whole run ("The nested job 'x' is requesting 'actions: read', but is
# only allowed 'actions: none'").  The callers here start on a schedule and
# on a release's tag, so a pull request that adds a permission to a called
# job passes its own checks and breaks them after it merges.
#
# Usage: called-permissions.sh [ROOT]
#   ROOT is the repository's root, the current directory by default.  Prints
#   a line for each permission a called job asks for that its call does not
#   grant, and exits 1 if there is one, or 2 on a permissions value that is
#   not one.
#
# The rules are GitHub's.  A job has its own permissions, or else its
# workflow's.  Naming one permission sets each one not named to none, and
# read-all and write-all name every one.  A called job with neither takes
# what the call grants, which always passes.  A caller with neither passes on
# the repository's default, which this cannot see, so its calls are not
# checked.  A called job asking for read-all or write-all passes only a call
# that grants read-all or write-all, since granting every scope one by one is
# a list this does not keep.
#
# Needs mikefarah's yq 4, which GitHub's Ubuntu runners have.
set -euo pipefail

root=${1:-.}
findings=$(mktemp)
trap 'rm -f "$findings"' EXIT

# grant_at FILE PATH [JOB]: the permissions at PATH in FILE, where PATH may
# name the job through strenv(JOB).  Prints "unset", or "set" and then a
# "SCOPE LEVEL" line for each permission named, with SCOPE * for read-all
# and write-all.
grant_at() {
  local kind value where
  where="${1#"$root"/}: ${3:+job $3: }permissions:"
  kind=$(JOB=${3-} yq "$2 | type" "$1")
  case $kind in
    '!!null') echo unset ;;
    '!!str')
      value=$(JOB=${3-} yq "$2" "$1")
      case $value in
        read-all) printf 'set\n* read\n' ;;
        write-all) printf 'set\n* write\n' ;;
        *)
          echo "$where $value is not read-all, write-all or a map" >&2
          return 2
          ;;
      esac
      ;;
    '!!map')
      echo set
      JOB=${3-} yq "$2 | to_entries | .[] | .key + \" \" + .value" "$1"
      ;;
    *)
      echo "$where a $kind is not read-all, write-all or a map" >&2
      return 2
      ;;
  esac
}

# first GRANT...: the first GRANT that is set, or "unset".
first() {
  local grant
  for grant in "$@"; do
    case $grant in
      set*)
        printf '%s\n' "$grant"
        return
        ;;
    esac
  done
  echo unset
}

rank() {
  case $1 in
    write) echo 2 ;;
    read) echo 1 ;;
    *) echo 0 ;;
  esac
}

level() {
  case $1 in
    2) echo write ;;
    1) echo read ;;
    *) echo none ;;
  esac
}

# granted GRANT SCOPE: the rank of the level GRANT gives SCOPE.
granted() {
  local scope name best=0 n
  while read -r scope name; do
    case $scope in
      set) ;;
      '*' | "$2")
        n=$(rank "$name")
        if [ "$n" -gt "$best" ]; then best=$n; fi
        ;;
    esac
  done <<< "$1"
  echo "$best"
}

# Each value below is taken by a plain assignment before it is used, since
# errexit does not see a command that fails in a `for' list or in a
# substitution inside another command's arguments.
#
# check WORKFLOW INHERITED: each call WORKFLOW makes, where INHERITED is the
# grant WORKFLOW's own caller gives it, or "unset".
check() {
  local workflow=$1 inherited=$2 top jobs job target own grant called
  local called_top called_jobs called_job called_own request scope name
  local have ask gives
  top=$(grant_at "$workflow" .permissions)
  jobs=$(yq '.jobs | keys | .[]' "$workflow")
  for job in $jobs; do
    target=$(JOB=$job yq '.jobs[strenv(JOB)].uses // ""' "$workflow")
    case $target in
      ./.github/workflows/*) ;;
      *) continue ;;
    esac
    own=$(grant_at "$workflow" '.jobs[strenv(JOB)].permissions' "$job")
    grant=$(first "$own" "$top" "$inherited")
    called=$root/${target#./}
    case $grant in
      set*)
        called_top=$(grant_at "$called" .permissions)
        called_jobs=$(yq '.jobs | keys | .[]' "$called")
        for called_job in $called_jobs; do
          called_own=$(grant_at "$called" '.jobs[strenv(JOB)].permissions' "$called_job")
          request=$(first "$called_own" "$called_top")
          while read -r scope name; do
            case $scope in
              set | unset) continue ;;
            esac
            have=$(granted "$grant" "$scope")
            if [ "$(rank "$name")" -le "$have" ]; then continue; fi
            if [ "$scope" = '*' ]; then
              ask="$name-all"
              if [ "$have" -eq 0 ]; then
                gives='neither read-all nor write-all'
              else
                gives="$(level "$have")-all"
              fi
            else
              ask="$scope: $name"
              gives="$scope: $(level "$have")"
            fi
            echo "${workflow#"$root"/}: job $job calls ${target#./}, whose job $called_job asks for $ask; the call grants $gives" >> "$findings"
          done <<< "$request"
        done
        ;;
    esac
    check "$called" "$grant"
  done
}

for workflow in "$root"/.github/workflows/*.yml "$root"/.github/workflows/*.yaml; do
  [ -e "$workflow" ] || continue
  check "$workflow" unset
done

# A workflow both called and checked on its own reports a call twice.
if [ -s "$findings" ]; then
  sort -u "$findings"
  exit 1
fi
