#!/usr/bin/env bash
# Decide whether a change is light or full from the files it changes, by
# the globs in light-paths.txt.
#
# A line of the glob file is a glob that makes a path light, or, opening
# with !, a glob that excludes a path from the light ones.  A path is light
# when a glob of the first kind matches it and none of the second kind
# does, whatever the order of the lines.
#
# Prints one tier:
#   light   the change has at least one changed file, and every changed
#           file is light
#   full    any other change, including a change with no changed file at
#           all: light rests on the list, and an empty list is also what a
#           diff that went wrong looks like
#
# Each path is printed on stderr with its class, quoted as the shell would
# so that a newline in a name stays on one line, and the job log shows what
# decided the tier.  A glob file that cannot be read or holds no glob that
# makes a path light, a ! with no glob after it, and a glob with a
# character it does not translate, are errors: the script prints nothing
# and exits non-zero.  The Tier job then fails with no tier, which runs
# every job, and Ladder (mode) fails.
#
# Usage: classify.sh [GLOBS] < PATHS
#   GLOBS   the file of globs, light-paths.txt beside this script by default
#   PATHS   the changed files, each ended by a NUL, as changed-paths.sh
#           prints them
#
# Portable to bash 3.2, which is what macOS ships.
set -euo pipefail

# Bytes, not characters: a path is matched the same on macOS and on the
# runner, in whatever locale each runs, and a name that is no valid text
# matches like any other.
export LC_ALL=C

if [ $# -gt 1 ]; then
  echo "usage: classify.sh [GLOBS] < PATHS" >&2
  exit 1
fi

default_globs=$(dirname "${BASH_SOURCE[0]}")/light-paths.txt
globs=${1:-$default_globs}

# regex_of GLOB: GLOB as an extended regular expression that matches a whole
# path.  * is any characters within one path segment, that is any but /, and
# ** is any characters across segments, / included.  The / that a glob
# spells must be in the path, so a/**/b matches a/x/b and not a/b.  A
# letter, a digit, _, - and / stand for themselves and . is escaped; any
# other character is refused, so that a regular expression's own syntax
# never reaches the pattern from the file.
regex_of() {
  local glob=$1 regex='' char
  while [ -n "$glob" ]; do
    char=${glob:0:1}
    case $char in
      '*')
        if [ "${glob:1:1}" = '*' ]; then
          regex="${regex}.*"
          glob=${glob:2}
        else
          regex="${regex}[^/]*"
          glob=${glob:1}
        fi
        ;;
      '.')
        regex="${regex}\\."
        glob=${glob:1}
        ;;
      [[:alnum:]_/-])
        regex="${regex}${char}"
        glob=${glob:1}
        ;;
      *)
        echo "classify.sh: a glob holds '$char', which is no part of a glob here" >&2
        return 1
        ;;
    esac
  done
  printf '^%s$' "$regex"
}

if [ ! -r "$globs" ]; then
  echo "classify.sh: cannot read $globs" >&2
  exit 1
fi

regexes=()
excluded=()
# The second test keeps a last line that no newline ends.
while IFS= read -r line || [ -n "$line" ]; do
  case $line in
    '' | '#'*) continue ;;
    '!')
      echo "classify.sh: a ! in $globs has no glob after it" >&2
      exit 1
      ;;
    '!'*)
      regex=$(regex_of "${line#!}")
      excluded+=("$regex")
      ;;
    *)
      regex=$(regex_of "$line")
      regexes+=("$regex")
      ;;
  esac
done < "$globs"

if [ "${#regexes[@]}" -eq 0 ]; then
  echo "classify.sh: $globs holds no glob that makes a path light" >&2
  exit 1
fi

# matches_any PATH REGEX...: whether PATH matches one of the regular
# expressions.
matches_any() {
  local path=$1 regex
  shift
  for regex in "$@"; do
    if [[ $path =~ $regex ]]; then
      return 0
    fi
  done
  return 1
}

paths=0
light=0
# The second test keeps a last path that no NUL ends.
while IFS= read -r -d '' path || [ -n "$path" ]; do
  class=full
  note=''
  # An empty list expands to nothing, which bash 3.2 under set -u reads as
  # an unset variable unless the expansion is guarded.
  if matches_any "$path" ${excluded[@]+"${excluded[@]}"}; then
    note=' (excluded)'
  elif matches_any "$path" "${regexes[@]}"; then
    class=light
  fi
  printf '%-6s %q%s\n' "$class" "$path" "$note" >&2
  paths=$((paths + 1))
  if [ "$class" = light ]; then
    light=$((light + 1))
  fi
done

if [ "$paths" -gt 0 ] && [ "$light" -eq "$paths" ]; then
  echo light
else
  echo full
fi
