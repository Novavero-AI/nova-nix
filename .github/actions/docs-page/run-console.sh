#!/usr/bin/env bash
# Runs the console sessions a documentation page shows, in order, and fails
# when a command fails or prints other than the page says.
#
# A session is a fenced block tagged `console`.  A line starting with "$ "
# is a command; the lines after it, up to the next command or the end of
# the block, are what the command prints to standard output.  A command
# with no lines after it is checked only for its exit status.  A fenced
# block whose info string has file="PATH" is a file the reader saves: its
# lines are written to PATH, a relative path under the current folder,
# before the commands after it run.  Every step of the page runs in this
# one shell, so a change of folder or of a variable carries on to the next,
# as it does for a reader who types them.
#
# Only fences of three backticks at the start of a line are read.  A fence
# Markdown also renders (indented, of tildes, or of four backticks or more)
# is refused, so no session on the page goes unrun.
#
# Before each command, PATH is what a new login shell sets it to, from a
# clean environment and the user's startup files (zsh's on macOS, bash's
# elsewhere), so a page that installs nova-nix and then tells the reader to
# open a new terminal works the same here.  Standard error is shown and not
# compared, since progress and warnings there vary between runs.
#
# When RC_DONE_FILE is set, the file it names is created once every step
# has run, so a caller can tell a finished run from one a page's `exit`
# ended early.
#
# Usage: run-console.sh PAGE        run the page's steps
#        run-console.sh --list PAGE print the steps as read, a file as
#                                   "= PATH" and its lines, and run nothing
set -euo pipefail

readonly rc_prompt='$ '
readonly rc_file_marker='= '
readonly rc_file_attribute='(^|[[:space:]])file="([^"]+)"'

usage() {
  echo "usage: $0 [--list] PAGE" >&2
  exit 2
}

rc_list=0
case "${1:-}" in
  --list) rc_list=1; shift ;;
  -*) usage ;;
esac
[ "$#" -eq 1 ] || usage
readonly rc_page=$1

# The steps, as parallel arrays: each one's kind (command or file), the
# line it starts on, the command or the file's path, the lines the command
# prints or the file holds (joined with newlines) and how many lines that
# is.  The script's own names start with rc_, so that a page's commands,
# which run in this shell, do not overwrite them.
rc_kinds=()
rc_lines=()
rc_commands=()
rc_expected=()
rc_counts=()

# add_step KIND LINE TEXT: a new step with no lines yet.
add_step() {
  rc_kinds+=("$1")
  rc_lines+=("$2")
  rc_commands+=("$3")
  rc_expected+=("")
  rc_counts+=(0)
}

# add_line INDEX LINE: one more line for the step at INDEX.
add_line() {
  if [ "${rc_counts[$1]}" -gt 0 ]; then
    rc_expected[$1]+=$'\n'
  fi
  rc_expected[$1]+=$2
  rc_counts[$1]=$((rc_counts[$1] + 1))
}

# refuse LINE MESSAGE: stop, naming the page and the line.
refuse() {
  echo "$rc_page:$1: $2" >&2
  exit 1
}

read_page() {
  # prose, console (a session), file (a file to save) or other (a block
  # that is neither, skipped).
  local mode='prose' number=0 line info language path current=-1
  while IFS= read -r line || [ -n "$line" ]; do
    number=$((number + 1))
    line=${line%$'\r'}
    if [ "$mode" = prose ]; then
      if [[ $line =~ ^[[:space:]]*(\`\`\`|~~~) ]]; then
        if ! [[ $line =~ ^\`\`\`([^\`].*)?$ ]]; then
          refuse "$number" "a fence this runner does not read (indented, of tildes or of four backticks or more): $line"
        fi
        info=${line#'```'}
        info=${info#"${info%%[![:space:]]*}"}
        language=${info%%[[:space:]]*}
        if [[ $info =~ $rc_file_attribute ]]; then
          path=${BASH_REMATCH[2]}
          if [[ $path == /* || $path == '~'* || /$path/ == */../* ]]; then
            refuse "$number" "a file to save is a relative path under the current folder: $path"
          fi
          add_step file "$number" "$path"
          current=$((${#rc_kinds[@]} - 1))
          mode='file'
        elif [ "$language" = console ]; then
          current=-1
          mode='console'
        elif [ "$(printf '%s' "$language" | tr '[:upper:]' '[:lower:]')" = console ]; then
          refuse "$number" "a console session is tagged console, in lower case: $line"
        else
          mode='other'
        fi
      fi
      continue
    fi
    if [[ $line =~ ^\`\`\`[[:space:]]*$ ]]; then
      mode='prose'
      current=-1
      continue
    fi
    case $mode in
      file) add_line "$current" "$line" ;;
      console)
        if [[ $line == "$rc_prompt"* ]]; then
          add_step command "$number" "${line#"$rc_prompt"}"
          current=$((${#rc_kinds[@]} - 1))
        elif [ "$current" -ge 0 ]; then
          add_line "$current" "$line"
        else
          refuse "$number" "a console session line before its first command: $line"
        fi
        ;;
    esac
  done < "$rc_page"
  if [ "$mode" != prose ]; then
    echo "$rc_page: a fenced block is not closed" >&2
    exit 1
  fi
}

# Each line of standard input with trailing whitespace removed.
trim_lines() {
  sed -e 's/[[:space:]]*$//'
}

# The PATH a new login shell sets, from a clean environment: zsh's startup
# files on macOS, where zsh is the login shell, and bash's elsewhere.  The
# value is read from a marked line, so a startup file that prints does not
# change it.
login_path() {
  local shell=bash line
  if [ "$(uname -s)" = Darwin ] && command -v zsh > /dev/null; then shell=zsh; fi
  # shellcheck disable=SC2016 # $PATH expands in the login shell, not here.
  line=$(env -i HOME="$HOME" USER="${USER:-}" LOGNAME="${LOGNAME:-}" \
    "$shell" -lc 'printf "\nRC_PATH=%s\n" "$PATH"' | grep '^RC_PATH=' | tail -n 1)
  [ -n "$line" ] || { echo "$rc_page: a login $shell gave no PATH" >&2; exit 1; }
  printf '%s' "${line#RC_PATH=}"
}

read_page

if [ "$rc_list" -eq 1 ]; then
  for rc_i in "${!rc_kinds[@]}"; do
    if [ "${rc_kinds[rc_i]}" = file ]; then
      printf '%s%s\n' "$rc_file_marker" "${rc_commands[rc_i]}"
    else
      printf '%s%s\n' "$rc_prompt" "${rc_commands[rc_i]}"
    fi
    if [ "${rc_counts[rc_i]}" -gt 0 ]; then printf '%s\n' "${rc_expected[rc_i]}"; fi
  done
  exit 0
fi

rc_command_count=0
for rc_kind in "${rc_kinds[@]}"; do
  if [ "$rc_kind" = command ]; then rc_command_count=$((rc_command_count + 1)); fi
done
if [ "$rc_command_count" -eq 0 ]; then
  echo "$rc_page: no console session to run" >&2
  exit 1
fi

rc_work=$(mktemp -d)
trap 'rm -rf "$rc_work"' EXIT

for rc_i in "${!rc_kinds[@]}"; do
  if [ "${rc_kinds[rc_i]}" = file ]; then
    mkdir -p "$(dirname -- "${rc_commands[rc_i]}")"
    if [ "${rc_counts[rc_i]}" -gt 0 ]; then
      printf '%s\n' "${rc_expected[rc_i]}" > "${rc_commands[rc_i]}"
    else
      : > "${rc_commands[rc_i]}"
    fi
    echo "$rc_page:${rc_lines[rc_i]}: saved ${rc_commands[rc_i]}" >&2
    continue
  fi
  PATH=$(login_path)
  export PATH
  echo "$rc_page:${rc_lines[rc_i]}: $rc_prompt${rc_commands[rc_i]}" >&2
  # The command runs in this shell with errexit, nounset and pipefail off,
  # as in a reader's shell, so its status is the status of what it ran.
  set +eu +o pipefail
  eval "${rc_commands[rc_i]}" > "$rc_work/out"
  rc_status=$?
  set -eu -o pipefail
  cat "$rc_work/out" >&2
  if [ "$rc_status" -ne 0 ]; then
    echo "$rc_page:${rc_lines[rc_i]}: exit status $rc_status from: ${rc_commands[rc_i]}" >&2
    exit 1
  fi
  if [ "${rc_counts[rc_i]}" -gt 0 ]; then
    rc_want=$(printf '%s\n' "${rc_expected[rc_i]}" | trim_lines)
    rc_got=$(trim_lines < "$rc_work/out")
    if [ "$rc_got" != "$rc_want" ]; then
      printf '%s:%s: %s printed\n%s\nwhere the page shows\n%s\n' \
        "$rc_page" "${rc_lines[rc_i]}" "${rc_commands[rc_i]}" "$rc_got" "$rc_want" >&2
      exit 1
    fi
  fi
done
echo "$rc_page: ${#rc_kinds[@]} steps ran as the page shows" >&2
if [ -n "${RC_DONE_FILE:-}" ]; then : > "$RC_DONE_FILE"; fi
