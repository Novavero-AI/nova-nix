#!/usr/bin/env bash
# Runs the console sessions a documentation page shows, in order, and fails
# when a command fails or prints other than the page says.
#
# A session is a fenced block tagged `console`.  A line starting with "$ "
# is a command; the lines after it, up to the next command or the end of
# the block, are what the command prints to standard output.  A command
# with no lines after it is checked only for its exit status.  A fenced
# block whose info string has file="PATH" is a file the reader saves: its
# lines are written to PATH, under the current folder, before the commands
# after it run.  Every step of the page runs in this one shell, so a change
# of folder or of a variable carries on to the next, as it does for a
# reader who types them.
#
# Before each command, PATH is what a new login shell sets it to, so a
# page that installs nova-nix and then tells the reader to open a new
# terminal works the same here: the installer puts nova-nix on PATH
# through the shell's startup files.  Standard error is shown and not
# compared, since progress and warnings there vary between runs.
#
# Usage: run-console.sh PAGE        run the page's sessions
#        run-console.sh --list PAGE print the steps as read, a file as
#                                   "= PATH" and its lines, and run nothing
set -euo pipefail

readonly rc_prompt='$ '
readonly rc_file_marker='= '
readonly rc_file_attribute='file="([^"]+)"'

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

read_page() {
  # prose, console (a session), file (a file to save) or other (a block
  # that is neither, skipped).
  local mode='prose' number=0 line info current=-1
  while IFS= read -r line || [ -n "$line" ]; do
    number=$((number + 1))
    if [ "$mode" = prose ]; then
      if [[ $line == '```'* ]]; then
        info=${line#'```'}
        if [[ $info =~ $rc_file_attribute ]]; then
          add_step file "$number" "${BASH_REMATCH[1]}"
          current=$((${#rc_kinds[@]} - 1))
          mode='file'
        elif [[ $info =~ ^console([[:space:]]|$) ]]; then
          current=-1
          mode='console'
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
          echo "$rc_page:$number: a console session line before its first command: $line" >&2
          exit 1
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
  PATH=$(bash -lc 'printf %s "$PATH"')
  export PATH
  echo "$rc_page:${rc_lines[rc_i]}: $rc_prompt${rc_commands[rc_i]}" >&2
  # The command runs in this shell, with errexit and pipefail off as in a
  # reader's shell, so its status is the status of what it ran.
  set +e +o pipefail
  eval "${rc_commands[rc_i]}" > "$rc_work/out"
  rc_status=$?
  set -e -o pipefail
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
