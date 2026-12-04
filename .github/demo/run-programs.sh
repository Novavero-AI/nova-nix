#!/usr/bin/env bash
# Run each program a build installed with --version, or with --help when
# that fails, and show what it printed, so that a program that links but
# cannot start is seen here and not by whoever downloads it.
#
# The log shows each program's output, and the summary a table of the
# programs with their sizes and SHA-256 digests, which two builds of one
# package compare, and the first lines of what each printed.
#
# Usage: run-programs.sh BIN
#   BIN   the directory of the programs, a package's bin
# Optional environment:
#   GITHUB_STEP_SUMMARY   the file the table is appended to
# Exits 1 when BIN holds no program, or one answers neither flag.
set -euo pipefail

bin=${1:?the directory of the programs}
summary=${GITHUB_STEP_SUMMARY:-/dev/null}

# A program that has not answered by then is stopped.
readonly ANSWER_SECONDS=30
# The lines of a program's output the summary shows.
readonly SHOWN_LINES=12

shopt -s nullglob
programs=("$bin"/*.exe)
if [ "${#programs[@]}" -eq 0 ]; then
  echo "::error::$bin holds no .exe: the package builds no program"
  exit 1
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
rows="$work/rows"
outputs="$work/outputs"
failed=0

for program in "${programs[@]}"; do
  name=${program##*/}
  bytes=$(wc -c < "$program" | tr -d ' ')
  digest=$(sha256sum "$program" | cut -d ' ' -f 1)

  # Standard input is empty, so a program that reads it ends.  The last flag
  # tried is the one shown when neither works.
  for flag in --version --help; do
    status=0
    text=$(timeout "$ANSWER_SECONDS" "$program" "$flag" 2>&1 < /dev/null | tr -d '\r') || status=$?
    [ "$status" -ne 0 ] || break
  done

  echo "::group::$name $flag (exit status $status)"
  printf '%s\n' "$text"
  echo "::endgroup::"
  if [ "$status" -ne 0 ]; then
    echo "::error::$name answered neither --version nor --help with exit status 0"
    failed=1
  fi

  printf "| \`%s\` | %s | \`%s\` | \`%s\` (exit status %d) |\n" \
    "$name" "$(awk -v bytes="$bytes" 'BEGIN { printf "%.2f MiB (%d bytes)", bytes / 1048576, bytes }')" \
    "$digest" "$flag" "$status" >> "$rows"
  {
    printf "\`%s %s\`\n\n\`\`\`\`text\n" "$name" "$flag"
    printf '%s\n' "$text" | awk -v max="$SHOWN_LINES" '
      NR <= max { print }
      END { if (NR > max) printf "... (%d more lines)\n", NR - max }
    '
    printf "\`\`\`\`\n\n"
  } >> "$outputs"
done

{
  echo '| Program | Size | SHA-256 | Answered |'
  echo '| --- | --- | --- | --- |'
  cat "$rows"
  echo
  cat "$outputs"
} >> "$summary"

exit "$failed"
