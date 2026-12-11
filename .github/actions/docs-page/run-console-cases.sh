#!/usr/bin/env bash
# Checks how run-console.sh reads and runs console sessions, on pages
# written here, before any page's commands run.
set -euo pipefail

runner="$(cd "$(dirname "$0")" && pwd)/run-console.sh"
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
failures=0

fence='```'

# expect_reads NAME WANT: the page on standard input reads as WANT.
expect_reads() {
  local name=$1 want=$2 got
  cat > "$scratch/$name.md"
  got=$(bash "$runner" --list "$scratch/$name.md")
  if [ "$got" = "$want" ]; then
    echo "ok   $name"
  else
    printf 'FAIL %s\n  got:\n%s\n  want:\n%s\n' "$name" "$got" "$want"
    failures=$((failures + 1))
  fi
}

# expect_status NAME STATUS MESSAGE: running the page on standard input
# exits with STATUS, and its standard error holds MESSAGE.
expect_status() {
  local name=$1 want=$2 message=$3 status=0
  cat > "$scratch/$name.md"
  bash "$runner" "$scratch/$name.md" > /dev/null 2> "$scratch/$name.err" || status=$?
  if [ "$status" -eq "$want" ] && grep -qF -- "$message" "$scratch/$name.err"; then
    echo "ok   $name"
  else
    printf 'FAIL %s: status %s\n' "$name" "$status"
    sed 's/^/  /' "$scratch/$name.err"
    failures=$((failures + 1))
  fi
}

expect_reads output-follows-its-command "$(printf '%s\n' '$ one' 'first' 'second' '$ two')" <<EOF
${fence}console
\$ one
first
second
\$ two
${fence}
EOF

expect_reads only-console-blocks '$ run' <<EOF
${fence}sh
\$ not a command
${fence}
prose \$ not a command either
${fence}console
\$ run
${fence}
EOF

expect_reads a-blank-first-line-is-kept "$(printf '%s\n' '$ printf "\nx\n"' '' 'x')" <<EOF
${fence}console
\$ printf "\nx\n"

x
${fence}
EOF

expect_reads a-file-to-save "$(printf '%s\n' '= src/hello.txt' 'line one' '' 'line three' '$ cat src/hello.txt')" <<EOF
${fence}text file="src/hello.txt"
line one

line three
${fence}
${fence}console
\$ cat src/hello.txt
${fence}
EOF

expect_status a-saved-file-is-there-for-the-next-command 0 'steps ran as the page shows' <<EOF
${fence}console
\$ mkdir -p "$scratch/project" && cd "$scratch/project"
${fence}
${fence}c file="src/hello.c"
int main(void) { return 0; }
${fence}
${fence}console
\$ cat src/hello.c
int main(void) { return 0; }
${fence}
EOF

expect_status a-folder-carries-on 0 'steps ran as the page shows' <<EOF
${fence}console
\$ mkdir -p "$scratch/sub" && cd "$scratch/sub"
\$ basename "\$PWD"
sub
${fence}
EOF

expect_status output-that-differs 1 'where the page shows' <<EOF
${fence}console
\$ echo hello
goodbye
${fence}
EOF

expect_status a-failing-command 1 'exit status 3' <<EOF
${fence}console
\$ sh -c 'exit 3'
${fence}
EOF

expect_status a-page-variable-does-not-clobber-the-runner 0 'steps ran as the page shows' <<EOF
${fence}console
\$ page=x i=7 status=9
\$ echo ok
ok
${fence}
EOF

expect_status output-before-a-command 1 'before its first command' <<EOF
${fence}console
stray
\$ true
${fence}
EOF

expect_status an-unclosed-session 1 'is not closed' <<EOF
${fence}console
\$ true
EOF

if [ "$failures" -gt 0 ]; then
  echo "$failures case(s) failed" >&2
  exit 1
fi
