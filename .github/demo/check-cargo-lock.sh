#!/usr/bin/env bash
# Refuse a project that pkgs/windows' buildRustPackage cannot build, and
# name the crates it may build poorly, before the long build starts.
#
# buildRustPackage builds against the crates a Cargo.lock names, each
# fetched from crates.io at the checksum the lock records, so it refuses a
# project with no Cargo.lock and a lock that names a crate from anywhere
# else: a git dependency or a crate from another registry has no checksum in
# the lock.  Compiling C is not supported on Windows yet, and a lock that
# names the cc crate or a -sys crate may need it.  That is reported and the
# build goes on, because a lock also names the crates of optional features
# and of other targets, which a build does not compile.
#
# Usage: check-cargo-lock.sh LOCK
#   LOCK   the project's Cargo.lock
# Optional environment:
#   GITHUB_STEP_SUMMARY   the file a note or a refusal is appended to
# Exits 1 when the project is refused.
set -euo pipefail

lock=${1:?the Cargo.lock to check}
summary=${GITHUB_STEP_SUMMARY:-/dev/null}

readonly CRATES_IO='registry+https://github.com/rust-lang/crates.io-index'
# The -sys crates that declare an operating system's interface in Rust and
# compile no C, each between spaces.  Almost every project names some of
# them, as the crates that reach the Windows API, Linux system calls or the
# browser do.
readonly RUST_ONLY_SYS=' windows-sys linux-raw-sys js-sys web-sys core-foundation-sys dirs-sys '
# The most crates one message names.
readonly LISTED=10

# refuse MESSAGE: report MESSAGE as the reason, and stop.
refuse() {
  echo "::error::$1"
  printf '> [!CAUTION]\n> **Refused.** %s\n\n' "$1" >> "$summary"
  exit 1
}

# The first LISTED of the lines on stdin, ready for a sentence.
list() {
  awk -v max="$LISTED" '
    NR <= max { printf "%s%s", sep, $0; sep = ", " }
    END { if (NR > max) printf ", and %d more", NR - max }
  '
}

[ -f "$lock" ] || refuse "The project has no Cargo.lock at its root. buildRustPackage builds against the crates a Cargo.lock names, so the project has to commit one."

# One line for each package: its name, version and source, which is empty
# for the workspace's own crates.  A lock written on Windows ends its lines
# with a carriage return.
packages=$(awk '
  function flush() {
    if (name != "") printf "%s\t%s\t%s\n", name, version, source
    name = version = source = ""
  }
  /^\[/ { flush() }
  /^name = / { name = $3 }
  /^version = / { version = $3 }
  /^source = / { source = $3 }
  END { flush() }
' "$lock" | tr -d '"\r')

outside=$(printf '%s\n' "$packages" | awk -F'\t' -v crates_io="$CRATES_IO" '
  $3 != "" && $3 != crates_io { print $1 " " $2 " (" $3 ")" }
')
if [ -n "$outside" ]; then
  refuse "Cargo.lock names crates from outside crates.io, git dependencies or another registry: $(printf '%s\n' "$outside" | list). importCargoLock fetches each crate from crates.io at the checksum the lock records, and these have none."
fi

# A crate's name is written with either separator, and cargo treats them as
# one.
c_crates=$(printf '%s\n' "$packages" | awk -F'\t' -v rust_only="$RUST_ONLY_SYS" '
  { name = $1; gsub(/_/, "-", name) }
  name == "cc" || (name ~ /-sys$/ && index(rust_only, " " name " ") == 0) { print $1 }
' | sort -u)
if [ -n "$c_crates" ]; then
  named=$(printf '%s\n' "$c_crates" | list)
  note="Cargo.lock names crates that can compile C: $named. Crates that compile C are not supported on Windows yet. A lock also names the crates of optional features and of other targets, which a build does not compile, so the build is tried all the same."
  echo "::notice::$note"
  printf '> [!NOTE]\n> %s\n\n' "$note" >> "$summary"
fi

echo "Cargo.lock: $(printf '%s\n' "$packages" | wc -l | tr -d ' ') packages, every dependency from crates.io"
