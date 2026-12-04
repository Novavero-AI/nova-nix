#!/usr/bin/env bash
# Shows ancestor-cargo-config.sh refusing each place a cargo configuration
# file can sit above a build's directory, and passing a directory with none,
# so that a check that cannot fail does not stand as one that passes.
#
# Where cygpath exists, as on a Windows runner, each case is run again with
# the directory spelled with backslashes.  A build passes its directory with
# forward slashes, which the stdenv's setup.sh respells NIX_BUILD_TOP into,
# so the second run covers the check's own respelling of a Windows path.
# The cases work in a temporary directory, so they stand only where no
# cargo configuration file sits above that directory, which the first
# check here fails on.
#
# Usage: ancestor-cargo-config-cases.sh
set -uo pipefail

check=$(dirname "${BASH_SOURCE[0]}")/ancestor-cargo-config.sh
root=$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/ancestor-cargo-config.XXXXXX")
# A Windows path with forward slashes, which is how the check spells the
# files it names.
if command -v cygpath > /dev/null; then
  root=$(cygpath -m "$root")
fi
trap 'rm -rf "$root"' EXIT
failed=0

if ! sh "$check" "$root"; then
  echo "not ok  the temporary directory $root has a cargo configuration file above it, so these cases cannot run here"
  exit 1
fi

# expect NAME STATUS FILE DIRECTORY: the check on DIRECTORY exits with STATUS
# and, when FILE is not empty, names FILE on its standard error.
expect() {
  local name=$1 want=$2 file=$3 directory=$4 got=0 output
  output=$(sh "$check" "$directory" 2>&1) || got=$?
  if [ "$got" != "$want" ]; then
    echo "not ok  $name: exited $got, wanted $want"
    failed=1
  elif [ -n "$file" ] && ! grep -qF -- "$file" <<<"$output"; then
    echo "not ok  $name: did not name $file; it said: $output"
    failed=1
  else
    echo "ok      $name"
  fi
}

# refuses NAME ARGUMENT...: the check, given ARGUMENT... and so no
# directory, exits with a status other than 0 and says what it lacks.  The
# status is the shell's own, which differs between shells.
refuses() {
  local name=$1 got=0 output
  shift
  output=$(sh "$check" "$@" 2>&1) || got=$?
  if [ "$got" = 0 ]; then
    echo "not ok  $name: exited 0"
    failed=1
  elif ! grep -qF -- "the build directory" <<<"$output"; then
    echo "not ok  $name: did not say what it lacks; it said: $output"
    failed=1
  else
    echo "ok      $name"
  fi
}

# one NAME STATUS FILE DIRECTORY: expect, then again with DIRECTORY and FILE
# as Windows paths where cygpath exists.
one() {
  expect "$1" "$2" "$3" "$4"
  if command -v cygpath > /dev/null; then
    expect "$1, as a Windows path" "$2" "${3:+$(cygpath -m "$3")}" "$(cygpath -w "$4")"
  fi
}

build=$root/a/b/builds/hash
mkdir -p "$build/.cargo"
touch "$build/.cargo/config.toml"

one "no file above the directory" 0 "" "$build"

mkdir -p "$root/a/.cargo"
touch "$root/a/.cargo/config.toml"
one "a config.toml several directories above" 1 "$root/a/.cargo/config.toml" "$build"
rm "$root/a/.cargo/config.toml"

touch "$root/a/.cargo/config"
one "a config without the extension" 1 "$root/a/.cargo/config" "$build"
rm "$root/a/.cargo/config"

mkdir -p "$root/a/b/builds/.cargo"
touch "$root/a/b/builds/.cargo/config.toml"
one "a config.toml in the directory's parent" 1 "$root/a/b/builds/.cargo/config.toml" "$build"
rm "$root/a/b/builds/.cargo/config.toml"

mkdir -p "$root/.cargo"
touch "$root/.cargo/config.toml" "$root/a/.cargo/config.toml"
one "every file above, each named" 1 "$root/a/.cargo/config.toml" "$build"
expect "every file above, the highest one named" 1 "$root/.cargo/config.toml" "$build"

# The directory's own .cargo is the build's and is not above it.
rm "$root/.cargo/config.toml" "$root/a/.cargo/config.toml"
one "the directory's own .cargo/config.toml alone" 0 "" "$build"

refuses "no directory"
refuses "an empty directory" ""

exit "$failed"
