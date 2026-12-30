#!/usr/bin/env bash
# Fetch upstream Nix's derivation fixtures into a directory, for the tests
# that read them (NOVA_NIX_TEST_DERIVATION_DIR names the directory).
#
# The fixtures are LGPL-2.1, so they are fetched rather than kept here, at
# the commit of tag 2.35.4, whose derivations nova-nix's tests were written
# against.  Each file is held to the git blob id that commit's tree gives
# it, so a download that is not that file fails here and not in a test.
#
# Upstream links each .drv of ia/ and ca/ under src/libstore-tests/data to
# the file under tests/functional, and a link does not check out on every
# OS, so each file is fetched from where it is.  The directory has the
# layout the tests read: the .drv beside the JSON that is its golden.
#
# Usage: .github/nix-fixtures/fetch-derivations.sh DEST
#   DEST   the directory to put the fixtures in, which must not exist
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
dest=$1

readonly NIX_COMMIT=21286d605815196c3fff1960550ab08700fc4e6f
readonly RAW=https://raw.githubusercontent.com/NixOS/nix/$NIX_COMMIT
readonly DATA=src/libstore-tests/data/derivation
readonly FUNCTIONAL=tests/functional/derivation

if [ -e "$dest" ]; then
  echo "::error::$dest exists, so the fixtures would be mixed with what is there" >&2
  exit 1
fi

# fetch SOURCE TARGET BLOB: upstream's SOURCE, which is a path in its
# repository, as TARGET in the directory, once git hashes it, as a blob and
# with no filter changing its line endings, to BLOB.
#
# curl waits a second before its first retry and twice as long before each
# later one, so eight retries wait four minutes in all, to outlast a rate
# limit.  On its own --retry leaves out a connection that is reset.
fetch() {
  local got
  mkdir -p "$dest/$(dirname "$2")"
  curl --fail --silent --show-error --location --retry 8 --retry-all-errors --output "$dest/$2" "$RAW/$1"
  got=$(git hash-object --no-filters "$dest/$2")
  if [ "$got" != "$3" ]; then
    echo "::error::$1 at $NIX_COMMIT is git blob $got, and upstream's tree has $3" >&2
    exit 1
  fi
}

# The directory each file is in, its name here and its blob id upstream.
while read -r where target blob; do
  case $where in
    data) fetch "$DATA/$target" "$target" "$blob" ;;
    functional) fetch "$FUNCTIONAL/$target" "$target" "$blob" ;;
  esac
done <<'FILES'
data simple-derivation.drv bda74ad25c01ea3c9609f46ec4c2d57c15b8bc83
data simple-derivation.json 04129a096e0163a4b3e505148bf10ed687f9fc8c
data ia/advanced-attributes.json e2de9431b4b26aec2ef755e87837895f88bdf30b
data ia/advanced-attributes-defaults.json 898762123a3ffe0a8dcb40bc6af1afe265d66249
data ia/advanced-attributes-structured-attrs.json bbd68e08705a8eb0998ebfe8475a5eb8719ff185
data ia/advanced-attributes-structured-attrs-defaults.json c51095986d4acd0a28736be33aae09d1b6ac77be
functional ia/advanced-attributes.drv 4bc7320f5730957efd2710b3964bde6426b10658
functional ia/advanced-attributes-defaults.drv 391c6ab807c756a00d0d19f234cefc6b4d9d12b5
functional ia/advanced-attributes-structured-attrs.drv 0aa82e636f8a337b26eb9b557e235cacb3e39a07
functional ia/advanced-attributes-structured-attrs-defaults.drv 9dd4020571c465f410d65dd3db0117e565299987
functional ca/advanced-attributes.drv ee5968cdcedb01240f330f941d0667eaff27c62b
functional ca/advanced-attributes-defaults.drv 2c81609639b23b5255c4759325982db3ebe9fa8f
FILES
echo "upstream's derivation fixtures are in $dest"
