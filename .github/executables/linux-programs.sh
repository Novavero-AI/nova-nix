#!/usr/bin/env bash
# Put the programs a Linux release carries for its sandbox into a tree
# stage.sh laid out, in libexec/nova-nix/, where nova-nix finds each and
# uses it by default:
#
#   sh          a static busybox, which a sandboxed build sees as /bin/sh, as
#               it sees no program of the host's
#   pasta       passt's pasta, which connects a sandboxed fixed-output build
#               to the network from a network namespace of its own
#   pasta.avx2  the pasta built for a processor with AVX2, which pasta runs
#               in its own place there, from the directory it is in
#
# They are Ubuntu's busybox-static and passt, which this installs.  The
# release carries the source of each (publish.yml).
#
# Usage: .github/executables/linux-programs.sh DEST
#   DEST   the directory stage.sh laid the tree out in
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 DEST" >&2
  exit 2
fi
libexec=$1/libexec/nova-nix

sudo apt-get update -qq
sudo apt-get install -y -qq --no-install-recommends busybox-static passt
shell=$(command -v busybox)
pasta=$(command -v pasta)
file -L "$shell" | grep -q 'statically linked' || {
  echo "::error::$shell is not statically linked" >&2
  exit 1
}
mkdir -p "$libexec"
cp -L "$shell" "$libexec/sh"
cp -L "$pasta" "$libexec/pasta"
cp -L "$pasta.avx2" "$libexec/pasta.avx2"
