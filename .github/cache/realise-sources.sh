#!/usr/bin/env bash
# Realise every source in one of pkgs/windows' lists of sources, taking each
# from the public cache, before a job builds anything.
#
# A source the cache holds is downloaded from it.  One it lacks, as a pull
# request's new source is until a push to main publishes it, is fetched from
# its upstream host.  A cache that cannot be asked fails the job: nova-nix
# stops at a failed query unless told to fall back, and nothing here tells
# it to, so an outage of the cache is never made up for with downloads from
# the upstream hosts.
#
# A job's builds after this find every source already in the store.  They
# name no substituter and substitute nothing, so they build what they are
# there to build, unless the job names one for them, as the ladder's stage
# jobs do (name-substituters.sh).
#
# `nova-nix build` takes one derivation, so a list is realised an element at
# a time.
# pkgs/windows/sources.nix is every source the package set fetches, and
# pkgs/windows/ladder-sources.nix leaves out the Rust toolchain's archives
# and the sources of the programs built with it, their own archives and
# their crates, so that the stores the ladder's stages hand on do not carry
# them.
#
# Usage: realise-sources.sh NOVA_NIX LIST [BUILD-ARGUMENT ...]
#   NOVA_NIX         the nova-nix executable
#   LIST             the file of sources, from the repository root
#   BUILD-ARGUMENT   passed to each `nova-nix build`, as --store DIR is
# Required environment:
#   CACHE_URL          the cache's address
#   CACHE_PUBLIC_KEY   the key the cache signs with
set -euo pipefail

nova_nix=${1:?the nova-nix executable}
list=${2:?the file of sources}
shift 2
: "${CACHE_URL:?}" "${CACHE_PUBLIC_KEY:?}"

readonly SOURCES="import ./$list"

# The executable ends its lines as the platform does.
count=$("$nova_nix" eval --expr "builtins.length ($SOURCES)" | tr -d '\r')

for ((index = 0; index < count; index++)); do
  "$nova_nix" build --expr "builtins.elemAt ($SOURCES) $index" \
    --substituter "$CACHE_URL" --trusted-key "$CACHE_PUBLIC_KEY" "$@" > /dev/null
done
echo "realised $count sources"
