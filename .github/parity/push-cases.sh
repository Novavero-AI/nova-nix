#!/usr/bin/env bash
# Check that upstream Nix substitutes what `nova-nix push` writes to a
# file:// binary cache under the key that signed it, and refuses it under
# another, and that a path pushed on from another store keeps the
# signatures and the content address it carries there, and that a key
# whose second half is not its seed's public key signs the narinfos
# upstream's copy writes with it, while a key file upstream's copy refuses
# is refused in its words.
#
# nova-nix builds a derivation whose output references another's and pushes
# the two-path closure to a directory, once uncompressed and once with zstd,
# signed with a key that upstream's `nix-store --generate-binary-cache-key`
# makes for the run.  Each cache is then made read-only, as a reader without
# write access sees it: upstream's file:// store creates its directories in
# every cache it opens, and drops one where it cannot
# (LocalBinaryCacheStore::init in local-binary-cache-store.cc, and
# getDefaultSubstituters, in store-api.cc at 2.24.9 and in
# store-registration.cc at 2.36.0).  For each cache, upstream realises the
# output into a store of its own, with that directory as its one substituter
# and signatures required: first trusting a second key of the same name,
# under which it must ignore the substitute for want of a trusted signature
# (PathSubstitutionGoal's signature check in substitution-goal.cc), then
# trusting the signing key, under which the closure must become valid there
# with the bytes and references nova-nix built.
#
# Before that, a secret key that does not read must be refused by
# upstream's `nix key convert-secret-to-public` and by nova-nix's alike.
#
# NOVA_NIX_BIN names the executable under test; nix-store and nix come from
# PATH.  The secret keys stay in their files and are never printed.
#
# No set -e: each step's failure is reported with what it printed.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
for tool in nix-store nix; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs a real Nix to compare with, substitute with and copy with" >&2
    exit 1
  }
done

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it.  The scratch directory is spelled with
# its symlinks resolved: upstream refuses a store with a symlink among its
# ancestors (LocalStore's constructor in local-store.cc), and on macOS the
# temporary directory is below the symlink /var.
scratch=$(mktemp -d) || exit 1
trap 'chmod -R u+w "$scratch" 2>/dev/null; rm -rf "$scratch"' EXIT
scratch=$(cd "$scratch" && pwd -P) || exit 1

# Report a failed step with the log it left, and stop.
fail() {
  echo "FAIL  $1" >&2
  if [ -n "${2:-}" ] && [ -r "$2" ]; then sed 's/^/      /' "$2" >&2; fi
  exit 1
}

# Every upstream command runs on a store rooted in the scratch directory,
# whose files live under ROOT/nix/store (StoreReference::parse in
# store-reference.cc and LocalFSStoreConfig::realStoreDir in
# local-fs-store.hh), so neither the daemon nor its configured substituters
# take part.
upstreamRealise() {
  root=$1
  cache=$2
  publicKey=$3
  path=$4
  nix-store --store "$root" \
    --option substituters "file://$cache" \
    --option trusted-public-keys "$(cat "$publicKey")" \
    --option require-sigs true \
    --realise "/nix/store/$path"
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

# A secret key whose base64 holds a character outside it is refused by
# both with the same status, nothing on stdout, and the same reason, the
# last line on stderr.  The reason shows no character between its quotes:
# upstream formats the character with %c as an argument its error colours
# (base64Decode in util.cc at 2.24.9, base64::decode in base-n.cc at
# 2.36.0), which keeps the coloured argument's first character alone, the
# escape, and its logger drops that.  The trace above the reason names the
# key at 2.24.9 and no key at 2.34.9 and 2.36.0, so it is not compared.
# The arguments are the side's command.
keyRefusal() {
  printf 'k:AAAA@AAA' | "$@" key convert-secret-to-public 2>"$scratch/key-refusal.log"
  printf 'status %s\n' "$?"
  tail -n1 "$scratch/key-refusal.log"
}
upstreamRefusal=$(keyRefusal nix --extra-experimental-features nix-command)
case "$upstreamRefusal" in
*"invalid character in Base64 string"*) ;;
*) fail "upstream refused a key with a character outside base64 for another reason" "$scratch/key-refusal.log" ;;
esac
novaRefusal=$(keyRefusal "$novaBin")
[ "$novaRefusal" = "$upstreamRefusal" ] || {
  printf 'upstream:\n%s\nnova-nix:\n%s\n' "$upstreamRefusal" "$novaRefusal" >"$scratch/key-refusal.diff"
  fail "nova-nix and upstream refuse a key with a character outside base64 differently" "$scratch/key-refusal.diff"
}
printf '  ok    a key with a character outside base64 is refused alike\n\n'

# Two keys under one name, so the refusal under the second is the
# signature's and not the name's.
keyName=nova-nix-parity-1
mkdir "$scratch/keys"
for key in signing other; do
  nix-store --store "$scratch/keygen" --generate-binary-cache-key "$keyName" \
    "$scratch/keys/$key-secret" "$scratch/keys/$key-public" >"$scratch/keygen.log" 2>&1 ||
    fail "upstream generating the $key key" "$scratch/keygen.log"
done

# $out and ${dep} are the derivation's, not the shell's.
# shellcheck disable=SC2016
expr='let
  dep = derivation { name = "push-dep"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo dep > $out" ]; };
in derivation { name = "push-top"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo ${dep} > $out" ]; }'
novaStore=$scratch/nova
# No substituter is named, so nova-nix builds the derivations rather than
# looking for their outputs in the cache it names by default.
built=$(NIX_CONFIG='substituters =' "$novaBin" build --store "$novaStore" --no-out-link -I "nix=$repoRoot/data/nix" --expr "$expr" 2>"$scratch/build.log") ||
  fail "nova-nix build" "$scratch/build.log"
top=$(printf '%s\n' "$built" | tail -n1)
top=${top##*/}
case "$top" in
*-push-top) ;;
*) fail "nova-nix build printed '$top', not push-top's output" "$scratch/build.log" ;;
esac
set -- "$novaStore"/*-push-dep
[ "$#" -eq 1 ] && [ -e "$1" ] || fail "nova-nix's store holds no single push-dep output: $*"
dep=${1##*/}
echo "built:    $top, referencing $dep"
echo

for compression in none zstd; do
  cache=$scratch/cache-$compression
  "$novaBin" push --store "$novaStore" --cache "file://$cache" \
    --secret-key-file "$scratch/keys/signing-secret" --compression "$compression" "$top" \
    >"$scratch/push.out" 2>"$scratch/push.log" ||
    fail "nova-nix push --compression $compression" "$scratch/push.log"
  grep -qx 'pushed 2 path(s), 0 already cached' "$scratch/push.out" ||
    fail "nova-nix push --compression $compression pushed other than the two paths" "$scratch/push.out"
  grep -qx "Compression: $compression" "$cache/${top%%-*}.narinfo" ||
    fail "the narinfo of $top names another compression than $compression" "$cache/${top%%-*}.narinfo"
  chmod -R a-w "$cache"

  refused=$scratch/upstream-$compression-other
  if upstreamRealise "$refused" "$cache" "$scratch/keys/other-public" "$top" >"$scratch/refused.log" 2>&1; then
    fail "upstream substituted $top from the $compression cache trusting a key that did not sign it" "$scratch/refused.log"
  fi
  grep -q "as it's not signed by any of the keys in 'trusted-public-keys'" "$scratch/refused.log" ||
    fail "upstream refused the $compression cache under the other key for a reason other than its signature" "$scratch/refused.log"
  [ ! -e "$refused/nix/store/$top" ] ||
    fail "upstream left $top in its store after refusing the $compression cache"

  root=$scratch/upstream-$compression
  upstreamRealise "$root" "$cache" "$scratch/keys/signing-public" "$top" >"$scratch/realise.log" 2>&1 ||
    fail "upstream substituting $top from the $compression cache trusting the signing key" "$scratch/realise.log"
  nix-store --store "$root" --verify-path "/nix/store/$dep" "/nix/store/$top" >"$scratch/verify.log" 2>&1 ||
    fail "upstream verifying the paths substituted from the $compression cache" "$scratch/verify.log"
  for path in "$dep" "$top"; do
    cmp -s "$novaStore/$path" "$root/nix/store/$path" ||
      fail "$path substituted from the $compression cache differs from what nova-nix built"
  done
  references=$(nix-store --store "$root" --query --references "/nix/store/$top" 2>"$scratch/query.log") ||
    fail "upstream querying the references of $top" "$scratch/query.log"
  [ "$references" = "/nix/store/$dep" ] ||
    fail "upstream registered $top from the $compression cache with references '$references', not /nix/store/$dep"
  printf '  ok    %s: refused under another key, substituted under the signing key\n' "$compression"
done

# What a pushed narinfo keeps of its path, as upstream's copy keeps it
# (make_ref<NarInfo>(info) in binary-cache-store.cc, in
# BinaryCacheStore::addToStoreCommon at 2.24.9 and in uploadData at
# 2.36.0): the signatures the path carries and its content address.
# nova-nix substitutes the closure from the uncompressed cache into a
# second store, trusting the signing key, so the two paths carry that key's
# signatures there, writes a text beside them with builtins.toFile, which
# is content-addressed and carries no signature, and pushes all three to a
# cache signed with the other key.  Upstream, trusting the signing key
# alone, must substitute all three from it: the two by the signature they
# came with, which their narinfos keep beside the one the push adds, and
# the text by the content address its narinfo states
# (ValidPathInfo::checkSignatures in path-info.cc), the one key that signed
# that narinfo not being trusted.
secondStore=$scratch/nova-second
substituting=$(printf 'substituters = file://%s\ntrusted-public-keys = %s\n' \
  "$scratch/cache-none" "$(cat "$scratch/keys/signing-public")")
NIX_CONFIG=$substituting "$novaBin" build --store "$secondStore" --no-out-link -I "nix=$repoRoot/data/nix" --expr "$expr" \
  >"$scratch/second.out" 2>"$scratch/second.log" ||
  fail "nova-nix substituting $top into a second store" "$scratch/second.log"
noteExpr='derivation { name = "push-note-user"; system = builtins.currentSystem; builder = "/bin/sh"; note = builtins.toFile "push-note" "note\n"; }'
NIX_CONFIG='substituters =' "$novaBin" instantiate --store "$secondStore" -I "nix=$repoRoot/data/nix" --expr "$noteExpr" \
  >"$scratch/note.out" 2>"$scratch/note.log" ||
  fail "nova-nix writing the text to the second store" "$scratch/note.log"
set -- "$secondStore"/*-push-note
[ "$#" -eq 1 ] && [ -e "$1" ] || fail "nova-nix's second store holds no single push-note: $*"
note=${1##*/}

cache=$scratch/cache-carried
"$novaBin" push --store "$secondStore" --cache "file://$cache" \
  --secret-key-file "$scratch/keys/other-secret" "$top" "$note" \
  >"$scratch/push.out" 2>"$scratch/push.log" ||
  fail "nova-nix push from the second store" "$scratch/push.log"
grep -qx 'pushed 3 path(s), 0 already cached' "$scratch/push.out" ||
  fail "nova-nix push from the second store pushed other than the three paths" "$scratch/push.out"
chmod -R a-w "$cache"

root=$scratch/upstream-carried
upstreamRealise "$root" "$cache" "$scratch/keys/signing-public" "$top" >"$scratch/realise.log" 2>&1 ||
  fail "upstream substituting $top by the signature it was pushed with, from a cache another key signed" "$scratch/realise.log"
upstreamRealise "$root" "$cache" "$scratch/keys/signing-public" "$note" >"$scratch/realise.log" 2>&1 ||
  fail "upstream substituting $note by its content address, from a cache no trusted key signed" "$scratch/realise.log"
for path in "$dep" "$top" "$note"; do
  cmp -s "$secondStore/$path" "$root/nix/store/$path" ||
    fail "$path substituted from the cache pushed on differs from what nova-nix pushed"
done
printf '  ok    pushed on: substituted by the signatures and the content address the paths carried\n'

# The key a push signs with, read and used as upstream's binary cache store
# reads and uses the one its secret-key setting names (the BinaryCacheStore
# constructor in binary-cache-store.cc, LocalSigner in signer.cc and
# SecretKey::signDetached in local-keys.cc, at 2.36.0): the file read
# whole, its 64 bytes taken whatever the second half holds, and that half
# signed with as the public key, as libsodium signs.  A key whose seed is
# the other key's and whose second half is the signing key's public key
# signs the closure substituted into nova-nix's second store, pushed by
# nova-nix, and the closure upstream substituted from the uncompressed
# cache, copied by upstream's nix copy.  Each path carries the signing
# key's signature in both stores, so the narinfos written must be the
# same, byte for byte.  The key has a name of its own, which orders the
# two Sig lines alike in every release: 2.24.9 sorts them as text, and
# later releases by key name and then by the signature's bytes.  A file
# that holds no key, or a key of the wrong size, is refused with
# upstream's report and status before the cache is made.  (A file that
# cannot be read is refused in the words of 2.34.9 and 2.36.0, which
# 2.24.9 words otherwise, so it has no row here.)
printf '' >"$scratch/keys/empty-secret"
printf 'k:AAAA' >"$scratch/keys/short-secret"
for key in empty short; do
  keyFile=$scratch/keys/$key-secret
  "$novaBin" push --store "$secondStore" --cache "file://$scratch/cache-$key-nova" \
    --secret-key-file "$keyFile" "$top" >"$scratch/push.out" 2>"$scratch/push-$key.log"
  novaStatus=$?
  nix --extra-experimental-features nix-command copy --from "$scratch/upstream-none" \
    --to "file://$scratch/cache-$key-upstream?compression=none&secret-key=$keyFile" "/nix/store/$top" \
    >"$scratch/copy-$key.log" 2>&1
  upstreamStatus=$?
  [ "$novaStatus" -eq "$upstreamStatus" ] && [ "$novaStatus" -ne 0 ] ||
    fail "nova-nix push exited $novaStatus with the $key key file, and upstream's copy $upstreamStatus" "$scratch/push-$key.log"
  diff -u "$scratch/push-$key.log" "$scratch/copy-$key.log" >"$scratch/refusal.diff" 2>&1 ||
    fail "nova-nix refused the $key key file otherwise than upstream" "$scratch/refusal.diff"
  [ ! -e "$scratch/cache-$key-nova" ] ||
    fail "nova-nix made the cache before refusing the $key key file"
done
printf '  ok    key files: refused as upstream refuses them\n'

spliced=$scratch/keys/spliced-secret
{
  printf 'nova-nix-spliced-1:'
  {
    cut -d: -f2- "$scratch/keys/other-secret" | base64 -d | head -c 32
    cut -d: -f2- "$scratch/keys/signing-secret" | base64 -d | tail -c 32
  } | base64 | tr -d '\n'
} >"$spliced"

novaCache=$scratch/cache-spliced-nova
"$novaBin" push --store "$secondStore" --cache "file://$novaCache" \
  --secret-key-file "$spliced" "$top" \
  >"$scratch/push.out" 2>"$scratch/push.log" ||
  fail "nova-nix push signed with the spliced key" "$scratch/push.log"
upstreamCache=$scratch/cache-spliced-upstream
nix --extra-experimental-features nix-command copy --from "$scratch/upstream-none" \
  --to "file://$upstreamCache?compression=none&secret-key=$spliced" "/nix/store/$top" \
  >"$scratch/copy.log" 2>&1 ||
  fail "upstream copying $top to a cache signed with the spliced key" "$scratch/copy.log"
for path in "$dep" "$top"; do
  narInfo=${path%%-*}.narinfo
  diff -u "$novaCache/$narInfo" "$upstreamCache/$narInfo" >"$scratch/narinfo.diff" 2>&1 ||
    fail "the narinfo nova-nix wrote of $path with the spliced key differs from upstream's" "$scratch/narinfo.diff"
done
printf '  ok    spliced key: the narinfos upstream writes, byte for byte\n'
