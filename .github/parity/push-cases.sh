#!/usr/bin/env bash
# Check that upstream Nix substitutes what `nova-nix push` writes to a
# file:// binary cache under the key that signed it, and refuses it under
# another, that a path pushed on from another store keeps the
# signatures and the content address it carries there, that a key whose
# second half is not its seed's public key signs the narinfos upstream's
# copy writes with it, while a key file upstream's copy refuses is refused
# in its words, that nova-nix refuses in upstream's words to substitute
# from the cache under a trusted key that does not read, or from a copy
# whose narinfo has a Sig line that does not read, that a path made valid
# on its own from a copy where the NAR of a path it references does not
# read is refused by both in upstream's words and status, from 2.34.0,
# and that a substitute that fails at one cache and arrives from the next
# is told of in the lines upstream prints.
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
# Last, so that a refusal in other words stops none of the rows before
# it, a secret key that does not read must be refused by upstream's
# `nix key convert-secret-to-public` and by nova-nix's alike.
#
# NOVA_NIX_BIN names the executable under test; nix-store, nix-instantiate
# and nix come from PATH.  The secret keys stay in their files and are never
# printed.
#
# No set -e: each step's failure is reported with what it printed.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
repoRoot=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
for tool in nix-store nix-instantiate nix; do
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

# What upstream refuses to substitute from, nova-nix refuses in upstream's
# words.  A trusted-public-keys entry that does not read fails the
# substitution as the keys are read, before any signature is counted
# (getDefaultPublicKeys in keys.cc), and names no cache: one of the wrong
# size with the reason alone, and one that is not a name, a colon and
# base64 with the trace upstream adds as it decodes it, its spelling shown
# (Key::Key in local-keys.cc).  2.24.9 shows the spelling after the colon
# and names the key, so that row is from 2.34.0.  A narinfo whose Sig line
# does not read as a signature is refused by upstream's narinfo parser
# from 2.34.0 (NarInfo::NarInfo in nar-info.cc), which fails the query of
# its cache, so with that cache alone and no fallback the substitution
# fails, and both say the parser's words alone.
# With a cache after it that holds the path, both report the failure and
# substitute from that cache, as upstream's substitution goal asks its
# next substituter after a failed query (PathSubstitutionGoal::init in
# build/substitution-goal.cc).  2.24.9 keeps a Sig line unread, and
# substitutes from the first.
upstreamVersion=$(nix-store --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# nova-nix building the closure from the caches given, as the substituters
# setting spells them, trusting the key given, into a store of its own,
# its standard error in the log given.
novaSubstitute() {
  NIX_CONFIG=$(printf 'substituters = %s\ntrusted-public-keys = %s\n' "$1" "$2") \
    "$novaBin" build --store "$3" --no-out-link -I "nix=$repoRoot/data/nix" --expr "$expr" >/dev/null 2>"$4"
}

# A trusted key that does not read, refused by both with the same error.
refusedKey() {
  label=$1
  spelled=$2
  printf '%s' "$spelled" >"$scratch/keys/$label-public"
  if upstreamRealise "$scratch/upstream-$label" "$scratch/cache-none" "$scratch/keys/$label-public" "$top" >"$scratch/upstream-$label.log" 2>&1; then
    fail "upstream substituted $top trusting the key '$spelled'" "$scratch/upstream-$label.log"
  fi
  if novaSubstitute "file://$scratch/cache-none" "$spelled" "$scratch/nova-$label" "$scratch/nova-$label.log"; then
    fail "nova-nix substituted $top trusting the key '$spelled'" "$scratch/nova-$label.log"
  fi
  # Upstream's error follows the lines that say what it would fetch.
  sed -n '/^error:/,$p' "$scratch/upstream-$label.log" >"$scratch/upstream-$label.error"
  diff "$scratch/upstream-$label.error" "$scratch/nova-$label.log" >"$scratch/$label.diff" ||
    fail "nova-nix refused the key '$spelled' otherwise than upstream (upstream's error <, nova-nix's >)" "$scratch/$label.diff"
  printf "  ok    trusted key %s: refused by both in upstream's words\n" "$spelled"
}

refusedKey short "$keyName:AAAA"
if upstreamAtLeast 2.34.0; then
  refusedKey unreadable not-a-key

  cache=$scratch/cache-unread-sig
  cp -R "$scratch/cache-none" "$cache"
  chmod -R u+w "$cache"
  printf 'Sig: nosig\n' >>"$cache/${top%%-*}.narinfo"
  chmod -R a-w "$cache"
  if upstreamRealise "$scratch/upstream-unread-sig" "$cache" "$scratch/keys/signing-public" "$top" >"$scratch/upstream-unread-sig.log" 2>&1; then
    fail "upstream substituted $top from a narinfo with a Sig line that does not read" "$scratch/upstream-unread-sig.log"
  fi
  [ "$(tail -n1 "$scratch/upstream-unread-sig.log")" = "error: signature is corrupt" ] ||
    fail "upstream refused a narinfo with a Sig line that does not read for another reason" "$scratch/upstream-unread-sig.log"
  if novaSubstitute "file://$cache" "$(cat "$scratch/keys/signing-public")" "$scratch/nova-unread-sig" "$scratch/nova-unread-sig.log"; then
    fail "nova-nix substituted $top from a narinfo with a Sig line that does not read" "$scratch/nova-unread-sig.log"
  fi
  [ "$(cat "$scratch/nova-unread-sig.log")" = "error: signature is corrupt" ] ||
    fail "nova-nix refused a narinfo with a Sig line that does not read otherwise than upstream" "$scratch/nova-unread-sig.log"
  printf "  ok    a Sig line that does not read: the query of its cache fails for both, in upstream's words\n"

  if ! nix-store --store "$scratch/upstream-unread-sig-then" \
    --option substituters "file://$cache file://$scratch/cache-none" \
    --option trusted-public-keys "$(cat "$scratch/keys/signing-public")" \
    --option require-sigs true \
    --realise "/nix/store/$top" >"$scratch/upstream-unread-sig-then.log" 2>&1; then
    fail "upstream did not substitute $top from the cache after the one whose narinfo has a Sig line that does not read" "$scratch/upstream-unread-sig-then.log"
  fi
  novaSubstitute "file://$cache file://$scratch/cache-none" "$(cat "$scratch/keys/signing-public")" "$scratch/nova-unread-sig-then" "$scratch/nova-unread-sig-then.log" ||
    fail "nova-nix did not realise $top from the cache after the one whose narinfo has a Sig line that does not read" "$scratch/nova-unread-sig-then.log"
  if grep -q '\[build\]' "$scratch/nova-unread-sig-then.log"; then
    fail "nova-nix built the closure rather than substitute it from the cache after the one whose narinfo has a Sig line that does not read" "$scratch/nova-unread-sig-then.log"
  fi
  printf "  ok    a Sig line that does not read, with a cache after it: both substitute from that cache\n"
fi

# A path made valid on its own, as builtins.storePath makes it in an
# evaluation that may write, from a copy of the uncompressed cache where
# the NAR of the path it references does not read: the substitute for the
# reference fails, which ends the path's substitution in words that name
# its references, and the evaluation exits 1.  Upstream says first why the
# reference's substitute failed, in words of its own, so the last line
# alone is compared, without the indent a trace puts before it.
# Releases before 2.34.0 say instead that the path does not exist and
# cannot be created: the substitution records its failure without raising
# it, and they raise only an error a goal raised.  So the row starts there.
if upstreamAtLeast 2.34.0; then
  cache=$scratch/cache-unread-dep
  cp -R "$scratch/cache-none" "$cache"
  chmod -R u+w "$cache"
  depNar=$(sed -n 's/^URL: //p' "$cache/${dep%%-*}.narinfo")
  [ -f "$cache/$depNar" ] || fail "the narinfo of $dep names no NAR in the cache" "$cache/${dep%%-*}.narinfo"
  printf 'not a NAR' >"$cache/$depNar"
  chmod -R a-w "$cache"
  storePathExpr="builtins.storePath \"/nix/store/$top\""
  unrealised="error: some references of path '/nix/store/$top' could not be realised"
  nix-instantiate --store "$scratch/upstream-unread-dep" \
    --option substituters "file://$cache" \
    --option trusted-public-keys "$(cat "$scratch/keys/signing-public")" \
    --option require-sigs true \
    --eval --read-write-mode -E "$storePathExpr" >/dev/null 2>"$scratch/upstream-unread-dep.log"
  upstreamStatus=$?
  [ "$upstreamStatus" -eq 1 ] && [ "$(tail -n1 "$scratch/upstream-unread-dep.log" | sed 's/^ *//')" = "$unrealised" ] ||
    fail "upstream refused $top, whose reference's NAR does not read, for another reason (exit $upstreamStatus)" "$scratch/upstream-unread-dep.log"
  NIX_CONFIG=$(printf 'substituters = file://%s\ntrusted-public-keys = %s\n' "$cache" "$(cat "$scratch/keys/signing-public")") \
    "$novaBin" eval --store "$scratch/nova-unread-dep" --read-write-mode --expr "$storePathExpr" >/dev/null 2>"$scratch/nova-unread-dep.log"
  novaStatus=$?
  [ "$novaStatus" -eq 1 ] && [ "$(tail -n1 "$scratch/nova-unread-dep.log" | sed 's/^ *//')" = "$unrealised" ] ||
    fail "nova-nix refused $top, whose reference's NAR does not read, otherwise than upstream (exit $novaStatus)" "$scratch/nova-unread-dep.log"
  printf "  ok    a path whose reference's NAR does not read: refused by both for its references, in upstream's words, exiting 1\n"
fi

# What both say as they substitute push-top past a copy of the uncompressed
# cache that fails to deliver it, from the cache after that copy: the line
# each copy of a path starts with, and between them the failure, as
# upstream's goal for the path reports what its copy threw before it asks
# its next substituter: an error at its error level, laid out under the
# error's lead, or a warning for a NAR the cache no longer holds.
# Upstream's are its lines from its first copy line through its last
# ('substitutionLines'): around them its nix-store --realise says what is
# its own, what it would fetch before its copies and after them that no
# --add-root was given, which it says of a result it roots nowhere and
# nix-build --no-out-link, the counterpart of nova-nix's build, does not
# say.  nova-nix's are its whole stderr less the status line its build
# says of each derivation it substituted, which upstream has no
# counterpart of, so a line nova-nix says before the first copy or after
# the last differs too.  The arguments are the row's label and a command
# that breaks the copy of the cache it is given.  A gone NAR is a warning
# from 2.33.0, and an error before; a hash mismatch's hashes are SRI from
# 2.35.0, and Nix32 before, which nova-nix does not print.
failsOver() {
  label=$1
  shift
  local cache=$scratch/cache-$label
  local substituters="file://$cache file://$scratch/cache-none"
  if ! { cp -R "$scratch/cache-none" "$cache" && chmod -R u+w "$cache" && "$@" "$cache" && chmod -R a-w "$cache"; }; then
    fail "breaking the copy of the cache for the $label row"
  fi
  nix-store --store "$scratch/upstream-$label" \
    --option substituters "$substituters" \
    --option trusted-public-keys "$(cat "$scratch/keys/signing-public")" \
    --option require-sigs true \
    --realise "/nix/store/$top" >"$scratch/upstream-$label.out" 2>"$scratch/upstream-$label.log" ||
    fail "upstream did not substitute $top from the cache after the one whose NAR is $label" "$scratch/upstream-$label.log"
  novaSubstitute "$substituters" "$(cat "$scratch/keys/signing-public")" "$scratch/nova-$label" "$scratch/nova-$label.log" ||
    fail "nova-nix did not substitute $top from the cache after the one whose NAR is $label" "$scratch/nova-$label.log"
  substitutionLines <"$scratch/upstream-$label.log" >"$scratch/upstream-$label.lines"
  [ -s "$scratch/upstream-$label.lines" ] ||
    fail "upstream said no copy of a path as it substituted $top past the NAR that is $label" "$scratch/upstream-$label.log"
  sed '/^  \[subst\]  /d' "$scratch/nova-$label.log" >"$scratch/nova-$label.lines"
  diff "$scratch/upstream-$label.lines" "$scratch/nova-$label.lines" >"$scratch/$label.diff" ||
    fail "nova-nix said otherwise than upstream as it substituted $top past the NAR that is $label (upstream's lines <, nova-nix's >)" "$scratch/$label.diff"
  printf "  ok    a NAR that is %s, with a cache after it: both say upstream's lines and substitute from that cache\n" "$label"
}

# The lines of a log from its first line that starts a copy of a path
# through its last, which the log is read for on standard input.
substitutionLines() {
  awk '{ line[NR] = $0 } /^copying path / { if (!first) first = NR; last = NR } END { for (i = first; first && i <= last; i++) print line[i] }'
}

# The file of a path's NAR in a cache, as its narinfo names it.
narFile() {
  printf '%s/%s' "$1" "$(sed -n 's/^URL: //p' "$1/${2%%-*}.narinfo")"
}
# push-top's NAR made push-dep's, which reads and does not hash as
# push-top's narinfo says.
mismatched() { cp "$(narFile "$1" "$dep")" "$(narFile "$1" "$top")"; }
# push-top's NAR taken from the cache.
gone() { rm "$(narFile "$1" "$top")"; }

if upstreamAtLeast 2.33.0; then
  failsOver gone gone
fi
if upstreamAtLeast 2.35.0; then
  failsOver mismatched mismatched
fi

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
printf '  ok    a key with a character outside base64 is refused alike\n'
