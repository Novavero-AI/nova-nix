#!/usr/bin/env bash
# Hold nova-nix's flakes to upstream Nix's, a case at a time, with the
# experimental features flakes need turned on for both.
#
# The cases are in groups, so that a run can be of some of them:
#
#   lookup    a flake: entry of the search path, by its NAR hash
#   fetch     builtins.fetchTree, of an input of each scheme but Mercurial's
#   eval      builtins.getFlake, of locked flakes and of malformed ones
#   name      a flake named on the command line of eval, build and the rest
#   unnamed   the flake of the working directory, named by a . or by nothing,
#             which nova-nix does not hold to yet
#   lock      the lock files that flake lock, flake update and eval write
#   commands  the other flake commands, and the registry's
#   nixpkgs   a flake with a locked nixpkgs, whose package getFlake evaluates
#
#   flake-cases.sh [[--record FILE] [--fixture DIR] | --answers FILE] [GROUP...]
#
# With no group named every group runs.  Each case runs one command of each
# side and compares what a user can see of the two: the status, standard
# output, and either what is said on standard error or, of a refusal, its
# message; and for a command that writes a file, that file.  Where nova-nix
# differs, a row says how each side answers.  Upstream's side adds what it
# fetches and builds to the machine's own store, and nova-nix's to one made
# for the run.
#
# --record FILE runs upstream alone and writes its answer to every case to
# FILE, so it needs no nova-nix.  --answers FILE takes upstream's side from
# such a file, so it needs no upstream Nix: it is for a machine that has
# none.  An answer names the fixture's paths, and the hash of a tree that
# names one follows from it, so a recorded run's fixture is made at the
# path the file names.  An answer to another command than the row now has is
# not compared, and the row differs.  --fixture DIR names the path for a run
# that records; DIR must not exist, and is removed at the end.
#
# NOVA_NIX_BIN names the executable under test; nix and nix-instantiate come
# from PATH, and git and python3 make the fixtures.  The fixtures' files and
# commits, and what their archives hold, have fixed contents and times, so
# they have the same hashes wherever they are made.  A few cases fetch small
# public repositories pinned to a commit from github.com, gitlab.com and
# git.sr.ht, and the nixpkgs group fetches nixpkgs from github.com.  The rows
# that build run on x86_64-linux alone, and those of a build that fails need
# passwordless sudo there, since they run upstream as root.  Most rows of
# flake show and flake check differ where nova-nix is of another system than
# x86_64-linux, whose outputs their flakes have, and so do those of the name
# group whose message names the system.  The rows of that group that find a
# package by its name differ where nova-nix is of neither that system nor
# aarch64-darwin.  Portable to bash 3.2, which is what macOS ships: no
# mapfile, no associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail
# No brace expansion, which bash 3.2 does to the braces of quoted JSON inside
# a quoted command substitution, so a lock file would lose its members.
set +B
# With it a cd to a relative path may go elsewhere, and prints where.
unset CDPATH

allGroups="lookup fetch eval name unnamed lock commands nixpkgs"

usage() {
  echo "usage: flake-cases.sh [[--record FILE] [--fixture DIR] | --answers FILE] [GROUP...]" >&2
  echo "groups: $allGroups" >&2
  exit 2
}

record=""
answers=""
fixture=""
groups=()
while [ $# -gt 0 ]; do
  case $1 in
  --record | --answers | --fixture)
    [ $# -ge 2 ] || usage
    case $1 in
    --record) record=$2 ;;
    --answers) answers=$2 ;;
    --fixture) fixture=$2 ;;
    esac
    shift 2
    ;;
  *)
    case " $allGroups " in
    *" $1 "*) groups+=("$1") ;;
    *) usage ;;
    esac
    shift
    ;;
  esac
done
[ -z "$answers" ] || [ -z "$record$fixture" ] || usage
# shellcheck disable=SC2206 # the names are single words
[ "${#groups[@]}" -gt 0 ] || groups=($allGroups)

# The value the head of an answers file gives a name.
recorded() {
  sed -n "/^== /q; s/^$1: //p" "$answers"
}

tools="git python3"
if [ -n "$answers" ]; then
  upstreamVersion=$(recorded upstream)
  fixture=$(recorded fixture)
  [ -n "$upstreamVersion" ] && [ -n "$fixture" ] || {
    echo "$answers holds no recorded answers" >&2
    exit 2
  }
else
  tools="$tools nix nix-instantiate"
fi
for tool in $tools; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done
[ -n "$answers" ] || upstreamVersion=$(nix-instantiate --version 2>&1 | head -n1 | sed 's/.* //')
# nix by its path, since sudo looks for programs in directories of its own.
nixProgram=$(command -v nix || echo nix)
novaBin=""
[ -n "$record" ] || novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}

if [ -n "$record" ]; then
  : >>"$record" || exit 1
  # Rows write to it from directories of their own.
  record=$(cd "$(dirname "$record")" && pwd)/$(basename "$record")
fi

# The scratch directory holds what is no part of a case: each side's
# output and caches, and nova-nix's store.
scratch=$(mktemp -d) || exit 1
trap 'rm -rf "$scratch"' EXIT
if [ -z "$fixture" ]; then
  fixture=$(mktemp -d) || exit 1
elif [ -e "$fixture" ]; then
  echo "the fixture is made at $fixture, which must not exist: another run may be using it" >&2
  exit 1
elif ! mkdir "$fixture"; then
  echo "the fixture cannot be made at $fixture" >&2
  exit 1
fi
fixture=$(cd "$fixture" && pwd -P) || exit 1
serverPid=""
# nova-nix's store holds read-only trees, so the cleanup makes them
# writable before removing them, and what upstream writes as root is root's.
rootHome=$fixture/root
trap '[ -z "$serverPid" ] || kill "$serverPid" 2>/dev/null; [ ! -e "$rootHome" ] || sudo -n rm -rf "$rootHome"; chmod -R u+w "$scratch" "$fixture" 2>/dev/null; rm -rf "$scratch" "$fixture"' EXIT
mkdir -p "$fixture/home/.config/nix" "$fixture/flakes"
flakes=$fixture/flakes
work=$fixture/work

# Both sides run as a user whose home the fixture is: with no settings or
# registry but the machine's, in /etc/nix, and the ones made here, and with
# Git's settings made here too, which let a submodule come from a directory.
# Every commit has one author and one time, unless a fixture gives it
# another, times are read in UTC, and macOS's tar adds no files of its own to
# an archive.  The search path is empty: nova-nix's own names a channel,
# which restricted evaluation would download as it starts.  Git's own
# variables go first: a hook has some that name the repository it runs in,
# which every git command here would use.
unset "${!GIT_@}"
export HOME=$fixture/home TZ=UTC GIT_CONFIG_NOSYSTEM=1 COPYFILE_DISABLE=1 NIX_PATH=
unset XDG_CONFIG_HOME XDG_CONFIG_DIRS XDG_CACHE_HOME XDG_DATA_HOME XDG_STATE_HOME
unset NIX_CONFIG_HOME NIX_CACHE_HOME NIX_DATA_HOME NIX_STATE_HOME NIX_CONF_DIR NIX_USER_CONF_FILES
fixtureTime=1700000000
export GIT_AUTHOR_DATE="$fixtureTime +0000" GIT_COMMITTER_DATE="$fixtureTime +0000"
printf '[user]\n\tname = parity\n\temail = parity@localhost\n[init]\n\tdefaultBranch = main\n[protocol "file"]\n\tallow = always\n[advice]\n\tdetachedHead = false\n' >"$HOME/.gitconfig"

# The features flakes need, no global registry, whose contents change, and
# no cache to substitute a source from in place of fetching it.
newline=$'\n'
settings="experimental-features = nix-command flakes fetch-tree${newline}flake-registry =${newline}substituters ="
export NIX_CONFIG=$settings

# A setting added to those, for one row.
withConfig() {
  local NIX_CONFIG="$NIX_CONFIG$newline$1"
  export NIX_CONFIG
  shift
  "$@"
}

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.  The rows under a release
# are those the pinned releases before it answer otherwise, if only in how a
# message quotes a path.  A record holds every release's answer to every
# case, which is what shows where they differ.
upstreamAtLeast() {
  [ -n "$record" ] || [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

rows=0
checked=0
failures=0
leftOut=0

# Say what the run does not compare, and why.
leaveOut() {
  leftOut=$((leftOut + 1))
  printf '  --    %s\n' "$1"
}

onX86Linux() { [ "$(uname -sm)" = "Linux x86_64" ]; }

# The directory a row's commands run in, and the flake copied there afresh
# before each of them, when the row has them change it.
directory=$fixture
workFlake=""

# A row whose commands run in a copy of a flake of the fixture, made for
# each side at the same path.
inCopyOf() {
  local workFlake=$1 directory=$work
  shift
  "$@"
}

# A row whose commands run in a directory of the fixture.
inDirectory() {
  local directory=$1
  shift
  "$@"
}

# The function that prints, in the directory a row's command has run in,
# what the command was to write there, or nothing for a row that writes
# nothing.
product=""
writing() {
  local product=$1
  shift
  "$@"
}

# The commands each side runs before the one a row compares, one to a line,
# where that one runs and with nothing of theirs compared.  A cp is run as it
# is, for a flake that changes between them.
earlier=""
after() {
  local earlier=$earlier$1$newline
  shift
  "$@"
}

# Upstream's nix.  It keeps no evaluation cache, which would answer a later
# row with what an earlier one found.
upstreamNix=(nix --option eval-cache false)

# Run one side's own command of the words given.
ownCommand() {
  local side=$1
  shift
  case $side in
  upstream) "${upstreamNix[@]}" "$@" ;;
  nova) "$novaBin" "$@" --store "$novaStore" ;;
  esac
}

runEarlier() {
  local words
  while IFS= read -r words; do
    # No word of these commands holds a space.
    # shellcheck disable=SC2086
    case $words in
    "") ;;
    "cp "*) $words ;;
    *) ownCommand "$1" $words </dev/null ;;
    esac
  done <<<"$earlier"
}

lockFile() {
  if [ -e flake.lock ]; then cat flake.lock; else echo "no flake.lock"; fi
}

# The lock file a flag names, and the flake's own.
otherLockFile() {
  if [ -e other.lock ]; then cat other.lock; else echo "no other.lock"; fi
  lockFile
}

# Run one side's command, keeping its status, its standard output and
# error and its product, each in a file named for the side.  Each row has a
# cache directory of its own on each side, so none is answered by what an
# earlier one fetched: a tarball's URL is not asked again for an hour.
run() {
  local side=$1
  shift
  if [ -n "$workFlake" ]; then
    rm -rf "$work"
    cp -Rp "$workFlake" "$work"
  fi
  (
    cd "$directory" || exit
    export XDG_CACHE_HOME=$scratch/$side-cache-$rows
    runEarlier "$side" >/dev/null 2>&1
    "$@"
  ) </dev/null >"$scratch/$side.out" 2>"$scratch/$side.err"
  echo "$?" >"$scratch/$side.status"
  : >"$scratch/$side.product"
  [ -z "$product" ] || (cd "$directory" && "$product") >"$scratch/$side.product" 2>&1
}

# A command's words as a shell reads them, quoted where they need it.
quoted() {
  local word separator="" quote="'" escaped="'\\''"
  for word in "$@"; do
    case $word in
    *[!A-Za-z0-9_./:=^#%+,@-]* | "") word=$quote${word//$quote/$escaped}$quote ;;
    esac
    printf '%s%s' "$separator" "$word"
    separator=" "
  done
  echo
}

# A stream of an answer as a record holds it: each line after the stream's
# name, and a line that says so when the last one has no newline.
writeStream() {
  LC_ALL=C awk -v name="$1" '{ print name "| " $0 }' "$2"
  [ ! -s "$2" ] || [ -z "$(tail -c1 "$2")" ] || printf '%s\\ no newline at the end\n' "$1"
}

# A stream of the answer a record holds for the row being checked.
readStream() {
  LC_ALL=C awk -v title="== $label" -v name="$1" '
    /^== / { found = $0 == title; next }
    found && index($0, name "| ") == 1 { printf "%s%s", separator, substr($0, length(name) + 3); separator = "\n"; written = 1 }
    found && index($0, name "\\ ") == 1 { unended = 1 }
    END { if (written && !unended) printf "\n" }
  ' "$answers"
}

# What the row has upstream do, as a record says it above the answer.
asked() {
  printf '%s' "$earlier" | sed 's/^/after: /'
  echo "command: $(quoted "${upstreamCommand[@]/#$nixProgram/nix}")"
  [ "$directory" = "$fixture" ] || echo "directory: $directory${workFlake:+, a copy of $workFlake}"
  [ "$TZ" = UTC ] || echo "time zone: $TZ"
  printf '%s\n' "${NIX_CONFIG#"$settings"}" | sed '1d; s/^/setting: /'
}

# Upstream's answer to the row, from the record or from upstream, kept in
# one if the run makes one.  A record that has none, or one to another
# question, gives a status no answer of nova-nix's has.
answerUpstream() {
  if [ -n "$answers" ]; then
    local wasAsked
    wasAsked=$(LC_ALL=C awk -v title="== $label" '/^== / { found = $0 == title; next } /^exit: / { found = 0 } found' "$answers")
    : >"$scratch/upstream.out"
    : >"$scratch/upstream.err"
    : >"$scratch/upstream.product"
    if [ -z "$wasAsked" ]; then
      echo "unknown: no answer is recorded" >"$scratch/upstream.status"
    elif [ "$wasAsked" != "$(asked)" ]; then
      echo "unknown: the answer recorded is out of date, to another command" >"$scratch/upstream.status"
    else
      LC_ALL=C awk -v title="== $label" '/^== / { found = $0 == title; next } found && sub(/^exit: /, "") { print; exit }' "$answers" >"$scratch/upstream.status"
      readStream out >"$scratch/upstream.out"
      readStream err >"$scratch/upstream.err"
      readStream product >"$scratch/upstream.product"
    fi
    return
  fi
  run upstream "${upstreamCommand[@]}"
  [ -z "$record" ] || {
    echo
    echo "== $label"
    asked
    echo "exit: $(cat "$scratch/upstream.status")"
    writeStream out "$scratch/upstream.out"
    writeStream err "$scratch/upstream.err"
    writeStream product "$scratch/upstream.product"
  } >>"$record"
}

# A row that fetches from a host the rest of the job does without, so that the
# host's failure is not nova-nix's.  Where upstream fails to download from it,
# or is sent a page in place of the archive, there is nothing to compare with,
# so the row is not counted and warns; where upstream has an answer the row is
# as any other.
host=""
fromHost() {
  local host=$1
  shift
  "$@"
}

hostFailed() {
  [ -n "$host" ] && [ "$(cat "$scratch/upstream.status")" != 0 ] || return 1
  case $(message upstream) in
  *"unable to download 'https://$host/"* | *"Failed to open archive (Unrecognized archive format)"*) ;;
  *) return 1 ;;
  esac
}

# A row: its label, which names it in a record and so is no other row's,
# and the comparison its two answers must pass.  Its commands are in
# upstreamCommand and novaCommand.
labels=$newline
row() {
  label=$1
  local comparison=$2 side
  case $labels in
  *"$newline$label$newline"*)
    echo "two rows are named: $label" >&2
    exit 2
    ;;
  esac
  labels="$labels$label$newline"
  rows=$((rows + 1))
  answerUpstream
  if [ -z "$record" ] && hostFailed; then
    leaveOut "$label: upstream could not fetch from $host"
    [ "${GITHUB_ACTIONS:-}" != true ] || echo "::warning title=flake case not compared::$label: upstream could not fetch from $host"
    return
  fi
  checked=$((checked + 1))
  if [ -n "$record" ]; then
    printf '  %-5s %s\n' "$(cat "$scratch/upstream.status")" "$label"
    return
  fi
  run nova "${novaCommand[@]}"
  if "$comparison"; then
    printf '  ok    %s\n' "$label"
    return
  fi
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "$label"
  printf '          command  %s\n' "$(quoted "${novaCommand[@]}")"
  for side in upstream nova; do
    printf '          %s (exit %s)\n' "$side" "$(cat "$scratch/$side.status")"
    LC_ALL=C awk '{ print "            " $0 }' "$scratch/$side.out" "$scratch/$side.err" "$scratch/$side.product"
  done
}

# What a side says on standard error, but for two things.  Upstream reports
# its own progress: it unpacks an archive into a Git repository it caches them
# in, which nova-nix does not have.  And each warns, over several lines if the
# server sent some, of a download it tries again after a random time.
notices() {
  LC_ALL=C awk '
    /^unpacking .* into the Git cache\.\.\.$/ { next }
    /^warning: / { printf "%s", said; said = "" }
    { said = said $0 "\n" }
    said ~ /^warning: / && /; retrying (from offset [0-9]+ )?in [0-9]+ ms( \(attempt [0-9]+\/[0-9]+\))?$/ { said = "" }
    END { printf "%s", said }
  ' "$scratch/$1.err"
}

# The message a side fails with, unindented: from the last line that starts
# with `error: ` on.  The lines above it are the trace, which nova-nix does
# not print all of, and upstream ends one about its arguments by naming its
# own --help.
message() {
  LC_ALL=C awk '{ sub(/^ +/, "") } /^error: / { text = ""; found = 1 } found && !/^Try .* for more information\.$/ { text = text $0 "\n" } END { printf "%s", text }' "$scratch/$1.err"
}

# Both succeed, print the same and say the same.
sameOutput() {
  [ "$(cat "$scratch/upstream.status")" = 0 ] && [ "$(cat "$scratch/nova.status")" = 0 ] &&
    cmp -s "$scratch/upstream.out" "$scratch/nova.out" &&
    cmp -s "$scratch/upstream.product" "$scratch/nova.product" &&
    [ "$(notices upstream)" = "$(notices nova)" ]
}

# Both fail with the same status, having printed and written the same.
bothFail() {
  [ "$(cat "$scratch/upstream.status")" != 0 ] &&
    cmp -s "$scratch/upstream.status" "$scratch/nova.status" &&
    cmp -s "$scratch/upstream.out" "$scratch/nova.out" &&
    cmp -s "$scratch/upstream.product" "$scratch/nova.product"
}

# Both refuse with the same message.
sameMessage() {
  bothFail && [ -n "$(message upstream)" ] && [ "$(message upstream)" = "$(message nova)" ]
}

# Both refuse with the same first line of a message, for a failure upstream
# reports at a position: it follows the line with the source there, which
# nova-nix prints for a few kinds of failure only.
sameMessageLine() {
  bothFail && [ -n "$(message upstream)" ] && [ "$(message upstream | head -n1)" = "$(message nova | head -n1)" ]
}

# Both succeed, print paths of the same base names and write the same:
# nova-nix prints a path it built under the directory of its store, which is
# its own.
sameNames() {
  [ "$(cat "$scratch/upstream.status")" = 0 ] && [ "$(cat "$scratch/nova.status")" = 0 ] && [ -s "$scratch/upstream.out" ] &&
    [ "$(sed 's|.*/||' "$scratch/upstream.out")" = "$(sed 's|.*/||' "$scratch/nova.out")" ] &&
    cmp -s "$scratch/upstream.product" "$scratch/nova.product"
}

# Both succeed and write the same, whatever they say of what they build.
sameProduct() {
  [ "$(cat "$scratch/upstream.status")" = 0 ] && [ "$(cat "$scratch/nova.status")" = 0 ] && [ -s "$scratch/upstream.product" ] &&
    cmp -s "$scratch/upstream.product" "$scratch/nova.product"
}

# What a side says on standard error, unindented and without the traces of
# its errors: the lines of context, the places they name and the source there.
# Nor is upstream's naming of its own --help among it.
report() {
  notices "$1" | LC_ALL=C awk '
    { sub(/^ +/, "") }
    /^$/ || /^error:$/ || /^\342\200\246 / || /^at .*:$/ || /^([0-9]+)?\|/ || /^\(stack trace truncated/ || /^\([0-9]+ duplicate frames omitted\)$/ || /^Try .* for more information\.$/ { next }
    { print }
  '
}

# Both come to the same status, print the same and report the same, whether
# they succeed or not, for a row about more than the last message.
sameAnswer() {
  cmp -s "$scratch/upstream.status" "$scratch/nova.status" &&
    cmp -s "$scratch/upstream.out" "$scratch/nova.out" &&
    cmp -s "$scratch/upstream.product" "$scratch/nova.product" &&
    [ "$(report upstream)" = "$(report nova)" ]
}

# A row where nova-nix differs, given a pattern for how upstream's
# answer starts and one for nova-nix's: the status, a colon, what is printed,
# the message or else all that is said, and then the file written.  So the row
# fails when upstream comes to answer otherwise, as well as when nova-nix does.
upstreamStarts=""
novaStarts=""
apart() {
  local upstreamStarts=$1 novaStarts=$2
  shift 2
  "$@"
}

startsLike() {
  local said
  said=$(message "$1")
  [ -n "$said" ] || said=$(notices "$1")
  # The second argument is a pattern.
  # shellcheck disable=SC2254
  case "$(cat "$scratch/$1.status"):$(cat "$scratch/$1.out")$said$newline$(cat "$scratch/$1.product")" in
  $2*) ;;
  *) return 1 ;;
  esac
}

bothAsMeant() {
  startsLike upstream "$upstreamStarts" && startsLike nova "$novaStarts"
}

novaStore=$scratch/nova-store

# A row of an expression both evaluate in full and print as JSON, under a
# comparison.
evaluating() {
  upstreamCommand=(nix-instantiate --eval --strict --json -E "$3")
  novaCommand=("$novaBin" eval --store "$novaStore" --strict --json --expr "$3")
  row "$2" "$1"
}
value() { evaluating sameOutput "$@"; }
refused() { evaluating sameMessage "$@"; }
refusedAtPosition() { evaluating sameMessageLine "$@"; }
meant() { evaluating bothAsMeant "$@"; }
answered() { evaluating sameAnswer "$@"; }

# A row of a file with a } where a ; is to be, which the two word differently.
unparsed() {
  apart "1:*error: syntax error, unexpected '}', expecting ';'" "1:*error: expected ';' but got '}'" "$@"
}

# A row of the same words after each side's name, under a comparison.
running() {
  local comparison=$1 rowLabel=$2
  shift 2
  upstreamCommand=("${upstreamNix[@]}" "$@")
  novaCommand=("$novaBin" "$@" --store "$novaStore")
  row "$rowLabel" "$comparison"
}
prints() { running sameOutput "$@"; }
fails() { running sameMessage "$@"; }

# Set the times of everything under a path of the fixture, which a path
# input's lastModified follows from: 1700000000, a second in UTC.
settle() {
  find "$1" -exec touch -h -t 202311142213.20 {} +
}

# The NAR hash of a file or a directory, as a lock file writes one: the
# SHA-256 of its archive, so the fixtures' lock files need no Nix.
narHash() {
  python3 -I - "$1" <<'PYTHON'
import base64, hashlib, os, stat, sys

digest = hashlib.sha256()

def put(text):
    data = text if isinstance(text, bytes) else text.encode()
    digest.update(len(data).to_bytes(8, "little") + data + bytes(-len(data) % 8))

def node(path):
    mode = os.lstat(path).st_mode
    put("(")
    put("type")
    if stat.S_ISLNK(mode):
        put("symlink")
        put("target")
        put(os.readlink(path))
    elif stat.S_ISDIR(mode):
        put("directory")
        for name in sorted(os.listdir(path)):
            for text in ("entry", "(", "name", name, "node"):
                put(text)
            node(os.path.join(path, name))
            put(")")
    else:
        put("regular")
        if mode & stat.S_IXUSR:
            put("executable")
            put("")
        put("contents")
        with open(path, "rb") as contents:
            put(contents.read())
    put(")")

put("nix-archive-1")
node(sys.argv[1].encode())
print("sha256-" + base64.b64encode(digest.digest()).decode())
PYTHON
}

# A hash as a URL's query spells it.
encoded() { printf '%s' "$1" | sed 's/+/%2B/g; s/=/%3D/g'; }

# A hash that is no fixture's.
wrongHash="sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="

# Commit everything in a repository, at a time given in seconds or at the
# fixtures' time, and print the commit.
commitAll() {
  local time=${2:-$fixtureTime}
  git -C "$1" add -A
  GIT_AUTHOR_DATE="$time +0000" GIT_COMMITTER_DATE="$time +0000" git -C "$1" commit --quiet -m "$time"
  git -C "$1" rev-parse HEAD
}

# A flake of the fixture: its name, its flake.nix and its flake.lock, if it
# has one.
flake() {
  mkdir -p "$flakes/$1"
  printf '%s\n' "$2" >"$flakes/$1/flake.nix"
  [ $# -lt 3 ] || printf '%s\n' "$3" >"$flakes/$1/flake.lock"
  settle "$flakes/$1"
}

# A lock file of the nodes given, the root among them.
lockOf() {
  printf '{"nodes":{%s},"root":"root","version":7}' "$1"
}

# A lock file's node for a flake of the fixture as a path input: the
# node's name, the flake's, the JSON of its inputs and any members of the
# node's own.
pathNode() {
  printf '"%s":{"inputs":%s,"locked":{"lastModified":%s,"narHash":"%s","path":"%s","type":"path"},"original":{"path":"%s","type":"path"}%s}' \
    "$1" "${3:-"{}"}" "$fixtureTime" "$(narHash "$flakes/$2")" "$flakes/$2" "$flakes/$2" "${4:-}"
}

# A lock file's node for a relative path input of the top flake: the node's
# name and its path.
relativeNode() {
  printf '"%s":{"locked":{"path":"%s","type":"path"},"original":{"path":"%s","type":"path"},"parent":[]}' "$1" "$2" "$2"
}

# The root node of a lock file, given the JSON of its inputs.
rootNode() {
  printf '"root":{"inputs":%s}' "$1"
}

# The flakes other flakes take as inputs: two with a value and no input,
# and two that take the first.  Beside them is a directory that is none.
makeInputs() {
  mkdir -p "$fixture/nothing"
  settle "$fixture/nothing"
  # The interpolation is Nix's, not the shell's.
  # shellcheck disable=SC2016
  local over='outputs = { self, leaf }: { value = "NAME over ${leaf.value}"; leafPath = leaf.outPath; };'
  flake leaf '{ description = "a leaf"; outputs = { self }: { value = "leaf"; }; }'
  flake other '{ description = "another leaf"; outputs = { self }: { value = "other"; }; }'
  flake a "{ inputs.leaf.url = \"path:$flakes/leaf\"; ${over/NAME/a} }" \
    "$(lockOf "$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')")"
  flake b "{ inputs.leaf.url = \"path:$flakes/leaf\"; ${over/NAME/b} }" \
    "$(lockOf "$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')")"
  flake deep "{ inputs.a.url = \"path:$flakes/a\"; outputs = { self, a }: { value = \"deep over \${a.value}\"; }; }" \
    "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(pathNode leaf leaf),$(rootNode '{"a":"a"}')")"
}

# The archives the tarball rows fetch.  Each holds a directory with a few
# files, and what sets them apart is their times, which give an input's
# lastModified: the newest of any member's.
makeArchives() {
  python3 -I - "$1" <<'PYTHON'
import io, os, struct, sys, tarfile, zipfile

out = sys.argv[1]

def member(name, time, text=None, **fields):
    info = tarfile.TarInfo(name)
    info.mtime = time
    info.mode = 0o755 if text is None else 0o644
    info.type = tarfile.DIRTYPE if text is None else tarfile.REGTYPE
    info.size = len(text or "")
    for field, value in fields.items():
        setattr(info, field, value)
    return info, (text or "").encode()

def tar(name, mode, members, **options):
    with tarfile.open(os.path.join(out, name), mode, **options) as archive:
        for info, contents in members:
            archive.addfile(info, io.BytesIO(contents))

files = [("top/old", 1100000000), ("top/newest", 1600000000), ("top/older", 1000000000)]
plain = [member("top", 1200000000)] + [member(name, time, name + "\n") for name, time in files]
tar("times.tar", "w", plain, format=tarfile.USTAR_FORMAT)
tar("times.tar.gz", "w:gz", plain, format=tarfile.USTAR_FORMAT)
tar("times.tar.xz", "w:xz", plain, format=tarfile.USTAR_FORMAT)
tar("times.tar.bz2", "w:bz2", plain, format=tarfile.USTAR_FORMAT)
tar("directory.tar", "w", [member("top", 1650000000), member("top/file", 1100000000, "file\n")], format=tarfile.USTAR_FORMAT)
tar("several.tar", "w", [member("one", 1100000000, "one\n"), member("two", 1300000000, "two\n")], format=tarfile.USTAR_FORMAT)
tar("epoch.tar", "w", [member("top", 0), member("top/file", 0, "file\n")], format=tarfile.USTAR_FORMAT)
tar("before.tar", "w", [member("top", 0), member("top/file", 0, "file\n", pax_headers={"mtime": "-1000.5"})], format=tarfile.PAX_FORMAT)
# The member's own header says 0, and the extended one before it the time.
tar("pax.tar", "w", [member("top", 1200000000), member("top/file", 0, "file\n", pax_headers={"mtime": "1650000001.9"})], format=tarfile.PAX_FORMAT)
# git archive writes the commit in a global header.
tar("global.tar", "w", plain, format=tarfile.PAX_FORMAT, pax_headers={"comment": "0123456789abcdef0123456789abcdef01234567"})

def zipped(name, extra):
    with zipfile.ZipFile(os.path.join(out, name), "w") as archive:
        for path, date, time in [("top/old", (2004, 11, 9, 11, 33, 20), 1100000000), ("top/newest", (2020, 9, 13, 12, 26, 40), 1600000000)]:
            info = zipfile.ZipInfo(path, date)
            info.create_system = 3
            info.external_attr = 0o100644 << 16
            info.extra = extra(time)
            archive.writestr(info, path + "\n")

# A zip's own times are a local time with no zone, and a field beside them
# may hold the seconds since the epoch.
zipped("local.zip", lambda time: b"")
zipped("seconds.zip", lambda time: struct.pack("<HHBI", 0x5455, 5, 1, time + 1))
PYTHON
}

# Serve the archives over HTTP, for what only a server says of one: where
# the same bytes stay, in a Link header, and where to look instead.  The
# port is fixed, since recorded answers name it, so two runs that serve
# them cannot be at once, and the second of them stops here.
serverPort=28471
serveArchives() {
  python3 -I - "$1" "$serverPort" "$2" <<'PYTHON' >"$scratch/server.log" 2>&1 &
import http.server, os, sys

archives, port = sys.argv[1], int(sys.argv[2])
# What each archive's Link header names; the second names no archive.
links = {"latest.tar.gz": sys.argv[3], "repository.tar.gz": "git+https://example.invalid/repository"}

class Handler(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        name = self.path.split("?")[0].lstrip("/")
        if name == "moved.tar.gz":
            self.send_response(302)
            self.send_header("Location", "/times.tar.gz")
            self.send_header("Content-Length", "0")
            self.end_headers()
            return
        held = "times.tar.gz" if name in links else name
        if held not in os.listdir(archives):
            # A page of our own, since Python's differs by its version.
            self.send_response(404)
            self.send_header("Content-Length", "8")
            self.end_headers()
            self.wfile.write(b"nothing\n")
            return
        with open(os.path.join(archives, held), "rb") as archive:
            contents = archive.read()
        self.send_response(200)
        self.send_header("Content-Length", str(len(contents)))
        self.send_header("ETag", '"%s"' % name)
        if name in links:
            self.send_header("Link", '<%s>; rel="immutable"' % links[name])
        self.end_headers()
        self.wfile.write(contents)
    do_HEAD = do_GET

server = http.server.ThreadingHTTPServer(("127.0.0.1", port), Handler)
print("listening", flush=True)
server.serve_forever()
PYTHON
  serverPid=$!
  local waited=0
  until grep -q '^listening$' "$scratch/server.log"; do
    if ! kill -0 "$serverPid" 2>/dev/null || [ "$waited" -ge 100 ]; then
      echo "the archives' server did not start:" >&2
      cat "$scratch/server.log" >&2
      exit 1
    fi
    sleep 0.1
    waited=$((waited + 1))
  done
}

# The tree the path rows fetch, the repositories the Git rows do and the
# archives, with what each is named by.  The repository has two commits on
# main, the first of them tagged, and one on topic that main does not
# reach, each at a time of its own.
makeSources() {
  tree=$fixture/tree
  [ ! -e "$tree" ] || return 0
  mkdir -p "$tree/directory" "$tree/empty"
  printf 'data\n' >"$tree/data.txt"
  printf 'inner\n' >"$tree/directory/inner.txt"
  printf '#!/bin/sh\n' >"$tree/run.sh"
  chmod +x "$tree/run.sh"
  ln -s data.txt "$tree/link"
  ln -s "$tree" "$fixture/link-to-tree"
  settle "$fixture/link-to-tree"
  settle "$tree"
  touch -h -t 202001010000.00 "$tree/data.txt" "$tree/empty"

  repo=$fixture/repo
  git init --quiet "$repo"
  printf 'one\n' >"$repo/data.txt"
  printf 'left out\n' >"$repo/unexported"
  printf 'unexported export-ignore\n' >"$repo/.gitattributes"
  firstRev=$(commitAll "$repo" 1500000000)
  GIT_COMMITTER_DATE="1510000000 +0000" git -C "$repo" tag -a -m "a tag" v1
  git -C "$repo" checkout --quiet -b topic
  printf 'topic\n' >"$repo/data.txt"
  topicRev=$(commitAll "$repo" 1520000000)
  git -C "$repo" checkout --quiet main
  mkdir "$repo/sub"
  printf 'two\n' >"$repo/data.txt"
  printf 'sub\n' >"$repo/sub/file"
  rev=$(commitAll "$repo" 1530000000)

  # What a clean work tree of the repository holds, which its NAR hash is
  # of, and work trees with a change, with no commit, and of a clone that
  # has one commit of the two.
  cp -Rp "$repo" "$fixture/checkout"
  rm -rf "$fixture/checkout/.git"
  repoHash=$(narHash "$fixture/checkout")
  dirty=$fixture/dirty
  git clone --quiet "file://$repo" "$dirty"
  printf 'changed\n' >"$dirty/data.txt"
  printf 'staged\n' >"$dirty/staged"
  git -C "$dirty" add staged
  printf 'loose\n' >"$dirty/untracked"
  git init --quiet "$fixture/uncommitted"
  printf 'new\n' >"$fixture/uncommitted/new"
  git -C "$fixture/uncommitted" add new
  git clone --quiet --depth 1 "file://$repo" "$fixture/shallow"

  # A repository with the first as its submodule.
  super=$fixture/super
  git init --quiet "$super"
  git -C "$super" submodule --quiet add "file://$repo" module
  superRev=$(commitAll "$super")

  archives=$fixture/archives
  mkdir "$archives"
  makeArchives "$archives" || exit 1
  mkdir "$fixture/unpacked"
  tar -xf "$archives/times.tar" -C "$fixture/unpacked"
  archiveHash=$(narHash "$fixture/unpacked/top")
}

# What fetchTree gives for an argument, its path under another name: JSON
# has the path alone for a set with an outPath.
treeOf() { printf '(tree: builtins.removeAttrs tree [ "outPath" ] // { path = tree.outPath; }) (builtins.fetchTree %s)' "$1"; }
fetched() { treeOf "\"$1\""; }
pathInput() { treeOf "{ type = \"path\"; path = \"$1\"; ${2:-} }"; }
gitInput() { treeOf "{ type = \"git\"; url = \"file://$1\"; ${2:-} }"; }
tarballInput() { treeOf "{ type = \"tarball\"; url = \"file://$1\"; ${2:-} }"; }
fileInput() { treeOf "{ type = \"file\"; url = \"file://$1\"; ${2:-} }"; }

# A row of a lookup of the flake reference given, by what checks it and its
# label.
lookup() {
  "$1" "$2" "toString (builtins.findFile [ { prefix = \"p\"; path = \"flake:$3\"; } ] \"p\")"
}

lookupCases() {
  echo "== a flake: entry of the search path, by its NAR hash =="
  local wrong archive forge githubRev=0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94
  local githubHash="sha256-o5sDxCJXmzg7gtlcvxr6DksnU1sXCR9deddT419pvm8="
  makeSources
  wrong=$(encoded "$wrongHash")
  archive=file://$archives/times.tar.gz
  forge=github:NixOS/flake-registry/$githubRev
  # What is said of an input, as it is named there, that has the hash given
  # in place of the wrong one.
  mismatch() { echo "error: NAR hash mismatch in input '$1', expected '$wrongHash' but got '$2'"; }
  lookup value "a lookup of a path of the NAR hash given" "path:$tree?narHash=$(encoded "$(narHash "$tree")")"
  lookup value "a lookup of a revision of the NAR hash given" "git+file://$repo?rev=$rev&narHash=$(encoded "$repoHash")"
  lookup value "a lookup of a tarball of the NAR hash given" "$archive?narHash=$(encoded "$archiveHash")"
  lookup value "a lookup of a GitHub repository of the NAR hash given" "$forge?narHash=$(encoded "$githubHash")"
  # Neither side holds a revision to the hash its reference gives.
  lookup value "a lookup of a revision of another NAR hash" "git+file://$repo?rev=$rev&narHash=$wrong"
  lookup refused "a lookup of a tarball of another NAR hash" "$archive?narHash=$wrong"
  # Releases from 2.34.9 on do not hold these three to the hash.  nova-nix
  # does as they do for a path, and still holds a forge's archive, and a Git
  # repository to the hash a registry gives it.
  if upstreamAtLeast 2.34.9; then
    lookup value "a lookup of a path of another NAR hash" "path:$tree?narHash=$wrong"
    apart '0:"/nix/store/' "102:$(mismatch "$forge?narHash=$wrong" "$githubHash")" \
      lookup meant "a lookup of a GitHub repository of another NAR hash" "$forge?narHash=$wrong"
    printf '{"flakes":[{"from":{"id":"held","type":"indirect"},"to":{"narHash":"%s","ref":"main","rev":"%s","type":"git","url":"file://%s"}}],"version":2}\n' "$wrongHash" "$rev" "$repo" >"$fixture/held.json"
    apart '0:"/nix/store/' "102:$(mismatch "git+file://$repo?ref=main&rev=$rev" "$repoHash")" \
      withConfig "flake-registry = $fixture/held.json" lookup meant "a lookup of a flake ID the registry maps to a revision of another NAR hash" held
  fi
  echo
}

fetchCases() {
  local encodedHash someRev=0123456789abcdef0123456789abcdef01234567
  makeSources
  encodedHash=$(encoded "$archiveHash")
  serveArchives "$archives" "http://127.0.0.1:$serverPort/times.tar.gz?rev=$someRev&revCount=7&lastModified=1234567890&narHash=$encodedHash"

  echo "== fetchTree of a path =="
  value "fetchTree of a path as a string" "$(fetched "path:$tree")"
  value "fetchTree of a path as a set" "$(pathInput "$tree")"
  value "fetchTree of a path given as a path" "$(treeOf "{ type = \"path\"; path = $tree; }")"
  value "fetchTree of a path with a slash and a .. in it" "$(pathInput "$tree/directory/../")"
  value "fetchTree of a path that is a file" "$(pathInput "$tree/data.txt")"
  value "fetchTree of a path that is a symlink" "$(pathInput "$fixture/link-to-tree")"
  refused "fetchTree of a relative path as a set" "$(pathInput tree)"
  refused "fetchTree of a relative path as a string" "$(fetched "path:tree")"
  refused "fetchTree of a path with an attribute no path has" "$(pathInput "$tree" "ref = \"main\";")"
  refused "fetchTree of a path with a parameter no path has" "$(fetched "path:$tree?ref=main")"
  refused "fetchTree of a path under a NAR hash that is no hash" "$(pathInput "$tree" 'narHash = "parity";')"
  refused "fetchTree of a path under a NAR hash of another algorithm" "$(pathInput "$tree" 'narHash = "sha1-AAAAAAAAAAAAAAAAAAAAAAAAAAA=";')"
  refused "fetchTree of a path whose lastModified is a string" "$(pathInput "$tree" 'lastModified = "5";')"
  if upstreamAtLeast 2.34.9; then
    value "fetchTree of a path with the revision it was exported from, as a set" "$(pathInput "$tree" "rev = \"$someRev\"; revCount = 3; lastModified = 5;")"
    value "fetchTree of a path with the revision it was exported from, as a string" "$(fetched "path:$tree?rev=$someRev&revCount=3&lastModified=5")"
    value "fetchTree of a path held to its NAR hash" "$(pathInput "$tree" "narHash = \"$(narHash "$tree")\";")"
    value "fetchTree of a path held to its NAR hash, as a string" "$(fetched "path:$tree?narHash=$(encoded "$(narHash "$tree")")")"
    refused "fetchTree of a path of another NAR hash" "$(pathInput "$tree" "narHash = \"$wrongHash\";")"
    refused "fetchTree of a path under an empty NAR hash" "$(pathInput "$tree" 'narHash = "";')"
    withConfig "pure-eval = true" value "fetchTree in pure mode of a path a NAR hash locks" "$(pathInput "$tree" "narHash = \"$(narHash "$tree")\";")"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a path with no NAR hash" "$(pathInput "$tree")"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "fetchTree of a path that is not there" "$(pathInput "$tree/absent")"
  fi
  echo

  echo "== fetchTree of a Git repository =="
  value "fetchTree of a work tree as a string" "$(fetched "git+file://$repo")"
  value "fetchTree of a work tree as a set, not shallow" "$(gitInput "$repo" 'shallow = false;')"
  value "fetchTree of a revision as a string" "$(fetched "git+file://$repo?rev=$firstRev")"
  value "fetchTree of a revision as a set" "$(gitInput "$repo" "rev = \"$firstRev\";")"
  value "fetchTree of a revision as a set, not shallow" "$(gitInput "$repo" "rev = \"$firstRev\"; shallow = false;")"
  value "fetchTree of a branch as a string" "$(fetched "git+file://$repo?ref=topic")"
  value "fetchTree of a branch as a set" "$(gitInput "$repo" 'ref = "topic";')"
  value "fetchTree of a branch's revision" "$(gitInput "$repo" "ref = \"topic\"; rev = \"$topicRev\";")"
  value "fetchTree of a revision with every ref" "$(gitInput "$repo" "rev = \"$topicRev\"; allRefs = true;")"
  # nova-nix leaves out nothing for exportIgnore.
  apart '0:{*"narHash":"sha256-FPDbBamoiDD0QlE6QRo1XMZHk8gtcFOJsGVXjl53ZWE="' "0:{*\"narHash\":\"$repoHash\"" \
    meant "fetchTree of a revision without what it does not export" "$(gitInput "$repo" "rev = \"$rev\"; exportIgnore = true;")"
  value "fetchTree of a work tree with changes as a string" "$(fetched "git+file://$dirty")"
  value "fetchTree of a work tree with changes as a set" "$(gitInput "$dirty")"
  value "fetchTree of a work tree with no commit" "$(gitInput "$fixture/uncommitted")"
  value "fetchTree of a repository without its submodule" "$(gitInput "$super" "rev = \"$superRev\";")"
  value "fetchTree of a repository with its submodule, as a set" "$(gitInput "$super" "rev = \"$superRev\"; submodules = true;")"
  value "fetchTree of a repository with its submodule, as a string" "$(fetched "git+file://$super?submodules=1&rev=$superRev")"
  withConfig "pure-eval = true" value "fetchTree in pure mode of a revision" "$(gitInput "$repo" "rev = \"$rev\";")"
  value "fetchTree of a revision its branch does not reach" "$(gitInput "$repo" "ref = \"main\"; rev = \"$topicRev\";")"
  refused "fetchTree of a repository with an attribute no repository has" "$(gitInput "$repo" 'parity = "x";')"
  refused "fetchTree of a repository whose revision is a branch's name" "$(gitInput "$repo" 'rev = "topic";')"
  withConfig "allow-dirty = false" refused "fetchTree of a work tree with changes, which allow-dirty forbids" "$(gitInput "$dirty")"
  if upstreamAtLeast 2.34.9; then
    value "fetchTree of a work tree as a set" "$(gitInput "$repo")"
    value "fetchTree of a tag" "$(gitInput "$repo" 'ref = "refs/tags/v1";')"
    value "fetchTree of a revision held to its NAR hash" "$(gitInput "$repo" "rev = \"$rev\"; narHash = \"$repoHash\";")"
    refused "fetchTree of a revision of another NAR hash" "$(gitInput "$repo" "rev = \"$rev\"; narHash = \"$wrongHash\";")"
    value "fetchTree of a shallow clone as a set" "$(gitInput "$fixture/shallow")"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a branch" "$(gitInput "$repo" 'ref = "topic";')"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a work tree" "$(gitInput "$repo")"
    withConfig "pure-eval = true" value "fetchTree in pure mode of a work tree a NAR hash checks" "$(gitInput "$repo" "narHash = \"$repoHash\";")"
    refused "fetchTree of a revision the repository has not" "$(gitInput "$repo" "rev = \"$someRev\";")"
    refused "fetchTree of a branch the repository has not" "$(gitInput "$repo" 'ref = "absent";')"
    refused "fetchTree of a directory that is no repository" "$(gitInput "$tree")"
    refused "fetchTree of a repository with a name" "$(gitInput "$repo" 'name = "parity";')"
  fi
  if upstreamAtLeast 2.36.1; then
    value "fetchTree of a revision with the count and time a lock file gives" "$(gitInput "$repo" "rev = \"$rev\"; revCount = 9; lastModified = 5;")"
    refused "fetchTree of a shallow clone as a string" "$(fetched "git+file://$fixture/shallow")"
  fi
  echo

  echo "== fetchTree of a tarball =="
  local archive
  for archive in times.tar times.tar.gz times.tar.xz times.tar.bz2 directory.tar several.tar epoch.tar before.tar pax.tar global.tar local.zip seconds.zip; do
    value "fetchTree of the archive $archive" "$(tarballInput "$archives/$archive")"
  done
  # Five hours behind UTC, in a zone that needs no database.
  TZ=EST5 value "fetchTree of a zip whose times are another zone's" "$(tarballInput "$archives/local.zip")"
  TZ=EST5 value "fetchTree of a zip whose times are seconds, in another zone" "$(tarballInput "$archives/seconds.zip")"
  value "fetchTree of a tarball as a string" "$(fetched "tarball+file://$archives/times.tar.gz")"
  value "fetchTree of a tarball as a string with no scheme of its own" "$(fetched "file://$archives/times.tar.gz")"
  value "fetchTree of a tarball with the revision it is of, as a set" "$(tarballInput "$archives/times.tar" "rev = \"$someRev\"; revCount = 3; lastModified = 5;")"
  value "fetchTree of a tarball with the revision it is of, as a string" "$(fetched "file://$archives/times.tar?rev=$someRev&revCount=3&lastModified=5")"
  refused "fetchTree of a tarball of another NAR hash" "$(tarballInput "$archives/times.tar" "narHash = \"$wrongHash\";")"
  value "fetchTree of a tarball whose server names where it stays" "$(fetched "http://127.0.0.1:$serverPort/latest.tar.gz")"
  value "fetchTree of a tarball whose server sends it elsewhere" "$(fetched "http://127.0.0.1:$serverPort/moved.tar.gz")"
  # Upstream reads the Link header for fetchTarball too, and nova-nix, whose
  # fetchTarball takes the tarball as it is, does not.  2.36.1 leaves the name
  # out for it.
  local storedAs=named
  ! upstreamAtLeast 2.36.1 || storedAs=source
  apart "0:\"/nix/store/*-$storedAs\"" '0:"/nix/store/*-named"' meant "fetchTarball, with a name, of a tarball whose server names where it stays" \
    "builtins.fetchTarball { name = \"named\"; url = \"http://127.0.0.1:$serverPort/latest.tar.gz\"; }"
  apart "1:error: tarball 'Link' headers that redirect to non-tarball URLs are not supported" '0:"/nix/store/*-source"' \
    meant "fetchTarball of a tarball whose server names a repository as where it stays" \
    "builtins.fetchTarball \"http://127.0.0.1:$serverPort/repository.tar.gz\""
  refused "fetchTree of a tarball that is no archive" "$(tarballInput "$tree/data.txt")"
  refused "fetchTree of a file as a string, which names a tarball" "$(fetched "file://$tree/data.txt")"
  refused "fetchTree of a tarball with an attribute no tarball has" "$(tarballInput "$archives/times.tar" 'ref = "main";')"
  if upstreamAtLeast 2.34.9; then
    value "fetchTree of a tarball held to its NAR hash" "$(tarballInput "$archives/times.tar" "narHash = \"$archiveHash\";")"
    value "fetchTree of a tarball held to its NAR hash, as a string" "$(fetched "file://$archives/times.tar?narHash=$encodedHash")"
    withConfig "pure-eval = true" value "fetchTree in pure mode of a tarball a NAR hash locks" "$(tarballInput "$archives/times.tar" "narHash = \"$archiveHash\";")"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a tarball with no NAR hash" "$(tarballInput "$archives/times.tar")"
    refused "fetchTree of a tarball that is not there" "$(tarballInput "$archives/absent.tar")"
    refused "fetchTree of a tarball that is a directory" "$(tarballInput "$tree")"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "fetchTree of a tarball its server has not" "$(fetched "http://127.0.0.1:$serverPort/absent.tar.gz")"
    refused "fetchTree of a tarball that is a repository" "$(tarballInput "$repo")"
  fi
  echo

  echo "== fetchTree of a file =="
  value "fetchTree of a file as a string" "$(fetched "file+file://$tree/data.txt")"
  value "fetchTree of a file as a set" "$(fileInput "$tree/data.txt")"
  value "fetchTree of a file that is executable" "$(fileInput "$tree/run.sh")"
  value "fetchTree of an archive as a file" "$(fileInput "$archives/times.tar")"
  value "fetchTree of a file held to its NAR hash" "$(fileInput "$tree/data.txt" "narHash = \"$(narHash "$tree/data.txt")\";")"
  value "fetchTree of a file with the time a lock file gives" "$(fileInput "$tree/data.txt" 'lastModified = 5;')"
  refused "fetchTree of a file of another NAR hash" "$(fileInput "$tree/data.txt" "narHash = \"$wrongHash\";")"
  withConfig "pure-eval = true" value "fetchTree in pure mode of a file a NAR hash locks" "$(fileInput "$tree/data.txt" "narHash = \"$(narHash "$tree/data.txt")\";")"
  if upstreamAtLeast 2.34.9; then
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a file with no NAR hash" "$(fileInput "$tree/data.txt")"
    refused "fetchTree of a file that is not there" "$(fileInput "$tree/absent")"
  fi
  echo

  echo "== fetchTree of a forge's repository =="
  # Each is a few small files at a commit.
  local github='owner = "NixOS"; repo = "flake-registry"' githubRev=0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94
  value "fetchTree of a GitHub repository as a string" "$(fetched "github:NixOS/flake-registry/$githubRev")"
  value "fetchTree of a GitHub repository as a set" "$(treeOf "{ type = \"github\"; $github; rev = \"$githubRev\"; }")"
  fromHost gitlab.com value "fetchTree of a GitLab repository" "$(treeOf '{ type = "gitlab"; owner = "rycee"; repo = "nmd"; rev = "abb15317ebd17e5a0a7dd105e2ce52f2700185a8"; }')"
  fromHost git.sr.ht value "fetchTree of a SourceHut repository" "$(treeOf '{ type = "sourcehut"; owner = "~rycee"; repo = "nmd"; rev = "055e814ac35379dece164a8413d336b57c5d2e0c"; }')"
  withConfig "pure-eval = true" value "fetchTree in pure mode of a GitHub revision" "$(fetched "github:NixOS/flake-registry/$githubRev")"
  refused "fetchTree of a GitHub repository with no owner" "$(treeOf '{ type = "github"; repo = "flake-registry"; }')"
  refused "fetchTree of a GitHub repository with an attribute it has not" "$(treeOf "{ type = \"github\"; $github; shallow = true; }")"
  if upstreamAtLeast 2.34.9; then
    refused "fetchTree of a GitHub repository of another NAR hash" "$(treeOf "{ type = \"github\"; $github; rev = \"$githubRev\"; narHash = \"$wrongHash\"; }")"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a GitHub repository with no revision" "$(treeOf "{ type = \"github\"; $github; }")"
    withConfig "pure-eval = true" refused "fetchTree in pure mode of a GitHub branch" "$(fetched "github:NixOS/flake-registry/master")"
    withConfig "pure-eval = true${newline}trust-tarballs-from-git-forges = false" refused "fetchTree in pure mode of a GitHub revision whose archive is not trusted" "$(fetched "github:NixOS/flake-registry/$githubRev")"
    refused "fetchTree of a GitHub repository at a branch and a revision" "$(treeOf "{ type = \"github\"; $github; ref = \"master\"; rev = \"$githubRev\"; }")"
  fi
  echo

  echo "== fetchTree of a flake ID =="
  # The global registry is a file of the fixture's for these rows, and the
  # user's another.
  registry() {
    printf '{"flakes":[{"from":{"id":"%s","type":"indirect"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$1" "$tree"
  }
  registry global >"$fixture/registry.json"
  registry user >"$HOME/.config/nix/registry.json"
  local global="flake-registry = $fixture/registry.json"
  withConfig "$global" value "fetchTree of a flake ID the global registry holds" "$(fetched "flake:global")"
  withConfig "$global" value "fetchTree of a flake ID as a set" "$(treeOf '{ type = "indirect"; id = "global"; }')"
  withConfig "$global" refused "fetchTree of a flake ID no registry holds" "$(fetched "flake:absent")"
  if upstreamAtLeast 2.34.9; then
    withConfig "$global" refused "fetchTree of a flake ID the user's registry alone holds" "$(fetched "flake:user")"
    withConfig "$global${newline}pure-eval = true" refused "fetchTree in pure mode of a flake ID" "$(fetched "flake:global")"
  fi
  rm "$HOME/.config/nix/registry.json"
  echo

  echo "== what fetchTree refuses of any input =="
  refused "fetchTree of a list" "$(treeOf '[ ]')"
  refused "fetchTree of a type no scheme has" "$(treeOf '{ type = "parity"; url = "x"; }')"
  refusedAtPosition "fetchTree of a type that is an integer" "$(treeOf '{ type = 1; }')"
  refused "fetchTree of a URL no scheme has" "$(fetched "parity:x")"
  withConfig "restrict-eval = true" refused "fetchTree in restricted mode of a URI that is not allowed" "$(gitInput "$repo" "rev = \"$rev\";")"
  withConfig "restrict-eval = true${newline}allowed-uris = git+file://$fixture/" value "fetchTree in restricted mode of a URI below an allowed one" "$(gitInput "$repo" "rev = \"$rev\";")"
  # A later setting stands over an earlier one.
  withConfig "experimental-features = fetch-tree" value "fetchTree needs no flakes for a set of a Git input" "$(gitInput "$repo" "rev = \"$rev\";")"
  withConfig "experimental-features = fetch-tree" refused "fetchTree needs flakes for a string" "$(fetched "git+file://$repo")"
  withConfig "experimental-features = fetch-tree" refused "fetchTree needs flakes for a path" "$(pathInput "$tree")"
  withConfig "experimental-features =" refusedAtPosition "fetchTree needs its feature" "$(gitInput "$repo")"
  if upstreamAtLeast 2.34.9; then
    refused "fetchTree of a set with no type" "$(treeOf "{ path = \"$tree\"; }")"
    refused "fetchTree of a negative integer" "$(pathInput "$tree" 'lastModified = -1;')"
    refused "fetchTree of an attribute that is a list" "$(pathInput "$tree" 'rev = [ ];')"
    refused "fetchTree of an input that says it is final" "$(pathInput "$tree" '__final = true;')"
    refused "fetchTree of a string that is no URL" "$(fetched "parity")"
  fi
  echo

  kill "$serverPid" 2>/dev/null
  wait "$serverPid" 2>/dev/null
  serverPid=""
}

# A repository with a flake Git does not track.
makeForgotten() {
  git init --quiet "$fixture/forgotten"
  printf '{ outputs = { self }: { value = 1; }; }\n' >"$fixture/forgotten/flake.nix"
}

# Commit a flake of the fixture, by its name, in a repository of its own of
# that name.
committed() {
  cp -Rp "$flakes/$1" "$fixture/$1"
  git init --quiet "$fixture/$1"
  commitAll "$fixture/$1" >/dev/null
}

# A flake of the fixture as builtins.getFlake gives it, by its name.
got() { printf '(builtins.getFlake "path:%s/%s")' "$flakes" "$1"; }

# A row of the output `value` of a flake made for it: what checks the row,
# its label, the flake's name, its flake.nix and, if it has one, its
# flake.lock.
ofFlake() {
  local check=$1 rowLabel=$2
  shift 2
  flake "$@"
  "$check" "$rowLabel" "$(got "$1").value"
}

# The metadata a flake or an input has, in place of its outputs.
metadata='f: builtins.removeAttrs f.sourceInfo [ "outPath" ] // { type = f._type or null; path = f.outPath; source = f.sourceInfo.outPath; }'

evalCases() {
  local entry lockedInput someRev=0123456789abcdef0123456789abcdef01234567
  makeInputs
  makeSources
  makeForgotten
  entry=$(pathNode leaf leaf)
  lockedInput="{ inputs.leaf.url = \"path:$flakes/leaf\"; outputs = { self, leaf }: { value = leaf.value; }; }"

  echo "== getFlake of a locked flake =="
  value "getFlake of a flake with no inputs" "$(got leaf).value"
  value "getFlake of a flake with an input" "$(got a).value"
  value "getFlake of a flake whose input has an input" "$(got deep).value"
  flake sharing "{
    inputs = { a.url = \"path:$flakes/a\"; b.url = \"path:$flakes/b\"; };
    outputs = { self, a, b }: { value = [ a.value b.value (a.leafPath == b.leafPath) ]; };
  }" "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(pathNode b b '{"leaf":"leaf"}'),$entry,$(rootNode '{"a":"a","b":"b"}')")"
  value "getFlake of a flake whose inputs share a node" "$(got sharing).value"
  flake following "{
    inputs = { leaf.url = \"path:$flakes/other\"; a = { url = \"path:$flakes/a\"; inputs.leaf.follows = \"leaf\"; }; };
    outputs = { self, leaf, a }: { value = [ leaf.value a.value a.inputs.leaf.value ]; };
  }" "$(lockOf "$(pathNode a a '{"leaf":["leaf"]}'),$(pathNode leaf other),$(rootNode '{"a":"a","leaf":"leaf"}')")"
  value "getFlake of a flake whose input's input follows its own" "$(got following).value"
  flake reaching "{
    inputs = { a.url = \"path:$flakes/a\"; leaf.follows = \"a/leaf\"; };
    outputs = { self, leaf, a }: { value = [ leaf.value (leaf.outPath == a.leafPath) ]; };
  }" "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$entry,$(rootNode '{"a":"a","leaf":["a","leaf"]}')")"
  value "getFlake of a flake whose input follows its input's" "$(got reaching).value"
  flake itself "{
    inputs.a = { url = \"path:$flakes/a\"; inputs.leaf.follows = \"\"; };
    outputs = { self, a }: { value = \"the root\"; under = a.value; };
  }" "$(lockOf "$(pathNode a a '{"leaf":[]}'),$(rootNode '{"a":"a"}')")"
  value "getFlake of a flake whose input's input follows the flake itself" "$(got itself).under"
  flake plain "{
    inputs = { source = { url = \"path:$flakes/leaf\"; flake = false; }; file = { url = \"file+file://$flakes/leaf/flake.nix\"; flake = false; }; };
    outputs = { self, source, file }: {
      value = map (input: { names = builtins.attrNames input; path = input.outPath; inherit (input) narHash; inner = input.sourceInfo.outPath; }) [ source file ];
      read = builtins.readFile file == builtins.readFile (source + \"/flake.nix\");
    };
  }" "$(lockOf "$(pathNode source leaf '{}' ',"flake":false'),\"file\":{\"flake\":false,\"locked\":{\"narHash\":\"$(narHash "$flakes/leaf/flake.nix")\",\"type\":\"file\",\"url\":\"file://$flakes/leaf/flake.nix\"},\"original\":{\"type\":\"file\",\"url\":\"file://$flakes/leaf/flake.nix\"}},$(rootNode '{"file":"file","source":"source"}')")"
  value "getFlake of a flake that reads an input that is a file" "$(got plain).read"
  flake defaulted "{ outputs = { self, leaf ? null, ... }@inputs: { value = builtins.attrNames inputs; }; }" \
    "$(lockOf "\"leaf\":{\"locked\":{\"lastModified\":$fixtureTime,\"narHash\":\"$(narHash "$flakes/leaf")\",\"path\":\"$flakes/leaf\",\"type\":\"path\"},\"original\":{\"id\":\"leaf\",\"type\":\"indirect\"}},$(rootNode '{"leaf":"leaf"}')")"
  value "getFlake of a flake whose outputs' argument names its input" "$(got defaulted).value"
  if upstreamAtLeast 2.34.9; then
    flake overriding "{
      inputs.deep = { url = \"path:$flakes/deep\"; inputs.a.inputs.leaf.url = \"path:$flakes/other\"; };
      outputs = { self, deep }: { value = deep.value; };
    }" "$(lockOf "$(pathNode deep deep '{"a":"a"}'),$(pathNode a a '{"leaf":"leaf"}'),$(pathNode leaf other),$(rootNode '{"deep":"deep"}')")"
    value "getFlake of a flake that overrides an input two levels down" "$(got overriding).value"
    value "getFlake of a flake with inputs that are no flakes" "$(got plain).value"
    flake relative "{
      inputs = { sub.url = \"path:./sub\"; plain = { url = \"path:./sub/plain\"; flake = false; }; };
      outputs = { self, sub, plain }: { value = sub.value; read = builtins.readFile (plain + \"/data.txt\"); within = sub.sourceInfo.outPath == self.outPath; subPath = sub.outPath; };
    }" "$(lockOf "\"sub\":{\"inputs\":{\"up\":\"up\"},\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[]},\"up\":{\"locked\":{\"path\":\"../up\",\"type\":\"path\"},\"original\":{\"path\":\"../up\",\"type\":\"path\"},\"parent\":[\"sub\"]},\"plain\":{\"flake\":false,\"locked\":{\"path\":\"./sub/plain\",\"type\":\"path\"},\"original\":{\"path\":\"./sub/plain\",\"type\":\"path\"},\"parent\":[]},$(rootNode '{"plain":"plain","sub":"sub"}')")"
    mkdir -p "$flakes/relative/sub/plain" "$flakes/relative/up"
    printf '{ inputs.up.url = "path:../up"; outputs = { self, up }: { value = "sub over ${up.value}"; }; }\n' >"$flakes/relative/sub/flake.nix"
    printf '{ outputs = { self }: { value = "up"; }; }\n' >"$flakes/relative/up/flake.nix"
    printf 'plain\n' >"$flakes/relative/sub/plain/data.txt"
    settle "$flakes/relative"
    value "getFlake of a flake with a relative path input that has one" "$(got relative).value"
    value "getFlake of a flake with a relative path input that is no flake" "$(got relative).read"
    value "getFlake gives a relative path input its parent's source" "let f = $(got relative); in [ f.within f.subPath ]"
    flake holder '{ outputs = { self }: { value = "the root"; }; }'
    mkdir "$flakes/holder/sub"
    cp "$flakes/a/flake.nix" "$flakes/a/flake.lock" "$flakes/holder/sub"
    settle "$flakes/holder"
    value "getFlake of a flake in a subdirectory" "(builtins.getFlake \"path:$flakes/holder?dir=sub\").value"
    value "getFlake gives a flake in a subdirectory its source and its own path" "let f = builtins.getFlake \"path:$flakes/holder?dir=sub\"; in [ f.outPath f.sourceInfo.outPath ]"
    flake below "{ inputs.sub.url = \"path:$flakes/holder?dir=sub\"; outputs = { self, sub }: { value = sub.value; subPath = sub.outPath; }; }" \
      "$(lockOf "\"sub\":{\"inputs\":{\"leaf\":\"leaf\"},\"locked\":{\"dir\":\"sub\",\"lastModified\":$fixtureTime,\"narHash\":\"$(narHash "$flakes/holder")\",\"path\":\"$flakes/holder\",\"type\":\"path\"},\"original\":{\"dir\":\"sub\",\"path\":\"$flakes/holder\",\"type\":\"path\"}},$entry,$(rootNode '{"sub":"sub"}')")"
    value "getFlake of a flake whose input is in a subdirectory" "let f = $(got below); in [ f.value f.subPath ]"
  fi
  echo

  echo "== what a flake holds =="
  value "getFlake gives a flake these attributes" "builtins.attrNames $(got a)"
  value "getFlake gives a path flake this metadata" "($metadata) $(got a)"
  value "getFlake gives an input this metadata" "($metadata) $(got a).inputs.leaf"
  flake knowing "{ outputs = { self }: { value = { names = builtins.attrNames self; inputs = builtins.attrNames self.inputs; outputs = builtins.attrNames self.outputs; path = self.outPath; inherit (self) lastModifiedDate _type; text = \"\${self}\"; nix = builtins.pathExists \"\${self}/flake.nix\"; }; }; }"
  value "getFlake gives the outputs this self" "$(got knowing).value"
  flake naming '{ outputs = { self }: { outPath = "mine"; narHash = "mine"; lastModified = "mine"; inputs = "mine"; _type = "mine"; value = self.outputs.outPath; }; }'
  value "getFlake puts its own attributes over a flake's outputs of the same names" "let f = $(got naming); in [ f.outPath f.narHash f.lastModified f.inputs f._type f.value ]"
  repoFlake=$fixture/repo-flake
  git init --quiet "$repoFlake"
  cp "$flakes/knowing/flake.nix" "$repoFlake"
  flakeRev=$(commitAll "$repoFlake")
  value "getFlake gives a Git flake this metadata" "($metadata) (builtins.getFlake \"git+file://$repoFlake\")"
  value "getFlake of a revision of a Git flake" "($metadata) (builtins.getFlake \"git+file://$repoFlake?rev=$flakeRev\")"
  value "getFlake gives a Git flake's outputs this self" "(builtins.getFlake \"git+file://$repoFlake?rev=$flakeRev\").value"
  cp -Rp "$repoFlake" "$fixture/dirty-flake"
  printf 'changed\n' >"$fixture/dirty-flake/added"
  git -C "$fixture/dirty-flake" add added
  value "getFlake gives a Git flake with changes this metadata" "($metadata) (builtins.getFlake \"git+file://$fixture/dirty-flake\")"
  local superFlakeRev
  # A flake may ask for its own source to be fetched with its submodules.
  git init --quiet "$fixture/super-flake"
  git -C "$fixture/super-flake" submodule --quiet add "file://$repoFlake" module
  printf '{ inputs.self.submodules = true; outputs = { self }: { value = [ self.submodules (builtins.readDir ./module) ]; }; }\n' >"$fixture/super-flake/flake.nix"
  superFlakeRev=$(commitAll "$fixture/super-flake")
  # And it is an input whose lock file gives the NAR hash of what it holds
  # with them, or without them.
  local checkout=$fixture/super-checkout withModule withoutModule
  cp -Rp "$fixture/super-flake" "$checkout"
  rm -rf "$checkout/.git" "$checkout/module/.git"
  withModule=$(narHash "$checkout")
  rm "$checkout/module/flake.nix"
  withoutModule=$(narHash "$checkout")
  ofSuper() {
    ofFlake "$1" "$2" "$3" "{ inputs.super.url = \"git+file://$fixture/super-flake\"; outputs = { self, super }: { value = super.value; }; }" \
      "$(lockOf "\"super\":{\"locked\":{\"lastModified\":$fixtureTime,\"narHash\":\"$4\",\"ref\":\"refs/heads/main\",\"rev\":\"$superFlakeRev\",\"revCount\":1,\"submodules\":true,\"type\":\"git\",\"url\":\"file://$fixture/super-flake\"},\"original\":{\"type\":\"git\",\"url\":\"file://$fixture/super-flake\"}},$(rootNode '{"super":"super"}')")"
  }
  ofSuper value "getFlake of an input with submodules, locked with their NAR hash" super-locked "$withModule"
  if upstreamAtLeast 2.34.9; then
    value "getFlake of a path with the revision it was exported from" "($metadata) (builtins.getFlake \"path:$flakes/leaf?rev=$someRev&revCount=3&lastModified=5\")"
    ofSuper refused "getFlake of an input with submodules, locked with the NAR hash without them" super-forged "$withoutModule"
    value "getFlake of a flake that asks for its submodules" "(builtins.getFlake \"git+file://$fixture/super-flake\").value"
    # nova-nix reads a work tree with its submodules from its last commit.
    cp -Rp "$fixture/super-flake" "$fixture/dirty-super"
    printf '{ inputs.self.submodules = true; outputs = { self }: { value = "changed"; }; }\n' >"$fixture/dirty-super/flake.nix"
    apart '0:"the files"' '0:"the last commit"' meant "getFlake of a flake with changes that asks for its submodules" \
      "let f = builtins.getFlake \"git+file://$fixture/dirty-super\"; in if f.value == \"changed\" && f ? dirtyRev then \"the files\" else if f ? rev then \"the last commit\" else \"neither\""
    ofFlake value "getFlake of a path that asks for its submodules" super-path '{ inputs.self.submodules = true; outputs = { self }: { value = self ? submodules; }; }'
  fi
  if upstreamAtLeast 2.36.1; then
    flake within '{ outputs = { self }: { value = (builtins.getFlake ./sub).value; }; }'
    mkdir "$flakes/within/sub"
    printf '{ outputs = { self }: { value = "within"; }; }\n' >"$flakes/within/sub/flake.nix"
    settle "$flakes/within"
    value "getFlake of a path in the source of a flake" "$(got within).value"
    refused "getFlake of a path outside the store" "(builtins.getFlake $flakes/a).value"
  fi
  echo

  echo "== links and .. on the way to a flake =="
  mkdir "$flakes/linked-out" "$flakes/linked-within" "$flakes/linked-directory"
  ln -s "$flakes/leaf/flake.nix" "$flakes/linked-out/flake.nix"
  cp "$flakes/leaf/flake.nix" "$flakes/linked-within/real.nix"
  ln -s real.nix "$flakes/linked-within/flake.nix"
  cp -Rp "$flakes/linked-within" "$flakes/linked-root"
  ln -sf /real.nix "$flakes/linked-root/flake.nix"
  cp -Rp "$flakes/linked-within" "$flakes/linked-above"
  ln -sf ../../../../../../../../../../../../real.nix "$flakes/linked-above/flake.nix"
  ln -s "$flakes/leaf" "$flakes/linked-directory/out"
  settle "$flakes/linked-out"
  settle "$flakes/linked-within"
  settle "$flakes/linked-root"
  settle "$flakes/linked-above"
  settle "$flakes/linked-directory"
  value "getFlake of a flake.nix that links to a file beside it" "$(got linked-within).value"
  # Upstream follows these two links on the host, which has no such file, and
  # nova-nix within the flake's source, so that nothing outside it is read.
  apart "1:error: path '/real.nix' does not exist" '0:"leaf"' \
    meant "getFlake of a flake.nix that links to a file beside it as if its source were the root" "$(got linked-root).value"
  apart "1:error: path '/real.nix' does not exist" '0:"leaf"' \
    meant "getFlake of a flake.nix that links to a file beside it by more .. than there are directories" "$(got linked-above).value"
  lockOf "$entry,$(rootNode '{"leaf":"leaf"}')" >"$fixture/outside.lock"
  flake linked-lock "$lockedInput"
  cp "$fixture/outside.lock" "$flakes/linked-lock/other.lock"
  ln -s other.lock "$flakes/linked-lock/flake.lock"
  settle "$flakes/linked-lock"
  flake linked-lock-out "$lockedInput"
  ln -s "$fixture/outside.lock" "$flakes/linked-lock-out/flake.lock"
  settle "$flakes/linked-lock-out"
  mkdir -p "$flakes/linked-lock-directory/real"
  ln -s real "$flakes/linked-lock-directory/door"
  printf '%s\n' "$lockedInput" >"$flakes/linked-lock-directory/real/flake.nix"
  cp "$fixture/outside.lock" "$flakes/linked-lock-directory/real/flake.lock"
  settle "$flakes/linked-lock-directory"
  refused "getFlake of a flake.lock that links to a file beside it" "$(got linked-lock).value"
  refused "getFlake of a flake.lock that links out of its source" "$(got linked-lock-out).value"
  if upstreamAtLeast 2.34.9; then
    value "getFlake of a flake whose ?dir= climbs above its root" "(builtins.getFlake \"path:$flakes/holder?dir=../sub\").value"
    value "getFlake of a flake whose ?dir= climbs far above its root" "(builtins.getFlake \"path:$flakes/holder?dir=../../../../../../sub\").value"
    refused "getFlake of a flake.nix that links out of its source" "$(got linked-out).value"
    # The paths in a flake.nix that is found through a linked directory start
    # at that directory by the link's name, and its lock file has them so.
    flake linked-version '{
      inputs.data = { url = ./data; flake = false; };
      outputs = { self, data }: { value = [ (import ../common.nix) (toString ./.) (builtins.readFile (data + "/x")) ]; };
    }' "$(lockOf "\"data\":{\"flake\":false,\"locked\":{\"path\":\"current/data\",\"type\":\"path\"},\"original\":{\"path\":\"current/data\",\"type\":\"path\"},\"parent\":[]},$(rootNode '{"data":"data"}')")"
    mkdir -p "$flakes/linked-version/versions/3/data"
    mv "$flakes/linked-version/flake.nix" "$flakes/linked-version/versions/3"
    ln -s versions/3 "$flakes/linked-version/current"
    ln -s current/flake.nix "$flakes/linked-version/flake.nix"
    printf '"beside the link"\n' >"$flakes/linked-version/common.nix"
    printf '"beside the version"\n' >"$flakes/linked-version/versions/common.nix"
    printf 'data\n' >"$flakes/linked-version/versions/3/data/x"
    settle "$flakes/linked-version"
    answered "getFlake of a flake.nix that links to one in a linked directory" "$(got linked-version).value"
    refused "getFlake of a flake whose ?dir= is a link out of its source" "(builtins.getFlake \"path:$flakes/linked-directory?dir=out\").value"
    # An input that is no flake and in a directory has a path of its own below
    # its source's.  Upstream gives it the source's until its entry is written.
    local undirected="{ inputs.t = { url = \"path:$tree?dir=directory\"; flake = false; }; outputs = { self, t }: { value = t.outPath == t.sourceInfo.outPath; }; }"
    apart '0:true' '0:false' ofFlake meant "getFlake of an input in a directory that is no flake" undirected "$undirected"
    ofFlake value "getFlake of a locked input in a directory that is no flake" undirected-locked "$undirected" \
      "$(lockOf "\"t\":{\"flake\":false,\"locked\":{\"dir\":\"directory\",\"lastModified\":$fixtureTime,\"narHash\":\"$(narHash "$tree")\",\"path\":\"$tree\",\"type\":\"path\"},\"original\":{\"dir\":\"directory\",\"path\":\"$tree\",\"type\":\"path\"}},$(rootNode '{"t":"t"}')")"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "getFlake of a flake.lock below a directory that is a link" "(builtins.getFlake \"path:$flakes/linked-lock-directory?dir=door\").value"
  fi
  echo

  echo "== what evaluating a flake leaves alone =="
  flake lazy "{
    inputs = { leaf.url = \"path:$flakes/leaf\"; gone.url = \"path:$fixture/gone\"; };
    outputs = { self, leaf, gone }: { value = leaf.value; names = builtins.attrNames self.inputs; used = gone.value; };
  }" "$(lockOf "$entry,\"gone\":{\"locked\":{\"lastModified\":1,\"narHash\":\"$wrongHash\",\"path\":\"$fixture/gone\",\"type\":\"path\"},\"original\":{\"path\":\"$fixture/gone\",\"type\":\"path\"}},$(rootNode '{"gone":"gone","leaf":"leaf"}')")"
  value "getFlake does not fetch an input nothing uses" "$(got lazy).value"
  value "getFlake names an input it has not fetched" "$(got lazy).names"
  flake throwing '{ outputs = { self }: { value = "read"; other = throw "evaluated"; }; }'
  value "getFlake leaves an output that throws" "$(got throwing).value"
  if upstreamAtLeast 2.34.9; then
    flake forged "$lockedInput" "$(lockOf "\"leaf\":{\"locked\":{\"lastModified\":$fixtureTime,\"narHash\":\"$wrongHash\",\"path\":\"$flakes/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
    refused "getFlake holds an input to the NAR hash its lock file gives" "$(got forged).value"
    # An archive and a file, each locked to a hash it has not.
    lockedTo() {
      ofFlake refused "getFlake holds an input that is $1 to the NAR hash its lock file gives" "forged-$2" \
        "{ inputs.t = { url = \"$3\"; flake = false; }; outputs = { self, t }: { value = t.outPath; }; }" \
        "$(lockOf "\"t\":{\"flake\":false,\"locked\":{\"narHash\":\"$wrongHash\",\"type\":\"$2\",\"url\":\"$4\"},\"original\":{\"type\":\"$2\",\"url\":\"$4\"}},$(rootNode '{"t":"t"}')")"
    }
    lockedTo "a tarball" tarball "file://$archives/times.tar" "file://$archives/times.tar"
    lockedTo "a file" file "file+file://$tree/data.txt" "file://$tree/data.txt"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "getFlake fetches an input once it is used" "$(got lazy).used"
  fi
  echo

  echo "== getFlake in pure and impure evaluation =="
  withConfig "pure-eval = true" value "getFlake in pure mode of a flake a NAR hash locks" "(builtins.getFlake \"path:$flakes/leaf?narHash=$(encoded "$(narHash "$flakes/leaf")")\").value"
  withConfig "pure-eval = true" value "getFlake in pure mode of a revision of a Git flake" "(builtins.getFlake \"git+file://$repoFlake?rev=$flakeRev\") ? value"
  withConfig "pure-eval = true" refused "getFlake in pure mode of a path" "$(got leaf).value"
  flake unlocked "$lockedInput"
  withConfig "pure-eval = true" refused "getFlake in pure mode of a flake whose input is not locked" "(builtins.getFlake \"path:$flakes/unlocked?narHash=$(encoded "$(narHash "$flakes/unlocked")")\").value"
  value "getFlake of a flake whose input is not locked locks it for itself" "$(got unlocked).value"
  withConfig "restrict-eval = true" value "getFlake in restricted mode of a flake whose input is not locked" "$(got unlocked).value"
  withConfig "restrict-eval = true${newline}allowed-uris = path:$flakes/" value "getFlake in restricted mode of a flake whose locked input is allowed" "$(got a).value"
  refused "getFlake of a flake ID no registry holds" '(builtins.getFlake "parity").value'
  refused "getFlake of a relative path as a string" '(builtins.getFlake "./flakes/leaf").value'
  refused "getFlake of an empty string" '(builtins.getFlake "").value'
  refusedAtPosition "getFlake of a set" 'builtins.getFlake { }'
  refused "getFlake of a directory that is no flake" "(builtins.getFlake \"path:$fixture/nothing\").value"
  if upstreamAtLeast 2.34.9; then
    # The interpolation is Nix's, not the shell's.
    # shellcheck disable=SC2016
    refusedAtPosition "getFlake of a string with a context" 'builtins.getFlake "path:${builtins.toFile "x" ""}"'
    withConfig "experimental-features = nix-command fetch-tree" refused "getFlake needs its feature" "(builtins.getFlake \"path:$flakes/leaf\").value"
    withConfig "restrict-eval = true" refused "getFlake in restricted mode of a flake whose locked input is not allowed" "$(got a).value"
    # The flake beside it is there on disk, and not beside its copy.
    flake outside '{ outputs = { self }: { value = "outside"; }; }'
    flake leaving '{ inputs.outside.url = "path:../outside"; outputs = { self, outside }: { value = outside.value; }; }'
    # Upstream reads on from the copy's place in the store, and nova-nix
    # refuses to leave the copy.
    local kept="1:error: '../outside' leads out of the source tree '/nix/store/*-source'"
    apart "1:error: access to absolute path '/nix/store/outside/flake.nix' is forbidden in pure evaluation mode (use '--impure' to override)" "$kept" \
      withConfig "pure-eval = true" meant "getFlake in pure mode of a flake whose relative input leaves its source" "(builtins.getFlake \"path:$flakes/leaving?narHash=$(encoded "$(narHash "$flakes/leaving")")\").value"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "getFlake of a path that is not there" "(builtins.getFlake \"path:$fixture/gone\").value"
    apart "1:error: path '/nix/store/outside/flake.nix' does not exist" "$kept" \
      meant "getFlake of a flake whose relative input leaves its source" "$(got leaving).value"
  fi
  echo

  echo "== what a flake.nix must be =="
  ofFlake refused "a flake.nix with no outputs" no-outputs '{ description = "x"; }'
  ofFlake refused "a flake.nix whose outputs are a set" set-outputs '{ outputs = { value = 1; }; }'
  ofFlake refused "a flake.nix whose outputs are a call" called-outputs '{ outputs = (x: x) ({ self }: { value = 1; }); }'
  ofFlake refused "a flake.nix whose outputs are no set" integer-outputs '{ outputs = { self }: 1; }'
  ofFlake refused "a flake.nix that is a function" function '{ self }: { outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix that is a let" let 'let value = 1; in { outputs = { self }: { inherit value; }; }'
  ofFlake value "a flake.nix that is a recursive set" recursive 'rec { outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix whose description is an integer" integer-description '{ description = 1; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix whose description is a call" called-description '{ description = "a" + "b"; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix with an attribute no flake has" unknown-attribute '{ parity = 1; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix whose inputs are a list" list-inputs '{ inputs = [ ]; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix whose inputs are a let" let-inputs '{ inputs = let x = { }; in x; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix with an input that is a string" string-input "{ inputs.leaf = \"path:$flakes/leaf\"; outputs = { self, leaf }: { value = 1; }; }"
  ofFlake refused "a flake.nix with an input whose URL is no flake reference" malformed-url '{ inputs.leaf.url = "parity:x:y"; outputs = { self, leaf }: { value = 1; }; }'
  ofFlake refused "a flake.nix with an input with an attribute it has not" unknown-input-attribute "{ inputs.leaf = { url = \"path:$flakes/leaf\"; parity = \"x\"; }; outputs = { self, leaf }: { value = 1; }; }"
  ofFlake refused "a flake.nix with an input with an attribute that is a list" list-input-attribute "{ inputs.leaf = { type = \"path\"; path = [ ]; }; outputs = { self, leaf }: { value = 1; }; }"
  ofFlake refused "a flake.nix with an input with a negative attribute" negative-input-attribute "{ inputs.leaf = { type = \"path\"; path = \"$flakes/leaf\"; lastModified = -1; }; outputs = { self, leaf }: { value = 1; }; }"
  ofFlake refused "a flake.nix with an input that follows none" follows-absent '{ inputs.leaf.follows = "absent"; outputs = { self, leaf }: { value = 1; }; }'
  ofFlake refused "a flake.nix with an input whose flake is a string" string-flake "{ inputs.leaf = { url = \"path:$flakes/leaf\"; flake = \"no\"; }; outputs = { self, leaf }: { value = 1; }; }"
  ofFlake refused "a flake.nix whose nixConfig is a list" list-config '{ nixConfig = [ ]; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix with a setting that is a set" set-setting '{ nixConfig.parity = { }; outputs = { self }: { value = 1; }; }'
  ofFlake refused "a flake.nix with a setting that is a list of integers" integer-setting '{ nixConfig.parity = [ 1 ]; outputs = { self }: { value = 1; }; }'
  unparsed ofFlake meant "a flake.nix that does not parse" syntax '{ outputs = { self }: { value = 1 }; }'
  ofFlake refusedAtPosition "a flake.nix whose outputs use a name that is not there" undefined '{ outputs = { self }: { value = parity; }; }'
  ofFlake refusedAtPosition "a flake.nix whose outputs do not take an input it has" untaken "{ inputs.leaf.url = \"path:$flakes/leaf\"; outputs = { self }: { value = 1; }; }" "$(lockOf "$entry,$(rootNode '{"leaf":"leaf"}')")"
  ofFlake value "a flake.nix with nixConfig, which getFlake leaves alone" configured '{ nixConfig = { bash-prompt = "x"; parity = [ "a" "b" ]; max-jobs = 1; fallback = true; }; outputs = { self }: { value = 1; }; }'
  # It says so if it runs what it holds.
  ofFlake answered "a flake.nix whose nixConfig works out its __overrides" overriding-runs '{ nixConfig = rec { __overrides = builtins.trace "ran" { }; }; outputs = { self }: { value = 1; }; }'
  if upstreamAtLeast 2.34.9; then
    ofFlake refused "a flake.nix with an input whose URL is an integer" integer-url '{ inputs.leaf.url = 1; outputs = { self, leaf }: { value = 1; }; }'
    ofFlake refused "a flake.nix with an input whose URL is a call" called-url '{ inputs.leaf.url = "path:" + "/x"; outputs = { self, leaf }: { value = 1; }; }'
    ofFlake refused "a flake.nix with an input that has a URL and follows another" followed-url "{ inputs = { a.url = \"path:$flakes/a\"; leaf = { url = \"path:$flakes/leaf\"; follows = \"a\"; }; }; outputs = { self, a, leaf }: { value = 1; }; }"
    ofFlake refused "a flake.nix with an input whose follows is no input path" follows-malformed '{ inputs.leaf.follows = "1x"; outputs = { self, leaf }: { value = 1; }; }'
    ofFlake refused "a flake.nix with a self input with an attribute it has not" self-attribute '{ inputs.self.parity = true; outputs = { self }: { value = 1; }; }'
    ofFlake refused "a flake.nix whose input has a self input" nested-self "{ inputs.leaf = { url = \"path:$flakes/leaf\"; inputs.self.submodules = true; }; outputs = { self, leaf }: { value = 1; }; }"
    # The interpolation is Nix's, not the shell's.
    # shellcheck disable=SC2016
    ofFlake value "a flake.nix that works out the name of its outputs" naming-runs '{ ${builtins.trace "ran" "outputs"} = { self }: { value = 1; }; }'
  fi
  echo

  echo "== what a flake in a Git repository must be =="
  withConfig "pure-eval = true" refused "getFlake in pure mode of a flake Git does not track" "(builtins.getFlake \"git+file://$fixture/forgotten\").value"
  flake git-syntax '{ outputs = { self }: { value = 1 }; }'
  committed git-syntax
  unparsed meant "getFlake of a Git flake whose flake.nix does not parse" "(builtins.getFlake \"git+file://$fixture/git-syntax\").value"
  if upstreamAtLeast 2.34.9; then
    flake git-no-json "$lockedInput" 'parity'
    flake git-relative '{ inputs.sub.url = "path:./sub"; outputs = { self, sub }: { value = 1; }; }'
    mkdir "$flakes/git-relative/sub"
    printf '{ description = 1; outputs = { self }: { }; }\n' >"$flakes/git-relative/sub/flake.nix"
    committed git-no-json
    committed git-relative
    refused "getFlake of a Git flake whose flake.lock is no JSON" "(builtins.getFlake \"git+file://$fixture/git-no-json\").value"
    refused "getFlake of a Git flake whose relative input's description is an integer" "(builtins.getFlake \"git+file://$fixture/git-relative\").value"
  fi
  if upstreamAtLeast 2.36.1; then
    refused "getFlake of a flake Git does not track" "(builtins.getFlake \"git+file://$fixture/forgotten\").value"
  fi
  echo

  echo "== what a flake.lock must be =="
  ofFlake refused "a flake.lock that is a list" list-lock "$lockedInput" '[]'
  ofFlake refused "a flake.lock of no version" no-version "$lockedInput" "{\"nodes\":{$entry,$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\"}"
  ofFlake refused "a flake.lock of version 4" version-4 "$lockedInput" "{\"nodes\":{$entry,$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\",\"version\":4}"
  ofFlake refused "a flake.lock of version 8" version-8 "$lockedInput" "{\"nodes\":{$entry,$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\",\"version\":8}"
  ofFlake refused "a flake.lock with no root" no-root "$lockedInput" "{\"nodes\":{$entry},\"version\":7}"
  ofFlake value "a flake.lock whose root is not among its nodes" absent-root "$lockedInput" "{\"nodes\":{$entry},\"root\":\"root\",\"version\":7}"
  ofFlake value "a flake.lock with no nodes" no-nodes "$lockedInput" '{"root":"root","version":7}'
  ofFlake refused "a flake.lock whose input names no node" absent-node "$lockedInput" "$(lockOf "$(rootNode '{"leaf":"leaf"}')")"
  ofFlake refused "a flake.lock whose input names the root" root-cycle "$lockedInput" "$(lockOf "$(rootNode '{"leaf":"root"}')")"
  ofFlake refused "a flake.lock whose input names an integer" integer-node "$lockedInput" "$(lockOf "$entry,$(rootNode '{"leaf":1}')")"
  ofFlake refused "a flake.lock whose node is not locked" no-locked "$lockedInput" "$(lockOf "\"leaf\":{\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
  ofFlake refused "a flake.lock whose node names no original" no-original "$lockedInput" "$(lockOf "\"leaf\":{\"locked\":{\"narHash\":\"$(narHash "$flakes/leaf")\",\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
  ofFlake refused "a flake.lock whose node has no type" no-type "$lockedInput" "$(lockOf "\"leaf\":{\"locked\":{\"path\":\"$flakes/leaf\"},\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
  ofFlake refused "a flake.lock whose node has a list for an attribute" list-attribute "$lockedInput" "$(lockOf "\"leaf\":{\"locked\":{\"path\":[],\"type\":\"path\"},\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
  ofFlake refused "a flake.lock whose inputs follow each other" follow-cycle "{ inputs = { a.follows = \"b\"; b.follows = \"a\"; }; outputs = { self, a, b }: { value = 1; }; }" "$(lockOf "$(rootNode '{"a":["b"],"b":["a"]}')")"
  # Three versions of a lock file read, and the first of them keeps some
  # of what is locked in a member of its own.
  ofFlake value "a flake.lock of version 6" version-6 "$lockedInput" "{\"nodes\":{$entry,$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\",\"version\":6}"
  ofFlake value "a flake.lock of version 5" version-5 "$lockedInput" "{\"nodes\":{\"leaf\":{\"info\":{\"lastModified\":$fixtureTime,\"narHash\":\"$(narHash "$flakes/leaf")\"},\"inputs\":{},\"locked\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\",\"version\":5}"
  ofFlake value "a flake.lock with a node nothing names" unnamed-node "$lockedInput" "$(lockOf "$entry,\"unused\":{\"locked\":{}},$(rootNode '{"leaf":"leaf"}')")"
  ofFlake value "a flake.lock that names its root otherwise" other-root "$lockedInput" "{\"nodes\":{$entry,\"top\":{\"inputs\":{\"leaf\":\"leaf\"}}},\"root\":\"top\",\"version\":7}"
  ofFlake value "a flake.lock that locks another URL than the flake.nix has" moved "$lockedInput" "$(lockOf "$(pathNode leaf other),$(rootNode '{"leaf":"leaf"}')")"
  ofFlake value "a flake.lock with an input the flake.nix has not" surplus '{ outputs = { self }: { value = builtins.attrNames self.inputs; }; }' "$(lockOf "$entry,$(rootNode '{"leaf":"leaf"}')")"
  if upstreamAtLeast 2.34.9; then
    ofFlake refused "a flake.lock that is no JSON" no-json "$lockedInput" 'parity'
    ofFlake refused "a flake.lock that ends early" truncated "$lockedInput" '{"nodes":{'
    ofFlake refused "an empty flake.lock" empty-lock "$lockedInput" ''
    ofFlake refused "a flake.lock whose node has no NAR hash" no-hash "$lockedInput" "$(lockOf "\"leaf\":{\"locked\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"},\"original\":{\"path\":\"$flakes/leaf\",\"type\":\"path\"}},$(rootNode '{"leaf":"leaf"}')")"
  fi
  echo
}

nixpkgsCases() {
  echo "== a flake with a locked nixpkgs =="
  flake packaging '{
    inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    outputs = { self, nixpkgs }: {
      packages.x86_64-linux.default = nixpkgs.legacyPackages.x86_64-linux.hello;
      version = nixpkgs.lib.version;
    };
  }' "$(lockOf "\"nixpkgs\":{\"locked\":{\"lastModified\":1795371335,\"narHash\":\"sha256-oa2P5WZer1A4wuhatl92JyHHEjrrOdIyuvTuI5LUi9Q=\",\"owner\":\"NixOS\",\"repo\":\"nixpkgs\",\"rev\":\"619c39f6eac5d1ed6b8f073a9414baf7034b2356\",\"type\":\"github\"},\"original\":{\"owner\":\"NixOS\",\"ref\":\"nixpkgs-unstable\",\"repo\":\"nixpkgs\",\"type\":\"github\"}},$(rootNode '{"nixpkgs":"nixpkgs"}')")"
  value "getFlake of a locked nixpkgs gives its version and a package's derivation" "let f = $(got packaging); in [ f.version f.packages.x86_64-linux.default.drvPath ]"
  echo
}

# A flake with outputs of every kind a name on the command line reaches,
# for both the systems this script is run on, though its derivations are
# x86_64-linux's, so that a name finds the same one on each.
makeNamed() {
  # The interpolations are Nix's, not the shell's.
  # shellcheck disable=SC2016
  flake named '{
    description = "a flake with names";
    outputs = { self }:
      let
        each = output: { x86_64-linux = output; aarch64-darwin = output; };
        package = name: derivation {
          inherit name;
          system = "x86_64-linux";
          builder = "/bin/sh";
          args = [ "-c" "echo ${name} > $out" ];
        };
        two = derivation {
          name = "two";
          system = "x86_64-linux";
          outputs = [ "out" "dev" ];
          builder = "/bin/sh";
          args = [ "-c" "echo out > $out; echo dev > $dev" ];
        };
      in
      {
        packages = each { default = package "default"; hello = package "hello" // { meta.description = "a greeting"; }; inherit two; };
        legacyPackages = each { old = package "old"; nested.deep = package "deep"; hello = package "hidden"; };
        lib.answer = 42;
        set = { a = 1; b = [ "x" null ]; };
        text = "text";
        impure = builtins ? currentSystem;
        broken = throw "broken";
      };
  }'
}

# A directory with a flake.nix and a default.nix, each with a package that says
# which of the two it is from.
makeBothKinds() {
  # The interpolation is the builder's, not this shell's.
  # shellcheck disable=SC2016
  local derived='derivation { name = "NAME"; system = "x86_64-linux"; builder = "/bin/sh"; args = [ "-c" "echo > $out" ]; }'
  flake both-kinds "{ outputs = { self }: let package = ${derived/NAME/from-flake}; in { packages.x86_64-linux.default = package; packages.aarch64-darwin.default = package; }; }"
  printf '%s\n' "${derived/NAME/from-default}" >"$flakes/both-kinds/default.nix"
  settle "$flakes/both-kinds"
}

# A row of a build, compared by the names of the outputs each side prints: the
# row's label and what is built.
builds() {
  upstreamCommand=("${upstreamNix[@]}" build --no-link --print-out-paths "${@:2}")
  novaCommand=("$novaBin" build --no-out-link --store "$novaStore" "${@:2}")
  row "$1" sameNames
}

# A flake whose package changes with its flake.nix, and which has a file beside
# that, with the commands that change either.  Each writes over a file, since a
# new one would give the directory a time of its own.
toSecond="cp -p second.nix tool/flake.nix"
beside="cp -p second.nix tool/note"
toImporting="cp -p importing.nix tool/flake.nix"
toTaking="cp -p taking.nix tool/flake.nix"
makeUpgradable() {
  local version file
  mkdir -p "$flakes/upgradable/tool"
  for version in 1 2; do
    file=$flakes/upgradable/second.nix
    [ "$version" = 2 ] || file=$flakes/upgradable/tool/flake.nix
    cat >"$file" <<EOF
{
  outputs = { self }: {
    packages.x86_64-linux.hello = derivation {
      name = "hello-$version";
      system = "x86_64-linux";
      builder = "/bin/sh";
      args = [ "-c" "echo $version > \$out" ];
    };
  };
}
EOF
  done
  # The interpolations are Nix's, not the shell's.
  # shellcheck disable=SC2016
  printf '%s\n' '{
    outputs = { self }:
      let
        made = name: script: derivation { inherit name; system = "x86_64-linux"; builder = "/bin/sh"; args = [ "-c" script ]; };
        version = builtins.readFile (made "version" "printf 3 > $out");
      in
      { packages.x86_64-linux.hello = made "hello-${version}" "echo 3 > $out"; };
  }' >"$flakes/upgradable/importing.nix"
  cat >"$flakes/upgradable/taking.nix" <<EOF
{
  inputs.leaf.url = "path:$flakes/leaf";
  outputs = { self, leaf }: {
    packages.x86_64-linux.hello = derivation {
      name = "hello-of-\${leaf.value}";
      system = "x86_64-linux";
      builder = "/bin/sh";
      args = [ "-c" "echo leaf > \$out" ];
    };
  };
}
EOF
  echo note >"$flakes/upgradable/tool/note"
  settle "$flakes/upgradable"
}

nameCases() {
  makeInputs
  makeNamed
  makeBothKinds
  local named=path:$flakes/named

  echo "== an output of a flake, named for eval =="
  prints "eval of an output" eval --json "$named#set"
  prints "eval of an output's attribute" eval --json "$named#lib.answer"
  prints "eval of an output as text" eval --raw "$named#text"
  prints "eval of a package by its name alone" eval --raw "$named#hello.name"
  prints "eval of a package by its whole path" eval --raw "$named#packages.x86_64-linux.hello.name"
  prints "eval of a legacy package" eval --raw "$named#old.name"
  prints "eval of a legacy package in a set" eval --raw "$named#nested.deep.name"
  prints "eval of the default package" eval --raw "$named"
  prints "eval of a package's derivation" eval --raw "$named#hello.drvPath"
  prints "eval is pure of a flake" eval --json "$named#impure"
  prints "eval of a flake with --impure" eval --json --impure "$named#impure"
  inDirectory "$flakes/named" prints "eval of the flake in the working directory" eval --json .#set
  inDirectory "$flakes" prints "eval of a flake below the working directory" eval --json ./named#set
  prints "eval of a flake by its absolute path" eval --json "$flakes/named#set"
  prints "eval of an output of a locked flake" eval --json "path:$flakes/deep#value"
  printf '{"flakes":[{"from":{"id":"mine","type":"indirect"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$flakes/named" >"$HOME/.config/nix/registry.json"
  prints "eval of a flake the user's registry names" eval --json mine#set
  flake older '{ outputs = { self }: { defaultPackage = { x86_64-linux.name = "older"; aarch64-darwin.name = "older"; }; }; }'
  prints "eval of the default package a flake names as older ones do" eval --json "path:$flakes/older"
  prints "eval of an output by its path from the root" eval --json "$named#.set"
  fails "eval of a name from the root that a package has" eval --raw "$named#.hello.name"
  fails "eval of an output the flake has not" eval --json "$named#absent"
  fails "eval of an output misspelt" eval --json "$named#helo"
  fails "eval of an attribute an output has not" eval --json "$named#set.absent"
  fails "eval of the default package of a flake with none" eval --json "path:$flakes/leaf"
  fails "eval of a flake no registry names" eval --json absent#set
  fails "eval of a directory that is no flake" eval --json "$fixture/nothing#set"
  fails "eval of a flake with an argument" eval --json --argstr x y "$named#set"
  running sameMessageLine "eval of an output that throws" eval --json "$named#broken"
  withConfig "experimental-features = nix-command" fails "eval of a flake needs flakes" eval --json "$named#set"
  flake suggesting '{ outputs = { self }: { packages.x86_64-linux.hello.name = "hello"; packages.aarch64-darwin.hello.name = "hello"; legacyPackages.x86_64-linux = { hallo = 1; hello = 1; }; legacyPackages.aarch64-darwin = { hallo = 1; hello = 1; }; }; }'
  fails "eval of an output misspelt that is like two" eval --json "path:$flakes/suggesting#hllo"
  prints "eval of a package's other output" eval --raw "$named#two^dev"
  prints "eval of an output a package has not" eval --raw "$named#two^absent"
  ln -s loop "$fixture/loop"
  if upstreamAtLeast 2.34.9; then
    fails "eval of a flake that is not there" eval --json "$fixture/gone#set"
    # Upstream names what was left of the path to follow, which is nothing.
    apart "1:error: infinite symlink recursion in path ''" "1:error: infinite symlink recursion in path '$fixture/loop'" \
      running bothAsMeant "eval of a flake at a symlink to itself" eval --json "$fixture/loop#set"
    flake nesting '{ outputs = { self }: { value = "nesting"; }; }'
    mkdir "$flakes/nesting/sub"
    printf '{ outputs = { self }: { value = "nested"; }; }\n' >"$flakes/nesting/sub/flake.nix"
    settle "$flakes/nesting"
    prints "eval of a flake by its path and ?dir=" eval --json "$flakes/nesting?dir=sub#value"
    fails "eval of a flake by its path and a ?dir= that is not there" eval --json "$flakes/nesting?dir=absent#value"
  fi
  if upstreamAtLeast 2.36.1; then
    # Upstream looks for a name in packages, in legacyPackages and in the
    # outputs, and what one of them has no such thing as is passed over.
    flake mistyped '{ outputs = { self }: { packages.x86_64-linux.hello.name = "hello"; packages.aarch64-darwin.hello.name = "hello"; legacyPackages = 1; }; }'
    prints "eval of a package beside legacyPackages that are an integer" eval --raw "path:$flakes/mistyped#hello.name"
    fails "eval of what no package is beside legacyPackages that are an integer" eval --json "path:$flakes/mistyped#absent"
    flake mistyped-packages '{ outputs = { self }: { packages = 1; legacyPackages.x86_64-linux.hello.name = "legacy"; legacyPackages.aarch64-darwin.hello.name = "legacy"; }; }'
    prints "eval of a legacy package beside packages that are an integer" eval --raw "path:$flakes/mistyped-packages#hello.name"
    fails "eval of a path reference to a symlink to itself" eval --json "path:$fixture/loop#set"
  fi
  echo

  echo "== a flake in a Git work tree, named =="
  local tracked=$fixture/tracked
  git init --quiet "$tracked"
  mkdir -p "$tracked/sub/further" "$tracked/inner"
  printf '{ outputs = { self }: { files = builtins.attrNames (builtins.readDir ./.); rev = self.rev or null; dirtyRev = self.dirtyRev or null; }; }\n' >"$tracked/flake.nix"
  printf '{ outputs = { self }: { value = "inner"; up = builtins.attrNames (builtins.readDir ../.); }; }\n' >"$tracked/inner/flake.nix"
  printf 'further\n' >"$tracked/sub/further/file"
  commitAll "$tracked" >/dev/null
  cp -Rp "$tracked" "$fixture/changed"
  printf 'loose\n' >"$fixture/changed/untracked"
  printf 'changed\n' >"$fixture/changed/sub/further/file"
  makeForgotten
  inDirectory "$tracked" prints "eval of a flake in a work tree" eval --json .#rev
  prints "eval of a work tree by its path" eval --json "$tracked#rev"
  prints "eval of a flake in a directory of a work tree" eval --json "$tracked?dir=inner#value"
  inDirectory "$tracked" prints "eval of a flake in a directory of a work tree, by its path" eval --json ./inner#up
  inDirectory "$fixture/changed" prints "eval of a flake in a work tree with changes" eval --json .#dirtyRev
  inDirectory "$fixture/changed" prints "eval of a flake in a work tree sees what Git tracks" eval --json .#files
  inDirectory "$tracked" fails "eval of a directory of a work tree that is no flake" eval --json path:./sub#value
  inDirectory "$tracked" prints "eval of a work tree by its path and ?dir=" eval --json ".?dir=inner#value"
  inDirectory "$tracked" fails "eval of a directory of a work tree and the ?dir= of it" eval --json "./inner?dir=inner#value"
  inDirectory "$tracked" fails "eval of a directory of a work tree and another ?dir=" eval --json "./inner?dir=sub#value"
  if upstreamAtLeast 2.34.9; then
    inDirectory "$tracked/sub/further" prints "eval of a flake from below it in a work tree" eval --json .#files
  fi
  if upstreamAtLeast 2.36.1; then
    inDirectory "$fixture/forgotten" fails "eval of a flake Git does not track" eval --json .#value
  fi
  echo

  echo "== what naming a flake locks and asks =="
  local needy="{ inputs.leaf.url = \"path:$flakes/leaf\"; outputs = { self, leaf }: { value = leaf.value; }; }"
  flake needy "$needy"
  flake configuring '{ nixConfig = { extra-substituters = "https://example.invalid"; bash-prompt = "x"; }; outputs = { self }: { value = 1; }; }'
  inCopyOf "$flakes/needy" writing lockFile prints "eval with --no-write-lock-file" eval --json --no-write-lock-file .#value
  inCopyOf "$flakes/a" writing lockFile prints "eval with --override-input" eval --json --override-input leaf "path:$flakes/other" .#value
  inCopyOf "$flakes/deep" writing lockFile prints "eval with --override-input of an input's input" eval --json --override-input a/leaf "path:$flakes/other" .#value
  prints "eval of an input of another flake, with --inputs-from" eval --json --inputs-from "path:$flakes/a" leaf#value
  inCopyOf "$flakes/needy" writing lockFile fails "eval with --no-update-lock-file" eval --json --no-update-lock-file .#value
  prints "eval of a flake with settings nobody trusts" eval --json "path:$flakes/configuring#value"
  prints "eval of a flake with settings, with --accept-flake-config" eval --json --accept-flake-config "path:$flakes/configuring#value"
  if upstreamAtLeast 2.34.9; then
    inCopyOf "$flakes/needy" writing lockFile prints "eval of a flake with no lock file writes one" eval --json .#value
  fi
  echo

  echo "== a flake named for the other commands =="
  fails "derivation show of an output that is no derivation" derivation show "$named#lib.answer"
  if upstreamAtLeast 2.34.9; then
    inDirectory "$flakes/both-kinds" prints "derivation show of nothing named beside a default.nix" derivation show
  fi
  # The packages are x86_64-linux's, so only that machine builds them.
  if onX86Linux; then
    builds "build of a flake's package" "$named#hello"
    builds "build of a flake's default package" "$named"
    builds "build of a flake's legacy package" "$named#nested.deep"
    builds "build of a package's first output" "$named#two"
    builds "build of a package's other output" "$named#two^dev"
    builds "build of a package's every output" "$named#two^*"
    builds "build of a package's outputs, one named twice" "$named#two^out,dev,out"
    fails "build of an output that is no derivation" build "$named#lib.answer"
    # What a profile's manifest says a package came from.
    manifest() { cat profile/manifest.json; }
    adds() {
      upstreamCommand=("${upstreamNix[@]}" profile add --profile ./profile "$2")
      novaCommand=("$novaBin" profile add --profile ./profile --store "$novaStore" "$2")
      inCopyOf "$fixture/nothing" writing manifest row "$1" sameProduct
    }
    if upstreamAtLeast 2.34.9; then
      adds "profile add of a flake's package" "$named#hello"
      adds "profile add of a package's other output" "$named#two^dev"
      # What an upgrade leaves: the profile's generation and its manifest, and
      # the flake's lock file where it has one.
      upgraded() {
        readlink profile && manifest
        [ ! -e tool/flake.lock ] || cat tool/flake.lock
      }
      # A profile with a package of a flake, which the commands given change
      # before the upgrade that is compared.
      upgrades() {
        upstreamCommand=("${upstreamNix[@]}" profile upgrade --profile ./profile "${@:4}")
        novaCommand=("$novaBin" profile upgrade --profile ./profile --store "$novaStore" "${@:4}")
        inCopyOf "$flakes/upgradable" after "profile add --profile ./profile path:$work/tool#hello" after "$2" writing upgraded row "$1" "$3"
      }
      makeUpgradable
      upgrades "profile upgrade of a package whose flake is the same" "" sameProduct --all
      upgrades "profile upgrade of a package whose flake has changed" "$toSecond" sameProduct --all
      upgrades "profile upgrade by a package's name" "$toSecond" sameProduct hello
      upgrades "profile upgrade of a package whose flake has changed beside it" "$beside" sameProduct --all
      upgrades "profile upgrade of a package whose flake has an input it did not have" "$toTaking" sameProduct --all
      if upstreamAtLeast 2.36.1; then
        upgrades "profile upgrade --dry-run of a package whose flake is the same" "" sameAnswer --all --dry-run
        upgrades "profile upgrade --dry-run of a package whose flake has changed" "$toSecond" sameAnswer --all --dry-run
        upgrades "profile upgrade --dry-run of a package that imports from a derivation" "$toImporting" sameProduct --all --dry-run
        upgrades "profile upgrade --dry-run of a package whose flake has an input it did not have" "$toTaking" sameProduct --all --dry-run
      fi
    fi
    if upstreamAtLeast 2.36.1; then
      fails "build of an output a package has not" build "$named#two^absent"
    fi
  else
    leaveOut "builds of x86_64-linux's packages: this machine is another"
  fi
  rm "$HOME/.config/nix/registry.json"
  fails "derivation show of a package and a ^ with no output" derivation show "$named#two^"
  fails "derivation show of a package and a ^ with a comma after it" derivation show "$named#two^dev,"
  fails "derivation show of a package and a ^ with * among names" derivation show "$named#two^*,dev"
  if upstreamAtLeast 2.34.9; then
    prints "derivation show of a flake's package" derivation show "$named#hello"
    prints "derivation show of a flake's default package" derivation show "$named"
    prints "derivation show of a package's other output" derivation show "$named#two^dev"
  fi
  echo
}

# Upstream's commands take the flake of the working directory where they are
# given a . or nothing, and never a default.nix there.  Nova-nix does not hold
# to these yet, and looks for a default.nix.
unnamedCases() {
  makeNamed
  makeBothKinds

  echo "== the flake of the working directory, named by a . or by nothing =="
  inDirectory "$flakes/named" prints "eval of the flake in the working directory, unnamed" eval --raw
  inDirectory "$flakes/both-kinds" prints "eval of . beside a default.nix" eval --raw .
  inDirectory "$flakes/both-kinds" prints "eval of nothing named beside a default.nix" eval --raw
  if upstreamAtLeast 2.34.9; then
    inDirectory "$flakes/both-kinds" prints "derivation show of . beside a default.nix" derivation show .
  fi
  if onX86Linux; then
    inDirectory "$flakes/both-kinds" builds "build of . beside a default.nix" .
    inDirectory "$flakes/both-kinds" builds "build of nothing named beside a default.nix"
  else
    leaveOut "builds of x86_64-linux's packages: this machine is another"
  fi
  echo
}

# A row of a flake command run in a copy of a flake, compared by the lock
# file it leaves there besides what it says: the row's label, the flake's
# name and the command.
locks() { inCopyOf "$flakes/$2" writing lockFile prints "$1" flake "${@:3}"; }
locksNot() { inCopyOf "$flakes/$2" writing lockFile fails "$1" flake "${@:3}"; }

# What a flake.nix with the inputs given is locked to.
ofInputs() {
  printf '{ inputs = { %s }; outputs = inputs: { value = builtins.attrNames inputs; }; }' "$1"
}

lockCases() {
  # What a command left of the lock file and to Git's status.
  status() { lockFile; git status --porcelain; }
  makeInputs
  local leaf="leaf.url = \"path:$flakes/leaf\";" a="a.url = \"path:$flakes/a\";" lockedBoth
  makeSources
  # The lock file of a flake with two inputs, each locked to what it was
  # before it changed.
  stale() {
    printf '"%s":{"locked":{"lastModified":1600000000,"narHash":"%s","path":"%s","type":"path"},"original":{"path":"%s","type":"path"}}' \
      "$1" "$wrongHash" "$flakes/$2" "$flakes/$2"
  }
  lockedBoth="$(lockOf "$(stale leaf leaf),$(stale other other),$(rootNode '{"leaf":"leaf","other":"other"}')")"

  echo "== flake lock of a flake with no lock file =="
  flake one "$(ofInputs "$leaf")"
  flake none '{ outputs = { self }: { value = 1; }; }'
  locks "flake lock of a flake with no inputs" none lock
  # Each flake names ./sub, a directory in it, as its input.
  flake same-names "$(ofInputs 'sub.url = "path:./sub";')"
  mkdir -p "$flakes/same-names/sub/sub"
  cp "$flakes/same-names/flake.nix" "$flakes/same-names/sub"
  cp "$flakes/leaf/flake.nix" "$flakes/same-names/sub/sub"
  settle "$flakes/same-names"
  locksNot "flake lock of a relative input whose own is spelled the same" same-names lock
  if upstreamAtLeast 2.34.9; then
    locks "flake lock of one input" one lock
    flake transitive "$(ofInputs "$a")"
    locks "flake lock of an input with a lock file of its own" transitive lock
    flake twice "$(ofInputs "$leaf $a b.url = \"path:$flakes/b\";")"
    locks "flake lock of inputs that name one flake three times" twice lock
    flake clashing "$(ofInputs "leaf.url = \"path:$flakes/other\"; $a deep.url = \"path:$flakes/deep\";")"
    locks "flake lock of inputs whose names clash" clashing lock
    flake follow "$(ofInputs "$leaf a = { url = \"path:$flakes/a\"; inputs.leaf.follows = \"leaf\"; };")"
    locks "flake lock of an input whose input follows another" follow lock
    flake follow-below "$(ofInputs "$a leaf.follows = \"a/leaf\";")"
    locks "flake lock of an input that follows an input's" follow-below lock
    flake follow-root "$(ofInputs "a = { url = \"path:$flakes/a\"; inputs.leaf.follows = \"\"; };")"
    locks "flake lock of an input whose input follows the flake" follow-root lock
    flake override "$(ofInputs "a = { url = \"path:$flakes/a\"; inputs.leaf.url = \"path:$flakes/other\"; };")"
    locks "flake lock of an input whose input is another's" override lock
    flake override-deep "$(ofInputs "deep = { url = \"path:$flakes/deep\"; inputs.a.inputs.leaf.url = \"path:$flakes/other\"; };")"
    locks "flake lock of an override two levels down" override-deep lock
    flake not-flakes "$(ofInputs "source = { url = \"path:$tree\"; flake = false; }; file = { url = \"file+file://$tree/data.txt\"; flake = false; };")"
    locks "flake lock of inputs that are no flakes" not-flakes lock
    flake attributes "$(ofInputs "leaf = { type = \"path\"; path = \"$flakes/leaf\"; };")"
    locks "flake lock of an input given as attributes" attributes lock
    flake forge "$(ofInputs 'registry = { url = "github:NixOS/flake-registry/0cf23bb0dd27be8fbdc859dc75b93eb09fe0ff94"; flake = false; };')"
    locks "flake lock of a GitHub input" forge lock
    printf '{"flakes":[{"from":{"id":"leaf","type":"indirect"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$flakes/leaf" >"$fixture/registry.json"
    flake formal '{ outputs = { self, leaf }: { value = leaf.value; }; }'
    withConfig "flake-registry = $fixture/registry.json" locks "flake lock of an input the outputs' argument names, from the registry" formal lock
    flake near "$(ofInputs 'sub.url = "path:./sub"; plain = { url = "path:./sub"; flake = false; };')"
    mkdir "$flakes/near/sub"
    printf '%s\n' "$(ofInputs "$leaf")" >"$flakes/near/sub/flake.nix"
    settle "$flakes/near"
    locks "flake lock of relative path inputs" near lock
    mkdir "$flakes/none/sub"
    printf '%s\n' "$(ofInputs "$leaf")" >"$flakes/none/sub/flake.nix"
    settle "$flakes/none"
    lockBelow() { (cd sub && lockFile); }
    inCopyOf "$flakes/none" writing lockBelow prints "flake lock of a flake in a subdirectory" flake lock "path:$work?dir=sub"
    # The flake host takes ./sub, a directory in it, and is an input of one
    # with a complete lock file, which is the input of the one locked.
    # The interpolations are Nix's, not the shell's.
    # shellcheck disable=SC2016
    flake host '{ inputs.sub.url = "path:./sub"; outputs = { self, sub }: { value = "host over ${sub.value}"; }; }'
    mkdir "$flakes/host/sub"
    printf '{ outputs = { self }: { value = "sub"; }; }\n' >"$flakes/host/sub/flake.nix"
    settle "$flakes/host"
    local hostHash hostRev
    hostHash=$(narHash "$flakes/host")
    committed host
    hostRev=$(git -C "$fixture/host" rev-parse HEAD)
    # Upstream looks for ./sub in the flake between, whose lock file has it, and
    # nova-nix in the host, whose flake.nix does.
    local hostTop hostLost="1:error: path '*/sub/flake.nix' does not exist"
    ofTop() { inCopyOf "$hostTop" writing lockFile running bothAsMeant "$@"; }
    # Three rows of a flake above one that names the host: how it names it,
    # the word for that in a flake's name, and the attributes it is locked at
    # and those it was locked from.
    aboveHost() {
      flake "between-$2" "{ inputs.host.url = \"$1\"; outputs = { self, host }: { value = \"between over \${host.value}\"; }; }" \
        "$(lockOf "\"host\":{\"inputs\":{\"sub\":\"sub\"},\"locked\":{$3},\"original\":{$4}},\"sub\":{\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[\"host\"]},$(rootNode '{"host":"host"}')")"
      flake "top-$2" "{ inputs.between.url = \"path:$flakes/between-$2\"; outputs = { self, between }: { value = between.value; }; }"
      hostTop=$flakes/top-$2
      apart "$hostLost" "0:*\"between\",$newline*\"host\"$newline" \
        ofTop "flake lock above a locked input whose $2 input has a relative one" flake lock
      after "flake lock" apart "$hostLost" '0:"between over host over sub"' \
        ofTop "eval after flake lock above a locked input whose $2 input has a relative one" eval --json .#value
      after "flake lock" after "eval --json .#value" apart "$hostLost" '0:"between over host over sub"' \
        ofTop "a second eval after flake lock above a locked input whose $2 input has a relative one" eval --json .#value
    }
    aboveHost "path:$flakes/host" path \
      "\"lastModified\":$fixtureTime,\"narHash\":\"$hostHash\",\"path\":\"$flakes/host\",\"type\":\"path\"" \
      "\"path\":\"$flakes/host\",\"type\":\"path\""
    aboveHost "git+file://$fixture/host" git \
      "\"lastModified\":$fixtureTime,\"narHash\":\"$hostHash\",\"ref\":\"refs/heads/main\",\"rev\":\"$hostRev\",\"revCount\":1,\"type\":\"git\",\"url\":\"file://$fixture/host\"" \
      "\"type\":\"git\",\"url\":\"file://$fixture/host\""
  fi
  if upstreamAtLeast 2.36.1; then
    flake every "$(ofInputs "git = { url = \"git+file://$repo\"; flake = false; }; branch = { url = \"git+file://$repo?ref=topic\"; flake = false; }; revision = { url = \"git+file://$repo?rev=$firstRev\"; flake = false; }; shallow = { type = \"git\"; url = \"file://$repo\"; shallow = true; flake = false; }; modules = { url = \"git+file://$super?submodules=1\"; flake = false; }; tarball = { url = \"file://$archives/times.tar.gz\"; flake = false; };")"
    locks "flake lock of Git and tarball inputs" every lock
  fi
  echo

  echo "== flake lock of a flake with a lock file =="
  # The lock file is not laid out as upstream lays one out, so one that is
  # written again has other bytes.
  locks "flake lock leaves a lock file that says what the flake does" a lock
  flake gaining "$(ofInputs "$leaf other.url = \"path:$flakes/other\";")" "$(lockOf "$(stale leaf leaf),$(rootNode '{"leaf":"leaf"}')")"
  flake turning "$(ofInputs "leaf = { url = \"path:$flakes/leaf\"; flake = false; };")" "$(lockOf "$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')")"
  locks "flake lock of an input that is a flake no more" turning lock
  flake older-lock "$(ofInputs "$leaf")" "{\"nodes\":{$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')},\"root\":\"root\",\"version\":5}"
  locks "flake lock of a lock file of an older version" older-lock lock
  flake override-gone "$(ofInputs "$a")" "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(pathNode leaf other),$(rootNode '{"a":"a"}')")"
  locks "flake lock of a flake that overrides an input's input no more" override-gone lock
  # The lock file is of a flake.nix that had deep/a/leaf follow leaf.
  local deepLock
  deepLock=$(lockOf "$(pathNode deep deep '{"a":"a"}'),$(pathNode a a '{"leaf":["leaf"]}'),$(pathNode leaf leaf),$(rootNode '{"deep":"deep","leaf":"leaf"}')")
  flake deep-gone "$(ofInputs "$leaf deep.url = \"path:$flakes/deep\";")" "$deepLock"
  locks "flake lock of a flake whose follows two levels down is gone" deep-gone lock
  flake deep-gone-both "$(ofInputs "deep.url = \"path:$flakes/deep\";")" "$deepLock"
  locksNot "flake lock of a flake whose follows two levels down is gone with its target" deep-gone-both lock
  if upstreamAtLeast 2.34.9; then
    locks "flake lock adds an input and leaves the locked one" gaining lock
    flake losing "$(ofInputs "$leaf")" "$lockedBoth"
    locks "flake lock drops an input" losing lock
    flake moving "$(ofInputs "leaf.url = \"path:$flakes/other\";")" "$(lockOf "$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')")"
    locks "flake lock of an input that names another flake" moving lock
    flake shared "$(ofInputs "$a b.url = \"path:$flakes/b\";")" \
      "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(pathNode b b '{"leaf":"leaf"}'),$(pathNode leaf leaf),$(rootNode '{"a":"a","b":"b"}')")"
    locks "flake lock of a lock file whose inputs share a node" shared lock
    flake follow-gone "$(ofInputs "$leaf $a")" "$(lockOf "$(pathNode a a '{"leaf":["leaf"]}'),$(pathNode leaf leaf),$(rootNode '{"a":"a","leaf":"leaf"}')")"
    locks "flake lock of a flake whose input's input follows another no more" follow-gone lock
    locks "flake update of the input a follows two levels down is gone from" deep-gone-both update deep
    # The input carrier has a lock file that pins what its own relative input
    # takes.
    flake carrier "$(ofInputs 'sub.url = "path:./sub";')" \
      "$(lockOf "\"sub\":{\"inputs\":{\"leaf\":\"leaf\"},\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[]},$(stale leaf leaf),$(rootNode '{"sub":"sub"}')")"
    mkdir "$flakes/carrier/sub"
    ofInputs "$leaf" >"$flakes/carrier/sub/flake.nix"
    settle "$flakes/carrier"
    flake carried "$(ofInputs "carrier.url = \"path:$flakes/carrier\";")"
    locks "flake lock of an input whose lock file pins its relative input's input" carried lock
    # The lock file is of a flake.nix that gave a's input leaf as ./near.
    flake near-gone "{ inputs.a.url = \"path:$flakes/a\"; outputs = { self, a }: { value = a.value; }; }" \
      "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(relativeNode leaf ./near),$(rootNode '{"a":"a"}')")"
    mkdir "$flakes/near-gone/near"
    cp "$flakes/other/flake.nix" "$flakes/near-gone/near"
    settle "$flakes/near-gone"
    # Upstream keeps the override, as if a's own flake.nix gave it, and then
    # looks for ./near in a, where it is not.  nova-nix reads what a's
    # flake.nix says.
    nearGone() {
      inCopyOf "$flakes/near-gone" writing lockFile running bothAsMeant "$@"
    }
    apart '0:*"path": "./near"*"parent": ?'"$newline" "0:*\"path\": \"$flakes/leaf\"" \
      nearGone "flake lock of a flake that overrides an input's input with a relative one no more" flake lock
    after "flake lock" apart "1:error: path '*/near/flake.nix' does not exist" '0:"a over leaf"' \
      nearGone "eval after flake lock of a flake that overrides with a relative input no more" eval --json .#value
    after "flake lock" after "eval --json .#value" apart "1:error: path '*/near/flake.nix' does not exist" '0:"a over leaf"' \
      nearGone "a second eval after flake lock of a flake that overrides with a relative input no more" eval --json .#value
  fi
  echo

  echo "== flake update =="
  flake both "$(ofInputs "$leaf other.url = \"path:$flakes/other\";")" "$lockedBoth"
  flake nested "$(ofInputs "$a")" "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(stale leaf leaf),$(rootNode '{"a":"a"}')")"
  locks "flake update of an input the flake has not" both update absent
  flake followed "$(ofInputs "$a leaf.follows = \"a/leaf\";")" "$(lockOf "$(pathNode a a '{"leaf":"leaf"}'),$(pathNode leaf leaf),$(rootNode '{"a":"a","leaf":["a","leaf"]}')")"
  locks "flake update of an input that follows another" followed update leaf
  if upstreamAtLeast 2.34.9; then
    locks "flake update of every input" both update
    locks "flake update of one input" both update leaf
    locks "flake update of two inputs" both update leaf other
    locks "flake update of an input's input" nested update a/leaf
    inCopyOf "$flakes/both" writing lockFile prints "flake update of a flake named with --flake" flake update --flake "path:$work" leaf
    locks "flake update of one input named twice" both update leaf leaf
    locksNot "flake update of what is no input's name" both update ./leaf
    flake beside "$(ofInputs "$leaf sub.url = \"path:./sub\";")" "$(lockOf "$(stale leaf leaf),$(relativeNode sub ./sub),$(rootNode '{"leaf":"leaf","sub":"sub"}')")"
    mkdir "$flakes/beside/sub"
    cp "$flakes/other/flake.nix" "$flakes/beside/sub"
    settle "$flakes/beside"
    # Upstream says too that the relative input changed, from its path to the
    # same path.
    local changed="0:warning: updating lock file*Updated input 'leaf':*(2020-09-13)$newline*(2023-11-14)$newline"
    local locked="{*\"lastModified\": $fixtureTime,*\"path\": \"./sub\""
    apart "$changed* Updated input 'sub':$newline    'path:./sub'$newline* 'path:./sub'$newline$locked" "$changed$locked" \
      inCopyOf "$flakes/beside" writing lockFile running bothAsMeant "flake update of a relative input beside one that changes" flake update
    locks "flake update of a relative input alone" beside update sub
  fi
  echo

  echo "== a relative input whose flake.nix was edited after it was locked =="
  # Four rows of a flake with a relative input: a name for it, what became of an
  # input in the relative one's flake.nix, that file as it is now, the lock file
  # from before, and how the two sides' evals are compared.
  edited() {
    local name="edited-$1"
    flake "$name" '{ inputs.sub.url = "path:./sub"; outputs = { self, sub }: { inherit (sub) value; }; }' "$4"
    mkdir "$flakes/$name/sub"
    printf '%s\n' "$3" >"$flakes/$name/sub/flake.nix"
    settle "$flakes/$name"
    inCopyOf "$flakes/$name" writing lockFile running "$5" "eval of a relative input with an input $2" eval --json .#value
    locks "flake lock of a relative input with an input $2" "$name" lock
    after "flake lock" locks "a second flake lock of a relative input with an input $2" "$name" lock
    inCopyOf "$flakes/$name" writing lockFile running sameProduct "flake update of a relative input with an input $2" flake update sub
  }
  if upstreamAtLeast 2.34.9; then
    # A flake.nix whose input leaf is the flake named.
    takingLeaf() { printf '{ inputs.leaf.url = "path:%s"; outputs = { self, leaf }: { inherit (leaf) value; }; }' "$flakes/$1"; }
    local lockedWith lockedWithout
    lockedWith=$(lockOf "\"sub\":{\"inputs\":{\"leaf\":\"leaf\"},\"locked\":{\"path\":\"./sub\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"},\"parent\":[]},$(pathNode leaf leaf),$(rootNode '{"sub":"sub"}')")
    lockedWithout=$(lockOf "$(relativeNode sub ./sub),$(rootNode '{"sub":"sub"}')")
    edited added added "$(takingLeaf leaf)" "$lockedWithout" sameMessageLine
    edited removed removed '{ outputs = { self }: { value = "sub alone"; }; }' "$lockedWith" sameMessageLine
    edited moved "given another URL" "$(takingLeaf other)" "$lockedWith" sameOutput
  fi
  echo

  echo "== flake lock with its flags =="
  inCopyOf "$flakes/one" writing otherLockFile prints "flake lock with --output-lock-file" flake lock --output-lock-file other.lock
  inCopyOf "$flakes/one" writing lockFile prints "flake lock with --reference-lock-file" flake lock --reference-lock-file "$flakes/gaining/flake.lock"
  if upstreamAtLeast 2.34.9; then
    locks "flake lock with --override-input" both lock --override-input leaf "path:$flakes/a"
    locks "flake lock with --override-input of an input not locked before" one lock --override-input leaf "path:$flakes/other"
    locks "flake lock with --override-input of an input's input" nested lock --override-input a/leaf "path:$flakes/other"
    locks "flake lock with --override-input of an input the flake has not" one lock --override-input absent "path:$flakes/other"
    # Upstream deprecates these two, and nova-nix leaves them out: flake
    # update does what they do.
    leftOutOf() {
      apart "0:warning: '$1' is *deprecated*updating lock file*$newline{*\"lastModified\": $fixtureTime," \
        "1:unknown flake lock flag: $1$newline$(cat "$flakes/both/flake.lock")" \
        inCopyOf "$flakes/both" writing lockFile running bothAsMeant "flake lock with $1" flake lock "$@"
    }
    leftOutOf --update-input leaf
    leftOutOf --recreate-lock-file
    # What the commit holds and says, and what Git then has to say of the
    # work tree.
    commitMade() {
      git log --format=%B%an
      git show --format= --name-only HEAD
      git show HEAD:flake.lock
      git status --porcelain
    }
    local versioned=$fixture/versioned
    cp -Rp "$flakes/one" "$versioned"
    git init --quiet "$versioned"
    commitAll "$versioned" >/dev/null
    inCopyOf "$versioned" writing commitMade prints "flake lock with --commit-lock-file" flake lock --commit-lock-file
    inCopyOf "$versioned" writing status prints "flake lock in a Git work tree" flake lock
    inCopyOf "$versioned" writing status prints "flake lock of a revision of a Git work tree writes to the work tree" \
      flake lock "git+file://$work?rev=$(git -C "$versioned" rev-parse HEAD)"
    locks "flake lock with --commit-lock-file of a flake that is in no repository" one lock --commit-lock-file
    # The second flake is the first as an override of its relative input
    # leaves it.
    flake above "$(ofInputs 'sub.url = "path:./sub";')" "$(lockOf "$(relativeNode sub ./sub),$(rootNode '{"sub":"sub"}')")"
    flake above-overridden "$(ofInputs 'sub.url = "path:./sub";')" \
      "$(lockOf "\"sub\":{\"locked\":{\"lastModified\":$fixtureTime,\"narHash\":\"$(narHash "$flakes/other")\",\"path\":\"$flakes/other\",\"type\":\"path\"},\"original\":{\"path\":\"./sub\",\"type\":\"path\"}},$(rootNode '{"sub":"sub"}')")"
    mkdir "$flakes/above/sub" "$flakes/above-overridden/sub"
    cp "$flakes/leaf/flake.nix" "$flakes/above/sub"
    cp "$flakes/leaf/flake.nix" "$flakes/above-overridden/sub"
    settle "$flakes/above"
    settle "$flakes/above-overridden"
    locks "flake lock with --override-input of a relative input" above lock --override-input sub "path:$flakes/other"
    locks "flake lock after --override-input of a relative input" above-overridden lock
    # The branch other takes another input than main, which is checked out.
    local branched=$fixture/branched
    cp -Rp "$flakes/one" "$branched"
    git init --quiet "$branched"
    commitAll "$branched" >/dev/null
    git -C "$branched" checkout --quiet -b other
    ofInputs "other.url = \"path:$flakes/other\";" >"$branched/flake.nix"
    commitAll "$branched" >/dev/null
    git -C "$branched" checkout --quiet main
    inCopyOf "$branched" writing status prints "flake lock of a branch that is not checked out" flake lock "git+file://$work?ref=other"
    printf '{"flakes":[{"from":{"id":"leaf","type":"indirect"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$flakes/other" >"$fixture/override.json"
    withConfig "use-registries = false${newline}flake-registry = $fixture/override.json" \
      locks "flake lock with --override-input to a flake ID, with registries off" one lock --override-input leaf leaf
  fi
  echo

  echo "== what evaluating a flake sees of the lock file it writes =="
  local seeing="{ inputs.leaf.url = \"path:$flakes/leaf\"; outputs = { self, leaf }: { value = builtins.pathExists ./flake.lock; }; }"
  flake seeing "$seeing"
  local seeingRepo=$fixture/seeing
  cp -Rp "$flakes/seeing" "$seeingRepo"
  git init --quiet "$seeingRepo"
  commitAll "$seeingRepo" >/dev/null
  # The work tree as the first eval leaves it.
  cp -Rp "$seeingRepo" "$fixture/seen"
  lockOf "$(pathNode leaf leaf),$(rootNode '{"leaf":"leaf"}')" >"$fixture/seen/flake.lock"
  git -C "$fixture/seen" add --intent-to-add flake.lock
  inCopyOf "$fixture/seen" writing status prints "eval in a Git work tree a lock file was written in, of whether it is there" eval --json .#value
  if upstreamAtLeast 2.34.9; then
    inCopyOf "$flakes/seeing" writing lockFile prints "eval that writes a lock file, of whether it is there" eval --json .#value
    inCopyOf "$seeingRepo" writing status prints "eval that writes a lock file in a Git work tree, of whether it is there" eval --json .#value
  fi
  echo

  echo "== what flake lock refuses =="
  locksNot "flake lock with --no-update-lock-file" one lock --no-update-lock-file
  locks "flake lock with --no-update-lock-file of a flake that is locked" a lock --no-update-lock-file
  flake circular "$(ofInputs "self-named.url = \"path:$flakes/circular-other\";")"
  flake circular-other "$(ofInputs "back.url = \"path:$flakes/circular\";")"
  locksNot "flake lock of flakes that take each other" circular lock
  flake dangling "$(ofInputs "$leaf other.follows = \"leaf/absent\";")"
  locksNot "flake lock of an input that follows none" dangling lock
  flake unknown-input "$(ofInputs 'gone.url = "gone";')"
  locksNot "flake lock of an input no registry names" unknown-input lock
  flake no-flake "$(ofInputs "tree.url = \"path:$tree\";")"
  locksNot "flake lock of an input that is no flake" no-flake lock
  tar -C "$flakes/one" -cf "$fixture/one.tar" flake.nix
  fails "flake lock of a flake in a tarball" flake lock "file://$fixture/one.tar"
  if upstreamAtLeast 2.34.9; then
    flake pointless "$(ofInputs "leaf = { url = \"path:$flakes/leaf\"; inputs.absent.follows = \"leaf\"; };")"
    locks "flake lock of an override of an input there is none of" pointless lock
    flake unlockable "$(ofInputs "dirty = { url = \"git+file://$dirty\"; flake = false; };")"
    locksNot "flake lock of a work tree with changes" unlockable lock
    withConfig "allow-dirty-locks = true" locks "flake lock of a work tree with changes, which allow-dirty-locks lets" unlockable lock
    # Which of the two upstream names follows from where they lie in its
    # memory, so either will do.
    local unwritten="1:error: Not writing lock file of flake 'path:$work' because it has an unlocked input ('git+file://$fixture/dirt*'). Use '--allow-dirty-locks' to allow this anyway.${newline}no flake.lock"
    cp -Rp "$dirty" "$fixture/dirtier"
    flake two-unlocked "$(ofInputs "dirty = { url = \"git+file://$dirty\"; flake = false; }; dirtier = { url = \"git+file://$fixture/dirtier\"; flake = false; };")"
    apart "$unwritten" "$unwritten" inCopyOf "$flakes/two-unlocked" writing lockFile running bothAsMeant "flake lock of two work trees with changes" flake lock
    # The path deep/a is followed twice on the way from last to where it
    # ends, and leads round to itself nowhere.
    flake passing-twice "$(ofInputs "deep = { url = \"path:$flakes/deep\"; inputs.a.inputs.leaf.follows = \"deep/a\"; }; middle.follows = \"deep/a\"; last.follows = \"middle/leaf\";")"
    locksNot "flake lock of an input that follows one path twice" passing-twice lock
    # The flake beside it is there on disk, and not beside its copy.
    cp -Rp "$flakes/leaf" "$fixture/outside"
    flake leaving "$(ofInputs 'outside.url = "path:../outside";')"
    # Upstream reads on from the copy's place in the store, and nova-nix
    # refuses to leave the copy.
    apart "1:error: access to absolute path '/nix/store/outside/flake.nix' is forbidden in pure evaluation mode (use '--impure' to override)${newline}no flake.lock" \
      "1:error: '../outside' leads out of the source tree '/nix/store/*-source'${newline}no flake.lock" \
      inCopyOf "$flakes/leaving" writing lockFile running bothAsMeant "flake lock of a relative input that leaves the flake's source" flake lock
  fi
  if upstreamAtLeast 2.36.1; then
    flake absent-input "$(ofInputs "gone.url = \"path:$fixture/gone\";")"
    locksNot "flake lock of an input that is not there" absent-input lock
    # The registry maps a path, and locking looks up IDs alone.
    printf '{"flakes":[{"from":{"path":"%s","type":"path"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$fixture/gone" "$flakes/leaf" >"$fixture/direct.json"
    flake direct "$(ofInputs "gone.url = \"path:$fixture/gone\";")"
    withConfig "flake-registry = $fixture/direct.json" locksNot "flake lock of an input the registry maps that is no flake ID" direct lock
  fi
  echo
}

# The files below the directory a command made, with their contents.
filesMade() {
  find . -name .git -prune -o -print | LC_ALL=C sort | while IFS= read -r file; do
    if [ -L "$file" ]; then
      printf '%s -> %s\n' "$file" "$(readlink "$file")"
    elif [ -f "$file" ]; then
      printf '%s%s\n' "$file" "$([ -x "$file" ] && echo ' (executable)')"
      cat "$file"
    else
      printf '%s/\n' "$file"
    fi
  done
}

commandsCases() {
  makeInputs
  makeNamed
  makeSources
  local named=path:$flakes/named gitFlake=$fixture/git-flake gitRev

  echo "== flake metadata =="
  flake mixed "$(ofInputs "leaf.url = \"path:$flakes/leaf\"; a = { url = \"path:$flakes/a\"; inputs.leaf.follows = \"leaf\"; };")" \
    "$(lockOf "$(pathNode a a '{"leaf":["leaf"]}'),$(pathNode leaf leaf),$(rootNode '{"a":"a","leaf":"leaf"}')")"
  fails "flake metadata of a directory that is no flake" flake metadata --json "path:$fixture/nothing"
  withConfig "experimental-features = nix-command" fails "flake metadata needs flakes" flake metadata --json "path:$flakes/leaf"
  if upstreamAtLeast 2.34.9; then
    git init --quiet "$gitFlake"
    cp "$flakes/a/flake.nix" "$flakes/a/flake.lock" "$gitFlake"
    gitRev=$(commitAll "$gitFlake")
    cp -Rp "$gitFlake" "$fixture/git-changed"
    printf 'x\n' >"$fixture/git-changed/x"
    git -C "$fixture/git-changed" add x
    prints "flake metadata --json of a flake with no inputs" flake metadata --json "path:$flakes/leaf"
    prints "flake metadata --json of a locked flake" flake metadata --json "path:$flakes/deep"
    prints "flake info, which is flake metadata" flake info --json "path:$flakes/leaf"
    inCopyOf "$flakes/a" writing otherLockFile prints "flake metadata with --no-write-lock-file and --output-lock-file of a locked flake" \
      flake metadata --json --no-write-lock-file --output-lock-file other.lock
  fi
  if upstreamAtLeast 2.36.1; then
    prints "flake metadata --json of a Git flake" flake metadata --json "git+file://$gitFlake"
    prints "flake metadata --json of a revision of a Git flake" flake metadata --json "git+file://$gitFlake?rev=$gitRev"
    prints "flake metadata --json of a Git flake with changes" flake metadata --json "git+file://$fixture/git-changed"
    prints "flake metadata of a locked flake" flake metadata "path:$flakes/deep"
    prints "flake metadata of a Git flake" flake metadata "git+file://$gitFlake"
    prints "flake metadata of a flake whose inputs follow" flake metadata "path:$flakes/mixed"
    # The fingerprint of a tarball and of a forge's repository.
    tar -C "$flakes" -cf "$fixture/a.tar" a
    prints "flake metadata --json of a tarball" flake metadata --json "file://$fixture/a.tar"
    prints "flake metadata --json of a GitHub repository" flake metadata --json github:nix-systems/default/da67096a3b9bf56a91d16901293e51ba5b49a27e
  fi
  echo

  echo "== flake show =="
  [ -n "$record" ] || onX86Linux || echo "  (most of what follows has x86_64-linux's outputs, and differs on this machine)"
  # The system is upstream's machine's, whose outputs are shown and whose
  # name a warning about the others gives.
  local derived='derivation { name = "x"; system = "x86_64-linux"; builder = "/bin/sh"; }'
  # A row of a flake with the outputs given, in which x is that derivation: the
  # row's label, the flake's name, its outputs and the command.
  ofOutputs() { comparingOutputs sameAnswer "$@"; }
  # The same, after the comparison its two answers must pass.
  comparingOutputs() {
    flake "$3" "{ outputs = { self }: let x = $derived; in $4; }"
    running "$1" "$2" "${@:5}" "path:$flakes/$3"
  }
  flake no-app '{ outputs = { self }: { apps.x86_64-linux.default = { program = "/bin/x"; }; }; }'
  fails "flake show of an app that is none" flake show --json "path:$flakes/no-app"
  mkdir "$flakes/legacy-malformed"
  printf '{ a = 1 }\n' >"$flakes/legacy-malformed/bad.nix"
  flake legacy-malformed '{ outputs = { self }: { legacyPackages.x86_64-linux.a = import ./bad.nix; }; }'
  unparsed running bothAsMeant "flake show --legacy of an import of a file that does not parse" flake show --legacy "path:$flakes/legacy-malformed"
  if upstreamAtLeast 2.36.1; then
    flake showing "{
      outputs = { self }: let x = $derived; each = output: { x86_64-linux = output; aarch64-linux = output; }; in {
        packages = each { default = x; described = x // { meta.description = \"described\"; }; };
        devShells = each { default = x; };
        checks = each { check = x; };
        formatter = each x;
        apps = each { default = { type = \"app\"; program = \"/bin/x\"; }; described = { type = \"app\"; program = \"/bin/x\"; meta.description = \"described\"; }; };
        legacyPackages = each { old = x; nested.deep = x; };
        hydraJobs = { job = x; set.job = x; };
        overlays.default = final: prev: { };
        nixosModules.default = { };
        nixosConfigurations.machine = { };
        templates.default = { path = ./.; description = \"a template\"; };
        defaultPackage = each x;
        lib.answer = 42;
        parity = 1;
        empty = { };
      };
    }"
    prints "flake show --json" flake show --json "path:$flakes/showing"
    prints "flake show --json --all-systems" flake show --json --all-systems "path:$flakes/showing"
    prints "flake show --json --legacy" flake show --json --legacy "path:$flakes/showing"
    prints "flake show" flake show "path:$flakes/showing"
    prints "flake show --all-systems --legacy" flake show --all-systems --legacy "path:$flakes/showing"
    # A row of the lines for a flake's outputs, and one of the JSON.
    shows() {
      ofOutputs "flake show of $1" "$2" "$3" flake show
      ofOutputs "flake show --json of $1" "$2" "$3" flake show --json
    }
    # nova-nix prints a control character as an escape, in a name and in a
    # description.  Upstream prints most as they are, and to no terminal
    # leaves an escape sequence out.  The JSON of both has escapes.
    # shellcheck disable=SC2016
    local escaped='(let esc = builtins.fromJSON "\"\\u001b\""; in { templates."a${esc}[31m\nb" = { path = ./.; description = "c${esc}[31md\ne"; }; })'
    apart $'0:*"a\\\\nb": template: cd\ne\n' '0:*"a\\u001b\[31m\\nb": template: c\\u001b\[31md\\u000ae'"$newline" \
      comparingOutputs bothAsMeant "flake show of names and descriptions with an escape sequence and a line feed" show-escape "$escaped" flake show
    ofOutputs "flake show --json of names and descriptions with an escape sequence and a line feed" show-escape "$escaped" flake show --json
    local tabbed='{ templates."a\tb\rc" = { path = ./.; description = "d\te\rf"; }; }'
    apart $'0:*"a\\\\tb\\\\rc": template: d\te\rf\n' '0:*"a\\tb\\rc": template: d\\u0009e\\u000df'"$newline" \
      comparingOutputs bothAsMeant "flake show of names and descriptions with a tab and a carriage return" show-tab "$tabbed" flake show
    ofOutputs "flake show --json of names and descriptions with a tab and a carriage return" show-tab "$tabbed" flake show --json
    shows "outputs that are empty sets" show-empty '{ packages = { x86_64-linux.a = x; aarch64-linux = { }; }; checks.x86_64-linux = { }; overlays = { }; templates = { }; hydraJobs = { }; }'
    shows "a package that is an integer" show-integer '{ packages.x86_64-linux = { a = x; b = 1; }; }'
    shows "outputs that import from a derivation" show-imports '{ checks.x86_64-linux.a = import x; hydraJobs = { b = import x; c = x; }; }'
    shows "packages that import from a derivation" show-imported '{ packages.x86_64-linux = import x; }'
    shows "a formatter whose meta throws" show-meta '{ formatter.x86_64-linux = x // { meta = throw "meta"; }; }'
    shows "a formatter whose type is an integer" show-type '{ formatter.x86_64-linux.type = 1; }'
    # What of a legacy package's failure is passed over, and what ends it.
    showsLegacy() {
      ofOutputs "flake show --legacy of $1" "$2" "{ legacyPackages.x86_64-linux.a = $3; }" flake show --legacy
    }
    ofOutputs "flake show --legacy of packages that fail beside one that does not" show-legacy \
      '{ legacyPackages.x86_64-linux = { a = throw "a"; b = 1 + "b"; c = x; }; }' flake show --legacy
    mkdir "$flakes/legacy-unbound"
    printf 'foo\n' >"$flakes/legacy-unbound/unbound.nix"
    ofOutputs "flake show --legacy of an import of a file with a variable nothing binds, beside a package" legacy-unbound \
      '{ legacyPackages.x86_64-linux = { a = import ./unbound.nix; b = x; }; }' flake show --legacy
    ofOutputs "flake show --legacy of a hash of no algorithm there is, beside a package" legacy-hash \
      '{ legacyPackages.x86_64-linux = { a = builtins.hashString "none" ""; b = x; }; }' flake show --legacy
    ofOutputs "flake show --legacy of a string that is no JSON, beside a package" legacy-json \
      '{ legacyPackages.x86_64-linux = { a = builtins.fromJSON "{"; b = x; }; }' flake show --legacy
    ofOutputs "flake show --legacy of a derivation with an output no store path can be named for, beside a package" legacy-output \
      '{ legacyPackages.x86_64-linux = { a = derivation { name = "d"; system = "x86_64-linux"; builder = "/bin/sh"; outputs = [ "a b" ]; }; b = x; }; }' flake show --legacy
    showsLegacy "a derivation with no name" legacy-nameless '{ type = "derivation"; }'
    showsLegacy "an import of a file that is not there" legacy-absent 'import ./absent.nix'
    showsLegacy "a file outside the flake" legacy-outside 'builtins.readFile /etc/passwd'
    showsLegacy "a call without end" legacy-endless '(let f = n: f n + 1; in f 0)'
    showsLegacy "a tarball that is not there" legacy-tarball "builtins.fetchTarball { url = \"file://$fixture/gone.tar.gz\"; sha256 = \"0000000000000000000000000000000000000000000000000000\"; }"
  fi
  echo

  echo "== flake check =="
  # A row of a flake with an output that breaks its kind's rule.
  wrong() {
    flake "wrong-$2" "{ outputs = { self }: { $3 }; }"
    fails "flake check of $1" flake check --no-build "path:$flakes/wrong-$2"
  }
  wrong "a package that is no derivation" package 'packages.x86_64-linux.default = 1;'
  wrong "packages of no system" system 'packages.parity = 1;'
  wrong "a check that throws" throws 'checks.x86_64-linux.x = throw "parity";'
  wrong "an overlay that is no function" overlay 'overlays.default = 1;'
  wrong "an overlay of another argument" argument 'overlays.default = self: super: { };'
  wrong "a template with no description" template 'templates.default = { path = ./.; };'
  wrong "a template whose path is not there" template-path 'templates.default = { path = ./absent; description = "x"; };'
  wrong "a Hydra job that is an integer" hydra 'hydraJobs.x = 1;'
  wrong "a bundler that is a set" bundler 'bundlers.x86_64-linux.default = { };'
  # A row of a flake whose outputs are checked and not built.
  checks() { ofOutputs "flake check of $1" "$2" "$3" flake check --no-build "${@:4}"; }
  checks "a package of another system, with --all-systems" check-system '{ packages.a-b.default = 1; lib = { }; }' --all-systems
  checks "an overlay whose argument is a set pattern" check-pattern '{ overlays.default = { final, ... }: { }; }'
  checks "a NixOS configuration that is no derivation" check-machine '{ nixosConfigurations.m.config.system.build.toplevel = 1; }'
  # A template in what the store holds of a directory of the flake.  The
  # directory's file is each row's own, so that neither finds in the store
  # what the other put there.
  stored() {
    mkdir -p "$flakes/$1/templates/t"
    printf '%s\n' "$1" >"$flakes/$1/templates/t/file"
    ofOutputs "flake ${*:2} of a template in the store's copy of a directory" "$1" \
      '{ templates.t = { path = "${./templates}/t"; description = "d"; }; }' flake "${@:2}"
  }
  stored check-stored-impure check --impure --no-build
  # And one in the output of a derivation that is not built.
  # shellcheck disable=SC2016
  local unbuilt='{ templates.t = { path = "${x}/t"; description = "d"; }; }'
  ofOutputs "flake check --no-build of a template in an output that is not built" check-unbuilt "$unbuilt" flake check --no-build
  ofOutputs "flake check --impure --no-build of a template in an output that is not built" check-unbuilt "$unbuilt" flake check --impure --no-build
  if upstreamAtLeast 2.34.9; then
    # A flake whose outputs are checked and not built.
    flake checking "{
      outputs = { self }: let x = $derived; in {
        packages.x86_64-linux.default = x;
        checks.x86_64-linux.check = x;
        devShells.x86_64-linux.default = x;
        formatter.x86_64-linux = x;
        apps.x86_64-linux.default = { type = \"app\"; program = \"/bin/x\"; };
        overlays.default = final: prev: { };
        nixosModules.default = { };
        templates.default = { path = ./.; description = \"a template\"; };
        lib.answer = 42;
      };
    }"
    prints "flake check --no-build" flake check --no-build "path:$flakes/checking"
    prints "flake check of a flake with an output there is none of" flake check --no-build "path:$flakes/leaf"
    wrong "an app with no type" app 'apps.x86_64-linux.default = { program = "/bin/x"; };'
    checks "Hydra jobs written after packages" check-jobs '{ packages.x86_64-linux.default = x; hydraJobs.a.b = x; }'
    checks "a package of another system" check-system '{ packages.a-b.default = 1; lib = { }; }'
    checks "outputs of the names older flakes give them" check-older '{ overlay = final: prev: { }; nixosModule = { }; }'
    checks "an app with no description" check-meta '{ apps.x86_64-linux.a = { type = "app"; program = "p"; meta = { }; }; }'
    checks "an app with an attribute no app has" check-app '{ apps.x86_64-linux.a = { type = "app"; program = "p"; y = 1; }; }'
    stored check-stored check
    stored check-stored-unbuilt check --no-build
    if onX86Linux && sudo -n mkdir "$rootHome" 2>/dev/null; then
      # A row of a flake whose checks are built, by the shell script each runs:
      # the comparison, the row's label, the flake's name and its checks, in
      # which builds makes one of a name and a script.  Upstream runs as root
      # on the store itself, since through a daemon every failed build has the
      # status 1, and builds one at a time, so what it says of two is in one
      # order.  Its home is root's own, since Nix warns of another's.
      built() {
        flake "$3" "{ outputs = { self }: let builds = name: script: derivation { inherit name; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" script ]; }; in { checks.x86_64-linux = $4; }; }"
        upstreamCommand=(sudo -n env -u SUDO_COMMAND "HOME=$rootHome" "NIX_CONFIG=$NIX_CONFIG" "$nixProgram" --store local --option max-jobs 1 flake check "path:$flakes/$3" "${@:5}")
        novaCommand=("$novaBin" flake check "path:$flakes/$3" --store "$novaStore" "${@:5}")
        row "flake check of $2" "$1"
      }
      local two='{ a = builds "check-first" "exit 3"; b = builds "check-second" "exit 4"; }'
      # A name of the run's own, since the store keeps what is built.
      local checkGood
      checkGood="builds \"check-good-$(basename "$fixture")\" \"echo good > \$out\""
      local good="{ a = $checkGood; }"
      local shared='(let d = builds "check-shared" "exit 3"; in { a = d; b = d; })'
      built sameMessage "a check that does not build" failing '{ fails = builds "fails" "exit 3"; }'
      built sameAnswer "one derivation that fails as two checks" built-same "$shared"
      built sameAnswer "one derivation that fails as two checks, with --keep-going" built-same "$shared" --keep-going
      built sameAnswer "two checks that fail" built-two "$two"
      built sameAnswer "two checks that fail, with --keep-going" built-two "$two" --keep-going
      # The second of these finds what the first built.
      built sameAnswer "a check that builds" built-good "$good"
      built sameAnswer "a check that is built" built-good "$good"
      if upstreamAtLeast 2.36.1; then
        built sameNames "a check that is built, with --print-out-paths" built-good "$good" --print-out-paths
        built sameAnswer "two checks that fail, with --print-out-paths" built-two "$two" --print-out-paths
        # The links a command made, by the base names of what they lead to.
        linksMade() {
          local link
          for link in r*; do echo "$link -> $(basename "$(readlink "$link")")"; done
        }
        local pair='let pair = name: derivation { inherit name; system = "x86_64-linux"; outputs = [ "out" "dev" ]; builder = "/bin/sh"; args = [ "-c" "echo out > $out; echo dev > $dev" ]; }; in'
        inCopyOf "$fixture/nothing" writing linksMade built sameNames "a check with two outputs, with --print-out-paths and --out-link" built-pair \
          "($pair { a = pair \"check-pair\"; })" --print-out-paths --out-link ./r
        inCopyOf "$fixture/nothing" writing linksMade built sameNames "a check with two outputs beside another, with --print-out-paths and --out-link" built-pairs \
          "($pair { a = pair \"check-pair\"; b = $checkGood; })" --print-out-paths --out-link ./r
      fi
      local above='{ a = builds "check-above" "echo ${builds "check-below" "exit 3"} > $out"; }'
      built sameAnswer "a check whose input fails" built-input "$above"
      built sameAnswer "a check whose input fails, with --keep-going" built-input "$above" --keep-going
    else
      leaveOut "checks that are built: they need x86_64-linux and passwordless sudo"
    fi
  fi
  if upstreamAtLeast 2.36.1; then
    # An import from a derivation is allowed there, but --no-build writes no
    # derivation, so there is none to build.
    flake importing "{ outputs = { self }: {
      packages.x86_64-linux.default = derivation {
        name = \"x\${toString (import (derivation { name = \"number\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo 1 > \$out\" ]; }))}\";
        system = \"x86_64-linux\";
        builder = \"/bin/sh\";
      };
    }; }"
    fails "flake check --no-build of a package that imports from a derivation" flake check --no-build "path:$flakes/importing"
    checks "a check with no drvPath" check-bare '{ checks.x86_64-linux.c = { type = "derivation"; name = "n"; }; }'
    checks "a check and a package that are integers, with --keep-going" check-both '{ checks.x86_64-linux.c = 1; packages.x86_64-linux.p = 1; }' --keep-going
    mkdir -p "$flakes/check-link/real/inner"
    ln -s real "$flakes/check-link/link"
    printf 'inner\n' >"$flakes/check-link/real/inner/file"
    # nova-nix names the link where its own store keeps the source, of a
    # repository too, whose files upstream reads where they are.
    local stops="' (or its ancestor) is a symlink"
    apart "1:error: path '/nix/store/*-source/link$stops" "1:error: path '$novaStore/*-source/link$stops" \
      comparingOutputs bothAsMeant "flake check of a template below a directory that is a link" check-link \
      '{ templates.t = { path = ./link/inner; description = "d"; }; }' flake check --no-build
    committed check-link
    apart "1:error: path '$fixture/check-link/link$stops" "1:error: path '$novaStore/*-source/link$stops" \
      running bothAsMeant "flake check of a template below a directory that is a link, in a Git repository" flake check --no-build "git+file://$fixture/check-link"
  fi
  echo

  echo "== flake prefetch and flake archive =="
  prints "flake prefetch --json of a tarball" flake prefetch --json "tarball+file://$archives/times.tar.gz"
  prints "flake prefetch --json of a file" flake prefetch --json "file+file://$tree/data.txt"
  prints "flake archive --json" flake archive --json "path:$flakes/deep"
  prints "flake archive --json --dry-run" flake archive --json --dry-run "path:$flakes/mixed"
  if upstreamAtLeast 2.34.9; then
    prints "flake prefetch --json of a path" flake prefetch --json "path:$tree"
    prints "flake prefetch of a path" flake prefetch "path:$tree"
    prints "flake prefetch-inputs" flake prefetch-inputs "path:$flakes/deep"
    # The registry maps an ID and a path.
    printf '{"flakes":[{"from":{"id":"leaf","type":"indirect"},"to":{"path":"%s","type":"path"}},{"from":{"path":"%s","type":"path"},"to":{"path":"%s","type":"path"}}],"version":2}\n' \
      "$flakes/leaf" "$fixture/gone" "$flakes/leaf" >"$fixture/direct.json"
    withConfig "flake-registry = $fixture/direct.json" prints "flake prefetch --json of a flake ID" flake prefetch --json leaf
    withConfig "flake-registry = $fixture/direct.json" prints "flake prefetch --json of a path the registry maps" flake prefetch --json "path:$fixture/gone"
  fi
  if upstreamAtLeast 2.36.1; then
    prints "flake prefetch --json of a revision" flake prefetch --json "git+file://$repo?rev=$firstRev"
    withConfig "flake-registry = $fixture/direct.json" fails "flake metadata of a path the registry maps" flake metadata --json "path:$fixture/gone"
  fi
  echo

  echo "== flake init, flake new and flake clone =="
  # The interpolation is Nix's, not the shell's.
  # shellcheck disable=SC2016
  flake templates '{ outputs = { self }: { templates = { default = { path = ./start; description = "a start"; }; welcoming = { path = ./start; description = "a start"; welcomeText = "# Welcome\nRead `flake.nix`."; }; }; }; }'
  mkdir -p "$flakes/templates/start/src"
  printf '{ outputs = { self }: { }; }\n' >"$flakes/templates/start/flake.nix"
  printf '#!/bin/sh\n' >"$flakes/templates/start/src/run.sh"
  chmod +x "$flakes/templates/start/src/run.sh"
  ln -s src/run.sh "$flakes/templates/start/run"
  settle "$flakes/templates"
  mkdir "$fixture/empty" "$fixture/begun"
  printf 'mine\n' >"$fixture/begun/flake.nix"
  local templates=path:$flakes/templates
  inCopyOf "$fixture/empty" writing filesMade fails "flake init of a template the flake has not" flake init -t "$templates#absent"
  clonedCommit() { git -C cloned log --format=%H; }
  inCopyOf "$fixture/empty" writing clonedCommit prints "flake clone of a repository" flake clone "git+file://$repo" --dest cloned
  fails "flake clone with no destination" flake clone "git+file://$repo"
  if upstreamAtLeast 2.34.9; then
    inCopyOf "$fixture/empty" writing filesMade prints "flake init of the default template" flake init -t "$templates"
    # Upstream renders what the template says as Markdown, and nova-nix prints
    # it as it is written.
    local wrote="0:wrote: \"$work/flake.nix\"${newline}wrote: \"$work/run\"${newline}wrote: \"$work/src/run.sh\"${newline}wrote: \"$work/src\"$newline$newline$newline"
    local made="$newline./$newline./flake.nix$newline*$newline./run -> src/run.sh$newline./src/$newline./src/run.sh$newline"
    apart "${wrote}Welcome$newline${newline}Read flake.nix.$made" "${wrote}# Welcome${newline}Read \`flake.nix\`.$made" \
      inCopyOf "$fixture/empty" writing filesMade running bothAsMeant "flake init of a template that says welcome" flake init -t "$templates#welcoming"
    inCopyOf "$fixture/empty" writing filesMade prints "flake new" flake new -t "$templates" new
    inCopyOf "$flakes/templates/start" writing filesMade prints "flake init over the same files" flake init -t "$templates"
    inCopyOf "$fixture/begun" writing filesMade fails "flake init over a file of the same name" flake init -t "$templates"
    inCopyOf "$fixture/begun" fails "flake clone to a path that is there" flake clone "path:$tree" --dest flake.nix
  fi
  echo

  echo "== the registry commands =="
  registryFile() { cat registry.json; }
  printf '{"flakes":[{"from":{"id":"leaf","type":"indirect"},"to":{"path":"%s","type":"path"}},{"exact":true,"from":{"id":"other","type":"indirect"},"to":{"path":"%s","type":"path"}}],"version":2}\n' "$flakes/leaf" "$flakes/other" >"$fixture/registry.json"
  mkdir "$fixture/registered"
  cp "$fixture/registry.json" "$fixture/registered/registry.json"
  withConfig "flake-registry = $fixture/registry.json" prints "registry list" registry list
  inCopyOf "$fixture/empty" writing registryFile prints "registry add to a file that is not there" registry add --registry "$work/registry.json" mine "path:$tree"
  inCopyOf "$fixture/registered" writing registryFile prints "registry add over an entry" registry add --registry "$work/registry.json" leaf "path:$tree"
  inCopyOf "$fixture/registered" writing registryFile prints "registry remove" registry remove --registry "$work/registry.json" leaf
  inCopyOf "$fixture/registered" writing registryFile prints "registry remove of an entry there is none of" registry remove --registry "$work/registry.json" absent
  if upstreamAtLeast 2.34.9; then
    inCopyOf "$fixture/registered" writing registryFile prints "registry pin" registry pin --registry "$work/registry.json" leaf "path:$flakes/leaf"
    withConfig "flake-registry = $fixture/registry.json" prints "registry resolve" registry resolve leaf
    withConfig "flake-registry = $fixture/registry.json" fails "registry resolve of an ID there is none of" registry resolve absent
    # A registry file that has one entry, as a pattern: the entry's ID, its
    # path and the lines of what else it says of the flake.
    registryOf() {
      printf '{\n  "flakes": \\[\n    {\n      "from": {\n        "id": "%s",\n        "type": "indirect"\n      },\n      "to": {\n%s        "path": "%s",\n        "type": "path"\n      }\n    }\n  \\],\n  "version": 2\n}' "$1" "${3:-}" "$2"
    }
    # Upstream reads the file from the root of the file system, where there is
    # none, and writes it from the working directory, where nova-nix does both.
    apart "0:$newline$(registryOf mine "$tree")" "0:$newline{*\"id\": \"leaf\",*\"id\": \"other\",*\"id\": \"mine\",*\"path\": \"$tree\",*" \
      inCopyOf "$fixture/registered" writing registryFile running bothAsMeant "registry add to a file named with ./" registry add --registry ./registry.json mine "path:$tree"
    flake holding '{ outputs = { self }: { }; }'
    mkdir "$flakes/holding/sub"
    cp "$flakes/leaf/flake.nix" "$flakes/holding/sub"
    settle "$flakes/holding"
    printf '{"flakes":[{"from":{"id":"held","type":"indirect"},"to":{"dir":"sub","path":"%s","type":"path"}}],"version":2}\n' "$flakes/holding" >"$fixture/held.json"
    withConfig "flake-registry = $fixture/registry.json" inCopyOf "$fixture/empty" writing registryFile prints "registry pin of an ID to what it is mapped to" registry pin --registry "$work/registry.json" leaf
    # Upstream loses the directory that the flake is in, and nova-nix keeps it.
    local unlocked="0:warning: flake 'path:$flakes/holding?lastModified=$fixtureTime' is not locked$newline"
    local final="        \"__final\": true,$newline" sub="        \"dir\": \"sub\",$newline" dated="        \"lastModified\": $fixtureTime,$newline"
    apart "$unlocked$(registryOf held "$flakes/holding" "$final$dated")" "$unlocked$(registryOf held "$flakes/holding" "$final$sub$dated")" \
      withConfig "flake-registry = $fixture/held.json" inCopyOf "$fixture/empty" writing registryFile \
      running bothAsMeant "registry pin of an ID mapped to a directory of a flake" registry pin --registry "$work/registry.json" held
    apart "$unlocked$(registryOf mine "$flakes/holding" "$final$dated")" "$unlocked$(registryOf mine "$flakes/holding" "$final$sub$dated")" \
      inCopyOf "$fixture/empty" writing registryFile \
      running bothAsMeant "registry pin to a directory of a flake" registry pin --registry "$work/registry.json" mine "path:$flakes/holding?dir=sub"
  fi
  echo
}

if [ -n "$record" ]; then
  printf 'upstream: %s\nfixture: %s\n' "$upstreamVersion" "$fixture" >"$record"
fi
echo "upstream: $upstreamVersion${answers:+, as recorded in $answers}"
[ -n "$record" ] || echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo "fixture:  $fixture"
echo
for group in "${groups[@]}"; do
  "${group}Cases"
done

left=""
[ "$leftOut" -eq 0 ] || left=", $leftOut marked -- and left out"
if [ -n "$record" ]; then
  printf '%d answers recorded in %s%s\n' "$checked" "$record" "$left"
  exit 0
fi
printf '%d checked, %d differing%s\n' "$checked" "$failures" "$left"
[ "$failures" -eq 0 ]
