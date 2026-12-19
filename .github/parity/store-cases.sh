#!/usr/bin/env bash
# Add files and directories to a store with nova-nix's store add and store
# add-fixed and with upstream's nix store add and nix-store --add-fixed, a
# row at a time, and compare what the two do: the status each exits with,
# the base name of each store path it prints, and for a refusal the last
# line it writes on standard error.  Two base names agree only where the
# store paths do, and a store path's hash covers the name, the method and
# the hash of what was added.
#
# Each side adds to a store of its own in the scratch directory, upstream's
# rooted there (StoreReference::parse in store-reference.cc), so neither
# the machine's store nor its daemon takes part.  nova-nix prints a path
# under its store's directory and upstream under /nix/store, so the rows
# compare base names.  Both run in the directory that holds what they add,
# so a relative path names the same file and a refusal names the same
# absolute path.
#
# Where the pinned releases differ there are rows only from the release
# that began what nova-nix follows.  From 2.35.0 upstream opens what it adds
# before it reads it (makeFSSourceAccessor in posix-source-accessor.cc):
# a path it cannot open is refused as `opening file "PATH": REASON`, a
# symlink there is read as the symlink, and a directory or a symlink read
# as a file's bytes, which nix store add --dry-run --mode flat asks for, is
# refused as `'PATH' is not a regular file` or `file 'PATH' is a symlink`.
# From 2.34.0 nix store add names what it adds for its path's last
# component (path.filename() in CmdAddToStore), which a path that ends in
# a separator does not have; before it, as at 2.24.9, the separators are
# dropped first (baseNameOf).
#
# The last section adds through upstream's own daemon, which serves a store
# of its own in the scratch directory at a socket there and trusts no
# client.  A daemon takes from a client it does not trust a path whose
# content address makes it, with no signature
# (ValidPathInfo::checkSignatures in path-info.cc), and holds the NAR to the
# hash, the size and the content address the add claims
# (LocalStore::addToStore in local-store.cc).  Each add must print what
# upstream's own command prints for the same object, and the daemon must
# then hold each path printed, valid and with what upstream's own store
# holds there.  The section runs at every pinned release, whose daemons
# read the claim and the NAR an add sends in the same order
# (WorkerProto::Op::AddToStoreNar in daemon.cc).  The daemon acts on
# SIGTERM only once its accept loop wakes, for a connection or a worker
# that ends (serveUnixSocket in unix-socket-server.cc, whose interrupt the
# signal thread only flags), so it is stopped as upstream's own tests stop
# theirs (killDaemon in tests/functional/common/functions.sh): SIGTERM, a
# while to end, then SIGKILL.
#
# Every command runs under timeout, so one that never ends fails its row,
# with what it and the daemon wrote, rather than holding the job.
#
# NOVA_NIX_BIN names the executable under test; nix, nix-store,
# nix-instantiate and nix-daemon come from PATH, python3, which says when
# the daemon is listening, and coreutils' timeout.  Portable to bash 3.2,
# which is what macOS ships: no mapfile, no associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix nix-store nix-instantiate nix-daemon python3 timeout; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it, having stopped the daemon that is
# running, if one is.  The scratch directory is spelled with its symlinks
# resolved: upstream refuses a store with a symlink among its ancestors
# (LocalStore's constructor in local-store.cc), and on macOS the temporary
# directory is below the symlink /var.
scratch=$(mktemp -d) || exit 1
daemon=

# How many tenths of a second the daemon is given to end once it is told
# to, as upstream's tests give theirs.
stopTenths=100

# Stop the daemon that is running, if one is: SIGTERM, which it acts on
# only once its accept loop wakes, the time it is given to end, and then
# SIGKILL.
stopDaemon() {
  local waited=0
  [ -n "$daemon" ] || return 0
  kill "$daemon" 2>/dev/null
  while kill -0 "$daemon" 2>/dev/null && [ "$waited" -lt "$stopTenths" ]; do
    sleep 0.1
    waited=$((waited + 1))
  done
  kill -9 "$daemon" 2>/dev/null
  wait "$daemon" 2>/dev/null
  daemon=
}

cleanup() {
  stopDaemon
  chmod -R u+w "$scratch" 2>/dev/null
  rm -rf "$scratch"
}
trap cleanup EXIT
scratch=$(cd "$scratch" && pwd -P) || exit 1

checked=0
failures=0

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-instantiate --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# What each side adds, in the directory both run in: a file, a second file,
# a directory holding one, and a symlink to the first file.
files=$scratch/files
mkdir -p "$files/dir"
echo "an installer nothing can download" >"$files/installer.bin"
echo "another file" >"$files/other.bin"
echo foo >"$files/dir/bar"
ln -s installer.bin "$files/link"

# Upstream's nix command, with the experimental feature it needs: the
# words a command line starts with, so timeout can run it.
upstreamNix=(nix --extra-experimental-features nix-command)

# How many seconds a command is given, and then how many more once it is
# told to end, before it is killed.  Every command here ends within a few
# seconds; the bound is what one that never ends costs, and a daemon that
# stops answering leaves each of the ten or so commands through it after
# that to run out its bound, which this one keeps well within the job's
# time.
commandSeconds=30
killSeconds=10

# Run a command, ended if it outlasts its time, and saying so on standard
# error: timeout exits 124 when it ended the command, and 137 when it had
# to kill it.
bounded() {
  local status
  timeout -k "$killSeconds" "$commandSeconds" "$@"
  status=$?
  case $status in
    124 | 137) echo "no end after $commandSeconds seconds: $*" >&2 ;;
  esac
  return "$status"
}

# Run one side's command in the files' directory, bounded: its status, the
# base name of each line it prints, and what it writes on standard error,
# each to a file named for the side.
runSide() {
  local side=$1
  shift
  (cd "$files" && bounded "$@") >"$scratch/$side.out" 2>"$scratch/$side.err"
  echo "$?" >"$scratch/$side.status"
  sed 's|.*/||' "$scratch/$side.out" >"$scratch/$side.names"
}

# Report a row: both sides must exit with the same status and print the
# same base names, and when they fail, end standard error with the same
# line.
compare() {
  local label=$1 upstreamStatus novaStatus upstreamLast novaLast side
  checked=$((checked + 1))
  upstreamStatus=$(cat "$scratch/upstream.status")
  novaStatus=$(cat "$scratch/nova.status")
  upstreamLast=$(tail -n1 "$scratch/upstream.err")
  novaLast=$(tail -n1 "$scratch/nova.err")
  if [ "$upstreamStatus" = "$novaStatus" ] && cmp -s "$scratch/upstream.names" "$scratch/nova.names" &&
    { [ "$upstreamStatus" -eq 0 ] || [ "$upstreamLast" = "$novaLast" ]; }; then
    printf '  ok    %s: %s\n' "$label" "$(tr '\n' ' ' <"$scratch/nova.names")$novaLast"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    for side in upstream nova; do
      printf '          %s    (exit %s)\n' "$side" "$(cat "$scratch/$side.status")"
      sed 's/^/            /' "$scratch/$side.out" "$scratch/$side.err"
    done
  fi
}

# A row of nix-store --add-fixed against store add-fixed, given the
# arguments after each one's command.
fixed() {
  local label=$1
  shift
  runSide upstream nix-store --store "$scratch/upstream" --add-fixed "$@"
  runSide nova "$novaBin" store add-fixed --store "$scratch/nova/store" "$@"
  compare "store add-fixed $label"
}

# A row of nix store add against store add, given the arguments after each
# one's command.
added() {
  local label=$1
  shift
  runSide upstream "${upstreamNix[@]}" store add --store "$scratch/upstream" "$@"
  runSide nova "$novaBin" store add --store "$scratch/nova/store" "$@"
  compare "store add $label"
}

# Upstream's daemon, over a store of its own, at a socket of its own.
daemonStore=$scratch/daemon
socket=$scratch/socket

# How many tenths of a second the daemon is given to listen.
startTenths=600

# Whether a daemon accepts a connection at a socket, named from its
# directory, as daemon-cases.sh asks, within a few seconds.
listening() {
  (cd "$(dirname "$1")" && python3 -I -c '
import socket, sys
s = socket.socket(socket.AF_UNIX)
s.settimeout(5)
s.connect(sys.argv[1])
' "$(basename "$1")") 2>/dev/null
}

# A row of its own for what nova-nix printed in the row before it: each
# path must be valid in the daemon's store, which upstream's client asks
# the daemon, and hold there what upstream's own store holds at that path.
held() {
  local label=$1 name verdict=ok
  checked=$((checked + 1))
  : >"$scratch/held.log"
  [ -s "$scratch/nova.names" ] || verdict=DIFF
  # The loop reads the names on standard input, which a command in it
  # must not read.
  while IFS= read -r name; do
    bounded nix-store --store "unix://$socket" --check-validity "/nix/store/$name" </dev/null >>"$scratch/held.log" 2>&1 &&
      diff -r "$daemonStore/nix/store/$name" "$scratch/upstream/nix/store/$name" >>"$scratch/held.log" 2>&1 ||
      verdict=DIFF
  done <"$scratch/nova.names"
  if [ "$verdict" = ok ]; then
    printf '  ok    %s\n' "$label"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$label"
    sed 's/^/            /' "$scratch/held.log"
  fi
}

# What the daemon has written, below the rows of an add through it when
# one of them differs, given the count of differing rows before the add.
daemonLogAfter() {
  [ "$failures" -eq "$1" ] || {
    printf '          upstream'"'"'s daemon\n'
    sed 's/^/            /' "$scratch/daemon.log"
  }
}

# A row of nix-store --add-fixed against store add-fixed through upstream's
# daemon, given the arguments after each one's command, and the row of what
# the daemon holds after it.
fixedThroughDaemon() {
  local label=$1 before=$failures
  shift
  runSide upstream nix-store --store "$scratch/upstream" --add-fixed "$@"
  runSide nova "$novaBin" store add-fixed --store "unix://$socket" "$@"
  compare "store add-fixed $label"
  held "store add-fixed $label: the daemon holds it"
  daemonLogAfter "$before"
}

# A row of nix store add against store add through upstream's daemon, given
# the arguments after each one's command, and the row of what the daemon
# holds after it.
addedThroughDaemon() {
  local label=$1 before=$failures
  shift
  runSide upstream "${upstreamNix[@]}" store add --store "$scratch/upstream" "$@"
  runSide nova "$novaBin" store add --store "unix://$socket" "$@"
  compare "store add $label"
  held "store add $label: the daemon holds it"
  daemonLogAfter "$before"
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

echo "== store add-fixed and nix-store --add-fixed =="
fixed "of a file's bytes under SHA-256" sha256 installer.bin
fixed "of a file's bytes under SHA-1" sha1 installer.bin
fixed "of a file's bytes under MD5" md5 installer.bin
fixed "of a file's bytes under SHA-512" sha512 installer.bin
fixed "of a file's NAR under SHA-512" --recursive sha512 installer.bin
fixed "of a directory's NAR under SHA-256" --recursive sha256 dir
fixed "of a directory's NAR under SHA-1, the flag after the algorithm" sha1 --recursive dir
fixed "of a directory named with a separator after it" --recursive sha256 dir/
fixed "of two files, in order" sha256 installer.bin other.bin
if upstreamAtLeast 2.35.0; then
  fixed "of a symlink's NAR" --recursive sha256 link
  fixed "of a path that is not there" sha256 missing
fi
echo

echo "== store add and nix store add =="
added "of a directory, as its NAR under SHA-256" dir
added "of a file as its bytes" --mode flat installer.bin
added "of a file as its bytes under SHA-1, under another name" --mode flat --hash-algo sha1 --name renamed installer.bin
added "of a file as a text" --mode text installer.bin
added "of a directory's NAR under SHA-512" --hash-algo sha512 dir
added "with --dry-run" --dry-run --name dry dir
if upstreamAtLeast 2.34.0; then
  added "of a path that ends in a separator, which names nothing" dir/
fi
if upstreamAtLeast 2.35.0; then
  added "of a symlink" link
  added "of a path that is not there" missing
  added "with --dry-run of a directory as a file's bytes" --dry-run --mode flat dir
  added "with --dry-run of a symlink as a file's bytes" --dry-run --mode flat link
fi
echo

echo "== through upstream's daemon =="
# Until 2.36.0, which dropped the feature, nix-daemon takes --force-untrusted
# only under the daemon-trust-override experimental feature, and the oracle
# runs with none on.
daemonConfig=
if ! upstreamAtLeast 2.36.0; then
  daemonConfig="extra-experimental-features = daemon-trust-override"
fi
# The store is given as a setting the command line overrides.  From 2.36.0
# the daemon serves each connection from a worker it starts anew, which
# is handed only those settings (daemonLoop in src/nix/unix/daemon.cc);
# nix-daemon's own --store sets the store without overriding the setting
# (LegacyArgs in shared.cc), so a worker would take the store auto finds,
# the daemon at NIX_DAEMON_SOCKET_PATH, which is this one, and connect to
# it again for each operation, without end.  --option overrides it
# (Config::set in configuration.cc), at every release.
env NIX_DAEMON_SOCKET_PATH="$socket" NIX_CONFIG="$daemonConfig" nix-daemon --option store "$daemonStore" --force-untrusted </dev/null >"$scratch/daemon.log" 2>&1 &
daemon=$!
# Until the daemon listens, or has ended or been given its time without
# listening.
waited=0
until listening "$socket" || ! kill -0 "$daemon" 2>/dev/null || [ "$waited" -ge "$startTenths" ]; do
  sleep 0.1
  waited=$((waited + 1))
done
if listening "$socket"; then
  fixedThroughDaemon "of a file's bytes under SHA-256, through upstream's daemon" sha256 installer.bin
  fixedThroughDaemon "of the same file again, which upstream's daemon holds" sha256 installer.bin
  fixedThroughDaemon "of a directory's NAR under SHA-512, through upstream's daemon" --recursive sha512 dir
  addedThroughDaemon "of a directory, as its NAR under SHA-256, through upstream's daemon" dir
  addedThroughDaemon "of a file as a text, through upstream's daemon" --mode text installer.bin
else
  checked=$((checked + 1))
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "upstream's daemon did not listen at $socket"
  sed 's/^/            /' "$scratch/daemon.log"
fi
stopDaemon
echo

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
