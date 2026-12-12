#!/usr/bin/env bash
# Hold nova-nix's daemon socket to upstream's where a socket address has no
# room for the socket's path: upstream's client must reach a daemon of
# nova-nix's that listens at such a path, and a socket whose file name alone
# has no room must be refused by both, to a client and to a daemon, in the
# same words.
#
# A socket address holds a path of fewer bytes than its sun_path has, 108 on
# Linux and 104 on macOS.  Upstream binds and connects a longer path through
# the socket's directory (bindConnectProcHelper in unix-domain-socket.cc):
# from 2.36.0 on Linux by the link /proc/self/fd gives a descriptor of the
# directory, and at every release, where that cannot be done, from a child
# that changes into the directory.  So the first section runs at every
# release: nova-nix's daemon listens at a path longer than either system's
# address holds, upstream's nix-store adds a file through it, and the
# daemon's store must then hold that file at the path upstream printed.
#
# A file name that alone has no room is reached neither way.  From 2.36.0
# upstream on Linux refuses it before anything else, as
# `socket path "PATH" is too long` (tryBindConnectAtDir); 2.34.9 and 2.24.9
# leave it to the child, whose refusal reaches the parent with no reason, as
# `cannot connect to socket at 'PATH'`.  nova-nix follows 2.36.0, so the
# second section runs from that release: a client of each, and a daemon of
# each, is given such a socket, and each pair must exit 1 with the same last
# line on standard error.  The lines before it are not compared: upstream's
# client meets the socket while it evaluates, and reports it under a trace.
#
# nova-nix's daemon serves a store of its own in the scratch directory.
# Upstream's daemon is named one there too, which it never opens, as it
# fails to bind first; nothing here reaches the machine's store or daemon.
#
# NOVA_NIX_BIN names the executable under test; nix-store, nix-instantiate
# and nix-daemon come from PATH, and python3, which says when the daemon is
# listening.  Portable to bash 3.2, which is what macOS ships: no mapfile,
# no associative arrays.
#
# No set -e: a mismatch is a row of the table, not a reason to stop before
# the rest of the set has run.
set -uo pipefail

novaBin=${NOVA_NIX_BIN:?set NOVA_NIX_BIN to the nova-nix executable}
for tool in nix-store nix-instantiate nix-daemon python3; do
  command -v "$tool" >/dev/null 2>&1 || {
    echo "$tool is not on PATH; this script needs it" >&2
    exit 1
  }
done

# A registered store path is read-only, so the cleanup makes the scratch
# tree writable before removing it, having stopped the daemon that is
# running, if one is.
scratch=$(mktemp -d) || exit 1
daemon=
cleanup() {
  [ -z "$daemon" ] || {
    kill "$daemon" 2>/dev/null
    wait "$daemon" 2>/dev/null
  }
  chmod -R u+w "$scratch" 2>/dev/null
  rm -rf "$scratch"
}
trap cleanup EXIT

checked=0
failures=0

# How many tenths of a second a daemon is given to listen, or to fail to.
startTenths=600

# Whether the Nix under comparison is at least the named release, for a
# behaviour upstream changed and nova-nix follows.
upstreamVersion=$(nix-instantiate --version 2>&1 | head -n1 | sed 's/.* //')
upstreamAtLeast() {
  [ "$(printf '%s\n%s\n' "$1" "$upstreamVersion" | sort -V | head -n1)" = "$1" ]
}

# Whether a daemon accepts a connection at a socket.  The socket is named
# from its directory, by a file name every address has room for, so the
# answer does not rest on reaching a long path.
listening() {
  (cd "$(dirname "$1")" && python3 -I -c '
import socket, sys
socket.socket(socket.AF_UNIX).connect(sys.argv[1])
' "$(basename "$1")") 2>/dev/null
}

# Run a daemon that must fail to listen, its standard error to the log
# named first, and give its status.  One that listens would serve until
# stopped, so one still running when its time is up is stopped, and its
# status is the signal's; until it has ended it is the cleanup's to stop.
failingDaemon() {
  local log=$1 waited=0 status
  shift
  "$@" </dev/null >/dev/null 2>"$log" &
  daemon=$!
  while kill -0 "$daemon" 2>/dev/null; do
    if [ "$waited" -ge "$startTenths" ]; then
      kill "$daemon" 2>/dev/null
      break
    fi
    sleep 0.1
    waited=$((waited + 1))
  done
  wait "$daemon"
  status=$?
  daemon=
  return "$status"
}

# The line a log ends with, without the indentation upstream gives an error
# under a trace.
lastLine() {
  tail -n1 "$1" | sed 's/^ *//'
}

# A label for a refusal both sides were asked for: each must have exited 1,
# and the last line of each must be the same.
refuses() {
  local upstreamLine novaLine
  checked=$((checked + 1))
  upstreamLine=$(lastLine "$scratch/upstream.log")
  novaLine=$(lastLine "$scratch/nova.log")
  if [ "$upstreamStatus" -eq 1 ] && [ "$novaStatus" -eq 1 ] &&
    [ -n "$upstreamLine" ] && [ "$upstreamLine" = "$novaLine" ]; then
    printf '  ok    %s: %s\n' "$1" "$novaLine"
  else
    failures=$((failures + 1))
    printf '  DIFF  %s\n' "$1"
    printf '          upstream    (exit %s)\n' "$upstreamStatus"
    sed 's/^/            /' "$scratch/upstream.log"
    printf '          nova-nix    (exit %s)\n' "$novaStatus"
    sed 's/^/            /' "$scratch/nova.log"
  fi
}

echo "upstream: $(nix-store --version 2>&1 | head -n1)"
echo "nova-nix: $("$novaBin" --version 2>&1 | head -n1)"
echo

echo "== a socket whose path a socket address has no room for =="
# One directory name longer than either system's address, so the path is
# too long for it whatever the scratch directory is.
socket=$scratch/$(printf '%0120d' 0 | tr 0 d)/socket
mkdir "$(dirname "$socket")"
echo "added through the daemon" >"$scratch/file"
"$novaBin" daemon --store "$scratch/store" --socket-path "$socket" >"$scratch/nova.log" 2>&1 &
daemon=$!
# Until the daemon listens, or has ended or been given its time without
# listening, which upstream's client then finds.
waited=0
until listening "$socket" || ! kill -0 "$daemon" 2>/dev/null || [ "$waited" -ge "$startTenths" ]; do
  sleep 0.1
  waited=$((waited + 1))
done
checked=$((checked + 1))
added=$(nix-store --store "unix://$socket" --add "$scratch/file" 2>"$scratch/upstream.log")
upstreamStatus=$?
kill "$daemon" 2>/dev/null
wait "$daemon" 2>/dev/null
daemon=
label="upstream's client adds a file through nova-nix's daemon, at a path of ${#socket} bytes"
if [ "$upstreamStatus" -eq 0 ] && [ "${added%/*}" = /nix/store ] &&
  cmp -s "$scratch/store/${added##*/}" "$scratch/file"; then
  printf '  ok    %s\n' "$label"
else
  failures=$((failures + 1))
  printf '  DIFF  %s\n' "$label"
  printf '          upstream    (exit %s) %s\n' "$upstreamStatus" "$added"
  sed 's/^/            /' "$scratch/upstream.log"
  printf '          nova-nix'"'"'s daemon\n'
  sed 's/^/            /' "$scratch/nova.log"
fi
echo

if upstreamAtLeast 2.36.0; then
  echo "== a socket whose file name alone a socket address has no room for =="
  # 107 bytes and the zero that ends them are the 108 of Linux's sun_path,
  # the least upstream refuses.
  unreachable=$scratch/$(printf '%0107d' 0 | tr 0 n)
  expr='derivation { name = "parity-daemon"; system = "parity"; builder = "/bin/sh"; }'
  nix-instantiate --store "unix://$unreachable" -E "$expr" >/dev/null 2>"$scratch/upstream.log"
  upstreamStatus=$?
  "$novaBin" instantiate --store "unix://$unreachable" --expr "$expr" >/dev/null 2>"$scratch/nova.log"
  novaStatus=$?
  refuses "a client's connection"
  failingDaemon "$scratch/upstream.log" env NIX_DAEMON_SOCKET_PATH="$unreachable" nix-daemon --store "$scratch/upstream-store"
  upstreamStatus=$?
  failingDaemon "$scratch/nova.log" env NIX_DAEMON_SOCKET_PATH="$unreachable" "$novaBin" daemon --store "$scratch/unbound-store"
  novaStatus=$?
  refuses "a daemon's socket"
  echo
fi

printf '%d checked, %d differing\n' "$checked" "$failures"
[ "$failures" -eq 0 ]
