#!/usr/bin/env bash
# Check nova-nix daemon install and daemon uninstall on Linux and macOS, from a
# release made of a release tree, over a store of one user's and over installs
# for every user of the installer's script.  It makes and removes /nix, which on
# macOS is an APFS volume, the build users and the daemon's service, and a user
# of its own, with sudo, so it runs on a machine that is thrown away, that has
# systemd or launchd and that has no /nix.
#
# Usage: .github/posix-exe/check-daemon-uninstall.sh RELEASE
#   RELEASE   the tree a release archive holds, as stage.sh lays it out
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 RELEASE" >&2
  exit 2
fi
release=$(cd "$1" && pwd)
installer_url=https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1.9.2/install.sh
os=$(uname -s)
label=ai.novavero.nova-nix.daemon
socket=/nix/var/nix/daemon-socket/socket
# How many seconds the daemon has to open its socket in on macOS, and to stop.
start_seconds=60
record=/nix/.nova-nix-daemon
daemon_program=/nix/var/nova-nix/bin/nova-nix
# The startup files of the system that the script adds its lines to.
startup=(/etc/bash.bashrc /etc/bashrc /etc/zsh/zshrc /etc/zshrc)
own_startup=(/etc/profile.d/nova-nix.sh /etc/fish/conf.d/nova-nix.fish /usr/local/etc/fish/conf.d/nova-nix.fish)
# The stem of the release's archive, the service's file, what names a build
# user, the find test for a mode with any of the bits that open a node, where the
# command's own release is put, which only root can change, how a builder makes a
# number, and the folders the system keeps in a volume, which are no part of a
# store.
if [ "$os" = Linux ]; then
  stem=nova-nix-linux-x64
  unit=/etc/systemd/system/nova-nix-daemon.service
  user_prefix=nixbld
  open_bits=/6022
  rooted=/usr/local/lib/nova-nix-checked
  number='read -r id < /proc/sys/kernel/random/uuid'
  kept=(-false)
else
  stem=nova-nix-macos-arm64
  unit=/Library/LaunchDaemons/$label.plist
  user_prefix=_nixbld
  open_bits=+6022
  rooted=/Library/nova-nix-checked
  # shellcheck disable=SC2016 # The builder's to expand.
  number='id=$(/usr/bin/uuidgen)'
  kept=(-name .fseventsd -o -name .Trashes -o -name .Spotlight-V100 -o -name .TemporaryItems)
fi
# The output holds a number made as it is built, so a second build is told
# from the first.
# shellcheck disable=SC2016 # $out and $id are the builder's to expand.
expression='derivation { name = "checked"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "'$number' && echo $id > $out" ]; }'

fail() {
  echo "::error::$*"
  if [ "$os" = Linux ]; then
    sudo journalctl --no-pager --unit nova-nix-daemon.service || true
  else
    sudo tail -n 40 /var/log/nova-nix-daemon.log || true
  fi
  exit 1
}

# Fail with the words given, and what differs, unless both listings are the same.
unchanged() {
  [ "$1" = "$2" ] || fail "$3: $(diff <(echo "$1") <(echo "$2"))"
}

# Who owns a node, and its mode with its owner and group, which GNU and BSD stat
# name their own way.
owner_of() {
  if [ "$os" = Linux ]; then stat -c %u "$1"; else stat -f %u "$1"; fi
}
mode_owner_group() {
  if [ "$os" = Linux ]; then
    stat -c '%a %U %G' "$1"
  else
    printf '%o %s\n' "0$(stat -f %Mp%Lp "$1")" "$(stat -f '%Su %Sg' "$1")"
  fi
}

# The first node below the roots given, up to --, that the tests after it match,
# found as root and but for what the system keeps in a volume.
first_node() {
  local roots=()
  while [ "$1" != -- ]; do
    roots+=("$1")
    shift
  done
  shift
  sudo find "${roots[@]}" \( "${kept[@]}" \) -prune -o \( "$@" \) -print | sed -n 1p
}

# Each node with its type, mode, owner, group, size and where a link leads.  A
# folder has no size on macOS, where it counts what the system keeps in it.
listing() {
  if [ "$os" = Linux ]; then
    sudo find "$@" -printf '%p %y %m %U %G %s %l\n' | sort
  else
    sudo find "$@" \( "${kept[@]}" \) -prune -o -type d -exec stat -f '%N %HT %p %u %g' {} + \
      -o -exec stat -f '%N %HT %p %u %g %z %Y' {} + | sort
  fi
}

build_users() {
  if [ "$os" = Linux ]; then
    getent passwd | grep "^$user_prefix" || true
  else
    dscl . -list /Users | grep "^$user_prefix" || true
  fi
}

group_there() {
  if [ "$os" = Linux ]; then
    getent group nixbld >/dev/null
  else
    dscl . -read /Groups/nixbld >/dev/null 2>&1
  fi
}

daemon_runs() {
  if [ "$os" = Linux ]; then
    systemctl is-active --quiet nova-nix-daemon.service
  else
    launchctl print "system/$label" >/dev/null 2>&1
  fi
}

daemon_enabled() {
  if [ "$os" = Linux ]; then
    [ "$(systemctl is-enabled nova-nix-daemon.service)" = enabled ]
  else
    local listed
    listed=$(launchctl print-disabled system) || return 1
    [[ $listed != *"\"$label\" => disabled"* && $listed != *"\"$label\" => true"* ]]
  fi
}

# Whether macOS has no volume of nova-nix's.
no_volume() {
  local volumes
  volumes=$(diskutil apfs list) || return 1
  [[ $volumes != *'nova-nix Store'* ]]
}

# The system's own reader takes the service's file.
check_unit() {
  if [ "$os" = Linux ]; then
    systemd-analyze verify "$unit"
  else
    plutil -lint "$unit" >/dev/null
  fi
}

# Start the daemon.  systemd says it has started once it listens, and what runs
# next holds it to that; launchd has no such word, so its socket is waited for.
start_daemon() {
  if [ "$os" = Linux ]; then
    sudo systemctl start nova-nix-daemon.service || fail "the daemon did not start"
    return
  fi
  sudo launchctl bootstrap system "$unit" || fail "the daemon did not start"
  local waited=0
  while [ ! -S "$socket" ]; do
    [ "$waited" -lt "$start_seconds" ] || fail "the daemon opened no socket"
    sleep 1
    waited=$((waited + 1))
  done
}

second_user_add() {
  if [ "$os" = Linux ]; then
    sudo useradd --create-home "$second"
    second_home=/home/$second
  else
    # Not below the temporary folder, which is the runner's alone.
    second_home=/Users/Shared/$second
    mkdir "$second_home"
    local pair
    for pair in UniqueID:699 PrimaryGroupID:20 UserShell:/bin/bash "NFSHomeDirectory:$second_home"; do
      sudo dscl . -create "/Users/$second" "${pair%%:*}" "${pair#*:}"
    done
    sudo chown "$second" "$second_home"
  fi
}

second_user_remove() {
  if [ "$os" = Linux ]; then
    sudo userdel "$second"
  else
    sudo dscl . -delete "/Users/$second"
    sudo rm -rf "/Users/Shared/$second"
  fi
}

# Nothing of the store of one user's is left.  macOS removes the empty folder of
# a volume at its next restart.
store_gone() {
  if [ "$os" = Linux ]; then
    [ ! -e /nix ] || fail "/nix is still there"
  else
    no_volume || fail "the volume is still there"
  fi
}

# macOS keeps the empty folder of a volume that was removed until it restarts.
if [ "$os" = Linux ]; then
  [ ! -e /nix ] || fail "this machine has a /nix, which the check would remove"
else
  no_volume || fail "this machine has a volume of nova-nix's, which the check would remove"
fi
[ ! -e "$unit" ] || fail "this machine has $unit, which the check would remove"
! group_there || fail "this machine has a group nixbld, which the check would remove"

# By its real path: a Mac's temporary folder is behind a link.
work=$(cd "$(mktemp -d)" && pwd -P)
second=nova-nix-checked
# What runs under sudo with this HOME may leave files of root's there.
cleanup() {
  sudo rm -rf "$work" "$rooted"
  ! id "$second" >/dev/null 2>&1 || second_user_remove
}
trap cleanup EXIT
# The script has root read the release.
chmod 0755 "$work"

mkdir -p "$work/from/$stem" "$work/home"
cp -R "$release/." "$work/from/$stem"
# What a release archive holds besides the staged tree (publish.yml).  The
# notices stand in for the generated ones.
while read -r document; do cp "$document" "$work/from/$stem/"; done <.github/executables/documents.txt
echo notices >"$work/from/$stem/THIRD-PARTY-NOTICES.txt"
[ "$os" != Linux ] || .github/executables/linux-programs.sh "$work/from/$stem"
chmod +x "$work/from/$stem/bin/"*
tar -C "$work/from" -czf "$work/from/$stem.tar.gz" "$stem"
(cd "$work/from" && shasum -a 256 "$stem.tar.gz" >SHA256SUMS)
curl -fsSL --retry 3 --retry-all-errors -o "$work/install.sh" "$installer_url"

export HOME="$work/home"
unset XDG_CACHE_HOME XDG_CONFIG_HOME XDG_STATE_HOME NIX_CACHE_HOME NIX_STATE_HOME ZDOTDIR
export NIX_CONFIG='substituters ='
release_program=$work/from/$stem/bin/nova-nix
owner=$(id -u)

build() {
  "$1" build --expr "$expression" --no-out-link | tail -n 1
}

snapshot() {
  listing /nix "$unit"
  build_users
  ! group_there || echo "the group nixbld"
}

# Nothing in the trees named is another user's or another group's.
all_ours() {
  local other
  other=$(first_node "$@" -- ! -user "$owner" -o ! -group "$(id -g)")
  [ -z "$other" ] || fail "$other was not given back"
}

# What is true once the daemon is gone and its program is still there.
daemon_gone() {
  [ ! -e "$unit" ] || fail "$unit is still there"
  ! daemon_runs || fail "the daemon still runs"
  [ -z "$(build_users)" ] || fail "a build user is still there"
  ! group_there || fail "the group nixbld is still there"
  all_ours /nix/store
  local open
  open=$(first_node /nix/store -- ! -type l -perm "$open_bits")
  [ -z "$open" ] || fail "$open can be changed by others, or sets an id"
  [[ $(mode_owner_group /nix/store) == "755 "* ]] || fail "/nix/store does not have mode 755"
  [ "$(owner_of /nix)" = 0 ] || fail "/nix was given away while every user's PATH leads into it"
  grep -qx state=removing "$record" || fail "$record does not say the install is being removed"
  [ -x "$daemon_program" ] || fail "the daemon's program is gone"
  [ ! -e /nix/var/nix ] || fail "/nix/var/nix is still there"
}

# The command's own install, over a store of one user's.
"$release_program" self install --yes
built=$(build "$HOME/.nova-nix/bin/nova-nix")
made=$(cat "$built")
sudo mkdir -p "$rooted"
sudo cp -R "$release/." "$rooted"
sudo chown -R 0:0 "$rooted"
sudo chmod -R go-w "$rooted"
[ "$os" != Linux ] || sudo .github/executables/linux-programs.sh "$rooted"
sudo chmod +x "$rooted"/bin/*
rooted_program=$rooted/bin/nova-nix
# A single-user install's PATH leads into the store its user owns.
chmod u+w "$built"
if [ "$os" = Linux ]; then
  python3 -I -c 'import os, sys; os.setxattr(sys.argv[1], "user.checked", b"x")' "$built"
else
  /bin/chmod +a 'everyone allow write' "$built"
fi
chmod u-w "$built"

before=$(listing /nix)
if "$rooted_program" daemon install; then
  fail "an install without root was not refused"
fi
if sudo "$rooted_program" daemon install; then
  fail "an install under sudo with no --owner was not refused"
fi
if sudo "$release_program" daemon install --owner "$owner"; then
  fail "a program its user can change was not refused"
fi
# A configuration that reaches into a folder of the user's is refused, with
# the file there or not.
conf=/etc/nix/nix.conf
[ ! -e /etc/nix ] || fail "this machine has /etc/nix, which the check would change"
sudo mkdir /etc/nix
echo "!include $work/extra.conf" | sudo tee "$conf" >/dev/null
for state in missing there; do
  [ "$state" = missing ] || : >"$work/extra.conf"
  if said=$(sudo "$rooted_program" daemon install --owner "$owner" --dry-run 2>&1); then
    fail "a configuration in the user's folder, $state, was not refused: $said"
  fi
  [[ $said == *"$work"* ]] || fail "a configuration in the user's folder, $state, was refused with: $said"
done
sudo rm -r /etc/nix

sudo "$rooted_program" daemon install --owner "$owner" --dry-run
unchanged "$before" "$(listing /nix)" "a refused or a dry run changed something"
[ -z "$(build_users)" ] && [ ! -e "$unit" ] || fail "a refused or a dry run made something"

sudo "$rooted_program" daemon install --owner "$owner"
grep -qx state=installed "$record" || fail "$record does not say the install is made"
[ "$(mode_owner_group /nix/store)" = "1775 root nixbld" ] || fail "/nix/store is not the build users' to add to"
[ -z "$(first_node /nix -- ! -user root)" ] || fail "something in /nix is not root's"
if [ "$os" = Linux ]; then
  python3 -I -c 'import os, sys; sys.exit(1 if os.listxattr(sys.argv[1]) else 0)' "$built" || fail "an extended attribute stayed"
else
  [[ $(/bin/ls -lde "$built") != *"everyone allow"* ]] || fail "an access control list stayed"
fi
open=$(first_node /nix -- ! -type l ! -path /nix ! -path /nix/store -perm "$open_bits")
[ -z "$open" ] || fail "$open can be changed by others, or sets an id"
! daemon_runs || fail "the install started the daemon"
daemon_enabled || fail "the daemon is not enabled"
check_unit
start_daemon

[ "$(build "$rooted_program")" = "$built" ] || fail "what was built before was not found"
[ "$(cat "$built")" = "$made" ] || fail "the path was built again"
second_user_add
# shellcheck disable=SC2016 # $out is the builder's to expand.
other=$(sudo -u "$second" env -i HOME="$second_home" NIX_CONFIG='substituters =' "$rooted_program" build \
  --expr 'derivation { name = "second"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo second > $out" ]; }' \
  --no-out-link | tail -n 1)
[ "$(cat "$other")" = second ] || fail "a second account did not build through the daemon"
[ "$(owner_of "$other")" = 0 ] || fail "the daemon's output is not root's"

# Root's configuration may be a link into the store.
# shellcheck disable=SC2016 # $out is the builder's to expand.
stored=$("$rooted_program" build --expr 'derivation { name = "nix.conf"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo > $out" ]; }' \
  --no-out-link | tail -n 1)
sudo mkdir /etc/nix
sudo ln -s "$stored" "$conf"

before=$(snapshot)
said=$(sudo "$rooted_program" daemon install --owner "$owner" 2>&1) || fail "a second install failed: $said"
[[ $said == *"nothing was changed"* ]] || fail "a second install said: $said"
unchanged "$before" "$(snapshot)" "a second install changed something"
sudo rm -r /etc/nix

# With the volume unmounted, an uninstall removes what is not on it and says
# that the store stays, and the run after a mount finishes.
if [ "$os" != Linux ]; then
  volume=$(diskutil info -plist /nix | plutil -extract VolumeUUID raw -)
  # bootout may answer a failure while the job goes.
  sudo launchctl bootout "system/$label" || true
  waited=0
  while daemon_runs; do
    [ "$waited" -lt "$start_seconds" ] || fail "the daemon did not stop"
    sleep 1
    waited=$((waited + 1))
  done
  sudo diskutil unmount force /nix
  said=$(sudo "$rooted_program" daemon uninstall --owner "$owner" 2>&1) || fail "an uninstall with the volume unmounted failed: $said"
  [[ $said == *"until the volume is mounted"* ]] || fail "an uninstall with the volume unmounted said: $said"
  [ ! -e "$unit" ] && [ -z "$(build_users)" ] || fail "an uninstall with the volume unmounted left the daemon"
  ! group_there || fail "an uninstall with the volume unmounted left the group nixbld"
  sudo diskutil mount -mountPoint /nix "$volume"
  [ "$(owner_of /nix/store)" = 0 ] || fail "the store on the volume is not root's"
fi
sudo "$rooted_program" daemon uninstall --owner "$owner"
[ ! -e "$unit" ] && [ -z "$(build_users)" ] || fail "the daemon was not removed"
[ ! -e /nix/var/nix ] && [ ! -e "$record" ] || fail "the daemon's folders or record stayed"
all_ours /nix
second_user_remove
"$HOME/.nova-nix/bin/nova-nix" self uninstall --remove-store --yes
store_gone

# Installs of the installer's script, removed by the command.
sh "$work/install.sh" --daemon --from "$work/from"
# Over one of them the command's install makes no account and takes nothing.
# It writes the service's files where they differ, and on macOS also records
# the volume and sets its boot job as the command keeps them.
said=$(sudo "$daemon_program" daemon install --dry-run --owner 0 2>&1) || fail "a dry run over the script's install failed: $said"
[[ $said != *"make the group"* && $said != *"give /nix"* && $said == *"$unit"* ]] || fail "over the script's install it would do: $said"
sudo "$daemon_program" daemon install --owner 0
check_unit
built=$(build "$daemon_program")
made=$(cat "$built")

before=$(snapshot)
if "$release_program" daemon uninstall; then
  fail "a run without root was not refused"
fi
if sudo "$release_program" daemon uninstall; then
  fail "a run under sudo with no --owner was not refused"
fi
sudo "$release_program" daemon uninstall --owner "$owner" --dry-run
unchanged "$before" "$(snapshot)" "a refused or a dry run changed something"

sudo "$daemon_program" daemon uninstall --owner "$owner"
daemon_gone

# The program and the PATH lines go, after which the command gives /nix.
for file in "${startup[@]}"; do
  [ ! -f "$file" ] || sudo sed -i.checked '/# added by the nova-nix installer$/d' "$file"
done
sudo rm -rf /nix/var/nova-nix "${own_startup[@]}"
# macOS's login shells take the daemon's folder from paths.d too, so /nix
# stays root's while that file is there.
if [ "$os" != Linux ]; then
  [ -f /etc/paths.d/nova-nix ] || fail "the script wrote no /etc/paths.d/nova-nix"
  sudo "$release_program" daemon uninstall --owner "$owner"
  [ "$(owner_of /nix)" = 0 ] || fail "/nix was given away while /etc/paths.d/nova-nix leads into it"
  sudo rm /etc/paths.d/nova-nix
fi
sudo "$release_program" daemon uninstall --owner "$owner"
[ ! -e "$record" ] || fail "$record is still there"
[ ! -e /nix/var ] || fail "/nix/var is still there"
all_ours /nix
said=$(sudo "$release_program" daemon uninstall --owner "$owner" 2>&1) || fail "a last uninstall failed: $said"
[[ $said == *"not installed"* ]] || fail "a last uninstall said: $said"

# An install for one user takes the store, and finds what was built.
"$release_program" self install --yes
[ "$(build "$HOME/.nova-nix/bin/nova-nix")" = "$built" ] || fail "the build has another path"
[ "$(cat "$built")" = "$made" ] || fail "the path was built again"
"$HOME/.nova-nix/bin/nova-nix" self uninstall --remove-store --yes
store_gone

# The script finishes what the command leaves.
sh "$work/install.sh" --daemon --from "$work/from"
build "$daemon_program" >/dev/null
sudo "$daemon_program" daemon uninstall --owner "$owner"
daemon_gone
sh "$work/install.sh" --uninstall --daemon
[ ! -e "$record" ] || fail "$record is still there"
[ ! -e /nix/var/nova-nix ] || fail "the daemon's program is still there"
all_ours /nix
# The script keeps the store it hands back, and on macOS its volume, which go
# with the machine.
if [ "$os" = Linux ]; then
  chmod -R u+w /nix/store
  rm -rf /nix/store
  sudo rmdir /nix
fi
