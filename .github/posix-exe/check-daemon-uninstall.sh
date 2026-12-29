#!/usr/bin/env bash
# Check nova-nix daemon install and daemon uninstall on Linux, from a release
# made of a release tree, over a store of one user's and over installs for every
# user of the installer's script.  It makes and removes /nix, the build users
# and the daemon's service, and a user of its own, with sudo, so it
# runs on a machine that is thrown away, that has systemd and that has no
# /nix.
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
stem=nova-nix-linux-x64
unit=/etc/systemd/system/nova-nix-daemon.service
record=/nix/.nova-nix-daemon
daemon_program=/nix/var/nova-nix/bin/nova-nix
# The startup files of the system that the script adds its lines to.
startup=(/etc/bash.bashrc /etc/bashrc /etc/zsh/zshrc /etc/zshrc)
own_startup=(/etc/profile.d/nova-nix.sh /etc/fish/conf.d/nova-nix.fish /usr/local/etc/fish/conf.d/nova-nix.fish)
# The output holds a number made as it is built, so a second build is told
# from the first.
# shellcheck disable=SC2016 # $out and $id are the builder's to expand.
expression='derivation { name = "checked"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "read -r id < /proc/sys/kernel/random/uuid && echo $id > $out" ]; }'

fail() {
  echo "::error::$*"
  sudo journalctl --no-pager --unit nova-nix-daemon.service || true
  exit 1
}

[ ! -e /nix ] || fail "this machine has a /nix, which the check would remove"
[ ! -e "$unit" ] || fail "this machine has $unit, which the check would remove"
! getent group nixbld >/dev/null || fail "this machine has a group nixbld, which the check would remove"

work=$(mktemp -d)
# Where the program of the command's own install is: outside /nix, in folders
# only root can change.
rooted=/usr/local/lib/nova-nix-checked
second=nova-nix-checked
# What runs under sudo with this HOME may leave files of root's there.
cleanup() {
  sudo rm -rf "$work" "$rooted"
  ! getent passwd "$second" >/dev/null || sudo userdel "$second"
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
.github/executables/linux-programs.sh "$work/from/$stem"
chmod +x "$work/from/$stem/bin/"*
tar -C "$work/from" -czf "$work/from/$stem.tar.gz" "$stem"
(cd "$work/from" && sha256sum "$stem.tar.gz" >SHA256SUMS)
curl -fsSL --retry 3 -o "$work/install.sh" "$installer_url"

export HOME="$work/home"
unset XDG_CACHE_HOME XDG_CONFIG_HOME XDG_STATE_HOME NIX_CACHE_HOME NIX_STATE_HOME ZDOTDIR
export NIX_CONFIG='substituters ='
release_program=$work/from/$stem/bin/nova-nix
owner=$(id -u)

build() {
  "$1" build --expr "$expression" --no-out-link | tail -n 1
}

build_users() {
  getent passwd | grep '^nixbld' || true
}

snapshot() {
  sudo find /nix "$unit" -printf '%p %y %m %U %G %s %l\n' | sort
  build_users
  getent group nixbld || true
}

# Nothing in the trees named is another user's or another group's.
all_ours() {
  local other
  other=$(sudo find "$@" \( ! -user "$owner" -o ! -group "$(id -g)" \) -print -quit)
  [ -z "$other" ] || fail "$other was not given back"
}

# What is true once the daemon is gone and its program is still there.
daemon_gone() {
  [ ! -e "$unit" ] || fail "$unit is still there"
  ! systemctl is-active --quiet nova-nix-daemon.service || fail "the daemon still runs"
  [ -z "$(build_users)" ] || fail "a build user is still there"
  ! getent group nixbld >/dev/null || fail "the group nixbld is still there"
  all_ours /nix/store
  local open
  open=$(sudo find /nix/store ! -type l -perm /6022 -print -quit)
  [ -z "$open" ] || fail "$open can be changed by others, or sets an id"
  [ "$(stat -c '%a' /nix/store)" = 755 ] || fail "/nix/store does not have mode 755"
  [ "$(stat -c '%u' /nix)" = 0 ] || fail "/nix was given away while every user's PATH leads into it"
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
sudo chown -R root:root "$rooted"
sudo chmod -R go-w "$rooted"
sudo .github/executables/linux-programs.sh "$rooted"
sudo chmod +x "$rooted"/bin/*
rooted_program=$rooted/bin/nova-nix
# A single-user install's PATH leads into the store its user owns.
chmod u+w "$built"
python3 -I -c 'import os, sys; os.setxattr(sys.argv[1], "user.checked", b"x")' "$built"
chmod u-w "$built"

before=$(sudo find /nix -printf '%p %y %m %U %G %s %l\n' | sort)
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
[ "$before" = "$(sudo find /nix -printf '%p %y %m %U %G %s %l\n' | sort)" ] || fail "a refused or a dry run changed something"
[ -z "$(build_users)" ] && [ ! -e "$unit" ] || fail "a refused or a dry run made something"

sudo "$rooted_program" daemon install --owner "$owner"
grep -qx state=installed "$record" || fail "$record does not say the install is made"
[ "$(stat -c '%a %U %G' /nix/store)" = "1775 root nixbld" ] || fail "/nix/store is not the build users' to add to"
[ -z "$(sudo find /nix -path /nix/store -prune -o ! -user root -print -quit)" ] || fail "something in /nix is not root's"
[ -z "$(sudo find /nix/store -mindepth 1 ! -user root -print -quit)" ] || fail "something in the store is not root's"
python3 -I -c 'import os, sys; sys.exit(1 if os.listxattr(sys.argv[1]) else 0)' "$built" || fail "an extended attribute stayed"
open=$(sudo find /nix -mindepth 1 ! -type l ! -path /nix/store -perm /6022 -print -quit)
[ -z "$open" ] || fail "$open can be changed by others, or sets an id"
! systemctl is-active --quiet nova-nix-daemon.service || fail "the install started the daemon"
[ "$(systemctl is-enabled nova-nix-daemon.service)" = enabled ] || fail "the daemon is not enabled"
systemd-analyze verify "$unit"
sudo systemctl start nova-nix-daemon.service || fail "the daemon did not start"

[ "$(build "$rooted_program")" = "$built" ] || fail "what was built before was not found"
[ "$(cat "$built")" = "$made" ] || fail "the path was built again"
sudo useradd --create-home "$second"
# shellcheck disable=SC2016 # $out is the builder's to expand.
other=$(sudo -u "$second" env -i HOME="/home/$second" NIX_CONFIG='substituters =' "$rooted_program" build \
  --expr 'derivation { name = "second"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo second > $out" ]; }' \
  --no-out-link | tail -n 1)
[ "$(cat "$other")" = second ] || fail "a second account did not build through the daemon"
[ "$(stat -c '%u' "$other")" = 0 ] || fail "the daemon's output is not root's"

# Root's configuration may be a link into the store.
# shellcheck disable=SC2016 # $out is the builder's to expand.
stored=$("$rooted_program" build --expr 'derivation { name = "nix.conf"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo > $out" ]; }' \
  --no-out-link | tail -n 1)
sudo mkdir /etc/nix
sudo ln -s "$stored" "$conf"

before=$(snapshot)
said=$(sudo "$rooted_program" daemon install --owner "$owner" 2>&1) || fail "a second install failed: $said"
[[ $said == *"nothing was changed"* ]] || fail "a second install said: $said"
[ "$before" = "$(snapshot)" ] || fail "a second install changed something"
sudo rm -r /etc/nix

sudo "$rooted_program" daemon uninstall --owner "$owner"
[ ! -e "$unit" ] && [ -z "$(build_users)" ] || fail "the daemon was not removed"
[ ! -e /nix/var/nix ] && [ ! -e "$record" ] || fail "the daemon's folders or record stayed"
all_ours /nix
sudo userdel "$second"
"$HOME/.nova-nix/bin/nova-nix" self uninstall --remove-store --yes
[ ! -e /nix ] || fail "/nix is still there"

# Installs of the installer's script, removed by the command.
sh "$work/install.sh" --daemon --from "$work/from"
# Over one of them the command's install has the unit alone to write.
said=$(sudo "$daemon_program" daemon install --dry-run --owner 0 2>&1) || fail "a dry run over the script's install failed: $said"
[[ $said != *"make the group"* && $said != *"give /nix"* && $said == *"$unit"* ]] || fail "over the script's install it would do: $said"
sudo "$daemon_program" daemon install --owner 0
systemd-analyze verify "$unit"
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
[ "$before" = "$(snapshot)" ] || fail "a refused or a dry run changed something"

sudo "$daemon_program" daemon uninstall --owner "$owner"
daemon_gone

# The program and the PATH lines go, after which the command gives /nix.
for file in "${startup[@]}"; do
  [ ! -f "$file" ] || sudo sed -i '/# added by the nova-nix installer$/d' "$file"
done
sudo rm -rf /nix/var/nova-nix "${own_startup[@]}"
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
[ ! -e /nix ] || fail "/nix is still there"

# The script finishes what the command leaves.
sh "$work/install.sh" --daemon --from "$work/from"
build "$daemon_program" >/dev/null
sudo "$daemon_program" daemon uninstall --owner "$owner"
daemon_gone
sh "$work/install.sh" --uninstall --daemon
[ ! -e "$record" ] || fail "$record is still there"
[ ! -e /nix/var/nova-nix ] || fail "the daemon's program is still there"
all_ours /nix
chmod -R u+w /nix/store
rm -rf /nix/store
sudo rmdir /nix
