#!/usr/bin/env bash
# Check nova-nix daemon uninstall on Linux, from a release made of a release
# tree, over installs for every user of the installer's script.  It makes and
# removes /nix, the build users and the daemon's service, with sudo, so it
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
  exit 1
}

[ ! -e /nix ] || fail "this machine has a /nix, which the check would remove"
[ ! -e "$unit" ] || fail "this machine has $unit, which the check would remove"
! getent group nixbld >/dev/null || fail "this machine has a group nixbld, which the check would remove"

work=$(mktemp -d)
# What runs under sudo with this HOME may leave files of root's there.
trap 'sudo rm -rf "$work"' EXIT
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

sh "$work/install.sh" --daemon --from "$work/from"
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
said=$(sudo "$release_program" daemon uninstall --owner "$owner")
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
