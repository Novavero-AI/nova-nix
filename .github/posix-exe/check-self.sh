#!/usr/bin/env bash
# Check nova-nix self uninstall against a real install for one user on Linux,
# made by the installer's script from a release tree.  It makes and removes
# /nix, with sudo, so it runs on a machine that is thrown away and that has
# none.
#
# Usage: .github/posix-exe/check-self.sh RELEASE
#   RELEASE   the tree a release archive holds, as stage.sh lays it out
set -euo pipefail

if [ "$#" -ne 1 ]; then
  echo "usage: $0 RELEASE" >&2
  exit 2
fi
release=$(cd "$1" && pwd)
installer_url=https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1.9.2/install.sh
stem=nova-nix-linux-x64
# The startup files that are there before the install.
startup=(.profile .bashrc zsh/.zshenv)
# The unit file of an install for every user.
unit=/etc/systemd/system/nova-nix-daemon.service

fail() {
  echo "::error::$*"
  exit 1
}

[ ! -e /nix ] || fail "this machine has a /nix, which the check would remove"
[ ! -e "$unit" ] || fail "this machine has $unit, which the check would remove"

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

mkdir -p "$work/from/$stem" "$work/home/zsh"
cp -R "$release/." "$work/from/$stem"
chmod +x "$work/from/$stem/bin/"*
tar -C "$work/from" -czf "$work/from/$stem.tar.gz" "$stem"
(cd "$work/from" && sha256sum "$stem.tar.gz" >SHA256SUMS)
curl -fsSL --retry 3 -o "$work/install.sh" "$installer_url"
# The installer writes the files of zsh and fish where it finds them.
mkdir "$work/shells"
for shell in zsh fish; do
  printf '#!/bin/sh\n' >"$work/shells/$shell"
  chmod +x "$work/shells/$shell"
done
export PATH="$work/shells:$PATH"

export HOME="$work/home" ZDOTDIR="$work/home/zsh"
unset XDG_CACHE_HOME XDG_CONFIG_HOME XDG_STATE_HOME NIX_CACHE_HOME NIX_STATE_HOME
export NIX_CONFIG=$'substituters =\nsandbox = false'
for file in "${startup[@]}"; do
  echo "# $file as it was" >"$HOME/$file"
  cp "$HOME/$file" "$work/$(basename "$file").before"
done
nova_nix=$HOME/.nova-nix/bin/nova-nix
fish_file=$HOME/.config/fish/conf.d/nova-nix.fish

# Install, and put a package in the store and in the default profile.
install_and_build() {
  sh "$work/install.sh" --from "$work/from"
  # shellcheck disable=SC2016 # $out is the builder's to expand.
  "$nova_nix" profile add --expr 'derivation { name = "checked"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "/bin/mkdir -p $out/bin && echo ok > $out/bin/checked" ]; }'
  [ -e "$HOME/.nix-profile/bin/checked" ] || fail "the profile holds no package"
  local file
  for file in "${startup[@]/#/$HOME/}" "$HOME/.zshenv" "$fish_file"; do
    [ "$(grep -c '# added by the nova-nix installer$' "$file")" = 2 ] || fail "the installer did not add its lines to $file"
  done
}

# The files that were there are the same bytes, and the two the installer made
# are empty or gone.
startup_as_before() {
  local file
  for file in "${startup[@]}"; do
    cmp "$HOME/$file" "$work/$(basename "$file").before" || fail "$file is not as it was before the install"
  done
  [ ! -s "$HOME/.zshenv" ] || fail "$HOME/.zshenv still holds lines"
  [ ! -e "$fish_file" ] || fail "$fish_file is still there"
}

snapshot() {
  find /nix "$HOME" -printf '%p %y %m %s %l\n' | sort
}

install_and_build
before=$(snapshot)
"$nova_nix" self uninstall --remove-store --dry-run
[ "$before" = "$(snapshot)" ] || fail "a dry run changed something"

# The unit file alone says there is an install for every user, whose store this
# is.
sudo mkdir -p "$(dirname "$unit")"
sudo touch "$unit"
if "$nova_nix" self uninstall --remove-store --yes; then
  sudo rm "$unit"
  fail "the store of an install for every user was not refused"
fi
sudo rm "$unit"
[ "$before" = "$(snapshot)" ] || fail "a refused uninstall changed something"

"$nova_nix" self uninstall --remove-store --yes
[ ! -e /nix ] || fail "/nix is still there"
[ ! -e "$HOME/.nova-nix" ] || fail "$HOME/.nova-nix is still there"
[ ! -L "$HOME/.nix-profile" ] || fail "$HOME/.nix-profile is still there"
startup_as_before

# Without --remove-store the store stays.
install_and_build
package=$(readlink -f "$HOME/.nix-profile/bin/checked")
"$nova_nix" self uninstall --yes
[ ! -e "$HOME/.nova-nix" ] || fail "$HOME/.nova-nix is still there"
[ -e "$package" ] || fail "the store is gone"
startup_as_before
chmod -R u+w /nix/store
rm -rf /nix/store
sudo rmdir /nix
