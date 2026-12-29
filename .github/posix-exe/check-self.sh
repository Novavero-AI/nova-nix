#!/usr/bin/env bash
# Check nova-nix self install and self uninstall for one user on Linux, from a
# release made of a release tree, over nothing and over an install of the
# installer's script.  It makes and removes /nix, with sudo, and installs zsh,
# fish and the sandbox's programs with apt, so it runs on a machine that is
# thrown away and that has no /nix.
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
# The line self install writes in a POSIX shell's startup file.
# shellcheck disable=SC2016 # The variables expand in the startup file.
line='if [ -e "$HOME/.nova-nix/etc/profile.d/nova-nix.sh" ]; then . "$HOME/.nova-nix/etc/profile.d/nova-nix.sh"; fi # added by the nova-nix installer'
mark='# added by the nova-nix installer'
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
# What a release archive holds besides the staged tree (publish.yml).  The
# notices stand in for the generated ones.
while read -r document; do cp "$document" "$work/from/$stem/"; done <.github/executables/documents.txt
echo notices >"$work/from/$stem/THIRD-PARTY-NOTICES.txt"
.github/executables/linux-programs.sh "$work/from/$stem"
# Real shells, to read the startup files and the release's scripts.
sudo apt-get install -y -qq --no-install-recommends zsh fish
chmod +x "$work/from/$stem/bin/"*
tar -C "$work/from" -czf "$work/from/$stem.tar.gz" "$stem"
(cd "$work/from" && sha256sum "$stem.tar.gz" >SHA256SUMS)
curl -fsSL --retry 3 -o "$work/install.sh" "$installer_url"

export HOME="$work/home" ZDOTDIR="$work/home/zsh"
unset XDG_CACHE_HOME XDG_CONFIG_HOME XDG_STATE_HOME NIX_CACHE_HOME NIX_STATE_HOME
export NIX_CONFIG=$'substituters =\nsandbox = false'
for file in "${startup[@]}"; do
  echo "# $file as it was" >"$HOME/$file"
  cp "$HOME/$file" "$work/$(basename "$file").before"
done
nova_nix=$HOME/.nova-nix/bin/nova-nix
release_program=$work/from/$stem/bin/nova-nix
fish_file=$HOME/.config/fish/conf.d/nova-nix.fish

# Put a package in the store and in the default profile.
build() {
  # shellcheck disable=SC2016 # $out is the builder's to expand.
  "$nova_nix" profile add --expr 'derivation { name = "checked"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "/bin/mkdir -p $out/bin && echo ok > $out/bin/checked && /bin/chmod +x $out/bin/checked" ]; }'
  [ -x "$HOME/.nix-profile/bin/checked" ] || fail "the profile holds no package"
}

# Install with the installer's script, and build.
install_and_build() {
  sh "$work/install.sh" --from "$work/from"
  build
  local file
  for file in "${startup[@]/#/$HOME/}" "$HOME/.zshenv" "$fish_file"; do
    [ "$(grep -c '# added by the nova-nix installer$' "$file")" = 2 ] || fail "the installer did not add its lines to $file"
  done
}

# Every startup file holds the line of self install, once, and none of the
# script's.
our_line_only() {
  local file
  for file in "${startup[@]/#/$HOME/}" "$HOME/.zshenv" "$HOME/.zprofile" "$ZDOTDIR/.zprofile"; do
    grep -qxF -e "$line" "$file" || fail "$file lacks the line of self install"
    [ "$(grep -c "$mark\$" "$file")" = 1 ] || fail "$file holds another of the installer's lines"
  done
  [ "$(grep -c "$mark\$" "$fish_file")" = 1 ] || fail "$fish_file does not hold one line"
}

# /nix is the user's.
nix_is_ours() {
  [ "$(stat -c '%u %a' /nix)" = "$(id -u) 755" ] || fail "/nix is not this user's with mode 755"
}

# The files that were there are the same bytes, and those an install made are
# empty or gone.
startup_as_before() {
  local file
  for file in "${startup[@]}"; do
    cmp "$HOME/$file" "$work/$(basename "$file").before" || fail "$file is not as it was before the install"
  done
  for file in "$HOME/.zshenv" "$HOME/.zprofile" "$ZDOTDIR/.zprofile"; do
    [ ! -s "$file" ] || fail "$file still holds lines"
  done
  [ ! -e "$fish_file" ] || fail "$fish_file is still there"
}

snapshot() {
  find /nix "$HOME" -printf '%p %y %m %s %l\n' | sort
}

# Over nothing, from the unpacked release.
"$release_program" self install --yes
nix_is_ours
our_line_only
before=$(snapshot)
again=$("$nova_nix" self install --yes)
[[ $again == *"nothing was changed"* ]] || fail "a second install said: $again"
[ "$before" = "$(snapshot)" ] || fail "a second install changed something"
build

# A login shell of each kind finds nova-nix and the profile's programs.
for shell in sh bash zsh fish; do
  found=$(env -i HOME="$HOME" ZDOTDIR="$ZDOTDIR" PATH=/usr/bin:/bin "$shell" -lc 'command -v nova-nix; command -v checked' || true)
  [ "$found" = "$nova_nix"$'\n'"$HOME/.nix-profile/bin/checked" ] || fail "a login shell of $shell found: $found"
done

"$nova_nix" self uninstall --remove-store --yes
[ ! -e /nix ] || fail "/nix is still there"
startup_as_before

# A /nix of root's that others can write is refused.
sudo mkdir -m 0777 /nix
before=$(snapshot)
if "$release_program" self install --yes; then
  fail "a /nix that others can write was not refused"
fi
[ "$before" = "$(snapshot)" ] || fail "a refused install changed something"
sudo rmdir /nix

# Over a /nix that root made and left empty.
sudo mkdir -m 0755 /nix
"$release_program" self install --yes
nix_is_ours
"$nova_nix" self uninstall --remove-store --yes
[ ! -e /nix ] || fail "/nix is still there"
startup_as_before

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

# Over an install of the script's, whose lines go and whose store stays.
install_and_build
before=$(find /nix -printf '%p %y %m %s %l\n' | sort)
"$release_program" self install --yes
our_line_only
[ "$before" = "$(find /nix -printf '%p %y %m %s %l\n' | sort)" ] || fail "an install over the script's changed the store"
"$nova_nix" self uninstall --remove-store --yes
startup_as_before

# The store alone.
"$release_program" self install --store-only --yes
nix_is_ours
[ ! -e "$HOME/.nova-nix" ] || fail "--store-only installed the program"
again=$("$release_program" self install --store-only --yes)
[[ $again == *"nothing was changed"* ]] || fail "a second --store-only said: $again"
sudo rmdir /nix
