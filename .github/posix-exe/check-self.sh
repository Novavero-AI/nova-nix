#!/usr/bin/env bash
# Check nova-nix self install and self uninstall for one user on Linux and
# macOS, from a release made of a release tree, over nothing and over an install
# of the installer's script, and self install and self uninstall --daemon, over
# nothing, over an install for every user of that script and over a store of one
# user's.  With sudo it makes and removes /nix, which on
# macOS is an APFS volume, the build users and the daemon's service, and on
# Linux it installs zsh, fish and the sandbox's programs with apt, so it runs on
# a machine that is thrown away, that has systemd or launchd and that has no
# /nix.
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
os=$(uname -s)
# The startup files that are there before the install.
startup=(.profile .bashrc zsh/.zshenv)
# The line self install writes in a POSIX shell's startup file.
# shellcheck disable=SC2016 # The variables expand in the startup file.
line='if [ -e "$HOME/.nova-nix/etc/profile.d/nova-nix.sh" ]; then . "$HOME/.nova-nix/etc/profile.d/nova-nix.sh"; fi # added by the nova-nix installer'
mark='# added by the nova-nix installer'
# The boot job of macOS and the folder of its script.
label=ai.novavero.nova-nix.store
# How many seconds the boot job has to mount the volume in.
job_seconds=60
plist=/Library/LaunchDaemons/$label.plist
support='/Library/Application Support/nova-nix'
# The stem of the release's archive, the file that alone says there is an
# install for every user, the shells whose login is checked, and the startup
# files that are to hold the line of self install.
if [ "$os" = Linux ]; then
  stem=nova-nix-linux-x64
  every_user=/etc/systemd/system/nova-nix-daemon.service
  shells=(sh bash zsh fish)
  line_files=(.profile .bashrc zsh/.zshenv .zshenv .zprofile zsh/.zprofile)
else
  stem=nova-nix-macos-arm64
  every_user=/Library/LaunchDaemons/ai.novavero.nova-nix.daemon.plist
  shells=(sh bash zsh)
  # /etc/zprofile would put what .zshenv adds to PATH last.
  line_files=(.profile .bashrc .zprofile zsh/.zprofile)
fi

fail() {
  echo "::error::$*"
  exit 1
}

[ ! -e /nix ] || fail "this machine has a /nix, which the check would remove"
[ ! -e "$every_user" ] || fail "this machine has $every_user, which the check would remove"

# By its real path: a Mac's temporary folder is behind a link.
work=$(cd "$(mktemp -d)" && pwd -P)
trap 'rm -rf "$work"' EXIT

mkdir -p "$work/from/$stem" "$work/home/zsh"
cp -R "$release/." "$work/from/$stem"
# What a release archive holds besides the staged tree (publish.yml).  The
# notices stand in for the generated ones.
while read -r document; do cp "$document" "$work/from/$stem/"; done <.github/executables/documents.txt
echo notices >"$work/from/$stem/THIRD-PARTY-NOTICES.txt"
if [ "$os" = Linux ]; then
  .github/executables/linux-programs.sh "$work/from/$stem"
  # Real shells, to read the startup files and the release's scripts.
  sudo apt-get install -y -qq --no-install-recommends zsh fish
fi
chmod +x "$work/from/$stem/bin/"*
tar -C "$work/from" -czf "$work/from/$stem.tar.gz" "$stem"
(cd "$work/from" && shasum -a 256 "$stem.tar.gz" >SHA256SUMS)
curl -fsSL --retry 3 --retry-all-errors -o "$work/install.sh" "$installer_url"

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

# An upgrade of an install to the release it is runs the installed program's
# self install, for the same users, which has nothing to do.
upgraded_to_itself() {
  local version said
  version=$("$1" --version | awk '{print $2}')
  said=$("$1" self upgrade "$version")
  [[ $said == *"nothing was changed"* ]] || fail "$1 self upgrade $version said: $said"
}

# A nova-nix that runs while a release takes its place ends as it would have,
# and a build user can run the shell that a Linux release brings.
runs_across_an_install() {
  local running said
  mkfifo "$work/expression"
  # It reads the FIFO through cat: macOS wakes no kqueue wait, which GHC reads
  # its input with, when a FIFO's last writer closes it.
  cat "$work/expression" | "$nova_nix" eval - >"$work/value" &
  running=$!
  exec 3>"$work/expression"
  said=$("$release_program" self install --yes)
  [[ $said == *"put nova-nix"* ]] || fail "an install of the release did not put it there: $said"
  echo '20 + 1' >&3
  exec 3>&-
  wait "$running"
  [ "$(cat "$work/value")" = 21 ] || fail "the nova-nix that ran meanwhile printed $(cat "$work/value"), not 21"
  if [ "$os" = Linux ]; then
    [ "$(stat -c %a "$HOME/.nova-nix/libexec/nova-nix/sh")" = 755 ] || fail "the release's shell is not for every user to run"
  fi
}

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
  for file in "${startup[@]/#/$HOME/}" "$HOME/.zshenv"; do
    [ "$(grep -c "$mark\$" "$file")" = 2 ] || fail "the installer did not add its lines to $file"
  done
  if [ "$os" = Linux ]; then
    [ "$(grep -c "$mark\$" "$fish_file")" = 2 ] || fail "the installer did not add its lines to $fish_file"
  fi
}

# Every startup file that self install writes holds its line, once, and none of
# the script's.
our_line_only() {
  local file
  for file in "${line_files[@]/#/$HOME/}"; do
    grep -qxF -e "$line" "$file" || fail "$file lacks the line of self install"
    [ "$(grep -c "$mark\$" "$file")" = 1 ] || fail "$file holds another of the installer's lines"
  done
  if [ "$os" = Linux ]; then
    [ "$(grep -c "$mark\$" "$fish_file")" = 1 ] || fail "$fish_file does not hold one line"
  fi
}

# One field of what diskutil says of a volume of macOS.
volume_field() {
  diskutil info -plist "$1" | plutil -extract "$2" raw -o - -
}

# How many volumes have the store's label.
labelled_volumes() {
  diskutil apfs list | grep -c 'nova-nix Store' || true
}

# /nix is the user's, and on macOS a volume.
nix_is_the_users() {
  if [ "$os" = Linux ]; then
    [ "$(stat -c '%u %a' /nix)" = "$(id -u) 755" ] || fail "/nix is not this user's with mode 755"
  else
    [ "$(stat -f '%u %Lp' /nix)" = "$(id -u) 755" ] || fail "/nix is not this user's with mode 755"
    [ "$(volume_field /nix VolumeName)" = 'nova-nix Store' ] || fail "the store's volume is not mounted at /nix"
  fi
}

# The same, and on macOS mounted again at boot as self install has it.
nix_is_ours() {
  nix_is_the_users
  if [ "$os" = Darwin ]; then
    [ "$(grep -c ' /nix apfs rw,noatime,noauto,nobrowse,nosuid,owners$' /etc/fstab)" = 1 ] || fail "fstab does not name the volume"
    sudo launchctl print "system/$label" >/dev/null || fail "the boot job is not loaded"
    [ -x "$support/nova-nix-mount" ] || fail "the boot job has no script"
  fi
}

# Nothing of what mounts the store's volume is there.
no_records() {
  [ ! -e "$plist" ] || fail "$plist is still there"
  [ ! -e "$support" ] || fail "$support is still there"
  [ ! -e /etc/synthetic.d/nova-nix ] || fail "the synthetic file is still there"
  if grep -qx nix /etc/synthetic.conf 2>/dev/null; then
    fail "synthetic.conf still makes /nix"
  fi
  if grep -q ' /nix ' /etc/fstab 2>/dev/null; then
    fail "fstab still mounts /nix"
  fi
}

# Nothing is left of the store.  macOS keeps the empty /nix until a restart.
store_gone() {
  if [ "$os" = Linux ]; then
    [ ! -e /nix ] || fail "/nix is still there"
  else
    [ -d /nix ] || fail "/nix is gone before a restart"
    [ -z "$(ls -A /nix)" ] || fail "/nix is not empty"
    [ "$(labelled_volumes)" = 0 ] || fail "a volume of the store is still there"
    no_records
  fi
}

# Remove a store that no installed program is there to remove.
remove_store() {
  if [ "$os" = Linux ]; then
    if [ -e /nix/store ]; then
      chmod -R u+w /nix/store
      rm -rf /nix/store
    fi
    sudo rmdir /nix
  else
    "$release_program" self uninstall --remove-store --yes
  fi
  store_gone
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

# Every file below the folders given, but for what macOS keeps on a volume by
# itself.
files_below() {
  if [ "$os" = Linux ]; then
    find "$@" -printf '%p %y %m %s %l\n' | sort
  else
    find "$@" -mindepth 1 \( -name .Trashes -o -name .fseventsd -o -name .Spotlight-V100 -o -name .TemporaryItems \) -prune \
      -o -exec stat -f '%N %HT %p %z %Y' {} + | sort
  fi
}

snapshot() {
  files_below /nix "$HOME"
}

# A file of the installer's lines that an update of macOS removed, a volume that
# is in use where it has to move from, and a volume with the store's label that
# is not the user's.
check_volume() {
  "$release_program" self install --yes
  nix_is_ours
  sudo launchctl bootout "system/$label"
  sudo rm /etc/fstab /etc/synthetic.d/nova-nix "$plist"
  "$release_program" self install --yes
  nix_is_ours

  local uuid holder said
  uuid=$(volume_field /nix VolumeUUID)
  echo held >/nix/held
  sudo diskutil unmount /nix
  mkdir "$work/elsewhere"
  sudo diskutil mount -mountPoint "$work/elsewhere" "$uuid"
  tail -f "$work/elsewhere/held" >/dev/null &
  holder=$!
  if said=$("$release_program" self install --yes 2>&1); then
    fail "a volume in use was moved"
  fi
  [[ $said == *"tail (process $holder)"* ]] || fail "the holder of the volume is not named: $said"
  kill "$holder"
  wait "$holder" || true
  "$release_program" self install --yes
  nix_is_ours
  [ "$(cat /nix/held)" = held ] || fail "the volume lost its file"
  "$nova_nix" self uninstall --remove-store --yes
  store_gone

  local container device other before
  container=$(volume_field / APFSContainerReference)
  device=$(sudo diskutil apfs addVolume "$container" 'Case-sensitive APFS' 'nova-nix Store' -nomount |
    awk '/^Created new APFS Volume / { print $5 }')
  other=$(volume_field "$device" VolumeUUID)
  mkdir "$work/other"
  sudo diskutil mount -mountPoint "$work/other" "$other"
  echo theirs | sudo tee "$work/other/data" >/dev/null
  sudo diskutil unmount "$work/other"
  before=$(snapshot)
  if "$release_program" self install --yes; then
    fail "root's volume that holds a file was taken"
  fi
  if "$release_program" self uninstall --remove-store --yes; then
    fail "root's volume that holds a file was not refused to an uninstall"
  fi
  [ "$before" = "$(snapshot)" ] || fail "a refused run changed something"
  no_records
  [ "$(labelled_volumes)" = 1 ] || fail "the refused volume is not there alone"
  sudo diskutil mount -mountPoint "$work/other" "$other"
  [ "$(cat "$work/other/data")" = theirs ] || fail "the refused volume was changed"
  sudo diskutil unmount "$work/other"
  sudo diskutil apfs deleteVolume "$other"
}

# A volume that holds a store is encrypted in place, under a password that
# root alone reads, and the boot job unlocks and mounts it.  CI's Macs have
# FileVault off.
check_encryption() {
  local said password="$support/volume-password"
  "$release_program" self install --yes
  build
  said=$("$release_program" self install --encrypt --yes)
  [[ $said == *"encrypting the volume in the background"* ]] || fail "an encryption in place said: $said"
  nix_is_ours
  [ "$(volume_field /nix Encryption)" = true ] || fail "the volume is not encrypted"
  [ "$(stat -f '%u %Lp' "$password")" = "0 600" ] || fail "the password's file is not root's alone"
  if cat "$password" >/dev/null 2>&1; then
    fail "the user can read the password"
  fi

  sudo diskutil unmount /nix
  [ "$(labelled_volumes)" = 1 ] || fail "the volume is gone"
  sudo launchctl kickstart "system/$label"
  local waited=0
  until [ -x "$HOME/.nix-profile/bin/checked" ]; do
    [ "$waited" -lt "$job_seconds" ] || fail "the boot job did not mount the encrypted volume"
    waited=$((waited + 1))
    sleep 1
  done
  nix_is_ours
  [ "$(cat "$HOME/.nix-profile/bin/checked")" = ok ] || fail "the store's package is not there"

  local before
  before=$(snapshot)
  said=$("$nova_nix" self install --encrypt --yes)
  [[ $said == *"nothing was changed"* ]] || fail "a second encrypted install said: $said"
  [ "$before" = "$(snapshot)" ] || fail "a second encrypted install changed something"
  "$nova_nix" self uninstall --remove-store --yes
  store_gone
}

# The startup files of the system that the script writes to on an install for
# every user, and the program it installs.
system_startup=(/etc/bash.bashrc /etc/bashrc /etc/zsh/zshrc /etc/zshrc /etc/profile.d/nova-nix.sh
  /etc/paths.d/nova-nix /etc/fish/conf.d/nova-nix.fish /usr/local/etc/fish/conf.d/nova-nix.fish
  /opt/homebrew/etc/fish/conf.d/nova-nix.fish /opt/local/etc/fish/conf.d/nova-nix.fish)
daemon_program=/nix/var/nova-nix/bin/nova-nix

# Each startup file, of the system and of the user, with the sum of its bytes,
# or as not there.
all_startup() {
  local file
  for file in "${system_startup[@]}" "${startup[@]/#/$HOME/}" "$HOME/.zshenv" "$HOME/.zprofile" "$ZDOTDIR/.zprofile" "$fish_file"; do
    if [ -e "$file" ]; then
      echo "$file $(cksum <"$file")"
    else
      echo "$file is not there"
    fi
  done
}

# Fail, printing the files that differ, unless every startup file is as the
# listing given says.
startup_unchanged() {
  local now
  now=$(all_startup)
  [ "$1" = "$now" ] || fail "a startup file is not as it was before the install: $(diff <(echo "$1") <(echo "$now"))"
}

# Nothing of the daemon or its program is left.
daemon_gone() {
  [ ! -e "$every_user" ] || fail "$every_user is still there"
  [ ! -e /nix/var/nova-nix ] || fail "the daemon's program is still there"
  if [ "$os" = Linux ]; then
    ! getent group nixbld >/dev/null || fail "the group nixbld is still there"
  else
    ! dscl . -read /Groups/nixbld >/dev/null 2>&1 || fail "the group nixbld is still there"
  fi
}

# An install for every user of the script's, removed by the program it
# installed, once keeping the store and once with it.
check_daemon() {
  local files copies
  # The script has root read the release.
  chmod 0755 "$work"
  # The user has a store and a profile already, which the install takes over.
  install_and_build
  "$nova_nix" self uninstall --yes
  files=$(all_startup)

  sh "$work/install.sh" --daemon --from "$work/from"
  [ "$files" != "$(all_startup)" ] || fail "the installer wrote no startup file"
  "$daemon_program" self uninstall --daemon --dry-run
  [ -e "$every_user" ] && [ -x "$daemon_program" ] || fail "a dry run removed the install"
  "$daemon_program" self uninstall --daemon --yes
  daemon_gone
  nix_is_the_users
  [ -x "$HOME/.nix-profile/bin/checked" ] || fail "the store or the profile is gone"
  startup_unchanged "$files"

  sh "$work/install.sh" --daemon --from "$work/from"
  "$daemon_program" self uninstall --daemon --remove-store --yes
  daemon_gone
  store_gone
  startup_unchanged "$files"
  [ ! -L "$HOME/.nix-profile" ] || fail "$HOME/.nix-profile is still there"
  if [ "$os" = Darwin ]; then
    copies=$(sudo find -H "${TMPDIR:-/tmp}" /private/var/root -maxdepth 1 -name 'nova-nix-uninstall.*')
    [ -z "$copies" ] || fail "a copy of the program is left: $copies"
  fi
}

# The installed program's build of a package, by the command given before it.
daemon_build() {
  # shellcheck disable=SC2016 # $out is the builder's to expand.
  "$@" "$daemon_program" build --no-out-link --expr \
    'derivation { name = "by-'"$daemon_built"'"; system = builtins.currentSystem; builder = "/bin/sh"; args = [ "-c" "echo built > $out" ]; }' | tail -n 1
}

# An install for every user by the program, over what is there, after which the
# daemon answers, a second run changes nothing, the user and another account
# build through it, and a login shell finds the program given.
daemon_install() {
  local said out shell
  "$release_program" self install --daemon --yes
  [ -e "$every_user" ] && [ -x "$daemon_program" ] || fail "nothing was installed for every user"
  said=$("$daemon_program" self install --daemon --yes)
  [[ $said == *"nothing was changed"* ]] || fail "a second install for every user said: $said"
  upgraded_to_itself "$daemon_program"
  if said=$(sudo "$daemon_program" self upgrade 2>&1) || [[ $said != *"run this without sudo"* || $said == *"Looking for"* ]]; then
    fail "an upgrade under sudo was not refused before its search: $said"
  fi
  daemon_built=user
  out=$(daemon_build)
  [ "$(cat "$out")" = built ] || fail "the user did not build through the daemon"
  daemon_built=nobody
  # The other account may not enter the folder this runs in.
  out=$(cd / && daemon_build sudo -u nobody env -i NIX_CONFIG='substituters =')
  [ "$(cat "$out")" = built ] || fail "another account did not build through the daemon"
  for shell in sh bash; do
    said=$(env -i HOME="$HOME" PATH=/usr/bin:/bin "$shell" -lc 'command -v nova-nix' || true)
    [ "$said" = "$1" ] || fail "a login shell of $shell found: $said"
  done
}

check_daemon_install() {
  local files
  files=$(all_startup)

  # Over nothing.
  "$release_program" self install --daemon --dry-run
  [ ! -e "$every_user" ] && [ ! -e "$daemon_program" ] || fail "a dry run installed something"
  daemon_install "$daemon_program"
  "$daemon_program" self uninstall --daemon --remove-store --yes
  daemon_gone
  store_gone
  startup_unchanged "$files"

  # Over an install of the script's, whose daemon the exchange stops.
  sh "$work/install.sh" --daemon --from "$work/from"
  daemon_install "$daemon_program"
  "$daemon_program" self uninstall --daemon --yes
  daemon_gone
  startup_unchanged "$files"

  # Over the store that leaves, which is one user's again, with an install of
  # theirs, which comes first on their PATH.
  "$release_program" self install --yes
  daemon_install "$nova_nix"
  "$daemon_program" self uninstall --daemon --remove-store --yes
  daemon_gone
  store_gone
  "$release_program" self uninstall --remove-store --yes
  startup_as_before
}

# Over nothing, from the unpacked release.
"$release_program" self install --yes
nix_is_ours
our_line_only
before=$(snapshot)
again=$("$nova_nix" self install --yes)
[[ $again == *"nothing was changed"* ]] || fail "a second install said: $again"
[ "$before" = "$(snapshot)" ] || fail "a second install changed something"
upgraded_to_itself "$nova_nix"
runs_across_an_install
build

# A login shell of each kind finds nova-nix and the profile's programs.
for shell in "${shells[@]}"; do
  found=$(env -i HOME="$HOME" ZDOTDIR="$ZDOTDIR" PATH=/usr/bin:/bin "$shell" -lc 'command -v nova-nix; command -v checked' || true)
  [ "$found" = "$nova_nix"$'\n'"$HOME/.nix-profile/bin/checked" ] || fail "a login shell of $shell found: $found"
done

"$nova_nix" self uninstall --remove-store --yes
store_gone
startup_as_before

if [ "$os" = Linux ]; then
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
  store_gone
  startup_as_before
else
  check_volume
  startup_as_before
fi

install_and_build
before=$(snapshot)
"$nova_nix" self uninstall --remove-store --dry-run
[ "$before" = "$(snapshot)" ] || fail "a dry run changed something"
"$nova_nix" self uninstall --daemon --remove-store --yes
[ "$before" = "$(snapshot)" ] || fail "an uninstall for every user changed one user's install"
[ -x "$HOME/.nix-profile/bin/checked" ] || fail "an uninstall for every user took one user's store or profile"

# Its file alone says there is an install for every user, whose store this is.
sudo mkdir -p "$(dirname "$every_user")"
sudo touch "$every_user"
if "$nova_nix" self uninstall --remove-store --yes; then
  sudo rm "$every_user"
  fail "the store of an install for every user was not refused"
fi
sudo rm "$every_user"
[ "$before" = "$(snapshot)" ] || fail "a refused uninstall changed something"

# Its database alone says that upstream Nix manages the store too.
mkdir -p /nix/var/nix/db
touch /nix/var/nix/db/db.sqlite
if "$nova_nix" self uninstall --remove-store --yes; then
  fail "a store that upstream Nix manages too was not refused"
fi
rm -r /nix/var
[ "$before" = "$(snapshot)" ] || fail "a refused uninstall changed something"

"$nova_nix" self uninstall --remove-store --yes
store_gone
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
remove_store

# Over an install of the script's, whose lines go and whose store stays.
install_and_build
before=$(files_below /nix)
"$release_program" self install --yes
nix_is_ours
our_line_only
[ "$before" = "$(files_below /nix)" ] || fail "an install over the script's changed the store"
"$nova_nix" self uninstall --remove-store --yes
startup_as_before

# The store alone.
"$release_program" self install --store-only --yes
nix_is_ours
[ ! -e "$HOME/.nova-nix" ] || fail "--store-only installed the program"
again=$("$release_program" self install --store-only --yes)
[[ $again == *"nothing was changed"* ]] || fail "a second --store-only said: $again"
remove_store

if [ "$os" = Darwin ]; then
  check_encryption
  startup_as_before
fi

check_daemon
check_daemon_install
