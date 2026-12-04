# nova-nix: refuses a build with a cargo configuration file above its
# directory.
#
# cargo reads .cargo/config.toml, and the older .cargo/config, in every
# directory above the one it runs in, up to the root of the drive, and a
# Windows build has no filesystem of its own to keep those out.  A file
# there would change the build's profile, flags or source replacement
# without any input of the derivation naming it.  This lists each one it
# finds and fails.
#
# Usage: sh ancestor-cargo-config.sh DIRECTORY
#   DIRECTORY  the build's directory, whose own .cargo is the build's, so
#              only the directories above it are searched
set -u

# The argument is checked in an assignment of its own, which ends the script
# when it is missing or empty; inside the command substitution below, it
# would end only that substitution's subshell.
build=${1:?the build directory}
# The walk up the directories below splits on slashes, so a path spelled
# with backslashes is respelled with them.
directory=$(printf '%s\n' "$build" | sed 's|\\|/|g')
status=0

while :; do
  parent=${directory%/*}
  [ "$parent" != "$directory" ] || break
  for file in "$parent/.cargo/config.toml" "$parent/.cargo/config"; do
    if [ -f "$file" ]; then
      echo "$file would change this build: cargo reads the .cargo/config.toml and .cargo/config of every directory above the one it runs in" >&2
      status=1
    fi
  done
  directory=$parent
done

exit "$status"
