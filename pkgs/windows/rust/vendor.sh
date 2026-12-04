# nova-nix: lays out the crates of a Cargo.lock as a cargo directory source,
# in $out:
#   cargo-vendor-dir/<name>-<version>/   each crate, unpacked, with the
#                                        .cargo-checksum.json cargo reads
#   .cargo/config.toml                   the source replacement that names
#                                        cargo-vendor-dir
#   Cargo.lock                           the lock the crates are those of
#
# Run by busybox-w32's sh as the builder of import-cargo-lock.nix's
# derivation, which passes:
#   $cratesPath  a file with a line for each crate: its archive, its
#                directory name and its checksum
#   $lockFile    the Cargo.lock
set -e

mkdir -p "$out/cargo-vendor-dir" "$out/.cargo"

# A directory source checks each crate against the checksum of its package
# alone: an empty list of file checksums opts out of checking the files
# one at a time, as cargo vendor writes for a crate it has changed.
while read -r archive crate checksum; do
  tar xzf "$archive" -C "$out/cargo-vendor-dir"
  printf '{"files":{},"package":"%s"}\n' "$checksum" > "$out/cargo-vendor-dir/$crate/.cargo-checksum.json"
done < "$cratesPath"

# The directory is relative to the directory that holds .cargo, so a build
# that copies both into its own directory finds the crates there.
cat > "$out/.cargo/config.toml" <<'CONFIG'
[source.crates-io]
replace-with = "vendored-sources"

[source.vendored-sources]
directory = "cargo-vendor-dir"
CONFIG

cp "$lockFile" "$out/Cargo.lock"
