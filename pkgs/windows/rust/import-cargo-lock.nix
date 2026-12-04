# importCargoLock { lockFile }: the crates a Cargo.lock names, as a cargo
# directory source that replaces crates.io, so that cargo build --frozen
# finds every crate in the store and fetches nothing.
#
# The lock is read as data, with builtins.fromTOML.  Each package with a
# source is a crates.io crate, fetched from the host cargo downloads from at
# the checksum the lock records, which is the SHA-256 of the archive, so the
# fetch is fixed-output.  A package with no source is one of the
# workspace's own, which the build compiles from its source tree.  A crate
# from anywhere but crates.io, a git dependency or another registry, has no
# checksum the lock records and is refused.
#
# ./vendor.sh unpacks the crates into one directory and writes the cargo
# configuration that names it.  The output is
#
#   cargo-vendor-dir/   the crates
#   .cargo/config.toml  the source replacement
#   Cargo.lock          the lock they are those of
#
# which build-rust-package.nix copies into a build and compares its source's
# Cargo.lock with.  The derivation carries the crates' archives as srcs,
# which ../sources.nix collects.
{ busybox-w32, fetchurl }:
{ lockFile }:
let
  lock = builtins.fromTOML (builtins.readFile lockFile);

  cratesIo = "registry+https://github.com/rust-lang/crates.io-index";

  crateOf =
    package:
    let
      directory = "${package.name}-${package.version}";
    in
    if package.source != cratesIo then
      throw "importCargoLock: ${directory} comes from ${package.source}, and only crates.io is supported"
    else if !(package ? checksum) then
      throw "importCargoLock: ${directory} has no checksum in the lock"
    else
      {
        inherit directory;
        inherit (package) checksum;
        archive = fetchurl {
          name = "crate-${directory}.tar.gz";
          url = "https://static.crates.io/crates/${package.name}/${package.version}/download";
          sha256 = package.checksum;
        };
      };

  crates = map crateOf (builtins.filter (package: package ? source) (lock.package or [ ]));
in
derivation {
  name = "cargo-vendor";
  system = "x86_64-windows";
  builder = "${busybox-w32}/bin/busybox.exe";
  args = [
    "sh"
    ./vendor.sh
  ];
  inherit lockFile;
  # One line for each crate, passed as a file because a Windows environment
  # variable holds 32767 characters at most.
  crates = builtins.concatStringsSep "" (
    map (crate: "${crate.archive} ${crate.directory} ${crate.checksum}\n") crates
  );
  passAsFile = [ "crates" ];
}
// {
  srcs = map (crate: crate.archive) crates;
}
