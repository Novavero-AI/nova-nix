# ripgrep 16.0.0, built by cargo with the package set's Rust toolchain
# (../../../rust): the release's default features, which leave out PCRE2.
# Cargo.lock is the one the release carries, byte for byte, which the build
# compares its source's with.
{ rustPlatform, fetchurl }:
rustPlatform.buildRustPackage {
  pname = "ripgrep";
  version = "16.0.0";

  src = fetchurl {
    name = "ripgrep-16.0.0.tar.gz";
    url = "https://github.com/BurntSushi/ripgrep/archive/refs/tags/16.0.0.tar.gz";
    hash = "sha256-F+ehoNuA7ZYYoJY8euSuy4/OJccM9+vtUU2vKzig0VM=";
  };

  cargoLock.lockFile = ./Cargo.lock;
}
