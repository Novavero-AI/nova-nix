# ripgrep, built by cargo with the package set's Rust toolchain
# (../../../rust): the release's default features, which leave out PCRE2.
# Cargo.lock is the one the release carries, byte for byte, which the build
# compares its source's with.
{ rustPlatform, fetchurl }:
let
  version = "16.0.0";
in
rustPlatform.buildRustPackage {
  pname = "ripgrep";
  inherit version;

  src = fetchurl {
    name = "ripgrep-${version}.tar.gz";
    url = "https://github.com/BurntSushi/ripgrep/archive/refs/tags/${version}.tar.gz";
    hash = "sha256-F+ehoNuA7ZYYoJY8euSuy4/OJccM9+vtUU2vKzig0VM=";
  };

  cargoLock.lockFile = ./Cargo.lock;
}
