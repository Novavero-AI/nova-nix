# The Rust toolchain for x86_64 Windows and the functions that build a Rust
# program with it, as nixpkgs' rustPlatform names them:
#
#   rustc, cargo        upstream's prebuilt 1.100.1 for x86_64-pc-windows-gnu
#                       (./rustc.nix and ./cargo.nix)
#   libgccEh            the unwinder library a Rust program links, which
#                       the ladder's GCC does not install (./libgcc-eh.nix)
#   importCargoLock     the crates a Cargo.lock names, as a cargo directory
#                       source (./import-cargo-lock.nix)
#   buildRustPackage    cargo build of a package against those crates, with
#                       the stdenv's linker (./build-rust-package.nix)
#
# Rust's compiler is written in Rust, so nothing in the ladder can build it:
# rustc and cargo are the prebuilt binaries upstream publishes, which is
# what rustup installs.  What they produce is linked here, by the GCC and
# the MinGW-w64 the ladder built, in place of the GNU toolchain Rust's own
# Windows builds link with.
{
  stdenv,
  fetchurl,
  busybox-w32,
  binutils-native-x86_64,
  gcc-native-x86_64,
  mingw-w64-pthreads,
}:
let
  version = "1.100.1";
  triple = "x86_64-pc-windows-gnu";
  dist = "https://static.rust-lang.org/dist/2026-11-27";

  rustc = import ./rustc.nix {
    inherit
      stdenv
      fetchurl
      version
      triple
      dist
      ;
  };
  cargo = import ./cargo.nix {
    inherit
      stdenv
      fetchurl
      version
      triple
      dist
      ;
  };
  libgccEh = import ./libgcc-eh.nix { inherit busybox-w32 binutils-native-x86_64 gcc-native-x86_64; };
  importCargoLock = import ./import-cargo-lock.nix { inherit busybox-w32 fetchurl; };
  buildRustPackage = import ./build-rust-package.nix {
    inherit
      stdenv
      rustc
      cargo
      libgccEh
      importCargoLock
      binutils-native-x86_64
      gcc-native-x86_64
      mingw-w64-pthreads
      ;
  };
in
{
  inherit
    rustc
    cargo
    libgccEh
    importCargoLock
    buildRustPackage
    ;

  # What the toolchain fetches, which ../sources.nix collects.
  srcs = rustc.srcs ++ cargo.srcs;
}
