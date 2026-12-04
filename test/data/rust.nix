# pkgs/windows' Rust toolchain and what it builds, as the Rust (Windows) CI
# jobs build them.  Each derivation built with the stdenv here forbids
# substitutes, as the checks kaem builds do (see check.nix), so rustc,
# cargo, winpthreads and the programs built with them are built on every
# run.
#
# checks is the workspace in rust-checks, built by buildRustPackage: a
# program with a build script and a procedural macro, which prints a line
# for each of the things the toolchain has to get right, and which CI
# compares with rust-checks-answer.txt.  ripgrep is the set's ripgrep,
# built with the same rustPlatform.
let
  pkgs = import ../../pkgs/windows;

  building = pkgs.stdenv // {
    mkDerivation = attrs: pkgs.stdenv.mkDerivation (attrs // { allowSubstitutes = false; });
  };

  # A package of pkgs/windows called with the stdenv, and with what else it
  # takes from the builds here.
  withStdenv = path: args: pkgs.lib.callPackageWith pkgs (../../pkgs/windows + path) ({ stdenv = building; } // args);

  mingw-w64-pthreads = withStdenv "/by-name/mi/mingw-w64-pthreads/package.nix" { };
  rustPlatform = withStdenv "/rust" { inherit mingw-w64-pthreads; };

  # The set's ripgrep, called with the rustPlatform built here.
  ripgrep = pkgs.lib.callPackageWith (pkgs // { inherit rustPlatform; }) (../../pkgs/windows + "/by-name/ri/ripgrep/package.nix") { };
in
{
  inherit ripgrep;

  checks = rustPlatform.buildRustPackage {
    pname = "rust-checks";
    version = "0.0.0";
    src = ./rust-checks;
    cargoLock.lockFile = ./rust-checks/Cargo.lock;
  };
}
