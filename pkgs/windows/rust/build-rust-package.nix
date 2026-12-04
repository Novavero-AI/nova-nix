# buildRustPackage { pname, version, src, cargoLock }: a Rust program, built
# by cargo build --release in the stdenv, against the crates cargoLock
# names ({ lockFile = ./Cargo.lock; }, see ./import-cargo-lock.nix), which
# are fetched before the build and which cargo, run --frozen, takes from the
# store.  The output's bin holds each program the package builds, with its
# debugging information stripped.
#
# rustc compiles and links for x86_64-pc-windows-gnu, and links with the
# ladder's GCC and binutils instead of the toolchain upstream builds with:
#
#   the linker                  gcc-native-x86_64's gcc.exe, by its path; the
#                               stdenv's gcc is a script Windows cannot start
#   -C link-self-contained=no   the C runtime and import libraries are the
#                               ladder's MinGW-w64, not the copies Rust ships
#   -C dlltool=                 binutils-native-x86_64's, which rustc runs
#                               for a raw-dylib import and which finds the
#                               assembler beside itself
#   -C link-arg=-Wl,--no-insert-timestamp
#                               a program carries no time stamp, as the
#                               stdenv's own links carry none
#   -L native=                  libgcc_eh.a (./libgcc-eh.nix) and the
#                               libpthread.a that rustc's link line names
#
# Cargo is given no --target, so it applies the linker and the flags, which
# are named for the target triple, to the build scripts and procedural macros
# it compiles for the machine it runs on as well as to the program.  They are
# the environment's, not a .cargo/config.toml, which cargo looks for up the
# build's directories.
#
# cargo reads the .cargo/config.toml of every directory above the one it
# runs in, and a Windows build has no filesystem of its own to keep the
# store's directories from holding one, so the build refuses when a directory
# above the build's has one (./ancestor-cargo-config.sh).
#
# The vendored crates sit in the build directory, and cargo gives rustc
# their sources by that absolute path, so a panic message from a crate's
# code would name it: --remap-path-prefix rewrites the prefix to /build.
# cargo gives the workspace's own sources relative to its root.
{
  stdenv,
  rustc,
  cargo,
  libgccEh,
  importCargoLock,
  binutils-native-x86_64,
  gcc-native-x86_64,
  mingw-w64-pthreads,
}:
{
  pname,
  version,
  src,
  cargoLock,
}:
let
  cargoDeps = importCargoLock cargoLock;

  package = stdenv.mkDerivation {
    name = "${pname}-${version}";

    inherit src cargoDeps;

    buildInputs = [
      rustc
      cargo
    ];

    dontConfigure = true;

    ancestorCheck = ./ancestor-cargo-config.sh;

    CARGO_TARGET_X86_64_PC_WINDOWS_GNU_LINKER = "${gcc-native-x86_64}/bin/gcc.exe";

    # The flags that name store paths, which the build phase adds the one
    # flag that names the build directory to.  They are not called RUSTFLAGS
    # in any case: a name that differs from it only in case is that variable
    # on Windows, whose environment folds case, and cargo reads it before
    # the target's flags.
    linkFlags = builtins.concatStringsSep " " [
      "-C link-self-contained=no"
      "-C dlltool=${binutils-native-x86_64}/bin/dlltool.exe"
      "-C link-arg=-Wl,--no-insert-timestamp"
      "-L native=${libgccEh}/lib"
      "-L native=${mingw-w64-pthreads}/lib"
    ];

    buildPhase = ''
      sh "$ancestorCheck" "$NIX_BUILD_TOP" || exit 1
      cp -r "$cargoDeps/cargo-vendor-dir" "$cargoDeps/.cargo" "$NIX_BUILD_TOP"
      cmp "$cargoDeps/Cargo.lock" Cargo.lock || {
        echo "the source's Cargo.lock is not the one cargoLock names" >&2
        exit 1
      }
      export CARGO_HOME="$NIX_BUILD_TOP/cargo-home"
      export CARGO_TARGET_X86_64_PC_WINDOWS_GNU_RUSTFLAGS="$linkFlags --remap-path-prefix=$NIX_BUILD_TOP=/build"
      cargo build --frozen --release --jobs "$NIX_BUILD_CORES"
    '';

    # strip -p keeps the zero time stamp the link wrote, as the ladder's own
    # install steps do, so a program carries no time of the build.
    installPhase = ''
      mkdir -p "$prefix/bin"
      cp target/release/*.exe "$prefix/bin"
      "$STRIP" -p --strip-debug "$prefix"/bin/*.exe
    '';
  };
in
package // { srcs = package.srcs ++ cargoDeps.srcs; }
