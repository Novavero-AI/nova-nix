# rustc 1.100.1 for x86_64-pc-windows-gnu with its standard library: the
# prebuilt compiler upstream publishes, laid out as rustup lays out a
# toolchain, rustc.exe beside the compiler's DLL in bin and the standard
# library under lib/rustlib.
#
# The archives are the .tar.gz ones: busybox-w32's tar reads an xz stream
# only up to a 64 MiB dictionary, and the .tar.xz of rustc and rust-std use
# 128 MiB.  The installer in each archive is not run, since each component
# holds its files as they install, so the compiler's and the standard
# library's are copied into the output.  The standard library is unpacked
# beside the source tree and not in it: its longest member is 159 characters
# and a build directory 63, which the source tree's own directories would
# take past Windows' 260-character path limit.
{
  stdenv,
  fetchurl,
  version,
  triple,
  dist,
}:
let
  compiler = fetchurl {
    url = "${dist}/rustc-${version}-${triple}.tar.gz";
    hash = "sha256-PoSwQbW3aHXUMziiy5lc8+H99vMEuSS07nURzsKd9/0=";
  };
  standardLibrary = fetchurl {
    url = "${dist}/rust-std-${version}-${triple}.tar.gz";
    hash = "sha256-SZI8PzJLKuxj5b/A2if3yEgbB+oIgU6was5GjlrVWRU=";
  };
in
stdenv.mkDerivation {
  name = "rustc-bin-${version}";

  src = compiler;
  inherit standardLibrary;

  dontConfigure = true;

  buildPhase = ''
    mkdir "$NIX_BUILD_TOP/std"
    tar xf "$standardLibrary" -C "$NIX_BUILD_TOP/std"
  '';

  installPhase = ''
    mkdir -p "$prefix"
    cp -r rustc/. "$prefix"
    cp -r "$NIX_BUILD_TOP/std/rust-std-${version}-${triple}/rust-std-${triple}/lib/." "$prefix/lib"
    rm "$prefix/manifest.in"
  '';
}
// {
  srcs = [
    compiler
    standardLibrary
  ];
}
