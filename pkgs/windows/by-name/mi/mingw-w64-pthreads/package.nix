# MinGW-w64's winpthreads, the POSIX threads library, at the release the
# ladder's runtime is, v14.0.0: a static library built for x86_64 Windows
# with the package set's stdenv, libwinpthread.a and its alias
# libpthread.a, with pthread.h and the headers beside it.
#
# rustc's link line for x86_64-pc-windows-gnu names -l:libpthread.a, and
# the ladder's GCC is configured with the win32 thread model, so it
# installs none.  A static library, so that no program built with this
# links a winpthreads DLL, as no program the ladder's toolchain builds does.
#
# winpthreads is a directory of the release archive that
# mingw-w64-headers-latest fetches, so the sources are the same and the
# package lists none of its own.
{ stdenv, mingw-w64-headers-latest }:
let
  inherit (builtins.parseDrvName mingw-w64-headers-latest.name) version;
in
stdenv.mkDerivation {
  name = "mingw-w64-pthreads-${version}";

  inherit (mingw-w64-headers-latest) src;

  preConfigure = "cd mingw-w64-libraries/winpthreads";

  configureFlags = [
    "--disable-shared"
    "--enable-static"
    "--disable-dependency-tracking"
  ];
}
// {
  srcs = [ ];
}
