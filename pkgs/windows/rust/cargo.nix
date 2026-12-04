# cargo 1.100.1 for x86_64-pc-windows-gnu: the prebuilt program upstream
# publishes, as ./rustc.nix says of the compiler.  Its archive holds the
# program as it installs, so the output is that directory, less the list of
# files the installer reads.
{
  stdenv,
  fetchurl,
  version,
  triple,
  dist,
}:
stdenv.mkDerivation {
  name = "cargo-bin-${version}";

  src = fetchurl {
    url = "${dist}/cargo-${version}-${triple}.tar.gz";
    hash = "sha256-HHt1HtQMdENYvszAnNA3ZjzMJaNRwD7Rq0wZ3v1P7PY=";
  };

  dontConfigure = true;

  # The archive holds a program, so there is nothing to build, and the
  # default build phase would run make.
  buildPhase = ":";

  installPhase = ''
    mkdir -p "$prefix"
    cp -r cargo/. "$prefix"
    rm "$prefix/manifest.in"
  '';
}
