# The sources the seed ladder and the jobs that build on its toolchain need:
# sources.nix less what only Rust builds fetch, rustPlatform's toolchain
# archives and every source of a program built with buildRustPackage, its
# own archive and its crates.  The toolchain's archives alone are about
# 226 MB, and the ladder's stages hand each stage's store on to the next, so
# listing them would carry them through every stage for builds that use
# none.
let
  pkgs = import ./default.nix;

  # A program built with buildRustPackage is a package with cargoDeps, and
  # its srcs are its own archive and its crates'.
  rustProgramSources =
    package: if builtins.isAttrs package && package ? cargoDeps then package.srcs else [ ];

  rustSources = map (source: source.drvPath) (
    pkgs.rustPlatform.srcs ++ builtins.concatMap rustProgramSources (builtins.attrValues pkgs)
  );
in
builtins.filter (source: !(builtins.elem source.drvPath rustSources)) (import ./sources.nix)
