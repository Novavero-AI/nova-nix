# The sources the seed ladder and the jobs that build on its toolchain need:
# sources.nix less what only Rust builds fetch, rustPlatform's toolchain
# archives and the crates of the programs built with it.  The toolchain's
# archives alone are about 226 MB, and the ladder's stages hand each stage's
# store on to the next, so listing them would carry them through every stage
# for builds that use none.  A program's own source stays: it is one archive.
let
  pkgs = import ./default.nix;

  cratesOf = package: if builtins.isAttrs package && package ? cargoDeps then package.cargoDeps.srcs else [ ];

  rustSources = map (source: source.drvPath) (
    pkgs.rustPlatform.srcs ++ builtins.concatMap cratesOf (builtins.attrValues pkgs)
  );
in
builtins.filter (source: !(builtins.elem source.drvPath rustSources)) (import ./sources.nix)
