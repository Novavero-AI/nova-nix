# Parity fixture for develop-cases.sh: derivations over nixpkgs' stdenv,
# which is what makes their builder bash and gives get-env.sh a setup to
# source.  The first two take stdenvNoCC, whose closure is stdenv's tools
# without a compiler, so each side downloads little, and hello as a build
# input, so the setup has a package to put on PATH.  Both have two outputs,
# which the environment script moves to a directory each, a shellHook, and a
# value that needs quoting; the second has structured attributes.  The third
# is for i686-linux, and its programs are x86_64's, which the machine runs
# under either personality and the cache has.
let
  pkgs = import <nixpkgs> {
    system = "x86_64-linux";
    config = { };
    overlays = [ ];
  };

  # Quote marks, a backslash, a dollar sign, a brace after one, a backtick, a
  # tab, a newline and UTF-8 beyond ASCII, the last written as JSON escapes
  # so that this file is ASCII.
  awkward =
    "it's \"quoted\" back\\slash $dollar \${braced} `tick`\ttab\nnewline "
    + builtins.fromJSON ''"caf\u00e9 \u20ac"'';

  shared = {
    buildInputs = [ pkgs.hello ];
    outputs = [
      "out"
      "dev"
    ];
    inherit awkward;
    shellHook = "export PARITY_SHELL_HOOK=ran";
  };
in
{
  plain = pkgs.stdenvNoCC.mkDerivation (
    shared
    // {
      name = "develop-parity-plain";
      __structuredAttrs = false;
    }
  );

  structured = pkgs.stdenvNoCC.mkDerivation (
    shared
    // {
      name = "develop-parity-structured";
      __structuredAttrs = true;
    }
  );

  i686 = derivation {
    name = "develop-parity-i686";
    system = "i686-linux";
    builder = "${pkgs.bash}/bin/bash";
    stdenv = pkgs.stdenvNoCC;
    outputs = [ "out" ];
  };
}
