# The <nix/fetchurl.nix> expression: one URL, fetched by the builtin:fetchurl
# builder, as a fixed-output derivation unless impure is set.
#
# What it accepts and what it derives are fixed from outside.  nixpkgs'
# bootstrap calls it with these arguments, and the derivation it makes is
# named by a store path every Nix implementation has to compute alike, so an
# argument's name, its default and each attribute handed to derivation stay
# as they are.
let
  # The hash a fetch is held to and the algorithm that names it.  An SRI hash
  # carries its algorithm, so it records none.  The older arguments follow,
  # strongest first, and sha256, which a fetch most often gives, stands when
  # none is set.  The arguments are looked at one at a time, in this order,
  # so a later one is not forced when an earlier one is set.
  hashChoice =
    arguments:
    let
      firstSet =
        candidates:
        if candidates == [ ] then
          {
            algo = "sha256";
            value = arguments.sha256;
          }
        else
          let
            candidate = builtins.head candidates;
          in
          if candidate.value != "" then candidate else firstSet (builtins.tail candidates);
    in
    firstSet [
      {
        algo = "";
        value = arguments.hash;
      }
      {
        algo = "sha512";
        value = arguments.sha512;
      }
      {
        algo = "sha1";
        value = arguments.sha1;
      }
      {
        algo = "md5";
        value = arguments.md5;
      }
    ];
in
{
  system ? "", # accepted and not used
  url,
  hash ? "",

  # The older hash arguments, each named for its algorithm.
  md5 ? "",
  sha1 ? "",
  sha256 ? "",
  sha512 ? "",
  outputHash ? (hashChoice { inherit hash md5 sha1 sha256 sha512; }).value,
  outputHashAlgo ? (hashChoice { inherit hash md5 sha1 sha256 sha512; }).algo,

  executable ? false,
  unpack ? false,
  name ? baseNameOf (toString url),
  impure ? false,
}:

let
  # An impure fetch has no hash to hold the result to.
  hashAttrs = if impure then { __impure = true; } else { inherit outputHash outputHashAlgo; };
in
derivation (
  {
    # The builtin runs inside nova-nix, so nothing is spawned.
    builder = "builtin:fetchurl";

    # A tree (unpack) or an executable file has a mode only a NAR records,
    # so its hash is taken over the NAR, and any other output's over the
    # file's bytes.
    outputHashMode = if unpack || executable then "recursive" else "flat";

    inherit
      name
      url
      executable
      unpack
      ;

    system = "builtin";

    # Fetching is cheaper than copying the result from another machine.
    preferLocalBuild = true;

    # Part of the derivation, so of its store path, which every Nix computes
    # alike.  The builtin downloads from inside nova-nix, which reads its
    # proxy from its own environment, so nothing reads these names here.
    impureEnvVars = [
      "http_proxy"
      "https_proxy"
      "ftp_proxy"
      "all_proxy"
      "no_proxy"
    ];

    # What a prefetching tool reads to learn where the file is.
    urls = [ url ];
  }
  // hashAttrs
)
