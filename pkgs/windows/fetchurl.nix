# Nova's package fetcher: the bundled <nix/fetchurl.nix> interface plus the
# two extensions nixpkgs' fetchurl adds to it, an ordered `urls` list and
# the mirror://<site>/<path> scheme (mirror-urls.nix).  A plain single-URL
# call still goes to the bundled fetcher untouched, so its drvPath keeps
# parity with upstream.
args:
let
  mirrorUrls = import ./mirror-urls.nix;
  inherit (mirrorUrls) isMirror;
  expand = mirrorUrls.expand "fetchurl";

  fetchUrls =
    {
      urls,
      sha256 ? "",
      hash ? "",
      name ? baseNameOf (builtins.head urls),
    }:
    if
      !(builtins.isList urls)
      || urls == [ ]
      || !(builtins.all (url: builtins.isString url && builtins.match "[^[:space:]]+" url != null) urls)
    then
      throw "fetchurl: urls must be a non-empty list of non-empty strings without ASCII whitespace"
    else if (sha256 == "") == (hash == "") then
      throw "fetchurl: provide exactly one of sha256 or hash"
    else
      derivation {
        inherit name;
        urls = builtins.concatMap expand urls;
        builder = "builtin:fetchurl";
        system = "builtin";
        outputHashMode = "flat";
        outputHashAlgo = if hash != "" then "" else "sha256";
        outputHash = if hash != "" then hash else sha256;
        preferLocalBuild = true;
        impureEnvVars = [
          "http_proxy"
          "https_proxy"
          "ftp_proxy"
          "all_proxy"
          "no_proxy"
        ];
      };
in
if args ? urls then
  fetchUrls args
else if args ? url && isMirror args.url then
  fetchUrls (builtins.removeAttrs args [ "url" ] // { urls = [ args.url ]; })
else
  (import <nix/fetchurl.nix>) args
