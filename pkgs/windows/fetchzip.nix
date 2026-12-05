# Nova's archive fetcher: nixpkgs' fetchzip, which downloads an archive and
# makes the tree it unpacks to the output, fixed by a recursive hash of that
# tree.  nixpkgs unpacks in a postFetch script that needs a stdenv with
# unzip; the Windows package set has none until the ladder has built one, so
# the derivation's builder is builtin:fetchzip, which downloads, unpacks and
# strips the root in nova-nix's own process (Nix.Builder.Fetchzip).  The
# output's path depends only on its name and the hash of its tree, so a tree
# nixpkgs' fetchzip would make has the path nixpkgs gives it.
#
# The archive's format is read from its bytes, never from its name: a zip or
# a tar, compressed or not, whatever the URL ends in.
{
  url ? "",
  urls ? [ ],
  # The name nixpkgs' fetchzip gives its output under nixpkgs' default
  # configuration (config.fetchedSourceNameDefault); nixpkgs' fetchurl
  # defaults to the URL's base name instead.
  name ? "source",
  sha256 ? "",
  hash ? "",
  # Make the archive's one top-level entry the output, as GitHub's archives
  # want.  An archive with a flat list of files needs stripRoot = false.
  stripRoot ? true,
  # nixpkgs passes the intermediate file's extension to its unpack hooks as
  # a hint when the URL's does not say.  Accepted so a nixpkgs call site
  # evaluates; builtin:fetchzip needs no hint.
  extension ? null,
}:
let
  requested = if url != "" then [ url ] else urls;

  # mirror://<site>/<path> is expanded as fetchurl.nix expands it.
  list = builtins.concatMap (mirrorUrls.expand "fetchzip") requested;

  # builtin:fetchzip reads urls as ASCII-whitespace-separated, and the HTTP
  # client behind it speaks http and https only.
  wellFormed = candidate: builtins.match "https?://[^[:space:]]+" candidate != null;
  mirrorUrls = import ./mirror-urls.nix;
in
if (url == "") == (urls == [ ]) then
  throw "fetchzip: provide exactly one of url or urls"
else if
  !(builtins.isList requested)
  || !(builtins.all builtins.isString requested)
  || !(builtins.all wellFormed list)
then
  throw "fetchzip: url must be an http or https URL without ASCII whitespace"
else if !(builtins.isBool stripRoot) then
  throw "fetchzip: stripRoot must be a boolean"
else if (sha256 == "") == (hash == "") then
  throw "fetchzip: provide exactly one of sha256 or hash"
else
  derivation {
    inherit name stripRoot;
    urls = list;
    builder = "builtin:fetchzip";
    system = "builtin";
    outputHashMode = "recursive";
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
  }
