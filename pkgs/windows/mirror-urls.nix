# The mirror://<site>/<path> scheme nixpkgs' fetchers understand, for the
# fetchers of this package set that take URLs (fetchurl.nix, fetchzip.nix).
#
# nixpkgs expands mirror:// in its fetchurl builder script at build time,
# from a mirror list the derivation carries as a file.  builtin:fetchurl
# and builtin:fetchzip run no shell, so the expansion happens here at eval,
# and the expanded list is what the derivation records.  The output path is
# fixed by the hash either way.
let
  mirrors = import ./mirrors.nix;

  mirrorScheme = "mirror://";
  isMirror = url: builtins.substring 0 (builtins.stringLength mirrorScheme) url == mirrorScheme;

  # The HTTP client behind the builtins does not speak ftp, which nixpkgs'
  # lists carry for curl.
  fetchable = url: builtins.match "https?://.*" url != null;

  # mirror://gnu/hello/hello-2.12.3.tar.gz is every host in mirrors.gnu, each
  # followed by hello/hello-2.12.3.tar.gz: the site ends at the first slash,
  # as nixpkgs splits it.  nixpkgs can only warn about an unknown site from
  # its build script, and expands a URL with no path to the bare hosts; at
  # eval both are errors in the recipe, which the caller's name introduces.
  expand =
    caller: url:
    let
      parts = builtins.match "mirror://([^/]+)/(.*)" url;
      site = builtins.elemAt parts 0;
      path = builtins.elemAt parts 1;
    in
    if parts == null then
      if isMirror url then throw "${caller}: malformed mirror URL '${url}'" else [ url ]
    else if !(mirrors ? ${site}) then
      throw "${caller}: unknown mirror site '${site}' in '${url}'"
    else
      builtins.filter fetchable (map (host: host + path) mirrors.${site});
in
{
  inherit isMirror expand;
}
