#!/usr/bin/env bash
# Write the third-party notices a release archive carries: the license of
# every Hackage package linked into its executables, and of the C libraries
# and C sources GHC and those packages build into them.
#
# The packages come from the build plan, so the list is what the build used:
# every package the two executables depend on through libraries, each at the
# version the plan names.  A package's license files are read from its own
# tarball, fetched from Hackage and held to the hash the plan records, which
# the plan has for every package it builds.  A package GHC ships has no hash
# in the plan: it is read from Hackage at that version, or, where Hackage has
# none, from GHC's source tree at the release's tag.
#
# What GHC links in is read from the package database of the GHC that built
# the executables, not assumed from the operating system.  GMP is linked in
# statically where ghc-internal names no gmp library to link, and then the
# licenses of GMP and the source offer the Lesser General Public License asks
# for are written (third-party/gmp.txt).  libffi is bundled where rts has a
# Cffi library of its own, and then its license is written
# (third-party/libffi.txt).  Those texts, and the notices of the C sources of
# the packages GHC ships, describe what one GHC release bundles
# (third-party/ghc-bundled.env), and the script refuses a build by another.
# On Windows the MinGW-w64 runtime's license is read from the GHC
# installation.
#
# A few packages compile C sources whose notices are in the headers of those
# sources and not in a license file of the package.  Each is a static text
# under third-party/c-sources, read from the version of the package it names,
# and written whenever the package is in the plan: whether the linker keeps
# an object of a package varies with the platform, so every notice is kept.
# A package at another version fails the run, since a version nobody has read
# may carry other notices.
#
# Usage: .github/executables/third-party-notices.sh PLAN DEST
#   PLAN   the plan.json of the build of the executables, which cabal writes
#          to dist-newstyle/cache
#   DEST   the file to write
# Needs curl, jq, tar and GHC's ghc-pkg, and sha256sum or shasum.  Portable
# to bash 3.2, which is what macOS ships.
set -euo pipefail

if [ "$#" -ne 2 ]; then
  echo "usage: $0 PLAN DEST" >&2
  exit 2
fi
plan=$1
dest=$2
texts=$(cd "$(dirname "$0")" && pwd)/third-party

readonly HACKAGE=https://hackage.haskell.org/package
readonly GHC_SOURCE=https://raw.githubusercontent.com/ghc/ghc
readonly RULE='================================================================================'
# BUNDLED_GHC_VERSION, the GHC release the texts for what it bundles
# describe, and the pin of the GMP source it builds.
# shellcheck source-path=SCRIPTDIR source=third-party/ghc-bundled.env
. "$texts/ghc-bundled.env"

# The packages the executables are linked from, one line each: name, version,
# whether the plan built it ("configured") or GHC ships it ("pre-existing"),
# and the hash of its tarball, empty for one GHC ships.  The closure follows
# libraries alone, since a build tool is not linked, and leaves out nova-nix.
# A package the plan builds whole, as one unit for all its components (a
# Custom or Hooks build type), lists its dependencies under the components
# instead of on the unit.  A unit with neither, or a built package with no
# hash, fails the run rather than being read unverified.
# The $ names are jq's variables, not the shell's.
# shellcheck disable=SC2016
readonly PACKAGES='
  def dependencies:
    if has("depends") then .depends
    elif has("components") then [.components | to_entries[] | select(.key | test("^lib(:|$)")) | .value.depends[]?]
    else error("the plan lists no dependencies for " + .id) end;
  (.["install-plan"] | map({key: .id, value: .}) | from_entries) as $units
  | [.["install-plan"][]
     | select(.["pkg-name"] == "nova-nix" and (.["component-name"] | IN("exe:nova-nix", "exe:nova-nix-sandbox")))
     | .id] as $roots
  | { seen: {}, todo: $roots }
  | until(.todo == [];
      .todo[0] as $id
      | .todo |= .[1:]
      | if .seen[$id] then . else .seen[$id] = true | .todo += ($units[$id] | dependencies) end)
  | [.seen | keys[] | $units[.] | select(.["pkg-name"] != "nova-nix")]
  | unique_by(.["pkg-name"] + "-" + .["pkg-version"])[]
  | [.["pkg-name"], .["pkg-version"], .type,
     (if .type == "configured" then (.["pkg-src-sha256"] // error("the plan has no source hash for " + .id)) else "" end)]
  | @tsv'

# What a filter of jq's gives for the plan, without the carriage returns a
# Windows jq may end its lines with.
from_plan() {
  jq -r "$1" "$plan" | tr -d '\r'
}

os=$(from_plan '.os')
ghc_version=$(from_plan '.["compiler-id"] | ltrimstr("ghc-")')
version=$(from_plan '[.["install-plan"][] | select(.["pkg-name"] == "nova-nix") | .["pkg-version"]] | first')
packages=$(from_plan "$PACKAGES")
if [ -z "$packages" ]; then
  echo "::error::$plan names no package the executables are linked from" >&2
  exit 1
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/src"

sha256() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1"
  else
    shasum -a 256 "$1"
  fi | cut -d' ' -f1
}

# status URL FILE: the file at the URL is FILE, and the HTTP status is
# printed.
status() {
  curl --silent --show-error --location --retry 8 --retry-all-errors --output "$2" --write-out '%{http_code}' "$1"
}

# unpack NAME VERSION KIND HASH: the package's sources, in
# $work/src/NAME-VERSION.  Fails, with nothing unpacked, for a package GHC
# ships that Hackage has no tarball of at that version.
unpack() {
  local id=$1-$2 tarball code
  tarball=$work/$id.tar.gz
  code=$(status "$HACKAGE/$id/$id.tar.gz" "$tarball")
  if [ "$code" = 404 ] && [ "$3" = pre-existing ]; then
    return 1
  fi
  if [ "$code" != 200 ]; then
    echo "::error::hackage.haskell.org answered $code for $id" >&2
    exit 1
  fi
  if [ -n "$4" ] && [ "$(sha256 "$tarball")" != "$4" ]; then
    echo "::error::the tarball of $id is not the one the plan built from" >&2
    exit 1
  fi
  # The caller runs this in an if condition, where set -e is off, so a tar
  # that fails ends the script here.
  tar -xzf "$tarball" -C "$work/src" || exit 1
}

# license_files DIR: the license files under DIR, as paths within it.
license_files() {
  (cd "$1" && find . -type f \( -iname 'LICENSE*' -o -iname 'LICENCE*' -o -iname 'COPYING*' -o -iname 'NOTICE*' -o -iname 'UNLICENSE*' \) ! -path '*/test/*' ! -path '*/tests/*') \
    | sed 's|^\./||' | LC_ALL=C sort
}

# heading TITLE: a title between rules.
heading() {
  printf '%s\n%s\n%s\n\n' "$RULE" "$1" "$RULE"
}

# text TITLE FILE: a license text under a line that names it.
text() {
  printf -- '--- %s ---\n\n' "$1"
  cat "$2"
  printf '\n'
}

# ghc_license NAME FILE: the license of a library GHC ships, which is the
# library's own file in GHC's source tree or, for the runtime system, which
# has none of its own, the license of GHC.  Only an answer that a file is not
# there leads to the next: taking any failure for that would give a library
# GHC's license in place of its own.
ghc_license() {
  local path code
  for path in "libraries/$1/LICENSE" LICENSE; do
    code=$(status "$GHC_SOURCE/ghc-$ghc_version-release/$path" "$2")
    case $code in
      200) return 0 ;;
      404) ;;
      *)
        echo "::error::GitHub answered $code for $path of GHC's source tree at ghc-$ghc_version-release" >&2
        exit 1
        ;;
    esac
  done
  echo "::error::GHC's source tree at ghc-$ghc_version-release has no license for $1" >&2
  exit 1
}

# package NAME VERSION KIND HASH: a package's license files, or GHC's license
# for a library GHC ships that Hackage lacks.
package() {
  local id=$1-$2 dir file license listed
  heading "$id"
  if unpack "$@"; then
    dir=$work/src/$id
    # The license field of the .cabal file, which it may write on the line
    # after the name.
    license=$(awk '
      { sub(/\r$/, "") }
      tolower($1) == "license:" { value = $0; sub(/^[^:]*:[ \t]*/, "", value); if (value != "") { print value; exit } wanted = 1; next }
      wanted && NF { sub(/^[ \t]+/, ""); print; exit }' "$dir/$1.cabal")
    echo "Source: $HACKAGE/$id"
    echo "License: ${license:-unstated}"
    echo
    listed=$(license_files "$dir")
    if [ -z "$listed" ]; then
      echo "::error::$id has no license file" >&2
      exit 1
    fi
    while IFS= read -r file; do
      text "$file" "$dir/$file"
    done <<<"$listed"
  else
    echo "Shipped with GHC $ghc_version, under GHC's license"
    echo
    ghc_license "$1" "$work/ghc-license"
    text "LICENSE, from GHC's source tree at ghc-$ghc_version-release" "$work/ghc-license"
  fi
}

# ghc_pkg_field PACKAGE FIELD: a field of a package of the GHC the plan was
# made for, from that GHC's global package database.
ghc_pkg_field() {
  ghc-pkg --global-package-db "$(ghc --print-global-package-db | tr -d '\r')" field "$1" "$2" --simple-output | tr -d '\r'
}

# has_word GLOB WORDS: a word of WORDS matches the pattern.
has_word() {
  local word
  for word in $2; do
    # shellcheck disable=SC2254
    case $word in
      $1) return 0 ;;
    esac
  done
  return 1
}

# bundled_library WHAT: the texts for a library GHC bundles describe the GHC
# release this script knows them for.
bundled_library() {
  if [ "$ghc_version" != "$BUNDLED_GHC_VERSION" ]; then
    echo "::error::the texts for $1 describe what GHC $BUNDLED_GHC_VERSION bundles, and this build used GHC $ghc_version: check what it bundles and update third-party/" >&2
    exit 1
  fi
}

# gmp_notice: GMP's licenses and the source offer for a statically linked
# GMP.  The file offered, its name and the version in it come from the pin in
# ghc-bundled.env, which is the release workflow's too.
gmp_notice() {
  local asset gmp_version file
  bundled_library GMP
  asset=${GMP_SOURCE_URL##*/}
  gmp_version=${asset#gmp-}
  gmp_version=${gmp_version%%-*}
  sed -e "s|@GHC_VERSION@|$ghc_version|g" -e "s|@NOVA_NIX_TAG@|v$version|g" \
    -e "s|@GMP_VERSION@|$gmp_version|g" -e "s|@GMP_ASSET@|$asset|g" \
    -e "s|@GMP_URL@|$GMP_SOURCE_URL|g" "$texts/gmp.txt"
  echo
  for file in LGPL-3.0 GPL-3.0 GPL-2.0; do
    text "$file" "$texts/$file.txt"
  done
}

# mingw_notice: the license of the MinGW-w64 runtime, read from the GHC
# installation that linked it.  GHC prints its library directory with
# backslashes on Windows, so it is written with slashes, which Git Bash's
# tools read as directories.
mingw_notice() {
  local libdir file
  libdir=$(ghc --print-libdir | tr -d '\r')
  libdir=${libdir//\\//}
  file=$(dirname "$libdir")/mingw/share/licenses/crt/COPYING.MinGW-w64-runtime.txt
  if [ ! -f "$file" ]; then
    echo "::error::GHC's installation has no $file" >&2
    exit 1
  fi
  cat "$texts/mingw-w64.txt"
  echo
  text "COPYING.MinGW-w64-runtime.txt, from GHC's installation" "$file"
}

# runtime_notices: the libraries GHC links into every executable, as its
# package database says it does, and the runtime Windows executables carry.
runtime_notices() {
  local linked bundled
  linked=$(ghc_pkg_field ghc-internal extra-libraries)
  bundled=$(ghc_pkg_field rts hs-libraries)
  if ! has_word gmp "$linked"; then
    gmp_notice
    echo
  fi
  if has_word 'Cffi*' "$bundled"; then
    bundled_library libffi
    cat "$texts/libffi.txt"
    echo
  fi
  if [ "$os" = windows ]; then
    mingw_notice
    echo
  fi
}

# c_library PACKAGE: what a Haskell package carries the C sources of, if it
# carries a library's.
c_library() {
  case $1 in
    bzip2-clib) echo bzip2 ;;
    direct-sqlite) echo SQLite ;;
    xz-clib) echo liblzma ;;
    zlib-clib) echo zlib ;;
    zstd) echo Zstandard ;;
  esac
}

# c_library_notices: the packages of the closure that carry a C library, the
# library each carries, and where its license is.
c_library_notices() {
  local name rest library lines=''
  while IFS=$'\t' read -r name rest; do
    library=$(c_library "$name")
    if [ -n "$library" ]; then
      lines="$lines  $name carries $library
"
    fi
  done <<<"$packages"
  if [ -z "$lines" ]; then
    return 0
  fi
  echo "C libraries"
  echo "-----------"
  echo
  echo "These Haskell packages carry the C sources of a library, and list its license"
  echo "among their files below:"
  echo
  printf '%s' "$lines"
  case $lines in
    *"  direct-sqlite carries "*)
      echo
      echo "SQLite is in the public domain, as the notice in its source says"
      echo "(https://sqlite.org/copyright.html), so direct-sqlite's license file covers"
      echo "its Haskell binding alone."
      ;;
  esac
  echo
}

# c_source_notice PACKAGE: the version of PACKAGE that the files of
# third-party/c-sources were read from, then the names of the files, for a
# package that compiles C sources with notices of their own in the headers.
c_source_notice() {
  case $1 in
    crypton) echo '1.1.5 crypton' ;;
    hashable) echo '1.5.1.0 xxhash' ;;
    rts)
      # The relocation tables are compiled where GHC links ELF objects.
      if [ "$os" = linux ]; then
        echo '1.0.3 xxhash rts-elf-relocations'
      else
        echo '1.0.3 xxhash'
      fi
      ;;
    streaming-commons) echo '0.2.3.1 streaming-commons' ;;
    unix) echo '2.8.8.0 unix' ;;
    unix-time) echo '0.5.1 unix-time' ;;
  esac
}

# c_source_notices: the notices of the C sources the packages of the closure
# compile, each file once.  A package GHC ships carries the notices of the
# GHC release the texts describe, and a package at a version other than the
# one read fails the run.
c_source_notices() {
  local name package_version kind notice expected files file written=' ' introduced=no
  while IFS=$'\t' read -r name package_version kind _; do
    notice=$(c_source_notice "$name")
    if [ -z "$notice" ]; then
      continue
    fi
    read -r expected files <<<"$notice"
    if [ "$package_version" != "$expected" ]; then
      echo "::error::the notices of the C sources of $name were read at $expected, and the plan has $package_version: read its headers again and update third-party/c-sources" >&2
      exit 1
    fi
    if [ "$kind" = pre-existing ]; then
      bundled_library "the C sources of $name"
    fi
    for file in $files; do
      case $written in
        *" $file "*) continue ;;
      esac
      written="$written$file "
      if [ "$introduced" = no ]; then
        introduced=yes
        echo "C sources of Haskell packages"
        echo "-----------------------------"
        echo
        echo "These packages compile C sources whose notices are in the headers of those"
        echo "sources and not in a license file of the package, and follow here as the"
        echo "headers have them.  Which objects of a package the linker keeps varies with"
        echo "the platform, so a package's notices are given whenever it is in the build."
        echo
      fi
      cat "$texts/c-sources/$file.txt"
      echo
    done
  done <<<"$packages"
}

if [ "$(ghc --numeric-version | tr -d '\r')" != "$ghc_version" ]; then
  echo "::error::the GHC on the path is not the $ghc_version the plan was made for" >&2
  exit 1
fi

{
  echo "nova-nix $version: third-party notices"
  echo
  echo "nova-nix is licensed under the Apache License, Version 2.0 (LICENSE), and"
  echo "NOTICE lists the material it carries from other projects.  The executables"
  echo "in this archive also contain the software below, each under the license"
  echo "given with it."
  echo
  runtime_notices
  c_library_notices
  c_source_notices
  echo "Haskell packages"
  echo "----------------"
  echo
  while IFS=$'\t' read -r name package_version _; do
    echo "$name-$package_version"
  done <<<"$packages"
  echo
  while IFS=$'\t' read -r name package_version kind hash; do
    package "$name" "$package_version" "$kind" "$hash"
  done <<<"$packages"
} >"$work/notices"

cp "$work/notices" "$dest"
echo "the third-party notices are in $dest"
