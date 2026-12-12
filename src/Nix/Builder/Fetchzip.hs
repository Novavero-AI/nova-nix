-- | __builtin:fetchzip__ - the name and the tree rules of the builtin that
-- downloads an archive and unpacks it into the store.
--
-- == Why this is a builtin
--
-- nixpkgs' @fetchzip@ is @fetchurl@ with a @postFetch@ script: it
-- downloads the archive, unpacks it with @unzip@ or @tar@, strips the root
-- and hashes the resulting tree.  The Windows package set has no @stdenv@
-- to run that script in until the ladder has built one, and
-- @builtin:fetchurl@ restores only a NAR.  So the unpacking runs in
-- nova-nix's own process, as "Nix.Builder.Unpack" does for archives
-- already in the store, and the fetcher is one fixed-output derivation
-- with no inputs.  It has no upstream counterpart.  Its run, which shares
-- its downloads and hash checks with @builtin:fetchurl@, is in
-- "Nix.Builder"; this module holds what needs no I/O.
--
-- == Derivation interface
--
-- * @urls@, or @url@ - the archive's URLs, tried in order as
--   @builtin:fetchurl@ tries its own.
-- * @stripRoot@ - @1@ makes the archive's one top-level entry the
--   output, a file as the one file of a directory ('rootedTree'); anything
--   else, or no attribute, keeps the archive's top as it is.
-- * @out@ - the unpacked tree, fixed by a recursive hash of its NAR.
--
-- The archive's format is read from its bytes: gzip, bzip2, xz or zstd
-- compressed tar, plain tar, and zip.
--
-- == Against nixpkgs' @fetchzip@
--
-- The archive is downloaded to a file, and a zip in it is read through its
-- central directory, as @unzip@ reads it, whatever the URL ends in.  So
-- the end record is looked for in the archive's last 66000 bytes, where
-- @builtins.fetchTarball@ looks in the last 16 KiB; an entry is executable
-- by the owner-execute bit of the Unix mode that an archive written by Unix,
-- VMS, Atari, QDOS, Acorn, BeOS, Tandem or AtheOS holds, and by no bit of an
-- MS-DOS one; an entry is a directory when its name ends in a slash and
-- not otherwise, and a symbolic link when its mode says so, its contents
-- are not empty and a system that makes links (Unix, VMS, Atari, BeOS or
-- AtheOS) wrote it; and a name ends at its first NUL.  Like @unzip@, the
-- unpacking reads an entry stored, deflated or compressed by bzip2, which
-- nixpkgs builds @unzip@ with, takes an entry's checksum and sizes from
-- its local header as they are, or from the central directory when the
-- header says they follow the data, and checks a compressed entry by its
-- checksum alone; @builtins.fetchTarball@ also reads xz and zstd entries,
-- takes the directory's checksum and sizes for any the header leaves out,
-- and holds a compressed entry's sizes too.  The root is made as the
-- @postFetch@ script makes it, with the same refusal.  So the tree of an
-- archive that @unzip@ extracts without a warning is the tree nixpkgs
-- makes, with these exceptions:
--
-- * A @..@ component of a name is resolved inside the tree, as a tar sink
--   resolves one, where @unzip@ drops it: @a\/..\/..\/b@ is @b@ here and
--   @a\/b@ there.  A leading @..\/@ is dropped by both.
-- * @unzip@ warns and exits 1, which fails nixpkgs' unpack, on an absolute
--   name, a name with only backslashes and a name that repeats an earlier
--   entry's.  Here the slash is stripped, the backslashes are read as
--   slashes and the last entry wins, so these archives unpack.
-- * An archive, zip or tar, whose only entry is a symbolic link is refused
--   when the root is stripped ('rootedTree').
-- * A zip whose parts overlap is refused in @unzip@'s words, as @unzip@
--   refuses a possible zip bomb.  The parts are the central directory, the
--   end record with its comment, the Zip64 locator and Zip64 end record
--   when the directory is read from a Zip64 end record, and each entry's
--   local header with its compressed data.  Every archive @unzip@ refuses
--   for overlapping parts is refused here, apart from overlaps involving a
--   data descriptor, which are not counted: nixpkgs' @unzip@ sizes a
--   descriptor in a way that raises false alarms on archives from Java's
--   zip library, which sets the Zip64 flag wrongly, and on archives that
--   mix Zip64 and plain entries.  Nor is a Zip64 end record that @unzip@
--   accepts on checks of its own and nova-nix does not: its locator and
--   record are parts to @unzip@ and no part here.  Some crafted archives
--   that @unzip@ extracts are refused here: a directory entry's header and
--   data are a part here, where @unzip@ only checks where a directory
--   entry starts, a deflated entry's part runs to its compressed size,
--   where @unzip@'s ends with the stream, and two central directory
--   entries for one local header are refused whatever they name.
-- * Names are bytes as the archive spells them; how @unzip@ reads a name
--   with bytes above 127 depends on its locale and the archive's UTF-8
--   flag, which is not reproduced, and @unzip@ drops the control bytes of a
--   name, which are kept here.
-- * The mode of an Amiga archive's entry, which @unzip@ builds from the
--   protection bits, and of a THEOS archive's, are not read: such an entry
--   is a file that is not executable.  Nor is the ASI Unix extra field,
--   which gives @unzip@ the mode of a Unix-family entry whose attributes
--   hold none.
-- * An MS-DOS archive whose attributes' high half holds a symbolic link's
--   mode, as PKZip for Unix writes one, is a link to @unzip@ when the
--   mode's owner permissions agree with the DOS attribute bits, and a
--   regular file here.
-- * A tar archive is read as @builtins.fetchTarball@ reads one, by
--   libarchive's rules and not as the @tar@ nixpkgs runs does, and the
--   format of an archive comes from its bytes, where nixpkgs' comes from
--   its file name.
module Nix.Builder.Fetchzip
  ( -- * Builder name
    builtinFetchzipBuilder,

    -- * Derivation environment keys
    envStripRoot,

    -- * Derivation attributes
    attrIsTrue,

    -- * The output's root
    Root (..),
    rootFor,
    rootedTree,

    -- * Failures
    unpackFailure,
  )
where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Nix.ErrorText (traceMarker)
import Nix.Fetch.Archive (FetchFailure (..))
import Nix.Fetch.Tree (Tree (..))

-- | The magic builder string for the built-in archive fetcher.  A
-- derivation with this builder is not executed as a process: the builder
-- downloads its URLs and unpacks the archive into @$out@.  Bytes,
-- matching the 'Nix.Derivation.drvBuilder' field it is compared against.
builtinFetchzipBuilder :: ByteString
builtinFetchzipBuilder = "builtin:fetchzip"

-- | Derivation environment key that says whether the archive's one
-- top-level entry is the output.
envStripRoot :: Text
envStripRoot = "stripRoot"

-- | The value a derivation attribute set to @true@ has in the
-- environment, and the one upstream's @builtin:fetchurl@ compares
-- @unpack@ and @executable@ with.
envTrue :: ByteString
envTrue = "1"

-- | Whether a derivation attribute is true as upstream's
-- @builtin:fetchurl@ reads one: its value is exactly @1@, which is how an
-- attribute set to true reads in the environment, and anything else, an
-- absent attribute included, is false.
attrIsTrue :: Text -> Map Text ByteString -> Bool
attrIsTrue key env = Map.lookup key env == Just envTrue

-- | What the output's root is.
data Root
  = -- | The archive's one top-level entry.
    StripRoot
  | -- | The archive's top as it is, whatever it holds.
    KeepRoot
  deriving (Eq, Show)

-- | The root a derivation's environment asks for: 'StripRoot' when
-- 'envStripRoot' is true ('attrIsTrue'), and otherwise 'KeepRoot'.
rootFor :: Map Text ByteString -> Root
rootFor env
  | attrIsTrue envStripRoot env = StripRoot
  | otherwise = KeepRoot

-- | The tree a root makes of an unpacked archive's top, which is a
-- directory.  'KeepRoot' is the top itself.  'StripRoot' is what
-- nixpkgs' @fetchzip@ makes of it with @stripRoot@ true: when the top
-- holds exactly one entry, a directory is the output and a file is the
-- one file of a directory made for it.  Any other top, none at all or
-- several entries, is refused in nixpkgs' words, and so is a single
-- symbolic link: the script tests it with @-f@, which follows it, so what
-- it makes of the link, the link itself or a directory holding it,
-- depends on what its target is on the machine that runs it, which is no
-- input of the derivation.
rootedTree :: Root -> Tree blob -> Either Text (Tree blob)
rootedTree root top = case (root, top) of
  (KeepRoot, _) -> Right top
  (StripRoot, TreeDirectory entries)
    | [(name, only)] <- Map.toList entries -> placed name only
  _ -> Left singleEntryRefusal
  where
    placed name only = case only of
      TreeFile _ _ -> Right (TreeDirectory (Map.singleton name only))
      TreeSymlink _ -> Left singleSymlinkRefusal
      TreeDirectory _ -> Right only

-- | Why a top that is not one entry is refused: nixpkgs' error and its
-- hint, which name the @fetchzip@ argument that keeps the top.
singleEntryRefusal :: Text
singleEntryRefusal =
  "error: zip file must contain a single file or directory.\n\
  \hint: Pass stripRoot=false; to fetchzip to assume flat list of files."

-- | Why a top that is one symbolic link is refused.
singleSymlinkRefusal :: Text
singleSymlinkRefusal =
  "error: zip file's only entry is a symbolic link, which fetchzip does not take as the output.\n\
  \hint: Pass stripRoot=false; to fetchzip to keep the link in a directory."

-- | Why unpacking the archive a URL served failed, as one message that
-- names the URL, as the failure of a download names it.  A failure with
-- lines of context gives them after the URL, outermost first, each on a
-- line of its own that starts with an ellipsis and a space, and its message
-- after them.
unpackFailure :: Text -> FetchFailure -> Text
unpackFailure url (FetchFailure traces message) = case traces of
  [] -> headline <> " " <> message
  _ -> T.intercalate "\n" (headline : map (traceMarker <>) traces ++ [message])
  where
    headline = "unpacking " <> url <> ":"
