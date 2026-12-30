{-# LANGUAGE LambdaCase #-}

-- | Flake references as upstream reads and writes them (flakeref.cc at
-- 2.36.0): an input and the subdirectory of its tree that holds the
-- flake, read from a URL-like string with an optional @#fragment@, from
-- attributes, and back to a string.
--
-- A string is read in upstream's order: first as a flake ID
-- (@nixpkgs\/branch#attr@), then as a URL, then as a path; but on Windows
-- one that starts with a drive is a path at once ('refSpelling').  There is no
-- directory here to read a relative path from: it is refused, as
-- @builtins.parseFlakeRef@ refuses one, or kept as it is where a flake gives
-- it for an input ('parseInputFlakeRef').  "Nix.Flake.Directory" reads a
-- reference against a directory, as a command does.
module Nix.Flake.Ref
  ( -- * References
    FlakeRef (..),

    -- * Reading and writing
    parseFlakeRefWithFragment,
    parseFlakeRef,
    parseInputFlakeRef,
    flakeRefFromAttrs,
    inputFlakeRefFromAttrs,
    flakeRefAttrs,
    flakeRefJson,
    flakeRefToString,
    canonicalFlakeRef,

    -- * How a reference is spelled
    RefSpelling (..),
    PathSpelling (..),
    refSpelling,
    pathSpellingUrl,
    flakeRefFromUrl,
    dirParam,

    -- * Paths a reference may have
    onDrive,
    quotedPath,
  )
where

import Control.Monad (guard, when)
import Control.Monad.Writer.Strict (tell)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, isHexDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Nix.ErrorText (escapedControls)
import Nix.Eval.CanonPath (driveDesignatorLength)
import Nix.Eval.Policy (PathRules (..), isDriveBytes)
import Nix.Fetch.Attrs (AttrValue (..), Attrs, maybeStrAttr)
import Nix.Fetch.FileUrl (isNetworkPath)
import Nix.Fetch.Input (Input (..), InputContext (..), Scheme (..), TreeRequirement (..), inputFromAttrs, inputFromUrl, inputToUrlString)
import Nix.Fetch.Url (Checked, Leniency (..), ParsedUrl (..), bytesToTextLossy, decodeQuery, emptyAuthority, isAbsoluteHostPath, parseUrl, pathToUrlPath, percentDecode, refuse, renderUrl, runChecked)
import Nix.Json (Json (..), utf8Text)

-- | A flake reference: the input that fetches the flake's tree, and the
-- directory in it that holds @flake.nix@, empty for its root.
data FlakeRef = FlakeRef
  { flakeInput :: !Input,
    flakeSubdir :: !ByteString
  }
  deriving (Eq, Show)

-- | Read a flake reference and its fragment, as upstream's
-- @parseFlakeRefWithFragment@ reads one given no base directory: as a
-- flake ID, else as a URL, else as an absolute path ('refSpelling').  A
-- string that is not a URL by the grammar is read as a path, and so is one
-- that starts with a drive on Windows; any other that is a URL but no input
-- is refused as the input refuses it.  A reference to a flake
-- must name a tree ('RequireTree', upstream's @isFlake@), so that a
-- plain @file:@ URL names a tarball; a search path entry's may name a
-- file ('AllowFile').
parseFlakeRefWithFragment :: InputContext -> TreeRequirement -> ByteString -> Checked (FlakeRef, ByteString)
parseFlakeRefWithFragment = parseReference RefuseRelative

-- | What a path that is not absolute is as a flake reference.
data RelativePath
  = -- | No reference: there is no directory to read it from.
    RefuseRelative
  | -- | A @path@ input that keeps it as it is, to be read from the
    -- directory of the flake that names it.
    KeepRelative
  deriving (Eq)

-- | 'parseFlakeRefWithFragment', given what a relative path is.
parseReference :: RelativePath -> InputContext -> TreeRequirement -> ByteString -> Checked (FlakeRef, ByteString)
parseReference relative ctx tree ref =
  refSpelling rules ref >>= \case
    SpelledUrl url -> do
      -- As the URL spells it, since the path made of the segments has one
      -- separator where the URL has two.
      when (keeps && urlScheme url == "path") $ fromFlake rules (BC.intercalate "/" (urlPath url))
      flakeRefFromUrl ctx tree url
    SpelledPath spelled
      | isAbsoluteHostPath rules (spelledPath spelled) -> flakeRefFromUrl ctx tree (pathSpellingUrl rules spelled)
      | keeps -> fromFlake rules (spelledPath spelled) *> flakeRefFromUrl ctx tree (pathSpellingUrl rules spelled) {urlAuthority = Nothing}
      | otherwise -> refuse ("flake reference '" <> bytesToTextLossy ref <> "' is not an absolute path")
  where
    rules = icPathRules ctx
    keeps = relative == KeepRelative

-- | Read a flake reference that has no fragment.
parseFlakeRef :: InputContext -> TreeRequirement -> ByteString -> Checked FlakeRef
parseFlakeRef = parseWithoutFragment RefuseRelative

-- | Read the reference a flake gives for an input of its own, which may
-- be a relative path: a @path@ input whose path is relative, to be read
-- from the flake's directory.
parseInputFlakeRef :: InputContext -> TreeRequirement -> ByteString -> Checked FlakeRef
parseInputFlakeRef = parseWithoutFragment KeepRelative

-- | 'parseReference' of a reference that has no fragment.
parseWithoutFragment :: RelativePath -> InputContext -> TreeRequirement -> ByteString -> Checked FlakeRef
parseWithoutFragment relative ctx tree ref = do
  (flakeRef, fragment) <- parseReference relative ctx tree ref
  if BS.null fragment
    then pure flakeRef
    else refuse ("unexpected fragment '" <> bytesToTextLossy fragment <> "' in flake reference '" <> bytesToTextLossy ref <> "'")

-- | A flake reference from a URL: its @dir@ parameter the subdirectory,
-- and its fragment returned beside it.
flakeRefFromUrl :: InputContext -> TreeRequirement -> ParsedUrl -> Checked (FlakeRef, ByteString)
flakeRefFromUrl ctx tree url = do
  let subdir = Map.findWithDefault BS.empty dirParam (urlQuery url)
  input <- inputFromUrl ctx tree url {urlQuery = Map.delete dirParam (urlQuery url), urlFragment = BS.empty}
  pure (FlakeRef input subdir, urlFragment url)

-- | What a flake reference's text is, before it is read as an input.
data RefSpelling
  = -- | A URL, or a flake ID as the @flake:@ URL it abbreviates.
    SpelledUrl !ParsedUrl
  | SpelledPath !PathSpelling
  deriving (Eq, Show)

-- | A path as a reference spells one, absolute or not, with its query and
-- its fragment decoded.
data PathSpelling = PathSpelling
  { spelledPath :: !ByteString,
    spelledQuery :: !(Map ByteString ByteString),
    spelledFragment :: !ByteString
  }
  deriving (Eq, Show)

-- | Which of the forms a reference is in: a flake ID, else a URL, else a
-- path.  A path is what comes before the first @?@ or @#@, its query what
-- follows up to the next @#@, read leniently, and its fragment the rest.
--
-- On Windows a reference that starts with a drive is a path, however its
-- separators are written.  The grammar of a URL reads @C:\/w@ and @C:sub@ as
-- one of the scheme @C@, but no input has a scheme of one letter.
refSpelling :: PathRules -> ByteString -> Checked RefSpelling
refSpelling rules ref
  | rules == WindowsPaths, isDriveBytes (BS.take driveDesignatorLength ref) = SpelledPath <$> pathSpelling
  | Just (idPart, fragment) <- flakeIdParts ref = SpelledUrl . ParsedUrl "flake" Nothing (BC.split '/' idPart) Map.empty <$> percentDecode fragment
  | otherwise = do
      let (asUrl, warnings) = runChecked (parseUrl Lenient ref)
      tell warnings
      either (const (SpelledPath <$> pathSpelling)) (pure . SpelledUrl) asUrl
  where
    pathSpelling = do
      let (path, afterPath) = BC.break (`elem` ("?#" :: String)) ref
          (queryPart, fragmentPart) = case BC.stripPrefix "?" afterPath of
            Just afterMark -> BC.break (== '#') afterMark
            Nothing -> (BS.empty, afterPath)
          fragment = BS.drop 1 fragmentPart
      -- The fragment is @.*@ in upstream's pattern, which matches no line
      -- break.
      when (BC.any (`elem` ("\n\r" :: String)) fragment) $
        refuse ("invalid flakeref '" <> bytesToTextLossy ref <> "'")
      PathSpelling path <$> decodeQuery Lenient queryPart <*> percentDecode fragment

-- | The @path:@ URL a path stands for.
pathSpellingUrl :: PathRules -> PathSpelling -> ParsedUrl
pathSpellingUrl rules (PathSpelling path query fragment) = ParsedUrl "path" (Just emptyAuthority) (pathToUrlPath rules path) query fragment

-- | A flake ID reference's ID and ref or revision, and its fragment
-- still encoded, when the whole string is one: upstream's pattern of a
-- flake ID, then a @\/@ and a ref or revision, then a @#@ and a fragment.
-- A ref's characters include @\/@, so a ref followed by a revision reads
-- as one ref here as in upstream's pattern; the input splits them.
flakeIdParts :: ByteString -> Maybe (ByteString, ByteString)
flakeIdParts ref = do
  let (idPart, fragmentPart) = BC.break (== '#') ref
      (flakeId, afterId) = BC.break (== '/') idPart
  guard (isFlakeIdText flakeId)
  guard (BS.null afterId || maybe False matchesRef (BC.stripPrefix "/" afterId))
  fragment <- case BC.stripPrefix "#" fragmentPart of
    Nothing -> Just BS.empty
    Just encoded | validFragment encoded -> Just encoded
    _ -> Nothing
  pure (idPart, fragment)
  where
    isFlakeIdText s = case BC.uncons s of
      Just (first, rest) -> isLetter first && BC.all (\c -> isLetter c || isDigit c || c == '_' || c == '-') rest
      Nothing -> False
    matchesRef s = case BC.uncons s of
      Just (first, rest) -> (isLetter first || isDigit first || first == '@') && BC.all (\c -> isLetter c || isDigit c || c `elem` ("_./@+-" :: String)) rest
      Nothing -> False
    isLetter c = isAsciiLower c || isAsciiUpper c
    validFragment s = case BC.uncons s of
      Nothing -> True
      Just ('%', rest) -> case BC.unpack (BC.take 2 rest) of
        [hi, lo] | isHexDigit hi && isHexDigit lo -> validFragment (BS.drop 2 rest)
        _ -> False
      Just (c, rest) -> fragmentChar c && validFragment rest
    fragmentChar c =
      isLetter c || isDigit c || c `elem` ("-._~" :: String) || c `elem` ("!$&'\"()*+,;=" :: String) || c `elem` (":@/? ^" :: String)

-- | Refuse, on Windows, a path that a flake cannot give for an input: one that
-- is not on a drive ('onDrive'), and one that names a drive and no root, as
-- @C:sub@ does, since it starts at a directory of that drive that is not known
-- here.
fromFlake :: PathRules -> ByteString -> Checked ()
fromFlake rules path = do
  onDrive rules path
  when (rules == WindowsPaths && isDriveBytes drive && not (isAbsoluteHostPath rules path)) $
    refuse ("path " <> quotedPath path <> " is relative to drive " <> bytesToTextLossy drive <> ", and an input's path must be absolute or relative to the flake")
  where
    drive = BS.take driveDesignatorLength path

-- | Refuse, on Windows, what starts as the path of a network share or a device
-- does, with two separators.  With one of them lost it would name another
-- place, on a drive.
onDrive :: PathRules -> ByteString -> Checked ()
onDrive rules path =
  when (rules == WindowsPaths && isNetworkPath path) $
    refuse (quotedPath path <> " names a network share or a device, and a flake's path must be on a drive")

-- | A path as a message quotes one.
quotedPath :: ByteString -> Text
quotedPath path = "\"" <> escapedControls (bytesToTextLossy path) <> "\""

-- | A flake reference from attributes, as upstream's @FlakeRef::fromAttrs@
-- reads them: @dir@ the subdirectory, the rest the input's.
flakeRefFromAttrs :: InputContext -> Attrs -> Checked FlakeRef
flakeRefFromAttrs ctx attrs = do
  subdir <- maybeStrAttr dirKey attrs
  input <- inputFromAttrs ctx (Map.delete dirKey attrs)
  pure (FlakeRef input (fromMaybe BS.empty subdir))

-- | 'flakeRefFromAttrs' for what a flake, or a lock file, gives for an input: a
-- path is held to what a flake can give ('fromFlake'), as 'parseInputFlakeRef'
-- holds one that is written as text.
inputFlakeRefFromAttrs :: InputContext -> Attrs -> Checked FlakeRef
inputFlakeRefFromAttrs ctx attrs = do
  ref <- flakeRefFromAttrs ctx attrs
  case flakeInput ref of
    Input (Just SchemePath) given | Just (AttrString path) <- Map.lookup "path" given -> fromFlake (icPathRules ctx) path
    _ -> pure ()
  pure ref

-- | A flake reference's attributes, the input's with @dir@ beside them
-- for a subdirectory, an attribute the input has already keeping its
-- value.
flakeRefAttrs :: FlakeRef -> Attrs
flakeRefAttrs (FlakeRef input subdir)
  | BS.null subdir = inputAttrs input
  | otherwise = Map.insertWith (\_ held -> held) dirKey (AttrString subdir) (inputAttrs input)

-- | A flake reference's attributes as JSON, as a lock file and a command
-- write them.  A string that is not UTF-8 is refused, as JSON has no way to
-- write it.
flakeRefJson :: FlakeRef -> Either Text Json
flakeRefJson = fmap JsonObject . traverse attrJson . flakeRefAttrs
  where
    attrJson value = case value of
      AttrString s -> JsonString <$> utf8Text s
      AttrInt n -> Right (JsonInt (toInteger n))
      AttrBool b -> Right (JsonBool b)

-- | A flake reference as its URL, with @dir@ for a subdirectory.
flakeRefToString :: InputContext -> FlakeRef -> Checked ByteString
flakeRefToString ctx (FlakeRef input subdir) =
  inputToUrlString ctx [(dirParam, subdir) | not (BS.null subdir)] input

-- | A reference as two are compared to tell whether a flake still gives the
-- one an entry of its lock file was made from: its URL, where it has one, as
-- it is written back from being read, and without a @dir@ parameter that says
-- what the reference's subdirectory does, which older versions of upstream
-- left there.
canonicalFlakeRef :: FlakeRef -> FlakeRef
canonicalFlakeRef ref@(FlakeRef input subdir) = case Map.lookup urlKey (inputAttrs input) of
  Just (AttrString url)
    | (Right parsed, _) <- runChecked (parseUrl Lenient url) ->
        ref {flakeInput = input {inputAttrs = Map.insert urlKey (AttrString (renderUrl parsed {urlQuery = withoutDir (urlQuery parsed)})) (inputAttrs input)}}
  _ -> ref
  where
    withoutDir query
      | not (BS.null subdir) && Map.lookup dirParam query == Just subdir = Map.delete dirParam query
      | otherwise = query

-- | The attribute holding an input's URL.
urlKey :: Text
urlKey = "url"

-- | The attribute naming a flake's subdirectory.
dirKey :: Text
dirKey = "dir"

-- | The URL parameter naming a flake's subdirectory.
dirParam :: ByteString
dirParam = "dir"
