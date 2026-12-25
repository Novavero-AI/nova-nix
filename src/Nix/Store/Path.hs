-- | Nix store path types and computation.
--
-- == The Nix store model
--
-- The Nix store is a flat directory of immutable, content-addressed
-- packages.  Every entry looks like:
--
-- @\/nix\/store\/\<hash\>-\<name\>@
--
-- On Windows, this becomes:
--
-- @C:\\nix\\store\\\<hash\>-\<name\>@
--
-- The store is IMMUTABLE.  Once a path is registered, it never changes.
-- Each path's files and directories are made read-only as the path is
-- added ("Nix.Store.Metadata"); the store directory itself stays
-- writable, so paths can be added and removed.  This immutability is
-- what enables:
--
-- * Atomic upgrades (install new version, switch symlink, done)
-- * Rollbacks (old version still in store, just switch symlink back)
-- * Concurrent installs (no file conflicts - different hashes = different dirs)
-- * Garbage collection (delete unreferenced paths, everything else stays)
-- * Binary substitution (if hash matches, the build output is identical)
--
-- == References
--
-- A store path can REFERENCE other store paths.  For example, a compiled
-- binary references its shared libraries, its interpreter, etc.  Nix
-- scans the output for store path strings to discover these references
-- automatically.  The reference graph is what the garbage collector
-- follows - anything reachable from a GC root is kept.
module Nix.Store.Path
  ( -- * Store directory
    StoreDir (..),
    defaultStoreDir,
    defaultStoreDirText,
    platformStoreDir,
    windowsStoreDir,
    canonicalStoreDirOn,

    -- * Store paths
    StorePath (spHash, spName),
    StoreWriteMode (..),
    storePathToFilePath,
    storePathToText,
    storePathBasename,
    isCanonicalStoreText,
    isInStoreText,
    storeTextToFilePath,
    qualifyPathText,
    storeDirDrive,
    isAsciiLetter,
    parseStorePath,
    parseStorePathPrefix,
    parseStorePathBaseName,
    storePathFromBaseName,
    storePathFromText,

    -- * Name validation
    StorePathNameError (..),
    StorePathNameReason (..),
    checkStorePathName,
    validStorePathName,
    storePathNameErrorText,
    storePathNameReasonText,
    storePathNameUpstreamText,
    BadStorePath (..),
    badStorePathText,

    -- * Constants
    storePathHashLen,
    isNixBase32Char,
    nix32DigitValue,

    -- * Hash parts in bytes
    hashPartsIn,
    HashPartSearch,
    newHashPartSearch,
    searchHashParts,
    hashPartsFound,
  )
where

import qualified Data.ByteString as BS
import Data.ByteString.Internal (w2c)
import Data.Char (chr, isAscii, isAsciiLower, isAsciiUpper, isDigit, ord, toUpper)
import Data.List (elemIndex, intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word8)
import Nix.Host (Host (..))
import Nix.Store.Path.Internal (StorePath (..))
import System.FilePath (isPathSeparator, (</>))
import qualified System.FilePath.Posix as Posix
import qualified System.FilePath.Windows as Windows
import qualified System.Info

-- | The base directory of the Nix store.
newtype StoreDir = StoreDir {unStoreDir :: FilePath}
  deriving (Eq, Show)

-- | Default store directory on Unix: @\/nix\/store@.
defaultStoreDir :: StoreDir
defaultStoreDir = StoreDir "/nix/store"

-- | Default store directory as 'Text', for use in the evaluator.
defaultStoreDirText :: Text
defaultStoreDirText = T.pack (unStoreDir defaultStoreDir)

-- | Platform-appropriate store directory.
-- Returns @C:\\nix\\store@ on Windows, @\/nix\/store@ on Unix.
-- Use this for filesystem operations and operator-facing output.
-- Use 'defaultStoreDir' for identity - hashing, ATerm text, and every
-- eval-visible store-path string (including @builtins.storeDir@).
platformStoreDir :: StoreDir
platformStoreDir = case System.Info.os of
  "mingw32" -> windowsStoreDir
  _ -> defaultStoreDir

-- | Default store directory on Windows: @C:\\nix\\store@.
windowsStoreDir :: StoreDir
windowsStoreDir = StoreDir "C:\\nix\\store"

-- | The spelling a store directory is keyed by, given the directory as an
-- absolute path, under a host's path rules, which are an argument so that
-- both hosts' are computed, and tested, on any host.  The path's root is
-- kept as spelled, its separators written as the host writes them, and
-- only the names after it collapse: repeated and trailing separators go,
-- @.@ goes, and @..@ takes off the name before it, or nothing at the
-- root, so no path climbs above its root.  Symlinks are not read.
--
-- The root of a 'PosixHost' path is @\/@, however many separators lead it.
-- The root of a 'WindowsHost' path is its volume: a drive (@C:\\@), a
-- share (@\\\\server\\share\\@), or a volume behind the verbatim or the
-- device prefix (@\\\\?\\C:\\@, @\\\\.\\C:\\@, @\\\\?\\UNC\\server\\share\\@).  A
-- path with no root collapses as a relative path whose leading @..@ drop.
canonicalStoreDirOn :: Host -> StoreDir -> StoreDir
canonicalStoreDirOn host (StoreDir path) = StoreDir (root <> intercalate [separator] (collapseNames names))
  where
    (root, names) = case host of
      PosixHost -> splitPosixRoot path
      WindowsHost -> splitWindowsRoot path
    separator = case host of
      PosixHost -> Posix.pathSeparator
      WindowsHost -> Windows.pathSeparator

-- | The root of an absolute POSIX path, @\/@ however many separators lead
-- it, and the names after it.
splitPosixRoot :: FilePath -> (FilePath, [FilePath])
splitPosixRoot path = (take 1 leading, namesOf Posix.isPathSeparator below)
  where
    (leading, below) = span Posix.isPathSeparator path

-- | The root of an absolute Windows path and the names after it.  A drive
-- is a letter and a colon, then a backslash where a separator follows.  Two
-- or more separators open a share, @\\\\server\\share\\@, or a volume behind
-- the verbatim prefix @?@ or the device prefix @.@, whose volume is a name
-- of its own (@C:@, @Volume{...}@) and, behind @?@, may be @UNC@ and the
-- server and share it takes.  A root that has not all its names, such as
-- @\\\\server@, ends where its path does.  A path that begins with one
-- separator is rooted at that separator, and any other has no root.
splitWindowsRoot :: FilePath -> (FilePath, [FilePath])
splitWindowsRoot path = case path of
  letter : ':' : afterDrive
    | isAsciiLetter letter -> ([letter, ':'] <> [Windows.pathSeparator | startsWithSeparator afterDrive], namesOf Windows.isPathSeparator afterDrive)
  _
    | (_ : _ : _, afterOpening) <- span Windows.isPathSeparator path -> shareRoot (namesOf Windows.isPathSeparator afterOpening)
    | startsWithSeparator path -> ([Windows.pathSeparator], namesOf Windows.isPathSeparator path)
    | otherwise -> ("", namesOf Windows.isPathSeparator path)
  where
    startsWithSeparator = any Windows.isPathSeparator . take 1

-- | The root, and the names after it, of the names that follow the two
-- separators opening a share, a verbatim path or a device path.
shareRoot :: [FilePath] -> (FilePath, [FilePath])
shareRoot names = case names of
  prefix : unc : server : share : below | prefix == "?", map toUpper unc == "UNC" -> (complete [prefix, unc, server, share], below)
  prefix : volume : below | prefix `elem` ["?", "."] -> (complete [prefix, volume], below)
  server : share : below -> (complete [server, share], below)
  _ -> (opening <> intercalate [Windows.pathSeparator] names, [])
  where
    opening = replicate 2 Windows.pathSeparator
    complete parts = opening <> intercalate [Windows.pathSeparator] parts <> [Windows.pathSeparator]

-- | The names of a path, none empty, in order, given what separates them.
namesOf :: (Char -> Bool) -> FilePath -> [FilePath]
namesOf isSeparator path = case break isSeparator (dropWhile isSeparator path) of
  ([], _) -> []
  (name, rest) -> name : namesOf isSeparator rest

-- | A path's names with @.@ dropped and each @..@ taking off the name
-- before it, or nothing where none is left.
collapseNames :: [FilePath] -> [FilePath]
collapseNames = reverse . foldl' step []
  where
    step kept name = case name of
      "." -> kept
      ".." -> drop 1 kept
      _ -> name : kept

-- | Convert a t'StorePath' to a full filesystem path under a t'StoreDir'.
storePathToFilePath :: StoreDir -> StorePath -> FilePath
storePathToFilePath (StoreDir dir) sp =
  dir </> T.unpack (storePathBasename sp)

-- | Convert a t'StorePath' to 'Text' under a store directory, joined by
-- @\/@ whatever the platform; the directory keeps its own spelling.
-- Unlike 'storePathToFilePath', the result under 'defaultStoreDir' is the
-- canonical text, safe for ATerm serialization and cross-platform
-- round-trips.
storePathToText :: StoreDir -> StorePath -> Text
storePathToText (StoreDir dir) sp =
  T.pack dir <> "/" <> storePathBasename sp

-- | A t'StorePath' with no store directory, @\<hash\>-\<name\>@: what
-- upstream's @StorePath::to_string@ gives, the form a narinfo's
-- @References@ and @Deriver@ fields hold, and how upstream's messages name
-- a derivation where they do not print the whole path.
storePathBasename :: StorePath -> Text
storePathBasename sp = spHash sp <> "-" <> spName sp

-- | Whether path text lies under the canonical store dir: exactly
-- @\/nix\/store@, or @\/nix\/store@ followed by a separator of either
-- spelling.  This is the spelling writers put into eval-visible values.
isCanonicalStoreText :: Text -> Bool
isCanonicalStoreText txt = case T.stripPrefix defaultStoreDirText txt of
  Just rest -> case T.uncons rest of
    Nothing -> True
    Just (c, _) -> c == '/' || c == '\\'
  Nothing -> False

-- | Whether path text names something in the canonical store dir, as
-- upstream's @isInStore@ asks: the store dir followed by a separator and
-- at least one more character, so not the store dir itself
-- (@isInDir@ in file-system.cc).
isInStoreText :: Text -> Bool
isInStoreText txt = case T.stripPrefix defaultStoreDirText txt >>= T.uncons of
  Just (separator, rest) -> (separator == '/' || separator == '\\') && not (T.null rest)
  Nothing -> False

-- | Resolve path-value text to the filesystem location it names: text
-- under the canonical store dir resolves into the given store dir, and
-- every other path is 'qualifyPathText' of it.  Writers emit the
-- canonical spelling into eval values, so every reader that performs IO
-- on a path value must resolve through this - on Windows the rooted
-- @\/nix@ prefix, and any other rooted path with no drive, would
-- otherwise resolve against the working drive.
--
-- The store dir is a parameter rather than 'platformStoreDir' because a
-- caller may have been given one (@--store@): reads resolve against the
-- directory the writes go to, not the platform default.
storeTextToFilePath :: StoreDir -> Text -> FilePath
storeTextToFilePath storeDir txt
  | isCanonicalStoreText txt =
      unStoreDir storeDir <> T.unpack (T.drop (T.length defaultStoreDirText) txt)
  | otherwise = T.unpack (qualifyPathText storeDir txt)

-- | Path-value text named on the drive the file system reads it on, in
-- the value's own spelling: a rooted path with no drive of its own
-- (@\/src\/f.nix@) gains the store directory's drive designator, so the
-- same value names the same file whatever drive is current.  Store text
-- is returned as it is: it names the store directory, not the store
-- drive's @\\nix\\store@ (under @--store D:\\s@, @\/nix\/store\/...@ is
-- under @D:\\s@ and @\/nix@ is @D:\/nix@).  A store directory with no
-- drive (every POSIX one) leaves every path as it is, as does a path
-- that is relative or already names a drive, and one that leads with two
-- separators, which Windows reads as a UNC or device path naming its own
-- root (a path value never does: canonicalization collapses them).
--
-- The access policy checks this text and the reads open
-- 'storeTextToFilePath' of it, so the path checked is the path opened.
qualifyPathText :: StoreDir -> Text -> Text
qualifyPathText storeDir txt
  | isCanonicalStoreText txt = txt
  | Just (lead, rest) <- T.uncons txt,
    isPathSeparator lead,
    not (maybe False (isPathSeparator . fst) (T.uncons rest)),
    Just drive <- storeDirDrive storeDir =
      drive <> txt
  | otherwise = txt

-- | The drive designator (@C:@) a store directory begins with, if any.
-- 'Nix.Store.Handle.canonicalStoreDir' makes the directory absolute, so a
-- store on a Windows drive always spells one, and a POSIX store, rooted
-- at @\/@, never does.
storeDirDrive :: StoreDir -> Maybe Text
storeDirDrive (StoreDir dir) = case dir of
  letter : ':' : _ | isAsciiLetter letter -> Just (T.pack [letter, ':'])
  _ -> Nothing

-- | An ASCII letter, as a drive designator's is.
isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c

-- | Length of the Nix base-32 hash component in store paths (32 chars).
storePathHashLen :: Int
storePathHashLen = 32

-- | Parse a full store path string like @\/nix\/store\/abc...-name@ into
-- a t'StorePath'.  Returns 'Nothing' if the path doesn't match the
-- expected format: store dir prefix + separator + 32-char hash + dash + name.
-- Accepts both @\/@ and @\\@ as the separator after the store dir,
-- so paths round-trip correctly regardless of which OS serialized them.
parseStorePath :: StoreDir -> Text -> Maybe StorePath
parseStorePath (StoreDir dir) path =
  let dirText = T.pack dir
      tryWithSep sep = T.stripPrefix (dirText <> sep) path >>= parseStorePathBaseName
   in case tryWithSep "/" of
        Just sp -> Just sp
        Nothing -> tryWithSep "\\"

-- | The store path a path inside the store belongs to: upstream's
-- @toStorePath@, which cuts at the first separator after the store
-- directory.  The path itself, a trailing-separator spelling of it, and
-- anything beneath it all name it; a path outside the store, or the
-- store directory itself, names nothing.  Both separators are accepted
-- after the store directory, as 'parseStorePath' accepts them.
parseStorePathPrefix :: StoreDir -> Text -> Maybe StorePath
parseStorePathPrefix (StoreDir dir) path =
  case [rest | sep <- ["/", "\\"], Just rest <- [T.stripPrefix (T.pack dir <> sep) path]] of
    (rest : _) -> parseStorePathBaseName (T.takeWhile (\c -> c /= '/' && c /= '\\') rest)
    [] -> Nothing

-- | Parse a store path basename like @abc...-name@ - the form narinfo
-- @References@ and @Deriver@ fields carry on the wire - into a
-- t'StorePath', or 'Nothing' where 'storePathFromBaseName' refuses it.
parseStorePathBaseName :: Text -> Maybe StorePath
parseStorePathBaseName = either (const Nothing) Just . storePathFromBaseName

-- | A store path from its basename: 32 nix-base32 hash chars, dash, valid
-- non-empty name, as upstream's @StorePath@ constructor reads one (path.cc
-- at 2.36.0), or the @BadStorePath@ text it throws, checking the length,
-- then the hash's alphabet, then the dash after the hash, then the name.
-- 2.35.2 added the check of the dash, and 2.36.0 calls the basename one in
-- the first two refusals.
--
-- Both components are charset-checked, as upstream does at its parse
-- boundary: parsed text can come from a cache, and an unchecked
-- component (separators, dots, drive colons in the hash or name slot)
-- would later become a filesystem path via 'storePathToFilePath' that
-- escapes the store root.
storePathFromBaseName :: Text -> Either Text StorePath
storePathFromBaseName base
  | T.length base < storePathHashLen + 1 = Left ("'" <> base <> "' is too short to be a valid store path basename")
  | Just c <- T.find (not . isNixBase32Char) hashPart =
      Left ("store path basename '" <> base <> "' contains illegal base-32 character '" <> T.singleton c <> "'")
  | T.take 1 afterHash /= "-" =
      Left ("'" <> base <> "' can't name a store path because the hash part is not followed by a '-'")
  | otherwise = case checkStorePathName name of
      Left err -> Left (invalidPathNameText base err)
      Right () -> Right (StorePath hashPart name)
  where
    hashPart = T.take storePathHashLen base
    afterHash = T.drop storePathHashLen base
    name = T.drop 1 afterHash

-- | A store path from a full path's text, as upstream's store reads a
-- path it is given on a POSIX host: the empty text is refused, and so is
-- text that is not absolute; the path is then made canonical with no
-- link followed, its empty and @.@ components dropped and each @..@
-- taking away the one before it, and must lie directly in the store
-- directory, or it is refused as not in the store, named as made
-- canonical; and its last component must be a store path's base name
-- ('storePathFromBaseName').  Each refusal is upstream's text.  Upstream
-- on Windows normalises the path by the standard library's lexical rules,
-- does not ask that it be absolute, and names one that is not in the
-- store with backslashes; this reads a path as on POSIX on every host.
storePathFromText :: StoreDir -> Text -> Either Text StorePath
storePathFromText (StoreDir dir) path
  | T.null path = Left "empty path is not a valid store path"
  | not ("/" `T.isPrefixOf` path) = Left ("not an absolute path: \"" <> path <> "\"")
  | Just base <- T.stripPrefix (T.pack dir <> "/") canonical,
    not (T.any (== '/') base) =
      storePathFromBaseName base
  | otherwise = Left ("path \"" <> canonical <> "\" is not in the Nix store")
  where
    canonical = T.pack ('/' : intercalate "/" (collapseNames (namesOf (== '/') (T.unpack path))))

-- | The nix-base32 alphabet, a digit's value its place: @0-9a-z@ without
-- @e o u t@ (chosen upstream to avoid accidental words).
nix32Alphabet :: String
nix32Alphabet = "0123456789abcdfghijklmnpqrsvwxyz"

-- | Each ASCII character's place in 'nix32Alphabet', or 'outsideNix32'
-- for one that is not in it.
nix32Places :: BS.ByteString
nix32Places = BS.pack [maybe outsideNix32 fromIntegral (elemIndex (chr code) nix32Alphabet) | code <- [0 .. asciiCodes - 1]]
  where
    asciiCodes = 128

-- | What 'nix32Places' holds for a character outside the alphabet: a
-- value no digit has.
outsideNix32 :: Word8
outsideNix32 = 0xff

-- | Whether a character is in the nix-base32 alphabet.  Hash components
-- may contain nothing else.
isNixBase32Char :: Char -> Bool
isNixBase32Char c = isAscii c && BS.index nix32Places (ord c) /= outsideNix32

-- | The value of a nix-base32 digit, which is its place in the alphabet,
-- or nothing for a character outside it.
nix32DigitValue :: Char -> Maybe Int
nix32DigitValue c
  | isNixBase32Char c = Just (fromIntegral (BS.index nix32Places (ord c)))
  | otherwise = Nothing

-- | What the map holds for each of its hash parts that occurs in the bytes,
-- as 'searchHashParts' finds it.  The answer holds no slice of the bytes.
hashPartsIn :: (Ord a) => Map BS.ByteString a -> BS.ByteString -> Set a
hashPartsIn hashParts = hashPartsFound . searchHashParts hashParts newHashPartSearch

-- | A search for hash parts in bytes that come in chunks: what it found so
-- far, and the end of the bytes so far, in which a hash part may have begun.
data HashPartSearch a = HashPartSearch !(Set a) !BS.ByteString

-- | A search that has had no bytes.
newHashPartSearch :: HashPartSearch a
newHashPartSearch = HashPartSearch Set.empty BS.empty

-- | What a search found in the bytes it has had, wherever one chunk of them
-- ended and the next began.
hashPartsFound :: HashPartSearch a -> Set a
hashPartsFound (HashPartSearch found _) = found

-- | Give a search the next chunk of its bytes: it finds what the map holds
-- for each of its hash parts that occurs in them.  A key that is no hash
-- part, 'storePathHashLen' characters of nix-base32, is never found.
--
-- One pass, as upstream's scanner makes: a window as long as a hash part
-- moves past the last character in it that no hash part has, and is looked
-- up where it holds none.  A search for each hash part would read the bytes
-- once for every path of a build's input closure.  What was found is the
-- map's own values, so a search keeps no chunk alive but the last.
searchHashParts :: (Ord a) => Map BS.ByteString a -> HashPartSearch a -> BS.ByteString -> HashPartSearch a
searchHashParts hashParts (HashPartSearch before ending) chunk =
  HashPartSearch (within (within before (ending <> BS.take unfinished chunk)) chunk) (endOf (ending <> endOf chunk))
  where
    -- The most of a hash part that can lie on one side of a chunk's end.
    unfinished = storePathHashLen - 1
    endOf bytes = BS.drop (BS.length bytes - unfinished) bytes
    within !found bytes
      | BS.length window < storePathHashLen = found
      | Just place <- BS.findIndexEnd (not . isNixBase32Char . w2c) window = within found (BS.drop (place + 1) bytes)
      | otherwise = within (maybe found (`Set.insert` found) (Map.lookup window hashParts)) (BS.drop 1 bytes)
      where
        window = BS.take storePathHashLen bytes

-- | A rejected store-path name: the name itself plus the first rule it
-- broke, so every boundary reports the same diagnosis.
data StorePathNameError = StorePathNameError
  { -- | The rejected name.
    spneName :: !Text,
    -- | The rule it broke.
    spneReason :: !StorePathNameReason
  }
  deriving (Eq, Show)

-- | Which path-construction scheme named an eval-time store write:
-- upstream's text-path scheme (@builtins.toFile@), a recursive
-- fixed-output path (source copies, @builtins.path@), or a flat
-- fixed-output path (@builtins.fetchurl@).  Materialization re-derives
-- the path from on-disk content under the same scheme before
-- registering, so a tree that does not reproduce its path is refused
-- instead of registered valid under a hash its bytes do not have.
data StoreWriteMode = WriteText | WriteRecursive | WriteFlat
  deriving (Eq, Show)

-- | The store-path name rules, one constructor per rule.
data StorePathNameReason
  = -- | The name is empty.
    NameEmpty
  | -- | The name exceeds 'maxStorePathNameLen'; carries the actual length.
    NameTooLong !Int
  | -- | The name contains a character outside @[A-Za-z0-9+._?=-]@.
    NameIllegalChar !Char
  | -- | The first dash-separated component is the carried @.@ or @..@,
    -- which would name a dot segment on disk.
    NameDotSegment !Text
  deriving (Eq, Show)

-- | Upstream's store path name rules (its checkName boundary):
-- 1-211 characters from @[A-Za-z0-9+._?=-]@, and the first dash-separated
-- component may not be @.@ or @..@.  One rule rejects the traversal names
-- and their @.-@ / @..-@ prefixed forms alike, while other dot-leading
-- names (@.config-1.0@) stay valid.
--
-- Enforced at BOTH boundaries: parse ('parseStorePathBaseName') and
-- construction (the @makeStorePath@ family in "Nix.Hash"), so an unclean
-- name cannot become a t'StorePath' from either side - in particular, no
-- write sink can be handed a path that resolves outside the store root.
checkStorePathName :: Text -> Either StorePathNameError ()
checkStorePathName name
  | T.null name = broke NameEmpty
  | T.length name > maxStorePathNameLen = broke (NameTooLong (T.length name))
  | firstDashComponent == "." || firstDashComponent == ".." = broke (NameDotSegment firstDashComponent)
  | Just c <- T.find (not . isStorePathNameChar) name = broke (NameIllegalChar c)
  | otherwise = Right ()
  where
    broke = Left . StorePathNameError name
    firstDashComponent = T.takeWhile (/= '-') name
    isStorePathNameChar c =
      isAsciiLower c
        || isAsciiUpper c
        || isDigit c
        || c == '+'
        || c == '.'
        || c == '_'
        || c == '?'
        || c == '='
        || c == '-'

-- | Boolean form of 'checkStorePathName', for the parse boundary.
validStorePathName :: Text -> Bool
validStorePathName = either (const False) (const True) . checkStorePathName

-- | Render a rejection as @invalid store path name '\<name\>': \<rule\>@.
storePathNameErrorText :: StorePathNameError -> Text
storePathNameErrorText (StorePathNameError name reason) =
  "invalid store path name '" <> name <> "': " <> storePathNameReasonText reason

-- | Render just the broken rule, for callers that frame the name
-- themselves (e.g. @invalid derivation output name@).
storePathNameReasonText :: StorePathNameReason -> Text
storePathNameReasonText reason = case reason of
  NameEmpty -> "the name is empty"
  NameTooLong len ->
    "the name is "
      <> T.pack (show len)
      <> " characters, above the "
      <> T.pack (show maxStorePathNameLen)
      <> " maximum"
  NameIllegalChar c -> "contains the illegal character " <> T.pack (show c)
  NameDotSegment seg -> "the first dash-separated component may not be '" <> seg <> "'"

-- | Upstream's own text for a rejected name, the message of the
-- @BadStorePathName@ its @checkName@ throws (path.cc at 2.24.9), which its
-- callers embed in theirs.  @checkName@ reads the name byte by byte, so an
-- illegal character is named by its first byte; one that is not UTF-8 on
-- its own, the first of a character past ASCII, is shown as a message
-- shows every such byte, read leniently.
storePathNameUpstreamText :: StorePathNameError -> Text
storePathNameUpstreamText (StorePathNameError name reason) = case reason of
  NameEmpty -> "name must not be empty"
  NameTooLong _ -> quoted <> " must be no longer than " <> T.pack (show maxStorePathNameLen) <> " characters"
  NameIllegalChar c -> quoted <> " contains illegal character '" <> TE.decodeUtf8With lenientDecode (BS.take 1 (TE.encodeUtf8 (T.singleton c))) <> "'"
  NameDotSegment segment
    | segment == name -> quoted <> " is not valid"
    | otherwise -> quoted <> " is not valid: first dash-separated component must not be '" <> segment <> "'"
  where
    quoted = "name '" <> name <> "'"

-- | A store path refused where it is constructed: the hash part it would
-- have had, and why its name is refused.  Upstream's @StorePath@
-- constructor checks the name only once the hash exists (path.cc at
-- 2.24.9), so its refusal names the whole base name.
data BadStorePath = BadStorePath
  { -- | The would-be hash part, in nix-base32.
    bspHashPart :: !Text,
    -- | Why the name is refused.
    bspNameError :: !StorePathNameError
  }
  deriving (Eq, Show)

-- | Upstream's @BadStorePath@ text for a refused construction:
-- @path '\<hash\>-\<name\>' is not a valid store path: \<reason\>@.
badStorePathText :: BadStorePath -> Text
badStorePathText (BadStorePath hashPart err) =
  invalidPathNameText (hashPart <> "-" <> spneName err) err

-- | Upstream's @checkPathName@ (path.cc at 2.24.9), which both of its
-- @StorePath@ constructors raise, so a parsed base name and a constructed
-- one are refused in the same words.
invalidPathNameText :: Text -> StorePathNameError -> Text
invalidPathNameText base err =
  "path '" <> base <> "' is not a valid store path: " <> storePathNameUpstreamText err

-- | Upstream's maximum store path name length.
maxStorePathNameLen :: Int
maxStorePathNameLen = 211
