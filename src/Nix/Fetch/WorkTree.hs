-- | What a fetch reads of a Git work tree, as upstream's git fetcher reads
-- one, and whether the tree is dirty, as upstream's git library decides
-- it for a status: the index held against the HEAD commit's tree, and the
-- work tree against the index.  Every fact is read from what git lists
-- of its index, its HEAD and its settings, and from what the work tree
-- holds at each path the index names ('WorkTreeNode'); git runs nothing
-- over the work tree's files, no filter program among them, and the
-- content a file would be stored as is made here (Nix.Fetch.GitConvert).
--
-- The tree is each file git tracks as it is on disk, not as any commit
-- holds it, the directories on the way to those files, and each
-- submodule the index holds as merged as an empty directory, wherever
-- the work tree holds anything at its path; a path a merge left
-- unresolved, a submodule's among them, is read as the disk holds it.  A file git does not track is left out, whether or not git
-- ignores it, and so is a tracked file the work tree no longer holds
-- ('workTreeListing'); what a read of the tree takes of each path below
-- its root follows from the listing ('admission').
module Nix.Fetch.WorkTree
  ( -- * What git lists
    IndexEntry (..),
    indexEntries,
    TreeEntry (..),
    treeEntries,
    configEntries,
    WorkTreeSettings (..),
    workTreeSettings,
    pathAttributes,
    BlobAnswers,
    blobAnswers,
    readBlobAnswers,
    blobsHoldingCr,
    pathBytes,

    -- * The work tree held against the index
    WorkTreeNode (..),
    EntryState (..),
    Comparison (..),
    entryComparison,
    EntryOutcome (..),
    settledState,
    indexDiffersFromHead,
    WorkTreeChanges (..),
    changedPaths,
    executablePaths,
    isGitlink,
    isRegularFile,

    -- * The listing
    WorkTreeFiles (..),
    workTreeListing,
    Admission (..),
    admission,
  )
where

import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import Data.Bits (complement, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (digitToInt, isAsciiLower, isHexDigit, toLower, toUpper)
import Data.List (inits, isPrefixOf)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Fetch.GitConvert (AttributeValue (..), AutoCrlf (..), LineSettings (..), PathAttributes (..), unspecifiedAttributes)
import NovaCache.NAR (NarEntry)

-- ---------------------------------------------------------------------------
-- What git lists
-- ---------------------------------------------------------------------------

-- | One entry of git's index.
data IndexEntry = IndexEntry
  { ieMode :: !Word32,
    -- | The object's id, in the hex git writes it in.
    ieObject :: !ByteString,
    -- | 0 for a merged entry, 1 to 3 for a side of a merge not resolved.
    ieStage :: !Int,
    -- | Marked as assumed unchanged.
    ieAssumedUnchanged :: !Bool,
    -- | Marked to be skipped in the work tree, as a sparse checkout marks
    -- what it leaves out.
    ieSkipWorktree :: !Bool,
    -- | Its path below the tree's root, by its components.
    iePath :: ![ByteString]
  }
  deriving (Eq, Show)

-- | The index's entries, from what @git ls-files -z -v --stage@ writes:
-- each a tag, @S@ for an entry skipped in the work tree and lower case
-- for one assumed unchanged, the mode, the object, the stage and, after
-- a tab, the path, each entry ended by a NUL.
indexEntries :: ByteString -> [IndexEntry]
indexEntries = mapMaybe entry . records
  where
    entry record = case (BS8.words described, BS.stripPrefix "\t" tabbed) of
      ([tag, mode, object, stage], Just path)
        | Just (letter, _) <- BS8.uncons tag,
          Just modeBits <- octal mode,
          Just (number, "") <- BS8.readInt stage ->
            Just
              IndexEntry
                { ieMode = modeBits,
                  ieObject = object,
                  ieStage = number,
                  ieAssumedUnchanged = isAsciiLower letter,
                  ieSkipWorktree = toUpper letter == 'S',
                  iePath = pathComponents path
                }
      _ -> Nothing
      where
        (described, tabbed) = BS.break (== tab) record

-- | One entry of a commit's tree.
data TreeEntry = TreeEntry
  { teMode :: !Word32,
    teObject :: !ByteString,
    tePath :: ![ByteString]
  }
  deriving (Eq, Show)

-- | A tree's entries, from what @git ls-tree -r -z@ writes: the mode, the
-- type, the object and, after a tab, the path, each entry ended by a NUL.
treeEntries :: ByteString -> [TreeEntry]
treeEntries = mapMaybe entry . records
  where
    entry record = case (BS8.words described, BS.stripPrefix "\t" tabbed) of
      ([mode, _, object], Just path) | Just modeBits <- octal mode -> Just (TreeEntry modeBits object (pathComponents path))
      _ -> Nothing
      where
        (described, tabbed) = BS.break (== tab) record

-- | The settings of a repository that decide how its work tree is held
-- against its index.
data WorkTreeSettings = WorkTreeSettings
  { -- | The settings the end-of-line conversion reads.
    wsLines :: !LineSettings,
    -- | @core.filemode@: whether the executable bit the disk gives a file
    -- counts.
    wsFileMode :: !Bool,
    -- | @core.symlinks@: whether git made symbolic links as links, rather
    -- than as files holding their targets.
    wsSymlinks :: !Bool
  }
  deriving (Eq, Show)

-- | The settings from what @git config -z --get-regexp@ writes for
-- @core.autocrlf@, @core.filemode@, @core.symlinks@, @core.eol@ and
-- @core.safecrlf@: each key, then a newline and its value where it has
-- one, ended by a NUL, the last of a key's values the one that counts.
-- A key that is missing takes its default: @core.autocrlf@ and
-- @core.safecrlf@ false, @core.filemode@ and @core.symlinks@ true, and
-- @core.eol@ one the library reads.  A value that is no Boolean, for any
-- key but @core.eol@, which git takes whatever it is, is refused in git's
-- own words.  git's listing of the index refuses it first, as it refuses
-- any core setting it reads as a Boolean whose value is no Boolean, even
-- one a later value of the key overrides; @git config@ reads none of
-- them, so the refusal here is this reading's own.
workTreeSettings :: ByteString -> Either Text WorkTreeSettings
workTreeSettings listed = do
  autoCrlf <- maybe (Right AutoCrlfFalse) (readAutoCrlf "core.autocrlf") (Map.lookup "core.autocrlf" values)
  safeCrlf <- maybe (Right False) (readSafeCrlf "core.safecrlf") (Map.lookup "core.safecrlf" values)
  fileMode <- boolean "core.filemode"
  symlinks <- boolean "core.symlinks"
  pure
    WorkTreeSettings
      { wsLines =
          LineSettings
            { lsAutoCrlf = autoCrlf,
              lsEolReadable = maybe True eolReadable (Map.lookup "core.eol" values),
              lsSafeCrlf = safeCrlf
            },
        wsFileMode = fileMode,
        wsSymlinks = symlinks
      }
  where
    values = Map.fromList [(BS8.map toLower key, value) | (key, value) <- configEntries listed]
    boolean key = maybe (Right True) (refusedUnless key configBool) (Map.lookup key values)
    readAutoCrlf key value
      | lowered value == Just "input" = Right AutoCrlfInput
      | otherwise = (\on -> if on then AutoCrlfTrue else AutoCrlfFalse) <$> refusedUnless key configBool value
    readSafeCrlf key value
      | lowered value == Just "warn" = Right False
      | otherwise = refusedUnless key configBool value
    refusedUnless key reading value = maybe (Left (refusal key value)) Right (reading value)
    refusal key value =
      "bad boolean config value '" <> maybe "" TE.decodeUtf8Lenient value <> "' for '" <> TE.decodeUtf8Lenient key <> "'"
    lowered = fmap (BS8.map toLower)
    -- The library reads core.eol as one of the endings it names, or as
    -- false; a key with no value is true, and so no ending.
    eolReadable value = case lowered value of
      Just word -> word `elem` ["lf", "crlf", "native"] || configBool (Just word) == Just False
      Nothing -> False

-- | The keys and values @git config -z@ lists, in the order it lists them:
-- each key, then a newline and its value where it has one, ended by a NUL.
configEntries :: ByteString -> [(ByteString, Maybe ByteString)]
configEntries = map (fmap (BS.stripPrefix "\n") . BS.break (== newline)) . records

-- | A value git's configuration gives as a Boolean, read as git and
-- upstream's git library both read one: a key with no value is true, as
-- are @true@, @yes@ and @on@, while @false@, @no@, @off@ and an empty
-- value are false, and a number is true unless it is 0 ('configNumber');
-- any other value is none.
configBool :: Maybe ByteString -> Maybe Bool
configBool value = case BS8.map toLower <$> value of
  Nothing -> Just True
  Just word
    | word `elem` ["true", "yes", "on"] -> Just True
    | word `elem` ["false", "no", "off", ""] -> Just False
    | otherwise -> (/= 0) <$> configNumber word

-- | A number git's configuration gives, read as git and upstream's git
-- library both read one: after any white space and a sign, hexadecimal after @0x@,
-- octal after another @0@, decimal otherwise, then at most a @k@, @m@ or
-- @g@ that multiplies it by 1024 once, twice or three times, all of it
-- within a 32-bit integer.
configNumber :: ByteString -> Maybe Integer
configNumber word = do
  let unspaced = BS8.dropWhile (`elem` (" \t\n\v\f\r" :: String)) word
      (negative, signless) = case BS8.uncons unspaced of
        Just ('-', rest) -> (True, rest)
        Just ('+', rest) -> (False, rest)
        _ -> (False, unspaced)
      (base, digitsFrom)
        | BS.length signless > 2, Just rest <- BS.stripPrefix "0x" signless <|> BS.stripPrefix "0X" signless = (16, rest)
        | "0" `BS.isPrefixOf` signless = (8, signless)
        | otherwise = (10, signless)
      (digits, suffix) = BS8.span (maybe False (< base) . digitValue) digitsFrom
  guard (not (BS.null digits))
  magnitude <- foldM (\total c -> (\v -> total * base + v) <$> digitValue c) 0 (BS8.unpack digits)
  scale <- case BS8.unpack suffix of
    [] -> Just 1
    [unit] -> lookup (toLower unit) [('k', 1024), ('m', 1024 * 1024), ('g', 1024 * 1024 * 1024)]
    _ -> Nothing
  let number = (if negative then negate magnitude else magnitude) * scale
  guard (number >= -2147483648 && number <= 2147483647)
  pure number
  where
    -- No base is past 16, so any letter past f, which ends the digits,
    -- is as good as none.
    digitValue c = if isHexDigit c then Just (toInteger (digitToInt c)) else Nothing

-- | The attributes of each path, from what @git check-attr -z@ writes for
-- @text@, @crlf@, @eol@ and @ident@: the path, the attribute and its
-- value, each ended by a NUL.  A path git wrote nothing of has none.
pathAttributes :: ByteString -> Map [ByteString] PathAttributes
pathAttributes = foldl' attribute Map.empty . triples . records
  where
    triples fields = case fields of
      path : name : value : rest -> (path, name, value) : triples rest
      _ -> []
    attribute found (path, name, value) =
      Map.alter (Just . set name (valueOf value) . fromMaybe unspecifiedAttributes) (pathComponents path) found
    set name value attrs = case name of
      "text" -> attrs {paText = value}
      "crlf" -> attrs {paCrlf = value}
      "eol" -> attrs {paEol = value}
      "ident" -> attrs {paIdent = value}
      _ -> attrs
    valueOf value = case value of
      "unspecified" -> AttributeUnspecified
      "set" -> AttributeSet
      "unset" -> AttributeUnset
      _ -> AttributeString value

-- | What has been read of the answers @git cat-file --batch@ writes for
-- the blobs asked of it, taken in piece by piece as git writes them
-- ('readBlobAnswers'), so that no blob's content is held: which of the
-- blobs answered hold a carriage return, the blobs still to be answered,
-- and how far the answer being read has come.
data BlobAnswers = BlobAnswers
  { baAwaited :: ![ByteString],
    baHoldingCr :: !(Set ByteString),
    baReading :: !AnswerReading
  }

-- | How far the answer being read has come.
data AnswerReading
  = -- | Its header line, of which the bytes given have come.
    ReadingHeader !ByteString
  | -- | The object's content: its id, whether it is a blob, how many
    -- bytes are to come, the newline after the content among them, and
    -- whether a carriage return has come.
    ReadingContent !ByteString !Bool !Int !Bool
  | -- | An answer git does not give, which ends the reading.
    Unreadable !Text

-- | The reading of the answers to the blobs given, asked in that order,
-- before any has come.
blobAnswers :: [ByteString] -> BlobAnswers
blobAnswers asked = BlobAnswers asked Set.empty (ReadingHeader BS.empty)

-- | The reading once the next piece git writes has come: each answer a
-- header line, the id asked then @missing@ for an object the repository
-- does not hold, or the id, the object's type and its size, then that
-- many bytes of content and a newline.  An object that is no blob holds
-- no carriage return that counts, as upstream's library looks for one
-- only in a blob, and nor does one the repository does not hold.
readBlobAnswers :: BlobAnswers -> ByteString -> BlobAnswers
readBlobAnswers answers piece
  | BS.null piece = answers
  | otherwise = case baReading answers of
      Unreadable _ -> answers
      ReadingHeader before -> case BS.elemIndex newline piece of
        Nothing -> answers {baReading = ReadingHeader (before <> piece)}
        Just at -> readBlobAnswers (header (before <> BS.take at piece)) (BS.drop (at + 1) piece)
      ReadingContent object blob left sawCr
        | BS.length piece < left ->
            answers {baReading = ReadingContent object blob (left - BS.length piece) (sawCr || (blob && BS.elem carriageReturn piece))}
        | otherwise -> case BS.unsnoc (BS.take left piece) of
            Just (end, byte)
              | byte == newline ->
                  let holding = sawCr || (blob && BS.elem carriageReturn end)
                      held = if holding then Set.insert object (baHoldingCr answers) else baHoldingCr answers
                   in readBlobAnswers answers {baHoldingCr = held, baReading = ReadingHeader BS.empty} (BS.drop left piece)
            _ -> unreadable ("no newline after the content of " <> TE.decodeUtf8Lenient object)
  where
    header line = case (baAwaited answers, BS8.split ' ' line) of
      (object : rest, [answered, "missing"])
        | answered == object -> answers {baAwaited = rest, baReading = ReadingHeader BS.empty}
      (object : rest, [answered, kind, size])
        | answered == object,
          Just (count, "") <- BS8.readInt size,
          count >= 0 ->
            answers {baAwaited = rest, baReading = ReadingContent object (kind == "blob") (count + 1) False}
      _ -> unreadable ("an answer of " <> T.pack (show line))
    unreadable why = answers {baReading = Unreadable why}
    carriageReturn = 0x0D

-- | Of the blobs asked, those that hold a carriage return, once git has
-- written all it writes; it fails where git gave an answer it does not
-- give, left a blob unanswered or an answer unfinished, or wrote more
-- once every blob was answered.
blobsHoldingCr :: BlobAnswers -> Either Text (Set ByteString)
blobsHoldingCr answers = case baReading answers of
  Unreadable why -> Left why
  ReadingContent object _ _ _ -> Left ("an end inside the content of " <> TE.decodeUtf8Lenient object)
  ReadingHeader before
    | not (null (baAwaited answers)) -> Left "an end before every blob asked was answered"
    | not (BS.null before) -> Left "bytes after the answer to every blob asked"
    | otherwise -> Right (baHoldingCr answers)

-- | A path as git writes it, from its components.
pathBytes :: [ByteString] -> ByteString
pathBytes = BS.intercalate "/"

-- | A path git writes, by its components: git separates them with @/@ on
-- every platform.
pathComponents :: ByteString -> [ByteString]
pathComponents = BS.split slash

-- | The fields git writes when it ends each with a NUL, an empty one
-- among them.
records :: ByteString -> [ByteString]
records output = case BS.unsnoc output of
  Just (fields, 0) -> BS.split 0 fields
  _ -> BS.split 0 output

-- | A mode git writes, in octal.
octal :: ByteString -> Maybe Word32
octal digits
  | not (BS.null digits) && BS.all (\byte -> byte >= 0x30 && byte <= 0x37) digits =
      Just (BS.foldl' (\total byte -> total * 8 + fromIntegral (byte - 0x30)) 0 digits)
  | otherwise = Nothing

tab, newline, slash :: (Num a) => a
tab = 0x09
newline = 0x0A
slash = 0x2F

-- ---------------------------------------------------------------------------
-- The work tree held against the index
-- ---------------------------------------------------------------------------

-- | What a work tree holds at a path the index names, as upstream's git
-- library finds it when it walks the tree: an entry is the path's only
-- where each directory on the way to it is a directory, not a symbolic
-- link to one.
data WorkTreeNode
  = -- | No file of a work tree: nothing, a directory, a node of another
    -- kind than a file or a link, or a path below one that is no
    -- directory.
    NodeNone
  | -- | A symbolic link, with its target's bytes.
    NodeLink !ByteString
  | -- | A regular file, and whether the disk marks it executable.
    NodeFile !Bool
  deriving (Eq, Show)

-- | How an index entry stands against the work tree.
data EntryState
  = -- | It holds what the index holds.
    Unchanged
  | -- | It holds something else, which is part of the tree.
    Changed
  | -- | It is gone, and no part of the tree.
    Gone
  deriving (Eq, Show)

-- | What decides how an index entry stands against the work tree.
data Comparison
  = -- | The entry and the node alone.
    Decided !EntryState
  | -- | Whether the blob of a link's target is the index's.
    StoredTarget !ByteString
  | -- | Whether the blob of the file's content, as it is, is the index's:
    -- a file standing for a link.
    StoredFile
  | -- | Whether the blob the file's content is stored as, once git's
    -- conversions have cleaned it, is the index's.
    StoredCleaned
  deriving (Eq, Show)

-- | How an index entry stands against what the work tree holds at its
-- path, as upstream's git library decides it for a status.  A side of an
-- unresolved merge, a submodule's among them, is changed, there or not,
-- as the library takes a conflict for one before it looks at anything
-- else.  A merged submodule changes only where a file or a link has
-- taken its place, and is otherwise unchanged, gone or not, as the
-- library leaves out every difference whose every side is a submodule;
-- one marked assumed unchanged or skipped in the work tree is unchanged.
-- An entry marked assumed unchanged is unchanged, there or not, as the
-- library drops a difference of one side whose entry it marks.
-- Otherwise nothing there is gone, and an entry skipped in the work tree
-- is unchanged once it is there.  Any other entry's modes are held
-- together, the disk's bits replaced by the index's where
-- @core.filemode@ is false, and a file standing where the index has a
-- link where @core.symlinks@ is false taken for the link: another type
-- or another executable bit is a change, and the same mode leaves the
-- content to decide.
entryComparison :: WorkTreeSettings -> IndexEntry -> WorkTreeNode -> Comparison
entryComparison settings entry node
  | ieStage entry /= 0 = Decided Changed
  | isGitlink indexMode = Decided submodule
  | ieAssumedUnchanged entry = Decided Unchanged
  | otherwise = case node of
      NodeNone -> Decided Gone
      NodeLink target -> byMode linkMode (StoredTarget target)
      NodeFile executable
        | standsInForLink settings entry node -> byMode linkMode StoredFile
        | otherwise -> byMode (fileMode executable) StoredCleaned
  where
    indexMode = ieMode entry
    submodule = case node of
      _ | ieAssumedUnchanged entry || ieSkipWorktree entry -> Unchanged
      NodeNone -> Unchanged
      _ -> Changed
    byMode diskMode byContent
      | ieSkipWorktree entry = Decided Unchanged
      | modeType held /= modeType indexMode || held /= indexMode = Decided Changed
      | otherwise = byContent
      where
        held = withIndexBits diskMode
    fileMode executable = if executable then executableFileMode else regularFileMode
    withIndexBits mode
      | wsFileMode settings = mode
      | otherwise = (mode .&. complement permissionBits) .|. (indexMode .&. permissionBits)

-- | How an index entry stands against the work tree once what the work
-- tree holds has been read: settled, or hanging on whether the index's
-- blob holds a carriage return (@asksIndexCarriageReturn@ in
-- "Nix.Fetch.GitConvert"), with the
-- blob and how the entry stands where it does and where it does not.
-- Neither holds the content read.
data EntryOutcome
  = Settled !EntryState
  | HangsOnIndexCr !ByteString !EntryState !EntryState
  deriving (Eq, Show)

-- | How an entry stands, given the blobs that hold a carriage return.
settledState :: Set ByteString -> EntryOutcome -> EntryState
settledState holdingCr outcome = case outcome of
  Settled state -> state
  HangsOnIndexCr object withCr withoutCr -> if Set.member object holdingCr then withCr else withoutCr

-- | Whether a regular file where the index has a symbolic link is git's
-- stand-in for the link: what git writes where @core.symlinks@ is false,
-- the link's target as the file's content.  The file is held against the
-- link, and read as the file it is.
standsInForLink :: WorkTreeSettings -> IndexEntry -> WorkTreeNode -> Bool
standsInForLink settings entry node = case node of
  NodeFile _ -> modeType (ieMode entry) == linkMode && not (wsSymlinks settings)
  _ -> False

-- | Whether the index holds anything the HEAD commit's tree does not, as
-- upstream's git library holds the two against each other for a status,
-- given the tree's entries, or 'Nothing' while there is no commit, where
-- every entry is new: a path with another mode or another object, one
-- only either holds, or a side of a merge not resolved, a submodule's
-- among them.  A merged submodule on every side of a difference makes
-- none, and nor does an entry marked assumed unchanged that the tree
-- does not hold, as the library drops a difference of one side whose
-- entry it marks.
indexDiffersFromHead :: Maybe [TreeEntry] -> [IndexEntry] -> Bool
indexDiffersFromHead headTree entries = not (null (indexDifferences headTree entries))

-- | The paths at which the index differs from the HEAD commit's tree
-- ('indexDiffersFromHead'), each found as it is asked for.
indexDifferences :: Maybe [TreeEntry] -> [IndexEntry] -> [[ByteString]]
indexDifferences headTree entries = map iePath (filter unresolved entries) ++ filter differs (Set.toList paths)
  where
    unresolved entry = ieStage entry /= 0
    staged = Map.fromList [(iePath entry, entry) | entry <- entries, ieStage entry == 0]
    committed = Map.fromList [(tePath entry, (teMode entry, teObject entry)) | entry <- concat headTree]
    paths = Set.union (Map.keysSet staged) (Map.keysSet committed)
    differs path = case (Map.lookup path committed, Map.lookup path staged) of
      (Nothing, Just entry) -> not (ieAssumedUnchanged entry || isGitlink (ieMode entry))
      (Just (mode, _), Nothing) -> not (isGitlink mode)
      (Just (mode, object), Just entry) ->
        (mode, object) /= (ieMode entry, ieObject entry) && not (isGitlink mode && isGitlink (ieMode entry))
      (Nothing, Nothing) -> False

-- | What changed in a dirty work tree since the commit it is of, each file by
-- the components of its path below the tree's root.
data WorkTreeChanges = WorkTreeChanges
  { -- | Each changed or added file, as the work tree has it.
    wtcChanged :: !(Map [ByteString] NarEntry),
    wtcDeleted :: !(Set [ByteString])
  }
  deriving (Eq, Show)

-- | The paths of the files that changed in a work tree or were added there,
-- and of those that were deleted, as upstream's git library tells them for a
-- status: given the HEAD commit's tree, the index's entries and how each
-- stands against the work tree.  One the index no longer holds is deleted,
-- though a file git does not track may still be there.  A submodule is
-- neither.
changedPaths :: Maybe [TreeEntry] -> [IndexEntry] -> [(IndexEntry, EntryState)] -> (Set [ByteString], Set [ByteString])
changedPaths headTree entries compared = (Set.difference (Set.union staged (having (/= Unchanged))) deleted, deleted)
  where
    staged = Set.fromList (indexDifferences headTree entries)
    held = Set.fromList (map iePath entries)
    deleted = Set.union (Set.difference staged held) (having (== Gone))
    having state = Set.fromList [iePath entry | (entry, found) <- compared, state found, not (isGitlink (ieMode entry))]

-- | The paths of the entries git records as executable files, where the
-- executable bit lives on a platform whose files carry none.
executablePaths :: [IndexEntry] -> [[ByteString]]
executablePaths entries = [iePath entry | entry <- entries, ieMode entry == executableFileMode]

-- | Whether a mode is a submodule's.
isGitlink :: Word32 -> Bool
isGitlink mode = modeType mode == gitlinkMode

-- | Whether a mode is a regular file's, executable or not.
isRegularFile :: Word32 -> Bool
isRegularFile mode = modeType mode == regularType

modeType :: Word32 -> Word32
modeType mode = mode .&. 0o170000

gitlinkMode, linkMode, regularType, regularFileMode, executableFileMode, permissionBits :: Word32
gitlinkMode = 0o160000
linkMode = 0o120000
regularType = 0o100000
regularFileMode = 0o100644
executableFileMode = 0o100755
permissionBits = 0o777

-- ---------------------------------------------------------------------------
-- The listing
-- ---------------------------------------------------------------------------

-- | The paths of a work tree a fetch reads, each as the components of its
-- path below the tree's root.
data WorkTreeFiles = WorkTreeFiles
  { -- | The paths git tracks that the work tree holds.
    wtfTracked :: !(Set [ByteString]),
    -- | The files git records as executable, which is where the bit
    -- lives on a platform whose files carry none.
    wtfExecutable :: !(Set [ByteString]),
    -- | The submodules, which git tracks as commits of other
    -- repositories.
    wtfSubmodules :: !(Set [ByteString])
  }
  deriving (Eq, Show)

-- | The listing of a work tree from its index's entries and how each
-- stands against the work tree: each path the index tracks that is not
-- gone, a side of a merge not resolved once however many sides the
-- index holds, a submodule's among them, which is read as the work tree
-- holds it; and each submodule the index holds as merged, which is read
-- as an empty directory.
workTreeListing :: [IndexEntry] -> [(IndexEntry, EntryState)] -> WorkTreeFiles
workTreeListing entries compared =
  WorkTreeFiles
    { wtfTracked = Set.fromList [iePath entry | (entry, state) <- compared, not (mergedSubmodule entry), state /= Gone],
      wtfExecutable = Set.fromList (executablePaths entries),
      wtfSubmodules = Set.fromList [iePath entry | entry <- entries, mergedSubmodule entry]
    }
  where
    mergedSubmodule entry = isGitlink (ieMode entry) && ieStage entry == 0

-- | What a read of a work tree takes of a path below its root.
data Admission
  = -- | A merged submodule, read as an empty directory.
    MountPoint
  | -- | A tracked path, or a path below one, read as it is on disk.
    TrackedPath
  | -- | A directory on the way to a tracked path or a merged submodule,
    -- read for the entries on the way.
    LeadingPath
  deriving (Eq, Show)

-- | What a read of the work tree listed takes of the path below its root
-- given by its components, or 'Nothing' for a path the read leaves out: a
-- merged submodule, a tracked path or a path below one, and a directory
-- on the way to either, as upstream's fetcher admits a path.
admission :: WorkTreeFiles -> [ByteString] -> Maybe Admission
admission files path
  | Set.member path (wtfSubmodules files) = Just MountPoint
  | any (`Set.member` wtfTracked files) (inits path) = Just TrackedPath
  | leadsTo (wtfTracked files) || leadsTo (wtfSubmodules files) = Just LeadingPath
  | otherwise = Nothing
  where
    -- The paths below a path come right after it in the order of
    -- component lists, so the first listed after it is below it or none
    -- is.
    leadsTo listed = maybe False (path `isPrefixOf`) (Set.lookupGT path listed)
