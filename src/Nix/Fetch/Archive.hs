{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | A downloaded archive unpacked into a tree, as upstream's tarball
-- fetcher unpacks one: decompressed by what its first bytes announce, as
-- many times as they announce a compression, read as libarchive reads tar
-- ("Nix.Fetch.Tar") or zip ("Nix.Fetch.Zip"), and its entries placed by
-- the rules of upstream's tar sink.
--
-- The rules are pure: an entry's path is read as upstream reads a path,
-- the last entry at a path wins, a non-empty directory cannot be
-- replaced, a hard link names what its target is at that point in the
-- archive, and a tree holding a name that Git's tree builder refuses is
-- refused.  The edge decompresses, drives the reader, and writes each
-- file's bytes to a blob in a scratch directory as they arrive, so no
-- file is held whole.
--
-- An archive arrives as a stream ('unpackArchive'), which a zip in it is
-- read forward through, or in a file ('unpackArchiveFile',
-- 'unpackDirectory'), which a zip in it is read from its central
-- directory.  The two read a zip's entries differently: a file's mode is
-- in the central directory, so a stream leaves a file that carries none
-- of its own without its mode.  'unpackDirectory' reads a zip in a file as
-- Info-ZIP's @unzip@ does ('ReadLikeUnzip'): it finds the end record in a
-- longer window than libarchive does and takes the modes of more host
-- systems, where the other two read as libarchive does ('ReadLikeLibarchive').
--
-- A limited sink ('limitedSink') and an 'Allowed' allowance count bytes
-- as well as entries: a file counts its size, and a hard link to a file
-- counts the file's size again, since an extraction writes the file at
-- each of its paths.
--
-- A tree that is fetched is dated, as a t'DatedTree', by the newest of its
-- archive's entries, as upstream dates one: every entry counts, one that a
-- later entry replaces among them, and so does the top-level directory that
-- is taken as the root.
--
-- It reads the compressions gzip, bzip2, xz and zstd, and tar, and zip.
-- Upstream's libarchive also reads lzip, lzma, lz4, lzop, compress,
-- uuencode, RPM, lrzip and grzip streams, which this reads as an archive
-- it does not recognize, and the zip methods LZMA and PPMd, which it reads
-- as methods it does not support.
module Nix.Fetch.Archive
  ( -- * Failures
    FetchFailure (..),

    -- * The tar sink
    ArchiveEntry (..),
    ArchiveNode (..),
    ArchiveSink,
    emptySink,
    limitedSink,
    sinkEntry,
    sinkRemainingBytes,
    finishSink,
    DatedTree (..),
    finishDated,

    -- * Names
    refusedTreeName,

    -- * Unpacking
    Finish,
    Opening (..),
    Unpacking (..),
    Allowance (..),
    sinkedTree,
    readArchive,
    readZipArchive,
    drainFile,
    drainZip,
    unpackArchive,
    unpackArchiveFile,
    unpackDirectory,

    -- * Shared with the trust scan
    fileChunkBytes,
    leadBytes,
    peek,
    compressionLimit,
  )
where

import Control.Applicative ((<|>))
import Control.Monad ((>=>))
import Control.Monad.Except (ExceptT, runExceptT, throwError, withExceptT)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64, Word8)
import Nix.Compression.Stream (Compression (..), compressionMagicBytes, compressionOf, decodingFailure, withDecompressed)
import Nix.Fetch.Tar (FileStep (..), TarEntry (..), TarFailure (..), TarNode (..), TarStep (..), bidsAsTar, tarReader)
import Nix.Fetch.Tree (Blob (..), Tree (..), blobFile, dereferenceSingleton)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Fetch.Zip (Random (..), Reading (..), ZipBody (..), ZipFailure (..), ZipStep (..), seekableZip, startsZip, zipDecoders, zipReader)
import System.IO (Handle, IOMode (ReadMode, WriteMode), SeekMode (AbsoluteSeek), hFileSize, hSeek, withBinaryFile)

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | Why a fetch failed: upstream's message, and the lines of context
-- upstream gives it, outermost first.
data FetchFailure = FetchFailure
  { fetchTraces :: ![Text],
    fetchMessage :: !Text
  }
  deriving (Eq, Show)

-- | Placing entries, with the warnings it gives in order.
type Sinking = ExceptT FetchFailure (Writer [Text])

refuseWith :: Text -> Sinking a
refuseWith = throwError . FetchFailure []

-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | A path in an archive as upstream holds one: its components, with
-- empty ones and @.@ dropped and @..@ taking the one before it away.  Paths
-- order component by component, which sorts a separator before every
-- byte.
newtype ArchivePath = ArchivePath [ByteString]
  deriving (Eq, Ord, Show)

-- | An entry's path, read as upstream reads one under the root.
archivePath :: ByteString -> ArchivePath
archivePath raw = ArchivePath (reverse (foldl' step [] (BS.split slash raw)))
  where
    step kept component
      | BS.null component || component == "." = kept
      | component == ".." = drop 1 kept
      | otherwise = component : kept

-- | A path as upstream prints one: absolute, the root as @\/@.
renderArchivePath :: ArchivePath -> Text
renderArchivePath (ArchivePath components) = "/" <> T.intercalate "/" (map bytesToTextLossy components)

slash, backslash, colon, space, dot, upperA, upperZ, asciiCaseOffset :: Word8
slash = 0x2f
backslash = 0x5c
colon = 0x3a
space = 0x20
dot = 0x2e
upperA = 0x41
upperZ = 0x5a
asciiCaseOffset = 0x20

-- ---------------------------------------------------------------------------
-- The tar sink
-- ---------------------------------------------------------------------------

-- | An entry as the sink takes it: its path as the archive names it, what
-- it is, and when it was last modified, in seconds since the epoch.
data ArchiveEntry blob = ArchiveEntry
  { entryPath :: !ByteString,
    entryNode :: !(ArchiveNode blob),
    entryModified :: !Int64
  }
  deriving (Eq, Show)

-- | What an entry is.
data ArchiveNode blob
  = ArchiveFile !Bool !blob
  | ArchiveDirectory
  | ArchiveSymlink !ByteString
  | ArchiveHardLink !ByteString
  | -- | A device or a FIFO, by its file type.
    ArchiveSpecial !Int
  deriving (Eq, Show)

-- | The tree so far and the paths hard links have made one file.
data ArchiveSink blob = ArchiveSink
  { sinkRoot :: !(Tree blob),
    -- | The group each linked path is in.
    sinkGroupOf :: !(Map ArchivePath Int),
    -- | The paths of each group.
    sinkGroups :: !(Map Int (Set ArchivePath)),
    sinkNextGroup :: !Int,
    -- | The entries placed so far, and the most that may be.
    sinkPlaced :: !Int,
    sinkLimit :: !Int,
    -- | The bytes that may still be written to files, and how many bytes
    -- a file's blob holds.
    sinkBytes :: !Int64,
    sinkWeigh :: !(blob -> Int64),
    -- | The newest time of the entries placed, the epoch when none is later.
    sinkModified :: !Int64
  }

-- | Nothing placed yet: an empty root directory, to which any number of
-- entries may be added, of any size.
emptySink :: ArchiveSink blob
emptySink = limitedSink (const 0) maxBound maxBound

-- | Nothing placed yet, and no more than a count of bytes written to
-- files, and of entries, to be.  The first function says how many bytes a
-- file's blob holds, which a hard link writes again.
limitedSink :: (blob -> Int64) -> Int64 -> Int -> ArchiveSink blob
limitedSink weigh bytes entries = ArchiveSink (TreeDirectory Map.empty) Map.empty Map.empty 0 0 entries bytes weigh 0

-- | The bytes the sink still allows to be written to files.
sinkRemainingBytes :: ArchiveSink blob -> Int64
sinkRemainingBytes = sinkBytes

-- | Place an entry, as upstream's tar sink places one.  An entry past the
-- entry limit is refused, as the extraction budget of @builtin:unpack@
-- refuses one, and so is a file, or a hard link that copies one, that
-- takes more bytes than the sink has left.
sinkEntry :: ArchiveSink blob -> ArchiveEntry blob -> (Either FetchFailure (ArchiveSink blob), [Text])
sinkEntry sink entry
  | sinkPlaced sink >= sinkLimit sink =
      (Left (FetchFailure [] (budgetRefusal "entry" label)), [])
  | otherwise = runWriter (runExceptT (place sink {sinkPlaced = sinkPlaced sink + 1, sinkModified = max (sinkModified sink) (entryModified entry)}))
  where
    label = bytesToTextLossy (entryPath entry)
    path = archivePath (entryPath entry)
    place current = case entryNode entry of
      ArchiveFile executable blob -> charge label blob current >>= addNode path (TreeFile executable blob)
      ArchiveDirectory -> addNode path (TreeDirectory Map.empty) current
      ArchiveSymlink target -> addNode path (TreeSymlink target) current
      ArchiveHardLink target -> hardLink label path (archivePath target) current
      ArchiveSpecial fileType ->
        refuseWith ("file '" <> bytesToTextLossy (entryPath entry) <> "' in tarball has unsupported file type " <> T.pack (show fileType))

-- | Take a blob's bytes from what the sink allows, refusing at the entry
-- when they are more.
charge :: Text -> blob -> ArchiveSink blob -> Sinking (ArchiveSink blob)
charge label blob sink
  | size > sinkBytes sink = refuseWith (budgetRefusal "size" label)
  | otherwise = pure sink {sinkBytes = sinkBytes sink - size}
  where
    size = sinkWeigh sink blob

-- | What placing a node did to what was at its path.
data Placed = Added | Replaced | Unchanged

-- | Put a node at a path, making its parents directories as needed: the
-- last entry wins, a directory onto a directory changes nothing, and a
-- non-empty directory cannot be replaced.  Replacing a path a hard link
-- made one file with others unlinks it from them, with upstream's
-- warning.
addNode :: ArchivePath -> Tree blob -> ArchiveSink blob -> Sinking (ArchiveSink blob)
addNode path@(ArchivePath components) child sink = do
  (root, placed) <- either refuseWith pure (placeAt components (sinkRoot sink))
  let updated = sink {sinkRoot = root}
  case placed of
    Replaced -> unlinked path updated
    Added -> pure updated
    Unchanged -> pure updated
  where
    shown = renderArchivePath path
    notDirectory = "parent of '" <> shown <> "' is not a directory"
    placeAt remaining current = case (remaining, current) of
      ([], _) -> overwrite current
      ([name], TreeDirectory entries) -> case Map.lookup name entries of
        Nothing -> Right (TreeDirectory (Map.insert name child entries), Added)
        Just existing -> (\(node, placed) -> (TreeDirectory (Map.insert name node entries), placed)) <$> overwrite existing
      (name : deeper, TreeDirectory entries) ->
        (\(node, placed) -> (TreeDirectory (Map.insert name node entries), placed))
          <$> placeAt deeper (Map.findWithDefault (TreeDirectory Map.empty) name entries)
      (_, _) -> Left notDirectory
    overwrite existing = case (existing, child) of
      (TreeDirectory _, TreeDirectory _) -> Right (existing, Unchanged)
      (TreeDirectory entries, _)
        | not (Map.null entries) -> Left ("cannot create '" <> shown <> "', conflicting non-empty directory")
      _ -> Right (child, Replaced)

-- | Unlink a replaced path from the paths a hard link made the same file,
-- warning as upstream does; a path left alone in its group is linked to
-- nothing any more.
unlinked :: ArchivePath -> ArchiveSink blob -> Sinking (ArchiveSink blob)
unlinked path sink = case Map.lookup path (sinkGroupOf sink) of
  Nothing -> pure sink
  Just group -> do
    let others = Set.delete path (Map.findWithDefault Set.empty group (sinkGroups sink))
        groupOf = Map.delete path (sinkGroupOf sink)
    tell
      [ renderQuoted path
          <> " is replaced, though a hard link makes it the same file as "
          <> T.intercalate ", " (map renderQuoted (Set.toAscList others))
          <> ". Older versions of Nix resolved hard links differently, so this archive unpacks to a different store path than it used to."
      ]
    pure $
      if Set.size others < 2
        then sink {sinkGroupOf = foldr Map.delete groupOf (Set.toList others), sinkGroups = Map.delete group (sinkGroups sink)}
        else sink {sinkGroupOf = groupOf, sinkGroups = Map.insert group others (sinkGroups sink)}
  where
    renderQuoted p = "'" <> renderArchivePath p <> "'"

-- | Make a path a hard link to what its target is now, a file or a
-- symlink, and the two one file from then on.  The tree the sink makes is
-- written with each path's own bytes, so a link to a file takes the file's
-- bytes from what the sink allows, as the copy of one does in
-- @builtin:unpack@.
hardLink :: Text -> ArchivePath -> ArchivePath -> ArchiveSink blob -> Sinking (ArchiveSink blob)
hardLink label path target sink =
  withExceptT traced $ do
    node <- case lookupPath target (sinkRoot sink) of
      Nothing -> refuseWith "target does not exist"
      Just (TreeDirectory _) -> refuseWith "target is a directory"
      Just found -> pure found
    charged <- case node of
      TreeFile _ blob -> charge label blob sink
      _ -> pure sink
    placed <- addNode path node charged
    let (group, withTarget) = case Map.lookup target (sinkGroupOf placed) of
          Just existing -> (existing, placed)
          Nothing ->
            ( sinkNextGroup placed,
              placed
                { sinkGroupOf = Map.insert target (sinkNextGroup placed) (sinkGroupOf placed),
                  sinkGroups = Map.insert (sinkNextGroup placed) (Set.singleton target) (sinkGroups placed),
                  sinkNextGroup = sinkNextGroup placed + 1
                }
            )
    pure
      withTarget
        { sinkGroupOf = Map.insert path group (sinkGroupOf withTarget),
          sinkGroups = Map.adjust (Set.insert path) group (sinkGroups withTarget)
        }
  where
    traced (FetchFailure traces message) =
      FetchFailure (("while creating a hard link from '" <> renderArchivePath path <> "' to '" <> renderArchivePath target <> "'") : traces) message

-- | The node at a path, if there is one: none when something on the way
-- is not a directory.
lookupPath :: ArchivePath -> Tree blob -> Maybe (Tree blob)
lookupPath (ArchivePath components) = go components
  where
    go remaining current = case (remaining, current) of
      ([], _) -> Just current
      (name : deeper, TreeDirectory entries) -> Map.lookup name entries >>= go deeper
      (_, _) -> Nothing

-- | The tree the sink holds, as the entries made it.  A root an entry
-- replaced with something other than a directory is refused.
sinkedTree :: ArchiveSink blob -> Either FetchFailure (Tree blob)
sinkedTree sink = case sinkRoot sink of
  root@(TreeDirectory _) -> Right root
  _ -> Left (FetchFailure [] "the archive's root is not a directory")

-- | The tree the sink holds, the lone top-level directory taken as the
-- root when there is one.  A root an entry replaced with something other
-- than a directory is refused: upstream's tarball cache reads the root as
-- a Git tree, and fails on any other object.  So is a tree holding a name
-- that its tree builder refuses, at any depth, before anything is written.
finishSink :: ArchiveSink blob -> Either FetchFailure (Tree blob)
finishSink sink = sinkedTree sink >>= \root -> maybe (Right (dereferenceSingleton root)) (Left . FetchFailure []) (treeNameRefusal root)

-- | An archive's tree and when it was last modified, in seconds since the
-- epoch: the time of its newest entry, or 0 when none is later than that.
data DatedTree blob = DatedTree
  { datedTree :: !(Tree blob),
    datedModified :: !Int64
  }
  deriving (Eq, Show)

-- | The tree 'finishSink' gives, dated.
finishDated :: ArchiveSink blob -> Either FetchFailure (DatedTree blob)
finishDated sink = (`DatedTree` sinkModified sink) <$> finishSink sink

-- | Why the tree's first name that Git's tree builder refuses is
-- refused, if it holds one.  Upstream writes the tree's directories
-- depth first in name order, the names inside a directory before the
-- directory's own name, so the first refusal it meets is the one given.
treeNameRefusal :: Tree blob -> Maybe Text
treeNameRefusal tree = case tree of
  TreeDirectory entries -> firstJust (map entryRefusal (Map.toAscList entries))
  _ -> Nothing
  where
    entryRefusal (name, sub) = treeNameRefusal sub <|> nameRefusal name
    firstJust = foldr (<|>) Nothing
    nameRefusal name
      | refusedTreeName name = Just (treeBuilderRefusal name)
      | otherwise = Nothing

-- | Whether Git's tree builder refuses a name for an entry: any spelling
-- of @.git@ that NTFS reads as the same name, which it refuses on every
-- platform, so the name's case is not read, a short name @git~1@ stands
-- for it, trailing dots and spaces and a stream or separator after it
-- are ignored.  A build of its Git library for macOS also refuses spellings
-- with the code points HFS+ ignores, which is not checked here.
refusedTreeName :: ByteString -> Bool
refusedTreeName name = any reserved reservedNames
  where
    reserved candidate = case BS.splitAt (BS.length candidate) name of
      (lead, rest)
        | foldedAscii lead == candidate -> ignoredEnding rest
      _ -> False
    ignoredEnding rest = case BS.uncons rest of
      Just (c, _) | c == backslash || c == colon -> True
      _ -> BS.all (\c -> c == space || c == dot) rest
    foldedAscii = BS.map (\c -> if c >= upperA && c <= upperZ then c + asciiCaseOffset else c)
    reservedNames = [".git", "git~1"]

-- | Upstream's failure for a name its tree builder refuses.
treeBuilderRefusal :: ByteString -> Text
treeBuilderRefusal name =
  "adding '"
    <> shown
    <> "' to a tree builder: failed to insert entry: invalid name for a tree entry - "
    <> shown
    <> " (libgit2 error code = "
    <> T.pack (show treeErrorClass)
    <> ")"
  where
    shown = bytesToTextLossy name

-- | The class libgit2 gives an error in a tree.
treeErrorClass :: Int
treeErrorClass = 14

-- ---------------------------------------------------------------------------
-- Unpacking
-- ---------------------------------------------------------------------------

-- | What an unpacked archive gives, made of the sink once every entry is
-- placed: 'finishDated' for what upstream's tarball fetcher gives,
-- 'finishSink' for its tree alone, and 'sinkedTree' for the tree as the
-- entries made it.
type Finish blob result = ArchiveSink blob -> Either FetchFailure result

-- | How an archive came to be opened, which words the refusal of one no
-- format reader takes: upstream says it differently of an archive it
-- reads as a stream and of one it opens as a file.
data Opening = OpenedStream | OpenedFile
  deriving (Eq, Show)

-- | How much unpacking may produce: no bound, or no more than a count of
-- bytes written to files, which a hard link copying a file counts again,
-- and of entries placed.  A breach is a failure that names the entry it
-- came at.
data Allowance = Unbounded | Allowed !Int64 !Int
  deriving (Eq, Show)

-- | What an unpacking makes of an archive.
data Unpacking blob result = Unpacking
  { unpackOpening :: !Opening,
    unpackFinish :: !(Finish blob result),
    unpackAllowance :: !Allowance,
    -- | How many bytes a file's blob holds.
    unpackWeigh :: !(blob -> Int64)
  }

-- | The sink an unpacking starts with.
startSink :: Unpacking blob result -> ArchiveSink blob
startSink unpacking = case unpackAllowance unpacking of
  Unbounded -> emptySink
  Allowed bytes entries -> limitedSink (unpackWeigh unpacking) bytes entries

-- | How a breached allowance is told, whichever kind of limit it was.
budgetRefusal :: Text -> Text -> Text
budgetRefusal kind label = "extraction exceeds the " <> kind <> " budget at: " <> label

-- | Unpack the archive a source gives, as upstream's tarball fetcher does
-- for a download it reads as it arrives: the tree 'finishDated' makes.
unpackArchive :: FilePath -> IO ByteString -> IO ([Text], Either FetchFailure (DatedTree Blob))
unpackArchive = unpackStream ReadLikeLibarchive (Unpacking OpenedStream finishDated Unbounded blobBytes)

-- | The bytes a blob holds.
blobBytes :: Blob -> Int64
blobBytes = fromIntegral . blobSize

-- | Unpack the archive in a file, as upstream's tarball fetcher does for a
-- download of a @.zip@ URL, which it writes to a file first: libarchive
-- opens it by name, so a zip is read from its central directory when the
-- directory is where its end record says, and as a stream when it is not.
-- Anything else is read as 'unpackArchive' reads it.
unpackArchiveFile :: FilePath -> FilePath -> IO ([Text], Either FetchFailure (DatedTree Blob))
unpackArchiveFile = unpackFile ReadLikeLibarchive (Unpacking OpenedFile finishDated Unbounded blobBytes)

-- | Unpack the archive in a file into the tree its entries make, whole:
-- the archive's one top-level directory is not made the root, and a name
-- Git refuses is not refused, since no Git tree is built.  A zip is read
-- as Info-ZIP's @unzip@ reads one ('ReadLikeUnzip'), from its central
-- directory and from no other place, and is refused when it lists no
-- entry.  Anything else is read as a tar archive inside at most one
-- compression, as nixpkgs' unpack hands it to GNU tar.  Writing past the
-- allowance is a failure: the bytes of each file count against its bytes,
-- and a hard link counts the bytes of the file it copies, as each path of
-- the tree is written with its own.
unpackDirectory :: Allowance -> FilePath -> FilePath -> IO ([Text], Either FetchFailure (Tree Blob))
unpackDirectory allowance = unpackFile ReadLikeUnzip (Unpacking OpenedFile sinkedTree allowance blobBytes)

-- | The bytes of a file a read asks for at a time.
fileChunkBytes :: Int
fileChunkBytes = 65536

-- | The bytes of a tar header, the most libarchive's tar bidder reads of
-- an archive to take it.
tarHeaderBytes :: Int
tarHeaderBytes = 512

-- | The bytes of a stream looked at to tell what it is: enough for what
-- compression it has, and for whether it is a tar archive.
leadBytes :: Int
leadBytes = max compressionMagicBytes tarHeaderBytes

-- | Unpack the archive in a file.  A zip that no compression wraps, and
-- that is not the start of a tar archive, which libarchive prefers where
-- both bid, is read through the seeking reader, which a compressed stream
-- gives libarchive no way to seek in; any other archive is read as the
-- stream its bytes make.
unpackFile :: Reading -> Unpacking Blob result -> FilePath -> FilePath -> IO ([Text], Either FetchFailure result)
unpackFile reading unpacking scratch archive = withBinaryFile archive ReadMode $ \handle -> do
  size <- hFileSize handle
  lead <- BS.hGet handle tarHeaderBytes
  let streamed = hSeek handle AbsoluteSeek 0 >> unpackStream reading unpacking scratch (BS.hGetSome handle fileChunkBytes)
      random = Random (fromIntegral size) (\offset -> hSeek handle AbsoluteSeek (fromIntegral offset) >> pure (BS.hGetSome handle fileChunkBytes))
  if compressionOf lead == Uncompressed && not (tarBids lead)
    then
      seekableZip reading entryLimit zipDecoders random >>= \case
        Just start -> readZipArchive zipUnpacking (storeZip scratch) start
        Nothing -> case reading of
          ReadLikeLibarchive -> streamed
          ReadLikeUnzip -> pure ([], Left (tarFailure (unpackOpening unpacking) TarUnrecognized))
    else streamed
  where
    entryLimit = case unpackAllowance unpacking of
      Unbounded -> Nothing
      Allowed _ entries -> Just entries
    zipUnpacking = case reading of
      ReadLikeLibarchive -> unpacking
      ReadLikeUnzip -> unpacking {unpackFinish = refuseEmpty (unpackFinish unpacking)}
    refuseEmpty finish sink
      | sinkPlaced sink == 0 = Left (FetchFailure [] "zipfile is empty")
      | otherwise = finish sink

-- | Unpack the archive a source gives, writing each file's bytes to a
-- blob under the scratch directory, numbered in archive order, as they
-- arrive, and give its tree with the warnings unpacking gave, in order.
-- A file that would write more than the sink still allows is a failure
-- as it is written.  A corrupt compressed stream, an archive libarchive
-- would not read and an entry the sink refuses are failures; anything else
-- the source throws, a failed download among them, is left to the caller.
--
-- Read as libarchive reads, the compressions the bytes announce are
-- removed one inside another, refusing an archive inside more than
-- 'compressionLimit' of them, and what is left is read forward as a zip
-- when it starts one, unless it starts a tar archive, whose bid outranks
-- the zip bid of a stream, and as a tar archive otherwise.  Read for
-- nixpkgs' unpack ('ReadLikeUnzip'), which hands an archive that is not a
-- zip to GNU tar, one compression is removed and what is left is read as
-- a tar archive.  Each compression has a decoder of its own, all of them
-- live at once, so the bound an xz decoder's memory is held to
-- ("Nix.Compression.Stream") holds for each xz layer, not for them all.
unpackStream :: Reading -> Unpacking Blob result -> FilePath -> IO ByteString -> IO ([Text], Either FetchFailure result)
unpackStream reading unpacking scratch = unwrap layers
  where
    layers = case reading of
      ReadLikeLibarchive -> compressionLimit
      ReadLikeUnzip -> 1
    unwrap remaining source =
      decodingFailure (peek leadBytes source) >>= \case
        Left reason -> pure ([], Left (unreadable reason))
        Right (lead, replayed) -> case compressionOf lead of
          Uncompressed -> formatOf lead replayed
          compression
            | remaining > 0 -> withDecompressed compression replayed (unwrap (remaining - 1))
            | ReadLikeLibarchive <- reading -> pure ([], Left (FetchFailure [] (openFailure (unpackOpening unpacking) "Input requires too many filters for decoding")))
            | otherwise -> tarOf replayed
    formatOf lead bytes
      | ReadLikeLibarchive <- reading, startsZip lead, not (tarBids lead) = readZipArchive unpacking (storeZip scratch) (decodedSteps (zipReader zipDecoders bytes))
      | otherwise = tarOf bytes
    tarOf bytes =
      let pull = decodingFailure bytes
          store count allowed entry size contents = do
            let blob = Blob count size
            fmap (blob,) <$> withBinaryFile (blobFile scratch blob) WriteMode (fileSink allowed entry >=> \sink -> drainFile pull sink contents)
       in readArchive unpacking pull store

-- | The most compressions libarchive removes from an archive, one inside
-- another: it refuses the input once it has put 25 decompressing filters
-- in place, without asking whether the bytes need another, so an archive
-- inside 25 compressions is refused and one inside 24 is read.
compressionLimit :: Int
compressionLimit = 24

-- | Whether libarchive's tar bidder takes the bytes an archive starts
-- with, of which it needs a whole header.
tarBids :: ByteString -> Bool
tarBids lead = BS.length lead >= tarHeaderBytes && bidsAsTar (BS.take tarHeaderBytes lead)

-- | The steps of a zip read from bytes a decompressor gives, a decoder's
-- failure, which they throw, made the failure of the step it stops, so
-- that what the reading said before it is kept.
decodedSteps :: IO (ZipStep IO) -> IO (ZipStep IO)
decodedSteps steps =
  decodingFailure steps >>= \case
    Left reason -> pure (ZipFail (ZipUnreadable reason))
    Right (ZipFile entry body) -> pure (ZipFile entry (decodedBody body))
    Right (ZipOther entry node next) -> pure (ZipOther entry node (decodedSteps next))
    Right step -> pure step
  where
    decodedBody body =
      decodingFailure body >>= \case
        Left reason -> pure (ZipBodyFail (ZipUnreadable reason))
        Right (ZipChunk bytes next) -> pure (ZipChunk bytes (decodedBody next))
        Right (ZipEnd next) -> pure (ZipEnd (decodedSteps next))
        Right failed -> pure failed

-- | Write a zip file's contents to its blob, as 'drainZip' gives them.
storeZip :: FilePath -> Int -> Int64 -> TarEntry -> IO (ZipBody IO) -> IO (Either FetchFailure (Blob, IO (ZipStep IO)))
storeZip scratch count allowed entry start = do
  written <- withBinaryFile (blobFile scratch (Blob count 0)) WriteMode (fileSink allowed entry >=> \sink -> drainZip sink start)
  pure (first (Blob count) <$> written)

-- | Write a file's bytes to a handle, refusing the bytes that would be more
-- than the count allowed for the file.
fileSink :: Int64 -> TarEntry -> Handle -> IO (ByteString -> IO (Either FetchFailure ()))
fileSink allowed entry handle = do
  remaining <- newIORef allowed
  pure $ \bytes -> do
    left <- readIORef remaining
    let size = fromIntegral (BS.length bytes)
    if size > left
      then pure (Left (FetchFailure [] (budgetRefusal "size" (bytesToTextLossy (tarPath entry)))))
      else (writeIORef remaining $! left - size) >> Right <$> BS.hPut handle bytes

-- | Read an archive's entries into the sink, as upstream's tarball
-- fetcher hands them to its own: chunks come from the pull, which gives a
-- decoder's refusal as a value, and each regular file's contents go to
-- the blob the store makes of them, given the file's number in archive
-- order, the bytes the sink still allows it, its entry and its size.  The
-- warnings come in the order the archive gives them, a member's own before
-- what the sink says of it.
readArchive ::
  (Monad m) =>
  Unpacking blob result ->
  m (Either Text ByteString) ->
  (Int -> Int64 -> TarEntry -> Word64 -> FileStep -> m (Either FetchFailure (blob, TarStep))) ->
  m ([Text], Either FetchFailure result)
readArchive unpacking pull store = drive [] (startSink unpacking) 0 tarReader
  where
    finish = unpackFinish unpacking
    unrecognized = tarFailure (unpackOpening unpacking)
    -- Warnings are held newest first.
    drive !warnings !sink !count step = case step of
      TarAwait continue -> pull >>= either (stopped warnings . unreadable) (drive warnings sink count . continue)
      TarDone _ -> pure (reverse warnings, finish sink)
      TarFail failure -> stopped warnings (unrecognized failure)
      TarOther entry node next -> placing warnings sink count entry (otherNode node) next
      TarDisputed _ next -> drive warnings sink count next
      TarFile entry size contents ->
        store count (sinkRemainingBytes sink) entry size contents
          >>= either (stopped warnings) (\(blob, next) -> placing warnings sink (count + 1) entry (ArchiveFile (tarExecutable entry) blob) next)
    placing warnings sink count entry node next =
      let (given, placed) = placeEntry warnings sink entry node
       in either (stopped given) (\updated -> drive given updated count next) placed
    stopped warnings failure = pure (reverse warnings, Left failure)

-- | Read a zip archive's entries into the sink, as 'readArchive' reads a
-- tar's.  Each regular file's contents go to the blob the store makes of
-- them, given the file's number in archive order, the bytes the sink still
-- allows it, its entry and the action that starts them, and give the entry
-- after.
readZipArchive ::
  (Monad m) =>
  Unpacking blob result ->
  (Int -> Int64 -> TarEntry -> m (ZipBody m) -> m (Either FetchFailure (blob, m (ZipStep m)))) ->
  m (ZipStep m) ->
  m ([Text], Either FetchFailure result)
readZipArchive unpacking store start = start >>= drive [] (startSink unpacking) 0
  where
    finish = unpackFinish unpacking
    drive !warnings !sink !count step = case step of
      ZipDone -> pure (reverse warnings, finish sink)
      ZipFail failure -> stopped warnings (zipFailure failure)
      ZipOther entry node next -> placing warnings sink count entry (otherNode node) next
      ZipFile entry contents ->
        store count (sinkRemainingBytes sink) entry contents
          >>= either (stopped warnings) (\(blob, next) -> placing warnings sink (count + 1) entry (ArchiveFile (tarExecutable entry) blob) next)
    placing warnings sink count entry node next =
      let (given, placed) = placeEntry warnings sink entry node
       in either (stopped given) (\updated -> next >>= drive given updated count) placed
    stopped warnings failure = pure (reverse warnings, Left failure)

-- | Place one entry in the sink, with the warnings so far, newest first,
-- and those this entry gives: its own header's before what the sink says
-- of it.
placeEntry :: [Text] -> ArchiveSink blob -> TarEntry -> ArchiveNode blob -> ([Text], Either FetchFailure (ArchiveSink blob))
placeEntry warnings sink entry node = (foldl' held warnings given, placed)
  where
    (placed, sinkWarnings) = sinkEntry sink (ArchiveEntry (tarPath entry) node (tarModified entry))
    given = maybe [] (pure . memberWarning) (tarWarning entry) ++ sinkWarnings
    -- Each warning is forced as it is held, so what is held is text and
    -- not a thunk that keeps its entry alive.
    held acc warning = warning `seq` (warning : acc)
    memberWarning reason = "getting archive member '" <> bytesToTextLossy (tarPath entry) <> "': " <> reason

-- | An entry that is not a regular file, as the sink takes it.
otherNode :: TarNode -> ArchiveNode blob
otherNode node = case node of
  TarDirectory -> ArchiveDirectory
  TarSymlink target -> ArchiveSymlink target
  TarHardLink target -> ArchiveHardLink target
  TarSpecial fileType -> ArchiveSpecial fileType

-- | Hand a file's contents to the sink as they arrive, and give the
-- archive after them.  A sink that refuses some of them stops the file.
drainFile :: (Monad m) => m (Either Text ByteString) -> (ByteString -> m (Either FetchFailure ())) -> FileStep -> m (Either FetchFailure TarStep)
drainFile pull sink step = case step of
  FileAwait continue -> pull >>= either (pure . Left . unreadable) (drainFile pull sink . continue)
  FileChunk bytes rest -> sink bytes >>= either (pure . Left) (const (drainFile pull sink rest))
  FileEnd next -> pure (Right next)
  FileFail failure -> pure (Left (tarFailure OpenedStream failure))

-- | Hand a zip file's contents to the sink as the inflater gives them,
-- and give how many bytes there were and the entry after them.  A sink
-- that refuses some of them stops the file.
drainZip :: (Monad m) => (ByteString -> m (Either FetchFailure ())) -> m (ZipBody m) -> m (Either FetchFailure (Word64, m (ZipStep m)))
drainZip sink start = start >>= go 0
  where
    go !size step = case step of
      ZipChunk bytes next -> sink bytes >>= either (pure . Left) (const (next >>= go (size + fromIntegral (BS.length bytes))))
      ZipEnd next -> pure (Right (size, next))
      ZipBodyFail failure -> pure (Left (zipFailure failure))

-- | A zip's failure as a fetch failure: a header's or a file's contents' in
-- the words the same failure of a tar's reader takes, a refusal in the
-- words it gives, with nothing around them, and bytes that could not be
-- decompressed as a compressed stream the decoder refused.
zipFailure :: ZipFailure -> FetchFailure
zipFailure failure = case failure of
  ZipHeaderFailure name reason -> tarFailure OpenedStream (TarHeaderFailure name reason)
  ZipDataFailure reason -> tarFailure OpenedStream (TarDataFailure reason)
  ZipRefusal reason -> FetchFailure [] reason
  ZipUnreadable reason -> unreadable reason

-- | A compressed stream the decoder refused, as a fetch failure.
unreadable :: Text -> FetchFailure
unreadable reason = FetchFailure [] ("cannot read the archive: " <> reason)

-- | A reader's failure as a fetch failure.
tarFailure :: Opening -> TarFailure -> FetchFailure
tarFailure opening = FetchFailure [] . tarFailureMessage opening

-- | A reader's failure as upstream reports it: an input no format reader
-- takes as an archive it failed to open, a header that failed before the
-- entry had a name as a member it cannot name, one after as an archive it
-- failed to extract, and a body as a file it cannot read.
tarFailureMessage :: Opening -> TarFailure -> Text
tarFailureMessage opening failure = case failure of
  TarUnrecognized -> openFailure opening "Unrecognized archive format"
  TarHeaderFailure Nothing reason -> "cannot get archive member name: " <> reason
  TarHeaderFailure (Just _) reason -> "failed to extract archive (" <> reason <> ")"
  TarDataFailure reason -> "cannot read file from tarball: " <> reason

-- | Upstream's words for an archive libarchive failed to open, for the
-- reason given.
openFailure :: Opening -> Text -> Text
openFailure opening reason = case opening of
  OpenedStream -> "Failed to open archive (" <> reason <> ")"
  OpenedFile -> "failed to open archive: " <> reason

-- | Read at least @n@ bytes from a source, or all it has when it has
-- fewer, and give them with a source that gives them again first.
peek :: Int -> IO ByteString -> IO (ByteString, IO ByteString)
peek n source = do
  lead <- gather []
  pending <- newIORef (Just lead)
  let replayed =
        readIORef pending >>= \case
          Just bytes -> writeIORef pending Nothing >> if BS.null bytes then source else pure bytes
          Nothing -> source
  pure (lead, replayed)
  where
    gather held = do
      let have = BS.concat (reverse held)
      if BS.length have >= n
        then pure have
        else do
          chunk <- source
          if BS.null chunk then pure have else gather (chunk : held)
