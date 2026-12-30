{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- | Tests of the zip readers, as libarchive's two zip readers read an
-- archive: the entries a header gives, the contents of each as stored or
-- decoded, the checks made of them, what is passed over, and what a
-- damaged or unsupported archive is refused with, and a zip unpacked from
-- inside compressions.  The streaming reader reads the local headers
-- in the order they come; the seeking reader reads the central directory
-- first, which is where a file's mode and sizes are.  Archives are
-- written here, member by member, so every field a case turns on is set
-- where the case is.
module Test.Zip
  ( -- * Writing zip archives
    Ending (..),
    Member (..),
    OffsetField (..),
    Trailer (..),
    stored,
    deflated,
    directoryMember,
    withMode,
    withCentralMode,
    zipOf,
    zipEnding,
    gitArchive,

    -- * Tests
    testZipReader,
    testZipTimes,
  )
where

import qualified Codec.Compression.GZip as GZip
import qualified Codec.Compression.Lzma as Lzma
import qualified Codec.Compression.Zlib.Raw as Raw
import qualified Codec.Compression.Zstd as Zstd
import Control.Exception (evaluate)
import Control.Monad (void, when)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as BL
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int32, Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), getTimeZone, localTimeToUTC, utc)
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Types (CChar, CInt (..), CUInt (..))
import Foreign.ForeignPtr.Unsafe (unsafeForeignPtrToPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, minusPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Nix.Compression.Decoder (zstdOutputBytes)
import Nix.Compression.Stream (Compression (Gzip), withDecompressed)
import Nix.Fetch.Archive (Allowance (..), DatedTree (..), FetchFailure (..), Finish, Opening (..), Unpacking (..), drainZip, finishDated, readZipArchive, sinkedTree, unpackArchive, unpackArchiveFile, unpackDirectory)
import Nix.Fetch.Cover (coverAdd, emptyCover, spanOf)
import Nix.Fetch.Input (tarballParsedUrl, tarballUrl)
import Nix.Fetch.Tar (TarEntry (..))
import Nix.Fetch.Tree (Blob (..), Tree (..), blobFile)
import Nix.Fetch.Url (isZipUrl, runChecked)
import Nix.Fetch.Zip (DosTime (..), Random (..), Reading (..), ZipBody (..), ZipStep (..), crc32, crc32In, dosMoment, retainEntry, seekableZip, startsZip, zipDecoders, zipReader)
import Nix.Host (Host (..), currentHost)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafeDupablePerformIO)
import System.Mem (performMajorGC)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, quickCheckPasses, runTest, runTestM, withEnvVar)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Writing zip archives
-- ---------------------------------------------------------------------------

-- | Where a member's checksum and sizes are written.
data Trailer
  = -- | In its local header, and its central directory entry.
    InHeader
  | -- | In a data descriptor after its data, led by the descriptor's
    -- signature.
    DescriptorSigned
  | -- | In a data descriptor with no signature.
    DescriptorBare
  deriving (Eq, Show)

-- | A member to write: everything a case may need to set.
data Member = Member
  { memberName :: !ByteString,
    memberBody :: !ByteString,
    -- | The compression method written: 0 for stored, 8 for deflated, 12
    -- for bzip2, 93 for zstd or 95 for xz, which the body is compressed to
    -- match.
    memberMethod :: !Word16,
    memberTrailer :: !Trailer,
    memberFlags :: !Word16,
    memberExtra :: !ByteString,
    -- | The mode the member's central directory entry gives, and its local
    -- header's @xl@ extra field when 'memberModeInLocal' says so.
    memberMode :: !(Maybe Word16),
    memberModeInLocal :: !Bool,
    -- | Sizes written as Zip64 does: the 32-bit fields hold the marker and
    -- an extra field, or the descriptor, holds the eight-byte sizes.
    memberZip64 :: !Bool,
    -- | A checksum other than the body's, to write.
    memberCrc :: !(Maybe Word32),
    -- | The bytes after the data a descriptor is written for, or none.
    memberPayload :: !(Maybe ByteString),
    -- | The system the central directory entry says made the archive.
    memberSystem :: !Word8,
    -- | How the central directory entry gives the offset of the local header.
    memberOffset :: !OffsetField,
    -- | Extra field records written in the central directory entry only.
    memberCentralExtra :: !ByteString,
    -- | The MS-DOS time the local header gives, and the central directory
    -- entry's.
    memberDosTime :: !Word32,
    memberCentralDosTime :: !Word32
  }

-- | How a central directory entry gives where its local header is.
data OffsetField
  = -- | In its 32-bit field.
    OffsetNarrow
  | -- | In a Zip64 extra field, the 32-bit field holding the marker.
    OffsetWide
  | -- | In a Zip64 extra field, as the offset given and not the real one.
    OffsetWideAt !Int

member :: Word16 -> ByteString -> ByteString -> Member
member method name body = Member name body method InHeader 0 BS.empty Nothing True False Nothing Nothing unixSystem OffsetNarrow BS.empty dosEpoch dosEpoch

-- | The system byte of Unix, which the members are written as made by.
unixSystem :: Word8
unixSystem = 3

-- | The bytes of a local file header before its name.
localHeaderSize :: Int
localHeaderSize = 30

-- | The bytes of an end record before its comment.
endRecordSize :: Int
endRecordSize = 22

-- | The bytes of a signature, after which a Zip64 end record writes its
-- size.
signatureSize :: Int
signatureSize = 4

-- | The bytes of an extra field record before its body: its id and its
-- size.
extraRecordSize :: Int
extraRecordSize = 4

-- | The id of an extra field record that no reader gives a meaning to.
unknownRecord :: Word16
unknownRecord = 0x9999

-- | The flag a header sets to say its checksum and sizes follow its data.
flagSizesFollow :: Word16
flagSizesFollow = 8

-- | Where a local file header writes its checksum and its compressed size,
-- which an uncompressed size follows, and where a central directory header
-- writes its checksum, its two sizes, its comment's length and the offset
-- of its local header.
localChecksumField, localCompressedField, centralChecksumField, centralCompressedField, centralUncompressedField, centralCommentLengthField, centralOffsetField :: Int
localChecksumField = 14
localCompressedField = 18
centralChecksumField = 16
centralCompressedField = 20
centralUncompressedField = 24
centralCommentLengthField = 32
centralOffsetField = 42

-- | The size field in a header that is all ones: it stands for a size that
-- a Zip64 extra field gives.
sizeMarker :: Word32
sizeMarker = 0xffffffff

-- | The bytes a central directory entry gives as the size of data that its
-- local header says is one byte, so that the data reaches into the header
-- of the entry after it.
reachingBytes :: Int
reachingBytes = 20

-- | The bytes a case adds to each of the name and the extra field of an
-- entry whose local header must be longer than the data it holds.
headerPadding :: Int
headerPadding = 40

-- | The bytes of a Zip64 end record before its extensible data sector, and
-- the number its size field holds when it has no such sector: the size
-- leaves out the signature and the size field itself.
zip64RecordSize, zip64RecordRemainder :: Int
zip64RecordSize = 56
zip64RecordRemainder = zip64RecordSize - 12

-- | A member stored as it is.
stored :: ByteString -> ByteString -> Member
stored = member 0

-- | A member deflated.
deflated :: ByteString -> ByteString -> Member
deflated = member 8

-- | A member compressed by the method given.
compressedWith :: Word16 -> ByteString -> ByteString -> Member
compressedWith = member

-- | A directory member, whose name ends in a slash.
directoryMember :: ByteString -> Member
directoryMember name = stored (name <> "/") BS.empty

-- | A member with the @xl@ extra field that gives it a Unix mode, which
-- its central directory entry gives too.
withMode :: Word16 -> Member -> Member
withMode mode m = m {memberMode = Just mode}

-- | A member whose mode only its central directory entry gives, as Git's
-- @archive@ writes one.
withCentralMode :: Word16 -> Member -> Member
withCentralMode mode m = m {memberMode = Just mode, memberModeInLocal = False}

littleEndian16 :: Word16 -> ByteString
littleEndian16 = BL.toStrict . B.toLazyByteString . B.word16LE

littleEndian32 :: Word32 -> ByteString
littleEndian32 = BL.toStrict . B.toLazyByteString . B.word32LE

littleEndian64 :: Int -> ByteString
littleEndian64 = BL.toStrict . B.toLazyByteString . B.word64LE . fromIntegral

-- | The bytes a member's data takes, compressed as its method says.
payloadOf :: Member -> ByteString
payloadOf m = fromMaybe (compressedAs (memberMethod m) (memberBody m)) (memberPayload m)

-- | Bytes compressed by a zip method: deflated, bzip2, zstd or xz, and as
-- they are by any other.
compressedAs :: Word16 -> ByteString -> ByteString
compressedAs method bytes = case method of
  8 -> BL.toStrict (Raw.compress (BL.fromStrict bytes))
  12 -> bzip2Compressed bytes
  93 -> Zstd.compress zstdDefaultLevel bytes
  95 -> BL.toStrict (Lzma.compress (BL.fromStrict bytes))
  _ -> bytes

-- | The level the @zstd@ tool compresses at unless told otherwise.
zstdDefaultLevel :: Int
zstdDefaultLevel = 3

-- | libbz2's compression of a buffer into a buffer, which the library
-- nova-nix decodes bzip2 with holds.
foreign import ccall unsafe "bzlib.h BZ2_bzBuffToBuffCompress"
  c_bzBuffToBuffCompress :: Ptr CChar -> Ptr CUInt -> Ptr CChar -> CUInt -> CInt -> CInt -> CInt -> IO CInt

-- | Bytes as bzip2 compresses them, in blocks of its largest size.
bzip2Compressed :: ByteString -> ByteString
bzip2Compressed bytes = unsafeDupablePerformIO $
  -- libbz2 compresses only the bytes it is given into a buffer of its own
  -- bound, a hundredth larger and 600 bytes, so the call has no effect for
  -- the pure caller to see.
  BS.useAsCStringLen bytes $ \(input, size) -> alloca $ \written -> do
    let room = size + size `div` 100 + 600
    poke written (fromIntegral room)
    BSI.createAndTrim room $ \output -> do
      status <- c_bzBuffToBuffCompress (castPtr output) written input (fromIntegral size) 9 0 0
      when (status /= 0) (ioError (userError ("bzip2 compression failed with status " <> show status)))
      fromIntegral <$> peek written

-- | An extra field record: its id, then its body.
record :: Word16 -> ByteString -> ByteString
record ident body = littleEndian16 ident <> littleEndian16 (fromIntegral (BS.length body)) <> body

-- | libarchive's @xl@ extra field giving a Unix mode: a bitmap of the
-- version made by and the external attributes, then both, Unix's and the
-- mode in the attributes' high half.
attributesRecord :: Word16 -> ByteString
attributesRecord mode = record 0x6c78 (BS.pack [0x05] <> littleEndian16 0x0314 <> littleEndian32 (fromIntegral mode `shiftL` 16))

-- | The extra field a member is written with.
extraOf :: Member -> ByteString
extraOf m = memberExtra m <> modeRecord <> zip64Record
  where
    modeRecord = case memberMode m of
      Just mode | memberModeInLocal m -> attributesRecord mode
      _ -> BS.empty
    zip64Record
      | memberZip64 m && memberTrailer m == InHeader = record 0x0001 (littleEndian64 (BS.length (memberBody m)) <> littleEndian64 (BS.length (payloadOf m)))
      | memberZip64 m = record 0x0001 (BS.replicate 16 0)
      | otherwise = BS.empty

-- | A member's local file header, data and descriptor.
localEntry :: Member -> ByteString
localEntry m =
  BS.concat
    [ "PK\x03\x04",
      littleEndian16 20,
      littleEndian16 flags,
      littleEndian16 (memberMethod m),
      littleEndian32 (memberDosTime m),
      littleEndian32 (if inHeader then crc else 0),
      sizeField (if inHeader then BS.length payload else 0),
      sizeField (if inHeader then BS.length (memberBody m) else 0),
      littleEndian16 (fromIntegral (BS.length (memberName m))),
      littleEndian16 (fromIntegral (BS.length extra)),
      memberName m,
      extra,
      payload,
      descriptor
    ]
  where
    inHeader = memberTrailer m == InHeader
    payload = payloadOf m
    extra = extraOf m
    crc = fromMaybe (crc32 (memberBody m)) (memberCrc m)
    flags = memberFlags m .|. (if inHeader then 0 else 8)
    sizeField size
      | memberZip64 m = littleEndian32 0xffffffff
      | otherwise = littleEndian32 (fromIntegral size)
    wide
      | memberZip64 m = littleEndian64
      | otherwise = littleEndian32 . fromIntegral
    descriptor = case memberTrailer m of
      InHeader -> BS.empty
      DescriptorSigned -> descriptorSignature <> descriptorFields
      DescriptorBare -> descriptorFields
    descriptorFields = littleEndian32 crc <> wide (BS.length payload) <> wide (BS.length (memberBody m))

-- | What opens a data descriptor that has a signature.
descriptorSignature :: ByteString
descriptorSignature = "PK\x07\x08"

-- | The first of January 1980 at midnight, the time a member is stamped
-- with unless a case gives another.
dosEpoch :: Word32
dosEpoch = 0x00210000

-- | The central directory header of a member written at an offset.
centralEntry :: Int -> Member -> ByteString
centralEntry offset m =
  BS.concat
    [ "PK\x01\x02",
      littleEndian16 (fromIntegral (memberSystem m) `shiftL` 8 .|. 20),
      littleEndian16 20,
      littleEndian16 (memberFlags m .|. (if memberTrailer m == InHeader then 0 else 8)),
      littleEndian16 (memberMethod m),
      littleEndian32 (memberCentralDosTime m),
      littleEndian32 (fromMaybe (crc32 (memberBody m)) (memberCrc m)),
      littleEndian32 (fromIntegral (BS.length (payloadOf m))),
      littleEndian32 (fromIntegral (BS.length (memberBody m))),
      littleEndian16 (fromIntegral (BS.length (memberName m))),
      littleEndian16 (fromIntegral (BS.length extra)),
      littleEndian16 0,
      littleEndian16 0,
      littleEndian16 0,
      littleEndian32 (fromIntegral (fromMaybe 0o100644 (memberMode m)) `shiftL` 16),
      littleEndian32 offsetField,
      memberName m,
      extra
    ]
  where
    extra = offsetExtra <> memberCentralExtra m
    (offsetField, offsetExtra) = case memberOffset m of
      OffsetNarrow -> (fromIntegral offset, BS.empty)
      OffsetWide -> (0xffffffff, record 0x0001 (littleEndian64 offset))
      OffsetWideAt given -> (0xffffffff, record 0x0001 (littleEndian64 given))

-- | How an archive's central directory and end are written.
data Ending
  = -- | The directory in the order of the members, and the ordinary end
    -- record.
    Ordinary
  | -- | The directory in the opposite order.
    Reversed
  | -- | A Zip64 end record and its locator, and an ordinary end record
    -- whose fields hold the markers that say to read those.
    Wide
  | -- | The ordinary end record, with a comment of the bytes given after
    -- it.
    Commented !Int
  | -- | The ordinary end record, with the bytes given as its comment.
    Annotated !ByteString
  | -- | 'Wide', with the bytes given as the Zip64 end record's extensible
    -- data sector, which follows its fixed fields.
    WideHolding !ByteString

-- | A zip archive of the members, in order, with its central directory
-- and end record, so another reader takes it for a zip too.
zipOf :: [Member] -> ByteString
zipOf = zipEnding Ordinary

-- | What Git's @archive@ writes for a directory @pkg@ holding a file, an
-- executable and a link to the file: every mode in the central directory
-- only.
gitArchive :: ByteString
gitArchive =
  zipOf
    [ withCentralMode 0o040755 (directoryMember "pkg"),
      withCentralMode 0o100644 (deflated "pkg/a.txt" "alpha alpha alpha alpha"),
      withCentralMode 0o100755 (stored "pkg/run" "#!/bin/sh\n"),
      withCentralMode 0o120777 (stored "pkg/link" "a.txt")
    ]

-- | A zip archive of the members with the ending given.
zipEnding :: Ending -> [Member] -> ByteString
zipEnding ending members = BS.concat (locals ++ [central, end])
  where
    locals = map localEntry members
    offsets = scanl (+) 0 (map BS.length locals)
    entries = zipWith centralEntry offsets members
    central = BS.concat (case ending of Reversed -> reverse entries; _ -> entries)
    count = fromIntegral (length members)
    directoryOffset = sum (map BS.length locals)
    comment = case ending of
      Commented size -> BS.replicate size 0x2e
      Annotated bytes -> bytes
      _ -> BS.empty
    extensible = case ending of
      WideHolding bytes -> bytes
      _ -> BS.empty
    endRecord entriesField sizeField offsetField =
      BS.concat
        [ "PK\x05\x06",
          littleEndian16 0,
          littleEndian16 0,
          littleEndian16 entriesField,
          littleEndian16 entriesField,
          littleEndian32 sizeField,
          littleEndian32 offsetField,
          littleEndian16 (fromIntegral (BS.length comment)),
          comment
        ]
    -- The Zip64 record's fixed fields, then the locator that points at it.
    wideRecord =
      BS.concat
        [ "PK\x06\x06",
          littleEndian64 (zip64RecordRemainder + BS.length extensible),
          littleEndian16 0x0314,
          littleEndian16 45,
          littleEndian32 0,
          littleEndian32 0,
          littleEndian64 (length members),
          littleEndian64 (length members),
          littleEndian64 (BS.length central),
          littleEndian64 directoryOffset,
          extensible
        ]
    locator = BS.concat ["PK\x06\x07", littleEndian32 0, littleEndian64 (directoryOffset + BS.length central), littleEndian32 1]
    wideEnd = wideRecord <> locator <> endRecord 0xffff 0xffffffff 0xffffffff
    end = case ending of
      Wide -> wideEnd
      WideHolding _ -> wideEnd
      _ -> endRecord count (fromIntegral (BS.length central)) (fromIntegral directoryOffset)

-- ---------------------------------------------------------------------------
-- Reading an archive in memory
-- ---------------------------------------------------------------------------

-- | A pull source that gives the chunks in order, then the end.
chunkSource :: [ByteString] -> IO (IO ByteString)
chunkSource chunks = do
  remaining <- newIORef chunks
  pure $ atomicModifyIORef' remaining $ \case
    chunk : rest -> (rest, chunk)
    [] -> ([], BS.empty)

-- | Keep a file's contents as they are, as the blob of a tree of bytes.
holdContents :: Int -> Int64 -> TarEntry -> IO (ZipBody IO) -> IO (Either FetchFailure (ByteString, IO (ZipStep IO)))
holdContents _ _ _ start = do
  held <- newIORef []
  written <- drainZip (\bytes -> Right <$> modifyIORef' held (bytes :)) start
  contents <- BS.concat . reverse <$> readIORef held
  pure (fmap (\(_, next) -> (contents, next)) written)

-- | Read an archive fed in the chunks given, as a stream, each file's
-- contents kept as its blob, and make the tree as the finish says.
readChunks :: Finish ByteString result -> [ByteString] -> IO ([Text], Either FetchFailure result)
readChunks finish chunks = do
  pull <- chunkSource chunks
  readZipArchive (Unpacking OpenedStream finish Unbounded (const 0)) holdContents (zipReader zipDecoders pull)

-- | Read an archive through the seeking reader, as an archive in a file is
-- read, with the bytes served in pieces of the size given.  Nothing is the
-- reader not taking the archive, which is then read as a stream.
readSeeking :: Int -> Finish ByteString result -> ByteString -> IO (Maybe ([Text], Either FetchFailure result))
readSeeking = readSeekingAs ReadLikeLibarchive Nothing Unbounded

-- | 'readSeeking' as the reading given reads, with the limit of entries the
-- reader holds of the directory, and the consumer held to an allowance.
readSeekingAs :: Reading -> Maybe Int -> Allowance -> Int -> Finish ByteString result -> ByteString -> IO (Maybe ([Text], Either FetchFailure result))
readSeekingAs reading limit allowance piece finish bytes = do
  started <- seekableZip reading limit zipDecoders (Random (fromIntegral (BS.length bytes)) open)
  traverse (readZipArchive (Unpacking OpenedFile finish allowance (const 0)) holdContents) started
  where
    open offset = chunkSource (chunkedBy [piece] (BS.drop (fromIntegral offset) bytes))

-- | The seeking reader over an archive whose medium fails the read of any
-- offset at or past the archive's end, as a seek there may fail on a disk.
guardedTree :: ByteString -> IO (Either Text (Tree ByteString))
guardedTree bytes = do
  started <- seekableZip ReadLikeLibarchive Nothing zipDecoders (Random size open)
  maybe (pure (Left "not taken")) (fmap (either (Left . fetchMessage) Right . snd) . readZipArchive (Unpacking OpenedFile sinkedTree Unbounded (const 0)) holdContents) started
  where
    size = fromIntegral (BS.length bytes)
    open offset
      | offset >= size = ioError (userError "opened an offset past the archive's end")
      | otherwise = chunkSource (chunkedBy [seekingPiece] (BS.drop (fromIntegral offset) bytes))

-- | The warnings and the tree the seeking reader gives of an archive.
seekingWarned :: ByteString -> IO (Maybe ([Text], Either Text (Tree ByteString)))
seekingWarned bytes = fmap (fmap (either (Left . fetchMessage) Right)) <$> readSeeking seekingPiece sinkedTree bytes

-- | The tree the seeking reader makes of an archive as the reading given
-- reads it, or why it is refused, or that it does not take the archive.
seekingTreeAs :: Reading -> ByteString -> IO (Either Text (Tree ByteString))
seekingTreeAs reading bytes =
  maybe (Left "not taken") (either (Left . fetchMessage) Right . snd) <$> readSeekingAs reading Nothing Unbounded seekingPiece sinkedTree bytes

-- | The bytes the live heap holds after a collection frees all that
-- nothing refers to.
liveHeapBytes :: IO Word64
liveHeapBytes = do
  performMajorGC
  gcdetails_live_bytes . gc <$> getRTSStats

-- | The most the live heap rose above its size at the start while the
-- archive's one file came through the streaming reader, sampled each time
-- 'heapSampleBytes' more of the file's contents had come, with the file's
-- size.
heapRiseStreaming :: ByteString -> IO (Either Text (Word64, Int))
heapRiseStreaming archive = do
  baseline <- liveHeapBytes
  pull <- chunkSource (chunkedBy [heapStreamPiece] archive)
  zipReader zipDecoders pull >>= \case
    ZipFile _ start -> start >>= go baseline 0 0
    _ -> pure (Left "the archive's first entry is not a file")
  where
    go baseline !total !peak = \case
      ZipChunk chunk next -> do
        let size = total + BS.length chunk
        sampled <- if size `div` heapSampleBytes > total `div` heapSampleBytes then Just <$> liveHeapBytes else pure Nothing
        next >>= go baseline size (maybe peak (max peak . risenAbove baseline) sampled)
      ZipEnd _ -> pure (Right (peak, total))
      ZipBodyFail failure -> pure (Left (T.pack (show failure)))

-- | An archive that lists one member a number of times, each listing at
-- its own local header, and where its central directory starts.  The
-- directory's headers carry the extra field given.
relisted :: Int -> ByteString -> (ByteString, Int)
relisted count centralExtra = archive `seq` (archive, directoryStart)
  where
    archive = BS.concat (locals ++ [central, endRecordOf count (BS.length central) directoryStart])
    listed = (stored (BS.replicate relistedNameBytes 0x61) "x") {memberCentralExtra = centralExtra}
    locals = replicate count (localEntry listed)
    directoryStart = sum (map BS.length locals)
    central = BS.concat (zipWith centralEntry (scanl (+) 0 (map BS.length locals)) (replicate count listed))

-- | How many times 'relisted' lists its member: more than a few chunks of
-- directory, and fewer than an end record's 16-bit count holds.
relistedCount :: Int
relistedCount = 60000

-- | The length of the name of the member 'relisted' lists.
relistedNameBytes :: Int
relistedNameBytes = 100

-- | The size of the chunks the directory is read in when the heap is
-- measured.
directoryPiece :: Int
directoryPiece = 262144

-- | Which chunk of the directory the heap is measured at: most of the way
-- through it, with chunks still to come, so that whatever the reader keeps
-- of the headers it has passed has added up.
directorySampleChunk :: Int
directorySampleChunk = 30

-- | The heap's rise above its size at the start, at the moment the seeking
-- reader asks for a chunk of the central directory, under the limit of
-- entries given, as the archive, whose directory starts where the offset
-- says, is read through.  Nothing when the directory has not so many chunks.
heapRiseInDirectory :: Maybe Int -> (ByteString, Int) -> IO (Maybe Word64)
heapRiseInDirectory limit (archive, directoryAt) = do
  baseline <- liveHeapBytes
  risen <- newIORef Nothing
  pulls <- newIORef (0 :: Int)
  let open offset = do
        source <- chunkSource (chunkedBy [directoryPiece] (BS.drop (fromIntegral offset) archive))
        pure $
          if fromIntegral offset == directoryAt
            then do
              count <- atomicModifyIORef' pulls (\seen -> (seen + 1, seen + 1))
              when (count == directorySampleChunk) $ do
                live <- liveHeapBytes
                writeIORef risen (Just (risenAbove baseline live))
              source
            else source
  started <- seekableZip ReadLikeLibarchive limit zipDecoders (Random (fromIntegral (BS.length archive)) open)
  void (maybe (pure ([], Right (TreeDirectory Map.empty))) (readZipArchive (Unpacking OpenedFile sinkedTree Unbounded (const 0)) holdContents) started)
  readIORef risen

-- | A mebibyte.
mebibyte :: Int
mebibyte = 1024 * 1024

-- | How many bytes of a file's contents come between samples of the heap.
heapSampleBytes :: Int
heapSampleBytes = 16 * mebibyte

-- | The size of the chunks an archive is streamed in when the heap is measured.
heapStreamPiece :: Int
heapStreamPiece = 65536

-- | The most the heap may rise, over a file of tens of megabytes, while the
-- reader streams it: far under the file's size, since the reader holds
-- none of what it has passed.
heapRiseLimit :: Word64
heapRiseLimit = fromIntegral (8 * mebibyte)

-- | The most the heap may rise, most of the way through a directory of tens
-- of thousands of headers read under a limit of two entries: the headers
-- passed are not kept, in whole or as unevaluated work.
heapDirectoryLimit :: Word64
heapDirectoryLimit = fromIntegral (4 * mebibyte)

-- | The most the heap may rise for the Unicode path fields of a central
-- directory's headers, which are a few bytes each and name nothing, where
-- keeping the chunks they were read from would cost most of a directory.
heapUnicodeLimit :: Word64
heapUnicodeLimit = fromIntegral mebibyte

-- | Run a test of the heap, which fails when the runtime keeps no statistics.
measuringHeap :: IO TestResult -> IO TestResult
measuringHeap test = do
  enabled <- getRTSStatsEnabled
  if enabled then test else pure (Fail "the runtime's statistics are off, which the suite's -T turns on")

-- | Stream a file of zeros of the size given, which the member maker writes
-- with its sizes after its data, and say whether the heap stayed under
-- 'heapRiseLimit'.  A reader that kept what it passed would hold a file's
-- worth.
heapCase :: Text -> Int -> (ByteString -> ByteString -> Member) -> IO TestResult
heapCase label size makeMember = measuringHeap $ do
  archive <- evaluate (zipOf [(makeMember "z" (BS.replicate size 0)) {memberTrailer = DescriptorSigned}])
  outcome <- heapRiseStreaming archive
  pure $ case outcome of
    Left failure -> Fail (label <> ": " <> failure)
    Right (rise, total) -> assertEqual (label <> ": the heap rose by " <> T.pack (show rise) <> " bytes") (size, True) (total, rise <= heapRiseLimit)

-- | How far the live heap is above a baseline, or none when it is below.
risenAbove :: Word64 -> Word64 -> Word64
risenAbove baseline live
  | live > baseline = live - baseline
  | otherwise = 0

-- | The bytes of zeros 'passedArchive' passes over.
passedBytes :: Int
passedBytes = 64 * mebibyte

-- | A zip whose first entry is a stored directory with its sizes after its
-- data, 'passedBytes' of zeros that hold no descriptor signature, then the
-- descriptor, and a file named @f@.  The zeros are one chunk repeated, so
-- the archive is never held at its size.
passedArchive :: BL.ByteString
passedArchive = BL.fromChunks (opening : replicate (passedBytes `div` heapStreamPiece) (BS.replicate heapStreamPiece 0) ++ [closing, localEntry (stored "f" "x")])
  where
    (opening, closing) = BS.breakSubstring descriptorSignature (localEntry ((directoryMember "d") {memberTrailer = DescriptorSigned}))

-- | The most the live heap rose above its size at the start while the
-- streaming reader passed over the directory of 'passedArchive' read from
-- the gzip stream given, sampled each time 'heapSampleBytes' more of the
-- decompressed bytes had been read, and the path of the entry after the
-- directory, or why there is none.
heapRiseSkipping :: ByteString -> IO (Word64, Either Text ByteString)
heapRiseSkipping gzipped = do
  baseline <- liveHeapBytes
  source <- chunkSource [gzipped]
  pulled <- newIORef 0
  peak <- newIORef 0
  let sampled pull = do
        chunk <- pull
        before <- readIORef pulled
        let total = before + BS.length chunk
        writeIORef pulled total
        when (total `div` heapSampleBytes > before `div` heapSampleBytes) $ do
          live <- liveHeapBytes
          modifyIORef' peak (max (risenAbove baseline live))
        pure chunk
  outcome <- withDecompressed Gzip source $ \pull ->
    zipReader zipDecoders (sampled pull) >>= \case
      ZipOther _ _ next ->
        next >>= \case
          ZipFile entry _ -> pure (Right (tarPath entry))
          _ -> pure (Left "the entry after the directory is not a file")
      _ -> pure (Left "the archive's first entry is not a directory")
  rise <- readIORef peak
  pure (rise, outcome)

-- | The tree an archive's entries make, or why they are refused.
treeOf :: ByteString -> IO (Either Text (Tree ByteString))
treeOf bytes = either (Left . fetchMessage) Right . snd <$> readChunks sinkedTree [bytes]

-- | The tree the seeking reader makes of an archive's entries, or why it is
-- refused, or that it does not take the archive.
seekingTree :: ByteString -> IO (Either Text (Tree ByteString))
seekingTree bytes =
  maybe (Left "not taken") (either (Left . fetchMessage) Right . snd) <$> readSeeking seekingPiece sinkedTree bytes

-- | The bytes the seeking reader is served at a time, few enough that
-- every header and record is read across pieces.
seekingPiece :: Int
seekingPiece = 7

-- | A zstd frame of one segment whose blocks each repeat a byte, by their
-- sizes and bytes, as an RLE block holds them: four bytes a block.
zstdRleFrame :: [(Int, Word8)] -> ByteString
zstdRleFrame blocks = zstdFrameHeader (sum (map fst blocks)) <> BS.concat (zipWith block [1 :: Int ..] blocks)
  where
    block index (size, byte) = zstdBlockHeader (index == length blocks) zstdRleBlock size <> BS.singleton byte

-- | A zstd frame of one segment holding the bytes in one stored block,
-- which a decoder gives out as the block's bytes arrive.
zstdRawFrame :: ByteString -> ByteString
zstdRawFrame bytes = zstdFrameHeader (BS.length bytes) <> zstdBlockHeader True zstdRawBlock (BS.length bytes) <> bytes

-- | A zstd skippable frame of the count of zero bytes given.
zstdSkippableFrame :: Int -> ByteString
zstdSkippableFrame count = littleEndian32 0x184D2A50 <> littleEndian32 (fromIntegral count) <> BS.replicate count 0

-- | A zstd frame's header: its magic, a descriptor of one segment with a
-- four-byte content size, and the size.
zstdFrameHeader :: Int -> ByteString
zstdFrameHeader size = littleEndian32 0xFD2FB528 <> BS.singleton 0xA0 <> littleEndian32 (fromIntegral size)

-- | A zstd block's three-byte header: whether it is the frame's last, its
-- type, and its size.
zstdBlockHeader :: Bool -> Word32 -> Int -> ByteString
zstdBlockHeader isLast kind size = BS.take 3 (littleEndian32 (fromIntegral size `shiftL` 3 .|. kind `shiftL` 1 .|. (if isLast then 1 else 0)))

-- | The zstd block types of stored bytes and of a byte repeated.
zstdRawBlock, zstdRleBlock :: Word32
zstdRawBlock = 0
zstdRleBlock = 1

-- | Bytes of the given count that compress well: a short pattern,
-- repeated.
repeated :: Int -> ByteString
repeated count = BS.take count (BS.concat (replicate (count `div` 8 + 1) "abcdefgh"))

-- | The start of an xz stream whose one block asks for an LZMA2 dictionary of
-- 2 GiB, more memory than an xz entry's decoder may take: the stream header,
-- for a CRC-32 check, and the block header of one filter, which a decoder
-- refuses on reading it, before it allocates the dictionary.
xzNeedingMemory :: ByteString
xzNeedingMemory = streamHeader <> blockHeader
  where
    streamFlags = BS.pack [0x00, 0x01]
    streamHeader = BS.pack [0xFD, 0x37, 0x7A, 0x58, 0x5A, 0x00] <> streamFlags <> littleEndian32 (crc32 streamFlags)
    -- The block header's size in fours less one (12 bytes with its CRC-32),
    -- its flags (one filter, no sizes), the LZMA2 filter's id, the size of
    -- its properties, its property, a dictionary size code whose size is
    -- 2 << 30 bytes, and the padding to a multiple of four.
    blockFields = BS.pack [0x02, 0x00, 0x21, 0x01, 0x26, 0x00, 0x00, 0x00]
    blockHeader = blockFields <> littleEndian32 (crc32 blockFields)

-- | A directory of entries.
dir :: [(ByteString, Tree blob)] -> Tree blob
dir = TreeDirectory . Map.fromList

plain :: ByteString -> Tree ByteString
plain = TreeFile False

-- | The tree the members make.
treeOfMembers :: [Member] -> IO (Either Text (Tree ByteString))
treeOfMembers = treeOf . zipOf

-- | Whether the members are refused with a message that starts as given.
refusedStarting :: Text -> [Member] -> IO TestResult
refusedStarting prefix members = do
  outcome <- treeOfMembers members
  pure $ case outcome of
    Left message | prefix `T.isPrefixOf` message -> Pass
    other -> Fail ("expected a refusal starting " <> T.pack (show prefix) <> ", got " <> T.pack (show other))

-- | The names a tree's top directory holds.
namesOf :: Tree blob -> [ByteString]
namesOf tree = case tree of
  TreeDirectory entries -> Map.keys entries
  _ -> []

-- | A tree with each blob read back from the directory the unpacking wrote
-- them to.
readBlobs :: FilePath -> Tree Blob -> IO (Tree ByteString)
readBlobs scratch tree = case tree of
  TreeFile isExecutable blob -> TreeFile isExecutable <$> BS.readFile (blobFile scratch blob)
  TreeSymlink target -> pure (TreeSymlink target)
  TreeDirectory entries -> TreeDirectory <$> traverse (readBlobs scratch) entries

-- | The archive cut into chunks of the sizes given, in turn.
chunkedBy :: [Int] -> ByteString -> [ByteString]
chunkedBy sizes = go (cycle sizes)
  where
    go sizesLeft remaining
      | BS.null remaining = []
      | otherwise = case sizesLeft of
          size : more -> BS.take size remaining : go more (BS.drop size remaining)
          [] -> [remaining]

-- | The offsets of an archive's central directory headers, in order.
centralHeaders :: ByteString -> [Int]
centralHeaders archive = go 0
  where
    go from =
      let (before, rest) = BS.breakSubstring "PK\x01\x02" (BS.drop from archive)
       in if BS.null rest then [] else from + BS.length before : go (from + BS.length before + 1)

-- | The archive with bytes written over it from an offset.
patched :: Int -> ByteString -> ByteString -> ByteString
patched offset new archive = BS.take offset archive <> new <> BS.drop (offset + BS.length new) archive

-- | The archive with bytes written over a field of its n-th central
-- directory header, counting from none.
patchedEntry :: Int -> Int -> ByteString -> ByteString -> ByteString
patchedEntry n field new archive = case drop n (centralHeaders archive) of
  start : _ -> patched (start + field) new archive
  [] -> archive

-- | The archive with the checksum and the two sizes that its first entry's
-- local header and central directory header give replaced.
withHeaderSizes :: Word32 -> Int -> Int -> ByteString -> ByteString
withHeaderSizes checksum compressed uncompressed =
  patchedEntry 0 centralChecksumField fields . patched localChecksumField fields
  where
    fields = littleEndian32 checksum <> littleEndian32 (fromIntegral compressed) <> littleEndian32 (fromIntegral uncompressed)

-- | An end record for a directory of the entries, of the size, at the
-- offset.
endRecordOf :: Int -> Int -> Int -> ByteString
endRecordOf entries size offset =
  BS.concat ["PK\x05\x06", littleEndian16 0, littleEndian16 0, littleEndian16 (fromIntegral entries), littleEndian16 (fromIntegral entries), littleEndian32 (fromIntegral size), littleEndian32 (fromIntegral offset), littleEndian16 0]

-- | The extra field Info-ZIP writes for a path in UTF-8: the version, the
-- checksum of the path in the header, and the path.
unicodePathField :: ByteString -> ByteString -> ByteString
unicodePathField headerPath path = record 0x7075 (BS.singleton 1 <> littleEndian32 (crc32 headerPath) <> path)

-- | Whether a piece of bytes lies inside the memory of a buffer, as a slice
-- of it does.
within :: ByteString -> ByteString -> Bool
within buffer piece = not (BS.null piece) && start >= first && start < first + BS.length buffer
  where
    first = address buffer
    start = address piece
    address bytes = let (pointer, offset, _) = BSI.toForeignPtr bytes in unsafeForeignPtrToPtr pointer `plusPtr` offset `minusPtr` nullPtr

-- | Every name, and every link's target, in a tree.
namesAndTargets :: Tree blob -> [ByteString]
namesAndTargets tree = case tree of
  TreeDirectory entries -> concat [name : namesAndTargets sub | (name, sub) <- Map.toList entries]
  TreeSymlink target -> [target]
  TreeFile _ _ -> []

-- ---------------------------------------------------------------------------
-- Times
-- ---------------------------------------------------------------------------

-- | A date and a time of day as MS-DOS packs them.
dosTime :: Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32
dosTime year month day hour minute second =
  (year - 1980) `shiftL` 25 .|. month `shiftL` 21 .|. day `shiftL` 16 .|. hour `shiftL` 11 .|. minute `shiftL` 5 .|. second `div` 2

-- | When the tree of an archive of one member was last modified, as the
-- streaming reader reads it and as the seeking one does.
modifiedOf :: Member -> IO (Either Text Int64, Maybe (Either Text Int64))
modifiedOf m = (,) . dated <$> readChunks finishDated [archive] <*> (fmap dated <$> readSeeking seekingPiece finishDated archive)
  where
    archive = zipOf [m]
    dated = either (Left . fetchMessage) (Right . datedModified) . snd

-- | A zip entry's time: its header's in the machine's zone, unless an extra
-- field counts it from the epoch.
testZipTimes :: IO [Bool]
testZipTimes = do
  putStrLn "fetch/zip-times"
  let headerTime = dosTime 2020 6 15 12 0 0
      later = dosTime 2021 6 15 12 0 0
      timed = (stored "f" "x") {memberDosTime = headerTime, memberCentralDosTime = headerTime}
      extended flags time = record 0x5455 (BS.pack [flags] <> littleEndian32 time)
      ticks seconds = littleEndian64 ((seconds + 11644473600) * 10000000 + 9999999)
      ntfs attributes = record 0x000a (littleEndian32 0 <> BS.concat attributes)
      ntfsTimes time = littleEndian16 1 <> littleEndian16 24 <> time <> littleEndian64 1 <> littleEndian64 1
      unixFields = littleEndian32 1 <> littleEndian32 1000000000
      both time = (Right time, Just (Right time))
      inHeaders = traverse (\extra -> modifiedOf timed {memberExtra = extra})
  ofHeader <- dosMoment (DosTime headerTime)
  ofLater <- dosMoment (DosTime later)
  sequence
    [ runTestM "a MS-DOS time is one of the zone of the machine" $
        quickCheckPasses $
          QC.forAll ((,,) <$> QC.choose (1980, 2100) <*> QC.choose (1, 12) <*> QC.choose (1, 28)) $ \(year, month, day) ->
            -- At noon, when no zone puts its clock on or back.
            QC.forAll ((,) <$> QC.choose (0, 59) <*> QC.choose (0, 29)) $ \(minute, half) -> QC.ioProperty $ do
              let local = LocalTime (fromGregorian (fromIntegral year) (fromIntegral month) (fromIntegral day)) (TimeOfDay 12 (fromIntegral minute) (fromIntegral (2 * half)))
              zone <- getTimeZone (localTimeToUTC utc local)
              moment <- dosMoment (DosTime (dosTime year month day 12 minute (2 * half)))
              pure (moment QC.=== floor (utcTimeToPOSIXSeconds (localTimeToUTC zone local))),
      runTestM "the zone of the machine is the one TZ names" $
        case currentHost of
          WindowsHost -> Pass <$ putStrLn "  SKIP  the zone TZ names: Windows reads the variable as a program starts"
          PosixHost -> withEnvVar "TZ" "XYZ-5:30" (assertEqual "half past six in the morning, UTC" 1592202600 <$> dosMoment (DosTime headerTime)),
      runTestM "a day the calendar does not have counts on" $
        assertEqual "the 31st of November and a month and a day of none" <$> traverse (dosMoment . DosTime . uncurry3 dosDay) [(2020, 12, 1), (2019, 11, 30)] <*> traverse (dosMoment . DosTime . uncurry3 dosDay) [(2020, 11, 31), (2020, 0, 0)],
      runTestM "an entry's time is its header's" $
        assertEqual "times" (both ofHeader) <$> modifiedOf timed,
      runTestM "a stream reads the local header alone, and the seeking reader takes that one's time over the directory's" $
        assertEqual "times" (both ofLater) <$> modifiedOf timed {memberDosTime = later},
      runTestM "each extra field that holds a time stands in place of the header's" $
        assertEqual "times" (replicate 4 (both 1000000000))
          <$> inHeaders [extended 1 1000000000, record 0x5855 unixFields, record 0x000d (unixFields <> littleEndian32 0), ntfs [ntfsTimes (ticks 1000000000)]],
      runTestM "an extra field too short to hold a time, or that says it holds none, gives none" $
        assertEqual "times" (replicate 5 (both ofHeader))
          <$> inHeaders [extended 2 1000000000, record 0x5455 (BS.pack [1, 0, 0]), record 0x5855 (littleEndian32 1), record 0x000d unixFields, ntfs [littleEndian16 1 <> littleEndian16 24 <> littleEndian64 1]],
      runTestM "an NTFS field's time stands before and after any other's, passes over attributes of other tags, and is none when it is zero" $
        assertEqual "times" [both 2000000000, both 2000000000, both 2000000000, both 1000000000]
          <$> inHeaders
            [ ntfs [ntfsTimes (ticks 2000000000)] <> extended 1 1000000000,
              extended 1 1000000000 <> ntfs [ntfsTimes (ticks 2000000000)],
              ntfs [littleEndian16 2 <> littleEndian16 3 <> "abc", ntfsTimes (ticks 2000000000)],
              ntfs [ntfsTimes (littleEndian64 0)] <> extended 1 1000000000
            ],
      runTestM "a 32-bit time is before the epoch from 1960 on, and otherwise after 2038" $
        assertEqual "times" [both 0, both (fromIntegral (maxBound :: Int32)), both 2147483648, both 3979348095]
          <$> inHeaders (map (extended 1) [0xffffffff, 0x7fffffff, 0x80000000, 3979348095]),
      runTestM "a time in the directory's extra field stands before the local header's" $
        assertEqual "times" (Right ofHeader, Just (Right 1000000000)) <$> modifiedOf timed {memberCentralExtra = extended 1 1000000000},
      runTestM "a local extra field's time stands in place of the directory's, but for an NTFS one" $
        assertEqual "times" [both 1500000000, (Right 1500000000, Just (Right 1000000000))]
          <$> traverse (\central -> modifiedOf timed {memberExtra = extended 1 1500000000, memberCentralExtra = central}) [extended 1 1000000000, ntfs [ntfsTimes (ticks 1000000000)]]
    ]
  where
    dosDay year month day = dosTime year month day 12 0 0
    uncurry3 f (a, b, c) = f a b c

-- ---------------------------------------------------------------------------
-- The reader
-- ---------------------------------------------------------------------------

-- | Read the entries of zip archives, and refuse what libarchive's streaming
-- reader refuses, in its words.
testZipReader :: IO [Bool]
testZipReader = do
  putStrLn "fetch/zip-reader"
  let sample = zipOf [directoryMember "pkg", deflated "pkg/a.txt" "alpha alpha alpha alpha", stored "pkg/sub/b.txt" "beta"]
      sampleTree = dir [("a.txt", plain "alpha alpha alpha alpha"), ("sub", dir [("b.txt", plain "beta")])]
      truncatedHeader = "cannot get archive member name: Truncated ZIP file header"
      body = "twelve bytes"
      -- A descriptor's signature, and fields that are no entry's checksum and sizes.
      falseDescriptor = descriptorSignature <> BS.replicate 20 0x2a
      deflatedBody = BL.toStrict (Raw.compress (BL.fromStrict body))
      mixed =
        zipOf
          [ directoryMember "pkg",
            deflated "pkg/a" "first first first",
            (deflated "pkg/b" "second second") {memberTrailer = DescriptorSigned},
            (deflated "pkg/c" "third third") {memberTrailer = DescriptorBare},
            stored "pkg/d" "fourth",
            (stored "pkg/e" ("fifth" <> falseDescriptor <> "PK")) {memberTrailer = DescriptorSigned},
            compressedWith 12 "pkg/f" "sixth sixth sixth",
            (compressedWith 95 "pkg/g" "seventh seventh") {memberTrailer = DescriptorSigned},
            (compressedWith 93 "pkg/h" "eighth eighth") {memberTrailer = DescriptorBare},
            (compressedWith 93 "pkg/i" "ninth, then tenth") {memberPayload = Just (compressedAs 93 "ninth, " <> compressedAs 93 "then tenth")}
          ]
      mixedTree =
        dir
          [ ( "pkg",
              dir
                [ ("a", plain "first first first"),
                  ("b", plain "second second"),
                  ("c", plain "third third"),
                  ("d", plain "fourth"),
                  ("e", plain ("fifth" <> falseDescriptor <> "PK")),
                  ("f", plain "sixth sixth sixth"),
                  ("g", plain "seventh seventh"),
                  ("h", plain "eighth eighth"),
                  ("i", plain "ninth, then tenth")
                ]
            )
          ]
      overlapRefusal = "invalid zip file with overlapped components (possible zip bomb)"
      gitSeeked = dir [("pkg", dir [("a.txt", plain "alpha alpha alpha alpha"), ("link", TreeSymlink "a.txt"), ("run", TreeFile True "#!/bin/sh\n")])]
      gitStreamedRoot = dir [("a.txt", plain "alpha alpha alpha alpha"), ("link", plain "a.txt"), ("run", plain "#!/bin/sh\n")]
      gitStreamed = dir [("pkg", gitStreamedRoot)]
  mixedOnce <- treeOf mixed
  everyNameCopied <-
    quickCheckPasses $
      QC.forAll (QC.listOf1 (QC.listOf1 (QC.elements ['a' .. 'z']))) $ \names ->
        QC.ioProperty $ do
          let archive = zipOf [stored (BC.pack name) "x" | name <- names]
              holdsNone = either (const False) (not . any (within archive) . namesAndTargets)
          (_, streamed) <- readChunks sinkedTree [archive]
          seeked <- readSeeking (BS.length archive) sinkedTree archive
          pure (holdsNone streamed && maybe False (holdsNone . snd) seeked)
  everyLimitKept <-
    quickCheckPasses $
      QC.forAll (QC.listOf (QC.choose (0, 20))) $ \offsets ->
        QC.forAll (QC.choose (0, 6)) $ \limit ->
          let held bound = foldl' (\acc (index, offset) -> retainEntry bound offset (index :: Int) acc) Map.empty (zip [0 ..] offsets)
           in Map.toAscList (held (Just limit)) == take (limit + 1) (Map.toAscList (held Nothing))
  everySpanChecked <-
    quickCheckPasses $
      QC.forAll (QC.listOf genRange) $ \ranges ->
        let overlap (beginA, sizeA) (beginB, sizeB) =
              sizeA > 0 && sizeB > 0 && beginA < beginB + toInteger sizeB && beginB < beginA + toInteger sizeA
            step (cover, taken, agreed) range@(begin, size) =
              let clear = not (any (overlap range) taken)
               in case coverAdd (spanOf begin size) cover of
                    Just added -> (added, range : taken, agreed && clear)
                    Nothing -> (cover, taken, agreed && not clear)
            (_, _, matched) = foldl' step (emptyCover, [], True) ranges
         in matched
  everyPieceChecksummed <-
    quickCheckPasses $
      QC.forAll (QC.listOf (QC.choose (0, 255))) $ \bytes ->
        QC.forAll (QC.choose (0, 70)) $ \piece -> crc32In piece (BS.pack bytes) == crc32 (BS.pack bytes)
  everyChunking <-
    quickCheckPasses $
      QC.forAll (QC.listOf1 (QC.choose (1, 40))) $ \sizes ->
        QC.ioProperty $ do
          (_, split) <- readChunks sinkedTree (chunkedBy sizes mixed)
          pure (either (Left . fetchMessage) Right split == mixedOnce)
  everyPiece <-
    quickCheckPasses $
      QC.forAll (QC.choose (1, 200)) $ \piece ->
        QC.ioProperty $ do
          seeked <- readSeeking piece sinkedTree mixed
          pure (fmap (either (Left . fetchMessage) Right . snd) seeked == Just mixedOnce)
  -- A zstd entry whose last frame fills the output buffer, and one of
  -- frames that each end short of a whole buffer, with a skippable frame.
  let filledZstd = zipOf [(compressedWith 93 "f" (repeated zstdOutputBytes)) {memberPayload = Just (zstdSkippableFrame 100 <> compressedAs 93 (repeated zstdOutputBytes))}]
      shortZstd = zipOf [(compressedWith 93 "f" (repeated (zstdOutputBytes + 10))) {memberPayload = Just (compressedAs 93 (repeated zstdOutputBytes) <> zstdSkippableFrame 100 <> compressedAs 93 (BS.take 10 (repeated zstdOutputBytes)))}]
  filledOnce <- treeOf filledZstd
  shortOnce <- treeOf shortZstd
  everyZstdReading <-
    quickCheckPasses $
      QC.forAll (QC.listOf1 (QC.choose (1, 40))) $ \sizes ->
        QC.forAll (QC.choose (1, 200)) $ \piece ->
          QC.ioProperty $ do
            let agreed archive once = do
                  (_, streamed) <- readChunks sinkedTree (chunkedBy sizes archive)
                  seeked <- readSeeking piece sinkedTree archive
                  pure (either (Left . fetchMessage) Right streamed == once && fmap (either (Left . fetchMessage) Right . snd) seeked == Just once)
            (&&) <$> agreed filledZstd filledOnce <*> agreed shortZstd shortOnce
  sequence
    [ runTestM "a zip's files and directories unpack, stored and deflated alike" $
        assertEqual "tree" (Right (dir [("pkg", sampleTree)])) <$> treeOf sample,
      runTestM "a header with no attributes gives a regular file that is not executable" $
        assertEqual "tree" (Right (dir [("f", plain "x")])) <$> treeOfMembers [stored "f" "x"],
      runTestM "the xl field gives a file its mode and a link its target" $
        assertEqual "tree" (Right (dir [("run", TreeFile True "#!"), ("data", plain "d"), ("l", TreeSymlink "data")]))
          <$> treeOfMembers [withMode 0o100755 (stored "run" "#!"), withMode 0o100644 (stored "data" "d"), withMode 0o120777 (stored "l" "data")],
      runTestM "a name ending in a slash is a directory whatever its mode says" $
        assertEqual "tree" (Right (dir [("d", dir [])])) <$> treeOfMembers [withMode 0o100644 (stored "d/" BS.empty)],
      runTestM "a name of backslashes alone is read with slashes, and one with a slash is not" $
        assertEqual "tree" (Right (dir [("pkg", dir [("a", plain "1")]), ("x", dir [("y\\z", plain "2")])]))
          <$> treeOfMembers [stored "pkg\\a" "1", stored "x/y\\z" "2"],
      runTestM "an entry that names a parent directory or the root stays inside the tree" $
        assertEqual "tree" (Right (dir [("abs", dir [("x", plain "q")]), ("etc", dir [("passwd", plain "p")])]))
          <$> treeOfMembers [stored "../../etc/passwd" "p", stored "/abs/x" "q"],
      runTestM "an entry that replaces the root with a file is refused" $
        assertEqual "refusal" (Left "the archive's root is not a directory") <$> treeOfMembers [stored "." "x"],
      runTestM "an archive with no entries is an empty directory" $
        assertEqual "tree" (Right (dir [])) <$> treeOfMembers [],
      runTestM "bytes between entries are passed over" $
        assertEqual "tree" (Right (dir [("a", plain "1"), ("b", plain "2")]))
          <$> treeOf (BS.concat [localEntry (stored "a" "1"), "junk PK\x03 more junk", localEntry (stored "b" "2"), "PK\x01\x02rest"]),
      runTestM "the central directory ends the entries, so what follows it is not read" $
        assertEqual "tree" (Right (dir [("a", plain "1")])) <$> treeOf (zipOf [stored "a" "1"] <> localEntry (stored "late" "2")),
      runTestM "a deflated entry whose sizes follow its data is read, with the descriptor's signature or without it" $ do
        signed <- treeOfMembers [(deflated "f" "contents contents") {memberTrailer = DescriptorSigned}, stored "g" "after"]
        bare <- treeOfMembers [(deflated "f" "contents contents") {memberTrailer = DescriptorBare}, stored "g" "after"]
        let expected = Right (dir [("f", plain "contents contents"), ("g", plain "after")])
        pure (assertEqual "signed" expected signed `andThen` assertEqual "bare" expected bare),
      runTestM "a stored entry whose sizes follow its data ends at the signature followed by its checksum, whatever else it holds" $ do
        let tricky = "fifth" <> falseDescriptor <> "PK"
        outcome <- treeOfMembers [(stored "f" "abc") {memberTrailer = DescriptorSigned}, (stored "e" "") {memberTrailer = DescriptorSigned}, (stored "t" tricky) {memberTrailer = DescriptorSigned}, stored "g" "after"]
        pure (assertEqual "tree" (Right (dir [("f", plain "abc"), ("e", plain ""), ("t", plain tricky), ("g", plain "after")])) outcome),
      runTestM "a stored entry whose sizes follow its data, and whose descriptor has no signature, is not found, and the archive is cut short" $
        assertEqual "refusal" (Left "cannot read file from tarball: Truncated ZIP file data")
          <$> treeOfMembers [(stored "f" "abc") {memberTrailer = DescriptorBare}],
      runTestM "a Zip64 entry's sizes come from its extra field, or from a descriptor of eight-byte sizes" $ do
        inHeader <- treeOfMembers [(deflated "f" "wide wide wide") {memberZip64 = True}]
        descriptor <- treeOfMembers [(deflated "f" "wide wide wide") {memberZip64 = True, memberTrailer = DescriptorSigned}]
        let expected = Right (dir [("f", plain "wide wide wide")])
        pure (assertEqual "extra" expected inHeader `andThen` assertEqual "descriptor" expected descriptor),
      runTest "every chunking of an archive reads the same" everyChunking,
      runTestM "the entries of a mixed archive are the ones written" $
        pure (assertEqual "tree" (Right mixedTree) mixedOnce),
      runTest "the seeking reader reads an archive the same as the stream does, whatever the size of its reads" everyPiece,
      runTestM "a checksum that is not the contents' is refused with both" $
        assertEqual "refusal" (Left ("cannot read file from tarball: ZIP bad CRC: 0x" <> T.pack (showHex (crc32 body) "") <> " should be 0xdeadbeef"))
          <$> treeOfMembers [(deflated "f" body) {memberCrc = Just 0xdeadbeef}],
      runTestM "a compressed size that is not the stream's is refused" $
        refusedStarting "cannot read file from tarball: ZIP compressed data is wrong size" [(deflated "f" body) {memberPayload = Just (deflatedBody <> "extra")}],
      runTestM "a file that gives more bytes than its header declares is refused" $ do
        let entry = localEntry (deflated "f" "0123456789")
            declaringThree = BS.take 22 entry <> littleEndian32 3 <> BS.drop 26 entry
        outcome <- treeOf declaringThree
        pure $ case outcome of
          Left message | "larger than the declared entry size (read at least 10, expected 3)" `T.isInfixOf` message -> Pass
          other -> Fail ("expected the oversize refusal, got " <> T.pack (show other)),
      runTestM "a deflate stream cut short is refused with zlib's code for a buffer that cannot go on" $
        assertEqual "refusal" (Left "cannot read file from tarball: ZIP decompression failed (-5)")
          <$> treeOfMembers [(deflated "f" body) {memberPayload = Just (BS.take 4 deflatedBody)}],
      runTestM "a deflate stream that is not one is refused with zlib's code for bad data" $
        assertEqual "refusal" (Left "cannot read file from tarball: ZIP decompression failed (-3)")
          <$> treeOfMembers [(deflated "f" "x") {memberPayload = Just (BS.replicate 12 0xff)}],
      runTestM "a deflated entry cut off by the end of the archive is refused as a stream that cannot go on" $
        assertEqual "refusal" (Left "cannot read file from tarball: ZIP decompression failed (-5)")
          <$> treeOf (BS.take 40 (localEntry (deflated "f" body))),
      runTestM "an archive cut inside a header, a name or an extra field is refused" $ do
        let entry = localEntry ((stored "name" "x") {memberExtra = record 0x9999 "data"})
        inFixed <- treeOf (BS.take 20 entry)
        inName <- treeOf (BS.take 32 entry)
        inExtra <- treeOf (BS.take 38 entry)
        pure
          ( assertEqual "header" (Left truncatedHeader) inFixed
              `andThen` assertEqual "name" (Left truncatedHeader) inName
              `andThen` assertEqual "extra" (Left "failed to extract archive (Truncated ZIP file header)") inExtra
          ),
      runTestM "an extra field that runs past its bytes is refused" $
        assertEqual "refusal" (Left "failed to extract archive (Extra data overflow: Need 99 bytes but only found 0 bytes)")
          <$> treeOfMembers [(stored "f" "x") {memberExtra = littleEndian16 0x9999 <> littleEndian16 99}],
      runTestM "an encrypted entry is refused as libarchive refuses one it has no passphrase for" $
        assertEqual "refusal" (Left "cannot read file from tarball: Passphrase required for this entry") <$> treeOfMembers [(stored "f" "x") {memberFlags = 1}],
      runTestM "an entry another method compresses is refused, naming the method" $
        assertEqual "refusal" (Left "cannot read file from tarball: Unsupported ZIP compression method (14: lzma)") <$> treeOfMembers [(stored "f" "x") {memberMethod = 14}],
      runTestM "entries bzip2, xz and zstd compress are read, their sizes in their headers or after their data, streamed and seeked" $ do
        let members method =
              [ compressedWith method "a" "alpha alpha alpha",
                (compressedWith method "b" "beta beta") {memberTrailer = DescriptorSigned},
                (compressedWith method "c" "gamma") {memberTrailer = DescriptorBare},
                compressedWith method "d" ""
              ]
            expected = Right (dir [("a", plain "alpha alpha alpha"), ("b", plain "beta beta"), ("c", plain "gamma"), ("d", plain "")])
            both method = do
              streamed <- treeOfMembers (members method)
              seeked <- seekingTree (zipOf (members method))
              pure (assertEqual (T.pack (show method) <> " streamed") expected streamed `andThen` assertEqual (T.pack (show method) <> " seeked") expected seeked)
        foldr andThen Pass <$> traverse both [12, 93, 95],
      runTestM "a bzip2 entry's stream that ends before its bytes, that they end inside, or that is damaged is refused in libarchive's words" $ do
        let full = bzip2Compressed body
            entry payload = [(compressedWith 12 "f" body) {memberPayload = Just payload}]
        early <- treeOfMembers (entry (full <> "abc"))
        cut <- treeOfMembers (entry (BS.take (BS.length full `div` 2) full))
        damaged <- treeOfMembers (entry ("BZh9" <> BS.replicate 40 0x2a))
        pure
          ( assertEqual "early" (Left ("cannot read file from tarball: ZIP compressed data is wrong size (read " <> T.pack (show (BS.length full)) <> ", expected " <> T.pack (show (BS.length full + 3)) <> ")")) early
              `andThen` assertEqual "cut" (Left "cannot read file from tarball: Truncated bzip2 file body") cut
              `andThen` assertEqual "damaged" (Left "cannot read file from tarball: bzip2 decompression failed") damaged
          ),
      runTestM "an xz entry's stream that ends before its bytes, that they end inside, or that is no xz stream is refused in libarchive's words" $ do
        let full = compressedAs 95 body
            entry payload = [(compressedWith 95 "f" body) {memberPayload = Just payload}]
        early <- treeOfMembers (entry (full <> "abc"))
        cut <- treeOfMembers (entry (BS.take (BS.length full `div` 2) full))
        notXz <- treeOfMembers (entry (BS.replicate 40 0x2a))
        pure
          ( assertEqual "early" (Left "cannot read file from tarball: xz premature end of stream") early
              `andThen` assertEqual "cut" (Left "cannot read file from tarball: xz unknown error (10)") cut
              `andThen` assertEqual "not xz" (Left "cannot read file from tarball: xz unknown error (7)") notXz
          ),
      runTestM "an xz entry that needs more decoder memory than an xz download's bound is refused in nova-nix's words, which libarchive, with no bound, never gives" $
        assertEqual "refusal" (Left "cannot read file from tarball: xz stream needs more than 1073741824 bytes of decoder memory")
          <$> treeOfMembers [(compressedWith 95 "f" body) {memberPayload = Just xzNeedingMemory}],
      runTestM "a zstd entry goes on to another frame after one that ends before its bytes, and is refused in libarchive's words when they end inside one or hold no frame" $ do
        let full = compressedAs 93 body
            entry payload = [(compressedWith 93 "f" (body <> body)) {memberPayload = Just payload}]
        twice <- treeOfMembers (entry (full <> full))
        junk <- treeOfMembers (entry (full <> "abc"))
        cut <- treeOfMembers (entry (full <> BS.take (BS.length full `div` 2) full))
        pure
          ( assertEqual "two frames" (Right (dir [("f", plain (body <> body))])) twice
              `andThen` assertEqual "junk" (Left "cannot read file from tarball: Error during zstd decompression: Unknown frame descriptor") junk
              `andThen` assertEqual "cut" (Left "cannot read file from tarball: Truncated zstd file body") cut
          ),
      runTestM "a zstd entry of two frames whose header counts its bytes is read whole, whatever piece of the archive its first frame ends with" $ do
        let first = compressedAs 93 "first frame"
            two = zipOf [(compressedWith 93 "f" "first frame, second frame") {memberPayload = Just (first <> compressedAs 93 ", second frame")}, stored "g" "after"]
            boundary = localHeaderSize + BS.length "f" + BS.length first
            expected = Right (dir [("f", plain "first frame, second frame"), ("g", plain "after")])
        streamed <- either (Left . fetchMessage) Right . snd <$> readChunks sinkedTree [BS.take boundary two, BS.drop boundary two]
        seeked <- readSeeking boundary sinkedTree two
        pure
          ( assertEqual "streamed" expected streamed
              `andThen` assertEqual "seeked" (Just expected) (fmap (either (Left . fetchMessage) Right . snd) seeked)
          ),
      runTestM "a zstd entry whose last call fills libarchive's output buffer is refused as cut short, unless its sizes follow its data" $ do
        let filling = repeated zstdOutputBytes
            past = repeated (zstdOutputBytes + 1)
        filled <- treeOfMembers [compressedWith 93 "f" filling]
        seekedFilled <- seekingTree (zipOf [compressedWith 93 "f" filling])
        overflowing <- treeOfMembers [compressedWith 93 "f" past]
        following <- treeOfMembers [(compressedWith 93 "f" filling) {memberTrailer = DescriptorSigned}]
        let refusal = Left "cannot read file from tarball: Truncated zstd file body"
        pure
          ( assertEqual "filled" refusal filled
              `andThen` assertEqual "filled, seeked" refusal seekedFilled
              `andThen` assertEqual "past" (Right (dir [("f", plain past)])) overflowing
              `andThen` assertEqual "following" (Right (dir [("f", plain filling)])) following
          ),
      runTestM "a zstd entry is ended as if each decode call had all of its bytes left, so the streamed and seeked readers agree at every size of read" $
        pure
          ( assertEqual "filled" (Left "cannot read file from tarball: Truncated zstd file body") filledOnce
              `andThen` assertEqual "short" (Right (dir [("f", plain (repeated (zstdOutputBytes + 10)))])) shortOnce
              `andThen` everyZstdReading
          ),
      runTestM "a zstd frame whose output is a whole number of buffers is refused at the entry's end, whatever its blocks and wherever a read ends" $ do
        let entry frames contents = zipOf [(compressedWith 93 "f" contents) {memberPayload = Just (BS.concat frames)}]
            halves = BS.replicate 65536 0x61 <> BS.replicate 65536 0x62
            rle = zstdRleFrame [(65536, 0x61), (65536, 0x62)]
            stored' = zstdRawFrame (repeated zstdOutputBytes)
            skipped = zstdSkippableFrame 65000
            -- Where a read ends, counted from the archive's start: the end
            -- of the first block of the frame that follows a skippable
            -- frame, and the end of a skippable frame.
            header = localHeaderSize + BS.length "f"
            splitRead at archive = either (Left . fetchMessage) Right . snd <$> readChunks sinkedTree [BS.take at archive, BS.drop at archive]
            refusal = Left "cannot read file from tarball: Truncated zstd file body"
        whole <- treeOf (entry [rle] halves)
        split <- splitRead (header + BS.length skipped + 13) (entry [skipped, rle] halves)
        storedWhole <- treeOf (entry [stored'] (repeated zstdOutputBytes))
        storedSplit <- splitRead (header + 65536) (entry [stored'] (repeated zstdOutputBytes))
        afterSkip <- splitRead (header + BS.length skipped) (entry [skipped, zstdRleFrame [(10, 0x71)]] (BS.replicate 10 0x71))
        let twoBuffers = BS.replicate 131072 0x61 <> BS.replicate 131072 0x62
            uneven = BS.replicate 102400 0x61 <> BS.replicate 102400 0x62 <> BS.replicate 57344 0x63
        twoWhole <- treeOf (entry [zstdRleFrame [(131072, 0x61), (131072, 0x62)]] twoBuffers)
        twoUneven <- treeOf (entry [zstdRleFrame [(102400, 0x61), (102400, 0x62), (57344, 0x63)]] uneven)
        afterShort <- treeOf (entry [zstdRleFrame [(10, 0x71)], zstdRleFrame [(131072, 0x61), (131072, 0x62)]] (BS.replicate 10 0x71 <> twoBuffers))
        skipLast <- treeOf (entry [rle, zstdSkippableFrame 8] halves)
        pure
          ( assertEqual "two RLE blocks" refusal whole
              `andThen` assertEqual "two RLE blocks, a read ending between them" refusal split
              `andThen` assertEqual "a stored block" refusal storedWhole
              `andThen` assertEqual "a stored block, a read ending inside it" refusal storedSplit
              `andThen` assertEqual "a read ending with a skippable frame" (Right (dir [("f", plain (BS.replicate 10 0x71))])) afterSkip
              `andThen` assertEqual "two buffers of output" refusal twoWhole
              `andThen` assertEqual "two buffers of output from three blocks" refusal twoUneven
              `andThen` assertEqual "two buffers of output in a frame after a short one" refusal afterShort
              `andThen` assertEqual "a skippable frame after one of a whole buffer" (Right (dir [("f", plain halves)])) skipLast
          ),
      runTestM "read as unzip reads, a bzip2 entry is read, and xz and zstd ones are refused as methods it does not support" $ do
        let entries method = zipOf [compressedWith method "f" body]
        bzip2 <- seekingTreeAs ReadLikeUnzip (entries 12)
        xz <- seekingTreeAs ReadLikeUnzip (entries 95)
        zstd <- seekingTreeAs ReadLikeUnzip (entries 93)
        pure
          ( assertEqual "bzip2" (Right (dir [("f", plain body)])) bzip2
              `andThen` assertEqual "xz" (Left "cannot read file from tarball: Unsupported ZIP compression method (95: xz)") xz
              `andThen` assertEqual "zstd" (Left "cannot read file from tarball: Unsupported ZIP compression method (93: zstd)") zstd
          ),
      runTestM "an extended timestamp field with no flags and an AES field under six bytes are refused, as unzip does not refuse them" $ do
        let with extra = zipOf [(stored "a" "1") {memberExtra = extra}, stored "b" "2"]
            timestamps = with (record 0x5455 BS.empty)
            aes = with (record 0x9901 (littleEndian16 2 <> "AE" <> BS.singleton 3))
            flagged = with (record 0x5455 (BS.singleton 1))
            whole = with (record 0x9901 (littleEndian16 2 <> "AE" <> BS.pack [3, 0]))
            expected = Right (dir [("a", plain "1"), ("b", plain "2")])
        streamedTimestamps <- treeOf timestamps
        seekedAes <- seekingTree aes
        unzipped <- traverse (seekingTreeAs ReadLikeUnzip) [timestamps, aes]
        kept <- traverse treeOf [flagged, whole]
        pure
          ( assertEqual "timestamps" (Left "failed to extract archive (Incomplete extended time field)") streamedTimestamps
              `andThen` assertEqual "aes" (Left "failed to extract archive (Incomplete AES field)") seekedAes
              `andThen` assertEqual "unzip" [expected, expected] unzipped
              `andThen` assertEqual "whole fields" [expected, expected] kept
          ),
      runTestM "the stream passes over a directory whose sizes follow its data without checking it, inflating it when it is deflated" $ do
        let junk = (directoryMember "pkg/d") {memberBody = "junk", memberTrailer = DescriptorSigned, memberCrc = Just 0x1234}
            deflatedJunk = (compressedWith 8 "pkg/d/" "junk") {memberTrailer = DescriptorSigned, memberCrc = Just 0x1234}
            xzJunk = (compressedWith 95 "pkg/d/" "junk") {memberTrailer = DescriptorSigned, memberCrc = Just 0x1234}
            expected = Right (dir [("pkg", dir [("b", plain "b"), ("d", dir [])])])
        outcomes <- traverse (\d -> treeOfMembers [d, stored "pkg/b" "b"]) [junk, deflatedJunk, xzJunk]
        pure (assertEqual "trees" [expected, expected, expected] outcomes),
      runTestM "the stream refuses a directory passed over to no descriptor signature, cut short in its counted bytes, or deflated damaged, as libarchive's skip does" $ do
        let refusal reason = Left ("cannot get archive member name: " <> reason)
            counted = patched localCompressedField (littleEndian32 1000) (localEntry ((directoryMember "pkg/d") {memberBody = "short"}))
        bare <- treeOfMembers [(directoryMember "pkg/d") {memberBody = "junk", memberTrailer = DescriptorBare}, stored "pkg/b" "b"]
        cut <- treeOf counted
        damaged <- treeOfMembers [(compressedWith 8 "pkg/d/" "x") {memberPayload = Just (BS.replicate 4 0xff), memberTrailer = DescriptorSigned}, stored "pkg/b" "b"]
        pure
          ( assertEqual "bare" (refusal "Truncated ZIP file data") bare
              `andThen` assertEqual "cut" (refusal "Truncated input file (needed 1000 bytes, only 5 available)") cut
              `andThen` assertEqual "damaged" (refusal "ZIP decompression failed (-3)") damaged
          ),
      runTestM "a descriptor the stream passes after a Zip64 field is of eight-byte sizes, so a shorter one takes the start of the next header with it" $ do
        let directory extra = (directoryMember "pkg/d") {memberBody = "junk", memberTrailer = DescriptorSigned, memberExtra = extra}
            after = [stored "pkg/b" "b", stored "pkg/c" "c"]
        wide <- treeOfMembers (((directoryMember "pkg/d") {memberBody = "junk", memberTrailer = DescriptorSigned, memberZip64 = True}) : after)
        narrow <- treeOfMembers (directory (record 0x0001 BS.empty) : after)
        cut <- treeOf (localEntry (stored "pkg/b" "b") <> localEntry (directory (record 0x0001 BS.empty)))
        pure
          ( assertEqual "wide" (Right (dir [("pkg", dir [("b", plain "b"), ("c", plain "c"), ("d", dir [])])])) wide
              `andThen` assertEqual "narrow" (Right (dir [("pkg", dir [("c", plain "c"), ("d", dir [])])])) narrow
              `andThen` assertEqual "cut" (Left "cannot get archive member name: Truncated input file (needed 28 bytes, only 20 available)") cut
          ),
      runTestM "an encrypted directory the stream cannot pass over refuses the entry after it, if there is one" $ do
        let encrypted = (directoryMember "pkg/d") {memberBody = "0123456789abjunk", memberTrailer = DescriptorSigned, memberFlags = 1}
        before <- treeOfMembers [encrypted, stored "pkg/b" "b"]
        last' <- treeOfMembers [stored "pkg/b" "b", encrypted]
        short <- treeOf (localEntry (stored "pkg/b" "b") <> localEntry ((directoryMember "pkg/d") {memberFlags = 9}) <> "PK\x05\x06")
        unsigned <- treeOf (localEntry (stored "pkg/b" "b") <> localEntry ((directoryMember "pkg/d") {memberBody = "0123456789abjunk", memberTrailer = DescriptorBare, memberFlags = 1}))
        pure
          ( assertEqual "before" (Left "failed to extract archive (Passphrase required for this entry)") before
              `andThen` assertEqual "last" (Right (dir [("pkg", dir [("b", plain "b"), ("d", dir [])])])) last'
              `andThen` assertEqual "short" (Left "cannot get archive member name: Truncated ZIP file data") short
              `andThen` assertEqual "no signature after" (Left "cannot get archive member name: Passphrase required for this entry") unsigned
          ),
      runTestM "a stored link whose sizes follow its data is passed over from its target to its descriptor's signature" $ do
        let link trailer = withMode 0o120777 ((stored "l" "b") {memberTrailer = trailer})
        signed <- treeOfMembers [link DescriptorSigned, stored "g" "x"]
        bare <- treeOfMembers [link DescriptorBare, stored "g" "x"]
        pure
          ( assertEqual "signed" (Right (dir [("g", plain "x"), ("l", TreeSymlink "")])) signed
              `andThen` assertEqual "bare" (Left "cannot get archive member name: Truncated ZIP file data") bare
          ),
      runTestM "a link with a target over sixty-four kibibytes is refused" $
        assertEqual "refusal" (Left "failed to extract archive (Zip file with oversized link entry)")
          <$> treeOfMembers [withMode 0o120777 (stored "l" (BS.replicate 70000 0x61))],
      runTestM "a deflated link's target is inflated" $
        assertEqual "tree" (Right (dir [("l", TreeSymlink "target/target/target")])) <$> treeOfMembers [withMode 0o120777 (deflated "l" "target/target/target")],
      runTestM "a mode only the central directory gives is kept by the seeking reader and lost by the streaming one" $ do
        streamed <- treeOf gitArchive
        seeked <- seekingTree gitArchive
        pure (assertEqual "streamed" (Right gitStreamed) streamed `andThen` assertEqual "seeked" (Right gitSeeked) seeked),
      runTestM "the seeking reader reads entries in the order of their local headers, whatever order the directory lists them in" $
        assertEqual "tree" (Right (dir [("f", plain "second")])) <$> seekingTree (zipEnding Reversed [stored "f" "first", stored "f" "second"]),
      runTestM "a Zip64 end record is read through its locator" $
        assertEqual "tree" (Right (dir [("pkg", sampleTree)])) <$> seekingTree (zipEnding Wide [directoryMember "pkg", deflated "pkg/a.txt" "alpha alpha alpha alpha", stored "pkg/sub/b.txt" "beta"]),
      runTestM "an archive after a prefix is read from where its directory is" $
        assertEqual "tree" (Right (dir [("pkg", sampleTree)])) <$> seekingTree ("a self-extracting stub, PK and all" <> sample),
      runTestM "the seeking reader ends a stored entry by the size its directory gives, which the stream cannot do for a descriptor with no signature" $ do
        let members = [(stored "f" "abc") {memberTrailer = DescriptorBare}, stored "g" "after"]
        seeked <- seekingTree (zipOf members)
        pure (assertEqual "tree" (Right (dir [("f", plain "abc"), ("g", plain "after")])) seeked),
      runTestM "an archive with no end record is no archive the seeking reader takes" $
        assertEqual "tree" (Left "not taken") <$> seekingTree (BS.take 60 sample),
      runTestM "a name ends at its first NUL, and so does a link's target" $ do
        let members = [stored "a\0junk" "x", withMode 0o120777 (stored "l" "tar\0get")]
            expected = Right (dir [("a", plain "x"), ("l", TreeSymlink "tar")])
        streamed <- treeOfMembers members
        seeked <- seekingTree (zipOf members)
        pure (assertEqual "streamed" expected streamed `andThen` assertEqual "seeked" expected seeked),
      runTestM "an entry with no compressed bytes and its sizes in its header ends at the header, whatever checksum it holds" $ do
        let members = [(stored "f" "") {memberCrc = Just 0xdeadbeef}]
            expected = Right (dir [("f", plain "")])
        streamed <- treeOfMembers members
        seeked <- seekingTree (zipOf members)
        pure (assertEqual "streamed" expected streamed `andThen` assertEqual "seeked" expected seeked),
      runTestM "a data descriptor that is not the entry's is refused with the checksum it holds" $
        assertEqual "refusal" (Left ("cannot read file from tarball: ZIP bad CRC: 0x" <> T.pack (showHex (crc32 body) "") <> " should be 0xdeadbeef"))
          <$> treeOfMembers [(deflated "f" body) {memberTrailer = DescriptorSigned, memberCrc = Just 0xdeadbeef}],
      runTestM "a size the header declares binds an entry whose sizes follow its data" $ do
        let entry = localEntry ((deflated "f" "0123456789") {memberTrailer = DescriptorSigned})
            declaringThree = BS.take 22 entry <> littleEndian32 3 <> BS.drop 26 entry
        outcome <- treeOf declaringThree
        pure $ case outcome of
          Left message | "larger than the declared entry size (read at least 10, expected 3)" `T.isInfixOf` message -> Pass
          other -> Fail ("expected the oversize refusal, got " <> T.pack (show other)),
      runTest "an archive is told by its first signature" $
        assertEqual "bids" [True, True, True, False, False] (map startsZip ["PK\x03\x04x", "PK\x05\x06", "PK\x01\x02", "PK\x09\x09", "tar"]),
      -- Upstream's tarball fetcher reads it from the parsed URL
      -- (downloadTarball_ in tarball.cc), a file URL's as any other's.
      runTest "a download is a zip by its parsed URL's last path segment, in any case" $
        let isZip = fmap (isZipUrl . tarballParsedUrl) . fst . runChecked . tarballUrl
         in assertEqual "remote" (map Right [True, True, False, False]) (map isZip ["https://h/a/B.ZIP", "https://h/a.zip?x=1", "https://h/a.zip/", "https://h/a.tar.gz"])
              `andThen` assertEqual "local" (map Right [True, False, True]) (map isZip ["file:///d/Shout.ZIP", "file:///d/git", "file:///C:/d/git.zip"]),
      runTest "the checksum is zip's and zlib's" $
        assertEqual "crc" (0xcbf43926, 0) (crc32 "123456789", crc32 BS.empty),
      runTestM "an unpacked zip's top-level directory is the root unless the tree is kept whole" $
        withScratch "nova-nix-test-zip-unpack" $ \scratch -> do
          stripped <- unpackStream scratch sample
          whole <- unpackFromFile (unpackDirectory Unbounded) scratch sample
          contents <- traverse (readBlobs scratch) stripped
          pure
            ( assertEqual "stripped" (Right sampleTree) contents
                `andThen` assertEqual "whole" (Right ["pkg"]) (namesOf <$> whole)
            ),
      runTestM "a git directory is refused when the root is dereferenced and kept when the tree is whole" $
        withScratch "nova-nix-test-zip-git" $ \scratch -> do
          let archive = zipOf [directoryMember "pkg", directoryMember "pkg/.git", stored "pkg/.git/config" "c"]
          dereferenced <- unpackStream scratch archive
          whole <- unpackFromFile (unpackDirectory Unbounded) scratch archive
          pure
            ( assertEqual "dereferenced" (Left True) (either (Left . T.isInfixOf ".git") (const (Right ())) dereferenced)
                `andThen` assertEqual "whole" (Right ["pkg"]) (namesOf <$> whole)
            ),
      runTestM "a zip in a file keeps the modes its central directory gives, and the same zip streamed does not" $
        withScratch "nova-nix-test-zip-file" $ \scratch -> do
          filed <- unpackFromFile unpackFiled scratch gitArchive >>= traverse (readBlobs scratch)
          streamed <- unpackStream scratch gitArchive >>= traverse (readBlobs scratch)
          pure
            ( assertEqual "file" (Right (dir [("a.txt", plain "alpha alpha alpha alpha"), ("link", TreeSymlink "a.txt"), ("run", TreeFile True "#!/bin/sh\n")])) filed
                `andThen` assertEqual "stream" (Right (dir [("a.txt", plain "alpha alpha alpha alpha"), ("link", plain "a.txt"), ("run", plain "#!/bin/sh\n")])) streamed
            ),
      runTestM "a zip with no usable central directory is read as a stream when libarchive reads it, and refused when only its directory is read" $
        withScratch "nova-nix-test-zip-damaged" $ \scratch -> do
          let damaged = BS.take (BS.length sample - 10) sample
          lenient <- unpackFromFile unpackFiled scratch damaged >>= traverse (readBlobs scratch)
          strict <- unpackFromFile (unpackDirectory Unbounded) scratch damaged
          pure
            ( assertEqual "libarchive" (Right sampleTree) lenient
                `andThen` assertEqual "unzip" (Left "failed to open archive: Unrecognized archive format") (void strict)
            ),
      runTestM "a zip inside gzip, bzip2, xz or zstd is read forward, from a stream and from a file, as libarchive reads one it cannot seek in" $
        withScratch "nova-nix-test-zip-wrapped" $ \scratch -> do
          let wrappers =
                [ ("gzip", BL.toStrict . GZip.compress . BL.fromStrict),
                  ("bzip2", bzip2Compressed),
                  ("xz", BL.toStrict . Lzma.compress . BL.fromStrict),
                  ("zstd", Zstd.compress zstdDefaultLevel)
                ]
              unwrapped (label, wrap) = do
                streamed <- unpackStream scratch (wrap gitArchive) >>= traverse (readBlobs scratch)
                filed <- unpackFromFile unpackFiled scratch (wrap gitArchive) >>= traverse (readBlobs scratch)
                pure (assertEqual (label <> " stream") (Right gitStreamedRoot) streamed `andThen` assertEqual (label <> " file") (Right gitStreamedRoot) filed)
          foldr andThen Pass <$> traverse unwrapped wrappers,
      runTestM "a zip inside 24 compressions is read, and one inside 25 is refused as libarchive refuses it" $
        withScratch "nova-nix-test-zip-layers" $ \scratch -> do
          let wrapped count = iterate (BL.toStrict . GZip.compress . BL.fromStrict) gitArchive !! count
          deepest <- unpackStream scratch (wrapped 24) >>= traverse (readBlobs scratch)
          tooDeep <- unpackStream scratch (wrapped 25)
          tooDeepFile <- unpackFromFile unpackFiled scratch (wrapped 25)
          pure
            ( assertEqual "24" (Right gitStreamedRoot) deepest
                `andThen` assertEqual "25" (Left "Failed to open archive (Input requires too many filters for decoding)") (void tooDeep)
                `andThen` assertEqual "25 in a file" (Left "failed to open archive: Input requires too many filters for decoding") (void tooDeepFile)
            ),
      runTestM "a compressed zip is refused when unpacked as nixpkgs' unpack does, which hands it to GNU tar" $
        withScratch "nova-nix-test-zip-tar" $ \scratch ->
          assertEqual "refusal" (Left "failed to open archive: Unrecognized archive format") . void
            <$> unpackFromFile (unpackDirectory Unbounded) scratch (BL.toStrict (GZip.compress (BL.fromStrict gitArchive))),
      runTestM "a compressed zip whose compression is damaged is refused as its decoder refuses it" $
        withScratch "nova-nix-test-zip-damaged-gzip" $ \scratch -> do
          let wrapped = BL.toStrict (GZip.compress (BL.fromStrict (zipOf [stored "f" "x"])))
              -- The deflate stream starts after the gzip header's ten bytes.
              damaged = patched 10 (BS.replicate 4 0xff) wrapped
          outcome <- unpackStream scratch damaged
          pure $ case outcome of
            Left message | "cannot read the archive: gzip stream error: " `T.isPrefixOf` message -> Pass
            other -> Fail ("expected the decoder's refusal, got " <> T.pack (show (void other))),
      runTestM "a zip that lists no entry is an empty tree for libarchive and is refused when it is unpacked as a directory" $
        withScratch "nova-nix-test-zip-empty" $ \scratch -> do
          lenient <- unpackFromFile unpackFiled scratch (zipOf []) >>= traverse (readBlobs scratch)
          strict <- unpackFromFile (unpackDirectory Unbounded) scratch (zipOf [])
          pure (assertEqual "libarchive" (Right (dir [])) lenient `andThen` assertEqual "unzip" (Left "zipfile is empty") (void strict)),
      runTestM "an unpacking that writes past its byte allowance, or places past its entry allowance, is refused at the entry" $
        withScratch "nova-nix-test-zip-allowance" $ \scratch -> do
          let archive = zipOf [stored "small" "abc", stored "big" "0123456789", stored "last" "z"]
          bytes <- unpackFromFile (unpackDirectory (Allowed 5 100)) scratch archive
          entries <- unpackFromFile (unpackDirectory (Allowed 1000 2)) scratch archive
          pure
            ( assertEqual "bytes" (Left "extraction exceeds the size budget at: big") (void bytes)
                `andThen` assertEqual "entries" (Left "extraction exceeds the entry budget at: last") (void entries)
            ),
      runTestM "a path or a link's target either reader gives is a copy, holding none of the archive's chunk" $ do
        let retained =
              zipOf
                [ directoryMember "pkg",
                  (stored "pkg/old.txt" "o") {memberExtra = unicodePathField "pkg/old.txt" "pkg/new.txt"},
                  stored "pkg/readme.txt" "r",
                  withMode 0o120777 (stored "pkg/link" "readme.txt"),
                  withMode 0o120777 (deflated "pkg/zlink" "readme.txt readme.txt")
                ]
            names = either (const []) namesAndTargets
        (_, streamed) <- readChunks sinkedTree [retained]
        seeked <- readSeeking (BS.length retained) sinkedTree retained
        let readings = ("stream", streamed) : [("seeking", tree) | Just (_, tree) <- [seeked]]
            check (label, result) = assertEqual label (7, []) (length (names result), filter (within retained) (names result))
        pure (assertEqual "both readers read" 2 (length readings) `andThen` foldr (andThen . check) Pass readings),
      runTest "any name either reader gives is a copy, holding none of the archive's chunk" everyNameCopied,
      runTest "an entry kept of a central directory under a limit is among the first past the limit by offset, and the first of an offset" everyLimitKept,
      runTestM "a seeking reader limited to two entries reads the three whose local headers come first" $ do
        let archive = zipEnding Reversed [stored (BS.singleton letter) "x" | letter <- [0x61 .. 0x65]]
        limited <- readSeekingAs ReadLikeLibarchive (Just 2) Unbounded seekingPiece sinkedTree archive
        pure (assertEqual "entries" (Just (Right (dir [("a", plain "x"), ("b", plain "x"), ("c", plain "x")]))) (fmap (either (Left . fetchMessage) Right . snd) limited)),
      runTestM "read as unzip reads, libarchive's xl extra field is left unread, so the directory's mode stands" $ do
        let archive = zipOf [(withCentralMode 0o100755 (stored "f" "x")) {memberExtra = attributesRecord 0o100644}]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "libarchive" (Right (dir [("f", plain "x")])) libarchive `andThen` assertEqual "unzip" (Right (dir [("f", TreeFile True "x")])) unzipped),
      runTestM "a central directory read under a limit of entries holds the headers of the limit and one more, and no thunk of those it passes" $
        measuringHeap $ do
          archive <- evaluate (relisted relistedCount BS.empty)
          heapRiseInDirectory (Just 2) archive >>= \case
            Nothing -> pure (Fail "the directory ended before the heap was measured")
            Just rise -> pure (assertEqual ("the heap rose by " <> T.pack (show rise) <> " bytes") True (rise <= heapDirectoryLimit)),
      runTestM "a central directory's Unicode path field, which names nothing, keeps none of the chunk it was read from" $
        measuringHeap $ do
          plainDirectory <- evaluate (relisted relistedCount BS.empty)
          fieldDirectory <- evaluate (relisted relistedCount (unicodePathField BS.empty "p"))
          rises <- (,) <$> heapRiseInDirectory Nothing plainDirectory <*> heapRiseInDirectory Nothing fieldDirectory
          pure $ case rises of
            (Just plainRise, Just fieldRise) ->
              let extra = fieldRise - min fieldRise plainRise
               in assertEqual ("the field added " <> T.pack (show extra) <> " bytes to the heap") True (extra <= heapUnicodeLimit)
            _ -> Fail "a directory ended before the heap was measured",
      runTestM "a deflated file whose sizes follow its data is streamed with none of its contents held" $
        heapCase "deflated" (96 * mebibyte) deflated,
      runTestM "a stored file whose sizes follow its data is streamed with none of its contents held" $
        heapCase "stored" (64 * mebibyte) stored,
      runTestM "a zstd file whose sizes follow its data is streamed with none of its contents held" $
        heapCase "zstd" (64 * mebibyte) (compressedWith 93),
      runTestM "a bzip2 file whose sizes follow its data is streamed with none of its contents held" $
        heapCase "bzip2" (64 * mebibyte) (compressedWith 12),
      runTestM "an xz file whose sizes follow its data is streamed with none of its contents held" $
        heapCase "xz" (64 * mebibyte) (compressedWith 95),
      runTestM "a directory whose sizes follow its data is passed over, inside gzip, with none of the bytes it passes held" $
        measuringHeap $ do
          gzipped <- evaluate (BL.toStrict (GZip.compress passedArchive))
          heapRiseSkipping gzipped >>= \case
            (_, Left failure) -> pure (Fail failure)
            (rise, Right next) -> pure (assertEqual ("the heap rose by " <> T.pack (show rise) <> " bytes") ("f", True) (next, rise <= heapRiseLimit)),
      runTestM "a seeking reader limited to the entries its consumer allows reads what an unlimited one does" $ do
        let archive = zipEnding Reversed [stored (BS.singleton letter) "x" | letter <- [0x61 .. 0x65]]
            allowance = Allowed maxBound 2
            refusal = fmap (either fetchMessage (const "a tree") . snd)
        limited <- readSeekingAs ReadLikeLibarchive (Just 2) allowance seekingPiece sinkedTree archive
        unlimited <- readSeekingAs ReadLikeLibarchive Nothing allowance seekingPiece sinkedTree archive
        pure
          ( assertEqual "limited" (Just "extraction exceeds the entry budget at: c") (refusal limited)
              `andThen` assertEqual "unlimited" (refusal limited) (refusal unlimited)
          ),
      runTest "the checksum is the same whatever the size of the pieces zlib is given" everyPieceChecksummed,
      runTestM "an offset past the archive's end is a short read, never an open of the archive at that offset" $ do
        let members = [stored "a" "1", (stored "b" "2") {memberOffset = OffsetWideAt (2 ^ (50 :: Int))}]
            wideDirectory = zipEnding Wide [stored "a" "1"]
            wideLocator = zipEnding Wide [stored "a" "1"]
            inRecord marker field new archive = case BS.breakSubstring marker archive of
              (before, rest) | not (BS.null rest) -> patched (BS.length before + field) new archive
              _ -> archive
            short = Left "cannot get archive member name: Truncated ZIP file header"
        localOffset <- guardedTree (zipOf members)
        directoryOffset <- guardedTree (inRecord "PK\x06\x06" 48 (littleEndian64 (2 ^ (50 :: Int))) wideDirectory)
        locatorOffset <- guardedTree (inRecord "PK\x06\x07" 8 (littleEndian64 (2 ^ (50 :: Int))) wideLocator)
        pure
          ( assertEqual "local header" short localOffset
              `andThen` assertEqual "directory" short directoryOffset
              `andThen` assertEqual "locator" (Left "not taken") locatorOffset
          ),
      runTestM "read as unzip reads, an end record behind a comment longer than 16 KiB is found, which libarchive's reading does not find" $ do
        let archive = zipEnding (Commented 20000) [stored "f" "x"]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "libarchive" (Left "not taken") libarchive `andThen` assertEqual "unzip" (Right (dir [("f", plain "x")])) unzipped),
      runTestM "read as unzip reads, the systems that keep a Unix mode give it, and a link only from a system that makes links" $ do
        let hosted system mode name contents = (withCentralMode mode (stored name contents)) {memberSystem = system}
            archive =
              zipOf
                [ hosted 16 0o100755 "beos" "b",
                  hosted 13 0o120777 "acorn-link" "target",
                  hosted 12 0o100644 "qdos" "q",
                  hosted 3 0o120777 "unix-link" "t",
                  hosted 1 0o100755 "amiga" "a",
                  hosted 30 0o120777 "atheos-link" "u"
                ]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("beos", plain "b"), ("acorn-link", plain "target"), ("qdos", plain "q"), ("unix-link", TreeSymlink "t"), ("amiga", plain "a"), ("atheos-link", plain "u")])) libarchive
              `andThen` assertEqual "unzip" (Right (dir [("beos", TreeFile True "b"), ("acorn-link", TreeFile True "target"), ("qdos", plain "q"), ("unix-link", TreeSymlink "t"), ("amiga", plain "a"), ("atheos-link", TreeSymlink "u")])) unzipped
          ),
      runTestM "read as unzip reads, only a name ending in a slash is a directory, and an empty link or a mode of another type is a regular file" $ do
        let archive = zipOf [withCentralMode 0o040755 (stored "by-mode" BS.empty), withCentralMode 0o120777 (stored "empty-link" BS.empty), withCentralMode 0o020644 (stored "device" "c")]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Left "file 'device' in tarball has unsupported file type 8192") libarchive
              `andThen` assertEqual "unzip" (Right (dir [("by-mode", TreeFile True ""), ("empty-link", TreeFile True ""), ("device", plain "c")])) unzipped
          ),
      runTestM "a local header's checksum and sizes win over the directory's, with a warning of the first that differs" $ do
        let archive = zipOf [stored "f" "abc"]
            warned = seekingWarned . foldr ($) archive
            tree = Right (dir [("f", plain "abc")])
            said what = ["getting archive member 'f': " <> what]
            crc = patchedEntry 0 centralChecksumField (littleEndian32 0x12345678)
            compressed = patchedEntry 0 centralCompressedField (littleEndian32 4)
            uncompressed = patchedEntry 0 centralUncompressedField (littleEndian32 5)
        byChecksum <- warned [crc]
        byCompressed <- warned [compressed]
        byUncompressed <- warned [uncompressed]
        byAll <- warned [crc, compressed, uncompressed]
        pure
          ( assertEqual "checksum" (Just (said "Inconsistent CRC32 values", tree)) byChecksum
              `andThen` assertEqual "compressed" (Just (said "Inconsistent compressed size: 4 in central directory, 3 in local header", tree)) byCompressed
              `andThen` assertEqual "uncompressed" (Just (said "Inconsistent uncompressed size: 5 in central directory, 3 in local header", tree)) byUncompressed
              `andThen` assertEqual "all three" (Just (said "Inconsistent uncompressed size: 5 in central directory, 3 in local header", tree)) byAll
          ),
      runTestM "the directory's checksum and sizes stand for what a local header leaves out" $ do
        let archive = zipOf [(stored "f" "abc") {memberTrailer = DescriptorSigned}]
        agreeing <- seekingTree archive
        differing <- seekingTree (patchedEntry 0 centralChecksumField (littleEndian32 0xdeadbeef) archive)
        pure
          ( assertEqual "agreeing" (Right (dir [("f", plain "abc")])) agreeing
              `andThen` assertEqual "differing" (Left ("cannot read file from tarball: ZIP bad CRC: 0x" <> T.pack (showHex (crc32 "abc") "") <> " should be 0xdeadbeef")) differing
          ),
      runTestM "two directory entries for one local header are one entry, the first listed" $ do
        let members = [withCentralMode 0o100755 (stored "a" "A"), withCentralMode 0o100644 (stored "b" "B")]
            toFirst = patchedEntry 1 centralOffsetField (littleEndian32 0)
        listedFirst <- seekingTree (toFirst (zipOf members))
        listedLast <- seekingTree (patchedEntry 0 centralOffsetField (littleEndian32 0) (zipEnding Reversed members))
        pure
          ( assertEqual "first listed" (Right (dir [("a", TreeFile True "A")])) listedFirst
              `andThen` assertEqual "last listed" (Right (dir [("a", plain "A")])) listedLast
          ),
      runTestM "read as unzip reads, two directory entries for one local header are a failure, where libarchive's reading takes them for one entry" $ do
        let members = [withCentralMode 0o100755 (stored "a" "A"), withCentralMode 0o100644 (stored "b" "B")]
            archive = patchedEntry 1 centralOffsetField (littleEndian32 0) (zipOf members)
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "libarchive" (Right (dir [("a", TreeFile True "A")])) libarchive `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped),
      runTestM "read as unzip reads, an entry whose header says its sizes follow its data takes the directory's checksum and sizes, which can reach its data into the next entry's header" $ do
        let first = (stored "a" "X") {memberFlags = flagSizesFollow}
            archive = zipOf [first, stored "b" "Y"]
            reached = BS.take reachingBytes (BS.drop (localHeaderSize + BS.length (memberName first)) archive)
            size = littleEndian32 (fromIntegral reachingBytes)
            reaching = patchedEntry 0 centralChecksumField (littleEndian32 (crc32 reached) <> size <> size) archive
        libarchive <- seekingTreeAs ReadLikeLibarchive reaching
        unzipped <- seekingTreeAs ReadLikeUnzip reaching
        pure
          ( assertEqual "libarchive" (Right (dir [("a", plain "X"), ("b", plain "Y")])) libarchive
              `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped
          ),
      runTestM "read as unzip reads, an entry whose header says its sizes follow its data is read by the directory's checksum and sizes, and any other by its header's, where libarchive's reading takes the header's" $ do
        let shortened = patched localChecksumField (littleEndian32 (crc32 "a") <> littleEndian32 1 <> littleEndian32 1)
            following = shortened (zipOf [(stored "f" "abc") {memberTrailer = DescriptorSigned}])
            inHeader = shortened (zipOf [stored "f" "abc"])
        followingLibarchive <- seekingTreeAs ReadLikeLibarchive following
        followingUnzip <- seekingTreeAs ReadLikeUnzip following
        inHeaderUnzip <- seekingTreeAs ReadLikeUnzip inHeader
        pure
          ( assertEqual "sizes follow, libarchive" (Right (dir [("f", plain "a")])) followingLibarchive
              `andThen` assertEqual "sizes follow, unzip" (Right (dir [("f", plain "abc")])) followingUnzip
              `andThen` assertEqual "sizes in the header, unzip" (Right (dir [("f", plain "a")])) inHeaderUnzip
          ),
      runTestM "read as unzip reads, an entry whose header gives a checksum and sizes of nothing is empty, where libarchive's reading takes the directory's" $ do
        let archive = patched localChecksumField (littleEndian32 0 <> littleEndian32 0 <> littleEndian32 0) (zipOf [stored "f" "abc"])
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "libarchive" (Right (dir [("f", plain "abc")])) libarchive `andThen` assertEqual "unzip" (Right (dir [("f", plain "")])) unzipped),
      runTestM "read as unzip reads, a deflated entry whose headers give its uncompressed size as nothing is read, as its checksum is the only check, where libarchive's reading holds the size" $ do
        let text = "alpha alpha alpha alpha"
            archive = withHeaderSizes (crc32 text) (BS.length (payloadOf (deflated "f" text))) 0 (zipOf [deflated "f" text])
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Left ("cannot read file from tarball: ZIP uncompressed data is larger than the declared entry size (read at least " <> T.pack (show (BS.length text)) <> ", expected 0)")) libarchive
              `andThen` assertEqual "unzip" (Right (dir [("f", plain text)])) unzipped
          ),
      runTestM "read as unzip reads, a deflated entry whose stream ends before its compressed size is read, as its checksum is the only check, where libarchive's reading holds the size" $ do
        let text = "alpha alpha alpha alpha"
            stream = payloadOf (deflated "f" text)
            padding = "xxxx"
            archive = zipOf [(deflated "f" text) {memberPayload = Just (stream <> padding)}]
            count = T.pack . show . BS.length
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Left ("cannot read file from tarball: ZIP compressed data is wrong size (read " <> count stream <> ", expected " <> count (stream <> padding) <> ")")) libarchive
              `andThen` assertEqual "unzip" (Right (dir [("f", plain text)])) unzipped
          ),
      runTestM "read as unzip reads, the inflater is given no more than the entry's compressed size, so a stream that wants more fails whatever the archive holds after it" $ do
        let text = "alpha alpha alpha alpha"
            stream = payloadOf (deflated "f" text)
            cut = withHeaderSizes (crc32 text) (BS.length stream - 2) (BS.length text) (zipOf [deflated "f" text])
            refusal = Left "cannot read file from tarball: ZIP decompression failed (-5)"
        libarchive <- seekingTreeAs ReadLikeLibarchive cut
        unzipped <- seekingTreeAs ReadLikeUnzip cut
        pure (assertEqual "libarchive" refusal libarchive `andThen` assertEqual "unzip" refusal unzipped),
      runTestM "read as unzip reads, a deflated entry that inflates past the unpacking's byte allowance is refused at it, whatever uncompressed size its headers give" $
        withScratch "nova-nix-test-zip-bomb" $ \scratch -> do
          let inflated = 100000
              allowance = 1000
              text = BS.replicate inflated 0x61
              archive = withHeaderSizes (crc32 text) (BS.length (payloadOf (deflated "f" text))) 0 (zipOf [deflated "f" text])
          unbounded <- unpackFromFile (unpackDirectory Unbounded) scratch archive
          bounded <- unpackFromFile (unpackDirectory (Allowed allowance 10)) scratch archive
          pure
            ( assertEqual "unbounded" (Right ["f"]) (namesOf <$> unbounded)
                `andThen` assertEqual "bounded" (Left "extraction exceeds the size budget at: f") (void bounded)
            ),
      runTestM "read as unzip reads, a stored entry whose uncompressed size is not its compressed size is a failure, as unzip warns of it" $ do
        let sized uncompressed = withHeaderSizes (crc32 "abc") 3 uncompressed (zipOf [stored "f" "abc"])
        larger <- seekingTreeAs ReadLikeUnzip (sized 5)
        smaller <- seekingTreeAs ReadLikeUnzip (sized 2)
        pure
          ( assertEqual "larger" (Left "cannot read file from tarball: ZIP uncompressed data is wrong size (read 3, expected 5)") larger
              `andThen` assertEqual "smaller" (Left "cannot read file from tarball: ZIP uncompressed data is larger than the declared entry size (read at least 3, expected 2)") smaller
          ),
      runTestM "read as unzip reads, a stored entry of no compressed bytes is checked against its checksum, where libarchive's reading ends it at its header" $ do
        let archive = withHeaderSizes (crc32 "abc") 0 0 (zipOf [stored "f" "abc"])
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("f", plain "")])) libarchive
              `andThen` assertEqual "unzip" (Left ("cannot read file from tarball: ZIP bad CRC: 0x0 should be 0x" <> T.pack (showHex (crc32 "abc") ""))) unzipped
          ),
      runTestM "read as unzip reads, a deflated entry of no compressed bytes is no stream, where libarchive's reading ends it at its header" $ do
        let archive = withHeaderSizes (crc32 "abc") 0 0 (zipOf [deflated "f" "abc"])
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("f", plain "")])) libarchive
              `andThen` assertEqual "unzip" (Left "cannot read file from tarball: ZIP decompression failed (-5)") unzipped
          ),
      runTestM "read as unzip reads, an entry whose header gives its compressed size as the marker, with no Zip64 field, claims the marker's bytes, which run into the directory, where libarchive's reading takes the directory's size" $ do
        let archive = patched localCompressedField (littleEndian32 sizeMarker) (zipOf [stored "f" "abc"])
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "libarchive" (Right (dir [("f", plain "abc")])) libarchive `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped),
      runTestM "read as unzip reads, an entry whose data holds the local header of another that the directory lists is a failure" $ do
        let inner = stored "b" "2"
            carrier = stored "a" (localEntry inner)
            nested = inner {memberOffset = OffsetWideAt (localHeaderSize + BS.length (memberName carrier))}
            archive = zipOf [carrier, nested]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("a", plain (localEntry inner)), ("b", plain "2")])) libarchive
              `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped
          ),
      runTestM "read as unzip reads, entries whose parts do not overlap read as libarchive reads them, whichever way the directory is written" $ do
        let members =
              [ directoryMember "pkg",
                deflated "pkg/a.txt" "alpha alpha",
                (stored "pkg/b.txt" "beta") {memberTrailer = DescriptorSigned},
                (deflated "pkg/c.txt" "gamma gamma") {memberTrailer = DescriptorBare},
                withMode 0o100755 (stored "pkg/run" "#!/bin/sh\n")
              ]
            tree = Right (dir [("pkg", dir [("a.txt", plain "alpha alpha"), ("b.txt", plain "beta"), ("c.txt", plain "gamma gamma"), ("run", TreeFile True "#!/bin/sh\n")])])
            endings = [Ordinary, Reversed, Wide, Commented 100]
        unzipped <- traverse (seekingTreeAs ReadLikeUnzip . (`zipEnding` members)) endings
        pure (assertEqual "trees" (map (const tree) endings) unzipped),
      runTestM "read as unzip reads, an entry whose data runs into the central directory is a failure" $ do
        let archive = patched localCompressedField (littleEndian32 40) (zipOf [stored "f" "abc"])
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "unzip" (Left overlapRefusal) unzipped),
      runTestM "read as unzip reads, with a Zip64 end record, an entry whose data runs a byte into the central directory is a failure" $ do
        let archive = patched localCompressedField (littleEndian32 4) (zipEnding Wide [stored "f" "abc"])
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure (assertEqual "unzip" (Left overlapRefusal) unzipped),
      runTestM "read as unzip reads, with a Zip64 end record whose size runs a byte into the locator, the archive is a failure, where libarchive's reading reads it" $ do
        let archive = zipEnding Wide [stored "f" "abc"]
            recordAt = BS.length (fst (BS.breakSubstring "PK\x06\x06" archive))
            overrunning = patched (recordAt + signatureSize) (littleEndian64 (zip64RecordRemainder + 1)) archive
        libarchive <- seekingTreeAs ReadLikeLibarchive overrunning
        unzipped <- seekingTreeAs ReadLikeUnzip overrunning
        pure (assertEqual "libarchive" (Right (dir [("f", plain "abc")])) libarchive `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped),
      runTestM "read as unzip reads, an entry that the directory places in the name or the extra field of the entry before it is a failure" $ do
        let inner = stored "b" "2"
            placedAt offset = inner {memberOffset = OffsetWideAt offset}
            named = stored (localEntry inner) "A"
            extended = (stored "a" "A") {memberExtra = record unknownRecord (localEntry inner)}
            inName = zipOf [named, placedAt localHeaderSize]
            inExtra = zipOf [extended, placedAt (localHeaderSize + BS.length (memberName extended) + extraRecordSize)]
        nameLibarchive <- seekingTreeAs ReadLikeLibarchive inName
        nameUnzip <- seekingTreeAs ReadLikeUnzip inName
        extraLibarchive <- seekingTreeAs ReadLikeLibarchive inExtra
        extraUnzip <- seekingTreeAs ReadLikeUnzip inExtra
        pure
          ( assertEqual "name, libarchive" (Right (dir [(BS.takeWhile (/= 0) (memberName named), plain "A"), ("b", plain "2")])) nameLibarchive
              `andThen` assertEqual "name, unzip" (Left overlapRefusal) nameUnzip
              `andThen` assertEqual "extra field, libarchive" (Right (dir [("a", plain "A"), ("b", plain "2")])) extraLibarchive
              `andThen` assertEqual "extra field, unzip" (Left overlapRefusal) extraUnzip
          ),
      runTestM "read as unzip reads, an entry whose data holds the local header of another is a failure, however much longer than the data the first entry's own header is" $ do
        let inner = stored "b" "2"
            carrier = (stored (BS.replicate headerPadding 0x78) (localEntry inner)) {memberExtra = record unknownRecord (BS.replicate headerPadding 0)}
            headerEnd = localHeaderSize + BS.length (memberName carrier) + BS.length (memberExtra carrier)
            archive = zipOf [carrier, inner {memberOffset = OffsetWideAt headerEnd}]
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [(memberName carrier, plain (localEntry inner)), ("b", plain "2")])) libarchive
              `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped
          ),
      runTestM "read as unzip reads, an entry that the directory places in the end record's comment is a failure" $ do
        let inner = stored "b" "2"
            members offset = [stored "a" "A", inner {memberOffset = OffsetWideAt offset}]
            commentAt = BS.length (zipOf (members 0))
            archive = zipEnding (Annotated (localEntry inner)) (members commentAt)
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("a", plain "A"), ("b", plain "2")])) libarchive
              `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped
          ),
      runTestM "read as unzip reads, an entry that the directory places in the Zip64 end record is a failure" $ do
        let inner = stored "b" "2"
            members offset = [stored "a" "A", inner {memberOffset = OffsetWideAt offset}]
            recordAt = BS.length (zipOf (members 0)) - endRecordSize
            archive = zipEnding (WideHolding (localEntry inner)) (members (recordAt + zip64RecordSize))
        libarchive <- seekingTreeAs ReadLikeLibarchive archive
        unzipped <- seekingTreeAs ReadLikeUnzip archive
        pure
          ( assertEqual "libarchive" (Right (dir [("a", plain "A"), ("b", plain "2")])) libarchive
              `andThen` assertEqual "unzip" (Left overlapRefusal) unzipped
          ),
      runTest "a range that ends where another begins does not overlap it, and one that shares a byte does" $
        let against (begin, size) = isJust (coverAdd (spanOf 4 4) emptyCover >>= coverAdd (spanOf begin size))
         in assertEqual "accepted" [True, True, True, False, False, False, False] (map against [(0, 4), (8, 4), (5, 0), (0, 5), (7, 5), (5, 1), (0, 20)]),
      runTest "a cover refuses exactly the ranges that share a byte with one it holds, as a check of every pair does" everySpanChecked,
      runTestM "a central directory that goes wrong is refused in libarchive's words" $ do
        let two = zipOf [stored "a" "1", stored "b" "2"]
            one = zipOf [stored "f" "x"]
            firstCentral archive = case centralHeaders archive of
              start : _ -> start
              [] -> 0
            locals = BS.take (firstCentral one) one
            cutHeader = locals <> "PK\x01\x02" <> BS.replicate 10 0 <> endRecordOf 1 14 (BS.length locals)
            commentCut = patchedEntry 0 centralCommentLengthField (littleEndian16 100) one
            available = BS.length (BS.drop (firstCentral one) commentCut) - 46
            refusal reason = Left ("cannot get archive member name: " <> reason)
        misaligned <- seekingTree (patchedEntry 0 centralCommentLengthField (littleEndian16 3) two)
        cutAtHeader <- seekingTree cutHeader
        cutAtComment <- seekingTree commentCut
        misplaced <- seekingTree (patchedEntry 0 centralOffsetField (littleEndian32 1) one)
        pure
          ( assertEqual "signature" (refusal "Invalid central directory signature") misaligned
              `andThen` assertEqual "header" (refusal "Truncated ZIP file header") cutAtHeader
              `andThen` assertEqual "comment" (refusal ("Truncated input file (needed 101 bytes, only " <> T.pack (show available) <> " available)")) cutAtComment
              `andThen` assertEqual "offset" (refusal "Damaged Zip archive") misplaced
          ),
      runTestM "a local header's offset a Zip64 extra field gives is read" $
        assertEqual "tree" (Right (dir [("a", plain "1"), ("b", plain "2")])) <$> seekingTree (zipOf [stored "a" "1", (stored "b" "2") {memberOffset = OffsetWide}]),
      runTestM "an entry that says its sizes follow its data, and has no descriptor, ends where the next header or the directory begins" $ do
        let alone = [(deflated "f" "contents contents") {memberFlags = 8}]
        beforeEntry <- treeOfMembers (alone ++ [stored "g" "after"])
        beforeDirectory <- treeOfMembers alone
        pure
          ( assertEqual "before an entry" (Right (dir [("f", plain "contents contents"), ("g", plain "after")])) beforeEntry
              `andThen` assertEqual "before the directory" (Right (dir [("f", plain "contents contents")])) beforeDirectory
          )
    ]
  where
    -- A range, by where it starts and how many bytes it takes, of at most
    -- eight bytes among forty, so that ranges overlap often, and some take
    -- no bytes at all.
    genRange = do
      begin <- QC.choose (0, 40)
      size <- QC.choose (0, 8 :: Int)
      pure (begin, fromIntegral size)
    withScratch name use = do
      tmpBase <- getTemporaryDirectory
      let scratch = tmpBase </> name
      forceRemoveIfExists scratch
      createDirectoryIfMissing True scratch
      outcome <- use scratch
      forceRemoveIfExists scratch
      pure outcome
    unpackStream scratch archive = do
      pull <- chunkSource [archive]
      either (Left . fetchMessage) (Right . datedTree) . snd <$> unpackArchive scratch pull
    unpackFiled scratch path = fmap (fmap datedTree) <$> unpackArchiveFile scratch path
    -- The archive is written to a file under the scratch directory, whose
    -- other files are the numbered blobs.
    unpackFromFile unpack scratch archive = do
      let path = scratch </> "archive.zip"
      BS.writeFile path archive
      either (Left . fetchMessage) Right . snd <$> unpack scratch path
