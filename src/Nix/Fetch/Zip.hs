{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | The entries of a zip archive, read as libarchive's zip reader reads
-- them: the reader upstream's tarball fetcher unpacks a zip with.
--
-- libarchive has two readers for zip and picks one by the input.  An
-- archive it can seek in, which is a file on disk, goes to the seeking
-- reader ('seekableZip'): it finds the end-of-central-directory record in
-- the archive's last 16 KiB, reads the central directory, and reads the
-- entries in the order of their local headers' offsets.  The central
-- directory is where a writer puts an entry's mode and sizes, so a file's
-- executable bit and a link are known.  An archive it can only read
-- forward, which is a download as it arrives, goes to the streaming reader
-- ('zipReader'): it walks the local file headers in the order the archive
-- holds them, skipping what lies between one entry and the next, and
-- stops at the first central directory header or end-of-archive record.
-- Nothing in a local header says an entry's file mode, so there a regular
-- file is not executable and a link is not a link unless the header
-- carries the @xl@ extra field libarchive writes for this reader, which
-- holds the external file attributes.
--
-- The seeking reader reads by libarchive's rules, or by those of Info-ZIP's
-- @unzip@ where the two differ ('Reading'): @unzip@ looks for the end record
-- in more of the archive's end, reads a Unix mode from the attributes of
-- more systems' archives, takes an entry for a directory only by its name
-- and for a link only when a system that makes links says so, takes an
-- entry's checksum and sizes from its local header as they are, or from the
-- central directory when the header says they follow the data (libarchive
-- takes the directory's for any the header leaves out), checks a deflated
-- entry by its checksum alone, and does not read the @xl@ extra field,
-- which is libarchive's own.  Read as @unzip@ reads, an archive
-- whose parts overlap is refused, as @unzip@ refuses a zip bomb.
-- The parts are ranges of the archive's bytes ('Cover'): the central
-- directory, the end record with its comment, the Zip64 locator and the
-- Zip64 end record when the directory is read from a Zip64 end record, and
-- each entry's local header with its compressed data.  An entry that takes
-- a byte another part has taken fails the archive in @unzip@'s words.
--
-- Every archive @unzip@ refuses for overlapping parts is refused here,
-- apart from overlaps involving a data descriptor, which are not counted:
-- nixpkgs' @unzip@ sizes a descriptor in a way that raises false alarms on
-- some archives, on those of Java's zip library, which sets the Zip64 flag
-- wrongly, and on those that mix Zip64 and plain entries.  Nor is a Zip64
-- end record that @unzip@ accepts on checks of its own and nova-nix does
-- not: its locator and record are parts to @unzip@ and no part here.
-- Some crafted archives that @unzip@ extracts are refused here: a
-- directory entry's header and data are a part here, where @unzip@ only
-- checks where a directory entry starts, a deflated entry's part runs to
-- its compressed size, where @unzip@'s ends with the stream, and two
-- central directory entries for one local header are refused whatever
-- they name.  An entry whose own header cannot be read fails as that
-- header does, before its range is looked at.
--
-- Both readers read names from the local header, as C strings, so a name
-- ends at its first NUL.  An entry whose name ends in a slash is a
-- directory, and a name with only backslashes in it, from a writer that
-- marks itself MS-DOS, is read with slashes.
--
-- Every header holds when its entry was last modified as MS-DOS keeps a
-- time: a date and a time of day in a zone it does not name, which
-- libarchive takes for the zone of the machine that reads the archive.  The
-- extra fields hold seconds that count from one moment everywhere, and
-- stand in place of it ('Modified').
--
-- A file's contents are stored, deflated, or compressed by bzip2, xz or
-- zstd, the methods libarchive reads with the libraries upstream builds
-- it with, and each entry's CRC-32 and sizes are checked against its
-- header, or against the data descriptor after it when the header says
-- they follow the data.  A compressed entry ends where its stream does,
-- as libarchive's decoder for its method finds that end, and a stored one
-- whose sizes follow its data ends at the first descriptor signature that
-- is followed by the checksum of the bytes before it, so a descriptor
-- without its signature ends no stored entry.  Read as @unzip@ reads, the
-- methods are those of nixpkgs' @unzip@, which is built with bzip2: a
-- compressed entry is checked by its CRC-32 alone, so its stream may end
-- before the compressed size its header gives and decode to a size other
-- than the one it gives, and a stored entry's uncompressed size must be
-- its compressed size, as @unzip@ warns of a difference, which fails
-- nixpkgs' unpack.  Zip64 sizes are read.  An encrypted entry, and one
-- that another method compresses, which libarchive reads when it is LZMA
-- or PPMd, is refused in libarchive's words.
--
-- The streaming reader passes over an entry that is not a regular file as
-- libarchive's does, checking nothing: its compressed bytes are dropped
-- when its header counts them, and otherwise a deflated entry is inflated
-- to the end of its stream and any other's bytes are passed up to the
-- first data descriptor signature, and the descriptor after it.
--
-- The readers are machines run in a monad, since decoding is stateful:
-- the monad and the decoders are arguments, so the machines run in @IO@
-- over zlib, libbz2, liblzma and libzstd ('zipDecoders'), and could run in
-- a pure monad over stand-ins.  Their entries are "Nix.Fetch.Tar"'s, which
-- describe what libarchive gives a caller whatever the format.
module Nix.Fetch.Zip
  ( -- * Reading
    Decoders (..),
    ZipStep (..),
    ZipBody (..),
    ZipFailure (..),
    zipReader,
    startsZip,

    -- * Reading with seeks
    Random (..),
    Reading (..),
    seekableZip,
    retainEntry,

    -- * Decoding
    zipDecoders,

    -- * Times
    DosTime (..),
    dosMoment,

    -- * Checksums
    crc32,
    crc32In,
  )
where

import qualified Codec.Compression.Lzma as Lzma
import qualified Codec.Compression.Zlib.Internal as Zlib
import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Foldable (foldlM)
import Data.Int (Int32, Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Types (CInt (..), CUInt (..), CULong (..))
import Foreign.Ptr (Ptr, castPtr)
import Nix.Compression.Decoder (Call (..), Decoder (..), Status (..), bzip2Decoder, zstdDecoder, zstdOutputBytes)
import qualified Nix.Compression.Stream as Stream
import Nix.Fetch.Cover (Cover, Span, coverAdd, emptyCover, spanOf)
import Nix.Fetch.Tar (TarEntry (..), TarNode (..), cString, truncatedInput)
import qualified NovaCache.Xz as Xz
import Numeric (showHex)
import Numeric.Natural (Natural)
import System.IO.Unsafe (unsafeDupablePerformIO)

-- ---------------------------------------------------------------------------
-- Steps
-- ---------------------------------------------------------------------------

-- | What a reader decodes an entry with: for each method it reads besides
-- storing, what starts the decoding of one entry's stream, and what gives
-- the moment a MS-DOS time names.  A deflate stream is raw, as a zip entry
-- carries no zlib or gzip frame.  A decoder that cannot be started gives its
-- library's reason, and so does one that fails.
data Decoders m = Decoders
  { decodeDeflate :: m (Zlib.DecompressStream m),
    decodeBzip2 :: m (Either Int (Decoder m Int)),
    decodeXz :: m (Lzma.DecompressStream m),
    decodeZstd :: m (Either Text (Decoder m Text)),
    decodeDosTime :: DosTime -> m Int64
  }

-- | Why a zip stopped reading.  A header and a file's contents fail in
-- libarchive's words, and a refusal that only a reading as @unzip@ reads
-- makes is in @unzip@'s.
data ZipFailure
  = -- | A header, with the name the entry has so far, if it has one.
    ZipHeaderFailure !(Maybe ByteString) !Text
  | -- | A regular file's contents.
    ZipDataFailure !Text
  | -- | A refusal in @unzip@'s words, which are the whole failure: no
    -- entry's name goes with it.
    ZipRefusal !Text
  | -- | The compressed bytes the archive is read from could not be
    -- decompressed, for the decompressor's reason: the failure of a source
    -- the reader is given, which its caller makes this of.
    ZipUnreadable !Text
  deriving (Eq, Show)

-- | A reader between entries.  Every continuation is an action, so an
-- entry is handed over before the next is worked out.
data ZipStep m
  = -- | A regular file, and the action that starts its contents.
    ZipFile !TarEntry (m (ZipBody m))
  | -- | An entry that is not a regular file, and what reads after it.
    ZipOther !TarEntry !TarNode (m (ZipStep m))
  | ZipDone
  | ZipFail !ZipFailure

-- | The contents of a regular file, as the decoder gives them.
data ZipBody m
  = ZipChunk !ByteString (m (ZipBody m))
  | -- | The contents are complete and agree with the header's checks, and
    -- the archive goes on.
    ZipEnd (m (ZipStep m))
  | ZipBodyFail !ZipFailure

-- | Where a reader gets bytes, how it decodes, and where it goes when an
-- entry is done.
data Env m = Env
  { envDecoders :: Decoders m,
    -- | The next chunk of the archive, empty at its end.
    envPull :: m ByteString,
    -- | What follows a regular file's contents, given the bytes read past
    -- them.
    envNext :: ByteString -> m (ZipStep m),
    -- | What follows an entry that is not a regular file, given its header
    -- and the bytes read past that.
    envSkip :: Local -> ByteString -> m (ZipStep m),
    -- | Whose rules say what an entry is.
    envReading :: Reading
  }

-- | Start the streaming reader over an archive's chunks, which end with an
-- empty one.
zipReader :: (Monad m) => Decoders m -> m ByteString -> m (ZipStep m)
zipReader decoders pull = nextHeader (streamingEnv decoders pull) BS.empty

-- | The streaming reader's environment: an entry is followed by the next
-- local header in the bytes, whatever lies between.
streamingEnv :: (Monad m) => Decoders m -> m ByteString -> Env m
streamingEnv decoders pull = env
  where
    env = Env decoders pull (nextHeader env) (skipEntry env) ReadLikeLibarchive

-- | The decoders of zlib, libbz2, liblzma and libzstd, in @IO@, started as
-- libarchive's zip reader starts them: an xz entry holds one xz stream,
-- not a run of them.  Its decoder's memory is held to the bound an xz
-- download's is ("Nix.Compression.Stream"), where libarchive's has none.
-- A MS-DOS time is read in this machine's zone ('dosMoment').
zipDecoders :: Decoders IO
zipDecoders =
  Decoders
    { decodeDeflate = pure (Zlib.decompressIO Zlib.rawFormat Zlib.defaultDecompressParams),
      decodeBzip2 = bzip2Decoder,
      decodeXz =
        Lzma.decompressIO
          Lzma.defaultDecompressParams
            { Lzma.decompressConcatenated = False,
              Lzma.decompressMemLimit = xzDecoderMemoryBytes
            },
      decodeZstd = zstdDecoder,
      decodeDosTime = dosMoment
    }

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | The signatures a zip reader meets, after their @PK@.
localSignature, centralSignature, endSignature, zip64EndSignature, zip64LocatorSignature, descriptorSignature, spannedSignature :: ByteString
localSignature = BS.pack [0x03, 0x04]
centralSignature = BS.pack [0x01, 0x02]
endSignature = BS.pack [0x05, 0x06]
zip64EndSignature = BS.pack [0x06, 0x06]
zip64LocatorSignature = BS.pack [0x06, 0x07]
descriptorSignature = BS.pack [0x07, 0x08]
spannedSignature = "00"

-- | The two bytes every signature starts with.
signaturePrefix :: ByteString
signaturePrefix = "PK"

-- | A whole signature, from the name of its second half.
signed :: ByteString -> ByteString
signed = (signaturePrefix <>)

-- | Whether bytes start a zip archive, as libarchive's streaming reader
-- bids for one: by the first signature it knows.
startsZip :: ByteString -> Bool
startsZip bytes = case BS.stripPrefix signaturePrefix bytes of
  Just rest -> any (`BS.isPrefixOf` rest) [centralSignature, localSignature, endSignature, zip64EndSignature, descriptorSignature, spannedSignature]
  Nothing -> False

-- | The bytes of a local file header before its name, of a central
-- directory header before its name, of an end-of-central-directory record
-- and of the locator that points at a Zip64 one.
localHeaderBytes, centralHeaderBytes, endRecordBytes, zip64LocatorBytes :: Int
localHeaderBytes = 30
centralHeaderBytes = 46
endRecordBytes = 22
zip64LocatorBytes = 20

-- | The bytes of a signature.
signatureBytes :: Int
signatureBytes = 4

-- | The bytes of a Zip64 end-of-central-directory record that hold its
-- fields, and the most one may take in all.
zip64EndFieldBytes, zip64EndMaxBytes :: Int
zip64EndFieldBytes = 56
zip64EndMaxBytes = 16384

-- | How much of an archive's end the seeking reader searches for the
-- end-of-central-directory record: libarchive's, and @unzip@'s, which
-- allows for the longest comment a record can carry.
libarchiveSearchBytes, unzipSearchBytes :: Int
libarchiveSearchBytes = 16384
unzipSearchBytes = 66000

-- | How many bytes the search for the central directory needs in hand
-- before it looks for a signature among them.
directoryScanBytes :: Int
directoryScanBytes = 20

-- | The bytes the reader looks ahead at the end of an entry whose sizes
-- follow its data: the longest data descriptor, a signature and a checksum
-- with two sizes of eight bytes.
descriptorLookahead :: Int
descriptorLookahead = 24

-- | What opens a data descriptor, when its writer gives it one.
descriptorMarker :: ByteString
descriptorMarker = signed descriptorSignature

-- | The bytes of an extra field record's header: its id and size.
extraRecordHeaderBytes :: Int
extraRecordHeaderBytes = 4

-- | The most a link's target may take, compressed or not.
maxLinkBytes :: Word64
maxLinkBytes = 64 * 1024

-- | A header's flags.
flagEncrypted, flagLengthAtEnd, flagStrongEncryption :: Word16
flagEncrypted = 0x0001
flagLengthAtEnd = 0x0008
flagStrongEncryption = 0x0040

-- | The compression methods read here, the method WinZip's AES encryption
-- names, and the 32-bit size that stands for a 64-bit one in the Zip64
-- extra field.
methodStored, methodDeflated, methodBzip2, methodZstd, methodXz, methodAes :: Word16
methodStored = 0
methodDeflated = 8
methodBzip2 = 12
methodZstd = 93
methodXz = 95
methodAes = 99

zip64Marker :: Word64
zip64Marker = 0xffffffff

-- | The extra fields that change what an entry is: Zip64 sizes, the path
-- Info-ZIP's Unicode field gives, and libarchive's own attributes field;
-- and WinZip's AES field, which libarchive refuses when it is too short to
-- hold what it must.
extraZip64, extraUnicodePath, extraAttributes, extraAes :: Word16
extraZip64 = 0x0001
extraUnicodePath = 0x7075
extraAttributes = 0x6c78
extraAes = 0x9901

-- | The extra fields that say when an entry was last modified: NTFS's,
-- PKWARE's for Unix, Info-ZIP's for Unix, and the extended timestamp field,
-- which libarchive refuses when it is empty.
extraNtfs, extraPkwareUnix, extraInfoZipUnix, extraTimestamps :: Word16
extraNtfs = 0x000a
extraPkwareUnix = 0x000d
extraInfoZipUnix = 0x5855
extraTimestamps = 0x5455

-- | The bytes of WinZip's AES field: a vendor version, the vendor's two
-- letters, a key strength and the method the data is compressed with.
aesFieldBytes :: Int
aesFieldBytes = 6

-- | The file type bits of a mode, and the types libarchive tells apart.
typeMask, typeRegular, typeDirectory, typeSymlink, typeFifo :: Word16
typeMask = 0o170000
typeRegular = 0o100000
typeDirectory = 0o040000
typeSymlink = 0o120000
typeFifo = 0o010000

-- | The owner-execute bit of a mode, and the modes libarchive gives an
-- entry that carries none.
ownerExecute, defaultMode, defaultDirectoryMode, executableBits, readOnlyMask :: Word16
ownerExecute = 0o100
defaultMode = 0o664
defaultDirectoryMode = 0o775
executableBits = 0o111
readOnlyMask = 0o555

-- | The version-made-by system byte of MS-DOS and of Unix, and of the other
-- systems @unzip@ reads a Unix mode from, in the high half of the external
-- attributes: VMS, Atari, QDOS, Acorn, BeOS, Tandem and AtheOS.
systemMsdos, systemVms, systemUnix, systemAtari, systemQdos, systemAcorn, systemBeos, systemTandem, systemAtheos :: Word8
systemMsdos = 0
systemVms = 2
systemUnix = 3
systemAtari = 5
systemQdos = 12
systemAcorn = 13
systemBeos = 16
systemTandem = 17
systemAtheos = 30

-- | The systems whose archives hold a Unix mode that @unzip@ reads, and
-- those among them that it takes a symbolic link mode from.
unzipUnixSystems, unzipLinkSystems :: [Word8]
unzipUnixSystems = [systemVms, systemUnix, systemAtari, systemQdos, systemAcorn, systemBeos, systemTandem, systemAtheos]
unzipLinkSystems = [systemVms, systemUnix, systemAtari, systemBeos, systemAtheos]

-- | The MS-DOS attribute bits for a directory and for read-only.
dosDirectory, dosReadOnly :: Word64
dosDirectory = 0x10
dosReadOnly = 0x01

-- | The codes zlib's @inflate@ gives that libarchive reports.
zlibBufferError, zlibDataError, zlibNeedDictionary :: Int
zlibBufferError = -5
zlibDataError = -3
zlibNeedDictionary = 2

-- | A little-endian field of the given width at an offset, the missing
-- bytes of a short input taken as absent.
field :: Int -> Int -> ByteString -> Word64
field offset width = BS.foldr (\byte acc -> (acc `shiftL` 8) .|. fromIntegral byte) 0 . BS.take width . BS.drop offset

byteCount :: ByteString -> Word64
byteCount = fromIntegral . BS.length

-- | A count of bytes as the length of a range of the archive.  A count of
-- bytes is not negative; one that is, which no header gives, takes none.
byteLength :: (Integral a) => a -> Natural
byteLength = fromInteger . max 0 . toInteger

-- | Whether bytes begin with a signature, given the name of its second
-- half.
startsWithSignature :: ByteString -> ByteString -> Bool
startsWithSignature second = BS.isPrefixOf (signed second)

-- ---------------------------------------------------------------------------
-- The local file header
-- ---------------------------------------------------------------------------

-- | What an entry's headers, with their extra fields, say.
data Local = Local
  { localSystem :: !Word8,
    localFlags :: !Word16,
    localMethod :: !Word16,
    localCrc :: !Word32,
    localCompressed :: !Word64,
    localUncompressed :: !Word64,
    -- | Where the entry's local header is, once the central directory says:
    -- none in a stream, which has no use for it.
    localOffset :: !Int64,
    -- | The file type and permission bits, none until a field gives them.
    localMode :: !Word16,
    localPath :: !ByteString,
    -- | When the entry was last modified, by the best of what says so.
    localModified :: !Modified,
    -- | Whether a Zip64 extra field was read, which makes the sizes of a
    -- data descriptor eight bytes each to libarchive's skip.
    localWide :: !Bool
  }

-- | A header that says nothing yet, which the headers read fill in.
blankLocal :: Local
blankLocal = Local 0 0 0 0 0 0 0 0 BS.empty (ByHeader (DosTime 0)) False

hasFlag :: Word16 -> Local -> Bool
hasFlag flag local = localFlags local .&. flag /= 0

-- | Whether the header holds the entry's sizes, as it does unless they
-- follow the data.
sizesInHeader :: Local -> Bool
sizesInHeader = not . hasFlag flagLengthAtEnd

-- | Whether the header gives the length of the entry's compressed bytes:
-- it does when it holds the sizes, and otherwise only when it gives one
-- anyway.
knownLength :: Local -> Bool
knownLength local = sizesInHeader local || localCompressed local > 0

-- | Whether the entry has declared an uncompressed size that the contents
-- are held to as they arrive.
sizeIsSet :: Local -> Bool
sizeIsSet local = sizesInHeader local || (localUncompressed local > 0 && localUncompressed local /= zip64Marker)

-- | A local header's fixed fields laid over what the entry already has,
-- and the lengths of the name and extra field after them.  The input is at
-- least 'localHeaderBytes' long.  The header's own system byte and flags,
-- method, checksum and sizes replace the earlier ones, its time replaces
-- one that a header gave ('refinedBy'), and the mode and offset stay.  Read
-- as @unzip@ reads, a header whose flags say the checksum and sizes follow
-- the data does not replace them: the ones the entry has, the central
-- directory's, stand.
parseLocal :: Reading -> Local -> ByteString -> (Local, Int, Int)
parseLocal reading base bytes =
  ( base
      { localSystem = fromIntegral (field 5 1 bytes),
        localFlags = flags,
        localMethod = fromIntegral (field 8 2 bytes),
        localCrc = trusted (localCrc base) (fromIntegral (field 14 4 bytes)),
        localCompressed = trusted (localCompressed base) (field 18 4 bytes),
        localUncompressed = trusted (localUncompressed base) (field 22 4 bytes),
        localModified = localModified base `refinedBy` ByHeader (DosTime (fromIntegral (field 10 4 bytes)))
      },
    fromIntegral (field 26 2 bytes),
    fromIntegral (field 28 2 bytes)
  )
  where
    flags = fromIntegral (field 6 2 bytes)
    trusted :: a -> a -> a
    trusted kept given
      | reading == ReadLikeUnzip && flags .&. flagLengthAtEnd /= 0 = kept
      | otherwise = given

-- | Read an extra field's records in order.  A field too short for a
-- record is ignored when it is all zeros, which some writers pad with,
-- and is a failure otherwise; a record that runs past the field is one.
applyExtras :: Reading -> ByteString -> Local -> Either Text Local
applyExtras reading extra local
  | BS.length extra < extraRecordHeaderBytes && BS.any (/= 0) extra =
      Left ("Too-small extra data: Need at least 4 bytes, but only found " <> T.pack (show (BS.length extra)) <> " bytes")
  | otherwise = records extra local
  where
    records rest current
      | BS.length rest < extraRecordHeaderBytes = Right current
      | otherwise =
          let size = fromIntegral (field 2 2 rest)
              available = BS.length rest - extraRecordHeaderBytes
              body = BS.take size (BS.drop extraRecordHeaderBytes rest)
           in if size > available
                then Left ("Extra data overflow: Need " <> T.pack (show size) <> " bytes but only found " <> T.pack (show available) <> " bytes")
                else applyRecord reading (fromIntegral (field 0 2 rest)) body current >>= records (BS.drop (extraRecordHeaderBytes + size) rest)

-- | One extra field record's effect on an entry.  libarchive's attributes
-- field is its own, so a reading that follows @unzip@ leaves it unread,
-- and refuses an extended timestamp field with no flags byte and an AES
-- field too short for its six bytes, both of which @unzip@ passes over.
applyRecord :: Reading -> Word16 -> ByteString -> Local -> Either Text Local
applyRecord reading ident body local
  | ident == extraZip64 = (\widened -> widened {localWide = True}) <$> zip64Fields body local
  | ident == extraUnicodePath = Right (unicodePath body local)
  | ReadLikeLibarchive <- reading, ident == extraAttributes = Right (attributes body local)
  | ReadLikeLibarchive <- reading, ident == extraTimestamps, BS.null body = Left "Incomplete extended time field"
  | Just given <- modifiedField ident body = Right local {localModified = localModified local `refinedBy` given}
  | ReadLikeLibarchive <- reading, ident == extraAes, BS.length body < aesFieldBytes = Left "Incomplete AES field"
  | otherwise = Right local

-- | The 64-bit fields a Zip64 record holds, in the order of the 32-bit
-- fields that hold 'zip64Marker': the uncompressed size, the compressed
-- size and the local header's offset.
zip64Fields :: ByteString -> Local -> Either Text Local
zip64Fields body local = do
  (uncompressed, afterUncompressed) <- widen "uncompressed size" (localUncompressed local) body
  (compressed, afterCompressed) <- widen "compressed size" (localCompressed local) afterUncompressed
  (offset, _) <- widen "local header offset" (fromIntegral (localOffset local)) afterCompressed
  pure local {localUncompressed = uncompressed, localCompressed = compressed, localOffset = fromIntegral offset}
  where
    widen what size bytes
      | size /= zip64Marker = Right (size, bytes)
      | BS.length bytes < 8 || wide > fromIntegral (maxBound :: Int64) = Left ("Malformed 64-bit " <> what)
      | otherwise = Right (wide, BS.drop 8 bytes)
      where
        wide = field 0 8 bytes

-- | When an extra field says its entry was last modified, if it does.
-- PKWARE's and Info-ZIP's fields for Unix hold the time after that of the
-- last access, and PKWARE's is read only when it holds the owner too, and
-- the extended timestamp field holds it first, when a flag says so.
modifiedField :: Word16 -> ByteString -> Maybe Modified
modifiedField ident body
  | ident == extraNtfs = ByNtfs <$> ntfsModified (BS.drop 4 body)
  | ident == extraPkwareUnix, BS.length body >= 12 = Just (unixTime 4)
  | ident == extraInfoZipUnix, BS.length body >= 8 = Just (unixTime 4)
  | ident == extraTimestamps, BS.length body >= 5, field 0 1 body .&. 1 /= 0 = Just (unixTime 1)
  | otherwise = Nothing
  where
    unixTime offset = ByUnix (unixSeconds (fromIntegral (field offset 4 body)))

-- | The seconds a 32-bit Unix time counts.  One with its high bit set is a
-- time before the epoch where that is in 1960 or later, and otherwise one
-- after 2038, as libarchive takes it.
unixSeconds :: Word32 -> Int64
unixSeconds raw
  | signed32 >= from1960 = signed32
  | otherwise = fromIntegral raw
  where
    signed32 = fromIntegral (fromIntegral raw :: Int32)
    from1960 = negate ((10 * 365 + 3) * 24 * 60 * 60)

-- | The time in the attributes of an NTFS field, each a tag, a size and as
-- many bytes: the first of the three times that an attribute of tag 1
-- holds, from the last such attribute that has one.  It counts ticks of 100
-- nanoseconds from 1601, and a count of none is a time the writer did not
-- know.
ntfsModified :: ByteString -> Maybe Int64
ntfsModified = go Nothing
  where
    go !known rest
      | BS.length rest < 4 || BS.length value < size = known
      | otherwise = go (if tag == 1 && size == threeTimes && ticks /= 0 then Just seconds else known) after
      where
        tag = field 0 2 rest
        size = fromIntegral (field 2 2 rest)
        (value, after) = BS.splitAt size (BS.drop 4 rest)
        ticks = field 0 8 value
        seconds = fromInteger (toInteger ticks `div` ticksPerSecond - secondsTo1970)
    threeTimes = 24
    ticksPerSecond = 10000000
    secondsTo1970 = 11644473600

-- | The path Info-ZIP's Unicode field gives, when the CRC-32 it carries is
-- of the path the header named, as a field written for an older name is
-- left unread.  The path ends at its first NUL.
unicodePath :: ByteString -> Local -> Local
unicodePath body local
  | BS.length body < unicodeHeaderBytes = local
  | fromIntegral (field 1 4 body) == crc32 (localPath local) = local {localPath = cString (BS.drop unicodeHeaderBytes body)}
  | otherwise = local
  where
    unicodeHeaderBytes = 5

-- | The mode a header's external file attributes give, by the system that
-- wrote them: Unix keeps the mode in the high half, MS-DOS has a directory
-- bit and a read-only bit, and any other system's gives none.  Read as
-- @unzip@ reads them, the other systems that keep a Unix mode in the high
-- half give it, and a link's mode only from a system that makes links: from
-- any other it is the mode of a regular file.
modeFromAttributes :: Reading -> Word8 -> Word64 -> Word16
modeFromAttributes reading system attrs
  | system == systemUnix = unixMode
  | system == systemMsdos = dosMode
  | reading == ReadLikeUnzip && system `elem` unzipUnixSystems = unixMode
  | otherwise = 0
  where
    high = fromIntegral (attrs `shiftR` 16)
    unixMode
      | reading == ReadLikeUnzip && high .&. typeMask == typeSymlink && system `notElem` unzipLinkSystems = high .&. complement typeMask .|. typeRegular
      | otherwise = high
    dosMode =
      let base = if attrs .&. dosDirectory /= 0 then typeDirectory .|. defaultDirectoryMode else typeRegular .|. defaultMode
       in if attrs .&. dosReadOnly /= 0 then base .&. readOnlyMask else base

-- | The attributes libarchive's @xl@ field holds: a bitmap of the fields
-- present, 7 bits to a byte with the high bit saying another byte
-- follows, then the version made by, the internal attributes, the
-- external attributes and a comment, as the bitmap's bits say.  A field
-- cut short ends the record, the fields before it kept.
attributes :: ByteString -> Local -> Local
attributes body local = case BS.uncons body of
  Nothing -> local
  Just (bitmap, afterBitmap) -> go bitmap (skipContinuation bitmap afterBitmap) local fields
  where
    skipContinuation byte rest
      | byte .&. 0x80 /= 0, Just (next, deeper) <- BS.uncons rest = skipContinuation next deeper
      | otherwise = rest
    -- Each field's bit, its width and its effect.
    fields :: [(Word8, Int, ByteString -> Local -> Local)]
    fields =
      [ (1, 2, \bytes current -> current {localSystem = fromIntegral (field 1 1 bytes)}),
        (2, 2, \_ current -> current),
        (4, 4, \bytes current -> current {localMode = modeFromAttributes ReadLikeLibarchive (localSystem current) (field 0 4 bytes)})
      ]
    go bitmap rest current remaining = case remaining of
      [] -> current
      (bit, width, apply) : more
        | bitmap .&. bit == 0 -> go bitmap rest current more
        | BS.length rest < width -> current
        | otherwise -> go bitmap (BS.drop width rest) (apply (BS.take width rest) current) more

-- | What an entry is, with its path and mode settled as libarchive
-- settles them.
data Kind = KindFile | KindDirectory | KindSymlink | KindSpecial !Word16

-- | The entry's kind, mode and path once the header's and its fields'
-- values are read: a pipe's type, which Info-ZIP writes for an entry it
-- reads from a pipe, is a regular file; a mode no field gave is
-- 'defaultMode'; a MS-DOS writer's backslashes are slashes when the name
-- has no slash; and a name ending in a slash is a directory.  Read as
-- @unzip@ reads, a name ending in a slash is the only directory, a link is
-- one whose mode says so and whose contents are not empty, and every
-- other entry is a regular file whatever its mode's type.
settle :: Reading -> Local -> (Kind, Word16, ByteString)
settle reading local = (kind, mode, path)
  where
    given
      | localMode local .&. typeMask == typeFifo = (localMode local .&. complement typeMask) .|. typeRegular
      | otherwise = localMode local
    withDefault = if given == 0 then defaultMode else given
    path0 = localPath local
    path
      | localSystem local == systemMsdos && not (BS.elem slash path0) && BS.elem backslash path0 = BS.map (\byte -> if byte == backslash then slash else byte) path0
      | otherwise = path0
    endsWithSlash = BS.isSuffixOf (BS.singleton slash) path
    (fileType, mode)
      | withDefault .&. typeMask == typeDirectory = (typeDirectory, withDefault)
      | endsWithSlash = (typeDirectory, withDefault .&. complement typeMask .|. typeDirectory .|. executableBits)
      | withDefault .&. typeMask == 0 = (typeRegular, withDefault .|. typeRegular)
      | otherwise = (withDefault .&. typeMask, withDefault)
    kind = case reading of
      ReadLikeLibarchive
        | fileType == typeDirectory -> KindDirectory
        | fileType == typeRegular -> KindFile
        | fileType == typeSymlink -> KindSymlink
        | otherwise -> KindSpecial fileType
      ReadLikeUnzip
        | endsWithSlash -> KindDirectory
        | withDefault .&. typeMask == typeSymlink && localUncompressed local > 0 -> KindSymlink
        | otherwise -> KindFile
    slash = 0x2f
    backslash = 0x5c

-- ---------------------------------------------------------------------------
-- Times
-- ---------------------------------------------------------------------------

-- | A time as MS-DOS packs one, the date in the high half: a year from 1980
-- on, a month, a day, an hour, a minute and half of a second.
newtype DosTime = DosTime Word32
  deriving (Eq, Show)

-- | When an entry was last modified, by what says so.
data Modified
  = -- | The entry's header.
    ByHeader !DosTime
  | -- | An extra field that counts seconds, as Unix does.
    ByUnix !Int64
  | -- | An NTFS extra field.
    ByNtfs !Int64

-- | The time an entry has once it is given another: the one given, unless
-- the one it has is by something better.  A header's time gives way to an
-- extra field's, and any other's to an NTFS field's, whichever of the
-- central directory and the local header has each.
refinedBy :: Modified -> Modified -> Modified
refinedBy held given = case (held, given) of
  (_, ByNtfs _) -> given
  (ByNtfs _, _) -> held
  (ByUnix _, ByHeader _) -> held
  _ -> given

-- | The moment an entry was last modified, in seconds since the epoch.
modifiedAt :: (Applicative m) => Decoders m -> Modified -> m Int64
modifiedAt decoders modified = case modified of
  ByHeader time -> decodeDosTime decoders time
  ByUnix seconds -> pure seconds
  ByNtfs seconds -> pure seconds

-- | The moment a MS-DOS time names in this machine's time zone, in seconds
-- since the epoch, as libarchive reads one: a month or a day that the
-- calendar does not have counts on from the ones it has, and a moment the C
-- library cannot give is the last that 32 bits hold.
dosMoment :: DosTime -> IO Int64
dosMoment (DosTime packed) =
  orLast <$> c_local_moment (bits 25 7 + 1980) (bits 21 4) (bits 16 5) (bits 11 5) (bits 5 6) (2 * bits 0 5)
  where
    bits :: Int -> Int -> CInt
    bits offset width = fromIntegral ((packed `shiftR` offset) .&. (1 `shiftL` width - 1))
    orLast moment
      | moment < 0 = fromIntegral (maxBound :: Int32)
      | otherwise = moment

-- | C's @mktime@ of a year, a month, a day, an hour, a minute and a second,
-- or -1 (cbits\/nn_localtime.c).  It reads no more than the local time zone
-- file.
foreign import ccall unsafe "nn_localtime.h nn_local_moment"
  c_local_moment :: CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO Int64

-- ---------------------------------------------------------------------------
-- Reading entries
-- ---------------------------------------------------------------------------

-- | At least the given count of bytes at the front of what is held and
-- what follows it, or all there is when the archive ends first.
fill :: (Monad m) => m ByteString -> Int -> ByteString -> m ByteString
fill pull wanted held
  | BS.length held >= wanted = pure held
  | otherwise =
      pull >>= \chunk ->
        if BS.null chunk then pure held else fill pull wanted (held <> chunk)

truncatedHeader :: Maybe ByteString -> ZipFailure
truncatedHeader name = ZipHeaderFailure name "Truncated ZIP file header"

-- | The next entry of the streaming reader, found by reading forward to
-- the next signature that starts one or ends the archive: the central
-- directory and the records after it end it, and anything else, a data
-- descriptor's signature among it, is passed over.
nextHeader :: (Monad m) => Env m -> ByteString -> m (ZipStep m)
nextHeader env = searchHeader env Nothing

-- | The next entry, as 'nextHeader' finds it, after a skip that left a
-- failure, if it did, which libarchive has set but not reported: its
-- search sets no message of its own when the archive ends before a
-- signature, so the one pending is the failure then.
searchHeader :: (Monad m) => Env m -> Maybe Text -> ByteString -> m (ZipStep m)
searchHeader env pending held = do
  window <- fill (envPull env) signatureBytes held
  if BS.length window < signatureBytes
    then pure (ZipFail (maybe (truncatedHeader Nothing) (ZipHeaderFailure Nothing) pending))
    else case findSignature window of
      Just (offset, LocalHeader) -> localHeader env (BS.drop offset window)
      Just (_, EndOfEntries) -> pure ZipDone
      Nothing -> searchHeader env pending (BS.drop (BS.length window - (signatureBytes - 1)) window)

-- | What a signature found in a stream is.
data Found = LocalHeader | EndOfEntries

-- | The first signature in the bytes that is a local file header's or
-- one that ends the entries, with its offset.
findSignature :: ByteString -> Maybe (Int, Found)
findSignature bytes = go 0
  where
    go from = do
      relative <- BS.elemIndex 0x50 (BS.drop from bytes)
      let offset = from + relative
          candidate = BS.take signatureBytes (BS.drop offset bytes)
      if BS.length candidate < signatureBytes
        then Nothing
        else case BS.stripPrefix signaturePrefix candidate of
          Just kind
            | kind == localSignature -> Just (offset, LocalHeader)
            | kind `elem` [centralSignature, endSignature, zip64EndSignature] -> Just (offset, EndOfEntries)
          _ -> go (offset + 1)

-- | An entry whose local file header is read: the entry, with the header's
-- fields laid over the central directory's where a reader has one, what
-- libarchive warns of the two, the bytes the header took, and the bytes
-- read after it.
data Opened = Opened
  { openedLocal :: !Local,
    openedWarning :: !(Maybe Text),
    openedBytes :: !Int,
    openedRest :: !ByteString
  }

-- | An entry of the streaming reader, from its local file header at the
-- front of the bytes held.
localHeader :: (Monad m) => Env m -> ByteString -> m (ZipStep m)
localHeader env start =
  openEntry (envReading env) (envPull env) Nothing start >>= \case
    Left failure -> pure (ZipFail failure)
    Right opened -> entryOf env opened

-- | An entry from its local file header at the front of the bytes held,
-- read from a source of the archive's bytes.  The central directory's
-- header for it, when a reader has one, gives its mode and the checksum and
-- sizes that the reading takes from it ('holdToCentral').
openEntry :: (Monad m) => Reading -> m ByteString -> Maybe Local -> ByteString -> m (Either ZipFailure Opened)
openEntry reading pull central start = fill pull localHeaderBytes start >>= fixedFields
  where
    base = fromMaybe blankLocal central
    fixedFields fixed
      | BS.length fixed < localHeaderBytes = pure (Left (truncatedHeader Nothing))
      | not (startsWithSignature localSignature fixed) = pure (Left (ZipHeaderFailure Nothing damaged))
      | otherwise = fill pull (localHeaderBytes + nameBytes + extraBytes) fixed >>= \held -> pure (opened held <$> headerEntry reading base held)
      where
        (_, nameBytes, extraBytes) = parseLocal reading base fixed
    opened held (local, headerBytes) = Opened merged warning headerBytes (BS.drop headerBytes held)
      where
        (merged, warning) = maybe (local, Nothing) (\directory -> holdToCentral reading directory local) central

-- | libarchive's refusal of a header that is not where the archive says.
damaged :: Text
damaged = "Damaged Zip archive"

-- | The entry a header describes, with the bytes its name and extra field
-- end at, once those are all there.
headerEntry :: Reading -> Local -> ByteString -> Either ZipFailure (Local, Int)
headerEntry reading base held
  | BS.length held < localHeaderBytes + nameBytes = Left (truncatedHeader Nothing)
  | BS.length held < total = Left (truncatedHeader (Just name))
  | otherwise = either (Left . ZipHeaderFailure (Just name)) (\known -> Right (known, total)) (applyExtras reading extra local {localPath = name})
  where
    (local, nameBytes, extraBytes) = parseLocal reading base held
    total = localHeaderBytes + nameBytes + extraBytes
    name = cString (BS.take nameBytes (BS.drop localHeaderBytes held))
    extra = BS.take extraBytes (BS.drop (localHeaderBytes + nameBytes) held)

-- | An entry once its header is read.
entryOf :: (Monad m) => Env m -> Opened -> m (ZipStep m)
entryOf env opened = do
  modified <- modifiedAt (envDecoders env) (localModified local)
  let entry = TarEntry {tarPath = path, tarExecutable = mode .&. ownerExecute /= 0, tarModified = modified, tarWarning = warning}
  case kind of
    KindFile -> pure (ZipFile entry (bodyOf env local rest))
    KindDirectory -> pure (ZipOther entry TarDirectory skipped)
    KindSpecial fileType -> pure (ZipOther entry (TarSpecial (fromIntegral fileType)) skipped)
    KindSymlink ->
      linkTarget env local path rest >>= \case
        Left failure -> pure (ZipFail failure)
        Right (target, after) -> pure (ZipOther entry (TarSymlink target) (afterLink after))
  where
    local = openedLocal opened
    warning = openedWarning opened
    rest = openedRest opened
    (kind, mode, settled) = settle (envReading env) local
    -- The path is copied, so no entry holds the chunk its header came in.
    path = BS.copy settled
    skipped = envSkip env local rest
    -- libarchive takes a link's compressed size as nothing once it has
    -- read the target, so a stored link is passed over as an entry of no
    -- counted bytes, and a deflated one ends where its stream ended.
    afterLink after
      | localMethod local == methodStored = envSkip env local {localCompressed = 0} after
      | otherwise = envNext env after

-- | Read past an entry of the streaming reader that is not a regular
-- file, as libarchive's streaming reader skips one, and give what comes
-- after.  Its compressed bytes are dropped when the header counts them,
-- and an archive that ends first is a truncated input.  Otherwise an
-- encrypted entry is not passed over, since its decryption cannot start
-- without a passphrase: libarchive reads on from its header, and refuses
-- the next entry, if there is one, for the entry ('refusingNext').  A
-- deflated entry is inflated to the end of its stream, and any other's
-- bytes are passed up to the first data descriptor signature that a whole
-- descriptor can follow, and the descriptor, with sizes of eight bytes
-- after a Zip64 field.  Nothing passed is checked.
skipEntry :: (Monad m) => Env m -> Local -> ByteString -> m (ZipStep m)
skipEntry env local rest
  | knownLength local = skipCount (envPull env) 0 (localCompressed local) rest >>= either (pure . ZipFail . ZipHeaderFailure Nothing) (nextHeader env)
  | hasFlag flagEncrypted local = encryptedSkip
  | localMethod local == methodDeflated = inflateThrough env rest >>= either (pure . ZipFail) (nextHeader env)
  | otherwise = passDescriptor env (signedLayout (localWide local)) rest
  where
    -- The cipher of WinZip's AES and the strong one read headers of their
    -- own before they ask for a passphrase, which are not read here: an
    -- entry either encrypts is refused as reading its contents refuses
    -- it.  The traditional cipher's header is its first twelve bytes.
    encryptedSkip
      | hasFlag flagStrongEncryption local || localMethod local == methodAes = refusingNext env (encryptionRefusal local) rest
      | otherwise =
          fill (envPull env) traditionalHeaderBytes rest >>= \held ->
            if BS.length held < traditionalHeaderBytes
              then pure (ZipFail (ZipHeaderFailure Nothing truncatedData))
              else refusingNext env (encryptionRefusal local) held

-- | The bytes of the header the traditional PKWARE cipher puts before an
-- entry's data.
traditionalHeaderBytes :: Int
traditionalHeaderBytes = 12

-- | What reading on from where an entry was not passed over gives: the
-- next entry is refused with the reason it was not, as libarchive's
-- failure to skip outranks that entry's success, and so is an archive
-- that ends before another signature; the end of the entries, or a
-- failure to read the next entry, is as it is.
refusingNext :: (Monad m) => Env m -> Text -> ByteString -> m (ZipStep m)
refusingNext env reason held =
  searchHeader env (Just reason) held >>= \case
    ZipFile entry _ -> pure (refused entry)
    ZipOther entry _ _ -> pure (refused entry)
    step -> pure step
  where
    refused entry = ZipFail (ZipHeaderFailure (Just (tarPath entry)) reason)

-- | Drop a count of bytes from what is held and what follows, and give
-- the bytes left in the last chunk read, or libarchive's refusal when the
-- archive ends first, which says how many bytes it was asked to drop and
-- how many there were, counting the bytes given as passed before.
skipCount :: (Monad m) => m ByteString -> Word64 -> Word64 -> ByteString -> m (Either Text ByteString)
skipCount pull passed count = go 0
  where
    go dropped held
      | count - dropped <= byteCount held = pure (Right (BS.drop (fromIntegral (count - dropped)) held))
      | otherwise =
          pull >>= \chunk ->
            if BS.null chunk
              then pure (Left (truncatedInputFile (passed + count) (passed + dropped + byteCount held)))
              else go (dropped + byteCount held) chunk
    truncatedInputFile needed available =
      "Truncated input file (needed " <> T.pack (show needed) <> " bytes, only " <> T.pack (show available) <> " available)"

-- | Inflate a deflate stream to its end, dropping its output, and give
-- the bytes after it, or the header failure that a damaged stream, or one
-- the archive ends inside, is to libarchive's skip.
inflateThrough :: (Monad m) => Env m -> ByteString -> m (Either ZipFailure ByteString)
inflateThrough env start = decodeDeflate (envDecoders env) >>= \stream -> go (inflating stream) start
  where
    go decoding held = case decoding of
      DecodingInput supply -> do
        source <- if BS.null held then envPull env else pure held
        if BS.null source
          then pure (Left (ZipHeaderFailure Nothing (inflateReason zlibBufferError)))
          else supply source >>= \next -> go next BS.empty
      DecodingOutput _ next -> next >>= \following -> go following held
      DecodingEnd leftover -> pure (Right (leftover <> held))
      DecodingFailed reason -> pure (Left (ZipHeaderFailure Nothing reason))

-- | Pass the bytes up to the first data descriptor signature and a
-- descriptor of the layout given from it, and give the step after them.
-- libarchive looks for the signature with the 16 bytes of a descriptor of
-- four-byte sizes in hand, so an archive that does not hold that many from
-- its first signature on, or holds no signature, is refused as cut short.
-- It does not check that its drop of a descriptor of eight-byte sizes
-- succeeds: the archive ending inside one leaves the truncated input as
-- the failure pending when the search for the next entry finds the
-- archive's end ('searchHeader').  libarchive counts the bytes it was to
-- drop from the start of its read-ahead window, which follows its
-- buffering; they are counted here from the entry's data, where its
-- window starts when it holds the entry's bytes through the 16 bytes
-- from the signature that it looks for the signature with.
passDescriptor :: (Monad m) => Env m -> Layout -> ByteString -> m (ZipStep m)
passDescriptor env layout = go 0
  where
    -- The bytes passed before what is held, counted as each chunk goes by so
    -- that no turn holds the chunk it passed.
    go !passed held = case BS.breakSubstring descriptorMarker held of
      (before, found)
        | BS.null found ->
            envPull env >>= \chunk ->
              if BS.null chunk
                then pure (ZipFail (ZipHeaderFailure Nothing truncatedData))
                else
                  let kept = min (BS.length held) (signatureBytes - 1)
                   in go (passed + byteCount held - fromIntegral kept) (BS.drop (BS.length held - kept) held <> chunk)
        | otherwise -> do
            let at = BS.length before
                whole = at + layoutBytes (signedLayout False)
            window <- fill (envPull env) whole held
            if BS.length window < whole
              then pure (ZipFail (ZipHeaderFailure Nothing truncatedData))
              else
                skipCount (envPull env) passed (fromIntegral (at + layoutBytes layout)) window
                  >>= either (\pending -> searchHeader env (Just pending) BS.empty) (nextHeader env)

-- | libarchive's refusal of an entry's data the archive ends inside.
truncatedData :: Text
truncatedData = "Truncated ZIP file data"

-- | A link's target and what comes after it: the entry's bytes, inflated
-- when deflated, as long as the header gives their count and it is small.
-- The target ends at its first NUL, and is copied, so that no entry holds
-- the chunk or the inflater's buffer it was read from.
linkTarget :: (Monad m) => Env m -> Local -> ByteString -> ByteString -> m (Either ZipFailure (ByteString, ByteString))
linkTarget env local path rest
  | size > maxLinkBytes = pure (Left (ZipHeaderFailure (Just path) "Zip file with oversized link entry"))
  | otherwise = do
      held <- fill (envPull env) (fromIntegral size) rest
      let (stored, after) = BS.splitAt (fromIntegral size) held
      if byteCount stored < size
        then pure (Left (ZipHeaderFailure (Just path) "Truncated Zip file"))
        else case localMethod local of
          method
            | method == methodStored -> pure (Right (BS.copy (cString stored), after))
            | method == methodDeflated ->
                inflateWhole env stored >>= \case
                  Just target -> pure (Right (BS.copy (cString target), after))
                  Nothing -> pure (Left (unsupported method))
            | otherwise -> pure (Left (unsupported method))
  where
    size = localCompressed local
    unsupported method =
      ZipHeaderFailure (Just path) ("Unsupported ZIP compression method during decompression of link entry (" <> methodDescription method <> ")")

-- | All of a small deflate stream's output, or none when it is damaged,
-- cut short or gives more than a link's target may take.
inflateWhole :: (Monad m) => Env m -> ByteString -> m (Maybe ByteString)
inflateWhole env input = decodeDeflate (envDecoders env) >>= \stream -> go stream input BS.empty
  where
    go stream pending collected = case stream of
      Zlib.DecompressInputRequired supply
        | BS.null pending -> pure Nothing
        | otherwise -> supply pending >>= \next -> go next BS.empty collected
      Zlib.DecompressOutputAvailable output next
        | byteCount collected + byteCount output > maxLinkBytes -> pure Nothing
        | otherwise -> next >>= \following -> go following pending (collected <> output)
      Zlib.DecompressStreamEnd _ -> pure (Just collected)
      Zlib.DecompressStreamError _ -> pure Nothing

-- ---------------------------------------------------------------------------
-- Decoding
-- ---------------------------------------------------------------------------

-- | An entry's stream as the reader decodes it: the decoder wants more of
-- the entry's bytes, gives output, has ended, with the bytes it was given
-- and did not take, or has failed, in libarchive's words.
data Decoding m
  = DecodingInput (ByteString -> m (Decoding m))
  | DecodingOutput !ByteString (m (Decoding m))
  | DecodingEnd !ByteString
  | DecodingFailed !Text

-- | How the entries a method compresses are decoded: what starts an
-- entry's stream, libarchive's words for a stream the entry's bytes end
-- inside, and its words for one that ends before the compressed size the
-- header gives, where it refuses that before any other check.
data Codec m = Codec
  { codecStart :: Local -> m (Decoding m),
    codecTruncated :: !Text,
    codecEarly :: !(Maybe Text)
  }

-- | The codec of a method the reading reads.  Both read deflate and bzip2,
-- which nixpkgs' @unzip@ is built with; xz and zstd are libarchive's.
-- Each codec's words are libarchive's: when the entry's bytes run out, zlib
-- has no more input to inflate, libbz2 and libzstd are given none, and
-- liblzma, given none twice, can make no progress.
codecOf :: (Monad m) => Reading -> Decoders m -> Word16 -> Maybe (Codec m)
codecOf reading decoders method
  | method == methodDeflated = Just (Codec (const (inflating <$> decodeDeflate decoders)) (inflateReason zlibBufferError) Nothing)
  | method == methodBzip2 = Just (Codec (const (either bzip2Unstarted bunzipping <$> decodeBzip2 decoders)) "Truncated bzip2 file body" Nothing)
  | reading == ReadLikeUnzip = Nothing
  | method == methodXz = Just (Codec (const (unxzing <$> decodeXz decoders)) (xzReason lzmaBufferError) (Just "xz premature end of stream"))
  | method == methodZstd = Just (Codec (\local -> either zstdUnstarted (unzstding (counted local)) <$> decodeZstd decoders) "Truncated zstd file body" Nothing)
  | otherwise = Nothing
  where
    bzip2Unstarted status = DecodingFailed ("bzip2 initialization failed (" <> T.pack (show status) <> ")")
    zstdUnstarted reason = DecodingFailed ("Error initializing zstd decompressor: " <> reason)
    counted local
      | sizesInHeader local = Just (localCompressed local)
      | otherwise = Nothing

-- | Output before what comes after it, when there is output.
giving :: (Monad m) => ByteString -> m (Decoding m) -> m (Decoding m)
giving output after
  | BS.null output = after
  | otherwise = pure (DecodingOutput output after)

-- | A raw deflate stream as zlib inflates it, failing with zlib's code.
inflating :: (Monad m) => Zlib.DecompressStream m -> Decoding m
inflating = \case
  Zlib.DecompressInputRequired supply -> DecodingInput (fmap inflating . supply)
  Zlib.DecompressOutputAvailable output next -> DecodingOutput output (inflating <$> next)
  Zlib.DecompressStreamEnd leftover -> DecodingEnd leftover
  Zlib.DecompressStreamError failure -> DecodingFailed (inflateReason (zlibCode failure))

-- | libarchive's words for a failure of zlib's @inflate@: its code.
inflateReason :: Int -> Text
inflateReason code = "ZIP decompression failed (" <> T.pack (show code) <> ")"

-- | A bzip2 stream through its decoder's calls, each over what the reader
-- gives it.  libarchive names no status of a failure.  The decoder is
-- released once its stream ends or fails.
bunzipping :: (Monad m) => Decoder m Int -> Decoding m
bunzipping decoder = DecodingInput call
  where
    call window = do
      Call output used status <- decoderCall decoder window
      let rest = BS.drop used window
      giving output $ case status of
        Going
          | BS.null rest -> pure (DecodingInput call)
          | otherwise -> call rest
        Ended -> DecodingEnd rest <$ decoderRelease decoder
        Failed _ -> DecodingFailed "bzip2 decompression failed" <$ decoderRelease decoder

-- | An xz stream as liblzma decodes it.  libarchive names a failure by
-- liblzma's code, as a data error when it is one; a decoder that cannot be
-- started fails at once, which it words as its start's failure.
unxzing :: (Monad m) => Lzma.DecompressStream m -> Decoding m
unxzing = \case
  Lzma.DecompressStreamError failure -> DecodingFailed ("xz initialization failed (" <> T.pack (show (lzmaCode failure)) <> ")")
  started -> decoded started
  where
    decoded = \case
      Lzma.DecompressInputRequired supply -> DecodingInput (fmap decoded . supply)
      Lzma.DecompressOutputAvailable output next -> DecodingOutput output (decoded <$> next)
      Lzma.DecompressStreamEnd leftover -> DecodingEnd leftover
      Lzma.DecompressStreamError failure -> DecodingFailed (xzReason (lzmaCode failure))

-- | libarchive's words for a failure of liblzma's decoder: its code.  A
-- stream that needs more memory than 'xzDecoderMemoryBytes' fails in no
-- words of libarchive's, which sets no bound, so it is refused in the words
-- an xz download that needs too much memory is.
xzReason :: Int -> Text
xzReason code
  | code == lzmaDataError = "xz data error (" <> T.pack (show code) <> ")"
  | code == lzmaMemlimitError = Stream.xzReason (Xz.XzMemoryOverBound xzDecoderMemoryBytes)
  | otherwise = "xz unknown error (" <> T.pack (show code) <> ")"

-- | The most memory an xz entry's decoder may take: what an xz download's
-- decoder may.
xzDecoderMemoryBytes :: Word64
xzDecoderMemoryBytes = Xz.defaultXzDecoderMemoryBytes

-- | liblzma's codes for a stream that needs more memory than its decoder
-- may take, one that is damaged and one that can make no progress.
lzmaMemlimitError, lzmaDataError, lzmaBufferError :: Int
lzmaMemlimitError = 6
lzmaDataError = 9
lzmaBufferError = 10

-- | liblzma's code for a status the binding names.
lzmaCode :: Lzma.LzmaRet -> Int
lzmaCode failure = case failure of
  Lzma.LzmaRetOK -> 0
  Lzma.LzmaRetStreamEnd -> 1
  Lzma.LzmaRetUnsupportedCheck -> 3
  Lzma.LzmaRetGetCheck -> 4
  Lzma.LzmaRetMemError -> 5
  Lzma.LzmaRetMemlimitError -> lzmaMemlimitError
  Lzma.LzmaRetFormatError -> 7
  Lzma.LzmaRetOptionsError -> 8
  Lzma.LzmaRetDataError -> lzmaDataError
  Lzma.LzmaRetBufError -> lzmaBufferError
  Lzma.LzmaRetProgError -> 11

-- | zstd frames through their decoder's calls, each over what the reader
-- gives it, ended where libarchive's zip reader ends an entry zstd
-- compresses, given the compressed bytes the header counts, if it counts
-- them.  An entry whose sizes follow its data ends at the end of a frame.
-- libarchive ends one whose header counts its bytes at the end of a frame
-- in a call that took all of its read-ahead window, which it cuts to the
-- entry's bytes, and did not fill its output buffer, and otherwise goes
-- on to the next frame; so an entry whose last call fills the buffer
-- wants bytes past its own, which it refuses as a body cut short.  Its
-- window and its calls follow its buffering, so the rule is read here as
-- if each call had all of the entry's bytes left, as it does whenever its
-- window holds the rest of the entry: a call then ends with the buffer
-- full or at the end of a frame, so the entry ends at the end of the
-- frame that takes its last counted byte, unless that frame's output,
-- which its calls give out a full buffer at a time, is one or more whole
-- buffers.  That is fixed by the archive's bytes, whoever reads it and
-- however it arrives.  Where libarchive's window ends inside the entry
-- its answer can be the other.  Reading a file 64 KiB at a time, it reads
-- an entry whose last frame gives whole buffers of output when a read
-- ends inside that frame and splits the output over more calls, as for
-- one stored 128 KiB block; and it ends an entry early where one of its
-- frames, a skippable one say, ends with a read.  libarchive names a
-- failure by libzstd's name for it.
unzstding :: (Monad m) => Maybe Word64 -> Decoder m Text -> Decoding m
unzstding counted decoder = DecodingInput (call 0 0)
  where
    -- The compressed bytes taken, and the output of the frame so far.  Both
    -- are counted as each call returns, so that a frame of many calls holds
    -- no call's output.
    call !taken !framed window = do
      Call output used status <- decoderCall decoder window
      let rest = BS.drop used window
          !took = taken + fromIntegral used
          !made = framed + byteCount output
          onward framedNext
            | BS.null rest = pure (DecodingInput (call took framedNext))
            | otherwise = call took framedNext rest
      giving output $ case status of
        Failed reason -> DecodingFailed ("Error during zstd decompression: " <> reason) <$ decoderRelease decoder
        Ended
          | ends took made -> DecodingEnd rest <$ decoderRelease decoder
          | otherwise -> onward 0
        Going -> onward made
    ends took made = case counted of
      Nothing -> True
      Just count -> took == count && not (fillsBuffers made)
    fillsBuffers made = made > 0 && made `mod` fromIntegral zstdOutputBytes == 0

-- ---------------------------------------------------------------------------
-- Contents
-- ---------------------------------------------------------------------------

-- | What has been read of one entry's contents.
data Tally = Tally
  { -- | The compressed bytes the decoder has taken, or the stored ones passed.
    tallyCompressed :: !Word64,
    tallyUncompressed :: !Word64,
    tallyCrc :: !Crc
  }

startTally :: Tally
startTally = Tally 0 0 startCrc

-- | Count bytes of contents the entry has produced.
produced :: ByteString -> Tally -> Tally
produced bytes tally =
  tally {tallyUncompressed = tallyUncompressed tally + byteCount bytes, tallyCrc = updateCrc (tallyCrc tally) bytes}

-- | Whether a reading holds an entry's contents to its sizes, as they
-- arrive and when they end.  libarchive holds every entry to them, from
-- its header or, when they follow the data, from its descriptor.  @unzip@
-- warns when a stored entry's uncompressed size is not its compressed size,
-- which fails nixpkgs' unpack, so a stored entry is held to its sizes.  It
-- checks a compressed entry's checksum alone, so that entry's stream may
-- end before its compressed size and decode to any size.  Its input is
-- still bounded by the compressed size: read as @unzip@ reads, an entry's
-- sizes are always its header's or the central directory's, since
-- 'holdToCentral' clears the flag that says they follow the data, and the
-- decoder is given no more bytes than that.  Its output is bounded by the
-- byte allowance of the consumer, which "Nix.Fetch.Archive" holds an
-- unpacking to as each chunk is written.
holdsSizes :: Reading -> Local -> Bool
holdsSizes reading local = case reading of
  ReadLikeLibarchive -> True
  ReadLikeUnzip -> localMethod local == methodStored

-- | Hand over a chunk of contents, unless the entry has given more than
-- the size its header declared and the reading holds the entry to it
-- ('holdsSizes').
emit :: Reading -> Local -> ByteString -> Tally -> m (ZipBody m) -> ZipBody m
emit reading local chunk tally continue
  | holdsSizes reading local && sizeIsSet local && tallyUncompressed tally > localUncompressed local =
      ZipBodyFail
        ( ZipDataFailure
            ( "ZIP uncompressed data is larger than the declared entry size (read at least "
                <> T.pack (show (tallyUncompressed tally))
                <> ", expected "
                <> T.pack (show (localUncompressed local))
                <> ")"
            )
        )
  | otherwise = ZipChunk chunk continue

-- | The code zlib gives for why a stream cannot go on.
zlibCode :: Zlib.DecompressError -> Int
zlibCode failure = case failure of
  Zlib.TruncatedInput -> zlibBufferError
  Zlib.DictionaryRequired -> zlibNeedDictionary
  Zlib.DictionaryMismatch -> zlibDataError
  Zlib.DataFormatError _ -> zlibDataError

-- | The first step of a regular file's contents, given the bytes after
-- its header.  Read as libarchive reads, an entry whose header holds its
-- sizes and a compressed size of nothing ends at its header, with no check
-- of its checksum.  Read as @unzip@ reads, no entry does: one of no
-- compressed bytes is checked against its checksum when stored, and is no
-- stream when compressed.
bodyOf :: (Monad m) => Env m -> Local -> ByteString -> m (ZipBody m)
bodyOf env local rest
  | endsAtHeader (envReading env) local = pure (ZipEnd (envNext env rest))
  | hasFlag flagStrongEncryption local || hasFlag flagEncrypted local = pure (ZipBodyFail (ZipDataFailure (encryptionRefusal local)))
  | method == methodStored && hasFlag flagLengthAtEnd local = storedUntilDescriptor env local rest
  | method == methodStored = storedBody env local rest
  | Just codec <- codecOf (envReading env) (envDecoders env) method = decodedBody env codec local rest
  | otherwise = pure (ZipBodyFail (ZipDataFailure ("Unsupported ZIP compression method (" <> methodDescription method <> ")")))
  where
    method = localMethod local

-- | libarchive's refusal of an encrypted entry's contents: it does not
-- decrypt the strong cipher, and has no passphrase for another.
encryptionRefusal :: Local -> Text
encryptionRefusal local
  | hasFlag flagStrongEncryption local = "Encrypted file is unsupported"
  | otherwise = "Passphrase required for this entry"

-- | Whether an entry ends at its header with its checksum unchecked:
-- libarchive's reading ends there an entry whose header holds its sizes
-- and gives a compressed size of nothing, and @unzip@'s reads and checks
-- every entry.
endsAtHeader :: Reading -> Local -> Bool
endsAtHeader reading local = case reading of
  ReadLikeLibarchive -> sizesInHeader local && localCompressed local == 0
  ReadLikeUnzip -> False

-- | A method as libarchive names it in a refusal: its number and name.
methodDescription :: Word16 -> Text
methodDescription method = T.pack (show method) <> ": " <> name
  where
    name = fromMaybe "??" (lookup method methodNames)
    methodNames =
      [ (0, "uncompressed"),
        (1, "shrinking"),
        (2, "reduced-1"),
        (3, "reduced-2"),
        (4, "reduced-3"),
        (5, "reduced-4"),
        (6, "imploded"),
        (7, "reserved"),
        (8, "deflation"),
        (9, "deflation-64-bit"),
        (10, "ibm-terse"),
        (11, "reserved"),
        (12, "bzip"),
        (13, "reserved"),
        (14, "lzma"),
        (15, "reserved"),
        (16, "reserved"),
        (17, "reserved"),
        (18, "ibm-terse-new"),
        (19, "ibm-lz777"),
        (93, "zstd"),
        (95, "xz"),
        (96, "jpeg"),
        (97, "wav-pack"),
        (98, "ppmd-1"),
        (99, "aes")
      ]

-- | An entry stored as it is, whose length the header gives.
storedBody :: (Monad m) => Env m -> Local -> ByteString -> m (ZipBody m)
storedBody env local start = go start (localCompressed local) startTally
  where
    go held remaining !tally
      | remaining == 0 = finishBody env local held tally
      | otherwise = do
          source <- if BS.null held then envPull env else pure held
          if BS.null source
            then pure (ZipBodyFail (ZipDataFailure truncatedData))
            else do
              let (piece, kept) = BS.splitAt (fromIntegral (min remaining (byteCount source))) source
                  counted = (produced piece tally) {tallyCompressed = tallyCompressed tally + byteCount piece}
              pure (emit (envReading env) local piece counted (go kept (remaining - byteCount piece) counted))

-- | An entry stored as it is whose sizes follow its data, so that nothing
-- in the entry says where it ends.  Its bytes are passed until the
-- data descriptor, which libarchive finds as the signature followed by
-- the CRC-32 of the bytes passed.  A signature among the bytes whose
-- checksum is not theirs is data, and the entry is cut short when the
-- archive ends before a descriptor is found.
storedUntilDescriptor :: (Monad m) => Env m -> Local -> ByteString -> m (ZipBody m)
storedUntilDescriptor env local start = go start startTally
  where
    go held !tally = do
      window <- fill (envPull env) descriptorLookahead held
      if BS.length window < descriptorLookahead
        then pure (ZipBodyFail (ZipDataFailure truncatedData))
        else
          if endsHere window tally
            then finishBody env local window tally
            else
              let (piece, kept) = BS.splitAt (passable window) window
                  counted = (produced piece tally) {tallyCompressed = tallyCompressed tally + byteCount piece}
               in pure (emit (envReading env) local piece counted (go kept counted))
    endsHere window tally =
      BS.isPrefixOf descriptorMarker window && field 4 4 window == fromIntegral (finishCrc (tallyCrc tally))
    -- The bytes before the next place the signature starts, past the
    -- first byte so that the entry advances, or all but the last few
    -- when it starts nowhere in what is held, since those may begin it.
    passable window = case BS.breakSubstring descriptorMarker (BS.drop 1 window) of
      (before, rest)
        | BS.null rest -> BS.length window - (BS.length descriptorMarker - 1)
        | otherwise -> 1 + BS.length before

-- | A compressed entry, decoded as its bytes arrive.  The decoder takes
-- no more than the header's compressed size when the header holds the
-- sizes, and gives back the bytes it did not take when its stream ends,
-- which are the entry's when the sizes follow the data.  A stream that
-- wants bytes the entry does not have, or that the archive does not have,
-- fails in the codec's words for that.  A stream that ends before the
-- compressed size ends the entry there, unless the codec refuses that
-- ('codecEarly'), and the entry is held to its sizes only where the
-- reading holds it to them ('holdsSizes').
decodedBody :: (Monad m) => Env m -> Codec m -> Local -> ByteString -> m (ZipBody m)
decodedBody env codec local start = codecStart codec local >>= \decoding -> run decoding start startTally
  where
    run decoding held !tally = case decoding of
      DecodingInput supply
        | allowed == 0 -> cutShort
        | otherwise -> do
            source <- if BS.null held then envPull env else pure held
            if BS.null source
              then cutShort
              else do
                let (piece, kept) = BS.splitAt (fromIntegral (min allowed (byteCount source))) source
                next <- supply piece
                run next kept tally {tallyCompressed = tallyCompressed tally + byteCount piece}
        where
          allowed
            | sizesInHeader local = localCompressed local - tallyCompressed tally
            | otherwise = maxBound
      DecodingOutput output next ->
        let counted = produced output tally
         in pure (emit (envReading env) local output counted (next >>= \following -> run following held counted))
      DecodingEnd leftover
        | Just refusal <- codecEarly codec,
          sizesInHeader local,
          tallyCompressed taken /= localCompressed local ->
            pure (ZipBodyFail (ZipDataFailure refusal))
        | otherwise -> finishBody env local (leftover <> held) taken
        where
          taken = tally {tallyCompressed = tallyCompressed tally - byteCount leftover}
      DecodingFailed reason -> pure (ZipBodyFail (ZipDataFailure reason))
    cutShort = pure (ZipBodyFail (ZipDataFailure (codecTruncated codec)))

-- | The end of an entry's contents: the checks the header, or the data
-- descriptor that follows the data, makes of them, in libarchive's order,
-- the checksum first and then the sizes the reading holds the entry to
-- ('holdsSizes').
finishBody :: (Monad m) => Env m -> Local -> ByteString -> Tally -> m (ZipBody m)
finishBody env local held tally
  | sizesInHeader local = pure (verify headerValues held)
  | otherwise = do
      window <- fill (envPull env) descriptorLookahead held
      pure $
        if BS.length window < descriptorLookahead
          then verify headerValues window
          else
            let (expected, consumed) = descriptorValues local tally window
             in verify expected (BS.drop consumed window)
  where
    headerValues = (localCrc local, localCompressed local, localUncompressed local)
    verify (expectedCrc, expectedCompressed, expectedUncompressed) after =
      case mismatch of
        Just reason -> ZipBodyFail (ZipDataFailure reason)
        Nothing -> ZipEnd (envNext env after)
      where
        computed = finishCrc (tallyCrc tally)
        mismatch
          | computed /= expectedCrc =
              Just ("ZIP bad CRC: 0x" <> hex computed <> " should be 0x" <> hex expectedCrc)
          | not (holdsSizes (envReading env) local) = Nothing
          | tallyCompressed tally /= expectedCompressed =
              Just (wrongSize "compressed" (tallyCompressed tally) expectedCompressed)
          | tallyUncompressed tally /= expectedUncompressed =
              Just (wrongSize "uncompressed" (tallyUncompressed tally) expectedUncompressed)
          | otherwise = Nothing
    hex value = T.pack (showHex value "")
    wrongSize what got expected =
      "ZIP " <> what <> " data is wrong size (read " <> T.pack (show got) <> ", expected " <> T.pack (show expected) <> ")"

-- | How a data descriptor is laid out: the bytes of its signature, none
-- when the writer gave none, and the bytes of each of its two sizes.
data Layout = Layout !Int !Int

-- | The layouts libarchive tries, longest first.
layouts :: [Layout]
layouts = [Layout 4 8, Layout 0 8, Layout 4 4, Layout 0 4]

-- | The bytes a layout takes: its signature, a checksum and two sizes.
layoutBytes :: Layout -> Int
layoutBytes (Layout marker size) = marker + 4 + 2 * size

-- | A descriptor that its signature leads, with sizes of eight bytes when
-- wide and of four otherwise.
signedLayout :: Bool -> Layout
signedLayout wide = Layout signatureBytes (if wide then 8 else 4)

-- | The checksum and sizes an entry whose sizes follow its data is held
-- to, and the bytes of the descriptor to pass over, given the
-- 'descriptorLookahead' bytes at the end of the data.  As libarchive does:
-- the first layout whose checksum and sizes are the ones the bytes read
-- have is the descriptor.  Failing that, a local header, a central
-- directory header or the end record right after the data means there is
-- no descriptor, and the sizes are the bytes read.  Failing that, the
-- fields are read as well as they can be from where a descriptor would be,
-- the 32-bit sizes when both are the bytes read, else the 64-bit ones when
-- either is, and nothing is passed over, so that the next entry is found
-- wherever it is.
descriptorValues :: Local -> Tally -> ByteString -> ((Word32, Word64, Word64), Int)
descriptorValues local tally window = case filter fits layouts of
  layout : _ -> ((crc, compressed, uncompressed), layoutBytes layout)
  []
    | any (`startsWithSignature` window) [localSignature, centralSignature, endSignature] -> ((localCrc local, compressed, uncompressed), 0)
    | otherwise -> ((fromIntegral (field afterMarker 4 window), fst sizes, snd sizes), 0)
  where
    crc = finishCrc (tallyCrc tally)
    compressed = tallyCompressed tally
    uncompressed = tallyUncompressed tally
    marked = BS.isPrefixOf descriptorMarker window
    fits (Layout marker size) =
      (marker == 0 || marked)
        && field marker 4 window == fromIntegral crc
        && field (marker + 4) size window == compressed
        && field (marker + 4 + size) size window == uncompressed
    afterMarker = if marked then 4 else 0
    narrow = (field (afterMarker + 4) 4 window, field (afterMarker + 8) 4 window)
    wide = (field (afterMarker + 4) 8 window, field (afterMarker + 12) 8 window)
    sizes
      | narrow == (compressed, uncompressed) = narrow
      | fst wide == compressed || snd wide == uncompressed = wide
      | otherwise = narrow

-- ---------------------------------------------------------------------------
-- Reading with seeks
-- ---------------------------------------------------------------------------

-- | Random access to an archive's bytes, as a file gives it.
data Random m = Random
  { -- | The archive's size in bytes.
    randomSize :: !Word64,
    -- | A source of the archive's bytes from an offset inside the archive
    -- on, whose chunks end with an empty one.
    randomOpen :: !(Word64 -> m (m ByteString))
  }

-- | Whose rules the seeking reader reads an archive by, where libarchive's
-- and Info-ZIP's @unzip@'s differ: how much of the archive's end it
-- searches for the end record, which systems' attributes give a mode, what
-- makes an entry a directory or a link, where an entry's checksum and
-- sizes are taken from, which compression methods are read and what a
-- compressed entry is checked by, whether libarchive's @xl@ extra field is
-- read and its refusals of short extra fields made, and whether an archive
-- whose parts overlap is refused.
data Reading = ReadLikeLibarchive | ReadLikeUnzip
  deriving (Eq, Show)

-- | A source of the archive's bytes from an offset on.  An offset at or
-- past the archive's end gives no bytes and asks nothing of the archive: a
-- field that names such an offset is a short read, whatever a seek there
-- would do on the archive's medium.
openAt :: (Monad m) => Random m -> Word64 -> m (m ByteString)
openAt random offset
  | offset >= randomSize random = pure (pure BS.empty)
  | otherwise = randomOpen random offset

-- | Up to a count of bytes from an offset, fewer where the archive ends.
readAt :: (Monad m) => Random m -> Word64 -> Int -> m ByteString
readAt random offset wanted = do
  pull <- openAt random offset
  BS.take wanted <$> fill pull wanted BS.empty

-- | Where an archive's central directory is, as its end record says.
data Directory = Directory
  { -- | The offset the record gives, which entries' offsets are relative to.
    directoryOffset :: !Int64,
    -- | Where the search for the directory's first header starts, never
    -- before 'directoryOffset'.  An ordinary record gives the directory's
    -- size, so the search starts that far back from the record, whatever
    -- precedes the archive.  A Zip64 record gives none, so it starts at the
    -- offset, which assumes nothing precedes the archive.
    directoryStart :: !Int64,
    -- | How many bytes the directory takes, as the record says.
    directorySize :: !Word64
  }

-- | The seeking reader's start over an archive, when it bids for the
-- archive as libarchive's does: the last end-of-central-directory record
-- in the archive's end must be consistent, or a Zip64 record the locator
-- before it points to.  The end searched is the last 16 KiB, or the last
-- 66000 bytes when read as @unzip@ reads.  Nothing means the archive has no
-- such record, and is for another reader.  The reading runs when the step
-- is run: the central directory is read then, and the entries follow in
-- the order of their local headers' offsets.  Given a limit of entries, the
-- reader holds of the central directory no more than the first one past
-- it, which is what a consumer that stops at the limit reads.
seekableZip :: (Monad m) => Reading -> Maybe Int -> Decoders m -> Random m -> m (Maybe (m (ZipStep m)))
seekableZip reading limit decoders random
  | randomSize random == 0 = pure Nothing
  | otherwise = do
      tailBytes <- readAt random tailOffset (fromIntegral searched)
      if BS.length tailBytes < fromIntegral searched
        then pure Nothing
        else case lastEndRecord tailBytes of
          Nothing -> pure Nothing
          Just index -> do
            let current = fromIntegral tailOffset + fromIntegral index
                record = BS.drop index tailBytes
                endSpan = endRecordSpan current record
                regular = (,[endSpan]) <$> endRecordDirectory current record
                locator = BS.take zip64LocatorBytes (BS.drop (index - zip64LocatorBytes) tailBytes)
                locatorSpan = spanOf (toInteger current - toInteger zip64LocatorBytes) (byteLength zip64LocatorBytes)
            wide <-
              if index >= zip64LocatorBytes && startsWithSignature zip64LocatorSignature locator
                then fmap (\(directory, zip64Span) -> (directory, [zip64Span, locatorSpan, endSpan])) <$> zip64Directory random locator
                else pure Nothing
            pure (fmap (uncurry (readEntries reading limit decoders random)) (wide <|> regular))
  where
    searched = min (fromIntegral (searchBytes reading)) (randomSize random)
    tailOffset = randomSize random - searched

-- | How much of an archive's end a reading searches for the end record.
searchBytes :: Reading -> Int
searchBytes reading = case reading of
  ReadLikeLibarchive -> libarchiveSearchBytes
  ReadLikeUnzip -> unzipSearchBytes

-- | The offset of the last end-of-central-directory signature in the bytes
-- that leaves room for the whole record.
lastEndRecord :: ByteString -> Maybe Int
lastEndRecord bytes = go (BS.length bytes - endRecordBytes)
  where
    go index
      | index < 0 = Nothing
      | startsWithSignature endSignature (BS.drop index bytes) = Just index
      | otherwise = go (index - 1)

-- | The bytes of an end record at an offset, and of the comment it says
-- follows it.
endRecordSpan :: Int64 -> ByteString -> Span
endRecordSpan current record = spanOf (toInteger current) (byteLength endRecordBytes + byteLength (field 20 2 record))

-- | What an end record at an offset says of the central directory, when it
-- is consistent: one volume, every entry on it, and a directory that ends
-- before the record.
endRecordDirectory :: Int64 -> ByteString -> Maybe Directory
endRecordDirectory current record
  | disk /= 0 || directoryDisk /= disk || entriesOnDisk /= entriesTotal || offset + size > current = Nothing
  | otherwise = Just (Directory offset (current - size) (fromIntegral size))
  where
    disk = field 4 2 record
    directoryDisk = field 6 2 record
    entriesOnDisk = field 8 2 record
    entriesTotal = field 10 2 record
    size = fromIntegral (field 12 4 record)
    offset = fromIntegral (field 16 4 record)

-- | What the Zip64 end record a locator points to says of the central
-- directory, when the locator and the record are consistent: one volume,
-- and a directory that is not split.  The record's own range goes with it.
zip64Directory :: (Monad m) => Random m -> ByteString -> m (Maybe (Directory, Span))
zip64Directory random locator
  | field 4 4 locator /= 0 || field 16 4 locator /= 1 || position < 0 = pure Nothing
  | otherwise = do
      fixed <- readAt random (fromIntegral position) zip64EndFieldBytes
      let size = fromIntegral (field 4 8 fixed) + 12 :: Int64
      if BS.length fixed < zip64EndFieldBytes || size < fromIntegral zip64EndFieldBytes || size > fromIntegral zip64EndMaxBytes
        then pure Nothing
        else do
          record <- readAt random (fromIntegral position) (fromIntegral size)
          pure
            ( if BS.length record < fromIntegral size || field 16 4 record /= 0 || field 20 4 record /= 0 || field 24 8 record /= field 32 8 record
                then Nothing
                else Just (Directory (fromIntegral (field 48 8 record)) (fromIntegral (field 48 8 record)) (field 40 8 record), spanOf (toInteger position) (byteLength size))
            )
  where
    position = fromIntegral (field 8 8 locator) :: Int64

-- | The entries of an archive with a central directory, once its end record
-- is found: the directory is read, and each entry after it is read from
-- its local header.  The ranges given are those of the end records: the end
-- record with its comment, and when the directory is a Zip64 one, the
-- locator before it and the Zip64 record the locator points to.  Read as
-- @unzip@ reads, the entries are held apart from the directory and the end
-- records, and the archive fails when those overlap one another.
readEntries :: (Monad m) => Reading -> Maybe Int -> Decoders m -> Random m -> Directory -> [Span] -> m (ZipStep m)
readEntries reading limit decoders random directory ends =
  centralEntries reading limit random directory >>= \case
    Left failure -> pure (ZipFail failure)
    Right (entries, directorySpan) -> case foldlM (claim reading) emptyCover (directorySpan : ends) of
      Left failure -> pure (ZipFail failure)
      Right covered -> entriesFrom reading decoders random covered entries

-- | The entries of the central directory, in the order of their local
-- headers' offsets, and the range of the archive that the directory takes:
-- from where its first header is, as many bytes as the end record says.
-- Two entries that name the same offset are one entry, the first, as
-- libarchive reads them; read as @unzip@ reads, they are a failure.
centralEntries :: (Monad m) => Reading -> Maybe Int -> Random m -> Directory -> m (Either ZipFailure ([Local], Span))
centralEntries reading limit random directory
  | directoryStart directory < 0 = pure (Left (ZipHeaderFailure Nothing damaged))
  | otherwise = do
      pull <- openAt random (fromIntegral (directoryStart directory))
      found <- findDirectory pull BS.empty (directoryStart directory)
      case found of
        Nothing -> pure (Left centralEnds)
        Just (held, position) -> runExceptT $ do
          entries <- readDirectory reading limit pull (position - directoryOffset directory) held
          pure (entries, spanOf (toInteger position) (byteLength (directorySize directory)))

-- | libarchive sets no message when it cannot read the central directory,
-- so this one is the reader's own.
centralEnds :: ZipFailure
centralEnds = truncatedHeader Nothing

-- | Read forward from an offset to the first signature of a central
-- directory header or of the end of the directory, and give the bytes
-- from there and where they are.  The search ends where fewer bytes than
-- 'directoryScanBytes' are left.
findDirectory :: (Monad m) => m ByteString -> ByteString -> Int64 -> m (Maybe (ByteString, Int64))
findDirectory pull held !position = do
  window <- fill pull directoryScanBytes held
  if BS.length window < directoryScanBytes
    then pure Nothing
    else case firstDirectorySignature window of
      Just index -> pure (Just (BS.drop index window, position + fromIntegral index))
      Nothing ->
        let passed = BS.length window - (signatureBytes - 1)
         in findDirectory pull (BS.drop passed window) (position + fromIntegral passed)

-- | Where the first signature of a central directory header or of the end
-- of the directory is in the bytes, if there is one.
firstDirectorySignature :: ByteString -> Maybe Int
firstDirectorySignature bytes = go 0
  where
    go index
      | index > BS.length bytes - signatureBytes = Nothing
      | any (`startsWithSignature` BS.drop index bytes) [centralSignature, endSignature, zip64EndSignature] = Just index
      | otherwise = go (index + 1)

-- | The headers of the central directory from its first, up to the record
-- that ends it, given how far the directory is from where its end record
-- puts it.  Each header's name is not read: the entry's own local header
-- names it.
readDirectory :: (Monad m) => Reading -> Maybe Int -> m ByteString -> Int64 -> ByteString -> ExceptT ZipFailure m [Local]
readDirectory reading limit pull correction = directoryHeaders reading limit pull correction Map.empty

-- | The headers of the central directory from the one at the front of the
-- bytes held, added to those already read by the offset of the entry they
-- describe.
directoryHeaders :: (Monad m) => Reading -> Maybe Int -> m ByteString -> Int64 -> Map.Map Int64 Local -> ByteString -> ExceptT ZipFailure m [Local]
directoryHeaders reading limit pull correction !collected held = do
  lead <- lift (fill pull signatureBytes held)
  when (BS.length lead < signatureBytes) (throwError centralEnds)
  if startsWithSignature endSignature lead || startsWithSignature zip64EndSignature lead
    then pure (Map.elems collected)
    else do
      unless (startsWithSignature centralSignature lead) (throwError (ZipHeaderFailure Nothing "Invalid central directory signature"))
      fixed <- lift (fill pull centralHeaderBytes lead)
      when (BS.length fixed < centralHeaderBytes) (throwError centralEnds)
      let nameBytes = fromIntegral (field 28 2 fixed)
          extraBytes = fromIntegral (field 30 2 fixed)
          commentBytes = fromIntegral (field 32 2 fixed)
          headerEnd = centralHeaderBytes + nameBytes + extraBytes
          entryEnd = headerEnd + commentBytes
      named <- lift (fill pull headerEnd fixed)
      when (BS.length named < headerEnd) (throwError (truncatedHeader Nothing))
      local <- either (throwError . ZipHeaderFailure Nothing) (pure . nameless) (applyExtras reading (BS.take extraBytes (BS.drop (centralHeaderBytes + nameBytes) named)) (centralLocal reading correction fixed))
      when (reading == ReadLikeUnzip && Map.member (localOffset local) collected) (throwError overlapFailure)
      past <- lift (fill pull entryEnd named)
      when (BS.length past < entryEnd) (throwError (ZipHeaderFailure Nothing (truncatedInput (fromIntegral (entryEnd - centralHeaderBytes)) (fromIntegral (BS.length past - centralHeaderBytes)))))
      directoryHeaders reading limit pull correction (retainEntry limit (localOffset local) local collected) (BS.drop entryEnd past)

-- | A central directory entry without a path.  The entry's own local
-- header names it, and the path a directory header's Unicode field would
-- give is a slice of the directory's read buffer, which the entry, held
-- until it is read, would keep alive.
nameless :: Local -> Local
nameless local = local {localPath = BS.empty}

-- | Hold an entry of the central directory by the offset of its local
-- header: an offset an earlier entry names keeps that entry.  Given a limit
-- of entries to be read, no more than one past it are held, the ones with
-- the lowest offsets, which are the ones read first, so that the entry past
-- the limit is still there to tell it was passed.
retainEntry :: Maybe Int -> Int64 -> a -> Map.Map Int64 a -> Map.Map Int64 a
retainEntry limit offset entry held = case limit of
  Just most | Map.size inserted - 1 > most -> Map.deleteMax inserted
  _ -> inserted
  where
    inserted = Map.insertWith (\_ earlier -> earlier) offset entry held

-- | What a central directory header says of an entry, given how far the
-- directory is from where its end record puts it, which is not negative.
-- The entry's mode is the one its system gives the external attributes,
-- none for a system the reading does not know.
centralLocal :: Reading -> Int64 -> ByteString -> Local
centralLocal reading correction header =
  blankLocal
    { localSystem = system,
      localFlags = fromIntegral (field 8 2 header),
      localMethod = fromIntegral (field 10 2 header),
      localCrc = fromIntegral (field 16 4 header),
      localCompressed = field 20 4 header,
      localUncompressed = field 24 4 header,
      localOffset = fromIntegral (field 42 4 header) + correction,
      localModified = ByHeader (DosTime (fromIntegral (field 12 4 header))),
      localMode = modeFromAttributes reading system (field 38 4 header)
    }
  where
    system = fromIntegral (field 5 1 header)

-- | An entry as its local header gives it, held to the central
-- directory's by a reading's rules.  The directory holds the entry's
-- sizes, so the flag that says they follow the data is dropped.  Read as
-- libarchive reads, a checksum or size the header leaves out is the
-- directory's, and one it gives that is not the directory's is a warning
-- ('mergeCentral').  Read as @unzip@ reads, the checksum and sizes are the
-- ones 'parseLocal' settled, and there is no warning, since the warnings
-- are libarchive's.
holdToCentral :: Reading -> Local -> Local -> (Local, Maybe Text)
holdToCentral reading central local = case reading of
  ReadLikeLibarchive -> mergeCentral central local
  ReadLikeUnzip -> (withoutDescriptorFlag local, Nothing)

-- | The entry without the flag that says its sizes follow its data.
withoutDescriptorFlag :: Local -> Local
withoutDescriptorFlag local = local {localFlags = localFlags local .&. complement flagLengthAtEnd}

-- | libarchive's holding of an entry to the central directory's: a
-- checksum or size the local header leaves out is the directory's, and one
-- it gives that is not the directory's is a warning, the last of those the
-- entry has.
mergeCentral :: Local -> Local -> (Local, Maybe Text)
mergeCentral central local = (merged, warning)
  where
    merged =
      (withoutDescriptorFlag local)
        { localCrc = checksum,
          localCompressed = compressed,
          localUncompressed = uncompressed
        }
    (checksum, checksumWarning)
      | localCrc local == 0 = (localCrc central, Nothing)
      | localCrc local /= localCrc central = (localCrc local, Just "Inconsistent CRC32 values")
      | otherwise = (localCrc local, Nothing)
    (compressed, compressedWarning) = size "compressed" (localCompressed central) (localCompressed local)
    (uncompressed, uncompressedWarning) = size "uncompressed" (localUncompressed central) (localUncompressed local)
    size what inDirectory inHeader
      | inHeader == 0 || inHeader == zip64Marker = (inDirectory, Nothing)
      | inHeader /= inDirectory =
          ( inHeader,
            Just
              ( "Inconsistent "
                  <> what
                  <> " size: "
                  <> T.pack (show inDirectory)
                  <> " in central directory, "
                  <> T.pack (show inHeader)
                  <> " in local header"
              )
          )
      | otherwise = (inHeader, Nothing)
    warning = uncompressedWarning <|> compressedWarning <|> checksumWarning

-- | The entries a central directory lists, in order, each read from its
-- local header, given what the archive's parts already take.  Read as
-- @unzip@ reads, each entry's header and data are added to it, and an entry
-- that overlaps a part already taken fails the archive.
entriesFrom :: (Monad m) => Reading -> Decoders m -> Random m -> Cover -> [Local] -> m (ZipStep m)
entriesFrom reading decoders random covered remaining = case remaining of
  [] -> pure ZipDone
  central : rest -> do
    pull <- openAt random (fromIntegral (localOffset central))
    openEntry reading pull (Just central) BS.empty >>= \case
      Left failure -> pure (ZipFail failure)
      Right opened -> case claimEntry reading covered central opened of
        Left failure -> pure (ZipFail failure)
        Right taken ->
          let next = entriesFrom reading decoders random taken rest
              env = Env decoders pull (const next) (\_ _ -> next) reading
           in entryOf env opened

-- | The cover with an entry's local header and compressed data added, where
-- the reading holds an archive's parts not to overlap, and the failure
-- where they do.  The header is the bytes read of it, its name and extra
-- field included, and the data is as long as the compressed size the entry
-- is read with, which @unzip@ takes from the local header, or from the
-- central directory when the header says the sizes follow the data
-- ('parseLocal'): a size of nothing claims no data, and a marker with no
-- Zip64 field to widen it claims the marker's bytes.  A data descriptor
-- after the data is not counted.  The part runs to the compressed size
-- whatever the entry's data is, where @unzip@'s part ends where its read
-- of the entry stopped, which for a deflated entry is the end of its
-- stream.
claimEntry :: Reading -> Cover -> Local -> Opened -> Either ZipFailure Cover
claimEntry reading covered central opened = claim reading covered entrySpan
  where
    entrySpan = spanOf (toInteger (localOffset central)) (byteLength (openedBytes opened) + byteLength (localCompressed (openedLocal opened)))

-- | The cover with a part of the archive added, where the reading holds the
-- parts apart: the failure where the part takes a byte that another part
-- has.  A reading that does not hold the parts apart leaves the cover as
-- it is.
claim :: Reading -> Cover -> Span -> Either ZipFailure Cover
claim reading covered part = case reading of
  ReadLikeLibarchive -> Right covered
  ReadLikeUnzip -> maybe (Left overlapFailure) Right (coverAdd part covered)

-- | The failure of an archive whose parts overlap, in @unzip@'s words.
overlapFailure :: ZipFailure
overlapFailure = ZipRefusal "invalid zip file with overlapped components (possible zip bomb)"

-- ---------------------------------------------------------------------------
-- Checksums
-- ---------------------------------------------------------------------------

-- | A CRC-32 as it is being computed: zlib's running value.
newtype Crc = Crc Word32

startCrc :: Crc
startCrc = Crc 0

-- | The checksum with bytes added, handed to zlib in pieces of at most
-- 'crcPieceBytes', since zlib's length is a 32-bit count.
updateCrc :: Crc -> ByteString -> Crc
updateCrc = updateCrcIn crcPieceBytes

-- | The most bytes handed to zlib's @crc32@ in one call: what a 32-bit
-- count holds, or what an 'Int' does where that is fewer.
crcPieceBytes :: Int
crcPieceBytes = fromInteger (min (toInteger (maxBound :: CUInt)) (toInteger (maxBound :: Int)))

-- | 'updateCrc' with the size of the pieces given.
updateCrcIn :: Int -> Crc -> ByteString -> Crc
updateCrcIn piece (Crc !running) bytes
  | BS.null bytes = Crc running
  | otherwise = updateCrcIn piece next rest
  where
    (lead, rest) = BS.splitAt piece bytes
    next = unsafeDupablePerformIO $
      -- zlib's crc32 only reads the bytes it is given and returns a number,
      -- so the call has no effect for the pure caller to see.
      unsafeUseAsCStringLen lead $ \(pointer, size) ->
        Crc . fromIntegral <$> c_crc32 (fromIntegral running) (castPtr pointer) (fromIntegral size)

finishCrc :: Crc -> Word32
finishCrc (Crc running) = running

-- | zlib's @crc32@, which takes the checksum so far and the next bytes.
foreign import ccall unsafe "crc32" c_crc32 :: CULong -> Ptr Word8 -> CUInt -> IO CULong

-- | The CRC-32 of bytes, the checksum a zip entry's header holds.
crc32 :: ByteString -> Word32
crc32 = crc32In crcPieceBytes

-- | The CRC-32 of bytes, handed to zlib in pieces of the size given, which
-- is the same checksum whatever the size.
crc32In :: Int -> ByteString -> Word32
crc32In piece = finishCrc . updateCrcIn (max 1 piece) startCrc
