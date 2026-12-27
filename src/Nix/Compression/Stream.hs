{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The compressed streams nova-nix opens, told apart by their first
-- bytes, as libarchive's filters tell them apart, and decompressed as a
-- pull source so no stream is held whole.
module Nix.Compression.Stream
  ( -- * Formats
    Compression (..),
    compressionOf,
    compressionMagicBytes,

    -- * Streaming
    withDecompressed,
    withWholeDecompressed,
    decodingFailure,

    -- * Failures
    xzReason,
    bzip2Reason,
  )
where

import qualified Codec.Compression.Zlib.Internal as Zlib
import Control.Exception (Exception, Handler (..), catches, finally, throwIO)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Compression.Decoder (Call (..), Decoder (..), Status (..), bzip2Decoder)
import qualified NovaCache.Bzip2 as Bzip2
import qualified NovaCache.Xz as Xz
import qualified NovaCache.Zstd as Zstd

-- ---------------------------------------------------------------------------
-- Formats
-- ---------------------------------------------------------------------------

-- | A compressed stream, or none.
data Compression = Gzip | Zstd | Xz | Bzip2 | Uncompressed
  deriving (Eq, Show)

-- | The stream a file's first bytes start, told by its magic.
compressionOf :: ByteString -> Compression
compressionOf bytes
  | gzipMagic `BS.isPrefixOf` bytes = Gzip
  | zstdMagic `BS.isPrefixOf` bytes || startsSkippableFrame bytes = Zstd
  | xzMagic `BS.isPrefixOf` bytes = Xz
  | startsBzip2 bytes = Bzip2
  | otherwise = Uncompressed

-- | The most bytes 'compressionOf' reads: the smallest bzip2 stream's,
-- which is longer than any other magic.
compressionMagicBytes :: Int
compressionMagicBytes = max (BS.length xzMagic) smallestBzip2Bytes

-- | A gzip member's first bytes: the magic and the deflate method, the
-- only one gzip defines.
gzipMagic :: ByteString
gzipMagic = BS.pack [0x1F, 0x8B, 0x08]

-- | A zstd frame's magic number, as a file starts with it.
zstdMagic :: ByteString
zstdMagic = BS.pack [0x28, 0xB5, 0x2F, 0xFD]

-- | Whether bytes start a zstd skippable frame, as @pzstd@'s output does:
-- a magic number whose low four bits are free, then the rest of its
-- little-endian word.
startsSkippableFrame :: ByteString -> Bool
startsSkippableFrame bytes = case BS.uncons bytes of
  Just (lead, rest) -> lead >= skippableLow && lead <= skippableHigh && skippableTail `BS.isPrefixOf` rest
  Nothing -> False
  where
    skippableLow = 0x50
    skippableHigh = 0x5F
    skippableTail = BS.pack [0x2A, 0x4D, 0x18]

-- | An xz stream's header magic.
xzMagic :: ByteString
xzMagic = BS.pack [0xFD, 0x37, 0x7A, 0x58, 0x5A, 0x00]

-- | Whether bytes start a bzip2 stream, as libarchive's bzip2 bidder takes
-- one: the smallest stream's bytes at least, the magic, the block size in
-- hundreds of kilobytes, a digit from one to nine, and then a block's magic
-- or, for a stream of no blocks, the end-of-stream magic.  Bytes that only
-- begin as a stream does, such as a tar archive whose first name starts
-- @BZh9@, are not one.
startsBzip2 :: ByteString -> Bool
startsBzip2 bytes
  | BS.length bytes < smallestBzip2Bytes = False
  | Just (size, rest) <- BS.stripPrefix bzip2Magic bytes >>= BS.uncons =
      size >= smallestBlockSize && size <= largestBlockSize && any (`BS.isPrefixOf` rest) [bzip2BlockMagic, bzip2EndMagic]
  | otherwise = False
  where
    smallestBlockSize = 0x31
    largestBlockSize = 0x39

-- | The bytes of the smallest bzip2 stream, one of no blocks: the magic and
-- block size, the end-of-stream magic and a checksum of four bytes.
smallestBzip2Bytes :: Int
smallestBzip2Bytes = 14

-- | A bzip2 stream's magic, which a block size digit follows.
bzip2Magic :: ByteString
bzip2Magic = "BZh"

-- | What follows the block size: the magic that starts a block, and the
-- magic that ends a stream.
bzip2BlockMagic, bzip2EndMagic :: ByteString
bzip2BlockMagic = BS.pack [0x31, 0x41, 0x59, 0x26, 0x53, 0x59]
bzip2EndMagic = BS.pack [0x17, 0x72, 0x45, 0x38, 0x50, 0x90]

-- ---------------------------------------------------------------------------
-- Streaming
-- ---------------------------------------------------------------------------

-- | Why a gzip stream is refused, thrown from the decompressed source as
-- the other decoders throw theirs.
newtype GzipFailure = GzipFailure String
  deriving (Show)

instance Exception GzipFailure

-- | A stream that decompresses to more than this many bytes, thrown the same
-- way.
newtype OutputOverBound = OutputOverBound Word64
  deriving (Show)

instance Exception OutputOverBound

-- | A source's bytes decompressed as the compression says, as a source
-- whose empty chunk ends it.  A corrupt stream is thrown from the pull,
-- for 'decodingFailure' to read.  No bound is put on what a decoder
-- gives, since a caller reads the stream as it arrives and never holds
-- it whole; xz's decoder keeps nova-cache's bound on its own memory.
withDecompressed :: Compression -> IO ByteString -> (IO ByteString -> IO a) -> IO a
withDecompressed compression source consume = case compression of
  Uncompressed -> consume source
  Gzip -> withGzipSource (const (pure ())) source consume
  Xz -> Xz.withXzSource Xz.XzLimits {Xz.xzMaxOutputBytes = maxBound, Xz.xzMaxDecoderMemoryBytes = Xz.defaultXzDecoderMemoryBytes} source consume
  Zstd -> Zstd.withZstdSource Zstd.ZstdLimits {Zstd.zstdMaxOutputBytes = maxBound} source consume
  Bzip2 -> Bzip2.withBzip2Source Bzip2.Bzip2Limits {Bzip2.bzip2MaxOutputBytes = maxBound} source consume

-- | 'withDecompressed' for a reader that reports what it has not read.  It
-- also fails at bytes other than zeros after a gzip or a bzip2 stream, which
-- 'withDecompressed' passes over as libarchive does, where the decoders of xz
-- and zstd refuse them in either; and once the stream has decompressed to
-- more than the count of bytes given.  What a format holds beside its data,
-- such as the name in a gzip header or a zstd skippable frame, is passed over
-- in both.  Once a read of the decompressed source has failed, it is not read
-- again.
withWholeDecompressed :: Word64 -> Compression -> IO ByteString -> (IO ByteString -> IO a) -> IO a
withWholeDecompressed most compression source consume = case compression of
  Uncompressed -> consume source
  Gzip -> withGzipSource (onlyZeros (GzipFailure trailingBytes) source) source bounded
  Xz -> withDecompressed Xz source bounded
  Zstd -> withDecompressed Zstd source bounded
  Bzip2 -> withBzip2Streams source bounded
  where
    bounded output = do
      given <- newIORef 0
      consume $ do
        chunk <- output
        total <- (+ fromIntegral (BS.length chunk)) <$> readIORef given
        writeIORef given $! total
        if total > most then throwIO (OutputOverBound most) else pure chunk

-- | Why a stream with other bytes after it is refused.
trailingBytes :: String
trailingBytes = "other bytes follow the stream"

-- | Refuse these bytes and what is left of a source, unless all are zeros,
-- which pad a stream to a whole block.
onlyZeros :: (Exception failure) => failure -> IO ByteString -> ByteString -> IO ()
onlyZeros failure source = go
  where
    go bytes
      | BS.any (/= 0) bytes = throwIO failure
      | otherwise = source >>= \chunk -> unless (BS.null chunk) (go chunk)

-- | A gzip stream decompressed as a source, every member in turn, as
-- libarchive's gzip filter reads one.  The action is given what the last
-- chunk holds after the stream, each time the end is read.
withGzipSource :: (ByteString -> IO ()) -> IO ByteString -> (IO ByteString -> IO a) -> IO a
withGzipSource afterStream source consume = do
  state <- newIORef (Zlib.decompressIO Zlib.gzipFormat Zlib.defaultDecompressParams)
  let pull =
        readIORef state >>= \case
          Zlib.DecompressInputRequired supply -> do
            chunk <- source
            supply chunk >>= writeIORef state
            pull
          Zlib.DecompressOutputAvailable output next -> do
            next >>= writeIORef state
            pure output
          Zlib.DecompressStreamEnd rest -> BS.empty <$ afterStream rest
          Zlib.DecompressStreamError err -> throwIO (GzipFailure (show err))
  consume pull

-- | Where a reading of bzip2 streams is, with the bytes in hand: before a
-- stream or the end, or inside a stream.
data Bzip2Position = BetweenStreams !ByteString | InStream !(Decoder IO Int) !ByteString

-- | The bzip2 streams of a source, one after another, decompressed as a
-- source that refuses other bytes after the last.  nova-cache's decoder
-- passes over those without a word, so this runs the decoder that says how
-- much of its input it took.  Once nova-cache's can refuse them, that one
-- serves here too.
withBzip2Streams :: IO ByteString -> (IO ByteString -> IO a) -> IO a
withBzip2Streams source consume = do
  state <- newIORef (BetweenStreams BS.empty)
  let pull =
        readIORef state >>= bzip2Step source >>= \case
          Nothing -> pure BS.empty
          Just (output, after) -> do
            writeIORef state $! after
            if BS.null output then pull else pure output
      release =
        readIORef state >>= \case
          InStream decoder _ -> decoderRelease decoder
          BetweenStreams _ -> pure ()
  consume pull `finally` release

-- | One step of a reading of bzip2 streams: the output it gives, which may
-- be none, and where the reading is after it, or 'Nothing' at the end.
bzip2Step :: IO ByteString -> Bzip2Position -> IO (Maybe (ByteString, Bzip2Position))
bzip2Step source position = case position of
  BetweenStreams held
    | startsBzip2 held -> bzip2Decoder >>= either refuseStatus (\decoder -> moved (InStream decoder held))
    | BS.length held < smallestBzip2Bytes -> source >>= \chunk -> if BS.null chunk then ended held else moved (BetweenStreams (held <> chunk))
    | otherwise -> ended held
  InStream decoder held
    | BS.null held -> source >>= \chunk -> if BS.null chunk then refuse "input ends inside a bzip2 stream" else moved (InStream decoder chunk)
    | otherwise -> do
        Call output consumed status <- decoderCall decoder held
        Just . (,) output <$> positionAfter decoder (BS.drop consumed held) status
  where
    moved after = pure (Just (BS.empty, after))
    ended held = Nothing <$ onlyZeros (Bzip2.Bzip2StreamError trailingBytes) source held
    positionAfter decoder rest status = case status of
      Going -> pure (InStream decoder rest)
      Ended -> BetweenStreams rest <$ decoderRelease decoder
      Failed code -> refuseStatus code
    refuse = throwIO . Bzip2.Bzip2StreamError
    refuseStatus code = refuse ("libbz2 status " <> show code)

-- | Run a read of a decompressed source, a corrupt stream giving the
-- reason the decoder gives for it.
decodingFailure :: IO a -> IO (Either Text a)
decodingFailure action =
  (Right <$> action)
    `catches` [ Handler (\(GzipFailure reason) -> pure (Left ("gzip stream error: " <> T.pack reason))),
                Handler (\(OutputOverBound bound) -> pure (Left ("compressed stream decompresses to more than " <> T.pack (show bound) <> " bytes"))),
                Handler (pure . Left . xzReason),
                Handler (pure . Left . zstdReason),
                Handler (pure . Left . bzip2Reason)
              ]

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | An xz decoding failure, as a message gives it.
xzReason :: Xz.XzError -> Text
xzReason failure = case failure of
  Xz.XzStreamError message -> "xz stream error: " <> T.pack message
  Xz.XzOutputOverBound bound -> "xz stream decompresses to more than " <> T.pack (show bound) <> " bytes"
  Xz.XzMemoryOverBound bound -> "xz stream needs more than " <> T.pack (show bound) <> " bytes of decoder memory"

-- | A bzip2 decoding failure, as a message gives it.
bzip2Reason :: Bzip2.Bzip2Error -> Text
bzip2Reason failure = case failure of
  Bzip2.Bzip2StreamError message -> "bzip2 stream error: " <> T.pack message
  Bzip2.Bzip2OutputOverBound bound -> "bzip2 stream decompresses to more than " <> T.pack (show bound) <> " bytes"

-- | A zstd decoding failure, as a message gives it.
zstdReason :: Zstd.ZstdError -> Text
zstdReason failure = case failure of
  Zstd.ZstdStreamError message -> "zstd stream error: " <> T.pack message
  Zstd.ZstdOutputOverBound bound -> "zstd stream decompresses to more than " <> T.pack (show bound) <> " bytes"
