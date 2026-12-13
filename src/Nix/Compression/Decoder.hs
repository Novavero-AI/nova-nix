{-# LANGUAGE LambdaCase #-}

-- | Decoders of one bzip2 or zstd stream, driven a call at a time as
-- libarchive's zip reader drives them: each call decodes the input it is
-- given into an output buffer of a fixed size, and says how much of that
-- input it took and whether the stream has ended, so that a reader of a
-- stream inside other bytes knows where the stream ends.  Each decoder
-- holds memory the C library allocates, which its release frees at once
-- and which is freed once nothing holds the decoder otherwise.
module Nix.Compression.Decoder
  ( -- * Decoders
    Decoder (..),
    Call (..),
    Status (..),

    -- * bzip2
    bzip2Decoder,

    -- * zstd
    zstdDecoder,
    zstdOutputBytes,
  )
where

import qualified Codec.Compression.Zstd.FFI as Zstd
import Control.Exception (mask_)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Types (CChar, CInt (..), CUInt (..))
import Foreign.ForeignPtr (FinalizerPtr, ForeignPtr, finalizeForeignPtr, newForeignPtr, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke)

-- ---------------------------------------------------------------------------
-- Decoders
-- ---------------------------------------------------------------------------

-- | A decoder of one stream: a call, which decodes the input it is given
-- and goes on from where the last call stopped, and the release of the
-- decoder's memory, after which a call is an error.
data Decoder m failure = Decoder
  { decoderCall :: ByteString -> m (Call failure),
    decoderRelease :: m ()
  }

-- | What one call of a decoder did: the output it gave, how many bytes
-- of its input it took, and where the stream is after it.
data Call failure = Call
  { callOutput :: !ByteString,
    callConsumed :: !Int,
    callStatus :: !(Status failure)
  }
  deriving (Eq, Show)

-- | Where a stream is after a call: going on, ended, or refused for the
-- library's reason.
data Status failure = Going | Ended | Failed !failure
  deriving (Eq, Show)

-- | A decoder over a stream a foreign pointer holds, whose calls run the
-- step given on it with an output buffer of the size given, which the
-- decoder keeps for all its calls.  A step says how many bytes of the
-- buffer it wrote, which the call copies out.  The release finalizes the
-- stream, and a call after it fails rather than reach freed memory.
heldDecoder :: String -> Int -> ForeignPtr stream -> (Ptr stream -> Ptr CChar -> ByteString -> IO (Int, Int, Status failure)) -> IO (Decoder IO failure)
heldDecoder name capacity stream step = do
  held <- newIORef (Just stream)
  buffer <- BSI.mallocByteString capacity
  let call input =
        readIORef held >>= \case
          Just live ->
            withForeignPtr live $ \streamAt -> withForeignPtr buffer $ \bufferAt -> do
              (written, consumed, status) <- step streamAt (castPtr bufferAt) input
              output <- BS.packCStringLen (castPtr bufferAt, written)
              pure (Call output consumed status)
          Nothing -> ioError (userError (name <> " decoder called after its release"))
      release =
        readIORef held >>= \case
          Just live -> writeIORef held Nothing >> finalizeForeignPtr live
          Nothing -> pure ()
  pure (Decoder call release)

-- | The most input one call is given: what a C @unsigned int@ counts, or
-- an 'Int' where that is fewer.  The rest of a longer input is left for
-- the next call, as untaken.
callInputBytes :: Int
callInputBytes = fromInteger (min (toInteger (maxBound :: CUInt)) (toInteger (maxBound :: Int)))

-- ---------------------------------------------------------------------------
-- bzip2
-- ---------------------------------------------------------------------------

-- | libbz2's stream, which the C side allocates and frees.
data BzStream

foreign import ccall unsafe "nn_bunzip.h nn_bunzip_new" c_bunzipNew :: Ptr CInt -> IO (Ptr BzStream)

foreign import ccall unsafe "nn_bunzip.h &nn_bunzip_free" c_bunzipFree :: FinalizerPtr BzStream

foreign import ccall unsafe "nn_bunzip.h nn_bunzip_call"
  c_bunzipCall :: Ptr BzStream -> Ptr CChar -> CUInt -> Ptr CChar -> CUInt -> Ptr CUInt -> Ptr CUInt -> IO CInt

-- | The most output a bzip2 call gives: the buffer libarchive's zip
-- reader decodes an entry into.
bzip2OutputBytes :: Int
bzip2OutputBytes = 256 * 1024

-- | libbz2's statuses for a stream that goes on and one that has ended.
bzOk, bzStreamEnd :: CInt
bzOk = 0
bzStreamEnd = 4

-- | A decoder of a bzip2 stream, started as libarchive's zip reader
-- starts one, or libbz2's status for why it cannot be.  A call that fails
-- gives libbz2's status.  The stream is given to its finalizer before an
-- asynchronous exception can arrive, so none leaks it.
bzip2Decoder :: IO (Either Int (Decoder IO Int))
bzip2Decoder = alloca $ \statusAt -> do
  started <- mask_ $ do
    stream <- c_bunzipNew statusAt
    if stream == nullPtr
      then Left . fromIntegral <$> peek statusAt
      else Right <$> newForeignPtr c_bunzipFree stream
  traverse (\held -> heldDecoder "bzip2" bzip2OutputBytes held bzip2Call) started

-- | One call of libbz2's decoder over as much of the input as a call
-- takes, into the output buffer given: the bytes it wrote and took, and
-- the stream's status.
bzip2Call :: Ptr BzStream -> Ptr CChar -> ByteString -> IO (Int, Int, Status Int)
bzip2Call stream outputAt input =
  unsafeUseAsCStringLen (BS.take callInputBytes input) $ \(inputAt, inputBytes) ->
    alloca $ \consumedAt -> alloca $ \producedAt -> do
      status <- c_bunzipCall stream inputAt (fromIntegral inputBytes) outputAt (fromIntegral bzip2OutputBytes) consumedAt producedAt
      produced <- peek producedAt
      consumed <- peek consumedAt
      pure (fromIntegral produced, fromIntegral consumed, bzip2Status status)
  where
    bzip2Status status
      | status == bzOk = Going
      | status == bzStreamEnd = Ended
      | otherwise = Failed (fromIntegral status)

-- ---------------------------------------------------------------------------
-- zstd
-- ---------------------------------------------------------------------------

-- | The most output a zstd call gives: libzstd's recommended output
-- buffer, which libarchive's zip reader decodes an entry into.
zstdOutputBytes :: Int
zstdOutputBytes = fromIntegral Zstd.dstreamOutSize

-- | A decoder of zstd frames, one after another, or libzstd's reason for
-- why it cannot be started.  'Ended' says a frame has ended with all of
-- its output given, and the next call starts the next frame.  A call that
-- fails gives libzstd's name for the error.  Memory the decoder cannot be
-- given is an 'IOError', as any allocation that fails is.  The stream is
-- given to its finalizer before an asynchronous exception can arrive, so
-- none leaks it.
zstdDecoder :: IO (Either Text (Decoder IO Text))
zstdDecoder = do
  held <- mask_ (Zstd.checkAlloc "ZSTD_createDStream" Zstd.createDStream >>= newForeignPtr Zstd.p_freeDStream)
  started <- withForeignPtr held Zstd.initDStream
  if Zstd.isError started
    then finalizeForeignPtr held >> pure (Left (T.pack (Zstd.getErrorName started)))
    else Right <$> heldDecoder "zstd" zstdOutputBytes held zstdCall

-- | One @ZSTD_decompressStream@ call over as much of the input as a call
-- takes, into the output buffer given: the bytes it wrote and took, and
-- the stream's status.
zstdCall :: Ptr Zstd.DStream -> Ptr CChar -> ByteString -> IO (Int, Int, Status Text)
zstdCall stream outputAt input =
  unsafeUseAsCStringLen (BS.take callInputBytes input) $ \(inputAt, inputBytes) ->
    alloca $ \inputBuffer -> alloca $ \outputBuffer -> do
      poke inputBuffer (Zstd.Buffer inputAt (fromIntegral inputBytes) 0)
      poke outputBuffer (Zstd.Buffer outputAt (fromIntegral zstdOutputBytes) 0)
      returned <- Zstd.decompressStream stream outputBuffer inputBuffer
      produced <- Zstd.bufPos <$> peek outputBuffer
      consumed <- Zstd.bufPos <$> peek inputBuffer
      pure (fromIntegral produced, fromIntegral consumed, zstdStatus returned)
  where
    zstdStatus returned
      | Zstd.isError returned = Failed (T.pack (Zstd.getErrorName returned))
      | returned == 0 = Ended
      | otherwise = Going
