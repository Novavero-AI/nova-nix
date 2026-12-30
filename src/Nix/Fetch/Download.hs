{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The evaluator's downloads: a URL's body read as a pull source, from
-- a local file or through nova-nix's HTTP client ("Nix.Http"), each
-- attempt under upstream's retry policy.  A download can also ask whether
-- a copy it holds is still current, and say where its body came from
-- ('Delivery'), which is what the download cache ("Nix.Fetch.Cache")
-- needs of one.
module Nix.Fetch.Download
  ( DownloadSource (..),
    withUrlBody,
    downloadBytes,
    withUrlBodyConditional,
    downloadBytesConditional,
    downloadFileConditional,
  )
where

import Control.Exception (IOException, bracket, catch)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import qualified Network.HTTP.Client as HTTP
import Nix.Fetch.FileUrl (FileRead (..), fileOpenDetail)
import Nix.HostPath (hostPathFromBytes)
import Nix.Http (AttemptFailure, Delivery (..), ETag, Provenance (..), TransferPolicy (..), attemptFailureMessage, deliveredBody, downloadUrlConditional, fetchWriteFailure, fileUrlFailure, ioRetryEffects, retryTransient)
import Nix.Http.Credential (Credential)
import Nix.Logger (Logger)
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, openBinaryFile, withBinaryFile)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | Where a download reads a URL's body from.
data DownloadSource
  = -- | The file a @file:@ URL names, as the transfer reads the URL
    -- ('Nix.Fetch.FileUrl.fileUrlRead').
    LocalFile !FileRead
  | -- | A URL the HTTP client requests.
    RemoteUrl !Text
  | -- | A URL the HTTP client requests, showing its server a credential.
    CredentialedUrl !Credential !Text
  deriving (Eq, Show)

-- | The bytes read from a local file at a time.
localChunkBytes :: Int
localChunkBytes = 65536

-- | Read a URL's body as a pull source whose empty chunk ends it, handing
-- the source to the consumer, and give what the consumer gives.  An
-- attempt whose transfer fails in a way a retry could outlive is made
-- again from the start, so a consumer starts from nothing each time; a
-- failure no retry changes, a local file that cannot be opened among
-- them, is the message "Nix.Http" words it in.  The URL names the source
-- in messages.
withUrlBody :: Logger -> TransferPolicy -> Text -> DownloadSource -> (IO ByteString -> IO a) -> IO (Either Text a)
withUrlBody logger policy url source consume = fmap deliveredBody <$> withUrlBodyConditional logger policy (Nothing :: Maybe (ETag, Void)) url source consume

-- | A local file's body handed to the consumer.  The open is the file
-- reader's, as curl's opens the path it has decoded: a file it cannot
-- open, for any reason, is the one failure curl has for it
-- ('fileOpenDetail').  A failure after the open is the consumer's.
localBody :: Text -> FileRead -> (IO ByteString -> IO a) -> IO (Either AttemptFailure a)
localBody url file consume =
  bracket (openLocalFile file) (traverse_ hClose) $ \case
    Nothing -> pure (Left (fileUrlFailure url (T.unpack (fileOpenDetail file))))
    Just handle ->
      (Right <$> consume (BS.hGetSome handle localChunkBytes))
        `catch` \(err :: IOException) -> pure (Left (fetchWriteFailure url err))

-- | A local file opened for reading, or nothing when the host opens no
-- file by that path.
openLocalFile :: FileRead -> IO (Maybe Handle)
openLocalFile file = case localHostPath file of
  Nothing -> pure Nothing
  Just path -> (Just <$> (OP.decodeFS path >>= (`openBinaryFile` ReadMode))) `catch` \(_ :: IOException) -> pure Nothing

-- | The path the host's file API takes for a local file: the bytes the
-- transfer opens, or nothing where they name no path on this host
-- ('hostPathFromBytes').
localHostPath :: FileRead -> Maybe OsPath
localHostPath = hostPathFromBytes . frPath

-- | 'withUrlBody' for a download that may carry the validator of a copy
-- already held: a server that keeps the copy current answers that it is
-- ('NotModified'), and nothing is read.  What a body is a 'Delivery' of
-- says where it came from.  A local file has no validator, so it is read
-- whatever the request carries, and its only URL is the one it was asked
-- by.
withUrlBodyConditional :: Logger -> TransferPolicy -> Maybe (ETag, held) -> Text -> DownloadSource -> (IO ByteString -> IO a) -> IO (Either Text (Delivery held a))
withUrlBodyConditional logger policy held url source consume =
  first attemptFailureMessage <$> retryTransient policy (ioRetryEffects logger) attempt
  where
    attempt = case source of
      LocalFile file -> fmap (Delivered (Provenance (url :| []) Nothing Nothing)) <$> localBody url file consume
      RemoteUrl remote -> requested Nothing remote
      CredentialedUrl credential remote -> requested (Just credential) remote
    requested credential remote = downloadUrlConditional (tpTimeouts policy) credential held remote (fmap Right . consume . HTTP.brRead)

-- | A URL's body, whole, as upstream reads a downloaded file.
downloadBytes :: Logger -> TransferPolicy -> Text -> DownloadSource -> IO (Either Text ByteString)
downloadBytes logger policy url source = withUrlBody logger policy url source drainBody

-- | 'downloadBytes' for a download that may carry the validator of a copy
-- held ('withUrlBodyConditional').
downloadBytesConditional :: Logger -> TransferPolicy -> Maybe (ETag, held) -> Text -> DownloadSource -> IO (Either Text (Delivery held ByteString))
downloadBytesConditional logger policy held url source = withUrlBodyConditional logger policy held url source drainBody

-- | The rest of a pull source, whole.
drainBody :: IO ByteString -> IO ByteString
drainBody = drain []
  where
    drain held pull = do
      chunk <- pull
      if BS.null chunk then pure (BS.concat (reverse held)) else drain (chunk : held) pull

-- | A URL's body, written to a file: a file a reader can seek in, as
-- upstream's tarball fetcher reads a zip.  An attempt that is made again
-- writes the file from the start.  The download may carry the validator of
-- a copy held ('withUrlBodyConditional'), and leaves the file unwritten
-- when the copy is current.
downloadFileConditional :: Logger -> TransferPolicy -> Maybe (ETag, held) -> Text -> DownloadSource -> FilePath -> IO (Either Text (Delivery held ()))
downloadFileConditional logger policy held url source path = withUrlBodyConditional logger policy held url source (withBinaryFile path WriteMode . copyBody)

-- | The rest of a pull source, written to a handle.
copyBody :: IO ByteString -> Handle -> IO ()
copyBody pull handle = do
  chunk <- pull
  unless (BS.null chunk) (BS.hPut handle chunk >> copyBody pull handle)
