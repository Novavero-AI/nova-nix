{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | A small file that a URL serves, kept in the download cache itself.
--
-- What a fetcher downloads goes to a store, and the cache only says where
-- ("Nix.Fetch.Cache").  The global flake registry is read by commands that
-- open no store, so its bytes are kept beside their entry.  They stand for
-- the download as a fetcher's file does: for the @tarball-ttl@ with no
-- request, after that for as long as the server says they are current, and
-- where the download fails, as with no network, for as long as they are there.
module Nix.Fetch.Kept
  ( fetchKept,
  )
where

import Control.Exception (IOException)
import Data.ByteString (ByteString)
import Data.Either (lefts)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Text (Text)
import Nix.ErrorText (ioFailureMessage)
import Nix.Fetch.Cache (DownloadCache (..), Downloaded (..), Entry (..), KeptFile (..), Key (..), entryExpired, lookupKept, notModifiedETag, recordKept)
import Nix.Hash (sha256Digest)
import Nix.Http (Delivery (..), ETag, Provenance (..))
import Nix.Logger (Logger, logWarning)

-- | The bytes a URL serves, given the time and how they are downloaded, which
-- is told of the copy held where there is one to ask about.  A copy that
-- cannot be kept is warned of, and one that is used since the download failed
-- is too.
fetchKept :: Logger -> Maybe DownloadCache -> Int64 -> (Maybe (ETag, KeptFile) -> IO (Either Text (Delivery KeptFile ByteString))) -> Text -> IO (Either Text ByteString)
fetchKept logger available now download url = do
  held <- maybe (pure Nothing) (`lookupKept` key) available
  case (available, held) of
    (Just cache, Just file) | not (entryExpired (dcTtl cache) now (keptEntry file)) -> pure (Right (keptBytes file))
    _ ->
      download (held >>= \file -> (,file) <$> entryETag (keptEntry file)) >>= \case
        Right (Delivered provenance bytes) -> kept provenance (pvETag provenance) bytes
        Right (NotModified file provenance) -> kept provenance (notModifiedETag key (keptEntry file) (pvETag provenance)) (keptBytes file)
        Left message -> case held of
          Just file -> Right (keptBytes file) <$ logWarning logger (message <> "; using cached version")
          Nothing -> pure (Left message)
  where
    key = KeptKey url
    -- Under every URL the download went through, as a fetcher's file is.
    kept provenance validator bytes = Right bytes <$ traverse (keep provenance (KeptFile (Entry now validator (Downloaded (sha256Digest bytes) 0 Nothing)) bytes)) available
    keep provenance file cache = do
      outcomes <- traverse (\through -> recordKept cache (KeptKey through) file) (toList (pvUrls provenance))
      mapM_ (warned . ioFailureMessage) (take 1 (lefts outcomes :: [IOException]))
    warned failure = logWarning logger ("cannot update the download cache: " <> failure)
