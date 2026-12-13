{-# LANGUAGE ScopedTypeVariables #-}

-- | Push store paths to a binary cache in a local directory, as upstream's
-- @nix copy --to file:\/\/\/DIR@ writes one, signing each narinfo with
-- secret keys given here rather than leaving the signing to a server.
--
-- == Layout
--
-- The directory gets the layout upstream's @file:\/\/@ store writes and its
-- HTTP substituter reads, so any static web server or file share can serve
-- it, and nova-nix's substituter reads it through a @file:\/\/@ URL too.
-- The push opens it first as either reader opens it ("Nix.CacheDirectory"),
-- which makes its directories and its @nix-cache-info@, then makes the
-- realisations directory under its older name too, and then writes:
--
-- * @\<hash\>.narinfo@ for each path, its fields in the order upstream
--   writes them.
-- * The NAR at the narinfo's @URL@, @nar\/\<filehash\>.nar@, or @.nar.zst@
--   compressed with zstd, named by the nix-base32 hash of the file, as
--   upstream names it.
--
-- Each narinfo carries an Ed25519 signature by each of the push's secret
-- keys, as upstream's binary cache store signs every narinfo it writes
-- with the key its @secret-key@ setting names and each key its
-- @secret-keys@ setting lists (@BinaryCacheStore@ in binary-cache-store.cc
-- at 2.36.0): over upstream's fingerprint of the path, which nova-cache
-- computes ('narInfoFingerprint'), by the signer a build signs its outputs
-- with ('addSignatures'), which signs as upstream's does whatever the
-- key's second half holds.  Each signature is added to the signatures the
-- path carries in the store, which the narinfo keeps with the path's
-- content address ("Nix.Push"), as the narinfo upstream's copy writes
-- keeps both.
--
-- == Writes
--
-- A path whose narinfo is in the directory is skipped, as upstream takes
-- it to be in the cache, and a NAR whose file is there is not written
-- again.  Every NAR is written before any narinfo, and the narinfos in the
-- closure's order, as "Nix.Push" uploads them, so no narinfo names a NAR or
-- a reference that is not there yet.  Each file is written whole beside its
-- name and renamed onto it ('writeCacheFile'), so a reader never meets a
-- torn one.
module Nix.Push.Directory
  ( -- * Where a push writes
    PushTarget (..),
    pushTarget,

    -- * Pushing to a directory
    DirectoryPush (..),
    pushToDirectory,

    -- * Pure pieces (exported for tests)
    narInfoFingerprint,
  )
where

import Control.Monad (filterM, forM, forM_, unless)
import Control.Monad.Except (ExceptT (..), withExceptT)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.CacheDirectory (cacheOpenFailureMessage, directoryUrl, fileUrlDirectory, openCacheDirectory, realisationsDirName, writeCacheFile)
import Nix.Key (SecretKey, addSignatures)
import Nix.Push (PushArtifact (..), PushCompression, PushSummary (..), computeClosure, logLeftOut, logNar, logPushed, logSkipped, mkNarInfo, narInfoFileName, preparePath, runPush)
import Nix.Push.Source (PushSource (..), PushedPath (..))
import Nix.Store.Path (StorePath)
import NovaCache.NarInfo (NarInfo (..), renderNarInfo)
import qualified NovaCache.Signing as Signing
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))

-- ---------------------------------------------------------------------------
-- Where a push writes
-- ---------------------------------------------------------------------------

-- | Where a push writes, with the file holding the key it needs there.
data PushTarget
  = -- | A nova-cache server, by its base URL with no trailing slash, and
    -- the file holding its API key, if it takes one.
    ServerTarget !Text !(Maybe FilePath)
  | -- | A directory, and the file holding the secret key that signs its
    -- narinfos.
    DirectoryTarget !FilePath !FilePath
  deriving (Eq, Show)

-- | The schemes of a nova-cache server's URL.
serverSchemes :: [String]
serverSchemes = ["http://", "https://"]

-- | What @push --cache URL@ writes to, given the files @--key-file@ and
-- @--secret-key-file@ name.  An @http:\/\/@ or @https:\/\/@ URL is a
-- nova-cache server, which signs what it receives, so it takes no secret
-- key.  A @file:\/\/@ URL is a directory ('fileUrlDirectory'), which takes
-- no API key and needs the secret key: a substituter refuses a narinfo
-- with no signature, nova-nix's and upstream's alike, unless
-- @require-sigs@ is off, the path is content-addressed, or, for
-- upstream's, the cache is marked trusted.
pushTarget :: String -> Maybe FilePath -> Maybe FilePath -> Either Text PushTarget
pushTarget url apiKeyFile secretKeyFile
  | Just named <- fileUrlDirectory "sign and compress with --secret-key-file and --compression" url = do
      dir <- named
      case (apiKeyFile, secretKeyFile) of
        (Just _, _) -> Left "--key-file is a nova-cache server's API key; a file:// cache is signed with --secret-key-file"
        (Nothing, Nothing) -> Left "a file:// cache needs --secret-key-file, the secret key that signs its narinfos"
        (Nothing, Just keyFile) -> Right (DirectoryTarget dir keyFile)
  | any (`isPrefixOf` url) serverSchemes = case secretKeyFile of
      Just _ -> Left "--secret-key-file signs a file:// cache; a nova-cache server signs what it receives"
      Nothing -> Right (ServerTarget (T.dropWhileEnd (== '/') (T.pack url)) apiKeyFile)
  | otherwise = Left ("--cache takes the http:// or https:// URL of a nova-cache server, or a file:// URL of a directory, not " <> T.pack url)

-- ---------------------------------------------------------------------------
-- Pushing to a directory
-- ---------------------------------------------------------------------------

-- | Where and how a push writes a directory cache.
data DirectoryPush = DirectoryPush
  { -- | The cache's directory, created if it is not there.
    dpDirectory :: !FilePath,
    -- | The keys that sign every narinfo the push writes, as upstream's
    -- binary cache store signs with the key its @secret-key@ setting names
    -- and each key its @secret-keys@ setting lists, read from their files
    -- as a build reads @secret-key-files@ ('Nix.Key.signingKeys').  With
    -- none, a narinfo carries only the signatures its path carries.
    dpSecretKeys :: ![SecretKey],
    -- | How each NAR is packaged, as for a server.
    dpCompression :: !PushCompression
  }

-- | Write the closure of the given paths to the directory cache.  A path
-- the cache holds is skipped.
--
-- Any failure stops the push with an error.  What it leaves is NARs no
-- narinfo names, which no reader asks for, and narinfos for some of the
-- paths, written deps first, so each names a NAR and references that are
-- there.  An interrupt is not a failure: it stops the push and
-- propagates.  Its progress lines go to the source's logger.
pushToDirectory :: DirectoryPush -> PushSource -> [StorePath] -> IO (Either Text PushSummary)
pushToDirectory cfg source roots =
  -- Every synchronous exception, as for a server: the database's, the
  -- serialiser's, and the directory's IO errors are each a failed push.
  runPush run
  where
    inCache relative = dpDirectory cfg </> T.unpack relative
    run = do
      _ <- withExceptT cacheOpenFailureMessage (ExceptT (openCacheDirectory (directoryUrl (dpDirectory cfg)) (dpDirectory cfg)))
      liftIO (createDirectoryIfMissing True (dpDirectory cfg </> realisationsDirName))
      closure <- ExceptT (computeClosure source roots)
      missing <- liftIO (filterM (fmap not . doesFileExist . inCache . narInfoFileName) closure)
      let skipped = length closure - length missing
      logSkipped (psLogger source) skipped
      -- NARs first, one at a time.  Each path's narinfo is signed and
      -- rendered as its NAR is written, and only the rendered bytes are
      -- kept, forced, so what the second phase holds reaches no NAR.
      written <- forM missing $ \sp -> do
        (artifact, info) <- preparePath (dpCompression cfg) source sp
        let (recorded, _) = mkNarInfo artifact sp info
        logNar (psLogger source) sp artifact
        liftIO (writeUnlessPresent (inCache (niUrl recorded)) (paBytes artifact))
        -- Each key signs the narinfo of the path as recorded, and its
        -- signature joins those the path carries: a key that signed the
        -- path already adds no line.  The narinfo of that set leaves out
        -- what the first left out, and the signature of a key whose name
        -- is not UTF-8.
        let signatures = addSignatures (dpSecretKeys cfg) (narInfoFingerprint recorded) (ppSignatures info)
            (signed, leftOut) = mkNarInfo artifact sp info {ppSignatures = signatures}
        logLeftOut (psLogger source) sp leftOut
        let !rendered = TE.encodeUtf8 (renderNarInfo signed)
        pure (sp, rendered)
      -- Then the narinfos, in the closure's deps-first order.
      forM_ written $ \(sp, rendered) -> do
        liftIO (writeCacheFile (inCache (narInfoFileName sp)) rendered)
        logPushed (psLogger source) sp
      pure PushSummary {psPushed = length written, psSkipped = skipped}

-- | What a key signs of a narinfo: upstream's fingerprint of the path,
-- which the store path, the NAR hash and size and the references make,
-- and none of the signatures the narinfo holds.
narInfoFingerprint :: NarInfo -> BS.ByteString
narInfoFingerprint = TE.encodeUtf8 . Signing.fingerprint

-- ---------------------------------------------------------------------------
-- Writing files
-- ---------------------------------------------------------------------------

-- | Write a file of the cache unless one is there under its name.
writeUnlessPresent :: FilePath -> BS.ByteString -> IO ()
writeUnlessPresent target bytes = do
  present <- doesFileExist target
  unless present (writeCacheFile target bytes)
