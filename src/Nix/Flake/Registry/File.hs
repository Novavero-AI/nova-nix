{-# LANGUAGE LambdaCase #-}

-- | Flake registries read from where they are, and a registry file changed.
--
-- A file is found as upstream finds one: by its path with every link in it
-- followed, on the host's own file system, which is the path its warnings
-- name.  A change is made to the file that was read.  Upstream reads a
-- relative path from the root and writes it from the working directory, and
-- writes over a file it could not read, and each of those loses the entries
-- the file had.
module Nix.Flake.Registry.File
  ( readRegistrySource,
    editRegistryFile,
  )
where

import Control.Exception (try)
import Control.Monad.Except (ExceptT (..), liftEither, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Eval.HostLink (ParentSteps (..), resolveHostPath)
import Nix.Eval.SourceError (SourceAccess (ReadFile), absentPath, notRegularFileMessage, sourceErrorMessage)
import Nix.Eval.SourceFile (readRegularFile)
import Nix.Fetch.Input (InputContext)
import Nix.FileWrite (replaceFile)
import Nix.Flake.Registry (RegistryEntry, RegistrySource (..), readRegistry)
import Nix.Flake.Registry.Edit (entriesToChange, renderRegistry)
import Nix.HostPath (hostPathText)
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | A registry's entries, with what reading them warned of, given how a URL
-- is downloaded.  A file that is not there holds none, and one whose status
-- cannot be read is a failure; one that is no regular file, a device
-- included, or cannot be read, is warned of, as one that holds no registry
-- is ('readRegistry').  A download that fails is a failure.
readRegistrySource :: InputContext -> (Text -> IO (Either Text ByteString)) -> RegistrySource -> ExceptT Text IO ([RegistryEntry], [Text])
readRegistrySource ctx download source = case source of
  RegistryEntries entries -> pure (entries, [])
  RegistryUrl url -> readRegistry ctx url <$> ExceptT (download url)
  RegistryFile given ->
    resolveHostPath ParentOfName given >>= \case
      -- Bytes that name no file on this host name a registry that is not
      -- there.
      (_, Nothing) -> pure ([], [])
      (shown, Just found) ->
        liftIO (readRegistryBytes shown found) >>= \case
          Left unread -> pure ([], [unread])
          Right bytes -> pure (maybe ([], []) (readRegistry ctx shown) bytes)

-- | The bytes of the registry file at a path that no link is in, which
-- messages name as given, none where there is no file; or the warning that it
-- cannot be read.
readRegistryBytes :: Text -> OsPath -> IO (Either Text (Maybe ByteString))
readRegistryBytes shown found = do
  file <- OP.decodeFS found
  try (readRegularFile file) >>= \case
    Left failure
      | absentPath failure -> pure (Right Nothing)
      | otherwise -> unread (sourceErrorMessage ReadFile shown failure)
    Right Nothing -> unread (notRegularFileMessage shown)
    Right bytes -> pure (Right bytes)
  where
    unread reason = pure (Left ("cannot read flake registry '" <> shown <> "': error: " <> reason))

-- | Change the entries of the registry file at a path, one relative to the
-- working directory included, and write it whole ('replaceFile'), in a
-- directory made where there is none.  The file is the one the path opens for
-- any program, so that a link's file is changed and the link stays.  One that
-- does not hold a registry is refused ('entriesToChange') and stays as it is.
editRegistryFile :: InputContext -> ([RegistryEntry] -> [RegistryEntry]) -> OsPath -> ExceptT Text IO ()
editRegistryFile ctx edit path = do
  given <- liftIO (OsDir.makeAbsolute path)
  (shown, found) <- resolveHostPath ParentOfPlace given
  file <- maybe (throwError ("'" <> shown <> "' names no file on this host")) pure found
  held <- liftIO (readRegistryBytes shown file) >>= either (throwError . notWrittenOver) pure
  entries <- maybe (pure []) (liftEither . first notWrittenOver . entriesToChange ctx shown) held
  bytes <- liftEither (renderRegistry (edit entries))
  let folder = OP.takeDirectory given
  liftIO (try (OsDir.createDirectoryIfMissing True folder)) >>= either (throwError . notMade folder) pure
  target <- liftIO (OP.decodeFS file)
  replaceFile target bytes
  where
    notWrittenOver = ("not writing over a flake registry that was not read whole: " <>)
    notMade folder failure = "creating directory \"" <> hostPathText folder <> "\": " <> T.pack (ioe_description failure)
