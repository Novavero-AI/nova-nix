{-# LANGUAGE LambdaCase #-}

-- | Putting a template into a directory of this machine: how the plan looks at
-- a path there, and how its steps are taken ("Nix.Flake.Template").
module Nix.Flake.Template.Host
  ( hostLooking,
    hostWriting,
    newFileWith,
  )
where

import Control.Exception (mask, onException)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.ErrorText (escapedControls)
import Nix.Eval.DirEntry (NodeKind (..), classifyNode)
import Nix.Eval.SourceError (failureReason, openingFileMessage)
import Nix.Eval.SourceFile (readRegularFile)
import Nix.Flake.Template (Found (..), Looking (..), Writing (..))
import Nix.HostPath (hostPathText)
import Nix.Logger (Level)
import Nix.Store.Exclusive (openNewBinaryFile)
import Nix.Store.Symlink (Look (..), WalkNode (..), createSymlinkAs, lookAtNode, readTarget)
import System.Directory (canonicalizePath)
import qualified System.Directory.OsPath as OsDir
import System.IO (Handle, hClose)
import System.IO.Error (tryIOError)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | How the plan sees the directory here.  A path that cannot be looked at
-- fails.
hostLooking :: Looking IO
hostLooking =
  Looking
    { lookAt = \path -> looking path $ do
        file <- OP.decodeFS path
        lookAtNode file >>= \case
          LookRefused -> ioError (userError "access is denied")
          Looked WalkAbsent -> pure FoundNothing
          Looked WalkDirectory -> pure FoundDirectory
          Looked WalkRegular -> maybe FoundOther FoundFile <$> contentsOf file
          Looked WalkSymlink -> readTarget file >>= maybe (pure FoundOther) (fmap FoundLink . OP.encodeFS),
      readThrough = \path -> looking path $ do
        led <- tryIOError (OP.decodeFS path >>= canonicalizePath)
        either (const (pure Nothing)) contentsOf led
    }
  where
    -- The system's own failure would name the path as it is, with whatever a
    -- template has in its names.
    looking path look = tryIOError look >>= either (\failure -> ioError (userError (T.unpack ("cannot look at '" <> shown path <> "': " <> failureReason failure)))) pure

-- | What a regular file holds, and nothing for anything else, since reading a
-- pipe or a device could keep the command waiting.
contentsOf :: FilePath -> IO (Maybe ByteString)
contentsOf file =
  tryIOError (classifyNode file) >>= \case
    Right RegularNode -> readRegularFile file
    _ -> pure Nothing

-- | How the steps are taken here, given how a line is said.  A file gets the
-- permissions of any new file.
hostWriting :: (Level -> Text -> IO ()) -> Writing IO
hostWriting sayLine =
  Writing
    { makeDirectory = \path -> first (\failure -> "creating directory '" <> shown path <> "': " <> failureReason failure) <$> tryIOError (OsDir.createDirectory path),
      writeNewFile = \path contents -> newFileWith path (`BS.hPut` contents),
      makeLink = \kind path target -> first escapedControls <$> createSymlinkAs kind path target,
      say = sayLine
    }

-- | Make a file where there is nothing and fill it, or say why not.  One that
-- is not filled to its end, because that fails or is interrupted, is removed:
-- another run would take what is left of it for the user's.
newFileWith :: OsPath -> (Handle -> IO ()) -> IO (Either Text ())
newFileWith path fill = mask $ \restore ->
  tryIOError (openNewBinaryFile path) >>= \case
    Left failure -> pure (Left (openingFileMessage (shown path) failure))
    Right handle -> do
      filled <- tryIOError (restore (fill handle) *> hClose handle) `onException` discard handle
      case filled of
        Left failure -> Left ("writing file \"" <> shown path <> "\": " <> failureReason failure) <$ discard handle
        Right () -> pure (Right ())
  where
    discard handle = traverse_ tryIOError [hClose handle, OsDir.removeFile path]

-- | A path as a message shows it, with the names of a template in it.
shown :: OsPath -> Text
shown = escapedControls . hostPathText
