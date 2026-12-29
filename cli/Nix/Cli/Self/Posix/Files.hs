{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the looks and steps of a POSIX machine read and write files with.
module Nix.Cli.Self.Posix.Files
  ( attempt,
    statusAt,
    kindOf,
    kindAt,
    renameOver,
  )
where

import Control.Exception (IOException, bracketOnError, displayException, try)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Error (Errno (..), eNOTDIR)
import GHC.IO.Exception (IOException (ioe_errno))
import Nix.Store.Tree (flushFile)
import Nix.Store.TreeWalk (TreeKind (..))
import qualified System.Directory as Dir
import System.IO (Handle, hClose)
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Files as Posix

-- | An action's answer, or the words of its failure.
attempt :: IO a -> IO (Either Text a)
attempt action = first (\(failure :: IOException) -> T.pack (displayException failure)) <$> try action

-- | The status of what is at a path, a link as itself, if anything is.
statusAt :: FilePath -> IO (Maybe Posix.FileStatus)
statusAt path =
  try (Posix.getSymbolicLinkStatus path) >>= \case
    Right status -> pure (Just status)
    -- A path through a file leads nowhere too.
    Left failure
      | isDoesNotExistError failure || fmap Errno (ioe_errno failure) == Just eNOTDIR -> pure Nothing
      | otherwise -> ioError failure

kindAt :: FilePath -> IO (Maybe TreeKind)
kindAt path = fmap kindOf <$> statusAt path

kindOf :: Posix.FileStatus -> TreeKind
kindOf status
  | Posix.isSymbolicLink status = TreeLink
  | Posix.isDirectory status = TreeDirectory
  | otherwise = TreeFile

-- | Put a file in place whole: its bytes in a new one, on the same
-- filesystem, renamed over the path, so that a run cut short leaves a whole
-- file.  The new one is given its owner and mode before it is written out.
renameOver :: IO (FilePath, Handle) -> (FilePath -> IO ()) -> ByteString -> FilePath -> IO ()
renameOver create prepare bytes target =
  bracketOnError
    create
    (\(temporary, handle) -> hClose handle >> Dir.removeFile temporary)
    $ \(temporary, handle) -> do
      BS.hPut handle bytes
      hClose handle
      prepare temporary
      flushFile temporary
      Dir.renameFile temporary target
