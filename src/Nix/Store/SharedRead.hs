{-# LANGUAGE CPP #-}

-- | Reading a file of the store that another process may be placing at the
-- same moment.
--
-- An evaluation that has just moved a file to its store path holds it open
-- for the right to delete it, which its move needed, until it closes its
-- handle.  Windows refuses any open meanwhile that does not share delete
-- access, and the opens of @base@ do not, so a process that finds the file
-- at its path and reads it through one can be refused a file that is right.
module Nix.Store.SharedRead
  ( readStoreFile,
  )
where

import Data.ByteString (ByteString)

#if defined(mingw32_HOST_OS)

import Data.Bits ((.|.))
import Nix.Store.Node (NodeInfo (..), accessReadAttributes, accessReadData, accessSynchronize, nodeBytes, nodeInfo, withNodeAtAs)
import Nix.Store.TreeWalk (TreeKind (..), kindOfAttributes)

#else

import qualified Data.ByteString as BS

#endif

-- | The bytes of the file at the path.  A failure to read them is an
-- 'IOError', and so is a directory there.  On Windows the file is opened with
-- every share mode and as itself, so a link at the path is a failure too.
readStoreFile :: FilePath -> IO ByteString
#if defined(mingw32_HOST_OS)
readStoreFile path = withNodeAtAs (accessReadData .|. accessReadAttributes .|. accessSynchronize) path $ \node -> do
  info <- nodeInfo path node
  case kindOfAttributes (niAttributes info) of
    TreeFile -> nodeBytes path node
    _ -> ioError (userError (path <> " is not a regular file"))
#else
readStoreFile = BS.readFile
#endif
