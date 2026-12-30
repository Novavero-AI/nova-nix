{-# LANGUAGE CPP #-}

-- | How a flake reference looks at a path on this host's file system
-- ("Nix.Flake.Directory").
--
-- A look opens nothing below the path and follows no symlink at it.  Its
-- failure is a value, since whether one matters depends on what is looked
-- for, and carries the system's own words.
module Nix.Flake.Look
  ( lookAtPath,
  )
where

import Nix.Flake.Directory (LookAt, PathKind (..), PathLook (..), PathNode (..))

#if defined(mingw32_HOST_OS)

import Control.Exception (try)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Nix.Eval.Policy (LinkRead (..), PathRules (..), readTarget)
import Nix.Eval.SourceError (failureReason)
import Nix.HostPath (hostPathBytes, hostPathFromBytes)
import Nix.Store.Access (errorFileNotFound, errorInvalidName, errorPathNotFound)
import Nix.Store.Node (Node, NodeFailure, NodeInfo (..), accessReadAttributes, errorReparseTagInvalid, failNode, isLinkNode, nodeIdentity, nodeInfo, tryNodeAtAs, tryNodeLinkTarget)
import Nix.Store.TreeWalk (attributeDirectory)
import System.OsPath (decodeFS, encodeFS)

#else

import Nix.Eval.SourceError (absentPath, failureReason)
import System.IO.Error (tryIOError)
import System.Posix.Files.ByteString (deviceID, getSymbolicLinkStatus, isDirectory, isSymbolicLink, readSymbolicLink)

#endif

-- | Look at a path of the host's file system.
--
-- On Windows a file system is a volume, by its serial number, and a volume's
-- mount point is a directory, as a mount is one elsewhere.  A link that
-- leads where no path of a reference does, such as to a volume, is what
-- Windows opens there and is not followed.  A path with no UTF-8 reading
-- names nothing.
lookAtPath :: LookAt IO
#if defined(mingw32_HOST_OS)
lookAtPath path = case hostPathFromBytes path of
  Nothing -> pure (PathAbsent "it is not valid UTF-8, so it names no Windows path")
  Just host -> do
    name <- decodeFS host
    tryNodeAtAs accessReadAttributes name (nodeSeen name) >>= either (failed name) pure
  where
    failed name failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound, errorInvalidName] = PathAbsent <$> reasonOf name failure
      | otherwise = PathUnread <$> reasonOf name failure

    nodeSeen :: FilePath -> Node -> IO PathLook
    nodeSeen name node = do
      info <- nodeInfo name node
      (volume, _, _) <- nodeIdentity name node
      link <- isLinkNode name node
      let seen kind = PathThere (PathNode kind (toInteger volume))
          opened
            | niAttributes info .&. attributeDirectory /= 0 = DirectoryPath
            | otherwise = OtherPath
      if not link
        then pure (seen opened)
        else
          tryNodeLinkTarget node >>= \target -> case target of
            Right leads -> linkSeen seen opened <$> targetBytes leads
            Left failure@(_, code)
              | code == errorReparseTagInvalid -> pure (seen opened)
              | otherwise -> PathUnread <$> reasonOf name failure

    linkSeen :: (PathKind -> PathLook) -> PathKind -> Maybe ByteString -> PathLook
    linkSeen seen opened target = case readTarget WindowsPaths target of
      LinkTo leads -> seen (LinkPath leads)
      LinkUnspelled -> PathUnread "the target of the symlink has no UTF-8 form"
      LinkInPlace -> seen opened
      NoLink -> seen opened

    targetBytes :: FilePath -> IO (Maybe ByteString)
    targetBytes = fmap hostPathBytes . encodeFS

    reasonOf name failure = either failureReason id <$> try (failNode name (failure :: NodeFailure))
#else
lookAtPath path = either failed id <$> tryIOError looked
  where
    looked = do
      status <- getSymbolicLinkStatus path
      kind <- kindOf status
      pure (PathThere (PathNode kind (toInteger (deviceID status))))
    kindOf status
      | isSymbolicLink status = LinkPath <$> readSymbolicLink path
      | isDirectory status = pure DirectoryPath
      | otherwise = pure OtherPath
    failed failure
      | absentPath failure = PathAbsent (failureReason failure)
      | otherwise = PathUnread (failureReason failure)
#endif
