{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Symlink-aware filesystem primitives shared by the store walks.
--
-- Three things every walk over store content needs and nothing in
-- @directory@ gives directly: classifying a node WITHOUT following a
-- link ('classifyWalkNode', and 'lookAtNode' with the reads after it for a
-- caller to whom a failure is no absence), creating a link whose Windows
-- flavour (file or directory) is read off the target, and removing a link
-- as itself whatever its flavour.  They live in a leaf module so the
-- collector's root walk and the out-link creation ("Nix.Store.GC"), the
-- materializers in "Nix.Store" and a profile's links
-- ("Nix.Profile.Generation") share them without importing one another.
module Nix.Store.Symlink
  ( -- * Classification
    WalkNode (..),
    classifyWalkNode,
    Look (..),
    lookAtNode,
    readNames,
    readBytes,
    readTarget,

    -- * Creation
    LinkKind (..),
    createSymlinkOfKind,
    createSymlinkProbing,
    createSymlinkAs,
    linkRightHint,

    -- * Removal
    unlinkIfExists,
  )
where

import Control.Exception (catch, try)
import Data.ByteString (ByteString)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import Nix.Store.Exclusive (symlinkTakenMessage)
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import System.OsPath (OsPath, decodeFS, takeDirectory, (</>))

#if defined(mingw32_HOST_OS)

import Control.Monad (join)
import Data.Bits ((.&.), (.|.))
import Data.Bool (bool)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Word (Word32)
import Nix.Store.Access (errorFileNotFound, errorPathNotFound)
import Nix.Store.Node (Child (..), Node, NodeInfo (..), accessDelete, accessListDirectory, accessReadAttributes, accessReadData, accessSynchronize, deleteNode, errorAccessDenied, errorReparseTagInvalid, failNode, isLinkNode, nodeBytes, nodeChildren, nodeInfo, tryNodeAtAs, tryNodeLinkTarget)
import Nix.Store.TreeWalk (attributeDirectory)
import System.FilePath (splitPath, takeDrive)
import System.IO.Error (isAlreadyExistsError, isPermissionError)

#else

import Control.Monad (unless)
import qualified Data.ByteString as BS
import Foreign.C.Error (Errno (..), eACCES, eNOENT, eNOTDIR)
import System.IO.Error (catchIOError, isAlreadyExistsError, isDoesNotExistError, isPermissionError)
import qualified System.Posix.Files as Posix

#endif

-- | A node kind for store walks, classified WITHOUT following symlinks:
-- the link test runs first because 'Dir.doesDirectoryExist' and
-- 'Dir.doesFileExist' follow links and would report a link as its target.
-- A dangling link still classifies as 'WalkSymlink'; a probe failure
-- classifies as 'WalkAbsent' rather than throwing mid-walk.
data WalkNode = WalkSymlink | WalkDirectory | WalkRegular | WalkAbsent
  deriving (Eq, Show)

-- | Classify one path for a store walk.  The walks dispatch on this (or
-- run the same link-first probe order) so no store walk follows a
-- symlink: following one reads or mutates content outside the tree
-- being walked, and does not terminate on a link cycle.
classifyWalkNode :: FilePath -> IO WalkNode
classifyWalkNode path = do
  isLink <- Dir.pathIsSymbolicLink path `catch` \(_ :: IOException) -> pure False
  if isLink
    then pure WalkSymlink
    else do
      isDir <- Dir.doesDirectoryExist path
      if isDir
        then pure WalkDirectory
        else do
          isFile <- Dir.doesFileExist path
          pure (if isFile then WalkRegular else WalkAbsent)

-- | What a look at a path came to.
data Look
  = -- | What is there, 'WalkAbsent' only where the system says that nothing
    -- is.
    Looked !WalkNode
  | -- | The system does not let this account look, so something may be
    -- there.
    LookRefused
  deriving (Eq, Show)

-- | 'classifyWalkNode' for a caller that acts on an absence.  Nothing is
-- there where the system says so: that nothing has the name of the entry,
-- or that the way to it ends before it, at a name nothing has or at
-- something that is no directory.  The look is refused where the system says
-- that access is denied and, on Windows, where the path's drive is not there
-- for this account: each sign-in has drive letters of its own, so a service
-- has none that a user gave a folder or a share.  Any other failure is
-- raised: a drive that cannot be read, a file server that is down, a link
-- that leads to itself.
--
-- It goes by the system's own error, since GHC's kind of error for an
-- absent file is also its kind for a file server that is down.
lookAtNode :: FilePath -> IO Look
#if defined(mingw32_HOST_OS)
lookAtNode path = tryNodeAtAs accessReadAttributes path kindOf >>= either failed (pure . Looked)
  where
    kindOf node = nodeKind <$> nodeInfo path node <*> isLinkNode path node
    nodeKind info link
      | link = WalkSymlink
      | niAttributes info .&. attributeDirectory /= 0 = WalkDirectory
      | otherwise = WalkRegular
    failed failure@(_, code)
      | code == errorFileNotFound = pure (Looked WalkAbsent)
      | code == errorPathNotFound = bool LookRefused (Looked WalkAbsent) <$> volumeThere path
      | code == errorAccessDenied = pure LookRefused
      | otherwise = failNode path failure

-- | Whether the drive or the share that an absolute path starts with is
-- there for this account.  One whose top folder may not be opened is.
volumeThere :: FilePath -> IO Bool
volumeThere path = either ((== errorAccessDenied) . snd) (const True) <$> tryNodeAtAs accessReadAttributes top (const (pure ()))
  where
    top = concat (take names (splitPath path))
    -- A share is named by its server's name and its own, where a drive, in
    -- the file namespace too, is one name.
    names = if "\\\\" `isPrefixOf` path && not (":\\" `isSuffixOf` takeDrive path) then 2 else 1
#else
lookAtNode path = (Looked . nodeKind <$> Posix.getSymbolicLinkStatus path) `catchIOError` failed
  where
    nodeKind status
      | Posix.isSymbolicLink status = WalkSymlink
      | Posix.isDirectory status = WalkDirectory
      | otherwise = WalkRegular
    failed failure = case Errno <$> ioe_errno failure of
      Just errno
        | errno `elem` [eNOENT, eNOTDIR] -> pure (Looked WalkAbsent)
        | errno == eACCES -> pure LookRefused
      _ -> ioError failure
#endif

-- | The names in a directory that 'lookAtNode' found.  Like 'readBytes' and
-- 'readTarget' it answers 'Nothing' where the read is refused, or what was
-- there is gone since the look, and raises any other failure, by the
-- system's own error too.
readNames :: FilePath -> IO (Maybe [FilePath])

-- | The bytes of a file that 'lookAtNode' found.
readBytes :: FilePath -> IO (Maybe ByteString)

-- | The target of a link that 'lookAtNode' found.  On Windows one that WSL
-- or Cygwin made for themselves has none, which is 'Nothing' too.
readTarget :: FilePath -> IO (Maybe FilePath)
#if defined(mingw32_HOST_OS)
readNames path = readNode accessListDirectory path (fmap (map childName) . nodeChildren path)

readBytes path = readNode accessReadData path (nodeBytes path)

readTarget path = join <$> readNode accessReadAttributes path (\node -> tryNodeLinkTarget node >>= either failed (pure . Just))
  where
    failed failure@(_, code)
      | code == errorReparseTagInvalid = pure Nothing
      | otherwise = failNode path failure

-- | Read the node at a path, opened for the access given.
readNode :: Word32 -> FilePath -> (Node -> IO a) -> IO (Maybe a)
readNode access path reading = tryNodeAtAs (access .|. accessReadAttributes .|. accessSynchronize) path reading >>= either failed (pure . Just)
  where
    failed failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound, errorAccessDenied] = pure Nothing
      | otherwise = failNode path failure
#else
readNames = readNode . Dir.listDirectory

readBytes = readNode . BS.readFile

readTarget = readNode . Dir.getSymbolicLinkTarget

-- | Make a read of a node.  One of another kind than the look found counts
-- as gone.
readNode :: IO a -> IO (Maybe a)
readNode reading = (Just <$> reading) `catchIOError` \failure -> if leavesUnread failure then pure Nothing else ioError failure
  where
    leavesUnread failure = maybe (ioe_type failure == InappropriateType) ((`elem` [eACCES, eNOENT, eNOTDIR]) . Errno) (ioe_errno failure)
#endif

-- | Create one symlink, choosing the Windows flavour from the target's
-- kind: the target is resolved relative to the link's directory (an
-- absolute target resolves to itself) and probed once.  A creation
-- failure is loud rather than approximated: writing the target text as a
-- regular file would register a tree whose NAR hash differs from the
-- signed narinfo's, silent store corruption that a later push refuses to
-- publish.  A name already taken is refused in upstream's words, as a
-- folded sibling or a raced root meets it.
-- The parent directory is not created here; a caller that wants that
-- does it first.  Both paths are 'OsPath's, so on POSIX the link and
-- its target are the bytes they were spelled from.
createSymlinkOfKind :: OsPath -> OsPath -> IO (Either Text ())
createSymlinkOfKind = createSymlinkProbing OsDir.doesDirectoryExist

-- | 'createSymlinkOfKind' with the probe of the target given, for a
-- caller whose reads are limited to some paths and who probes as it reads.
createSymlinkProbing :: (OsPath -> IO Bool) -> OsPath -> OsPath -> IO (Either Text ())
createSymlinkProbing isDirectory linkPath target = do
  targetIsDir <- isDirectory (takeDirectory linkPath </> target)
  createSymlinkAs (if targetIsDir then DirectoryLink else FileLink) linkPath target

-- | The Windows kind of a symbolic link, which the system asks for when a
-- link is made: one to a file, or one to a directory.  POSIX has one kind,
-- and both are that link there.
data LinkKind = FileLink | DirectoryLink
  deriving (Eq, Show)

-- | Create one symlink of the kind given, with no look at its target.  A
-- caller that copies a link whose target a build chose makes it of the kind
-- of the link it copies, since a look at the target with the service's
-- rights would tell the build whether the service sees a directory at a path
-- the build could not read.  A failure is worded as 'createSymlinkProbing'
-- words it.
createSymlinkAs :: LinkKind -> OsPath -> OsPath -> IO (Either Text ())
createSymlinkAs kind linkPath target = do
  result <- try $ case kind of
    DirectoryLink -> OsDir.createDirectoryLink target linkPath
    FileLink -> OsDir.createFileLink target linkPath
  case result of
    Right () -> pure (Right ())
    Left (e :: IOException) -> do
      shownLink <- decodeFS linkPath
      shownTarget <- decodeFS target
      pure . Left $
        if isAlreadyExistsError e
          then symlinkTakenMessage shownLink shownTarget
          else
            "cannot create symlink "
              <> T.pack shownLink
              <> " -> "
              <> T.pack shownTarget
              <> ": "
              <> T.pack (show e)
              <> linkRightHint e

-- | What is added to the failure to make a link where Windows did not let
-- the user make links at all, and nothing for any other failure, such as a
-- folder the user may not write to.  Both are permission errors.  The
-- @directory@ package makes the first itself, with no error number, and
-- every other one carries an error number.
linkRightHint :: IOException -> Text
linkRightHint failure
  | isPermissionError failure && isNothing (ioe_errno failure) = " (this needs Developer Mode or an elevated shell)"
  | otherwise = ""

-- | Remove the link or the file at the path as itself, as an unlink
-- does, and do nothing where nothing is there.  What a link leads to is
-- never touched, and a directory at the path that is no link, empty or
-- not, is refused and left as it is.  On Windows the node at the path is
-- opened once, as itself, judged through that handle and deleted through
-- it (@deleteNode@ of @Nix.Store.Node@, which only Windows builds), so
-- what goes is the node that was judged, whatever is put at the name
-- meanwhile: a link of any kind, a junction among them, whether or not
-- it leads to a directory, and a file, a read-only one as it is.  A
-- refusal of the open or of the deletion is the failure, naming the
-- path.
unlinkIfExists :: OsPath -> IO ()
#if defined(mingw32_HOST_OS)
unlinkIfExists path = do
  name <- decodeFS path
  tryNodeAtAs (accessDelete .|. accessReadAttributes) name (unlinkNode name) >>= either (failed name) pure
  where
    failed name failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] = pure ()
      | otherwise = failNode name failure

-- | Delete a node opened to be deleted and to have its attributes read,
-- unless it is a directory that is no link: a link to a directory is
-- marked a directory as well, and goes as the link.
unlinkNode :: FilePath -> Node -> IO ()
unlinkNode name node = do
  info <- nodeInfo name node
  link <- isLinkNode name node
  if niAttributes info .&. attributeDirectory /= 0 && not link
    then ioError (IOError Nothing InappropriateType "unlinkIfExists" "is a directory" Nothing (Just name))
    else deleteNode name node
#else
unlinkIfExists path = OsDir.removeFile path `catchIOError` \failure -> unless (isDoesNotExistError failure) (ioError failure)
#endif
