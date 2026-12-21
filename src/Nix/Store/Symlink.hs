{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Symlink-aware filesystem primitives shared by the store walks.
--
-- Three things every walk over store content needs and nothing in
-- @directory@ gives directly: classifying a node WITHOUT following a
-- link, creating a link whose Windows flavour (file or directory) is
-- read off the target, and removing a link as itself whatever its
-- flavour.  They live in a leaf module so the collector's root walk and
-- the out-link creation ("Nix.Store.GC"), the materializers in
-- "Nix.Store" and a profile's links ("Nix.Profile.Generation") share them
-- without importing one another.
module Nix.Store.Symlink
  ( -- * Classification
    WalkNode (..),
    classifyWalkNode,

    -- * Creation
    LinkKind (..),
    createSymlinkOfKind,
    createSymlinkProbing,
    createSymlinkAs,

    -- * Removal
    unlinkIfExists,
  )
where

import Control.Exception (IOException, catch, try)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Store.Exclusive (symlinkTakenMessage)
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import System.IO.Error (catchIOError, isAlreadyExistsError, isDoesNotExistError)
import System.OsPath (OsPath, decodeFS, takeDirectory, (</>))

#if defined(mingw32_HOST_OS)

import Control.Exception (bracket)
import Data.Bits ((.&.), (.|.))
import Data.Foldable (traverse_)
import GHC.IO.Exception (IOErrorType (InappropriateType), IOException (..))
import Nix.Store.Node (Node, NodeInfo (..), accessDelete, accessReadAttributes, closeNode, deleteNode, isLinkNode, nodeInfo, openNodeAs)
import Nix.Store.TreeWalk (attributeDirectory)

#else

import Control.Monad (unless)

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
              <> " (on Windows this needs Developer Mode or elevation)"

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
  bracket (openThere name) (traverse_ closeNode) (traverse_ (unlinkNode name))
  where
    openThere name = (Just <$> openNodeAs (accessDelete .|. accessReadAttributes) name) `catchIOError` \failure ->
      if isDoesNotExistError failure then pure Nothing else ioError failure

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
