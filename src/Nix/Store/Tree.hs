{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Changes to a tree a build account wrote, or may have planted a node
-- of, that the service makes, that on Windows never follow a link.
--
-- On Windows a build runs as an account of its own, which can plant a
-- junction or a symbolic link where the service is about to remove, write
-- or open something, and which can make a node in the store's directory
-- under a name the service later wants, so each change here goes through
-- the handles of the nodes it changes (@Nix.Store.NodeTree@): a link is
-- changed as the link and what it leads to is never touched, and a node
-- found at a path no registration vouches for is kept only where the
-- service can take every node of it as its own.  On POSIX the build user
-- cannot make the service follow a link in these places, and the changes
-- are the ordinary ones of the @directory@ package and the bytestring
-- package, but for the removal of a tree, which goes through one
-- directory's descriptor at a time (@Nix.Store.PosixTree@) so that no
-- tree is too deep to remove.
--
-- A path is resolved as any path is up to its last name, which is the
-- node a change acts on: the directories above it, links among them, are
-- followed.  Each path given here must therefore be below a directory the
-- service controls, whose ancestors no build account can replace with a
-- link: the store's directory, a build directory, a directory under the
-- state directory, or the system's temporary directory, for a node the
-- process made there.
module Nix.Store.Tree
  ( removeTree,
    removeTreeCounting,
    removeTemporary,
    clearTree,
    clearTreeCounting,
    clearTreeTo,
    moveTree,
    emptyLeftover,
    emptyLeftoverWith,
    removalFailureMessage,
    occupied,
    ownedTree,
    placeFile,
    writeNewFile,
    openKeptTree,
  )
where

import Control.Exception (IOException, catch, displayException, throwIO)
import Control.Monad (unless, void)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Logger (Level (..), Logger, ansiNormal, ansiRed, logTextAt, logWarning)
import Nix.Store.TreeWalk (isHeldOpenError)
import qualified System.Directory as Dir
import System.FilePath (takeFileName, (</>))
import System.IO.Error (ioeGetErrorString, isUserError)

#if defined(mingw32_HOST_OS)

import Control.Exception (SomeAsyncException (..), SomeException, fromException, try)
import Data.Bits ((.|.))
import Data.Foldable (traverse_)
import qualified Data.Text.Encoding as TE
import Nix.Logger (logError)
import Nix.Store.Access (ValidNode (..), daclProtected, withValidPathDescriptors)
import Nix.Store.DB (metaDirName)
import Nix.Store.Node (accessReadAttributes, accessReadControl, accessWriteDac, accessWriteOwner, nodeSecurity, setNodeSecurity)
import Nix.Store.NodeTree (Held (..), Refused (..), keepsNodeFile, moveNodeTree, nodeThere, ownedNodeTree, removeNodeTree, removeNodeTreeCounting, replaceNodeFile, walkNodeTreeFrom, writeNodeFile)
import Nix.Store.TreeWalk (Facts (..), Order (EntriesFirst), TreeKind (..))
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError)

#else

import qualified Control.Exception as Exception
import qualified Data.ByteString as BS
import Nix.Store.PosixTree (removePosixTree)

#endif

-- | Remove the tree at the path, nothing if it is not there.  On Windows
-- every node is deleted through its own handle, a link as itself, and a
-- node that cannot be deleted fails the removal naming it
-- (@removeNodeTree@).  Elsewhere the removal has one directory of the tree
-- open at a time, whatever its depth, makes a directory its owner may not
-- read, change or enter accessible to its owner before it empties it,
-- unless the process may enter any directory anyway, as root on macOS
-- and a process with @CAP_DAC_OVERRIDE@ on Linux may, and never follows a
-- link; a node that cannot be removed leaves the rest to be removed, and
-- the removal then fails naming the first (@removePosixTree@).  A path
-- holding a NUL is refused.
removeTree :: FilePath -> IO ()

-- | 'removeTree', answering the bytes its removal frees, as upstream's
-- deletion counts them: a file's size, a symlink's own size, which is its
-- target's length, and nothing for a directory itself, each read with the
-- node's number of names just before the node is removed, and counted
-- where 'Nix.Store.TreeWalk.freesBytes' counts that number, so a file
-- another path shares through the store's links counts for nothing.  On
-- Windows the sizes are read through the handles the tree is deleted by,
-- so a link a build account planted is never entered or measured, and a
-- link counts for nothing; a tree that is not there is 0 bytes.
removeTreeCounting :: FilePath -> IO Integer

-- | Remove a temporary tree the process is done with ('removeTree'), and
-- report a failure to remove it as upstream reports one, @error (ignored): @
-- in red where the reader shows colour, then the failure, at its error
-- level, rather than let it replace the outcome of what used the tree.
-- Only an 'IOException' is caught, so an interrupt during the removal
-- still stops the process.
removeTemporary :: Logger -> FilePath -> IO ()
removeTemporary logger path = removeTree path `catch` (logTextAt logger LevelError . (ignoredLead <>) . T.pack . removalFailureMessage)
  where
    ignoredLead = ansiRed <> "error (ignored):" <> ansiNormal <> " "

-- | Clear the path of what is there ('removeTree'), or where a node of it
-- cannot be removed, move the tree aside to the first free name of the
-- leftover directory of the store directory it is in, and warn the logger,
-- so a node a build account made and the service may not delete does not
-- block the path for good.  The leftover directory is @leftover@ in the
-- store's state directory, which the service alone can write.  What cannot
-- be moved either fails with the removal's error.  A tree one of whose
-- nodes another process holds open and does not let go of
-- ('Nix.Store.TreeWalk.isHeldOpenError') is not moved either, since moving
-- it waits on that process too: the removal's failure, which names the
-- node, is the answer, and what the removal has not yet reached is left
-- where it is.  On POSIX nothing is moved aside: it is 'removeTree'.
clearTree :: Logger -> FilePath -> IO ()

-- | 'clearTree', answering the bytes the tree held ('removeTreeCounting'),
-- or 0 for a tree it moves aside.  A tree left where it is, for a node
-- another process holds open, fails as 'clearTree' says.
clearTreeCounting :: Logger -> FilePath -> IO Integer

-- | 'clearTree' with the directory the tree is moved aside to given, made
-- if it is missing, and the words that follow the path in the warning,
-- naming where the tree came from (empty for none).  The aside name is the
-- tree's own name, @.leftover.@ and a number.
clearTreeTo :: Logger -> Text -> FilePath -> FilePath -> IO ()
clearTreeTo logger origin asideDirectory path = clearingTo logger origin asideDirectory path (removeTree path) ()

-- | Run the removal of the tree at the path, or where it fails move the
-- tree aside to the directory given, warning that it did, and answer the
-- value given in its place.
clearingTo :: Logger -> Text -> FilePath -> FilePath -> IO a -> a -> IO a
clearingTo logger origin asideDirectory path removal moved = removal `catch` setAside
  where
    setAside (failure :: IOException)
      | isHeldOpenError failure = throwIO failure
      | otherwise = do
          Dir.createDirectoryIfMissing True asideDirectory
          aside <- freeName (1 :: Int)
          moveTree path aside `catch` \(_ :: IOException) -> throwIO failure
          logWarning logger ("cannot remove '" <> T.pack path <> "'" <> origin <> " (" <> T.pack (removalFailureMessage failure) <> "); it is now '" <> T.pack aside <> "'")
          pure moved
    freeName number = do
      let candidate = asideDirectory </> takeFileName path <> ".leftover." <> show number
      taken <- nameTaken candidate
      if taken then freeName (number + 1) else pure candidate
    nameTaken candidate = do
      there <- Dir.doesPathExist candidate
      linked <- Dir.pathIsSymbolicLink candidate `catch` \(_ :: IOException) -> pure False
      pure (there || linked)

-- | A removal's failure as a message names it: one in its own words, a
-- 'userError' such as a step of the removal on POSIX fails with, is its
-- message alone, which 'displayException' would wrap in @user error (...)@,
-- and any other is its 'displayException'.
removalFailureMessage :: IOException -> String
removalFailureMessage failure
  | isUserError failure = ioeGetErrorString failure
  | otherwise = displayException failure

-- | Move the tree at the path to the path given, on the same volume.  On
-- Windows it is one rename of the tree's root through
-- handles, which never follows a link and waits for the holder of an oplock
-- on a node of the tree only as long as a node call does
-- ('Nix.Store.TreeWalk.heldNodeWaitSeconds').  Elsewhere it is the rename
-- of the @directory@ package.  A node at the path is never merged into the
-- tree: a file moved over a file and a directory over an empty directory
-- replace it, and a directory moved over a file, or any tree over a
-- directory with an entry, fails and leaves the node as it was.  The
-- failure is an 'IOException'.
moveTree :: FilePath -> FilePath -> IO ()

-- | Remove what 'clearTree' moved aside in the store directory given, each
-- entry of its leftover directory through 'removeTree'.  An entry whose
-- removal fails, one a build closed to the service or another process holds
-- open, stays where it is, and a warning names it and says why; a leftover
-- directory that cannot be listed stays as it is, and a warning names the
-- directory.  A failure that is no I\/O failure is a defect, which an error
-- names; it ends the removal of its entry and no other, and one that ends
-- the call is an error too, so that nothing but an asynchronous exception,
-- which an interrupt of the thread that runs this is, leaves it.  Nothing is
-- moved aside elsewhere than on Windows, so there nothing is done.  Each
-- removal that meets a held node waits for it at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds', so the call is for a thread of
-- its own.
emptyLeftover :: Logger -> FilePath -> IO ()
emptyLeftover = emptyLeftoverWith removeTree

-- | 'emptyLeftover' with the removal of each entry given, the path of the
-- entry being what it is called with.
emptyLeftoverWith :: (FilePath -> IO ()) -> Logger -> FilePath -> IO ()

-- | Whether anything is at the path.  On Windows a link there counts, as
-- the node it is, whether or not it leads anywhere, and a node the service
-- cannot open is there; elsewhere it is 'Dir.doesPathExist', which reads a
-- link that leads nowhere as nothing.
occupied :: FilePath -> IO Bool

-- | Whether the service can take every node of the tree at the path as its
-- own: each is owned by the service, SYSTEM or Administrators, no other
-- account may change it, and no file has another name.  A tree that is
-- not may hold a node a build account made or linked in, and is cleared
-- rather than kept or registered.  On Windows a path with nothing at it
-- holds no tree to keep, so it is not owned either: what is read at the
-- path afterwards is then a tree that was judged, which no build account
-- can change, and not one made after the judging; each node is read
-- through its own handle, a link as itself.  Elsewhere every tree is taken
-- as the store's own, and whether there is one is for 'occupied' to say.
ownedTree :: FilePath -> IO Bool

-- | Make the file at the path hold exactly the bytes given.  A file that
-- holds them already is kept where the service can take it as its own
-- ('ownedTree'), and anything else there, a link or a directory included,
-- is cleared ('clearTree') and replaced.  On Windows the bytes are written
-- to a file made new under a name nothing has, in the directory of the
-- path, and renamed over the path, so nothing is written into a node a
-- build account placed.
placeFile :: Logger -> FilePath -> ByteString -> IO ()

-- | Make the file at the path hold the bytes given.  On Windows the file is
-- made new, through the handle of its directory, which must be a directory
-- that is no link, so a name a link has been planted at fails and nothing
-- is written through it; elsewhere it is written as @writeFile@ does.
writeNewFile :: FilePath -> ByteString -> IO ()

-- | Open the nodes of a kept failed build's directory to every account that
-- may read a valid path, each through its handle given the owner and access
-- list a valid path's nodes have ('Nix.Store.Access.validPathSddl'): the
-- service as owner, full control to it, SYSTEM and Administrators, and read
-- and execute to everyone else, every user and every build slot.  A
-- directory's entries are given theirs before the directory is.  Setting a
-- directory's access list makes Windows freeze what each node in it
-- inherited, so that those entries become the node's own and its list is
-- protected, with no entry added or removed, as a measurement of a file in a
-- directory given a protected list through its handle shows.  A node read
-- after its directory was set would therefore look closed on purpose, which
-- is what a protected list on a node means, so each is read and changed
-- first.  A link, a node whose list the build protected, and a file with
-- more than one name are passed over, whose other names may be in the store,
-- since a node's access list is one for all of its names; the freeze leaves
-- such a node with the entries it had, as its own and protected, granting
-- nothing new.  On POSIX it does nothing: the directory's mode is its
-- access.
openKeptTree :: FilePath -> IO ()

#if defined(mingw32_HOST_OS)

removeTree = removeNodeTree

removeTreeCounting = removeNodeTreeCounting

clearTree logger path = clearTreeTo logger "" (leftoverDirectory path) path

clearTreeCounting logger path = clearingTo logger "" (leftoverDirectory path) path (removeTreeCounting path) 0

-- | The directory 'leftoverDirName' in the state directory of the store
-- directory the path is in, which only the service can write.
leftoverDirectory :: FilePath -> FilePath
leftoverDirectory = leftoverIn . takeDirectory

-- | The leftover directory of the store directory given.
leftoverIn :: FilePath -> FilePath
leftoverIn storeDir = storeDir </> metaDirName </> leftoverDirName

emptyLeftoverWith removal logger storeDir =
  defective "emptying the leftover directory" $
    try (Dir.listDirectory aside) >>= either unlisted (traverse_ (remove . (aside </>)))
  where
    aside = leftoverIn storeDir
    unlisted (failure :: IOException)
      | isDoesNotExistError failure = pure ()
      | otherwise = logWarning logger ("cannot list the leftover directory '" <> T.pack aside <> "' (" <> T.pack (displayException failure) <> "); what it holds stays there")
    remove entry =
      defective ("removing '" <> T.pack entry <> "' from the leftover directory") $
        removal entry `catch` \(failure :: IOException) ->
          logWarning logger ("cannot remove '" <> T.pack entry <> "' from the leftover directory (" <> T.pack (removalFailureMessage failure) <> "); it stays there")
    -- A failure of the action that is no I/O failure and no asynchronous
    -- exception is a defect: it is said as an error naming what the call was
    -- doing, and the call goes on from there.  An asynchronous exception is
    -- an interrupt of the thread, which must reach it.
    defective doing action =
      action `catch` \(failure :: SomeException) -> case fromException failure of
        Just (SomeAsyncException _) -> throwIO failure
        Nothing -> logError logger (TE.encodeUtf8 (doing <> " failed: " <> T.pack (displayException failure)))

-- | The name of the directory in the state directory that holds what
-- 'clearTree' moves aside.
leftoverDirName :: FilePath
leftoverDirName = "leftover"

occupied = nodeThere

ownedTree = ownedNodeTree

moveTree path destination = moveNodeTree path (takeDirectory destination) (takeFileName destination)

placeFile logger path bytes = do
  kept <- keepsNodeFile path bytes
  unless kept $ do
    clearTree logger path
    replaceNodeFile path bytes

writeNewFile = writeNodeFile

openKeptTree root = withValidPathDescriptors $ \descriptorFor ->
  let open (Facts kind names) (Held path node depth) = case kind of
        TreeLink -> pure Nothing
        TreeFile | names > 1 -> pure Nothing
        _ -> do
          -- A node whose access list is protected was closed on purpose, by
          -- the build that made it, and stays closed; the directory itself
          -- is the service's own and is always opened.  The walk reaches a
          -- node before its directory, whose change would protect the
          -- node's list too, so the list read here is the build's own.
          closed <- if depth == 0 then pure False else daclProtected <$> nodeSecurity path node
          unless closed (setNodeSecurity path node (descriptorFor (validNodeOf kind)))
          pure Nothing
   in void (walkNodeTreeFrom RefusalPassedOver EntriesFirst keptAccess open root)
  where
    keptAccess = accessReadControl .|. accessWriteDac .|. accessWriteOwner .|. accessReadAttributes
    validNodeOf kind = case kind of
      TreeDirectory -> ValidDirectory
      _ -> ValidLeaf

#else

removeTree = void . removePosixTree

emptyLeftoverWith _ _ _ = pure ()

removeTreeCounting = removePosixTree

clearTree _ = removeTree

clearTreeCounting _ = removeTreeCounting

occupied = Dir.doesPathExist

ownedTree _ = pure True

moveTree = Dir.renamePath

placeFile logger path bytes = do
  existing <- Exception.try (BS.readFile path)
  unless (either (\(_ :: IOException) -> False) (== bytes) existing) $ do
    clearTree logger path
    BS.writeFile path bytes

writeNewFile = BS.writeFile

openKeptTree _ = pure ()

#endif
