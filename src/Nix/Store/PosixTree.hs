{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The removal of a tree on POSIX, through the descriptor of one
-- directory at a time.
--
-- A walk that keeps a directory open for each level it is below, as a
-- recursive removal does, stops at the process's limit on open
-- descriptors, and a build can make a tree deeper than that, which would
-- then stay where the build left it.  The walk here has one directory
-- open, the one it is in.  It goes down into an entry by opening the entry
-- through that directory, and back up by opening @..@ through the entry,
-- checking by device and inode number that it is the directory it came
-- down from before it removes the entry there, so it never climbs into a
-- directory outside the tree, whatever another process moves meanwhile.
-- A directory another process moves out of the tree while the walk is in
-- it is emptied through the walk's descriptor, as upstream's walk empties
-- it, before the climb back finds it gone and fails.  The walk holds a few
-- descriptors however deep the tree, and below the tree's root no path it
-- gives the system is longer than a name, so no tree is too long for it
-- either.  What it keeps of each directory above it, the identity and the
-- names it has still to remove, is memory and not descriptors, as it must
-- be: reading the names as the walk goes would hold a directory stream, a
-- descriptor, for each level.
--
-- Each entry is read as itself, and a link is removed as the link, never
-- followed.  A directory is made readable, writable and searchable by its
-- owner before it is emptied, as upstream makes it, through its own
-- descriptor, which every C library can change a mode through.  One its
-- owner may not even read cannot be opened to be changed: on Linux it is
-- held by a descriptor that opens no node but a directory and does not
-- read it, and changed through that, and elsewhere it is changed by its
-- name, if the process owns it ('c_nn_tree_grant_owner').  A process
-- that may read, write and search a directory whatever its mode, as root
-- on macOS and a process with @CAP_DAC_OVERRIDE@ on Linux may, changes no
-- mode, as upstream changes none for it ('ModeChanges').  A directory
-- something is mounted on is entered as any other, as upstream enters it.
module Nix.Store.PosixTree
  ( removePosixTree,
    removePosixDirectory,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, catch, mask, mask_, onException, throwIO, try)
import Control.Monad (foldM, void, when)
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Word (Word64)
import Foreign.C.Error (Errno (..), eACCES, eINTR, eNOENT, errnoToIOError, getErrno, throwErrnoIfMinus1Retry)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (TextEncoding, getFileSystemEncoding)
import GHC.IO.Exception (IOErrorType (InvalidArgument), IOException (..))
import Nix.Store.TreeWalk (freesBytes)
import System.FilePath (dropTrailingPathSeparator, splitFileName, (</>))
import System.IO.Error (illegalOperationErrorType, ioeSetErrorString, ioeSetFileName, isDoesNotExistError, mkIOError)
import System.Posix.Directory.ByteString (closeDirStream, readDirStream)
import System.Posix.Directory.Fd (unsafeOpenDirStreamFd)
import System.Posix.Files (deviceID, fileID, fileMode, getFdStatus, ownerModes, setFdMode)
import System.Posix.IO.ByteString (OpenFileFlags (cloexec, directory, nofollow), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFdAt)
import System.Posix.Types (DeviceID, Fd (..), FileID, FileMode)

-- ---------------------------------------------------------------------------
-- The removal
-- ---------------------------------------------------------------------------

-- | Remove the tree at the path, answering the bytes its removal frees, as
-- upstream's deletion counts them: the size of each node it removed that
-- is not a directory, a link's being the length of its target, where the
-- number of names the node had just before it was removed is one
-- 'freesBytes' counts, so a file another path shares through the store's
-- links counts for nothing.  A tree that is not there is 0 bytes.  The
-- directories above the tree's root are reached as any path's are, links
-- among them followed.  A node that cannot be removed leaves the rest of
-- the tree to be removed, and the removal then fails with the failure of
-- the first, naming it, in upstream's words where upstream's removal
-- takes the same step ('stepFailure'); a directory the walk climbs back to
-- that is not the one it came down from fails it there.  A path holding a
-- NUL names no file and is refused, as every call that takes a path
-- refuses it, before anything is removed.  A directory whose owner may not
-- read it is given its owner's access without being opened, which on
-- Linux needs @fchmodat2@, a call of Linux 6.6 that the build's kernel
-- headers must number too, or a mounted @\/proc@; where there is neither,
-- such a directory with anything in it is left, failing the removal with
-- the failure to change it, unless the process may enter any directory
-- anyway ('KeepModes').  On macOS only a directory the process owns is
-- changed so.
removePosixTree :: FilePath -> IO Integer
removePosixTree = removeRoot AnyRoot

-- | 'removePosixTree' of a tree whose root is a directory.  Any other node at
-- the path stays as it is, one put there while the directory is emptied
-- included: a directory is removed by a call that removes nothing else, and
-- the removal then fails.
removePosixDirectory :: FilePath -> IO ()
removePosixDirectory = void . removeRoot DirectoryRoot

-- | Which node at its path a removal removes, with what is below it.
data Root
  = -- | Any node.
    AnyRoot
  | -- | A directory alone.
    DirectoryRoot

-- | Remove the tree at the path where its root is one the removal is for,
-- answering the bytes that frees ('removePosixTree').
removeRoot :: Root -> FilePath -> IO Integer
removeRoot wanted path
  | '\0' `elem` path = ioError (invalidPath "POSIX filepaths must not contain internal NUL octets.")
  | name `elem` ["", ".", ".."] = ioError (invalidPath "the path does not end in the name of a node")
  | otherwise = do
      encoding <- getFileSystemEncoding
      modes <- modeChanges <$> c_nn_tree_bypasses_modes
      let spelled part = GHC.withCStringLen encoding part BS.packCStringLen
      parentBytes <- spelled parent
      root <- spelled name
      bracket (openTop parent parentBytes) (traverse_ (closeCursor . fst)) $ \case
        Nothing -> pure 0
        Just (cursor, top) -> do
          let walk = Walk encoding modes cursor
              untouched = Removal 0 Nothing
          found <- findEntry walk root
          Removal bytes firstFailure <- case (wanted, found) of
            (DirectoryRoot, Right (LeafEntry _ _)) -> pure untouched
            _ -> removeFound walk top (Place path []) root found untouched
          maybe (pure bytes) throwIO firstFailure
  where
    (above, name) = splitFileName (dropTrailingPathSeparator path)
    parent = dropTrailingPathSeparator above
    invalidPath reason = IOError Nothing InvalidArgument "removeTree" reason Nothing (Just path)
    modeChanges bypasses
      | bypasses /= 0 = KeepModes
      | otherwise = ChangeModes

-- | Open the directory the tree's root is in, at the path given, spelled
-- as given, following links, as the walk's directory, with its identity:
-- 'Nothing' where it is not there, so the tree is not either.
openTop :: FilePath -> ByteString -> IO (Maybe (Cursor, Identity))
openTop parent spelling = do
  opened <- try (openFdAt Nothing spelling ReadOnly defaultFileFlags {directory = True, cloexec = True})
  case opened of
    Left (failed :: IOException)
      | isDoesNotExistError failed -> pure Nothing
      | otherwise -> throwIO (stepFailure "opening directory" failed parent)
    Right fd -> do
      top <- identityOf fd `onException` closeFd fd
      cursor <- Cursor <$> newIORef fd
      pure (Just (cursor, top))

-- | Remove the entry of the walk's directory with the name and place
-- given, the identity of that directory given, and add what came of it
-- to the removal.  A directory is emptied first, the walk going down into
-- it and back up.
removeEntry :: Walk -> Identity -> Place -> ByteString -> Removal -> IO Removal
removeEntry walk here place name removal = do
  found <- findEntry walk name
  removeFound walk here place name found removal

-- | What the entry of the walk's directory with the name given is
-- ('entryAt').
findEntry :: Walk -> ByteString -> IO (Either Errno Entry)
findEntry walk name = current walk >>= (`entryAt` name)

-- | 'removeEntry' of an entry already read, as what it was read to be.
removeFound :: Walk -> Identity -> Place -> ByteString -> Either Errno Entry -> Removal -> IO Removal
removeFound walk here place name found removal =
  case found of
    Left errno
      | errno == eNOENT -> pure removal
      | otherwise -> (`failedWith` removal) <$> failure walk "getting status of" place errno
    Right entry@(LeafEntry size names) -> unlinkEntry walk name entry >>= settle (counted size names removal)
    Right entry@DirectoryEntry -> do
      entered <- enter walk place name
      case entered of
        -- A directory that cannot be entered is still removed where it is
        -- empty; where it is not, why it could not be entered is the
        -- failure.
        Left failed -> maybe removal (const (failedWith failed removal)) <$> unlinkEntry walk name entry
        Right Nothing -> pure removal
        Right (Just (inside, names)) -> do
          emptied <- foldM (\sofar entryName -> removeEntry walk inside (below place entryName) entryName sofar) removal names
          climb walk here place
          unlinkEntry walk name entry >>= settle emptied
  where
    settle done = maybe (pure done) (fmap (`failedWith` done) . failure walk "cannot unlink" place)

-- | Remove the entry of the walk's directory with the name given as what
-- it was read to be, answering the errno of a failure other than its
-- being gone already.
unlinkEntry :: Walk -> ByteString -> Entry -> IO (Maybe Errno)
unlinkEntry walk name entry = do
  dir <- current walk
  unlinked <- unlinkAt dir name entry
  pure $ case unlinked of
    Left errno | errno /= eNOENT -> Just errno
    _ -> Nothing

-- | Open the directory entry of the walk's directory with the name and
-- place given, make it readable, writable and searchable by its owner
-- where it is not and the walk changes modes, read its entries, and move
-- the walk into it, answering its identity and entries; 'Nothing' where
-- it is gone.  Where any of that fails the walk stays where it is.  The
-- descriptor it opens is the walk's or closed however it ends: the open
-- and the move of the walk run masked, each a call on a local file that
-- returns promptly, and the reading between them, which a large directory
-- makes long, runs as an interrupt may stop it.
enter :: Walk -> Place -> ByteString -> IO (Either IOException (Maybe (Identity, [ByteString])))
enter (Walk encoding modes (Cursor cell)) place name = mask $ \restore -> do
  parentFd <- readIORef cell
  opened <- openEntry modes nodePath parentFd name
  case opened of
    Left failed
      | hasErrno eNOENT failed -> pure (Right Nothing)
      | otherwise -> pure (Left failed)
    Right child -> do
      prepared <- try (restore (prepare modes nodePath child)) `onException` closeFd child
      case prepared of
        Left failed -> Left failed <$ closeFd child
        Right inside -> Right (Just inside) <$ (writeIORef cell child *> closeFd parentFd)
  where
    nodePath = placePath encoding place

-- | Open the directory entry of the directory open at the descriptor, by
-- its name, as itself, a link not followed, the action given answering
-- its path for a failure to name.  One whose owner may not read it cannot
-- be opened, so where the walk changes modes it is first given its
-- owner's access without being opened ('c_nn_tree_grant_owner').
openEntry :: ModeChanges -> IO FilePath -> Fd -> ByteString -> IO (Either IOException Fd)
openEntry modes nodePath parentFd name = do
  opened <- try (openDirectoryAt nodePath parentFd name)
  case (opened, modes) of
    (Left failed, ChangeModes) | hasErrno eACCES failed -> do
      given <- grantOwner parentFd name
      case given of
        Left errno -> Left . errnoToIOError "chmod" errno Nothing . Just <$> nodePath
        Right () -> try (openDirectoryAt nodePath parentFd name)
    _ -> pure opened

-- | Open a directory entry of the directory open at the descriptor as
-- itself, a link not followed, the action given answering its path for a
-- failure to name.
openDirectoryAt :: IO FilePath -> Fd -> ByteString -> IO Fd
openDirectoryAt nodePath parentFd name = inStep "opening directory" nodePath (openFdAt (Just parentFd) name ReadOnly defaultFileFlags {directory = True, nofollow = True, cloexec = True})

-- | Give the directory open at the descriptor its owner's access where it
-- lacks any of it and the walk changes modes, through the descriptor, and
-- answer its identity and the names of its entries, the action given
-- answering its path for a failure to name.
prepare :: ModeChanges -> IO FilePath -> Fd -> IO (Identity, [ByteString])
prepare modes nodePath fd = do
  status <- inStep "getting status of" nodePath (getFdStatus fd)
  let mode = fileMode status .&. permissionBits
  when (modes == ChangeModes && mode .&. ownerModes /= ownerModes) $
    -- A mode that cannot be changed fails nothing by itself: the removal
    -- of each entry the mode then refuses fails, naming the entry.
    setFdMode fd (mode .|. ownerModes) `catch` \(_ :: IOException) -> pure ()
  names <- listEntries nodePath fd
  pure (Identity (deviceID status) (fileID status), names)

-- | The names of the entries of the directory open at the descriptor, but
-- for @.@ and @..@, read through a duplicate of the descriptor, which the
-- listing closes, the action given answering its path for a failure to
-- name.
listEntries :: IO FilePath -> Fd -> IO [ByteString]
listEntries nodePath fd = bracket (inStep "opening directory" nodePath (duplicate fd >>= unsafeOpenDirStreamFd)) closeDirStream (inStep "reading directory" nodePath . collect [])
  where
    collect names stream = readDirStream stream >>= next names stream
    next names stream entryName
      | BS.null entryName = pure names
      | entryName == "." || entryName == ".." = collect names stream
      | otherwise = collect (entryName : names) stream

-- | Move the walk up from the directory at the place given to the one it
-- came down from, whose identity is given, through @..@.  A directory
-- there that is another, where a process moved the one the walk is in
-- out of the tree, fails the removal, since the walk would act outside
-- the tree there.  It runs masked, its calls on local files returning
-- promptly, so the descriptor it opens is the walk's or closed however it
-- ends.
climb :: Walk -> Identity -> Place -> IO ()
climb (Walk encoding _ (Cursor cell)) expected place = mask_ $ do
  child <- readIORef cell
  parentFd <- openFdAt (Just child) ".." ReadOnly defaultFileFlags {directory = True, cloexec = True} `catch` \(failed :: IOException) -> named failed >>= throwIO
  identity <- identityOf parentFd `onException` closeFd parentFd
  if identity == expected
    then writeIORef cell parentFd *> closeFd child
    else closeFd parentFd *> (moved >>= throwIO)
  where
    named failed = ioeSetFileName failed <$> placePath encoding place
    moved = (\at -> ioeSetErrorString (mkIOError illegalOperationErrorType "removeTree" Nothing (Just at)) "it was moved out of the tree while it was being removed") <$> placePath encoding place

-- ---------------------------------------------------------------------------
-- What a walk keeps
-- ---------------------------------------------------------------------------

-- | The one directory a walk has open, the one it is in.  It is a cell
-- because the walk moves it down and up while the bracket that closes it
-- however the walk ends holds it.
newtype Cursor = Cursor (IORef Fd)

-- | Close the directory a cursor has open.
closeCursor :: Cursor -> IO ()
closeCursor (Cursor cell) = readIORef cell >>= closeFd

-- | Whether a walk changes the mode of a directory it empties.
data ModeChanges
  = -- | It gives a directory its owner's read, write and search where the
    -- directory lacks any of them, as a process that directory modes
    -- bind needs.
    ChangeModes
  | -- | It changes none: the process may read, write and search any
    -- directory whatever its mode, as root on macOS and a process with
    -- @CAP_DAC_OVERRIDE@ on Linux may ('c_nn_tree_bypasses_modes').
    KeepModes
  deriving (Eq)

-- | What every step of a walk uses: the encoding a path is spelled in, to
-- name a node in a failure, whether it changes modes, and the cursor.
data Walk = Walk !TextEncoding !ModeChanges !Cursor

-- | The descriptor of the directory a walk is in.
current :: Walk -> IO Fd
current (Walk _ _ (Cursor cell)) = readIORef cell

-- | What tells a directory from every other: its device and inode number.
data Identity = Identity !DeviceID !FileID
  deriving (Eq)

-- | The identity of the directory open at the descriptor.
identityOf :: Fd -> IO Identity
identityOf fd = (\status -> Identity (deviceID status) (fileID status)) <$> getFdStatus fd

-- | Where a node is, for a failure to name it: the path of the tree's
-- root, and the names below it down to the node, the node's first.
data Place = Place !FilePath ![ByteString]

-- | The place of an entry of the directory at a place.
below :: Place -> ByteString -> Place
below (Place root names) entryName = Place root (entryName : names)

-- | The path of a place, its names spelled in the encoding given.
placePath :: TextEncoding -> Place -> IO FilePath
placePath encoding (Place root names) = foldl' (</>) root <$> traverse spell (reverse names)
  where
    spell entryName = BS.useAsCStringLen entryName (GHC.peekCStringLen encoding)

-- | What a removal has done: the bytes of what it removed, and the
-- failure of the first node it could not remove.
data Removal = Removal !Integer !(Maybe IOException)

-- | The removal with a node of the size and the number of names given
-- removed: its size counts where 'freesBytes' counts that number.
counted :: Int64 -> Word64 -> Removal -> Removal
counted size names removal@(Removal bytes first)
  | freesBytes names = Removal (bytes + toInteger size) first
  | otherwise = removal

-- | The removal with a node that could not be removed, the first such
-- kept.
failedWith :: IOException -> Removal -> Removal
failedWith failed (Removal bytes first) = Removal bytes (first <|> Just failed)

-- | The failure of the step named on the node at the place, with the
-- errno given ('stepFailure').
failure :: Walk -> String -> Place -> Errno -> IO IOException
failure (Walk encoding _ _) step place errno = stepFailure step (errnoToIOError "" errno Nothing Nothing) <$> placePath encoding place

-- | A step of the removal that failed on the node at the path, as
-- upstream words the same step of its removal: what the step was doing,
-- the path in double quotes and the system's reason.  It is a
-- 'userError', whose message is all a command prints of it, with the
-- failure's errno kept.
stepFailure :: String -> IOException -> FilePath -> IOException
stepFailure step failed path = (userError (step <> " \"" <> path <> "\": " <> ioe_description failed)) {ioe_errno = ioe_errno failed}

-- | Run a step of the removal, its failure worded as 'stepFailure' words
-- it, naming the path the action given answers.
inStep :: String -> IO FilePath -> IO a -> IO a
inStep step nodePath action = action `catch` \(failed :: IOException) -> nodePath >>= throwIO . stepFailure step failed

-- | Whether a failure carries the errno given.
hasErrno :: Errno -> IOException -> Bool
hasErrno (Errno code) failed = ioe_errno failed == Just code

-- | The permission bits of a mode: the owner's, the group's and others',
-- and the set-user-ID, set-group-ID and sticky bits.
permissionBits :: FileMode
permissionBits = 0o7777

-- ---------------------------------------------------------------------------
-- The calls on an entry
-- ---------------------------------------------------------------------------

-- | What an entry is, read as itself.
data Entry
  = -- | A directory.
    DirectoryEntry
  | -- | Any other node, a link among them, with its size in bytes and its
    -- number of names.
    LeafEntry !Int64 !Word64

-- | What the entry of the directory open at the descriptor with the name
-- given is, a link not followed.
entryAt :: Fd -> ByteString -> IO (Either Errno Entry)
entryAt (Fd dir) name =
  BS.useAsCString name $ \cname ->
    alloca $ \isDirectory -> alloca $ \sizeOut -> alloca $ \namesOut -> do
      answered <- attempt (c_nn_tree_entry dir cname isDirectory sizeOut namesOut)
      case answered of
        Left errno -> pure (Left errno)
        Right () ->
          peek isDirectory >>= \case
            0 -> Right <$> (LeafEntry <$> peek sizeOut <*> peek namesOut)
            _ -> pure (Right DirectoryEntry)

-- | Remove the entry of the directory open at the descriptor with the
-- name given, as what it was read to be.
unlinkAt :: Fd -> ByteString -> Entry -> IO (Either Errno ())
unlinkAt (Fd dir) name entry = BS.useAsCString name $ \cname -> attempt (c_nn_tree_unlink dir cname kind)
  where
    kind = case entry of
      DirectoryEntry -> 1
      LeafEntry _ _ -> 0

-- | Give the directory entry of the directory open at the descriptor with
-- the name given its owner's read, write and search, without opening it.
grantOwner :: Fd -> ByteString -> IO (Either Errno ())
grantOwner (Fd dir) name = BS.useAsCString name $ \cname -> attempt (c_nn_tree_grant_owner dir cname)

-- | A duplicate of the descriptor, closed in a program the process runs,
-- as every descriptor of the walk is.
duplicate :: Fd -> IO Fd
duplicate (Fd fd) = Fd <$> throwErrnoIfMinus1Retry "fcntl" (c_nn_tree_dup fd)

-- | Run a call that answers -1 with errno set where it fails, again where
-- a signal interrupted it, answering errno where it failed.
attempt :: IO CInt -> IO (Either Errno ())
attempt call = call >>= settle
  where
    settle answer
      | answer /= -1 = pure (Right ())
      | otherwise = getErrno >>= retried
    retried errno
      | errno == eINTR = attempt call
      | otherwise = pure (Left errno)

foreign import ccall unsafe "nn_tree.h nn_tree_entry"
  c_nn_tree_entry :: CInt -> CString -> Ptr CInt -> Ptr Int64 -> Ptr Word64 -> IO CInt

foreign import ccall unsafe "nn_tree.h nn_tree_unlink"
  c_nn_tree_unlink :: CInt -> CString -> CInt -> IO CInt

-- | Give a directory entry its owner's access without opening it: on
-- Linux through a descriptor that holds the directory, so a node another
-- process puts at the name is not what is changed, and elsewhere by its
-- name (@nn_tree.h@).
foreign import ccall unsafe "nn_tree.h nn_tree_grant_owner"
  c_nn_tree_grant_owner :: CInt -> CString -> IO CInt

-- | Whether the process may read, write and search any directory whatever
-- its mode, decided as upstream decides it (@nn_tree.h@): 1 or 0.
foreign import ccall unsafe "nn_tree.h nn_tree_bypasses_modes"
  c_nn_tree_bypasses_modes :: IO CInt

foreign import ccall unsafe "nn_tree.h nn_tree_dup"
  c_nn_tree_dup :: CInt -> IO CInt
