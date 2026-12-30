{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A file of the user's written whole, so that a run cut short leaves the
-- old bytes or the new ones and never a part of either.
--
-- The new bytes go to a new file beside the old one, which is renamed over
-- it.  The new file is another file, so what the old one had beyond its bytes
-- is given to it first: who may read and write it.  The rest is lost: other
-- hard links keep the old bytes, and extended attributes, the file flags of
-- macOS, BSD and Linux, a security label, and on Windows attributes and named
-- streams are those of a new file.
--
-- The folder may be one that other accounts write in, who could put a link at
-- the new file's name.  So the new file is made where nothing is, and changed
-- through the descriptor or handle it was made with.
module Nix.FileWrite
  ( replaceFile,

    -- * The mode a file keeps
    GroupBits (..),
    otherGroupMode,
  )
where

import Control.Monad.Except (ExceptT (..), liftEither, runExceptT)
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Numeric (showHex)
import System.Random (randomIO)
#if defined(mingw32_HOST_OS)
import Control.Exception (catch, mask, onException, try)
import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Foreign.Ptr (nullPtr)
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Store.Access (errorFileNotFound, errorPathNotFound, keptList, withOwnerOnlyDescriptor)
import Nix.Store.Node (Node (..), NodeInfo (..), accessDelete, accessReadAttributes, accessReadControl, accessSynchronize, accessWriteDac, accessWriteData, deleteNode, errorAlreadyExists, failNode, isLinkNode, nodeInfo, nodeSecurity, restoreNodeSecurity, setNodeSecurity, tryNodeAtAs, tryReplaceNode, withCreatedNode, writeNodeBytes)
import Nix.Store.TreeWalk (attributeDirectory)
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory, takeFileName)
import System.Win32.File (flushFileBuffers)
#else
import Control.Exception (bracket, catch, mask, onException, throwIO, try, tryJust)
import Control.Monad (guard, unless, when)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Foreign.C.Error (Errno (..), eNOENT, throwErrnoIfMinus1, throwErrnoIfMinus1Retry, throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import GHC.IO.Exception (IOErrorType (InvalidArgument), IOException (ioe_description, ioe_errno, ioe_type))
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (isAlreadyExistsError, isPermissionError)
import System.Posix.Files (fileGroup, fileMode, fileOwner, getFdStatus, isRegularFile, removeLink, rename, setFdMode, setFdOwnerAndGroup, stdFileMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Internals (withFilePath)
import System.Posix.Types (Fd (..))
import System.Posix.Unistd (fileSynchronise)
#endif

-- | Put the bytes in the file at the path, or say why they are not, naming
-- the file as upstream names one it cannot write.  Until the last step the
-- file is as it was, and a failure leaves nothing beside it, but in a folder
-- that lets files in and none out, as one with the append-only flag does.
--
-- A file that is there keeps who may read and write it ('takeAccess'), and
-- one that is not has the access any new file there has.
--
-- A file that may not be written to is refused, although the rename would
-- replace it.  Refused, too, is a file that could be written in place and not
-- replaced: one in a folder that takes no new file, a mount point, on macOS one
-- that its list or its folder's keeps from being removed, on Windows one that
-- both do or that another program holds open without sharing its deletion, and
-- on POSIX another user's, though its group may write to it, unless root writes
-- it.  On Windows another user's is replaced, and is the user's then.  What is
-- no regular file is refused too.
--
-- The path is to be no link's, which is refused and not followed.
--
-- On Linux a list that is not a POSIX.1e one, as a file of an NFSv4 server
-- has, is neither kept nor noticed, and nor is any on a POSIX system that is
-- neither Linux nor macOS.
replaceFile :: FilePath -> ByteString -> ExceptT Text IO ()
replaceFile target bytes =
  -- An exception from elsewhere is let in only while the new file is filled,
  -- and the new file is removed then.  Before that it would leave the file
  -- there, and after the rename there is nothing left to undo.
  ExceptT . mask $ \restore -> runExceptT $
    within "opening file" (withThere target) $ \there ->
      within (maybe "opening file" (const "making a new file beside") there) (withNew there target) $ \new ->
        ExceptT (placing (restore (runExceptT (fill there new))) new)
  where
    placing filling new = do
      filled <- filling `onException` discardNew new
      placed <- either (pure . Left) (const (runExceptT (step "replacing" (placeNew new)))) filled
      placed <$ when (isLeft placed) (discardNew new)
    fill there new = do
      for_ there $ \old -> step "keeping the access of" (takeAccess old new)
      step "writing file" (writeNew new bytes)
    step :: Text -> IO a -> ExceptT Text IO a
    step doing action = ExceptT (first (failed doing) <$> try action)
    -- A step that runs the rest with what it opens, whose failures are the
    -- answer and not an exception.
    within doing with rest = step doing (with (runExceptT . rest)) >>= liftEither
    failed doing (failure :: IOException) = doing <> " \"" <> T.pack target <> "\": " <> T.pack (ioe_description failure)

-- | Run an action whose failure is not what the caller is told.
quietly :: IO () -> IO ()
quietly action = action `catch` \(_ :: IOException) -> pure ()

-- | A name for a new file, which says whose it is where a run was cut short.
-- It has none of the name of the file it is for, which may be as long as a
-- name can be.
newName :: IO FilePath
newName = (\number -> ".nova-nix-" <> showHex (number :: Word64) "") <$> randomIO

-- | What is said of a node that is a folder, a link, a device or a pipe.
notRegular :: IOException
notRegular = userError "Not a regular file"

-- | Run an action with what the new file is to be given of the file at the
-- path, or 'Nothing' where nothing is there.  It fails as opening the file to
-- write does, and changes nothing.
withThere :: FilePath -> (Maybe There -> IO a) -> IO a

-- | Run an action with a new file for the path.  In place of a file it is made
-- for its owner alone, whatever its folder gives each new file, and otherwise
-- as any other is.  An account that could open it now could read it from then
-- on, whatever access it is given later.
withNew :: Maybe There -> FilePath -> (New -> IO a) -> IO a

-- | Give a new file the access of the one there, so that no account can do
-- more with it than it could with that one.
--
-- On POSIX that is the owner, the group, the access control list and the
-- mode.  An owner that cannot be given is a failure, since the file would
-- change hands.  A group that cannot be given, as a user cannot give one it
-- is not in, is let go, and the mode is narrowed by what the change of group
-- could open ('otherGroupMode').  On Linux the list is let go with the group,
-- and the file is its owner's alone: the group bits that would narrow it are
-- the mask of the list, and what it leaves the group is not in them.
--
-- On Windows it is the access list, and a file with none, which every account
-- may change, leaves the new one its owner's alone.
takeAccess :: There -> New -> IO ()

-- | Write a new file's bytes, and have the system hand them to the disk.
-- Without that a power cut after the rename can leave the name with a file
-- whose bytes were never written.
writeNew :: New -> ByteString -> IO ()

-- | Rename a new file to the path it is for.
placeNew :: New -> IO ()

-- | Remove a new file that did not come to take a place.  The list it was
-- given, or that of its folder, may keep it from being removed, so it is let
-- go of that first.  On Windows a file made where none was keeps its folder's
-- list, and is removed by the right its handle has.
discardNew :: New -> IO ()

#if defined(mingw32_HOST_OS)

-- | The security descriptor of the file that is there.
type There = ByteString

-- | A new file: the path it is for, that path's folder and the file itself.
data New = New !FilePath !Node !Node

withThere target action =
  tryNodeAtAs (accessReadAttributes .|. accessReadControl .|. accessWriteData) target described >>= \found -> case found of
    Right security -> action (Just security)
    Left failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] -> action Nothing
      | otherwise -> failNode target failure
  where
    described file = do
      info <- nodeInfo target file
      link <- isLinkNode target file
      if link || niAttributes info .&. attributeDirectory /= 0 then ioError notRegular else nodeSecurity target file

withNew there target action = withFolder (takeDirectory target) $ \parent -> withDescriptor (make parent)
  where
    withDescriptor = maybe ($ nullPtr) (const withOwnerOnlyDescriptor) there
    make parent descriptor = do
      name <- newName
      made <- withCreatedNode parent name descriptor newAccess (action . New target parent)
      case made of
        Right outcome -> pure outcome
        Left failure@(_, code)
          | code == errorAlreadyExists -> make parent descriptor
          | otherwise -> failNode target failure
    -- The right to write the list is one that a share may refuse, and is
    -- asked for only where there is a list to give.
    newAccess = accessWriteData .|. accessDelete .|. accessReadAttributes .|. accessSynchronize .|. maybe 0 (const accessWriteDac) there

-- | Run an action with the folder at a path, each name of it taken as it is
-- written, as 'withThere' takes the file's.  One that is a link is the folder
-- it leads to.
withFolder :: FilePath -> (Node -> IO a) -> IO a
withFolder path action = opened path itself >>= maybe (canonicalizePath path >>= (`opened` action)) pure
  where
    opened folder use = tryNodeAtAs accessReadAttributes folder use >>= either (failNode folder) pure
    itself folder = isLinkNode path folder >>= \link -> if link then pure Nothing else Just <$> action folder

takeAccess there (New target _ file) =
  either (ioError . userError) (traverse_ (restoreNodeSecurity target file)) (keptList there)

writeNew (New target _ file@(Node handle)) bytes = writeNodeBytes target file bytes *> flushFileBuffers handle

placeNew (New target folder file) = tryReplaceNode target file folder (takeFileName target) >>= either (failNode target) pure

discardNew (New target _ file) =
  quietly (withOwnerOnlyDescriptor (setNodeSecurity target file)) *> quietly (deleteNode target file)

#else

-- | The file that is there, open to write.
type There = Fd

-- | A new file: the path it is for, its own, and its descriptor.
data New = New !FilePath !FilePath !Fd

withThere target = bracket open (traverse_ (quietly . closeFd))
  where
    open = (Just <$> (openFd target WriteOnly asItself >>= regular)) `catch` \failure -> if isAbsent failure then pure Nothing else throwIO failure
    -- By its number: a pipe with no reader fails as what does not exist, too.
    isAbsent failure = let Errno absent = eNOENT in ioe_errno failure == Just absent
    regular fd = do
      status <- getFdStatus fd `onException` closeFd fd
      if isRegularFile status then pure fd else closeFd fd *> ioError notRegular
    -- Neither a pipe with no reader nor a terminal is waited for.
    asItself = defaultFileFlags {nofollow = True, nonBlock = True, noctty = True, cloexec = True}

-- A failure to close the file, whose bytes the disk has, loses nothing.
withNew there target = bracket make (\(New _ _ fd) -> quietly (closeFd fd))
  where
    folder = takeDirectory target
    make = do
      path <- (folder </>) <$> newName
      made <- tryJust (guard . isAlreadyExistsError) (open path)
      either (const make) (pure . New target path) made
    open path = case there of
      Nothing -> openFd path WriteOnly defaultFileFlags {creat = Just stdFileMode, exclusive = True, nofollow = True, cloexec = True}
      Just _ -> withFilePath folder $ \inside -> withFilePath path $ \beside ->
        Fd <$> throwErrnoIfMinus1Retry "nn_access_list_new_file" (c_nn_access_list_new_file inside beside)

takeAccess old (New _ _ new) = do
  wanted <- getFdStatus old
  given <- getFdStatus new
  -- The owner and the group are first, since a change of either can clear
  -- bits of the mode.
  unless (fileOwner given == fileOwner wanted) $ setFdOwnerAndGroup new (fileOwner wanted) unchanged
  sameGroup <-
    if fileGroup given == fileGroup wanted
      then pure True
      else (True <$ setFdOwnerAndGroup new unchanged (fileGroup wanted)) `catch` \failure -> if notToBeGiven failure then pure False else throwIO failure
  masks <- (/= 0) <$> throwErrnoIfMinus1 "nn_access_list_masks" (c_nn_access_list_masks old)
  let mode = fromIntegral (fileMode wanted) .&. modeBits
      groupBits = if masks then MaskOfList else BitsOfGroup
      -- A list under a mode that lets the owner alone in says nothing.
      giveList
        | masks && not sameGroup = c_nn_access_list_clear new
        | otherwise = c_nn_access_list_copy old new
  throwErrnoIfMinus1_ "nn_access_list_copy" giveList
  setFdMode new (fromIntegral (if sameGroup then mode else otherGroupMode groupBits mode))
  where
    unchanged :: (Num a) => a
    unchanged = -1
    -- A group that a user namespace has no number for is an invalid one.
    notToBeGiven failure = isPermissionError failure || ioe_type failure == InvalidArgument

writeNew (New _ _ fd) bytes = writeWhole bytes *> fileSynchronise fd
  where
    writeWhole left = unless (BS.null left) $ do
      written <- fdWrite fd left
      writeWhole (BS.drop (fromIntegral written) left)

placeNew (New target path _) = rename path target

discardNew (New _ path fd) = quietly (throwErrnoIfMinus1_ "nn_access_list_let_remove" (c_nn_access_list_let_remove fd)) *> quietly (removeLink path)

foreign import ccall safe "nn_access_list.h nn_access_list_new_file"
  c_nn_access_list_new_file :: CString -> CString -> IO CInt

foreign import ccall unsafe "nn_access_list.h nn_access_list_masks"
  c_nn_access_list_masks :: Fd -> IO CInt

foreign import ccall unsafe "nn_access_list.h nn_access_list_copy"
  c_nn_access_list_copy :: Fd -> Fd -> IO CInt

foreign import ccall unsafe "nn_access_list.h nn_access_list_clear"
  c_nn_access_list_clear :: Fd -> IO CInt

foreign import ccall unsafe "nn_access_list.h nn_access_list_let_remove"
  c_nn_access_list_let_remove :: Fd -> IO CInt

-- | The bits of a mode below its file type.
modeBits :: Word32
modeBits = 0o7777

#endif

-- | What the group bits of a file's mode say.
data GroupBits
  = -- | What the file's group may do.
    BitsOfGroup
  | -- | The most any account or group that the file's access control list
    -- names may do, its own group among them.
    MaskOfList
  deriving (Eq, Show, Enum, Bounded)

-- | The mode of a file that takes the place of one of the mode given and has
-- another group, so that no account can do more with it.  Whoever is in the
-- new group was one of the others, and whoever was in the old group now is, so
-- both may do only what both could.  What a list leaves the group is not in
-- the mode, so then the owner alone keeps access.
otherGroupMode :: GroupBits -> Word32 -> Word32
otherGroupMode bits mode = case bits of
  BitsOfGroup -> owner .|. (shared `shiftL` groupShift) .|. shared
  MaskOfList -> owner
  where
    owner = mode .&. 0o700
    shared = (mode `shiftR` groupShift) .&. mode .&. 0o7
    groupShift = 3
