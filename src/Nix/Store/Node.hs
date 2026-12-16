-- | Filesystem nodes on Windows, opened once and read and changed through
-- their handles: the calls of @cbits\/nn_winfs.c@ that act on a node, with
-- the failures they raise.
--
-- A node is a file, a directory or a link, opened as itself: a link is
-- never followed, and an entry of a directory is opened by its name
-- relative to the directory's handle ('withEntryNode') and by no path, so
-- a walk below a root names no path to the system.  A node is opened for
-- exactly the access its use needs, with every share mode, so that a
-- node another process holds open is opened like any other.
--
-- Windows only: the module is built on Windows alone.
module Nix.Store.Node
  ( -- * Nodes
    Node (..),
    NodeInfo (..),
    Child (..),
    Volume (..),
    NodeOpening (..),
    FileLook (..),
    LastOpen (..),
    withNodeAt,
    withNodeAtAs,
    withNodeAtOpening,
    withChildNode,
    withChildNodeRead,
    withEntryNode,
    withNewFile,
    withFileLook,
    withWalkRoot,
    withWalkEntry,

    -- * Reading a node
    nodeInfo,
    nodeIdentity,
    nodeLinkParents,
    nodeVolume,
    nodeChildren,
    nodeSecurity,
    nodeBytes,
    nodeContents,
    isLinkNode,

    -- * Changing a node
    setNodeSecurity,
    setNodeReadOnly,
    setNodeWriteTime,
    writeNodeBytes,
    deleteNode,

    -- * Errors and rights
    NodeFailure,
    failNode,
    failedCall,
    nodeCall,
    errorAccessDenied,
    errorInvalidParameter,
    errorSharingViolation,
    isReparsePoint,
    isDirectory,
    accessReadControl,
    accessWriteDac,
    accessWriteOwner,
    accessReadAttributes,
    accessWriteAttributes,
    accessListDirectory,
    accessReadData,
    accessWriteData,
    accessDelete,
    accessSynchronize,
  )
where

import Control.Exception (bracket, finally)
import Control.Monad (unless, void, when)
import Data.Bits (toIntegralSized, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Data.Maybe (fromMaybe)
import Data.Word (Word32, Word64)
import Foreign.C.String (CString, CWString, peekCString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..), CWchar (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
import Nix.Store.Win32Path (win32FilePath)
import System.IO.Error (ioeSetFileName, modifyIOError)
import System.Win32.File (closeHandle, fILE_ATTRIBUTE_DIRECTORY, fILE_ATTRIBUTE_REPARSE_POINT)
import System.Win32.Types (ErrCode, HANDLE, failWith, localFree)

-- ---------------------------------------------------------------------------
-- Nodes
-- ---------------------------------------------------------------------------

-- | An open filesystem node, as nn_winfs opens one.
newtype Node = Node HANDLE

-- | An entry a directory lists: the file ID it is opened by where that is
-- wanted, whether it is a directory, and its name.
data Child = Child
  { childId :: !Word64,
    childIsDirectory :: !Bool,
    childName :: !FilePath
  }

-- | What a node's handle says of it: its attributes, the number of names
-- it has, and its file ID.
data NodeInfo = NodeInfo
  { niAttributes :: !Word32,
    niNames :: !Word32,
    niId :: !Word64
  }

-- | Which file system the volume a node is on has.
data Volume
  = NtfsVolume
  | -- | ReFS, which a Dev Drive is.
    ReFsVolume
  | OtherVolume

-- | A node call that failed: the call that was made, and the Win32 error it
-- gave.
type NodeFailure = (String, ErrCode)

-- | What opening a node to look at it came to: nothing has the name, another
-- process holds it open without sharing what the open asks for, access to it
-- is denied to the account that looks, a link on the way to it could not be
-- resolved, its drive is not one the system reports as fixed, or it was opened
-- and the action run on it gave this.
data NodeOpening a = NodeAbsent | NodeBusy | NodeDenied | NodeLinked | NodeNotLocal | NodeOpened a

-- | What opening a file to read its owner and list alone came to.  Neither
-- right takes part in sharing, so another process's hold on the file never
-- keeps it from being opened.
data FileLook a = FileAbsent | FileDenied | FileLooked a

-- | What a walk reads of the last entry it opens: its data, or nothing but its
-- owner and list.
data LastOpen = ReadsData | ReadsNothing

foreign import ccall unsafe "nn_winfs.h nn_node_open"
  c_nn_node_open :: CWString -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_open_access"
  c_nn_node_open_access :: CWString -> CULong -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_open_child"
  c_nn_node_open_child :: HANDLE -> CULLong -> CInt -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_open_child_read"
  c_nn_node_open_child_read :: HANDLE -> CULLong -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_entry"
  c_nn_node_entry :: HANDLE -> CWString -> CInt -> CULong -> Ptr () -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_info"
  c_nn_node_info :: HANDLE -> Ptr CULong -> Ptr CULong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_identity"
  c_nn_node_identity :: HANDLE -> Ptr CULLong -> Ptr CULLong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_link_parents"
  c_nn_node_link_parents :: HANDLE -> Ptr (Ptr CULLong) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_volume"
  c_nn_node_volume :: HANDLE -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_children"
  c_nn_node_children :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_security"
  c_nn_node_security :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_set_security"
  c_nn_node_set_security :: HANDLE -> Ptr () -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_is_link"
  c_nn_node_is_link :: HANDLE -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_walk_root"
  c_nn_walk_root :: CWchar -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_walk_entry"
  c_nn_walk_entry :: HANDLE -> CWString -> CInt -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_read"
  c_nn_node_read :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_delete"
  c_nn_node_delete :: HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_size"
  c_nn_node_size :: HANDLE -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_read_into"
  c_nn_node_read_into :: HANDLE -> Ptr () -> CULLong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_write"
  c_nn_node_write :: HANDLE -> Ptr () -> CULLong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_set_read_only"
  c_nn_node_set_read_only :: HANDLE -> CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_set_write_time"
  c_nn_node_set_write_time :: HANDLE -> CULLong -> Ptr CString -> IO ErrCode

-- | What @nn_node_entry@ does with an entry (@NN_ENTRY_OPEN@ and
-- @NN_ENTRY_CREATE@ of nn_winfs.h): open it, whichever it is, or make a
-- file, whose name the call refuses to take.
entryOpen, entryCreate :: CInt
entryOpen = 0
entryCreate = 2

-- | The call a node call named as having failed, or the fallback.
failedCall :: String -> Ptr CString -> IO String
failedCall fallback failedOut = fromMaybe fallback <$> (maybePeek peekCString =<< peek failedOut)

-- | Make a call on a node that answers an error code and names the call
-- that failed, and throw its failure naming the path of the node.
nodeCall :: FilePath -> String -> (Ptr CString -> IO ErrCode) -> IO ()
nodeCall path fallback call = alloca $ \failedOut -> do
  code <- call failedOut
  when (code /= 0) $ do
    called <- failedCall fallback failedOut
    failNode path (called, code)

-- | Throw the failure of a node call, naming the path of the node.
failNode :: FilePath -> NodeFailure -> IO a
failNode path (called, code) = modifyIOError (`ioeSetFileName` path) (failWith called code)

-- | Run an action on the node at the path, which is closed after it.
-- The node is opened to read its attributes, its owner and DACL, to write
-- both, and to list it where it is a directory.
withNodeAt :: FilePath -> (Node -> IO a) -> IO a
withNodeAt path = bracket open (\(Node handle) -> closeHandle handle)
  where
    open = do
      target <- win32FilePath path
      withCWString target $ \cTarget -> alloca $ \nodeOut -> do
        nodeCall path "nn_node_open" (c_nn_node_open cTarget nodeOut)
        Node <$> peek nodeOut

-- | Run an action on the node at the path, opened for exactly the access
-- given (winnt.h's rights, ORed), a link not followed, closed after it.
withNodeAtAs :: Word32 -> FilePath -> (Node -> IO a) -> IO a
withNodeAtAs access path = bracket open (\(Node handle) -> closeHandle handle)
  where
    open = do
      target <- win32FilePath path
      withCWString target $ \cTarget -> alloca $ \nodeOut -> do
        nodeCall path "nn_node_open_access" (c_nn_node_open_access cTarget (fromIntegral access) nodeOut)
        Node <$> peek nodeOut

-- | Close a node.
closeNode :: Node -> IO ()
closeNode (Node handle) = closeHandle handle

-- | Make a call that opens a node, which gives a handle where it succeeds,
-- and say which node it opened or, as the name of the call and its error
-- code, why it could not be: the name is the one the call gives, and the
-- one given where it gives none.
openedBy :: String -> (Ptr HANDLE -> Ptr CString -> IO ErrCode) -> IO (Either NodeFailure Node)
openedBy fallback call = alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- call nodeOut failedOut
  if code /= 0
    then (\called -> Left (called, code)) <$> failedCall fallback failedOut
    else Right . Node <$> peek nodeOut

-- | Run an action on the node at the path as 'withNodeAt' does, or say what
-- kept it from being opened ('NodeOpening'): nothing has the name, another
-- process holds it open without sharing it, or access to it is denied.  Any
-- other failure names the call and the path.
withNodeAtOpening :: FilePath -> (Node -> IO a) -> IO (NodeOpening a)
withNodeAtOpening path action = do
  target <- win32FilePath path
  withCWString target $ \cTarget -> withOpening path (openedBy "nn_node_open" (c_nn_node_open cTarget)) action

-- | Run an action on an entry of the directory whose node is given,
-- opened by its file ID with the rights a handover needs and closed after
-- the action; or say, as the name of the call and its error code, why it
-- could not be opened.
withChildNode :: Node -> Child -> (Node -> IO a) -> IO (Either NodeFailure a)
withChildNode = withChildOpened $ \parent child nodeOut failedOut ->
  c_nn_node_open_child parent (fromIntegral (childId child)) (if childIsDirectory child then 1 else 0) nodeOut failedOut

-- | 'withChildNode' with the rights to read the entry's attributes, owner and
-- DACL alone, which an account that may look at the entry holds.
withChildNodeRead :: Node -> Child -> (Node -> IO a) -> IO (Either NodeFailure a)
withChildNodeRead = withChildOpened $ \parent child nodeOut failedOut ->
  c_nn_node_open_child_read parent (fromIntegral (childId child)) nodeOut failedOut

-- | Run an action on an entry of the directory whose node is given, which the
-- call given opens (a function of nn_winfs that opens an entry by its file
-- ID), closed after the action; or say, as the name of the call and its error
-- code, why it could not be opened.
withChildOpened :: (HANDLE -> Child -> Ptr HANDLE -> Ptr CString -> IO ErrCode) -> Node -> Child -> (Node -> IO a) -> IO (Either NodeFailure a)
withChildOpened open (Node parent) child action =
  bracket (openedBy "nn_node_open_child" (open parent child)) (either (const (pure ())) closeNode) (either (pure . Left) (fmap Right . action))

-- | Run an action on the entry called name of the directory whose node is
-- given, opened by that name relative to the directory's handle, a link
-- not followed, for exactly the access given,
-- and closed after the action; or say, as the name of the call and its
-- error code, why it could not be opened.  A name that is a path or names
-- a stream is refused.
withEntryNode :: Node -> FilePath -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withEntryNode (Node parent) name access action =
  withCWString name $ \cName -> alloca $ \nodeOut -> alloca $ \failedOut -> do
    code <- c_nn_node_entry parent cName entryOpen (fromIntegral access) nullPtr nodeOut failedOut
    if code /= 0
      then do
        called <- failedCall "nn_node_entry" failedOut
        pure (Left (called, code))
      else do
        handle <- peek nodeOut
        Right <$> (action (Node handle) `finally` closeHandle handle)

-- | Make the file called name in the directory whose node is given, with
-- the security descriptor given from its first moment, or the DACL the
-- directory passes down where it is null, opened for exactly the access
-- given, and run an action on it, closing it after.  A name that is taken
-- fails, as the name of a file that exists, and nothing is opened or
-- replaced in its place.
withNewFile :: FilePath -> Node -> FilePath -> Ptr () -> Word32 -> (Node -> IO a) -> IO a
withNewFile directory (Node parent) name descriptor access action = do
  opened <- withCWString name $ \cName -> alloca $ \nodeOut -> alloca $ \failedOut -> do
    code <- c_nn_node_entry parent cName entryCreate (fromIntegral access) descriptor nodeOut failedOut
    if code /= 0
      then do
        called <- failedCall "nn_node_entry" failedOut
        pure (Left (called, code))
      else Right <$> peek nodeOut
  case opened of
    Left failure -> failNode (directory <> "\\" <> name) failure
    Right handle -> action (Node handle) `finally` closeHandle handle

-- ---------------------------------------------------------------------------
-- Opening a node to look at it
-- ---------------------------------------------------------------------------

-- | Run an action on the file called name of the folder whose node is given,
-- which is opened by that name alone, as a walk opens an entry whose data it
-- does not read, a link as itself, and closed after the action.  The path is
-- for what a failure names.  Any failure to open it but those 'FileLook' says
-- names the call and the path.
withFileLook :: FilePath -> Node -> FilePath -> (Node -> IO a) -> IO (FileLook a)
withFileLook path folder name action =
  bracket (openWalkEntry folder name ReadsNothing) (either (const (pure ())) closeNode) (either refused (fmap FileLooked . action))
  where
    refused failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] = pure FileAbsent
      | code == errorAccessDenied = pure FileDenied
      | otherwise = failNode path failure

-- | Run an action on the node an open gave, closed after it, or say why the
-- open failed where 'NodeOpening' has the answer; the open's other failures
-- are thrown naming the call and the path.
withOpening :: FilePath -> IO (Either NodeFailure Node) -> (Node -> IO a) -> IO (NodeOpening a)
withOpening path open action = bracket open (either (const (pure ())) closeNode) (either refused (fmap NodeOpened . action))
  where
    refused failure@(_, code)
      | code `elem` [errorFileNotFound, errorPathNotFound] = pure NodeAbsent
      | code == errorSharingViolation = pure NodeBusy
      | code == errorAccessDenied = pure NodeDenied
      | code == errorCantResolveFilename = pure NodeLinked
      | code == errorInvalidDrive = pure NodeNotLocal
      | otherwise = failNode path failure

-- | Run an action on the root of the drive with the letter given, opened as a
-- walk opens it (@nn_walk_root@), and closed after it.  A letter that is no
-- wide character is no drive's.
withWalkRoot :: Char -> (Node -> IO a) -> IO (NodeOpening a)
withWalkRoot letter action = case toIntegralSized (fromEnum letter) of
  Nothing -> pure NodeNotLocal
  Just wide -> withOpening [letter, ':', '\\'] (openedBy "nn_walk_root" (c_nn_walk_root wide)) action

-- | Open the entry called name of the folder whose node is given
-- (@nn_walk_entry@), for the access the last open says: the node, or the call
-- that failed and its error code.
openWalkEntry :: Node -> FilePath -> LastOpen -> IO (Either NodeFailure Node)
openWalkEntry (Node parent) name reach =
  withCWString name $ \cName -> openedBy "nn_walk_entry" (c_nn_walk_entry parent cName readFlag)
  where
    readFlag = case reach of
      ReadsData -> 1
      ReadsNothing -> 0

-- | Run an action on the entry called name of the folder whose node is given,
-- opened as a walk opens it ('openWalkEntry'), and closed after it.
withWalkEntry :: Node -> FilePath -> LastOpen -> (Node -> IO a) -> IO (NodeOpening a)
withWalkEntry folder name reach = withOpening name (openWalkEntry folder name reach)

-- ---------------------------------------------------------------------------
-- Reading a node
-- ---------------------------------------------------------------------------

-- | A node's attributes, the number of names it has and its file ID.
nodeInfo :: FilePath -> Node -> IO NodeInfo
nodeInfo path (Node handle) = alloca $ \attributesOut -> alloca $ \namesOut -> alloca $ \idOut -> do
  nodeCall path "nn_node_info" (c_nn_node_info handle attributesOut namesOut idOut)
  NodeInfo <$> (fromIntegral <$> peek attributesOut) <*> (fromIntegral <$> peek namesOut) <*> (fromIntegral <$> peek idOut)

-- | The identity of the file a node is: its volume's serial number and its
-- 128-bit file ID in two halves, which together tell it from every other
-- file for as long as it exists.
nodeIdentity :: FilePath -> Node -> IO (Word64, Word64, Word64)
nodeIdentity path (Node handle) = alloca $ \volumeOut -> alloca $ \lowOut -> alloca $ \highOut -> do
  nodeCall path "nn_node_identity" (c_nn_node_identity handle volumeOut lowOut highOut)
  (,,) <$> (fromIntegral <$> peek volumeOut) <*> (fromIntegral <$> peek lowOut) <*> (fromIntegral <$> peek highOut)

-- | The file reference number of the directory that holds each name of
-- the node's file.
nodeLinkParents :: FilePath -> Node -> IO [Word64]
nodeLinkParents path (Node handle) = alloca $ \parentsOut -> alloca $ \countOut -> do
  nodeCall path "nn_node_link_parents" (c_nn_node_link_parents handle parentsOut countOut)
  count <- fromIntegral <$> peek countOut
  bracket (peek parentsOut) (void . localFree) $ \parents -> map fromIntegral <$> peekArray count parents

-- | Which file system the volume a node is on has.
nodeVolume :: FilePath -> Node -> IO Volume
nodeVolume path (Node handle) = alloca $ \kindOut -> do
  nodeCall path "nn_node_volume" (c_nn_node_volume handle kindOut)
  volumeOf <$> peek kindOut

-- | The file system nn_node_volume's answer stands for.
volumeOf :: CInt -> Volume
volumeOf kind
  | kind == volumeNtfs = NtfsVolume
  | kind == volumeReFs = ReFsVolume
  | otherwise = OtherVolume

-- | What nn_node_volume answers for NTFS and for ReFS.
volumeNtfs, volumeReFs :: CInt
volumeNtfs = 0
volumeReFs = 1

-- | The entries of a directory's node, other than the directory and its
-- parent.
nodeChildren :: FilePath -> Node -> IO [Child]
nodeChildren path (Node handle) = alloca $ \listOut -> alloca $ \bytesOut -> do
  nodeCall path "nn_node_children" (c_nn_node_children handle listOut bytesOut)
  size <- fromIntegral <$> peek bytesOut
  bracket (peek listOut) (\list -> unless (list == nullPtr) (void (localFree list))) $ \list ->
    if list == nullPtr then pure [] else childrenIn list size

-- | The entries in a block nn_node_children made: each a 64-bit file ID,
-- the attributes and the name's length in wide characters as 32 bits
-- each, and the name, padded to a multiple of 'childRecordAlignment'
-- bytes.
childrenIn :: Ptr () -> Int -> IO [Child]
childrenIn block size = go 0
  where
    go offset
      | offset + childRecordHeaderBytes > size = pure []
      | otherwise = do
          identifier <- peekByteOff block offset :: IO Word64
          attributes <- peekByteOff block (offset + childAttributesOffset) :: IO Word32
          chars <- fromIntegral <$> (peekByteOff block (offset + childNameLengthOffset) :: IO Word32)
          name <- peekCWStringLen (castPtr (block `plusPtr` (offset + childRecordHeaderBytes)), chars)
          rest <- go (offset + paddedSize (childRecordHeaderBytes + chars * wideCharBytes))
          pure (Child identifier (isDirectory attributes) name : rest)
    paddedSize bytes = (bytes + childRecordAlignment - 1) `div` childRecordAlignment * childRecordAlignment

-- | The layout of an entry nn_node_children writes, in bytes: where the
-- attributes and the name's length are, where the name starts, and the
-- multiple of bytes each entry is padded to.
childAttributesOffset, childNameLengthOffset, childRecordHeaderBytes, childRecordAlignment :: Int
childAttributesOffset = 8
childNameLengthOffset = 12
childRecordHeaderBytes = 16
childRecordAlignment = 8

-- | The size of a wide character, a UTF-16 unit, in bytes.
wideCharBytes :: Int
wideCharBytes = 2

-- | A node's owner and DACL.
nodeSecurity :: FilePath -> Node -> IO ByteString
nodeSecurity path (Node handle) = alloca $ \descriptorOut -> alloca $ \lengthOut -> do
  nodeCall path "nn_node_security" (c_nn_node_security handle descriptorOut lengthOut)
  bracket (peek descriptorOut) (void . localFree) $ \descriptor -> do
    size <- peek lengthOut
    BS.packCStringLen (castPtr descriptor, fromIntegral size)

-- | All the bytes of a file's data, read from its start through a node
-- opened to read in order ('accessSynchronize' with 'accessReadData').
nodeBytes :: FilePath -> Node -> IO ByteString
nodeBytes path (Node handle) = do
  size <- alloca $ \sizeOut -> do
    nodeCall path "nn_node_size" (c_nn_node_size handle sizeOut)
    peek sizeOut
  capacity <- maybe (ioError (tooLarge path)) pure (toIntegralSized size)
  BSI.createUptoN capacity $ \buffer -> alloca $ \gotOut -> do
    nodeCall path "nn_node_read_into" (c_nn_node_read_into handle (castPtr buffer) (fromIntegral capacity) gotOut)
    fromIntegral <$> peek gotOut
  where
    tooLarge file = userError (file <> " is too large to read into memory")

-- | The whole of the file a node was opened to read data from, as a walk that
-- 'ReadsData' opens its last entry.
nodeContents :: FilePath -> Node -> IO ByteString
nodeContents path (Node handle) = alloca $ \bytesOut -> alloca $ \lengthOut -> do
  nodeCall path "nn_node_read" (c_nn_node_read handle bytesOut lengthOut)
  bracket (peek bytesOut) (void . localFree) $ \bytes -> do
    size <- peek lengthOut
    BS.packCStringLen (castPtr bytes, fromIntegral size)

-- | Whether a node is a link, which names another place and is never
-- followed: a reparse point of a kind that does.
isLinkNode :: FilePath -> Node -> IO Bool
isLinkNode path (Node handle) = alloca $ \linkOut -> do
  nodeCall path "nn_node_is_link" (c_nn_node_is_link handle linkOut)
  (/= 0) <$> peek linkOut

-- ---------------------------------------------------------------------------
-- Changing a node
-- ---------------------------------------------------------------------------

-- | Give a node the DACL, protected, and the owner of a security
-- descriptor.  Nothing is passed on to the node's children.
setNodeSecurity :: FilePath -> Node -> Ptr () -> IO ()
setNodeSecurity path (Node handle) descriptor =
  nodeCall path "nn_node_set_security" (c_nn_node_set_security handle descriptor)

-- | Set or clear a node's read-only attribute, through a node opened with
-- 'accessReadAttributes' and 'accessWriteAttributes'.
setNodeReadOnly :: FilePath -> Node -> Bool -> IO ()
setNodeReadOnly path (Node handle) readOnly =
  nodeCall path "nn_node_set_read_only" (c_nn_node_set_read_only handle (if readOnly then 1 else 0))

-- | Set a node's modification time, as a Windows file time, through a node
-- opened with 'accessWriteAttributes'.
setNodeWriteTime :: FilePath -> Node -> Word64 -> IO ()
setNodeWriteTime path (Node handle) ticks =
  nodeCall path "nn_node_set_write_time" (c_nn_node_set_write_time handle (fromIntegral ticks))

-- | Make a file hold the bytes given and nothing else, through a node
-- opened to write in order ('accessSynchronize' with 'accessWriteData').
writeNodeBytes :: FilePath -> Node -> ByteString -> IO ()
writeNodeBytes path (Node handle) bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(buffer, size) ->
    nodeCall path "nn_node_write" (c_nn_node_write handle (castPtr buffer) (fromIntegral size))

-- | Delete a node, opened with 'accessDelete', as a POSIX unlink does: a
-- link is deleted as itself, a read-only node as it is, and a directory
-- only when it is empty.
deleteNode :: FilePath -> Node -> IO ()
deleteNode path (Node handle) = nodeCall path "nn_node_delete" (c_nn_node_delete handle)

-- ---------------------------------------------------------------------------
-- Errors and rights
-- ---------------------------------------------------------------------------

-- | @ERROR_ACCESS_DENIED@ and @ERROR_INVALID_PARAMETER@ (winerror.h).  The
-- second is what opening an entry by its file ID answers for an ID no file
-- has any more.
errorAccessDenied, errorInvalidParameter :: ErrCode
errorAccessDenied = 5
errorInvalidParameter = 87

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_PATH_NOT_FOUND@ (winerror.h): what an
-- open answers for a name nothing has and for a folder on the way that
-- nothing has.
errorFileNotFound, errorPathNotFound :: ErrCode
errorFileNotFound = 2
errorPathNotFound = 3

-- | @ERROR_SHARING_VIOLATION@ (winerror.h): another process has the file
-- open without sharing the access asked for.
errorSharingViolation :: ErrCode
errorSharingViolation = 32

-- | @ERROR_CANT_RESOLVE_FILENAME@ (winerror.h), what an open by a path
-- answers where it cannot resolve a link on the way, and
-- @ERROR_INVALID_DRIVE@, what a walk's open of a drive's root answers for a
-- drive the system does not report as fixed.
errorCantResolveFilename, errorInvalidDrive :: ErrCode
errorCantResolveFilename = 1921
errorInvalidDrive = 15

-- | Whether attributes (winnt.h) are those of a reparse point: a symbolic
-- link, a junction, a mount point or any other, none of which a walk
-- enters.
isReparsePoint :: Word32 -> Bool
isReparsePoint attributes = attributes .&. fILE_ATTRIBUTE_REPARSE_POINT /= 0

-- | Whether attributes (winnt.h) are those of a directory, a link to one
-- included.
isDirectory :: Word32 -> Bool
isDirectory attributes = attributes .&. fILE_ATTRIBUTE_DIRECTORY /= 0

-- | The rights a node is opened for (winnt.h): reading its security
-- descriptor, changing its DACL and its owner, reading and changing its
-- attributes, listing a directory (and reading a file's data, which is the
-- same bit), writing a file's data, deleting it, and waiting on its handle,
-- which reading and writing in order needs.
accessReadControl, accessWriteDac, accessWriteOwner, accessReadAttributes, accessWriteAttributes, accessListDirectory, accessReadData, accessWriteData, accessDelete, accessSynchronize :: Word32
accessReadControl = 0x20000
accessWriteDac = 0x40000
accessWriteOwner = 0x80000
accessReadAttributes = 0x80
accessWriteAttributes = 0x100
accessListDirectory = 0x1
accessReadData = 0x1
accessWriteData = 0x2
accessDelete = 0x10000
accessSynchronize = 0x100000
