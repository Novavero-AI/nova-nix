-- | Filesystem nodes on Windows, opened once and read and changed through
-- their handles: the calls of @cbits\/nn_winfs.c@ that act on a node, with
-- the failures they raise.
--
-- A node is a file, a directory or a link, opened as itself: a link is
-- never followed, and an entry of a directory is opened by its name
-- relative to the directory's handle ('withEntryNode') and by no path, so
-- a walk below a root names no path to the system.  A node is opened for
-- exactly the access its use needs, and for no more: an open by name adds
-- nothing to the access it is given, as @CreateFileW@ does, so a node that
-- is to be asked for its attributes is opened with 'accessReadAttributes'.
-- Every share mode is given, so that a node another process holds open is
-- opened like any other, and every open completes at once where the node
-- is oplocked.
--
-- A call that changes or reads a node (deleting it, renaming it, reading
-- its bytes, writing them, stripping its streams, setting its security)
-- can still wait for another process to acknowledge the break of an oplock
-- it holds on the node, and the system sets no limit to that wait; which of
-- these calls do depends on the oplock's level and on the call.  The C
-- layer gives each system call that can wait
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds', cancels it after that, and
-- answers 'Nix.Store.TreeWalk.heldOpenStatus', which fails here as
-- 'Nix.Store.TreeWalk.heldOpenError', naming the node: the failure is the
-- same whether or not the calling thread masks asynchronous exceptions.  A
-- call that completes in spite of the cancel is a success.  A call cut off
-- may have changed the node in part, and a write leaves the bytes of the
-- chunks before it.
--
-- Windows only: the module is built on Windows alone.
module Nix.Store.Node
  ( -- * Nodes
    Node (..),
    NodeInfo (..),
    attributeReadOnly,
    Child (..),
    childIsDirectory,
    Volume (..),
    NodeOpening (..),
    FileLook (..),
    LastOpen (..),
    withNodeAt,
    withNodeAtAs,
    tryNodeAtAs,
    withNodeToMove,
    withNodeAtOpening,
    openNodeAs,
    closeNode,
    withChildNode,
    withChildNodeRead,
    withEntryNode,
    withDurableEntry,
    withCreatedNode,
    withNewDurableFile,
    withCreatedDirectory,
    withNewFile,
    withFileLook,
    withWalkRoot,
    withWalkEntry,
    withReopenedNode,

    -- * Reading a node
    nodeInfo,
    nodeIdentity,
    nodeSize,
    nodeLinkParents,
    nodeVolume,
    nodeFinalPath,
    nodeChildren,
    nodeSecurity,
    nodeBytes,
    nodeBytesWithin,
    nodeContents,
    isLinkNode,
    nodeLinkTarget,
    tryNodeLinkTarget,
    nodeHasStream,
    nodeCaseSensitivity,

    -- * Changing a node
    setNodeSecurity,
    restoreNodeSecurity,
    setNodeTreeDacl,
    setNodeCaseSensitivity,
    ReadOnlyAttribute (..),
    setNodeReadOnly,
    setNodeWriteTime,
    writeNodeBytes,
    deleteNode,
    renameNode,
    renameNewNode,
    tryRenameNode,
    tryReplaceNode,
    linkNode,
    KeptStream (..),
    stripNode,
    nodeMakeStream,
    copyNodeData,

    -- * Errors and rights
    NodeFailure,
    failNode,
    failedCall,
    nodeCall,
    errorAccessDenied,
    errorInvalidParameter,
    errorAlreadyExists,
    errorTooManyLinks,
    errorDiskFull,
    errorSharingViolation,
    errorReparseTagInvalid,
    accessReadControl,
    accessWriteDac,
    accessWriteOwner,
    accessReadAttributes,
    accessWriteAttributes,
    accessReadEa,
    accessWriteEa,
    accessListDirectory,
    accessReadData,
    accessWriteData,
    accessDelete,
    accessSynchronize,
  )
where

import Control.Exception (bracket, onException, throwIO)
import Control.Monad (unless, void, when)
import Data.Bits (toIntegralSized, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Unsafe as BSU
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Traversable (for)
import Data.Word (Word32, Word64)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..), CWchar (..))
import Foreign.Marshal.Alloc (alloca, allocaBytesAligned)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (copyBytes, maybePeek)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
import Nix.Store.CaseSensitive (CaseSensitivity (..))
import Nix.Store.TreeWalk (attributeDirectory, heldOpenOfStatus, posixSemanticsUnsupported)
import Nix.Store.Win32Path (win32FilePath, win32LiteralPath)
import System.IO.Error (ioeSetFileName, modifyIOError)
import System.Win32.File (closeHandle)
import System.Win32.Types (ErrCode, HANDLE, failWith, localFree)

-- ---------------------------------------------------------------------------
-- Nodes
-- ---------------------------------------------------------------------------

-- | An open filesystem node, as nn_winfs opens one.
newtype Node = Node HANDLE

-- | An entry a directory lists: the file ID it is opened by where that is
-- wanted, its attributes as the listing gives them, and its name.
data Child = Child
  { childId :: !Word64,
    childAttributes :: !Word32,
    childName :: !FilePath
  }

-- | Whether the listing gives an entry as a directory, a link to one
-- included.
childIsDirectory :: Child -> Bool
childIsDirectory child = childAttributes child .&. attributeDirectory /= 0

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
  | -- | A share of a file server, whatever file system the server has.
    RemoteVolume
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

-- Every call is a @safe@ foreign call, so that a call that waits on the
-- system (an open of a node on a file server, say) does not stop the
-- service's other threads.
foreign import ccall safe "nn_winfs.h nn_node_open"
  c_nn_node_open :: CWString -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_open_access"
  c_nn_node_open_access :: CWString -> CULong -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_open_to_move"
  c_nn_node_open_to_move :: CWString -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_open_child"
  c_nn_node_open_child :: HANDLE -> CULLong -> CInt -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_open_child_read"
  c_nn_node_open_child_read :: HANDLE -> CULLong -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_entry"
  c_nn_node_entry :: HANDLE -> CWString -> CInt -> CULong -> Ptr () -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_info"
  c_nn_node_info :: HANDLE -> Ptr CULong -> Ptr CULong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_identity"
  c_nn_node_identity :: HANDLE -> Ptr CULLong -> Ptr CULLong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_link_parents"
  c_nn_node_link_parents :: HANDLE -> Ptr (Ptr CULLong) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_volume"
  c_nn_node_volume :: HANDLE -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_final_path"
  c_nn_node_final_path :: HANDLE -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_children"
  c_nn_node_children :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_security"
  c_nn_node_security :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_set_security"
  c_nn_node_set_security :: HANDLE -> Ptr () -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_restore_security"
  c_nn_node_restore_security :: HANDLE -> Ptr () -> CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_set_tree_dacl"
  c_nn_node_set_tree_dacl :: HANDLE -> Ptr () -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_is_link"
  c_nn_node_is_link :: HANDLE -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_walk_root"
  c_nn_walk_root :: CWchar -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_walk_entry"
  c_nn_walk_entry :: HANDLE -> CWString -> CInt -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_read"
  c_nn_node_read :: HANDLE -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_delete"
  c_nn_node_delete :: HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_delete_plain"
  c_nn_node_delete_plain :: HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_rename"
  c_nn_node_rename :: HANDLE -> HANDLE -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_rename_plain"
  c_nn_node_rename_plain :: HANDLE -> HANDLE -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_rename_new"
  c_nn_node_rename_new :: HANDLE -> HANDLE -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_link"
  c_nn_node_link :: HANDLE -> HANDLE -> CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_strip"
  c_nn_node_strip :: HANDLE -> CWString -> Ptr () -> CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_reopen"
  c_nn_node_reopen :: HANDLE -> CULong -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_size"
  c_nn_node_size :: HANDLE -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_read_into"
  c_nn_node_read_into :: HANDLE -> Ptr () -> CULLong -> Ptr CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_write"
  c_nn_node_write :: HANDLE -> Ptr () -> CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_copy_data"
  c_nn_node_copy_data :: HANDLE -> HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_reparse_target"
  c_nn_node_reparse_target :: HANDLE -> Ptr (Ptr CWchar) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_has_stream"
  c_nn_node_has_stream :: HANDLE -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_make_stream"
  c_nn_node_make_stream :: HANDLE -> CWString -> Ptr () -> CULLong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_case_sensitive"
  c_nn_node_case_sensitive :: HANDLE -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_set_case_sensitive"
  c_nn_node_set_case_sensitive :: HANDLE -> CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_set_read_only"
  c_nn_node_set_read_only :: HANDLE -> CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_node_set_write_time"
  c_nn_node_set_write_time :: HANDLE -> CULLong -> Ptr CString -> IO ErrCode

-- | What @nn_node_entry@ does with an entry (@NN_ENTRY_OPEN@,
-- @NN_ENTRY_EXACT_CASE@, @NN_ENTRY_CREATE@ and @NN_ENTRY_CREATE_DIRECTORY@
-- of nn_winfs.h): open it, whichever it is, without asking for a
-- case-insensitive lookup of its name, or make a file or a directory,
-- whose name the call refuses to take.  Whether an open without that
-- request matches the name exactly is the directory's to say: it does
-- where its case-sensitivity flag is set.
entryOpen, entryCreate, entryCreateDirectory :: CInt
entryOpen = 0x100
entryCreate = 2
entryCreateDirectory = 3

-- | What is added to one of these (@NN_ENTRY_WRITE_THROUGH@) for a handle by
-- which NTFS puts each change on the disk before the call that makes it
-- returns.
entryWriteThrough :: CInt
entryWriteThrough = 0x200

-- | The call a node call named as having failed, or the fallback.
failedCall :: String -> Ptr CString -> IO String
failedCall fallback failedOut = fromMaybe fallback <$> (maybePeek peekCString =<< peek failedOut)

-- | Make a call on a node that answers an error code and names the call
-- that failed, and say how it failed, if it did.
nodeAttempt :: String -> (Ptr CString -> IO ErrCode) -> IO (Either NodeFailure ())
nodeAttempt fallback call = alloca $ \failedOut -> do
  code <- call failedOut
  if code == 0
    then pure (Right ())
    else do
      called <- failedCall fallback failedOut
      pure (Left (called, code))

-- | Make a call on a node that answers an error code and names the call
-- that failed, and throw its failure naming the path of the node.
nodeCall :: FilePath -> String -> (Ptr CString -> IO ErrCode) -> IO ()
nodeCall path fallback call = nodeAttempt fallback call >>= either (failNode path) pure

-- | Throw the failure of a node call, naming the path of the node: the
-- node held open where the C layer gave up on the call
-- ('heldOpenOfStatus'), the system's error otherwise.
failNode :: FilePath -> NodeFailure -> IO a
failNode path (called, code) = maybe (modifyIOError (`ioeSetFileName` path) (failWith called code)) throwIO (heldOpenOfStatus path code)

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
withNodeAtAs access path = bracket (openNodeAs access path) closeNode

-- | 'withNodeAtAs' for a caller that goes by the system's own error: a node
-- that cannot be opened gives the failure of the open, which 'failNode'
-- throws.  Each name of an absolute path is taken as it is written
-- ('win32LiteralPath').  An 'IOError' tells less, since GHC gives a drive
-- that cannot be read the error number of a refused access, and a file
-- server that is down that of an absent file.
tryNodeAtAs :: Word32 -> FilePath -> (Node -> IO a) -> IO (Either NodeFailure a)
tryNodeAtAs access path = withOpened $ do
  target <- win32LiteralPath path
  withCWString target $ \cTarget -> openedBy "nn_node_open_access" (c_nn_node_open_access cTarget (fromIntegral access))

-- | Run an action on the node at the path, a link not followed, opened to
-- be renamed ('renameNode') and for nothing else, closed after it.  It is
-- opened for the right to delete it, with the handle of synchronous I/O;
-- where the node's own access list refuses that, it is opened for the right
-- to delete it alone, which the node's directory grants where it lets the
-- caller delete what it holds, whatever that list says, and which is not
-- made for synchronous I/O.  So a tree whose top node a build account made
-- with a list that grants the service nothing is moved aside all the same.
-- A rename on either handle waits for the holder of an oplock on the node
-- for no longer than the bound of 'Nix.Store.TreeWalk.heldNodeWaitSeconds':
-- the watchdog cancels the call on a handle that is not made for
-- synchronous I/O as it does on one that is.
withNodeToMove :: FilePath -> (Node -> IO a) -> IO a
withNodeToMove path = bracket open closeNode
  where
    open = do
      target <- win32FilePath path
      withCWString target $ \cTarget -> alloca $ \nodeOut -> do
        synchronous <- nodeAttempt "nn_node_open_access" (c_nn_node_open_access cTarget (fromIntegral accessDelete) nodeOut)
        case synchronous of
          Right () -> Node <$> peek nodeOut
          Left (_, code)
            | code == errorAccessDenied -> do
                nodeCall path "nn_node_open_to_move" (c_nn_node_open_to_move cTarget nodeOut)
                Node <$> peek nodeOut
          Left failure -> failNode path failure

-- | Open the node at the path for exactly the access given, a link not
-- followed, for the caller to close ('closeNode').  The last name of the
-- path is the node's own: a link there is opened as the link.
openNodeAs :: Word32 -> FilePath -> IO Node
openNodeAs access path = do
  target <- win32FilePath path
  withCWString target $ \cTarget -> alloca $ \nodeOut -> do
    nodeCall path "nn_node_open_access" (c_nn_node_open_access cTarget (fromIntegral access) nodeOut)
    Node <$> peek nodeOut

-- | Close a node.
closeNode :: Node -> IO ()
closeNode (Node handle) = closeHandle handle

-- | Run an action on an open node that may have failed to open, closing the
-- node after the action, however it ends, and the opening is protected
-- from an exception as the action is.
withOpened :: IO (Either NodeFailure Node) -> (Node -> IO a) -> IO (Either NodeFailure a)
withOpened open action = bracket open (either (const (pure ())) closeNode) (traverse action)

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
withChildNode parent child = withOpened (openChild byRights parent child)
  where
    byRights handle entry = c_nn_node_open_child handle (fromIntegral (childId entry)) (if childIsDirectory entry then 1 else 0)

-- | 'withChildNode' with the rights to read the entry's attributes, owner and
-- DACL alone, which an account that may look at the entry holds.
withChildNodeRead :: Node -> Child -> (Node -> IO a) -> IO (Either NodeFailure a)
withChildNodeRead parent child = withOpened (openChild readOnly parent child)
  where
    readOnly handle entry = c_nn_node_open_child_read handle (fromIntegral (childId entry))

-- | Open an entry of a directory by its file ID with the call given, which
-- is one of nn_winfs's calls that does so; or say why it could not be.
openChild :: (HANDLE -> Child -> Ptr HANDLE -> Ptr CString -> IO ErrCode) -> Node -> Child -> IO (Either NodeFailure Node)
openChild open (Node parent) child = openedBy "nn_node_open_child" (open parent child)

-- | Open the entry called name of a directory by that name, relative to
-- the directory's handle, a link not followed, for exactly the access
-- given, with the call's mode ('entryOpen', 'entryCreate' or
-- 'entryCreateDirectory') and, for an entry made, its security descriptor;
-- or say why it could not be.
openEntry :: Node -> FilePath -> CInt -> Word32 -> Ptr () -> IO (Either NodeFailure Node)
openEntry (Node parent) name mode access descriptor =
  withCWString name $ \cName ->
    openedBy "nn_node_entry" (c_nn_node_entry parent cName mode (fromIntegral access) descriptor)

-- | Run an action on the entry called name of the directory whose node is
-- given, opened by that name relative to the directory's handle, with no
-- case-insensitive lookup asked for ('entryOpen'), a link not followed, for
-- exactly the access given, and closed after the action; or say, as the name
-- of the call and its error code, why it could not be opened.  A name that is
-- a path or names a stream is refused.
withEntryNode :: Node -> FilePath -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withEntryNode parent name access = withOpened (openEntry parent name entryOpen access nullPtr)

-- | 'withEntryNode', through a handle by which NTFS puts each change on the
-- disk before the call that makes it returns: a rename, a link and a
-- deletion as well as bytes.
withDurableEntry :: Node -> FilePath -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withDurableEntry parent name access = withOpened (openEntry parent name (entryOpen .|. entryWriteThrough) access nullPtr)

-- | 'withCreatedNode' with the access list the directory passes down, through
-- a handle such as 'withDurableEntry' opens.
withNewDurableFile :: Node -> FilePath -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withNewDurableFile parent name access = withOpened (openEntry parent name (entryCreate .|. entryWriteThrough) access nullPtr)

-- | Make the file called name in the directory whose node is given, with
-- the security descriptor given from its first moment, or the DACL the
-- directory passes down where it is null, opened for exactly the access
-- given, and run an action on it, closing it after; or say, as the name
-- of the call and its error code, why it could not be made.  A name that
-- is taken fails, with 'errorAlreadyExists', and nothing is opened or
-- replaced in its place.
withCreatedNode :: Node -> FilePath -> Ptr () -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withCreatedNode parent name descriptor access = withOpened (openEntry parent name entryCreate access descriptor)

-- | Make the directory called name in the directory whose node is given, by
-- one call that gives it the security descriptor given (the access list the
-- directory passes down, where the descriptor is null) from its first
-- moment, open it for exactly the access given, run an action on it and
-- close it after.  The node the action is given is a parent in turn: a
-- directory made in it is made through it and by no path.  A directory that
-- cannot be made is reported as the name of the call and its error code, and
-- the action is not run.  A name that is taken, by an entry of any kind, a
-- link included, fails with 'errorAlreadyExists', and nothing is opened,
-- replaced or made through the entry.
withCreatedDirectory :: Node -> FilePath -> Ptr () -> Word32 -> (Node -> IO a) -> IO (Either NodeFailure a)
withCreatedDirectory parent name descriptor access = withOpened (openEntry parent name entryCreateDirectory access descriptor)

-- | 'withCreatedNode', where a failure to make the file is thrown naming
-- the file, whose directory's path is given.
withNewFile :: FilePath -> Node -> FilePath -> Ptr () -> Word32 -> (Node -> IO a) -> IO a
withNewFile directory parent name descriptor access action =
  withCreatedNode parent name descriptor access action >>= either (failNode (directory <> "\\" <> name)) pure

-- | Run an action on the one file a node is, opened again for exactly the
-- access given, through the node's handle and by no name, and closed after
-- the action.  The access is refused as any open's is: a read-only file is
-- not opened to write.
withReopenedNode :: FilePath -> Node -> Word32 -> (Node -> IO a) -> IO a
withReopenedNode path (Node handle) access = bracket open closeNode
  where
    open = alloca $ \nodeOut -> do
      nodeCall path "nn_node_reopen" (c_nn_node_reopen handle (fromIntegral access) nodeOut)
      Node <$> peek nodeOut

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
  NodeInfo . fromIntegral <$> peek attributesOut <*> (fromIntegral <$> peek namesOut) <*> (fromIntegral <$> peek idOut)

-- | The identity of the file a node is: its volume's serial number and its
-- 128-bit file ID in two halves, which together tell it from every other
-- file for as long as it exists.
nodeIdentity :: FilePath -> Node -> IO (Word64, Word64, Word64)
nodeIdentity path (Node handle) = alloca $ \volumeOut -> alloca $ \lowOut -> alloca $ \highOut -> do
  nodeCall path "nn_node_identity" (c_nn_node_identity handle volumeOut lowOut highOut)
  (,,) . fromIntegral <$> peek volumeOut <*> (fromIntegral <$> peek lowOut) <*> (fromIntegral <$> peek highOut)

-- | The file reference number of the directory that holds each name of
-- the node's file.
nodeLinkParents :: FilePath -> Node -> IO [Word64]
nodeLinkParents path (Node handle) = alloca $ \parentsOut -> alloca $ \countOut -> do
  nodeCall path "nn_node_link_parents" (c_nn_node_link_parents handle parentsOut countOut)
  count <- fromIntegral <$> peek countOut
  bracket (peek parentsOut) (void . localFree) (fmap (map fromIntegral) . peekArray count)

-- | Which file system the volume a node is on has.
nodeVolume :: FilePath -> Node -> IO Volume
nodeVolume path (Node handle) = alloca $ \kindOut -> do
  nodeCall path "nn_node_volume" (c_nn_node_volume handle kindOut)
  volumeOf <$> peek kindOut

-- | The final path of the node as the system spells it, with its drive and
-- the @\\\\?\\@ prefix.  A node opened by a short 8.3 name is named by the
-- long name it stands for.
nodeFinalPath :: FilePath -> Node -> IO FilePath
nodeFinalPath path (Node handle) = alloca $ \finalOut -> do
  nodeCall path "nn_node_final_path" (c_nn_node_final_path handle finalOut)
  bracket (peek finalOut) (void . localFree) peekCWString

-- | The file system nn_node_volume's answer stands for.
volumeOf :: CInt -> Volume
volumeOf kind
  | kind == volumeNtfs = NtfsVolume
  | kind == volumeReFs = ReFsVolume
  | kind == volumeRemote = RemoteVolume
  | otherwise = OtherVolume

-- | What nn_node_volume answers for NTFS, for ReFS and for a remote volume.
volumeNtfs, volumeReFs, volumeRemote :: CInt
volumeNtfs = 0
volumeReFs = 1
volumeRemote = 3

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
          pure (Child identifier attributes name : rest)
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

-- | The length in bytes of the file a node is.
nodeSize :: FilePath -> Node -> IO Word64
nodeSize path (Node handle) = alloca $ \sizeOut -> do
  nodeCall path "nn_node_size" (c_nn_node_size handle sizeOut)
  fromIntegral <$> peek sizeOut

-- | All the bytes of a file's data, read from its start through a node
-- opened to read in order ('accessSynchronize' with 'accessReadData'), and
-- with 'accessReadAttributes' for its size.  Each megabyte read waits for
-- another process that holds the node open at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds'.
nodeBytes :: FilePath -> Node -> IO ByteString
nodeBytes path node = nodeBytesWithin maxBound path node >>= maybe (ioError tooLarge) pure
  where
    tooLarge = userError (path <> " is too large to read into memory")

-- | 'nodeBytes' of a file of at most this many bytes, and 'Nothing', with
-- nothing read, of a larger one.
nodeBytesWithin :: Word64 -> FilePath -> Node -> IO (Maybe ByteString)
nodeBytesWithin limit path node@(Node handle) = do
  size <- nodeSize path node
  case toIntegralSized size of
    Just capacity | size <= limit -> fmap Just . BSI.createUptoN capacity $ \buffer -> alloca $ \gotOut -> do
      nodeCall path "nn_node_read_into" (c_nn_node_read_into handle (castPtr buffer) (fromIntegral capacity) gotOut)
      fromIntegral <$> peek gotOut
    _ -> pure Nothing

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

-- | Where the link a node is leads, as the link says it, read from the
-- node's reparse data through its handle: the substitute name of a
-- symbolic link or of a junction, without the NT path prefix the system
-- gives an absolute target.  A node that is another kind of reparse point
-- has no target and fails, naming the node.
nodeLinkTarget :: FilePath -> Node -> IO FilePath
nodeLinkTarget path node = tryNodeLinkTarget node >>= either (failNode path) pure

-- | 'nodeLinkTarget' for a caller that goes by the system's own error, which
-- is 'errorReparseTagInvalid' for a kind of link that has no target here.
tryNodeLinkTarget :: Node -> IO (Either NodeFailure FilePath)
tryNodeLinkTarget (Node handle) = alloca $ \targetOut -> alloca $ \charsOut -> do
  attempted <- nodeAttempt "nn_node_reparse_target" (c_nn_node_reparse_target handle targetOut charsOut)
  for attempted $ \() -> bracket (peek targetOut) (void . localFree) $ \target -> do
    chars <- peek charsOut
    peekCWStringLen (target, fromIntegral chars)

-- | Whether the file a node is has the named stream of data given (the
-- name alone, with no colon), found through the node's handle.  A file
-- with no such stream has none; a failure to look is a failure, naming
-- the node, and no answer.
nodeHasStream :: FilePath -> Node -> String -> IO Bool
nodeHasStream path (Node handle) stream =
  withCWString stream $ \cStream -> alloca $ \presentOut -> do
    nodeCall path "nn_node_has_stream" (c_nn_node_has_stream handle cStream presentOut)
    (/= 0) <$> peek presentOut

-- | Whether the directory a node is holds names that differ in case only as
-- distinct entries, which NTFS keeps as a flag of each directory
-- ('Nix.Store.CaseSensitive.trySetCaseSensitiveDir' sets it).  A volume or a
-- Windows that keeps no such flag has no directory that does.  The node is
-- opened with 'accessReadAttributes'.
nodeCaseSensitivity :: FilePath -> Node -> IO CaseSensitivity
nodeCaseSensitivity path (Node handle) = alloca $ \sensitiveOut -> do
  nodeCall path "nn_node_case_sensitive" (c_nn_node_case_sensitive handle sensitiveOut)
  (\flag -> if flag /= 0 then CaseSensitive else CaseInsensitive) <$> peek sensitiveOut

-- ---------------------------------------------------------------------------
-- Changing a node
-- ---------------------------------------------------------------------------

-- | Give a node the DACL, protected, the owner and the mandatory label of
-- a security descriptor, in one call: the owner where the descriptor names
-- one, and the label where it holds a system access list, which one with
-- no entry empties, so that the node has none.  No entry of the list is
-- passed on to the node's children, but where the node is a directory
-- Windows freezes the entries they inherited from it: they become the
-- children's own, and their lists are protected, with no entry added or
-- removed.  A caller that reads a child's list does so before it sets the
-- directory.  A node an owner or a label is given to is opened with
-- 'accessWriteOwner'.  The call waits for another process that holds an
-- oplock on the node at most 'Nix.Store.TreeWalk.heldNodeWaitSeconds'.
setNodeSecurity :: FilePath -> Node -> Ptr () -> IO ()
setNodeSecurity path (Node handle) descriptor =
  nodeCall path "nn_node_set_security" (c_nn_node_set_security handle descriptor)

-- | Put the owner and DACL of a descriptor 'nodeSecurity' read back on a
-- node, flags included, or the DACL alone where the descriptor names no
-- owner.  The call waits for another process that holds an oplock on the node
-- as long as 'setNodeSecurity' does.
restoreNodeSecurity :: FilePath -> Node -> ByteString -> IO ()
restoreNodeSecurity path (Node handle) saved = BSU.unsafeUseAsCStringLen saved $ \(source, size) -> case toIntegralSized size of
  Nothing -> ioError (userError (path <> " has a saved owner and access list too long to put back"))
  Just wanted -> allocaBytesAligned size descriptorAlignment $ \copy -> do
    copyBytes copy (castPtr source) size
    nodeCall path "nn_node_restore_security" (c_nn_node_restore_security handle copy wanted)

-- | The size to which a copy of a saved security descriptor is aligned: a
-- descriptor's access control list is read as 16-bit words and its
-- identifiers as 32-bit ones, so 8 is aligned for either.
descriptorAlignment :: Int
descriptorAlignment = 8

-- | Give a node the DACL of a security descriptor, protected, and pass its
-- entries on to everything below the node, which takes as long as the tree
-- is large.  The owner stays.
setNodeTreeDacl :: FilePath -> Node -> Ptr () -> IO ()
setNodeTreeDacl path (Node handle) descriptor =
  nodeCall path "nn_node_set_tree_dacl" (c_nn_node_set_tree_dacl handle descriptor)

-- | Make the directory a node is one that holds names that differ in case
-- only as distinct entries, or not, which NTFS allows of a directory with
-- no entry in it.  The node is opened with 'accessWriteAttributes'.
setNodeCaseSensitivity :: FilePath -> Node -> CaseSensitivity -> IO ()
setNodeCaseSensitivity path (Node handle) sensitivity =
  nodeCall path "nn_node_set_case_sensitive" (c_nn_node_set_case_sensitive handle flag)
  where
    flag = case sensitivity of
      CaseSensitive -> 1
      CaseInsensitive -> 0

-- | What is done to a node's read-only attribute.
data ReadOnlyAttribute
  = -- | Set it.
    SetReadOnly
  | -- | Clear it.
    ClearReadOnly
  deriving (Eq, Show)

-- | Set or clear a node's read-only attribute, through a node opened with
-- 'accessReadAttributes' and 'accessWriteAttributes'.
setNodeReadOnly :: FilePath -> Node -> ReadOnlyAttribute -> IO ()
setNodeReadOnly path (Node handle) change =
  nodeCall path "nn_node_set_read_only" (c_nn_node_set_read_only handle flag)
  where
    flag = case change of
      SetReadOnly -> 1
      ClearReadOnly -> 0

-- | Set a node's modification time, as a Windows file time, through a node
-- opened with 'accessWriteAttributes'.
setNodeWriteTime :: FilePath -> Node -> Word64 -> IO ()
setNodeWriteTime path (Node handle) ticks =
  nodeCall path "nn_node_set_write_time" (c_nn_node_set_write_time handle (fromIntegral ticks))

-- | Make a file hold the bytes given and nothing else, through a node
-- opened to write in order ('accessSynchronize' with 'accessWriteData').
-- Each megabyte written waits for another process that holds the node open
-- at most 'Nix.Store.TreeWalk.heldNodeWaitSeconds', and a write that is cut
-- off leaves the megabytes before it.
writeNodeBytes :: FilePath -> Node -> ByteString -> IO ()
writeNodeBytes path (Node handle) bytes =
  BSU.unsafeUseAsCStringLen bytes $ \(buffer, size) ->
    nodeCall path "nn_node_write" (c_nn_node_write handle (castPtr buffer) (fromIntegral size))

-- | Delete a node, opened with 'accessDelete', as a POSIX unlink does: a
-- link is deleted as itself, a read-only node as it is, and a directory
-- only when it is empty.  Where the volume or the system lacks the POSIX
-- deletion ('posixSemanticsUnsupported'), as a FAT32, exFAT or SMB store
-- does, the node is opened again, through its handle, for the rights the
-- plain disposition needs, and that is made instead, the read-only
-- attribute cleared first and put back if the deletion is refused.  Each
-- deletion waits for another process that holds the node open at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds', and is then given up on.
deleteNode :: FilePath -> Node -> IO ()
deleteNode path node@(Node handle) = do
  posix <- nodeAttempt "nn_node_delete" (c_nn_node_delete handle)
  case posix of
    Right () -> pure ()
    Left failure@(_, code)
      | posixSemanticsUnsupported code -> withReopenedNode path node plainDeletionAccess $ \(Node again) ->
          nodeCall path "nn_node_delete_plain" (c_nn_node_delete_plain again)
      | otherwise -> failNode path failure

-- | What the plain deletion needs of a node: the right to delete it, to
-- read its attributes and to write them, which clearing the read-only
-- attribute is.
plainDeletionAccess :: Word32
plainDeletionAccess = accessDelete .|. accessReadAttributes .|. accessWriteAttributes .|. accessSynchronize

-- | Rename the file a node is, opened with 'accessDelete', to the name
-- given in the directory whose node is given, replacing an entry of that
-- name, through the two handles and by no path.  The name is one name of
-- the directory.  Where the volume or the system lacks the POSIX rename
-- ('posixSemanticsUnsupported') the plain rename is made, which replaces a
-- file that is not read-only and that no process holds open without
-- sharing delete access.  Each rename waits for another process that holds
-- the node open at most 'Nix.Store.TreeWalk.heldNodeWaitSeconds', and is
-- then given up on, a rename of a directory included, which waits for the
-- holder of an oplock on a node below it.
renameNode :: FilePath -> Node -> Node -> FilePath -> IO ()
renameNode path node directory name = tryRenameNode node directory name >>= either (failNode path) pure

-- | 'renameNode' to a name that nothing has: an entry of the name, of any
-- kind, stays as it is, and the rename fails.
renameNewNode :: FilePath -> Node -> Node -> FilePath -> IO ()
renameNewNode path (Node handle) (Node directory) name =
  withCWString name $ \cName -> nodeCall path "nn_node_rename_new" (c_nn_node_rename_new handle directory cName)

-- | 'renameNode', answering how the system refused the rename, if it did,
-- for the caller to tell one it expects, a file another process holds open
-- without sharing delete access among them ('errorSharingViolation'), from a
-- failure it raises with 'failNode'.
tryRenameNode :: Node -> Node -> FilePath -> IO (Either NodeFailure ())
tryRenameNode (Node handle) (Node directory) name =
  withCWString name $ \cName -> do
    posix <- nodeAttempt "nn_node_rename" (c_nn_node_rename handle directory cName)
    case posix of
      Left (_, code)
        | posixSemanticsUnsupported code -> nodeAttempt "nn_node_rename_plain" (c_nn_node_rename_plain handle directory cName)
      _ -> pure posix

-- | 'tryRenameNode' over a file at the name that may be read-only, as every
-- file of a valid store path is, named by the path given in a failure.  The
-- POSIX rename replaces such a file as it is.  The plain rename a volume
-- without it gets ('posixSemanticsUnsupported') refuses one, with the error
-- it gives a file another process holds open, so there the file at the name
-- is made writable first, through a handle opened on it below the
-- directory and closed before the rename, which refuses a file any handle
-- holds open, and is made read-only again where the rename is refused.  A
-- name nothing has is renamed to as 'tryRenameNode' renames.
tryReplaceNode :: FilePath -> Node -> Node -> FilePath -> IO (Either NodeFailure ())
tryReplaceNode target (Node handle) parent@(Node directory) name =
  withCWString name $ \cName -> do
    posix <- nodeAttempt "nn_node_rename" (c_nn_node_rename handle directory cName)
    case posix of
      Left (_, code)
        | posixSemanticsUnsupported code -> overWritable (nodeAttempt "nn_node_rename_plain" (c_nn_node_rename_plain handle directory cName))
      _ -> pure posix
  where
    targetAccess = accessReadAttributes .|. accessWriteAttributes
    overWritable rename = do
      cleared <- withEntryNode parent name targetAccess clearReadOnly
      case cleared of
        Left failure@(_, code)
          | code `elem` [errorFileNotFound, errorPathNotFound] -> rename
          | otherwise -> pure (Left failure)
        Right False -> rename
        Right True -> do
          renamed <- rename `onException` putBack
          renamed <$ when (isLeft renamed) putBack
    -- Whether the file was read-only, which it is not from then on.
    clearReadOnly file = do
      info <- nodeInfo target file
      let readOnly = niAttributes info .&. attributeReadOnly /= 0
      readOnly <$ when readOnly (setNodeReadOnly target file ClearReadOnly)
    -- A file that stays is left as it was found, and a failure to put the
    -- attribute back is not what the caller is told, as for the plain
    -- deletion.
    putBack = void (withEntryNode parent name targetAccess (\(Node file) -> nodeAttempt "nn_node_set_read_only" (c_nn_node_set_read_only file 1)))

-- | Give the file a node is, opened with 'accessWriteAttributes', another
-- name: the entry of the name given in the directory whose node is given, a
-- hard link, made through the two handles and by no path.  An entry of the
-- name is not replaced.  The answer is how the system refused the link, if
-- it did, for the caller to tell a name that is taken ('errorAlreadyExists'),
-- a file with as many names as its volume allows ('errorTooManyLinks') and
-- a full volume ('errorDiskFull') from a failure it raises with 'failNode'.
-- The link waits for another process that holds the node open at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds'.
linkNode :: Node -> Node -> FilePath -> IO (Either NodeFailure ())
linkNode (Node handle) (Node directory) name =
  withCWString name $ \cName -> nodeAttempt "nn_node_link" (c_nn_node_link handle directory cName)

-- | A named stream of data 'stripNode' leaves on a file, and the bytes it
-- is made to hold.
data KeptStream = KeptStream
  { -- | The stream's name alone, with no colon.
    keptStreamName :: !String,
    keptStreamBytes :: !ByteString
  }

-- | Delete every named stream of data and every extended attribute of the
-- file, directory or link a node is, but for the stream kept, if there is
-- one, which is made to hold exactly the bytes given, through the handle
-- and relative opens of it, so that what is left is the node's own data
-- and attributes.  The extended attributes the kernel sets (their names
-- begin @$KERNEL.@) are left, since only the kernel can delete them.  The
-- node is opened with 'accessReadAttributes', 'accessReadEa' and
-- 'accessWriteEa'; each stream is opened for deletion, and the one kept for
-- writing, under the node's own access list.  Each stream deleted or
-- written waits for another process that holds the node open at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds', as does the deletion of the
-- attributes, which is not known to wait, and a call cut off leaves the node
-- stripped in part.
stripNode :: FilePath -> Node -> Maybe KeptStream -> IO ()
stripNode path (Node handle) kept = case kept of
  Nothing -> strip nullPtr nullPtr 0
  Just (KeptStream stream bytes) ->
    withCWString stream $ \cStream ->
      BSU.unsafeUseAsCStringLen bytes $ \(buffer, size) ->
        strip cStream (castPtr buffer) (fromIntegral size)
  where
    strip cKept content size = nodeCall path "nn_node_strip" (c_nn_node_strip handle cKept content size)

-- | Make the file a node is, which has no stream of the name, hold the
-- stream given: a named stream of data of those bytes, made through the
-- node's handle.  The node is opened with 'accessWriteData'.
nodeMakeStream :: FilePath -> Node -> KeptStream -> IO ()
nodeMakeStream path (Node handle) (KeptStream stream bytes) =
  withCWString stream $ \cStream ->
    BSU.unsafeUseAsCStringLen bytes $ \(buffer, size) ->
      nodeCall path "nn_node_make_stream" (c_nn_node_make_stream handle cStream (castPtr buffer) (fromIntegral size))

-- | Copy the data of the file the first node is, from its start, to the
-- new, empty file the second node is, a chunk at a time, so that the file
-- is not held whole.  The first node is opened to read in order
-- ('accessReadData' with 'accessSynchronize'), the second to write in order
-- ('accessWriteData' with 'accessSynchronize').  Each chunk read or written
-- waits for another process that holds the node open at most
-- 'Nix.Store.TreeWalk.heldNodeWaitSeconds', and a copy that is cut off
-- leaves the chunks before it.  The path names the file copied from in a
-- failure.
copyNodeData :: FilePath -> Node -> Node -> IO ()
copyNodeData path (Node source) (Node destination) =
  nodeCall path "nn_node_copy_data" (c_nn_node_copy_data source destination)

-- ---------------------------------------------------------------------------
-- Errors and rights
-- ---------------------------------------------------------------------------

-- | @ERROR_ACCESS_DENIED@, @ERROR_INVALID_PARAMETER@ and
-- @ERROR_ALREADY_EXISTS@ (winerror.h).  The second is what opening an entry
-- by its file ID answers for an ID no file has any more.
errorAccessDenied, errorInvalidParameter, errorAlreadyExists :: ErrCode
errorAccessDenied = 5
errorInvalidParameter = 87
errorAlreadyExists = 183

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_PATH_NOT_FOUND@ (winerror.h): what an
-- open answers for a name nothing has and for a folder on the way that
-- nothing has.
errorFileNotFound, errorPathNotFound :: ErrCode
errorFileNotFound = 2
errorPathNotFound = 3

-- | @FILE_ATTRIBUTE_READONLY@ (winnt.h), a bit of 'niAttributes'.
attributeReadOnly :: Word32
attributeReadOnly = 0x1

-- | @ERROR_TOO_MANY_LINKS@ and @ERROR_DISK_FULL@ (winerror.h): a file has
-- as many names as its volume allows, and a volume has no room for what
-- is asked of it.
errorTooManyLinks, errorDiskFull :: ErrCode
errorTooManyLinks = 1142
errorDiskFull = 112

-- | @ERROR_SHARING_VIOLATION@ (winerror.h): another process has the file
-- open without sharing the access asked for.
errorSharingViolation :: ErrCode
errorSharingViolation = 32

-- | @ERROR_REPARSE_TAG_INVALID@ (winerror.h): the node is a link of another
-- kind than Windows' own, such as one that WSL or Cygwin makes and only they
-- follow.
errorReparseTagInvalid :: ErrCode
errorReparseTagInvalid = 4393

-- | @ERROR_CANT_RESOLVE_FILENAME@ (winerror.h), what an open by a path
-- answers where it cannot resolve a link on the way, and
-- @ERROR_INVALID_DRIVE@, what a walk's open of a drive's root answers for a
-- drive the system does not report as fixed.
errorCantResolveFilename, errorInvalidDrive :: ErrCode
errorCantResolveFilename = 1921
errorInvalidDrive = 15

-- | The rights a node is opened for (winnt.h): reading its security
-- descriptor, changing its DACL and its owner, reading and changing its
-- attributes, reading and writing its extended attributes, listing a
-- directory (and reading a file's data, which is the same bit), writing a
-- file's data, deleting it, and waiting on its handle,
-- which reading and writing in order needs.
accessReadControl, accessWriteDac, accessWriteOwner, accessReadAttributes, accessWriteAttributes, accessReadEa, accessWriteEa, accessListDirectory, accessReadData, accessWriteData, accessDelete, accessSynchronize :: Word32
accessReadControl = 0x20000
accessWriteDac = 0x40000
accessWriteOwner = 0x80000
accessReadAttributes = 0x80
accessWriteAttributes = 0x100
accessReadEa = 0x8
accessWriteEa = 0x10
accessListDirectory = 0x1
accessReadData = 0x1
accessWriteData = 0x2
accessDelete = 0x10000
accessSynchronize = 0x100000
