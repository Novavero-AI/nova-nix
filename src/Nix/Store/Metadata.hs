{-# LANGUAGE CPP #-}

-- | A store path's metadata, made canonical when the path is added to the
-- store.
--
-- Upstream gives every file of a path it adds one form: a file or
-- directory whose mode is anything but @0444@ or @0555@ is set to @0444@, or @0555@ when
-- its owner may execute it, which drops the write, setuid, setgid and
-- sticky bits; every node's modification time is set to 1, a second past
-- the epoch, a symlink's own included, through @lutimes@, while its access
-- time keeps its whole seconds; and a node another user owns is given to
-- the process's effective user and group.  A symlink's mode is never
-- changed, and a node that is not a regular file, a directory or a symlink
-- fails the path.  A builder reading the path, and every user on the
-- machine, then sees the same tree whatever wrote it.  The executable flag
-- a NAR records is the owner's execute bit, which the canonical mode
-- keeps, so a path's NAR hash is the same before and after.
--
-- On Linux a node's extended attributes, its ACLs among them, are removed
-- first, as upstream removes them, but for those upstream's
-- @ignored-acls@ names by default, @security.selinux@, @system.nfs4_acl@
-- and @security.csm@, which
-- nova-nix does not read as a setting: a default ACL would otherwise leave
-- what is made beneath a directory writable by others whatever its mode says.
-- On macOS a node's file flags are cleared first, as upstream clears them
-- (@lchflags@): a node its builder locked takes no mode or time, and cannot
-- be removed from the store.  A build's output is checked before it is made
-- canonical: every node of it must belong to the user who wrote it, a build
-- user or the user nova-nix runs as ('canonicalizeOutput').
--
-- On Windows, where upstream sets no times and has no modes, every file
-- and directory is given the read-only attribute and the same
-- modification time.  A symlink keeps its attributes, and its own time
-- is set as on POSIX.  The attribute keeps a file from being written; on
-- a directory it does not stop an entry being added or removed, which
-- only an access control list can.  So every node, a symlink included,
-- is also given the store's service as its owner, as upstream gives a node to
-- the store's user, and a valid path's protected DACL
-- ('Nix.Store.Access.validPathSddl'), which lets no build account change it,
-- and has no mandatory label: a node a build slot of Low integrity made
-- carries the Low label, which the same call through the node's handle takes
-- away.  An access control list and a label are no part of a NAR, so a path's
-- NAR hash is the same before and after.  A node's extended attributes and
-- its alternate data streams, but for the stream that is a regular file's
-- executable bit ("Nix.Store.ExecBit"), are removed through the node's
-- handle, since a NAR carries neither, and an output whose stream or
-- attribute cannot be removed is refused where the removal is denied, and
-- fails the build where it fails for another reason.  The walk that does it
-- opens each node once, as itself and by its name below the root, and changes
-- it through its handle, so a junction or a link a build planted in the tree
-- is changed as the link and what it leads to is never touched
-- (@Nix.Store.NodeTree@).  A directory is changed before its entries are
-- listed, so that the slot that wrote it can add and remove nothing in it
-- from then on.  A build slot's output is checked by that same walk, node
-- by node on the handle that changes it, before the node is changed: it
-- must belong to the slot's account and no account but the build's logon
-- session, the service, SYSTEM and Administrators may be granted a right
-- that changes it, unless it is another name of a file the walk has changed
-- already ('canonicalizeOutput').
--
-- 'metadataChanges' decides what one node needs from what it reads of
-- it, without touching the filesystem, and 'canonicalizeMetadata' walks
-- a tree and makes the changes.  'isPlainFile' reads the form upstream
-- requires of an output with a flat hash.
module Nix.Store.Metadata
  ( -- * Canonicalizing a tree
    canonicalizeMetadata,
    canonicalizeOutput,
    whileEntriesChange,

    -- * A node's extended attributes
    removableAttributes,
    removeExtendedAttributes,

    -- * Reading a node
    isPlainFile,
    writableByOthers,
    OutputOwner (..),
    ownedByAnother,
    nodeModificationTime,

    -- * The canonical form
    NodeKind (..),
    Ownership (..),
    NodeMetadata (..),
    MetadataChange (..),
    metadataChanges,
    canonicalPermissions,
    readOnlyPermissions,
    executablePermissions,
    storeModificationTime,
  )
where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Word (Word32)
import Nix.Store.Access (SlotIdentity)
import qualified Nix.Store.ExecBit as ExecBit

#if defined(mingw32_HOST_OS)

import Control.Exception (bracket, finally, throwIO, try)
import Control.Monad (void, when)
import Data.Bits (testBit, (.|.))
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Set as Set
import Data.Word (Word64)
import Foreign.Ptr (Ptr)
import Nix.Store.Access (DirSecurity, Distrust (..), ValidNode, canonicalNodeJudge, namesCanonicalFile, parseSecurityDescriptor, slotOutputJudge, withValidPathDescriptors)
import Nix.Store.Node
  ( Node,
    accessReadAttributes,
    accessReadControl,
    accessReadEa,
    accessWriteAttributes,
    accessWriteDac,
    accessWriteEa,
    accessWriteOwner,
    nodeIdentity,
    nodeSecurity,
    ReadOnlyAttribute (..),
    setNodeReadOnly,
    setNodeSecurity,
    setNodeWriteTime,
    withNodeAtAs,
  )
import Nix.Store.NodeTree (Held (..), stripNodeExtras, validNodeFor, walkNodeTree)
import Nix.Store.Symlink (WalkNode (..), classifyWalkNode)
import Nix.Store.TreeWalk (Facts (..), Order (..), TreeKind (..))
import Nix.Store.Win32Path (fileFlagOpenReparsePoint, win32FilePath)
import System.IO.Error (doesNotExistErrorType, ioeGetFileName, isPermissionError, mkIOError)
import System.Win32.File
  ( closeHandle,
    createFile,
    fILE_FLAG_BACKUP_SEMANTICS,
    fILE_SHARE_DELETE,
    fILE_SHARE_READ,
    fILE_SHARE_WRITE,
    gENERIC_READ,
    oPEN_EXISTING,
  )
import System.Win32.Time (FILETIME (..), getFileTime)

#else

import Control.Exception (finally)
import Control.Monad (when)
import Data.Bits (complement, testBit, (.&.), (.|.))
import Data.Foldable (traverse_)
import Foreign.C.Types (CTime (..))
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS)
import Control.Monad (unless)
import Foreign.C.Error (eNOTSUP, getErrno, throwErrnoPath)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
#endif
#if defined(linux_HOST_OS)
import qualified Data.ByteString as BS
import Data.Foldable (for_)
import Foreign.C.Error (eNODATA, throwErrnoPathIfMinus1, throwErrnoPathIfMinus1_)
import Foreign.C.Types (CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (nullPtr)
import System.Posix.Types (CSsize (..))
#endif
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.Posix.Files
  ( FileStatus,
    accessTime,
    fileMode,
    fileOwner,
    fileTypeModes,
    getSymbolicLinkStatus,
    groupWriteMode,
    otherWriteMode,
    isDirectory,
    isRegularFile,
    isSymbolicLink,
    modificationTime,
    ownerExecuteMode,
    ownerReadMode,
    ownerWriteMode,
    setFileMode,
    setSymbolicLinkOwnerAndGroup,
    setSymbolicLinkTimesHiRes,
  )
import System.Posix.Types (GroupID, UserID)
import System.Posix.User (getEffectiveGroupID, getEffectiveUserID)

#endif

-- ---------------------------------------------------------------------------
-- The canonical form
-- ---------------------------------------------------------------------------

-- | What a node of a tree is, read without following a symlink.
data NodeKind = RegularNode | DirectoryNode | SymlinkNode
  deriving (Eq, Show)

-- | Whether a node belongs to the process's effective user.
data Ownership = OwnedByProcess | OwnedByOther
  deriving (Eq, Show)

-- | What canonicalization reads of one node.
data NodeMetadata = NodeMetadata
  { -- | The node's kind.
    nmKind :: !NodeKind,
    -- | Its mode below the file type: the permission, setuid, setgid
    -- and sticky bits.
    nmPermissions :: !Word32,
    -- | Its modification time, in whole seconds since the epoch.
    nmModificationTime :: !Int64,
    -- | Who owns it.
    nmOwnership :: !Ownership
  }
  deriving (Eq, Show)

-- | One change canonicalization makes to a node, in the order upstream
-- makes them.
data MetadataChange
  = -- | Set the node's mode to these bits.
    SetPermissions !Word32
  | -- | Set the node's modification time to 'storeModificationTime',
    -- keeping its access time's whole seconds.
    SetModificationTime
  | -- | Give the node to the process's effective user and group.
    TakeOwnership
  deriving (Eq, Show)

-- | The changes that make one node canonical, none for a node that
-- already is.
metadataChanges :: NodeMetadata -> [MetadataChange]
metadataChanges node = permissions <> time <> ownership
  where
    permissions = case nmKind node of
      SymlinkNode -> []
      _
        | nmPermissions node `elem` [readOnlyPermissions, executablePermissions] -> []
        | otherwise -> [SetPermissions (canonicalPermissions (nmPermissions node))]
    time = [SetModificationTime | nmModificationTime node /= storeModificationTime]
    ownership = case nmOwnership node of
      OwnedByProcess -> []
      OwnedByOther -> [TakeOwnership]

-- | The canonical mode for a node's current one: 'executablePermissions'
-- when its owner may execute it, 'readOnlyPermissions' otherwise.
canonicalPermissions :: Word32 -> Word32
canonicalPermissions perms
  | testBit perms ExecBit.ownerExecuteBit = executablePermissions
  | otherwise = readOnlyPermissions

-- | A canonical node its owner may not execute: @0444@.
readOnlyPermissions :: Word32
readOnlyPermissions = 0o444

-- | A canonical node its owner may execute: @0555@.
executablePermissions :: Word32
executablePermissions = 0o555

-- | Every store node's modification time, in seconds since the epoch, as
-- upstream sets it.
storeModificationTime :: Int64
storeModificationTime = 1

-- ---------------------------------------------------------------------------
-- Canonicalizing a tree
-- ---------------------------------------------------------------------------

-- | Make every node of a tree canonical, the root included, without
-- following a symlink.  On POSIX a node that cannot be read or changed
-- fails with the 'Control.Exception.IOException' the system call raised,
-- and one of a type a store path cannot hold fails too; on Windows a node
-- the walk finds absent is passed over, and one whose attributes it
-- cannot read fails, naming it.
canonicalizeMetadata :: FilePath -> IO ()

-- | Make every node of a build's output canonical ('canonicalizeMetadata'),
-- the root included and no symlink followed, after checking each node, and
-- answer the first node that does not belong to the output's owner, the root
-- first and a directory before its entries, or nothing when the owner owns
-- them all.  Upstream refuses such a node in a build's output, @invalid
-- ownership on file@, where it builds as a build user: it may be a hard
-- link to a file the output has no business changing, which making the
-- output canonical would change.  A node that is refused, and every node
-- after it, is left as it was; those before it are already canonical, and
-- the build that wrote the output is refused.  Where the owner is the user
-- nova-nix runs as, a directory is given read and search for its owner
-- before it is listed, so one a builder closed is read rather than
-- refused.  That is a divergence: upstream makes such a directory
-- canonical first, at 0444 for one its owner may not search, and a
-- single-user build of it, not run as root, then fails to read beneath it;
-- here it ends at 0555, since a process that is not root can read a
-- directory only with search on it.  A build user's output is read by
-- root, who needs no mode to list a directory.
--
-- On Windows a build slot's output is walked through each node's handle,
-- opened as itself by its name below the root, and a node is refused that
-- the slot does not own, whatever its number of names, that no DACL entry
-- but the slot's own, the service's, SYSTEM's or Administrators' grants a
-- right that changes, or that the service cannot read the owner and DACL
-- of, which a build that closed its own files to the service has made.
-- The check of a node is made on the handle the node is changed through,
-- before the change, so a node swapped for another after a separate check
-- cannot be taken over.  A file with more than one name in the output is
-- judged and changed at the name the walk reaches first, and is the
-- service's from then on, so its other names are passed as upstream passes
-- them: the walk remembers which files it changed, by the identity each has
-- on its volume, and a node that is not the slot's passes where it is one of
-- those and its owner and DACL are as the walk left them
-- ('Nix.Store.Access.namesCanonicalFile').  A link to a file the walk did not
-- change is refused, whichever name is reached first.  A build that ran as the
-- user nova-nix runs as, on Windows, is not checked: its account is the
-- service's own.
canonicalizeOutput :: OutputOwner -> FilePath -> IO (Maybe FilePath)

-- | Run an action that adds, removes or replaces an entry of a canonical
-- directory of a store path, and make the directory canonical again once
-- the action ends, however it ends: its mode and its modification time, as
-- upstream gives a directory back after it has linked a file in it.  Its
-- owner is left as it is, as upstream leaves it.  On POSIX the directory is
-- given its owner's write for the action, which its canonical mode lacks;
-- on Windows its access list lets the service change its entries already,
-- and its time, which a change of its entries moves, is set back.
whileEntriesChange :: FilePath -> IO a -> IO a

-- | Whether a node is a regular file its owner may not execute, read
-- without following a symlink: what upstream requires of an output with
-- a flat hash, a node whose @lstat@ has @S_ISREG@ and no @S_IXUSR@.  On
-- Windows, which has no mode, the
-- owner may execute a file that carries the exec stream
-- ("Nix.Store.ExecBit").  A node that is not there fails with the
-- 'Control.Exception.IOException' raised.
isPlainFile :: FilePath -> IO Bool

-- | Whether a node lets its group or anyone else write it, read without
-- following a symlink, which is never writable: upstream's test of a
-- build's output before it makes the output canonical, since such a node
-- may have been changed by someone other than the build.  Windows has no
-- mode.  There the
-- output of the user nova-nix runs as is never writable by others, and a
-- node of a build slot's output is when its DACL grants a right that
-- changes it to an account other than the build's logon session, the
-- service, SYSTEM and Administrators, or when the DACL cannot be read; a
-- build user's output does not exist there, and counts as writable.
writableByOthers :: OutputOwner -> FilePath -> IO Bool

-- | Whom a build's output belongs to while its builder writes it.
data OutputOwner
  = -- | The user nova-nix runs as, as whom the builder ran.
    OwnedByInvoker
  | -- | The build user, by uid, as whom the builder ran.
    OwnedByBuildUser !Word32
  | -- | The build slot, by its account's SID and its logon session's, as
    -- whom the builder ran on Windows, where an account is no number.
    -- Nothing belongs to it on POSIX, whose users are numbers, so every
    -- node there is another's.
    OwnedBySlot !SlotIdentity
  deriving (Eq, Show)

-- | Whether a node, read without following a symlink, belongs to a user
-- other than the build user who wrote it, upstream's other reason to
-- refuse an output as of suspicious ownership.  An output the user nova-nix
-- runs as wrote is never refused for its owner, as upstream checks the
-- owner only of a build user's.  On Windows it is the slot's SID the
-- node's owner is compared with, and a node whose owner the service cannot
-- read is another's.
ownedByAnother :: OutputOwner -> FilePath -> IO Bool

-- | A node's own modification time, in whole seconds since the epoch: a
-- symlink's own rather than its target's, as @lstat@ reads it.  A node
-- that is not there fails with the 'Control.Exception.IOException'
-- raised.
nodeModificationTime :: FilePath -> IO Int64

#if defined(mingw32_HOST_OS)

writableByOthers owner path = case owner of
  OwnedByInvoker -> pure False
  OwnedBySlot slot -> maybe False (not . ownerFault) <$> nodeFaultAt slot path
  OwnedByBuildUser _ -> pure True

canonicalizeOutput owner root = case owner of
  OwnedByInvoker -> Nothing <$ canonicalizeMetadata root
  OwnedBySlot slot -> do
    judge <- slotOutputJudge
    canonicalJudge <- canonicalNodeJudge
    -- The files changed are kept in a cell the walk's action adds to, which
    -- only this call reads and one thread writes: the walk answers a result
    -- only to stop.
    changedFiles <- newIORef Set.empty
    withValidPathDescriptors $ \descriptorFor -> do
      let check facts held@(Held path node _) = do
            fault <- nodeFault judge slot path node
            case fault of
              Just _ -> do
                changed <- readIORef changedFiles
                passed <- isChangedFile canonicalJudge changed facts held
                pure (if passed then Nothing else Just path)
              Nothing -> do
                canonicalizeHeld descriptorFor facts held
                when (factNames facts > 1) (nodeIdentity path node >>= modifyIORef' changedFiles . Set.insert)
                pure Nothing
      walked <- try (walkNodeTree NodeFirst canonicalAccess check root)
      case walked of
        Right found -> pure found
        Left failure
          | isPermissionError failure, Just path <- ioeGetFileName failure -> pure (Just path)
          | otherwise -> throwIO failure
  OwnedByBuildUser _ -> pure (Just root)

ownedByAnother owner path = case owner of
  OwnedByInvoker -> pure False
  OwnedBySlot slot -> maybe False ownerFault <$> nodeFaultAt slot path
  OwnedByBuildUser _ -> pure True

-- | What a check of a node's owner and DACL opens it for: to read both.
checkAccess :: Word32
checkAccess = accessReadControl .|. accessReadAttributes

-- | Whether a fault of a slot's output is its owner's, as against its
-- DACL's.
ownerFault :: Distrust -> Bool
ownerFault fault = case fault of
  OwnedBy _ -> True
  _ -> False

-- | What is wrong with the node at the path for the output of the slot
-- given, read through its handle with the link there not followed: a
-- node the service is refused the reading of is another's.
nodeFaultAt :: SlotIdentity -> FilePath -> IO (Maybe Distrust)
nodeFaultAt slot path = do
  judge <- slotOutputJudge
  opened <- try (withNodeAtAs checkAccess path (nodeFault judge slot path))
  case opened of
    Right fault -> pure fault
    Left failure
      | isPermissionError failure -> pure (Just (OwnedBy Nothing))
      | otherwise -> throwIO failure

-- | What is wrong with an open node of the output of the slot given, if
-- anything, by the judge 'slotOutputJudge' gives.
nodeFault :: (SlotIdentity -> DirSecurity -> Maybe Distrust) -> SlotIdentity -> FilePath -> Node -> IO (Maybe Distrust)
nodeFault judge slot path node = do
  descriptor <- nodeSecurity path node
  pure (maybe (Just UnreadableDescriptor) (judge slot) (parseSecurityDescriptor descriptor))

-- | Whether an open node is another name of a file a walk made canonical
-- ('namesCanonicalFile'), given the judge 'canonicalNodeJudge' gives and the
-- identities of the files the walk changed.
isChangedFile :: (ValidNode -> ByteString -> Maybe Distrust) -> Set.Set (Word64, Word64, Word64) -> Facts -> Held -> IO Bool
isChangedFile judge changed facts (Held path node _) = do
  identity <- nodeIdentity path node
  descriptor <- nodeSecurity path node
  pure (namesCanonicalFile changed identity (judge (validNodeFor (factKind facts)) descriptor))

isPlainFile path = do
  node <- classifyWalkNode path
  case node of
    WalkRegular -> not <$> ExecBit.isExecutable path
    WalkDirectory -> pure False
    WalkSymlink -> pure False
    WalkAbsent -> ioError (mkIOError doesNotExistErrorType "isPlainFile" Nothing (Just path))

canonicalizeMetadata path = withValidPathDescriptors $ \descriptorFor ->
  void (walkNodeTree NodeFirst canonicalAccess (\facts held -> Nothing <$ canonicalizeHeld descriptorFor facts held) path)

whileEntriesChange directory action =
  action `finally` withNodeAtAs accessWriteAttributes directory (\node -> setNodeWriteTime directory node storeTicks)

-- | What the walk that makes a path canonical opens each node for: to set
-- its time and attributes, and its owner and DACL, and to remove its
-- extended attributes.
canonicalAccess :: Word32
canonicalAccess = accessReadControl .|. accessWriteDac .|. accessWriteOwner .|. accessReadAttributes .|. accessWriteAttributes .|. accessReadEa .|. accessWriteEa

-- | Make one open node canonical, given the descriptor a valid path's node
-- of each kind has.  A node is changed before the entries of a directory
-- are listed, and a change to an entry does not touch the directory's
-- time.  Its extended attributes and streams are removed first
-- ('stripNodeExtras'), as upstream removes a node's extended attributes,
-- then its time is set, then a file or a directory is given the read-only
-- attribute, which a link keeps as it is, and last its owner, protected
-- DACL and an empty mandatory label in one call, which pass nothing on to
-- what it holds: a node a build of Low integrity made carries the Low
-- label, and a path in the store has none.
canonicalizeHeld :: (ValidNode -> Ptr ()) -> Facts -> Held -> IO ()
canonicalizeHeld descriptorFor facts held@(Held path node _) = stripNodeExtras facts held *> case factKind facts of
  TreeLink -> setTime *> secured
  TreeDirectory -> setTime *> setNodeReadOnly path node SetReadOnly *> secured
  TreeFile -> setTime *> setNodeReadOnly path node SetReadOnly *> secured
  where
    setTime = setNodeWriteTime path node storeTicks
    secured = setNodeSecurity path node (descriptorFor (validNodeFor (factKind facts)))

-- | 'storeModificationTime' as the ticks of a Windows file time.
storeTicks :: Word64
storeTicks = fromIntegral (unixEpochTicks + storeModificationTime * ticksPerSecond)

-- The node is opened as a symlink itself rather than its target and with
-- the flag a directory needs, for the read access GetFileTime asks of a
-- handle.  A time before the epoch
-- rounds down to its second, as a negative @st_mtime@ does.
nodeModificationTime path = do
  target <- win32FilePath path
  bracket (open target) closeHandle $ \handle -> do
    (_, _, FILETIME ticks) <- getFileTime handle
    pure ((fromIntegral ticks - unixEpochTicks) `div` ticksPerSecond)
  where
    open target =
      createFile
        target
        gENERIC_READ
        (fILE_SHARE_READ .|. fILE_SHARE_WRITE .|. fILE_SHARE_DELETE)
        Nothing
        oPEN_EXISTING
        (fILE_FLAG_BACKUP_SEMANTICS .|. fileFlagOpenReparsePoint)
        Nothing

-- | The Unix epoch as a Windows file time, which counts 100-nanosecond
-- ticks from 1601, and the ticks in a second.
unixEpochTicks, ticksPerSecond :: Int64
unixEpochTicks = 116444736000000000
ticksPerSecond = 10000000

#else

isPlainFile path = do
  status <- getSymbolicLinkStatus path
  pure (isRegularFile status && not (testBit (fileMode status) ExecBit.ownerExecuteBit))

writableByOthers _ path = do
  status <- getSymbolicLinkStatus path
  pure (not (isSymbolicLink status) && fileMode status .&. (groupWriteMode .|. otherWriteMode) /= 0)

nodeModificationTime path = do
  status <- getSymbolicLinkStatus path
  let CTime seconds = modificationTime status
  pure seconds

canonicalizeOutput owner root = foreignOwnedNode owner root >>= maybe (Nothing <$ canonicalizeMetadata root) (pure . Just)

-- | The first node of a tree that does not belong to the output's owner,
-- read without following a symlink, the root first and a directory before
-- its entries, or nothing when the owner owns them all.  Where the owner is
-- the user nova-nix runs as, a directory is given read and search for its
-- owner before it is listed.
foreignOwnedNode :: OutputOwner -> FilePath -> IO (Maybe FilePath)
foreignOwnedNode owner root = case owner of
  OwnedBySlot _ -> pure (Just root)
  OwnedByInvoker -> getEffectiveUserID >>= ownedThroughout
  OwnedByBuildUser uid -> ownedThroughout (fromIntegral uid)
  where
    ownedThroughout user = do
      let walk path = getSymbolicLinkStatus path >>= visit path
          visit path status
            | fileOwner status /= user = pure (Just path)
            | isDirectory status = do
                when (owner == OwnedByInvoker) (openForOwner path status)
                listDirectory path >>= firstFound . map (walk . (path </>))
            | otherwise = pure Nothing
      walk root
    firstFound [] = pure Nothing
    firstFound (look : rest) = look >>= maybe (firstFound rest) (pure . Just)
    openForOwner path status = do
      let mode = fileMode status
          openable = mode .|. ownerReadMode .|. ownerExecuteMode
      when (openable /= mode) (clearFileFlags path *> setFileMode path openable)

ownedByAnother owner path = case owner of
  OwnedByInvoker -> pure False
  OwnedByBuildUser uid -> (/= fromIntegral uid) . fileOwner <$> getSymbolicLinkStatus path
  OwnedBySlot _ -> pure True

-- A directory is changed before its entries are read, as upstream
-- changes it, so one its owner may execute but not read becomes
-- readable first.
canonicalizeMetadata root = do
  user <- getEffectiveUserID
  group <- getEffectiveGroupID
  canonicalizeNode user group root

whileEntriesChange directory action = do
  status <- getSymbolicLinkStatus directory
  setFileMode directory (fileMode status .|. ownerWriteMode)
  action `finally` canonicalizeModeAndTime directory

-- | Give a node the canonical mode and modification time, and leave its
-- owner as it is, as upstream gives back a directory it linked a file in.
canonicalizeModeAndTime :: FilePath -> IO ()
canonicalizeModeAndTime path = do
  user <- getEffectiveUserID
  status <- getSymbolicLinkStatus path
  kind <- maybe (ioError (userError ("file '" <> path <> "' has an unsupported type"))) pure (statusKind status)
  traverse_ (modeOrTime status) (metadataChanges (statusMetadata user kind status))
  where
    modeOrTime _ (SetPermissions perms) = setFileMode path (fromIntegral perms)
    modeOrTime status SetModificationTime = setSymbolicLinkTimesHiRes path (realToFrac (accessTime status)) (fromIntegral storeModificationTime)
    modeOrTime _ TakeOwnership = pure ()

-- | Make one node canonical, then each entry of a directory.
canonicalizeNode :: UserID -> GroupID -> FilePath -> IO ()
canonicalizeNode user group path = do
  status <- getSymbolicLinkStatus path
  kind <- maybe (ioError (userError ("file '" <> path <> "' has an unsupported type"))) pure (statusKind status)
  clearFileFlags path
  removeExtendedAttributes path
  traverse_ (applyChange status) (metadataChanges (statusMetadata user kind status))
  case kind of
    DirectoryNode -> listDirectory path >>= traverse_ (canonicalizeNode user group . (path </>))
    RegularNode -> pure ()
    SymlinkNode -> pure ()
  where
    applyChange _ (SetPermissions perms) = setFileMode path (fromIntegral perms)
    applyChange status SetModificationTime =
      setSymbolicLinkTimesHiRes path (realToFrac (accessTime status)) (fromIntegral storeModificationTime)
    applyChange _ TakeOwnership = setSymbolicLinkOwnerAndGroup path user group

-- | A node's kind from its @lstat@, if it is one a store path may hold.
statusKind :: FileStatus -> Maybe NodeKind
statusKind status
  | isRegularFile status = Just RegularNode
  | isDirectory status = Just DirectoryNode
  | isSymbolicLink status = Just SymlinkNode
  | otherwise = Nothing

-- | What canonicalization reads of a node from its @lstat@.
statusMetadata :: UserID -> NodeKind -> FileStatus -> NodeMetadata
statusMetadata user kind status =
  NodeMetadata
    { nmKind = kind,
      nmPermissions = fromIntegral (fileMode status .&. complement fileTypeModes),
      nmModificationTime = seconds,
      nmOwnership = if fileOwner status == user then OwnedByProcess else OwnedByOther
    }
  where
    CTime seconds = modificationTime status

-- | Clear every file flag of a node, a link's own: the lock (@uchg@), which
-- keeps its mode and time from being set and the node from being removed, and
-- the rest, which a NAR does not carry.  A filesystem that keeps no flags is
-- no error.  macOS only, as upstream's clearing is.
clearFileFlags :: FilePath -> IO ()
#if defined(darwin_HOST_OS)
clearFileFlags path = withSystemPath path $ \cpath -> do
  result <- c_lchflags cpath 0
  when (result == -1) $ do
    errno <- getErrno
    unless (errno == eNOTSUP) (throwErrnoPath "clearing flags" path)

foreign import ccall unsafe "sys/stat.h lchflags"
  c_lchflags :: CString -> Word32 -> IO CInt
#else
clearFileFlags _ = pure ()
#endif

#if defined(linux_HOST_OS) || defined(darwin_HOST_OS)
-- | A path as the system calls take it.
withSystemPath :: FilePath -> (CString -> IO a) -> IO a
withSystemPath path action = do
  encoding <- getFileSystemEncoding
  GHC.withCString encoding path action
#endif

#endif

-- | The names of the extended attributes of a node that
-- 'removeExtendedAttributes' removes: all of them, its ACLs among them, but
-- for those upstream ignores by default.  A link is read as itself.  A
-- filesystem that keeps none is no error.  Linux only, as upstream's removal
-- is, and none elsewhere.
removableAttributes :: FilePath -> IO [ByteString]

-- | Remove the 'removableAttributes' of a node.
removeExtendedAttributes :: FilePath -> IO ()
#if defined(linux_HOST_OS)
removableAttributes path = withSystemPath path $ \cpath -> do
  size <- c_llistxattr cpath nullPtr 0
  case compare size 0 of
    LT -> do
        errno <- getErrno
        unless (errno == eNOTSUP || errno == eNODATA) (throwErrnoPath "querying extended attributes" path)
        pure []
    EQ -> pure []
    GT ->
        allocaBytes (fromIntegral size) $ \buffer -> do
          listed <- throwErrnoPathIfMinus1 "querying extended attributes" path (c_llistxattr cpath buffer (fromIntegral size))
          names <- BS.split 0 <$> BS.packCStringLen (buffer, fromIntegral listed)
          pure [name | name <- names, not (BS.null name), name `notElem` keptAttributes]

removeExtendedAttributes path = do
  names <- removableAttributes path
  withSystemPath path $ \cpath ->
    for_ names $ \name ->
      BS.useAsCString name $ \cname ->
        throwErrnoPathIfMinus1_ "removing extended attribute" path (c_lremovexattr cpath cname)

-- | The attributes upstream's @ignored-acls@ keeps by default, which even
-- root may be unable to remove.
keptAttributes :: [BS.ByteString]
keptAttributes = ["security.selinux", "system.nfs4_acl", "security.csm"]

foreign import ccall unsafe "sys/xattr.h llistxattr"
  c_llistxattr :: CString -> CString -> CSize -> IO CSsize

foreign import ccall unsafe "sys/xattr.h lremovexattr"
  c_lremovexattr :: CString -> CString -> IO CInt
#else
removableAttributes _ = pure []

removeExtendedAttributes _ = pure ()
#endif
