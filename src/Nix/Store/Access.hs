{-# LANGUAGE CPP #-}

-- | Who a directory or a lock file the store creates is open to, how it
-- is created that way, and when a directory already there may hold a
-- store or lead to one.
--
-- A store's directory and its state directory are readable by every
-- user and changeable only by the user nova-nix runs as and the
-- system's administrators ('StoreAccess', 'StateAccess').  A directory created on the
-- way to a store, @C:\\nix@ when the installer has not made it, is
-- theirs alone on Windows, and on POSIX as open as a store's directory
-- ('ParentAccess'); a build directory is that user's alone ('OwnerAccess');
-- and a lock file is the user's, SYSTEM's and the administrators' alone
-- ('createTrustedFile').
--
-- == POSIX
--
-- A mode says so: a store's directories and the parents made for them
-- take the default mode narrowed by the umask, as upstream's
-- @createDirs@ makes them (file-system.cc), and a build directory 0700, as
-- upstream's @createTempDir@ makes its build directories.
--
-- == Windows
--
-- A directory created with no security descriptor takes the access
-- control list its parent passes down, and a drive root passes down
-- modify for Authenticated Users, every signed-in user, so a store made
-- that way under the default @C:\\nix\\store@ would let any of them
-- change, replace or delete store paths and the database, and change a
-- build while it runs.  Each directory is created instead with a
-- protected DACL, one that takes nothing from its parent, in the one
-- CreateDirectoryW call that makes it, so it never exists with the list
-- its parent would pass down.  Every grant is inherited by the files and
-- directories made under it (@OICI@), so a store path or a build's tree
-- is covered too.  A lock file is not: it is created with a protected
-- DACL of its own, in the one CreateFileW call that makes it, which grants
-- the accounts a store directory grants full control and no one else
-- anything, since a lock can be taken through a handle opened only to
-- read.
--
-- A store's directories grant full control to the user nova-nix runs
-- as, SYSTEM and Administrators, and read and execute to Users, naming
-- the user once when it is SYSTEM: the protected DACL install-nova-nix's
-- @install.ps1@ sets on @C:\\nix@, with the same rights, inheritance and
-- principals.  The installer sets it on @C:\\nix@, which the store then
-- inherits; nova-nix sets it on each store directory it creates, since a
-- store can be wherever @--store@ names.  A build directory grants full
-- control to that user alone.  The user is the process token's, as the
-- installer's @WindowsIdentity.GetCurrent().User@ is, and neither sets
-- the owner, which stays the token's default.
--
-- == Build accounts
--
-- Where builds run as build accounts, the local group @nixbld@'s, the
-- account nova-nix runs as is the service that keeps the store, and it
-- plays the part of the user above, as a t'StoreAccounts' value says.
-- The store's directory
-- then grants its entries to itself alone, and the group the right to
-- create files and directories in it and nothing else, so what a build
-- makes there takes its own token's default DACL rather than the store's.
-- Registering a path ('withValidPathAccess') gives each of its nodes the
-- service as owner and a protected DACL that grants the service, SYSTEM
-- and Administrators full control, Users and the group read and execute,
-- and the node's owner read-control alone ('validPathSddl'), so no build
-- changes a valid path, the build account that made it included.  A
-- machine with no such group, a single-user store's, has no build
-- accounts to grant: the store's directory passes its entries down as it
-- always has, and a registered path's DACL grants what it would inherit
-- from it, with the user as its owner.  A build directory a slot builds in
-- is given to it ('giveSlotDirectory'): a protected DACL that grants full
-- control to the service and the slot alone, passed down to what the build
-- makes, so no other account reads or changes the build while it runs.
--
-- A parent created on the way to a store grants full control to the
-- user, SYSTEM and Administrators and nothing to other users, so no
-- other user can rename it and put a store of their own in its place,
-- and nothing it holds is opened to other users unless it says so
-- itself.  The installer accepts such a @C:\\nix@, whose every entry
-- names an account it trusts, and gives it its own DACL, which adds read
-- and execute for Users.
--
-- nova-nix never changes the list of a directory that already exists;
-- the next section says when it uses one.
--
-- == A directory already there
--
-- On Windows a directory already on the way to a store, the store's
-- directory and its state directory among them, is used only when no
-- account but the user nova-nix runs as, SYSTEM and Administrators can
-- change it: one of them owns it, it has a DACL, and no allow entry of
-- any kind grants another account a right that changes it, an
-- inherit-only entry, which grants nothing on the directory itself,
-- included.  That is install-nova-nix's rule for @C:\\nix@ and what it
-- holds.  A drive root lets every signed-in user create a folder in it,
-- so where the installer never ran another user can make @C:\\nix@
-- first, and as its owner give themselves the right to delete what it
-- holds, move the store aside and put a store and database of their own
-- in its place.
--
-- The volume root itself is not checked: its default DACL lets other
-- users create folders in it but not delete or rename one already
-- there, and Windows may own it as TrustedInstaller.  Every directory
-- below it is, wherever @--store@ names the store, so a folder made at a
-- drive root that took the root's DACL, which lets other users change
-- what is made in it, is refused.  A directory is checked before
-- anything is created in it or read from it, since a database another
-- account controls is as dangerous to read as to write.  One nova-nix
-- creates passes by construction.  A link is checked as itself and not
-- followed: one another account made is refused, and where one the user
-- made leads is the user's to choose.
--
-- On POSIX nothing is checked, as upstream checks nothing: there only
-- root can create a directory in @/@.
--
-- == Handing a store to the service
--
-- A store the service keeps ('novaNixServiceSid') is owned by the
-- service and grants it what a single-user store grants its user, so that
-- the service, which runs as no one's user, is the account that writes
-- it.  'handStore' makes a store the user nova-nix runs as keeps the
-- service's, or hands it back, by replacing one account with the other in
-- the owner and the DACL of the store's root and of everything in it
-- ('handoverLayout': the store directory's parent, @C:\\nix@ by default).
-- A node that names neither account is left as it is, and one that does
-- keeps its other entries, which are written as a protected DACL of its
-- own, the form every one of a store's own directories and registered
-- paths has, so a store already handed over, or one a run stopped
-- partway through, is finished by a run again.  A node the first account
-- owns is given to Administrators, which an elevated administrator may
-- assign, when it is handed to the service, and to the user when it is
-- handed back; a node another account owns keeps its owner.  Only plain
-- allow entries are carried over: a node with a deny, audit, compound,
-- object or callback entry that it would have to rewrite is refused,
-- naming it.  A file with more than one name has one security for all of
-- them, so it is handed over only where every name is in a directory under
-- the root, and refused, naming it, where one is elsewhere.
--
-- The store must exist, which a handover to the service does not make, and
-- the root holds the store's directory alone, since a handover changes all
-- it holds ('rootForeignEntry').  No directory above the root is written.
-- Each must already be closed to every account but the service, SYSTEM and
-- Administrators, which 'checkHandover' says, since an account that can
-- change one can replace the root.  The volume's root is not one.  The
-- root, the store's directory and its state directory must also pass the
-- service's own check of a store ('securityDistrust') as the handover
-- leaves them, so that no handover leaves a store the service refuses.
--
-- A node is opened once, with the right to read and to change its
-- attributes' and security's owner and DACL and no right to its data or to
-- delete it, which a process that holds the file open could refuse to
-- share, and everything that is done to it is done through that handle.
-- The DACL is set through the handle by the kernel call that changes the
-- node alone, where the usual call passes the inheritable entries of an
-- access list on to the node's existing children, which a handover writes
-- itself.  A node that refuses the open, for want of one of those rights,
-- is refused to the handover, naming it.  A directory's entries are opened
-- by the file IDs the directory lists, never by a name looked up again, so
-- what is read is what is written even where names change meanwhile; an
-- entry listed and gone when it is opened is passed over.  A link, or any other
-- reparse point, is opened as itself, has its own security handed over,
-- and is never followed.  A volume that is not NTFS is refused, as the
-- file IDs are those of NTFS.  'checkHandover' walks the whole root and
-- writes nothing, working out each node's new descriptor and every
-- refusal, so a refusal comes before the first node changes; 'handStore'
-- then walks it again and writes, the entries of a directory before the
-- directory, and holds to the directories the first walk found.
--
-- The service's own executable must be where only SYSTEM, Administrators
-- and TrustedInstaller can change it, and it and each directory on the way
-- to it readable and runnable by the service or a group its token holds
-- ('checkServiceBinary').
--
-- == Whether this process can keep a store
--
-- 'probeStoreWriting' says whether a store's state directory can be
-- read and written, as a command that opens the store itself needs.  On
-- POSIX that is the answer @access(2)@ gives.  On Windows the directory
-- must also be granted listing and adding files and directories, which
-- the directory's access control list decides and the read-only attribute
-- does not, and every directory on the way to it must pass the rule
-- above: a store the service that keeps it created is the service's, so
-- no other process may open it directly, an elevated administrator's
-- included, and goes through the service's daemon instead.
module Nix.Store.Access
  ( -- * Who a directory is open to
    DirAccess (..),
    StoreAccounts (..),

    -- * Creating a directory
    createDirectoryWith,
    giveSlotDirectory,
    NamePrefix (..),
    createPrivateDirectory,
    createStoreDirectory,
    createStateDirectory,
    checkStateDirectory,

    -- * Creating a file
    createTrustedFile,

    -- * Whether this process can keep a store
    StoreWriting (..),
    probeStoreWriting,

    -- * A directory already there
    storeDirectories,
    stateDirectories,
    DirSecurity (..),
    AclEntry (..),
    Distrust (..),
    parseSecurityDescriptor,
    securityDistrust,
    descriptorDistrust,
    distrustMessage,

    -- * A registered path
    ValidNode (..),
    withValidPathAccess,

    -- * Handing a store to the service
    HandoverDirection (..),
    Handover (..),
    handoverFor,
    handoverUserRefusal,
    handoverEntries,
    handoverResult,
    handoverSddl,
    HandoverLayout (..),
    handoverLayout,
    rootForeignEntry,
    HandoverPlan,
    planNodes,
    checkHandover,
    handStore,
    linkedInside,
    sameDirectory,

    -- * The service's executable
    binaryDistrust,
    plainFinalPath,
    checkServiceBinary,

    -- * The Windows access control list
    Sid,
    sidFromText,
    sidText,
    accessSddl,
    validPathSddl,
    slotDirSddl,
    trustedFileSddl,
    trustedFileEntries,
    passwordFileSddl,

    -- * Win32 numbers
    errorFileNotFound,
    errorPathNotFound,
    errorInvalidName,
    fileAddFile,
    fileAddSubdirectory,

    -- * Well-known accounts
    buildersGroupName,
    localSystemSid,
    administratorsSid,
    serviceSid,
    novaNixServiceSid,
    trustedInstallerSid,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try, tryJust)
import Control.Monad (guard)
import qualified Crypto.Hash as CH
import Data.Bits (complement, shiftL, (.&.), (.|.))
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isDigit, isHexDigit, toLower)
import Data.Foldable (toList)
import Data.List (find, intercalate, nub, stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Word (Word16, Word32, Word64, Word8)
import Numeric (showHex)
import System.FilePath ((</>))
import qualified System.FilePath.Windows as Windows
import System.IO.Error (isAlreadyExistsError)
import System.Random (randomIO)

#if defined(mingw32_HOST_OS)

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isNothing)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..), CULLong (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
import Nix.Store.Win32Path (win32FilePath)
import System.Directory (doesDirectoryExist, doesPathExist)
import System.FilePath (takeDirectory)
import System.IO.Error (alreadyExistsErrorType, catchIOError, ioeSetFileName, mkIOError, modifyIOError)
import System.Win32.File (closeHandle, fILE_ATTRIBUTE_DIRECTORY, fILE_ATTRIBUTE_REPARSE_POINT)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (ErrCode, HANDLE, failUnlessSuccess, failWith, localFree)

#else

import System.Directory (createDirectoryIfMissing)
import qualified System.Posix.Directory as Posix
import System.Posix.Files (accessModes, fileAccess, ownerModes, ownerReadMode, ownerWriteMode)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)

#endif

-- ---------------------------------------------------------------------------
-- Who a directory is open to
-- ---------------------------------------------------------------------------

-- | Who a directory the store creates is open to.
data DirAccess
  = -- | Readable by every user, changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators, and on Windows a directory in which the
    -- build accounts' group, where the machine has one, may create entries
    -- and do nothing else: a store's directory.
    StoreAccess
  | -- | Readable by every user, changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators, and passing that down to all it holds: a
    -- store's state directory.
    StateAccess
  | -- | On Windows readable and changeable by the user nova-nix runs as,
    -- SYSTEM and Administrators alone, and on POSIX the mode of a store's
    -- directory: a directory created on the way to a store.
    ParentAccess
  | -- | The user nova-nix runs as alone: a build directory.
    OwnerAccess
  deriving (Eq, Show)

-- | The accounts a store's directories and registered paths name on
-- Windows, beside SYSTEM, Administrators and Users.
data StoreAccounts = StoreAccounts
  { -- | The account that keeps the store: the one nova-nix runs as, the
    -- user in a single-user store and the service where builds run as
    -- build accounts.
    saService :: !Sid,
    -- | The build accounts' local group, @nixbld@, where the machine has
    -- one, and 'Nothing' where it does not, as in a single-user store.
    saBuilders :: !(Maybe Sid)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Creating a directory
-- ---------------------------------------------------------------------------

-- | Create a directory open to whom the access says, failing with an
-- 'System.IO.Error.isAlreadyExistsError' exception when anything already
-- answers to the name, a symlink included, which is not followed.  Its
-- parent must exist.  On POSIX its mode is 0777 for 'StoreAccess',
-- 'StateAccess' and 'ParentAccess' and 0700 for 'OwnerAccess', each
-- narrowed by the umask; on Windows it is created with the protected DACL
-- 'accessSddl' describes for the t'StoreAccounts' of this machine.
createDirectoryWith :: DirAccess -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createDirectoryWith access path =
  modifyIOError (`ioeSetFileName` path) $ do
    accounts <- storeAccounts
    target <- win32FilePath path
    withCWString target $ \cTarget ->
      withCWString (T.unpack (accessSddl accounts access)) $ \cSddl ->
        failUnlessSuccess "CreateDirectory" (c_nn_dir_create_sddl cTarget cSddl)
#else
createDirectoryWith access path = Posix.createDirectory path $ case access of
  StoreAccess -> accessModes
  StateAccess -> accessModes
  ParentAccess -> accessModes
  OwnerAccess -> ownerModes
#endif

-- | Give a build directory, already made and empty, to the slot whose SID
-- is given, on Windows: the protected DACL 'slotDirSddl' describes
-- replaces its list, set on the directory itself and not on a link in its
-- place, which is not followed, and its owner stays the service.  On POSIX
-- it does nothing: a build user's directory is given by owner and group.
giveSlotDirectory :: Sid -> FilePath -> IO ()
#if defined(mingw32_HOST_OS)
giveSlotDirectory slot path = do
  service <- tokenUserSid
  withSddlDescriptor (slotDirSddl service slot) (`setEntrySecurity` path)
#else
giveSlotDirectory _ _ = pure ()
#endif

-- | The start of the name of a directory 'createPrivateDirectory' makes.
-- It has a type of its own so that it cannot be given where the directory
-- the new one goes in is.
newtype NamePrefix = NamePrefix FilePath

-- | Create a directory in the given one, open to the user nova-nix runs as
-- alone ('OwnerAccess'), and give its path.  Its name is the prefix and a
-- random number.  The create fails on a name anything answers to, a
-- symlink included, and another number is tried then, so the directory
-- is one this call made.  The given directory must exist.
createPrivateDirectory :: FilePath -> NamePrefix -> IO FilePath
createPrivateDirectory parent prefix@(NamePrefix start) = do
  number <- randomIO :: IO Word64
  let path = parent </> start <> showHex number ""
  created <- tryJust (guard . isAlreadyExistsError) (createDirectoryWith OwnerAccess path)
  either (const (createPrivateDirectory parent prefix)) (const (pure path)) created

-- | Run an action given the step that registering a path takes for each
-- of its nodes on Windows, given the kind of node it is: the node
-- itself, a link not followed, is given the service as its owner and the
-- protected DACL 'validPathSddl' describes for the t'StoreAccounts' of
-- this machine, which no build account may change.  The DACL is each
-- node's own, not one inherited from the path's root, so the walk that
-- sets it is the caller's, which does not follow a link.  On POSIX the
-- step does nothing, and the walk's own ownership change stands for it.
withValidPathAccess :: ((ValidNode -> FilePath -> IO ()) -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
withValidPathAccess use = do
  accounts <- storeAccounts
  withSddlDescriptor (validPathSddl accounts ValidDirectory) $ \directory ->
    withSddlDescriptor (validPathSddl accounts ValidLeaf) $ \leaf ->
      use $ \node -> setEntrySecurity $ case node of
        ValidDirectory -> directory
        ValidLeaf -> leaf
#else
withValidPathAccess use = use (\_ _ -> pure ())
#endif

-- | The kind of node of a registered path, by what its DACL can pass on.
data ValidNode
  = -- | A directory, whose entries pass to what it holds.
    ValidDirectory
  | -- | A file or a link, which holds nothing: Windows keeps no
    -- inheritance flags on such a node's entries, so it is given none.
    ValidLeaf
  deriving (Eq, Show)

-- | Create a store's directory, given its path, where it is missing,
-- with any missing parent of it, as @createDirectoryIfMissing True@
-- does: the directories 'createStateDirectory' creates and checks, less
-- the state directory, for what is written into a store before it is
-- opened.  On POSIX that is all it does.  On Windows the store's
-- directory is open to whom 'StoreAccess' says and each parent to whom
-- 'ParentAccess' says, and one already there is refused as
-- 'createStateDirectory' refuses one.
createStoreDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createStoreDirectory storeDir = do
  accounts <- storeAccounts
  full <- getFullPathName storeDir
  traverse_ (prepareDirectory accounts full) (storeDirectories full)
#else
createStoreDirectory = createDirectoryIfMissing True
#endif

-- | Create a store's state directory, given its path, where it is
-- missing, with the store directory it is in and any missing parent of
-- that, as @createDirectoryIfMissing True@ does.  On POSIX that is all
-- it does: the modes are the default, narrowed by the umask.  On
-- Windows it takes the directories 'stateDirectories' gives, outermost
-- first.  One that is missing is created, open to whom its access says.
-- One already there, or made by another process before this one could
-- make it, is refused unless it can be trusted with a store
-- ('descriptorDistrust'), with a 'userError' naming it and what is
-- wrong ('distrustMessage'), before anything is created in it; then
-- something other than a directory there fails with an
-- 'System.IO.Error.isAlreadyExistsError' exception naming it.
createStateDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createStateDirectory stateDir = do
  accounts <- storeAccounts
  full <- getFullPathName stateDir
  traverse_ (prepareDirectory accounts (takeDirectory full)) (stateDirectories full)
#else
createStateDirectory = createDirectoryIfMissing True
#endif

-- | Refuse a store, given its state directory, before anything is read
-- from it, as 'createStateDirectory' refuses one: on Windows each of the
-- directories it takes that exists must be trusted with a store, and one
-- that does not exist is passed over.  On POSIX it checks nothing.
checkStateDirectory :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
checkStateDirectory stateDir =
  distrustedStateDirectory stateDir >>= traverse_ (\(dir, store, reason) -> ioError (userError (distrustMessage dir store reason)))
#else
checkStateDirectory _ = pure ()
#endif

-- ---------------------------------------------------------------------------
-- Creating a file
-- ---------------------------------------------------------------------------

-- | Create a file that is not there yet open to the accounts trusted with
-- a store alone: on POSIX at 0600, narrowed by the umask, as upstream's
-- @openLockFile@ creates a lock file (pathlocks.cc), leaving a file
-- already there as it is, and on Windows with the protected DACL
-- 'trustedFileSddl' describes for the account nova-nix runs as, in the
-- one call that makes it.  On Windows a file already there that one of
-- those accounts owns is given that DACL too, and an open another
-- process's refuses for sharing is tried again.  The file is opened for
-- writing, sharing reading and writing on Windows, and closed again.
createTrustedFile :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
createTrustedFile path =
  modifyIOError (`ioeSetFileName` path) $ do
    service <- tokenUserSid
    target <- win32FilePath path
    created <-
      withCWString target $ \cTarget ->
        withCWString (T.unpack (trustedFileSddl service)) $ \cSddl ->
          alloca $ \createdOut -> do
            let attempt left = do
                  code <- c_nn_file_create_sddl cTarget cSddl createdOut
                  retried code left
                retried code left
                  | code == 0 = (/= 0) <$> peek createdOut
                  | code == errorSharingViolation && left > 1 = threadDelay createSharingDelayMicros >> attempt (left - 1)
                  | otherwise = failWith "CreateFileW" code
            attempt createSharingAttempts
    unless created (narrowTrustedFile service path)
#else
createTrustedFile path =
  openFd path WriteOnly defaultFileFlags {creat = Just (ownerReadMode .|. ownerWriteMode), cloexec = True} >>= closeFd
#endif

-- | Whether the process can keep the store whose state directory is given
-- (the module header says what that asks).  A directory that does not
-- exist, or one that cannot be examined, is not writable.
data StoreWriting
  = -- | The state directory can be read and written, and on Windows every
    -- directory on the way to it can be trusted.
    StoreWritable
  | -- | It cannot.
    StoreNotWritable
  deriving (Eq, Show)

-- | Whether this process can read and write a store's state directory,
-- given its path, so that a command may open the store itself.  On POSIX
-- it is one @access(2)@ call for reading and writing, as upstream makes
-- on its state directory, so root, whom the call lets through whatever
-- the modes say, is writable.  On Windows the answer is
-- 'StoreWritable' only when the directory's access control list grants
-- this process's token listing and adding files and subdirectories and
-- no existing directory on the way to it is distrusted for this
-- machine's accounts, as 'checkStateDirectory' would refuse the store.
-- An I\/O failure on the way is 'StoreNotWritable', never an exception.
probeStoreWriting :: FilePath -> IO StoreWriting
#if defined(mingw32_HOST_OS)
probeStoreWriting stateDir = either (const StoreNotWritable) writingOf <$> (try allowed :: IO (Either IOException Bool))
  where
    allowed = directoryChangeable stateDir >>= changeable
    changeable True = isNothing <$> distrustedStateDirectory stateDir
    changeable False = pure False
#else
probeStoreWriting stateDir = either (const StoreNotWritable) writingOf <$> (try (fileAccess stateDir readable writable searchable) :: IO (Either IOException Bool))
  where
    -- The modes access(2) is asked about: read and write, not search.
    readable = True
    writable = True
    searchable = False
#endif

-- | 'StoreWritable' for a yes.
writingOf :: Bool -> StoreWriting
writingOf True = StoreWritable
writingOf False = StoreNotWritable

#if defined(mingw32_HOST_OS)

foreign import ccall unsafe "nn_winfs.h nn_token_user_sid"
  c_nn_token_user_sid :: Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_dir_create_sddl"
  c_nn_dir_create_sddl :: CWString -> CWString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_file_create_sddl"
  c_nn_file_create_sddl :: CWString -> CWString -> Ptr CInt -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_entry_security"
  c_nn_entry_security :: CWString -> Ptr (Ptr ()) -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_dir_access"
  c_nn_dir_access :: CWString -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_local_group_sid"
  c_nn_local_group_sid :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_descriptor_from_sddl"
  c_nn_descriptor_from_sddl :: CWString -> Ptr (Ptr ()) -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_entry_set_owner_dacl"
  c_nn_entry_set_owner_dacl :: CWString -> Ptr () -> Ptr CString -> IO ErrCode

-- | The accounts this machine's store names: the one this process runs
-- as, and the local group 'buildersGroupName' where there is one.
storeAccounts :: IO StoreAccounts
storeAccounts = StoreAccounts <$> tokenUserSid <*> localGroupSid buildersGroupName

-- | The SID of the local group the name names on this machine, or
-- 'Nothing' where it has no local group of that name: none at all, or an
-- account of another kind.  A failure names the call that failed.
localGroupSid :: String -> IO (Maybe Sid)
localGroupSid name =
  withCWString name $ \cName -> alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_local_group_sid cName sidOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      failWith (fromMaybe "nn_local_group_sid" call) code
    traverse readSid =<< maybePeek pure =<< peek sidOut
  where
    readSid sid = (`finally` localFree sid) $ do
      text <- T.pack <$> peekCWString sid
      maybe (ioError (userError ("the group " <> name <> " has a SID that is not one: " <> show text))) pure (sidFromText text)

-- | How many times 'createTrustedFile' tries to create a file while
-- another process holds it open without sharing it, as a scanner reading
-- a new file briefly does, and the microseconds it waits between tries.
createSharingAttempts, createSharingDelayMicros :: Int
createSharingAttempts = 20
createSharingDelayMicros = 100000

-- | @ERROR_SHARING_VIOLATION@ (winerror.h): another process has the file
-- open without sharing the access asked for.
errorSharingViolation :: ErrCode
errorSharingViolation = 32

-- | Give a file 'createTrustedFile' found already there the DACL it
-- would have been created with, when one of the accounts trusted with
-- the store owns it and its DACL is another.  Only the DACL is written,
-- so the owner stays the account that made the file.  A file another
-- account owns is left as it is: in a store with build accounts, a
-- path's lock file a build account created.
narrowTrustedFile :: Sid -> FilePath -> IO ()
narrowTrustedFile service path = do
  security <- (>>= parseSecurityDescriptor) <$> entrySecurity path
  case security of
    Just (DirSecurity (Just owner) dacl)
      | owner `elem` trustedSids service && dacl /= Just (trustedFileEntries service) ->
          withSddlDescriptor (trustedFileSddl service) (`setEntrySecurity` path)
    _ -> pure ()

-- | Run an action given the security descriptor the SDDL describes,
-- released after it.
withSddlDescriptor :: Text -> (Ptr () -> IO a) -> IO a
withSddlDescriptor sddl inner =
  withCWString (T.unpack sddl) $ \cSddl ->
    alloca $ \descriptorOut -> do
      failUnlessSuccess "ConvertStringSecurityDescriptorToSecurityDescriptorW" (c_nn_descriptor_from_sddl cSddl descriptorOut)
      bracket (peek descriptorOut) (void . localFree) inner

-- | Give the node at the path itself, a link not followed, the protected
-- DACL of the security descriptor given, and its owner when it names
-- one.  A failure names the call that failed and the path.
setEntrySecurity :: Ptr () -> FilePath -> IO ()
setEntrySecurity descriptor path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget -> alloca $ \failedOut -> do
      code <- c_nn_entry_set_owner_dacl cTarget descriptor failedOut
      when (code /= 0) $ do
        call <- maybePeek peekCString =<< peek failedOut
        failWith (fromMaybe "nn_entry_set_owner_dacl" call) code

-- | The first directory on the way to a store that exists and cannot be
-- trusted with it, given the store's state directory, the store's
-- directory it is on the way to and why, or 'Nothing' when every
-- directory that exists can ('checkStateDirectory' refuses a store for
-- the first).
distrustedStateDirectory :: FilePath -> IO (Maybe (FilePath, FilePath, Distrust))
distrustedStateDirectory stateDir = do
  accounts <- storeAccounts
  full <- getFullPathName stateDir
  fmap (\(dir, reason) -> (dir, takeDirectory full, reason)) <$> distrustedDirectories accounts (stateDirectories full)

-- | The first of the directories, in order, that exists and cannot be
-- trusted with a store kept by the accounts given, and why.
distrustedDirectories :: StoreAccounts -> [(FilePath, DirAccess)] -> IO (Maybe (FilePath, Distrust))
distrustedDirectories accounts = firstJust distrusted
  where
    distrusted (dir, access) = do
      descriptor <- entrySecurity dir
      pure ((,) dir <$> (descriptor >>= descriptorDistrust accounts access))

-- | The first answer that is not 'Nothing' of an action over a list's
-- elements in order, which runs no action after it.
firstJust :: (a -> IO (Maybe b)) -> [a] -> IO (Maybe b)
firstJust _ [] = pure Nothing
firstJust step (item : rest) = step item >>= maybe (firstJust step rest) (pure . Just)

-- | Whether the directory's access control list grants this process's
-- token listing it and adding files and subdirectories to it, which is
-- what a store's state directory is used for.  The rights are checked
-- against the list and the directory is not opened for them, since an
-- open made for backup intent passes whatever the list says for a token
-- whose backup or restore privilege is enabled, as an administrator's
-- session started over SSH has, and a write does not.  A directory that
-- does not exist, or whose list cannot be read, is a failure.
directoryChangeable :: FilePath -> IO Bool
directoryChangeable dir = do
  target <- win32FilePath dir
  withCWString target $ \cTarget ->
    alloca $ \grantedOut -> alloca $ \failedOut -> do
      code <- c_nn_dir_access cTarget (fileListDirectory .|. fromIntegral (fileAddFile .|. fileAddSubdirectory)) grantedOut failedOut
      case code of
        0 -> (/= 0) <$> peek grantedOut
        _ -> do
          call <- maybePeek peekCString =<< peek failedOut
          failWith (fromMaybe "nn_dir_access" call) code

-- | @FILE_LIST_DIRECTORY@ (winnt.h), the right a directory is opened for
-- to list it.
fileListDirectory :: CULong
fileListDirectory = 0x1

-- | Check a directory on the way to a store, given the machine's
-- accounts and the store's directory, where it exists, and create it
-- with its access where it does not ('createStateDirectory').
prepareDirectory :: StoreAccounts -> FilePath -> (FilePath, DirAccess) -> IO ()
prepareDirectory accounts store (dir, access) =
  entrySecurity dir >>= maybe (createDirectoryWith access dir `catchIOError` raced) keep
  where
    raced err
      | isAlreadyExistsError err = entrySecurity dir >>= maybe (ioError err) keep
      | otherwise = ioError err
    keep descriptor = do
      refuseUntrusted accounts access store dir descriptor
      present <- doesDirectoryExist dir
      unless present (ioError (mkIOError alreadyExistsErrorType "createDirectory" Nothing (Just dir)))

-- | Refuse the store whose directory is given, for the machine's
-- accounts, when the directory on the way to it whose access and
-- security descriptor are given cannot be trusted with it.
refuseUntrusted :: StoreAccounts -> DirAccess -> FilePath -> FilePath -> ByteString -> IO ()
refuseUntrusted accounts access store dir descriptor =
  traverse_ (ioError . userError . distrustMessage dir store) (descriptorDistrust accounts access descriptor)

-- | The security descriptor of the entry at the path itself, a link read
-- as itself and not followed, holding its owner and DACL, or 'Nothing'
-- when nothing has the name.  A failure names the call that failed and
-- the path.
entrySecurity :: FilePath -> IO (Maybe ByteString)
entrySecurity path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget ->
      alloca $ \descriptorOut -> alloca $ \lengthOut -> alloca $ \failedOut -> do
        code <- c_nn_entry_security cTarget descriptorOut lengthOut failedOut
        case code of
          0 -> bracket (peek descriptorOut) (void . localFree) $ \descriptor -> do
            size <- peek lengthOut
            Just <$> BS.packCStringLen (castPtr descriptor, fromIntegral size)
          _
            | code `elem` [errorFileNotFound, errorPathNotFound] -> pure Nothing
            | otherwise -> do
                call <- maybePeek peekCString =<< peek failedOut
                failWith (fromMaybe "nn_entry_security" call) code

-- | The user this process runs as, its token's user.  A failure names
-- the call that failed, which the shim reports beside its error.
tokenUserSid :: IO Sid
tokenUserSid =
  alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_token_user_sid sidOut failedOut
    when (code /= 0) $ do
      call <- maybePeek peekCString =<< peek failedOut
      failWith (fromMaybe "nn_token_user_sid" call) code
    bracket (peek sidOut) (void . localFree) $ \sid -> do
      text <- T.pack <$> peekCWString sid
      maybe (ioError (userError ("the process token's user SID is not a SID: " <> show text))) pure (sidFromText text)

#endif

-- ---------------------------------------------------------------------------
-- A directory already there
-- ---------------------------------------------------------------------------

-- | The directories down to a store's directory, given its full path on
-- Windows, outermost first, each with the access it is created with
-- where it is missing: the store's directory with 'StoreAccess', and
-- each parent of it with 'ParentAccess'.  The volume root, the drive
-- 'System.FilePath.Windows.splitDrive' gives, is never among them (the
-- module header says why), so a store at a drive root has none.  It
-- follows Windows' path rules on every platform.
storeDirectories :: FilePath -> [(FilePath, DirAccess)]
storeDirectories storeDir = reverse (zip (reverse below) (StoreAccess : repeat ParentAccess))
  where
    (root, rest) = Windows.splitDrive storeDir
    below = map (root Windows.</>) (scanl1 (Windows.</>) (Windows.splitDirectories rest))

-- | The directories 'storeDirectories' gives for the store directory a
-- state directory is in, given the state directory's full path on
-- Windows, then the state directory itself, with 'StateAccess'.
stateDirectories :: FilePath -> [(FilePath, DirAccess)]
stateDirectories stateDir = storeDirectories (Windows.takeDirectory stateDir) <> [(stateDir, StateAccess)]

-- | The owner and DACL of a directory, as its security descriptor holds
-- them.
data DirSecurity = DirSecurity
  { -- | The owner, 'Nothing' when the descriptor names none.
    dsOwner :: !(Maybe Sid),
    -- | The DACL's entries in order, 'Nothing' when there is no DACL or
    -- a null one, either of which lets every account do anything.
    dsDacl :: !(Maybe [AclEntry])
  }
  deriving (Eq, Show)

-- | An entry of a DACL, by what it grants.
data AclEntry
  = -- | A plain allow entry (@ACCESS_ALLOWED_ACE_TYPE@) of any inheritance,
    -- an inherit-only entry among them: its flags, the inheritance ones
    -- among them, the rights it grants and the account it grants them to.
    AllowEntry !Word8 !Word32 !Sid
  | -- | An allow entry of another type: a compound, object or callback
    -- entry, which grants its rights to its account only where its type's
    -- further conditions hold, and which nova-nix does not read beyond the
    -- account and the rights.  Its type, then what 'AllowEntry' holds.
    SpecialAllowEntry !Word8 !Word8 !Word32 !Sid
  | -- | A deny, audit or alarm entry of any kind, which grants nothing.
    OtherEntry
  | -- | An entry of any other type, given: one winnt.h numbers after the
    -- callback types, such as a mandatory label, which belongs in a
    -- SACL, or one it does not define.
    UnknownEntry !Word8
  deriving (Eq, Show)

-- | Why a directory on the way to a store, or the service's executable
-- and the directories on the way to it, cannot be trusted.
data Distrust
  = -- | Its owner, 'Nothing' for none, is not the user, SYSTEM or
    -- Administrators (for an executable, not SYSTEM, Administrators or
    -- TrustedInstaller).
    OwnedBy !(Maybe Sid)
  | -- | It has no DACL, or a null one.
    NoDacl
  | -- | Its DACL holds an 'UnknownEntry'.
    UnreadableEntry
  | -- | An allow entry grants this account, not the user, SYSTEM or
    -- Administrators, a right that changes the directory.
    WritableBy !Sid
  | -- | Its security descriptor does not parse
    -- ('parseSecurityDescriptor').
    UnreadableDescriptor
  | -- | An allow entry grants this account, which is none of the service's
    -- executable's owners, these rights that change it ('binaryDistrust').
    ChangeableBy !Sid !Word32
  | -- | An executable, or a directory on the way to it, that no entry grants
    -- reading and running to the service itself, Users, Everyone,
    -- Authenticated Users or SERVICE ('binaryDistrust').
    NotOpenToService
  deriving (Eq, Show)

-- | Why a directory with the owner and DACL given, of the access given,
-- cannot be trusted with a store for the accounts given, or 'Nothing'
-- when it can: install-nova-nix's rule, which the module header gives,
-- with the service in the user's place.  One grant to another account
-- is trusted, on the store's directory alone: the build accounts'
-- group's, to create entries in it and nothing more, applying to the
-- directory itself and passed to nothing it holds, as 'accessSddl'
-- writes it.  Of the entries that fail the rule, the first is named.
securityDistrust :: StoreAccounts -> DirAccess -> DirSecurity -> Maybe Distrust
securityDistrust accounts access (DirSecurity owner dacl)
  | not (maybe False trusted owner) = Just (OwnedBy owner)
  | otherwise = maybe (Just NoDacl) (listToMaybe . mapMaybe entryDistrust) dacl
  where
    trusted sid = sid `elem` [saService accounts, localSystemSid, administratorsSid]
    entryDistrust entry = case entry of
      AllowEntry flags rights sid -> allowDistrust flags rights sid
      SpecialAllowEntry _ flags rights sid -> allowDistrust flags rights sid
      OtherEntry -> Nothing
      UnknownEntry _ -> Just UnreadableEntry
    allowDistrust flags rights sid
      | rights .&. changeRights == 0 || trusted sid || buildersCreating flags rights sid = Nothing
      | otherwise = Just (WritableBy sid)
    buildersCreating flags rights sid =
      access == StoreAccess
        && Just sid == saBuilders accounts
        && rights .&. complement createOnly == 0
        && flags .&. passingDown == 0

-- | 'securityDistrust' of a security descriptor given as bytes, or
-- 'UnreadableDescriptor' when they are not one.
descriptorDistrust :: StoreAccounts -> DirAccess -> ByteString -> Maybe Distrust
descriptorDistrust accounts access = maybe (Just UnreadableDescriptor) (securityDistrust accounts access) . parseSecurityDescriptor

-- | @OBJECT_INHERIT_ACE@, @CONTAINER_INHERIT_ACE@ and @INHERIT_ONLY_ACE@
-- (winnt.h), the flags of an entry that passes to what a directory holds.
passingDown :: Word8
passingDown = 0x1 .|. 0x2 .|. 0x8

-- | The refusal of a store, given its directory second, for a directory
-- on the way to it, given first, that cannot be trusted with it, in
-- install-nova-nix's words where it has them.
distrustMessage :: FilePath -> FilePath -> Distrust -> String
distrustMessage dir store reason =
  dir <> " " <> distrustWhy "you, SYSTEM or Administrators" reason <> ", so the store in " <> store <> " cannot be trusted; move " <> dir <> " aside and let nova-nix or install-nova-nix create it"

-- | What is wrong with a directory or file that 'Distrust' says, to
-- follow its path, given the accounts that may own it, as the phrase that
-- follows "not to".
distrustWhy :: String -> Distrust -> String
distrustWhy trusted reason = case reason of
  OwnedBy owner -> "belongs to " <> maybe "no one" (T.unpack . sidText) owner <> ", not to " <> trusted
  NoDacl -> noDaclNode
  UnreadableEntry -> "carries an access entry of a kind nova-nix cannot read"
  WritableBy sid -> "lets " <> T.unpack (sidText sid) <> " change it"
  UnreadableDescriptor -> unreadableNode
  ChangeableBy sid rights -> "lets " <> T.unpack (sidText sid) <> " change it, granting " <> intercalate ", " (namedRights changeRightNames rights)
  NotOpenToService -> "is not open for reading and running to the service: no entry grants it to the service itself, Users, Everyone, Authenticated Users or SERVICE"

-- | The rights that let an account change a directory, install-nova-nix's
-- write rights (winnt.h).  The generic two are among them because an
-- inherit-only entry can hold them in place of the rights they map to
-- once inherited.
changeRights :: Word32
changeRights = foldl' (.|.) 0 (map fst changeRightNames)

-- | The rights of 'changeRights', each with its name in winnt.h.
changeRightNames :: [(Word32, String)]
changeRightNames =
  [ (0x2, "FILE_WRITE_DATA"), -- on a directory, adding a file
    (0x4, "FILE_APPEND_DATA"), -- on a directory, adding a subdirectory
    (0x10, "FILE_WRITE_EA"),
    (0x40, "FILE_DELETE_CHILD"),
    (0x100, "FILE_WRITE_ATTRIBUTES"),
    (0x10000, "DELETE"),
    (writeDac, "WRITE_DAC"),
    (writeOwner, "WRITE_OWNER"),
    (0x10000000, "GENERIC_ALL"),
    (0x40000000, "GENERIC_WRITE")
  ]

-- | The names, from a table of rights, of those a mask holds.
namedRights :: [(Word32, String)] -> Word32 -> [String]
namedRights table mask = [name | (right, name) <- table, mask .&. right /= 0]

-- | @WRITE_DAC@ and @WRITE_OWNER@ (winnt.h): changing a node's access
-- list and its owner.
writeDac, writeOwner :: Word32
writeDac = 0x40000
writeOwner = 0x80000

-- | The owner and DACL a self-relative security descriptor holds, the
-- form GetSecurityInfo returns one in, or 'Nothing' when the bytes are
-- not one.  The descriptor starts with its revision, its control flags
-- at byte 2, and the offsets of its owner at 4 and its DACL at 16, an
-- offset of 0 for one it does not hold; the DACL is there only when the
-- flags say so, and a DACL that is there at offset 0 is a null one.
-- Every entry of the DACL is read, as Windows keeps it.
parseSecurityDescriptor :: ByteString -> Maybe DirSecurity
parseSecurityDescriptor bytes = do
  revision <- byteAt 0 bytes
  control <- word16At 2 bytes
  ownerOffset <- word32At 4 bytes
  daclOffset <- word32At 16 bytes
  guard (revision == descriptorRevision && control .&. selfRelative /= 0)
  owner <- partAt ownerOffset sidIn
  dacl <- if control .&. daclPresent == 0 then Just Nothing else partAt daclOffset aclEntriesIn
  pure (DirSecurity owner dacl)
  where
    partAt offset parse
      | offset == 0 = Just Nothing
      | otherwise = Just <$> parse (BS.drop (fromIntegral offset) bytes)

-- | The SID the bytes start with: its revision, 1, the count of its
-- subauthorities, its identifier authority in six bytes, the most
-- significant first, then each subauthority in four, the least
-- significant first.  It is written as ConvertSidToStringSidW writes it,
-- so a SID 'sidFromText' does not accept is no SID here either.
sidIn :: ByteString -> Maybe Sid
sidIn bytes = do
  revision <- byteAt 0 bytes
  count <- byteAt 1 bytes
  guard (revision == sidRevision)
  authority <- foldl' (\value byte -> value * 256 + toInteger byte) 0 <$> traverse (`byteAt` bytes) [2 .. sidHeaderSize - 1]
  subauthorities <- traverse (\index -> word32At (sidHeaderSize + 4 * index) bytes) [0 .. fromIntegral count - 1]
  sidFromText (sidRevisionPrefix <> authorityText authority <> foldMap (("-" <>) . T.pack . show) subauthorities)
  where
    authorityText value
      | value < fieldLimit = T.pack (show value)
      | otherwise = "0x" <> T.justifyRight wideAuthorityDigits '0' (T.pack (showHex value ""))

-- | The entries of the ACL the bytes start with: its header gives its
-- size at byte 2 and its count of entries at 4, and the entries follow
-- it, each led by its type and, at its byte 2, its own size.  An entry
-- that runs past the ACL, or an ACL past the bytes, is not one.
aclEntriesIn :: ByteString -> Maybe [AclEntry]
aclEntriesIn bytes = do
  size <- fromIntegral <$> word16At 2 bytes
  count <- fromIntegral <$> word16At 4 bytes
  guard (size >= aclHeaderSize && BS.length bytes >= size)
  entriesIn count (BS.drop aclHeaderSize (BS.take size bytes))
  where
    entriesIn :: Int -> ByteString -> Maybe [AclEntry]
    entriesIn count rest
      | count <= 0 = Just []
      | otherwise = do
          size <- fromIntegral <$> word16At 2 rest
          guard (size >= aceHeaderSize && BS.length rest >= size)
          entry <- entryIn (BS.take size rest)
          (entry :) <$> entriesIn (count - 1) (BS.drop size rest)

-- | An entry of a DACL, given its bytes: one of a type winnt.h lays out
-- has its access mask after its header and a SID after that, where its
-- layout says.
entryIn :: ByteString -> Maybe AclEntry
entryIn entry = do
  kind <- byteAt 0 entry
  case entryLayout kind of
    Nothing -> Just (UnknownEntry kind)
    Just layout -> do
      flags <- byteAt 1 entry
      rights <- word32At aceHeaderSize entry
      sidStart <- sidOffset layout
      sid <- sidIn (BS.drop sidStart entry)
      Just (entryOf kind flags rights sid)
  where
    entryOf kind flags rights sid
      | kind == accessAllowedType = AllowEntry flags rights sid
      | kind `elem` allowTypes = SpecialAllowEntry kind flags rights sid
      | otherwise = OtherEntry
    sidOffset layout = case layout of
      CommonLayout -> Just 8
      CompoundLayout -> Just 12
      -- The flags, after the mask, say which of the two object type
      -- GUIDs come before the SID.
      ObjectLayout -> do
        flags <- word32At 8 entry
        let present flag = flags .&. flag /= 0
        Just (12 + guidSize * length (filter present [aceObjectTypePresent, aceInheritedObjectTypePresent]))

-- | Where an entry's SID starts, by the structure winnt.h lays its type
-- out as.
data EntryLayout
  = -- | @ACCESS_ALLOWED_ACE@: the SID after the mask.
    CommonLayout
  | -- | @ACCESS_ALLOWED_COMPOUND_ACE@: the SID after the mask, the
    -- compound type and a reserved field.
    CompoundLayout
  | -- | @ACCESS_ALLOWED_OBJECT_ACE@: the SID after the mask, the flags
    -- and the object type GUIDs the flags say are there.
    ObjectLayout

-- | The layout of an entry of the type given, for each type winnt.h
-- defines for a DACL; 'Nothing' for any other.
entryLayout :: Word8 -> Maybe EntryLayout
entryLayout kind
  | kind `elem` commonTypes = Just CommonLayout
  | kind == compoundType = Just CompoundLayout
  | kind `elem` objectTypes = Just ObjectLayout
  | otherwise = Nothing

-- | The entry types winnt.h lays out as @ACCESS_ALLOWED_ACE@: allow,
-- deny, audit and alarm (0 to 3), and their callback forms (9, 10, 13
-- and 14).
commonTypes :: [Word8]
commonTypes = [0x0, 0x1, 0x2, 0x3, 0x9, 0xA, 0xD, 0xE]

-- | @ACCESS_ALLOWED_COMPOUND_ACE_TYPE@ (winnt.h).
compoundType :: Word8
compoundType = 0x4

-- | The object entry types (winnt.h): allow, deny, audit and alarm (5 to
-- 8), and their callback forms (11, 12, 15 and 16).
objectTypes :: [Word8]
objectTypes = [0x5, 0x6, 0x7, 0x8, 0xB, 0xC, 0xF, 0x10]

-- | The allow types among them: @ACCESS_ALLOWED_ACE_TYPE@, the compound
-- type, @ACCESS_ALLOWED_OBJECT_ACE_TYPE@ and the callback forms of the
-- first and the last.
allowTypes :: [Word8]
allowTypes = [accessAllowedType, compoundType, 0x5, 0x9, 0xB]

-- | @ACCESS_ALLOWED_ACE_TYPE@ (winnt.h), the plain allow entry.
accessAllowedType :: Word8
accessAllowedType = 0x0

-- | @SECURITY_DESCRIPTOR_REVISION@ (winnt.h).
descriptorRevision :: Word8
descriptorRevision = 1

-- | @SE_SELF_RELATIVE@ and @SE_DACL_PRESENT@ (winnt.h), the control flags
-- saying the descriptor holds offsets and that it has a DACL.
selfRelative, daclPresent :: Word16
selfRelative = 0x8000
daclPresent = 0x4

-- | @SID_REVISION@ (winnt.h).
sidRevision :: Word8
sidRevision = 1

-- | The bytes of a SID before its subauthorities: its revision, its
-- count and its identifier authority.
sidHeaderSize :: Int
sidHeaderSize = 8

-- | The size of an ACL's header and of an entry's header (winnt.h's
-- @ACL@ and @ACE_HEADER@).
aclHeaderSize, aceHeaderSize :: Int
aclHeaderSize = 8
aceHeaderSize = 4

-- | The size of a GUID, and @ACE_OBJECT_TYPE_PRESENT@ and
-- @ACE_INHERITED_OBJECT_TYPE_PRESENT@ (winnt.h), the flags saying an
-- object entry holds one for its object type and one for its inherited
-- object type.
guidSize :: Int
guidSize = 16

aceObjectTypePresent, aceInheritedObjectTypePresent :: Word32
aceObjectTypePresent = 0x1
aceInheritedObjectTypePresent = 0x2

-- | The byte, and the 16-bit and 32-bit little-endian words, at an
-- offset into the bytes, or 'Nothing' past their end.
byteAt :: Int -> ByteString -> Maybe Word8
byteAt offset bytes = BS.indexMaybe bytes offset

word16At :: Int -> ByteString -> Maybe Word16
word16At offset bytes = do
  low <- byteAt offset bytes
  high <- byteAt (offset + 1) bytes
  Just (fromIntegral low .|. fromIntegral high `shiftL` 8)

word32At :: Int -> ByteString -> Maybe Word32
word32At offset bytes = do
  low <- word16At offset bytes
  high <- word16At (offset + 2) bytes
  Just (fromIntegral low .|. fromIntegral high `shiftL` 16)

-- ---------------------------------------------------------------------------
-- Handing a store to the service
-- ---------------------------------------------------------------------------

-- | Which way a store is handed: from the user nova-nix runs as to the
-- service ('novaNixServiceSid'), or back.
data HandoverDirection
  = -- | The service keeps the store in the user's place.
    ToService
  | -- | The user keeps the store in the service's place.
    FromService
  deriving (Eq, Show)

-- | The accounts one hand over of a store is between: the one that
-- keeps it, the one that is to, and who owns the nodes the first owned.
data Handover = Handover
  { -- | The account that keeps the store now: it is replaced.
    hoFrom :: !Sid,
    -- | The account that is to keep it.
    hoTo :: !Sid,
    -- | The owner of a node the first account owns: an account the one
    -- that hands the store over may assign.
    hoOwner :: !Sid
  }
  deriving (Eq, Show)

-- | The hand over a direction is, for the user nova-nix runs as.  To the
-- service, the user's nodes become Administrators', which a token that
-- holds the group enabled for ownership may assign to any node it can
-- change, where the service's SID is one only a process with the restore
-- privilege may assign.  Back, the service's nodes become the user's, who
-- may always assign themselves.  A node another account owns keeps its
-- owner either way.
handoverFor :: HandoverDirection -> Sid -> Handover
handoverFor ToService user = Handover {hoFrom = user, hoTo = novaNixServiceSid, hoOwner = administratorsSid}
handoverFor FromService user = Handover {hoFrom = novaNixServiceSid, hoTo = user, hoOwner = user}

-- | Why a handover is refused to the account that runs it, or 'Nothing'
-- for one it is made for: SYSTEM, Administrators and the service are
-- accounts a store already trusts and a handover never replaces, so one
-- run as any of them would replace the account it hands the store over
-- from with itself.
handoverUserRefusal :: Sid -> Maybe String
handoverUserRefusal user
  | user `elem` trustedSids novaNixServiceSid = Just ("this runs as " <> T.unpack (sidText user) <> ", an account every store already trusts, whose entries a handover would replace; run it as the user whose store it is")
  | otherwise = Nothing

-- | The entries a DACL holds once the account that is replaced is the
-- one that replaces it, in their order, an entry that then repeats an
-- earlier one dropped, and none of them marked inherited, since the DACL
-- they are written in is protected.  'Nothing' when one of them is not a
-- plain allow entry: a deny, audit, alarm, compound, object, callback or
-- unknown entry is not carried over, since its type and conditions are
-- not kept.
handoverEntries :: Handover -> [AclEntry] -> Maybe [AclEntry]
handoverEntries handover = fmap (nub . map replaced) . traverse allowed
  where
    allowed entry = case entry of
      AllowEntry flags rights sid -> Just (AllowEntry (flags .&. complement inheritedAce) rights sid)
      _ -> Nothing
    replaced entry = case entry of
      AllowEntry flags rights sid
        | sid == hoFrom handover -> AllowEntry flags rights (hoTo handover)
      _ -> entry

-- | The owner and DACL a node is to have once the accounts are handed
-- over, or 'Nothing' when it names neither as its owner or in its DACL,
-- so there is nothing to change.  It is the DACL of the node with the
-- first account in place of the second, and its owner only where that is
-- the first account ('hoOwner').  A reason, to follow the node's path,
-- where the node cannot be carried over: it has no DACL, or an entry that
-- 'handoverEntries' does not carry.
handoverResult :: Handover -> DirSecurity -> Either String (Maybe DirSecurity)
handoverResult handover (DirSecurity owner dacl)
  | not (ownsNode || namesAccount) = Right Nothing
  | otherwise = case dacl of
      Nothing -> Left noDaclNode
      Just entries -> maybe (Left uncarriableNode) (Right . Just . DirSecurity newOwner . Just) (handoverEntries handover entries)
  where
    ownsNode = owner == Just (hoFrom handover)
    namesAccount = maybe False (any names) dacl
    names entry = case entry of
      AllowEntry _ _ sid -> sid == hoFrom handover
      SpecialAllowEntry _ _ _ sid -> sid == hoFrom handover
      _ -> False
    newOwner
      | ownsNode = Just (hoOwner handover)
      | otherwise = owner

-- | The security descriptor, in SDDL, a node is to have once the accounts
-- are handed over ('handoverResult'), or 'Nothing' when there is nothing
-- to change: its DACL, protected, and its owner only where that changes.
-- A reason, to follow the node's path, where the node cannot be carried
-- over.
handoverSddl :: Handover -> DirSecurity -> Either String (Maybe Text)
handoverSddl handover security@(DirSecurity owner _) = handoverResult handover security >>= traverse descriptor
  where
    descriptor (DirSecurity _ Nothing) = Left noDaclNode
    descriptor (DirSecurity newOwner (Just entries)) = case traverse entrySddl entries of
      Just grants -> Right (ownerSddl newOwner <> protectedDacl <> mconcat grants)
      Nothing -> Left uncarriableNode
    ownerSddl newOwner
      | newOwner /= owner = maybe "" (("O:" <>) . sidText) newOwner
      | otherwise = ""

-- | An allow entry as SDDL writes it, its flags as the letters SDDL gives
-- the inheritance bits, or 'Nothing' for an entry of another kind.
entrySddl :: AclEntry -> Maybe Text
entrySddl entry = case entry of
  AllowEntry flags rights sid -> Just ("(A;" <> aceFlagsSddl flags <> ";0x" <> T.pack (showHex rights "") <> ";;;" <> sidText sid <> ")")
  _ -> Nothing

-- | The letters SDDL writes an entry's inheritance flags as.
aceFlagsSddl :: Word8 -> Text
aceFlagsSddl flags = T.concat [letters | (bit, letters) <- inheritanceLetters, flags .&. bit /= 0]

-- | @OBJECT_INHERIT_ACE@, @CONTAINER_INHERIT_ACE@,
-- @NO_PROPAGATE_INHERIT_ACE@ and @INHERIT_ONLY_ACE@ (winnt.h), with the
-- letters SDDL writes them as.
inheritanceLetters :: [(Word8, Text)]
inheritanceLetters = [(0x1, "OI"), (0x2, "CI"), (0x4, "NP"), (0x8, "IO")]

-- | @INHERITED_ACE@ (winnt.h): the entry came from the node's parent.
inheritedAce :: Word8
inheritedAce = 0x10

-- | What a node's security descriptor is when it cannot be read as the
-- owner and DACL it holds, as a refusal says it.
unreadableNode :: String
unreadableNode = "has a security descriptor nova-nix cannot read"

-- | What a node with no DACL is, as a refusal says it, to follow the
-- node's path.
noDaclNode :: String
noDaclNode = "has no DACL, which lets every account change it"

-- | What a node with an access entry that is not a plain allow entry is
-- to a handover, as a refusal says it, to follow the node's path.
uncarriableNode :: String
uncarriableNode = "carries an access entry of a kind nova-nix cannot carry over, as it carries plain allow entries only"

-- | The directories a handover of a store is made of.
data HandoverLayout = HandoverLayout
  { -- | The directories above the root, below the drive's root,
    -- outermost first.  None is written; each must already be closed to
    -- every account but the service, SYSTEM and Administrators.
    hlAbove :: ![FilePath],
    -- | The root: the directory the handover walks, and changes with all
    -- it holds.
    hlRoot :: !FilePath,
    -- | The store's directory: the root, or the one directory the root
    -- holds.
    hlStore :: !FilePath
  }
  deriving (Eq, Show)

-- | The layout of the handover of the store whose directory is given, in
-- full: its root is the store directory's parent, @C:\\nix@ for the
-- default store, which the installer and nova-nix make for the store and
-- is the store's own, and the store directory itself where that parent
-- is the drive's root, which is no directory to hand over.  'Nothing' for
-- a path with no directory below the drive's root, the drive's root
-- itself.  It follows Windows' path rules on every platform.
handoverLayout :: FilePath -> Maybe HandoverLayout
handoverLayout store = case reverse (map fst (storeDirectories store)) of
  [] -> Nothing
  [only] -> Just (HandoverLayout [] only only)
  deepest : parent : above -> Just (HandoverLayout (reverse above) parent deepest)

-- | The first of the entries a store's root holds that is not the store's
-- directory, which the root may hold alone: a handover changes everything
-- under the root, so a root with another entry in it would hand that over
-- too.  Names compare without regard to case, as Windows compares them.
-- A root that is the store directory holds the store, and no entry of it
-- is foreign.
rootForeignEntry :: HandoverLayout -> [FilePath] -> Maybe FilePath
rootForeignEntry layout entries
  | hlRoot layout == hlStore layout = Nothing
  | otherwise = find (not . sameName storeName) entries
  where
    storeName = Windows.takeFileName (hlStore layout)
    sameName first second = map toLower first == map toLower second

-- | Whether two spellings are one directory, as Windows compares them:
-- without regard to case, to the separators used, or to a separator
-- ending the path.  Two spellings of one directory that differ in any
-- other way, as a link does, are two.
sameDirectory :: FilePath -> FilePath -> Bool
sameDirectory first second = comparable first == comparable second
  where
    comparable = map toLower . Windows.dropTrailingPathSeparator . Windows.normalise

-- | What a read-only pass over a store found, which the pass that writes
-- holds to: how many nodes it would rewrite, and which directories the
-- root holds.
data HandoverPlan
  = HandoverPlan
      -- | The nodes the pass would rewrite.
      !Int
      -- | The record numbers of the root and of every directory below it
      -- that the pass entered.
      !(Set Word64)
  deriving (Eq, Show)

-- | How many nodes the pass that found a plan would rewrite.
planNodes :: HandoverPlan -> Int
planNodes (HandoverPlan nodes _) = nodes

-- | Whether every directory that holds a name of a file is among the
-- directories of the root, each given by its whole file reference number,
-- the count of the times its record was reused included, so that a
-- directory whose record has been reused is another directory.  A file
-- has one security for all its names, so handing it over would hand over
-- a name outside the root too.
linkedInside :: Set Word64 -> [Word64] -> Bool
linkedInside directories = all (`Set.member` directories)

-- | Whether the store whose state directory is given can be handed over
-- in the direction given, and what a pass that hands it over holds to, or
-- why it cannot.  Nothing is written: every node under the store's root
-- is read and its new descriptor, and each reason a node cannot be carried
-- over, worked out first, so that a refusal comes before the first node
-- changes.  The store is the state directory's parent, and the root is
-- the store's parent ('handoverLayout').
--
-- A handover to the service needs the store, which it does not make, to
-- exist; the directories above the root closed to every account but the
-- service, SYSTEM and Administrators already, since none is changed; the
-- root to hold nothing but the store's directory ('rootForeignEntry'); and
-- the root, the store's directory and its state directory to pass the
-- service's own check of a store ('securityDistrust') as the handover
-- leaves them, so that an install cannot succeed with a store the service
-- then refuses.  A handover back of a root that does not exist hands
-- nothing back.  Every node must be open to the process for reading and
-- changing its owner and DACL, a file with more than one name must have
-- every name under the root, and the volume must be NTFS, whose file IDs
-- a directory's entries are opened by.  Either direction is refused to an
-- account no handover is made for ('handoverUserRefusal').  A failure to
-- read a node is thrown, naming it.  On POSIX nothing is handed over, so
-- nothing is refused.
checkHandover :: HandoverDirection -> FilePath -> IO (Either String HandoverPlan)

-- | Hand over the store whose state directory is given, in the direction
-- given (the module header says what it does to each node), holding to
-- the plan 'checkHandover' made of it, and say how many nodes it rewrote:
-- 0 for a store already handed over, so a second run changes nothing.  The
-- user is the one nova-nix runs as, and its process must hold the rights
-- to change every node: an elevated administrator's does.  A node that
-- cannot be carried over, and a file with a name in a directory the plan
-- did not find under the root, fail the run naming the node, and a node
-- that cannot be written throws; the nodes below it are handed over
-- already, and a run again finishes them.  On POSIX it does nothing.
handStore :: HandoverPlan -> HandoverDirection -> FilePath -> IO (Either String Int)

#if defined(mingw32_HOST_OS)

-- | What a node's refusal says a file with a name outside the root is,
-- to follow the file's path.
linkedOutsideNode :: String
linkedOutsideNode = "has another name outside the root, and its security is one for every name, so handing it over would hand over that name too; remove the other name first"

checkHandover direction stateDir = runExceptT (handoverPass Preview direction stateDir)

handStore plan direction stateDir = fmap planNodes <$> runExceptT (handoverPass (Apply plan) direction stateDir)

-- | Whether a pass over the store writes what it works out.
data Pass
  = -- | It reads every node and writes none.
    Preview
  | -- | It writes each node that is to change, and holds to what a preview
    -- found.
    Apply !HandoverPlan

-- | What a walk over a store works from.
data Env = Env
  { envPass :: !Pass,
    envHandover :: !Handover,
    envLayout :: !HandoverLayout,
    -- | The directories the service checks before it serves a store, each
    -- with the access it requires of it, which a preview for the service
    -- checks as the handover leaves them; none otherwise.
    envServiceChecks :: ![(FilePath, DirAccess)],
    -- | The accounts those checks are made for.
    envAccounts :: !StoreAccounts
  }

-- | What a walk over a part of the store found.
data Walk = Walk
  { -- | The nodes it rewrote, or on a preview would have.
    wkNodes :: !Int,
    -- | The file reference number of each directory it entered.
    wkDirectories :: !(Set Word64),
    -- | The files it found with more than one name, with the file
    -- reference number of the directory each name is in, where it could
    -- not yet tell whether every one is under the root.
    wkLinked :: ![(FilePath, [Word64])]
  }

instance Semigroup Walk where
  first <> second = Walk (wkNodes first + wkNodes second) (wkDirectories first <> wkDirectories second) (wkLinked first <> wkLinked second)

instance Monoid Walk where
  mempty = Walk 0 Set.empty []

-- | One pass of a handover: the account that runs it, the layout of the
-- store, the directories above its root, and the walk below.
handoverPass :: Pass -> HandoverDirection -> FilePath -> ExceptT String IO HandoverPlan
handoverPass pass direction stateDir = do
  user <- liftIO tokenUserSid
  forM_ (handoverUserRefusal user) throwError
  state <- liftIO (getFullPathName stateDir)
  let store = takeDirectory state
  layout <- maybe (throwError (store <> " is a drive's root, which is no store directory to hand over")) pure (handoverLayout store)
  rootThere <- liftIO (doesPathExist (hlRoot layout))
  case direction of
    ToService -> do
      storeThere <- liftIO (doesPathExist (hlStore layout))
      unless (rootThere && storeThere) (throwError (missingStore (hlStore layout)))
      closedAbove layout
      builders <- liftIO (localGroupSid buildersGroupName)
      let checks = case pass of
            Preview -> serviceChecks layout state
            Apply _ -> []
      walkStore (Env pass (handoverFor direction user) layout checks (StoreAccounts novaNixServiceSid builders))
    FromService
      | rootThere -> walkStore (Env pass (handoverFor direction user) layout [] serviceAlone)
      | otherwise -> pure (HandoverPlan 0 Set.empty)
  where
    serviceAlone = StoreAccounts novaNixServiceSid Nothing

-- | Why a store that does not exist is refused a handover to the service,
-- given its directory.
missingStore :: FilePath -> String
missingStore store = store <> " does not exist, and install hands over a store that is there and makes none; use the store once with nova-nix, which makes it, and run install again"

-- | The directories the service checks of a store before it serves it, by
-- path, given the layout of the handover and the store's state directory:
-- the root, where it is not the store's directory, and the store's
-- directory and its state directory, each with the access the service
-- requires of it ('storeDirectories', 'stateDirectories').
serviceChecks :: HandoverLayout -> FilePath -> [(FilePath, DirAccess)]
serviceChecks layout state =
  [(hlRoot layout, ParentAccess) | hlRoot layout /= hlStore layout] <> [(hlStore layout, StoreAccess), (state, StateAccess)]

-- | Fail where a directory above the root of a handover could be changed
-- by an account other than the service, SYSTEM and Administrators, which
-- could then replace the root.  Those are the directories the service's
-- own check of a store accepts above it.
closedAbove :: HandoverLayout -> ExceptT String IO ()
closedAbove layout = do
  found <- liftIO (distrustedDirectories (StoreAccounts novaNixServiceSid Nothing) [(dir, ParentAccess) | dir <- hlAbove layout])
  forM_ found $ \(dir, reason) ->
    throwError (dir <> " " <> distrustWhy "the service, SYSTEM or Administrators" reason <> ", and it is above " <> hlRoot layout <> ", which the service is to keep: a handover changes no directory above the root, and an account that can change one can replace the root; make it changeable by administrators alone first")

-- | Walk the tree below the root of the layout, which must be a directory
-- on an NTFS volume, handing each node over, the entries of a directory
-- before it, and say what was found.  A node is opened once and
-- everything is done through its handle; a directory's entries are
-- opened by the file IDs it lists them with and by no name.
walkStore :: Env -> ExceptT String IO HandoverPlan
walkStore env = ExceptT . withNodeAt root $ \node -> runExceptT $ do
  info <- liftIO (nodeInfo root node)
  case nodeKind (niAttributes info) of
    LeafNode -> throwError (root <> " is not a directory, or is a link, which a handover does not follow")
    DirectoryNode -> pure ()
  volume <- liftIO (nodeVolume root node)
  forM_ (volumeRefusal root volume) throwError
  walk <- visit env root node
  forM_ (find (not . linkedInside (wkDirectories walk) . snd) (wkLinked walk)) $ \(file, _) ->
    throwError (file <> " " <> linkedOutsideNode)
  pure (HandoverPlan (wkNodes walk) (wkDirectories walk))
  where
    root = hlRoot (envLayout env)

-- | Which file system a node's volume has.
data Volume
  = NtfsVolume
  | -- | ReFS, which a Dev Drive is.
    ReFsVolume
  | OtherVolume

-- | Why a handover is refused for the root on the volume given, or
-- 'Nothing' for NTFS.
volumeRefusal :: FilePath -> Volume -> Maybe String
volumeRefusal root volume = case volume of
  NtfsVolume -> Nothing
  ReFsVolume -> Just (root <> " is on a ReFS volume, as a Dev Drive is, whose 128-bit file IDs a handover cannot open a directory's entries by; keep the store on an NTFS volume")
  OtherVolume -> Just (root <> " is not on an NTFS volume, whose file IDs a handover opens a directory's entries by")

-- | What a node is to a walk.
data NodeKind
  = -- | A directory, whose entries the walk visits.
    DirectoryNode
  | -- | A file, a link, or any other reparse point, which the walk does not
    -- enter: what a link leads to is not the store's.  Its own security
    -- is handed over.
    LeafNode

-- | What a node with the attributes given is.
nodeKind :: Word32 -> NodeKind
nodeKind attributes
  | attributes .&. fILE_ATTRIBUTE_REPARSE_POINT /= 0 = LeafNode
  | attributes .&. fILE_ATTRIBUTE_DIRECTORY /= 0 = DirectoryNode
  | otherwise = LeafNode

-- | Hand over the node at the path, which is open as given, and what is
-- under it, and say what was found.
visit :: Env -> FilePath -> Node -> ExceptT String IO Walk
visit env path node = do
  info <- liftIO (nodeInfo path node)
  case nodeKind (niAttributes info) of
    LeafNode -> do
      linked <- linkedNames env path node info
      own <- handoverNode env path node
      pure (linked <> nodesWalk own)
    DirectoryNode -> do
      children <- liftIO (nodeChildren path node)
      vetRoot env path children
      inside <- traverse (visitChild env path node) children
      own <- handoverNode env path node
      pure (mconcat inside <> nodesWalk own <> directoryWalk (niId info))

-- | A walk that rewrote the number of nodes given.
nodesWalk :: Int -> Walk
nodesWalk count = Walk count Set.empty []

-- | A walk that entered the directory with the file ID given.
directoryWalk :: Word64 -> Walk
directoryWalk identifier = Walk 0 (Set.singleton identifier) []

-- | A walk that found the file at the path, which has a name in each of
-- the directories with the file reference numbers given.
linkedWalk :: FilePath -> [Word64] -> Walk
linkedWalk path parents = Walk 0 Set.empty [(path, parents)]

-- | Where the other names of a file with more than one are.  A preview
-- notes them, to compare with the directories it finds in all; the pass
-- that writes holds to the directories the preview found, and refuses a
-- file with a name anywhere else, naming it.
linkedNames :: Env -> FilePath -> Node -> NodeInfo -> ExceptT String IO Walk
linkedNames env path node info
  | niNames info <= 1 = pure mempty
  | otherwise = do
      parents <- liftIO (nodeLinkParents path node)
      -- Windows may list fewer names than a file has, none at all where
      -- memory runs short, so a file whose names are not all listed is
      -- refused, as its unlisted names cannot be checked.
      when (length parents /= fromIntegral (niNames info)) $
        throwError (path <> " has " <> show (niNames info) <> " names and Windows listed " <> show (length parents) <> ", so not every name can be checked to be under the root")
      case envPass env of
        Preview -> pure (linkedWalk path parents)
        Apply (HandoverPlan _ directories) -> do
          unless (linkedInside directories parents) (throwError (path <> " " <> linkedOutsideNode))
          pure mempty

-- | Refuse a root that holds an entry other than the store's directory,
-- given the root's entries, as 'rootForeignEntry' says.
vetRoot :: Env -> FilePath -> [Child] -> ExceptT String IO ()
vetRoot env path children
  | path /= hlRoot layout = pure ()
  | otherwise = forM_ (rootForeignEntry layout (map childName children)) $ \entry ->
      throwError (path </> entry <> " is not the store, and " <> path <> " holds the store's directory alone, since a handover changes everything under it; move " <> entry <> " out of " <> path <> " first")
  where
    layout = envLayout env

-- | 'visit' of an entry of the directory at the path, opened through the
-- directory's handle.  An entry that was listed and is gone when it is
-- opened is passed over, and one it is refused is a refusal.
visitChild :: Env -> FilePath -> Node -> Child -> ExceptT String IO Walk
visitChild env parent parentNode child = do
  opened <- liftIO (withChildNode parentNode child (runExceptT . visit env path))
  case opened of
    Right walked -> either throwError pure walked
    Left (called, code)
      | code `elem` entryGone -> pure mempty
      | code == errorAccessDenied -> throwError (path <> " cannot be opened: access is denied")
      | otherwise -> liftIO (modifyIOError (`ioeSetFileName` path) (failWith called code))
  where
    path = parent </> childName child

-- | The errors opening an entry by its file ID answers when it is no
-- longer there: @ERROR_FILE_NOT_FOUND@, and @ERROR_INVALID_PARAMETER@ for
-- an ID no file has any more.
entryGone :: [ErrCode]
entryGone = [errorFileNotFound, errorInvalidParameter]

-- | @ERROR_INVALID_PARAMETER@.
errorInvalidParameter :: ErrCode
errorInvalidParameter = 87

-- | @ERROR_ACCESS_DENIED@ (winerror.h).
errorAccessDenied :: ErrCode
errorAccessDenied = 5

-- | Hand over the one node at the path, open as given: 1 where it names
-- the first account and was, or on a preview would be, rewritten, 0
-- where it did not.  A node that cannot be carried over ('handoverResult')
-- is refused, naming it, and so is one the service would refuse as the
-- handover leaves it, where the preview is of a handover to the service
-- and the node is one of the directories the service checks.
handoverNode :: Env -> FilePath -> Node -> ExceptT String IO Int
handoverNode env path node = do
  bytes <- liftIO (nodeSecurity path node)
  security <- maybe (throwError (path <> " " <> unreadableNode)) pure (parseSecurityDescriptor bytes)
  changed <- either refuse pure (handoverResult (envHandover env) security)
  forM_ (watchedAccess env path) $ \access ->
    forM_ (securityDistrust (envAccounts env) access (fromMaybe security changed)) (throwError . serviceRefusal path)
  case (envPass env, changed) of
    (Apply _, Just _) -> do
      sddl <- either refuse pure (handoverSddl (envHandover env) security)
      forM_ sddl (\text -> liftIO (withSddlDescriptor text (setNodeSecurity path node)))
    _ -> pure ()
  pure (maybe 0 (const 1) changed)
  where
    refuse :: String -> ExceptT String IO a
    refuse reason = throwError (path <> " " <> reason)

-- | The access the service requires of the directory at the path, where
-- it is one the service checks.
watchedAccess :: Env -> FilePath -> Maybe DirAccess
watchedAccess env path = snd <$> find (sameDirectory path . fst) (envServiceChecks env)

-- | The refusal of a directory the service would refuse once handed over,
-- given its path and why.
serviceRefusal :: FilePath -> Distrust -> String
serviceRefusal path reason =
  path <> " " <> distrustWhy "the service, SYSTEM or Administrators" reason <> " as the handover leaves it, and the service refuses a store whose directories any other account can change; correct that first"

-- | An open filesystem node, as nn_winfs opens one.
newtype Node = Node HANDLE

-- | An entry a directory lists: the file ID it is opened by, whether it is
-- a directory, and its name.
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

foreign import ccall unsafe "nn_winfs.h nn_node_open"
  c_nn_node_open :: CWString -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_open_child"
  c_nn_node_open_child :: HANDLE -> CULLong -> CInt -> Ptr HANDLE -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_node_info"
  c_nn_node_info :: HANDLE -> Ptr CULong -> Ptr CULong -> Ptr CULLong -> Ptr CString -> IO ErrCode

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
    modifyIOError (`ioeSetFileName` path) (failWith called code)

-- | Run an action on the node at the path, which is closed after it.
withNodeAt :: FilePath -> (Node -> IO a) -> IO a
withNodeAt path = bracket open (\(Node handle) -> closeHandle handle)
  where
    open = do
      target <- win32FilePath path
      withCWString target $ \cTarget -> alloca $ \nodeOut -> do
        nodeCall path "nn_node_open" (c_nn_node_open cTarget nodeOut)
        Node <$> peek nodeOut

-- | Run an action on an entry of the directory whose node is given,
-- opened by its file ID and closed after the action; or say, as the name
-- of the call and its error code, why it could not be opened.
withChildNode :: Node -> Child -> (Node -> IO a) -> IO (Either (String, ErrCode) a)
withChildNode (Node parent) child action = alloca $ \nodeOut -> alloca $ \failedOut -> do
  code <- c_nn_node_open_child parent (fromIntegral (childId child)) (if childIsDirectory child then 1 else 0) nodeOut failedOut
  if code /= 0
    then do
      called <- failedCall "nn_node_open_child" failedOut
      pure (Left (called, code))
    else do
      handle <- peek nodeOut
      Right <$> (action (Node handle) `finally` closeHandle handle)

-- | A node's attributes, the number of names it has and its file ID.
nodeInfo :: FilePath -> Node -> IO NodeInfo
nodeInfo path (Node handle) = alloca $ \attributesOut -> alloca $ \namesOut -> alloca $ \idOut -> do
  nodeCall path "nn_node_info" (c_nn_node_info handle attributesOut namesOut idOut)
  NodeInfo <$> (fromIntegral <$> peek attributesOut) <*> (fromIntegral <$> peek namesOut) <*> (fromIntegral <$> peek idOut)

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
          pure (Child identifier (attributes .&. fILE_ATTRIBUTE_DIRECTORY /= 0) name : rest)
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

-- | Give a node the DACL, protected, and the owner of a security
-- descriptor.
setNodeSecurity :: FilePath -> Node -> Ptr () -> IO ()
setNodeSecurity path (Node handle) descriptor =
  nodeCall path "nn_node_set_security" (c_nn_node_set_security handle descriptor)

#else

checkHandover _ _ = pure (Right (HandoverPlan 0 Set.empty))

handStore _ _ _ = pure (Right 0)

#endif

-- ---------------------------------------------------------------------------
-- The service's executable
-- ---------------------------------------------------------------------------

-- | The accounts that may own the service's executable and the directories
-- on the way to it, and change them: SYSTEM, Administrators and
-- TrustedInstaller, which owns Program Files and what Windows installs.
binaryOwners :: [Sid]
binaryOwners = [localSystemSid, administratorsSid, trustedInstallerSid]

-- | The virtual account of the Windows Modules Installer service, which
-- owns most of what Windows installs.
trustedInstallerSid :: Sid
trustedInstallerSid = serviceSid "TrustedInstaller"

-- | Why a file or a directory on the way to it cannot be trusted to be
-- the service's executable, or 'Nothing' when it can: it is owned by
-- SYSTEM, Administrators or TrustedInstaller; it has a DACL; no account
-- but those three is granted a right that changes it by an entry that
-- applies to it (an inherit-only entry applies only to what it holds); and
-- an entry that applies to it grants reading and running it to the
-- service, or to a group its token holds (Users, Everyone, Authenticated
-- Users or SERVICE).  An account that could change the executable, or a
-- directory on its way, could replace the program that a service runs
-- with the right to hand out the store.
binaryDistrust :: DirSecurity -> Maybe Distrust
binaryDistrust (DirSecurity owner dacl)
  | not (maybe False (`elem` binaryOwners) owner) = Just (OwnedBy owner)
  | otherwise = case dacl of
      Nothing -> Just NoDacl
      Just entries ->
        listToMaybe (mapMaybe changing entries)
          <|> (if any opening entries then Nothing else Just NotOpenToService)
  where
    changing entry = case entry of
      UnknownEntry _ -> Just UnreadableEntry
      _ -> do
        (flags, rights, sid) <- allowOf entry
        guard (appliesHere flags && rights .&. changeRights /= 0 && sid `notElem` binaryOwners)
        Just (ChangeableBy sid (rights .&. changeRights))
    opening entry = case allowOf entry of
      Just (flags, rights, sid) ->
        appliesHere flags && sid `elem` binaryReaders && mapGeneric rights .&. readAndRun == readAndRun
      Nothing -> False
    appliesHere flags = flags .&. inheritOnlyAce == 0

-- | The accounts whose entry lets the service read and run its executable:
-- the service itself, and the groups its token holds, which are Users,
-- Everyone, Authenticated Users and SERVICE.
binaryReaders :: [Sid]
binaryReaders = [novaNixServiceSid, usersSid, everyoneSid, authenticatedUsersSid, serviceGroupSid]

-- | The flags, rights and account of an allow entry of either kind.
allowOf :: AclEntry -> Maybe (Word8, Word32, Sid)
allowOf entry = case entry of
  AllowEntry flags rights sid -> Just (flags, rights, sid)
  SpecialAllowEntry _ flags rights sid -> Just (flags, rights, sid)
  _ -> Nothing

-- | @INHERIT_ONLY_ACE@ (winnt.h): the entry applies to what the node
-- holds and not to the node.
inheritOnlyAce :: Word8
inheritOnlyAce = 0x8

-- | @FILE_READ_DATA@ (listing a directory) and @FILE_EXECUTE@ (running a
-- file, traversing a directory) (winnt.h): what the service needs of its
-- executable and each directory on the way to it.
readAndRun :: Word32
readAndRun = 0x1 .|. 0x20

-- | The rights a mask holds with its generic bits mapped to the file
-- rights they stand for (winnt.h's @GENERIC_READ@, @GENERIC_EXECUTE@ and
-- @GENERIC_ALL@, and their file mappings).
mapGeneric :: Word32 -> Word32
mapGeneric rights = foldl' (.|.) rights [mapped | (generic, mapped) <- genericMappings, rights .&. generic /= 0]
  where
    genericMappings = [(0x80000000, 0x120089), (0x20000000, 0x1200A0), (0x10000000, fileAllAccess)]

-- | A final path as the system spells it, with the @\\\\?\\@ prefix, as an
-- ordinary path; or why it is not one a program can be trusted from: it
-- is on a network share.
plainFinalPath :: FilePath -> Either String FilePath
plainFinalPath path = case stripPrefix "\\\\?\\" path of
  Nothing -> Right path
  Just rest -> case stripPrefix "UNC\\" rest of
    Just _ -> Left "is on a network share"
    Nothing -> Right rest

-- | Whether the executable at the path, and each directory on the way to
-- it, can be trusted to be what the service runs ('binaryDistrust'): the
-- path that was checked, or the refusal, in nova-nix's words, naming what
-- cannot and why, and telling where to install nova-nix.  The path is
-- resolved first to the file it names, every link on the way followed, and
-- the final path is the one checked and the one answered, so a link
-- cannot stand in for a trusted place and what is checked is what is run.
-- The drive's root is not checked, as it is not for a store
-- ('storeDirectories').  On POSIX there is no service, so nothing is
-- refused.
checkServiceBinary :: FilePath -> IO (Either String FilePath)

#if defined(mingw32_HOST_OS)

checkServiceBinary executable = do
  final <- finalPath executable
  case plainFinalPath final of
    Left why -> pure (Left (binaryMessage final why installAdvice))
    Right path -> do
      untrusted <- firstJust distrustedBinary (map fst (storeDirectories path))
      pure (maybe (Right path) (Left . binaryRefusal) untrusted)

-- | The refusal of the executable, or a directory on the way to it, that
-- cannot be trusted, given it and why.
binaryRefusal :: (FilePath, Distrust) -> String
binaryRefusal (node, reason) = binaryMessage node (distrustWhy binaryOwnerNames reason) advice
  where
    advice = case reason of
      OwnedBy _ -> ownerAdvice
      _ -> installAdvice

-- | The accounts that may own the service's executable, and the
-- directories on the way to it, as a refusal names them.
binaryOwnerNames :: String
binaryOwnerNames = "SYSTEM, Administrators or TrustedInstaller"

-- | The refusal of the executable, or a directory on the way to it, at
-- the path, for the reason given, and what to do about it.
binaryMessage :: FilePath -> String -> String -> String
binaryMessage path why advice =
  path <> " " <> why <> ", so it cannot be trusted as the program the service runs; " <> advice

-- | Where to install nova-nix to be the service's program.
installAdvice :: String
installAdvice = "install nova-nix where only administrators can change it, such as under Program Files, and run daemon install from there"

-- | What to do about an owner that is none of the accounts that may own
-- the service's program.  A folder an administrator makes can be owned by
-- that administrator's own account, one under Program Files too.
ownerAdvice :: String
ownerAdvice = "a path the program is run from must be owned by " <> binaryOwnerNames <> ", since its owner can change who may write it, and a folder an elevated administrator makes, one under Program Files included, can be owned by that administrator's own account instead; make Administrators its owner, or install nova-nix in a folder they own, and run daemon install from there"

-- | Why the file or directory at the path cannot be trusted to be the
-- service's executable, or on the way to it, if it cannot.
distrustedBinary :: FilePath -> IO (Maybe (FilePath, Distrust))
distrustedBinary node = do
  descriptor <- entrySecurity node
  pure ((,) node <$> maybe (Just UnreadableDescriptor) (maybe (Just UnreadableDescriptor) binaryDistrust . parseSecurityDescriptor) descriptor)

foreign import ccall unsafe "nn_winfs.h nn_final_path"
  c_nn_final_path :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

-- | The final path of the file at the path, every link on the way and the
-- last followed, with its drive and the @\\\\?\\@ prefix.
finalPath :: FilePath -> IO FilePath
finalPath path =
  modifyIOError (`ioeSetFileName` path) $ do
    target <- win32FilePath path
    withCWString target $ \cTarget -> alloca $ \finalOut -> alloca $ \failedOut -> do
      code <- c_nn_final_path cTarget finalOut failedOut
      when (code /= 0) $ do
        called <- maybePeek peekCString =<< peek failedOut
        failWith (fromMaybe "nn_final_path" called) code
      bracket (peek finalOut) (void . localFree) peekCWString

#else

checkServiceBinary = pure . Right

#endif

-- ---------------------------------------------------------------------------
-- Win32 numbers
-- ---------------------------------------------------------------------------

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_PATH_NOT_FOUND@ (winerror.h), the
-- errors CreateFileW gives when nothing has the name, or a directory on
-- the way to it is missing.
errorFileNotFound, errorPathNotFound :: Word32
errorFileNotFound = 2
errorPathNotFound = 3

-- | @ERROR_INVALID_NAME@ (winerror.h), the error CreateFileW gives for a
-- path holding a name Windows cannot hold, such as one ending in a
-- colon.
errorInvalidName :: Word32
errorInvalidName = 123

-- | @FILE_ADD_FILE@ and @FILE_ADD_SUBDIRECTORY@ (winnt.h), the rights to
-- create a file in a directory and to create a directory in it.
fileAddFile, fileAddSubdirectory :: Word32
fileAddFile = 0x2
fileAddSubdirectory = 0x4

-- ---------------------------------------------------------------------------
-- The Windows access control list
-- ---------------------------------------------------------------------------

-- | A security identifier in the string form ConvertSidToStringSidW
-- writes: @S-1-5-18@ for SYSTEM.  'sidFromText' is the one way to make
-- one, so the text 'accessSddl' writes as an entry's trustee is a SID
-- and nothing more.
newtype Sid = Sid Text
  deriving (Show)

-- | Two SIDs are equal when they name one account.  Only an authority of
-- 2^32 or more has two spellings, its hexadecimal digits in either case,
-- and which case ConvertSidToStringSidW writes them in is undocumented.
instance Eq Sid where
  Sid a == Sid b = T.toLower a == T.toLower b

-- | A SID from its string form, @S-R-I-S...@: @S@, the revision, which is
-- 1, the identifier authority and one to fifteen subauthorities, joined
-- by @-@.  The authority is a decimal below 2^32, or @0x@ and twelve
-- hexadecimal digits for one of 2^32 or more, and each subauthority a
-- decimal below 2^32, as ConvertSidToStringSidW writes them.  A decimal
-- has no leading zero, so a SID whose authority is below 2^32, SYSTEM's
-- among them, has the one spelling 'accessSddl' compares the user's
-- with.  Anything else, any other character included, is 'Nothing'.
sidFromText :: Text -> Maybe Sid
sidFromText text = do
  rest <- T.stripPrefix sidRevisionPrefix text
  case T.splitOn "-" rest of
    authority : subauthorities@(_ : _)
      | validAuthority authority,
        length subauthorities <= maxSubAuthorities,
        all (canonicalDecimalBelow fieldLimit) subauthorities ->
          Just (Sid text)
    _ -> Nothing
  where
    validAuthority authority =
      canonicalDecimalBelow fieldLimit authority || maybe False wideAuthority (T.stripPrefix "0x" authority)
    -- The form ConvertSidToStringSidW takes only for an authority whose
    -- top 16 of 48 bits are not all zero.
    wideAuthority digits =
      T.length digits == wideAuthorityDigits && T.all isHexDigit digits && T.any (/= '0') (T.take wideHighDigits digits)

-- | A SID's string form, as 'sidFromText' took it.
sidText :: Sid -> Text
sidText (Sid text) = text

-- | Whether text is a decimal below the limit, spelled with no sign,
-- space or leading zero.
canonicalDecimalBelow :: Integer -> Text -> Bool
canonicalDecimalBelow limit digits = case T.uncons digits of
  Just ('0', more) -> T.null more
  Just _
    | T.all isDigit digits, Right (value, unread) <- TR.decimal digits -> T.null unread && value < limit
  _ -> False

-- | A SID's string form up to its identifier authority: @S@ and the
-- revision, @SID_REVISION@ (winnt.h).
sidRevisionPrefix :: Text
sidRevisionPrefix = "S-1-"

-- | @SID_MAX_SUB_AUTHORITIES@ (winnt.h).
maxSubAuthorities :: Int
maxSubAuthorities = 15

-- | The bound of a subauthority, a 32-bit value, and of an authority
-- written in decimal.
fieldLimit :: Integer
fieldLimit = 2 ^ (32 :: Int)

-- | The hexadecimal digits of a 48-bit authority, and of its top 16
-- bits.
wideAuthorityDigits, wideHighDigits :: Int
wideAuthorityDigits = 12
wideHighDigits = 4

-- | The security descriptor, in SDDL, that a directory of the given
-- access is created with on Windows, for the given accounts: a protected
-- DACL (@D:P@) of allow entries.  'StateAccess' grants full control to
-- the service, SYSTEM and Administrators and read and execute to Users,
-- in that order, naming the service once when it is SYSTEM itself, each
-- inherited by files and directories below (@OICI@), as install-nova-nix
-- grants them on @C:\\nix@.  'StoreAccess' grants the same where the
-- machine has no build accounts' group, so a single-user store is as it
-- always was.  Where it has one, each of those entries applies to the
-- store's directory alone, so what a build makes there takes its token's
-- own default DACL rather than one passed down, and the group gets the
-- right to create files and directories there and nothing else.
-- 'ParentAccess' grants what 'StateAccess' does less Users' entry, and
-- 'OwnerAccess' grants full control to the service alone.
accessSddl :: StoreAccounts -> DirAccess -> Text
accessSddl accounts access = protectedDacl <> foldMap grantSddl (accessGrants accounts access)

-- | The security descriptor, in SDDL, that a node of a path of the kind
-- given is given when the path is registered, on Windows: the service as
-- its owner, and a protected DACL of allow entries that grants full
-- control to the service, SYSTEM and Administrators, read and execute to
-- Users and the build accounts' group where there is one, and read
-- access to its own DACL alone to its owner (@OWNER RIGHTS@), which
-- takes the place of the rights an owner otherwise has whatever the DACL
-- says.  A directory's entries are inherited below (@OICI@), and a file's
-- or a link's carry no inheritance flags, which Windows would not keep on
-- them.  A build account that made a node, and owns it where the service
-- has not taken it, can then change nothing of it.
validPathSddl :: StoreAccounts -> ValidNode -> Text
validPathSddl accounts node =
  "O:" <> sidText (saService accounts) <> protectedDacl <> foldMap grantSddl grants
  where
    inheritance = case node of
      ValidDirectory -> PassedDown
      ValidLeaf -> ItselfAlone
    grants =
      map (Grant inheritance fileAllAccess) (trustedAccounts accounts)
        <> [Grant inheritance readAndExecute usersSid]
        <> [Grant inheritance readAndExecute builders | builders <- toList (saBuilders accounts)]
        <> [Grant inheritance readControl ownerRightsSid]

-- | The security descriptor, in SDDL, that a build directory is given when
-- a slot is to build in it, for the account nova-nix runs as and the
-- slot's: a protected DACL (@D:P@) that grants full control to the
-- service and then to the slot, each inherited by what is made below
-- (@OICI@), and nothing to anyone else, SYSTEM and Administrators
-- included, so no other account can read or change what the build makes
-- while it runs.  It names no owner, which stays the service's.
slotDirSddl :: Sid -> Sid -> Text
slotDirSddl service slot = protectedDacl <> foldMap grantSddl grants
  where
    grants = [Grant PassedDown fileAllAccess service, Grant PassedDown fileAllAccess slot]

-- | The security descriptor, in SDDL, that a file 'createTrustedFile'
-- makes is created with on Windows, for the account nova-nix runs as: a
-- protected DACL that grants full control to that account, SYSTEM and
-- Administrators, as a store directory does ('trustedSids'), and nothing
-- to anyone else, with no inheritance flags, which Windows would not keep
-- on a file.
trustedFileSddl :: Sid -> Text
trustedFileSddl service = protectedDacl <> foldMap grantSddl (trustedFileGrants service)

-- | Each entry of the DACL 'trustedFileSddl' describes.
trustedFileGrants :: Sid -> [Grant]
trustedFileGrants = map (Grant ItselfAlone fileAllAccess) . trustedSids

-- | The entries of the DACL 'trustedFileSddl' describes, as Windows reads
-- them back ('parseSecurityDescriptor').
trustedFileEntries :: Sid -> [AclEntry]
trustedFileEntries = map grantEntry . trustedFileGrants

-- | The security descriptor, in SDDL, that the file holding the build
-- accounts' passwords is created with on Windows: owned by Administrators,
-- with a protected DACL that grants full control to SYSTEM and
-- Administrators, read access to the service ('novaNixServiceSid'), and
-- nothing to any other account, with no inheritance flags, which Windows
-- would not keep on a file.  The owner is named because a file with none
-- is owned by its creator, whose own account would then keep the owner's
-- implicit right to change the list; an elevated token holds
-- Administrators as a group it may own objects as, so Windows accepts it.
passwordFileSddl :: Text
passwordFileSddl =
  "O:"
    <> sidText administratorsSid
    <> protectedDacl
    <> foldMap
      grantSddl
      [ Grant ItselfAlone fileAllAccess localSystemSid,
        Grant ItselfAlone fileAllAccess administratorsSid,
        Grant ItselfAlone fileGenericRead novaNixServiceSid
      ]

-- | One allow entry of a DACL nova-nix writes: whether it is passed to
-- what a directory holds, the rights, and the account it grants them to.
data Grant = Grant !Inheritance !Word32 !Sid

-- | Whether an entry is passed to the files and directories below, as
-- well as applying to the directory itself.
data Inheritance = PassedDown | ItselfAlone

-- | Each entry a directory of the given access is created with.
accessGrants :: StoreAccounts -> DirAccess -> [Grant]
accessGrants accounts access = case access of
  StoreAccess -> case saBuilders accounts of
    Nothing -> stateGrants
    Just builders -> map (Grant ItselfAlone fileAllAccess) trusted <> [Grant ItselfAlone readAndExecute usersSid, Grant ItselfAlone createOnly builders]
  StateAccess -> stateGrants
  ParentAccess -> map (Grant PassedDown fileAllAccess) trusted
  OwnerAccess -> [Grant PassedDown fileAllAccess (saService accounts)]
  where
    trusted = trustedAccounts accounts
    stateGrants = map (Grant PassedDown fileAllAccess) trusted <> [Grant PassedDown readAndExecute usersSid]

-- | The accounts the installer trusts with a store, the service in the
-- user's place: the service, named once when it is SYSTEM itself,
-- SYSTEM and Administrators.
trustedAccounts :: StoreAccounts -> [Sid]
trustedAccounts = trustedSids . saService

-- | The accounts trusted with a store kept by the account given: it,
-- named once when it is SYSTEM itself, SYSTEM and Administrators.
trustedSids :: Sid -> [Sid]
trustedSids service = [service | service /= localSystemSid] <> [localSystemSid, administratorsSid]

-- | An allow entry (@A@) in SDDL, its flags @OICI@ when it is passed
-- down, the installer's @ContainerInherit, ObjectInherit@ with no
-- propagation flags, and none when it applies to the directory itself
-- alone.  Its object and inherited-object type fields stay empty: they
-- apply to directory-service objects, not to files.
grantSddl :: Grant -> Text
grantSddl (Grant inheritance rights sid) = "(A;" <> flags <> ";0x" <> T.pack (showHex rights "") <> ";;;" <> sidText sid <> ")"
  where
    flags = case inheritance of
      PassedDown -> "OICI"
      ItselfAlone -> ""

-- | A grant as the DACL entry Windows reads back for it: an allow entry
-- passed to files and directories (@OBJECT_INHERIT_ACE@ and
-- @CONTAINER_INHERIT_ACE@) or to nothing.
grantEntry :: Grant -> AclEntry
grantEntry (Grant inheritance rights sid) = AllowEntry flags rights sid
  where
    flags = case inheritance of
      PassedDown -> 0x3
      ItselfAlone -> 0

-- | SDDL's DACL (@D:@), protected (@P@): it takes no entry from the
-- parent, as the installer's @SetAccessRuleProtection($true, $false)@
-- makes its own.
protectedDacl :: Text
protectedDacl = "D:P"

-- | The rights to create files and directories in a directory and
-- nothing else: @FILE_ADD_FILE@, @FILE_ADD_SUBDIRECTORY@,
-- @FILE_TRAVERSE@, @FILE_READ_ATTRIBUTES@ and @SYNCHRONIZE@ (winnt.h).
createOnly :: Word32
createOnly = 0x2 .|. 0x4 .|. 0x20 .|. 0x80 .|. 0x100000

-- | @READ_CONTROL@ (winnt.h): reading a node's security descriptor.
readControl :: Word32
readControl = 0x20000

-- | @FILE_ALL_ACCESS@ (winnt.h), .NET's @FileSystemRights.FullControl@.
fileAllAccess :: Word32
fileAllAccess = 0x1F01FF

-- | @FILE_GENERIC_READ@ (winnt.h): reading a file's data, attributes and
-- security descriptor, which .NET calls @FileSystemRights.Read@ with the
-- @Synchronize@ right it adds to every allow entry it writes.
fileGenericRead :: Word32
fileGenericRead = 0x120089

-- | @FILE_GENERIC_READ | FILE_GENERIC_EXECUTE@ (winnt.h): .NET's
-- @FileSystemRights.ReadAndExecute@ with the @Synchronize@ right .NET
-- adds to every allow entry it writes.
readAndExecute :: Word32
readAndExecute = 0x1200A9

-- | SYSTEM, the installer's @LocalSystemSid@.
localSystemSid :: Sid
localSystemSid = Sid "S-1-5-18"

-- | The SID of the virtual account a service of this name runs as,
-- @NT SERVICE\\NAME@.  Windows derives it from the name alone: the name
-- in upper case, as UTF-16, is hashed with SHA-1, and each of the five
-- 4-byte groups of the digest, as a little-endian unsigned integer, is a
-- subauthority of @S-1-5-80@.  It is known before the service is
-- installed, though Windows resolves the name only once it is.  The
-- upper-casing is that of ASCII names, which services have.
serviceSid :: Text -> Sid
serviceSid name = Sid (serviceSidPrefix <> T.intercalate "-" (map (T.pack . show) subauthorities))
  where
    digest = BA.convert (CH.hash (TE.encodeUtf16LE (T.toUpper name)) :: CH.Digest CH.SHA1) :: ByteString
    subauthorities = [littleEndian (BS.take subauthorityBytes (BS.drop (index * subauthorityBytes) digest)) | index <- [0 .. serviceSidSubAuthorities - 1]]

-- | An unsigned integer from its bytes, the least significant first.
littleEndian :: ByteString -> Word32
littleEndian = BS.foldr' (\byte acc -> acc `shiftL` bitsPerByte .|. fromIntegral byte) 0
  where
    bitsPerByte = 8

-- | What a service's SID starts with, and how many subauthorities follow.
serviceSidPrefix :: Text
serviceSidPrefix = "S-1-5-80-"

serviceSidSubAuthorities, subauthorityBytes :: Int
serviceSidSubAuthorities = 5
subauthorityBytes = 4

-- | The virtual account @NT SERVICE\\nova-nix@, which the Windows service
-- the daemon is to run as will run as.
novaNixServiceSid :: Sid
novaNixServiceSid = serviceSid "nova-nix"

-- | The name of the build accounts' local group, as upstream names its
-- Linux build users' group.
buildersGroupName :: String
buildersGroupName = "nixbld"

-- | The local Administrators group, the installer's
-- @BuiltinAdministratorsSid@.
administratorsSid :: Sid
administratorsSid = Sid "S-1-5-32-544"

-- | The local Users group, the installer's @BuiltinUsersSid@.
usersSid :: Sid
usersSid = Sid "S-1-5-32-545"

-- | Everyone, which every token holds.
everyoneSid :: Sid
everyoneSid = Sid "S-1-1-0"

-- | Authenticated Users, which every token of an account that signed in
-- holds, a service's among them.
authenticatedUsersSid :: Sid
authenticatedUsersSid = Sid "S-1-5-11"

-- | SERVICE, the group every service's token holds.
serviceGroupSid :: Sid
serviceGroupSid = Sid "S-1-5-6"

-- | @OWNER RIGHTS@, the SID whose entry stands for an object's owner in
-- place of the rights its owner otherwise holds.
ownerRightsSid :: Sid
ownerRightsSid = Sid "S-1-3-4"
