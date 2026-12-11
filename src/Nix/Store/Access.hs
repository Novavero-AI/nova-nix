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
-- from it, with the user as its owner.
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

    -- * The Windows access control list
    Sid,
    sidFromText,
    sidText,
    accessSddl,
    validPathSddl,
    trustedFileSddl,
    trustedFileEntries,

    -- * Well-known accounts
    localSystemSid,
    administratorsSid,
    serviceSid,
    novaNixServiceSid,
  )
where

import Control.Exception (IOException, try, tryJust)
import Control.Monad (guard)
import qualified Crypto.Hash as CH
import Data.Bits (complement, shiftL, (.&.), (.|.))
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isDigit, isHexDigit)
import Data.Foldable (toList)
import Data.Maybe (listToMaybe, mapMaybe)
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
import Control.Monad (unless, void, when)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isNothing)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt, CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Nix.Store.Win32Path (win32FilePath)
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory)
import System.IO.Error (alreadyExistsErrorType, catchIOError, ioeSetFileName, mkIOError, modifyIOError)
import System.Win32.Info (getFullPathName)
import System.Win32.Types (ErrCode, failUnlessSuccess, failWith, localFree)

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

-- | The name of the build accounts' local group, as upstream names its
-- Linux build users' group.
buildersGroupName :: String
buildersGroupName = "nixbld"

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
  let store = takeDirectory full
      distrusted (dir, access) = do
        descriptor <- entrySecurity dir
        pure ((\reason -> (dir, store, reason)) <$> (descriptor >>= descriptorDistrust accounts access))
  firstJust distrusted (stateDirectories full)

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
      code <- c_nn_dir_access cTarget (fileListDirectory .|. fileAddFile .|. fileAddSubdirectory) grantedOut failedOut
      case code of
        0 -> (/= 0) <$> peek grantedOut
        _ -> do
          call <- maybePeek peekCString =<< peek failedOut
          failWith (fromMaybe "nn_dir_access" call) code

-- | @FILE_LIST_DIRECTORY@, @FILE_ADD_FILE@ and @FILE_ADD_SUBDIRECTORY@
-- (winnt.h), the rights a directory is opened for to list it and to add
-- files and subdirectories to it.
fileListDirectory, fileAddFile, fileAddSubdirectory :: CULong
fileListDirectory = 0x1
fileAddFile = 0x2
fileAddSubdirectory = 0x4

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

-- | @ERROR_FILE_NOT_FOUND@ and @ERROR_PATH_NOT_FOUND@ (winerror.h), the
-- errors CreateFileW gives when nothing has the name, or a directory on
-- the way to it is missing.
errorFileNotFound, errorPathNotFound :: ErrCode
errorFileNotFound = 2
errorPathNotFound = 3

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
  = -- | An allow entry of any kind and any inheritance, an inherit-only
    -- entry among them: its flags, the inheritance ones among them, the
    -- rights it grants and the account it grants them to.
    AllowEntry !Word8 !Word32 !Sid
  | -- | A deny, audit or alarm entry of any kind, which grants nothing.
    OtherEntry
  | -- | An entry of any other type, given: one winnt.h numbers after the
    -- callback types, such as a mandatory label, which belongs in a
    -- SACL, or one it does not define.
    UnknownEntry !Word8
  deriving (Eq, Show)

-- | Why a directory on the way to a store cannot be trusted with it.
data Distrust
  = -- | Its owner, 'Nothing' for none, is not the user, SYSTEM or
    -- Administrators.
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
      AllowEntry flags rights sid
        | rights .&. changeRights == 0 || trusted sid || buildersCreating flags rights sid -> Nothing
        | otherwise -> Just (WritableBy sid)
      OtherEntry -> Nothing
      UnknownEntry _ -> Just UnreadableEntry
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
  dir <> " " <> why <> ", so the store in " <> store <> " cannot be trusted; move " <> dir <> " aside and let nova-nix or install-nova-nix create it"
  where
    why = case reason of
      OwnedBy owner -> "belongs to " <> maybe "no one" (T.unpack . sidText) owner <> ", not to you, SYSTEM or Administrators"
      NoDacl -> "has no DACL, which lets every account change it"
      UnreadableEntry -> "carries an access entry of a kind nova-nix cannot read"
      WritableBy sid -> "lets " <> T.unpack (sidText sid) <> " change it"
      UnreadableDescriptor -> "has a security descriptor nova-nix cannot read"

-- | The rights that let an account change a directory, install-nova-nix's
-- write rights (winnt.h).  The generic two are among them because an
-- inherit-only entry can hold them in place of the rights they map to
-- once inherited.
changeRights :: Word32
changeRights =
  foldl'
    (.|.)
    0
    [ 0x2, -- FILE_WRITE_DATA: on a directory, adding a file
      0x4, -- FILE_APPEND_DATA: on a directory, adding a subdirectory
      0x10, -- FILE_WRITE_EA
      0x40, -- FILE_DELETE_CHILD
      0x100, -- FILE_WRITE_ATTRIBUTES
      0x10000, -- DELETE
      0x40000, -- WRITE_DAC
      0x80000, -- WRITE_OWNER
      0x10000000, -- GENERIC_ALL
      0x40000000 -- GENERIC_WRITE
    ]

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
      Just (if kind `elem` allowTypes then AllowEntry flags rights sid else OtherEntry)
  where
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
allowTypes = [0x0, compoundType, 0x5, 0x9, 0xB]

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

-- | The local Administrators group, the installer's
-- @BuiltinAdministratorsSid@.
administratorsSid :: Sid
administratorsSid = Sid "S-1-5-32-544"

-- | The local Users group, the installer's @BuiltinUsersSid@.
usersSid :: Sid
usersSid = Sid "S-1-5-32-545"

-- | @OWNER RIGHTS@, the SID whose entry stands for an object's owner in
-- place of the rights its owner otherwise holds.
ownerRightsSid :: Sid
ownerRightsSid = Sid "S-1-3-4"
