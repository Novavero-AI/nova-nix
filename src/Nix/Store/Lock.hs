-- | Per-store-path locking: mutual exclusion across delete, materialize,
-- and register.
--
-- == Why store paths lock
--
-- Two processes sharing a store can interleave substitution of one path:
-- process A removes the stale destination, process B materializes and
-- registers, then A materializes over B's tree - a valid database row
-- pointing at deleted or torn bytes.  Upstream Nix prevents this with
-- an exclusive lock on a @\<store-path\>.lock@ file held across the whole
-- delete-materialize-register sequence, re-checking validity under the
-- lock so a waiter adopts the winner's finished work instead of redoing
-- it.
--
-- == Why filelock, not base's file locks
--
-- The lock is taken on a raw descriptor through the @filelock@
-- library (@flock@ on POSIX, @LockFileEx@ on Windows; CC0-licensed,
-- so nothing encumbers this package's Apache-2.0 distribution).
-- Base's 'GHC.IO.Handle.Lock' cannot express this lock: GHC's handle
-- registry forbids a second in-process writable handle on one file,
-- while Linux's open-file-description locks refuse an exclusive lock
-- on a read-only descriptor, so any 'System.IO.Handle' design must
-- pick between spurious in-process open failures and @EBADF@ at lock
-- time.  @filelock@'s descriptor lives outside the registry, opened
-- write-access and created atomically; the @flock@ lock attaches to
-- the open description, so it excludes other holders in this process
-- and any other, and releases when the description closes, which also
-- covers a crashed holder.  @flock@'s guarantee is for local
-- filesystems - the store's single-machine model.
--
-- == Lock files are their owner's
--
-- A lock can be taken through any descriptor that opens the file, so a
-- lock file another user could open would let that user hold the lock
-- and stall every process waiting on it.  A lock file is created open to
-- the accounts trusted with the store alone ('createTrustedFile'): on
-- POSIX 0600, as upstream creates one, and on Windows with a protected
-- DACL that grants the user nova-nix runs as, SYSTEM and Administrators,
-- where upstream's takes the rights its directory hands down, which let
-- every user read one in @.nova-nix@ and in a single-user store.  On
-- Windows a lock file already there that one of those accounts owns is
-- given that DACL when it is locked.
--
-- == Where lock files are
--
-- Upstream keeps the lock of a store path beside it, and so does this
-- store wherever a build user cannot write the store's directory.  Where
-- builds run as accounts that can create entries in it (Windows, whose
-- build slots can), a lock file beside its path could be made by such an
-- account first, held open or replaced by a link, and stall or redirect
-- every process that wants the lock.  There the lock of a path is a file of
-- the same name in the directory 'locksDirName' of the store's state
-- directory, which the service alone can write: no entry in it is one a
-- slot made, so opening a lock file by its path follows no link a slot
-- planted.  There no entry of the store directory is a lock file, and one
-- named like a lock file is an entry like any other.
--
-- == Lock files persist
--
-- Upstream deletes a lock file once its holder has made the path valid,
-- and leaves the one a failed or interrupted operation held.  Deleting
-- opens the deleted-lock-file hazard: a waiter blocked on the old file
-- can acquire it just after deletion and then hold a lock no later
-- process can see; upstream closes the hazard by writing a marker byte
-- before deleting and having every acquirer re-check the file it locked.
-- Here a holder never deletes its lock file: the file a waiter blocked on
-- is always the file the next holder locks, the marker dance disappears,
-- and Windows - where deleting a file another process holds open fails
-- anyway - needs no separate path.  The cost is one empty
-- @\<store-path\>.lock@ per substituted or built path left where the
-- lock files are; the files are inert debris, invisible to path queries
-- (no registration row names one).  The lock file of a registered path is
-- one upstream's store does not have, so a collection neither names nor
-- counts it, and it goes when its path's row does.  The deleters are the
-- collector and the deletes of named paths ("Nix.Store.GC"): each removes
-- the lock file of every path whose row it removes; a delete that takes a
-- path's lock also removes the lock file it made by taking it; and where
-- lock files are kept in the state directory a collection also removes
-- the lock file of every path that is neither live nor registered.  They
-- may: they run under the exclusive store-wide lock, when no other process
-- has the store open, and in the daemon also when none of the daemon's
-- connections has an operation in flight ("Nix.Daemon.Gate"), and every
-- per-path lock in this tool is taken by an operation of a process holding
-- a store handle, so no holder or waiter exists for the deleted file to
-- strand.
module Nix.Store.Lock
  ( -- * Held locks
    PathLock,
    acquirePathLock,
    tryAcquirePathLock,
    releasePathLock,
    withPathLock,
    withLockFile,

    -- * Directly named lock files
    LockMode (..),
    acquireLockFileWith,
    tryAcquireLockFileWith,
    withLockFileWith,
    waitingForLockMessage,

    -- * Naming
    pathLockFilePath,
    lockFilePathOf,
    lockFileSuffix,
    lockedPathOf,

    -- * Where the files are
    LockPlacement (..),
    lockPlacement,
    locksDirName,
    prepareLockDirectory,
    removeLockFileOf,
    removeUnguardedLocks,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (filterM)
import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.ErrorText (ioFailureMessage)
import Nix.Logger (Logger, logMessage, logWarning)
import Nix.Store.Access (createStateDirectory, createStateSubdirectory, createTrustedFile)
import Nix.Store.DB (metaDirName)
import Nix.Store.Path (StoreDir (..), StorePath, parseStorePathBaseName, storePathToFilePath)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.FileLock (FileLock, SharedExclusive (..), lockFile, tryLockFile, unlockFile)
import System.FilePath (takeFileName, (</>))
import qualified System.Info

-- | A lock held on one lock file, exclusive on a store path's, or in its
-- 'LockMode' on one named directly: the lock file's path and the
-- descriptor whose OS lock it is.  The descriptor sits
-- behind an 'MVar' so release is idempotent and thread-safe: a bracket
-- and an explicit release can both fire on one lock without a
-- double-close.
data PathLock = PathLock !FilePath !(MVar (Maybe FileLock))

-- | Identity is the lock file; the descriptor is process-local plumbing.
instance Eq PathLock where
  PathLock leftFile _ == PathLock rightFile _ = leftFile == rightFile

instance Show PathLock where
  show (PathLock lockedFile _) = "PathLock " <> show lockedFile

-- | Upstream's lock-file naming convention: the lock for a store path
-- lives beside it, under the path's own name plus this suffix.
lockFileSuffix :: FilePath
lockFileSuffix = ".lock"

-- | Where the lock files of store paths are kept.
data LockPlacement
  = -- | Beside the path, in the store's directory, as upstream's are.
    BesidePath
  | -- | In the directory 'locksDirName' of the store's state directory.
    InStateDirectory
  deriving (Eq, Show)

-- | Where this system keeps the lock files of store paths: in the state
-- directory on Windows, whose build accounts can create entries in the
-- store's directory, beside the paths elsewhere.
lockPlacement :: LockPlacement
lockPlacement
  | System.Info.os == "mingw32" = InStateDirectory
  | otherwise = BesidePath

-- | The name of the directory in a store's state directory that holds the
-- lock files of its store paths, where 'lockPlacement' puts them there.
locksDirName :: FilePath
locksDirName = "locks"

-- | The directory of a store's state directory that holds lock files.
locksDirectory :: StoreDir -> FilePath
locksDirectory dir = unStoreDir dir </> metaDirName </> locksDirName

-- | The lock file guarding one store path.
pathLockFilePath :: StoreDir -> StorePath -> FilePath
pathLockFilePath dir sp = case lockPlacement of
  BesidePath -> storePathToFilePath dir sp <> lockFileSuffix
  InStateDirectory -> lockFilePathOf dir (takeFileName (storePathToFilePath dir sp))

-- | The lock file guarding the entry of a store's directory with the name
-- given, which is any name, whether or not a store path's rules accept it.
lockFilePathOf :: StoreDir -> FilePath -> FilePath
lockFilePathOf dir name = case lockPlacement of
  BesidePath -> unStoreDir dir </> name <> lockFileSuffix
  InStateDirectory -> locksDirectory dir </> name <> lockFileSuffix

-- | Make the directory the lock files of a store's paths are kept in, and
-- the state directory it is in, where they are missing and where that is
-- not beside the paths, open to the accounts trusted with the store alone
-- ('createStateSubdirectory').  It does nothing where a lock is beside its
-- path.
prepareLockDirectory :: StoreDir -> IO ()
prepareLockDirectory dir = case lockPlacement of
  BesidePath -> pure ()
  InStateDirectory -> do
    createStateDirectory (unStoreDir dir </> metaDirName)
    createStateSubdirectory (locksDirectory dir)

-- | Remove the lock file of the entry of a store's directory with the name
-- given, wherever this system keeps it ('lockFilePathOf'), and nothing
-- where there is none.  The file is removed through its handle
-- ('removeTree'), and one that cannot be removed is reported to the logger
-- and left.  Only a collection or a delete that holds the store-wide lock
-- exclusively may call it, when no process holds or waits on a path's
-- lock.
removeLockFileOf :: Logger -> StoreDir -> FilePath -> IO ()
removeLockFileOf logger dir = removeLockFile logger . lockFilePathOf dir

-- | Remove the lock files kept in the state directory whose store path the
-- predicate says is no longer guarded, given the path's full name: the
-- predicate is asked once for each lock file, and answers whether the path
-- is still live or registered, so a collection that stopped at its limit
-- leaves the lock files of the dead paths it did not reach.  The files are
-- removed as 'removeLockFileOf' removes one.  Only a collection that
-- holds the store-wide lock exclusively may call it, when no process holds
-- or waits on a path's lock.  Beside the paths, the lock file of a
-- registered path goes with its row, and any other entry named like a
-- lock file is one the sweep removes, so there the predicate is never
-- asked.
removeUnguardedLocks :: Logger -> StoreDir -> (FilePath -> IO Bool) -> IO ()
removeUnguardedLocks logger dir guarded = case lockPlacement of
  BesidePath -> pure ()
  InStateDirectory -> do
    listed <- try (Dir.listDirectory (locksDirectory dir)) :: IO (Either IOException [FilePath])
    names <- filterM unguarded (fromRight [] listed)
    for_ names (removeLockFile logger . (locksDirectory dir </>))
  where
    unguarded name = maybe (pure False) (fmap not . guarded . (unStoreDir dir </>) . T.unpack) (lockedPathOf (T.pack name))

-- | Remove the lock file at the path given, as 'removeLockFileOf' says.
removeLockFile :: Logger -> FilePath -> IO ()
removeLockFile logger lockPath = do
  removed <- try (removeTree lockPath)
  for_ (either Just (const Nothing) removed) $ \failure ->
    logWarning logger ("cannot remove the lock file '" <> T.pack lockPath <> "' (" <> ioFailureMessage (failure :: IOException) <> ")")

-- | The store path basename a lock-shaped name would guard: the name
-- with 'lockFileSuffix' stripped, provided the remainder is a
-- well-formed store basename.  Whether an entry of the store directory so
-- named IS a lock file depends on where this system keeps lock files and
-- on the registration rows, since @flake.lock@ is a legal store-path
-- name; the delete and the collector make that call.
lockedPathOf :: Text -> Maybe Text
lockedPathOf basename = do
  stripped <- T.stripSuffix (T.pack lockFileSuffix) basename
  _ <- parseStorePathBaseName stripped
  pure stripped

-- | Take the exclusive lock on a store path, blocking until granted.
-- Blocking is upstream's behavior on a busy path lock, announced to the
-- logger the same way ('waitingForLockMessage') so a stalled
-- substitution names what it is waiting for.  The non-blocking probe
-- runs first, so the contended case announces itself before the wait
-- begins; the lock file is created if absent, atomically at the open.
acquirePathLock :: Logger -> StoreDir -> StorePath -> IO PathLock
acquirePathLock logger dir sp = prepareLockDirectory dir *> acquireLockFile logger (pathLockFilePath dir sp)

-- | Take the exclusive lock on a lock file named directly, blocking
-- until granted.  The raw form exists for the delete path: deletion
-- accepts basenames the current store-path name rules reject, so their
-- lock files cannot be named through 'StorePath' - yet they must be the
-- very files substituters of the same path contend on.
acquireLockFile :: Logger -> FilePath -> IO PathLock
acquireLockFile logger lockPath = acquireLockFileWith logger LockExclusive (waitingForLockMessage lockPath) lockPath

-- | How a lock file is held.  Every per-path lock is exclusive; the
-- store-wide garbage-collector lock is the one shared holder, taken
-- 'LockShared' by every open store handle and 'LockExclusive' by a
-- collector (see "Nix.Store.GC").
data LockMode = LockShared | LockExclusive
  deriving (Eq, Show)

-- | Take a directly named lock file in the given mode, blocking until
-- granted.  The message goes to the logger once, when the lock is busy
-- and the wait begins: the collector announces itself in upstream's
-- words and a path lock in its own, so the caller supplies the line.
acquireLockFileWith :: Logger -> LockMode -> Text -> FilePath -> IO PathLock
acquireLockFileWith logger mode busyMessage lockPath = do
  createLockFile lockPath
  probe <- tryLockFile lockPath (toSharedExclusive mode)
  held <- case probe of
    Just granted -> pure granted
    Nothing -> do
      logMessage logger busyMessage
      lockFile lockPath (toSharedExclusive mode)
  heldRef <- newMVar (Just held)
  pure (PathLock lockPath heldRef)

-- | Take a directly named lock file in the given mode only if it is free:
-- 'Nothing' when another holder, this process's or another's, has it in
-- a mode that excludes this one.
tryAcquireLockFileWith :: LockMode -> FilePath -> IO (Maybe PathLock)
tryAcquireLockFileWith mode lockPath = do
  createLockFile lockPath
  probe <- tryLockFile lockPath (toSharedExclusive mode)
  traverse (fmap (PathLock lockPath) . newMVar . Just) probe

-- | Create a lock file that is not there yet, open to the accounts
-- trusted with the store alone (see the module header).  @filelock@ would
-- create it with the default rights, so it is created first, opened for
-- writing as @filelock@ opens it.  A file already there keeps its mode on
-- POSIX, as upstream leaves it, and on Windows is given the same DACL
-- when one of those accounts owns it.
createLockFile :: FilePath -> IO ()
createLockFile = createTrustedFile

-- | The filelock spelling of a 'LockMode'.
toSharedExclusive :: LockMode -> SharedExclusive
toSharedExclusive LockShared = Shared
toSharedExclusive LockExclusive = Exclusive

-- | Upstream's log line for a busy path lock.
waitingForLockMessage :: FilePath -> Text
waitingForLockMessage lockPath = "waiting for lock on '" <> T.pack lockPath <> "'..."

-- | Take the exclusive lock only if it is free: 'Nothing' when another
-- holder - this process's or another's - already has it.
tryAcquirePathLock :: StoreDir -> StorePath -> IO (Maybe PathLock)
tryAcquirePathLock dir sp = prepareLockDirectory dir *> tryAcquireLockFileWith LockExclusive (pathLockFilePath dir sp)

-- | Release a held lock.  Closing the descriptor releases the OS lock
-- under every backend; the lock file stays - never deleted, see the
-- module header.  Idempotent: a second release finds the descriptor
-- already surrendered and does nothing.
releasePathLock :: PathLock -> IO ()
releasePathLock (PathLock _ heldRef) = modifyMVar_ heldRef surrender
  where
    surrender Nothing = pure Nothing
    surrender (Just held) = do
      unlockFile held
      pure Nothing

-- | Run an action holding a path's lock, released on every exit.
withPathLock :: Logger -> StoreDir -> StorePath -> (PathLock -> IO a) -> IO a
withPathLock logger dir sp = bracket (acquirePathLock logger dir sp) releasePathLock

-- | Run an action holding a directly named lock file's lock, released
-- on every exit.  See 'acquireLockFile' for why the raw form exists.
withLockFile :: Logger -> FilePath -> (PathLock -> IO a) -> IO a
withLockFile logger lockPath = bracket (acquireLockFile logger lockPath) releasePathLock

-- | 'withLockFile' in a chosen mode with a chosen busy message.
withLockFileWith :: Logger -> LockMode -> Text -> FilePath -> (PathLock -> IO a) -> IO a
withLockFileWith logger mode busyMessage lockPath =
  bracket (acquireLockFileWith logger mode busyMessage lockPath) releasePathLock
