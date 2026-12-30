{-# LANGUAGE RankNTypes #-}

-- | The open-store handle: the store directory, its database, and the
-- handle's lease on the store-wide garbage-collector lock.
--
-- == The lease
--
-- Every open t'Store' holds @.nova-nix\/gc.lock@ shared from 'openStore'
-- to 'closeStore'.  A collector needs that lock exclusively, so a
-- collection runs only while no other process has the store open, and a
-- process opening the store while one runs waits for it to finish.
-- 'withCollectorLock' is the one place a handle trades its shared lease
-- for the exclusive lock and back; "Nix.Store.GC" states why this is the
-- protocol and what the per-path locks cannot express.
--
-- The lease is this handle's own descriptor, and the OS treats each
-- descriptor as a separate holder: a process that opens two handles on
-- one store directory and collects through either waits forever on its
-- own other lease.  So a process that collects opens one handle on a store
-- directory.  One that never collects may have more, as @profile upgrade@
-- has.
--
-- == The daemon
--
-- A daemon serves a store through one handle, opened with
-- 'openDaemonStore', which holds @.nova-nix\/daemon.lock@ exclusively for
-- as long as it is open, so a second daemon cannot serve the store, and
-- a collection or delete by a command ('withCollectionDomain') cannot
-- run beside the daemon: it is refused, and the user collects through the
-- daemon instead ("Nix.Daemon.LocalStore").  The daemon's own
-- collection trades its lease as any collector does, but never waits for
-- another process to close the store while it holds the daemon's gate
-- ("Nix.Daemon.Gate"): 'tryCollectorLock' gives up at once when another
-- process has the store open, and the daemon asks again later.
--
-- == The directory's spelling
--
-- The database keys every row by the store directory's spelling
-- ("Nix.Store.DB"), so 'openStore' keys the handle by one canonical
-- spelling ('canonicalStoreDir') whatever the caller typed: relative or
-- absolute, with or without a trailing separator, through @.@ and
-- @..@.  Symlinks are left unresolved, as upstream's @absPath@ leaves
-- them on a @--store@ path: a store that has always been opened through
-- a symlinked spelling has its rows keyed by that spelling, and
-- resolving it would make every one of them foreign.  A Windows path
-- keeps its root as spelled, its drive, its share or its verbatim
-- prefix, so a store on a UNC share is not read as one on the current
-- drive, and a @..@ stops at the root ('canonicalStoreDirOn').
module Nix.Store.Handle
  ( -- * Handle
    Store (..),
    StoreUse (..),
    AutoOptimise (..),
    openStore,
    openDaemonStore,
    closeStore,
    canonicalStoreDir,

    -- * The collector lock
    CollectorLock,
    heldStore,
    withCollectorLock,
    tryCollectorLock,
    LeaseLost (..),
    gcLockFileName,
    gcLockFilePath,

    -- * The daemon's lock
    withCollectionDomain,
    daemonLockFileName,
    daemonLockFilePath,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, putMVar, takeMVar, withMVar)
import Control.Exception (Exception (..), IOException, SomeException, bracket, bracketOnError, mask, onException, throwIO, try)
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Host (currentHost)
import Nix.Logger (Logger)
import Nix.Store.CaseSensitive (CaseSensitivity, probeCaseSensitivity)
import Nix.Store.DB (StoreDB, closeStoreDB, createStoreDirectories, metaDirName, openStoreDB)
import Nix.Store.Lock (LockMode (..), PathLock, acquireLockFileWith, releasePathLock, tryAcquireLockFileWith, withLockFileWith)
import Nix.Store.Path (StoreDir (..), canonicalStoreDirOn)
import System.Directory (makeAbsolute)
import System.FilePath ((</>))

-- | An open store with database and configuration.  'stDir' is the
-- canonical spelling ('canonicalStoreDir'); 'stGcLease' is the handle's
-- shared hold on the collector lock, which 'withCollectorLock' swaps for
-- the exclusive lock and back; after a failed renewal the handle holds
-- none until it is closed.
data Store = Store
  { stDir :: !StoreDir,
    stDB :: !StoreDB,
    stGcLease :: !(MVar PathLock),
    -- | How the volume holding the store compares sibling names, probed
    -- at open ('probeCaseSensitivity') and consulted by every NAR
    -- materialization into the store.
    stCaseSensitivity :: !CaseSensitivity,
    -- | Where an operation through the handle reports what it is doing:
    -- a wait on a lock, a collection's progress, a substitution's
    -- messages, a build's messages and the lines its builder writes.
    stLogger :: !Logger,
    -- | Whether a daemon serves the store through this handle.
    stUse :: !StoreUse,
    -- | Whether a path added through the handle has its files linked to
    -- the identical files the store holds as it is added, upstream's
    -- @auto-optimise-store@ ("Nix.Store.Optimise").  A handle is opened
    -- with 'LeavesAdded', and its user sets what its configuration
    -- says.
    stAutoOptimise :: !AutoOptimise
  }

-- | Whether the store hard-links the files of each path it adds to the
-- identical files it already holds, upstream's @auto-optimise-store@.
data AutoOptimise
  = -- | It does, as each path is added.
    OptimisesAdded
  | -- | It does not: only an optimisation of the whole store links them.
    LeavesAdded
  deriving (Eq, Show)

-- | What a handle is for: a command's own use of the store, or the
-- daemon's serving of it, which holds the daemon's lock for as long as
-- the handle is open.
data StoreUse
  = UsedDirectly
  | ServedByDaemon !PathLock

-- | Upstream's name for the store-wide garbage-collector lock file.
gcLockFileName :: FilePath
gcLockFileName = "gc.lock"

-- | The collector lock file, beside the database under the metadata
-- directory.
gcLockFilePath :: StoreDir -> FilePath
gcLockFilePath dir = unStoreDir dir </> metaDirName </> gcLockFileName

-- | The name of the lock file a daemon holds exclusively while it serves
-- the store.
daemonLockFileName :: FilePath
daemonLockFileName = "daemon.lock"

-- | The daemon's lock file, beside the collector lock.
daemonLockFilePath :: StoreDir -> FilePath
daemonLockFilePath dir = unStoreDir dir </> metaDirName </> daemonLockFileName

-- | The spelling a store directory is keyed by: absolute, with @.@ and
-- @..@ collapsed, separators normalised and no trailing separator,
-- symlinks unresolved, and a Windows path's root kept as spelled
-- ('canonicalStoreDirOn').  On POSIX that is upstream's @absPath@ of a
-- @--store@ path; the module header says why symlinks stay.
canonicalStoreDir :: StoreDir -> IO StoreDir
canonicalStoreDir (StoreDir dir) = canonicalStoreDirOn currentHost . StoreDir <$> makeAbsolute dir

-- | Open a Nix store at the given directory, keyed by its canonical
-- spelling.  Creates the store directory and database if they don't
-- exist, the directories as 'createStoreDirectories' does.  The shared
-- lease is taken before the database is touched, so an opener arriving
-- during a collection reads nothing until the collection is over.  It
-- waits with the collector's own line: upstream's opener never waits
-- here (it hands its roots to the running collector through a socket
-- instead), so there is no upstream line for the wait, and the
-- collector's names what is being waited for.  A step that fails
-- once the lease is held releases what was taken before it, the database
-- and the lease, so a failed open holds nothing that a later collection
-- would wait on.  The line goes to the logger given, which the handle
-- keeps for its operations ('stLogger').  On Windows a store another
-- account could change is refused before the lease is taken, by
-- 'createStoreDirectories'.
openStore :: Logger -> StoreDir -> IO Store
openStore logger rawDir = do
  dir <- canonicalStoreDir rawDir
  createStoreDirectories dir
  openStoreAt logger dir UsedDirectly

-- | Open the store in a directory that exists, under the use given, which
-- the handle releases on 'closeStore'.
openStoreAt :: Logger -> StoreDir -> StoreUse -> IO Store
openStoreAt logger dir use =
  bracketOnError (acquireLockFileWith logger LockShared bigGcLockMessage (gcLockFilePath dir)) releasePathLock $ \lease ->
    bracketOnError (openStoreDB dir) closeStoreDB $ \db -> do
      -- After the directory exists: the probe answers for a path on disk,
      -- and a fresh store's directory sits on the volume it will live on.
      sensitivity <- probeCaseSensitivity (unStoreDir dir)
      leaseVar <- newMVar lease
      pure Store {stDir = dir, stDB = db, stGcLease = leaseVar, stCaseSensitivity = sensitivity, stLogger = logger, stUse = use, stAutoOptimise = LeavesAdded}

-- | Open the store for a daemon to serve, as 'openStore' does, and take
-- the daemon's lock exclusively for as long as the handle is open.  The
-- lock is tried before the shared lease is waited for, so a daemon that
-- starts while a command collects is told so at once, and one that starts
-- as the collection ends is not refused for its sake.  The lock is busy
-- when another daemon serves the store, or while a command collects it,
-- and the store is then not opened, with the reason as text.
openDaemonStore :: Logger -> StoreDir -> IO (Either Text Store)
openDaemonStore logger rawDir = do
  dir <- canonicalStoreDir rawDir
  createStoreDirectories dir
  claimed <- tryAcquireLockFileWith LockExclusive (daemonLockFilePath dir)
  case claimed of
    Nothing -> pure (Left (daemonBusyMessage dir))
    Just lock -> Right <$> openStoreAt logger dir (ServedByDaemon lock) `onException` releasePathLock lock

-- | The refusal of a second daemon, or of one that starts while a
-- command collects.
daemonBusyMessage :: StoreDir -> Text
daemonBusyMessage dir = "another daemon serves the store at " <> T.pack (unStoreDir dir) <> ", or a collection of it is running"

-- | Close the store: the database first, then the lease, so the lock
-- outlives every write this handle made, then the daemon's lock.  Waits
-- for an in-progress 'withCollectorLock' on another thread rather than
-- racing its swap.
closeStore :: Store -> IO ()
closeStore store = do
  closeStoreDB (stDB store)
  withMVar (stGcLease store) releasePathLock
  case stUse store of
    UsedDirectly -> pure ()
    ServedByDaemon lock -> releasePathLock lock

-- | Upstream's announcement when the collector lock is busy.
bigGcLockMessage :: Text
bigGcLockMessage = "waiting for the big garbage collector lock..."

-- | The collector lock could not be taken again after a collection:
-- the handle holds no lease, which a daemon serving on it must not go on
-- without.
newtype LeaseLost = LeaseLost IOException
  deriving (Show)

instance Exception LeaseLost where
  displayException (LeaseLost err) = "the store's collector lock could not be taken again: " <> displayException err

-- | Proof that the store-wide collector lock is held exclusively, by the
-- handle it names.  'withCollectorLock' and 'tryCollectorLock' are the
-- only ways to have one, so a function that takes one runs under the
-- lock and needs no lock of its own.  The type parameter belongs to the
-- one section that holds the lock, so the types of those two functions
-- keep a proof from being returned from it directly; an action that
-- captures a proof and runs after the section is not refused, and none
-- does.
newtype CollectorLock s = CollectorLock Store

-- | The handle that holds the lock.
heldStore :: CollectorLock s -> Store
heldStore (CollectorLock store) = store

-- | Run an action holding the collector lock exclusively, waiting while
-- other handles are open.  The handle's shared lease is released first
-- (the OS would otherwise count it as a competing holder), the exclusive
-- lock is taken, blocking with upstream's message, and a fresh shared
-- lease is taken back before the handle is returned to use, on every
-- exit.  Asynchronous exceptions are masked around the swap so the
-- handle is never left without a lease; the action itself runs
-- unmasked.  If the renewal itself fails (the lock file cannot be
-- opened again), the surrendered lease goes back instead, so the handle
-- stays closable: 'closeStore' releases it as a no-op, and the failure
-- reaches the caller as t'LeaseLost', whose handle holds no lease until
-- it is closed.  The message goes to the handle's logger.
withCollectorLock :: Store -> (forall s. CollectorLock s -> IO a) -> IO a
withCollectorLock store use = tradeLease store (withLockFileWith (stLogger store) LockExclusive bigGcLockMessage (gcLockFilePath (stDir store)) . const) (use (CollectorLock store))

-- | 'withCollectorLock' that does not wait for the lock: 'Nothing', the
-- action not run, when another handle has the store open.  A daemon takes
-- the lock this way while it holds its gate, so that no request of a
-- client waits behind another process that has the store open.  The lease
-- is taken back as after any collection, and cannot wait there: the only
-- holder of the exclusive lock besides the daemon is a command's
-- collection, which is refused while the daemon holds its lock.
tryCollectorLock :: Store -> (forall s. CollectorLock s -> IO a) -> IO (Maybe a)
tryCollectorLock store use = tradeLease store tryHolding (use (CollectorLock store))
  where
    tryHolding act = bracket (tryAcquireLockFileWith LockExclusive (gcLockFilePath (stDir store))) (traverse_ releasePathLock) (traverse (const act))

-- | Trade the handle's shared lease for the exclusive lock, by the section
-- given, which runs the action holding it, and take the lease back once
-- the section ends, however it ends ('withCollectorLock' says how a
-- failure to is told).
tradeLease :: Store -> (IO a -> IO b) -> IO a -> IO b
tradeLease store section act = mask $ \restore -> do
  lease <- takeMVar (stGcLease store)
  releasePathLock lease
  outcome <- try (restore (section act))
  renewal <- try (acquireLockFileWith (stLogger store) LockShared bigGcLockMessage (gcLockFilePath (stDir store))) `onException` putMVar (stGcLease store) lease
  case renewal of
    Left err -> putMVar (stGcLease store) lease *> throwIO (LeaseLost err)
    Right renewed -> do
      putMVar (stGcLease store) renewed
      either (\e -> throwIO (e :: SomeException)) pure outcome

-- | Run an action as a collection or a delete of the store's paths, which
-- may run only where no daemon serves the store: a command that opens the
-- store itself takes the daemon's lock shared for the action, and gets
-- 'Nothing', the action not run, when a daemon holds it.  The daemon's own
-- handle runs the action.  The lock is taken before the collector lock is
-- swapped for, so a command never waits behind the daemon's lease.
withCollectionDomain :: Store -> IO a -> IO (Maybe a)
withCollectionDomain store act = case stUse store of
  ServedByDaemon _ -> Just <$> act
  UsedDirectly ->
    bracket
      (tryAcquireLockFileWith LockShared (daemonLockFilePath (stDir store)))
      (traverse_ releasePathLock)
      (traverse (const act))
