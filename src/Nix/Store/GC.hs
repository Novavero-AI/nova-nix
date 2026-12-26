{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Garbage collection: roots, the reachability walk, the sweep, and the
-- checked delete of named paths.
--
-- == Roots
--
-- A root is a store path the collector keeps, with everything it
-- references transitively.  A store's own roots live beside its database,
-- under @\<store\>\/.nova-nix\/gcroots@, in two kinds:
--
-- * __Permanent roots__ are the operator's; nothing in nova-nix makes one.
--   Any entry under @gcroots@ except @auto@ is one: a symlink whose
--   target lies in the store roots the store path it lies in (the path
--   itself or anything beneath it), and a regular file named
--   @\<hash\>-\<name\>@ roots the path of that name, a form that works on
--   Windows without Developer Mode.
--
-- * __Indirect roots__ are made for an out-link ('makeOutLinkRoot'), such
--   as the @.\/result@ @build@ links to its output: the link
--   @PATH -> \<store path\>@, and a record @gcroots\/auto\/\<sha256 of PATH\>@
--   holding the bytes of PATH's absolute spelling.  The record is a
--   regular file, which every platform the store runs on can write.  A
--   record whose out-link is gone is stale and the next walk removes it,
--   but for a survey's, which changes nothing; one whose out-link no longer
--   points into the store roots nothing.
--   Gone is what the system calls absent and nothing else: a record whose
--   out-link the walk may not look at stays and is reported, and a look
--   that fails in any other way ends the walk, and with it the collection,
--   before anything is deleted.
--   'makeFileRoot' records a file in place of a link, which roots the path
--   it is named after, as a permanent root's file does.  It needs no right
--   to make links on Windows, and it is a root though the collector may
--   not look at it, as a service may not look into a user's own folder.
--
-- A store in a directory upstream's local store also uses
-- (@\/nix\/store@, or @\<root\>\/nix\/store@) reads, the same way, the
-- roots under upstream's @gcroots@ and @profiles@ in its state directory
-- ('upstreamStateDir'), where upstream's clients keep theirs.
--
-- There are no runtime roots (the files running processes have open or
-- mapped), so a program running out of an unrooted store path is not
-- protected.  A command's collection has no temporary roots either: the
-- lock below keeps every other process from the store while it runs.  A
-- daemon's collection keeps the temporary roots its connections hold
-- ("Nix.Daemon.LocalStore").  Upstream's @keep-derivations@, on by
-- default, keeps a @.drv@ while an output that names it as its deriver is
-- live, and @keep-outputs@ keeps a path while a @.drv@ that outputs it is
-- live.  Neither is implemented here, so a @.drv@ is kept only while
-- something references it, and an unrooted @.drv@ and the sources only it
-- references are collected.
--
-- == Reachability and the sweep
--
-- 'reachableFrom' is the pure walk over the references map: a root is
-- live, and so is everything a live path references.  'sweepPlan', also
-- pure, turns the valid set, the live set and the store directory's
-- entries into what to remove: every dead row, and every directory entry
-- that is neither live, nor the metadata directory, nor the links
-- directory, nor the lock file of a registered path, as upstream's sweep
-- removes them (a dead path's tree, a tree with no row from a build
-- interrupted before registration, the lock file a failed or interrupted
-- operation left, and junk).
-- 'collectGarbage' removes one dead path at a time, a path after every
-- dead path that references it, and for each its row, with its lock file,
-- and then its tree, for the reason 'deleteStorePathRaw' gives.
--
-- == Lock files
--
-- Upstream deletes a path's lock file once the path is valid, and leaves
-- the one a failed or interrupted operation held, which its collection
-- takes for a store path, as its name parses as one: it announces and
-- counts it as a path it deleted, lists it among the dead, and keeps it
-- while its hash part is a temporary root's.  Here a path keeps its lock
-- file once it is registered ("Nix.Store.Lock"), so an entry that is the
-- lock file of a registered path ('registeredPathLock') is one upstream's
-- store does not have: a collection neither announces, counts nor lists
-- it, a live path's stays, as it is a live path's normal state, and a dead
-- path's goes with its row, since under the exclusive lock no holder or
-- waiter exists for the deletion to strand.  The deletes of named paths
-- remove it with its row too.  Any other entry named like a lock file is
-- a path, as upstream's collection takes it: the lock file a failed or
-- interrupted operation left beside a path it did not make, which
-- upstream also leaves, and which stays while the path it is named for is
-- live, as upstream keeps one while its hash part is a temporary root's; a
-- tree an interrupted build left under such a name, such as
-- @HASH-Cargo.lock@; and, where lock files are kept in the state
-- directory, any entry of the store directory so named, as none there is
-- a lock file.  There a collection removes the lock file of each path
-- that is neither live nor registered, which is no entry of the store
-- directory, without naming or counting it.
--
-- A collection that deletes, and a delete of named paths, end as
-- upstream's do: they remove each entry of the links directory whose file
-- no path uses any more and say what the links save
-- ('Nix.Store.Optimise.deleteUnusedLinks').  A file with two names, one of
-- them in the links directory, counts as freed when the path that held the
-- other is deleted, as upstream counts it.
--
-- 'collectGarbageUpTo' stops once the bytes freed pass a limit, as
-- upstream's @max-freed@ does.  A path past the one that passed the limit
-- is as it was, valid and on disk, except where the sweep stops inside a
-- cycle of dead paths: those are unregistered together, so the ones of
-- the cycle past the limit are no longer valid, and their trees stay for
-- the next collection to delete as trees with no row.  'surveyGarbage'
-- makes the same plan and reports it, live paths and dead, and deletes
-- nothing, and 'findGarbage' is that report as a command asks for it, the
-- dead paths each with the size the database records.
--
-- == Spellings of the store directory
--
-- The database keys each row by the store directory's spelling at its
-- registration, and the collector compares that text with paths derived
-- from the handle's directory.  'Nix.Store.Handle.openStore' canonicalises
-- the spelling, so one directory named two ways keys the same rows, and a
-- store with rows but none under the directory it is opened at, such as
-- one moved or copied away from where it was made, is refused at the open
-- ("Nix.Store.DB").  A database with a row under the opened directory
-- opens, and a row of it registered under another spelling (a store used
-- at two directories) would look dead and be swept with its tree, so a
-- collection and a checked delete refuse when any row lies outside the
-- opened directory ('validPathsUnder').
--
-- == A store upstream Nix also manages
--
-- Upstream registers its paths in its own database, so in a directory
-- upstream also uses, one of its paths has no row here, no root here can
-- keep it, and the sweep would take it for an unregistered tree.  The
-- collector and the checked delete refuse such a store, as
-- "Nix.Store.Upstream" recognises it, before the lock is taken.
--
-- == Deleting named paths
--
-- A checked delete is a collection whose action is to delete the paths
-- it is given ('deleteStorePaths', 'deleteStorePathRaw'), as upstream's
-- is: it holds the exclusive lock, reads the roots once, and deletes each
-- path with the paths named with it that reference it, refusing a path the
-- live set keeps and one that a path not named references.
--
-- == The lock
--
-- Every open t'Store' handle holds the store-wide lock shared
-- ("Nix.Store.Handle"), and 'collectGarbage' and a checked delete trade
-- that lease for the exclusive lock while they run, so a collection runs
-- only while no other process has the store open, and a process opening
-- the store waits for it to finish.  That is coarser than the per-path
-- locks the builder and substituter hold, and deliberately so: a
-- per-path lock covers a path while it is being produced, not the window
-- between a dependency's registration and the build that consumes it, nor
-- the writers that register without one.  Upstream's collector also
-- serves a socket through which writers register roots with it, which
-- this store has no need of, as no writer runs during a collection.
-- 'findRoots' alone needs only the shared lease, since a listing changes
-- nothing another handle reads.
--
-- A daemon's connections share its one handle, so the file lock does not
-- hold them off one another: the daemon holds every request of a
-- connection that writes, or reads a store file, to a gate that a
-- collection takes alone ("Nix.Daemon.Gate"), and makes a temporary root
-- of each derivation and each output an operation realises, which keeps
-- the closures of those alive, so no writer runs during a collection there
-- either.  A store has one collector: while a daemon serves it, a
-- command's collection or delete is refused, rather than run beside the
-- daemon and wait on its lease for as long as it serves, and the user
-- collects through the daemon.
--
-- The collecting functions run under the lock and take the proof that it
-- is held ('CollectorLock'): a command's collection takes it by
-- 'withCollectorLock', waiting for every other process to close the
-- store, and a daemon's by @tryCollectorLock@ ("Nix.Store.Handle"),
-- which does not wait.
--
-- The extra roots a collection or a delete keeps alive come from an
-- action run once the lock is held, not from a set fixed before it, since
-- the temporary roots of a daemon's connections grow while a collection
-- waits for the lock.
module Nix.Store.GC
  ( -- * Roots
    GcRoot (..),
    findRoots,
    addOutLinkRoot,
    addLinkRoots,
    LinkRooting (..),
    makeOutLinkRoot,
    makeLinkRoots,
    addFileRoot,
    makeFileRoot,
    addIndirectRoot,
    gcRootsDir,
    autoRootsDir,
    gcRootsDirName,
    autoRootsDirName,
    indirectRootRecordName,

    -- * Reachability (pure)
    referencesMap,
    reachableFrom,
    referrersFirst,
    deletionOrder,

    -- * Collection
    GcResults (..),
    collectGarbage,
    collectGarbageUpTo,
    rootsOnly,
    UnusedLinks (..),
    Survey (..),
    surveyGarbage,
    DeadPath (..),
    findGarbage,
    SweepPlan (..),
    sweepPlan,
    gcSummaryLine,
    freedSummaryLine,
    wouldDeleteLine,

    -- * Deleting named paths
    StoreEntryName,
    storeEntryName,
    storeEntryNameText,
    DeleteOutcome (..),
    deleteStorePaths,
    argumentRefusal,
    deleteStorePathRaw,
    deleteSpecificPaths,

    -- * Messages
    findingRootsMessage,
    stillAliveMessage,
    unnamedReferrerMessage,
    specificStillAliveMessage,
    referenceCycleMessage,
  )
where

import Control.Exception (IOException, catch, catchJust, displayException, finally, mask, mask_, onException, throwIO, try, tryJust)
import Control.Monad (filterM, guard, join, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.State.Strict (StateT, get, put, runStateT)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (rights)
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Hash (sha256Digest)
import Nix.HostPath (absolutePath, hostPathBytes, hostPathFromBytes)
import Nix.Logger (Logger, logMessage, logWarning)
import Nix.ReferenceOrder (ReferenceCycle (..), orderByReferences)
import Nix.Store.DB (PathInfo (piNarSize), UnregisterResult (..), isValidPath, linksDirName, metaDirName, queryAllReferences, queryAllValidPaths, queryPathInfo, referenceCycleMessage, unregisterPathRow, unregisterPathRows)
import Nix.Store.Handle (CollectorLock, Store (..), heldStore, withCollectionDomain, withCollectorLock)
import Nix.Store.Lock (LockPlacement (..), lockFilePathOf, lockPlacement, lockedPathOf, prepareLockDirectory, removeLockFileOf, removeUnguardedLocks, withLockFile)
import Nix.Store.Optimise (deleteUnusedLinks)
import Nix.Store.Path (StoreDir (..), StorePath (spHash), defaultStoreDir, defaultStoreDirText, parseStorePath, parseStorePathBaseName, parseStorePathPrefix, platformStoreDir, storePathBasename, storePathHashLen, storePathToFilePath)
import Nix.Store.Size (renderSize)
import Nix.Store.Symlink (Look (..), WalkNode (..), classifyWalkNode, createSymlinkOfKind, lookAtNode, readBytes, readNames, readTarget, unlinkIfExists)
import Nix.Store.Tree (clearTreeCounting, flushFile)
import Nix.Store.TreeWalk (isHeldOpenError)
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal, upstreamStateDir)
import qualified NovaCache.Base32 as Base32
import System.Directory (createDirectoryIfMissing, doesPathExist, getSymbolicLinkTarget, listDirectory, pathIsSymbolicLink, renamePath)
import qualified System.Directory.OsPath as OsDir
import System.FilePath (normalise, splitDirectories, takeDirectory, takeFileName, (</>))
import qualified System.FilePath.Windows as Windows
import System.IO.Error (tryIOError)
import System.OsPath (OsPath, decodeFS, encodeFS)

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | Upstream's name for the roots directory.
gcRootsDirName :: FilePath
gcRootsDirName = "gcroots"

-- | Upstream's name for the indirect-root records under 'gcRootsDirName'.
autoRootsDirName :: FilePath
autoRootsDirName = "auto"

-- | The roots directory of a store, under its metadata directory.
gcRootsDir :: StoreDir -> FilePath
gcRootsDir dir = unStoreDir dir </> metaDirName </> gcRootsDirName

-- | The indirect-root records directory of a store.
autoRootsDir :: StoreDir -> FilePath
autoRootsDir dir = gcRootsDir dir </> autoRootsDirName

-- | The record name for an out-link, given the bytes of its absolute
-- spelling ('Nix.HostPath.hostPathBytes'): nix-base32 of their SHA-256,
-- so one out-link has one record however often it is re-registered.
-- Upstream hashes with SHA-1; the digest is an internal key and the store
-- has no SHA-1 primitive to spend on it.
indirectRootRecordName :: BS.ByteString -> FilePath
indirectRootRecordName link = T.unpack (Base32.encode (sha256Digest link))

-- | Where a record is written before it is renamed into @auto@: under
-- the metadata directory, which the roots walk never enters, so a
-- listing under the shared lease sees a record whole or not at all.
recordStagingPath :: StoreDir -> BS.ByteString -> FilePath
recordStagingPath dir link = unStoreDir dir </> metaDirName </> indirectRootRecordName link <> stagingSuffix

-- | The suffix of a record still being written.
stagingSuffix :: FilePath
stagingSuffix = ".tmp"

-- ---------------------------------------------------------------------------
-- Messages
-- ---------------------------------------------------------------------------

-- | Upstream's first progress line of a collection or a checked delete.
findingRootsMessage :: Text
findingRootsMessage = "finding garbage collector roots..."

-- | Upstream's progress line before the sweep.
deletingGarbageMessage :: Text
deletingGarbageMessage = "deleting garbage..."

-- | Upstream's progress line before a collection that only reports.
determiningMessage :: Text
determiningMessage = "determining live/dead paths..."

-- | Upstream's line when a collection has freed more bytes than its limit
-- and stops.
stoppingMessage :: Integer -> Text
stoppingMessage limit = "deleted more than " <> T.pack (show limit) <> " bytes; stopping"

-- | Upstream's per-path line of the sweep, given the entry's name: the
-- entry under the store directory every store path is computed under, in
-- single quotes, since upstream formats this store path as a string, not
-- as a path, and names it so wherever the store keeps its files.
deletingPathMessage :: Text -> Text
deletingPathMessage name = "deleting '" <> defaultStoreDirText <> "/" <> name <> "'"

-- | Upstream's line for an indirect-root record whose out-link is gone.
removingStaleLinkMessage :: FilePath -> FilePath -> Text
removingStaleLinkMessage record outLink =
  "removing stale link from " <> quotedPath record <> " to " <> quotedPath outLink

-- | Upstream's line for a symlink root naming a path the database does
-- not hold, with the target as the link spells it.
skippingInvalidRootMessage :: FilePath -> FilePath -> Text
skippingInvalidRootMessage link target =
  "skipping invalid root from " <> quotedPath link <> " to " <> quotedPath target

-- | Upstream's line for a roots-directory entry it cannot read.
unreadableRootMessage :: FilePath -> Text
unreadableRootMessage path = "cannot read potential root " <> quotedPath path

-- | The failure of a walk that cannot tell whether the out-link an entry
-- of the roots directory names is still there, given the entry, the
-- out-link and what the look at it failed with.  Upstream's names the
-- out-link alone, and this one the entry too, which is what a person
-- removes to go on without the out-link.
unfollowedRootMessage :: FilePath -> FilePath -> IOException -> Text
unfollowedRootMessage entry outLink failure =
  "cannot tell whether the garbage collector root "
    <> quotedPath outLink
    <> " is still there: "
    <> T.pack (ioe_description failure)
    <> "; if it is not needed, remove "
    <> quotedPath entry
    <> ", which names it"

-- | Upstream's sentence refusing a path a delete of named paths leaves
-- alive, given the path, which it puts in single quotes, since upstream
-- formats it as a string.
stillAliveSentence :: Text -> Text
stillAliveSentence path = "Cannot delete path '" <> path <> "' since it is still alive."

-- | This tool's refusal of a path a delete of named paths leaves alive
-- because a root keeps it, given the path: upstream's sentence, and a hint
-- that names what this tool has to find the root.  Upstream's hint names
-- @nix-store --query --roots@ and @--query --referrers@; this tool has
-- @store gc --print-roots@ for the first.
stillAliveMessage :: Text -> Text
stillAliveMessage path = stillAliveSentence path <> " To find out why, use: nova-nix store gc --print-roots"

-- | This tool's refusal of a path a delete of named paths leaves alive
-- because a path not named references it, given the path, the path that
-- one references, which is the path itself or a named path that
-- references it, and the path not named: upstream's sentence, and the
-- path that stands in the way, as this tool has no query of a path's
-- referrers to find it with.
unnamedReferrerMessage :: Text -> Text -> Text -> Text
unnamedReferrerMessage path referenced referrer =
  stillAliveSentence path <> " It is referenced" <> through <> " by '" <> referrer <> "', which is not named."
  where
    through
      | referenced == path = ""
      | otherwise = ", through '" <> referenced <> "',"

-- | Upstream's refusal, in its own words, of a path a delete of named
-- paths leaves alive, which a root keeps or a path not named references,
-- given the path, which it puts in single quotes, since upstream formats it
-- as a string.  A client of upstream's reads it ('deleteSpecificPaths'),
-- which has the queries its hint names.
specificStillAliveMessage :: Text -> Text
specificStillAliveMessage path =
  stillAliveSentence path <> " To find out why, use: nix-store --query --roots and nix-store --query --referrers"

-- | Upstream's progress line before a delete of named paths.
deletingSpecifiedMessage :: Text
deletingSpecifiedMessage = "deleting specified paths..."

-- | Upstream's refusal of an out-link inside the store, with this tool's
-- command in the parenthetical.
rootInsideStoreMessage :: FilePath -> Text
rootInsideStoreMessage link =
  "creating a garbage collector root ("
    <> quotedPath link
    <> ") in the Nix store is forbidden (are you running nova-nix build inside the store?)"

-- | The refusal of a Windows out-link holding an unpaired surrogate,
-- which has no bytes for its record to hold.
unrecordableLinkMessage :: FilePath -> Text
unrecordableLinkMessage link = "cannot register '" <> T.pack link <> "' as a garbage collector root: its name has no UTF-8 form"

-- | Upstream's refusal to clobber something that is not a store link.
alreadyExistsMessage :: FilePath -> Text
alreadyExistsMessage link = "cannot create symlink " <> quotedPath link <> "; already exists"

-- | A path as upstream's messages show one: between double quotes, with
-- nothing inside escaped.
quotedPath :: FilePath -> Text
quotedPath path = "\"" <> T.pack path <> "\""

-- | The refusal of a collection or a checked delete over a database
-- keyed under another spelling of the store directory.
storeSpellingMismatchMessage :: FilePath -> Text -> Text
storeSpellingMismatchMessage dir row =
  "the store was opened as '"
    <> T.pack dir
    <> "' but its database holds '"
    <> row
    <> "': the paths were registered under another spelling of the directory, and a collection would sweep every such path as dead"

-- ---------------------------------------------------------------------------
-- Roots
-- ---------------------------------------------------------------------------

-- | One root: the link (or record) that names it, for reporting, and the
-- store path it keeps, spelled as the database spells paths.  Ordered
-- by link, then path: the order @--print-roots@ lists them in.
data GcRoot = GcRoot
  { grLink :: !FilePath,
    grPath :: !Text
  }
  deriving (Eq, Ord, Show)

-- | A root candidate before the validity check: where it was found, the
-- parsed path, and the target text to report if the database does not
-- hold the path.  Upstream reports a symlink's invalid target with the
-- target as written and drops a regular file's silently, so only the
-- symlink forms carry a report.
data RootCandidate = RootCandidate
  { rcLink :: !FilePath,
    rcPath :: !StorePath,
    rcInvalidReport :: !(Maybe FilePath)
  }

-- | Every root the store has, valid paths only, each link once and
-- sorted as @--print-roots@ prints them: those under the store's own
-- roots directory and, for a store where upstream's local store would
-- keep its own, those under upstream's @gcroots@ and @profiles@ in its
-- state directory ('rootDirectories').  A symlink root naming a path
-- the database does not hold is reported and dropped, a regular-file
-- root naming one is dropped silently, both as upstream does.  Stale
-- indirect-root records are removed on the way, and an entry that
-- cannot be read is reported and skipped.  The handle's shared lease is
-- enough: a listing changes nothing another handle reads, and a record
-- is published by rename, so a concurrent 'addOutLinkRoot' is seen
-- whole or not at all.  The collector finds the roots the same way under
-- the exclusive lock, as the first step of a collection.
findRoots :: Store -> IO [GcRoot]
findRoots = findRootsWith RemovesStaleRecords

-- | What finding the roots does with a stale indirect-root record, one
-- whose out-link is gone.
data StaleRecords
  = -- | It removes the record and says so, as upstream does whatever it finds
    -- the roots for.
    RemovesStaleRecords
  | -- | It leaves the record and says nothing of it, as a survey does.
    KeepsStaleRecords

-- | 'findRoots', given what is done with stale records.
findRootsWith :: StaleRecords -> Store -> IO [GcRoot]
findRootsWith stale store = do
  candidates <- concat <$> mapM (walkRoots stale (stLogger store) (stDir store)) (rootDirectories (stDir store))
  Set.toAscList . Set.fromList . catMaybes <$> mapM validOnly candidates
  where
    validOnly candidate = do
      valid <- isValidPath (stDB store) (rcPath candidate)
      if valid
        then pure (Just (GcRoot (rcLink candidate) (T.pack (storePathToFilePath (stDir store) (rcPath candidate)))))
        else do
          mapM_ (logMessage (stLogger store) . skippingInvalidRootMessage (rcLink candidate)) (rcInvalidReport candidate)
          pure Nothing

-- | The directories a store's roots are found under: its own roots
-- directory, and for a store in a directory upstream's local store uses
-- ('upstreamStateDir'), upstream's @gcroots@ and @profiles@ beside its
-- database, where upstream's clients keep their roots and profiles, as
-- upstream's collector reads them.  A directory that is not there holds
-- no root.
rootDirectories :: StoreDir -> [FilePath]
rootDirectories dir = gcRootsDir dir : maybe [] (\state -> [state </> gcRootsDirName, state </> upstreamProfilesDirName]) (upstreamStateDir (unStoreDir dir))

-- | Upstream's directory of profiles in its state directory.
upstreamProfilesDirName :: FilePath
upstreamProfilesDirName = "profiles"

-- | Walk the roots directory.  A directory recurses; a symlink into the
-- store is a permanent root, and any other symlink is followed one hop
-- as upstream follows it; a regular file is an indirect-root record
-- under @auto@ and a basename-named permanent root elsewhere.  An entry
-- that may not be looked at or read, or that is gone once it is read, is
-- reported with upstream's line, stays and contributes nothing; any other
-- failure propagates, as upstream's does.  A record whose bytes do not have
-- the name it is under, which is what a write cut short leaves, names no
-- out-link to follow, so it is one that cannot be read, and the path it kept
-- is collected.  What the walk reports goes to the logger.
walkRoots :: StaleRecords -> Logger -> StoreDir -> FilePath -> IO [RootCandidate]
walkRoots stale logger storeDir path = do
  look <- lookAtNode path
  case look of
    LookRefused -> unread
    Looked WalkDirectory -> readNames path >>= maybe unread (fmap concat . mapM (walkRoots stale logger storeDir . (path </>)) . sort)
    Looked WalkSymlink -> readTarget path >>= maybe unread linked
    Looked WalkRegular
      | isUnderDir (autoRootsDir storeDir) path -> readBytes path >>= maybe unread recorded
      | otherwise -> pure [RootCandidate path sp Nothing | Just sp <- [parseStorePathBaseName (T.pack (takeFileName path))]]
    Looked WalkAbsent -> pure []
  where
    unread = reportUnread logger path
    linked target = case parseStoreTarget storeDir target of
      Just sp -> pure [RootCandidate path sp (Just target)]
      Nothing -> followIndirect stale logger storeDir path (takeDirectory path </> target)
    recorded bytes
      | indirectRootRecordName bytes /= takeFileName path = unread
      -- A record holding bytes no host path has, which on Windows only a
      -- hand edit leaves, names no out-link.
      | otherwise = traverse decodeFS (hostPathFromBytes bytes) >>= maybe (pure []) (followIndirect stale logger storeDir path)

-- | Report an entry of the roots directory that cannot be read, which
-- contributes no root.
reportUnread :: Logger -> FilePath -> IO [RootCandidate]
reportUnread logger entry = [] <$ logMessage logger (unreadableRootMessage entry)

-- | The second hop of an indirect root: the out-link the record names, or
-- the file ('makeFileRoot').  A symlink into the store is the root
-- (reported under the out-link's own path, which is what the user
-- created), and a regular file that a record under @auto@ names roots the
-- store path it is named after; an absent out-link ('lookAtNode') makes
-- such a record stale, and it is unlinked ('unlinkIfExists') or left, as
-- the 'StaleRecords' given says; anything else is not a root.  The removal
-- is reported to the logger, and a record that cannot be unlinked is passed
-- over, as upstream passes it over: it names no root, and the next
-- collection tries again.
--
-- A look that is refused is no absence.  A record that names a file by the
-- name of a store path keeps that path without one, and any other is
-- reported and stays, though the path it keeps does not, since only the
-- out-link says which path that is.  A look that fails names the record and
-- the out-link, so that a person can remove the one or mend the way to the
-- other.
followIndirect :: StaleRecords -> Logger -> StoreDir -> FilePath -> FilePath -> IO [RootCandidate]
followIndirect stale logger storeDir record outLink = do
  look <- lookAtNode outLink `catch` (throwIO . unfollowed)
  case look of
    LookRefused
      | null named -> reportUnread logger record
      | otherwise -> pure named
    Looked WalkSymlink -> (readTarget outLink `catch` (throwIO . unfollowed)) >>= maybe (reportUnread logger record) (pure . rootOf)
    Looked WalkRegular -> pure named
    Looked WalkAbsent
      | recorded,
        RemovesStaleRecords <- stale -> do
          logMessage logger (removingStaleLinkMessage record outLink)
          void (tryIOError (encodeFS record >>= unlinkIfExists))
          pure []
    Looked _ -> pure []
  where
    recorded = isUnderDir (autoRootsDir storeDir) record
    named = [RootCandidate outLink sp Nothing | recorded, Just sp <- [parseStorePathBaseName (T.pack (takeFileName outLink))]]
    rootOf target = [RootCandidate outLink sp (Just target) | Just sp <- [parseStoreTarget storeDir target]]
    unfollowed :: IOException -> IOException
    unfollowed = userError . T.unpack . unfollowedRootMessage record outLink

-- | The store path a link target names: upstream's @toStorePath@ after
-- its @isInStore@, so a target that is a store path, a trailing-separator
-- spelling of one, or anything beneath one names that path.  Tried under
-- the opened store, the platform store and the canonical store: the
-- three spellings a link written by this tool or by hand can carry.
parseStoreTarget :: StoreDir -> FilePath -> Maybe StorePath
parseStoreTarget storeDir target =
  listToMaybe (mapMaybe (`parseStorePathPrefix` targetText) [storeDir, platformStoreDir, defaultStoreDir])
  where
    targetText = T.pack target

-- | Whether a path is the directory or lies beneath it, by normalised
-- components: upstream's @isInDir@, without the separator games.
isUnderDir :: FilePath -> FilePath -> Bool
isUnderDir dir path = splitDirectories (normalise dir) `isPrefixOf` splitDirectories (normalise path)

-- | Register an out-link as an indirect root in a local store:
-- 'makeOutLinkRoot' over the handle's canonical store directory.  The
-- store's lease already holds collection off while the link is made, so a
-- path needs no temporary root first.  The record is written under the
-- metadata directory and renamed into @auto@, so a listing under the
-- shared lease never reads a torn one, and a record already holding the
-- link is left alone, since its content is a function of its name.
addOutLinkRoot :: Store -> FilePath -> StorePath -> IO (Either Text FilePath)
addOutLinkRoot store = makeOutLinkRoot (stDir store) (localRooting store)

-- | Root links that are there in a local store: 'makeLinkRoots', as
-- 'addOutLinkRoot' is 'makeOutLinkRoot'.
addLinkRoots :: Store -> [FilePath] -> IO (Either Text ())
addLinkRoots store = makeLinkRoots (localRooting store)

-- | Keep a path of a local store by a file: 'makeFileRoot', as
-- 'addOutLinkRoot' is 'makeOutLinkRoot'.
addFileRoot :: Store -> FilePath -> StorePath -> IO (Either Text ())
addFileRoot store = makeFileRoot (stDir store) (localRooting store)

-- | How a local store roots what is made while its lease is held.
localRooting :: Store -> LinkRooting
localRooting store = LinkRooting (\_ -> pure (Right ())) (\_ -> pure ()) (\bytes -> Right () <$ publishRecord (stDir store) bytes)

-- | How a store keeps an out-link's path from collection, or a file's:
-- while the link is made, and once it is.
data LinkRooting = LinkRooting
  { -- | Keep a path from collection until the link exists.
    lrHold :: !(StorePath -> IO (Either Text ())),
    -- | Ready links, which exist, for the collections that read them.
    lrReady :: !([FilePath] -> IO ()),
    -- | Record the link as a root, given the bytes of its absolute
    -- spelling.
    lrRecord :: !(ByteString -> IO (Either Text ()))
  }

-- | Make an out-link and root it, over a store directory: upstream's
-- @addPermRoot@.  The link's spelling is made absolute and collapsed
-- without resolving symlinks ('absolutePath', upstream's @canonPath@), so
-- a @..@ cannot spell a link into the store past the refusal.  The
-- spelling is the link's own bytes throughout, so a link no text can spell
-- is created, recorded and found again under the name it was given; on
-- Windows one holding an unpaired surrogate, which has no bytes to record,
-- is refused.  A link inside the store is refused, as is clobbering
-- anything that is not already a symlink into the store; an existing store
-- link is replaced.  The link's parent directories are created, as
-- upstream's @makeSymlink@ creates them.
--
-- The path is held ('lrHold') after those refusals and before the link is
-- looked at, and the record is made ('lrRecord') once the link exists, so
-- a failed link (Windows without Developer Mode) leaves no record naming
-- it.  Whichever of the two fails is the answer.  The link is readied
-- ('lrReady') before it is recorded, so no collection finds the record of a
-- link it may not read yet.  Upstream replaces the link atomically through a
-- temporary name and a rename; a rename cannot replace a directory symlink
-- on Windows, so the old link is unlinked ('unlinkIfExists'), never emptied
-- as a directory should one be put at its name meanwhile, and the new one
-- created, one code path for every platform, and the link is briefly absent
-- rather than briefly two things.
makeOutLinkRoot :: StoreDir -> LinkRooting -> FilePath -> StorePath -> IO (Either Text FilePath)
makeOutLinkRoot dir rooting rawLink sp = runExceptT $ do
  (spelled, link, linkBytes) <- ExceptT (heldSpelling dir rooting rawLink sp)
  node <- liftIO (classifyWalkNode link)
  replaceable <- liftIO $ case node of
    WalkAbsent -> pure True
    WalkSymlink -> isJust . parseStoreTarget dir <$> getSymbolicLinkTarget link
    _ -> pure False
  unless replaceable (throwError (alreadyExistsMessage link))
  liftIO $ do
    when (node == WalkSymlink) (unlinkIfExists spelled)
    createDirectoryIfMissing True (takeDirectory link)
  target <- liftIO (encodeFS (storePathToFilePath dir sp))
  ExceptT (createSymlinkOfKind spelled target)
  liftIO (lrReady rooting [link])
  ExceptT (lrRecord rooting linkBytes)
  pure link

-- | Keep a store path by a file: an empty one in the directory given,
-- which is made where it is missing, named after the path and recorded as
-- an out-link is.  The path is kept until the file is removed.  The file is
-- not readied ('lrReady'), since a collector that may not look at it keeps
-- the path by its name.  A file in the store is refused, as a link there is.
makeFileRoot :: StoreDir -> LinkRooting -> FilePath -> StorePath -> IO (Either Text ())
makeFileRoot dir rooting directory sp = runExceptT $ do
  (_, file, fileBytes) <- ExceptT (heldSpelling dir rooting (directory </> T.unpack (storePathBasename sp)) sp)
  ExceptT (first (unmade file) <$> tryIOError (createDirectoryIfMissing True (takeDirectory file) *> BS.writeFile file BS.empty))
  ExceptT (lrRecord rooting fileBytes)
  where
    unmade file failure = "cannot make " <> quotedPath file <> ", which would keep a store path from collection: " <> T.pack (displayException failure)

-- | The absolute spelling of what is to root a store path, as a path, as a
-- 'FilePath' and as the bytes a record holds, once the store path is held
-- ('lrHold'), or why it cannot root one.
heldSpelling :: StoreDir -> LinkRooting -> FilePath -> StorePath -> IO (Either Text (OsPath, FilePath, ByteString))
heldSpelling dir rooting raw sp = do
  cwd <- OsDir.getCurrentDirectory
  spelled <- absolutePath cwd <$> encodeFS raw
  link <- decodeFS spelled
  runExceptT $ do
    when (isUnderDir (unStoreDir dir) link) (throwError (rootInsideStoreMessage link))
    linkBytes <- maybe (throwError (unrecordableLinkMessage link)) pure (hostPathBytes spelled)
    ExceptT (lrHold rooting sp)
    pure (spelled, link, linkBytes)

-- | Root links that are there, as 'makeOutLinkRoot' roots the one it makes:
-- all of them are readied ('lrReady'), and then each is recorded
-- ('lrRecord'), until the first that cannot be, which is the answer.  A
-- record that is there stays as it is, and one that is gone, since a
-- collection drops the record of a link it does not find, as while the
-- link's drive is away, is made again.  No link is made again, so each keeps
-- its time.
--
-- The paths are not held ('lrHold'): one that nothing else keeps is a
-- collection's to take until its link's record is made, so a caller that has
-- just added a path holds it.
makeLinkRoots :: LinkRooting -> [FilePath] -> IO (Either Text ())
makeLinkRoots rooting links = do
  lrReady rooting links
  cwd <- OsDir.getCurrentDirectory
  runExceptT (traverse_ (recordFrom cwd) links)
  where
    recordFrom :: OsPath -> FilePath -> ExceptT Text IO ()
    recordFrom cwd link = do
      spelled <- liftIO (absolutePath cwd <$> encodeFS link)
      linkBytes <- maybe (throwError (unrecordableLinkMessage link)) pure (hostPathBytes spelled)
      ExceptT (lrRecord rooting linkBytes)

-- | Record a link someone else made as a root, by the bytes of its
-- absolute spelling, as upstream records an indirect root: what
-- the link names is kept for as long as it names a store path, and a
-- record whose link has gone is removed as roots are found.
addIndirectRoot :: Store -> BS.ByteString -> IO ()
addIndirectRoot store = publishRecord (stDir store)

-- | Write an out-link's record into @auto@ by rename, given the bytes of
-- the link's spelling, unless a record with that content is already
-- there.  The record is flushed before the rename, so that a power cut
-- leaves no record without its bytes, which would keep nothing.
publishRecord :: StoreDir -> BS.ByteString -> IO ()
publishRecord dir content = do
  let record = autoRootsDir dir </> indirectRootRecordName content
      staging = recordStagingPath dir content
  createDirectoryIfMissing True (autoRootsDir dir)
  existing <- try (BS.readFile record) :: IO (Either IOException BS.ByteString)
  when (existing /= Right content) $ do
    BS.writeFile staging content
    flushFile staging
    renamePath staging record

-- ---------------------------------------------------------------------------
-- Reachability
-- ---------------------------------------------------------------------------

-- | The references map from the edge list 'queryAllReferences' returns.
referencesMap :: [(Text, Text)] -> Map Text [Text]
referencesMap edges = Map.fromListWith (flip (++)) [(referrer, [reference]) | (referrer, reference) <- edges]

-- | Every path reachable from the roots over the references map: the
-- roots themselves and, transitively, everything they reference.  A
-- root or a reference the map does not know is still reachable (it is
-- named), just a dead end; cycles terminate on the visited set.
reachableFrom :: Map Text [Text] -> [Text] -> Set Text
reachableFrom refs = go Set.empty
  where
    go !seen [] = seen
    go !seen (path : pending)
      | Set.member path seen = go seen pending
      | otherwise = go (Set.insert path seen) (Map.findWithDefault [] path refs ++ pending)

-- | Paths ordered so that each comes before every one of them it
-- references, given what each references, as upstream orders the paths it
-- deletes together: the reverse of 'orderByReferences', whose walk is
-- upstream's.  A reference outside the paths, or from a path to itself, is
-- not followed, and a cycle among them, which has no such order, is the
-- reference that closes it, as upstream reports one.
referrersFirst :: Map Text [Text] -> Set Text -> Either (ReferenceCycle Text) [Text]
referrersFirst references paths =
  reverse . map fst <$> orderByReferences (Set.fromList . flip (Map.findWithDefault []) references) (Map.fromSet id paths)

-- ---------------------------------------------------------------------------
-- The live set
-- ---------------------------------------------------------------------------

-- | The live set at one moment under the exclusive collector lock: the
-- roots' closure over the references map.  Only 'withLiveSet' and the
-- collections make one, and no export takes or returns one, so a checked
-- delete holding it holds the lock it was made under and the roots of
-- its own store.
newtype LiveSet = LiveSet (Set Text)

-- | Whether the live set holds a path, spelled as the database spells it.
isLive :: LiveSet -> Text -> Bool
isLive (LiveSet live) path = Set.member path live

-- | What the collector lock is taken for, which words the refusal when a
-- daemon serves the store.
data Chore = Collecting | Listing | Deleting

-- | The refusal of a collection, a listing of what one would delete, or a
-- delete by a command while a daemon serves the store: the daemon does it.
daemonServesMessage :: Chore -> Store -> Text
daemonServesMessage chore store =
  "a daemon serves the store at " <> T.pack (unStoreDir (stDir store)) <> "; " <> verb <> " through it with --store daemon"
  where
    verb = case chore of
      Collecting -> "collect"
      Listing -> "list"
      Deleting -> "delete"

-- | The paths that reference each path, by the path, spelled as the
-- database spells them.
type Referrers = Map Text [Text]

-- | Run a collection, a listing of what one would delete, or a checked delete
-- as a command does, holding the collector lock, waiting for every other
-- process to close the store. Refused, with the action not run, for a store
-- upstream Nix's database may also manage, before any lock is taken, and for
-- a command while a daemon serves the store.
underLock :: Chore -> Store -> (forall s. CollectorLock s -> IO (Either Text a)) -> IO (Either Text a)
underLock chore store = underLockWithin chore store id

-- | 'underLock', with the wait for the collector lock and all that follows
-- it, to the lock's release, run inside the function given, once neither
-- refusal that precedes the wait has been made.
underLockWithin :: Chore -> Store -> (IO (Either Text a) -> IO (Either Text a)) -> (forall s. CollectorLock s -> IO (Either Text a)) -> IO (Either Text a)
underLockWithin chore store within use =
  unlessUpstreamManaged store $
    fromMaybe (Left (daemonServesMessage chore store)) <$> withCollectionDomain store (within (withCollectorLock store use))

-- | The preamble of every collection and checked delete once the lock is
-- held, which the action runs after.  Refused, with the action not run,
-- when the database holds a path outside the opened directory.
-- Otherwise the action runs given the valid paths, the live set as it
-- stands with the extra roots the action given among its roots, and who
-- references each path, after upstream's roots line.
inspecting :: StaleRecords -> CollectorLock s -> IO (Set StorePath) -> (Set Text -> LiveSet -> Referrers -> IO a) -> IO (Either Text a)
inspecting stale held extraRoots act = do
  checked <- validPathsUnder store
  case checked of
    Left err -> pure (Left err)
    Right valid -> do
      logMessage (stLogger store) findingRootsMessage
      (live, referrers) <- liveSetOf stale store extraRoots
      Right <$> act valid live referrers
  where
    store = heldStore held

-- | Run a checked delete under the exclusive collector lock with the
-- live set as it stands and who references each path ('underLock'), after
-- upstream's line for a delete of named paths, and then the action given,
-- as the delete ends, however it ends, an exception or an interrupt
-- included, once the lock is released, if it has started ('endingDelete').
-- The refusal given is looked for first, once the lock is held, and one
-- found is made before the delete starts, as upstream refuses an argument
-- before it collects.  Every caller consumes the set inside the action and
-- returns no part of it.
withLiveSet :: Store -> IO (Set StorePath) -> IO () -> IO (Maybe Text) -> (LiveSet -> Referrers -> IO a) -> IO (Either Text a)
withLiveSet store extraRoots ending refusedFirst act =
  underLockWithin Deleting store (endingDelete ending) $ \held ->
    refusedFirst >>= \case
      Just refusal -> pure (Left refusal)
      Nothing -> inspecting RemovesStaleRecords held extraRoots (\_ live referrers -> logMessage (stLogger store) deletingSpecifiedMessage *> act live referrers)

-- | Run a delete of named paths and then the action given as it ends,
-- however it ends, an exception or an interrupt included, if it has
-- started, as upstream's delete prints its summary from a guard around its
-- collector's call: it has started once the refusals of a store upstream
-- Nix's database may also manage and of one a daemon serves have not been
-- made, which come before, as upstream refuses a store it cannot open
-- before its guard, so the wait for the collector lock is within it, and
-- unless its rows were refused for a database keyed under another spelling
-- of the directory ('Left'), which is such a refusal too.  It runs once
-- the collector lock is released, as upstream's guard runs once its
-- collector has let go of its lock.  Interrupts are masked but where the
-- delete waits and works, so one cannot come between its end and the
-- action.  An exception from the action ends the call in place of what
-- ended the delete, so an action that must not change the outcome, as a
-- summary's, catches its own.
endingDelete :: IO () -> IO (Either Text a) -> IO (Either Text a)
endingDelete ending run = mask $ \restore -> do
  outcome <- restore run `onException` ending
  outcome <$ traverse_ (const ending) outcome

-- | The closure of the roots as they stand and the extra roots the
-- action gives, which a caller keeps alive for the paths it is working
-- with, as upstream's temporary roots are, and who references each path;
-- the caller holds the collector lock, and the action runs under it.
liveSetOf :: StaleRecords -> Store -> IO (Set StorePath) -> IO (LiveSet, Referrers)
liveSetOf stale store extraRoots = do
  roots <- findRootsWith stale store
  extraPaths <- extraRoots
  edges <- queryAllReferences (stDB store)
  let extra = [T.pack (storePathToFilePath (stDir store) sp) | sp <- Set.toList extraPaths]
      referrers = Map.fromListWith (++) [(reference, [referrer]) | (referrer, reference) <- edges]
  pure (LiveSet (reachableFrom (referencesMap edges) (map grPath roots <> extra)), referrers)

-- | Run a collection or a checked delete unless upstream Nix's database
-- may also manage the store, as the handle spells its directory or as
-- its links resolve ("Nix.Store.Upstream").  The paths upstream
-- registers have no row here, so no root keeps one and every one would
-- be deleted as an unregistered tree.  The look reads nothing of this
-- store's, so it runs before the collector lock and a refusal does not
-- wait behind an open handle.
unlessUpstreamManaged :: Store -> IO (Either Text a) -> IO (Either Text a)
unlessUpstreamManaged store act =
  upstreamManagedRefusal DeletesUpstreamPaths (stDir store) >>= maybe act (pure . Left)

-- | Every valid path as the database spells it, refused when one lies
-- outside the opened directory: the collector and the checked delete
-- compare row text with paths derived from the handle's directory, and
-- a row registered under another spelling of the directory would
-- compare as dead and be swept with its tree.
-- 'Nix.Store.Handle.openStore' canonicalises the spelling, so this fires
-- only for a store whose rows and directory genuinely disagree.
validPathsUnder :: Store -> IO (Either Text (Set Text))
validPathsUnder store = do
  valid <- queryAllValidPaths (stDB store)
  pure $ case filter (not . isUnderDir dir . T.unpack) valid of
    [] -> Right (Set.fromList valid)
    (stray : _) -> Left (storeSpellingMismatchMessage dir stray)
  where
    dir = unStoreDir (stDir store)

-- ---------------------------------------------------------------------------
-- Collection
-- ---------------------------------------------------------------------------

-- | What a collection removed: every store directory entry deleted, in
-- the order deleted, which is what upstream announces and counts, and the
-- bytes those trees held.  A dead row with no tree is unregistered
-- without either, and so is the lock file of a registered path, which goes
-- with its row ('registeredPathLock').  An entry is the path as the store
-- directory spells it, kept as the file system names it, so a name that is
-- no text is not altered.
data GcResults = GcResults
  { gcrDeleted :: ![FilePath],
    gcrBytesFreed :: !Integer
  }
  deriving (Eq, Show)

-- | What a sweep removes, each list sorted.
data SweepPlan = SweepPlan
  { -- | Every valid path outside the live set, to unregister whether or
    -- not its tree exists.
    spDeadRows :: ![Text],
    -- | Every store directory entry to delete, in full as the file system
    -- names it: a dead path's tree, a store-shaped tree with no row (a
    -- build interrupted before registration), the lock file a failed or
    -- interrupted operation left beside a path that is not live, and junk.
    -- The metadata directory, the links directory, every live path and the
    -- lock file of every registered path stay, a dead path's to go with
    -- its row.
    spTrees :: ![FilePath]
  }
  deriving (Eq, Show)

-- | The sweep plan over where lock files are kept, the valid set, the live
-- set and the store directory's entries.  The lock-file test is the one
-- 'deleteStorePathRaw' makes ('registeredPathLock'), so a dead row's tree
-- goes whatever its name, the lock file of a registered path stays for
-- its row, and any other entry named like a lock file goes as a path,
-- unless the path it is named for is live: that is the lock file of an
-- operation that may still run, which upstream keeps while its hash part
-- is a temporary root's.
sweepPlan :: LockPlacement -> StoreDir -> Set Text -> Set Text -> [FilePath] -> SweepPlan
sweepPlan placement storeDir valid live entries =
  SweepPlan
    { spDeadRows = Set.toAscList (Set.difference valid live),
      spTrees = Set.toAscList (Set.fromList [fullPath entry | entry <- entries, swept entry])
    }
  where
    fullPath entry = unStoreDir storeDir </> entry
    -- Rows and roots are text, which a store path's name always is, so an
    -- entry whose name is no text matches none of them.
    spelled = T.pack . fullPath
    swept entry =
      entry `notElem` [metaDirName, linksDirName]
        && not (Set.member (spelled entry) live)
        && isNothing (registeredPathLock placement registered (T.pack entry))
        && (Set.member (spelled entry) valid || not (guardsLivePath entry))
    registered name = Set.member (spelled (T.unpack name)) valid
    guardsLivePath entry = maybe False (\guarded -> Set.member (spelled (T.unpack guarded)) live) (lockedPathOf (T.pack entry))

-- | The registered path an entry of the store directory is the lock file
-- of, given where this system keeps lock files and whether a row bears a
-- store path's basename: the path whose name with the lock suffix is the
-- entry's ('lockedPathOf'), where lock files are kept beside the paths, a
-- row bears the path, and none bears the entry.  Upstream deletes a path's
-- lock file once the path is valid, so its store has no such file, and
-- here it goes with its path's row.  Any other entry is a path to a
-- collection and to a delete, as it is to upstream's: an entry named like
-- the lock file of a path no row bears, which a failed or interrupted
-- operation left as upstream's does, and, where lock files are kept in the
-- state directory, every entry, as none of them is a lock file there.
registeredPathLock :: LockPlacement -> (Text -> Bool) -> Text -> Maybe Text
registeredPathLock placement registered entry = case placement of
  InStateDirectory -> Nothing
  BesidePath -> do
    guarded <- lockedPathOf entry
    guard (registered guarded && not (registered entry))
    pure guarded

-- | Collect garbage as a command does: find the roots, the extra roots
-- given among them, walk the references, then remove every dead or
-- unregistered tree, and the row of each dead path before its tree, one
-- path at a time.  Holds the collector lock throughout, waiting for every
-- other process to close the store.  Refused for a store upstream Nix's
-- database may also manage, before the lock is taken, over a database
-- keyed under another spelling of the directory, and while a daemon
-- serves the store.  The progress lines are upstream's, told to the
-- handle's logger, the links no path uses among them
-- ('deleteUnusedLinks'); the summary is the caller's to print
-- ('gcSummaryLine').
collectGarbage :: Store -> Set StorePath -> IO (Either Text GcResults)
collectGarbage store extraRoots = underLock Collecting store (\held -> collectGarbageUpTo held (pure extraRoots) Nothing)

-- | Collect garbage under the collector lock the caller holds, with the
-- extra roots an action gives, run once the lock is held, and a limit on
-- the bytes freed: the sweep stops after the deletion that takes the bytes
-- freed above it, as upstream's does, with upstream's line.  Each dead
-- path is removed whole before the next, a path after every dead path
-- that references it, so a path past the limit is as it was, valid and on
-- disk, except where the sweep stops inside a cycle of dead paths: those
-- are unregistered together, so the ones of the cycle past the limit are
-- no longer valid, and their trees stay for the next collection.  Only
-- the entries removed are reported: the lock file of each path whose row
-- it removes goes with the row unreported ('unregisterRow'), and so,
-- where lock files are kept in the state directory, does the lock file of
-- each path that is neither live nor registered.
-- Once the sweep has stopped, whether at its end or at the limit, the
-- links no path uses are removed ('deleteUnusedLinks'), as upstream's
-- collection ends.
collectGarbageUpTo :: CollectorLock s -> IO (Set StorePath) -> Maybe Integer -> IO (Either Text GcResults)
collectGarbageUpTo held extraRoots limit = planned RemovesStaleRecords held extraRoots $ \_ holds plan referrers -> do
  logMessage (stLogger store) deletingGarbageMessage
  let dead = Set.fromList (spDeadRows plan)
      trees = Set.fromList (spTrees plan)
      removing path = Removal {unregister = unregisterDead store dead path, hasTree = Set.member path trees}
  results <- sweep store limit removing (deletionOrder referrers dead (Set.toAscList (Set.union (Set.map T.unpack dead) trees)))
  removeUnguardedLocks (stLogger store) (stDir store) (\path -> if holds path then pure True else stillRegistered path)
  results <$ deleteUnusedLinks store
  where
    store = heldStore held
    -- A dead path a limited sweep did not reach is still registered, and
    -- keeps its lock file with it.
    stillRegistered path = maybe (pure False) (isValidPath (stDB store)) (parseStorePath (stDir store) (T.pack path))

-- | What a collection of the whole store that may free no byte does: it
-- takes the lock, says it finds the roots, finds them, and, naming no
-- sweep, removes the links no path uses where the collection is one that
-- deletes ('deleteUnusedLinks'), and returns with nothing, as upstream's
-- does.  One that only lists paths changes nothing, as 'surveyGarbage' does.
rootsOnly :: CollectorLock s -> UnusedLinks -> IO (Either Text ())
rootsOnly held = \case
  DeletesUnusedLinks -> finding RemovesStaleRecords (deleteUnusedLinks (heldStore held))
  KeepsUnusedLinks -> finding KeepsStaleRecords (pure ())
  where
    finding stale act = inspecting stale held (pure Set.empty) (\_ _ _ -> act)

-- | Whether a collection ends by removing the links no path uses.
data UnusedLinks
  = -- | It does, as one that deletes does.
    DeletesUnusedLinks
  | -- | It does not, as one that only lists paths does not.
    KeepsUnusedLinks
  deriving (Eq, Show)

-- | What removing one entry of a sweep takes: its row unregistered, when
-- it has one, and its tree removed, when it has one.
data Removal = Removal
  { unregister :: IO (),
    hasTree :: !Bool
  }

-- | Remove entries in order, each whole before the next: its row, then
-- its tree, which is counted as 'deleteTree' counts, and stop after the
-- entry that takes the bytes freed above the limit, when there is one,
-- with upstream's line.  The entries after it are as they were.
sweep :: Store -> Maybe Integer -> (FilePath -> Removal) -> [FilePath] -> IO GcResults
sweep store limit removal = go emptyTally
  where
    go tally = \case
      [] -> pure (tallyResults tally)
      path : rest -> do
        let step = removal path
        unregister step
        if hasTree step
          then
            removeOne SkipHeldNodes store limit tally path >>= \case
              Swept next -> go next rest
              Stopped halted -> pure (tallyResults halted)
          else go tally rest

-- | Unregister a path's row when it is a dead one.
unregisterDead :: Store -> Set Text -> FilePath -> IO ()
unregisterDead store dead path = when (Set.member row dead) (unregisterRow store dead row)
  where
    row = T.pack path

-- | Unregister one dead row, given the dead rows, and remove the lock file
-- of each row it unregisters, which goes with its row: upstream's store
-- has none for a valid path, and one left beside a path no row bears is a
-- path to a collection.  The rows that reference it are gone already, as
-- 'deletionOrder' and 'referrersFirst' arrange, except where a
-- collection's dead rows reference one another in a cycle, as the outputs
-- of one derivation may, which has no order: a delete of named paths
-- refuses one, and a collection unregisters the row with the dead rows that
-- reference it, and those that reference them, in one transaction, and
-- their own turns find nothing left to unregister.  Loud when a row that
-- is not dead references it, which no live path does.
unregisterRow :: Store -> Set Text -> Text -> IO ()
unregisterRow store dead row = go (Set.singleton row)
  where
    go batch =
      unregisterPathRows (stDB store) (Set.toAscList batch) >>= \case
        RowReferenced referrers
          | all (`Set.member` dead) referrers && not (all (`Set.member` batch) referrers) -> go (Set.union batch (Set.fromList referrers))
          | otherwise -> throwIO (userError ("cannot remove " <> T.unpack row <> ", which is referenced by " <> T.unpack (T.intercalate ", " referrers)))
        _ -> traverse_ (removeLockFileOf (stLogger store) (stDir store) . takeFileName . T.unpack) batch

-- | The order dead paths are removed in, given who references each path
-- and which paths are dead: the paths given, in the order given, each
-- after every dead path that references it, so no row is unregistered
-- while a row that references it stays.  A cycle among dead paths is cut
-- where the walk meets a path it entered, and a path that is no dead path
-- has no referrers to wait for.
deletionOrder :: Map Text [Text] -> Set Text -> [FilePath] -> [FilePath]
deletionOrder referrers dead paths = reverse (snd (foldl' visit (Set.empty, []) paths))
  where
    visit (seen, placed) path
      | Set.member path seen = (seen, placed)
      | otherwise =
          let (seenAfter, placedAfter) = foldl' visit (Set.insert path seen, placed) (referring path)
           in (seenAfter, path : placedAfter)
    referring path
      | Set.member row dead = [T.unpack r | r <- sort (Map.findWithDefault [] row referrers), r /= row, Set.member r dead]
      | otherwise = []
      where
        row = T.pack path

-- | What a survey of the store finds.
data Survey = Survey
  { -- | Every store path the roots and the extra roots keep that is in
    -- the store directory, valid or not, and an entry named like the lock
    -- file of a path whose hash part an extra root has, but the lock file
    -- of a registered path ('registeredPathLock'), sorted, each spelled in
    -- full under the store directory.  A valid path whose tree is gone is
    -- not among them.
    surveyLive :: ![Text],
    -- | Every store path a collection would remove, sorted and spelled
    -- the same way, as the file system names them: a dead path's tree, a
    -- tree with no row, and the lock file a failed or interrupted
    -- operation left.  An entry that is no store path, which a collection
    -- also removes, is left out, since a report names store paths.
    surveyDead :: ![FilePath]
  }
  deriving (Eq, Show)

-- | The plan of a collection, reported and not carried out: the live
-- and the dead paths, under the collector lock the caller holds, with
-- upstream's progress lines for a report.  It changes nothing: a stale
-- indirect-root record stays, and what its link kept is dead, as it is to a
-- collection.
surveyGarbage :: CollectorLock s -> IO (Set StorePath) -> IO (Either Text Survey)
surveyGarbage held extraRoots = planned KeepsStaleRecords held extraRoots $ \kept _ plan _ -> do
  logMessage (stLogger store) determiningMessage
  let storePath = isJust . parseStorePath (stDir store)
  pure Survey {surveyLive = filter storePath (Set.toAscList kept), surveyDead = filter (storePath . T.pack) (spTrees plan)}
  where
    store = heldStore held

-- | A store path a collection would delete.
data DeadPath = DeadPath
  { deadPath :: !StorePath,
    -- | The size of its NAR as the database records it, or 'Nothing' for a
    -- path no row bears, such as the tree an interrupted build left.
    deadNarSize :: !(Maybe Integer)
  }
  deriving (Eq, Show)

-- | The store paths 'collectGarbage' would delete, given the same extra
-- roots, sorted, with nothing changed: refused where a collection is, and
-- waiting as one does for every other process to close the store, since a
-- path a running build has made is dead until the build roots it.  A path
-- with a node another process holds open is among them, though on Windows a
-- collection skips it.  The collector lock is held for the survey alone
-- ('surveyGarbage'), and the sizes are read after it.
findGarbage :: Store -> Set StorePath -> IO (Either Text [DeadPath])
findGarbage store extraRoots =
  underLock Listing store (\held -> surveyGarbage held (pure extraRoots)) >>= traverse (traverse sized . deadPaths)
  where
    deadPaths = mapMaybe (parseStorePath (stDir store) . T.pack) . surveyDead
    sized path = DeadPath path . fmap (toInteger . piNarSize) <$> queryPathInfo (stDB store) path

-- | Plan a collection of the whole store under the collector lock the
-- caller holds ('inspecting') and give the action what is alive in the
-- store directory, whether a path's lock file is kept, the sweep plan and
-- who references each path.  What is alive is every entry of the store
-- directory that the roots and the extra roots keep, whether or not a row
-- bears it, as upstream's listing of live paths has it, and an entry named
-- like the lock file of a path whose hash part an extra root has, as
-- upstream keeps such an entry, but the lock file of a registered path,
-- which upstream's store does not have ('registeredPathLock').  The lock
-- file of a path is kept, wherever lock files are kept, when the path is
-- live or has the hash part of an extra root.
planned :: StaleRecords -> CollectorLock s -> IO (Set StorePath) -> (Set Text -> (FilePath -> Bool) -> SweepPlan -> Referrers -> IO a) -> IO (Either Text a)
planned stale held extraRoots act = do
  temporary <- extraRoots
  let temporaryHashes = Set.map spHash temporary
  inspecting stale held (pure temporary) $ \valid (LiveSet live) referrers -> do
    entries <- listDirectory (unStoreDir (stDir store))
    let spelled entry = T.pack (unStoreDir (stDir store) </> entry)
        registered name = Set.member (spelled (T.unpack name)) valid
        lockOfTemporaryRoot entry = locksTemporaryRoot temporaryHashes entry && isNothing (registeredPathLock lockPlacement registered (T.pack entry))
        kept = Set.fromList [spelled entry | entry <- entries, Set.member (spelled entry) live || lockOfTemporaryRoot entry]
        holds path = Set.member (T.pack path) live || hasHashPart temporaryHashes (T.pack (takeFileName path))
    act kept holds (sweepPlan lockPlacement (stDir store) valid live entries) referrers
  where
    store = heldStore held

-- | Whether a store directory entry is the lock file of a path with one of
-- the hash parts given, which temporary roots are matched by.
locksTemporaryRoot :: Set Text -> FilePath -> Bool
locksTemporaryRoot hashes entry = maybe False (hasHashPart hashes) (lockedPathOf (T.pack entry))

-- | Whether a store path's basename has one of the hash parts given.
hasHashPart :: Set Text -> Text -> Bool
hasHashPart hashes basename = Set.member (T.take storePathHashLen basename) hashes

-- | One sweep's progress: the entries removed, the latest first, and the
-- bytes they held.
data Tally = Tally ![FilePath] !Integer

-- | Nothing removed yet.
emptyTally :: Tally
emptyTally = Tally [] 0

-- | A tally with one more entry removed, the one given with the bytes it
-- freed.
countEntry :: FilePath -> Integer -> Tally -> Tally
countEntry entry bytes (Tally removed freed) = Tally (entry : removed) (freed + bytes)

-- | The entries removed, in the order removed.
tallyResults :: Tally -> GcResults
tallyResults (Tally removed freed) = GcResults {gcrDeleted = reverse removed, gcrBytesFreed = freed}

-- | How the removal of one entry left a sweep: it goes on, or has freed
-- more than its limit and stops.
data Sweep = Swept !Tally | Stopped !Tally

-- | What removing a tree does when a node of it is one another process
-- holds open and does not let go of ('isHeldOpenError').
data HeldNodes
  = -- | Leave the tree and go on, with a warning, as a collection does, so
    -- a process that holds a node cannot stop it.
    SkipHeldNodes
  | -- | Fail with the held node's error, as a delete of named paths does,
    -- which the caller asked for by name.
    FailOnHeldNodes
  deriving (Eq, Show)

-- | Remove one entry's tree as 'deleteTree' does, count it, and stop the
-- sweep once the bytes freed pass the limit, with upstream's line.  An
-- entry left in place for a node another process holds open ('SkipHeldNodes')
-- is not counted, and the sweep goes on.
removeOne :: HeldNodes -> Store -> Maybe Integer -> Tally -> FilePath -> IO Sweep
removeOne held store limit tally@(Tally removed freed) path =
  deleteTree held store freed path >>= \case
    Nothing -> pure (Swept tally)
    Just total -> do
      let counted = Tally (path : removed) total
      case limit of
        Just bound | total > bound -> Stopped counted <$ logMessage (stLogger store) (stoppingMessage bound)
        _ -> pure (Swept counted)

-- | Remove a store directory entry's tree, given the bytes freed so far,
-- with upstream's line for it, and answer the bytes freed so far with it:
-- the tree's size is read as it is removed ('clearTreeCounting'), so a
-- link a build account planted in it is neither entered nor measured.  A
-- tree that is not there frees nothing, and one that cannot be removed and
-- is moved aside frees nothing either.  A tree one of whose nodes another
-- process holds open and does not let go of ('isHeldOpenError') is
-- removed as far as the walk got and then, as the 'HeldNodes' given says,
-- left where it is with a warning that names the node and the answer
-- 'Nothing' (the entry is removed by a later collection, as a tree with no
-- registration), or failed with the node's error.  The bytes of the nodes
-- removed before the held one are not counted.
deleteTree :: HeldNodes -> Store -> Integer -> FilePath -> IO (Maybe Integer)
deleteTree held store !acc target = do
  logMessage (stLogger store) (deletingPathMessage (T.pack (takeFileName target)))
  catchJust skipped (Just . (acc +) <$> clearTreeCounting (stLogger store) target) $ \failure ->
    Nothing <$ logWarning (stLogger store) ("cannot remove '" <> T.pack target <> "' (" <> T.pack (displayException failure) <> "); what is left of it is removed by a later collection")
  where
    skipped failure = failure <$ guard (held == SkipHeldNodes && isHeldOpenError failure)

-- | Run a removal, and answer a failure of it for a node another process
-- holds open and does not let go of ('isHeldOpenError') as the reason a
-- delete of named paths gives, which says the path is already unregistered.
failingOnHeldNodes :: IO a -> IO (Either Text a)
failingOnHeldNodes = fmap (first reason) . tryJust (\failure -> failure <$ guard (isHeldOpenError failure))
  where
    reason failure = T.pack (displayException failure) <> "; the path is unregistered, and a later collection removes what is left of its tree"

-- | Upstream's summary line of a collection, plural as it prints it
-- whatever the count, with the bytes freed in its units ('renderSize').
gcSummaryLine :: GcResults -> Text
gcSummaryLine results = freedSummaryLine (length (gcrDeleted results)) (gcrBytesFreed results)

-- | 'gcSummaryLine' for a collection known by the number of paths it
-- deleted and the bytes it freed, as a daemon reports one.
freedSummaryLine :: Int -> Integer -> Text
freedSummaryLine count bytes =
  T.pack (show count)
    <> " store paths deleted, "
    <> renderSize bytes
    <> " freed"

-- | The line that sums up the paths a collection would delete: upstream's
-- words for their number, plural whatever the count, and the total of the
-- NAR sizes the database records, with how many paths it leaves out for
-- having none.  It is no promise of the space a collection frees, which
-- depends on the files hard links share and is known only once they are
-- deleted.
wouldDeleteLine :: [DeadPath] -> Text
wouldDeleteLine dead =
  T.pack (show (length dead))
    <> " store paths would be deleted, with a total NAR size of "
    <> renderSize (sum recorded)
    <> leftOut
  where
    recorded = mapMaybe deadNarSize dead
    leftOut = case length dead - length recorded of
      0 -> ""
      unrecorded -> " (no size recorded for " <> T.pack (show unrecorded) <> ")"

-- ---------------------------------------------------------------------------
-- Deleting named paths
-- ---------------------------------------------------------------------------

-- | What deleting one entry removed.
data DeleteOutcome = DeleteOutcome
  { -- | A ValidPaths row (with its outgoing reference edges) was removed.
    doRowRemoved :: !Bool,
    -- | An on-disk tree was removed.
    doTreeRemoved :: !Bool,
    -- | The bytes the tree held, counted as a collection counts a tree's:
    -- none without a tree, for a tree moved aside since a node of it could
    -- not be removed (on Windows), and for one whose removal failed.
    doBytesFreed :: !Integer
  }
  deriving (Eq, Show)

-- | The name of one entry of a store directory, which is how a delete
-- names its target.  Joined to the directory, it names an entry directly
-- inside it, never the directory itself, a path above it or a path
-- elsewhere.  'storeEntryName' is the only way to make one.
newtype StoreEntryName = StoreEntryName Text
  deriving (Eq, Show)

-- | The store entry a name spells, or why it spells none.  Refused: the
-- empty name, which joins to the directory itself; a @\/@ or a @\\@,
-- the separators of either host, refused on both so a name means the
-- same on every host; a dot-leading name, which covers @.@, @..@ and the
-- store's own metadata directory and is never a store path, since a
-- store path's name starts with its hash; a @:@, which on Windows makes
-- @C:x@ a path on drive C and @name:x@ a stream of the file @name@; and
-- a NUL, which no file name holds.  The name is not checked as a store
-- path name: the entries a delete exists to remove are the ones current
-- name rules reject.
storeEntryName :: Text -> Either Text StoreEntryName
storeEntryName name
  | T.null name = Left "empty store path name"
  | T.any Windows.isPathSeparator name =
      Left (name <> ": a path separator is not valid in a store path name")
  | T.isPrefixOf "." name = Left (name <> ": dot-leading names are not store paths")
  | T.any (== ':') name = Left (name <> ": ':' is not valid in a store path name")
  | T.any (== '\NUL') name = Left (name <> ": NUL is not valid in a store path name")
  | otherwise = Right (StoreEntryName name)

-- | The name as text.
storeEntryNameText :: StoreEntryName -> Text
storeEntryNameText (StoreEntryName name) = name

-- | Delete store entries by name as upstream deletes the paths it is
-- named ('deleteNamedClosures'), given the arguments, each the entry it
-- names or why it names none, as 'storeEntryName' answers, under one
-- collector lock and one live set, after upstream's roots line and its
-- line for a delete of named paths, printed once for the call: the names
-- as a set, so a name given
-- twice is deleted once, each in the order of the names together with the
-- named paths that reference it, the referrers first, whatever order they
-- are given in.  Each entry goes as 'deleteStorePathRaw' says.  The first
-- action reports each deletion as it completes, its tree removed, before
-- the next begins, and runs under the collector lock.  A path a root
-- keeps ends the call with upstream's sentence and a hint to find the root
-- ('stillAliveMessage'), and a path that a path not named references with
-- upstream's sentence and the path that stands in the way
-- ('unnamedReferrerMessage'), the entries deleted before it reported and
-- nothing more deleted; so does a reference cycle among the paths a path
-- would be deleted with ('referenceCycleMessage'), and the name of the lock
-- file of a registered path ('lockFileRefusal').  Refused, with nothing
-- deleted or reported, for a store upstream Nix's database may also manage,
-- over a database keyed under another spelling of the directory, and for
-- an argument that names no store entry, or a name that is no store path's
-- with nothing in the store, the first such in the order given, as
-- upstream refuses the first argument that names no store path: at once,
-- before the lock, where no name before it has to be looked for in the
-- store ('argumentRefusal'), and otherwise under the lock
-- ('argumentRefusalIn').  Once every entry is deleted, the links no path
-- uses are removed ('afterDeleting').
--
-- The second action is given what the delete counted, the entries and the
-- bytes they freed, as the delete ends, however it ends, a refusal, an
-- exception or an interrupt included, if it has started, once the
-- collector lock is released ('endingDelete'), as upstream's delete prints
-- its summary of them from a guard.  An entry counts from its @deleting@
-- line on, as upstream counts a path, so one whose tree's removal failed
-- counts with none of its bytes, and is not reported.
deleteStorePaths :: Store -> [Either Text StoreEntryName] -> (StoreEntryName -> DeleteOutcome -> IO ()) -> (GcResults -> IO ()) -> IO (Either Text ())
deleteStorePaths store arguments report ended = maybe deleting (pure . Left) (argumentRefusal arguments)
  where
    deleting = do
      -- What was counted must survive an exception that ends the delete,
      -- so it is kept as each entry is counted rather than returned.
      counted <- newIORef emptyTally
      join <$> withLiveSet store (pure Set.empty) (readIORef counted >>= ended . tallyResults) (argumentRefusalIn store arguments) (deleteAll counted)
    deleteAll counted live referrers = do
      let count name outcome = modifyIORef' counted (countEntry (entryPath name) (doBytesFreed outcome))
          deleteAndReport name = do
            removed <- ExceptT (deleteNamedEntry store (count name) name)
            liftIO (report name removed)
      runExceptT (deleteNamedClosures store stillAliveRefusal live referrers named (\closure -> True <$ traverse_ deleteAndReport closure)) >>= afterDeleting store
    entryPath name = unStoreDir (stDir store) </> T.unpack (storeEntryNameText name)
    named = Map.fromList [(T.pack (entryPath name), name) | name <- rights arguments]
    stillAliveRefusal path = \case
      KeptByRoot -> stillAliveMessage path
      ReferencedByUnnamed referenced referrer -> unnamedReferrerMessage path referenced referrer

-- | The refusal of the first argument of a delete, in the order given,
-- that names no store entry, where the store need not be looked at to make
-- it: no argument before it is a name that is no store path's, which is
-- refused where the store holds nothing of it ('argumentRefusalIn'), as
-- upstream refuses the first argument that names no store path before it
-- deletes anything.  'Nothing' where every argument names an entry, and
-- where the store must be looked at first.
argumentRefusal :: [Either Text StoreEntryName] -> Maybe Text
argumentRefusal = \case
  Left refusal : _ -> Just refusal
  Right name : rest | isStorePathName name -> argumentRefusal rest
  _ -> Nothing

-- | The refusal of the first argument of a delete, in the order given,
-- that names no store entry, or that is a name no store path has and that
-- the store holds nothing of, neither a row nor a tree, as upstream refuses
-- the first argument that names no store path before it deletes anything.
-- A name that is no store path's is deleted only as the entry of the store
-- it names, which upstream does not take at all.  The store is looked at
-- under the collector lock.
argumentRefusalIn :: Store -> [Either Text StoreEntryName] -> IO (Maybe Text)
argumentRefusalIn store arguments
  | all (either (const True) isStorePathName) arguments = pure (argumentRefusal arguments)
  | otherwise = do
      valid <- Set.fromList <$> queryAllValidPaths (stDB store)
      let target name = unStoreDir (stDir store) </> T.unpack (storeEntryNameText name)
          firstRefused = \case
            [] -> pure Nothing
            Left refusal : _ -> pure (Just refusal)
            Right name : rest
              | isStorePathName name || Set.member (T.pack (target name)) valid -> firstRefused rest
              | otherwise -> entryTreeExists (target name) >>= \there -> if there then firstRefused rest else pure (Just (absentRefusal name))
      firstRefused arguments
  where
    absentRefusal name = storeEntryNameText name <> ": not in this store (no registration row, no tree on disk)"

-- | Whether the name of a store entry is a store path's.
isStorePathName :: StoreEntryName -> Bool
isStorePathName = isJust . parseStorePathBaseName . storeEntryNameText

-- | Whether a tree is at the path of a store entry: anything there, a
-- link that leads nowhere included, which 'doesPathExist' reads as
-- nothing since it follows links, while links are leaves here, as in store
-- walks, and leftover link debris must still be removable.
entryTreeExists :: FilePath -> IO Bool
entryTreeExists target = do
  onDisk <- doesPathExist target
  if onDisk
    then pure True
    else pathIsSymbolicLink target `catch` \(_ :: IOException) -> pure False

-- | Delete one store entry by name, as 'deleteStorePaths' deletes the one
-- name, answering what its delete removed: its registration row and its
-- on-disk tree, under the collector lock with the live set as it stands,
-- after upstream's roots line and its line for a delete of named paths,
-- saying upstream's line for the entry, as a collection says it for each
-- path, once its row is gone.  Row first, tree second: an orphan tree left
-- by a failed removal is inert debris, while a still-registered row whose
-- tree is gone would be adopted as valid by existence checks.  A row
-- without a tree and a tree without a row both delete (the repair cases),
-- whatever the entry's name, and so does a store path with neither, as
-- upstream deletes a path that is not there, freeing nothing; a name with
-- neither that is no store path's, which upstream does not take, is
-- refused before the delete starts.  The lock file of a registered path is
-- refused ('registeredPathLock'), since lock files coordinate concurrent
-- store access.  The target's own lock file goes with its row, and so does
-- one the delete made by taking the target's lock; the one a failed or
-- interrupted operation left beside a tree with no row stays, as
-- upstream's delete leaves it.
--
-- Liveness is upstream's rule for a delete of named paths: a path a root
-- keeps ('stillAliveMessage'), or that any other valid path references
-- ('unnamedReferrerMessage'), is refused, as a path is deleted with its
-- referrers only where they are named with it.  So a reference chain
-- deletes leaf-first one call at a time, or whole in one call of
-- 'deleteStorePaths'.  Refused, with nothing deleted, for a store upstream
-- Nix's database may also manage and over a database keyed under another
-- spelling of the directory.  Once the entry is deleted, the links no path
-- uses are removed ('afterDeleting').
deleteStorePathRaw :: Store -> StoreEntryName -> IO (Either Text DeleteOutcome)
deleteStorePathRaw store name = do
  -- The one name is deleted alone or not at all, so what its delete
  -- removed is the one outcome reported.
  removed <- newIORef (DeleteOutcome False False 0)
  deleted <- deleteStorePaths store [Right name] (const (writeIORef removed)) (const (pure ()))
  traverse (const (readIORef removed)) deleted

-- | What a delete of named paths does once it has deleted them all: it
-- removes the links no path uses ('deleteUnusedLinks'), as upstream's
-- delete ends.  A delete that was refused stops where it was, as
-- upstream's refusal ends its collection.
afterDeleting :: Store -> Either Text a -> IO (Either Text a)
afterDeleting store outcome = outcome <$ traverse_ (const (deleteUnusedLinks store)) outcome

-- | Why a delete of named paths leaves a path alive.
data StillAlive
  = -- | A root keeps it: it is a root, or a root references it, directly
    -- or through other paths.
    KeptByRoot
  | -- | A path that is not named references it: the path that one
    -- references, which is the path left alive or a named path that
    -- references it, and the path not named, each under the store
    -- directory every store path is computed under.
    ReferencedByUnnamed !Text !Text

-- | Delete named paths as upstream's collector deletes the paths it is
-- named, given the live set and who references each path: each path
-- named, in path order, together with every path that references it,
-- transitively, the referrers first ('referrersFirst'), where none of
-- them is live and all are named; a path deleted that way with a path
-- before it is passed.  A path that is live, or that a path not named
-- references, ends the delete with the refusal the function given makes of
-- it, given the path under the store directory every store path is
-- computed under, as upstream names it, and what keeps it alive; the
-- paths before it are deleted and none of those it would be deleted with.
-- So does a cycle among the paths a path would be deleted with, which have
-- no order to be deleted in, as upstream refuses one
-- ('referenceCycleMessage'), and the name of the lock file of a registered
-- path ('lockFileRefusal').  The paths named are keyed by their text, as
-- the database spells a path, each with what the action is given for it.
-- The action removes the paths of one closure, in the order given, and
-- answers whether the delete goes on.
deleteNamedClosures :: (MonadIO m) => Store -> (Text -> StillAlive -> Text) -> LiveSet -> Referrers -> Map Text a -> ([a] -> ExceptT Text m Bool) -> ExceptT Text m ()
deleteNamedClosures store refusal live referrers named remove = go Set.empty (Map.keys named)
  where
    go _ [] = pure ()
    go dead (path : rest)
      | Set.member path dead = go dead rest
      | otherwise = do
          let basename = T.pack (takeFileName (T.unpack path))
          guarded <- liftIO (lockFileOfRegistered store basename)
          traverse_ (throwError . lockFileRefusal basename) guarded
          closure <- either (throwError . refusal (logical path)) pure (referrerClosure dead path)
          ordered <- either (\(ReferenceCycle node referrer) -> throwError (referenceCycleMessage (logical node) (logical referrer))) pure (referrersFirst (referencesWithin closure) closure)
          goOn <- remove (mapMaybe (`Map.lookup` named) ordered)
          when goOn (go (Set.union dead closure) rest)
    -- The path with every path that references it, transitively, where
    -- none is live and all are named, or what keeps it alive; paths
    -- already deleted are passed.  Each path to visit is given with the
    -- path it references, by which it was reached.
    referrerClosure dead start = grow Set.empty [(start, start)]
      where
        grow visited = \case
          [] -> Right visited
          (path, referenced) : pending
            | Set.member path visited || Set.member path dead -> grow visited pending
            | isLive live path -> Left KeptByRoot
            | Map.notMember path named -> Left (ReferencedByUnnamed (logical referenced) (logical path))
            | otherwise -> grow (Set.insert path visited) (pending <> [(referrer, path) | referrer <- Map.findWithDefault [] path referrers])
    -- What each path of a closure references among its paths.
    referencesWithin closure =
      Map.fromListWith
        (<>)
        [ (referrer, [path])
        | path <- Set.toList closure,
          referrer <- Map.findWithDefault [] path referrers,
          Set.member referrer closure
        ]
    logical path = defaultStoreDirText <> "/" <> T.pack (takeFileName (T.unpack path))

-- | Delete store paths as upstream's collector deletes the paths it is
-- named ('deleteNamedClosures'), under the collector lock the caller holds,
-- with the extra roots the action gives, run once the lock is held, kept
-- alive as upstream's temporary roots are: each path removed whole, its
-- row and then its tree, with upstream's line, before the next, and a path
-- left alive refused in upstream's words, whatever keeps it alive
-- ('specificStillAliveMessage').  A
-- limit on the bytes freed stops the delete after the path that takes them
-- above it, as it stops a collection, and the paths after it stay.  A path
-- the database does not hold has no referrers, and its tree is deleted.  The
-- lock file of each path whose row the delete removes goes with the row
-- ('unregisterRow').  No per-path lock is taken: the daemon runs this with
-- no other write in flight and the store locked against every other
-- process, so nothing holds the lock file of a path.  The caller names at
-- least one path, since upstream returns at once, before any lock, when it
-- is named none.
-- A delete that is not refused, whether or not it stopped at the limit,
-- ends by removing the links no path uses ('afterDeleting').
deleteSpecificPaths :: CollectorLock s -> IO (Set StorePath) -> Set StorePath -> Maybe Integer -> IO (Either Text GcResults)
deleteSpecificPaths held extraRoots targets limit = join <$> inspecting RemovesStaleRecords held extraRoots deleteNamed
  where
    store = heldStore held
    deleteNamed valid live referrers = do
      logMessage (stLogger store) deletingSpecifiedMessage
      let named = Map.fromList [(path, path) | sp <- Set.toList targets, let path = T.pack (storePathToFilePath (stDir store) sp)]
      (outcome, tally) <- runStateT (runExceptT (deleteNamedClosures store (const . specificStillAliveMessage) live referrers named (removing valid))) emptyTally
      afterDeleting store (tallyResults tally <$ outcome)
    -- What the delete has counted is the state, and the closure that takes
    -- the bytes freed above the limit ends the delete.
    removing :: Set Text -> [Text] -> ExceptT Text (StateT Tally IO) Bool
    removing valid closure = do
      tally <- get
      swept <- ExceptT (liftIO (failingOnHeldNodes (removeClosure store valid limit tally closure)))
      case swept of
        Swept next -> True <$ put next
        Stopped halted -> False <$ put halted

-- | Remove the paths of a closure in the order given, each as the sweep
-- removes an entry, its row, where the valid paths given hold one, and
-- then its tree, and stop after the one that takes the bytes freed above
-- the limit.  A node another process holds open and does not let go of
-- fails the removal with its error ('FailOnHeldNodes'): the paths named
-- are the caller's to have removed.
removeClosure :: Store -> Set Text -> Maybe Integer -> Tally -> [Text] -> IO Sweep
removeClosure store valid limit start rows = go start rows
  where
    registered = Set.intersection valid (Set.fromList rows)
    go tally = \case
      [] -> pure (Swept tally)
      row : rest -> do
        when (Set.member row registered) (unregisterRow store registered row)
        removeOne FailOnHeldNodes store limit tally (T.unpack row) >>= \case
          Swept next -> go next rest
          stopped@(Stopped _) -> pure stopped

-- | The registered path an entry a delete names is the lock file of
-- ('registeredPathLock'), the database asked whether a row bears the entry
-- and whether one bears the path.
lockFileOfRegistered :: Store -> Text -> IO (Maybe Text)
lockFileOfRegistered store name = do
  bearing <- Set.fromList <$> filterM bearsRow (name : maybeToList (lockedPathOf name))
  pure (registeredPathLock lockPlacement (`Set.member` bearing) name)
  where
    bearsRow = maybe (pure False) (isValidPath (stDB store)) . parseStorePathBaseName

-- | The refusal of a name that is the lock file of a registered path
-- ('registeredPathLock'), given the name and the path's: a lock file
-- coordinates concurrent access to the path it guards, and goes with the
-- path's row, so it is no delete's to remove by name.
lockFileRefusal :: Text -> Text -> Text
lockFileRefusal basename guardedPath =
  basename
    <> ": names the lock file of "
    <> guardedPath
    <> ", which is registered; lock files coordinate concurrent store"
    <> " access, and this one is removed with "
    <> guardedPath

-- | The delete of one entry a delete of named paths has found it may
-- delete ('deleteNamedClosures'), under the collector lock.  Inside the
-- collector lock the sequence also holds the target's per-path lock - the
-- same file a substituter of the path locks, as upstream's deletePath does
-- - so a holder that is not a store handle (nothing in this tool, but
-- nothing forbids one) still cannot have its delete-materialize-register
-- torn apart by this delete.  Once the lock is released, however the
-- delete ends, the lock file goes when the delete removed the target's
-- row, as upstream's store has none for a valid path, or made the file by
-- taking the lock, as upstream's delete takes none; otherwise it is the
-- lock file a failed or interrupted operation left beside a tree with no
-- row, which stays, as upstream's does.  The file is removed only after
-- the release, as Windows does not delete a file a process holds open.
-- The paths that reference the target are deleted before it, and a cycle
-- among them is refused before any is deleted, so no row is left to
-- reference it; one that does, which only a process outside the store's
-- locks could have registered, leaves the target, refused with its
-- referrers listed.
--
-- An entry with neither row nor tree is deleted, freeing nothing, as
-- upstream deletes a store path that is not there; the delete refuses a
-- name that is no store path's with nothing in the store before it starts
-- ('argumentRefusalIn').
--
-- The action given counts the entry once, as upstream counts it, from its
-- @deleting@ line on: when its tree is removed, with the bytes freed, when
-- it has neither row nor tree, with none, and when the removal fails, by a
-- held node's failure, another exception or an interrupt, with none, before
-- the failure goes on.  It runs with interrupts masked, as do the line and
-- the count, so an interrupt comes only while the tree is removed, and the
-- entry is counted once whatever it interrupts; the action must not fail,
-- as a count kept in memory does not.  The row's removal and the record of
-- it that the lock file's fate reads are masked together for the same
-- reason.
deleteNamedEntry :: Store -> (DeleteOutcome -> IO ()) -> StoreEntryName -> IO (Either Text DeleteOutcome)
deleteNamedEntry store counted (StoreEntryName basename) = do
  prepareLockDirectory (stDir store)
  made <- (== WalkAbsent) <$> classifyWalkNode lockPath
  -- Whether the row went is read however the delete ends, an exception
  -- included, since the lock file goes with the row.
  unregistered <- newIORef False
  withLockFile (stLogger store) lockPath (const (deleteRowAndTree unregistered))
    `finally` (readIORef unregistered >>= \rowRemoved -> when (made || rowRemoved) (removeLockFileOf (stLogger store) (stDir store) (T.unpack basename)))
  where
    target = unStoreDir (stDir store) </> T.unpack basename
    lockPath = lockFilePathOf (stDir store) (T.unpack basename)
    deleteRowAndTree unregistered = do
      rowResult <- mask_ $ do
        unregistering <- unregisterPathRow (stDB store) (T.pack target)
        unregistering <$ writeIORef unregistered (unregistering == RowUnregistered)
      case rowResult of
        RowReferenced referrers ->
          pure
            ( Left
                ( basename
                    <> " is referenced by:"
                    <> T.concat ["\n  " <> r | r <- referrers]
                )
            )
        _ -> entryTreeExists target >>= removeEntry (rowResult == RowUnregistered)
    removeEntry rowRemoved treeExisted = mask $ \restore -> do
      logMessage (stLogger store) (deletingPathMessage basename)
      let failed = DeleteOutcome {doRowRemoved = rowRemoved, doTreeRemoved = False, doBytesFreed = 0}
      freed <- failingOnHeldNodes (restore (freeing treeExisted)) `onException` counted failed
      case freed of
        Left reason -> Left reason <$ counted failed
        Right bytes -> do
          let removed = DeleteOutcome {doRowRemoved = rowRemoved, doTreeRemoved = treeExisted, doBytesFreed = bytes}
          Right removed <$ counted removed
    freeing treeExisted
      | treeExisted = clearTreeCounting (stLogger store) target
      | otherwise = pure 0
