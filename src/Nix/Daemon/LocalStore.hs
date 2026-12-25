{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The local store as a daemon serves it: each connection's
-- t'DaemonStore' over the daemon's one open t'Store'.
--
-- The daemon holds the store's lease for as long as it runs, so no
-- collection by another process starts while it serves, and it holds the
-- store's daemon lock, which refuses a command that would collect the
-- store ("Nix.Store.Handle"): the user collects through the daemon.  Each
-- connection reads the store's database through a connection of its own,
-- which it closes as it ends, and keeps its own temporary roots, which a
-- listing of roots shows with every other connection's and which go with
-- it.
--
-- The connections share the one handle, so the daemon holds each request
-- of a connection that writes to a gate for as long as it runs, an upload
-- from its beginning to its end, and a collection takes the gate alone
-- ("Nix.Daemon.Gate"): no write is in flight while a collection runs, so
-- none has a staging directory or an output not yet registered for it to
-- sweep as debris.  So does a request that reads a store file, a path's
-- NAR or a derivation's outputs, which holds the file open while it
-- reads: a file open without delete sharing makes the sweep's removal
-- fail on Windows, and a NAR streamed while its tree is deleted can come
-- out partial anywhere.  A request that only queries the database or
-- the roots does not take the gate, and may see a path that a running
-- collection then deletes, as upstream's queries may beside its
-- collector.  A request to build or to make valid makes a temporary root
-- of each derivation and each output it was asked for, before it ends,
-- and so keeps their closures through a collection, as upstream's worker
-- roots the paths it makes.
--
-- Each operation builds and substitutes under the configuration its
-- connection's settings give ("Nix.Builder.Settings"), on the defaults
-- the daemon found for the machine as it started, and its store reports
-- to the client: each message as a line at its level, and each build,
-- check, substitution and copy as an activity, as upstream's derivation
-- and substitution goals and its copy of a path start theirs
-- ('storeActivity'), a copy part of the substitution that makes it, and
-- each line a builder writes a result of its build.
--
-- Where the daemon lets only a client it trusts have its builders run, a
-- client it does not trust is refused a build or a check only where one
-- would run: the configuration an operation builds under says so
-- ('builderAdmission'), and "Nix.Builder" refuses at the point it would
-- build, once the outputs are found neither valid nor substitutable.
--
-- A connection opens each cache its operations substitute from once,
-- however many operations ask, as upstream's forking daemon opens its
-- substituters once in the process that serves each connection
-- ('Nix.Substituter.OpeningScope'), so a cache that cannot be reached is
-- warned of, and spends its attempts, once.
--
-- A client adds paths as upstream's daemon adds them for its clients: a
-- dump made into the path its content address makes, and a NAR with what
-- its path claims of itself, held to the signatures of the keys the
-- connection trusts where the client's trust and @require-sigs@ say so
-- ("Nix.Store.Import").  The lines of context a refusal carries go to
-- the client as its error's traces ("Nix.Store.Refusal").  An upload is
-- written to a staging directory as it arrives and moved to its path
-- once it has been checked; what one holds between two of its chunks is
-- released when it ends, or when the connection does.  Each path added is
-- a temporary root of the connection, as upstream's store roots the paths
-- it adds, and so is each path a query substituted and found valid.
--
-- A client collects garbage as upstream's daemon lets it, whatever its
-- trust, but for ignoring liveness, which is refused.  It lists the live
-- or the dead paths, or deletes the dead ones or the paths it names,
-- stopping once it has freed more than it allows.  Every connection's
-- temporary roots are kept, as they stand once the collection holds the
-- collector lock, and what the collection says reaches the client that
-- asked.  The collection waits for the writes in flight to end, saying so
-- to the client that asked, and then tries to trade the daemon's lease for
-- the exclusive lock ("Nix.Store.GC") without waiting: when another
-- process has the store open it lets the gate go, says so, and asks again
-- after the poll interval, so neither the daemon's other clients nor a
-- process waiting on one of them wait behind another process.  A client
-- that has gone ends that wait: where nothing stops the connection's
-- thread from outside, the collection asks the connection's transport
-- whether the client is still there between its attempts.  A lease the
-- daemon cannot take again afterwards stops the daemon, by a t'LeaseLost'
-- thrown to the thread that serves.
--
-- A client optimises the store as upstream's daemon lets it, whatever its
-- trust: every valid path's files are linked to the identical files the
-- store holds ("Nix.Store.Optimise"), as a write the gate holds, and what
-- that freed is said to the client.  A path a connection adds, builds or
-- substitutes is optimised as it is added where the connection's settings
-- say @auto-optimise-store@, which a client the daemon trusts may set.
--
-- What the store does not do through a daemon yet is refused, with the
-- client told so: adding signatures, collecting garbage within given
-- paths and repairing, and verifying the store, which nova-nix does not
-- do at all.
--
-- What the daemon tells a client names a path under @\/nix\/store@, the
-- directory every store path is computed under, as the wire does,
-- wherever the store keeps its files.
module Nix.Daemon.LocalStore
  ( ServedStore,
    newServedStore,
    PollInterval (..),
    pollingEvery,
    serveLocal,
    builderAdmission,
    clientTrust,
    gatedStore,
    UploadHold,
    newUploadHold,
    Collection (..),
    collectionOf,
  )
where

import Control.Concurrent (ThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar, withMVar)
import Control.Exception (Handler (..), IOException, bracket, catch, catches, displayException, finally, mask_, onException, toException, uninterruptibleMask_)
import Control.Monad (filterM, join, when, (>=>))
import Data.Bifunctor (bimap, first)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (foldlM, traverse_)
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Database.SQLite.Simple (SQLError)
import Nix.Builder (BuildConfig (..), BuildStop, BuilderAdmission (..), BuilderRefusal (..), buildRequests, buildRequestsEach, checkRequests, planMissingPaths, readDrvFromStore, stopReported, substitutablePaths, substituteFromCaches)
import qualified Nix.Builder as Builder
import Nix.Builder.BuildUser (BuildUsers (NoBuildUsers), changeNotifyPrivilege, pollIntervalMicros)
import Nix.Builder.Sandbox (ClientTrust (..))
import Nix.Builder.Settings (MachineDefaults, settingsBuildConfig)
import Nix.Config (NixConfig (..))
import Nix.Daemon.Connection (ConnectionEnd (..), ServerConfig (..), Transport (..), serveConnection)
import Nix.Daemon.Gate (Gate, acquireShared, newGate, withExclusive, withShared)
import Nix.Daemon.Ops (BuilderAccount (..), CheckSigs (..), ConnectionSettings (..), DaemonStore (..), DumpUpload (..), GCRequest (..), Intake (..), LogEvent (..), Repair (..), RootCensoring (..), Substitute (..), Work (..), daemonError, daemonErrorBytes, logVerbosity, storeActivity)
import Nix.Daemon.Protocol
  ( DaemonError,
    OutputName (..),
    Trust (..),
    UnkeyedValidPathInfo (..),
    ValidPathInfo (..),
    grammarText,
    narHashDigest,
    narHashFromDigest,
  )
import qualified Nix.Daemon.Protocol as Proto
import Nix.Derivation (Derivation, DerivationOutput (..), drvOutputs, readStoredDerivation)
import Nix.HostPath (hostPathBytes)
import Nix.Http (exceptionMessage)
import Nix.Key (RefusedKey (..), keyRefusalReason, refusedKeyTrace, trustedKeys)
import Nix.Logger (BuildLogDisplay (..), Level (..), Logger (..), Started (..), logMessage, logWarning)
import Nix.Realise (ClosureOutcome (..), EnsureFailure (..), MissingPaths (..), OutputSelection (..), PathEnsured (..), RequestOutcome (..), Wanted (..), ensureFailureMessage, realiseFailureMessage)
import qualified Nix.Realise as Realise
import Nix.Store (CollectorLock, LeaseLost (..), SignatureRequirement (..), Store (..), isValid, tryCollectorLock)
import Nix.Store.CaseSensitive (volumeCaseHack)
import Nix.Store.DB (PathInfo (..), PathRegistration (..), Ultimate (..), closeStoreDB, openStoreDB, queryAllValidPaths, queryPathInfo, queryReferences, queryReferrers, queryValidDerivers, statedRegistrationTime)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.GC (GcResults (..), GcRoot (..), Survey (..), UnusedLinks (..), addIndirectRoot, collectGarbageUpTo, deleteSpecificPaths, findRoots, rootsOnly, surveyGarbage)
import Nix.Store.Import (NarImportStart (..), NarImportStep (..), abandonDumpAdd, abandonNarImport, admitNar, beginDumpAdd, beginNarImport, endDumpAdd, endNarImport, endedDumpPath, feedDumpAdd, feedNarImport, placeDump)
import Nix.Store.Optimise (optimiseStore)
import Nix.Store.Path (StorePath (spName), defaultStoreDir, defaultStoreDirText, parseStorePath, storePathToFilePath, storePathToText)
import Nix.Store.Refusal (StoreRefusal (..), refusedWhile, untracedRefusal)
import Nix.Substituter (CacheOpenings, OpeningScope (..), newCacheOpenings)
import NovaCache.Hash (NixHash (..), formatNixHash, parseNixHash)
import qualified NovaCache.NAR as NAR
import System.FilePath (takeFileName)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- The store
-- ---------------------------------------------------------------------------

-- | The store a daemon serves, the thread that serves it, the machine's
-- defaults its builds fall back on, the gate its writes and its
-- collections hold, how long a collection waits for the other processes
-- that have the store open before it asks again, every connection's
-- temporary roots, by the connection's number, and the number the next
-- activity of any connection takes.
data ServedStore = ServedStore
  { ssStore :: !Store,
    ssServing :: !ThreadId,
    ssDefaults :: !MachineDefaults,
    ssGate :: !Gate,
    ssPoll :: !PollInterval,
    ssTempRoots :: !(MVar (Map Int (Set StorePath))),
    ssNextConnection :: !(MVar Int),
    ssNextActivity :: !(IORef Word64)
  }

-- | Serve an open store, which the caller keeps open for as long as it
-- serves, its builds on the machine defaults given, from the thread given,
-- which is told, as an error thrown to it, if the store's lease is lost
-- and the daemon cannot go on.  The store is one a daemon opened
-- ('Nix.Store.Handle.openDaemonStore').
newServedStore :: ThreadId -> MachineDefaults -> Store -> IO ServedStore
newServedStore serving defaults store = do
  gate <- newGate
  ServedStore store serving defaults gate (PollInterval pollIntervalMicros) <$> newMVar Map.empty <*> newMVar 0 <*> newIORef firstActivity

-- | How long a collection waits for the other processes that have the
-- store open before it asks again, in microseconds.
newtype PollInterval = PollInterval
  { -- | The wait, in microseconds.
    pollMicros :: Int
  }
  deriving (Eq, Show)

-- | The served store with the time a collection waits for the other
-- processes that have the store open before it asks again, which is
-- 'pollIntervalMicros' by default.
pollingEvery :: PollInterval -> ServedStore -> ServedStore
pollingEvery interval served = served {ssPoll = interval}

-- | The number of the daemon's first activity: 0 is an activity's parent
-- when it has none.
firstActivity :: Word64
firstActivity = 1

-- | Serve one connection over the store, its temporary roots dropped and
-- its database connection closed as it ends.  A collection that leaves
-- the daemon without its lease ends the connection and stops the daemon,
-- which is told so, as an error thrown to the thread that serves.
serveLocal :: ServedStore -> ServerConfig -> Trust -> Transport IO -> IO ConnectionEnd
serveLocal served config trust transport =
  bracket (openStoreDB (stDir (ssStore served))) closeStoreDB $ \db ->
    bracket register release $ \(number, hold) -> do
      openings <- newCacheOpenings
      -- The threads of one operation report at once, and a message goes to
      -- the client whole.
      sending <- newMVar ()
      let whole = transport {transportSend = withMVar sending . const . transportSend transport}
          store = connectionStore served (scConfig config) (ssStore served) {stDB = db} number hold openings (transportConnected transport)
      serveConnection config trust (gatedStore (ssGate served) hold store) whole
        `catch` \lost -> do
          throwTo (ssServing served) (lost :: LeaseLost)
          pure (ClosedOnError (daemonError (T.pack (displayException lost))))
  where
    register = do
      number <- modifyMVar (ssNextConnection served) (\next -> pure (next + 1, next))
      hold <- newUploadHold
      (number, hold) <$ modifyMVar_ (ssTempRoots served) (pure . Map.insert number Set.empty)
    -- The release cannot be cut short: a hangup the watcher sees as the
    -- connection ends would otherwise leave the connection's roots held,
    -- or an upload's staging behind.
    release (number, hold) = uninterruptibleMask_ (releaseUpload hold `finally` modifyMVar_ (ssTempRoots served) (pure . Map.delete number))

-- ---------------------------------------------------------------------------
-- Uploads
-- ---------------------------------------------------------------------------

-- | What the upload a connection is taking in holds between two of its
-- chunks, as the action that releases it.  The store gives an upload up
-- itself when it fails or ends; the connection, which can be stopped
-- between two chunks, as a client that hangs up stops it, releases what
-- is held as it ends.  Releasing twice is harmless, since giving up an
-- upload never touches a store path ("Nix.Store.Import").
newtype UploadHold = UploadHold (IORef (IO ()))

-- | The hold of a connection that has no upload begun.
newUploadHold :: IO UploadHold
newUploadHold = UploadHold <$> newIORef (pure ())

-- | Hold what an upload begun holds, given what releases it, releasing
-- what an earlier upload still held.  It is called with asynchronous
-- exceptions masked around the upload's beginning, so nothing begun goes
-- unheld.
holdUpload :: UploadHold -> IO () -> IO ()
holdUpload (UploadHold cell) release = uninterruptibleMask_ (join (atomicModifyIORef' cell (release,)))

-- | Hold one more thing for the upload begun, to be released with what it
-- holds already.  Releasing holds what is held first and then this, even
-- when releasing what is held fails.
alsoHold :: UploadHold -> IO () -> IO ()
alsoHold (UploadHold cell) release = atomicModifyIORef' cell (\held -> (held `finally` release, ()))

-- | Release what the connection's upload holds, if anything, and hold
-- nothing after.  The release is taken and run with asynchronous
-- exceptions held off, so none comes between the two or cuts the release
-- short, leaving what it removes behind.
releaseUpload :: UploadHold -> IO ()
releaseUpload (UploadHold cell) = uninterruptibleMask_ (join (atomicModifyIORef' cell (pure (),)))

-- ---------------------------------------------------------------------------
-- The gate
-- ---------------------------------------------------------------------------

-- | The store with each request of a connection that writes, or that holds
-- a store file open while it reads, holding the daemon's gate for as long
-- as it runs, which keeps a collection from running while it does.  A
-- request that only queries the database, the roots or the caches runs
-- without the gate, beside a collection, as upstream's queries run beside
-- its collector, and may see a path a running collection then deletes.  An
-- upload holds the gate from its beginning to its end, and a collection
-- holds it alone, taking it where it collects, so it is left as it is.
-- Built field by field, each classified, so a request the store gains is
-- not left out of the gate.
gatedStore :: Gate -> UploadHold -> DaemonStore IO -> DaemonStore IO
gatedStore gate hold inner =
  DaemonStore
    { -- Reads of the database.
      dsIsValidPath = \w path -> readOnly (dsIsValidPath inner w path),
      -- A query that substitutes writes the paths it makes valid and roots
      -- them; one that does not only reads.
      dsQueryValidPaths = \w substitute paths -> case substitute of
        NoSubstitute -> readOnly (dsQueryValidPaths inner w substitute paths)
        Substitute -> writing (dsQueryValidPaths inner w substitute paths),
      -- A query of the caches, which nothing of the store is written for.
      dsQuerySubstitutablePaths = \w paths -> readOnly (dsQuerySubstitutablePaths inner w paths),
      dsQueryReferrers = \w path -> readOnly (dsQueryReferrers inner w path),
      dsQueryValidDerivers = \w path -> readOnly (dsQueryValidDerivers inner w path),
      -- Reads a derivation's file, which it holds open.
      dsQueryDerivationOutputMap = \w path -> readingFile (dsQueryDerivationOutputMap inner w path),
      dsQueryAllValidPaths = readOnly . dsQueryAllValidPaths inner,
      dsQueryPathInfo = \w path -> readOnly (dsQueryPathInfo inner w path),
      -- Plans what a build would take, reading each derivation's file and
      -- asking caches.
      dsQueryMissing = \w targets -> readingFile (dsQueryMissing inner w targets),
      -- Writes: an upload writes a staging directory and then its path.
      dsAddToStore = \w upload -> uploading gate hold (dsAddToStore inner w upload),
      dsAddToStoreNar = \w info repair checkSigs -> uploading gate hold (dsAddToStoreNar inner w info repair checkSigs),
      -- Writes: builds and substitutions make paths and roots.
      dsBuildPaths = \w targets mode -> writing (dsBuildPaths inner w targets mode),
      dsBuildPathsWithResults = \w targets mode -> writing (dsBuildPathsWithResults inner w targets mode),
      dsEnsurePath = \w path -> writing (dsEnsurePath inner w path),
      -- Writes: the temporary roots, and the roots directory.
      dsAddTempRoot = \w path -> writing (dsAddTempRoot inner w path),
      dsAddIndirectRoot = \w link -> writing (dsAddIndirectRoot inner w link),
      -- Reads the roots directory and the temporary roots.  It also
      -- removes the stale indirect-root records it finds, as the
      -- collector's own walk of the roots does, which removing a record
      -- that is gone already does not disturb, so it runs beside a
      -- collection.
      dsFindRoots = \w censoring -> readOnly (dsFindRoots inner w censoring),
      -- Takes the gate alone, where it collects.
      dsCollectGarbage = dsCollectGarbage inner,
      -- Writes: an optimisation replaces files of valid paths by links.
      dsOptimiseStore = writing . dsOptimiseStore inner,
      -- Refused today; each of these writes to the store once it is served,
      -- so each is held to the gate as a write.
      dsVerifyStore = \w contents repair -> writing (dsVerifyStore inner w contents repair),
      dsAddSignatures = \w path signatures -> writing (dsAddSignatures inner w path signatures),
      -- Reads a path's tree, which it holds open until the NAR has gone.
      dsNarFromPath = \path sink -> readingFile (dsNarFromPath inner path sink)
    }
  where
    -- What a request that writes holds: the gate, shared with every other
    -- request in flight and excluded by a collection.
    writing = withShared gate
    -- What a request that reads a store file holds, for the reason a
    -- collection waits for one: a file held open without delete sharing
    -- makes the sweep's removal fail on Windows, and a tree deleted while
    -- it is read can leave a NAR partial on any system.
    readingFile = withShared gate
    readOnly = id

-- | An upload as it holds the gate: from its beginning, which waits while
-- a collection runs, until it has ended in the store, whether in a chunk
-- that settles it, in its end, or in its abandonment, or until the
-- connection ends, which releases what the upload holds ('releaseUpload').
-- The gate is released once, however many of these happen.
uploading :: Gate -> UploadHold -> IO (Intake IO a) -> IO (Intake IO a)
uploading gate hold begin = mask_ $ do
  release <- acquireShared gate
  begun <- begin `onException` release
  case begun of
    Taken _ -> begun <$ release
    Taking {} -> alsoHold hold release *> holding release begun
  where
    -- The upload as it releases the gate once the store has done with it:
    -- in a chunk that settles it, in its end, or in its abandonment.
    holding release = \case
      Taken outcome -> Taken outcome <$ release
      Taking feed finish abandon ->
        pure
          ( Taking
              (feed >=> holding release)
              (finish `finally` release)
              (abandon `finally` release)
          )

-- ---------------------------------------------------------------------------
-- One connection's view
-- ---------------------------------------------------------------------------

-- | The store as one connection sees it, under the daemon's settings
-- given, reading through its own handle on the database, and sharing the
-- openings of the caches its operations ask among them.
connectionStore :: ServedStore -> NixConfig -> Store -> Int -> UploadHold -> CacheOpenings -> IO Bool -> DaemonStore IO
connectionStore served daemonConfig store number hold openings connected =
  DaemonStore
    { dsIsValidPath = \_ path -> reading (isValid store path),
      dsQueryValidPaths = queryValid addTempRoots . working,
      dsQuerySubstitutablePaths = \w paths -> let Working config opStore = working w in (>>= first daemonError) <$> reading (substitutablePaths config opStore (Set.toAscList paths)),
      dsQueryReferrers = \_ path -> (>>= storePaths) <$> reading (queryReferrers (stDB store) path),
      dsQueryValidDerivers = \_ path -> (>>= storePaths) <$> reading (queryValidDerivers (stDB store) path),
      dsQueryDerivationOutputMap = \_ path -> outputMap path,
      dsQueryAllValidPaths = \_ -> (>>= storePaths) <$> reading (queryAllValidPaths (stDB store)),
      dsQueryPathInfo = \_ path -> pathInfo path,
      dsQueryMissing = \w targets -> let Working config opStore = working w in (>>= bimap daemonError protocolMissing) <$> reading (planMissingPaths config opStore (map wantedFor targets)),
      dsAddToStore = addDump . reporting,
      dsAddToStoreNar = \w -> addNar (storeSettings daemonConfig (workSettings w)) (reporting w),
      dsBuildPaths = buildPaths addTempRoots . working,
      dsBuildPathsWithResults = buildPathsWithResults addTempRoots . working,
      dsEnsurePath = \w path -> addTempRoot path >>= either (pure . Left) (const (ensurePath (working w) path)),
      dsAddTempRoot = \_ path -> addTempRoot path,
      dsAddIndirectRoot = \_ link -> reading (addIndirectRoot store link),
      dsFindRoots = \_ censoring -> roots censoring,
      dsCollectGarbage = collecting . reporting,
      dsOptimiseStore = \w -> (>>= bimap daemonError (const ())) <$> reading (optimiseStore (reporting w)),
      dsVerifyStore = \_ _ _ -> pure (Left (daemonError "verifying the store is not available in nova-nix")),
      dsAddSignatures = \_ _ _ -> pure (Left (daemonError "the nova-nix daemon does not add signatures yet")),
      dsNarFromPath = narFromPath
    }
  where
    addTempRoot path = addTempRoots [path]
    addTempRoots paths = reading (modifyMVar_ (ssTempRoots served) (pure . Map.adjust (Set.union (Set.fromList paths)) number))
    working = operationStore served daemonConfig store openings
    pathInfo path =
      reading ((,) <$> queryPathInfo (stDB store) path <*> queryReferences (stDB store) path) >>= \case
        Left err -> pure (Left err)
        Right (Nothing, _) -> pure (Right Nothing)
        Right (Just info, references) -> pure (Just <$> protocolInfo store info references)
    outputMap drvPath =
      reading (isValid store drvPath) >>= \case
        Left err -> pure (Left err)
        Right False -> pure (Left (notValid drvPath))
        Right True ->
          reading (BS.readFile (storePathToFilePath (stDir store) drvPath)) >>= \case
            Left err -> pure (Left err)
            Right aterm -> pure $ case readStoredDerivation (ncExperimentalFeatures daemonConfig) drvPath aterm of
              Left refusal -> Left (daemonError refusal)
              Right drv -> Right (Map.fromList [(OutputName (doName output), Just (doPath output)) | output <- drvOutputs drv])
    -- A collection over the store as it reports to the client that asked,
    -- keeping what every connection holds as a temporary root, as they
    -- stand once it holds the collector lock.  A collection that does
    -- anything runs alone ('alone').
    collecting opStore request = case collectionOf request of
      NothingToCollect -> pure (Right (Proto.GCResult Set.empty 0))
      CollectionRefused reason -> pure (Left (daemonError reason))
      FindRootsOnly links -> alone served connected opStore (\held -> collected (rootsOnly held links) >>= either (pure . Left) (\() -> reported [] 0))
      ListLive -> alone served connected opStore (listed (map T.unpack . surveyLive))
      ListDead -> alone served connected opStore (listed surveyDead)
      SweepDead limit -> alone served connected opStore (\held -> swept (collectGarbageUpTo held tempRoots (Just (toInteger limit))))
      DeleteNamed paths limit -> alone served connected opStore (\held -> swept (deleteSpecificPaths held tempRoots paths (Just (toInteger limit))))
    tempRoots = Set.unions . Map.elems <$> readMVar (ssTempRoots served)
    listed pick held = collected (surveyGarbage held tempRoots) >>= either (pure . Left) (\found -> reported (pick found) 0)
    swept call =
      collected call >>= either (pure . Left) (\results -> maybe (pure (Left bytesFreedOverflow)) (reported (gcrDeleted results)) (toIntegralSized (gcrBytesFreed results)))
    collected call = (>>= first daemonError) <$> reading call
    reported entries freed = fmap (`Proto.GCResult` freed) . join <$> reading (wirePaths entries)
    roots censoring =
      reading (findRoots store >>= traverse rootLink) >>= \case
        Left err -> pure (Left err)
        Right links -> do
          held <- readMVar (ssTempRoots served)
          let temporary = [Right (path, tempRootName censoring holder) | (holder, paths) <- Map.toList held, path <- Set.toList paths]
          pure ((\pairs -> Map.fromListWith Set.union [(path, Set.singleton link) | (path, link) <- pairs]) <$> sequence (links ++ temporary))
    rootLink root = do
      spelled <- hostPathBytes <$> OP.encodeFS (grLink root)
      pure ((,) <$> storePath (grPath root) <*> maybe (Left (daemonError ("cannot spell the root '" <> T.pack (grLink root) <> "' as bytes"))) Right spelled)
    narFromPath path sink =
      reading (isValid store path) >>= \case
        Left err -> pure (Left err)
        Right False -> pure (Left (notValid path))
        Right True -> reading (ExecBit.withNarSource (volumeCaseHack (stCaseSensitivity store)) (storePathToFilePath (stDir store) path) (pump sink))
    pump sink pull =
      pull >>= \chunk ->
        if BS.null chunk then pure () else sink chunk >> pump sink pull
    storePaths = fmap Set.fromList . traverse storePath
    storePath spelled = maybe (Left (daemonError ("the store's database names '" <> spelled <> "', which is not a path in it"))) Right (parseStorePath (stDir store) spelled)
    -- Upstream's refusal of a path that is not valid.
    notValid path = daemonError ("path '" <> storePathToText defaultStoreDir path <> "' is not valid")
    -- The store as an add uses it, telling the client what it says.
    reporting w = let Working _ opStore = working w in opStore
    -- A NAR with what its path claims of itself, as upstream's store adds
    -- one: admitted by its signatures or its content address, its path a
    -- temporary root, a path already valid not read, and another
    -- imported from its NAR as it arrives.
    addNar config opStore (ValidPathInfo path info) repair checkSigs = case repair of
      Repair -> pure (Taken (Left repairingRefusal))
      NoRepair ->
        signatureRequirement config checkSigs >>= \required -> case (,) <$> required <*> registrationClaim store path info of
          Left err -> pure (Taken (Left err))
          Right (requirement, claim) ->
            refusedOr (admitNar opStore requirement claim) $ \admitted ->
              addTempRoot path >>= \case
                Left err -> pure (Taken (Left err))
                Right () ->
                  beginHeld (beginNarImport admitted) heldImport >>= \case
                    Left err -> pure (Taken (Left err))
                    Right NarAlreadyValid -> pure (Taken (Right ()))
                    Right (NarImportBegun begun) -> pure (importing begun)
    heldImport = \case
      NarImportBegun begun -> holdUpload hold (abandonNarImport begun)
      NarAlreadyValid -> pure ()
    importing begun = Taking (feedImport begun) (ending (refusedValue (endNarImport begun) (pure . Right))) (abandoning (abandonNarImport begun))
    feedImport begun chunk =
      reading (feedNarImport begun chunk) >>= \case
        Left err -> settled (Left err)
        Right (Left refusal) -> settled (Left (refusalError refusal))
        Right (Right (NarImportGoesOn next)) -> pure (importing next)
        Right (Right NarImported) -> settled (Right ())
    -- A dump made into the path its content address makes, as upstream's
    -- store adds one: written as it arrives, then, once it ends, its path
    -- a temporary root and the path made valid from it unless it is
    -- already, and the path's info answered.
    addDump opStore upload = case duRepair upload of
      Repair -> pure (Taken (Left repairingRefusal))
      NoRepair ->
        beginHeld (beginDumpAdd opStore (grammarText (duName upload)) (duMethod upload) (duAlgo upload) (duReferences upload)) (traverse_ (holdUpload hold . abandonDumpAdd)) >>= \case
          Left err -> pure (Taken (Left err))
          Right (Left refusal) -> pure (Taken (Left (refusalError refusal)))
          Right (Right add) -> pure (dumping add)
    dumping add = Taking (feedDump add) (ending (endDump add)) (abandoning (abandonDumpAdd add))
    feedDump add chunk =
      reading (feedDumpAdd add chunk) >>= \case
        Left err -> settled (Left err)
        Right (Left refusal) -> settled (Left (refusalError refusal))
        Right (Right next) -> pure (dumping next)
    endDump add =
      refusedValue (endDumpAdd add) $ \ended ->
        let path = endedDumpPath ended
         in addTempRoot path >>= \case
              Left err -> pure (Left err)
              Right () -> refusedValue (placeDump ended) $ \() -> fmap (ValidPathInfo path) <$> (pathInfo path <&> (>>= maybe (Left (notValid path)) Right))
    -- A store call's refusal as the client is sent it, or what follows
    -- from its value; a failure to read the disk or the database is sent
    -- as the error it is.
    refusedOr call continue =
      reading call >>= \case
        Left err -> pure (Taken (Left err))
        Right (Left refusal) -> pure (Taken (Left (refusalError refusal)))
        Right (Right value) -> continue value
    refusedValue call continue =
      reading call >>= \case
        Left err -> pure (Left err)
        Right (Left refusal) -> pure (Left (refusalError refusal))
        Right (Right value) -> continue value
    -- Begin an upload with what it then holds held, no exception coming
    -- between the two.
    beginHeld begin holding = mask_ (reading begin >>= \begun -> begun <$ traverse_ holding begun)
    -- An upload that has ended, its store having given up what it held.
    settled outcome = Taken outcome <$ releaseUpload hold
    ending end = end <* releaseUpload hold
    abandoning abandon = abandon >> releaseUpload hold

-- ---------------------------------------------------------------------------
-- An operation's store
-- ---------------------------------------------------------------------------

-- | What an operation builds and substitutes under, and the store it does
-- so in.
data Working = Working !BuildConfig !Store

-- | The store as an operation uses it: reporting to the client, and
-- building under the configuration the connection's settings give
-- ('storeSettings'), which has no cache when the client said not to
-- substitute, as upstream's worker has none then, and finds the openings
-- the connection's other operations made.  A build for a client the daemon
-- does not let have its builders run is refused where one would run
-- ('builderAdmission').
operationStore :: ServedStore -> NixConfig -> Store -> CacheOpenings -> Work IO -> Working
operationStore served daemonConfig store openings w = Working config store {stLogger = tunnelLogger served (workReport w), stAutoOptimise = bcAutoOptimise config}
  where
    settingsConfig = settingsBuildConfig (ssDefaults served) (OpeningsShared openings) (storeSettings daemonConfig (workSettings w)) (stDir store)
    config = settingsConfig {bcBuilderAdmission = builderAdmission (workBuilderAccount w) (workTrust w) (bcBuildUsers settingsConfig), bcClientTrust = clientTrust (workTrust w)}

-- | Whether a build for a client may run its builders, given whom the
-- connection's settings have builds run as: it may unless the daemon lets
-- only a client it trusts have them run and does not trust this client, or
-- the daemon is a service that must not run a program as its own account
-- and would, because it cannot start a build as a build account or the
-- connection names no build users ('NoProgramsRun', 'RunsInSlots'), which
-- has no program run for a client it trusts either.  A service that builds
-- as build slots runs a program for a client it does not trust too, as a
-- slot, as upstream's daemon runs every client's builds as build users.
-- Builtins run in the daemon's own process as its account, where upstream
-- runs one in a sandboxed child as a build user, so an untrusted client is
-- refused a builtin that decodes data it supplies
-- ('Nix.Builder.builderActionOf'), and, where the daemon builds as its own
-- account, a program as well.
-- The refusal is made where a builder would run, once the outputs are found
-- neither valid nor substitutable, not by what a request names, which would
-- refuse an output that is already there or that a cache holds, and not by a
-- plan made first, which a substitute that fails and falls back to a build
-- would outrun.
builderAdmission :: BuilderAccount -> Trust -> BuildUsers -> BuilderAdmission
builderAdmission account trust users = case (account, trust) of
  (OnlyTrustedRunBuilders, NotTrusted) -> BuildersRefused untrustedBuilderRefusal
  (OnlyTrustedRunBuilders, Trusted) -> BuildersAdmitted
  (RunsInSlots, NotTrusted)
    | users == NoBuildUsers -> BuildersRefused untrustedBuilderRefusal
    | otherwise -> DecodingRefused untrustedDecodingRefusal
  (RunsInSlots, Trusted)
    | users == NoBuildUsers -> ProgramsRefused withoutBuildAccountsRefusal
    | otherwise -> BuildersAdmitted
  (NoProgramsRun _, NotTrusted) -> BuildersRefused untrustedBuilderRefusal
  (NoProgramsRun held, Trusted) -> ProgramsRefused (withoutSlotPrivilegesRefusal held)
  (AdmittedRunBuilders, _) -> BuildersAdmitted

-- | Whom a build is for, as the sandbox reads it: a client the daemon does
-- not trust has @sandbox = relaxed@ read as @true@ where its builds run as
-- Windows build slots ('Nix.Builder.Sandbox.slotSandboxUse').
clientTrust :: Trust -> ClientTrust
clientTrust trust = case trust of
  Trusted -> TrustedClient
  NotTrusted -> UntrustedClient

-- | What a client the daemon does not trust is told where only a client it
-- trusts may have its builders run.  Upstream's daemon has no such rule, so
-- the words are nova-nix's, laid out as upstream lays out its refusal of a
-- build because local builds are disabled.
untrustedBuilderRefusal :: BuilderRefusal
untrustedBuilderRefusal =
  BuilderRefusal
    { brReason = "this daemon runs a builder only for a user in 'trusted-users'",
      brHint = "ask the daemon's administrator to add you to 'trusted-users'"
    }

-- | What a client the daemon does not trust is told of a builtin that would
-- decode data it supplies in the service's own process, where the daemon
-- builds its programs as build slots ('RunsInSlots').  The words are
-- nova-nix's, laid out as 'untrustedBuilderRefusal' is.
untrustedDecodingRefusal :: BuilderRefusal
untrustedDecodingRefusal =
  BuilderRefusal
    { brReason = "this daemon runs a builtin that unpacks what a client supplies only for a user in 'trusted-users', since a builtin runs in the daemon's own process",
      brHint = "ask the daemon's administrator to add you to 'trusted-users', or fetch the archive with a builder that is a program"
    }

-- | What a client the daemon trusts is told where the daemon is a service
-- that cannot build as a build account and must not run a program as its
-- own ('NoProgramsRun'): it lacks a privilege that starts one, and the
-- reason names the privileges its token holds besides
-- 'changeNotifyPrivilege', which are the ones given.  The words are
-- nova-nix's, laid out as 'untrustedBuilderRefusal' is.
withoutSlotPrivilegesRefusal :: [Text] -> BuilderRefusal
withoutSlotPrivilegesRefusal held =
  BuilderRefusal
    { brReason = "this daemon is a service that lacks a privilege that starts a build as a build account" <> besides <> ", so it does not run a builder as its own account",
      brHint = "ask the daemon's administrator to run 'nova-nix daemon install' and start the service again"
    }
  where
    besides
      | null held = ""
      | otherwise = " and whose token holds " <> T.intercalate ", " held <> " besides " <> changeNotifyPrivilege

-- | What a client the daemon trusts is told where the daemon is a service
-- that builds only as build accounts and the connection's settings name
-- none ('RunsInSlots'), which they do where the daemon's own
-- configuration sets @build-users-group@ to nothing: a client's setting of
-- it is never applied on Windows.  The words are nova-nix's, laid out as
-- 'untrustedBuilderRefusal' is.
withoutBuildAccountsRefusal :: BuilderRefusal
withoutBuildAccountsRefusal =
  BuilderRefusal
    { brReason = "this daemon is a service that builds only as build accounts, and 'build-users-group' names none, so it does not run a builder as its own account",
      brHint = "ask the daemon's administrator to name the group of the build accounts in 'build-users-group', or to leave it unset, which names 'nixbld', the group 'nova-nix daemon install' makes"
    }

-- | The settings a connection's store works under, given the daemon's:
-- the connection's, with the daemon's own @require-sigs@.  Upstream's
-- store reads that setting as it opens, before a client's settings
-- arrive, so a trusted client that sets it changes nothing.
storeSettings :: NixConfig -> ConnectionSettings -> NixConfig
storeSettings daemonConfig settings = (connConfig settings) {ncRequireSigs = ncRequireSigs daemonConfig}

-- | A logger that reports to a client: a message as a line at its level,
-- and an activity under a number no other activity of the daemon has,
-- part of the activity whose logger started it, each line its builder
-- writes a result of it.  A line outside any activity goes as an
-- info-level line.  A report the client cannot be sent is dropped, as a
-- logger drops a line it cannot deliver and as upstream's daemon stops
-- sending to a client that has gone, so the work for a client that hung
-- up stops for the hangup rather than going on past a failed write.
tunnelLogger :: ServedStore -> (LogEvent -> IO ()) -> Logger
tunnelLogger served send =
  Logger
    { logAt = \level -> report . LogLine (logVerbosity level),
      logErrorInfo = \level -> report . ErrorLine (logVerbosity level),
      logBuildDisplay = OmitsBuildLog,
      logBuildLine = report . LogLine (logVerbosity LevelInfo),
      logBuilderRuns = pure (),
      logActivity = startWithin Proto.noParentActivity
    }
  where
    startWithin parent start = do
      activity <- atomicModifyIORef' (ssNextActivity served) (\next -> (next + 1, Proto.ActivityId next))
      report (ActivityStarted (storeActivity defaultStoreDir activity parent start))
      pure
        Started
          { startedLine = report . ActivityResult activity Proto.resBuildLogLine . pure . Proto.FieldString,
            startedActivity = startWithin activity,
            startedStop = report (ActivityStopped activity)
          }
    report event = send event `catch` \(_ :: IOException) -> pure ()

-- ---------------------------------------------------------------------------
-- Building and substituting
-- ---------------------------------------------------------------------------

-- | The valid paths among those asked, after substituting those a cache
-- offers when asked to, as upstream's daemon substitutes them: what
-- realising them would take is worked out first, a derivation's own
-- path left out, and a substitution that fails is a warning.  The paths
-- substituted are made temporary roots of the connection.
queryValid :: Rooting -> Working -> Substitute -> Set StorePath -> IO (Either DaemonError (Set StorePath))
queryValid rooting (Working config store) substitute paths = case substitute of
  NoSubstitute -> valid
  Substitute ->
    reading (planMissingPaths config store [WantedPath path | path <- Set.toAscList paths, not (".drv" `T.isSuffixOf` spName path)]) >>= \case
      Left err -> pure (Left err)
      Right (Left why) -> pure (Left (daemonError why))
      Right (Right plan) -> do
        traverse_ substituteOne (Set.toAscList (mpSubstitute plan))
        valid >>= \case
          Left err -> pure (Left err)
          Right found -> (found <$) <$> rooting (Set.toAscList (Set.intersection found (mpSubstitute plan)))
  where
    valid = fmap Set.fromList <$> reading (filterM (isValid store) (Set.toAscList paths))
    substituteOne path =
      reading (substituteFromCaches config store [path]) >>= \case
        Right ClosureComplete -> pure ()
        _ -> logWarning (stLogger store) (ensureFailureMessage (NoSubstituter path))

-- | Make the paths given temporary roots of the connection, as the roots
-- of what an operation realises, which a collection keeps once the
-- operation has ended.
type Rooting = [StorePath] -> IO (Either DaemonError ())

-- | Make a path valid: one that is already valid is, and another is
-- substituted with what it references, or fails in upstream's words.
ensurePath :: Working -> StorePath -> IO (Either DaemonError ())
ensurePath working path = (>>= either (Left . daemonError . snd) (const (Right ()))) <$> pathOutcome working path

-- | How making a path valid ends ('Nix.Builder.ensurePath'), as
-- upstream's goal for substituting it ends: valid already, or
-- substituted; or failed, with the kind of failure and upstream's
-- message: no cache supplying the path, or something it references that
-- could not be substituted, whether no cache supplied it or its
-- substitute failed.  A cache that cannot be asked ends the whole call,
-- as upstream's goal throws then.
pathOutcome :: Working -> StorePath -> IO (Either DaemonError (Either (Proto.FailureStatus, Text) Proto.SuccessStatus))
pathOutcome (Working config store) path =
  reading (Builder.ensurePath config store path) <&> \case
    Left err -> Left err
    Right (Right PathWasValid) -> Right (Right Proto.AlreadyValid)
    Right (Right PathSubstituted) -> Right (Right Proto.Substituted)
    Right (Left (CacheUnasked why)) -> Left (daemonError why)
    Right (Left failure@(ReferencesUnsubstituted _)) -> Right (Left (Proto.DependencyFailed, ensureFailureMessage failure))
    Right (Left failure@(NoSubstituter _)) -> Right (Left (Proto.NoSubstituters, ensureFailureMessage failure))

-- | Realise derived paths as upstream's daemon builds them: each store
-- path as it is made valid ('ensurePath'), and the outputs of each
-- derivation asked for built, or under 'Proto.BuildCheck' checked, each
-- derivation once for every output the targets ask of it
-- ('checkRequests').  The first failure stops the call with the status
-- the build gives, and a derivation that cannot be obtained stops it
-- before anything is done.
buildPaths :: Rooting -> Working -> [Proto.DerivedPath] -> Proto.BuildMode -> IO (Either DaemonError ())
buildPaths rooting working@(Working config store) targets = \case
  Proto.BuildRepair -> pure (Left repairingRefusal)
  Proto.BuildNormal -> realised (buildRequests config store)
  Proto.BuildCheck -> realised (checkRequests config store)
  where
    realised build =
      rootedRequests rooting working targets >>= \case
        Left err -> pure (Left err)
        Right (Requested _ _ _ (unobtained : _)) -> pure (Left (daemonError (unobtainedMessage unobtained)))
        Right (Requested opaque requests _ []) ->
          foldlM (\done path -> either (pure . Left) (const (ensurePath working path)) done) (Right ()) opaque >>= either (pure . Left) (const ((>>= first stoppedWith) <$> reading (build requests)))

-- | Realise derived paths as 'buildPaths' does, and say how each ended,
-- in the order asked, leaving out one left unrealised when another failed
-- as upstream leaves out a goal that never finished.  A derivation that
-- cannot be obtained fails its request, and nothing else is realised, as
-- upstream's worker stops once a requested goal fails.
buildPathsWithResults :: Rooting -> Working -> [Proto.DerivedPath] -> Proto.BuildMode -> IO (Either DaemonError [Proto.KeyedBuildResult])
buildPathsWithResults rooting working@(Working config store) targets mode = case mode of
  Proto.BuildRepair -> pure (Left repairingRefusal)
  Proto.BuildNormal -> realised Realise.BuildNormal
  Proto.BuildCheck -> realised Realise.BuildCheck
  where
    realised realiseMode =
      rootedRequests rooting working targets >>= \case
        Left err -> pure (Left err)
        Right (Requested _ _ _ unobtained@(_ : _)) ->
          pure (Right [Proto.KeyedBuildResult target (failedAs Proto.DependencyFailed (TE.encodeUtf8 (unobtainedMessage drvPath))) | target@(Proto.DerivedBuilt drvPath _) <- targets, drvPath `elem` unobtained])
        Right (Requested opaque requests derivations []) -> do
          ensuring <- traverse (\path -> fmap (path,) <$> pathOutcome working path) opaque
          case Map.fromList <$> sequence ensuring of
            Left err -> pure (Left err)
            Right ensured -> (>>= either stoppedCall (Right . keyedResults derivations ensured)) <$> reading (buildRequestsEach config realiseMode store requests)
    stoppedCall = Left . stoppedWith
    keyedResults derivations ensured outcomes = [Proto.KeyedBuildResult target result | target <- targets, Just result <- [resultFor derivations ensured outcomes target]]
    resultFor derivations ensured outcomes = \case
      Proto.DerivedOpaque path -> either (\(status, message) -> failedAs status (TE.encodeUtf8 message)) (`succeededWith` Map.empty) <$> Map.lookup path ensured
      Proto.DerivedBuilt drvPath spec -> outcomeResult drvPath (Map.lookup drvPath derivations) spec <$> Map.lookup drvPath outcomes
    outcomeResult drvPath drv spec = \case
      RequestRealised Realise.AlreadyValid -> succeededWith Proto.AlreadyValid outputs
      RequestRealised Realise.Substituted -> succeededWith Proto.Substituted outputs
      RequestRealised Realise.Built -> (succeededWith Proto.Built outputs) {Proto.brTimesBuilt = 1}
      RequestRealised Realise.Checked -> (succeededWith Proto.Built outputs) {Proto.brTimesBuilt = 1}
      RequestFailed failure _ -> failedAs (failureKind failure) (realiseFailureMessage (stDir store) failure)
      RequestDependencyFailed {} -> failedAs Proto.DependencyFailed (TE.encodeUtf8 (Realise.dependencyFailedMessage drvPath drv))
      where
        outputs = foldMap (realisations spec) drv
    failedAs status message = noTimes (Proto.Failed (Proto.Failure status message False))
    succeededWith status outputs = noTimes (Proto.Succeeded (Proto.Success status outputs))
    noTimes outcome = Proto.BuildResult outcome 0 0 0 Nothing Nothing
    -- The outputs a target asks of a derivation, each where the
    -- derivation puts it.
    realisations spec drv =
      Map.fromList
        [ (OutputName (doName output), Proto.UnkeyedRealisation (doPath output) Set.empty)
        | output <- drvOutputs drv,
          maybe True (Set.member (OutputName (doName output))) (Proto.outputsSpecNames spec)
        ]

-- | The error a stopped build is sent as, with the status it exits with.
stoppedWith :: BuildStop -> DaemonError
stoppedWith stop = (daemonErrorBytes message) {Proto.errExitStatus = fromIntegral status}
  where
    (message, status) = stopReported stop

-- | Which of upstream's kinds of failure a realisation's failure is.  A
-- builder that failed is a permanent failure when upstream sandboxes the
-- derivation and a transient one when it does not, which is so of a
-- fixed-output derivation, one a limit stopped timed out, and an output
-- refused is a rejected output, whichever of those a build stopped for.  A
-- derivation not built for input sources that were not substituted failed
-- for a dependency, as upstream's goal records it.  An error that ends the
-- call is not the failure of a request, and has no kind of its own.
failureKind :: Realise.RealiseFailure -> Proto.FailureStatus
failureKind = \case
  Realise.BuildFailed fault _ -> faultKind fault
  Realise.FixedOutputRejected _ _ -> Proto.OutputRejected
  Realise.NotDeterministic {} -> Proto.NotDeterministic
  Realise.SubstitutesFailed _ -> Proto.TransientFailure
  Realise.BuildErrored _ -> Proto.MiscFailure
  Realise.CacheQueryFailed _ -> Proto.MiscFailure
  Realise.InvalidDerivation _ -> Proto.MiscFailure
  Realise.OutputsNotValid _ -> Proto.MiscFailure
  Realise.MissingDerivation _ -> Proto.MiscFailure
  Realise.MissingOutputs _ _ -> Proto.MiscFailure
  Realise.MissingSource _ _ -> Proto.MiscFailure
  Realise.SourcesFailed {} -> Proto.DependencyFailed

-- | The kind of failure upstream gives what a build recorded.
faultKind :: Realise.BuildFault -> Proto.FailureStatus
faultKind = \case
  Realise.PermanentFault -> Proto.PermanentFailure
  Realise.TransientFault -> Proto.TransientFailure
  Realise.HashMismatchFault -> Proto.OutputRejected
  Realise.OutputRejectedFault -> Proto.OutputRejected
  Realise.InputRejectedFault -> Proto.InputRejected
  Realise.TimedOutFault -> Proto.TimedOut

-- | What realising some derived paths asks for: the store paths to make
-- valid, each derivation with the outputs asked of it, each derivation as
-- the store holds it, and the derivations that could not be obtained.
data Requested = Requested ![StorePath] ![(StorePath, Set Text)] !(Map StorePath Derivation) ![StorePath]

-- | One derived path as realising it asks for it.
data RequestedPath
  = OpaqueTarget !StorePath
  | DerivationTarget !StorePath !(Set Text) !Derivation
  | UnobtainedTarget !StorePath

-- | The derived paths as what realising them asks for.  A derivation the
-- store does not hold is substituted first, as upstream's goal obtains
-- one before it builds it, and one no cache gives is not obtained; one
-- it holds is read, which names every output where all are asked for.
requestsFor :: Working -> [Proto.DerivedPath] -> IO (Either DaemonError Requested)
requestsFor working@(Working config _) targets = fmap gather . sequence <$> traverse request targets
  where
    request = \case
      Proto.DerivedOpaque path -> pure (Right (OpaqueTarget path))
      Proto.DerivedBuilt drvPath spec ->
        pathOutcome working drvPath >>= \case
          Left err -> pure (Left err)
          Right (Left _) -> pure (Right (UnobtainedTarget drvPath))
          Right (Right _) -> bimap daemonError (\drv -> DerivationTarget drvPath (outputsAsked spec drv) drv) <$> readDrvFromStore config drvPath
    outputsAsked spec drv = maybe (Set.fromList (map doName (drvOutputs drv))) (Set.map outputNameText) (Proto.outputsSpecNames spec)
    gather chosen =
      Requested
        [path | OpaqueTarget path <- chosen]
        [(drvPath, names) | DerivationTarget drvPath names _ <- chosen]
        (Map.fromList [(drvPath, drv) | DerivationTarget drvPath _ drv <- chosen])
        [drvPath | UnobtainedTarget drvPath <- chosen]

-- | The derived paths as 'requestsFor' finds them, with the paths asked
-- for made temporary roots of the connection: each opaque path, each
-- derivation obtained and each output asked of it, and not the other
-- outputs of a derivation or the paths a build makes besides.  A
-- collection after the request keeps those paths and their closures, as
-- upstream's worker roots what it builds or substitutes.
rootedRequests :: Rooting -> Working -> [Proto.DerivedPath] -> IO (Either DaemonError Requested)
rootedRequests rooting working targets =
  requestsFor working targets >>= \case
    Left err -> pure (Left err)
    Right requested -> (requested <$) <$> rooting (realisedPaths requested)

-- | The paths realising what is requested makes valid: the store paths
-- named, and each derivation obtained with the outputs asked of it.
realisedPaths :: Requested -> [StorePath]
realisedPaths (Requested opaque requests derivations _) = opaque <> concatMap realised requests
  where
    realised (drvPath, names) = drvPath : [doPath output | Just drv <- [Map.lookup drvPath derivations], output <- drvOutputs drv, Set.member (doName output) names]

-- | Upstream's report of a derivation it could not obtain to build.
unobtainedMessage :: StorePath -> Text
unobtainedMessage drvPath = "failed to obtain derivation of '" <> storePathToText defaultStoreDir drvPath <> "'"

-- | What realising a derived path asks for, as the planner takes it.
wantedFor :: Proto.DerivedPath -> Wanted
wantedFor = \case
  Proto.DerivedOpaque path -> WantedPath path
  Proto.DerivedBuilt drvPath spec -> WantedOutputs drvPath (maybe EveryOutput (TheseOutputs . Set.map outputNameText) (Proto.outputsSpecNames spec))

-- | An output's name as text.
outputNameText :: OutputName -> Text
outputNameText (OutputName name) = name

-- | What realising some paths would take, as the protocol says it.
protocolMissing :: MissingPaths -> Proto.Missing
protocolMissing plan = Proto.Missing (mpBuild plan) (mpSubstitute plan) (mpUnknown plan) (mpDownloadSize plan) (mpNarSize plan)

-- | How a connection's temporary root is listed: by the connection that
-- holds it, where upstream names the process that holds one, which for
-- its daemon is the connection's worker.
tempRootName :: RootCensoring -> Int -> ByteString
tempRootName censoring holder = case censoring of
  CensorRoots -> "{censored}"
  ShowRoots -> "{temp:" <> TE.encodeUtf8 (T.pack (show holder)) <> "}"

-- | A path's info from the store's database, in the protocol's terms.
protocolInfo :: Store -> PathInfo -> [Text] -> Either DaemonError UnkeyedValidPathInfo
protocolInfo store info references = do
  deriver <- traverse spelledPath (piDeriver info)
  refs <- traverse spelledPath references
  narHash <- either (const (Left (corrupt "its NAR hash"))) Right (parseNixHash (piNarHash info)) >>= \(NixHash digest) -> maybe (Left (corrupt "its NAR hash")) Right (narHashFromDigest digest)
  pure
    UnkeyedValidPathInfo
      { upiDeriver = deriver,
        upiNarHash = narHash,
        upiReferences = Set.fromList refs,
        upiRegistrationTime = fromIntegral (piRegTime info) :: Int64,
        upiNarSize = fromIntegral (piNarSize info),
        upiUltimate = piUltimate info == Ultimate,
        upiSignatures = piSignatures info,
        upiContentAddress = piContentAddress info
      }
  where
    spelledPath spelled = maybe (Left (corrupt ("'" <> spelled <> "'"))) Right (parseStorePath (stDir store) spelled)
    corrupt what = daemonError ("the store's database holds an entry for '" <> piPath info <> "' whose " <> what <> " cannot be read")

-- ---------------------------------------------------------------------------
-- Collecting garbage
-- ---------------------------------------------------------------------------

-- | What a client's collection asks of the store.
data Collection
  = -- | Nothing: no path is named, which upstream's collector answers with
    -- an empty result before it takes any lock.
    NothingToCollect
  | -- | The whole store with no byte to free, which upstream's collector
    -- answers with an empty result, once it has taken the lock and found
    -- the roots and, for a collection that deletes, removed the links no
    -- path uses.
    FindRootsOnly !UnusedLinks
  | -- | The collection is refused, for this reason.
    CollectionRefused !Text
  | -- | Name every live path.
    ListLive
  | -- | Name every dead path.
    ListDead
  | -- | Delete the dead paths, stopping once more than the limit is freed.
    SweepDead !Word64
  | -- | Delete the paths named, stopping once more than the limit is
    -- freed.
    DeleteNamed !(Set StorePath) !Word64
  deriving (Eq, Show)

-- | What a request comes to, as upstream's collector reads it: a
-- collection of no named path does nothing, at once, a collection of the
-- whole store that may free no byte does nothing once it has found the
-- roots but remove the links no path uses where it deletes, and deleting
-- the whole store is an error.  A collection within the
-- paths named, and a delete of them that also takes the dead paths that
-- reference them, are what this store does not do, and are refused.
collectionOf :: GCRequest -> Collection
collectionOf (GCRequest action considered maxFreed) = case considered of
  Proto.WholeStore
    | maxFreed == 0 -> FindRootsOnly linksAfter
    | otherwise -> case action of
        Proto.ReturnLive -> ListLive
        Proto.ReturnDead -> ListDead
        Proto.DeleteDead -> SweepDead maxFreed
        Proto.DeleteSpecific -> CollectionRefused "Cannot delete the entire store"
  Proto.SpecificPaths specific referrers
    | Set.null specific -> NothingToCollect
    | otherwise -> case action of
        Proto.DeleteSpecific
          | referrers -> CollectionRefused "the nova-nix daemon does not delete the referrers of the paths it is given yet"
          | otherwise -> DeleteNamed specific maxFreed
        Proto.ReturnLive -> withinPaths
        Proto.ReturnDead -> withinPaths
        Proto.DeleteDead -> withinPaths
  where
    withinPaths = CollectionRefused "the nova-nix daemon does not collect garbage within specific paths yet"
    linksAfter = case action of
      Proto.DeleteDead -> DeletesUnusedLinks
      Proto.DeleteSpecific -> DeletesUnusedLinks
      Proto.ReturnLive -> KeepsUnusedLinks
      Proto.ReturnDead -> KeepsUnusedLinks

-- | What a collection waits for.
data Waiting
  = -- | The writes in flight, which hold the gate.
    ForWrites
  | -- | The other processes that have the store open, which hold its lease.
    ForProcesses
  deriving (Eq, Ord)

-- | What a daemon says while a collection waits, in plain words.
waitingMessage :: Waiting -> Text
waitingMessage = \case
  ForWrites -> "waiting for the store's other operations to finish..."
  ForProcesses -> "waiting for other processes to close the store..."

-- | Run a collection alone: the gate held exclusively, once no write is in
-- flight, and the collector lock held, tried without waiting.  Another
-- process that has the store open lets the gate go, so the daemon's other
-- clients are served, and a process that is waiting on one of them is not
-- waited behind; the collection says so once, waits the poll interval, and
-- asks again from the gate.  Each wait is told to the client that asked
-- once, and an interrupt ends it.  So does a client that has gone: where a
-- listener stops the connection's thread when its client hangs up, that
-- stops the wait, and where it does not, the connection says each time the
-- gate is taken whether its client is still there, before anything is
-- collected, so that a collection that would run for nobody does not run.
alone :: ServedStore -> IO Bool -> Store -> (forall s. CollectorLock s -> IO (Either DaemonError a)) -> IO (Either DaemonError a)
alone served connected opStore use = do
  told <- newIORef Set.empty
  let tell waiting = do
        unseen <- atomicModifyIORef' told (\seen -> (Set.insert waiting seen, Set.notMember waiting seen))
        when unseen (logMessage (stLogger opStore) (waitingMessage waiting))
      attempt =
        withExclusive (ssGate served) (tell ForWrites) whileHeld >>= \case
          Just outcome -> pure outcome
          Nothing -> do
            tell ForProcesses
            threadDelay (pollMicros (ssPoll served))
            attempt
      whileHeld =
        connected >>= \case
          True -> tryCollectorLock opStore use
          False -> pure (Just (Left clientGoneError))
  attempt

-- | What a collection ends with once its client is gone, which nobody
-- reads.
clientGoneError :: DaemonError
clientGoneError = daemonError "the client closed the connection before the collection could run"

-- | What a client is told of a collection that freed more bytes than the
-- protocol has room to say.
bytesFreedOverflow :: DaemonError
bytesFreedOverflow = daemonError "the collection freed more bytes than the protocol can say"

-- | The paths of the store's directory as the wire names them, or why one
-- cannot be.
wirePaths :: [FilePath] -> IO (Either DaemonError (Set ByteString))
wirePaths entries = fmap Set.fromList . sequence <$> traverse wirePath entries

-- | A path of the store's directory as the wire names it: its entry's
-- own name, as the bytes the file system holds it by, under @\/nix\/store@,
-- wherever the store keeps its files.  A store path and an entry that is
-- none, which a collection removes as debris, are named the same way.
wirePath :: FilePath -> IO (Either DaemonError ByteString)
wirePath spelled = do
  name <- hostPathBytes <$> OP.encodeFS (takeFileName spelled)
  pure (maybe (Left (daemonError ("cannot spell '" <> T.pack spelled <> "' as bytes"))) (Right . (storeDirPrefix <>)) name)
  where
    storeDirPrefix = TE.encodeUtf8 (defaultStoreDirText <> "/")

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | Run a read of the store, its failure to read the disk, a tree on it
-- (a t'NAR.NarWalkError') or the database an error the client is sent, a
-- refusal the store raised in its own words as those words alone
-- ('exceptionMessage').
reading :: IO a -> IO (Either DaemonError a)
reading action =
  (Right <$> action)
    `catches` [ Handler (\(err :: IOException) -> pure (Left (daemonError (exceptionMessage (toException err))))),
                Handler (\(err :: NAR.NarWalkError) -> pure (Left (daemonError (T.pack (displayException err))))),
                Handler (\(err :: SQLError) -> pure (Left (daemonError (T.pack (displayException err)))))
              ]

-- | What the daemon does not do yet.
repairingRefusal :: DaemonError
repairingRefusal = daemonError "repairing is not available in nova-nix"

-- ---------------------------------------------------------------------------
-- Adding paths
-- ---------------------------------------------------------------------------

-- | What an import holds its path to, as upstream's store holds a path it
-- is handed a NAR for: the signatures of the keys the connection trusts
-- ('trustedKeys'), unless the client may and does ask that they not be
-- checked ('Nix.Daemon.Ops.authorize' has held an untrusted client to
-- them) or @require-sigs@ is off, when no key is read.  A key that does
-- not read is refused in upstream's words, whatever the path, as
-- upstream reads every trusted key before it counts a path's
-- signatures.
signatureRequirement :: NixConfig -> CheckSigs -> IO (Either DaemonError SignatureRequirement)
signatureRequirement config = \case
  NoCheckSigs -> pure (Right SignaturesNotRequired)
  CheckSigs
    | not (ncRequireSigs config) -> pure (Right SignaturesNotRequired)
    | otherwise -> bimap keyRefusal RequireSignature <$> trustedKeys (map TE.encodeUtf8 (ncTrustedPublicKeys config)) (ncSecretKeyFiles config)

-- | Upstream's refusal of a key that does not read: its reason, under the
-- trace upstream adds to a key it cannot decode ('refusedKeyTrace'), which
-- reads as UTF-8 as the trusted key it may show is spelled.
keyRefusal :: RefusedKey -> DaemonError
keyRefusal refused@(RefusedKey _ refusal) =
  refusalError (maybe id (refusedWhile . TE.decodeUtf8Lenient) (refusedKeyTrace refused) (untracedRefusal (keyRefusalReason refusal)))

-- | A store's refusal as the error a client is sent: its message, with
-- its lines of context as the error's traces, outermost first, as
-- upstream's daemon sends an error's.
refusalError :: StoreRefusal -> DaemonError
refusalError refusal = (daemonError (srMessage refusal)) {Proto.errTraces = map TE.encodeUtf8 (srTraces refusal)}

-- | What a path an upload names claims of itself, as the store registers
-- it: its deriver spelled as the database spells a path.  A NAR size this
-- platform cannot count to is refused before anything is read.
registrationClaim :: Store -> StorePath -> UnkeyedValidPathInfo -> Either DaemonError PathRegistration
registrationClaim store path info = case toIntegralSized (upiNarSize info) of
  Nothing -> Left (daemonError ("cannot add path '" <> storePathToText defaultStoreDir path <> "': its NAR size " <> T.pack (show (upiNarSize info)) <> " is more than this platform can count"))
  Just size ->
    Right
      PathRegistration
        { prPath = path,
          prNarHash = formatNixHash (NixHash (narHashDigest (upiNarHash info))),
          prNarSize = size,
          prDeriver = T.pack . storePathToFilePath (stDir store) <$> upiDeriver info,
          prReferences = Set.toAscList (upiReferences info),
          prUltimate = if upiUltimate info then Ultimate else NotUltimate,
          prSignatures = upiSignatures info,
          prContentAddress = upiContentAddress info,
          prRegistrationTime = statedRegistrationTime (upiRegistrationTime info)
        }
