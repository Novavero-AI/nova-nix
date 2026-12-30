{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

-- | The store a command works against, as a record of its operations:
-- opening it, what it holds, adding what an evaluation wrote, adding a
-- tree by its content, adding a file system object read for its content
-- address, building, working out what a build would take, making a path
-- valid, checking, and rooting an out-link, and whether evaluation writes
-- its trees in the store's directory or hands each to the store
-- ('EvalWrites').  A command runs over the record rather than an open
-- t'Nix.Store.Handle.Store', so it runs as well over a store reached some
-- other way ("Nix.Daemon.ClientStore" reaches one through a daemon), and
-- over a fake one in tests, in the pattern of "Nix.Realise"'s
-- 'Nix.Realise.RealiseEffects'.
--
-- 'withLocalStore' gives the operations of the store in a directory,
-- which it opens when an operation first needs it, or when the command
-- opens it first ('soOpen'), and closes once, when the command is done
-- with it.  'localQueries' answers what that store holds for a session
-- that only reads: it makes no store and writes no row, though SQLite can
-- make its wal-index files beside the database
-- ('Nix.Store.DB.openStoreDBReadOnly').
--
-- In a store upstream Nix's database also manages, nova-nix holds no
-- rows, so the queries count a path there as valid when its tree exists,
-- know no references for it and cannot say which derivation made it
-- ('DeriversUnknown'; "Nix.Store.Upstream").  That holds until validity
-- there comes from the store's owner, through a client of upstream's
-- daemon.
module Nix.Store.Ops
  ( -- * The operations
    StoreQueries (..),
    Derivers (..),
    StoreOps (..),
    EvalObjects (..),
    nothingToAdd,
    EvalWrites (..),
    MadeOps (..),
    holdPaths,
    EvalWrite (..),
    evalWriteContents,
    madeAnotherPath,
    BuildStop (..),
    OutputRefusal (..),
    stopReported,

    -- * The local store
    withLocalStore,
    localQueries,

    -- * Opening on first use
    withOpenedOnFirstUse,
  )
where

import Control.Concurrent.MVar (modifyMVarMasked, newMVar, swapMVar)
import Control.Exception (bracket, catch, displayException)
import Control.Monad (filterM, void)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Nix.Builder (BuildConfig (..), BuildStop (..), OutputRefusal (..), SubstitutionAccess (..), buildRequests, checkStored, ensurePath, planMissingPaths, realiseWithoutWriting, stopReported)
import Nix.ErrorText (exceptionMessage)
import Nix.Http (catchSync)
import Nix.Logger (Logger)
import Nix.Realise (MissingPaths, OutputSelection (..), Wanted (..), ensureFailureMessage, ordinaryFailureStatus)
import Nix.Store (Store (..), StoreDB, UpstreamHazard (..), addFileRoot, addLinkRoots, addOutLinkRoot, addSourceTree, canonicalStoreDir, closeStore, closeStoreDB, dbFileName, isValidPath, materializeEvalSources, metaDirName, openStore, openStoreDBReadOnly, queryReferences, queryValidDerivers, readRecordedDerivations, sourceTreePath, storeTablesExist, upstreamManagedRefusal, writeEvalClosure)
import Nix.Store.Access (checkStateDirectory)
import Nix.Store.CaseSensitive (probeCaseSensitivity, volumeCaseHack)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Import (SourceAdd, importSourceAdd)
import Nix.Store.Path (StoreDir (..), StorePath, StoreWriteMode, defaultStoreDir, parseStorePath, storePathToFilePath, storePathToText)
import Nix.Store.Refusal (StoreRefusal, untracedRefusal)
import Nix.Store.Symlink (WalkNode (..), classifyWalkNode)
import qualified NovaCache.NAR as NAR
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Error (illegalOperationErrorType, ioeSetErrorString, mkIOError)

-- ---------------------------------------------------------------------------
-- The operations
-- ---------------------------------------------------------------------------

-- | What a store answers about what it holds.
data StoreQueries m = StoreQueries
  { -- | Which of these paths are valid.
    sqValidPaths :: !(Set StorePath -> m (Set StorePath)),
    -- | The references the store records for a path, none for one it does
    -- not hold, failing on a recorded reference that names no store path.
    sqReferences :: !(StorePath -> m (Either Text (Set StorePath))),
    -- | The valid derivations that have an output at a path, whether the
    -- path is valid or not, as upstream finds them: none for a path no
    -- valid derivation names, failing on a recorded derivation that names
    -- no store path.
    sqValidDerivers :: !(StorePath -> m (Either Text Derivers))
  }

-- | What a store says of the derivations that made a path.
data Derivers
  = -- | The store's records are not read, so it cannot say: a store
    -- upstream Nix's database also manages, which nova-nix holds no rows of.
    DeriversUnknown
  | -- | The valid derivations with an output at the path, none when no
    -- valid derivation names it.
    Derivers !(Set StorePath)
  deriving (Eq, Show)

-- | What a command reads from, writes to and builds in a store.
data StoreOps m = StoreOps
  { -- | Open the store, as upstream's command opens its store before it
    -- reads anything of its own: the local store ('withLocalStore') opens
    -- its handle here rather than when an operation first needs it, and
    -- a store that cannot be opened fails this as it fails any
    -- operation, with what the opening raised.  A local store upstream
    -- Nix's database may also manage opens nothing here, since opening it
    -- would make this store's database there.  A store reached through a
    -- daemon asks the daemon nothing here, as upstream's client connects
    -- only when an operation first needs the daemon.
    soOpen :: !(m ()),
    -- | What the store holds, asked through the same handle as the
    -- operations below, so a store that is not there yet is made by the
    -- first question.
    soQueries :: !(StoreQueries m),
    -- | Add what an evaluation wrote or named, references first.  An add
    -- of nothing asks nothing of the store and so refuses nothing.  A
    -- refusal carries the lines of context the store gave it
    -- ("Nix.Store.Refusal").
    --
    -- The local store ('withLocalStore') adds the sources, then the trees
    -- evaluation wrote, each passed over when it is valid, together with
    -- every derivation, written unless its file already holds those bytes
    -- and registered again whether or not it was valid, since a tree's
    -- text can name a derivation and a derivation can take a tree.  It
    -- says why it refuses before anything is written, which includes a
    -- derivation that does not read, as @error parsing derivation@ words
    -- it.  A source whose tree cannot be read is answered with the words
    -- of the access that failed, and what was added before it stays
    -- added.
    --
    -- A store reached through a daemon ("Nix.Daemon.ClientStore") has the
    -- trees evaluation wrote already, having taken each as it was made
    -- ('AddedAsMade'), and passes over 'eoStoreWrites'.  It sends each
    -- source it does not hold, then each derivation it does not hold,
    -- after every derivation and source it refers to, and stops at the
    -- first the daemon refuses or whose tree cannot be read, so what was
    -- sent before stays added.  A derivation the daemon holds is not sent
    -- again.
    soAddEvalObjects :: !(EvalObjects -> m (Either StoreRefusal ())),
    -- | Add a tree, given as its NAR, as the path the NAR's SHA-256, a
    -- name and the store paths it references make, answering the path,
    -- or why it was refused ('Nix.Store.addSourceTree'), under the lines
    -- of context a daemon's error carries.  A valid path is passed over.
    soAddSourceTree :: !(Text -> Set StorePath -> NAR.NarEntry -> m (Either StoreRefusal StorePath)),
    -- | Add a file system object as the path its content address makes,
    -- as 'Nix.Store.Import.readSourceAdd' read it, or say why the store
    -- refused, under the lines of context a daemon's error carries.  A
    -- path the store holds is passed over without the object being read
    -- again, and another is made valid from the object's NAR, held to the
    -- hash and size the read found and its tree to the content address.
    -- The local store imports the NAR as it imports one it is handed
    -- ('Nix.Store.Import.importSourceAdd'), and a store reached through a
    -- daemon asks the daemon whether it holds the path and, when it does
    -- not, sends it the NAR with what the read made of it.  An object that
    -- can no longer be read is refused with the words of the access that
    -- failed, and one that has come to hold an entry the walk refuses, such
    -- as a FIFO, in the walk's words.
    soAddSource :: !(SourceAdd -> m (Either StoreRefusal ())),
    -- | Realise each derivation for the outputs a request names, with the
    -- message and status of a build that stops.
    soBuild :: !([(StorePath, Set Text)] -> m (Either BuildStop ())),
    -- | What 'soBuild' would build and substitute for these requests, each
    -- worked out on its own, with nothing built and nothing substituted,
    -- or the stop of a plan that cannot be made, such as one a cache
    -- cannot be asked for.  The local store asks the configuration's
    -- caches ('Nix.Builder.planMissingPaths'), and a store reached through
    -- a daemon asks the daemon, which asks its own.
    soPlanMissing :: !([(StorePath, Set Text)] -> m (Either BuildStop MissingPaths)),
    -- | Make a path valid, as upstream's @ensurePath@ does: one the store
    -- holds is, and another is substituted with what it references, or
    -- the stop says why it cannot be, in upstream's words.  The local
    -- store substitutes from the configuration's caches
    -- ('Nix.Builder.ensurePath'), and a store reached through a daemon
    -- asks the daemon to ensure the path, which roots it for the
    -- connection.
    soEnsurePath :: !(StorePath -> m (Either BuildStop ())),
    -- | Check one derivation for the outputs named, as @nova-nix build
    -- --check@ does for the outputs it selected, with the message and
    -- status of a check that stops: those outputs have to be valid, and
    -- every output that is valid is compared.
    soCheck :: !(StorePath -> NonEmpty Text -> m (Either BuildStop ())),
    -- | Link a path to a store path and register the link as a root,
    -- answering the link as the root records it, or why it was refused.
    soAddOutLinkRoot :: !(FilePath -> StorePath -> m (Either Text FilePath)),
    -- | Register links that are there as roots, as 'soAddOutLinkRoot'
    -- registers the one it makes ('Nix.Store.GC.makeLinkRoots'), or say why
    -- that failed, a store that cannot be opened or reached included.  In a
    -- store upstream Nix's database also manages nothing is registered and
    -- nothing refused, since its roots are upstream's to keep.
    soRootLinks :: !([FilePath] -> m (Either Text ())),
    -- | Keep a store path by an empty file in a directory, named after the
    -- path and registered as a root ('Nix.Store.GC.makeFileRoot'), which
    -- needs no right to make links on Windows, or say why it was refused.
    soAddFileRoot :: !(FilePath -> StorePath -> m (Either Text ())),
    -- | How the trees an evaluation writes reach this store.
    soEvalWrites :: !(EvalWrites m)
  }

-- | What an evaluation named or wrote in the store without registering
-- it, as its session records them ("Nix.Eval.IO"'s @EvalState@).
data EvalObjects = EvalObjects
  { -- | Each copy of a path value evaluation coerced, by its store path,
    -- with the path-value text of the tree evaluation read for it
    -- ('Nix.Store.materializeEvalSources').
    eoSources :: !(Map StorePath Text),
    -- | Each tree evaluation wrote, by its store path, with its
    -- references and the way its path was named
    -- ('Nix.Store.writeEvalClosure').  Evaluation records the
    -- ones an 'AddedAsMade' store took as they were made too, so they may
    -- be here, and such a store passes over them.
    eoStoreWrites :: !(Map Text ([StorePath], StoreWriteMode)),
    -- | Each derivation's ATerm, by its store path
    -- ('Nix.Store.writeEvalClosure').
    eoDerivations :: !(Map Text ByteString)
  }

-- | How the trees an evaluation writes reach a store.
data EvalWrites m
  = -- | Evaluation writes each tree into the store's directory as it makes
    -- it, and 'soAddEvalObjects' registers it later.
    WrittenInDirectory
  | -- | Evaluation hands each tree to the store as it makes it, for a
    -- store whose directory evaluation cannot write, and writes nothing
    -- itself.  Such a store passes over 'eoStoreWrites' in
    -- 'soAddEvalObjects', having taken each already.
    AddedAsMade !(MadeOps m)

-- | What a store that takes each tree as it is made gives evaluation.
data MadeOps m = MadeOps
  { -- | Add a tree and answer the path it made, which must be the one
    -- evaluation computed for it, or why the store refused, with the
    -- lines of context the store gave its refusal.
    moAdd :: !(EvalWrite -> m (Either StoreRefusal StorePath)),
    -- | Keep a path from collection, or say why it cannot.  Evaluation
    -- holds a path before it asks whether the store has it and relies on
    -- the answer without adding the path itself.  A store reached through
    -- a daemon holds it for the connection that took the request, so a
    -- connection that breaks and is replaced no longer holds it.
    moHold :: !(StorePath -> m (Either Text ()))
  }

-- | Keep paths the store holds from a collection for as long as it is open, or
-- say why they cannot be.  A local store is opened for that, since an open one
-- keeps every collection out by itself ("Nix.Store.Handle"), and a daemon is
-- asked to hold each path for the connection ('moHold').  In a store upstream
-- Nix's database also manages nothing is opened, and so nothing is held.
holdPaths :: (Monad m) => StoreOps m -> Set StorePath -> m (Either Text ())
holdPaths ops paths = case soEvalWrites ops of
  WrittenInDirectory -> Right () <$ soOpen ops
  AddedAsMade made -> runExceptT (traverse_ (ExceptT . moHold made) paths)

-- | A tree evaluation made, as a store adds it.  Only a text refers to
-- other paths.
data EvalWrite
  = -- | A text, by name, with the paths it refers to and its bytes:
    -- 'Nix.Store.Path.WriteText'.
    TextWrite !Text !(Set StorePath) !ByteString
  | -- | A file, by name and bytes: 'Nix.Store.Path.WriteFlat'.
    FlatWrite !Text !ByteString
  | -- | A tree, by name and NAR: 'Nix.Store.Path.WriteRecursive'.
    NarWrite !Text !ByteString
  deriving (Eq, Show)

-- | The bytes a tree is made from: a text's or a file's, or the NAR.
evalWriteContents :: EvalWrite -> ByteString
evalWriteContents = \case
  TextWrite _ _ contents -> contents
  FlatWrite _ contents -> contents
  NarWrite _ contents -> contents

-- | What is said of a store that makes another path than the one computed
-- for an object, given the one made and the one computed.
madeAnotherPath :: StorePath -> StorePath -> Text
madeAnotherPath made computed = "the store added '" <> storePathToText defaultStoreDir made <> "' where '" <> storePathToText defaultStoreDir computed <> "' was computed"

-- ---------------------------------------------------------------------------
-- The local store
-- ---------------------------------------------------------------------------

-- | Run an action with the operations of the store in 'bcStoreDir'.  The
-- store is opened when an operation first needs it, or when the action
-- opens it first ('soOpen'), and closed once, when the action ends, by
-- returning or by an exception, so an action that asks nothing of the
-- store never opens it, and one handle serves every operation
-- ("Nix.Store.Handle" says which process must not open a second).  A build
-- and a check run under the configuration ('buildRequests', 'checkStored'),
-- whatever its 'bcMode' says.  The operations report through the logger given.
--
-- The store optimises each path it adds as the configuration says
-- ('bcAutoOptimise').
--
-- An add, a build, a plan of one, a check or the rooting of an out-link in
-- a store upstream Nix's database may also manage is refused before the
-- store is opened, since opening it would make this store's database there
-- ("Nix.Store.Upstream"); an add of a file system object there is refused
-- whatever the store holds, and opening the store first opens nothing
-- there.  Under 'RefuseSubstitution' a build there opens nothing and
-- refuses only what it would build ('realiseWithoutWriting'), so a
-- substitution is refused in upstream's read-only words first.  An
-- ensure there opens nothing: a path whose tree is there is valid, and any
-- other is refused for the store, since substituting it would register it
-- there.  An add there answers the path of a tree present on disk only
-- when that tree serialises to the NAR added, and refuses any other
-- ('heldSourceTree').  The rooting of an out-link is refused with words
-- of its own: a root recorded there would keep none of upstream's paths.
-- An add answers a source whose tree cannot be read with the words of the
-- access that failed, and its other failures are those of
-- 'Nix.Store.materializeEvalSources' and 'Nix.Store.writeEvalClosure',
-- which throw.  A derivation that does not read is answered, before
-- anything is written, with the words of
-- 'Nix.Store.readRecordedDerivations'.
withLocalStore :: Logger -> BuildConfig -> (StoreOps IO -> IO a) -> IO a
withLocalStore logger config action = withOpenedOnFirstUse opening closeStore (action . localOps)
  where
    dir = bcStoreDir config
    opening = (\store -> store {stAutoOptimise = bcAutoOptimise config}) <$> openStore logger dir
    refusing = upstreamManagedRefusal ReplacesUpstreamPaths dir
    localOps useStore =
      StoreOps
        { soOpen =
            refusing >>= \case
              Nothing -> void useStore
              Just _ -> pure (),
          soQueries = queriesOf dir (\_ _ query -> useStore >>= query . stDB),
          soAddEvalObjects = \objects ->
            if nothingToAdd objects
              then pure (Right ())
              else first untracedRefusal <$> (refusing >>= maybe (unreadableRefused (useStore >>= (`addEvalObjects` objects))) (pure . Left)),
          soAddSourceTree = \name refs entry ->
            first untracedRefusal <$> do
              refusing >>= \case
                Nothing -> useStore >>= \store -> addSourceTree store name refs entry
                Just reason -> heldSourceTree dir reason name refs entry,
          soAddSource = \add -> refusing >>= maybe (useStore >>= (`importSourceAdd` add)) (pure . Left . untracedRefusal),
          soBuild = \requests ->
            refusing >>= \case
              Nothing -> useStore >>= \store -> buildRequests config store requests
              Just reason -> case bcSubstitution config of
                SubstituteFromCaches -> pure (Left (BuildStop reason ordinaryFailureStatus))
                RefuseSubstitution -> realiseWithoutWriting logger config (heldIn (localQueries dir)) reason requests,
          soPlanMissing = \requests ->
            building (\store -> first (`BuildStop` ordinaryFailureStatus) <$> planMissingPaths config store [WantedOutputs drvPath (TheseOutputs names) | (drvPath, names) <- requests]),
          soEnsurePath = \path ->
            refusing >>= \case
              Nothing -> useStore >>= \store -> bimap ensureStop (const ()) <$> ensurePath config store path
              Just reason ->
                heldIn (localQueries dir) path <&> \case
                  True -> Right ()
                  False -> Left (BuildStop reason ordinaryFailureStatus),
          soCheck = \drvPath outputs -> building (\store -> checkStored config store drvPath outputs),
          soAddOutLinkRoot = \link path -> rooting (\store -> addOutLinkRoot store link path),
          soRootLinks = rootLinks,
          soAddFileRoot = \directory path -> rooting (\store -> addFileRoot store directory path),
          soEvalWrites = WrittenInDirectory
        }
      where
        rooting run = upstreamManagedRefusal RootsUpstreamPaths dir >>= maybe (useStore >>= run) (pure . Left)
        -- Opening the store fails by the disk, by SQLite, or by a row that
        -- does not decode, each with an exception type of its own.
        rootLinks links
          | null links = pure (Right ())
          | otherwise =
              (upstreamManagedRefusal RootsUpstreamPaths dir >>= maybe (useStore >>= (`addLinkRoots` links)) (const (pure (Right ()))))
                `catchSync` (pure . Left . exceptionMessage)
        building run = refusing >>= maybe (useStore >>= run) (pure . Left . (`BuildStop` ordinaryFailureStatus))
        heldIn queries path = Set.member path <$> sqValidPaths queries (Set.singleton path)
        ensureStop failure = BuildStop (ensureFailureMessage failure) ordinaryFailureStatus

-- | The queries of the store in a directory for a session that only
-- reads: each opens the store's database read-only for itself and closes
-- it ('openStoreDBReadOnly', which says what SQLite still creates beside
-- it).  A store with no database, or one whose database does not hold the
-- store's tables yet ('storeTablesExist'), answers that it holds nothing,
-- as upstream's read-only evaluation answers once it has made the tables
-- of a store that has none (the @LocalStore@ constructor in local-store.cc at
-- 2.24.9); neither the directory, its metadata, its database nor its
-- collector lock is ever made.  No lease is taken, so a collection may remove
-- a path a query answered for, which a later read then finds missing.
localQueries :: StoreDir -> StoreQueries IO
localQueries rawDir = queriesOf rawDir inDatabase
  where
    inDatabase dir none query = do
      present <- doesFileExist (unStoreDir dir </> metaDirName </> dbFileName)
      if present then bracket (openStoreDBReadOnly dir) closeStoreDB (\db -> storeTablesExist db >>= \ready -> if ready then query db else pure none) else pure none

-- | The queries of the store in a directory, each run against its
-- database through the given action, given the directory's canonical
-- spelling, which answers the value it is given when there is no database
-- to ask.  In a store upstream Nix's database also manages the database
-- is never opened (the module header says why), and the store's tree
-- answers instead, once the directories on the way to it pass the check
-- a database's open makes first ('checkStateDirectory').
queriesOf :: StoreDir -> (forall a. StoreDir -> a -> (StoreDB -> IO a) -> IO a) -> StoreQueries IO
queriesOf rawDir withDatabase =
  StoreQueries
    { sqValidPaths = \paths ->
        asked $ \dir upstreamManaged ->
          if upstreamManaged
            then do
              checkStateDirectory (unStoreDir dir </> metaDirName)
              Set.fromList <$> filterM (onDisk dir) (Set.toList paths)
            else withDatabase dir Set.empty (\db -> Set.fromList <$> filterM (isValidPath db) (Set.toList paths)),
      sqReferences = \path ->
        asked $ \dir upstreamManaged ->
          if upstreamManaged
            then pure (Right Set.empty)
            else withDatabase dir (Right Set.empty) (\db -> fmap Set.fromList . traverse (named "reference" dir) <$> queryReferences db path),
      sqValidDerivers = \path ->
        asked $ \dir upstreamManaged ->
          if upstreamManaged
            then pure (Right DeriversUnknown)
            else withDatabase dir (Right (Derivers Set.empty)) (\db -> fmap (Derivers . Set.fromList) . traverse (named "deriver" dir) <$> queryValidDerivers db path)
    }
  where
    asked query = do
      dir <- canonicalStoreDir rawDir
      upstreamManaged <- isJust <$> upstreamManagedRefusal ReplacesUpstreamPaths dir
      query dir upstreamManaged
    onDisk dir path = (/= WalkAbsent) <$> classifyWalkNode (storePathToFilePath dir path)
    named role dir text = maybe (Left ("unparseable " <> role <> " in store DB: " <> text)) Right (parseStorePath dir text)

-- | What a store upstream Nix's database manages, in the directory
-- given, answers for a tree it refuses, for the reason given, to add: the
-- path the add would make ('Nix.Store.sourceTreePath') when the tree at
-- that path serialises to the NAR added, as upstream's @addToStore@
-- returns a valid path it holds, and the refusal otherwise, since nova-nix
-- does not write to that store; a name the path cannot have is refused as
-- the add refuses it.  nova-nix does not read upstream's database, so the
-- tree is what says the store holds the copy: a path upstream registered
-- serialises to the NAR its address was made from, and a planted or
-- partial tree, which does not, is refused rather than read as the copy.
heldSourceTree :: StoreDir -> Text -> Text -> Set StorePath -> NAR.NarEntry -> IO (Either Text StorePath)
heldSourceTree dir reason name refs entry = case sourceTreePath name refs nar of
  Left refusal -> pure (Left refusal)
  Right sp -> (\held -> if held then Right sp else Left reason) <$> treeSerialisesTo dir sp nar
  where
    nar = NAR.serialise entry

-- | Whether the tree at a store path in the store directory given
-- serialises to the NAR given, read under its volume's case hack as the
-- store reads its trees ('ExecBit.serialiseIfReadable'), once the
-- directories on the way pass the check a database's open makes first
-- ('checkStateDirectory'): an absent tree, or one that cannot be read,
-- does not.
treeSerialisesTo :: StoreDir -> StorePath -> ByteString -> IO Bool
treeSerialisesTo rawDir sp nar = do
  dir <- canonicalStoreDir rawDir
  checkStateDirectory (unStoreDir dir </> metaDirName)
  let path = storePathToFilePath dir sp
  present <- (/= WalkAbsent) <$> classifyWalkNode path
  if not present
    then pure False
    else do
      sensitivity <- probeCaseSensitivity (unStoreDir dir)
      (== Just nar) . fmap NAR.serialise <$> ExecBit.serialiseIfReadable (volumeCaseHack sensitivity) path

-- | Whether an evaluation made nothing to add: no source, tree or
-- derivation.
nothingToAdd :: EvalObjects -> Bool
nothingToAdd objects = Map.null (eoSources objects) && Map.null (eoStoreWrites objects) && Map.null (eoDerivations objects)

-- | An add of objects answered, a source whose tree cannot be read
-- ('NAR.NarWalkError') being the failed access's words rather than an
-- exception, as a store reached through a daemon answers it.  What was
-- added before it stays added.  Any other failure of the add still
-- throws.
unreadableRefused :: IO (Either Text ()) -> IO (Either Text ())
unreadableRefused add = add `catch` (\err -> pure (Left (T.pack (displayException (err :: NAR.NarWalkError)))))

-- | Add an evaluation's objects to an open store, references first: the
-- copies of path values, which reference nothing, then the trees and the
-- derivations together, which can reference each other
-- ('writeEvalClosure').  The derivations are read before anything is
-- written, and one that does not read ('readRecordedDerivations') refuses
-- the whole add.
addEvalObjects :: Store -> EvalObjects -> IO (Either Text ())
addEvalObjects store objects = for (readRecordedDerivations (eoDerivations objects)) $ \derivations -> do
  materializeEvalSources store (eoSources objects)
  writeEvalClosure store (eoStoreWrites objects) derivations

-- ---------------------------------------------------------------------------
-- Opening on first use
-- ---------------------------------------------------------------------------

-- | Where a resource opened on first use stands.
data Opening r = Unopened | Opened !r | Closed

-- | Run an action with a resource opened on first use.  The action is
-- given an action that opens the resource the first time it runs and
-- answers the same one after.  When the action ends, by returning or by
-- an exception, the resource is closed once if it was opened, and a use
-- after that fails with an illegal-operation 'IOError', as a closed
-- handle's does.  The opening runs with asynchronous exceptions masked,
-- as 'bracket' runs its acquisition, so a resource that opens is closed.
withOpenedOnFirstUse :: IO r -> (r -> IO ()) -> (IO r -> IO a) -> IO a
withOpenedOnFirstUse open close action = bracket (newMVar Unopened) release (action . use)
  where
    use opening = modifyMVarMasked opening $ \case
      Unopened -> (\resource -> (Opened resource, resource)) <$> open
      Opened resource -> pure (Opened resource, resource)
      Closed -> ioError (ioeSetErrorString (mkIOError illegalOperationErrorType "withOpenedOnFirstUse" Nothing Nothing) "used after it was closed")
    release opening =
      swapMVar opening Closed >>= \case
        Opened resource -> close resource
        _ -> pure ()
