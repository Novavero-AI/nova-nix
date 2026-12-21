{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Paths a store takes from elsewhere: a NAR with what its path claims of
-- itself ('importNar'), a dump made into the path its content address
-- makes ('beginDumpAdd'), or a text with the references it names
-- ('addTextToStore'), each held to upstream's checks before it becomes
-- valid, and refused in upstream's words.  A file system object is read
-- first for the path its content address makes ('readSourceAdd'), as
-- upstream reads one it adds that way, and then imported as its NAR
-- ('importSourceAdd'), or sent to a daemon as one.
--
-- A NAR is taken when one of the caller's keys signed its path's info, or
-- when its content address and references make exactly its path, which
-- its bytes then have to reproduce.  Its hash and size are held to the
-- bytes that arrive.  A derivation that any of these routes takes is
-- read as a store reads one ('Nix.Derivation.readStoredDerivation'),
-- which holds a fixed output to the path its content address makes, and is
-- taken only when its outputs make a kind of derivation, each
-- input-addressed output is the path its inputs make, and each output's
-- environment variable names its path ('checkDerivationOutputs'); one
-- that reads but is not is refused under the line of context that names
-- it, which a refusal carries ("Nix.Store.Refusal").  The other routes
-- that register a derivation, such as 'Nix.Store.writeDrv', reach the
-- database's registration, which reads it the same way and makes none of
-- those checks.
--
-- A NAR and a dump arrive a chunk at a time, each step taking the next
-- chunk, so a daemon can feed them as its client sends them.  What they
-- write goes to a staging directory in the store until it has been
-- checked, and is moved to its path under the path's lock, so giving
-- one up never touches a store path.
module Nix.Store.Import
  ( -- * Importing a NAR
    AdmittedNar,
    admitNar,
    NarImportStart (..),
    NarImport,
    beginNarImport,
    NarImportStep (..),
    feedNarImport,
    endNarImport,
    abandonNarImport,
    importNar,

    -- * Adding a dump
    DumpAdd,
    beginDumpAdd,
    feedDumpAdd,
    EndedDump,
    endDumpAdd,
    endedDumpPath,
    placeDump,
    abandonDumpAdd,

    -- * Adding a text
    addTextToStore,

    -- * Adding a file system object
    SourceMethod (..),
    parseSourceMethod,
    SourceRead (..),
    SourceAdd,
    readSourceAdd,
    sourceAddPath,
    sourceAddInfo,
    withSourceAddNar,
    importSourceAdd,

    -- * The checks
    checkDerivationOutputs,

    -- * Writing a path (exposed for testing)
    replacePath,
  )
where

import Control.Exception (IOException, catch, displayException, finally, mask, onException, try, tryJust)
import Control.Monad (join, unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (StateT, evalStateT, gets, modify')
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.SQLite.Simple (SQLError)
import Nix.Daemon.Protocol (ContentAddress, ContentAddressMethod (..), NarHash, UnkeyedValidPathInfo (..), ValidPathInfo (..), contentAddressFromParts, narHashDigest, narHashFinalize, renderSignature)
import Nix.Derivation (Derivation (..), DerivationOutput (..), DerivationType (..), derivationType, drvExtension, drvFileDerivation, fixedOutputModulo, inputAddressed, inputAddressedModulo, readStoredDerivation)
import Nix.Eval.SourceError (openingFileMessage)
import Nix.ExperimentalFeature (gitHashingFeature, noFeatures)
import Nix.Hash (FileIngestionMethod (..), IncrementalHash, bytesToHexText, fixedOutputReferences, hashAlgoRefusal, hashFinalizeBytes, hashInitWithAlgo, hashUpdateChunk, makeFixedOutputPathWithReferences, makeTextPath, sha256Algo, sha256Digest)
import Nix.Logger (Level (..), Logger, logTextAt)
import Nix.Refusal (Refusal (..), refusalText)
import Nix.Store (AddressedPath (..), ArchiveEnd (..), NarFed (..), NarFeed, NarLinks, NarStreamFailure (..), NarUnpackSink, PathRegistration (..), RegistrationTime (..), SignatureRequirement (..), Store (..), Ultimate (..), UpstreamHazard (..), abortNarUnpack, addressMakesPath, addressRegistrable, canonicalizeMetadata, checkNarClaim, closeNarUnpack, createStagingDirectory, endNar, feedNar, fingerprintNarInfo, isValid, moveNarUnpack, moveOutput, narParseRefusal, newNarUnpackSink, notContentAddressed, registerPath, registrationFor, startNarFeed, upstreamManagedRefusal, volumeCaseHack, withPathLock)
import Nix.Store.Exclusive (openNewBinaryFile)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Optimise (notYetValid, optimiseAdded, registerAdded)
import Nix.Store.Path (StoreDir (..), StorePath (spName), badStorePathText, defaultStoreDir, storePathToFilePath, storePathToText)
import Nix.Store.Refusal (StoreRefusal, refusedWhile, untracedRefusal)
import Nix.Store.Tree (clearTree, removeTemporary, removeTree, writeNewFile)
import Nix.Substituter (checkContentAddress)
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.NAR.Stream as Stream
import qualified NovaCache.Signing as Signing
import qualified System.Directory as Dir
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode), hClose, withBinaryFile)
import System.IO.Error (ioeGetErrorString, isUserError)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- Importing a NAR
-- ---------------------------------------------------------------------------

-- | A path admitted to be imported from its NAR: the store, what the path
-- claims of itself, and the NAR hash it claims.
data AdmittedNar = AdmittedNar !Store !PathRegistration !Hash.NixHash

-- | Admit a path to be imported from its NAR, given what it claims of
-- itself as a registration: its NAR hash and size, its references and
-- deriver, its content address, its signatures and whether it is
-- ultimately trusted.  Nothing is read yet.  Where signatures are
-- required, the path's signatures are counted as upstream's store counts
-- them for one it is handed a NAR for: a path whose stated address makes
-- it needs none; an address that makes another path is warned of, as
-- upstream warns each time it tests one ('notContentAddressed'), and the
-- path needs a signature; an address that makes no path is refused
-- ('MakesNoPath'); and a path neither content-addressed nor signed by one
-- of the keys is refused.  A store
-- upstream Nix's database may also manage is refused
-- ("Nix.Store.Upstream").
admitNar :: Store -> SignatureRequirement -> PathRegistration -> IO (Either StoreRefusal AdmittedNar)
admitNar store requirement claim = runExceptT . untraced $ do
  narHash <- liftEither (claimedNarHash claim)
  case requirement of
    SignaturesNotRequired -> pure ()
    RequireSignature keys -> case addressMakesPath sp (prReferences claim) <$> prContentAddress claim of
      Just MakesItsPath -> pure ()
      Just (MakesNoPath refusal) -> throwError refusal
      Just MakesAnotherPath -> liftIO (logTextAt (stLogger store) LevelError (notContentAddressed sp)) >> signedOrRefused keys narHash
      Nothing -> signedOrRefused keys narHash
  refusal <- liftIO (upstreamManagedRefusal ReplacesUpstreamPaths (stDir store))
  traverse_ throwError refusal
  pure (AdmittedNar store claim narHash)
  where
    sp = prPath claim
    signedOrRefused :: [Signing.PublicKey] -> Hash.NixHash -> ExceptT Text IO ()
    signedOrRefused keys narHash =
      unless (signedByOneOf keys claim narHash) $
        throwError ("cannot add path '" <> storePathToText defaultStoreDir sp <> "' because it lacks a signature by a trusted key")

-- | How an import begins.
data NarImportStart
  = -- | The path is valid already, so its NAR is not read.
    NarAlreadyValid
  | -- | Its NAR is to be read.
    NarImportBegun !NarImport

-- | A NAR being imported: the path admitted, when its staging directory
-- is removed, the staging directory its tree is unpacked in, and the
-- archive read so far.
data NarImport = NarImport !AdmittedNar !StagingRemoval !Staging !NarUnpackSink !NarFeed

-- | When an import whose NAR has checked out removes its staging
-- directory.
data StagingRemoval
  = -- | Before the path is registered, a failure to remove it failing the
    -- import, as upstream removes the directory of a NAR it is handed.
    RemovedBeforeRegistering
  | -- | Once the path is registered, a failure reported and ignored, as
    -- upstream removes the directory of what it adds from the file system.
    RemovedInCleanup

-- | Begin importing an admitted path.  One already valid is left as it is.
-- For another, a staging directory is made in the store, where the NAR is
-- unpacked as it arrives ('feedNarImport'), so nothing is written at the
-- path until the archive has been held to the claim.  The import begun
-- holds that directory until it ends or is given up
-- ('abandonNarImport'), so a caller begins it with asynchronous
-- exceptions masked, as 'importNar' does.
beginNarImport :: AdmittedNar -> IO NarImportStart
beginNarImport = beginNarImportWith RemovedBeforeRegistering

-- | 'beginNarImport', with when the staging directory is removed.
beginNarImportWith :: StagingRemoval -> AdmittedNar -> IO NarImportStart
beginNarImportWith removal admitted@(AdmittedNar store claim _) = do
  valid <- isValid store (prPath claim)
  if valid
    then pure NarAlreadyValid
    else do
      staging <- createStaging (stDir store)
      sink <- newNarUnpackSink (stCaseSensitivity store) (stagedTree staging) `onException` removeStaging (stLogger store) staging
      pure (NarImportBegun (NarImport admitted removal staging sink (startNarFeed AtRootClose)))

-- | What feeding an import a chunk comes to.
data NarImportStep
  = -- | Its archive goes on, and is fed next here.
    NarImportGoesOn !NarImport
  | -- | The path is valid: registered from the archive, or by another
    -- writer while the archive was read.
    NarImported

-- | Feed an import the next chunk of its NAR.  The archive is unpacked up
-- to its root node's close, and the bytes of the chunk past that close
-- are not the archive's: upstream's daemon reads an imported NAR the same
-- way and leaves what follows it to the stream it came on, which drains
-- the rest of a frame or skips to the claimed size.  Once the archive
-- ends ('settleNar'), or is refused, the staging directory is gone; an
-- exception removes it too.
feedNarImport :: NarImport -> BS.ByteString -> IO (Either StoreRefusal NarImportStep)
feedNarImport begun@(NarImport admitted@(AdmittedNar store _ _) removal staging sink feed) chunk =
  stepped `onException` abandonNarImport begun
  where
    stepped =
      feedNar sink feed chunk >>= \case
        Left failure -> Left (untracedRefusal (streamFailure failure)) <$ removeStaging (stLogger store) staging
        Right (NarGoesOn next) -> pure (Right (NarImportGoesOn (NarImport admitted removal staging sink next)))
        Right (NarEnded digest size _) -> (NarImported <$) <$> (settleNar admitted removal staging sink digest size `finally` removeStaging (stLogger store) staging)

-- | Tell an import that its NAR's bytes ended: an archive that had not
-- ended by then is refused as the truncated archive it is.  The staging
-- directory is gone after, however it ends.
endNarImport :: NarImport -> IO (Either StoreRefusal ())
endNarImport begun@(NarImport admitted@(AdmittedNar store _ _) removal staging sink feed) =
  ended `onException` abandonNarImport begun
  where
    ended =
      endNar sink feed >>= \case
        Left failure -> Left (untracedRefusal (streamFailure failure)) <$ removeStaging (stLogger store) staging
        Right (digest, size) -> settleNar admitted removal staging sink digest size `finally` removeStaging (stLogger store) staging

-- | Give up an import, removing what it unpacked.  It releases what the
-- import held from its beginning, the same at every step, and never
-- touches the path itself, so it may be called on the import as it began,
-- and after the import has ended.
abandonNarImport :: NarImport -> IO ()
abandonNarImport (NarImport (AdmittedNar store _ _) _ staging sink _) = abortNarUnpack sink >> removeStaging (stLogger store) staging

-- | Make a path valid from its archive, read and unpacked in a staging
-- directory: the archive's hash and size, over the bytes read to its root
-- node's close, are held to the claim, and then, under the path's lock
-- and with the path still not valid, the tree is moved to the path, the
-- links it records made there, its metadata made canonical, and the tree
-- as it lies there held to the hash, the tree to the address it states,
-- the address to the path, and a derivation to its outputs.  A refusal
-- removes the tree.  What passes is registered as the claim states it,
-- its staging directory, empty by then, removed first where the import
-- removes it before registering ('removeStagingOrThrow').
settleNar :: AdmittedNar -> StagingRemoval -> Staging -> NarUnpackSink -> Hash.NixHash -> Int -> IO (Either StoreRefusal ())
settleNar (AdmittedNar store claim narHash) removal staging sink digest size = runExceptT $ do
  heldToClaim digest
  links <- untraced (ExceptT (closeNarUnpack sink))
  ExceptT $ placeStaged store sp staging (Just links) $ \dest -> do
    liftIO (canonicalizeMetadata dest)
    onDisk <- liftIO (ExecBit.narHashOfPath caseHack dest)
    heldToClaim onDisk
    for_ (prContentAddress claim) (untraced . ExceptT . checkContentAddress caseHack defaultStoreDir sp dest)
    case removal of
      RemovedBeforeRegistering -> liftIO (removeStagingOrThrow staging)
      RemovedInCleanup -> pure ()
    ExceptT (registrable store claim)
    untraced (ExceptT (registered store claim))
  where
    sp = prPath claim
    caseHack = volumeCaseHack (stCaseSensitivity store)
    heldToClaim got = untraced (liftEither (checkNarClaim (storePathToText defaultStoreDir sp) narHash (toInteger (prNarSize claim)) got (toInteger size)))

-- | Import a path from its NAR, pulled from a chunk source, as upstream's
-- local store adds a path it is handed a NAR for: the path is admitted
-- ('admitNar'), a path already valid is left as it is with the source not
-- read, and otherwise the NAR is read up to its root node's close
-- ('feedNarImport') and the path made valid from it ('settleNar').  No
-- chunk is pulled after that close, so a caller that needs the bytes of
-- the last chunk past it gives a source that ends where they begin.  The
-- import is given up on an exception from its beginning on.
importNar :: Store -> SignatureRequirement -> PathRegistration -> IO BS.ByteString -> IO (Either StoreRefusal ())
importNar = importNarWith RemovedBeforeRegistering

-- | 'importNar', with when the staging directory is removed.
importNarWith :: StagingRemoval -> Store -> SignatureRequirement -> PathRegistration -> IO BS.ByteString -> IO (Either StoreRefusal ())
importNarWith removal store requirement claim source = runExceptT $ do
  admitted <- ExceptT (admitNar store requirement claim)
  ExceptT $ mask $ \restore ->
    beginNarImportWith removal admitted >>= \case
      NarAlreadyValid -> pure (Right ())
      NarImportBegun begun -> restore (pumped begun) `onException` abandonNarImport begun
  where
    pumped begun =
      source >>= feedNarImport begun >>= \case
        Left reason -> pure (Left reason)
        Right (NarImportGoesOn next) -> pumped next
        Right NarImported -> pure (Right ())

-- | What a refused archive is refused with: the store's reason, or the
-- parser's, under no words of its own, as upstream's import and addition
-- refuse an archive with its parser's error alone.
streamFailure :: NarStreamFailure -> Text
streamFailure failure = case failure of
  NarStreamRefused reason -> reason
  NarStreamMalformed err -> narParseRefusal "" err

-- | A step whose refusal carries no line of context.
untraced :: (Functor m) => ExceptT Text m a -> ExceptT StoreRefusal m a
untraced = withExceptT untracedRefusal

-- ---------------------------------------------------------------------------
-- Adding a dump
-- ---------------------------------------------------------------------------

-- | A dump being added as the path its content address makes: what the
-- path is made from, the staging directory its contents are written in,
-- how its bytes are being taken, and their hash so far under the
-- address's algorithm.
data DumpAdd = DumpAdd
  { daStore :: !Store,
    daName :: !Text,
    daMethod :: !ContentAddressMethod,
    daAlgo :: !Text,
    daReferences :: !(Set StorePath),
    daStaging :: !Staging,
    daReading :: !DumpReading,
    daHash :: !IncrementalHash
  }

-- | How a dump's bytes are being taken.
data DumpReading
  = -- | A NAR, unpacked as it arrives.
    ReadingArchive !NarUnpackSink !NarFeed
  | -- | A NAR whose root node has closed, with its SHA-256; no byte may
    -- follow.
    ArchiveRead !NarUnpackSink !Hash.NixHash
  | -- | A file's contents, written as they arrive.
    ReadingFile !Handle

-- | Begin adding a dump, given the name, the method and the algorithm of
-- the content address its path is made from, and the paths it refers to,
-- as upstream's store adds a dump a client sends: a NAR for the
-- recursive method, and a file's contents for the flat and text methods.
-- What the address cannot make is refused before anything is read
-- ('addressAdmits').  A store upstream Nix's database may also manage is
-- refused too ("Nix.Store.Upstream").  Otherwise a staging directory is
-- made in the store, where the dump is written as it arrives
-- ('feedDumpAdd').  The add begun holds that directory until it ends or
-- is given up ('abandonDumpAdd'), so a caller begins it with asynchronous
-- exceptions masked.  The store holds no configuration, so an algorithm
-- that needs an experimental feature is refused as it is with every
-- feature off.
beginDumpAdd :: Store -> Text -> ContentAddressMethod -> Text -> Set StorePath -> IO (Either StoreRefusal DumpAdd)
beginDumpAdd store name method algo refs = runExceptT . untraced $ do
  hashing <- maybe (throwError (refusalText noFeatures (hashAlgoRefusal algo))) pure (hashInitWithAlgo algo)
  liftEither (addressAdmits name method algo refs)
  refusal <- liftIO (upstreamManagedRefusal ReplacesUpstreamPaths (stDir store))
  traverse_ throwError refusal
  liftIO $ do
    staging <- createStaging (stDir store)
    reading <- startReading staging `onException` removeStaging (stLogger store) staging
    pure (DumpAdd store name method algo refs staging reading hashing)
  where
    startReading staging = case method of
      FixedMethod NarIngestion -> (\sink -> ReadingArchive sink (startNarFeed AtRootClose)) <$> newNarUnpackSink (stCaseSensitivity store) (stagedTree staging)
      FixedMethod FlatIngestion -> ReadingFile <$> (OP.encodeFS (stagedTree staging) >>= openNewBinaryFile)
      TextMethod -> ReadingFile <$> (OP.encodeFS (stagedTree staging) >>= openNewBinaryFile)

-- | Whether a content address can make a path with these references, or
-- why not.  Only a NAR's SHA-256 address may come with references, as
-- upstream makes a path from an address, and the others are refused in
-- its words ('fixedOutputReferences').  A text's path is made from its
-- SHA-256 alone, and upstream has no words for another algorithm: its
-- store stops on an assertion.
addressAdmits :: Text -> ContentAddressMethod -> Text -> Set StorePath -> Either Text ()
addressAdmits name method algo refs = case method of
  TextMethod
    | algo /= sha256Algo -> Left ("cannot add '" <> name <> "' as a text hashed with " <> algo <> ": a text's content address is its " <> sha256Algo <> " hash")
  FixedMethod ingestion -> fixedOutputReferences name algo ingestion refs
  _ -> Right ()

-- | Write the next chunk of a dump, an empty chunk writing nothing: the
-- dump's end is 'endDumpAdd'.  A NAR is unpacked up to its root node's
-- close, and a byte after that close is refused, as a dump is all
-- archive.  Once a chunk is refused the staging directory is gone; an
-- exception removes it too.
feedDumpAdd :: DumpAdd -> BS.ByteString -> IO (Either StoreRefusal DumpAdd)
feedDumpAdd add chunk
  | BS.null chunk = pure (Right add)
  | otherwise = (fmap (\reading -> add {daReading = reading, daHash = hashUpdateChunk (daHash add) chunk}) <$> taken) `onException` abandonDumpAdd add
  where
    taken = case daReading add of
      ReadingArchive sink feed ->
        feedNar sink feed chunk >>= \case
          Left failure -> Left (untracedRefusal (streamFailure failure)) <$ removeStaging (stLogger (daStore add)) (daStaging add)
          Right (NarGoesOn next) -> pure (Right (ReadingArchive sink next))
          Right (NarEnded digest _ after)
            | BS.null after -> pure (Right (ArchiveRead sink digest))
            | otherwise -> trailing
      ArchiveRead {} -> trailing
      ReadingFile handle -> Right (ReadingFile handle) <$ BS.hPut handle chunk
    trailing = Left (untracedRefusal trailingBytesRefusal) <$ abandonDumpAdd add

-- | The refusal of a dump that goes on past its archive's end, in the
-- words nova-cache's parser refuses an archive's trailing bytes with.
trailingBytesRefusal :: Text
trailingBytesRefusal = "trailing bytes after NAR root node"

-- | A dump read to its end: the add, the path its address makes, the
-- address, and for a NAR what was read of it.
data EndedDump = EndedDump !DumpAdd !StorePath !ContentAddress !(Maybe ReadArchive)

-- | A dump's archive as it was read: its SHA-256, and the links it
-- records, which are made once its tree lies at its path.
data ReadArchive = ReadArchive !Hash.NixHash !NarLinks

-- | The path an ended dump's address makes.
endedDumpPath :: EndedDump -> StorePath
endedDumpPath (EndedDump _ sp _ _) = sp

-- | End a dump: a NAR must have ended with its bytes, every node of it
-- closed, and a file is closed.  The path its address makes is worked
-- out from its hash, a name the store cannot hold refused in upstream's
-- words.  A refusal or an exception removes the staging directory.
endDumpAdd :: DumpAdd -> IO (Either StoreRefusal EndedDump)
endDumpAdd add = (runExceptT (untraced ending) >>= either (\refusal -> Left refusal <$ abandonDumpAdd add) (pure . Right)) `onException` abandonDumpAdd add
  where
    ending = do
      archive <- case daReading add of
        ReadingArchive sink feed -> do
          (digest, _) <- withExceptT streamFailure (ExceptT (endNar sink feed))
          Just . ReadArchive digest <$> ExceptT (closeNarUnpack sink)
        ArchiveRead sink digest -> Just . ReadArchive digest <$> ExceptT (closeNarUnpack sink)
        ReadingFile handle -> Nothing <$ liftIO (hClose handle)
      let digest = hashFinalizeBytes (daHash add)
      sp <- liftEither (dumpPath add digest)
      address <- maybe (throwError (refusalText noFeatures (hashAlgoRefusal (daAlgo add)))) pure (contentAddressFromParts (daMethod add) (daAlgo add) digest)
      pure (EndedDump add sp address archive)

-- | The path a dump's address makes, given the dump's hash
-- ('addressedPath').
dumpPath :: DumpAdd -> BS.ByteString -> Either Text StorePath
dumpPath add = addressedPath (daName add) (daMethod add) (daAlgo add) (daReferences add)

-- | The path a content address makes, given the name, the method and the
-- algorithm, the paths it refers to and the hash, as upstream makes the
-- path of a content-addressed object, or upstream's refusal of the name.
addressedPath :: Text -> ContentAddressMethod -> Text -> Set StorePath -> BS.ByteString -> Either Text StorePath
addressedPath name method algo refs digest = case method of
  TextMethod -> first badStorePathText (makeTextPath name digest (Set.toAscList refs))
  FixedMethod ingestion -> makeFixedOutputPathWithReferences name algo ingestion digest refs

-- | Make an ended dump's path valid, under the path's lock, unless it is
-- valid by then: the contents are moved to the path, the links a NAR
-- records made there, their metadata made canonical, and the path
-- registered with its NAR hash and size, the references given and its
-- content address, as upstream registers a dump it adds.  A NAR is held
-- to the hash it was read with once it lies at the path, since the
-- volume decides the final spelling of every name, and a derivation to
-- its outputs; a refusal removes it.  The staging directory is gone
-- after, however it ends.
placeDump :: EndedDump -> IO (Either StoreRefusal ())
placeDump (EndedDump add sp address archive) =
  placeStaged store sp (daStaging add) ((\(ReadArchive _ links) -> links) <$> archive) settle `finally` removeStaging (stLogger store) (daStaging add)
  where
    store = daStore add
    settle dest = do
      liftIO (canonicalizeMetadata dest)
      (narHash, narSize) <- liftIO (narOfPath (volumeCaseHack (stCaseSensitivity store)) dest)
      for_ archive $ \(ReadArchive digest _) ->
        unless (narHash == digest) $
          throwError (untracedRefusal (storePathToText defaultStoreDir sp <> ": the unpacked tree does not serialise to the NAR it was unpacked from"))
      let registration = PathRegistration sp (Hash.formatNixHash narHash) narSize Nothing (Set.toAscList (daReferences add)) NotUltimate Set.empty (Just address) RegisteredNow
      ExceptT (registrable store registration)
      untraced (ExceptT (registered store registration))

-- | Give up adding a dump, removing what was written of it.  It releases
-- what the add held from its beginning, the same at every step, so it may
-- be called on the add as it began, and after the add has ended.
abandonDumpAdd :: DumpAdd -> IO ()
abandonDumpAdd add = closeReading (daReading add) >> removeStaging (stLogger (daStore add)) (daStaging add)
  where
    closeReading = \case
      ReadingArchive sink _ -> abortNarUnpack sink
      ArchiveRead sink _ -> abortNarUnpack sink
      -- The file is about to be removed, so a failure to flush what was
      -- written to it is no failure of the add; closing is what lets
      -- Windows remove it.
      ReadingFile handle -> hClose handle `catch` \(_ :: IOException) -> pure ()

-- | The SHA-256 and size of a path's NAR, read as it streams.
narOfPath :: NAR.CaseHack -> FilePath -> IO (Hash.NixHash, Int)
narOfPath caseHack path = ExecBit.withNarSource caseHack path (absorb Hash.hashInit 0)
  where
    absorb !hashing !size pull = do
      chunk <- pull
      if BS.null chunk
        then pure (Hash.hashFinalize hashing, size)
        else absorb (Hash.hashUpdate hashing chunk) (size + BS.length chunk) pull

-- ---------------------------------------------------------------------------
-- Staging
-- ---------------------------------------------------------------------------

-- | A directory in the store that a path's contents are written in before
-- they are moved to the path ('stagedTree'), so a path is never seen
-- half written and what a refusal leaves is not at a store path.  Its
-- name, upstream's prefix for its own and a random number, is no store
-- path's, so a collection sweeps one a stopped process left.  It holds
-- whether it is still to be removed, which one removal alone takes, so a
-- failure to remove it is reported once however many of the steps it
-- passes through give it up.
data Staging = Staging !FilePath !(IORef Bool)

-- | Make a staging directory in the store, open to the user nova-nix
-- runs as alone, under a name nothing else has.
createStaging :: StoreDir -> IO Staging
createStaging dir = Staging <$> createStagingDirectory dir <*> newIORef True

-- | Where in a staging directory the contents are written.
stagedTree :: Staging -> FilePath
stagedTree (Staging dir _) = dir </> "x"

-- | Remove a staging directory and what is left in it, unless a removal
-- has taken it already, a failure to remove it reported and ignored
-- ('removeTemporary'), so a refusal or a failure keeps its own words and a
-- dump's path made valid is the outcome.
removeStaging :: Logger -> Staging -> IO ()
removeStaging logger (Staging dir due) = takingStaging due (removeTemporary logger dir)

-- | Remove a staging directory whose contents have gone to their path,
-- unless a removal has taken it already.  A failure to remove it is the
-- caller's, as upstream fails an import whose staging directory it cannot
-- remove before it registers the path, and leaves the directory to
-- 'removeStaging', which reports it as upstream's cleanup does.
removeStagingOrThrow :: Staging -> IO ()
removeStagingOrThrow (Staging dir due) = takingStaging due (removeTree dir)

-- | Run a removal of a staging directory unless one has taken it already,
-- and leave the directory to the next where this one throws or is
-- interrupted, at any moment from its taking it on.
takingStaging :: IORef Bool -> IO () -> IO ()
takingStaging due removal = mask $ \restore -> do
  taken <- atomicModifyIORef' due (False,)
  when taken (restore removal `onException` atomicWriteIORef due True)

-- | Move staged contents to their path and register them there, under the
-- path's lock: a path valid by then is left as it is, and otherwise the
-- contents are moved to the path, with the links an archive they were
-- unpacked from records made there ('moveNarUnpack'), and the path given
-- to the registration ('replacePath').
placeStaged :: Store -> StorePath -> Staging -> Maybe NarLinks -> (FilePath -> ExceptT StoreRefusal IO ()) -> IO (Either StoreRefusal ())
placeStaged store sp staging archived register =
  withPathLock (stLogger store) (stDir store) sp $ \_ -> do
    valid <- isValid store sp
    if valid then pure (Right ()) else replacePath store sp (moved >> register dest)
  where
    dest = storePathToFilePath (stDir store) sp
    moved = case archived of
      Nothing -> liftIO (moveOutput (stagedTree staging) dest)
      Just links -> untraced (ExceptT (moveNarUnpack (stagedTree staging) dest links))

-- | Run a write of a path that registers it, the caller holding the
-- path's lock, leaving what it wrote only where the path ends valid: what
-- was at the path is cleared first, and cleared again on a refusal, or on
-- an exception unless the path is valid by then.  An asynchronous
-- exception that arrives while the registration commits is raised once it
-- has committed, as the database's transaction masks its commit, so the
-- path is valid and its tree stays.  Where its validity cannot be read
-- the tree stays too: a tree at a path that is not valid is garbage a
-- collection removes, and one removed from a valid path is a store that
-- no longer holds what its database says.
replacePath :: Store -> StorePath -> ExceptT refusal IO () -> IO (Either refusal ())
replacePath store sp write = do
  clearTree (stLogger store) dest
  outcome <- runExceptT write `onException` clearUnlessValid
  either (\reason -> Left reason <$ removeTree dest) (pure . Right) outcome
  where
    dest = storePathToFilePath (stDir store) sp
    clearUnlessValid =
      try (isValid store sp) >>= \case
        Right False -> removeTree dest
        Right True -> pure ()
        Left (_ :: SQLError) -> pure ()

-- | Register a path, refused in upstream's words where the database
-- refuses it: a reference that is not valid, or a derivation that does
-- not parse, which it raises as a user error.  A path the registration
-- adds is optimised once it is registered, where the store optimises what
-- it adds ('optimiseAdded').
registered :: Store -> PathRegistration -> IO (Either Text ())
registered store registration = do
  added <- notYetValid store [registration]
  outcome <- tryJust refusal (registerPath (stDB store) registration)
  outcome <$ traverse_ (const (optimiseAdded store added)) outcome
  where
    refusal err
      | isUserError err = Just (T.pack (ioeGetErrorString err))
      | otherwise = Nothing

-- | The NAR hash a claim states, which must be a SHA-256 hash in the
-- store's spelling.
claimedNarHash :: PathRegistration -> Either Text Hash.NixHash
claimedNarHash claim =
  either (const (Left ("cannot add path '" <> storePathToText defaultStoreDir (prPath claim) <> "': its NAR hash '" <> prNarHash claim <> "' is not a SHA-256 hash in nix-base32"))) Right (Hash.parseNixHash (prNarHash claim))

-- | Whether one of the keys given verifies one of a claim's signatures
-- over its fingerprint, given the NAR hash it claims.
signedByOneOf :: [Signing.PublicKey] -> PathRegistration -> Hash.NixHash -> Bool
signedByOneOf keys claim narHash =
  any (\sig -> any (\key -> either (const False) (Signing.verify key fingerprinted) (TE.decodeUtf8' (renderSignature sig))) keys) (Set.toList (prSignatures claim))
  where
    fingerprinted = fingerprintNarInfo (prPath claim) (Hash.formatNixHash narHash) (prNarSize claim) (prReferences claim)

-- | Whether a claim may be registered as it lies on disk: its content
-- address, if it states one, makes its path ('addressRegistrable'), and a
-- derivation's outputs are the paths its inputs make.
registrable :: Store -> PathRegistration -> IO (Either StoreRefusal ())
registrable store claim = runExceptT $ do
  for_ (prContentAddress claim) (untraced . ExceptT . addressRegistrable (stLogger store) sp (prReferences claim))
  when (isDerivation sp) $
    untraced (ExceptT (readDerivationFile (stDir store) sp)) >>= ExceptT . checkDerivationOutputs (stDir store) sp
  where
    sp = prPath claim

-- ---------------------------------------------------------------------------
-- Adding a text
-- ---------------------------------------------------------------------------

-- | Add a text, with the store paths it references, as the path its
-- SHA-256 and its name make, and answer the path, as upstream adds a
-- text, which is how a client writes a @.drv@.  A valid path is
-- passed over.  Otherwise, under the path's lock, the text is written at
-- the path, its metadata made canonical, a derivation held to its outputs
-- ('checkDerivationOutputs'), and it is registered with its text address; a
-- refusal removes it.  The references must be valid.  A store upstream
-- Nix's database may also manage is refused before anything is written
-- ("Nix.Store.Upstream").
addTextToStore :: Store -> Text -> BS.ByteString -> [StorePath] -> IO (Either StoreRefusal StorePath)
addTextToStore store name contents refs = runExceptT $ do
  sp <- untraced (liftEither (first badStorePathText (makeTextPath name digest refs)))
  refusal <- liftIO (upstreamManagedRefusal ReplacesUpstreamPaths (stDir store))
  traverse_ (throwError . untracedRefusal) refusal
  let dest = storePathToFilePath (stDir store) sp
  ExceptT $ withPathLock (stLogger store) (stDir store) sp $ \_ -> do
    valid <- isValid store sp
    if valid
      then pure (Right ())
      else replacePath store sp $ do
        liftIO (writeNewFile dest contents)
        liftIO (canonicalizeMetadata dest)
        when (isDerivation sp) (ExceptT (checkDerivationOutputs (stDir store) sp contents))
        reg <- liftIO (registrationFor store sp Nothing refs)
        liftIO (registerAdded store [reg {prContentAddress = contentAddressFromParts TextMethod sha256Algo digest}])
  pure sp
  where
    digest = sha256Digest contents

-- ---------------------------------------------------------------------------
-- Adding a file system object
-- ---------------------------------------------------------------------------

-- | A file system object read to be added to a store as the path its
-- content address makes: where it is and the case hack its archive is read
-- under, the path, the address, and the hash and size of its NAR, to which
-- a store holds the archive it is sent.  Only 'readSourceAdd' makes one,
-- so the path is the one the address makes.
data SourceAdd = SourceAdd
  { saSource :: !FilePath,
    saCaseHack :: !NAR.CaseHack,
    saPath :: !StorePath,
    saAddress :: !ContentAddress,
    saNarHash :: !NarHash,
    saNarSize :: !Int
  }
  deriving (Eq, Show)

-- | The method an object read for an add is addressed by: a content
-- address's method, or git's hash of the object, which upstream addresses
-- an object by only under an experimental feature, and nova-nix does not
-- implement.
data SourceMethod
  = -- | A content address's method.
    AddressedBy !ContentAddressMethod
  | -- | Git's hash of the object.
    GitAddressed
  deriving (Eq, Show)

-- | The method a name names, as upstream reads the name of one: @nar@,
-- @flat@, @text@ and @git@, any other name refused in upstream's words.
-- Upstream reads @git@ whatever its experimental features are, and needs
-- the feature only where it makes the path ('readSourceAdd').
parseSourceMethod :: Text -> Either Refusal SourceMethod
parseSourceMethod = \case
  "nar" -> Right (AddressedBy (FixedMethod NarIngestion))
  "flat" -> Right (AddressedBy (FixedMethod FlatIngestion))
  "text" -> Right (AddressedBy TextMethod)
  "git" -> Right GitAddressed
  other -> Left (Stated ("Unknown file ingestion method '" <> other <> "', expect `flat`, `nar`, or `git`"))

-- | What the root of an object is.
data SourceRoot = RootFile | RootDirectory | RootSymlink

-- | What an object is read for: to be added, as upstream reads an object
-- it adds, its archive parsed as it is made, so an archive the parser
-- refuses is refused; or only for the path its address makes, which a
-- dry run prints with nothing added, as upstream's dry run reads it,
-- hashing the archive without parsing it.
data SourceRead = ReadToAdd | ReadForPath
  deriving (Eq, Show)

-- | Read the file system object at a path for what it is read for, given
-- the case hack to read it under, the name of its store path, and the
-- method and the algorithm it is addressed by, as upstream reads an object
-- it adds this way: in one pass over its NAR, which is hashed with SHA-256
-- and counted and goes through the archive's parser as it is made, the
-- address takes the hash under the algorithm of the NAR for the recursive
-- method, which is the NAR hash under SHA-256, and of the contents of the
-- file the NAR holds, which the parser reads, for the flat and text
-- methods.  The object is read as it is, so a symlink at the path is a
-- symlink.
--
-- What cannot be added is refused with why ('Refusal'), which a caller
-- words under the experimental features its configuration enables, in
-- the order upstream refuses it: an algorithm nova-nix does not hash with
-- first; then a path that cannot be reached, as upstream's open of the
-- object refuses it ('openingFileMessage'), a file that cannot be opened
-- among them; a directory or a symlink the flat and text methods are
-- given, as upstream's read of its bytes refuses it; an entry below that
-- cannot be read, in the words of the access that failed, and one the
-- walk of the object refuses, in its own words ('walkRefused'); and, for
-- an object read to be added, an archive the parser refuses, as upstream's
-- parse of the archive it makes refuses it ('narParseRefusal'), such as
-- one holding a symlink with an empty target, which macOS makes.  The
-- rest is refused once the object is read, where upstream makes the path:
-- a text hashed with an algorithm other than SHA-256, since a text's
-- address is its SHA-256 hash ('addressAdmits'); git's hash, under an
-- algorithm git does not hash with in upstream's words, and otherwise for
-- its experimental feature ('gitAddressRefusal'); and a name the path
-- cannot have, in upstream's words.
readSourceAdd :: NAR.CaseHack -> SourceRead -> Text -> SourceMethod -> Text -> FilePath -> IO (Either Refusal SourceAdd)
readSourceAdd caseHack purpose name method algo source = runExceptT $ do
  hashing <- maybe (throwError (hashAlgoRefusal algo)) pure (hashInitWithAlgo algo)
  root <- stated (ExceptT (openedRoot source))
  case method of
    GitAddressed -> do
      (_, _, (), parse) <- passed const () const ()
      parsedToAdd parse
      throwError (gitAddressRefusal algo)
    AddressedBy address -> do
      (narHash, narSize, digest) <- case address of
        FixedMethod NarIngestion
          | algo == sha256Algo -> do
              (narHash, narSize, (), parse) <- passed const () const ()
              (narHash, narSize, narHashDigest narHash) <$ parsedToAdd parse
          | otherwise -> do
              (narHash, narSize, archiveHashing, parse) <- passed hashUpdateChunk hashing const ()
              (narHash, narSize, hashFinalizeBytes archiveHashing) <$ parsedToAdd parse
        _ -> do
          stated (liftEither (fileRoot root))
          (narHash, narSize, (), parse) <- passed const () hashUpdateChunk hashing
          (narHash,narSize,) . hashFinalizeBytes <$> either (throwError . Stated . narParseRefusal "") pure parse
      sp <- stated (liftEither (addressAdmits name address algo Set.empty *> addressedPath name address algo Set.empty digest))
      addressed <- maybe (throwError (hashAlgoRefusal algo)) pure (contentAddressFromParts address algo digest)
      pure (SourceAdd source caseHack sp addressed narHash narSize)
  where
    shown = T.pack source
    stated :: ExceptT Text IO a -> ExceptT Refusal IO a
    stated = withExceptT Stated
    -- The one pass over the archive: its NAR hash and size, what a step
    -- over its chunks takes from them, and what a step over the contents
    -- of the files it holds takes from those, or the parser's refusal.
    passed :: (a -> BS.ByteString -> a) -> a -> (b -> BS.ByteString -> b) -> b -> ExceptT Refusal IO (NarHash, Int, a, Either Stream.NarParseError b)
    passed archiveStep archiveStart contentsStep contentsStart = do
      (narHash, narSize, pass) <- stated (ExceptT (walkRefused (archiveRead caseHack source (passChunk archiveStep contentsStep) (ArchivePass archiveStart contentsStart Stream.narStream))))
      let (archive, parse) = passEnd contentsStep pass
      pure (narHash, narSize, archive, parse)
    -- An archive the parser refuses is refused for an add, and taken for
    -- the path alone, whose hash does not need the parse.
    parsedToAdd :: Either Stream.NarParseError () -> ExceptT Refusal IO ()
    parsedToAdd = \case
      Left refusal | ReadToAdd <- purpose -> throwError (Stated (narParseRefusal "" refusal))
      _ -> pure ()
    fileRoot = \case
      RootFile -> Right ()
      RootDirectory -> Left ("'" <> shown <> "' is not a regular file")
      RootSymlink -> Left ("file '" <> shown <> "' is a symlink")

-- | Why an object cannot be addressed by git's hash, as upstream refuses
-- it where it makes the path: under an algorithm git does not hash with,
-- in upstream's words, and otherwise for the experimental feature git's
-- hash needs, which nova-nix does not implement.
gitAddressRefusal :: Text -> Refusal
gitAddressRefusal algo
  | algo `elem` gitAlgorithms = NeedsFeature gitHashingFeature Nothing
  | otherwise = Stated ("Git file ingestion must use SHA-1 or SHA-256 hash, but instead using: " <> algo)

-- | The algorithms git hashes an object with.
gitAlgorithms :: [Text]
gitAlgorithms = ["sha1", sha256Algo]

-- | One pass over an object's archive as its chunks are made, as upstream
-- reads an object it adds: what a hash takes from the chunks themselves,
-- what a hash takes from the contents of the files the archive holds, and
-- the archive's parser, which reads those contents from the chunks.
data ArchivePass a b = ArchivePass !a !b !(Stream.NarStep ())

-- | Take the next chunk of an archive, given how each hash takes a chunk.
passChunk :: (a -> BS.ByteString -> a) -> (b -> BS.ByteString -> b) -> ArchivePass a b -> BS.ByteString -> ArchivePass a b
passChunk archiveStep contentsStep (ArchivePass archive contents step) chunk =
  parseChunk contentsStep (ArchivePass (archiveStep archive chunk) contents step) chunk

-- | Give a pass's parser a chunk, the empty chunk for the archive's end,
-- each slice of a file's contents it reads going to the contents' hash.
parseChunk :: (b -> BS.ByteString -> b) -> ArchivePass a b -> BS.ByteString -> ArchivePass a b
parseChunk contentsStep (ArchivePass archive contents step) chunk = case step of
  Stream.NarAwait continue -> parsed contents (continue chunk)
  settled -> ArchivePass archive contents settled
  where
    parsed !taken = \case
      Stream.NarYield (Stream.EventRegularChunk slice) next -> parsed (contentsStep taken slice) next
      Stream.NarYield _ next -> parsed taken next
      settled -> ArchivePass archive taken settled

-- | What a pass took once its archive has ended: what the hash of the
-- chunks took, and what the hash of the contents took, or the parser's
-- refusal of an archive it does not take.  The parser takes the empty
-- chunk for the end of its input and settles there, so a parser still
-- waiting for input after it would be reading an archive that ends
-- early, and is refused as the parser refuses one.
passEnd :: (b -> BS.ByteString -> b) -> ArchivePass a b -> (a, Either Stream.NarParseError b)
passEnd contentsStep pass = case parseChunk contentsStep pass BS.empty of
  ArchivePass archive contents (Stream.NarDone ()) -> (archive, Right contents)
  ArchivePass archive _ (Stream.NarFail refusal) -> (archive, Left refusal)
  ArchivePass archive _ _ -> (archive, Left (Stream.NarMalformed "unexpected end of NAR"))

-- | What the root of an object is, its symlink not followed, and a file
-- opened for reading as upstream opens the root of an object it reads, or
-- upstream's refusal of a root it cannot reach.
openedRoot :: FilePath -> IO (Either Text SourceRoot)
openedRoot source =
  try (Dir.pathIsSymbolicLink source) >>= \case
    Left err -> pure (Left (openingFileMessage (T.pack source) err))
    Right True -> pure (Right RootSymlink)
    Right False ->
      Dir.doesDirectoryExist source >>= \case
        True -> pure (Right RootDirectory)
        False -> either (Left . openingFileMessage (T.pack source)) (const (Right RootFile)) <$> try (withBinaryFile source ReadMode (const (pure ())))

-- | The NAR hash and size of an object, and what a step over the archive's
-- chunks makes from the start given, from one pass over the archive.
archiveRead :: NAR.CaseHack -> FilePath -> (a -> BS.ByteString -> a) -> a -> IO (NarHash, Int, a)
archiveRead caseHack source step start = ExecBit.withNarSource caseHack source (absorb Hash.hashInit 0 start)
  where
    absorb !narHashing !size !made pull = do
      chunk <- pull
      if BS.null chunk
        then pure (narHashFinalize narHashing, size, made)
        else absorb (Hash.hashUpdate narHashing chunk) (size + BS.length chunk) (step made chunk) pull

-- | The store path an object read for an add is made valid at.
sourceAddPath :: SourceAdd -> StorePath
sourceAddPath = saPath

-- | What an object read for an add claims of its path, as a store is sent
-- it with its NAR: the hash and size of the NAR and the content address,
-- with no deriver, no references, no signature and no registration time,
-- since the address makes the path.
sourceAddInfo :: SourceAdd -> ValidPathInfo
sourceAddInfo add =
  ValidPathInfo
    (saPath add)
    UnkeyedValidPathInfo
      { upiDeriver = Nothing,
        upiNarHash = saNarHash add,
        upiReferences = Set.empty,
        upiRegistrationTime = 0,
        upiNarSize = fromIntegral (saNarSize add),
        upiUltimate = False,
        upiSignatures = Set.empty,
        upiContentAddress = Just (saAddress add)
      }

-- | Run an action with the NAR of an object read for an add, as a chunk
-- source that gives an empty chunk where the archive ends, read again
-- from the object under the case hack it was read with, or say why the
-- walk of the object stopped, before the action ran or as it pulled a
-- chunk, in the walk's words ('walkRefused'): the object may have changed
-- since it was read.
withSourceAddNar :: SourceAdd -> (IO BS.ByteString -> IO a) -> IO (Either Text a)
withSourceAddNar add = walkRefused . ExecBit.withNarSource (saCaseHack add) (saSource add)

-- | Run a walk of an object on disk, or say why it stopped: an access that
-- failed, which the walk raises as a t'NAR.NarWalkError', in the words of
-- the access and the entry, or an entry the walk refuses in its own
-- words, which it raises as a user error: one of a type an archive cannot
-- hold, such as a socket or a FIFO, one too deep for an archive to hold,
-- and one whose name has no encoding.  Any other exception passes
-- through.
walkRefused :: IO a -> IO (Either Text a)
walkRefused walk = join <$> tryJust ownRefusal (first accessFailure <$> try walk)
  where
    accessFailure :: NAR.NarWalkError -> Text
    accessFailure = T.pack . displayException
    ownRefusal err
      | isUserError err = Just (T.pack (ioeGetErrorString err))
      | otherwise = Nothing

-- | Add an object 'readSourceAdd' read to an open store, as upstream's
-- store adds an object it has read: a valid path is passed over, the
-- object not read again, and otherwise the object's NAR is imported as
-- one a store is handed ('importNar'), held to the hash and size the read
-- found and its tree to the content address, which makes the path, so no
-- signature is asked for, and its staging directory removed once the path
-- is registered, as upstream's add removes its own.  An object that can no
-- longer be read, or that has come to hold an entry the walk refuses, is
-- refused in the walk's words ('withSourceAddNar').  A store upstream
-- Nix's database may also manage is refused ("Nix.Store.Upstream").
importSourceAdd :: Store -> SourceAdd -> IO (Either StoreRefusal ())
importSourceAdd store add =
  isValid store (saPath add) >>= \case
    True -> pure (Right ())
    False -> either (Left . untracedRefusal) id <$> withSourceAddNar add (importNarWith RemovedInCleanup store SignaturesNotRequired claim)
  where
    claim = PathRegistration (saPath add) (Hash.formatNixHash (Hash.NixHash (narHashDigest (saNarHash add)))) (saNarSize add) Nothing [] NotUltimate Set.empty (Just (saAddress add)) RegisteredNow

-- ---------------------------------------------------------------------------
-- Derivations
-- ---------------------------------------------------------------------------

-- | Whether the bytes of the @.drv@ file at a store path are a derivation
-- a store registers, as upstream checks one: they read as a derivation
-- ('readStoredDerivation', which holds a fixed output to the path its
-- content address makes), its outputs make a kind of derivation
-- ('derivationType'), each output of an input-addressed derivation is the
-- path the derivation's masked modulo hash makes, its inputs' modulo
-- hashes read from their @.drv@ files in the store, and each output's
-- environment variable names its path.  The kind is checked before any
-- path or variable: 2.24.9 does the same, and 2.36.0 does once it has read
-- the derivation's options, which nova-nix does not read when it registers
-- a derivation; 2.34.9 checks it after a fixed output's variable, unless an
-- input-addressed output's hash works it out sooner.  The refusals are
-- upstream's.  A derivation whose outputs are floating content-addressed
-- or impure is refused: nova-nix builds neither.
--
-- Every refusal of a derivation that reads, one that reading an input
-- raises among them, is under the line of context that names the
-- derivation, @while checking derivation \'...\'@, as upstream's is from
-- 2.33.0 on (@checkInvariants@ in derivations.cc), whose messages leave
-- the derivation to that line; 2.24.9 adds no line, and names the
-- derivation in the messages about a path.  Bytes that do not read are
-- refused under no line, as upstream reads a derivation before that check.
checkDerivationOutputs :: StoreDir -> StorePath -> BS.ByteString -> IO (Either StoreRefusal ())
checkDerivationOutputs dir sp bytes = runExceptT $ do
  drv <- untraced (liftEither (readStoredDerivation noFeatures sp bytes))
  withExceptT (refusedWhile checking . untracedRefusal) $ do
    expected <-
      liftEither (derivationType drv) >>= \case
        FixedOutput _ -> pure Map.empty
        InputAddressed -> do
          inputs <- evalStateT (inputModuloHashes dir drv) Map.empty
          made <- liftEither (either (Left . badStorePathText) Right (inputAddressed drvName inputs drv))
          pure (Map.fromList [(doName out, doPath out) | out <- drvOutputs (drvFileDerivation made)])
        FloatingContentAddressed -> throwError unchecked
        Impure -> throwError unchecked
    for_ (drvOutputs drv) $ \out -> do
      let stated = doPath out
      for_ (Map.lookup (doName out) expected) $ \path ->
        unless (path == stated) $
          throwError ("derivation has incorrect output '" <> storePathToText defaultStoreDir stated <> "', should be '" <> storePathToText defaultStoreDir path <> "'")
      let pathText = storePathToText defaultStoreDir stated
      case Map.lookup (doName out) (drvEnv drv) of
        Nothing -> throwError ("derivation has missing environment variable '" <> doName out <> "', should be '" <> pathText <> "' but is not present")
        Just value
          | value /= TE.encodeUtf8 pathText ->
              throwError ("derivation has incorrect environment variable '" <> doName out <> "', should be '" <> pathText <> "' but is actually '" <> TE.decodeUtf8Lenient value <> "'")
          | otherwise -> pure ()
  where
    checking = "while checking derivation '" <> storePathToText defaultStoreDir sp <> "'"
    drvName = fromMaybe (spName sp) (T.stripSuffix drvExtension (spName sp))
    unchecked = "derivation '" <> storePathToText defaultStoreDir sp <> "' has outputs with content addresses nova-nix does not check"

-- | The modulo hash (hex) of each input derivation with the outputs taken
-- from it, in path order, as 'Nix.Derivation.inputAddressed' takes them,
-- each read from its @.drv@ file in the store, and each derivation hashed
-- once however many paths reach it.  An input whose outputs make no kind
-- of derivation, or are floating content-addressed or impure, is refused
-- ('Nix.Derivation.fixedOutputModulo').
inputModuloHashes :: StoreDir -> Derivation -> StateT (Map StorePath Text) (ExceptT Text IO) [(Text, [Text])]
inputModuloHashes dir drv = traverse (\(input, outs) -> (,outs) <$> moduloHashOf input) (Map.toList (drvInputDrvs drv))
  where
    moduloHashOf input = do
      known <- gets (Map.lookup input)
      case known of
        Just hex -> pure hex
        Nothing -> do
          inputDrv <- liftEither =<< liftIO (readDerivationAt dir input)
          hex <-
            liftEither (fixedOutputModulo inputDrv) >>= \case
              Just modulo -> pure (bytesToHexText modulo)
              Nothing -> bytesToHexText . (`inputAddressedModulo` inputDrv) <$> inputModuloHashes dir inputDrv
          modify' (Map.insert input hex)
          pure hex

-- | The derivation a @.drv@ file in the store holds, or why it cannot be
-- read.
readDerivationAt :: StoreDir -> StorePath -> IO (Either Text Derivation)
readDerivationAt dir sp = (>>= readStoredDerivation noFeatures sp) <$> readDerivationFile dir sp

-- | The bytes of a @.drv@ file in the store, or why they cannot be read.
readDerivationFile :: StoreDir -> StorePath -> IO (Either Text BS.ByteString)
readDerivationFile dir sp = do
  contents <- try (BS.readFile (storePathToFilePath dir sp))
  pure $ case contents of
    Left (failure :: IOException) -> Left ("cannot read derivation '" <> storePathToText defaultStoreDir sp <> "': " <> T.pack (displayException failure))
    Right bytes -> Right bytes

-- | Whether a store path names a derivation, by its name, as upstream
-- tells one.
isDerivation :: StorePath -> Bool
isDerivation sp = drvExtension `T.isSuffixOf` spName sp
