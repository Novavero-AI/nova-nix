{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | IO-based Nix evaluator.
--
-- Provides t'EvalIO', a concrete 'MonadEval' instance that performs
-- real file-system access.  The @import@ builtin reads, parses, and
-- evaluates @.nix@ files with a per-session import cache.  Source parsed
-- by 'Nix.Parser.parseNix' evaluates in a session ('withEvalSession'),
-- here a read-only one whose lookup path is the one @NIX_PATH@ alone gives
-- ('nixPathSearchPath'):
--
-- @
-- withLocalStore logger (defaultBuildConfig storeDir) {bcSubstitution = RefuseSubstitution} $ \\ops ->
--   withEvalSession (SessionSettings unrestrictedPolicy nixPathSearchPath Nothing Map.empty storeDir "/path/to/project" RegionsCollect (ReadOnlySession (localQueries storeDir) ops) logger) $ \\st ->
--     runEvalIO st (evalParsed (pure (evalBaseEnv st)) parsed)
-- @
module Nix.Eval.IO
  ( -- * Evaluator
    EvalIO,
    runEvalIO,
    runEvalIOTraced,
    failureRaised,
    refusingImports,
    foldHostProgram,
    wrapIO,
    sessionStoreDirectory,

    -- * What a session fetched
    SessionFetches,
    noFetches,
    sessionFetches,
    adoptFetches,

    -- * Sessions
    SessionSettings (..),
    SessionStore (..),
    sessionQueries,
    withEvalSession,
    nixPathSearchPath,
    resolveSearchPathRoots,
    searchPathEntryText,

    -- * Source files
    sourceTree,
    ImportTarget (..),
    resolveImportTarget,
    readImportTarget,

    -- * State
    EvalState
      ( esDrvModuloCache,
        esDrvClosure,
        esSourcePathCache,
        esStoreWriteCache,
        esBaseDir,
        esStoreDir,
        esCallDepth,
        esTransferPolicy,
        esDownloadCache,
        esAccessTokens,
        esAllowedPaths,
        esAdded
      ),
    SourceCopy (..),
    sourceCopies,
    evalBaseEnv,
    evalSearchPath,
    newEvalStateWith,
    nixPathValue,
    allowEvalPath,

    -- * Scratch space
    newScratchDirectory,

    -- * Errors
    EvalFailure (..),
    untracedFailure,
    renderEvalFailure,
  )
where

import Control.Exception
  ( Exception,
    ExceptionWithContext (..),
    IOException,
    SomeAsyncException,
    SomeException,
    bracket,
    bracket_,
    catch,
    catchNoPropagate,
    finally,
    fromException,
    onException,
    rethrowIO,
    throwIO,
    try,
    tryJust,
  )
import Control.Monad (filterM, foldM, forM, guard, mfilter, unless, void, when, (>=>))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT (..), ask, asks, local)
import Control.Monad.Trans (lift)
import Crypto.Random (getRandomBytes)
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as BS
import Data.Either (fromRight, isRight, lefts)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.List (find, inits, sortOn, unsnoc)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Void (Void, absurd)
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, castPtr)
import GHC.Exts (oneShot)
import GHC.IO.Exception (IOErrorType (InappropriateType), ioe_errno, ioe_type)
import Nix.Builtins
  ( builtinEnv,
    builtinEnvWithScope,
    importedDrvToDerivation,
    isNixPathDownload,
    nixPathFlakeRef,
    parseNixPath,
    rootScopeNames,
    searchPathRoots,
  )
import Nix.CacheDirectory (writeCacheFile)
import Nix.Concurrent (overlapped)
import Nix.Derivation (Derivation (..), DerivationOutput (..), readStoredDerivation)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.ErrorText (errorReport, exceptionMessage, ioFailureMessage, ownWords)
import Nix.Eval
  ( ExpectedHash (..),
    deepForce,
    defaultFetchRef,
    eval,
    evalBytecode,
    evalParsed,
    fetchGitTree,
    fetchingInput,
    findInSearchPath,
    force,
    heldPinnedPath,
    holdToNarHash,
    importedDerivationValue,
    inputAttr,
    inputFeatureAttr,
    inputStep,
    inputUrlText,
    parseFlakeEntry,
    sessionNames,
    throwFetchFailure,
    throwRefusal,
  )
import Nix.Eval.Arena (arenaDestroy, arenaInit)
import Nix.Eval.AttrPath (selectAttrPath)
import Nix.Eval.AutoCall (AutoArgs, autoCallFunction)
import Nix.Eval.CData (MonadCData (..), runCData)
import Nix.Eval.CFailure
  ( CFailurePtr,
    FailureKind (..),
    cfailureAddLine,
    cfailureFind,
    cfailureNew,
    cfailureSerial,
  )
import Nix.Eval.CList (CList (..))
import Nix.Eval.CRegion (Regions (..), inRegion, regionsRunning, withRegions)
import Nix.Eval.CRoots (crootsAddEnv, crootsAddThunk, crootsMark, crootsRelease)
import Nix.Eval.CStatus (arenaLive, cInvariantViolated)
import Nix.Eval.CThunk
  ( CThunkPtr,
    cthunkInnerAppliedCells,
    cthunkMarkBlackhole,
    cthunkMarkFailed,
    cthunkMarkPending,
    cthunkMarkReentered,
    cthunkPayload,
    cthunkPendingForm,
    cthunkReplaceComputed,
    cthunkReplaceFailed,
    cthunkRestoreApplication,
    cthunkSetComputedAttrs,
    cthunkSetComputedBool,
    cthunkSetComputedCtxStr,
    cthunkSetComputedFloat,
    cthunkSetComputedInt,
    cthunkSetComputedLambda,
    cthunkSetComputedList,
    cthunkSetComputedNull,
    cthunkSetComputedPath,
    cthunkSetComputedPrimop,
    cthunkSetComputedPrimopApp,
    cthunkSetComputedStr,
    cthunkSetInnerApplied,
    cthunkSetReentered,
    cthunkState,
  )
import Nix.Eval.CallDepth (CallDepth, defaultMaxCallDepth, enterCallFrame, topLevelCallDepth)
import Nix.Eval.CanonPath (canonBaseName, canonPathValue, canonPathValueOn)
import Nix.Eval.Context (contextRequest)
import Nix.Eval.DirEntry (NodeKind (..), classifyNode, classifyPath, entryIsLink, listedEntries, nodeModified, statedEntries)
import Nix.Eval.Policy
  ( AllowedPaths,
    EvalPolicy (..),
    ExprPath (..),
    ImportFromDerivation (..),
    LinkRead (..),
    SymlinkResolution (..),
    WalkStop (..),
    allowPathIn,
    bytesComponents,
    directoryExpression,
    fileUrlPath,
    followExprLinks,
    forbiddenPathMessage,
    hostPathRules,
    isAbsolutePath,
    isAllowedPath,
    isAllowedPrefix,
    isLinkRead,
    isWithinAllowedPath,
    joinUnder,
    noAllowedPaths,
    pathsRestricted,
    readTarget,
    symlinkedAncestor,
    uriAccess,
    walkPath,
  )
import Nix.Eval.RealiseContext
  ( ContextRefusal (..),
    ContextRequest (..),
    PendingOrigin (..),
    Plan (..),
    SessionMode (..),
    contextRefusalMessage,
    firstInvalidPath,
    planRealisation,
    readableIn,
    referenceClosure,
  )
import Nix.Eval.SourceError
  ( Reach (..),
    SourceAccess (..),
    absentPath,
    hostAncestorOpen,
    hostTraversal,
    notRegularFileMessage,
    openingFileMessage,
    prefixStatMessage,
    refusedSearch,
    sourceErrorMessage,
    symlinkedAncestorMessage,
    unsearchedMessage,
  )
import Nix.Eval.SourceFile (readRegularFile)
import Nix.Eval.TreePath (readTreeTarget)
import Nix.Eval.Types
  ( AttrSet (..),
    Env (..),
    ErrorStream (..),
    FailureOrigin (..),
    FoundFile (..),
    InputStream (..),
    MonadEval (..),
    NixValue (..),
    PathExistence (..),
    Pending (..),
    PrimopCell (..),
    ProgramResult (..),
    ProgramRun (..),
    StringCell (..),
    Thunk (..),
    attrSetKeys,
    bytesToTextLossy,
    compileSource,
    evaluated,
    marshalLambda,
    mkThunkBc,
    pathCell,
    primopCell,
    programEnvironment,
    raiseKeptFailure,
    readComputed,
    readPending,
    storePathOrThrow,
    stringCell,
    throwOutside,
    warnMessage,
    warnMessageBytes,
    pattern PendingApply1Form,
    pattern PendingNoneForm,
    pattern ThunkBlackhole,
    pattern ThunkComputed,
    pattern ThunkFailed,
    pattern ThunkPending,
  )
import Nix.ExperimentalFeature (noFeatures)
import Nix.Expr.Types (Expr (EAttrs))
import Nix.Fetch.AccessToken (AccessTokens)
import Nix.Fetch.Archive (DatedTree (..), FetchFailure (..), unpackArchive, unpackArchiveFile)
import Nix.Fetch.Attrs (AttrValue (..), attrsJsonText, maybeIntAttr, maybeStrAttr, strAttr)
import Nix.Fetch.Cache
  ( Decision (..),
    DownloadCache (..),
    Downloaded (..),
    Entry (..),
    Key (..),
    decide,
    lookupEntry,
    notModifiedETag,
    recordEntry,
    withKeyUrl,
  )
import Nix.Fetch.CacheHome (fetchCacheDirectory)
import Nix.Fetch.Download
  ( DownloadSource (..),
    downloadBytes,
    downloadBytesConditional,
    downloadFileConditional,
    withUrlBodyConditional,
  )
import Nix.Fetch.FileUrl (fileUrlRead, fileUrlRefusalDetail)
import Nix.Fetch.Forge (Commit, ForgeRepository, archiveUrl, commitFromDigest, commitRevision, forgeCredential, forgeRepository, refCommit)
import Nix.Fetch.Input (FetchedInput (..), Input (..), InputContext (..), Scheme (..), TarballUrl, TreeRequirement (..), heldToFinal, inputFromUrl, inputName, inputNarHash, inputRev, isFinalInput, narHashText, notFinalInput, tarballParsedUrl, tarballUrl, tarballUrlText)
import Nix.Fetch.Tree (Blob, Tree, treeNarBytes, treeNarHash, withTreeNarSource)
import Nix.Fetch.Url (Checked, Leniency (..), isZipUrl, parseUrl, refuse, resolvePseudoUrl, runChecked)
import Nix.Fetch.WorkTree (Admission (..), WorkTreeFiles (..), WorkTreeNode (..), admission)
import Nix.Flake.Get (getFlake)
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Flake.Registry
  ( Registries,
    RegistryKind,
    RegistrySource (..),
    RegistryUse (..),
    lookupInRegistries,
    lookupNotAllowed,
    readRegistry,
  )
import Nix.Hash
  ( FileIngestionMethod (..),
    bytesToHexText,
    makeFixedOutputPath,
    makeFixedOutputPathWithReferences,
    makeTextPath,
    sha256Digest,
  )
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (absolutePath, asciiPath, hostPathBytes, hostPathFromBytes, hostPathText)
import Nix.Http
  ( Delivery (..),
    ETag,
    Provenance (..),
    TransferPolicy,
    attemptFailureMessage,
    defaultTransferPolicy,
    fileUrlFailure,
  )
import Nix.Http.Credential (Credential)
import Nix.Logger (Logger (logAt))
import Nix.Parser
  ( Parse (..),
    ParsedSource,
    SourceError (..),
    SourceOrigin (..),
    parseNixInScope,
    parseNixWithScope,
    parsedExpr,
    renderParseWarning,
    renderSourceError,
    sourceErrorIn,
  )
import qualified Nix.Process as Process
import Nix.Realise (hashMismatchStatus, ordinaryFailureStatus)
import Nix.Store
  ( ArchiveEnd (..),
    NarLinks,
    NarStreamFailure (..),
    UpstreamHazard (..),
    abortNarUnpack,
    adoptTree,
    closeNarUnpack,
    narParseRefusal,
    newNarUnpackSink,
    placeTree,
    sinkNarStream,
    unpackNarTree,
    upstreamManagedRefusal,
  )
import Nix.Store.Access (createStoreDirectory)
import Nix.Store.CaseSensitive (CaseSensitivity, pathCaseHack, probeCaseSensitivity)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Ops
  ( EvalObjects (..),
    EvalWrite (..),
    EvalWrites (..),
    MadeOps (..),
    StoreOps (..),
    StoreQueries (..),
    madeAnotherPath,
    nothingToAdd,
    stopReported,
  )
import qualified Nix.Store.Path as SP
import Nix.Store.Refusal (StoreRefusal)
import Nix.Store.SharedRead (readStoreFile)
import Nix.Store.Tree (occupied, placeFile, removeTemporary, removeTree)
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import NovaCache.NAR.Stream (narMaxDepth)
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (isRelative, pathSeparator, takeDirectory, (</>))
import System.IO (hClose, hSetBinaryMode)
import System.IO.Error (isResourceVanishedError, isUserError)
import qualified System.OsPath as OP
import qualified System.Process as Proc

-- ---------------------------------------------------------------------------
-- Error type
-- ---------------------------------------------------------------------------

-- | How an eval-time failure interacts with @builtins.tryEval@:
-- 'ErrorThrown' (@builtins.throw@, a failed @assert@) is catchable,
-- matching upstream's ThrownError\/AssertionError; 'ErrorUncatchable'
-- (type errors, missing attributes) escapes tryEval like every other
-- upstream EvalError.  So do 'ErrorOutside', an error that is
-- not the expression's ('throwOutsideError'), and 'ErrorImport', the
-- refusal of an import from derivation ('throwImportRefusal').
data EvalErrorKind = ErrorThrown | ErrorUncatchable | ErrorOutside | ErrorImport
  deriving (Eq, Show)

-- | A failure's message, the lines of context it gathered unwinding
-- ('Nix.Eval.Types.addErrorTrace'), outermost first, and the status the
-- command exits with, without positions.
data EvalFailure = EvalFailure
  { failureTrace :: ![Text],
    failureMessage :: !Text,
    failureStatus :: !Int
  }
  deriving (Eq, Show)

-- | A failure with nothing gathered yet, that exits with
-- 'ordinaryFailureStatus'.
untracedFailure :: Text -> EvalFailure
untracedFailure message = EvalFailure [] message ordinaryFailureStatus

-- | Evaluation error surfaced as an IO exception, and the failure values
-- keep of it.
data NixEvalError = NixEvalError !EvalErrorKind !EvalFailure !Kept
  deriving (Show)

instance Exception NixEvalError

-- | Abort error - NOT catchable by tryEval (matches real Nix semantics) -
-- and the failure values keep of it.  Infinite recursion names the cell
-- found forced again while the cell's own force ran, as upstream's
-- InfiniteRecursionError names the value it found a black hole
-- (eval-error.hh from 2.36.0).  So does a failure kept of it raised
-- again, as upstream's copy of the error names that value too.
data NixAbortError = NixAbortError !EvalFailure !(Maybe CThunkPtr) !Kept
  deriving (Show)

instance Exception NixAbortError

-- | The failure values keep of an evaluation failure in flight
-- ("Nix.Eval.CFailure"): none until a force it unwinds out of keeps one
-- ('forceFailed'), and from then that one, by serial.  It takes each line
-- of context the exception gains as the exception gains it ('addLine'),
-- as upstream's values hold the one exception object that every frame it
-- unwinds through adds its line to.
data Kept = NotKept | KeptAs !Word64
  deriving (Show)

-- | A failure in flight with a line of context added outside the lines it
-- holds, and the line added as well to the failure values keep of it,
-- while one lives.
addLine :: Kept -> Text -> EvalFailure -> IO EvalFailure
addLine kept line failure = do
  case kept of
    NotKept -> pure ()
    KeptAs serial -> cfailureFind serial >>= traverse_ (`cfailureAddLine` line)
  pure failure {failureTrace = line : failureTrace failure}

-- | The kind a kept failure of an evaluation error has.
keptKind :: EvalErrorKind -> FailureKind
keptKind ErrorThrown = FailureThrown
keptKind ErrorUncatchable = FailureError
keptKind ErrorOutside = FailureOutside
keptKind ErrorImport = FailureImport

-- | Where an evaluation error comes from.
kindOrigin :: EvalErrorKind -> FailureOrigin
kindOrigin ErrorThrown = FromExpression
kindOrigin ErrorUncatchable = FromExpression
kindOrigin ErrorOutside = FromOutside
kindOrigin ErrorImport = FromImportRefusal

-- | A failure as upstream's @showErrorInfo@ prints it when no line has a
-- position: its message under its lines of context ('errorReport').
renderEvalFailure :: EvalFailure -> Text
renderEvalFailure (EvalFailure trace msg _) = errorReport trace msg

-- ---------------------------------------------------------------------------
-- State
-- ---------------------------------------------------------------------------

-- | A path value's copy: the store path it is copied to, and the
-- path-value text of the tree evaluation read for it, the path with the
-- symlinks among its ancestors resolved and its own last component left
-- alone, which the build driver restores the copy from.
data SourceCopy = SourceCopy
  { scStorePath :: !SP.StorePath,
    scSource :: !Text
  }
  deriving (Eq, Show)

-- | Each copy's store path with the text of the tree it is restored
-- from: the sources of the t'EvalObjects' a session hands its store.
sourceCopies :: Map (Text, Text) SourceCopy -> Map SP.StorePath Text
sourceCopies copies = Map.fromList [(scStorePath copy, scSource copy) | copy <- Map.elems copies]

-- | What the session has of a file an import named, by the file's bytes,
-- as upstream's fileEvalCache holds a thunk for each file it evaluates
-- (evalFile in eval.cc from 2.34.0).
data ImportedFile
  = -- | The file's parse, or why there is none, cached as the first import
    -- parses it, so the file is read, parsed and warned of once.  A
    -- refusal stays, raised again by every import; a parse stays until an
    -- import has made the file's cell of it.
    ImportParsed !(Either SourceError ParsedSource)
  | -- | The cell of the file's evaluation, registered as a root
    -- ("Nix.Eval.CRoots"), which every import forces: the file is
    -- evaluated once, so an import while its evaluation runs is infinite
    -- recursion, one after its evaluation failed raises that failure again
    -- ('Nix.Eval.Types.raiseKeptFailure'), and one after it succeeded is
    -- the same value.
    ImportCell !Thunk

-- | Shared state for IO evaluation: an evaluation session.
--
-- The policy, the time and the search path are fixed as the session
-- starts ('withEvalSession'), when its base environment is built over them,
-- as upstream's @EvalState@ takes its settings and lookup path as it is
-- constructed, and so is the directory of the bundled expressions, which
-- the state is made with; the module exports no way to change one after.
--
-- 'esImportCache' is a shared mutable cache (global across all frames),
-- holding what each imported file has come to ('ImportedFile'): its
-- parse, then the cell of its evaluation, registered as a root
-- ("Nix.Eval.CRoots").  Single-threaded only - switch to @MVar@ or
-- @TVar@ if concurrent evaluation is ever added.
--
-- 'esBaseDir' is immutable per frame - @import@ uses 'local' to set it
-- for nested evaluations, so it is exception-safe with no save\/restore.
data EvalState = EvalState
  { esImportCache :: !(IORef (Map ImportKey ImportedFile)),
    -- | The base environment every file the session evaluates is
    -- evaluated in, @builtins.nixPath@ the search path in it.
    esBaseEnv :: !Env,
    -- | The names 'esBaseEnv' binds, which a file is parsed against.
    esRootNames :: !(Set Text),
    -- | Cache of derivation modulo-hashes (drv store path to hex), populated
    -- bottom-up by @builtinDerivationStrict@ so input derivations can be
    -- substituted by their content hashes when computing output paths.
    esDrvModuloCache :: !(IORef (Map Text Text)),
    -- | Accumulated @.drv@ closure (drv store path text to its ATerm bytes),
    -- recorded bottom-up by @builtinDerivationStrict@.  The build driver reads
    -- this after evaluation to write every input @.drv@ to the store before
    -- building.
    esDrvClosure :: !(IORef (Map Text BS.ByteString)),
    -- | Each path value coerced so far, by its text and the name its copy
    -- is given, with the copy, so a path literal used across many
    -- derivations is hashed only once.
    esSourcePathCache :: !(IORef (Map (Text, Text) SourceCopy)),
    -- | The store paths of the copies in 'esSourcePathCache', to tell a
    -- path that is one of them without reading every copy.
    esSourceCopyPaths :: !(IORef (Set SP.StorePath)),
    -- | Every store object evaluation made but a path value's copy
    -- ('esSourcePathCache') and a derivation ('esDrvClosure'), store path
    -- to its references, written or, in a read-only session, only named, for
    -- the build driver to register before building.  All of them, not
    -- only @builtins.toFile@: an unrecorded write reaches @drvInputSrcs@
    -- as an unregistered path and fails the build that names it.
    esStoreWriteCache :: !(IORef (Map Text ([SP.StorePath], SP.StoreWriteMode))),
    -- | The references the store answered for a path ('storeReferences'),
    -- which do not change while a path is valid.  A failed answer is not
    -- kept, so the next read asks again.
    esStoreReferences :: !(IORef (Map SP.StorePath (Set SP.StorePath))),
    -- | What each search path entry looked below resolved to, by the
    -- entry's bytes: the absolute path it names, or 'Nothing' when nothing
    -- is there ('resolveSearchPathEntry').
    esSearchPathEntries :: !(IORef (Map BS.ByteString (Maybe BS.ByteString))),
    -- | What becomes of a search path entry that has to be fetched.
    esFetchedEntries :: !FetchedEntries,
    -- | The flake registries a @flake:@ search path entry is looked up in
    -- ('sessionFlakeRegistries'), and those read so far
    -- ('flakeRegistries').
    esFlakeRegistries :: !(Map RegistryKind RegistrySource),
    esRegistryEntries :: !(IORef Registries),
    -- | What each input fetched so far gave ('inputTree').
    esFetchedInputs :: !(IORef (Map Input FetchedInput)),
    -- | The files whose parse warned of something, by the path each was read
    -- at.  A command warns of each once, in whichever of its sessions.
    esWarnedFiles :: !(IORef (Set BS.ByteString)),
    -- | The store paths of the writes a fetcher made, which upstream's
    -- fetchers add to the store in any mode, so a read-only session
    -- reads them where it refuses what evaluation computed.
    esFetched :: !(IORef (Set Text)),
    esBaseDir :: !FilePath,
    -- | Where store objects live on this machine, so eval's own reads and
    -- writes honor @--store@ the same way the builder does.
    esStoreDir :: !SP.StoreDir,
    esTimestamp :: !Int64,
    esSearchPaths :: ![Thunk],
    -- | The directory of the bundled @\<nix/*\>@ expressions
    -- ('sessionCorepkgs'), which a lookup falls back to after every
    -- search path entry ('corepkgsDir').
    esCorepkgs :: !(Maybe BS.ByteString),
    -- | The call frames active around the current evaluation and the
    -- @max-call-depth@ ceiling.  Per frame like 'esBaseDir':
    -- 'withCallFrame' scopes it with 'local', so a failure unwinding
    -- through a frame leaves the count it found, upstream's RAII guard
    -- with nothing to restore.
    esCallDepth :: !CallDepth,
    -- | How a fetcher's download is tried ('fetchUrlBytes' and
    -- 'fetchArchiveToStore'): upstream's defaults unless the caller
    -- replaces them with what the file transfer settings say.
    esTransferPolicy :: !TransferPolicy,
    -- | Where the downloads of fetchers are kept, and for how long they
    -- stand for the download ("Nix.Fetch.Cache"), asked when a fetch first
    -- needs it: none unless the caller gives one, so a session of a
    -- library user downloads each time.
    esDownloadCache :: !(IO (Maybe DownloadCache)),
    -- | The access tokens a forge is asked for a repository with
    -- ('forgeCredential'): none unless the caller gives some.
    esAccessTokens :: !AccessTokens,
    -- | What this evaluation may reach: upstream's @restrict-eval@ and
    -- @pure-eval@ settings and the @allowed-uris@ list, and its
    -- @trace-verbose@ setting.  Unrestricted unless the caller says
    -- otherwise, as upstream's defaults are.
    esPolicy :: !EvalPolicy,
    -- | What the session's regions run for, a region opened around each
    -- force while any run ("Nix.Eval.CRegion").  Every session in the
    -- arena runs what the outermost one started.
    esRegions :: !Regions,
    -- | The cell of the deferred application whose force runs the
    -- evaluation, set around each such force, and the work that force
    -- puts back if it is interrupted, which 'keepInnerApplication' brings
    -- up to date ('forceThunk').
    esApplicationForce :: !(Maybe (CThunkPtr, IORef ApplicationWork)),
    -- | The allowed path prefixes under a restricting policy: the search
    -- path roots the caller seeded with 'allowEvalPath', plus every store
    -- object this evaluation copies, fetches or writes (upstream's
    -- @allowPath@ after each such step), plus the closures of the outputs a
    -- realised context names, plus the fetchers' scratch directories.  Mutable
    -- because it grows as evaluation proceeds, like the import cache.
    esAllowedPaths :: !(IORef AllowedPaths),
    -- | The store contexts are realised against.
    esStore :: !SessionStore,
    -- | The store paths of what evaluation made that a read-write session
    -- has added to its store, so a later realisation adds only what came
    -- after.
    esAdded :: !(IORef (Set Text)),
    -- | Where @builtins.trace@ and an evaluation warning go.
    esLogger :: !Logger
  }

-- | What becomes of a search path entry that names what is fetched, which no
-- hash holds.
data FetchedEntries
  = -- | It is fetched, in every mode of evaluation, as upstream fetches one.
    FetchEntries
  | -- | It is refused, by a step that only looks at a source tree
    -- ('readingTree').
    RefuseFetchedEntries
  deriving (Eq)

-- | What a deferred application runs, its form and its cells, as the
-- force of it found it or as that force kept the value its function gave
-- for the first of two arguments ('keepInnerApplication'): what the force
-- puts back if it is interrupted ('cthunkRestoreApplication').
data ApplicationWork = ApplicationWork !Word8 !(Ptr ())

-- | What an evaluation session starts with: upstream's settings and
-- lookup path, which its @EvalState@ takes as it is constructed.
data SessionSettings = SessionSettings
  { -- | What the evaluation may reach.
    sessionPolicy :: !EvalPolicy,
    -- | The search path, made once the session's arena is live; for
    -- the one @NIX_PATH@ gives, 'nixPathSearchPath'.
    sessionSearchPath :: !(IO [Thunk]),
    -- | The directory of the bundled @\<nix/*\>@ expressions, by the
    -- bytes of its name, if there is one.  It is no search path entry:
    -- as upstream's built-in corepkgs, it answers a name below @nix/@
    -- that no entry does.  Under a restricting policy
    -- 'resolveSearchPathRoots' allows it, as upstream's corepkgs are
    -- always readable.
    sessionCorepkgs :: !(Maybe BS.ByteString),
    -- | The flake registries a @flake:@ search path entry is looked up in
    -- ("Nix.Flake.Registry").
    sessionFlakeRegistries :: !(Map RegistryKind RegistrySource),
    -- | Where store objects live.
    sessionStoreDir :: !SP.StoreDir,
    -- | The directory relative paths in the evaluated source resolve
    -- against.
    sessionBaseDir :: !FilePath,
    -- | What to run regions for ("Nix.Eval.CRegion"): the collector, a
    -- census, or nothing.  Only a session that sets up the arena starts
    -- them; a nested session runs whatever the arena's run.
    sessionRegions :: !Regions,
    -- | The store a path reader's context is realised against.
    sessionStore :: !SessionStore,
    -- | Where @builtins.trace@ and an evaluation warning go.
    sessionLogger :: !Logger
  }

-- | The store a session realises contexts against
-- ("Nix.Eval.RealiseContext").
data SessionStore
  = -- | One the session asks what it holds through queries that write
    -- no row, as @nova-nix eval@ asks it ('Nix.Store.Ops.localQueries'),
    -- and whose operations write and add what a fetcher fetched, as
    -- upstream's fetchers add theirs in any mode, add a copy of a store
    -- path that has references, as upstream's @addPath@ adds one in any
    -- mode, and realise an output a context names.  What else evaluation
    -- computed is named and never written.  The operations' build
    -- refuses every substitution and builds an output that may not be
    -- substituted, as upstream's read-only evaluation realises one: a
    -- 'Nix.Store.Ops.withLocalStore' under
    -- 'Nix.Builder.RefuseSubstitution'.  What a fetcher fetched
    -- reaches the store as 'soEvalWrites' says: written in its directory
    -- by the session, or handed to the store as it is made.
    ReadOnlySession !(StoreQueries IO) !(StoreOps IO)
  | -- | One the session also adds what evaluation made to, and builds what
    -- a context names in, as @nova-nix build@ does.  What evaluation
    -- writes reaches the store as 'soEvalWrites' says: written in the
    -- store's directory by the session and added with the rest, or handed
    -- to the store as it is made.
    ReadWriteSession !(StoreOps IO)

-- | Run an action in an evaluation session: the C data layer's arena is
-- set up under the session's policy when no session holds it already,
-- the session's state is made over the settings, as 'newEvalStateWith'
-- makes one but with the bundled expressions they name, and the action
-- runs with it.  As the session ends, by returning or by an exception, it
-- forgets the roots it registered, and the outermost session tears the
-- arena down, freeing every C object its evaluations made.  A nested
-- session shares the arena of the session around it, and with it the
-- names that session interned as it started.  Nothing made in a session
-- is used after it ends: no value, environment or thunk outlives its
-- arena.
withEvalSession :: SessionSettings -> (EvalState -> IO a) -> IO a
withEvalSession settings action = withArena (bracket crootsMark crootsRelease (const session))
  where
    session = do
      searchPaths <- sessionSearchPath settings
      newSessionState (sessionLogger settings) (sessionPolicy settings) searchPaths (sessionCorepkgs settings) (sessionFlakeRegistries settings) (sessionStore settings) (sessionStoreDir settings) (sessionBaseDir settings) >>= action
    withArena body = do
      live <- arenaLive
      if live then body else withRegions (sessionRegions settings) (bracket_ (arenaInit (sessionPolicy settings)) arenaDestroy body)

-- | The search path @NIX_PATH@ gives ('nixPathValue'), none when it is
-- unset.  It holds no @-I@ entry, no entry of the @nix-path@ setting and
-- no default entry; the command line's lookup path is made by
-- "Nix.SearchPath".
nixPathSearchPath :: IO [Thunk]
nixPathSearchPath = nixPathValue >>= maybe (pure []) parseNixPath

-- | The base environment a session evaluates a file in: every name
-- upstream's base environment binds ('Nix.Builtins.builtinEnv').
evalBaseEnv :: EvalState -> Env
evalBaseEnv = esBaseEnv

-- | The search path the session was started with, the one
-- @builtins.nixPath@ holds.
evalSearchPath :: EvalState -> [Thunk]
evalSearchPath = esSearchPaths

-- | The bytes of @NIX_PATH@, unchanged, as upstream reads them, and
-- 'Nothing' when it is unset.  A variable set to nothing is a value: an
-- empty lookup path, which replaces what @nix.conf@ gave.  The one
-- refusal is a Windows @NIX_PATH@ holding an unpaired UTF-16 surrogate,
-- which has no UTF-8 form and raises an 'IOException'.
nixPathValue :: IO (Maybe BS.ByteString)
nixPathValue =
  lookupEnvBytes nixPathVar >>= \case
    EnvUnset -> pure Nothing
    EnvValue value -> pure (Just value)
    EnvUnpairedSurrogate ->
      ioError (userError "NIX_PATH holds an unpaired UTF-16 surrogate, which has no UTF-8 form")

-- | The state of a session, made in the session already open: what
-- 'withEvalSession' makes for a new one, and a caller already inside one
-- can make another with.  The call-depth ceiling and the download transfer
-- policy start at upstream's defaults; a caller with configured ones
-- replaces 'esCallDepth' and 'esTransferPolicy'.  It has no bundled
-- @\<nix/*\>@ expressions ('corepkgsDir') and no flake registry: a session
-- gets those its settings name ('sessionCorepkgs',
-- 'sessionFlakeRegistries').
--
-- Under a restricting policy, the roots it should admit are seeded with
-- 'allowEvalPath' before evaluation starts, as upstream's constructor
-- allows its lookup path.  The base environment is built here, in the C
-- data layer, so this runs in a session ('withEvalSession'), whose roots
-- the base environment joins, and the search path with it, through
-- @builtins.nixPath@.
newEvalStateWith :: Logger -> EvalPolicy -> [Thunk] -> SessionStore -> SP.StoreDir -> FilePath -> IO EvalState
newEvalStateWith logger policy searchPaths = newSessionState logger policy searchPaths Nothing Map.empty

-- | 'newEvalStateWith' with the directory of the bundled expressions, if
-- there is one ('sessionCorepkgs'), and the flake registries
-- ('sessionFlakeRegistries').
newSessionState :: Logger -> EvalPolicy -> [Thunk] -> Maybe BS.ByteString -> Map RegistryKind RegistrySource -> SessionStore -> SP.StoreDir -> FilePath -> IO EvalState
newSessionState logger policy searchPaths corepkgs registries store storeDir baseDir = do
  registryEntries <- newIORef Map.empty
  cache <- newIORef Map.empty
  drvCache <- newIORef Map.empty
  drvClosure <- newIORef Map.empty
  srcCache <- newIORef Map.empty
  storeWriteCache <- newIORef Map.empty
  storeReferenceCache <- newIORef Map.empty
  searchPathEntries <- newIORef Map.empty
  copyPaths <- newIORef Set.empty
  fetchedInputs <- newIORef Map.empty
  warnedFiles <- newIORef Set.empty
  fetched <- newIORef Set.empty
  allowedPaths <- newIORef noAllowedPaths
  added <- newIORef Set.empty
  now <- floor <$> getPOSIXTime :: IO Int64
  baseEnv@(Env baseEnvPtr) <- builtinEnv policy now searchPaths
  crootsAddEnv baseEnvPtr
  regions <- regionsRunning
  pure
    EvalState
      { esImportCache = cache,
        esBaseEnv = baseEnv,
        esRootNames = rootScopeNames policy,
        esDrvModuloCache = drvCache,
        esDrvClosure = drvClosure,
        esSourcePathCache = srcCache,
        esSourceCopyPaths = copyPaths,
        esStoreWriteCache = storeWriteCache,
        esStoreReferences = storeReferenceCache,
        esSearchPathEntries = searchPathEntries,
        esFetchedEntries = FetchEntries,
        esFlakeRegistries = registries,
        esRegistryEntries = registryEntries,
        esFetchedInputs = fetchedInputs,
        esWarnedFiles = warnedFiles,
        esFetched = fetched,
        esBaseDir = baseDir,
        esStoreDir = storeDir,
        esTimestamp = now,
        esSearchPaths = searchPaths,
        esCorepkgs = corepkgs,
        esCallDepth = topLevelCallDepth defaultMaxCallDepth,
        esTransferPolicy = defaultTransferPolicy,
        esDownloadCache = pure Nothing,
        esAccessTokens = mempty,
        esPolicy = policy,
        esRegions = regions,
        esApplicationForce = Nothing,
        esAllowedPaths = allowedPaths,
        esStore = store,
        esAdded = added,
        esLogger = logger
      }

-- | Grant access to a path prefix, as upstream Nix grants one: the
-- caller seeds the search path roots before evaluation, and the instance
-- adds every store object the evaluation copies, fetches or writes, and
-- the closures of the outputs it realises.  Like upstream's, this
-- is a no-op when nothing restricts access, so an unrestricted evaluation
-- does not accumulate a set it never consults.  The prefix is allowed on
-- the drive its reads open ('locatedPath'), the form every check uses.
allowEvalPath :: EvalState -> Text -> IO ()
allowEvalPath st path =
  when (pathsRestricted (esPolicy st)) $
    modifyIORef' (esAllowedPaths st) (allowPathIn (locatedPath st path))

-- | Path-value text as the policy checks it: canonical, and on the drive
-- this evaluation's store directory puts it on ('SP.qualifyPathText'),
-- so a check and the read it guards ('evalStoreTextPath') name one file.
locatedPath :: EvalState -> Text -> Text
locatedPath st = SP.qualifyPathText (esStoreDir st) . canonPathValue

-- ---------------------------------------------------------------------------
-- Search path entries
-- ---------------------------------------------------------------------------

-- | A search path entry's path as a lookup reads it: made absolute against
-- the working directory when it is relative, and collapsed, as upstream's
-- @rootPath@ makes it (@absPath@), and on the store's drive when it is
-- rooted with none ('searchPathEntryText').  The bytes are kept, a byte
-- with no UTF-8 reading included; bytes no host path holds are given back
-- as they are.
searchPathRootBytes :: SP.StoreDir -> BS.ByteString -> IO BS.ByteString
searchPathRootBytes storeDir path = do
  cwd <- OsDir.getCurrentDirectory
  pure (fromMaybe qualified (hostPathFromBytes qualified >>= hostPathBytes . absolutePath cwd))
  where
    qualified = either (const path) (TE.encodeUtf8 . searchPathEntryText currentHost storeDir) (TE.decodeUtf8' path)

-- | A search path entry's text before a relative one is made absolute,
-- on the host given.  Upstream makes every entry a canonical absolute
-- path, the form a path value has, so a rooted entry with no drive is
-- read as a path value is ('locatedPath'): canonical ('canonPathValueOn'),
-- so a drive where its first component stands is that drive's root, and
-- then on the store's drive ('SP.qualifyPathText').  Any other entry is
-- left to the host's own collapse: one led by a drive, a UNC or device
-- path, which a path value cannot spell, and a relative one, which is
-- made absolute first.
searchPathEntryText :: Host -> SP.StoreDir -> Text -> Text
searchPathEntryText host storeDir entry = case T.unpack (T.take 2 entry) of
  [lead] | separates lead -> located
  [lead, next] | separates lead, not (separates next) -> located
  _ -> entry
  where
    separates c = case host of
      PosixHost -> c == '/'
      WindowsHost -> c == '/' || c == '\\'
    located = SP.qualifyPathText storeDir (canonPathValueOn host entry)

-- | Allow and resolve every search path root as the session starts under
-- a restricting policy, as upstream's constructor does with each
-- (@resolveLookupPathPath@ with @initAccessControl@ in eval.cc): the
-- bundled expressions' directory is allowed, as upstream's corepkgs are
-- always readable, then each root is resolved in turn, a root the search
-- path reaches as a path allowed before it is looked for
-- ('resolveEntry').  A root that is not there is warned of now, whether or
-- not a lookup reaches it, and the answer is kept for the lookups; a
-- @flake:@ root that cannot be resolved fails the start, as upstream's
-- hook fails its constructor.  A no-op when nothing restricts access.
resolveSearchPathRoots :: EvalIO ()
resolveSearchPathRoots = do
  st <- EvalIO ask
  when (pathsRestricted (esPolicy st)) $ do
    traverse_ (allowSpellings . bytesToTextLossy) (mfilter (isRight . TE.decodeUtf8') (esCorepkgs st))
    searchPathRoots (esSearchPaths st) >>= mapM_ (resolveEntry StartingRoot)

-- | How a search path entry is looked for: under the policy's access
-- check, as a lookup that reaches it looks, or as a root the session
-- starts with, which upstream allows before it looks.
data EntryAccess = CheckedEntry | StartingRoot

-- | What a search path entry's path names, upstream's
-- @resolveLookupPathPath@ (eval.cc), the answer kept by the entry's bytes
-- for the rest of the evaluation ('resolveSearchPathEntry').  A @flake:@
-- entry is resolved by upstream's lookup path hook for the scheme
-- ('resolveFlakeEntry'), and a refusal there keeps nothing.  An entry
-- upstream downloads is downloaded and unpacked, and its store path is
-- the answer, not allowed, as upstream does not allow it; one whose
-- download fails is warned of and then looked for as a path, as upstream
-- looks for it next.  A warning names the entry by its UTF-8 reading,
-- U+FFFD where it has none.
resolveEntry :: EntryAccess -> BS.ByteString -> EvalIO (Maybe BS.ByteString)
resolveEntry access entry = do
  st <- EvalIO ask
  known <- EvalIO (liftIO (readIORef (esSearchPathEntries st)))
  case Map.lookup entry known of
    Just resolved -> pure resolved
    Nothing -> do
      when (esFetchedEntries st == RefuseFetchedEntries && (isJust (nixPathFlakeRef entry) || isNixPathDownload entry)) $
        throwOutside ("the search path entry '" <> bytesToTextLossy entry <> "' would be fetched with no hash to hold it to")
      resolved <- case nixPathFlakeRef entry of
        Just ref -> Just <$> resolveFlakeEntry ref
        Nothing -> do
          downloaded <- if isNixPathDownload entry then downloadEntry entry else pure Nothing
          maybe (lookForPath st) (pure . Just) downloaded
      EvalIO (liftIO (modifyIORef' (esSearchPathEntries st) (Map.insert entry resolved)))
      pure resolved
  where
    -- A root no host path spells names nothing on this host, so it is
    -- not there, and is neither allowed nor walked: on Windows, whose
    -- paths are UTF-16, bytes with no UTF-8 reading are such a root, and
    -- on POSIX, whose paths are bytes, none is.
    lookForPath st = do
      root <- wrapIO (searchPathRootBytes (esStoreDir st) entry)
      present <-
        if isJust (hostPathFromBytes root)
          then do
            search <- case access of
              StartingRoot -> allowRoot root
              CheckedEntry -> pure FilteredSearch
            searchPathRootExists search root
          else pure False
      unless present $
        warnMessage ("Nix search path entry '" <> bytesToTextLossy entry <> "' does not exist, ignoring")
      pure (if present then Just root else Nothing)

-- | How a search path root is looked for once it is absolute: through
-- the policy's access check, which is upstream's own rule, or past it,
-- for a root allowed under the spelling its links resolve to
-- ('allowRoot'), which the walk then reaches whatever it passes on the
-- way.
data RootSearch = FilteredSearch | OpenSearch

-- | Whether something is at a search path entry's absolute path, every
-- symlink followed, as upstream's @resolveLookupPathPath@ (eval.cc) asks
-- @pathExists@ of it: below a directory that cannot be searched the
-- lookup fails there, as the walk does ('linkAt').  The links are
-- followed by the readers' own walk over the root's bytes
-- ('walkLinks'), so a root with no UTF-8 reading is walked like any
-- other ('throughText').  Through the access check the path itself is
-- refused unless the policy allows it, there or not, as upstream's
-- @checkAccess@ refuses it, so no answer is kept, and then upstream's
-- filtering accessor decides (@FilteringSourceAccessor::maybeLstat@ and
-- @pathExists@ in filtering-source-accessor.cc): a link whose target
-- the policy does not allow leads nowhere, so the root is not there,
-- and links that go round inside what is allowed are refused as a loop.
searchPathRootExists :: RootSearch -> BS.ByteString -> EvalIO Bool
searchPathRootExists search root = do
  st <- EvalIO ask
  let start = throughText (locatedPath st) root
  reachable <- case search of
    FilteredSearch -> rootAllowed st start
    OpenSearch -> pure True
  if reachable
    then walkLinks ResolveFull neverRefused start >>= walkedHolds Dir.doesPathExist . either absurd id
    else pure False
  where
    rootAllowed st start
      | pathsRestricted (esPolicy st) = do
          allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
          accessWalkedDirect start
          isRight <$> walkLinks ResolveFull (refusalOutside st allowed) start
      | otherwise = pure True

-- | Bytes held from outside the value domain, a search path root or a
-- registry file's path, as a walk starts from them: rewritten as the
-- path value that spells them when they have a UTF-8 reading, and the
-- bytes they are when they have none, which no text could give back.
throughText :: (Text -> Text) -> BS.ByteString -> BS.ByteString
throughText rewritten bytes = either (const bytes) (TE.encodeUtf8 . rewritten) (TE.decodeUtf8' bytes)

-- | The store path of what an entry upstream downloads names, downloaded
-- from its URL ('resolvePseudoUrl') and unpacked as upstream's
-- @downloadTarball@ does it, as @source@; or, when that fails, nothing,
-- with upstream's warning.  The URL is parsed first, as upstream's
-- tarball fetcher parses it, the parser's warnings given, and one the
-- parser refuses is not downloaded ('tarballUrl').  An entry with no
-- UTF-8 reading cannot be downloaded here.  Like upstream's, the
-- download is not held to @allowed-uris@.
downloadEntry :: BS.ByteString -> EvalIO (Maybe BS.ByteString)
downloadEntry entry = case TE.decodeUtf8' entry of
  Left _ -> failed
  Right path -> do
    let (parsed, warnings) = runChecked (tarballUrl (resolvePseudoUrl path))
    mapM_ warnMessage warnings
    either (const failed) download parsed
  where
    download url = fetchArchive ServedTree url (const (Right "source")) heldToNothing >>= either (const failed) (pure . Just . TE.encodeUtf8 . fst)
    failed = Nothing <$ warnMessage ("Nix search path entry '" <> bytesToTextLossy entry <> "' cannot be downloaded, ignoring")

-- | Allow a root as upstream's constructor allows one: the root, and the
-- closure the store reports for the store path it is in, if it is in the
-- store (@allowPath@ and @allowClosure@ in eval.cc).  The root is allowed
-- under its given spelling and under its resolved one, and the closure of
-- either in the store: the access walk follows symlinks, so a root
-- reached through a symlinked directory (macOS's @/tmp@ is
-- @/private/tmp@) is checked under the resolved spelling, where upstream
-- allows only the given one and refuses the read, a mismatch between its
-- own allow list and walk rather than a rule worth keeping.  The answer
-- is how the root is then looked for.  One with a resolved spelling is
-- reached whatever its links pass, and this is where nova-nix reads
-- what upstream does not: upstream looks for the root through its
-- filtering accessor, so a root whose links pass a place the policy
-- does not allow is not there to it, and here it is read under the
-- spelling they resolve to.  That holds for every root the walk
-- resolves, so for a chain of links up to the walk's bound, past the
-- host's own, and for a target that passes a name that is not there
-- and leaves it again with @..@, which the walk resolves lexically
-- and a host that looked the name up would not.  A root with no
-- resolved spelling, its links a loop or leading to a path no text
-- spells, is allowed as upstream allows it, under the given spelling
-- alone, and looked for as upstream looks.  A root with no UTF-8
-- reading allows nothing: allowed paths are text, so no read can name
-- it, and a lossy spelling would allow a different path.
allowRoot :: BS.ByteString -> EvalIO RootSearch
allowRoot root = case TE.decodeUtf8' root of
  Left _ -> pure OpenSearch
  Right text -> do
    (given, resolved) <- allowSpellings text
    st <- EvalIO ask
    -- A given root in the store directory names a store path, as
    -- upstream's toStorePath reads it, and one that cannot fails the
    -- start in its words; the resolved spelling is this evaluator's own
    -- and names one only when it can.
    traverse_ refuseBaseName (storeBaseName (canonPathValue text))
    let inStore = mapMaybe (SP.parseStorePathPrefix SP.defaultStoreDir) (given : maybeToList resolved)
    allowClosures (snd (sessionQueries (esStore st))) inStore >>= either (throwRefusal contextRefusalMessage) pure
    pure (if isJust resolved then OpenSearch else FilteredSearch)
  where
    storeBaseName path = mfilter (not . T.null) (T.takeWhile (/= '/') <$> T.stripPrefix (SP.defaultStoreDirText <> "/") path)
    refuseBaseName = either throwOutside (const (pure ())) . SP.storePathFromBaseName

-- | Allow an absolute path under its given spelling and the one its
-- symlinks resolve to, giving the given one and the resolved one.  The
-- links are followed by the readers' own walk ('walkPath'), so the
-- spelling allowed is the one a read comes to.  A path whose links go
-- past the walk's bound has no resolved spelling, and neither has one
-- they lead to that no text spells.
allowSpellings :: Text -> EvalIO (Text, Maybe Text)
allowSpellings given = do
  st <- EvalIO ask
  walked <- walkPath hostPathRules ResolveFull neverRefused linkAt (TE.encodeUtf8 (locatedPath st given))
  let resolved = either (const Nothing) (either (const Nothing) Just . TE.decodeUtf8') walked
      canonical = canonPathValue given
  (canonical, resolved) <$ mapM_ allowPath (canonical : maybeToList resolved)

-- | The store path a @flake:@ search path entry resolves to, as upstream's
-- lookup path hook for the scheme resolves one: the entry's flake reference
-- ('parseFlakeEntry'), looked up in the flake registries
-- ('registryFlake'), and fetched into the store.  A tree the store
-- holds already under the input's NAR hash is taken with no fetch, and one
-- that is fetched is held to it, as older upstream releases hold it and newer
-- ones do not in a lookup; a path's hash is read and not held to, as those
-- newer releases have it.  The entry is the flake's tree, whatever directory
-- of it holds the flake.
resolveFlakeEntry :: BS.ByteString -> EvalIO BS.ByteString
resolveFlakeEntry ref = do
  input <- flakeInput <$> (parseFlakeEntry ref >>= registryFlake AllRegistries)
  shown <- inputUrlText input
  let fetching = addErrorTrace (fetchingInput shown)
  declared <- fetching (inputFeatureAttr inputNarHash input)
  let hold = fetching . holdToNarHash ExpectsGiven shown declared
      looked = do
        held <- maybe (pure Nothing) (heldInput input) declared
        fetched <- maybe (rememberedInput input (schemeTree shown hold input)) pure held
        fetchedPath fetched <$ hold (fetchedNarHash fetched)
  TE.encodeUtf8 <$> case inputScheme input of
    Just SchemePath -> fetching (sourceAt shown input >>= sourceEntry >>= fmap fst . storeFetched "source")
    _ -> looked

-- | What the session reads an input under: its experimental features, and
-- the host's rules for what a path is.
flakeInputContext :: EvalIO InputContext
flakeInputContext = do
  st <- EvalIO ask
  pure (InputContext (epExperimentalFeatures (esPolicy st)) hostPathRules (epForgeArchives (esPolicy st)))

-- | An input fetched as its scheme fetches one ('schemeTree').  A final
-- input's tree that the store holds under its NAR hash already is taken with
-- no fetch, since such an input's attributes are all there is to know of it;
-- any other's is not, as only the fetch finds the rest out.
fetchedTree :: Input -> EvalIO FetchedInput
fetchedTree input = do
  shown <- inputUrlText input
  let fetching = addErrorTrace (fetchingInput shown)
      -- Read once there is a tree to hold to it, since a scheme refuses other
      -- attributes first.
      hold digest = do
        declared <- fetching (inputFeatureAttr inputNarHash input)
        holdToNarHash ExpectsFetched shown declared digest
  held <- fetching $ do
    final <- inputAttr isFinalInput input
    declared <- if final then inputFeatureAttr inputNarHash input else pure Nothing
    maybe (pure Nothing) (heldInput input) declared
  maybe (schemeTree shown hold input) pure held

-- | An input's tree, fetched as given unless it was fetched before in this
-- evaluation.
rememberedInput :: Input -> EvalIO FetchedInput -> EvalIO FetchedInput
rememberedInput input fetch = do
  cell <- EvalIO (asks esFetchedInputs)
  EvalIO (liftIO (Map.lookup input <$> readIORef cell)) >>= \case
    Just fetched -> pure fetched
    Nothing -> do
      fetched <- fetch
      fetched <$ EvalIO (liftIO (modifyIORef' cell (Map.insert input fetched)))

-- | The tree the store holds under an input's name and the NAR hash of the
-- digest given, if it holds one.
heldInput :: Input -> BS.ByteString -> EvalIO (Maybe FetchedInput)
heldInput input digest = do
  name <- inputStep (const (treeName input))
  held <- heldPinnedPath name NarIngestion Set.empty (Just digest)
  pure ((\path -> FetchedInput path digest (notFinalInput input) Nothing) <$> held)

-- | An input, named by its URL, as its fetch found it to be, given the
-- digest of its tree's NAR, once that is held to what the input says of
-- itself, as upstream holds it as the fetch ends: a final input to every
-- attribute it has, and any other to its NAR hash and its revision.  The hash
-- is held to where the scheme hashes the tree itself, as upstream's tarball
-- and file schemes do; any other tree is held to it once an evaluation is
-- given it ('Nix.Eval.fetchInput').
settledInput :: Text -> Input -> BS.ByteString -> Input -> EvalIO Input
settledInput shown input digest found = do
  final <- inputAttr isFinalInput input
  declared <- inputFeatureAttr inputNarHash input
  -- A final input's hash is compared as the digest it is, whichever way it is
  -- spelled, and one that is held to elsewhere is not found to differ here.
  let known = if hashed then withNarHash found digest else maybe found (withNarHash found) declared
  if final
    then notFinalInput <$> inputStep (const (heldToFinal (maybe input (withNarHash input) declared) known))
    else do
      when hashed (holdToNarHash ExpectsGiven shown declared digest)
      asked <- inputFeatureAttr inputRev input
      for_ asked $ \rev -> do
        settled <- inputFeatureAttr inputRev found
        unless (settled == Just rev) $ do
          named <- inputUrlText (withNarHash found digest)
          throwOutside ("'rev' attribute mismatch in input '" <> named <> "', expected " <> bytesToHexText (snd rev))
      pure found
  where
    hashed = inputScheme input `elem` [Just SchemeTarball, Just SchemeFile]
    withNarHash given hash = given {inputAttrs = Map.insert "narHash" (AttrString (narHashText hash)) (inputAttrs given)}

-- | The name an input's tree is stored under, as text.
treeName :: Input -> Checked Text
treeName input = inputName (inputAttrs input) >>= either (const (refuse "the name of an input: invalid UTF-8 in string")) pure . TE.decodeUtf8'

-- | An input's tree, fetched as upstream's fetcher for its scheme fetches
-- it, under the line naming the input, held to what the input says of itself
-- ('settledInput'), and allowed, as upstream allows what it fetches.
--
-- Nothing of a tree that is refused for its NAR hash is to stay behind in the
-- store.  So a tarball and a file, which upstream holds to the hash as it
-- fetches them, are held to it before any of the tree is stored, and so are a
-- path and a forge's archive, by the action given, whose failure does not get
-- the line.  Upstream stores a path and a file first.  A Git tree is stored
-- first here, and held to its hash by the caller.
schemeTree :: Text -> (BS.ByteString -> EvalIO ()) -> Input -> EvalIO FetchedInput
schemeTree shown hold input = addErrorTraceBut (fetchingInput shown) $ \apart -> case inputScheme input of
  Just SchemePath -> pathTree shown (apart . hold) input
  Just SchemeTarball -> tarballTree shown input
  Just SchemeFile -> fileTree shown input
  Just SchemeGit -> do
    fetched <- fetchGitTree input
    known <- settledInput shown input (fetchedNarHash fetched) (fetchedInput fetched)
    final <- inputAttr isFinalInput input
    -- A final input has no count but the one it gives.
    pure fetched {fetchedInput = known, fetchedUncounted = if final then Nothing else fetchedUncounted fetched}
  Just SchemeMercurial -> throwOutside "nova-nix does not fetch Mercurial repositories"
  Just SchemeIndirect -> throwOutside (lookupNotAllowed shown)
  _ -> maybe unsupported (\repository -> forgeTree shown (apart . hold) repository input) (forgeRepository input)
  where
    unsupported = throwOutside ("cannot fetch unsupported input '" <> attrsJsonText (inputAttrs input) <> "'")

-- | 'addErrorTrace', except for a failure of the action that the function
-- given runs: that one keeps the lines it has.  A flag tells the two apart,
-- since the failure passes through the whole fetch as it was raised.
addErrorTraceBut :: Text -> ((EvalIO () -> EvalIO ()) -> EvalIO a) -> EvalIO a
addErrorTraceBut line fetch = do
  failedApart <- EvalIO (liftIO (newIORef False))
  let apart = handleEvalFailure (\again -> EvalIO (liftIO (writeIORef failedApart True)) *> again)
  handleEvalFailure
    ( \again -> do
        kept <- EvalIO (liftIO (readIORef failedApart))
        if kept then again else addErrorTrace line again
    )
    (fetch apart)

-- | The tree of a @path@ input: what is at the path ('sourceAt'), last
-- modified when the newest of its nodes was, unless the input gives a time;
-- but a tree the store holds as a source is upstream's as it is, with no
-- time.
pathTree :: Text -> (BS.ByteString -> EvalIO ()) -> Input -> EvalIO FetchedInput
pathTree shown hold input = do
  source <- sourceAt shown input
  modified <-
    inputAttr (maybeIntAttr "lastModified") input >>= \case
      Just given -> pure given
      Nothing
        | saStored source -> pure 0
        | otherwise -> fromIntegral <$> wrapIO (newestModification (saFile source))
  entry <- sourceEntry source
  let nar = NAR.serialise entry
      digest = sha256Digest nar
  hold digest
  known <- settledInput shown input digest input {inputAttrs = Map.insert "lastModified" (AttrInt modified) (inputAttrs input)}
  path <- storeNar Fetched "source" Set.empty Nothing entry nar
  pure (fetchedAs known (path, digest))

-- | What a @path@ input names: its path, the file that is read for it, and
-- whether that is a source the store holds.
data SourceAt = SourceAt
  { saPath :: !Text,
    saFile :: !FilePath,
    saStored :: !Bool
  }

-- | What is at the path a @path@ input gives, made canonical lexically before
-- anything is read, as it is, a symlink as a symlink, past the access checks
-- and from the host's file system, a path with no drive on the store's
-- ('locatedPath'), or from the store where the store holds it as a source.  A
-- path that cannot be reached is refused as upstream's open of it refuses it
-- ('openingFileMessage').
sourceAt :: Text -> Input -> EvalIO SourceAt
sourceAt shown input = do
  st <- EvalIO ask
  declared <- inputAttr (strAttr "path") input
  path <- canonPathValue <$> either (const (throwOutside ("cannot fetch input '" <> shown <> "': its path has no UTF-8 reading"))) pure (TE.decodeUtf8' declared)
  unless (isAbsolutePath currentHost path) $ throwOutside ("cannot fetch input '" <> shown <> "' because it uses a relative path")
  stored <- case SP.parseStorePath SP.defaultStoreDir path of
    Just sp | SP.spName sp == "source" -> storePathHeld sp
    _ -> pure False
  file <- if stored then evalStoreTextPath path else pure (T.unpack (locatedPath st path))
  wrapIO (try (statSource file)) >>= either (throwOutside . openingFileMessage path) pure
  pure (SourceAt path file stored)

-- | The tree at what a @path@ input names.
sourceEntry :: SourceAt -> EvalIO NAR.NarEntry
sourceEntry source = do
  caseHack <- readCaseHack (saPath source)
  fst <$> serialiseSource HostSource (saPath source) caseHack (saFile source)

-- | The newest time a node of the tree at a path was last modified, in
-- seconds since the epoch, or 0 where none is later than that.
newestModification :: FilePath -> IO Int64
newestModification = go 0
  where
    go newest path = do
      !modified <- max newest <$> nodeModified path
      classifyNode path >>= \case
        DirectoryNode -> Dir.listDirectory path >>= foldM (\soFar name -> go soFar (path </> name)) modified
        _ -> pure modified

-- | The tree of a @tarball@ input, downloaded and unpacked, last modified
-- when its archive says, as a t'DatedTree' has it, unless the input gives a
-- time.  An archive that says nothing gives no time.  Where the server names
-- a URL the tarball stays at, the input is the tarball at that URL from then
-- on, with the attributes the URL gives and none of its own, its name among
-- them, which is how a server of a name whose contents change says what a
-- lock file is to hold.  A final input, which a lock file gives, keeps what it
-- says of itself, so its tree has its own name, by which the next fetch looks
-- for it in the store.
tarballTree :: Text -> Input -> EvalIO FetchedInput
tarballTree shown input = do
  url <- bytesToTextLossy <$> inputAttr (strAttr "url") input
  parsed <- inputStep (const (tarballUrl url))
  ctx <- flakeInputContext
  final <- inputAttr isFinalInput input
  let served = servedTarball ctx input
      stored found = if final then input else found
      settled downloaded = settledInput shown input (downloadedDigest downloaded)
      -- What reading the URL the server names warns of is told here alone,
      -- since a fetch holds what it gives once.
      hold downloaded = inputStep (const (served downloaded)) >>= void . settled downloaded
      nameOf downloaded = fst (runChecked (served downloaded >>= treeName . stored))
  (path, downloaded) <- fetchArchive ServedTree parsed nameOf hold >>= either throwFetchFailure pure
  allowPath path
  known <- either throwOutside (settled downloaded) (fst (runChecked (served downloaded)))
  pure (fetchedAs known (path, downloadedDigest downloaded))

-- | A @tarball@ input as its download was served: the tarball at the URL the
-- server says it stays at, where it names one, and last modified when the
-- archive says unless the input gives a time.
servedTarball :: InputContext -> Input -> Downloaded -> Checked Input
servedTarball ctx input downloaded = do
  named <- maybe (pure input) immutableTarball (downloadedImmutable downloaded)
  pure named {inputAttrs = dated (inputAttrs named)}
  where
    immutableTarball link = do
      named <- parseUrl Strict (TE.encodeUtf8 link) >>= inputFromUrl ctx RequireTree
      unless (inputScheme named == Just SchemeTarball) $
        refuse "tarball 'Link' headers that redirect to non-tarball URLs are not supported"
      pure named
    dated
      | downloadedModified downloaded == 0 = id
      | otherwise = Map.insertWith (\_ given -> given) "lastModified" (modifiedAttr downloaded)

-- | The tree of a @file@ input: the file its URL serves, which is no
-- executable.  The download is kept as @fetchurl@'s is.
fileTree :: Text -> Input -> EvalIO FetchedInput
fileTree shown input = do
  url <- bytesToTextLossy <$> inputAttr (strAttr "url") input
  name <- inputStep (const (treeName input))
  bytes <- fetchAllowedFile Nothing (void . settled) url name heldToNothing >>= either throwOutside readFileBytes
  known <- settled bytes
  fetchedAs known <$> storeFetched name (regularFile bytes)
  where
    settled bytes = settledInput shown input (sha256Digest (NAR.serialise (regularFile bytes))) input
    regularFile = NAR.NarRegular False

-- | The tree of a GitHub, GitLab or SourceHut input, fetched as the archive
-- the forge makes of its commit ('forgeCommit') and last modified when that
-- archive says.  The input then has the commit's revision and no ref.  Each
-- request to the forge shows it what the user's access tokens have for the
-- repository ('forgeCredential').
forgeTree :: Text -> (BS.ByteString -> EvalIO ()) -> ForgeRepository -> Input -> EvalIO FetchedInput
forgeTree shown hold repository input = do
  (warnings, credential) <- EvalIO (asks ((`forgeCredential` repository) . esAccessTokens))
  mapM_ warnMessage warnings
  commit <- forgeCommit credential repository input
  let archive given = inputStep (const (tarballUrl (bytesToTextLossy (archiveUrl given repository commit))))
  kept <- archive Nothing
  asked <- archive credential
  let settled downloaded = settledInput shown input (downloadedDigest downloaded) input {inputAttrs = found downloaded (inputAttrs input)}
      found downloaded = Map.insert "rev" (AttrString (commitRevision commit)) . Map.insert "lastModified" (modifiedAttr downloaded) . Map.delete "ref"
      held downloaded = void (settled downloaded) *> hold (downloadedDigest downloaded)
  (path, downloaded) <- fetchArchive (CommitTree (tarballUrlText kept) credential) asked (const (Right "source")) held >>= either throwFetchFailure pure
  allowPath path
  known <- settled downloaded
  pure (fetchedAs known (path, downloadedDigest downloaded))

-- | An input as it was fetched, given where its tree is and the digest of
-- the tree's NAR.
fetchedAs :: Input -> (Text, BS.ByteString) -> FetchedInput
fetchedAs input (path, digest) = FetchedInput path digest input Nothing

-- | When a download was last modified, as an input's attribute.
modifiedAttr :: Downloaded -> AttrValue
modifiedAttr = AttrInt . fromIntegral . downloadedModified

-- | The commit a forge's input is fetched at: the revision it gives, or
-- else the one its ref names, or its default branch, asked of the forge
-- ('refCommit') with the credential given.  A page the forge answers with is
-- kept as a file @fetchurl@ downloads is, so it is asked again only once that
-- is stale.
forgeCommit :: Maybe Credential -> ForgeRepository -> Input -> EvalIO Commit
forgeCommit credential repository input =
  inputFeatureAttr inputRev input >>= maybe asked (given . snd)
  where
    given = maybe (throwOutside "a forge's revision is a SHA-1") pure . commitFromDigest
    asked = do
      ref <- fromMaybe (TE.encodeUtf8 defaultFetchRef) <$> inputAttr (maybeStrAttr "ref") input
      shown <- inputUrlText input {inputAttrs = Map.insert "ref" (AttrString ref) (inputAttrs input)}
      refCommit readPage shown repository ref >>= either throwOutside pure
    readPage url = fetchAllowedFile credential heldToNothing (bytesToTextLossy url) "source" heldToNothing >>= either throwOutside readFileBytes

-- | The entries of every flake registry the session names
-- ('sessionFlakeRegistries'), in their order, each read once a session, as
-- upstream reads each once a process.  A registry file is
-- named, and read, by its path with its symlinks followed
-- ('resolvedRegistryPath'), as upstream reads it: one that is not there
-- holds none, and one whose status cannot be read fails the lookup; one
-- that is no regular file, a device included, or cannot be read, is
-- warned of in upstream's words; and one that holds what is no registry
-- is warned of ('readRegistry').
-- The global registry at a URL is downloaded without @allowed-uris@, as
-- upstream downloads it whenever it consults the registries, and is named
-- in a warning by its URL, where upstream names the copy it adds to its
-- store; a download that fails fails the lookup and is tried again by
-- the next.  A registry is read past the access checks, as upstream reads
-- it through the host's accessor.
flakeRegistries :: EvalIO Registries
flakeRegistries = do
  st <- EvalIO ask
  ctx <- flakeInputContext
  flip Map.traverseWithKey (esFlakeRegistries st) $ \kind source -> do
    known <- EvalIO (liftIO (readIORef (esRegistryEntries st)))
    case Map.lookup kind known of
      Just entries -> pure entries
      Nothing -> do
        entries <- registryEntries ctx source
        EvalIO (liftIO (modifyIORef' (esRegistryEntries st) (Map.insert kind entries)))
        pure entries
  where
    registryEntries _ (RegistryEntries given) = pure given
    registryEntries ctx (RegistryFile given) = do
      (path, found) <- resolvedRegistryPath given
      -- Bytes that name no file on this host name a registry that is
      -- not there.
      maybe (pure []) (wrapIO . OP.decodeFS >=> entriesIn ctx path) found
    registryEntries ctx (RegistryUrl url) =
      fetchUrlBytes url >>= either throwOutside (withWarnings . readRegistry ctx url)
    -- Upstream's pathExists, an lstat, then its read of a source file
    -- ('readRegularFile').
    entriesIn ctx path file = do
      let cannotRead reason = [] <$ warnMessage ("cannot read flake registry '" <> path <> "': error: " <> reason)
      wrapIO (try (statSource file)) >>= \case
        Left failure
          | absentPath failure -> pure []
          | otherwise -> throwOutside (sourceErrorMessage StatPath path failure)
        Right () ->
          wrapIO (try (readRegularFile file)) >>= \case
            Left failure -> cannotRead (sourceErrorMessage ReadFile path failure)
            Right Nothing -> cannotRead (notRegularFileMessage path)
            Right (Just bytes) -> withWarnings (readRegistry ctx path bytes)
    withWarnings (entries, warnings) = entries <$ mapM_ warnMessage warnings

-- ---------------------------------------------------------------------------
-- EvalIO newtype
-- ---------------------------------------------------------------------------

-- | IO evaluation monad.  Wraps @ReaderT EvalState IO@.
newtype EvalIO a = MkEvalIO (ReaderT EvalState IO a)

-- Every action is built through this pattern, never through MkEvalIO
-- itself, so that its state argument is marked one-shot: an evaluator
-- action runs once, so GHC may take the state and the IO world as
-- arguments together instead of returning a closure that waits for them,
-- and may move work into the action instead of keeping it outside to share
-- between runs that never happen.  This is the one-shot state monad trick
-- GHC's own IOEnv uses (Note [The one-shot state monad trick] in
-- GHC.Utils.Monad).  A derived instance would bypass the builder, so the
-- instances below are written out.  Under the specialisation below it
-- cuts the time of the benchmarks the cabal file names by 8 to 12% and
-- their allocation by 12 to 13%; on the unspecialised evaluator it
-- changes nothing, since every bind there is an unknown call through the
-- instance dictionary.
pattern EvalIO :: ReaderT EvalState IO a -> EvalIO a
pattern EvalIO {unEvalIO} <- MkEvalIO unEvalIO
  where
    EvalIO (ReaderT run) = MkEvalIO (ReaderT (oneShot run))

{-# COMPLETE EvalIO #-}

instance Functor EvalIO where
  fmap f (EvalIO m) = EvalIO (fmap f m)
  a <$ EvalIO m = EvalIO (a <$ m)

instance Applicative EvalIO where
  pure a = EvalIO (pure a)
  EvalIO f <*> EvalIO m = EvalIO (f <*> m)
  EvalIO m *> EvalIO k = EvalIO (m *> k)

instance Monad EvalIO where
  EvalIO m >>= k = EvalIO (m >>= unEvalIO . k)

  -- Not the default, which goes through '>>=' and loses its one-shot
  -- marking unless '>>=' is INLINE (Note [INLINE pragmas and (>>)] in
  -- GHC.Utils.Monad).
  (>>) = (*>)

-- ---------------------------------------------------------------------------
-- Specialisation
-- ---------------------------------------------------------------------------

-- The evaluator is written over any MonadEval and compiled that way, so
-- each of its binds and class methods is a call through the instance
-- dictionary.  These compile the entry points a caller runs in EvalIO
-- (evalParsed for this module's import and scopedImport and for the
-- executable's evaluation, evalBytecode for the executable's evaluation
-- that keeps its root environment for a census, eval for an expression
-- built by hand, --strict and attribute selection, and the lookup and the
-- call of a command line's target) for EvalIO alone, and the library's
-- specialisation flags carry that through everything they reach.  Each
-- pragma exports a rule that sends a call at EvalIO in any module
-- importing this one to that code.  The flags alone leave no rule for an
-- entry point small enough to be inlined here rather than specialised, as
-- eval is, so a caller in another module, the executable among them, would
-- run the dictionary-passing evaluator.
{-# SPECIALIZE evalParsed :: EvalIO Env -> ParsedSource -> EvalIO NixValue #-}

{-# SPECIALIZE eval :: Env -> Expr -> EvalIO NixValue #-}

{-# SPECIALIZE evalBytecode :: Env -> Word32 -> EvalIO NixValue #-}

{-# SPECIALIZE deepForce :: NixValue -> EvalIO () #-}

{-# SPECIALIZE selectAttrPath :: (NixValue -> EvalIO NixValue) -> Text -> NixValue -> EvalIO (Either Text NixValue) #-}

{-# SPECIALIZE autoCallFunction :: AutoArgs -> NixValue -> EvalIO NixValue #-}

{-# SPECIALIZE findInSearchPath :: [Thunk] -> BS.ByteString -> EvalIO Text #-}

-- ---------------------------------------------------------------------------
-- MonadEval instance
-- ---------------------------------------------------------------------------

instance MonadCData EvalIO where
  liftCData act = EvalIO (liftIO (runCData act))
  {-# INLINE liftCData #-}

instance MonadEval EvalIO where
  throwEvalError msg = EvalIO (liftIO (throwIO (NixEvalError ErrorUncatchable (untracedFailure msg) NotKept)))
  throwOutsideError status msg = EvalIO (liftIO (throwIO (NixEvalError ErrorOutside (EvalFailure [] msg status) NotKept)))
  throwImportRefusal msg = EvalIO (liftIO (throwIO (NixEvalError ErrorImport (untracedFailure msg) NotKept)))
  throwCatchableError msg = EvalIO (liftIO (throwIO (NixEvalError ErrorThrown (untracedFailure msg) NotKept)))
  abortEvaluation msg = EvalIO (liftIO (throwIO (NixAbortError (untracedFailure msg) Nothing NotKept)))
  abortReentered cell msg = EvalIO (liftIO (throwIO (NixAbortError (untracedFailure msg) (Just cell) NotKept)))

  failureOrigin (EvalIO action) = EvalIO $ do
    st <- ask
    result <- liftIO (try (try (runReaderT action st)))
    pure $ case result of
      Left (NixEvalError kind _ _) -> kindOrigin kind
      Right (Left NixAbortError {}) -> FromExpression
      Right (Right never) -> absurd never

  -- tryEval semantics: recover from a throw/assert only; an uncatchable
  -- eval error is rethrown (aborts are a separate exception type and
  -- never enter the 'try').
  catchEvalError (EvalIO action) = EvalIO $ do
    st <- ask
    result <- liftIO (try (runReaderT action st))
    case result of
      Left (NixEvalError ErrorThrown failure _) -> pure (Left (failureMessage failure))
      Left uncatchable -> liftIO (throwIO uncatchable)
      Right val -> pure (Right val)

  -- Over IO exceptions, so eval errors, aborts, and IO failures
  -- crossing 'wrapIO' all trigger the cleanup before propagating.
  onEvalError (EvalIO action) (EvalIO cleanup) = EvalIO $ do
    st <- ask
    liftIO (runReaderT action st `onException` runReaderT cleanup st)

  -- The line is made after the failure is caught, not in a handler,
  -- which would run it with asynchronous exceptions masked.
  addEvaluatedTrace onFailedLine (EvalIO line) (EvalIO action) = EvalIO $ do
    st <- ask
    result <- liftIO (try (try (runReaderT action st)))
    case result of
      Right (Right val) -> pure val
      Right (Left (NixAbortError failure named kept)) -> retrace st kept failure (\traced -> throwIO (NixAbortError traced named kept))
      Left (NixEvalError kind failure kept) -> retrace st kept failure (\traced -> throwIO (NixEvalError kind traced kept))
    where
      retrace st kept failure rethrow = do
        made <- liftIO (try (try (runReaderT line st)))
        let !context = case made of
              Right (Right text) -> text
              Right (Left (NixAbortError failed _ _)) -> onFailedLine (failureMessage failed)
              Left (NixEvalError _ failed _) -> onFailedLine (failureMessage failed)
        liftIO (addLine kept context failure >>= rethrow)

  -- The handler runs after the failure is caught, not in a handler of
  -- the exception, for the reason the line above is made so, and raises
  -- the failure again with the context it was raised with ('rethrowIO').
  -- An action that succeeds costs a catch frame, the closure @catch#@
  -- takes for the action and the @Right@ around its answer: the handler
  -- of the exception holds nothing, and the handler given, inlined, is
  -- code after the catch, which finds what it reads on the caller's stack.
  handleEvalFailure handler (EvalIO action) = EvalIO $ do
    st <- ask
    liftIO ((Right <$> runReaderT action st) `catchNoPropagate` caught) >>= \case
      Right val -> pure val
      Left failure -> unEvalIO (handler (EvalIO (liftIO (rethrowIO failure))))
    where
      caught :: ExceptionWithContext SomeException -> IO (Either (ExceptionWithContext SomeException) a)
      caught failure@(ExceptionWithContext _ raised)
        | isJust (fromException raised :: Maybe NixEvalError) = pure (Left failure)
        | isJust (fromException raised :: Maybe NixAbortError) = pure (Left failure)
        | otherwise = rethrowIO failure
  {-# INLINE handleEvalFailure #-}

  -- The line is made already, so it is added in the handler, which raises
  -- the failure again with the context it was raised with ('rethrowIO'),
  -- where a 'throwIO' would collect a new one.  An action that succeeds
  -- costs a catch frame and the two closures @catch#@ takes, the action
  -- and the handler that holds the line.
  addErrorTrace line (EvalIO action) = EvalIO $ do
    st <- ask
    liftIO (runReaderT action st `catchNoPropagate` retrace)
    where
      retrace :: ExceptionWithContext SomeException -> IO a
      retrace (ExceptionWithContext context raised)
        | Just (NixEvalError kind failure kept) <- fromException raised = do
            traced <- addLine kept line failure
            again (NixEvalError kind traced kept)
        | Just (NixAbortError failure named kept) <- fromException raised = do
            traced <- addLine kept line failure
            again (NixAbortError traced named kept)
        | otherwise = rethrowIO (ExceptionWithContext context raised)
        where
          again :: (Exception e) => e -> IO a
          again = rethrowIO . ExceptionWithContext context
  {-# INLINE addErrorTrace #-}

  -- An abort is another exception type and never enters the 'try'.
  addThrownTrace line (EvalIO action) = EvalIO $ do
    st <- ask
    liftIO (try (runReaderT action st)) >>= \case
      Right val -> pure val
      Left (NixEvalError ErrorThrown failure kept) -> liftIO $ do
        traced <- addLine kept line failure
        throwIO (NixEvalError ErrorThrown traced kept)
      Left uncatchable -> liftIO (throwIO uncatchable)

  withCallFrame (EvalIO action) = EvalIO $ do
    depth <- asks esCallDepth
    either
      (unEvalIO . throwOutside)
      (\deeper -> local (\s -> s {esCallDepth = deeper}) action)
      (enterCallFrame depth)

  -- A refused path reads as absent, as upstream's pathExists turns a
  -- RestrictedPathError into false.  The query decides the walk and the
  -- stat as prim_pathExists does: a plain path is resolved through its
  -- ancestors only and lstat'ed in place, so a symlink exists whatever
  -- it points at; a path that must be a directory is resolved fully and
  -- must stat as one.  A path below a directory that cannot be searched
  -- fails as the walk fails there.
  doesPathExist query path = case query of
    ExistsAsEntry -> resolved ResolveAncestors (fmap isJust . statWalked hostLstat)
    ExistsAsDirectory -> resolved ResolveFull (walkedHolds Dir.doesDirectoryExist)
    ExistsInPlace -> existsInPlace path
    where
      resolved mode holds = do
        allowed <- pathAllowed mode path
        if allowed then walkedPath mode path >>= holds else pure False

  resolveSearchPathEntry = resolveEntry CheckedEntry

  -- Upstream follows every symlink in the candidate, takes it when it is
  -- there and allowed, and refuses it when it is not allowed, there or
  -- not (findFile in eval.cc).  Below a directory that cannot be searched
  -- the lookup fails there, as pathExists does.
  searchPathCandidate candidate = do
    walked <- walkedPath ResolveFull candidate
    -- The answer is a path value, text, so a path no text spells is
    -- named by its lossy reading.
    let resolved = bytesToTextLossy walked
    accessPathDirect resolved
    present <- walkedHolds Dir.doesPathExist walked
    pure (if present then Just resolved else Nothing)

  listDirectory = listingOf statedEntries

  readDirEntries = listingOf listedEntries

  importFile rawPath = importedDerivation rawPath >>= maybe source pure
    where
      source = EvalIO (asks esBaseDir) >>= (`resolveImportTarget` rawPath) >>= importSource parsedOrRefused

  importFound file = foundImportTarget file >>= importSource parsedOrRefused

  importWrittenSet shown file =
    foundImportTarget file >>= importSource writtenOut >>= \case
      VAttrs set -> pure set
      _ -> refused
    where
      writtenOut outcome = do
        parsed <- parsedOrRefused (first (sourceErrorIn (SourceFile shown)) outcome)
        case parsedExpr parsed of
          EAttrs {} -> pure parsed
          _ -> refused
      refused :: EvalIO a
      refused = throwEvalError ("file '" <> shown <> "' must be an attribute set")

  -- Each cache that holds what the policy decided is the step's own.  The
  -- copies it makes are objects of the store like any other, which whoever
  -- registers them has to know of, so those join the session's.
  readingTree root (EvalIO action) = EvalIO $ do
    st <- ask
    allowed <- liftIO (newIORef (allowPathIn (locatedPath st root) noAllowedPaths))
    imports <- liftIO (newIORef Map.empty)
    entries <- liftIO (newIORef Map.empty)
    inputs <- liftIO (newIORef Map.empty)
    copies <- liftIO (newIORef Map.empty)
    copyPaths <- liftIO (newIORef Set.empty)
    let reading =
          st
            { esPolicy = (esPolicy st) {epPureEval = True, epImportFromDerivation = RefuseImportFromDerivation},
              esAllowedPaths = allowed,
              esImportCache = imports,
              esSearchPathEntries = entries,
              esFetchedEntries = RefuseFetchedEntries,
              esFetchedInputs = inputs,
              esSourcePathCache = copies,
              esSourceCopyPaths = copyPaths
            }
        joined cache own = readIORef own >>= modifyIORef' cache . flip (<>)
    liftIO (runReaderT action reading `finally` (joined (esSourcePathCache st) copies >> joined (esSourceCopyPaths st) copyPaths))

  treeLinkAt path = do
    accessPathDirect path
    located <- EvalIO (asks (TE.encodeUtf8 . (`locatedPath` path)))
    fromMaybe NoLink <$> statWalked (hostLinkAs (readTreeTarget hostPathRules)) located

  -- Upstream's getEnv answers empty under either setting
  -- (@prim_getEnv@: @restrictEval || pureEval ? "" : getEnv(name)@).
  -- The read cannot throw, so it needs no wrapIO.
  getEnvVar name = do
    policy <- EvalIO (asks esPolicy)
    if pathsRestricted policy
      then pure BS.empty
      else do
        found <- EvalIO (liftIO (lookupEnvBytes name))
        case found of
          EnvUnset -> pure BS.empty
          EnvValue value -> pure value
          EnvUnpairedSurrogate ->
            throwEvalError ("builtins.getEnv: the value of '" <> bytesToTextLossy name <> "' holds an unpaired UTF-16 surrogate, which has no UTF-8 form")

  lookupDrvHash key = EvalIO $ do
    ref <- asks esDrvModuloCache
    liftIO (Map.lookup key <$> readIORef ref)

  cacheDrvHash key val = EvalIO $ do
    ref <- asks esDrvModuloCache
    liftIO (modifyIORef' ref (Map.insert key val))

  recordDrvAterm key aterm = EvalIO $ do
    ref <- asks esDrvClosure
    liftIO (modifyIORef' ref (Map.insert key aterm))

  -- Read a .drv from the store on a modulo-hash cache miss (a cross-session or
  -- appendContext reference).  Mirrors the build side's readDrvFromStore: map
  -- to the on-disk path, read the raw bytes, parse the ATerm byte-level (env
  -- values keep arbitrary bytes).  A file that cannot be read is 'Nothing',
  -- which the caller turns into a loud modulo-hash error, and one that does
  -- not parse is the parser's refusal.
  readStoreDerivation sp = EvalIO $ do
    filePath <- asks ((`storeFilePath` sp) . esStoreDir)
    features <- asks (epExperimentalFeatures . esPolicy)
    result <- liftIO (try (readStoreFile filePath) :: IO (Either IOException BS.ByteString))
    pure $ case result of
      Left _ -> Nothing
      Right bytes -> Just (readStoredDerivation features sp bytes)

  -- Look up a derivation recorded earlier this session by its .drv path,
  -- reusing the esDrvClosure ATerm map (populated bottom-up by recordDrvAterm).
  -- This recovers an in-session all-outputs reference's output names without a
  -- disk read - the .drv is not written to the store until after evaluation.
  -- The recorded ATerm is read as the file of the path is, under no feature
  -- (the session holds no configuration for a recipe it wrote itself).
  lookupSessionDrv sp = EvalIO $ do
    ref <- asks esDrvClosure
    closure <- liftIO (readIORef ref)
    pure (readStoredDerivation noFeatures sp <$> Map.lookup (canonicalStorePathText sp) closure)

  storeReferences sp = do
    st <- EvalIO ask
    EvalIO (liftIO (sessionReferences st sp)) >>= \case
      Just refs -> pure (Right (Set.fromList refs))
      Nothing -> do
        known <- EvalIO (liftIO (readIORef (esStoreReferences st)))
        case Map.lookup sp known of
          Just refs -> pure (Right refs)
          Nothing -> do
            answer <- EvalIO (liftIO (tryJust synchronous (sqReferences (snd (sessionQueries (esStore st))) sp)))
            case answer of
              Right (Right found) -> Right found <$ EvalIO (liftIO (modifyIORef' (esStoreReferences st) (Map.insert sp found)))
              Right (Left failure) -> pure (Left failure)
              Left failure -> pure (Left (exceptionMessage failure))
    where
      synchronous :: SomeException -> Maybe SomeException
      synchronous err = maybe (Just err) (const Nothing) (fromException err :: Maybe SomeAsyncException)

  drvPathValid sp = do
    st <- EvalIO ask
    recorded <- EvalIO (liftIO (Map.member (canonicalStorePathText sp) <$> readIORef (esDrvClosure st)))
    if recorded
      then pure True
      else Set.member sp <$> validAmong (snd (sessionQueries (esStore st))) (Set.singleton sp)

  -- The store is asked about each path the session cannot answer itself:
  -- what evaluation fetched, or made in a read-write session, needs no
  -- answer.  A path that is not valid is refused before any derivation is
  -- read; each output's path is then read from its derivation, the one
  -- this session recorded or the store's, a derivation that does not read
  -- refusing the realisation, and the plan carried out
  -- ("Nix.Eval.RealiseContext"), after the warning it gives, as upstream
  -- warns before it builds.
  realiseContext ctx = do
    st <- EvalIO ask
    pending <- pendingPaths
    let request = contextRequest ctx
        (mode, queries) = sessionQueries (esStore st)
        asked = Set.fromList [path | path <- crPaths request, maybe True (\origin -> mode == ReadOnly && origin == Computed) (Map.lookup path pending)]
    valid <- validAmong queries asked
    case firstInvalidPath mode pending valid request of
      Just path -> pure (Left (PathNotValid path))
      Nothing -> runExceptT $ do
        located <- lift (traverse outputPathOf (crOutputs request))
        outputPaths <- Map.fromList . catMaybes <$> liftEither (sequenceA located)
        validOutputs <- lift (validAmong queries (Set.fromList (Map.elems outputPaths)))
        plan <- liftEither (planRealisation (epImportFromDerivation (esPolicy st)) mode pending (valid <> validOutputs) outputPaths request)
        lift (mapM_ warnMessage (planWarning plan))
        ExceptT (realisePlan (esStore st) queries plan)
    where
      -- The path of an output of a derivation, none when the store holds no
      -- file of the derivation or the derivation has no such output.
      outputPathOf named@(drv, output) = do
        recorded <- lookupSessionDrv drv
        derivation <- maybe (readStoreDerivation drv) (pure . Just) recorded
        pure $ case derivation of
          Just (Left failure) -> Left (RealisationFailed failure)
          Just (Right found) -> Right ((,) named . doPath <$> find ((== output) . doName) (drvOutputs found))
          Nothing -> Right Nothing

  -- A read-only session ensures nothing, as upstream's read-only
  -- evaluation skips ensurePath.  A read-write one asks its store to
  -- ensure every path but what evaluation made, which upstream's would
  -- have added as it made it, and this session adds before anything
  -- reads it.
  ensureStorePath sp = do
    st <- EvalIO ask
    case esStore st of
      ReadOnlySession _ _ -> pure ()
      ReadWriteSession ops -> do
        made <- isJust <$> pendingOrigin sp
        unless made (wrapIO (soEnsurePath ops sp) >>= either refused pure)
    where
      refused stop = let (message, status) = stopReported stop in throwOutsideError status (TE.decodeUtf8Lenient message)

  storeSourcePath given rawPath = do
    ref <- EvalIO (asks esSourcePathCache)
    -- Upstream names the copy a coercion makes by the path's base name,
    -- which for a path value, arriving canonicalized, is its last segment,
    -- and names the copy of a command's target by the name it asks for.
    let name = fromMaybe (canonBaseName rawPath) given
    cached <- EvalIO (liftIO (Map.lookup (rawPath, name) <$> readIORef ref))
    case cached of
      -- Allowed again, since the copy may be one that a step with an allow
      -- list of its own made ('readingTree').
      Just hit -> let held = canonicalStorePathText (scStorePath hit) in held <$ allowPath held
      Nothing -> do
        -- A root, which has no base name, is refused before its tree is
        -- read.  A name the store-path rules refuse is refused only once
        -- the tree is hashed, as upstream's is: the refusal names the path
        -- the copy would have had.
        when (T.null name) $
          throwEvalError ("cannot copy '" <> rawPath <> "' to the store: the path has no base name")
        -- The path with the links among its ancestors followed and its
        -- own left alone, under the path's own name, inside the store
        -- too: upstream's copyPathToStore stores
        -- path.resolveSymlinks(SymlinkResolution::Ancestors) under
        -- path.baseName() (eval.cc, 2.34.9 and later), so a path that is a
        -- link is copied as the link, and the policy walks no further, since
        -- upstream's accessor reads the link rather than following it.
        -- 2.24.9 resolved the path in full (copyPathToStore in eval.cc) and
        -- copied what a link points to; nova-nix follows the newest release.
        accessPathResolving ResolveAncestors rawPath
        walked <- walkedPath ResolveAncestors rawPath
        let resolvedText = bytesToTextLossy walked
        -- Read where the text names it and under the case-hack its
        -- volume needs, as copyPathToStore reads: a path inside the
        -- store is copied too, and store text names the store this
        -- evaluation was given, not the canonical directory.
        caseHack <- readCaseHack resolvedText
        resolvedSource <- walkedSource walked
        (entry, leftOut) <- serialiseSource CheckedSource resolvedText caseHack resolvedSource
        let nar = NAR.serialise entry
            narDigest = sha256Digest nar
        sp <- storePathOrThrow (makeFixedOutputPath name "sha256" NarIngestion narDigest)
        let spText = canonicalStorePathText sp
        if leftOut
          then do
            -- A copy that leaves entries out is the archive walked, not
            -- the tree, so it is written from the archive, as
            -- copyPathToStore writes one, and never read from the tree
            -- again.
            writtenFor Computed sp (pure (NarWrite name nar)) (placeEntry sp entry)
            recordStoreWrite Computed spText [] SP.WriteRecursive
          else
            -- The copy records the tree it was hashed from, so the build
            -- driver restores that tree rather than the path as written.
            do
              EvalIO (liftIO (modifyIORef' ref (Map.insert (rawPath, name) (SourceCopy sp resolvedText))))
              copyPaths <- EvalIO (asks esSourceCopyPaths)
              EvalIO (liftIO (modifyIORef' copyPaths (Set.insert sp)))
        -- The copy is readable afterwards, as upstream's copyPathToStore
        -- allows its destination.
        allowPath spText
        pure spText

  getCurrentTime = EvalIO (asks esTimestamp)

  currentDirectory = EvalIO (liftIO (canonPathValue . T.pack <$> Dir.getCurrentDirectory))

  writeToStore name contents refs = do
    -- Upstream's text-path scheme via makeTextPath - the same scheme .drv
    -- paths use, so it is parity-validated: type @text:<refs>@, flat
    -- sha256 of the contents, canonical store dir.  Construction also
    -- validates the name, so the write below never targets a path
    -- outside the store root.  The contents are the string's RAW BYTES,
    -- hashed and written as-is: no encoding step, and no text-mode IO
    -- (which would CRLF-translate on Windows and store bytes that no
    -- longer match the hash that named the path).
    sp <- storePathOrThrow (makeTextPath name (sha256Digest contents) refs)
    let storePath = canonicalStorePathText sp
    writtenFor Computed sp (pure (TextWrite name (Set.fromList refs) contents)) $ do
      filePath <- evalFilePath sp
      logger <- EvalIO (asks esLogger)
      -- Adopt an existing file only when its bytes are these bytes and the
      -- service can take it as its own: an interrupted earlier run can
      -- leave a truncated file here, which its path alone does not tell.
      -- Adopted or written, the file has the metadata upstream gives what
      -- builtins.toFile adds.
      wrapIO (placeFile logger filePath contents)
    recordStoreWrite Computed storePath refs SP.WriteText
    -- Upstream's toFile returns the path through allowAndSetStorePathString.
    allowPath storePath
    pure storePath

  scopedImportFile readScope rawPath = importedDerivation rawPath >>= maybe (readScope >>= (`scopedImportSource` rawPath)) pure

  readFileBytes path = do
    accessPath path
    walkedPath ResolveFull path >>= readWalkedFile

  -- An lstat of the path itself, no symlink walk: upstream's readFileType
  -- realises its argument without resolution, the allow list checks the
  -- path it is handed (so a refusal names the path asked for), and the
  -- posix accessor beneath refuses a symlink anywhere above it, in every
  -- mode, so the type of a path reached through a symlinked directory is
  -- never revealed.
  getFileType path = do
    accessPathDirect path
    refuseSymlinkedAncestor path
    evalStoreTextPath path >>= \resolved -> sourceIOReached InPlace StatPath (TE.encodeUtf8 path) (classifyPath resolved)

  -- The program starts with no descriptor of this process past its
  -- standard ones, as each program upstream runs starts ("Nix.Process"):
  -- a connection the HTTP client's pool keeps open stays this process's.
  -- Its streams are binary.  Its input is written on a thread of its own
  -- and its errors, where they are read, on another while its output is
  -- read here; a program that ends before it has read all its input
  -- leaves the rest unwritten.  A standard input or error the run gives
  -- the program as this process's own is left as it is ("Nix.Process").
  foldProgramOutput run start = wrapIO . foldHostProgram run start

  createScratchDir prefix = do
    dir <- T.pack <$> wrapIO (newScratchDirectory prefix)
    -- The evaluator's own scratch area, not ambient filesystem: what a
    -- fetch lands there is read back under the same rule that makes a
    -- fetched store path readable afterwards.  Allowed under its resolved
    -- spelling too, the one the readers' walk comes to, because a temp
    -- dir can sit behind a symlink (macOS's /var is /private/var), and
    -- under the given spelling so the walk may traverse the link's own
    -- ancestors.
    dir <$ allowSpellings dir

  removeScratchDir dir = wrapIO (removeTree (T.unpack dir))

  discardScratchDir dir = do
    logger <- EvalIO (asks esLogger)
    wrapIO (removeTemporary logger (T.unpack dir))

  writeScratchFile root path bytes = do
    accessPath root
    resolved <- evalStoreTextPath root
    case traverse scratchEntryName path of
      Just names@(_ : _) -> wrapIO $ do
        dir <- OP.encodeFS resolved
        let file = foldl' (OP.</>) dir names
        OsDir.createDirectoryIfMissing True (OP.takeDirectory file)
        OP.decodeFS file >>= (`BS.writeFile` bytes)
      _ -> throwEvalError ("no file below '" <> root <> "' is named '" <> bytesToTextLossy (BS.intercalate "/" path) <> "'")

  copyPathToStore = copySource

  narHashOfPath path = do
    accessPath path
    caseHack <- readCaseHack path
    resolved <- evalStoreTextPath path
    wrapIO (sha256Digest . NAR.serialise <$> ExecBit.serialiseFromPath caseHack resolved)

  -- An lstat of each, as the fetcher asks whether a path is there.
  isBareGitRepository path = wrapIO $ do
    let there = OP.encodeFS >=> fmap isJust . hostLstat
    repository <- there (T.unpack path)
    worked <- there (T.unpack path </> ".git")
    pure (repository && not worked)

  workTreeNode root path = wrapIO (OP.encodeFS (T.unpack root) >>= (`workTreeNodeAt` path))

  workTreeFile root path = case traverse hostPathFromBytes path of
    Nothing -> throwEvalError ("no file of the work tree '" <> root <> "' is named '" <> bytesToTextLossy (BS.intercalate "/" path) <> "'")
    Just names -> wrapIO $ do
      top <- OP.encodeFS (T.unpack root)
      OP.decodeFS (foldl' (OP.</>) top names) >>= BS.readFile

  -- Read once, so the address and the hash are of one tree.
  copyWorkTreeToStore root files name = do
    caseHack <- readCaseHack root
    entry <- workTreeEntry caseHack root files
    storeFetched name entry

  isExecutableFile path = do
    accessPath path
    evalStoreTextPath path >>= \resolved -> wrapIO (ExecBit.isExecutable resolved)

  setExecutableFile root path = do
    accessPath root
    resolved <- evalStoreTextPath root
    wrapIO $ case traverse hostPathFromBytes path of
      Nothing -> pure ()
      Just names -> OP.encodeFS resolved >>= \dir -> ExecBit.markExecutableOsPath (foldl' (OP.</>) dir names)

  lookupFetchCache key = wrapIO $ do
    file <- fetchCacheFile key
    there <- Dir.doesFileExist file
    if not there
      then pure Nothing
      else do
        recorded <- try (BS.readFile file) :: IO (Either IOException BS.ByteString)
        pure $ case recorded of
          Left _ -> Nothing
          Right bytes -> either (const Nothing) Just (TE.decodeUtf8' bytes)

  -- A store that takes writes as they are made holds what a fetch wrote
  -- there, and the disk, which evaluation never wrote, says nothing of
  -- it: the store is asked.  Otherwise the path is adopted from the
  -- store's directory.
  adoptStorePath path = do
    st <- EvalIO ask
    case soEvalWrites (sessionOps (esStore st)) of
      WrittenInDirectory -> adoptFromDirectory path
      AddedAsMade made -> adoptHeldPath made path

  pinnedFetchHeld sp = do
    held <- storePathHeld sp
    held <$ when held (allowPath (canonicalStorePathText sp))

  writeFetchCache key value = wrapIO $ do
    file <- fetchCacheFile key
    -- The cache is an optimisation: a machine that cannot write one still
    -- has to be able to build.
    _ <-
      try
        ( do
            Dir.createDirectoryIfMissing True (takeDirectory file)
            -- Written beside the entry under a name of this process's own
            -- and renamed onto it, so a reader sees either the whole entry
            -- or none of it. A plain write can be cut short and leave a torn
            -- file behind, and an entry is trusted for as long as its store
            -- path survives.
            writeCacheFile file (TE.encodeUtf8 value)
        ) ::
        IO (Either IOException ())
    pure ()

  -- The two checks of getFileType: upstream's readLink asserts no
  -- symlink above the path it is handed as well.
  readSymlinkTarget path = do
    accessPathDirect path
    refuseSymlinkedAncestor path
    resolved <- evalStoreTextPath path
    target <- wrapIO (OP.encodeFS resolved >>= OsDir.getSymbolicLinkTarget)
    maybe (throwEvalError ("the target of the symlink '" <> path <> "' has no UTF-8 form")) pure (hostPathBytes target)

  addSourceNar name refs pin narBytes =
    case NAR.deserialise narBytes of
      -- The bytes are the NAR of a tree the filter walk just built, so
      -- they fail to parse only when the tree holds what a filesystem can
      -- hold and the parser refuses, such as a name past the length the
      -- parser holds names to (on Windows a name of 255 UTF-16 units can
      -- pass 255 bytes of UTF-8), or a symlink with an empty target, which
      -- macOS makes.  Upstream's restore of its own dump refuses such an
      -- archive as its parser refuses it, and the refusal here is the
      -- parser's too, an invalid symlink target in upstream's words.
      Left err -> throwEvalError (narParseRefusal "" err)
      Right entry -> storeNar Computed name refs pin entry narBytes

  addFixedOutputFile origin name bytes = do
    -- Canonical fixed-output path: a sha256-pinned fetch must land at the same
    -- store path C++ Nix computes, so it stays reproducible and cache-compatible.
    sp <- storePathOrThrow (makeFixedOutputPath name "sha256" FlatIngestion (sha256Digest bytes))
    let storePath = canonicalStorePathText sp
    writtenFor origin sp (pure (FlatWrite name bytes)) $ do
      filePath <- evalFilePath sp
      logger <- EvalIO (asks esLogger)
      -- Same verified adoption as the other writers: an unconditional write
      -- would crash on a sealed leftover (the write hits read-only).  The
      -- file has the metadata upstream gives a downloaded file it adds.
      wrapIO (placeFile logger filePath bytes)
    recordStoreWrite origin storePath [] SP.WriteFlat
    allowPath storePath
    pure storePath

  fetchUrlBytes url = do
    st <- EvalIO ask
    case downloadSourceOf (esStoreDir st) Nothing url of
      Left refusal -> pure (Left refusal)
      Right source -> wrapIO (downloadBytes (esLogger st) (esTransferPolicy st) url source)

  -- A fetch result: upstream allows the store path every fetcher returns.
  fetchArchiveToStore url name pin =
    fetchArchive ServedTree url (const (Right name)) (holdToPin pin) >>= either (pure . Left) (\(storePath, _) -> Right storePath <$ allowPath storePath)

  inputTree input = rememberedInput input (fetchedTree input)

  isInputTree sp = do
    known <- EvalIO (asks esFetchedInputs >>= liftIO . readIORef)
    pure (any ((== SP.storePathToText SP.defaultStoreDir sp) . fetchedPath) known)

  registryFlake use ref = do
    registries <- flakeRegistries
    ctx <- flakeInputContext
    either throwOutside pure (lookupInRegistries ctx use registries ref)

  flakeValue = getFlake

  fetchFileToStore url name pin = fetchAllowedFile Nothing heldToNothing url name (holdToPin pin)

  logMessageAt level msg = do
    logger <- EvalIO (asks esLogger)
    EvalIO (liftIO (logAt logger level msg))

  evalPolicy = EvalIO (asks esPolicy)

  corepkgsDir = EvalIO (asks esCorepkgs)

  checkUri uri = do
    st <- EvalIO ask
    allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
    either throwOutside pure (uriAccess (esStoreDir st) (esPolicy st) allowed uri)

  qualifyPath path = EvalIO (asks ((`SP.qualifyPathText` path) . esStoreDir))

  -- Every path is resolved in the value domain, as upstream resolves
  -- one over the union of the host's file system and the store
  -- (rootFS in EvalState's constructor, eval.cc, 2.34.9 and later): each
  -- link is read through the store this evaluation was given, so a host
  -- link into the store is followed on inside it, and store text keeps its
  -- canonical spelling, as an import target's does ('importTargetPath'
  -- says why).
  resolveSymlinks path = do
    accessPath path
    -- The answer is a path value, text, so a path no text spells is
    -- given by its lossy reading.
    bytesToTextLossy <$> walkedPath ResolveFull path

  resolvePathLiteral path = do
    baseDir <- EvalIO (asks esBaseDir)
    policy <- EvalIO (asks esPolicy)
    -- ~/x resolves against the home directory here, at eval, while
    -- upstream's parser expands it as it reads the literal; everything
    -- else relative joins the base dir.  Both end at the producer gate
    -- ('canonPathValue'): the value is absolute, lexically canonical, and
    -- slash-spelled regardless of the base dir's native spelling -
    -- platform separators exist only at the filesystem boundary.  Under
    -- pure-eval the home directory is ambient state, and upstream's parser
    -- refuses the literal outright; the same refusal lands here, where the
    -- expansion is.
    expanded <- case T.stripPrefix "~/" path of
      Just below
        | epPureEval policy ->
            throwOutside ("the path '" <> path <> "' can not be resolved in pure mode")
        | otherwise -> do
            home <- wrapIO Dir.getHomeDirectory
            pure (home </> T.unpack below)
      Nothing -> pure (T.unpack path)
    let absolute = if isRelative expanded then baseDir </> expanded else expanded
    pure (canonPathValue (T.pack absolute))

  -- A cell, the value's object and a pair of cells for each application
  -- of two arguments forced.  The force of the application puts back the
  -- application of the value if it is interrupted, as upstream's puts back
  -- the app it saved, whose inner app value holds the value by then, so
  -- the work that force holds ('esApplicationForce') becomes the new pair
  -- too.  A cell a re-entry has left computed or failed keeps that, which
  -- this force's own value or failure replaces ('storeApplication',
  -- 'keepApplicationFailure'), and the pair is made for the force alone.
  -- An application is never BLACKHOLE, so that state is an invariant
  -- violation.
  keepInnerApplication (Thunk cell) inner = do
    saved <- EvalIO (asks (ownForce . esApplicationForce))
    let held work = for_ saved (\ref -> EvalIO (liftIO (writeIORef ref work)))
        keptForForce = for_ saved $ \ref -> do
          ApplicationWork form cells <- EvalIO (liftIO (readIORef ref))
          innerCell <- evaluated inner
          held . ApplicationWork PendingApply1Form =<< cthunkInnerAppliedCells form cells (unThunk innerCell)
    cthunkState cell >>= \case
      ThunkPending -> do
        innerCell <- evaluated inner
        kept <- cthunkSetInnerApplied cell (unThunk innerCell)
        unless kept $
          EvalIO (liftIO (cInvariantViolated "nn_thunk_set_inner_applied" "a PENDING application refused its inner value"))
        held =<< ApplicationWork <$> cthunkPendingForm cell <*> cthunkPayload cell
      ThunkComputed -> keptForForce
      ThunkFailed -> keptForForce
      other ->
        EvalIO (liftIO (cInvariantViolated "nn_thunk_state" ("an application being forced has state " ++ show other)))
    where
      ownForce = \case
        Just (forced, ref) | forced == cell -> Just ref
        _ -> Nothing

  forceThunk evalFn (Thunk ptr) = do
    -- Force protocol: a code thunk goes PENDING to BLACKHOLE to COMPUTED,
    -- a deferred application PENDING to COMPUTED, with memoization, and
    -- either goes to FAILED where its force fails.
    -- Scalar values (int/float/bool/null) are stored inline in the
    -- thunk payload, dispatched via val_tag.
    --
    -- Blackhole detection: a PENDING code thunk is marked BLACKHOLE before
    -- evaluation begins.  If evaluation re-enters the same thunk, it
    -- sees BLACKHOLE and reports infinite recursion.  This is safe with
    -- knot-tying (evalBcRecAttrs, evalBcLet, matchFormalSet) because those
    -- patterns create distinct thunks sharing an env, so no thunk ever
    -- forces itself.
    state <- cthunkState ptr
    case state of
      ThunkComputed -> readComputed ptr
      ThunkBlackhole ->
        -- Infinite recursion is non-catchable (like abort), matching C++ Nix.
        -- tryEval must NOT catch blackholes - raised as an abort, the error
        -- propagates through tryEval/catchEvalError.  It names the cell, so
        -- the force running it marks where the cycle starts ('forceFailed'),
        -- and this force adds nothing, as upstream's force of a black hole
        -- adds no line ('reentered').
        EvalIO (liftIO (reentered ptr))
      -- A force that failed raises its failure again and evaluates
      -- nothing, as upstream's forceValue does for a failed value
      -- (handleEvalFailed in eval.cc from 2.34.0).
      ThunkFailed -> raiseKeptFailure ptr
      ThunkPending ->
        readPending ptr >>= \case
          code@PendingCode {} -> do
            -- Mark blackhole BEFORE evaluation: any re-entry hits the
            -- BLACKHOLE branch above.
            marked <- cthunkMarkBlackhole ptr
            unless marked $
              EvalIO (liftIO (cInvariantViolated "nn_thunk_mark_blackhole" "a code thunk read as PENDING was not marked"))
            -- If the force throws, the cell keeps the failure or goes back
            -- to work ('forceFailed'), and the exception goes on.
            computed id (`catchNoPropagate` forceFailed ptr (keepFailure ptr) (void (cthunkMarkPending ptr))) storeComputed code
          -- A deferred application is not marked, as upstream's forceValue
          -- calls an app value's function without marking it (eval-inline.hh
          -- at 2.24.9 and 2.36.0): a force that re-enters the cell applies
          -- the function again.
          application@PendingApply {} -> forcedApplication application
          application@PendingApply2 {} -> forcedApplication application
      other ->
        EvalIO (liftIO (cInvariantViolated "nn_thunk_state" ("no thunk has state " ++ show other)))
    where
      -- The force of an application holds the application's work, its form
      -- and cells, as upstream's holds the app value it saved, and puts it
      -- back over whatever is in the cell when the force is interrupted
      -- ('forceFailed', 'restoreApplication'), what a force that re-entered
      -- the application left among it.  The evaluation sees the work
      -- ('esApplicationForce'), which keeping the value the function gave
      -- for the first of two arguments brings up to date
      -- ('keepInnerApplication'), as upstream's saved app holds its inner
      -- app value.  A failure or a value the force ends in goes over what a
      -- re-entry left too ('keepApplicationFailure', 'storeApplication').
      -- The cells were made before the cell, or as the force kept that
      -- value, so before every region the force opens after them, and none
      -- of those frees them while the cell holds something else.
      forcedApplication application = do
        saved <- EvalIO . liftIO . newIORef =<< ApplicationWork <$> cthunkPendingForm ptr <*> cthunkPayload ptr
        computed
          (\st -> st {esApplicationForce = Just (ptr, saved)})
          (`catchNoPropagate` forceFailed ptr (keepApplicationFailure ptr) (restoreApplication ptr saved))
          storeApplication
          application
      -- Storing the value is inside the handler, since copying or
      -- marshalling it can fail.  An action that succeeds costs the catch
      -- frame and the two closures @catch#@ takes, the action and the
      -- handler that holds the cell.
      -- While regions run the force is a region, closed once its value
      -- is stored or it throws, so the store, which can allocate, is
      -- inside it, and so is the failure the cell keeps.  Whatever in the
      -- C data layer the value handed back points at, or the failure, the
      -- cell reaches too, so a collecting close, which frees only what
      -- nothing older reaches, leaves it.
      computed :: (EvalState -> EvalState) -> (IO NixValue -> IO NixValue) -> (CThunkPtr -> NixValue -> IO ()) -> Pending -> EvalIO NixValue
      computed running guarded store pending = EvalIO $ do
        st <- ask
        liftIO
          ( inRegion
              (esRegions st)
              ( guarded
                  ( do
                      result <- runReaderT (unEvalIO (evalFn (Thunk ptr) pending)) (running st)
                      store ptr result
                      pure result
                  )
              )
          )

-- | The end of a force that raised, as upstream's
-- @handleEvalExceptionForThunk@ and @handleEvalExceptionForApp@ (eval.cc
-- from 2.34.0) end one, given how the cell keeps a failure and how it goes
-- back to work.  A failure of the evaluation, whatever it is (a throw, an
-- abort, infinite recursion, any other error the evaluation reports, the
-- call depth's ceiling among them), is kept by the cell, which a later
-- force raises again ('raiseKeptFailure'): the failure values keep of the
-- exception where there is one, so every value it unwinds through holds
-- that one, and otherwise one made from what the exception holds, which
-- the exception goes on naming.  Anything else puts the cell back to work
-- and goes on as it was: an interrupt, which upstream keeps no value of,
-- any other asynchronous exception (a timeout, a killed thread, the
-- runtime's stack and heap overflows), and a defect raised from outside
-- the evaluation.  Upstream also retries its recoverable error, which
-- only a builtin added through its C API raises, so nova-nix has none.  A
-- defect counts as one from outside the evaluation only where it reaches
-- the force as raised: inside 'wrapIO', which turns whatever is not an
-- asynchronous exception into an evaluation error, it is kept as that
-- error.  Going back to work answers nothing: what it refuses is no cell
-- being forced, and the exception in flight, an interrupt among them, is
-- the one to report.  Where the failure cannot be made, the cell goes back
-- to work and the allocator's failure is raised.
--
-- Infinite recursion naming this cell gains a line with no position,
-- @entering the infinite recursion@, before the cell keeps it, as
-- upstream's @handleEvalExceptionForThunk@ (eval.cc from 2.36.0) adds one
-- where the force running a value catches an error naming that value:
-- the line parts the cycle, the lines under it, from the code that led
-- into it, and every value keeping the failure already gains it too.  The
-- error names the cell whether it is the recursion first raised
-- ('reentered') or a failure kept of it raised again
-- ('raiseKeptFailure'), as upstream throws a copy of a kept error, which
-- names the value the error named: so inside the cell's own force, once
-- something there has caught the recursion, a later force of a value
-- keeping it raises it again, and the line goes on that.  A failure made
-- here of an error naming a cell names the cell too.  Infinite recursion
-- naming another cell passes as it is.
forceFailed :: CThunkPtr -> (CFailurePtr -> IO ()) -> IO () -> ExceptionWithContext SomeException -> IO a
forceFailed ptr keepIn backToWork (ExceptionWithContext context raised)
  | Just (NixEvalError kind failure kept) <- fromException raised =
      again . NixEvalError kind failure =<< keep (keptKind kind) failure Nothing kept
  | Just (NixAbortError failure named kept) <- fromException raised = do
      entered <-
        if named == Just ptr
          then addLine kept "entering the infinite recursion" failure
          else pure failure
      again . NixAbortError entered named =<< keep FailureAbort entered named kept
  | otherwise = do
      backToWork
      rethrowIO (ExceptionWithContext context raised)
  where
    again :: (Exception e) => e -> IO a
    again = rethrowIO . ExceptionWithContext context
    keep kind failure named kept = do
      found <- case kept of
        KeptAs serial -> cfailureFind serial
        NotKept -> pure Nothing
      cfailure <- maybe (made kind failure named) pure found
      keepIn cfailure
      KeptAs <$> cfailureSerial cfailure
    made kind failure named =
      ( do
          cfailure <- cfailureNew kind (failureStatus failure) (failureMessage failure) (failureTrace failure)
          traverse_ (cthunkSetReentered cfailure) named
          pure cfailure
      )
        `onException` backToWork

-- | Put a deferred application back to work with what its force holds,
-- its t'ApplicationWork', over whatever is in its cell then, a failure or
-- a value a force that re-entered it left among it
-- ('cthunkRestoreApplication').  Its answer is not needed, as
-- 'forceFailed' says of going back to work: it refuses only a cell that is
-- BLACKHOLE or static, which no application is.
restoreApplication :: CThunkPtr -> IORef ApplicationWork -> IO ()
restoreApplication ptr saved = do
  ApplicationWork form cells <- readIORef saved
  void (cthunkRestoreApplication ptr form cells)

-- | Keep the failure a code thunk's force ended in, as upstream's
-- @mkFailed@ writes over the value ('cthunkMarkFailed'): the cell is
-- BLACKHOLE, or FAILED where a force found it forcing it again
-- ('reentered'), whose failure this one replaces.  A deferred
-- application's that no re-entry computed goes here too
-- ('keepApplicationFailure').  Keeping the failure refuses only a cell
-- that is COMPUTED or was made BLACKHOLE with nothing to run, which no
-- such cell is, so a refusal is raised as the defect it is, as
-- 'storeComputed' raises a setter's.
keepFailure :: CThunkPtr -> CFailurePtr -> IO ()
keepFailure ptr failure = do
  marked <- cthunkMarkFailed ptr failure
  unless marked (cInvariantViolated "nn_thunk_mark_failed" "a thunk being forced refused the failure its force ended in")

-- | Keep the failure a deferred application's force ended in
-- ('keepFailure'), or, when a force that re-entered the application while
-- this one ran stored a value first, replace that value with the failure,
-- as upstream's @handleEvalExceptionForApp@ (eval.cc from 2.34.0) makes
-- the app value failed whatever it holds by then.  A re-entry's own
-- failure, which something inside this force caught, is replaced as
-- well.  An application is never BLACKHOLE, so its cell is PENDING,
-- FAILED or COMPUTED.
keepApplicationFailure :: CThunkPtr -> CFailurePtr -> IO ()
keepApplicationFailure ptr failure =
  cthunkState ptr >>= \case
    ThunkComputed -> do
      replaced <- cthunkReplaceFailed ptr failure
      unless replaced (cInvariantViolated "nn_thunk_replace_failed" "an application a re-entry computed did not take its outer force's failure")
    _ -> keepFailure ptr failure

-- | Infinite recursion, found forcing again a cell whose force runs.  The
-- cell keeps it ('cthunkMarkReentered'), as upstream's force of a black
-- hole makes the value failed (@handleEvalExceptionForThunk@ with no env,
-- in eval.cc from 2.34.0), and the exception names what the cell keeps,
-- so the failure gains each line the exception does: once something
-- inside the cell's own force has caught it, a later force of the cell
-- raises it again with those lines ('raiseKeptFailure').  The cell's own
-- force, as it ends, writes over the failure, with the one it ends in or
-- its value, or puts the cell back to work.  A cell made BLACKHOLE with
-- nothing to run, which no force runs, keeps nothing.
reentered :: CThunkPtr -> IO a
reentered ptr = do
  form <- cthunkPendingForm ptr
  kept <-
    if form == PendingNoneForm
      then pure NotKept
      else do
        cfailure <- cfailureNew FailureAbort (failureStatus failure) (failureMessage failure) []
        marked <- cthunkMarkReentered ptr cfailure
        unless marked (cInvariantViolated "nn_thunk_mark_reentered" "a thunk read as BLACKHOLE with work to run refused the recursion found forcing it again")
        KeptAs <$> cfailureSerial cfailure
  throwIO (NixAbortError failure (Just ptr) kept)
  where
    failure = untracedFailure "infinite recursion encountered"

-- | The references of a store path this session wrote: the ones recorded
-- with a write, and none for a copy of a path value, which is stored with
-- none, so the store is not asked about either.  'Nothing' for a path the
-- session did not write.
sessionReferences :: EvalState -> SP.StorePath -> IO (Maybe [SP.StorePath])
sessionReferences st sp = do
  writes <- readIORef (esStoreWriteCache st)
  copied <- readIORef (esSourceCopyPaths st)
  pure $ case Map.lookup (canonicalStorePathText sp) writes of
    Just (refs, _) -> Just refs
    Nothing -> [] <$ guard (Set.member sp copied)

-- | Store a forced thunk's NixValue in its C cell.
-- Scalars (int, float, bool, null) and a builtin with no argument taken
-- are stored inline; strings and paths (over the C object their bytes are
-- held in, or a copy), lists, sets, lambdas and partial applications as
-- their C objects.  The cell is not COMPUTED: a code thunk's is BLACKHOLE
-- while its force runs, which keeps every other path from computing it,
-- or FAILED where a force found it forcing it again ('reentered'), and
-- an application's value goes through 'storeApplication', which calls
-- this only on a cell no re-entry has computed.  So a setter's refusal is
-- an invariant violation rather than a value to drop.
storeComputed :: CThunkPtr -> NixValue -> IO ()
storeComputed ptr val = do
  stored <- case val of
    VInt n -> cthunkSetComputedInt ptr n
    VFloat d -> cthunkSetComputedFloat ptr d
    VBool b -> cthunkSetComputedBool ptr (if b then 1 else 0)
    VNull -> cthunkSetComputedNull ptr
    VAttrs (AttrSet cset) -> cthunkSetComputedAttrs ptr (castPtr cset)
    VPathHeld p held -> pathCell p held >>= cthunkSetComputedPath ptr
    VStrHeld t ctx held ->
      stringCell t ctx held >>= \case
        StrCell str -> cthunkSetComputedStr ptr str
        CtxStrCell csptr -> cthunkSetComputedCtxStr ptr (castPtr csptr)
    VList (CList clistPtr) -> cthunkSetComputedList ptr (castPtr clistPtr)
    VLambda (Env envPtr) formals code -> do
      lamPtr <- marshalLambda envPtr formals code
      cthunkSetComputedLambda ptr lamPtr
    VBuiltin builtin args ->
      primopCell builtin args >>= \case
        PrimopCell primop -> cthunkSetComputedPrimop ptr primop
        PrimopAppCell app -> cthunkSetComputedPrimopApp ptr (castPtr app)
  unless stored (cInvariantViolated "nn_thunk_set_computed_*" "a thunk being forced was already COMPUTED")

-- | Store a deferred application's value in its cell ('storeComputed'),
-- or, when a force that re-entered the application while this one ran
-- stored a value first, replace that value with this one, as upstream's
-- @callFunction@ writes an app value's result over whatever the value
-- holds by then (@forceValue@ in eval-inline.hh at 2.36.0).  A re-entry
-- runs what this force runs, so it finishes first only where evaluation
-- is impure, as when the outer force writes a store path the re-entry
-- then finds, or at the call depth's ceiling, where the deepest re-entry
-- fails and 2.36.0's @builtins.addErrorContext@, keeping its value's
-- error whatever its message raised, lets a @tryEval@ catch what
-- follows.  The replacing value is first made in a cell of its own
-- ('evaluated').  A re-entry's failure, which something inside this
-- force caught, is written over as a pending cell is, as upstream writes
-- the result over a failed value.  An application is never BLACKHOLE, so
-- that state is an invariant violation.
storeApplication :: CThunkPtr -> NixValue -> IO ()
storeApplication ptr val =
  cthunkState ptr >>= \case
    ThunkPending -> storeComputed ptr val
    ThunkFailed -> storeComputed ptr val
    ThunkComputed -> do
      made <- evaluated val
      replaced <- cthunkReplaceComputed ptr (unThunk made)
      unless replaced (cInvariantViolated "nn_thunk_replace_computed" "an application a re-entry computed did not take its outer force's value")
    other -> cInvariantViolated "nn_thunk_state" ("an application being forced has state " ++ show other)

-- ---------------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------------

-- | The variable upstream reads its lookup path from.
nixPathVar :: BS.ByteString
nixPathVar = "NIX_PATH"

-- | Random bytes in a scratch-dir name suffix (hex-encoded).  128 bits:
-- unguessable by another local process, collision-free in practice.
scratchSuffixBytes :: Int
scratchSuffixBytes = 16

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Access policy
-- ---------------------------------------------------------------------------

-- | Admit a store object this evaluation produced (upstream's @allowPath@
-- after a copy, fetch or write).
allowPath :: Text -> EvalIO ()
allowPath path = do
  st <- EvalIO ask
  EvalIO (liftIO (allowEvalPath st path))

-- | The operations of a session's store, whichever kind of session it is.
sessionOps :: SessionStore -> StoreOps IO
sessionOps (ReadOnlySession _ ops) = ops
sessionOps (ReadWriteSession ops) = ops

-- | What a session's store says about what it holds, and whether the
-- session may add to it.
sessionQueries :: SessionStore -> (SessionMode, StoreQueries IO)
sessionQueries (ReadOnlySession queries _) = (ReadOnly, queries)
sessionQueries (ReadWriteSession ops) = (ReadWrite, soQueries ops)

-- | Which of the paths the store holds, asking it nothing when there are
-- none: a read-write session's store opens with its first question.
validAmong :: StoreQueries IO -> Set SP.StorePath -> EvalIO (Set SP.StorePath)
validAmong queries paths
  | Set.null paths = pure Set.empty
  | otherwise = wrapIO (sqValidPaths queries paths)

-- | Whether a session can read a store path: the store holds it, or a
-- fetcher fetched it in this evaluation, or evaluation computed it and a
-- read-write session adds it before the read.  Nothing is allowed.
storePathHeld :: SP.StorePath -> EvalIO Bool
storePathHeld sp = do
  st <- EvalIO ask
  origin <- pendingOrigin sp
  let (mode, queries) = sessionQueries (esStore st)
  valid <- validAmong queries (Set.singleton sp)
  pure (readableIn mode (maybe Map.empty (Map.singleton sp) origin) valid sp)

-- | The entry 'pendingPaths' holds for one store path, if any, found by
-- a lookup in each cache rather than by making the whole map: how the
-- path came to be when evaluation made it and the session has not added
-- it to its store, or when a fetcher fetched it.
pendingOrigin :: SP.StorePath -> EvalIO (Maybe PendingOrigin)
pendingOrigin sp = do
  st <- EvalIO ask
  EvalIO . liftIO $ do
    copied <- Set.member sp <$> readIORef (esSourceCopyPaths st)
    written <- Map.member text <$> readIORef (esStoreWriteCache st)
    recorded <- Map.member text <$> readIORef (esDrvClosure st)
    fetched <- Set.member text <$> readIORef (esFetched st)
    added <- Set.member text <$> readIORef (esAdded st)
    pure (originOf (copied || written || recorded) fetched added)
  where
    text = canonicalStorePathText sp
    originOf made fetched added
      | not made = Nothing
      | fetched = Just Fetched
      | added = Nothing
      | otherwise = Just Computed

-- | The store paths of what evaluation has made and the session has not
-- added to its store, each with how it came to be: the sources it named,
-- the trees it wrote, a fetcher's among them, and the derivations it
-- recorded.  What has been added the store answers for, except what a
-- fetcher fetched, which is readable whether or not it has been added
-- and so needs no answer.
pendingPaths :: EvalIO (Map SP.StorePath PendingOrigin)
pendingPaths = do
  st <- EvalIO ask
  EvalIO . liftIO $ do
    sources <- readIORef (esSourcePathCache st)
    writes <- readIORef (esStoreWriteCache st)
    drvs <- readIORef (esDrvClosure st)
    fetched <- readIORef (esFetched st)
    added <- readIORef (esAdded st)
    let originOf path = if path `Set.member` fetched then Fetched else Computed
        copies = map (canonicalStorePathText . scStorePath) (Map.elems sources)
        made = filter (\path -> path `Set.notMember` added || path `Set.member` fetched) (copies <> Map.keys writes <> Map.keys drvs)
    pure (Map.fromList [(sp, originOf path) | path <- made, Just sp <- [SP.parseStorePath SP.defaultStoreDir path]])

-- | Carry a realisation's plan out: in a read-write session add what
-- evaluation made, then in either session realise the outputs through
-- its build, then make their closures readable.
realisePlan :: SessionStore -> StoreQueries IO -> Plan -> EvalIO (Either ContextRefusal ())
realisePlan store queries plan = runExceptT $ do
  case store of
    ReadOnlySession _ ops -> realiseThrough (soBuild ops)
    ReadWriteSession ops -> do
      when (planAdd plan) (ExceptT (addMade ops))
      realiseThrough (soBuild ops)
  ExceptT (allowClosures queries (planOutputs plan))
  where
    realiseThrough build =
      unless (null (planBuilds plan)) $
        ExceptT (first stopped <$> wrapIO (build (planBuilds plan)))
    -- A failure's message here is an evaluation's error, which is text.
    stopped = uncurry RealisationBuildFailed . first TE.decodeUtf8Lenient . stopReported

-- | Add to a read-write session's store what evaluation has made and not
-- yet added there, references first ('soAddEvalObjects').  A store that
-- refuses the add is the store's refusal, and a write that fails is a
-- failed realisation, worded as the build command reports it.
addMade :: StoreOps IO -> EvalIO (Either ContextRefusal ())
addMade ops = do
  st <- EvalIO ask
  objects <- EvalIO . liftIO $ do
    added <- readIORef (esAdded st)
    let notAdded = (`Set.notMember` added)
    (EvalObjects . Map.filterWithKey (const . notAdded . canonicalStorePathText) . sourceCopies <$> readIORef (esSourcePathCache st))
      <*> (Map.filterWithKey (const . notAdded) <$> readIORef (esStoreWriteCache st))
      <*> (Map.filterWithKey (const . notAdded) <$> readIORef (esDrvClosure st))
  if nothingToAdd objects then pure (Right ()) else addAll st objects
  where
    addAll st objects = do
      outcome <- wrapIO (try (soAddEvalObjects ops objects))
      recordAdded st objects outcome
    recordAdded st objects outcome = case outcome of
      Left (failure :: IOException) -> pure (Left (RealisationFailed (ioFailureMessage failure)))
      Right (Left refusal) -> pure (Left (EvalObjectsRefused refusal))
      Right (Right ()) -> do
        let paths = map canonicalStorePathText (Map.keys (eoSources objects)) <> Map.keys (eoStoreWrites objects) <> Map.keys (eoDerivations objects)
        Right () <$ EvalIO (liftIO (modifyIORef' (esAdded st) (<> Set.fromList paths)))

-- | 'addMade', failing with the refusal's message under the lines of
-- context it carries when the store refuses ('throwRefusal').
addMadeOrFail :: StoreOps IO -> EvalIO ()
addMadeOrFail ops = addMade ops >>= either (throwRefusal contextRefusalMessage) pure

-- | Under a restricting policy, make readable every path in the closures
-- of a realisation's outputs, as upstream's @allowClosure@ does
-- (eval.cc at 2.34.9).  A no-op otherwise, and nothing is asked.
allowClosures :: StoreQueries IO -> [SP.StorePath] -> EvalIO (Either ContextRefusal ())
allowClosures queries outputs = do
  st <- EvalIO ask
  if not (pathsRestricted (esPolicy st)) || null outputs
    then pure (Right ())
    else do
      closure <- wrapIO (referenceClosure (sqReferences queries) outputs)
      case closure of
        Left failure -> pure (Left (RealisationFailed failure))
        Right paths -> Right () <$ mapM_ (allowPath . canonicalStorePathText) (Set.toList paths)

-- | Refuse a read unless the whole path, symlinks resolved, lies in the
-- allowed prefixes.  Every prefix is checked before the walk looks at it, and
-- a symlink's target where the walk follows it.  The refusal names the whole
-- path ('walkPath'): @/etc/passwd@, where nothing under @/etc@ may be read.  A
-- no-op when nothing restricts access.
accessPath :: Text -> EvalIO ()
accessPath = accessPathResolving ResolveFull

-- | 'accessPath' walking as the given resolution does: under
-- 'ResolveAncestors' the last component is checked in place and its
-- link not followed, for a read of the link itself.
accessPathResolving :: SymlinkResolution -> Text -> EvalIO ()
accessPathResolving mode path = do
  st <- EvalIO ask
  when (pathsRestricted (esPolicy st)) $ do
    allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
    walkAllowed mode st allowed path >>= either throwOutside pure

-- | A path value with its links followed as the mode says, each read
-- through the store mapping ('linkAt'), which is how a reader comes to
-- the file it opens: upstream follows the links itself before it reads
-- (@SourceAccessor::resolveSymlinks@, as @realisePath@ and @pathExists@
-- in primops.cc run it), so a chain is as long as its bound lets it be
-- and not longer, where a host that followed them would stop at its
-- own, and a query that answers a Boolean still refuses a loop.  The
-- answer is the path's bytes: a link's target is the bytes the link
-- holds, which text may not spell, and the file is the one those bytes
-- name ('walkedFilePath').  Store text stays canonical, and every other
-- path is walked on the drive its read opens ('locatedPath').  From
-- 2.34.9 upstream reads through the union of the host and its store
-- (@rootFS@ in eval.cc), and here store text names the store the
-- evaluation was given, so a path below a link into the store reads
-- that store's tree.
walkedPath :: SymlinkResolution -> Text -> EvalIO BS.ByteString
walkedPath mode path = do
  st <- EvalIO ask
  either absurd id <$> walkLinks mode neverRefused (TE.encodeUtf8 (locatedPath st path))

-- | Refuse a read unless the path itself is allowed, no symlink walk: the
-- check upstream's accessor makes on an lstat or readlink of the path it
-- is handed.  The refusal names the path asked for.
accessPathDirect :: Text -> EvalIO ()
accessPathDirect path = do
  st <- EvalIO ask
  when (pathsRestricted (esPolicy st)) $ do
    allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
    let canonical = locatedPath st path
    unless (isAbsolutePath currentHost canonical) $ throwEvalError (relativePathMessage path)
    unless (isAllowedPath allowed canonical) $
      throwOutside (forbiddenPathMessage (esPolicy st) canonical)

-- | 'accessPath' of a path a walk carries, as its bytes.
accessWalked :: BS.ByteString -> EvalIO ()
accessWalked path = do
  st <- EvalIO ask
  when (pathsRestricted (esPolicy st)) $ do
    allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
    walkLinks ResolveFull (refusalOutside st allowed) path >>= either throwOutside (const (pure ()))

-- | 'accessPathDirect' of a path a walk carries, as its bytes.
accessWalkedDirect :: BS.ByteString -> EvalIO ()
accessWalkedDirect path = do
  st <- EvalIO ask
  when (pathsRestricted (esPolicy st)) $ do
    allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
    either throwOutside pure (refusalOutside st allowed (bytesComponents path) path)

-- | The policy's refusal of a prefix a walk has come to, as its
-- components and as its bytes, unless the allow list admits it.
refusalOutside :: EvalState -> AllowedPaths -> [BS.ByteString] -> BS.ByteString -> Either Text ()
refusalOutside st allowed prefix prefixBytes
  | isAllowedPrefix allowed prefix = Right ()
  | otherwise = Left (forbiddenPathMessage (esPolicy st) (bytesToTextLossy prefixBytes))

-- | Whether the walk would admit the path, for the one reader that
-- answers a Boolean instead of refusing.
pathAllowed :: SymlinkResolution -> Text -> EvalIO Bool
pathAllowed mode path = do
  st <- EvalIO ask
  if pathsRestricted (esPolicy st)
    then do
      allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
      isRight <$> walkAllowed mode st allowed path
    else pure True

-- | Refuse a path with a symlink anywhere above it: upstream's accessor
-- opens the directory above a path it lstats or reads the link of with
-- no symlink on the way (@PosixDirectorySourceAccessor::openParent@ in
-- posix-source-accessor.cc at 2.36.0), in every mode, and its refusal
-- names the ancestor the host's open stops at ('symlinkedAncestor',
-- 'symlinkedAncestorMessage', 'hostAncestorOpen').  An ancestor whose
-- lstat fails is not known to be a link ('linkIsAt'), and the access
-- that follows fails where the open of the directory above the path
-- does.
--
-- For a path in the store the canonical store directory and its
-- ancestors stand for the store the evaluation was given, wherever it
-- is, and upstream's store accessor, whose root is its store directory,
-- names what it refuses where that directory is kept, so a path in the
-- store is named there too.
-- In pure evaluation that accessor is all upstream reads through.
-- Otherwise upstream asks the host's accessor first, whose root is @\/@
-- (@rootFS@ in eval.cc, @UnionSourceAccessor::maybeLstat@), so on a host
-- whose own @\/nix@ or @\/nix\/store@ is a link it refuses a path in
-- the store as well, which is not modelled here.
refuseSymlinkedAncestor :: Text -> EvalIO ()
refuseSymlinkedAncestor path = do
  st <- EvalIO ask
  let physical ancestor
        | SP.isCanonicalStoreText ancestor = canonPathValue (T.pack (SP.storeTextToFilePath (esStoreDir st) ancestor))
        | otherwise = ancestor
  found <- symlinkedAncestor currentHost (EvalIO . liftIO . linkIsAt (esStoreDir st) . TE.encodeUtf8) path
  for_ found $ \(parent, link) -> do
    open <- EvalIO (liftIO hostAncestorOpen)
    throwOutside (symlinkedAncestorMessage open (physical parent) (physical link))

-- | Whether an entry is at a path, which is not resolved first.  As
-- upstream has it, a path the policy refuses is not there, and pure
-- evaluation, which reads through the store alone, may not look below an
-- object the store does not hold.  That is asked here only where nothing is
-- at the path.
existsInPlace :: Text -> EvalIO Bool
existsInPlace path = do
  st <- EvalIO ask
  allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
  let policy = esPolicy st
      located = locatedPath st path
  if pathsRestricted policy && not (isAllowedPath allowed located)
    then pure False
    else do
      refuseSymlinkedAncestor path
      present <- isJust <$> statWalked hostLstat (TE.encodeUtf8 located)
      when (epPureEval policy && not present) $
        for_ (SP.parseStorePathPrefix SP.defaultStoreDir located) $ \object -> do
          held <- storePathHeld object
          unless held $ throwOutside ("path '" <> canonicalStorePathText object <> "' is not a valid store path")
      pure present

-- | Upstream's @coerceToPath@ refusal of a relative string.  The builtins
-- refuse one before it gets here; the gate repeats the refusal because
-- its soundness depends on it.
relativePathMessage :: Text -> Text
relativePathMessage path = "string '" <> path <> "' doesn't represent an absolute path"

-- | The allow list consulted along upstream's symlink walk
-- ('walkLinks'): the prefix so far must be allowed, and 'Left' carries
-- the refusal where one is not.  The path is walked on the drive its
-- read opens ('locatedPath'), the form the allow list holds.
walkAllowed :: SymlinkResolution -> EvalState -> AllowedPaths -> Text -> EvalIO (Either Text ())
walkAllowed mode st allowed path
  | not (isAbsolutePath currentHost canonical) = pure (Left (relativePathMessage path))
  | otherwise = void <$> walkLinks mode (refusalOutside st allowed) (TE.encodeUtf8 canonical)
  where
    canonical = locatedPath st path

-- | The walk of a path's bytes through its symlinks ('walkLinksWith'),
-- each link read through the store mapping ('linkAt').  The access
-- check and the readers walk alike, with the one reader, so the path
-- checked is the path read, and a link the walk cannot follow stops
-- both ('followedLink').
walkLinks :: SymlinkResolution -> ([BS.ByteString] -> BS.ByteString -> Either e ()) -> BS.ByteString -> EvalIO (Either e BS.ByteString)
walkLinks = walkLinksWith linkAt

-- | A check that refuses no prefix, for a walk that only follows links.
neverRefused :: [BS.ByteString] -> BS.ByteString -> Either Void ()
neverRefused _ _ = Right ()

-- | The walk of a path through its symlinks ('walkPath') under the
-- host's rules, each link read by the reader given.  A chain of links
-- past upstream's bound is refused as upstream refuses it, naming the
-- path by its UTF-8 reading, U+FFFD where it has none.
walkLinksWith :: (BS.ByteString -> EvalIO (Maybe BS.ByteString)) -> SymlinkResolution -> ([BS.ByteString] -> BS.ByteString -> Either e ()) -> BS.ByteString -> EvalIO (Either e BS.ByteString)
walkLinksWith readLink mode refusalAt path = walkPath hostPathRules mode refusalAt readLink path >>= walkedFrom path

-- | How a walk ended: a chain of links past upstream's bound is an error that
-- names the path given.
walkedFrom :: BS.ByteString -> Either (WalkStop e) BS.ByteString -> EvalIO (Either e BS.ByteString)
walkedFrom path = \case
  Left WalkLoops -> throwOutside ("infinite symlink recursion in path '" <> bytesToTextLossy path <> "'")
  Left (WalkRefused refusal) -> pure (Left refusal)
  Right resolved -> pure (Right resolved)

-- | A registry file's path as upstream reads one: canonical, with every
-- symlink in it followed on the host's file system, past the access
-- checks and with no store mapping, as @SourcePath::resolveSymlinks@
-- follows them, and a chain of links past upstream's bound an error
-- naming the path.  The answer is the path as a message names it and
-- the file its bytes name, if they name one on this host.
resolvedRegistryPath :: OP.OsPath -> EvalIO (Text, Maybe OP.OsPath)
resolvedRegistryPath given = case hostPathBytes given of
  Just bytes | isAbsolutePath currentHost canonical -> do
    walked <- either absurd id <$> walkLinksWith hostLinkAt ResolveFull neverRefused (throughText canonPathValue bytes)
    pure (bytesToTextLossy walked, hostPathFromBytes walked)
  _ -> pure (canonical, Just given)
  where
    canonical = canonPathValue (hostPathText given)
    hostLinkAt walked = statAt (pure . hostPathFromBytes) hostLink walked >>= maybe (pure Nothing) (followedLink walked)

-- | The target of the link at a walked path for a walk to follow, read
-- through the store mapping ('walkedOsPath'), or 'Nothing' where there
-- is none to follow: nothing is there, or what is there is no link
-- ('hostLink').  The lstat is upstream's @maybeLstat@ of the prefix, so
-- one that fails otherwise fails the walk there, as upstream's walk
-- fails ('statAt'), and so does a link the walk cannot follow
-- ('followedLink').
linkAt :: BS.ByteString -> EvalIO (Maybe BS.ByteString)
linkAt walked = statWalked hostLink walked >>= maybe (pure Nothing) (followedLink walked)

-- | What a walk does with the link read at a path it has come to: a
-- target is followed, and what is no link is passed over, as is a link
-- the walk leaves in place for the read to follow.  A link whose
-- target the host holds in a form no bytes spell ('LinkUnspelled') is
-- refused, naming the link: the walk cannot follow it and the host
-- would, so passing over it would let the read that follows go where
-- nothing was checked.
followedLink :: BS.ByteString -> LinkRead -> EvalIO (Maybe BS.ByteString)
followedLink walked = \case
  NoLink -> pure Nothing
  LinkTo target -> pure (Just target)
  LinkInPlace -> pure Nothing
  LinkUnspelled -> throwEvalError ("the target of the symlink '" <> bytesToTextLossy walked <> "' has no UTF-8 form")

-- | An lstat of the host path a walked path names through the store
-- mapping ('statAt', 'walkedOsPath').
statWalked :: (OP.OsPath -> IO (Maybe a)) -> BS.ByteString -> EvalIO (Maybe a)
statWalked stat walked = do
  storeDir <- EvalIO (asks esStoreDir)
  statAt (walkedOsPath storeDir) stat walked

-- | An lstat of the host path a walked path names, by the lstat given
-- ('hostLstat', 'hostLink'), which answers 'Nothing' where nothing is
-- there; bytes that name no host path name nothing there either.  A
-- failure of the lstat is raised in the words upstream's accessor gives
-- it at that path ('prefixStatMessage'), naming the path by its UTF-8
-- reading, U+FFFD where it has none.
statAt :: (BS.ByteString -> IO (Maybe OP.OsPath)) -> (OP.OsPath -> IO (Maybe a)) -> BS.ByteString -> EvalIO (Maybe a)
statAt hostPath stat walked =
  EvalIO (liftIO (hostPath walked >>= maybe (pure (Right Nothing)) (try . stat)))
    >>= either (throwOutside . prefixStatMessage hostTraversal (bytesToTextLossy walked)) pure

-- | Whether a link is at a walked path, as far as the host tells,
-- whatever a walk does with its target ('isLinkRead'): one whose lstat
-- fails is not known to be a link.
linkIsAt :: SP.StoreDir -> BS.ByteString -> IO Bool
linkIsAt storeDir walked = maybe False isLinkRead <$> readableLink storeDir walked

-- | 'hostLink' of a walked path through the store mapping, as far as
-- the host can be asked: a failed lstat tells of nothing there.
readableLink :: SP.StoreDir -> BS.ByteString -> IO (Maybe LinkRead)
readableLink storeDir walked = walkedOsPath storeDir walked >>= maybe (pure Nothing) (fmap (fromRight Nothing) . tryIO . hostLink)
  where
    tryIO :: IO a -> IO (Either IOException a)
    tryIO = try

-- | Whether an entry is at a host path and whether it is a link, by an
-- lstat, upstream's @maybeLstat@ (posix-source-accessor.cc, and
-- @maybeFstatat@ in file-system-at.cc, at 2.36.0): 'Nothing' when
-- nothing is there, and any other failure raised, as upstream raises it
-- ('entryIsLink').  On Windows a name Windows cannot hold, which its
-- CreateFileW refuses with @ERROR_INVALID_NAME@, names nothing there,
-- as a name that is not there does: upstream ships no Windows release,
-- and on every platform it ships the lookup of such a path finds
-- nothing.
hostLstat :: OP.OsPath -> IO (Maybe Bool)
hostLstat = entryIsLink

-- | 'hostLstat' with the link read where there is one: what a walk
-- finds at a host path ('LinkRead'), or 'Nothing' when nothing is
-- there.  The target is the bytes the link holds, never the locale's
-- reading of them ('hostPathBytes', 'readTarget').  On Windows the
-- directory package's lstat counts every reparse point a link, and its
-- read of the target refuses one that is neither a symbolic link nor a
-- junction ('otherReparsePoint'): that is no link, and the read that
-- follows lets Windows resolve it, as it does a volume mount point
-- ('readTarget') and as a POSIX read crosses a mount.
hostLink :: OP.OsPath -> IO (Maybe LinkRead)
hostLink = hostLinkAs (readTarget hostPathRules)

-- | 'hostLink', given what to make of a link's target.
hostLinkAs :: (Maybe BS.ByteString -> LinkRead) -> OP.OsPath -> IO (Maybe LinkRead)
hostLinkAs target path =
  hostLstat path >>= \case
    Nothing -> pure Nothing
    Just False -> pure (Just NoLink)
    Just True -> Just <$> (target . hostPathBytes <$> OsDir.getSymbolicLinkTarget path) `catch` otherKind
  where
    otherKind err
      | otherReparsePoint err = pure NoLink
      | otherwise = throwIO err

-- | Whether a read of a link's target failed because the reparse point
-- there is of another kind than a link.  The directory package's
-- Windows @readSymbolicLink@ raises that itself once the reparse data
-- is read, as an 'InappropriateType' error with no system error behind
-- it (System.Directory.Internal.Windows at 1.3.10.0), where a failed
-- system call's error carries its errno.  No POSIX read of a link
-- fails so.
otherReparsePoint :: IOException -> Bool
otherReparsePoint err = ioe_type err == InappropriateType && isNothing (ioe_errno err)

-- | The host path a walked path's bytes name, or 'Nothing' when they
-- name none (on Windows, bytes with no UTF-8 reading).  Bytes text
-- spells go through the store mapping as a path value does
-- ('SP.storeTextToFilePath').  Any others are mapped as far as text
-- spells them, and the components below, the first with no UTF-8
-- reading and all after it, are the bytes they are
-- ('hostPathFromBytes'), so the file system is handed the bytes the walk
-- came to.
walkedOsPath :: SP.StoreDir -> BS.ByteString -> IO (Maybe OP.OsPath)
walkedOsPath storeDir walked = case TE.decodeUtf8' walked of
  Right spelled -> Just <$> OP.encodeFS (SP.storeTextToFilePath storeDir spelled)
  Left _ -> do
    above <- OP.encodeFS (SP.storeTextToFilePath storeDir (bytesToTextLossy (joinUnder hostPathRules spelledAbove)))
    pure ((above OP.</>) <$> hostPathFromBytes (BS.intercalate "/" below))
  where
    (spelledAbove, below) = span (isRight . TE.decodeUtf8') (bytesComponents walked)

-- | 'walkedOsPath' as the 'FilePath' the readers open.
walkedFilePath :: SP.StoreDir -> BS.ByteString -> IO (Maybe FilePath)
walkedFilePath storeDir walked = case TE.decodeUtf8' walked of
  Right spelled -> pure (Just (SP.storeTextToFilePath storeDir spelled))
  Left _ -> walkedOsPath storeDir walked >>= traverse OP.decodeFS

-- | The file a walked path names in the store this evaluation was
-- given ('walkedFilePath'), for a reader to open.  Bytes that name no
-- host path name nothing that exists, in the words an absent path gets.
walkedSource :: BS.ByteString -> EvalIO FilePath
walkedSource walked = do
  storeDir <- EvalIO (asks esStoreDir)
  wrapIO (walkedFilePath storeDir walked) >>= maybe (throwOutside ("path '" <> bytesToTextLossy walked <> "' does not exist")) pure

-- | Whether the host's test holds of the file a walked path names
-- ('walkedFilePath'), which it does of none where the bytes name no
-- host path.
walkedHolds :: (FilePath -> IO Bool) -> BS.ByteString -> EvalIO Bool
walkedHolds test walked = do
  storeDir <- EvalIO (asks esStoreDir)
  wrapIO (walkedFilePath storeDir walked >>= maybe (pure False) test)

-- | Where a recorded fetch is kept: one file per key, under this user's
-- cache directory, named by the key's own hash. Outside the store on
-- purpose - it's a note about work already done, not a derivation input.
fetchCacheFile :: Text -> IO FilePath
fetchCacheFile key = do
  dir <- fetchCacheDirectory
  pure (dir </> T.unpack (bytesToHexText (sha256Digest (TE.encodeUtf8 key))))

-- | Where a store path lives on this machine: this evaluation's store dir
-- mapped to a filesystem path.  This is the 'SP.StorePath' direction;
-- path-value text goes through 'evalStoreTextPath'.  Both must read the
-- same store dir, since a store honored on one side and not the other
-- writes to one directory and reads from another.
storeFilePath :: SP.StoreDir -> SP.StorePath -> FilePath
storeFilePath = SP.storePathToFilePath

-- | Make an object evaluation made reach the session's store unless the
-- session only names it.  A read-only session writes what a fetcher
-- fetched, as upstream's fetchers add their results in any mode, and
-- computes the path of everything else without writing it, as upstream's
-- read-only evaluation does.  A read-write session writes everything.  An
-- evaluation that writes nothing never makes the store.
--
-- How it reaches the store is the store's own ('soEvalWrites').  For a
-- store whose directory evaluation writes, the given action runs.  A
-- store that takes each tree as it is made is handed the t'EvalWrite'
-- instead, and answers the path it made, which must be the one evaluation
-- computed for the object, the given path.  It needs every reference of
-- a text valid, and a reference may be a copy or a derivation evaluation
-- only named so far, so a read-write session adds what evaluation has
-- made and not added first, as a realisation adds it.  A read-only
-- session adds nothing of its own, so a reference the store does not hold
-- is the store's to refuse.  The t'EvalWrite' is made only for a store
-- that takes it, so a tree that is written from its own pieces is never
-- held whole for a store whose directory evaluation writes.
writtenFor :: PendingOrigin -> SP.StorePath -> EvalIO EvalWrite -> EvalIO () -> EvalIO ()
writtenFor origin sp makeWrite inDirectory = do
  st <- EvalIO ask
  case (esStore st, origin) of
    (ReadOnlySession _ _, Computed) -> pure ()
    (ReadOnlySession _ ops, Fetched) -> placed st ops (const (pure ()))
    (ReadWriteSession ops, _) -> placed st ops (addReferencedFirst ops)
  where
    placed :: EvalState -> StoreOps IO -> (EvalWrite -> EvalIO ()) -> EvalIO ()
    placed st ops beforeAdding = case soEvalWrites ops of
      WrittenInDirectory -> inDirectory
      AddedAsMade made -> do
        write <- makeWrite
        beforeAdding write
        stored <- wrapIO (moAdd made write) >>= either throwStoreRefusal pure
        when (stored /= sp) $ throwOutside (madeAnotherPath stored sp)
        EvalIO (liftIO (modifyIORef' (esAdded st) (Set.insert (canonicalStorePathText sp))))
    addReferencedFirst ops write = case write of
      TextWrite _ refs _ | not (Set.null refs) -> addMadeOrFail ops
      _ -> pure ()

-- | Fail with a store's refusal: its message under the lines of context
-- it carries ('throwRefusal'), as upstream's error leaves its store with
-- its traces and gathers the evaluator's above them.
throwStoreRefusal :: StoreRefusal -> EvalIO a
throwStoreRefusal = throwRefusal contextRefusalMessage . EvalObjectsRefused

-- | Record a store object evaluation just made, written or only named,
-- so the build driver registers it before a derivation naming it is
-- built.  Every eval-time writer goes through this: a write that skips
-- it lands in @drvInputSrcs@ with no registration row and fails the
-- build with \"path \'...\' is not valid\".  The mode names the scheme
-- that constructed the path, so materialization can verify the on-disk
-- content reproduces it before registering.  A fetcher's write is
-- remembered as one ('esFetched'), and stays one when a computation
-- makes the same path again.
--
-- A read-only session adds what a fetcher fetched to its store at once,
-- as upstream's local store adds a fetch the moment it lands, whatever
-- the mode (@addToStore@ in tarball.cc's @downloadFile@), making its database
-- if it has none: a later read in this evaluation or a later evaluation
-- finds it valid, even if this one fails.  A read-write session adds
-- everything it made before a realisation and once evaluation is done.
recordStoreWrite :: PendingOrigin -> Text -> [SP.StorePath] -> SP.StoreWriteMode -> EvalIO ()
recordStoreWrite origin storePath refs mode = do
  st <- EvalIO ask
  EvalIO . liftIO $ do
    modifyIORef' (esStoreWriteCache st) (Map.insert storePath (refs, mode))
    when (origin == Fetched) (modifyIORef' (esFetched st) (Set.insert storePath))
  case (esStore st, origin) of
    (ReadOnlySession _ ops, Fetched) -> do
      wrapIO (soAddEvalObjects ops (EvalObjects Map.empty (Map.singleton storePath (refs, mode)) Map.empty)) >>= either throwStoreRefusal pure
      EvalIO (liftIO (modifyIORef' (esAdded st) (Set.insert storePath)))
    _ -> pure ()

-- | Take over a store path an earlier evaluation wrote into the store's
-- directory, when the tree there is the whole of it: a process that was
-- stopped as it placed the tree may have left it without its links
-- ('adoptTree').
adoptFromDirectory :: Text -> EvalIO Bool
adoptFromDirectory path = do
  seen <- evalStoreTextPath path >>= wrapIO . occupied
  there <- case SP.parseStorePath SP.defaultStoreDir path of
    Just sp | seen -> unlessHeld sp True adoptTree
    _ -> pure False
  -- Same recording the uncached fetch's copyPathToStore would have done.
  -- materializeEvalStoreWrites skips a path that is already valid, so
  -- re-recording one costs nothing and closes the case where the row is
  -- missing.
  when there $ do
    recordStoreWrite Fetched path [] SP.WriteRecursive
    -- A fetch result, whether fetched now or remembered: upstream
    -- allows the store path every fetcher returns.
    allowPath path
  pure there

-- | Take over a store path an earlier evaluation fetched into a store
-- that takes writes as they are made, when the store holds it.  Its
-- directory is the store's, so nothing is read from the disk or changed
-- there.  The path is held before the store is asked whether it has it,
-- since the answer is relied on without adding the path, and a text that
-- names no store path is not one.
adoptHeldPath :: MadeOps IO -> Text -> EvalIO Bool
adoptHeldPath made path = do
  st <- EvalIO ask
  case SP.parseStorePath SP.defaultStoreDir path of
    Nothing -> pure False
    Just sp -> do
      wrapIO (moHold made sp) >>= either throwOutside pure
      held <- Set.member sp <$> validAmong (snd (sessionQueries (esStore st))) (Set.singleton sp)
      when held $ do
        recordStoreWrite Fetched path [] SP.WriteRecursive
        EvalIO (liftIO (modifyIORef' (esAdded st) (Set.insert path)))
        allowPath path
      pure held

-- | The case-hack mode a read of path-value text runs under
-- ('pathCaseHack'), against the volume of the store this evaluation
-- was given.
readCaseHack :: Text -> EvalIO NAR.CaseHack
readCaseHack path = do
  storeRoot <- EvalIO (asks (SP.unStoreDir . esStoreDir))
  wrapIO ((`pathCaseHack` path) <$> probeCaseSensitivity storeRoot)

-- | Where an eval-time store write of a path lands: 'storeFilePath'
-- against the store this evaluation was given.  Every eval-time writer
-- asks here before it writes, so a store upstream Nix's database may
-- also manage is refused at the first write, uncatchably
-- ("Nix.Store.Upstream"): a writer clears a tree there that does not
-- reproduce its address, which may be one upstream registered.  The
-- store's directory is made here too, where it is missing, as the
-- store's open makes it ('createStoreDirectory'): a write can come
-- before the store is opened, and on Windows a directory made any other
-- way takes what its parent passes down.  A store a directory on the way
-- to it makes untrustworthy is refused the same way, in the open's
-- words.  An evaluation that writes nothing never asks.
evalFilePath :: SP.StorePath -> EvalIO FilePath
evalFilePath sp = do
  storeDir <- EvalIO (asks esStoreDir)
  refusal <- wrapIO (upstreamManagedRefusal ReplacesUpstreamPaths storeDir)
  traverse_ throwOutside refusal
  made <- wrapIO (tryJust ownWords (createStoreDirectory (SP.unStoreDir storeDir)))
  either throwOutside (const (pure (storeFilePath storeDir sp))) made

-- | The directory of the store this evaluation was given.
sessionStoreDirectory :: EvalIO SP.StoreDir
sessionStoreDirectory = EvalIO (asks esStoreDir)

-- | Resolve path-value text to a filesystem location against the store
-- this evaluation was given.  The read counterpart of 'evalFilePath':
-- both sides of every eval-time store access must agree on the store
-- dir, or a redirected store is written to and read from two places.
evalStoreTextPath :: Text -> EvalIO FilePath
evalStoreTextPath txt = EvalIO (asks ((`SP.storeTextToFilePath` txt) . esStoreDir))

-- | A store path's identity: the canonical @/nix/store@ spelling every
-- platform shares.  Hashes and eval-visible strings carry this form; it
-- never names a location on disk.
canonicalStorePathText :: SP.StorePath -> Text
canonicalStorePathText = SP.storePathToText SP.defaultStoreDir

-- | The source an import's file parsed to.  What the parse warned of is
-- reported first, whether or not the file parsed and bound, as upstream's
-- parser prints a warning as it reads.
--
-- A file that does not parse or bind fails the import.  Both are
-- uncatchable, as upstream's ParseError and UndefinedVarError are to
-- @builtins.tryEval@.  Each is laid out as 'renderSourceError' lays it out,
-- its position naming the file.  The position and the lines of source
-- under it are part of the message, since an evaluation's failure carries
-- no position of its own.
importParsed :: Parse -> EvalIO ParsedSource
importParsed parse = warnOfParse parse >> parsedOrRefused (parseResult parse)

-- | Report what a parse warned of.
warnOfParse :: Parse -> EvalIO ()
warnOfParse (Parse warnings _) = mapM_ (warnMessageBytes . renderParseWarning) warnings

-- | Report what the parse of a file, given by the path it was read at, warned
-- of, unless an earlier parse of the file was reported.
warnOfFile :: BS.ByteString -> Parse -> EvalIO ()
warnOfFile file parse@(Parse warnings _) = unless (null warnings) $ do
  cell <- EvalIO (asks esWarnedFiles)
  warned <- EvalIO (liftIO (readIORef cell))
  unless (Set.member file warned) $ do
    EvalIO (liftIO (writeIORef cell (Set.insert file warned)))
    warnOfParse parse

-- | 'importParsed' for a parse whose warnings are already reported: the
-- source it gave, or the failure of the import.
parsedOrRefused :: Either SourceError ParsedSource -> EvalIO ParsedSource
parsedOrRefused = either refused pure
  where
    -- A variable that nothing binds is the expression's own mistake, where
    -- text that is no expression is a file that cannot be read as one.
    refused = \case
      unread@SyntaxError {} -> throwOutside (renderSourceError unread)
      unbound@UndefinedVariable {} -> throwEvalError (renderSourceError unbound)

-- | The file an import reads ('resolveImportTarget').
data ImportTarget = ImportTarget
  { -- | The file's path as its bytes, which names it from then on.
    importTargetBytes :: !BS.ByteString,
    -- | The path the read walks: the same one, unless the file was found
    -- already ('foundImportTarget').
    importTargetAt :: !BS.ByteString,
    -- | The path that names it as the value domain names it, text in the host's
    -- own spelling ('importTargetPath'): the name the file's positions
    -- carry, and its directory is where the file's relative paths
    -- start.  A path no text spells is named by its lossy reading,
    -- U+FFFD where it has none.
    importTargetName :: !FilePath
  }

-- | The file an import of a path reads, as @import@, @scopedImport@ and
-- a command line's @\<NAME\>@ target find theirs: upstream's
-- @resolveExprPath@ (eval.cc).  The result names the file as the import
-- does from then on.
--
-- The path is followed while it is itself a link ('followExprLinks'),
-- each directory above it found with its links followed ('walkPath')
-- but kept by the name it was given, so a file reached through a link
-- to its directory is named through that link.  The following is over
-- the path's bytes, as a walk is, so a link whose target no text spells
-- is followed like any other.  What it comes to must be there, and when
-- it is a directory the file is the @default.nix@ in it.  A relative
-- path starts from the base directory, as a path literal does.
--
-- Under the access check every place upstream's accessor is asked about
-- is checked here: the walk of each directory above, the lstat and the
-- read of the link at the path, and the walk of the file read once
-- @default.nix@ is appended (@parseExprFromFile@), so a directory whose
-- @default.nix@ is a link is refused at the link's target.
resolveImportTarget :: FilePath -> Text -> EvalIO ImportTarget
resolveImportTarget baseDir givenPath = do
  st <- EvalIO ask
  let raw = T.unpack givenPath
      given = TE.encodeUtf8 (locatedPath st (T.pack (if isRelative raw then baseDir </> raw else raw)))
  refusalAt <-
    if pathsRestricted (esPolicy st)
      then refusalOutside st <$> EvalIO (liftIO (readIORef (esAllowedPaths st)))
      else pure (\_ _ -> Right ())
  -- The path in place is checked as a whole, so that a refusal names the
  -- file.  A loop is reported of the directory, whose links alone upstream
  -- follows.
  let inPlace path =
        walkPath hostPathRules ResolveAncestors refusalAt linkAt path
          >>= walkedFrom (joinUnder hostPathRules (dropLast (bytesComponents path)))
          >>= either throwOutside pure
  followed <- followExprLinks hostPathRules inPlace linkOf given
  ExprPath named found <- either (throwOutside . tooManyLinks) pure followed
  isDirectory <- walkedHolds Dir.doesDirectoryExist found
  -- Joined as components are, so the root's file is /default.nix.
  let target = if isDirectory then joinUnder hostPathRules (bytesComponents named ++ [TE.encodeUtf8 directoryExpression]) else named
  ImportTarget target target (importTargetPath (bytesToTextLossy target)) <$ accessWalked target
  where
    dropLast components = maybe components fst (unsnoc components)
    -- Upstream lstats the path where its directory was found, which
    -- fails for one that is not there (@SourceAccessor::lstat@), and
    -- reads the link it finds.  The lstat is the walk's own
    -- ('statWalked'), so what a walk passes over as no link is none
    -- here, and a failure is worded as a walk's is.
    linkOf found =
      statWalked hostLink found >>= maybe (throwOutside ("path '" <> bytesToTextLossy found <> "' does not exist")) (followedLink found)
    tooManyLinks path = "too many symbolic links encountered while traversing the path '" <> bytesToTextLossy path <> "'"

-- | The target of an import of a file that has been found.  Its path is held
-- to what may be read, and has no link left for the read to follow.
foundImportTarget :: FoundFile -> EvalIO ImportTarget
foundImportTarget file = do
  st <- EvalIO ask
  let bytes = TE.encodeUtf8 . locatedPath st
      at = bytes (foundAt file)
  ImportTarget (bytes (foundNamed file)) at (importTargetPath (locatedPath st (foundNamed file))) <$ accessWalked at

-- | An import target's path-value text as the host spells a path.
-- Store text names a place in the store the evaluation was given and
-- not one on the host, so it is the text itself, canonical on every
-- host; any other path takes the host's separator, the spelling a
-- position in the file shows.  No link is read: the text names the file
-- already.
importTargetPath :: Text -> FilePath
importTargetPath target
  | SP.isCanonicalStoreText target = T.unpack target
  | otherwise = map hostSeparator (T.unpack target)
  where
    hostSeparator c = if c == '/' then pathSeparator else c

-- | Read the file 'resolveImportTarget' located, its links followed
-- first ('walkLinks'), as upstream's @parseExprFromFile@ reads
-- @path.resolveSymlinks()@ (eval.cc): a @default.nix@ that is a link is
-- read where the link leads.  A failure names the file reached, as a
-- path value spells it, with @/@ on every host.
readImportTarget :: ImportTarget -> EvalIO BS.ByteString
readImportTarget target =
  walkLinks ResolveFull neverRefused (importTargetAt target) >>= readWalkedFile . either absurd id

-- | The bytes of the file a reader's walk came to ('walkedPath',
-- 'walkLinks'), the file opened and typed as upstream's accessor opens
-- and types a file ('readRegularFile'): what opens there and is no
-- regular file is refused in upstream's words ('notRegularFileMessage'),
-- and a failure is worded as 'sourceWalked' words it.
readWalkedFile :: BS.ByteString -> EvalIO BS.ByteString
readWalkedFile walked =
  sourceWalked ReadFile walked readRegularFile
    >>= maybe (throwOutside (notRegularFileMessage (bytesToTextLossy walked))) pure

-- | A directory's entries, typed as the listing given types them
-- ('listedEntries' or 'statedEntries'), the entries restricted evaluation
-- hides left out ('allowedEntry').  The directory is lstat'ed before it is
-- listed, as upstream does, so a path through a file is absent rather
-- than no directory.
listingOf :: ((FilePath -> Bool) -> FilePath -> IO [(FilePath, Maybe Text)]) -> Text -> EvalIO [(Text, Maybe Text)]
listingOf entries path = do
  accessPath path
  walked <- walkedPath ResolveFull path
  sourceWalked StatPath walked statSource
  shown <- allowedEntry path
  sourceWalked ReadDirectory walked (fmap (map (first T.pack)) . entries shown)

-- | Run a program under this process's environment as a run says, and fold
-- over its output as it is written.  A start that fails is an
-- t'IOException'.
foldHostProgram :: ProgramRun -> r -> (r -> BS.ByteString -> r) -> IO (ProgramResult r)
foldHostProgram run start step = do
  inherited <- getEnvironment
  let cp =
        (Proc.proc (T.unpack (runName run)) (map T.unpack (runArguments run)))
          { Proc.std_in = case runInput run of
              WrittenInput _ -> Proc.CreatePipe
              InheritedInput -> Proc.Inherit,
            Proc.std_out = Proc.CreatePipe,
            Proc.std_err = case runErrors run of
              CapturedErrors -> Proc.CreatePipe
              InheritedErrors -> Proc.Inherit,
            Proc.env = Just (programEnvironment currentHost inherited run)
          }
  Process.withCreateProcess cp $ \inputEnd outputEnd errorsEnd process -> do
    traverse_ (`hSetBinaryMode` True) (catMaybes [inputEnd, outputEnd, errorsEnd])
    -- The close flushes what the write left, and fails as the write
    -- does once the program has stopped reading.
    let writeInput = case (runInput run, inputEnd) of
          (WrittenInput bytes, Just handle) -> (BS.hPut handle bytes `catch` endedEarly) `finally` (hClose handle `catch` endedEarly)
          _ -> pure ()
        readErrors = maybe (pure BS.empty) BS.hGetContents
        foldOutput = maybe (pure start) (foldPieces start)
        foldPieces !state handle = do
          piece <- BS.hGetSome handle 32768
          if BS.null piece then pure state else foldPieces (step state piece) handle
    (_, (errors, output)) <- overlapped writeInput (overlapped (readErrors errorsEnd) (foldOutput outputEnd))
    exitCode <- Proc.waitForProcess process
    let code = case exitCode of
          ExitSuccess -> 0
          ExitFailure n -> n
    pure (ProgramResult code output errors)
  where
    endedEarly :: IOException -> IO ()
    endedEarly err = if isResourceVanishedError err then pure () else throwIO err

-- | Convert IO exceptions to eval errors.
-- Guards against double-wrapping: if the exception is already a
-- t'NixEvalError', it is re-thrown as-is.
wrapIO :: IO a -> EvalIO a
wrapIO action = EvalIO $ liftIO $ do
  result <- try action
  case result of
    Right val -> pure val
    Left (err :: SomeException)
      | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
      | Just abortErr <- fromException err -> throwIO (abortErr :: NixAbortError)
      | Just nixErr <- fromException err -> throwIO (nixErr :: NixEvalError)
      | otherwise -> throwIO (NixEvalError ErrorOutside (untracedFailure (exceptionMessage err)) NotKept)

-- | 'wrapIO' for an access to a source path upstream reaches through its
-- symlink walk: an 'IOException' becomes the message upstream gives that
-- access ('sourceErrorMessage'), naming the path as given.  A 'userError'
-- is no failed access but a refusal in its own words, such as the walk's
-- of an entry a NAR cannot hold, so it reaches 'wrapIO' as it was raised.
sourceIO :: SourceAccess -> Text -> IO a -> EvalIO a
sourceIO access = sourceIOReached Walked access . TE.encodeUtf8

-- | 'wrapIO' for an access to the file a reader's walk came to
-- ('walkedPath', 'walkedSource'): a failure is the access's own, in
-- upstream's words for it ('sourceErrorMessage'), naming the path by
-- its UTF-8 reading, U+FFFD where it has none.  No directory on the way
-- is looked for behind a failure: the walk has asked about every prefix
-- of the path and failed where one could not be asked ('linkAt').
sourceWalked :: SourceAccess -> BS.ByteString -> (FilePath -> IO a) -> EvalIO a
sourceWalked access walked action = do
  file <- walkedSource walked
  wrapIO (action file `catch` reworded)
  where
    reworded :: IOException -> IO b
    reworded err
      | isUserError err = throwIO err
      | otherwise = throwIO (NixEvalError ErrorOutside (untracedFailure (sourceErrorMessage access (bytesToTextLossy walked) err)) NotKept)

-- | 'sourceIO' for a path, as its bytes, reached as the 'Reach' says,
-- by an access no walk of the whole path has gone before: a tree's
-- root, whose own lstat is the copy's, and a path read in place.  A
-- failure for want of permission is first traced to a directory on the
-- way that cannot be searched ('unsearchedPrefix'), where upstream's
-- access stops before it reaches the path ('unsearchedMessage').  The
-- search runs only once the failure is caught, so a successful read pays
-- nothing for it.
sourceIOReached :: Reach -> SourceAccess -> BS.ByteString -> IO a -> EvalIO a
sourceIOReached reach access reached action = do
  storeDir <- EvalIO (asks esStoreDir)
  wrapIO (action `catch` reworded storeDir)
  where
    shown = bytesToTextLossy reached
    reworded :: SP.StoreDir -> IOException -> IO b
    reworded storeDir err
      | isUserError err = throwIO err
      | otherwise = do
          stop <- if refusedSearch err then unsearchedPrefix reach storeDir reached else pure Nothing
          let message = maybe (sourceErrorMessage access shown err) (uncurry (unsearchedMessage hostTraversal reach shown)) stop
          throwIO (NixEvalError ErrorOutside (untracedFailure message) NotKept)

-- | Where upstream's access to a path stops on a directory it cannot
-- search: the first prefix of the path whose lstat is refused
-- ('refusedSearch'), the directory above it the first that cannot be
-- searched, with that refusal, or 'Nothing' when no prefix is refused and
-- the access failed on the path itself.  A walked path is one with its
-- links followed as far as they can be read ('walkPath'), as upstream's
-- walk follows each link it meets, which leaves a reader's path, walked
-- already, as it is; a path reached in place is taken as it is given.
-- Every prefix is lstat'ed where the evaluation reads it, the store's
-- through the store it was given, as upstream's walk lstats each through
-- the host's root accessor (@rootFS@ in eval.cc); a prefix that is not
-- there, the host's @\/nix@ above a store kept elsewhere, is passed over,
-- as the union then asks the store's accessor.
unsearchedPrefix :: Reach -> SP.StoreDir -> BS.ByteString -> IO (Maybe (Text, IOException))
unsearchedPrefix reach storeDir reached = do
  walked <- case reach of
    Walked -> fromRight reached <$> walkPath hostPathRules ResolveFull neverRefused (fmap (>>= followable) . readableLink storeDir) reached
    InPlace -> pure reached
  firstRefused (map (joinUnder hostPathRules) (drop 1 (inits (bytesComponents walked))))
  where
    firstRefused [] = pure Nothing
    firstRefused (prefix : rest) =
      try (walkedFilePath storeDir prefix >>= traverse_ statSource) >>= \case
        Left err | refusedSearch err -> pure (Just (bytesToTextLossy prefix, err))
        _ -> firstRefused rest
    followable = \case
      LinkTo target -> Just target
      _ -> Nothing

-- | An lstat that raises for an absent path: 'Dir.pathIsSymbolicLink' is
-- the lstat the directory package exposes.
statSource :: FilePath -> IO ()
statSource = void . Dir.pathIsSymbolicLink

-- | A source path's NAR, its root lstat'ed first as upstream's dumpPath
-- begins, and whether it leaves entries out.  A regular file's only
-- access in the walk is its read, so a failure there is the read's.  A
-- failure below a directory keeps GHC's text until nova-cache's walk
-- names the access that failed.
--
-- Under restricted and pure evaluation the archive of a source read through
-- the access checks ('CheckedSource') holds only the entries
-- the allow list admits, read as upstream's dump reads a tree through its
-- filtering accessor (@FilteringSourceAccessor::readDirectory@ in
-- filtering-source-accessor.cc): a directory that is only an ancestor of
-- an allowed path is listed and the entries it admits walked
-- ('allowedEntry'), and an entry within an allowed path is walked whole,
-- so no entry left out is read.
serialiseSource :: SourceReach -> Text -> NAR.CaseHack -> FilePath -> EvalIO (NAR.NarEntry, Bool)
serialiseSource reach path caseHack resolved = do
  st <- EvalIO ask
  allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
  let located = locatedPath st path
      checked = case reach of
        CheckedSource -> pathsRestricted (esPolicy st)
        HostSource -> False
  if checked && not (isWithinAllowedPath allowed located)
    then wrapIO (OP.encodeFS resolved) >>= ancestorTree allowed (0 :: Int) located path
    else nothingLeftOut <$> wholeSourceTree caseHack path resolved
  where
    nothingLeftOut entry = (entry, False)
    -- A directory only an ancestor of an allowed path, its entries listed
    -- by the bytes they are named with, in their order, and checked
    -- against the allow list (@checked@, the path as the list holds it)
    -- by the names on disk, as upstream's filtering @readDirectory@ checks
    -- them, then named in the archive as @dumpPath@ names them
    -- ('archivedNames'), and each refused 'narMaxDepth' levels below the
    -- root.  A name with no UTF-8 form (an unpaired surrogate on Windows),
    -- which no allowed path can hold, is left out.
    ancestorTree allowed depth checked shown dir = do
      when (depth >= narMaxDepth) $
        throwOutside ("path '" <> shown <> "' exceeds maximum NAR directory depth of " <> T.pack (show narMaxDepth))
      isLink <- sourceIO StatPath shown (OsDir.pathIsSymbolicLink dir)
      isDirectory <- wrapIO (OsDir.doesDirectoryExist dir)
      if isLink || not isDirectory
        then nothingLeftOut <$> (wrapIO (OP.decodeFS dir) >>= wholeSourceTree caseHack shown)
        else do
          names <- sourceIO ReadDirectory shown (OsDir.listDirectory dir)
          let below parent bytes = parent <> "/" <> TE.decodeUtf8Lenient bytes
              kept = sortOn fst [(bytes, name) | name <- names, Just bytes <- [hostPathBytes name], isAllowedPath allowed (below checked bytes)]
          archived <- either throwOutside pure (archivedNames caseHack shown kept)
          children <- forM archived $ \(entryName, (bytes, name)) -> do
            let child = dir OP.</> name
                childChecked = below checked bytes
                childShown = below shown bytes
            (entry, leftOut) <-
              if isWithinAllowedPath allowed childChecked
                then nothingLeftOut <$> (wrapIO (OP.decodeFS child) >>= wholeSourceTree caseHack childShown)
                else ancestorTree allowed (depth + 1) childChecked childShown child
            pure ((entryName, entry), leftOut)
          pure (NAR.NarDirectory (map fst children), length kept /= length names || any snd children)

-- | The whole tree at a source path, its root lstat'ed first as upstream's
-- dump of a tree begins: a regular file's only access is its read, so a
-- failure there is the read's, and a failure below a directory keeps
-- GHC's text until nova-cache's walk names the access that failed.
wholeSourceTree :: NAR.CaseHack -> Text -> FilePath -> EvalIO NAR.NarEntry
wholeSourceTree caseHack shown file = do
  isLink <- sourceIO StatPath shown (Dir.pathIsSymbolicLink file)
  isFile <- wrapIO (Dir.doesFileExist file)
  let walk = ExecBit.serialiseFromPath caseHack file
  if not isLink && isFile then sourceIO ReadFile shown walk else wrapIO walk

-- | The entries a walk keeps of the directory shown, by the bytes they
-- are named with on disk and in their order, each under the name its
-- archive gives it as upstream's dump names an entry: the case-hack
-- suffix removed when the case hack is on, and the first name that makes
-- the same as an earlier one refused.
archivedNames :: NAR.CaseHack -> Text -> [(BS.ByteString, a)] -> Either Text [(BS.ByteString, (BS.ByteString, a))]
archivedNames caseHack shown kept = case caseHack of
  NAR.CaseHackDisabled -> Right [(bytes, entry) | entry@(bytes, _) <- kept]
  NAR.CaseHackEnabled -> Map.toAscList <$> foldM unhacked Map.empty kept
  where
    unhacked seen entry@(bytes, _) =
      let name = fst (BS.breakSubstring NAR.caseHackSuffix bytes)
       in case Map.lookup name seen of
            Just (earlier, _) -> Left ("file name collision between '" <> onDisk earlier <> "' and '" <> onDisk bytes <> "'")
            Nothing -> Right (Map.insert name entry seen)
    onDisk bytes = shown <> "/" <> TE.decodeUtf8Lenient bytes

-- | The tree of a Git work tree as upstream's git fetcher reads one, from
-- the host's file system past the access checks: below its root, each
-- entry the listing takes ('admission'), by the bytes it is named with on
-- disk and in their order, named in the archive as 'archivedNames' names
-- it.  A submodule is an empty directory whatever is on disk there.  A
-- tracked file is read whole as it is on disk, with the executable bit
-- git's index records where the platform keeps none of its own
-- ('ExecBit.recordedExecutable').  A directory on the way to one is
-- walked for the entries it leads to, unless it is a symlink or no
-- directory on disk, which is then read whole as it is, and is refused
-- 'narMaxDepth' levels below the root.  The root itself is read as the
-- directory it is or a symlink to it names.
workTreeEntry :: NAR.CaseHack -> Text -> WorkTreeFiles -> EvalIO NAR.NarEntry
workTreeEntry caseHack root files = wrapIO (OP.encodeFS (T.unpack root)) >>= directory (0 :: Int) [] root
  where
    directory depth below shown dir = do
      when (depth >= narMaxDepth) $
        throwOutside ("path '" <> shown <> "' exceeds maximum NAR directory depth of " <> T.pack (show narMaxDepth))
      names <- sourceIO ReadDirectory shown (OsDir.listDirectory dir)
      let kept = sortOn fst [(bytes, (name, taken)) | name <- names, Just bytes <- [hostPathBytes name], Just taken <- [admission files (below ++ [bytes])]]
      archived <- either throwOutside pure (archivedNames caseHack shown kept)
      fmap NAR.NarDirectory $
        forM archived $ \(entryName, (bytes, (name, taken))) ->
          (,) entryName <$> entry (depth + 1) (below ++ [bytes]) (shown <> "/" <> TE.decodeUtf8Lenient bytes) (dir OP.</> name) taken
    entry depth path shown file taken = case taken of
      MountPoint -> pure (NAR.NarDirectory [])
      TrackedPath -> ExecBit.recordedExecutable (Set.member path (wtfExecutable files)) <$> whole shown file
      LeadingPath -> do
        isLink <- sourceIO StatPath shown (OsDir.pathIsSymbolicLink file)
        isDirectory <- wrapIO (OsDir.doesDirectoryExist file)
        if isLink || not isDirectory then whole shown file else directory depth path shown file
    whole shown file = wrapIO (OP.decodeFS file) >>= wholeSourceTree caseHack shown

-- | What a work tree holds at a path below its root ('workTreeNode'): a
-- path through anything but a directory on the way, or one whose name no
-- host path spells, holds no file, and the entry at the end is read as it
-- is, a link's target as the bytes the host holds for it.
workTreeNodeAt :: OP.OsPath -> [BS.ByteString] -> IO WorkTreeNode
workTreeNodeAt root components = maybe (pure NodeNone) (walk root) (traverse hostPathFromBytes components)
  where
    walk dir names = case names of
      [] -> pure NodeNone
      [name] -> final (dir OP.</> name)
      name : rest -> do
        let below = dir OP.</> name
        kind <- nodeKind below
        if kind == Just DirectoryNode then walk below rest else pure NodeNone
    final path =
      nodeKind path >>= \case
        Just SymlinkNode -> maybe NodeNone NodeLink . hostPathBytes <$> OsDir.getSymbolicLinkTarget path
        Just RegularNode -> NodeFile <$> (OP.decodeFS path >>= ExecBit.isExecutable)
        _ -> pure NodeNone
    nodeKind path = (Just <$> (OP.decodeFS path >>= classifyNode)) `catch` \err -> if absentPath err then pure Nothing else throwIO err

-- | Whether a directory lists an entry, by its name, as upstream's
-- filtering accessor lists them (@FilteringSourceAccessor::readDirectory@
-- in filtering-source-accessor.cc): under restricted and pure evaluation
-- only an entry the allow list admits ('isAllowedPath', upstream's
-- @CanonPath::isAllowed@), so an entry that may not be read is not
-- listed either.  The entry's path is under the directory with its
-- symlinks resolved, the path @prim_readDir@ reads (primops.cc).
allowedEntry :: Text -> EvalIO (FilePath -> Bool)
allowedEntry dir = do
  st <- EvalIO ask
  if pathsRestricted (esPolicy st)
    then do
      allowed <- EvalIO (liftIO (readIORef (esAllowedPaths st)))
      parent <- walkedPath ResolveFull dir
      pure (\name -> isAllowedPrefix allowed (bytesComponents parent ++ [TE.encodeUtf8 (T.pack name)]))
    else pure (const True)

-- | A store derivation the store holds, as @import@ and @scopedImport@
-- give it ('importedDerivationValue'), as upstream's @import@ does before
-- it reads any file: a path that is itself a store path ending in @.drv@
-- and valid.  'Nothing' for any other path, which is read as a source.  The
-- file is read as the store's accessor reads one, refusing what is no
-- regular file ('readRegularFile'), and parsed as any store derivation is
-- ('readStoredDerivation') under the session's experimental features, so
-- a failure of its format has the path before it and a refusal has not.
importedDerivation :: Text -> EvalIO (Maybe NixValue)
importedDerivation path = case SP.parseStorePath SP.defaultStoreDir path of
  Just sp | ".drv" `T.isSuffixOf` path -> do
    st <- EvalIO ask
    held <- Set.member sp <$> validAmong (snd (sessionQueries (esStore st))) (Set.singleton sp)
    if not held
      then pure Nothing
      else do
        file <- evalStoreTextPath path
        bytes <- sourceIO ReadFile path (readRegularFile file) >>= maybe (throwOutside (notRegularFileMessage path)) pure
        drv <- either throwOutside pure (readStoredDerivation (epExperimentalFeatures (esPolicy st)) sp bytes)
        toDerivation <- importedDrvToDerivation
        Just <$> importedDerivationValue toDerivation path sp drv
  _ -> pure Nothing

-- | @import@ of a source file: resolved, then read, parsed and evaluated
-- once, what it comes to cached by file ('ImportedFile'): its parse from
-- the first import, then the cell of its evaluation.  Of a file that has
-- none the function given says what to evaluate, or refuses the file.
--
-- The file was resolved, and so checked, before the cache is consulted here,
-- as upstream resolves the file before its fileEvalCache lookup: a cached
-- import is no more readable than a fresh one.
importSource :: (Either SourceError ParsedSource -> EvalIO ParsedSource) -> ImportTarget -> EvalIO NixValue
importSource evaluable target = do
  rootNames <- EvalIO (asks esRootNames)
  -- Check import cache (readIORef cannot throw, no wrapIO needed)
  cacheRef <- EvalIO (asks esImportCache)
  cache <- EvalIO (liftIO (readIORef cacheRef))
  case Map.lookup (importKey target) cache of
    Just (ImportCell cell) -> forcedImport target cell
    -- A file parses, and warns of its parse, once: a refusal is raised
    -- again, and a parse an earlier import made no cell of is made one.
    Just (ImportParsed outcome) -> evaluable outcome >>= evaluatedImport target
    Nothing -> do
      source <- readImportTarget target
      interned <- sessionNames
      let parse = parseNixWithScope currentHost interned rootNames (importDirectory target) (SourceFile (T.pack (importTargetName target))) source
      wrapIO (modifyIORef' cacheRef (Map.insert (importKey target) (ImportParsed (parseResult parse))))
      warnOfFile (importTargetAt target) parse
      evaluable (parseResult parse) >>= evaluatedImport target

-- | What an import's value is kept under: what names the file, and the path
-- it is read at.  Two imports that call files of two places by one name have
-- each their own.
type ImportKey = (BS.ByteString, BS.ByteString)

importKey :: ImportTarget -> ImportKey
importKey target = (importTargetBytes target, importTargetAt target)

-- | The directory of an import's file, the base of the imports its
-- evaluation makes.
importDirectory :: ImportTarget -> FilePath
importDirectory = takeDirectory . importTargetName

-- | Make a parsed file's cell, of its evaluation in the base environment,
-- register it as a root so the file's value lives as long as the session,
-- as upstream's fileEvalCache keeps every file it evaluates, and force
-- it.  The cell is cached in place of the parse before it is forced, as
-- upstream caches a file's thunk before forcing it, so an import the
-- evaluation makes of the file finds it running.
evaluatedImport :: ImportTarget -> ParsedSource -> EvalIO NixValue
evaluatedImport target parsed = do
  baseEnv <- EvalIO (asks esBaseEnv)
  cacheRef <- EvalIO (asks esImportCache)
  cell <- compileSource parsed >>= mkThunkBc baseEnv
  crootsAddThunk (unThunk cell)
  wrapIO (modifyIORef' cacheRef (Map.insert (importKey target) (ImportCell cell)))
  forcedImport target cell

-- | An import of a file that has its cell: the cell forced, with the
-- file's directory as the base of the imports its evaluation makes.
forcedImport :: ImportTarget -> Thunk -> EvalIO NixValue
forcedImport target cell =
  -- local sets new base dir for nested imports - pure, exception-safe
  EvalIO (local (\s -> s {esBaseDir = importDirectory target}) (unEvalIO (force cell)))

-- | @scopedImport@ of a source file: read, parsed with the scope's names
-- over the base environment's, and evaluated, uncached.
scopedImportSource :: AttrSet -> Text -> EvalIO NixValue
scopedImportSource scope rawPath = do
  baseDir <- EvalIO (asks esBaseDir)
  baseEnv <- EvalIO (asks esBaseEnv)
  rootNames <- EvalIO (asks esRootNames)
  target <- resolveImportTarget baseDir rawPath
  source <- readImportTarget target
  scopeNames <- attrSetKeys scope
  interned <- sessionNames
  let fileDir = takeDirectory (importTargetName target)
  parsed <- importParsed (parseNixInScope currentHost interned (Set.fromList scopeNames) rootNames fileDir (SourceFile (T.pack (importTargetName target))) source)
  -- No import cache for scoped imports (different scopes = different results)
  EvalIO
    ( local
        (\s -> s {esBaseDir = fileDir})
        (unEvalIO (evalParsed (builtinEnvWithScope baseEnv scope) parsed))
    )

-- | Run an IO evaluation, returning @Left@ with the failure's message on
-- error.
runEvalIO :: EvalState -> EvalIO a -> IO (Either Text a)
runEvalIO st action = either (Left . failureMessage) Right <$> runEvalIOTraced st action

-- | Run an IO evaluation, returning @Left@ with the whole failure on
-- error, its lines of context included, for a caller that reports it
-- ('renderEvalFailure').
--
-- Catches t'NixEvalError' (throw) and t'NixAbortError' (abort).
-- Async exceptions (@StackOverflow@, @ThreadKilled@, etc.) propagate uncaught.
runEvalIOTraced :: EvalState -> EvalIO a -> IO (Either EvalFailure a)
runEvalIOTraced st (EvalIO action) = do
  result <- try (runReaderT action st)
  case result of
    Right val -> pure (Right val)
    Left (err :: SomeException)
      | Just (_ :: SomeAsyncException) <- fromException err -> throwIO err
      | Just (NixEvalError _ failure _) <- fromException err -> pure (Left failure)
      | Just (NixAbortError failure _ _) <- fromException err -> pure (Left failure)
      | otherwise -> pure (Left (untracedFailure (exceptionMessage err)))

-- | What a session fetched for each input, for a later session of the same
-- command to go on from, and the files it warned of.  A look at the same work
-- tree twice could find two trees, and would warn of its changes twice, as
-- another parse of a file would of what is in it.
data SessionFetches = SessionFetches !(Map Input FetchedInput) !(Set BS.ByteString)

-- | Nothing fetched.
noFetches :: SessionFetches
noFetches = SessionFetches Map.empty Set.empty

-- | What a session has fetched so far.
sessionFetches :: EvalState -> IO SessionFetches
sessionFetches st = SessionFetches <$> readIORef (esFetchedInputs st) <*> readIORef (esWarnedFiles st)

-- | Take over what an earlier session fetched, as this session's own
-- fetches.  A tree the store no longer holds is left to be fetched again.
adoptFetches :: SessionFetches -> EvalIO ()
adoptFetches (SessionFetches fetches warned) = do
  warnedCell <- EvalIO (asks esWarnedFiles)
  EvalIO (liftIO (modifyIORef' warnedCell (<> warned)))
  held <- Map.fromList <$> filterM (adoptStorePath . fetchedPath . snd) (Map.toList fetches)
  cell <- EvalIO (asks esFetchedInputs)
  EvalIO (liftIO (modifyIORef' cell (<> held)))

-- | The failure an action raises, for a caller that reports it and goes on
-- evaluating.
failureRaised :: EvalIO Void -> EvalIO EvalFailure
failureRaised action = EvalIO $ do
  st <- ask
  either id absurd <$> liftIO (runEvalIOTraced st action)

-- | Run an action with import from derivation refused, as
-- @allow-import-from-derivation = false@ refuses it.
refusingImports :: EvalIO a -> EvalIO a
refusingImports (EvalIO action) = EvalIO (local refused action)
  where
    refused st = st {esPolicy = (esPolicy st) {epImportFromDerivation = RefuseImportFromDerivation}}

-- ---------------------------------------------------------------------------
-- Downloads
-- ---------------------------------------------------------------------------

-- | Where a fetch reads a URL from: the file a @file:@ URL names, as the
-- transfer under upstream's fetchers reads the URL ('fileUrlRead'), or
-- the HTTP client for any other URL, showing its server the credential, if
-- one is given.  A @file:@ URL that transfer takes no file from is refused in
-- the words a failed download of it takes.
downloadSourceOf :: SP.StoreDir -> Maybe Credential -> Text -> Either Text DownloadSource
downloadSourceOf storeDir credential url = case fileUrlRead storeDir url of
  Just (Right file) -> Right (LocalFile file)
  Just (Left refusal) -> Left (attemptFailureMessage (fileUrlFailure url (T.unpack (fileUrlRefusalDetail refusal))))
  Nothing -> Right (maybe RemoteUrl CredentialedUrl credential url)

-- | What a tarball fetch refuses of a @file:@ URL before it downloads
-- anything (@downloadTarball_@ in tarball.cc): a path with nothing
-- there, and a directory, named as a repository when it holds Git's or
-- Mercurial's metadata.  The path is the one upstream's own reading of
-- the URL names ('fileUrlPath', @urlPathToPath@ there), which the file
-- system resolves, and not the one the transfer then reads, so a URL the
-- two read differently passes here and fails in the transfer, as
-- upstream's does.
localArchiveRefusal :: SP.StoreDir -> Text -> IO (Maybe FetchFailure)
localArchiveRefusal storeDir url = case fileUrlPath storeDir url of
  Nothing -> pure Nothing
  Just named -> do
    let path = T.unpack named
    there <- Dir.doesPathExist path
    directory <- Dir.doesDirectoryExist path
    git <- Dir.doesPathExist (path </> ".git")
    hg <- Dir.doesPathExist (path </> ".hg")
    let quoted = "\"" <> named <> "\""
        repository scheme = refused ("tarball " <> quoted <> " is a repository, not a tarball. Please use `" <> scheme <> "` as the scheme.")
    pure $ case (there, directory) of
      (False, _) -> refused ("tarball " <> quoted <> " does not exist.")
      (True, True)
        | git -> repository "git+file"
        | hg -> repository "hg+file"
        | otherwise -> refused ("tarball " <> quoted <> " is a directory, not a file.")
      (True, False) -> Nothing
  where
    refused = Just . FetchFailure []

-- ---------------------------------------------------------------------------
-- Store copy helpers
-- ---------------------------------------------------------------------------

-- | A new scratch directory under the system temp dir: the prefix and an
-- unpredictable suffix, created exclusively, so an existing path fails the
-- fetch rather than being adopted.  The join is a forward slash, which git
-- and the store's copies accept on every host.
newScratchDirectory :: Text -> IO FilePath
newScratchDirectory prefix = do
  tmpBase <- Dir.getTemporaryDirectory
  suffix <- getRandomBytes scratchSuffixBytes
  let dir = tmpBase <> "/" <> T.unpack (prefix <> bytesToHexText suffix)
  dir <$ Dir.createDirectory dir

-- | The host's spelling of a name that is one entry of a directory: not
-- empty, @.@ or @..@, and holding no separator and no drive, so a path
-- built of such names stays below the directory it starts from.
scratchEntryName :: BS.ByteString -> Maybe OP.OsPath
scratchEntryName bytes = do
  name <- hostPathFromBytes bytes
  guard (OP.isValid name && OP.splitDirectories name == [name] && not (OP.hasDrive name) && name `notElem` [asciiPath ".", asciiPath ".."])
  pure name

-- | The prefix of a tarball fetch's scratch directory.
tarballScratchPrefix :: Text
tarballScratchPrefix = "nova-nix-tarball-"

-- | The file a zip's download is written to in the scratch directory,
-- whose other files are numbered blobs.
zipDownloadName :: FilePath
zipDownloadName = "download.zip"

-- | Run an action with a scratch directory of its own ('newScratchDirectory'),
-- removed however the action ends, a failure to remove it reported and
-- ignored ('removeTemporary') so the action's outcome stands.
withScratchDirectory :: Text -> (FilePath -> EvalIO a) -> EvalIO a
withScratchDirectory prefix use = EvalIO $ do
  st <- ask
  liftIO (bracket (newScratchDirectory prefix) (removeTemporary (esLogger st)) (\dir -> let EvalIO action = use dir in runReaderT action st))

-- | How a source is read: through the evaluation's access checks,
-- the root's symlinks followed, as a path value's copy does; or from the
-- host's file system as it is, past the checks and with the root taken
-- as it is, a symlink as a symlink, as upstream archives a flake input's
-- path through the host's accessor.  A host source's path is canonical
-- lexically already, so no @..@ in it is read through a link.
data SourceReach = CheckedSource | HostSource

-- | The tree at a path, read through the evaluation's access checks and kept
-- nowhere.  A link on the way to the path is refused, and one at the path is
-- the tree, as upstream reads a tree through its source accessor.
sourceTree :: Text -> EvalIO NAR.NarEntry
sourceTree path = do
  accessPathDirect path
  refuseSymlinkedAncestor path
  resolved <- evalStoreTextPath path
  caseHack <- readCaseHack path
  fst <$> serialiseSource CheckedSource path caseHack resolved

-- | Copy a path (file or directory) to the store, as 'copyPathToStore'
-- does.
copySource :: PendingOrigin -> Text -> Text -> Set SP.StorePath -> Maybe (BS.ByteString, BS.ByteString -> Text) -> EvalIO Text
copySource origin srcPath name refs pin = do
  -- The tree behind the root's symlinks, under the root's own name, as
  -- upstream's copyPathToStore and addPath store path.resolveSymlinks()
  -- under path.baseName(); the walk checks the policy on the way.
  accessPath srcPath
  walked <- walkedPath ResolveFull srcPath
  source <- walkedSource walked
  let shown = bytesToTextLossy walked
  caseHack <- readCaseHack shown
  (entry, _) <- serialiseSource CheckedSource shown caseHack source
  storeNarEntry origin name refs pin entry

-- | Add a fetched tree to the store under the name, and allow it: its store
-- path, and the digest of its NAR.
storeFetched :: Text -> NAR.NarEntry -> EvalIO (Text, BS.ByteString)
storeFetched name entry = do
  let nar = NAR.serialise entry
  storePath <- storeNar Fetched name Set.empty Nothing entry nar
  pure (storePath, sha256Digest nar)

-- | Add a tree to the store under the name, held to the pin, and allow
-- it, as 'storeNar' does with the tree's NAR.
storeNarEntry :: PendingOrigin -> Text -> Set SP.StorePath -> Maybe (BS.ByteString, BS.ByteString -> Text) -> NAR.NarEntry -> EvalIO Text
storeNarEntry origin name refs pin entry = storeNar origin name refs pin entry (NAR.serialise entry)

-- | Add a tree, given as its entry and the NAR of it, to the store under
-- the name, held to the pin, and allow it.  Content-addressed like
-- upstream addToStore: recursive NAR sha256 under the caller's name.
-- Same content means same path, so what is there is this tree where the
-- path is valid, and is kept only when it is this one where it is not
-- ('placeTree'): changed source content can never
-- serve stale bytes from an earlier copy.  A tree with references is
-- added with them ('addedWithReferences') and then held to the pin by its
-- path, as upstream's addPath adds such a copy before it compares the
-- path added with the one the pin makes (primops.cc), so one the pin
-- refuses stays in the store; under one name and one set of references
-- the two paths differ exactly when the digests do, and the NAR is not
-- serialised again to compare them.  Any other tree is held to the pin
-- before anything is written.
storeNar :: PendingOrigin -> Text -> Set SP.StorePath -> Maybe (BS.ByteString, BS.ByteString -> Text) -> NAR.NarEntry -> BS.ByteString -> EvalIO Text
storeNar origin name refs pin entry nar
  | not (Set.null refs) = do
      sp <- addedWithReferences name refs entry
      for_ pin $ \(expected, mismatch) ->
        when (makeFixedOutputPathWithReferences name "sha256" NarIngestion expected refs /= Right sp) $
          throwEvalError (mismatch narDigest)
      let destPath = canonicalStorePathText sp
      allowPath destPath
      pure destPath
  | otherwise = do
      heldToPin
      -- The name is refused only once the tree is hashed, as upstream's
      -- is: the refusal names the path the copy would have had.
      sp <- storePathOrThrow (makeFixedOutputPath name "sha256" NarIngestion narDigest)
      let destPath = canonicalStorePathText sp
      -- Restored from the entry just hashed, not copied from the source:
      -- the store's volume may fold a pair the source's keeps apart, and
      -- the tree that lands is exactly the one the address names.
      writtenFor origin sp (pure (NarWrite name nar)) (placeEntry sp entry)
      recordStoreWrite origin destPath [] SP.WriteRecursive
      allowPath destPath
      pure destPath
  where
    narDigest = sha256Digest nar
    heldToPin = traverse_ throwEvalError (pinMismatch pin narDigest)

-- | Add a copy of a store path that has references to the session's
-- store at once, with those references, at the @source@ path they and
-- its NAR make ('Nix.Store.addSourceTree'), answering that path.
-- Upstream's addPath adds such a copy through addToStore in any mode,
-- where it only names one with none in read-only evaluation (primops.cc,
-- 2.33.0 and later).  The references are those of a path the store
-- holds, or of one evaluation made, which a read-write session adds first
-- with the rest of what evaluation made, as 'writtenFor' adds what a text
-- refers to; a read-only session adds nothing of its own, so a reference
-- the store does not hold is the store's to refuse.
addedWithReferences :: Text -> Set SP.StorePath -> NAR.NarEntry -> EvalIO SP.StorePath
addedWithReferences name refs entry = do
  st <- EvalIO ask
  ops <- case esStore st of
    ReadOnlySession _ ops -> pure ops
    ReadWriteSession ops -> ops <$ addMadeOrFail ops
  wrapIO (soAddSourceTree ops name refs entry) >>= either throwStoreRefusal pure

-- | The archive a URL serves, unpacked as upstream's tarball fetcher
-- unpacks one and added to the store under the name, as
-- 'fetchArchiveToStore' fetches it, but not allowed: a search path entry
-- upstream downloads is not ('downloadEntry').  What was downloaded is given
-- beside the store path.  It gives the name it is stored under, or why it has
-- none, and is held to what the last function given holds it to before any of
-- it is stored.  A download the session's cache holds a fresh result of, as
-- any result of a commit's archive is, is not made again, and one it holds an
-- expired result of is asked about first ('cachedFetch').
fetchArchive :: ArchiveTree -> TarballUrl -> (Downloaded -> Either Text Text) -> (Downloaded -> EvalIO ()) -> EvalIO (Either FetchFailure (Text, Downloaded))
fetchArchive tree parsed nameOf hold = do
  st <- EvalIO ask
  refusal <- wrapIO (localArchiveRefusal (esStoreDir st) url)
  case refusal of
    Just failure -> pure (Left failure)
    Nothing -> case downloadSourceOf (esStoreDir st) (archiveCredential tree) url of
      Left message -> pure (Left (FetchFailure [] message))
      Right source -> withScratchDirectory tarballScratchPrefix $ \scratch ->
        cachedFetch
          (ArchiveFetch tree)
          url
          nameOf
          hold
          (downloadArchive st scratch parsed source)
          (storeUnpacked scratch)
  where
    url = tarballUrlText parsed
    storeUnpacked scratch provenance (warnings, unpacked) = do
      mapM_ warnMessage warnings
      traverse (storeArchive scratch nameOf hold (pvImmutable provenance)) unpacked

-- | An archive's download, unpacked in the scratch directory.  A URL for a
-- zip, one whose parsed path's last segment ends in @.zip@ in any case
-- ('isZipUrl', as @downloadTarball_@ in tarball.cc decides), is
-- downloaded to a file first, so the archive is read through its central
-- directory, as upstream reads it.
downloadArchive :: EvalState -> FilePath -> TarballUrl -> DownloadSource -> Maybe (ETag, Entry) -> IO (Either Text (Delivery Entry ([Text], Either FetchFailure (DatedTree Blob))))
downloadArchive st scratch parsed source held
  | isZipUrl (tarballParsedUrl parsed) = downloadFileConditional (esLogger st) (esTransferPolicy st) held url source archive >>= traverse (traverse (const (unpackArchiveFile scratch archive)))
  | otherwise = withUrlBodyConditional (esLogger st) (esTransferPolicy st) held url source (unpackArchive scratch)
  where
    url = tarballUrlText parsed
    archive = scratch </> zipDownloadName

-- | A file's download ('fetchFile'), its store path allowed, as upstream
-- allows the path every fetcher returns.
fetchAllowedFile :: Maybe Credential -> (BS.ByteString -> EvalIO ()) -> Text -> Text -> (Downloaded -> EvalIO ()) -> EvalIO (Either Text Text)
fetchAllowedFile credential holdBody url name hold =
  fetchFile credential holdBody url name hold >>= traverse (\storePath -> storePath <$ allowPath storePath)

-- | A file's download, added to the store under the name at the path its
-- bytes and the name give, as 'fetchFileToStore' fetches it.  What was
-- downloaded, and before it the bytes themselves, are held to what the
-- functions given hold them to before anything is written.  A download the
-- session's cache holds a fresh result of is not made again, one it holds
-- an expired result of is asked about first, and one that fails while it
-- holds one is its result ('cachedFetch').  The server is shown the
-- credential, if one is given.
fetchFile :: Maybe Credential -> (BS.ByteString -> EvalIO ()) -> Text -> Text -> (Downloaded -> EvalIO ()) -> EvalIO (Either Text Text)
fetchFile credential holdBody url name hold = do
  st <- EvalIO ask
  case downloadSourceOf (esStoreDir st) credential url of
    Left message -> pure (Left message)
    Right source ->
      bimap refusedWith fst
        <$> cachedFetch
          (FileFetch name)
          url
          (const (Right name))
          hold
          (\held -> downloadBytesConditional (esLogger st) (esTransferPolicy st) held url source)
          storeFile
  where
    refusedWith (FetchFailure _ message) = message
    storeFile provenance bytes = do
      let downloaded = Downloaded {downloadedDigest = sha256Digest bytes, downloadedModified = 0, downloadedImmutable = pvImmutable provenance}
      holdBody bytes
      hold downloaded
      path <- addFixedOutputFile Fetched name bytes
      pure (Right (path, downloaded))

-- | The message of a pin a digest does not meet, when there is a pin and
-- the digest is not it.
pinMismatch :: Maybe (BS.ByteString, BS.ByteString -> Text) -> BS.ByteString -> Maybe Text
pinMismatch pin digest = case pin of
  Just (expected, mismatch) | expected /= digest -> Just (mismatch digest)
  _ -> Nothing

-- | Hold what is fetched to nothing.
heldToNothing :: a -> EvalIO ()
heldToNothing _ = pure ()

-- | Hold a download to the pin the fetch was given, if it was given one.
-- Another digest ends the command with the status of a hash mismatch, as that
-- of a fixed-output build does.
holdToPin :: Maybe (BS.ByteString, BS.ByteString -> Text) -> Downloaded -> EvalIO ()
holdToPin pin = traverse_ (throwOutsideError hashMismatchStatus) . pinMismatch pin . downloadedDigest

-- | What a cached fetch fetches, which decides what its entry is kept
-- under, how its result is added to the store, and what a transfer that
-- fails while an expired copy is held does.
data FetchKind
  = -- | A file: kept under its URL and the name given, which it is stored
    -- under, added as one file, and, when its transfer fails, the expired
    -- copy is the result, with a warning of the failure.
    FileFetch !Text
  | -- | An archive: kept under its URL alone, added as the NAR of its
    -- tree, and a transfer that fails is a failure.
    ArchiveFetch !ArchiveTree

-- | Which tree an archive's URL serves.
data ArchiveTree
  = -- | Whichever it serves now, so what it served is a result until it
    -- expires.
    ServedTree
  | -- | A commit's, so what it served never expires.  It is kept under the
    -- URL given, which names the commit, whichever the forge was asked at: a
    -- forge has several for the tree, and which one is asked depends on the
    -- credential it is shown, given here too.
    CommitTree !Text !(Maybe Credential)

-- | What the server of an archive is shown.
archiveCredential :: ArchiveTree -> Maybe Credential
archiveCredential tree = case tree of
  ServedTree -> Nothing
  CommitTree _ credential -> credential

-- | What an entry of a fetch is kept under.
fetchKey :: FetchKind -> Text -> Key
fetchKey kind url = case kind of
  FileFetch name -> FileKey url name
  ArchiveFetch ServedTree -> TarballKey url
  ArchiveFetch (CommitTree kept _) -> TarballKey kept

-- | The URLs a download is kept under, given those it went through.
keptUrls :: FetchKind -> NE.NonEmpty Text -> NE.NonEmpty Text
keptUrls kind through = case kind of
  ArchiveFetch (CommitTree kept _) -> NE.singleton kept
  _ -> through

-- | How a fetch's result is added to the store, which with its name and
-- digest gives its store path.
fetchIngestion :: FetchKind -> FileIngestionMethod
fetchIngestion kind = case kind of
  FileFetch _ -> FlatIngestion
  ArchiveFetch _ -> NarIngestion

-- | A fetch that downloads what a URL serves and keeps it in the session's
-- download cache ('esDownloadCache'), as upstream's fetchers keep theirs.
--
-- What the cache held for the key decides ('decide'): nothing is held,
-- or the store no longer has what the entry names, or the entry gives no name
-- to look for there, and the URL is downloaded; a fresh entry's result is the
-- fetch's, and no request is made; an expired entry's validator, when it has
-- one, is sent with the request, and a server that answers that the copy is
-- current keeps the entry's result for another @tarball-ttl@ seconds.  An
-- entry of a commit's archive is always fresh ('CommitTree').  A download is
-- kept under every URL it was redirected through, but a commit's archive under
-- its own alone.  A session with no cache downloads each time and keeps
-- nothing.
--
-- The caller gives the kind of fetch, the URL, the name a download is stored
-- under, what a held copy is held to before it is the result, and how a body
-- is downloaded (given the held copy to ask about) and added to the store
-- (giving the store path and what the entry keeps of it).
cachedFetch ::
  FetchKind ->
  Text ->
  (Downloaded -> Either Text Text) ->
  (Downloaded -> EvalIO ()) ->
  (Maybe (ETag, Entry) -> IO (Either Text (Delivery Entry body))) ->
  (Provenance -> body -> EvalIO (Either FetchFailure (Text, Downloaded))) ->
  EvalIO (Either FetchFailure (Text, Downloaded))
cachedFetch kind url nameOf hold download store = do
  available <- EvalIO (asks esDownloadCache) >>= wrapIO
  case available of
    Nothing -> transfer Nothing Nothing
    Just cache -> do
      now <- clockSeconds
      recorded <- wrapIO (lookupEntry cache key)
      held <- case recorded of
        Just entry | Right name <- nameOf (entryDownloaded entry) -> do
          valid <- entryHeld name method entry
          pure (entry <$ guard valid)
        _ -> pure Nothing
      let decision = case kind of
            ArchiveFetch (CommitTree _ _) -> maybe Download UseHeld held
            _ -> decide (dcTtl cache) now held
      case decision of
        Download -> transfer (Just cache) Nothing
        UseHeld entry -> reuse entry
        Revalidate entry -> transfer (Just cache) (Just entry)
  where
    key = fetchKey kind url
    method = fetchIngestion kind
    reuse entry = do
      hold (entryDownloaded entry)
      name <- either throwOutside pure (nameOf (entryDownloaded entry))
      Right . (,entryDownloaded entry) <$> heldPath name method entry
    transfer cache held = do
      delivered <- wrapIO (download (held >>= validatorOf))
      case delivered of
        Left message -> failedTransfer held message
        Right (Delivered provenance body) -> do
          stored <- store provenance body
          for_ stored (keep cache provenance (pvETag provenance))
          pure stored
        Right (NotModified entry provenance) -> do
          result <- reuse entry
          for_ result (keep cache provenance (notModifiedETag key entry (pvETag provenance)))
          pure result
    keep cache provenance validator (_, downloaded) = for_ cache (\kept -> keepDownload kept key (keptUrls kind (pvUrls provenance)) validator downloaded)
    -- What a request carries to ask whether an entry is current: its
    -- validator, when it has one.
    validatorOf entry = case entryETag entry of
      Just etag -> Just (etag, entry)
      Nothing -> Nothing
    failedTransfer held message = case (kind, held) of
      (FileFetch _, Just entry) -> do
        warnMessage (message <> "; using cached version")
        reuse entry
      _ -> pure (Left (FetchFailure [] message))

-- | Whether the store holds what an entry names.  A store that is told
-- what is wanted is told of it first, so that it is not collected before
-- the fetch's result is used.
entryHeld :: Text -> FileIngestionMethod -> Entry -> EvalIO Bool
entryHeld name method entry = case makeFixedOutputPath name "sha256" method (downloadedDigest (entryDownloaded entry)) of
  Left _ -> pure False
  Right sp -> do
    st <- EvalIO ask
    case soEvalWrites (sessionOps (esStore st)) of
      AddedAsMade made -> wrapIO (moHold made sp) >>= either throwOutside pure
      WrittenInDirectory -> pure ()
    storePathHeld sp

-- | The store path a held entry's digest names, as a fetch's result.
heldPath :: Text -> FileIngestionMethod -> Entry -> EvalIO Text
heldPath name method entry =
  canonicalStorePathText <$> storePathOrThrow (makeFixedOutputPath name "sha256" method (downloadedDigest (entryDownloaded entry)))

-- | Keep a download in the cache under each URL given ('keptUrls'), with
-- the validator it is to be asked about next.  A cache that cannot be
-- written is warned of, and the download stands.
keepDownload :: DownloadCache -> Key -> NE.NonEmpty Text -> Maybe ETag -> Downloaded -> EvalIO ()
keepDownload cache key urls validator downloaded = do
  now <- clockSeconds
  let entry = Entry {entryTime = now, entryETag = validator, entryDownloaded = downloaded}
  outcomes <- wrapIO (traverse (\url -> recordEntry cache (withKeyUrl url key) entry) (NE.toList urls))
  case lefts outcomes of
    failure : _ -> warnMessage ("cannot update the download cache: " <> ioFailureMessage failure)
    [] -> pure ()

-- | The time, in seconds since the epoch.
clockSeconds :: EvalIO Int64
clockSeconds = wrapIO (floor <$> getPOSIXTime)

-- | Hash a fetched tree's NAR, hold it to what the second function given
-- holds it to, and restore it at the store path that its hash and the name
-- the first gives make, as a fetch result.  The tree's files are read from
-- the scratch directory the fetch wrote them to.  The URL the server says the
-- archive stays at goes with it, if there is one.
storeArchive :: FilePath -> (Downloaded -> Either Text Text) -> (Downloaded -> EvalIO ()) -> Maybe Text -> DatedTree Blob -> EvalIO (Text, Downloaded)
storeArchive scratch nameOf hold immutable (DatedTree tree modified) = do
  Hash.NixHash digest <- wrapIO (treeNarHash scratch tree)
  let downloaded = Downloaded {downloadedDigest = digest, downloadedModified = modified, downloadedImmutable = immutable}
  hold downloaded
  name <- either throwOutside pure (nameOf downloaded)
  sp <- storePathOrThrow (makeFixedOutputPath name "sha256" NarIngestion digest)
  let destPath = canonicalStorePathText sp
  writtenFor Fetched sp (NarWrite name <$> wrapIO (treeNarBytes scratch tree)) $
    placeInDirectory sp (unpackFetchedTree scratch tree digest)
  recordStoreWrite Fetched destPath [] SP.WriteRecursive
  pure (destPath, downloaded)

-- | Unpack a fetched tree at the path given from its NAR, whose SHA-256 is
-- given, streamed into the store's unpack sink so its names are spelled for
-- the volume, and answer its symlinks, which are not made.  The tree's files
-- are read from the scratch directory the fetch wrote them to, and a tree
-- that has come to have another NAR since it was hashed is refused.
unpackFetchedTree :: FilePath -> Tree Blob -> BS.ByteString -> CaseSensitivity -> FilePath -> IO (Either Text NarLinks)
unpackFetchedTree scratch tree digest sensitivity path = do
  sink <- newNarUnpackSink sensitivity path
  streamed <- withTreeNarSource scratch tree (sinkNarStream AtEndOfInput sink)
  case streamed of
    Left (NarStreamRefused reason) -> pure (Left reason)
    Left (NarStreamMalformed err) -> pure (Left (narParseRefusal "the fetched tree's NAR does not parse: " err))
    Right (written, _)
      | written /= Hash.NixHash digest -> do
          abortNarUnpack sink
          pure (Left "the fetched tree changed while it was written to the store")
      | otherwise -> closeNarUnpack sink

-- | 'placeInDirectory' with the tree given as the entry evaluation hashed to
-- name the path, so the tree that lands is the one the address names, with
-- the store volume's own sibling-name handling.
placeEntry :: SP.StorePath -> NAR.NarEntry -> EvalIO ()
placeEntry sp entry = placeInDirectory sp (\sensitivity path -> unpackNarTree sensitivity path entry)

-- | Place a tree at the store path the SHA-256 of its NAR makes, in the
-- directory of the store this evaluation was given, unpacked by the action
-- given ('placeTree').  A path the store holds is left as it is ('unlessHeld').
placeInDirectory :: SP.StorePath -> (CaseSensitivity -> FilePath -> IO (Either Text NarLinks)) -> EvalIO ()
placeInDirectory sp unpackAt = do
  void (evalFilePath sp)
  unlessHeld sp (Right ()) place >>= either throwOutside pure
  where
    place logger dir sensitivity path holds = placeTree logger dir sensitivity path holds (unpackAt sensitivity)

-- | Answer the value given where the session's store holds a path, and
-- otherwise run an action that takes the path's lock, given what it places or
-- adopts a tree with: the logger, the store's directory, the case sensitivity
-- of its volume, the path, and the question whether the store holds the path,
-- to ask again under the lock.  Each tree of a store that upstream's database
-- manages counts as valid, so no lock file is made there.
--
-- The store holds a path that is valid and has something at it, whatever that
-- is: a valid tree that was changed stays as it is, as in upstream's store.  A
-- valid path with nothing at it is not held, so that the registration stands
-- and the tree it names is put back.
--
-- The session's store is opened before it is asked: no collection runs while
-- a process has the store open, so a path that is held stays there for the
-- evaluation, and neither the lock file ("Nix.Store.Lock") nor the tree that is
-- being placed is removed.  A read-only session's queries do not open it.
unlessHeld :: SP.StorePath -> a -> (Logger -> SP.StoreDir -> CaseSensitivity -> SP.StorePath -> IO Bool -> IO a) -> EvalIO a
unlessHeld sp answer locking = do
  st <- EvalIO ask
  let holds = do
        valid <- Set.member sp <$> sqValidPaths (snd (sessionQueries (esStore st))) (Set.singleton sp)
        if valid then occupied (storeFilePath (esStoreDir st) sp) else pure False
  wrapIO $ do
    soOpen (sessionOps (esStore st))
    held <- holds
    if held
      then pure answer
      else do
        -- Probed per tree rather than carried in 'EvalState': the store
        -- directory need not exist when evaluation starts, and the probe
        -- answers for a path on disk.  It is one pathconf call.
        sensitivity <- probeCaseSensitivity (SP.unStoreDir (esStoreDir st))
        locking (esLogger st) (esStoreDir st) sensitivity sp holds
