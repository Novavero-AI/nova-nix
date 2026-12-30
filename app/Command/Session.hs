{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the commands of nova-nix share: the session a command evaluates in,
-- what its builds run under, the store it uses, where the configuration is,
-- and how it prints and fails.
--
-- "Main" loads the configuration and gives it to the command, with the
-- command line's options and the store.  A command that evaluates takes the
-- session's store from 'withReadOnlySession' or 'withReadWriteSession', or
-- makes a 'ReadWriteSession' of what 'withCommandStore' gives.  It runs the
-- session over that with 'withSource', or with 'withCliSession' where it has
-- no source to read.
module Command.Session
  ( -- * The session an evaluation runs in
    withCliSession,
    withFetchingSession,
    withSource,
    evalOrExit,
    withReadWriteSession,
    withReadOnlySession,
    addMade,
    sessionObjects,
    pureEvalFor,

    -- * Flakes and their registries
    commandInputContext,
    flakeRegistryFiles,
    flakeRegistrySources,

    -- * Builds
    BuildCommandStop (..),
    reportStop,
    buildConfigFor,
    readKernelFile,
    commandOpenings,

    -- * A command's store and settings
    CommandStore (..),
    commandStoreDir,
    alsoAssigned,
    resolveCommandStore,
    directoryStore,
    withCommandStore,
    daemonStoreConfig,
    refuseUpstreamManaged,
    cliSettings,
    cliAssignments,

    -- * Variables, paths and arguments
    configVariable,
    variableHostPath,
    nixConfDirVar,
    configLocations,
    configLocationsFor,
    platformSystemConfDir,
    bytesHostPath,
    profileLinkPlace,
    commandLineBytes,
    unspellableArgument,
    argumentText,

    -- * Printing and failing
    toStdout,
    cliLogger,
    userHome,
    printBytes,
    printWritten,
    Styling,
    stdoutStyling,
    style,
    printJson,
    failError,
    failWith,
    failWithStatus,
    failWithBytes,
    printError,
    exitWithStatus,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (handleJust, try)
import Control.Monad (unless, (>=>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef (readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (Errno (..), ePIPE)
import GHC.IO.Exception (IOException (..))
import Nix.Builder
  ( BuildConfig (..),
    BuildStop (..),
    SubstitutionAccess (..),
    execWrapperConfig,
    stopContext,
    stopReported,
  )
import Nix.Builder.Sandbox (renderSandboxMode)
import Nix.Builder.Settings (machineDefaults, settingsBuildConfig, settingsTransferPolicy)
import Nix.Builtins (parseSearchPathEntry, rootScopeNames)
import Nix.Cli.Args
  ( AutoArg (..),
    CliOpts (..),
    JsonLayout (..),
    PurityFlag (..),
    Source (..),
    evaluatesPurelyByDefault,
    storeFlagOf,
  )
import Nix.Cli.Locking (withLockSettings)
import Nix.Cli.Reference (SystemConfDirSource (..), systemConfDirSource)
import Nix.Config (NixConfig (..))
import qualified Nix.Config as Config
import Nix.Daemon.BuildAccounts (DenyTarget (ProgramData), denyDirectory)
import Nix.Daemon.ClientStore
  ( DaemonAddress,
    DaemonStoreConfig (..),
    clientSettings,
    dialDaemon,
    withDaemonStore,
  )
import Nix.Daemon.Dial (addressPresence)
import Nix.Daemon.Listen (daemonSocketPath)
import Nix.Daemon.Ops (ClientSettings (..))
import Nix.Daemon.StoreChoice
  ( StoreChoice (..),
    StoreProbe (..),
    chooseStore,
    parseStoreTarget,
    storeOverride,
    storeReference,
  )
import Nix.Environment (EnvLookup (..), argumentBytes, lookupEnvBytes, readOnce)
import Nix.ErrorText (errorPrefix, ioFailureMessage, reportUnder)
import Nix.Eval (EvalPolicy (..), Thunk (..), compileSource, evaluated, findInSearchPath, sessionNames)
import Nix.Eval.AutoCall (AutoArgs)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.CRoots (crootsAddThunk)
import Nix.Eval.CallDepth (topLevelCallDepth)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO
  ( EvalFailure (..),
    EvalIO,
    EvalState (..),
    ImportTarget (..),
    SessionSettings (..),
    SessionStore (..),
    evalBaseEnv,
    evalSearchPath,
    nixPathValue,
    readImportTarget,
    renderEvalFailure,
    resolveImportTarget,
    resolveSearchPathRoots,
    runEvalIOTraced,
    sourceCopies,
    untracedFailure,
    withEvalSession,
  )
import Nix.Eval.Policy (ForgeArchives (..), ImportFromDerivation (..), hostPathRules)
import Nix.Eval.SourceError (notRegularFileMessage)
import Nix.Eval.SourceFile (readRegularFile)
import Nix.Eval.SourcePos (stringOrigin)
import Nix.Eval.Symbol (symbolIntern)
import Nix.Eval.Types (mkStrBytes, mkThunkBc)
import Nix.Fetch.CacheHome (lazyDownloadCache)
import Nix.Fetch.Input (InputContext (..), isFlakeId)
import Nix.Flake.Directory (flakeFileName)
import Nix.Flake.Registry (RegistryKind (..), RegistrySource (..), globalRegistrySource)
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (hostPathFromBytes)
import Nix.Json (Json, renderIndentedJson, renderJson)
import Nix.Logger (EscapeFilter (..), Logger, escapeFilterFor, filterLogLine, handleLogger, logWarningBytes)
import Nix.Parser
  ( Parse (..),
    ParsedSource,
    SourceError,
    SourceOrigin (..),
    parseNixWithScope,
    renderParseWarning,
    renderSourceError,
  )
import Nix.Profile.Generation (ProfileLinkPlace (..), configHomeFolder, readHome)
import Nix.Realise (ordinaryFailureStatus, statusExitCode)
import Nix.SearchPath (LookupPathSources (..), NixPathFlag (..), lookupPathEntries, readDefaultNixPath)
import Nix.Store (UpstreamHazard (..), canonicalStoreDir, upstreamManagedRefusal)
import Nix.Store.Access (probeStoreWriting)
import Nix.Store.DB (metaDirName)
import Nix.Store.Ops (EvalObjects (..), StoreOps (..), localQueries, withLocalStore)
import Nix.Store.Path (StoreDir (..), platformStoreDir)
import Nix.Store.Refusal (StoreRefusal (..), refusalReport)
import Nix.Substituter (OpeningScope (..), newCacheOpenings)
import System.Directory
  ( Permissions (executable),
    canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    doesPathExist,
    findExecutable,
    getCurrentDirectory,
    getPermissions,
    makeAbsolute,
  )
import System.Exit (exitWith)
import qualified System.File.OsPath as OsFile
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hFlush, hIsTerminalDevice, hSetBinaryMode, stderr, stdin, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- ---------------------------------------------------------------------------
-- The session an evaluation runs in
-- ---------------------------------------------------------------------------

-- | Canonicalize and read a source file, or the @default.nix@ of a
-- directory, which upstream's @resolveExprPath@ appends to a path that is
-- one and resolves no further (eval.cc), so relative paths in it resolve
-- against the directory.  The canonicalization matters: relative path
-- literals inside the file resolve against the file's directory
-- ('esBaseDir'), and a relative base dir would be re-prefixed on every
-- resolution (doubling it).  An unreadable argument (a missing file, a
-- directory with no @default.nix@, no permission) is a clean CLI error, never
-- an uncaught exception.  Only 'IOException' is caught: an interrupt or any
-- other async exception must abort the run, not print as a read failure.
-- The file is read as an import reads one ('readRegularFile'), so what
-- opens there and is no regular file, a device or a pipe such as
-- @\<(...)@ gives, is refused in upstream's words.
readSourceFile :: FilePath -> IO (FilePath, BS.ByteString)
readSourceFile rawPath = do
  attempt <- try $ do
    canonical <- canonicalizePath rawPath
    isDirectory <- doesDirectoryExist canonical
    let path = if isDirectory then canonical </> directoryExprFile else canonical
    (,) path <$> readRegularFile path
  case attempt of
    Left (e :: IOException) -> do
      hint <- flakeHint rawPath
      failWith ("cannot read " <> T.pack rawPath <> ": " <> ioFailureMessage e <> hint)
    Right (path, Nothing) -> failError (notRegularFileMessage (canonPathValue (T.pack path)))
    Right (path, Just source) -> pure (path, source)

-- | What the refusal of a file that cannot be read adds where a flake may
-- have been meant: a directory that holds a flake and no @default.nix@, or
-- a name that is no file's and that a registry may know.
flakeHint :: FilePath -> IO T.Text
flakeHint rawPath =
  hint <$> doesPathExist rawPath <*> doesFileExist (directory </> BC.unpack flakeFileName)
  where
    hint there flake
      | flake = named "the flake there" directory
      | not there && isFlakeId (TE.encodeUtf8 (T.pack rawPath)) = named "the flake of that name" rawPath
      | otherwise = ""
    directory = if takeFileName rawPath == directoryExprFile then takeDirectory rawPath else rawPath
    named what reference = "\nto name " <> what <> ", write '" <> T.pack reference <> "#'"

-- | The file a directory target stands for.
directoryExprFile :: FilePath
directoryExprFile = "default.nix"

-- | Where @--expr@ and @--arg@ source comes from: text with no file to
-- point at, which its parse errors name as upstream names it and its
-- positions name no file.
exprOrigin :: SourceOrigin
exprOrigin = SourceText stringOrigin

-- | The evaluation policy for this run: the config cascade's settings,
-- with each flag moving its setting from the default.  A flag only moves
-- a setting that way, so a machine configured for restricted evaluation,
-- or with import from derivation off, stays that way whatever the command
-- line says, which is the direction a confinement should fail in.  Pure
-- evaluation alone has a flag that turns it off ('pureEvalFor').
evalPolicyFor :: CliOpts -> NixConfig -> EvalPolicy
evalPolicyFor opts config =
  EvalPolicy
    { epRestrictEval = optRestrictEval opts || ncRestrictEval config,
      epPureEval = pureEvalFor opts config,
      epAllowedUris = ncAllowedUris config,
      epTraceVerbose = optTraceVerbose opts || ncTraceVerbose config,
      epUseRegistries = ncUseRegistries config,
      epImportFromDerivation = importFromDerivationFor opts config,
      epDirtyTrees = Config.dirtyTrees config,
      epForgeArchives = forgeArchives config,
      epExperimentalFeatures = ncExperimentalFeatures config
    }

-- | Whether evaluation is pure in this run.  The last of @--pure-eval@ and
-- @--impure@ on the command line decides.  With neither, the @pure-eval@
-- setting does, and a command that evaluates purely by default
-- ('evaluatesPurelyByDefault') is pure whatever the setting says, as
-- upstream's @nix@ commands are, which set it after they read the
-- configuration.
pureEvalFor :: CliOpts -> NixConfig -> Bool
pureEvalFor opts config = case optPurity opts of
  FlaggedImpure -> False
  FlaggedPure -> True
  PurityNotFlagged -> ncPureEval config || evaluatesPurelyByDefault (optCommand opts)

-- | What @allow-import-from-derivation@ and @trace-import-from-derivation@
-- say for this run.  Off, by the flag or the configuration, the trace is
-- moot, as upstream's has no effect then (@traceImportFromDerivation@ in
-- eval-settings.hh, from 2.34.9).
importFromDerivationFor :: CliOpts -> NixConfig -> ImportFromDerivation
importFromDerivationFor opts config
  | optNoAllowImportFromDerivation opts || not (ncAllowImportFromDerivation config) = RefuseImportFromDerivation
  | ncTraceImportFromDerivation config = TraceImportFromDerivation
  | otherwise = AllowImportFromDerivation

-- | Where the lookup path's entries come from in this run, each as its
-- bytes ('Nix.SearchPath.lookupPathEntries' orders them under the
-- policy).  The command line's, @NIX_PATH@'s and the configuration's are
-- read whatever the policy, so an entry with no UTF-8 reading is refused
-- under pure-eval too; the default entries are looked for where the
-- policy has them.
lookupPathSources :: CliOpts -> NixConfig -> EvalPolicy -> IO (Either T.Text OsPath) -> IO LookupPathSources
lookupPathSources opts config policy home = do
  variable <- nixPathValue
  includes <- mapM (commandLineBytes "-I") (optIncludes opts)
  flags <- mapM nixPathFlagBytes (optNixPathFlags opts)
  defaults <- readDefaultNixPath policy (profileLinkPlace config) home >>= either failError pure
  pure (LookupPathSources includes (ncNixPath config) variable flags defaults)
  where
    nixPathFlagBytes (SetNixPath value) = SetNixPath <$> commandLineBytes "--nix-path" value
    nixPathFlagBytes (ExtendNixPath value) = ExtendNixPath <$> commandLineBytes "--extra-nix-path" value

-- | What a command reads the reference of a flake or an input under.
commandInputContext :: NixConfig -> InputContext
commandInputContext config = InputContext (ncExperimentalFeatures config) hostPathRules (forgeArchives config)

-- | Whether the archive a forge serves of a revision is trusted to be that
-- revision's.
forgeArchives :: NixConfig -> ForgeArchives
forgeArchives config = if ncTrustTarballsFromGitForges config then TrustForgeArchives else CheckForgeArchives

-- | The user's registry file, and the system's where there is one
-- ('Config.flakeRegistryPaths').
flakeRegistryFiles :: IO (OsPath, Maybe OsPath)
flakeRegistryFiles = configLocations >>= either (failWith . ("error: " <>)) pure . Config.flakeRegistryPaths

-- | The flake registries a flake reference is looked up in: what the command
-- line's flags map, the user's, the system's, and the global one the
-- @flake-registry@ setting names ('globalRegistrySource').
flakeRegistrySources :: CliOpts -> NixConfig -> IO (Map RegistryKind RegistrySource)
flakeRegistrySources opts config = do
  (user, system) <- flakeRegistryFiles
  pure . Map.mapMaybe id $
    Map.fromList
      [ (FlagRegistry, Just (RegistryEntries (optRegistryEntries opts))),
        (UserRegistry, Just (RegistryFile user)),
        (SystemRegistry, RegistryFile <$> system),
        (GlobalRegistry, globalRegistrySource hostPathRules (ncFlakeRegistry config))
      ]

-- | The bytes of the name of the data dir's @nix@ directory, which holds
-- the bundled @\<nix/*\>@ expressions, against the working directory
-- when the data dir is relative ('argumentBytes'), the command failing
-- for a Windows one holding an unpaired UTF-16 surrogate.
corepkgsDirBytes :: FilePath -> IO BS.ByteString
corepkgsDirBytes dataDir =
  makeAbsolute (dataDir </> "nix")
    >>= argumentBytes
    >>= maybe (failWith "error: the data directory holds an unpaired UTF-16 surrogate, which has no UTF-8 form") pure

-- | Run an action in the evaluation session of one command
-- ('withEvalSession'), its state's roots allowed.  Every value the
-- action evaluates is used inside it: the session's end frees them.
-- Upstream Nix decides the same things in the same order: under pure-eval
-- the lookup path is empty, so no @-I@, @nix-path@ or @NIX_PATH@
-- contributes; under either mode the roots are allowed and resolved as
-- upstream's constructor allows and resolves its lookup path
-- ('resolveSearchPathRoots'), so @-I nixpkgs=...@ is what makes a
-- nixpkgs tree readable.  The bundled @\<nix/*\>@ expressions, which
-- upstream serves from an in-memory corepkgs filesystem and this binary
-- from its data directory, are no entry in either mode: the evaluator
-- falls back to them after every entry ('sessionCorepkgs'), and their
-- directory is allowed as upstream's corepkgs are always readable.  A
-- @flake:@ entry is looked up in the flake registries the configuration
-- names ('flakeRegistrySources').
withCliSession :: CliOpts -> NixConfig -> StoreDir -> SessionStore -> FilePath -> FilePath -> Regions -> (EvalState -> IO a) -> IO a
withCliSession opts config storeDir store dataDir baseDir regions =
  withSessionOver searchPath opts config storeDir store dataDir baseDir regions
  where
    policy = evalPolicyFor opts config
    searchPath home = lookupPathEntries currentHost policy <$> lookupPathSources opts config policy home

-- | 'withCliSession' for an action that only fetches, with no search path
-- and the working directory as its base: nothing of the command line's own is
-- evaluated in it.  Once the action is through, what the session fetched and
-- made is added to its store ('addMade'), so no action has to see to it, and
-- the next command finds it there.  An action that fails adds nothing.
withFetchingSession :: CliOpts -> NixConfig -> StoreDir -> SessionStore -> FilePath -> (EvalState -> IO a) -> IO a
withFetchingSession opts config storeDir store dataDir action = do
  cwd <- getCurrentDirectory
  withSessionOver (const (pure [])) opts config storeDir store dataDir cwd RegionsCollect $ \st ->
    action st <* addMade store st

-- | An evaluation session with the search path entries that the given action
-- finds from the user's home.
withSessionOver :: (IO (Either T.Text OsPath) -> IO [BS.ByteString]) -> CliOpts -> NixConfig -> StoreDir -> SessionStore -> FilePath -> FilePath -> Regions -> (EvalState -> IO a) -> IO a
withSessionOver entriesFrom opts config storeDir store dataDir baseDir regions action = do
  let policy = evalPolicyFor opts config
  logger <- cliLogger
  -- The lookup path and the download cache both start from the user's home
  -- when nothing else names where they look.
  entries <- entriesFrom userHome
  corepkgs <- corepkgsDirBytes dataDir
  registries <- flakeRegistrySources opts config
  let searchPath = mapM parseSearchPathEntry entries
  downloadCache <- lazyDownloadCache logger (ncTarballTtl config) userHome
  withEvalSession (SessionSettings policy searchPath (Just corepkgs) registries storeDir baseDir regions store logger) $ \st0 -> do
    let st = st0 {esCallDepth = topLevelCallDepth (ncMaxCallDepth config), esTransferPolicy = settingsTransferPolicy config, esDownloadCache = downloadCache, esAccessTokens = ncAccessTokens config}
    evalOrExit st resolveSearchPathRoots
    action st

-- | Parse source into the session's symbol table as it stands
-- ('sessionNames') and bind it against the names the root environment
-- 'withCliSession' builds will bind, which depend on the policy.  What
-- the parse warns of is reported ('cliLogger') whether or not the source
-- parsed and bound, as upstream's parser prints a warning as it reads.
parseForEval :: CliOpts -> NixConfig -> FilePath -> SourceOrigin -> BS.ByteString -> IO (Either SourceError ParsedSource)
parseForEval opts config baseDir origin source = do
  interned <- sessionNames
  let Parse warnings result = parseNixWithScope currentHost interned (rootScopeNames (evalPolicyFor opts config)) baseDir origin source
  logger <- cliLogger
  mapM_ (logWarningBytes logger . renderParseWarning) warnings
  pure result

-- | Run an action on a source in the evaluation session of one command,
-- in the order upstream's commands take them (@main_nix_instantiate@ in
-- nix-instantiate.cc and @main_nix_build@ in nix-build.cc): the session, then
-- the cells @--arg@ and @--argstr@ give ('sessionAutoArgs'), then the source,
-- found, read and parsed.  The action runs with the source's directory as the
-- session's base, and gets the cells and the parsed source.  A failure to
-- find, read or parse is reported and exits.
withSource :: NixConfig -> CliOpts -> StoreDir -> SessionStore -> FilePath -> Regions -> Source -> (EvalState -> AutoArgs -> ParsedSource -> IO a) -> IO a
withSource config opts storeDir store dataDir regions source action = do
  cwd <- getCurrentDirectory
  withCliSession opts config storeDir store dataDir cwd regions $ \st -> do
    autoArgs <- sessionAutoArgs opts config cwd st
    (baseDir, origin, text) <- sourceText cwd st source
    parseForEval opts config baseDir origin text >>= \case
      Left err -> failSource err
      Right parsed -> action (st {esBaseDir = baseDir}) autoArgs parsed

-- | The cells a source's function is called with, made in name order, one
-- after another, each name interned after its expression, as upstream's
-- @getAutoArgs@ makes them (common-eval-args.cc): an expression is parsed
-- into the symbol table the arguments before it have filled.  An @--arg@
-- expression is parsed from the argument's bytes, relative paths against the
-- working directory, before the source is read, and evaluated in the root
-- environment only when the function uses it; an @--argstr@ value is a
-- string of the argument's bytes.
-- A name is an attribute name, which is text here, so one whose bytes have no
-- UTF-8 reading is refused where upstream keeps the bytes.  Each cell
-- outlives the step that makes it, so it is registered as a root
-- ("Nix.Eval.CRoots").
sessionAutoArgs :: CliOpts -> NixConfig -> FilePath -> EvalState -> IO AutoArgs
sessionAutoArgs opts config cwd st =
  Map.fromList <$> traverse (prepare >=> evalOrExit st . cell) (Map.toAscList (optAutoArgs opts))
  where
    prepare (rawName, arg) = do
      let flag = autoArgFlag arg
      nameBytes <- commandLineBytes flag rawName
      name <- either (const (failWith ("error: " <> flag <> ": invalid UTF-8 in argument name"))) pure (TE.decodeUtf8' nameBytes)
      made <- case arg of
        AutoArgExpr source ->
          commandLineBytes flag source >>= parseForEval opts config cwd exprOrigin >>= either failSource (pure . Left)
        AutoArgString value -> Right <$> commandLineBytes flag value
      pure (name, made)
    cell (name, made) = do
      thunk <- either (compileSource >=> mkThunkBc (evalBaseEnv st)) (evaluated . mkStrBytes) made
      crootsAddThunk (unThunk thunk)
      (name, thunk) <$ symbolIntern name
    autoArgFlag (AutoArgExpr _) = "--arg"
    autoArgFlag (AutoArgString _) = "--argstr"

-- | What a source is read from: the directory relative
-- paths in it resolve against, its origin and its bytes.  A @\<NAME\>@
-- is found and read as @import \<NAME\>@ finds and reads its file
-- ('findInSearchPath', 'resolveImportTarget'), failing as that does, so
-- a file in the store keeps its store path's spelling and a path literal
-- in it names a place in that store path.  Standard input is read to its
-- end, every byte as it arrives, as upstream's @parseStdin@ drains it
-- (eval.cc at 2.36.0), and relative paths in it resolve against the
-- working directory.
sourceText :: FilePath -> EvalState -> Source -> IO (FilePath, SourceOrigin, BS.ByteString)
sourceText _ _ (TargetFile path) = fileSource path
sourceText cwd st (TargetSearchPath name) = do
  nameBytes <- commandLineBytes "<NAME>" name
  (target, source) <- evalOrExit st $ do
    located <- findInSearchPath (evalSearchPath st) nameBytes >>= resolveImportTarget cwd
    (,) (importTargetName located) <$> readImportTarget located
  pure (takeDirectory target, SourceFile (T.pack target), source)
sourceText cwd _ (TargetExpr source) = (,,) cwd exprOrigin <$> commandLineBytes "--expr" source
sourceText cwd _ TargetStdin = do
  hSetBinaryMode stdin True
  (,,) cwd SourceStdin <$> BS.hGetContents stdin

-- | A source file's directory, origin and bytes ('readSourceFile').
fileSource :: FilePath -> IO (FilePath, SourceOrigin, BS.ByteString)
fileSource rawPath = do
  (filePath, source) <- readSourceFile rawPath
  pure (takeDirectory filePath, SourceFile (T.pack filePath), source)

-- | Run an evaluation, reporting a failure and exiting with its status:
-- the status of a build the evaluation started and that failed, or 1.
evalOrExit :: EvalState -> EvalIO a -> IO a
evalOrExit st action =
  runEvalIOTraced st action >>= \case
    Left failure -> failWithStatus (failureStatus failure) (renderEvalFailure failure)
    Right value -> pure value

-- | Run an action with a session's store that a build uses, under the
-- command's build configuration.
withReadWriteSession :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> (SessionStore -> IO a) -> IO a
withReadWriteSession config opts store openings action =
  withCommandStore store config opts (buildConfigFor config opts openings) (action . ReadWriteSession)

-- | Run an action with a read-only session's store for a command's store,
-- as @nix-instantiate --eval@ runs read-only (@main_nix_instantiate@ in
-- nix-instantiate.cc).  In a store opened directly its queries make no
-- store and write no row ('localQueries', beside whose database SQLite
-- can make its wal-index files).  The store's operations open it only to
-- add what a fetcher fetched, as upstream's fetchers add theirs in any
-- mode, or to build: an output a context names is realised by a build that
-- refuses every substitution ('RefuseSubstitution'), which in a store
-- upstream Nix manages opens nothing.  Through a daemon the queries and
-- the operations are the daemon's, which connect when first asked, and
-- the daemon realises an output a context names as it chooses.
withReadOnlySession :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> (SessionStore -> IO a) -> IO a
withReadOnlySession config opts store openings action =
  withCommandStore store config opts readOnlyConfig $ \ops -> action (ReadOnlySession (queriesOf store ops) ops)
  where
    readOnlyConfig dir = (\buildConfig -> buildConfig {bcSubstitution = RefuseSubstitution}) <$> buildConfigFor config opts openings dir
    queriesOf (LocalCommandStore dir) _ = localQueries dir
    queriesOf (DaemonCommandStore {}) ops = soQueries ops

-- | Add what a session's evaluation made to its store, which a read-only
-- session leaves as it is.
addMade :: SessionStore -> EvalState -> IO ()
addMade session st = case session of
  ReadOnlySession _ _ -> pure ()
  ReadWriteSession ops -> sessionObjects st >>= soAddEvalObjects ops >>= either (failWith . refusalReport) pure

-- | What a session's evaluation made: the copies of the paths it coerced,
-- the trees it wrote and the derivations it recorded, as the store adds
-- them ('soAddEvalObjects').
sessionObjects :: EvalState -> IO EvalObjects
sessionObjects st =
  EvalObjects
    . sourceCopies
    <$> readIORef (esSourcePathCache st)
    <*> readIORef (esStoreWriteCache st)
    <*> readIORef (esDrvClosure st)

-- ---------------------------------------------------------------------------
-- Builds
-- ---------------------------------------------------------------------------

-- | Why a build command stopped once evaluation was done.
data BuildCommandStop
  = -- | The store refused evaluation's objects.
    AddRefused !StoreRefusal
  | -- | The build stopped.
    BuildStopped !BuildStop
  | -- | The out-link could not be made or rooted.
    LinkRefused !T.Text

-- | Report why a build command stopped once evaluation was done, and exit.
reportStop :: BuildCommandStop -> IO a
reportStop stop = case stop of
  -- Reported as upstream reports an error, under the lines of context
  -- the store gave its refusal.
  AddRefused refusal -> failWith (refusalReport refusal)
  -- Reported as upstream reports an error, under any lines of context
  -- the stop carries, its lines after the first indented under it, and
  -- exited with upstream's status for what failed
  -- ('Nix.Realise.realiseFailureStatus'), which is not printed.
  BuildStopped stopped -> do
    let (msg, code) = stopReported stopped
    printError (reportUnder (TE.encodeUtf8 errorPrefix) (stopContext stopped) msg)
    exitWithStatus code
  LinkRefused err -> failWith ("build: " <> err)

-- | The configuration a command's builds run under: what its settings
-- give, on this machine, with the launchers its options name.  The command
-- is one scope for opening the caches its runs ask, so it opens each once,
-- as upstream's process does: the scope is the one 'commandOpenings' made
-- for the command, which every configuration the command builds is given.
buildConfigFor :: NixConfig -> CliOpts -> OpeningScope -> StoreDir -> IO BuildConfig
buildConfigFor config opts openings storeDir = do
  wrappers <- either failWith pure (execWrapperConfig (optExecWrappers opts)) >>= checkExecWrappers
  defaults <- machineDefaults readKernelFile >>= either (failWith . ("error: " <>)) pure
  pure (settingsBuildConfig defaults openings config storeDir) {bcExecWrappers = wrappers}

-- | A kernel file's bytes, or 'Nothing' when it cannot be read, which
-- upstream takes as no limit.  The open takes the path's own bytes, and only
-- 'IOException' is caught.
readKernelFile :: OsPath -> IO (Maybe BS.ByteString)
readKernelFile path = do
  result <- try (OsFile.readFile' path) :: IO (Either IOException BS.ByteString)
  pure (either (const Nothing) Just result)

-- | Resolve every launcher before any building starts, so a typo'd path is
-- a configuration error now rather than a build failure after the whole
-- closure has been realized.  A bare name resolves through @PATH@, the way
-- a shell would; anything else has to be an executable file where it says.
checkExecWrappers :: Map.Map T.Text FilePath -> IO (Map.Map T.Text FilePath)
checkExecWrappers = Map.traverseWithKey check
  where
    check system path
      | path == takeFileName path =
          findExecutable path
            >>= maybe (failWith ("--exec-wrapper " <> system <> ": " <> T.pack path <> " is not on PATH")) pure
      | otherwise = do
          there <- doesFileExist path
          if not there
            then failWith ("--exec-wrapper " <> system <> ": " <> T.pack path <> " does not exist")
            else do
              perms <- getPermissions path
              if executable perms
                then pure path
                else failWith ("--exec-wrapper " <> system <> ": " <> T.pack path <> " is not executable")

-- | The scope a command opens the caches its runs ask in: one cell, made
-- as the command begins and filled by the first run to ask each cache.
-- A command makes many runs where it substitutes one input after another
-- ('Main.localFixedOutputs'), and a cache that cannot be reached must cost
-- its attempts, and a warning, once.  'Main.runCommand' makes one for the
-- command it dispatches and passes it to each place that builds a
-- configuration.
commandOpenings :: IO OpeningScope
commandOpenings = OpeningsShared <$> newCacheOpenings

-- ---------------------------------------------------------------------------
-- A command's store and settings
-- ---------------------------------------------------------------------------

-- | The store a command uses, and where its files are.  A store opened
-- directly is a directory.  A store reached through a daemon is the
-- daemon's, its files read from the platform store, the directory every
-- store path is computed under, with what the sources of settings set,
-- which the daemon is told ('clientSettings'), and the @store@ setting's
-- override it is told besides ('storeOverride'), none when the setting
-- was not set.  Each directory is under the canonical spelling
-- 'Nix.Store.openStore' keys a store by, so what evaluation and every command
-- print is the spelling the database holds.
data CommandStore
  = LocalCommandStore !StoreDir
  | DaemonCommandStore !DaemonAddress !StoreDir !Config.AssignedSettings !(Map.Map BS.ByteString BS.ByteString)

-- | Where the store's files are.
commandStoreDir :: CommandStore -> StoreDir
commandStoreDir = \case
  LocalCommandStore dir -> dir
  DaemonCommandStore _ dir _ _ -> dir

-- | The environment variable naming the store a command uses, the
-- default of nix.conf's @store@ setting.
nixRemoteVar :: BS.ByteString
nixRemoteVar = "NIX_REMOTE"

-- | A command's store with more settings that were set, which a daemon is
-- told as well.
alsoAssigned :: Config.AssignedSettings -> CommandStore -> CommandStore
alsoAssigned added = \case
  LocalCommandStore dir -> LocalCommandStore dir
  DaemonCommandStore address dir assigned storeSetting -> DaemonCommandStore address dir (assigned <> added) storeSetting

-- | The store a command uses ('storeReference', 'chooseStore'): what
-- @--store@ names, else nix.conf's @store@, else @NIX_REMOTE@, else
-- @auto@, the daemon's default address being where this machine's daemon
-- listens ('daemonSocketPath').
resolveCommandStore :: NixConfig -> Config.AssignedSettings -> CliOpts -> IO CommandStore
resolveCommandStore config assigned opts = do
  flag <- traverse (commandLineBytes "--store") (optStore opts)
  environment <- configVariable nixRemoteVar
  let setting = ncStore config
  target <- either (failWith . ("error: " <>)) pure (parseStoreTarget (storeReference flag setting environment))
  platform <- canonicalStoreDir platformStoreDir
  socket <- daemonSocketPath >>= either (failWith . ("error: " <>)) pure
  let probe = StoreProbe (probeStoreWriting (unStoreDir platform </> metaDirName)) addressPresence
  choice <- chooseStore probe socket target
  case choice of
    DirectStore Nothing -> pure (LocalCommandStore platform)
    DirectStore (Just directory) -> LocalCommandStore <$> directoryStore directory
    ThroughDaemon address -> DaemonCommandStore address platform assigned <$> either (failWith . ("error: " <>)) pure (storeOverride hostPathRules (storeFlagOf (optCommand opts)) flag setting environment)

-- | The store directory a spelling names, under its canonical spelling.
directoryStore :: BS.ByteString -> IO StoreDir
directoryStore spelling = do
  path <- bytesHostPath spelling >>= OP.decodeFS
  canonicalStoreDir (StoreDir path)

-- | Run an action over a command's store, with the build configuration
-- the command's settings give for the store's directory.  A store opened
-- directly is opened when the action first asks for it ('withLocalStore').
-- A store reached through a daemon connects then, and builds where the
-- daemon does, so a launcher the command names, which only a build here
-- can run, is refused before anything is built.
withCommandStore :: CommandStore -> NixConfig -> CliOpts -> (StoreDir -> IO BuildConfig) -> (StoreOps IO -> IO a) -> IO a
withCommandStore store config opts buildConfigAt action = case store of
  LocalCommandStore dir -> do
    buildConfig <- buildConfigAt dir
    logger <- cliLogger
    withLocalStore logger buildConfig action
  DaemonCommandStore address dir assigned storeSetting -> do
    unless (null (optExecWrappers opts)) (failWith "error: --exec-wrapper needs a store nova-nix builds in itself; give --store local, or a store directory")
    logger <- cliLogger
    withDaemonStore (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) action

-- | How a command's session with a daemon is set up: where the daemon is
-- and the store's files are, and the settings the daemon is told, which
-- are the command's ('clientSettings') with the @store@ setting's override
-- over what the settings give.
daemonStoreConfig :: DaemonAddress -> StoreDir -> Config.AssignedSettings -> Map.Map BS.ByteString BS.ByteString -> NixConfig -> Logger -> DaemonStoreConfig
daemonStoreConfig address dir assigned storeSetting config =
  DaemonStoreConfig address dir settings {csOverrides = storeSetting <> csOverrides settings}
  where
    settings = clientSettings assigned config

-- | Refuse, as a command that would write the store does, a store
-- directory upstream Nix's database also manages ('upstreamManagedRefusal').
-- A store reached through a daemon is the daemon's to protect.
refuseUpstreamManaged :: T.Text -> CommandStore -> IO ()
refuseUpstreamManaged commandName = \case
  LocalCommandStore dir -> upstreamManagedRefusal ReplacesUpstreamPaths dir >>= mapM_ (failWith . ((commandName <> ": ") <>))
  DaemonCommandStore {} -> pure ()

-- | A configuration with the flags that set a setting of the store or of a
-- build applied over it, as upstream's flags set settings.
-- @--substituter@ and @--trusted-key@ append to theirs, so a flag adds to
-- the configured set rather than being overridden by it; @--fallback@ and
-- @--keep-failed@ only turn theirs on; @--substitute@ and
-- @--no-substitute@ set @substitute@ either way, as
-- @--accept-flake-config@ and @--no-accept-flake-config@ set theirs, and the
-- flags of a flake's lock file theirs ('withLockSettings'); a sandbox flag
-- replaces @sandbox@; and @--timeout@ and @--max-silent-time@
-- replace theirs.  What the evaluator's flags say is read beside the
-- configuration ('evalPolicyFor', 'lookupPathSources').
cliSettings :: CliOpts -> NixConfig -> NixConfig
cliSettings opts config =
  (withLockSettings (optLockFlags opts) config)
    { ncSubstituters = ncSubstituters config ++ maybe [] (\url -> [T.pack url]) (optSubstituter opts),
      ncTrustedPublicKeys = ncTrustedPublicKeys config ++ maybe [] (\key -> [T.pack key]) (optTrustedKey opts),
      ncFallback = optFallback opts || ncFallback config,
      ncKeepFailed = optKeepFailed opts || ncKeepFailed config,
      ncSubstitute = fromMaybe (ncSubstitute config) (optSubstitute opts),
      ncSandbox = optSandbox opts <|> ncSandbox config,
      ncBuildTimeout = fromMaybe (ncBuildTimeout config) (optTimeout opts),
      ncMaxSilentTime = fromMaybe (ncMaxSilentTime config) (optMaxSilentTime opts),
      ncAcceptFlakeConfig = fromMaybe (ncAcceptFlakeConfig config) (optAcceptFlakeConfig opts)
    }

-- | The assignments the flags that set a setting stand for, named as
-- nix.conf names them, so that 'Config.assignedSettings' records which
-- settings a flag set as it records which a file did: the flags that
-- append stand for @extra-@ assignments, and a sandbox flag for a plain
-- one, and only the setting each names is recorded, as @--timeout@'s is.
-- This mirrors 'cliSettings', which applies the same flags to the
-- configuration, and is what tells a daemon which settings the command
-- line set.  @--fallback@, @--keep-failed@, the substitute flags and
-- @--max-silent-time@ are sent as the options they are, and @--store@ is
-- not recorded here: the @store@ setting is sent by 'storeOverride', which
-- knows how the command's flag sets it.
cliAssignments :: CliOpts -> [Config.ConfigAssignment]
cliAssignments opts =
  [Config.ConfigAssignment extraSubstitutersSetting (spelled url) | Just url <- [optSubstituter opts]]
    ++ [Config.ConfigAssignment extraTrustedKeysSetting (spelled key) | Just key <- [optTrustedKey opts]]
    ++ [Config.ConfigAssignment sandboxSetting (renderSandboxMode mode) | Just mode <- [optSandbox opts]]
    ++ [Config.ConfigAssignment timeoutSetting (BC.pack (show seconds)) | Just seconds <- [optTimeout opts]]
  where
    spelled = TE.encodeUtf8 . T.pack

-- | The names nix.conf gives the settings a flag sets.
extraSubstitutersSetting, extraTrustedKeysSetting, sandboxSetting, timeoutSetting :: BS.ByteString
extraSubstitutersSetting = "extra-substituters"
extraTrustedKeysSetting = "extra-trusted-public-keys"
sandboxSetting = "sandbox"
timeoutSetting = "timeout"

-- ---------------------------------------------------------------------------
-- Variables, paths and arguments
-- ---------------------------------------------------------------------------

-- | A variable the CLI reads, as its bytes, the way upstream's
-- @getEnv@ reads it.  A Windows value holding an unpaired UTF-16
-- surrogate has no bytes nova-nix can carry, so it is refused, as
-- @NIX_PATH@ holding one is.
configVariable :: BS.ByteString -> IO (Maybe BS.ByteString)
configVariable name = do
  found <- lookupEnvBytes name
  case found of
    EnvUnset -> pure Nothing
    EnvValue value -> pure (Just value)
    EnvUnpairedSurrogate ->
      failWith ("error: " <> TE.decodeLatin1 name <> " holds an unpaired UTF-16 surrogate, which has no UTF-8 form")

-- | A variable naming a directory or a list of them, as a host path.
configVariablePath :: BS.ByteString -> IO (Maybe OsPath)
configVariablePath name = configVariable name >>= traverse (variableHostPath name)

-- | A variable's bytes as a host path.  Every value 'configVariable'
-- answers has one, since a Windows value arrives as UTF-8, so the
-- refusal is for completeness.
variableHostPath :: BS.ByteString -> BS.ByteString -> IO OsPath
variableHostPath name value =
  maybe (failWith ("error: " <> TE.decodeLatin1 name <> " is not valid UTF-8, so it names no Windows path")) pure (hostPathFromBytes value)

-- | The directory holding the system nix.conf, in place of
-- 'platformSystemConfDir'.
nixConfDirVar :: BS.ByteString
nixConfDirVar = "NIX_CONF_DIR"

-- | The user config files, first strongest, in place of the XDG cascade.
nixUserConfFilesVar :: BS.ByteString
nixUserConfFilesVar = "NIX_USER_CONF_FILES"

-- | The directory holding the user's own @nix.conf@, in place of @nix@
-- under the XDG config home.
nixConfigHomeVar :: BS.ByteString
nixConfigHomeVar = "NIX_CONFIG_HOME"

-- | The XDG config dirs, searched for @nix\/nix.conf@ after the config home.
xdgConfigDirsVar :: BS.ByteString
xdgConfigDirsVar = "XDG_CONFIG_DIRS"

-- | The XDG base directory spec's default for @XDG_CONFIG_DIRS@, the
-- literal upstream's @getConfigDirs@ falls back to.
posixXdgConfigDirs :: [FilePath]
posixXdgConfigDirs = ["/etc/xdg"]

-- | Where the config files are on this machine.  @NIX_CONF_DIR@ and
-- @XDG_CONFIG_DIRS@ are honoured on every platform; the defaults behind
-- them are the platform's.  Upstream compiles @\/etc\/nix@ in as the
-- system directory and falls back to @\/etc\/xdg@ for the dirs on every
-- platform, Windows included, where neither names anything (a path with
-- no drive resolves against the current drive).  The Windows analogues
-- are chosen here the way the user file's was (@%APPDATA%@ for the XDG
-- config home, the @directory@ package's own mapping): the system file is
-- @%ProgramData%\\nix\\nix.conf@, the all-users application data directory
-- being where Windows keeps machine-wide application configuration (it is
-- also where @directory@ maps the system-wide XDG dirs), named by the
-- known folder Windows reports ('platformSystemConfDir'), moved by
-- @NIX_CONF_DIR@ where that is set, and there is no system file when the
-- folder cannot be found and @NIX_CONF_DIR@ is not set; the dirs default to
-- none, because the one Windows directory that answers to them is already the
-- system file, and a file read twice applies its @extra-@ settings twice.
-- The config home is 'configHomeFolder', which takes @XDG_CONFIG_HOME@ only
-- when it is absolute; the dirs list is filtered the same way, since
-- 'splitSearchPath' turns an empty POSIX entry into @.@, where upstream's
-- tokenizer drops it, and the XDG spec says a relative entry is ignored.
-- @NIX_CONFIG_HOME@, which takes the config home's place, is carried as its
-- bytes.
configLocations :: IO Config.ConfigLocations
configLocations = platformSystemConfDir >>= configLocationsFor

-- | The locations where the platform's machine-wide config directory is
-- the answer given, which is why it cannot be found where it cannot.
configLocationsFor :: Either T.Text OsPath -> IO Config.ConfigLocations
configLocationsFor platformFolder = do
  confDir <- configVariable nixConfDirVar
  userFiles <- configVariable nixUserConfFilesVar
  nixConfigHome <- configVariable nixConfigHomeVar
  home <- configHomeFolder
  configDirs <- configVariablePath xdgConfigDirsVar
  defaultConfigDirs <- traverse OP.encodeFS platformConfigDirs
  pure
    Config.ConfigLocations
      { Config.clConfDir = confDir,
        Config.clSystemConfDir = either (const Nothing) Just platformFolder,
        Config.clUserConfFiles = userFiles,
        Config.clNixConfigHome = nixConfigHome,
        Config.clConfigHome = home,
        Config.clConfigDirs = maybe defaultConfigDirs (filter OP.isAbsolute . OP.splitSearchPath) configDirs
      }

-- | The machine-wide config directory the system file is read from unless
-- @NIX_CONF_DIR@ moves it: upstream's @sysconfdir\/nix@ on Unix;
-- @nix@ in the machine's ProgramData folder on Windows, which is where
-- Windows says it is ('denyDirectory'), not where the process's own
-- @ProgramData@ variable says, so that variable does not move what the
-- machine's settings are read from.  Every Windows process asks Windows, the
-- service and the install among them; @NIX_CONF_DIR@ still moves the file a
-- process reads, and the service checks the file it names.  Why the folder
-- cannot be found, where it cannot.
platformSystemConfDir :: IO (Either T.Text OsPath)
platformSystemConfDir = case systemConfDirSource currentHost of
  FixedConfDir dir -> Right . (OP.</> Config.nixConfDirName) <$> OP.encodeFS dir
  ProgramDataConfDir ->
    try (denyDirectory ProgramData >>= OP.encodeFS) >>= \case
      Right programData -> pure (Right (programData OP.</> Config.nixConfDirName))
      Left failure -> pure (Left ("the machine's ProgramData folder cannot be found: " <> ioFailureMessage failure))

-- | What @XDG_CONFIG_DIRS@ names when it is unset: the spec's default on
-- Unix, nothing on Windows (see 'configLocations').
platformConfigDirs :: [FilePath]
platformConfigDirs = case currentHost of
  WindowsHost -> []
  PosixHost -> posixXdgConfigDirs

-- | The host path a path's bytes name ('hostPathFromBytes').
bytesHostPath :: BS.ByteString -> IO OsPath
bytesHostPath path = maybe (failWith ("error: '" <> TE.decodeUtf8Lenient path <> "' is not valid UTF-8, so it names no Windows path")) pure (hostPathFromBytes path)

-- | Where the link to the default profile is, as nix.conf's
-- @use-xdg-base-directories@ says.
profileLinkPlace :: NixConfig -> ProfileLinkPlace
profileLinkPlace config
  | ncUseXdgBaseDirectories config = StateProfileLink
  | otherwise = HomeProfileLink

-- | The bytes of a command-line argument ('argumentBytes'), the command
-- failing for a Windows argument with no UTF-8 form.
commandLineBytes :: T.Text -> String -> IO BS.ByteString
commandLineBytes what arg = argumentBytes arg >>= maybe (failWith (unspellableArgument what)) pure

-- | The refusal of a Windows argument with no UTF-8 form, which names what
-- holds it.
unspellableArgument :: T.Text -> T.Text
unspellableArgument what = "error: " <> what <> " holds an unpaired UTF-16 surrogate, which has no UTF-8 form"

-- | A command-line argument's text, refused when it is not UTF-8.
argumentText :: T.Text -> String -> IO T.Text
argumentText what arg = commandLineBytes what arg >>= either (const (failError (what <> " is not valid UTF-8"))) pure . TE.decodeUtf8'

-- ---------------------------------------------------------------------------
-- Printing and failing
-- ---------------------------------------------------------------------------

-- | Run a write to stdout, dropping what is left of it once stdout's
-- reader has gone ('readerGone'), as a write through upstream's
-- @std::cout@ is dropped: upstream's main thread blocks SIGPIPE
-- (@unix::startSignalHandlerThread@ in libutil\/unix\/signals.cc), so the
-- write fails with EPIPE, which only sets the stream's error state, and the
-- command goes on to its own exit status (@processExpr@ in
-- nix-instantiate.cc).  A command that writes as it works, as @store delete@
-- does, still does all of its work.  GHC's flush of stdout at exit meets the
-- same failure when the write left bytes in the buffer, and passes it to the
-- finalizer exception handler; this program sets none, and the default
-- ignores it (@flushStdHandles@ in ghc-internal at 9.14.2).
toStdout :: IO () -> IO ()
toStdout = handleJust readerGone pure

-- | A write to stdout that failed because no process holds the read end
-- of the pipe it writes to: EPIPE on stdout, the one failure GHC's own
-- top-level handler also ends quietly.  GHC on Windows reports a write to
-- a pipe being closed as EPIPE too (@blockingWriteRawBufferPtr@ in
-- ghc-internal at 9.14.2).
readerGone :: IOException -> Maybe ()
readerGone failure
  | fmap Errno (ioe_errno failure) == Just ePIPE && ioe_handle failure == Just stdout = Just ()
  | otherwise = Nothing

-- | The logger the library reports to: each message and each line a
-- builder writes on stderr, a builder's line filtered for what stderr is
-- ('escapeFilterFor').
cliLogger :: IO Logger
cliLogger = (`handleLogger` stderr) <$> escapeFilterFor stderr

-- | The user's home, found when something first asks for it and once in a
-- run, as upstream finds it, since finding it can warn.  Making the kept
-- answer's 'MVar' is the only effect of the 'unsafePerformIO', and does not
-- depend on when it runs, and @NOINLINE@ keeps GHC from making it more than
-- once.
userHome :: IO (Either T.Text OsPath)
userHome = unsafePerformIO (readOnce (cliLogger >>= readHome))
{-# NOINLINE userHome #-}

-- | Write bytes to stdout as they are, flushed here, so a reader that went
-- away ends the command quietly ('toStdout') rather than at exit.
printBytes :: BS.ByteString -> IO ()
printBytes bytes = toStdout (BS.hPut stdout bytes >> hFlush stdout)

-- | Write what a writer made to stdout as it is, with no encoding or
-- newline translation.
printWritten :: BS.ByteString -> IO ()
printWritten bytes = toStdout $ do
  hSetBinaryMode stdout True
  BS.hPut stdout bytes

-- | Whether a line printed on stdout keeps the escapes that style it.
data Styling = Styled | Plain

-- | Whether this run's stdout takes the escapes that style a line, as
-- upstream decides for its stdout, by the rule its logger decides by for
-- stderr ('escapeFilterFor'): never while @NO_COLOR@ or @NOCOLOR@ is set,
-- always while @CLICOLOR_FORCE@ or @FORCE_COLOR@ is, and otherwise when
-- stdout is a terminal and @TERM@ is set to something other than @dumb@.
stdoutStyling :: IO Styling
stdoutStyling = styling <$> escapeFilterFor stdout
  where
    styling KeepColour = Styled
    styling DropEscapes = Plain

-- | An escape as a styled line holds it: itself when stdout takes them,
-- and nothing otherwise, where upstream writes the line with every escape
-- taken out.
style :: Styling -> T.Text -> T.Text
style styling escape = case styling of
  Styled -> escape
  Plain -> T.empty

-- | Print JSON as upstream's @printJSON@ prints it
-- (common-args.cc, from 2.34.9): indented or on one line as the layout says,
-- by default indented when stdout is a terminal, and followed by a newline,
-- as @writeToStdout@ ends what it writes.
printJson :: JsonLayout -> Json -> IO ()
printJson layout json = do
  indented <- case layout of
    IndentedOnTerminal -> hIsTerminalDevice stdout
    Indented -> pure True
    Compact -> pure False
  toStdout (BS.putStr (if indented then renderIndentedJson json else renderJson json <> "\n"))

-- | Fail with an error as upstream prints one: @error: @ and the message,
-- its later lines indented under the first.
failError :: T.Text -> IO a
failError = failWith . renderEvalFailure . untracedFailure

-- | Print an error to stderr and exit with status 1.
failWith :: T.Text -> IO a
failWith = failWithStatus ordinaryFailureStatus

-- | Print an error to stderr and exit with a status.
failWithStatus :: Int -> T.Text -> IO a
failWithStatus status = failWithBytes status . TE.encodeUtf8

-- | 'failWithStatus' for a message that is bytes, as a report of a build is
-- that holds lines a builder wrote.
failWithBytes :: Int -> BS.ByteString -> IO a
failWithBytes status msg = do
  printError msg
  exitWithStatus status

-- | Print an error's text on a line of its own to standard error, as
-- upstream's logger prints a message: filtered for what standard error is
-- ('filterLogLine'), since the text may hold lines a builder wrote, which
-- can hold escape sequences.
printError :: BS.ByteString -> IO ()
printError text = do
  escapes <- escapeFilterFor stderr
  BS.hPut stderr (filterLogLine escapes text <> "\n")

-- | Exit with the status a failure reports ('statusExitCode').
exitWithStatus :: Int -> IO a
exitWithStatus = exitWith . statusExitCode

-- | Fail on source that does not parse or bind.  An unbound variable is an
-- evaluation error upstream, raised before evaluation starts, and reads as
-- one here.
failSource :: SourceError -> IO a
failSource = failError . renderSourceError
