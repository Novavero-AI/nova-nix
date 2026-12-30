{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | nova-nix CLI entry point: parse the argument vector, dispatch one
-- command, map its outcome to an exit code.
--
-- The commands and flags are documented in "Nix.Cli.Reference" and
-- parsed by "Nix.Cli.Args", both in the package's @cli@ library, where
-- the test suite reaches them; @--help@ and the usage-error path print the
-- reference's 'helpLines'.
module Main (main) where

import Command.Flake (flakeCommand)
import Command.Registries (registryAccess, withFlagEntries)
import Command.Session
  ( BuildCommandStop (..),
    CommandStore (..),
    Styling,
    addMade,
    argumentText,
    buildConfigFor,
    bytesHostPath,
    cliAssignments,
    cliLogger,
    cliSettings,
    commandLineBytes,
    commandOpenings,
    commandStoreDir,
    configLocations,
    configLocationsFor,
    configVariable,
    daemonStoreConfig,
    directoryStore,
    evalOrExit,
    exitWithStatus,
    failError,
    failWith,
    failWithBytes,
    failWithStatus,
    nixConfDirVar,
    platformSystemConfDir,
    printBytes,
    printError,
    printJson,
    printWritten,
    profileLinkPlace,
    readKernelFile,
    refuseUpstreamManaged,
    reportStop,
    resolveCommandStore,
    sessionObjects,
    stdoutStyling,
    style,
    toStdout,
    unspellableArgument,
    userHome,
    variableHostPath,
    withCliSession,
    withCommandStore,
    withReadOnlySession,
    withReadWriteSession,
    withSource,
  )
import Command.Target
  ( Buildable (..),
    DeriverUse (..),
    FlakeOutput (..),
    HeldDerivation (..),
    Origin (..),
    ReadTarget (..),
    SourceTarget (..),
    StoredTarget (..),
    attributeAt,
    derivationOfPath,
    evalBuildable,
    evalTargetDerivations,
    evalTargetInstallable,
    installableDrvPaths,
    installedBuilds,
    installedOrigin,
    installedTargets,
    namedOutputPath,
    readTarget,
    settleTarget,
    singleDerivation,
    storePathLedTo,
    storedTargetNamed,
    targetDirectory,
    targetDrvPaths,
    targetName,
    targetPath,
    withFlakeOutput,
  )
import Control.Applicative ((<|>))
import Control.Concurrent (forkIOWithUnmask, killThread, myThreadId)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception
  ( AsyncException (UserInterrupt),
    SomeException,
    bracket,
    catch,
    displayException,
    finally,
    handle,
    handleJust,
    mask,
    onException,
    throwIO,
    try,
  )
import Control.Monad (filterM, foldM_, forM_, join, mfilter, unless, void, when, (>=>))
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit)
import Data.Either (fromRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int32)
import Data.List (find, intercalate, mapAccumL, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Void (Void, absurd)
import Data.Word (Word32, Word64)
import Database.SQLite.Simple (SQLError)
import GHC.IO.Exception (IOException (..))
import GHC.Profiling (requestHeapCensus)
import Nix.Builder
  ( BuildConfig (..),
    BuildResult (..),
    BuildStop (..),
    BuilderSpawn (..),
    buildWithDeps,
    defaultBuildConfig,
    execWrapperFor,
    stopContext,
    stopReported,
    substituteFromCaches,
  )
import Nix.Builder.BuildUser (buildUsersRefusal, disableServicePrivileges, fixedOutputUsers, heldPrivileges)
import Nix.Builder.Buildenv (Activity (..))
import Nix.Builder.Devices (DeviceFailure (..), DevicesRun (..), devicesServiceName, exitText, grantDevices, runDevicesService)
import Nix.Builder.Protection (adoptPersonality, hostPersonalityFor)
import Nix.Builder.Sandbox.Spawn (filePathBytes)
import Nix.Builder.Settings
  ( configToCaches,
    machineDefaults,
    settingsAutoOptimise,
    settingsBuildUsers,
    settingsFallback,
    settingsSubstitutes,
    settingsTransferPolicy,
  )
import Nix.Bundle (bundleOutput, defaultFolder, freeFolder)
import Nix.Cli.Args
  ( CliOpts (..),
    Command (..),
    DevEnvFormat (..),
    DevelopArgs (..),
    InitArgs (..),
    JsonLayout,
    ListFormat (..),
    OutLink,
    OutputKind (..),
    PcCommand (..),
    ProfileSelection (..),
    PurityFlag (..),
    PushArgs (..),
    RemoveMatcher (..),
    RemoveSelection (..),
    ShownDerivations (..),
    Source (..),
    StoreAddArgs (..),
    StoreGcMode (..),
    TrustFormat (..),
    ValueOutput (..),
    commandQuestion,
    numberedLink,
    outLinkFor,
    outputSelector,
    parseArgs,
  )
import Nix.Cli.Console (StartingConsole, withStartingCodePage, withUtf8Console)
import Nix.Cli.Daemon.Command (Output (..), posixInstall, posixUninstall, windowsOnly)
import Nix.Cli.Exchange
  ( Install (..),
    Wanted (..),
    describeUpgrade,
    everyUserFolder,
    goingBack,
    installState,
    installsItself,
    mayUpgrade,
    nothingToDo,
    oneUserFolder,
    posixInstallName,
    runToEnd,
    runningInstall,
    selfInstallArguments,
    stateWarnings,
    unlinkedFolder,
    unpackedIn,
    upgradable,
    upgradeByInstall,
    wantedRelease,
  )
import Nix.Cli.Missing (missingLines)
import Nix.Cli.Reference (helpLines)
import Nix.Cli.Registry (registryCommand)
import Nix.Cli.Release
  ( archiveFor,
    bundledDataSubdir,
    dataDirMarker,
    findRelease,
    newestRelease,
    parseRelease,
    releaseName,
    saysRelease,
  )
import Nix.Cli.Self.Elevate (Again (..), askForRights, consoleNow, relayWithRights, rightsFor)
import Nix.Cli.Self.Install (installOn, rootInstallOn, storePartOn)
import qualified Nix.Cli.Self.Install as Install
import Nix.Cli.Self.Plan (Audience (..), Confirmation (..), DaemonPart (..), EncryptAsked (..), Escalation (..), Input (..), Prepared (..), Scope (..), SelfPlan (..), StoreFate, agreed, carryOnText, givenBackText, noRightsText, questionPrompt, stoppedWith, storePartFailed, waitsForEnter, windowsAsksText)
import Nix.Cli.Self.Run (Course (..), Elevation (..), Ended (..), Machine (..), Rights (..), courseOf, elevate, holdUnchanged, runSteps)
import Nix.Cli.Self.Uninstall (handedToRoot, removingCopy, rootPartOn, selfDeleteFinish, uninstallOn)
import Nix.Cli.Self.Windows.Plan (otherAccountText)
import Nix.Config (NixConfig (..))
import qualified Nix.Config as Config
import Nix.Daemon.BuildAccounts
  ( AccountPool (OrdinaryPool),
    ConfigPlaces (..),
    Described (..),
    PoolSizes (..),
    Slot (..),
    parseSlotCount,
    passwordFilePath,
    poolName,
    slotName,
    symbolicLinkGap,
  )
import Nix.Daemon.ClientStore
  ( Collector (..),
    dialDaemon,
    withDaemonCollector,
    withDaemonFixedOutputs,
    withDaemonPushSource,
  )
import Nix.Daemon.Connection (ServerConfig (..))
import Nix.Daemon.Listen
  ( DaemonOptions (..),
    ListenFailure (..),
    TrustOverride,
    authSettingsFor,
    closeListener,
    daemonSocketPath,
    openListener,
    serveListener,
  )
import Nix.Daemon.LocalStore (newServedStore, serveLocal)
import Nix.Daemon.Ops (builderAccountFor, serviceBuilderAccount)
import Nix.Daemon.Protocol
  ( ContentAddressMethod (..),
    GCResult (..),
    Verbosity (..),
    Version (..),
    featureRealisationWithPath,
    latestVersionNumber,
  )
import Nix.Daemon.Service
  ( ServiceFailure (..),
    ServiceHost (..),
    hostLogger,
    reportRunning,
    serviceName,
    withServiceHost,
  )
import Nix.Daemon.ServiceInstall
  ( Installation (..),
    Registration (..),
    Removal (..),
    carryOutInstall,
    carryOutUninstall,
    describeInstall,
    describeUninstall,
    installSpellingRefusal,
    planInstall,
    planUninstall,
    serviceAccount,
    serviceEnvironmentVariable,
  )
import Nix.Daemon.StoreChoice (StoreTarget (..), parseStoreTarget, storeReference)
import Nix.DependencyGraph (DepNode (..), buildDepGraphFrom)
import Nix.Derivation
  ( Derivation (..),
    DerivationOutput (..),
    DrvFile,
    drvFileATerm,
    drvFileDerivation,
    drvFilePath,
    toATerm,
  )
import Nix.Derivation.Json (derivationsJson)
import Nix.Develop.Capture
  ( CaptureFailure,
    OutputObject (..),
    captureDerivation,
    captureFailureMessage,
    environmentOutput,
    getEnvScriptName,
    getEnvScriptPath,
    noEnvironmentMessage,
  )
import Nix.Develop.Environment
  ( BuildEnvironment,
    EnvironmentScript (..),
    Prompt (..),
    ScriptDirectories (..),
    ScriptFile (..),
    Shell (..),
    buildEnvironmentJson,
    environmentScript,
    environmentSystem,
    parseBuildEnvironment,
    renderRcfile,
  )
import Nix.Develop.Shell
  ( DevelopHost (..),
    EnvironmentChanges (..),
    developHost,
    nameMatchingFor,
    rcfileRemovalFor,
    shellArguments,
    shellEnvironment,
    shellModeFor,
    shellProgramFor,
  )
import Nix.Environment (argumentBytes, useUtf8Names)
import Nix.ErrorText (errorPrefix, errorReport, ioFailureMessage, reportUnder)
import Nix.Eval
  ( AttrSet,
    Env,
    MonadEval (..),
    NixValue (..),
    XmlOutput (..),
    attrSetLookup,
    closureDerivations,
    coerceToStorePath,
    compileSource,
    deepForce,
    derivationAt,
    derivationRead,
    evalBytecode,
    evalParsed,
    force,
    inputModuloHashes,
    readThunkValue,
    resultAsJson,
    resultAsString,
    resultAsXml,
  )
import Nix.Eval.AutoCall (autoCallFunction)
import Nix.Eval.CRegion (Regions (..), regionFigures, renderRegionFigures)
import Nix.Eval.CStats (CRoot (..), countSites, renderCensus, takeCensus, valueRoots)
import Nix.Eval.CallDepth (maxCallDepthExceeded)
import Nix.Eval.IO
  ( EvalFailure (..),
    EvalIO,
    EvalState (..),
    SessionStore (..),
    evalBaseEnv,
    failureRaised,
    renderEvalFailure,
    runEvalIOTraced,
  )
import Nix.Eval.Print (ForcedCells (..), Forcing (..), printAmbiguous, printForced)
import Nix.ExperimentalFeature (addFeatures, featureSetWarnings, parseFeatures)
import Nix.Fetch.Download (DownloadSource (RemoteUrl), downloadBytes)
import Nix.FileLimit (raiseFileLimit)
import Nix.Flake.Attribute (Wanted (..))
import Nix.Hash (FileIngestionMethod, parseHashAlgo)
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (hostPathFromBytes, hostPathText)
import Nix.Init (InitOptions (..), initProject, initialisedLines, novaPkgs, setCommit)
import Nix.Init.Recipe (definition)
import Nix.Key
  ( generateSecretKey,
    keyRefusalMessage,
    parseSecretKey,
    renderPublicKey,
    renderSecretKey,
    signingKeys,
  )
import Nix.Logger
  ( Level (..),
    Logger,
    ansiBold,
    ansiGreen,
    ansiNormal,
    ansiRed,
    escapeFilterFor,
    filterLogLine,
    indentedUnder,
    logMessage,
    logTextAt,
    logWarning,
  )
import Nix.Parser (ParsedSource)
import Nix.Pc (giveBack, planFromJson, rollBack, showGenerations, switchTo)
import Nix.Pc.Packages (storeSupply)
import Nix.Pc.Run (Purpose (..))
import Nix.Pc.User (userPlanFile, withUserSession)
import Nix.Profile.Generation
  ( Change (..),
    Changes (..),
    DatedGeneration (..),
    Generation (..),
    GenerationNumber (..),
    ProfileFailure (..),
    RollbackTarget (..),
    WipeScope (..),
    absolutePath,
    checkProfileStore,
    currentEpochSeconds,
    cutoffBefore,
    findGenerations,
    generationDate,
    parseOlderThan,
    readGenerationNumber,
    readManifest,
    readProfileEnvironment,
    resolveDefaultProfile,
    switchGeneration,
    updateProfile,
    wipeHistory,
  )
import Nix.Profile.Manifest
  ( Conflict (..),
    ConflictSide (..),
    Element (..),
    FlakeSource (..),
    Manifest (..),
    Matcher (..),
    Selection (..),
    Selector (..),
    addElement,
    addedElementName,
    changeLine,
    defaultPriority,
    elementIdentifier,
    emptyManifest,
    flakeAttribute,
    holdsAlready,
    manifestChanges,
    manifestErrorText,
    manifestJson,
    regexMatcher,
    selectElements,
  )
import Nix.Profile.Tree (buildEnvFailureText)
import Nix.Push
  ( PushCompression (..),
    PushConfig (..),
    PushSummary (..),
    defaultPartSize,
    isDerivationPath,
    loadKeyFile,
    outputPathsOnly,
    parsePushCompression,
    pushPaths,
    storePathBasename,
  )
import Nix.Push.Directory (DirectoryPush (..), PushTarget (..), pushTarget, pushToDirectory)
import Nix.Push.Source (PushSource (..), localPushSource)
import Nix.Realise (BuildMode (..), MissingPaths (..), ordinaryFailureStatus)
import Nix.Refusal (refusalText)
import Nix.Signals (interruptOnTermination)
import Nix.Store
  ( DeadPath (deadPath),
    GcRoot (..),
    LeaseLost,
    Store (..),
    UpstreamHazard (..),
    argumentRefusal,
    canonicalStoreDir,
    closeStore,
    collectGarbage,
    deleteStorePaths,
    findGarbage,
    findRoots,
    freedSummaryLine,
    gcSummaryLine,
    isValid,
    openDaemonStore,
    openStore,
    resolveDeleteTarget,
    storeEntryNameText,
    upstreamManagedRefusal,
    useStoreFileMask,
    wouldDeleteLine,
  )
import Nix.Store.Access (CheckedFor (..), ConfigFileRead (..), ConfigPlace (..), checkServiceBinary, configFileName, readConfigFileChecked, rootListingGap, sameDirectory, sidText, storeRootListing)
import Nix.Store.CaseSensitive (processCaseHack)
import Nix.Store.Import (SourceAdd, SourceMethod (..), SourceRead (..), readSourceAdd, sourceAddPath)
import Nix.Store.Ops (StoreOps (..), StoreQueries (..))
import Nix.Store.Optimise (optimiseStore)
import Nix.Store.Path
  ( StoreDir (..),
    StorePath (spName),
    badStorePathText,
    defaultStoreDir,
    parseStorePath,
    parseStorePathBaseName,
    platformStoreDir,
    storePathToFilePath,
    storePathToText,
  )
import Nix.Store.Refusal (StoreRefusal (..), refusalReport)
import Nix.Store.Tree (emptyLeftover, removeTemporary)
import Nix.Substituter (OpeningScope)
import Nix.Trust (fixedOutputInputs, renderTrustReport, trustReport, trustReportJson)
import Nix.Trust.Fetch (FixedOutputStore (..), fetchAndScan)
import Nix.Trust.Scan (scanFetched)
import qualified NovaCache.NAR as NAR
import Paths_nova_nix (getDataDir, version)
import System.Directory
  ( doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    getFileSize,
    getHomeDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
  )
import qualified System.Directory.OsPath as OsDir
import System.Environment (getArgs, getExecutablePath, lookupEnv, withArgs)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import qualified System.File.OsPath as OsFile
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO
  ( BufferMode (..),
    hFlush,
    hIsTerminalDevice,
    hPutStrLn,
    hSetBinaryMode,
    hSetBuffering,
    hSetEncoding,
    isEOF,
    stderr,
    stdin,
    stdout,
    utf8,
  )
import System.IO.Error (isDoesNotExistError)
import qualified System.Info
import System.Mem (performMajorGC)
import System.OsPath (OsPath)
import qualified System.OsPath as OP
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Where the data is
-- ---------------------------------------------------------------------------

-- | Upstream C++ Nix's name for this directory, so an operator who knows
-- one knows the other.
nixDataDirVar :: String
nixDataDirVar = "NIX_DATA_DIR"

-- | Locate the bundled @\<nix/*\>@ expressions.
--
-- Cabal bakes an absolute @datadir@ into the binary at configure time.  That
-- is right for a @cabal install@ on this machine and wrong for every copied
-- or downloaded one, because the path names the machine that did the build:
-- a released binary would resolve @\<nix/fetchurl.nix\>@ to a directory that
-- does not exist on the host running it.
--
-- @NIX_DATA_DIR@ wins when set and not empty, since an operator setting
-- upstream's own variable means it.  Otherwise a release layout (@bin/@ beside
-- @share/@) answers from the executable's own location, which needs no
-- configuration at all.  The Cabal path remains the fallback, so a local
-- install is unaffected.
resolveDataDir :: IO FilePath
resolveDataDir = do
  fromEnv <- lookupEnv nixDataDirVar
  case fromEnv of
    Just dir | not (null dir) -> pure dir
    _ -> do
      exeDir <- takeDirectory <$> getExecutablePath
      let bundled = takeDirectory exeDir </> bundledDataSubdir
      bundledUsable <- doesFileExist (bundled </> dataDirMarker)
      if bundledUsable then pure bundled else getDataDir

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

-- | Run the command line.  The command the service @nova-nix-devices@ runs,
-- @daemon grant-devices@, is run before anything else is: it reads no
-- configuration, no file and no registry value, and of the environment only
-- @GHCRTS@, which the Haskell runtime reads for every command, and the
-- console, the signal handlers and the file mask are no part of it, since
-- the service runs as SYSTEM and gives the devices access to what runs as a
-- build.  The command line is read by 'parseArgs' alone, which reads
-- nothing.  Any other command runs as 'runCommand' says.
main :: IO ()
main = do
  -- Before the arguments are read, which are names too.
  useUtf8Names
  args <- getArgs
  case selfDeleteFinish args of
    -- The copy that deletes an uninstalled program reads nothing and sets
    -- nothing up.
    Just finish -> finish >>= exitWith
    Nothing -> case relayWithRights args of
      -- The process that brings a run with administrator rights to the window
      -- that asked for them reads and sets up nothing either.
      Just relay -> relay >>= exitWith
      Nothing -> case parseArgs args of
        Right opts | CmdDaemonGrantDevices <- optCommand opts -> grantDevicesCommand
        _ -> runCommand

-- | Run every command but the one 'main' runs first.
runCommand :: IO ()
runCommand = withUtf8Console $ \console -> do
  useStoreFileMask
  raiseFileLimit
  interruptOnTermination
  hSetBuffering stdout LineBuffering
  -- UTF-8 on both output handles regardless of the console code page:
  -- locale encodings THROW on any character they cannot represent, so a
  -- store path or message containing one would otherwise abort the whole
  -- invocation mid-print on legacy Windows consoles, and a Windows console
  -- shows UTF-8 while 'withUtf8Console' runs.  An eval result does not
  -- pass through this: 'printResult' writes it as bytes.
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- Counting by site begins before anything is allocated, so the census
  -- 'writeCensus' takes covers every environment and attribute set.
  wantsCensus <- isJust <$> censusTarget
  when wantsCensus countSites
  args <- getArgs
  dataDir <- resolveDataDir
  parsed <- either (failWith . T.pack) pure (parseArgs args)
  (configured, assignedBySources) <- commandSettings parsed
  featured <- withCommandLineFeatures parsed configured
  openings <- commandOpenings
  let config = cliSettings parsed featured
      assigned = assignedBySources <> Config.assignedSettings (cliAssignments parsed)
      chosenStore = resolveCommandStore config assigned parsed
  -- SIGINT reaches the main thread as UserInterrupt, as SIGTERM and SIGHUP
  -- do on POSIX ('interruptOnTermination'), which uncaught ends
  -- the process by the signal with nothing said, and an I/O failure no
  -- command handles, a walk of a tree on disk that failed to read an
  -- entry, or a failure of the store's database, reaches GHC's default
  -- handler, which prints an "Uncaught exception" report with a backtrace.
  -- Upstream logs each as one error line and exits 1, an interrupt like any
  -- other failure.
  let window = maybe id keptOpen (commandQuestion (optCommand parsed))
      reporting :: IO a -> IO a
      reporting = handleJust userInterrupt (const reportInterrupt) . handle reportIOFailure . handle reportWalkFailure . handle reportDatabaseFailure
  opts <- reporting (withFlagEntries config chosenStore openings dataDir parsed)
  window . reporting $ case optCommand opts of
    CmdEval target ->
      readTarget config opts WantedPackage target >>= \given -> case optOutput opts of
        OutputAterm -> chosenStore >>= \store -> evalAterm config opts store openings dataDir given
        OutputValue valueOutput -> chosenStore >>= \store -> evalCommand config opts valueOutput store openings dataDir given
    CmdInstantiate target addRoot -> readTarget config opts WantedPackage target >>= \given -> chosenStore >>= \store -> instantiateCommand config opts store openings dataDir given addRoot
    CmdBuild target outLink changes -> readTarget config opts WantedPackage target >>= \given -> chosenStore >>= \store -> buildCommand config opts store openings dataDir given outLink changes
    CmdBundle target folder -> readTarget config opts WantedPackage target >>= \given -> bundleCommand config opts chosenStore openings dataDir given folder
    CmdDevelop target developArgs -> readTarget config opts WantedShell target >>= \given -> chosenStore >>= \store -> developCommand console config opts store openings dataDir given developArgs
    CmdPrintDevEnv target format layout -> readTarget config opts WantedShell target >>= \given -> chosenStore >>= \store -> printDevEnvCommand config opts store openings dataDir given format layout
    CmdTrust target format layout -> readTarget config opts WantedPackage target >>= \given -> chosenStore >>= \store -> trustCommand config opts store openings dataDir given format layout
    CmdDerivationShow target shown layout -> readTarget config opts WantedPackage target >>= \given -> chosenStore >>= \store -> derivationShowCommand config opts store openings dataDir given shown layout
    CmdFlake asked -> flakeCommand config opts assigned chosenStore openings dataDir asked
    CmdPush pushArgs -> chosenStore >>= \store -> pushCommand config store pushArgs
    CmdStoreAdd (Left refusal) -> failError (refusalText (ncExperimentalFeatures config) refusal)
    CmdStoreAdd (Right addArgs) -> chosenStore >>= \store -> storeAddCommand config opts store addArgs
    CmdStoreAddFixed ingestion algo paths -> chosenStore >>= \store -> storeAddFixedCommand config opts store ingestion algo paths
    CmdStoreDelete paths -> chosenStore >>= \store -> storeDeleteCommand config store paths
    CmdStoreGc mode -> chosenStore >>= \store -> storeGcCommand config store mode
    CmdStoreOptimise -> chosenStore >>= storeOptimiseCommand config
    CmdProfileAdd target selection priority -> readTarget config opts WantedPackage target >>= \given -> chosenStore >>= \store -> profileAddCommand config opts store openings dataDir given selection priority
    CmdProfileRemove selection removals -> chosenStore >>= \store -> profileRemoveCommand config opts store selection removals
    CmdProfileList selection format -> chosenStore >>= \store -> profileListCommand config (commandStoreDir store) selection format
    CmdProfileHistory selection -> chosenStore >>= \store -> profileHistoryCommand config (commandStoreDir store) selection
    CmdProfileRollback selection to changes -> chosenStore >>= \store -> profileRollbackCommand config opts store selection to changes
    CmdProfileWipeHistory selection olderThan changes -> chosenStore >>= \store -> profileWipeHistoryCommand config opts store selection olderThan changes
    CmdRegistry asked -> registryAccess opts config chosenStore openings dataDir >>= (`registryCommand` asked) >>= either failError pure
    CmdKeyGenerateSecret keyName -> keyGenerateSecretCommand keyName
    CmdKeyConvertSecretToPublic -> keyConvertSecretToPublicCommand
    -- The daemon serves what is configured: of its own command line it takes
    -- the experimental features, beside --store, and none of the settings
    -- that other flags stand for.
    CmdDaemon trust socketPath -> daemonCommand featured opts trust socketPath
    CmdDaemonInstall accounts fixedOutput owner changes -> daemonInstallCommand accounts fixedOutput owner changes opts
    CmdDaemonUninstall owner changes -> daemonUninstallCommand owner changes opts
    CmdDaemonGrantDevices -> grantDevicesCommand
    CmdInit initArgs -> initCommand config opts chosenStore openings dataDir initArgs
    CmdPc asked -> pcCommand config opts chosenStore openings dataDir asked
    CmdSelfUpgrade named changes -> selfUpgradeCommand config named changes
    CmdSelfUninstall audience fate confirmation changes -> removingCopy (selfUninstallCommand audience fate confirmation changes)
    CmdSelfInstall scope asked confirmation changes -> selfInstallCommand scope asked confirmation changes
    CmdSelfStorePart part owner confirmation changes -> rootPartCommand (storePartOn part owner) confirmation changes
    CmdSelfDaemonPart (UninstallDaemon fate) owner confirmation changes -> removingCopy (rootPartCommand (rootPartOn fate owner) confirmation changes)
    CmdSelfDaemonPart (InstallDaemon asked) owner confirmation changes -> rootPartCommand (rootInstallOn asked version daemonBuildUsersGroup owner) confirmation changes
    CmdUsage -> mapM_ (TIO.hPutStrLn stderr) helpLines >> exitFailure
    CmdHelp -> toStdout (mapM_ TIO.putStrLn helpLines)
    CmdVersion -> toStdout (putStrLn versionLine)

-- | The settings of the configuration files a command runs under.  The
-- setup of nova-nix's store and the removal of nova-nix read none, so that a
-- nix.conf that does not parse does not stand in their way.
commandSettings :: CliOpts -> IO (NixConfig, Config.AssignedSettings)
commandSettings opts = case optCommand opts of
  CmdSelfInstall {} -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  CmdSelfStorePart {} -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  CmdSelfDaemonPart {} -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  CmdSelfUninstall {} -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  CmdDaemonInstall {} | isJust posixInstall -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  CmdDaemonUninstall {} | isJust posixUninstall -> pure (Config.defaultNixConfig, Config.assignedSettings [])
  _ -> loadNixConfig (configReadFor opts) >>= either (configStop opts) pure

-- | 'UserInterrupt' alone: every other asynchronous exception keeps
-- propagating.
userInterrupt :: AsyncException -> Maybe ()
userInterrupt UserInterrupt = Just ()
userInterrupt _ = Nothing

reportInterrupt :: IO a
reportInterrupt = do
  hPutStrLn stderr "error: interrupted by the user"
  exitWith (ExitFailure 1)

-- | An I/O failure no command handled, reported as upstream reports an
-- error: @error: @ and the message, then exit status 1.
reportIOFailure :: IOException -> IO a
reportIOFailure failure = do
  hPutStrLn stderr ("error: " <> T.unpack (ioFailureMessage failure))
  exitWith (ExitFailure 1)

-- | A walk of a tree on disk that no command handled, reported as
-- 'reportIOFailure' reports an I/O failure: the entry, the access that
-- failed on it, and the 'IOException' it raised.
reportWalkFailure :: NAR.NarWalkError -> IO a
reportWalkFailure failure = do
  hPutStrLn stderr ("error: " <> displayException failure)
  exitWith (ExitFailure 1)

-- | A failure of the store's database that no command handled, such as that
-- of a file that is damaged, reported as 'reportIOFailure' reports an I/O
-- failure: SQLite's result code, the statement and its message.
reportDatabaseFailure :: SQLError -> IO a
reportDatabaseFailure failure = do
  hPutStrLn stderr ("error: the store's database: " <> displayException failure)
  exitWith (ExitFailure 1)

-- | Write a project's @default.nix@ ('initProject'), and say what was found,
-- what was written and what comes next, filtered as an error is, since a note
-- quotes the project's files.  The store is chosen, and opened, only for a
-- project that the package set is asked about.
initCommand :: NixConfig -> CliOpts -> IO CommandStore -> OpeningScope -> FilePath -> InitArgs -> IO ()
initCommand config opts chosenStore openings dataDir initArgs = do
  options <- either (failWith . ("error: " <>)) pure $ do
    commit <- traverse (setCommit . T.pack) (iaSetCommit initArgs)
    InitOptions (iaOverwrite initArgs) commit <$> traverse (definition . T.pack) (iaDefinitions initArgs)
  logger <- cliLogger
  escapes <- escapeFilterFor stdout
  initProject evaluate currentHost logger (settingsTransferPolicy config) novaPkgs options folder >>= \case
    Left refusal -> failWith ("error: " <> refusal)
    Right done -> toStdout (mapM_ (\line -> BS.putStr (filterLogLine escapes (TE.encodeUtf8 line) <> "\n")) (initialisedLines currentHost folder done))
  where
    evaluate source =
      (chosenStore >>= \store -> evalToJson config impure store openings dataDir (TargetExpr (T.unpack source)))
        `onException` printError "no default.nix was written"
    folder = fromMaybe "." (iaFolder initArgs)
    -- The expression names the project by its path, which a pure evaluation
    -- does not read, whatever the configuration says of the user's own.
    impure = opts {optPurity = FlaggedImpure}

-- | Run a command on the signed-in user's own settings.
pcCommand :: NixConfig -> CliOpts -> IO CommandStore -> OpeningScope -> FilePath -> PcCommand -> IO ()
pcCommand config opts chosenStore openings dataDir asked =
  withUserSession purpose (toStdout . mapM_ TIO.putStrLn) run >>= orStop
  where
    purpose = case asked of
      PcSwitch _ _ changes -> purposeOf changes ToChange
      PcRollback _ _ changes -> purposeOf changes ToGoBack
      PcHistory -> ToLook
      PcRemove _ changes -> purposeOf changes ToGoBack
    -- A dry run only looks at the PC.
    purposeOf changes purposeToChange = case changes of
      MakeChanges -> purposeToChange
      DryRun -> ToLook
    orStop :: Either T.Text a -> IO a
    orStop = either (failWith . ("error: " <>)) pure
    run session = case asked of
      PcSwitch hand file changes -> onSettings file (\supply plan -> switchTo session supply hand plan changes)
      PcRollback hand to changes -> do
        number <- orStop (traverse readGenerationNumber to)
        store <- chosenStore
        let withSession = case changes of
              MakeChanges -> withReadWriteSession
              DryRun -> withReadOnlySession
        withSession config opts store openings (\stored -> rollBack session (supplyOf store stored) hand number changes)
      PcHistory -> showGenerations session
      PcRemove hand changes -> giveBack session hand changes
    -- The packages are had in the session that evaluated the file, since a
    -- build reads the derivations it made.  A dry run evaluates the file in the
    -- same kind of session, since a read-only one refuses to read a path that
    -- the evaluation makes.
    onSettings named use = do
      file <- maybe ownFile pure named
      store <- chosenStore
      withReadWriteSession config opts store openings $ \stored -> do
        json <- withSource config opts (commandStoreDir store) stored dataDir RegionsCollect (TargetFile file) $ \st autoArgs parsed ->
          evalOrExit st (evalParsed (pure (evalBaseEnv st)) parsed >>= autoCallFunction autoArgs >>= resultAsJson ForceValues)
            <* addMade stored st
        plan <- planFromJson (commandStoreDir store) json >>= orStop . first ((T.pack file <> ": ") <>)
        use (supplyOf store stored) plan
    supplyOf store stored = case stored of
      ReadOnlySession queries ops -> storeSupply (commandStoreDir store) queries ops
      ReadWriteSession ops -> storeSupply (commandStoreDir store) (soQueries ops) ops
    ownFile = do
      file <- userPlanFile
      there <- doesFileExist file
      if there
        then pure file
        else orStop (Left ("there is no file of settings at " <> T.pack file <> "; write one there, or name another after the command"))

-- | Put another release in the place of the install this nova-nix runs from
-- ("Nix.Cli.Exchange"): the one that is named, or the newest.  The release
-- installs itself, and the command exits as that does.
selfUpgradeCommand :: NixConfig -> Maybe String -> Changes -> IO ()
selfUpgradeCommand config named changes = do
  install <- runningInstall
  root <- orStop (upgradable install)
  -- An install for every user of a Windows machine is looked at without
  -- rights, which Windows is asked for once there is something to do.
  rights <- case install of
    SharedInstall _ | currentHost == WindowsHost -> rightsFor EveryUser
    _ -> pure RightsHeld
  when (rights == RightsHeld) (mayUpgrade install root >>= orStop)
  home <- getHomeDirectory
  standard <- case (currentHost, install) of
    (WindowsHost, SharedInstall _) -> Just <$> (everyUserFolder >>= orStop)
    (WindowsHost, _) -> Just <$> (oneUserFolder >>= orStop)
    (PosixHost, SharedInstall _) -> pure Nothing
    (PosixHost, _) -> pure (Just (home </> posixInstallName))
  for_ standard (unlinkedFolder >=> orStop)
  archive <- orStop (maybe (Left "there is no release for this system") Right (archiveFor System.Info.os System.Info.arch))
  logger <- cliLogger
  let policy = settingsTransferPolicy config
      download url = downloadBytes logger policy url (RemoteUrl url)
  wanted <- case T.pack <$> named of
    Nothing -> do
      say ["Looking for the newest release."]
      NewestRelease <$> (newestRelease logger policy >>= orStop)
    Just given -> NamedRelease <$> orStop (maybe (Left ("'" <> given <> "' is no version, such as 0.22.0.0")) Right (parseRelease given))
  state <- installState root
  let release = wantedRelease wanted
      audience = case install of
        SharedInstall _ -> EveryUser
        _ -> OneUser
  case nothingToDo state version wanted of
    Just reason -> do
      say [reason]
      -- The release that runs finishes its own install, whose part that takes
      -- root is started with the arguments of this process.
      let flag = case changes of
            DryRun -> "--dry-run"
            MakeChanges -> "--yes"
      when (release == version) . withArgs (selfInstallArguments install <> [flag]) $
        selfInstallCommand (WholeInstall audience) WhereFileVault AssumeYes changes
    Nothing -> do
      orStop (installsItself currentHost install release)
      offer <- findRelease download archive release >>= orStop
      case changes of
        DryRun -> dryRunReport "upgrade" (describeUpgrade currentHost install root version offer) (stateWarnings state)
        MakeChanges | rights /= RightsHeld -> do
          say ["This puts " <> releaseName release <> " in the place of " <> releaseName version <> ".", windowsAsksText]
          withRights (const "") (const (pure (Right ()))) [] (UpgradeEveryUser release)
        MakeChanges -> do
          reportWarnings (stateWarnings state)
          say ["Downloading " <> releaseName release <> "."]
          upgradeByInstall sayLine install root (unpackedIn currentHost install root home) offer download (saysRelease release) runToEnd >>= orStop >>= \case
            ExitSuccess -> say (goingBack version release)
            failure -> exitWith failure
  where
    orStop :: Either T.Text a -> IO a
    orStop = either (failWith . ("error: " <>)) pure
    say = toStdout . mapM_ TIO.putStrLn
    sayLine = say . (: [])

-- | @self install@: install the release that this program is part of, or with
-- @--store-only@ set up the store alone ("Nix.Cli.Self.Install").
selfInstallCommand :: Scope -> EncryptAsked -> Confirmation -> Changes -> IO ()
selfInstallCommand scope asked confirmation changes =
  Install.handedToRoot scope say >>= \case
    Just done -> either (failWith . ("error: " <>)) pure done
    Nothing -> installOn scope asked version say reportWarnings daemonBuildUsersGroup >>= preparedCommand confirmation changes
  where
    say = toStdout . TIO.putStrLn

-- | A part of a @self@ command that is done as root, which a run of the
-- user's starts.  It ends with a status of its own where it was not done.
rootPartCommand :: ((T.Text -> IO ()) -> IO (Either T.Text (Prepared Again))) -> Confirmation -> Changes -> IO ()
rootPartCommand prepare confirmation changes =
  (prepare (toStdout . TIO.putStrLn) >>= preparedCommand confirmation changes)
    `catch` \case
      ExitSuccess -> exitSuccess
      ExitFailure _ -> exitWith (ExitFailure storePartFailed)

-- | @self uninstall@: remove an install, the one for one user or for every
-- user ("Nix.Cli.Self.Uninstall").
selfUninstallCommand :: Audience -> StoreFate -> Confirmation -> Changes -> IO ()
selfUninstallCommand audience fate confirmation changes =
  handedToRoot audience fate changes say >>= \case
    Just done -> either (failWith . ("error: " <>)) pure done
    Nothing -> uninstallOn audience fate say >>= preparedCommand confirmation changes
  where
    say = toStdout . TIO.putStrLn

-- | Carry out what was prepared, or say why nothing was.
preparedCommand :: Confirmation -> Changes -> Either T.Text (Prepared Again) -> IO ()
preparedCommand confirmation changes = \case
  Left why -> failWith ("error: " <> why)
  Right (Prepared machine asked planned) -> selfCommand confirmation changes machine asked planned

-- | Look, plan, ask, and then carry the plan out: held and looked at again
-- where this process has the rights for it, and by another run that has them
-- where it has not.  It is given what is asked, and the plan of what is found
-- or the words of its refusal.
selfCommand :: (Eq step) => Confirmation -> Changes -> Machine asked found step -> asked -> (found -> Either T.Text (SelfPlan step Again)) -> IO ()
selfCommand confirmation changes machine asked planned = do
  -- Read before an uninstall renames the program.
  program <- getExecutablePath
  found <- machineLook machine asked
  wording <- either (failWith . ("error: " <>)) pure (planned found)
  let steps = selfSteps wording
      name = "nova-nix self " <> selfVerb wording
      step one = say [selfDescribe wording one <> "."] >> machinePerform machine one
      agreement asks = case confirmation of
        AskFirst -> ask name wording asks
        AssumeYes -> say asks
  case courseOf changes (maybe RightsHeld escalationRights (selfEscalation wording)) steps of
    NothingToDo -> say (selfNothing wording) >> selfAfter wording
    SayOnly -> do
      let lined one = selfDescribe wording one : map ("  " <>) (selfChanges wording one)
      dryRunReport (selfVerb wording) (concatMap lined steps) []
      say (selfNotes wording)
    -- Only a command with a prompt takes this course.
    DoElevated -> for_ (selfEscalation wording) $ \escalation -> do
      agreement [windowsAsksText]
      withRights (selfDescribe wording) step (filter (escalationOwn escalation) steps) (escalationAgain escalation)
    DoHere -> do
      agreement []
      let -- Said while the program is where this run read it.
          again = (\there -> [carryOnText | there]) <$> doesFileExist program
          interrupted = again >>= mapM_ (TIO.hPutStrLn stderr)
          held = holdUnchanged machine asked (fmap selfSteps . planned) steps >>= either (failWith . ("error: " <>)) pure
      ended <- (held >> (runSteps step steps `onException` interrupted)) `finally` machineLetGo machine
      case ended of
        Finished -> say (selfFinished wording) >> selfAfter wording
        Stopped {} -> do
          carried <- again
          failWith ("error: " <> T.intercalate "\n" (stoppedWith (selfDescribe wording) ended <> carried))
  where
    ask name wording asks = do
      terminal <- hIsTerminalDevice stdin
      unless terminal . failWith $
        "error: " <> name <> " asks before it changes anything, and there is no terminal to ask in; give --yes to go on without being asked, or --dry-run to see what it would do"
      say (selfQuestion wording <> asks)
      TIO.putStr (questionPrompt (selfConsent wording))
      hFlush stdout
      -- An input that ends is no answer, which Enter is not.
      ended <- isEOF
      consented <- if ended then pure False else agreed (selfConsent wording) <$> TIO.getLine
      unless consented (failWith "nothing was changed")
    say = toStdout . mapM_ TIO.putStrLn

-- | Do the user's own steps, have Windows give the rights that the rest
-- takes to another run of the command, and exit as that run does.
withRights :: (step -> T.Text) -> (step -> IO (Either T.Text ())) -> [step] -> Again -> IO ()
withRights describe perform own again =
  elevate perform own (askForRights again) >>= \case
    WithRights done status -> do
      for_ (givenBackText done status) (TIO.hPutStrLn stderr)
      unless (status == ExitSuccess) (exitWith status)
    Unfinished ended -> failWith ("error: " <> T.intercalate "\n" (stoppedWith describe ended))
    NoRights done why -> failWith (noRightsText done why)
    OtherAccount done -> failWith ("error: " <> otherAccountText done)

-- | Run a command and, where it fails and its window would close with it,
-- wait for Enter first ('waitsForEnter').
keptOpen :: Confirmation -> IO a -> IO a
keptOpen confirmation command =
  command `catch` \status -> do
    when (status /= ExitSuccess) $ do
      terminal <- hIsTerminalDevice stdin
      console <- consoleNow
      when (waitsForEnter confirmation (if terminal then TerminalInput else OtherInput) console) $ do
        TIO.hPutStr stderr "Press Enter to close this window."
        hFlush stderr
        ended <- isEOF
        unless ended (void TIO.getLine)
    throwIO status

-- | What @--version@ reports.  Cabal's version, which is the one the publish
-- workflow's tag guard checks a tag against, so a downloaded binary names
-- exactly the release it came from and a bug report can say which build.
versionLine :: String
versionLine = T.unpack (releaseName version)

-- | Evaluate a target and print its value: a source's as
-- @nix-instantiate --eval@ prints one, and an output of a flake as
-- @nix eval@ does ('flakeValueOutput').  A function is called first when an
-- argument is given, as @nix-instantiate --eval@ calls it only then.  A
-- source's session is read-only, as @nix-instantiate --eval@'s is
-- ('withReadOnlySession'), unless @--read-write-mode@ asks for a read-write
-- one, as it asks @nix-instantiate@'s, and a flake's is read-write, as
-- @nix eval@'s is: then what evaluation made is added
-- to the store before a context's realisation that needs it and once
-- evaluation succeeds, where upstream adds each object as it makes it.  An
-- evaluation that made nothing adds nothing, so it asks nothing of a store
-- upstream Nix manages.
evalCommand :: NixConfig -> CliOpts -> ValueOutput -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> IO ()
evalCommand configured opts valueOutput chosen openings dataDir given = do
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  regions <- regionsWanted
  case target of
    ReadSource source -> withEvalSessionStore config opts store openings $ \session -> withSource config opts (commandStoreDir store) session dataDir regions (stSource source) $ \st autoArgs parsed -> do
      let call
            | Map.null autoArgs = pure
            | otherwise = autoCallFunction autoArgs
      evalOrExit st (evalRooted opts valueOutput (evalBaseEnv st) (attributeAt source autoArgs >=> call) parsed) >>= written session st
    ReadFlake flake -> withReadWriteSession config opts store openings $ \session -> withFlakeOutput config opts (commandStoreDir store) session dataDir regions flake $ \st output -> do
      result <- evalOrExit st (force (foValue output))
      printed <- evalOrExit st (flakeValueOutput opts valueOutput result)
      written session st (evalBaseEnv st, result, printed)
  where
    written session st (env, result, output) = do
      let finished write = addMade session st >> write >> writeCensus env result >> writeRegionCensus
      case output of
        PrintedValue val -> finished (printResult val)
        WrittenBytes bytes -> finished (printWritten bytes)
        -- An evaluation that failed adds nothing to the store, as any other.
        StoppedBytes bytes raise -> printWritten bytes >> evalOrExit st raise >>= absurd

-- | The JSON of a source's value, every part of it evaluated, in a session
-- that builds what the evaluation imports and adds what it makes to the store.
evalToJson :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> Source -> IO BS.ByteString
evalToJson config opts store openings dataDir source =
  withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> withSource config opts (commandStoreDir store) (ReadWriteSession ops) dataDir RegionsCollect source $ \st _ parsed ->
    evalOrExit st (compileSource parsed >>= evalBytecode (evalBaseEnv st) >>= resultAsJson ForceValues)
      <* (sessionObjects st >>= soAddEvalObjects ops >>= either (failWith . refusalReport) pure)

-- | The store an @eval@ session realises contexts against: read-only by
-- default ('withReadOnlySession'), and under @--read-write-mode@ the
-- store a build uses, under the build's configuration, so the cache,
-- key, fallback and launcher flags reach what it builds.
withEvalSessionStore :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> (SessionStore -> IO a) -> IO a
withEvalSessionStore config opts store openings action
  | optReadWriteMode opts = withReadWriteSession config opts store openings action
  | otherwise = withReadOnlySession config opts store openings action

-- | Evaluate the source in the root environment, pass the value through
-- @call@, and give the result, with that environment, which
-- 'writeCensus' counts as held, and what the output flags make of it
-- ('evalOutput').
evalRooted :: CliOpts -> ValueOutput -> Env -> (NixValue -> EvalIO NixValue) -> ParsedSource -> EvalIO (Env, NixValue, EvalOutput)
evalRooted opts valueOutput env call parsed = do
  code <- compileSource parsed
  result <- evalBytecode env code >>= call
  output <- evalOutput opts valueOutput result
  pure (env, result, output)

-- | The variable naming the file 'writeCensus' writes.
censusVar :: BS.ByteString
censusVar = "NOVA_NIX_C_STATS"

-- | The file 'censusVar' names, when it names one: set and not empty.
censusTarget :: IO (Maybe BS.ByteString)
censusTarget = mfilter (not . BS.null) <$> configVariable censusVar

-- | With 'censusVar' set to a path, write a census of the C data layer
-- ("Nix.Eval.CStats") to it once an evaluation has succeeded.  Its roots
-- are what the process still holds once the evaluation has returned: the
-- result and the root environment, and every root the session registered
-- ("Nix.Eval.CRoots"), the import cache's values among them.  A census of GHC's heap
-- follows, which a run under a heap profile (@GHCRTS=-hT@) records as its
-- last sample: taken after the C census, so that no periodic sample falls
-- between it and the end however long the mark runs, in the major
-- collection that leaves nothing in GHC's heap the evaluation has dropped.
writeCensus :: Env -> NixValue -> IO ()
writeCensus env result = do
  target <- censusTarget
  case target of
    Nothing -> pure ()
    Just bytes -> do
      path <- variableHostPath censusVar bytes
      census <- takeCensus (RootRegistered : RootEnv env : valueRoots result)
      requestHeapCensus
      performMajorGC
      case census of
        Left failure -> failWith ("error: " <> T.pack (displayException failure))
        Right taken -> OsFile.writeFile' path (renderCensus taken)

-- | The variable naming the file 'writeRegionCensus' writes.
regionCensusVar :: BS.ByteString
regionCensusVar = "NOVA_NIX_REGION_STATS"

-- | The file 'regionCensusVar' names, when it names one: set and not
-- empty.
regionCensusTarget :: IO (Maybe BS.ByteString)
regionCensusTarget = mfilter (not . BS.null) <$> configVariable regionCensusVar

-- | What an evaluation runs regions for: a census of them when
-- 'regionCensusVar' names a file; nothing when 'censusVar' does, since the
-- census of the C data layer counts everything the evaluation allocated,
-- which the collector would have freed some of; and the collector
-- otherwise.
regionsWanted :: IO Regions
regionsWanted = wanted <$> regionCensusTarget <*> censusTarget
  where
    wanted (Just _) _ = RegionsCensus
    wanted Nothing (Just _) = RegionsOff
    wanted Nothing Nothing = RegionsCollect

-- | With 'regionCensusVar' set to a path, write what the session's census
-- of regions found ("Nix.Eval.CRegion") once an evaluation has
-- succeeded: for each force, what it allocated and what still reached it
-- as it returned, and what collectors freeing at those points would have
-- held.
writeRegionCensus :: IO ()
writeRegionCensus = do
  target <- regionCensusTarget
  case target of
    Nothing -> pure ()
    Just bytes -> do
      path <- variableHostPath regionCensusVar bytes
      figures <- regionFigures
      case figures of
        Left failure -> failWith ("error: " <> T.pack (displayException failure))
        Right found -> OsFile.writeFile' path (renderRegionFigures found)

-- | Evaluate a target to a derivation and print its ATerm (.drv
-- contents), for diffing nova-nix's serialization against upstream Nix.
-- A function is called first, whether or not an argument is given, as
-- @nix-instantiate@ calls one before it writes a derivation
-- (@getDerivations@ in get-drvs.cc).  The session is read-write, as plain
-- @nix-instantiate@'s is, which runs read-only only under @--eval@
-- (@main_nix_instantiate@ in nix-instantiate.cc): what an import from
-- derivation names is added and built.
evalAterm :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> IO ()
evalAterm configured opts chosen openings dataDir given = do
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> case target of
    ReadSource source -> withSource config opts (commandStoreDir store) (ReadWriteSession ops) dataDir RegionsCollect (stSource source) $ \st autoArgs parsed -> do
      val <- evalOrExit st $ do
        val <- evalParsed (pure (evalBaseEnv st)) parsed >>= attributeAt source autoArgs >>= autoCallFunction autoArgs
        val <$ forceDerivationAttrs val
      derivationPath val >>= printAterm st
    ReadFlake _ -> evalTargetDerivations config opts (commandStoreDir store) (ReadWriteSession ops) dataDir target $ \st held -> do
      paths <- evalOrExit st (traverse hdPath held)
      -- The flake's inputs that were fetched for it are found there next time.
      addMade (ReadWriteSession ops) st
      traverse_ (printAterm st) paths
  where
    -- BC.putStrLn bypasses the handle encoding, so the printed .drv
    -- diffs byte-exactly against upstream's.
    printAterm st drvSP = derivationAterm st drvSP >>= toStdout . BC.putStrLn

-- | Force the attributes 'derivationPath' goes on to read.  @derivation@
-- is a lazy wrapper, and 'readThunkValue' answers 'Nothing' for a thunk that
-- was never forced, so skipping this reports a real derivation as not one.
-- Forcing @drvPath@ is also what computes the derivation and records its
-- @.drv@ in the session closure ('recordedAterm').
forceDerivationAttrs :: (MonadEval m) => NixValue -> m ()
forceDerivationAttrs val = case val of
  VAttrs attrs ->
    mapM_
      (\k -> attrSetLookup k attrs >>= maybe (pure ()) (void . force))
      derivationAttrKeys
  _ -> pure ()

-- | What @eval --aterm@ forces of a derivation before it reads it: the
-- marker, the path whose ATerm it prints, and the output name.
derivationAttrKeys :: [T.Text]
derivationAttrKeys = ["type", "drvPath", "outputName"]

-- | Parse, evaluate, find the derivations the target holds, write each
-- one's @.drv@ to the store with the closure and the sources evaluation
-- recorded, and print the paths as @nix-instantiate@ does: a line for each
-- derivation found, in the order found, one found twice printed twice
-- ('getDerivations'), and after the path @!NAME@ for an output other than
-- @out@ ('outputSelector').  Given a root path, the derivation printed
-- first is linked from it and the later ones with @-2@, @-3@ and so on
-- after it ('numberedLink'), and the link's path is printed in place of the
-- @.drv@'s; without one nothing keeps the files from the garbage
-- collector, which the command says once, when it prints a line.  A
-- derivation that fails to evaluate, or a root the store refuses, stops the
-- command after the lines for the derivations before it, which are written
-- and rooted, as upstream's command has printed those by then.  A store
-- directory upstream Nix's database also manages is refused before
-- evaluation, which writes to the store, when the store is opened
-- directly.
instantiateCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> Maybe FilePath -> IO ()
instantiateCommand configured opts chosen openings dataDir given addRoot = do
  refuseUpstreamManaged "instantiate" chosen
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  -- One handle serves the evaluation, which adds and builds what an
  -- import from derivation names, and the roots after it.  A root is
  -- registered before the store closes, as a build's link is, and the lines
  -- print after it has closed, so a line prints only once its derivation is
  -- written and, given a root path, rooted.
  (printed, stop) <- withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    (found, evalStop, evalObjects) <-
      evalTargetDerivations config opts storeDir (ReadWriteSession ops) dataDir target $ \st held -> do
        (found, failure) <- evaluatedUntilFailure st held
        objects <- sessionObjects st
        pure (found, failure, objects)
    soAddEvalObjects ops evalObjects >>= \case
      Left refusal -> pure ([], Just (InstantiateRefused (refusalReport refusal)))
      Right _ -> do
        (printed, rootStop) <- rootedLines ops found
        -- A refused root comes before every derivation not yet rooted,
        -- the one that failed to evaluate among them.
        pure (printed, rootStop <|> (InstantiateFailed <$> evalStop))
  when (isNothing addRoot && not (null printed)) (cliLogger >>= (`logWarning` unrootedWarning))
  toStdout (traverse_ TIO.putStrLn printed)
  traverse_ reportInstantiateStop stop
  where
    storeDir = commandStoreDir chosen
    -- The line for each derivation in order, rooting it first when a root
    -- is given, up to the first root the store refuses.
    rootedLines ops = go [] . zip [0 ..]
      where
        go done [] = pure (reverse done, Nothing)
        go done ((earlier, (drvSP, outputName)) : rest) = case addRoot of
          Nothing -> go (lineFor (storePathToFilePath storeDir drvSP) outputName : done) rest
          Just root ->
            soAddOutLinkRoot ops (numberedLink root earlier) drvSP >>= \case
              Left refusal -> pure (reverse done, Just (InstantiateRefused ("instantiate: " <> refusal)))
              Right link -> go (lineFor link outputName : done) rest
    lineFor path outputName = T.pack path <> outputSelector outputName

-- | Each derivation and the output it stands for ('hdOutput'), in order, up
-- to the first that fails to evaluate, with that failure.
evaluatedUntilFailure :: EvalState -> [HeldDerivation] -> IO ([(StorePath, T.Text)], Maybe EvalFailure)
evaluatedUntilFailure st = go []
  where
    go done [] = pure (reverse done, Nothing)
    go done (held : rest) =
      runEvalIOTraced st (hdOutput held) >>= \case
        Left failure -> pure (reverse done, Just failure)
        Right found -> go (found : done) rest

-- | Why @instantiate@ stopped before printing a line for every derivation
-- it found.
data InstantiateStop
  = -- | A derivation failed to evaluate.
    InstantiateFailed !EvalFailure
  | -- | The store refused what evaluation made, or a root.
    InstantiateRefused !T.Text

-- | Report why @instantiate@ stopped, and exit: with the status of a build
-- the evaluation started and that failed, or 1.
reportInstantiateStop :: InstantiateStop -> IO a
reportInstantiateStop (InstantiateFailed failure) = failWithStatus (failureStatus failure) (renderEvalFailure failure)
reportInstantiateStop (InstantiateRefused message) = failWith message

-- | What @instantiate@ says, once, when it prints a path nothing roots.
unrootedWarning :: T.Text
unrootedWarning = "you did not specify '--add-root'; the result might be removed by the garbage collector"

-- | What this run does with the derivation it is asked for: with
-- @--check@ it checks it, as @nix-build --check@ selects upstream's
-- @bmCheck@.  Upstream has no setting for it, so the flag alone decides.
buildModeFor :: CliOpts -> BuildMode
buildModeFor opts
  | optCheck opts = BuildCheck
  | otherwise = BuildNormal

-- | Parse, evaluate, find the derivations the target holds, build the
-- output each stands for, and print the paths, as @nix-build@ does: one
-- derivation for a target that is one, and for a set or a list every
-- derivation in it ('getDerivations'), each linked from the out-link, the
-- later ones with @-2@, @-3@ and so on after it ('outLinkFor'), and each
-- printed as many times as it is found.  With @--dry-run@ the build stops
-- where it would start, and says what it would build and download
-- ('reportMissing'), with @--check@ too, as @nix-build@ does.  A store
-- directory upstream Nix's database also manages is refused before
-- evaluation, which can write to the store too ("Nix.Store.Upstream"),
-- when the store is opened directly.
buildCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> OutLink -> Changes -> IO ()
buildCommand configured opts chosen openings dataDir given outLink changes = do
  refuseUpstreamManaged "build" chosen
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  -- One handle serves the evaluation, which adds and builds what an
  -- import from derivation names, and the build after it, and opens with
  -- whichever first asks for the store.  The root is registered before
  -- the store closes: its lease is what keeps a concurrent collection
  -- from running between the build's end and the link's creation.  The
  -- path prints after the store has closed and the link exists, as
  -- nix-build prints it, so a failed link prints nothing a script would
  -- take for success.
  outcome <- withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    buildable <- evalBuildable config opts storeDir ops dataDir target
    let -- Each package with how many derivations were found before its
        -- own: a link is named for that number.
        positioned = derivationPositions fst (buildableOutputs buildable)
        outputPaths = buildablePaths buildable
        stored = maybeToList (buildableStored buildable)
        links =
          [(link, path) | ((earlier, (_, outputName)), path) <- zip positioned outputPaths, Just link <- [outLinkFor outLink earlier outputName]]
            ++ [(link, path) | path <- stored, Just link <- [outLinkFor outLink 0 "out"]]
        -- With --check each derivation is checked, in the order found, for
        -- the outputs its packages select, as nix-build asks a check of
        -- them alone.
        checks = Map.elems (Map.fromListWith (\(_, added) (drvSP, outputs) -> (drvSP, outputs <> added)) [(earlier, (drvSP, outputName :| [])) | (earlier, (drvSP, outputName)) <- positioned])
    runExceptT $ case changes of
      DryRun -> [] <$ reportMissing ops buildable
      MakeChanges -> do
        case buildModeFor opts of
          BuildNormal -> buildOutputs ops buildable
          BuildCheck -> do
            addObjectsOf ops buildable
            traverse_ (ExceptT . fmap (first BuildStopped) . uncurry (soCheck ops)) checks
        lift (requireValid storeDir ops (Set.fromList stored))
        traverse_ (\(link, path) -> ExceptT (first LinkRefused <$> soAddOutLinkRoot ops link path)) links
        pure (outputPaths ++ stored)
  case outcome of
    Left stop -> reportStop stop
    Right made -> toStdout (traverse_ (TIO.putStrLn . T.pack . storePathToFilePath storeDir) made)
  where
    storeDir = commandStoreDir chosen

-- | Build the output the target stands for, as 'buildCommand' does, make a
-- folder from it that runs on a PC without a store ("Nix.Bundle"), and print
-- the folder.
bundleCommand :: NixConfig -> CliOpts -> IO CommandStore -> OpeningScope -> FilePath -> ReadTarget -> Maybe FilePath -> IO ()
bundleCommand configured opts chosenStore openings dataDir given asked = do
  when (currentHost /= WindowsHost) $
    failWith "error: nova-nix bundle makes a folder of Windows programs, and works on Windows only"
  -- Refused here too, since the build before the folder can take long.
  freeFolder folder >>= orStop
  chosen <- chosenStore
  refuseUpstreamManaged "bundle" chosen
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  let storeDir = commandStoreDir store
  logger <- cliLogger
  notes <- withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    buildable <- evalBuildable config opts storeDir ops dataDir target
    output <- case Set.toList (Set.fromList (buildablePaths buildable ++ maybeToList (buildableStored buildable))) of
      [output] -> pure output
      outputs -> failWith ("error: a bundle is made from one package, and the target holds " <> T.pack (show (length outputs)))
    runExceptT (buildOutputs ops buildable) >>= either reportStop pure
    -- The files are copied before the store closes: its lease keeps a
    -- concurrent collection from the output.
    bundleOutput logger storeDir (soQueries ops) output folder >>= orStop
  traverse_ (logMessage logger . ("note: " <>)) notes
  toStdout (TIO.putStrLn (T.pack folder))
  where
    folder = fromMaybe defaultFolder asked
    orStop :: Either T.Text a -> IO a
    orStop = either (failWith . ("error: " <>)) pure

-- | Realise the outputs selected of each derivation, the only ones that
-- @nix-build@ realises.
buildOutputs :: StoreOps IO -> Buildable -> ExceptT BuildCommandStop IO ()
buildOutputs ops buildable = do
  addObjectsOf ops buildable
  unless (null (buildableOutputs buildable)) $
    ExceptT (first BuildStopped <$> soBuild ops (Map.toAscList (Map.fromListWith Set.union [(drvSP, Set.singleton outputName) | (drvSP, outputName) <- buildableOutputs buildable])))

-- | Say on stderr what a build would build and download, in the lines of
-- @nix-build --dry-run@ ('missingLines').  What the evaluation made is added
-- first, as a build adds it, since the store reads each derivation back.
-- Each output found is asked about on its own, as @nix-build@ asks, so one
-- a cache holds is listed as a download though another output of its
-- derivation has to be built.
reportMissing :: StoreOps IO -> Buildable -> ExceptT BuildCommandStop IO ()
reportMissing ops buildable = do
  addObjectsOf ops buildable
  missing <- ExceptT (first BuildStopped <$> soPlanMissing ops [(drvSP, Set.singleton outputName) | (drvSP, outputName) <- buildableOutputs buildable])
  references <- sequenceA (Map.fromSet (orStop . sqReferences (soQueries ops)) (mpBuild missing))
  report <- orStop (pure (missingLines references missing))
  logger <- lift cliLogger
  lift (traverse_ (logMessage logger) report)
  where
    orStop :: IO (Either T.Text a) -> ExceptT BuildCommandStop IO a
    orStop = ExceptT . fmap (first (BuildStopped . (`BuildStop` ordinaryFailureStatus)))

-- | Add what an evaluation made to the store.
--
-- Evaluation computes the paths of the sources it coerced and of the @.drv@
-- files it recorded, and writes trees such as @builtins.toFile@'s.  An import
-- from derivation adds all of it made by then, so a build adds the rest
-- first; the add passes over what is valid.  The whole recorded @.drv@
-- closure goes in, each root's own recipe among it, since the build reads
-- each one back.
addObjectsOf :: StoreOps IO -> Buildable -> ExceptT BuildCommandStop IO ()
addObjectsOf ops buildable = ExceptT (first AddRefused <$> soAddEvalObjects ops (buildableObjects buildable))

-- | Each element with how many distinct keys came before the first element
-- of its own key, the order a build numbers its links in.
derivationPositions :: (Ord k) => (a -> k) -> [a] -> [(Int, a)]
derivationPositions key = snd . mapAccumL number Map.empty
  where
    number seen element = case Map.lookup (key element) seen of
      Just earlier -> (seen, (earlier, element))
      Nothing -> let earlier = Map.size seen in (Map.insert (key element) earlier seen, (earlier, element))

-- | Evaluate the target, find the fixed-output derivations of its
-- derivation's closure, fetch each one nova-nix's builtins fetch alone,
-- substitute the others from the configured caches, scan the outputs the
-- store holds, and print what the closure relies on ("Nix.Trust"), as
-- lines or, with @--json@, as one JSON document.  The graph is read from
-- the recipes evaluation recorded, and from the store for a derivation
-- evaluation did not make ('derivationRead').  The evaluation is
-- read-only ('withReadOnlySession'), so it writes only what a fetcher
-- fetches and what a context's realisation builds, and otherwise only the
-- fetches and substitutions of fixed-output inputs write to the store: a
-- closure with no fixed-output input does not open it after evaluation.
-- A store directory upstream Nix's database
-- also manages is refused before those are made, as a build refuses one
-- ("Nix.Store.Upstream").  A store reached through a daemon has the
-- daemon fetch and substitute them, and the files of what it holds are
-- read from the store's directory ('withDaemonFixedOutputs').  A fetch
-- that fails stops the command with the status a build's failure exits
-- with ('reportStop'), and any other stop with 1.
trustCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> TrustFormat -> JsonLayout -> IO ()
trustCommand configured opts chosen openings dataDir given format layout = do
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  (drvSPs, graphed, drvClosure) <- withReadOnlySession config opts store openings $ \session -> evalTargetDerivations config opts (commandStoreDir store) session dataDir target $ \st held -> do
    drvSPs <- evalOrExit st (traverse hdPath held)
    graphed <- evalOrExit st (buildDepGraphFrom derivationRead drvSPs)
    (,,) drvSPs graphed <$> readIORef (esDrvClosure st)
  graph <- either (failWith . ("error: " <>)) pure graphed
  facts <- case fixedOutputInputs graph drvSPs of
    [] -> pure Map.empty
    inputs -> do
      refuseUpstreamManaged "trust" store
      logger <- cliLogger
      scanned <- case store of
        LocalCommandStore dir -> bracket (openStore logger dir) closeStore ((`fetchAndScan` inputs) . localFixedOutputs config openings)
        DaemonCommandStore address dir assigned storeSetting ->
          withDaemonFixedOutputs (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) (recordedAterm drvClosure) (`fetchAndScan` inputs)
      either failStopped pure scanned
  let report = trustReport facts graph drvSPs
  case format of
    TrustLines -> toStdout (mapM_ TIO.putStrLn (renderTrustReport report))
    TrustJson -> printJson layout (trustReportJson report)
  where
    -- A stop is worded after the command's name.  One that carries lines
    -- of context, as the refusal of a derivation a daemon's store checked
    -- does, is laid out under that name as upstream lays out an error
    -- with traces under the prefix of its level.
    failStopped stop = failWithBytes status $ case stopContext stop of
      [] -> "trust: " <> message
      context -> reportUnder "trust: " context message
      where
        (message, status) = stopReported stop

-- | Print a derivation as JSON, or with @--recursive@ every derivation in
-- its closure too, as upstream's @nix derivation show@ does
-- ("Nix.Derivation.Json").  The derivations are those the target
-- evaluates to, each once: every derivation in a set or a list
-- ('getDerivations'), the derivation an output a string names is of, and
-- for a path value or a string of a store path that is not a derivation's
-- the one that made it ('derivationOfPath').  A target that is a store
-- path is not evaluated: a derivation is read from the store once the
-- store says it is valid, and any other path stands for its deriver.
--
-- The session is read-write, as @build@'s is, since upstream's command
-- never sets @readOnlyMode@ (@CmdShowDerivation@ in derivation-show.cc,
-- an @InstallablesCommand@ that calls @toDerivations@): what an import
-- from derivation names is added and built, @builtins.storePath@ and
-- @builtins.appendContext@ make the path they name valid, and what
-- evaluation made, each derivation's @.drv@ with the derivations and
-- sources it refers to, is added to the store once evaluation succeeds,
-- where upstream writes each object as it makes it.  The add comes before
-- anything that can fail after evaluation, as upstream's writes do: the
-- lookup of a deriver for a store path the target names, the read of each
-- derivation and the JSON.  The document prints after the store has
-- closed.  A store directory upstream Nix's database also manages is
-- refused before a target is evaluated, when the store is opened
-- directly, as @build@ refuses it, since a session there writes each tree
-- evaluation makes into the store's directory as it makes it; a target
-- that is a store path is not evaluated, writes nothing and is read there
-- as anywhere.
derivationShowCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> ShownDerivations -> JsonLayout -> IO ()
derivationShowCommand configured opts chosen openings dataDir given shown layout = do
  let storeDir = commandStoreDir chosen
  named <- storedTargetNamed storeDir given
  case named of
    NotInStore -> refuseUpstreamManaged "derivation show" chosen
    StoredPath _ -> pure ()
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  derivations <- withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    let session = ReadWriteSession ops
        deriverUse = FindDeriver (sqValidDerivers (soQueries ops))
    case named of
      StoredPath path -> do
        drvSP <- derivationOfPath deriverUse (T.pack (storePathToFilePath storeDir path)) path
        cwd <- getCurrentDirectory
        withCliSession opts config storeDir session dataDir cwd RegionsCollect $ \st -> shownDerivations storeDir st shown [drvSP]
      NotInStore -> evalTargetInstallable config opts storeDir session dataDir target $ \st installed -> do
        targets <- installedTargets st (targetName target) installed
        sessionObjects st >>= soAddEvalObjects ops >>= either (failWith . refusalReport) pure
        targetDrvPaths deriverUse (targetName target) targets >>= shownDerivations storeDir st shown . Set.toAscList
  document <- either (failWith . ("error: " <>)) pure (derivationsJson derivations)
  printJson layout document

-- | How a path that is not valid ends the refusal of it: as a store's read
-- of a derivation by itself refuses one, and as the computation of the
-- closure of one does with @--recursive@.
notValidEnding :: ShownDerivations -> T.Text
notValidEnding TargetDerivation = "' is not a valid store path"
notValidEnding DerivationClosure = "' is not valid"

-- | The derivations a show prints for the derivations at paths: each alone,
-- or with @--recursive@ every @.drv@ in its closure.  A store reads a
-- derivation only where it holds the path as valid, which a derivation the
-- session made is as well, and a path that is not is refused, named as the
-- store's directory names it, an inner one of the closure as well as a
-- root.  Each derivation is checked, then read, in turn; with @--recursive@
-- the roots are checked first, and the closure is then walked, each @.drv@
-- checked and read as the walk reaches it, with a read that fails ending
-- the walk along that @.drv@'s inputs and failing the command once the walk
-- is done, so a @.drv@ that is not valid is reported before one that cannot
-- be read.  The closure is the one a
-- derivation's own inputs take ('closureDerivations'): the input
-- derivations and sources of each, and the references of each source,
-- which are the ones the session recorded when it wrote it or else the
-- store's, so a derivation a source's text names is in it.  Each is read
-- from the session's records, or from the store, once.
shownDerivations :: StoreDir -> EvalState -> ShownDerivations -> [StorePath] -> IO [(StorePath, Derivation)]
shownDerivations storeDir st shown drvSPs = evalOrExit st $ case shown of
  TargetDerivation -> traverse (\drvSP -> requireDrvValid drvSP *> ((,) drvSP <$> derivationAt drvSP)) drvSPs
  DerivationClosure -> traverse_ requireDrvValid drvSPs *> (Map.toAscList . snd <$> closureDerivations named drvSPs)
  where
    named = T.pack . storePathToFilePath storeDir
    requireDrvValid drvSP = do
      valid <- drvPathValid drvSP
      unless valid (throwEvalError ("path '" <> named drvSP <> notValidEnding shown))

-- | What trust asks of a store opened directly: an input a builtin fetches
-- is built, which fetches or substitutes it, under the configuration's
-- caches, and any other is substituted from them; what is built is signed
-- with the keys of the configuration's @secret-key-files@.  Each of those runs
-- opens the caches in the command's scope, so a cache is opened once for
-- all of them.
localFixedOutputs :: NixConfig -> OpeningScope -> Store -> FixedOutputStore IO
localFixedOutputs config openings opened =
  FixedOutputStore
    { fosFetch = \node -> built <$> buildWithDeps buildConfig store (dnDerivation node) (dnDrvPath node),
      fosSubstitute = \output -> Right <$> substituteFromCaches buildConfig store [output],
      fosHeld = fmap Right . isValid store,
      fosScan = scanFetched . storePathToFilePath (stDir store)
    }
  where
    store = opened {stAutoOptimise = bcAutoOptimise buildConfig}
    buildConfig =
      (defaultBuildConfig (stDir opened))
        { bcCaches = configToCaches config,
          bcFallback = settingsFallback config,
          bcSubstitutes = settingsSubstitutes config,
          bcSubstitutionJobs = ncMaxSubstitutionJobs config,
          bcTransferPolicy = settingsTransferPolicy config,
          bcSecretKeyFiles = ncSecretKeyFiles config,
          bcExperimentalFeatures = ncExperimentalFeatures config,
          bcCacheOpenings = openings,
          bcAutoOptimise = settingsAutoOptimise config
        }
    built = \case
      BuildSuccess _ -> Right ()
      BuildFailure message status -> Left (RealisationStopped message status)

-- | The @.drv@ store path of an evaluated derivation value: a set with
-- @type = "derivation"@ whose @drvPath@ has been forced
-- ('forceDerivationAttrs').  Store paths are ASCII, so the byte payload
-- decodes strictly.
derivationPath :: NixValue -> IO StorePath
derivationPath (VAttrs attrs) = do
  computedAttr "type" attrs >>= \case
    Just (VStr "derivation" _) -> pure ()
    _ -> failWith "error: result is not a derivation (no type = \"derivation\")"
  computedAttr "drvPath" attrs >>= \case
    Just (VStr pathBytes _)
      | Right path <- TE.decodeUtf8' pathBytes ->
          maybe (failWith ("error: invalid drvPath: " <> path)) pure (parseStorePath defaultStoreDir path)
    _ -> failWith "error: derivation result missing drvPath"
derivationPath _ = failWith "error: result is not a derivation"

-- | An attribute's value if it has been computed, without forcing it.
computedAttr :: T.Text -> AttrSet -> IO (Maybe NixValue)
computedAttr key attrs = attrSetLookup key attrs >>= maybe (pure Nothing) readThunkValue

-- | The @.drv@ ATerm evaluation recorded under a derivation path: the exact
-- bytes whose hash is the path.  Every derivation computed in a session is
-- recorded when its @drvPath@ is forced ('esDrvClosure'), so an absent entry
-- means the path was never computed by this evaluation.
recordedAterm :: Map.Map T.Text BS.ByteString -> StorePath -> Maybe BS.ByteString
recordedAterm drvClosure drvSP = Map.lookup (storePathToText defaultStoreDir drvSP) drvClosure

-- | The ATerm @eval --aterm@ prints for a derivation: the bytes evaluation
-- recorded under its path ('recordedAterm'), which are what the path
-- hashes, and for a derivation evaluation did not make, the one the store
-- holds ('derivationAt'), written out.
derivationAterm :: EvalState -> StorePath -> IO BS.ByteString
derivationAterm st drvSP = do
  drvClosure <- readIORef (esDrvClosure st)
  maybe (toATerm <$> evalOrExit st (derivationAt drvSP)) pure (recordedAterm drvClosure drvSP)

-- ---------------------------------------------------------------------------
-- The daemon's store and the configuration
-- ---------------------------------------------------------------------------

-- | The store the daemon command serves, from @--store@ alone: it serves
-- a store it opens itself, so neither the @store@ setting nor
-- @NIX_REMOTE@ is read, and a store reached through a daemon is refused.
-- A refusal goes to the function given, which says it where the command
-- says what it says, and the one for a store reached through a daemon
-- leads with the command's name, given.  A store directory is made absolute
-- and given to the check of its spelling, which is made before it is
-- canonicalised, as the command gave it, and refuses it with the reason it
-- answers.
daemonStoreDir :: T.Text -> (T.Text -> IO StoreDir) -> (FilePath -> Maybe T.Text) -> CliOpts -> IO StoreDir
daemonStoreDir command refuse spellingRefusal opts = case optStore opts of
  Nothing -> resolve Nothing
  Just arg -> argumentBytes arg >>= maybe (refuse (unspellableArgument "--store")) (resolve . Just)
  where
    resolve flag = case parseStoreTarget (storeReference flag Nothing Nothing) of
      Left message -> refuse ("error: " <> message)
      Right (DaemonSocket _) -> refuse (command <> ": --store names a store reached through a daemon; the daemon serves a store it opens itself")
      Right (LocalStore (Just directory)) -> do
        absolute <- bytesHostPath directory >>= OP.decodeFS >>= makeAbsolute
        maybe (directoryStore directory) (refuse . ((command <> ": ") <>)) (spellingRefusal absolute)
      Right (LocalStore Nothing) -> canonicalStoreDir platformStoreDir
      Right AutoStore -> canonicalStoreDir platformStoreDir

-- | How the system @nix.conf@ is read: as any other file, or, for the daemon
-- service, through a handle that is checked.
data ConfigRead = ReadPlainly | ReadChecked

-- | How a command reads the system configuration: the daemon, which obeys
-- what it holds, reads it checked, and any other command reads the file as it
-- reads any other.
configReadFor :: CliOpts -> ConfigRead
configReadFor opts = case optCommand opts of
  CmdDaemon {} -> ReadChecked
  _ -> ReadPlainly

-- | Why the configuration cannot be loaded: the daemon service refuses the
-- system file, or a file it includes, or a command cannot read its
-- configuration.
data ConfigStop
  = -- | The service cannot trust the system configuration, or cannot check
    -- it, and why.  Nothing of what it holds was parsed.
    ConfigUntrusted !T.Text
  | -- | A file read does not parse, or a path cannot be read, and why.
    ConfigFailed !T.Text

-- | The environment variable carrying inline nix.conf settings, above the
-- config files and below the command line in precedence.
nixConfigVar :: BS.ByteString
nixConfigVar = "NIX_CONFIG"

-- | Resolve nix.conf from the system file, the user-file cascade and
-- @NIX_CONFIG@, the file locations coming from the environment and the
-- platform's XDG defaults, and which settings those sources set.  A file
-- that cannot be read is absent, but one that is read and does not parse
-- is a hard error, so a malformed security-relevant setting cannot pass
-- for no setting; the error is the result, which 'configFailure' reports.
-- The warnings applying the settings gave are reported first, those before a
-- refusal included, as upstream gives them while it reads them.  With
-- 'ReadChecked' the system file and the files it includes are read once,
-- through handles that are checked ('checkedSystemSources'), before any
-- source is parsed: where the service cannot trust one of them, or the place
-- the system configuration is kept, the result says so, nothing from a refused
-- file is read, and no source is parsed or applied, since settings from a file
-- another account could have written would otherwise be applied, or reported
-- on, before the refusal.  What the
-- settings come from is what was checked, and a file of the system source the
-- checked reads do not hold is a refusal and never a read as any other file
-- is read.
loadNixConfig :: ConfigRead -> IO (Either ConfigStop (NixConfig, Config.AssignedSettings))
loadNixConfig mode = do
  platformFolder <- platformSystemConfDir
  locations <- configLocationsFor platformFolder
  nixConfigBytes <- configVariable nixConfigVar
  case (Config.configFilePaths locations, Config.systemConfigFile locations) of
    (Left why, _) -> pure (Left (ConfigFailed why))
    (_, Left why) -> pure (Left (ConfigFailed why))
    (Right paths, Right systemFile) -> do
      installed <- traverse OP.decodeFS (either (const Nothing) Just platformFolder)
      checked <- case (mode, systemFile) of
        (ReadChecked, Just file) -> Config.checkedSystemSources (checkedReaders ForDaemon installed) file
        _ -> pure (Config.CheckedSources Map.empty [])
      let unplaced = [why | isNothing systemFile, ReadChecked <- [mode], Left why <- [platformFolder]]
      case unplaced <> Config.checkedRefusals checked of
        refusal : _ -> pure (Left (ConfigUntrusted refusal))
        [] -> do
          let readerFor :: OsPath -> OsPath -> ExceptT T.Text IO (Either Config.ConfigReadFailure BS.ByteString)
              readerFor name
                | isChecked name = \path -> maybe (throwError (notChecked path)) pure (Map.lookup path (Config.checkedFiles checked))
                | otherwise = lift . readConfigFile
              isChecked name = case mode of
                ReadChecked -> Just name == systemFile
                ReadPlainly -> False
          loaded <- runExceptT (Config.loadConfigAssignedWith readerFor paths nixConfigBytes)
          case loaded of
            Left refusal -> pure (Left (ConfigUntrusted refusal))
            Right (warnings, result) -> do
              logger <- cliLogger
              mapM_ (logWarning logger) warnings
              pure (first ConfigFailed result)
  where
    notChecked path = "the system configuration file " <> T.pack (show path) <> " was not read through a checked handle, so it cannot be trusted"

-- | End a command whose configuration cannot be loaded, with the reason: a
-- configuration the daemon service cannot trust ends it with
-- 'untrustedConfigStatus', as 'refuseConfig' says, and one that cannot be
-- read is a failure ('configFailure').
configStop :: CliOpts -> ConfigStop -> IO a
configStop opts stop = case stop of
  ConfigFailed why -> configFailure opts why
  ConfigUntrusted why ->
    withServiceHost serviceName (\host -> cliLogger >>= \logger -> refuseConfig (hostLogger host logger) why)
      >>= maybe (exitWithStatus untrustedConfigStatus) pure

-- | End a command whose configuration cannot be read, with the reason.  A
-- command says it on stderr as @error: @ and exits 1.  The daemon service has
-- no stderr, so it says it in the event log, as its other refusals are said
-- ('refuseDaemon').
configFailure :: CliOpts -> T.Text -> IO a
configFailure opts why = case optCommand opts of
  CmdDaemon {} -> withServiceHost serviceName daemonConfigFailure >>= maybe (exitWithStatus ordinaryFailureStatus) pure
  _ -> failWith ("error: " <> why)
  where
    daemonConfigFailure host = case host of
      InConsole -> failWith ("error: " <> why)
      AsService -> cliLogger >>= \logger -> refuseDaemon host (hostLogger host logger) ("daemon: " <> why)

-- | The configuration with each @--extra-experimental-features@ value's
-- features added, as upstream applies a setting flag over the files, and
-- the warnings parsing those values gave reported, after the ones
-- loading the configuration reported ('loadNixConfig'), as upstream
-- gives them while it reads them.
withCommandLineFeatures :: CliOpts -> NixConfig -> IO NixConfig
withCommandLineFeatures opts config = do
  values <- traverse (commandLineBytes "--extra-experimental-features") (optExtraExperimentalFeatures opts)
  let parsed = map parseFeatures values
  logger <- cliLogger
  mapM_ (logWarning logger) (concatMap featureSetWarnings parsed)
  pure config {ncExperimentalFeatures = foldl' addFeatures (ncExperimentalFeatures config) parsed}

-- | A config file's bytes, or why it could not be read: nothing at the
-- path, or something that will not open (a directory, a permission
-- refusal).  The open takes the 'OsPath' itself, so a POSIX name reaches
-- it as the bytes it was spelled from rather than through a 'FilePath'.
-- Only 'IOException' is caught: an interrupt must abort the run, not read
-- as an absent file.
readConfigFile :: OsPath -> IO (Either Config.ConfigReadFailure BS.ByteString)
readConfigFile path = do
  result <- try (OsFile.readFile' path) :: IO (Either IOException BS.ByteString)
  pure (either (Left . classify) Right result)
  where
    classify err
      | isDoesNotExistError err = Config.ConfigFileMissing
      | otherwise = Config.ConfigFileUnreadable

-- | How the system file and a file it includes are read, for a daemon or for
-- an install: each through a checked handle ('checkedFileReader').  The
-- folder @daemon install@ makes is given, so that a refusal of that folder
-- says to make it again and a refusal of another folder says what must be
-- true of it.
checkedReaders :: CheckedFor -> Maybe FilePath -> Config.CheckedReaders IO
checkedReaders checkedFor installed =
  Config.CheckedReaders
    { Config.readSystemFile = checkedFileReader checkedFor installed SystemConfigFile,
      Config.readIncludedFile = checkedFileReader checkedFor installed IncludedConfigFile
    }

-- | Read a file through a handle that is checked ('readConfigFileChecked')
-- on Windows, and as any other file is read where it cannot be, and on every
-- other system.
checkedFileReader :: CheckedFor -> Maybe FilePath -> ConfigPlace -> OsPath -> IO Config.CheckedFile
checkedFileReader checkedFor installed place path = case currentHost of
  PosixHost -> unchecked
  WindowsHost -> do
    spelled <- OP.decodeFS path
    readConfigFileChecked checkedFor place installed spelled >>= \case
      ConfigFileRead bytes -> pure (Config.CheckedBytes bytes)
      ConfigFileGone -> pure (Config.CheckedUnread Config.ConfigFileMissing)
      ConfigFileNotAFile -> pure (Config.CheckedUnread Config.ConfigFileUnreadable)
      ConfigFileRefused why -> pure (Config.CheckedRefused (T.pack why))
      ConfigFileUnchecked -> unchecked
  where
    unchecked = either Config.CheckedUnread Config.CheckedBytes <$> readConfigFile path

-- ---------------------------------------------------------------------------
-- Develop commands
-- ---------------------------------------------------------------------------

-- | Start a shell with the build environment of the target's derivation,
-- as @nix develop@ does (@CmdDevelop::run@ in develop.cc): capture the
-- environment ('captureEnvironment'), make the script that sets it, refuse
-- what upstream refuses only once it has, in its words and order, write the
-- structured attributes' files and the rcfile, and start the shell
-- ("Nix.Develop.Shell"), which on POSIX replaces this process and on Windows
-- runs as its child, whose exit status this command then exits with.
-- Upstream makes the rcfile, the files' directory and the files before its
-- three refusals (@CmdDevelop::run@, the last two in
-- @MixEnvironment::setEnviron@ in command.cc), and when one is made leaves
-- the rcfile behind, empty; here the directory is removed then, and the
-- rcfile and the files are written only once all three have passed.  On
-- POSIX nothing of nova-nix is left after the exec to remove anything, so
-- the directory for the structured attributes' files outlives the shell,
-- empty where there are none, as upstream's does, and the rcfile removes
-- itself; on Windows nova-nix removes the directory and the rcfile once the
-- shell has ended, a removal that fails reported and not changing the
-- shell's status.  On Linux the shell has the personality the environment's
-- system expects, as upstream's has, so under a 32-bit system @uname@ names
-- the 32-bit machine.  A shell on Windows runs in the console's code page
-- as it was when nova-nix started ('withStartingCodePage'), not in the
-- UTF-8 nova-nix writes in.
developCommand :: StartingConsole -> NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> DevelopArgs -> IO ()
developCommand console configured opts chosen openings dataDir given args = do
  command <- traverse (traverse (commandLineBytes "--command")) (daCommand args)
  phase <- traverse (commandLineBytes "--phase") (daPhase args)
  changes <- environmentChanges args
  refuseUpstreamManaged "develop" chosen
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  (gcroot, environment, captured) <- captureEnvironment config opts store openings dataDir target
  spawn <- shellSpawn currentHost config opts openings (commandStoreDir store) captured
  program <- either failError pure (shellProgramFor currentHost spawn (commandStoreDir store) (drvBuilder captured))
  personality <- either failError hostPersonalityFor (environmentSystem environment)
  cwd <- getCurrentDirectory >>= filePathBytes
  status <- bracket (makeTemporaryDirectory developHost developDirectoryPrefix) removeHostTemporary $ \attrsDir -> do
    script <- either failError pure (environmentScript (ScriptDirectories cwd attrsDir) environment)
    mode <- either failError pure (shellModeFor command phase (promptFor config))
    caller <- processEnvironment developHost
    shellEnv <- either failError pure (shellEnvironment (nameMatchingFor currentHost) program changes (TE.encodeUtf8 (storePathToText (commandStoreDir store) gcroot)) caller)
    writeScriptFiles script
    bracket (createRcfile developHost (\path -> renderRcfile (Shell path mode program (rcfileRemovalFor currentHost)) script)) removeHostTemporary $ \rcfile -> do
      adoptPersonality personality `catch` (failError . personalityFailure)
      -- A phase runs where the flake's sources are, as upstream has it.
      when (isJust phase) $
        for_ (targetDirectory target) (bytesHostPath . TE.encodeUtf8 >=> OsDir.setCurrentDirectory)
      started <- withStartingCodePage console (try (runShell developHost program (shellArguments mode rcfile) shellEnv))
      either (failWith . execFailure program) pure started
  exitWith status
  where
    personalityFailure :: IOException -> T.Text
    personalityFailure failure = "cannot set 32-bit personality: " <> T.pack (ioe_description failure)
    execFailure :: BS.ByteString -> IOException -> T.Text
    execFailure program failure = "error: unable to execute '" <> TE.decodeUtf8Lenient program <> "': " <> T.pack (ioe_description failure)

-- | How the build would spawn the capture's builder ('execWrapperFor'),
-- which a shell on Windows is started as and so is the answer
-- 'shellProgramFor' needs there.  A POSIX shell is @bash@ found on its
-- @PATH@, whatever the builder, so nothing is asked.
shellSpawn :: Host -> NixConfig -> CliOpts -> OpeningScope -> StoreDir -> Derivation -> IO BuilderSpawn
shellSpawn host config opts openings storeDir captured = case host of
  PosixHost -> pure SpawnNative
  WindowsHost -> (`execWrapperFor` captured) <$> buildConfigFor config opts openings storeDir

-- | Remove a temporary file or directory once the command is done with it,
-- a failure to remove it reported and ignored ('removeTemporary').  A path
-- already gone is passed over.
removeHostTemporary :: BS.ByteString -> IO ()
removeHostTemporary path = do
  logger <- cliLogger
  bytesHostPath path >>= OP.decodeFS >>= removeTemporary logger

-- | Print the script that sets the build environment of the target's
-- derivation, or with @--json@ the environment, as @nix print-dev-env@
-- does (@CmdPrintDevEnv@ in develop.cc).  The script names the structured
-- attributes' files in a temporary directory that is removed once it is
-- printed, as upstream removes it.  The script is followed by a newline, as
-- upstream's @writeToStdout@ writes it, and the JSON is printed as
-- 'printJson' prints it.
printDevEnvCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> DevEnvFormat -> JsonLayout -> IO ()
printDevEnvCommand configured opts chosen openings dataDir given format layout = do
  refuseUpstreamManaged "print-dev-env" chosen
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  (_, environment, _) <- captureEnvironment config opts store openings dataDir target
  case format of
    DevEnvJson -> printJson layout (buildEnvironmentJson environment)
    DevEnvScript -> do
      cwd <- getCurrentDirectory >>= filePathBytes
      bracket (makeTemporaryDirectory developHost printDirectoryPrefix) removeHostTemporary $ \attrsDir -> do
        script <- either failError pure (environmentScript (ScriptDirectories cwd attrsDir) environment)
        writeScriptFiles script
        toStdout (BS.putStr (scriptText script <> "\n"))

-- | What upstream names the directories of the structured attributes'
-- files, for @develop@ and for @print-dev-env@ (@CmdDevelop::run@ and
-- @CmdPrintDevEnv::run@ in develop.cc).
developDirectoryPrefix, printDirectoryPrefix :: BS.ByteString
developDirectoryPrefix = "nix-develop"
printDirectoryPrefix = "nix-dev-env"

promptFor :: NixConfig -> Prompt
promptFor config = Prompt (ncBashPrompt config) (ncBashPromptPrefix config) (ncBashPromptSuffix config)

-- | The environment flags' names and values as their bytes.
environmentChanges :: DevelopArgs -> IO EnvironmentChanges
environmentChanges args =
  EnvironmentChanges (daEnvironmentBase args)
    <$> names "--keep-env-var" (daKeep args)
    <*> names "--unset-env-var" (daUnset args)
    <*> (Map.fromList <$> traverse assignment (Map.toList (daSet args)))
  where
    names flagName = fmap Set.fromList . traverse (commandLineBytes flagName) . Set.toList
    assignment (name, value) = (,) <$> commandLineBytes "--set-env-var" name <*> commandLineBytes "--set-env-var" value

writeScriptFiles :: EnvironmentScript -> IO ()
writeScriptFiles = mapM_ (\file -> bytesHostPath (scriptFilePath file) >>= (`OsFile.writeFile'` scriptFileContents file)) . scriptFiles

-- | The build environment of the target's derivation, captured as
-- upstream's @nix develop@ captures it (@getDerivationEnvironment@ in
-- develop.cc), the store path of the output it was read from, and the
-- capture's derivation, whose builder ran when the environment was built.
-- The target is evaluated in a read-write session as @build@ evaluates it;
-- the capture of its derivation is made in that session ('recordCapture'),
-- and what the session made is added and every output of the capture
-- realised, as @build@ adds and realises, so its inputs are built or
-- substituted, and a capture already valid is not built again.  A failure
-- stops the command as it stops @build@.  The store has closed by the time
-- this returns.
captureEnvironment :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> IO (StorePath, BuildEnvironment, Derivation)
captureEnvironment config opts store openings dataDir target = do
  script <- readGetEnvScript dataDir
  scriptPath <- either (failWith . ("error: " <>) . badStorePathText) pure (getEnvScriptPath script)
  withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    (capture, evalObjects) <-
      evalTargetInstallable config opts storeDir (ReadWriteSession ops) dataDir target $ \st installed -> do
        drvSP <- installableDrvPaths st NoDeriver (targetName target) installed >>= singleDerivation (targetName target)
        drv <- evalOrExit st (derivationAt drvSP)
        name <- maybe (failWith ("error: '" <> storePathToText defaultStoreDir drvSP <> "' is not a derivation's path")) pure (T.stripSuffix drvSuffix (spName drvSP))
        capture <- evalOrExit st (recordCapture script scriptPath name drv) >>= either (failWith . ("error: " <>) . captureFailureMessage) pure
        (,) capture <$> sessionObjects st
    let captured = drvFileDerivation capture
    outcome <- runExceptT $ do
      ExceptT (first AddRefused <$> soAddEvalObjects ops evalObjects)
      ExceptT (first BuildStopped <$> soBuild ops [(drvFilePath capture, Set.fromList (map doName (drvOutputs captured)))])
    either reportStop pure outcome
    (root, environment) <- readEnvironment storeDir captured
    pure (root, environment, captured)
  where
    storeDir = commandStoreDir store
    drvSuffix = ".drv"

-- | The capture of a derivation whose @.drv@ is named @name.drv@
-- ('captureDerivation'), with @get-env.sh@ written to the store and the
-- capture's @.drv@ recorded, so that adding what the session made adds
-- both, as upstream adds the script and writes the capture
-- (@getDerivationEnvironment@ in develop.cc).  A derivation the capture
-- refuses writes nothing, as upstream refuses its builder before adding the
-- script.  The input derivations' modulo hashes are the session's, which
-- evaluating the target computed.
recordCapture :: BS.ByteString -> StorePath -> T.Text -> Derivation -> EvalIO (Either CaptureFailure DrvFile)
recordCapture script scriptPath name drv = do
  inputHashes <- inputModuloHashes (drvInputDrvs drv)
  case captureDerivation currentHost scriptPath name inputHashes drv of
    Left failure -> pure (Left failure)
    Right capture -> do
      void (writeToStore getEnvScriptName script [])
      recordDrvAterm (storePathToText defaultStoreDir (drvFilePath capture)) (drvFileATerm capture)
      pure (Right capture)

-- | Upstream's @get-env.sh@, from the data directory, where the package
-- installs it and a release archive ships it.
readGetEnvScript :: FilePath -> IO BS.ByteString
readGetEnvScript dataDir = do
  attempt <- try (BS.readFile (dataDir </> getEnvScriptFile))
  case attempt of
    Left (failure :: IOException) -> failWith ("error: cannot read get-env.sh: " <> ioFailureMessage failure)
    Right script -> pure script

-- | Where @get-env.sh@ is, relative to the data directory.
getEnvScriptFile :: FilePath
getEnvScriptFile = "develop" </> "get-env.sh"

-- | The environment a built capture holds, and the store path of the
-- output it is read from: the one 'environmentOutput' picks, read and
-- parsed as upstream's @getBuildEnvironment@ reads it (develop.cc).
readEnvironment :: StoreDir -> Derivation -> IO (StorePath, BuildEnvironment)
readEnvironment storeDir capture = do
  objects <- traverse (\output -> (,) (doName output) <$> outputObject (storePathToFilePath storeDir (doPath output))) (drvOutputs capture)
  output <-
    maybe (failWith ("error: " <> noEnvironmentMessage)) pure $
      environmentOutput (Map.fromList objects) >>= \name -> find ((== name) . doName) (drvOutputs capture)
  bytes <- BS.readFile (storePathToFilePath storeDir (doPath output))
  either (failWith . ("error: " <>)) (pure . (,) (doPath output)) (parseBuildEnvironment bytes)

-- | What an output's root is, as upstream's @maybeLstat@ answers: a link
-- is not followed.
outputObject :: FilePath -> IO OutputObject
outputObject path = do
  link <- pathIsSymbolicLink path
  regular <- if link then pure False else doesFileExist path
  if regular then RegularFile . fromIntegral <$> getFileSize path else pure NotRegularFile

-- ---------------------------------------------------------------------------
-- Push command
-- ---------------------------------------------------------------------------

-- | Push the closure of the selected store paths to a binary cache: a
-- nova-cache server, or a directory.  A store opened directly is read
-- from its database; one reached through a daemon is asked for each
-- path's record, and its files are read from the store's directory
-- ('withDaemonPushSource').
pushCommand :: NixConfig -> CommandStore -> PushArgs -> IO ()
pushCommand config store pushArgs = do
  url <- maybe (failWith "push: --cache URL is required") pure (paCacheUrl pushArgs)
  target <- either (failWith . ("push: " <>)) pure (pushTarget url (paKeyFile pushArgs) (paSecretKeyFile pushArgs))
  case (paAll pushArgs, paPaths pushArgs) of
    (True, _ : _) -> failWith "push: --all and explicit paths are mutually exclusive"
    (False, []) -> failWith "push: name store paths to push, or pass --all"
    _ -> pure ()
  compression <- case paCompressionArg pushArgs of
    Nothing -> pure PushNone
    Just value -> either (failWith . ("push: " <>)) pure (parsePushCompression (T.pack value))
  push <- case target of
    ServerTarget cacheUrl apiKeyFile -> do
      apiKey <- traverse (loadKeyFile >=> either failWith pure) apiKeyFile
      pure $
        pushPaths
          PushConfig
            { pcCacheUrl = cacheUrl,
              pcApiKey = apiKey,
              pcCompression = compression,
              pcPartSize = defaultPartSize,
              pcTransferPolicy = settingsTransferPolicy config
            }
    DirectoryTarget dir secretKeyFile -> do
      -- Read as upstream's binary cache store reads its secret-key file
      -- when it is opened, before anything is written, and refused in its
      -- words.
      keyFile <- commandLineBytes "--secret-key-file" secretKeyFile
      secretKeys <- signingKeys [keyFile] >>= either (failWithBytes ordinaryFailureStatus . indentedUnder (TE.encodeUtf8 errorPrefix)) pure
      pure (pushToDirectory (DirectoryPush dir secretKeys compression))
  logger <- cliLogger
  case store of
    LocalCommandStore dir -> bracket (openStore logger dir) closeStore (pushFromSource push pushArgs . localPushSource)
    DaemonCommandStore address dir assigned storeSetting ->
      withDaemonPushSource (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) (pushFromSource push pushArgs)

-- | Resolve the paths a push is for in a source and push them, reporting
-- the outcome.
pushFromSource :: (PushSource -> [StorePath] -> IO (Either T.Text PushSummary)) -> PushArgs -> PushSource -> IO ()
pushFromSource push pushArgs source =
  resolvePushRoots source pushArgs >>= \case
    Left err -> failWith err
    Right roots ->
      push source roots >>= \case
        Left err -> failWith (pushFailed err)
        Right summary ->
          toStdout . TIO.putStrLn $
            "pushed "
              <> T.pack (show (psPushed summary))
              <> " path(s), "
              <> T.pack (show (psSkipped summary))
              <> " already cached"

-- | Delete store paths: registration rows and on-disk trees.  Every
-- argument is resolved to the store entry it names, or why it names none,
-- and the first argument in the order given that names none is refused,
-- as upstream refuses the first argument that names no store path before
-- it deletes anything.  One 'deleteStorePaths' call deletes the paths as
-- upstream deletes the paths it is named, as a set, each with the named
-- paths that reference it, under one collector lock and one live set, with
-- upstream's progress lines on stderr, and the first refusal or failure
-- stops the run.  An argument refused by its text alone is refused before
-- the store is opened ('argumentRefusal'), unless an argument before it is
-- a name that is no store path's, which is refused where the store holds
-- nothing of it, and only the store, under the collector lock, can say
-- whether it does: the delete makes the first refusal in order then.
--
-- Through a daemon the paths are named to its collector in one request,
-- as upstream's @store delete@ names them, and the daemon deletes them the
-- same way.  The daemon deletes store paths only, so an argument that
-- names an entry that is none is refused, the first argument in order
-- that names no store path, either way, before the daemon is asked.
--
-- Once the delete has started, the command ends with upstream's summary
-- line on stdout, how many paths it deleted and the space it freed, however
-- the delete ends, a refusal, an exception or an interrupt included, as
-- upstream prints it from a guard around its collector's call: the
-- refusal or the failure is reported after it, and the line counts the
-- paths deleted before them.  Opened directly, the delete has started
-- unless the store was refused, as one upstream Nix's database may also
-- manage, one a daemon serves or a database keyed under another spelling
-- of the directory, which prints no summary, as upstream refuses a store
-- it cannot open before its guard; the wait for the collector lock is part
-- of it, and the summary is printed once the lock is released
-- ('deleteStorePaths').  Through a daemon it has started once the paths
-- are resolved, and the line counts what the daemon answers, which is
-- nothing where it refuses or the request fails, the paths it deleted
-- before a refusal included, as upstream's client counts only its
-- daemon's answer.
storeDeleteCommand :: NixConfig -> CommandStore -> [String] -> IO ()
storeDeleteCommand config store rawPaths = do
  let arguments = map (resolveDeleteTarget (commandStoreDir store) . T.pack) rawPaths
  logger <- cliLogger
  case store of
    LocalCommandStore dir -> do
      traverse_ (failWith . prefixed) (argumentRefusal arguments)
      bracket (openStore logger dir) closeStore (\opened -> deleteStorePaths opened arguments (\_ _ -> pure ()) (summarise . gcSummaryLine))
        >>= either (failWith . prefixed) pure
    DaemonCommandStore address dir assigned storeSetting -> do
      paths <- either (failWith . prefixed) pure (traverse (>>= daemonPath) arguments)
      -- Interrupts are masked but while the daemon is asked, so one
      -- cannot come between its answer and the summary.
      outcome <- mask $ \restore -> do
        answered <-
          restore (withDaemonCollector (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) (`colDeleteNamed` Set.fromList paths))
            `onException` summarise noneDeleted
        answered <$ summarise (either (const noneDeleted) daemonFreedLine answered)
      either (failWith . prefixed) (const (pure ())) outcome
  where
    prefixed err = "store delete: " <> err
    -- Upstream writes the summary to a stream whose failure only marks
    -- the stream failed, so a failure to write it, whatever it is, leaves
    -- the delete's outcome and status as they are.
    summarise line = TIO.putStrLn line `catch` \(_ :: IOException) -> pure ()
    noneDeleted = freedSummaryLine 0 0
    daemonPath name = maybe (Left (storeEntryNameText name <> ": not a store path name, and the daemon deletes store paths only")) Right (parseStorePathBaseName (storeEntryNameText name))

-- | Collect garbage, or list the roots or what a collection would delete.
-- The summary line of a collection is upstream's ('gcSummaryLine'), on
-- stdout; the progress lines come from the library on stderr.  Through a
-- daemon the daemon collects and says how many paths it deleted and how
-- many bytes it freed, which the summary line states.
-- @--print-roots@ lists @LINK -> PATH@ sorted, each once, as
-- @nix-store --gc --print-roots@ does, and deletes nothing; it runs
-- under the handle's own lease, as upstream's listing takes no
-- collector lock, so it does not wait behind a running build.  Through a
-- daemon the daemon lists them, with a connection that holds a temporary
-- root in a link's place.
-- @--dry-run@ prints each store path a collection would delete, sorted, as
-- @nix-store --gc --print-dead@ does, under the directory the @deleting@
-- lines of a collection name it under, and deletes nothing.  Upstream
-- prints no total, so the line that has it ('wouldDeleteLine') goes to
-- stderr and stdout holds the paths alone.
storeGcCommand :: NixConfig -> CommandStore -> StoreGcMode -> IO ()
storeGcCommand config store mode = case store of
  LocalCommandStore dir -> case mode of
    GcPrintRoots -> printRootsOf dir
    GcDelete -> collectIn dir
    GcDryRun -> do
      logger <- cliLogger
      bracket (openStore logger dir) closeStore (`findGarbage` Set.empty) >>= either failed (printDead logger)
  DaemonCommandStore address dir assigned storeSetting -> do
    logger <- cliLogger
    withDaemonCollector (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) $ \collector ->
      case mode of
        GcPrintRoots -> colFindRoots collector >>= either failed (toStdout . traverse_ BC.putStrLn . daemonRootLines)
        GcDelete -> colCollectDead collector >>= either failed (toStdout . TIO.putStrLn . daemonFreedLine)
        GcDryRun -> colFindDead collector >>= either failed (printDead logger)
  where
    failed = failWith . ("store gc: " <>)
    printDead logger dead = do
      toStdout (traverse_ (TIO.putStrLn . storePathToText defaultStoreDir . deadPath) dead)
      logMessage logger (wouldDeleteLine dead)
    printRootsOf storeDir = do
      logger <- cliLogger
      opened <- openStore logger storeDir
      roots <- findRoots opened
      closeStore opened
      toStdout (mapM_ (\root -> TIO.putStrLn (T.pack (grLink root) <> " -> " <> grPath root)) roots)
    daemonRootLines roots = sort [link <> " -> " <> TE.encodeUtf8 (storePathToText defaultStoreDir path) | (path, links) <- Map.toList roots, link <- Set.toList links]
    collectIn storeDir = do
      logger <- cliLogger
      opened <- openStore logger storeDir
      results <- collectGarbage opened Set.empty
      closeStore opened
      either failed (toStdout . TIO.putStrLn . gcSummaryLine) results

-- | Upstream's summary line for what a daemon's collector deleted: how many
-- paths, and the bytes they held.
daemonFreedLine :: GCResult -> T.Text
daemonFreedLine results = freedSummaryLine (Set.size (gcResultPaths results)) (toInteger (gcResultBytesFreed results))

-- | Hard-link the identical files of the store, as @nix-store --optimise@
-- and @nix store optimise@ do: every valid path's files are linked to the
-- one copy of their content the store keeps ("Nix.Store.Optimise"), and
-- upstream's line says what that freed, on stderr with the other lines
-- the library says.  Through a daemon the daemon optimises its store and
-- says it.
storeOptimiseCommand :: NixConfig -> CommandStore -> IO ()
storeOptimiseCommand config store = do
  logger <- cliLogger
  case store of
    LocalCommandStore dir -> bracket (openStore logger dir) closeStore optimiseStore >>= either (failWith . ("store optimise: " <>)) (const (pure ()))
    DaemonCommandStore address dir assigned storeSetting ->
      withDaemonCollector (daemonStoreConfig address dir assigned storeSetting config logger) (dialDaemon address) colOptimise
        >>= either (failWith . ("store optimise: " <>)) pure

-- | Add the file system object at a path to the store, as @nix store add@
-- does, and print its store path once it is added: under the method and
-- the algorithm the parser read, and the name @--name@ gives or the path's
-- last component ('readSourceAdd'), which refuses what it cannot add in
-- the order upstream does.  The store is opened before the object is
-- read, as upstream's command opens its store before it runs, so a store
-- that cannot be opened is refused first ('soOpen'), with @--dry-run@
-- too, though the path needs only the store's directory.  With
-- @--dry-run@ the path is printed and nothing added, and the archive is
-- read only for the path, as upstream's dry run reads it.  A path added
-- is optimised under @auto-optimise-store@ ('addConfigFor').  A store
-- directory upstream Nix's database also manages is refused before
-- anything is read, when an add opens it directly.
storeAddCommand :: NixConfig -> CliOpts -> CommandStore -> StoreAddArgs -> IO ()
storeAddCommand config opts store args = do
  when (changes == MakeChanges) (refuseUpstreamManaged "store add" store)
  added <- withCommandStore store config opts (pure . addConfigFor config) $ \ops -> do
    soOpen ops
    source <- absoluteSource (addArgPath args)
    object <- readSourceAdd processCaseHack readFor (T.pack (fromMaybe (takeFileName (addArgPath args)) (addArgName args))) (addArgMethod args) (addArgHashAlgo args) source >>= either (failError . refusalText (ncExperimentalFeatures config)) pure
    case changes of
      DryRun -> pure ()
      MakeChanges -> soAddSource ops object >>= either (failWith . refusalReport) pure
    pure object
  printAddedPath store added
  where
    changes = addArgChanges args
    -- What the object is read for: to be added, or with --dry-run only for
    -- the store path an add would make.
    readFor = case changes of
      MakeChanges -> ReadToAdd
      DryRun -> ReadForPath

-- | Add the file system object at each path to the store, as
-- @nix-store --add-fixed@ does, in order, and print each store path once
-- it is added: under the algorithm the command line names, hashing the
-- bytes of a file, or with @--recursive@ the NAR, and named for the
-- path's last component, the separators after it dropped
-- ('readSourceAdd').  The store is opened first, as @nix-store@ opens its
-- store before it runs an operation, so a store that cannot be opened is
-- refused before the algorithm is read ('soOpen'), and the algorithm is
-- read before any path, as upstream reads it.  The first that is refused
-- stops the command.  A path added is optimised under
-- @auto-optimise-store@ ('addConfigFor').  A store directory upstream
-- Nix's database also manages is refused before anything is read, when
-- the store is opened directly.
storeAddFixedCommand :: NixConfig -> CliOpts -> CommandStore -> FileIngestionMethod -> String -> [String] -> IO ()
storeAddFixedCommand config opts store ingestion rawAlgo rawPaths = do
  refuseUpstreamManaged "store add-fixed" store
  withCommandStore store config opts (pure . addConfigFor config) $ \ops -> do
    soOpen ops
    algo <- either (failError . refusalText features) (const (pure (T.pack rawAlgo))) (parseHashAlgo (T.pack rawAlgo))
    for_ rawPaths $ \raw -> do
      source <- absoluteSource raw
      added <- readSourceAdd processCaseHack ReadToAdd (T.pack (takeFileName (dropTrailingPathSeparator raw))) (AddressedBy (FixedMethod ingestion)) algo source >>= either (failError . refusalText features) pure
      soAddSource ops added >>= either (failWith . refusalReport) pure
      printAddedPath store added
  where
    features = ncExperimentalFeatures config

-- | The build configuration an add of a file system object runs under,
-- for the store's directory: the defaults, but for whether the store
-- optimises each path it adds, which @auto-optimise-store@ says
-- ('settingsAutoOptimise'), as upstream's local store optimises a path it
-- adds.  Through a daemon, the daemon's store optimises what it adds as
-- its settings say.
addConfigFor :: NixConfig -> StoreDir -> BuildConfig
addConfigFor config dir = (defaultBuildConfig dir) {bcAutoOptimise = settingsAutoOptimise config}

-- | A path argument made absolute against the working directory and
-- collapsed without reading a link, as upstream makes absolute a path it
-- adds ('absolutePath').
absoluteSource :: FilePath -> IO FilePath
absoluteSource raw = do
  path <- OP.encodeFS raw
  cwd <- OsDir.getCurrentDirectory
  OP.decodeFS (absolutePath cwd path)

-- | Print the store path an add made, under the store's directory, as a
-- build's output is printed.
printAddedPath :: CommandStore -> SourceAdd -> IO ()
printAddedPath store added = toStdout (TIO.putStrLn (T.pack (storePathToFilePath (commandStoreDir store) (sourceAddPath added))))

-- ---------------------------------------------------------------------------
-- The daemon
-- ---------------------------------------------------------------------------

-- | Serve the store over the daemon's socket, or on Windows its named
-- pipe, until the process is stopped, holding it open all the while.  A
-- store upstream Nix's database also manages is refused first, since the
-- daemon serves the store in upstream's daemon's place.  Paths go over
-- the wire under @\/nix\/store@, the directory every store path is
-- computed under, wherever the store's files are, as upstream's daemon
-- names the paths of a store whose files are elsewhere by its logical
-- directory.  A failure to listen is printed as its words say
-- ('ListenFailure'): a socket it cannot make or listen on as upstream's
-- daemon prints it, after @error: @, and a named pipe it cannot listen on
-- in nova-nix's own words, after @daemon: @ as its other refusals are.
--
-- The command runs in the host 'withServiceHost' gives it, from choosing
-- its store on.  On Windows, started by the Service Control Manager, the
-- daemon is a service: it first checks that its own executable is where
-- only administrators can change it, as install checked, and stops with
-- 'untrustedExecutableStatus' if it is not ('verifyOwnExecutable'); it is
-- reported as running once it listens, stops when it is asked to, and
-- says what it says, its refusals included, in the Application event log.
-- Once that is checked it disables, in its own token, the two privileges that
-- start a process as another account and the one that creates a symbolic
-- link, and stops if it cannot: the service, its builtins and every process it
-- starts hold them disabled, and the sandbox helper enables the first two for
-- the call that starts a builder alone ('disableOwnServicePrivileges').
-- It then says in the event log, and goes on, what the install that registered
-- it did not give it, which @nova-nix daemon install@ gives
-- ('reportStaleInstall').
-- It also stops with 'untrustedConfigStatus', before it parses what the system
-- @nix.conf@ holds, if that file, a file it includes, or a folder on the way to
-- one is one an account other than administrators can change, or cannot be
-- checked ('loadNixConfig', 'configStop'): the settings, @trusted-users@
-- among them, say who may use the daemon.  A daemon run in a console refuses
-- it the same way, on stderr, since the settings it obeys are the same.  A
-- service that does not hold both privileges that start a process as
-- another account has no program run for any client, unless its token
-- holds no privilege besides @SeChangeNotifyPrivilege@ and its own
-- configuration sets @build-users-group@ to nothing, and so has a service
-- that holds both where its configuration does set it to nothing
-- ('serviceBuilderAccount').  Started any other way, here and on
-- every other system, it says what it says on stderr.  A @nix.conf@ the
-- settings of which cannot be read is said in the event log too
-- ('configFailure'), and the command line, which is read before the host is
-- known, fails on stderr, which a service has none of, so a service whose
-- command line is refused exits before it connects, the Service Control
-- Manager reports a start that failed, and the event log holds nothing.
--
-- Once the daemon is reported running, a thread of its own removes what the
-- service moved aside from the store's leftover directory
-- ('emptyLeftover'), so that a removal that waits on a held node holds up
-- neither the start nor a request.  The serving runs on a thread of its own
-- too, and the thread that runs the command waits for it, so that a stop, or
-- an interrupt, which reaches the command's thread, ends the removal at once
-- and not after the connections have ended ('serveBesideCleanup'); the
-- removal reports its own failures, as 'emptyLeftover' says, and none of
-- them ends the daemon.
daemonCommand :: NixConfig -> CliOpts -> TrustOverride -> Maybe String -> IO ()
daemonCommand config opts trust socketPathArg = void . withServiceHost serviceName $ \host -> do
  logger <- hostLogger host <$> cliLogger
  let refuse :: T.Text -> IO a
      refuse = refuseDaemon host logger
  case host of
    InConsole -> pure ()
    AsService -> verifyOwnExecutable logger *> disableOwnServicePrivileges refuse
  storeDir <- daemonStoreDir "daemon" refuse (const Nothing) opts
  upstreamManagedRefusal ReplacesUpstreamPaths storeDir >>= mapM_ (refuse . ("daemon: " <>))
  socketPath <- maybe (daemonSocketPath >>= either (refuse . ("daemon: " <>)) pure) (socketPathBytes refuse) socketPathArg
  auth <- authSettingsFor config
  bracket (openDaemonStore logger storeDir >>= either (refuse . ("daemon: " <>)) pure) closeStore $ \store -> do
    defaults <- machineDefaults readKernelFile >>= either (refuse . ("daemon: " <>)) pure
    let users = settingsBuildUsers defaults config storeDir
    forM_ [users, fixedOutputUsers users] (buildUsersRefusal >=> mapM_ (logWarning logger . ("daemon: " <>)))
    builderAccount <- case host of
      InConsole -> pure (builderAccountFor currentHost)
      AsService -> do
        held <- heldPrivileges
        reportStaleInstall logger (unStoreDir storeDir) held
        pure (serviceBuilderAccount held (ncBuildUsersGroup config))
    serving <- myThreadId
    served <- newServedStore serving defaults store
    let server =
          ServerConfig
            { scStoreDir = defaultStoreDir,
              scVersion = Version latestVersionNumber (Set.singleton featureRealisationWithPath),
              scNixVersion = BC.pack versionLine,
              scVerbosity = daemonVerbosity,
              scConfig = config,
              scBuilderAccount = builderAccount
            }
    listener <- openListener socketPath >>= either (refuse . listenRefusal) pure
    (reportRunning logger host >> startDevicesService host logger >> servingUntilInterrupted (serveBesideCleanup (emptyLeftover logger (unStoreDir (stDir store))) (serveListener logger (DaemonOptions trust auth (serveLocal served server)) listener)) `catch` \lost -> refuse ("daemon: " <> T.pack (displayException (lost :: LeaseLost)))) `finally` closeListener listener
  where
    socketPathBytes refuse arg = argumentBytes arg >>= maybe (refuse ("daemon: the socket path '" <> T.pack arg <> "' has no spelling as bytes")) pure
    listenRefusal = \case
      SocketFailure message -> "error: " <> message
      PipeFailure message -> "daemon: " <> message

-- | Start the service that gives a build's container the access to the
-- devices, as the service starts, and wait for it to stop, so that a build
-- in a container finds the access in place.  What it came to is said where
-- it was not a success, and the daemon serves whatever it came to: a build
-- in a container looks again before it starts, and is refused, saying why,
-- where the access is not there ('Nix.Builder.Devices.ensureDevices').  A
-- daemon run in a console has no such service to start.
startDevicesService :: ServiceHost -> Logger -> IO ()
startDevicesService InConsole _ = pure ()
startDevicesService AsService logger = do
  ran <- runDevicesService
  case ran of
    DevicesRan 0 _ -> pure ()
    DevicesRan win32 specific -> notice ("exited with code " <> exitText win32 specific)
    DevicesNotRun cause -> notice ("could not be run: " <> cause)
  where
    notice what = logWarning logger ("daemon: the service " <> devicesServiceName <> ", which gives a build's container the access to the devices, " <> what <> "; a build in a container is refused until it succeeds; nova-nix daemon install registers it")

-- | What the service @nova-nix-devices@ runs: give nova-nix's store
-- capability the access to the devices ('grantDevices').  The service
-- stops with the Win32 error of the step that failed as its exit code, and
-- the step as its service-specific exit code.  Run outside the Service
-- Control Manager it says so and does nothing.
grantDevicesCommand :: IO ()
grantDevicesCommand = void . withServiceHost devicesServiceName $ \case
  InConsole -> hPutStrLn stderr ("daemon grant-devices: this is run by the service " <> T.unpack devicesServiceName <> ", which nova-nix daemon install registers, and does nothing otherwise") >> exitFailure
  AsService -> grantDevices >>= either (\(DeviceFailure win32 step) -> throwIO (ServiceFailure win32 step)) pure

-- | Serve, and beside the serving run the cleanup, each on a thread of its
-- own, while the thread that calls this waits for the serving.  A stop of
-- the service, or an interrupt, is an exception of the thread that calls
-- this, and so is the end of the serving, which fails or, for the serving
-- that returns, answers; each ends both threads at once, the serving first,
-- which is in a call a thread can be interrupted in, and then the cleanup,
-- which may be in a call that cannot be interrupted and so ends when the call
-- does, after at most 'Nix.Store.TreeWalk.heldNodeWaitSeconds'.  The serving
-- winds down its connections beside that, so a stop takes as long as the
-- longer of the two ('Nix.Daemon.Service.stopWaitSeconds'), and not the two
-- in a row, as it would if the cleanup were ended once the serving had.  The
-- caller then waits for both, and the exception that ended the serving, or
-- the one that reached this thread, is raised.  The cleanup is given as an
-- action that reports its own failures, so nothing it throws is read.
serveBesideCleanup :: IO () -> IO a -> IO a
serveBesideCleanup cleanup serve = mask $ \restore -> do
  cleaned <- newEmptyMVar
  cleaner <- forkIOWithUnmask $ \unmask -> unmask cleanup `finally` putMVar cleaned ()
  served <- newEmptyMVar
  server <- forkIOWithUnmask $ \unmask -> try (unmask serve) >>= putMVar served
  let endBoth = do
        killThread server
        killThread cleaner
        void (readMVar served)
        readMVar cleaned
  outcome <- restore (readMVar served) `onException` endBoth
  endBoth
  either (\failure -> throwIO (failure :: SomeException)) pure outcome

-- | Disable the privileges the service's account is granted in this
-- process's token, which the service holds: they stay held, so what the
-- service may do about the accounts builds run as is as it was, and none of
-- its code runs with one enabled until a call that needs it enables it.
-- Where the token cannot be changed the service stops with the reason, since
-- one that holds them enabled would start every process it starts, a console
-- host among them, with them enabled.
disableOwnServicePrivileges :: (T.Text -> IO ()) -> IO ()
disableOwnServicePrivileges refuse =
  try disableServicePrivileges >>= \case
    Right () -> pure ()
    Left failure -> refuse ("daemon: the privileges that start a process as another account and create a symbolic link could not be disabled: " <> ioFailureMessage failure)

-- | Say in the event log what a service lacks that @nova-nix daemon install@
-- gives it, and go on: a service whose install did not give it runs, and what
-- it lacks makes a build fail in ways the install mends, so each message
-- names what is missing and the command that mends it.
-- A check that cannot be made is said too, and does not stop the service.
reportStaleInstall :: Logger -> FilePath -> [T.Text] -> IO ()
reportStaleInstall logger store held = do
  mapM_ say (symbolicLinkGap held)
  try (storeRootListing store) >>= \case
    Left failure -> say ("could not check whether Users can list the root of the store: " <> ioFailureMessage failure)
    Right listing -> mapM_ say (rootListingGap store listing)
  where
    say = logTextAt logger LevelError . ("daemon: " <>)

-- | Serve until an interrupt, which SIGINT, SIGTERM and SIGHUP each are
-- ('interruptOnTermination'), and then return, as upstream's daemon
-- returns from serving at an interrupt (@daemonLoop@ in daemon.cc at
-- 2.36.0), so the command exits 0.  Before it returns it writes what
-- upstream's @nix@ command writes on stderr as an interrupt arrives
-- ('shuttingDownLine').
servingUntilInterrupted :: IO () -> IO ()
servingUntilInterrupted = handleJust userInterrupt (const (BS.hPut stderr shuttingDownLine))

-- | What upstream's @nix@ command writes on stderr as an interrupt
-- arrives, from 2.36.0, its progress bar's line: a carriage return,
-- @shutting down@ and the escape that erases the rest of the line, with
-- no line feed, written whatever stderr is and whatever the colour
-- variables say (the interrupt callback in @ProgressBar@'s constructor,
-- progress-bar.cc).
shuttingDownLine :: BS.ByteString
shuttingDownLine = "\rshutting down\ESC[K"

-- | @daemon install@.  On Linux and macOS it installs the daemon for every user
-- ("Nix.Cli.Daemon.Command"); on Windows it is 'serviceInstallCommand'.
daemonInstallCommand :: Maybe String -> Maybe String -> Maybe Word32 -> Changes -> CliOpts -> IO ()
daemonInstallCommand accounts fixedOutput owner changes opts = case posixInstall of
  Just install
    | Just why <- windowsOnly (optStore opts) accounts fixedOutput -> failWith ("daemon install: " <> why)
    | otherwise ->
        install owner changes daemonBuildUsersGroup (daemonOutput "install")
          >>= either (failWith . ("daemon install: " <>)) pure
  Nothing
    | isJust owner -> failWith "daemon install: --owner is for Linux and macOS; on Windows the store is handed to the service by the account that runs the command"
    | otherwise -> serviceInstallCommand accounts fixedOutput changes opts

-- | @build-users-group@ as the configuration files set it, with every path
-- that was asked for, a file there or not.
daemonBuildUsersGroup :: IO (Either T.Text (Maybe T.Text, [FilePath]))
daemonBuildUsersGroup = do
  locations <- configLocations
  case Config.configFilePaths locations of
    Left why -> pure (Left why)
    Right paths -> do
      seen <- newIORef []
      let reader path = do
            got <- readConfigFile path
            OP.decodeFS path >>= \file -> modifyIORef' seen (file :)
            pure got
      (_, loaded) <- Config.loadConfigAssignedWith (const reader) paths Nothing
      files <- reverse <$> readIORef seen
      pure (fmap (\(config, _) -> (TE.decodeUtf8Lenient <$> ncBuildUsersGroup config, files)) loaded)

-- | Where a @daemon@ command of the name given says what it does.
daemonOutput :: T.Text -> Output
daemonOutput name = Output (toStdout . TIO.putStrLn) (\steps -> dryRunReport name steps [])

-- | Register the daemon as a Windows service for the store @--store@ names,
-- as 'daemonStoreDir' resolves it and the volume spells it, make the system
-- configuration folder, @nix@ in the ProgramData folder Windows names, one
-- only administrators can change, refusing where that folder cannot be found,
-- hand the store to the service, and make the build accounts, as many as
-- @--build-accounts@ and @--fixed-output-accounts@ say, or where one is not
-- given those that are there and no fewer than the default.  A second service,
-- which the first starts to give a build's container the access to two
-- devices, is registered with it.
-- The folder is that one whether or not @NIX_CONF_DIR@ names another, which
-- moves the file the service reads and checks.  A store directory upstream
-- Nix's database also manages is refused, as the daemon would refuse it when
-- the service starts.  With @--dry-run@ the checks run, so that the command
-- is refused as it would be, and the changes it would make are said and not
-- made.
serviceInstallCommand :: Maybe String -> Maybe String -> Changes -> CliOpts -> IO ()
serviceInstallCommand given givenFixedOutput changes opts = do
  storeDir <- daemonStoreDir "daemon install" failWith (installSpellingRefusal currentHost) opts
  let readCount flag = traverse (either (failWith . ("daemon install: " <>)) pure . parseSlotCount flag . T.pack)
  ordinary <- readCount "--build-accounts" given
  fixedOutput <- readCount "--fixed-output-accounts" givenFixedOutput
  let accounts = PoolSizes ordinary fixedOutput
  upstreamManagedRefusal ReplacesUpstreamPaths storeDir >>= mapM_ (failWith . ("daemon install: " <>))
  self <- getExecutablePath
  configFolder <- platformSystemConfDir >>= either (failWith . ("daemon install: " <>)) OP.decodeFS
  refusals <- serviceConfigRefusals configFolder
  checked <- serviceOutcome "daemon install" (planInstall self (unStoreDir storeDir) accounts (Just (ConfigPlaces configFolder refusals)))
  case changes of
    DryRun -> dryRunReport "install" (describeInstall checked) []
    MakeChanges -> do
      installation <- serviceOutcome "daemon install" (carryOutInstall checked)
      installReport configFolder storeDir installation

-- | What an install says it did, given the system configuration folder it
-- made and the store it was given.
installReport :: FilePath -> StoreDir -> Installation -> IO ()
installReport configFolder storeDir installation =
  toStdout . mapM_ TIO.putStrLn $
    [ registered (insRegistration installation) <> " the service " <> serviceName <> ", which runs the daemon for the store " <> T.pack (insStore installation) <> " as " <> serviceAccount <> ".",
      registered (insDevices installation) <> " the service " <> devicesServiceName <> ", which the service " <> serviceName <> " starts to give a build's container the access to NUL and the mount point manager."
    ]
      <> madeSentence (insStore installation) (insMade installation)
      <> [ T.pack (show (insNodes installation)) <> " entries of the store were handed to the service.",
           "Set up the build accounts " <> T.intercalate " and " [accountRange pool made <> " in the group " <> poolName pool | (pool, made) <- Map.toAscList (insAccounts installation)] <> "; their passwords are in " <> T.pack (passwordFilePath (unStoreDir storeDir)) <> "."
         ]
      <> ["Added the filters that keep the group " <> poolName OrdinaryPool <> " off the network, which match the principals the socket driver allows: " <> T.intercalate ", " (map sidText (insPrincipals installation)) <> "." | not (null (insPrincipals installation))]
      <> ["The system configuration folder " <> T.pack configFolder <> " can be changed by administrators alone; the service reads the system nix.conf from it, or from the folder NIX_CONF_DIR names."]
      <> ["It starts at boot, and when a command needs it; start it now with: Start-Service " <> serviceName]
  where
    registered = \case
      Registered -> "Registered"
      Updated -> "Updated"
    accountRange pool count
      | count <= 1 = slotName (Slot pool 1)
      | otherwise = slotName (Slot pool 1) <> " to " <> slotName (Slot pool count)
    andList names = case reverse names of
      final : before@(_ : _) -> T.intercalate ", " (reverse before) <> " and " <> final
      _ -> T.intercalate ", " names
    madeSentence store made = case made of
      [] -> []
      [_] -> [madeText store made "it"]
      _ -> [madeText store made "them"]
    madeText store made them =
      "Made " <> andList (map T.pack made) <> " for the service. Only the service, SYSTEM and Administrators can change " <> them <> storeCreate store made <> "."
    storeCreate store made
      | any (sameDirectory store) made = ", except that the build accounts' groups can create entries in " <> T.pack store
      | otherwise = ""

-- | What a dry run of a command says, given the command's name, what it would
-- change, one change to a line, and what it would warn of, each as the command
-- warns: nothing was changed, and where the command would change nothing, that
-- it would not.
dryRunReport :: T.Text -> [T.Text] -> [T.Text] -> IO ()
dryRunReport command changes warnings = do
  toStdout . mapM_ TIO.putStrLn $ case changes of
    [] -> ["Nothing was changed. The " <> command <> " would change nothing."]
    _ -> ("Nothing was changed. The " <> command <> " would change the machine by:") : map ("  " <>) changes
  reportWarnings warnings

-- | Say what a command passed over or left, each on a line of stderr.
reportWarnings :: [T.Text] -> IO ()
reportWarnings = mapM_ (TIO.hPutStrLn stderr . ("warning: " <>))

-- | Why the service would refuse the system configuration it will read, given
-- the folder the install makes: the files it includes, and the file itself
-- and the folders on the way to it where @NIX_CONF_DIR@ puts it in another
-- folder, each read by the walk the service reads them by.  The variable is
-- the one the service will see, from the machine's environment and the
-- service's own registry key ('serviceEnvironmentVariable'), not the
-- installing process's.  The file in the folder the install makes, and that
-- folder, are checked by the install itself ('configRefusals'), so a refusal
-- of that file by the walk is left to it.  The one reason the variable cannot
-- name a place where it cannot.
serviceConfigRefusals :: FilePath -> IO [T.Text]
serviceConfigRefusals installed = do
  platformFolder <- platformSystemConfDir
  locations <- configLocationsFor platformFolder
  confDir <- serviceEnvironmentVariable (TE.decodeLatin1 nixConfDirVar)
  let served = locations {Config.clConfDir = TE.encodeUtf8 <$> confDir}
  case Config.systemConfigFile served of
    Left why -> pure [why]
    Right Nothing -> pure []
    Right (Just file) -> do
      let readers = checkedReaders ForInstall (Just installed)
          defaultFile = fromRight Nothing (Config.systemConfigFile locations {Config.clConfDir = Nothing})
          systemReader path
            | Just file == defaultFile = unrefused <$> Config.readSystemFile readers path
            | otherwise = Config.readSystemFile readers path
      Config.checkedRefusals <$> Config.checkedSystemSources readers {Config.readSystemFile = systemReader} file
  where
    unrefused checked = case checked of
      Config.CheckedRefused _ -> Config.CheckedUnread Config.ConfigFileUnreadable
      _ -> checked

-- | @daemon uninstall@.  On Linux and macOS it removes the daemon of an install for
-- every user ("Nix.Cli.Daemon.Uninstall"); on Windows it is
-- 'serviceUninstallCommand'.
daemonUninstallCommand :: Maybe Word32 -> Changes -> CliOpts -> IO ()
daemonUninstallCommand owner changes opts = case posixUninstall of
  Just uninstall
    | isJust (optStore opts) -> failWith "daemon uninstall: --store names a Windows service's store; the store here is /nix/store"
    | otherwise ->
        uninstall owner changes (daemonOutput "uninstall")
          >>= either (failWith . ("daemon uninstall: " <>)) pure
  Nothing
    | isJust owner -> failWith "daemon uninstall: --owner is for Linux and macOS; on Windows the store goes to the account that runs the command"
    | otherwise -> serviceUninstallCommand changes opts

-- | Remove the service, the service that grants a build's container the
-- access to two devices, the entries it made on them, and the build accounts
-- 'serviceInstallCommand' makes, handing its store back to the user who runs
-- this.  The store is the one
-- the service is installed for, or the one @--store@ names, spelled as its
-- volume spells it; @--store@ is the only way to hand back a store whose
-- service is already gone.  The system configuration folder and its
-- @nix.conf@ stay as they are, and it says so where the folder is there.
-- With @--dry-run@ the checks run, so that the command is refused as it
-- would be, and the changes it would make are said and not made.
serviceUninstallCommand :: Changes -> CliOpts -> IO ()
serviceUninstallCommand changes opts = do
  given <- case optStore opts of
    Nothing -> pure Nothing
    Just _ -> Just . unStoreDir <$> daemonStoreDir "daemon uninstall" failWith (const Nothing) opts
  checked <- serviceOutcome "daemon uninstall" (planUninstall given)
  case changes of
    DryRun -> do
      let described = describeUninstall checked
      dryRunReport "uninstall" (describedChanges described) (describedNotes described)
    MakeChanges -> do
      removal <- serviceOutcome "daemon uninstall" (carryOutUninstall checked)
      uninstallReport removal

-- | What an uninstall says it did, and what it left: the system configuration
-- folder, where it is there, and what the removal passed over.
uninstallReport :: Removal -> IO ()
uninstallReport removal = do
  folder <- either (const (pure Nothing)) (fmap Just . OP.decodeFS) =<< platformSystemConfDir
  kept <- keptConfig folder
  toStdout . mapM_ TIO.putStrLn $
    ( case removal of
        NotInstalled nodes accounts _ -> [notInstalled] <> [handedBack nodes | nodes /= 0] <> [accountsRemoved accounts | accounts /= 0]
        Removed nodes accounts _ -> ["Removed the service " <> serviceName <> ".", handedBack nodes] <> [accountsRemoved accounts | accounts /= 0]
    )
      <> kept
  reportWarnings (removalLeft removal)
  where
    removalLeft = \case
      NotInstalled _ _ left -> left
      Removed _ _ left -> left
    notInstalled = "The service " <> serviceName <> " is not installed."
    handedBack nodes = T.pack (show nodes) <> " entries of the store were handed back to you."
    accountsRemoved accounts = "Removed " <> T.pack (show accounts) <> " build accounts."
    -- What the uninstall leaves of the system configuration: the folder
    -- where it is there, and the nix.conf in it where that is too.
    keptConfig folder = do
      present <- filterM doesDirectoryExist (maybeToList folder)
      traverse (\dir -> configKept dir <$> doesFileExist (dir </> configFileName)) present
    configKept dir hasFile
      | hasFile = "Left the system configuration folder " <> T.pack dir <> " and the nix.conf in it as they are."
      | otherwise = "Left the system configuration folder " <> T.pack dir <> " as it is."

-- | The result of a command that changes the machine's services, which
-- refuses with a message or fails with an I\/O error: either is the
-- command's failure, said after the command's name.
serviceOutcome :: T.Text -> IO (Either T.Text a) -> IO a
serviceOutcome command action =
  try action >>= \case
    Left failure -> failWith (command <> ": " <> ioFailureMessage failure)
    Right (Left refusal) -> failWith (command <> ": " <> refusal)
    Right (Right result) -> pure result

-- | Refuse to run the daemon, as 'failWith' does in a console: the message
-- on stderr and exit status 1.  A service has no stderr, so the message
-- goes to its logger, the event log, before the exit that ends the
-- service with a code ('withServiceHost').
refuseDaemon :: ServiceHost -> Logger -> T.Text -> IO a
refuseDaemon host logger message = case host of
  InConsole -> failWith message
  AsService -> logTextAt logger LevelError message >> exitWithStatus ordinaryFailureStatus

-- | Stop a daemon that runs as the service when its own executable, or a
-- directory on the way to it, is one an account other than administrators
-- can change, which is the check 'serviceInstallCommand' made when it
-- registered the service: a path changed since, a service registered by
-- other means, or a copy of nova-nix elsewhere is not what the service is
-- trusted to run.  The refusal goes to the event log and the service stops
-- with 'untrustedExecutableStatus'.  A check that cannot be made is a
-- refusal too.
verifyOwnExecutable :: Logger -> IO ()
verifyOwnExecutable logger =
  try (getExecutablePath >>= checkServiceBinary) >>= \case
    Right (Right _) -> pure ()
    Right (Left refusal) -> stop (T.pack refusal)
    Left failure -> stop ("its own executable could not be checked: " <> ioFailureMessage failure)
  where
    stop :: T.Text -> IO a
    stop message = logTextAt logger LevelError ("daemon: " <> message) >> exitWithStatus untrustedExecutableStatus

-- | Stop a daemon because the system @nix.conf@, a file that file includes,
-- or a folder on the way to one is one an account other than administrators
-- can change, which would make the settings it obeys that account's, or
-- because it could not be checked, as 'loadNixConfig' says.  The refusal goes to the logger, the
-- event log for the service and stderr in a console, and the process stops
-- with 'untrustedConfigStatus'.
refuseConfig :: Logger -> T.Text -> IO a
refuseConfig logger refusal = logTextAt logger LevelError ("daemon: " <> refusal) >> exitWithStatus untrustedConfigStatus

-- | The statuses a service ends with when what it trusts cannot be: the
-- service-specific codes the Service Control Manager shows, the executable
-- first and the system @nix.conf@ second.  Neither is a status a build
-- reports (1 and 100 to 104), so the code says which refusal ended the
-- service.
untrustedExecutableStatus, untrustedConfigStatus :: Int
untrustedExecutableStatus = 3
untrustedConfigStatus = 4

-- | How much the daemon tells a client that has not set its own
-- verbosity: upstream's default, the info level.
daemonVerbosity :: Verbosity
daemonVerbosity = Verbosity 3

-- ---------------------------------------------------------------------------
-- Profile commands
-- ---------------------------------------------------------------------------

-- | The profile a profile command works on.  The default profile is
-- resolved first, its directory and its link made when they are missing,
-- whether or not @--profile@ names another, as upstream's
-- @MixDefaultProfile@ resolves it (command.cc); a profile @--profile@ names
-- is made absolute without reading a link (@MixProfile::updateProfile@ in
-- command.cc).
chosenProfile :: NixConfig -> ProfileSelection -> IO OsPath
chosenProfile config selection = do
  env <- readProfileEnvironment userHome >>= either failError pure
  defaulted <- resolveDefaultProfile (profileLinkPlace config) env >>= either failError pure
  case selection of
    DefaultProfile -> pure defaulted
    ProfileAt raw -> do
      bytes <- commandLineBytes "--profile" raw
      path <- maybe (failError "--profile is not valid UTF-8, so it names no Windows path") pure (hostPathFromBytes bytes)
      cwd <- OsDir.getCurrentDirectory
      pure (absolutePath cwd path)

-- | Add a package to a profile: the store path a file argument leads to,
-- or the target's derivation, built for the outputs it installs.  A flake's
-- package is recorded with where it is from ('installedOrigin'), and is named
-- after that, and any other after its paths.  Its priority is the one
-- @--priority@ gives, or else the one it asks for itself.  A store
-- directory upstream Nix's database also manages is refused before
-- anything is evaluated, as a build refuses one, when the store is opened
-- directly.
profileAddCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ReadTarget -> ProfileSelection -> Maybe String -> IO ()
profileAddCommand configured opts chosen openings dataDir given selection priorityArg = do
  refuseUpstreamManaged "profile add" chosen
  priority <- traverse priorityValue priorityArg
  profile <- chosenProfile configured selection
  -- The profile's store and its manifest are checked before anything is
  -- evaluated, as upstream reads the manifest before it builds
  -- (CmdProfileAdd::run in profile.cc), so another store's profile,
  -- nix-env's, or a manifest that cannot be read is refused before a build.
  -- Each attempt at the change checks them again.
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  readManifest profile >>= either (failProfile storeDir) (const (pure ()))
  (config, store, target) <- settleTarget configured opts chosen openings dataDir given
  logger <- cliLogger
  outcome <- withCommandStore store config opts (buildConfigFor config opts openings) $ \ops -> do
    added <- addedPaths config opts storeDir dataDir ops target
    let element = Element (adPaths added) Active (fromMaybe defaultPriority (priority <|> adPriority added)) (adSource added)
    name <- either (failError . (("the flake reference of '" <> targetName target <> "' gives no name: ") <>)) pure (addedElementName element)
    let adding manifest
          -- A target that names nothing to install adds no element, as
          -- upstream skips an installable that built nothing.
          | Set.null (adPaths added) = pure Unchanged
          | holdsAlready name element manifest = Unchanged <$ logWarning logger ("'" <> name <> "' is already added")
          | otherwise = pure (Changed (addElement name element manifest))
    updateProfile logger ops storeDir profile adding
  either (failProfile storeDir) (const (pure ())) outcome
  where
    storeDir = commandStoreDir chosen

-- | A @--priority@ value: an int, with an optional sign, as upstream reads
-- one (@string2IntWithUnitPrefix@ in util.hh), refused in its words
-- otherwise.  Upstream also takes a binary unit suffix and narrows a 64-bit
-- value into an int; neither is taken here.
priorityValue :: String -> IO Int
priorityValue raw = maybe (failError ("'" <> T.pack raw <> "' is not an integer")) pure parsed
  where
    parsed = do
      value <- case raw of
        '-' : digits -> negate <$> decimal digits
        '+' : digits -> decimal digits
        digits -> decimal digits
      if value >= toInteger (minBound :: Int32) && value <= toInteger (maxBound :: Int32) then Just (fromInteger value) else Nothing
    decimal digits
      | not (null digits), all isDigit digits = readMaybe digits
      | otherwise = Nothing

-- | What @profile add@ adds.
data Added = Added
  { adPaths :: !(Set.Set StorePath),
    -- | The flake the element is from, when it is from one.
    adSource :: !(Maybe FlakeSource),
    -- | The priority the package itself asks for.
    adPriority :: !(Maybe Int)
  }

-- | What @profile add@ adds: the store path a file argument leads to, in
-- itself or through its links, when no attribute is selected, which must be
-- valid; otherwise what the target names as upstream's installables read it
-- ('builtOutputs').
addedPaths :: NixConfig -> CliOpts -> StoreDir -> FilePath -> StoreOps IO -> ReadTarget -> IO Added
addedPaths config opts storeDir dataDir ops target = do
  inStore <- traverse (storePathLedTo storeDir) (targetPath target)
  case join inStore of
    Just path -> Added (Set.singleton path) Nothing Nothing <$ requireValid storeDir ops (Set.singleton path)
    Nothing -> builtOutputs config opts storeDir dataDir ops target

-- | Refuse a path the store does not hold as valid, as upstream's
-- realisation of a path does.
requireValid :: StoreDir -> StoreOps IO -> Set.Set StorePath -> IO ()
requireValid storeDir ops paths = do
  held <- sqValidPaths (soQueries ops) paths
  forM_ (Set.toAscList (paths `Set.difference` held)) $ \path ->
    failError ("path '" <> T.pack (storePathToFilePath storeDir path) <> "' is not valid")

-- | Evaluate the target as upstream's installables read one and build what
-- it names, as @build@ evaluates and builds, and give the paths: a store
-- path a path or a string names, which must be valid once what evaluation
-- made is added, and the outputs each derivation installs
-- ('installedOutputs'), the derivations grouped by their @.drv@ paths.
builtOutputs :: NixConfig -> CliOpts -> StoreDir -> FilePath -> StoreOps IO -> ReadTarget -> IO Added
builtOutputs config opts storeDir dataDir ops target = do
  (named, built, origin, evalObjects) <-
    evalTargetInstallable config opts storeDir (ReadWriteSession ops) dataDir target $ \st installed -> do
      (named, built) <- installedBuilds st (targetName target) installed
      origin <- evalOrExit st (installedOrigin installed)
      (,,,) named built origin <$> sessionObjects st
  paths <- traverse (\(_, drv, outputs) -> traverse (namedOutputPath drv) (Set.toList outputs)) built
  outcome <- runExceptT $ do
    ExceptT (first AddRefused <$> soAddEvalObjects ops evalObjects)
    unless (null built) $
      ExceptT (first BuildStopped <$> soBuild ops [(drvSP, outputs) | (drvSP, _, outputs) <- built])
  either reportStop pure outcome
  requireValid storeDir ops named
  pure (Added (named `Set.union` Set.fromList (concat paths)) (ogSource <$> origin) (origin >>= ogPriority))

-- | Take packages off a profile, as the matchers select them.  A store
-- directory upstream Nix's database also manages is refused first, when
-- the store is opened directly.
profileRemoveCommand :: NixConfig -> CliOpts -> CommandStore -> ProfileSelection -> RemoveSelection -> IO ()
profileRemoveCommand config opts store selection removals = do
  refuseUpstreamManaged "profile remove" store
  selector <- case removals of
    RemoveAll -> pure SelectAll
    RemoveSome matchers -> SelectSome <$> traverse (removalMatcher storeDir) matchers
  profile <- chosenProfile config selection
  logger <- cliLogger
  -- A removal asks no cache, so its configuration names none and the
  -- scope its runs would open them in is moot.
  outcome <- withCommandStore store config opts (pure . defaultBuildConfig) $ \ops -> updateProfile logger ops storeDir profile (removing selector)
  either (failProfile storeDir) (const (pure ())) outcome
  where
    storeDir = commandStoreDir store
    warn = TIO.hPutStrLn stderr . ("warning: " <>)
    -- Upstream's lines (CmdProfileRemove::run in profile.cc): each element
    -- taken off, then the counts.
    removing selector manifest@(Manifest elements) = do
      let Selection names warnings = selectElements selector manifest
      mapM_ warn warnings
      if Set.null names
        then Unchanged <$ warn "No packages to remove. Use 'nova-nix profile list' to see the current profile."
        else do
          let kept = Map.withoutKeys elements names
          mapM_ (\element -> TIO.hPutStrLn stderr ("removing '" <> elementIdentifier element <> "'")) (Map.restrictKeys elements names)
          TIO.hPutStrLn stderr ("removed " <> T.pack (show (Map.size elements - Map.size kept)) <> " packages, kept " <> T.pack (show (Map.size kept)) <> " packages")
          pure (Changed (Manifest kept))

-- | What a @profile remove@ selector matches (the @MixProfileElementMatchers@
-- constructor in profile.cc): a number is refused, as upstream refuses an
-- index, in words of nova-nix's own, since upstream's say it no longer takes
-- one, which describes upstream's history and not nova-nix's; a store path,
-- in the canonical spelling or the store's own, selects the elements holding
-- it; any other word, the element of that name.  A pattern that does not
-- compile is refused before the profile is read.
removalMatcher :: StoreDir -> RemoveMatcher -> IO Matcher
removalMatcher storeDir removal = case removal of
  RemoveRegex raw -> do
    regex <- argumentText "--regex" raw
    maybe (failError ("invalid regular expression '" <> regex <> "'")) pure (regexMatcher regex)
  RemoveNamed raw -> do
    named <- argumentText "NAME" raw
    case indexNumber raw of
      Just index -> failError ("'nova-nix profile' does not support indices ('" <> T.pack (show index) <> "')")
      Nothing -> pure (maybe (MatchName named) MatchStorePath (parseStorePath storeDir named <|> parseStorePath defaultStoreDir named))
  where
    -- Upstream's string2Int<size_t>: digits after an optional '+', within
    -- 64 bits (util.cc).
    indexNumber arg = do
      value <- case arg of
        '+' : digits -> decimal digits
        digits -> decimal digits
      if value <= toInteger (maxBound :: Word64) then Just value else Nothing
    decimal :: String -> Maybe Integer
    decimal digits
      | not (null digits), all isDigit digits = readMaybe digits
      | otherwise = Nothing

-- | Print a new secret key with the given name, and no line feed after it,
-- as @nix key generate-secret@ prints one ("Nix.Key").
keyGenerateSecretCommand :: String -> IO ()
keyGenerateSecretCommand keyName = do
  name <- commandLineBytes "--key-name" keyName
  secretKey <- generateSecretKey name
  printBytes (renderSecretKey secretKey)

-- | Read a secret key from stdin, every byte as it arrives, and print its
-- public key with no line feed after it, as @nix key
-- convert-secret-to-public@ does.  A key that does not read is refused in
-- upstream's words, with status 1.
keyConvertSecretToPublicCommand :: IO ()
keyConvertSecretToPublicCommand = do
  hSetBinaryMode stdin True
  spelled <- BS.hGetContents stdin
  case parseSecretKey spelled of
    Left refusal -> do
      BS.hPut stderr (keyRefusalMessage refusal <> "\n")
      exitWith (ExitFailure 1)
    Right secretKey -> printBytes (renderPublicKey secretKey)

-- | Print what a profile holds: upstream's lines, or with @--json@ its
-- manifest, as 'printJson' prints it.
profileListCommand :: NixConfig -> StoreDir -> ProfileSelection -> ListFormat -> IO ()
profileListCommand config storeDir selection format = do
  profile <- chosenProfile config selection
  -- Upstream lists a profile of any store; here its paths would be
  -- printed under this store's spelling, naming paths it does not hold.
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  manifest <- readManifest profile >>= either (failProfile storeDir) pure
  case format of
    ListJson layout -> printJson layout (manifestJson manifest)
    ListText -> do
      styling <- stdoutStyling
      toStdout (mapM_ TIO.putStrLn (listLines styling storeDir manifest))

-- | Print each generation of a profile and what changed in it from the
-- one listed before it, as upstream's @profile history@ does.  A
-- generation's lines are printed once its manifest is read, so one that
-- cannot be read stops the command after the lines of those before it.
profileHistoryCommand :: NixConfig -> StoreDir -> ProfileSelection -> IO ()
profileHistoryCommand config storeDir selection = do
  profile <- chosenProfile config selection
  -- Upstream reads the generations of a profile of any store; here they
  -- would be read against a store that does not hold them, as for list.
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  (dated, current) <- findGenerations profile >>= either (failProfile storeDir) pure
  styling <- stdoutStyling
  let printGeneration previous entry = do
        let generation = datedGeneration entry
        manifest <- readManifest (generationPath generation) >>= either (failProfile storeDir) pure
        toStdout (mapM_ TIO.putStrLn (historyLines styling current previous entry manifest))
        pure (Just (generationNumber generation, manifest))
  foldM_ printGeneration Nothing dated

-- | One generation's lines in a profile's history, as upstream prints
-- them: a blank line when a generation was listed before it,
-- @Version N (DATE)@, the date in UTC, then @ <- M@ for that earlier
-- generation and a colon, the number in green for the current generation
-- and in bold for the others, then what changed from the earlier
-- generation's manifest, or from none, each line indented by two spaces.
historyLines :: Styling -> Maybe GenerationNumber -> Maybe (GenerationNumber, Manifest) -> DatedGeneration -> Manifest -> [T.Text]
historyLines styling current previous (DatedGeneration (Generation number _) made) manifest =
  [T.empty | isJust previous]
    ++ ["Version " <> style styling numberStyle <> generationText number <> style styling ansiNormal <> " (" <> generationDate made <> ")" <> maybe T.empty ((" <- " <>) . generationText . fst) previous <> ":"]
    ++ map (indent <>) (if null changes then ["No changes."] else map changeLine changes)
  where
    changes = manifestChanges (maybe emptyManifest snd previous) manifest
    numberStyle
      | Just number == current = ansiGreen
      | otherwise = ansiBold
    indent = "  "

-- | A generation's number, as a message shows it.
generationText :: GenerationNumber -> T.Text
generationText (GenerationNumber n) = T.pack (show n)

-- | Switch a profile to the generation before its current one, or to the
-- one the last @--to@ names, as upstream's @profile rollback@ does.  Every
-- @--to@ is read, in order, and the first that does not read is refused, as
-- upstream reads each as it parses its flags; the default profile is
-- resolved first, as upstream resolves it before it parses them.
profileRollbackCommand :: NixConfig -> CliOpts -> CommandStore -> ProfileSelection -> [String] -> Changes -> IO ()
profileRollbackCommand config opts store selection toArgs changes = do
  profile <- chosenProfile config selection
  numbers <- either failError pure (traverse readGenerationNumber toArgs)
  let target = maybe PreviousGeneration GenerationAt (listToMaybe (reverse numbers))
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  logger <- cliLogger
  -- A rollback builds nothing, so its configuration names no cache.
  outcome <- withCommandStore store config opts (pure . defaultBuildConfig) $ \ops -> switchGeneration logger ops profile target changes
  either (failProfile storeDir) pure outcome
  where
    storeDir = commandStoreDir store

-- | Delete a profile's generations but the current one, or with
-- @--older-than@ those made before its cutoff but the newest of them, as
-- upstream's @profile wipe-history@ does.  The cutoff is taken from the
-- clock as the age is read, before the profile's lock is waited for, as
-- upstream takes it.
profileWipeHistoryCommand :: NixConfig -> CliOpts -> CommandStore -> ProfileSelection -> Maybe String -> Changes -> IO ()
profileWipeHistoryCommand config opts store selection olderThan changes = do
  profile <- chosenProfile config selection
  scope <- case olderThan of
    Nothing -> pure WipeEveryOld
    Just age -> do
      days <- either failError pure (parseOlderThan age)
      now <- currentEpochSeconds
      pure (WipeOlderThan (cutoffBefore now days))
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  logger <- cliLogger
  -- A wipe builds nothing, so its configuration names no cache.
  outcome <- withCommandStore store config opts (pure . defaultBuildConfig) $ \ops -> wipeHistory logger ops profile scope changes
  either (failProfile storeDir) pure outcome
  where
    storeDir = commandStoreDir store

-- | What @profile list@ prints, as upstream prints it: for each element
-- its name, in bold, with @(inactive)@, in red, after an inactive one's,
-- its flake's lines for one a flake made, and its paths as the store spells
-- them, with a blank line between elements.  The escapes are written only
-- where stdout takes them ('stdoutStyling'); a name holding an escape of its
-- own keeps it, where upstream takes every escape out of the line.
listLines :: Styling -> StoreDir -> Manifest -> [T.Text]
listLines styling storeDir (Manifest elements) = intercalate [""] (map elementLines (Map.toAscList elements))
  where
    elementLines (name, element) =
      ("Name:               " <> style styling ansiBold <> name <> style styling ansiNormal <> activity (elementActivity element))
        : maybe [] sourceLines (elementSource element)
        ++ ["Store paths:        " <> T.unwords (sort [T.pack (storePathToFilePath storeDir path) | path <- Set.toList (elementPaths element)])]
    activity Active = ""
    activity Inactive = " " <> style styling ansiRed <> "(inactive)" <> style styling ansiNormal
    sourceLines source =
      [ "Flake attribute:    " <> flakeAttribute source,
        "Original flake URL: " <> sourceOriginalUrl source,
        "Locked flake URL:   " <> sourceUrl source
      ]

-- | A profile's failure in words.  A conflict is upstream's, with
-- nova-nix's commands in its hints (the @BuildEnvFileConflictError@ handler
-- of @CmdProfileAdd::run@ in profile.cc).
profileFailureText :: StoreDir -> ProfileFailure -> T.Text
profileFailureText storeDir failure = case failure of
  ProfileIOFailed reason -> reason
  ManifestFailed path manifestError -> manifestErrorText path manifestError
  NixEnvProfile profile -> "profile " <> quotedPath profile <> " was made by nix-env, whose manifest.nix nova-nix does not read"
  ForeignGeneration profile current ->
    "profile "
      <> quotedPath profile
      <> " is in another store: its current generation, "
      <> quotedPath current
      <> ", is not in the store \""
      <> T.pack (unStoreDir storeDir)
      <> "\"; name that store with --store, or another profile with --profile"
  TreeFailed treeFailure -> buildEnvFailureText treeFailure
  TreeConflict (Conflict (ConflictSide existingFile existingName _) (ConflictSide newFile _ newPaths) priority) ->
    T.concat
      [ "An existing package already provides the following file:\n\n  ",
        quotedPath existingFile,
        "\n\nThis is the conflicting file from the new package:\n\n  ",
        quotedPath newFile,
        "\n\nTo remove the existing package:\n\n  nova-nix profile remove ",
        existingName,
        "\n\nThe new package can also be added next to the existing one by assigning a different priority.\nThe conflicting packages have a priority of ",
        T.pack (show priority),
        ".\nTo prioritise the new package:\n\n  nova-nix profile add ",
        T.unwords (Set.toAscList newPaths),
        " --priority ",
        T.pack (show (priority - 1)),
        "\n\nTo prioritise the existing package:\n\n  nova-nix profile add ",
        T.unwords (Set.toAscList newPaths),
        " --priority ",
        T.pack (show (priority + 1)),
        "\n"
      ]
  StoreRefused refusal -> srMessage refusal
  NoSuchGeneration number -> "profile version " <> generationText number <> " does not exist"
  NoOlderGeneration current -> "no profile version older than the current (" <> generationText (fromMaybe (GenerationNumber 0) current) <> ") exists"
  where
    quotedPath path = "\"" <> hostPathText path <> "\""

-- | Fail with a profile's failure as upstream prints an error, under the
-- lines of context it carries ('profileFailureContext').
failProfile :: StoreDir -> ProfileFailure -> IO a
failProfile storeDir failure = failWith (errorReport (profileFailureContext failure) (profileFailureText storeDir failure))

-- | The lines of context a profile's failure is reported under: those a
-- store gave its refusal, and none for any other failure.
profileFailureContext :: ProfileFailure -> [T.Text]
profileFailureContext = \case
  ProfileIOFailed _ -> []
  ManifestFailed _ _ -> []
  NixEnvProfile _ -> []
  ForeignGeneration _ _ -> []
  TreeFailed _ -> []
  TreeConflict _ -> []
  StoreRefused refusal -> srTraces refusal
  NoSuchGeneration _ -> []
  NoOlderGeneration _ -> []

-- | Resolve push roots: every valid non-derivation path with @--all@, otherwise
-- each named path.  Named paths may be full store paths in either store-dir
-- form, or a bare @hash-name@ basename.  A named derivation is refused
-- here, with the rule, rather than by the cache's 400 after its NAR has
-- already been uploaded.  A source that cannot list its valid paths fails
-- the push with its reason ('pushFailed').
resolvePushRoots :: PushSource -> PushArgs -> IO (Either T.Text [StorePath])
resolvePushRoots source pushArgs
  | paAll pushArgs = first pushFailed . fmap outputPathsOnly <$> psAllValid source
  | otherwise = pure (traverse parseArgPath (paPaths pushArgs) >>= refuseDerivations)
  where
    refuseDerivations roots = case filter isDerivationPath roots of
      [] -> Right roots
      drv : _ -> Left ("push: " <> storePathBasename drv <> " is a derivation; a binary cache serves build outputs, not recipes")
    -- A path may be spelled with the store's directory, which under
    -- --store is not platformStoreDir, so it parses against it first.
    parseArgPath raw =
      let txt = T.pack raw
          attempts =
            [ parseStorePath (psStoreDir source) txt,
              parseStorePath platformStoreDir txt,
              parseStorePath defaultStoreDir txt,
              -- A bare basename passes the same charset gate as every
              -- other spelling: push targets are real store paths.
              parseStorePathBaseName txt
            ]
       in case catMaybes attempts of
            (sp : _) -> Right sp
            [] -> Left ("not a store path: " <> txt)

-- | A push's failure as the command reports it: the reason, led by
-- @push failed:@.
pushFailed :: T.Text -> T.Text
pushFailed = ("push failed: " <>)

-- ---------------------------------------------------------------------------
-- Output formatting
-- ---------------------------------------------------------------------------

-- | With @--strict@, force everything inside the result before it prints,
-- as nix-instantiate does (@processExpr@ in nix-instantiate.cc).  The value
-- itself is what prints: the IO evaluator keeps each forced value in its
-- cell, where the printer reads it, so a set or list the result holds twice
-- is still one set or list, and prints as repeated the second time.  Without
-- @--strict@, an element or attribute never forced prints as upstream's thunk
-- marker.
finalize :: Bool -> NixValue -> EvalIO NixValue
finalize True val = val <$ deepForce val
finalize False val = pure val

-- | What @eval@ prints, made inside the evaluation: the writers of @--raw@,
-- @--xml@ and @--json@ evaluate what they reach, and a path they write is
-- copied to the store as the evaluation's own paths are.
data EvalOutput
  = -- | A value, to print as @nix-instantiate --eval@ prints one
    -- ('printResult').
    PrintedValue !NixValue
  | -- | The bytes a writer made, newline and all, to write as they are.
    WrittenBytes !BS.ByteString
  | -- | The bytes of an XML document that evaluating what it writes failed
    -- to finish, its open elements closed, and the action that raises the
    -- failure, which never returns, as its 'Void' result says.  The bytes
    -- are written, and then the failure ends the command as any
    -- evaluation's does.
    StoppedBytes !BS.ByteString !(EvalIO Void)

-- | The result as the output flags ask it written.  @--strict@ makes the
-- JSON and XML writers force what they reach, in the order they write it,
-- where a plain print forces the whole value first ('finalize'); @--raw@
-- forces only what its coercion needs.
evalOutput :: CliOpts -> ValueOutput -> NixValue -> EvalIO EvalOutput
evalOutput opts valueOutput result = case valueOutput of
  AsRaw -> WrittenBytes <$> resultAsString result
  AsJson -> WrittenBytes <$> resultAsJson forcing result
  AsXml ->
    resultAsXml forcing (optLocations opts) result >>= \case
      XmlComplete bytes -> pure (WrittenBytes bytes)
      XmlStopped bytes raise -> pure (StoppedBytes bytes raise)
  AsPrinted -> PrintedValue <$> finalize (optStrict opts) result
  where
    forcing
      | optStrict opts = ForceValues
      | otherwise = ReadForced

-- | What @eval@ prints of an output of a flake, evaluated in full whatever
-- @--strict@ says, as @nix eval@ evaluates it.  A plain print shows a
-- derivation in it as its path, and a part that fails as its error.
flakeValueOutput :: CliOpts -> ValueOutput -> NixValue -> EvalIO EvalOutput
flakeValueOutput opts valueOutput result = case valueOutput of
  AsPrinted -> WrittenBytes . BL.toStrict . BB.toLazyByteString . (<> BB.char7 '\n') <$> printForced (ForcedCells (attempted . force) (attempted . printedDerivation) withCallFrame) result
  _ -> evalOutput opts {optStrict = True} valueOutput result
  where
    -- A failure is printed in the place of what failed, but for a value with
    -- no end, which ends the print.
    attempted :: EvalIO a -> EvalIO (Either T.Text a)
    attempted = handleEvalFailure (\raise -> failureRaised raise >>= \failure -> if failureMessage failure == maxCallDepthExceeded then raise else pure (Left (failureMessage failure))) . fmap Right
    -- The path of the derivation that a set is, where it is one that has it.
    printedDerivation attrs =
      attrSetLookup "type" attrs >>= traverse force >>= \case
        Just (VStr "derivation" _) ->
          Just <$> (attrSetLookup "drvPath" attrs >>= traverse (fmap (storePathToText defaultStoreDir) . coerceToStorePath . force))
        _ -> pure Nothing

-- | Write an eval result and its newline to stdout as bytes.  A string's
-- payload need not be UTF-8, so nothing on this path decodes or re-encodes
-- it: the handle is put in binary mode, as hPutBuilder asks, and no
-- encoding or newline translation applies.
printResult :: NixValue -> IO ()
printResult val = toStdout $ do
  hSetBinaryMode stdout True
  printed <- printAmbiguous val
  BB.hPutBuilder stdout (printed <> BB.char7 '\n')
