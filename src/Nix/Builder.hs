{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Derivation builder - executes build recipes.
--
-- == The build process
--
-- When Nix needs to build a derivation (cache miss), it:
--
-- 1. Creates a directory for the build under the store's state directory
--    ("Nix.Builder.BuildDir")
-- 2. Sets up the environment ('buildEnvironment'): on Linux and macOS
--    the one upstream gives a builder, and on Windows the derivation's
--    variables over nova-nix's standard ones, with a PATH of the
--    builder's directory, its sibling @usr\/bin@ and the system
--    directories ('buildPath').  A sandboxed build
--    ("Nix.Builder.Sandbox") reaches, of the store, only its input
--    closure, the closure of its @sandbox-paths@, its outputs and its
--    build directory, and the host's network only when it is fixed-output
--    (a macOS one may also ask for local networking); an unsandboxed one
--    reaches the whole filesystem and the network.
-- 3. Runs the derivation's builder with its arguments (for a nixpkgs
--    stdenv, @bash -e@ on scripts that source the stdenv's @setup@)
-- 4. The build script runs @genericBuild@, which calls @unpackPhase@,
--    @patchPhase@, @configurePhase@, @buildPhase@, @installPhase@,
--    @fixupPhase@, etc.
-- 5. Builder writes output to @$out@ (the output store path, or a scratch
--    path for an output already valid; a Linux sandboxed build's is that
--    path beneath its chroot)
-- 6. Nix reads the output's NAR once, for its hash and size and the store
--    paths it references ('Nix.Store.scanReferences')
-- 7. Output is placed in the store and registered (a Linux sandboxed
--    build's moves out of its chroot, any other build's is there already)
--
-- == Checking
--
-- Under 'BuildCheck', upstream's @nix-build --check@, 'buildWithDeps'
-- builds its derivation again beside the valid outputs and compares what
-- comes out with them ('checkDerivation').  That rebuild registers nothing
-- and leaves the outputs as they are, and under 'KeepFailed' keeps the
-- rebuild of an output that differs beside it.  What comes before it adds
-- to the store as any build does: an output that is not valid is
-- substituted first, and the inputs are substituted or built.
--
-- == Build users
--
-- When nova-nix runs as root with build users ('bcBuildUsers'), a spawned
-- builder runs as a member of their group, taken for the build
-- ('asBuilder'), and every process the member has is killed before the
-- build and once its builder ends ('endingBuildUser'), as upstream's
-- are.  An output must belong to the member before it is made root's
-- ("Nix.Builder.BuildUser").  On Windows a process that holds the
-- privileges that start a process as another account, the service among
-- them, builds a spawned builder as a build slot, through the sandbox
-- helper's Windows backend, whatever @sandbox@ says ('placementFor'),
-- unless its own configuration sets @build-users-group@ to nothing, as it
-- may as upstream's root may: the slot's token and lock are handed to the
-- helper once it has started ('runWindowsSandboxedBuild').
--
-- == Outside the sandbox
--
-- On Linux and macOS an unsandboxed builder, a build user's or not, is
-- started and ended as upstream's is: in a session of its own, with
-- @\/dev\/null@ as its standard input and upstream's core limit, and with
-- every process left in its process group killed once its log ends
-- ("Nix.Builder.BuildUser").
--
-- == On Windows
--
-- The key difference is process creation.  Upstream on Linux uses
-- @fork\/exec@ with namespace isolation.  nova-nix spawns builders through
-- "System.Process", which reaches @CreateProcess@ on Windows with no POSIX
-- layer, and runs them as the invoking user, without filesystem or network
-- isolation.
--
-- The builder's process tree runs inside a Win32 job object
-- ('Proc.use_process_jobs'), so the build waits until every process in
-- the tree has exited, and an interrupt terminates the whole job instead
-- of orphaning grandchildren.
module Nix.Builder
  ( -- * Build execution
    BuildResult (..),
    BuildStop (..),
    OutputRefusal (..),
    stopReported,
    stopContext,
    BuilderEnding (..),
    StatusReading (..),
    hostStatusReading,
    endingOfStatus,
    exitText,
    endingText,
    buildDerivation,
    checkDerivation,
    buildWithDeps,
    buildRequests,
    buildRequestsEach,
    readDrvFromStore,
    planMissingPaths,
    substitutablePaths,
    realiseWithoutWriting,
    checkStored,
    checkRequests,
    substituteOffered,
    substituteFromCaches,
    ensurePath,

    -- * Build configuration
    BuildConfig (..),
    SlotHost (..),
    slotBuildPlacement,
    SubstitutionAccess (..),
    BuilderAdmission (..),
    BuilderRefusal (..),
    BuilderAction (..),
    defaultBuildConfig,
    tunDevicePath,

    -- * Pure pieces (exported for tests)
    AttrsDelivery (..),
    attrsDelivery,
    BuildPlace (..),
    BuildLayout (..),
    BuilderInvocation (..),
    builderInvocation,
    EnvironmentShape (..),
    hostEnvironment,
    DerivationKind (..),
    buildEnvironment,
    homelessShelter,
    Placement (..),
    homeRefusal,
    homeDirectoryMessage,
    BuilderSpawn (..),
    asExecString,
    buildPath,
    closureUnder,
    execWrapperConfig,
    execWrapperFor,
    spawnFor,
    builderCommandLine,
    slotPlacement,
    trustedAvailability,
    builderActionOf,
    builderRefusalFor,
    rewriteEnv,
    rewritePlaceholders,
    scrubAmbient,
    unionEnvs,
    fetchUrlsFromEnv,
    tryFetchUrlsWith,

    -- * The realisation's effects (exported for tests)
    Realising,
    runRealising,
    realiseEffects,
    BuilderIdentity (..),
    setAsideForHeldNode,
  )
where

import Control.Exception (Handler (..), IOException, bracket, bracket_, catches, displayException, finally, onException, toException, try, uninterruptibleMask_)
import Control.Monad (filterM, guard, join, unless, void, when, (<=<))
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (StateT, gets, modify')
import Data.Bifunctor (bimap, first)
import Data.Bool (bool)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isAscii, isSpace, toLower, toUpper)
import Data.Foldable (for_, traverse_)
import Data.Functor ((<&>))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, sort, uncons)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32, Word64)
import Database.SQLite.Simple (SQLError)
import qualified Network.HTTP.Client as HTTP
import Nix.Builder.BuildDir (BuildEnding (..), FailedBuilds (..), WorkDir (..), buildDirFor, createBuildsDirectory, removeBuildDir, sandboxedBuildDir, withBuildDir, workDirIn)
import Nix.Builder.BuildUser (BuildUser, BuildUsers (NoBuildUsers), ProcessPrivilege (CanStartAsAccount), SlotEnd (..), buGid, buUid, buildUserContainer, buildUserSid, buildUserSlot, endSlotLogon, fixedOutputUsers, giveBuildDirToBuildUser, giveToBuildUser, handOverSlot, invokingUserIds, killBuildUser, openStoreToBuildUsers, processPrivilege, quarantineSlot, runAsBuildUser, runAsInvoker, signalDescription, withBuildUser, worldWritableAncestor, worldWritableMessage)
import Nix.Builder.Buildenv (buildenvLabel, builtinBuildenvBuilder, runBuiltinBuildenv)
import Nix.Builder.Devices (ensureDevices)
import Nix.Builder.Fetchzip (attrIsTrue, builtinFetchzipBuilder, rootFor, rootedTree, unpackFailure)
import Nix.Builder.Job (awaitBuilderExit, dieOnUnhandledException, endJob, reapJob, withJobEnd)
import Nix.Builder.Log (BuilderEnd (..), ClocksStart (..), childErrorStatus, defaultLogLines, errorOutput, execFailureOutput, logOutput, messageArgument, openLogPipe, streamBuildLog, withLogTail)
import Nix.Builder.LogonSession (slotWaitsMessage)
import Nix.Builder.Protection (NewPrivileges (..), Protections (..), SyscallFilter (..), hostPersonalityFor)
import Nix.Builder.Sandbox (BuilderIds (..), BuilderKind (..), ClientTrust (..), DarwinOptions (..), DarwinPathInputs (..), DarwinPaths (..), DarwinPlan (..), DarwinProfile (..), DarwinStage (..), HelperOutcome (..), HostIpv6 (..), Network (..), NetworkNamespace (..), PastaHost (..), PathPresence (..), PlanInputs (..), SandboxBackend (..), SandboxConfig (..), SandboxFallback (..), SandboxPath (..), SandboxSetup, SandboxUse (..), SetupStage (..), SlotContainment (..), TunDevice (..), Unavailability (..), WindowsPlan (..), backendFallback, buildNetwork, chrootSkeleton, darwinOptions, darwinParameters, darwinPathsInSandbox, darwinProfile, darwinSetupFailureMessage, darwinStageName, defaultSandboxConfig, helperOutcome, hostSandboxBackend, networkNamespace, renderDarwinPlan, renderPlan, renderWindowsPlan, resolvConfPath, rootRefusal, sandboxPlan, sandboxUse, setupEndedMessage, setupFailureMessage, setupStageName, slotBuildRefusal, slotContainment, slotSandboxUse, stopsBuilder, unavailableMessage, windowsHelperOutcome)
import Nix.Builder.Sandbox.Spawn (HelperRun (..), bytesFilePath, filePathBytes, processIsRoot, profileFilters, resolvedPath, runHelperWith, sandboxAvailability, sealChroot, warnFallback, withChroot)
import Nix.Builder.Timeout (BuildTimeouts, BuilderExit (..), TimedOut, noTimeouts, timedOutMessage)
import Nix.Builder.Unpack (UnpackLimits (..), builtinUnpackBuilder, defaultUnpackLimits, runBuiltinUnpack, unpackLabel)
import Nix.Daemon.Protocol (ContentAddress, ContentAddressMethod (..), contentAddressFromParts)
import Nix.DependencyGraph (DepGraph (..), DepNode (..), TopoResult (..), buildDepGraph, buildDepGraphFrom, topoSort)
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform, currentPlatform, extraPlatforms, fixedOutput, plainMachine, platformToText, readStoredDerivation)
import Nix.Derivation.StructuredAttrs (decodeStructuredAttrs, renderAttrsJson, renderAttrsShell, stringsAttr, structuredAttrsKey, withOutputPlaceholders)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.ErrorText (errorPrefix)
import Nix.ExperimentalFeature (FeatureSet, featureEnabled, nixCommandFeature, noFeatures)
import Nix.Fetch.Archive (Allowance (..), FetchFailure (..), unpackDirectory)
import Nix.Fetch.Tree (Blob, Tree, withTreeNarSource)
import Nix.Hash (FileIngestionMethod (..), IncrementalHash, hashFinalizeBytes, hashInitWithAlgo, hashPlaceholder, hashUpdateChunk, hexToBytes, makeStorePath, sha256Digest)
import Nix.Http (AttemptFailure (..), RetryEffects, TransferPolicy (..), attemptFailureMessage, catchSync, defaultTransferPolicy, downloadUrlWith, exceptionMessage, ioRetryEffects, retryTransient)
import Nix.Key (signingKeys)
import Nix.Logger (ActivityStart (..), BuildLogDisplay (..), Level (LevelError), Logger (logAt, logBuildDisplay, logBuilderRuns), indentedUnder, localStoreUrl, logError, logMessage, logWarning, logWarningInfo, withActivity, withBuildActivity)
import Nix.Push (narHashMatches)
import Nix.Realise (BuildFault (..), BuildMode (..), CheckVerdict (..), ClosureOutcome (..), DifferingRebuild (..), EnsureFailure (..), FailedBuild (..), Fallback (..), FetchOutcome (..), LogCommand (..), MissingEffects (..), MissingPaths, Offer (..), OutputSelection (..), PathEnsured (..), RealiseEffects (..), RealiseFailure, RealiseSettings (..), Realised (..), RequestOutcome (..), SubstEffects (..), SubstitutesSetting (..), Undelivered (..), Wanted (..), buildLogTailMessage, cannotBuildMessage, checkedOutputPath, dependencyFailedMessage, faultStatus, noOutputsMessage, noWriteAccessMessage, ordinaryFailureStatus, planMissing, realise, realiseEach, realiseFailureMessage, realiseFailureStatus, realiseRequests, refusedBuildMessage, requestOutcomeLog, requestsFailureLog, requestsFailureMessage, requestsFailureStatus, substituteClosure)
import Nix.Realise.Ahead (Attempt (..), fetchAhead, fetchesOf)
import Nix.ReferenceOrder (ReferenceCycle (..), orderByReferences)
import Nix.Store (ArchiveEnd (..), AutoOptimise (..), CaseSensitivity, NarStreamFailure (..), PathInfo (..), PathRegistration (..), RegistrationTime (..), Store (..), Ultimate (..), UpstreamHazard (..), abortNarUnpack, canonicalizeMetadata, closeStoreDB, finishNarUnpack, freshCopyPath, isValid, moveCanonical, narParseRefusal, newNarUnpackSink, openStoreDB, queryPathInfo, queryReferences, registerPaths, registrationOf, releasePathLock, replaceWithCopy, replaceWithPrivateCopy, rewriteBytes, rewriteStoreHashes, scanReferences, signRegistration, sinkNarStream, tryAcquirePathLock, upstreamManagedRefusal, volumeCaseHack, withNewTreeFile, withPathLock)
import Nix.Store.Access (Sid, checkServiceBinary)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Inputs (newInputClosure)
import Nix.Store.Metadata (OutputOwner (..), canonicalizeOutput, isPlainFile, ownedByAnother, writableByOthers)
import Nix.Store.Optimise (notYetValid, optimiseAdded)
import Nix.Store.Path (BadStorePath, StoreDir (..), StorePath (spHash, spName), defaultStoreDir, defaultStoreDirText, parseStorePath, parseStorePathPrefix, storePathToFilePath, storePathToText, unStoreDir)
import Nix.Store.Refusal (StoreRefusal (..))
import Nix.Store.SharedRead (readStoreFile)
import Nix.Store.Symlink (WalkNode (..), classifyWalkNode)
import Nix.Store.Tree (clearTree, openKeptTree, removeTree, writeNewFile)
import Nix.Substituter (CacheConfig (ccUrl), CacheMemo (memoPlanned), OpeningScope (..), PathLocking (..), SubstResult (..), Substitute, fetchSubstituteWith, goneWarning, narStreamFailure, queryEach, queryMassQueryWith, queryNextOfferWith, queryReferencesWith, runQueries, substituteCache, substitutePath, substituteSizes, withXzAttempt)
import qualified NovaCache.Base32 as Nix32
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.Xz as Xz
import System.Directory (createDirectoryIfMissing, findExecutable, makeAbsolute)
import qualified System.Environment
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, isPathSeparator, takeDirectory, takeFileName, (</>))
import qualified System.FilePath.Windows as WindowsPath
import qualified System.IO
import qualified System.Info
import qualified System.OsPath as OP
import qualified System.Process as Proc

-- ---------------------------------------------------------------------------
-- Named constants
-- ---------------------------------------------------------------------------

-- | Environment variable for the build top directory.
envNixBuildTop :: Text
envNixBuildTop = "NIX_BUILD_TOP"

-- | The four temp-directory names, every one pointed at the build
-- directory, matching upstream's single assignment of all four.  Tools
-- disagree about which one they read (POSIX tools take @TMPDIR@, msys
-- reads @TMPDIR@ and @TMP@, native Windows tools take @TMP@ then
-- @TEMP@), and a scrubbed environment that repoints only one leaves
-- the others to fall back to a directory the build cannot own - on
-- Windows, GetTempPath bottoms out at the Windows directory itself.
envTmpDir, envTempDir, envTmp, envTemp :: Text
envTmpDir = "TMPDIR"
envTempDir = "TEMPDIR"
envTmp = "TMP"
envTemp = "TEMP"

-- | Environment variable for the Nix store path.
envNixStore :: Text
envNixStore = "NIX_STORE"

-- | Environment variable for the cores a builder may use ('bcCores').
envNixBuildCores :: Text
envNixBuildCores = "NIX_BUILD_CORES"

-- | The variable naming the directory a program looks in for its own
-- settings, and the one that does so on Windows.
envHome, envUserProfile :: Text
envHome = "HOME"
envUserProfile = "USERPROFILE"

-- | The home directory a Linux or macOS build is told of.  It names no
-- directory there is, so a program that reads its settings from @HOME@, as
-- @wget@ reads @.wgetrc@, finds none, where with @HOME@ unset it would ask
-- the system's user database for a home directory and read the settings of
-- whoever runs the build.  A build that sees the host's own filesystem is
-- refused while the path exists ('homeRefusal').
homelessShelter :: FilePath
homelessShelter = "/homeless-shelter"

-- | The variable naming a Linux or macOS builder's working directory, as
-- it sees it, which is told to it so that a program in a chroot, one built
-- with dietlibc for instance, need not find the directory by looking for
-- its inode in @..@, which lists the inode of the mount point instead.
envPwd :: Text
envPwd = "PWD"

-- | What a fixed-output build is told, in this variable, so that a fetcher
-- may skip checking the output: the hash is checked once the build ends.
envNixOutputChecked, nixOutputCheckedValue :: Text
envNixOutputChecked = "NIX_OUTPUT_CHECKED"
nixOutputCheckedValue = "1"

-- | The descriptor a Linux or macOS builder is told to write structured
-- log messages to, which is its standard error, and the variable that
-- says so.
envNixLogFd, nixLogFdValue :: Text
envNixLogFd = "NIX_LOG_FD"
nixLogFdValue = "2"

-- | The terminal type a Linux or macOS builder is told, which makes tools
-- colour their output, and the variable that says so.
envTerm, termValue :: Text
envTerm = "TERM"
termValue = "xterm-256color"

-- | The variables a Linux or macOS build's environment ends with, which
-- neither the derivation's own variables nor its @impureEnvVars@ change.
closingVariables :: [(Text, Text)]
closingVariables = [(envNixLogFd, nixLogFdValue), (envTerm, termValue)]

-- | Ambient variables a Windows builder may inherit, by uppercase-folded
-- name.  SystemRoot is a hard execution requirement - the CLR's crypto
-- provider fails to load without it (verified live on a clean Windows 11
-- box), while plain Win32 binaries merely tolerate its absence - and
-- SystemDrive and windir are the aliases some tools consult instead of it.
windowsAmbientAllowlist :: [Text]
windowsAmbientAllowlist = [systemRootKey, "SYSTEMDRIVE", "WINDIR"]

-- | The folded name 'scrubAmbient' derives COMSPEC from.
systemRootKey :: Text
systemRootKey = "SYSTEMROOT"

-- | The command interpreter variable, synthesized from SystemRoot rather
-- than inherited: programs shelling out through the C runtime's
-- @system()@ read it from the block.
envComspec :: Text
envComspec = "COMSPEC"

-- | Executable-extension resolution, pinned instead of inherited so name
-- resolution does not drift with host configuration.  cmd.exe's own
-- built-in default when the variable is absent adds @.VBS;.JS;.WS;.MSC@;
-- a build has no business resolving those implicitly.
envPathext, pathextValue :: Text
envPathext = "PATHEXT"
pathextValue = ".COM;.EXE;.BAT;.CMD"

-- | Environment variable for PATH.
envPath :: Text
envPath = "PATH"

-- | A Unix build's @PATH@ unless the derivation sets one: upstream's
-- value, which names no directory there is, so the builder finds no
-- program its derivation does not name, and a shell does not fall back
-- to a search path of its own as it would were @PATH@ unset.
pathNotSet :: Text
pathNotSet = "/path-not-set"

-- | The system's directories a Windows build's @PATH@ ends with, where
-- @cmd.exe@ and the programs a job needs are.
windowsSystemDirs :: [FilePath]
windowsSystemDirs = ["C:\\Windows\\System32", "C:\\Windows"]

-- | The magic builder string for the built-in URL fetcher.  A derivation with
-- this builder is not executed as a process - the Builder downloads its @url@
-- and verifies it against @outputHash@ (see 'runBuiltinFetchurl').
-- Bytes, matching the 'drvBuilder' field it is compared against.
builtinFetchurlBuilder :: BS.ByteString
builtinFetchurlBuilder = "builtin:fetchurl"

-- | What every builtin builder's name starts with, which is how upstream
-- tells a builtin from a program.
builtinPrefix :: BS.ByteString
builtinPrefix = "builtin:"

-- | The fetching builtins' names as the messages that report on them
-- spell them.
fetchurlLabel, fetchzipLabel :: Text
fetchurlLabel = TE.decodeLatin1 builtinFetchurlBuilder
fetchzipLabel = TE.decodeLatin1 builtinFetchzipBuilder

-- | The directory of a @builtin:fetchzip@ build's directory that holds the
-- downloaded archive and the files unpacked from it, and the name of the
-- archive in it.  The unpacked files are named by number, so a name that is
-- no number does not clash with one.
fetchzipScratchName, fetchzipArchiveName :: FilePath
fetchzipScratchName = "unpacked"
fetchzipArchiveName = "archive"

-- | Derivation environment keys read by @builtin:fetchurl@.
envUrl, envUrls, envOut, envUnpack, envExecutable :: Text
envUrl = "url"
envUrls = "urls"
envOut = "out"
envUnpack = "unpack"
envExecutable = "executable"

-- | The URL suffix that marks the NAR @builtin:fetchurl@ restores as
-- xz-compressed (@builtinFetchurl@ in fetchurl.cc).
xzUrlSuffix :: Text
xzUrlSuffix = ".xz"

-- | Environment variable for the reproducible-builds.org build timestamp.
envSourceDateEpoch :: Text
envSourceDateEpoch = "SOURCE_DATE_EPOCH"

-- | The derivation attribute naming ambient variables a fixed-output
-- build may read, upstream's carve-out for fetchers that need proxies.
envImpureEnvVars :: Text
envImpureEnvVars = "impureEnvVars"

-- | The variables naming a structured derivation's two attribute files.
envNixAttrsJsonFile, envNixAttrsShFile :: Text
envNixAttrsJsonFile = "NIX_ATTRS_JSON_FILE"
envNixAttrsShFile = "NIX_ATTRS_SH_FILE"

-- | Where in the build directory a structured derivation's attributes
-- land, under upstream's names.
attrsJsonFileName, attrsShellFileName :: FilePath
attrsJsonFileName = ".attrs.json"
attrsShellFileName = ".attrs.sh"

-- | The attribute listing the attributes a derivation passes as files.
envPassAsFile :: Text
envPassAsFile = "passAsFile"

-- | What upstream adds to an attribute's name to name the variable holding
-- the path of its file, and what it puts before the hash of that name to
-- name the file.
passedFileVarSuffix, passedFilePrefix :: Text
passedFileVarSuffix = "Path"
passedFilePrefix = ".attr-"

-- | The bytes upstream's @tokenizeString@ splits a list attribute at by
-- default (@src\/libutil\/util.hh@ at 2.24.9).  Not 'isSpace': a form feed,
-- a vertical tab or a non-ASCII space does not separate there.
tokenSeparators :: BS.ByteString
tokenSeparators = " \t\n\r"

-- | The fixed build timestamp a Windows builder is given: 1980-01-01 UTC.
-- Determinism-aware tools (binutils @ld@ writes it into the PE header
-- instead of the wall clock; gcc uses it for @__DATE__@\/@__TIME__@)
-- produce identical output across builds.  1980 rather than 0 because
-- zip timestamps cannot represent dates before 1980 - the same value
-- nixpkgs' stdenv uses.  A derivation env may override it.  A Linux or
-- macOS builder is given none, as upstream gives none: the stdenv of a
-- build there sets its own.
sourceDateEpochValue :: Text
sourceDateEpochValue = "315532800"

-- ---------------------------------------------------------------------------
-- Configuration
-- ---------------------------------------------------------------------------

-- | Configuration for the build environment.
data BuildConfig = BuildConfig
  { -- | Store directory: where outputs go, and under whose state
    -- directory a build runs ("Nix.Builder.BuildDir").
    bcStoreDir :: !StoreDir,
    -- | Binary caches to try before building (checked in priority order).
    bcCaches :: ![CacheConfig],
    -- | What a failed substitute leads to: upstream's @fallback@.
    bcFallback :: !Fallback,
    -- | Whether a derivation's outputs may be substituted, and whether
    -- its @allowSubstitutes@ attribute is heeded: upstream's @substitute@
    -- and @always-allow-substitutes@.
    bcSubstitutes :: !SubstitutesSetting,
    -- | Whether a substitute may be fetched and written to the store.
    bcSubstitution :: !SubstitutionAccess,
    -- | How many paths a run fetches at once at most, where 0 counts as 1:
    -- upstream's @max-substitution-jobs@ ("Nix.Realise.Ahead").
    bcSubstitutionJobs :: !Word32,
    -- | What 'buildWithDeps' does with the derivation it is given:
    -- upstream's build mode, which @nix-build --check@ sets.  Nothing
    -- else reads it, and 'buildDerivation' never checks.
    bcMode :: !BuildMode,
    -- | What a builder's @NIX_BUILD_CORES@ says, passed on as it is: the
    -- count upstream's @cores@ gives once a 0 has become the machine's
    -- default, which settings do when they make this configuration.  Where
    -- a derivation's attributes reach the environment, which they do not
    -- under @__structuredAttrs@, an attribute of that name wins, as
    -- upstream sets the variable before it copies the derivation's
    -- environment.
    bcCores :: !Word32,
    -- | Extraction budget for @builtin:unpack@ builds.
    bcUnpackLimits :: !UnpackLimits,
    -- | How a download is tried and when it gives up waiting: each URL
    -- of a @builtin:fetchurl@ before the next is tried, and each narinfo
    -- and NAR the substituter requests, as upstream's file transfer
    -- settings govern every transfer.
    bcTransferPolicy :: !TransferPolicy,
    -- | Upstream's @extra-platforms@: the systems besides its own whose
    -- builders this machine executes directly.
    bcExtraPlatforms :: !(Set Platform),
    -- | Launchers for derivations whose @system@ this machine cannot execute
    -- directly, keyed by that system string exactly as
    -- 'Nix.Derivation.platformToText' spells it (@x86_64-windows@ -> a wine
    -- binary). Prepended to the builder at the spawn boundary only, so the
    -- derivation itself - and its store paths - stay identical to a native
    -- build's. A foreign system with no entry here is refused rather than
    -- spawned natively; see 'execWrapperFor'.
    bcExecWrappers :: !(Map Text FilePath),
    -- | Whether, and how, a spawned builder runs in a sandbox
    -- ("Nix.Builder.Sandbox").
    bcSandbox :: !SandboxConfig,
    -- | Whether a spawned builder's system calls are filtered on Linux,
    -- in a sandbox or out of one ("Nix.Builder.Protection").
    bcSyscallFilter :: !SyscallFilter,
    -- | Whether a spawned builder may gain privileges through an exec on
    -- Linux, in a sandbox or out of one.
    bcNewPrivileges :: !NewPrivileges,
    -- | Whom a spawned builder runs as: a build user, upstream's for a
    -- process that runs as root with @build-users-group@ set, or the user
    -- nova-nix runs as ("Nix.Builder.BuildUser").  A builtin runs in this
    -- process, as that user, whatever it says.
    bcBuildUsers :: !BuildUsers,
    -- | Upstream's @secret-key-files@: the files of the keys that sign each
    -- output a build registers, read once the builder has ended and its
    -- outputs are scanned ('registerOutputs'), and each output a check
    -- finds the same that is not ultimately trusted already, read once it
    -- is found so ('trustChecked').  A file that cannot be read or holds
    -- no key fails the build, or the check, when it is read
    -- ('Nix.Key.signingKeys').
    bcSecretKeyFiles :: ![ByteString],
    -- | What a build that does not succeed leaves, upstream's
    -- @keep-failed@: its directory ("Nix.Builder.BuildDir"), unless its
    -- builder is a builtin, and for a check that found an output
    -- different, the rebuild of that output ('checkDerivation').
    bcFailedBuilds :: !FailedBuilds,
    -- | How many of the last lines of a failed builder's log its report
    -- shows where its logger does not print the log: upstream's
    -- @log-lines@.
    bcLogLines :: !Word64,
    -- | How long a spawned builder may run, and how long it may write
    -- nothing to its log, before it is killed and its build fails as timed
    -- out: upstream's @timeout@ and @max-silent-time@
    -- ("Nix.Builder.Timeout").  A builtin runs in this process, and no
    -- limit stops it.
    bcTimeouts :: !BuildTimeouts,
    -- | The experimental features the configuration enables, which a
    -- @.drv@ read for a build is held to ('readStoredDerivation'): none of
    -- the features a @.drv@ can need (content-addressed and impure outputs,
    -- text and Git hashing, BLAKE3, dynamic derivations) is implemented, so
    -- a @.drv@ that needs one is refused whether the feature is on or off,
    -- and the setting decides what the refusal says.  They also decide the
    -- command a failed build's report names to show the whole log
    -- ('logCommandFor').
    bcExperimentalFeatures :: !FeatureSet,
    -- | How long what opening a cache found lasts: one run, or every run
    -- given the same cell, which a command, and a daemon connection, makes
    -- once and hands to each run it makes, as upstream opens its
    -- substituters once in a process ('OpeningScope').
    bcCacheOpenings :: !OpeningScope,
    -- | Whether a build, or a check, under this configuration may run the
    -- builder of a derivation whose outputs "Nix.Realise" finds neither
    -- valid nor substitutable ('builderRefusalFor').
    bcBuilderAdmission :: !BuilderAdmission,
    -- | Whom the builds are for, which decides how @sandbox = relaxed@ reads
    -- for a build that runs as a Windows build slot ('slotSandboxUse').
    bcClientTrust :: !ClientTrust,
    -- | Whether the store links the files of each path it adds to the
    -- identical files it holds as the path is added, upstream's
    -- @auto-optimise-store@, which the store a command or a daemon's
    -- operation opens takes from it ('Nix.Store.Handle.stAutoOptimise').
    bcAutoOptimise :: !AutoOptimise
  }
  deriving (Eq, Show)

-- | Whether a build under a configuration may run the builder of a
-- derivation, which 'builderActionOf' classifies.  A builtin runs in this
-- process, as the account this process runs as, where upstream runs one in
-- a sandboxed child as a build user, so a builtin that decodes data a
-- client supplies would run that decoding at this process's privilege.
data BuilderAdmission
  = -- | Every builder is run, as upstream runs the builder of each client it
    -- admits.
    BuildersAdmitted
  | -- | A builder that spawns a program, or that decodes data a client
    -- supplies in this process, is refused, for this reason, before
    -- anything is made for it.  A builtin that decodes nothing a client
    -- supplies still runs.
    BuildersRefused !BuilderRefusal
  | -- | A builder that spawns a program is refused, for this reason, before
    -- anything is made for it, as under 'BuildersRefused'; every builtin
    -- runs, since it runs in this process whatever the program would run
    -- as.
    ProgramsRefused !BuilderRefusal
  | -- | A builder that spawns a program runs, as a build slot's account,
    -- and a builtin that decodes data a client supplies in this process is
    -- refused, for this reason, before anything is made for it; a builtin
    -- that decodes nothing a client supplies runs.
    DecodingRefused !BuilderRefusal
  deriving (Eq, Show)

-- | Why a build is refused, and what to do about it, as the two lines that
-- follow the derivation's name in the report of a refused build
-- ('refusedBuildMessage').
data BuilderRefusal = BuilderRefusal
  { brReason :: !Text,
    brHint :: !Text
  }
  deriving (Eq, Show)

-- | Whether a build may substitute what it needs.
data SubstitutionAccess
  = -- | It fetches a substitute from 'bcCaches' and registers what
    -- arrives.
    SubstituteFromCaches
  | -- | It refuses each substitution before any cache is asked, as
    -- upstream's substitution goal refuses one in a read-only evaluation
    -- ('Nix.Realise.noWriteAccessMessage').  An output that may not be
    -- substituted ('bcSubstitutes'), as none may under
    -- @substitute = false@, is still built, as upstream builds one there:
    -- it starts no substitution goal for it, and nothing on its build path
    -- checks for read-only mode (@DerivationGoal::haveDerivation@ in
    -- derivation-goal.cc).
    RefuseSubstitution
  deriving (Eq, Show)

-- | Default build configuration.  A builder is told of one core
-- ('baselineCores'), where upstream's default is the CPU limit of the
-- process's cgroup on Linux, otherwise the machine's count, which takes
-- IO to find ("Nix.Builder.Cores"), and runs unsandboxed
-- ('defaultSandboxConfig'), where upstream sandboxes on Linux, since
-- finding the sandbox's helper takes IO too.  Its extra platforms are
-- those of a machine that runs this program natively and has nothing else
-- upstream's default asks of it ('Nix.Derivation.plainMachine'), since
-- what the machine has takes IO to find.  It builds as the user nova-nix
-- runs as, where upstream builds as a build user for root, since whether
-- this process is root takes IO to find.  It signs nothing, as upstream's
-- @secret-key-files@ names no file by default.  A build that fails
-- keeps nothing, as upstream's @keep-failed@ defaults off.  No limit
-- stops a builder, as none does by upstream's default.  Paths are fetched
-- one at a time, where upstream fetches up to 16 at once.  Each run opens
-- the caches it asks ('OpeningsPerRun'), since a cell to share takes IO to
-- make: this is the configuration of a test or a library caller that makes
-- a single run.  A command or a daemon connection, whose runs share what
-- opening a cache found, takes its configuration from @settingsBuildConfig@
-- ("Nix.Builder.Settings"), which asks for the scope.
defaultBuildConfig :: StoreDir -> BuildConfig
defaultBuildConfig dir =
  BuildConfig
    { bcStoreDir = dir,
      bcCaches = [],
      bcFallback = NoFallback,
      bcSubstitutes = HeedAllowSubstitutes,
      bcSubstitution = SubstituteFromCaches,
      bcSubstitutionJobs = 1,
      bcMode = BuildNormal,
      bcCores = baselineCores,
      bcExtraPlatforms = Set.fromList (extraPlatforms currentPlatform (plainMachine currentPlatform)),
      bcExecWrappers = Map.empty,
      bcUnpackLimits = defaultUnpackLimits,
      bcTransferPolicy = defaultTransferPolicy,
      bcSandbox = defaultSandboxConfig,
      bcSyscallFilter = SyscallsFiltered,
      bcNewPrivileges = NewPrivilegesRefused,
      bcBuildUsers = NoBuildUsers,
      bcSecretKeyFiles = [],
      bcFailedBuilds = RemoveFailed,
      bcLogLines = defaultLogLines,
      bcTimeouts = noTimeouts,
      bcExperimentalFeatures = noFeatures,
      bcCacheOpenings = OpeningsPerRun,
      bcBuilderAdmission = BuildersAdmitted,
      bcClientTrust = TrustedClient,
      bcAutoOptimise = LeavesAdded
    }

-- | The cores 'defaultBuildConfig' tells a builder of: one, which is what
-- nixpkgs' setup.sh takes an unset @NIX_BUILD_CORES@ to mean.
baselineCores :: Word32
baselineCores = 1

-- | Result of a build attempt.
data BuildResult
  = -- | Build succeeded. Output registered at this store path.
    BuildSuccess !StorePath
  | -- | Build failed, with its report and a code: the one the builder ended
    -- with where it ran and failed ('buildDerivation'), and otherwise the
    -- status the failure makes a command exit with ('buildWithDeps',
    -- 'realiseFailureStatus').  The report is bytes, as it may end in lines
    -- the builder wrote ('buildLogTailMessage').
    BuildFailure !ByteString !Int
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Build loop
-- ---------------------------------------------------------------------------

-- | Build a derivation, given its @.drv@ path, which names it in a failure
-- as upstream's do: run its builder and capture output.
--
-- 1. Validate all inputs exist in the store
-- 2. Decide how the builder runs, refusing a sandbox that cannot be had
-- 3. Create the build directory ('withBuildDir')
-- 4. Set up environment from derivation + standard vars
-- 5. Run the builder process, which writes each output at its store path,
--    or at a scratch path for one already valid; a Linux sandboxed build
--    writes them beneath its chroot until they are registered
-- 6. On success: scan the outputs for references and register them,
--    failing on a reference cycle between them ('registerOutputs')
-- 7. On failure: clean up and report error, keeping the build directory
--    under 'KeepFailed' ('failedBuildsFor')
-- 8. Exception safety: synchronous exceptions convert to BuildFailure;
--    asynchronous exceptions propagate ('catchSync') - an interrupt
--    must abort the build, never be reported as a build failure.
--
-- A store upstream Nix's database may also manage fails the build before
-- any of this ("Nix.Store.Upstream").
--
-- The build is an activity of the store's logger from when its builder runs.
buildDerivation :: BuildConfig -> Store -> Derivation -> StorePath -> IO BuildResult
buildDerivation config store drv drvPath =
  either stoppedResult BuildSuccess <$> buildOutputs config store drv drvPath

-- | Why a build stopped short of what it was for.
data BuildStop
  = -- | An error reported bare, with its message and the exit code a
    -- 'BuildFailure' reports: any stop that is not a builder's status, a
    -- builder that could not be started among them ('builderStop').
    BuildStop !Text !Int
  | -- | The builder, or a builtin builder, ran and failed, with what
    -- upstream records of that ('BuildFault'), its report of it
    -- ('cannotBuildMessage'), as bytes since it may end in lines the
    -- builder wrote ('buildLogTailMessage'), and how the builder ended.
    -- A command that stops so exits with the status of the fault, and
    -- 'BuildFailure' reports the builder's own code ('stopReported',
    -- 'stoppedResult').
    BuilderFailed !BuildFault !ByteString !BuilderEnding
  | -- | The builder ended well and what it made is refused, for something
    -- other than its hash, with why: an output it did not make, one that
    -- cannot be scanned or placed, or outputs that reference each other in
    -- a cycle.  It exits as a build that stops otherwise does
    -- ('stopReported').
    OutputsRejected !Text
  | -- | A fixed-output derivation's output was refused, with why.  It
    -- exits as a build that stops otherwise does ('stopReported').
    FixedOutputRefused !OutputRefusal
  | -- | A realisation failed, with the failure's report, as bytes
    -- ('realiseFailureMessage'), and the status it exits with
    -- ('realiseFailureStatus'); or a daemon refused a build, with its
    -- message, as the bytes it sent, and its status.
    RealisationStopped !ByteString !Int
  | -- | A file of the keys outputs are signed with cannot be read or holds
    -- no key, with upstream's error, as bytes, since it names the file as
    -- the setting spells it ('Nix.Key.signingKeys').  It exits as a build
    -- that stops otherwise does ('stopReported').
    SigningRefused !ByteString
  | -- | The derivation that was to be built was not added: the store's
    -- refusal, or why the store could not be asked, under the lines of
    -- context it carries ('stopContext').  It exits as a build that stops
    -- otherwise does ('stopReported').
    DerivationRefused !StoreRefusal
  | -- | The slot a Windows build was to run as was refused before the
    -- builder started, for the reason given: its account had a process
    -- running, or the sweep for one failed.  The build is given another slot
    -- where one is left ('withBuildUser'), so this stops a build only where
    -- none is or the slot could not be set aside.  It exits as a build that
    -- stops otherwise does ('stopReported').
    SlotUnusable !Text
  | -- | The builder ran past a limit and was killed: upstream's timed-out
    -- build, reported in its words ('timedOutMessage'), which exits with
    -- the timeout's status ('stopReported').
    BuildTimedOut !TimedOut
  deriving (Eq, Show)

-- | How a build that stopped ended, for its directory: one whose builder
-- never started because its slot was refused has nothing to keep, and any
-- other is a failure.
stoppedEnding :: BuildStop -> BuildEnding
stoppedEnding stop = case stop of
  SlotUnusable {} -> BuildNotRun
  _ -> BuildFailed

-- | Why a fixed output was refused ('verifyFixedOutput').
data OutputRefusal
  = -- | Its hash is not the one its derivation fixes, or it references a
    -- store path, with the refusal: upstream's @HashMismatch@.
    HashMismatched !Text
  | -- | It cannot be held to a hash, with the refusal.
    OutputUnfixable !Text
  deriving (Eq, Show)

-- | A refused fixed output's message.
refusalMessage :: OutputRefusal -> Text
refusalMessage = \case
  HashMismatched message -> message
  OutputUnfixable message -> message

-- | The message and the status a command that stopped so exits with.  The
-- message is bytes, as upstream's is, since a builder's lines may be in it.
stopReported :: BuildStop -> (ByteString, Int)
stopReported = \case
  BuildStop message code -> (TE.encodeUtf8 message, code)
  BuilderFailed fault message _ -> (message, faultStatus fault)
  OutputsRejected message -> (TE.encodeUtf8 message, ordinaryFailureStatus)
  FixedOutputRefused refusal -> (TE.encodeUtf8 (refusalMessage refusal), ordinaryFailureStatus)
  RealisationStopped message code -> (message, code)
  SigningRefused report -> (report, ordinaryFailureStatus)
  DerivationRefused refusal -> (TE.encodeUtf8 (srMessage refusal), ordinaryFailureStatus)
  SlotUnusable reason -> (TE.encodeUtf8 reason, ordinaryFailureStatus)
  BuildTimedOut timedOut -> (TE.encodeUtf8 (timedOutMessage timedOut), faultStatus TimedOutFault)

-- | The lines of context a stop's message is reported under, outermost
-- first, as bytes as the message is ('stopReported'): those of the
-- refusal of a derivation the store refused, and none for any other stop.
stopContext :: BuildStop -> [ByteString]
stopContext = \case
  BuildStop {} -> []
  BuilderFailed {} -> []
  OutputsRejected {} -> []
  FixedOutputRefused {} -> []
  RealisationStopped {} -> []
  SigningRefused {} -> []
  SlotUnusable {} -> []
  BuildTimedOut {} -> []
  DerivationRefused refusal -> map TE.encodeUtf8 (srTraces refusal)

-- | The build result a stopped build reports: the message, and the code
-- the builder ended with where it ran and failed, otherwise the status the
-- stop exits with.
stoppedResult :: BuildStop -> BuildResult
stoppedResult stop = case stop of
  BuilderFailed _ message ending -> BuildFailure message (endingStatus ending)
  BuildStop {} -> reported
  OutputsRejected {} -> reported
  FixedOutputRefused {} -> reported
  RealisationStopped {} -> reported
  SigningRefused {} -> reported
  DerivationRefused {} -> reported
  SlotUnusable {} -> reported
  BuildTimedOut {} -> reported
  where
    reported = uncurry BuildFailure (stopReported stop)

-- | A build's synchronous exception as the stop it reports.  An
-- asynchronous one propagates ('catchSync').
stoppingOnException :: IO (Either BuildStop a) -> IO (Either BuildStop a)
stoppingOnException build =
  build `catchSync` \err -> pure (Left (BuildStop ("build exception: " <> exceptionMessage err) ordinaryFailureStatus))

-- | Build under the outputs' path locks, and answer the first output's
-- path.  A derivation another process finished while we waited for them is
-- adopted rather than redone: rebuilding would delete a registered path
-- out from under whoever is already using it, which is why substitution
-- adopts a finished path too.  The build is an activity of the store's
-- logger ('asBuildActivity').
buildOutputs :: BuildConfig -> Store -> Derivation -> StorePath -> IO (Either BuildStop StorePath)
buildOutputs config store drv drvPath =
  stoppingOnException $
    withOutputLocks config store drv (maybe build (pure . Right))
  where
    build = asBuildActivity store (Building drvPath Nothing) $ \reporting ->
      buildUnderLock config reporting drvPath drv RedirectValid (const BuildSucceeded) (registerOutputs (bcSecretKeyFiles config) reporting drv drvPath)

-- | Run a build or a check with the store reporting through an activity of
-- its logger, which starts once the builder runs ('withBuildActivity'), as
-- upstream's does.  So one refused before that has none, for its system or
-- for a sandbox that cannot be made or set up, nor has a derivation that is
-- adopted.
asBuildActivity :: Store -> ActivityStart -> (Store -> IO a) -> IO a
asBuildActivity store start action = withBuildActivity (stLogger store) start (\logger -> action store {stLogger = logger})

-- | Check a derivation, given its @.drv@ path and the outputs asked of
-- it, at least one: build it again beside its valid outputs and compare
-- what comes out with what the store holds.  This is the build upstream
-- runs under @bmCheck@, without what comes before it: "Nix.Realise"
-- holds the names asked to the derivation's outputs, substitutes an
-- output asked for that is not valid and realises the inputs, and
-- 'buildWithDeps' under 'BuildCheck' does all three.
--
-- The rebuild registers nothing and leaves the outputs as they are, but
-- for a valid output it finds the same that is not ultimately trusted,
-- which it marks so and signs ('trustChecked'), as upstream does.  It
-- keeps nothing it wrote, but under 'KeepFailed' the rebuild of the first
-- output that differs, which it moves to the output's path with @.check@
-- after it ('checkedOutputPath'), removing what was there, as upstream
-- does.  The verdict says which ('DifferingRebuild').  'Left' is why
-- there was no comparison to answer with, naming the derivation as
-- 'buildWithDeps' names one that failed to build: the rebuild failed (an
-- input missing, its builder failing, or what it wrote refused: an output
-- missing or open to other users, a cycle between outputs, a fixed
-- output's wrong hash, a key file that cannot be read or holds no key);
-- an output asked for is not valid, so there is nothing to compare its
-- rebuild with; or the store is one upstream Nix's database may also
-- manage, refused before anything is touched ("Nix.Store.Upstream").  The
-- rebuild is an activity of the store's logger, as 'buildDerivation' says.
checkDerivation :: BuildConfig -> Store -> Derivation -> StorePath -> NonEmpty DerivationOutput -> IO (Either FailedBuild CheckVerdict)
checkDerivation config store drv drvPath asked =
  first failedBuild <$> checkOutputs config store drv drvPath asked

-- | 'checkDerivation', under the outputs' path locks, which upstream holds
-- through a check as through any build (@DerivationGoal::tryToBuild@ at
-- 2.24.9).  The builder writes each output with a registration to a
-- scratch path and each other to its own path ('RedirectRegistered'), so
-- the store's copies stay as they are, and what it wrote is gone when
-- this returns, but for a rebuild 'KeepFailed' keeps.  Upstream hands
-- its builder the outputs the same way wherever it builds outside a Linux
-- chroot; in one its builder writes every output to the output's own
-- path, which the chroot leaves free, as t'OutputPlan' says.
--
-- What a check compares with is each output's registration, so that is
-- what it asks for once the locks are held, and it is the one place that
-- decides whether the outputs are valid: the rebuild that follows is
-- handed the registrations, by output name, and asks the database nothing
-- more but the references of an output it marks ultimately trusted
-- ('trustChecked').  An output asked for with no registration fails the
-- check with upstream's message for that state.  Upstream reaches it
-- after running the builder (@assertPathValidity@, for the output its
-- goal wants); the builder's work could only replace that failure with
-- another, so it is not run.  An output is asked for, so a check that
-- goes on has a registration to compare a rebuild with.  Each other
-- output is compared if it has a registration, as upstream's builder
-- compares every output that is valid, and otherwise built and compared
-- with nothing.  The rebuild is an activity, as a build is
-- ('buildOutputs').
checkOutputs :: BuildConfig -> Store -> Derivation -> StorePath -> NonEmpty DerivationOutput -> IO (Either BuildStop CheckVerdict)
checkOutputs config store drv drvPath asked =
  stoppingOnException $
    withOutputLocks config store drv (const compareUnderLock)
  where
    compareUnderLock = do
      registered <- outputRegistrations store drv
      if all ((`Map.member` registered) . doName) asked
        then asBuildActivity store (Checking drvPath) $ \reporting ->
          buildUnderLock config reporting drvPath drv (RedirectRegistered (Map.keysSet registered)) verdictEnding (compareOutputs (bcFailedBuilds config) (bcSecretKeyFiles config) reporting drv drvPath registered)
        else pure (Left (BuildStop unexpectedlyInvalidMessage ordinaryFailureStatus))

-- | What the store records of each output of a derivation that is valid,
-- by the output's name.
outputRegistrations :: Store -> Derivation -> IO (Map Text PathInfo)
outputRegistrations store drv =
  Map.traverseMaybeWithKey (const (queryPathInfo (stDB store))) (Map.fromList [(doName output, doPath output) | output <- drvOutputs drv])

-- | How a check ended: one that found an output different failed, as
-- upstream's does, so it keeps the build's directory under @keep-failed@
-- as any failure does.
verdictEnding :: CheckVerdict -> BuildEnding
verdictEnding verdict = case verdict of
  OutputsMatch -> BuildSucceeded
  OutputDiffers _ _ -> BuildFailed

-- | Upstream's failure for a check that finds an output it was to compare
-- with not valid (@DerivationGoal::assertPathValidity@, derivation-goal.cc
-- at 2.24.9).
unexpectedlyInvalidMessage :: Text
unexpectedlyInvalidMessage = "some outputs are unexpectedly invalid"

-- | Hold every output's path lock for the whole build, and report
-- whether the derivation was already finished by the time they were
-- granted.
--
-- Delete, materialize and register are one critical section under
-- @\<store-path\>.lock@, and the build path joins it.  Without it, two
-- concurrent builds of one derivation would write one output path,
-- interleave their writes into a single tree, and each register it as
-- valid.  Nothing would fail; the registered output would simply not be
-- what either build produced.  The first output's lock is also what
-- keeps a build directory's name to one build at a time
-- ("Nix.Builder.BuildDir").
--
-- Outputs are locked in 'lockOrder', so two processes racing the same
-- multi-output derivation request them in the same sequence and neither
-- can hold a lock the other needs while waiting on one it holds.  A
-- build holds locks for its own outputs only - dependencies are
-- resolved before 'buildDerivation' is called, never underneath it - so
-- that sequence is the only one there is to agree on.  Each lock is held
-- within a bracket of its own, nested in that order, so every lock taken
-- is released however the build ends, an interrupt that comes between
-- two of them included.
--
-- The validity re-check happens under the locks, not before them:
-- checked earlier it would answer about a moment that has already
-- passed by the time the build starts.
--
-- A store upstream Nix's database may also manage is refused before any
-- lock is taken ("Nix.Store.Upstream"): a build clears each output path
-- with no row here, and a path upstream registered has none.
withOutputLocks :: BuildConfig -> Store -> Derivation -> (Maybe StorePath -> IO (Either BuildStop a)) -> IO (Either BuildStop a)
withOutputLocks config store drv act = do
  refusal <- upstreamManagedRefusal ReplacesUpstreamPaths (bcStoreDir config)
  maybe locked (\reason -> pure (Left (BuildStop reason ordinaryFailureStatus))) refusal
  where
    locked = foldr underLock (allOutputsValid store drv >>= act) (lockOrder (map doPath (drvOutputs drv)))
    underLock sp rest = withPathLock (stLogger store) (bcStoreDir config) sp (const rest)

-- | The order a build takes its outputs' locks in, and holds them until it
-- finishes.  A substitution holds one path's lock at a time, so builds
-- are what has to agree on this order: the blocking lock has no timeout,
-- and two processes taking the same paths in different orders would wait
-- forever.
lockOrder :: [StorePath] -> [StorePath]
lockOrder = sort

-- | The derivation's first output path when EVERY output is already
-- registered, otherwise 'Nothing'.
--
-- Every output, never just the first: a partially valid multi-output
-- derivation still has to build, and treating it as finished would leave
-- the missing outputs missing.  This is the re-check under the output
-- locks.  A build reaches it once some output a request wanted was not
-- valid, and upstream's re-check there asks about the wanted outputs
-- alone (@DerivationGoal::tryToBuild@ at 2.24.9), so where another
-- process made those valid during the wait, upstream adopts the
-- derivation and this builds it.
allOutputsValid :: Store -> Derivation -> IO (Maybe StorePath)
allOutputsValid store drv = case map doPath (drvOutputs drv) of
  [] -> pure Nothing
  outputPaths@(firstOutput : _) -> do
    validity <- mapM (isValid store) outputPaths
    pure (if and validity then Just firstOutput else Nothing)

-- | What a build does with the outputs its builder wrote, given the
-- closure of its inputs, where each output was written, and where each is
-- on disk once its builder has ended: registers them ('registerOutputs'),
-- or compares them with the store's ('compareOutputs').
type Finish a = Set StorePath -> [OutputPlan] -> Written -> Commit -> IO (Either BuildStop a)

-- | How a build runs the step that registers its outputs: with the record
-- that they are registered, which keeps the cleanup of an interrupted
-- build from removing them, made in the same step, which no asynchronous
-- exception can break into.
type Commit = IO () -> IO ()

-- | What a build's builder left: where each output is on disk once it has
-- ended, at its scratch path in the store, or for a Linux sandboxed build
-- at that path in the chroot, where it stays until it is registered;
-- whether the builder left an output writable by its group or anyone else
-- ('writableByOthers'), read for a Linux sandboxed build before the
-- chroot's seal changes the mode ('sealChroot'); whom every node of an
-- output must belong to, the user the builder ran as; and whether the
-- outputs are read where they are or from a copy ('OutputReading').
data Written = Written
  { writtenPath :: OutputPlan -> FilePath,
    writtenOpen :: OutputPlan -> IO Bool,
    writtenOwner :: !OutputOwner,
    writtenReading :: !OutputReading
  }

-- | How the outputs a builder wrote are read once it has ended.
data OutputReading
  = -- | Where the builder wrote them, for a build that is not a Windows
    -- slot's: its builder ran as the user that runs nova-nix or as a POSIX
    -- build user, and the processes of that account ended with the build,
    -- so none that held a node of an output open can still be running.
    ReadInPlace
  | -- | From a copy of each, made as soon as the output has been checked
    -- and made canonical, which reads no file, and before anything else
    -- reads it ('replaceWithPrivateCopy'), for every build in a Windows
    -- slot.  What the service ends is the processes of the slot's account,
    -- and a process of another account may hold a node of an output open
    -- and write through it after it is registered, or change what a read by
    -- a path of the output reaches.
    ReadFromCopy
  deriving (Eq, Show)

-- | Whom a build's builder runs as.
data BuilderIdentity
  = -- | The user nova-nix runs as.
    AsInvoker
  | -- | A build user, held for the build.
    AsBuildUser !BuildUser

-- | The build user a builder runs as, if it runs as one.
buildUserOf :: BuilderIdentity -> Maybe BuildUser
buildUserOf identity = case identity of
  AsInvoker -> Nothing
  AsBuildUser user -> Just user

-- | What opens a failed build's kept directory to the users who may read a
-- valid path, for a build that ran as a slot, on Windows: the directory is
-- closed to every account but the service and the slot while the build
-- runs, and the slot is not the account that asked for the build.  A build
-- that ran as the user nova-nix runs as, or as a build user on POSIX,
-- leaves its directory as it was.
keptOpening :: BuilderIdentity -> FilePath -> IO ()
keptOpening identity = case buildUserSid =<< buildUserOf identity of
  Just _ -> openKeptTree
  Nothing -> const (pure ())

-- | Say, as a warning, that a build's directory could not be removed for
-- the reason given, because another process holds a node of it open and
-- did not let go, and set the slot the build ran as aside for it: a process
-- of the slot's account that outlived the build keeps what it opened, so no
-- later build is run as that account ('quarantineSlot').  A build that ran
-- as the user nova-nix runs as has no slot to set aside, and the warning is
-- all it gets.  A failure to set the slot aside is a warning too, and the
-- build's own outcome stands.
setAsideForHeldNode :: Logger -> BuilderIdentity -> Text -> IO ()
setAsideForHeldNode logger identity reason = do
  logWarning logger ("cannot remove the build directory: " <> reason)
  for_ (buildUserOf identity) $ \user ->
    quarantineSlot user ("the build directory could not be removed: " <> reason) >>= either (logWarning logger) pure

-- | Whom a builder's outputs belong to while it writes them.
outputOwnerOf :: BuilderIdentity -> OutputOwner
outputOwnerOf identity = case identity of
  AsInvoker -> OwnedByInvoker
  AsBuildUser user -> maybe (OwnedByBuildUser (buUid user)) OwnedBySlot (buildUserSlot user)

-- | Which outputs the builder is handed a scratch path for
-- ('outputPlan'), and which of the trees it writes stay once it has
-- finished ('keptAfter').
data Redirected
  = -- | Those that are valid, which a build has to leave as they are; the
    -- others are registered where they were written.
    RedirectValid
  | -- | Those a check found registered, by name: 'checkOutputs' has the
    -- registrations in hand, under the locks this runs under.  A check
    -- registers none of what it builds.
    RedirectRegistered !(Set Text)

-- | Whether an output is among those handed a scratch path.
isRedirected :: Store -> Redirected -> DerivationOutput -> IO Bool
isRedirected store = \case
  RedirectValid -> isValid store . doPath
  RedirectRegistered registered -> pure . (`Set.member` registered) . doName

-- | Whether the tree the builder wrote for an output stays once the
-- build has finished: one a build registered where it was written, and
-- nothing a check wrote.
keptAfter :: Redirected -> OutputPlan -> Bool
keptAfter RedirectValid = not . opValid
keptAfter (RedirectRegistered _) = const False

-- | The build itself, of the derivation at a @.drv@ path, with every
-- output's lock already held, given how its result says it ended, which
-- decides whether a build directory is kept ("Nix.Builder.BuildDir").
buildUnderLock :: BuildConfig -> Store -> StorePath -> Derivation -> Redirected -> (a -> BuildEnding) -> Finish a -> IO (Either BuildStop a)
buildUnderLock config store drvPath drv redirected succeeded finish = runExceptT $ do
  -- 1. Validate inputs (sources + input-derivation outputs) exist, and
  --    take their closure: what an output may reference besides the
  --    derivation's own outputs.
  inputPaths <- withExceptT stopped (ExceptT (validateInputs config store drv >>= either (pure . Left) (inputClosure store)))
  -- The build directory is named by the first output, whose lock keeps
  -- it to one build at a time.  A derivation with no output has no lock
  -- to name one by, and its build fails whatever its builder does
  -- ('registerOutputs'), so it fails here, before a directory is made or
  -- a builder runs.
  firstOutput <- case drvOutputs drv of
    [] -> throwError (stopped noOutputsMessage)
    output : _ -> pure output
  -- 2. Compute output paths (but do NOT pre-create them - the builder is
  --    responsible for creating $out, $dev, etc.).
  --
  --    $out is the final store path, as upstream's is: a temporary path
  --    recorded by the build (a compiler driver, a libtool archive) would
  --    outlive the directory it named.
  redirections <- liftIO (traverse (\output -> (,) output <$> isRedirected store redirected output) (drvOutputs drv))
  plans <- liftEither (first (\nameErr -> stopped ("output name is not a store path name: " <> T.pack (show nameErr))) (traverse outputPlan redirections))
  -- 3. Decide how the builder runs, which says where in the build
  --    directory it works, refusing a sandbox that cannot be had before
  --    a directory is made, as upstream refuses one before it makes its
  --    own.
  (logged, readTail) <- liftIO (withLogTail (bcLogLines config) (stLogger store))
  let context = BuildContext store {stLogger = logged} drvPath inputPaths (logTailReport config logged drvPath readTail)
  run <- withExceptT stopped (ExceptT (builderRunFor config context drv))
  -- 4. Take the build user the builder runs as, if it runs as one
  --    ('asBuilder'), then create the build directory, empty, the
  --    directory the builder works in that user's, and remove it however
  --    the build ends, unless it failed and keeps it ('failedBuildsFor').
  ExceptT $
    asBuilder config context drv run (takeDirectory (buildDirFor (bcStoreDir config) (doPath firstOutput))) $ \identity ->
      withBuildDir (stLogger store) (bcStoreDir config) (doPath firstOutput) (runWorkDir run) (failedBuildsFor config run) (keptOpening identity) (setAsideForHeldNode (stLogger store) identity) (either stoppedEnding succeeded) $ \buildDir -> do
        for_ (buildUserOf identity) (\user -> giveBuildDirToBuildUser user (workDirIn (runWorkDir run) buildDir))
        runPlannedBuild config context drv run identity buildDir plans (keptAfter redirected) (finish inputPaths plans)
  where
    stopped reason = BuildStop reason ordinaryFailureStatus

-- | Run a build of a derivation as whom its builder runs as, given the
-- directory that holds build directories: for a spawned builder under
-- build users, a build user taken for the build ('withBuildUser'), as
-- upstream takes one, from the build users of fixed-output builds where the
-- derivation is fixed-output ('fixedOutputUsers'), given
-- another where the one taken is refused before the builder starts, with
-- every process the user has killed first ('killBuildUser'), the store's
-- directory opened to the build users ('openStoreToBuildUsers'), and the
-- directory holding builds made and refused when it or an ancestor is one
-- every user may write ('worldWritableAncestor'); otherwise the user
-- nova-nix runs as, who runs every builtin.
asBuilder :: BuildConfig -> BuildContext -> Derivation -> BuilderRun -> FilePath -> (BuilderIdentity -> IO (Either BuildStop a)) -> IO (Either BuildStop a)
asBuilder config context drv run buildsDir action = case run of
  RunsBuiltin _ -> action AsInvoker
  RunsSpawned _ -> do
    taken <- withBuildUser (buildLogger context) (usersFor drv) (containmentOf run) (storePathToText defaultStoreDir (bxDrvPath context)) slotRefusal (maybe (action AsInvoker) asUser)
    pure (either (Left . stopped) id taken)
  where
    stopped reason = BuildStop reason ordinaryFailureStatus
    usersFor derivation = case buildNetwork derivation of
      HostNetwork -> fixedOutputUsers (bcBuildUsers config)
      PrivateNetwork -> bcBuildUsers config
    -- A slot's build runs in a container where it was placed in one, which
    -- only a Windows slot is.
    containmentOf placed = case placed of
      RunsSpawned (PlacedInWindowsSandbox _ containment) -> containment
      _ -> Uncontained
    slotRefusal result = case result of
      Left (SlotUnusable reason) -> Just reason
      _ -> Nothing
    asUser user = runExceptT $ do
      ExceptT (first stopped <$> killBuildUser user)
      liftIO (openStoreToBuildUsers (unStoreDir (bcStoreDir config)) user)
      liftIO (createBuildsDirectory buildsDir)
      writable <- liftIO (worldWritableAncestor buildsDir)
      for_ writable (throwError . stopped . worldWritableMessage)
      ExceptT (action (AsBuildUser user))

-- | What a build that does not succeed leaves of its directory: what
-- 'bcFailedBuilds' says, unless its builder is a builtin, of which
-- upstream keeps nothing, since one might hold privileged files, such as
-- a copy of netrc.  Every builder named with upstream's prefix
-- ('builtinPrefix') runs as a builtin ('builderRunFor').
failedBuildsFor :: BuildConfig -> BuilderRun -> FailedBuilds
failedBuildsFor config run = case run of
  RunsBuiltin _ -> RemoveFailed
  RunsSpawned _ -> bcFailedBuilds config

-- | How a derivation's builder runs, decided before its build directory
-- is made.
data BuilderRun
  = -- | In this process, a builtin, given its build directory and where
    -- each output, by name, is on disk.  Its failure is how it ends
    -- ('builtinRun').
    RunsBuiltin !(FilePath -> [(Text, FilePath)] -> IO (Either BuilderFailure ()))
  | -- | Spawned, where 'placementFor' put it.
    RunsSpawned !Placement

-- | Where a spawned builder runs.
data Placement
  = -- | Where its directory and outputs are, with no sandbox.
    PlacedUnsandboxed
  | -- | In the Linux sandbox, through this helper, on this network.
    PlacedInLinuxSandbox !FilePath !Network
  | -- | Under macOS's sandbox profile, through this helper, on this
    -- network.
    PlacedInDarwinSandbox !FilePath !Network
  | -- | As a build slot's account, through this helper's Windows
    -- backend, in a container of its own or in none.
    PlacedInWindowsSandbox !FilePath !SlotContainment
  deriving (Eq, Show)

-- | Decide how a derivation's builder runs.  Whatever the builder, the
-- sandbox is decided first ('placementFor'), as upstream decides it before
-- it starts any builder, so its refusals, and its warning when it falls
-- back, are a builtin's too, and 'Left' is the refusal.  So is the refusal
-- of a home directory that exists ('homeRefusal'), which comes once the
-- build is placed, before a build user is taken or any directory made.
-- Upstream raises it after it has done those and prepared the builder's
-- environment and sandbox, so a build that meets this refusal and another
-- of theirs is refused for this one here and for the other there.  A
-- builtin nova-nix has runs in this process, and so does any other
-- builder named with 'builtinPrefix', as a builtin that fails as
-- upstream's builder process fails it ('unsupportedBuiltin'), spawning
-- nothing; neither runs in the sandbox, as the invoking user, so neither
-- meets the refusal of a spawned builder that would run as root
-- ('rootRefusalFor').  Every other builder is spawned where
-- 'placementFor' puts it.  @builtin:fetchurl@ restores a NAR's names, and
-- @builtin:fetchzip@ an unpacked tree's, under the store volume's case
-- sensitivity.  @builtin:unpack@ and @builtin:buildenv@ read only the
-- closure of the build's inputs ("Nix.Store.Inputs"), in every sandbox
-- mode, and every builtin creates its output exclusively.
builderRunFor :: BuildConfig -> BuildContext -> Derivation -> IO (Either Text BuilderRun)
builderRunFor config context drv = case inProcessBuiltin config context drv of
  Just builtin -> placed BuiltinBuilder (const (RunsBuiltin builtin))
  Nothing -> do
    refusal <- rootRefusalFor config context drv
    maybe (placed ProgramBuilder RunsSpawned) (pure . Left) refusal
  where
    placed kind runs = do
      placement <- placementFor kind config context drv
      case placement of
        Left reason -> pure (Left reason)
        Right found -> maybe (Right (runs found)) Left <$> homeRefusal hostEnvironment homelessShelter found

-- | The builtin a derivation's builder names, which runs in this process
-- ('inProcessBuiltin').  A builder is a builtin when it starts with
-- 'builtinPrefix', spelled in exactly that case, whether nova-nix has the
-- builtin or not, and a program otherwise; so this decides whether a build
-- spawns a program, and what a build that does not does with its builtin
-- ('builderActionOf').
data Builtin
  = -- | @builtin:fetchurl@, which makes its output of the download as it is
    -- or of the NAR it holds, as the derivation says ('unpackingOf').
    FetchurlBuiltin !Unpacking
  | -- | @builtin:fetchzip@, which unpacks the archive it downloads.
    FetchzipBuiltin
  | -- | @builtin:unpack@, which unpacks the archives its inputs hold.
    UnpackBuiltin
  | -- | @builtin:buildenv@, which links what the closure of its inputs holds.
    BuildenvBuiltin
  | -- | A name nova-nix has no builtin of, which is what follows
    -- 'builtinPrefix'; the build fails as upstream's builder fails it
    -- ('unsupportedBuiltin').
    UnsupportedBuiltin !BS.ByteString

-- | The builtin a derivation's builder names, or nothing for a program.
builtinOf :: Derivation -> Maybe Builtin
builtinOf drv = named <$> BS.stripPrefix builtinPrefix builder
  where
    builder = drvBuilder drv
    named name
      | builder == builtinFetchurlBuilder = FetchurlBuiltin (unpackingOf drv)
      | builder == builtinFetchzipBuilder = FetchzipBuiltin
      | builder == builtinUnpackBuilder = UnpackBuiltin
      | builder == builtinBuildenvBuilder = BuildenvBuiltin
      | otherwise = UnsupportedBuiltin name

-- | What a build of a derivation does with its builder.
data BuilderAction
  = -- | It spawns a program, which runs as the account a spawned builder
    -- runs as.
    SpawnsProgram
  | -- | It runs a builtin in this process that decodes data a client
    -- supplies: an archive its inputs hold, or an archive or a NAR a URL
    -- the derivation names serves.
    DecodesInProcess
  | -- | It runs a builtin in this process that decodes no archive or NAR: a
    -- download held to the hash its derivation fixes and written as it was
    -- served, a tree of links to what its inputs hold, or a name nova-nix
    -- has no builtin of, which only fails.
    RunsInProcess
  deriving (Eq, Show)

-- | What a build of a derivation does with its builder, decided from the
-- derivation alone, from the builtin it names ('builtinOf') and what the
-- derivation says of it, which 'inProcessBuiltin' runs the builtin from as
-- well, so what a builtin does and what it is taken to do are one decision.
-- A builtin runs in this process as the account this process runs as, where
-- upstream runs one in a sandboxed child as a build user, which is why one
-- that decodes data a client supplies is told apart ('BuilderAdmission').
builderActionOf :: Derivation -> BuilderAction
builderActionOf drv = maybe SpawnsProgram actionOf (builtinOf drv)
  where
    actionOf = \case
      FetchurlBuiltin KeepDownload -> RunsInProcess
      FetchurlBuiltin RestoreNar -> DecodesInProcess
      FetchzipBuiltin -> DecodesInProcess
      UnpackBuiltin -> DecodesInProcess
      BuildenvBuiltin -> RunsInProcess
      UnsupportedBuiltin _ -> RunsInProcess

-- | A derivation's builtin, which runs in this process: one nova-nix has,
-- or the refusal of a name it has none of.
inProcessBuiltin :: BuildConfig -> BuildContext -> Derivation -> Maybe (FilePath -> [(Text, FilePath)] -> IO (Either BuilderFailure ()))
inProcessBuiltin config context drv =
  builtinRun (buildLogger context) . runnerFor <$> builtinOf drv
  where
    runnerFor = \case
      FetchurlBuiltin unpacking -> const (runBuiltinFetchurl (buildLogger context) (bcTransferPolicy config) (stCaseSensitivity (bxStore context)) (bxDrvPath context) unpacking drv)
      FetchzipBuiltin -> runBuiltinFetchzip (buildLogger context) (bcTransferPolicy config) (bcUnpackLimits config) (stCaseSensitivity (bxStore context)) (bxDrvPath context) drv
      UnpackBuiltin -> withInputs unpackLabel (\inputs -> runBuiltinUnpack inputs (bcUnpackLimits config) drv)
      BuildenvBuiltin -> withInputs buildenvLabel (\inputs -> runBuiltinBuildenv (buildLogger context) inputs drv)
      UnsupportedBuiltin name -> \_ _ -> pure (Left (unsupportedBuiltin name))
    -- A builtin of nova-nix's that fails with a message in its own words.
    thrown inProcess outputDirs = first (BuiltinThrew . TE.encodeUtf8) <$> inProcess outputDirs
    -- A builtin that reads the build's inputs, given its name as its
    -- errors spell it and the run over the closure of them.  The store
    -- directory is resolved once here, as the closure is made, and one
    -- that cannot be resolved is an error the builtin throws, named as its
    -- other errors are.
    withInputs label run _ outputDirs = do
      made <- newInputClosure (bcStoreDir config) (bxInputs context)
      either (pure . threw . ((label <> ": ") <>)) (\inputs -> thrown (run inputs) outputDirs) made

-- | How a builtin failed.
data BuiltinFailure
  = -- | It threw an error, as upstream's builtins do, which ends its builder
    -- process with 'childErrorStatus': the error's message, bytes,
    -- since it may hold any, such as the name of a builtin there is none
    -- of.
    BuiltinThrew !BS.ByteString
  | -- | It made an output its derivation's hash refuses, which upstream
    -- finds only once the builder has ended, when it registers the outputs.
    BuiltinRefused !OutputRefusal

-- | An error a builtin throws, in its own words.
threw :: Text -> Either BuiltinFailure a
threw = Left . BuiltinThrew . TE.encodeUtf8

-- | A builtin as the build runs it.  Whatever it raises is an error it
-- threw, as upstream's builder process takes any exception of its
-- builtin, except an asynchronous one, which ends the build ('catchSync').
-- It runs from here on ('logBuilderRuns').
builtinRun :: Logger -> (FilePath -> [(Text, FilePath)] -> IO (Either BuiltinFailure ())) -> FilePath -> [(Text, FilePath)] -> IO (Either BuilderFailure ())
builtinRun logger builtin buildDir outputDirs = do
  logBuilderRuns logger
  outcome <- builtin buildDir outputDirs `catchSync` (pure . Left . raised)
  either (fmap Left . builtinFailed logger) (pure . Right) outcome
  where
    raised = BuiltinThrew . TE.encodeUtf8 . exceptionMessage

-- | How a build ends when its builtin failed.  An error it threw is
-- written to the build log, where upstream's builder process writes it, on
-- its standard error, and the build fails as a builder that exited with
-- the code does.  An output refused is refused as one a builder made is.
builtinFailed :: Logger -> BuiltinFailure -> IO BuilderFailure
builtinFailed logger = \case
  BuiltinThrew message -> BuilderEnded (ExitedWith childErrorStatus) <$ logOutput logger (errorOutput message)
  BuiltinRefused refusal -> pure (BuilderOutputRefused refusal)

-- | The refusal of a builtin builder for a name nova-nix has no builtin
-- of: the message of upstream's error, which quotes what follows
-- 'builtinPrefix' as it is, bytes, since the log holds bytes.
unsupportedBuiltin :: BS.ByteString -> BuiltinFailure
unsupportedBuiltin name = BuiltinThrew ("unsupported builtin builder '" <> messageArgument name <> "'")

-- | Where in its build directory a builder works: a builder in the Linux
-- sandbox in the directory inside it that the sandbox shows at
-- @sandbox-build-dir@ ('Nix.Builder.BuildDir.sandboxedBuildDir'), as
-- upstream's Linux sandbox does, and every other in the directory itself.
runWorkDir :: BuilderRun -> WorkDir
runWorkDir run = case run of
  RunsSpawned (PlacedInLinuxSandbox _ _) -> WorksInSandboxedBuildDir
  RunsSpawned (PlacedInDarwinSandbox _ _) -> WorksInBuildDir
  RunsSpawned (PlacedInWindowsSandbox _ _) -> WorksInBuildDir
  RunsSpawned PlacedUnsandboxed -> WorksInBuildDir
  RunsBuiltin _ -> WorksInBuildDir

-- | Where the builder writes each output, and where that has to end up.
--
-- The two coincide for an output being built: writing into the final store
-- path is what this whole arrangement is for.  They differ for an output
-- that is already valid, which the builder is still handed (a package with
-- a @dev@ output has one builder writing both) but which must not be
-- touched: it is registered, its @NarHash@ describes its current bytes,
-- and it was sealed read-only as it was placed.  A valid output is
-- written to a scratch path as upstream writes one wherever it builds
-- outside a Linux chroot (@startBuilder@ in local-derivation-goal.cc at
-- 2.24.9, @startBuild@ in unix-derivation-builder.cc at 2.36.0).
-- nova-nix's sandbox writes one to a scratch path too, where upstream's
-- chroot leaves the output's own path free (@needsHashRewrite@, in
-- local-derivation-goal.cc at 2.24.9 and chroot-derivation-builder.hh at
-- 2.36.0).  A check plans its outputs the same way, from the
-- registrations it compares with, and registers none of them: every tree
-- it writes is discarded once the outputs are compared, where upstream's
-- build outside a chroot leaves the rebuild of an output that is not
-- valid at its own path, unregistered.
data OutputPlan = OutputPlan
  { -- | The output planned for.
    opOutput :: !DerivationOutput,
    -- | Where the builder is told to write.
    opScratch :: !StorePath,
    -- | Whether 'opFinal' is already registered, and so must survive.
    opValid :: !Bool
  }

-- | The output's name, as it reaches the environment.
opName :: OutputPlan -> Text
opName = doName . opOutput

-- | Where the output has to be when the build is done.
opFinal :: OutputPlan -> StorePath
opFinal = doPath . opOutput

-- | Plan one output, given whether its final path is already valid.
outputPlan :: (DerivationOutput, Bool) -> Either BadStorePath OutputPlan
outputPlan (out, valid)
  | not valid = Right (OutputPlan out (doPath out) False)
  | otherwise = do
      fallback <- fallbackOutputPath (doPath out)
      pure (OutputPlan out fallback True)

-- | A scratch store path for an output that must not be written to, built
-- so it cannot collide with any real store path.
--
-- Upstream's @makeFallbackPath@ (the @StorePath@ overload, in
-- @src/libstore/unix/build/local-derivation-goal.cc@ at 2.24.9) with the
-- same shape: a bogus @rewrite:@ path type and an all-zeroes inner hash,
-- keyed on the output path it stands in for.
-- Upstream's type string also names the @.drv@ path
-- (@rewrite:\<drv\>:\<path\>@), so the scratch path a builder sees differs
-- from upstream's.  The output path already names one output of one
-- derivation, so the result is just as unique.
fallbackOutputPath :: StorePath -> Either BadStorePath StorePath
fallbackOutputPath sp =
  makeStorePath
    defaultStoreDir
    ("rewrite:" <> spHash sp <> "-" <> spName sp)
    (BS.replicate 32 0)
    (spName sp)

-- | Parse @--exec-wrapper SYSTEM=PATH@ specs into the map 'bcExecWrappers'
-- wants.
--
-- @SYSTEM@ is a derivation's own @system@ string, spelled as
-- 'Nix.Derivation.platformToText' spells it, because 'execWrapperFor'
-- matches it by equality and nothing else.
--
-- A system named twice is an error rather than last-one-wins: two specs for
-- one system is a mistake in the invocation either way, and silently
-- picking one of them means a build runs through a launcher the operator
-- did not think they had asked for.
execWrapperConfig :: [String] -> Either Text (Map Text FilePath)
execWrapperConfig = foldl' step (Right Map.empty)
  where
    step acc spec = do
      wrappers <- acc
      (system, path) <- one spec
      if Map.member system wrappers
        then Left ("--exec-wrapper names " <> system <> " twice")
        else Right (Map.insert system path wrappers)
    one spec = case break (== '=') spec of
      (system, '=' : path)
        | not (null system), not (null path) -> Right (T.pack system, path)
      _ -> Left ("--exec-wrapper expects SYSTEM=PATH, got: " <> T.pack spec)

-- | How this machine can spawn a derivation's builder.
data BuilderSpawn
  = -- | The derivation targets this machine's platform, or one it executes
    -- as well ('bcExtraPlatforms'); spawn it directly.
    SpawnNative
  | -- | Spawn through this launcher, named for the derivation's system.
    SpawnThrough !FilePath
  | -- | Nothing here can execute this derivation's builder; the payload is
    -- the system string that has no launcher.
    SpawnUnsupported !Text
  deriving (Eq, Show)

-- | How to spawn this derivation's builder on this machine.
--
-- \"This is my platform\" and \"I have no launcher for this platform\" are
-- different answers: collapsing them to \"spawn directly\" runs a foreign
-- builder natively and reports whatever the loader says, after the whole
-- closure has already been realized. A system this machine cannot execute
-- and has not been told how to is refused instead.
execWrapperFor :: BuildConfig -> Derivation -> BuilderSpawn
execWrapperFor = spawnFor currentPlatform

-- | 'execWrapperFor' with the host named, so the rule can be checked for
-- every host on whichever one runs the suite.  A derivation for the host's
-- own system, or for one of the configuration's extra platforms
-- ('bcExtraPlatforms'), spawns directly whatever launchers are configured:
-- upstream runs its extra platforms natively and has no launcher notion.
spawnFor :: Platform -> BuildConfig -> Derivation -> BuilderSpawn
spawnFor host config drv
  | platform == host || platform `Set.member` bcExtraPlatforms config = SpawnNative
  | otherwise = case Map.lookup system (bcExecWrappers config) of
      Just launcher -> SpawnThrough launcher
      Nothing -> SpawnUnsupported system
  where
    platform = drvPlatform drv
    system = platformToText platform

-- | What a build knows besides its configuration and derivation: the
-- store, the @.drv@ path, and the closure of its inputs.
data BuildContext = BuildContext
  { bxStore :: !Store,
    bxDrvPath :: !StorePath,
    bxInputs :: !(Set StorePath),
    -- | What the builder's log adds to the report that it failed: its last
    -- lines and the command that shows all of it, or nothing where the
    -- logger prints the log ('logTailReport').
    bxLogReport :: !(IO BS.ByteString)
  }

-- | Where a build reports: its store's logger.
buildLogger :: BuildContext -> Logger
buildLogger = stLogger . bxStore

-- | What a builder's log adds to the report that it failed, given the
-- logger the build wrote its log to, the derivation and what reads the
-- last lines it wrote: the lines and the command that shows all of them
-- ('buildLogTailMessage'), or nothing where the logger prints the log.
-- The lines go into the report as the bytes the builder wrote.
logTailReport :: BuildConfig -> Logger -> StorePath -> IO [BS.ByteString] -> IO BS.ByteString
logTailReport config logger drvPath readTail = case logBuildDisplay logger of
  PrintsBuildLog -> pure BS.empty
  OmitsBuildLog -> buildLogTailMessage (logCommandFor (bcExperimentalFeatures config)) drvPath <$> readTail

-- | The command a failed build's report names to show the whole log:
-- upstream's @nix log@ with its @nix-command@ experimental feature
-- enabled, and otherwise @nix-store -l@.
logCommandFor :: FeatureSet -> LogCommand
logCommandFor features
  | featureEnabled nixCommandFeature features = NixLog
  | otherwise = NixStoreLog

-- | The build, once every output knows where it is written and where it
-- belongs and the builder where it runs: run the builder, then @finish@
-- with where each output it wrote is now, and once it has finished
-- remove every tree but those the predicate given keeps.
runPlannedBuild :: BuildConfig -> BuildContext -> Derivation -> BuilderRun -> BuilderIdentity -> FilePath -> [OutputPlan] -> (OutputPlan -> Bool) -> (Written -> Commit -> IO (Either BuildStop a)) -> IO (Either BuildStop a)
runPlannedBuild config context drv run identity buildDir plans kept finish = do
  let scratchDir = scratchPathOf config
      outputDirs = [(opName p, scratchDir p) | p <- plans]
      -- Every scratch path is the build's to use: the ones that are final
      -- paths may hold a tree an interrupted run left behind, and the
      -- fallbacks may hold one an interrupted run failed to discard, as
      -- the name beside one may hold a fresh copy one left half made.  A
      -- build account may create an entry at any name in the store's
      -- directory, with an access list that grants the service nothing, so
      -- a tree the service cannot remove is moved aside ('clearTree'),
      -- which the directory's own right to delete what it holds allows,
      -- and the path is free for this build.
      clearAway = clearTree (buildLogger context)
      clearScratch = for_ plans $ \p -> clearAway (scratchDir p) *> clearAway (freshCopyPath (scratchDir p))
  clearScratch
  -- The cleanup contract: outputs are written at their store paths, not
  -- in the build directory, so an interrupt or a throw between the
  -- builder starting and registration committing would otherwise strand
  -- an unregistered tree at a real store path.  Once a build's
  -- registrations are committed, or a check's trees removed, there is
  -- nothing left to take back, and the flag says so.
  committed <- newIORef False
  let cleanupUnlessCommitted = do
        done <- readIORef committed
        unless done clearScratch
      commit registration = uninterruptibleMask_ (registration *> writeIORef committed True)
      -- 6. Success: validate that the builder created all expected
      --    outputs, wherever they are now.  Outputs may be files or
      --    directories - both are valid (real Nix allows $out to be a
      --    single file, a directory tree, or a symlink).
      afterBuilder written = do
        missing <- filterM (nothingAt . writtenPath written) plans
        case missing of
          _ : _ -> do
            let names = T.intercalate ", " (map opName missing)
            -- The builder may have produced some outputs before omitting
            -- another.  None were registered, so take those orphaned
            -- trees back out of the store.
            clearScratch
            pure (Left (OutputsRejected ("builder succeeded but outputs missing: " <> names)))
          [] -> do
            finished <- finish written commit
            case finished of
              Right _ -> do
                -- The trees not kept go.  After a build they are the
                -- redirected copies of outputs that were already valid,
                -- which upstream discards unread, and the registered
                -- trees stay.  After a check they are every tree the
                -- builder wrote: that of an output with a registration,
                -- compared with it by now, and that of one without,
                -- which is compared with nothing.  None is kept,
                -- whatever the comparison found, but a rebuild that
                -- differs, which under 'KeepFailed' is at its @.check@
                -- path by now.  A Linux sandboxed build's are still in
                -- its chroot, which goes with them.
                for_ [p | p <- plans, not (kept p)] (clearAway . scratchDir)
                writeIORef committed True
              Left _ -> clearScratch
            pure finished
      inStore = Written scratchDir (writableByOthers OwnedByInvoker . scratchDir) OwnedByInvoker ReadInPlace
  ( do
      -- 5. Run the builder.  A builtin builder runs in this process and
      --    writes the outputs where they are on disk; a spawned one runs
      --    where 'placementFor' put it, and what follows it runs while
      --    its outputs are where it left them.
      ran <- case run of
        RunsBuiltin builtin -> builtin buildDir outputDirs >>= traverse (\() -> afterBuilder inStore)
        RunsSpawned placement -> runSpawnedBuilder config context drv identity placement buildDir plans afterBuilder
      case ran of
        Left failure -> do
          -- Whatever the builder wrote is in the store now, so failure has
          -- to take it back out: an unregistered tree there is invisible to
          -- the database and would only confuse the next run.
          clearScratch
          Left <$> builderStop context drv failure
        Right finished -> pure finished
    )
    `onException` cleanupUnlessCommitted

-- | Where the builder writes an output, on disk.
scratchPathOf :: BuildConfig -> OutputPlan -> FilePath
scratchPathOf config p = storePathToFilePath (bcStoreDir config) (opScratch p)

-- | Where a derivation's builder runs, decided as upstream decides it for
-- every builder, a builtin's included: in the sandbox when the settings
-- and the derivation ask for it ('sandboxUse') and this system can make
-- one, otherwise where its directory and outputs are.  A Linux system
-- that cannot make the sandbox runs the build unsandboxed under
-- @sandbox-fallback@, after one warning a process ('warnFallback'), and
-- refuses it otherwise, as upstream does; on macOS it refuses the build
-- whatever @sandbox-fallback@ says ('backendFallback'), as upstream does
-- too.  'Left' is the refusal, in upstream's words ("Nix.Builder.Sandbox").
-- A builtin runs in this process whatever the placement, so only a
-- spawned builder is put where it says, and a builtin is stopped only by
-- an unavailability that holds for it ('stopsBuilder'): a helper it never
-- runs through, which is missing, neither refuses it nor makes it warn.
--
-- On Windows a process with build users ('bcBuildUsers'), which is one that
-- holds the privileges that start a build as another account, runs every
-- spawned builder as a build slot, through the helper's Windows backend,
-- as upstream's root runs every build as a build user, and the sandbox is a
-- less privileged AppContainer the slot's build runs in: what @sandbox@
-- says decides whether it does ('Sandbox.slotContainment'), and what it
-- refuses, a derivation that sets @__noChroot@ under @sandbox = true@ among
-- it, as it does elsewhere ('slotPlacement'); @sandbox = relaxed@ reads as
-- @true@ for a client the daemon does not trust ('slotSandboxUse'), which
-- 'bcClientTrust' says ('slotBuildPlacement').  A slot is the build user,
-- whom a build that is not sandboxed still runs as, so there is no
-- sandbox to fall back from.  A process without build users decides as
-- the other systems do: one that cannot have a sandbox builds as it always
-- has, and so does one that can, a process that holds those privileges and
-- whose configuration sets @build-users-group@ to nothing, as upstream's
-- root builds as itself with the setting empty.  Where @sandbox@ asks for
-- a sandbox, that process has none to give, since the sandbox is a build
-- account: it is unavailable ('NoBuildAccounts'), without the helper being
-- checked or run, and falls back, or refuses, as @sandbox-fallback@ says.  A
-- program that is to run in a container is refused where the container
-- cannot open the null device and the mount point manager, which the service
-- @nova-nix-devices@ gives it the access to ('ensureDevices').
placementFor :: BuilderKind -> BuildConfig -> BuildContext -> Derivation -> IO (Either Text Placement)
placementFor kind config context drv
  | isWindows,
    bcBuildUsers config /= NoBuildUsers =
      slotBuildPlacement (systemSlotHost config) kind config (bxDrvPath context) drv
  | otherwise = case sandboxUse hostSandboxBackend (scMode sandbox) (bxDrvPath context) drv of
      Left reason -> pure (Left reason)
      Right Unsandboxed -> pure (Right PlacedUnsandboxed)
      Right (Sandboxed network) -> do
        privilege <- processPrivilege
        sandboxedAs privilege network
  where
    sandbox = bcSandbox config
    helperFor privilege = trustedAvailability checkServiceBinary privilege (scHelper sandbox)
    -- A Windows process that can start a build as another account and has
    -- no build users has no account to sandbox in, which is known before
    -- the helper is checked or run.
    sandboxedAs privilege network
      | isWindows, privilege == CanStartAsAccount = unavailable NoBuildAccounts
      | otherwise = do
          available <- helperFor privilege
          case available of
            Right (LinuxBackend, helper) -> pure (Right (PlacedInLinuxSandbox helper network))
            Right (DarwinBackend, helper) -> pure (Right (PlacedInDarwinSandbox helper network))
            Right (WindowsBackend, _) -> unavailable NoBuildAccounts
            Left cause -> unavailable cause
    unavailable cause
      | not (stopsBuilder kind cause) = pure (Right PlacedUnsandboxed)
      | otherwise = case backendFallback hostSandboxBackend (scFallback sandbox) of
          FallBackUnsandboxed -> Right PlacedUnsandboxed <$ warnFallback (buildLogger context) hostSandboxBackend cause
          RefuseUnsandboxed -> pure (Left (unavailableMessage hostSandboxBackend cause))

-- | What placing a builder as a Windows build slot asks of the machine,
-- which a test answers itself.
data SlotHost = SlotHost
  { -- | What the process may do about the accounts builds run as.
    shPrivilege :: !(IO ProcessPrivilege),
    -- | Whether the sandbox helper may be run, and works, for a process of
    -- the privilege given.
    shHelper :: !(ProcessPrivilege -> IO (Either Unavailability (SandboxBackend, FilePath))),
    -- | Whether the container of a build can open the devices it needs
    -- ('ensureDevices'), run before each build that is to run in one.
    shDevices :: !(IO (Either Text ()))
  }

-- | The machine this process runs on, with the helper the configuration
-- names, which a process that can start a build as another account runs
-- only where the check of the service's own executable passes it
-- ('trustedAvailability').
systemSlotHost :: BuildConfig -> SlotHost
systemSlotHost config = SlotHost processPrivilege (\privilege -> trustedAvailability checkServiceBinary privilege (scHelper (bcSandbox config))) ensureDevices

-- | Where a builder runs as a build slot's account: what @sandbox@ says
-- decides, for the client the build is for ('slotSandboxUse'), whether the
-- slot's build runs in a container, and the helper's Windows backend starts
-- it ('slotPlacement').  A program that is to run in a container opens the
-- devices a container needs the access to, and is refused where it cannot;
-- a builtin never runs in one.  'Left' is the refusal.
slotBuildPlacement :: SlotHost -> BuilderKind -> BuildConfig -> StorePath -> Derivation -> IO (Either Text Placement)
slotBuildPlacement host kind config drvPath drv =
  case slotSandboxUse (bcClientTrust config) (Just WindowsBackend) (scMode (bcSandbox config)) drvPath drv of
    Left reason -> pure (Left reason)
    Right use -> shPrivilege host >>= fmap (slotPlacement kind (slotContainment use)) . shHelper host >>= withDevices
  where
    withDevices placed = case (kind, placed) of
      (ProgramBuilder, Right (PlacedInWindowsSandbox _ (Contained _))) -> either Left (const placed) <$> shDevices host
      _ -> pure placed

-- | Whether the sandbox helper may be run, and works, for a process of
-- the given privilege, where the check given decides whether the helper
-- may be run with the privileges that start a build as another account.  A
-- process that holds them ('CanStartAsAccount') runs the helper with them,
-- so before it probes the helper, which runs it, the helper and each
-- directory on the way to it must pass the check, which is, in production,
-- the one @daemon install@ makes of the service's executable
-- ('checkServiceBinary'): the path is resolved through every link to the
-- file that is run, on a local drive, and each node on it is owned by
-- SYSTEM, Administrators or TrustedInstaller, has an access list, grants no
-- other account a right that changes it, and grants the service, or a group
-- its token holds, the right to read and run it.  The path that passed is
-- the one probed and answered, so what is checked is what is run, and the
-- check is made for each build, since a probe that passed is kept and the
-- nodes' access lists are not.  A refusal is 'HelperDistrusted', with the
-- check's words.  Any other process runs the helper where it is found
-- ('sandboxAvailability').
trustedAvailability :: (FilePath -> IO (Either String FilePath)) -> ProcessPrivilege -> Maybe FilePath -> IO (Either Unavailability (SandboxBackend, FilePath))
trustedAvailability check privilege helper = case (privilege, helper) of
  (CanStartAsAccount, Just path) -> check path >>= either (pure . Left . HelperDistrusted . T.pack) (sandboxAvailability . Just)
  _ -> sandboxAvailability helper

-- | Where a builder runs as a build slot's account, given what it runs in
-- besides the slot and whether the helper that starts it can be run:
-- through the helper's Windows backend, or, where it cannot, refused with
-- the reason ('slotBuildRefusal'), since a build slot never falls back to
-- running as the service.  A builtin runs in this process whatever the
-- placement, and is stopped only by an unavailability that holds for it
-- ('stopsBuilder').
slotPlacement :: BuilderKind -> SlotContainment -> Either Unavailability (SandboxBackend, FilePath) -> Either Text Placement
slotPlacement kind containment available = case available of
  -- The backend is the host's, which on Windows is the one that runs a
  -- slot.
  Right (_, helper) -> Right (PlacedInWindowsSandbox helper containment)
  Left cause
    | stopsBuilder kind cause -> Left (slotBuildRefusal cause)
    | otherwise -> Right PlacedUnsandboxed

-- | Whether a build's builder runs in a chroot of its own, as only a Linux
-- sandbox makes one.  The other placements, macOS's sandbox among them,
-- leave it the host's own filesystem.
runsInChroot :: Placement -> Bool
runsInChroot placement = case placement of
  PlacedInLinuxSandbox _ _ -> True
  PlacedInDarwinSandbox _ _ -> False
  PlacedInWindowsSandbox _ _ -> False
  PlacedUnsandboxed -> False

-- | Why a build is refused for the home directory it is told of, given the
-- shape of the environment, that directory and where the builder runs:
-- the directory exists, in a filesystem the builder shares with the host,
-- as upstream refuses it before the builder starts.  A program that
-- reads its settings from @HOME@ would find the host's there, which makes
-- the build impure.  A Windows build is told no such directory, and a
-- builder in a chroot does not see the host's.
homeRefusal :: EnvironmentShape -> FilePath -> Placement -> IO (Maybe Text)
homeRefusal shape home placement = case shape of
  WindowsEnvironment -> pure Nothing
  UnixEnvironment
    | runsInChroot placement -> pure Nothing
    | otherwise -> do
        absent <- nothingAt home
        pure (homeDirectoryMessage home <$ guard (not absent))

-- | The refusal of a build for its home directory that exists, in upstream's
-- words.
homeDirectoryMessage :: FilePath -> Text
homeDirectoryMessage home = "home directory \"" <> T.pack home <> "\" exists; please remove it to assure purity of builds without sandboxing"

-- | nova-nix's refusal of a spawned builder in a sandbox that would run as
-- root, which upstream has none of: a sandboxed build as root with no
-- build users ('rootRefusal').  It comes before 'placementFor' looks for
-- the sandbox, so that nothing is made, and a fallback to running
-- unsandboxed is no answer to it.
rootRefusalFor :: BuildConfig -> BuildContext -> Derivation -> IO (Maybe Text)
rootRefusalFor config context drv =
  case sandboxUse hostSandboxBackend (scMode (bcSandbox config)) (bxDrvPath context) drv of
    Right (Sandboxed _)
      | bcBuildUsers config == NoBuildUsers -> do
          root <- processIsRoot
          pure (rootRefusal <$ guard root)
    _ -> pure Nothing

-- | Run a derivation's spawned builder where 'placementFor' put it, as
-- whom it runs as.  Once the builder has succeeded, @continue@ runs with
-- where its outputs are.
runSpawnedBuilder :: BuildConfig -> BuildContext -> Derivation -> BuilderIdentity -> Placement -> FilePath -> [OutputPlan] -> (Written -> IO r) -> IO (Either BuilderFailure r)
runSpawnedBuilder config context drv identity placement buildDir plans continue = case placement of
  PlacedUnsandboxed -> unsandboxed
  PlacedInLinuxSandbox helper network -> runSandboxedBuild config context drv identity buildDir plans helper network continue
  PlacedInDarwinSandbox helper network -> runDarwinSandboxedBuild config context drv identity buildDir plans helper network continue
  PlacedInWindowsSandbox helper _ -> runWindowsSandboxedBuild config context drv identity buildDir plans helper continue
  where
    -- The builder runs where its directory and outputs are, so it is told
    -- of each where it is on disk.
    layout = BuildLayout (inPlace buildDir) [(opName p, inPlace (scratchPathOf config p)) | p <- plans]
    unsandboxed = case builderInvocation config drv layout of
      Left reason -> pure (Left (BuilderRefused reason))
      Right invocation -> do
        writeBuilderFiles identity invocation
        protections <- protectionsFor config drv
        ran <- endingBuildUser identity (runBuilderAs (buildLogger context) (bcTimeouts config) protections identity invocation)
        traverse (\() -> continue (Written (scratchPathOf config) (writableByOthers (outputOwnerOf identity) . scratchPathOf config) (outputOwnerOf identity) ReadInPlace)) ran

-- | What a derivation's builder is held to on this machine besides its
-- sandbox.
protectionsFor :: BuildConfig -> Derivation -> IO Protections
protectionsFor config drv = Protections (bcSyscallFilter config) (bcNewPrivileges config) <$> hostPersonalityFor (drvPlatform drv)

-- | Write the files a builder reads from its build directory, each given to
-- the build user the builder runs as, if it runs as one, as upstream gives
-- them.
writeBuilderFiles :: BuilderIdentity -> BuilderInvocation -> IO ()
writeBuilderFiles identity invocation = for_ (invFiles invocation) $ \(path, contents) -> do
  writeNewFile path contents
  for_ (buildUserOf identity) (`giveToBuildUser` path)

-- | Run a builder's process, and for a build user kill every process the
-- user has once it ends, however it ends, as upstream kills them before it
-- reads an output, so that nothing the builder left behind changes an
-- output while it is read or outlives the build.  A kill that fails fails
-- the build, whatever the builder did, as upstream's does.
endingBuildUser :: BuilderIdentity -> IO (Either BuilderFailure a) -> IO (Either BuilderFailure a)
endingBuildUser identity run = case identity of
  AsInvoker -> run
  AsBuildUser user -> do
    ran <- run `onException` killBuildUser user
    killed <- killBuildUser user
    pure (either (Left . BuilderNotEnded) (const ran) killed)

-- | Run an unsandboxed builder as whom it runs as: as the user nova-nix
-- runs as, through the process library on Windows ('runBuilder') and
-- elsewhere as upstream starts one ('runAsInvoker'), or as a build user
-- ('runAsBuildUser'), under the limits given, with the protections given,
-- which Windows has none of.
runBuilderAs :: Logger -> BuildTimeouts -> Protections -> BuilderIdentity -> BuilderInvocation -> IO (Either BuilderFailure ())
runBuilderAs logger limits protections identity invocation = case identity of
  AsInvoker
    | isWindows -> runBuilder logger limits invocation
    | otherwise -> started (runAsInvoker logger limits protections)
  AsBuildUser user -> started (runAsBuildUser logger limits protections user)
  where
    started run = do
      environment <- builderEnvironment invocation
      ran <- run (invProgram invocation) (invArgs invocation) (map TE.encodeUtf8 environment) (invWorkDir invocation)
      pure (either (Left . BuilderRefused) limitedExit ran)

-- | The ids a builder runs as outside its sandbox.
builderIdsOf :: BuilderIdentity -> IO BuilderIds
builderIdsOf identity = case identity of
  AsInvoker -> uncurry BuilderIds <$> invokingUserIds
  AsBuildUser user -> pure (BuilderIds (buUid user) (buGid user))

-- | Run a builder in the sandbox, in a chroot beside its build directory
-- ("Nix.Builder.Sandbox.Spawn") through the helper, then @continue@ with
-- each output where the builder wrote it, in the chroot, which is
-- removed once @continue@ ends: an output leaves the chroot only when it
-- is registered, as upstream's leaves its chroot last (@registerOutputs@ in
-- local-derivation-goal.cc at 2.24.9), so a check or an output that was
-- already valid never enters the store.  The builder sees its build directory
-- at @sandbox-build-dir@ and each output at its own path, which on disk is
-- that path beneath the chroot's root, upstream's @toRealPathChroot@
-- (@registerOutputs@ in local-derivation-goal.cc at 2.24.9).  The chroot is
-- in the store's state directory, so the move into the store is a rename
-- ('Nix.Store.moveCanonical').  The directory the builder sees is one inside
-- the build directory, made with it ('sandboxedBuildDir').  An
-- @--exec-wrapper@ launcher is bound into the chroot as a @sandbox-paths@
-- entry naming itself.
runSandboxedBuild :: BuildConfig -> BuildContext -> Derivation -> BuilderIdentity -> FilePath -> [OutputPlan] -> FilePath -> Network -> (Written -> IO r) -> IO (Either BuilderFailure r)
runSandboxedBuild config context drv identity outerBuildDir plans helper network continue = do
  paths <- buildSandboxPaths config drv
  closure <- sandboxPathsClosure config context paths
  namespace <- linuxNamespaceFor sandbox network
  resolvConf <- pastaResolvConfFor namespace
  case (,) <$> closure <*> resolvConf of
    Left reason -> pure (Left (BuilderSandboxFailed reason))
    Right (closurePaths, hostResolvConf) -> do
      let buildDir = sandboxedBuildDir outerBuildDir
      storeBytes <- filePathBytes (unStoreDir (bcStoreDir config))
      buildDirBytes <- filePathBytes buildDir
      seenBuildDir <- bytesFilePath (scBuildDir sandbox)
      inputBytes <- traverse (filePathBytes . storeFile) (Set.toAscList (bxInputs context))
      closureBytes <- traverse (filePathBytes . storeFile) closurePaths
      -- Each output's final path and the path it is written to are kept
      -- out of the chroot, as upstream keeps every known output path out
      -- (@startBuilder@ in local-derivation-goal.cc at 2.24.9).
      outputBytes <- traverse filePathBytes (Set.toAscList (Set.fromList (concat [[storeFile (opFinal p), scratchPathOf config p] | p <- plans])))
      builderIds <- builderIdsOf identity
      protections <- protectionsFor config drv
      chrooted <- withChroot (buildLogger context) outerBuildDir (buGid <$> buildUserOf identity) (chrootSkeleton storeBytes (scBuildDir sandbox) namespace hostResolvConf paths) $ \root -> do
        rootBytes <- filePathBytes root
        let seenLayout = BuildLayout (BuildPlace seenBuildDir buildDir) [(opName p, BuildPlace (scratchPathOf config p) (root <> scratchPathOf config p)) | p <- plans]
            planInputs environment =
              PlanInputs
                { piRoot = rootBytes,
                  piStoreDir = storeBytes,
                  piBuildDirSeen = scBuildDir sandbox,
                  piBuildDirOnDisk = buildDirBytes,
                  piInputs = inputBytes,
                  piSandboxPaths = paths,
                  piSandboxClosure = closureBytes,
                  piOutputs = outputBytes,
                  piEnvironment = environment,
                  piNamespace = namespace,
                  piCaFile = scCaFile sandbox,
                  piDevShmSize = scDevShmSize sandbox,
                  piDropGroups = scDropGroups sandbox,
                  piProtections = protections,
                  piBuilderIds = builderIds
                }
        case builderInvocation config drv seenLayout of
          Left reason -> pure (Left (BuilderRefused reason))
          Right invocation -> do
            environment <- builderEnvironment invocation
            case sandboxPlan (planInputs (map TE.encodeUtf8 environment)) of
              Left reason -> pure (Left (BuilderSandboxFailed reason))
              Right plan -> do
                writeBuilderFiles identity invocation
                ran <- endingBuildUser identity (runSandboxedBuilder (buildLogger context) (bcTimeouts config) (bxDrvPath context) helper (renderPlan plan) (helperOutcome StageExec setupStageName . setupFailureMessage plan) invocation)
                case ran of
                  Left failure -> pure (Left failure)
                  Right () -> do
                    -- No process is left in the build's PID namespace;
                    -- one outside it, handed a descriptor by a
                    -- fixed-output builder, may be.  The chroot is closed
                    -- to every other user before anything reads an output
                    -- there ('sealChroot').
                    sealed <- sealChroot root (unStoreDir (bcStoreDir config))
                    case sealed of
                      Left reason -> pure (Left (BuilderSandboxFailed reason))
                      Right open -> Right <$> continue (Written (\p -> root <> scratchPathOf config p) (pure . (`Set.member` open) . takeFileName . scratchPathOf config) (outputOwnerOf identity) ReadInPlace)
      pure (either (Left . BuilderSandboxFailed) id chrooted)
  where
    sandbox = bcSandbox config
    storeFile = storePathToFilePath (bcStoreDir config)

-- | The network namespace of a build in the Linux sandbox on a network
-- ('networkNamespace'), which looks at the host only for a fixed-output
-- build under @pasta-path@: for the program, found as upstream spawns a
-- program, a name without a slash looked up on @PATH@ and a relative path
-- taken from the working directory, for the TUN device, which the
-- proposal that adds @pasta-path@ upstream looks for as a path that
-- exists, without following a link, and for IPv6, whose addresses the
-- kernel lists in a file only where it has it.  A name not on @PATH@ is
-- passed on as it is, and the helper fails to execute it.
linuxNamespaceFor :: SandboxConfig -> Network -> IO NetworkNamespace
linuxNamespaceFor sandbox network = case (network, scPastaPath sandbox) of
  (HostNetwork, Just named) -> do
    path <- bytesFilePath named
    program <- filePathBytes =<< if any isPathSeparator path then makeAbsolute path else fromMaybe path <$> findExecutable path
    tun <- bool TunDeviceFound TunDeviceMissing <$> nothingAt tunDevicePath
    ipv6 <- bool HostIpv6Found HostIpv6Missing <$> nothingAt "/proc/net/if_inet6"
    pure (networkNamespace network (Just (PastaHost program tun ipv6)))
  _ -> pure (networkNamespace network Nothing)

-- | The device @pasta@ gives a namespace its interface with.
tunDevicePath :: FilePath
tunDevicePath = "/dev/net/tun"

-- | The host's @\/etc\/resolv.conf@ for a namespace @pasta@ connects, which
-- the build sees with @pasta@'s nameservers ('chrootSkeleton'): none where
-- the host has none, and a failure to read one that is there, as upstream
-- reads it.  No other namespace needs it.
pastaResolvConfFor :: NetworkNamespace -> IO (Either Text (Maybe ByteString))
pastaResolvConfFor namespace = case namespace of
  PastaNamespace _ _ -> do
    resolvConf <- bytesFilePath resolvConfPath
    missing <- nothingAt resolvConf
    if missing
      then pure (Right Nothing)
      else bimap (\(e :: IOException) -> "reading file '" <> T.pack resolvConf <> "': " <> T.pack (displayException e)) Just <$> try (BS.readFile resolvConf)
  _ -> pure (Right Nothing)

-- | A sandboxed build's @sandbox-paths@ entries: the setting's, and an
-- @--exec-wrapper@ launcher the build runs through, as an entry naming
-- itself.
buildSandboxPaths :: BuildConfig -> Derivation -> IO [SandboxPath]
buildSandboxPaths config drv = do
  launcherPaths <- case execWrapperFor config drv of
    SpawnThrough launcher -> (\bytes -> [SandboxPath bytes bytes RequiredPath]) <$> filePathBytes launcher
    _ -> pure []
  pure (scPaths (bcSandbox config) ++ launcherPaths)

-- | The closures of the @sandbox-paths@ entries whose source is in the
-- store, which the sandbox holds beside them
-- (@LocalDerivationGoal::startBuilder@ at 2.24.9,
-- @DerivationBuildingGoal::buildLocally@ at 2.36.0).  A source that names no
-- store path adds nothing.
sandboxPathsClosure :: BuildConfig -> BuildContext -> [SandboxPath] -> IO (Either Text [StorePath])
sandboxPathsClosure config context paths = do
  let inStore = [sp | entry <- paths, Right source <- [TE.decodeUtf8' (spSource entry)], Just sp <- [parseStorePathPrefix (bcStoreDir config) source]]
  fmap Set.toAscList <$> inputClosure (bxStore context) inStore

-- | The temporary directory a process takes from @TMPDIR@, as upstream
-- takes its own: the variable's value when it is set and not empty,
-- otherwise @\/tmp@.
temporaryDirIn :: EnvLookup -> BS.ByteString
temporaryDirIn found = case found of
  EnvValue value | not (BS.null value) -> value
  _ -> "/tmp"

-- | Run a builder under the macOS sandbox's profile, through the helper,
-- then @continue@ with each output where the builder wrote it.  macOS's
-- sandbox has no chroot: the builder sees its build directory and its
-- outputs where they are on disk, as an unsandboxed one does and as
-- upstream's does (@tmpDirInSandbox@ in unix-derivation-builder-impl.hh
-- at 2.36.0).  The profile
-- ('darwinProfile') names the store directory and the build directory
-- with their links resolved here, since macOS's sandbox matches a file by
-- its resolved path.  A derivation's impure host paths, and the refusals
-- of a path the profile cannot name, are upstream's
-- ('darwinPathsInSandbox', 'profileFilters').
runDarwinSandboxedBuild :: BuildConfig -> BuildContext -> Derivation -> BuilderIdentity -> FilePath -> [OutputPlan] -> FilePath -> Network -> (Written -> IO r) -> IO (Either BuilderFailure r)
runDarwinSandboxedBuild config context drv identity buildDir plans helper network continue = runExceptT $ do
  options <- liftEither (first BuilderSandboxFailed (darwinOptions (bxDrvPath context) drv))
  paths <- liftIO (buildSandboxPaths config drv)
  closurePaths <- ExceptT (first BuilderSandboxFailed <$> sandboxPathsClosure config context paths)
  storeBytes <- liftIO (filePathBytes (unStoreDir (bcStoreDir config)))
  realStore <- liftIO (resolvedPath storeBytes)
  buildBytes <- liftIO (filePathBytes buildDir)
  realBuild <- liftIO (resolvedPath buildBytes)
  realStoreDir <- liftIO (StoreDir <$> bytesFilePath realStore)
  let resolved = filePathBytes . storePathToFilePath realStoreDir
  inputBytes <- liftIO (traverse resolved (Set.toAscList (bxInputs context)))
  closureBytes <- liftIO (traverse resolved closurePaths)
  outputBytes <- liftIO (traverse (resolved . opScratch) plans)
  darwinPaths <-
    liftEither . first BuilderSandboxFailed $
      darwinPathsInSandbox
        DarwinPathInputs
          { dpiDrvPath = bxDrvPath context,
            dpiStoreDir = storeBytes,
            dpiRealStoreDir = realStore,
            dpiBuildDir = buildBytes,
            dpiRealBuildDir = realBuild,
            dpiSandboxPaths = paths,
            dpiSandboxClosure = closureBytes,
            dpiImpureHostDeps = doImpureHostDeps options,
            dpiAllowedImpureHostDeps = scAllowedImpureHostDeps (bcSandbox config),
            dpiInputs = inputBytes
          }
  filters <- ExceptT (first BuilderSandboxFailed <$> profileFilters (dpPaths darwinPaths))
  let layout = BuildLayout (inPlace buildDir) [(opName p, inPlace (scratchPathOf config p)) | p <- plans]
      profile =
        darwinProfile
          DarwinProfile
            { dprViolationLog = scViolationLog (bcSandbox config),
              dprNetwork = network,
              dprStoreDir = realStore,
              dprOutputs = outputBytes,
              dprPaths = filters,
              dprAncestry = dpAncestry darwinPaths,
              dprExtra = doExtraProfile options
            }
  invocation <- liftEither (first BuilderRefused (builderInvocation config drv layout))
  environment <- liftIO (builderEnvironment invocation)
  tmpDir <- liftIO $ case identity of
    AsInvoker -> pure realBuild
    AsBuildUser _ -> lookupEnvBytes (TE.encodeUtf8 envTmpDir) >>= resolvedPath . temporaryDirIn
  let buildUser = (\user -> BuilderIds (buUid user) (buGid user)) <$> buildUserOf identity
      plan = DarwinPlan realBuild profile buildUser (darwinParameters realBuild tmpDir (doLocalNetworking options)) (map TE.encodeUtf8 environment)
  liftIO (writeBuilderFiles identity invocation)
  ExceptT (endingBuildUser identity (runSandboxedBuilder (buildLogger context) (bcTimeouts config) (bxDrvPath context) helper (renderDarwinPlan plan) (helperOutcome DarwinStageExec darwinStageName . darwinSetupFailureMessage plan) invocation))
  liftIO (continue (Written (scratchPathOf config) (writableByOthers (outputOwnerOf identity) . scratchPathOf config) (outputOwnerOf identity) ReadInPlace))

-- | Run a builder as a build slot's account through the helper's Windows
-- backend, then @continue@ with each output, read from a copy
-- ('ReadFromCopy').
-- The builder works in the build directory, which was given to the slot
-- ('giveBuildDirToBuildUser'), and its environment is an unsandboxed
-- Windows builder's, its temporary directories the build directory.  Its
-- command line is the one an unsandboxed builder gets ('builderCommandLine').
-- The helper is started first and the slot's token and lock are handed to
-- it before the plan that names the token is written ('handOverSlot'),
-- which names no memory cap.  A step the helper reports failed fails the
-- build with its reason ('windowsHelperOutcome'), a program that cannot be
-- executed included.  Once the helper has ended the slot's logon is ended
-- ('endSlotLogon'), before anything the builder wrote is registered: a
-- build whose logon session is held by a process of the account that
-- outlived the build fails, and so does one whose account has another logon
-- session.  A slot with a process or another session is set aside when it
-- is released, which also does so for a build that did not get so far,
-- because it threw or was stopped ('withBuildUser').  A build whose own
-- session is still listed with no process of the account that the service
-- can open running stands, says so in its log, and its slot waits for the
-- session.  Each output of a build that stands is registered from a copy no
-- process has open ('ReadFromCopy'), however its slot's session ended, since
-- the sweep of the account's processes does not reach a process of another
-- account that may hold the output open.
runWindowsSandboxedBuild :: BuildConfig -> BuildContext -> Derivation -> BuilderIdentity -> FilePath -> [OutputPlan] -> FilePath -> (Written -> IO r) -> IO (Either BuilderFailure r)
runWindowsSandboxedBuild config context drv identity buildDir plans helper continue = runExceptT $ do
  user <- maybe (throwError (BuilderSandboxFailed noSlotMessage)) pure (buildUserOf identity)
  slot <- maybe (throwError (BuilderSandboxFailed noSlotMessage)) pure (buildUserSid user)
  buildBytes <- liftIO (filePathBytes buildDir)
  let layout = BuildLayout (inPlace buildDir) [(opName p, inPlace (scratchPathOf config p)) | p <- plans]
  invocation <- liftEither (first BuilderRefused (builderInvocation config drv layout))
  environment <- liftIO (builderEnvironment invocation)
  commandLine <- liftIO (filePathBytes (builderCommandLine (invProgram invocation) (invArgs invocation)))
  let planWith token =
        renderWindowsPlan
          WindowsPlan
            { windowsPlanBuildDir = buildBytes,
              windowsPlanToken = token,
              windowsPlanSlot = slot,
              windowsPlanCommandLine = commandLine,
              windowsPlanContainer = buildUserContainer user,
              windowsPlanMemoryCap = Nothing,
              windowsPlanEnvironment = map TE.encodeUtf8 environment
            }
      planFor child = fmap planWith <$> handOverSlot user child
  liftIO (writeBuilderFiles identity invocation)
  ran <- liftIO (endingBuildUser identity (runSandboxedBuilderWith (buildLogger context) (bcTimeouts config) (bxDrvPath context) helper planFor (windowsHelperOutcome buildBytes) invocation))
  ended <- liftIO (endLogonAfter user ran)
  liftIO (sayWhenSlotWaits (buildLogger context) slot ended)
  liftIO (setAsideIfProcessesRemain (buildLogger context) user ran)
  liftEither (withLogonEnd ran ended)
  liftIO (continue (Written (scratchPathOf config) (writableByOthers (outputOwnerOf identity) . scratchPathOf config) (outputOwnerOf identity) ReadFromCopy))
  where
    noSlotMessage = "a build in the Windows sandbox needs a build slot, and none was taken"

-- | Set a build user's slot aside where the builder step failed for
-- processes that remain, so that no later build is run as its account
-- ('quarantineSlot'), and say in the log, as a warning, why it could not
-- be where it could not: the build has failed either way.  A slot whose
-- account has another logon session once the build ended is set aside when
-- it is released.
setAsideIfProcessesRemain :: Logger -> BuildUser -> Either BuilderFailure a -> IO ()
setAsideIfProcessesRemain logger user ran = case ran of
  Left (BuilderNotEnded reason) -> quarantineSlot user reason >>= either (logWarning logger) pure
  _ -> pure ()

-- | End the slot's logon after the builder step ('endSlotLogon'), unless
-- the step already left processes of the account running or refused the
-- slot for them: they hold the logon's session, so a wait for it would
-- end the same way, and the slot is set aside for them.  The token is
-- closed when the slot is released either way.
endLogonAfter :: BuildUser -> Either BuilderFailure a -> IO (Either Text SlotEnd)
endLogonAfter user ran = case ran of
  Left (BuilderNotEnded _) -> pure (Right SlotEnded)
  Left (BuilderSlotRefused _) -> pure (Right SlotEnded)
  _ -> endSlotLogon user

-- | Say in the build's log that the slot waits for a logon session, given
-- the slot's account, where the logon ended so ('SlotWaits'): the build
-- stands, and the pool passes over the slot until Windows ends the session.
sayWhenSlotWaits :: Logger -> Sid -> Either Text SlotEnd -> IO ()
sayWhenSlotWaits logger account ended = case ended of
  Right (SlotWaits session) -> logMessage logger (slotWaitsMessage account session)
  _ -> pure ()

-- | The builder step's outcome given whether the slot's logon ended
-- ('endSlotLogon'): a build that ran to the end whose logon session was
-- held by a process of the account fails, as one whose processes remain
-- does, and one that failed already fails as it did.
withLogonEnd :: Either BuilderFailure a -> Either Text SlotEnd -> Either BuilderFailure a
withLogonEnd ran ended = case (ran, ended) of
  (Right _, Left reason) -> Left (BuilderNotEnded reason)
  _ -> ran

-- | Why the builder step of a build failed, with the exit code the
-- build reports.
data BuilderFailure
  = -- | The builder ran and ended unsuccessfully, as a builtin that threw
    -- does ('builtinFailed').  What it wrote is already in the build log,
    -- and the report adds the last lines of it only where the logger does
    -- not print the log, as upstream's does ('logTailReport').
    BuilderEnded !BuilderEnding
  | -- | The builder could not be started, for the reason given: a step of
    -- its setup failed, or its program or arguments cannot be passed on.
    BuilderRefused !Text
  | -- | The builder ended, and what it made is refused, as a fixed output
    -- is that its derivation's hash does not accept.
    BuilderOutputRefused !OutputRefusal
  | -- | The sandbox could not be made, for the reason given, in upstream's
    -- words ("Nix.Builder.Sandbox").
    BuilderSandboxFailed !Text
  | -- | The build user's processes could not all be killed once the
    -- builder ended, for the reason given ('killBuildUser'), or on Windows
    -- those the sandbox helper's sweep found remaining, or the logon session
    -- of the account that outlived the build ('endSlotLogon').
    BuilderNotEnded !Text
  | -- | The builder was not started, because the slot it was to run as was
    -- refused, for the reason given: a Windows helper found a process of
    -- the slot's account running before the build, or could not look
    -- ('SlotRefused').
    BuilderSlotRefused !Text
  | -- | The builder ran past a limit and was killed ("Nix.Builder.Timeout").
    BuilderPastLimit !TimedOut

-- | The stop a failed builder step reports.  A builder that ran and failed
-- is the derivation's build that cannot be done, in upstream's report of
-- it ('cannotBuildMessage'), and one a limit stopped is a build that timed
-- out, in upstream's words for that.  The other failures are reported as
-- they are, bare, exiting 1: a builder that could not be started, whose
-- sandbox could not be made or whose build user's processes could not be
-- killed is, as upstream reports it, an error raised while the build is
-- set up or finished, not a builder's status.
builderStop :: BuildContext -> Derivation -> BuilderFailure -> IO BuildStop
builderStop context drv failure = case failure of
  BuilderEnded ending -> do
    ended <- endingText hostStatusReading ending
    logTail <- bxLogReport context
    pure (BuilderFailed (builderFault drv) (TE.encodeUtf8 (cannotBuild ("builder " <> ended)) <> logTail) ending)
  BuilderRefused reason -> pure (BuildStop reason ordinaryFailureStatus)
  BuilderOutputRefused refusal -> pure (FixedOutputRefused refusal)
  BuilderSandboxFailed reason -> pure (BuildStop reason ordinaryFailureStatus)
  BuilderNotEnded reason -> pure (BuildStop reason ordinaryFailureStatus)
  BuilderSlotRefused reason -> pure (SlotUnusable reason)
  BuilderPastLimit timedOut -> pure (BuildTimedOut timedOut)
  where
    cannotBuild = cannotBuildMessage (bxDrvPath context) (Just drv)

-- | What upstream records of a builder that fails: a permanent failure
-- when it sandboxes the derivation, and a transient one, which it records
-- nothing of, otherwise.  Upstream sandboxes every derivation but a
-- fixed-output or an impure one, and nova-nix has no impure ones.
builderFault :: Derivation -> BuildFault
builderFault drv
  | isNothing (fixedOutput drv) = PermanentFault
  | otherwise = TransientFault

-- | How a builder that did not succeed ended.
data BuilderEnding
  = -- | It exited with this status.
    ExitedWith !Int
  | -- | A signal with this number ended it.
    SignalledBy !Int
  deriving (Eq, Show)

-- | How a platform reports a process that did not succeed, as one status.
data StatusReading
  = -- | A status below zero is the negative of the number of the signal
    -- that ended the process, as the process library reports one and as
    -- the sandbox helper, which ends on the builder's signal, leaves it.
    NegatedSignals
  | -- | A status is an exit code, whatever its sign: Windows has no
    -- signals, and a process that crashed exits with an error code such as
    -- @0xC0000005@, which a status of a signed integer holds as a negative
    -- number, printed as upstream prints it with @%d@.
    ExitCodes
  deriving (Eq, Show)

-- | How the status of a process that did not succeed is read on this
-- platform.
hostStatusReading :: StatusReading
hostStatusReading
  | isWindows = ExitCodes
  | otherwise = NegatedSignals

-- | How a builder ended, given its status that is not success, as the
-- platform reads one.
endingOfStatus :: StatusReading -> Int -> BuilderEnding
endingOfStatus reading status = case reading of
  NegatedSignals | status < 0 -> SignalledBy (negate status)
  _ -> ExitedWith status

-- | How a builder's exit leaves the build: not at all when it succeeded,
-- and otherwise by how it ended ('endingOfStatus').
builderExit :: ExitCode -> Either BuilderFailure ()
builderExit = \case
  ExitSuccess -> Right ()
  ExitFailure status -> Left (BuilderEnded (endingOfStatus hostStatusReading status))

-- | How the end of a builder that ran under its limits leaves the build:
-- as its exit does ('builderExit'), or failed for the limit it ran past.
limitedExit :: BuilderExit -> Either BuilderFailure ()
limitedExit = \case
  BuilderExited exit -> builderExit exit
  BuilderTimedOut timedOut -> Left (BuilderPastLimit timedOut)

-- | The exit code a build that ended so reports: a status as it is, and a
-- signal as the negative of its number.
endingStatus :: BuilderEnding -> Int
endingStatus = \case
  ExitedWith status -> status
  SignalledBy signal -> negate signal

-- | How upstream words a builder's end when it failed, on the platform
-- that reads statuses as given: the exit code it exited with
-- ('exitText'), or the signal that ended it with the system's description
-- of that signal.
endingText :: StatusReading -> BuilderEnding -> IO Text
endingText reading = \case
  ExitedWith status -> pure (exitText reading status)
  SignalledBy signal -> (\description -> "failed due to signal " <> T.pack (show signal) <> " (" <> description <> ")") <$> signalDescription signal

-- | How upstream words a builder's exit with a status, @failed with exit
-- code 3@, on the platform that reads statuses as the 'StatusReading'
-- says.  A Windows build's exit code has no @failed@ before it, as
-- upstream's Windows report has none: matching those words is the only
-- reason it differs from the others.
exitText :: StatusReading -> Int -> Text
exitText reading status = exitCodeWords <> T.pack (show status)
  where
    exitCodeWords = case reading of
      NegatedSignals -> "failed with exit code "
      ExitCodes -> "with exit code "

-- | Decode a derivation's builder path and arguments from their identity
-- bytes to the 'Text' the process-spawn boundary needs.  @Left@ names the
-- offending field.  The environment is decoded where 'attrsDelivery'
-- decides what of it reaches the builder as variables.
decodeBuilderStrings :: Derivation -> Either Text (Text, [Text])
decodeBuilderStrings drv = do
  builderText <- decodeSpawnField "the builder path" (drvBuilder drv)
  argTexts <- traverse (decodeSpawnField "a builder argument") (drvArgs drv)
  pure (builderText, argTexts)

-- | Decode one derivation string for the spawn, @what@ naming it in the
-- failure.
decodeSpawnField :: Text -> BS.ByteString -> Either Text Text
decodeSpawnField what bytes = case TE.decodeUtf8' bytes of
  Right t -> Right t
  Left _ -> Left ("cannot spawn builder: " <> what <> " contains invalid UTF-8")

-- | 'decodeSpawnField' for an environment variable.
decodeVariable :: Text -> BS.ByteString -> Either Text Text
decodeVariable name = decodeSpawnField ("environment variable '" <> name <> "'")

-- ---------------------------------------------------------------------------
-- Input validation
-- ---------------------------------------------------------------------------

-- | Rewrite a derivation string's store paths from their identity (the
-- canonical @\/nix\/store@ spelling) to where this machine actually keeps
-- them, at the spawn boundary. A no-op when the two coincide.
onStore :: BuildConfig -> Text -> Text
onStore config = maybe id (uncurry T.replace) (storeRewrite config)

-- | The replacement 'onStore' makes, when the two spellings differ.
storeRewrite :: BuildConfig -> Maybe (Text, Text)
storeRewrite config
  | storeDirText == defaultStoreDirText = Nothing
  | otherwise = Just (defaultStoreDirText <> "/", storeDirText <> "/")
  where
    storeDirText = T.pack (unStoreDir (bcStoreDir config))

-- | Check that all inputs needed to build a derivation are present in the
-- store, and return them: the input sources, then the input derivations'
-- requested outputs.
--
-- Input sources must be valid, as "Nix.Realise" makes them before it
-- builds, substituting each the store does not hold.  For input
-- derivations, the artifacts a build actually reads are their realized
-- OUTPUT paths, not the @.drv@ recipe files, so we resolve each requested
-- output (by reading the input @.drv@ the build driver materialized) and
-- validate those outputs.  "Nix.Realise" realizes a derivation's inputs
-- before it builds, so their outputs are present by the time it is
-- validated.
validateInputs :: BuildConfig -> Store -> Derivation -> IO (Either Text [StorePath])
validateInputs config store drv = do
  -- Check input sources
  srcResults <- mapM (isValid store) (drvInputSrcs drv)
  let missingSrcs = [sp | (sp, valid) <- zip (drvInputSrcs drv) srcResults, not valid]
  if not (null missingSrcs)
    then pure (Left ("missing input sources: " <> T.intercalate ", " (map formatSP missingSrcs)))
    else do
      resolved <- resolveInputOutputs config drv
      case resolved of
        Left err -> pure (Left err)
        Right requiredOutputs -> do
          outResults <- mapM (isValid store) requiredOutputs
          let missingOutputs = [sp | (sp, valid) <- zip requiredOutputs outResults, not valid]
          if not (null missingOutputs)
            then pure (Left ("missing input derivation outputs: " <> T.intercalate ", " (map formatSP missingOutputs)))
            else pure (Right (drvInputSrcs drv ++ requiredOutputs))

-- | Resolve each input derivation's requested output names to their store
-- paths by reading the input @.drv@ from the store.  @Left@ if an input @.drv@
-- cannot be read or names an output the derivation does not define.
resolveInputOutputs :: BuildConfig -> Derivation -> IO (Either Text [StorePath])
resolveInputOutputs config drv =
  runExceptT (concat <$> traverse resolveOne (Map.toList (drvInputDrvs drv)))
  where
    resolveOne (inputDrvPath, wantedOutputs) = do
      inputDrv <- ExceptT (readDrvFromStore config inputDrvPath)
      let outputMap = Map.fromList [(doName o, doPath o) | o <- drvOutputs inputDrv]
      liftEither (traverse (lookupOutput inputDrvPath outputMap) wantedOutputs)
    lookupOutput inputDrvPath outputMap name =
      case Map.lookup name outputMap of
        Just sp -> Right sp
        Nothing ->
          Left ("input derivation " <> formatSP inputDrvPath <> " has no output '" <> name <> "'")

-- | The closure of a build's inputs under the references the store records:
-- the paths besides its own outputs that an output may reference.  This is
-- upstream's @inputPaths@, the closures of the requested input outputs and
-- of the input sources (@DerivationGoal::inputsRealised@ in
-- derivation-goal.cc at 2.24.9, @DerivationBuildingGoal::tryToBuild@ in
-- derivation-building-goal.cc at 2.36.0).  An output that embeds a
-- dependency of a dependency must record it, or a collection deletes it
-- while the output still uses it.  As in upstream's, an input derivation's
-- @.drv@ is in it only when an input source reaches it.
--
-- A recorded reference that does not parse is a corrupt database, and fails
-- the build rather than dropping out of the scan.
inputClosure :: Store -> [StorePath] -> IO (Either Text (Set StorePath))
inputClosure store = runExceptT . closureUnder (ExceptT . recordedReferences store)

-- | The references the store records of a path, or why one does not
-- parse, which is a corrupt database.
recordedReferences :: Store -> StorePath -> IO (Either Text [StorePath])
recordedReferences store sp = traverse parseRecorded <$> queryReferences (stDB store) sp
  where
    parseRecorded text = case parseStorePath (stDir store) text of
      Just reference -> Right reference
      Nothing -> Left ("unparseable reference in store DB: " <> text)

-- | Every node reachable from the roots through the references lookup, the
-- roots included.  Each node is looked up once, so a reference cycle (the
-- outputs of one derivation may reference each other) ends.
closureUnder :: (Monad m, Ord a) => (a -> m [a]) -> [a] -> m (Set a)
closureUnder references = go Set.empty
  where
    go !seen [] = pure seen
    go !seen (node : pending)
      | Set.member node seen = go seen pending
      | otherwise = do
          referenced <- references node
          go (Set.insert node seen) (referenced ++ pending)

-- | Format a StorePath for error messages.
formatSP :: StorePath -> Text
formatSP sp = spHash sp <> "-" <> spName sp

-- ---------------------------------------------------------------------------
-- Environment
-- ---------------------------------------------------------------------------

-- | A path a build uses: where its builder is told it is, and where it is
-- on disk, which is where this process writes and reads it.  The two
-- differ when the builder's view of the filesystem is not this
-- process's.
data BuildPlace = BuildPlace
  { -- | The path as the builder is told of it.
    placeSeen :: !FilePath,
    -- | The path on disk.
    placeOnDisk :: !FilePath
  }
  deriving (Eq, Show)

-- | A path the builder is told of where it is on disk.
inPlace :: FilePath -> BuildPlace
inPlace path = BuildPlace path path

-- | Where a build's directory and its outputs are.
data BuildLayout = BuildLayout
  { -- | The build directory, upstream's @tmpDir@ on disk and
    -- @tmpDirInSandbox@ as the builder sees it
    -- (@initTmpDir@ in local-derivation-goal.cc at 2.24.9,
    -- @tmpDirInSandbox@ in chroot-derivation-builder.cc at 2.36.0).
    layoutBuildDir :: !BuildPlace,
    -- | Each output by name, at the path the builder writes it to.
    layoutOutputs :: ![(Text, BuildPlace)]
  }
  deriving (Eq, Show)

-- | How a spawned builder is started.
data BuilderInvocation = BuilderInvocation
  { -- | The program spawned: the builder, or the launcher that runs it.
    invProgram :: !FilePath,
    -- | Its arguments.
    invArgs :: ![String],
    -- | The build's environment, before the ambient variables a builder
    -- may inherit ('scrubAmbient').
    invEnv :: !(Map Text Text),
    -- | The ambient variables copied into it, the @impureEnvVars@
    -- carve-out, without those the environment sets after them
    -- ('setAfterImpureVars').
    invImpureVars :: ![Text],
    -- | The files written before it starts, at their paths on disk.
    invFiles :: ![(FilePath, BS.ByteString)],
    -- | The directory it is started in, on disk.
    invWorkDir :: !FilePath
  }
  deriving (Eq, Show)

-- | How a derivation's builder is started, given where the build's
-- directory and outputs are.  What the builder is told of, its arguments
-- and environment, names the build directory and each output as the
-- builder sees it, as upstream's environment names @tmpDirInSandbox@
-- (@initTmpDir@ and @writeStructuredAttrs@ in local-derivation-goal.cc at
-- 2.24.9, @initEnv@ in unix-derivation-builder.cc and
-- @DesugaredEnv::create@ in derivation-env-desugar.cc at 2.36.0); the
-- files it finds are written, and it is started, where the directory is
-- on disk.
--
-- Derivation strings are bytes, and spawning a process needs text, so
-- invalid UTF-8 in the builder, an argument or a variable refuses the
-- build rather than spawning a mangled one.  The builder and each
-- argument end at their first NUL, as exec takes them ('asExecString').
-- An attribute that reaches the builder as a file stays bytes
-- ('attrsDelivery').
builderInvocation :: BuildConfig -> Derivation -> BuildLayout -> Either Text BuilderInvocation
builderInvocation config drv layout = case (execWrapperFor config drv, decodeBuilderStrings drv) of
  (SpawnUnsupported system, _) ->
    Left ("no way to run a " <> system <> " builder on this machine; pass --exec-wrapper " <> system <> "=PATH to name a launcher for it")
  (_, Left errMsg) -> Left errMsg
  (spawn, Right (builderText, argTexts)) -> do
    let builderPath = T.unpack (asExecString (onStore config builderText))
        builderArgs = map (T.unpack . asExecString . buildRewrite config seenOutputs) argTexts
        -- Env still names the real builder - a launcher only
        -- changes what's spawned, not what the derivation says.
        (spawnPath, spawnArgs) = case spawn of
          SpawnThrough launcher -> (launcher, builderPath : builderArgs)
          _ -> (builderPath, builderArgs)
        -- Only a fixed-output derivation's impureEnvVars reach
        -- the spawn.  Upstream passes them to a derivation whose
        -- type is not sandboxed (initEnv in local-derivation-goal.cc
        -- at 2.24.9, unix-derivation-builder.cc at 2.36.0): a
        -- fixed-output one, or an impure one
        -- (DerivationType::isSandboxed and BasicDerivation::type in
        -- derivations.cc at 2.24.9, derivation::Type::isSandboxed and
        -- derivation::type there at 2.36.0), which takes the
        -- impure-derivations experimental feature nova-nix does
        -- not implement.
        impureVars delivery = case kind of
          FixedOutputDerivation -> adImpureEnvVars delivery
          OrdinaryDerivation -> Right []
    delivery <- attrsDelivery config drv (placeSeen buildDir) seenOutputs
    passed <- impureVars delivery
    Right
      BuilderInvocation
        { invProgram = spawnPath,
          invArgs = spawnArgs,
          invEnv = buildEnvironment hostEnvironment config kind (adEnv delivery) builderPath (placeSeen buildDir),
          invImpureVars = filter (`notElem` setAfterImpureVars hostEnvironment) passed,
          invFiles = [(placeOnDisk buildDir </> name, bytes) | (name, bytes) <- adFiles delivery],
          invWorkDir = placeOnDisk buildDir
        }
  where
    buildDir = layoutBuildDir layout
    seenOutputs = [(name, placeSeen place) | (name, place) <- layoutOutputs layout]
    kind = derivationKind drv

-- | Replace each output's @builtins.placeholder@ sentinel with its
-- build-time path (the same value @$out@ carries).  The args, the
-- environment and the files attributes reach the builder as
-- ('attrsDelivery') are rewritten; the builder path is left alone, as
-- upstream Nix leaves it.
rewritePlaceholders :: [(Text, FilePath)] -> Text -> Text
rewritePlaceholders outputDirs value =
  foldr (uncurry T.replace) value (placeholderRewrites outputDirs)

-- | The replacements 'rewritePlaceholders' makes, one per output.
placeholderRewrites :: [(Text, FilePath)] -> [(Text, Text)]
placeholderRewrites outputDirs = [(hashPlaceholder name, T.pack path) | (name, path) <- outputDirs]

-- | The build's rewrite of a derivation string: store paths to where this
-- machine keeps them, then each output's placeholder to its build-time
-- path.  'onStore' goes first, so nothing a placeholder expands to is
-- rewritten a second time.
buildRewrite :: BuildConfig -> [(Text, FilePath)] -> Text -> Text
buildRewrite config outputDirs = rewritePlaceholders outputDirs . onStore config

-- | 'buildRewrite' over bytes, for an attribute that reaches the builder
-- as a file and so need not be text.  The replacements go in the order
-- 'buildRewrite' makes them ('rewritePlaceholders' folds from the right),
-- and on UTF-8 the two agree: an encoded needle matches only at a
-- character boundary.
buildRewriteBytes :: BuildConfig -> [(Text, FilePath)] -> BS.ByteString -> BS.ByteString
buildRewriteBytes config outputDirs =
  rewriteBytes
    [ (TE.encodeUtf8 from, TE.encodeUtf8 to)
    | (from, to) <- maybeToList (storeRewrite config) <> reverse (placeholderRewrites outputDirs)
    ]

-- | Apply a build-time rewrite to an environment's names as well as its
-- values.  Upstream rewrites the whole @name=value@ string (@runChild@ in
-- local-derivation-goal.cc at 2.24.9, unix-derivation-builder.cc at
-- 2.36.0), so a placeholder in a dynamic attribute name is substituted
-- too; rewriting only the values would hand the builder a variable whose
-- name still held the sentinel.
rewriteEnv :: (Text -> Text) -> Map Text Text -> Map Text Text
rewriteEnv rewrite = Map.fromList . map rewritePair . Map.toList
  where
    rewritePair (name, value) = (rewrite name, rewrite value)

-- | What a builder receives of its derivation beyond the builder path and
-- arguments.
data AttrsDelivery = AttrsDelivery
  { -- | Variables the derivation contributes to the environment.
    adEnv :: !(Map Text Text),
    -- | Files the builder finds in its build directory when it starts,
    -- by name in that directory.
    adFiles :: ![(FilePath, BS.ByteString)],
    -- | The @impureEnvVars@ attribute, which matters only to a fixed-output
    -- derivation, so a malformed one fails only such a build, as upstream.
    adImpureEnvVars :: !(Either Text [Text])
  }
  deriving (Eq, Show)

-- | How the derivation's attributes reach the builder: as environment
-- variables, outputs included, or for a derivation carrying structured
-- attributes, as @.attrs.json@ and @.attrs.sh@ in the build directory
-- named by two variables, with no attribute and no output in the
-- environment (upstream's @initTmpDir@ and @writeStructuredAttrs@,
-- local-derivation-goal.cc at 2.24.9).
--
-- Without structured attributes, each attribute @passAsFile@ names
-- ('splitPassAsFile') is written to a file in the build directory instead,
-- holding the bytes its variable would have held, and @\<name\>Path@
-- names the file.  An attribute that is itself called @\<name\>Path@
-- keeps its own value, as it does upstream, where it is assigned later.
-- The variable joins the build directory and the file name with the
-- platform's separator where upstream writes @\/@, so on Windows it is
-- spelled as @NIX_BUILD_TOP@ is.  Structured attributes need no such
-- escape from the environment, and upstream ignores @passAsFile@ there.
--
-- The build's rewrite ('buildRewrite') applies to the shell file's text
-- as upstream applies it, after rendering; the JSON file's strings take it
-- before they are escaped, so a store directory holding backslashes still
-- yields JSON.
--
-- The build directory and the outputs are given where the builder sees
-- them, and the files are named in that directory, so they can be
-- written wherever it is on disk.
attrsDelivery :: BuildConfig -> Derivation -> FilePath -> [(Text, FilePath)] -> Either Text AttrsDelivery
attrsDelivery config drv buildDir outputDirs = case Map.lookup structuredAttrsKey env of
  Nothing -> do
    let (variables, passed) = splitPassAsFile env
        pathVars = Map.fromList [(name <> passedFileVarSuffix, T.pack (buildDir </> passedFileName name)) | name <- Map.keys passed]
    decoded <- Map.traverseWithKey decodeVariable variables
    Right
      AttrsDelivery
        { adEnv = unionEnvs [Map.withoutKeys outputEnv (Map.keysSet passed), rewriteEnv rewrite (unionEnvs [decoded, pathVars])],
          adFiles = [(passedFileName name, passedContents name value) | (name, value) <- Map.toList passed],
          -- Read from the whole environment, as upstream's getStringsAttr
          -- reads it, so passing the attribute as a file does not drop it.
          adImpureEnvVars = T.words <$> decodeVariable envImpureEnvVars (Map.findWithDefault "" envImpureEnvVars env)
        }
  Just encodedBytes -> do
    encoded <- decodeVariable structuredAttrsKey encodedBytes
    attrs <- first (("cannot process " <> structuredAttrsKey <> " attribute of '" <> formatDrvName drv <> "': ") <>) (decodeStructuredAttrs encoded)
    let prepared = withOutputPlaceholders (map fst outputDirs) attrs
    Right
      AttrsDelivery
        { adEnv =
            Map.fromList
              [ (envNixAttrsJsonFile, T.pack (buildDir </> attrsJsonFileName)),
                (envNixAttrsShFile, T.pack (buildDir </> attrsShellFileName))
              ],
          adFiles =
            [ (attrsJsonFileName, renderAttrsJson rewrite prepared),
              (attrsShellFileName, TE.encodeUtf8 (rewrite (renderAttrsShell prepared)))
            ],
          adImpureEnvVars = fromMaybe [] <$> stringsAttr envImpureEnvVars attrs
        }
  where
    env = drvEnv drv
    rewrite = buildRewrite config outputDirs
    outputEnv = Map.fromList [(name, T.pack path) | (name, path) <- outputDirs]
    -- An output's variable is the path it is written to, which is not
    -- the derivation's value when that output is already valid, so its
    -- file holds the same path.
    passedContents name value =
      maybe (buildRewriteBytes config outputDirs value) (TE.encodeUtf8 . T.pack) (lookup name outputDirs)

-- | Upstream's @passAsFile@: split off the attributes the @passAsFile@
-- attribute names, as files rather than variables, leaving the rest.  A
-- name with no attribute behind it is ignored, and @passAsFile@ itself
-- stays a variable unless it names itself.  Names are compared as bytes,
-- as upstream compares them.
splitPassAsFile :: Map Text BS.ByteString -> (Map Text BS.ByteString, Map Text BS.ByteString)
splitPassAsFile env = (variables, passed)
  where
    named = Set.fromList (attrTokens (Map.findWithDefault "" envPassAsFile env))
    (passed, variables) = Map.partitionWithKey (\name _ -> Set.member (TE.encodeUtf8 name) named) env

-- | Upstream's @tokenizeString@ with its default separators: the
-- non-empty runs between 'tokenSeparators'.
attrTokens :: BS.ByteString -> [BS.ByteString]
attrTokens = filter (not . BS.null) . BS.splitWith (`BS.elem` tokenSeparators)

-- | The file an attribute passed as a file is written to: upstream's
-- @.attr-@ and the SHA-256 of the attribute's name in Nix base-32, so
-- whatever the name holds, the file is one entry of the build directory.
passedFileName :: Text -> FilePath
passedFileName name = T.unpack (passedFilePrefix <> Nix32.encode (sha256Digest (TE.encodeUtf8 name)))

-- | Which platform's environment a builder is given.
data EnvironmentShape
  = -- | Linux and macOS: the environment upstream gives a builder, in the
    -- layers 'buildEnvironment' describes.
    UnixEnvironment
  | -- | Windows: nova-nix's own, in which the derivation's variables win
    -- over every standard one, @USERPROFILE@ is the build directory and
    -- @SOURCE_DATE_EPOCH@ is fixed, and none of the variables upstream
    -- sets for a builder after the derivation's is set.
    WindowsEnvironment
  deriving (Eq, Show)

-- | The environment this platform gives a builder.
hostEnvironment :: EnvironmentShape
hostEnvironment
  | isWindows = WindowsEnvironment
  | otherwise = UnixEnvironment

-- | Whether a derivation's output is fixed in advance by the hash its
-- derivation declares, which a Linux or macOS builder is told of
-- ('buildEnvironment').
data DerivationKind
  = -- | Its output is fixed by a hash its derivation declares.
    FixedOutputDerivation
  | -- | Its output is not.
    OrdinaryDerivation
  deriving (Eq, Show)

-- | The kind of a derivation.
derivationKind :: Derivation -> DerivationKind
derivationKind drv = maybe OrdinaryDerivation (const FixedOutputDerivation) (fixedOutput drv)

-- | The process environment of a builder, given the shape the platform
-- gives it, the configuration, the kind of derivation, the derivation's
-- contribution ('adEnv'), the builder's path and the build directory as
-- the builder sees it.
--
-- On Linux and macOS it is upstream's, which sets its variables in an
-- order that decides which wins.  @PATH@ ('pathNotSet'), @HOME@
-- ('homelessShelter'), @NIX_STORE@ and @NIX_BUILD_CORES@ come first, so the
-- derivation's own variables win over them.  Then come the derivation's,
-- and after them the build directory's, which are @NIX_BUILD_TOP@, the four
-- temporary directories and @PWD@, and @NIX_OUTPUT_CHECKED@ for a
-- fixed-output derivation, which win over them.  A fixed-output build's
-- @impureEnvVars@ come next, as 'builderEnvironment' adds them, and win
-- over those; and last come 'closingVariables', which no other wins over
-- ('setAfterImpureVars').  A Unix builder is given no @SOURCE_DATE_EPOCH@.
--
-- On Windows the derivation's variables win over every standard one, which
-- are the build directory's, @USERPROFILE@ as the build directory, the
-- store, the cores, 'buildPath' and 'sourceDateEpochValue'.
buildEnvironment ::
  EnvironmentShape ->
  BuildConfig ->
  DerivationKind ->
  Map Text Text ->
  FilePath ->
  FilePath ->
  Map Text Text
buildEnvironment shape config kind derivationEnv builderPath buildDir = case shape of
  UnixEnvironment ->
    unionEnvs
      [ Map.fromList (buildDirectoryVariables <> [(envPwd, dir)] <> outputChecked <> closingVariables),
        derivationEnv,
        Map.fromList ((envHome, T.pack homelessShelter) : sharedVariables)
      ]
  WindowsEnvironment ->
    unionEnvs
      [ derivationEnv,
        Map.fromList (buildDirectoryVariables <> [(envUserProfile, dir), (envSourceDateEpoch, sourceDateEpochValue)] <> sharedVariables)
      ]
  where
    dir = T.pack buildDir
    buildDirectoryVariables = [(name, dir) | name <- [envNixBuildTop, envTmpDir, envTempDir, envTmp, envTemp]]
    sharedVariables =
      [ (envNixStore, T.pack (unStoreDir (bcStoreDir config))),
        (envNixBuildCores, T.pack (show (bcCores config))),
        (envPath, buildPath shape builderPath)
      ]
    outputChecked = case kind of
      FixedOutputDerivation -> [(envNixOutputChecked, nixOutputCheckedValue)]
      OrdinaryDerivation -> []

-- | The variables a build's environment sets after its @impureEnvVars@, so
-- that one of them naming such a variable changes nothing: on Linux and
-- macOS 'closingVariables', and on Windows none, where an
-- @impureEnvVars@ variable wins over everything.
setAfterImpureVars :: EnvironmentShape -> [Text]
setAfterImpureVars shape = case shape of
  UnixEnvironment -> map fst closingVariables
  WindowsEnvironment -> []

-- | Union environment maps left to right (an earlier map's variable wins).
-- On Windows environment names are one case-insensitive namespace, so
-- displacement folds names by per-character uppercase - matching the
-- kernel's env-name comparison - and the winner keeps its own spelling:
-- a build's @PATH@ must displace an inherited @Path@, or both would land
-- in the child's environment block and which one the child sees would be
-- runtime-dependent.  On Unix names are distinct by case and this is
-- 'Map.unions'.
unionEnvs :: [Map Text Text] -> Map Text Text
unionEnvs envs
  | isWindows =
      let foldName = T.map toUpper
          folded =
            [ Map.fromList [(foldName name, (name, val)) | (name, val) <- Map.toList env]
            | env <- envs
            ]
       in Map.fromList (Map.elems (Map.unions folded))
  | otherwise = Map.unions envs

-- | The ambient environment a builder is allowed to see.  Everything
-- else is scrubbed: upstream builds in a cleared environment (its
-- initEnv begins with @env.clear()@ and the child is exec'd with
-- exactly that block), so an undeclared ambient variable reaching a
-- build embeds machine-specific data in its output - undermining the
-- reproducibility a build is meant to have.
--
-- On Unix the allowance is empty.  A Windows process block cannot be:
-- 'windowsAmbientAllowlist' names what passes through, COMSPEC is
-- synthesized from the allowed SystemRoot, and PATHEXT is pinned to
-- 'pathextValue'.  Names compare case-insensitively on Windows, so the
-- allowlist matches by folded name and a passed variable keeps its
-- ambient spelling.
scrubAmbient :: Map Text Text -> Map Text Text
scrubAmbient ambient
  | not isWindows = Map.empty
  | otherwise =
      let foldName = T.map toUpper
          folded = Map.fromList [(foldName name, (name, val)) | (name, val) <- Map.toList ambient]
          allowed = Map.fromList [pair | key <- windowsAmbientAllowlist, Just pair <- [Map.lookup key folded]]
          synthesized =
            Map.fromList $
              (envPathext, pathextValue)
                : [ (envComspec, root <> "\\System32\\cmd.exe")
                  | Just (_, root) <- [Map.lookup systemRootKey folded]
                  ]
       in unionEnvs [allowed, synthesized]

-- | Construct the build PATH from the shape of the environment and the
-- builder's location.  On Linux and macOS it is 'pathNotSet', as upstream
-- Nix's is.  On Windows it includes the builder's directory, its sibling
-- @usr\/bin@ (for MSYS2 coreutils bundled with Git for Windows), and
-- 'windowsSystemDirs', which follow it even when the builder's directory
-- is a store path.
--
-- A builder whose directory depends on the working directory, a bare
-- name or a relative path such as @./tools/bash@, adds no directory: the
-- working directory is the build directory, so a file dropped there
-- would resolve ahead of every tool.
buildPath :: EnvironmentShape -> FilePath -> Text
buildPath shape builderPath = case shape of
  WindowsEnvironment -> T.intercalate ";" (map T.pack (builderDirs ++ windowsSystemDirs))
  UnixEnvironment -> pathNotSet
  where
    builderDir = takeDirectory builderPath
    builderDirs
      | independentOfWorkDir builderDir = [builderDir, takeDirectory builderDir </> "usr" </> "bin"]
      | otherwise = []

-- | Whether a directory names one place whatever the working directory:
-- absolute, or, on Windows, rooted on the working directory's drive.
independentOfWorkDir :: FilePath -> Bool
independentOfWorkDir dir = isAbsolute dir || maybe False (isPathSeparator . fst) (uncons dir)

-- ---------------------------------------------------------------------------
-- Process execution
-- ---------------------------------------------------------------------------

-- | Run the builder process on Windows, through the process library,
-- handing what it writes to the logger a line at a time
-- ('streamBuildLog'), and report how it exited, or the limit it ran past,
-- for which its job is ended, as an interrupt ends it.
--
-- Its standard output and standard error are one pipe ('openLogPipe'),
-- so the log holds both in the order the builder wrote them, as
-- upstream's does.  Its standard input is a pipe this process closes
-- as soon as the builder is spawned, so a read sees end-of-file.
--
-- The child's environment is exactly the build environment plus
-- 'scrubAmbient'\'s allowance - the ambient environment does not flow
-- through ('builderProcessEnv').  It runs unsandboxed, with the
-- filesystem and the network in reach; 'runSandboxedBuilder' runs a
-- sandboxed one.
--
-- 'invImpureVars' is the impureEnvVars carve-out: the names a
-- fixed-output derivation listed (empty otherwise), each copied from
-- the ambient environment - the EMPTY STRING when
-- absent, not omitted, matching upstream's @getEnv(i).value_or("")@.
-- Upstream writes these after the derivation's own values, so they win
-- over them, and on Linux and macOS before 'closingVariables', which
-- 'builderInvocation' therefore leaves them out of.  Names match exactly,
-- as upstream's do.
runBuilder :: Logger -> BuildTimeouts -> BuilderInvocation -> IO (Either BuilderFailure ())
runBuilder logger limits invocation = do
  envList <- builderProcessEnv invocation
  let spawnWith toLog =
        (mkBuilderProcess (invProgram invocation) (invArgs invocation))
          { Proc.cwd = Just (invWorkDir invocation),
            Proc.env = Just envList,
            Proc.std_in = Proc.CreatePipe,
            -- The spawn closes this process's copy of the write end, so
            -- the builder's tree holds the only ones and its exit ends
            -- the log.
            Proc.std_out = Proc.UseHandle toLog,
            Proc.std_err = Proc.UseHandle toLog,
            -- Wrap the builder's whole process tree in a Win32 job with
            -- kill-on-job-close.  Without it, a builder's grandchildren
            -- (bash -> make -> cc, or anything cmd.exe spawns) outlive an
            -- interrupt: terminateProcess reaches only the direct child,
            -- so the tree is orphaned and keeps running.  With the job,
            -- terminateProcess becomes TerminateJobObject and reaps the
            -- tree.  A process the builder leaves running, a daemonizing
            -- grandchild among them, is ended once the builder has ended,
            -- as upstream ends a build's leftover processes ('reapJob').
            -- The job also ends a process at an unhandled exception
            -- without Windows Error Reporting ("Nix.Builder.Job").
            Proc.use_process_jobs = True
          }
      closePipe (fromBuilder, toLog) = System.IO.hClose fromBuilder *> System.IO.hClose toLog
  ended <-
    bracket openLogPipe closePipe $ \(fromBuilder, toLog) ->
      Proc.withCreateProcess (spawnWith toLog) $ \stdinEnd _ _ process -> do
        -- Before the builder's input ends, so a builder that reads it to
        -- the end runs on in a job with the limit in place.
        dieOnUnhandledException process
        for_ stdinEnd System.IO.hClose
        -- The builder has ended once its log has and its own process has
        -- exited, a wait the limits hold too; then its job is ended, so
        -- whatever it left running ends, as 'runAsInvoker' kills the
        -- builder's process group once its log has ended, and the build
        -- unwinds only once every process of the job has exited, however
        -- it ended: ending a job only starts its processes' end.  A limit
        -- ends the job through the same end, which learns the job's
        -- processes before it ends them.  A build that unwinds for an
        -- exception waits for them too, but a second exception, as a
        -- second interrupt, ends that wait: a process whose exit is held
        -- up, by a write to a file system that no longer answers, would
        -- otherwise hold the interrupted build for as long, and it has
        -- been ended all the same.  What the end itself failed at does not
        -- take the place of the exception the build unwinds for.
        withJobEnd process $ \job ->
          ( do
              logged <- streamBuildLog limits StartWithCopy (endJob job) (AwaitedBy (awaitBuilderExit process)) fromBuilder logger
              exitCode <- reapJob job
              pure (either BuilderTimedOut (const (BuilderExited exitCode)) logged)
          )
            `onException` (try (reapJob job) :: IO (Either IOException ExitCode))
  pure (limitedExit ended)

-- | A builder's string as exec takes it, a C string: its text up to the
-- first NUL, as upstream's execve takes each argument and each
-- @NAME=VALUE@ entry it builds (stringsToCharPtrs in util.cc at 2.24.9 and
-- 2.34.9, and @runChild@ in local-derivation-goal.cc at 2.24.9).  Cut
-- here, a NUL reaches neither the process library, which refuses one in an
-- environment entry and on Windows would end an entry or the command line
-- at it, nor the sandbox helper's plan.
asExecString :: Text -> Text
asExecString = T.takeWhile (/= '\0')

-- | The environment a builder process gets, as the entries of its exec:
-- the invocation's, the @impureEnvVars@ carve-out over it, and
-- 'scrubAmbient'\'s allowance under it ('runBuilder'), each @NAME=VALUE@
-- ending at its first NUL ('asExecString').
builderEnvironment :: BuilderInvocation -> IO [Text]
builderEnvironment invocation = do
  systemEnv <- System.Environment.getEnvironment
  let systemMap = Map.fromList [(T.pack k, T.pack v) | (k, v) <- systemEnv]
      impureAllowance =
        Map.fromList [(var, Map.findWithDefault "" var systemMap) | var <- invImpureVars invocation]
  -- Impure carve-out wins, then build env, displacing case variants on
  -- Windows; the scrubbed ambient allowance fills underneath.
  pure [asExecString (name <> "=" <> value) | (name, value) <- Map.toList (unionEnvs [impureAllowance, invEnv invocation, scrubAmbient systemMap])]

-- | 'builderEnvironment' as the process library takes one: a name and a
-- value, which it joins with @=@.  An entry with no @=@, which a name
-- holding a NUL leaves, is one it cannot pass, and is left out; upstream
-- passes it, and no getenv finds a variable in it.  The sandbox helper,
-- and on Linux and macOS the start of an unsandboxed builder
-- ('runAsInvoker'), pass every entry as it is.
builderProcessEnv :: BuilderInvocation -> IO [(String, String)]
builderProcessEnv invocation = mapMaybe asPair <$> builderEnvironment invocation
  where
    asPair entry = case T.breakOn "=" entry of
      (name, rest) | Just (_, value) <- T.uncons rest -> Just (T.unpack name, T.unpack value)
      _ -> Nothing

-- | Run a builder through the sandbox helper ('runHelperWith'), given the
-- logger its lines go to, the limits it runs under, the derivation it
-- builds, the plan as the helper reads it, with the builder's environment
-- in it ('builderEnvironment'), and how a run is read for the program it
-- executes ('helperOutcome').  A program that cannot be executed in the
-- sandbox is written to the build log as an error and ends the builder
-- with a failure status, as it does outside the sandbox ('runAsInvoker').
-- A helper that ends before it says the sandbox is set up, reporting no
-- failed step, fails the build in upstream's words for a child that ends
-- so ('setupEndedMessage').
--
-- A run a limit stopped fails for the limit, whatever the helper made of
-- the builder's end, unless the helper says a process of a Windows slot's
-- account outlived the build, or was running before it and kept the
-- builder from starting: those keep their own failures, for which the slot
-- is set aside.  A builder that never started is no builder a limit
-- stopped, and upstream's worker fails a build whose user's processes it
-- cannot kill with that error, not with the timeout.
runSandboxedBuilder :: Logger -> BuildTimeouts -> StorePath -> FilePath -> BS.ByteString -> (BS.ByteString -> Either Text () -> SandboxSetup -> ExitCode -> BS.ByteString -> HelperOutcome) -> BuilderInvocation -> IO (Either BuilderFailure ())
runSandboxedBuilder logger limits drvPath helper plan = runSandboxedBuilderWith logger limits drvPath helper (\_ -> pure (Right plan))

-- | 'runSandboxedBuilder' with the plan made once the helper has started,
-- from its process ('runHelperWith').
runSandboxedBuilderWith :: Logger -> BuildTimeouts -> StorePath -> FilePath -> (Proc.ProcessHandle -> IO (Either Text BS.ByteString)) -> (BS.ByteString -> Either Text () -> SandboxSetup -> ExitCode -> BS.ByteString -> HelperOutcome) -> BuilderInvocation -> IO (Either BuilderFailure ())
runSandboxedBuilderWith logger limits drvPath helper planFor outcomeOf invocation = do
  program <- filePathBytes (invProgram invocation)
  run <- runHelperWith logger limits helper planFor (invWorkDir invocation) (invProgram invocation : invArgs invocation)
  case (outcomeOf program (hrDelivered run) (hrSetup run) (hrExit run) (hrStatus run), hrTimedOut run) of
    (ProcessesRemain reason, _) -> pure (Left (BuilderNotEnded reason))
    (SlotRefused reason, _) -> pure (Left (BuilderSlotRefused reason))
    (_, Just timedOut) -> pure (Left (BuilderPastLimit timedOut))
    (SetupIncomplete reason, Nothing) -> pure (Left (BuilderSandboxFailed reason))
    (SetupEnded exit written, Nothing) -> do
      ended <- case exit of
        ExitSuccess -> pure Nothing
        ExitFailure status -> Just <$> endingText hostStatusReading (endingOfStatus hostStatusReading status)
      pure (Left (BuilderSandboxFailed (setupEndedMessage (storePathToText defaultStoreDir drvPath) ended written)))
    (ProgramNotExecuted errno, Nothing) -> Left (BuilderEnded (ExitedWith childErrorStatus)) <$ logOutput logger (execFailureOutput program errno)
    (BuilderRan exit, Nothing) -> pure (builderExit exit)

-- | Create the appropriate process spec for the builder.
--
-- On Windows, cmd.exe uses its own command line parser - @\/c@ takes a
-- raw command string, not individually-quoted arguments.  GHC's 'Proc.proc'
-- wraps each arg in double quotes for the @CommandLineToArgvW@ convention,
-- but cmd.exe doesn't use that convention, so a derivation like:
--
-- @
-- derivation { builder = "cmd.exe"; args = [ "\/c" "echo Hello" ]; ... }
-- @
--
-- would fail because GHC quotes @echo Hello@ as @\"echo Hello\"@, and
-- cmd.exe tries to find an executable literally named @\"echo Hello\"@.
--
-- Fix: when the builder is cmd.exe with @\/c@, use 'Proc.shell' which
-- passes the command string directly to @cmd.exe \/c@ without quoting.
-- For all other builders, use 'Proc.proc' (standard @CommandLineToArgvW@).
mkBuilderProcess :: FilePath -> [String] -> Proc.CreateProcess
mkBuilderProcess builder args
  | isWindows,
    isCmdExe builder,
    Just cmdString <- extractCmdString args =
      Proc.shell cmdString
  | otherwise = Proc.proc builder args

-- | The command line a builder starts with on Windows, as the process
-- library writes it for 'mkBuilderProcess': the program and each argument
-- quoted as @CommandLineToArgvW@ reads them back ('windowsQuoted'); for a
-- batch file, with each argument quoted as @cmd.exe@ reads it
-- ('cmdExeQuoted'); and for @cmd.exe@ with @\/c@, the rest of the
-- arguments joined with spaces and no quotes, which is how @cmd.exe@ reads
-- what follows its @\/c@.  The sandbox helper starts a build slot's builder
-- with this line, so a build in a slot and one outside it give the builder
-- the same arguments; the library builds its own line inside the call that
-- starts the process and exports neither it nor the quoting.  A slot's
-- @cmd.exe@ builder runs the @cmd.exe@ the derivation names, where the
-- library runs the machine's command interpreter in its place.
builderCommandLine :: FilePath -> [String] -> String
builderCommandLine builder args
  | isCmdExe builder,
    Just cmdString <- extractCmdString args =
      windowsQuoted builder <> " /c " <> cmdString
  | isBatchFile builder = unwords (windowsQuoted builder : map cmdExeQuoted args)
  | otherwise = unwords (map windowsQuoted (builder : args))

-- | Whether a program is a batch file, which Windows runs through
-- @cmd.exe@: its extension is @.bat@ or @.cmd@, in any case, once the
-- trailing spaces and dots Windows ignores in a name are dropped.
isBatchFile :: FilePath -> Bool
isBatchFile path = map toLower (WindowsPath.takeExtension (dropWhileEnd (`elem` (" ." :: String)) path)) `elem` [".bat", ".cmd"]

-- | A word of a command line, in double quotes with the quotes inside it
-- and the backslashes before them escaped, which @CommandLineToArgvW@ and
-- the C runtime read back as the word.
windowsQuoted :: String -> String
windowsQuoted word = '"' : snd (foldr escape (True, "\"") word)
  where
    -- The flag says the rest is backslashes, then a quote, whose
    -- backslashes before it need doubling.
    escape c (atQuote, rest) = case c of
      '"' -> (True, '\\' : '"' : rest)
      '\\' | atQuote -> (True, '\\' : '\\' : rest)
      _ -> (False, c : rest)

-- | A word of a command line for a batch file's @cmd.exe@: the quoting of
-- 'windowsQuoted' behind a caret, so @cmd.exe@ does not read the quotes as
-- ending its own, with each character it treats specially escaped, and a
-- @%@ followed by an expansion to nothing, so no variable's name follows
-- it.
cmdExeQuoted :: String -> String
cmdExeQuoted word = "^\"" <> snd (foldr escape (True, "^\"") word)
  where
    escape c (atQuote, rest) = case c of
      '"' -> (True, '\\' : '"' : rest)
      '\\' | atQuote -> (True, '\\' : '\\' : rest)
      '\\' -> (False, '\\' : rest)
      '%' -> (False, "%%cd:~,%" <> rest)
      _
        | c `elem` ("^<>|&()" :: String) -> (False, '^' : c : rest)
        | otherwise -> (False, c : rest)

-- | Whether a builder is @cmd.exe@, by its last component, in any case.
-- It is read with Windows' path rules whatever the host, since it decides
-- a Windows command line.
isCmdExe :: FilePath -> Bool
isCmdExe path = map toLower (WindowsPath.takeFileName path) == "cmd.exe"

-- | Extract the raw command string from cmd.exe args.
-- Looks for @\/c@ (case-insensitive) and joins everything after it.
extractCmdString :: [String] -> Maybe String
extractCmdString (flag : cmdArgs)
  | map toLower flag == "/c" = Just (unwords cmdArgs)
extractCmdString _ = Nothing

-- | Whether we are running on Windows (compile-time constant via 'System.Info').
isWindows :: Bool
isWindows = System.Info.os == "mingw32"

-- ---------------------------------------------------------------------------
-- Built-in fetcher (builtin:fetchurl)
-- ---------------------------------------------------------------------------

-- | Run a @builtin:fetchurl@ derivation: try URLs in order, each under the
-- retry policy, make the output from what each serves, and verify it
-- against the derivation's @outputHash@.  Nix's bootstrap fetcher is
-- baked into the binary because nothing can be fetched before a fetcher
-- exists.  A failure is an error the builtin threw, or an output its
-- derivation's hash refuses ('BuiltinFailure'), which is a refusal of the
-- shared output-registration path whenever the builtin finds it first.
--
-- The output is made as upstream's builtin makes it: the download is the
-- output file, or, when the derivation's @unpack@ is true, a NAR restored
-- as the output, which the 'Unpacking' given says ('unpackingOf'); then,
-- when @executable@ is true, the output is made executable ('Marking').
-- The hash it is held to is the one the derivation declares, in the mode it
-- declares whatever made the output, as upstream holds any fixed output
-- when it registers it ('fixedOutputDigest'): a flat hash needs a regular
-- file its owner may not execute and is of its bytes, and a recursive one
-- is of the output's NAR.  @\<nix\/fetchurl.nix\>@ declares a recursive
-- hash for either attribute.  The store's volume decides how a NAR's names
-- are written and read back.
runBuiltinFetchurl :: Logger -> TransferPolicy -> CaseSensitivity -> StorePath -> Unpacking -> Derivation -> [(Text, FilePath)] -> IO (Either BuiltinFailure ())
runBuiltinFetchurl logger policy sensitivity drvPath unpacking drv outputDirs =
  case fetcherPlan fetchurlLabel drv outputDirs of
    Left refusal -> pure (threw refusal)
    Right (urls@(firstUrl :| _), outPath, out)
      -- Invalid specifications reject before any network traffic.
      | Nothing <- hexToBytes (doHash out) ->
          pure (threw (malformedExpectedHash fetchurlLabel firstUrl))
      | otherwise -> case hashInitWithAlgo algo of
          Nothing ->
            pure (threw (fetchurlLabel <> ": unsupported hash algorithm '" <> algo <> "'"))
          Just ctx -> first urlsFailed <$> tryFetchUrlsWith (fetchWithRetry outPath out ctx) urls
      where
        algo = snd (splitHashMode (doHashAlgo out))
  where
    marking
      | attrIsTrue envExecutable (drvEnv drv) = MarkExecutable
      | otherwise = LeaveMode
    -- Each URL is fetched under the retry policy, and the output it made
    -- is held to the derivation's hash once, after the retries: a
    -- mismatch is the server's bytes, not a hiccup, so it is never
    -- retried, as upstream checks the hash after the transfer layer has
    -- given up retrying.
    fetchWithRetry outPath out ctx url = runExceptT $ do
      writtenDigest <- withExceptT (UrlThrew . attemptFailureMessage) (ExceptT (retryTransient policy (ioRetryEffects logger) (fetchAndMark outPath ctx url)))
      withExceptT UrlRefused (ExceptT (verifyOutput outPath out url writtenDigest))
    -- Every attempt makes the output from nothing (a restore creates each
    -- node exclusively, so what an earlier attempt left would refuse it)
    -- and hashes from the original context, so a retry never resumes a
    -- torn transfer: upstream resumes from the written offset when the
    -- server accepts ranges and otherwise gives up, which this restart
    -- subsumes.  An output that cannot be marked is the server's bytes,
    -- not a hiccup, and is not retried either.
    fetchAndMark outPath ctx url = runExceptT $ do
      liftIO (removeTree outPath)
      writtenDigest <- withExceptT prefixFailure (ExceptT (downloadUrlWith (tpTimeouts policy) url (makeOutput outPath ctx url)))
      writtenDigest <$ ExceptT (markOutput outPath)
    -- Making the output yields the digest of the bytes written when
    -- they are the output file as it was served.
    makeOutput outPath ctx url body = case unpacking of
      KeepDownload -> writeBody outPath ctx body
      RestoreNar -> fmap (const Nothing) <$> restoreNarBody sensitivity outPath (narEncodingOf url) body
    -- The root is read without following a link ('Marking').
    markOutput outPath = case marking of
      LeaveMode -> pure (Right ())
      MarkExecutable -> do
        node <- classifyWalkNode outPath
        case node of
          WalkRegular -> Right () <$ ExecBit.markExecutable outPath
          WalkDirectory -> pure (Right ())
          WalkSymlink -> pure (Left (unmarkable outPath "the output is a symlink"))
          WalkAbsent -> pure (Left (unmarkable outPath "the output does not exist"))
    unmarkable outPath reason =
      FatalFailure (fetchurlLabel <> ": making '" <> T.pack outPath <> "' executable: " <> reason)
    -- A flat hash of a download written as it was served is the digest
    -- taken as it streamed to disk; any other output is hashed as it now
    -- is on disk.
    verifyOutput outPath out url writtenDigest = case (splitHashMode (doHashAlgo out), writtenDigest) of
      ((False, _), Just digest) -> pure (verifyFetchedDigest drvPath fetchurlLabel url out digest)
      _ -> verifyOnDisk drvPath fetchurlLabel sensitivity out outPath url
    prefixFailure = prefixAttemptFailure fetchurlLabel

-- | What a fetching builtin needs of its derivation: the URLs to try, the
-- path its output is written at, and its fixed output ('fixedOutput'), whose
-- fields (doHashAlgo, doHash) hold the expected hash rather than the
-- environment.  A derivation that lacks any of these is refused with a
-- message that names the builtin, and a derivation whose outputs are of
-- another kind, impure included, has no fixed output.
fetcherPlan :: Text -> Derivation -> [(Text, FilePath)] -> Either Text (NonEmpty Text, FilePath, DerivationOutput)
fetcherPlan label drv outputDirs = do
  urls <- first prefixed (fetchUrlsFromEnv (drvEnv drv))
  outPath <- maybe (Left (prefixed "derivation defines no 'out' output")) Right (lookup envOut outputDirs)
  out <- maybe (Left (prefixed "'out' output has no fixed-output hash")) Right (fixedOutput drv)
  pure (urls, outPath, out)
  where
    prefixed message = label <> ": " <> message

-- | A failure of a fetching builtin's attempt with the builtin's name at
-- the front of its message.
prefixAttemptFailure :: Text -> AttemptFailure -> AttemptFailure
prefixAttemptFailure label failure = case failure of
  TransientFailure hint msg -> TransientFailure hint (label <> ": " <> msg)
  FatalFailure msg -> FatalFailure (label <> ": " <> msg)

-- | Hold an output as it is on disk to the derivation's fixed-output hash
-- ('fixedOutputDigest'), naming the builtin that made it and the URL it
-- came from in a refusal.
verifyOnDisk :: StorePath -> Text -> CaseSensitivity -> DerivationOutput -> FilePath -> Text -> IO (Either OutputRefusal ())
verifyOnDisk drvPath label sensitivity out outPath url = do
  digest <- fixedOutputDigest (volumeCaseHack sensitivity) out outPath
  pure (either (Left . OutputUnfixable . ((label <> ": ") <>)) (verifyFetchedDigest drvPath label url out) digest)

-- ---------------------------------------------------------------------------
-- Built-in archive fetcher (builtin:fetchzip)
-- ---------------------------------------------------------------------------

-- | Run a @builtin:fetchzip@ derivation: try URLs in order, each under the
-- retry policy, download the archive each serves to a file of the build's
-- own, as nixpkgs' @fetchzip@ downloads to a temporary file, unpack it, make
-- the tree its root asks for ('rootedTree') the output, and verify it
-- against the derivation's @outputHash@, the recursive hash of that tree.
-- A zip is read through its central directory, whatever the URL says, as
-- @unzip@ reads it.  An archive that cannot be read, a root its top does not
-- suit, a tree the store refuses and a tree with another hash each fail the
-- URL, and the next is tried, as @builtin:fetchurl@ moves on from a download
-- that fails its hash.  Each of those failures names the URL, as a failed
-- download does ('unpackFailure').  A failure is an error the builtin
-- threw, or a tree its derivation's hash refuses, as it is of
-- 'runBuiltinFetchurl' ('BuiltinFailure').  The archive and the files unpacked from
-- it are in a directory of the build's that each attempt creates if it is
-- not there and removes when it ends, leaving what it cannot remove in
-- place ('removeBuildDir'), and the unpacking is held to the extraction
-- budget ('bcUnpackLimits') as @builtin:unpack@ is.  The output
-- is restored from the tree's NAR as a download's NAR is, under the store
-- volume's case sensitivity.  Upstream has no such builtin; nixpkgs'
-- @fetchzip@ unpacks in a build script ("Nix.Builder.Fetchzip" says why that
-- is not run here).
runBuiltinFetchzip :: Logger -> TransferPolicy -> UnpackLimits -> CaseSensitivity -> StorePath -> Derivation -> FilePath -> [(Text, FilePath)] -> IO (Either BuiltinFailure ())
runBuiltinFetchzip logger policy limits sensitivity drvPath drv buildDir outputDirs =
  case fetcherPlan fetchzipLabel drv outputDirs of
    Left refusal -> pure (threw refusal)
    Right (urls@(firstUrl :| _), outPath, out)
      | not recursive -> fetchzipThrew "the output hash must be recursive, since the output is a tree"
      | Nothing <- hexToBytes (doHash out) -> pure (threw (malformedExpectedHash fetchzipLabel firstUrl))
      | Nothing <- hashInitWithAlgo algo -> fetchzipThrew ("unsupported hash algorithm '" <> algo <> "'")
      | otherwise -> first urlsFailed <$> tryFetchUrlsWith (fetchWithRetry outPath out) urls
      where
        (recursive, algo) = splitHashMode (doHashAlgo out)
  where
    root = rootFor (drvEnv drv)
    scratch = buildDir </> fetchzipScratchName
    archive = scratch </> fetchzipArchiveName
    allowance = Allowed (ulMaxBytes limits) (ulMaxEntries limits)
    fetchzipThrew message = pure (threw (fetchzipLabel <> ": " <> message))
    -- The tree an attempt made is held to the derivation's hash once,
    -- after the retries: a tree with another hash is not retried, since
    -- the server would serve the same archive again.
    fetchWithRetry outPath out url = runExceptT $ do
      withExceptT (UrlThrew . attemptFailureMessage) (ExceptT (retryTransient policy (ioRetryEffects logger) (fetchAndUnpack outPath url)))
      withExceptT UrlRefused (ExceptT (verifyOnDisk drvPath fetchzipLabel sensitivity out outPath url))
    -- Every attempt starts from no output, as one of 'runBuiltinFetchurl'
    -- does.  An archive that cannot be unpacked into the output is not
    -- retried either, for the same reason.
    fetchAndUnpack outPath url = runExceptT $ do
      liftIO (removeTree outPath)
      withExceptT (prefixAttemptFailure fetchzipLabel) $ ExceptT $ withScratch $ runExceptT $ do
        ExceptT (downloadUrlWith (tpTimeouts policy) url (writeArchive archive))
        withExceptT (FatalFailure . unpackFailure url) (ExceptT (unpackOutput outPath))
    withScratch = bracket_ (createDirectoryIfMissing True scratch) (removeBuildDir scratch)
    unpackOutput outPath = do
      (warnings, unpacked) <- unpackDirectory allowance scratch archive
      for_ warnings (logWarning logger)
      case unpacked of
        Left failure -> pure (Left failure)
        Right top -> case rootedTree root top of
          Left refusal -> pure (Left (FetchFailure [] refusal))
          Right tree -> first (FetchFailure []) <$> restoreTree sensitivity scratch outPath tree

-- | Write a response's body to a file, as the body arrives.  A failure to
-- write it is the exception 'downloadUrlWith' makes a failed transfer of.
writeArchive :: FilePath -> HTTP.BodyReader -> IO (Either AttemptFailure ())
writeArchive path pull = System.IO.withBinaryFile path System.IO.WriteMode (fmap Right . copy)
  where
    copy handle = do
      chunk <- pull
      unless (BS.null chunk) (BS.hPut handle chunk >> copy handle)

-- | Restore an unpacked tree as an output, from its NAR, through the
-- store's streaming restore, so that names are spelled for the store's
-- volume.  The tree's files are read from the directory they were
-- unpacked to.  What the store refuses is the reason it gives.
restoreTree :: CaseSensitivity -> FilePath -> FilePath -> Tree Blob -> IO (Either Text ())
restoreTree sensitivity scratch outPath tree = do
  sink <- newNarUnpackSink sensitivity outPath
  ( do
      streamed <- withTreeNarSource scratch tree (sinkNarStream AtEndOfInput sink)
      case streamed of
        Left (NarStreamRefused reason) -> pure (Left reason)
        Left (NarStreamMalformed err) -> pure (Left (narParseRefusal "the unpacked tree's NAR does not parse: " err))
        Right _ -> finishNarUnpack sink
    )
    `finally` abortNarUnpack sink

-- | How an attempt to fetch a URL failed.
data UrlFailure
  = -- | The output was not made, for the reason given.
    UrlThrew !Text
  | -- | The output was made, and its derivation's hash refuses it.
    UrlRefused !OutputRefusal

-- | The failure of a fetch that tried every URL and had none verified:
-- what each attempt said, a line to each, and the way the last attempt
-- failed, which is how the builtin ends.  With one URL, as upstream
-- fetches, that is the one failure.
urlsFailed :: NonEmpty UrlFailure -> BuiltinFailure
urlsFailed failures = case NE.last failures of
  UrlThrew _ -> BuiltinThrew (TE.encodeUtf8 said)
  UrlRefused (HashMismatched _) -> BuiltinRefused (HashMismatched said)
  UrlRefused (OutputUnfixable _) -> BuiltinRefused (OutputUnfixable said)
  where
    said = T.intercalate "\n" (map reason (NE.toList failures))
    reason = \case
      UrlThrew message -> message
      UrlRefused refusal -> refusalMessage refusal

-- | What @builtin:fetchurl@ makes its output from: the download as it
-- is, or the NAR the download holds, restored.  Upstream restores when
-- the derivation's @unpack@ is true (@builtinFetchurl@ in fetchurl.cc).
data Unpacking = KeepDownload | RestoreNar

-- | What a derivation says @builtin:fetchurl@ makes its output of: the NAR
-- the download holds when its @unpack@ is true, as upstream reads it, and
-- otherwise the download as it is.
unpackingOf :: Derivation -> Unpacking
unpackingOf drv
  | attrIsTrue envUnpack (drvEnv drv) = RestoreNar
  | otherwise = KeepDownload

-- | Whether @builtin:fetchurl@ makes its output executable once it is
-- made: upstream does when the derivation's @executable@ is true, with a
-- @chmod@ to @0755@ that the store's canonical metadata then makes
-- @0555@ (@builtinFetchurl@ in fetchurl.cc).  Here a regular file is marked
-- executable ('ExecBit.markExecutable'), on POSIX by its owner's execute
-- bit, which the canonical metadata makes @0555@ alike.  A directory is
-- left as it is: a NAR records no mode for one, and canonical metadata
-- makes every directory @0555@.
--
-- A symlink root fails the URL, and the next is tried.  Upstream's
-- @chmod@ follows the link, in the build's child process: after the
-- @chroot@ when the build is sandboxed, and as the build user when there
-- are build users (@runChild@ in local-derivation-goal.cc at 2.24.9,
-- unix-derivation-builder.cc at 2.36.0).  There a target outside the
-- build is absent or not the build user's to change, so the @chmod@ fails
-- the build; only a build with neither changes the file the link names.
-- nova-nix runs every builtin as the invoking user with neither, so it
-- does not follow the link.
data Marking = LeaveMode | MarkExecutable

-- | How the NAR a download holds is encoded.
data NarEncoding = PlainNar | XzNar

-- | The encoding of the NAR a URL serves: xz when the URL ends in
-- 'xzUrlSuffix', as upstream decides (@builtinFetchurl@ in fetchurl.cc).
-- Upstream asks it of the derivation's @url@ whatever URL it fetches;
-- here it is asked of each URL tried, which for a derivation
-- @\<nix\/fetchurl.nix\>@ writes is that @url@ alone.
narEncodingOf :: Text -> NarEncoding
narEncodingOf url
  | xzUrlSuffix `T.isSuffixOf` url = XzNar
  | otherwise = PlainNar

-- | Nova's mirror extension uses the ASCII-whitespace-separated @urls@ field.
-- An absent field falls back to the single @url@ attribute. An explicit
-- empty or malformed list is an error, rather than a silent fallback.
fetchUrlsFromEnv :: Map Text BS.ByteString -> Either Text (NonEmpty Text)
fetchUrlsFromEnv env = case Map.lookup envUrls env of
  Just bytes -> do
    text <- decode envUrls bytes
    maybe (Left "'urls' is empty") Right (NE.nonEmpty (filter (not . T.null) (T.split separator text)))
  Nothing -> case Map.lookup envUrl env of
    Nothing -> Left "derivation has no 'url' or 'urls'"
    Just bytes -> do
      url <- decode envUrl bytes
      if T.null url then Left "'url' is empty" else Right (url :| [])
  where
    -- Match the fetcher expression's POSIX space class, preserving non-ASCII
    -- URL characters that 'T.words' would otherwise split into new candidates.
    separator char = isAscii char && isSpace char
    decode field = first (const ("'" <> field <> "' contains invalid UTF-8")) . TE.decodeUtf8'

-- | Ordered fallback policy, independent of HTTP and files. Only the first
-- successful /verified/ attempt wins; report every failure, in the order
-- tried, if none wins.  Exceptions propagate, so cancellation cannot
-- start another download.
tryFetchUrlsWith :: (Monad m) => (Text -> m (Either e a)) -> NonEmpty Text -> m (Either (NonEmpty e) a)
tryFetchUrlsWith attempt = go []
  where
    go !failures (url :| rest) = do
      result <- attempt url
      case result of
        Right value -> pure (Right value)
        Left err -> case NE.nonEmpty rest of
          Nothing -> pure (Left (NE.reverse (err :| failures)))
          Just urls -> go (err : failures) urls

-- ---------------------------------------------------------------------------
-- Download
-- ---------------------------------------------------------------------------

-- | Write a response body to the output file as it streams, through the
-- incremental hash chunk by chunk, so memory stays at chunk size no
-- matter the download's size, and return the digest of exactly the
-- written bytes.  The file is created exclusively, so anything at the
-- output path refuses it, fatally: a retry clears the path first.
writeBody :: FilePath -> IncrementalHash -> HTTP.BodyReader -> IO (Either AttemptFailure (Maybe BS.ByteString))
writeBody outPath ctx0 body = do
  path <- OP.encodeFS outPath
  written <- withNewTreeFile path $ \handle ->
    let consume !ctx = do
          chunk <- HTTP.brRead body
          if BS.null chunk
            then pure (hashFinalizeBytes ctx)
            else do
              BS.hPut handle chunk
              consume (hashUpdateChunk ctx chunk)
     in consume ctx0
  pure (bimap FatalFailure Just written)

-- | Restore the NAR a response body holds as the output, through the
-- store's streaming restore, as the substituter restores one: names are
-- spelled for the store's volume, and nothing is held whole.  An xz body
-- is decompressed on the way ('fetchurlXzLimits').  The store refusing
-- what the archive holds, or the parser refusing a symlink's target, is
-- fatal, and a body that ends short of a whole archive is transient
-- ('narStreamFailure').  The archive ends at its root node's close and
-- the body after it is left unread, as upstream's restore stops reading
-- the download there.
restoreNarBody :: CaseSensitivity -> FilePath -> NarEncoding -> HTTP.BodyReader -> IO (Either AttemptFailure ())
restoreNarBody sensitivity outPath encoding body = case encoding of
  PlainNar -> restore (HTTP.brRead body)
  XzNar -> withXzAttempt fetchurlXzLimits (HTTP.brRead body) restore
  where
    restore source = do
      sink <- newNarUnpackSink sensitivity outPath
      streamed <- sinkNarStream AtRootClose sink source
      case streamed of
        Left failure -> pure (Left (narStreamFailure failure))
        Right _ -> first FatalFailure <$> finishNarUnpack sink

-- | The bounds on decompressing an @.xz@ download.  The output has none,
-- as upstream's has none: it streams to disk, never held whole, and the
-- hash the output is held to vouches for it.  The decoder's memory has
-- nova-cache's default bound, the hardening the substituter applies,
-- where upstream's decoder, libarchive's, has none.
fetchurlXzLimits :: Xz.XzLimits
fetchurlXzLimits =
  Xz.XzLimits
    { Xz.xzMaxOutputBytes = maxBound,
      Xz.xzMaxDecoderMemoryBytes = Xz.defaultXzDecoderMemoryBytes
    }

-- | Compare a digest of the output, in its declared algorithm and mode,
-- with the derivation's fixed-output hash: the digest of the bytes as they
-- were written, or of the output on disk ('fixedOutputDigest').  A digest
-- that differs is a hash mismatch ('HashMismatched'), worded as the
-- refusal of the same output when it is registered is ('hashMismatched'),
-- and an expected hash that is no hex is one the output cannot be held to
-- ('OutputUnfixable'), which names the builtin that made the output and the
-- URL it came from.
verifyFetchedDigest :: StorePath -> Text -> Text -> DerivationOutput -> BS.ByteString -> Either OutputRefusal ()
verifyFetchedDigest drvPath label url out got = case hexToBytes (doHash out) of
  Nothing -> Left (OutputUnfixable (malformedExpectedHash label url))
  Just expected
    | expected == got -> Right ()
    | otherwise -> Left (hashMismatched drvPath out expected got)

-- | Split @outputHashAlgo@ into the recursive-mode marker and the bare
-- algorithm name (@r:sha256@ is recursive @sha256@).
splitHashMode :: Text -> (Bool, Text)
splitHashMode algoField = case T.stripPrefix "r:" algoField of
  Just rest -> (True, rest)
  Nothing -> (False, algoField)

malformedExpectedHash :: Text -> Text -> Text
malformedExpectedHash label url = label <> ": malformed expected hash for " <> url

-- ---------------------------------------------------------------------------
-- Output registration
-- ---------------------------------------------------------------------------

-- | After a successful build, register every output in the store, in
-- upstream's two passes (registerOutputs in local-derivation-goal.cc at
-- 2.24.9, derivation-builder-impl.cc at 2.36.0).  Every output is scanned
-- first.  Then the outputs are ordered so that each follows the siblings it
-- references ('orderByReferences'), and placed in that order.  Outputs that
-- reference each other in a cycle fail the build before any is placed, so
-- none is registered.
--
-- The placed outputs register together in one transaction, so a
-- cross-output reference finds its referent's row (see 'registerPaths'),
-- each signed with the key in every file given, upstream's
-- @secret-key-files@ ('signRegistration'), as upstream signs each output
-- it registers.  The files are read once the outputs are ordered and
-- before any is placed; upstream reads them as it signs each output, once
-- it is placed and before a fixed output's hash is refused.  So a file
-- that cannot be read or holds no key fails the build after a refusal of
-- what the builder made, a flat fixed output's form among them, and
-- before a fixed output's hash or references are refused, with upstream's
-- error, which ends the call as the error upstream throws does
-- ('Nix.Realise.BuildErrored').  Where the store optimises what it adds,
-- each output that was not valid is optimised once the outputs are
-- registered ('optimiseAdded'), as upstream optimises an output it
-- registers.
registerOutputs ::
  [ByteString] ->
  Store ->
  Derivation ->
  StorePath ->
  Set StorePath ->
  [OutputPlan] ->
  Written ->
  Commit ->
  IO (Either BuildStop StorePath)
registerOutputs keyFiles store drv drvPath inputPaths plans written commit = runExceptT $ do
  scanned <- withExceptT OutputsRejected (traverse (scanOutput store scan written) plans)
  ordered <- liftEither (orderScanned drvPath (siblingsReferenced (drvOutputs drv)) scanned)
  keys <- withExceptT SigningRefused (ExceptT (signingKeys keyFiles))
  regs <- withExceptT FixedOutputRefused (traverse (ExceptT . placeOutput store drvPath deriver . snd) ordered)
  let registrations = map (signRegistration keys) (catMaybes regs)
  liftIO $ do
    added <- notYetValid store registrations
    commit (registerPaths (stDB store) registrations)
    -- Out of the commit, which no interruption breaks into: the outputs
    -- are registered, and an interruption leaves them partly linked.
    optimiseAdded store added
  case drvOutputs drv of
    (firstOut : _) -> pure (doPath firstOut)
    [] -> throwError (BuildStop noOutputsMessage ordinaryFailureStatus)
  where
    scan = outputScan drv inputPaths plans
    -- Every output names the @.drv@ that built it, as upstream's
    -- @newInfo.deriver = drvPath@ does (@registerOutputs@ in
    -- local-derivation-goal.cc at 2.24.9, derivation-builder-impl.cc at
    -- 2.36.0), spelled as the store's own rows spell a path, the form a
    -- substituted path's deriver takes ('Nix.Substituter.parseDeriver').
    deriver = Just (T.pack (storePathToFilePath (stDir store) drvPath))

-- | After a successful rebuild under 'BuildCheck', compare every valid
-- output with the NAR hash the store recorded for it, given what the
-- store records of each valid output by the output's name, which is
-- nothing of one that is not valid:
-- upstream's @registerOutputs@ under @bmCheck@ (local-derivation-goal.cc
-- at 2.24.9, derivation-builder-impl.cc at 2.36.0).  Every output is
-- scanned and the outputs ordered as a build's are, so a reference cycle
-- between them fails a check as it fails a build (its @wanted@ flag and
-- its @topoSort@ of the outputs).  Each is then compared in that order, an
-- output after the siblings it references, and the first that differs
-- ends the comparison, where upstream's loop throws (its @bmCheck@
-- branch).  An output that is not valid is compared with nothing
-- (upstream's @isValidPath@ test there), and its rebuild is discarded
-- with the rest.  A valid output found the same is marked ultimately
-- trusted and signed with the key in every file given, upstream's
-- @secret-key-files@, if it is not ultimately trusted already, before the
-- next output is compared ('trustChecked').
--
-- Nothing else is registered, and no valid output's tree is touched.  The
-- rebuild of the output that differs is discarded with the rest, or under
-- 'KeepFailed' moved to the output's path with @.check@ after it
-- ('checkedOutputPath'), as upstream moves it under @keep-failed@:
-- rewritten and canonical, as it was compared, unregistered, and
-- replacing whatever was at that path.
compareOutputs ::
  FailedBuilds ->
  [ByteString] ->
  Store ->
  Derivation ->
  StorePath ->
  Map Text PathInfo ->
  Set StorePath ->
  [OutputPlan] ->
  Written ->
  Commit ->
  IO (Either BuildStop CheckVerdict)
compareOutputs failedBuilds keyFiles store drv drvPath registrations inputPaths plans written _ = runExceptT $ do
  built <- withExceptT OutputsRejected (traverse rebuilt plans)
  ordered <- liftEither (orderScanned drvPath (siblings . boReferences . fst) built)
  differing <- firstDifference (volumeCaseHack (stCaseSensitivity store)) drvPath (trustChecked keyFiles store) (map snd ordered)
  liftIO (maybe (pure OutputsMatch) (differingVerdict failedBuilds store) differing)
  where
    scan = outputScan drv inputPaths plans
    siblings = siblingNames (drvOutputs drv)
    rebuilt plan = do
      outDir <- writtenOutput (writtenPath written plan)
      open <- liftIO (writtenOpen written plan)
      scanned <- preparedOutput store (writtenReading written) scan (opOutput plan) outDir open (writtenOwner written)
      pure (opName plan, (scanned, Map.lookup (opName plan) registrations))

-- | Order scanned outputs so that each follows the siblings it references
-- ('orderByReferences'), or stop the build at a cycle among them.
orderScanned :: StorePath -> (v -> Set Text) -> [(Text, v)] -> Either BuildStop [(Text, v)]
orderScanned drvPath references scanned =
  first (OutputsRejected . outputCycleMessage drvPath) (orderByReferences references (Map.fromList scanned))

-- | Upstream's failure for outputs that reference each other in a cycle
-- (@registerOutputs@ in local-derivation-goal.cc at 2.24.9,
-- derivation-builder-impl.cc at 2.36.0), naming the @.drv@ and the
-- reference that closes the cycle.
outputCycleMessage :: StorePath -> ReferenceCycle Text -> Text
outputCycleMessage drvPath (ReferenceCycle node referrer) =
  "cycle detected in build of '"
    <> storePathToText defaultStoreDir drvPath
    <> "' in the references of output '"
    <> node
    <> "' from output '"
    <> referrer
    <> "'"

-- | What the scan of a build's outputs rewrites and looks for.
data OutputScan = OutputScan
  { -- | Each redirected output's scratch hash and the final one it
    -- becomes.  An output may record a sibling, or itself, whose build
    -- wrote to a scratch path that is about to stop existing.  Upstream
    -- scans first and translates its hits; rewriting first lets the scan
    -- see final hashes and needs no translation, and the references come
    -- out the same.
    osScratchRewrites :: ![(Text, Text)],
    -- | Candidates for reference scanning: the input closure and this
    -- derivation's own outputs, upstream's @referenceablePaths@
    -- (@registerOutputs@ in local-derivation-goal.cc at 2.24.9,
    -- derivation-builder-impl.cc at 2.36.0).
    osCandidates :: ![StorePath]
  }

-- | The scan for a derivation's outputs, given the closure of its inputs
-- and where each output was written.
outputScan :: Derivation -> Set StorePath -> [OutputPlan] -> OutputScan
outputScan drv inputPaths plans =
  OutputScan
    { osScratchRewrites = [(spHash (opScratch p), spHash (opFinal p)) | p <- plans, opValid p],
      osCandidates = Set.toList inputPaths ++ map doPath (drvOutputs drv)
    }

-- | One output after the scan and before it is placed: upstream's
-- @AlreadyRegistered@ and @PerhapsNeedToRegister@.
data ScannedOutput
  = -- | Registered before the build, and left as it is.
    AlreadyRegistered
  | -- | Built here.
    NeedsRegistering !BuiltOutput

-- | An output the builder wrote, after the scan.
data BuiltOutput = BuiltOutput
  { boOutput :: !DerivationOutput,
    -- | Where the builder wrote it, its metadata canonical by now.
    boDir :: !FilePath,
    -- | The hash of its NAR.
    boNarHash :: !Hash.NixHash,
    -- | The size of its NAR.
    boNarSize :: !Int,
    -- | The references the scan found in it.
    boReferences :: ![StorePath]
  }

-- | Where the builder's output is now, which has to be there (a file, a
-- directory, or a symlink, whatever it names).
writtenOutput :: FilePath -> ExceptT Text IO FilePath
writtenOutput outDir = do
  absent <- liftIO (nothingAt outDir)
  when absent (throwError ("output missing: " <> T.pack outDir))
  pure outDir

-- | Whether nothing is at a path, read without following a link, as
-- upstream reads an output (@maybeLstat@ in @registerOutputs@,
-- local-derivation-goal.cc at 2.24.9, derivation-builder-impl.cc at
-- 2.36.0): one that is a symlink is there whatever it names, a sibling
-- output still in the chroot, or nothing at all.
nothingAt :: FilePath -> IO Bool
nothingAt path = do
  node <- classifyWalkNode path
  pure $ case node of
    WalkAbsent -> True
    WalkRegular -> False
    WalkDirectory -> False
    WalkSymlink -> False

-- | Scan one output of a build, keyed by its name: skip it if it is
-- already valid in the DB, otherwise make ready what the builder wrote
-- ('preparedOutput').
scanOutput ::
  Store ->
  OutputScan ->
  Written ->
  OutputPlan ->
  ExceptT Text IO (Text, ScannedOutput)
scanOutput store scan written plan = do
  outDir <- writtenOutput (writtenPath written plan)
  -- Validity is a DB fact, not mere disk presence: an output left on disk
  -- by an interrupted run is NOT valid, and build outputs are not
  -- content-addressed, so a leftover cannot be verified against its path.
  -- 'runPlannedBuild' removed any leftover before the builder ran, so the
  -- tree here is this build's (upstream's delete-then-move).
  valid <- liftIO (isValid store (opFinal plan))
  scanned <-
    if valid
      then pure AlreadyRegistered
      else do
        open <- liftIO (writtenOpen written plan)
        NeedsRegistering <$> preparedOutput store (writtenReading written) scan (opOutput plan) outDir open (writtenOwner written)
  pure (opName plan, scanned)

-- | An output the builder wrote, made ready where it is to be placed or
-- compared, in upstream Nix's order: one that lets its group or anyone
-- else write it, or a build user's that another user owns, is refused,
-- since someone other than the build may have changed it, and so is one
-- holding a node a user other than the builder's owns, which the walk that
-- makes it canonical finds ('canonicalizeOutput'); it is made canonical, so
-- nothing in it is setuid or writable by another user, before it is read or
-- changed; every output of a build in a Windows slot is replaced by a copy
-- no process has open ('ReadFromCopy'), which is read through the handles of
-- the output's nodes, since a process of another account may hold the
-- original open; any other fixed output is replaced with a fresh copy of
-- itself by its path, made canonical again, so a descriptor the builder
-- passed out names an inode that is not registered; a fixed output
-- under a flat hash that is not a regular file its owner may not execute is
-- refused ('flatOutputRefusal'), as upstream refuses one before it hashes
-- the output or signs it; and its hashes are rewritten and
-- its NAR read ('scanBuilt').  Whether others could
-- write the output is read from what the builder left, before a Linux
-- sandboxed build's seal changed its mode.  Its chroot is closed to
-- other users before this ('Nix.Builder.Sandbox.Spawn.sealChroot'); a process
-- of the same user can still change an output while it is read.
preparedOutput :: Store -> OutputReading -> OutputScan -> DerivationOutput -> FilePath -> Bool -> OutputOwner -> ExceptT Text IO BuiltOutput
preparedOutput store reading scan output outDir open owner = do
  foreignRoot <- liftIO (ownedByAnother owner outDir)
  when (open || foreignRoot) (throwError ("suspicious ownership or permission on '" <> T.pack outDir <> "' for output '" <> doName output <> "'; rejecting this build output"))
  othersNode <- liftIO (canonicalizeOutput owner outDir)
  for_ othersNode (\node -> throwError ("invalid ownership on file '" <> T.pack node <> "'"))
  -- The checks above read no file: they judge each node's owner and
  -- access list through its handle, which they can only do while the nodes
  -- are the build's, since the copy is the service's own.  The copy is made
  -- next, through handles, and judges each node again on its handle, so a
  -- node made or changed since fails it.  Nothing below reads the output but
  -- the copy:
  -- its metadata is made canonical, and it is the copy that is checked for a
  -- flat file, rewritten, scanned for references, hashed and moved into the
  -- store.  Its nodes are new, so no descriptor another user holds reaches
  -- them, and none is a node a build account may write.
  case reading of
    ReadFromCopy -> do
      copied <- liftIO (replaceWithPrivateCopy store outDir)
      either (throwError . privateCopyRefusal output) pure copied
      liftIO (logMessage (stLogger store) (privateCopyMessage output) *> canonicalizeMetadata outDir)
    ReadInPlace -> unless (T.null (doHashAlgo output)) (liftIO (replaceWithCopy outDir *> canonicalizeMetadata outDir))
  when (flatFixed output) $ do
    plain <- liftIO (isPlainFile outDir)
    unless plain (throwError (flatOutputRefusal outDir))
  liftIO (scanBuilt (volumeCaseHack (stCaseSensitivity store)) scan output outDir)
  where
    flatFixed out = not (T.null (doHashAlgo out)) && not (fst (splitHashMode (doHashAlgo out)))

-- | What the build's log says of an output registered from a copy no
-- process can have open ('ReadFromCopy').
privateCopyMessage :: DerivationOutput -> Text
privateCopyMessage output = "the output '" <> doName output <> "' is registered from a copy, which no process has open"

-- | Why a build fails when an output cannot be replaced with a copy no
-- process can have open ('ReadFromCopy'), given the output and why.
privateCopyRefusal :: DerivationOutput -> Text -> Text
privateCopyRefusal output reason = "cannot replace the output '" <> doName output <> "' with a copy no process has open: " <> reason

-- | Rewrite scratch hashes in an output the builder wrote, then read its NAR
-- once ('scanReferences'), for the hash and size it is registered or
-- compared with and its references to the input closure and this
-- derivation's outputs.  The case hack is the store volume's.  The nodes a
-- rewrite changes have new times, so a rewritten output is made canonical
-- again, as upstream does.
--
-- One scan, not two: the candidates already carry this derivation's own
-- outputs, and after the rewrite the tree names them by their final
-- hashes, so a self- or cross-output reference is an ordinary hit.
-- Placing the output ('moveCanonical') does not change its NAR, so its hash
-- is the placed tree's: a move and a copy keep every name, target and file's
-- bytes, and canonical metadata keeps each file's executable mark, the one
-- thing a NAR holds of a node's metadata.
scanBuilt :: NAR.CaseHack -> OutputScan -> DerivationOutput -> FilePath -> IO BuiltOutput
scanBuilt caseHack scan output outDir = do
  unless (null rewrites) (rewriteStoreHashes rewrites outDir *> canonicalizeMetadata outDir)
  (narHash, narSize, refs) <- scanReferences caseHack (osCandidates scan) outDir
  pure (BuiltOutput output outDir narHash narSize (dedupStorePaths refs))
  where
    rewrites = osScratchRewrites scan

-- | The names of the sibling outputs among an output's references.
siblingNames :: [DerivationOutput] -> [StorePath] -> Set Text
siblingNames outputs = Set.fromList . mapMaybe (`Map.lookup` nameByPath)
  where
    nameByPath = Map.fromList [(doPath o, doName o) | o <- outputs]

-- | The names of the sibling outputs an output's scan found.  An output
-- registered before the build references none: upstream uses the
-- registered copy and treats it as a leaf.
siblingsReferenced :: [DerivationOutput] -> ScannedOutput -> Set Text
siblingsReferenced outputs = referencedBy
  where
    siblings = siblingNames outputs
    referencedBy AlreadyRegistered = Set.empty
    referencedBy (NeedsRegistering built) = siblings (boReferences built)

-- | Compare rebuilt outputs, each with what the store recorded for it if
-- it is valid, in order, up to the first that differs, which is answered,
-- or cannot be compared.  Each valid output found the same is given to
-- the action given before the next is compared.
firstDifference :: NAR.CaseHack -> StorePath -> (StorePath -> PathInfo -> ExceptT BuildStop IO ()) -> [(BuiltOutput, Maybe PathInfo)] -> ExceptT BuildStop IO (Maybe BuiltOutput)
firstDifference _ _ _ [] = pure Nothing
firstDifference caseHack drvPath same ((built, recorded) : rest) = do
  compared <- ExceptT (compareOutput caseHack drvPath (built, piNarHash <$> recorded))
  case compared of
    Nothing -> traverse_ (same (doPath (boOutput built))) recorded *> firstDifference caseHack drvPath same rest
    Just _ -> pure compared

-- | Mark a valid output its check found the same ultimately trusted and
-- sign it with the key in each file given, as upstream's check does
-- (@registerOutputs@ under @bmCheck@, derivation-builder-impl.cc at
-- 2.36.0): the info the store recorded for it, its recorded references
-- among it, is signed ('signRegistration') and registered again.  The key
-- files are read here, so one that cannot be read or holds no key stops
-- the check with upstream's error.  An output already ultimately trusted
-- is left as it is, and no key file is read for it.  The row is written in
-- a transaction of its own, not through the build's commit, which would
-- keep an interruption after it from removing the rebuilt trees.
trustChecked :: [ByteString] -> Store -> StorePath -> PathInfo -> ExceptT BuildStop IO ()
trustChecked keyFiles store sp info = case piUltimate info of
  Ultimate -> pure ()
  NotUltimate -> do
    keys <- withExceptT SigningRefused (ExceptT (signingKeys keyFiles))
    refs <- withExceptT stopped (ExceptT (recordedReferences store sp))
    liftIO (registerPaths (stDB store) [signRegistration keys (recorded refs)])
  where
    stopped reason = BuildStop reason ordinaryFailureStatus
    recorded refs =
      PathRegistration
        { prPath = sp,
          prNarHash = piNarHash info,
          prNarSize = piNarSize info,
          prDeriver = piDeriver info,
          prReferences = refs,
          prUltimate = Ultimate,
          prSignatures = piSignatures info,
          prContentAddress = piContentAddress info,
          prRegistrationTime = RegisteredNow
        }

-- | The verdict on a rebuilt output that differs from the valid one, its
-- rebuild kept or discarded as 'compareOutputs' says.
differingVerdict :: FailedBuilds -> Store -> BuiltOutput -> IO CheckVerdict
differingVerdict failedBuilds store built =
  OutputDiffers output <$> case failedBuilds of
    RemoveFailed -> pure RebuildDiscarded
    KeepFailed -> RebuildKept <$ (removeTree kept *> moveCanonical (boDir built) kept)
  where
    output = doPath (boOutput built)
    kept = checkedOutputPath (stDir store) output

-- | Compare one rebuilt output with the NAR hash the store recorded for
-- the valid one, which is all upstream compares (@newInfo.narHash !=
-- oldInfo.narHash@ in @registerOutputs@, local-derivation-goal.cc at
-- 2.24.9, derivation-builder-impl.cc at 2.36.0), and one that is not
-- valid, given no hash, with nothing.  The rebuilt tree's hash is the one
-- its scan read ('scanBuilt').
--
-- A fixed output is held to its declared hash first, as a build holds it:
-- upstream raises that mismatch for a checked fixed output and never
-- reaches the comparison (the @CAFixed@ case, the @bmCheck@ branch and the
-- final rethrow of @delayedException@ in @registerOutputs@ at 2.24.9).
-- 'Right' answers the output when it differs.
compareOutput :: NAR.CaseHack -> StorePath -> (BuiltOutput, Maybe Text) -> IO (Either BuildStop (Maybe BuiltOutput))
compareOutput caseHack drvPath (built, recorded) = do
  fixedCheck <- verifyFixedOutput caseHack drvPath (boOutput built) (boReferences built) (boDir built)
  pure $ case (fixedCheck, recorded) of
    (Left err, _) -> Left (FixedOutputRefused err)
    (Right (), Nothing) -> Right Nothing
    (Right (), Just recordedHash) -> Right (if narHashMatches recordedHash (Hash.formatNixHash (boNarHash built)) then Nothing else Just built)

-- | Place a scanned output in the store and check a fixed output's
-- content, returning its t'PathRegistration'; @Nothing@ for an output
-- registered before the build.  The output is ultimately trusted, as
-- upstream marks an output it built, and a fixed output has the content
-- address it was checked against ('fixedOutputAddress').  'Left' is why a
-- fixed output was refused.
placeOutput :: Store -> StorePath -> Maybe Text -> ScannedOutput -> IO (Either OutputRefusal (Maybe PathRegistration))
placeOutput store drvPath deriver scanned = case scanned of
  AlreadyRegistered -> pure (Right Nothing)
  NeedsRegistering BuiltOutput {boOutput = output, boDir = outDir, boNarHash = narHash, boNarSize = narSize, boReferences = refs} -> do
    -- An unsandboxed or macOS sandboxed builder wrote straight into the
    -- store path, so there outDir IS the target and placing it moves
    -- nothing; a Linux sandboxed one's moves out of the chroot here.
    let targetPath = storePathToFilePath (stDir store) (doPath output)
    moveCanonical outDir targetPath
    fixedCheck <- verifyFixedOutput (volumeCaseHack (stCaseSensitivity store)) drvPath output refs targetPath
    case fixedCheck of
      Left err -> do
        -- Wrong bytes for a declared content address: remove the placed
        -- tree so a later run cannot meet it on disk.  'removeTree' removes
        -- a tree that placing made read-only.
        removeTree targetPath
        pure (Left err)
      Right () -> pure (Right (Just (registrationOf (doPath output) deriver refs narHash narSize) {prUltimate = Ultimate, prContentAddress = fixedOutputAddress output}))

-- | The content address a fixed output's declaration gives it: its
-- method, algorithm and hash, which 'verifyFixedOutput' holds the output
-- to.  None for an output that is not fixed.
fixedOutputAddress :: DerivationOutput -> Maybe ContentAddress
fixedOutputAddress out
  | T.null (doHashAlgo out) = Nothing
  | otherwise = hexToBytes (doHash out) >>= contentAddressFromParts (FixedMethod ingestion) algo
  where
    (recursive, algo) = splitHashMode (doHashAlgo out)
    ingestion
      | recursive = NarIngestion
      | otherwise = FlatIngestion

-- | Re-check a placed fixed-output output against its declared hash.
-- A fixed-output derivation declares both its store path and, via the
-- output spec (@doHashAlgo@ + @doHash@), the exact content the path
-- must carry, but the builder process writes the actual bytes, so the
-- placed result must reproduce the declared digest before it may
-- register as valid.  Flat mode hashes the bytes of an output that must
-- be a regular file its owner may not execute; recursive (@r:@) mode
-- hashes the canonical NAR of the placed tree ('fixedOutputDigest').
-- Non-fixed outputs (empty @doHashAlgo@) pass unchecked.
--
-- An output its hash mode cannot take fails first, a hash that does not
-- match next ('hashMismatched'), and a fixed output that references any
-- store path, itself included, last ('referencesRefused'): its path comes
-- from its content alone, which a reference would leave incomplete.  Both
-- refusals are hash mismatches ('HashMismatched').  Upstream registers an
-- output it refuses under the path its content gives it before it fails the
-- build; nova-nix registers nothing.  An output that holds its own path is
-- hashed with the path in it, where upstream masks it out first.
verifyFixedOutput :: NAR.CaseHack -> StorePath -> DerivationOutput -> [StorePath] -> FilePath -> IO (Either OutputRefusal ())
verifyFixedOutput caseHack drvPath out refs placedPath
  | T.null (doHashAlgo out) = pure (Right ())
  | otherwise = (checked <=< first OutputUnfixable) <$> fixedOutputDigest caseHack out placedPath
  where
    checked got = case (mismatch got, Set.minView (Set.fromList refs)) of
      (Just refusal, _) -> Left refusal
      (Nothing, Just (example, others)) -> Left (referencesRefused drvPath (1 + Set.size others) example)
      (Nothing, Nothing) -> Right ()
    -- Why the digest is not the one the derivation fixes, if it is not.
    mismatch got = case hexToBytes (doHash out) of
      Nothing -> Just (OutputUnfixable (fixedOutputSubject out <> ": malformed expected hash"))
      Just expected
        | expected == got -> Nothing
        | otherwise -> Just (hashMismatched drvPath out expected got)

-- | The refusal of a fixed output whose hash is not the one its
-- derivation fixes: the derivation, and the hash it specifies above the
-- hash the output has, each as @algorithm-base64@.
hashMismatched :: StorePath -> DerivationOutput -> BS.ByteString -> BS.ByteString -> OutputRefusal
hashMismatched drvPath out expected got =
  HashMismatched $
    "hash mismatch in fixed-output derivation '"
      <> storePathToText defaultStoreDir drvPath
      <> "':\n  specified: "
      <> sri expected
      <> "\n     got:    "
      <> sri got
  where
    sri digest = snd (splitHashMode (doHashAlgo out)) <> "-" <> B64.encode digest

-- | The refusal of a fixed output that references store paths: the
-- derivation, how many distinct paths the output references, and the first
-- of them in path order.
referencesRefused :: StorePath -> Int -> StorePath -> OutputRefusal
referencesRefused drvPath distinct example =
  HashMismatched $
    "fixed-output derivations must not reference store paths: '"
      <> storePathToText defaultStoreDir drvPath
      <> "' references "
      <> T.pack (show distinct)
      <> " distinct paths, e.g. '"
      <> storePathToText defaultStoreDir example
      <> "'"

-- | A fixed output's digest on disk, in its declared algorithm and mode:
-- of a flat output's file bytes, or of a recursive output's NAR, read
-- back under the store volume's case-hack mode and through the exec-bit
-- source of truth registration reads ('ExecBit.withNarSource').  Both
-- stream.  The NAR is serialised again rather than taken from the
-- registration, whose NAR hash is always sha256 where the declared
-- algorithm may be any.
--
-- A flat output must first be a regular file its owner may not execute,
-- read without following a symlink ('isPlainFile'), or it fails with
-- upstream's words for any other (@newInfoFromCA@ in @registerOutputs@,
-- local-derivation-goal.cc at 2.24.9, derivation-builder-impl.cc at 2.36.0):
-- a directory, a symlink whose target's bytes would otherwise be hashed, or
-- an executable file, whose mode a flat hash does not record.
fixedOutputDigest :: NAR.CaseHack -> DerivationOutput -> FilePath -> IO (Either Text BS.ByteString)
fixedOutputDigest caseHack out path
  | recursive = maybe unsupported Right <$> narDigestWithAlgo caseHack algo path
  | otherwise = do
      plain <- isPlainFile path
      if plain
        then maybe unsupported Right <$> hashFileWithAlgo algo path
        else pure (Left (flatOutputRefusal path))
  where
    (recursive, algo) = splitHashMode (doHashAlgo out)
    subject = fixedOutputSubject out
    unsupported = Left (subject <> ": unsupported hash algorithm '" <> algo <> "'")

-- | Upstream's refusal of an output under a flat hash that is not a
-- regular file its owner may not execute, naming where it is.
flatOutputRefusal :: FilePath -> Text
flatOutputRefusal path =
  "output path '"
    <> T.pack path
    <> "' should be a non-executable regular file since recursive hashing is not enabled (one of outputHashMode={flat,text} is true)"

-- | How a fixed output's check names it.
fixedOutputSubject :: DerivationOutput -> Text
fixedOutputSubject out = "fixed-output '" <> spName (doPath out) <> "'"

-- | Stream a file through the incremental hash without materializing it
-- (a fixed-output file is input-sized).  'Nothing' for an unsupported
-- algorithm.
hashFileWithAlgo :: Text -> FilePath -> IO (Maybe BS.ByteString)
hashFileWithAlgo algo path = case hashInitWithAlgo algo of
  Nothing -> pure Nothing
  Just initialCtx -> System.IO.withBinaryFile path System.IO.ReadMode $ \handle ->
    Just <$> digestSource initialCtx (BS.hGet handle fixedOutputHashChunk)

-- | Stream a path's NAR through the incremental hash, the exec-bit
-- source of truth answering each file's flag.  'Nothing' for an
-- unsupported algorithm.
narDigestWithAlgo :: NAR.CaseHack -> Text -> FilePath -> IO (Maybe BS.ByteString)
narDigestWithAlgo caseHack algo path = case hashInitWithAlgo algo of
  Nothing -> pure Nothing
  Just initialCtx -> Just <$> ExecBit.withNarSource caseHack path (digestSource initialCtx)

-- | Fold a chunk source through the incremental hash up to its first
-- empty chunk, which ends it.
digestSource :: IncrementalHash -> IO BS.ByteString -> IO BS.ByteString
digestSource initialCtx pull = consume initialCtx
  where
    consume !ctx = do
      chunk <- pull
      if BS.null chunk
        then pure (hashFinalizeBytes ctx)
        else consume (hashUpdateChunk ctx chunk)

-- | Read-chunk size for hashing a placed output file.
fixedOutputHashChunk :: Int
fixedOutputHashChunk = 65536

-- | Deduplicate store paths by their (unique) hash.
dedupStorePaths :: [StorePath] -> [StorePath]
dedupStorePaths = Map.elems . Map.fromList . map (\sp -> (spHash sp, sp))

-- ---------------------------------------------------------------------------
-- Dependency-aware build orchestration
-- ---------------------------------------------------------------------------

-- | Realise a derivation and what it needs, root first ("Nix.Realise").
--
-- 1. Build the dependency graph by reading .drv files from the store.
-- 2. Refuse a cycle.
-- 3. Try each derivation's outputs before its inputs, so a substituted
--    derivation needs only its runtime closure.  The root's outputs are
--    all wanted, and of each input only those its dependent's @.drv@
--    names.  What no cache supplies builds locally, leaves first, and so
--    does what a cache fails to deliver when 'bcFallback' allows it, and
--    a derivation that forbids substitutes unless 'bcSubstitutes'
--    overrides it.
--
-- Under 'BuildCheck' ('bcMode') the root is not realised but checked: an
-- output of its that is not valid is substituted, its inputs are realised
-- as above, and it is built again beside its valid outputs and compared
-- with them ('checkDerivation').
--
-- Returns 'BuildSuccess' with the root output path on success, or
-- 'BuildFailure' with the status the build exits with
-- ('realiseFailureStatus'): 104 if a check found an output different, 100
-- if the builder of a derivation that is not fixed-output failed, 102 if a
-- fixed output was not the one its derivation fixes, and 1 for any other
-- failure: another build failure, a substitute that fails under
-- 'NoFallback', an input source no cache supplies or that is not valid
-- under @substitute = false@, a cache that cannot be asked, a
-- derivation's attributes that cannot be read, a check with no valid
-- output to compare with, a dependent asking for an output a derivation
-- does not have, or a graph that cannot be read or holds a cycle.
--
-- A store upstream Nix's database may also manage is refused, with
-- status 1, before anything is read or any cache asked
-- ("Nix.Store.Upstream").  Each build and substitution refuses it too,
-- but by then the realisation has asked the caches, and it reports a
-- refused substitute as a failed download.
buildWithDeps :: BuildConfig -> Store -> Derivation -> StorePath -> IO BuildResult
buildWithDeps config store rootDrv rootDrvPath = do
  refusal <- upstreamManagedRefusal ReplacesUpstreamPaths (bcStoreDir config)
  maybe realiseRoot (\reason -> pure (BuildFailure (TE.encodeUtf8 reason) ordinaryFailureStatus)) refusal
  where
    realiseRoot = do
      graph <- acyclicGraph <$> buildDepGraph (readDrvFromStore config) rootDrv rootDrvPath
      either (pure . stoppedResult) realiseGraph graph
    realiseGraph depGraph = do
      let ahead = fetchRequested config (bcMode config) store [(rootDrvPath, Set.fromList (map doName (drvOutputs rootDrv)))] depGraph
      result <- runRealising config (ahead *> realise (realiseSettings config) (bcMode config) (realiseEffects config store) depGraph rootDrvPath)
      case result of
        Left failure -> pure (stoppedResult (failureStop config failure))
        Right () ->
          case drvOutputs rootDrv of
            (firstOut : _) -> pure (BuildSuccess (doPath firstOut))
            [] -> pure (BuildFailure (TE.encodeUtf8 noOutputsMessage) ordinaryFailureStatus)

-- | Realise several derivations the store holds, each for the outputs a
-- request names ("Nix.Realise"'s 'realiseRequests'): each requested
-- @.drv@ and every input it reaches is read from the store, a cycle among
-- them is refused, and the requests are realised with one record of what
-- is realised.  They are realised and never checked, whatever 'bcMode'
-- says; 'checkRequests' checks derivations.  It stops with the message and
-- status the build reports, which for one request for every output of a
-- derivation are those 'buildWithDeps' gives the same failure.
--
-- A store upstream Nix's database may also manage is refused, with
-- status 1, before anything is read or any cache asked
-- ("Nix.Store.Upstream").
buildRequests :: BuildConfig -> Store -> [(StorePath, Set Text)] -> IO (Either BuildStop ())
buildRequests config store requests = do
  refusal <- upstreamManagedRefusal ReplacesUpstreamPaths (bcStoreDir config)
  maybe (realiseRequestsWith (stLogger store) config (void . fetchRequested config BuildNormal store requests) (realiseEffects config store) requests) (\reason -> pure (Left (BuildStop reason ordinaryFailureStatus))) refusal

-- | Realise several derivations the store holds as 'buildRequests' does,
-- or under 'BuildCheck' check each, and say how each one asked for ended
-- ("Nix.Realise"'s 'realiseEach'): one left unrealised when another
-- failed is not there.  A store upstream Nix's database may also manage,
-- a @.drv@ that cannot be read, a cycle and a failure that ends the call
-- stop it, as they stop 'buildRequests'.  The failure of an input that
-- left a request unrealised is logged as an error, as 'buildRequests' logs
-- it, since upstream's goal for it logs it whatever asked for the build.
--
-- A request that finds its outputs valid ended substituted where one was
-- fetched before the realisation, as upstream's goal for it ends, which looks
-- at them before anything is fetched.
buildRequestsEach :: BuildConfig -> BuildMode -> Store -> [(StorePath, Set Text)] -> IO (Either BuildStop (Map StorePath RequestOutcome))
buildRequestsEach config mode store requests = fmap snd <$> requestsEachOver config mode store requests

-- | 'buildRequestsEach', with the graph the requests were realised over.
requestsEachOver :: BuildConfig -> BuildMode -> Store -> [(StorePath, Set Text)] -> IO (Either BuildStop (DepGraph, Map StorePath RequestOutcome))
requestsEachOver config mode store requests = do
  refusal <- upstreamManagedRefusal ReplacesUpstreamPaths (bcStoreDir config)
  maybe realiseIn (\reason -> pure (Left (BuildStop reason ordinaryFailureStatus))) refusal
  where
    realiseIn = do
      graph <- acyclicGraph <$> buildDepGraphFrom (readDrvFromStore config) (map fst requests)
      either (pure . Left) realised graph
    realised depGraph = do
      outcomes <- first (failureStop config) <$> runRealising config (realising depGraph)
      either (const (pure ())) (traverse_ (traverse_ (logError (stLogger store)) . requestOutcomeLog (bcStoreDir config))) outcomes
      pure ((,) depGraph <$> outcomes)
    realising depGraph = do
      landed <- fetchRequested config mode store requests depGraph
      let fetched = Set.fromList [drvPath | request@(drvPath, _) <- requests, any (`Set.member` landed) (requestedOutputs depGraph request)]
          ended drvPath outcome = if outcome == RequestRealised AlreadyValid && Set.member drvPath fetched then RequestRealised Substituted else outcome
      fmap (Map.mapWithKey ended) <$> realiseEach (realiseSettings config) mode (realiseEffects config store) depGraph requests

-- | The stop a failure that ends a call reports.
failureStop :: BuildConfig -> RealiseFailure -> BuildStop
failureStop config failure = RealisationStopped (realiseFailureMessage (bcStoreDir config) failure) (realiseFailureStatus failure)

-- | Realise requests as 'buildRequests' does where nothing may be written:
-- in a store upstream Nix's database also manages, for an evaluation that
-- runs read-only.  A path is valid as the answer given says, every
-- substitution is refused before a cache is asked, as upstream's
-- read-only evaluation refuses it ('Nix.Realise.noWriteAccessMessage'),
-- and an output that has to be built, as every missing one does under
-- @substitute = false@ ('bcSubstitutes'), is refused for the reason given.
-- Nothing is written, and nothing is opened but the @.drv@ files it reads
-- and what the validity answer reads, so a refusal of a substitution comes
-- before the refusal of the store.
realiseWithoutWriting :: Logger -> BuildConfig -> (StorePath -> IO Bool) -> Text -> [(StorePath, Set Text)] -> IO (Either BuildStop ())
realiseWithoutWriting logger config valid reason = realiseRequestsWith logger config (const (pure ())) effects
  where
    refused = pure . QueryFailed . noWriteAccessMessage
    effects =
      RealiseEffects
        { reSubst =
            SubstEffects
              { seValid = liftIO . valid,
                seReferences = refused,
                seNextOffer = const . refused,
                seFetch = \_ _ -> pure (NotFetched DeliveryFailed)
              },
          reBuild = \_ _ _ -> pure (Left (BuildThrew (TE.encodeUtf8 reason))),
          reCheck = \_ _ _ -> pure (Left (BuildThrew (TE.encodeUtf8 reason)))
        }

-- | Read each requested @.drv@ and every input it reaches from the store,
-- refuse a cycle among them, and realise the requests over the effects
-- given, once the action given has run over the graph, with the message
-- and status a build that stops reports.  A
-- request that could not be built because an input failed is reported as
-- not built for it, after the input's failure, which is logged as an error.
realiseRequestsWith :: Logger -> BuildConfig -> (DepGraph -> Realising ()) -> RealiseEffects Substitute Realising -> [(StorePath, Set Text)] -> IO (Either BuildStop ())
realiseRequestsWith logger config before effects requests = do
  graph <- acyclicGraph <$> buildDepGraphFrom (readDrvFromStore config) (map fst requests)
  either (pure . Left) realiseIn graph
  where
    realiseIn depGraph = do
      result <- runRealising config (before depGraph *> realiseRequests (realiseSettings config) effects depGraph requests)
      either (traverse_ (logError logger) . requestsFailureLog (bcStoreDir config)) pure result
      pure (first (\failure -> RealisationStopped (requestsFailureMessage (bcStoreDir config) failure) (requestsFailureStatus failure)) result)

-- | Check derivations the store holds, each for the outputs the requests
-- ask of it, as 'buildWithDeps' checks one for every output under
-- 'BuildCheck', whatever 'bcMode' says ('buildRequestsEach').  Requests
-- for one derivation are one check of it, for every output any of them
-- asks, and one rebuild serves them all, as upstream's worker keeps one
-- goal to build a derivation whichever of its outputs are asked
-- (@Worker::makeDerivationBuildingGoal@ in worker.cc at 2.36.0).
--
-- An output asked for that is not valid, and that no cache supplies,
-- fails the call before anything is built again.  2.34.9 does the same:
-- the goal that substitutes that output asks each substituter without
-- yielding to another goal (@PathSubstitutionGoal::init@ in
-- substitution-goal.cc), so the call fails before the rebuild of the
-- valid outputs starts.  2.36.0 does the same when no substituter is
-- asked; otherwise it awaits each substituter's answer while other goals
-- run (@PathSubstitutionGoal::substitute@), so whether that rebuild
-- starts before the call fails depends on timing.
--
-- A check that passes answers @Right ()@, and the first that does not
-- stops the call.  One that could not be made because an input failed
-- fails as a request that was not built does ('buildRequests'): with the
-- report that a dependency failed, after the input's failure, which is
-- logged as an error.  A store upstream Nix's database may also manage
-- is refused, with status 1, before anything is read
-- ("Nix.Store.Upstream").
checkRequests :: BuildConfig -> Store -> [(StorePath, Set Text)] -> IO (Either BuildStop ())
checkRequests config store requests = (>>= passed) <$> requestsEachOver config BuildCheck store requests
  where
    passed (DepGraph nodes, outcomes) = for_ (Map.toList outcomes) $ \(drvPath, outcome) ->
      outcomeStop config (dnDerivation <$> Map.lookup drvPath nodes) drvPath outcome

-- | Check one derivation the store holds for the outputs named, at least
-- one, as @nix-build --check@ asks a check of each derivation for the
-- outputs it selected: the names are the request ('checkRequests'), and
-- one the derivation has no output of fails the check as upstream's does
-- ('Nix.Realise.MissingOutputs').
checkStored :: BuildConfig -> Store -> StorePath -> NonEmpty Text -> IO (Either BuildStop ())
checkStored config store drvPath names = checkRequests config store [(drvPath, Set.fromList (NE.toList names))]

-- | What a request's ending leaves of a call, given the request's
-- derivation as the graph holds it: it passes if the request was
-- realised, and otherwise stops with the failure that ended it, or with
-- the report that it was not built because an input it needed failed
-- ('dependencyFailedMessage') and the status of that failure.
outcomeStop :: BuildConfig -> Maybe Derivation -> StorePath -> RequestOutcome -> Either BuildStop ()
outcomeStop config drv drvPath = \case
  RequestRealised _ -> Right ()
  RequestFailed failure _ -> Left (failureStop config failure)
  RequestDependencyFailed _ cause _ -> Left (BuildStop (dependencyFailedMessage drvPath drv) (realiseFailureStatus cause))

-- | A graph that was read and holds no cycle, or the stop a build reports
-- for it.
acyclicGraph :: Either Text DepGraph -> Either BuildStop DepGraph
acyclicGraph (Left err) = Left (unreadableGraph err)
acyclicGraph (Right graph) = case topoSort graph of
  TopoCycle _ -> Left (BuildStop "dependency cycle detected" ordinaryFailureStatus)
  TopoSorted _ -> Right graph

-- | The stop a build reports for a @.drv@ it cannot read.
unreadableGraph :: Text -> BuildStop
unreadableGraph err = BuildStop ("dependency graph error: " <> err) ordinaryFailureStatus

-- | The realisation settings a build configuration gives.
realiseSettings :: BuildConfig -> RealiseSettings
realiseSettings config = RealiseSettings {rsFallback = bcFallback config, rsSubstitutes = bcSubstitutes config}

-- | Read and parse a .drv file from the store, as bytes (no locale
-- decode, no newline translation).
readDrvFromStore :: BuildConfig -> StorePath -> IO (Either Text Derivation)
readDrvFromStore config sp = do
  let drvFilePath = storePathToFilePath (bcStoreDir config) sp
  content <- try (readStoreFile drvFilePath)
  pure $ case content of
    Left (_ :: IOException) -> Left ("cannot read .drv file: " <> T.pack drvFilePath)
    Right bytes -> readStoredDerivation (bcExperimentalFeatures config) sp bytes

-- ---------------------------------------------------------------------------
-- Realisation effects
-- ---------------------------------------------------------------------------

-- | A realisation's effects, which carry a t'CacheMemo' through the run,
-- so each cache is asked about each path once, and opened once in the
-- scope the configuration says ('bcCacheOpenings').
type Realising = StateT CacheMemo IO

-- | One run of a realisation, which finds the openings of the caches the
-- configuration's scope holds, or opens the caches itself.
runRealising :: BuildConfig -> Realising a -> IO a
runRealising config = runQueries (bcCacheOpenings config)

-- | The store, caches and builder that "Nix.Realise" drives.
realiseEffects :: BuildConfig -> Store -> RealiseEffects Substitute Realising
realiseEffects config store =
  RealiseEffects
    { reSubst = substEffects config store,
      reBuild = \drv drvPath _ -> liftIO (maybe (buildReporting config store drv drvPath) (refusedUnlessFinished config store drv drvPath) (builderRefusalFor config drv)),
      reCheck = \drv drvPath asked -> liftIO (maybe (checkDerivation config store drv drvPath asked) (pure . Left . refusedBuild drvPath) (builderRefusalFor config drv))
    }

-- | The refusal of a build or a check under 'bcBuilderAdmission', or nothing
-- where it is made.  "Nix.Realise" builds a derivation only once its outputs
-- are found neither valid nor substitutable, and checks one on request, so a
-- client is refused no output that is there or that a cache holds.  A
-- builder is refused where it spawns a program, which a client chooses, and
-- where it is a builtin that decodes data a client supplies, which runs in
-- this process as the account this process runs as ('BuilderAdmission').
-- A builtin that decodes nothing a client supplies is run: a fetch makes an
-- output held to the hash its derivation fixes, and a tree of links to what
-- the closure of the inputs holds is made of what this process reads there.
-- Under 'ProgramsRefused' a program is refused and every builtin is run;
-- under 'DecodingRefused' a program is run, as a build slot, and only a
-- builtin that decodes data a client supplies is refused.
-- A refused check takes no lock and reads nothing, as upstream refuses a
-- check or a repair, which it only makes locally; a refused build takes the
-- outputs' locks first ('refusedUnlessFinished'), as upstream's does before
-- it finds it has no builder to run.
builderRefusalFor :: BuildConfig -> Derivation -> Maybe BuilderRefusal
builderRefusalFor config drv = case (bcBuilderAdmission config, builderActionOf drv) of
  (BuildersRefused refusal, SpawnsProgram) -> Just refusal
  (BuildersRefused refusal, DecodesInProcess) -> Just refusal
  (BuildersRefused _, RunsInProcess) -> Nothing
  (ProgramsRefused refusal, SpawnsProgram) -> Just refusal
  (ProgramsRefused _, _) -> Nothing
  (DecodingRefused refusal, DecodesInProcess) -> Just refusal
  (DecodingRefused _, _) -> Nothing
  (BuildersAdmitted, _) -> Nothing

-- | A build refused before any builder was run, as the failure of the
-- build that "Nix.Realise" reports it as.
refusedBuild :: StorePath -> BuilderRefusal -> FailedBuild
refusedBuild drvPath refusal = BuilderStopped InputRejectedFault (TE.encodeUtf8 (refusedBuildMessage drvPath (brReason refusal) (brHint refusal)))

-- | A build refused under 'bcBuilderAdmission', made as upstream makes one
-- it will not run: under the outputs' locks, which are taken and the
-- outputs asked about again first, since another process may have made
-- them while this one waited for the locks.  A build that finds them valid
-- has nothing to refuse and succeeds, as 'buildOutputs' does for one it
-- adopts.  Nothing is read of the inputs, and nothing is made.
refusedUnlessFinished :: BuildConfig -> Store -> Derivation -> StorePath -> BuilderRefusal -> IO (Either FailedBuild ())
refusedUnlessFinished config store drv drvPath refusal =
  either (Left . failedBuild) id <$> stoppingOnException (withOutputLocks config store drv (pure . Right . maybe (Left (refusedBuild drvPath refusal)) (const (Right ()))))

-- | The store and caches a substitution uses: 'bcCaches' asked under
-- 'bcFallback' and 'bcTransferPolicy', and each path that arrives registered
-- in the store ('substituteOffered').  Under 'RefuseSubstitution' the
-- first path asked about is refused instead, a failed query, which ends
-- the call whatever 'bcFallback' says, as upstream's refusal is thrown
-- before @fallback@ is read.  A t'Substitute' names the path it was
-- offered for, which is the path "Nix.Realise" pairs it with.
substEffects :: BuildConfig -> Store -> SubstEffects Substitute Realising
substEffects config store =
  SubstEffects
    { seValid = liftIO . isValid store,
      seReferences = queryCaches queryReferencesWith config store,
      seNextOffer = const (queryNextOfferWith (stLogger store) (bcTransferPolicy config) (ioRetryEffects (stLogger store)) (bcFallback config)),
      seFetch = const (liftIO . substituteOffered config store)
    }

-- | A query of the caches in 'bcCaches', made by the function given under
-- 'bcFallback' and 'bcTransferPolicy', which is refused where substitution is.
queryCaches :: (Logger -> TransferPolicy -> RetryEffects IO -> Fallback -> [CacheConfig] -> StorePath -> Realising (Offer Substitute)) -> BuildConfig -> Store -> StorePath -> Realising (Offer Substitute)
queryCaches query config store = case bcSubstitution config of
  SubstituteFromCaches -> query (stLogger store) (bcTransferPolicy config) (ioRetryEffects (stLogger store)) (bcFallback config) (bcCaches config)
  RefuseSubstitution -> pure . QueryFailed . noWriteAccessMessage

-- | Work out what realising some paths would take ("Nix.Realise"'s
-- 'planMissing'), asking 'bcCaches' as a build asks them and reading each
-- derivation from the store.
planMissingPaths :: BuildConfig -> Store -> [Wanted] -> IO (Either Text MissingPaths)
planMissingPaths config store wanted = runRealising config (planMissing (bcSubstitutes config) (missingEffects config store) wanted)

-- | The store and caches a plan asks.
missingEffects :: BuildConfig -> Store -> MissingEffects Substitute Realising
missingEffects config store =
  MissingEffects
    { meValid = seValid substituting,
      meDerivation = liftIO . readDrvFromStore config,
      meOffers = queryEach (seReferences substituting),
      meSizes = substituteSizes
    }
  where
    substituting = substEffects config store

-- | Which of the paths a cache in 'bcCaches' offers, or why one could not
-- be asked, as a mass query asks: only the caches that state
-- @WantMassQuery: 1@ are asked ('queryMassQueryWith'), as upstream's
-- @querySubstitutablePaths@ asks.
substitutablePaths :: BuildConfig -> Store -> [StorePath] -> IO (Either Text (Set StorePath))
substitutablePaths config store paths = runRealising config (fmap (Set.fromList . catMaybes) . traverse offered <$> queryEach (queryCaches queryMassQueryWith config store) paths)
  where
    offered (path, offer) = case offer of
      Offered _ _ -> Right (Just path)
      NotOffered -> Right Nothing
      QueryFailed why -> Left why

-- | The paths of the outputs a request names of its derivation.
requestedOutputs :: DepGraph -> (StorePath, Set Text) -> [StorePath]
requestedOutputs (DepGraph nodes) (drvPath, names) =
  [doPath output | Just node <- [Map.lookup drvPath nodes], output <- drvOutputs (dnDerivation node), doName output `Set.member` names]

-- | 'fetchMissing' for what requests ask of the derivations of a graph, but
-- not for a check, nor where a request names an output its derivation does
-- not have, which is refused before anything is substituted.
fetchRequested :: BuildConfig -> BuildMode -> Store -> [(StorePath, Set Text)] -> DepGraph -> Realising (Set StorePath)
fetchRequested config mode store requests depGraph
  | mode == BuildNormal && all named requests =
      fetchMissing config store (fmap dnDerivation . (`Map.lookup` unDepGraph depGraph)) [WantedOutputs drvPath (TheseOutputs names) | (drvPath, names) <- requests]
  | otherwise = pure Set.empty
  where
    named request@(_, names) = length (requestedOutputs depGraph request) == Set.size names

-- | Fetch what realising some paths will substitute, up to
-- 'bcSubstitutionJobs' at once ("Nix.Realise.Ahead"), given the derivations
-- the plan may read, and say which paths landed.  The realisation comes after
-- it in the same run, and is given each of the plan's answers once
-- ('memoPlanned').  Where nothing may be fetched, or the plan cannot be made,
-- this does nothing, and the realisation meets the reason itself.
fetchMissing :: BuildConfig -> Store -> (StorePath -> Maybe Derivation) -> [Wanted] -> Realising (Set StorePath)
fetchMissing config store derivationOf wanted = do
  refusal <- liftIO (upstreamManagedRefusal ReplacesUpstreamPaths (stDir store))
  if bcSubstitutionJobs config < 2 || null (bcCaches config) || isJust refusal
    then pure Set.empty
    else do
      let asking = missingEffects config store
          offered paths = do
            answers <- meOffers asking paths
            answers <$ modify' (\memo -> memo {memoPlanned = Map.union (Map.fromList answers) (memoPlanned memo)})
          effects = asking {meDerivation = pure . maybe (Left "not a derivation of this run") Right . derivationOf, meOffers = offered}
          fetching offers missing = fetchAhead (bcSubstitutionJobs config) (fetchesOf (maybe [] (map doPath . drvOutputs) . derivationOf) offers missing) (fetchUnlocked config store)
      planned <- planMissing (bcSubstitutes config) effects wanted
      offers <- gets memoPlanned
      liftIO (either (const (pure Set.empty)) (fetching offers) planned)

-- | Substitute a path ahead of a realisation, as the realisation would, over
-- a database connection of its own, since a transaction belongs to a
-- connection.  A path whose lock is held is left alone, since on Windows a wait
-- for a lock cannot be interrupted, and so is one whose lock cannot be tried or
-- for which no connection can be opened.
--
-- A substitute that fails is reported once a later cache's is tried, and
-- not where none is left, since the realisation then tries the path again.
fetchUnlocked :: BuildConfig -> Store -> Substitute -> IO Attempt
fetchUnlocked config store substitute =
  holding (tryAcquirePathLock (stDir store) path) releasePathLock $ \lock ->
    holding (Just <$> openStoreDB (stDir store)) closeStoreDB $ \db -> do
      unreported <- newIORef (pure ())
      let own = store {stDB = db}
          fetch offered = do
            join (readIORef unreported)
            trySubstitute (LockHeld lock) config own offered
              >>= either (\(why, report) -> NotFetched why <$ writeIORef unreported report) (const (pure Fetched))
          -- What the path's first substitute references is valid already.
          offer asked = pure (if asked == path then Offered substitute [] else NotOffered)
          effects = (substEffects config own) {seReferences = offer, seFetch = const (liftIO . fetch)}
      outcome <- runRealising config (substituteClosure effects [path])
      pure (if outcome == ClosureComplete then Landed else Failed)
  where
    path = substitutePath substitute
    holding :: IO (Maybe a) -> (a -> IO ()) -> (a -> IO Attempt) -> IO Attempt
    holding acquire release = bracket (acquire `catches` [Handler (\(_ :: IOException) -> pure Nothing), Handler (\(_ :: SQLError) -> pure Nothing)]) (traverse_ release) . maybe (pure Skipped)

-- | Substitute paths from 'bcCaches' with everything they reference,
-- references first ('substituteClosure'), as a build substitutes a
-- derivation's outputs, and build nothing.  Each path is substituted on
-- its own, so one that arrives stays valid though no cache holds another,
-- or something another references.  A store upstream Nix's database may
-- also manage refuses each path once its narinfo is read
-- ('fetchSubstituteWith'), and the outcome is a failed one.
substituteFromCaches :: BuildConfig -> Store -> [StorePath] -> IO ClosureOutcome
substituteFromCaches config store paths =
  runRealising config (fetchMissing config store (const Nothing) (map WantedPath paths) *> substituteClosure (substEffects config store) paths)

-- | Make a path valid, as upstream's worker does for @ensurePath@
-- (@Worker::ensurePath@ in build\/entry-points.cc at 2.36.0): one the
-- store holds is valid already, and another is substituted from
-- 'bcCaches' with what it references ('substituteFromCaches'), or fails
-- as the substitution ended: no cache supplying the path, something it
-- references that no cache supplied or whose substitute failed, or a
-- cache that could not be asked.
-- Under 'RefuseSubstitution' the substitution is refused in upstream's
-- read-only words.
ensurePath :: BuildConfig -> Store -> StorePath -> IO (Either EnsureFailure PathEnsured)
ensurePath config store path =
  isValid store path >>= \case
    True -> pure (Right PathWasValid)
    False ->
      substituteFromCaches config store [path] <&> \case
        ClosureComplete -> Right PathSubstituted
        ClosureUnavailable -> Left (NoSubstituter path)
        ClosureFailed -> Left (NoSubstituter path)
        ClosureIncomplete -> Left (ReferencesUnsubstituted path)
        ClosureReferenceFailed -> Left (ReferencesUnsubstituted path)
        ClosureQueryFailed why -> Left (CacheUnasked why)

-- | Build one derivation, a failure as the realisation takes it
-- ('failedBuild').
buildReporting :: BuildConfig -> Store -> Derivation -> StorePath -> IO (Either FailedBuild ())
buildReporting config store drv drvPath = bimap failedBuild (const ()) <$> buildOutputs config store drv drvPath

-- | A stopped build as the realisation takes it: the message it stopped
-- with, and what upstream's worker records of the failure for its exit
-- status and a daemon's result.  A builder that fails is what it was
-- recorded as ('builderFault'), and one a limit stopped timed out.
-- Outputs a builder made and are refused are rejected outputs, and a fixed
-- output whose hash differs, or that references a store path, is a hash
-- mismatch ('verifyFixedOutput').  Any other stop is an error upstream's
-- goals throw, which a build that could not be set up or finished ends in,
-- and is not a failure of the builder or its outputs.
failedBuild :: BuildStop -> FailedBuild
failedBuild stop = case stop of
  FixedOutputRefused (HashMismatched message) -> FixedOutputMismatch HashMismatchFault message
  FixedOutputRefused (OutputUnfixable message) -> FixedOutputMismatch OutputRejectedFault message
  BuilderFailed fault report _ -> BuilderStopped fault report
  BuildTimedOut timedOut -> BuilderStopped TimedOutFault (TE.encodeUtf8 (timedOutMessage timedOut))
  OutputsRejected message -> BuilderStopped OutputRejectedFault (TE.encodeUtf8 message)
  BuildStop message _ -> BuildThrew (TE.encodeUtf8 message)
  -- A realisation's stop does not come of one build; it is an error that
  -- ended the call, as any other.
  RealisationStopped report _ -> BuildThrew report
  SigningRefused report -> BuildThrew report
  -- A derivation the store refused was not built: the refusal is an
  -- error that ended the call too.
  DerivationRefused refusal -> BuildThrew (TE.encodeUtf8 (srMessage refusal))
  -- A slot that could not be used and was the last is an error that
  -- ended the call, as one that could not be taken is.
  SlotUnusable reason -> BuildThrew (TE.encodeUtf8 reason)

-- | Substitute a path from the cache that offered it, as the narinfo the
-- reference query read describes it ('fetchSubstituteWith'), asking no
-- cache again, and register it, as upstream's goal for one path copies it
-- from the substituter whose path info it read
-- (@PathSubstitutionGoal::tryToRun@ at 2.24.9).  What the path references
-- has to be valid first.  A path another process registered meanwhile is
-- adopted.
--
-- The path is registered under its lock, which the fetch takes before
-- anything is deleted or downloaded and releases once the registration
-- has ended, however it ends: released before the row commits, it would
-- let another process meet the unpacked but unregistered tree and delete
-- it as the row is about to describe it.
--
-- A registration the database REFUSES (its unregistered-referent guard,
-- reachable only through cache-declared references this store has never
-- seen) is a failed substitution like any other ('DeliveryFailed'), and
-- the tree stays unpacked and unregistered, for the next cache's
-- substitute or a build to replace.  Upstream's copy of the path fails the
-- same way when a reference is not valid.
--
-- The substitution is an activity, and the copy of the path from the
-- cache into this store one within it, started unless the path is valid
-- by then, as upstream's copy bails out before it starts for a path that
-- is; the command line writes the line the copy starts with
-- ('Nix.Logger.startLine').  Once both have stopped, a substitute that
-- failed is reported as upstream reports the error its goal caught, as a
-- message at the error level that is the error laid out under the
-- @error: @ lead, and one whose NAR the cache no longer holds is warned
-- of in upstream's words ('goneWarning') as upstream warns of one, as an
-- error's record at the warning level ('logWarningInfo'); nothing else is
-- said of either, and nothing at all of a substitute that arrived, as
-- upstream says nothing once one has.
substituteOffered :: BuildConfig -> Store -> Substitute -> IO FetchOutcome
substituteOffered config store substitute =
  trySubstitute WaitsForLock config store substitute
    >>= either (\(why, report) -> NotFetched why <$ report) (const (pure Fetched))

-- | 'substituteOffered', with the path's lock come by as given, and with a
-- substitute that did not deliver the path left for the caller to report:
-- why it did not, and the report.
trySubstitute :: PathLocking -> BuildConfig -> Store -> Substitute -> IO (Either (Undelivered, IO ()) ())
trySubstitute locking config store substitute = do
  result <-
    withActivity (stLogger store) (Substituting path url) $ \substituting ->
      isValid store path >>= \case
        True -> pure SubstAlreadyValid
        False ->
          withActivity substituting (Copying path url localStoreUrl) $ \copying ->
            fetchSubstituteWith locking (bcTransferPolicy config) (ioRetryEffects copying) store {stLogger = copying} substitute register
  pure $ case result of
    SubstArrived (Right ()) -> Right ()
    SubstArrived (Left refusal) -> failed refusal
    SubstAlreadyValid -> Right ()
    SubstNotFound -> Left (Gone, logWarningInfo (stLogger store) (TE.encodeUtf8 (goneWarning substitute)))
    SubstError err -> failed err
  where
    path = substitutePath substitute
    url = ccUrl (substituteCache substitute)
    register row = do
      added <- notYetValid store [row]
      registered <- try (registerPaths (stDB store) [row])
      case registered of
        Right () -> Right () <$ optimiseAdded store added
        Left e -> pure (Left (refusalOf e))
    refusalOf :: IOException -> Text
    refusalOf = exceptionMessage . toException
    failed message = Left (DeliveryFailed, logAt (stLogger store) LevelError (indentedUnder (TE.encodeUtf8 errorPrefix) (TE.encodeUtf8 message)))

-- | A derivation's name, as an error shows it, so the byte-string env value
-- decodes lossily.
formatDrvName :: Derivation -> Text
formatDrvName drv =
  case Map.lookup "name" (drvEnv drv) of
    Just n -> TE.decodeUtf8With lenientDecode n
    Nothing -> case drvOutputs drv of
      (out : _) -> spName (doPath out)
      [] -> "<unknown>"
