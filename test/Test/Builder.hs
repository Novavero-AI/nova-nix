{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Tests of the builder: builds, their sandbox and logs, the builtin
-- builders and the profiles buildenv makes.
module Test.Builder
  ( testBuildOrchestrator,
    testPassAsFile,
    testBuilderLayout,
    testShellSearch,
    testBuildEnvironment,
    testSandboxPure,
    testSandboxSpawnIO,
    sandboxBuildChildFlag,
    sandboxBuildChild,
    sandboxFallbackChildFlag,
    sandboxFallbackChild,
    deepTreeChildFlag,
    deepTreeChild,
    testSandboxFallbackIO,
    windowsFallbackChildFlag,
    windowsFallbackChild,
    testWindowsFallbackIO,
    testLinuxSandboxIO,
    testLinuxProtectionsIO,
    testLinuxPastaIO,
    testBoundedProcessIO,
    testDarwinSandboxIO,
    sandboxEscapeChildFlag,
    sandboxEscapeChild,
    sandboxForkerChildFlag,
    sandboxForkerChild,
    sandboxThawChildFlag,
    sandboxThawChild,
    testTrivialBuildIO,
    testBuilderJobIO,
    builderJobChildFlag,
    builderJobChild,
    lingeringChildFlag,
    lingeringChild,
    heldHandlesChildFlag,
    heldHandlesChild,
    heldHandlesParentFlag,
    heldHandlesParent,
    testBuilderStartIO,
    sessionChildFlag,
    sessionChild,
    testBuildDirIO,
    testBuildLogIO,
    testBuildTimeouts,
    testBuildTimeoutsIO,
    testBuilderMessages,
    testBuilderMessagesIO,
    testSourceDateEpochIO,
    environmentChildFlag,
    environmentChild,
    testBuildEnvironmentIO,
    testBuildCoresIO,
    testBuildCores,
    testScrubbedBuildEnvIO,
    testUnpackBuildIO,
    testInputClosure,
    testUnpackInputs,
    testBuiltinOutputs,
    testProfileTree,
    testBuildenvDerivations,
    testBuildenvBuildIO,
    testBuiltinRaisesIO,
    testBuiltinSandboxIO,
    testUnknownBuiltinIO,
    testBuilderAdmissionIO,
    testBuildenvInputs,
    testProfileManifest,
    testProfileGenerations,
    testProfileUpdateIO,
    testDependentBuildIO,
    testBuildCheckIO,
    testReferenceClosureIO,
    testOutputOrderIO,
    testOutputCycleBuildIO,
    testSignedBuildIO,
    testExecWrapper,
    testFetchMirrors,
    testFetchFileUrl,
    testFetchurlUnpack,
    testSubstituteFromCaches,
    testWantedOutputsIO,
    testBuilder,
    testFlatOutputFormIO,

    -- * What the sandbox tests share
    sandboxHelperVar,
    sandboxPastaVar,
    linuxSandboxConfig,
    withHostPython,
    pastaRunsHere,
    pastaChecks,
    pastaFailureChecks,
    nonesuchBuiltinDrv,
    nonesuchBuiltinLog,
    processWaitMicros,
    startWaitMicros,
    waitUntil,
    waitUntilWithin,

    -- * What the removals of a deep tree share
    makeDeepChain,
    deepChainLength,
    deepTreeSpareDescriptors,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as TarEntry
import qualified Codec.Compression.GZip as GZip
import Control.Concurrent (forkIO, threadDelay, throwTo)
import Control.Concurrent.Async
  ( AsyncCancelled (..),
    async,
    asyncThreadId,
    cancel,
    poll,
    wait,
    waitCatch,
    withAsync,
    withAsyncBound,
  )
import Control.Concurrent.MVar (isEmptyMVar, newEmptyMVar, putMVar, readMVar, takeMVar, tryPutMVar, tryReadMVar)
import Control.Exception
  ( AsyncException (..),
    Exception,
    IOException,
    SomeAsyncException,
    SomeException,
    bracket,
    bracket_,
    catches,
    displayException,
    finally,
    fromException,
    throwIO,
    toException,
    try,
  )
import Control.Monad (filterM, guard, replicateM, replicateM_, unless, void, when, (>=>))
import Control.Monad.Except (runExceptT)
import Data.Bits (bit, complement, shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (intToDigit, isDigit)
import Data.Either (fromRight, isLeft, isRight)
import Data.Foldable (for_, toList, traverse_)
import Data.Functor.Identity (Identity (..))
import qualified Data.Graph as Graph
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int32, Int64)
import Data.List (find, inits, isPrefixOf, mapAccumL, nub, partition, sort, sortOn, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Traversable (for)
import Data.Tuple (swap)
import Data.Void (absurd)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Error
  ( Errno (..),
    eACCES,
    eAGAIN,
    eBADF,
    eCONNREFUSED,
    eINVAL,
    eIO,
    eLOOP,
    eMFILE,
    eNOENT,
    eNOTDIR,
    ePERM,
    ePIPE,
    errnoToIOError,
    getErrno,
    throwErrno,
  )
import Foreign.C.String (CWString, withCString, withCWString)
import Foreign.C.Types (CChar, CInt (..), CLong (..), CSize (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, free)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTime)
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import GHC.IO.Exception (IOException (ioe_description, ioe_errno))
import HttpFixture
  ( Reply (..),
    cacheInfoRequest,
    cacheInfoStating,
    httpResponse,
    withBinaryCache,
    withFetchurlServer,
    withHttpServer,
  )
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types.Status as HTTP
import Nix.Builder
  ( AttrsDelivery (..),
    BuildConfig (..),
    BuildLayout (..),
    BuildPlace (..),
    BuildResult (..),
    BuildStop (..),
    BuilderAction (..),
    BuilderAdmission (..),
    BuilderEnding (..),
    BuilderIdentity (..),
    BuilderInvocation (..),
    BuilderRefusal (..),
    BuilderSpawn (..),
    DerivationKind (..),
    EnvironmentShape (..),
    Placement (..),
    SlotHost (..),
    StatusReading (..),
    attrsDelivery,
    buildDerivation,
    buildEnvironment,
    buildPath,
    buildRequests,
    buildRequestsEach,
    buildWithDeps,
    builderActionOf,
    builderCommandLine,
    builderInvocation,
    builderRefusalFor,
    closureUnder,
    defaultBuildConfig,
    endingOfStatus,
    endingText,
    ensurePath,
    execWrapperConfig,
    execWrapperFor,
    fetchUrlsFromEnv,
    homeDirectoryMessage,
    homeRefusal,
    homelessShelter,
    hostEnvironment,
    hostStatusReading,
    readDrvFromStore,
    realiseEffects,
    rewriteEnv,
    rewritePlaceholders,
    runRealising,
    scrubAmbient,
    setAsideForHeldNode,
    slotBuildPlacement,
    slotPlacement,
    spawnFor,
    stopReported,
    substitutablePaths,
    substituteFromCaches,
    substituteOffered,
    trustedAvailability,
    tryFetchUrlsWith,
    unionEnvs,
  )
import Nix.Builder.BuildDir
  ( BuildEnding (..),
    FailedBuilds (..),
    WorkDir (..),
    buildDirFor,
    createBuildDir,
    withBuildDir,
  )
import Nix.Builder.BuildUser (ProcessPrivilege (..), runAsInvoker, signalDescription)
import Nix.Builder.Buildenv
  ( Activity (..),
    DerivationsError (..),
    Element (..),
    builtinBuildenvBuilder,
    elementPackages,
    parseDerivations,
    runBuiltinBuildenv,
  )
import qualified Nix.Builder.Cores as Cores
import Nix.Builder.Job (reapJob, withJobEnd)
import Nix.Builder.Log
  ( emptyPendingLine,
    endBuildLog,
    errorOutput,
    feedBuildLog,
    keepLast,
    withLogTail,
  )
import Nix.Builder.LogMessage (BuilderLine (..), classifyBuilderLine)
import Nix.Builder.Protection (NewPrivileges (..), Personality (..), Protections (..), SyscallFilter (..), personalityFor)
import qualified Nix.Builder.Sandbox as Sandbox
import qualified Nix.Builder.Sandbox.Spawn as Spawn
import Nix.Builder.Settings (helperCandidates)
import Nix.Builder.Timeout (BuildTimeouts (..), Silence (..), TimedOut (..), Watch (..), nanosPerSecond, noTimeouts, releasedSilence, timedOutMessage, watchBuilder)
import Nix.Builder.Unpack
  ( UnpackLimits (..),
    builtinUnpackBuilder,
    defaultUnpackLimits,
    entryComponents,
    envOmit,
    envSrcs,
    resolveLinkTarget,
    runBuiltinUnpack,
  )
import qualified Nix.Cli.Args as Cli
import Nix.Config (NixConfig (..))
import qualified Nix.Config as Config
import qualified Nix.Daemon.Protocol as Proto
import qualified Nix.DependencyGraph as DepGraph
import Nix.Derivation
  ( Derivation (..),
    DerivationOutput (..),
    Platform (..),
    X86_64Level (..),
    currentPlatform,
    platformToText,
    toATerm,
  )
import Nix.Environment (argumentBytes)
import Nix.Eval (NixValue (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Hash (FileIngestionMethod (..), hashPlaceholder, makeFixedOutputPath, sha256Digest)
import qualified Nix.Hash as Hash
import Nix.HostPath
  ( NarTargets (..),
    asciiPath,
    hostNarTargets,
    hostPathBytes,
    hostPathFromBytes,
    hostPathText,
    narLinkTarget,
  )
import Nix.Http
  ( Jitter (..),
    RateLimit (..),
    RetryAfter (..),
    RetryEffects (..),
    RetryHint (..),
    TimedOutResponse (..),
    TransferError (..),
    TransferPolicy (..),
    attemptFailureMessage,
    defaultTransferPolicy,
    errorResponse,
    fetchExceptionFailure,
    ioRetryEffects,
    noRetryHint,
    responseError,
    responseFailure,
    retryAfterHeader,
    retryAfterMs,
    retryDelayBounds,
    retryTransient,
    s3ErrorCode,
    transferBodyReader,
    transferFailureHandlers,
    userAgent,
    withUserAgent,
  )
import Nix.Http.Manager (UnmarkedSocket (..))
import Nix.Http.Timeout (ConnectPhase (..), TransferTimeout (..), defaultTransferTimeouts)
import Nix.Json (Json (..), renderJson)
import Nix.Key (generateSecretKey, renderPublicKey, renderSecretKey, renderSignature, sigKeyName)
import Nix.Logger
  ( ActivityStart (..),
    BuildLogDisplay (..),
    EscapeFilter (..),
    Level (..),
    Logger (..),
    Started (..),
    filterLogLine,
    handleLogger,
    localStoreUrl,
    logError,
    logMessage,
    logWarning,
    logWarningBytes,
    logWarningInfo,
    plainLogger,
    withActivity,
    withBuildActivity,
  )
import qualified Nix.Profile.Generation as Gen
import qualified Nix.Profile.Manifest as Manifest
import Nix.Profile.Tree
  ( BuildEnvFailure (..),
    Built (..),
    EntryKind (..),
    Listing (..),
    Node (..),
    Package (..),
    ReadFailure (..),
    Tree,
    TreeReader (..),
    Warning (..),
    buildEnvFailureText,
    buildProfile,
    propagatedTokens,
    warningText,
  )
import Nix.Push (PushCompression (..), mkNarInfo, preparePath, storePathBasename)
import Nix.Push.Source (localPushSource)
import qualified Nix.Realise as Realise
import Nix.ReferenceOrder (ReferenceCycle (..), orderByReferences)
import Nix.Store
  ( DeleteOutcome (..),
    Store (..),
    acquirePathLock,
    addToStore,
    autoRootsDir,
    canonicalizeMetadata,
    closeStore,
    collectGarbage,
    createTreeDirectory,
    deleteStorePaths,
    fingerprintNarInfo,
    freshCopyPath,
    gcRootsDir,
    indirectRootRecordName,
    isValid,
    openStore,
    pathLockFilePath,
    registrationFor,
    releasePathLock,
    replaceWithCopy,
    replaceWithPrivateCopy,
    rewriteRegularFile,
    storeEntryName,
    tryAcquirePathLock,
    waitingForLockMessage,
    withNewTreeFile,
    writeDrv,
    writeDrvAterm,
  )
import Nix.Store.Access (NamePrefix (..), createPrivateDirectory)
import qualified Nix.Store.Access as Access
import Nix.Store.CaseSensitive (volumeCaseHack)
import Nix.Store.DB
  ( PathInfo (..),
    PathRegistration (..),
    RegistrationTime (..),
    Ultimate (..),
    dbFileName,
    metaDirName,
    queryPathInfo,
    queryReferences,
    registerPaths,
  )
import Nix.Store.EntryName (NameRules (..), hostNameRules)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Inputs
  ( Entry (..),
    Resolution (..),
    failAbsent,
    hopLimit,
    inputRoot,
    isAbsence,
    loopFailure,
    notInInputsReason,
    reachInput,
    reachInputIfPresent,
    resolveInput,
    resolveWith,
  )
import Nix.Store.Ops (StoreOps (..), StoreQueries (..), withLocalStore)
import Nix.Store.Optimise (fileNames)
import Nix.Store.Path
  ( StoreDir (..),
    StorePath,
    defaultStoreDir,
    parseStorePath,
    storePathToFilePath,
    storePathToText,
  )
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Refusal (StoreRefusal (..), untracedRefusal)
import Nix.Store.Tree (moveTree, removeTreeCounting)
import qualified Nix.Substituter as Subst
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import NovaCache.NAR.Stream (narMaxDepth)
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import System.Directory
  ( createDirectoryIfMissing,
    doesDirectoryExist,
    getPermissions,
    getTemporaryDirectory,
  )
import qualified System.Directory as Dir
import qualified System.Directory.OsPath as OsDir
import System.Environment (getEnvironment, getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath (addTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO
  ( Handle,
    IOMode (..),
    hClose,
    hFlush,
    hGetLine,
    hPutStrLn,
    openTempFile,
    stderr,
    stdout,
    withBinaryFile,
  )
import System.IO.Error
  ( doesNotExistErrorType,
    ioeSetErrorString,
    isAlreadyExistsError,
    isDoesNotExistError,
    mkIOError,
    permissionErrorType,
    resourceVanishedErrorType,
    tryIOError,
  )
import qualified System.Info as SI
import System.OsPath (OsPath)
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.CharacterWidth (headerColumns, readWidthTables)
import Test.Harness
  ( TestResult (..),
    allFailures,
    andThen,
    assertEqual,
    assertLeft,
    assertRight,
    buildRecording,
    builderFailedMessage,
    bytesText,
    cannotCheckMessage,
    canonicalAs,
    checkNamed,
    deleteNamed,
    evalDerivationIO,
    evalNixIO,
    exitedMessage,
    exitedReason,
    failedText,
    findTestShell,
    firstBashIn,
    forceRemoveIfExists,
    genFixturePath,
    genTextOf,
    hashMismatchMessage,
    hostToolsEnv,
    inputClosureOf,
    inputClosureWith,
    mkTestBuildDrv,
    narInfoRequest,
    narRequest,
    narSpecFileVector,
    narSpecStr,
    narSpecVector,
    offeredSubstitute,
    profileFixture,
    pureDepGraph,
    quotedAsCxx,
    runTest,
    runTestM,
    servedNar,
    servedPaths,
    signedTestNarInfo,
    symlinksAvailable,
    tarDir,
    tarFile,
    tarPathOrDie,
    testDrvPath,
    testLogger,
    textLogger,
    unexpectedOps,
    withEnvVar,
    withStalledFifo,
    withTempStore,
    withTestShell,
  )
import qualified Test.QuickCheck as QC
import Text.Read (readMaybe)
import UserResources
  ( continueProcess,
    limitOpenDescriptors,
    newSession,
    processSession,
    withCoreDumpsAllowed,
    withDescriptorsPastFileLimit,
    withHangupIgnored,
    withPseudoTerminal,
    withUnixListener,
  )

-- ---------------------------------------------------------------------------
-- Tests: Build orchestrator (Phase 3, Batch 7)
-- ---------------------------------------------------------------------------

testBuildOrchestrator :: IO [Bool]
testBuildOrchestrator = do
  putStrLn "build/orchestrator"
  sequence
    [ -- BuildConfig has caches field
      runTest "defaultBuildConfig has empty caches" $
        assertEqual "empty-caches" [] (bcCaches (defaultBuildConfig defaultStoreDir)),
      -- nova-nix implements no experimental feature, so a .drv that needs
      -- one is refused whatever the configuration, and the configuration
      -- decides what the refusal says.
      runTestM "a .drv a build reads is refused as off or as unimplemented by the configuration's features" $ do
        tmpBase <- getTemporaryDirectory
        let root = tmpBase </> "nova-nix-test-drv-features"
            storeDir = StoreDir root
            floating = StorePath (T.replicate 31 "0" <> "1") "ca.drv"
            aterm = "Derive([(\"out\",\"\",\"sha512\",\"\")],[],[],\"my-system\",\"/bin/bash\",[],[(\"out\",\"\")])"
            readWith features = readDrvFromStore (defaultBuildConfig storeDir) {bcExperimentalFeatures = parseFeatures features} floating
        forceRemoveIfExists root
        createDirectoryIfMissing True root
        BS.writeFile (storePathToFilePath storeDir floating) aterm
        off <- readWith ""
        on <- readWith "ca-derivations"
        other <- readWith "impure-derivations"
        forceRemoveIfExists root
        pure
          ( assertEqual "off" (Left "experimental Nix feature 'ca-derivations' is disabled; add '--extra-experimental-features ca-derivations' to enable it") (void off)
              `andThen` assertEqual "on" (Left "experimental Nix feature 'ca-derivations' is enabled, but nova-nix does not implement it") (void on)
              `andThen` assertEqual "another feature on" (void off) (void other)
          ),
      -- Upstream's shape is a product token with the version; the comment
      -- after it is ours.  What bot mitigation keys on is that there is one.
      runTest "the User-Agent is a nova-nix product token with a version" $
        assertEqual "ua" True ("nova-nix/" `BS.isPrefixOf` userAgent && BS.length userAgent > BS.length "nova-nix/ (+https://github.com/Novavero-AI/nova-nix)"),
      runTestM "withUserAgent sets exactly one User-Agent, replacing any present" $ do
        request0 <- HTTP.parseRequest "http://127.0.0.1/narinfo-hashes"
        let stale = request0 {HTTP.requestHeaders = [("User-Agent", "curl/0"), ("Accept", "*/*")]}
        pure (assertEqual "headers" [("User-Agent", userAgent), ("Accept", "*/*")] (HTTP.requestHeaders (withUserAgent stale))),
      -- On Unix the build's PATH is upstream's, naming no directory
      -- whatever the builder is.
      runTest "a Unix build's PATH is upstream's /path-not-set" $
        foldr
          andThen
          Pass
          [assertEqual (T.pack builder) "/path-not-set" (buildPath UnixEnvironment builder) | builder <- ["bash", "./bash", "./tools/bash", "/store/aaa-bootstrap/bin/bash"]],
      -- A Windows build's PATH must never name the build working
      -- directory: a builder whose directory depends on it, a bare name or
      -- a relative path, adds none.
      runTest "a builder named relative to the working directory adds no PATH entry" $
        foldr
          andThen
          Pass
          [ assertEqual (T.pack builder) False (any (\e -> e == "." || "./" `T.isPrefixOf` e || ".\\" `T.isPrefixOf` e || "tools" `T.isPrefixOf` e) (T.splitOn ";" (buildPath WindowsEnvironment builder)))
          | builder <- ["bash", "./bash", "./tools/bash", "tools/bash"]
          ],
      runTest "an absolute builder opens a Windows build's PATH with its own directory" $
        assertEqual "builder-dir-first" (Just "/store/aaa-bootstrap/bin") (listToMaybe (T.splitOn ";" (buildPath WindowsEnvironment ("/store/aaa-bootstrap/bin" </> "bash")))),
      -- unionEnvs: earlier maps win; on Windows displacement is
      -- case-insensitive and keeps the winner's spelling.
      runTest "unionEnvs left map wins" $
        assertEqual
          "left-bias"
          (Just "build")
          (Map.lookup "A" (unionEnvs [Map.fromList [("A", "build")], Map.fromList [("A", "host")]])),
      runTest "unionEnvs displaces a case variant on Windows" $
        let merged = unionEnvs [Map.fromList [("PATH", "build")], Map.fromList [("Path", "host")]]
         in if SI.os == "mingw32"
              then assertEqual "displaced" (Map.fromList [("PATH", "build")]) merged
              else assertEqual "distinct" (Map.fromList [("PATH", "build"), ("Path", "host")]) merged,
      -- scrubAmbient: nothing ambient survives on Unix; on Windows only
      -- the allowlist passes (keeping its ambient spelling), COMSPEC is
      -- synthesized from SystemRoot, and PATHEXT is pinned.
      runTest "scrubAmbient drops undeclared ambient variables" $
        let ambient =
              Map.fromList
                [ ("SystemRoot", "C:\\WINDOWS"),
                  ("APPDATA", "C:\\Users\\host\\AppData\\Roaming"),
                  ("LANG", "en_US.UTF-8"),
                  ("Path", "C:\\host\\bin")
                ]
            scrubbed = scrubAmbient ambient
         in if SI.os == "mingw32"
              then
                assertEqual
                  "allowlist-only"
                  ( Map.fromList
                      [ ("SystemRoot", "C:\\WINDOWS"),
                        ("COMSPEC", "C:\\WINDOWS\\System32\\cmd.exe"),
                        ("PATHEXT", ".COM;.EXE;.BAT;.CMD")
                      ]
                  )
                  scrubbed
              else assertEqual "empty" Map.empty scrubbed,
      runTest "scrubAmbient pins PATHEXT even without SystemRoot" $
        let scrubbed = scrubAmbient Map.empty
         in if SI.os == "mingw32"
              then assertEqual "pinned" (Map.fromList [("PATHEXT", ".COM;.EXE;.BAT;.CMD")]) scrubbed
              else assertEqual "empty" Map.empty scrubbed,
      -- Build-time placeholder substitution.  Upstream rewrites the whole
      -- @name=value@ string (@runChild@ in local-derivation-goal.cc at
      -- 2.24.9, unix-derivation-builder.cc at 2.36.0), so a sentinel in a
      -- dynamic attribute name is substituted along with the values.
      runTest "rewritePlaceholders substitutes an output sentinel" $
        assertEqual
          "substituted"
          "/store/aaa-p/lib"
          (rewritePlaceholders [("out", "/store/aaa-p")] (hashPlaceholder "out" <> "/lib")),
      runTest "rewritePlaceholders leaves a foreign output's sentinel alone" $
        assertEqual
          "untouched"
          (hashPlaceholder "dev")
          (rewritePlaceholders [("out", "/store/aaa-p")] (hashPlaceholder "dev")),
      runTest "rewriteEnv rewrites names as well as values" $
        let rewrite = rewritePlaceholders [("out", "/store/aaa-p")]
            env = Map.fromList [(hashPlaceholder "out" <> "-flag", hashPlaceholder "out" <> "/lib")]
         in assertEqual
              "name-and-value"
              (Map.fromList [("/store/aaa-p-flag", "/store/aaa-p/lib")])
              (rewriteEnv rewrite env),
      -- BuildConfig with caches
      runTest "BuildConfig accepts caches" $
        let cache = Subst.CacheConfig "https://cache.example.com" ["key"] [] Subst.RequireSigs
            config = (defaultBuildConfig defaultStoreDir) {bcCaches = [cache]}
         in assertEqual "one-cache" 1 (length (bcCaches config)),
      -- buildWithDeps on a simple derivation (no deps, builder fails but graph resolves)
      runTestM "buildWithDeps single drv" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-orch"
        createDirectoryIfMissing True tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let drv =
              Derivation
                { drvOutputs =
                    [ DerivationOutput
                        { doName = "out",
                          doPath = StorePath "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" "test-out",
                          doHashAlgo = "",
                          doHash = ""
                        }
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = "/nonexistent-builder",
                  drvArgs = [],
                  drvEnv = Map.singleton "name" "test"
                }
            drvSP = StorePath "yyyyyyyyyyyyyyyyyyyyyyyyyyyyyyyy" "test.drv"
        -- Write .drv to store so buildWithDeps can read it
        writeDrv store drv drvSP
        let config = defaultBuildConfig (StoreDir tmpStore)
        result <- buildWithDeps config store drv drvSP
        closeStore store
        forceRemoveIfExists tmpStore
        -- Builder will fail (nonexistent) but the graph should resolve
        -- correctly: the failure must come from SPAWNING THE BUILDER, not
        -- from graph resolution or drv reading upstream of it.  On POSIX
        -- the builder fails with exit code 1, why in its log, as upstream's
        -- does; on Windows the spawn's failure names it.
        pure $ case result of
          BuildFailure msg _
            | SI.os /= "mingw32", bytesText msg == exitedMessage drvSP 1 (map doPath (drvOutputs drv)) -> Pass
            | "nonexistent-builder" `T.isInfixOf` bytesText msg -> Pass
            | otherwise -> Fail ("failed before reaching the builder: " <> bytesText msg)
          BuildSuccess _ -> Fail "expected build failure for nonexistent builder",
      -- buildWithDeps with cycle detection (mocked through malformed graph)
      runTest "cycle detection returns failure" $
        let spA = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "a.drv"
            spB = StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "b.drv"
            drvACyc =
              Derivation
                { drvOutputs = [],
                  drvInputDrvs = Map.singleton spB ["out"],
                  drvInputSrcs = [],
                  drvPlatform = X86_64_Linux,
                  drvBuilder = "/bin/sh",
                  drvArgs = [],
                  drvEnv = Map.empty
                }
            drvBCyc =
              Derivation
                { drvOutputs = [],
                  drvInputDrvs = Map.singleton spA ["out"],
                  drvInputSrcs = [],
                  drvPlatform = X86_64_Linux,
                  drvBuilder = "/bin/sh",
                  drvArgs = [],
                  drvEnv = Map.empty
                }
            readFn sp
              | sp == spB = Right drvBCyc
              | sp == spA = Right drvACyc
              | otherwise = Left "unknown"
         in case pureDepGraph readFn drvACyc spA of
              Right graph -> case DepGraph.topoSort graph of
                DepGraph.TopoCycle _ -> Pass
                DepGraph.TopoSorted order -> Fail ("expected cycle, got sorted: " <> T.pack (show order))
              Left err -> Fail ("expected graph to build, got: " <> err),
      -- missing .drv causes failure in dep graph
      runTest "missing drv in dep graph" $
        let sp = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "missing.drv"
            drv =
              Derivation
                { drvOutputs = [],
                  drvInputDrvs = Map.singleton sp ["out"],
                  drvInputSrcs = [],
                  drvPlatform = X86_64_Linux,
                  drvBuilder = "/bin/sh",
                  drvArgs = [],
                  drvEnv = Map.empty
                }
            readFn _ = Left "not found"
         in case pureDepGraph readFn drv (StorePath "rrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrrr" "root.drv") of
              Left _ -> Pass
              Right _ -> Fail "expected failure for missing .drv",
      -- derivation with context creates populated inputDrvs.  Hashing a
      -- dependent derivation reads input modulo hashes from the drv-hash
      -- cache, which only the IO evaluator maintains, so this runs under
      -- evalNixIO (an in-session dependency hits the cache bottom-up).
      runTestM "derivation context populates inputDrvs" $ do
        tmpBase <- getTemporaryDirectory
        result <-
          evalDerivationIO tmpBase $
            T.concat
              [ "let dep = derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; ",
                "main = derivation { name = \"main\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; src = dep.outPath; }; ",
                "in main"
              ]
        pure $ assertRight "drv-ctx-inputs" result $ \drv ->
          if Map.null (drvInputDrvs drv)
            then Fail "expected non-empty drvInputDrvs"
            else Pass,
      -- drv3: a dependent derivation's drvPath is stable across evaluations
      -- (the input modulo substitution is deterministic).
      runTestM "dependent derivation drvPath is deterministic (IO eval)" $ do
        tmpBase <- getTemporaryDirectory
        let expr =
              T.concat
                [ "let dep = derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; ",
                  "main = derivation { name = \"main\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; src = dep.outPath; }; ",
                  "in main.drvPath"
                ]
        r1 <- evalNixIO tmpBase expr
        r2 <- evalNixIO tmpBase expr
        pure $ case (r1, r2) of
          (Right (VStr a _), Right (VStr b _))
            | a == b -> Pass
            | otherwise -> Fail ("drvPath not deterministic: " <> bytesText a <> " vs " <> bytesText b)
          _ -> Fail "expected main.drvPath to evaluate to a string under IO eval",
      -- drv1: embedding another derivation's drvPath (an all-outputs ref) adds
      -- it to inputDrvs carrying the referenced derivation's FULL
      -- output-name set; the IO evaluator recovers the names in-session.
      runTestM "derivation embedding a drvPath lists all its outputs in inputDrvs (IO eval)" $ do
        tmpBase <- getTemporaryDirectory
        let depSrc = "derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; outputs = [ \"out\" \"dev\" ]; }"
        depPathR <- evalNixIO tmpBase ("(" <> depSrc <> ").drvPath")
        result <-
          evalDerivationIO tmpBase $
            T.concat
              [ "let dep = ",
                depSrc,
                "; main = derivation { name = \"main\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; ref = dep.drvPath; }; ",
                "in main"
              ]
        pure $ case (depPathR, result) of
          (Right (VStr depPathBytes _), Right drv) ->
            case parseStorePath defaultStoreDir (bytesText depPathBytes) of
              Nothing -> Fail ("unparseable dep drvPath: " <> bytesText depPathBytes)
              Just depSP -> case Map.lookup depSP (drvInputDrvs drv) of
                Just outs
                  | Set.fromList outs == Set.fromList ["dev", "out"] -> Pass
                  | otherwise -> Fail ("expected the full output set [dev, out], got " <> T.pack (show outs))
                Nothing -> Fail "dep .drv missing from inputDrvs despite the deep drvPath ref"
          other -> Fail ("expected dep drvPath and main's derivation, got " <> T.pack (show other))
    ]

-- | @passAsFile@ on the value a build writes and spawns from, upstream's
-- @initTmpDir@ (local-derivation-goal.cc at 2.24.9).  The file name for
-- @foo@ is the one upstream's own test pins
-- (@tests\/functional\/pass-as-file.sh@ at 2.24.9).
testPassAsFile :: IO [Bool]
testPassAsFile = do
  putStrLn "builder/passAsFile"
  sequence
    [ runTest "an attribute passAsFile names becomes upstream's file and a Path variable" $
        assertRight "delivery" (deliver [("foo", "xyzzy"), ("passAsFile", "foo")]) $ \delivery ->
          assertEqual "files" [(fooName, "xyzzy")] (adFiles delivery)
            `andThen` assertEqual "fooPath" (Just (T.pack fooFile)) (Map.lookup "fooPath" (adEnv delivery))
            `andThen` assertEqual "foo" Nothing (Map.lookup "foo" (adEnv delivery))
            `andThen` assertEqual "passAsFile" (Just "foo") (Map.lookup "passAsFile" (adEnv delivery)),
      -- Upstream's tokenizer splits at space, tab, newline and carriage
      -- return only, so the vertical tab leaves one name, "e\vf", that no
      -- attribute has.
      runTest "passAsFile splits at upstream's separators and skips absent names" $
        let attrs = [(name, "v") | name <- ["a", "b", "c", "d", "e", "f"]]
         in assertRight "delivery" (deliver (("passAsFile", "a\tb\nc\rd  e\vf missing") : attrs)) $ \delivery ->
              assertEqual "path variables" ["aPath", "bPath", "cPath", "dPath"] (filter ("Path" `T.isSuffixOf`) (Map.keys (adEnv delivery)))
                `andThen` assertEqual "files" 4 (length (adFiles delivery))
                `andThen` assertEqual "kept" [Just "v", Just "v"] (map (`Map.lookup` adEnv delivery) ["e", "f"]),
      runTest "an attribute called <name>Path keeps its own value" $
        assertRight "delivery" (deliver [("foo", "x"), ("fooPath", "literal"), ("passAsFile", "foo")]) $ \delivery ->
          assertEqual "fooPath" (Just "literal") (Map.lookup "fooPath" (adEnv delivery))
            `andThen` assertEqual "files" [(fooName, "x")] (adFiles delivery),
      -- The derivation's out is the final path; the build writes elsewhere
      -- when that path is already valid, and the file says where.
      runTest "an output passed as a file leaves the environment for the path it is written to" $
        assertRight "delivery" (deliver [("out", "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-p"), ("passAsFile", "out")]) $ \delivery ->
          assertEqual "out" Nothing (Map.lookup "out" (adEnv delivery))
            `andThen` case Map.lookup "outPath" (adEnv delivery) of
              Just path -> assertEqual "files" [(takeFileName (T.unpack path), TE.encodeUtf8 (T.pack scratchOut))] (adFiles delivery)
              Nothing -> Fail "no outPath variable",
      runTest "a value passed as a file stays bytes" $
        assertRight "as a file" (deliver [("foo", "\xff\xfe"), ("passAsFile", "foo")]) (assertEqual "files" [(fooName, "\xff\xfe")] . adFiles)
          `andThen` assertLeft "as a variable" (deliver [("foo", "\xff\xfe")]),
      runTest "structured attributes ignore passAsFile" $
        let json = "{\"foo\":\"xyzzy\",\"passAsFile\":[\"foo\"]}"
         in assertRight "delivery" (deliver [("__json", json), ("foo", "xyzzy"), ("passAsFile", "foo")]) $ \delivery ->
              assertEqual "files" [".attrs.json", ".attrs.sh"] (map fst (adFiles delivery))
                `andThen` assertEqual "variables" ["NIX_ATTRS_JSON_FILE", "NIX_ATTRS_SH_FILE"] (Map.keys (adEnv delivery)),
      -- The law passAsFile exists for: moving an attribute from the
      -- environment to a file changes where the builder reads it, not what
      -- it reads.  The store directories include one ending in /nix/store,
      -- which a rewrite applied twice would mangle.
      runTestM "an attribute's file holds the bytes its variable would have held" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,) <$> QC.elements storeDirs <*> genRewritable) $ \(dir, value) ->
              let config = defaultBuildConfig (StoreDir dir)
                  bytes = TE.encodeUtf8 value
               in case (deliverWith config [("foo", bytes)], deliverWith config [("foo", bytes), ("passAsFile", "foo")]) of
                    (Right variable, Right file) ->
                      let found = lookup fooName (adFiles file)
                       in QC.counterexample "no file" (isJust found)
                            QC..&&. ((TE.encodeUtf8 <$> Map.lookup "foo" (adEnv variable)) QC.=== found)
                    _ -> QC.counterexample "delivery failed" False
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]
  where
    buildDir = "/build"
    fooName = ".attr-1bp7cri8hplaz6hbz0v4f0nl44rl84q1sg25kgwqzipzd1mv89ic"
    fooFile = buildDir </> fooName
    scratchOut = "/scratch/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-p"
    outputDirs = [("out", scratchOut), ("dev", "/scratch/cccccccccccccccccccccccccccccccc-p-dev")]
    deliverWith config env =
      attrsDelivery config (mkTestBuildDrv "sh" (StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "p") "") {drvEnv = Map.fromList env} buildDir outputDirs
    deliver = deliverWith (defaultBuildConfig defaultStoreDir)
    storeDirs = ["/nix/store", "/home/user/nix/store", "C:\\nix\\store"]
    genRewritable =
      T.concat
        <$> QC.listOf
          ( QC.elements
              [ "/nix/store/",
                "/nix/store/dddddddddddddddddddddddddddddddd-dep",
                hashPlaceholder "out",
                hashPlaceholder "dev",
                hashPlaceholder "lib",
                "/",
                " ",
                "\\",
                "a",
                "\233",
                "\128512"
              ]
          )

-- | A spawned builder is told of its build directory and outputs where it
-- sees them, and is started, with its files written, where they are on
-- disk ('builderInvocation').  Here the two differ, as they do for a
-- builder whose view of the filesystem is not this process's.
testBuilderLayout :: IO [Bool]
testBuilderLayout = do
  putStrLn "builder/layout"
  sequence
    [ runTest "the environment names the build directory where the builder sees it, and it starts where the directory is on disk" $
        assertRight "invocation" (invoke [] []) $ \invocation ->
          assertEqual "the build directory's variables" (map (const (Just (T.pack seenTop))) topVars) (map (`Map.lookup` invEnv invocation) topVars)
            `andThen` assertEqual "the working directory" diskTop (invWorkDir invocation),
      runTest "outputs and their placeholders name each output where the builder sees it" $
        assertRight "invocation" (invoke [("lib", hashPlaceholder "out" <> "/lib")] ["-c", hashPlaceholder "dev"]) $ \invocation ->
          assertEqual "the outputs" [Just (T.pack seenOut), Just (T.pack seenDev)] (map (`Map.lookup` invEnv invocation) ["out", "dev"])
            `andThen` assertEqual "a placeholder in a variable" (Just (T.pack seenOut <> "/lib")) (Map.lookup "lib" (invEnv invocation))
            `andThen` assertEqual "the arguments" ["-c", seenDev] (invArgs invocation),
      runTest "a file passed is named where the builder sees it and written where the directory is on disk" $
        assertRight "invocation" (invoke [("foo", hashPlaceholder "out"), ("passAsFile", "foo")] []) $ \invocation ->
          case invFiles invocation of
            [(written, bytes)] ->
              assertEqual "written in" diskTop (takeDirectory written)
                `andThen` assertEqual "fooPath" (Just (T.pack (seenTop </> takeFileName written))) (Map.lookup "fooPath" (invEnv invocation))
                `andThen` assertEqual "what it holds" (TE.encodeUtf8 (T.pack seenOut)) bytes
            other -> Fail ("expected one file, got " <> T.pack (show other)),
      runTest "structured attributes are named where the builder sees them and hold the outputs it sees" $
        assertRight "invocation" (invoke [("__json", "{\"ref\":\"" <> hashPlaceholder "dev" <> "\"}")] []) $ \invocation ->
          assertEqual
            "the variables"
            [Just (T.pack (seenTop </> ".attrs.json")), Just (T.pack (seenTop </> ".attrs.sh"))]
            (map (`Map.lookup` invEnv invocation) ["NIX_ATTRS_JSON_FILE", "NIX_ATTRS_SH_FILE"])
            `andThen` assertEqual "the files" [diskTop </> ".attrs.json", diskTop </> ".attrs.sh"] (map fst (invFiles invocation))
            `andThen` assertEqual
              "the outputs they name"
              [(True, True, False) | _ <- invFiles invocation]
              [(BS.isInfixOf (encoded seenOut) bytes, BS.isInfixOf (encoded seenDev) bytes, BS.isInfixOf (TE.encodeUtf8 diskRoot) bytes) | (_, bytes) <- invFiles invocation],
      runTestM "nothing a builder is told of names a place on disk, and every file it finds is written in the directory on disk" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genInvocation $ \(env, args) ->
              case invoke env args of
                Left err -> QC.counterexample (T.unpack err) False
                Right invocation ->
                  let told = Map.keys (invEnv invocation) <> Map.elems (invEnv invocation) <> map T.pack (invArgs invocation)
                      onDisk (path, bytes) = takeDirectory path == diskTop && not (BS.isInfixOf (TE.encodeUtf8 diskRoot) bytes)
                   in QC.counterexample (show invocation) (not (any (diskRoot `T.isInfixOf`) told) && all onDisk (invFiles invocation))
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]
  where
    seenTop = "/build"
    diskRoot = "/disk"
    diskTop = T.unpack diskRoot </> "builds" </> "0123"
    seenOut = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-p"
    seenDev = "/nix/store/cccccccccccccccccccccccccccccccc-p-dev"
    onDiskAt seen = BuildPlace seen (T.unpack diskRoot <> seen)
    layout = BuildLayout (BuildPlace seenTop diskTop) [("out", onDiskAt seenOut), ("dev", onDiskAt seenDev)]
    topVars = ["NIX_BUILD_TOP", "TMPDIR", "TEMPDIR", "TMP", "TEMP", if SI.os == "mingw32" then "USERPROFILE" else "PWD"]
    encoded = TE.encodeUtf8 . T.pack
    invoke :: [(Text, Text)] -> [Text] -> Either Text BuilderInvocation
    invoke env args =
      builderInvocation
        (defaultBuildConfig defaultStoreDir)
        (mkTestBuildDrv "sh" (StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "p") "")
          { drvArgs = map TE.encodeUtf8 args,
            drvEnv = Map.fromList [(name, TE.encodeUtf8 value) | (name, value) <- env]
          }
        layout
    piece = QC.elements ["/nix/store/", hashPlaceholder "out", hashPlaceholder "dev", hashPlaceholder "lib", "/", " ", "x"]
    genValue = T.concat <$> QC.listOf piece
    genInvocation = do
      names <- QC.sublistOf ["a", "b", "c"]
      values <- traverse (const genValue) names
      passed <- QC.sublistOf names
      args <- QC.listOf genValue
      pure (("passAsFile", T.unwords passed) : zip names values, args)

-- | The environment a builder is given, which "Nix.Builder" lays out in
-- layers whose order decides which variable wins: on Linux and macOS
-- upstream's, and on Windows nova-nix's own, which stays as it is.  A
-- home directory that exists refuses a build, checked here against
-- directories of the test's own, since the one upstream names cannot be
-- made without privilege.
testBuildEnvironment :: IO [Bool]
testBuildEnvironment = do
  putStrLn "builder/environment"
  tmpBase <- getTemporaryDirectory
  let scratch = tmpBase </> "nova-nix-test-build-environment"
      directory = scratch </> "directory"
      regularFile = scratch </> "file"
      danglingLink = scratch </> "link"
      absent = scratch </> "absent"
      windows = SI.os == "mingw32"
      -- A symlink needs a privilege on Windows that a test does not have.
      existing = [directory, regularFile] <> [danglingLink | not windows]
      withHomes =
        bracket_
          ( do
              forceRemoveIfExists scratch
              createDirectoryIfMissing True directory
              BS.writeFile regularFile ""
              unless windows (Dir.createFileLink (scratch </> "nowhere") danglingLink)
          )
          (forceRemoveIfExists scratch)
      inDarwinSandbox = PlacedInDarwinSandbox "helper" Sandbox.PrivateNetwork
      inLinuxSandbox = PlacedInLinuxSandbox "helper" Sandbox.PrivateNetwork
  sequence
    [ runTest "a Linux or macOS builder is given upstream's variables and no others" $
        assertEqual "environment" unixVariables (environmentOf UnixEnvironment OrdinaryDerivation Map.empty),
      runTest "a fixed-output build is also told its output is checked, and an ordinary one is not" $
        let fixed = environmentOf UnixEnvironment FixedOutputDerivation Map.empty
         in assertEqual "NIX_OUTPUT_CHECKED" (Just "1") (Map.lookup "NIX_OUTPUT_CHECKED" fixed)
              `andThen` assertEqual "the rest" unixVariables (Map.delete "NIX_OUTPUT_CHECKED" fixed)
              `andThen` assertEqual "an ordinary build's" Nothing (Map.lookup "NIX_OUTPUT_CHECKED" (environmentOf UnixEnvironment OrdinaryDerivation Map.empty)),
      -- Upstream copies the derivation's variables over its own defaults,
      -- sets the build directory's after them, and the log descriptor and
      -- the terminal last.
      runTest "on Linux and macOS a derivation's variable wins over the builder's defaults and loses to the build directory's, the log descriptor and the terminal" $
        assertEqual
          "ordinary"
          (sourcesOf [("derivation", "NIX_OUTPUT_CHECKED" : derivationWins), ("builder", builderWins)])
          (sourcesIn UnixEnvironment OrdinaryDerivation)
          `andThen` assertEqual
            "fixed-output"
            (sourcesOf [("derivation", derivationWins), ("builder", "NIX_OUTPUT_CHECKED" : builderWins)])
            (sourcesIn UnixEnvironment FixedOutputDerivation),
      runTest "a Windows builder's environment is nova-nix's own, which a derivation's variables win over throughout" $
        assertEqual "ordinary" windowsVariables (environmentOf WindowsEnvironment OrdinaryDerivation Map.empty)
          `andThen` assertEqual "fixed-output" windowsVariables (environmentOf WindowsEnvironment FixedOutputDerivation Map.empty)
          `andThen` assertEqual "ordinary, the derivation's own" (sourcesOf [("derivation", derivationWins <> builderWins <> ["NIX_OUTPUT_CHECKED"])]) (sourcesIn WindowsEnvironment OrdinaryDerivation)
          `andThen` assertEqual "fixed-output, the derivation's own" (sourcesOf [("derivation", derivationWins <> builderWins <> ["NIX_OUTPUT_CHECKED"])]) (sourcesIn WindowsEnvironment FixedOutputDerivation),
      runTest "the environment follows the host's shape" $
        assertEqual "shape" (if windows then WindowsEnvironment else UnixEnvironment) hostEnvironment,
      -- Upstream writes the log descriptor and the terminal after the
      -- impure variables, so naming them there changes nothing.
      runTest "a fixed-output build's impureEnvVars leave out those a Linux or macOS environment sets last" $
        assertRight "invocation" invocation $ \built ->
          assertEqual "passed" (if windows then ["HTTP_PROXY", "NIX_LOG_FD", "TERM"] else ["HTTP_PROXY"]) (sort (invImpureVars built)),
      runTestM "a home directory that exists refuses a build that runs on the host's filesystem, a directory, a file or a link to nothing alike" $
        withHomes $ do
          unsandboxed <- traverse (\home -> homeRefusal UnixEnvironment home PlacedUnsandboxed) existing
          macOS <- homeRefusal UnixEnvironment directory inDarwinSandbox
          pure $
            assertEqual "unsandboxed" (map (Just . homeDirectoryMessage) existing) unsandboxed
              `andThen` assertEqual "under macOS's sandbox, which leaves the host's filesystem" (Just (homeDirectoryMessage directory)) macOS,
      runTestM "a home directory that exists refuses no build in a Linux chroot, which does not see it, and no Windows build, which is told none" $
        withHomes $ do
          chroot <- homeRefusal UnixEnvironment directory inLinuxSandbox
          windowsRefusals <- traverse (homeRefusal WindowsEnvironment directory) [PlacedUnsandboxed, inDarwinSandbox, inLinuxSandbox]
          pure $
            assertEqual "a Linux chroot" Nothing chroot
              `andThen` assertEqual "Windows" [Nothing, Nothing, Nothing] windowsRefusals,
      runTestM "a home directory that does not exist refuses no build" $
        withHomes $ do
          refusals <- traverse (homeRefusal UnixEnvironment absent) [PlacedUnsandboxed, inDarwinSandbox, inLinuxSandbox]
          pure (assertEqual "refusals" [Nothing, Nothing, Nothing] refusals),
      runTest "the refusal is upstream's words, for upstream's home directory" $
        assertEqual "home" "/homeless-shelter" homelessShelter
          `andThen` assertEqual
            "message"
            "home directory \"/homeless-shelter\" exists; please remove it to assure purity of builds without sandboxing"
            (homeDirectoryMessage homelessShelter)
    ]
  where
    config = defaultBuildConfig defaultStoreDir
    builderPath = "/store/aaa-bash/bin/bash"
    storeText = T.pack (unStoreDir defaultStoreDir)
    coresText = T.pack (show (bcCores config))
    environmentOf shape kind variables = buildEnvironment shape config kind variables builderPath "/build"
    buildDirectoryVariables = [(name, "/build") | name <- ["NIX_BUILD_TOP", "TMPDIR", "TEMPDIR", "TMP", "TEMP"]] :: [(Text, Text)]
    -- Spelled out rather than taken from the constants, so the test pins
    -- the values instead of echoing them.
    unixVariables =
      Map.fromList $
        buildDirectoryVariables
          <> [ ("PWD", "/build"),
               ("HOME", "/homeless-shelter"),
               ("NIX_STORE", storeText),
               ("NIX_BUILD_CORES", coresText),
               ("PATH", "/path-not-set"),
               ("NIX_LOG_FD", "2"),
               ("TERM", "xterm-256color")
             ]
    windowsVariables =
      Map.fromList $
        buildDirectoryVariables
          <> [ ("USERPROFILE", "/build"),
               ("SOURCE_DATE_EPOCH", "315532800"),
               ("NIX_STORE", storeText),
               ("NIX_BUILD_CORES", coresText),
               ("PATH", buildPath WindowsEnvironment builderPath)
             ]
    -- A derivation that sets every variable the builder knows of, each to
    -- a value no builder sets, so a result names who set it.
    fromDerivation = "from-derivation"
    derivationWins = ["HOME", "PATH", "NIX_STORE", "NIX_BUILD_CORES", "SOURCE_DATE_EPOCH", "USERPROFILE"]
    builderWins = ["NIX_BUILD_TOP", "TMPDIR", "TEMPDIR", "TMP", "TEMP", "PWD", "NIX_LOG_FD", "TERM"]
    derivationEnv = Map.fromList [(name, fromDerivation) | name <- derivationWins <> builderWins <> ["NIX_OUTPUT_CHECKED"]] :: Map.Map Text Text
    sourcesIn shape kind =
      Map.map (\value -> if value == fromDerivation then "derivation" else "builder") (Map.intersection (environmentOf shape kind derivationEnv) derivationEnv)
    sourcesOf groups = Map.fromList [(name, source) | (source, names) <- groups, name <- names] :: Map.Map Text Text
    outSP = StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "p"
    invocation =
      builderInvocation
        config
        (mkFixedOutputDrv "sh" outSP "" "sha256" (T.replicate 64 "0"))
          { drvEnv = Map.fromList [("impureEnvVars", "TERM NIX_LOG_FD HTTP_PROXY")]
          }
        (BuildLayout (BuildPlace "/build" "/disk/build") [("out", BuildPlace "/nix/store/out" "/disk/nix/store/out")])

-- | The sandbox's settings, decision, plan, chroot, macOS profile and
-- reports, which "Nix.Builder.Sandbox" works out without IO, held to
-- upstream's (local-derivation-goal.cc and globals.cc at 2.24.9, and
-- darwin-derivation-builder.cc and unix-derivation-builder.cc at 2.36.0).
testSandboxPure :: IO [Bool]
testSandboxPure = do
  putStrLn "builder/sandbox"
  sequence
    [ runTest "sandbox takes true, relaxed and false, under its own name and both of upstream's older ones" $
        foldr
          andThen
          Pass
          [ assertEqual (TE.decodeLatin1 (name <> " = " <> value)) (Right (Just mode)) (ncSandbox <$> Config.resolveConfig [Config.ConfigAssignment name value])
          | name <- ["sandbox", "build-use-chroot", "build-use-sandbox"],
            (value, mode) <- [("true", Sandbox.SandboxEnabled), ("relaxed", Sandbox.SandboxRelaxed), ("false", Sandbox.SandboxDisabled)]
          ],
      runTest "sandbox refuses a value upstream refuses, naming the setting whatever name set it" $
        assertEqual "refusal" (Left "option 'sandbox' has invalid value 'yes'") (ncSandbox <$> Config.resolveConfig [Config.ConfigAssignment "build-use-chroot" "yes"]),
      runTest "sandbox-paths replaces its default where an extra- assignment adds to it, keeping each path's bytes" $
        let resolved assignments = ncSandboxPaths <$> Config.resolveConfig assignments
         in assertEqual "plain, through an alias" (Right (Config.StringSetValue Config.ReplacesDefault (Set.fromList ["/a", "/b=\xff"]))) (resolved [Config.ConfigAssignment "build-chroot-dirs" "/b=\xff /a"])
              `andThen` assertEqual "extra" (Right (Config.StringSetValue Config.KeepsDefault (Set.fromList ["/c"]))) (resolved [Config.ConfigAssignment "extra-sandbox-paths" "/c"])
              `andThen` assertEqual "extra after plain, through an alias" (Right (Config.StringSetValue Config.ReplacesDefault (Set.fromList ["/a", "/c"]))) (resolved [Config.ConfigAssignment "sandbox-paths" "/a", Config.ConfigAssignment "extra-build-sandbox-paths" "/c"]),
      runTest "the other sandbox settings read upstream's values, and those whose defaults take IO stay unset" $
        let set =
              Config.resolveConfig
                [ Config.ConfigAssignment "sandbox-fallback" "false",
                  Config.ConfigAssignment "sandbox-build-dir" "/tmp/b",
                  Config.ConfigAssignment "sandbox-dev-shm-size" "10%",
                  Config.ConfigAssignment "require-drop-supplementary-groups" "yes",
                  Config.ConfigAssignment "ssl-cert-file" "/certs.pem"
                ]
            fields config = (ncSandboxFallback config, ncSandboxBuildDir config, ncSandboxDevShmSize config, ncRequireDropSupplementaryGroups config, ncSslCertFile config)
         in assertEqual "set" (Right (False, "/tmp/b", "10%", Just True, Just "/certs.pem")) (fields <$> set)
              `andThen` assertEqual "defaults" (True, "/build", "50%", Nothing, Nothing) (fields Config.defaultNixConfig)
              `andThen` assertEqual "sandbox unset" Nothing (ncSandbox Config.defaultNixConfig)
              `andThen` assertEqual "extra- reaches no scalar" (Right Config.defaultNixConfig) (Config.resolveConfig [Config.ConfigAssignment "extra-sandbox-build-dir" "/x"]),
      runTest "filter-syscalls is on and allow-new-privileges off until a source sets them" $
        let fields config = (ncFilterSyscalls config, ncAllowNewPrivileges config)
         in assertEqual "defaults" (True, False) (fields Config.defaultNixConfig)
              `andThen` assertEqual "set" (Right (False, True)) (fields <$> Config.resolveConfig [Config.ConfigAssignment "filter-syscalls" "false", Config.ConfigAssignment "allow-new-privileges" "true"]),
      runTest "a build has the 32-bit personality for i686-linux on an x86_64 kernel and for 32-bit ARM Linux, and nova-nix's own for any other system" $
        let onX86_64 = personalityFor X86_64_Linux "x86_64"
         in assertEqual "i686 on x86_64" Linux32Personality (onX86_64 I686_Linux)
              `andThen` assertEqual "i686, nova-nix an i686 program on an x86_64 kernel" Linux32Personality (personalityFor I686_Linux "x86_64" I686_Linux)
              `andThen` assertEqual "i686 on i686" OwnPersonality (personalityFor I686_Linux "i686" I686_Linux)
              `andThen` assertEqual "ARM" [Linux32Personality, Linux32Personality, Linux32Personality] (map (personalityFor Aarch64_Linux "aarch64" . OtherPlatform) ["armv7l-linux", "armv6l-linux", "armv5tel-linux"])
              `andThen` assertEqual "the rest" [OwnPersonality, OwnPersonality, OwnPersonality] (map onX86_64 [X86_64_Linux, Aarch64_Linux, OtherPlatform "x86_64-v3-linux"]),
      runTest "build, eval and trust take upstream's sandbox flags, its older names meaning --relaxed-sandbox as upstream's do, the later flag winning" $
        let mode args = Cli.optSandbox <$> Cli.parseArgs args
         in foldr
              andThen
              Pass
              [ assertEqual (T.pack (unwords arguments)) (Right (Just expected)) (mode arguments)
              | (flag, expected) <-
                  [ ("--sandbox", Sandbox.SandboxEnabled),
                    ("--no-sandbox", Sandbox.SandboxDisabled),
                    ("--relaxed-sandbox", Sandbox.SandboxRelaxed),
                    ("--build-use-chroot", Sandbox.SandboxRelaxed),
                    ("--build-use-sandbox", Sandbox.SandboxRelaxed)
                  ],
                command <- ["build", "eval", "trust"],
                arguments <- [[flag, command, "--expr", "1"], [command, flag, "--expr", "1"], [command, "--expr", "1", flag]]
              ]
              `andThen` assertEqual "the later" (Right (Just Sandbox.SandboxEnabled)) (mode ["build", "--no-sandbox", "--expr", "1", "--sandbox"])
              `andThen` assertEqual "none" (Right Nothing) (mode ["build", "--expr", "1"]),
      runTest "sandbox-paths entries are upstream's: TARGET=SOURCE split at the first =, a bare path naming itself, ? after an optional source" $
        assertEqual
          "entries"
          [ Sandbox.SandboxPath "/a" "/b=c" Sandbox.OptionalPath,
            Sandbox.SandboxPath "/bin/sh" "/host/sh" Sandbox.RequiredPath,
            Sandbox.SandboxPath "/dev/nvidiactl" "/dev/nvidiactl" Sandbox.OptionalPath,
            Sandbox.SandboxPath "/usr" "/usr" Sandbox.RequiredPath
          ]
          (Sandbox.parseSandboxPaths (Set.fromList ["/usr", "/bin/sh=/host/sh", "/dev/nvidiactl?", "/a=/b=c?", ""])),
      runTest "a build is sandboxed as upstream's mode, derivation type and __noChroot decide" $
        let plain = mkTestBuildDrv "/bin/sh" sandboxOutPath ""
            fixed = mkFixedOutputDrv "/bin/sh" sandboxOutPath "" "sha256" (T.replicate 64 "0")
            floating = plain {drvOutputs = [DerivationOutput "out" sandboxOutPath "r:sha256" ""]}
            noChroot drv = drv {drvEnv = Map.insert "__noChroot" "1" (drvEnv drv)}
            refusal = Left "derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' has '__noChroot' set, but that's not allowed when 'sandbox' is 'true'"
            cases =
              [ ("true, input-addressed", Sandbox.SandboxEnabled, plain, Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)),
                ("true, fixed-output", Sandbox.SandboxEnabled, fixed, Right (Sandbox.Sandboxed Sandbox.HostNetwork)),
                ("true, floating", Sandbox.SandboxEnabled, floating, Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)),
                ("true, __noChroot", Sandbox.SandboxEnabled, noChroot plain, refusal),
                ("relaxed, input-addressed", Sandbox.SandboxRelaxed, plain, Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)),
                ("relaxed, fixed-output", Sandbox.SandboxRelaxed, fixed, Right Sandbox.Unsandboxed),
                ("relaxed, floating", Sandbox.SandboxRelaxed, floating, Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)),
                ("relaxed, __noChroot", Sandbox.SandboxRelaxed, noChroot plain, Right Sandbox.Unsandboxed),
                ("false", Sandbox.SandboxDisabled, plain, Right Sandbox.Unsandboxed),
                ("false, __noChroot", Sandbox.SandboxDisabled, noChroot plain, Right Sandbox.Unsandboxed)
              ]
         in foldr andThen Pass [assertEqual label expected (Sandbox.sandboxUse (Just Sandbox.LinuxBackend) mode sandboxDrvPath drv) | (label, mode, drv, expected) <- cases],
      -- Upstream's relaxed lets a derivation take its own build out of the
      -- sandbox, which a client the daemon does not trust would use to leave
      -- the container its Windows slot's build is held to.
      runTestM "a builder placed as a Windows build slot is placed in a container, or in none, as sandbox says for the client the build is for: relaxed reads as true for a client the daemon does not trust, so that its fixed-output build runs in a container on the host's network and a derivation of it that sets __noChroot is refused" $ do
        let plain = mkTestBuildDrv "/bin/sh" sandboxOutPath ""
            fixed = mkFixedOutputDrv "/bin/sh" sandboxOutPath "" "sha256" (T.replicate 64 "0")
            noChroot drv = drv {drvEnv = Map.insert "__noChroot" "1" (drvEnv drv)}
            refusal = Left "derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' has '__noChroot' set, but that's not allowed when 'sandbox' is 'true'"
            host = SlotHost (pure CanStartAsAccount) (\_ -> pure (Right (Sandbox.WindowsBackend, "helper.exe"))) (pure (Right ()))
            placed trust mode drv =
              let config = (defaultBuildConfig defaultStoreDir) {bcSandbox = Sandbox.defaultSandboxConfig {Sandbox.scMode = mode}, bcClientTrust = trust}
               in slotBuildPlacement host Sandbox.ProgramBuilder config sandboxDrvPath drv
            contained network = Right (PlacedInWindowsSandbox "helper.exe" (Sandbox.Contained network))
            uncontained = Right (PlacedInWindowsSandbox "helper.exe" Sandbox.Uncontained)
            cases =
              [ ("relaxed, input-addressed, trusted", Sandbox.TrustedClient, Sandbox.SandboxRelaxed, plain, contained Sandbox.PrivateNetwork),
                ("relaxed, input-addressed, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxRelaxed, plain, contained Sandbox.PrivateNetwork),
                ("relaxed, fixed-output, trusted", Sandbox.TrustedClient, Sandbox.SandboxRelaxed, fixed, uncontained),
                ("relaxed, fixed-output, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxRelaxed, fixed, contained Sandbox.HostNetwork),
                ("relaxed, __noChroot, trusted", Sandbox.TrustedClient, Sandbox.SandboxRelaxed, noChroot plain, uncontained),
                ("relaxed, __noChroot, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxRelaxed, noChroot plain, refusal),
                ("true, __noChroot, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxEnabled, noChroot plain, refusal),
                ("false, __noChroot, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxDisabled, noChroot plain, uncontained),
                ("false, fixed-output, not trusted", Sandbox.UntrustedClient, Sandbox.SandboxDisabled, fixed, uncontained)
              ]
        results <- traverse (\(label, trust, mode, drv, expected) -> assertEqual label expected <$> placed trust mode drv) cases
        pure (foldr andThen Pass results),
      -- A container that cannot open the null device and the mount point
      -- manager fails a build in ways that do not name them, so the check of
      -- the devices comes before each program that is to run in one.
      runTestM "a program placed as a Windows build slot in a container is placed only where the container's devices can be opened, which is asked before each such build, and a builtin and a build in no container ask nothing" $ do
        let plain = mkTestBuildDrv "/bin/sh" sandboxOutPath ""
            lacking = Left "the devices lack the access"
            placedWith answer kind mode = do
              asked <- newIORef (0 :: Int)
              let host = SlotHost (pure CanStartAsAccount) (\_ -> pure (Right (Sandbox.WindowsBackend, "helper.exe"))) (atomicModifyIORef' asked (\count -> (count + 1, answer)))
                  config = (defaultBuildConfig defaultStoreDir) {bcSandbox = Sandbox.defaultSandboxConfig {Sandbox.scMode = mode}}
              placement <- slotBuildPlacement host kind config sandboxDrvPath plain
              (,) placement <$> readIORef asked
            contained = Right (PlacedInWindowsSandbox "helper.exe" (Sandbox.Contained Sandbox.PrivateNetwork))
        program <- placedWith (Right ()) Sandbox.ProgramBuilder Sandbox.SandboxEnabled
        refused <- placedWith lacking Sandbox.ProgramBuilder Sandbox.SandboxEnabled
        builtin <- placedWith lacking Sandbox.BuiltinBuilder Sandbox.SandboxEnabled
        uncontained <- placedWith lacking Sandbox.ProgramBuilder Sandbox.SandboxDisabled
        pure $
          assertEqual "a program in a container, the devices open: placed, the devices asked once" (contained, 1) program
            `andThen` assertEqual "a program in a container, the devices lacking: refused, the devices asked once" (lacking, 1) refused
            `andThen` assertEqual "a builtin: placed in the container its program would run in, the devices never asked" (contained, 0) builtin
            `andThen` assertEqual "a program in no container: placed, the devices never asked" (Right (PlacedInWindowsSandbox "helper.exe" Sandbox.Uncontained), 0) uncontained,
      runTest "__noChroot among structured attributes is a JSON Boolean, and anything else is upstream's error" $
        let structured json = (mkTestBuildDrv "/bin/sh" sandboxOutPath "") {drvEnv = Map.fromList [("__json", json)]}
         in assertEqual "true" (Right Sandbox.Unsandboxed) (Sandbox.sandboxUse (Just Sandbox.LinuxBackend) Sandbox.SandboxRelaxed sandboxDrvPath (structured "{\"__noChroot\":true}"))
              `andThen` assertEqual "false" (Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)) (Sandbox.sandboxUse (Just Sandbox.LinuxBackend) Sandbox.SandboxRelaxed sandboxDrvPath (structured "{\"__noChroot\":false}"))
              `andThen` assertEqual "not a Boolean" (Left "while parsing derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv': while parsing attribute \"__noChroot\": Expected JSON value to be of type 'boolean' but it is of type 'number': 1") (Sandbox.sandboxUse (Just Sandbox.LinuxBackend) Sandbox.SandboxEnabled sandboxDrvPath (structured "{\"__noChroot\":1}")),
      runTest "a plan binds each input and device node read-only, the build directory writable where the builder sees it, and no output" $
        let inputs = sandboxPlanInputs {Sandbox.piInputs = [storeIn "aaaa", storeIn "bbbb"], Sandbox.piOutputs = [storeIn "oooo"], Sandbox.piSandboxPaths = [Sandbox.SandboxPath (storeIn "oooo") "/host/out" Sandbox.RequiredPath]}
         in assertRight "plan" (Sandbox.sandboxPlan inputs) $ \plan ->
              assertEqual
                "binds"
                ( [Sandbox.Bind "/build" "/state/builds/h" Sandbox.ReadWriteBind Sandbox.RequiredPath Sandbox.SourceAsGiven]
                    ++ [Sandbox.Bind node node Sandbox.ReadOnlyBind Sandbox.RequiredPath Sandbox.SourceResolved | node <- sandboxDeviceNodes]
                    ++ [Sandbox.Bind path path Sandbox.ReadOnlyBind Sandbox.RequiredPath Sandbox.SourceAsGiven | path <- [storeIn "aaaa", storeIn "bbbb"]]
                )
                (Sandbox.planBinds plan),
      runTest "a fixed-output build's plan adds the host's network files and CA bundle, optional and read-only, after what is already there" $
        let inputs =
              sandboxPlanInputs
                { Sandbox.piNamespace = Sandbox.HostNamespace,
                  Sandbox.piCaFile = Just "/host/ca.pem",
                  Sandbox.piSandboxPaths = [Sandbox.SandboxPath "/dev/null" "/host/null" Sandbox.RequiredPath, Sandbox.SandboxPath "/etc/hosts" "/host/hosts" Sandbox.OptionalPath]
                }
            optional target source = Sandbox.Bind target source Sandbox.ReadOnlyBind Sandbox.OptionalPath Sandbox.SourceResolved
         in assertRight "plan" (Sandbox.sandboxPlan inputs) $ \plan ->
              assertEqual "/dev/null" [Sandbox.Bind "/dev/null" "/host/null" Sandbox.ReadOnlyBind Sandbox.RequiredPath Sandbox.SourceAsGiven] (filter ((== "/dev/null") . Sandbox.bindTarget) (Sandbox.planBinds plan))
                `andThen` assertEqual
                  "/etc"
                  [ Sandbox.Bind "/etc/hosts" "/host/hosts" Sandbox.ReadOnlyBind Sandbox.OptionalPath Sandbox.SourceAsGiven,
                    optional "/etc/resolv.conf" "/etc/resolv.conf",
                    optional "/etc/services" "/etc/services",
                    optional "/etc/ssl/certs/ca-certificates.crt" "/host/ca.pem"
                  ]
                  (filter (("/etc/" `BS.isPrefixOf`) . Sandbox.bindTarget) (Sandbox.planBinds plan)),
      runTest "a plan binds no device node of its own when /dev is bound whole" $
        assertRight "plan" (Sandbox.sandboxPlan sandboxPlanInputs {Sandbox.piSandboxPaths = [Sandbox.SandboxPath "/dev" "/dev" Sandbox.RequiredPath]}) $ \plan ->
          assertEqual "/dev binds" ["/dev"] (filter ("/dev" `BS.isPrefixOf`) (map Sandbox.bindTarget (Sandbox.planBinds plan))),
      runTest "a sandbox-build-dir that holds the store directory is upstream's error" $
        assertEqual "refusal" (Left "`sandbox-build-dir` must not contain the storeDir") (Sandbox.planBinds <$> Sandbox.sandboxPlan sandboxPlanInputs {Sandbox.piBuildDirSeen = "/nix"}),
      runTestM "every plan binds each input once, no output, the build directory alone writable, and its targets in sorted order" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genSandboxPlanInputs $ \inputs ->
              case Sandbox.sandboxPlan inputs of
                Left reason -> QC.counterexample (T.unpack reason) False
                Right plan ->
                  let binds = Sandbox.planBinds plan
                      targets = map Sandbox.bindTarget binds
                      kept = filter (`notElem` Sandbox.piOutputs inputs) (Sandbox.piInputs inputs)
                      readOnlyOnce path = [Sandbox.bindAccess bind | bind <- binds, Sandbox.bindTarget bind == path] == [Sandbox.ReadOnlyBind]
                      writableTargets = [Sandbox.bindTarget bind | bind <- binds, Sandbox.bindAccess bind == Sandbox.ReadWriteBind]
                   in QC.counterexample (show binds) $
                        and [readOnlyOnce path | path <- kept]
                          && not (any (`elem` Sandbox.piOutputs inputs) targets)
                          && writableTargets == [Sandbox.piBuildDirSeen inputs]
                          && and (zipWith (<) targets (drop 1 targets))
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a plan renders as the helper reads it: the version line, the length of the rest, then the backend, keys and values, each its length, a colon, its bytes and a NUL" $
        let plan = Sandbox.SandboxPlan "/r" "/build" "50%" Sandbox.LoopbackNamespace Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 30001 30000) [Sandbox.Bind "/b" "/s" Sandbox.ReadOnlyBind Sandbox.OptionalPath Sandbox.SourceResolved, Sandbox.Bind "/t" "/u" Sandbox.ReadWriteBind Sandbox.RequiredPath Sandbox.SourceAsGiven] ["LD_PRELOAD=/x.so", "out=/nix/store/o"]
            body =
              BS.concat
                [ "7:backend\NUL5:linux\NUL",
                  "4:root\NUL2:/r\NUL9:build-dir\NUL6:/build\NUL12:dev-shm-size\NUL3:50%\NUL",
                  "11:sandbox-uid\NUL4:1000\NUL11:sandbox-gid\NUL3:100\NUL8:host-uid\NUL5:30001\NUL8:host-gid\NUL5:30000\NUL",
                  "7:network\NUL7:private\NUL11:drop-groups\NUL8:tolerate\NUL",
                  "12:system-calls\NUL8:filtered\NUL14:new-privileges\NUL7:refused\NUL11:personality\NUL3:own\NUL",
                  "4:bind\NUL2:/b\NUL2:/s\NUL3:roc\NUL4:bind\NUL2:/t\NUL2:/u\NUL1:-\NUL",
                  "3:env\NUL16:LD_PRELOAD=/x.so\NUL3:env\NUL16:out=/nix/store/o\NUL"
                ]
         in assertEqual "bytes" ("nova-nix-sandbox-plan 9\n" <> BS8.pack (show (BS.length body)) <> "\n" <> body) (Sandbox.renderPlan plan),
      runTestM "a rendered plan reads back into exactly its fields, whatever bytes they hold" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genPlanAnyBytes $
              \plan -> readRenderedPlan (Sandbox.renderPlan plan) QC.=== Just plan
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the helper's parser reads a rendered plan back into exactly its fields, and refuses one it cannot use as C strings" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.checkCoverage $
              QC.forAll genPlanAnyBytes $ \plan ->
                QC.cover 30 (helperCanUse plan) "the helper can use it" $
                  QC.cover 5 (not (helperCanUse plan) && helperCanUse (withoutNuls plan)) "a NUL alone keeps the helper from using it" $
                    QC.ioProperty $ do
                      let tokens = renderedPlanTokens plan
                      echoed <- helperPlanEcho tokens
                      pure (echoed QC.=== if helperCanUse plan then Right tokens else Left invalidPlan)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the helper's parser takes the backend, each key once and in order, then binds, then entries, and nothing else" $ do
        let framed = BS.concat . map planToken
            singletons = ["backend", "linux", "root", "/r", "build-dir", "/build", "dev-shm-size", "50%", "sandbox-uid", "1000", "sandbox-gid", "100", "host-uid", "501", "host-gid", "20", "network", "private", "drop-groups", "tolerate", "system-calls", "filtered", "new-privileges", "refused", "personality", "own"]
            bind = ["bind", "/t", "/s", "r"]
            entry value = ["env", value]
            -- Entries upstream's execve passes as they are: an empty name,
            -- no '=' at all, and nothing.
            whole = singletons ++ bind ++ entry "=x" ++ entry "no-equals" ++ entry ""
        accepted <- helperPlanEcho (framed whole)
        refused <-
          traverse
            (helperPlanEcho . framed)
            [ singletons ++ ["root", "/again"],
              singletons ++ entry "a=b" ++ bind,
              drop 2 singletons,
              take 2 singletons ++ take 2 (drop 4 singletons) ++ take 2 (drop 2 singletons) ++ drop 6 singletons,
              ["backend", "freebsd"] ++ drop 2 singletons,
              ["backend", "darwin"] ++ drop 2 singletons,
              singletons ++ ["mystery", "x"],
              singletons ++ ["bind", "/t", "/s"],
              singletons ++ ["bind", "t", "/s", "-"],
              singletons ++ ["bind", "/t", "/s", ""],
              singletons ++ ["env"]
            ]
        rawRefused <-
          traverse
            (helperPlanEcho . (framed singletons <>))
            ["x", "02:ab\NUL", "3:env\NUL3:ab\NUL", "3:env\NUL2:ab", "3:env\NUL3:a\NULb\NUL", "99999999999999999999999:x\NUL"]
        pure $
          assertEqual "accepted" (Right (framed whole)) accepted
            `andThen` assertEqual "refused" (replicate 11 (Left invalidPlan)) refused
            `andThen` assertEqual "refused framing" (replicate 6 (Left invalidPlan)) rawRefused,
      runTestM "the helper's parser takes pasta's command line, as many tokens as its count with a program first, after a network of pasta alone" $ do
        let framed = BS.concat . map planToken
            before = ["backend", "linux", "root", "/r", "build-dir", "/build", "dev-shm-size", "50%", "sandbox-uid", "1000", "sandbox-gid", "100", "host-uid", "501", "host-gid", "20", "network"]
            after = ["drop-groups", "tolerate", "system-calls", "filtered", "new-privileges", "refused", "personality", "own"]
            plan network line = framed (before ++ [network] ++ line ++ after)
        accepted <- traverse helperPlanEcho [plan "pasta" ["pasta", "2", "/bin/pasta", "--quiet"], plan "unconnected" []]
        refused <-
          traverse
            helperPlanEcho
            [ plan "pasta" [],
              plan "pasta" ["pasta", "0"],
              plan "pasta" ["pasta", "3", "/bin/pasta", "--quiet"],
              plan "pasta" ["pasta", "1", ""],
              plan "host" ["pasta", "1", "/bin/pasta"],
              plan "mystery" []
            ]
        pure $
          assertEqual "accepted" [Right (plan "pasta" ["pasta", "2", "/bin/pasta", "--quiet"]), Right (plan "unconnected" [])] accepted
            `andThen` assertEqual "refused" (replicate 6 (Left invalidPlan)) refused,
      runTestM "the helper's walk of a bind's mounts finds the mount points the library reads, whatever the text" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.checkCoverage $
              QC.forAll genMountinfo $ \(mountinfo, dir) ->
                let expected = Spawn.mountPointsWithin mountinfo dir
                 in QC.cover 10 (not (null expected)) "a mount point is found" $
                      QC.ioProperty $ do
                        found <- helperMountsWithin mountinfo dir
                        pure (found QC.=== expected)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a fixed-output build's namespace is the host's without pasta-path, and with it one of its own that pasta connects, or none connects without a TUN device; any other build's has a loopback interface alone" $
        let found = Just (Sandbox.PastaHost "/usr/bin/pasta" Sandbox.TunDeviceFound Sandbox.HostIpv6Found)
            missing = Just (Sandbox.PastaHost "/usr/bin/pasta" Sandbox.TunDeviceMissing Sandbox.HostIpv6Found)
         in assertEqual "fixed-output" [Sandbox.HostNamespace, Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found, Sandbox.UnconnectedNamespace] (map (Sandbox.networkNamespace Sandbox.HostNetwork) [Nothing, found, missing])
              `andThen` assertEqual "input-addressed" (replicate 3 Sandbox.LoopbackNamespace) (map (Sandbox.networkNamespace Sandbox.PrivateNetwork) [Nothing, found, missing]),
      runTest "a plan's network that pasta connects carries pasta's command line: its program, the build's addresses and its DNS forwarded, to which the helper adds the pipe it reads and the namespaces" $
        let tokens namespace = renderedPlanTokens (Sandbox.SandboxPlan "/r" "/build" "50%" namespace Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 501 20) [] [])
            between = fst . BS.breakSubstring (planToken "drop-groups") . snd . BS.breakSubstring (planToken "network")
            commandLine =
              [ "/usr/bin/pasta",
                "--quiet",
                "--foreground",
                "--config-net",
                "--gateway",
                "169.254.1.1",
                "--address",
                "169.254.1.2",
                "--netmask",
                "16",
                "--dns-forward",
                "169.254.1.1",
                "--gateway",
                "64:ff9b:1:4b8e:472e:a5c8:a9fe:0101",
                "--address",
                "64:ff9b:1:4b8e:472e:a5c8:a9fe:0102",
                "--dns-forward",
                "64:ff9b:1:4b8e:472e:a5c8:a9fe:0101",
                "--ns-ifname",
                "eth0"
              ]
         in assertEqual "pasta" (foldMap planToken (["network", "pasta", "pasta", "20"] ++ commandLine)) (between (tokens (Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found)))
              `andThen` assertEqual "pasta on a host without IPv6" (foldMap planToken (["network", "pasta", "pasta", "15"] ++ take 12 commandLine ++ ["--ipv4-only", "--ns-ifname", "eth0"])) (between (tokens (Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Missing)))
              `andThen` assertEqual "unconnected" (foldMap planToken ["network", "unconnected"]) (between (tokens Sandbox.UnconnectedNamespace))
              `andThen` assertEqual "host" (foldMap planToken ["network", "host"]) (between (tokens Sandbox.HostNamespace)),
      runTest "a fixed-output build that pasta connects is bound the host's network files and CA bundle but resolv.conf, which its chroot holds with pasta's nameservers, and an unconnected one all of them" $
        let etcBinds namespace = map Sandbox.bindTarget (filter (("/etc/" `BS.isPrefixOf`) . Sandbox.bindTarget) (either (const []) Sandbox.planBinds (Sandbox.sandboxPlan sandboxPlanInputs {Sandbox.piNamespace = namespace, Sandbox.piCaFile = Just "/host/ca.pem"})))
            skeletonFiles hostResolvConf = [(path, contents) | Sandbox.SkeletonFile path contents <- Sandbox.chrootSkeleton "/nix/store" "/build" (Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found) hostResolvConf [], "/etc/" `BS.isPrefixOf` path, path `notElem` ["/etc/passwd", "/etc/group"]]
            nsswitch = ("/etc/nsswitch.conf", "hosts: files dns\nservices: files\n")
         in assertEqual "pasta's binds" ["/etc/hosts", "/etc/services", "/etc/ssl/certs/ca-certificates.crt"] (etcBinds (Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found))
              `andThen` assertEqual "unconnected binds" ["/etc/hosts", "/etc/resolv.conf", "/etc/services", "/etc/ssl/certs/ca-certificates.crt"] (etcBinds Sandbox.UnconnectedNamespace)
              `andThen` assertEqual "pasta's skeleton" [nsswitch, ("/etc/resolv.conf", "search lan\nnameserver 169.254.1.1\nnameserver 64:ff9b:1:4b8e:472e:a5c8:a9fe:0101\n")] (skeletonFiles (Just "nameserver 127.0.0.53\nsearch lan\n"))
              `andThen` assertEqual "a host without resolv.conf" [nsswitch] (skeletonFiles Nothing),
      runTest "a build that pasta connects sees the host's resolv.conf with each nameserver line, as the resolver reads one, replaced by pasta's two, or by its IPv4 one on a host without IPv6" $
        let pastas = "nameserver 169.254.1.1\nnameserver 64:ff9b:1:4b8e:472e:a5c8:a9fe:0101\n"
         in assertEqual "stub resolver" ("# managed\nsearch example.com\noptions edns0 trust-ad\n" <> pastas) (Sandbox.pastaResolvConf Sandbox.HostIpv6Found "# managed\nnameserver 127.0.0.53\nsearch example.com\noptions edns0 trust-ad\n")
              `andThen` assertEqual "tab, IPv6 and no final newline" ("search lan\n" <> pastas) (Sandbox.pastaResolvConf Sandbox.HostIpv6Found "nameserver\t10.0.0.1\nsearch lan\nnameserver ::1")
              `andThen` assertEqual "lines the resolver does not read as nameservers" ("# nameserver 10.0.0.1\n nameserver 10.0.0.2\nnameservers 10.0.0.3\nnameserver\n" <> pastas) (Sandbox.pastaResolvConf Sandbox.HostIpv6Found "# nameserver 10.0.0.1\n nameserver 10.0.0.2\nnameservers 10.0.0.3\nnameserver\n")
              `andThen` assertEqual "empty" pastas (Sandbox.pastaResolvConf Sandbox.HostIpv6Found "")
              `andThen` assertEqual "without IPv6" "search lan\nnameserver 169.254.1.1\n" (Sandbox.pastaResolvConf Sandbox.HostIpv6Missing "nameserver ::1\nsearch lan\n"),
      runTestM "rewriting resolv.conf for pasta keeps every other line in order, names pasta's nameservers alone, and rewrites its own output to itself" $ do
        let genLine = BS.concat <$> QC.listOf (QC.elements ["nameserver", " ", "\t", "10.0.0.1", "search", "#", "options", "\r", "x"])
            genConf = QC.oneof [BS8.unlines <$> QC.listOf genLine, BS8.intercalate "\n" <$> QC.listOf genLine]
            nameserver line = any (`BS.isPrefixOf` line) ["nameserver ", "nameserver\t"]
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genConf $ \conf ->
              let rewritten = Sandbox.pastaResolvConf Sandbox.HostIpv6Found conf
               in filter (not . nameserver) (BS8.lines rewritten) QC.=== filter (not . nameserver) (BS8.lines conf)
                    QC..&&. filter nameserver (BS8.lines rewritten) QC.=== ["nameserver 169.254.1.1", "nameserver 64:ff9b:1:4b8e:472e:a5c8:a9fe:0101"]
                    QC..&&. Sandbox.pastaResolvConf Sandbox.HostIpv6Found rewritten QC.=== rewritten
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a failed step of pasta's, or of the process that holds the build's namespaces for it, names pasta's program, and how either ended before its setup did" $
        let plan = Sandbox.SandboxPlan "/r" "/build" "50%" (Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found) Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 501 20) [] []
            message stage number index = Sandbox.setupFailureMessage plan "/bin/sh" (Sandbox.StatusRecord stage number index)
         in assertEqual "exec" "while setting up the build environment: executing '/usr/bin/pasta': No such file or directory" (message Sandbox.StagePastaExec 2 Nothing)
              `andThen` assertEqual "exit" "while setting up the build environment: program '/usr/bin/pasta' failed with exit code 1" (message Sandbox.StagePastaExit 0 (Just 1))
              `andThen` assertEqual "signal" "while setting up the build environment: program '/usr/bin/pasta' failed due to signal 31" (message Sandbox.StagePastaSignal 0 (Just 31))
              `andThen` assertEqual "timeout" "while setting up the build environment: program '/usr/bin/pasta' did not configure the build's network within 120 seconds" (message Sandbox.StagePastaTimeout 0 (Just 120))
              `andThen` assertEqual "unended" "while setting up the build environment: program '/usr/bin/pasta' closed its standard error before it configured the build's network, and did not end" (message Sandbox.StagePastaUnended 0 Nothing)
              `andThen` assertEqual "holder" "while setting up the build environment: joining the build's network namespace, for '/usr/bin/pasta': Operation not permitted" (message Sandbox.StagePastaHolderNetns 1 Nothing)
              `andThen` assertEqual "holder's capabilities" "while setting up the build environment: giving up its capabilities in the build's namespaces, for '/usr/bin/pasta': Operation not permitted" (message Sandbox.StagePastaHolderCapabilities 1 Nothing)
              `andThen` assertEqual "holder's dumpability" "while setting up the build environment: making itself dumpable in the build's namespaces, for '/usr/bin/pasta': Operation not permitted" (message Sandbox.StagePastaHolderDumpable 1 Nothing)
              `andThen` assertEqual "holder's death signal" "while setting up the build environment: setting its death signal in the build's namespaces, for '/usr/bin/pasta': Invalid argument" (message Sandbox.StagePastaHolderDeathSignal 22 Nothing)
              `andThen` assertEqual "holder's timeout" "while setting up the build environment: the process that holds the build's namespaces for '/usr/bin/pasta' was not in place within 10 seconds" (message Sandbox.StagePastaHolderTimeout 0 (Just 10))
              `andThen` assertEqual "holder's exit" "while setting up the build environment: the process that holds the build's namespaces for '/usr/bin/pasta' exited with code 1 before it was in place" (message Sandbox.StagePastaHolderExit 0 (Just 1))
              `andThen` assertEqual "holder's signal" "while setting up the build environment: the process that holds the build's namespaces for '/usr/bin/pasta' was killed by signal 9 before it was in place" (message Sandbox.StagePastaHolderSignal 0 (Just 9))
              `andThen` assertEqual "holder's report" ("while setting up the build environment: waiting for the process that holds the build's namespaces for '/usr/bin/pasta': " <> Sandbox.errnoDescription 5) (message Sandbox.StagePastaHolderRead 5 Nothing)
              `andThen` assertEqual "command line" ("while setting up the build environment: making the command line of '/usr/bin/pasta': " <> Sandbox.errnoDescription 12) (message Sandbox.StagePastaArguments 12 Nothing)
              `andThen` assertEqual "user namespace" "while setting up the build environment: failed to open userns: Permission denied" (message Sandbox.StagePastaUserns 13 (Just 4242)),
      runTest "the build's /etc/passwd and /etc/group are upstream's" $
        assertEqual "passwd" "root:x:0:0:Nix build user:/build:/noshell\nnixbld:x:1000:100:Nix build user:/build:/noshell\nnobody:x:65534:65534:Nobody:/:/noshell\n" (Sandbox.passwdFile "/build")
          `andThen` assertEqual "group" "root:x:0:\nnixbld:!:100:\nnogroup:x:65534:\n" Sandbox.groupFile,
      runTest "the chroot holds /etc/hosts for a build with a network of its own, nsswitch.conf for one with the host's, and no /dev of its own under a bound one" $
        let files namespace paths = [path | Sandbox.SkeletonFile path _ <- Sandbox.chrootSkeleton "/nix/store" "/build" namespace (Just "nameserver 10.0.0.1\n") paths]
            devEntries paths = [entry | entry <- Sandbox.chrootSkeleton "/nix/store" "/build" Sandbox.LoopbackNamespace Nothing paths, skeletonPath entry == "/dev" || "/dev/" `BS.isPrefixOf` skeletonPath entry]
         in assertEqual "private" ["/etc/passwd", "/etc/group", "/etc/hosts"] (files Sandbox.LoopbackNamespace [])
              `andThen` assertEqual "host" ["/etc/passwd", "/etc/group", "/etc/nsswitch.conf"] (files Sandbox.HostNamespace [])
              `andThen` assertEqual "unconnected" ["/etc/passwd", "/etc/group", "/etc/nsswitch.conf"] (files Sandbox.UnconnectedNamespace [])
              `andThen` assertEqual "/dev bound" [] (devEntries [Sandbox.SandboxPath "/dev" "/dev" Sandbox.RequiredPath])
              `andThen` assertEqual "/dev entries" 7 (length (devEntries [])),
      runTest "each stage reads back from the record the helper writes for it"
        $ foldr andThen Pass
        $ [assertEqual (TE.decodeLatin1 (Sandbox.setupStageName stage)) (Right (Just (Sandbox.StatusRecord stage 13 (Just 4)))) (Sandbox.parseStatus Sandbox.setupStageName (Sandbox.setupStageName stage <> " 13 4\n")) | stage <- [minBound .. maxBound]]
          ++ [assertEqual (TE.decodeLatin1 (Sandbox.probeStageName stage)) (Right (Just (Sandbox.StatusRecord stage 0 Nothing))) (Sandbox.parseStatus Sandbox.probeStageName (Sandbox.probeStageName stage <> " 0 -1\n")) | stage <- [minBound .. maxBound]],
      runTest "a status is nothing, which is no failure, or one whole record, and anything else is refused" $
        let parse = Sandbox.parseStatus Sandbox.setupStageName
         in assertEqual "nothing" (Right Nothing) (parse "")
              `andThen` assertLeft "no newline" (parse "bind 2 0")
              `andThen` assertLeft "two values" (parse "bind 2\n")
              `andThen` assertLeft "two records" (parse "bind 2 0\nexec 2 -1\n")
              `andThen` assertLeft "unknown stage" (parse "mystery 2 0\n")
              `andThen` assertLeft "signed errno" (parse "bind -2 0\n"),
      runTestM "reading a status is total over any bytes" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genStatusBytes $ \bytes ->
              case Sandbox.parseStatus Sandbox.setupStageName bytes of
                Left reason -> QC.property (T.length reason > 0)
                Right Nothing -> QC.property (BS.null bytes)
                Right (Just record) -> QC.property (Sandbox.recordErrno record >= 0)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a failed step is upstream's words, naming the paths a bind's index points at" $
        let plan = Sandbox.SandboxPlan "/r" "/build" "50%" Sandbox.LoopbackNamespace Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 501 20) [Sandbox.Bind "/b" "/s" Sandbox.ReadOnlyBind Sandbox.RequiredPath Sandbox.SourceAsGiven, Sandbox.Bind "/build" "/state/builds/h" Sandbox.ReadWriteBind Sandbox.RequiredPath Sandbox.SourceAsGiven, Sandbox.Bind "/t" "/u" Sandbox.ReadWriteBind Sandbox.RequiredPath Sandbox.SourceAsGiven] []
            message stage number index = Sandbox.setupFailureMessage plan "/bin/sh" (Sandbox.StatusRecord stage number index)
         in assertEqual "bind" "while setting up the build environment: bind mount from '/u' to '/r/t' failed: No such file or directory" (message Sandbox.StageBind 2 (Just 2))
              `andThen` assertEqual "build directory" "while setting up the build environment: changing into '/state/builds/h': No such file or directory" (message Sandbox.StageChdir 2 Nothing)
              `andThen` assertEqual "pipe" "while setting up the build environment: creating pipe: Too many open files" (message Sandbox.StageSync 24 Nothing)
              `andThen` assertEqual "source" "while setting up the build environment: getting attributes of path '/s': No such file or directory" (message Sandbox.StageBindSource 2 (Just 0))
              `andThen` assertEqual "setgroups refused" "while setting up the build environment: setgroups failed. Set the require-drop-supplementary-groups option to false to skip this step." (message Sandbox.StageSetgroups 1 Nothing)
              `andThen` assertEqual "clone" "while setting up the build environment: unable to start build process" (message Sandbox.StageClone 1 Nothing)
              `andThen` assertEqual "filter" "while setting up the build environment: unable to load seccomp BPF program: Permission denied" (message Sandbox.StageFilter 13 Nothing)
              `andThen` assertEqual "no filter" "while setting up the build environment: seccomp is not supported on this platform; you can bypass this error by setting the option 'filter-syscalls' to false, but note that untrusted builds can then create setuid binaries!" (message Sandbox.StageNoFilter 38 Nothing)
              `andThen` assertEqual "exec" "while setting up the build environment: executing '/bin/sh': No such file or directory" (message Sandbox.StageExec 2 Nothing),
      runTest "a failed write of the line that says the sandbox is set up reads in upstream's words on Linux and macOS, and names the build log on Windows" $
        let linuxPlan = Sandbox.SandboxPlan "/r" "/build" "50%" Sandbox.LoopbackNamespace Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 501 20) [] []
            darwinPlan = Sandbox.DarwinPlan "/b" "" Nothing [] []
            Errno brokenPipe = ePIPE
            errorNoData = 232
         in assertEqual "Linux" "while setting up the build environment: write of 2 bytes: Broken pipe" (Sandbox.setupFailureMessage linuxPlan "/bin/sh" (Sandbox.StatusRecord Sandbox.StageReady (fromIntegral brokenPipe) Nothing))
              `andThen` assertEqual "macOS" "while setting up the build environment: write of 2 bytes: Broken pipe" (Sandbox.darwinSetupFailureMessage darwinPlan "/bin/sh" (Sandbox.StatusRecord Sandbox.DarwinStageReady (fromIntegral brokenPipe) Nothing))
              `andThen` assertEqual "Windows" "while setting up the build environment: writing to the build log (Windows error 232)" (Sandbox.windowsSetupFailureMessage "C:\\b" "x.exe" (Sandbox.StatusRecord Sandbox.WindowsStageReady errorNoData Nothing)),
      runTest "a run of the helper is a failed step when it reports one, else the builder's exit, unless the plan never reached it or the sandbox was never set up" $
        let plan = Sandbox.SandboxPlan "/r" "/build" "50%" Sandbox.LoopbackNamespace Sandbox.TolerateKeptGroups strictProtections (Sandbox.BuilderIds 501 20) [] []
            outcome = Sandbox.helperOutcome Sandbox.StageExec Sandbox.setupStageName (Sandbox.setupFailureMessage plan "/bin/sh")
            unfinished = Sandbox.SetupUnfinished ["a note"]
         in assertEqual "record" (Sandbox.SetupIncomplete "while setting up the build environment: cannot set host name: Operation not permitted (previous messages: a note)") (outcome (Right ()) unfinished (ExitFailure 1) "hostname 1 -1\n")
              `andThen` assertEqual "record with no line before it" (Sandbox.SetupIncomplete "while setting up the build environment: cannot set host name: Operation not permitted") (outcome (Right ()) (Sandbox.SetupUnfinished []) (ExitFailure 1) "hostname 1 -1\n")
              `andThen` assertEqual "builder" (Sandbox.BuilderRan (ExitFailure 3)) (outcome (Right ()) Sandbox.SandboxReady (ExitFailure 3) "")
              `andThen` assertEqual "undelivered" (Sandbox.SetupIncomplete "the sandbox helper ended before it read its plan: broken pipe (previous messages: a note)") (outcome (Left "broken pipe") unfinished (ExitFailure 1) "")
              `andThen` assertEqual "a program that cannot be executed is not a setup that failed" (Sandbox.ProgramNotExecuted 2) (outcome (Right ()) Sandbox.SandboxReady (ExitFailure 1) "exec 2 -1\n")
              `andThen` assertEqual "no record, and the sandbox never set up" (Sandbox.SetupEnded (ExitFailure 1) ["a note"]) (outcome (Right ()) unfinished (ExitFailure 1) ""),
      runTest "a helper that ends before it says the sandbox is set up, reporting no step, fails in upstream's words, which give the lines it wrote" $
        let drv = "/nix/store/00000000000000000000000000000000-x.drv"
         in assertEqual "lines" "while waiting for the build environment for '/nix/store/00000000000000000000000000000000-x.drv' to initialize (failed with exit code 1, previous messages: failed to configure sandbox: no|a second line): unexpected EOF reading a line" (Sandbox.setupEndedMessage drv (Just "failed with exit code 1") ["failed to configure sandbox: no", "a second line"])
              `andThen` assertEqual "none, after an exit with 0" "while waiting for the build environment for '/nix/store/00000000000000000000000000000000-x.drv' to initialize (no status, previous messages: ): unexpected EOF reading a line" (Sandbox.setupEndedMessage drv Nothing []),
      runTest "a system without the namespaces is refused in upstream's words, and a fallback warns in upstream's words on Linux and names its cause elsewhere" $
        let apparmor = Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbeAppArmor 0 Nothing)
            upstreamWarning = "auto-disabling sandboxing because the prerequisite namespaces are not available and 'sandbox-fallback' is enabled; use '--no-sandbox' or specify 'sandbox = false' setting to silence this warning"
         in assertEqual "refusal" "this system does not support the kernel namespaces that are required for sandboxing; use '--no-sandbox' to disable sandboxing" (Sandbox.unavailableMessage (Just Sandbox.LinuxBackend) apparmor)
              `andThen` assertEqual "warning" upstreamWarning (Sandbox.fallbackWarning (Just Sandbox.LinuxBackend) apparmor)
              `andThen` assertEqual "warning, an unreadable probe" upstreamWarning (Sandbox.fallbackWarning (Just Sandbox.LinuxBackend) (Sandbox.ProbeUnreadable "unreadable"))
              `andThen` assertEqual "a missing helper names its cause on Linux" "building without a sandbox, since the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix" (Sandbox.fallbackWarning (Just Sandbox.LinuxBackend) Sandbox.HelperNotFound)
              `andThen` assertEqual "a helper that cannot run names its cause on Linux" "building without a sandbox, since the sandbox helper could not be run: no such file" (Sandbox.fallbackWarning (Just Sandbox.LinuxBackend) (Sandbox.HelperUnrunnable "no such file"))
              `andThen` assertEqual "macOS names the cause" "building without a sandbox, since the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix" (Sandbox.fallbackWarning (Just Sandbox.DarwinBackend) Sandbox.HelperNotFound)
              `andThen` assertEqual "no backend names the cause" "building without a sandbox, since sandboxing builds is not supported on this platform" (Sandbox.fallbackWarning Nothing Sandbox.PlatformUnsupported)
              `andThen` assertEqual "no helper" "the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix; use '--no-sandbox' to disable sandboxing" (Sandbox.unavailableMessage (Just Sandbox.LinuxBackend) Sandbox.HelperNotFound),
      runTest "a missing, unrunnable or distrusted helper, or no build account, stops a program and no builtin, and what the probe finds of the system stops both" $
        let causes = [Sandbox.PlatformUnsupported, Sandbox.HelperNotFound, Sandbox.HelperUnrunnable "x", Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbeUserns 1 Nothing), Sandbox.ProbeUnreadable "x", Sandbox.HelperDistrusted "x", Sandbox.NoBuildAccounts]
         in assertEqual "program" (replicate 7 True) (map (Sandbox.stopsBuilder Sandbox.ProgramBuilder) causes)
              `andThen` assertEqual "builtin" [True, False, False, True, True, False, False] (map (Sandbox.stopsBuilder Sandbox.BuiltinBuilder) causes),
      runTest "a sandbox path that is not absolute, or leads out of the sandbox, is refused before the plan is made" $
        let refusal target = Left ("the sandbox path '" <> target <> "' is not an absolute path without a '..' component, so it names no path in the sandbox")
            planWith paths = Sandbox.sandboxPlan sandboxPlanInputs {Sandbox.piSandboxPaths = paths}
            entry target = [Sandbox.SandboxPath target "/host" Sandbox.RequiredPath]
         in assertEqual "up and out" (refusal "/a/../../etc") (planWith (entry "/a/../../etc"))
              `andThen` assertEqual "relative" (refusal "etc") (planWith (entry "etc"))
              `andThen` assertEqual "the build directory" (refusal "/build/..") (Sandbox.sandboxPlan sandboxPlanInputs {Sandbox.piBuildDirSeen = "/build/.."})
              `andThen` assertRight "a name that starts with two dots" (planWith (entry "/a/..b/c")) (const Pass),
      runTest "a sandboxed build as root is refused for want of build users" $
        assertEqual "root" "a sandboxed build as root needs build users: set 'build-users-group' to a group of build users, run nova-nix as a user other than root, or pass '--no-sandbox' to build without the sandbox" Sandbox.rootRefusal,
      runTest "allowed-impure-host-deps keeps its default under extra- and replaces it otherwise, and darwin-log-sandbox-violations is a Boolean that defaults off" $
        assertEqual "plain" (Right (Config.StringSetValue Config.ReplacesDefault (Set.fromList ["/a", "/b"]))) (ncAllowedImpureHostDeps <$> Config.resolveConfig [Config.ConfigAssignment "allowed-impure-host-deps" "/b /a"])
          `andThen` assertEqual "extra" (Right (Config.StringSetValue Config.KeepsDefault (Set.fromList ["/c"]))) (ncAllowedImpureHostDeps <$> Config.resolveConfig [Config.ConfigAssignment "extra-allowed-impure-host-deps" "/c"])
          `andThen` assertEqual "default" (Config.StringSetValue Config.KeepsDefault Set.empty) (ncAllowedImpureHostDeps Config.defaultNixConfig)
          `andThen` assertEqual "log" (Right True) (ncDarwinLogSandboxViolations <$> Config.resolveConfig [Config.ConfigAssignment "darwin-log-sandbox-violations" "yes"])
          `andThen` assertEqual "log default" False (ncDarwinLogSandboxViolations Config.defaultNixConfig)
          `andThen` assertEqual "log refusal" (Left "Boolean setting 'darwin-log-sandbox-violations' has invalid value 'sometimes'") (ncDarwinLogSandboxViolations <$> Config.resolveConfig [Config.ConfigAssignment "darwin-log-sandbox-violations" "sometimes"]),
      runTest "on macOS sandbox = true refuses a derivation that sets __sandboxProfile, which relaxed sandboxes, and Linux reads no profile" $
        let profiled = (mkTestBuildDrv "/bin/sh" sandboxOutPath "") {drvEnv = Map.fromList [("__sandboxProfile", "(allow default)")]}
            emptyProfile = (mkTestBuildDrv "/bin/sh" sandboxOutPath "") {drvEnv = Map.fromList [("__sandboxProfile", "")]}
            structured json = (mkTestBuildDrv "/bin/sh" sandboxOutPath "") {drvEnv = Map.fromList [("__json", json)]}
            darwin = Sandbox.sandboxUse (Just Sandbox.DarwinBackend)
         in assertEqual "true" (Left "derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' specifies a sandbox profile, but this is only allowed when 'sandbox' is 'relaxed'") (darwin Sandbox.SandboxEnabled sandboxDrvPath profiled)
              `andThen` assertEqual "true, structured" (Left "derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' specifies a sandbox profile, but this is only allowed when 'sandbox' is 'relaxed'") (darwin Sandbox.SandboxEnabled sandboxDrvPath (structured "{\"__sandboxProfile\":\"(allow default)\"}"))
              `andThen` assertEqual "true, not a string" (Left "while parsing derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv': while parsing attribute \"__sandboxProfile\": Expected JSON value to be of type 'string' but it is of type 'number': 1") (darwin Sandbox.SandboxEnabled sandboxDrvPath (structured "{\"__sandboxProfile\":1}"))
              `andThen` assertEqual "true, empty" (Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)) (darwin Sandbox.SandboxEnabled sandboxDrvPath emptyProfile)
              `andThen` assertEqual "true, __noChroot first" (Left "derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' has '__noChroot' set, but that's not allowed when 'sandbox' is 'true'") (darwin Sandbox.SandboxEnabled sandboxDrvPath profiled {drvEnv = Map.insert "__noChroot" "1" (drvEnv profiled)})
              `andThen` assertEqual "relaxed" (Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)) (darwin Sandbox.SandboxRelaxed sandboxDrvPath profiled)
              `andThen` assertEqual "Linux" (Right (Sandbox.Sandboxed Sandbox.PrivateNetwork)) (Sandbox.sandboxUse (Just Sandbox.LinuxBackend) Sandbox.SandboxEnabled sandboxDrvPath profiled),
      runTest "a derivation's macOS options are upstream's attributes, from its environment or its structured attributes, a mistyped one refused in 2.36.0's words" $
        let withEnv entries = (mkTestBuildDrv "/bin/sh" sandboxOutPath "") {drvEnv = Map.fromList entries}
            options = Sandbox.darwinOptions sandboxDrvPath
         in assertEqual "none" (Right (Sandbox.DarwinOptions "" Set.empty Sandbox.LocalNetworkingDenied)) (options (withEnv []))
              `andThen` assertEqual "environment" (Right (Sandbox.DarwinOptions "(allow x)" (Set.fromList ["/usr/lib/a", "/bin/sh"]) Sandbox.LocalNetworkingAllowed)) (options (withEnv [("__sandboxProfile", "(allow x)"), ("__impureHostDeps", " /usr/lib/a\t/bin/sh\n/usr/lib/a "), ("__darwinAllowLocalNetworking", "1")]))
              `andThen` assertEqual "structured" (Right (Sandbox.DarwinOptions "(allow y)" (Set.fromList ["/a", "/b"]) Sandbox.LocalNetworkingAllowed)) (options (withEnv [("__json", "{\"__sandboxProfile\":\"(allow y)\",\"__impureHostDeps\":[\"/b\",\"/a\"],\"__darwinAllowLocalNetworking\":true}")]))
              `andThen` assertEqual "an element not a string" (Left "while parsing derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv': while parsing attribute \"__impureHostDeps\": Expected JSON value to be of type 'string' but it is of type 'number': 1") (options (withEnv [("__json", "{\"__impureHostDeps\":[\"/a\",1]}")]))
              `andThen` assertEqual "not a list" (Left "while parsing derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv': while parsing attribute \"__impureHostDeps\": Expected JSON value to be of type 'array' but it is of type 'string': \"/a\"") (options (withEnv [("__json", "{\"__impureHostDeps\":\"/a\"}")])),
      runTest "a macOS build's paths are upstream's pathsInChroot, an input replacing an entry for its target, and their ancestry" $
        assertRight "paths" (Sandbox.darwinPathsInSandbox darwinPathInputs {Sandbox.dpiSandboxPaths = [Sandbox.SandboxPath (storeIn "aaaa") (storeIn "aaaa") Sandbox.OptionalPath, Sandbox.SandboxPath "/bin/sh" "/bin/sh" Sandbox.RequiredPath, Sandbox.SandboxPath "/opt/x" "/opt/x" Sandbox.OptionalPath], Sandbox.dpiSandboxClosure = [storeIn "cccc"], Sandbox.dpiImpureHostDeps = Set.fromList ["/usr/lib/libz.dylib"], Sandbox.dpiAllowedImpureHostDeps = Set.fromList ["/usr/lib"], Sandbox.dpiInputs = [storeIn "aaaa", storeIn "bbbb"]}) $ \paths ->
          assertEqual
            "entries"
            [ Sandbox.DarwinPath "/bin/sh" "/bin/sh" Sandbox.RequiredPath,
              Sandbox.DarwinPath (storeIn "aaaa") (storeIn "aaaa") Sandbox.RequiredPath,
              Sandbox.DarwinPath (storeIn "bbbb") (storeIn "bbbb") Sandbox.RequiredPath,
              Sandbox.DarwinPath (storeIn "cccc") (storeIn "cccc") Sandbox.RequiredPath,
              Sandbox.DarwinPath "/opt/x" "/opt/x" Sandbox.OptionalPath,
              Sandbox.DarwinPath "/private/state/builds/h" "/private/state/builds/h" Sandbox.RequiredPath,
              Sandbox.DarwinPath "/usr/lib/libz.dylib" "/usr/lib/libz.dylib" Sandbox.OptionalPath
            ]
            (Sandbox.dpPaths paths)
            `andThen` assertEqual
              "ancestry"
              ["/", "/bin", "/nix", "/nix/store", "/opt", "/private", "/private/state", "/private/state/builds", "/state", "/state/builds", "/usr", "/usr/lib"]
              (Sandbox.dpAncestry paths),
      runTest "a macOS build's impure host path is upstream's to refuse unless an allowed-impure-host-deps entry holds it, compared by components" $
        let refused dep = Left ("derivation '/nix/store/dddddddddddddddddddddddddddddddd-x.drv' requested impure path '" <> dep <> "', but it was not in allowed-impure-host-deps")
            planned deps allowed = Sandbox.dpPaths <$> Sandbox.darwinPathsInSandbox darwinPathInputs {Sandbox.dpiImpureHostDeps = Set.fromList deps, Sandbox.dpiAllowedImpureHostDeps = Set.fromList allowed}
            optional path = Sandbox.DarwinPath path path Sandbox.OptionalPath
         in assertEqual "a sibling sharing a prefix" (refused "/usr/libexec/x") (planned ["/usr/libexec/x"] ["/usr/lib"])
              `andThen` assertEqual "the entry itself, given loosely" (Right [Sandbox.DarwinPath "/private/state/builds/h" "/private/state/builds/h" Sandbox.RequiredPath, optional "/usr/lib/./a/../"]) (planned ["/usr/lib/./a/../"] ["/usr//lib/"])
              `andThen` assertEqual "beneath the root" (Right [Sandbox.DarwinPath "/private/state/builds/h" "/private/state/builds/h" Sandbox.RequiredPath, optional "/x"]) (planned ["/x"] ["/"])
              `andThen` assertEqual "none allowed" (refused "/bin/sh") (planned ["/bin/sh"] [])
              `andThen` assertEqual "relative" (Left "not an absolute path: \"lib\"") (planned ["lib"] ["/usr/lib"])
              `andThen` assertEqual "a sandbox path that is relative" (Left "the sandbox path 'bin/sh' is not an absolute path without a '..' component, so it names no path in the sandbox") (Sandbox.dpPaths <$> Sandbox.darwinPathsInSandbox darwinPathInputs {Sandbox.dpiSandboxPaths = [Sandbox.SandboxPath "bin/sh" "bin/sh" Sandbox.RequiredPath]})
              `andThen` assertEqual "a sandbox path with a '..' component, as upstream's" (Right [Sandbox.DarwinPath "/private/state/builds/h" "/private/state/builds/h" Sandbox.RequiredPath, Sandbox.DarwinPath "/usr/lib/../lib" "/usr/lib/../lib" Sandbox.RequiredPath]) (Sandbox.dpPaths <$> Sandbox.darwinPathsInSandbox darwinPathInputs {Sandbox.dpiSandboxPaths = [Sandbox.SandboxPath "/usr/lib/../lib" "/usr/lib/../lib" Sandbox.RequiredPath]}),
      runTest "a macOS build's path adds to its profile what lstat found there, in upstream's words when it may not" $
        let required = Sandbox.DarwinPath "/a" "/a" Sandbox.RequiredPath
            optional = Sandbox.DarwinPath "/a" "/a" Sandbox.OptionalPath
            errno (Errno number) = fromIntegral number
         in assertEqual "directory" (Right (Just (Sandbox.Subpath "/a"))) (Sandbox.profileFilter required Sandbox.FoundDirectory)
              `andThen` assertEqual "other" (Right (Just (Sandbox.Literal "/a"))) (Sandbox.profileFilter required Sandbox.FoundOther)
              `andThen` assertEqual "missing, optional" (Right Nothing) (Sandbox.profileFilter optional (Sandbox.LstatFailed (errno eNOTDIR)))
              `andThen` assertEqual "missing, required" (Left "while setting up the build environment: getting attributes of required path '/a: No such file or directory") (Sandbox.profileFilter required (Sandbox.LstatFailed (errno eNOENT)))
              `andThen` assertEqual "unreadable" (Left "while setting up the build environment: getting status of \"/a\": Permission denied") (Sandbox.profileFilter optional (Sandbox.LstatFailed (errno eACCES)))
              `andThen` assertEqual "mapped elsewhere" (Left "while setting up the build environment: can't map \"/bin/sh\" to \"/host/sh\": mismatched impure paths not supported on Darwin") (Sandbox.darwinPathTarget (Sandbox.DarwinPath "/bin/sh" "/host/sh" Sandbox.RequiredPath)),
      runTestM "a macOS build's profile is the checked-in one for the same build" $ do
        cwd <- Dir.getCurrentDirectory
        expected <- BS.readFile (cwd </> "test" </> "data" </> "sandbox-darwin.sb")
        pure (assertEqual "profile" expected (Sandbox.darwinProfile sampleDarwinProfile)),
      runTest "a macOS profile has the network rules for a fixed-output build alone, and logs refusals under darwin-log-sandbox-violations" $
        let private = Sandbox.darwinProfile sampleDarwinProfile {Sandbox.dprNetwork = Sandbox.PrivateNetwork}
            logged = Sandbox.darwinProfile sampleDarwinProfile {Sandbox.dprViolationLog = Sandbox.ViolationsLogged}
            hostRules = Sandbox.darwinProfile sampleDarwinProfile
         in assertEqual "host network" True ("(allow network* (local ip) (remote ip))" `BS.isInfixOf` hostRules)
              `andThen` assertEqual "private network" False ("(allow network* (local ip) (remote ip))" `BS.isInfixOf` private)
              `andThen` assertEqual "trustd, private" False ("com.apple.trustd" `BS.isInfixOf` private)
              `andThen` assertEqual "unlogged" True ("(version 1)\n(deny default (with no-log))\n" `BS.isPrefixOf` hostRules)
              `andThen` assertEqual "logged" True ("(version 1)\n(deny default)\n" `BS.isPrefixOf` logged),
      runTestM "a macOS profile names each path once, escaped, a store path in the group its hash's first character guards, and writes no form without a filter" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.checkCoverage $
              QC.forAll genDarwinProfile $ \profile ->
                let renderedLines = BS8.lines (Sandbox.darwinProfile profile)
                    storePrefix = Sandbox.dprStoreDir profile <> "/"
                    inStore pathFilter = maybe False (not . BS.null) (BS.stripPrefix storePrefix (profileFilterPath pathFilter))
                    (storePaths, otherPaths) = partition inStore (Sandbox.dprPaths profile)
                    forms = profileForms "(allow file-read* process-exec" renderedLines
                    (bucketForms, otherForms) = partition (("\t(require-all" `elem`) . take 1) forms
                    -- A bucket's lines: the guard, its prefix, the
                    -- alternatives, its filters, and the closing line.
                    bucketFilters form = [line | line <- form, "\t\t\t(" `BS.isPrefixOf` line]
                    bucketPrefix form = listToMaybe (mapMaybe (BS.stripPrefix "\t\t(prefix \"" >=> BS.stripSuffix "\")") form)
                    -- A filter line's quoted path, past its kind.
                    quotedPath = BS.drop 1 . BS8.dropWhile (/= ' ') . BS.drop 3
                    guarded form = case bucketPrefix form of
                      Just prefix -> not (null (bucketFilters form)) && all ((("\"" <> prefix) `BS.isPrefixOf`) . quotedPath) (bucketFilters form)
                      Nothing -> False
                    expectedStore = sort (map (("\t\t" <>) . profileFilterLine) storePaths)
                    -- A form opened on a line of its own and closed on
                    -- the next holds no filter.
                    openedEmpty = [line | (line, next) <- zip renderedLines (drop 1 renderedLines), "(allow " `BS.isPrefixOf` line, next == ")"]
                 in QC.cover 5 (length bucketForms > 1) "the store paths take more than one group"
                      $ QC.cover 5 (not (null otherForms)) "other paths take a form of their own"
                      $ QC.counterexample (BS8.unpack (BS8.unlines renderedLines))
                      $ concat otherForms == map profileFilterLine otherPaths
                        && length otherForms <= 1
                        && sort (concatMap bucketFilters bucketForms) == expectedStore
                        && all guarded bucketForms
                        && null openedEmpty
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a macOS profile groups the store paths after every other host path, a group to each first character, in byte order" $
        let profile =
              sampleDarwinProfile
                { Sandbox.dprPaths =
                    [ Sandbox.Subpath "/nix/store/bbbb-two",
                      Sandbox.Literal "/bin/sh",
                      Sandbox.Subpath "/nix/store/aaaa-one",
                      Sandbox.Subpath "/nix/store/bbbb-three"
                    ]
                }
            renderedLines = BS8.lines (Sandbox.darwinProfile profile)
            pathLines = filter (\line -> "(" `BS.isPrefixOf` BS8.dropWhile (== '\t') line && "\t" `BS.isPrefixOf` line && any (`BS.isInfixOf` line) ["/bin/sh", "/nix/store/aaaa-", "/nix/store/bbbb-"]) renderedLines
            prefixes = [line | line <- renderedLines, "\t\t(prefix " `BS.isPrefixOf` line]
         in assertEqual "paths" ["\t(literal \"/bin/sh\")", "\t\t\t(subpath \"/nix/store/aaaa-one\")", "\t\t\t(subpath \"/nix/store/bbbb-two\")", "\t\t\t(subpath \"/nix/store/bbbb-three\")"] pathLines
              `andThen` assertEqual "guards" ["\t\t(prefix \"/nix/store/a\")", "\t\t(prefix \"/nix/store/b\")"] prefixes,
      runTest "a macOS build's profile parameters are upstream's names, the temporary directory the one given without trailing slashes" $
        assertEqual "local networking" [("_NIX_BUILD_TOP", "/b//"), ("_GLOBAL_TMP_DIR", "/b"), ("_ALLOW_LOCAL_NETWORKING", "1")] (Sandbox.darwinParameters "/b//" "/b//" Sandbox.LocalNetworkingAllowed)
          `andThen` assertEqual "none" [("_NIX_BUILD_TOP", "/b"), ("_GLOBAL_TMP_DIR", "/b")] (Sandbox.darwinParameters "/b" "/b" Sandbox.LocalNetworkingDenied)
          `andThen` assertEqual "a build user's" [("_NIX_BUILD_TOP", "/b"), ("_GLOBAL_TMP_DIR", "/private/tmp")] (Sandbox.darwinParameters "/b" "/private/tmp/" Sandbox.LocalNetworkingDenied),
      runTest "a macOS plan renders as the helper reads it: the backend, the build directory, the profile and the build user, each parameter's name and value, then entries" $
        let plan = Sandbox.DarwinPlan "/b" "(version 1)" Nothing [("_NIX_BUILD_TOP", "/b")] ["out=/nix/store/o"]
            framedBody user =
              BS.concat
                [ "7:backend\NUL6:darwin\NUL9:build-dir\NUL2:/b\NUL7:profile\NUL11:(version 1)\NUL",
                  user,
                  "5:param\NUL14:_NIX_BUILD_TOP\NUL2:/b\NUL",
                  "3:env\NUL16:out=/nix/store/o\NUL"
                ]
            rendered body = "nova-nix-sandbox-plan 9\n" <> BS8.pack (show (BS.length body)) <> "\n" <> body
         in assertEqual "as the invoking user" (rendered (framedBody "9:build-uid\NUL1:-\NUL9:build-gid\NUL1:-\NUL")) (Sandbox.renderDarwinPlan plan)
              `andThen` assertEqual "as a build user" (rendered (framedBody "9:build-uid\NUL3:301\NUL9:build-gid\NUL5:30000\NUL")) (Sandbox.renderDarwinPlan plan {Sandbox.darwinPlanBuildUser = Just (Sandbox.BuilderIds 301 30000)}),
      runTestM "the helper's parser reads a rendered macOS plan back into exactly its fields, and refuses one it cannot use" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.checkCoverage $
              QC.forAll genDarwinPlan $ \plan ->
                let usable = darwinPlanUsable plan
                 in QC.cover 30 usable "the helper can use it" $
                      QC.cover 5 (not usable) "the helper cannot use it" $
                        QC.ioProperty $ do
                          let tokens = BS.drop 1 (BS8.dropWhile (/= '\n') (BS.drop (BS.length Sandbox.planVersionLine) (Sandbox.renderDarwinPlan plan)))
                          echoed <- helperPlanEcho tokens
                          pure (echoed QC.=== if usable then Right tokens else Left invalidPlan)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the helper's parser takes a macOS plan's keys once and in order, then params, then entries, and nothing else" $ do
        let framed = BS.concat . map planToken
            withUser uid gid = ["backend", "darwin", "build-dir", "/b", "profile", "(version 1)", "build-uid", uid, "build-gid", gid]
            singletons = withUser "-" "-"
            whole = singletons ++ ["param", "_A", "1", "param", "_B", ""] ++ ["env", "a=b"]
        accepted <- traverse (helperPlanEcho . framed) [whole, withUser "301" "30000"]
        refused <-
          traverse
            (helperPlanEcho . framed)
            [ take 4 singletons,
              take 6 singletons,
              singletons ++ ["bind", "/t", "/s", "r"],
              singletons ++ ["param", "", "1"],
              singletons ++ ["param", "_A"],
              singletons ++ ["env", "a=b", "param", "_A", "1"],
              ["backend", "darwin", "profile", "(version 1)", "build-dir", "/b"],
              ["backend", "darwin", "build-dir", "b", "profile", "(version 1)"],
              withUser "301" "-",
              withUser "-" "30000",
              withUser "x" "30000",
              withUser "301" "2147483648"
            ]
        pure $
          assertEqual "accepted" [Right (framed whole), Right (framed (withUser "301" "30000"))] accepted
            `andThen` assertEqual "refused" (replicate 12 (Left invalidPlan)) refused,
      runTest "the macOS helper's records parse, and each failed step reads in upstream's words" $
        let plan = Sandbox.DarwinPlan "/b" "" Nothing [] []
            message stage number = Sandbox.darwinSetupFailureMessage plan "/bin/sh" (Sandbox.StatusRecord stage number Nothing)
            errno (Errno number) = fromIntegral number
            outcome = Sandbox.helperOutcome Sandbox.DarwinStageExec Sandbox.darwinStageName (Sandbox.darwinSetupFailureMessage plan "/bin/sh")
         in foldr andThen Pass [assertEqual (TE.decodeLatin1 (Sandbox.darwinStageName stage)) (Right (Just (Sandbox.StatusRecord stage 13 Nothing))) (Sandbox.parseStatus Sandbox.darwinStageName (Sandbox.darwinStageName stage <> " 13 -1\n")) | stage <- [minBound .. maxBound]]
              `andThen` assertEqual "chdir" "while setting up the build environment: changing into \"/b\": No such file or directory" (message Sandbox.DarwinStageChdir 2)
              `andThen` assertEqual "fork" "while setting up the build environment: unable to fork: Resource temporarily unavailable" (message Sandbox.DarwinStageFork (errno eAGAIN))
              `andThen` assertEqual "exec" "while setting up the build environment: executing '/bin/sh': Operation not permitted" (message Sandbox.DarwinStageExec 1)
              `andThen` assertEqual "the build log, unwatched" "the sandbox helper cannot watch the build log, which must be pollable (a pipe or a regular file, not /dev/null): Bad file descriptor" (message Sandbox.DarwinStageLogWatch 9)
              `andThen` assertEqual "the report's pipe" "while setting up the build environment: creating pipe: Too many open files" (message Sandbox.DarwinStageReport (errno eMFILE))
              `andThen` assertEqual "the report, unread" "the sandbox helper cannot read the builder's report of its setup: Input/output error" (message Sandbox.DarwinStageRelay (errno eIO))
              `andThen` assertEqual "a Linux stage" (Sandbox.SetupIncomplete "the sandbox helper wrote a status that cannot be read: 'hostname 1 -1\n'") (outcome (Right ()) (Sandbox.SetupUnfinished []) (ExitFailure 1) "hostname 1 -1\n")
              `andThen` assertEqual "builder" (Sandbox.BuilderRan (ExitFailure 3)) (outcome (Right ()) Sandbox.SandboxReady (ExitFailure 3) "")
              `andThen` assertEqual "a program that cannot be executed is not a setup that failed" (Sandbox.ProgramNotExecuted 13) (outcome (Right ()) Sandbox.SandboxReady (ExitFailure 1) "exec 13 -1\n"),
      runTest "a Windows plan renders as the helper reads it: the backend, the build directory, the token, the slot, the command line, the container and the memory cap where there is one, then entries" $
        case Access.sidFromText "S-1-5-21-1-2-3-1001" of
          Nothing -> Fail "the slot's SID does not read as one"
          Just slot ->
            let plan cap = Sandbox.WindowsPlan "C:\\b" 404 slot "\"C:\\x.exe\" \"a b\"" Nothing cap ["PATH=C:\\Windows"]
                contained = (plan Nothing) {Sandbox.windowsPlanContainer = Access.sidFromText "S-1-15-2-1-2-3-4-5-6-7"}
                framed body = "nova-nix-sandbox-plan 9\n" <> BS8.pack (show (BS.length body)) <> "\n" <> body
                prefix =
                  [ "7:backend\NUL7:windows\NUL9:build-dir\NUL4:C:\\b\NUL",
                    "5:token\NUL3:404\NUL8:slot-sid\NUL19:S-1-5-21-1-2-3-1001\NUL",
                    "12:command-line\NUL16:\"C:\\x.exe\" \"a b\"\NUL"
                  ]
                none = "9:container\NUL1:-\NUL"
                environment = "3:env\NUL15:PATH=C:\\Windows\NUL"
             in assertEqual "capped" (framed (BS.concat (prefix ++ [none, "10:memory-cap\NUL9:268435456\NUL", environment]))) (Sandbox.renderWindowsPlan (plan (Just 268435456)))
                  `andThen` assertEqual "uncapped, which names no limit" (framed (BS.concat (prefix ++ [none, environment]))) (Sandbox.renderWindowsPlan (plan Nothing))
                  `andThen` assertEqual "in a container, named by its SID" (framed (BS.concat (prefix ++ ["9:container\NUL22:S-1-15-2-1-2-3-4-5-6-7\NUL", environment]))) (Sandbox.renderWindowsPlan contained),
      runTest "a build slot's builder goes through the helper that passed its probe, and where the helper cannot be run a program is refused and never run as the service" $
        let helper = "C:\\nova\\nova-nix-sandbox.exe"
            probed = Right (Sandbox.WindowsBackend, helper)
            missing = Left Sandbox.HelperNotFound
            cannotEnable = Left (Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbePrivileges 1300 Nothing))
            contained = Sandbox.Contained Sandbox.PrivateNetwork
         in assertEqual "a program" (Right (PlacedInWindowsSandbox helper contained)) (slotPlacement Sandbox.ProgramBuilder contained probed)
              `andThen` assertEqual "a program in no container" (Right (PlacedInWindowsSandbox helper Sandbox.Uncontained)) (slotPlacement Sandbox.ProgramBuilder Sandbox.Uncontained probed)
              `andThen` assertEqual "a builtin" (Right (PlacedInWindowsSandbox helper contained)) (slotPlacement Sandbox.BuiltinBuilder contained probed)
              `andThen` assertEqual "a program, no helper" (Left (Sandbox.slotBuildRefusal Sandbox.HelperNotFound)) (slotPlacement Sandbox.ProgramBuilder contained missing)
              `andThen` assertEqual "a builtin never runs through the helper it lacks" (Right PlacedUnsandboxed) (slotPlacement Sandbox.BuiltinBuilder contained missing)
              `andThen` assertEqual "a program, the privileges not enabled" (Left (Sandbox.slotBuildRefusal (Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbePrivileges 1300 Nothing)))) (slotPlacement Sandbox.ProgramBuilder contained cannotEnable)
              `andThen` assertEqual "a builtin, the privileges not enabled, which holds for the system" (Left (Sandbox.slotBuildRefusal (Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbePrivileges 1300 Nothing)))) (slotPlacement Sandbox.BuiltinBuilder contained cannotEnable),
      runTest "a sandbox with no build account to run a build in is unavailable, in words that name the setting and the way to build without one, and a helper that is not trusted says why" $
        let windows = Just Sandbox.WindowsBackend
            untrusted = Sandbox.HelperDistrusted "C:\\x\\helper.exe is owned by someone"
         in assertEqual "the refusal" "'build-users-group' names no group, so there is no build account to run a sandboxed build as; use '--no-sandbox' to disable sandboxing" (Sandbox.unavailableMessage windows Sandbox.NoBuildAccounts)
              `andThen` assertEqual "the warning" "building without a sandbox, since 'build-users-group' names no group, so there is no build account to run a sandboxed build as" (Sandbox.fallbackWarning windows Sandbox.NoBuildAccounts)
              `andThen` assertEqual "the helper's, as a build slot's refusal" "builds run as a build account, which needs the sandbox helper, and the sandbox helper cannot be trusted with the privileges that start a build as a build account: C:\\x\\helper.exe is owned by someone" (Sandbox.slotBuildRefusal untrusted),
      runTest "the sandbox helper a process that can start a build as another account may run is the one beside its own executable alone" $
        let candidates privilege = helperCandidates privilege "/x/bin" "/y/bin"
         in assertEqual "the service" ["/x/bin"] (map takeDirectory (candidates CanStartAsAccount))
              `andThen` assertEqual "root" ["/x/bin", "/y/bin"] (map takeDirectory (candidates RunsAsRoot))
              `andThen` assertEqual "a process holding one privilege" ["/x/bin", "/y/bin"] (map takeDirectory (candidates HoldsOneStartPrivilege))
              `andThen` assertEqual "any other process" ["/x/bin", "/y/bin"] (map takeDirectory (candidates RunsUnprivileged))
              `andThen` assertEqual "each is the helper" True (all (all (("nova-nix-sandbox" `isPrefixOf`) . takeFileName) . candidates) [CanStartAsAccount, RunsAsRoot, HoldsOneStartPrivilege, RunsUnprivileged]),
      runTest "a builder's command line on Windows is the process library's: each word quoted as the C runtime reads it, a batch file's as cmd.exe does, and what follows cmd.exe's /c as it is" $
        let line = builderCommandLine
            cmdWords = ["if \"%TMPDIR%\"==\"x\" echo ok"]
            samples = [("C:\\b\\x.exe", ["a b", "c\"d", "e\\", "", "f\\\\\"g"]), ("sh.exe", []), ("x.exe", ["--flag=a b"])]
         in assertEqual "plain words" "\"C:\\b\\x.exe\" \"a b\" \"c\\\"d\" \"e\\\\\" \"\" \"f\\\\\\\\\\\"g\"" (line "C:\\b\\x.exe" ["a b", "c\"d", "e\\", "", "f\\\\\"g"])
              `andThen` assertEqual "cmd.exe with /c, the rest as it is" "\"cmd.exe\" /c if \"%TMPDIR%\"==\"x\" echo ok" (line "cmd.exe" ("/c" : cmdWords))
              `andThen` assertEqual "cmd.exe by a path, in any case, /C" "\"C:\\Windows\\System32\\CMD.EXE\" /c echo hi" (line "C:\\Windows\\System32\\CMD.EXE" ["/C", "echo", "hi"])
              `andThen` assertEqual "cmd.exe with no /c is any program" "\"cmd.exe\" \"echo\"" (line "cmd.exe" ["echo"])
              `andThen` assertEqual "a batch file, its arguments as cmd.exe reads them" "\"build.cmd\" ^\"a%%cd:~,%b^\" ^\"x^&y^\"" (line "build.cmd" ["a%b", "x&y"])
              `andThen` assertEqual "a batch file's extension, whatever its case and trailing dots" True (all (\name -> line name ["x"] == "\"" <> name <> "\" ^\"x^\"") ["a.BAT", "b.Cmd", "c.cmd. "])
              `andThen` (if SI.os == "mingw32" then assertEqual "the process library writes the same line" [Proc.showCommandForUser b a | (b, a) <- samples] [line b a | (b, a) <- samples] else Pass),
      runTestM "a builder's command line reads back as the words it was made from, whatever they hold" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll (QC.listOf (QC.listOf (QC.elements ['a', ' ', '"', '\\', '\t', '%', '^', '&', '\xe9']))) $ \arguments ->
              let builder = "C:\\b\\x.exe"
               in readCommandLine (builderCommandLine builder arguments) QC.=== Just (builder : arguments)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the helper's parser reads a rendered Windows plan back into exactly its fields, and refuses one it cannot use" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.checkCoverage $
              QC.forAll genWindowsPlan $ \plan ->
                let usable = windowsPlanUsable plan
                 in QC.cover 30 usable "the helper can use it" $
                      QC.cover 5 (not usable) "the helper cannot use it" $
                        QC.ioProperty $ do
                          let tokens = BS.drop 1 (BS8.dropWhile (/= '\n') (BS.drop (BS.length Sandbox.planVersionLine) (Sandbox.renderWindowsPlan plan)))
                          echoed <- helperPlanEcho tokens
                          pure (echoed QC.=== if usable then Right tokens else Left invalidPlan)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "the helper's parser takes a Windows plan's keys once and in order, then entries, and nothing else" $ do
        let framed = BS.concat . map planToken
            uncapped = ["backend", "windows", "build-dir", "C:\\b", "token", "404", "slot-sid", "S-1-5-18", "command-line", "x.exe", "container", "-"]
            singletons = uncapped ++ ["memory-cap", "1"]
            whole = singletons ++ ["env", "a=b"]
            withValue key value = go singletons
              where
                go (name : old : rest)
                  | name == key = name : value : rest
                  | otherwise = name : old : go rest
                go other = other
            refusals =
              [ take 10 singletons,
                take 11 singletons,
                uncapped ++ ["memory-cap"],
                singletons ++ ["bind", "/t", "/s", "r"],
                singletons ++ ["param", "_A", "1"],
                singletons ++ ["env", "a=b", "memory-cap", "1"],
                singletons ++ ["memory-cap", "1"],
                uncapped ++ ["env", "a=b", "memory-cap", "1"],
                ["backend", "windows", "token", "404", "build-dir", "C:\\b", "slot-sid", "S-1-5-18", "command-line", "x.exe", "container", "-", "memory-cap", "1"],
                ["backend", "windows", "build-dir", "C:\\b", "token", "404", "slot-sid", "S-1-5-18", "memory-cap", "1", "command-line", "x.exe", "container", "-"],
                ["backend", "windows", "build-dir", "C:\\b", "token", "404", "slot-sid", "S-1-5-18", "command-line", "x.exe", "memory-cap", "1"],
                singletons ++ ["desktop", "s\\d"],
                withValue "command-line" "",
                withValue "build-dir" "b",
                withValue "build-dir" "/b",
                withValue "token" "0",
                withValue "token" "2147483648",
                withValue "slot-sid" "SY",
                withValue "container" "S-1-5-18",
                withValue "container" "",
                withValue "memory-cap" "0"
              ]
            acceptances = [whole, uncapped, uncapped ++ ["env", "a=b"], withValue "build-dir" "\\\\server\\share", withValue "build-dir" "c:/b", withValue "container" "S-1-15-2-1-2-3"]
        accepted <- traverse (helperPlanEcho . framed) acceptances
        refused <- traverse (helperPlanEcho . framed) refusals
        pure $
          assertEqual "accepted" (map (Right . framed) acceptances) accepted
            `andThen` assertEqual "refused" (map (const (Left invalidPlan)) refusals) refused,
      runTest "the Windows helper's records parse, each stage under a name of its own, and the probe's check of the privileges is one of its checks" $
        let names = map Sandbox.windowsStageName [minBound .. maxBound]
         in foldr andThen Pass [assertEqual (TE.decodeLatin1 (Sandbox.windowsStageName stage)) (Right (Just (Sandbox.StatusRecord stage 1300 Nothing))) (Sandbox.parseStatus Sandbox.windowsStageName (Sandbox.windowsStageName stage <> " 1300 -1\n")) | stage <- [minBound .. maxBound]]
              `andThen` assertEqual "distinct names" (length names) (Set.size (Set.fromList names))
              `andThen` assertEqual "the probe's" (Right (Just (Sandbox.StatusRecord Sandbox.ProbePrivileges 1300 Nothing))) (Sandbox.parseStatus Sandbox.probeStageName "privileges 1300 -1\n")
              `andThen` assertEqual "the probe's, of the helper's preparation" (Right (Just (Sandbox.StatusRecord Sandbox.ProbeInit 87 Nothing))) (Sandbox.parseStatus Sandbox.probeStageName "init 87 -1\n")
              `andThen` assertEqual "a Linux stage" (Left "the sandbox helper wrote a status that cannot be read: 'pivot 1 -1\n'") (Sandbox.parseStatus Sandbox.windowsStageName "pivot 1 -1\n"),
      -- A build directory another process holds open is left where it is, and
      -- the build's slot is set aside for it where it has one; the warning
      -- is made in every build, one with no slot included.
      runTestM "a build directory that is held open is warned of in a build that ran as the invoking user, which has no slot to set aside" $ do
        said <- newIORef []
        let logger = plainLogger (\level message -> atomicModifyIORef' said (\earlier -> ((level, message) : earlier, ()))) (const (pure ()))
        setAsideForHeldNode logger AsInvoker "the node is held"
        reported <- reverse <$> readIORef said
        pure (assertEqual "reported" [(LevelWarn, "warning: cannot remove the build directory: the node is held")] reported),
      runTestM "the prefix pasta's lines are known by is the one the helper writes them behind" $ do
        written <- BS.readFile ("sandbox" </> "linux.c")
        pure (assertEqual "in the helper's source" True (("pasta_log_prefix[] = \"" <> Sandbox.pastaLinePrefix <> "\";") `BS.isInfixOf` written)),
      -- The helper writes each stage under a string of its own in C, which
      -- nothing but this check ties to the name the service reads it under,
      -- so a name changed on one side would make every record of that stage
      -- unreadable.
      runTestM "each name the service reads a Windows helper's record under is a string the helper's source writes" $ do
        written <- BS.concat <$> traverse BS.readFile ["sandbox" </> "windows.c", "sandbox" </> "nova-nix-sandbox.c"]
        let quoted name = "\"" <> name <> "\""
            absent = [name | stage <- [minBound .. maxBound :: Sandbox.WindowsStage], let name = Sandbox.windowsStageName stage, not (quoted name `BS.isInfixOf` written)]
        pure (assertEqual "the stage names the helper's source does not write" [] absent),
      runTest "a Windows run that leaves processes of the slot's account is read as a build that failed for them, in words that name the process, and a sweep before the build refuses the slot, unless it could not list them" $
        let outcome = Sandbox.windowsHelperOutcome "C:\\b" "x.exe" (Right ()) Sandbox.SandboxReady (ExitFailure 1)
         in assertEqual "a process" (Sandbox.ProcessesRemain "the build account's processes could not all be ended after the build: process 42 remains (Windows error 5)") (outcome "survivors 5 42\n")
              `andThen` assertEqual "a wait that ran out" (Sandbox.ProcessesRemain "the build account's processes could not all be ended after the build (Windows error 1460)") (outcome "survivors 1460 -1\n")
              `andThen` assertEqual "a process ended after the build" (Sandbox.ProcessesRemain "the build account had a process running after the build (process 42), started outside the build's job, which the sandbox helper ended") (outcome "survivors 0 42\n")
              `andThen` assertEqual "the sweep before the build" (Sandbox.SlotRefused "while setting up the build environment: the sandbox helper cannot end the build account's processes (Windows error 5)") (outcome "sweep 5 -1\n")
              `andThen` assertEqual "a listing that failed before the build is a setup step, which refuses no slot" (Sandbox.SetupIncomplete "while setting up the build environment: the sandbox helper cannot list the build account's processes (Windows error 5)") (outcome "process-list 5 -1\n")
              `andThen` assertEqual "a process ended before the build" (Sandbox.SlotRefused "while setting up the build environment: the build account had a process running before the build (process 42), which the sandbox helper ended") (outcome "sweep 0 42\n")
              `andThen` assertEqual "another setup step" (Sandbox.SetupIncomplete "while setting up the build environment: creating the build's job (Windows error 5)") (outcome "job 5 -1\n")
              `andThen` assertEqual "no record" (Sandbox.BuilderRan (ExitFailure 1)) (outcome "")
              `andThen` assertEqual "a process ended before the build, with the helper's note of its program" (Sandbox.SlotRefused "while setting up the build environment: the build account had a process running before the build (process 42), which the sandbox helper ended (previous messages: process 42 (x.exe) was running)") (Sandbox.windowsHelperOutcome "C:\\b" "x.exe" (Right ()) (Sandbox.SetupUnfinished ["process 42 (x.exe) was running"]) (ExitFailure 1) "sweep 0 42\n")
              `andThen` assertEqual "no record, and the sandbox never set up" (Sandbox.SetupEnded (ExitFailure 1) []) (Sandbox.windowsHelperOutcome "C:\\b" "x.exe" (Right ()) (Sandbox.SetupUnfinished []) (ExitFailure 1) ""),
      runTest "on macOS a sandbox that cannot be made fails the build in upstream's words, whatever sandbox-fallback says, which Linux heeds" $
        let refused = Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbeSandbox 0 Nothing)
            darwin = Just Sandbox.DarwinBackend
         in assertEqual "refusal" "while setting up the build environment: failed to configure sandbox" (Sandbox.unavailableMessage darwin refused)
              `andThen` assertEqual "unreadable" "while setting up the build environment: failed to configure sandbox" (Sandbox.unavailableMessage darwin (Sandbox.ProbeUnreadable "x"))
              `andThen` assertEqual "no helper" "the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix; use '--no-sandbox' to disable sandboxing" (Sandbox.unavailableMessage darwin Sandbox.HelperNotFound)
              `andThen` assertEqual "record" (Right (Just (Sandbox.StatusRecord Sandbox.ProbeSandbox 0 Nothing))) (Sandbox.parseStatus Sandbox.probeStageName "sandbox 0 -1\n")
              `andThen` assertEqual "macOS" [Sandbox.RefuseUnsandboxed, Sandbox.RefuseUnsandboxed] (map (Sandbox.backendFallback darwin) [Sandbox.FallBackUnsandboxed, Sandbox.RefuseUnsandboxed])
              `andThen` assertEqual "Linux" [Sandbox.FallBackUnsandboxed, Sandbox.RefuseUnsandboxed] (map (Sandbox.backendFallback (Just Sandbox.LinuxBackend)) [Sandbox.FallBackUnsandboxed, Sandbox.RefuseUnsandboxed]),
      runTest "a macOS profile grants the build none of the user's own: no temporary directory but its own, no terminal, no shared memory, and its defaults no temporary directory" $
        let rendered = Sandbox.darwinProfile sampleDarwinProfile {Sandbox.dprPaths = Sandbox.Subpath "/dev" : Sandbox.dprPaths sampleDarwinProfile}
            renderedLines = BS8.lines rendered
            position needle = listToMaybe [index | (index, line) <- zip [0 :: Int ..] renderedLines, needle `BS.isInfixOf` line]
         in assertEqual "the temporary directory is the build's" [("_NIX_BUILD_TOP", "/b"), ("_GLOBAL_TMP_DIR", "/b")] (Sandbox.darwinParameters "/b" "/b" Sandbox.LocalNetworkingDenied)
              `andThen` assertEqual "no rule on TMPDIR's subpath" False ("(subpath TMPDIR)" `BS.isInfixOf` rendered)
              `andThen` assertEqual "no terminal allowed" False (any (`BS.isInfixOf` rendered) ["(allow file* (literal \"/dev/ptmx\")", "#\"^/dev/ttys[0-9]+\""])
              `andThen` assertEqual "terminals denied after /dev is allowed" (Just True) ((<) <$> position "(subpath \"/dev\")" <*> position "(deny file-read* file-write*")
              `andThen` assertEqual "POSIX semaphores alone" (True, False) ("(allow ipc-posix-sem)" `BS.isInfixOf` rendered, any (`BS.isInfixOf` rendered) ["ipc-posix*", "ipc-sysv", "ipc-posix-shm"])
              `andThen` assertEqual "no temporary directory by default" [] (filter (`Set.member` Sandbox.darwinSandboxPaths) ["/private/tmp", "/private/var/tmp", "/tmp"])
              `andThen` assertEqual "the console denied" True ("\t(literal \"/dev/console\"))" `BS.isInfixOf` rendered),
      runTest "a macOS profile ends with the build's mark, after a derivation's own text, on a line of its own" $
        let rendered = Sandbox.darwinProfile sampleDarwinProfile {Sandbox.dprExtra = "; a comment with no newline"}
            mark = ["(allow mach-lookup (global-name (param \"_NOVA_NIX_BUILD_TOKEN\")))", "(deny mach-lookup (global-name (param \"_NOVA_NIX_BUILD_DECOY\")))"]
            renderedLines = BS8.lines rendered
         in assertEqual "the last lines" mark (drop (length renderedLines - length mark) renderedLines)
              `andThen` assertEqual "the derivation's text, ended" True ("\n; a comment with no newline\n" `BS.isInfixOf` rendered)
    ]
  where
    sandboxDrvPath = StorePath "dddddddddddddddddddddddddddddddd" "x.drv"
    sandboxOutPath = StorePath "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee" "x"
    storeIn hash = "/nix/store/" <> BS.concat (replicate 8 hash) <> "-p"
    skeletonPath entry = case entry of
      Sandbox.SkeletonDir path _ -> path
      Sandbox.SkeletonStoreDir path -> path
      Sandbox.SkeletonFile path _ -> path
      Sandbox.SkeletonLink path _ -> path
    genStatusBytes =
      BS.concat
        <$> QC.listOf
          ( QC.oneof
              [ QC.elements (map Sandbox.setupStageName [minBound .. maxBound]),
                QC.elements [" ", "\n", "13", "-1", "0", "x", "-", "99999999999999999999"],
                BS.pack <$> QC.listOf QC.arbitrary
              ]
          )

-- | The device nodes a plan binds when nothing binds @\/dev@ whole.
sandboxDeviceNodes :: [BS.ByteString]
sandboxDeviceNodes = ["/dev/full", "/dev/null", "/dev/random", "/dev/tty", "/dev/urandom", "/dev/zero"]

-- | A macOS build's path inputs with nothing in them but its store and
-- build directories, the build directory behind a link as macOS's
-- temporary directories are.
darwinPathInputs :: Sandbox.DarwinPathInputs
darwinPathInputs =
  Sandbox.DarwinPathInputs
    { Sandbox.dpiDrvPath = StorePath "dddddddddddddddddddddddddddddddd" "x.drv",
      Sandbox.dpiStoreDir = "/nix/store",
      Sandbox.dpiRealStoreDir = "/nix/store",
      Sandbox.dpiBuildDir = "/state/builds/h",
      Sandbox.dpiRealBuildDir = "/private/state/builds/h",
      Sandbox.dpiSandboxPaths = [],
      Sandbox.dpiSandboxClosure = [],
      Sandbox.dpiImpureHostDeps = Set.empty,
      Sandbox.dpiAllowedImpureHostDeps = Set.empty,
      Sandbox.dpiInputs = []
    }

-- | The macOS profile test/data/sandbox-darwin.sb holds: a fixed-output
-- build's, with a path of each kind, store paths in two groups, one that
-- needs escaping, and a derivation's own text.
sampleDarwinProfile :: Sandbox.DarwinProfile
sampleDarwinProfile =
  Sandbox.DarwinProfile
    { Sandbox.dprViolationLog = Sandbox.ViolationsUnlogged,
      Sandbox.dprNetwork = Sandbox.HostNetwork,
      Sandbox.dprStoreDir = "/nix/store",
      Sandbox.dprOutputs = ["/nix/store/oooooooooooooooooooooooooooooooo-x"],
      Sandbox.dprPaths =
        [ Sandbox.Literal "/bin/sh",
          Sandbox.Subpath "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-dep",
          Sandbox.Literal "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-file",
          Sandbox.Subpath "/private/state/builds/h",
          Sandbox.Literal "/srv/a \"quoted\" \\ name",
          Sandbox.Subpath "/usr/lib"
        ],
      Sandbox.dprAncestry = ["/", "/bin", "/nix", "/nix/store", "/private", "/private/state", "/private/state/builds", "/srv", "/usr"],
      Sandbox.dprExtra = "(allow file-read* (literal \"/etc/extra\"))\n"
    }

-- | The path a profile filter names.
profileFilterPath :: Sandbox.ProfileFilter -> BS.ByteString
profileFilterPath pathFilter = case pathFilter of
  Sandbox.Subpath path -> path
  Sandbox.Literal path -> path

-- | A profile's line for one filter, its path escaped as the profile's
-- reader takes it.
profileFilterLine :: Sandbox.ProfileFilter -> BS.ByteString
profileFilterLine pathFilter = case pathFilter of
  Sandbox.Subpath path -> "\t(subpath \"" <> escaped path <> "\")"
  Sandbox.Literal path -> "\t(literal \"" <> escaped path <> "\")"
  where
    escaped = BS.concatMap (\byte -> if byte == 0x5c || byte == 0x22 then BS.pack [0x5c, byte] else BS.singleton byte)

-- | The lines of each form in a profile's lines that opens with the given
-- line, up to its closing one: a line of its own for a plain form, or the
-- end of a group's guard.
profileForms :: BS.ByteString -> [BS.ByteString] -> [[BS.ByteString]]
profileForms header profileLines = case break (== header) profileLines of
  (_, []) -> []
  (_, _ : rest) -> let (form, after) = break (`elem` [")", "\t\t)))"]) rest in form : profileForms header after

-- | A macOS profile's inputs drawn to stress its forms: a store directory
-- that needs escaping now and then, store paths whose names start with a
-- few characters, a quote among them, other paths holding quotes and
-- backslashes, and now and then no output, path or ancestor at all.
genDarwinProfile :: QC.Gen Sandbox.DarwinProfile
genDarwinProfile = do
  storeDir <- QC.elements ["/nix/store", "/s \"q\"/store"]
  let genParts = QC.choose (1, 6) >>= \count -> QC.vectorOf count (QC.elements ["a", "b/", "\"", "\\", " ", "\xc3\xa0", "store/"])
      genOther = (\parts -> "/" <> BS.concat parts) <$> genParts
      genStorePath = (\first parts -> storeDir <> "/" <> first <> BS.concat parts) <$> QC.elements ["0", "1", "a", "z", "\""] <*> genParts
      genPath = QC.oneof [genOther, genStorePath]
      genFilter = QC.oneof [Sandbox.Subpath <$> genPath, Sandbox.Literal <$> genPath]
  Sandbox.DarwinProfile
    <$> QC.elements [Sandbox.ViolationsUnlogged, Sandbox.ViolationsLogged]
    <*> QC.elements [Sandbox.PrivateNetwork, Sandbox.HostNetwork]
    <*> pure storeDir
    <*> QC.listOf genPath
    <*> (QC.choose (0, 30) >>= \count -> QC.vectorOf count genFilter)
    <*> QC.listOf genPath
    <*> QC.elements ["", "(allow file-read* (literal \"/x\"))\n"]

-- | A macOS plan with any bytes in every field, most often bytes the
-- helper can use.
genDarwinPlan :: QC.Gen Sandbox.DarwinPlan
genDarwinPlan =
  Sandbox.DarwinPlan
    <$> genPath
    <*> genText
    <*> QC.frequency [(4, pure Nothing), (4, Just <$> (Sandbox.BuilderIds <$> genId <*> genId)), (1, Just <$> (Sandbox.BuilderIds <$> QC.choose (idMax + 1, maxBound) <*> genId))]
    <*> few ((,) <$> genName <*> genText)
    <*> few genText
  where
    few gen = QC.choose (0, 3) >>= \count -> QC.vectorOf count gen
    usable = BS.filter (/= 0) <$> genPlanBytes
    genPath = QC.frequency [(12, ("/" <>) <$> usable), (1, genPlanBytes)]
    genName = QC.frequency [(12, ("_" <>) <$> usable), (1, genPlanBytes)]
    genText = QC.frequency [(12, usable), (1, genPlanBytes)]
    genId = QC.choose (0, idMax)

-- | Whether the helper can use a macOS plan: no field holds a NUL, its
-- build directory is absolute, every parameter has a name, and a build
-- user's ids are ones an int holds.
darwinPlanUsable :: Sandbox.DarwinPlan -> Bool
darwinPlanUsable plan =
  all (BS.notElem 0) (Sandbox.darwinPlanBuildDir plan : Sandbox.darwinPlanProfile plan : concat [[name, value] | (name, value) <- Sandbox.darwinPlanParameters plan] ++ Sandbox.darwinPlanEnvironment plan)
    && "/" `BS.isPrefixOf` Sandbox.darwinPlanBuildDir plan
    && not (any (BS.null . fst) (Sandbox.darwinPlanParameters plan))
    && all (\ids -> Sandbox.builderUid ids <= idMax && Sandbox.builderGid ids <= idMax) (Sandbox.darwinPlanBuildUser plan)

-- | The largest id the helper takes, the largest an int holds.
idMax :: Word32
idMax = 2147483647

-- | A Windows plan with any bytes in its byte fields, most often bytes the
-- helper can use, with a memory cap or none, and now and then a token or a
-- memory cap it refuses.
genWindowsPlan :: QC.Gen Sandbox.WindowsPlan
genWindowsPlan =
  Sandbox.WindowsPlan
    <$> QC.frequency [(12, ("C:\\" <>) <$> usable), (1, genPlanBytes)]
    <*> QC.frequency [(12, QC.choose (1, handleValueMax)), (1, QC.elements [0, handleValueMax + 1, maxBound])]
    <*> QC.suchThatMap genSidText Access.sidFromText
    <*> QC.frequency [(12, usable), (1, genPlanBytes)]
    <*> QC.frequency [(6, pure Nothing), (6, Just <$> QC.suchThatMap genContainerText Access.sidFromText), (1, Just <$> QC.suchThatMap genSidText Access.sidFromText)]
    <*> QC.frequency [(8, Just <$> QC.choose (1, maxBound)), (6, pure Nothing), (1, pure (Just 0))]
    <*> few (QC.frequency [(12, usable), (1, genPlanBytes)])
  where
    few gen = QC.choose (0, 3) >>= \count -> QC.vectorOf count gen
    usable = BS.filter (/= 0) <$> genPlanBytes
    genSidText = do
      subauthorities <- QC.choose (1, 15) >>= \count -> QC.vectorOf count (QC.choose (0, 4294967295 :: Integer))
      authority <- QC.elements [1, 5 :: Integer]
      pure (T.intercalate "-" ("S-1" : map (T.pack . show) (authority : subauthorities)))
    genContainerText = do
      subauthorities <- QC.vectorOf 7 (QC.choose (0, 4294967295 :: Integer))
      pure (T.intercalate "-" ("S-1-15-2" : map (T.pack . show) subauthorities))

-- | The largest value of a handle the helper takes, the largest an int
-- holds.
handleValueMax :: Word32
handleValueMax = idMax

-- | Whether the helper can use a Windows plan: no field holds a NUL, its
-- build directory is absolute, its token a value a handle has, its command
-- line is not empty, its container, where it names one, is an
-- AppContainer's SID, and its memory cap, where it has one, is above 0.
windowsPlanUsable :: Sandbox.WindowsPlan -> Bool
windowsPlanUsable plan =
  all (BS.notElem 0) (Sandbox.windowsPlanBuildDir plan : Sandbox.windowsPlanCommandLine plan : Sandbox.windowsPlanEnvironment plan)
    && windowsAbsolute (Sandbox.windowsPlanBuildDir plan)
    && Sandbox.windowsPlanToken plan >= 1
    && Sandbox.windowsPlanToken plan <= handleValueMax
    && not (BS.null (Sandbox.windowsPlanCommandLine plan))
    && maybe True (("S-1-15-2-" `T.isPrefixOf`) . Access.sidText) (Sandbox.windowsPlanContainer plan)
    && maybe True (> 0) (Sandbox.windowsPlanMemoryCap plan)
  where
    windowsAbsolute path = case BS8.unpack (BS.take 3 path) of
      [letter, ':', separator] -> isAsciiLetter letter && separator `elem` ['\\', '/']
      _ -> "\\\\" `BS.isPrefixOf` path
    isAsciiLetter letter = letter `elem` (['A' .. 'Z'] ++ ['a' .. 'z'])

-- | The protections upstream's default settings give a build for this
-- machine's own system.
strictProtections :: Protections
strictProtections = Protections SyscallsFiltered NewPrivilegesRefused OwnPersonality

-- | The words a command line holds as the C runtime and
-- @CommandLineToArgvW@ read the arguments after a program's name: a
-- backslash run before a quote is halved and the quote, if the run was
-- odd, taken as it is; a quote otherwise opens or closes a quoted part,
-- where spaces and tabs belong to the word; and a space or tab outside one
-- ends it.  The program's name has no escapes, and ends at its closing
-- quote.  'Nothing' for a line that is not one of a program in quotes.
readCommandLine :: String -> Maybe [String]
readCommandLine line = case line of
  '"' : rest -> case break (== '"') rest of
    (program, '"' : after) -> (program :) <$> Just (arguments (dropWhile isBlank after))
    _ -> Nothing
  _ -> Nothing
  where
    isBlank character = character == ' ' || character == '\t'
    arguments [] = []
    arguments text = let (word, rest) = argument False "" text in word : arguments (dropWhile isBlank rest)
    argument quoted taken text = case text of
      [] -> (reverse taken, [])
      '\\' : _ ->
        let (slashes, rest) = span (== '\\') text
            count = length slashes
         in case rest of
              '"' : after
                | even count -> argument (not quoted) (replicate (count `div` 2) '\\' ++ taken) after
                | otherwise -> argument quoted ('"' : replicate (count `div` 2) '\\' ++ taken) after
              _ -> argument quoted (slashes ++ taken) rest
      '"' : after -> argument (not quoted) taken after
      character : after
        | not quoted && isBlank character -> (reverse taken, text)
        | otherwise -> argument quoted (character : taken) after

-- | A plan's inputs with nothing in them but a root and a build directory.
sandboxPlanInputs :: Sandbox.PlanInputs
sandboxPlanInputs =
  Sandbox.PlanInputs
    { Sandbox.piRoot = "/chroot/root",
      Sandbox.piStoreDir = "/nix/store",
      Sandbox.piBuildDirSeen = "/build",
      Sandbox.piBuildDirOnDisk = "/state/builds/h",
      Sandbox.piInputs = [],
      Sandbox.piSandboxPaths = [],
      Sandbox.piSandboxClosure = [],
      Sandbox.piOutputs = [],
      Sandbox.piEnvironment = [],
      Sandbox.piNamespace = Sandbox.LoopbackNamespace,
      Sandbox.piCaFile = Nothing,
      Sandbox.piDevShmSize = "50%",
      Sandbox.piDropGroups = Sandbox.TolerateKeptGroups,
      Sandbox.piProtections = strictProtections,
      Sandbox.piBuilderIds = Sandbox.BuilderIds 501 20
    }

-- | Plan inputs drawn from a small pool of store paths, so inputs,
-- outputs, closures and sandbox-paths targets collide.
genSandboxPlanInputs :: QC.Gen Sandbox.PlanInputs
genSandboxPlanInputs = do
  let pool = ["/nix/store/" <> BS.concat (replicate 32 (BS.singleton letter)) <> "-p" | letter <- [97 .. 104]]
      targets = pool ++ ["/dev", "/dev/null", "/bin/sh", "/etc/hosts", "/build"]
  inputs <- QC.sublistOf pool
  outputs <- QC.sublistOf pool
  closure <- QC.sublistOf pool
  paths <- QC.listOf (Sandbox.SandboxPath <$> QC.elements targets <*> QC.elements ("/host" : pool) <*> QC.elements [Sandbox.RequiredPath, Sandbox.OptionalPath])
  namespace <- QC.elements [Sandbox.LoopbackNamespace, Sandbox.HostNamespace, Sandbox.PastaNamespace "/usr/bin/pasta" Sandbox.HostIpv6Found, Sandbox.UnconnectedNamespace]
  caFile <- QC.elements [Nothing, Just "/ca.pem", Just ""]
  pure sandboxPlanInputs {Sandbox.piInputs = inputs, Sandbox.piOutputs = outputs, Sandbox.piSandboxClosure = closure, Sandbox.piSandboxPaths = paths, Sandbox.piNamespace = namespace, Sandbox.piCaFile = caFile}

-- | One token of a plan as the helper reads it: its length in decimal, a
-- colon, its bytes and a NUL.
planToken :: BS.ByteString -> BS.ByteString
planToken bytes = BS8.pack (show (BS.length bytes)) <> ":" <> bytes <> "\NUL"

-- | A rendered plan's tokens, past its version and length lines.
renderedPlanTokens :: Sandbox.SandboxPlan -> BS.ByteString
renderedPlanTokens plan = BS.drop 1 (BS8.dropWhile (/= '\n') (BS.drop (BS.length Sandbox.planVersionLine) (Sandbox.renderPlan plan)))

-- | A plan read back from what 'Sandbox.renderPlan' writes, by the
-- format's own rules, or nothing when the bytes are not one.
readRenderedPlan :: BS.ByteString -> Maybe Sandbox.SandboxPlan
readRenderedPlan bytes = do
  rest <- BS.stripPrefix Sandbox.planVersionLine bytes
  let (lengthText, afterLength) = BS8.break (== '\n') rest
  body <- BS.stripPrefix "\n" afterLength
  declared <- readMaybe (BS8.unpack lengthText)
  guard (declared == BS.length body)
  tokens <- splitTokens body
  case tokens of
    "backend" : "linux" : "root" : root : "build-dir" : buildDir : "dev-shm-size" : shm : "sandbox-uid" : uid : "sandbox-gid" : gid : "host-uid" : hostUid : "host-gid" : hostGid : "network" : network : afterNetwork -> do
      guard (uid == BS8.pack (show Sandbox.sandboxUid) && gid == BS8.pack (show Sandbox.sandboxGid))
      builderIds <- Sandbox.BuilderIds <$> readMaybe (BS8.unpack hostUid) <*> readMaybe (BS8.unpack hostGid)
      (namespace, afterPasta) <- readNamespace network afterNetwork
      (groups, syscalls, privileges, personality, sections) <- case afterPasta of
        "drop-groups" : groups : "system-calls" : syscalls : "new-privileges" : privileges : "personality" : personality : sections -> Just (groups, syscalls, privileges, personality, sections)
        _ -> Nothing
      groupsRead <- lookup groups [("require", Sandbox.RequireDropGroups), ("tolerate", Sandbox.TolerateKeptGroups)]
      protections <-
        Protections
          <$> lookup syscalls [("filtered", SyscallsFiltered), ("any", SyscallsUnfiltered)]
          <*> lookup privileges [("refused", NewPrivilegesRefused), ("allowed", NewPrivilegesAllowed)]
          <*> lookup personality [("own", OwnPersonality), ("linux32", Linux32Personality)]
      (binds, entries) <- readSections sections
      pure (Sandbox.SandboxPlan root buildDir shm namespace groupsRead protections builderIds binds entries)
    _ -> Nothing
  where
    -- A network of pasta is followed by pasta's command line: its count,
    -- its program, then the arguments every plan gives it.
    readNamespace network rest = case (network, rest) of
      ("private", _) -> Just (Sandbox.LoopbackNamespace, rest)
      ("host", _) -> Just (Sandbox.HostNamespace, rest)
      ("unconnected", _) -> Just (Sandbox.UnconnectedNamespace, rest)
      ("pasta", "pasta" : count : afterCount) -> do
        size <- readMaybe (BS8.unpack count)
        (program : arguments, afterLine) <- Just (splitAt size afterCount)
        ipv6 <- lookup arguments [(Sandbox.pastaArguments host, host) | host <- [Sandbox.HostIpv6Found, Sandbox.HostIpv6Missing]]
        Just (Sandbox.PastaNamespace program ipv6, afterLine)
      _ -> Nothing
    splitTokens remaining
      | BS.null remaining = Just []
      | otherwise = do
          let (digits, afterDigits) = BS8.span isDigit remaining
          size <- readMaybe (BS8.unpack digits)
          afterColon <- BS.stripPrefix ":" afterDigits
          let (token, afterToken) = BS.splitAt size afterColon
          guard (BS.length token == size)
          next <- BS.stripPrefix "\NUL" afterToken
          (token :) <$> splitTokens next
    readSections sections = case sections of
      "bind" : target : source : flags : rest -> do
        bind <- readBind target source flags
        (binds, entries) <- readSections rest
        Just (bind : binds, entries)
      _ -> (,) [] <$> readEntries sections
    readEntries sections = case sections of
      [] -> Just []
      "env" : entry : rest -> (entry :) <$> readEntries rest
      _ -> Nothing
    readBind target source flags = do
      let letters = if flags == "-" then "" else BS8.unpack flags
          access = if 'r' `elem` letters then Sandbox.ReadOnlyBind else Sandbox.ReadWriteBind
          presence = if 'o' `elem` letters then Sandbox.OptionalPath else Sandbox.RequiredPath
          resolution = if 'c' `elem` letters then Sandbox.SourceResolved else Sandbox.SourceAsGiven
      guard (all (`elem` ("roc" :: String)) letters && flags /= "")
      Just (Sandbox.Bind target source access presence resolution)

-- | Bytes for a plan's fields, drawn to collide with the format itself:
-- NULs, colons, digits, keys, paths and anything at all.
genPlanBytes :: QC.Gen BS.ByteString
genPlanBytes =
  BS.concat
    <$> QC.listOf
      ( QC.oneof
          [ QC.elements ["/", "/a", "\NUL", ":", "1:", "0", "12", "bind", "env", "root", "=", "-", " ", "\n"],
            BS.pack <$> QC.listOf QC.arbitrary
          ]
      )

-- | A plan with any bytes in every field: most often bytes the helper
-- can use, an absolute path or text holding no NUL, else anything, with
-- few enough binds and entries that a plan it can use, and one it cannot
-- for a NUL alone, are both common ('withoutNuls').
genPlanAnyBytes :: QC.Gen Sandbox.SandboxPlan
genPlanAnyBytes =
  Sandbox.SandboxPlan
    <$> genPath
    <*> genPath
    <*> genText
    <*> QC.oneof [QC.elements [Sandbox.LoopbackNamespace, Sandbox.HostNamespace, Sandbox.UnconnectedNamespace], Sandbox.PastaNamespace <$> genPath <*> QC.elements [Sandbox.HostIpv6Found, Sandbox.HostIpv6Missing]]
    <*> QC.elements [Sandbox.RequireDropGroups, Sandbox.TolerateKeptGroups]
    <*> genProtections
    <*> (Sandbox.BuilderIds <$> QC.choose (0, idMax) <*> QC.choose (0, idMax))
    <*> few
      ( Sandbox.Bind
          <$> genPath
          <*> genPath
          <*> QC.elements [Sandbox.ReadOnlyBind, Sandbox.ReadWriteBind]
          <*> QC.elements [Sandbox.RequiredPath, Sandbox.OptionalPath]
          <*> QC.elements [Sandbox.SourceAsGiven, Sandbox.SourceResolved]
      )
    <*> few genText
  where
    few gen = QC.choose (0, 3) >>= \count -> QC.vectorOf count gen
    usable = BS.filter (/= 0) <$> genPlanBytes
    genPath = QC.frequency [(12, ("/" <>) <$> usable), (1, genPlanBytes)]
    genText = QC.frequency [(12, usable), (1, genPlanBytes)]

-- | Any protections.
genProtections :: QC.Gen Protections
genProtections =
  Protections
    <$> QC.elements [SyscallsFiltered, SyscallsUnfiltered]
    <*> QC.elements [NewPrivilegesRefused, NewPrivilegesAllowed]
    <*> QC.elements [OwnPersonality, Linux32Personality]

-- | A plan with every NUL taken out of its fields.
withoutNuls :: Sandbox.SandboxPlan -> Sandbox.SandboxPlan
withoutNuls plan =
  plan
    { Sandbox.planRoot = strip (Sandbox.planRoot plan),
      Sandbox.planBuildDir = strip (Sandbox.planBuildDir plan),
      Sandbox.planDevShmSize = strip (Sandbox.planDevShmSize plan),
      Sandbox.planNamespace = case Sandbox.planNamespace plan of
        Sandbox.PastaNamespace program ipv6 -> Sandbox.PastaNamespace (strip program) ipv6
        namespace -> namespace,
      Sandbox.planBinds = [bind {Sandbox.bindTarget = strip (Sandbox.bindTarget bind), Sandbox.bindSource = strip (Sandbox.bindSource bind)} | bind <- Sandbox.planBinds plan],
      Sandbox.planEnvironment = map strip (Sandbox.planEnvironment plan)
    }
  where
    strip = BS.filter (/= 0)

-- | Whether the helper can use a plan: no field holds a NUL, since it
-- takes each as a C string, its root, build directory and every bind's
-- paths are absolute, and a program for @pasta@ is not empty.
helperCanUse :: Sandbox.SandboxPlan -> Bool
helperCanUse plan =
  all (BS.notElem 0) (fields ++ Sandbox.planEnvironment plan ++ [Sandbox.planDevShmSize plan] ++ pasta)
    && all ("/" `BS.isPrefixOf`) fields
    && notElem "" pasta
  where
    pasta = case Sandbox.planNamespace plan of
      Sandbox.PastaNamespace program _ -> [program]
      _ -> []
    fields = [Sandbox.planRoot plan, Sandbox.planBuildDir plan] ++ concat [[Sandbox.bindTarget bind, Sandbox.bindSource bind] | bind <- Sandbox.planBinds plan]

-- | The errno the helper's parser refuses a plan with.
invalidPlan :: CInt
invalidPlan = case eINVAL of Errno number -> number

foreign import ccall unsafe "nova_test_plan_echo"
  c_nova_test_plan_echo :: Ptr CChar -> CSize -> Ptr (Ptr CChar) -> Ptr CSize -> IO CInt

foreign import ccall unsafe "nova_test_mountinfo_within"
  c_nova_test_mountinfo_within :: Ptr CChar -> CSize -> Ptr CChar -> CSize -> Ptr (Ptr CChar) -> Ptr CSize -> IO CInt

foreign import ccall unsafe "nova_test_plant_possessed_key"
  c_nova_test_plant_possessed_key :: Ptr CChar -> IO CLong

-- | Take the bytes a test entry point wrote into a buffer of its own,
-- freeing the buffer.
takeCBuffer :: Ptr (Ptr CChar) -> Ptr CSize -> IO BS.ByteString
takeCBuffer outPtr outLength = do
  out <- peek outPtr
  size <- peek outLength
  bytes <- if size == 0 then pure BS.empty else BS.packCStringLen (out, fromIntegral size)
  free out
  pure bytes

-- | The helper's plan parser (sandbox/plan.c) run on a plan's tokens: the
-- plan it read, written back as tokens, or the errno it refused them with.
helperPlanEcho :: BS.ByteString -> IO (Either CInt BS.ByteString)
helperPlanEcho tokens =
  BS.useAsCStringLen tokens $ \(bytes, size) ->
    alloca $ \outPtr -> alloca $ \outLength -> do
      code <- c_nova_test_plan_echo bytes (fromIntegral size) outPtr outLength
      if code /= 0 then pure (Left code) else Right <$> takeCBuffer outPtr outLength

-- | The mount points at or beneath a directory that the helper's walk
-- (sandbox/mountinfo.c) finds in a mountinfo text.
helperMountsWithin :: BS.ByteString -> BS.ByteString -> IO [BS.ByteString]
helperMountsWithin mountinfo dir =
  BS.useAsCStringLen mountinfo $ \(text, textSize) ->
    BS.useAsCStringLen dir $ \(dirBytes, dirSize) ->
      alloca $ \outPtr -> alloca $ \outLength -> do
        code <- c_nova_test_mountinfo_within text (fromIntegral textSize) dirBytes (fromIntegral dirSize) outPtr outLength
        if code /= 0 then throwIO (userError ("the mountinfo walk failed: " <> show code)) else items <$> takeCBuffer outPtr outLength
  where
    items bytes
      | BS.null bytes = []
      | otherwise =
          let (digits, afterDigits) = BS8.span isDigit bytes
              size = fromMaybe 0 (readMaybe (BS8.unpack digits))
              (item, rest) = BS.splitAt size (BS.drop 1 afterDigits)
           in item : items rest

-- | A mountinfo text and a directory to look beneath: lines of fields
-- drawn from paths, escapes, bytes other splitters take for spaces, and
-- anything at all, and a directory that is often one of the paths.
genMountinfo :: QC.Gen (BS.ByteString, BS.ByteString)
genMountinfo = do
  let pieces =
        [ "/a",
          "/a/b",
          "/ab",
          "\\040",
          "\\134",
          "\\0",
          "\\777",
          "\\",
          "\xc3\xa0",
          "\xa0",
          "\t",
          "\NUL",
          "-",
          "rw"
        ]
      genField = BS.concat <$> (QC.choose (0, mountinfoFieldPieces) >>= (`QC.vectorOf` QC.oneof [QC.elements pieces, BS.pack <$> QC.listOf QC.arbitrary]))
      genLine = do
        fields <- QC.choose (0, mountinfoLineFields) >>= (`QC.vectorOf` genField)
        separator <- QC.elements [" ", "  "]
        pure (BS.intercalate separator fields)
  mountinfo <- BS.intercalate "\n" <$> QC.listOf genLine
  dir <- QC.oneof [QC.elements ["", "/", "/a", "/a/b", "/a b", "/a\xc3\xa0"], genField]
  pure (mountinfo, dir)

-- | The most fields a generated mountinfo line holds: past a real line's
-- ten, so lines short of the mount point's field and lines with optional
-- fields both come up.  Were the fields and their pieces each as many as
-- QuickCheck's size, like the lines, a text would run to megabytes.
mountinfoLineFields :: Int
mountinfoLineFields = 12

-- | The most pieces a generated mountinfo field joins.
mountinfoFieldPieces :: Int
mountinfoFieldPieces = 4

-- | The sandbox's IO that runs anywhere POSIX ("Nix.Builder.Sandbox.Spawn"):
-- the chroot and its removal, and the helper's protocol, run against
-- helpers written here that speak it, since the real one runs only on
-- Linux.
testSandboxSpawnIO :: IO [Bool]
testSandboxSpawnIO = do
  putStrLn "builder/sandbox-spawn"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-sandbox-spawn"
          buildDir = root </> "builds" </> "h"
          storeDirPath = root </> "store"
          helperAt name = root </> name
          writeHelper name body = do
            BS.writeFile (helperAt name) ("#!/bin/sh\n" <> body)
            Dir.setPermissions (helperAt name) (Dir.setOwnerExecutable True (Dir.setOwnerReadable True Dir.emptyPermissions))
          -- A fake helper reads the plan as the real one does, by the
          -- length its second line gives, and leaves its input open.
          readPlanInto target = "IFS= read -r version\nIFS= read -r length\nhead -c \"$length\" > " <> target <> "\n"
          runFake name plan command = do
            let logPath = root </> (name <> ".log")
            run <- withBinaryFile logPath WriteMode $ \logHandle ->
              Spawn.runHelper (handleLogger DropEscapes logHandle) noTimeouts (helperAt name) plan root command
            logged <- BS.readFile logPath
            pure (run, logged)
          framedPlan bytes = Sandbox.planVersionLine <> BS8.pack (show (BS.length bytes)) <> "\n" <> bytes
      bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True (root </> "builds"))
        (forceRemoveIfExists root)
        ( do
            storeBytes <- Spawn.filePathBytes storeDirPath
            sequence
              [ runTestM "a chroot holds its skeleton while the build runs, and is gone after" $ do
                  createDirectoryIfMissing True buildDir
                  inside <-
                    Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.LoopbackNamespace Nothing []) $ \chrootRoot -> do
                      passwd <- BS.readFile (chrootRoot </> "etc" </> "passwd")
                      tmpMode <- fmap nsPermissions <$> nodeStatus (chrootRoot </> "tmp")
                      storeMode <- fmap nsPermissions <$> nodeStatus (chrootRoot <> storeDirPath)
                      fdLink <- Dir.getSymbolicLinkTarget (chrootRoot </> "dev" </> "fd")
                      pure (passwd, tmpMode, storeMode, fdLink)
                  left <- Dir.doesPathExist (Spawn.chrootDirFor buildDir)
                  pure $
                    assertRight "chroot" inside $ \(passwd, tmpMode, storeMode, fdLink) ->
                      assertEqual "passwd" (Sandbox.passwdFile "/build") passwd
                        `andThen` assertEqual "/tmp" (Just 0o1777) tmpMode
                        `andThen` assertEqual "store" (Just 0o1775) storeMode
                        `andThen` assertEqual "/dev/fd" "/proc/self/fd" fdLink
                        `andThen` assertEqual "left after" False left,
                runTestM "a chroot an earlier build left, read-only inside and linking outside, is removed before the next one is made, and what it links to stays" $ do
                  let leftover = Spawn.chrootDirFor buildDir </> "root" </> "etc"
                      outside = root </> "outside"
                  createDirectoryIfMissing True leftover
                  createDirectoryIfMissing True outside
                  BS.writeFile (outside </> "kept") "host"
                  Dir.createDirectoryLink outside (Spawn.chrootDirFor buildDir </> "root" </> "linked")
                  BS.writeFile (leftover </> "stale") "x"
                  Dir.getPermissions leftover >>= Dir.setPermissions leftover . Dir.setOwnerWritable False
                  made <- Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.HostNamespace Nothing []) (\chrootRoot -> Dir.doesPathExist (chrootRoot </> "etc" </> "stale"))
                  kept <- BS.readFile (outside </> "kept")
                  pure (assertEqual "stale file" (Right False) made `andThen` assertEqual "what the link named" "host" kept),
                -- A real chroot's /dev/fd names /proc/self/fd; a read-only
                -- directory of the test's own stands in for it, so a
                -- removal that followed the link would show in it rather
                -- than act beyond it.
                runTestM "a chroot an earlier build left, read-only and linking to a read-only directory outside it, is removed without anything done through the link" $ do
                  let leftover = Spawn.chrootDirFor buildDir </> "root" </> "dev"
                      sentinel = root </> "dev-fd-sentinel"
                  createDirectoryIfMissing True leftover
                  createDirectoryIfMissing True sentinel
                  BS.writeFile (sentinel </> "kept") "sentinel"
                  Proc.callProcess "chmod" ["0555", sentinel]
                  Dir.createDirectoryLink sentinel (leftover </> "fd")
                  Dir.getPermissions leftover >>= Dir.setPermissions leftover . Dir.setOwnerWritable False
                  made <- Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.LoopbackNamespace Nothing []) (\chrootRoot -> Dir.getSymbolicLinkTarget (chrootRoot </> "dev" </> "fd"))
                  sentinelMode <- fmap nsPermissions <$> nodeStatus sentinel
                  kept <- BS.readFile (sentinel </> "kept")
                  pure $
                    assertEqual "the chroot made in its place" (Right "/proc/self/fd") made
                      `andThen` assertEqual "the sentinel's mode" (Just 0o555) sentinelMode
                      `andThen` assertEqual "the sentinel's file" "sentinel" kept,
                -- Each directory can be opened only once it is given its
                -- owner's access by its name, which root does not need.  The
                -- new chroot's /tmp is not empty where the store directory
                -- is under /tmp, as the suite's is on Linux: it holds the
                -- way to the store directory the chroot is given.  So the
                -- leftover's own directories are what is looked for.
                runTestM "a chroot an earlier build left, with directories its owner may not read, is removed before the next one is made" $ do
                  let leftover = Spawn.chrootDirFor buildDir </> "root" </> "tmp"
                      closed = [("shut", "0000"), ("search-only", "0100")]
                      aside = Spawn.chrootDirFor buildDir <> ".leftover.1"
                  for_ closed $ \(name, mode) -> do
                    createDirectoryIfMissing True (leftover </> name </> "inside")
                    BS.writeFile (leftover </> name </> "inside" </> "file") "x"
                    Proc.callProcess "chmod" [mode, leftover </> name]
                  made <- Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.LoopbackNamespace Nothing []) $ \chrootRoot ->
                    traverse (\(name, _) -> Dir.doesPathExist (chrootRoot </> "tmp" </> name)) closed
                  movedAside <- Dir.doesPathExist aside
                  pure (assertEqual "the leftover's directories in the chroot made in its place" (Right [False, False]) made `andThen` assertEqual "moved aside" False movedAside),
                -- The child's descriptors are its own, none inherited, so
                -- the limit it sets is a few beyond what it opened itself.
                -- What a removal that failed leaves is removed after, by a
                -- removal that is not the one tested, so the group's own
                -- clean-up, which goes by path, does not meet it.
                runTestM "a chroot whose build made a chain of directories deeper than the limit on open descriptors and longer than any path the system takes, read-only and linking outside, is removed when the build ends, a tree holding such a chain is removed with its bytes counted, and what the chain links to stays" $ do
                  self <- getExecutablePath
                  let deep = root </> "deep"
                  linkTarget <- Spawn.filePathBytes (deep </> "outside")
                  (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc self [deepTreeChildFlag, deep]) {Proc.close_fds = True}) "" `finally` Dir.removePathForcibly deep
                  let expected =
                        unlines
                          [ "limit below the chain: True",
                            "chroot made: True",
                            "chroot left: False",
                            "tree removed: " <> show (BS.length deepChainFoot + BS.length linkTarget),
                            "tree left: False",
                            "outside kept: True"
                          ]
                  pure (assertEqual "what the child did" (ExitSuccess, expected, "") (code, out, err)),
                runTest "the mount points in a chroot are read from mountinfo, its escapes undone, its fields split at spaces alone, and no mount beside it is one" $
                  let mountinfo =
                        BS.intercalate
                          "\n"
                          [ "22 1 8:1 / / rw,relatime shared:1 - ext4 /dev/sda1 rw",
                            "40 22 0:35 / /tmp/c/root/x rw - tmpfs tmpfs rw",
                            "41 22 0:36 / /tmp/c\\040d/root rw - tmpfs tmpfs rw",
                            "42 22 0:37 / /tmp/cc rw - tmpfs tmpfs rw",
                            -- "voil\xc3\xa0", UTF-8 for a name ending in a-grave,
                            -- whose second byte other splitters take for a space.
                            "43 22 0:38 / /tmp/c/voil\xc3\xa0 rw - tmpfs tmpfs rw"
                          ]
                   in assertEqual "within /tmp/c" ["/tmp/c/root/x", "/tmp/c/voil\xc3\xa0"] (Spawn.mountPointsWithin mountinfo "/tmp/c")
                        `andThen` assertEqual "within /tmp/c d" ["/tmp/c d/root"] (Spawn.mountPointsWithin mountinfo "/tmp/c d")
                        `andThen` assertEqual "within /srv" [] (Spawn.mountPointsWithin mountinfo "/srv"),
                runTestM "a chroot whose build has ended is closed to other users: its way to the store private, every directory in the store shut to them, parent first, what the builder left open recorded, nothing outside the store touched, no link followed" $ do
                  let chroot = root </> "seal"
                      store = chroot </> "nix" </> "store"
                      out = store </> "out"
                      shut = store </> "shut"
                      elsewhere = root </> "seal-elsewhere"
                      beneath = root </> "seal-beneath"
                      closed = out </> "closed"
                      opened = [chroot, chroot </> "nix", store, out, out </> "sub", closed </> "inside", chroot </> "tmp", chroot </> "tmp" </> "junk", elsewhere, beneath]
                  traverse_ (createDirectoryIfMissing True) [out </> "sub", closed </> "inside", shut, chroot </> "tmp" </> "junk", elsewhere, beneath]
                  Dir.createDirectoryLink elsewhere (out </> "linked")
                  -- A link planted below an output, where a walk that
                  -- followed links would reach the directory it names.
                  Dir.createDirectoryLink beneath (out </> "sub" </> "planted")
                  traverse_ (\dir -> Proc.callProcess "chmod" ["0777", dir]) opened
                  Proc.callProcess "chmod" ["0000", closed]
                  sealed <- Spawn.sealChroot chroot "/nix/store"
                  modes <- traverse (fmap (fmap nsPermissions) . nodeStatus) (opened ++ [closed, shut])
                  pure $
                    assertEqual "what the builder left open" (Right (Set.fromList ["out"])) sealed
                      `andThen` assertEqual "modes" (map Just [0o700, 0o700, 0o700, 0o700, 0o700, 0o700, 0o777, 0o777, 0o777, 0o777, 0o700, 0o700]) modes,
                -- A file its owner may not remove stands in for a directory
                -- another user made, which no test can make; macOS lets an
                -- owner set one.
                runTestM "a chroot an earlier build left that cannot be removed is moved aside, and the next is made" $
                  if SI.os /= "darwin"
                    then pure Pass
                    else do
                      let stuck = Spawn.chrootDirFor buildDir </> "root" </> "stuck"
                          aside = Spawn.chrootDirFor buildDir <> ".leftover.1"
                      createDirectoryIfMissing True stuck
                      BS.writeFile (stuck </> "f") "x"
                      Proc.callProcess "chflags" ["uchg", stuck </> "f"]
                      -- The flag comes off whatever happens, so what is
                      -- left can be removed.
                      let release = for_ [Spawn.chrootDirFor buildDir, aside] $ \dir -> Proc.readProcessWithExitCode "chflags" ["-R", "nouchg", dir] ""
                      ( do
                          made <- Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.LoopbackNamespace Nothing []) (\chrootRoot -> Dir.doesDirectoryExist (chrootRoot </> "etc"))
                          movedAside <- Dir.doesPathExist (aside </> "root" </> "stuck" </> "f")
                          pure (assertEqual "the chroot made" (Right True) made `andThen` assertEqual "moved aside" True movedAside)
                        )
                        `finally` (release *> Dir.removePathForcibly aside),
                runTestM "a chroot whose way to its store is not directories of its own is refused before anything is read there" $ do
                  let chroot = root </> "seal-linked"
                  createDirectoryIfMissing True (chroot </> "nix")
                  createDirectoryIfMissing True (root </> "seal-target" </> "store")
                  Dir.createDirectoryLink (root </> "seal-target" </> "store") (chroot </> "nix" </> "store")
                  linked <- Spawn.sealChroot chroot "/nix/store"
                  missing <- Spawn.sealChroot chroot "/nix/gone"
                  let replaced path = Left ("the build replaced '" <> T.pack path <> "' in its sandbox, which holds its outputs, with something other than a directory of its own")
                  pure $
                    assertEqual "link" (replaced (chroot </> "nix" </> "store")) linked
                      `andThen` assertEqual "missing" (replaced (chroot </> "nix" </> "gone")) missing,
                runTestM "the helper gets the plan on standard input and no environment, and a builder it starts logs and exits as itself" $ do
                  writeHelper "relay" ("[ \"$1\" = run ] || exit 64\nshift\n" <> readPlanInto "\"$(dirname \"$0\")/plan-copy\"" <> "env > \"$(dirname \"$0\")/environment\"\nprintf '\\002\\n' >&2\nexec 1>&2\nexec \"$@\"\n")
                  let sent = framedPlan "root\0/r\0"
                  setEnv "NOVA_NIX_TEST_AMBIENT" "inherited"
                  (run, logged) <- runFake "relay" sent ["/bin/sh", "-c", "echo built; exit 3"]
                  unsetEnv "NOVA_NIX_TEST_AMBIENT"
                  delivered <- BS.readFile (root </> "plan-copy")
                  environment <- BS.readFile (root </> "environment")
                  pure $
                    assertEqual "run" (Spawn.HelperRun (Right ()) (ExitFailure 3) "" Nothing Sandbox.SandboxReady) run
                      `andThen` assertEqual "plan" "root\0/r\0" delivered
                      `andThen` assertEqual "log" "built\n" logged
                      `andThen` assertEqual "ambient in the helper" [] (filter ("NOVA_NIX_TEST_AMBIENT=" `BS.isPrefixOf`) (BS8.lines environment)),
                runTestM "a step the helper reports failing comes back as its record" $ do
                  writeHelper "failing" (readPlanInto "/dev/null" <> "printf 'bind 2 0\\n'\nexit 1\n")
                  (run, _) <- runFake "failing" (framedPlan "root\0/r\0") ["/bin/sh"]
                  pure (assertEqual "run" (Spawn.HelperRun (Right ()) (ExitFailure 1) "bind 2 0\n" Nothing (Sandbox.SetupUnfinished [])) run),
                -- Upstream logs what its child writes before it says the
                -- sandbox is set up only at debug verbosity, and gives it in
                -- its error for a child that ends first.
                runTestM "what the helper writes before it says the sandbox is set up is not logged, but for pasta's own lines, and is answered where the log ends first, without its unfinished line" $ do
                  writeHelper "noting" ("[ \"$1\" = run ] || exit 64\nshift\n" <> readPlanInto "/dev/null" <> "printf 'a note\\n' >&2\nsleep 0.3\nprintf '\\002\\n' >&2\nexec 1>&2\nexec \"$@\"\n")
                  writeHelper "unready" (readPlanInto "/dev/null" <> "printf 'failed to configure sandbox: no\\n' >&2\nsleep 0.3\nprintf 'a second line\\nunfinished' >&2\nexit 1\n")
                  writeHelper "warning" ("[ \"$1\" = run ] || exit 64\nshift\n" <> readPlanInto "/dev/null" <> "printf 'pasta: no IPv6\\na note\\n' >&2\nsleep 0.3\nprintf 'pasta: no DNS\\n\\002\\n' >&2\nexec 1>&2\nexec \"$@\"\n")
                  warned <- runFake "warning" (framedPlan "root\0/r\0") ["/bin/sh", "-c", "echo built"]
                  noted <- runFake "noting" (framedPlan "root\0/r\0") ["/bin/sh", "-c", "echo built"]
                  unready <- runFake "unready" (framedPlan "root\0/r\0") ["/bin/sh"]
                  pure $
                    assertEqual "a note in a read of its own, then the line" (Spawn.HelperRun (Right ()) ExitSuccess "" Nothing Sandbox.SandboxReady, "built\n") noted
                      `andThen` assertEqual "pasta's own lines, once the sandbox is set up" (Spawn.HelperRun (Right ()) ExitSuccess "" Nothing Sandbox.SandboxReady, "pasta: no IPv6\npasta: no DNS\nbuilt\n") warned
                      `andThen` assertEqual "no line" (Spawn.HelperRun (Right ()) (ExitFailure 1) "" Nothing (Sandbox.SetupUnfinished ["failed to configure sandbox: no", "a second line"]), "") unready,
                -- Without the line the clocks would start with the helper,
                -- and stop it before its builder ran.
                runTestM "a builder's clocks start once the helper says the sandbox is set up, a line that is not logged, so a setup longer than the limits is not held to them" $ do
                  let readyHelper name setup = writeHelper name ("[ \"$1\" = run ] || exit 64\nshift\n" <> readPlanInto "/dev/null" <> setup <> "exec 1>&2\nexec \"$@\"\n")
                      runLimited name limits command = do
                        let logPath = root </> (name <> ".log")
                        run <- withBinaryFile logPath WriteMode $ \logHandle ->
                          Spawn.runHelper (handleLogger DropEscapes logHandle) limits (helperAt name) (framedPlan "root\0/r\0") root command
                        logged <- BS.readFile logPath
                        pure (run, logged)
                      built = Spawn.HelperRun (Right ()) ExitSuccess "" Nothing Sandbox.SandboxReady
                  readyHelper "slow-setup" "sleep 2\nprintf '\\002\\n' >&2\n"
                  -- The line in two reads, and in one read with lines on
                  -- either side of it.
                  readyHelper "split-ready" "printf '\\002' >&2\nsleep 0.3\nprintf '\\n' >&2\n"
                  readyHelper "framed-ready" "printf 'before\\n\\002\\nafter\\n' >&2\n"
                  within <- runLimited "slow-setup" (BuildTimeouts 1 1) ["/bin/sh", "-c", "echo built"]
                  (stopped, stoppedLog) <- runLimited "slow-setup" (BuildTimeouts 1 0) ["/bin/sh", "-c", "echo built; exec sleep 10"]
                  split <- runLimited "split-ready" (BuildTimeouts 1 0) ["/bin/sh", "-c", "echo built"]
                  framed <- runLimited "framed-ready" (BuildTimeouts 1 0) ["/bin/sh", "-c", "echo built"]
                  pure $
                    assertEqual "within its limits once set up" (built, "built\n") within
                      `andThen` assertEqual "past them once set up" (Just (TimedOutAfter 1), "built\n") (Spawn.hrTimedOut stopped, stoppedLog)
                      `andThen` assertEqual "the line in two reads" (built, "built\n") split
                      `andThen` assertEqual "lines before and after it in its read, the one before the setup's" (built, "after\nbuilt\n") framed,
                runTestM "a helper that ends before it reads the plan leaves the plan undelivered" $ do
                  writeHelper "early" "exit 1\n"
                  (run, _) <- runFake "early" (framedPlan (BS.replicate (4 * 1024 * 1024) 0x61)) ["/bin/sh"]
                  pure $ case run of
                    Spawn.HelperRun (Left _) (ExitFailure 1) "" Nothing (Sandbox.SetupUnfinished []) -> Pass
                    other -> Fail ("expected an undelivered plan and exit 1, got " <> T.pack (show other)),
                runTestM "a run that is interrupted returns only once the helper has ended" $ do
                  let started = root </> "started"
                      stopped = root </> "stopped"
                  writeHelper "stopping" (TE.encodeUtf8 ("trap 'sleep 1; echo stopped > " <> T.pack stopped <> "; exit 0' TERM\n" <> "IFS= read -r version\nIFS= read -r length\nhead -c \"$length\" > /dev/null\n" <> "echo started > " <> T.pack started <> "\nwhile :; do sleep 0.1; done\n"))
                  withAsync (runFake "stopping" (framedPlan "") ["/bin/sh"]) $ \running -> do
                    up <- waitForFile started
                    cancel running
                    ended <- Dir.doesPathExist stopped
                    pure (assertEqual "started" True up `andThen` assertEqual "stopped before the run returned" True ended),
                -- The helper's listing and the ones beside it run the same
                -- script, so the shell's own descriptor for it is alike.
                runTestM "the helper's probe starts with no descriptor of this process past its standard ones" $ do
                  writeHelper "probing" "[ \"$1\" = probe ] || exit 64\nexec /bin/ls /dev/fd/ > \"$(dirname \"$0\")/probe-descriptors\"\n"
                  writeHelper "listing" "exec /bin/ls /dev/fd/\n"
                  bracket Proc.createPipe (\(readEnd, writeEnd) -> hClose readEnd *> hClose writeEnd) $ \_ -> do
                    let listing = Proc.proc (helperAt "listing") []
                    (_, inherited, _) <- Proc.readCreateProcessWithExitCode listing ""
                    (_, closed, _) <- Proc.readCreateProcessWithExitCode listing {Proc.close_fds = True} ""
                    available <- Spawn.sandboxAvailability (Just (helperAt "probing"))
                    probed <- BS.readFile (root </> "probe-descriptors")
                    pure $
                      assertEqual "a process started without closing them inherits the pipe" True (inherited /= closed)
                        `andThen` assertRight "probe" available (const Pass)
                        `andThen` assertEqual "listing" (BS8.pack closed) probed,
                runTestM "the helper, for its probe and for a run, holds no descriptor of this process numbered past the soft limit on open files, among them more than one listing names" $ do
                  writeHelper "probing-past" "[ \"$1\" = probe ] || exit 64\nexec /bin/ls /dev/fd/ > \"$(dirname \"$0\")/probe-past-descriptors\"\n"
                  writeHelper "running-past" ("[ \"$1\" = run ] || exit 64\n" <> readPlanInto "/dev/null" <> "exec /bin/ls /dev/fd/ > \"$(dirname \"$0\")/run-past-descriptors\"\n")
                  writeHelper "listing-past" "exec /bin/ls /dev/fd/\n"
                  let listing = Proc.proc (helperAt "listing-past") []
                  (_, closed, _) <- Proc.readCreateProcessWithExitCode listing {Proc.close_fds = True} ""
                  held <- withDescriptorsPastFileLimit $ \descriptors -> do
                    (_, inherited, _) <- Proc.readCreateProcessWithExitCode listing ""
                    available <- Spawn.sandboxAvailability (Just (helperAt "probing-past"))
                    (run, _) <- runFake "running-past" (framedPlan "root\0/r\0") ["/bin/sh"]
                    probed <- BS.readFile (root </> "probe-past-descriptors")
                    ran <- BS.readFile (root </> "run-past-descriptors")
                    pure (descriptors, inherited, available, run, probed, ran)
                  case held of
                    Nothing -> Pass <$ putStrLn "  SKIP  no descriptor can be held past the soft limit on open files here"
                    Just (descriptors, inherited, available, run, probed, ran) ->
                      pure $
                        assertEqual "those a process started without closing them does not hold" [] (filter (`Set.notMember` Set.fromList (lines inherited)) (map show descriptors))
                          `andThen` assertRight "probe" available (const Pass)
                          `andThen` assertEqual "run" (Spawn.HelperRun (Right ()) ExitSuccess "" Nothing (Sandbox.SetupUnfinished [])) run
                          `andThen` assertEqual "the probe's listing" (BS8.pack closed) probed
                          `andThen` assertEqual "the run's listing" (BS8.pack closed) ran,
                runTestM "a probe that failed is run again by the next build, and one that passed is not" $ do
                  let marker = root </> "probe-ready"
                      runs = root </> "probe-runs"
                  writeHelper "flaky" (TE.encodeUtf8 ("[ \"$1\" = probe ] || exit 64\necho run >> " <> T.pack runs <> "\n[ -e " <> T.pack marker <> " ] && exit 0\nprintf 'sandbox 0 -1\\n'\nexit 1\n"))
                  failed <- Spawn.sandboxAvailability (Just (helperAt "flaky"))
                  BS.writeFile marker ""
                  passed <- Spawn.sandboxAvailability (Just (helperAt "flaky"))
                  Dir.removeFile marker
                  kept <- Spawn.sandboxAvailability (Just (helperAt "flaky"))
                  probes <- BS8.lines <$> BS.readFile runs
                  pure $
                    assertEqual "the failure" (Left (Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbeSandbox 0 Nothing))) (fmap snd failed)
                      `andThen` assertEqual "the next build's probe" (Right (helperAt "flaky")) (fmap snd passed)
                      `andThen` assertEqual "the pass, kept though the helper would now fail" (Right (helperAt "flaky")) (fmap snd kept)
                      `andThen` assertEqual "probes run" 2 (length probes),
                runTestM "a helper is checked before the probe runs it for a process that can start a build as another account alone, and the path the check answers is the one that is probed and answered" $ do
                  let runs = root </> "trusted-runs"
                      recording name = "[ \"$1\" = probe ] || exit 64\necho " <> name <> " >> " <> TE.encodeUtf8 (T.pack runs) <> "\nexit 0\n"
                      refuse _ = pure (Left "it is owned by someone")
                      resolve _ = pure (Right (helperAt "resolved"))
                  mapM_ (\name -> writeHelper name (recording (BS8.pack name))) ["distrusted", "ordinary", "named", "resolved"]
                  refused <- trustedAvailability refuse CanStartAsAccount (Just (helperAt "distrusted"))
                  ranBefore <- Dir.doesPathExist runs
                  unprivileged <- trustedAvailability refuse RunsUnprivileged (Just (helperAt "ordinary"))
                  asRoot <- trustedAvailability refuse RunsAsRoot (Just (helperAt "ordinary"))
                  resolved <- trustedAvailability resolve CanStartAsAccount (Just (helperAt "named"))
                  absent <- trustedAvailability refuse CanStartAsAccount Nothing
                  probes <- BS8.lines <$> BS.readFile runs
                  pure $
                    assertEqual "a helper the check refuses, with its reason" (Left (Sandbox.HelperDistrusted "it is owned by someone")) (fmap snd refused)
                      `andThen` assertEqual "its probe never ran" False ranBefore
                      `andThen` assertEqual "a process that cannot start a build as another account runs it where it is" (Right (helperAt "ordinary")) (fmap snd unprivileged)
                      `andThen` assertEqual "root does too" (Right (helperAt "ordinary")) (fmap snd asRoot)
                      `andThen` assertEqual "the path the check answers is the one answered" (Right (helperAt "resolved")) (fmap snd resolved)
                      `andThen` assertEqual "and the one probed, as the named one never was" ["ordinary", "resolved"] probes
                      `andThen` assertEqual "no helper is not checked" (Left Sandbox.HelperNotFound) (fmap snd absent)
              ]
        )
  where
    -- Whether a file appears within the wait a helper's start takes.
    waitForFile path = go (processWaitMicros `div` filePollMicros)
      where
        go :: Int -> IO Bool
        go 0 = Dir.doesPathExist path
        go remaining = do
          present <- Dir.doesPathExist path
          if present then pure True else threadDelay filePollMicros >> go (remaining - 1)
        filePollMicros = 50000

-- | The variable naming the sandbox helper this run's Linux and macOS
-- sandbox tests use: on Linux one AppArmor lets make namespaces, as CI's
-- Linux build loads a profile for.
sandboxHelperVar :: String
sandboxHelperVar = "NOVA_NIX_TEST_SANDBOX_HELPER"

-- | The variable naming a static busybox, which the Linux sandbox tests
-- bind as the builder's /bin/sh and /bin/busybox.
sandboxBusyboxVar :: String
sandboxBusyboxVar = "NOVA_NIX_TEST_BUSYBOX"

-- | The variable naming a directory with a mount beneath it, at @inner@,
-- holding a file @inner/file@ the test's user may write: CI's Linux jobs
-- mount a tmpfs there for the test of a bind's submounts, which runs only
-- where the variable is set.
sandboxSubmountVar :: String
sandboxSubmountVar = "NOVA_NIX_TEST_SANDBOX_SUBMOUNT"

-- | The variable naming a file another user owns, root, in a directory
-- the test's user may write: CI's Linux jobs make one for the test of an
-- output holding such a node, which runs only where the variable is set
-- and moves the file away.
foreignFileVar :: String
foreignFileVar = "NOVA_NIX_TEST_FOREIGN_FILE"

-- | The variable naming a directory root owns at 0711, holding a
-- directory @inner@: CI's Linux jobs make one for the test of a bind
-- beneath a directory its user may search but not read, which runs only
-- where the variable is set.
searchOnlyDirVar :: String
searchOnlyDirVar = "NOVA_NIX_TEST_SEARCH_ONLY_DIR"

-- | The flag that makes the test binary a process that runs one sandboxed
-- build, for a test to kill: the helper, the busybox, the store root and
-- a marker the build's sleeps carry.
sandboxBuildChildFlag :: String
sandboxBuildChildFlag = "--sandbox-build-child"

-- | Run, in a child process, a sandboxed build that sleeps until killed.
sandboxBuildChild :: FilePath -> FilePath -> FilePath -> String -> IO ()
sandboxBuildChild helper busybox storeRoot marker = do
  busyboxBytes <- Spawn.filePathBytes busybox
  let outPath = StorePath (T.replicate 31 "s" <> "e") "sandboxed"
      config store = (defaultBuildConfig (stDir store)) {bcSandbox = linuxSandboxConfig helper busyboxBytes}
      script = "/bin/busybox sleep " <> T.pack marker <> "; echo ran > $out"
  bracket (openStore testLogger (StoreDir storeRoot)) closeStore $ \store ->
    void (buildDerivation (config store) store (mkTestBuildDrv "/bin/sh" outPath script) testDrvPath)

-- | The sandbox the Linux sandbox tests build in: on, with no fallback,
-- and the static busybox as @/bin/sh@ and @/bin/busybox@.
linuxSandboxConfig :: FilePath -> BS.ByteString -> Sandbox.SandboxConfig
linuxSandboxConfig helper busyboxBytes =
  Sandbox.defaultSandboxConfig
    { Sandbox.scMode = Sandbox.SandboxEnabled,
      Sandbox.scFallback = Sandbox.RefuseUnsandboxed,
      Sandbox.scPaths = [Sandbox.SandboxPath "/bin/sh" busyboxBytes Sandbox.RequiredPath, Sandbox.SandboxPath "/bin/busybox" busyboxBytes Sandbox.RequiredPath],
      Sandbox.scHelper = Just helper
    }

-- | A sandbox whose builds can run the host's @\/usr\/bin\/python3@, for the
-- system calls busybox has no program for.
withHostPython :: Sandbox.SandboxConfig -> Sandbox.SandboxConfig
withHostPython sandbox = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ Sandbox.parseSandboxPaths (Set.fromList ["/usr", "/lib", "/lib64?"])}

-- | The flag that makes the test binary a process that runs two builds
-- under @sandbox = true@ with no helper, so each falls back.
sandboxFallbackChildFlag :: String
sandboxFallbackChildFlag = "--sandbox-fallback-child"

-- | Run a builtin and two builds that fall back to running unsandboxed,
-- exiting 0 when both builds succeed.  The builtin is the first build,
-- and it ends in its own words; a helper that is missing is no concern of
-- a builtin, so the first build that is a program is the one that warns.
-- The messages go to standard error, each behind the level it was given
-- at, which the parent reads, and the builders' lines to standard output.
sandboxFallbackChild :: FilePath -> IO ()
sandboxFallbackChild storeRoot =
  findTestShell >>= either (\why -> TIO.hPutStrLn stderr why *> exitFailure) (fallbackBuilds storeRoot)

-- | The builds of 'sandboxFallbackChild', run with the test shell.
fallbackBuilds :: FilePath -> Text -> IO ()
fallbackBuilds storeRoot shell = do
  let config store = (defaultBuildConfig (stDir store)) {bcSandbox = Sandbox.defaultSandboxConfig {Sandbox.scMode = Sandbox.SandboxEnabled}}
      outPath letter = StorePath (T.replicate 31 "f" <> T.singleton letter) "fallback"
      levelled = textLogger (\level message -> TIO.hPutStrLn stderr (T.pack (show level) <> ": " <> message)) (const (pure ()))
  spawned <- bracket (openStore levelled (StoreDir storeRoot)) closeStore $ \store -> do
    let built drv = buildDerivation (config store) (buildLogTo stdout store) drv testDrvPath
    _ <- built (nonesuchBuiltinDrv (outPath '0'))
    traverse (\letter -> built (mkTestBuildDrv shell (outPath letter) "echo ran > $out")) ['1', '2']
  traverse_ (TIO.hPutStrLn stderr) [bytesText msg | BuildFailure msg _ <- spawned]
  case [() | BuildSuccess _ <- spawned] of
    [_, _] -> pure ()
    _ -> exitFailure

-- | The flag that makes the test binary a process that removes trees
-- deeper than its limit on open descriptors.
deepTreeChildFlag :: String
deepTreeChildFlag = "--deep-tree-child"

-- | In the directory given, lower this process's limit on open
-- descriptors to a few beyond those it has open ('limitOpenDescriptors'),
-- then run a chroot whose build makes a chain of directories deeper than
-- that ('makeDeepChain'), and remove a tree holding such a chain, counting
-- its bytes ('removeTreeCounting').  What came of each is a line on
-- standard output, for the parent to compare.
deepTreeChild :: FilePath -> IO ()
deepTreeChild root = do
  limit <- limitOpenDescriptors deepTreeSpareDescriptors
  let buildDir = root </> "builds" </> "h"
      tree = root </> "tree"
      outside = root </> "outside"
  traverse_ (createDirectoryIfMissing True) [root </> "builds", tree, outside]
  BS.writeFile (outside </> "kept") "host"
  storeBytes <- Spawn.filePathBytes (root </> "store")
  made <- Spawn.withChroot testLogger buildDir Nothing (Sandbox.chrootSkeleton storeBytes "/build" Sandbox.LoopbackNamespace Nothing []) (`makeDeepChain` outside)
  chrootLeft <- Dir.doesPathExist (Spawn.chrootDirFor buildDir)
  makeDeepChain tree outside
  removed <- try (removeTreeCounting tree)
  treeLeft <- Dir.doesPathExist tree
  kept <- BS.readFile (outside </> "kept")
  putStr . unlines $
    [ "limit below the chain: " <> show (maybe False (< toInteger deepChainLength) limit),
      "chroot made: " <> show (isRight made),
      "chroot left: " <> show chrootLeft,
      "tree removed: " <> either (\(failure :: IOException) -> displayException failure) show removed,
      "tree left: " <> show treeLeft,
      "outside kept: " <> show (kept == "host")
    ]

-- | Make in the directory given a chain of 'deepChainLength' directories,
-- each named 'deepChainName', with a file holding 'deepChainFoot' and a
-- link to the second directory given at its foot, and make every
-- directory of the chain read-only.  Each directory is made from the one
-- above it, as a builder that goes down into each as it makes it does, so
-- no path given to the system is longer than a name, though the chain's
-- own is longer than any the system takes.
makeDeepChain :: FilePath -> FilePath -> IO ()
makeDeepChain top outside =
  Dir.withCurrentDirectory top $ do
    replicateM_ deepChainLength (Dir.createDirectory deepChainName *> Dir.setCurrentDirectory deepChainName)
    BS.writeFile "foot" deepChainFoot
    Dir.createDirectoryLink outside "outside"
    replicateM_ deepChainLength (readOnly *> Dir.setCurrentDirectory "..")
  where
    readOnly = Dir.getPermissions "." >>= Dir.setPermissions "." . Dir.setOwnerWritable False

-- | How many directories deep 'makeDeepChain' goes: more than the limit
-- 'deepTreeChild' and the other removals of a deep tree set, which a
-- removal that kept a directory open for each level of the chain would
-- reach.
deepChainLength :: Int
deepChainLength = 128

-- | The name of each directory of 'makeDeepChain', forty bytes, so the
-- chain's path is over five thousand bytes, longer than the longest
-- Linux or macOS takes (@PATH_MAX@, 4096 and 1024 bytes).
deepChainName :: FilePath
deepChainName = "a-directory-of-a-chain-longer-than-paths"

-- | What the file at the foot of 'makeDeepChain' holds.
deepChainFoot :: BS.ByteString
deepChainFoot = "the foot of the chain\n"

-- | How many descriptors 'deepTreeChild', and each other process that
-- removes a deep tree, may open beyond those it has open: enough for a
-- removal that holds a few, too few for one that holds one for each level
-- of 'makeDeepChain', or of a NAR as deep as an archive may be.
deepTreeSpareDescriptors :: Int
deepTreeSpareDescriptors = 16

-- | The line upstream's builder process writes to the build log when its
-- program, given by its path, cannot be executed because there is none:
-- spelled out, with the red @error:@ lead and the magenta arguments.
execFailureLine :: BS.ByteString -> BS.ByteString
execFailureLine program = "\ESC[31;1merror:\ESC[0m executing '\ESC[35;1m" <> program <> "\ESC[0m': \ESC[35;1mNo such file or directory\ESC[0m"

-- | Run an action with the path of a POSIX shell script that stands for a
-- sandbox helper, given the body that follows its @#!/bin/sh@ line: the
-- body is what the helper does when the probe runs it.
withProbingHelper :: BS.ByteString -> (FilePath -> IO a) -> IO a
withProbingHelper body action = do
  tmpBase <- getTemporaryDirectory
  let dir = tmpBase </> "nova-nix-test-probing-helper"
      helper = dir </> "nova-nix-sandbox"
  bracket_
    (forceRemoveIfExists dir >> createDirectoryIfMissing True dir)
    (forceRemoveIfExists dir)
    ( do
        BS.writeFile helper ("#!/bin/sh\n" <> body)
        Dir.setPermissions helper (Dir.setOwnerExecutable True (Dir.setOwnerReadable True Dir.emptyPermissions))
        action helper
    )

-- | A derivation whose builder is a builtin nova-nix has none of, which
-- runs in this process and ends in its own words, whatever the sandbox
-- is: its error, in the build log, is the proof that it ran.
nonesuchBuiltinDrv :: StorePath -> Derivation
nonesuchBuiltinDrv out = (mkTestBuildDrv "sh" out "") {drvBuilder = "builtin:nonesuch", drvArgs = [], drvPlatform = OtherPlatform "builtin"}

-- | The build log of a build of 'nonesuchBuiltinDrv': upstream's error,
-- in red, naming the builtin in magenta.
nonesuchBuiltinLog :: [BS.ByteString]
nonesuchBuiltinLog = ["\ESC[31;1merror:\ESC[0m unsupported builtin builder '\ESC[35;1mnonesuch\ESC[0m'"]

-- | The line of that log with its colours dropped, as a build log written
-- to a handle shows it.
nonesuchBuiltinLine :: Text
nonesuchBuiltinLine = "error: unsupported builtin builder 'nonesuch'"

-- | A process falls back to running its builds unsandboxed after one
-- warning, however many builds fall back; a builtin runs in this process
-- and is stopped by no missing helper, so it neither warns nor fails
-- where a program does.  On macOS, where upstream reads no
-- @sandbox-fallback@, each program fails instead.
testSandboxFallbackIO :: IO [Bool]
testSandboxFallbackIO = do
  putStrLn "builder/sandbox-fallback"
  tmpBase <- getTemporaryDirectory
  self <- getExecutablePath
  let storeRoot = tmpBase </> "nova-nix-test-sandbox-fallback"
  bracket_ (forceRemoveIfExists storeRoot) (forceRemoveIfExists storeRoot) $ do
    (code, out, err) <- Proc.readProcessWithExitCode self [sandboxFallbackChildFlag, storeRoot] ""
    let cause = maybe Sandbox.PlatformUnsupported (const Sandbox.HelperNotFound) Sandbox.hostSandboxBackend
        warnings = filter (== "LevelWarn: warning: " <> Sandbox.fallbackWarning Sandbox.hostSandboxBackend cause) (T.lines (T.pack err))
        refusals = filter (== "the sandbox helper 'nova-nix-sandbox' was not found beside nova-nix; use '--no-sandbox' to disable sandboxing") (T.lines (T.pack err))
    sequence
      [ case SI.os of
          "darwin" ->
            runTest "on macOS two builds that cannot be sandboxed fail, though sandbox-fallback is on, and the builtin runs" $
              assertEqual "exit" (ExitFailure 1) code
                `andThen` assertEqual "warnings" 0 (length warnings)
                `andThen` assertEqual "refusals" 2 (length refusals)
                `andThen` assertEqual "the builtin's error" True (nonesuchBuiltinLine `elem` T.lines (T.pack out))
          _ ->
            runTest "a builtin and two builds that fall back print one warning, and the builtin runs" $
              assertEqual "exit" ExitSuccess code
                `andThen` assertEqual "warnings" 1 (length warnings)
                `andThen` assertEqual "the builtin's error" True (nonesuchBuiltinLine `elem` T.lines (T.pack out))
      ]

-- | What a Windows process that cannot start a build as another account
-- is configured to do about a sandbox, for 'windowsFallbackChild'.
data WindowsFallback
  = -- | @sandbox = true@, with @sandbox-fallback@ at its default, on.
    SandboxFallingBack
  | -- | @sandbox = true@ and @sandbox-fallback = false@.
    SandboxRefusing
  | -- | @sandbox = false@.
    SandboxOff
  deriving (Eq, Show, Enum, Bounded)

-- | The flag that makes the test binary a process that runs two builds as a
-- Windows process that cannot start one as another account does, given a
-- 'WindowsFallback' by its name, the built sandbox helper and the store's
-- root.
windowsFallbackChildFlag :: String
windowsFallbackChildFlag = "--windows-fallback-child"

-- | Run two builds under the setting, with the helper that is built, and
-- say on standard output how each ended, one line each: that it ran in its
-- job, or why it failed.  The messages go to standard error, each behind
-- the level it was given at.  Exits 0 when both builds succeed.
windowsFallbackChild :: String -> FilePath -> FilePath -> IO ()
windowsFallbackChild name helper storeRoot = case find ((== name) . show) [minBound .. maxBound] of
  Nothing -> TIO.hPutStrLn stderr ("no such setting: " <> T.pack name) *> exitFailure
  Just setting -> do
    self <- getExecutablePath >>= Spawn.filePathBytes
    let config store = (defaultBuildConfig (stDir store)) {bcSandbox = windowsFallbackSandbox helper setting}
        outPath letter = StorePath (T.replicate 31 "w" <> T.singleton letter) "windows-fallback"
        levelled = textLogger (\level message -> TIO.hPutStrLn stderr (T.pack (show level) <> ": " <> message)) (const (pure ()))
    written <- bracket (openStore levelled (StoreDir storeRoot)) closeStore $ \store ->
      for ['1', '2'] $ \letter -> do
        result <- buildDerivation (config store) store (jobLimitsDrv self (outPath letter)) testDrvPath
        case result of
          BuildSuccess sp -> Right <$> BS.readFile (storePathToFilePath (stDir store) sp)
          BuildFailure msg _ -> pure (Left (bytesText msg))
    traverse_ (TIO.putStrLn . windowsBuildLine) written
    unless (all isRight written) exitFailure

-- | The sandbox a 'WindowsFallback' sets, with the helper that is built.
windowsFallbackSandbox :: FilePath -> WindowsFallback -> Sandbox.SandboxConfig
windowsFallbackSandbox helper setting =
  Sandbox.defaultSandboxConfig
    { Sandbox.scMode = case setting of
        SandboxOff -> Sandbox.SandboxDisabled
        _ -> Sandbox.SandboxEnabled,
      Sandbox.scFallback = case setting of
        SandboxRefusing -> Sandbox.RefuseUnsandboxed
        _ -> Sandbox.FallBackUnsandboxed,
      Sandbox.scHelper = Just helper
    }

-- | The line a build of 'windowsFallbackChild' ends in: the builder wrote the
-- limits of a job that ends its processes when it closes and at an
-- unhandled exception, which is the job every Windows builder runs in, or
-- the build failed with the message given.
windowsBuildLine :: Either Text BS.ByteString -> Text
windowsBuildLine = \case
  Left failure -> "failed: " <> failure
  Right written -> case jobLimitsOf written of
    Right (0, flags) | flags .&. jobEnding == jobEnding -> "in its job"
    Right limits -> "outside a job: " <> T.pack (show limits)
    Left unreadable -> unreadable
  where
    jobEnding = killOnJobClose .|. dieOnUnhandledExceptionLimit

-- | Why the helper's probe fails for a process that holds neither of the
-- privileges that start a build as another account, an administrator's
-- among them: it cannot enable both.
cannotEnablePrivileges :: Sandbox.Unavailability
cannotEnablePrivileges = Sandbox.ProbeFailed (Sandbox.StatusRecord Sandbox.ProbePrivileges notAllAssigned Nothing)
  where
    -- ERROR_NOT_ALL_ASSIGNED (winerror.h), the error of enabling a
    -- privilege the token does not hold.
    notAllAssigned = 1300

-- | A Windows process whose token lacks the privileges that start a build as
-- another account, an administrator's, runs its builds in their job as the
-- user: under @sandbox = true@ it warns once, naming the privileges, however
-- many builds fall back, and under @sandbox-fallback = false@ it refuses
-- them in the same words; under @sandbox = false@ it never asks for the
-- sandbox, and says nothing.  The helper is the one this job built, which
-- is present and runs, so the warning is its probe's failure and not a
-- missing file.  Each run is a process of its own, since a process warns once.
testWindowsFallbackIO :: IO [Bool]
testWindowsFallbackIO = do
  putStrLn "builder/sandbox-windows-fallback"
  named <- lookupEnv sandboxHelperVar
  case (SI.os, named) of
    ("mingw32", Just helper) -> do
      present <- Dir.doesFileExist helper
      if present
        then windowsFallbackChecks helper
        else (: []) <$> runTest (T.pack sandboxHelperVar <> " names a file") (Fail (T.pack helper))
    ("mingw32", Nothing) -> do
      putStrLn ("  SKIP  needs " ++ sandboxHelperVar)
      pure []
    _ -> do
      putStrLn "  SKIP  Windows only"
      pure []

-- | The checks of 'testWindowsFallbackIO', given the built helper.
windowsFallbackChecks :: FilePath -> IO [Bool]
windowsFallbackChecks helper = do
  tmpBase <- getTemporaryDirectory
  self <- getExecutablePath
  let storeRoot = tmpBase </> "nova-nix-test-windows-fallback"
      run setting = bracket_ (forceRemoveIfExists storeRoot) (forceRemoveIfExists storeRoot) $ do
        (code, out, err) <- Proc.readProcessWithExitCode self [windowsFallbackChildFlag, show setting, helper, storeRoot] ""
        pure (code, T.lines (T.pack out), T.lines (T.pack err))
      warning = "LevelWarn: warning: " <> Sandbox.fallbackWarning (Just Sandbox.WindowsBackend) cannotEnablePrivileges
      refusal = Sandbox.unavailableMessage (Just Sandbox.WindowsBackend) cannotEnablePrivileges
      ran = replicate 2 "in its job"
      -- How a run ended, what its builds said and the warnings it gave.
      summary (code, out, err) = (code, out, filter ("LevelWarn: " `T.isPrefixOf`) err)
  (fellBack, refused, unsandboxed) <- (,,) <$> run SandboxFallingBack <*> run SandboxRefusing <*> run SandboxOff
  sequence
    [ runTest "a Windows process that cannot start a build as another account warns once and runs its builds in their job under sandbox = true" $
        assertEqual "exit, builds, warnings" (ExitSuccess, ran, [warning]) (summary fellBack),
      runTest "a Windows process that cannot start a build as another account refuses its builds under sandbox-fallback = false, without a warning" $
        assertEqual "exit, builds, warnings" (ExitFailure 1, replicate 2 ("failed: " <> refusal), []) (summary refused),
      runTest "a Windows process that cannot start a build as another account runs its builds in their job under sandbox = false, without a warning" $
        assertEqual "exit, builds, warnings" (ExitSuccess, ran, []) (summary unsandboxed)
    ]

-- | The sandbox the macOS sandbox tests build in: on, with no fallback,
-- the shipped @sandbox-paths@ and @allowed-impure-host-deps@ defaults,
-- and beside them the programs the tests run and the OpenSSL
-- configuration the system's @curl@ reads before it connects anywhere.
darwinSandboxConfig :: FilePath -> Sandbox.SandboxConfig
darwinSandboxConfig helper =
  Sandbox.defaultSandboxConfig
    { Sandbox.scMode = Sandbox.SandboxEnabled,
      Sandbox.scFallback = Sandbox.RefuseUnsandboxed,
      Sandbox.scPaths =
        Sandbox.parseSandboxPaths Sandbox.darwinSandboxPaths
          ++ [ Sandbox.SandboxPath path path Sandbox.RequiredPath
             | path <- ["/bin/cat", "/bin/chmod", "/bin/dd", "/bin/mkdir", "/bin/sleep", "/usr/bin/curl", "/usr/bin/nc", "/usr/bin/yes", "/private/etc/ssl"]
             ],
      Sandbox.scAllowedImpureHostDeps = Sandbox.darwinImpureHostPrefixes,
      Sandbox.scHelper = Just helper
    }

-- | The flag that makes the test binary a process a sandboxed build
-- starts, which leaves the builder's process group for a session of its
-- own and waits to change the build's output once it is registered.
sandboxEscapeChildFlag :: String
sandboxEscapeChildFlag = "--sandbox-escape-child"

-- | How long an escaped process waits for the output it changes to be
-- registered: longer than a test waits for it to be gone, so one the
-- sandbox helper left running is still there to be seen.
escapeWaitMicros :: Int
escapeWaitMicros = 2 * processWaitMicros

-- | The flag that makes the test binary a process a sandboxed build
-- starts, which leaves the builder's process group and starts sleepers as
-- fast as it can.
sandboxForkerChildFlag :: String
sandboxForkerChildFlag = "--sandbox-forker-child"

-- | How many sleepers a forker starts: enough that the sweep meets it still
-- starting them, and few enough to do no harm if they were left.
forkerSleepers :: Int
forkerSleepers = 200

-- | Leave the builder's process group and say so by making the file
-- @ready@, then start 'forkerSleepers' processes sleeping for @marker@
-- seconds, which the tests find them by.
sandboxForkerChild :: String -> FilePath -> IO ()
sandboxForkerChild marker ready = do
  left <- newSession
  when left $ do
    BS.writeFile ready ""
    replicateM_ forkerSleepers (void (Proc.spawnProcess "/bin/sleep" [marker]))

-- | The flag that makes the test binary a process a sandboxed build
-- starts, which leaves the builder's process group, starts a shell that
-- starts sleepers, and continues that shell for as long as it runs, as a
-- process of a build may to undo the sweep's stopping its sibling.
sandboxThawChildFlag :: String
sandboxThawChildFlag = "--sandbox-thaw-child"

-- | Leave the builder's process group, start a shell that starts
-- 'forkerSleepers' processes sleeping for @marker@ seconds, say so by
-- making the file @ready@, then send the shell @SIGCONT@ until it ends.
sandboxThawChild :: String -> FilePath -> IO ()
sandboxThawChild marker ready = do
  left <- newSession
  when left $ do
    let forkLoop = "i=0; while [ $i -lt " <> show forkerSleepers <> " ]; do /bin/sleep " <> marker <> " & i=$((i + 1)); done"
    (_, _, _, forker) <- Proc.createProcess (Proc.proc "/bin/sh" ["-c", forkLoop])
    BS.writeFile ready ""
    let keepContinuing = do
          ended <- Proc.getProcessExitCode forker
          when (isNothing ended) (continueProcess forker *> keepContinuing)
    keepContinuing

-- | How long a test gives the sandbox helper, its log unread, to end once
-- told: far less than 'processWaitMicros', so a helper that waits on the
-- log for any length of time fails the test rather than slipping under it.
helperEndMicros :: Int
helperEndMicros = processWaitMicros `div` 5

-- | How long a test gives the sandbox helper to act on a signal before it
-- takes the build to have carried on through it.
signalSettleMicros :: Int
signalSettleMicros = processWaitMicros `div` 10

-- | Leave the builder's process group and say so by making the file
-- @ready@, then wait for the output at @out@ to be registered, which
-- makes it read-only, and make it writable and append to it.
sandboxEscapeChild :: FilePath -> FilePath -> IO ()
sandboxEscapeChild out ready = do
  left <- newSession
  when left $ do
    BS.writeFile ready ""
    registered <- waitUntilWithin escapeWaitMicros readOnly
    when registered $ do
      Dir.getPermissions out >>= Dir.setPermissions out . Dir.setOwnerWritable True
      BS.appendFile out "poisoned\n"
  where
    readOnly = do
      present <- Dir.doesFileExist out
      if present then not . Dir.writable <$> Dir.getPermissions out else pure False

-- | How many store paths the macOS test of a large profile names: more
-- than macOS compiles into one table for an operation when they share
-- one form, which it refuses near 8000, and fewer than it takes in all,
-- near 12000.
darwinProfileStorePaths :: Int
darwinProfileStorePaths = 8000

-- | The command line of every process running, one to an entry.
runningCommands :: IO [BS.ByteString]
runningCommands = map BS8.pack . lines <$> Proc.readProcess "ps" ["-axo", "command="] ""

-- | macOS builds under the sandbox's profile, with @sandbox = true@ and
-- @sandbox-fallback = false@ and the system's @\/bin\/sh@ as the builder:
-- what a build cannot read, write or reach, what it can, and how a failed
-- setup and an interrupt end.  The helper is the one 'sandboxHelperVar'
-- names, which this run can use; with it unset the group skips, and a
-- name that is set but missing fails.  The group runs with @TMPDIR@
-- naming a directory of its own beside the store and the host files the
-- builds reach for, so a build that reached it would reach only that.
testDarwinSandboxIO :: IO [Bool]
testDarwinSandboxIO = do
  putStrLn "builder/sandbox-darwin"
  named <- lookupEnv sandboxHelperVar
  case (SI.os, named) of
    ("darwin", Just helper) -> do
      present <- Dir.doesFileExist helper
      if present
        then testDarwinSandboxBody helper
        else (: []) <$> runTest (T.pack sandboxHelperVar <> " names a file") (Fail (T.pack helper))
    ("darwin", Nothing) -> do
      putStrLn ("  SKIP  needs " ++ sandboxHelperVar)
      pure []
    _ -> do
      putStrLn "  SKIP  macOS only"
      pure []

testDarwinSandboxBody :: FilePath -> IO [Bool]
testDarwinSandboxBody helper = do
  tmpBase <- getTemporaryDirectory
  self <- getExecutablePath >>= Spawn.filePathBytes >>= Spawn.resolvedPath
  let root = tmpBase </> "nova-nix-test-sandbox-darwin"
      storeRoot = root </> "store"
      outside = root </> "outside"
      scratch = root </> "tmp"
      sandbox = darwinSandboxConfig helper
      outputAt letter = StorePath (T.replicate 31 "m" <> T.singleton letter) "sandboxed"
      drvFor letter = mkTestBuildDrv "/bin/sh" (outputAt letter)
      configFor store = (defaultBuildConfig (stDir store)) {bcSandbox = sandbox}
      outputFile store letter = storePathToFilePath (stDir store) (outputAt letter)
      withSandboxStore = bracket (openStore testLogger (StoreDir storeRoot)) closeStore
      readOutput store letter = BS.readFile (outputFile store letter)
      unsandboxedConfig store = (configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}}
      -- A build that runs the test binary as a child the flag names,
      -- which leaves the builder's group and says so, its standard
      -- streams on /dev/null so it writes nothing into the build log; the
      -- build goes on once it has.
      escapeConfig store = (configFor store) {bcSandbox = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath self self Sandbox.RequiredPath]}}
      escapeReady = "\"$NIX_BUILD_TOP/escaped\""
      childScript flag argument =
        T.concat
          [ TE.decodeUtf8 self <> " " <> T.pack flag <> " " <> argument <> " " <> escapeReady <> " < /dev/null > /dev/null 2>&1 & ",
            awaitPathScript escapeReady <> "; ",
            "[ -e " <> escapeReady <> " ] || exit 3; "
          ]
      -- One that waits to change the output once it is registered.
      escapeScriptFor = childScript sandboxEscapeChildFlag
      escapeScript = escapeScriptFor "\"$out\""
      escapees = length . filter ((self <> " " <> BS8.pack sandboxEscapeChildFlag) `BS.isPrefixOf`) <$> runningCommands
      sleepersWith marker = length . filter (("/bin/sleep " <> TE.encodeUtf8 marker) `BS.isPrefixOf`) <$> runningCommands
      helperProcesses = do
        listing <- Proc.readProcess "ps" ["-axo", "pid=,command="] ""
        pure [pid | (pid : command : _) <- map words (lines listing), command == helper]
  bracket_
    (forceRemoveIfExists root >> traverse_ (createDirectoryIfMissing True) [outside, scratch] >> BS.writeFile (outside </> "secret") "host secret\n")
    (forceRemoveIfExists root)
    $ withEnvVar "TMPDIR" scratch
    $ sequence
      [ runTestM "a sandboxed build runs in its build directory, which it writes, told upstream's HOME" $
          withSandboxStore $ \store -> do
            result <- buildDerivation (configFor store) store (drvFor '1' "echo \"$HOME\" > $out; cd \"$NIX_BUILD_TOP\" && echo scratch > \"$TMPDIR/f\" && echo written >> $out") testDrvPath
            case result of
              BuildSuccess _ -> assertEqual "seen" "/homeless-shelter\nwritten\n" <$> readOutput store '1'
              BuildFailure msg _ -> pure (Fail (bytesText msg)),
        -- A shell run with a script and no operand names itself, in $0,
        -- by the first argument it was started with.
        runTestM "a sandboxed builder's first argument is its program's base name" $
          withSandboxStore $ \store -> do
            result <- buildDerivation (configFor store) store (drvFor '9' "echo \"$0\" > $out") testDrvPath
            case result of
              BuildSuccess _ -> assertEqual "its first argument" "sh\n" <$> readOutput store '9'
              BuildFailure msg _ -> pure (Fail (bytesText msg)),
        runTestM "a sandboxed build cannot read a host path outside its inputs, which an unsandboxed one can" $
          withSandboxStore $ \store -> do
            let script = "/bin/cat " <> T.pack (outside </> "secret") <> " > $out 2>/dev/null || echo refused > $out"
            sandboxed <- buildDerivation (configFor store) store (drvFor '2' script) testDrvPath
            sandboxedSaw <- readOutput store '2'
            unsandboxed <- buildDerivation ((configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}}) store (drvFor '3' script) testDrvPath
            unsandboxedSaw <- readOutput store '3'
            pure $
              assertEqual "sandboxed" (BuildSuccess (outputAt '2')) sandboxed
                `andThen` assertEqual "what the sandboxed build read" "refused\n" sandboxedSaw
                `andThen` assertEqual "unsandboxed" (BuildSuccess (outputAt '3')) unsandboxed
                `andThen` assertEqual "what the unsandboxed build read" "host secret\n" unsandboxedSaw,
        runTestM "a sandboxed build cannot write a host path outside its outputs and its build directory, the temporary directory nova-nix runs with included, nor the store" $
          withSandboxStore $ \store -> do
            let script =
                  T.concat
                    [ "echo escaped 2>/dev/null > " <> T.pack (outside </> "escaped") <> "; ",
                      "echo escaped 2>/dev/null > " <> T.pack (storeRoot </> "escaped") <> "; ",
                      "echo kept > " <> T.pack (scratch </> "kept") <> "; ",
                      "echo ran > $out"
                    ]
            result <- buildDerivation (configFor store) store (drvFor '4' script) testDrvPath
            escaped <- traverse Dir.doesPathExist [outside </> "escaped", storeRoot </> "escaped"]
            kept <- Dir.doesPathExist (scratch </> "kept")
            pure $
              assertEqual "build" (BuildSuccess (outputAt '4')) result
                `andThen` assertEqual "escaped" [False, False] escaped
                `andThen` assertEqual "the temporary directory, written" False kept,
        runTestM "an input a sandboxed builder tries to make writable and change keeps its bytes and mode" $
          withSandboxStore $ \store -> do
            dep <- buildDerivation (configFor store) store (drvFor '5' "/bin/mkdir $out; echo original > $out/file") testDrvPath
            case dep of
              BuildFailure msg _ -> pure (Fail ("dependency: " <> bytesText msg))
              BuildSuccess depPath -> do
                let depFile = storePathToFilePath (stDir store) depPath </> "file"
                modeBefore <- fmap nsPermissions <$> nodeStatus depFile
                let script = "/bin/chmod u+w " <> T.pack depFile <> " 2>/dev/null; echo changed 2>/dev/null >> " <> T.pack depFile <> "; /bin/cat " <> T.pack depFile <> " > $out"
                result <- buildDerivation (configFor store) store ((drvFor '6' script) {drvInputSrcs = [depPath]}) testDrvPath
                contents <- BS.readFile depFile
                seen <- readOutput store '6'
                modeAfter <- fmap nsPermissions <$> nodeStatus depFile
                pure $
                  assertEqual "build" (BuildSuccess (outputAt '6')) result
                    `andThen` assertEqual "what the build read" "original\n" seen
                    `andThen` assertEqual "contents" "original\n" contents
                    `andThen` assertEqual "mode" modeBefore modeAfter,
        runTestM "a sandboxed build cannot change a host file a sandbox-paths entry names" $
          withSandboxStore $ \store -> do
            ownedBytes <- Spawn.filePathBytes (outside </> "owned")
            BS.writeFile (outside </> "owned") "the user's\n"
            realOwned <- Spawn.resolvedPath ownedBytes
            let bound = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath realOwned realOwned Sandbox.RequiredPath]}
                script = "echo changed 2>/dev/null > " <> TE.decodeUtf8 realOwned <> "; /bin/cat " <> TE.decodeUtf8 realOwned <> " > $out"
            result <- buildDerivation ((configFor store) {bcSandbox = bound}) store (drvFor '7' script) testDrvPath
            seen <- readOutput store '7'
            contents <- BS.readFile (outside </> "owned")
            pure $
              assertEqual "build" (BuildSuccess (outputAt '7')) result
                `andThen` assertEqual "what the build read" "the user's\n" seen
                `andThen` assertEqual "the host file" "the user's\n" contents,
        runTestM "a sandboxed build that is not fixed-output reaches no host server, a fixed-output one does, and so does one asking for local networking" $
          withHttpServer (\_ _ -> Send (httpResponse "200 OK" "payload")) $ \base requests _ ->
            withSandboxStore $ \store -> do
              let fetch target = "/usr/bin/curl -s -f -o $out " <> base <> target
              private <- buildDerivation (configFor store) store (drvFor '8' (fetch "/private" <> " || echo unreachable > $out")) testDrvPath
              privateSeen <- readOutput store '8'
              beforeFixed <- requests
              let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "payload")
                  fixedPath = StorePath (T.replicate 31 "m" <> "9") "fixed"
              fixed <- buildDerivation (configFor store) store (mkFixedOutputDrv "/bin/sh" fixedPath (fetch "/fixed") "sha256" digest) testDrvPath
              afterFixed <- requests
              let base9 = drvFor 'a' (fetch "/local")
                  local = base9 {drvEnv = Map.insert "__darwinAllowLocalNetworking" "1" (drvEnv base9)}
              localResult <- buildDerivation (configFor store) store local testDrvPath
              afterLocal <- requests
              pure $
                assertEqual "private build" (BuildSuccess (outputAt '8')) private
                  `andThen` assertEqual "private output" "unreachable\n" privateSeen
                  `andThen` assertEqual "requests from the private build" [] beforeFixed
                  `andThen` assertEqual "fixed build" (BuildSuccess fixedPath) fixed
                  `andThen` assertEqual "requests from the fixed build" ["/fixed"] afterFixed
                  `andThen` assertEqual "local build" (BuildSuccess (outputAt 'a')) localResult
                  `andThen` assertEqual "requests from the local build" ["/fixed", "/local"] afterLocal,
        runTestM "a setup step that fails is reported in upstream's words" $
          withSandboxStore $ \store -> do
            let with paths = (configFor store) {bcSandbox = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ paths}}
            missing <- buildDerivation (with [Sandbox.SandboxPath "/nonexistent-nova-nix-test" "/nonexistent-nova-nix-test" Sandbox.RequiredPath]) store (drvFor 'b' "echo ran > $out") testDrvPath
            mapped <- buildDerivation (with [Sandbox.SandboxPath "/bin/sh" "/bin/bash" Sandbox.RequiredPath]) store (drvFor 'c' "echo ran > $out") testDrvPath
            pure $
              assertEqual "missing" (failedText "while setting up the build environment: getting attributes of required path '/nonexistent-nova-nix-test: No such file or directory" 1) missing
                `andThen` assertEqual "mapped" (failedText "while setting up the build environment: can't map \"/bin/sh\" to \"/bin/bash\": mismatched impure paths not supported on Darwin" 1) mapped,
        runTestM "a builder's program the sandbox cannot execute ends the build as a builder that exited 1 does, the error in the build log" $
          withSandboxStore $ \store -> do
            let missing = (drvFor 'k' "") {drvBuilder = "/nonexistent-nova-nix-test/builder", drvArgs = []}
            recorded <- buildRecording (configFor store) store missing
            pure (assertEqual "result and log" (failedText (exitedMessage testDrvPath 1 [outputAt 'k']) 1, [execFailureLine "/nonexistent-nova-nix-test/builder"]) recorded),
        runTestM "under relaxed a derivation's own profile comes last, and one the sandbox refuses fails the build in upstream's error, which gives upstream's line and the sandbox's reason, and the log does not" $
          withSandboxStore $ \store -> do
            secretBytes <- Spawn.filePathBytes (outside </> "secret")
            realSecret <- Spawn.resolvedPath secretBytes
            let relaxed = (configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxRelaxed}}
                withProfile letter profile = let drv = drvFor letter ("/bin/cat " <> TE.decodeUtf8 realSecret <> " > $out") in drv {drvEnv = Map.insert "__sandboxProfile" profile (drvEnv drv)}
                logPath = root </> "profile.log"
            allowed <- buildDerivation relaxed store (withProfile 'd' ("(allow file-read* (literal \"" <> realSecret <> "\"))")) testDrvPath
            seen <- readOutput store 'd'
            refused <- withBinaryFile logPath WriteMode $ \logHandle -> buildDerivation relaxed (buildLogTo logHandle store) (withProfile 'e' "(allow nonsense-operation)") testDrvPath
            logged <- BS.readFile logPath
            let waiting = "while waiting for the build environment for '" <> TE.encodeUtf8 (storePathToText defaultStoreDir testDrvPath) <> "' to initialize (failed with exit code 1, previous messages: "
            pure $
              assertEqual "allowed" (BuildSuccess (outputAt 'd')) allowed
                `andThen` assertEqual "what it read" "host secret\n" seen
                `andThen` ( case refused of
                              -- macOS's sandbox may write its own words before upstream's
                              -- line, and its reason runs over lines.
                              BuildFailure message 1
                                | Just previous <- BS.stripPrefix waiting message >>= BS.stripSuffix "): unexpected EOF reading a line",
                                  any ("failed to configure sandbox: " `BS.isPrefixOf`) (BS8.split '|' previous) ->
                                    Pass
                              other -> Fail ("expected upstream's error for a child that ends before its sandbox is set up, got " <> T.pack (show other))
                          )
                `andThen` assertEqual "the log" "" logged,
        runTestM "the helper applies a profile naming thousands of store paths, more than macOS compiles into one table for an operation" $ do
          createDirectoryIfMissing True storeRoot
          realStore <- Spawn.filePathBytes storeRoot >>= Spawn.resolvedPath
          realScratch <- Spawn.filePathBytes scratch >>= Spawn.resolvedPath
          let nix32 = "0123456789abcdfghijklmnpqrsvwxyz" :: String
              storePath index = realStore <> "/" <> BS8.pack (take 32 (drop (index `mod` 32) (cycle nix32))) <> "-p" <> BS8.pack (show index)
              system = [Sandbox.Literal "/bin/sh", Sandbox.Literal "/bin/bash", Sandbox.Subpath "/usr/lib", Sandbox.Subpath "/System/Library/Frameworks", Sandbox.Subpath "/System/Library/PrivateFrameworks"]
              ancestors path = "/" : [BS.intercalate "/" ("" : parts) | parts <- drop 1 (inits (filter (not . BS.null) (BS8.split '/' path)))]
              profile =
                Sandbox.darwinProfile
                  Sandbox.DarwinProfile
                    { Sandbox.dprViolationLog = Sandbox.ViolationsUnlogged,
                      Sandbox.dprNetwork = Sandbox.PrivateNetwork,
                      Sandbox.dprStoreDir = realStore,
                      Sandbox.dprOutputs = [],
                      Sandbox.dprPaths = system ++ [Sandbox.Subpath (storePath index) | index <- [1 .. darwinProfileStorePaths]],
                      Sandbox.dprAncestry = Set.toAscList (Set.fromList (concatMap ancestors ["/bin", "/usr", "/System/Library", realScratch])),
                      Sandbox.dprExtra = ""
                    }
              plan = Sandbox.DarwinPlan realScratch profile Nothing (Sandbox.darwinParameters realScratch realScratch Sandbox.LocalNetworkingDenied) []
          run <- withBinaryFile (root </> "large-profile.log") WriteMode $ \logHandle ->
            Spawn.runHelper (handleLogger DropEscapes logHandle) noTimeouts helper (Sandbox.renderDarwinPlan plan) scratch ["/bin/sh", "-c", "exit 7"]
          pure $
            assertEqual "the profile's size" True (BS.length profile > 65536)
              `andThen` assertEqual
                "outcome"
                (Sandbox.BuilderRan (ExitFailure 7))
                (Sandbox.helperOutcome Sandbox.DarwinStageExec Sandbox.darwinStageName (Sandbox.darwinSetupFailureMessage plan "/bin/sh") (Spawn.hrDelivered run) (Spawn.hrSetup run) (Spawn.hrExit run) (Spawn.hrStatus run)),
        runTestM "an interrupt ends every process of the build, and leaves no build directory" $
          withSandboxStore $ \store -> do
            let marker = "987655"
                sleeper = (("/bin/sleep " <> TE.encodeUtf8 marker) `BS.isPrefixOf`)
                sleepers = length . filter sleeper <$> runningCommands
                script = startedScript <> "/bin/sleep " <> marker <> "1 & /bin/sleep " <> marker <> "2; echo ran > $out"
                buildDir = buildDirFor (stDir store) (outputAt 'f')
            withAsync (buildDerivation (configFor store) store (drvFor 'f' script) testDrvPath) $ \build -> do
              started <- awaitStart buildDir (isJust <$> poll build)
              appeared <- (started &&) <$> waitUntilWithin startWaitMicros ((== 2) <$> sleepers)
              cancel build
              gone <- waitUntil ((== 0) <$> sleepers)
              buildDirLeft <- Dir.doesPathExist buildDir
              pure $
                assertEqual "started" True appeared
                  `andThen` assertEqual "processes gone" True gone
                  `andThen` assertEqual "build directory left" False buildDirLeft,
        -- The builder ends by itself once its sleeps do, so a limit that is
        -- not kept fails the test rather than holding the suite.
        runTestM "a sandboxed builder silent past max-silent-time is killed with every process of its build, and its build fails as timed out, leaving no build directory" $
          withSandboxStore $ \store -> do
            let marker = "37"
                sleeper = (("/bin/sleep " <> TE.encodeUtf8 marker) `BS.isPrefixOf`)
                sleepers = length . filter sleeper <$> runningCommands
                buildDir = buildDirFor (stDir store) (outputAt 'u')
                script = "/bin/sleep " <> marker <> " & /bin/sleep " <> marker <> "; echo ran > $out"
            result <- buildDerivation (configFor store) {bcTimeouts = BuildTimeouts 0 1} store (drvFor 'u' script) testDrvPath
            gone <- waitUntil ((== 0) <$> sleepers)
            buildDirLeft <- Dir.doesPathExist buildDir
            pure $
              assertEqual "result" (failedText "timed out after 1 seconds" 101) result
                `andThen` assertEqual "processes gone" True gone
                `andThen` assertEqual "build directory left" False buildDirLeft,
        runTestM "a process of the build that leaves the builder's group ends with the build, before its output is registered" $
          withSandboxStore $ \store -> do
            result <- buildDerivation (escapeConfig store) store (drvFor 'n' (escapeScript <> "echo built > $out")) testDrvPath
            gone <- waitUntil ((== 0) <$> escapees)
            contents <- readOutput store 'n'
            pure $
              assertEqual "build" (BuildSuccess (outputAt 'n')) result
                `andThen` assertEqual "the escaped process, gone" True gone
                `andThen` assertEqual "the output" "built\n" contents,
        runTestM "USR1 sent to the helper ends every process of the build, one that left the builder's group included" $
          withSandboxStore $ \store -> do
            let marker = "987656"
                script = startedScript <> escapeScript <> "/bin/sleep " <> marker <> "; echo ran > $out"
            withAsync (buildDerivation (escapeConfig store) store (drvFor 'p' script) testDrvPath) $ \build -> do
              started <- awaitStart (buildDirFor (stDir store) (outputAt 'p')) (isJust <$> poll build)
              appeared <- (started &&) <$> waitUntilWithin startWaitMicros ((== (1, 1)) <$> ((,) <$> sleepersWith marker <*> escapees))
              helpers <- helperProcesses
              traverse_ (\pid -> Proc.callProcess "/bin/kill" ["-USR1", pid]) helpers
              result <- timeout startWaitMicros (wait build)
              gone <- waitUntil ((== (0, 0)) <$> ((,) <$> sleepersWith marker <*> escapees))
              pure $
                assertEqual "started" True appeared
                  `andThen` assertEqual "helpers signalled" 1 (length helpers)
                  `andThen` assertEqual "build failed" True (case result of Just (BuildFailure _ _) -> True; _ -> False)
                  `andThen` assertEqual "processes gone" True gone,
        runTestM "a build that ends leaves another build's processes in the same store running, and a sandboxed process of the user's" $
          withSandboxStore $ \store -> withSandboxStore $ \other -> do
            let marker = "987657"
                unrelatedMarker = "987659"
                script = startedScript <> "/bin/sleep " <> marker <> "1 & /bin/sleep " <> marker <> "2; echo ran > $out"
                unrelatedProfile =
                  unlines
                    [ "(version 1)",
                      "(deny default (with no-log))",
                      "(allow process-exec file-read* (literal \"/bin/sleep\") (subpath \"/usr/lib\") (subpath \"/System/Library\"))",
                      "(allow file-read* (literal \"/\") (subpath \"/dev\"))"
                    ]
                unrelatedSpec = Proc.proc "/usr/bin/sandbox-exec" ["-p", unrelatedProfile, "/bin/sleep", T.unpack unrelatedMarker]
            bracket (Proc.createProcess unrelatedSpec) (\(_, _, _, handle) -> Proc.terminateProcess handle *> void (Proc.waitForProcess handle)) $ \_ ->
              withAsync (buildDerivation (configFor store) store (drvFor 'q' script) testDrvPath) $ \running -> do
                started <- awaitStart (buildDirFor (stDir store) (outputAt 'q')) (isJust <$> poll running)
                appeared <- (started &&) <$> waitUntilWithin startWaitMicros ((== (2, 1)) <$> ((,) <$> sleepersWith marker <*> sleepersWith unrelatedMarker))
                ended <- buildDerivation (configFor other) other (drvFor 'r' "echo ran > $out") testDrvPath
                left <- (,) <$> sleepersWith marker <*> sleepersWith unrelatedMarker
                cancel running
                gone <- waitUntil ((== 0) <$> sleepersWith marker)
                pure $
                  assertEqual "started" True appeared
                    `andThen` assertEqual "the build that ended" (BuildSuccess (outputAt 'r')) ended
                    `andThen` assertEqual "the other build's processes and the user's, once it ended" (2, 1) left
                    `andThen` assertEqual "the other build's, gone once it is cancelled" True gone,
        runTestM "a sandboxed build reaches no Unix socket in the temporary directory nova-nix runs with, which an unsandboxed build does" $ do
          -- A temporary directory of its own, beside the group's, keeps the
          -- socket's path within the 104 bytes a Unix socket address holds.
          let socketDir = tmpBase </> "nn-sock"
              socketPath = socketDir </> "s"
              script = "/usr/bin/nc -U " <> T.pack socketPath <> " < /dev/null > /dev/null 2>&1; echo $? > $out"
          bracket_ (createDirectoryIfMissing True socketDir) (forceRemoveIfExists socketDir) . withEnvVar "TMPDIR" socketDir . withUnixListener socketPath $ \accepted -> withSandboxStore $ \store -> do
            sandboxed <- buildDerivation (configFor store) store (drvFor 's' script) testDrvPath
            sandboxedExit <- readOutput store 's'
            afterSandboxed <- accepted
            unsandboxed <- buildDerivation (unsandboxedConfig store) store (drvFor 'v' script) testDrvPath
            unsandboxedExit <- readOutput store 'v'
            reached <- waitUntilWithin startWaitMicros ((== 1) <$> accepted)
            pure $
              assertEqual "sandboxed" (BuildSuccess (outputAt 's')) sandboxed
                `andThen` assertEqual "nc's exit, sandboxed" "1\n" sandboxedExit
                `andThen` assertEqual "connections from the sandboxed build" 0 afterSandboxed
                `andThen` assertEqual "unsandboxed" (BuildSuccess (outputAt 'v')) unsandboxed
                `andThen` assertEqual "nc's exit, unsandboxed" "0\n" unsandboxedExit
                `andThen` assertEqual "the unsandboxed build connected" True reached,
        runTestM "a sandboxed build cannot open a terminal of the user's to read what is typed there, even with /dev among its impure host paths, which an unsandboxed build can" $
          fmap (fromMaybe (Fail "no pseudo-terminal")) . withPseudoTerminal $ \terminal ->
            withSandboxStore $ \store -> do
              let script = "( : < " <> T.pack terminal <> " ) 2>/dev/null && echo opened > $out || echo refused > $out"
                  withDev drv = drv {drvEnv = Map.insert "__impureHostDeps" "/dev" (drvEnv drv)}
              plain <- buildDerivation (configFor store) store (drvFor 'w' script) testDrvPath
              plainSeen <- readOutput store 'w'
              viaDev <- buildDerivation (configFor store) store (withDev (drvFor 'x' script)) testDrvPath
              viaDevSeen <- readOutput store 'x'
              unsandboxed <- buildDerivation (unsandboxedConfig store) store (drvFor 'y' script) testDrvPath
              unsandboxedSeen <- readOutput store 'y'
              pure $
                assertEqual "builds" [BuildSuccess (outputAt 'w'), BuildSuccess (outputAt 'x'), BuildSuccess (outputAt 'y')] [plain, viaDev, unsandboxed]
                  `andThen` assertEqual "sandboxed" "refused\n" plainSeen
                  `andThen` assertEqual "with /dev" "refused\n" viaDevSeen
                  `andThen` assertEqual "unsandboxed" "opened\n" unsandboxedSeen,
        runTestM "a process of the build that keeps starting others outside the builder's group is stopped and ended with all it started" $
          withSandboxStore $ \store -> do
            let marker = "987660"
            result <- buildDerivation (escapeConfig store) store (drvFor 'k' (childScript sandboxForkerChildFlag marker <> "echo ran > $out")) testDrvPath
            left <- sleepersWith marker
            forkers <- length . filter ((self <> " " <> BS8.pack sandboxForkerChildFlag) `BS.isPrefixOf`) <$> runningCommands
            pure $
              assertEqual "build" (BuildSuccess (outputAt 'k')) result
                `andThen` assertEqual "sleepers left once the build returned" 0 left
                `andThen` assertEqual "forkers left" 0 forkers,
        runTestM "a process of the build that keeps continuing another the sweep stops is ended with it and all it started, build after build" $
          withSandboxStore $ \store -> do
            let marker = "987661"
                leftovers = length . filter (BS.isInfixOf (TE.encodeUtf8 marker)) <$> runningCommands
                thawBuild letter = do
                  result <- buildDerivation (escapeConfig store) store (drvFor letter (childScript sandboxThawChildFlag marker <> "echo ran > $out")) testDrvPath
                  left <- leftovers
                  pure (result, left)
            runs <- traverse thawBuild "ghi"
            pure $ assertEqual "builds and what each left" [(BuildSuccess (outputAt letter), 0) | letter <- "ghi"] runs,
        runTestM "a build's output reaches the build log whole through the helper's pipe, a megabyte of it included" $
          withSandboxStore $ \store -> do
            let logPath = root </> "large-output.log"
                script = "/bin/dd if=/dev/zero bs=1000 count=1000 2>/dev/null; echo end; echo ran > $out"
            result <- withBinaryFile logPath WriteMode $ \logHandle -> buildDerivation (configFor store) (buildLogTo logHandle store) (drvFor 'j' script) testDrvPath
            logged <- BS.readFile logPath
            pure $
              assertEqual "build" (BuildSuccess (outputAt 'j')) result
                `andThen` assertEqual "zero bytes" 1000000 (BS.count 0 logged)
                `andThen` assertEqual "the last line" True ("end\n" `BS.isSuffixOf` logged),
        runTestM "cancelling a build whose builder writes lines without pause ends it within the wait, its processes gone" $
          withSandboxStore $ \store -> withBinaryFile "/dev/null" WriteMode $ \discard -> do
            let marker = "987662"
                writer = "/usr/bin/yes " <> marker
                writers = length . filter (TE.encodeUtf8 writer `BS.isPrefixOf`) <$> runningCommands
            -- Not withAsync, which would wait for a build that cannot end,
            -- so a cancel that never returns fails the test at the timeout.
            build <- async (buildDerivation (configFor store) (buildLogTo discard store) (drvFor '0' (startedScript <> writer <> "; echo ran > $out")) testDrvPath)
            running <- awaitStart (buildDirFor (stDir store) (outputAt '0')) (isJust <$> poll build)
            started <- (running &&) <$> waitUntilWithin startWaitMicros ((== 1) <$> writers)
            cancelled <- timeout startWaitMicros (cancel build)
            gone <- waitUntil ((== 0) <$> writers)
            pure $
              assertEqual "started" True started
                `andThen` assertEqual "cancelled within the wait" (Just ()) cancelled
                `andThen` assertEqual "the writer, gone" True gone,
        runTestM "the helper ends a build whose log is open but unread within the wait, on SIGTERM and on the lifeline's end" $ do
          createDirectoryIfMissing True storeRoot
          realStore <- Spawn.filePathBytes storeRoot >>= Spawn.resolvedPath
          realScratch <- Spawn.filePathBytes scratch >>= Spawn.resolvedPath
          -- This run's own, so a suite running beside it cannot be taken
          -- for it.
          pid <- Proc.getCurrentPid
          nonce <- QC.generate (QC.choose (0, maxBound :: Int))
          let marker = "nova-nix-unread-" <> T.pack (show pid) <> "-" <> T.pack (show nonce)
              writers = length . filter (("/usr/bin/yes " <> TE.encodeUtf8 marker) `BS.isPrefixOf`) <$> runningCommands
              ancestors path = "/" : [BS.intercalate "/" ("" : parts) | parts <- drop 1 (inits (filter (not . BS.null) (BS8.split '/' path)))]
              profile =
                Sandbox.darwinProfile
                  Sandbox.DarwinProfile
                    { Sandbox.dprViolationLog = Sandbox.ViolationsUnlogged,
                      Sandbox.dprNetwork = Sandbox.PrivateNetwork,
                      Sandbox.dprStoreDir = realStore,
                      Sandbox.dprOutputs = [],
                      Sandbox.dprPaths = [Sandbox.Literal "/bin/sh", Sandbox.Literal "/bin/bash", Sandbox.Literal "/usr/bin/yes", Sandbox.Subpath "/usr/lib", Sandbox.Subpath "/System/Library/Frameworks"],
                      Sandbox.dprAncestry = Set.toAscList (Set.fromList (concatMap ancestors ["/bin", "/usr/bin", "/System/Library", realScratch])),
                      Sandbox.dprExtra = ""
                    }
              plan = Sandbox.DarwinPlan realScratch profile Nothing (Sandbox.darwinParameters realScratch realScratch Sandbox.LocalNetworkingDenied) []
              -- The builder says it runs, in the build directory it starts
              -- in, then becomes the writer.
              builder = ["/bin/sh", "-c", ": > " <> buildStartedName <> "; exec /usr/bin/yes " <> T.unpack marker]
              spec = (Proc.proc helper ("run" : builder)) {Proc.cwd = Just scratch, Proc.env = Just [], Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe, Proc.std_err = Proc.CreatePipe}
              -- Kill what a helper that never ended leaves, all of it
              -- started here, so a failure does not outlive the test.
              -- A process that has ended by now makes kill fail, which
              -- the cleanup takes as done.
              killQuietly target = void (Proc.readProcessWithExitCode "/bin/kill" ["-KILL", target] "")
              killLeft process = do
                Proc.getPid process >>= traverse_ (killQuietly . show)
                left <- Proc.readProcess "ps" ["-axo", "pid=,command="] ""
                traverse_ killQuietly [writer | (writer : command) <- map words (lines left), command == ["/usr/bin/yes", T.unpack marker]]
                void (Proc.waitForProcess process)
              -- Run the helper with its log never read, end the build as
              -- told once its builder runs, and answer whether it started,
              -- the helper ended within the wait, and its builder is gone.
              unread stop = do
                spawned <- Proc.createProcess spec
                case spawned of
                  (Just planIn, Just statusOut, Just logOut, process) -> do
                    BS.hPut planIn (Sandbox.renderDarwinPlan plan) *> hFlush planIn
                    running <- awaitStart scratch (isJust <$> Proc.getProcessExitCode process)
                    started <- (running &&) <$> waitUntilWithin startWaitMicros ((== 1) <$> writers)
                    stop planIn process :: IO ()
                    ended <- timeout helperEndMicros (Proc.waitForProcess process)
                    when (isNothing ended) (killLeft process)
                    gone <- waitUntil ((== 0) <$> writers)
                    -- A pipe whose reader has gone can fail its close.
                    traverse_ (\handle -> void (try (hClose handle) :: IO (Either IOException ()))) [planIn, statusOut, logOut]
                    pure (started, isJust ended, gone)
                  _ -> pure (False, False, False)
          let fresh = Dir.removePathForcibly (scratch </> buildStartedName)
          terminated <- fresh *> unread (\_ process -> Proc.terminateProcess process)
          cutOff <- fresh *> unread (\planIn _ -> hClose planIn)
          pure $
            assertEqual "SIGTERM: started, ended, builder gone" (True, True, True) terminated
              `andThen` assertEqual "lifeline: started, ended, builder gone" (True, True, True) cutOff,
        runTestM "a build cannot execute a setuid program, which would take its process out of the user's listing" $
          withSandboxStore $ \store -> do
            let withPrograms = (configFor store) {bcSandbox = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath path path Sandbox.RequiredPath | path <- ["/bin/ls", "/bin/ps"]]}}
                script = "/bin/ls -d / > /dev/null 2>&1; echo \"ls $?\" > $out; /bin/ps -p $$ > /dev/null 2>&1; echo \"ps $?\" >> $out"
            result <- buildDerivation withPrograms store (drvFor 'm' script) testDrvPath
            case result of
              BuildSuccess _ -> assertEqual "exit statuses" "ls 0\nps 126\n" <$> readOutput store 'm'
              BuildFailure msg _ -> pure (Fail (bytesText msg)),
        runTestM "a SIGHUP the helper started out ignoring, as under nohup, leaves the build running" $
          withSandboxStore $ \store -> withHangupIgnored $ do
            let goFile = "\"$NIX_BUILD_TOP/go\""
                script = startedScript <> awaitPathScript goFile <> "; [ -e " <> goFile <> " ] || exit 3; echo ran > $out"
                buildDir = buildDirFor (stDir store) (outputAt 'l')
                -- The builder's own shell, which runs as sh, the base name
                -- it is given, where the helper's command line, holding the
                -- same script, starts with the helper's path.
                builderRunning = any (\command -> "sh -c " `BS.isPrefixOf` command && "NIX_BUILD_TOP/go" `BS.isInfixOf` command) <$> runningCommands
            withAsync (buildDerivation (configFor store) store (drvFor 'l' script) testDrvPath) $ \build -> do
              started <- awaitStart buildDir (isJust <$> poll build)
              helpers <- helperProcesses
              traverse_ (\pid -> Proc.callProcess "/bin/kill" ["-HUP", pid]) helpers
              ended <- waitUntilWithin signalSettleMicros (not <$> builderRunning)
              unless ended $ BS.writeFile (buildDir </> "go") ""
              result <- timeout startWaitMicros (wait build)
              pure $
                assertEqual "started" True started
                  `andThen` assertEqual "helpers signalled" 1 (length helpers)
                  `andThen` assertEqual "the builder, ended by the signal" False ended
                  `andThen` assertEqual "build" (Just (BuildSuccess (outputAt 'l'))) result,
        runTestM "a build under the shipped macOS sandbox-paths alone runs the system's shells" $
          withSandboxStore $ \store -> do
            let shipped = sandbox {Sandbox.scPaths = Sandbox.parseSandboxPaths Sandbox.darwinSandboxPaths}
            result <- buildDerivation ((configFor store) {bcSandbox = shipped}) store (drvFor 'z' "echo sh > $out; /bin/bash -c 'echo bash' >> $out") testDrvPath
            case result of
              BuildSuccess _ -> assertEqual "seen" "sh\nbash\n" <$> readOutput store 'z'
              BuildFailure msg _ -> pure (Fail (bytesText msg))
      ]

-- | Linux builds in the sandbox, with @sandbox = true@ and
-- @sandbox-fallback = false@ and a static busybox as the builder: what a
-- build cannot read, write or reach, what it is, and how a failed setup
-- and an interrupt end.  The helper is the one 'sandboxHelperVar' names,
-- which this run can use; with it unset the group skips, and a name that
-- is set but missing fails, since the variable is how a run asserts it.
testLinuxSandboxIO :: IO [Bool]
testLinuxSandboxIO = do
  putStrLn "builder/sandbox-linux"
  withLinuxSandboxTools testLinuxSandboxBody

-- | Run a group with the helper and the busybox this run names for the
-- Linux sandbox, skipped with neither named and failed with a name that is
-- no file.
withLinuxSandboxTools :: (FilePath -> FilePath -> IO [Bool]) -> IO [Bool]
withLinuxSandboxTools group = do
  named <- (,) <$> lookupEnv sandboxHelperVar <*> lookupEnv sandboxBusyboxVar
  case named of
    (Just helper, Just busybox) -> do
      present <- (&&) <$> Dir.doesFileExist helper <*> Dir.doesFileExist busybox
      if present
        then group helper busybox
        else (: []) <$> runTest (T.pack sandboxHelperVar <> " and " <> T.pack sandboxBusyboxVar <> " name files") (Fail (T.pack (helper <> ", " <> busybox)))
    _ -> do
      putStrLn ("  SKIP  needs " ++ sandboxHelperVar ++ " and " ++ sandboxBusyboxVar)
      pure []

-- | What every Linux build is held to, in the sandbox and out of it, read
-- from inside the builder: no new privileges, the system call filter,
-- addresses that are not randomised, the personality of its system, and no
-- way to a host process's abstract socket.  It runs where
-- 'testLinuxSandboxIO' does.
testLinuxProtectionsIO :: IO [Bool]
testLinuxProtectionsIO = do
  putStrLn "builder/protections-linux"
  withLinuxSandboxTools testLinuxProtectionsBody

testLinuxProtectionsBody :: FilePath -> FilePath -> IO [Bool]
testLinuxProtectionsBody helper busybox = do
  tmpBase <- getTemporaryDirectory
  busyboxBytes <- Spawn.filePathBytes busybox
  let root = tmpBase </> "nova-nix-test-protections-linux"
      sandboxed = linuxSandboxConfig helper busyboxBytes
      unsandboxed = sandboxed {Sandbox.scMode = Sandbox.SandboxDisabled}
      -- Each kind of build, with the busybox it can run.
      kinds = [("sandboxed", sandboxed, "/bin/busybox"), ("unsandboxed", unsandboxed, T.pack busybox)]
      outPath = StorePath (T.replicate 32 "p") "protected"
      -- What a builder writes to its output, or why its build failed, in a
      -- store of its own.
      writtenBy adjust drv =
        bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
          bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore $ \store -> do
            result <- buildDerivation (adjust (defaultBuildConfig (stDir store))) store drv testDrvPath
            case result of
              BuildSuccess path -> Right <$> BS.readFile (storePathToFilePath (stDir store) path)
              BuildFailure msg _ -> pure (Left (bytesText msg))
      -- What a script, given the busybox it can run, writes in each kind of
      -- build for a system under a configuration.
      inEachKind adjust system script check =
        allFailures
          <$> traverse
            (\(kind, sandbox, tool) -> check kind <$> writtenBy (\config -> adjust config {bcSandbox = sandbox}) (mkTestBuildDrv "/bin/sh" outPath (script tool)) {drvPlatform = system})
            kinds
      writes expected kind = assertEqual kind (Right expected)
      held tool = tool <> " grep -E '^(NoNewPrivs|Seccomp):' /proc/self/status > $out; " <> tool <> " cat /proc/self/personality >> $out"
      modes tool =
        ": > made; for mode in 4755 2755 0755; do if "
          <> tool
          <> " chmod $mode made 2>/dev/null; then echo $mode made; else echo $mode refused; fi; done > $out"
      unfiltered config = config {bcSyscallFilter = SyscallsUnfiltered}
      privileged config = config {bcNewPrivileges = NewPrivilegesAllowed}
  scopesSockets <- maybe False (>= socketScopeVersion) . readMaybe <$> hostPython landlockVersion
  unless scopesSockets $ putStrLn "  SKIP  a kernel whose Landlock cannot scope abstract sockets leaves a fixed-output builder the host's"
  sequence $
    [ runTestM "a builder can gain no privileges, its system calls are filtered and its addresses are not randomised" $
        inEachKind id currentPlatform held (writes "NoNewPrivs:\t1\nSeccomp:\t2\n00040000\n"),
      runTestM "a builder cannot make a file setuid or setgid, and can give it any other mode" $
        inEachKind id currentPlatform modes (writes "4755 refused\n2755 refused\n0755 made\n"),
      runTestM "with filter-syscalls off a builder can make a file setuid or setgid" $
        inEachKind unfiltered currentPlatform modes (writes "4755 made\n2755 made\n0755 made\n"),
      runTestM "with allow-new-privileges on and filter-syscalls off a builder is held to neither" $
        inEachKind (privileged . unfiltered) currentPlatform held (writes "NoNewPrivs:\t0\nSeccomp:\t0\n00040000\n"),
      -- The kernel takes a filter from a process that can gain privileges
      -- only when it has CAP_SYS_ADMIN, which the sandbox's has and the
      -- invoking user's has not.
      runTestM "with allow-new-privileges on alone a sandboxed builder keeps its filter, and an unsandboxed one does not start, as upstream's does not" $
        inEachKind privileged currentPlatform held $ \kind ->
          assertEqual kind $
            if kind == "sandboxed"
              then Right "NoNewPrivs:\t0\nSeccomp:\t2\n00040000\n"
              else Left "while setting up the build environment: unable to load seccomp BPF program: Permission denied",
      runTestM "a builder that reads a file's extended attributes finds a filesystem without them" $ do
        seen <- writtenBy (\config -> config {bcSandbox = unsandboxed}) (mkTestBuildDrv "/bin/sh" outPath (python listAttributes <> " > $out"))
        pure (assertEqual "errno" (Right "95\n") seen),
      -- The calls are made with no arguments, which a kernel that takes them
      -- refuses for another reason.
      runTestM "a builder that reaches for the kernel's keyrings finds a kernel without them, unless filter-syscalls is off" $ do
        let answers adjust (_, sandbox, _) = writtenBy (\config -> adjust config {bcSandbox = withHostPython sandbox}) (mkTestBuildDrv "/bin/sh" outPath (python keyCalls <> " > $out"))
        filtered <- traverse (answers id) kinds
        allowed <- traverse (answers unfiltered) kinds
        pure $
          assertEqual "filtered" (replicate (length kinds) (Right "38 38 38\n")) filtered
            `andThen` assertEqual "allowed" [] [seen | seen <- allowed, either (const True) (elem "38" . BS8.words) seen]
    ]
      ++ [ runTestM "an i686-linux builder on x86_64 sees an i686 machine" $
             inEachKind id I686_Linux (\tool -> tool <> " uname -m > $out; " <> tool <> " cat /proc/self/personality >> $out") (writes "i686\n00040008\n")
         | currentPlatform == X86_64_Linux
         ]
      -- A fixed-output build shares the host's network namespace, and so its
      -- abstract sockets, in the sandbox too.
      ++ [ runTestM "a fixed-output builder cannot connect to an abstract socket a host process listens on" $
             listening $ do
               reachable <- hostPython connect
               let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" refusedOutcome)
                   fetching = mkFixedOutputDrv "/bin/sh" outPath (python connect <> " > $out") "sha256" digest
               seen <- traverse (\(kind, sandbox, _) -> assertEqual kind (Right refusedOutcome) <$> writtenBy (\config -> config {bcSandbox = withHostPython sandbox}) fetching) kinds
               pure (allFailures (assertEqual "the host's own connection" connectedOutcome (BS8.pack reachable) : seen))
         | scopesSockets
         ]
  where
    interpreter = "/usr/bin/python3"
    python script = T.pack interpreter <> " -c '" <> script <> "'"
    hostPython script = Proc.readProcess interpreter ["-c", T.unpack script] ""
    listAttributes = "import os\ntry:\n  os.listxattr(\".\")\nexcept OSError as e:\n  print(e.errno)"
    -- add_key, request_key and keyctl, whose numbers follow each other, and
    -- the errno of each.
    keyCalls = "import ctypes, os\nlibc = ctypes.CDLL(None, use_errno=True)\nfirst = 248 if os.uname().machine == \"x86_64\" else 217\nprint(*[(libc.syscall(call, 0, 0, 0, 0, 0), ctypes.get_errno())[1] for call in range(first, first + 3)])"
    -- landlock_create_ruleset, asked for the version alone, and the first
    -- version that scopes abstract sockets.
    socketScopeVersion = 6 :: Int
    landlockVersion = "import ctypes; print(ctypes.CDLL(None).syscall(444, None, 0, 1))"
    connect = "import socket; print(socket.socket(socket.AF_UNIX).connect_ex(\"\\0" <> socketName <> "\"))"
    connectedOutcome = "0\n"
    refusedOutcome = case ePERM of Errno number -> BS8.pack (show number <> "\n")
    socketName = "nova-nix-test-protections"
    -- Run an action while a host process listens on the socket, which it
    -- does until its standard input ends.
    listening action =
      Proc.withCreateProcess (Proc.proc interpreter ["-c", T.unpack listen]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe} $ \_ output _ _ ->
        case output of
          Nothing -> pure (Fail "the listener has no output")
          Just ready -> do
            line <- BS8.hGetLine ready
            if line == "listening" then action else pure (Fail ("the listener said " <> bytesText line))
    listen = "import socket, sys\ns = socket.socket(socket.AF_UNIX)\ns.bind(\"\\0" <> socketName <> "\")\ns.listen()\nprint(\"listening\", flush=True)\nsys.stdin.read()"

-- | The variable naming the @pasta@ program: CI's Linux jobs install one
-- for the tests of a fixed-output build that @pasta@ connects, which run
-- only where the variable is set.
sandboxPastaVar :: String
sandboxPastaVar = "NOVA_NIX_TEST_PASTA"

-- | Linux fixed-output builds in the sandbox under @pasta-path@, which
-- @pasta@ connects to the host's network from a namespace of their own.
-- They run where 'testLinuxSandboxIO' does and the host has the TUN
-- device, and skip otherwise: those whose @pasta-path@ names a program
-- that fails ('pastaFailureChecks') always, and those @pasta@ connects
-- ('pastaChecks') with 'sandboxPastaVar' naming @pasta@.  The variable is
-- how a run asserts that @pasta@ works there, so a name that is set but
-- missing fails, and so does a @pasta@ that does not run on its own
-- ('pastaRunsHere').
testLinuxPastaIO :: IO [Bool]
testLinuxPastaIO = do
  named <- lookupEnv sandboxPastaVar
  tun <- Dir.doesPathExist "/dev/net/tun"
  present <- maybe (pure False) Dir.doesFileExist named
  -- The check comes before the group's line, and says what it found at
  -- once, so a run that stops says whether pasta ran on its own.
  probed <- case named of
    Just pasta | tun && present -> Just <$> pastaRunsHere id pasta
    _ -> pure Nothing
  for_ probed $ \outcome -> putStrLn ("pasta on its own: " ++ T.unpack (either id id outcome)) *> hFlush stdout
  putStrLn "builder/pasta-linux"
  withLinuxSandboxTools $ \helper busybox -> do
    tmpBase <- getTemporaryDirectory
    busyboxBytes <- Spawn.filePathBytes busybox
    let configWith program storeDir = (defaultBuildConfig storeDir) {bcSandbox = (withHostPython (linuxSandboxConfig helper busyboxBytes)) {Sandbox.scPastaPath = Just program}}
    if not tun
      then [] <$ putStrLn "  SKIP  needs /dev/net/tun"
      else do
        failing <- pastaFailureChecks (tmpBase </> "nova-nix-test-pasta-failing") configWith
        connected <- case (named, probed) of
          (Nothing, _) -> [] <$ putStrLn ("  SKIP  needs " ++ sandboxPastaVar)
          (Just pasta, _) | not present -> (: []) <$> runTest (T.pack sandboxPastaVar <> " names a file") (Fail (T.pack pasta))
          (Just pasta, Just (Left reason)) -> (: []) <$> runTest (T.pack pasta <> " runs on its own on this host") (Fail reason)
          (Just pasta, _) -> do
            pastaBytes <- Spawn.filePathBytes pasta
            pastaChecks (tmpBase </> "nova-nix-test-pasta-linux") (configWith pastaBytes)
        pure (failing ++ connected)

-- | A fixed-output build under @pasta-path@ whose @pasta@ fails before it
-- has configured the build's interface fails, saying how: a program that
-- exits, one in a directory only the user running this may search, which a
-- build user may not, and one that cannot be executed.  None needs @pasta@,
-- only what the sandbox needs and a TUN device, without which no @pasta@ is
-- started.  Each build is in a store of its own beneath the directory given,
-- built as the configuration given for the program and its store says.
pastaFailureChecks :: FilePath -> (BS.ByteString -> StoreDir -> BuildConfig) -> IO [Bool]
pastaFailureChecks root configWith =
  sequence
    [ runTestM "with pasta-path naming a program that exits before it configures the build's interface, a fixed-output build fails, naming the program and its exit code, with the helper's note of when it ended" $
        failsWith "/bin/false" "while setting up the build environment: program '/bin/false' failed with exit code 1 (previous messages: nova-nix-sandbox: pasta, ",
      runTestM "with pasta-path naming a program in a directory only its owner may search, a fixed-output build runs it, as a build user too" $
        bracket_ (forceRemoveIfExists private) (forceRemoveIfExists private) $ do
          Dir.createDirectoryIfMissing True private
          Proc.callProcess "/bin/chmod" ["0700", private]
          Dir.copyFile "/bin/false" (private </> "false")
          failsWith (private </> "false") ("while setting up the build environment: program '" <> T.pack (private </> "false") <> "' failed with exit code 1"),
      runTestM "with pasta-path naming no file, a fixed-output build fails, saying the program cannot be executed" $
        failsWith missing ("while setting up the build environment: executing '" <> T.pack missing <> "': No such file or directory")
    ]
  where
    missing = root </> "no-such-pasta"
    private = root <> "-private"
    failsWith program expected =
      bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
        bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore $ \store -> do
          programBytes <- Spawn.filePathBytes program
          let drv = mkFixedOutputDrv "/bin/sh" (StorePath (T.replicate 32 "p") "pasta") "echo built > $out" "sha256" (maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "built\n"))
          result <- buildDerivation (configWith programBytes (stDir store)) store drv testDrvPath
          pure $ case result of
            BuildFailure message _
              | expected `T.isInfixOf` bytesText message -> Pass
              | otherwise -> Fail ("expected the failure to say " <> expected <> ", but it said " <> bytesText message)
            BuildSuccess _ -> Fail "the build succeeded"

-- | Whether @pasta@ runs on this host on its own, as the account the
-- process given makes it, which is the account the builds run it as: the
-- one running the tests, or a build user's under root, since @pasta@
-- started as root runs as nobody.  It makes a user and network namespace,
-- configures its interface and runs @\/bin\/true@ there, which takes a TUN
-- device and a host, an AppArmor profile that confines @pasta@ among it,
-- that lets it.  What a build under @pasta-path@ asks of it beyond that,
-- joining another process's namespaces, is the builds' to show.  It runs
-- with @--debug@ and has 'pastaProbeMicros' ('boundedProcess'); 'Left' is
-- why it does not run, with what it wrote, and 'Right' says that it did.
pastaRunsHere :: (Proc.CreateProcess -> Proc.CreateProcess) -> FilePath -> IO (Either Text Text)
pastaRunsHere asAccount pasta = do
  tmpBase <- getTemporaryDirectory
  let arguments = ["--debug", "--foreground", "--config-net", "--", "/bin/true"]
      shown = "'" <> T.pack (unwords (pasta : arguments)) <> "'"
  ran <- boundedProcess pastaProbeMicros asAccount pasta arguments (tmpBase </> "nova-nix-test-pasta-probe.log")
  pure $ case brExit ran of
    Just ExitSuccess -> Right (shown <> " exited 0")
    Just code -> Left (shown <> " ended with " <> T.pack (show code) <> "; it wrote: " <> TE.decodeUtf8Lenient (brOutput ran))
    Nothing -> Left (shown <> " had not ended after " <> T.pack (show (pastaProbeMicros `div` 1000000)) <> " seconds, and was killed; it wrote: " <> TE.decodeUtf8Lenient (brOutput ran))

-- | How long 'pastaRunsHere' gives @pasta@, which takes milliseconds.
pastaProbeMicros :: Int
pastaProbeMicros = 30000000

-- | A program's run under 'boundedProcess': how it exited, or nothing when
-- it was killed at the bound, and what it wrote.
data BoundedRun = BoundedRun
  { brExit :: !(Maybe ExitCode),
    brOutput :: !BS.ByteString
  }

-- | Run a program, its standard output and error in the file given, for at
-- most the microseconds given, its process made as the function given
-- says.  The wait for it runs in a thread of its
-- own and this one waits on that thread, since a wait in a foreign call
-- takes no exception, a timeout's among them, until the call returns.  At
-- the bound the program's process group, which it leads, is killed, so a
-- process it started goes with it, and the wait, which its reaping ends, is
-- waited for.
boundedProcess :: Int -> (Proc.CreateProcess -> Proc.CreateProcess) -> FilePath -> [String] -> FilePath -> IO BoundedRun
boundedProcess micros made program arguments outputPath = do
  exit <- withBinaryFile outputPath WriteMode $ \output -> do
    (_, _, _, process) <- Proc.createProcess (made (Proc.proc program arguments)) {Proc.std_in = Proc.NoStream, Proc.std_out = Proc.UseHandle output, Proc.std_err = Proc.UseHandle output, Proc.create_group = True}
    group <- Proc.getPid process
    exited <- newEmptyMVar
    _ <- forkIO (try (Proc.waitForProcess process) >>= putMVar exited)
    finished <- timeout micros (readMVar exited)
    for_ (maybe group (const Nothing) finished) $ \leader -> Proc.readProcessWithExitCode "/bin/kill" ["-KILL", "--", "-" ++ show leader] ""
    -- A killed program is reaped at once, so its wait ends.
    waited <- readMVar exited
    case waited of
      Left (failure :: SomeException) -> throwIO failure
      Right code -> pure (code <$ finished)
  BoundedRun exit <$> BS.readFile outputPath

-- | This process's descendants, on Linux, as @\/proc@ shows them: each
-- one's process ID, its parent's, its state, and the arguments it was
-- given, as given, none for one that has ended.  A process that ends while
-- it is read is left out.
descendantsOfThis :: IO [(Int, Int, Char, [FilePath])]
descendantsOfThis = do
  self <- fromIntegral <$> Proc.getCurrentPid
  entries <- Dir.listDirectory "/proc"
  rows <- catMaybes <$> traverse described (mapMaybe readMaybe entries)
  let from ancestor = concat [pid : from pid | (pid, parent, _, _) <- rows, parent == ancestor]
      ours = from self
  pure [row | row@(pid, _, _, _) <- rows, pid `elem` ours]
  where
    described :: Int -> IO (Maybe (Int, Int, Char, [FilePath]))
    described pid =
      either (\(_ :: IOException) -> Nothing) id <$> try (readEntry pid)
    readEntry pid = do
      stat <- BS.readFile ("/proc/" <> show pid <> "/stat")
      command <- BS.readFile ("/proc/" <> show pid <> "/cmdline")
      arguments <- traverse Spawn.bytesFilePath (BS.split 0 (fromMaybe command (BS.stripSuffix "\0" command)))
      -- The state and the parent follow the name, which ends at the
      -- stat's last parenthesis.
      pure $ case BS8.words (snd (BS8.breakEnd (== ')') stat)) of
        state : parent : _
          | Just (code, _) <- BS8.uncons state,
            Just parentId <- readMaybe (BS8.unpack parent) ->
              Just (pid, parentId, code, arguments)
        _ -> Nothing

-- | Run an action with this process the reaper of the orphans of its
-- descendants, on Linux: a process a build leaves behind, a @pasta@ its
-- helper did not end, or one whose helper was killed and the process the
-- helper kept for it, stays among this process's descendants, where the
-- action looks for it, and one that has ended stays unreaped, as where
-- nothing reaps orphans.  Afterwards every child of this process that it
-- did not have before the action, which, once the action has waited for
-- the processes it started, is an orphan it adopted, is killed and
-- reaped, each given 'processWaitMicros' to end.  Elsewhere the action runs
-- as it is.
adoptingOrphans :: IO a -> IO a
adoptingOrphans action
  | SI.os /= "linux" = action
  | otherwise = do
      before <- children
      bracket_ (reaper 1) (reaper 0 *> (endAdopted before =<< children)) action
  where
    children = do
      self <- fromIntegral <$> Proc.getCurrentPid
      ours <- descendantsOfThis
      pure [pid | (pid, parent, _, _) <- ours, parent == self]
    reaper on = do
      made <- c_novaTestSetSubreaper on
      when (made /= 0) (throwErrno "nova_test_set_subreaper")
    -- Each is a child of this process until this reaps it, so its process
    -- ID names no other process meanwhile.
    endAdopted before now =
      for_ (filter (`notElem` before) now) $ \pid -> do
        _ <- Proc.readProcessWithExitCode "/bin/kill" ["-KILL", show pid] ""
        waitUntilWithin processWaitMicros (isJust <$> reapEnded pid)

-- | Reap a child of this process that has ended: how it ended, its exit
-- code ('Right') or the signal that killed it ('Left'), or nothing while
-- it runs.  A process that is not a child of this one is an error.
reapEnded :: Int -> IO (Maybe (Either Int Int))
reapEnded pid =
  alloca $ \code -> alloca $ \signalNumber -> do
    reaped <- c_novaTestReapEnded (fromIntegral pid) code signalNumber
    case compare reaped 0 of
      LT -> throwErrno "nova_test_reap_ended"
      EQ -> pure Nothing
      GT -> do
        killedBy <- peek signalNumber
        exited <- peek code
        pure (Just (if killedBy /= 0 then Left (fromIntegral killedBy) else Right (fromIntegral exited)))

foreign import ccall unsafe "nova_test_set_subreaper"
  c_novaTestSetSubreaper :: CInt -> IO CInt

foreign import ccall unsafe "nova_test_reap_ended"
  c_novaTestReapEnded :: CInt -> Ptr CInt -> Ptr CInt -> IO CInt

-- | 'boundedProcess', which runs @pasta@ on its own and bounds the
-- builds @pasta@ connects, kills a program that outlasts its bound, with
-- the processes it started, rather than wait on it.  POSIX only, since it
-- kills a process group.
testBoundedProcessIO :: IO [Bool]
testBoundedProcessIO = do
  putStrLn "builder/bounded-process"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  POSIX only"
    else do
      tmpBase <- getTemporaryDirectory
      let outputPath = tmpBase </> "nova-nix-test-bounded-process.log"
      sequence
        [ runTestM "a program that outlasts its bound is killed, with the process it started, and reaped at once" $ do
            started <- getMonotonicTime
            ran <- boundedProcess 1000000 id "/bin/sh" ["-c", "/bin/sleep 1000 & echo $!; wait"] outputPath
            ended <- getMonotonicTime
            let sleeper = takeWhile isDigit (BS8.unpack (brOutput ran))
                alive = (\(code, _, _) -> code == ExitSuccess) <$> Proc.readProcessWithExitCode "/bin/kill" ["-0", sleeper] ""
            gone <- waitUntilWithin processWaitMicros (not <$> alive)
            pure $
              assertEqual "killed" Nothing (brExit ran)
                `andThen` assertEqual "its child's process ID" True (not (null sleeper))
                `andThen` assertEqual "ended within a few seconds of its bound" True (ended - started < 5)
                `andThen` assertEqual "its child ended" True gone,
          runTestM "a program that ends within its bound gives its exit and what it wrote" $ do
            ran <- boundedProcess 10000000 id "/bin/sh" ["-c", "echo said; exit 3"] outputPath
            pure (assertEqual "exit" (Just (ExitFailure 3)) (brExit ran) `andThen` assertEqual "output" "said\n" (brOutput ran))
        ]

-- | How long a build that @pasta@ connects is given before it fails as
-- hung: more than the helper gives @pasta@ to configure the build's
-- interface, so that a @pasta@ that never does fails the build in the
-- helper's words first.
pastaBuildMicros :: Int
pastaBuildMicros = 150000000

-- | What a fixed-output build that @pasta@ connects reaches, each build in
-- a store of its own beneath the directory given, built as the
-- configuration given for its store says, which sandboxes it under
-- @pasta-path@ and lets it run the host's @\/usr\/bin\/python3@
-- ('withHostPython'): not an abstract socket a host process listens on, as
-- a build that is not fixed-output does not, nor does a host process reach
-- one the build listens on, but a host process listening on the host's
-- address, through @pasta@, and the resolver @pasta@ forwards to, which its
-- @\/etc\/resolv.conf@ names.  Its @pasta@ ends with it, with it stopped
-- past its timeout, and on its own with its sandbox helper where that is
-- killed, which the check shows only where @pasta@ exits rather than being
-- killed, and is skipped, saying so, otherwise.  The checks run as the
-- reaper of their descendants' orphans ('adoptingOrphans'), so a @pasta@ a
-- build leaves running stays among this process's descendants, where they
-- look for one, and the process a killed helper kept for @pasta@ stays
-- unreaped.
pastaChecks :: FilePath -> (StoreDir -> BuildConfig) -> IO [Bool]
pastaChecks root configFor =
  adoptingOrphans $
    (++)
      <$> sequence
        [ runTestM "with pasta-path a fixed-output builder cannot connect to an abstract socket a host process listens on, as one that is not fixed-output cannot" $
            listeningOn socketName $ do
              reachable <- hostPython (connectTo socketName)
              fixedOutput <- writtenBy "a fixed-output build that connects to the host's abstract socket" (fixedOutputDrv 'a' (python (connectTo socketName) <> " > $out") refused)
              inputAddressed <- writtenBy "an input-addressed build that connects to the host's abstract socket" (mkTestBuildDrv "/bin/sh" (outAt 'b') (python (connectTo socketName) <> " > $out"))
              pure $
                assertEqual "the host's own connection" "0\n" (BS8.pack reachable)
                  `andThen` assertEqual "fixed-output" (Right refused) fixedOutput
                  `andThen` assertEqual "not fixed-output" (Right refused) inputAddressed,
          runTestM "with pasta-path a host process cannot connect to an abstract socket a fixed-output builder listens on" $
            inStore $ \store logHandle -> do
              let buildDir = buildDirFor (stDir store) (outAt 'c') </> "build"
                  drv = fixedOutputDrv 'c' (python listenInBuild) "listened\n"
                  listening = buildDir </> "listening"
              withAsync (boundedBuild "a fixed-output build that listens on an abstract socket" (buildDerivation (configFor (stDir store)) (buildLogTo logHandle store) drv testDrvPath)) $ \build -> do
                -- A build that fails ends without its builder listening, and
                -- takes its build directory with it, so the wait stops then
                -- and the build's own failure is what the check reports.
                _ <- waitUntilWithin pastaBuildMicros ((||) <$> Dir.doesFileExist listening <*> (isJust <$> poll build))
                listened <- Dir.doesFileExist listening
                reached <- if listened then hostPython (connectTo builderSocketName) else pure "the builder never listened"
                when listened (BS.writeFile (buildDir </> "release") "")
                result <- wait build
                pure $
                  assertEqual "build" (Just (BuildSuccess (outAt 'c'))) result
                    `andThen` assertEqual "the builder listened" True listened
                    `andThen` assertEqual "the host's connection" (BS8.unpack refused) reached,
          runTestM "with pasta-path a fixed-output builder reaches a host process listening on the host's address" $ do
            address <- hostPython "import socket\ns = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)\ns.connect((\"192.0.2.1\", 9))\nprint(s.getsockname()[0])"
            Proc.withCreateProcess (Proc.proc interpreter ["-c", T.unpack serve]) {Proc.std_out = Proc.CreatePipe} $ \_ output _ _ ->
              case output of
                Nothing -> pure (Fail "the server has no output")
                Just announced -> do
                  port <- BS8.hGetLine announced
                  let fetch = "import os, socket\nc = socket.create_connection((\"" <> T.strip (T.pack address) <> "\", " <> bytesText port <> "), 30)\nopen(os.environ[\"out\"], \"wb\").write(c.makefile(\"rb\").readline())"
                  fetched <- writtenBy "a fixed-output build that reaches a server on the host's address" (fixedOutputDrv 'd' (python fetch) served)
                  pure (assertEqual "fetched" (Right served) fetched),
          runTestM "with pasta-path a fixed-output build ends within a few seconds of its builder, leaves no pasta running, and notes nothing of pasta's" $ do
            (written, logged, seconds) <- builtIn "a fixed-output build that writes its output and ends" (fixedOutputDrv 'g' "echo ended > $out" "ended\n")
            left <- runningPastas
            pure $
              assertEqual "built" (Right "ended\n") written
                `andThen` assertEqual ("ended within a few seconds, in " <> T.pack (show seconds)) True (seconds < 5)
                `andThen` assertEqual "pastas left running" [] left
                `andThen` assertEqual "the helper's notes of pasta's" [] (filter ("nova-nix-sandbox: pasta, " `T.isInfixOf`) (T.lines logged)),
          runTestM "with pasta-path a fixed-output build stopped past its timeout ends its pasta, leaves none running, and notes nothing of pasta's" $ do
            (written, logged, seconds) <- builtInWith (\config -> config {bcTimeouts = BuildTimeouts 2 0}) "a fixed-output build stopped past its timeout" (fixedOutputDrv 'i' "while :; do /bin/busybox sleep 1; done" "never\n")
            left <- runningPastas
            pure $
              assertEqual ("stopped for its timeout: " <> either id bytesText written) True (either ("timed out after 2 seconds" `T.isInfixOf`) (const False) written)
                `andThen` assertEqual ("ended within a few seconds of its timeout, in " <> T.pack (show seconds)) True (seconds < 7)
                `andThen` assertEqual "pastas left running" [] left
                `andThen` assertEqual "the helper's notes of pasta's" [] (filter ("nova-nix-sandbox: pasta, " `T.isInfixOf`) (T.lines logged)),
          runTestM "with pasta-path a fixed-output build's resolv.conf names the gateways pasta forwards DNS from, in place of the host's nameservers" $ do
            hostConf <- either (\(_ :: IOException) -> Nothing) Just <$> try (BS.readFile "/etc/resolv.conf")
            ipv6 <- Dir.doesFileExist "/proc/net/if_inet6"
            let expected = maybe "none\n" (Sandbox.pastaResolvConf (if ipv6 then Sandbox.HostIpv6Found else Sandbox.HostIpv6Missing)) hostConf
            seen <- writtenBy "a fixed-output build that reads its resolv.conf" (fixedOutputDrv 'f' "if [ -e /etc/resolv.conf ]; then /bin/busybox cat /etc/resolv.conf > $out; else echo none > $out; fi" expected)
            pure (assertEqual "resolv.conf" (Right expected) seen)
        ]
      <*> killedHelperCheck
  where
    interpreter = "/usr/bin/python3"
    python script = T.pack interpreter <> " -c '" <> script <> "'"
    hostPython script = Proc.readProcess interpreter ["-c", T.unpack script] ""
    outAt letter = StorePath (T.replicate 32 (T.singleton letter)) "pasta"
    fixedOutputDrv letter script expected = mkFixedOutputDrv "/bin/sh" (outAt letter) script "sha256" (maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" expected))
    -- Run a check in a store of its own, given a handle for its build
    -- logs, which are added to a check that fails, since what the helper
    -- notes of pasta's steps is there.
    inStore check = either absurd id <$> inStoreOr (\store logHandle -> Right <$> check store logHandle)
    -- The same for a check that answers a result, or why it cannot tell
    -- ('Left').
    inStoreOr check =
      bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
        bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore $ \store -> do
          let logPath = root </> "build.log"
          outcome <- withBinaryFile logPath WriteMode (check store)
          logged <- BS.readFile logPath
          pure $ case outcome of
            Right (Fail reason) -> Right (Fail (reason <> "; the build log: " <> TE.decodeUtf8Lenient logged))
            told -> told
    -- A build whose sandbox helper is killed.  Its pasta has ended on its
    -- own only where it exited, once the process the helper kept for it,
    -- left unreaped, had ended: a pasta a signal killed, as the build
    -- user's processes are killed after a build under root, or as pasta's
    -- death signal kills it where no AppArmor profile refuses the helper
    -- that, leaves that unknown, and the check is skipped, saying so.
    killedHelperCheck = do
      outcome <- try (inStoreOr killedHelper)
      case outcome of
        Left (failure :: SomeException)
          | Just (_ :: SomeAsyncException) <- fromException failure -> throwIO failure
          | otherwise -> (: []) <$> runTest killedHelperName (Fail ("uncaught exception: " <> T.pack (show failure)))
        Right (Left reason) -> [] <$ putStrLn ("  SKIP  " ++ T.unpack killedHelperName ++ ": inconclusive: " ++ T.unpack reason)
        Right (Right result) -> (: []) <$> runTest killedHelperName result
    killedHelperName = "with pasta-path a fixed-output build whose sandbox helper is killed leaves no pasta running: pasta ends on its own once the process the helper kept for it has ended, though nothing reaps that process"
    killedHelper store logHandle = do
      let buildDir = buildDirFor (stDir store) (outAt 'h') </> "build"
          running = buildDir </> "running"
          drv = fixedOutputDrv 'h' ": > /build/running; while :; do /bin/busybox sleep 1; done" "never\n"
      self <- fromIntegral <$> Proc.getCurrentPid
      pastaName <- pastaProgramName
      withAsync (boundedBuild "a fixed-output build whose sandbox helper is killed" (buildDerivation (configFor (stDir store)) (buildLogTo logHandle store) drv testDrvPath)) $ \build -> do
        _ <- waitUntilWithin pastaBuildMicros ((||) <$> Dir.doesFileExist running <*> (isJust <$> poll build))
        started <- Dir.doesFileExist running
        -- The builder runs once pasta has configured its interface.  The
        -- helper runs the helper's program from a parent that does not, and
        -- the process it keeps for pasta, forked from it, runs no other.
        ours <- descendantsOfThis
        let runs name (_, _, _, program : _) = Just (takeFileName program) == name
            runs _ _ = False
            helpers = [pid | row@(pid, _, _, _) <- ours, runs helper row]
            killed = [pid | row@(pid, parent, _, _) <- ours, runs helper row, parent `notElem` helpers]
            holders = [pid | row@(pid, parent, _, _) <- ours, runs helper row, parent `elem` helpers]
            pastas = [pid | row@(pid, _, state, _) <- ours, state /= 'Z', runs pastaName row]
        for_ killed $ \pid -> Proc.readProcessWithExitCode "/bin/kill" ["-KILL", show pid] ""
        result <- wait build
        -- A process that is ending shows no arguments a moment before it can
        -- be reaped, so what is waited for is its state.
        gone <- waitUntilWithin pastaQuitMicros ((\rows -> null [pid | (pid, _, state, _) <- rows, pid `elem` pastas, state /= 'Z']) <$> descendantsOfThis)
        left <- runningPastas
        after <- descendantsOfThis
        -- pasta is this process's child once its helper has died.
        ends <- traverse reapEnded pastas
        let unreaped = [pid | (pid, parent, 'Z', _) <- after, parent == self, pid `elem` holders]
            checked =
              assertEqual "the builder ran" True started
                `andThen` assertEqual "pastas running with the builder" 1 (length pastas)
                `andThen` assertEqual "helpers killed" 1 (length killed)
                `andThen` assertEqual "processes the helper kept for pasta" 1 (length holders)
                `andThen` assertEqual "the build failed" True (case result of Just (BuildFailure _ _) -> True; _ -> False)
                `andThen` assertEqual ("pastas left running " <> T.pack (show (pastaQuitMicros `div` 1000000)) <> " seconds after their helper was killed") ([], True) (left, gone)
                `andThen` assertEqual "the process the helper kept for pasta, ended and left unreaped as a child of this process" holders unreaped
        pure $ case (checked, ends) of
          (Fail reason, _) -> Right (Fail reason)
          (Pass, [Just (Right 0)]) -> Right Pass
          (Pass, [Just (Left signalNumber)]) -> Left ("pasta was killed by signal " <> T.pack (show signalNumber) <> ", so whether it ended on its own is not known")
          (Pass, other) -> Right (Fail ("pasta did not exit 0 on its own: " <> T.pack (show other)))
    -- A build in a store of its own, given 'pastaBuildMicros' to end
    -- ('boundedBuild'): what its builder wrote to its output, or why the
    -- build failed, with its build log; its build log; and the seconds it
    -- took.
    builtIn = builtInWith id
    -- The same, built as the configuration given for its store, adjusted
    -- by the function given, says.
    builtInWith adjust label drv =
      bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
        bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore $ \store -> do
          let logPath = root </> "build.log"
          started <- getMonotonicTime
          result <- withBinaryFile logPath WriteMode $ \logHandle -> boundedBuild label (buildDerivation (adjust (configFor (stDir store))) (buildLogTo logHandle store) drv testDrvPath)
          ended <- getMonotonicTime
          logged <- TE.decodeUtf8Lenient <$> BS.readFile logPath
          written <- case result of
            Just (BuildSuccess path) -> Right <$> BS.readFile (storePathToFilePath (stDir store) path)
            Just (BuildFailure msg _) -> pure (Left (bytesText msg <> "; the build log: " <> logged))
            Nothing -> pure (Left ("the build did not end within " <> T.pack (show (pastaBuildMicros `div` 1000000)) <> " seconds; the build log: " <> logged))
          pure (written, logged, ended - started)
    -- What a builder writes to its output, or why its build failed, with
    -- its build log ('builtIn').
    writtenBy label drv = (\(written, _, _) -> written) <$> builtIn label drv
    -- The pastas among this process's descendants that have not ended,
    -- each as its command line.
    runningPastas = do
      ours <- descendantsOfThis
      pastaName <- pastaProgramName
      pure [unwords command | (_, _, state, command@(program : _)) <- ours, state /= 'Z', Just (takeFileName program) == pastaName]
    -- Run a build for at most 'pastaBuildMicros', saying at once which it
    -- is, so a run that stops says which build it stopped in.  The build
    -- runs in a thread of its own and this one waits on that thread, since
    -- a build that waits in a foreign call takes no timeout until the call
    -- returns.  At the bound the sandbox helpers and the pastas this process
    -- started are killed, which ends the build: the builder and the process
    -- the helper keeps for pasta die with the helper, and pasta ends once
    -- that process has gone.  The thread is then waited for to its end.
    boundedBuild label build = do
      putStrLn ("  building " ++ label) *> hFlush stdout
      done <- newEmptyMVar
      _ <- forkIO (try build >>= putMVar done)
      finished <- timeout pastaBuildMicros (readMVar done)
      outcome <- maybe (killSandboxProcesses *> readMVar done) pure finished
      case outcome of
        Left (failure :: SomeException) -> throwIO failure
        Right result -> pure (result <$ finished)
    -- The sandbox helpers and pastas among this process's descendants
    -- that have not ended.
    killSandboxProcesses = do
      ours <- descendantsOfThis
      pastaName <- pastaProgramName
      let doomed = [pid | (pid, _, state, program : _) <- ours, state /= 'Z', Just (takeFileName program) `elem` [helper, pastaName]]
      for_ doomed $ \pid -> Proc.readProcessWithExitCode "/bin/kill" ["-KILL", show pid] ""
    -- The helper and pasta by their programs' names, which are what a
    -- build runs whether or not it resolves the paths configured.
    helper = takeFileName <$> Sandbox.scHelper (bcSandbox (configFor (StoreDir root)))
    pastaProgramName = fmap takeFileName <$> traverse Spawn.bytesFilePath (Sandbox.scPastaPath (bcSandbox (configFor (StoreDir root))))
    -- pasta checks every second whether the process it watches has ended.
    pastaQuitMicros = 10000000
    socketName = "nova-nix-test-pasta-host"
    builderSocketName = "nova-nix-test-pasta-builder"
    connectTo name = "import socket; print(socket.socket(socket.AF_UNIX).connect_ex(\"\\0" <> name <> "\"))"
    refused = case eCONNREFUSED of Errno number -> BS8.pack (show number <> "\n")
    -- The builder listens on its abstract socket until the host has tried
    -- it and released the build.
    listenInBuild = "import os, socket, time\ns = socket.socket(socket.AF_UNIX)\ns.bind(\"\\0" <> builderSocketName <> "\")\ns.listen()\nopen(\"/build/listening\", \"w\").close()\nwhile not os.path.exists(\"/build/release\"):\n  time.sleep(0.1)\nopen(os.environ[\"out\"], \"w\").write(\"listened\\n\")"
    served = "reached\n"
    -- A server on every address of the host's, which names its port and
    -- answers one connection.
    serve = "import socket\ns = socket.socket()\ns.bind((\"0.0.0.0\", 0))\ns.listen()\ns.settimeout(120)\nprint(s.getsockname()[1], flush=True)\nc, _ = s.accept()\nc.sendall(b\"reached\\n\")\nc.close()"
    -- Run an action while a host process listens on the socket, which it
    -- does until its standard input ends.
    listeningOn name action =
      Proc.withCreateProcess (Proc.proc interpreter ["-c", T.unpack (listen name)]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe} $ \_ output _ _ ->
        case output of
          Nothing -> pure (Fail "the listener has no output")
          Just ready -> do
            line <- BS8.hGetLine ready
            if line == "listening" then action else pure (Fail ("the listener said " <> bytesText line))
    listen name = "import socket, sys\ns = socket.socket(socket.AF_UNIX)\ns.bind(\"\\0" <> name <> "\")\ns.listen()\nprint(\"listening\", flush=True)\nsys.stdin.read()"

testLinuxSandboxBody :: FilePath -> FilePath -> IO [Bool]
testLinuxSandboxBody helper busybox = do
  tmpBase <- getTemporaryDirectory
  busyboxBytes <- Spawn.filePathBytes busybox
  submounted <- lookupEnv sandboxSubmountVar
  foreignFile <- lookupEnv foreignFileVar
  searchOnly <- lookupEnv searchOnlyDirVar
  let root = tmpBase </> "nova-nix-test-sandbox-linux"
      storeRoot = root </> "store"
      outside = root </> "outside"
      sandbox = linuxSandboxConfig helper busyboxBytes
      outputAt letter = StorePath (T.replicate 31 "s" <> T.singleton letter) "sandboxed"
      drvFor letter = mkTestBuildDrv "/bin/sh" (outputAt letter)
      configFor store = (defaultBuildConfig (stDir store)) {bcSandbox = sandbox}
      outputFile store letter = storePathToFilePath (stDir store) (outputAt letter)
      withSandboxStore = bracket (openStore testLogger (StoreDir storeRoot)) closeStore
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True outside >> BS.writeFile (outside </> "secret") "host secret\n")
    (forceRemoveIfExists root)
    ( sequence $
        [ runTestM "a sandboxed build runs as uid 1000 and gid 100, on host localhost, as PID 1, in /build, with upstream's HOME" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor '1' "echo \"$(/bin/busybox id -u) $(/bin/busybox id -g) $(/bin/busybox hostname) $$ $(/bin/busybox pwd) $NIX_BUILD_TOP $TMPDIR $HOME\" > $out") testDrvPath
              case result of
                BuildSuccess _ -> assertEqual "seen" "1000 100 localhost 1 /build /build /build /homeless-shelter\n" <$> BS.readFile (outputFile store '1')
                BuildFailure msg _ -> pure (Fail (bytesText msg)),
          -- A shell run with a script and no operand names itself, in $0,
          -- by the first argument it was started with.
          runTestM "a sandboxed builder's first argument is its program's base name" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor 'y' "echo \"$0\" > $out") testDrvPath
              case result of
                BuildSuccess _ -> assertEqual "its first argument" "sh\n" <$> BS.readFile (outputFile store 'y')
                BuildFailure msg _ -> pure (Fail (bytesText msg)),
          runTestM "a sandboxed build cannot read a host path outside its inputs, which an unsandboxed one can" $
            withSandboxStore $ \store -> do
              let script = "/bin/busybox cat " <> T.pack (outside </> "secret") <> " > $out 2>/dev/null || echo refused > $out"
              sandboxed <- buildDerivation (configFor store) store (drvFor '2' script) testDrvPath
              sandboxedSaw <- BS.readFile (outputFile store '2')
              unsandboxed <- buildDerivation ((configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}}) store (drvFor '3' script) testDrvPath
              unsandboxedSaw <- BS.readFile (outputFile store '3')
              pure $
                assertEqual "sandboxed" (BuildSuccess (outputAt '2')) sandboxed
                  `andThen` assertEqual "what the sandboxed build read" "refused\n" sandboxedSaw
                  `andThen` assertEqual "unsandboxed" (BuildSuccess (outputAt '3')) unsandboxed
                  `andThen` assertEqual "what the unsandboxed build read" "host secret\n" unsandboxedSaw,
          runTestM "the helper runs with no environment, so its loader reads no variable a derivation sets, which reach the builder" $
            withSandboxStore $ \store -> do
              helperBytes <- Spawn.filePathBytes helper
              let logPath = root </> "loader.log"
                  helperLine = helperBytes <> "\0run\0"
                  -- The builder waits for a file in its own directory, so
                  -- nothing it does writes to the log: a child it saw
                  -- killed, its shell would report there.
                  release = buildDirFor (stDir store) (outputAt 'b') </> "build" </> "release"
                  base = drvFor 'b' "while [ ! -e /build/release ]; do /bin/busybox sleep 1; done; echo \"$LD_DEBUG $LD_PRELOAD\" > $out"
                  drv = base {drvEnv = Map.union (Map.fromList [("LD_DEBUG", "libs"), ("LD_PRELOAD", "/nonexistent-nova-nix-preload.so")]) (drvEnv base)}
              (result, environs) <- withBinaryFile logPath WriteMode $ \logHandle ->
                withAsync (buildDerivation (configFor store) (buildLogTo logHandle store) drv testDrvPath) $ \build -> do
                  _ <- waitForProcesses helperLine (not . null)
                  helpers <- processesWith helperLine
                  -- Read while the helper runs, then let the build go on.
                  environs <- traverse (\pid -> BS.readFile ("/proc" </> pid </> "environ")) helpers
                  BS.writeFile release ""
                  (,environs) <$> timeout processWaitMicros (wait build)
              logged <- BS.readFile logPath
              case result of
                Nothing -> pure (Fail "the build did not finish once it was released")
                Just (BuildSuccess _) -> do
                  given <- BS.readFile (outputFile store 'b')
                  pure $
                    assertEqual "the helper's environment" [""] environs
                      `andThen` assertEqual "the loader's output in the log" "" logged
                      `andThen` assertEqual "what the builder was given" "libs /nonexistent-nova-nix-preload.so\n" given
                Just (BuildFailure msg _) -> pure (Fail (bytesText msg <> "; log: " <> TE.decodeUtf8Lenient logged)),
          runTestM "a NUL in a derivation's variable ends the entry its builder gets, and the bytes after it bind nothing" $
            withSandboxStore $ \store -> do
              outsideBytes <- Spawn.filePathBytes outside
              -- The shape of a bind of the outside directory at /escape, as
              -- tokens that end at a NUL would read it.
              let smuggled = "kept\0bind\0/escape\0" <> outsideBytes <> "\0-"
                  base = drvFor 'k' "/bin/busybox cat /escape/secret > $out 2>/dev/null || echo \"refused $smuggled\" > $out"
                  drv = base {drvEnv = Map.insert "smuggled" smuggled (drvEnv base)}
              result <- buildDerivation (configFor store) store drv testDrvPath
              case result of
                BuildSuccess _ -> assertEqual "what the builder saw" "refused kept\n" <$> BS.readFile (outputFile store 'k')
                BuildFailure msg _ -> pure (Fail (bytesText msg)),
          runTestM "a sandboxed builder that opens its build directory to everyone leaves the directory around it closed" $
            withSandboxStore $ \store -> do
              let marker = "987648"
                  sleepLine = "sleep\0" <> TE.encodeUtf8 marker
                  outer = buildDirFor (stDir store) (outputAt 'l')
                  script = "/bin/busybox chmod 0755 /build; /bin/busybox sleep " <> marker <> "; echo ran > $out"
              withAsync (buildDerivation (configFor store) store (drvFor 'l' script) testDrvPath) $ \build -> do
                appeared <- waitForProcesses sleepLine (not . null)
                outerMode <- fmap nsPermissions <$> nodeStatus outer
                innerMode <- fmap nsPermissions <$> nodeStatus (outer </> "build")
                sleeps <- processesWith sleepLine
                for_ sleeps $ \pid -> Proc.readProcessWithExitCode "kill" ["-TERM", pid] ""
                finished <- timeout processWaitMicros (wait build)
                pure $
                  assertEqual "started" True appeared
                    `andThen` assertEqual "the build directory" (Just 0o700) outerMode
                    `andThen` assertEqual "the directory the builder sees" (Just 0o755) innerMode
                    `andThen` assertEqual "build" (Just (BuildSuccess (outputAt 'l'))) finished,
          runTestM "a sandboxed output others could write is refused in the chroot, before it reaches the store" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor 'm' "/bin/busybox mkdir $out; /bin/busybox chmod 0777 $out") testDrvPath
              let outPath = outputFile store 'm'
                  inChroot = (Spawn.chrootDirFor (buildDirFor (stDir store) (outputAt 'm')) </> "root") <> outPath
              left <- Dir.doesPathExist outPath
              pure $
                assertEqual "result" (failedText ("suspicious ownership or permission on '" <> T.pack inChroot <> "' for output 'out'; rejecting this build output") 1) result
                  `andThen` assertEqual "in the store" False left,
          runTestM "a sandboxed directory output keeps its hard links through its move into the store" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor 'n' "/bin/busybox mkdir $out; echo linked > $out/a; /bin/busybox ln $out/a $out/b") testDrvPath
              (_, links, _) <- Proc.readProcessWithExitCode "stat" ["-c", "%h", outputFile store 'n' </> "a"] ""
              pure (assertEqual "build" (BuildSuccess (outputAt 'n')) result `andThen` assertEqual "links" "2\n" links),
          runTestM "a sandboxed output that is a link to a sibling output is an output, though the sibling is still in the chroot" $
            withSandboxStore $ \store -> do
              let base = drvFor 'p' "/bin/busybox mkdir $out; /bin/busybox ln -s $out $dev"
                  devPath = StorePath (T.replicate 31 "s" <> "q") "sandboxed-dev"
                  drv = base {drvOutputs = drvOutputs base ++ [DerivationOutput "dev" devPath "" ""]}
              result <- buildDerivation (configFor store) store drv testDrvPath
              target <- Dir.getSymbolicLinkTarget (storePathToFilePath (stDir store) devPath)
              pure (assertEqual "build" (BuildSuccess (outputAt 'p')) result `andThen` assertEqual "dev" (outputFile store 'p') target),
          runTestM "a sandboxed check reads its rebuild in the chroot, and refuses one others could write there" $
            withSandboxStore $ \store -> do
              let markerDir = root </> "check-marker"
              createDirectoryIfMissing True markerDir
              BS.writeFile (markerDir </> "check") ""
              markerBytes <- Spawn.filePathBytes markerDir
              let drv = drvFor 'r' "/bin/busybox mkdir $out; if [ -e /marker/check ]; then /bin/busybox chmod 0777 $out; fi"
                  checking = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/marker" markerBytes Sandbox.RequiredPath]}
                  chrootRoot = Spawn.chrootDirFor (buildDirFor (stDir store) (outputAt 'r')) </> "root"
              built <- buildDerivation (configFor store) store drv testDrvPath
              checked <- checkNamed (configFor store) {bcSandbox = checking} store drv testDrvPath ("out" :| [])
              let reason = either failedReport (const "the check passed") checked
              pure $
                assertEqual "build" (BuildSuccess (outputAt 'r')) built
                  `andThen` assertEqual ("refused in the chroot: " <> reason) True (T.pack chrootRoot `T.isInfixOf` reason && "suspicious ownership or permission" `T.isInfixOf` reason),
          -- Upstream keeps the build directory and names the one inside
          -- it that the sandbox shows at /build; the chroot goes either
          -- way.
          runTestM "a sandboxed build that fails under keep-failed keeps its build directory, what the builder left in /build inside it" $
            withSandboxStore $ \store -> do
              let outer = buildDirFor (stDir store) (outputAt 'e')
              result <- buildDerivation (configFor store) {bcFailedBuilds = KeepFailed} store (drvFor 'e' "echo left > /build/left; exit 1") testDrvPath
              left <- BS.readFile (outer </> "build" </> "left")
              chrootLeft <- Dir.doesPathExist (Spawn.chrootDirFor outer)
              pure $
                assertEqual "build" (failedText (exitedMessage testDrvPath 1 [outputAt 'e']) 1) result
                  `andThen` assertEqual "left" "left\n" left
                  `andThen` assertEqual "the chroot" False chrootLeft,
          -- The rebuild leaves the chroot by a rename of a canonical, so
          -- read-only, directory into the store.
          runTestM "a sandboxed check under keep-failed moves a rebuild that differs out of the chroot to PATH.check" $
            withSandboxStore $ \store -> do
              let writing word = drvFor 'o' ("/bin/busybox mkdir $out; echo " <> word <> " > $out/value")
                  kept = outputFile store 'o' <> ".check"
              built <- buildDerivation (configFor store) store (writing "first") testDrvPath
              checked <- checkNamed (configFor store) {bcFailedBuilds = KeepFailed} store (writing "second") testDrvPath ("out" :| [])
              keptValue <- BS.readFile (kept </> "value")
              ownerWrite <- fmap ((.&. 0o200) . nsPermissions) <$> nodeStatus kept
              pure $
                assertEqual "build" (BuildSuccess (outputAt 'o')) built
                  `andThen` assertEqual "check" (Right (Realise.OutputDiffers (outputAt 'o') Realise.RebuildKept)) checked
                  `andThen` assertEqual "the kept rebuild" "second\n" keptValue
                  `andThen` assertEqual "its owner's write bit, cleared as the rebuild was made canonical" (Just 0) ownerWrite,
          runTestM "a sandbox path whose target crosses a link in the chroot is refused, and nothing outside the chroot is made" $
            withSandboxStore $ \store -> do
              let linkSource = root </> "escape-link"
                  escaped = root </> "escape-target"
              createDirectoryIfMissing True escaped
              Dir.removePathForcibly linkSource
              Dir.createDirectoryLink escaped linkSource
              linkBytes <- Spawn.filePathBytes linkSource
              hostBytes <- Spawn.filePathBytes outside
              let crossing = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/escape" linkBytes Sandbox.RequiredPath, Sandbox.SandboxPath "/escape/inner" hostBytes Sandbox.RequiredPath]}
              result <- buildDerivation ((configFor store) {bcSandbox = crossing}) store (drvFor 's' "echo ran > $out") testDrvPath
              made <- Dir.doesPathExist (escaped </> "inner")
              let refused = case result of
                    BuildFailure msg _ -> "Too many levels of symbolic links" `T.isInfixOf` bytesText msg
                    BuildSuccess _ -> False
              pure (assertEqual ("refused: " <> T.pack (show result)) True refused `andThen` assertEqual "made outside the chroot" False made),
          runTestM "an output's extended attributes, which a build may set with filter-syscalls off, are removed as it is made canonical" $
            withSandboxStore $ \store -> do
              let unsandboxed = (configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}, bcSyscallFilter = SyscallsUnfiltered}
                  script = "mkdir $out && echo x > $out/f && /usr/bin/python3 -c 'import os, sys; os.setxattr(sys.argv[1], \"user.nova-nix-test\", b\"1\")' $out/f"
              result <- buildDerivation unsandboxed store (drvFor 'v' script) testDrvPath
              (_, listed, _) <- Proc.readProcessWithExitCode "/usr/bin/python3" ["-c", "import os, sys; print(os.listxattr(sys.argv[1]))", outputFile store 'v' </> "f"] ""
              pure (assertEqual "build" (BuildSuccess (outputAt 'v')) result `andThen` assertEqual "attributes" "[]\n" listed),
          runTestM "a sandboxed builder gains no privileges through exec, where the process that started it could" $
            withSandboxStore $ \store -> do
              own <- filter ("NoNewPrivs:" `BS.isPrefixOf`) . BS8.lines <$> BS.readFile "/proc/self/status"
              result <- buildDerivation (configFor store) store (drvFor 'f' "/bin/busybox grep NoNewPrivs: /proc/self/status > $out") testDrvPath
              case result of
                BuildSuccess _ -> do
                  seen <- BS.readFile (outputFile store 'f')
                  pure (assertEqual "this process" ["NoNewPrivs:\t0"] own `andThen` assertEqual "the builder" "NoNewPrivs:\t1\n" seen)
                BuildFailure msg _ -> pure (Fail (bytesText msg)),
          runTestM "a sandboxed build does not inherit the session keyring of the process that starts it, which an unsandboxed one does" $
            -- A keyring belongs to an OS thread's credentials, so the key is
            -- planted, and both builds started, on a bound thread of the
            -- test's own.
            flip withAsyncBound wait $
              withSandboxStore $ \store -> do
                serial <- withCString keyDescription c_nova_test_plant_possessed_key
                if serial < 0
                  then (\(Errno number) -> Fail ("planting the key: errno " <> T.pack (show number))) <$> getErrno
                  else do
                    let unsandboxed = (configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}}
                        holdsKey = BS.isInfixOf (BS8.pack keyDescription)
                    sandboxedResult <- buildDerivation (configFor store) store (drvFor 'h' "/bin/busybox cat /proc/keys > $out") testDrvPath
                    unsandboxedResult <- buildDerivation unsandboxed store (drvFor 'i' (T.pack busybox <> " cat /proc/keys > $out")) testDrvPath
                    sandboxedKeys <- BS.readFile (outputFile store 'h')
                    unsandboxedKeys <- BS.readFile (outputFile store 'i')
                    pure $
                      assertEqual "sandboxed build" (BuildSuccess (outputAt 'h')) sandboxedResult
                        `andThen` assertEqual "unsandboxed build" (BuildSuccess (outputAt 'i')) unsandboxedResult
                        `andThen` assertEqual "the unsandboxed build sees the key" True (holdsKey unsandboxedKeys)
                        `andThen` assertEqual "the sandboxed build sees the key" False (holdsKey sandboxedKeys),
          runTestM "a helper started with SIGCHLD ignored still waits for its builder and relays its exit" $
            withSandboxStore $ \store -> do
              helperBytes <- Spawn.filePathBytes helper
              let wrapper = root </> "ignoring-sigchld"
              -- trap '' sets SIGCHLD ignored, which exec keeps.
              BS.writeFile wrapper ("#!/bin/sh\ntrap '' CHLD\nexec '" <> helperBytes <> "' \"$@\"\n")
              Dir.getPermissions wrapper >>= Dir.setPermissions wrapper . Dir.setOwnerExecutable True
              let ignoring = sandbox {Sandbox.scHelper = Just wrapper}
              result <- timeout processWaitMicros (buildDerivation (configFor store) {bcSandbox = ignoring} store (drvFor 'g' "echo ran > $out") testDrvPath)
              pure (assertEqual "build" (Just (BuildSuccess (outputAt 'g'))) result),
          runTestM "a sandboxed build cannot change a host file a sandbox-paths entry binds" $
            withSandboxStore $ \store -> do
              ownedBytes <- Spawn.filePathBytes (outside </> "owned")
              BS.writeFile (outside </> "owned") "the user's\n"
              let bound = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/owned" ownedBytes Sandbox.RequiredPath]}
              result <- buildDerivation ((configFor store) {bcSandbox = bound}) store (drvFor 'c' "echo changed > /owned 2>/dev/null; echo ran > $out") testDrvPath
              contents <- BS.readFile (outside </> "owned")
              pure (assertEqual "build" (BuildSuccess (outputAt 'c')) result `andThen` assertEqual "the host file" "the user's\n" contents),
          runTestM "a sandboxed build cannot write a host path outside its outputs and build directory" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor '4' ("echo escaped > " <> T.pack (outside </> "escaped") <> "; echo ran > $out")) testDrvPath
              escaped <- Dir.doesPathExist (outside </> "escaped")
              pure (assertEqual "build" (BuildSuccess (outputAt '4')) result `andThen` assertEqual "escaped" False escaped),
          runTestM "an input a sandboxed builder tries to make writable and change keeps its bytes and mode" $
            withSandboxStore $ \store -> do
              dep <- buildDerivation (configFor store) store (drvFor '5' "/bin/busybox mkdir $out; echo original > $out/file") testDrvPath
              case dep of
                BuildFailure msg _ -> pure (Fail ("dependency: " <> bytesText msg))
                BuildSuccess depPath -> do
                  let depFile = storePathToFilePath (stDir store) depPath </> "file"
                  modeBefore <- fmap nsPermissions <$> nodeStatus depFile
                  let script = "/bin/busybox chmod u+w " <> T.pack depFile <> " 2>/dev/null; echo changed >> " <> T.pack depFile <> " 2>/dev/null; echo ran > $out"
                  result <- buildDerivation (configFor store) store ((drvFor '6' script) {drvInputSrcs = [depPath]}) testDrvPath
                  contents <- BS.readFile depFile
                  modeAfter <- fmap nsPermissions <$> nodeStatus depFile
                  pure $
                    assertEqual "build" (BuildSuccess (outputAt '6')) result
                      `andThen` assertEqual "contents" "original\n" contents
                      `andThen` assertEqual "mode" modeBefore modeAfter,
          runTestM "a sandboxed build that is not fixed-output reaches no host server, and a fixed-output one does" $
            withHttpServer (\_ _ -> Send (httpResponse "200 OK" "payload")) $ \base requests _ ->
              withSandboxStore $ \store -> do
                private <- buildDerivation (configFor store) store (drvFor '7' ("/bin/busybox wget -q -O - " <> base <> "/private > $out 2>/dev/null || echo unreachable > $out")) testDrvPath
                privateSeen <- BS.readFile (outputFile store '7')
                beforeFixed <- requests
                let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "payload")
                    fixedPath = StorePath (T.replicate 31 "s" <> "8") "fixed"
                fixed <- buildDerivation (configFor store) store (mkFixedOutputDrv "/bin/sh" fixedPath ("/bin/busybox wget -q -O $out " <> base <> "/fixed") "sha256" digest) testDrvPath
                afterFixed <- requests
                pure $
                  assertEqual "private build" (BuildSuccess (outputAt '7')) private
                    `andThen` assertEqual "private output" "unreachable\n" privateSeen
                    `andThen` assertEqual "requests from the private build" [] beforeFixed
                    `andThen` assertEqual "fixed build" (BuildSuccess fixedPath) fixed
                    `andThen` assertEqual "requests from the fixed build" ["/fixed"] afterFixed,
          runTestM "a setup step that fails is reported in upstream's words, with no activity started, and no chroot is left" $
            withSandboxStore $ \store -> do
              (logger, said) <- sayingLogger
              let missing = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/missing" "/nonexistent-nova-nix-test" Sandbox.RequiredPath]}
              result <- buildDerivation ((configFor store) {bcSandbox = missing}) store {stLogger = logger} (drvFor '9' "echo ran > $out") testDrvPath
              started <- (\reports -> [start | SaidStart _ start <- reports]) <$> said
              left <- Dir.doesPathExist (Spawn.chrootDirFor (buildDirFor (stDir store) (outputAt '9')))
              pure $
                assertEqual "result" (failedText "while setting up the build environment: getting attributes of path '/nonexistent-nova-nix-test': No such file or directory" 1) result
                  `andThen` assertEqual "activities" [] started
                  `andThen` assertEqual "chroot left" False left,
          -- The output's letter is this test's alone: the group shares a store, and a
          -- derivation whose outputs are all valid in it is adopted without running
          -- its builder.
          runTestM "a builder's program the sandbox cannot execute ends the build as a builder that exited 1 does, the error in the build log" $
            withSandboxStore $ \store -> do
              let missing = (drvFor 'x' "") {drvBuilder = "/nonexistent-nova-nix-test/builder", drvArgs = []}
              recorded <- buildRecording (configFor store) store missing
              pure (assertEqual "result and log" (failedText (exitedMessage testDrvPath 1 [outputAt 'x']) 1, [execFailureLine "/nonexistent-nova-nix-test/builder"]) recorded),
          runTestM "an interrupt returns once no process of the build, and neither its chroot nor its build directory, is left" $
            withSandboxStore $ \store -> do
              let marker = "987654"
                  -- The sleep's own command line, which only the sleep
                  -- has: the helper's holds the script, which spaces it.
                  sleepLine = "sleep\0" <> TE.encodeUtf8 marker
                  buildDir = buildDirFor (stDir store) (outputAt 'a')
              withAsync (buildDerivation (configFor store) store (drvFor 'a' (sleepingScript marker)) testDrvPath) $ \build -> do
                appeared <- waitForProcesses sleepLine (not . null)
                cancel build
                left <- processesWith sleepLine
                chrootLeft <- Dir.doesPathExist (Spawn.chrootDirFor buildDir)
                buildDirLeft <- Dir.doesPathExist buildDir
                pure $
                  assertEqual "started" True appeared
                    `andThen` assertEqual "processes left" [] left
                    `andThen` assertEqual "chroot left" False chrootLeft
                    `andThen` assertEqual "build directory left" False buildDirLeft,
          -- The builder ends by itself once its sleeps do, so a limit that
          -- is not kept fails the test rather than holding the suite.
          runTestM "a sandboxed builder silent past max-silent-time is killed, and its build fails as timed out once no process of the build, nor its chroot or build directory, is left" $
            withSandboxStore $ \store -> do
              let marker = "37"
                  sleepLine = "sleep\0" <> TE.encodeUtf8 marker
                  buildDir = buildDirFor (stDir store) (outputAt 'u')
                  script = "/bin/busybox sleep " <> marker <> " & /bin/busybox sleep " <> marker <> "; echo ran > $out"
              result <- buildDerivation (configFor store) {bcTimeouts = BuildTimeouts 0 1} store (drvFor 'u' script) testDrvPath
              left <- processesWith sleepLine
              chrootLeft <- Dir.doesPathExist (Spawn.chrootDirFor buildDir)
              buildDirLeft <- Dir.doesPathExist buildDir
              pure $
                assertEqual "result" (failedText "timed out after 1 seconds" 101) result
                  `andThen` assertEqual "processes left" [] left
                  `andThen` assertEqual "chroot left" False chrootLeft
                  `andThen` assertEqual "build directory left" False buildDirLeft,
          runTestM "killing the helper ends a build whose builder keeps its parent-death signal" $
            withSandboxStore $ \store -> do
              helperBytes <- Spawn.filePathBytes helper
              let marker = "987653"
                  sleepLine = "sleep\0" <> TE.encodeUtf8 marker
              withAsync (buildDerivation (configFor store) store (drvFor 'd' (sleepingScript marker)) testDrvPath) $ \build -> do
                appeared <- waitForProcesses sleepLine (not . null)
                helpers <- processesWith (helperBytes <> "\0run\0")
                for_ helpers $ \pid -> Proc.readProcessWithExitCode "kill" ["-KILL", pid] ""
                ended <- waitCatch build
                gone <- waitForProcesses sleepLine null
                pure $
                  assertEqual "started" True appeared
                    `andThen` assertEqual "helpers found" 1 (length helpers)
                    `andThen` assertEqual "the build failed" True (either (const False) (\case BuildFailure _ _ -> True; BuildSuccess _ -> False) ended)
                    `andThen` assertEqual "the build's processes gone" True gone,
          runTestM "killing the helper ends a build whose builder cleared its parent-death signal, and leaves neither its chroot nor its build directory" $
            withSandboxStore $ \store -> do
              helperBytes <- Spawn.filePathBytes helper
              let marker = "987651"
                  sleepLine = "sleep\0" <> TE.encodeUtf8 marker
                  buildDir = buildDirFor (stDir store) (outputAt '8')
                  -- The host's Python makes the call, which busybox has no
                  -- program for, and becomes the sleep only once the kernel
                  -- has taken it, so a sleep that runs shows it did.
                  script = "exec /usr/bin/python3 -c '" <> clearThenSleep marker <> "'"
              withAsync (buildDerivation ((configFor store) {bcSandbox = withHostPython sandbox}) store (drvFor '8' script) testDrvPath) $ \build ->
                ( do
                    appeared <- waitForProcesses sleepLine (not . null)
                    helpers <- processesWith (helperBytes <> "\0run\0")
                    for_ helpers $ \pid -> Proc.readProcessWithExitCode "kill" ["-KILL", pid] ""
                    ended <- timeout processWaitMicros (waitCatch build)
                    left <- processesWith sleepLine
                    chrootLeft <- Dir.doesPathExist (Spawn.chrootDirFor buildDir)
                    buildDirLeft <- Dir.doesPathExist buildDir
                    pure $
                      assertEqual "started" True appeared
                        `andThen` assertEqual "helpers found" 1 (length helpers)
                        `andThen` assertEqual "the build ended, failed" (Just True) (either (const False) (\case BuildFailure _ _ -> True; BuildSuccess _ -> False) <$> ended)
                        `andThen` assertEqual "processes left" [] left
                        `andThen` assertEqual "chroot left" False chrootLeft
                        `andThen` assertEqual "build directory left" False buildDirLeft
                )
                  -- A builder the kill of the helper did not end would hold
                  -- the build, and this test's end, for its whole sleep.
                  `finally` (processesWith sleepLine >>= traverse_ (\pid -> Proc.readProcessWithExitCode "kill" ["-KILL", pid] "")),
          runTestM "a sandboxed build ends as its builder did" $
            withSandboxStore $ \store -> do
              result <- buildDerivation (configFor store) store (drvFor 'q' "exit 7") testDrvPath
              pure $ case result of
                BuildFailure _ code -> assertEqual "exit" 7 code
                BuildSuccess _ -> Fail "a builder that exits 7 built",
          runTestM "killing nova-nix ends the build, whose helper sees its lifeline close" $ do
            self <- getExecutablePath
            let marker = "987652"
                sleepLine = "sleep\0" <> TE.encodeUtf8 marker
            Proc.withCreateProcess (Proc.proc self [sandboxBuildChildFlag, helper, busybox, root </> "child-store", T.unpack marker]) $ \_ _ _ child -> do
              appeared <- waitForProcesses sleepLine (not . null)
              childPid <- Proc.getPid child
              for_ childPid $ \pid -> Proc.readProcessWithExitCode "kill" ["-KILL", show pid] ""
              _ <- Proc.waitForProcess child
              gone <- waitForProcesses sleepLine null
              pure (assertEqual "started" True appeared `andThen` assertEqual "the build's processes gone" True gone)
        ]
          ++ [ runTestM "a sandboxed build cannot write through a mount beneath a host path a sandbox-paths entry binds" $
                 withSandboxStore $ \store -> do
                   dirBytes <- Spawn.filePathBytes dir
                   let bound = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/bound" dirBytes Sandbox.RequiredPath]}
                       beneath = dir </> "inner" </> "file"
                   before <- BS.readFile beneath
                   result <- buildDerivation ((configFor store) {bcSandbox = bound}) store (drvFor 'j' "echo changed > /bound/inner/file 2>/dev/null; echo ran > $out") testDrvPath
                   after <- BS.readFile beneath
                   pure (assertEqual "build" (BuildSuccess (outputAt 'j')) result `andThen` assertEqual "the file beneath the mount" before after)
             | Just dir <- [submounted]
             ]
          ++ [ runTestM "a sandbox path is bound beneath an earlier bind of a directory its user may search but not read" $
                 withSandboxStore $ \store -> do
                   searchBytes <- Spawn.filePathBytes searchable
                   hostBytes <- Spawn.filePathBytes outside
                   let beneath = sandbox {Sandbox.scPaths = Sandbox.scPaths sandbox ++ [Sandbox.SandboxPath "/searchable" searchBytes Sandbox.RequiredPath, Sandbox.SandboxPath "/searchable/inner" hostBytes Sandbox.RequiredPath]}
                   result <- buildDerivation ((configFor store) {bcSandbox = beneath}) store (drvFor 'w' "/bin/busybox cat /searchable/inner/secret > $out") testDrvPath
                   case result of
                     BuildSuccess _ -> assertEqual "what the builder read" "host secret\n" <$> BS.readFile (outputFile store 'w')
                     BuildFailure msg _ -> pure (Fail (bytesText msg))
             | Just searchable <- [searchOnly]
             ]
          ++ [ runTestM "an output holding a node another user owns is refused before it is made canonical" $
                 withSandboxStore $ \store -> do
                   let unsandboxed = (configFor store) {bcSandbox = sandbox {Sandbox.scMode = Sandbox.SandboxDisabled}}
                       outPath = outputFile store 't'
                   result <- buildDerivation unsandboxed store (drvFor 't' ("mkdir $out && mv '" <> T.pack rootOwned <> "' $out/")) testDrvPath
                   pure (assertEqual "result" (failedText ("invalid ownership on file '" <> T.pack (outPath </> takeFileName rootOwned) <> "'") 1) result)
             | Just rootOwned <- [foreignFile]
             ]
    )
  where
    keyDescription = "nova-nix-test-keyring"
    -- PR_SET_PDEATHSIG is 1, and a signal of 0 clears it.
    clearThenSleep marker = "import ctypes, os, sys; ctypes.CDLL(None).prctl(1, 0) == 0 or sys.exit(1); os.execv(\"/bin/busybox\", [\"busybox\", \"sleep\", \"" <> marker <> "\"])"
    sleepingScript marker = "/bin/busybox sleep " <> marker <> " & /bin/busybox sleep " <> marker <> "; echo ran > $out"
    -- Whether, within the wait, the processes whose command line holds
    -- the marker came to satisfy the condition.
    waitForProcesses :: BS.ByteString -> ([FilePath] -> Bool) -> IO Bool
    waitForProcesses marker satisfied = waitUntil (satisfied <$> processesWith marker)
    processesWith marker = do
      pids <- filter (all isDigit) <$> Dir.listDirectory "/proc"
      fmap catMaybes . traverse (holds marker) $ pids
    holds marker pid = do
      line <- try (BS.readFile ("/proc" </> pid </> "cmdline")) :: IO (Either IOException BS.ByteString)
      pure $ case line of
        Right bytes | marker `BS.isInfixOf` bytes -> Just pid
        _ -> Nothing

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

-- | How long a test waits for a process it started, or one in a build's
-- PID namespace, to appear, to act or to be gone.
processWaitMicros :: Int
processWaitMicros = 10000000

-- | How often a wait for a condition checks it.
pollMicros :: Int
pollMicros = 100000

-- | Whether a condition came to hold within 'processWaitMicros', checked
-- every 'pollMicros'.
waitUntil :: IO Bool -> IO Bool
waitUntil = waitUntilWithin processWaitMicros

-- | Whether a condition came to hold within the given microseconds,
-- checked every 'pollMicros'.
waitUntilWithin :: Int -> IO Bool -> IO Bool
waitUntilWithin micros condition = go (micros `div` pollMicros)
  where
    go :: Int -> IO Bool
    go 0 = condition
    go remaining = do
      done <- condition
      if done then pure True else threadDelay pollMicros >> go (remaining - 1)

-- | How long a test waits for a build, or a process it starts, to get
-- going or to finish before taking it as never doing so: long enough for a
-- loaded CI runner.  A wait ends the moment what it waits for holds, so
-- the bound costs time only when a test fails.
startWaitMicros :: Int
startWaitMicros = 12 * processWaitMicros

-- | A shell command that waits, checking every 'pollMicros', for a path to
-- exist, for at most 'startWaitMicros'.
awaitPathScript :: T.Text -> T.Text
awaitPathScript path =
  T.concat
    [ "polls=0; while [ ! -e " <> path <> " ] && [ $polls -lt " <> T.pack (show (startWaitMicros `div` pollMicros)) <> " ]; ",
      "do /bin/sleep " <> T.pack (show (fromIntegral pollMicros / 1000000 :: Double)) <> "; polls=$((polls + 1)); done"
    ]

-- | The file a test's build makes in its directory once it runs.
buildStartedName :: FilePath
buildStartedName = "started"

-- | The shell command a test's build starts with, which says it runs
-- ('awaitStart').
startedScript :: T.Text
startedScript = ": > \"$NIX_BUILD_TOP/" <> T.pack buildStartedName <> "\"; "

-- | Whether a build said it runs, by making 'buildStartedName' in the
-- given directory, before the given check found it ended or
-- 'startWaitMicros' ran out.
awaitStart :: FilePath -> IO Bool -> IO Bool
awaitStart directory ended = go (startWaitMicros `div` pollMicros)
  where
    go :: Int -> IO Bool
    go remaining = do
      started <- Dir.doesFileExist (directory </> buildStartedName)
      over <- ended
      if started || over || remaining <= 0 then pure started else threadDelay pollMicros *> go (remaining - 1)

-- | Step 1 of the Windows-stdenv ladder: prove the Builder can run a
-- trivial derivation end-to-end natively - a recipe that writes to @$out@,
-- with the output landing in the store.  No stdenv, no dependencies: just
-- the raw build path (process spawn, output capture, addToStore),
-- exercised on the host platform (@cmd.exe@ on Windows, @\/bin\/sh@ elsewhere).
testTrivialBuildIO :: IO [Bool]
testTrivialBuildIO = do
  putStrLn "builder/trivial-native-build"
  withTempStore $ \store -> do
    let storeDir = stDir store
        outPath = StorePath (T.replicate 31 "0" <> "1") "trivial"
        (builder, args)
          | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo hi>%out%"])
          | otherwise = ("/bin/sh", ["-c", "echo hi > $out"])
        drv =
          Derivation
            { drvOutputs =
                [ DerivationOutput
                    { doName = "out",
                      doPath = outPath,
                      doHashAlgo = "",
                      doHash = ""
                    }
                ],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = builder,
              drvArgs = args,
              drvEnv = Map.empty
            }
    let config = defaultBuildConfig storeDir
    result <- buildDerivation config store drv testDrvPath
    case result of
      BuildSuccess sp -> do
        let outFile = storePathToFilePath storeDir sp
        landed <- Dir.doesFileExist outFile
        content <- if landed then TIO.readFile outFile else pure ""
        narInfo <- queryPathInfo (stDB store) sp
        let realNarHash = case narInfo of
              Just info ->
                piNarSize info > 0
                  && T.isPrefixOf "sha256:" (piNarHash info)
                  && T.any (/= '0') (T.drop 7 (piNarHash info))
              Nothing -> False
        sequence
          [ runTest "trivial build succeeds" Pass,
            runTest "trivial build output landed in store" $
              if landed then Pass else Fail ("missing output file: " <> T.pack outFile),
            runTest "trivial build actually ran the command" $
              if "hi" `T.isInfixOf` content
                then Pass
                else Fail ("unexpected output content: " <> T.pack (show content)),
            runTest "trivial build records a real NAR hash + size" $
              if realNarHash
                then Pass
                else Fail ("NAR hash/size not real: " <> T.pack (show narInfo)),
            -- Upstream marks an output it built ultimately trusted; one
            -- that is not fixed has no content address.
            runTest "trivial build's output is ultimately trusted, unsigned and with no content address" $
              assertEqual "trust" (Just (Ultimate, Set.empty, Nothing)) ((\info -> (piUltimate info, piSignatures info, piContentAddress info)) <$> narInfo)
          ]
      BuildFailure msg code ->
        sequence
          [ runTest "trivial build succeeds" $
              Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
          ]

-- | @JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE@ (winnt.h): the process library's
-- job ends its processes when its last handle closes.
killOnJobClose :: CULong
killOnJobClose = 0x2000

-- | @JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION@ (winnt.h): a process
-- of the job ends at an unhandled exception without Windows Error
-- Reporting.
dieOnUnhandledExceptionLimit :: CULong
dieOnUnhandledExceptionLimit = 0x400

-- | The flag that makes the test binary a builder that, once its standard
-- input ends, writes to @$out@ what reading its job's limits answered and
-- the limit flags read.
builderJobChildFlag :: String
builderJobChildFlag = "--builder-job-child"

-- | Read standard input to its end, then write the job's limits to
-- @$out@.
builderJobChild :: IO ()
builderJobChild = do
  _ <- BS.getContents
  out <- lookupEnv "out"
  alloca $ \flagsOut -> do
    code <- c_job_limits flagsOut
    flags <- peek flagsOut
    maybe exitFailure (\path -> BS.writeFile path (BS8.pack (unwords [show code, show flags]))) out

foreign import ccall unsafe "nova_test_job_limits"
  c_job_limits :: Ptr CULong -> IO CULong

-- | The flag that makes the test binary a builder that makes @$out@ and
-- starts a process of its own in its job, which holds none of the build
-- log, then ends at once, or with 'lingerWriting' after it writes a line
-- a tenth of a second for half a minute, or with 'lingerInheriting'
-- starts it inheriting the handles it may; or, with 'lingerVerb' after
-- it, that process.
lingeringChildFlag :: String
lingeringChildFlag = "--lingering-child"

-- | The word the process the lingering child starts is started with.
lingerVerb :: String
lingerVerb = "linger"

-- | The word that has the lingering child write before it ends.
lingerWriting :: String
lingerWriting = "writing"

-- | The word that has the lingering child start its process with every
-- handle it may inherit, once it has made its own standard output and
-- error ones that it may not.
lingerInheriting :: String
lingerInheriting = "inheriting"

-- | How long the process the lingering child starts waits before it
-- writes its marker, in seconds: 'lingerTimeout' and as long again, for
-- a loaded runner to end it.
lingerMarkerSeconds :: Int
lingerMarkerSeconds = 10

-- | The timeout the lingering child's builds run under, long enough for
-- a loaded runner to start the builder.
lingerTimeout :: Int64
lingerTimeout = 5

-- | The lingering child, given the file it writes the id of the process
-- it starts to and the one that process writes once 'lingerMarkerSeconds'
-- have passed, a minute before it ends.
lingeringChild :: [String] -> IO ()
lingeringChild = \case
  [verb, marker] | verb == lingerVerb -> do
    threadDelay (lingerMarkerSeconds * 1000000)
    BS.writeFile marker "late"
    threadDelay (60 * 1000000)
  idFile : marker : variant -> do
    out <- lookupEnv "out"
    self <- getExecutablePath
    maybe exitFailure (`BS.writeFile` "built") out
    -- Started with handles to inherit, a process would inherit this one's
    -- standard handles, the build log.  This one inherits the null device
    -- alone, or every handle it may but those, so the build log ends as
    -- this process does, which the build's success shows, as long as
    -- nova-nix's own ends of the log are no handles this one inherited.
    let quoted argument = "\"" <> argument <> "\""
        start
          | variant == [lingerInheriting] = c_start_inheriting
          | otherwise = c_start_holding_nothing
    lingering <- withCWString (unwords (map quoted [self, lingeringChildFlag, lingerVerb, marker])) $ \command ->
      alloca $ \pidOut -> do
        code <- start command pidOut
        if code == 0 then Just <$> peek pidOut else pure Nothing
    maybe exitFailure (BS.writeFile idFile . BS8.pack . show) lingering
    when (variant == [lingerWriting]) $
      replicateM_ 300 (BS8.putStrLn "tick" *> hFlush stdout *> threadDelay 100000)
  _ -> exitFailure

-- | Start a command line as a process that holds none of this process's
-- handles, its standard handles the null device, writing its id: 0, or
-- the Win32 error of the call that failed ("nn_test_sandbox_windows.c").
foreign import ccall unsafe "nova_test_start_holding_nothing"
  c_start_holding_nothing :: CWString -> Ptr CULong -> IO CULong

-- | Start a command line as a process that inherits every handle of this
-- process's it may, this process's standard output and error made ones it
-- may not first, its standard handles the null device, writing its id: 0,
-- or the Win32 error of the call that failed ("nn_test_sandbox_windows.c").
foreign import ccall unsafe "nova_test_start_inheriting"
  c_start_inheriting :: CWString -> Ptr CULong -> IO CULong

-- | Whether the process with the id given runs: 1 when it does, 0 when it
-- has ended or no process has the id, -1 when it cannot be told
-- ("nn_test_sandbox_windows.c").
foreign import ccall unsafe "nova_test_process_running"
  c_job_process_running :: CULong -> IO CInt

-- | A handle of the process with the id given, to wait on, or the Win32
-- error of opening it ("nn_test_sandbox_windows.c").
watchProcess :: CULong -> IO (Either CULong (Ptr ()))
watchProcess pid = alloca $ \processOut -> do
  code <- c_process_watch pid processOut
  if code == 0 then Right <$> peek processOut else pure (Left code)

foreign import ccall unsafe "nova_test_process_watch"
  c_process_watch :: CULong -> Ptr (Ptr ()) -> IO CULong

-- | Whether the process a handle names has exited: 1 when it has, 0 when
-- it has not, -1 when it cannot be told ("nn_test_sandbox_windows.c").
foreign import ccall unsafe "nova_test_process_exited"
  c_process_exited :: Ptr () -> IO CInt

foreign import ccall unsafe "nova_test_close_handle"
  c_close_test_handle :: Ptr () -> IO CULong

-- | The flag that makes the test binary hold 'heldHandleCount' handles and
-- 'heldMemoryBytes' of memory, then say @ready@ on its standard output and
-- wait a minute.
heldHandlesChildFlag :: String
heldHandlesChildFlag = "--held-handles-child"

-- | How many handles the child 'heldHandlesChildFlag' names holds: enough
-- that closing them as it exits takes it hundreds of milliseconds, and well
-- short of the sixteen million a process may hold.
heldHandleCount :: CULong
heldHandleCount = 4000000

-- | How much memory the child 'heldHandlesChildFlag' names commits and
-- writes each page of: enough that taking its address space down as it
-- exits takes it hundreds of milliseconds too, and within what a CI runner
-- holds.
heldMemoryBytes :: CSize
heldMemoryBytes = 1024 * 1024 * 1024

-- | Hold 'heldHandleCount' handles and 'heldMemoryBytes' of memory, say
-- @ready@, and wait to be ended.
heldHandlesChild :: IO ()
heldHandlesChild = do
  handles <- alloca $ \heldOut -> c_hold_handles heldHandleCount heldOut
  memory <- c_hold_memory heldMemoryBytes
  unless (handles == 0 && memory == 0) exitFailure
  BS8.putStrLn "ready" *> hFlush stdout
  threadDelay (60 * 1000000)

-- | The flag that makes the test binary start 'heldHandlesChildFlag''s
-- process, in its own job as any process it starts is, wait until it
-- holds its handles, write its id on its standard output, and exit.
heldHandlesParentFlag :: String
heldHandlesParentFlag = "--held-handles-parent"

-- | Start the process that holds handles, and leave it once it does.
heldHandlesParent :: IO ()
heldHandlesParent = do
  self <- getExecutablePath
  (_, fromChild, _, child) <- Proc.createProcess (Proc.proc self [heldHandlesChildFlag]) {Proc.std_out = Proc.CreatePipe}
  ready <- traverse BS8.hGetLine fromChild
  unless (ready == Just "ready") exitFailure
  Proc.getPid child >>= maybe exitFailure (\pid -> BS8.putStrLn (BS8.pack (show pid)) *> hFlush stdout)

-- | Have this process hold more handles, each a copy of one of an event,
-- writing how many it holds: 0, or the Win32 error of the call that failed
-- ("nn_test_sandbox_windows.c").
foreign import ccall safe "nova_test_hold_handles"
  c_hold_handles :: CULong -> Ptr CULong -> IO CULong

-- | Have this process commit memory, writing each page, which it never
-- frees: 0, or the Win32 error of the call that failed
-- ("nn_test_sandbox_windows.c").
foreign import ccall safe "nova_test_hold_memory"
  c_hold_memory :: CSize -> IO CULong

-- | Start ls on @\/dev\/fd@ as a builder whose kernel refuses close_range,
-- writing its listing to the file named, from a child of this process
-- that holds descriptors past its soft limit on open files: 1 once ls has
-- listed, 0 where there is nothing to test, -1 where it failed
-- ("close_range_refused.c").
foreign import ccall safe "nova_test_list_without_close_range"
  c_nova_test_list_without_close_range :: Ptr CChar -> IO CInt

-- | A derivation whose builder is this test binary, given its path, run as a
-- builder that writes its job's limits to @$out@ ('builderJobChild'), with
-- the output given.
jobLimitsDrv :: BS.ByteString -> StorePath -> Derivation
jobLimitsDrv self outPath =
  Derivation
    { drvOutputs = [DerivationOutput {doName = "out", doPath = outPath, doHashAlgo = "", doHash = ""}],
      drvInputDrvs = Map.empty,
      drvInputSrcs = [],
      drvPlatform = currentPlatform,
      drvBuilder = self,
      drvArgs = [BS8.pack builderJobChildFlag],
      drvEnv = Map.empty
    }

-- | The result code and the limit flags a builder that reads its job's
-- limits wrote ('builderJobChild'), or why what it wrote is no such pair.
jobLimitsOf :: BS.ByteString -> Either Text (CULong, CULong)
jobLimitsOf written = case BS8.words written of
  [code, flags]
    | Just readCode <- readMaybe (BS8.unpack code),
      Just readFlags <- readMaybe (BS8.unpack flags) ->
        Right (readCode, readFlags)
  other -> Left ("unreadable limits: " <> bytesText (BS8.unwords other))

-- | An unsandboxed Windows builder runs in a job that ends a process at an
-- unhandled exception, so Windows Error Reporting starts no WerFault.exe
-- in the build, and that still ends its processes when it closes.  The
-- builder reads the limits once its standard input ends, which the build
-- ends once the limit is set.
testBuilderJobIO :: IO [Bool]
testBuilderJobIO = do
  putStrLn "builder/job"
  if SI.os /= "mingw32"
    then do
      putStrLn "  SKIP  Windows only"
      pure []
    else withTempStore $ \store -> do
      self <- getExecutablePath >>= Spawn.filePathBytes
      let outPath = StorePath (T.replicate 31 "j" <> "1") "builder-job"
      result <- buildDerivation (defaultBuildConfig (stDir store)) store (jobLimitsDrv self outPath) testDrvPath
      written <- case result of
        BuildSuccess sp -> Right <$> BS.readFile (storePathToFilePath (stDir store) sp)
        BuildFailure msg code -> pure (Left ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
      let limits = written >>= jobLimitsOf
          held flag = (\(code, flags) -> (code, flags .&. flag == flag)) <$> limits
      sequence
        [ runTest "a builder's job has the limit that ends a process at an unhandled exception without the crash reporter" $
            assertEqual "read, and the limit held" (Right (0 :: CULong, True)) (held dieOnUnhandledExceptionLimit),
          runTest "a builder's job keeps the limit that ends its processes when it closes" $
            assertEqual "read, and the limit held" (Right (0 :: CULong, True)) (held killOnJobClose),
          -- The process the builder starts holds none of the log, so the
          -- log ends as the builder exits, and the job does not.  Upstream
          -- ends a build's leftover processes once its builder has ended,
          -- and the build is no worse for them.
          runTestM "a builder that leaves a process in its job holding none of its log builds, and the process is ended by the time the build returns" $
            lingered store 'l' [] (BuildSuccess (lingeredOut 'l')),
          -- A builder inherits no end of its log but its standard output
          -- and error, as upstream's does, so a process it starts with its
          -- handles inherited, those two left out, holds none of the log.
          runTestM "a builder that leaves a process in its job inheriting every handle of its own but its standard ones builds, and the process is ended by the time the build returns" $
            lingered store 'i' [lingerInheriting] (BuildSuccess (lingeredOut 'i')),
          -- Ending a job only starts its processes' end, and a build that
          -- returned before they had ended would take its outputs and its
          -- build directory away from under them.
          runTestM "a builder stopped for timeout while it writes is not taken for stopped until its job has no process left" $
            lingered store 'w' [lingerWriting] (failedText ("timed out after " <> T.pack (show lingerTimeout) <> " seconds") 101),
          -- A process leaves its job's count of processes while its exit
          -- is under way, and closes the handles it holds and gives back
          -- its memory before its own handle is signalled: the one the
          -- job's first process leaves holds millions of handles and a
          -- gibibyte written, so its exit goes on for hundreds of
          -- milliseconds whichever of those comes after the count is 0,
          -- while the first process's own handle, which the process
          -- library's wait ends on, was signalled long before.
          runTestM "the end of a builder's job returns only once each process of the job has exited, however long its exit takes" $ do
            program <- getExecutablePath
            Proc.withCreateProcess (Proc.proc program [heldHandlesParentFlag]) {Proc.std_out = Proc.CreatePipe, Proc.use_process_jobs = True} $ \_ fromParent _ parent -> do
              named <- traverse BS8.hGetLine fromParent
              -- The test's own handle of the process left, opened before
              -- the end, says it has exited, whatever has become of its ID.
              bracket (traverse (watchProcess . fromInteger) (named >>= readMaybe . BS8.unpack)) (traverse_ (traverse_ c_close_test_handle)) $ \watched -> do
                _ <- withJobEnd parent reapJob
                exited <- traverse (traverse c_process_exited) watched
                pure $
                  assertEqual "the process the first one left, opened" True (maybe False isRight watched)
                    `andThen` assertEqual "the process the first one left, exited as the end returned" (Just (Right 1)) exited
        ]
  where
    lingeredOut letter = StorePath (T.replicate 31 "j" <> T.singleton letter) "builder-job"
    -- A build of the lingering child under 'lingerTimeout', in a scratch
    -- directory of its own, with the result it is to have.
    lingered store letter variant expected = do
      tmpBase <- getTemporaryDirectory
      let scratch = tmpBase </> "nova-nix-test-builder-job"
          idFile = scratch </> "id"
          marker = scratch </> "late"
      bracket_ (forceRemoveIfExists scratch *> createDirectoryIfMissing True scratch) (forceRemoveIfExists scratch) $ do
        self <- getExecutablePath >>= Spawn.filePathBytes
        idBytes <- Spawn.filePathBytes idFile
        markerBytes <- Spawn.filePathBytes marker
        let lingering =
              Derivation
                { drvOutputs = [DerivationOutput {doName = "out", doPath = lingeredOut letter, doHashAlgo = "", doHash = ""}],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = self,
                  drvArgs = [BS8.pack lingeringChildFlag, idBytes, markerBytes] <> map BS8.pack variant,
                  drvEnv = Map.empty
                }
        begun <- getMonotonicTime
        ended <- buildDerivation (defaultBuildConfig (stDir store)) {bcTimeouts = BuildTimeouts lingerTimeout 0} store lingering testDrvPath
        finished <- getMonotonicTime
        recorded <- Dir.doesFileExist idFile
        started <- if recorded then readMaybe . BS8.unpack <$> BS.readFile idFile else pure Nothing
        running <- traverse (c_job_process_running . fromInteger) started
        threadDelay ((lingerMarkerSeconds + 2) * 1000000)
        late <- Dir.doesPathExist marker
        pure $
          assertEqual "result" expected ended
            `andThen` assertEqual "ended before the process it left would have written its marker" True (finished - begun < fromIntegral lingerMarkerSeconds)
            `andThen` assertEqual "the process it left, ended as the build returned" (Just 0) running
            `andThen` assertEqual "what it left wrote after the build had returned" False late

-- | The flag that makes the test binary a builder that writes its process
-- id and its session's to @$out@.
sessionChildFlag :: String
sessionChildFlag = "--session-child"

-- | Write this process's id and its session's to @$out@.
sessionChild :: IO ()
sessionChild = do
  out <- lookupEnv "out"
  session <- processSession
  case (out, session) of
    (Just path, Just (pid, sid)) -> BS.writeFile path (BS8.pack (unwords [show pid, show sid]))
    _ -> exitFailure

-- | How long the process an interrupted build's builder starts waits
-- before it writes its marker, in seconds, well within
-- 'processWaitMicros'.
descendantDelaySeconds :: Int
descendantDelaySeconds = 2

-- | How an unsandboxed POSIX builder starts and ends, as upstream's child
-- does: with no core dumps where its hard limit allows none to be kept,
-- its base name as its first argument, in a session of its own, with no
-- descriptor of nova-nix's past its standard ones, a program that cannot
-- be executed reported in the build log, a step of its setup that failed
-- said in upstream's words, and with what it started ended once its log
-- ends or an interrupt comes.
testBuilderStartIO :: IO [Bool]
testBuilderStartIO = do
  putStrLn "builder/start"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else withTempStore $ \store -> withTestShell $ \shell -> do
      self <- getExecutablePath >>= Spawn.filePathBytes
      tmpBase <- getTemporaryDirectory
      let outAt letter = StorePath (T.replicate 31 "s" <> T.singleton letter) "start"
          build drv = buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath
          failed msg code = Fail ("build failed (exit " <> T.pack (show code) <> "): " <> msg)
          sessionDrv =
            Derivation
              { drvOutputs = [DerivationOutput {doName = "out", doPath = outAt '2', doHashAlgo = "", doHash = ""}],
                drvInputDrvs = Map.empty,
                drvInputSrcs = [],
                drvPlatform = currentPlatform,
                drvBuilder = self,
                drvArgs = [BS8.pack sessionChildFlag],
                drvEnv = Map.empty
              }
          markerDir = tmpBase </> "nova-nix-test-builder-start"
          marker = markerDir </> "late"
          pidFile = markerDir </> "descendant"
          -- The descendant's process id is written whole, through a
          -- rename, so a read finds all of it or nothing.
          descendantScript =
            T.concat
              [ startedScript,
                "(/bin/sleep " <> T.pack (show descendantDelaySeconds) <> "; echo late > \"" <> T.pack marker <> "\") & ",
                "echo $! > \"" <> T.pack pidFile <> ".new\" && /bin/mv \"" <> T.pack pidFile <> ".new\" \"" <> T.pack pidFile <> "\"; wait"
              ]
          alive pid = (\(code, _, _) -> code == ExitSuccess) <$> Proc.readProcessWithExitCode "/bin/kill" ["-0", pid] ""
          -- A script that starts a process that outlives the builder unless
          -- killed, and records its process id whole, through a rename.
          leaving = "/bin/sleep 100 >/dev/null 2>&1 & echo $! > \"" <> T.pack pidFile <> ".new\" && /bin/mv \"" <> T.pack pidFile <> ".new\" \"" <> T.pack pidFile <> "\"; "
          recordedDescendant = do
            recorded <- waitUntil (Dir.doesFileExist pidFile)
            if recorded then Just . BS8.unpack . BS8.strip <$> BS.readFile pidFile else pure Nothing
          inMarkerDir = bracket_ (forceRemoveIfExists markerDir *> createDirectoryIfMissing True markerDir) (forceRemoveIfExists markerDir)
          logFile = markerDir </> "build.log"
          descriptorListing = Proc.proc "/bin/ls" ["/dev/fd/"]
          -- What ls lists started with no descriptor past its standard
          -- ones but its own.
          listedAlone = (\(_, out, _) -> out) <$> Proc.readCreateProcessWithExitCode descriptorListing {Proc.close_fds = True} ""
      sequence
        [ runTestM "where the hard core limit is unlimited, a builder's soft limit is 0, whatever nova-nix's is" $ do
            raised <- withCoreDumpsAllowed (build (mkTestBuildDrv shell (outAt '1') "ulimit -c > $out"))
            case raised of
              Nothing -> Pass <$ putStrLn "  SKIP  the hard core limit is finite here, which a builder keeps its soft limit under, as upstream's does"
              Just (BuildSuccess sp) -> assertEqual "its limit" "0" . BS8.strip <$> BS.readFile (storePathToFilePath (stDir store) sp)
              Just (BuildFailure msg code) -> pure (failed (bytesText msg) code),
          runTestM "a builder leads a session of its own" $ do
            result <- build sessionDrv
            case result of
              BuildSuccess sp -> do
                written <- BS.readFile (storePathToFilePath (stDir store) sp)
                pure $ case BS8.words written of
                  [pid, sid] -> assertEqual "its process id, and its session's" pid sid
                  _ -> Fail ("unreadable: " <> bytesText written)
              BuildFailure msg code -> pure (failed (bytesText msg) code),
          runTestM "a builder's first argument is its program's base name" $ do
            -- The command after ps keeps the shell from executing ps in its
            -- own place.
            result <- build (mkTestBuildDrv shell (outAt '4') "/bin/ps -o args= -p $$ > $out; :")
            case result of
              BuildSuccess sp -> do
                written <- BS.readFile (storePathToFilePath (stDir store) sp)
                pure (assertEqual "its first argument" (Just (BS8.pack (takeFileName (T.unpack shell)))) (listToMaybe (BS8.words written)))
              BuildFailure msg code -> pure (failed (bytesText msg) code),
          -- The builder executes ls in its place, so what ls lists past its
          -- standard descriptors is its own, as it is for ls started with
          -- every other descriptor closed.
          runTestM "a builder holds no descriptor of nova-nix's past its standard ones, among them more than one listing names, numbered past the soft limit on open files" $ do
            alone <- listedAlone
            held <- withDescriptorsPastFileLimit $ \descriptors -> do
              (_, inherited, _) <- Proc.readCreateProcessWithExitCode descriptorListing ""
              result <- build (mkTestBuildDrv shell (outAt '8') "exec /bin/ls /dev/fd/ > $out")
              listed <- case result of
                BuildSuccess sp -> Right <$> BS.readFile (storePathToFilePath (stDir store) sp)
                BuildFailure msg code -> pure (Left (failed (bytesText msg) code))
              pure (descriptors, inherited, listed)
            case held of
              Nothing -> Pass <$ putStrLn "  SKIP  no descriptor can be held past the soft limit on open files here"
              Just (_, _, Left failure) -> pure failure
              Just (descriptors, inherited, Right listed) ->
                pure $
                  assertEqual "those a program started without closing them does not hold" [] (filter (`Set.notMember` Set.fromList (lines inherited)) (map show descriptors))
                    `andThen` assertEqual "the builder's descriptors" (BS8.pack alone) listed,
          -- Where the kernel refuses close_range, as before Linux 5.9 or
          -- under a container's filter, the child that starts a builder
          -- reads /proc/self/fd for the descriptors to close.  The test's
          -- child refuses itself the call and starts ls as a builder
          -- (close_range_refused.c).
          runTestM "on Linux, a builder whose kernel refuses close_range holds no descriptor past its standard ones, among them more than one read of /proc/self/fd names, numbered past the soft limit on open files" $
            if SI.os /= "linux"
              then Pass <$ putStrLn "  SKIP  Linux only"
              else inMarkerDir $ do
                alone <- listedAlone
                let listingFile = markerDir </> "listing"
                started <- withCString listingFile c_nova_test_list_without_close_range
                case started of
                  1 -> assertEqual "the builder's descriptors" (BS8.pack alone) <$> BS.readFile listingFile
                  0 -> Pass <$ putStrLn "  SKIP  this kernel takes no filter, or the hard limit on open files leaves no room for the descriptors"
                  _ -> pure (Fail "the test's child could not start ls as a builder with close_range refused"),
          -- Upstream's child writes the error as its logger lays an error
          -- out: a red @error:@ lead, and the program and the system's
          -- text in magenta.
          runTestM "a builder that cannot be executed fails with exit code 1, saying why as an error on the build log's last line" $
            inMarkerDir $ do
              let missing = markerDir </> "no-such-builder"
                  drv = (mkTestBuildDrv shell (outAt '5') "") {drvBuilder = BS8.pack missing, drvArgs = []}
              result <- withBinaryFile logFile WriteMode $ \logHandle -> buildDerivation (defaultBuildConfig (stDir store)) (buildLogTo logHandle store) drv testDrvPath
              logged <- BS8.lines <$> BS.readFile logFile
              (_, recorded) <- buildRecording (defaultBuildConfig (stDir store)) store drv
              pure $ case result of
                BuildFailure _ code ->
                  assertEqual "exit code" 1 code
                    `andThen` assertEqual "the log's last line" (Just (BS8.pack ("error: executing '" <> missing <> "': No such file or directory"))) (listToMaybe (reverse logged))
                    `andThen` assertEqual
                      "the line as the builder wrote it"
                      ["\ESC[31;1merror:\ESC[0m executing '\ESC[35;1m" <> BS8.pack missing <> "\ESC[0m': \ESC[35;1mNo such file or directory\ESC[0m"]
                      recorded
                BuildSuccess _ -> Fail "a builder that does not exist built",
          -- The shim answers with the step that failed, here the change
          -- into the builder's directory, which is made before the exec.
          runTestM "a builder whose directory is not there does not start, the step that failed said in upstream's words" $
            inMarkerDir $ do
              let absent = markerDir </> "no-such-directory"
              started <- runAsInvoker testLogger noTimeouts strictProtections (T.unpack shell) [] [] absent
              pure (assertEqual "the start" (Left ("while setting up the build environment: changing into \"" <> T.pack absent <> "\": No such file or directory")) started),
          runTestM "a build whose builder leaves a process running succeeds, and the process is ended" $
            inMarkerDir $ do
              result <- build (mkTestBuildDrv shell (outAt '6') (leaving <> "echo built > $out"))
              descendant <- recordedDescendant
              gone <- maybe (pure False) (\pid -> waitUntil (not <$> alive pid)) descendant
              pure $ case result of
                BuildSuccess _ -> assertEqual "the process it left, recorded and gone" True gone
                BuildFailure msg code -> failed (bytesText msg) code,
          runTestM "a builder that closes its log and runs on fails on SIGKILL" $ do
            result <- build (mkTestBuildDrv shell (outAt '7') "exec >/dev/null 2>&1; /bin/sleep 100")
            pure $ case result of
              BuildFailure _ code -> assertEqual "how it ended" (negate 9) code
              BuildSuccess _ -> Fail "a builder that ran on after closing its log built",
          runTestM "an interrupt ends what the builder started, before it can write its marker" $
            bracket_ (forceRemoveIfExists markerDir *> createDirectoryIfMissing True markerDir) (forceRemoveIfExists markerDir) $
              withAsync (build (mkTestBuildDrv shell (outAt '3') descendantScript)) $ \running -> do
                started <- awaitStart (buildDirFor (stDir store) (outAt '3')) (isJust <$> poll running)
                recorded <- waitUntil (Dir.doesFileExist pidFile)
                descendant <- if recorded then BS8.unpack . BS8.strip <$> BS.readFile pidFile else pure ""
                cancel running
                gone <- waitUntil (not <$> alive descendant)
                late <- Dir.doesFileExist marker
                pure $
                  assertEqual "started, and its descendant recorded" (True, True) (started, recorded)
                    `andThen` assertEqual "the descendant, gone" True gone
                    `andThen` assertEqual "its marker written" False late
        ]

-- | Where a build runs ("Nix.Builder.BuildDir"): in a directory under the
-- store's state directory, named by the first output, that the build
-- created itself, private to the user on POSIX, and removed when the
-- build ends, unless it failed under keep-failed and its builder is not a
-- builtin.  Builds of one derivation into two stores run in two
-- directories.
testBuildDirIO :: IO [Bool]
testBuildDirIO = withTestShell $ \shell -> do
  putStrLn "builder/build-dir"
  tmpBase <- getTemporaryDirectory
  let scratch label = tmpBase </> ("nova-nix-test-build-dir-" <> label)
      -- A fresh store, removed when the action ends, however it ends.
      inStore label action =
        bracket_ (forceRemoveIfExists (scratch label)) (forceRemoveIfExists (scratch label)) $
          bracket (openStore testLogger (StoreDir (scratch label))) closeStore action
      outSP = StorePath (T.replicate 31 "b" <> "d") "build-dir"
      -- Spelled out rather than taken from 'buildDirFor', so the test
      -- pins the location instead of echoing it.
      expectedDir store = unStoreDir (stDir store) </> metaDirName </> "builds" </> T.unpack (spHash outSP)
      -- Records where the builder ran, what its directory held when it
      -- started, and the directory's own line of a long listing.
      probe =
        mkTestBuildDrv shell outSP $
          T.unwords
            [ "mkdir \"$out\" &&",
              "printf '%s' \"$NIX_BUILD_TOP\" > \"$out/top\" &&",
              "ls -A . > \"$out/entries\" &&",
              "ls -ld . > \"$out/mode\""
            ]
      recorded store name = BS.readFile (storePathToFilePath (stDir store) outSP </> name)
      built result check = case result of
        BuildSuccess _ -> check
        BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
      -- msys reports a mode Windows does not have, so only POSIX checks it.
      privateOnPosix listing
        | SI.os == "mingw32" = Pass
        | otherwise = assertEqual "mode" "drwx------" (BS.take 10 listing)
      refused :: Text -> Either IOException () -> TestResult
      refused label outcome = case outcome of
        Left err
          | isAlreadyExistsError err -> Pass
          | otherwise -> Fail (label <> ": expected an already-exists error, got: " <> T.pack (show err))
        Right () -> Fail (label <> ": created a directory where one exists")
      keeping store = (defaultBuildConfig (stDir store)) {bcFailedBuilds = KeepFailed}
      -- Leaves a file where it works, then fails.
      failing = mkTestBuildDrv shell outSP "echo left > left; exit 1"
      leftIn dir = do
        present <- Dir.doesFileExist (dir </> "left")
        if present then Just <$> BS.readFile (dir </> "left") else pure Nothing
      modeOnPosix expected dir
        | SI.os == "mingw32" = pure Pass
        | otherwise = assertEqual "mode" (Just expected) . fmap nsPermissions <$> nodeStatus dir
      isFailure result = case result of
        BuildFailure _ _ -> True
        BuildSuccess _ -> False
  sequence
    [ -- Upstream keeps the directory and names it; the mode stays the
      -- build's, the builder having run as the user who asked.
      runTestM "a build that fails under keep-failed keeps its directory, with what its builder left there, mode 0700 on POSIX" $
        inStore "keep" $ \store -> do
          result <- buildDerivation (keeping store) store failing testDrvPath
          left <- leftIn (expectedDir store)
          mode <- modeOnPosix 0o700 (expectedDir store)
          pure (assertEqual "build" (failedText (exitedMessage testDrvPath 1 [outSP]) 1) result `andThen` assertEqual "left" (Just "left\n") left `andThen` mode),
      runTestM "a build that succeeds under keep-failed removes its directory" $
        inStore "keep-success" $ \store -> do
          result <- buildDerivation (keeping store) store probe testDrvPath
          built result (assertEqual "the directory after the build" False <$> Dir.doesPathExist (expectedDir store)),
      -- A builtin may hold privileged files, so upstream keeps nothing of
      -- one; a builder named builtin: that nova-nix has no builtin for,
      -- which it refuses, is one too.
      runTestM "a builtin's build that fails under keep-failed keeps nothing" $
        inStore "keep-builtin" $ \store -> do
          let named builder = failing {drvBuilder = builder, drvArgs = []}
          known <- buildDerivation (keeping store) store (named "builtin:buildenv") testDrvPath
          knownLeft <- Dir.doesPathExist (expectedDir store)
          unknown <- buildDerivation (keeping store) store (named "builtin:nova-nix-test-unknown") testDrvPath
          unknownLeft <- Dir.doesPathExist (expectedDir store)
          pure $
            assertEqual "the builtin failed" True (isFailure known)
              `andThen` assertEqual "its directory" False knownLeft
              `andThen` assertEqual "the unknown builtin failed" True (isFailure unknown)
              `andThen` assertEqual "its directory" False unknownLeft,
      -- The name is the derivation's, so the next build of it starts where
      -- the kept directory is.
      runTestM "a directory a failed build kept is removed by the next build of the derivation" $
        inStore "keep-next" $ \store -> do
          _ <- buildDerivation (keeping store) store failing testDrvPath
          kept <- leftIn (expectedDir store)
          result <- buildDerivation (defaultBuildConfig (stDir store)) store probe testDrvPath
          built result $ do
            entries <- recorded store "entries"
            pure (assertEqual "kept" (Just "left\n") kept `andThen` assertEqual "entries when the next builder started" "" entries),
      runTestM "a build runs in a directory under the store's state directory, removed when it ends" $
        inStore "location" $ \store -> do
          result <- buildDerivation (defaultBuildConfig (stDir store)) store probe testDrvPath
          built result $ do
            top <- recorded store "top"
            remains <- Dir.doesPathExist (expectedDir store)
            pure $
              assertEqual "NIX_BUILD_TOP" (BS8.pack (expectedDir store)) top
                `andThen` assertEqual "the directory after the build" False remains,
      -- What a killed build leaves: a directory of the default mode,
      -- holding a tree sealed read-only, as one copied out of the store
      -- is.  The build removes it and runs in a directory of its own.
      runTestM "a build removes what an interrupted build left and runs in a directory it made, mode 0700 on POSIX" $
        inStore "fresh" $ \store -> do
          let sealed = expectedDir store </> "sealed"
          createDirectoryIfMissing True sealed
          BS.writeFile (sealed </> "file") "stale"
          canonicalizeMetadata sealed
          result <- buildDerivation (defaultBuildConfig (stDir store)) store probe testDrvPath
          built result $ do
            entries <- recorded store "entries"
            listing <- recorded store "mode"
            pure (assertEqual "entries when the builder started" "" entries `andThen` privateOnPosix listing),
      -- The window between removing a leftover and creating the directory
      -- is where another writer could put one there first; the creation
      -- fails then rather than taking it over.  A dangling symlink is
      -- refused without the directory being made where it points.
      runTestM "a build directory is never created where something already answers to the name" $ do
        let dir = scratch "exclusive"
            occupied = dir </> "occupied"
            target = dir </> "elsewhere"
        bracket_ (forceRemoveIfExists dir) (forceRemoveIfExists dir) $ do
          createDirectoryIfMissing True occupied
          BS.writeFile (occupied </> "theirs") "theirs"
          overDirectory <- try (createBuildDir occupied)
          theirs <- BS.readFile (occupied </> "theirs")
          overLink <-
            if SI.os == "mingw32"
              then pure Pass
              else do
                Dir.createFileLink target (dir </> "link")
                outcome <- try (createBuildDir (dir </> "link"))
                followed <- Dir.doesPathExist target
                pure (refused "over a dangling symlink" outcome `andThen` assertEqual "the link's target" False followed)
          pure $
            refused "over a directory" overDirectory
              `andThen` assertEqual "the directory's contents" "theirs" theirs
              `andThen` overLink,
      runTestM "a private directory is made in the given one, under the prefix and a name each call has to itself, open to the user alone on POSIX" $ do
        let dir = scratch "private"
            calls = 4 :: Int
        bracket_ (forceRemoveIfExists dir) (forceRemoveIfExists dir) $ do
          createDirectoryIfMissing True dir
          made <- replicateM calls (createPrivateDirectory dir (NamePrefix "private-"))
          exist <- traverse Dir.doesDirectoryExist made
          modes <- traverse (modeOnPosix 0o700) made
          pure $
            assertEqual "the parent" [dir] (nub (map takeDirectory made))
              `andThen` assertEqual "the prefix" True (all (("private-" `isPrefixOf`) . takeFileName) made)
              `andThen` assertEqual "each name" calls (length (nub made))
              `andThen` assertEqual "each is there" True (and exist)
              `andThen` foldr andThen Pass modes,
      runTestM "builds of one derivation into two stores run in two directories" $
        inStore "store-a" $ \storeA ->
          inStore "store-b" $ \storeB -> do
            resultA <- buildDerivation (defaultBuildConfig (stDir storeA)) storeA probe testDrvPath
            resultB <- buildDerivation (defaultBuildConfig (stDir storeB)) storeB probe testDrvPath
            built resultA . built resultB $ do
              topA <- recorded storeA "top"
              topB <- recorded storeB "top"
              pure $
                assertEqual "store a's" (BS8.pack (expectedDir storeA)) topA
                  `andThen` assertEqual "store b's" (BS8.pack (expectedDir storeB)) topB
                  `andThen` assertEqual "one directory for both" False (topA == topB),
      -- The builder's output is where its log goes, so an empty log is a
      -- builder that never ran.
      runTestM "a derivation with no output fails before a build directory is made or its builder runs" $
        inStore "no-output" $ \store -> do
          let logPath = unStoreDir (stDir store) </> "build.log"
              drv = (mkTestBuildDrv shell outSP "echo ran") {drvOutputs = []}
          result <-
            withBinaryFile logPath WriteMode $ \logHandle ->
              buildDerivation (defaultBuildConfig (stDir store)) (buildLogTo logHandle store) drv testDrvPath
          logged <- BS.readFile logPath
          made <- Dir.doesPathExist (unStoreDir (stDir store) </> metaDirName </> "builds")
          pure $
            assertEqual "result" (failedText "no outputs defined" 1) result
              `andThen` assertEqual "the builder's log" "" logged
              `andThen` assertEqual "a directory for builds" False made,
      runTestM "a build directory holding a read-only tree is removed when the build ends" $
        inStore "read-only" $ \store -> do
          let drv = mkTestBuildDrv shell outSP "mkdir \"$out\" sealed && echo x > sealed/file && chmod 555 sealed"
          result <- buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath
          built result $ do
            remains <- Dir.doesPathExist (expectedDir store)
            pure (assertEqual "the directory after the build" False remains)
    ]

-- | A builder's standard output and standard error reach the build log
-- together, a line at a time, as upstream's do: one channel for both
-- (local-derivation-goal.cc and child.cc at 2.24.9) and upstream's line
-- discipline over it (@DerivationGoal::handleChildOutput@,
-- derivation-goal.cc).
testBuildLogIO :: IO [Bool]
testBuildLogIO = withTestShell $ \shell -> do
  putStrLn "builder/build-log"
  tmpBase <- getTemporaryDirectory
  let outPath = StorePath (T.replicate 31 "0" <> "2") "build-log"
      tmpStore = tmpBase </> "nova-nix-test-build-log-store"
      logFile = tmpBase </> "nova-nix-test-build-log.txt"
      daemonPidFile = tmpBase </> "nova-nix-test-build-log-daemon.pid"
      -- Build in a fresh store with the log a file opened in the given
      -- mode, and return the result with the file's bytes.
      buildLogged mode drv = do
        forceRemoveIfExists tmpStore
        BS.writeFile logFile ""
        ( do
            result <-
              bracket (openStore testLogger (StoreDir tmpStore)) closeStore $ \store ->
                withBinaryFile logFile mode $ \logHandle ->
                  buildDerivation (defaultBuildConfig (stDir store)) (buildLogTo logHandle store) drv testDrvPath
            logged <- BS.readFile logFile
            pure (result, logged)
          )
          `finally` (forceRemoveIfExists tmpStore *> Dir.removePathForcibly logFile)
      -- A build under a logger that prints the build log or does not, as a
      -- command line's does and a daemon's does not.
      buildNotPrinting display limit drv = do
        forceRemoveIfExists tmpStore
        let logger = (plainLogger (\_ _ -> pure ()) (const (pure ()))) {logBuildDisplay = display}
        bracket (openStore testLogger (StoreDir tmpStore)) closeStore (\store -> buildDerivation (defaultBuildConfig (stDir store)) {bcLogLines = limit} store {stLogger = logger} drv testDrvPath)
          `finally` forceRemoveIfExists tmpStore
      -- Whether or not the build waited for it.
      stopDaemon = do
        recorded <- Dir.doesFileExist daemonPidFile
        when recorded $ do
          pid <- BS.readFile daemonPidFile
          void (Proc.readProcessWithExitCode "kill" [BS8.unpack (BS8.strip pid)] "")
          Dir.removeFile daemonPidFile
      -- The host's own shell, so on Windows the lines come from a native
      -- program, which ends each one in CRLF.
      (nativeBuilder, nativeArgs)
        | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo one&echo two>&2&echo three&echo done>%out%"])
        | otherwise = ("/bin/sh", ["-c", "echo one; echo two >&2; echo three; echo done > $out"])
      nativeDrv = (mkTestBuildDrv shell outPath "") {drvBuilder = nativeBuilder, drvArgs = nativeArgs}
      failingDrv =
        mkTestBuildDrv
          shell
          outPath
          "printf 'out-line\\n'; printf 'err-line\\r\\n' >&2; printf '10%%\\r20%%\\n'; printf 'tail'; exit 3"
      -- Records the daemon's PID, so the test can stop it.
      daemonDrv =
        mkTestBuildDrv
          shell
          outPath
          ( "sleep "
              <> T.pack (show daemonLifetimeSeconds)
              <> " >/dev/null 2>&1 & echo $! > '"
              <> T.pack daemonPidFile
              <> "'; mkdir -p $out"
          )
      -- Colour, a tab, a screen clear and a bell.
      escapesDrv =
        mkTestBuildDrv
          shell
          outPath
          "printf 'a\\033[31mred\\033[0m\\tb\\033[2Jc\\a\\n'; mkdir -p $out"
  sequence
    [ runTest "a line feed ends a build-log line" $
        assertEqual "lines" ["one", "", "two"] (logLinesOf ["one\n\ntwo\n"]),
      runTest "a CRLF ends a build-log line without its CR" $
        assertEqual "lines" ["one", "two"] (logLinesOf ["one\r\ntwo\r\n"]),
      runTest "a carriage return redraws the build-log line from its start, and a line feed ends it where the cursor is" $
        assertEqual "lines" ["30%", "xy"] (logLinesOf ["10%\r20%\r30%\n", "abcdef\rxy\n"]),
      runTest "a carriage return's move waits for the byte after it, which may be in a later read" $
        assertEqual "lines" ["abc"] (logLinesOf ["abc\r", "\n"])
          `andThen` assertEqual "redrawn" ["X"] (logLinesOf ["abc\r", "X\n"])
          `andThen` assertEqual "twice" ["X"] (logLinesOf ["abc\r\rX\n"]),
      runTest "the unterminated last build-log line is cut at the cursor when output ends, and is a line even when the cursor is at its start" $
        assertEqual "redrawn" ["X"] (logLinesOf ["abc\rX"])
          `andThen` assertEqual "returned" ["abc"] (logLinesOf ["abc\r"])
          `andThen` assertEqual "returned twice" [""] (logLinesOf ["abc\r\r"]),
      runTest "an unterminated last build-log line is flushed when output ends" $
        assertEqual "lines" ["done now"] (logLinesOf ["done", " now"]),
      runTest "output ending in a bare carriage return adds no build-log line" $
        assertEqual "lines" [] (logLinesOf ["\r"]),
      runTest "what a builtin throws is written as upstream's error writes it: a red error: to start, later lines indented under it and each trimmed, and a NUL to end it" $
        assertEqual
          "output"
          [ "\ESC[31;1merror:\ESC[0m boom\n",
            "\ESC[31;1merror:\ESC[0m one\n       two\n\n       three\n",
            "\ESC[31;1merror:\ESC[0m a\n       b\n",
            "\ESC[31;1merror:\ESC[0m a\n",
            "\n"
          ]
          (map errorOutput ["boom", "one\ntwo\n\nthree  \n", "a \t\nb", "a\0b", " \n"]),
      -- A NUL ends the text where it stands, which the examples cover; a
      -- message of the law's has none.
      runTestM "an error's output holds the lines of its message, each trimmed, the first after the lead and the rest indented under it" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genErrorMessage $ \message ->
              decodeErrorOutput (errorOutput message) QC.=== Just (map trimmed (BS8.split '\n' (trimmed message)))
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "build-log lines are upstream's, however the output is split into reads" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genLogChunks $ \chunks ->
              map BS.unpack (logLinesOf chunks) QC.=== upstreamLogLines (concatMap BS.unpack chunks)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a terminal's build log keeps colour escapes and drops the rest" $
        assertEqual "line" "\ESC[1;31mred\ESC[0mx" (filterLogLine KeepColour "\ESC[1;31mred\ESC[0m\ESC[2J\ESC[Hx\ESC]0;t\a"),
      runTest "a build log that is not a terminal drops every escape" $
        assertEqual "line" "redx" (filterLogLine DropEscapes "\ESC[1;31mred\ESC[0m\ESC[2J\ESC[Hx\ESC]0;t\a"),
      runTest "an operating system command is dropped whole, ended by ESC and a backslash or by a bell, on a terminal and off one" $
        assertEqual
          "lines"
          (replicate 4 "alinkb")
          [ filterLogLine escapes ("a\ESC]8;;http://x" <> end <> "link\ESC]8;;" <> end <> "b")
          | escapes <- [KeepColour, DropEscapes],
            end <- ["\ESC\\", "\a"]
          ],
      runTest "an operating system command that nothing ends takes the rest of the text, its line feeds included" $
        assertEqual "message" "a" (filterLogLine DropEscapes "a\ESC]8;;http://x\nb\tc"),
      runTest "the ESC that ends an operating system command takes a backslash after it and no other byte" $
        assertEqual "lines" ["ab", "a[31mb", "a"] (map (filterLogLine KeepColour) ["a\ESC]0;t\ESC\\b", "a\ESC]0;t\ESC[31mb", "a\ESC]0;t\ESC"]),
      runTest "the bytes of an operating system command take no column" $
        assertEqual "line" ("a" <> BS8.replicate 7 ' ' <> "b") (filterLogLine DropEscapes "a\ESC]0;\tt\xe6\xbc\xa2\a\tb"),
      runTest "an escape sequence cut short is dropped as far as it goes" $
        assertEqual "lines" ["a", "a", "a\SOHb", "acb", "ab"] (map (filterLogLine KeepColour) ["a\ESC", "a\ESC[31", "a\ESC[31\SOHb", "a\ESCcb", "a\ESCMb"]),
      runTest "a tab stops where the columns of the characters before it put it: none for a control character or a combining mark, two for a wide character" $
        assertEqual
          "lines"
          [ "a\SOH" <> BS8.replicate 7 ' ' <> "b",
            "\DEL" <> BS8.replicate 8 ' ' <> "b",
            "e\xcc\x81" <> BS8.replicate 7 ' ' <> "b",
            "\xe2\x80\x8d" <> BS8.replicate 8 ' ' <> "b",
            "\xe6\xbc\xa2" <> BS8.replicate 6 ' ' <> "b",
            "\xf0\x9f\x91\xa9" <> BS8.replicate 6 ' ' <> "b",
            "\xc2\xa7" <> BS8.replicate 7 ' ' <> "b",
            "\xee\x80\x80" <> BS8.replicate 8 ' ' <> "b"
          ]
          ( map
              (filterLogLine DropEscapes . (<> "\tb"))
              ["a\SOH", "\DEL", "e\xcc\x81", "\xe2\x80\x8d", "\xe6\xbc\xa2", "\xf0\x9f\x91\xa9", "\xc2\xa7", "\xee\x80\x80"]
          ),
      runTest "bytes that are not a character's UTF-8 take the columns upstream gives them: as many as bytes for a sequence cut short or past U+10FFFF, one for a byte that starts none, an overlong sequence its character's" $
        assertEqual
          "lines"
          [ "\xe2\x82" <> BS8.replicate 6 ' ' <> "b",
            "\xe2" <> BS8.replicate 7 ' ' <> "b",
            "\xf4\x90\x80\x80" <> BS8.replicate 4 ' ' <> "b",
            "\x80" <> BS8.replicate 7 ' ' <> "b",
            "\xff" <> BS8.replicate 7 ' ' <> "b",
            "\xc0\x80" <> BS8.replicate 8 ' ' <> "b",
            "\xc1\x81" <> BS8.replicate 7 ' ' <> "b"
          ]
          ( map
              (filterLogLine DropEscapes . (<> "\tb"))
              ["\xe2\x82", "\xe2", "\xf4\x90\x80\x80", "\x80", "\xff", "\xc0\x80", "\xc1\x81"]
          ),
      runTest "a tab in a build-log line expands to the next tab stop, after an accented letter of one column" $
        assertEqual
          "line"
          ("a" <> BS8.replicate 7 ' ' <> "b" <> BS8.replicate 15 ' ' <> "c\xc3\xa9" <> BS8.replicate 6 ' ' <> "d")
          (filterLogLine DropEscapes "a\tb\t\tc\xc3\xa9\td"),
      runTest "a message's line feed takes no column, so a tab after it stops where it would after the line's own bytes" $
        assertEqual "message" ("ab\n" <> BS8.replicate 6 ' ' <> "c") (filterLogLine DropEscapes "ab\n\tc"),
      runTestM "build-log lines are filtered as upstream's logger filters them" $
        readWidthTables >>= \case
          Left unread -> pure (Fail unread)
          Right tables -> do
            result <-
              QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
                QC.forAll genEscapeFilter $ \escapes ->
                  QC.forAll (concat <$> QC.listOf genEscapeBytes) $ \bytes ->
                    BS.unpack (filterLogLine escapes (BS.pack bytes)) QC.=== upstreamFilterEscapes (headerColumns tables) escapes bytes
            pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTestM "a builder's escapes reach a build log that is not a terminal filtered" $ do
        (result, logged) <- buildLogged WriteMode escapesDrv
        pure $ case result of
          BuildSuccess _ -> assertEqual "log" "ared    bc\n" logged
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg),
      runTestM "a builder's stdout and stderr reach the build log in the order written" $ do
        (result, logged) <- buildLogged WriteMode nativeDrv
        pure $ case result of
          BuildSuccess _ -> assertEqual "log" "one\ntwo\nthree\n" logged
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg),
      runTestM "the last lines kept of a build log are the last of those it was given, as many as the limit allows, whatever the limit" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll (QC.choose (0, 12)) $ \limit ->
              QC.forAll (QC.listOf (QC.elements ["a", "b", "c" :: BS.ByteString])) $ \logged ->
                let kept = toList (foldl' (flip (keepLast limit)) Seq.empty logged)
                 in kept QC.=== drop (length logged - fromIntegral limit) logged
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- A count past what a sequence's length can reach keeps every line.
      runTest "a limit past what a sequence counts keeps every line given" $
        assertEqual "kept" ["a", "b"] (toList (foldl' (flip (keepLast maxBound)) Seq.empty ["a", "b" :: BS.ByteString])),
      runTestM "a logger that keeps the tail of a build log gives each line on to the logger it wraps" $ do
        passed <- newIORef []
        let wrapped = (plainLogger (\_ _ -> pure ()) (\line -> atomicModifyIORef' passed (\earlier -> (line : earlier, ())))) {logBuildDisplay = OmitsBuildLog}
        (logger, readTail) <- withLogTail 2 wrapped
        mapM_ (logBuildLine logger) ["one", "two", "three"]
        kept <- readTail
        passedOn <- reverse <$> readIORef passed
        pure (assertEqual "kept" ["two", "three"] kept `andThen` assertEqual "passed on" ["one", "two", "three"] passedOn `andThen` assertEqual "display" OmitsBuildLog (logBuildDisplay logger)),
      -- A logger that prints the log needs no tail of it; one that does not,
      -- as a daemon's does not, gets the last lines and the command that
      -- shows the rest, as many lines as log-lines says, and none for 0.
      runTestM "a failed builder's report adds the tail of its log where the logger does not print it, as many lines as log-lines says" $ do
        let report ending = exitedMessage testDrvPath 3 [outPath] <> ending
            under limit display = buildNotPrinting display limit failingDrv
            tailOf count lines_ = "\nLast " <> count <> " log lines:\n" <> lines_ <> "For full logs, run:\n  nix-store -l " <> storePathToText defaultStoreDir testDrvPath
        printed <- under 25 PrintsBuildLog
        whole <- under 25 OmitsBuildLog
        two <- under 2 OmitsBuildLog
        none <- under 0 OmitsBuildLog
        pure $
          assertEqual "printed" (failedText (report "") 3) printed
            `andThen` assertEqual "whole" (failedText (report (tailOf "4" "> out-line\n> err-line\n> 20%\n> tail\n")) 3) whole
            `andThen` assertEqual "two" (failedText (report (tailOf "2" "> 20%\n> tail\n")) 3) two
            `andThen` assertEqual "none" (failedText (report "") 3) none,
      -- The lines are the builder's own bytes, which its result holds as
      -- written.
      runTestM "a failed builder's result holds a line of its log that is not UTF-8 as the byte the builder wrote" $ do
        result <- buildNotPrinting OmitsBuildLog 25 (mkTestBuildDrv shell outPath "printf 'caf\\351\\n'; exit 3")
        pure $ case result of
          BuildFailure report 3 -> assertEqual "the line" True ("Last 1 log lines:\n> caf\xE9\n" `BS.isInfixOf` report)
          other -> Fail ("expected the builder's exit 3 to fail the build, got: " <> T.pack (show other)),
      runTestM "a failed builder's output is in the build log, not its failure" $ do
        (result, logged) <- buildLogged WriteMode failingDrv
        pure $ case result of
          BuildFailure msg code ->
            assertEqual "failure and log" (exitedMessage testDrvPath 3 [outPath], 3, "out-line\nerr-line\n20%\ntail\n") (bytesText msg, code, logged)
          BuildSuccess _ -> Fail "expected the builder's exit 3 to fail the build",
      -- The builder's own code is what a build's result reports, and what
      -- the failure is recorded as is what the command exits with.
      runTest "a failed builder's stop reports the status its fault exits with, and its result the builder's own code" $
        assertEqual "command" ("report", 100) (stopReported (BuilderFailed Realise.PermanentFault "report" (ExitedWith 3)))
          `andThen` assertEqual "refused" ("refused", 1) (stopReported (BuildStop "refused" 1))
          `andThen` assertEqual "timed out" ("timed out after 2 seconds", 101) (stopReported (BuildTimedOut (TimedOutAfter 2))),
      -- A signal that ends the builder is its status as the process
      -- library gives it, the number negated, and upstream words it by the
      -- signal and the system's description of it.
      runTestM "a builder a signal ends fails with the signal and its description" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            description <- signalDescription 9
            (result, _) <- buildLogged WriteMode (mkTestBuildDrv shell outPath "kill -9 $$")
            pure (assertEqual "failure" (failedText (builderFailedMessage testDrvPath ("failed due to signal 9 (" <> description <> ")") [outPath]) (-9)) result),
      -- Windows has no signals: a process that crashed exits with an error
      -- code such as 0xC0000005, which the process library gives as a
      -- negative number, and upstream words as the exit code it is, without
      -- the @failed@ its other platforms put before it.
      runTestM "a status is a signal where the platform reports one so, and an exit code on Windows, worded as the code printed" $ do
        crashed <- endingText ExitCodes (endingOfStatus ExitCodes (-1073741819))
        exited <- endingText NegatedSignals (endingOfStatus NegatedSignals 3)
        description <- signalDescription 9
        signalled <- endingText NegatedSignals (endingOfStatus NegatedSignals (-9))
        pure $
          assertEqual "signal" (SignalledBy 9) (endingOfStatus NegatedSignals (-9))
            `andThen` assertEqual "exit" (ExitedWith 3) (endingOfStatus NegatedSignals 3)
            `andThen` assertEqual "crash" (ExitedWith (-1073741819)) (endingOfStatus ExitCodes (-1073741819))
            `andThen` assertEqual "windows exit" (ExitedWith 3) (endingOfStatus ExitCodes 3)
            `andThen` assertEqual "crash worded" "with exit code -1073741819" crashed
            `andThen` assertEqual "exit worded" "failed with exit code 3" exited
            `andThen` assertEqual "signal worded" ("failed due to signal 9 (" <> description <> ")") signalled
            `andThen` assertEqual "this platform's reading" (if SI.os == "mingw32" then ExitCodes else NegatedSignals) hostStatusReading,
      -- A builder that cannot be started is an error raised while the build
      -- is set up, so it is reported bare: no @Cannot build@ lead and no
      -- builder's status, and the build log is empty.
      runTestM "a builder that cannot be started is reported bare" $ do
        (result, logged) <- buildLogged WriteMode ((mkTestBuildDrv shell outPath "exit 0") {drvBuilder = "/bin/\xff"})
        pure (assertEqual "failure and log" (failedText "cannot spawn builder: the builder path contains invalid UTF-8" 1, "") (result, logged)),
      -- The test holds the output's lock, lets the build go once the
      -- store's logger has its wait, and then holds each line the builder
      -- wrote, in order, with nothing else.
      runTestM "a build's wait on a held lock and its lines reach the store's logger" $ do
        forceRemoveIfExists tmpStore
        reports <- newIORef []
        firstMessage <- newEmptyMVar
        let record report = atomicModifyIORef' reports (\earlier -> (report : earlier, ()))
            capturing = textLogger (\_ message -> record (ReportedMessage message) *> void (tryPutMVar firstMessage ())) (record . ReportedLine)
            contend store =
              bracket (acquirePathLock testLogger (stDir store) outPath) releasePathLock $ \holder ->
                withAsync (buildDerivation (defaultBuildConfig (stDir store)) store nativeDrv testDrvPath) $ \build -> do
                  announced <- timeout processWaitMicros (takeMVar firstMessage)
                  releasePathLock holder
                  result <- wait build
                  pure (announced, result, pathLockFilePath (stDir store) outPath)
        (announced, result, lockFile) <-
          bracket (openStore capturing (StoreDir tmpStore)) closeStore contend `finally` forceRemoveIfExists tmpStore
        reported <- reverse <$> readIORef reports
        pure $ case result of
          BuildSuccess _ ->
            assertEqual "announced" (Just ()) announced
              `andThen` assertEqual
                "reports"
                [ReportedMessage (waitingForLockMessage lockFile), ReportedLine "one", ReportedLine "two", ReportedLine "three"]
                reported
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg),
      -- The test holds the lock the build takes second and, once the build
      -- waits on it holding the first, interrupts the build and lets the
      -- lock go.  Where a wait for a lock can be interrupted the interrupt
      -- ends it; where it cannot, as on Windows, the interrupt is pending
      -- before the lock is let go and comes as the build is granted it.
      -- Either way each lock the build took is let go.
      runTestM "a build interrupted while it waits on an output's lock lets go of each lock it took" $ do
        forceRemoveIfExists tmpStore
        waiting <- newEmptyMVar
        thrown <- newEmptyMVar
        let firstOut = StorePath (T.replicate 32 "a") "locked-first"
            secondOut = StorePath (T.replicate 32 "b") "locked-second"
            twoOutputs = (mkTestBuildDrv shell firstOut "exit 1") {drvOutputs = [DerivationOutput "out" firstOut "" "", DerivationOutput "dev" secondOut "" ""]}
            waitMessage = waitingForLockMessage (pathLockFilePath (StoreDir tmpStore) secondOut)
            capturing = textLogger (\_ message -> when (message == waitMessage) (void (tryPutMVar waiting ()))) (const (pure ()))
            lockFree store path = tryAcquirePathLock (stDir store) path >>= maybe (pure False) (\lock -> True <$ releasePathLock lock)
            -- The interrupt is delivered, or waits to be.
            pending thrower = do
              delivered <- not <$> isEmptyMVar thrown
              blocked <- (== ThreadBlocked BlockedOnException) <$> threadStatus thrower
              pure (delivered || blocked)
            interrupt store =
              bracket (acquirePathLock testLogger (stDir store) secondOut) releasePathLock $ \holder -> do
                build <- async (buildDerivation (defaultBuildConfig (stDir store)) store twoOutputs testDrvPath)
                announced <- timeout processWaitMicros (takeMVar waiting)
                thrower <- forkIO (throwTo (asyncThreadId build) AsyncCancelled `finally` putMVar thrown ())
                _ <- waitUntil (pending thrower)
                releasePathLock holder
                takeMVar thrown
                ended <- waitCatch build
                (,,) announced (either (isJust . (fromException :: SomeException -> Maybe AsyncCancelled)) (const False) ended) <$> traverse (lockFree store) [firstOut, secondOut]
        (announced, interrupted, freed) <- bracket (openStore capturing (StoreDir tmpStore)) closeStore interrupt `finally` forceRemoveIfExists tmpStore
        pure (assertEqual "the wait announced, the build interrupted, and both locks free" (Just (), True, [True, True]) (announced, interrupted, freed)),
      runTestM "a realised build is an activity of the store's logger, its builder's lines inside it" $ do
        forceRemoveIfExists tmpStore
        reports <- newIORef []
        let record report = atomicModifyIORef' reports (\earlier -> (report : earlier, ()))
            capturing =
              (textLogger (\_ message -> record (ReportedMessage message)) (record . ReportedLine))
                { logActivity = \start -> Started (record . ReportedLine) (logActivity capturing) (record ReportedStop) <$ record (ReportedStart start)
                }
            realiseIn store = buildWithDeps (defaultBuildConfig (stDir store)) store nativeDrv testDrvPath
        result <- bracket (openStore capturing (StoreDir tmpStore)) closeStore realiseIn `finally` forceRemoveIfExists tmpStore
        reported <- reverse <$> readIORef reports
        pure $ case result of
          BuildSuccess _ ->
            assertEqual
              "the build's reports, its messages aside"
              [ReportedStart (Building testDrvPath Nothing), ReportedLine "one", ReportedLine "two", ReportedLine "three", ReportedStop]
              [report | report <- reported, not (isMessage report)]
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg),
      -- Upstream starts a build's activity once its builder runs, which none
      -- does for a system this machine cannot build for, or in a sandbox it
      -- cannot make.
      runTestM "a build refused before its builder runs is no activity of the store's logger" $ do
        forceRemoveIfExists tmpStore
        (logger, said) <- sayingLogger
        let foreignDrv = nativeDrv {drvPlatform = OtherPlatform "nova-nix-no-such-system"}
            unsandboxable config = config {bcSandbox = (bcSandbox config) {Sandbox.scMode = Sandbox.SandboxEnabled, Sandbox.scFallback = Sandbox.RefuseUnsandboxed, Sandbox.scHelper = Nothing}}
            refusals store =
              traverse
                (\(config, drv) -> buildDerivation config store drv testDrvPath)
                [(defaultBuildConfig (stDir store), foreignDrv), (unsandboxable (defaultBuildConfig (stDir store)), nativeDrv)]
        results <- bracket (openStore logger (StoreDir tmpStore)) closeStore refusals `finally` forceRemoveIfExists tmpStore
        messages <- said
        let failed = \case
              BuildFailure _ _ -> True
              BuildSuccess _ -> False
            started = [start | SaidStart _ start <- messages]
        pure (assertEqual "refused" [True, True] (map failed results) `andThen` assertEqual "activities" [] started),
      runTestM "a build's activity starts once its builder runs, however often that is told of, holds what is reported from then on, and never starts where none runs" $ do
        (logger, said) <- sayingLogger
        lines_ <- newIORef []
        let listening = logger {logBuildLine = \line -> modifyIORef' lines_ (line :)}
        withBuildActivity listening (Building testDrvPath Nothing) $ \building -> do
          logBuildLine building "before"
          withActivity building (Checking testDrvPath) (const (pure ()))
          logBuilderRuns building
          logBuilderRuns building
          logBuildLine building "within"
          withActivity building (Checking testDrvPath) (const (pure ()))
        withBuildActivity listening (Building testDrvPath Nothing) (`logMessage` "refused")
        reports <- said
        outside <- readIORef lines_
        let build = Building testDrvPath Nothing
            check = Checking testDrvPath
        pure $
          assertEqual "reports" [SaidStart Nothing check, SaidStop check, SaidStart Nothing build, SaidStart (Just build) check, SaidStop check, SaidStop build, SaidMessage LevelInfo "refused"] reports
            `andThen` assertEqual "lines outside the activity" ["before"] outside,
      runTestM "a handle's logger writes a warning after upstream's prefix and a message as it is" $ do
        (messagesFile, messagesHandle) <- openTempFile tmpBase "nova-nix-test-logger"
        let logger = handleLogger DropEscapes messagesHandle
        logWarning logger "careful"
        logMessage logger "said"
        hClose messagesHandle
        written <- BS.readFile messagesFile <* Dir.removeFile messagesFile
        pure (assertEqual "written" "warning: careful\nsaid\n" (BS8.filter (/= '\r') written)),
      -- Upstream's logger writes an activity's text with an ellipsis as it
      -- starts, a copy's naming the store that is not a local store or a
      -- daemon named by its scheme alone.
      runTestM "a handle's logger writes a line in upstream's words as a build, a check or a copy starts, and nothing for a substitution's start or for any stop" $ do
        (messagesFile, messagesHandle) <- openTempFile tmpBase "nova-nix-test-logger-copy"
        let logger = handleLogger DropEscapes messagesHandle
            copied = StorePath (T.replicate 32 "c") "copied"
            spelled = TE.encodeUtf8 (storePathToText defaultStoreDir copied)
            derivation = TE.encodeUtf8 (storePathToText defaultStoreDir testDrvPath)
        withActivity logger (Substituting copied "https://cache.example") $ \substituting ->
          withActivity substituting (Copying copied "https://cache.example" localStoreUrl) (const (pure ()))
        withActivity logger (Building testDrvPath Nothing) (const (pure ()))
        withActivity logger (Building testDrvPath (Just "ssh://builder")) (const (pure ()))
        withActivity logger (Checking testDrvPath) (const (pure ()))
        withActivity logger (Copying copied "daemon" "ssh://builder") (const (pure ()))
        withActivity logger (Copying copied "ssh://a" "ssh://b") (const (pure ()))
        hClose messagesHandle
        written <- BS.readFile messagesFile <* Dir.removeFile messagesFile
        pure $
          assertEqual
            "written"
            ( BS8.unlines
                [ "copying path '" <> spelled <> "' from 'https://cache.example'...",
                  "building '" <> derivation <> "'...",
                  "building '" <> derivation <> "' on 'ssh://builder'...",
                  "checking outputs of '" <> derivation <> "'...",
                  "copying path '" <> spelled <> "' to 'ssh://builder'...",
                  "copying path '" <> spelled <> "' from 'ssh://a' to 'ssh://b'..."
                ]
            )
            (BS8.filter (/= '\r') written),
      runTestM "a handle's logger writes an error after upstream's lead, its later lines indented under it" $ do
        (messagesFile, messagesHandle) <- openTempFile tmpBase "nova-nix-test-logger-error"
        let logger = handleLogger DropEscapes messagesHandle
        logError logger "Cannot build 'x'.\nReason: it failed.\n"
        hClose messagesHandle
        written <- BS.readFile messagesFile <* Dir.removeFile messagesFile
        pure (assertEqual "written" "error: Cannot build 'x'.\n       Reason: it failed.\n" (BS8.filter (/= '\r') written)),
      -- A message, a warning and an error are written as a build line is,
      -- filtered for the terminal, with any byte they hold.
      runTestM "a handle's logger filters each message, warning and error as it filters a build line, whatever bytes they hold" $ do
        (messagesFile, messagesHandle) <- openTempFile tmpBase "nova-nix-test-logger-filtered"
        let logger = handleLogger DropEscapes messagesHandle
        logMessage logger "\ESC[31mred\ESC[0m\ttab"
        logWarning logger "\ESC[1mcareful\ESC[0m"
        logError logger "\ESC[1mfailed\ESC[0m caf\233\n"
        hClose messagesHandle
        written <- BS.readFile messagesFile <* Dir.removeFile messagesFile
        pure (assertEqual "written" ("red" <> BS8.replicate 5 ' ' <> "tab\nwarning: careful\nerror: failed caf\233\n") (BS8.filter (/= '\r') written)),
      -- The layout is of bytes as they are, so those beyond ASCII come out
      -- as they went in, a line of whitespace alone is empty, and the lines
      -- after the first stand under the lead's width.
      -- The command line's warnings and an evaluator's are one level,
      -- upstream's lvlWarn (Logger::warn in logging.cc).
      runTestM "a warning is reported at upstream's warning level after its prefix, whatever bytes it holds" $ do
        said <- newIORef []
        let logger = plainLogger (\level message -> atomicModifyIORef' said (\earlier -> ((level, message) : earlier, ()))) (const (pure ()))
        logWarning logger "careful"
        logWarningBytes logger "caf\233 \255"
        reported <- reverse <$> readIORef said
        pure (assertEqual "reported" [(LevelWarn, "warning: careful"), (LevelWarn, "warning: caf\233 \255")] reported),
      -- Upstream reports a warning it is handed as an error's record as it
      -- reports an error, under its own lead.
      runTestM "a warning reported as an error's record is laid out under upstream's lead, at the warning level" $ do
        said <- newIORef []
        let logger = plainLogger (\level message -> atomicModifyIORef' said (\earlier -> ((level, message) : earlier, ()))) (const (pure ()))
        logWarningInfo logger "file 'nar/x.nar' is gone\nfrom the cache\n"
        reported <- reverse <$> readIORef said
        pure (assertEqual "reported" [(LevelWarn, "warning: file 'nar/x.nar' is gone\n         from the cache")] reported),
      runTestM "an error's message is laid out under upstream's lead as it is, whatever bytes it holds" $ do
        said <- newIORef []
        let logger = plainLogger (\level message -> atomicModifyIORef' said (\earlier -> ((level, message) : earlier, ()))) (const (pure ()))
        logError logger "caf\233: it failed\n  \n\160after\n"
        reported <- reverse <$> readIORef said
        pure (assertEqual "reported" [(LevelError, "error: caf\233: it failed\n\n       \160after")] reported),
      runTestM "an activity stops when the action in it throws" $ do
        reports <- newIORef []
        let record report = atomicModifyIORef' reports (\earlier -> (report : earlier, ()))
            logger = (plainLogger (\_ _ -> pure ()) (const (pure ()))) {logActivity = \start -> Started (const (pure ())) (logActivity logger) (record ReportedStop) <$ record (ReportedStart start)}
        thrown <- try (withActivity logger (Checking testDrvPath) (\_ -> ioError (userError "stopped")))
        reported <- reverse <$> readIORef reports
        pure $ case thrown of
          Left (_ :: IOException) -> assertEqual "reports" [ReportedStart (Checking testDrvPath), ReportedStop] reported
          Right () -> Fail "the action's failure did not reach the caller",
      -- A handle open only for reading refuses every write, as a standard
      -- error whose reader has gone does.
      runTestM "a build log that refuses its lines does not fail the build" $ do
        (result, _) <- buildLogged ReadMode nativeDrv
        pure $ case result of
          BuildSuccess _ -> Pass
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg),
      -- The daemon outlives the deadline, so the build times out if it
      -- waits for the daemon, which it would if the builder inherited the
      -- pipe beside its standard output and standard error.
      runTestM "a daemon that closes stdout and stderr lets the build finish" $
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  a Windows build waits for its whole job, a daemon included"
          else do
            outcome <- timeout daemonDeadlineMicros (buildLogged WriteMode daemonDrv) `finally` stopDaemon
            pure $ case outcome of
              Nothing -> Fail "the build waited for the daemon to exit"
              Just (BuildSuccess _, _) -> Pass
              Just (BuildFailure msg code, _) -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
    ]
  where
    daemonLifetimeSeconds = 60 :: Int
    daemonDeadlineMicros = 10 * 1000 * 1000
    genLogChunks = QC.listOf (BS.pack <$> QC.listOf genLogByte)
    genLogByte = QC.frequency [(3, QC.elements [logLineFeed, logCarriageReturn]), (5, QC.elements [0x61, 0x62, 0x63]), (1, QC.arbitrary)]
    genEscapeFilter = QC.elements [KeepColour, DropEscapes]
    -- Weighted to the bytes an error's formatting reads: line ends and the
    -- whitespace it trims.
    genErrorMessage = BS.pack . filter (/= 0) <$> QC.listOf (QC.frequency [(3, QC.elements [logLineFeed, 0x20, logCarriageReturn, logTab]), (5, QC.elements [0x61, 0x62]), (1, QC.arbitrary)])
    -- Weighted to the bytes escape sequences, tabs and UTF-8 are read by,
    -- and to whole characters of each width: a combining mark, a wide
    -- character, one in private use, and one past U+10FFFF.
    genEscapeBytes =
      QC.frequency
        [ (4, pure <$> QC.elements [logEscape, logCsi, logSgrFinal, 0x3B, 0x31, 0x4A, logOsc, logBackslash, 0x20, 0x2F]),
          (2, pure <$> QC.elements [logTab, logBell, logCarriageReturn, logLineFeed, 0x01, 0x7F]),
          (2, pure <$> QC.elements [0xC3, 0xE2, 0xF0, 0x80, 0xA9, 0xFF]),
          (2, QC.elements [[0xCC, 0x81], [0xE6, 0xBC, 0xA2], [0xEE, 0x80, 0x80], [0xF4, 0x90, 0x80, 0x80]]),
          (3, pure <$> QC.elements [0x61, 0x62]),
          (1, pure <$> QC.arbitrary)
        ]

-- | The lines of a message that an error's output holds: the output less
-- its line feed, split into lines, the first less the lead it starts
-- with and each of the rest less the indent it starts with.  A line left
-- empty by trimming holds neither.  'Nothing' for an output that is not
-- laid out so.
decodeErrorOutput :: BS.ByteString -> Maybe [BS.ByteString]
decodeErrorOutput output = do
  body <- BS.stripSuffix "\n" output
  case BS8.split '\n' body of
    [] -> Just []
    first : rest -> (:) <$> leading first <*> traverse indented rest
  where
    lead = "\ESC[31;1merror:\ESC[0m "
    indent = BS8.replicate (BS.length "error: ") ' '
    leading line
      | line == trimmed lead = Just BS.empty
      | otherwise = BS.stripPrefix lead line
    indented line
      | BS.null line = Just BS.empty
      | otherwise = BS.stripPrefix indent line

-- | Text without the whitespace that ends it: a space, a line feed, a
-- carriage return or a tab.
trimmed :: BS.ByteString -> BS.ByteString
trimmed = BS.dropWhileEnd (`BS.elem` " \n\r\t")

-- | What the limits make of a builder at a moment ('watchBuilder'), as
-- upstream's worker decides it each time it wakes, how a builder's
-- silence is held while the copy of its log hands lines on, and the words
-- of the report of a builder a limit stopped.
testBuildTimeouts :: IO [Bool]
testBuildTimeouts = do
  putStrLn "builder/timeouts"
  let started = 5 * second
      at = toInteger
      since = SilentSince
  sequence
    [ runTest "no limit holds a builder whose limits are both 0" $
        assertEqual "watch" Unlimited (watchBuilder noTimeouts started (since started) (started + 1000 * second)),
      runTest "a builder is within timeout until it has run for its seconds, whatever it writes, and past it from then" $
        assertEqual "within" (WithinUntil (at (started + 2 * second))) (watchBuilder (BuildTimeouts 2 0) started (since (started + second)) (started + second))
          `andThen` assertEqual "a nanosecond short" (WithinUntil (at (started + 2 * second))) (watchBuilder (BuildTimeouts 2 0) started (since (started + 2 * second - 1)) (started + 2 * second - 1))
          `andThen` assertEqual "past" (PastLimit (TimedOutAfter 2)) (watchBuilder (BuildTimeouts 2 0) started (since (started + 2 * second)) (started + 2 * second)),
      runTest "a builder's silence is counted from what it last wrote, and is past max-silent-time once it has lasted its seconds" $
        assertEqual "within" (WithinUntil (at (started + 4 * second))) (watchBuilder (BuildTimeouts 0 3) started (since (started + second)) (started + 3 * second))
          `andThen` assertEqual "past" (PastLimit (TimedOutAfter 3)) (watchBuilder (BuildTimeouts 0 3) started (since (started + second)) (started + 4 * second)),
      runTest "a held silence reaches no limit, however long it lasts, and the run's limit holds all the while" $
        assertEqual "silence alone" Unlimited (watchBuilder (BuildTimeouts 0 3) started (SilenceHeld started) (started + 100 * second))
          `andThen` assertEqual "within the run" (WithinUntil (at (started + 9 * second))) (watchBuilder (BuildTimeouts 9 3) started (SilenceHeld started) (started + 5 * second))
          `andThen` assertEqual "past the run" (PastLimit (TimedOutAfter 9)) (watchBuilder (BuildTimeouts 9 3) started (SilenceHeld started) (started + 9 * second)),
      -- Upstream's worker takes the moment it woke to read for the last
      -- output, and the time its logger takes to take what it read counts.
      runTest "a held silence let go counts from the output it was held at, the time it was held included" $
        assertEqual "let go" (since (started + second)) (releasedSilence (SilenceHeld (started + second)))
          `andThen` assertEqual "past at once" (PastLimit (TimedOutAfter 3)) (watchBuilder (BuildTimeouts 0 3) started (releasedSilence (SilenceHeld (started + second))) (started + 5 * second))
          `andThen` assertEqual "a silence counting is left as it is" (since started) (releasedSilence (since started)),
      runTest "the earlier of two limits is the moment to look again, and of two reached at once max-silent-time is the one passed" $
        assertEqual "earlier" (WithinUntil (at (started + 3 * second))) (watchBuilder (BuildTimeouts 3 9) started (since started) started)
          `andThen` assertEqual "both" (PastLimit (TimedOutAfter 3)) (watchBuilder (BuildTimeouts 5 3) started (since (started + 2 * second)) (started + 5 * second)),
      runTest "a limit below 0 has passed as the builder starts" $
        assertEqual "timeout" (PastLimit (TimedOutAfter (-1))) (watchBuilder (BuildTimeouts (-1) 0) started (since started) started)
          `andThen` assertEqual "max-silent-time" (PastLimit (TimedOutAfter (-4))) (watchBuilder (BuildTimeouts 0 (-4)) started (since started) started),
      runTest "a limit as long as its type holds neither wraps nor passes early" $
        assertEqual "watch" (WithinUntil (at started + toInteger (maxBound :: Int64) * nanosPerSecond)) (watchBuilder (BuildTimeouts maxBound 0) started (since started) (maxBound :: Word64)),
      runTest "a builder a limit stopped is reported in upstream's words" $
        assertEqual "message" "timed out after 2 seconds" (timedOutMessage (TimedOutAfter 2))
          `andThen` assertEqual "below 0" "timed out after -1 seconds" (timedOutMessage (TimedOutAfter (-1))),
      -- The laws: no limit holds a builder whose limits are both 0 and one
      -- whose silence is held has no silence's limit; one past a limit is
      -- past the first, @max-silent-time@ before @timeout@, whose deadline
      -- has come, and stays past one as time goes on; and one within its
      -- limits is to be looked at again at the first deadline, which is
      -- still to come.
      runTestM "a builder is past the first limit whose deadline has come, stays past one, and is otherwise looked at again at the first deadline" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genWatched $ \(limits, startedAt, silence, now, later) ->
              let silentFrom = case silence of
                    SilentSince from -> [from]
                    SilenceHeld _ -> []
                  deadlines = [(seconds, toInteger from + toInteger seconds * nanosPerSecond) | (seconds, froms) <- [(btMaxSilentTime limits, silentFrom), (btTimeout limits, [startedAt])], seconds /= 0, from <- froms]
                  isPast = \case
                    PastLimit _ -> True
                    _ -> False
               in case watchBuilder limits startedAt silence now of
                    Unlimited -> QC.counterexample "unlimited with a limit" (null deadlines)
                    PastLimit (TimedOutAfter seconds) ->
                      QC.counterexample "not the first limit whose deadline has come" (listToMaybe [limit | (limit, deadline) <- deadlines, toInteger now >= deadline] QC.=== Just seconds)
                        QC..&&. QC.counterexample "within its limits later" (isPast (watchBuilder limits startedAt silence (now + later)))
                    WithinUntil deadline ->
                      QC.counterexample "a deadline that has come" (all ((> toInteger now) . snd) deadlines)
                        QC..&&. Just deadline QC.=== fmap minimum (NE.nonEmpty (map snd deadlines))
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      -- The law of a hold: a silence let go is what it would have been had
      -- it never been held, at every moment.
      runTestM "a held silence let go is looked at as one never held, at any moment" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll ((,,,) <$> (BuildTimeouts <$> genLimit <*> genLimit) <*> QC.choose (0, 1000 * second) <*> QC.choose (0, 10 * second) <*> QC.choose (0, 20 * second)) $ \(limits, startedAt, wrote, after) ->
              let output = startedAt + wrote
               in watchBuilder limits startedAt (releasedSilence (SilenceHeld output)) (output + after) QC.=== watchBuilder limits startedAt (SilentSince output) (output + after)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]
  where
    -- Limits of a few seconds either way and 0, a start, the builder's
    -- silence, counting from a moment after the start or held there, a
    -- moment, and a time after that moment.
    genWatched = do
      limits <- BuildTimeouts <$> genLimit <*> genLimit
      startedAt <- QC.choose (0, 1000 * second)
      wrote <- QC.choose (0, 10 * second)
      silence <- QC.elements [SilentSince (startedAt + wrote), SilenceHeld (startedAt + wrote)]
      now <- (startedAt +) <$> QC.choose (wrote, 20 * second)
      later <- QC.choose (0, 10 * second)
      pure (limits, startedAt, silence, now, later)
    genLimit = QC.frequency [(2, pure 0), (5, QC.choose (1, 9)), (1, QC.choose (-3, -1))]
    second = fromInteger nanosPerSecond :: Word64

-- | A builder held to its limits, as the platform starts one outside the
-- sandbox: one that runs past @timeout@, or writes nothing for
-- @max-silent-time@, is killed with everything it started, what it wrote
-- is taken back out of the store, and its build fails in upstream's words
-- with the timeout's status, as upstream's does; output keeps a builder
-- within @max-silent-time@, output it wrote while a logger was slow to
-- take a line among it, though the time the logger takes counts as
-- silence, as upstream's does; and a stop past a limit waits for a line
-- being handed on where any other stop does not.  Each builder ends by
-- itself well after its limit, so a limit that is not kept fails its test
-- rather than holding the suite.
testBuildTimeoutsIO :: IO [Bool]
testBuildTimeoutsIO = withTestShell $ \shell -> do
  putStrLn "builder/timeouts-io"
  tmpBase <- getTemporaryDirectory
  let markerDir = tmpBase </> "nova-nix-test-build-timeouts"
      marker = markerDir </> "late"
  withTempStore $ \store -> do
    let outAt letter = StorePath (T.replicate 31 "t" <> T.singleton letter) "timeouts"
        -- A build under the limits given, how long it took, and whether
        -- its output is left in the store.
        build limits letter script = do
          begun <- getMonotonicTime
          result <- buildDerivation (defaultBuildConfig (stDir store)) {bcTimeouts = limits} store (mkTestBuildDrv shell (outAt letter) script) testDrvPath
          ended <- getMonotonicTime
          left <- Dir.doesPathExist (storePathToFilePath (stDir store) (outAt letter))
          pure (result, ended - begun, left)
        timedOutAfter :: Int64 -> BuildResult
        timedOutAfter seconds = failedText ("timed out after " <> T.pack (show seconds) <> " seconds") 101
        stopped limit (result, elapsed, left) =
          assertEqual "result" (timedOutAfter limit) result
            `andThen` assertEqual "stopped well before the builder would have ended by itself" True (elapsed < builderStopSeconds)
            `andThen` assertEqual "output left in the store" False left
        -- A builder that writes a line each tenth of a second, for ten
        -- seconds, and makes its output first.
        writing = "touch $out; i=0; while [ $i -lt 100 ]; do echo tick; sleep 0.1; i=$((i + 1)); done; echo built > $out"
        silent = "touch $out; sleep 10; echo built > $out"
        -- A logger that holds the first build line it is handed for the
        -- microseconds given before it takes it, as a log whose reader has
        -- stopped reading holds a write; where it puts the moment it began
        -- to hold one; and an action that reads the lines it took, oldest
        -- first.
        holdingFirst micros = do
          holding <- newEmptyMVar
          taken <- newIORef []
          handed <- newIORef (0 :: Int)
          let takeLine line = do
                first <- atomicModifyIORef' handed (\count -> (count + 1, count == 0))
                when first ((getMonotonicTime >>= void . tryPutMVar holding) *> threadDelay micros)
                atomicModifyIORef' taken (\earlier -> (line : earlier, ()))
          pure (plainLogger (\_ _ -> pure ()) takeLine, holding, reverse <$> readIORef taken)
        buildLogged limits logger letter script = buildDerivation (defaultBuildConfig (stDir store)) {bcTimeouts = limits} store {stLogger = logger} (mkTestBuildDrv shell (outAt letter) script) testDrvPath
    bracket_
      (forceRemoveIfExists markerDir *> createDirectoryIfMissing True markerDir)
      (forceRemoveIfExists markerDir)
      ( sequence
          [ runTestM "a builder that runs past timeout is killed, though it writes all the while, its output is taken back, and its build fails as timed out, with status 101" $
              stopped 1 <$> build (BuildTimeouts 1 0) 'a' writing,
            runTestM "a builder that writes nothing for max-silent-time is killed, its output is taken back, and its build fails as timed out, with status 101" $
              stopped 1 <$> build (BuildTimeouts 0 1) 'b' silent,
            runTestM "a builder that writes within max-silent-time builds, however long it runs" $ do
              (result, _, _) <- build (BuildTimeouts 0 2) 'c' "i=0; while [ $i -lt 6 ]; do echo tick; sleep 0.5; i=$((i + 1)); done; echo built > $out"
              pure (assertEqual "result" (BuildSuccess (outAt 'c')) result),
            runTestM "a limit below 0 stops a builder as it starts" $
              stopped (-1) <$> build (BuildTimeouts (-1) 0) 'd' silent,
            runTestM "what a builder past its limit started is killed with it" $ do
              outcome <- build (BuildTimeouts 1 0) 'e' ("(sleep 3; echo late > '" <> T.pack marker <> "') & sleep 10; echo built > $out")
              threadDelay (4 * 1000000)
              written <- Dir.doesPathExist marker
              pure (stopped 1 outcome `andThen` assertEqual "what it started wrote after the build had failed" False written),
            -- The builder never blocks on its pipe here, but its lines wait
            -- in it while the logger holds the first, and are read as
            -- output once the logger has taken it.
            runTestM "a builder that writes all the while is not taken for silent while a logger holds a line for longer than max-silent-time" $ do
              (logger, _, taken) <- holdingFirst (4 * 1000000)
              result <- buildLogged (BuildTimeouts 0 2) logger 'f' "i=0; while [ $i -lt 60 ]; do echo tick; sleep 0.1; i=$((i + 1)); done; echo built > $out"
              lines_ <- taken
              pure (assertEqual "result" (BuildSuccess (outAt 'f')) result `andThen` assertEqual "lines taken" 60 (length lines_)),
            runTestM "nor is one while a logger holds the start of the build's activity for that long" $ do
              (logger, _, taken) <- holdingFirst 0
              let holdingStart = logger {logActivity = \start -> threadDelay (4 * 1000000) *> logActivity logger start}
              result <- buildLogged (BuildTimeouts 0 2) holdingStart 'k' "i=0; while [ $i -lt 60 ]; do echo tick; sleep 0.1; i=$((i + 1)); done; echo built > $out"
              lines_ <- taken
              pure (assertEqual "result" (BuildSuccess (outAt 'k')) result `andThen` assertEqual "lines taken" 60 (length lines_)),
            runTestM "a builder that runs past timeout while a logger holds a line is stopped for its run, and the line is taken whole" $ do
              (logger, _, taken) <- holdingFirst (5 * 1000000)
              result <- buildLogged (BuildTimeouts 3 2) logger 'g' ("echo first; " <> writing)
              lines_ <- taken
              pure (assertEqual "result" (timedOutAfter 3) result `andThen` assertEqual "the line held, taken" (Just "first") (listToMaybe lines_)),
            -- Upstream's worker takes the moment it read the line for the
            -- builder's last output, and stops the builder five seconds on,
            -- not five seconds after the logger has taken the line.
            runTestM "the time a logger takes to take a builder's last line counts as its silence" $ do
              (logger, holding, taken) <- holdingFirst 4500000
              result <- buildLogged (BuildTimeouts 0 5) logger 'i' "touch $out; echo first; sleep 20; echo built > $out"
              ended <- getMonotonicTime
              heldFrom <- tryReadMVar holding
              lines_ <- taken
              pure $
                assertEqual "result" (timedOutAfter 5) result
                  `andThen` assertEqual "the logger was handed the line" True (isJust heldFrom)
                  `andThen` assertEqual "stopped five seconds after the line, not after the logger took it" True (maybe False (\from -> ended - from < silenceCountedSeconds) heldFrom)
                  `andThen` assertEqual "the line held, taken" ["first"] lines_,
            -- Upstream's worker looks at the clocks once, at the moment
            -- the log ends, before it hands on the line left pending.
            runTestM "a builder whose log ends within timeout builds, however long a logger takes to take its last line" $ do
              (logger, _, taken) <- holdingFirst (10 * 1000000)
              result <- buildLogged (BuildTimeouts 6 0) logger 'j' "echo built > $out; printf last"
              lines_ <- taken
              pure (assertEqual "result" (BuildSuccess (outAt 'j')) result `andThen` assertEqual "the line held, taken" ["last"] lines_),
            -- A logger that never takes its line, as a client that stopped
            -- reading its connection, holds no stop but a limit's.
            runTestM "a build stopped while a logger holds a line returns at once" $ do
              (logger, holding, _) <- holdingFirst (20 * 1000000)
              withAsync (buildLogged noTimeouts logger 'h' ("echo first; " <> silent)) $ \running -> do
                held <- timeout startWaitMicros (readMVar holding)
                begun <- getMonotonicTime
                cancel running
                ended <- getMonotonicTime
                pure (assertEqual "the logger held a line" True (isJust held) `andThen` assertEqual "stopped at once" True (ended - begun < cancelSeconds))
          ]
      )

-- | The most a build a limit stopped may take in the tests of a builder's
-- limits: well short of the ten seconds each such builder runs by itself,
-- and long enough for a loaded runner to start one.
builderStopSeconds :: Double
builderStopSeconds = 7

-- | The most a stop of a build whose logger holds a line may take in the
-- tests of a builder's limits: well short of the twenty seconds the
-- logger holds it.
cancelSeconds :: Double
cancelSeconds = 5

-- | The most a build may take, from when a logger began to hold its line,
-- to be stopped five seconds after the line in the tests of a builder's
-- limits: four seconds more, for a loaded runner to stop it, and short of
-- the nine and a half it takes at least if the silence counts from when
-- the logger took the line.
silenceCountedSeconds :: Double
silenceCountedSeconds = 9

-- | A line a builder writes is read as upstream's build log reads it: one
-- that begins as a JSON log message and upstream takes is no output of
-- the build, and the log shows what upstream's logger shows of it.
testBuilderMessages :: IO [Bool]
testBuilderMessages = do
  putStrLn "builder/messages"
  let shown level text = HandledMessage (Just (level, text))
      ignored = HandledMessage Nothing
      refused reason = RefusedMessage LevelWarn ("warning: unable to handle a JSON message from the derivation builder: " <> reason)
      notJson reason = RefusedMessage LevelError ("bad JSON log message from the derivation builder: [json.exception.parse_error.101] parse error at " <> reason)
      msgAt level = classifyBuilderLine ("@nix {\"action\":\"msg\",\"level\":" <> level <> ",\"msg\":\"m\"}")
      fileTransfer level text = classifyBuilderLine ("@nix {\"action\":\"start\",\"type\":101,\"level\":" <> level <> ",\"id\":7,\"text\":\"" <> text <> "\"}")
      withFields fields = classifyBuilderLine ("@nix {\"action\":\"start\",\"type\":101,\"level\":3,\"id\":7,\"fields\":" <> fields <> ",\"text\":\"t\"}")
      unsupported number = refused ("unsupported JSON type " <> number)
  sequence
    [ runTest "a line that does not begin with the prefix is output of the build" $
        assertEqual
          "kinds"
          (replicate 6 OutputLine)
          ( map
              classifyBuilderLine
              ["", "plain output", "@nix", "@nix{\"action\":\"stop\",\"id\":1}", " @nix {\"action\":\"stop\",\"id\":1}", "x @nix {\"action\":\"stop\",\"id\":1}"]
          ),
      runTestM "only a line that begins with the prefix is a message" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll (BS.pack <$> QC.listOf QC.arbitrary) $ \body ->
              QC.counterexample (show body) $
                classifyBuilderLine ("@nix " <> body) /= OutputLine
                  && ("@nix " `BS.isPrefixOf` body || classifyBuilderLine body == OutputLine)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "a msg is shown at its level up to info, and not above it" $
        assertEqual
          "levels"
          [shown LevelError "m", shown LevelWarn "m", shown LevelNotice "m", shown LevelInfo "m", ignored, ignored, ignored, ignored]
          (map msgAt ["0", "1", "2", "3", "4", "5", "7", "18446744073709551615"]),
      runTest "a msg is shown as its JSON string reads, UTF-8 and escapes decoded" $
        assertEqual
          "message"
          (shown LevelInfo "caf\xc3\xa9 \"q\"\n")
          (classifyBuilderLine "@nix {\"action\":\"msg\",\"level\":3,\"msg\":\"caf\\u00e9 \\\"q\\\"\\n\"}"),
      runTest "an empty msg is shown as an empty message, and extra members change nothing" $
        assertEqual
          "message"
          (shown LevelWarn "")
          (classifyBuilderLine "@nix {\"action\":\"msg\",\"extra\":[1,{}],\"level\":1,\"msg\":\"\"}"),
      runTest "the other actions are read and ignored, and a start of any type but a file transfer reads nothing more" $
        assertEqual
          "ignored"
          (replicate 8 ignored)
          ( map
              classifyBuilderLine
              [ "@nix {\"action\":\"setPhase\",\"phase\":\"buildPhase\"}",
                "@nix {\"action\":\"stop\",\"id\":1}",
                "@nix {\"action\":\"result\",\"id\":1,\"type\":101,\"fields\":[\"text\",2]}",
                "@nix {\"action\":\"result\",\"id\":1,\"type\":104}",
                "@nix {\"action\":\"start\",\"type\":105}",
                "@nix {\"action\":\"start\",\"type\":0}",
                "@nix {\"action\":\"future\",\"anything\":[1,2]}",
                "@nix {\"action\":\"\"}"
              ]
          ),
      runTest "the start of a file transfer shows its text and an ellipsis at its level, and one with no text or a level above info shows nothing" $
        assertEqual
          "starts"
          [shown LevelInfo "fetching...", shown LevelNotice "fetching...", ignored, ignored]
          [fileTransfer "3" "fetching", fileTransfer "2" "fetching", fileTransfer "3" "", fileTransfer "4" "fetching"],
      runTest "a message upstream's accessors refuse is reported in their words" $
        assertEqual
          "refusals"
          [ refused "Expected JSON value to be of type 'object' but it is of type 'array': [1]",
            refused "Expected JSON object to contain key 'action' but it doesn't: {}",
            refused "Expected JSON value to be of type 'string' but it is of type 'number': 1",
            refused "Expected JSON object to contain key 'id' but it doesn't: {\"action\":\"stop\"}",
            refused "Expected JSON value to be an unsigned integral number but it is of type 'signed integral number': -1",
            refused "Expected JSON value to be an unsigned integral number but it is of type 'floating point number': 1.5",
            refused "Expected JSON value to be an unsigned integral number but it is of type 'string': \"3\"",
            refused "Expected JSON object to contain key 'level' but it doesn't: {\"action\":\"msg\",\"msg\":\"m\"}",
            refused "Expected JSON value to be of type 'string' but it is of type 'null': null",
            refused "Expected JSON object to contain key 'phase' but it doesn't: {\"action\":\"setPhase\"}"
          ]
          ( map
              classifyBuilderLine
              [ "@nix [1]",
                "@nix {}",
                "@nix {\"action\":1}",
                "@nix {\"action\":\"stop\"}",
                "@nix {\"action\":\"stop\",\"id\":-1}",
                "@nix {\"action\":\"stop\",\"id\":1.5}",
                "@nix {\"action\":\"msg\",\"level\":\"3\",\"msg\":\"m\"}",
                "@nix {\"action\":\"msg\",\"msg\":\"m\"}",
                "@nix {\"action\":\"msg\",\"level\":3,\"msg\":null}",
                "@nix {\"action\":\"setPhase\"}"
              ]
          ),
      runTest "a start or a result of a type upstream has not is refused, and a field it cannot hold" $
        assertEqual
          "refusals"
          [ refused "unknown activity type 99",
            refused "unknown activity type 114",
            refused "unknown result type 99",
            refused "unknown result type 110",
            unsupported "0",
            unsupported "1",
            unsupported "2",
            unsupported "4",
            unsupported "5",
            unsupported "7",
            refused "Expected JSON value to be of type 'array' but it is of type 'object': {}"
          ]
          [ classifyBuilderLine "@nix {\"action\":\"start\",\"type\":99}",
            classifyBuilderLine "@nix {\"action\":\"start\",\"type\":114}",
            classifyBuilderLine "@nix {\"action\":\"result\",\"id\":1,\"type\":99}",
            classifyBuilderLine "@nix {\"action\":\"result\",\"id\":1,\"type\":110}",
            withFields "[null]",
            withFields "[{}]",
            withFields "[[]]",
            withFields "[true]",
            withFields "[-1]",
            withFields "[1.5]",
            withFields "{}"
          ],
      runTest "a start of a file transfer reads its members in upstream's order, so the first one wrong is the one reported" $
        assertEqual
          "refusals"
          [ refused "Expected JSON object to contain key 'type' but it doesn't: {\"action\":\"start\"}",
            refused "Expected JSON object to contain key 'level' but it doesn't: {\"action\":\"start\",\"type\":101}",
            refused "Expected JSON object to contain key 'id' but it doesn't: {\"action\":\"start\",\"level\":3,\"type\":101}",
            refused "Expected JSON object to contain key 'text' but it doesn't: {\"action\":\"start\",\"id\":1,\"level\":3,\"type\":101}"
          ]
          ( map
              classifyBuilderLine
              [ "@nix {\"action\":\"start\"}",
                "@nix {\"action\":\"start\",\"type\":101}",
                "@nix {\"action\":\"start\",\"type\":101,\"level\":3}",
                "@nix {\"action\":\"start\",\"type\":101,\"level\":3,\"id\":1}"
              ]
          ),
      runTest "a line that begins as a message and is not JSON is reported as upstream reports it" $
        assertEqual
          "reports"
          [ notJson "line 1, column 1: syntax error while parsing value - invalid literal; last read: 'g'",
            notJson "line 1, column 1: attempting to parse an empty input; check that your input string or stream contains the expected JSON",
            notJson "line 1, column 5: syntax error while parsing value - invalid string: missing closing quote; last read: '\"abc'"
          ]
          (map classifyBuilderLine ["@nix garbage", "@nix ", "@nix \"abc"])
    ]

-- | A builder that writes JSON log messages of each kind among its output
-- shows the logger what upstream's shows, and its build log and the tail
-- of a failed build's hold the lines upstream's do: the output and the
-- lines that begin as a message and are none upstream takes, not the
-- messages it takes.
testBuilderMessagesIO :: IO [Bool]
testBuilderMessagesIO = withTestShell $ \shell -> do
  putStrLn "builder/messages-io"
  tmpBase <- getTemporaryDirectory
  let outPath = StorePath (T.replicate 31 "0" <> "2") "builder-messages"
      tmpStore = tmpBase </> "nova-nix-test-builder-messages-store"
      notJson, badLevel :: Text
      notJson = "@nix garbage"
      badLevel = "@nix {\"action\":\"msg\",\"level\":\"high\",\"msg\":\"m\"}"
      written =
        [ "before",
          "@nix {\"action\":\"setPhase\",\"phase\":\"buildPhase\"}",
          "@nix {\"action\":\"msg\",\"level\":3,\"msg\":\"shown\"}",
          "@nix {\"action\":\"msg\",\"level\":4,\"msg\":\"hidden\"}",
          "@nix {\"action\":\"start\",\"type\":101,\"level\":3,\"id\":7,\"text\":\"fetching\"}",
          "@nix {\"action\":\"stop\",\"id\":7}",
          "@nix {\"action\":\"future\"}",
          notJson,
          badLevel,
          "after"
        ]
      quoted line = "'" <> line <> "'"
      failing = mkTestBuildDrv shell outPath ("printf '%s\\n' " <> T.unwords (map quoted written) <> "; exit 3")
      tailOf count lines_ = "\nLast " <> count <> " log lines:\n" <> lines_ <> "For full logs, run:\n  nix-store -l " <> storePathToText defaultStoreDir testDrvPath
  sequence
    [ runTestM "a builder's JSON log messages are shown as upstream shows them and are no lines of its build log or of a failed build's tail" $ do
        forceRemoveIfExists tmpStore
        events <- newIORef []
        let record event = atomicModifyIORef' events (\earlier -> (event : earlier, ()))
            logger = (textLogger (\level message -> record (Left (level, message))) (record . Right)) {logBuildDisplay = OmitsBuildLog}
            build store = buildDerivation (defaultBuildConfig (stDir store)) store {stLogger = logger} failing testDrvPath
        result <- bracket (openStore testLogger (StoreDir tmpStore)) closeStore build `finally` forceRemoveIfExists tmpStore
        recorded <- reverse <$> readIORef events
        pure $
          assertEqual
            "what the logger was given"
            [ Right "before",
              Left (LevelInfo, "shown"),
              Left (LevelInfo, "fetching..."),
              Left (LevelError, "bad JSON log message from the derivation builder: [json.exception.parse_error.101] parse error at line 1, column 1: syntax error while parsing value - invalid literal; last read: 'g'"),
              Right (TE.encodeUtf8 notJson),
              Left (LevelWarn, "warning: unable to handle a JSON message from the derivation builder: Expected JSON value to be an unsigned integral number but it is of type 'string': \"high\""),
              Right (TE.encodeUtf8 badLevel),
              Right "after"
            ]
            recorded
            `andThen` assertEqual
              "the failure"
              (failedText (exitedMessage testDrvPath 3 [outPath] <> tailOf "4" ("> before\n> " <> notJson <> "\n> " <> badLevel <> "\n> after\n")) 3)
              result
    ]

-- | The store, its builds writing their lines to a handle, as a build log
-- with every escape dropped, and its other reports going where they went.
buildLogTo :: Handle -> Store -> Store
buildLogTo handle store = store {stLogger = plainLogger (logAt (stLogger store)) (logBuildLine (handleLogger DropEscapes handle))}

-- | What a build told its store's logger.
data Reported
  = -- | A message.
    ReportedMessage !Text
  | -- | A line its builder wrote.
    ReportedLine !BS.ByteString
  | -- | An activity started.
    ReportedStart !ActivityStart
  | -- | The activity stopped.
    ReportedStop
  deriving (Eq, Show)

-- | What a logger was told, as a test keeps it.
data Said
  = -- | A message at a level.
    SaidMessage !Level !Text
  | -- | An error's record at a level, laid out as upstream's logger lays
    -- one out.
    SaidError !Level !Text
  | -- | An activity started, by the logger of the one given if any.
    SaidStart !(Maybe ActivityStart) !ActivityStart
  | -- | An activity stopped.
    SaidStop !ActivityStart
  deriving (Eq, Show)

-- | A logger that keeps what it is told, and what it has kept, in order.
sayingLogger :: IO (Logger, IO [Said])
sayingLogger = do
  said <- newIORef []
  let keep event = atomicModifyIORef' said (\earlier -> (event : earlier, ()))
      startWithin enclosing start = Started (const (pure ())) (startWithin (Just start)) (keep (SaidStop start)) <$ keep (SaidStart enclosing start)
      logger =
        (textLogger (\level -> keep . SaidMessage level) (const (pure ())))
          { logErrorInfo = \level -> keep . SaidError level . TE.decodeUtf8Lenient,
            logActivity = startWithin Nothing
          }
  pure (logger, reverse <$> readIORef said)

-- | Whether a report is a message.
isMessage :: Reported -> Bool
isMessage = \case
  ReportedMessage _ -> True
  _ -> False

-- | The lines a builder's output makes when it is read in the chunks
-- given.
logLinesOf :: [BS.ByteString] -> [BS.ByteString]
logLinesOf chunks =
  let (pending, completed) = mapAccumL (\partial chunk -> swap (feedBuildLog partial chunk)) emptyPendingLine chunks
   in concat completed <> maybeToList (endBuildLog pending)

-- | Upstream's build-log line discipline, as a buffer, a cursor in it and a
-- carriage return awaiting the byte after it: the oracle the builder's
-- line splitting is held to.  A line feed, or the end of the output with
-- any byte in the buffer, ends the line at the cursor.
upstreamLogLines :: [Word8] -> [[Word8]]
upstreamLogLines = go False [] 0
  where
    go _ line pos [] = [take pos line | not (null line)]
    go returned line pos (byte : rest)
      | byte == logCarriageReturn = go True line cursor rest
      | byte == logLineFeed = take cursor line : go False [] 0 rest
      | otherwise = go False (take cursor line <> [byte] <> drop (cursor + 1) line) (cursor + 1) rest
      where
        cursor
          | returned && byte /= logLineFeed = 0
          | otherwise = pos

-- | Upstream's terminal filter at the unlimited width its logger passes
-- (@filterANSIEscapes@, @eatEscape@ and @charWidthUTF8Helper@ in
-- terminal.cc at 2.36.0), given the columns a code point takes: the
-- oracle the build log's filter is held to.  Handed the columns
-- widecharwidth's header gives ('headerColumns') rather than the
-- library's table, it holds the filter's reading of escapes, tabs and
-- UTF-8 to upstream's on its own; a test of its own holds the table to
-- the header for every code point.
upstreamFilterEscapes :: (Int -> Int) -> EscapeFilter -> [Word8] -> [Word8]
upstreamFilterEscapes columnsOf escapes = go 0
  where
    filterAll = escapes == DropEscapes
    go :: Int -> [Word8] -> [Word8]
    go _ [] = []
    go w bytes@(byte : rest)
      | byte == logEscape =
          let (escapeBytes, final, after) = escape rest
           in (if not filterAll && final == Just logSgrFinal then byte : escapeBytes else []) <> go w after
      | byte == logTab =
          let spaces = 1 + (8 - (w + 1) `mod` 8) `mod` 8
           in replicate spaces 0x20 <> go (w + spaces) rest
      | byte == logCarriageReturn || byte == logBell = go w rest
      | otherwise =
          let (width, size) = charWidth byte rest
           in take size bytes <> go (w + width) (drop size bytes)
    escape (next : rest)
      | next == logCsi =
          let (parameters, afterParameters) = span (\b -> b >= 0x30 && b <= 0x3F) rest
              (intermediates, afterIntermediates) = span (\b -> b >= 0x20 && b <= 0x2F) afterParameters
           in case afterIntermediates of
                final : after
                  | final >= 0x40 && final <= 0x7E -> (next : parameters <> intermediates <> [final], Just final, after)
                _ -> (next : parameters <> intermediates, Nothing, afterIntermediates)
      | next == logOsc =
          let (command, ended) = break (\b -> b == logEscape || b == logBell) rest
           in case ended of
                end : backslash : after
                  | end == logEscape && backslash == logBackslash -> (next : command <> [end, backslash], Nothing, after)
                end : after -> (next : command <> [end], Nothing, after)
                [] -> (next : command, Nothing, [])
      | next >= 0x40 && next <= 0x5F = ([next], Nothing, rest)
    escape rest = ([], Nothing, rest)
    charWidth :: Word8 -> [Word8] -> (Int, Int)
    charWidth lead rest
      | lead .&. 0x80 == 0 = (columnsOf (fromIntegral lead), 1)
      | lead .&. 0xE0 == 0xC0 = decode 2 0x800 1 (fromIntegral (lead .&. 0x1F)) rest
      | lead .&. 0xF0 == 0xE0 = decode 3 0x10000 1 (fromIntegral (lead .&. 0x0F)) rest
      | lead .&. 0xF8 == 0xF0 = decode 4 0x110000 1 (fromIntegral (lead .&. 0x07)) rest
      | otherwise = (1, 1)
    decode :: Int -> Int -> Int -> Int -> [Word8] -> (Int, Int)
    decode size limit index codePoint following
      | index == size = (if codePoint < limit then columnsOf codePoint else size, size)
      | next : more <- following, next .&. 0xC0 == 0x80 = decode size limit (index + 1) (codePoint `shiftL` 6 .|. fromIntegral (next .&. 0x3F)) more
      | otherwise = (index, index)

-- | The control bytes the build-log tests write and read: line feed,
-- carriage return, escape, tab, bell, the @[@ and @m@ a colour sequence
-- opens and ends with, and the @]@ an operating system command opens
-- with and the backslash that ends one after an ESC.
logLineFeed, logCarriageReturn, logEscape, logTab, logBell, logCsi, logSgrFinal, logOsc, logBackslash :: Word8
logLineFeed = 0x0A
logCarriageReturn = 0x0D
logEscape = 0x1B
logTab = 0x09
logBell = 0x07
logCsi = 0x5B
logSgrFinal = 0x6D
logOsc = 0x5D
logBackslash = 0x5C

-- | The builder hands a Windows build a fixed SOURCE_DATE_EPOCH
-- (1980-01-01), the reproducible-builds.org convention that
-- determinism-aware tools (ld's PE timestamp, gcc's __DATE__) honor, and a
-- Linux or macOS build none, as upstream's builder sets none.  Proven
-- behaviorally: a build that echoes the variable into $out must see the
-- pinned value on Windows and find the variable unset elsewhere.
testSourceDateEpochIO :: IO [Bool]
testSourceDateEpochIO = do
  putStrLn "builder/source-date-epoch"
  withTempStore $ \store -> do
    let storeDir = stDir store
        outPath = StorePath (T.replicate 31 "0" <> "5") "sde-probe"
        (builder, args)
          | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo %SOURCE_DATE_EPOCH%>%out%"])
          | otherwise = ("/bin/sh", ["-c", "echo \"${SOURCE_DATE_EPOCH-unset}\" > $out"])
        drv =
          Derivation
            { drvOutputs =
                [ DerivationOutput
                    { doName = "out",
                      doPath = outPath,
                      doHashAlgo = "",
                      doHash = ""
                    }
                ],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = builder,
              drvArgs = args,
              drvEnv = Map.empty
            }
    let config = defaultBuildConfig storeDir
    result <- buildDerivation config store drv testDrvPath
    case result of
      BuildFailure msg code ->
        sequence
          [ runTest "SOURCE_DATE_EPOCH build succeeds" $
              Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
          ]
      BuildSuccess sp -> do
        content <- TIO.readFile (storePathToFilePath storeDir sp)
        sequence
          [ runTest "builder pins SOURCE_DATE_EPOCH to 1980-01-01 on Windows and sets none elsewhere" $
              if SI.os == "mingw32"
                then
                  if "315532800" `T.isInfixOf` content
                    then Pass
                    else Fail ("unexpected content: " <> T.pack (show content))
                else assertEqual "SOURCE_DATE_EPOCH" "unset" (T.strip content)
          ]

-- | The flag that makes the test binary a builder that writes the
-- environment it is started with, and its payload to @$out@.
environmentChildFlag :: String
environmentChildFlag = "--environment-child"

-- | What 'environmentChild' writes to @$out@, which a fixed-output build is
-- held to the hash of.
environmentPayload :: BS.ByteString
environmentPayload = "environment payload\n"

-- | Write the environment, a @name=value@ line to each variable, by name,
-- to the file named, and 'environmentPayload' to @$out@.  A program that is
-- no shell adds no variable of its own, as a shell adds @PWD@ and
-- @SHLVL@ among others, so what it reads is what the builder was given.
environmentChild :: FilePath -> IO ()
environmentChild record = do
  out <- lookupEnv "out"
  environment <- getEnvironment
  case out of
    Just path -> do
      BS.writeFile path environmentPayload
      BS8.writeFile record (BS8.unlines [BS8.pack (name <> "=" <> value) | (name, value) <- sort environment])
    Nothing -> exitFailure

-- | The environment a Linux or macOS build is given, as a builder that is
-- no shell reads it: upstream's variables, the derivation's own placed as
-- upstream places them, and nothing else, and a shell's first argument.
testBuildEnvironmentIO :: IO [Bool]
testBuildEnvironmentIO = do
  putStrLn "builder/environment-build"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else withTempStore $ \store -> withTestShell $ \shell -> do
      self <- getExecutablePath >>= Spawn.filePathBytes
      tmpBase <- getTemporaryDirectory
      let recordDir = tmpBase </> "nova-nix-test-build-environment-record"
          record = recordDir </> "environment"
          config = defaultBuildConfig (stDir store)
          outAt letter = StorePath (T.replicate 31 "n" <> T.singleton letter) "environment"
          ordinaryFields = ("", "")
          fixedFields = ("sha256", maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" environmentPayload))
          childDrv letter (algorithm, hash) variables =
            Derivation
              { drvOutputs = [DerivationOutput {doName = "out", doPath = outAt letter, doHashAlgo = algorithm, doHash = hash}],
                drvInputDrvs = Map.empty,
                drvInputSrcs = [],
                drvPlatform = currentPlatform,
                drvBuilder = self,
                drvArgs = [BS8.pack environmentChildFlag, BS8.pack record],
                drvEnv = Map.fromList [(name, BS8.pack value) | (name, value) <- variables]
              }
          -- What a build of this output is told, as upstream tells it, with
          -- these variables in place of what they are otherwise.
          told letter changes =
            let dir = buildDirFor (stDir store) (outAt letter)
             in Map.union (Map.fromList changes) . Map.fromList $
                  [(name, dir) | name <- ["NIX_BUILD_TOP", "PWD", "TEMP", "TEMPDIR", "TMP", "TMPDIR"]]
                    <> [ ("HOME", "/homeless-shelter"),
                         ("NIX_BUILD_CORES", show (bcCores config)),
                         ("NIX_LOG_FD", "2"),
                         ("NIX_STORE", unStoreDir (stDir store)),
                         ("PATH", "/path-not-set"),
                         ("TERM", "xterm-256color")
                       ]
          readRecord bytes = Map.fromList [(name, drop 1 value) | line <- lines (BS8.unpack bytes), let (name, value) = break (== '=') line]
          -- What the child's own runtime adds to its environment as it
          -- starts, which the builder is not given: macOS's CoreFoundation
          -- sets its text encoding in any process that loads it, as this
          -- test executable, the builder here, does.
          startupAdded = ["__CF_USER_TEXT_ENCODING" | SI.os == "darwin"]
          -- The environment the builder read, but for the output it was
          -- given, which is where it wrote, and is named in the store.
          check label drv expected = runTestM label $ do
            result <- buildDerivation config store drv testDrvPath
            case result of
              BuildFailure msg code -> pure (Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
              BuildSuccess _ -> do
                environment <- readRecord <$> BS.readFile record
                pure (assertEqual "the environment" expected (foldr Map.delete environment ("out" : startupAdded)) `andThen` assertEqual "an output to write" True (Map.member "out" environment))
          derived =
            [ ("HOME", "/derivation/home"),
              ("PATH", "/derivation/path"),
              ("NIX_STORE", "/derivation/store"),
              ("NIX_BUILD_CORES", "99"),
              ("SOURCE_DATE_EPOCH", "1"),
              ("TMPDIR", "/derivation/tmp"),
              ("NIX_BUILD_TOP", "/derivation/top"),
              ("PWD", "/derivation/pwd"),
              ("TERM", "dumb"),
              ("NIX_LOG_FD", "7")
            ]
          ambient = "NOVA_NIX_TEST_ENVIRONMENT"
      bracket_ (forceRemoveIfExists recordDir *> createDirectoryIfMissing True recordDir) (forceRemoveIfExists recordDir) $
        sequence
          [ check "an ordinary build is given upstream's variables and no other, the working directory among them" (childDrv '1' ordinaryFields []) (told '1' []),
            check "a fixed-output build is also told its output is checked" (childDrv '2' fixedFields []) (told '2' [("NIX_OUTPUT_CHECKED", "1")]),
            check
              "a derivation's variables win over the builder's defaults, and lose to the build directory's, the log descriptor and the terminal"
              (childDrv '3' ordinaryFields derived)
              (told '3' [("HOME", "/derivation/home"), ("PATH", "/derivation/path"), ("NIX_STORE", "/derivation/store"), ("NIX_BUILD_CORES", "99"), ("SOURCE_DATE_EPOCH", "1")]),
            -- The terminal is set after the impure variables, so the
            -- ambient one is not passed, and another variable named is.
            withEnvVar "TERM" "dumb" . withEnvVar ambient "ambient" $
              check
                "an impure variable of a fixed-output build is passed, but for those the environment sets last"
                (childDrv '4' fixedFields [("impureEnvVars", "TERM " <> ambient)])
                (told '4' [("NIX_OUTPUT_CHECKED", "1"), ("impureEnvVars", "TERM " <> ambient), (ambient, "ambient")]),
            -- A shell run with a script and no operand names itself, in $0,
            -- by the first argument it was started with.
            runTestM "a shell builder reads its own name as its program's base name" $ do
              result <- buildDerivation config store (mkTestBuildDrv shell (outAt '5') "echo \"$0\" > $out") testDrvPath
              case result of
                BuildSuccess sp -> do
                  written <- BS.readFile (storePathToFilePath (stDir store) sp)
                  pure (assertEqual "$0" (Just (BS8.pack (takeFileName (T.unpack shell)))) (listToMaybe (BS8.words written)))
                BuildFailure msg code -> pure (Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
          ]

-- | A builder is told the configured cores in NIX_BUILD_CORES, and a
-- derivation attribute of that name wins over the setting, as upstream's
-- initEnv sets the variable before it copies the derivation's environment.
-- Proven behaviorally: each build echoes the variable into $out.
testBuildCoresIO :: IO [Bool]
testBuildCoresIO = do
  putStrLn "builder/nix-build-cores"
  withTempStore $ \store -> do
    let storeDir = stDir store
        -- cmd reads a digit just before ">" as a handle to redirect, so
        -- the redirection comes first.
        (builder, args)
          | SI.os == "mingw32" = ("cmd.exe", ["/c", ">%out% echo %NIX_BUILD_CORES%"])
          | otherwise = ("/bin/sh", ["-c", "echo $NIX_BUILD_CORES > $out"])
        probe hashTail name env =
          Derivation
            { drvOutputs =
                [ DerivationOutput
                    { doName = "out",
                      doPath = StorePath (T.replicate 31 "0" <> hashTail) name,
                      doHashAlgo = "",
                      doHash = ""
                    }
                ],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = builder,
              drvArgs = args,
              drvEnv = env
            }
    let config = (defaultBuildConfig storeDir) {bcCores = 7}
        echoed drv = do
          result <- buildDerivation config store drv testDrvPath
          case result of
            BuildFailure msg code -> pure (Left ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
            BuildSuccess sp -> Right . T.strip <$> TIO.readFile (storePathToFilePath storeDir sp)
    configured <- echoed (probe "6" "cores-probe" Map.empty)
    attribute <- echoed (probe "7" "cores-attr-probe" (Map.singleton "NIX_BUILD_CORES" "3"))
    sequence
      [ runTest "a builder's NIX_BUILD_CORES is the configured cores" $
          assertEqual "configured" (Right "7") configured,
        runTest "a derivation's own NIX_BUILD_CORES wins over the setting" $
          assertEqual "attribute" (Right "3") attribute
      ]

-- | Upstream's default for cores, piece by piece: the three kernel files
-- as getMaxCPU and glibc's getmntent read them, the reads chained as
-- getMaxCPU chains them over an in-memory map, and getDefaultCores's
-- choice.
testBuildCores :: IO [Bool]
testBuildCores = do
  putStrLn "builder/cores"
  let mountLine dir = "cgroup2 " <> dir <> " cgroup2 rw,nosuid,nodev,noexec,relatime 0 0\n"
      -- How the kernel writes a mount point (seq_path_root in
      -- show_vfsmnt, fs/proc_namespace.c): each of space, tab, newline
      -- and backslash as a backslash and three octal digits.
      kernelEscape = BS.concatMap (\byte -> if byte `BS.elem` " \t\n\\" then octalEscape byte else BS.singleton byte)
      octalEscape byte = BS8.pack ('\\' : [intToDigit (fromIntegral ((byte `shiftR` bits) .&. 7)) | bits <- [6, 3, 0]])
      -- Mount points weighted toward the bytes an escape is made of, so
      -- a literal backslash before octal digits turns up.
      genMountPoint = BS.pack <$> QC.resize 48 (QC.listOf1 (QC.frequency [(3, QC.choose (1, 255)), (2, QC.elements (BS.unpack " \t\n\\0123467#"))]))
      property prop = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      -- A long device name pushes the type toward the end of getmntent's
      -- 4095-byte line.
      mountAfter deviceLength = Cores.cgroup2MountPoint (BS.replicate deviceLength 0x61 <> " /m cgroup2 rw 0 0\n")
      unifiedGroup = "0::/user.slice/build.scope\n"
      cpuMaxPath = "/sys/fs/cgroup//user.slice/build.scope/cpu.max"
      machine =
        Map.fromList
          [ ("/proc/mounts", "proc /proc proc rw 0 0\n" <> mountLine "/sys/fs/cgroup"),
            ("/proc/self/cgroup", unifiedGroup),
            (cpuMaxPath, "300000 100000\n")
          ]
      limitOver files = runIdentity (Cores.cgroupCoreLimit (\path -> Identity (Map.lookup path (Map.mapKeys asciiPath files))))
  sequence
    [ -- /proc/mounts, as getmntent reads it.
      runTest "the cgroup2 mount point is found among /proc/mounts' lines" $
        assertEqual "mount" (Just "/sys/fs/cgroup") (Cores.cgroup2MountPoint ("proc /proc proc rw 0 0\ncgroup /sys/fs/cgroup/cpu cgroup rw,cpu 0 0\n" <> mountLine "/sys/fs/cgroup")),
      runTest "the first of two cgroup2 mounts is the one" $
        assertEqual "first" (Just "/a") (Cores.cgroup2MountPoint (mountLine "/a" <> mountLine "/b")),
      runTest "no cgroup2 mount is none, a cgroup v1 mount included" $
        assertEqual "none" Nothing (Cores.cgroup2MountPoint "cgroup /sys/fs/cgroup/cpu cgroup rw,cpu 0 0\nproc /proc proc rw 0 0\n"),
      runTest "a mount point's escapes are decoded as glibc decodes them" $
        assertEqual "escapes" (Just "/a b\tc\nd\\e\\f") (Cores.cgroup2MountPoint (mountLine "/a\\040b\\011c\\012d\\134e\\\\f")),
      runTest "an escape glibc does not decode stays as written" $
        assertEqual "unknown-escape" (Just "/a\\043b\\0") (Cores.cgroup2MountPoint (mountLine "/a\\043b\\0")),
      runTest "comment and blank lines are skipped, and fields split at runs of spaces and tabs" $
        assertEqual "lines" (Just "/real") (Cores.cgroup2MountPoint " \t# c /commented cgroup2 rw 0 0\n\n \t\n\t cgroup2 \t /real\t\tcgroup2  rw 0 0\n"),
      runTest "a line is read only as far as the 4095 bytes getmntent holds" $
        assertEqual "line-limit" (Just "/m", Nothing) (mountAfter 4084, mountAfter 4085),
      runTestM "decoding inverts the kernel's escaping of a mount point" $
        property $
          QC.forAll genMountPoint $
            \dir -> Cores.cgroup2MountPoint (mountLine (kernelEscape dir)) QC.=== Just dir,
      -- /proc/self/cgroup, as getCgroups reads it.
      runTest "a cgroup v2 line is the hierarchy with no name" $
        assertEqual "v2" (Just (Map.singleton "" "/user.slice/build.scope")) (Cores.parseCgroups unifiedGroup),
      runTest "each line is keyed by its controllers, a name= prefix dropped" $
        assertEqual
          "hybrid"
          (Just (Map.fromList [("cpu,cpuacct", "/a"), ("systemd", "/b"), ("", "/c")]))
          (Cores.parseCgroups "4:cpu,cpuacct:/a\n1:name=systemd:/b\n0::/c\n"),
      runTest "a later line replaces an earlier one of the same name" $
        assertEqual "later" (Just (Map.singleton "" "/second")) (Cores.parseCgroups "0::/first\n1:name=:/second\n"),
      runTest "blank lines are skipped, and a path may hold a colon" $
        assertEqual "colon" (Just (Map.singleton "" "/a:b")) (Cores.parseCgroups "\n0::/a:b\n\n"),
      runTest "a line the regex does not match makes the whole file unread" $
        assertEqual
          "malformed"
          (replicate 5 Nothing)
          (map Cores.parseCgroups ["0::/ok\n0:/one-colon\n", "x::/letter\n", "::/no-id\n", "1a::/mixed\n", "0::/carriage\r\n"]),
      -- cpu.max, as getMaxCPU reads it.
      runTest "a cpu.max quota of max is no limit" $
        assertEqual "max" Nothing (Cores.cpuMaxCores "max 100000\n"),
      runTest "a quota is its periods rounded up" $
        assertEqual "quota" [Just 2, Just 2, Just 1, Just 0, Just 2148] (map Cores.cpuMaxCores ["200000 100000\n", "150000 100000\n", "50000 100000\n", "0 100000\n", "2147483647 1000000"]),
      runTest "the division is upstream's single-precision one" $
        assertEqual "float" (Just 20) (Cores.cpuMaxCores "20000001 1000000\n"),
      runTest "anything but two decimal tokens, a quota past int and a period of 0 are no limit" $
        assertEqual
          "malformed"
          (replicate 7 Nothing)
          (map Cores.cpuMaxCores ["", "100000\n", "1 2 3\n", "abc 100000\n", "+5 100000\n", "2147483648 100000\n", "100000 0\n"]),
      -- The x86-64 level libcpuid 0.8.1 gives the registers, which upstream
      -- reads as feature_level at 2.34.9 and 2.36.0: a level is reached
      -- when the last feature its list names is there (SSE2, SSSE3,
      -- OSXSAVE and AVX512VL), whatever the others, up to the first that is
      -- not, for four vendors in long mode alone.
      runTest "the x86-64 level is libcpuid's: the last feature of each level's list, up to the first missing, for four vendors in long mode" $
        let -- A vendor's name as leaf 0 spells it in EBX, EDX and ECX, four
            -- bytes in each, the first lowest.
            vendor name =
              let word offset = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index name (offset + i))) 0 [0 .. 3]
               in (word 0, word 4, word 8)
            intel = vendor "GenuineIntel"
            longMode = bit 29
            sse2 = bit 26
            ssse3 = bit 9
            osxsave = bit 27
            avx512vl = bit 31
            registers (ebx, edx, ecx) leaf1Ecx leaf1Edx leaf7Ebx extended = Cores.x86_64LevelOf (Cores.CpuidRegisters ebx edx ecx leaf1Ecx leaf1Edx leaf7Ebx extended)
         in assertEqual
              "levels"
              [X86_64V1, X86_64V2, X86_64V3, X86_64V4, NoX86_64Level, NoX86_64Level, X86_64V1, X86_64V1, NoX86_64Level]
              [ registers intel 0 sse2 0 longMode,
                registers intel ssse3 sse2 0 longMode,
                registers intel (ssse3 .|. osxsave) sse2 0 longMode,
                registers intel (ssse3 .|. osxsave) sse2 avx512vl longMode,
                registers intel (ssse3 .|. osxsave) sse2 avx512vl 0,
                registers intel (ssse3 .|. osxsave) 0 avx512vl longMode,
                registers intel osxsave sse2 avx512vl longMode,
                -- Every leaf 1 ECX feature but SSSE3: SSE3, POPCNT, SSE4.1
                -- and SSE4.2 among them.
                registers intel (complement ssse3) sse2 0 longMode,
                registers (0, 0, 0) 0 0 0 0
              ]
              `andThen` assertEqual
                "vendors"
                [X86_64V4, X86_64V4, X86_64V4, NoX86_64Level, NoX86_64Level]
                [registers (vendor name) (ssse3 .|. osxsave) sse2 avx512vl longMode | name <- ["AuthenticAMD", "HygonGenuine", "CentaurHauls", "VIA VIA VIA ", "GenuineIotel"]],
      -- The reads, in upstream's order.
      runTest "the limit is the cpu.max of the unnamed group under the first cgroup2 mount, joined as upstream joins them" $
        assertEqual "limit" (Just 3) (limitOver machine),
      runTest "a missing file, an empty group path, no unnamed group, a malformed line and max are each no limit" $
        assertEqual
          "steps"
          (replicate 7 Nothing)
          [ limitOver (Map.delete "/proc/mounts" machine),
            limitOver (Map.delete "/proc/self/cgroup" machine),
            limitOver (Map.delete cpuMaxPath machine),
            limitOver (Map.insert "/proc/self/cgroup" "0::\n" (Map.insert "/sys/fs/cgroup//cpu.max" "500000 100000\n" machine)),
            limitOver (Map.insert "/proc/self/cgroup" "1:name=systemd:/user.slice/build.scope\n" machine),
            limitOver (Map.insert "/proc/self/cgroup" (unifiedGroup <> "garbage\n") machine),
            limitOver (Map.insert cpuMaxPath "max 100000\n" machine)
          ],
      -- getDefaultCores.
      runTest "the default is a positive limit, else the hardware count raised to 1" $
        assertEqual "default" [3, 8, 8, 1] [Cores.defaultCores (Just 3) 8, Cores.defaultCores Nothing 8, Cores.defaultCores (Just 0) 8, Cores.defaultCores Nothing 0],
      hardwareCase
    ]
  where
    -- getconf answers _NPROCESSORS_ONLN by calling sysconf with that name,
    -- in glibc and on macOS alike.  Windows has neither.
    hardwareCase
      | SI.os == "mingw32" = True <$ putStrLn "  SKIP  the hardware count is sysconf's: Windows has no sysconf"
      | otherwise =
          runTestM "the hardware count is sysconf's _NPROCESSORS_ONLN, as getconf reports it" $ do
            reported <- Proc.readProcess "getconf" ["_NPROCESSORS_ONLN"] ""
            assertEqual "getconf" (readMaybe (filter (/= '\n') reported)) . Just <$> Cores.hardwareConcurrency

-- | The child's environment is the build environment plus the ambient
-- allowlist, nothing else.  Proven behaviorally at both ends: an ambient
-- canary set in the test process must not reach a build, and the four
-- temp-directory names must all point at the same build-owned directory.
testScrubbedBuildEnvIO :: IO [Bool]
testScrubbedBuildEnvIO = do
  putStrLn "builder/scrubbed-env"
  withTempStore $ \store -> do
    let storeDir = stDir store
        probeDrv name suffix (builder, args) =
          Derivation
            { drvOutputs =
                [ DerivationOutput
                    { doName = "out",
                      doPath = StorePath (T.replicate 31 "0" <> suffix) name,
                      doHashAlgo = "",
                      doHash = ""
                    }
                ],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = builder,
              drvArgs = args,
              drvEnv = Map.empty
            }
        canaryDrv =
          probeDrv "env-canary" "6" $
            if SI.os == "mingw32"
              then ("cmd.exe", ["/c", "echo %NOVA_NIX_TEST_CANARY%>%out%"])
              else ("/bin/sh", ["-c", "echo \"${NOVA_NIX_TEST_CANARY-scrubbed}\" > $out"])
        quartetDrv =
          probeDrv "temp-quartet" "7" $
            if SI.os == "mingw32"
              then ("cmd.exe", ["/c", "if \"%TMPDIR%\"==\"%TEMPDIR%\" if \"%TMPDIR%\"==\"%TMP%\" if \"%TMPDIR%\"==\"%TEMP%\" if not \"%TMPDIR%\"==\"\" echo quartet-ok>%out%"])
              else ("/bin/sh", ["-c", "[ -n \"$TMPDIR\" ] && [ \"$TMPDIR\" = \"$TEMPDIR\" ] && [ \"$TMPDIR\" = \"$TMP\" ] && [ \"$TMPDIR\" = \"$TEMP\" ] && echo quartet-ok > $out"])
    let config = defaultBuildConfig storeDir
    setEnv "NOVA_NIX_TEST_CANARY" "ambient-leak"
    canaryResult <- buildDerivation config store canaryDrv testDrvPath
    unsetEnv "NOVA_NIX_TEST_CANARY"
    quartetResult <- buildDerivation config store quartetDrv testDrvPath
    sequence
      [ runTestM "an undeclared ambient variable does not reach a build" $
          case canaryResult of
            BuildFailure msg code -> pure (Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
            BuildSuccess sp -> do
              content <- TIO.readFile (storePathToFilePath storeDir sp)
              pure $
                if "ambient-leak" `T.isInfixOf` content
                  then Fail ("ambient canary leaked into the build: " <> T.pack (show content))
                  else Pass,
        runTestM "all four temp names point at the build directory" $
          case quartetResult of
            BuildFailure msg code -> pure (Fail ("quartet disagreed or build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg))
            BuildSuccess sp -> do
              content <- TIO.readFile (storePathToFilePath storeDir sp)
              pure $
                if "quartet-ok" `T.isInfixOf` content
                  then Pass
                  else Fail ("unexpected content: " <> T.pack (show content))
      ]

-- | A gzip-compressed tar archive of these entries.
gzipArchive :: [TarEntry.Entry] -> BL.ByteString
gzipArchive = GZip.compress . Tar.write

-- | A test archive's link target.  The targets the tests pass are short
-- literals, so encoding one cannot fail; 'error' marks a setup bug, not a
-- test failure.
linkOrDie :: FilePath -> TarEntry.LinkTarget
linkOrDie t =
  fromMaybe (error ("test link target: " ++ t)) (TarEntry.toLinkTarget t)

tarExecFile :: FilePath -> BL.ByteString -> TarEntry.Entry
tarExecFile p content = (tarFile p content) {TarEntry.entryPermissions = 0o755}

tarHardLink :: FilePath -> FilePath -> TarEntry.Entry
tarHardLink p target =
  TarEntry.simpleEntry (tarPathOrDie False p) (Tar.HardLink (linkOrDie target))

tarSymLink :: FilePath -> FilePath -> TarEntry.Entry
tarSymLink p target =
  TarEntry.simpleEntry (tarPathOrDie False p) (Tar.SymbolicLink (linkOrDie target))

-- | A pax global header (type @g@) holding @records@, the entry
-- @git archive@ opens GitHub's archives with to carry the commit id.
tarPaxGlobalHeader :: BL.ByteString -> TarEntry.Entry
tarPaxGlobalHeader records =
  TarEntry.simpleEntry (tarPathOrDie False "pax_global_header") (Tar.OtherEntryType 'g' records (BL.length records))

-- | Step 3 of the ladder: @builtin:unpack@, the stage-0 seed extractor.
-- Two gzip-compressed tar archives sharing a top-level directory are
-- extracted into ONE output: regular files, an executable, a hardlink and
-- a relative symlink (both materialized as copies), and a file at the
-- archive root whose name begins with a dot.  A second build proves
-- cross-archive file collisions fail loudly, and further builds that a
-- parent-climbing (..) entry and drive-rooted file, symlink, and hardlink
-- paths are all rejected.  Members @omit@ names are left out, and an
-- @omit@ path no archive holds, or one outside the archive, fails the
-- build.
testUnpackBuildIO :: IO [Bool]
testUnpackBuildIO = do
  putStrLn "builder/unpack-seed-archives"
  tmpBase0 <- getTemporaryDirectory
  if ' ' `elem` tmpBase0
    then do
      -- The srcs env is space-separated by the derivation contract (store
      -- paths never contain spaces), but these test archives live under
      -- TEMP: a spaced TEMP would fragment the paths and fail spuriously.
      putStrLn "  SKIP  unpack archive tests need a space-free TEMP dir"
      pure []
    else withTempStore $ \store -> do
      let storeDir = stDir store
      -- Archives live in the temp store under store-path names: the srcs
      -- env is store paths by contract, and runBuiltinUnpack insists on
      -- that - each entry is parsed and rendered through the
      -- build's store dir, which for these builds is the temp store.
      let archiveFile name = storePathToFilePath storeDir (StorePath (T.replicate 32 "0") name)
          archiveTools = archiveFile "pkg-tools.tar.gz"
          archiveData = archiveFile "pkg-data.tar.gz"
          archiveCollide = archiveFile "pkg-collide.tar.gz"
          archiveEscape = archiveFile "pkg-escape.tar.gz"
          archiveRootFile = archiveFile "pkg-root-file.tar.gz"
          archiveEscapeSymlink = archiveFile "pkg-escape-symlink.tar.gz"
          archiveEscapeHardlink = archiveFile "pkg-escape-hardlink.tar.gz"
          archiveDirLink = archiveFile "pkg-dirlink.tar.gz"
          archiveDirLinkBase = archiveFile "pkg-dirlink-base.tar.gz"
          archiveDirLinkCollide = archiveFile "pkg-dirlink-collide.tar.gz"
          archiveHardLinkCollide = archiveFile "pkg-hardlink-collide.tar.gz"
          archiveManyEntries = archiveFile "pkg-many-entries.tar.gz"
          archiveBigFile = archiveFile "pkg-big-file.tar.gz"
          archiveAmplify = archiveFile "pkg-amplify.tar.gz"
          archiveGitHub = archiveFile "repo-0123456.tar.gz"
      BL.writeFile archiveTools $
        gzipArchive
          [ tarDir "pkg",
            tarDir "pkg/bin",
            tarExecFile "pkg/bin/tool.exe" "tool-payload",
            tarHardLink "pkg/bin/tool-link.exe" "pkg/bin/tool.exe",
            tarSymLink "pkg/bin/sh.exe" "tool.exe"
          ]
      BL.writeFile archiveData $
        gzipArchive
          [ tarDir "pkg",
            tarDir "pkg/share",
            tarFile "pkg/share/data.txt" "shared-data",
            tarFile ".hidden" "dot-file"
          ]
      BL.writeFile archiveCollide $
        gzipArchive [tarFile "pkg/bin/tool.exe" "conflicting"]
      BL.writeFile archiveEscape $
        gzipArchive [tarFile "../evil.txt" "escape"]
      -- A leading '/' entry: rooted at the current drive.  tar stores paths with
      -- '/', so this is the on-disk form even of a Windows-native "\..." name.
      BL.writeFile archiveRootFile $
        gzipArchive [tarFile "/planted-abs.txt" "rooted-file"]
      -- Escaping link targets: '..' climbs above the archive root.  Unlike a
      -- rooted ('/') target, this builds portably - tar's toLinkTarget accepts a
      -- relative path on every host - so the real unpacker is exercised end to end.
      BL.writeFile archiveEscapeSymlink $
        gzipArchive [tarSymLink "sneaky-link.txt" "../escape-link-target.txt"]
      BL.writeFile archiveEscapeHardlink $
        gzipArchive [tarHardLink "sneaky-hardlink.txt" "../escape-hardlink-target.txt"]
      -- A directory symlink entry with a fresh destination: materialized
      -- by copying its target tree.
      BL.writeFile archiveDirLink $
        gzipArchive
          [ tarDir "realdir",
            tarFile "realdir/g.txt" "dir-link-payload",
            tarSymLink "dirlink" "realdir"
          ]
      -- Collisions: the first archive already provides pkg/, and a later
      -- archive's directory symlink/hardlink also lands at pkg.  The
      -- tree copy must hit the same collision guard as a regular entry,
      -- not silently merge - the merged result would depend on entry
      -- order.
      BL.writeFile archiveDirLinkBase $
        gzipArchive [tarDir "pkg", tarFile "pkg/original.txt" "original"]
      BL.writeFile archiveDirLinkCollide $
        gzipArchive
          [ tarDir "smuggle",
            tarFile "smuggle/extra.txt" "smuggled",
            tarSymLink "pkg" "smuggle"
          ]
      BL.writeFile archiveHardLinkCollide $
        gzipArchive
          [ tarDir "smuggle",
            tarFile "smuggle/extra.txt" "smuggled",
            tarHardLink "pkg" "smuggle"
          ]
      -- Budget probes, built against tiny caps injected via BuildConfig.
      BL.writeFile archiveManyEntries $
        gzipArchive [tarFile ("e" <> show i <> ".txt") "x" | i <- [1 :: Int .. 6]]
      BL.writeFile archiveBigFile $
        gzipArchive [tarFile "big.bin" (BL.replicate 100 55)]
      -- Two directory symlinks each re-copy the 40-byte payload: the
      -- copies must charge the budget like first-class content.
      BL.writeFile archiveAmplify $
        gzipArchive
          [ tarDir "base",
            tarFile "base/blob.bin" (BL.replicate 40 55),
            tarSymLink "dup1" "base",
            tarSymLink "dup2" "base"
          ]
      -- GitHub's archive of a commit: gzip over a tar that opens with a pax
      -- global header naming the commit, then one directory named for the
      -- repository and the commit.
      BL.writeFile archiveGitHub $
        gzipArchive
          [ tarPaxGlobalHeader "52 comment=0123456789abcdef0123456789abcdef01234567\n",
            tarDir "repo-0123456",
            tarDir "repo-0123456/src",
            tarFile "repo-0123456/src/main.c" "int main;"
          ]
      let -- srcs carries the canonical /nix/store spelling, as eval writes
          -- it; the physical archives live under the temp store dir.
          canonicalSrc file = case parseStorePath storeDir (T.pack file) of
            Just sp -> storePathToText defaultStoreDir sp
            Nothing -> T.pack file
          -- A builtin reads only its derivation's inputs, so each archive
          -- a build extracts is one of its input sources.
          inputSources = mapMaybe (parseStorePath storeDir . T.pack)
          mkUnpackDrv outP srcFiles =
            Derivation
              { drvOutputs =
                  [ DerivationOutput
                      { doName = "out",
                        doPath = outP,
                        doHashAlgo = "",
                        doHash = ""
                      }
                  ],
                drvInputDrvs = Map.empty,
                drvInputSrcs = inputSources srcFiles,
                drvPlatform = currentPlatform,
                drvBuilder = builtinUnpackBuilder,
                drvArgs = [],
                drvEnv =
                  Map.fromList
                    [(envSrcs, TE.encodeUtf8 (T.intercalate " " (map canonicalSrc srcFiles)))]
              }
          seedOut = StorePath (T.replicate 31 "0" <> "2") "unpack-seed"
          collideOut = StorePath (T.replicate 31 "0" <> "3") "unpack-collide"
          escapeOut = StorePath (T.replicate 31 "0" <> "4") "unpack-escape"
          rootFileOut = StorePath (T.replicate 31 "0" <> "5") "unpack-root-file"
          escapeSymlinkOut = StorePath (T.replicate 31 "0" <> "6") "unpack-escape-symlink"
          escapeHardlinkOut = StorePath (T.replicate 31 "0" <> "7") "unpack-escape-hardlink"
          dirLinkOut = StorePath (T.replicate 31 "0" <> "8") "unpack-dirlink"
          dirLinkCollideOut = StorePath (T.replicate 31 "0" <> "9") "unpack-dirlink-collide"
          hardLinkCollideOut = StorePath (T.replicate 30 "0" <> "10") "unpack-hardlink-collide"
          manyEntriesOut = StorePath (T.replicate 30 "0" <> "11") "unpack-entry-budget"
          bigFileOut = StorePath (T.replicate 30 "0" <> "12") "unpack-size-budget"
          amplifyOut = StorePath (T.replicate 30 "0" <> "13") "unpack-amplify-budget"
          gitHubOut = StorePath (T.replicate 30 "0" <> "14") "unpack-github-archive"
          omitOut = StorePath (T.replicate 30 "0" <> "15") "unpack-omit"
          omitMissingOut = StorePath (T.replicate 30 "0" <> "16") "unpack-omit-missing"
          omitEscapeOut = StorePath (T.replicate 30 "0" <> "17") "unpack-omit-escape"
          omitting members drv = drv {drvEnv = Map.insert envOmit (TE.encodeUtf8 members) (drvEnv drv)}
      let config = defaultBuildConfig storeDir
      registerPlanted
        store
        [ (sp, [])
        | sp <-
            inputSources
              [ archiveTools,
                archiveData,
                archiveCollide,
                archiveEscape,
                archiveRootFile,
                archiveEscapeSymlink,
                archiveEscapeHardlink,
                archiveDirLink,
                archiveDirLinkBase,
                archiveDirLinkCollide,
                archiveHardLinkCollide,
                archiveManyEntries,
                archiveBigFile,
                archiveAmplify,
                archiveGitHub
              ]
        ]
      seedResult <- buildDerivation config store (mkUnpackDrv seedOut [archiveTools, archiveData]) testDrvPath
      collideResult <- buildRecording config store (mkUnpackDrv collideOut [archiveTools, archiveCollide])
      escapeResult <- buildRecording config store (mkUnpackDrv escapeOut [archiveEscape])
      rootFileResult <- buildRecording config store (mkUnpackDrv rootFileOut [archiveRootFile])
      escapeSymlinkResult <- buildRecording config store (mkUnpackDrv escapeSymlinkOut [archiveEscapeSymlink])
      escapeHardlinkResult <- buildRecording config store (mkUnpackDrv escapeHardlinkOut [archiveEscapeHardlink])
      dirLinkResult <- buildDerivation config store (mkUnpackDrv dirLinkOut [archiveDirLink]) testDrvPath
      dirLinkCollideResult <- buildRecording config store (mkUnpackDrv dirLinkCollideOut [archiveDirLinkBase, archiveDirLinkCollide])
      hardLinkCollideResult <- buildRecording config store (mkUnpackDrv hardLinkCollideOut [archiveDirLinkBase, archiveHardLinkCollide])
      let tinyBudget bytes entries =
            config {bcUnpackLimits = UnpackLimits {ulMaxBytes = bytes, ulMaxEntries = entries}}
      manyEntriesResult <- buildRecording (tinyBudget 1000000 4) store (mkUnpackDrv manyEntriesOut [archiveManyEntries])
      bigFileResult <- buildRecording (tinyBudget 64 1000) store (mkUnpackDrv bigFileOut [archiveBigFile])
      amplifyResult <- buildRecording (tinyBudget 100 1000) store (mkUnpackDrv amplifyOut [archiveAmplify])
      -- This process's own read of the archive, were it still open, would
      -- lock it against a write; on Windows it keeps the file from being
      -- deleted too.  Opened at once, before a collection could finalize
      -- such a read.
      amplifyClosed <- try (withBinaryFile archiveAmplify ReadWriteMode (const (pure ())))
      gitHubResult <- buildDerivation config store (mkUnpackDrv gitHubOut [archiveGitHub]) testDrvPath
      omitResult <- buildDerivation config store (omitting "pkg/bin/tool-link.exe ./.hidden" (mkUnpackDrv omitOut [archiveTools, archiveData])) testDrvPath
      omitMissingResult <- buildRecording config store (omitting "pkg/bin/tool-link.exe pkg/bin/absent.exe" (mkUnpackDrv omitMissingOut [archiveTools]))
      omitEscapeResult <- buildRecording config store (omitting "../evil.txt" (mkUnpackDrv omitEscapeOut [archiveTools]))
      seedChecks <- case seedResult of
        BuildFailure msg code ->
          sequence
            [ runTest "unpack seed build succeeds" $
                Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
            ]
        BuildSuccess sp -> do
          let outRoot = storePathToFilePath storeDir sp
              readOut rel = do
                let path = outRoot </> rel
                exists <- Dir.doesFileExist path
                if exists then Just <$> TIO.readFile path else pure Nothing
          tool <- readOut ("pkg" </> "bin" </> "tool.exe")
          toolLink <- readOut ("pkg" </> "bin" </> "tool-link.exe")
          shLink <- readOut ("pkg" </> "bin" </> "sh.exe")
          dataFile <- readOut ("pkg" </> "share" </> "data.txt")
          dotFile <- readOut ".hidden"
          execBitOk <-
            if SI.os == "mingw32"
              then pure True -- NTFS has no exec bit; PATHEXT decides
              else Dir.executable <$> getPermissions (outRoot </> "pkg" </> "bin" </> "tool.exe")
          narInfo <- queryPathInfo (stDB store) sp
          let realNarHash = case narInfo of
                Just info ->
                  piNarSize info > 0 && T.isPrefixOf "sha256:" (piNarHash info)
                Nothing -> False
          sequence
            [ runTest "unpack seed build succeeds" Pass,
              runTest "unpack: file extracted with content" $
                assertEqual "tool.exe" (Just "tool-payload") tool,
              runTest "unpack: hardlink materialized as copy" $
                assertEqual "tool-link.exe" (Just "tool-payload") toolLink,
              runTest "unpack: relative symlink materialized as copy" $
                assertEqual "sh.exe" (Just "tool-payload") shLink,
              runTest "unpack: second archive merged into shared prefix" $
                assertEqual "data.txt" (Just "shared-data") dataFile,
              runTest "unpack: a dot file at the archive root extracted" $
                assertEqual ".hidden" (Just "dot-file") dotFile,
              runTest "unpack: executable bit materialized (unix)" $
                if execBitOk then Pass else Fail "tool.exe not executable",
              runTest "unpack: real NAR hash registered" $
                if realNarHash then Pass else Fail (T.pack (show narInfo))
            ]
      -- A refused archive fails the build as a builder that exited 1 does,
      -- and the build log's one line is upstream's error: in red, and in
      -- the unpacker's words, which hold the needle.
      let rejectedWith needle (res, logged) = case (res, logged) of
            (BuildFailure msg 1, [line])
              | exitedReason 1 `T.isInfixOf` bytesText msg && "\ESC[31;1merror:\ESC[0m builtin:unpack: " `BS.isPrefixOf` line && TE.encodeUtf8 needle `BS.isInfixOf` line -> Pass
            (BuildSuccess _, _) -> Fail "malicious entry unexpectedly built"
            other -> Fail ("wrong failure, wanting " <> needle <> ": " <> T.pack (show other))
      collideChecks <-
        sequence
          [ runTest "unpack: cross-archive file collision fails loudly" $
              rejectedWith "file collision" collideResult
          ]
      escapeChecks <-
        sequence
          [ runTest "unpack: path traversal rejected" $
              rejectedWith "escapes archive root" escapeResult
          ]
      -- Integration: the real unpacker rejects a rooted entry path and an
      -- escaping ('..') symlink/hardlink target, end to end.
      maliciousChecks <-
        sequence
          [ runTest "unpack: rooted file entry rejected" $
              rejectedWith "planted-abs.txt" rootFileResult,
            runTest "unpack: escaping symlink target rejected" $
              rejectedWith "escape-link-target.txt" escapeSymlinkResult,
            runTest "unpack: escaping hardlink target rejected" $
              rejectedWith "escape-hardlink-target.txt" escapeHardlinkResult
          ]
      dirLinkChecks <- case dirLinkResult of
        BuildFailure msg code ->
          sequence
            [ runTest "unpack: directory symlink materialized as copied tree" $
                Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
            ]
        BuildSuccess sp -> do
          let outRoot = storePathToFilePath storeDir sp
              linkedFile = outRoot </> "dirlink" </> "g.txt"
          linkedExists <- Dir.doesFileExist linkedFile
          outcome <-
            if not linkedExists
              then pure (Fail "dirlink/g.txt missing from the output")
              else do
                linked <- TIO.readFile linkedFile
                -- The copy contract: a real directory, never a link (a
                -- store link would need privilege and be machine-dependent).
                isLink <- Dir.pathIsSymbolicLink (outRoot </> "dirlink")
                pure $
                  if linked == "dir-link-payload" && not isLink
                    then Pass
                    else Fail ("content=" <> linked <> " isLink=" <> T.pack (show isLink))
          sequence [runTest "unpack: directory symlink materialized as copied tree" outcome]
      collisionGuardChecks <-
        sequence
          [ runTest "unpack: directory symlink onto existing content fails loudly" $
              rejectedWith "file collision" dirLinkCollideResult,
            runTest "unpack: directory hardlink onto existing content fails loudly" $
              rejectedWith "file collision" hardLinkCollideResult
          ]
      budgetChecks <-
        sequence
          [ runTest "unpack: entry budget breach fails loudly" $
              rejectedWith "entry budget" manyEntriesResult,
            runTest "unpack: size budget breach fails loudly" $
              rejectedWith "size budget" bigFileResult,
            runTest "unpack: directory link copies charge the budget" $
              rejectedWith "size budget" amplifyResult,
            runTest "unpack: an archive the unpack stopped partway through is closed, so it can be written at once" $
              either (\err -> Fail ("the archive is still open: " <> T.pack (show (err :: IOException)))) (const Pass) amplifyClosed
          ]
      -- Unit: the rooted (drive-relative) case is the Blocker-4 Windows vuln.
      -- tar's toLinkTarget refuses an absolute payload on POSIX, so exercise the
      -- guard predicate directly - portable and exact on every host.
      guardChecks <-
        sequence
          [ runTest "unpack guard: rooted entry path rejected" $
              assertLeft "rooted entry" (entryComponents "/planted-abs.txt"),
            runTest "unpack guard: rooted symlink target rejected" $
              assertLeft "rooted symlink" (resolveLinkTarget [] "/planted-link-target.txt"),
            runTest "unpack guard: rooted hardlink target rejected" $
              assertLeft "rooted hardlink" (entryComponents "/planted-hardlink-target.txt")
          ]
      gitHubChecks <- case gitHubResult of
        BuildFailure msg code ->
          sequence
            [ runTest "unpack: a gzip archive in GitHub's shape extracts" $
                Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
            ]
        BuildSuccess sp -> do
          let outRoot = storePathToFilePath storeDir sp
              source = outRoot </> "repo-0123456" </> "src" </> "main.c"
          sourceExists <- Dir.doesFileExist source
          content <- if sourceExists then Just <$> TIO.readFile source else pure Nothing
          topLevel <- Dir.listDirectory outRoot
          sequence
            [ runTest "unpack: a gzip archive in GitHub's shape extracts" $
                assertEqual "main.c" (Just "int main;") content,
              runTest "unpack: the pax global header is not extracted" $
                assertEqual "top level" ["repo-0123456"] topLevel
            ]
      omitChecks <- case omitResult of
        BuildFailure msg code ->
          sequence
            [ runTest "unpack: the members omit names are left out" $
                Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
            ]
        BuildSuccess sp -> do
          let outRoot = storePathToFilePath storeDir sp
          present <- traverse (Dir.doesPathExist . (outRoot </>)) [".hidden", "pkg" </> "bin" </> "tool-link.exe", "pkg" </> "bin" </> "tool.exe", "pkg" </> "bin" </> "sh.exe", "pkg" </> "share" </> "data.txt"]
          sequence
            [ runTest "unpack: the members omit names are left out, by their paths from the archive's root" $
                assertEqual ".hidden, tool-link.exe, tool.exe, sh.exe and data.txt present" [False, False, True, True, True] present
            ]
      omitFailureChecks <-
        sequence
          [ runTest "unpack: an omit path no archive holds fails the build, naming it" $
              rejectedWith "'omit' names pkg/bin/absent.exe, which no archive in 'srcs' holds" omitMissingResult,
            runTest "unpack: an omit path outside the archive fails the build" $
              rejectedWith "'omit': entry path escapes archive root: ../evil.txt" omitEscapeResult
          ]
      pure (seedChecks ++ collideChecks ++ escapeChecks ++ maliciousChecks ++ dirLinkChecks ++ collisionGuardChecks ++ budgetChecks ++ guardChecks ++ gitHubChecks ++ omitChecks ++ omitFailureChecks)

-- ---------------------------------------------------------------------------
-- Tests: what a builtin may read
-- ---------------------------------------------------------------------------

-- | Register store paths already on disk, each with the references given,
-- in the order given: a path's references come before it.
registerPlanted :: Store -> [(StorePath, [StorePath])] -> IO ()
registerPlanted store planted = do
  registrations <- traverse (\(sp, references) -> registrationFor store sp Nothing references) planted
  registerPaths (stDB store) registrations

-- | A store path of a hash of one letter, which the fixtures name their
-- input paths by (an output path is a run of zeros ending in a letter).
lettered :: Char -> Text -> StorePath
lettered letter = StorePath (T.replicate 32 (T.singleton letter))

-- | The name of a store path's entry in the store's directory.
entryNameOf :: StorePath -> FilePath
entryNameOf sp = T.unpack (spHash sp <> "-" <> spName sp)

-- | The words the host gives for a name that is not there, in a directory
-- that is, asked of the operation itself: strerror's on POSIX, and on
-- Windows the system's message for the error that operation meets, which
-- differs by operation (a listing of a directory that is not there and a
-- read of a file that is not there) and which it writes in the user's
-- language.
absentWords :: (FilePath -> IO a) -> FilePath -> IO String
absentWords operation nothere = either ioe_description (const "the path is there") <$> tryIOError (operation nothere)

-- | A build that ended as one whose builtin threw an error does: it failed
-- as a builder that exited 1, the error, which holds the reason, is in the
-- build log, and nothing of the output is registered.
threwInLog :: Store -> StorePath -> Text -> (BuildResult, [BS.ByteString]) -> IO TestResult
threwInLog store built reason (result, logged) = case result of
  BuildFailure message 1
    | bytesText message == exitedMessage testDrvPath 1 [built],
      TE.encodeUtf8 reason `BS.isInfixOf` BS.intercalate "\n" logged ->
        assertEqual "output registered" False <$> isValid store built
  other -> pure (Fail ("expected a builtin's error naming " <> reason <> " in the build log, got: " <> T.pack (show (other, logged))))

-- | Where a path leads against the closure of a derivation's inputs, which
-- every in-process builtin's reads go through ("Nix.Store.Inputs"), over a
-- store of its own: whether the path is spelled in the store, climbs out
-- of it, or goes through links; that a read goes to the path the
-- resolution gives; and, over a file system made of a few names, that a
-- path it calls within the closure has no link left on it.
testInputClosure :: IO [Bool]
testInputClosure = do
  putStrLn "builder/input-closure"
  canLink <- symlinksAvailable
  -- The store is under the temp directory with its links resolved. The
  -- kernel counts the links on the store directory's own path when it
  -- follows a path and the resolution does not, so a chain is a loop at
  -- the length the kernel gives only where that path holds no link.
  tmpBase <- getTemporaryDirectory >>= Dir.canonicalizePath
  let root = tmpBase </> "nova-nix-test-input-closure"
      storeDir = StoreDir (root </> "store")
      outside = root </> "outside"
      outsideFile = outside </> "secret"
      linkedStore = root </> "linked-store"
      pkg = lettered 'a' "pkg"
      sibling = lettered 'b' "sibling"
      stranger = lettered 'c' "stranger"
      toSibling = lettered 'd' "to-sibling"
      toOutside = lettered 'f' "to-outside"
      toStranger = lettered 'g' "to-stranger"
      viaSibling = lettered 'h' "via-sibling"
      at = storePathToFilePath storeDir
      -- The name of a link in a chain of the given length, whose last
      -- link leads to a file.
      chainLink :: Int -> Int -> FilePath
      chainLink count hop = "chain-" <> show count <> "-" <> show hop
      -- A name no file system takes as a component.
      overlong = replicate 300 'x'
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    createDirectoryIfMissing True (at pkg </> "sub")
    createDirectoryIfMissing True outside
    BS.writeFile (at pkg </> "f") "f"
    for_ [sibling, stranger] (\sp -> BS.writeFile (at sp) "x")
    BS.writeFile outsideFile "secret"
    when canLink $ do
      for_
        [ (at pkg </> "to-sibling", ".." </> entryNameOf sibling),
          (at pkg </> "to-outside", outsideFile),
          (at pkg </> "to-stranger", ".." </> entryNameOf stranger),
          (at pkg </> "dangling", "missing"),
          (at pkg </> "self", "self"),
          (at pkg </> "ping", "pong"),
          (at pkg </> "pong", "ping"),
          (at pkg </> "out-and-back", outside </> "back"),
          (outside </> "back", at pkg </> "f"),
          (at pkg </> "into-outside-loop", outside </> "spin"),
          (outside </> "spin", "spin"),
          (at pkg </> "above-store", ".." </> ".." </> "outside" </> "secret"),
          (at pkg </> "absolute-sibling", at sibling),
          (at pkg </> "through-link", linkedStore </> entryNameOf sibling),
          (at pkg </> "swap", "f"),
          (at pkg </> "up-from-file", "f" </> ".."),
          (at pkg </> "trailing-file", addTrailingPathSeparator "f"),
          (at pkg </> "trailing-dir", addTrailingPathSeparator "sub"),
          (at toSibling, entryNameOf sibling),
          (at toOutside, outsideFile),
          (at toStranger, entryNameOf stranger),
          (at viaSibling, entryNameOf toSibling)
        ]
        (\(link, target) -> Dir.createFileLink target link)
      Dir.createDirectoryLink "sub" (at pkg </> "sub-link")
      Dir.createDirectoryLink (unStoreDir storeDir) linkedStore
      for_ [hopLimit, hopLimit + 1] $ \count ->
        for_ [1 .. count] $ \hop ->
          Dir.createFileLink (if hop == count then "f" else chainLink count (hop + 1)) (at pkg </> chainLink count hop)
    realStore <- Dir.canonicalizePath (unStoreDir storeDir)
    closure <- inputClosureOf storeDir [pkg, sibling, toSibling, toOutside, toStranger, viaSibling]
    absentText <- absentWords BS.readFile (outside </> "not-there")
    let real sp = realStore </> entryNameOf sp
        resolution path = OP.encodeFS path >>= resolveInput closure
        leadsTo label path wanted = runTestM label (assertEqual "resolution" <$> wanted <*> resolution path)
        within label path expected = leadsTo label path (Within <$> OP.encodeFS expected)
        beyond label path = leadsTo label path (pure Outside)
        lacking label path = leadsTo label path (pure Absent)
        spins label path = leadsTo label path (pure Loop)
        failureOf path = either (\failure -> Just (isDoesNotExistError failure, ioe_description failure)) (const Nothing) <$> tryIOError (OP.encodeFS path >>= \encoded -> reachInput closure encoded (OP.decodeFS >=> BS.readFile))
    readsThroughStore <-
      sequence
        [ within "a file in an input is where it is" (at pkg </> "f") (real pkg </> "f"),
          within "a directory in an input is where it is" (at pkg </> "sub") (real pkg </> "sub"),
          within "an input that is a file is where it is" (at sibling) (real sibling),
          lacking "a file an input does not hold is absent" (at pkg </> "absent"),
          lacking "a path that goes on past a file is absent" (at pkg </> "f" </> "g"),
          lacking "a parent of a file is absent, as the system gives ENOTDIR for it" (at pkg </> "f" </> ".."),
          lacking "a current directory of a file is absent" (at pkg </> "f" </> "."),
          lacking "a file with a trailing separator is absent" (addTrailingPathSeparator (at pkg </> "f")),
          within "a directory with a trailing separator is that directory" (addTrailingPathSeparator (at pkg </> "sub")) (real pkg </> "sub"),
          within "a path that climbs from an input to another input is that input" (at pkg </> ".." </> entryNameOf sibling) (real sibling),
          beyond "a store path that is not an input is outside" (at stranger),
          beyond "the store's directory is outside" (unStoreDir storeDir),
          beyond "a path beyond the store is outside" outsideFile,
          beyond "a path that climbs from an input to a store path that is not an input is outside" (at pkg </> ".." </> entryNameOf stranger),
          runTestM "a path through a directory that is not there is absent, so no path with a component left unresolved is read" $ do
            let climbing = at pkg </> "absent" </> ".." </> ".." </> entryNameOf stranger
            resolved <- resolution climbing
            outcome <- failureOf climbing
            pure (assertEqual "resolution" Absent resolved `andThen` assertEqual "failure" (Just (True, absentText)) outcome),
          runTestM "a path outside the closure fails a read as a path that is not there does, in the system's words" $ do
            outcome <- failureOf outsideFile
            pure (assertEqual "failure" (Just (True, absentText)) outcome)
        ]
    -- A pipe with a writer that never writes stalls a read of it, so a read
    -- of a name in the store directory would be told by it.
    probeNotInStore <-
      if SI.os == "mingw32"
        then [] <$ putStrLn "  SKIP  a pipe in the store directory needs POSIX"
        else
          sequence
            [ runTestM "a path that is not there fails a read at once in the system's words, whatever is at a name in the store directory" $
                withStalledFifo (realStore </> ".absent") $ do
                  outcomes <- for [at pkg </> "absent", outsideFile] (timeout processWaitMicros . failureOf)
                  pure (assertEqual "failures" (replicate 2 (Just (Just (True, absentText)))) outcomes)
            ]
    throughLinks <-
      if canLink
        then
          sequence
            [ within "a link in an input to another input is that input" (at pkg </> "to-sibling") (real sibling),
              within "an input that is a link to another input is that input" (at toSibling) (real sibling),
              within "an input that is a link to an input that is a link to an input is that input" (at viaSibling) (real sibling),
              within "an absolute link in an input to another input, spelled through the store's directory, is that input" (at pkg </> "absolute-sibling") (real sibling),
              lacking "a link in an input to a file the input does not hold is absent" (at pkg </> "dangling"),
              lacking "a link to the parent of a file is absent" (at pkg </> "up-from-file"),
              lacking "a link to a file with a trailing separator is absent" (at pkg </> "trailing-file"),
              within "a link to a directory with a trailing separator is that directory" (at pkg </> "trailing-dir") (real pkg </> "sub"),
              within "a path that climbs out of a directory a link leads to climbs out of the directory it names" (at pkg </> "sub-link" </> ".." </> "f") (real pkg </> "f"),
              beyond "a link in an input to a file beyond the store is outside" (at pkg </> "to-outside"),
              beyond "a link in an input to a store path that is not an input is outside" (at pkg </> "to-stranger"),
              beyond "an input that is a link to a file beyond the store is outside" (at toOutside),
              beyond "an input that is a link to a store path that is not an input is outside" (at toStranger),
              beyond "a link that climbs out of the store is outside" (at pkg </> "above-store"),
              beyond "an absolute link that reaches the store through another link is outside" (at pkg </> "through-link"),
              beyond "a link that leaves the closure and comes back into it is outside" (at pkg </> "out-and-back"),
              beyond "a link that leaves the closure into a loop is outside, not a loop" (at pkg </> "into-outside-loop"),
              spins "a link to itself is a loop" (at pkg </> "self"),
              spins "two links to each other are a loop" (at pkg </> "ping"),
              runTestM "a store reached through a link is read as the store it is" $ do
                throughLink <- inputClosureOf (StoreDir linkedStore) [pkg]
                resolved <- OP.encodeFS (linkedStore </> entryNameOf pkg </> "f") >>= resolveInput throughLink
                wanted <- OP.encodeFS (real pkg </> "f")
                pure (assertEqual "resolution" (Within wanted) resolved),
              runTestM "an absolute link in an input to another input, spelled through the link the store's directory is given by, is that input" $ do
                throughLink <- inputClosureOf (StoreDir linkedStore) [pkg, sibling]
                resolved <- OP.encodeFS (linkedStore </> entryNameOf pkg </> "through-link") >>= resolveInput throughLink
                wanted <- OP.encodeFS (real sibling)
                pure (assertEqual "resolution" (Within wanted) resolved),
              runTestM "a read goes to the path the resolution gave, so a link swapped after it changes nothing" $ do
                let swapped = at pkg </> "swap"
                contents <-
                  OP.encodeFS swapped >>= \encoded -> reachInput closure encoded $ \resolved -> do
                    Dir.removeFile swapped
                    Dir.createFileLink outsideFile swapped
                    OP.decodeFS resolved >>= BS.readFile
                now <- BS.readFile swapped
                pure (assertEqual "read" "f" contents `andThen` assertEqual "the link now leads beyond the store" "secret" now),
              if SI.os == "mingw32"
                then True <$ putStrLn "  SKIP  a loop's failure is compared with the one POSIX gives for it"
                else runTestM "a path through a loop fails a read as the system fails one" $ do
                  let looping = at pkg </> "self"
                  outcome <- failureOf looping
                  kernel <- tryIOError (BS.readFile looping)
                  pure (assertEqual "failure" (Just (False, either ioe_description (const "") kernel)) outcome)
            ]
        else [] <$ putStrLn "  SKIP  the link cases need symlink privilege"
    -- The counts of links and the failures of the status are the system's,
    -- so each is compared with what a read of the same path does.
    againstSystem <-
      if canLink && SI.os /= "mingw32"
        then
          sequence
            [ runTestM "a path through as many links as the system follows is within the closure, as the system reads it" $ do
                let chain = at pkg </> chainLink hopLimit 1
                resolved <- resolution chain
                kernel <- tryIOError (BS.readFile chain)
                wanted <- OP.encodeFS (real pkg </> "f")
                pure (assertEqual "resolution" (Within wanted) resolved `andThen` assertEqual "read" (Right "f") kernel),
              runTestM "a path through one link more is a loop, as the system gives it" $ do
                let chain = at pkg </> chainLink (hopLimit + 1) 1
                resolved <- resolution chain
                kernel <- tryIOError (BS.readFile chain)
                pure (assertEqual "resolution" Loop resolved `andThen` assertEqual "the system's failure is a loop" True (either ((== Just eLOOP) . fmap Errno . ioe_errno) (const False) kernel)),
              runTestM "a path that goes on past a file is absent, as the system gives it" $ do
                kernel <- tryIOError (BS.readFile (at pkg </> "f" </> ".."))
                pure (assertEqual "the system's failure is an absence" True (either isAbsence (const False) kernel)),
              runTestM "a link to a file with a trailing separator is absent, as the system gives it" $ do
                kernel <- tryIOError (BS.readFile (at pkg </> "trailing-file"))
                pure (assertEqual "the system's failure is an absence" True (either isAbsence (const False) kernel)),
              runTestM "a failure of the status of a path other than its absence is raised, not read as absence" $ do
                outcome <- tryIOError (resolution (at pkg </> overlong))
                pure (assertEqual "failed, and not as an absence" True (either (not . isAbsence) (const False) outcome))
            ]
        else [] <$ putStrLn "  SKIP  the system's counts and failures are compared on POSIX"
    -- Where a directory cannot be removed from its parent, the removal of
    -- the directory a read was run in fails, which must not stand for how
    -- the read ended.  A parent that cannot be written to refuses the
    -- removal to every user but root, so the case is skipped for root, and
    -- on Windows, where a directory's permissions do not decide it.
    probeRemoval <- do
      let parent = root </> "probe-parent"
          writable allowed = getPermissions parent >>= Dir.setPermissions parent . Dir.setOwnerWritable allowed
          removalRefused = do
            let canary = parent </> "canary"
            createDirectoryIfMissing True canary
            writable False
            refused <- tryIOError (Dir.removeDirectory canary)
            writable True
            pure (isLeft refused)
      createDirectoryIfMissing True parent
      refusing <- if SI.os == "mingw32" then pure False else removalRefused
      if not refusing
        then [] <$ putStrLn "  SKIP  a directory that cannot be removed needs POSIX permissions, and a user other than root"
        else
          sequence
            [ runTestM "an interrupt while a read for the failure of a path that is not there runs ends the read as it is, though the directory it ran in cannot be removed" $
                withEnvVar "TMPDIR" parent $ do
                  outcome <- try (failAbsent (\_ -> writable False *> throwIO ThreadKilled) :: IO ())
                  writable True
                  left <- Dir.listDirectory parent
                  pure $ case outcome of
                    Left raised
                      | Just ThreadKilled <- fromException raised ->
                          assertEqual "directories left, which the removal could not take" 1 (length (filter (isPrefixOf "nova-nix-absent-") left))
                    other -> Fail ("expected the interrupt to end the read, got: " <> T.pack (show (other :: Either SomeException ())))
            ]
    -- A caller that takes a path that is not there as absence, and says
    -- nothing of it, is answered with nothing and no read is run for the
    -- failure's words.  The read the caller gives is run at the probe's
    -- name for those words ('failAbsent'), so it is run once, at the path
    -- that is there, and at no other.
    presence <- do
      let askWith readAt path = OP.encodeFS path >>= \encoded -> reachInputIfPresent closure encoded readAt
          readFileAt = askWith (OP.decodeFS >=> BS.readFile)
      answered <-
        sequence
          [ runTestM "a path that is not there, or outside the closure, is answered with nothing, and the read is run only at the path that is there" $ do
              reached <- newIORef []
              let recording resolved = atomicModifyIORef' reached (\earlier -> (resolved : earlier, ())) *> (OP.decodeFS resolved >>= BS.readFile)
              answers <- traverse (askWith recording) [at pkg </> "absent", outsideFile, at pkg </> "f"]
              paths <- reverse <$> readIORef reached
              wanted <- OP.encodeFS (real pkg </> "f")
              pure (assertEqual "answers" [Nothing, Nothing, Just "f"] answers `andThen` assertEqual "paths read" [wanted] paths)
          ]
      looped <-
        if canLink
          then
            sequence
              [ runTestM "a path through a loop fails as the system fails one" $ do
                  outcome <- tryIOError (readFileAt (at pkg </> "self"))
                  pure (assertEqual "failure" (Just (ioe_description loopFailure)) (either (Just . ioe_description) (const Nothing) outcome))
              ]
          else pure []
      pure (answered ++ looped)
    -- A file system of a few names, each path below an input an entry of
    -- its own, so that links lead among the names and out of them.
    fakeClosure <- inputClosureOf storeDir [pkg, sibling]
    windowsClosure <- inputClosureWith WindowsNames storeDir [pkg, sibling]
    posixClosure <- inputClosureWith PosixNames storeDir [pkg, sibling]
    spelledStore <- OP.encodeFS (unStoreDir storeDir)
    let fakeRoot = inputRoot fakeClosure
        rootParts = OP.splitDirectories fakeRoot
        topNames = map (asciiPath . entryNameOf) [pkg, sibling, stranger]
        inputNames = take 2 topNames
        innerNames = map asciiPath ["a", "b"]
        -- Names Windows opens as others, or not at all: a trailing dot or
        -- space, and a device.
        hazardNames = map asciiPath ["c.", "d ", "nul"]
        stepNames = innerNames ++ [asciiPath ".."]
        keyNames = innerNames ++ hazardNames
        keys = [[top] | top <- topNames] ++ [[top, x] | top <- topNames, x <- keyNames] ++ [[top, x, y] | top <- topNames, x <- keyNames, y <- keyNames]
        genTarget =
          QC.oneof
            [ OP.joinPath <$> QC.resize 4 (QC.listOf1 (QC.frequency [(6, QC.elements (asciiPath "." : stepNames)), (1, QC.elements hazardNames)])),
              (\prefix comps -> OP.joinPath (prefix : comps)) <$> QC.elements [spelledStore, fakeRoot] <*> QC.resize 4 (QC.listOf (QC.elements (topNames ++ stepNames))),
              (\comps -> OP.joinPath (OP.takeDirectory fakeRoot : asciiPath "elsewhere" : comps)) <$> QC.resize 2 (QC.listOf (QC.elements innerNames)),
              -- Targets a host's paths read as a drive, a share or a root
              -- with no drive, which only Windows treats so.
              QC.elements (map asciiPath ["\\elsewhere\\x", "C:elsewhere", "C:\\elsewhere", "\\\\server\\share\\x", "\\\\?\\C:\\x", "/elsewhere/x"]),
              (\comps -> asciiPath "\\" <> OP.joinPath (OP.dropDrive fakeRoot : comps)) <$> QC.resize 3 (QC.listOf (QC.elements (topNames ++ stepNames)))
            ]
        genEntry = QC.frequency [(8, pure IsDirectory), (2, pure IsNotDirectory), (2, IsLink <$> genTarget), (1, pure IsMissing), (1, pure IsUnreadableLink)]
        genFs = Map.fromList <$> traverse (\key -> (,) key <$> genEntry) keys
        -- Queries mostly go down through the inputs, so that a path within
        -- the closure comes up often enough to be checked.
        genQuery = (:) <$> QC.frequency (zip [3, 3, 1] (map pure topNames)) <*> QC.resize 4 (QC.listOf (QC.frequency [(5, QC.elements innerNames), (1, pure (asciiPath "..")), (1, QC.elements hazardNames)]))
        entryIn fs path = Identity (fromMaybe IsMissing (stripPrefix rootParts (OP.splitDirectories path) >>= (`Map.lookup` fs)))
        resolveIn over fs = runIdentity . resolveWith over (entryIn fs)
        -- A path within the closure holds no @.@ or @..@, and every
        -- component of it is there and none is a link, a file only last.
        intact fs = go []
          where
            go walked comps = case comps of
              [] -> True
              component : rest
                | component `elem` [asciiPath ".", asciiPath ".."] -> False
                | otherwise -> case Map.lookup (walked ++ [component]) fs of
                    Just IsDirectory -> go (walked ++ [component]) rest
                    Just IsNotDirectory -> null rest
                    _ -> False
        isWithin resolved = case resolved of
          Within _ -> True
          _ -> False
    let -- The directory of an input holding names Windows rewrites.
        hazardAt =
          [ ([asciiPath (entryNameOf pkg)], IsDirectory),
            ([asciiPath (entryNameOf pkg), asciiPath "ok"], IsDirectory),
            ([asciiPath (entryNameOf pkg), asciiPath "c."], IsDirectory),
            ([asciiPath (entryNameOf pkg), asciiPath "ok", asciiPath "d "], IsNotDirectory),
            ([asciiPath (entryNameOf pkg), asciiPath "nul"], IsNotDirectory)
          ]
        hazardIn path = Identity (fromMaybe IsMissing (stripPrefix rootParts (OP.splitDirectories path) >>= (`lookup` hazardAt)))
        inPkg over comps = runIdentity (resolveWith over hazardIn (OP.joinPath (fakeRoot : asciiPath (entryNameOf pkg) : map asciiPath comps)))
        isWindowsRules rules = rules == WindowsNames
        -- Whether a path within the closure holds no name Windows rewrites,
        -- where the rules are Windows's.
        unhazardous refusesHazards comps = not refusesHazards || not (any (`elem` hazardNames) comps)
        lawsOver label over refusesHazards =
          [ runTestM ("a path within the closure is under an input, every component of it is there, and none is a link, " <> label) $
              propertyHolds $
                QC.checkCoverage $
                  QC.forAll ((,) <$> genFs <*> genQuery) $ \(fs, query) ->
                    let resolved = resolveIn over fs (OP.joinPath (fakeRoot : query))
                        sound = case resolved of
                          Within path -> case stripPrefix rootParts (OP.splitDirectories path) of
                            Just comps@(top : _) -> top `elem` inputNames && intact fs comps && unhazardous refusesHazards comps
                            _ -> False
                          _ -> True
                     in QC.cover 15 (isWithin resolved) "within the closure" (QC.cover 15 (not (isWithin resolved)) "beyond it, absent or a loop" sound),
            runTestM ("resolving a path within the closure again leaves it as it is, " <> label) $
              propertyHolds $
                QC.forAll ((,) <$> genFs <*> genQuery) $ \(fs, query) ->
                  case resolveIn over fs (OP.joinPath (fakeRoot : query)) of
                    Within path -> resolveIn over fs path == Within path
                    _ -> True
          ]
        unreadableAt = [(OP.splitDirectories (asciiPath (entryNameOf pkg)), IsDirectory), ([asciiPath (entryNameOf pkg), asciiPath "l"], IsUnreadableLink)]
        unreadableIn path = Identity (fromMaybe IsMissing (stripPrefix rootParts (OP.splitDirectories path) >>= (`lookup` unreadableAt)))
    laws <-
      sequence $
        [ runTestM "a link whose target cannot be read leaves the closure, as a path through it does"
            $ pure
            $ assertEqual "the link" Outside (runIdentity (resolveWith fakeClosure unreadableIn (OP.joinPath [fakeRoot, asciiPath (entryNameOf pkg), asciiPath "l"])))
              `andThen` assertEqual "a path through it" Outside (runIdentity (resolveWith fakeClosure unreadableIn (OP.joinPath [fakeRoot, asciiPath (entryNameOf pkg), asciiPath "l", asciiPath "x"]))),
          runTestM "a read of a path that is not there fails in the words of that read, and a read that does not fail so fails as strerror does" $ do
            let failing kind description _ = ioError (ioeSetErrorString (mkIOError kind "read" Nothing (Just "probe")) description)
                outcome operation = either (\failure -> Just (isDoesNotExistError failure, ioe_description failure, show failure)) (const Nothing) <$> tryIOError (failAbsent operation :: IO ())
                strerror = ioe_description (errnoToIOError "" eNOENT Nothing Nothing)
            listing <- outcome (failing doesNotExistErrorType "listing words")
            reading <- outcome (failing doesNotExistErrorType "reading words")
            succeeding <- outcome (\_ -> pure ())
            refused <- outcome (failing permissionErrorType "denied words")
            pure $
              assertEqual "one operation" (Just (True, "listing words", "does not exist (listing words)")) listing
                `andThen` assertEqual "another" (Just (True, "reading words", "does not exist (reading words)")) reading
                `andThen` assertEqual "a read that finds something" (Just (True, strerror, "does not exist (" <> strerror <> ")")) succeeding
                `andThen` assertEqual "a read that fails otherwise" (Just (True, strerror, "does not exist (" <> strerror <> ")")) refused,
          runTestM "the read for a path that is not there is run in a directory made for it, empty, outside the store directory, and removed after" $ do
            seen <- newIORef Nothing
            let observing path = do
                  let directory = takeDirectory path
                  entries <- Dir.listDirectory directory
                  writeIORef seen (Just (path, entries))
                  ioError (mkIOError doesNotExistErrorType "read" Nothing (Just path))
            _ <- tryIOError (failAbsent (OP.decodeFS >=> observing) :: IO ())
            probed <- readIORef seen
            case probed of
              Nothing -> pure (Fail "the read was not run")
              Just (path, entries) -> do
                left <- Dir.doesPathExist (takeDirectory path)
                pure
                  ( assertEqual "entries in the directory" [] entries
                      `andThen` assertEqual "in the store directory" False (addTrailingPathSeparator realStore `isPrefixOf` path)
                      `andThen` assertEqual "left after" False left
                  ),
          runTestM "under Windows's rules a name that opening a path rewrites is outside, and under another host's it is an ordinary one"
            $ pure
            $ assertEqual "a trailing dot" Outside (inPkg windowsClosure ["c."])
              `andThen` assertEqual "a device name" Outside (inPkg windowsClosure ["nul"])
              `andThen` assertEqual "a trailing space below a directory" Outside (inPkg windowsClosure ["ok", "d "])
              `andThen` assertEqual "an ordinary name" True (isWithin (inPkg windowsClosure ["ok"]))
              `andThen` assertEqual "a trailing dot, elsewhere" True (isWithin (inPkg posixClosure ["c."]))
              `andThen` assertEqual "a device name, elsewhere" True (isWithin (inPkg posixClosure ["nul"]))
        ]
          ++ lawsOver "on this host" fakeClosure (isWindowsRules hostNameRules)
          ++ lawsOver "under Windows's rules" windowsClosure True
    pure (readsThroughStore ++ probeNotInStore ++ throughLinks ++ againstSystem ++ probeRemoval ++ presence ++ laws)

-- | @builtin:unpack@ through the builder, over archives in the store: an
-- archive the derivation takes as an input is extracted as it always was,
-- and one it does not take, or a link that leads out of its inputs, or
-- through a loop, fails the build with nothing registered.
testUnpackInputs :: IO [Bool]
testUnpackInputs = do
  putStrLn "builder/unpack-inputs"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let outsideArchive = tmpBase </> "nova-nix-test-unpack-inputs-outside.tar.gz"
      outsideBack = tmpBase </> "nova-nix-test-unpack-inputs-back.tar.gz"
      listed = lettered 'a' "listed.tar.gz"
      stray = lettered 'b' "stray.tar.gz"
      toOutside = lettered 'c' "to-outside.tar.gz"
      toListed = lettered 'd' "to-listed.tar.gz"
      toStray = lettered 'f' "to-stray.tar.gz"
      backThrough = lettered 'g' "back-through.tar.gz"
      spinning = lettered 'h' "spinning.tar.gz"
      dangling = lettered 'j' "dangling.tar.gz"
      ghost = lettered 'k' "ghost.tar.gz"
      cleaned = traverse_ forceRemoveIfExists [outsideArchive, outsideBack]
  bracket_ cleaned cleaned $ withTempStore $ \store -> do
    let storeDir = stDir store
        at = storePathToFilePath storeDir
        archiveOf name = gzipArchive [tarFile name "payload"]
        output letter = StorePath (T.replicate 31 "0" <> T.singleton letter) "unpack-output"
        unpacking built inputs srcs =
          Derivation
            { drvOutputs = [DerivationOutput {doName = "out", doPath = built, doHashAlgo = "", doHash = ""}],
              drvInputDrvs = Map.empty,
              drvInputSrcs = inputs,
              drvPlatform = currentPlatform,
              drvBuilder = builtinUnpackBuilder,
              drvArgs = [],
              drvEnv = Map.singleton envSrcs (TE.encodeUtf8 (T.unwords (map (storePathToText defaultStoreDir) srcs)))
            }
        build built inputs srcs = buildRecording (defaultBuildConfig storeDir) store (unpacking built inputs srcs)
        -- The build extracted the one file the archive holds.
        extracted expected (result, _) = case result of
          BuildSuccess built -> assertEqual "files" [expected] <$> Dir.listDirectory (at built)
          BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message))
        -- The build failed naming the archive as outside the inputs.
        refused built archive = threwInLog store built (T.pack (at archive) <> ": " <> notInInputsReason)
    BL.writeFile (at listed) (archiveOf "listed.txt")
    BL.writeFile (at stray) (archiveOf "stray.txt")
    BL.writeFile outsideArchive (archiveOf "outside.txt")
    when canLink $ do
      Dir.createFileLink outsideArchive (at toOutside)
      Dir.createFileLink (entryNameOf listed) (at toListed)
      Dir.createFileLink (entryNameOf stray) (at toStray)
      Dir.createFileLink outsideBack (at backThrough)
      Dir.createFileLink (at listed) outsideBack
      Dir.createFileLink (entryNameOf spinning) (at spinning)
      Dir.createFileLink (entryNameOf ghost) (at dangling)
    absentText <- absentWords BS.readFile (tmpBase </> "nova-nix-test-unpack-inputs-not-there")
    -- The ghost is registered with its link and then removed, so the link
    -- leads to an input that is not on disk.
    BL.writeFile (at ghost) (archiveOf "ghost.txt")
    registerPlanted store ([(listed, []), (stray, []), (ghost, [])] ++ [(sp, []) | canLink, sp <- [toOutside, toStray, backThrough, spinning]] ++ [(toListed, [listed]) | canLink] ++ [(dangling, [ghost]) | canLink])
    Dir.removeFile (at ghost)
    direct <-
      sequence
        [ runTestM "an archive the derivation takes as an input is extracted" $
            build (output '1') [listed] [listed] >>= extracted "listed.txt",
          runTestM "an archive in the store that the derivation does not take is refused, and the build registers nothing" $
            build (output '2') [listed] [stray] >>= refused (output '2') stray,
          runTestM "an archive is refused whichever of the sources it is" $
            build (output '3') [listed] [listed, stray] >>= refused (output '3') stray
        ]
    linked <-
      if canLink
        then
          sequence
            [ runTestM "an input that is a link to another input is extracted as that input is" $
                build (output '4') [toListed] [toListed] >>= extracted "listed.txt",
              runTestM "an input that is a link to a file outside the store is refused, and the file is not read" $
                build (output '5') [toOutside] [toOutside] >>= refused (output '5') toOutside,
              runTestM "an input that is a link to a store path the derivation does not take is refused" $
                build (output '6') [toStray] [toStray] >>= refused (output '6') toStray,
              runTestM "an input that is a link which leaves the closure and comes back into it is refused" $
                build (output '7') [backThrough] [backThrough] >>= refused (output '7') backThrough,
              runTestM "an input that is a link to itself fails the build as a loop does" $
                build (output '8') [spinning] [spinning] >>= threwInLog store (output '8') (T.pack (at spinning) <> ": " <> T.pack (show loopFailure)),
              runTestM "an input that is a link to a file that is not there fails the build as a missing file does" $
                build (output '9') [dangling] [dangling] >>= threwInLog store (output '9') (T.pack (at dangling) <> ": does not exist (" <> T.pack absentText <> ")")
            ]
        else [] <$ putStrLn "  SKIP  the link cases need symlink privilege"
    pure (direct ++ linked)

-- ---------------------------------------------------------------------------
-- Profile trees and builtin:buildenv
-- ---------------------------------------------------------------------------

-- | A node of the in-memory store the tree tests read.
data FakeNode = FakeDirectory | FakeFile !BS.ByteString | FakeLink !OsPath
  deriving (Show)

-- | An in-memory store: every node by its path's components.
newtype FakeStore = FakeStore (Map.Map [OsPath] FakeNode)
  deriving (Show)

-- | A store holding these nodes, with every ancestor of each a directory.
fakeStore :: [(OsPath, FakeNode)] -> FakeStore
fakeStore entries = FakeStore (Map.union (Map.fromList nodes) ancestors)
  where
    nodes = [(OP.splitDirectories path, node) | (path, node) <- entries]
    ancestors = Map.fromList [(prefix, FakeDirectory) | (key, _) <- nodes, prefix <- drop 1 (inits key), prefix /= key]

-- | How many links resolving one path follows before it reads a loop, as
-- a POSIX system's @SYMLOOP_MAX@ bounds it.
fakeLinkBudget :: Int
fakeLinkBudget = 40

-- | The components a path names in the store with every link on it
-- followed, or 'Nothing' for a loop.  The store's link targets are
-- absolute.
fakeResolve :: FakeStore -> OsPath -> Maybe [OsPath]
fakeResolve (FakeStore nodes) = go fakeLinkBudget [] . OP.splitDirectories
  where
    go budget walked remaining = case remaining of
      [] -> Just walked
      component : rest ->
        let here = walked ++ [component]
         in case Map.lookup here nodes of
              Just (FakeLink target)
                | budget > 0 -> go (budget - 1) [] (OP.splitDirectories target ++ rest)
                | otherwise -> Nothing
              _ -> go budget here rest

-- | The names directly in a directory of the store.
fakeChildren :: FakeStore -> [OsPath] -> [OsPath]
fakeChildren (FakeStore nodes) key = [name | (other, _) <- Map.toList nodes, Just [name] <- [stripPrefix key other]]

-- | The path of a package's propagated-user-env-packages file.
propagatedFileOf :: OsPath -> OsPath
propagatedFileOf pkg = pkg OP.</> asciiPath "nix-support" OP.</> asciiPath "propagated-user-env-packages"

-- | A t'TreeReader' over an in-memory store, following links as @stat@
-- does, and naming a propagated package by its bytes.
fakeReader :: FakeStore -> TreeReader Identity
fakeReader store@(FakeStore nodes) =
  TreeReader
    { trEntries = \path -> pure $ do
        key <- resolved path
        case Map.lookup key nodes of
          Just FakeDirectory -> Right (Entries (fakeChildren store key))
          Just _ -> Right NotADirectory
          Nothing -> Left (failure "cannot read directory" path),
      trKind = \path -> pure (fmap kindOf . (`Map.lookup` nodes) <$> resolved path),
      trResolve = \path -> pure (OP.joinPath <$> resolved path),
      trPropagated = \pkg -> pure $ case fakeResolve store (propagatedFileOf pkg) >>= (`Map.lookup` nodes) of
        Just (FakeFile bytes) -> traverse (maybe (Left (failure "no path in" pkg)) Right . hostPathFromBytes) (propagatedTokens bytes)
        _ -> Right []
    }
  where
    resolved path = maybe (Left (failure "too many links in" path)) Right (fakeResolve store path)
    failure doing path = ReadFailure (doing <> " " <> hostPathText path)
    kindOf node = case node of
      FakeDirectory -> DirectoryEntry
      _ -> NonDirectoryEntry

-- | A path in the in-memory store, from ASCII components under its root.
fakeTreePath :: [String] -> OsPath
fakeTreePath = foldl' (\path component -> path OP.</> asciiPath component) (asciiPath "/s")

-- | A file in the in-memory store.
fakeFile :: [String] -> (OsPath, FakeNode)
fakeFile components = (fakeTreePath components, FakeFile "contents")

-- | The directory the tree tests name the tree's own paths under.
fakeOut :: OsPath
fakeOut = asciiPath "/out"

-- | A path's bytes as a propagated-user-env-packages file spells it.
-- Test paths are ASCII, so its text's UTF-8 is exact.
propagatedBytes :: OsPath -> BS.ByteString
propagatedBytes = TE.encodeUtf8 . hostPathText

-- | A propagated-user-env-packages file naming these packages.
propagating :: [OsPath] -> FakeNode
propagating = FakeFile . BS.intercalate "\n" . map propagatedBytes

-- | What 'buildProfile' makes of packages in an in-memory store.
fakeBuild :: FakeStore -> [Package] -> Built
fakeBuild store = runIdentity . buildProfile (fakeReader store) fakeOut

-- | A directory of the tree, from ASCII names.
namedTree :: [(String, Node)] -> Tree
namedTree entries = Map.fromList [(asciiPath name, node) | (name, node) <- entries]

-- | The tree two packages sharing @bin@ make at priority 5, the first
-- with a program @hello@ and a @share@ directory and the second with a
-- program @world@: @bin@ is a directory of the tree's own, which holds
-- the first package's program under what its @bin@ resolves to, and
-- @share@ is linked whole.  Both the golden case and the build through
-- the builder are held to it.
sharedBinTree :: OsPath -> OsPath -> OsPath -> Tree
sharedBinTree first firstBinResolved second =
  namedTree
    [ ( "bin",
        Directory
          ( namedTree
              [ ("hello", Link (firstBinResolved OP.</> asciiPath "hello") 5),
                ("world", Link (second OP.</> asciiPath "bin" OP.</> asciiPath "world") 5)
              ]
          )
      ),
      ("share", Link (first OP.</> asciiPath "share") 5)
    ]

-- | Every link target in a tree.
treeLinkTargets :: Tree -> [OsPath]
treeLinkTargets = concatMap targets . Map.elems
  where
    targets node = case node of
      Link target _ -> [target]
      Directory sub -> treeLinkTargets sub

-- | Packages and every package they propagate, transitively.
fakePropagationClosure :: FakeStore -> [OsPath] -> [OsPath]
fakePropagationClosure store = go Set.empty []
  where
    go _ found [] = found
    go seen found (path : rest)
      | Set.member key seen = go seen found rest
      | otherwise = go (Set.insert key seen) (path : found) (propagated ++ rest)
      where
        key = OP.splitDirectories path
        propagated = fromRight [] (runIdentity (trPropagated (fakeReader store) path))

-- | Every node of the store reachable from these paths, each by the
-- components it resolves to: the paths themselves and everything below
-- them, through links.
fakeReachable :: FakeStore -> [OsPath] -> Set.Set [OsPath]
fakeReachable store@(FakeStore nodes) roots = go Set.empty (mapMaybe (fakeResolve store) roots)
  where
    go seen pending = case pending of
      [] -> seen
      key : rest
        | Set.member key seen -> go seen rest
        | otherwise -> go (Set.insert key seen) (children key ++ rest)
    children key = case Map.lookup key nodes of
      Just FakeDirectory -> mapMaybe (\name -> fakeResolve store (OP.joinPath (key ++ [name]))) (fakeChildren store key)
      _ -> []

-- | Whether a tree holds a directory of its own at its top, which only
-- expanding a link to a directory makes.
madeDirectory :: Tree -> Bool
madeDirectory = any isDirectory . Map.elems
  where
    isDirectory node = case node of
      Directory _ -> True
      Link _ _ -> False

-- | The law that a tree stays inside its packages: every link in it names
-- a node that is there, which a package given or one propagated reaches.
-- Each class of case is held to about a third of its share of 20000
-- generated at QuickCheck's sizes: a tree built in 69% of them, and one
-- with a directory of its own in 25%.
linksResolveIntoPackages :: (FakeStore, [Package]) -> QC.Property
linksResolveIntoPackages (store@(FakeStore nodes), packages) =
  QC.cover 20 (isRight tree) "the tree was built"
    $ QC.cover 8 (either (const False) madeDirectory tree) "a link to a directory was expanded"
    $ QC.conjoin [QC.counterexample (show target) (reaches target) | target <- either (const []) treeLinkTargets tree]
  where
    tree = builtTree (fakeBuild store packages)
    reachable = fakeReachable store (fakePropagationClosure store (map pkgPath packages))
    reaches target = case fakeResolve store target of
      Just key -> Map.member key nodes && Set.member key reachable
      Nothing -> False

-- | How deep a generated package's directories go.
fakeTreeDepth :: Int
fakeTreeDepth = 2

-- | An in-memory store of one to four packages, and packages to build
-- from it.  Each name keeps one kind wherever it is, so two packages meet
-- at a name only with two of a kind: @bin@, @share@, @lib@ and @info@
-- are directories; @x@, @dir@, @log@ and @.hid@ files; @lnd@ a link to
-- some package's @bin@ or @share@, @lnf@ a link to some package's @x@,
-- and @gone@ a link to nothing.  A package is sometimes a file, and
-- sometimes propagates others.  Priorities are few, so files meet at one
-- priority as well as at two.
genFakeProfile :: QC.Gen (FakeStore, [Package])
genFakeProfile = do
  count <- QC.choose (1, 4 :: Int)
  let roots = [fakeTreePath ["p" <> show index] | index <- [1 .. count]]
  contents <- traverse (genFakePackage roots) roots
  packages <- QC.listOf1 (Package <$> QC.elements roots <*> QC.elements ([0 .. 9] ++ [1000, 1001]))
  pure (fakeStore (concat contents), packages)

-- | One generated package of 'genFakeProfile', at @root@.
genFakePackage :: [OsPath] -> OsPath -> QC.Gen [(OsPath, FakeNode)]
genFakePackage roots root =
  QC.frequency
    [ (1, pure [(root, FakeFile "not a directory")]),
      (8, (++) <$> genFakeDirectory roots fakeTreeDepth root <*> propagation)
    ]
  where
    propagation =
      QC.frequency
        [ (2, pure []),
          (1, (\named -> [(propagatedFileOf root, propagating named)]) <$> QC.sublistOf roots)
        ]

-- | A generated directory of 'genFakeProfile' at @dir@, @depth@ levels of
-- directories deep at most.
genFakeDirectory :: [OsPath] -> Int -> OsPath -> QC.Gen [(OsPath, FakeNode)]
genFakeDirectory roots depth dir = do
  names <- QC.sublistOf (if depth > 0 then directoryNames ++ leafNames else leafNames)
  ((dir, FakeDirectory) :) . concat <$> traverse entry names
  where
    directoryNames = ["bin", "share", "lib", "info"]
    leafNames = ["x", "dir", "log", ".hid", "lnd", "lnf", "gone"]
    entry name
      | name `elem` directoryNames = genFakeDirectory roots (depth - 1) path
      | name == "lnd" = linkTo <$> QC.elements [root OP.</> asciiPath sub | root <- roots, sub <- ["bin", "share"]]
      | name == "lnf" = linkTo <$> QC.elements [root OP.</> asciiPath "x" | root <- roots]
      | name == "gone" = pure (linkTo (fakeTreePath ["nowhere"]))
      | otherwise = pure [(path, FakeFile (BS8.pack name))]
      where
        path = dir OP.</> asciiPath name
        linkTo target = [(path, FakeLink target)]

-- | 'buildProfile' (upstream's buildenv.cc at 2.35.4) over an in-memory
-- store: one golden case per rule, then the laws that the tree does not
-- depend on the order the packages are given in and that it stays inside
-- them.
testProfileTree :: IO [Bool]
testProfileTree = do
  putStrLn "profile/tree"
  sequence
    [ runTest "one package's entries are linked whole" $
        assertEqual
          "built"
          (Built [] (Right (namedTree [("bin", Link (pkg "a" ["bin"]) 5), ("share", Link (pkg "a" ["share"]) 5)])))
          (fakeBuild (fakeStore [fakeFile ["a", "bin", "hello"], fakeFile ["a", "share", "doc", "a.txt"]]) [Package (pkg "a" []) 5]),
      runTest "two packages sharing bin make it a directory of the tree's own, given in either order" $
        let store = fakeStore [fakeFile ["a", "bin", "hello"], fakeFile ["a", "share", "man", "a.1"], fakeFile ["b", "bin", "world"]]
            expected = Built [] (Right (sharedBinTree (pkg "a" []) (pkg "a" ["bin"]) (pkg "b" [])))
         in assertEqual "b then a" expected (fakeBuild store [Package (pkg "b" []) 5, Package (pkg "a" []) 5])
              `andThen` assertEqual "a then b" expected (fakeBuild store [Package (pkg "a" []) 5, Package (pkg "b" []) 5]),
      runTest "a link to a directory is expanded at the priority it was linked at, so its files keep their place" $
        assertEqual
          "built"
          (Built [] (Right (namedTree [("lib", Directory (namedTree [("liba", Link (pkg "a" ["lib", "liba"]) 3), ("libb", Link (pkg "b" ["lib", "libb"]) 7)]))])))
          (fakeBuild (fakeStore [fakeFile ["a", "lib", "liba"], fakeFile ["b", "lib", "liba"], fakeFile ["b", "lib", "libb"]]) [Package (pkg "a" []) 3, Package (pkg "b" []) 7]),
      runTest "a link to a directory is expanded from what it resolves to" $
        assertEqual
          "built"
          (Built [] (Right (namedTree [("lib", Directory (namedTree [("x", Link (fakeTreePath ["real", "lib", "x"]) 5), ("y", Link (pkg "b" ["lib", "y"]) 6)]))])))
          (fakeBuild (fakeStore [(pkg "a" ["lib"], FakeLink (fakeTreePath ["real", "lib"])), fakeFile ["real", "lib", "x"], fakeFile ["b", "lib", "y"]]) [Package (pkg "a" []) 5, Package (pkg "b" []) 6]),
      runTest "of two files at one path the lower priority number stays, whichever is linked first" $
        assertEqual
          "lower linked first"
          (Built [] (Right (namedTree [("bin", Directory (namedTree [("tool", Link (pkg "b" ["bin", "tool"]) 4)]))])))
          (fakeBuild (fakeStore [fakeFile ["a", "bin", "tool"], fakeFile ["b", "bin", "tool"]]) [Package (pkg "a" []) 6, Package (pkg "b" []) 4])
          `andThen` assertEqual
            "lower linked second, by propagation"
            (Built [] (Right (namedTree [("bin", Directory (namedTree [("tool", Link (pkg "p" ["bin", "tool"]) 1000)]))])))
            (fakeBuild (fakeStore [fakeFile ["e", "bin", "tool"], (propagatedFileOf (pkg "e" []), propagating [pkg "p" []]), fakeFile ["p", "bin", "tool"]]) [Package (pkg "e" []) 2000]),
      runTest "two files at one path with one priority conflict, in upstream's words" $
        let conflict = FileConflict (pkg "a" ["bin", "tool"]) (pkg "b" ["bin", "tool"]) 5
         in assertEqual "built" (Built [] (Left conflict)) (fakeBuild (fakeStore [fakeFile ["a", "bin", "tool"], fakeFile ["b", "bin", "tool"]]) [Package (pkg "b" []) 5, Package (pkg "a" []) 5])
              `andThen` assertEqual
                "message"
                ("Unable to build profile. There is a conflict for the following files:\n\n  \"" <> hostPathText (pkg "a" ["bin", "tool"]) <> "\"\n  \"" <> hostPathText (pkg "b" ["bin", "tool"]) <> "\"")
                (buildEnvFailureText conflict),
      runTest "propagated packages follow at priority 1000 and up, one number per queued path in path order" $
        let store =
              fakeStore
                [ fakeFile ["a", "bin", "a"],
                  (propagatedFileOf (pkg "a" []), FakeFile (propagatedBytes (pkg "q" []) <> "\n" <> propagatedBytes (pkg "p" []) <> "  " <> propagatedBytes (pkg "q" []) <> " " <> propagatedBytes (pkg "a" []) <> "\n")),
                  fakeFile ["p", "share", "p"],
                  (propagatedFileOf (pkg "p" []), propagating [pkg "q" [], pkg "r" []]),
                  fakeFile ["q", "share", "q"],
                  fakeFile ["r", "etc", "r"]
                ]
         in -- a names itself, which is added already and is not queued.
            -- p takes 1000 and q 1001; q, queued again by p before q was
            -- added, takes 1002 unused, and r 1003.
            assertEqual
              "built"
              ( Built
                  []
                  ( Right
                      ( namedTree
                          [ ("bin", Link (pkg "a" ["bin"]) 5),
                            ("etc", Link (pkg "r" ["etc"]) 1003),
                            ("share", Directory (namedTree [("p", Link (pkg "p" ["share", "p"]) 1000), ("q", Link (pkg "q" ["share", "q"]) 1001)]))
                          ]
                      )
                  )
              )
              (fakeBuild store [Package (pkg "a" []) 5]),
      runTest "the files upstream keeps out of profiles are skipped wherever they are, and dir only in info" $
        let store =
              fakeStore
                ( map (\name -> fakeFile ["a", name]) ["propagated-build-inputs", "perllocal.pod", "log", "manifest.nix", "manifest.json"]
                    ++ [ fakeFile ["a", "nix-support", "setup-hook"],
                         fakeFile ["a", "bin", "x"],
                         fakeFile ["a", "lib", "perl5", "perllocal.pod"],
                         fakeFile ["a", "share", "info", "dir"],
                         fakeFile ["a", "share", "info", "a.info"],
                         fakeFile ["a", "share", "doc", "dir"],
                         fakeFile ["b", "log", "b.log"],
                         fakeFile ["b", "lib", "perl5", "perllocal.pod"],
                         fakeFile ["b", "lib", "perl5", "B.pm"],
                         fakeFile ["b", "share", "info", "dir"],
                         fakeFile ["b", "share", "info", "b.info"],
                         fakeFile ["b", "share", "doc", "other"]
                       ]
                )
            share =
              namedTree
                [ ("doc", Directory (namedTree [("dir", Link (pkg "a" ["share", "doc", "dir"]) 5), ("other", Link (pkg "b" ["share", "doc", "other"]) 5)])),
                  ("info", Directory (namedTree [("a.info", Link (pkg "a" ["share", "info", "a.info"]) 5), ("b.info", Link (pkg "b" ["share", "info", "b.info"]) 5)]))
                ]
         in assertEqual
              "built"
              ( Built
                  []
                  ( Right
                      ( namedTree
                          [ ("bin", Link (pkg "a" ["bin"]) 5),
                            ("lib", Directory (namedTree [("perl5", Directory (namedTree [("B.pm", Link (pkg "b" ["lib", "perl5", "B.pm"]) 5)]))])),
                            ("share", Directory share)
                          ]
                      )
                  )
              )
              (fakeBuild store [Package (pkg "a" []) 5, Package (pkg "b" []) 5]),
      runTest "names starting with a dot are skipped" $
        assertEqual
          "built"
          (Built [] (Right (namedTree [("bin", Directory (namedTree [("other", Link (pkg "b" ["bin", "other"]) 5), ("tool", Link (pkg "a" ["bin", "tool"]) 5)]))])))
          (fakeBuild (fakeStore [fakeFile ["a", ".hidden"], fakeFile ["a", "bin", ".x"], fakeFile ["a", "bin", "tool"], fakeFile ["b", "bin", ".x"], fakeFile ["b", "bin", "other"]]) [Package (pkg "a" []) 5, Package (pkg "b" []) 5]),
      runTest "an entry whose link leads nowhere is skipped with upstream's warning, by its path in the tree" $
        let dangling = fakeOut OP.</> asciiPath "dangling"
            store = fakeStore [(pkg "a" ["dangling"], FakeLink (fakeTreePath ["missing"])), fakeFile ["a", "bin", "tool"], (pkg "b" ["bin", "broken"], FakeLink (fakeTreePath ["gone"])), fakeFile ["b", "bin", "other"]]
         in assertEqual
              "built"
              ( Built
                  [DanglingLink dangling, DanglingLink (fakeOut OP.</> asciiPath "bin" OP.</> asciiPath "broken")]
                  (Right (namedTree [("bin", Directory (namedTree [("other", Link (pkg "b" ["bin", "other"]) 5), ("tool", Link (pkg "a" ["bin", "tool"]) 5)]))]))
              )
              (fakeBuild store [Package (pkg "a" []) 5, Package (pkg "b" []) 5])
              `andThen` assertEqual "message" ("skipping dangling symlink '" <> hostPathText dangling <> "'") (warningText (DanglingLink dangling)),
      runTest "a package that is not a directory is left out with upstream's warning" $
        let file = pkg "file" []
         in assertEqual "built" (Built [NotIncluded file] (Right (namedTree [("bin", Link (pkg "a" ["bin"]) 6)]))) (fakeBuild (fakeStore [(file, FakeFile "a file"), fakeFile ["a", "bin", "tool"]]) [Package file 5, Package (pkg "a" []) 6])
              `andThen` assertEqual "message" ("not including \"" <> hostPathText file <> "\" in the user environment because it's not a directory") (warningText (NotIncluded file)),
      runTest "a path given twice is added once, at its lower priority number" $
        assertEqual "built" (Built [] (Right (namedTree [("bin", Link (pkg "a" ["bin"]) 3)]))) (fakeBuild (fakeStore [fakeFile ["a", "bin", "tool"]]) [Package (pkg "a" []) 5, Package (pkg "a" []) 3]),
      runTest "a directory where a link to a file stands fails whatever the priorities, in upstream's words" $
        let collision = LinkToNonDirectory (pkg "b" ["share"]) (pkg "a" ["share"])
         in assertEqual "built" (Built [] (Left collision)) (fakeBuild (fakeStore [fakeFile ["a", "share"], fakeFile ["b", "share", "x"]]) [Package (pkg "a" []) 3, Package (pkg "b" []) 5])
              `andThen` assertEqual "message" ("collision between \"" <> hostPathText (pkg "b" ["share"]) <> "\" and non-directory \"" <> hostPathText (pkg "a" ["share"]) <> "\"") (buildEnvFailureText collision),
      runTest "a file where a directory of the tree's own stands fails, in upstream's words" $
        let collision = FileOverDirectory (pkg "c" ["bin"]) (fakeOut OP.</> asciiPath "bin")
         in assertEqual "built" (Built [] (Left collision)) (fakeBuild (fakeStore [fakeFile ["a", "bin", "x"], fakeFile ["b", "bin", "y"], fakeFile ["c", "bin"]]) [Package (pkg "a" []) 1, Package (pkg "b" []) 2, Package (pkg "c" []) 3])
              `andThen` assertEqual "message" ("collision between non-directory '" <> hostPathText (pkg "c" ["bin"]) <> "' and directory '" <> hostPathText (fakeOut OP.</> asciiPath "bin") <> "'") (buildEnvFailureText collision),
      runTest "a package that is not there fails the build" $
        assertEqual
          "built"
          (Built [] (Left (ReadFailed (ReadFailure ("cannot read directory " <> hostPathText (pkg "missing" []))))))
          (fakeBuild (fakeStore [fakeFile ["a", "bin", "tool"]]) [Package (pkg "missing" []) 5]),
      runTest "a propagated-user-env-packages file splits on spaces and newlines alone" $
        assertEqual "tokens" ["a", "b", "c\td\r"] (propagatedTokens " a\n\nb  c\td\r\n"),
      -- A failure counts too: which pair a conflict names does not
      -- depend on the order either.  Each class is held to about a third
      -- of its share of 20000 cases at QuickCheck's sizes: a tree built in
      -- 69% of them, and two files meeting at one priority in 27%.
      runTestM "the tree does not depend on the order the packages are given in" $
        property . QC.checkCoverage . QC.forAll genFakeProfile $ \(store, packages) ->
          let built = builtTree (fakeBuild store packages)
              conflicted = case built of
                Left (FileConflict {}) -> True
                _ -> False
           in QC.cover 20 (isRight built) "the tree was built" $
                QC.cover 8 conflicted "two files met at one priority" $
                  QC.forAll (QC.shuffle packages) $
                    \shuffled -> fakeBuild store shuffled QC.=== fakeBuild store packages,
      runTestM "every link in the tree names a node that a package given or one propagated reaches" $
        property (QC.checkCoverage (QC.forAll genFakeProfile linksResolveIntoPackages))
    ]
  where
    pkg name rest = fakeTreePath (name : rest)
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | Elements, and the @derivations@ attribute @buildenv.nix@ makes of
-- them, with each separator a run of tokenizeString's separators.
genDerivationsCase :: QC.Gen ([Element], BS.ByteString)
genDerivationsCase = do
  elements <- QC.listOf genElement
  let tokens = concatMap elementTokens elements
  lead <- separators QC.listOf
  following <- traverse (const (separators QC.listOf1)) tokens
  pure (elements, BS.concat (lead : zipWith (<>) tokens following))
  where
    genElement = Element <$> QC.elements [Active, Inactive] <*> (fromIntegral <$> (QC.arbitrary :: QC.Gen Int32)) <*> QC.listOf genPath
    genPath = ("/nix/store/" <>) . BS8.pack <$> QC.listOf1 (QC.elements ['a' .. 'z'])
    separators runOf = BS8.pack <$> runOf (QC.elements " \t\n\r")
    elementTokens (Element activity priority paths) =
      [if activity == Active then "true" else "false", BS8.pack (show priority), BS8.pack (show (length paths))] ++ paths

-- | Reading the @derivations@ attribute of a @builtin:buildenv@
-- derivation (@builtinBuildenv@ in buildenv.cc).
testBuildenvDerivations :: IO [Bool]
testBuildenvDerivations = do
  putStrLn "builder/buildenv-derivations"
  sequence
    [ runTest "an empty attribute, or one of separators alone, names no elements" $
        assertEqual "empty" (Right []) (parseDerivations "")
          `andThen` assertEqual "separators" (Right []) (parseDerivations " \t\n\r  \n"),
      runTest "tokens are split on spaces, tabs, carriage returns and newlines, with the empty ones dropped" $
        assertEqual
          "elements"
          (Right [Element Active 5 ["/nix/store/a", "/nix/store/b"], Element Inactive 3 ["/nix/store/c"], Element Active 0 []])
          (parseDerivations "\n true \t5\r\n2  /nix/store/a\t\t/nix/store/b\nfalse 3 1 /nix/store/c\r\n\r\ntrue 0 0 \n"),
      runTest "only false makes an element inactive" $
        assertEqual "activities" (Right [Inactive, Active, Active, Active]) (map elementActivity <$> parseDerivations "false 1 0 False 1 0 0 1 0 true 1 0"),
      runTest "a priority is read as stoi reads it: space, a sign and digits, with whatever follows ignored" $
        assertEqual "priorities" (Right [5, -3, 7, 9, -2147483648, 2147483647]) (map elementPriority <$> parseDerivations "true 5.500000 0 true -3 0 true +7x 0 true \v9 0 true -2147483648 0 true 2147483647 0"),
      runTest "a priority no digit leads, or one out of an int's range, is refused before the count is read" $
        assertEqual "letters" (Left (BadPriority "high")) (parseDerivations "true high 0")
          `andThen` assertEqual "too large" (Left (BadPriority "2147483648")) (parseDerivations "true 2147483648 0")
          `andThen` assertEqual "sign alone" (Left (BadPriority "-")) (parseDerivations "true - 0")
          `andThen` assertEqual "no count after it" (Left (BadPriority "x")) (parseDerivations "true x"),
      runTest "an output count of -0 is zero, and a negative or non-numeric one is refused" $
        assertEqual "minus zero" (Right [Element Active 5 []]) (parseDerivations "true 5 -0")
          `andThen` assertEqual "negative" (Left (BadOutputCount "-1")) (parseDerivations "true 5 -1 /nix/store/a")
          `andThen` assertEqual "letters" (Left (BadOutputCount "one")) (parseDerivations "true 5 one /nix/store/a"),
      runTest "an attribute that ends inside an element is refused" $
        assertEqual "no priority" (Left EndsInsideElement) (parseDerivations "true")
          `andThen` assertEqual "no count" (Left EndsInsideElement) (parseDerivations "true 5")
          `andThen` assertEqual "too few paths" (Left EndsInsideElement) (parseDerivations "true 5 2 /nix/store/a"),
      runTest "an inactive element's paths are not packages" $
        assertEqual
          "packages"
          [("/nix/store/a", 5), ("/nix/store/b", 5), ("/nix/store/d", 2)]
          (elementPackages [Element Active 5 ["/nix/store/a", "/nix/store/b"], Element Inactive 1 ["/nix/store/c"], Element Active 2 ["/nix/store/d"]]),
      runTestM "elements written as buildenv.nix writes them, with any separators between their tokens, read back" $ do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll genDerivationsCase (\(elements, rendered) -> parseDerivations rendered QC.=== Right elements))
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
    ]

-- | A tree on disk as read back: each link by its target, each directory
-- by its entries.
data Shape = ShapeLink !OsPath | ShapeDirectory !(Map.Map OsPath Shape)
  deriving (Eq, Show)

-- | A tree's shape, without the priorities its links were made at.
shapeOf :: Tree -> Map.Map OsPath Shape
shapeOf = Map.map nodeShape
  where
    nodeShape node = case node of
      Link target _ -> ShapeLink target
      Directory sub -> ShapeDirectory (shapeOf sub)

-- | The shape of the tree in a directory on disk, links not followed.
readShape :: OsPath -> IO (Map.Map OsPath Shape)
readShape dir = do
  names <- OsDir.listDirectory dir
  Map.fromList <$> traverse (\name -> (name,) <$> entryShape (dir OP.</> name)) names
  where
    entryShape path = do
      isLink <- OsDir.pathIsSymbolicLink path
      if isLink then ShapeLink <$> OsDir.getSymbolicLinkTarget path else ShapeDirectory <$> readShape path

-- | @builtin:buildenv@ through the builder, in a derivation of
-- buildenv.nix's shape: two packages sharing @bin@, and an inactive
-- element naming a path that is not there, make the tree the golden case
-- of two packages sharing @bin@ describes, under the store's spelling of
-- their paths, with @manifest.nix@ linked to the manifest.  The manifest
-- is the one input, as nix-env's is, and the packages reach the closure
-- as its references.
testBuildenvBuildIO :: IO [Bool]
testBuildenvBuildIO = do
  putStrLn "builder/buildenv"
  canLink <- symlinksAvailable
  if not canLink
    then do
      putStrLn "  SKIP  cannot create symlinks here (Windows needs Developer Mode or elevation)"
      pure []
    else withTempStore $ \store -> do
      tmpBase <- getTemporaryDirectory
      let storeDir = stDir store
          stage name = tmpBase </> ("nova-nix-test-buildenv-" <> name)
          hello = StorePath (T.replicate 31 "0" <> "a") "hello"
          world = StorePath (T.replicate 31 "0" <> "b") "world"
          absent = StorePath (T.replicate 31 "0" <> "c") "absent"
          manifest = StorePath (T.replicate 31 "0" <> "d") "env-manifest.nix"
          environment = StorePath (T.replicate 31 "0" <> "f") "user-environment"
          canonical = storePathToText defaultStoreDir
          writeStaged path bytes = createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
          onDisk = OP.encodeFS . storePathToFilePath storeDir
      writeStaged (stage "hello" </> "bin" </> "hello") "hello"
      writeStaged (stage "hello" </> "share" </> "man" </> "hello.1") "manual"
      writeStaged (stage "world" </> "bin" </> "world") "world"
      writeStaged (stage "manifest") (TE.encodeUtf8 (T.unwords [canonical hello, canonical world]))
      addToStore store (stage "hello") hello Nothing []
      addToStore store (stage "world") world Nothing []
      addToStore store (stage "manifest") manifest Nothing [hello, world]
      let drv =
            Derivation
              { drvOutputs = [DerivationOutput {doName = "out", doPath = environment, doHashAlgo = "", doHash = ""}],
                drvInputDrvs = Map.empty,
                drvInputSrcs = [manifest],
                drvPlatform = OtherPlatform "builtin",
                drvBuilder = builtinBuildenvBuilder,
                drvArgs = [],
                drvEnv =
                  Map.fromList
                    [ ("derivations", TE.encodeUtf8 (T.unwords ["true", "5", "1", canonical world, "false", "5", "1", canonical absent, "true", "5", "1", canonical hello])),
                      ("manifest", TE.encodeUtf8 (canonical manifest))
                    ]
              }
      result <- buildDerivation (defaultBuildConfig storeDir) store drv testDrvPath
      case result of
        BuildFailure message code ->
          sequence [runTest "a buildenv derivation builds" (Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText message))]
        BuildSuccess built ->
          sequence
            [ runTest "a buildenv derivation builds" Pass,
              runTestM "its output is the tree of the golden case, with manifest.nix linked to the manifest" $ do
                helloRoot <- onDisk hello
                worldRoot <- onDisk world
                manifestPath <- onDisk manifest
                helloBin <- OsDir.canonicalizePath (helloRoot OP.</> asciiPath "bin")
                made <- onDisk built >>= readShape
                let expected = Map.insert (asciiPath "manifest.nix") (ShapeLink manifestPath) (shapeOf (sharedBinTree helloRoot helloBin worldRoot))
                pure (assertEqual "tree" expected made),
              runTestM "its output references the packages and the manifest" $ do
                references <- queryReferences (stDB store) built
                pure (assertEqual "references" (Set.fromList (map (T.pack . storePathToFilePath storeDir) [hello, world, manifest])) (Set.fromList references))
            ]

-- | An exception a builtin raises ends the build as an error the builtin
-- threw does, as upstream's builder process takes any exception of its
-- builtin: in the build log, as a builder that exited 1.  An asynchronous
-- one, which is not the builtin's, ends the build, and the log holds
-- nothing of it.  The exception is raised by the logger the builtin gives
-- its one warning, for a package that is not a directory.
testBuiltinRaisesIO :: IO [Bool]
testBuiltinRaisesIO = do
  putStrLn "builder/builtin-raises"
  withTempStore $ \store -> do
    tmpBase <- getTemporaryDirectory
    let staged = tmpBase </> "nova-nix-test-builtin-raises"
        file = StorePath (T.replicate 31 "0" <> "a") "plain-file"
        environment = StorePath (T.replicate 31 "0" <> "f") "user-environment"
        canonical = storePathToText defaultStoreDir file
        drv =
          Derivation
            { drvOutputs = [DerivationOutput {doName = "out", doPath = environment, doHashAlgo = "", doHash = ""}],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [file],
              drvPlatform = OtherPlatform "builtin",
              drvBuilder = builtinBuildenvBuilder,
              drvArgs = [],
              drvEnv = Map.fromList [("derivations", TE.encodeUtf8 (T.unwords ["true", "5", "1", canonical])), ("manifest", TE.encodeUtf8 canonical)]
            }
        -- The build, with a logger that raises the exception when it is
        -- told a warning, and what it logged.
        raising :: (Exception e) => e -> IO (Either SomeException BuildResult, [BS.ByteString])
        raising exception = do
          recorded <- newIORef []
          let record line = atomicModifyIORef' recorded (\earlier -> (line : earlier, ()))
              logger = plainLogger (\level message -> when (level == LevelWarn) (throwIO exception) *> logAt (stLogger store) level message) record
          outcome <- try (buildDerivation (defaultBuildConfig (stDir store)) store {stLogger = logger} drv testDrvPath)
          logged <- readIORef recorded
          pure (outcome, reverse logged)
    createDirectoryIfMissing True (takeDirectory staged)
    BS.writeFile staged "not a directory"
    addToStore store staged file Nothing []
    synchronous <-
      runTestM "an exception a builtin raises is an error in the build log, and the build fails as a builder that exited 1 does" $ do
        (outcome, logged) <- raising (userError "the logger refused")
        pure $ case outcome of
          Right result
            | result == failedText (exitedMessage testDrvPath 1 [environment]) 1 ->
                assertEqual "log" ["\ESC[31;1merror:\ESC[0m the logger refused"] logged
          other -> Fail ("expected a builder that exited 1, got " <> T.pack (either show show other))
    asynchronous <-
      runTestM "an asynchronous exception ends the build, and is not an error of the builtin's" $ do
        (outcome, logged) <- raising ThreadKilled
        pure $ case outcome of
          Left raised | Just ThreadKilled <- fromException raised -> assertEqual "log" [] logged
          other -> Fail ("expected the exception to end the build, got " <> T.pack (either show show other))
    pure [synchronous, asynchronous]

-- | The sandbox's refusals reach a builtin too, since upstream decides the
-- sandbox before it starts any builder: before the builtin runs, so
-- before its own checks, and with the builtin's name unread.  A known
-- builtin that would fail on its own and a name nova-nix has none for
-- are refused the same, the build log empty.  A builtin still runs in
-- this process, outside the sandbox, whether the sandbox is available,
-- which a helper that passes its probe stands for, or falls back, and a
-- helper that is missing, which it never runs through, refuses it
-- nothing.
testBuiltinSandboxIO :: IO [Bool]
testBuiltinSandboxIO = do
  putStrLn "builder/builtin-sandbox"
  withTempStore $ \store -> do
    let outSP = StorePath (T.replicate 31 "b" <> "d") "builtin-sandbox"
        sandboxedBy helper fallback = (defaultBuildConfig (stDir store)) {bcSandbox = Sandbox.defaultSandboxConfig {Sandbox.scMode = Sandbox.SandboxEnabled, Sandbox.scFallback = fallback, Sandbox.scHelper = helper}}
        sandboxed = sandboxedBy Nothing
        builtinDrv builder attrs =
          let plain = mkTestBuildDrv "sh" outSP ""
           in plain {drvBuilder = builder, drvArgs = [], drvPlatform = OtherPlatform "builtin", drvEnv = Map.union (Map.fromList attrs) (drvEnv plain)}
        -- The builtins nova-nix has but would fail on their own, for want
        -- of their attributes, and one it has none of.
        builders = ["builtin:buildenv", "builtin:fetchzip", "builtin:nonesuch"]
        refusedAs config attrs message =
          traverse
            ( \builder ->
                runTestM (TE.decodeLatin1 builder <> " is refused before it runs: " <> message) $
                  assertEqual "build and log" (failedText message 1, []) <$> buildRecording config store (builtinDrv builder attrs)
            )
            builders
        drvText = storePathToText defaultStoreDir testDrvPath
        ranBuiltin = failedText (exitedMessage testDrvPath 1 [outSP]) 1
    noChroot <-
      refusedAs
        (sandboxed Sandbox.FallBackUnsandboxed)
        [("__noChroot", "1")]
        ("derivation '" <> drvText <> "' has '__noChroot' set, but that's not allowed when 'sandbox' is 'true'")
    profile <-
      if SI.os == "darwin"
        then
          refusedAs
            (sandboxed Sandbox.FallBackUnsandboxed)
            [("__sandboxProfile", "(allow default)")]
            ("derivation '" <> drvText <> "' specifies a sandbox profile, but this is only allowed when 'sandbox' is 'relaxed'")
        else pure []
    -- A helper whose probe fails stands for a system that cannot make the
    -- sandbox: macOS refuses whatever sandbox-fallback says, and Linux
    -- does where it is off.
    unavailable <-
      if SI.os == "mingw32"
        then pure []
        else withProbingHelper "printf 'userns 1 -1\\n'\nexit 1" $ \helper ->
          refusedAs
            (sandboxedBy (Just helper) Sandbox.RefuseUnsandboxed)
            []
            (if SI.os == "darwin" then "while setting up the build environment: failed to configure sandbox" else "this system does not support the kernel namespaces that are required for sandboxing; use '--no-sandbox' to disable sandboxing")
    -- No helper is given, which a builtin, never run through it, does not
    -- mind: it runs in this process and ends in its own words, whatever
    -- sandbox-fallback says.
    missing <-
      if SI.os == "mingw32"
        then pure []
        else
          sequence
            [ runTestM "a builtin runs in this process when no helper is found, though sandbox-fallback is off" $
                assertEqual "build and log" (ranBuiltin, nonesuchBuiltinLog) <$> buildRecording (sandboxed Sandbox.RefuseUnsandboxed) store (nonesuchBuiltinDrv outSP)
            ]
    -- A program that exits 0 at once is a helper whose probe passes, so
    -- the sandbox is available and no fallback is asked for.  Were the
    -- builtin run through it, nothing would end in its own words.
    available <- do
      passing <- if SI.os == "mingw32" then pure Nothing else Dir.findExecutable "true"
      traverse
        ( \helper ->
            let config = sandboxedBy (Just helper) Sandbox.RefuseUnsandboxed
             in sequence
                  [ runTestM "builtin:fetchzip runs in this process when the sandbox is available, and ends in its own words" $
                      assertEqual "build and log" (ranBuiltin, ["\ESC[31;1merror:\ESC[0m builtin:fetchzip: derivation has no 'url' or 'urls'"]) <$> buildRecording config store (builtinDrv "builtin:fetchzip" []),
                    runTestM "a builtin nova-nix has none of runs in this process when the sandbox is available, and ends in its own words" $
                      assertEqual "build and log" (ranBuiltin, nonesuchBuiltinLog) <$> buildRecording config store (nonesuchBuiltinDrv outSP)
                  ]
        )
        (maybeToList passing)
    pure (noChroot <> profile <> unavailable <> missing <> concat available)

-- | A builder named @builtin:@ for a builtin nova-nix does not have fails
-- the build as a builder that exited 1 does, and no program is spawned: a
-- spawned builder of that name could not report it so.  The build log
-- holds what upstream's builder process writes when it throws, an error
-- in red naming the builtin, its name in magenta, as the bytes it is.  The
-- derivation's platform does not matter, as upstream checks none of a
-- builtin's.
testUnknownBuiltinIO :: IO [Bool]
testUnknownBuiltinIO = do
  putStrLn "builder/unknown-builtin"
  withTempStore $ \store -> do
    let outSP = StorePath (T.replicate 31 "b" <> "d") "unknown-builtin"
        build platform builder =
          buildRecording
            (defaultBuildConfig (stDir store))
            store
            (mkTestBuildDrv "sh" outSP "") {drvBuilder = builder, drvArgs = [], drvPlatform = platform}
        -- The first line of what upstream's error writes, up to the name.
        lead = "\ESC[31;1merror:\ESC[0m unsupported builtin builder '\ESC[35;1m"
        trail = "\ESC[0m'"
        refusals =
          [ ("nonesuch", [lead <> "nonesuch" <> trail]),
            -- A name that only begins with a builtin's name is not that builtin.
            ("fetchurls", [lead <> "fetchurls" <> trail]),
            ("", [lead <> trail]),
            (TE.encodeUtf8 "caf\233", [lead <> TE.encodeUtf8 "caf\233" <> trail]),
            -- The bytes of a name that is not UTF-8 reach the log as they are.
            (BS.pack [0xFF], [lead <> BS.pack [0xFF] <> trail]),
            -- A later line of an error is indented under its first, and a
            -- C string ends at its first NUL.
            ("a\nb", [lead <> "a", "       b" <> trail]),
            ("a\0b", [lead <> "a"])
          ]
        refused = failedText (exitedMessage testDrvPath 1 [outSP]) 1
    named <-
      traverse
        ( \(name, expected) ->
            runTestM ("a derivation whose builder is builtin: and " <> T.pack (show name) <> " fails as a builder that exited 1, naming the builtin in the build log") $
              assertEqual "build and log" (refused, expected) <$> build currentPlatform ("builtin:" <> name)
        )
        refusals
    platformFree <-
      runTestM "a derivation of the builtin platform is refused the same, as upstream checks no builtin's platform" $
        assertEqual "build and log" (refused, [lead <> "nonesuch" <> trail]) <$> build (OtherPlatform "builtin") "builtin:nonesuch"
    pure (named <> [platformFree])

-- | What a build does with the builder a derivation names
-- ('builderActionOf'), and what a configuration that refuses builders does
-- about it ('builderRefusalFor', 'realiseEffects').  A builder is a program
-- unless its name starts with @builtin:@ in exactly that case, as upstream
-- tells them apart; of the builtins, those that decode an archive or a NAR
-- a client supplies are told from those that decode none, by the builtin's
-- name and the attribute that turns unpacking on.  A refused build is made
-- under the outputs' locks, and succeeds where they are valid once the
-- locks are held; a refused check takes no lock.
testBuilderAdmissionIO :: IO [Bool]
testBuilderAdmissionIO = do
  putStrLn "builder/admission"
  classified <-
    sequence
      [ runTest "a builder is classified by what a build does with it, from its name and, for builtin:fetchurl, its unpack attribute" $
          assertEqual
            "actions"
            [(builder, attrs, action) | (builder, attrs, action, _) <- cases]
            [(builder, attrs, builderActionOf (derivationWith builder attrs)) | (builder, attrs, _, _) <- cases],
        runTest "a configuration that refuses builders refuses those that spawn a program or decode data a client supplies, and no other, and a configuration that admits them refuses none" $
          assertEqual
            "refusals"
            [(builder, attrs, if refused then Just refusal else Nothing) | (builder, attrs, _, refused) <- cases]
            [(builder, attrs, builderRefusalFor (under (BuildersRefused refusal)) (derivationWith builder attrs)) | (builder, attrs, _, _) <- cases]
            `andThen` assertEqual
              "admitted"
              [(builder, attrs, Nothing) | (builder, attrs, _, _) <- cases]
              [(builder, attrs, builderRefusalFor (under BuildersAdmitted) (derivationWith builder attrs)) | (builder, attrs, _, _) <- cases]
            `andThen` assertEqual "by default" Nothing (builderRefusalFor (defaultBuildConfig (StoreDir "/nix/store")) (derivationWith "/bin/sh" []))
            `andThen` assertEqual
              "a configuration that refuses programs refuses those that spawn one, and runs every builtin"
              [(builder, attrs, if action == SpawnsProgram then Just refusal else Nothing) | (builder, attrs, action, _) <- cases]
              [(builder, attrs, builderRefusalFor (under (ProgramsRefused refusal)) (derivationWith builder attrs)) | (builder, attrs, _, _) <- cases]
      ]
  refusedBuilds <-
    traverse
      ( \(builder, attrs) ->
          inFreshStore ("a build of " <> TE.decodeLatin1 builder <> " with " <> T.pack (show attrs) <> " that is refused where its outputs are not valid is the refusal, with no activity started and the outputs not made") $ \store -> do
            reports <- newIORef []
            result <- building (recording store reports (const (pure ()))) (derivationWith builder attrs)
            reported <- readIORef reports
            valid <- isValid store outSP
            pure (assertEqual "result" refusedAs result `andThen` assertEqual "activities" [] (activities reported) `andThen` assertEqual "valid" False valid)
      )
      [("/bin/sh", []), ("builtin:unpack", []), ("builtin:fetchzip", []), ("builtin:fetchurl", [("unpack", "1")])]
  -- The output is not valid when the build asks, and the test makes it so
  -- once the build is waiting for the lock the test holds.
  adopted <-
    traverse
      ( \(kind, admission) ->
          inFreshStore (kind <> " build whose outputs became valid while it waited for their locks succeeds, with no activity started") $ \store -> do
            reports <- newIORef []
            waiting <- newEmptyMVar
            held <- acquirePathLock testLogger (stDir store) outSP
            (announced, result) <- withAsync (buildingUnder admission (recording store reports (\_ -> void (tryPutMVar waiting ()))) (derivationWith "/bin/sh" [])) $ \build -> do
              announced <- timeout processWaitMicros (takeMVar waiting)
              makeValid store
              releasePathLock held
              (,) announced <$> wait build
            reported <- readIORef reports
            pure (assertEqual "the build waited for the lock" (Just ()) announced `andThen` assertEqual "result" (Right ()) result `andThen` assertEqual "activities" [] (activities reported))
      )
      [("a refused", BuildersRefused refusal), ("an admitted", BuildersAdmitted)]
  alreadyValid <-
    inFreshStore "a refused build whose outputs are valid succeeds, with no activity started" $ \store -> do
      reports <- newIORef []
      makeValid store
      result <- building (recording store reports (const (pure ()))) (derivationWith "/bin/sh" [])
      reported <- readIORef reports
      pure (assertEqual "result" (Right ()) result `andThen` assertEqual "activities" [] (activities reported))
  -- A check that took the output's lock would wait for the test's, which
  -- it holds until the check is answered or the wait ends.
  refusedCheck <-
    inFreshStore "a refused check is the refusal where the outputs are valid, and takes no lock" $ \store -> do
      reports <- newIORef []
      makeValid store
      held <- acquirePathLock testLogger (stDir store) outSP
      outcome <- timeout processWaitMicros (checking (recording store reports (const (pure ()))) (derivationWith "/bin/sh" [])) `finally` releasePathLock held
      reported <- readIORef reports
      pure (assertEqual "answered while the output's lock was held" (Just refusedAs) outcome `andThen` assertEqual "activities" [] (activities reported))
  pure (classified <> concat refusedBuilds <> concat adopted <> alreadyValid <> refusedCheck)
  where
    outSP = StorePath (T.replicate 31 "b" <> "f") "admission"
    refusal = BuilderRefusal "why" "what to do"
    under = underAt (StoreDir "/nix/store")
    underAt storeDir admission = (defaultBuildConfig storeDir) {bcBuilderAdmission = admission}
    derivationWith builder attrs = (mkTestBuildDrv "sh" outSP "") {drvBuilder = builder, drvEnv = Map.fromList attrs}
    -- The realisation's effects over a store, whose locks a build takes in
    -- its own directory.
    building = buildingUnder (BuildersRefused refusal)
    buildingUnder admission store drv = let config = underAt (stDir store) admission in runRealising config (Realise.reBuild (realiseEffects config store) drv testDrvPath Set.empty)
    checking store drv = let config = underAt (stDir store) (BuildersRefused refusal) in runRealising config (Realise.reCheck (realiseEffects config store) drv testDrvPath (DerivationOutput "out" outSP "" "" :| []))
    refusedAs = Left (Realise.BuilderStopped Realise.InputRejectedFault (TE.encodeUtf8 (Realise.refusedBuildMessage testDrvPath "why" "what to do")))
    -- A test over a store of its own, as one test.
    inFreshStore name body = withTempStore (\store -> pure <$> runTestM name (body store))
    -- The store with a logger that keeps each activity it is told of and
    -- reports each message to the function given.
    recording store reports onMessage = store {stLogger = logger}
      where
        logger =
          (textLogger (\_ message -> onMessage message) (const (pure ())))
            { logActivity = \start -> Started (const (pure ())) (logActivity logger) (keep ReportedStop) <$ keep (ReportedStart start)
            }
        keep report = atomicModifyIORef' reports (\earlier -> (report : earlier, ()))
    activities = filter (not . isMessage)
    makeValid store = registerPaths (stDB store) [PathRegistration outSP ("sha256:" <> T.replicate 52 "0") 1 Nothing [] NotUltimate Set.empty Nothing RegisteredNow]
    -- Each builder, the attributes it is given, what a build does with it,
    -- and whether a configuration that refuses builders refuses it.  The
    -- prefix is compared in exactly its case, as upstream compares it, so
    -- another spelling names a program to spawn; a name nova-nix has no
    -- builtin of only fails; and @unpack@ is the one @builtin:fetchurl@
    -- reads, true when it is exactly @1@, as upstream reads it.
    cases :: [(BS.ByteString, [(Text, BS.ByteString)], BuilderAction, Bool)]
    cases =
      [ ("/bin/sh", [], SpawnsProgram, True),
        ("", [], SpawnsProgram, True),
        ("builtinx", [], SpawnsProgram, True),
        ("Builtin:fetchurl", [], SpawnsProgram, True),
        ("BUILTIN:unpack", [], SpawnsProgram, True),
        ("builtin:fetchurl", [], RunsInProcess, False),
        ("builtin:fetchurl", [("executable", "1")], RunsInProcess, False),
        ("builtin:fetchurl", [("unpack", "1")], DecodesInProcess, True),
        ("builtin:fetchurl", [("unpack", "1"), ("executable", "1")], DecodesInProcess, True),
        ("builtin:fetchurl", [("unpack", "")], RunsInProcess, False),
        ("builtin:fetchurl", [("unpack", "0")], RunsInProcess, False),
        ("builtin:fetchurl", [("unpack", "true")], RunsInProcess, False),
        ("builtin:fetchzip", [], DecodesInProcess, True),
        ("builtin:fetchzip", [("unpack", "0")], DecodesInProcess, True),
        ("builtin:unpack", [], DecodesInProcess, True),
        ("builtin:buildenv", [], RunsInProcess, False),
        ("builtin:buildenv", [("unpack", "1")], RunsInProcess, False),
        ("builtin:nonesuch", [], RunsInProcess, False),
        ("builtin:Fetchurl", [("unpack", "1")], RunsInProcess, False),
        ("builtin:fetchurls", [], RunsInProcess, False),
        ("builtin:", [], RunsInProcess, False)
      ]

-- | @builtin:buildenv@ through the builder, over packages in the store: a
-- package the derivation takes as an input, and what a link inside it
-- leads to when that is an input too, are linked as they always were.  A
-- path outside the derivation's inputs is as one that is not there: a
-- link in a package that leads to one, or that leaves them and comes back
-- in, or leaves them into a loop, is skipped with a dangling link's
-- warning and left out of the profile, a file naming propagated packages
-- there is ignored, and a package there fails the build as a missing one
-- does.  A loop inside them fails the build as the system's own status of
-- it does.
testBuildenvInputs :: IO [Bool]
testBuildenvInputs = do
  putStrLn "builder/buildenv-inputs"
  canLink <- symlinksAvailable
  if not canLink
    then do
      putStrLn "  SKIP  cannot create symlinks here (Windows needs Developer Mode or elevation)"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let outside = tmpBase </> "nova-nix-test-buildenv-inputs-outside"
      bracket_ (forceRemoveIfExists outside) (forceRemoveIfExists outside) $ withTempStore $ \store -> do
        -- What a listing of a directory that is not there fails with here,
        -- which is what a package that is not there fails with.
        absentReason <- T.pack <$> absentWords Dir.listDirectory (tmpBase </> "nova-nix-test-buildenv-inputs-not-there")
        let storeDir = stDir store
            at = storePathToFilePath storeDir
            canonical = storePathToText defaultStoreDir
            hello = lettered 'a' "hello"
            world = lettered 'b' "world"
            stray = lettered 'c' "stray"
            toWorld = lettered 'd' "to-world"
            toOutside = lettered 'f' "to-outside"
            innerWorld = lettered 'g' "inner-world"
            innerOutside = lettered 'h' "inner-outside"
            propagatedOutside = lettered 'i' "propagated-outside"
            manifest = lettered 'j' "manifest.nix"
            innerOutsideDir = lettered 'k' "inner-outside-dir"
            innerStray = lettered 'l' "inner-stray"
            innerRun = lettered 'm' "inner-run"
            innerLoop = lettered 'n' "inner-loop"
            innerBack = lettered 'q' "inner-back"
            innerSpin = lettered 'p' "inner-spin"
            innerPast = lettered 'r' "inner-past"
            innerChain = lettered 's' "inner-chain"
            innerLongChain = lettered 'v' "inner-long-chain"
            chainName :: Int -> FilePath
            chainName hop = "c" <> show hop
            output letter = StorePath (T.replicate 31 "0" <> T.singleton letter) "user-environment"
            writeStaged path bytes = createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
            propagatedFile = at propagatedOutside </> "nix-support" </> "propagated-user-env-packages"
            -- Each package lists one file in bin.
            planted =
              [ (hello, "hello"),
                (world, "world"),
                (stray, "stray")
              ]
            drvOf built derivationPaths manifestPath =
              Derivation
                { drvOutputs = [DerivationOutput {doName = "out", doPath = built, doHashAlgo = "", doHash = ""}],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [manifest],
                  drvPlatform = OtherPlatform "builtin",
                  drvBuilder = builtinBuildenvBuilder,
                  drvArgs = [],
                  drvEnv =
                    Map.fromList
                      [ ("derivations", TE.encodeUtf8 (T.unwords (concat [["true", "5", "1", canonical path] | path <- derivationPaths]))),
                        ("manifest", TE.encodeUtf8 (canonical manifestPath))
                      ]
                }
            -- A build, with the warnings it gave and the lines of its build log.
            ran built derivationPaths manifestPath = do
              said <- newIORef []
              written <- newIORef []
              let remember ref item = atomicModifyIORef' ref (\earlier -> (item : earlier, ()))
                  recording = store {stLogger = textLogger (const (remember said)) (remember written)}
              result <- buildDerivation (defaultBuildConfig storeDir) recording (drvOf built derivationPaths manifestPath) testDrvPath
              messages <- reverse <$> readIORef said
              logged <- reverse <$> readIORef written
              pure (result, filter (T.isPrefixOf "warning: ") messages, logged)
            buildLogged built derivationPaths manifestPath = (\(result, warnings, _) -> (result, warnings)) <$> ran built derivationPaths manifestPath
            build built derivationPaths manifestPath = (\(result, _, _) -> result) <$> ran built derivationPaths manifestPath
            -- The build linked the package's bin at the path given.
            linkedBin expected result = case result of
              BuildSuccess built -> assertEqual "bin" expected <$> Dir.getSymbolicLinkTarget (at built </> "bin")
              BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message))
            -- The build made a bin of the names given, and warned once of
            -- each link given, upstream's warning for a link that leads
            -- nowhere, which it names by its place in the profile.
            leftOut names links (result, warnings) = case result of
              BuildSuccess built -> do
                entries <- sort <$> Dir.listDirectory (at built </> "bin")
                let skipped = filter (T.isPrefixOf "warning: skipping dangling symlink '") warnings
                pure $
                  assertEqual "bin" names entries
                    `andThen` assertEqual "warnings" (length links) (length warnings)
                    `andThen` assertEqual "skipped" True (and [any (T.isSuffixOf (hostPathText (asciiPath "bin" OP.</> asciiPath link) <> "'")) skipped | link <- links])
              BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message))
            -- The build failed with the error holding the text, in the
            -- build log, and registered nothing.
            refusedAs built expected (result, _, logged) = threwInLog store built expected (result, logged)
            -- A package that is not there is a directory that cannot be read.
            absentPackage path = "cannot read directory \"" <> T.pack (at path) <> "\": " <> absentReason
            -- A link that is a loop is a path whose status cannot be had.
            loopStatus path = "getting status of \"" <> T.pack path <> "\": " <> T.pack (ioe_description loopFailure)
        for_ planted (\(sp, name) -> writeStaged (at sp </> "bin" </> name) (TE.encodeUtf8 (T.pack name)))
        writeStaged (at manifest) "manifest"
        writeStaged (outside </> "dir" </> "leaked") "leaked"
        writeStaged (outside </> "file") (TE.encodeUtf8 (canonical stray))
        for_ [innerWorld, innerOutside, innerOutsideDir, innerStray, innerRun, innerLoop, innerBack, innerSpin, innerPast, innerChain, innerLongChain] (\sp -> writeStaged (at sp </> "bin" </> "placeholder") "inner")
        Dir.createFileLink ("placeholder" </> "..") (at innerPast </> "bin" </> "past")
        for_ [(innerChain, hopLimit), (innerLongChain, hopLimit + 1)] $ \(sp, count) ->
          for_ [1 .. count] $ \hop ->
            Dir.createFileLink (if hop == count then "placeholder" else chainName (hop + 1)) (at sp </> "bin" </> chainName hop)
        writeStaged (at propagatedOutside </> "bin" </> "placeholder") "propagated"
        createDirectoryIfMissing True (takeDirectory propagatedFile)
        Dir.createFileLink (at world </> "bin" </> "world") (at innerWorld </> "bin" </> "inner")
        Dir.createFileLink (outside </> "file") (at innerOutside </> "bin" </> "inner")
        Dir.createDirectoryLink (outside </> "dir") (at innerOutsideDir </> "bin" </> "dir")
        Dir.createFileLink (at stray </> "bin" </> "stray") (at innerStray </> "bin" </> "inner")
        Dir.createFileLink "/run/current-system/sw/bin/nova-nix-test-absent" (at innerRun </> "bin" </> "run")
        Dir.createFileLink "loop" (at innerLoop </> "bin" </> "loop")
        Dir.createFileLink (outside </> "back") (at innerBack </> "bin" </> "back")
        Dir.createFileLink (at world </> "bin" </> "world") (outside </> "back")
        Dir.createFileLink (outside </> "spin") (at innerSpin </> "bin" </> "spin")
        Dir.createFileLink "spin" (outside </> "spin")
        Dir.createFileLink (outside </> "file") propagatedFile
        Dir.createFileLink (entryNameOf world) (at toWorld)
        Dir.createDirectoryLink (outside </> "dir") (at toOutside)
        let taken = [hello, world, toWorld, toOutside, innerWorld, innerOutside, innerOutsideDir, innerStray, innerRun, innerLoop, innerBack, innerSpin, innerPast, innerChain, innerLongChain, propagatedOutside]
        registerPlanted store (map (,[]) (taken ++ [stray]) ++ [(manifest, taken)])
        sequence
          [ runTestM "a package the derivation takes as an input is linked" $
              build (output '1') [hello] manifest >>= linkedBin (at hello </> "bin"),
            runTestM "an input that is a link to another input is linked as a package" $
              build (output '2') [toWorld] manifest >>= linkedBin (at toWorld </> "bin"),
            -- A directory two packages share is read entry by entry, links
            -- in it included.
            runTestM "a link in a package to a file of another input is linked, where the package's directory is shared" $ do
              result <- build (output '3') [hello, innerWorld] manifest
              case result of
                BuildSuccess built -> assertEqual "inner" (at innerWorld </> "bin" </> "inner") <$> Dir.getSymbolicLinkTarget (at built </> "bin" </> "inner")
                BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message)),
            runTestM "a package in the store that the derivation does not take fails the build as a missing package does" $
              ran (output '4') [stray] manifest >>= refusedAs (output '4') (absentPackage stray),
            runTestM "a package that is a link to a directory outside the store fails the build as a missing package does, and what is in the directory is not linked" $
              ran (output '5') [toOutside] manifest >>= refusedAs (output '5') (absentPackage toOutside),
            runTestM "a link in a package to a file outside the store is skipped with a dangling link's warning, where the package's directory is shared" $
              buildLogged (output '6') [hello, innerOutside] manifest >>= leftOut ["hello", "placeholder"] ["inner"],
            runTestM "a link in a package to a directory outside the store is skipped the same way, and nothing in the directory is read" $
              buildLogged (output '7') [hello, innerOutsideDir] manifest >>= leftOut ["hello", "placeholder"] ["dir"],
            runTestM "a link in a package to a store path the derivation does not take is skipped the same way" $
              buildLogged (output '8') [hello, innerStray] manifest >>= leftOut ["hello", "placeholder"] ["inner"],
            -- The outcome is the same with or without the closure, since the
            -- link leads nowhere on the system: it guards that such a link
            -- stays a dangling one and does not become a failure.
            runTestM "regression guard: an absolute link in a package to a path that is not there is skipped with a dangling link's warning, and the build succeeds" $
              buildLogged (output '9') [hello, innerRun] manifest >>= leftOut ["hello", "placeholder"] ["run"],
            runTestM "a link in a package that leaves the inputs and comes back into them is skipped the same way" $
              buildLogged (output 'c') [hello, innerBack] manifest >>= leftOut ["hello", "placeholder"] ["back"],
            runTestM "a link in a package that leaves the inputs into a loop is skipped the same way" $
              buildLogged (output 'd') [hello, innerSpin] manifest >>= leftOut ["hello", "placeholder"] ["spin"],
            runTestM "a link in a package to the parent of a file is skipped with a dangling link's warning, as the system's status of it is not a directory" $
              buildLogged (output 'g') [hello, innerPast] manifest >>= leftOut ["hello", "placeholder"] ["past"],
            runTestM "a chain of links in a package as long as the system follows is linked" $ do
              result <- build (output 'h') [hello, innerChain] manifest
              case result of
                BuildSuccess built -> assertEqual "c1" (at innerChain </> "bin" </> chainName 1) <$> Dir.getSymbolicLinkTarget (at built </> "bin" </> chainName 1)
                BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message)),
            runTestM "a chain of links in a package one longer is a loop and fails the build as the system's status of it does" $
              ran (output 'i') [hello, innerLongChain] manifest >>= refusedAs (output 'i') (loopStatus (at innerLongChain </> "bin" </> chainName 1)),
            runTestM "a link in a package that is a loop fails the build as the system's status of it does" $
              ran (output 'f') [hello, innerLoop] manifest >>= refusedAs (output 'f') (loopStatus (at innerLoop </> "bin" </> "loop")),
            runTestM "a propagated-user-env-packages file that is a link to a file outside the store is ignored as a missing one is, and the packages it names are not linked" $ do
              (result, warnings) <- buildLogged (output 'a') [propagatedOutside] manifest
              linked <- linkedBin (at propagatedOutside </> "bin") result
              pure (linked `andThen` assertEqual "warnings" [] warnings),
            -- Upstream links the manifest and does not read it.
            runTestM "a manifest the derivation does not take is linked without being read" $ do
              result <- build (output 'b') [hello] stray
              case result of
                BuildSuccess built -> assertEqual "manifest.nix" (at stray) <$> Dir.getSymbolicLinkTarget (at built </> "manifest.nix")
                BuildFailure message _ -> pure (Fail ("build failed: " <> bytesText message))
          ]

-- | The output of a builtin is created exclusively: a link at the output
-- path is not followed, whatever it leads to, the build fails in the
-- store's words, and what the link leads to is left as it was.  The
-- builtins run on their own, since a build clears an output's path
-- before it runs one.
testBuiltinOutputs :: IO [Bool]
testBuiltinOutputs = do
  putStrLn "builder/builtin-outputs"
  canLink <- symlinksAvailable
  if not canLink
    then [] <$ putStrLn "  SKIP  a link needs symlink privilege"
    else do
      tmpBase <- getTemporaryDirectory
      let elsewhere = tmpBase </> "nova-nix-test-builtin-outputs-elsewhere"
      bracket_ (forceRemoveIfExists elsewhere) (forceRemoveIfExists elsewhere) $ withTempStore $ \store -> do
        let storeDir = stDir store
            archive = lettered 'a' "archive.tar.gz"
            package = lettered 'b' "package"
            manifest = lettered 'c' "manifest.nix"
            kept = elsewhere </> "kept"
            absent = elsewhere </> "absent"
            canonical = storePathToText defaultStoreDir
            derivation builder env =
              Derivation
                { drvOutputs = [],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = OtherPlatform "builtin",
                  drvBuilder = builder,
                  drvArgs = [],
                  drvEnv = Map.fromList [(key, TE.encodeUtf8 value) | (key, value) <- env]
                }
            unpacking = derivation builtinUnpackBuilder [(envSrcs, canonical archive)]
            buildingEnv = derivation builtinBuildenvBuilder [("derivations", T.unwords ["true", "5", "1", canonical package]), ("manifest", canonical manifest)]
            outputAt name = unStoreDir storeDir </> name
            -- A file whose name is taken is refused in upstream's words.
            fileRefusal path = "creating file '" <> quotedAsCxx path <> "': File exists"
        createDirectoryIfMissing True elsewhere
        BS.writeFile kept "kept"
        closure <- inputClosureOf storeDir [archive, package, manifest]
        for_ [(outputAt "unpack-out", elsewhere), (outputAt "buildenv-out", absent)] (\(link, target) -> Dir.createDirectoryLink target link)
        for_ [(outputAt "file-out-kept", kept), (outputAt "file-out-absent", absent)] (\(link, target) -> Dir.createFileLink target link)
        sequence
          [ runTestM "builtin:unpack does not follow a link at its output path, and leaves the directory it leads to as it was" $ do
              result <- runBuiltinUnpack closure defaultUnpackLimits unpacking [("out", outputAt "unpack-out")]
              left <- Dir.listDirectory elsewhere
              pure (assertEqual "result" (Left ("builtin:unpack: path '" <> T.pack (outputAt "unpack-out") <> "' already exists")) result `andThen` assertEqual "directory" ["kept"] left),
            runTestM "builtin:buildenv does not follow a link at its output path, and creates nothing where it leads" $ do
              result <- runBuiltinBuildenv (stLogger store) closure buildingEnv [("out", outputAt "buildenv-out")]
              created <- Dir.doesPathExist absent
              pure (assertEqual "result" (Left ("builtin:buildenv: creating directory '" <> T.pack (outputAt "buildenv-out") <> "': File exists")) result `andThen` assertEqual "created" False created),
            runTestM "a file output is not created through a link to a file, or through a link to a path that is not there" $ do
              throughFile <- OP.encodeFS (outputAt "file-out-kept") >>= \path -> withNewTreeFile path (`BS.hPut` "written")
              throughNothing <- OP.encodeFS (outputAt "file-out-absent") >>= \path -> withNewTreeFile path (`BS.hPut` "written")
              contents <- BS.readFile kept
              created <- Dir.doesPathExist absent
              pure
                ( assertEqual "link to a file" (Left (fileRefusal (outputAt "file-out-kept"))) throughFile
                    `andThen` assertEqual "link to nothing" (Left (fileRefusal (outputAt "file-out-absent"))) throughNothing
                    `andThen` assertEqual "file" "kept" contents
                    `andThen` assertEqual "created" False created
                ),
            runTestM "a directory output is created exclusively where nothing is" $ do
              made <- OP.encodeFS (outputAt "fresh") >>= createTreeDirectory
              there <- Dir.doesDirectoryExist (outputAt "fresh")
              pure (assertEqual "made" (Right ()) made `andThen` assertEqual "directory" True there),
            runTestM "a directory output is not created through a link to a directory, or through a link to a path that is not there" $ do
              throughDirectory <- OP.encodeFS (outputAt "unpack-out") >>= createTreeDirectory
              throughNothing <- OP.encodeFS (outputAt "buildenv-out") >>= createTreeDirectory
              left <- Dir.listDirectory elsewhere
              created <- Dir.doesPathExist absent
              pure
                ( assertEqual "link to a directory" (Left ("path '" <> T.pack (outputAt "unpack-out") <> "' already exists")) throughDirectory
                    `andThen` assertEqual "link to nothing" (Left ("creating directory '" <> T.pack (outputAt "buildenv-out") <> "': File exists")) throughNothing
                    `andThen` assertEqual "directory" ["kept"] left
                    `andThen` assertEqual "created" False created
                )
          ]

-- ---------------------------------------------------------------------------
-- Tests: profiles
-- ---------------------------------------------------------------------------

-- | An active element holding paths, at the default priority.
manifestElement :: [StorePath] -> Manifest.Element
manifestElement paths = Manifest.Element (Set.fromList paths) Active Manifest.defaultPriority Nothing

-- | A manifest of elements, each added under its name.
manifestOf :: [(Text, Manifest.Element)] -> Manifest.Manifest
manifestOf = foldl' (\manifest (name, element) -> Manifest.addElement name element manifest) Manifest.emptyManifest

-- | Whether a QuickCheck property holds, as a test's result.
propertyHolds :: (QC.Testable prop) => prop -> IO TestResult
propertyHolds prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | A link target: ASCII, both separators, and one character of each
-- UTF-8 length above one.
genLinkTarget :: QC.Gen Text
genLinkTarget = T.pack <$> QC.listOf (QC.elements ['a', '.', '/', '\\', '\x00E9', '\x2713', '\x1F600'])

-- | A manifest's elements: names, paths, activity, priority, and for
-- some a flake source with each kind of outputs.
genManifest :: QC.Gen Manifest.Manifest
genManifest = manifestOf <$> QC.resize 4 (QC.listOf ((,) <$> genElementName <*> genElement))
  where
    genElementName = genTextOf 1 "abc" >>= \first -> (first <>) <$> genTextOf 2 "xyz-1"
    genElement =
      Manifest.Element . Set.fromList
        <$> QC.resize 3 (QC.listOf (genFixturePath ""))
        <*> QC.elements [Active, Inactive]
        <*> QC.chooseInt (-10, 2000)
        <*> QC.oneof [pure Nothing, Just <$> genSource]
    genSource =
      Manifest.FlakeSource
        <$> QC.elements ["github:o/r", "path:/x"]
        <*> QC.elements ["github:o/r/0123abc", "path:/x?narHash=sha256-x"]
        <*> QC.elements ["packages.x86_64-linux.hello", "hello", "packages.x86_64-linux.default"]
        <*> QC.elements [Nothing, Just Proto.AllOutputs, Proto.namedOutputs (Set.fromList [Proto.OutputName "out", Proto.OutputName "dev"])]

-- | A manifest as version 1 or 2 held it: its elements in an array, which
-- names none of them, and under version 1 the older names of a flake's
-- references.
olderManifest :: Integer -> Manifest.Manifest -> Json
olderManifest version manifest = JsonObject (Map.fromList [("version", JsonInt version), ("elements", JsonArray elements)])
  where
    elements = case Manifest.manifestJson manifest of
      JsonObject members | Just (JsonObject byName) <- Map.lookup "elements" members -> map spelled (Map.elems byName)
      _ -> []
    spelled element = case element of
      JsonObject fields | version == 1 -> JsonObject (Map.mapKeys olderKey fields)
      _ -> element
    olderKey key = case key of
      "url" -> "uri"
      "originalUrl" -> "originalUri"
      _ -> key

-- | A profile's generations in order of number, distinct, each made at a
-- moment among a few, with a current generation that is one of them, one
-- that is not listed, or none, and a cutoff among those moments.
genDatedListing :: QC.Gen ([Gen.DatedGeneration], Maybe Gen.GenerationNumber, Gen.EpochSeconds)
genDatedListing = do
  gaps <- QC.resize 8 (QC.listOf (QC.chooseInt (1, 3)))
  let numbers = drop 1 (scanl (+) 0 gaps)
  times <- traverse (const (QC.chooseInt (0, 20))) numbers
  current <- QC.oneof [pure Nothing, Just <$> QC.elements (0 : numbers)]
  cutoff <- QC.chooseInt (0, 21)
  let entry n t = Gen.DatedGeneration (Gen.Generation (numbered n) (asciiPath ("profile-" <> show n <> "-link"))) (Gen.EpochSeconds (fromIntegral t))
      numbered = Gen.GenerationNumber . fromIntegral
  pure (zipWith entry numbers times, numbered <$> current, Gen.EpochSeconds (fromIntegral cutoff))

-- | The manifest: upstream's names, its version 3 bytes, the versions it
-- reads, and what selects its elements.
testProfileManifest :: IO [Bool]
testProfileManifest = do
  putStrLn "profile/manifest"
  let hello = profileFixture 'a' "hello-2.12.1"
      helloMan = profileFixture 'b' "hello-2.12.1-man"
      world = profileFixture 'c' "world-1.0"
      canonical = storePathToText defaultStoreDir
      helloWorld = manifestOf [("hello", manifestElement [hello]), ("world", manifestElement [world])]
      flake =
        Manifest.Element
          (Set.singleton hello)
          Active
          Manifest.defaultPriority
          (Just (Manifest.FlakeSource "github:o/r" "github:o/r/0123abc" "packages.x86_64-linux.hello" (Just Proto.AllOutputs)))
      names manifest = Map.keys (Manifest.manifestElements manifest)
      parsed text = Manifest.parseManifest (TE.encodeUtf8 text)
      selectedBy selector manifest = case Manifest.selectElements selector manifest of
        Manifest.Selection picked warnings -> (Set.toAscList picked, warnings)
      -- Nothing when a pattern does not compile, which no case expects.
      selected matchers manifest = (`selectedBy` manifest) . Manifest.SelectSome <$> NE.nonEmpty matchers
      regex = maybeToList . Manifest.regexMatcher
      removal args = fmap Cli.optCommand (Cli.parseArgs ("profile" : "remove" : args))
  sequence
    [ runTest "the name part of a derivation name ends at the first dash a non-letter follows, as upstream's DrvName reads one" $
        assertEqual
          "names"
          ["hello", "apache-httpd", "foo", "foo", "foo-", "", "foo-bar", "hello"]
          (map Manifest.drvNameName ["hello-2.12.1", "apache-httpd-2.0.48", "foo-.bar", "foo--bar", "foo-", "-1", "foo-bar", "hello"]),
      runTest "an element is identified by its paths' names, each once, in byte order, an empty one left out" $
        assertEqual "one name" "hello" (Manifest.elementIdentifier (manifestElement [hello, helloMan]))
          `andThen` assertEqual "two names" "hello, world" (Manifest.elementIdentifier (manifestElement [world, hello]))
          `andThen` assertEqual "an empty name" "hello" (Manifest.elementIdentifier (manifestElement [hello, profileFixture 'd' "-1"])),
      runTest "an element a flake made is identified by its reference, attribute and outputs" $
        assertEqual "every output" "github:o/r#packages.x86_64-linux.hello^*" (Manifest.elementIdentifier flake)
          `andThen` assertEqual
            "named outputs"
            "github:o/r#packages.x86_64-linux.hello^dev,out"
            (Manifest.elementIdentifier flake {Manifest.elementSource = (\source -> source {Manifest.sourceOutputs = Proto.namedOutputs (Set.fromList [Proto.OutputName "out", Proto.OutputName "dev"])}) <$> Manifest.elementSource flake}),
      runTest "a name already taken gets -1, -2 and on, as upstream's addElement names it" $
        assertEqual "names" ["hello", "hello-1", "hello-2"] (names (manifestOf (replicate 3 ("hello", manifestElement [hello])))),
      runTest "manifest.json is version 3 as nlohmann's dump writes it: members in name order, paths canonical" $
        assertEqual
          "bytes"
          ( TE.encodeUtf8
              ( "{\"elements\":{\"hello\":{\"active\":true,\"priority\":5,\"storePaths\":[\""
                  <> canonical hello
                  <> "\"]},\"world\":{\"active\":true,\"priority\":5,\"storePaths\":[\""
                  <> canonical world
                  <> "\"]}},\"version\":3}"
              )
          )
          (Manifest.renderManifest helloWorld)
          `andThen` assertEqual
            "a flake element"
            ( TE.encodeUtf8
                ( "{\"elements\":{\"hello\":{\"active\":true,\"attrPath\":\"packages.x86_64-linux.hello\",\"originalUrl\":\"github:o/r\",\"outputs\":[\"*\"],\"priority\":5,\"storePaths\":[\""
                    <> canonical hello
                    <> "\"],\"url\":\"github:o/r/0123abc\"}},\"version\":3}"
                )
            )
            (Manifest.renderManifest (manifestOf [("hello", flake)])),
      runTestM "a version 3 manifest reads back as itself" $
        propertyHolds $
          QC.forAll genManifest $ \manifest ->
            Manifest.parseManifest (Manifest.renderManifest manifest) QC.=== Right manifest,
      runTest "an element a flake made is named by its directory, else its attribute, else its repository, else the end of its path" $
        let named url attribute outputs = Manifest.elementName flake {Manifest.elementSource = Just (Manifest.FlakeSource url url attribute outputs)}
            byDefault url = named url "packages.x86_64-linux.default" Nothing
            only output = Proto.namedOutputs (Set.singleton (Proto.OutputName output))
         in assertEqual
              "a directory"
              (map Right ["sub", "a/b.c", "tool"])
              [byDefault "path:/w?dir=sub", named "github:o/tool?dir=a/b.c" "hello" Nothing, byDefault "github:o/tool?dir="]
              `andThen` assertEqual
                "an attribute"
                (map Right ["hello", "hello", "hello", "x86_64-linux", "defaultPackage", "ripgrep_14-x"])
                [ named "github:o/tool" "packages.x86_64-linux.hello" Nothing,
                  named "github:o/tool" "hello" (Just Proto.AllOutputs),
                  named "github:o/tool" "default.hello" (only "default.x"),
                  named "github:o/tool" "a.defaultPackage.x86_64-linux" Nothing,
                  named "github:o/tool" "defaultPackage" Nothing,
                  named "flake:nixpkgs" "legacyPackages.x86_64-linux.ripgrep_14-x" Nothing
                ]
              `andThen` assertEqual
                "a repository"
                (map Right ["tool", "tool", "tool", "tool", "tool", "tool"])
                [ byDefault "github:o/tool",
                  byDefault "github:o/tool/v1.2/x",
                  byDefault "gitlab:o/tool/main",
                  byDefault "sourcehut:~o/tool",
                  named "github:o/tool/main" "defaultPackage.x86_64-linux" Nothing,
                  named "github:o/tool" "packages.x86_64-linux.\"a.b\"" (only "out")
                ]
              `andThen` assertEqual
                "the end of a path"
                (map Right ["project", "tool", "tool", "tool", "main", "main", "x"])
                [ byDefault "path:/w/project",
                  byDefault "git+ssh://git@h/o/tool?ref=main",
                  byDefault "git+file:///w/tool",
                  byDefault "https://h/tool",
                  byDefault "github:o/tool.nix/main",
                  byDefault "sourcehut:~o/tool/main",
                  byDefault "github:o/tool.nix/feature%2Fx"
                ]
              `andThen` assertEqual
                "its identifier, where its URL names nothing"
                [ Right "flake:nixpkgs#packages.x86_64-linux.default",
                  Right "path:/w/my.app#packages.x86_64-linux.default^out",
                  Right "github:o/tool.nix#packages.x86_64-linux.default",
                  Right "https://h/#packages.x86_64-linux.default"
                ]
                [byDefault "flake:nixpkgs", named "path:/w/my.app" "packages.x86_64-linux.default" (only "out"), byDefault "github:o/tool.nix", byDefault "https://h/"]
              `andThen` assertEqual
                "a URL that cannot be read"
                (Left "'github:o/tool#a|b' is not a valid URL: leftover")
                (named "github:o/tool" "a|b" Nothing)
              `andThen` assertEqual
                "a directory that is not text"
                (Left "its name is not UTF-8")
                (byDefault "path:/w?dir=%FF"),
      -- What upstream's profile add wrote for a flake's package, and for one
      -- output of another.
      runTest "a manifest upstream wrote is written again as it was, and as versions 1 and 2 held it, its elements named as upstream named them" $
        let written =
              [ "{\"elements\":{\"hello\":{\"active\":true,\"attrPath\":\"packages.x86_64-linux.hello\",\"originalUrl\":\"path:/private/tmp/flake-cases/flakes/named\",\"outputs\":null,\"priority\":5,\"storePaths\":[\"/nix/store/fvchbymk0m4jvldpb9m5hy0bjy2lf30k-hello\"],\"url\":\"path:/private/tmp/flake-cases/flakes/named?lastModified=1700000000&narHash=sha256-rdtnjZI6wYyF/95Kfeu1SbdXXwzClvDgy0FIiUUNGGo%3D\"}},\"version\":3}",
                "{\"elements\":{\"two\":{\"active\":true,\"attrPath\":\"packages.x86_64-linux.two\",\"originalUrl\":\"path:/private/tmp/flake-cases/flakes/named\",\"outputs\":[\"dev\"],\"priority\":5,\"storePaths\":[\"/nix/store/hhx0bnlrc2n83lv29ql3775iska394mi-two-dev\"],\"url\":\"path:/private/tmp/flake-cases/flakes/named?lastModified=1700000000&narHash=sha256-rdtnjZI6wYyF/95Kfeu1SbdXXwzClvDgy0FIiUUNGGo%3D\"}},\"version\":3}"
              ]
            again manifest = map (fmap Manifest.renderManifest) (Right manifest : [Manifest.parseManifest (renderJson (olderManifest version manifest)) | version <- [1, 2]])
         in assertEqual "written" [Right (replicate 3 (Right bytes)) | bytes <- written] (map (fmap again . Manifest.parseManifest) written),
      runTestM "a version 1 or 2 manifest holds its elements in order, each under its own name" $
        propertyHolds $
          QC.forAll ((,) <$> QC.elements [1, 2] <*> genManifest) $ \(version, manifest) ->
            let elements = Map.elems (Manifest.manifestElements manifest)
             in fmap (\own -> Right (manifestOf (zip own elements))) (traverse Manifest.elementName elements)
                  QC.=== Right (Manifest.parseManifest (renderJson (olderManifest version manifest))),
      runTest "versions 1 and 2 are read, their elements named by their paths" $
        assertEqual
          "version 1"
          (Right (manifestOf [("hello", (manifestElement [hello]) {Manifest.elementPriority = 4})]))
          (parsed ("{\"version\":1,\"elements\":[{\"active\":true,\"priority\":4,\"storePaths\":[\"" <> canonical hello <> "\"],\"uri\":\"\"}]}"))
          `andThen` assertEqual
            "version 2, priority defaulted"
            (Right (manifestOf [("hello", manifestElement [hello]), ("hello-1", (manifestElement [helloMan]) {Manifest.elementActivity = Inactive})]))
            (parsed ("{\"version\":2,\"elements\":[{\"active\":true,\"storePaths\":[\"" <> canonical hello <> "\"]},{\"active\":false,\"storePaths\":[\"" <> canonical helloMan <> "\"]}]}"))
          `andThen` assertEqual
            "version 1's flake elements, under its names of their references"
            ( Right
                ( manifestOf
                    [ ("x", Manifest.Element Set.empty Active 7 (Just (Manifest.FlakeSource "flake:r" "github:o/r/0123abc" "packages.x" Nothing))),
                      ("x-1", Manifest.Element Set.empty Active Manifest.defaultPriority (Just (Manifest.FlakeSource "github:o/x" "github:o/x" "defaultPackage.x86_64-linux" Nothing)))
                    ]
                )
            )
            ( parsed
                "{\"version\":1,\"elements\":[\
                \{\"active\":true,\"priority\":7,\"storePaths\":[],\"originalUri\":\"flake:r\",\"uri\":\"github:o/r/0123abc\",\"attrPath\":\"packages.x\"},\
                \{\"active\":true,\"storePaths\":[],\"originalUri\":\"github:o/x\",\"uri\":\"github:o/x\",\"attrPath\":\"defaultPackage.x86_64-linux\",\"outputs\":null}]}"
            )
          `andThen` assertEqual
            "a flake element whose URL cannot be read"
            (Left (Manifest.MalformedElement "0" "'github:o/r#a|b' is not a valid URL: leftover"))
            (parsed "{\"version\":2,\"elements\":[{\"active\":true,\"storePaths\":[],\"originalUrl\":\"github:o/r\",\"url\":\"github:o/r\",\"attrPath\":\"a|b\"}]}"),
      runTest "a version other than 1 to 3, a missing one included, is refused in upstream's words" $
        assertEqual "4" (Left (Manifest.UnsupportedVersion 4)) (parsed "{\"version\":4,\"elements\":{}}")
          `andThen` assertEqual "missing" (Left (Manifest.UnsupportedVersion 0)) (parsed "{\"elements\":{}}")
          `andThen` assertEqual
            "words"
            "profile manifest \"p/manifest.json\" has unsupported version 4"
            (Manifest.manifestErrorText (asciiPath "p/manifest.json") (Manifest.UnsupportedVersion 4)),
      runTest "no elements is an empty profile, and an element must say whether it is active and hold store paths" $
        assertEqual "no elements" (Right Manifest.emptyManifest) (parsed "{\"version\":3}")
          `andThen` assertEqual "no active" (Left (Manifest.MalformedElement "a" "its active is not a Boolean")) (parsed "{\"version\":3,\"elements\":{\"a\":{\"storePaths\":[]}}}")
          `andThen` assertEqual
            "a path outside the store"
            (Left (Manifest.MalformedElement "a" "path '/elsewhere/x' is not in the Nix store"))
            (parsed "{\"version\":3,\"elements\":{\"a\":{\"active\":true,\"storePaths\":[\"/elsewhere/x\"]}}}"),
      runTest "the tree takes the active elements' paths, and the generation references every element's" $
        let manifest = manifestOf [("hello", manifestElement [hello]), ("world", (manifestElement [world]) {Manifest.elementActivity = Inactive, Manifest.elementPriority = 3})]
         in assertEqual "packages" [(hello, Manifest.defaultPriority)] (Manifest.manifestPackages manifest)
              `andThen` assertEqual "references" (Set.fromList [hello, world]) (Manifest.manifestReferences manifest),
      runTest "a name, a store path, a pattern matching the whole identifier ignoring case, or --all selects, as upstream's matchers do" $
        assertEqual "a name" (Just (["world"], [])) (selected [Manifest.MatchName "world"] helloWorld)
          `andThen` assertEqual "a store path" (Just (["hello"], [])) (selected [Manifest.MatchStorePath hello] helloWorld)
          `andThen` assertEqual "a pattern" (Just (["hello"], [])) (selected (regex "HEL+O") helloWorld)
          `andThen` assertEqual "--all" (["hello", "world"], []) (selectedBy Manifest.SelectAll helloWorld)
          `andThen` assertEqual
            "part of an identifier"
            (Just ([], ["Regex 'ell' does not match any packages in the profile.", "Package name 'nope' does not match any packages in the profile.", "Store path '" <> storePathBasename helloMan <> "' does not match any packages in the profile."]))
            (selected (regex "ell" ++ [Manifest.MatchName "nope", Manifest.MatchStorePath helloMan]) helloWorld)
          `andThen` assertEqual "a pattern that does not compile" [] (map Manifest.matcherTitle (regex "(")),
      runTest "an empty profile selects nothing, with upstream's warning" $
        assertEqual "empty" ([], ["There are no packages in the profile."]) (selectedBy Manifest.SelectAll Manifest.emptyManifest),
      runTest "profile remove refuses a line that selects nothing, and --all beside a selector, as usage errors" $
        assertEqual "nothing" (Left "profile remove: no packages specified") (removal [])
          `andThen` assertEqual "--all and a name" (Left "profile remove: --all cannot be used with package names or regular expressions") (removal ["--all", "hello"])
          `andThen` assertEqual "--all twice" (Left "profile remove: --all cannot be used with package names or regular expressions") (removal ["--all", "--all"])
          `andThen` assertEqual "--all" (Right (Cli.CmdProfileRemove Cli.DefaultProfile Cli.RemoveAll)) (removal ["--all"])
          `andThen` assertEqual
            "flags' selectors first, each in order"
            (Right (Cli.CmdProfileRemove Cli.DefaultProfile (Cli.RemoveSome (Cli.RemoveRegex "b" :| [Cli.RemoveRegex "c", Cli.RemoveNamed "a"]))))
            (removal ["a", "--regex", "b", "--regex", "c"]),
      runTest "profile list --json is indented on a terminal unless --pretty or --no-pretty says otherwise, the later winning" $
        let listing args = fmap Cli.optCommand (Cli.parseArgs ("profile" : "list" : args))
            listed format = Right (Cli.CmdProfileList Cli.DefaultProfile format)
         in assertEqual "default" (listed (Cli.ListJson Cli.IndentedOnTerminal)) (listing ["--json"])
              `andThen` assertEqual "--pretty" (listed (Cli.ListJson Cli.Indented)) (listing ["--no-pretty", "--json", "--pretty"])
              `andThen` assertEqual "--no-pretty" (listed (Cli.ListJson Cli.Compact)) (listing ["--pretty", "--no-pretty", "--json"])
              `andThen` assertEqual "without --json" (listed Cli.ListText) (listing ["--pretty"]),
      runTest "a conflict names the first element in name order holding either file as the existing one, and the last as the new one" $
        let other = profileFixture 'e' "other-1"
            storeDir = StoreDir "/s"
            manifest = manifestOf [("hello", manifestElement [hello]), ("other", manifestElement [other])]
            inStore path rest = asciiPath (storePathToFilePath storeDir path <> rest)
            fileA = inStore hello "/bin/x"
            fileB = inStore other "/bin/x"
            spelled = Set.singleton . T.pack . storePathToFilePath storeDir
            resolvedDir = StoreDir "/r"
            resolvedA = asciiPath (storePathToFilePath resolvedDir hello <> "/bin/x")
         in assertEqual
              "conflict"
              (Just (Manifest.Conflict (Manifest.ConflictSide fileA "hello" (spelled hello)) (Manifest.ConflictSide fileB "other" (spelled other)) 5))
              (Manifest.attributeConflict storeDir storeDir manifest fileA fileB 5)
              `andThen` assertEqual "neither held" Nothing (Manifest.attributeConflict storeDir storeDir manifest (asciiPath "/t/x") (asciiPath "/t/y") 5)
              `andThen` assertEqual
                "a file in a directory the tree expanded, under the store resolved through its links"
                (Just (Manifest.Conflict (Manifest.ConflictSide resolvedA "hello" (spelled hello)) (Manifest.ConflictSide fileB "other" (spelled other)) 5))
                (Manifest.attributeConflict storeDir resolvedDir manifest resolvedA fileB 5),
      runTest "an element's versions are its paths' version parts, each once, in byte order, an empty one an epsilon and none the empty-set sign" $
        let bare = profileFixture 'g' "tool"
         in assertEqual "two" "2.12.1, 2.12.1-man" (Manifest.elementVersions (manifestElement [helloMan, hello]))
              `andThen` assertEqual "each once" "2.12.1" (Manifest.elementVersions (manifestElement [hello, profileFixture 'h' "hello-2.12.1"]))
              `andThen` assertEqual "an empty version" "\x03B5" (Manifest.elementVersions (manifestElement [bare]))
              `andThen` assertEqual "after every other" "2.12.1, \x03B5" (Manifest.elementVersions (manifestElement [bare, hello]))
              `andThen` assertEqual "no paths" "\x2205" (Manifest.elementVersions (manifestElement [])),
      runTest "a history line names each element added, removed or at other versions, in name order, by its earlier identifier, as upstream's does" $
        let helloTwo = profileFixture 'f' "hello-2.0"
            bare = profileFixture 'g' "tool"
            renamed = profileFixture 'i' "renamed-3"
            earlier = manifestOf [("hello", manifestElement [hello]), ("tool", manifestElement [bare]), ("world", manifestElement [world]), ("x", manifestElement [helloTwo])]
            later = manifestOf [("hello", manifestElement [helloTwo, helloMan]), ("tool", manifestElement [bare]), ("x", manifestElement [renamed]), ("zeta", manifestElement [bare])]
         in assertEqual
              "lines"
              ["hello: 2.12.1 -> 2.0, 2.12.1-man", "world: 1.0 -> \x2205", "hello: 2.0 -> 3", "tool: \x2205 -> \x03B5"]
              (map Manifest.changeLine (Manifest.manifestChanges earlier later))
              `andThen` assertEqual "no changes" [] (Manifest.manifestChanges earlier earlier),
      runTestM "a manifest has no changes from itself, and from or to an empty one each element is added or removed, in name order" $
        propertyHolds $
          QC.forAll genManifest $ \manifest ->
            let elements = Map.elems (Manifest.manifestElements manifest)
                described element = (Manifest.elementIdentifier element, Manifest.elementVersions element)
             in Manifest.manifestChanges manifest manifest QC.=== []
                  QC..&&. Manifest.manifestChanges Manifest.emptyManifest manifest QC.=== map (uncurry Manifest.ElementAdded . described) elements
                  QC..&&. Manifest.manifestChanges manifest Manifest.emptyManifest QC.=== map (uncurry Manifest.ElementRemoved . described) elements
    ]

-- | Generations and where profiles are: names, numbering, the location
-- from the environment, and a generation's NAR.
testProfileGenerations :: IO [Bool]
testProfileGenerations = do
  putStrLn "profile/generations"
  base <- Dir.getTemporaryDirectory >>= OP.encodeFS
  let profileName = asciiPath "profile"
      profile = base OP.</> profileName
      number = Gen.GenerationNumber
      at = (base OP.</>) . asciiPath
      home = at "home"
      environment stateHome = Gen.ProfileEnvironment stateHome home
      generation n = Gen.Generation (number n) (at ("profile-" <> show n <> "-link"))
      target = at "store-path"
  sequence
    [ runTestM "a generation's name reads back as its number" $
        propertyHolds $
          QC.forAll (QC.arbitrary :: QC.Gen Word64) $ \n ->
            Gen.parseGenerationName profileName (OP.takeFileName (Gen.generationName profile (number n))) QC.=== Just (number n),
      runTest "a name is the profile's, a dash, and a number before the first -link, as upstream's parseName reads one" $
        assertEqual
          "names"
          [Just (number 3), Just (number 3), Just (number 3), Just (number 3), Nothing, Nothing, Nothing, Nothing, Nothing, Nothing]
          ( map
              (Gen.parseGenerationName profileName . asciiPath)
              ["profile-3-link", "profile-3-link.tmp", "profile-+3-link", "profile-03-link", "profile--3-link", "profile-3", "profile-x-link", "profiles-3-link", "profile-18446744073709551616-link", "profile--link"]
          ),
      runTest "a profile's generations are the names of its directory it parses, in order of number" $
        assertEqual
          "generations"
          [generation 1, generation 2, generation 10]
          (Gen.generationsIn profile (map asciiPath ["profile-10-link", "profile", "profile.lock", "profile-2-link", "other-1-link", "profile-1-link"])),
      runTest "the next generation is one past the newest, or the newest when it already names the path" $
        assertEqual "first" (Gen.NewGeneration (number 1)) (Gen.nextGeneration Nothing target)
          `andThen` assertEqual "the same path" (Gen.ReuseGeneration (generation 3)) (Gen.nextGeneration (Just (generation 3, target)) target)
          `andThen` assertEqual "another path" (Gen.NewGeneration (number 4)) (Gen.nextGeneration (Just (generation 3, at "other")) target),
      runTest "the state directory is NIX_STATE_HOME's, else XDG_STATE_HOME's nix, else the home's .local/state/nix, and on Windows Local AppData's nix\\state" $
        assertEqual "NIX_STATE_HOME" (at "s") (Gen.stateDirectory (environment (Gen.NixStateHome (at "s"))))
          `andThen` assertEqual "XDG_STATE_HOME" (at "x" OP.</> asciiPath "nix") (Gen.stateDirectory (environment (Gen.XdgStateHome (Just (at "x")))))
          `andThen` assertEqual "the home" (home OP.</> asciiPath ".local" OP.</> asciiPath "state" OP.</> asciiPath "nix") (Gen.stateDirectory (environment (Gen.XdgStateHome Nothing)))
          `andThen` assertEqual "Local AppData" (at "l" OP.</> asciiPath "nix" OP.</> asciiPath "state") (Gen.stateDirectory (environment (Gen.LocalAppDataHome (at "l")))),
      runTest "the user's home is found only for a state directory under it" $
        let noHome = Nothing
         in assertEqual "NIX_STATE_HOME" (Just (at "s")) (Gen.stateDirectoryFrom noHome (Gen.NixStateHome (at "s")))
              `andThen` assertEqual "XDG_STATE_HOME" (Just (at "x" OP.</> asciiPath "nix")) (Gen.stateDirectoryFrom noHome (Gen.XdgStateHome (Just (at "x"))))
              `andThen` assertEqual "Local AppData" (Just (at "l" OP.</> asciiPath "nix" OP.</> asciiPath "state")) (Gen.stateDirectoryFrom noHome (Gen.LocalAppDataHome (at "l")))
              `andThen` assertEqual "the home, not found" Nothing (Gen.stateDirectoryFrom noHome (Gen.XdgStateHome Nothing))
              `andThen` assertEqual "the home, found" (Just (home OP.</> asciiPath ".local" OP.</> asciiPath "state" OP.</> asciiPath "nix")) (Gen.stateDirectoryFrom (Just home) (Gen.XdgStateHome Nothing)),
      runTest "profiles are in the state directory's profiles, the default one profile, linked from ~/.nix-profile or with XDG directories <state>/profile" $
        let env = environment (Gen.NixStateHome (at "s"))
         in assertEqual "profiles" (at "s" OP.</> asciiPath "profiles") (Gen.profilesDirectory env)
              `andThen` assertEqual "default" (at "s" OP.</> asciiPath "profiles" OP.</> asciiPath "profile") (Gen.defaultProfilePath env)
              `andThen` assertEqual "home link" (home OP.</> asciiPath ".nix-profile") (Gen.profileLinkPath Gen.HomeProfileLink env)
              `andThen` assertEqual "state link" (at "s" OP.</> asciiPath "profile") (Gen.profileLinkPath Gen.StateProfileLink env),
      runTest "a path is made absolute and collapsed without reading a link, as upstream's absPath makes one" $
        assertEqual "relative" (at "d") (Gen.absolutePath base (asciiPath "c" OP.</> asciiPath ".." OP.</> asciiPath "d"))
          `andThen` assertEqual "a dot" (at "c") (Gen.absolutePath base (asciiPath "." OP.</> asciiPath "c"))
          `andThen` assertEqual "absolute" (at "x") (Gen.absolutePath (at "elsewhere") (at "x" OP.</> asciiPath "y" OP.</> asciiPath ".."))
          -- Windows' temporary directory ends in a separator, which
          -- takeDirectory alone would drop instead of the last component.
          `andThen` assertEqual "up" (OP.takeDirectory (OP.dropTrailingPathSeparator base)) (Gen.absolutePath base (asciiPath "..")),
      -- A search path entry that is a file URL, looked for as a path, has
      -- a drive inside it on Windows.  POSIX has no drives, so there the
      -- same spellings are names whatever the change.
      runTest "a component spelled like a drive after a path's root is a name, as upstream's canonPath keeps a drive only at the start" $
        if SI.os == "mingw32"
          then
            assertEqual "relative" (asciiPath "C:\\cwd\\file:\\localhost\\C:\\Users\\t.tar.gz") (Gen.absolutePath (asciiPath "C:\\cwd") (asciiPath "file://localhost/C:/Users/t.tar.gz"))
              `andThen` assertEqual "absolute" (asciiPath "D:\\x\\C:\\y") (Gen.absolutePath (asciiPath "C:\\cwd") (asciiPath "D:\\x\\C:\\y"))
              `andThen` assertEqual "left by .." (asciiPath "D:\\x") (Gen.absolutePath (asciiPath "C:\\cwd") (asciiPath "D:\\x\\C:\\.."))
              `andThen` assertEqual "rooted with no drive" (asciiPath "/nix\\store\\short") (Gen.absolutePath (asciiPath "C:\\cwd") (asciiPath "/nix/store/short"))
              `andThen` assertEqual "rooted, left by .." (asciiPath "\\") (Gen.absolutePath (asciiPath "C:\\cwd") (asciiPath "\\nix\\..\\.."))
          else
            assertEqual "relative" (asciiPath "/cwd/file:/localhost/C:/Users/t.tar.gz") (Gen.absolutePath (asciiPath "/cwd") (asciiPath "file://localhost/C:/Users/t.tar.gz"))
              `andThen` assertEqual "absolute" (asciiPath "/x/C:/y") (Gen.absolutePath (asciiPath "/cwd") (asciiPath "/x/C:/y"))
              `andThen` assertEqual "left by .." (asciiPath "/x") (Gen.absolutePath (asciiPath "/cwd") (asciiPath "/x/C:/.."))
              `andThen` assertEqual "rooted" (asciiPath "/nix/store/short") (Gen.absolutePath (asciiPath "/cwd") (asciiPath "/nix/store/short"))
              `andThen` assertEqual "rooted, left by .." (asciiPath "/") (Gen.absolutePath (asciiPath "/cwd") (asciiPath "/nix/../..")),
      runTest "a generation's NAR is its tree and manifest.json, each link's target as the NAR spells it" $
        let tree =
              Map.fromList
                [ (asciiPath "bin", Directory (Map.fromList [(asciiPath "hello", Link (asciiPath "/s/a/bin/hello") 5)])),
                  (asciiPath "share", Link (asciiPath "/s/b/share") 5)
                ]
            expected =
              NAR.NarDirectory
                [ ("bin", NAR.NarDirectory [("hello", NAR.NarSymlink "/s/a/bin/hello")]),
                  ("manifest.json", NAR.NarRegular False "{}"),
                  ("share", NAR.NarSymlink "/s/b/share")
                ]
         in assertEqual "NAR" (Right (NAR.serialise expected)) (NAR.serialise <$> Gen.generationNar TargetBytes tree "{}"),
      runTest "on Windows a link target's backslashes are written as slashes, as nova-cache's serialiser writes one, and elsewhere its bytes are kept" $
        let windowsTree = Map.fromList [(asciiPath "bin", Link (asciiPath "C:\\nix\\store\\a\\bin") 5)]
            windowsNar = NAR.NarDirectory [("bin", NAR.NarSymlink "C:/nix/store/a/bin"), ("manifest.json", NAR.NarRegular False "{}")]
         in assertEqual "slashed" "C:/nix/store/a/bin" (narLinkTarget SlashedTargets "C:\\nix\\store\\a\\bin")
              `andThen` assertEqual "bytes" "a\\b" (narLinkTarget TargetBytes "a\\b")
              `andThen` assertEqual "a Windows generation" (Right (NAR.serialise windowsNar)) (NAR.serialise <$> Gen.generationNar SlashedTargets windowsTree "{}")
              `andThen` assertEqual "this host" (if SI.os == "mingw32" then SlashedTargets else TargetBytes) hostNarTargets,
      runTestM "a Windows link target differs from its UTF-8 only by a slash for each backslash, and writing it twice changes nothing" $
        propertyHolds $
          QC.forAll genLinkTarget $ \written ->
            let slashed = narLinkTarget SlashedTargets (TE.encodeUtf8 written)
             in TE.decodeUtf8' slashed QC.=== Right (T.replace "\\" "/" written)
                  QC..&&. narLinkTarget SlashedTargets slashed QC.=== slashed
                  QC..&&. narLinkTarget TargetBytes (TE.encodeUtf8 written) QC.=== TE.encodeUtf8 written,
      runTest "profile history, rollback and wipe-history take their flags, every --to kept in order and the last --older-than" $
        let parsed args = fmap Cli.optCommand (Cli.parseArgs ("profile" : args))
         in assertEqual "history" (Right (Cli.CmdProfileHistory (Cli.ProfileAt "p"))) (parsed ["history", "--profile", "p"])
              `andThen` assertEqual "rollback" (Right (Cli.CmdProfileRollback Cli.DefaultProfile [] Gen.MakeChanges)) (parsed ["rollback"])
              `andThen` assertEqual "every --to, and --dry-run" (Right (Cli.CmdProfileRollback Cli.DefaultProfile ["2", "3"] Gen.DryRun)) (parsed ["rollback", "--to", "2", "--dry-run", "--to", "3"])
              `andThen` assertEqual "the last --older-than" (Right (Cli.CmdProfileWipeHistory Cli.DefaultProfile (Just "14d") Gen.MakeChanges)) (parsed ["wipe-history", "--older-than", "x", "--older-than", "14d"])
              `andThen` assertEqual "the other's flag" (Left "unknown profile rollback argument: --older-than") (parsed ["rollback", "--older-than", "1d"])
              `andThen` assertEqual "history changes nothing to dry-run" (Left "unknown profile history argument: --dry-run") (parsed ["history", "--dry-run"])
              `andThen` assertEqual "--to with no value" (Left "--to requires a value") (parsed ["rollback", "--to"]),
      runTest "the current generation is the one the profile's link names by its bare name, and none for another target or no link, as upstream reads it" $
        assertEqual "bare" (Just (number 3)) (Gen.currentGeneration profile (Just (asciiPath "profile-3-link")))
          `andThen` assertEqual "the -link quirk" (Just (number 3)) (Gen.currentGeneration profile (Just (asciiPath "profile-3-link.tmp")))
          `andThen` assertEqual "absolute" Nothing (Gen.currentGeneration profile (Just (Gen.generationName profile (number 3))))
          `andThen` assertEqual "another profile's" Nothing (Gen.currentGeneration profile (Just (asciiPath "other-3-link")))
          `andThen` assertEqual "no link" Nothing (Gen.currentGeneration profile Nothing),
      runTest "a rollback switches to the newest generation below the current one, or the one --to names, and is refused in upstream's terms otherwise" $
        let listed = map generation [1, 2, 3, 5]
            plan wanted current = Gen.rollbackPlan wanted (number <$> current) listed
            twoNames = Gen.generationsIn profile (map asciiPath ["profile-3-link.tmp", "profile-3-link"])
         in assertEqual "below 5" (Right (generation 3)) (plan Gen.PreviousGeneration (Just 5))
              `andThen` assertEqual "below an unlisted 4" (Right (generation 3)) (plan Gen.PreviousGeneration (Just 4))
              `andThen` assertEqual "below the oldest" (Left (Gen.NoOlderGeneration (Just (number 1)))) (plan Gen.PreviousGeneration (Just 1))
              `andThen` assertEqual "no current generation" (Left (Gen.NoOlderGeneration Nothing)) (plan Gen.PreviousGeneration Nothing)
              `andThen` assertEqual "--to 2" (Right (generation 2)) (plan (Gen.GenerationAt (number 2)) (Just 5))
              `andThen` assertEqual "--to the current one" (Right (generation 5)) (plan (Gen.GenerationAt (number 5)) (Just 5))
              `andThen` assertEqual "--to an unlisted 4" (Left (Gen.NoSuchGeneration (number 4))) (plan (Gen.GenerationAt (number 4)) (Just 5))
              `andThen` assertEqual "of two names for one number, the later" (Right (Gen.Generation (number 3) (at "profile-3-link.tmp"))) (Gen.rollbackPlan (Gen.GenerationAt (number 3)) Nothing twoNames),
      runTestM "a rollback picks a listed generation below the current one with none between them, or one of the number asked for, and is refused only when there is none" $
        propertyHolds $
          QC.forAll genDatedListing $ \(listing, current, _) ->
            let listed = map Gen.datedGeneration listing
                numbers = map Gen.generationNumber listed
                between low high n = low < n && n < high
                previous = case (Gen.rollbackPlan Gen.PreviousGeneration current listed, current) of
                  (Right chosen, Just now) ->
                    let n = Gen.generationNumber chosen
                     in QC.counterexample "the generation before" (chosen `elem` listed && n < now && not (any (between n now) numbers))
                  (Left (Gen.NoOlderGeneration refused), _) -> QC.counterexample "refused" (refused == current && maybe True (\now -> all (>= now) numbers) current)
                  (other, _) -> QC.counterexample (show other) False
                asked = QC.conjoin [QC.counterexample (show n) (either (const (n `notElem` numbers)) ((== n) . Gen.generationNumber) (Gen.rollbackPlan (Gen.GenerationAt n) current listed)) | n <- map number [0 .. 30]]
             in previous QC..&&. asked,
      runTest "--to reads an unsigned number with an optional binary unit, refused in upstream's words otherwise" $
        assertEqual
          "values"
          [Right 3, Right 3, Right 2048, Right 1048576, Right 0, Left "'-1' is not an integer", Left "invalid unit specifier 'X'", Left "'1.5' is not an integer", Left "'' is not an integer", Left "'' is not an integer", Left "'18446744073709551616' is not an integer", Left "' 3' is not an integer"]
          (map (fmap (\(Gen.GenerationNumber n) -> n) . Gen.readGenerationNumber) ["3", "+3", "2k", "1M", "16777216T", "-1", "5x", "1.5K", "", "K", "18446744073709551616", " 3"]),
      runTest "--older-than reads a number of days from 1 followed by d, refused in upstream's two messages otherwise" $
        let unsuffixed spec = Left ("invalid number of days specifier '" <> spec <> "', expected something like '14d'")
            unread spec = Left ("invalid number of days specifier '" <> spec <> "'")
         in assertEqual
              "values"
              [Right (Gen.Days 14), Right (Gen.Days 3), Right (Gen.Days maxBound), unsuffixed "14", unsuffixed "", unsuffixed "14D", unread "d", unread "0d", unread "-1d", unread "1.5d", unread "2147483648d", unread " 1d"]
              (map Gen.parseOlderThan ["14d", "+3d", "2147483647d", "14", "", "14D", "d", "0d", "-1d", "1.5d", "2147483648d", " 1d"]),
      runTest "the cutoff is that many days of 86400 seconds before now, with no overflow at the largest count" $
        assertEqual "two days" (Gen.EpochSeconds (1000000 - 2 * 86400)) (Gen.cutoffBefore (Gen.EpochSeconds 1000000) (Gen.Days 2))
          `andThen` assertEqual "the largest" (Gen.EpochSeconds (negate (fromIntegral (maxBound :: Int32) * 86400))) (Gen.cutoffBefore (Gen.EpochSeconds 0) (Gen.Days maxBound)),
      runTest "a generation's date is its day in UTC" $
        assertEqual
          "dates"
          ["1970-01-01", "1970-01-01", "1970-01-02", "2020-04-10", "1969-12-31"]
          (map (Gen.generationDate . Gen.EpochSeconds) [0, 86399, 86400, 1586520000, -1]),
      runTest "wiping the history deletes every generation but the current one, in order of number, and all of them when none is current" $
        let listed = [dated 1 0, dated 2 0, dated 3 0]
         in assertEqual "current 2" (map Gen.RemoveGeneration [number 1, number 3]) (Gen.wipePlan Gen.WipeEveryOld (Just (number 2)) listed)
              `andThen` assertEqual "none current" (map (Gen.RemoveGeneration . number) [1, 2, 3]) (Gen.wipePlan Gen.WipeEveryOld Nothing listed)
              `andThen` assertEqual "an unlisted current one" (map (Gen.RemoveGeneration . number) [1, 2, 3]) (Gen.wipePlan Gen.WipeEveryOld (Just (number 9)) listed),
      runTest "under a cutoff the newest generation made before it stays, those before it go newest first, and one made after it stays with a warning" $
        let listed = [dated 1 100, dated 2 200, dated 3 300, dated 4 400]
            older cutoff current = Gen.wipePlan (Gen.WipeOlderThan (Gen.EpochSeconds cutoff)) (number <$> current) listed
         in assertEqual "the newest before 250 is 2" [Gen.RemoveGeneration (number 1)] (older 250 (Just 4))
              `andThen` assertEqual "the current one stays" [] (older 250 (Just 1))
              `andThen` assertEqual "none before the cutoff" [] (older 50 (Just 4))
              `andThen` assertEqual "every one before it, the newest kept" (map (Gen.RemoveGeneration . number) [3, 2, 1]) (older 1000 (Just 4))
              `andThen` assertEqual "a generation as old as the cutoff is not before it" [Gen.RemoveGeneration (number 1)] (older 300 (Just 4))
              `andThen` assertEqual
                "one made after the cutoff, below one made before it"
                [Gen.KeepNewerGeneration (number 1)]
                (Gen.wipePlan (Gen.WipeOlderThan (Gen.EpochSeconds 250)) (Just (number 3)) [dated 1 500, dated 2 200, dated 3 300]),
      runTestM "wiping the history never deletes the current generation; under a cutoff it deletes exactly the ones made before it below the newest of those, and warns of the others below it" $
        propertyHolds . QC.checkCoverage $
          QC.forAll genDatedListing $ \(listing, current, cutoff) ->
            let numbers = map (Gen.generationNumber . Gen.datedGeneration) listing
                everyOld = Gen.wipePlan Gen.WipeEveryOld current listing
                steps = Gen.wipePlan (Gen.WipeOlderThan cutoff) current listing
                removed = [n | Gen.RemoveGeneration n <- steps]
                warned = [n | Gen.KeepNewerGeneration n <- steps]
                madeBefore entry = Gen.datedTime entry < cutoff
                newestBefore = listToMaybe (reverse [Gen.generationNumber (Gen.datedGeneration entry) | entry <- listing, madeBefore entry])
                below = [entry | Just newest <- [newestBefore], entry <- reverse listing, Gen.generationNumber (Gen.datedGeneration entry) < newest]
                numberOf = Gen.generationNumber . Gen.datedGeneration
             in QC.cover 20 (not (null removed)) "some generation is deleted"
                  $ QC.cover 5 (not (null warned)) "a generation is kept with a warning"
                  $ QC.cover 5 (any ((== current) . Just . numberOf) (filter madeBefore below)) "the current generation is below the newest made before the cutoff"
                  $ QC.counterexample "every old one" (everyOld == [Gen.RemoveGeneration n | n <- numbers, Just n /= current])
                    QC..&&. QC.counterexample "the current one" (all ((/= current) . Just) removed)
                    QC..&&. QC.counterexample "deleted" (removed == [numberOf entry | entry <- below, madeBefore entry, Just (numberOf entry) /= current])
                    QC..&&. QC.counterexample "warned" (warned == [numberOf entry | entry <- below, not (madeBefore entry)])
    ]
  where
    dated n seconds = Gen.DatedGeneration (Gen.Generation (Gen.GenerationNumber n) (asciiPath ("profile-" <> show n <> "-link"))) (Gen.EpochSeconds seconds)

-- | A profile changed through the library against a store on disk: the
-- default profile's directory and link made, generations made and
-- switched to and rooted, an add that finds the profile changed started
-- again, and a profile of another store, or one only nix-env's manifest
-- describes, refused.
testProfileUpdateIO :: IO [Bool]
testProfileUpdateIO = do
  putStrLn "profile/update"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-profile-update"
  if not canLink
    then [] <$ putStrLn "  SKIP  a profile's links need symlink privilege (Windows needs Developer Mode or elevation)"
    else bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $ do
      rootPath <- OP.encodeFS root
      store <- openStore testLogger (StoreDir (root </> "store"))
      let storeDir = stDir store
          stage name = root </> "stage" </> name
          hello = profileFixture 'a' "hello-1.0"
          world = profileFixture 'b' "world-1.0"
          writeStaged path bytes = createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
          env = Gen.ProfileEnvironment (Gen.NixStateHome (rootPath OP.</> asciiPath "state")) (rootPath OP.</> asciiPath "home")
          adding name path manifest = pure (Gen.Changed (Manifest.addElement name (manifestElement [path]) manifest))
          names = fmap (Map.keys . Manifest.manifestElements)
      writeStaged (stage "hello" </> "bin" </> "hello") "hello"
      writeStaged (stage "world" </> "bin" </> "world") "world"
      addToStore store (stage "hello") hello Nothing []
      addToStore store (stage "world") world Nothing []
      closeStore store
      createDirectoryIfMissing True (root </> "home")
      defaulted <- Gen.resolveDefaultProfile Gen.HomeProfileLink env
      firstChanged <- newIORef True
      let osLinkIfThere path = either (\(_ :: IOException) -> Nothing) Just <$> try (OsDir.getSymbolicLinkTarget path)
          profile = Gen.defaultProfilePath env
          otherProfile = rootPath OP.</> asciiPath "other" OP.</> asciiPath "profile"
          nixEnvProfile = rootPath OP.</> asciiPath "nix-env-profile"
          sourceNar = fromRight (NAR.NarDirectory []) (Gen.generationNar hostNarTargets Map.empty "{}")
          generations = fmap (map (\(Gen.Generation (Gen.GenerationNumber n) _) -> n))
      linkTarget <- osLinkIfThere (rootPath OP.</> asciiPath "home" OP.</> asciiPath ".nix-profile")
      (added, restarted, reused, firstManifest, lastManifest, sourceAdds, sourceRefs) <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops -> do
        let -- The first add the store is asked for runs another change of
            -- the profile to completion before it answers, as a command
            -- running beside this one would.
            interrupted =
              ops
                { soAddSourceTree = \name refs entry -> do
                    first <- atomicModifyIORef' firstChanged (False,)
                    when first (void (Gen.updateProfile testLogger ops storeDir profile (adding "world" world)))
                    soAddSourceTree ops name refs entry
                }
        added <- Gen.updateProfile testLogger ops storeDir profile (adding "hello" hello)
        restarted <- Gen.updateProfile testLogger interrupted storeDir profile (adding "again" hello)
        -- The same manifest again, under a spelling of the store directory
        -- that collapses to the store's own.  A spelling through a link is
        -- another store to the database, which keys rows by the spelling
        -- ('Nix.Store.Handle.canonicalStoreDir').
        reused <- Gen.updateProfile testLogger ops (StoreDir (unStoreDir storeDir </> ".")) profile (pure . Gen.Changed)
        firstManifest <- Gen.readManifest (Gen.generationName profile (Gen.GenerationNumber 1))
        lastManifest <- Gen.readManifest profile
        sourceAdds <- replicateM 2 (soAddSourceTree ops Gen.generationStoreName (Set.fromList [hello, world]) sourceNar)
        sourceRefs <- either (pure . Left . srMessage) (sqReferences (soQueries ops)) (fromMaybe (Left (untracedRefusal "no add")) (listToMaybe sourceAdds))
        pure (added, restarted, reused, firstManifest, lastManifest, sourceAdds, sourceRefs)
      -- A profile of its own with two generations, whose records the store
      -- loses before each of a rollback, an add that uses the newest
      -- generation again and a wipe, the first and the last also as a dry
      -- run.
      createDirectoryIfMissing True (root </> "rooted")
      let rootedProfile = rootPath OP.</> asciiPath "rooted" OP.</> asciiPath "profile"
          firstTwo = map Gen.GenerationNumber [1, 2]
          recordOf number = autoRootsDir storeDir </> maybe "no-bytes" indirectRootRecordName (hostPathBytes (Gen.absolutePath rootPath (Gen.generationName rootedProfile number)))
          -- What a change answers once the records are lost, and which of
          -- the generations have one again.
          withRecordsLost :: IO a -> IO (a, [Gen.GenerationNumber])
          withRecordsLost change = do
            mapM_ (Dir.removePathForcibly . recordOf) firstTwo
            changed <- change
            (,) changed <$> filterM (Dir.doesFileExist . recordOf) firstTwo
      (dryRolled, rolledBack, usedAgain) <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops -> do
        let changing = Gen.updateProfile testLogger ops storeDir rootedProfile
            rollingBack = withRecordsLost . Gen.switchGeneration testLogger ops rootedProfile Gen.PreviousGeneration
        mapM_ changing [adding "hello" hello, adding "world" world]
        (,,) <$> rollingBack Gen.DryRun <*> rollingBack Gen.MakeChanges <*> withRecordsLost (changing (adding "world" world))
      (dryWiped, wipedOld) <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops -> do
        let wiping = withRecordsLost . Gen.wipeHistory testLogger ops rootedProfile Gen.WipeEveryOld
        (,) <$> wiping Gen.DryRun <*> wiping Gen.MakeChanges
      -- Two stores that cannot be opened, the directory of one being in a
      -- file and the database of the other no database, each asked to root
      -- the generations of a profile of its own.
      BS.writeFile (root </> "no-directory") ""
      createDirectoryIfMissing True (root </> "no-database" </> metaDirName)
      BS.writeFile (root </> "no-database" </> metaDirName </> dbFileName) "not a database"
      unrooted <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops ->
        for [("unrooted-directory", "no-directory" </> "store"), ("unrooted-database", "no-database")] $ \(name, unopenable) -> do
          createDirectoryIfMissing True (root </> name)
          warned <- newIORef []
          let unrootedProfile = rootPath OP.</> asciiPath name OP.</> asciiPath "profile"
              warningLogger = plainLogger (\_ message -> modifyIORef' warned (message :)) (const (pure ()))
              standing = (,) <$> osLinkIfThere unrootedProfile <*> (generations <$> Gen.listGenerations unrootedProfile)
          mapM_ (Gen.updateProfile testLogger ops storeDir unrootedProfile) [adding "hello" hello, adding "world" world]
          withLocalStore testLogger (defaultBuildConfig (StoreDir (root </> unopenable))) $ \unopened -> do
            let unrooting = ops {soRootLinks = soRootLinks unopened}
            refusedAdd <- Gen.updateProfile testLogger unrooting storeDir unrootedProfile (adding "again" hello)
            afterAdd <- standing
            rolled <- Gen.switchGeneration warningLogger unrooting unrootedProfile Gen.PreviousGeneration Gen.MakeChanges
            afterRollback <- standing
            wipedUnrooted <- Gen.wipeHistory warningLogger unrooting unrootedProfile Gen.WipeEveryOld Gen.MakeChanges
            afterWipe <- standing
            warnings <- filter ("could not be registered as garbage collector roots" `BS.isInfixOf`) <$> readIORef warned
            pure (refusedAdd, [rolled, wipedUnrooted], [afterAdd, afterRollback, afterWipe], length warnings)
      createDirectoryIfMissing True (root </> "other")
      refusedOther <- withLocalStore testLogger (defaultBuildConfig (StoreDir (root </> "other-store"))) $ \otherOps -> do
        made <- Gen.updateProfile testLogger otherOps (StoreDir (root </> "other-store")) otherProfile (\_ -> pure (Gen.Changed Manifest.emptyManifest))
        withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops -> (,) made <$> Gen.updateProfile testLogger ops storeDir otherProfile (adding "hello" hello)
      missingDirectory <- withLocalStore testLogger (defaultBuildConfig storeDir) $ \ops ->
        Gen.updateProfile testLogger ops storeDir (rootPath OP.</> asciiPath "missing" OP.</> asciiPath "profile") (\_ -> pure (Gen.Changed Manifest.emptyManifest))
      createDirectoryIfMissing True (root </> "nix-env-tree")
      BS.writeFile (root </> "nix-env-tree" </> "manifest.nix") "[ ]"
      Dir.createDirectoryLink (root </> "nix-env-tree") (root </> "nix-env-profile")
      nixEnv <- Gen.readManifest nixEnvProfile
      Dir.createDirectoryLink (root </> "store") (root </> "store-link")
      throughLink <- Gen.checkProfileStore (StoreDir (root </> "store-link")) profile
      elsewhere <- Gen.checkProfileStore (StoreDir (root </> "other-store")) profile
      -- A store opened through a linked directory: the tree links a
      -- directory it expands at its resolved spelling and everything else
      -- at the store's, so a conflict's files are under both.
      createDirectoryIfMissing True (root </> "real")
      Dir.createDirectoryLink (root </> "real") (root </> "via")
      viaStore <- openStore testLogger (StoreDir (root </> "via" </> "store"))
      let viaDir = stDir viaStore
          alpha = profileFixture 'c' "alpha-1.0"
          beta = profileFixture 'd' "beta-1.0"
          viaProfile = rootPath OP.</> asciiPath "via-profiles" OP.</> asciiPath "profile"
      writeStaged (stage "alpha" </> "bin" </> "hello") "alpha"
      writeStaged (stage "alpha" </> "bin" </> "a") "a"
      writeStaged (stage "beta" </> "bin" </> "hello") "beta"
      addToStore viaStore (stage "alpha") alpha Nothing []
      addToStore viaStore (stage "beta") beta Nothing []
      closeStore viaStore
      createDirectoryIfMissing True (root </> "via-profiles")
      (viaAdded, viaAgain, viaConflict) <- withLocalStore testLogger (defaultBuildConfig viaDir) $ \ops -> do
        viaAdded <- Gen.updateProfile testLogger ops viaDir viaProfile (adding "alpha" alpha)
        viaAgain <- Gen.updateProfile testLogger ops viaDir viaProfile (pure . Gen.Changed)
        viaConflict <- Gen.updateProfile testLogger ops viaDir viaProfile (adding "beta" beta)
        pure (viaAdded, viaAgain, viaConflict)
      -- A directory standing at a generation's name, with a file in it, in
      -- a profile whose link names generation 2.
      let wiped = rootPath OP.</> asciiPath "wiped" OP.</> asciiPath "profile"
          rootingNothing = unexpectedOps {soRootLinks = \_ -> pure (Right ())}
      createDirectoryIfMissing True (root </> "wiped" </> "profile-1-link")
      BS.writeFile (root </> "wiped" </> "profile-1-link" </> "kept") "kept"
      Dir.createDirectoryLink "profile-2-link" (root </> "wiped" </> "profile")
      wipedDirectory <- Gen.wipeHistory testLogger rootingNothing wiped Gen.WipeEveryOld Gen.MakeChanges
      directoryKept <- Dir.doesFileExist (root </> "wiped" </> "profile-1-link" </> "kept")
      -- An empty directory there, which a removal of a directory, as
      -- against an unlink, would take.
      let wipedEmpty = rootPath OP.</> asciiPath "wiped-empty" OP.</> asciiPath "profile"
      createDirectoryIfMissing True (root </> "wiped-empty" </> "profile-1-link")
      Dir.createDirectoryLink "profile-2-link" (root </> "wiped-empty" </> "profile")
      wipedEmptyDirectory <- Gen.wipeHistory testLogger rootingNothing wipedEmpty Gen.WipeEveryOld Gen.MakeChanges
      emptyDirectoryKept <- Dir.doesDirectoryExist (root </> "wiped-empty" </> "profile-1-link")
      linked <- osLinkIfThere profile
      helloRun <- either (\(_ :: IOException) -> Nothing) Just <$> try (BS.readFile (root </> "home" </> ".nix-profile" </> "bin" </> "hello"))
      gens <- Gen.listGenerations profile
      sequence
        [ runTest "the default profile's directory and link are made, the link naming profiles/profile" $
            assertEqual "default" (Right profile) defaulted
              `andThen` assertEqual "link" (Just profile) linkTarget,
          runTest "a change makes generation 1 and links the profile to it by its bare name" $
            assertEqual "switched" (Right (Gen.SwitchedTo (Gen.Generation (Gen.GenerationNumber 1) (Gen.generationName profile (Gen.GenerationNumber 1))))) added
              `andThen` assertEqual "generation 1 holds hello" (Right ["hello"]) (names firstManifest),
          runTest "an add that finds the profile changed while it worked starts again, keeping the other change" $
            case restarted of
              Right (Gen.SwitchedTo (Gen.Generation (Gen.GenerationNumber 3) _)) ->
                assertEqual "link" (Just (asciiPath "profile-3-link")) linked
                  `andThen` assertEqual "generations" (Right [1, 2, 3]) (generations gens)
                  `andThen` assertEqual "elements" (Right ["again", "hello", "world"]) (names lastManifest)
              other -> Fail (T.pack (show other)),
          runTest "the same manifest again keeps the newest generation, under a spelling of the store directory that collapses to its own" $
            case reused of
              Right (Gen.SwitchedTo (Gen.Generation (Gen.GenerationNumber 3) _)) -> assertEqual "generations" (Right [1, 2, 3]) (generations gens)
              other -> Fail (T.pack (show other)),
          runTest "a rollback roots every generation again, one whose record the store lost too, and a dry run none" $
            assertEqual "dry run" (Right (), []) dryRolled
              `andThen` assertEqual "rolled back" (Right (), firstTwo) rolledBack,
          runTest "an add that uses the newest generation again roots it and the older ones again" $
            assertEqual "used again" (Right (Gen.SwitchedTo (Gen.Generation (Gen.GenerationNumber 2) (Gen.generationName rootedProfile (Gen.GenerationNumber 2)))), firstTwo) usedAgain,
          runTest "wiping the history roots the generations that stay again, and a dry run none" $
            assertEqual "dry run" (Right (), []) dryWiped
              `andThen` assertEqual "wiped" (Right (), [Gen.GenerationNumber 2]) wipedOld,
          runTest "where the store's directory or its database cannot be opened, an add is refused and makes no generation, a rollback warns and switches, and a wipe warns and deletes" $
            allFailures
              [ case refusedAdd of
                  Left (Gen.StoreRefused _) ->
                    assertEqual "changes" [Right (), Right ()] changes
                      `andThen` assertEqual "profile" [(Just (asciiPath "profile-2-link"), Right [1, 2]), (Just (asciiPath "profile-1-link"), Right [1, 2]), (Just (asciiPath "profile-1-link"), Right [1])] stood
                      `andThen` assertEqual "warnings" 2 warnings
                  other -> Fail (T.pack (show other))
              | (refusedAdd, changes, stood, warnings) <- unrooted
              ],
          runTest "a store opened through a linked directory keeps the newest generation for the same manifest" $
            case (viaAdded, viaAgain) of
              (Right (Gen.SwitchedTo first), Right (Gen.SwitchedTo again)) -> assertEqual "generation" first again
              other -> Fail (T.pack (show other)),
          runTest "a conflict in a store opened through a linked directory names the package already there as the existing one" $
            case viaConflict of
              Left (Gen.TreeConflict (Manifest.Conflict (Manifest.ConflictSide _ existing _) (Manifest.ConflictSide _ new _) _)) ->
                assertEqual "existing, new" ("alpha", "beta") (existing, new)
              other -> Fail (T.pack (show other)),
          runTest "the profile's tree is in ~/.nix-profile" $ assertEqual "bin/hello" (Just "hello") helloRun,
          runTest "a tree added by its NAR is the source path its references make, added again as itself, its references recorded" $
            case sourceAdds of
              [Right first, Right second] ->
                assertEqual "path" (Hash.makeSourcePath "profile" (sha256Digest (NAR.serialise sourceNar)) (Set.fromList [hello, world])) (Right first)
                  `andThen` assertEqual "again" first second
                  `andThen` assertEqual "references" (Right (Set.fromList [hello, world])) sourceRefs
              other -> Fail (T.pack (show other)),
          runTest "a profile whose current generation is in another store is refused" $
            case refusedOther of
              (Right (Gen.SwitchedTo _), Left (Gen.ForeignGeneration refused _)) -> assertEqual "profile" otherProfile refused
              other -> Fail (T.pack (show other)),
          runTest "a store reached through a linked directory is the profile's own, and another store is not" $
            assertEqual "through a link" (Right ()) throughLink
              `andThen` case elsewhere of
                Left (Gen.ForeignGeneration refused _) -> assertEqual "profile" profile refused
                other -> Fail (T.pack (show other)),
          runTest "a profile only nix-env's manifest.nix describes is refused" $
            assertEqual "nix-env" (Left (Gen.NixEnvProfile nixEnvProfile)) nixEnv,
          runTest "a profile whose directory is not there fails as a value, at its lock file" $
            case missingDirectory of
              Left (Gen.ProfileIOFailed reason) | "opening lock file" `T.isPrefixOf` reason -> Pass
              other -> Fail (T.pack (show other)),
          runTest "wiping the history unlinks a generation's name and never removes a directory standing there" $
            case wipedDirectory of
              Left (Gen.ProfileIOFailed reason) | "removing \"" `T.isPrefixOf` reason -> assertEqual "the directory's file" True directoryKept
              other -> Fail (T.pack (show other)),
          runTest "wiping the history never removes an empty directory standing at a generation's name" $
            case wipedEmptyDirectory of
              Left (Gen.ProfileIOFailed reason) | "removing \"" `T.isPrefixOf` reason -> assertEqual "the directory" True emptyDirectoryKept
              other -> Fail (T.pack (show other))
        ]

-- | Step 2 of the ladder: a dependency-aware build end-to-end.  A root
-- derivation depends on a leaf; both @.drv@ files are pre-written to the store
-- (as the build driver's closure-writing does), and 'buildWithDeps' must read
-- the closure, topologically order it, build the leaf first, then the root -
-- whose 'validateInputs' requires the leaf's realized output to be valid.
--
-- This is the regression guard for the input-@.drv@-closure fix: before it, no
-- derivation with a non-empty @drvInputDrvs@ could be realized (the closure was
-- never on disk, so the dependency graph could not be read).
testDependentBuildIO :: IO [Bool]
testDependentBuildIO = do
  putStrLn "builder/dependent-native-build"
  withTempStore $ \store -> do
    let storeDir = stDir store
        depOut = StorePath (T.replicate 31 "c" <> "0") "dep"
        depDrvSP = StorePath (T.replicate 31 "c" <> "1") "dep.drv"
        rootOut = StorePath (T.replicate 31 "a" <> "0") "root"
        rootDrvSP = StorePath (T.replicate 31 "a" <> "1") "root.drv"
        mkBuilder word
          | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo " <> word <> ">%out%"])
          | otherwise = ("/bin/sh", ["-c", "echo " <> word <> " > $out"])
        (depBuilder, depArgs) = mkBuilder "leaf"
        (rootBuilder, rootArgs) = mkBuilder "root"
        depDrv =
          Derivation
            { drvOutputs = [DerivationOutput {doName = "out", doPath = depOut, doHashAlgo = "", doHash = ""}],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = depBuilder,
              drvArgs = depArgs,
              drvEnv = Map.singleton "name" "dep"
            }
        rootDrv =
          Derivation
            { drvOutputs = [DerivationOutput {doName = "out", doPath = rootOut, doHashAlgo = "", doHash = ""}],
              drvInputDrvs = Map.singleton depDrvSP ["out"],
              drvInputSrcs = [],
              drvPlatform = currentPlatform,
              drvBuilder = rootBuilder,
              drvArgs = rootArgs,
              drvEnv = Map.singleton "name" "root"
            }
    -- The build driver writes the full .drv closure before building; emulate
    -- that here by writing both recipes to the store.
    writeDrv store depDrv depDrvSP
    writeDrv store rootDrv rootDrvSP
    let config = defaultBuildConfig storeDir
    result <- buildWithDeps config store rootDrv rootDrvSP
    depValid <- isValid store depOut
    rootValid <- isValid store rootOut
    case result of
      BuildSuccess sp ->
        sequence
          [ runTest "dependent build succeeds with root output" $
              assertEqual "root output path" rootOut sp,
            runTest "leaf dependency built and registered first" $
              if depValid then Pass else Fail "leaf output not valid after build",
            runTest "root output built and registered" $
              if rootValid then Pass else Fail "root output not valid after build"
          ]
      BuildFailure msg code ->
        sequence
          [ runTest "dependent build succeeds with root output" $
              Fail ("dependency-aware build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
          ]

-- ---------------------------------------------------------------------------
-- Tests: store operations
-- ---------------------------------------------------------------------------

-- | The report a failed build carries.
failedReport :: Realise.FailedBuild -> Text
failedReport (Realise.BuilderStopped _ report) = TE.decodeUtf8Lenient report
failedReport (Realise.FixedOutputMismatch _ report) = report
failedReport (Realise.BuildThrew report) = TE.decodeUtf8Lenient report

-- | 'buildWithDeps' under 'Realise.BuildCheck', and 'checkDerivation',
-- against a real store: the builder runs again beside the valid outputs,
-- what it writes is compared with them, and the rebuild leaves the store
-- as it was whatever the comparison finds, but under keep-failed the
-- rebuild of an output that differs, kept beside it.  A rebuild that
-- differs is a derivation with the same output paths and another script,
-- so no case depends on a builder that is itself nondeterministic.
testBuildCheckIO :: IO [Bool]
testBuildCheckIO = withTestShell $ \shell -> do
  putStrLn "builder/check"
  tmpBase <- getTemporaryDirectory
  let inStore :: String -> (Store -> BuildConfig -> IO TestResult) -> IO TestResult
      inStore label action = do
        let root = tmpBase </> ("nova-nix-test-check-" <> label)
        forceRemoveIfExists root
        createDirectoryIfMissing True root
        store <- openStore testLogger (StoreDir (root </> "store"))
        action store (defaultBuildConfig (stDir store))
          `finally` (closeStore store >> forceRemoveIfExists root)
      checking config = config {bcMode = Realise.BuildCheck}
      keeping config = config {bcFailedBuilds = KeepFailed}
      -- What a check has to leave as it found it: the store directory's
      -- entries, where a scratch tree would show, and what the database
      -- records of the outputs.
      snapshot store outputs = do
        entries <- sort <$> Dir.listDirectory (unStoreDir (stDir store))
        infos <- mapM (queryPathInfo (stDB store)) outputs
        pure (entries, infos)
      -- A snapshot but for the lock files, which a check asked for
      -- directly leaves in the store: it asks under the outputs' locks.
      withoutLocks (entries, infos) = (filter (not . T.isSuffixOf ".lock" . T.pack) entries, infos)
      fixture tag suffix = StorePath (T.replicate 31 tag <> suffix)
      -- A derivation with two outputs, each under its name.
      twoOutputs :: BS.ByteString -> (Text, StorePath) -> (Text, StorePath) -> BS.ByteString -> Derivation
      twoOutputs name (firstName, firstSP) (secondName, secondSP) script =
        Derivation
          { drvOutputs = [DerivationOutput firstName firstSP "" "", DerivationOutput secondName secondSP "" ""],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [],
            drvPlatform = currentPlatform,
            drvBuilder = TE.encodeUtf8 shell,
            drvArgs = ["-c", script],
            drvEnv = Map.union (Map.fromList [("name", name)]) hostToolsEnv
          }
      -- Output a records output b's path, and each holds the word.
      bothWriting word = "mkdir -p $a $b && echo $b > $a/sibling && echo " <> word <> " > $a/value && echo " <> word <> " > $b/value"
      differs store drvSP output =
        failedText
          ( "derivation '"
              <> storePathToText defaultStoreDir drvSP
              <> "' may not be deterministic: output \""
              <> T.pack (storePathToFilePath (stDir store) output)
              <> "\" differs"
          )
          104
      -- Upstream's message under keep-failed, naming the rebuild it kept.
      differsFromKept store drvSP output =
        let outPath = T.pack (storePathToFilePath (stDir store) output)
         in failedText ("derivation '" <> storePathToText defaultStoreDir drvSP <> "' may not be deterministic: output \"" <> outPath <> "\" differs from \"" <> outPath <> ".check\"") 104
      keptPath store output = storePathToFilePath (stDir store) output <> ".check"
      -- The name a kept rebuild has in the store directory, as a store
      -- path, to show the database holds no row for it.
      keptName output = StorePath (spHash output) (spName output <> ".check")
  sequence
    [ -- The rebuild writes the scratch path it was handed into the output,
      -- so it matches only once that path's hash is rewritten to the
      -- output's own, as upstream rewrites it before it hashes the tree.
      runTestM "a check passes for a derivation that builds the same again, its own path in the output included" $
        inStore "same" $ \store config -> do
          let outSP = fixture "k" "1" "check-same"
              drvSP = fixture "k" "2" "check-same.drv"
              drv = mkTestBuildDrv shell outSP "mkdir -p $out && echo fixed > $out/value && echo $out > $out/self"
              outPath = storePathToFilePath (stDir store) outSP
          built <- buildWithDeps config store drv drvSP
          before <- snapshot store [outSP]
          checked <- buildWithDeps (checking config) store drv drvSP
          after <- snapshot store [outSP]
          self <- T.strip <$> TIO.readFile (outPath </> "self")
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "check" (BuildSuccess outSP) checked
              `andThen` assertEqual "store" before after
              `andThen` assertEqual "self" (T.pack outPath) self,
      runTestM "a check fails with upstream's message and status for a derivation that builds differently, and the store keeps what it had" $
        inStore "differs" $ \store config -> do
          let outSP = fixture "k" "3" "check-differs"
              drvSP = fixture "k" "4" "check-differs.drv"
              writing word = mkTestBuildDrv shell outSP ("mkdir -p $out && echo " <> word <> " > $out/value")
          built <- buildWithDeps config store (writing "first") drvSP
          before <- snapshot store [outSP]
          checked <- buildWithDeps (checking config) store (writing "second") drvSP
          after <- snapshot store [outSP]
          value <- T.strip <$> TIO.readFile (storePathToFilePath (stDir store) outSP </> "value")
          buildDirLeft <- Dir.doesPathExist (buildDirFor (stDir store) outSP)
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "check" (differs store drvSP outSP) checked
              `andThen` assertEqual "store" before after
              `andThen` assertEqual "value" "first" value
              `andThen` assertEqual "the build directory" False buildDirLeft,
      -- Upstream under keep-failed moves the rebuild, as it was compared,
      -- to the output's path with .check after it, registers nothing, and
      -- names it; the failure keeps the build directory as any does.
      runTestM "a check under keep-failed that finds a difference keeps the rebuild as PATH.check, unregistered, and names it" $
        inStore "keep" $ \store config -> do
          let outSP = fixture "k" "x" "check-keep"
              drvSP = fixture "k" "y" "check-keep.drv"
              outPath = storePathToFilePath (stDir store) outSP
              writing word = mkTestBuildDrv shell outSP ("mkdir -p $out && echo " <> word <> " > $out/value && echo $out > $out/self")
          built <- buildWithDeps config store (writing "first") drvSP
          before <- queryPathInfo (stDB store) outSP
          checked <- buildWithDeps (keeping (checking config)) store (writing "second") drvSP
          after <- queryPathInfo (stDB store) outSP
          value <- T.strip <$> TIO.readFile (outPath </> "value")
          keptValue <- T.strip <$> TIO.readFile (keptPath store outSP </> "value")
          keptSelf <- T.strip <$> TIO.readFile (keptPath store outSP </> "self")
          keptRow <- queryPathInfo (stDB store) (keptName outSP)
          keptNodes <- traverse (uncurry canonicalAs) [(0o555, keptPath store outSP), (0o444, keptPath store outSP </> "value"), (0o444, keptPath store outSP </> "self")]
          buildDirKept <- Dir.doesDirectoryExist (buildDirFor (stDir store) outSP)
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "check" (differsFromKept store drvSP outSP) checked
              `andThen` assertEqual "the valid output's row" before after
              `andThen` assertEqual "the valid output" "first" value
              `andThen` assertEqual "the kept rebuild" "second" keptValue
              `andThen` assertEqual "its own path, rewritten from the scratch path's" (T.pack outPath) keptSelf
              `andThen` assertEqual "a row for the kept rebuild" Nothing keptRow
              `andThen` foldr andThen Pass keptNodes
              `andThen` assertEqual "the build directory" True buildDirKept,
      -- Upstream removes what is at the .check path before it moves the
      -- rebuild there.
      runTestM "a check under keep-failed replaces the rebuild an earlier check kept" $
        inStore "keep-again" $ \store config -> do
          let outSP = fixture "k" "z" "check-keep-again"
              drvSP = fixture "k" "0" "check-keep-again.drv"
              writing word = mkTestBuildDrv shell outSP ("mkdir -p $out && echo " <> word <> " > $out/value")
          _ <- buildWithDeps config store (writing "first") drvSP
          _ <- buildWithDeps (keeping (checking config)) store (writing "second") drvSP
          checked <- buildWithDeps (keeping (checking config)) store (writing "third") drvSP
          keptValue <- T.strip <$> TIO.readFile (keptPath store outSP </> "value")
          pure (assertEqual "check" (differsFromKept store drvSP outSP) checked `andThen` assertEqual "the kept rebuild" "third" keptValue),
      runTestM "a check under keep-failed that passes keeps nothing" $
        inStore "keep-same" $ \store config -> do
          let outSP = fixture "k" "t" "check-keep-same"
              drvSP = fixture "k" "u" "check-keep-same.drv"
              drv = mkTestBuildDrv shell outSP "mkdir -p $out && echo fixed > $out/value"
          built <- buildWithDeps config store drv drvSP
          before <- snapshot store [outSP]
          checked <- buildWithDeps (keeping (checking config)) store drv drvSP
          after <- snapshot store [outSP]
          buildDirLeft <- Dir.doesPathExist (buildDirFor (stDir store) outSP)
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "check" (BuildSuccess outSP) checked
              `andThen` assertEqual "store" before after
              `andThen` assertEqual "the build directory" False buildDirLeft,
      -- The builder's output is where its log goes, so an empty log is a
      -- builder that never ran.
      runTestM "a check of a derivation with no valid output fails as upstream's does, and runs no builder" $
        inStore "not-valid" $ \store config -> do
          let outSP = fixture "k" "5" "check-not-valid"
              drvSP = fixture "k" "6" "check-not-valid.drv"
              drv = mkTestBuildDrv shell outSP "echo ran && mkdir -p $out"
              logPath = unStoreDir (stDir store) <> "-log"
          before <- snapshot store [outSP]
          checked <-
            withBinaryFile logPath WriteMode $ \logHandle ->
              buildWithDeps (checking config) (buildLogTo logHandle store) drv drvSP
          after <- snapshot store [outSP]
          logged <- BS.readFile logPath
          pure $
            assertEqual
              "check"
              (failedText (cannotCheckMessage drvSP) 1)
              checked
              `andThen` assertEqual "store" before after
              `andThen` assertEqual "log" "" logged,
      runTestM "a check whose rebuild fails reports the builder as a failed build does, and the store keeps what it had" $
        inStore "fails" $ \store config -> do
          let outSP = fixture "k" "7" "check-fails"
              drvSP = fixture "k" "8" "check-fails.drv"
          built <- buildWithDeps config store (mkTestBuildDrv shell outSP "echo first > $out") drvSP
          before <- snapshot store [outSP]
          checked <- buildWithDeps (checking config) store (mkTestBuildDrv shell outSP "exit 3") drvSP
          after <- snapshot store [outSP]
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "check" (failedText (exitedMessage drvSP 3 [outSP]) 100) checked
              `andThen` assertEqual "store" before after,
      -- Upstream lists the paths of every output the derivation would make,
      -- in order, after the reason a builder failed.
      runTestM "a build whose builder fails lists the paths of every output, in order" $
        inStore "failing-outputs" $ \store config -> do
          let devSP = fixture "q" "1" "failing-dev"
              outSP = fixture "q" "2" "failing"
              drvSP = fixture "q" "3" "failing.drv"
          failed <- buildWithDeps config store (twoOutputs "failing" ("out", outSP) ("dev", devSP) "exit 2") drvSP
          pure (assertEqual "build" (failedText (exitedMessage drvSP 2 [devSP, outSP]) 100) failed),
      -- out records dev's path, which under a check is dev's scratch path
      -- until it is rewritten, and dev is compared first because out
      -- references it.
      runTestM "a check compares every output, one that records its sibling included, and names the one that differs" $
        inStore "siblings" $ \store config -> do
          let outSP = fixture "k" "9" "check-main"
              devSP = fixture "k" "a" "check-dev"
              drvSP = fixture "k" "b" "check-siblings.drv"
              writing word =
                Derivation
                  { drvOutputs = [DerivationOutput "out" outSP "" "", DerivationOutput "dev" devSP "" ""],
                    drvInputDrvs = Map.empty,
                    drvInputSrcs = [],
                    drvPlatform = currentPlatform,
                    drvBuilder = TE.encodeUtf8 shell,
                    drvArgs = ["-c", "mkdir -p $out $dev && echo $dev > $out/sibling && echo " <> word <> " > $dev/value"],
                    drvEnv = Map.union (Map.fromList [("name", "check-siblings")]) hostToolsEnv
                  }
          built <- buildWithDeps config store (writing "first") drvSP
          before <- snapshot store [outSP, devSP]
          same <- buildWithDeps (checking config) store (writing "first") drvSP
          other <- buildWithDeps (checking config) store (writing "second") drvSP
          after <- snapshot store [outSP, devSP]
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "same" (BuildSuccess outSP) same
              `andThen` assertEqual "other" (differs store drvSP devSP) other
              `andThen` assertEqual "store" before after,
      -- Upstream raises the fixed-output mismatch for a checked fixed
      -- output, with the status of a failed build, not the check's.
      runTestM "a checked fixed output is held to its declared hash" $
        inStore "fixed" $ \store config -> do
          let outSP = fixture "k" "c" "check-fixed"
              drvSP = fixture "k" "d" "check-fixed.drv"
              digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "fixed output payload\n")
              printing text = mkFixedOutputDrv shell outSP ("printf '" <> text <> "\\n' > $out") "sha256" digest
          built <- buildWithDeps config store (printing "fixed output payload") drvSP
          before <- snapshot store [outSP]
          same <- buildWithDeps (checking config) store (printing "fixed output payload") drvSP
          other <- buildWithDeps (checking config) store (printing "tampered content") drvSP
          after <- snapshot store [outSP]
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "same" (BuildSuccess outSP) same
              `andThen` assertEqual
                "other"
                (failedText (hashMismatchMessage drvSP "sha256" (sha256Digest "fixed output payload\n") (sha256Digest "tampered content\n")) 102)
                other
              `andThen` assertEqual "store" before after,
      -- A root that came from a cache has inputs nothing fetched; here
      -- the input's output is deleted to the same effect.
      runTestM "a check builds an input that is not valid, then checks the root alone" $
        inStore "input" $ \store config -> do
          let depOut = fixture "c" "0" "check-dep"
              depDrvSP = fixture "c" "1" "check-dep.drv"
              rootOut = fixture "c" "2" "check-root"
              rootDrvSP = fixture "c" "3" "check-root.drv"
              depDrv = mkTestBuildDrv shell depOut "echo leaf > $out"
              rootDrv = (mkTestBuildDrv shell rootOut "echo root > $out") {drvInputDrvs = Map.singleton depDrvSP ["out"]}
          writeDrv store depDrv depDrvSP
          writeDrv store rootDrv rootDrvSP
          built <- buildWithDeps config store rootDrv rootDrvSP
          rootBefore <- queryPathInfo (stDB store) rootOut
          deleted <- deleteNamed store (storePathBasename depOut)
          depGone <- not <$> isValid store depOut
          checked <- buildWithDeps (checking config) store rootDrv rootDrvSP
          depBack <- isValid store depOut
          rootAfter <- queryPathInfo (stDB store) rootOut
          pure $
            assertEqual "build" (BuildSuccess rootOut) built
              `andThen` assertEqual "deleted" (True, True) (either (const False) doRowRemoved deleted, depGone)
              `andThen` assertEqual "check" (BuildSuccess rootOut) checked
              `andThen` assertEqual "input valid again" True depBack
              `andThen` assertEqual "root" rootBefore rootAfter,
      -- Upstream compares the outputs in the order its topological sort
      -- of their references gives, an output after the ones it references
      -- (registerOutputs in local-derivation-goal.cc at 2.24.9,
      -- derivation-builder-impl.cc at 2.36.0), and throws at the first
      -- that differs.  Output a records b's path, so b is compared first
      -- though a sorts first by name and comes first in the derivation,
      -- and both differ.
      runTestM "of two outputs that differ the one the other references is named, though the other sorts first" $
        inStore "order" $ \store config -> do
          let aSP = fixture "k" "f" "check-order-a"
              bSP = fixture "k" "g" "check-order-b"
              drvSP = fixture "k" "h" "check-order.drv"
          built <- buildWithDeps config store (twoOutputs "check-order" ("a", aSP) ("b", bSP) (bothWriting "first")) drvSP
          before <- snapshot store [aSP, bSP]
          checked <- buildWithDeps (checking config) store (twoOutputs "check-order" ("a", aSP) ("b", bSP) (bothWriting "second")) drvSP
          after <- snapshot store [aSP, bSP]
          pure $
            assertEqual "build" (BuildSuccess aSP) built
              `andThen` assertEqual "check" (differs store drvSP bSP) checked
              `andThen` assertEqual "store" before after,
      -- Upstream stops at the first output that differs, having moved
      -- that one's rebuild alone.
      runTestM "of two outputs that differ under keep-failed only the rebuild of the one named is kept" $
        inStore "keep-order" $ \store config -> do
          let aSP = fixture "m" "1" "check-keep-order-a"
              bSP = fixture "m" "2" "check-keep-order-b"
              drvSP = fixture "m" "3" "check-keep-order.drv"
          _ <- buildWithDeps config store (twoOutputs "check-keep-order" ("a", aSP) ("b", bSP) (bothWriting "first")) drvSP
          checked <- buildWithDeps (keeping (checking config)) store (twoOutputs "check-keep-order" ("a", aSP) ("b", bSP) (bothWriting "second")) drvSP
          aKept <- Dir.doesPathExist (keptPath store aSP)
          bKept <- Dir.doesPathExist (keptPath store bSP)
          pure $
            assertEqual "check" (differsFromKept store drvSP bSP) checked
              `andThen` assertEqual "a's rebuild kept" False aKept
              `andThen` assertEqual "b's rebuild kept" True bKept,
      -- The rebuilt outputs are ordered before any is compared, so two
      -- that record each other fail the check as they would fail a build,
      -- with upstream's message for the cycle and not for a difference.
      runTestM "rebuilt outputs that reference each other in a cycle fail the check as they fail a build" $
        inStore "cycle" $ \store config -> do
          let devSP = fixture "k" "i" "check-cycle-dev"
              outSP = fixture "k" "j" "check-cycle"
              drvSP = fixture "k" "l" "check-cycle.drv"
              apart = "mkdir -p $out $dev && echo first > $out/value && echo first > $dev/value"
              entwined = "mkdir -p $out $dev && echo $dev > $out/sibling && echo $out > $dev/sibling"
          built <- buildWithDeps config store (twoOutputs "check-cycle" ("dev", devSP) ("out", outSP) apart) drvSP
          before <- snapshot store [devSP, outSP]
          checked <- buildWithDeps (checking config) store (twoOutputs "check-cycle" ("dev", devSP) ("out", outSP) entwined) drvSP
          after <- snapshot store [devSP, outSP]
          pure $
            assertEqual "build" (BuildSuccess devSP) built
              `andThen` assertEqual
                "check"
                ( failedText
                    ( "cycle detected in build of '"
                        <> storePathToText defaultStoreDir drvSP
                        <> "' in the references of output 'dev' from output 'out'"
                    )
                    1
                )
                checked
              `andThen` assertEqual "store" before after,
      -- 'buildWithDeps' reaches the rebuild only once the outputs are
      -- valid, so the rebuild's own answer for one that is not shows only
      -- when it is asked directly: upstream's assertPathValidity message,
      -- with no builder run for it.
      runTestM "checkDerivation fails for an output that is not valid as upstream's does, and runs no builder" $
        inStore "direct" $ \store config -> do
          let outSP = fixture "k" "m" "check-direct"
              drvSP = fixture "k" "n" "check-direct.drv"
              drv = mkTestBuildDrv shell outSP "echo ran && mkdir -p $out"
              logPath = unStoreDir (stDir store) <> "-log"
          before <- snapshot store [outSP]
          checked <-
            withBinaryFile logPath WriteMode $ \logHandle ->
              checkNamed config (buildLogTo logHandle store) drv drvSP ("out" :| [])
          after <- snapshot store [outSP]
          logged <- BS.readFile logPath
          pure $
            assertEqual "check" (Left (Realise.BuildThrew "some outputs are unexpectedly invalid")) checked
              `andThen` assertEqual "store" before (withoutLocks after)
              `andThen` assertEqual "log" "" logged,
      runTestM "checkDerivation answers what the rebuild found for a derivation whose outputs are valid" $
        inStore "direct-valid" $ \store config -> do
          let outSP = fixture "k" "p" "check-direct-valid"
              drvSP = fixture "k" "q" "check-direct-valid.drv"
              writing word = mkTestBuildDrv shell outSP ("echo " <> word <> " > $out")
          built <- buildDerivation config store (writing "first") drvSP
          same <- checkNamed config store (writing "first") drvSP ("out" :| [])
          other <- checkNamed config store (writing "second") drvSP ("out" :| [])
          kept <- checkNamed (keeping config) store (writing "second") drvSP ("out" :| [])
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "same" (Right Realise.OutputsMatch) same
              `andThen` assertEqual "other" (Right (Realise.OutputDiffers outSP Realise.RebuildDiscarded)) other
              `andThen` assertEqual "kept" (Right (Realise.OutputDiffers outSP Realise.RebuildKept)) kept,
      -- Upstream's builder under bmCheck compares each output that is
      -- valid, asked for or not, and builds one that is not without
      -- comparing or registering it (registerOutputs in
      -- derivation-builder-impl.cc at 2.36.0).  The derivation of out
      -- alone makes out valid without dev.
      runTestM "checkDerivation compares each valid output, asked for or not, and builds one that is not and keeps nothing of it" $
        inStore "direct-partial" $ \store config -> do
          let outSP = fixture "k" "x" "check-partial"
              devSP = fixture "k" "y" "check-partial-dev"
              drvSP = fixture "k" "z" "check-partial.drv"
              writing word = twoOutputs "check-partial" ("out", outSP) ("dev", devSP) ("echo first > $out && echo " <> word <> " > $dev")
          lone <- buildDerivation config store (mkTestBuildDrv shell outSP "echo first > $out") (fixture "k" "w" "check-partial-out.drv")
          before <- snapshot store [outSP, devSP]
          partial <- checkNamed config store (writing "first") drvSP ("out" :| [])
          after <- snapshot store [outSP, devSP]
          refused <- checkNamed config store (writing "first") drvSP ("out" :| ["dev"])
          both <- buildDerivation config store (writing "first") drvSP
          differing <- checkNamed config store (writing "second") drvSP ("out" :| [])
          pure $
            assertEqual "out alone" (BuildSuccess outSP) lone
              `andThen` assertEqual "partial" (Right Realise.OutputsMatch) partial
              `andThen` assertEqual "store" (withoutLocks before) (withoutLocks after)
              `andThen` assertEqual "refused" (Left (Realise.BuildThrew "some outputs are unexpectedly invalid")) refused
              `andThen` assertEqual "both" (BuildSuccess outSP) both
              `andThen` assertEqual "differing" (Right (Realise.OutputDiffers devSP Realise.RebuildDiscarded)) differing,
      -- Upstream's builder writes an output that is not valid to its own
      -- path under a check too, so a valid output that records that path
      -- in a form no rewrite reaches, here its hash cut in two, is rebuilt
      -- as it was built (startBuild in unix-derivation-builder.cc at
      -- 2.36.0).  A tree an earlier run left at that path is removed before
      -- the builder runs, as upstream removes one before any build
      -- (derivation-building-goal.cc), so the builder can write there: a
      -- directory, which the builder's redirect into the path fails on.
      -- The check here keeps nothing it wrote there.
      runTestM "a check writes an output that is not valid to its own path, cleared first, and leaves nothing there" $
        inStore "own-path" $ \store config -> do
          let outSP = fixture "m" "a" "check-own"
              devSP = fixture "m" "b" "check-own-dev"
              drvSP = fixture "m" "c" "check-own.drv"
              devPath = storePathToFilePath (stDir store) devSP
              script = "stem=${dev%-check-own-dev}; front=${stem%????????????????}; printf '%s\\n%s\\n' \"$front\" \"${stem#\"$front\"}\" > $out; echo dev > $dev"
              drv = twoOutputs "check-own" ("out", outSP) ("dev", devSP) script
          built <- buildDerivation config store drv drvSP
          deleted <- deleteStorePaths store [storeEntryName (spHash devSP <> "-" <> spName devSP)] (\_ _ -> pure ()) (const (pure ()))
          Dir.createDirectoryIfMissing True devPath
          BS.writeFile (devPath </> "left") "by an earlier run"
          checked <- checkNamed config store drv drvSP ("out" :| [])
          left <- Dir.doesPathExist devPath
          devValid <- isValid store devSP
          pure $
            assertEqual "built" (BuildSuccess outSP) built
              `andThen` assertEqual "deleted" (Right ()) deleted
              `andThen` assertEqual "checked" (Right Realise.OutputsMatch) checked
              `andThen` assertEqual "left at dev's path" False left
              `andThen` assertEqual "dev valid" False devValid,
      -- What a check's builder writes at the path of an output that is
      -- not valid is an unregistered tree at a real store path, which a
      -- check that fails takes back out as one that passes does.  The
      -- derivation of out alone makes out valid without dev.
      runTestM "a check whose builder writes an output that is not valid and fails leaves nothing at its path, and the valid output as it was" $
        inStore "own-path-fails" $ \store config -> do
          let outSP = fixture "m" "d" "check-own-fails"
              devSP = fixture "m" "f" "check-own-fails-dev"
              drvSP = fixture "m" "g" "check-own-fails.drv"
              drv = twoOutputs "check-own-fails" ("out", outSP) ("dev", devSP) "echo first > $out && echo dev > $dev; exit 1"
          lone <- buildDerivation config store (mkTestBuildDrv shell outSP "echo first > $out") (fixture "m" "h" "check-own-fails-out.drv")
          before <- snapshot store [outSP, devSP]
          checked <- checkNamed config store drv drvSP ("out" :| [])
          after <- snapshot store [outSP, devSP]
          left <- Dir.doesPathExist (storePathToFilePath (stDir store) devSP)
          pure $
            assertEqual "out alone" (BuildSuccess outSP) lone
              `andThen` assertEqual "checked" (Left (Realise.BuilderStopped Realise.PermanentFault (TE.encodeUtf8 (exitedMessage drvSP 1 [outSP, devSP])))) checked
              `andThen` assertEqual "left at dev's path" False left
              `andThen` assertEqual "store" (withoutLocks before) (withoutLocks after),
      -- A rebuild is refused once its builder has succeeded for an output
      -- the builder did not write, before any is compared, and for
      -- outputs that reference each other in a cycle, which is found as
      -- the rebuilt outputs are put in order to be compared.
      runTestM "a check whose rebuild is refused after its builder succeeds leaves nothing at the path of an output that is not valid, and the valid output as it was" $
        inStore "own-path-refused" $ \store config -> do
          let outSP = fixture "m" "i" "check-own-refused"
              devSP = fixture "m" "j" "check-own-refused-dev"
              drvSP = fixture "m" "l" "check-own-refused.drv"
              running = twoOutputs "check-own-refused" ("out", outSP) ("dev", devSP)
              devPath = storePathToFilePath (stDir store) devSP
              refused message = Left (Realise.BuilderStopped Realise.OutputRejectedFault (TE.encodeUtf8 message))
          lone <- buildDerivation config store (mkTestBuildDrv shell outSP "echo first > $out") (fixture "m" "n" "check-own-refused-out.drv")
          before <- snapshot store [outSP, devSP]
          unwritten <- checkNamed config store (running "echo dev > $dev") drvSP ("out" :| [])
          leftUnwritten <- Dir.doesPathExist devPath
          entwined <- checkNamed config store (running "echo $dev > $out && echo $out > $dev") drvSP ("out" :| [])
          leftEntwined <- Dir.doesPathExist devPath
          after <- snapshot store [outSP, devSP]
          pure $
            assertEqual "out alone" (BuildSuccess outSP) lone
              `andThen` assertEqual "out not written" (refused "builder succeeded but outputs missing: out") unwritten
              `andThen` assertEqual
                "a cycle"
                (refused ("cycle detected in build of '" <> storePathToText defaultStoreDir drvSP <> "' in the references of output 'dev' from output 'out'"))
                entwined
              `andThen` assertEqual "left at dev's path" (False, False) (leftUnwritten, leftEntwined)
              `andThen` assertEqual "store" (withoutLocks before) (withoutLocks after),
      -- Upstream's goal types its derivation before it looks at an
      -- output (haveDerivation in derivation-goal.cc at 2.36.0), so a
      -- derivation with no outputs is refused before anything is checked.
      runTestM "a check of a derivation with no outputs is refused in upstream's words before anything is checked" $
        inStore "no-outputs" $ \store config -> do
          let drvSP = fixture "m" "p" "check-empty.drv"
              drv = (mkTestBuildDrv shell (fixture "m" "q" "unused") "exit 0") {drvOutputs = []}
          checked <- buildWithDeps (checking config) store drv drvSP
          pure (assertEqual "check" (failedText "must have at least one output" 1) checked),
      -- A build and a check each hash an output's archive as a stream.  The
      -- hash has to be the whole archive's in everything a NAR holds: here a
      -- nested directory, an executable and a symlink.
      runTestM "a check hashes a rebuilt tree to what registration recorded for the same tree" $
        inStore "hash" $ \store config -> do
          let outSP = fixture "k" "v" "check-hash"
              drvSP = fixture "k" "w" "check-hash.drv"
              script =
                "mkdir -p $out/bin $out/share/deep && echo data > $out/share/deep/file"
                  <> " && printf '#!/bin/sh\\necho tool\\n' > $out/bin/tool && chmod +x $out/bin/tool"
                  <> " && ln -s ../share/deep/file $out/bin/link"
              drv = mkTestBuildDrv shell outSP script
          built <- buildWithDeps config store drv drvSP
          recorded <- fmap piNarHash <$> queryPathInfo (stDB store) outSP
          whole <- CHash.formatNixHash . NAR.narHash <$> ExecBit.serialiseFromPath (volumeCaseHack (stCaseSensitivity store)) (storePathToFilePath (stDir store) outSP)
          checked <- buildWithDeps (checking config) store drv drvSP
          pure $
            assertEqual "build" (BuildSuccess outSP) built
              `andThen` assertEqual "hashes" (Just whole) recorded
              `andThen` assertEqual "check" (BuildSuccess outSP) checked
    ]

-- | A random reference graph over a few nodes, cycles and self-references
-- included, with roots drawn from it.
genReferenceGraph :: QC.Gen (Map.Map Int [Int], [Int])
genReferenceGraph = do
  size <- QC.chooseInt (1, 12)
  references <- traverse (\node -> (,) node <$> QC.sublistOf [0 .. size - 1]) [0 .. size - 1]
  roots <- QC.sublistOf [0 .. size - 1]
  pure (Map.fromList references, roots)

-- | Reference scanning covers the closure of a build's inputs, upstream's
-- @inputPaths@: an output records a path its inputs reach only through
-- their references, from an input derivation's output or from an input
-- source, and a collection keeps that path while the output is rooted.  A
-- valid path outside the closure is not recorded, and neither is the input
-- derivation's @.drv@.
testReferenceClosureIO :: IO [Bool]
testReferenceClosureIO = withTestShell $ \shell -> do
  putStrLn "builder/reference-closure"
  closureLaw <-
    runTestM "closureUnder is the least set holding the roots and closed under references" $ do
      result <-
        QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
          QC.forAll genReferenceGraph $ \(references, roots) ->
            let referencesOf node = Map.findWithDefault [] node references
                fixpoint reached
                  | next == reached = reached
                  | otherwise = fixpoint next
                  where
                    next = reached <> Set.fromList (concatMap referencesOf (Set.toList reached))
             in runIdentity (closureUnder (Identity . referencesOf) roots) QC.=== fixpoint (Set.fromList roots)
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
  built <- withTempStore $ \store -> do
    let sd = stDir store
        onDisk = storePathToFilePath sd
        pathText = T.pack . onDisk
        plant sp = do
          createDirectoryIfMissing True (onDisk sp)
          BS.writeFile (onDisk sp </> "data") (TE.encodeUtf8 (spName sp))
        registration sp refs = PathRegistration sp ("sha256:" <> T.replicate 52 "0") 1 Nothing refs NotUltimate Set.empty Nothing RegisteredNow
        -- The input derivation's output records libRuntime, and the input
        -- source records srcRuntime.
        lib = StorePath (T.replicate 32 "k") "closure-lib"
        libRuntime = StorePath (T.replicate 32 "l") "closure-lib-runtime"
        libDrvPath = StorePath (T.replicate 32 "m") "closure-lib.drv"
        src = StorePath (T.replicate 32 "n") "closure-src"
        srcRuntime = StorePath (T.replicate 32 "p") "closure-src-runtime"
        stray = StorePath (T.replicate 32 "q") "closure-stray"
        outSP = StorePath (T.replicate 32 "r") "closure-out"
        libDrv = mkTestBuildDrv shell lib "mkdir -p \"$out\""
        script =
          "mkdir -p \"$out\" && printf '%s\\n' "
            <> T.unwords ["'" <> pathText sp <> "'" | sp <- [libRuntime, srcRuntime, stray, libDrvPath]]
            <> " > \"$out/paths\""
        drv = (mkTestBuildDrv shell outSP script) {drvInputDrvs = Map.singleton libDrvPath ["out"], drvInputSrcs = [src]}
        config = defaultBuildConfig sd
        rootFile = gcRootsDir sd </> T.unpack (spHash outSP <> "-" <> spName outSP)
    mapM_ plant [lib, libRuntime, src, srcRuntime, stray]
    registerPaths
      (stDB store)
      [ registration libRuntime [],
        registration lib [libRuntime],
        registration srcRuntime [],
        registration src [srcRuntime],
        registration stray []
      ]
    writeDrv store libDrv libDrvPath
    result <- buildDerivation config store drv testDrvPath
    recorded <- Set.fromList <$> queryReferences (stDB store) outSP
    createDirectoryIfMissing True (gcRootsDir sd)
    BS.writeFile rootFile ""
    collected <- collectGarbage store Set.empty
    validity <- mapM (isValid store) [outSP, libRuntime, srcRuntime, stray]
    runtimesOnDisk <- mapM (Dir.doesPathExist . (</> "data") . onDisk) [libRuntime, srcRuntime]
    let recordedAmong = filter (\sp -> Set.member (pathText sp) recorded)
    case result of
      BuildFailure msg code ->
        sequence
          [ runTest "an output records a path its inputs reach through their references" $
              Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
          ]
      BuildSuccess _ ->
        sequence
          [ runTest "an output records a path its inputs reach through their references" $
              assertEqual "recorded" [libRuntime, srcRuntime] (recordedAmong [libRuntime, srcRuntime]),
            runTest "a collection keeps a dependency of a dependency while the output is rooted" $
              assertRight "collectGarbage" collected $ \_ ->
                assertEqual "out, libRuntime, srcRuntime, stray valid; runtimes on disk" ([True, True, True, False], [True, True]) (validity, runtimesOnDisk),
            runTest "a path outside the input closure is not recorded" $
              assertEqual "recorded" [] (recordedAmong [stray, libDrvPath])
          ]
  pure (closureLaw : built)

-- | A random acyclic reference graph over a few nodes, labelled in random
-- order so that ascending order is not a topological one.  A node
-- references only nodes before it in that order, and may also reference
-- itself or a node outside the graph, which 'orderByReferences' ignores.
genAcyclicReferences :: QC.Gen (Map.Map Int (Set.Set Int))
genAcyclicReferences = do
  size <- QC.chooseInt (1, 12)
  labels <- QC.shuffle [0 .. size - 1]
  let referencesOf (label, before) = do
        earlier <- QC.sublistOf before
        itself <- QC.elements [[], [label]]
        outside <- QC.sublistOf [size, size + 1]
        pure (label, Set.fromList (earlier ++ itself ++ outside))
  Map.fromList <$> traverse referencesOf (zip labels (inits labels))

-- | 'orderByReferences' is upstream's @topoSort@ (topo-sort.hh at 2.24.9)
-- followed by the reversal @registerOutputs@ applies.  Over generated
-- graphs it finds a cycle exactly when the references hold one, an order
-- it returns lists every node once and after each node it references, and
-- a cycle it reports is closed by a real reference.  The fixed cases are
-- what upstream's @topoSort@ and that reversal give for the same graphs.
testOutputOrderIO :: IO [Bool]
testOutputOrderIO = do
  putStrLn "builder/output-order"
  let quickCheckPasses property = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      -- A generated graph as the map the walk takes: its roots are the
      -- nodes, and a reference may name a node outside them.
      asNodes (references, roots) =
        Map.fromList [(node, Set.fromList (Map.findWithDefault [] node references)) | node <- roots]
      -- The references the walk follows: between two distinct nodes.
      edgesWithin nodes =
        [(from, to) | (from, references) <- Map.toList nodes, to <- Set.toList references, to /= from, Map.member to nodes]
      successors nodes node = [to | (from, to) <- edgesWithin nodes, from == node]
      hasCycle nodes =
        any cyclic (Graph.stronglyConnComp [(node, node, successors nodes node) | node <- Map.keys nodes])
      cyclic (Graph.AcyclicSCC _) = False
      cyclic _ = True
      orderOf :: Map.Map Int (Set.Set Int) -> Either (ReferenceCycle Int) [(Int, Set.Set Int)]
      orderOf = orderByReferences id
      namedOrder :: [(Text, [Text])] -> Either (ReferenceCycle Text) [Text]
      namedOrder graph = map fst <$> orderByReferences Set.fromList (Map.fromList graph)
  sequence
    [ runTestM "orderByReferences finds a cycle exactly when the references hold one" $
        quickCheckPasses . QC.checkCoverage $
          QC.forAll (QC.frequency [(2, asNodes <$> genReferenceGraph), (1, genAcyclicReferences)]) $ \nodes ->
            QC.cover 25 (hasCycle nodes) "with a cycle" . QC.cover 25 (not (hasCycle nodes)) "without one" $
              either (const True) (const False) (orderOf nodes) QC.=== hasCycle nodes,
      runTestM "orderByReferences lists every node once, after each node it references" $
        quickCheckPasses $
          QC.forAll genAcyclicReferences $ \nodes -> case orderOf nodes of
            Left found -> QC.counterexample ("reported a cycle in an acyclic graph: " <> show found) False
            Right order ->
              let position = Map.fromList (zip (map fst order) [0 :: Int ..])
                  before from to = (<) <$> Map.lookup to position <*> Map.lookup from position
               in QC.conjoin
                    [ sort (map fst order) QC.=== Map.keys nodes,
                      Map.fromList order QC.=== nodes,
                      QC.counterexample "a node is listed before a node it references" (all (\(from, to) -> before from to == Just True) (edgesWithin nodes))
                    ],
      runTestM "a cycle orderByReferences reports is closed by a real reference" $
        quickCheckPasses . QC.checkCoverage $
          QC.forAll (asNodes <$> genReferenceGraph) $ \nodes -> QC.cover 40 (hasCycle nodes) "with a cycle" $ case orderOf nodes of
            Right _ -> QC.property True
            Left (ReferenceCycle node referrer) ->
              let reachable = runIdentity (closureUnder (Identity . successors nodes) [node])
               in QC.counterexample (show (node, referrer)) $
                    (referrer, node) `elem` edgesWithin nodes && Set.member referrer reachable,
      runTest "orderByReferences gives upstream's output order and cycle for fixed graphs" $
        assertEqual
          "orders"
          [ Left (ReferenceCycle "dev" "out"),
            Left (ReferenceCycle "b" "c"),
            Right ["c", "a", "b"],
            Right ["bin", "dev", "out"]
          ]
          [ namedOrder [("dev", ["out"]), ("out", ["dev"])],
            namedOrder [("a", ["b"]), ("b", ["c"]), ("c", ["b"])],
            namedOrder [("a", ["c"]), ("b", []), ("c", [])],
            namedOrder [("bin", ["gone"]), ("dev", ["bin"]), ("out", ["dev", "out"])]
          ]
    ]

-- | Outputs that reference each other in a cycle fail the build with
-- upstream's message (@registerOutputs@ in local-derivation-goal.cc at
-- 2.24.9, derivation-builder-impl.cc at 2.36.0) and leave nothing
-- registered, while a one-way reference between outputs and a
-- self-reference build and are recorded.  A rebuilt output referencing a
-- sibling registered before the build is no cycle even when the sibling's
-- discarded copy references it back, since upstream treats a registered
-- output as a leaf.  Every output is read before the outputs are ordered,
-- so one that nests too deeply for a NAR is refused for that whatever it
-- references.
testOutputCycleBuildIO :: IO [Bool]
testOutputCycleBuildIO = withTestShell $ \shell -> do
  putStrLn "builder/output-cycle"
  withTempStore $ \store -> do
    let sd = stDir store
        config = defaultBuildConfig sd
        pathText = T.pack . storePathToFilePath sd
        basename sp = spHash sp <> "-" <> spName sp
        hashOf = T.replicate 32
        -- A derivation with outputs dev and out, written to the store as
        -- the build driver writes what it builds, then built.
        buildTwo drvSP name devSP outSP script = do
          let drv =
                Derivation
                  { drvOutputs = [DerivationOutput "dev" devSP "" "", DerivationOutput "out" outSP "" ""],
                    drvInputDrvs = Map.empty,
                    drvInputSrcs = [],
                    drvPlatform = currentPlatform,
                    drvBuilder = TE.encodeUtf8 shell,
                    drvArgs = ["-c", script],
                    drvEnv = Map.union (Map.singleton "name" name) hostToolsEnv
                  }
          writeDrv store drv drvSP
          buildWithDeps config store drv drvSP
        referencesOf sp = Set.fromList <$> queryReferences (stDB store) sp
        cycleDrv = StorePath (hashOf "s") "cycle.drv"
        cycleDev = StorePath (hashOf "v") "cycle-dev"
        cycleOut = StorePath (hashOf "w") "cycle"
        deepDrv = StorePath (hashOf "m") "deep.drv"
        deepDev = StorePath (hashOf "n") "deep-dev"
        deepOut = StorePath (hashOf "p") "deep"
        -- The first node below the output's root that is too deep, and the
        -- same directories as the script names them.
        tooDeep = foldl' (</>) (storePathToFilePath sd deepDev) (replicate narMaxDepth "d")
        nested = BS.concat (replicate narMaxDepth "/d")
        onewayDrv = StorePath (hashOf "x") "oneway.drv"
        onewayDev = StorePath (hashOf "y") "oneway-dev"
        onewayOut = StorePath (hashOf "z") "oneway"
        leafFirstDrv = StorePath (hashOf "g") "leaf.drv"
        leafSecondDrv = StorePath (hashOf "h") "leaf.drv"
        leafDev = StorePath (hashOf "j") "leaf-dev"
        leafOut = StorePath (hashOf "k") "leaf"
    cycleResult <- buildTwo cycleDrv "cycle" cycleDev cycleOut "mkdir -p \"$out\" \"$dev\" && echo \"$dev\" > \"$out/dev\" && echo \"$out\" > \"$dev/out\""
    cycleValid <- mapM (isValid store) [cycleDev, cycleOut]
    cycleOnDisk <- mapM (Dir.doesPathExist . storePathToFilePath sd) [cycleDev, cycleOut]
    deepResult <- buildTwo deepDrv "deep" deepDev deepOut ("mkdir -p \"$out\" \"$dev" <> nested <> "\" && echo \"$dev\" > \"$out/dev\" && echo \"$out\" > \"$dev/out\"")
    deepOnDisk <- mapM (Dir.doesPathExist . storePathToFilePath sd) [deepDev, deepOut]
    onewayResult <- buildTwo onewayDrv "oneway" onewayDev onewayOut "mkdir -p \"$out\" \"$dev\" && echo \"$dev\" > \"$out/dev\" && echo \"$out\" > \"$out/self\" && echo \"$dev\" > \"$dev/self\""
    onewayRefs <- mapM referencesOf [onewayDev, onewayOut]
    leafFirst <- buildTwo leafFirstDrv "leaf" leafDev leafOut "mkdir -p \"$out\" \"$dev\" && echo first > \"$out/v\" && echo first > \"$dev/v\""
    deleted <- deleteNamed store (basename leafOut)
    leafSecond <- buildTwo leafSecondDrv "leaf" leafDev leafOut "mkdir -p \"$out\" \"$dev\" && echo \"$dev\" > \"$out/dev\" && echo \"$out\" > \"$dev/out\""
    leafValid <- mapM (isValid store) [leafDev, leafOut]
    leafRefs <- referencesOf leafOut
    let succeeded result = case result of
          BuildSuccess _ -> Pass
          BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
    sequence
      [ runTest "outputs referencing each other fail the build with upstream's message" $
          assertEqual
            "result"
            (failedText ("cycle detected in build of '/nix/store/" <> hashOf "s" <> "-cycle.drv' in the references of output 'dev' from output 'out'") 1)
            cycleResult,
        runTest "outputs referencing each other leave nothing registered or in the store" $
          assertEqual "valid, on disk" ([False, False], [False, False]) (cycleValid, cycleOnDisk),
        runTest "outputs referencing each other, one of them nested too deeply for a NAR, are refused for the depth and leave nothing" $
          assertEqual
            "result"
            (failedText ("build exception: path '" <> T.pack tooDeep <> "' exceeds maximum NAR directory depth of " <> T.pack (show narMaxDepth)) 1)
            deepResult
            `andThen` assertEqual "on disk" [False, False] deepOnDisk,
        runTest "a one-way reference between outputs and self-references build" $ succeeded onewayResult,
        runTest "a one-way reference between outputs and self-references are recorded" $
          assertEqual
            "dev's and out's references"
            [Set.fromList [pathText onewayDev], Set.fromList [pathText onewayDev, pathText onewayOut]]
            onewayRefs,
        runTest "a rebuilt output referencing a registered sibling that references it back builds" $
          case (leafFirst, deleted, leafSecond) of
            (BuildSuccess _, Right outcome, BuildSuccess _)
              | not (doRowRemoved outcome) -> Fail "the setup did not unregister out"
              | otherwise -> assertEqual "valid, out's references" ([True, True], Set.fromList [pathText leafDev]) (leafValid, leafRefs)
            (_, _, BuildFailure msg code) -> Fail ("the rebuild failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
            _ -> Fail "the setup did not reach a registered dev and an unregistered out",
        -- dev is valid when leaf is rebuilt, so leaf names dev's scratch path
        -- until it is rewritten, which gives the file that names it a new
        -- time.
        runTestM "an output is registered canonical, and so is one rewritten to name its registered sibling" $
          foldr andThen Pass
            <$> traverse
              (uncurry canonicalAs)
              [ (0o555, storePathToFilePath sd onewayOut),
                (0o444, storePathToFilePath sd onewayOut </> "self"),
                (0o555, storePathToFilePath sd leafOut),
                (0o444, storePathToFilePath sd leafOut </> "dev")
              ]
      ]

-- | Each output a build registers is signed with the key in every file
-- @secret-key-files@ names, over the output's fingerprint, a fixed output
-- among them, as upstream signs each output it builds (@registerOutputs@
-- in derivation-builder-impl.cc and @Store::signPathInfo@ in store-api.cc
-- at 2.36.0).  Upstream reads the files once the builder has ended well,
-- as it signs an output, after it refuses a flat fixed output's form and
-- before it refuses a fixed output's hash: a file that holds no key fails
-- a build with upstream's error and leaves its output not valid, but not
-- a build whose builder failed, and it fails a fixed output whose hash is
-- wrong before the hash is refused.  A check that finds a valid output the
-- same marks it ultimately trusted and signs it, reading the files then,
-- or with none only marks it, unless it is ultimately trusted already,
-- when it reads none.  A check that finds the first of two outputs the
-- same and the second different fails, and leaves the first ultimately
-- trusted and signed and the second as it was.
testSignedBuildIO :: IO [Bool]
testSignedBuildIO = withTestShell $ \shell -> do
  putStrLn "builder/signed-outputs"
  tmpBase <- getTemporaryDirectory
  let keyDir = tmpBase </> "nova-nix-test-signed-build-keys"
      keyFile name contents = do
        let path = keyDir </> name
        BS.writeFile path contents
        argumentBytes path >>= maybe (ioError (userError ("'" <> path <> "' has no spelling as bytes"))) pure
  bracket_ (forceRemoveIfExists keyDir >> createDirectoryIfMissing True keyDir) (forceRemoveIfExists keyDir) $
    withTempStore $ \store -> do
      keys <- traverse generateSecretKey ["build.example.org-1", "build.example.org-2"]
      files <- traverse (\(number, key) -> keyFile ("key-" <> show number) (renderSecretKey key)) (zip [1 :: Int ..] keys)
      corrupt <- keyFile "corrupt" "not a key\n"
      let sd = stDir store
          signingWith keyFiles = (defaultBuildConfig sd) {bcSecretKeyFiles = keyFiles}
          hashOf = T.replicate 32
          selfSP = StorePath (hashOf "a") "signed"
          fixedSP = StorePath (hashOf "b") "signed-fixed"
          refusedSP = StorePath (hashOf "c") "refused"
          failingSP = StorePath (hashOf "e") "failing"
          mismatchSP = StorePath (hashOf "f") "mismatch"
          flatExecSP = StorePath (hashOf "g") "flat-exec"
          checkedSP = StorePath (hashOf "h") "checked"
          trustedSP = StorePath (hashOf "i") "checked-trusted"
          untrustedSP = StorePath (hashOf "j") "checked-untrusted"
          keylessSP = StorePath (hashOf "k") "checked-keyless"
          firstSP = StorePath (hashOf "l") "checked-first"
          secondSP = StorePath (hashOf "m") "checked-second"
          printing sp = mkTestBuildDrv shell sp "printf built > \"$out\""
          -- Outputs first and second, the second holding the word given.
          twoOutputs word =
            (printing firstSP)
              { drvOutputs = [DerivationOutput "first" firstSP "" "", DerivationOutput "second" secondSP "" ""],
                drvArgs = ["-c", "printf built > \"$first\" && printf " <> word <> " > \"$second\""]
              }
          -- Valid paths that are not ultimately trusted: the outputs a
          -- build makes in a store of its own, added here as paths that
          -- reached the store other than by their build are.  Nothing, or
          -- why the build failed.
          addedUnbuilt drv paths = do
            let scratchRoot = keyDir </> "scratch"
                scratchDir = StoreDir (scratchRoot </> "store")
            forceRemoveIfExists scratchRoot
            createDirectoryIfMissing True scratchRoot
            built <- bracket (openStore testLogger scratchDir) closeStore $ \scratch -> buildDerivation (defaultBuildConfig scratchDir) scratch drv testDrvPath
            case built of
              BuildSuccess _ -> Nothing <$ for_ paths (\sp -> addToStore store (storePathToFilePath scratchDir sp) sp Nothing [])
              failure -> pure (Just failure)
          trustOf sp = fmap (\info -> (piUltimate info, piSignatures info)) <$> queryPathInfo (stDB store) sp
          fixedDrv sp = mkFixedOutputDrv shell sp "printf 'fixed output payload\\n' > $out" "sha256"
          payloadDigest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "fixed output payload\n")
          corruptReport = "\n" <> T.singleton '\x2026' <> " while decoding key named ''\n\nerror: key is corrupt"
          -- The key names of a valid path's signatures, whether each
          -- verifies under its key's public key over the path's
          -- fingerprint as it is recorded with the references given, and
          -- its references.
          signatures sp refs = do
            info <- queryPathInfo (stDB store) sp
            recorded <- queryReferences (stDB store) sp
            pure $ flip fmap info $ \pathInfo ->
              let sigs = Set.toAscList (piSignatures pathInfo)
                  signed = fingerprintNarInfo sp (piNarHash pathInfo) (piNarSize pathInfo) refs
                  verifies key sig = either (const False) (\publicKey -> Signing.verify publicKey signed (TE.decodeLatin1 (renderSignature sig))) (Signing.parsePublicKey (TE.decodeLatin1 (renderPublicKey key)))
               in (map sigKeyName sigs, zipWith verifies keys sigs, recorded)
          succeeded result = case result of
            BuildSuccess _ -> Pass
            BuildFailure msg code -> Fail ("build failed (exit " <> T.pack (show code) <> "): " <> bytesText msg)
      selfBuilt <- buildDerivation (signingWith files) store (mkTestBuildDrv shell selfSP "echo \"$out\" > \"$out\"") testDrvPath
      selfSigned <- signatures selfSP [selfSP]
      fixedBuilt <- buildDerivation (signingWith files) store (fixedDrv fixedSP payloadDigest) testDrvPath
      fixedSigned <- signatures fixedSP []
      refused <- buildDerivation (signingWith (files ++ [corrupt])) store (mkTestBuildDrv shell refusedSP "echo built > \"$out\"") testDrvPath
      refusedValid <- isValid store refusedSP
      refusedOnDisk <- Dir.doesPathExist (storePathToFilePath sd refusedSP)
      failing <- buildDerivation (signingWith [corrupt]) store (mkTestBuildDrv shell failingSP "exit 1") testDrvPath
      mismatched <- buildDerivation (signingWith [corrupt]) store (fixedDrv mismatchSP (T.replicate 64 "0")) testDrvPath
      mismatchValid <- isValid store mismatchSP
      checkedAdded <- addedUnbuilt (printing checkedSP) [checkedSP]
      checkedBefore <- fmap piUltimate <$> queryPathInfo (stDB store) checkedSP
      checked <- checkNamed (signingWith files) store (printing checkedSP) testDrvPath ("out" :| [])
      checkedAfter <- fmap piUltimate <$> queryPathInfo (stDB store) checkedSP
      checkedSigned <- signatures checkedSP []
      trustedBuilt <- buildDerivation (defaultBuildConfig sd) store (printing trustedSP) testDrvPath
      trustedChecked <- checkNamed (signingWith [corrupt]) store (printing trustedSP) testDrvPath ("out" :| [])
      trustedSigned <- signatures trustedSP []
      untrustedAdded <- addedUnbuilt (printing untrustedSP) [untrustedSP]
      untrustedChecked <- checkNamed (signingWith [corrupt]) store (printing untrustedSP) testDrvPath ("out" :| [])
      untrustedRow <- trustOf untrustedSP
      keylessAdded <- addedUnbuilt (printing keylessSP) [keylessSP]
      keylessChecked <- checkNamed (defaultBuildConfig sd) store (printing keylessSP) testDrvPath ("out" :| [])
      keylessRow <- trustOf keylessSP
      pairAdded <- addedUnbuilt (twoOutputs "one") [firstSP, secondSP]
      pairChecked <- buildWithDeps ((signingWith files) {bcMode = Realise.BuildCheck}) store (twoOutputs "two") testDrvPath
      firstSigned <- signatures firstSP []
      firstTrust <- fmap fst <$> trustOf firstSP
      secondRow <- trustOf secondSP
      built <-
        sequence
          [ runTest "an output referencing itself builds under two key files" (succeeded selfBuilt),
            runTest "an output is signed by the key in each file secret-key-files names, over its fingerprint" $
              assertEqual "names, verified, references" (Just (["build.example.org-1", "build.example.org-2"], [True, True], [T.pack (storePathToFilePath sd selfSP)])) selfSigned,
            runTest "a fixed output builds under two key files" (succeeded fixedBuilt),
            runTest "a fixed output is signed by the key in each file as well" $
              assertEqual "names, verified, references" (Just (["build.example.org-1", "build.example.org-2"], [True, True], [])) fixedSigned,
            runTest "a key file that holds no key fails the build with upstream's error, its trace above it, and leaves nothing registered or in the store" $
              assertEqual "result, valid, on disk" (failedText corruptReport 1, False, False) (refused, refusedValid, refusedOnDisk),
            runTest "a build whose builder fails reports the builder's failure, its key files not read" $
              assertEqual "result" (failedText (exitedMessage testDrvPath 1 [failingSP]) 1) failing,
            runTest "a fixed output of the wrong hash fails for a key file that holds no key, read before the hash is refused" $
              assertEqual "result, valid" (failedText corruptReport 1, False) (mismatched, mismatchValid)
          ]
      -- The Windows shell's chmod sets no exec stream.
      flatFormed <-
        if SI.os == "mingw32"
          then [] <$ putStrLn "  SKIP  a flat fixed output that is executable is made with a POSIX shell's chmod"
          else do
            result <- buildDerivation (signingWith [corrupt]) store (mkFixedOutputDrv shell flatExecSP "printf 'fixed output payload\\n' > $out && chmod +x $out" "sha256" payloadDigest) testDrvPath
            sequence
              [ runTest "a flat fixed output that is executable is refused for its form before a key file that holds no key is read" $
                  case result of
                    BuildFailure msg 1 | flatOutputRefusal `T.isInfixOf` bytesText msg -> Pass
                    other -> Fail ("expected upstream's refusal of the output's form, got: " <> T.pack (show other))
              ]
      checks <-
        sequence
          [ runTest "a check that finds the same a valid output not built here marks it ultimately trusted and signs it with each key" $
              assertEqual
                "added, before, check, after, signatures"
                (Nothing, Just NotUltimate, Right Realise.OutputsMatch, Just Ultimate, Just (["build.example.org-1", "build.example.org-2"], [True, True], []))
                (checkedAdded, checkedBefore, checked, checkedAfter, checkedSigned),
            runTest "a check of an ultimately trusted output reads no key file, so one that holds no key does not fail it" $
              assertEqual "build, check, signatures" (BuildSuccess trustedSP, Right Realise.OutputsMatch, Just ([], [], [])) (trustedBuilt, trustedChecked, trustedSigned),
            runTest "a check of an output not built here fails with upstream's error for a key file that holds no key, and the output stays as it was" $
              assertEqual
                "added, check, row"
                (Nothing, Left (Realise.BuildThrew (TE.encodeUtf8 corruptReport)), Just (NotUltimate, Set.empty))
                (untrustedAdded, untrustedChecked, untrustedRow),
            runTest "a check with no key file marks a valid output not built here that it finds the same ultimately trusted, unsigned" $
              assertEqual "added, check, row" (Nothing, Right Realise.OutputsMatch, Just (Ultimate, Set.empty)) (keylessAdded, keylessChecked, keylessRow),
            runTest "a check whose first output is the same and second differs leaves the first ultimately trusted and signed, and fails with status 104" $
              assertEqual
                "added, check, first, first signatures, second"
                ( Nothing,
                  failedText ("derivation '" <> storePathToText defaultStoreDir testDrvPath <> "' may not be deterministic: output \"" <> T.pack (storePathToFilePath sd secondSP) <> "\" differs") 104,
                  Just Ultimate,
                  Just (["build.example.org-1", "build.example.org-2"], [True, True], []),
                  Just (NotUltimate, Set.empty)
                )
                (pairAdded, pairChecked, firstTrust, firstSigned, secondRow)
          ]
      pure (built ++ flatFormed ++ checks)

-- ---------------------------------------------------------------------------
-- Tests: NAR and hash known-answer vectors
-- ---------------------------------------------------------------------------

-- | Which derivations this machine will spawn, and how.
--
-- The distinction that matters is between two answers: a derivation for
-- this platform needs no launcher, and a derivation for another platform
-- with no launcher configured is not the same thing.
testExecWrapper :: IO [Bool]
testExecWrapper = do
  putStrLn "builder/exec-wrapper"
  sequence
    [ runTest "a derivation for this platform is spawned directly" $
        assertEqual
          "native"
          SpawnNative
          (execWrapperFor (wrapperConfig [(platformToText foreignPlatform, "/usr/bin/wine")]) (drvFor currentPlatform)),
      runTest "a configured foreign system spawns through its launcher" $
        assertEqual
          "wrapped"
          (SpawnThrough "/usr/bin/wine")
          (execWrapperFor (wrapperConfig [(platformToText foreignPlatform, "/usr/bin/wine")]) (drvFor foreignPlatform)),
      -- The finding this exists for: without a distinct answer here, a
      -- foreign builder was spawned natively and failed in the loader,
      -- after the whole closure had already been realized.
      runTest "an unconfigured foreign system is refused, not spawned" $
        assertEqual
          "unsupported"
          (SpawnUnsupported (platformToText foreignPlatform))
          (execWrapperFor (wrapperConfig []) (drvFor foreignPlatform)),
      runTest "a derivation for an extra platform spawns natively, whatever launchers are configured" $
        assertEqual
          "extra"
          [SpawnNative, SpawnNative, SpawnNative]
          [ spawnFor X86_64_Windows (runningToo [I686_Windows] []) (drvFor I686_Windows),
            spawnFor X86_64_Windows (runningToo [I686_Windows] [("i686-windows", "/usr/bin/wine")]) (drvFor I686_Windows),
            spawnFor X86_64_Linux (runningToo [OtherPlatform "riscv64-linux"] []) (drvFor (OtherPlatform "riscv64-linux"))
          ],
      runTest "a derivation for a system that is no extra platform is refused or launched like any foreign system" $
        assertEqual
          "foreign"
          [SpawnUnsupported "i686-windows", SpawnThrough "/usr/bin/wine", SpawnUnsupported "i686-linux"]
          [ spawnFor X86_64_Linux (runningToo [I686_Linux] []) (drvFor I686_Windows),
            spawnFor X86_64_Linux (runningToo [I686_Linux] [("i686-windows", "/usr/bin/wine")]) (drvFor I686_Windows),
            spawnFor Aarch64_Darwin (runningToo [] []) (drvFor I686_Linux)
          ],
      -- The name is upstream's own, so it is the setting and not an
      -- append to one named platforms.
      runTest "extra-platforms replaces its default, and extra-extra-platforms adds to it" $
        let resolved assignments = ncExtraPlatforms <$> Config.resolveConfig [Config.ConfigAssignment name value | (name, value) <- assignments]
         in assertEqual "unset" (Right (Config.StringSetValue Config.KeepsDefault Set.empty)) (resolved [])
              `andThen` assertEqual "plain" (Right (Config.StringSetValue Config.ReplacesDefault (Set.fromList ["a-b", "c-d"]))) (resolved [("extra-platforms", "c-d a-b")])
              `andThen` assertEqual "extra-" (Right (Config.StringSetValue Config.KeepsDefault (Set.fromList ["a-b"]))) (resolved [("extra-extra-platforms", "a-b")])
              `andThen` assertEqual "no such setting" (Right (Config.StringSetValue Config.KeepsDefault Set.empty)) (resolved [("platforms", "a-b")]),
      -- The system string is the derivation's own spelling, matched
      -- exactly.  The documentation once named a different one, which
      -- parsed, stored, and then never matched anything.
      runTest "SYSTEM=PATH splits at the first separator" $
        assertEqual
          "specs"
          (Right (Map.fromList [("x86_64-windows", "/usr/bin/wine"), ("aarch64-linux", "/opt/qemu=static/qemu")]))
          (execWrapperConfig ["x86_64-windows=/usr/bin/wine", "aarch64-linux=/opt/qemu=static/qemu"]),
      runTest "no specs is an empty map, not an error" $
        assertEqual "empty" (Right Map.empty) (execWrapperConfig []),
      runTest "a spec missing either half is rejected" $
        assertEqual
          "malformed"
          (replicate 4 True)
          (map (either (const True) (const False) . execWrapperConfig . pure) ["wine", "=wine", "x86_64-windows=", ""]),
      -- Last-one-wins would run a build through a launcher the operator
      -- did not think they had asked for.
      runTest "naming one system twice is rejected" $
        assertEqual
          "duplicate"
          (Left "--exec-wrapper names x86_64-windows twice")
          (execWrapperConfig ["x86_64-windows=/usr/bin/wine", "x86_64-windows=/usr/bin/wine64"]),
      runTest "a launcher keyed on any other spelling does not match" $
        assertEqual
          "near-miss keys"
          (replicate 3 (SpawnUnsupported (platformToText foreignPlatform)))
          ( [ execWrapperFor (wrapperConfig [(key, "/usr/bin/wine")]) (drvFor foreignPlatform)
            | key <- ["x86-windows", "windows", T.toUpper (platformToText foreignPlatform)]
            ]
          )
    ]
  where
    -- Some platform this test is not running on, so "foreign" is foreign
    -- whichever host runs the suite.
    foreignPlatform =
      if currentPlatform == X86_64_Windows then X86_64_Linux else X86_64_Windows
    wrapperConfig = runningToo []
    runningToo platforms entries =
      (defaultBuildConfig (StoreDir "/nix/store")) {bcExtraPlatforms = Set.fromList platforms, bcExecWrappers = Map.fromList entries}
    drvFor platform =
      Derivation
        { drvOutputs = [DerivationOutput "out" (StorePath (T.replicate 32 "a") "spawn") "" ""],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = platform,
          drvBuilder = "/bin/sh",
          drvArgs = [],
          drvEnv = Map.empty
        }

testFetchMirrors :: IO [Bool]
testFetchMirrors = do
  putStrLn "builder/fetch-mirrors"
  sequence
    [ runTest "fetch URLs preserve the legacy single URL" $
        assertEqual
          "url"
          (Right ("https://a/file%20name" :| []))
          (fetchUrlsFromEnv (Map.singleton "url" "https://a/file%20name")),
      runTest "fetch URLs prefer the explicit ordered list" $
        assertEqual
          "urls"
          (Right ("https://a" :| ["https://b"]))
          (fetchUrlsFromEnv (Map.fromList [("url", "https://ignored"), ("urls", "  https://a\t https://b\n")])),
      runTest "fetch URLs preserve non-ASCII whitespace within a URL" $
        let url = "https://a/has\xA0space"
         in assertEqual
              "non-ASCII URL"
              (Right (url :| ["https://b"]))
              (fetchUrlsFromEnv (Map.singleton "urls" (TE.encodeUtf8 (url <> " https://b")))),
      runTest "fetch URLs reject missing, empty and invalid UTF-8 inputs" $
        assertEqual
          "invalid"
          (replicate 5 True)
          ( map
              (either (const True) (const False) . fetchUrlsFromEnv)
              [Map.empty, Map.singleton "url" "", Map.fromList [("urls", " "), ("url", "https://ignored")], Map.singleton "url" (BS.pack [255]), Map.singleton "urls" (BS.pack [255])]
          ),
      runTestM "mirror policy retries timeout and hash failures in order" $ do
        calls <- newIORef []
        let attempt url = do
              atomicModifyIORef' calls (\seen -> (seen ++ [url], ()))
              pure $ case url of
                "slow" -> Left ("download timeout" :: Text)
                "corrupt" -> Left "hash mismatch"
                _ -> Right ("verified" :: Text)
        result <- tryFetchUrlsWith attempt ("slow" :| ["corrupt", "good", "unused"])
        seen <- readIORef calls
        pure (assertEqual "ordered attempts" (Right "verified", ["slow", "corrupt", "good"]) (result, seen)),
      runTestM "mirror policy returns every failure in order" $ do
        result <- tryFetchUrlsWith (pure . Left) ("first failure" :| ["second failure"])
        pure (assertEqual "failures" (Left ("first failure" :| ["second failure"]) :: Either (NonEmpty Text) ()) result),
      runTestM "mirror policy does not evaluate candidates after success" $ do
        let attempt "good" = pure (Right "good")
            attempt _ = fail "unused mirror attempted"
        result <- tryFetchUrlsWith attempt ("good" :| ["unused"])
        pure (assertEqual "first success" (Right "good" :: Either (NonEmpty Text) Text) result),
      -- The per-URL retry policy, with its effects injected: upstream's five
      -- attempts and its waits (computeRetryDelayMs in filetransfer.cc at
      -- 2.36.0), spent on transient failures only.
      runTest "the wait before a retry is the delay doubled up to the ceiling, with a Retry-After as its floor, drawn from the floor to both together" $
        let fixed = defaultTransferPolicy {tpJitter = Unjittered}
         in assertEqual
              "fixed"
              ([(100, 100), (200, 200), (400, 400), (800, 800)], (5000, 5000), (10000, 10000), (60000, 60000), (30000, 30000))
              ( map (\retry -> retryDelayBounds fixed retry NotRateLimited Nothing) [1 .. 4],
                retryDelayBounds fixed 1 RateLimited Nothing,
                retryDelayBounds fixed 2 RateLimited Nothing,
                retryDelayBounds fixed 40 NotRateLimited Nothing,
                retryDelayBounds fixed 1 NotRateLimited (Just 30000)
              )
              `andThen` assertEqual
                "jittered"
                ((0, 100), (0, 400), (30000, 30100), (maxBound, maxBound))
                ( retryDelayBounds defaultTransferPolicy 1 NotRateLimited Nothing,
                  retryDelayBounds defaultTransferPolicy 3 NotRateLimited Nothing,
                  retryDelayBounds defaultTransferPolicy 1 NotRateLimited (Just 30000),
                  retryDelayBounds defaultTransferPolicy 1 NotRateLimited (Just maxBound)
                ),
      -- The bounds over every policy, retry and floor: the floor is the
      -- least a wait is, which the ceiling never lowers; with jitter the
      -- draw runs from it up to the doubled delay more, which is at most
      -- the ceiling; and without jitter both bounds are the longer of
      -- the two.  The doubling stops at 2^31, so a delay of 1 with no
      -- ceiling reaches that on any later retry.
      runTestM "the bounds of a wait hold for every policy" $ do
        let genPolicy = TransferPolicy <$> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary <*> QC.elements [Jittered, Unjittered] <*> pure defaultTransferTimeouts
            holds (policy, retry, rateLimit, floorMs) =
              let (lo, hi) = retryDelayBounds policy retry rateLimit floorMs
                  least = fromMaybe 0 floorMs
                  base = case rateLimit of
                    RateLimited -> tpRateLimitedDelayMs policy
                    NotRateLimited -> tpDelayMs policy
                  backoff = min (tpMaxDelayMs policy) (fromInteger (min (toInteger (maxBound :: Word32)) (toInteger base * 2 ^ (min (max 1 retry - 1) 31 :: Word32))))
               in case tpJitter policy of
                    Jittered -> lo == least && toInteger hi == min (toInteger (maxBound :: Word32)) (toInteger least + toInteger backoff)
                    Unjittered -> lo == hi && lo == max least backoff
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} (QC.forAll ((,,,) <$> genPolicy <*> QC.arbitrary <*> QC.elements [RateLimited, NotRateLimited] <*> QC.arbitrary) holds)
        pure
          ( (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
              `andThen` assertEqual
                "the doubling's end"
                [(2 ^ (31 :: Int), 2 ^ (31 :: Int)), (2 ^ (31 :: Int), 2 ^ (31 :: Int)), (1, 1)]
                [ retryDelayBounds (TransferPolicy 5 1 1 maxBound Unjittered defaultTransferTimeouts) 40 NotRateLimited Nothing,
                  retryDelayBounds (TransferPolicy 5 1 1 maxBound Unjittered defaultTransferTimeouts) 32 NotRateLimited Nothing,
                  retryDelayBounds (TransferPolicy 5 1 1 maxBound Unjittered defaultTransferTimeouts) 0 NotRateLimited Nothing
                ]
          ),
      runTest "a Retry-After reads as seconds or an HTTP date, and asks for the seconds until the date, none once it has passed" $
        let at = posixSecondsToUTCTime
         in assertEqual
              "read"
              [Just (RetryAfterSeconds 120), Just (RetryAfterSeconds 7), Nothing, Nothing, Nothing, Just (RetryAfterDate (at 1445412480)), Just (RetryAfterDate (at 1445412480)), Just (RetryAfterDate (at 1445412480))]
              (map retryAfterHeader ["120", " 7 ", "-1", "4294967296", "soon", "Wed, 21 Oct 2015 07:28:00 GMT", "Wednesday, 21-Oct-15 07:28:00 GMT", "Wed Oct 21 07:28:00 2015"])
              `andThen` assertEqual
                "signed"
                [Just (RetryAfterSeconds 2), Nothing, Nothing, Nothing]
                (map retryAfterHeader ["+2", "+", "-0", "++2"])
              `andThen` assertEqual
                "milliseconds"
                [5000, maxBound, 90000, 0]
                [ retryAfterMs (at 1000.7) (RetryAfterSeconds 5),
                  retryAfterMs (at 1000.7) (RetryAfterSeconds maxBound),
                  retryAfterMs (at 1000.7) (RetryAfterDate (at 1090)),
                  retryAfterMs (at 1000.7) (RetryAfterDate (at 900))
                ],
      runTestM "retry policy retries a transient failure, at its hint's wait, until it succeeds" $ do
        calls <- newIORef (0 :: Int)
        sleeps <- newIORef []
        warnings <- newIORef []
        let effects =
              RetryEffects
                { reSleepMs = \ms -> atomicModifyIORef' sleeps (\seen -> (seen ++ [ms], ())),
                  reDraw = pure . snd,
                  reNow = pure (posixSecondsToUTCTime 0),
                  reWarn = \msg -> atomicModifyIORef' warnings (\seen -> (seen ++ [msg], ()))
                }
            throttled = RetryHint RateLimited (Just (RetryAfterSeconds 2))
            attempt = do
              n <- atomicModifyIORef' calls (\c -> (c + 1, c + 1))
              pure $ case n of
                1 -> Left (Subst.TransientFailure throttled "unable to download 'u': HTTP error 503")
                2 -> Left (Subst.TransientFailure noRetryHint "unable to download 'u': HTTP error 500")
                _ -> Right ("verified" :: Text)
        result <- retryTransient defaultTransferPolicy effects attempt
        seenSleeps <- readIORef sleeps
        seenWarnings <- readIORef warnings
        pure
          ( assertEqual
              "two retries"
              (Right "verified", [7000, 200], ["unable to download 'u': HTTP error 503; retrying in 7000 ms (attempt 1/5)", "unable to download 'u': HTTP error 500; retrying in 200 ms (attempt 2/5)"])
              (result, seenSleeps, seenWarnings)
          ),
      runTestM "retry policy gives up after five attempts" $ do
        calls <- newIORef (0 :: Int)
        sleeps <- newIORef []
        let effects = RetryEffects {reSleepMs = \ms -> atomicModifyIORef' sleeps (\seen -> (seen ++ [ms], ())), reDraw = pure . snd, reNow = pure (posixSecondsToUTCTime 0), reWarn = \_ -> pure ()}
            attempt = atomicModifyIORef' calls (\c -> (c + 1, ())) >> pure (Left (Subst.TransientFailure noRetryHint "timeout") :: Either Subst.AttemptFailure ())
        result <- retryTransient defaultTransferPolicy effects attempt
        seenCalls <- readIORef calls
        seenSleeps <- readIORef sleeps
        pure (assertEqual "spent" (Left (Subst.TransientFailure noRetryHint "timeout"), 5, [100, 200, 400, 800]) (result, seenCalls, seenSleeps)),
      runTestM "retry policy does not retry a fatal failure" $ do
        calls <- newIORef (0 :: Int)
        let effects = RetryEffects {reSleepMs = \_ -> fail "slept on a fatal failure", reDraw = \_ -> fail "drew on a fatal failure", reNow = fail "read the clock on a fatal failure", reWarn = \_ -> fail "warned on a fatal failure"}
            attempt = atomicModifyIORef' calls (\c -> (c + 1, ())) >> pure (Left (Subst.FatalFailure "HTTP 404") :: Either Subst.AttemptFailure ())
        result <- retryTransient defaultTransferPolicy effects attempt
        seenCalls <- readIORef calls
        pure (assertEqual "once" (Left (Subst.FatalFailure "HTTP 404"), 1) (result, seenCalls)),
      -- The classification tables, against upstream's (filetransfer.cc at
      -- 2.36.0): which statuses and which client failures a retry can
      -- outlive, and what a response tells the retry after it.
      runTest "status classification matches upstream's transfer layer" $
        let transient status = case responseFailure "u" (errorResponse status [] "") of
              Subst.TransientFailure _ _ -> True
              Subst.FatalFailure _ -> False
         in assertEqual
              "classes"
              (replicate 6 True, replicate 10 False)
              ( map transient [HTTP.status408, HTTP.status429, HTTP.status500, HTTP.status502, HTTP.status503, HTTP.status504],
                map transient [HTTP.status404, HTTP.status410, HTTP.status401, HTTP.status403, HTTP.status407, HTTP.status400, HTTP.status418, HTTP.status501, HTTP.status505, HTTP.status511]
              ),
      runTest "status verdicts follow upstream's FileTransfer::Error, in its order" $
        assertEqual
          "verdicts"
          ([NotFound, NotFound, Unauthorized, Forbidden, Unauthorized] ++ replicate 5 Misc ++ replicate 6 Transient)
          ( map
              (`responseError` "")
              [ HTTP.status404,
                HTTP.status410,
                HTTP.status401,
                HTTP.status403,
                HTTP.status407,
                HTTP.status400,
                HTTP.status418,
                HTTP.status501,
                HTTP.status505,
                HTTP.status511,
                HTTP.status408,
                HTTP.status429,
                HTTP.status500,
                HTTP.status502,
                HTTP.status503,
                HTTP.status504
              ]
          ),
      runTest "an S3 error code a retry can outlive is transient on the statuses S3 sends one with, read as upstream's pattern reads it" $
        let document code = "<?xml version=\"1.0\"?><Error><Code>" <> code <> "</Code><Message>m</Message></Error>"
         in assertEqual
              "verdicts"
              [Transient, Transient, Transient, Misc, NotFound, Forbidden]
              [ responseError HTTP.status400 (document "SlowDown"),
                responseError HTTP.status403 (document "RequestTimeTooSkewed"),
                responseError HTTP.status500 (document "InternalError"),
                responseError HTTP.status400 (document "AccessDenied"),
                responseError HTTP.status404 (document "SlowDown"),
                responseError HTTP.status403 "<Code>SlowDown</Code>"
              ]
              `andThen` assertEqual
                "codes"
                [Just "SlowDown", Nothing, Nothing, Just "B"]
                [ s3ErrorCode HTTP.status503 "<Error><Code>A</Code><Code>SlowDown</Code></Error>",
                  s3ErrorCode HTTP.status503 "<Error><Code></Code></Error>",
                  s3ErrorCode HTTP.status502 (document "SlowDown"),
                  s3ErrorCode HTTP.status400 "<Error><Code>B</Code><Code></Code>"
                ],
      runTest "a 429 or a 503 waits at the rate-limited delay, and any failed response's Retry-After is its floor" $
        let hint status headers = case responseFailure "u" (errorResponse status headers "") of
              Subst.TransientFailure given _ -> Just given
              Subst.FatalFailure _ -> Nothing
         in assertEqual
              "hints"
              [ Just (RetryHint RateLimited Nothing),
                Just (RetryHint RateLimited (Just (RetryAfterSeconds 30))),
                Just (RetryHint RateLimited (Just (RetryAfterSeconds 30))),
                Just (RetryHint RateLimited (Just (RetryAfterSeconds 1))),
                Just (RetryHint NotRateLimited (Just (RetryAfterSeconds 5))),
                Nothing
              ]
              [ hint HTTP.status429 [],
                hint HTTP.status503 [("Retry-After", "nonsense"), ("Retry-After", "30")],
                hint HTTP.status503 [("Retry-After", "30"), ("Retry-After", "nonsense")],
                hint HTTP.status503 [("Retry-After", "2"), ("Retry-After", "1")],
                hint HTTP.status500 [("Retry-After", "5")],
                hint HTTP.status404 [("Retry-After", "5")]
              ],
      -- What 2.24.9, 2.34.9 and 2.36.0 print for each body, observed: a
      -- body under 1024 bytes or holding <html> is shown, its trailing
      -- whitespace cut, and no other is.
      runTest "a failed response is told in upstream's words, with its body as upstream shows one" $
        let told status body = attemptFailureMessage (responseFailure "http://h/x" (errorResponse status [] body))
            unable = "unable to download 'http://h/x': HTTP error "
            page = "<html>" <> BS8.replicate 2000 'y' <> "</html>\n\n"
         in assertEqual
              "messages"
              [ unable <> "404",
                unable <> "503\n\nresponse body:\n\nbusy",
                unable <> "404\n\nresponse body:\n\n" <> T.replicate 1023 "z",
                unable <> "404",
                unable <> "404",
                unable <> "404\n\nresponse body:\n\n<html>" <> T.replicate 2000 "y" <> "</html>",
                unable <> "404\n\nresponse body:\n\n",
                unable <> "404\n\nresponse body:\n\n\n lead"
              ]
              [ told HTTP.status404 "",
                told HTTP.status503 "busy\r\n",
                told HTTP.status404 (BS8.replicate 1023 'z'),
                told HTTP.status404 (BS8.replicate 1024 'z'),
                told HTTP.status404 (BS8.replicate 2000 'x'),
                told HTTP.status404 page,
                told HTTP.status404 "  \n\t",
                told HTTP.status404 "\n lead \n"
              ],
      -- Upstream retries no timeout.
      runTest "exception classification retries transport failures only, and no timeout" $
        let transient err = case fetchExceptionFailure "u" err of
              Subst.TransientFailure _ _ -> True
              Subst.FatalFailure _ -> False
            request = HTTP.defaultRequest
         in assertEqual
              "classes"
              (replicate 3 True, replicate 9 False)
              ( map
                  transient
                  [ HTTP.HttpExceptionRequest request (HTTP.ResponseBodyTooShort 100 5),
                    HTTP.HttpExceptionRequest request (HTTP.InternalException (toException connectionReset)),
                    HTTP.HttpExceptionRequest request (HTTP.ConnectionFailure (toException connectionReset))
                  ],
                map
                  transient
                  [ HTTP.InvalidUrlException "ftp://x" "Invalid scheme",
                    HTTP.HttpExceptionRequest request (HTTP.InvalidDestinationHost ""),
                    HTTP.HttpExceptionRequest request HTTP.TlsNotSupported,
                    HTTP.HttpExceptionRequest request (HTTP.TooManyRedirects []),
                    HTTP.HttpExceptionRequest request HTTP.ConnectionTimeout,
                    HTTP.HttpExceptionRequest request HTTP.ResponseTimeout,
                    HTTP.HttpExceptionRequest request (HTTP.ConnectionFailure (toException (ConnectTimedOut Connecting 15001))),
                    HTTP.HttpExceptionRequest request (HTTP.InternalException (toException (TransferTooSlow 300))),
                    HTTP.HttpExceptionRequest request (HTTP.InternalException (toException (TimedOutResponse HTTP.status200 "" (TransferTooSlow 300))))
                  ]
              ),
      -- curl's text and number for the failure, then what ran out, as
      -- upstream words a failure with no HTTP status; once a status has
      -- arrived, the status with curl's text, and a failed response's body
      -- as upstream shows one.
      runTest "a timeout fails the transfer in upstream's words" $
        let told content = case fetchExceptionFailure "u" (HTTP.HttpExceptionRequest HTTP.defaultRequest content) of
              Subst.FatalFailure message -> Just message
              Subst.TransientFailure _ _ -> Nothing
            internal failure = HTTP.InternalException (toException failure)
         in assertEqual
              "messages"
              [ Just "unable to download 'u': Timeout was reached (28) Connection timed out after 15001 milliseconds",
                Just "unable to download 'u': Timeout was reached (28) Resolving timed out after 1002 milliseconds",
                Just "unable to download 'u': Timeout was reached (28) Operation too slow. Less than 1 bytes/sec transferred the last 300 seconds",
                Just "unable to download 'u': HTTP error 200 (curl error: Timeout was reached)",
                Just "unable to download 'u': HTTP error 503 (curl error: Timeout was reached)\n\nresponse body:\n\nbusy"
              ]
              [ told (HTTP.ConnectionFailure (toException (ConnectTimedOut Connecting 15001))),
                told (HTTP.ConnectionFailure (toException (ConnectTimedOut Resolving 1002))),
                told (internal (TransferTooSlow 300)),
                told (internal (TimedOutResponse HTTP.status200 "" (TransferTooSlow 1))),
                told (internal (TimedOutResponse HTTP.status503 "busy\r\n" (TransferTooSlow 1)))
              ],
      -- Upstream fails a transfer whose socket its callback could not
      -- mark with the callback's failure, and never retries it.
      runTest "a socket that cannot be marked close-on-exec fails the transfer in upstream's words" $
        let unmarked = UnmarkedSocket (errnoToIOError "setCloseOnExec" eBADF Nothing Nothing)
            marking = if SI.os == "mingw32" then "changing handle inheritability" else "setting close-on-exec flag"
         in assertEqual
              "failure"
              (Just ("unable to download 'u': " <> marking <> ": Bad file descriptor"))
              ( case fetchExceptionFailure "u" (HTTP.HttpExceptionRequest HTTP.defaultRequest (HTTP.ConnectionFailure (toException unmarked))) of
                  Subst.FatalFailure message -> Just message
                  Subst.TransientFailure _ _ -> Nothing
              ),
      -- The attempt boundary: an IOException there is a failure writing
      -- the output, and an asynchronous exception is never caught.
      runTestM "a failure writing the download is fatal" $ do
        outcome <- throwIO (userError "disk full") `catches` transferFailureHandlers "u" :: IO (Either Subst.AttemptFailure ())
        pure $ case outcome of
          Left (Subst.FatalFailure _) -> Pass
          other -> Fail ("expected a fatal failure, got: " <> T.pack (show other)),
      runTestM "an interrupt passes through the attempt boundary untouched" $ do
        outcome <- try (throwIO ThreadKilled `catches` transferFailureHandlers "u" :: IO (Either Subst.AttemptFailure ()))
        pure $ case outcome of
          Left err | fromException err == Just ThreadKilled -> Pass
          other -> Fail ("expected ThreadKilled to propagate, got: " <> T.pack (show other)),
      -- The body reader: the HTTP client wraps a failure opening the
      -- response but not one reading its body, where a reset mid-body
      -- arrives as a bare IOException.  Read through transferBodyReader it
      -- is a transport failure, retried like any other.
      runTestM "a connection reset mid-body is a transport failure, not a failed write" $ do
        let reader = transferBodyReader HTTP.defaultRequest (throwIO connectionReset)
        outcome <- (Right <$> reader) `catches` transferFailureHandlers "u"
        pure $ case outcome of
          Left (Subst.TransientFailure _ _) -> Pass
          other -> Fail ("expected a transient failure, got: " <> T.pack (show other)),
      runTestM "the body reader passes the client's own failures and an interrupt through unchanged" $ do
        let tooShort = HTTP.HttpExceptionRequest HTTP.defaultRequest (HTTP.ResponseBodyTooShort 100 5)
        clientFailure <- try (transferBodyReader HTTP.defaultRequest (throwIO tooShort))
        interrupt <- try (transferBodyReader HTTP.defaultRequest (throwIO ThreadKilled))
        chunk <- transferBodyReader HTTP.defaultRequest (pure "bytes")
        pure $ case (clientFailure, interrupt) of
          (Left (HTTP.HttpExceptionRequest _ (HTTP.ResponseBodyTooShort 100 5)), Left ThreadKilled)
            | chunk == "bytes" -> Pass
          other -> Fail ("unexpected body reader outcomes: " <> T.pack (show (other, chunk))),
      -- End to end against the loopback fixture, under a policy with a 1 ms
      -- base delay: a torn transfer and a server error spend all five
      -- attempts before the next mirror; a 404 and a hash mismatch spend one.
      runTestM "HTTP mirrors retry a torn transfer, skip a missing or corrupt one, and stop on success" $
        httpCase "fallback" False ["/missing", "/bad", "/partial", "/good", "/unused"] EndsBuilt (["/missing", "/bad"] ++ replicate 5 "/partial" ++ ["/good"]),
      runTestM "HTTP fetch retains single-url compatibility" $
        httpCase "legacy" True ["/good"] EndsBuilt ["/good"],
      runTestM "a server error is retried five times before the next mirror" $
        httpCase "retried" False ["/error", "/good"] EndsBuilt (replicate 5 "/error" ++ ["/good"]),
      runTestM "HTTP failure leaves no output or registration" $
        httpCase "errors" False ["/error", "/missing"] EndsThrown (replicate 5 "/error" ++ ["/missing"]),
      runTestM "hash failure leaves no corrupt output or registration" $
        httpCase "corrupt" False ["/bad", "/partial"] EndsRefusedThenThrown ("/bad" : replicate 5 "/partial"),
      -- A file whose hash is refused is not what a failed transfer is: it
      -- is refused as upstream refuses a fixed output, after the builtin
      -- has ended, so it is in the failure and not in the build log, and
      -- the last mirror's way of failing is the build's.
      runTestM "a fetched file the hash refuses fails the build in its message, not the build log" $
        httpCase "refused" False ["/bad"] EndsRefused ["/bad"],
      runTestM "a refused file after a missing mirror is the build's failure, both mirrors named" $
        httpCase "refused-last" False ["/missing", "/bad"] EndsRefused ["/missing", "/bad"],
      runTestM "a refused file before a missing mirror is a builtin's error, in the build log" $
        httpCase "refused-first" False ["/bad", "/missing"] EndsRefusedThenThrown ["/bad", "/missing"],
      runTestM "a fetched file the hash refuses exits as a hash mismatch does, with upstream's status" $
        withFetchurlServer $ \base _ _ ->
          withStore "status" $ \store config sp -> do
            result <- buildWithDeps config store (fixtureDrv sp (Map.singleton "url" (TE.encodeUtf8 (base <> "/bad")))) testDrvPath
            pure (assertEqual "result" (failedText mismatchedMessage 102) result),
      -- Spelled out, so that what is checked is the message and not the
      -- helper that words it for the other tests: both hashes in SRI form,
      -- the algorithm's name and the digest in base 64.
      runTestM "a fetched file the hash refuses is refused with both hashes in SRI form" $
        withFetchurlServer $ \base _ _ ->
          withStore "sri" $ \store config sp -> do
            result <- buildWithDeps config store (fixtureDrv sp (Map.singleton "url" (TE.encodeUtf8 (base <> "/bad")))) testDrvPath
            pure (assertEqual "result" (failedText literalMismatch 102) result),
      -- An expected hash that is no hex, and an algorithm nova-nix has none
      -- of, are the builtin's own errors, in its build log, before any
      -- request is made.
      runTestM "a hash that no download can be held to is a builtin's error, before any request" $
        withFetchurlServer $ \base requests _ ->
          withStore "unfixable" $ \store config sp -> do
            let url = base <> "/good"
                drvWith algo digest = (fixtureDrv sp (Map.singleton "url" (TE.encodeUtf8 url))) {drvOutputs = [DerivationOutput "out" sp algo digest]}
                thrown message = (failedText (exitedMessage testDrvPath 1 [sp]) 1, ["\ESC[31;1merror:\ESC[0m builtin:fetchurl: " <> TE.encodeUtf8 message])
            malformed <- buildRecording config store (drvWith "sha256" "zz-not-hex")
            unsupported <- buildRecording config store (drvWith "sha3-256" "00")
            seen <- requests
            pure $
              assertEqual "malformed" (thrown ("malformed expected hash for " <> url)) malformed
                `andThen` assertEqual "unsupported" (thrown "unsupported hash algorithm 'sha3-256'") unsupported
                `andThen` assertEqual "requests" [] seen,
      runTestM "cancelling a download releases its lock and does not try another mirror" $
        withFetchurlServer $ \base requests requested ->
          withStore "cancel" $ \store config sp -> do
            let drv = fixtureDrv sp (Map.singleton "urls" (TE.encodeUtf8 (base <> "/slow " <> base <> "/good")))
            outcome <- timeout 10000000 $
              withAsync (buildDerivation config store drv testDrvPath) $ \worker -> do
                requested
                cancel worker
                waitCatch worker
            seen <- requests
            valid <- isValid store sp
            present <- Dir.doesPathExist (storePathToFilePath (stDir store) sp)
            lock <- tryAcquirePathLock (stDir store) sp
            mapM_ releasePathLock lock
            pure $ case outcome of
              Just (Left _) | seen == ["/slow"] && not valid && not present && isJust lock -> Pass
              _ -> Fail ("cancellation failed: " <> T.pack (show (outcome, seen, valid, present, isJust lock)))
    ]
  where
    hash = "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824"
    -- The refusal of the server's "/bad" body, which is not the hello the
    -- derivation fixes.
    mismatchedMessage = hashMismatchMessage testDrvPath "sha256" (sha256Digest "hello") (sha256Digest "wrong and longer than the expected output")
    -- The same refusal, word for word: the SHA-256 of "hello" and of the
    -- body the server's "/bad" gives, each in base 64.
    literalMismatch =
      "hash mismatch in fixed-output derivation '/nix/store/dddddddddddddddddddddddddddddddd-test-build.drv':\n\
      \  specified: sha256-LPJNul+wow4m6DsqxbninhsWHlwfp0JecwQzYpOLmCQ=\n\
      \     got:    sha256-tbV+mGbPZMFY/RvfB+08WvaXfjFj/Th8G2VJCRreF4c="
    -- What http-client 0.7's body reader raises when the server resets
    -- the connection mid-body.
    connectionReset = mkIOError resourceVanishedErrorType "Network.Socket.recvBuf" Nothing Nothing
    withStore label action = do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> ("nova-nix-test-mirrors-" ++ label)
          dir = StoreDir (root </> "store")
          config = (defaultBuildConfig dir) {bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}}
      sp <- either (fail . show) pure (makeFixedOutputPath "mirrors" "sha256" FlatIngestion (sha256Digest "hello"))
      bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
        bracket (openStore testLogger dir) closeStore $
          \store -> action store config sp
    fixtureDrv sp env =
      Derivation
        { drvOutputs = [DerivationOutput "out" sp "sha256" hash],
          drvInputDrvs = Map.empty,
          drvInputSrcs = [],
          drvPlatform = currentPlatform,
          drvBuilder = "builtin:fetchurl",
          drvArgs = [],
          drvEnv = env
        }
    httpCase label legacy paths ending expectedRequests =
      withFetchurlServer $ \base requests _ ->
        withStore label $ \store config sp -> do
          let urls = T.unwords (map (base <>) paths)
              env = Map.singleton (if legacy then "url" else "urls") (TE.encodeUtf8 urls)
          (result, logged) <- buildRecording config store (fixtureDrv sp env)
          seen <- requests
          valid <- isValid store sp
          present <- Dir.doesPathExist (storePathToFilePath (stDir store) sp)
          let nothingLeft = not valid && not present && seen == expectedRequests
              fetchError = "\ESC[31;1merror:\ESC[0m builtin:fetchurl: "
              refusalLead = "\ESC[31;1merror:\ESC[0m hash mismatch in fixed-output derivation '"
              -- The width of the error's lead, in spaces, then the line.
              indentedFetchError = "       builtin:fetchurl: "
          case (ending, result) of
            (EndsBuilt, BuildSuccess _)
              | valid && present && seen == expectedRequests ->
                  assertEqual "verified output" "hello" <$> BS.readFile (storePathToFilePath (stDir store) sp)
            -- A fetch no mirror gave fails as a builder that exited 1 does,
            -- and says why in the build log, as an error in red.
            (EndsThrown, BuildFailure message 1)
              | nothingLeft && any (fetchError `BS.isPrefixOf`) logged && exitedReason 1 `T.isInfixOf` bytesText message -> pure Pass
            (EndsRefused, BuildFailure message 1)
              | nothingLeft && null logged && mismatchedMessage `T.isInfixOf` bytesText message -> pure Pass
            -- A refusal a later mirror's failure follows: the refusal leads
            -- the error, and the failure is a line indented beneath it.
            (EndsRefusedThenThrown, BuildFailure message 1)
              | nothingLeft && any (refusalLead `BS.isPrefixOf`) logged && any (indentedFetchError `BS.isPrefixOf`) logged && exitedReason 1 `T.isInfixOf` bytesText message -> pure Pass
            _ -> pure (Fail (T.pack (show (result, logged, seen, valid, present))))

-- | How a mirror case's build ends.
data FetchEnding
  = -- | The output is built.
    EndsBuilt
  | -- | The builtin throws: the build fails as a builder that exited 1
    -- does, and its error is in the build log.
    EndsThrown
  | -- | The output is refused for its hash: the build fails with the
    -- refusal, and the build log is empty.
    EndsRefused
  | -- | A file is refused for its hash and a later mirror fails
    -- otherwise: the builtin throws, and the build log has the refusal,
    -- then that mirror's failure.
    EndsRefusedThenThrown

-- | @builtin:fetchurl@ reads a URL through the HTTP client alone, so a file
-- URL names no file it reads.  The file holds the bytes the derivation's
-- hash is of, so a build that read it would succeed.
testFetchFileUrl :: IO [Bool]
testFetchFileUrl = do
  putStrLn "builder/fetch-file-url"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-fetch-file-url"
      dir = StoreDir (root </> "store")
      local = root </> "data.txt"
      digest = sha256Digest "hello"
  case makeFixedOutputPath "file-url" "sha256" FlatIngestion digest of
    Left err -> (: []) <$> runTest "a fixed output path" (Fail (T.pack (show err)))
    Right sp ->
      bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
        bracket (openStore testLogger dir) closeStore $ \store -> do
          BS.writeFile local "hello"
          let drv =
                Derivation
                  { drvOutputs = [DerivationOutput "out" sp "sha256" (Hash.bytesToHexText digest)],
                    drvInputDrvs = Map.empty,
                    drvInputSrcs = [],
                    drvPlatform = currentPlatform,
                    drvBuilder = "builtin:fetchurl",
                    drvArgs = [],
                    drvEnv = Map.singleton "url" (TE.encodeUtf8 ("file://" <> T.pack local))
                  }
          outcome <- buildRecording (defaultBuildConfig dir) store drv
          present <- Dir.doesPathExist (storePathToFilePath dir sp)
          sequence
            [ runTestM "a file URL reads no file, whatever hash the file's bytes have" $ do
                threw <- threwInLog store sp "unable to download 'file://" outcome
                pure (threw `andThen` assertEqual "output present" False present)
            ]

-- | @builtin:fetchurl@ with @unpack@ and @executable@, against a loopback
-- server: the output each makes, its modes once registered, and the
-- recursive hash upstream's builtin gives it (@builtinFetchurl@ in
-- fetchurl.cc).  Each expected NAR is encoded here from the format
-- ('narSpecStr'), the bytes upstream's restore and dump reproduce, so the
-- restore and the hash are held to bytes nova-cache did not write.
testFetchurlUnpack :: IO [Bool]
testFetchurlUnpack = do
  putStrLn "builder/fetchurl-unpack"
  case B64.decode treeXzB64 of
    Left err -> (: []) <$> runTest "fetchurl unpack setup" (Fail (T.pack err))
    Right treeXz -> do
      canLink <- symlinksAvailable
      let served =
            Map.fromList
              [ ("/tree.nar", narSpecVector),
                ("/tree.nar.xz", treeXz),
                ("/trailing.nar", narSpecVector <> "bytes after the archive"),
                ("/other.nar", narSpecFileVector),
                ("/plain.nar", fileNar "hello"),
                ("/link.nar", symlinkNar victimName),
                ("/dangling.nar", symlinkNar "absent"),
                ("/tool", "hello")
              ]
          route path _ = Send (maybe (httpResponse "404 Not Found" "missing") (httpResponse "200 OK") (Map.lookup path served))
          -- Run a builtin:fetchurl derivation of the paths and attributes
          -- given, its output fixed by the sha256 of the declared bytes in
          -- the mode given, in a store of its own.  The check gets the
          -- store's directory and output path before the build, and the
          -- build, which answers its result, the requests the server saw
          -- and the NAR hash the store registered.
          fetchIn label paths@(firstPath :| _) attrs (mode, algo) declared check =
            withHttpServer route $ \base requests _ -> do
              tmpBase <- getTemporaryDirectory
              let root = tmpBase </> ("nova-nix-test-fetchurl-" ++ label)
                  dir = StoreDir (root </> "store")
                  config = (defaultBuildConfig dir) {bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}}
                  digest = sha256Digest declared
                  env =
                    Map.fromList
                      ( [ ("url", TE.encodeUtf8 (base <> firstPath)),
                          ("urls", TE.encodeUtf8 (T.unwords (map (base <>) (toList paths))))
                        ]
                          ++ attrs
                      )
              case makeFixedOutputPath (T.pack label) "sha256" mode digest of
                Left err -> pure (Fail (T.pack (show err)))
                Right sp ->
                  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
                    bracket (openStore testLogger dir) closeStore $ \store -> do
                      let drv =
                            Derivation
                              { drvOutputs = [DerivationOutput "out" sp algo (Hash.bytesToHexText digest)],
                                drvInputDrvs = Map.empty,
                                drvInputSrcs = [],
                                drvPlatform = currentPlatform,
                                drvBuilder = "builtin:fetchurl",
                                drvArgs = [],
                                drvEnv = env
                              }
                          build = do
                            (result, logged) <- buildRecording config store drv
                            seen <- requests
                            info <- queryPathInfo (stDB store) sp
                            pure (result, logged, seen, piNarHash <$> info)
                      check dir sp build
          -- 'fetchIn' for a fetch that builds: check the requests, the
          -- registered NAR hash and the tree on disk.
          fetchCase label paths attrs hashMode declared expectedNar checkTree =
            fetchIn label paths attrs hashMode declared $ \dir sp build -> do
              (result, _, seen, narHash) <- build
              case result of
                BuildSuccess built | built == sp -> do
                  tree <- checkTree (storePathToFilePath dir sp)
                  pure
                    ( assertEqual "requests" (map TE.encodeUtf8 (toList paths)) seen
                        `andThen` assertEqual "NAR hash" (Just (CHash.formatNixHash (CHash.hashBytes expectedNar))) narHash
                        `andThen` tree
                    )
                other -> pure (Fail ("build: " <> T.pack (show other)))
          -- 'fetchIn' for a fetch upstream refuses with the error given,
          -- once the store's directory is prepared: nothing is
          -- registered, and nothing is left at the output path.  The
          -- refusal is the build's failure, and the build log holds none of
          -- it, as upstream refuses an output once its builder has ended.
          refusedCase label paths attrs hashMode declared prepare expected =
            fetchIn label paths attrs hashMode declared $ \dir sp build -> do
              () <- prepare dir
              (result, logged, _, narHash) <- build
              present <- Dir.doesPathExist (storePathToFilePath dir sp)
              pure $ case result of
                BuildFailure msg _
                  | expected `T.isInfixOf` bytesText msg && null logged -> assertEqual "registered, present" (Nothing, False) (narHash, present)
                other -> Fail ("expected a refusal naming " <> expected <> ", got: " <> T.pack (show (other, logged)))
          -- An executable unpack fetch whose first URL serves a NAR whose
          -- root is a symlink beside the output: the file the link names
          -- is left as it was, and the next URL's plain file is made the
          -- executable the hash names.
          executableAfterLink label linkPath =
            fetchIn label (linkPath :| ["/plain.nar"]) (("executable", "1") : unpackAttrs) recursiveHash toolNar $ \dir sp build -> do
              let victim = victimIn dir
              BS.writeFile victim "a file outside the output"
              (result, _, seen, narHash) <- build
              victimExecutable <- ExecBit.isExecutable victim
              pure
                ( assertEqual "build" (BuildSuccess sp) result
                    `andThen` assertEqual "requests" (map TE.encodeUtf8 [linkPath, "/plain.nar"]) seen
                    `andThen` assertEqual "NAR hash" (Just (CHash.formatNixHash (CHash.hashBytes toolNar))) narHash
                    `andThen` assertEqual "the linked file made executable" False victimExecutable
                )
      unpacked <-
        if canLink
          then
            sequence
              [ runTestM "an unpack fetch restores the NAR it downloads, under that NAR's hash" $
                  fetchCase "unpack" ("/tree.nar" :| []) unpackAttrs recursiveHash narSpecVector narSpecVector restoredTree,
                -- Upstream's restore stops at the root node's close, so
                -- what a body holds after the archive is never read.
                runTestM "an unpack fetch stops at the archive's end and leaves the bytes after it unread" $
                  fetchCase "unpack-trailing" ("/trailing.nar" :| []) unpackAttrs recursiveHash narSpecVector narSpecVector restoredTree,
                runTestM "an unpack fetch of a .xz URL restores the NAR it decompresses" $
                  fetchCase "unpack-xz" ("/tree.nar.xz" :| []) unpackAttrs recursiveHash narSpecVector narSpecVector restoredTree,
                runTestM "an unpack fetch whose tree has another hash moves to the next URL" $
                  fetchCase "unpack-mirror" ("/other.nar" :| ["/tree.nar"]) unpackAttrs recursiveHash narSpecVector narSpecVector restoredTree,
                runTestM "an executable unpack fetch leaves alone the file a symlink root names, and moves to the next URL" $
                  executableAfterLink "exec-link" "/link.nar",
                runTestM "an executable unpack fetch of a dangling symlink root moves to the next URL" $
                  executableAfterLink "exec-dangling" "/dangling.nar",
                runTestM "a flat unpack fetch of a symlink root is refused with upstream's error, not hashed as the file it names" $
                  refusedCase "flat-link" ("/link.nar" :| []) unpackAttrs flatHash "hello" (\dir -> BS.writeFile (victimIn dir) "hello") flatOutputRefusal
              ]
          else [] <$ putStrLn "  SKIP  the unpacked trees hold symlinks, which need symlink privilege"
      others <-
        sequence
          [ runTestM "an executable fetch makes an executable file, under the hash of its NAR" $
              fetchCase "executable" ("/tool" :| []) [("executable", "1")] recursiveHash toolNar toolNar $ \outPath -> do
                mode <- canonicalAs 0o555 outPath
                executable <- ExecBit.isExecutable outPath
                contents <- BS.readFile outPath
                pure (mode `andThen` assertEqual "file" ("hello", True) (contents, executable)),
            runTestM "a fetch of a .xz URL without unpack keeps the bytes it downloads" $
              fetchCase "xz-kept" ("/tree.nar.xz" :| []) [] flatHash treeXz (fileNar treeXz) $ \outPath -> do
                mode <- canonicalAs 0o444 outPath
                contents <- BS.readFile outPath
                pure (mode `andThen` assertEqual "contents" treeXz contents),
            runTestM "an executable fetch under a flat hash is refused with upstream's error" $
              refusedCase "flat-executable" ("/tool" :| []) [("executable", "1")] flatHash "hello" (const (pure ())) flatOutputRefusal
          ]
      pure (unpacked ++ others)
  where
    unpackAttrs = [("unpack", "1")]
    recursiveHash = (NarIngestion, "r:sha256")
    flatHash = (FlatIngestion, "sha256")
    -- The NAR of a regular file holding the given bytes, and of the
    -- executable file the executable case fetches.
    fileNar contents = BS.concat (map narSpecStr ["nix-archive-1", "(", "type", "regular", "contents", contents, ")"])
    toolNar = BS.concat (map narSpecStr ["nix-archive-1", "(", "type", "regular", "executable", "", "contents", "hello", ")"])
    -- The NAR of a symlink to the given target.  A relative target
    -- resolves beside the output, in the store's directory, where a test
    -- plants the file 'victimIn' names, outside every output.
    symlinkNar target = BS.concat (map narSpecStr ["nix-archive-1", "(", "type", "symlink", "target", target, ")"])
    victimName = "victim"
    victimIn dir = unStoreDir dir </> BS8.unpack victimName
    -- 'narSpecVector' restored and registered: every directory and the
    -- executable 0555, the plain file 0444, and the symlink as it was.
    restoredTree outPath = do
      let tool = outPath </> "bin" </> "tool"
          plain = outPath </> "data.txt"
      modes <- traverse (uncurry canonicalAs) [(0o555, outPath), (0o555, outPath </> "bin"), (0o555, tool), (0o444, plain)]
      flags <- traverse ExecBit.isExecutable [tool, plain]
      contents <- traverse BS.readFile [tool, plain]
      target <- Dir.getSymbolicLinkTarget (outPath </> "link")
      pure (foldr andThen Pass modes `andThen` assertEqual "tree" ([True, False], ["#!x", "hello\n"], "data.txt") (flags, contents, target))
    -- 'narSpecVector' compressed with xz 5.8.4 at -9 (244 bytes),
    -- embedded as base64 so the test source stays ASCII.
    treeXzB64 =
      "/Td6WFoAAATm1rRGBMC0AegGIQEcAAAAAAAAAECWtWrgA2cArF0ABoA2H++mzr92uhp6TyvqpFMk7aEjBHH/W7+XabrzKb4lenEr6bTaDX6aj51eJG3iFAbZDd8GA2XaYJrrkAHWgeGGgmFdILNyZZxSeSX3iaFCjpuwFBhssFJc2PhwJiJi0g8PV0XUxS/A206A1s9Roe9EEHR69sTLQiQYEFLSL17xYPIJsVKtCwROwCBJbpmdSTKWs6h14bbSSD5mKx99dPudGvwbMcpAf7NyGABJYU2iEzNN3AAB0AHoBgAAJ/RN+7HEZ/sCAAAAAARZWg==" :: Text

-- | 'substituteFromCaches' against loopback caches.  A path's reference
-- arrives first, so the path's registration finds it valid;
-- 'substituteOffered' fetches only the path it is given, and the store
-- refuses to register a path whose reference is not valid.  A run asks
-- each cache about each path once, and a path's NAR comes from the cache
-- whose narinfo gave the references realised before it, as upstream's
-- substitution goal takes both from one substituter
-- (@PathSubstitutionGoal@ at 2.24.9).  A derivation's outputs are each
-- substituted on their own.
testSubstituteFromCaches :: IO [Bool]
testSubstituteFromCaches = withTestShell $ \shell -> do
  putStrLn "builder/substitute-from-caches"
  tmpBase <- getTemporaryDirectory
  let dep = StorePath (T.replicate 32 "c") "dep"
      top = StorePath (T.replicate 32 "d") "top"
      other = StorePath (T.replicate 32 "r") "other"
      -- Each link references the next.
      chain = [StorePath (T.replicate 32 (T.singleton c)) ("link-" <> T.singleton c) | c <- "fghj"]
      chainEntries = zip chain (map (: []) (drop 1 chain) ++ [[]])
      notFound = Send (httpResponse "404 Not Found" "")
      unavailable = Send (httpResponse "503 Service Unavailable" "")
      multiOut = StorePath (T.replicate 32 "p") "multi"
      multiDev = StorePath (T.replicate 32 "q") "multi-dev"
      multiDrvSP = StorePath (T.replicate 31 "p" <> "1") "multi.drv"
      multiDrv =
        Derivation
          { drvOutputs = [DerivationOutput "out" multiOut "" "", DerivationOutput "dev" multiDev "" ""],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [],
            drvPlatform = currentPlatform,
            drvBuilder = TE.encodeUtf8 shell,
            drvArgs = ["-c", "echo built > $out && echo built > $dev"],
            drvEnv = Map.singleton "name" "multi"
          }
      -- Realise the derivation with two outputs: the result, then what its
      -- out and its dev hold, which the builder writes and a cache serves
      -- otherwise.
      builtMulti config store = do
        writeDrv store multiDrv multiDrvSP
        result <- buildWithDeps config store multiDrv multiDrvSP
        held <- traverse (heldAt store) [multiOut, multiDev]
        pure (result, held)
      heldAt store path = do
        let file = storePathToFilePath (stDir store) path
        present <- Dir.doesFileExist file
        if present then Just <$> BS.readFile file else pure Nothing
      -- Run a substitution in a store of its own against caches answering
      -- as given, in priority order, all trusting the fixture's key and
      -- retrying without a real wait: what it returns, then the requests
      -- each cache saw.
      substitutedFrom :: String -> Text -> [BS.ByteString -> Int -> Reply] -> (BuildConfig -> Store -> IO outcome) -> IO (outcome, [[BS.ByteString]])
      substitutedFrom label key routes substitute =
        withCaches routes $ \served -> do
          let root = tmpBase </> ("nova-nix-test-substitute-from-caches-" ++ label)
              caches = map (\(base, _) -> Subst.CacheConfig base [key] [] Subst.RequireSigs) served
              config = (defaultBuildConfig (StoreDir root)) {bcCaches = caches, bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}}
          outcome <-
            bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
              bracket (openStore testLogger (StoreDir root)) closeStore (substitute config)
          (,) outcome <$> traverse snd served
      -- 'substitutedFrom' in a store whose logger keeps what it is told:
      -- what the substitution returns, what the logger was told, and each
      -- cache's URL.
      substitutedSaying :: String -> Text -> [BS.ByteString -> Int -> Reply] -> (BuildConfig -> Store -> IO outcome) -> IO (outcome, [Said], [Text])
      substitutedSaying label key routes substitute =
        withCaches routes $ \served -> do
          (logger, said) <- sayingLogger
          let root = tmpBase </> ("nova-nix-test-substitute-saying-" ++ label)
              caches = map (\(base, _) -> Subst.CacheConfig base [key] [] Subst.RequireSigs) served
              config = (defaultBuildConfig (StoreDir root)) {bcCaches = caches, bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}}
          outcome <-
            bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
              bracket (openStore logger (StoreDir root)) closeStore (substitute config)
          (,,) outcome <$> said <*> pure (map fst served)
      -- What a substitution of a path from a cache says while it runs: its
      -- activity, the copy's within it, and their stops.
      attemptAt path base =
        [ SaidStart Nothing (Substituting path base),
          SaidStart (Just (Substituting path base)) (Copying path base localStoreUrl),
          SaidStop (Copying path base localStoreUrl),
          SaidStop (Substituting path base)
        ]
      -- A substitution of dep, trusting the key given, whose first cache
      -- answers as given and whose second answers as the route given:
      -- whether it ended complete, and whether what it said is the first
      -- attempt, the line given for the first cache, and the second attempt.
      reportedBetween label key holding first line = do
        (outcome, said, bases) <- substitutedSaying label key [first, const . holding] (\config store -> substituteFromCaches config store [dep])
        pure $ case bases of
          [firstBase, nextBase] -> assertEqual "outcome and what was said" (Realise.ClosureComplete, attemptAt dep firstBase ++ [line firstBase] ++ attemptAt dep nextBase) (outcome, said)
          _ -> Fail "expected two caches"
      -- Substitute paths with their closure: the outcome, then whether each
      -- observed path is valid and the base names of what the store records
      -- it referencing.
      substitutedClosure paths observed config store = do
        outcome <- substituteFromCaches config store paths
        (,) outcome <$> traverse (registered store) observed
      registered store path = do
        valid <- isValid store path
        references <- queryReferences (stDB store) path
        pure (valid, map (T.pack . takeFileName . T.unpack) references)
      baseName path = spHash path <> "-" <> spName path
      -- A path's own substitute fetched without what it references: the
      -- path it names, what fetching it gives, whether dep and top are
      -- valid after, and whether the path's lock is free again.
      fetchedOffered path config store = do
        offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger defaultTransferPolicy (ioRetryEffects testLogger) Realise.NoFallback (bcCaches config) path)
        let substitute = offeredSubstitute offer
        outcome <- traverse (substituteOffered config store) substitute
        (,,,) (map Subst.substitutePath (maybeToList substitute)) outcome <$> mapM (isValid store) [dep, top] <*> lockFree store path
      lockFree store path = tryAcquirePathLock (stDir store) path >>= maybe (pure False) (\lock -> True <$ releasePathLock lock)
      -- A path's substitute fetched, and its registration interrupted.
      interruptedRegistering path config store = do
        offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger defaultTransferPolicy (ioRetryEffects testLogger) Realise.NoFallback (bcCaches config) path)
        let interrupted substitute = try (void (Subst.fetchSubstituteWith Subst.WaitsForLock defaultTransferPolicy (ioRetryEffects testLogger) store substitute (const (throwIO UserInterrupt :: IO ()))))
        ended <- traverse interrupted (offeredSubstitute offer)
        (,,,) ended <$> Dir.doesPathExist (storePathToFilePath (stDir store) path) <*> isValid store path <*> lockFree store path
      -- A substitution whose run fetches up to 16 paths at once.
      sideBySide substitute config = substitute config {bcSubstitutionJobs = 16}
      -- Realise outputs of the derivation with two: how the request ended,
      -- then what its outputs and what they reference hold.
      requestedMulti names config store = do
        writeDrv store multiDrv multiDrvSP
        outcomes <- buildRequestsEach config Realise.BuildNormal store [(multiDrvSP, Set.fromList names)]
        (,) outcomes <$> traverse (heldAt store) [multiOut, multiDev, dep, other]
      -- A derivation whose builder copies the line its input source holds
      -- to its output, with nothing but the shell, since a build's PATH
      -- names nothing.
      source = StorePath (T.replicate 32 "s") "src"
      readsSourceOut = StorePath (T.replicate 32 "v") "reads-src"
      readsSourceSP = StorePath (T.replicate 31 "v" <> "1") "reads-src.drv"
      readsSource =
        Derivation
          { drvOutputs = [DerivationOutput "out" readsSourceOut "" ""],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [source],
            drvPlatform = currentPlatform,
            drvBuilder = TE.encodeUtf8 shell,
            drvArgs = ["-c", "read -r line < $src; echo $line > $out"],
            drvEnv = Map.fromList [("name", "reads-src"), ("src", TE.encodeUtf8 (storePathToText defaultStoreDir source))]
          }
      -- Hold it registered without the input source it names, which no
      -- registration of a store's own leaves, and build it as a command
      -- asks: its result as the command reports it, whether the source is
      -- valid, and what the output holds.
      builtWithoutSource config store = do
        writeDrvAterm store readsSourceSP (toATerm readsSource)
        registrationFor store readsSourceSP Nothing [] >>= registerPaths (stDB store) . pure
        built <- buildRequests config store [(readsSourceSP, Set.singleton "out")]
        (,,) (either (Left . stopReported) Right built) <$> isValid store source <*> heldAt store readsSourceOut
  case (,,,,,) <$> servedPaths [(dep, []), (top, [dep])] <*> servedPaths chainEntries <*> servedPaths [(top, [])] <*> servedPaths [(top, [other]), (other, [])] <*> servedPaths [(multiOut, []), (multiDev, [])] <*> servedPaths [(multiOut, [])] of
    Left err -> (: []) <$> runTest "substitute-from-caches setup" (Fail (T.pack err))
    Right ((key, withDep), (_, links), (_, bare), (_, naming), (_, bothOutputs), (_, outOnly)) ->
      sequence
        [ runTestM "substituting a path from the caches fetches what it references first" $
            assertEqual "outcome and validity" (Realise.ClosureComplete, [True, True])
              . (\((outcome, paths), _) -> (outcome, map fst paths))
              <$> substitutedFrom "closure" key [const . withDep] (substitutedClosure [top] [dep, top]),
          -- Each substitution holds the path's lock within the fetch, its
          -- registration included, and lets it go however it ends.
          runTestM "substituting the path alone is refused, since what it references is not valid, and its lock is let go" $
            assertEqual "path, outcome, validity and the lock free" ([top], Just (Realise.NotFetched Realise.DeliveryFailed), [False, False], True)
              . fst
              <$> substitutedFrom "alone" key [const . withDep] (fetchedOffered top),
          runTestM "a substitute the store refuses to register is reported in the store's words alone" $ do
            (_, said, bases) <- substitutedSaying "refused-registration" key [const . withDep] (fetchedOffered top)
            let refused = SaidMessage LevelError ("error: path '" <> storePathToText defaultStoreDir dep <> "' is not valid")
            pure (assertEqual "what was said" (concatMap (\base -> attemptAt top base ++ [refused]) bases) said),
          runTestM "a substitute fetches and registers the path its narinfo was checked for, and lets its lock go" $
            assertEqual "path, outcome, validity and the lock free" ([dep], Just Realise.Fetched, [True, False], True)
              . fst
              <$> substitutedFrom "own-path" key [const . withDep] (fetchedOffered dep),
          runTestM "a substitute whose NAR fails is not fetched, and lets its lock go" $ do
            let failing target _
                  | target == narRequest dep = Send (httpResponse "501 Not Implemented" "")
                  | otherwise = withDep target
            assertEqual "path, outcome, validity and the lock free" ([dep], Just (Realise.NotFetched Realise.DeliveryFailed), [False, False], True)
              . fst
              <$> substitutedFrom "nar-error" key [failing] (fetchedOffered dep),
          runTestM "a path whose NAR one cache fails to deliver comes from the next cache" $ do
            let failing target _
                  | target == narRequest dep = Send (httpResponse "501 Not Implemented" "")
                  | otherwise = withDep target
            result <- substitutedFrom "nar-failed" key [failing, const . withDep] (substitutedClosure [dep] [dep])
            pure $
              assertEqual
                "outcome, registration and requests"
                ((Realise.ClosureComplete, [(True, [])]), [[narInfoRequest dep, narRequest dep], [narInfoRequest dep, narRequest dep]])
                result,
          -- The goal for a path ends once the substitute for a path it
          -- references fails, in words that name its references, as where
          -- no cache holds a path it references; a path whose own
          -- substitute fails has no substituter.
          runTestM "a path whose reference's NAR fails cannot be ensured for its references, as one whose reference no cache holds, and the reference has no substituter" $ do
            let narFailing target _
                  | target == narRequest dep = Send (httpResponse "501 Not Implemented" "")
                  | otherwise = withDep target
                holed target _
                  | target == narInfoRequest dep = notFound
                  | otherwise = withDep target
                ensured config store path = either (Left . Realise.ensureFailureMessage) Right <$> ensurePath config store path
                unrealised path = Left ("some references of path '" <> storePathToText defaultStoreDir path <> "' could not be realised")
                unsubstitutable path = Left ("path '" <> storePathToText defaultStoreDir path <> "' is required, but there is no substituter that can build it")
            (failed, _) <- substitutedFrom "reference-failed" key [narFailing] (\config store -> traverse (ensured config store) [top, dep])
            (lacking, _) <- substitutedFrom "reference-lacking" key [holed] (\config store -> ensured config store top)
            pure $
              assertEqual "a path whose reference's NAR fails, then the reference" [unrealised top, unsubstitutable dep] failed
                `andThen` assertEqual "a path whose reference no cache holds" (unrealised top) lacking,
          -- Upstream's goal for a path prints the error its copy threw once
          -- the copy and the substitution have stopped, at the error level,
          -- laid out under the error's lead, and goes on to its next
          -- substituter; the copy says where it copies from as it starts.
          runTestM "a substitute whose NAR fails to download is reported in upstream's words at the error level once its copy stops, and the next cache's copy follows" $ do
            let failing target _
                  | target == narRequest dep = Send (httpResponse "501 Not Implemented" "no NARs here")
                  | otherwise = withDep target
            reportedBetween "nar-download-failed" key withDep failing $ \base ->
              SaidMessage LevelError ("error: unable to download '" <> base <> "/nar/dep.nar': HTTP error 501\n\n       response body:\n\n       no NARs here"),
          runTestM "a substitute whose NAR does not hash as its narinfo says is refused in upstream's words at the error level once its copy stops, and the next cache's copy follows" $ do
            let tampered = NAR.serialise (NAR.NarRegular False "dex\n")
                refusing target _
                  | target == narRequest dep = Send (httpResponse "200 OK" tampered)
                  | otherwise = withDep target
                sri bytes = "sha256-" <> B64.encode (sha256Digest bytes)
            reportedBetween "nar-refused" key withDep refusing $ \_ ->
              SaidMessage LevelError ("error: hash mismatch importing path '" <> storePathToText defaultStoreDir dep <> "';\n         specified: " <> sri (servedNar dep) <> "\n         got:       " <> sri tampered),
          runTestM "a substitute whose archive holds a symlink with an empty target is refused in upstream's words at the error level once its copy stops, and the next cache's copy follows" $ do
            let refusing target _
                  | target == narRequest dep = Send (httpResponse "200 OK" (NAR.serialise (NAR.NarSymlink "")))
                  | otherwise = withDep target
            reportedBetween "nar-bad-symlink" key withDep refusing $ \_ ->
              SaidMessage LevelError "error: bad archive: NAR contains invalid symlink target",
          -- Upstream warns of a NAR gone from its cache, as an error's
          -- record at its warning level, and goes on as though the cache had
          -- never held the path.
          runTestM "a substitute whose NAR is gone is warned of in upstream's words once its copy stops, and the next cache's copy follows" $ do
            let gone target _
                  | target == narRequest dep = notFound
                  | otherwise = withDep target
            reportedBetween "nar-gone-warned" key withDep gone $ \base ->
              SaidError LevelWarn ("warning: file 'nar/dep.nar' does not exist in binary cache '" <> base <> "'"),
          -- Upstream says nothing once a substitution succeeds, so the
          -- copies of a derivation's outputs say no more than where each
          -- comes from.
          runTestM "a derivation whose outputs a cache supplies says where each output is copied from, and nothing more" $ do
            ((result, held), said, bases) <- substitutedSaying "realised-quietly" key [const . bothOutputs] builtMulti
            pure $
              assertEqual
                "result, what out and dev hold, and what was said"
                ((BuildSuccess multiOut, [Just "multi\n", Just "multi-dev\n"]), sortOn show (concat [attemptAt path base | base <- bases, path <- [multiOut, multiDev]]))
                ((result, held), sortOn show said),
          runTestM "a derivation whose outputs are fetched side by side ends substituted, with the paths and the requests of one fetch at a time" $
            case servedPaths [(multiOut, [dep]), (multiDev, [other]), (dep, []), (other, [])] of
              Left err -> pure (Fail (T.pack err))
              Right (_, both) -> do
                let realised label substitute = fmap (map sort) <$> substitutedFrom label key [const . both] substitute
                alone <- realised "requested-alone" (requestedMulti ["out", "dev"])
                together <- realised "requested-side-by-side" (sideBySide (requestedMulti ["out", "dev"]))
                pure $
                  assertEqual "one at a time" (Right (Map.singleton multiDrvSP (Realise.RequestRealised Realise.Substituted)), map Just ["multi\n", "multi-dev\n", "dep\n", "other\n"]) (fst alone)
                    `andThen` assertEqual "side by side" alone together,
          runTestM "a request for an output its derivation does not have asks no cache for anything" $
            assertEqual "nothing held, and the requests made" ([Nothing, Nothing, Nothing, Nothing], [[]])
              . (\((_, held), seen) -> (held, seen))
              <$> substitutedFrom "absent-output" key [const . bothOutputs] (sideBySide (requestedMulti ["out", "absent"])),
          runTestM "a substitute that fails in a fetch side by side is reported before the next cache's is tried, and by the realisation's own try where there is none" $ do
            let failing target _
                  | target == narRequest top = Send (httpResponse "501 Not Implemented" "")
                  | otherwise = withDep target
                refused base = SaidMessage LevelError ("error: unable to download '" <> base <> "/nar/top.nar': HTTP error 501")
                run label routes = substitutedSaying label key routes (sideBySide (substitutedClosure [top] [dep, top]))
            ((landed, _), said, bases) <- run "side-by-side-next" [failing, const . withDep]
            ((failed, _), saidAlone, lastBases) <- run "side-by-side-failed" [failing]
            pure $ case (bases, lastBases) of
              ([base, next], [only]) ->
                assertEqual "a cache left" (Realise.ClosureComplete, attemptAt dep base ++ attemptAt top base ++ [refused base] ++ attemptAt top next) (landed, said)
                  `andThen` assertEqual "none left" (Realise.ClosureFailed, attemptAt dep only ++ attemptAt top only ++ attemptAt top only ++ [refused only]) (failed, saidAlone)
              _ -> Fail "expected two caches, then one",
          -- The lock is let go once the realisation says it waits.
          runTestM "a path whose lock is held elsewhere is left to the realisation, which waits for it" $ do
            let beside config store =
                  bracket (acquirePathLock testLogger (stDir store) dep) releasePathLock $ \held -> do
                    let logger = stLogger store
                    outcome <- substitutedClosure [top] [dep, top] config store {stLogger = logger {logAt = \level message -> logAt logger level message <* releasePathLock held}}
                    pure (outcome, pathLockFilePath (stDir store) dep)
            (((outcome, paths), lockFile), said, bases) <- substitutedSaying "lock-held" key [const . withDep] (sideBySide beside)
            let (starts, stops) = splitAt 2 (concatMap (attemptAt dep) bases)
                expected = starts ++ [SaidMessage LevelInfo (waitingForLockMessage lockFile)] ++ stops ++ concatMap (attemptAt top) bases
            pure (assertEqual "outcome, validity and what was said" (Realise.ClosureComplete, [True, True], expected) (outcome, map fst paths, said)),
          runTestM "an interrupt once a path is unpacked and before it is registered leaves no tree of it, and lets its lock go" $
            assertEqual "how it ended, whether its tree is there, whether it is valid, and the lock free" (Just (Left UserInterrupt), False, False, True)
              . fst
              <$> substitutedFrom "interrupted-registration" key [const . withDep] (interruptedRegistering dep),
          runTestM "a closure of four paths requests each narinfo once, one path at a time and side by side" $ do
            results <- traverse (\(label, together) -> substitutedFrom label key [const . links] (together (substitutedClosure (take 1 chain) chain))) [("narinfo-once", id), ("narinfo-once-side-by-side", sideBySide)]
            pure $
              assertEqual
                "outcome, validity and narinfo requests"
                (replicate 2 (Realise.ClosureComplete, map (const True) chain, sort (map narInfoRequest chain)))
                [(outcome, map fst paths, sort (concatMap (filter (".narinfo" `BS.isSuffixOf`)) seen)) | ((outcome, paths), seen) <- results],
          -- The first cache stops holding the narinfo once it has served
          -- it, and the next cache says the path references another.  The
          -- path comes from the first, as the narinfo its references were
          -- read from describes it, and the next cache is never asked.
          runTestM "a path is fetched with the narinfo its references were read from" $ do
            let once target earlier
                  | target == narInfoRequest top && earlier > 0 = notFound
                  | otherwise = bare target
            result <- substitutedFrom "same-narinfo" key [once, const . naming] (substitutedClosure [top] [top])
            pure (assertEqual "outcome, registration and requests" ((Realise.ClosureComplete, [(True, [])]), [[narInfoRequest top, narRequest top], []]) result),
          -- Upstream's goal moves to its next substituter when the NAR is
          -- gone, and realises what that one's path info references first.
          runTestM "a path whose NAR is gone from one cache comes from the next, after what that cache says it references" $ do
            let gone target _
                  | target == narRequest top = notFound
                  | otherwise = bare target
            ((outcome, paths), seen) <- substitutedFrom "nar-gone" key [gone, const . naming] (substitutedClosure [top] [other, top])
            pure $
              assertEqual
                "outcome, registrations and requests"
                ( Realise.ClosureComplete,
                  [(True, []), (True, [baseName other])],
                  [ [narInfoRequest top, narRequest top, narInfoRequest other],
                    [narInfoRequest top, narInfoRequest other, narRequest other, narRequest top]
                  ]
                )
                (outcome, paths, seen),
          -- Upstream's goal for a build substitutes an input source the
          -- store does not hold before it builds, and with substitute off
          -- refuses it in words of its own.
          runTestM "an input source the store does not hold is substituted from a cache, and the build that reads it runs after" $
            case servedPaths [(source, [])] of
              Left err -> pure (Fail (T.pack err))
              Right (_, serving) -> do
                result <- substitutedFrom "input-source" key [const . serving] builtWithoutSource
                pure $
                  assertEqual
                    "result, the source valid, what the output holds, and requests"
                    ((Right (), True, Just "src\n"), [map narInfoRequest [readsSourceOut, source] ++ [narRequest source]])
                    result,
          runTestM "an input source no cache holds leaves the derivation unbuilt, as a dependency that failed, with status 1" $ do
            let report = "Cannot build '" <> storePathToText defaultStoreDir readsSourceSP <> "'.\nReason: 1 dependency failed.\nOutput paths:\n  " <> storePathToText defaultStoreDir readsSourceOut
            result <- substitutedFrom "input-source-unheld" key [\_ _ -> notFound] builtWithoutSource
            pure $
              assertEqual
                "result, the source valid, what the output holds, and requests"
                ((Left (TE.encodeUtf8 report, 1), False, Nothing), [map narInfoRequest [readsSourceOut, source]])
                result,
          runTestM "under substitute = false an input source the store does not hold stops the build in upstream's words, and no cache is asked" $
            case servedPaths [(source, [])] of
              Left err -> pure (Fail (T.pack err))
              Right (_, serving) -> do
                let refusal = "dependency '" <> storePathToText defaultStoreDir source <> "' of '" <> storePathToText defaultStoreDir readsSourceSP <> "' does not exist, and substitution is disabled"
                result <- substitutedFrom "input-source-no-substitute" key [const . serving] (\config -> builtWithoutSource config {bcSubstitutes = Realise.NoSubstitutes})
                pure $
                  assertEqual
                    "result, the source valid, what the output holds, and requests"
                    ((Left (TE.encodeUtf8 refusal, 1), False, Nothing), [[]])
                    result,
          -- The hole sends top to its input, whose output references the
          -- hole too.
          runTestM "a path no cache holds is asked about once in a run, and one whose query failed again, the failure said once, with 1 and 16 jobs" $ do
            let hole = StorePath (T.replicate 32 "z") "hole"
                midOut = StorePath (T.replicate 32 "m") "mid"
                topOut = StorePath (T.replicate 32 "k") "top-out"
                midDrvSP = StorePath (T.replicate 31 "m" <> "1") "mid.drv"
                topDrvSP = StorePath (T.replicate 31 "k" <> "1") "top.drv"
                (builder, builderArgs)
                  | SI.os == "mingw32" = ("cmd.exe", ["/c", "echo built>%out%"])
                  | otherwise = ("/bin/sh", ["-c", "echo built > $out"])
                hollowDrv name out inputs =
                  Derivation
                    { drvOutputs = [DerivationOutput "out" out "" ""],
                      drvInputDrvs = inputs,
                      drvInputSrcs = [],
                      drvPlatform = currentPlatform,
                      drvBuilder = builder,
                      drvArgs = builderArgs,
                      drvEnv = Map.singleton "name" name
                    }
                midDrv = hollowDrv "mid" midOut Map.empty
                topDrv = hollowDrv "top" topOut (Map.singleton midDrvSP ["out"])
                builtTop config store = do
                  writeDrv store midDrv midDrvSP
                  writeDrv store topDrv topDrvSP
                  buildWithDeps config store topDrv topDrvSP
                holding = [(topOut, [hole]), (midOut, [hole])]
            case (,) <$> servedPaths holding <*> servedPaths ((hole, []) : holding) of
              Left err -> pure (Fail (T.pack err))
              Right ((_, holed), (_, whole)) -> do
                let failingOnce target earlier = if target == narInfoRequest hole && earlier == 0 then Send (httpResponse "501 Not Implemented" "") else whole target
                    builtWith jobs = substitutedSaying ("hole-fails-" ++ show jobs) key [failingOnce] (\config -> builtTop config {bcFallback = Realise.BuildFromSource, bcSubstitutionJobs = jobs})
                    told (built, said, _) = (built, [line | SaidError _ line <- said], [path | SaidStart _ (Substituting path _) <- said])
                    expected (_, _, bases) = (BuildSuccess topOut, ["error: unable to download '" <> base <> "/" <> spHash hole <> ".narinfo': HTTP error 501" | base <- bases], [hole, midOut])
                result <- substitutedFrom "hole" key [const . holed] builtTop
                failed <- traverse builtWith [1, 16]
                pure $
                  assertEqual "result and narinfo requests" (BuildSuccess topOut, [map narInfoRequest [topOut, hole, midOut]]) result
                    `andThen` assertEqual "result, errors, and paths substituted" (map expected failed) (map told failed),
          -- The cache holds top's output, which references mid's, and not
          -- mid's.  Upstream's goal for top's output ends for want of a
          -- substitute for mid's, and top builds once mid is built, though
          -- the cache could then deliver top's output: no cache is asked
          -- for it again, and it holds what the build wrote.
          runTestM "an output a cache holds short of its input's output is built after the input, and not fetched" $ do
            let midOut = StorePath (T.replicate 32 "n") "mid"
                topOut = StorePath (T.replicate 32 "w") "top-out"
                midDrvSP = StorePath (T.replicate 31 "n" <> "1") "mid.drv"
                topDrvSP = StorePath (T.replicate 31 "w" <> "1") "top.drv"
                writingBuilt name out inputs =
                  Derivation
                    { drvOutputs = [DerivationOutput "out" out "" ""],
                      drvInputDrvs = inputs,
                      drvInputSrcs = [],
                      drvPlatform = currentPlatform,
                      drvBuilder = TE.encodeUtf8 shell,
                      drvArgs = ["-c", "echo built > $out"],
                      drvEnv = Map.singleton "name" name
                    }
                midDrv = writingBuilt "mid" midOut Map.empty
                topDrv = writingBuilt "top" topOut (Map.singleton midDrvSP ["out"])
            case servedPaths [(topOut, [midOut])] of
              Left err -> pure (Fail (T.pack err))
              Right (_, holed) -> do
                result <- substitutedFrom "input-fills-hole" key [const . holed] $ \config store -> do
                  writeDrv store midDrv midDrvSP
                  writeDrv store topDrv topDrvSP
                  built <- buildWithDeps config store topDrv topDrvSP
                  (,) built <$> heldAt store topOut
                pure (assertEqual "result, what top's output holds, and requests" ((BuildSuccess topOut, Just "built\n"), [map narInfoRequest [topOut, midOut]]) result),
          -- The runs a command makes share one opening scope when its
          -- configuration holds a cell: the first run to ask a cache
          -- opens it, and a cache that cannot be opened costs its attempts
          -- once.  A configuration with none opens the cache in each run.
          runTestM "the runs of one build configuration's opening scope open a cache that cannot be reached once" $
            withHttpServer (\_ _ -> unavailable) $ \base requests _ -> do
              openings <- Subst.newCacheOpenings
              let root = tmpBase </> "nova-nix-test-substitute-from-caches-scope"
                  substitutedThrice scope = do
                    let config = (defaultBuildConfig (StoreDir root)) {bcCaches = [Subst.CacheConfig base [key] [] Subst.RequireSigs], bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}, bcCacheOpenings = scope}
                    bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
                      bracket (openStore testLogger (StoreDir root)) closeStore $ \store ->
                        replicateM 3 (substituteFromCaches config store [top])
              shared <- substitutedThrice (Subst.OpeningsShared openings)
              afterShared <- length <$> requests
              separate <- substitutedThrice Subst.OpeningsPerRun
              afterSeparate <- length <$> requests
              pure $
                assertEqual
                  "outcomes, and the nix-cache-info requests of a shared scope and of runs that each open"
                  (replicate 3 Realise.ClosureUnavailable, replicate 3 Realise.ClosureUnavailable, fromIntegral (tpAttempts defaultTransferPolicy), 3 * fromIntegral (tpAttempts defaultTransferPolicy))
                  (shared, separate, afterShared, afterSeparate - afterShared),
          -- The daemon's QuerySubstitutablePaths asks only the caches that
          -- state WantMassQuery: 1, as upstream's querySubstitutablePaths
          -- does.  The one cache holds the path in both runs.
          runTestM "the paths a mass query finds are those of the caches that state WantMassQuery 1" $ do
            let holding info target _
                  | target == cacheInfoRequest = Send (httpResponse "200 OK" info)
                  | otherwise = bare target
                massQueried info =
                  withHttpServer (holding info) $ \base _ _ -> do
                    let root = tmpBase </> "nova-nix-test-substitute-from-caches-mass-query"
                        config = (defaultBuildConfig (StoreDir root)) {bcCaches = [Subst.CacheConfig base [key] [] Subst.RequireSigs], bcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}}
                    bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
                      bracket (openStore testLogger (StoreDir root)) closeStore $ \store ->
                        substitutablePaths config store [dep, top]
            unwanted <- massQueried "StoreDir: /nix/store\nPriority: 40\n"
            wanted <- massQueried (cacheInfoStating 40)
            pure (assertEqual "the paths found, of a cache that states no WantMassQuery and of one that states 1" (Right Set.empty, Right (Set.singleton top)) (unwanted, wanted)),
          -- Upstream gives each wanted output a goal of its own
          -- (DerivationGoal::haveDerivation in derivation-goal.cc at
          -- 2.24.9, one DerivationGoal for each output at 2.36.0): out's
          -- arrives and is registered, dev's finds no substitute, and the
          -- derivation builds beside out, which it leaves as the cache
          -- served it.
          runTestM "of two outputs the one a cache holds is substituted and registered, and the build makes the other beside it" $ do
            result <- substitutedFrom "one-of-two" key [const . outOnly] builtMulti
            pure $
              assertEqual
                "result, what out and dev hold, and requests"
                ((BuildSuccess multiOut, [Just "multi\n", Just "built\n"]), [map narInfoRequest [multiOut, multiDev] ++ [narRequest multiOut]])
                result,
          -- The first cache no longer holds dev's NAR and fails to deliver
          -- out's, and the next holds out alone.  Upstream's goal for out
          -- arrives from the next cache and dev's ends for want of a
          -- substitute, so no goal failed and the derivation builds beside
          -- out (DerivationGoal::outputsSubstitutionTried in
          -- derivation-goal.cc at 2.24.9, DerivationGoal::haveDerivation at
          -- 2.36.0).
          runTestM "an output that fails at one cache and arrives from the next is registered, and its derivation builds when a sibling has no cache left" $ do
            let first target _
                  | target == narRequest multiDev = notFound
                  | target == narRequest multiOut = unavailable
                  | otherwise = bothOutputs target
            result <- substitutedFrom "sibling-out" key [first, const . outOnly] builtMulti
            pure $
              assertEqual
                "result, what out and dev hold, and requests"
                ( (BuildSuccess multiOut, [Just "multi\n", Just "built\n"]),
                  [ map narInfoRequest [multiOut, multiDev] ++ replicate 5 (narRequest multiOut) ++ [narRequest multiDev],
                    [narInfoRequest multiOut, narRequest multiOut, narInfoRequest multiDev]
                  ]
                )
                result,
          -- Out fails at the first cache and arrives from the next, and dev
          -- arrives from the first, which would no longer hold its NAR if
          -- asked again.  Each goal runs its own course, so dev is fetched
          -- once, and with both outputs valid nothing builds.
          runTestM "an output that fails at one cache and arrives from the next leaves its sibling to arrive from the first, fetched once" $ do
            let first target earlier
                  | target == narRequest multiOut = unavailable
                  | target == narRequest multiDev && earlier > 0 = notFound
                  | otherwise = bothOutputs target
            result <- substitutedFrom "sibling-once" key [first, const . outOnly] builtMulti
            pure $
              assertEqual
                "result, what out and dev hold, and requests"
                ( (BuildSuccess multiOut, [Just "multi\n", Just "multi-dev\n"]),
                  [ map narInfoRequest [multiOut, multiDev] ++ replicate 5 (narRequest multiOut) ++ [narRequest multiDev],
                    [narInfoRequest multiOut, narRequest multiOut]
                  ]
                )
                result
        ]

-- | 'buildWithDeps' against a loopback cache, for inputs asked for some
-- of their outputs: each is realised for the outputs its dependent's
-- @.drv@ names, as upstream's goal for it is (@checkPathValidity@ and
-- @haveDerivation@, derivation-goal.cc at 2.24.9).  lib has the outputs
-- out, dev and doc, and the cache never serves doc.
testWantedOutputsIO :: IO [Bool]
testWantedOutputsIO = withTestShell $ \shell -> do
  putStrLn "builder/wanted-outputs"
  tmpBase <- getTemporaryDirectory
  let libOut = StorePath (T.replicate 32 "1") "lib"
      libDev = StorePath (T.replicate 32 "2") "lib-dev"
      libDoc = StorePath (T.replicate 32 "3") "lib-doc"
      midOut = StorePath (T.replicate 32 "4") "mid"
      appOut = StorePath (T.replicate 32 "5") "app"
      -- lib.drv sorts before mid.drv, so app's request for lib comes
      -- before mid's.
      libDrvSP = StorePath (T.replicate 32 "f") "lib.drv"
      midDrvSP = StorePath (T.replicate 32 "g") "mid.drv"
      appDrvSP = StorePath (T.replicate 32 "6") "app.drv"
      outNar = NAR.serialise (NAR.NarRegular False "cache out\n")
      devNar = NAR.serialise (NAR.NarRegular False "cache dev\n")
      narInfoTarget sp = "/" <> TE.encodeUtf8 (spHash sp) <> ".narinfo"
      derivationOf name outputs inputs script =
        Derivation
          { drvOutputs = [DerivationOutput outputName sp "" "" | (outputName, sp) <- outputs],
            drvInputDrvs = Map.fromList inputs,
            drvInputSrcs = [],
            drvPlatform = currentPlatform,
            drvBuilder = TE.encodeUtf8 shell,
            drvArgs = ["-c", script],
            drvEnv = Map.singleton "name" name
          }
      libDrv = derivationOf "lib" [("out", libOut), ("dev", libDev), ("doc", libDoc)] []
      midDrv = derivationOf "mid" [("out", midOut)] [(libDrvSP, ["out"])] "echo built > $out"
      appDrv inputs = derivationOf "app" [("out", appOut)] inputs "echo built > $out"
      contents store sp = either (const Nothing) Just <$> (try (BS.readFile (storePathToFilePath (stDir store) sp)) :: IO (Either IOException BS.ByteString))
      -- Build app, over lib and mid as it asks for them, against a cache
      -- serving these files under a trusted key: the result, the requests
      -- the cache saw, what lib's three outputs hold, and whether mid's
      -- output is valid.
      realised key label served libScript inputs =
        withBinaryCache (\target _ -> maybe (Send (httpResponse "404 Not Found" "")) (Send . httpResponse "200 OK") (lookup target served)) $ \base requests -> do
          let root = tmpBase </> ("nova-nix-test-wanted-outputs-" ++ label)
              config = (defaultBuildConfig (StoreDir root)) {bcCaches = [Subst.CacheConfig base [key] [] Subst.RequireSigs]}
          bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
            bracket (openStore testLogger (StoreDir root)) closeStore $ \store -> do
              writeDrv store (libDrv libScript) libDrvSP
              writeDrv store midDrv midDrvSP
              writeDrv store (appDrv inputs) appDrvSP
              result <- buildWithDeps config store (appDrv inputs) appDrvSP
              seen <- requests
              held <- mapM (contents store) [libOut, libDev, libDoc]
              midValid <- isValid store midOut
              pure (result, seen, held, midValid)
      signed = do
        (key, outNarInfo) <- signedTestNarInfo libOut [] "nar/lib.nar" outNar
        (_, devReferencingOut) <- signedTestNarInfo libDev [libOut] "nar/lib-dev.nar" devNar
        (_, devAlone) <- signedTestNarInfo libDev [] "nar/lib-dev.nar" devNar
        pure (key, outNarInfo, devReferencingOut, devAlone)
  case signed of
    Left err -> (: []) <$> runTest "wanted-outputs setup" (Fail (T.pack err))
    Right (key, outNarInfo, devReferencingOut, devAlone) -> do
      let served narInfos nars = [(narInfoTarget sp, TE.encodeUtf8 narInfo) | (sp, narInfo) <- narInfos] ++ nars
      sequence
        [ -- lib's builder fails if it runs.
          runTestM "a dependency on one output fetches that output and its closure only, and builds nothing for the rest" $ do
            (result, seen, held, _) <-
              realised
                key
                "one-output"
                (served [(libDev, devReferencingOut), (libOut, outNarInfo)] [("/nar/lib-dev.nar", devNar), ("/nar/lib.nar", outNar)])
                "exit 1"
                [(libDrvSP, ["dev"])]
            pure $
              assertEqual
                "result, lib's outputs, and whether doc was asked for"
                (BuildSuccess appOut, [Just "cache out\n", Just "cache dev\n", Nothing], False)
                (result, held, narInfoTarget libDoc `elem` seen),
          -- lib's dev comes from the cache for app.  mid's request for out,
          -- which no cache serves, then builds lib beside the dev it has.
          runTestM "a later request for another output of the same derivation builds it" $ do
            (result, _, held, midValid) <-
              realised
                key
                "later-request"
                (served [(libDev, devAlone)] [("/nar/lib-dev.nar", devNar)])
                "echo built > $out && echo built > $dev && echo built > $doc"
                [(libDrvSP, ["dev"]), (midDrvSP, ["out"])]
            pure $
              assertEqual
                "result, lib's outputs, and whether mid's is valid"
                (BuildSuccess appOut, [Just "built\n", Just "cache dev\n", Just "built\n"], True)
                (result, held, midValid)
        ]

-- | Run an action against loopback servers, one for each route, with each
-- one's base URL and the requests it saw.
withCaches :: [BS.ByteString -> Int -> Reply] -> ([(Text, IO [BS.ByteString])] -> IO a) -> IO a
withCaches [] action = action []
withCaches (route : rest) action =
  withBinaryCache route $ \base requests ->
    withCaches rest (\others -> action ((base, requests) : others))

-- ---------------------------------------------------------------------------
-- Tests: Builder (Phase 2, Batch 4)
-- ---------------------------------------------------------------------------

-- | 'mkTestBuildDrv' with a fixed-output spec: registration must
-- re-verify the placed bytes against the declared digest.
mkFixedOutputDrv :: Text -> StorePath -> Text -> Text -> Text -> Derivation
mkFixedOutputDrv shell outSP script algoField hexDigest =
  (mkTestBuildDrv shell outSP script)
    { drvOutputs =
        [ DerivationOutput
            { doName = "out",
              doPath = outSP,
              doHashAlgo = algoField,
              doHash = hexDigest
            }
        ]
    }

-- | On Windows the test shell is the first @bash.exe@ along the search
-- path that the Windows directory does not hold, since its own is the WSL
-- launcher: an entry under it is passed over whatever its case or
-- separators, and the first other bash in path order is the one found.
testShellSearch :: IO [Bool]
testShellSearch = do
  putStrLn "builder/test-shell-search"
  let present :: [FilePath]
      present =
        [ "C:\\Windows\\System32\\bash.exe",
          "C:\\Windows\\SysWOW64\\bash.exe",
          "C:\\Windows.old\\bin\\bash.exe",
          "D:\\Git\\bin\\bash.exe",
          "E:\\Msys\\usr\\bin\\bash.exe"
        ]
      found windowsDir dirs = runIdentity (firstBashIn (pure . (`elem` present)) windowsDir dirs)
  sequence
    [ runTest "a bash under the Windows directory is passed over, whatever its case or separators, and the first other bash in path order is found" $
        assertEqual "bash" (Just "D:\\Git\\bin\\bash.exe") (found "C:\\Windows" ["C:\\Windows\\System32", "c:/WINDOWS/syswow64/", "D:\\Git\\bin", "E:\\Msys\\usr\\bin"]),
      runTest "the first of two bashes outside the Windows directory is the one found" $
        assertEqual "bash" (Just "E:\\Msys\\usr\\bin\\bash.exe") (found "C:\\Windows" ["E:\\Msys\\usr\\bin", "D:\\Git\\bin"]),
      runTest "the Windows directory is matched whatever case its own spelling has" $
        assertEqual "bash" (Just "D:\\Git\\bin\\bash.exe") (found "c:\\windows" ["C:\\WINDOWS\\System32", "D:\\Git\\bin"]),
      runTest "a directory whose name only begins as the Windows directory's does is not under it" $
        assertEqual "bash" (Just "C:\\Windows.old\\bin\\bash.exe") (found "C:\\Windows" ["C:\\Windows.old\\bin"]),
      runTest "a path with no bash outside the Windows directory finds none" $
        assertEqual "bash" Nothing (found "C:\\Windows" ["C:\\Windows\\System32", "F:\\Empty"])
    ]

testBuilder :: IO [Bool]
testBuilder = withTestShell $ \shell -> do
  putStrLn "builder"
  sequence
    [ -- Build simple script that writes to $out
      runTestM "build simple script" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder1"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa1" "simple-test"
            drv = mkTestBuildDrv shell outSP "mkdir -p $out && echo hello > $out/result.txt"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        let ret = case result of
              BuildSuccess sp -> assertEqual "success path" outSP sp
              BuildFailure msg code -> Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg)
        forceRemoveIfExists tmpStore
        pure ret,
      -- Build with specific file content
      runTestM "build writes file content" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder2"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "content-test"
            drv = mkTestBuildDrv shell outSP "mkdir -p $out && echo 'test content 42' > $out/data.txt"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            let dataFile = storePathToFilePath (stDir store) outSP </> "data.txt"
            content <- TIO.readFile dataFile
            pure $
              if T.strip content == "test content 42"
                then Pass
                else Fail ("unexpected content: " <> content)
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- Missing builder fails
      runTestM "missing builder fails" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder3"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "cccccccccccccccccccccccccccccccc" "fail-test"
            drv =
              Derivation
                { drvOutputs = [DerivationOutput "out" outSP "" ""],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = "/nonexistent/builder",
                  drvArgs = [],
                  drvEnv = Map.empty
                }
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure _ _ -> Pass
          BuildSuccess _ -> Fail "expected failure for missing builder",
      -- Exit failure returns error code
      runTestM "exit failure returns error code" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder4"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "dddddddddddddddddddddddddddddddd" "exitfail"
            drv = mkTestBuildDrv shell outSP "exit 42"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure _ code -> if code == 42 then Pass else Fail ("expected code 42, got " <> T.pack (show code))
          BuildSuccess _ -> Fail "expected failure",
      -- A builder that throws (a nonexistent executable) leaves nothing
      -- in the directory that holds the store's build directories.
      runTestM "crashed build removes its build dir" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-leak"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "pppppppppppppppppppppppppppppppp" "leaktest"
            drv = mkTestBuildDrv (T.pack (tmpBase </> "no-such-builder.exe")) outSP "unused"
            config = defaultBuildConfig (stDir store)
            buildsRoot = takeDirectory (buildDirFor (stDir store) outSP)
        result <- buildDerivation config store drv testDrvPath
        leftovers <- do
          exists <- doesDirectoryExist buildsRoot
          if exists then Dir.listDirectory buildsRoot else pure []
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure _ _
            | null leftovers -> Pass
            | otherwise -> Fail ("build dir leaked: " <> T.pack (show leftovers))
          BuildSuccess _ -> Fail "expected failure for a nonexistent builder",
      -- A derivation carrying __json is built as upstream builds one: its
      -- attributes, outputs included, arrive as .attrs.json and .attrs.sh
      -- and none of them as a variable.  The builder copies both files
      -- out, finding $out where a structured builder must, in the files.
      runTestM "structured attributes reach the builder as .attrs.json and .attrs.sh" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-structured"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ssssssssssssssssssssssssssssssss" "structured"
            outText = T.pack (storePathToFilePath (stDir store) outSP)
            attrs =
              "{\"greeting\":\"it's\",\"list\":[\"a\",1,true,null],\"nested\":{\"k\":\"v\"},\"outputs\":[\"out\"],\"self\":\""
                <> hashPlaceholder "out"
                <> "/bin\"}"
            script =
              T.unlines
                [ "probe=\"${out-unset}|${__json-unset}|${greeting-unset}\"",
                  -- Under structured attributes no variable the derivation
                  -- sets reaches the builder, so the tools are named whole.
                  "out=$(/usr/bin/sed -n \"/^declare -A outputs=/s/.*\\['out'\\]='\\([^']*\\)'.*/\\1/p\" \"$NIX_ATTRS_SH_FILE\")",
                  "/bin/mkdir \"$out\" && /bin/cp \"$NIX_ATTRS_JSON_FILE\" \"$out/attrs.json\" && /bin/cp \"$NIX_ATTRS_SH_FILE\" \"$out/attrs.sh\" && printf '%s' \"$probe\" > \"$out/env\""
                ]
            drv =
              (mkTestBuildDrv shell outSP script)
                { drvEnv = Map.fromList [("__json", TE.encodeUtf8 attrs), ("out", "/nix/store/ssssssssssssssssssssssssssssssss-structured")]
                }
            config = defaultBuildConfig (stDir store)
            jsonPath = "\"" <> T.replace "\\" "\\\\" outText <> "\""
            expectedJson =
              "{\"greeting\":\"it's\",\"list\":[\"a\",1,true,null],\"nested\":{\"k\":\"v\"},\"outputs\":{\"out\":"
                <> jsonPath
                <> "},\"self\":"
                <> T.dropEnd 1 jsonPath
                <> "/bin\"}"
            expectedShell =
              T.concat
                [ "declare greeting='it'\\''s'\n",
                  "declare -a list=('a' 1 1 '' )\n",
                  "declare -A nested=(['k']='v' )\n",
                  "declare -A outputs=(['out']='" <> outText <> "' )\n",
                  "declare self='" <> outText <> "/bin'\n"
                ]
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            let outDir = storePathToFilePath (stDir store) outSP
            json <- BS.readFile (outDir </> "attrs.json")
            shellText <- BS.readFile (outDir </> "attrs.sh")
            probe <- BS.readFile (outDir </> "env")
            pure $
              assertEqual "attrs.json" (TE.encodeUtf8 expectedJson) json
                `andThen` assertEqual "attrs.sh" (TE.encodeUtf8 expectedShell) shellText
                `andThen` assertEqual "no attribute is a variable" "unset|unset|unset" probe
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- An attribute passAsFile names arrives as upstream's file in the
      -- build directory, named by fooPath: its store path and placeholder
      -- rewritten as a variable's would be, its other bytes as they are,
      -- invalid UTF-8 included.  Neither it nor a name with no attribute
      -- behind it is a variable.
      runTestM "passAsFile attributes reach the builder as files in the build directory" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-passasfile"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "gggggggggggggggggggggggggggggggg" "passasfile"
            outDir = storePathToFilePath (stDir store) outSP
            dep = "/dddddddddddddddddddddddddddddddd-dep"
            value = "\xff " <> TE.encodeUtf8 ("/nix/store" <> dep <> " " <> hashPlaceholder "out")
            expected = "\xff " <> TE.encodeUtf8 (T.pack (unStoreDir (stDir store)) <> dep <> " " <> T.pack outDir)
            script = "mkdir \"$out\" && cp \"$fooPath\" \"$out/foo\" && printf '%s|%s|%s' \"${foo-unset}\" \"${missingPath-unset}\" \"$fooPath\" > \"$out/env\""
            base = mkTestBuildDrv shell outSP script
            drv = base {drvEnv = Map.union (Map.fromList [("foo", value), ("passAsFile", "foo missing")]) (drvEnv base)}
            config = defaultBuildConfig (stDir store)
            fooFile = buildDirFor (stDir store) outSP </> ".attr-1bp7cri8hplaz6hbz0v4f0nl44rl84q1sg25kgwqzipzd1mv89ic"
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            contents <- BS.readFile (outDir </> "foo")
            probe <- BS.readFile (outDir </> "env")
            pure $
              assertEqual "file contents" expected contents
                `andThen` assertEqual "variables" (TE.encodeUtf8 ("unset|unset|" <> T.pack fooFile)) probe
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- Output at expected path
      runTestM "output at expected store path" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder5"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "cccccccccccccccccccccccccccccccc" "pathtest"
            drv = mkTestBuildDrv shell outSP "mkdir -p $out && touch $out/marker"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            let expectedDir = storePathToFilePath (stDir store) outSP
            exists <- doesDirectoryExist expectedDir
            pure $ if exists then Pass else Fail "output dir doesn't exist at expected path"
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- A leftover tree at the output path that is NOT valid in the DB has
      -- unknowable integrity (interrupted earlier run); the build replaces
      -- it with the fresh output - upstream's delete-then-move - clearing
      -- read-only marks rather than adopting stale bytes.
      runTestM "stale leftover output is replaced by the fresh build" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-stale"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "qqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq" "staletest"
            drv = mkTestBuildDrv shell outSP "mkdir -p $out && echo fresh > $out/data.txt"
            config = defaultBuildConfig (stDir store)
            targetPath = storePathToFilePath (stDir store) outSP
        -- Fake the interrupted run: stale read-only content at the output's
        -- store location, never registered.
        createDirectoryIfMissing True targetPath
        TIO.writeFile (targetPath </> "data.txt") "stale"
        canonicalizeMetadata targetPath
        result <- buildDerivation config store drv testDrvPath
        content <- TIO.readFile (targetPath </> "data.txt")
        registered <- isValid store outSP
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildSuccess _
            | T.strip content == "fresh" && registered -> Pass
            | otherwise -> Fail ("expected fresh registered content, got: " <> content)
          BuildFailure msg code -> Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg),
      -- Path registered in DB after build
      runTestM "path registered in DB" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder6"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ffffffffffffffffffffffffffffffff" "dbtest"
            drv = mkTestBuildDrv shell outSP "mkdir -p $out && touch $out/file"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            valid <- isValid store outSP
            pure $ if valid then Pass else Fail "path not valid in DB after build"
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- Multiple outputs
      runTestM "multiple outputs" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder7"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ggggggggggggggggggggggggggggggg1" "multi"
            devSP = StorePath "ggggggggggggggggggggggggggggggg2" "multi-dev"
            drv =
              Derivation
                { drvOutputs =
                    [ DerivationOutput "out" outSP "" "",
                      DerivationOutput "dev" devSP "" ""
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = TE.encodeUtf8 shell,
                  drvArgs = ["-c", "mkdir -p $out && echo lib > $out/lib.txt && mkdir -p $dev && echo headers > $dev/include.h"],
                  drvEnv = Map.union (Map.fromList [("name", "multi")]) hostToolsEnv
                }
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            outExists <- doesDirectoryExist (storePathToFilePath (stDir store) outSP)
            devExists <- doesDirectoryExist (storePathToFilePath (stDir store) devSP)
            pure $
              if outExists && devExists
                then Pass
                else Fail ("out exists=" <> T.pack (show outExists) <> " dev exists=" <> T.pack (show devExists))
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      -- Upstream records the .drv as every output's deriver
      -- (registerOutputs in local-derivation-goal.cc at 2.24.9,
      -- derivation-builder-impl.cc at 2.36.0), and a push names it in the
      -- narinfo's Deriver field, a basename as on the wire.
      runTestM "every built output names its .drv as its deriver, and a push's narinfo carries it" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-deriver"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ggggggggggggggggggggggggggggggg9" "deriver"
            devSP = StorePath "gggggggggggggggggggggggggggggggb" "deriver-dev"
            drv =
              (mkTestBuildDrv shell outSP "mkdir -p $out $dev")
                { drvOutputs = [DerivationOutput "out" outSP "" "", DerivationOutput "dev" devSP "" ""]
                }
            drvText = T.pack (storePathToFilePath (stDir store) testDrvPath)
        result <- buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath
        ret <- case result of
          BuildSuccess _ -> do
            derivers <- traverse (fmap (>>= piDeriver) . queryPathInfo (stDB store)) [outSP, devSP]
            prepared <- runExceptT (preparePath PushNone (localPushSource store) outSP)
            pure $
              assertEqual "derivers" [Just drvText, Just drvText] derivers
                `andThen` assertRight
                  "push"
                  prepared
                  ( \(artifact, info) ->
                      let narInfo = fst (mkNarInfo artifact outSP info)
                       in assertEqual "Deriver" (Just (storePathBasename testDrvPath)) (NarInfo.niDeriver narInfo)
                            `andThen` assertEqual
                              "rendered"
                              True
                              (("\nDeriver: " <> storePathBasename testDrvPath <> "\n") `T.isInfixOf` NarInfo.renderNarInfo narInfo)
                  )
          BuildFailure msg code -> pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        closeStore store
        forceRemoveIfExists tmpStore
        pure ret,
      runTestM "partial rebuild failure preserves a valid sibling output" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-partial-valid"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ggggggggggggggggggggggggggggggg3" "partial-main"
            devSP = StorePath "ggggggggggggggggggggggggggggggg4" "partial-dev"
            mkDrv script =
              Derivation
                { drvOutputs =
                    [ DerivationOutput "out" outSP "" "",
                      DerivationOutput "dev" devSP "" ""
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = TE.encodeUtf8 shell,
                  drvArgs = ["-c", script],
                  drvEnv = Map.union (Map.fromList [("name", "partial-valid")]) hostToolsEnv
                }
            config = defaultBuildConfig (stDir store)
            devPath = storePathToFilePath (stDir store) devSP
        initial <- buildDerivation config store (mkDrv "mkdir -p $out $dev && echo main > $out/value && echo keep > $dev/value") testDrvPath
        deleted <- deleteNamed store (spHash outSP <> "-" <> spName outSP)
        rebuilt <- buildDerivation config store (mkDrv "mkdir -p $out && echo partial > $out/value && exit 1") testDrvPath
        devOnDisk <- Dir.doesPathExist devPath
        devValid <- isValid store devSP
        devContents <- if devOnDisk then T.strip <$> TIO.readFile (devPath </> "value") else pure ""
        closeStore store
        forceRemoveIfExists tmpStore
        let deletedFirst = either (const False) (\outcome -> doRowRemoved outcome && doTreeRemoved outcome) deleted
        pure $ case (initial, rebuilt) of
          (BuildSuccess _, BuildFailure _ _)
            | deletedFirst && devOnDisk && devValid && devContents == "keep" -> Pass
            | otherwise -> Fail "failed partial rebuild removed or changed its valid sibling output"
          _ -> Fail "partial rebuild test setup did not reach the expected states",
      -- The shape the reviewer's blocker had: a package with a dev output
      -- has ONE builder writing both, so a partial rebuild hands that
      -- builder a $dev that is valid, registered and sealed read-only.
      -- Writing there has to work and must not disturb what is registered.
      runTestM "partial rebuild writes both outputs and leaves the valid one alone" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-partial-both"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ggggggggggggggggggggggggggggggg5" "both-main"
            devSP = StorePath "ggggggggggggggggggggggggggggggg6" "both-dev"
            mkDrv script =
              Derivation
                { drvOutputs =
                    [ DerivationOutput "out" outSP "" "",
                      DerivationOutput "dev" devSP "" ""
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = TE.encodeUtf8 shell,
                  drvArgs = ["-c", script],
                  drvEnv = Map.union (Map.fromList [("name", "partial-both")]) hostToolsEnv
                }
            config = defaultBuildConfig (stDir store)
            devPath = storePathToFilePath (stDir store) devSP
            outPath = storePathToFilePath (stDir store) outSP
            -- Both outputs, every time, as a real multi-output builder does.
            writeBoth v = "mkdir -p $out $dev && echo " <> v <> " > $out/value && echo " <> v <> " > $dev/value"
        initial <- buildDerivation config store (mkDrv (writeBoth "first")) testDrvPath
        deleted <- deleteNamed store (spHash outSP <> "-" <> spName outSP)
        rebuilt <- buildDerivation config store (mkDrv (writeBoth "second")) testDrvPath
        outContents <- T.strip <$> TIO.readFile (outPath </> "value")
        devContents <- T.strip <$> TIO.readFile (devPath </> "value")
        devValid <- isValid store devSP
        outValid <- isValid store outSP
        closeStore store
        forceRemoveIfExists tmpStore
        let deletedFirst = either (const False) (\outcome -> doRowRemoved outcome && doTreeRemoved outcome) deleted
        pure $ case (initial, rebuilt) of
          (BuildSuccess _, BuildSuccess _)
            | not deletedFirst -> Fail "partial rebuild setup did not delete the first output"
            -- The valid sibling keeps the bytes its NarHash describes: the
            -- builder wrote to a scratch path, not to it.
            | devContents /= "first" -> Fail ("valid sibling was overwritten: " <> devContents)
            | outContents /= "second" -> Fail ("rebuilt output has the wrong contents: " <> outContents)
            | not (outValid && devValid) -> Fail "both outputs should be valid after the rebuild"
            | otherwise -> Pass
          (_, BuildFailure msg _) -> Fail ("a builder writing both outputs failed the rebuild: " <> bytesText msg)
          _ -> Fail "partial rebuild test setup did not reach the expected states",
      -- The scratch path is discarded after the build, so an output that
      -- records it would be left naming nothing.  The hash is rewritten to
      -- the sibling's final one, as upstream rewrites it, and what is
      -- registered is the rewritten output's hash and size.
      runTestM "an output recording a valid sibling's scratch path names the sibling" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-scratch-leak"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "ggggggggggggggggggggggggggggggg7" "leak-main"
            devSP = StorePath "ggggggggggggggggggggggggggggggg8" "leak-dev"
            mkDrv script =
              Derivation
                { drvOutputs =
                    [ DerivationOutput "out" outSP "" "",
                      DerivationOutput "dev" devSP "" ""
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = TE.encodeUtf8 shell,
                  drvArgs = ["-c", script],
                  drvEnv = Map.union (Map.fromList [("name", "scratch-leak")]) hostToolsEnv
                }
            config = defaultBuildConfig (stDir store)
            devPath = storePathToFilePath (stDir store) devSP
            outPath = storePathToFilePath (stDir store) outSP
        initial <- buildDerivation config store (mkDrv "mkdir -p $out $dev && echo first > $out/value && echo first > $dev/value") testDrvPath
        deleted <- deleteNamed store (spHash outSP <> "-" <> spName outSP)
        -- \$dev now names a scratch path, and the builder bakes it into $out
        -- the way a compiler driver or a libtool archive would.
        rebuilt <- buildDerivation config store (mkDrv "mkdir -p $out $dev && echo $dev > $out/recorded && echo first > $dev/value") testDrvPath
        devContents <- T.strip <$> TIO.readFile (devPath </> "value")
        recorded <- T.strip <$> TIO.readFile (outPath </> "recorded")
        devValid <- isValid store devSP
        outValid <- isValid store outSP
        references <- queryReferences (stDB store) outSP
        registered <- fmap (\info -> (piNarHash info, piNarSize info)) <$> queryPathInfo (stDB store) outSP
        whole <- NAR.serialise <$> ExecBit.serialiseFromPath (volumeCaseHack (stCaseSensitivity store)) outPath
        closeStore store
        forceRemoveIfExists tmpStore
        let deletedFirst = either (const False) (\outcome -> doRowRemoved outcome && doTreeRemoved outcome) deleted
        pure $ case (initial, rebuilt) of
          (BuildSuccess _, BuildSuccess _)
            | not deletedFirst -> Fail "scratch-leak setup did not delete the first output"
            | not (outValid && devValid) -> Fail "both outputs should be valid after the rebuild"
            | devContents /= "first" -> Fail ("valid sibling was overwritten: " <> devContents)
            | recorded /= T.pack devPath -> Fail ("the output did not name the sibling: " <> recorded)
            | map (T.takeEnd (T.length (spName devSP))) references /= [spName devSP] -> Fail ("expected only the sibling as a reference: " <> T.pack (show references))
            | registered /= Just (CHash.formatNixHash (CHash.hashBytes whole), BS.length whole) -> Fail ("the registered hash and size are not the output's: " <> T.pack (show registered))
            | otherwise -> Pass
          (_, BuildFailure msg _) -> Fail ("the rebuild failed: " <> bytesText msg)
          _ -> Fail "scratch-leak test setup did not reach the expected states",
      -- Builder succeeds but doesn't create $out, so the build fails
      runTestM "missing output fails build" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-noout"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiiii" "nooutput"
            drv = mkTestBuildDrv shell outSP "echo 'forgot to create output'"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure msg _ ->
            if T.isInfixOf "outputs missing" (bytesText msg)
              then Pass
              else Fail ("expected 'outputs missing' error, got: " <> bytesText msg)
          BuildSuccess _ -> Fail "expected failure when builder doesn't create $out",
      runTestM "missing sibling output cleans produced orphan" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-partial-missing"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiii1" "partial-output"
            devSP = StorePath "iiiiiiiiiiiiiiiiiiiiiiiiiiiiiii2" "missing-output"
            drv =
              Derivation
                { drvOutputs =
                    [ DerivationOutput "out" outSP "" "",
                      DerivationOutput "dev" devSP "" ""
                    ],
                  drvInputDrvs = Map.empty,
                  drvInputSrcs = [],
                  drvPlatform = currentPlatform,
                  drvBuilder = TE.encodeUtf8 shell,
                  drvArgs = ["-c", "mkdir -p $out && echo orphan > $out/value"],
                  drvEnv = Map.union (Map.fromList [("name", "partial-missing")]) hostToolsEnv
                }
            config = defaultBuildConfig (stDir store)
            outPath = storePathToFilePath (stDir store) outSP
            devPath = storePathToFilePath (stDir store) devSP
        result <- buildDerivation config store drv testDrvPath
        outOnDisk <- Dir.doesPathExist outPath
        devOnDisk <- Dir.doesPathExist devPath
        outValid <- isValid store outSP
        devValid <- isValid store devSP
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure msg _
            | "outputs missing" `T.isInfixOf` bytesText msg && not outOnDisk && not devOnDisk && not outValid && not devValid -> Pass
            | otherwise -> Fail ("missing-output failure left store state behind: " <> bytesText msg)
          BuildSuccess _ -> Fail "partial-output builder unexpectedly succeeded",
      -- File output (not directory) should succeed
      runTestM "file output succeeds" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-fileout"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "jjjjjjjjjjjjjjjjjjjjjjjjjjjjjj" "fileout"
            drv = mkTestBuildDrv shell outSP "echo 'I am a file output' > $out"
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildSuccess sp -> assertEqual "file output path" outSP sp
          BuildFailure msg code -> Fail ("file output build failed (" <> T.pack (show code) <> "): " <> bytesText msg),
      -- Cleanup after failure
      runTestM "cleanup after failure" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder8"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "hhhhhhhhhhhhhhhhhhhhhhhhhhhhhhhh" "cleantest"
            drv = mkTestBuildDrv shell outSP "exit 1"
            config = defaultBuildConfig (stDir store)
        _ <- buildDerivation config store drv testDrvPath
        buildDirExists <- doesDirectoryExist (buildDirFor (stDir store) outSP)
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ if not buildDirExists then Pass else Fail "build dir not cleaned up after failure",
      -- Fixed-output: registration re-checks the placed bytes
      runTestM "fixed-output flat output verifies and registers" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-fo1"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let payload = "fixed output payload\n"
            digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" payload)
            outSP = StorePath "ffffffffffffffffffffffffffffff01" "fo-flat-good"
            drv = mkFixedOutputDrv shell outSP "printf 'fixed output payload\\n' > $out" "sha256" digest
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        registered <- isValid store outSP
        info <- queryPathInfo (stDB store) outSP
        closeStore store
        forceRemoveIfExists tmpStore
        -- The address the output was checked against, as upstream records
        -- a fixed output's.
        let address = Hash.rawHashWithAlgo "sha256" payload >>= Proto.contentAddressFromParts (Proto.FixedMethod FlatIngestion) "sha256"
        pure $ case result of
          BuildSuccess _
            | not registered -> Fail "built but not registered valid"
            | otherwise -> assertEqual "trust" (Just (Ultimate, address)) ((\recorded -> (piUltimate recorded, piContentAddress recorded)) <$> info)
          BuildFailure msg code -> Fail ("expected success (" <> T.pack (show code) <> "): " <> bytesText msg),
      -- The impureEnvVars carve-out: a fixed-output derivation's
      -- listed ambient variables reach the scrubbed build, an absent
      -- listed name arrives as the EMPTY STRING (present, not omitted,
      -- upstream's value_or("")), and everything else stays scrubbed.
      runTestM "impureEnvVars reach a fixed-output build, absent names as empty" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-impure1"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        setEnv "NOVA_TEST_IMPURE" "proxy-ok"
        unsetEnv "NOVA_TEST_ABSENT"
        let payload = "fixed output payload\n"
            digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" payload)
            outSP = StorePath "ffffffffffffffffffffffffffffff03" "fo-impure-env"
            script = "[ \"$NOVA_TEST_IMPURE\" = \"proxy-ok\" ] && [ \"${NOVA_TEST_ABSENT+set}\" = \"set\" ] && [ -z \"$NOVA_TEST_ABSENT\" ] && printf 'fixed output payload\\n' > $out"
            baseDrv = mkFixedOutputDrv shell outSP script "sha256" digest
            drv = baseDrv {drvEnv = Map.insert "impureEnvVars" "NOVA_TEST_IMPURE NOVA_TEST_ABSENT" (drvEnv baseDrv)}
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        unsetEnv "NOVA_TEST_IMPURE"
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildSuccess _ -> Pass
          BuildFailure msg code -> Fail ("carve-out did not reach the build (" <> T.pack (show code) <> "): " <> bytesText msg),
      runTestM "impureEnvVars are ignored for a non-fixed-output build" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-impure2"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        setEnv "NOVA_TEST_IMPURE" "must-not-leak"
        let outSP = StorePath "ffffffffffffffffffffffffffffff04" "impure-scrubbed"
            script = "[ -z \"${NOVA_TEST_IMPURE-}\" ] && echo ok > $out"
            baseDrv = mkTestBuildDrv shell outSP script
            drv = baseDrv {drvEnv = Map.insert "impureEnvVars" "NOVA_TEST_IMPURE" (drvEnv baseDrv)}
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        unsetEnv "NOVA_TEST_IMPURE"
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildSuccess _ -> Pass
          BuildFailure msg code -> Fail ("ambient leaked into a non-fixed-output build (" <> T.pack (show code) <> "): " <> bytesText msg),
      -- Exec takes each argument and NAME=VALUE entry as a C string, so
      -- upstream's builder gets each up to its first NUL.  Uncut, a NUL in
      -- an entry is one the process library refuses to spawn with, and on
      -- Windows one that starts another variable or ends the command line.
      runTestM "a NUL ends each argument and environment entry a builder gets, as exec ends them" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-nul"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaz" "nul-ends"
            script = "printf '%s|%s|%s|%s\\n' \"$0\" \"$1\" \"$smuggled\" \"${INJECTED-unset}\" > $out"
            base = mkTestBuildDrv shell outSP script
            drv =
              base
                { drvArgs = drvArgs base ++ ["zero\0dropped", "one\0dropped"],
                  drvEnv = Map.insert "smuggled" "kept\0INJECTED=1" (drvEnv base)
                }
        result <- buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath
        seen <- case result of
          BuildSuccess _ -> BS.readFile (storePathToFilePath (stDir store) outSP)
          BuildFailure _ _ -> pure ""
        closeStore store
        forceRemoveIfExists tmpStore
        pure (assertEqual "build" (BuildSuccess outSP) result `andThen` assertEqual "what the builder was given" "zero|one|kept|unset\n" seen),
      -- Upstream refuses an output its group or anyone else may write
      -- before it reads or changes the output, since someone other than
      -- the build may have changed it; on Windows there is no such mode.
      runTestM "an output others could write is refused before it is made canonical, and none is registered" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-open-output"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaay" "open-output"
                outPath = storePathToFilePath (stDir store) outSP
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkTestBuildDrv shell outSP "mkdir $out && chmod 0777 $out") testDrvPath
            registered <- isValid store outSP
            left <- Dir.doesPathExist outPath
            closeStore store
            forceRemoveIfExists tmpStore
            pure $
              assertEqual "result" (failedText ("suspicious ownership or permission on '" <> T.pack outPath <> "' for output 'out'; rejecting this build output") 1) result
                `andThen` assertEqual "registered" False registered
                `andThen` assertEqual "left in the store" False left,
      -- A descriptor the builder passes out names the inode it wrote,
      -- which upstream replaces with a fresh copy before it hashes and
      -- registers a fixed output.  A process of the test's holds one open
      -- across the build and writes through it once the output is
      -- registered.
      runTestM "a descriptor held on a fixed output's file while it is built cannot change what is registered" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-fixed-fd"
                release = tmpBase </> "nova-nix-test-builder-fixed-fd.release"
            forceRemoveIfExists tmpStore
            Dir.removePathForcibly release
            store <- openStore testLogger (StoreDir tmpStore)
            let payload = "payload"
                digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" payload)
                outSP = StorePath "ffffffffffffffffffffffffffffff0y" "fixed-fd"
                outPath = storePathToFilePath (stDir store) outSP
                script = "printf payload > $out; while [ ! -e \"$release\" ]; do /bin/sleep 0.1; done"
                base = mkFixedOutputDrv shell outSP script "sha256" digest
                drv = base {drvEnv = Map.insert "release" (TE.encodeUtf8 (T.pack release)) (drvEnv base)}
                holder = (Proc.proc "/bin/sh" ["-c", "exec 3<>\"$1\"; echo ready; read -r _; printf tampered >&3", "sh", outPath]) {Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe}
            (result, seen) <- withAsync (buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath) $ \build -> do
              written <- waitUntil (Dir.doesPathExist outPath)
              Proc.withCreateProcess holder $ \holderIn holderOut _ holding -> case (written, holderIn, holderOut) of
                (True, Just toHolder, Just fromHolder) -> do
                  _ <- hGetLine fromHolder
                  BS.writeFile release ""
                  finished <- timeout processWaitMicros (wait build)
                  hPutStrLn toHolder "" >> hClose toHolder
                  _ <- Proc.waitForProcess holding
                  registered <- BS.readFile outPath
                  pure (finished, registered)
                _ -> pure (Nothing, "")
            closeStore store
            forceRemoveIfExists tmpStore
            Dir.removePathForcibly release
            pure (assertEqual "build" (Just (BuildSuccess outSP)) result `andThen` assertEqual "what is registered" payload seen),
      -- Upstream reads an output with lstat, so one that is a symlink is
      -- there whatever it names, nothing at all included.
      runTestM "an output that is a symlink naming nothing is an output, as upstream reads one" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-dangling"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaax" "dangling"
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkTestBuildDrv shell outSP "ln -s /nonexistent-nova-nix-target $out") testDrvPath
            target <- Dir.getSymbolicLinkTarget (storePathToFilePath (stDir store) outSP)
            closeStore store
            forceRemoveIfExists tmpStore
            pure (assertEqual "build" (BuildSuccess outSP) result `andThen` assertEqual "what it names" "/nonexistent-nova-nix-target" target),
      runTestM "a fixed output's copy an earlier run left half made is removed by the next build of it" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-builder-fresh-copy"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "payload")
            outSP = StorePath "ffffffffffffffffffffffffffffff0x" "fresh-copy"
            leftover = storePathToFilePath (stDir store) outSP <> ".tmp"
        createDirectoryIfMissing True leftover
        BS.writeFile (leftover </> "half") "made"
        result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkFixedOutputDrv shell outSP "exit 1" "sha256" digest) testDrvPath
        left <- Dir.doesPathExist leftover
        closeStore store
        forceRemoveIfExists tmpStore
        pure (assertEqual "build" (failedText (exitedMessage testDrvPath 1 [outSP]) 1) result `andThen` assertEqual "the copy left" False left),
      -- Upstream makes an output canonical before it reads it, so a file
      -- its builder left unreadable is read once it is 0444.
      runTestM "an output is made canonical before it is scanned, so a file its builder left unreadable is read" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-canonical-first"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaw" "canonical-first"
                outPath = storePathToFilePath (stDir store) outSP
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkTestBuildDrv shell outSP "mkdir $out && echo hidden > $out/file && chmod 0200 $out/file") testDrvPath
            mode <- fmap nsPermissions <$> nodeStatus (outPath </> "file")
            closeStore store
            forceRemoveIfExists tmpStore
            pure (assertEqual "build" (BuildSuccess outSP) result `andThen` assertEqual "the file's mode" (Just 0o444) mode),
      -- An output is canonical when it is read, so its owner may read every
      -- file of it by the mode.  A macOS access list can deny the read all
      -- the same, and making the file canonical leaves the list.
      runTestM "a build with an output file that cannot be read fails with the file's path, and leaves nothing" $
        if SI.os /= "darwin"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-denied-file"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaas" "denied-file"
                outPath = storePathToFilePath (stDir store) outSP
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkTestBuildDrv shell outSP "mkdir $out && echo hidden > $out/file && /bin/chmod +a 'everyone deny read' $out/file") testDrvPath
            valid <- isValid store outSP
            left <- Dir.doesPathExist outPath
            closeStore store
            forceRemoveIfExists tmpStore
            pure $
              assertEqual "build" (failedText ("build exception: " <> T.pack (outPath </> "file") <> ": reading file: permission denied (Permission denied)") 1) result
                `andThen` assertEqual "valid, on disk" (False, False) (valid, left),
      -- Upstream changes each node before it reads a directory, so an
      -- output directory its builder left unreadable is read, not refused.
      -- A divergence: upstream would make the directory 0444 and, run as a
      -- user other than root, fail to read beneath it.
      runTestM "an output directory its builder left readable but not searchable is read, and made 0555" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-unreadable-dir"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaav" "unreadable-dir"
                outPath = storePathToFilePath (stDir store) outSP
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkTestBuildDrv shell outSP "mkdir -p $out/d && touch $out/d/f && chmod 0644 $out/d") testDrvPath
            mode <- fmap nsPermissions <$> nodeStatus (outPath </> "d")
            closeStore store
            forceRemoveIfExists tmpStore
            pure (assertEqual "build" (BuildSuccess outSP) result `andThen` assertEqual "the directory's mode" (Just 0o555) mode),
      runTestM "a fresh copy that fails part way is removed, and what it was copying stays as it was" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tree = tmpBase </> "nova-nix-test-fresh-copy-fails"
            forceRemoveIfExists tree
            Dir.removePathForcibly (freshCopyPath tree)
            createDirectoryIfMissing True tree
            BS.writeFile (tree </> "a") "a"
            BS.writeFile (tree </> "b") "b"
            -- A file the copy cannot read fails it after it has begun.
            Proc.callProcess "chmod" ["0000", tree </> "b"]
            copied <- try (replaceWithCopy tree) :: IO (Either IOException ())
            leftCopy <- Dir.doesPathExist (freshCopyPath tree)
            Proc.callProcess "chmod" ["0644", tree </> "b"]
            kept <- BS.readFile (tree </> "b")
            forceRemoveIfExists tree
            pure $
              assertEqual "failed" True (isLeft copied)
                `andThen` assertEqual "the copy left" False leftCopy
                `andThen` assertEqual "the original" "b" kept,
      -- The copy is made of new files with the tree's own bytes, executable
      -- marks and links, so the archive is the same, a file has another
      -- identity, an executable and a link are as they were, and the
      -- staging directory the copy was made in is gone.
      runTestM "a tree replaced with a private copy keeps its archive, is made of new files, keeps its executable and its link, and leaves no staging directory" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-private-copy"
            onWindows = SI.os == "mingw32"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let caseHack = volumeCaseHack (stCaseSensitivity store)
            tree = tmpStore </> "private-copy-tree"
            single = tmpStore </> "private-copy-file"
            hashOf = ExecBit.narHashOfPath caseHack
        createDirectoryIfMissing True (tree </> "sub")
        BS.writeFile (tree </> "a") "a"
        BS.writeFile (tree </> "sub" </> "b") "b"
        BS.writeFile single "single"
        unless onWindows $ do
          Dir.createFileLink "a" (tree </> "link")
          Proc.callProcess "chmod" ["0755", tree </> "a"]
        -- A copy is made of what a build's output is when it is registered,
        -- every node of it canonical, which on Windows the copy requires.
        when onWindows (canonicalizeMetadata tree *> canonicalizeMetadata single)
        treeBefore <- hashOf tree
        singleBefore <- hashOf single
        identityBefore <- fst <$> fileNames (tree </> "a")
        singleIdentityBefore <- fst <$> fileNames single
        copiedTree <- replaceWithPrivateCopy store tree
        copiedSingle <- replaceWithPrivateCopy store single
        treeAfter <- hashOf tree
        singleAfter <- hashOf single
        identityAfter <- fst <$> fileNames (tree </> "a")
        singleIdentityAfter <- fst <$> fileNames single
        names <- Dir.listDirectory tmpStore
        closeStore store
        forceRemoveIfExists tmpStore
        pure $
          assertEqual "the tree and the file were replaced" (Right (), Right ()) (copiedTree, copiedSingle)
            `andThen` assertEqual "the tree's archive" treeBefore treeAfter
            `andThen` assertEqual "the file's archive" singleBefore singleAfter
            `andThen` assertEqual "the tree's file is another file" True (identityBefore /= identityAfter)
            `andThen` assertEqual "the single file is another file" True (singleIdentityBefore /= singleIdentityAfter)
            `andThen` assertEqual "no staging directory is left" [] (filter ("tmp-" `isPrefixOf`) names),
      -- The copy is moved to the output's name after the original was
      -- removed, where a build account may have made a node in the
      -- meantime.  The move never merges into it: a file is replaced by a
      -- file, an empty directory by a directory, and a directory with an
      -- entry is left as it is.
      runTestM "a tree moved to a name that another process made a node at is never merged into it: a directory with an entry is left as it is, and a file or an empty directory is replaced" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-move-tree"
            plantedEntry = "planted-entry"
            -- What a move left at the name: nothing, a file and what it
            -- holds, or a directory and the names it holds.
            observed :: FilePath -> IO (Maybe (Either BS.ByteString [FilePath]))
            observed path = do
              there <- Dir.doesPathExist path
              isDir <- Dir.doesDirectoryExist path
              if not there
                then pure Nothing
                else
                  if isDir
                    then Just . Right . sort <$> Dir.listDirectory path
                    else Just . Left <$> BS.readFile path
            attempt :: String -> (FilePath -> IO ()) -> (FilePath -> IO ()) -> IO (String, (Bool, Maybe (Either BS.ByteString [FilePath])))
            attempt name makeSource makePlanted = do
              let source = tmpStore </> (name <> "-source")
                  planted = tmpStore </> (name <> "-planted")
              makeSource source
              makePlanted planted
              moved <- try (moveTree source planted) :: IO (Either IOException ())
              (,) name . (,) (isRight moved) <$> observed planted
            directory :: [FilePath] -> FilePath -> IO ()
            directory contents path = do
              createDirectoryIfMissing True path
              traverse_ (\entry -> BS.writeFile (path </> entry) "entry") contents
            file :: BS.ByteString -> FilePath -> IO ()
            file bytes path = BS.writeFile path bytes
        forceRemoveIfExists tmpStore
        createDirectoryIfMissing True tmpStore
        outcomes <-
          sequence
            [ attempt "a directory onto a directory with an entry" (directory ["moved"]) (directory [plantedEntry]),
              attempt "a directory onto an empty directory" (directory ["moved"]) (directory []),
              attempt "a directory onto a file" (directory ["moved"]) (file "planted"),
              attempt "a file onto a file" (file "moved") (file "planted"),
              attempt "a file onto a directory with an entry" (file "moved") (directory [plantedEntry])
            ]
        forceRemoveIfExists tmpStore
        pure $
          assertEqual
            "what each move did and what is at the name after"
            [ ("a directory onto a directory with an entry", (False, Just (Right [plantedEntry]))),
              ("a directory onto an empty directory", (True, Just (Right ["moved"]))),
              ("a directory onto a file", (False, Just (Left "planted"))),
              ("a file onto a file", (True, Just (Left "moved"))),
              ("a file onto a directory with an entry", (False, Just (Right [plantedEntry])))
            ]
            outcomes,
      runTestM "a tree that cannot be read is left as it is by a private copy, which fails and leaves no staging directory" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-private-copy-fails"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let tree = tmpStore </> "private-copy-fails"
            createDirectoryIfMissing True tree
            BS.writeFile (tree </> "a") "a"
            BS.writeFile (tree </> "b") "b"
            -- A file that cannot be read fails the copy after it has begun.
            Proc.callProcess "chmod" ["0000", tree </> "b"]
            copied <- replaceWithPrivateCopy store tree
            names <- Dir.listDirectory tmpStore
            Proc.callProcess "chmod" ["0644", tree </> "b"]
            kept <- BS.readFile (tree </> "b")
            closeStore store
            forceRemoveIfExists tmpStore
            pure $
              assertEqual "failed" True (isLeft copied)
                `andThen` assertEqual "the original" "b" kept
                `andThen` assertEqual "no staging directory is left" [] (filter ("tmp-" `isPrefixOf`) names),
      -- A fixed output's path comes from its content alone, which a
      -- reference would leave incomplete.  Its hash is held first, so an
      -- output that has the wrong hash and a reference is refused for its
      -- hash.
      runTestM "a fixed output that references a store path is refused, as upstream refuses it" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-fixed-references"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let config = defaultBuildConfig (stDir store)
                inputSP = StorePath "ffffffffffffffffffffffffffffff0v" "fixed-references-input"
                outSP = StorePath "ffffffffffffffffffffffffffffff0w" "fixed-references"
                inputText = T.pack (storePathToFilePath (stDir store) inputSP)
                referencing digest = (mkFixedOutputDrv shell outSP ("printf '%s' '" <> inputText <> "' > $out") "sha256" digest) {drvInputSrcs = [inputSP]}
                digestOf = Hash.bytesToHexText . sha256Digest
            input <- buildDerivation config store (mkTestBuildDrv shell inputSP "printf input > $out") testDrvPath
            held <- buildDerivation config store (referencing (digestOf (TE.encodeUtf8 inputText))) testDrvPath
            heldRegistered <- isValid store outSP
            wrong <- buildDerivation config store (referencing (digestOf "something else")) testDrvPath
            wrongRegistered <- isValid store outSP
            closeStore store
            forceRemoveIfExists tmpStore
            pure $
              assertEqual "input" (BuildSuccess inputSP) input
                `andThen` assertEqual
                  "held"
                  ( failedText
                      ( "fixed-output derivations must not reference store paths: '"
                          <> storePathToText defaultStoreDir testDrvPath
                          <> "' references 1 distinct paths, e.g. '"
                          <> storePathToText defaultStoreDir inputSP
                          <> "'"
                      )
                      1
                  )
                  held
                `andThen` assertEqual "held, registered" False heldRegistered
                `andThen` assertEqual
                  "wrong"
                  (failedText (hashMismatchMessage testDrvPath "sha256" (sha256Digest "something else") (sha256Digest (TE.encodeUtf8 inputText))) 1)
                  wrong
                `andThen` assertEqual "wrong, registered" False wrongRegistered,
      -- The original is made canonical before it is copied, as upstream
      -- makes it, so a file its builder left unreadable is copied.
      runTestM "a fixed recursive output holding a file its builder left unreadable is copied, hashed and registered" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let tmpStore = tmpBase </> "nova-nix-test-builder-fixed-unreadable"
            forceRemoveIfExists tmpStore
            store <- openStore testLogger (StoreDir tmpStore)
            let outSP = StorePath "ffffffffffffffffffffffffffffff0v" "fixed-unreadable"
                tree = NAR.NarDirectory [("f", NAR.NarRegular False "x\n")]
                digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" (NAR.serialise tree))
            result <- buildDerivation (defaultBuildConfig (stDir store)) store (mkFixedOutputDrv shell outSP "mkdir $out && printf 'x\\n' > $out/f && chmod 0200 $out/f" "r:sha256" digest) testDrvPath
            closeStore store
            forceRemoveIfExists tmpStore
            pure (assertEqual "build" (BuildSuccess outSP) result),
      -- A file its owner may not remove stands in for a directory another
      -- user made, which no test can make; macOS lets an owner set one.
      runTestM "a build directory an earlier build left that cannot be removed is moved aside, and the build goes on" $
        if SI.os /= "darwin"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let storeRoot = tmpBase </> "nova-nix-test-builder-leftover"
                storeDir = StoreDir storeRoot
                firstOutput = StorePath (T.replicate 31 "a" <> "s") "leftover"
                dir = buildDirFor storeDir firstOutput
                aside = dir <> ".leftover.1"
            _ <- Proc.readProcessWithExitCode "chflags" ["-R", "nouchg", storeRoot] ""
            forceRemoveIfExists storeRoot
            createDirectoryIfMissing True (dir </> "stuck")
            BS.writeFile (dir </> "stuck" </> "f") "x"
            Proc.callProcess "chflags" ["uchg", dir </> "stuck" </> "f"]
            -- The flag comes off whatever happens, so the store can go.
            ( do
                ran <- withBuildDir testLogger storeDir firstOutput WorksInBuildDir RemoveFailed (const (pure ())) (const (pure ())) (const BuildSucceeded) Dir.doesDirectoryExist
                movedAside <- Dir.doesPathExist (aside </> "stuck" </> "f")
                pure (assertEqual "the build" True ran `andThen` assertEqual "moved aside" True movedAside)
              )
              `finally` (Proc.readProcessWithExitCode "chflags" ["-R", "nouchg", storeRoot] "" *> forceRemoveIfExists storeRoot),
      runTestM "a kept build directory that cannot be opened to other users is warned of with the failure's own words alone" $ do
        tmpBase <- getTemporaryDirectory
        (logger, said) <- sayingLogger
        let storeRoot = tmpBase </> "nova-nix-test-builder-unopened"
            storeDir = StoreDir storeRoot
            firstOutput = StorePath (T.replicate 31 "a" <> "v") "unopened"
            dir = T.pack (buildDirFor storeDir firstOutput)
        forceRemoveIfExists storeRoot
        createDirectoryIfMissing True storeRoot
        withBuildDir logger storeDir firstOutput WorksInBuildDir KeepFailed (const (ioError (userError "nested too deeply"))) (const (pure ())) (const BuildFailed) (const (pure ()))
        messages <- said
        forceRemoveIfExists storeRoot
        pure $
          assertEqual
            "what was said"
            [ SaidMessage LevelWarn ("warning: cannot open the kept build directory '" <> dir <> "' to other users (nested too deeply)"),
              SaidMessage LevelInfo ("note: keeping build directory \"" <> dir <> "\"")
            ]
            messages,
      -- The rewrite of a store hash in a file opens it without following
      -- a link, so one put where the file was is refused, not followed.
      runTestM "a file's rewrite in place does not follow a link put where the file was" $
        if SI.os == "mingw32"
          then pure Pass
          else do
            tmpBase <- getTemporaryDirectory
            let dir = tmpBase </> "nova-nix-test-rewrite-link"
                outside = tmpBase </> "nova-nix-test-rewrite-link-outside"
            forceRemoveIfExists dir
            Dir.removePathForcibly outside
            createDirectoryIfMissing True dir
            BS.writeFile outside "the user's"
            Dir.createFileLink outside (dir </> "file")
            rewritten <- try (rewriteRegularFile (const "changed") (dir </> "file")) :: IO (Either IOException ())
            kept <- BS.readFile outside
            forceRemoveIfExists dir
            Dir.removePathForcibly outside
            pure (assertEqual "refused" True (isLeft rewritten) `andThen` assertEqual "what the link names" "the user's" kept),
      -- The carve-out is for upstream's fixed-output type alone: one
      -- output, out, with a hash that fixes it.  Each builder only logs
      -- what it saw, so every build fails for want of its outputs, which
      -- is not what is tested.
      runTestM "impureEnvVars reach a fixed-output build and no other that names a hash algorithm" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-impure3"
            logPath = tmpBase </> "nova-nix-test-impure3.log"
            pin = T.replicate 64 "0"
            pathOf index = StorePath ("ffffffffffffffffffffffffffffff1" <> T.pack (show (index :: Int))) "impure-gate"
            output name = DerivationOutput name . pathOf
            kinds =
              [ ("a fixed-output build", [output "out" 0 "sha256" pin], "seen: passed\n"),
                ("a floating content-addressed build", [output "out" 1 "r:sha256" ""], "seen: unset\n"),
                ("an impure build", [output "out" 2 "r:sha256" "impure"], "seen: unset\n"),
                ("a fixed output beside another", [output "out" 3 "sha256" pin, output "dev" 4 "" ""], "seen: unset\n"),
                ("a fixed output not named out", [output "data" 5 "sha256" pin], "seen: unset\n")
              ]
            seenBy store outputs = do
              let baseDrv = mkTestBuildDrv shell (pathOf 0) "echo \"seen: ${NOVA_TEST_IMPURE-unset}\""
                  drv = baseDrv {drvOutputs = outputs, drvEnv = Map.insert "impureEnvVars" "NOVA_TEST_IMPURE" (drvEnv baseDrv)}
              _ <-
                withBinaryFile logPath WriteMode $ \logHandle ->
                  buildDerivation (defaultBuildConfig (stDir store)) (buildLogTo logHandle store) drv testDrvPath
              BS.readFile logPath
        forceRemoveIfExists tmpStore
        results <-
          bracket_ (setEnv "NOVA_TEST_IMPURE" "passed") (unsetEnv "NOVA_TEST_IMPURE" *> forceRemoveIfExists tmpStore *> Dir.removePathForcibly logPath) $
            bracket (openStore testLogger (StoreDir tmpStore)) closeStore $ \store ->
              traverse (\(label, outputs, expected) -> assertEqual ("what " <> label <> " saw") expected <$> seenBy store outputs) kinds
        pure (foldr andThen Pass results),
      runTestM "fixed-output flat mismatch fails and removes the output" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-fo2"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "expected content\n")
            outSP = StorePath "ffffffffffffffffffffffffffffff02" "fo-flat-bad"
            drv = mkFixedOutputDrv shell outSP "printf 'tampered content\\n' > $out" "sha256" digest
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        registered <- isValid store outSP
        onDisk <- Dir.doesPathExist (storePathToFilePath (stDir store) outSP)
        closeStore store
        forceRemoveIfExists tmpStore
        pure $
          assertEqual "result" (failedText (hashMismatchMessage testDrvPath "sha256" (sha256Digest "expected content\n") (sha256Digest "tampered content\n")) 1) result
            `andThen` assertEqual "registered, on disk" (False, False) (registered, onDisk),
      runTestM "fixed-output recursive tree verifies against its NAR hash" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-fo3"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let tree = NAR.NarDirectory [("data.txt", NAR.NarRegular False "inner bytes\n")]
            digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" (NAR.serialise tree))
            outSP = StorePath "ffffffffffffffffffffffffffffff03" "fo-rec-good"
            drv = mkFixedOutputDrv shell outSP "mkdir -p $out && printf 'inner bytes\\n' > $out/data.txt" "r:sha256" digest
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        registered <- isValid store outSP
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildSuccess _
            | registered -> Pass
            | otherwise -> Fail "built but not registered valid"
          BuildFailure msg code -> Fail ("expected success (" <> T.pack (show code) <> "): " <> bytesText msg),
      runTestM "fixed-output recursive mismatch fails the build" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-fo4"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let tree = NAR.NarDirectory [("data.txt", NAR.NarRegular False "declared bytes\n")]
            digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" (NAR.serialise tree))
            outSP = StorePath "ffffffffffffffffffffffffffffff04" "fo-rec-bad"
            drv = mkFixedOutputDrv shell outSP "mkdir -p $out && printf 'other bytes\\n' > $out/data.txt" "r:sha256" digest
            config = defaultBuildConfig (stDir store)
            other = NAR.NarDirectory [("data.txt", NAR.NarRegular False "other bytes\n")]
        result <- buildDerivation config store drv testDrvPath
        registered <- isValid store outSP
        closeStore store
        forceRemoveIfExists tmpStore
        pure $
          assertEqual "result" (failedText (hashMismatchMessage testDrvPath "sha256" (sha256Digest (NAR.serialise tree)) (sha256Digest (NAR.serialise other))) 1) result
            `andThen` assertEqual "registered" False registered,
      runTestM "fixed-output flat mode rejects a directory output" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-fo5"
        forceRemoveIfExists tmpStore
        store <- openStore testLogger (StoreDir tmpStore)
        let digest = maybe "" Hash.bytesToHexText (Hash.rawHashWithAlgo "sha256" "whatever\n")
            outSP = StorePath "ffffffffffffffffffffffffffffff05" "fo-flat-dir"
            drv = mkFixedOutputDrv shell outSP "mkdir -p $out && printf 'x' > $out/f" "sha256" digest
            config = defaultBuildConfig (stDir store)
        result <- buildDerivation config store drv testDrvPath
        closeStore store
        forceRemoveIfExists tmpStore
        pure $ case result of
          BuildFailure msg _
            | flatOutputRefusal `T.isInfixOf` bytesText msg -> Pass
            | otherwise -> Fail ("wrong failure: " <> bytesText msg)
          BuildSuccess _ -> Fail "directory output passed a flat fixed-output check"
    ]

-- | The tail of upstream's refusal of an output under a flat hash that is
-- not a regular file its owner may not execute (@registerOutputs@ in
-- local-derivation-goal.cc at 2.24.9, derivation-builder-impl.cc at
-- 2.36.0); the message opens with the output's path.
flatOutputRefusal :: Text
flatOutputRefusal = "should be a non-executable regular file since recursive hashing is not enabled (one of outputHashMode={flat,text} is true)"

-- | A builder's output under a flat hash is held to upstream's form, read
-- without following a symlink: each output here carries the bytes the
-- hash names, so only its form refuses it.  POSIX only: the Windows
-- shell's @chmod@ sets no exec stream, and its @ln -s@ copies.
testFlatOutputFormIO :: IO [Bool]
testFlatOutputFormIO = do
  putStrLn "builder/flat-output-form"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  these outputs are made with a POSIX shell's chmod and ln -s"
    else withTestShell $ \shell ->
      sequence
        [ runTestM "a builder's executable output under a flat hash is refused with upstream's error" $
            refused shell "fo-flat-exec" "printf hello > $out && chmod +x $out",
          runTestM "a builder's symlink output under a flat hash is refused, not hashed as the file it names" $
            refused shell "fo-flat-link" "printf hello > $out.target && ln -s $out.target $out"
        ]
  where
    refused shell name script = do
      tmpBase <- getTemporaryDirectory
      let tmpStore = tmpBase </> ("nova-nix-test-" ++ T.unpack name)
          digest = sha256Digest "hello"
      case makeFixedOutputPath name "sha256" FlatIngestion digest of
        Left err -> pure (Fail (T.pack (show err)))
        Right outSP ->
          bracket_ (forceRemoveIfExists tmpStore) (forceRemoveIfExists tmpStore) $
            bracket (openStore testLogger (StoreDir tmpStore)) closeStore $ \store -> do
              let drv = mkFixedOutputDrv shell outSP script "sha256" (Hash.bytesToHexText digest)
              result <- buildDerivation (defaultBuildConfig (stDir store)) store drv testDrvPath
              registered <- isValid store outSP
              pure $ case result of
                BuildFailure msg _ | flatOutputRefusal `T.isInfixOf` bytesText msg && not registered -> Pass
                other -> Fail ("expected upstream's refusal, got: " <> T.pack (show other))
