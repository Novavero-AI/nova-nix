{-# LANGUAGE LambdaCase #-}

-- | The nova-nix test suite.  One executable runs every group, prints each
-- failing case, and exits non-zero unless every case passes.
module Main (main) where

import Control.Exception (finally)
import qualified Data.ByteString as BS
import qualified Nix.Cli.Reference as Ref
import Nix.Store (useStoreFileMask)
import System.Directory (getTemporaryDirectory)
import qualified System.Directory as Dir
import System.Environment (getArgs, setEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hSetBuffering, stdout)
import qualified System.Process as Proc
import Test.Archive (testArchiveProperties, testFetchTarballIO, testTarReader, testTarSink)
import Test.BuildAccounts (buildAccountsLogon, buildAccountsLogonFlag, buildAccountsWalk, buildAccountsWalkFlag, testBuildAccounts)
import Test.BuildUser (buildUsersRootChild, buildUsersRootFlag, testBuildUsersPure, testBuildUsersUnprivilegedIO)
import Test.Builder (builderJobChild, builderJobChildFlag, environmentChild, environmentChildFlag, sandboxBuildChild, sandboxBuildChildFlag, sandboxEscapeChild, sandboxEscapeChildFlag, sandboxFallbackChild, sandboxFallbackChildFlag, sandboxForkerChild, sandboxForkerChildFlag, sandboxThawChild, sandboxThawChildFlag, sessionChild, sessionChildFlag, testBuildCheckIO, testBuildCores, testBuildCoresIO, testBuildDirIO, testBuildEnvironment, testBuildEnvironmentIO, testBuildLogIO, testBuildOrchestrator, testBuildenvBuildIO, testBuildenvDerivations, testBuildenvInputs, testBuilder, testBuilderAdmissionIO, testBuilderJobIO, testBuilderLayout, testBuilderMessages, testBuilderMessagesIO, testBuilderStartIO, testBuiltinOutputs, testBuiltinRaisesIO, testBuiltinSandboxIO, testDarwinSandboxIO, testDependentBuildIO, testExecWrapper, testFetchFileUrl, testFetchMirrors, testFetchurlUnpack, testFlatOutputFormIO, testInputClosure, testLinuxSandboxIO, testOutputCycleBuildIO, testOutputOrderIO, testPassAsFile, testProfileGenerations, testProfileManifest, testProfileTree, testProfileUpdateIO, testReferenceClosureIO, testSandboxFallbackIO, testSandboxPure, testSandboxSpawnIO, testScrubbedBuildEnvIO, testSignedBuildIO, testSourceDateEpochIO, testSubstituteFromCaches, testTrivialBuildIO, testUnknownBuiltinIO, testUnpackBuildIO, testUnpackInputs, testWantedOutputsIO)
import Test.CData (arenaGuardChild, arenaGuardChildFlag, testArenaGuard, testBytecodeCompile, testBytecodeCorrupt, testBytecodeCountSpill, testBytecodePerElement, testBytecodeTags, testCAttrSet, testCThunk, testLambdaShape, testSymbol, testUnknownTags, testValueCountWidths)
import Test.CharacterWidth (testCharacterWidths, writeCharacterWidths, writeCharacterWidthsFlag)
import Test.Ci (testCiGate, testWorkflowSpellings)
import Test.Cli (cliJsonPath, testBuildCoresCLI, testBuildUmaskCLI, testCheckCLI, testCliReference, testClosedStdoutCLI, testConfigBytesCLI, testConsoleCodePage, testCorepkgsCLI, testDerivationShowCLI, testDevelopCLI, testDownloadCacheCLI, testE2E, testEnsurePathCLI, testEvalOutputCLI, testEvalPolicyCLI, testExecWrapperCLI, testFetchRetryCLI, testImportFromDerivationCLI, testInstantiateCLI, testKeyCLI, testNixConfig, testNixConfigHomeCLI, testOutLinkCLI, testProfileCLI, testResultPrinterCLI, testSandboxSessionsCLI, testSearchPathFetchCLI, testStoreChoiceCLI, testSubstituterListingsCLI, testTargetArgsCLI, testTerminationCLI, testTrustCLI, testUncaughtIOFailureCLI, writeCliJsonFlag)
import Test.Daemon (testDaemonAdds, testDaemonAuth, testDaemonBuilds, testDaemonFixtures, testDaemonProtocol, testDaemonServer, testDaemonSocketIO, testDaemonWire)
import Test.DaemonClient (testDaemonClient, testDaemonClientIO)
import Test.DaemonPipe (daemonPipeAccounts, daemonPipeAccountsFlag, testDaemonPipe, testDaemonPipeIO)
import Test.DaemonService (testDaemonService, testDaemonServiceIO)
import Test.DaemonServiceInstall (testDaemonServiceInstall)
import Test.DaemonStore (testDaemonStore, testDaemonStoreIO)
import Test.Derivation (testBatchG, testDerivation, testDerivationType, testDerivationWrapper, testDevelopCapture, testDevelopEnvironment, testDevelopShell, testFromATerm, testInputAddressed, testStructuredAttrs)
import Test.DerivationShow (testDerivationFormat, testDerivationGoldens, testDerivationJson, testDerivationRefusals, testDerivationShowArgs)
import Test.Eval (arenaCycleChild, arenaCycleChildFlag, failureChild, failureChildFlag, internOrderChild, internOrderChildFlag, namesOnlyChild, namesOnlyChildFlag, startupSymbolsChild, startupSymbolsChildFlag, startupSymbolsPureChildFlag, testAbsolutePathStrings, testAllOutputsClosure, testAllocSites, testAppendContextTraceIO, testAssertionText, testAttrNameContext, testAttrPath, testBatch1, testBatch2, testBatch3, testBatch4, testBatch5, testBatch6, testBatch7, testBatchA, testBatchAIO, testBatchB, testBatchC, testBatchCIO, testBatchD, testBatchE, testBatchEIO, testBatchF, testBatchH, testBlackhole, testBlackholeRecoveryIO, testBuilderInterningIO, testBuiltinArgumentOrder, testByteStringSemantics, testByteStringSemanticsIO, testCallDepth, testCallErrorsIO, testCensus, testClassIFollowups, testClassIFollowupsIO, testCoercionErrors, testContextHelpers, testContextPropagation, testDeepContextClosureIO, testDeepForceOrderIO, testDerivationFields, testDerivationPathFieldsIO, testDerivationTraceIO, testDownloadCacheIO, testDrivelessPathsIO, testDrvContext, testDynamicAttrInterningIO, testEmptyHashIO, testEnsureStorePathIO, testEnvLayout, testEnvironmentBytes, testErrorContext, testErrorContextIO, testEvalArithmetic, testEvalAttrs, testEvalBuiltins, testEvalComparison, testEvalErrors, testEvalFidelity, testEvalHigherOrder, testEvalIfAssert, testEvalLambda, testEvalLet, testEvalLists, testEvalLiterals, testEvalLogic, testEvalPolicyIO, testEvalPolicyRules, testEvalRecAttrs, testEvalStrings, testEvalVariables, testEvalWith, testFailedValueKeptIO, testFetchCache, testFetchGitPins, testFetchGitShallow, testFetchGitTransport, testFetchRetryIO, testFirstArgumentOrderIO, testFixedOutputHash, testFrameKnots, testFromTOML, testImportIO, testImportLinkRules, testImportLinksIO, testImportPure, testInStoreCopyIO, testInfiniteRecursionTraceIO, testInterpolatedSymlinkIO, testListCoercion, testListToAttrsTraceIO, testMissingAttrTraceIO, testNonRegularSourcesIO, testOutPathCoercion, testOutputHashMode, testParseOrderInterningIO, testPathArguments, testPathArgumentsIO, testPathFilterIO, testPathFilterSymlinkIO, testPathInterp, testPathMethodIO, testPathReferencesIO, testPathSymlinkIO, testPeelTraceIO, testPhase4, testPhase4IO, testPlainStringContext, testPlainStringContextIO, testReadDirEntryTypesIO, testReadDirUntypedEntries, testReadFileContextIO, testReadRegularFileIO, testReaderLinkWalkIO, testRealiseContext, testRealiseContextIO, testRegionCensus, testRegionCollector, testRepeatedValues, testResultPrinter, testRunProcessDescriptors, testScratchDirs, testSearchPathEntriesIO, testSelectInterningIO, testSharedEmptySet, testSharedVariableCellsIO, testSourceErrorMessage, testSourceReadErrorsIO, testStartupSymbolsIO, testStoreLinkReadersIO, testStorePathLinksIO, testStringContext, testStringSharing, testStringsOffSymbolsIO, testTargetArgs, testToJSONPathIO, testToJSONTraceIO, testToStringTraceIO, testTraceVerboseOff, testUnimplementedFeaturesIO, testUnsafeGetAttrPos, testUnsearchableSourceIO, testUpdateChains, testUpstreamConformance, testValuePrinter, testWalkCallDepth, testWalkPathRules)
import Test.EvalOutput (testEvalOutput)
import Test.Exceptions (testInterruptsPropagate)
import Test.Fetch (testExperimentalFeatures, testFetchUrls, testFlakeRefBuiltins, testFlakeRefs, testFlakeRegistry)
import Test.FetchCache (testFetchCacheEntries, testFetchCacheExpiry, testFetchCacheHome, testFetchCacheStorage)
import Test.Fetchzip (testFetchzipBuild, testFetchzipRoot)
import Test.GetDrvs (testDerivedTargets, testDerivedTargetsIO, testGetDrvs, testGetDrvsIO)
import Test.Harness (evalChild, evalChildFlag, inTestSession, inTestSessionUnder, purePolicy)
import Test.Key (testKeys)
import Test.Parser (testCurPos, testExprTypes, testLexer, testLineEndings, testParseWarnings, testParseWarningsIO, testParserErrors, testParserExprs, testParserIntegration, testPathTokens, testShownExpr, testSourceBytes, testSourceBytesIO, testStaticGlobalsSync, testStringAttrKeys, testUndefinedVariables, testUndefinedVariablesIO)
import Test.Proxy (idleProgram, idleProgramFlag, testInheritedSocketsIO, testProxyRoutingIO, testProxyRules)
import Test.Push (testPushClosureIO, testPushDirectory, testPushMultipart, testPushPure, testPushServer, testPushSource)
import Test.Realise (testDepGraph, testRealise)
import Test.SearchPath (testSearchPath, testSearchPathCLI, testSearchPathIO)
import Test.Store (testCaseSensitiveVolumeIO, testExecBit, testFoldingVolumeIO, testGcPure, testHashHelpers, testLinkOrdering, testNarKnownAnswer, testNarNameSafety, testParseStorePath, testPathInfo, testPathLocks, testSerialiseIfReadableIO, testStoreAccessIO, testStoreDB, testStoreDelete, testStoreGC, testStoreGCUpstreamManaged, testStoreImports, testStoreMetadata, testStoreMoved, testStoreNameSinks, testStoreNameSinksIO, testStoreOps, testStoreOpsIO, testStorePaths, testStoreWritesUpstreamManaged, testSymlinkWalksIO)
import Test.StoreChoice (testStoreChoice, testStoreChoiceIO)
import Test.Substituter (testNarInfoValidation, testStatedContentAddress, testSubstituter, testSubstituterRetry, testVerifySigs)
import Test.Trust (testTrust, testTrustFetch, testTrustScanIO)
import Test.WindowsSandbox (testWindowsSandboxIO, windowsSandboxAccounts, windowsSandboxAccountsFlag, windowsSandboxBuilder, windowsSandboxBuilderFlag, windowsSandboxInstall, windowsSandboxInstallFlag, windowsSandboxService, windowsSandboxServiceFlag)
import Test.Zip (testZipReader)

main :: IO ()
main = do
  -- The builds here run with upstream's mask, as the CLI's do, whatever
  -- the one the suite was started with.
  useStoreFileMask
  getArgs >>= \case
    [flag, name] | flag == arenaGuardChildFlag -> arenaGuardChild name
    [flag, source] | flag == evalChildFlag -> inTestSession (evalChild source)
    [flag, source] | flag == internOrderChildFlag -> inTestSession (internOrderChild source)
    [flag] | flag == startupSymbolsChildFlag -> inTestSession startupSymbolsChild
    [flag] | flag == startupSymbolsPureChildFlag -> inTestSessionUnder purePolicy startupSymbolsChild
    [flag, source] | flag == failureChildFlag -> inTestSession (failureChild source)
    [flag, helper, busybox, storeRoot, marker] | flag == sandboxBuildChildFlag -> sandboxBuildChild helper busybox storeRoot marker
    [flag, storeRoot] | flag == sandboxFallbackChildFlag -> sandboxFallbackChild storeRoot
    [flag, out, ready] | flag == sandboxEscapeChildFlag -> sandboxEscapeChild out ready
    [flag, marker, ready] | flag == sandboxForkerChildFlag -> sandboxForkerChild marker ready
    [flag, marker, ready] | flag == sandboxThawChildFlag -> sandboxThawChild marker ready
    [flag, source] | flag == namesOnlyChildFlag -> inTestSession (namesOnlyChild source)
    [flag] | flag == arenaCycleChildFlag -> arenaCycleChild
    [flag] | flag == builderJobChildFlag -> builderJobChild
    [flag] | flag == sessionChildFlag -> sessionChild
    [flag, record] | flag == environmentChildFlag -> environmentChild record
    [flag] | flag == idleProgramFlag -> idleProgram
    [flag] | flag == writeCliJsonFlag -> BS.writeFile cliJsonPath Ref.referenceJson
    [flag] | flag == writeCharacterWidthsFlag -> writeCharacterWidths
    flag : rest | flag == windowsSandboxInstallFlag -> windowsSandboxInstall rest
    flag : rest | flag == buildAccountsLogonFlag -> buildAccountsLogon rest
    flag : rest | flag == buildAccountsWalkFlag -> buildAccountsWalk rest
    flag : rest | flag == daemonPipeAccountsFlag -> daemonPipeAccounts rest
    flag : rest | flag == windowsSandboxServiceFlag -> windowsSandboxService rest
    flag : rest | flag == windowsSandboxAccountsFlag -> windowsSandboxAccounts rest
    flag : rest | flag == buildUsersRootFlag -> buildUsersRootChild rest
    flag : rest | flag == windowsSandboxBuilderFlag -> windowsSandboxBuilder rest
    _ -> withRunTempRoot (inTestSession runSuite)

-- | Give the run a temporary root of its own and point the process's
-- temporary directory at it, so every fixture the suite derives from
-- 'getTemporaryDirectory' (each under a fixed name) is this run's alone
-- and two suites running at once cannot delete each other's.
-- @TMPDIR@ is what POSIX reads, @TMP@ and @TEMP@ what Windows'
-- @GetTempPath@ reads; a child process inherits them.  The root is named
-- for this process, so no live run shares it, and one a crashed run left
-- under the same PID is cleared first.
withRunTempRoot :: IO a -> IO a
withRunTempRoot action = do
  base <- getTemporaryDirectory
  pid <- Proc.getCurrentPid
  let root = base </> ("nova-nix-test-" <> show pid)
  Dir.removePathForcibly root
  Dir.createDirectory root
  mapM_ (`setEnv` root) ["TMPDIR", "TMP", "TEMP"]
  action `finally` Dir.removePathForcibly root

-- | Every group, under the one arena bracket.
runSuite :: IO ()
runSuite = do
  hSetBuffering stdout LineBuffering
  putStrLn "nova-nix test suite"
  putStrLn "==================="
  results <-
    concat
      <$> sequence
        [ testExprTypes,
          testStorePaths,
          testDerivation,
          testTrivialBuildIO,
          testBuilderJobIO,
          testBuilderStartIO,
          testBuildDirIO,
          testStoreAccessIO,
          testBuildLogIO,
          testCharacterWidths,
          testBuilderMessagesIO,
          testSourceDateEpochIO,
          testBuildEnvironmentIO,
          testBuildCoresIO,
          testScrubbedBuildEnvIO,
          testUnpackBuildIO,
          testInputClosure,
          testUnpackInputs,
          testBuiltinOutputs,
          testBuildenvDerivations,
          testProfileTree,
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
          testStoreOpsIO,
          testReferenceClosureIO,
          testOutputOrderIO,
          testOutputCycleBuildIO,
          testSignedBuildIO,
          testEvalFidelity,
          testUpstreamConformance,
          testHashHelpers,
          testFetchMirrors,
          testFetchFileUrl,
          testFetchurlUnpack,
          testFetchzipRoot,
          testFetchzipBuild,
          testSubstituterRetry,
          testSubstituteFromCaches,
          testWantedOutputsIO,
          testWorkflowSpellings,
          testCiGate,
          testNarKnownAnswer,
          testFetchGitTransport,
          testFetchGitShallow,
          testFetchGitPins,
          testPathInterp,
          testOutPathCoercion,
          testFetchCache,
          testExecWrapper,
          testAttrPath,
          testScratchDirs,
          testRunProcessDescriptors,
          testEvalLiterals,
          testEvalVariables,
          testEvalArithmetic,
          testEvalComparison,
          testEvalLogic,
          testEvalStrings,
          testEvalIfAssert,
          testAssertionText,
          testEvalLet,
          testEvalAttrs,
          testSharedEmptySet,
          testEvalOutput,
          testValuePrinter,
          testCoercionErrors,
          testResultPrinter,
          testRepeatedValues,
          testEvalRecAttrs,
          testFrameKnots,
          testCensus,
          testRegionCensus,
          testAllocSites,
          testUpdateChains,
          testRegionCollector,
          testEnvLayout,
          testEvalLists,
          testEvalLambda,
          testEvalWith,
          testEvalBuiltins,
          testFromTOML,
          testEvalErrors,
          testListCoercion,
          testEvalHigherOrder,
          testBuiltinArgumentOrder,
          testLexer,
          testPathTokens,
          testShownExpr,
          testLineEndings,
          testParserExprs,
          testParserErrors,
          testParseWarnings,
          testParseWarningsIO,
          testSourceBytes,
          testParserIntegration,
          testStringAttrKeys,
          testStaticGlobalsSync,
          testUndefinedVariables,
          testUndefinedVariablesIO,
          testBatch1,
          testBatch2,
          testBatch3,
          testBatch4,
          testBatch5,
          testBatch6,
          testBatch7,
          testImportPure,
          testImportIO,
          testUnsafeGetAttrPos,
          testCurPos,
          testAttrNameContext,
          testPlainStringContext,
          testPlainStringContextIO,
          testSearchPathEntriesIO,
          testBlackholeRecoveryIO,
          testFailedValueKeptIO,
          testInfiniteRecursionTraceIO,
          testDerivationTraceIO,
          testListToAttrsTraceIO,
          testToStringTraceIO,
          testPeelTraceIO,
          testToJSONTraceIO,
          testMissingAttrTraceIO,
          testErrorContext,
          testErrorContextIO,
          testFirstArgumentOrderIO,
          testParseOrderInterningIO,
          testStartupSymbolsIO,
          testCallErrorsIO,
          testStringsOffSymbolsIO,
          testBuilderInterningIO,
          testSelectInterningIO,
          testDynamicAttrInterningIO,
          testDeepForceOrderIO,
          testSharedVariableCellsIO,
          testStringSharing,
          testTraceVerboseOff,
          testStorePathLinksIO,
          testStoreLinkReadersIO,
          testDeepContextClosureIO,
          testReadFileContextIO,
          testDerivationFields,
          testDerivationPathFieldsIO,
          testFixedOutputHash,
          testOutputHashMode,
          testEmptyHashIO,
          testUnimplementedFeaturesIO,
          testPathArguments,
          testPathArgumentsIO,
          testPathFilterIO,
          testPathSymlinkIO,
          testPathFilterSymlinkIO,
          testPathMethodIO,
          testPathReferencesIO,
          testInterpolatedSymlinkIO,
          testReaderLinkWalkIO,
          testImportLinksIO,
          testSourceErrorMessage,
          testSourceReadErrorsIO,
          testReadRegularFileIO,
          testNonRegularSourcesIO,
          testReadDirEntryTypesIO,
          testReadDirUntypedEntries,
          testUnsearchableSourceIO,
          testSerialiseIfReadableIO,
          testBatchA,
          testBatchAIO,
          testEnvironmentBytes,
          testBatchB,
          testBatchC,
          testBatchCIO,
          testBlackhole,
          testCallDepth,
          testWalkCallDepth,
          testBatchD,
          testBatchE,
          testBatchEIO,
          testBatchF,
          testBatchG,
          testBatchH,
          testDerivationWrapper,
          testStringContext,
          testContextHelpers,
          testContextPropagation,
          testDrvContext,
          testAllOutputsClosure,
          testStructuredAttrs,
          testDerivationJson,
          testDerivationShowArgs,
          testDerivationGoldens,
          testDerivationFormat,
          testDerivationRefusals,
          testGetDrvs,
          testGetDrvsIO,
          testDerivedTargets,
          testDerivedTargetsIO,
          testDepGraph,
          testTrust,
          testTrustFetch,
          testTrustScanIO,
          testRealise,
          testRealiseContext,
          testRealiseContextIO,
          testEnsureStorePathIO,
          testAppendContextTraceIO,
          testFetchRetryIO,
          testDownloadCacheIO,
          testFetchCacheExpiry,
          testFetchCacheEntries,
          testFetchCacheStorage,
          testFetchCacheHome,
          testSubstituter,
          testStatedContentAddress,
          testCaseSensitiveVolumeIO,
          testFoldingVolumeIO,
          testPathLocks,
          testExecBit,
          testVerifySigs,
          testNarInfoValidation,
          testNixConfig,
          testSearchPath,
          testSearchPathIO,
          testNixConfigHomeCLI,
          testStoreChoiceCLI,
          testBuildCores,
          testProxyRules,
          testProxyRoutingIO,
          testInheritedSocketsIO,
          testPushPure,
          testPushClosureIO,
          testPushSource,
          testPushMultipart,
          testPushServer,
          testPushDirectory,
          testKeys,
          testBuildOrchestrator,
          testPassAsFile,
          testBuilderLayout,
          testBuilderMessages,
          testBuildEnvironment,
          testSandboxPure,
          testBuildUsersPure,
          testBuildUsersUnprivilegedIO,
          testSandboxSpawnIO,
          testSandboxFallbackIO,
          testLinuxSandboxIO,
          testDarwinSandboxIO,
          testWindowsSandboxIO,
          testStoreDB,
          testPathInfo,
          testStoreMoved,
          testStoreImports,
          testParseStorePath,
          testDaemonWire,
          testFetchUrls,
          testFlakeRefs,
          testExperimentalFeatures,
          testFlakeRefBuiltins,
          testFlakeRegistry,
          testTarReader,
          testTarSink,
          testArchiveProperties,
          testFetchTarballIO,
          testZipReader,
          testDaemonProtocol,
          testDaemonFixtures,
          testDaemonServer,
          testDaemonAuth,
          testDaemonSocketIO,
          testDaemonPipe,
          testDaemonPipeIO,
          testDaemonService,
          testDaemonServiceIO,
          testDaemonServiceInstall,
          testBuildAccounts,
          testDaemonBuilds,
          testDaemonAdds,
          testDaemonClient,
          testDaemonClientIO,
          testDaemonStore,
          testDaemonStoreIO,
          testStoreChoice,
          testStoreChoiceIO,
          testStoreMetadata,
          testStoreOps,
          testStoreDelete,
          testGcPure,
          testStoreGC,
          testStoreGCUpstreamManaged,
          testStoreWritesUpstreamManaged,
          testSymlinkWalksIO,
          testLinkOrdering,
          testFromATerm,
          testInputAddressed,
          testDerivationType,
          testDevelopCapture,
          testDevelopEnvironment,
          testDevelopShell,
          testBuilder,
          testFlatOutputFormIO,
          testE2E,
          testExecWrapperCLI,
          testCheckCLI,
          testDevelopCLI,
          testImportFromDerivationCLI,
          testEnsurePathCLI,
          testBuildCoresCLI,
          testBuildUmaskCLI,
          testTerminationCLI,
          testSandboxSessionsCLI,
          testOutLinkCLI,
          testInstantiateCLI,
          testProfileCLI,
          testTargetArgs,
          testTargetArgsCLI,
          testUncaughtIOFailureCLI,
          testClosedStdoutCLI,
          testKeyCLI,
          testEvalOutputCLI,
          testCliReference,
          testConsoleCodePage,
          testTrustCLI,
          testDerivationShowCLI,
          testSubstituterListingsCLI,
          testPhase4,
          testPhase4IO,
          testToJSONPathIO,
          testByteStringSemantics,
          testByteStringSemanticsIO,
          testSourceBytesIO,
          testSymbol,
          testCAttrSet,
          testCThunk,
          testArenaGuard,
          testBytecodeCompile,
          testBytecodeTags,
          testLambdaShape,
          testUnknownTags,
          testBytecodeCorrupt,
          testBytecodeCountSpill,
          testBytecodePerElement,
          testValueCountWidths,
          testStoreNameSinks,
          testNarNameSafety,
          testStoreNameSinksIO,
          testClassIFollowups,
          testClassIFollowupsIO,
          testInStoreCopyIO,
          testWalkPathRules,
          testImportLinkRules,
          testAbsolutePathStrings,
          testEvalPolicyRules,
          testEvalPolicyIO,
          testDrivelessPathsIO,
          testEvalPolicyCLI,
          testCorepkgsCLI,
          testSearchPathFetchCLI,
          testSearchPathCLI,
          testFetchRetryCLI,
          testDownloadCacheCLI,
          testResultPrinterCLI,
          testConfigBytesCLI,
          testInterruptsPropagate
        ]
  let total = length results
      passed = length (filter id results)
      failed = total - passed
  putStrLn $ "\n" ++ show passed ++ "/" ++ show total ++ " passed"
  if failed > 0
    then do
      putStrLn $ show failed ++ " FAILED"
      exitFailure
    else do
      putStrLn "All tests passed."
      exitSuccess
