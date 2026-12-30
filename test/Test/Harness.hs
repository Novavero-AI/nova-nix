{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What the test modules share: the result type, its runners and
-- assertions, evaluation under the pure and the IO evaluator, and the
-- fixtures the tests of more than one module use.
module Test.Harness
  ( TestResult (..),
    derivationFixturesVar,
    DerivationFixtures (..),
    derivationFixtureFiles,
    derivationFixtures,
    fixturesNamed,
    fixturesIncomplete,
    withDerivationFixtures,
    runTest,
    runTestM,
    settled,
    quickCheckPasses,
    quickCheckPassesOver,
    quickly,
    assertEqual,
    andThen,
    allFailures,
    bytesText,
    storePathStringValue,
    fetchedStorePath,
    assertRight,
    assertLeft,
    testBaseDir,
    testOrigin,
    testPos,
    testVar,
    assertParse,
    assertParseIn,
    withGlobals,
    evalNix,
    evalNixBytes,
    evalNixBytesOn,
    parseErrorTag,
    assertEval,
    assertEvalFail,
    assertEvalError,
    assertEvalErrorIO,
    assertParseFail,
    findTestShell,
    withTestShell,
    testWithShell,
    firstBashIn,
    repeatedMarker,
    selfHoldingDerivation,
    selfHoldingPrinted,
    selfHoldingPrintedStrict,
    censusStoreHash,
    setLayerRhsMax,
    setMaxLayers,
    sitesAdded,
    evalNixIOStoreDir,
    evalNixIO,
    evalNixIOReadOnly,
    testEvalState,
    testReadOnlyEvalState,
    testSessionStore,
    eachOpening,
    evalDerivationIO,
    evalDerivationIOStore,
    runTestIO,
    runTestIOReadOnly,
    nixQuotedPath,
    urlPathOf,
    fileUrlOf,
    fileUrlAt,
    symlinksAvailable,
    inputClosureOf,
    inputClosureWith,
    walkWatchdogMicros,
    positionsFile,
    evalNixInFile,
    evalNixAsFile,
    jsonInFile,
    positionJson,
    envSpelling,
    genJson,
    pureDepGraph,
    chunkReader,
    collectChunks,
    removeIfExists,
    giveSlotsBack,
    quotedAsCxx,
    throwawayKey,
    throwawaySecretKey,
    withTempStore,
    runTogether,
    deleteNamed,
    forceRemoveIfExists,
    whileUnreadable,
    whileUnsearchable,
    withStalledFifo,
    tarPathOrDie,
    tarDir,
    tarFile,
    profileFixture,
    narSpecStr,
    narSpecVector,
    narSpecFileVector,
    offeredThenFetched,
    offeredSubstitute,
    servedPaths,
    servedNar,
    narInfoRequest,
    narRequest,
    spelledDrvPath,
    fixtureGit,
    makeGitFixture,
    evalNixIOStore,
    evalNixIOStoreReadOnly,
    evalNixIOIn,
    canonicalAs,
    simpleTestDrv,
    genDrvName,
    genFixturePath,
    genTextOf,
    testDrvPath,
    builderFailedMessage,
    exitedMessage,
    exitedReason,
    hashMismatchMessage,
    cannotCheckMessage,
    mkTestBuildDrv,
    checkNamed,
    hostToolsEnv,
    hostToolsAttrs,
    evalAndBuild,
    unexpectedOps,
    trustPe,
    evalChildFlag,
    evalChild,
    emits,
    inTestSession,
    inTestSessionUnder,
    posixOnlyEntries,
    decodeFormals,
    compiledBindings,
    sigTestKeyText,
    sigTestWrongKeyText,
    sigTestSecretKeyFile,
    signedTestNarInfo,
    upstreamBaseEnvNames,
    purePolicy,
    restrictedPolicy,
    evalNixWith,
    withEnvVar,
    testLogger,
    textLogger,
    buildRecording,
    failedText,
    genSignatures,
    genContentAddress,
  )
where

import qualified Codec.Archive.Tar.Entry as TarEntry
import Control.Concurrent (newEmptyMVar, newQSemN, putMVar, readMVar, signalQSemN, waitQSemN)
import Control.Concurrent.Async (concurrently, mapConcurrently)
import Control.Exception (IOException, SomeAsyncException (..), SomeException, bracket, bracket_, displayException, fromException, throwIO, try)
import Control.Monad (filterM, unless, when)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Functor.Identity (Identity (..))
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (find, isPrefixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Word (Word32, Word64, Word8)
import qualified GHC.Foreign as GHCForeign
import GHC.IO.Encoding (getFileSystemEncoding)
import HttpFixture (Reply (..), httpResponse)
import Nix.Builder (BuildConfig (..), BuildResult (..), BuildStop (..), buildDerivation, checkDerivation, defaultBuildConfig, exitText, hostStatusReading)
import Nix.Builder.Quarantine (quarantineSuffix)
import Nix.Builder.SlotWait (waitSuffix)
import Nix.Builtins (builtinEnv, rootScopeNames)
import qualified Nix.Daemon.Protocol as Proto
import qualified Nix.DependencyGraph as DepGraph
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..), currentPlatform, platformToText)
import Nix.Eval (EvalPolicy (..), MonadEval (..), NixValue (..), StringContext (..), StringContextElement (..), attrSetLookup, evalParsed, force, mkStr, runPureEval, sessionNames, typeName, unrestrictedPolicy)
import Nix.Eval.CBytecode (cbcArg1, cbcCountedPayload)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.CStats (EnvSiteFigures (..), SetSiteFigures (..), SiteCounts (..), siteCounts)
import Nix.Eval.Compile (BcBindings (..), decodeBcBindings, decodeBcFormals)
import Nix.Eval.EvalFormals (EvalFormals (..))
import Nix.Eval.IO (EvalState (..), SessionSettings (..), SessionStore (..), evalBaseEnv, newEvalStateWith, runEvalIO, sourceCopies, withEvalSession)
import Nix.Eval.Policy (hostPathRules)
import Nix.Expr.Resolve (UnboundVariable (..), staticGlobalNames, undefinedVariableMessage)
import Nix.Expr.Types
import Nix.Fetch.Url (encodeUrlPath, pathToUrlPath)
import Nix.Hash (FileIngestionMethod (..), hashAlgoBytes)
import Nix.Host (Host (..))
import Nix.Http (RetryEffects (..), TransferPolicy (..))
import Nix.Json (Json (..))
import qualified Nix.Key as Key
import Nix.Logger (EscapeFilter (..), Level, Logger (..), handleLogger, plainLogger)
import Nix.Parser (Parse (..), SourceError (..), parseNix, parseNixInScope, parseNixWithScope, parsedExpr, startupNames)
import Nix.Push (storePathBasename)
import qualified Nix.Realise as Realise
import Nix.Store (DeleteOutcome (..), PathRegistration, Store (..), closeStore, deleteStorePathRaw, materializeEvalSources, materializeEvalStoreWrites, openStore, storeEntryName)
import Nix.Store.EntryName (NameRules, hostNameRules)
import Nix.Store.Inputs (InputClosure, newInputClosureWith)
import Nix.Store.Metadata (storeModificationTime)
import Nix.Store.Ops (Derivers (..), EvalWrites (..), StoreOps (..), StoreQueries (..), localQueries, withLocalStore)
import Nix.Store.Path (StoreDir (..), StorePath, defaultStoreDir, parseStorePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Refusal (untracedRefusal)
import Nix.Store.Tree (removeTree)
import qualified Nix.Substituter as Subst
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getPermissions, getTemporaryDirectory, removeDirectoryRecursive, writable)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv, unsetEnv)
import qualified System.Environment.Blank as Blank
import System.Exit (ExitCode (..))
import System.FilePath (splitSearchPath, (</>))
import qualified System.FilePath.Windows as Win
import System.IO (IOMode (..), hPutStrLn, hSetEncoding, hSetNewlineMode, noNewlineTranslation, stderr, utf8, withBinaryFile)
import System.IO.Error (isPermissionError)
import qualified System.Info as SI
import qualified System.Process as Proc
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Test harness
-- ---------------------------------------------------------------------------

data TestResult = Pass | Fail !Text

-- | The environment variable naming a directory holding upstream's
-- derivation fixtures (@src\/libstore-tests\/data\/derivation@ at the tag CI
-- fetches, each @.drv@ beside its JSON).  Unset, the tests that read them
-- skip.
derivationFixturesVar :: String
derivationFixturesVar = "NOVA_NIX_TEST_DERIVATION_DIR"

-- | The files of that directory the tests read, as the directory lays them
-- out, which are the files @.github\/nix-fixtures\/fetch-derivations.sh@
-- fetches.
derivationFixtureFiles :: [FilePath]
derivationFixtureFiles =
  [ "simple-derivation.drv",
    "simple-derivation.json",
    "ia" </> "advanced-attributes.drv",
    "ia" </> "advanced-attributes.json",
    "ia" </> "advanced-attributes-defaults.drv",
    "ia" </> "advanced-attributes-defaults.json",
    "ia" </> "advanced-attributes-structured-attrs.drv",
    "ia" </> "advanced-attributes-structured-attrs.json",
    "ia" </> "advanced-attributes-structured-attrs-defaults.drv",
    "ia" </> "advanced-attributes-structured-attrs-defaults.json",
    "ca" </> "advanced-attributes.drv",
    "ca" </> "advanced-attributes-defaults.drv"
  ]

-- | What 'derivationFixturesVar' leaves the groups that read the fixtures.
data DerivationFixtures
  = -- | The variable is unset.
    FixturesUnset
  | -- | The variable names a directory holding every fixture.
    FixturesAt !FilePath
  | -- | The variable names a directory, or something that is not one, that
    -- lacks these fixtures.
    FixturesIncomplete !FilePath ![FilePath]
  deriving (Eq, Show)

-- | What the variable names.
derivationFixtures :: IO DerivationFixtures
derivationFixtures = lookupEnv derivationFixturesVar >>= fixturesNamed

-- | What a directory, or no directory, gives the groups: every fixture is
-- looked for, so that a wrong directory is one failure and not an exception
-- in the middle of a group.
fixturesNamed :: Maybe FilePath -> IO DerivationFixtures
fixturesNamed Nothing = pure FixturesUnset
fixturesNamed (Just dir) = do
  lacking <- filterM (fmap not . Dir.doesFileExist . (dir </>)) derivationFixtureFiles
  pure $ case lacking of
    [] -> FixturesAt dir
    _ -> FixturesIncomplete dir lacking

-- | The failure of a group whose fixtures are named and not all there: one
-- line, naming the variable and what its directory lacks.
fixturesIncomplete :: FilePath -> [FilePath] -> IO Bool
fixturesIncomplete dir lacking =
  runTest
    (T.pack derivationFixturesVar <> " names a directory of the fixtures")
    (Fail (T.pack dir <> " lacks " <> T.intercalate ", " (map T.pack lacking)))

-- | A group that reads upstream's derivation fixtures: it skips, naming the
-- variable, where that is unset, and gives 'fixturesIncomplete' where the
-- directory lacks a fixture.
withDerivationFixtures :: (FilePath -> IO [Bool]) -> IO [Bool]
withDerivationFixtures group = do
  fixtures <- derivationFixtures
  case fixtures of
    FixturesUnset -> [] <$ putStrLn ("  SKIP  needs " ++ derivationFixturesVar)
    FixturesIncomplete dir lacking -> (: []) <$> fixturesIncomplete dir lacking
    FixturesAt dir -> group dir

runTest :: Text -> TestResult -> IO Bool
runTest name result = case result of
  Pass -> do
    putStrLn $ "  PASS  " ++ T.unpack name
    pure True
  Fail msg -> do
    putStrLn $ "  FAIL  " ++ T.unpack name ++ ": " ++ T.unpack msg
    pure False

-- | Like 'runTest' but for tests that need IO to produce their result.
-- A synchronous exception escaping the action becomes one FAIL line
-- instead of aborting the whole suite (which would skip every later group
-- and its cleanup).  An asynchronous one, an interrupt or a killed
-- thread, stops the suite, as it stops any program.
runTestM :: Text -> IO TestResult -> IO Bool
runTestM name action = settled action >>= runTest name

-- | A test's result, a synchronous exception escaping it its failure, as
-- 'runTestM' takes it, for tests run together and told in order.
settled :: IO TestResult -> IO TestResult
settled action = do
  outcome <- try action
  case outcome of
    Left (e :: SomeException)
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> pure (Fail ("uncaught exception: " <> T.pack (show e)))
    Right result -> pure result

-- | A property's result over QuickCheck's default number of cases.
quickCheckPasses :: (QC.Testable property) => property -> IO TestResult
quickCheckPasses = quickCheckPassesOver (QC.maxSuccess QC.stdArgs)

-- | A property's result over the number of cases given, with QuickCheck's
-- report as the failure.
quickCheckPassesOver :: (QC.Testable property) => Int -> property -> IO TestResult
quickCheckPassesOver cases property = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = cases} property
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | A property's result over as many cases as a quick one can have.
quickly :: (QC.Testable property) => property -> IO TestResult
quickly = quickCheckPassesOver 500

assertEqual :: (Eq a, Show a) => Text -> a -> a -> TestResult
assertEqual label expected actual
  | expected == actual = Pass
  | otherwise =
      Fail $
        label
          <> ": expected "
          <> T.pack (show expected)
          <> " but got "
          <> T.pack (show actual)

-- | The first failure of two results, or 'Pass' when both pass.
andThen :: TestResult -> TestResult -> TestResult
andThen first second = case first of
  Pass -> second
  failed -> failed

-- | Every failure among the results, in order, as one failure, or 'Pass'
-- when all pass: for checks that do not depend on one another, so that a
-- run that breaks several reports all of them.
allFailures :: [TestResult] -> TestResult
allFailures results = case [message | Fail message <- results] of
  [] -> Pass
  messages -> Fail (T.intercalate "; " messages)

-- | Decode bytes as text, each byte that is not UTF-8 becoming U+FFFD: the
-- bytes of a string value in a failure message, and the report of a build,
-- which is bytes, where an assertion reads it as text.
bytesText :: BS.ByteString -> Text
bytesText = TE.decodeUtf8With lenientDecode

-- | A store path as a fetcher or a source importer returns it: its text,
-- carrying itself as context.
storePathStringValue :: StorePath -> NixValue
storePathStringValue sp = VStr (TE.encodeUtf8 (storePathToText defaultStoreDir sp)) (StringContext (Set.singleton (SCPlain sp)))

-- | The store path a fetcher's result names, when it is the string with
-- itself as context that upstream's fetchers return.
fetchedStorePath :: NixValue -> Maybe StorePath
fetchedStorePath val = case val of
  VStr bytes _ -> do
    sp <- parseStorePath defaultStoreDir (bytesText bytes)
    if val == storePathStringValue sp then Just sp else Nothing
  _ -> Nothing

assertRight :: (Show e) => Text -> Either e a -> (a -> TestResult) -> TestResult
assertRight label result check = case result of
  Left err -> Fail (label <> ": got error: " <> T.pack (show err))
  Right val -> check val

assertLeft :: (Show a) => Text -> Either e a -> TestResult
assertLeft _ (Left _) = Pass
assertLeft label (Right val) = Fail (label <> ": expected error but got: " <> T.pack (show val))

-- | What a test expression's relative path literals resolve against.
-- Absolute, because that is the invariant the parser establishes: no
-- relative path literal survives parsing, so nothing downstream has to know
-- what one would have meant.
testBaseDir :: FilePath
testBaseDir = "/nova-nix-test"

-- | Where a test expression's source comes from: text with no file, as an
-- @--expr@ argument is.
testOrigin :: SourceOrigin
testOrigin = SourceText "<test>"

-- | A position in a test expression's source.
testPos :: Int -> Int -> SrcPos
testPos = SrcPos testOrigin

-- | A variable written at the start of the test origin, for a tree built
-- by hand, which no message reports the position of.
testVar :: Text -> Expr
testVar = EVar (Just (testPos 1 1))

-- | Helper: parse and check result.
assertParse :: Text -> Text -> Expr -> TestResult
assertParse = assertParseIn []

-- | 'assertParse' for source whose free variables are bound around it, the
-- way @scopedImport@ binds its scope ('parseNixInScope'): each stays a
-- name-based 'EVar'.
assertParseIn :: [Text] -> Text -> Text -> Expr -> TestResult
assertParseIn names label source expected =
  assertRight label (parsedExpr <$> parseResult (parseNixInScope PosixHost (startupNames unrestrictedPolicy) (Set.fromList names) staticGlobalNames testBaseDir testOrigin (TE.encodeUtf8 source))) $ \actual ->
    assertEqual label expected actual

-- | The root environment's names with more bound around them.
withGlobals :: [Text] -> Set.Set Text
withGlobals names = Set.union (Set.fromList names) staticGlobalNames

-- | Helper: parse Nix source and evaluate with builtinEnv.  Parse errors
-- are tagged so failure assertions can tell them apart from eval errors.
evalNix :: Text -> Either Text NixValue
evalNix = evalNixBytes . TE.encodeUtf8

-- | 'evalNix' over source bytes, which need not be UTF-8.
evalNixBytes :: BS.ByteString -> Either Text NixValue
evalNixBytes = evalNixBytesOn PosixHost

-- | 'evalNixBytes' for source read on a host, whose line endings read as
-- that host reads them.
evalNixBytesOn :: Host -> BS.ByteString -> Either Text NixValue
evalNixBytesOn host source = case parseResult (parseNix host testBaseDir testOrigin source) of
  Left err -> Left (sourceFailure err)
  Right parsed -> runPureEval (evalParsed (builtinEnv unrestrictedPolicy 0 []) parsed)

-- | Prefix marking a parse (not eval) failure in 'evalNix' results.
parseErrorTag :: Text
parseErrorTag = "parse error: "

-- | A source failure as an 'evalNix' result: a syntax error carries
-- 'parseErrorTag'; an unbound variable reads as the evaluation error
-- upstream raises for it, before evaluating anything.
sourceFailure :: SourceError -> Text
sourceFailure (SyntaxError _ err _) = parseErrorTag <> T.pack (show err)
sourceFailure (UndefinedVariable (UnboundVariable _ name) _) = undefinedVariableMessage name

-- | Assert that a Nix expression evaluates to the expected value.
assertEval :: Text -> Text -> NixValue -> TestResult
assertEval label source expected =
  assertRight label (evalNix source) $ \actual ->
    assertEqual label expected actual

-- | Assert that a Nix expression parses but fails to EVALUATE.  A parse
-- failure fails the assertion: a test documenting a runtime error must
-- not keep passing after a regression stops the construct from parsing.
assertEvalFail :: Text -> Text -> TestResult
assertEvalFail label source = case evalNix source of
  Left err
    | parseErrorTag `T.isPrefixOf` err ->
        Fail (label <> ": expected an eval error but the source did not parse: " <> err)
    | otherwise -> Pass
  Right val -> Fail (label <> ": expected eval failure but got: " <> T.pack (show val))

-- | Assert that a Nix expression parses and fails to evaluate with exactly
-- the given message, for errors whose wording is upstream's.
assertEvalError :: Text -> Text -> Text -> TestResult
assertEvalError label source expected = case evalNix source of
  Left err
    | parseErrorTag `T.isPrefixOf` err ->
        Fail (label <> ": expected an eval error but the source did not parse: " <> err)
    | otherwise -> assertEqual label expected err
  Right val -> Fail (label <> ": expected eval failure but got: " <> T.pack (show val))

-- | 'assertEvalError' under the IO evaluator, which keeps a forced
-- thunk's value and marks one while it is being forced, as upstream's
-- evaluator does; the pure one does neither.
assertEvalErrorIO :: FilePath -> Text -> Text -> Text -> IO TestResult
assertEvalErrorIO baseDir label source expected = do
  result <- evalNixIO baseDir source
  pure $ case result of
    Left err -> assertEqual label expected err
    Right val -> Fail (label <> ": expected eval failure but got: " <> T.pack (show val))

-- | Assert that a Nix expression fails at PARSE time.
assertParseFail :: Text -> Text -> TestResult
assertParseFail label source = case evalNix source of
  Left err
    | parseErrorTag `T.isPrefixOf` err -> Pass
    | otherwise ->
        Fail (label <> ": expected a parse error but evaluation failed instead: " <> err)
  Right val -> Fail (label <> ": expected parse failure but got: " <> T.pack (show val))

-- ---------------------------------------------------------------------------
-- Shell discovery for builder tests
-- ---------------------------------------------------------------------------

-- | Find a POSIX-compatible shell for builder tests, or say why there is
-- none.  On Unix, always @\/bin\/sh@.  On Windows, the first @bash.exe@ in
-- Git for Windows' install directories and then in the directories of
-- @PATH@, in order, leaving out the Windows directory: its @bash.exe@ is
-- the WSL launcher, which starts a Linux distribution's shell where a
-- builder needs a Windows one, and the executable search of
-- @findExecutable@ reaches it before @PATH@.  Real Nix builders always
-- use bash from the store - this bridges the gap until nova-nix
-- bootstraps its own bash derivation.
findTestShell :: IO (Either Text Text)
findTestShell = case SI.os of
  "mingw32" -> do
    windowsDir <- fromMaybe defaultWindowsDirectory <$> lookupEnv "SystemRoot"
    pathDirs <- maybe [] splitSearchPath <$> lookupEnv "PATH"
    found <- firstBashIn Dir.doesFileExist windowsDir (gitForWindowsBinDirs <> pathDirs)
    pure (maybe (Left noTestShellMessage) (Right . T.pack) found)
  _ -> pure (Right "/bin/sh")

-- | A group of tests that run builders, given the test shell: where there
-- is none, the group is one failing test that says why.
withTestShell :: (Text -> IO [Bool]) -> IO [Bool]
withTestShell group =
  findTestShell >>= either (\why -> sequence [runTest "a shell for the builders" (Fail why)]) group

-- | A test that runs a builder, given the test shell: where there is
-- none, it fails and says why.
testWithShell :: (Text -> IO TestResult) -> IO TestResult
testWithShell test = findTestShell >>= either (pure . Fail) test

-- | The first @bash.exe@ that exists in the directories, in order, leaving
-- out the Windows directory, the second argument, and everything under it.
-- The existence test is a parameter so that the search runs over any monad.
firstBashIn :: (Monad m) => (FilePath -> m Bool) -> FilePath -> [FilePath] -> m (Maybe FilePath)
firstBashIn exists windowsDir =
  foldr tryDirectory (pure Nothing) . filter (not . underDirectory windowsDir)
  where
    tryDirectory dir next = do
      let candidate = dir Win.</> windowsBashName
      present <- exists candidate
      if present then pure (Just candidate) else next

-- | Whether a path is the directory or lies under it, compared as Windows
-- compares paths: by whole components, ignoring case and whether a
-- separator is a slash or a backslash.
underDirectory :: FilePath -> FilePath -> Bool
underDirectory parent path = components parent `isPrefixOf` components path
  where
    components = map (map toLower) . Win.splitDirectories . Win.normalise

-- | The file name of a Windows bash.
windowsBashName :: FilePath
windowsBashName = "bash.exe"

-- | Where Git for Windows installs its bash, for a 64-bit and a 32-bit install.
gitForWindowsBinDirs :: [FilePath]
gitForWindowsBinDirs =
  [ "C:\\Program Files\\Git\\bin",
    "C:\\Program Files (x86)\\Git\\bin"
  ]

-- | The Windows directory where @SystemRoot@ is not set.
defaultWindowsDirectory :: FilePath
defaultWindowsDirectory = "C:\\Windows"

-- | How a test that needs a shell fails where the search finds none.
noTestShellMessage :: Text
noTestShellMessage =
  "no Windows bash.exe found: install Git for Windows or put a Windows bash on PATH (the bash.exe under the Windows directory is the WSL launcher and is passed over)"

-- ---------------------------------------------------------------------------
-- Tests: Eval - Values reached twice
-- ---------------------------------------------------------------------------

-- | Upstream's repeated marker, @printRepeated@ (print.cc at 2.24.9).
repeatedMarker :: Text
repeatedMarker = "\x00ABrepeated\x00BB"

-- | A derivation with one output, which its @all@ and @out@ attributes
-- hold, so the derivation holds itself.
selfHoldingDerivation :: Text
selfHoldingDerivation = "derivation { name = \"a\"; system = \"x\"; builder = \"/bin/sh\"; }"

-- | What @nix-instantiate --eval@ 2.24.9 prints for
-- 'selfHoldingDerivation', as its wrapper (primops/derivation.nix) and
-- @printAmbiguous@ make it: forcing the result forces the arguments and
-- the output's set and neither @all@ nor the paths, and the output
-- attribute is the result's own set, printed first, so it prints as
-- repeated.
selfHoldingPrinted :: Text
selfHoldingPrinted =
  "{ all = <CODE>; builder = \"/bin/sh\"; drvAttrs = { builder = \"/bin/sh\"; name = \"a\"; system = \"x\"; }; drvPath = <CODE>; name = \"a\"; out = "
    <> repeatedMarker
    <> "; outPath = <CODE>; outputName = \"out\"; system = \"x\"; type = \"derivation\"; }"

-- | What @nix-instantiate --eval --strict@ 2.24.9 prints for
-- 'selfHoldingDerivation'.  The drvPath is 2.24.9's, and the outPath is
-- the one that .drv names: the drvPath hashes the .drv's text, which
-- holds it.
selfHoldingPrintedStrict :: Text
selfHoldingPrintedStrict =
  "{ all = [ "
    <> repeatedMarker
    <> " ]; builder = \"/bin/sh\"; drvAttrs = { builder = \"/bin/sh\"; name = \"a\"; system = \"x\"; }; drvPath = \"/nix/store/l9ldjc53ry43x24hvq73jx7dx0489mhj-a.drv\"; name = \"a\"; out = "
    <> repeatedMarker
    <> "; outPath = \"/nix/store/0pd4llb3k36fnppfxwp6nlwsxwlv0y2c-a\"; outputName = \"out\"; system = \"x\"; type = \"derivation\"; }"

-- ---------------------------------------------------------------------------
-- Tests: Eval - frames tied in C
-- ---------------------------------------------------------------------------

-- | A store path hash: 32 characters of the base-32 alphabet.
censusStoreHash :: Text
censusStoreHash = "0123456789abcdfghijklmnpqrsvwxyz"

-- | The most entries a right operand of @//@ has for the result to be a
-- layer, and the most sets a chain of layers holds:
-- @NN_ATTRSET_LAYER_RHS_MAX@ on a 64-bit target and
-- @NN_ATTRSET_MAX_LAYERS@ (cbits/nn_attrset.h).
setLayerRhsMax, setMaxLayers :: Int
setLayerRhsMax = 16
setMaxLayers = 8

-- | The figures of each site and size that counting by site adds while
-- an action runs; a site or size that gains nothing is left out.
sitesAdded :: IO () -> IO (Either Text SiteCounts)
sitesAdded action = do
  before <- siteCounts
  action
  after <- siteCounts
  pure $ case (before, after) of
    (Just earlier, Just later) ->
      Right
        SiteCounts
          { sitesEnvs = gained envMinus (EnvSiteFigures 0 0 0) (sitesEnvs later) (sitesEnvs earlier),
            sitesEnvSizes = gained (-) 0 (sitesEnvSizes later) (sitesEnvSizes earlier),
            sitesSets = gained setMinus (SetSiteFigures 0 0 0) (sitesSets later) (sitesSets earlier),
            sitesUpdateCopied = sitesUpdateCopied later - sitesUpdateCopied earlier
          }
    _ -> Left "counting by site is off"
  where
    gained minus none later earlier =
      Map.filter (/= none) (Map.mapWithKey (\k figures -> maybe figures (minus figures) (Map.lookup k earlier)) later)
    envMinus (EnvSiteFigures a b c) (EnvSiteFigures x y z) = EnvSiteFigures (a - x) (b - y) (c - z)
    setMinus (SetSiteFigures a b c) (SetSiteFigures x y z) = SetSiteFigures (a - x) (b - y) (c - z)

-- ---------------------------------------------------------------------------
-- Tests: import and IO builtins (IO)
-- ---------------------------------------------------------------------------

-- | The per-suite temp store 'evalNixIO' evaluates against, exposed so
-- a test inspecting materialized trees resolves the same directory.
evalNixIOStoreDir :: IO StoreDir
evalNixIOStoreDir = do
  tmpBase <- getTemporaryDirectory
  pure (StoreDir (tmpBase </> "nova-nix-test-eval-store"))

-- | IO eval against a per-suite temp store, so no test needs a real,
-- writable platform store root: eval-time store writes land under the
-- temp directory, and the suite runs everywhere without provisioning.
evalNixIO :: FilePath -> Text -> IO (Either Text NixValue)
evalNixIO baseDir source = do
  storeDir <- evalNixIOStoreDir
  evalNixIOStore storeDir baseDir source

-- | An evaluation state with no search path, whatever @NIX_PATH@ the suite
-- runs under.  'nixPathSearchPath' makes @NIX_PATH@'s entries, interning
-- their strings, so a test whose result depends on the order names were
-- interned in would otherwise depend on the machine; a test of
-- @NIX_PATH@ itself uses 'evalNixIOWithNixPath'.
testEvalState :: StoreDir -> FilePath -> IO EvalState
testEvalState storeDir = newEvalStateWith testLogger unrestrictedPolicy [] (testSessionStore storeDir) storeDir

-- | 'testEvalState' for a read-only session, as @nova-nix eval@ runs one:
-- the store is asked what it holds, and nothing is added to it or
-- realised there ('unexpectedOps').  Nor is a path a builtin names made
-- valid, so evaluation may name a store path the store does not hold, as
-- @nix-instantiate --eval@ may.
testReadOnlyEvalState :: StoreDir -> FilePath -> IO EvalState
testReadOnlyEvalState storeDir = newEvalStateWith testLogger unrestrictedPolicy [] (ReadOnlySession (localQueries storeDir) unexpectedOps) storeDir

-- | 'evalNixIO' in a read-only session ('testReadOnlyEvalState').
evalNixIOReadOnly :: FilePath -> Text -> IO (Either Text NixValue)
evalNixIOReadOnly baseDir source = do
  storeDir <- evalNixIOStoreDir
  evalNixIOStoreReadOnly storeDir baseDir source

-- | The store a test's evaluation realises contexts against: the local
-- store in the directory, read-write as a build's session is, so what
-- evaluation writes reads back.  Each operation opens the store for
-- itself and closes it ('eachOpening'), since a test's state is made
-- outside any bracket.
testSessionStore :: StoreDir -> SessionStore
testSessionStore storeDir = ReadWriteSession (eachOpening (defaultBuildConfig storeDir))

-- | The local store's operations, each opening the store for itself and
-- closing it once it is done.
eachOpening :: BuildConfig -> StoreOps IO
eachOpening config =
  StoreOps
    { soOpen = withLocalStore testLogger config soOpen,
      soQueries =
        StoreQueries
          { sqValidPaths = \paths -> withLocalStore testLogger config (\ops -> sqValidPaths (soQueries ops) paths),
            sqReferences = \path -> withLocalStore testLogger config (\ops -> sqReferences (soQueries ops) path),
            sqValidDerivers = \path -> withLocalStore testLogger config (\ops -> sqValidDerivers (soQueries ops) path)
          },
      soAddEvalObjects = \objects -> withLocalStore testLogger config (`soAddEvalObjects` objects),
      soAddSourceTree = \name refs entry -> withLocalStore testLogger config (\ops -> soAddSourceTree ops name refs entry),
      soAddSource = \add -> withLocalStore testLogger config (`soAddSource` add),
      soBuild = \requests -> withLocalStore testLogger config (`soBuild` requests),
      soPlanMissing = \requests -> withLocalStore testLogger config (`soPlanMissing` requests),
      soEnsurePath = \path -> withLocalStore testLogger config (`soEnsurePath` path),
      soCheck = \drvPath outputs -> withLocalStore testLogger config (\ops -> soCheck ops drvPath outputs),
      soAddOutLinkRoot = \link path -> withLocalStore testLogger config (\ops -> soAddOutLinkRoot ops link path),
      soRootLinks = \links -> withLocalStore testLogger config (`soRootLinks` links),
      soAddFileRoot = \directory path -> withLocalStore testLogger config (\ops -> soAddFileRoot ops directory path),
      soEvalWrites = WrittenInDirectory
    }

-- | IO eval of a derivation expression to the 'Derivation' the session
-- recorded for it: forcing the expression's @drvPath@ runs derivationStrict,
-- which records the @.drv@ under that path, and the recipe is read back the
-- way the build driver reads it.  Only the IO evaluator keeps the record.
evalDerivationIO :: FilePath -> Text -> IO (Either Text Derivation)
evalDerivationIO baseDir source = do
  storeDir <- evalNixIOStoreDir
  evalDerivationIOStore storeDir baseDir source

-- | 'evalDerivationIO' against an explicit store directory.
evalDerivationIOStore :: StoreDir -> FilePath -> Text -> IO (Either Text Derivation)
evalDerivationIOStore storeDir baseDir source = case parseResult (parseNix PosixHost baseDir testOrigin (TE.encodeUtf8 ("(" <> source <> ").drvPath"))) of
  Left err -> pure (Left (T.pack (show err)))
  Right parsed -> do
    st <- testEvalState storeDir baseDir
    runEvalIO st $ do
      pathVal <- evalParsed (pure (evalBaseEnv st)) parsed
      case pathVal of
        VStr pathBytes _ -> do
          recorded <- spelledDrvPath (bytesText pathBytes) >>= lookupSessionDrv
          maybe (throwEvalError ("no .drv was recorded for " <> bytesText pathBytes)) (either throwEvalError pure) recorded
        other -> throwEvalError ("expected a drvPath string, got " <> typeName other)

-- | Run a named IO eval test - single label, no double-wrapping.
runTestIO :: Text -> FilePath -> Text -> NixValue -> IO Bool
runTestIO label baseDir source expected = do
  result <- evalNixIO baseDir source
  runTest label $ assertRight label result $ \actual ->
    assertEqual label expected actual

-- | 'runTestIO' in a read-only session ('evalNixIOReadOnly').
runTestIOReadOnly :: Text -> FilePath -> Text -> NixValue -> IO Bool
runTestIOReadOnly label baseDir source expected = do
  result <- evalNixIOReadOnly baseDir source
  runTest label $ assertRight label result $ \actual ->
    assertEqual label expected actual

-- | Quoted path literal for embedding absolute paths in Nix source.
nixQuotedPath :: FilePath -> Text
nixQuotedPath p = T.pack (show p)

-- | A host path as a URL's path, as upstream's @pathToUrlPath@ writes one
-- ('pathToUrlPath'): rooted, a drive the first segment below the root,
-- each segment percent-encoded as a URL's path is written.
urlPathOf :: FilePath -> Text
urlPathOf path = bytesText (encodeUrlPath (pathToUrlPath hostPathRules (TE.encodeUtf8 (T.pack path))))

-- | A host path as a @file:@ URL with an empty authority, as upstream
-- writes a path's URL: @file:\/\/\/C:\/...@ on Windows.
fileUrlOf :: FilePath -> Text
fileUrlOf = fileUrlAt ""

-- | A host path as a @file:@ URL whose authority is the one given.
fileUrlAt :: Text -> FilePath -> Text
fileUrlAt authority path = "file://" <> authority <> urlPathOf path

-- | Whether this host can create symlinks (Windows needs Developer Mode
-- or elevation).  The symlink-walk fixtures cannot be built without it,
-- so their groups skip loudly rather than fail.
symlinksAvailable :: IO Bool
symlinksAvailable = do
  tmpBase <- getTemporaryDirectory
  let probeDir = tmpBase </> "nova-nix-test-link-probe"
  Dir.removePathForcibly probeDir
  createDirectoryIfMissing True probeDir
  BS.writeFile (probeDir </> "target.txt") "t"
  outcome <- try (Dir.createFileLink "target.txt" (probeDir </> "link"))
  Dir.removePathForcibly probeDir
  pure $ case (outcome :: Either SomeException ()) of
    Left _ -> False
    Right () -> True

-- | The closure of the given store paths in a store, which is what a
-- builtin's reads are held to.  A store directory that cannot be resolved
-- is an error of the test.
inputClosureOf :: StoreDir -> [StorePath] -> IO InputClosure
inputClosureOf = inputClosureWith hostNameRules

-- | 'inputClosureOf' under the given rules for the names a file system
-- holds, to check what another host's rules decide.
inputClosureWith :: NameRules -> StoreDir -> [StorePath] -> IO InputClosure
inputClosureWith rules storeDir paths = newInputClosureWith rules storeDir (Set.fromList paths) >>= either (ioError . userError . T.unpack) pure

-- | Watchdog for cycle-termination tests: with symlinks as leaves every
-- walk returns promptly, while a regression to link-following recurses
-- forever - and a hung suite is worse than a failed one.
walkWatchdogMicros :: Int
walkWatchdogMicros = 30 * 1000 * 1000

-- ---------------------------------------------------------------------------
-- Tests: builtins.unsafeGetAttrPos
-- ---------------------------------------------------------------------------

-- | The file 'evalNixInFile' parses its source as.
positionsFile :: Text
positionsFile = "/nova-nix-test/positions.nix"

-- | 'evalNix' for source parsed as the file 'positionsFile', so the
-- positions recorded in it name that file, as upstream's do for a file.
evalNixInFile :: Text -> Either Text NixValue
evalNixInFile = evalNixAsFile positionsFile

-- | 'evalNix' for source parsed as the file named, so the positions
-- recorded in it name that file.
evalNixAsFile :: Text -> Text -> Either Text NixValue
evalNixAsFile file source = case parseResult (parseNix PosixHost testBaseDir (SourceFile file) (TE.encodeUtf8 source)) of
  Left err -> Left (sourceFailure err)
  Right parsed -> runPureEval (evalParsed (builtinEnv unrestrictedPolicy 0 []) parsed)

-- | Assert that @builtins.toJSON@ of source parsed as 'positionsFile' is
-- the expected JSON.  toJSON pins the set @EvalState::mkPos@ builds: its
-- three attributes only, the file a string and the line and column
-- integers.
jsonInFile :: Text -> Text -> Text -> IO Bool
jsonInFile label source expected =
  runTest label $
    assertRight label (evalNixInFile ("builtins.toJSON (" <> source <> ")")) $ \actual ->
      assertEqual label (mkStr expected) actual

-- | The JSON of the position set for a line and column in a file.
positionJson :: Text -> Int -> Int -> Text
positionJson file line column =
  "{\"column\":" <> T.pack (show column) <> ",\"file\":\"" <> file <> "\",\"line\":" <> T.pack (show line) <> "}"

-- ---------------------------------------------------------------------------
-- Tests: environment values as bytes
-- ---------------------------------------------------------------------------

-- | The 'String' that base's environment setters and file functions, and
-- a spawned process's environment, write as the given bytes: on POSIX
-- they encode with the file-system encoding, whose round-trip escape
-- restores every byte its decoding escaped, and on Windows they write
-- UTF-16.
envSpelling :: BS.ByteString -> IO (Maybe String)
envSpelling bytes
  | SI.os == "mingw32" = pure (either (const Nothing) (Just . T.unpack) (TE.decodeUtf8' bytes))
  | otherwise = do
      encoding <- getFileSystemEncoding
      Just <$> BS.useAsCStringLen bytes (GHCForeign.peekCStringLen encoding)

-- ---------------------------------------------------------------------------
-- Tests: structured attributes and the JSON they travel as
-- ---------------------------------------------------------------------------

-- | JSON values up to a nesting depth, strings drawn from what the
-- renderer escapes and what it passes through as UTF-8, numbers across
-- both integer types and finite floats.
genJson :: Int -> QC.Gen Json
genJson depth = QC.oneof (scalars <> [nested | depth > 0])
  where
    scalars =
      [ pure JsonNull,
        JsonBool <$> QC.arbitrary,
        JsonInt . toInteger <$> (QC.arbitrary :: QC.Gen Int64),
        JsonInt . toInteger <$> (QC.arbitrary :: QC.Gen Word64),
        JsonFloat <$> (QC.arbitrary `QC.suchThat` (\d -> not (isNaN d || isInfinite d))),
        JsonString <$> genJsonText
      ]
    nested =
      QC.oneof
        [ JsonArray <$> QC.resize 4 (QC.listOf (genJson (depth - 1))),
          JsonObject . Map.fromList <$> QC.resize 4 (QC.listOf ((,) <$> genJsonText <*> genJson (depth - 1)))
        ]

-- | Text mixing the characters JSON escapes with plain and multi-byte ones.
genJsonText :: QC.Gen Text
genJsonText =
  T.pack <$> QC.listOf (QC.elements ['"', '\\', '/', '\b', '\f', '\n', '\r', '\t', '\0', '\31', '\127', 'a', ' ', '\233', '\8364', '\128512'])

-- ---------------------------------------------------------------------------
-- Tests: DependencyGraph (Phase 3, Batch 5)
-- ---------------------------------------------------------------------------

-- | 'DepGraph.buildDepGraph' over a pure .drv lookup.
pureDepGraph :: (StorePath -> Either Text Derivation) -> Derivation -> StorePath -> Either Text DepGraph.DepGraph
pureDepGraph readDrv rootDrv rootPath = runIdentity (DepGraph.buildDepGraph (Identity . readDrv) rootDrv rootPath)

-- ---------------------------------------------------------------------------
-- Tests: Substituter (Phase 3, Batch 6)
-- ---------------------------------------------------------------------------

-- | A fake HTTP body reader: yields the given chunks, then empty
-- forever (an HTTP BodyReader is just an IO ByteString).
chunkReader :: [BS.ByteString] -> IO (IO BS.ByteString)
chunkReader chunks = do
  ref <- newIORef chunks
  pure $
    atomicModifyIORef' ref $ \case
      [] -> ([], BS.empty)
      (c : cs) -> (cs, c)

-- | Drain a chunk source into the bytes it yields: the consumer of a
-- test that compares a stream's whole content.
collectChunks :: IO BS.ByteString -> IO (Either failure BS.ByteString)
collectChunks pull = go []
  where
    go acc = do
      chunk <- pull
      if BS.null chunk
        then pure (Right (BS.concat (reverse acc)))
        else go (chunk : acc)

-- ---------------------------------------------------------------------------
-- Tests: Store.DB (Phase 2, Batch 1)
-- ---------------------------------------------------------------------------

removeIfExists :: FilePath -> IO ()
removeIfExists path = do
  exists <- doesDirectoryExist path
  when exists (removeDirectoryRecursive path)

-- | Give back every slot set aside or waiting for a logon session in a pool's
-- directory, by its path, so that a test starts with the build accounts taken
-- again: remove each entry whose name ends 'quarantineSuffix' or 'waitSuffix'.
-- A pool that does not exist has none.  'Left' is why an entry could not be
-- removed.
giveSlotsBack :: FilePath -> IO (Either Text ())
giveSlotsBack pool = do
  cleared <- try (Dir.doesDirectoryExist pool >>= \present -> when present clearAll)
  pure (either (Left . unremoved) Right cleared)
  where
    clearAll = do
      names <- Dir.listDirectory pool
      mapM_ (removeTree . (pool </>)) (filter (\name -> any (`isSuffixOf` name) [quarantineSuffix, waitSuffix]) names)
    unremoved :: IOException -> Text
    unremoved problem = "giving back the build accounts set aside in \"" <> T.pack pool <> "\": " <> T.strip (T.pack (displayException problem))

-- | A path as upstream's formatter streams a @std::filesystem::path@:
-- through @std::quoted@, in double quotes with a double quote or a
-- backslash inside escaped by a backslash.
quotedAsCxx :: FilePath -> Text
quotedAsCxx path = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" (T.pack path)) <> "\""

-- ---------------------------------------------------------------------------
-- Tests: Push (pure narinfo construction + closure computation)
-- ---------------------------------------------------------------------------

-- | A secret key from the seed, as the text @nix-store
-- --generate-binary-cache-key@ writes (@name:@ and the base64 of the seed
-- and its public half), with the public key.
throwawayKey :: BS.ByteString -> Either String (Text, Signing.PublicKey)
throwawayKey seed = do
  publicKey <- Signing.parseSecretKey (keyText (seed <> BS.replicate Key.ed25519SeedBytes 0)) >>= Signing.toPublicKey
  pure (keyText (seed <> Signing.pkBytes publicKey), publicKey)
  where
    keyText bytes = "test-cache-1:" <> B64.encode bytes

-- | The key 'throwawayKey' spells, read as a key file holding it is read
-- ("Nix.Key"), with the public key.
throwawaySecretKey :: BS.ByteString -> Either String (Key.SecretKey, Signing.PublicKey)
throwawaySecretKey seed = do
  (keyText, publicKey) <- throwawayKey seed
  secretKey <- either (Left . show) Right (Key.parseSecretKey (TE.encodeUtf8 keyText))
  pure (secretKey, publicKey)

-- | Helper: create a fresh temp store for IO tests.
withTempStore :: (Store -> IO [Bool]) -> IO [Bool]
withTempStore action = do
  tmpBase <- getTemporaryDirectory
  let tmpStore = tmpBase </> "nova-nix-test-store-ops"
  forceRemoveIfExists tmpStore
  createDirectoryIfMissing True tmpStore
  store <- openStore testLogger (StoreDir tmpStore)
  results <- action store
  closeStore store
  forceRemoveIfExists tmpStore
  pure results

-- | Run the actions each on a thread of its own, none of which begins its
-- action before the last thread has started, and give what each came to, a
-- failure as its text.  They run in parallel only in a group the suite runs
-- on several capabilities, which "Main" lists.
runTogether :: [IO a] -> IO [Either Text a]
runTogether actions = do
  started <- newQSemN 0
  gate <- newEmptyMVar
  let waiting action = signalQSemN started 1 *> readMVar gate *> try action
      open = waitQSemN started (length actions) *> putMVar gate ()
  outcomes <- snd <$> concurrently open (mapConcurrently waiting actions)
  pure (map (either (\(failure :: SomeException) -> Left (T.pack (displayException failure))) Right) outcomes)

-- | 'deleteStorePathRaw' of a name spelled as text, refused as
-- 'storeEntryName' refuses it.
deleteNamed :: Store -> Text -> IO (Either Text DeleteOutcome)
deleteNamed store = either (pure . Left) (deleteStorePathRaw store) . storeEntryName

-- | Run an action while a FIFO sits at the path with a writer that never
-- writes, so a read of the path blocks until something interrupts the
-- reader.  A FIFO with no writer at all reads as empty at once, because
-- GHC opens a file non-blocking.
withStalledFifo :: FilePath -> IO a -> IO a
withStalledFifo path action =
  bracket_ (Proc.callProcess "mkfifo" [path]) (Dir.removePathForcibly path) $
    withBinaryFile path ReadWriteMode (const action)

-- | Recursively restore writable permissions then remove.
-- Needed because addToStore/canonicalizeMetadata makes paths read-only.
forceRemoveIfExists :: FilePath -> IO ()
forceRemoveIfExists path = do
  exists <- doesDirectoryExist path
  when exists $ do
    restoreWritable path
    removeDirectoryRecursive path

-- | Give a tree's owner write permission on everything in it, so it can be
-- removed.  A symlink is passed over, never followed: it has no mode of
-- its own, and what it names, such as a chroot's /dev/fd naming
-- /proc/self/fd, is not the tree's to change.
restoreWritable :: FilePath -> IO ()
restoreWritable path = do
  isLink <- Dir.pathIsSymbolicLink path
  unless isLink $ do
    isDir <- doesDirectoryExist path
    when isDir $ do
      perms <- getPermissions path
      -- Read and search too, for a directory a test left closed.
      Dir.setPermissions path (Dir.setOwnerWritable True (Dir.setOwnerReadable True (Dir.setOwnerSearchable True perms)))
      entries <- Dir.listDirectory path
      mapM_ (restoreWritable . (path </>)) entries
    isFile <- Dir.doesFileExist path
    when isFile $ do
      perms <- getPermissions path
      Dir.setPermissions path (Dir.setOwnerWritable True perms)

-- | Run an action while a directory is one its owner may not read, so the
-- removal of a node in it fails opening it, or answer 'Nothing' where this
-- process reads it all the same: as root, and on Windows, whose owner has
-- no read bit to take away.
whileUnreadable :: FilePath -> IO a -> IO (Maybe a)
whileUnreadable dir action = do
  permissions <- getPermissions dir
  bracket_ (Dir.setPermissions dir (Dir.setOwnerReadable False permissions)) (Dir.setPermissions dir permissions) $ do
    listed <- try (Dir.listDirectory dir)
    case listed of
      Right _ -> pure Nothing
      Left (_ :: IOException) -> Just <$> action

-- | Run an action while a directory is one its owner may not pass through,
-- so that a look at anything in it is refused, or answer 'Nothing' where
-- this process looks all the same: as root, and on Windows, whose owner has
-- no search bit to take away.
whileUnsearchable :: FilePath -> IO a -> IO (Maybe a)
whileUnsearchable dir action = do
  permissions <- getPermissions dir
  bracket_ (Dir.setPermissions dir (Dir.setOwnerSearchable False permissions)) (Dir.setPermissions dir permissions) $ do
    looked <- try (Dir.pathIsSymbolicLink (dir </> "nothing"))
    if either isPermissionError (const False) looked then Just <$> action else pure Nothing

-- | A test archive's entry path.  The paths the tests pass are short
-- literals, so encoding one cannot fail; 'error' marks a setup bug, not a
-- test failure.
tarPathOrDie :: Bool -> FilePath -> TarEntry.TarPath
tarPathOrDie isDir p =
  either (error . ("test tar path: " ++)) id (TarEntry.toTarPath isDir p)

tarDir :: FilePath -> TarEntry.Entry
tarDir p = TarEntry.directoryEntry (tarPathOrDie True p)

tarFile :: FilePath -> BL.ByteString -> TarEntry.Entry
tarFile p = TarEntry.fileEntry (tarPathOrDie False p)

-- ---------------------------------------------------------------------------
-- Tests: profiles
-- ---------------------------------------------------------------------------

-- | A store path of a test's own, by the letter its hash ends in and its
-- name.
profileFixture :: Char -> Text -> StorePath
profileFixture letter = StorePath (T.replicate 31 "0" <> T.singleton letter)

-- ---------------------------------------------------------------------------
-- Tests: NAR and hash known-answer vectors
-- ---------------------------------------------------------------------------

-- | Encode one NAR string per the spec: little-endian u64 length, the
-- bytes, zero-padding to the next 8-byte boundary.  Written here from the
-- format definition, deliberately independent of nova-cache's encoder, so
-- these vectors pin the wire layout rather than the library against
-- itself.
narSpecStr :: BS.ByteString -> BS.ByteString
narSpecStr s = lenLE <> s <> padding
  where
    n = BS.length s
    lenLE = BS.pack [fromIntegral ((n `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]
    padding = BS.replicate ((8 - n `mod` 8) `mod` 8) 0

-- | Hand-encoded NAR of a directory holding an executable, a plain file,
-- and a symlink - covering entry ordering, the executable marker, content
-- padding, and all node kinds.
narSpecVector :: BS.ByteString
narSpecVector =
  BS.concat $
    map
      narSpecStr
      [ "nix-archive-1",
        "(",
        "type",
        "directory",
        "entry",
        "(",
        "name",
        "bin",
        "node",
        "(",
        "type",
        "directory",
        "entry",
        "(",
        "name",
        "tool",
        "node",
        "(",
        "type",
        "regular",
        "executable",
        "",
        "contents",
        "#!x",
        ")",
        ")",
        ")",
        ")",
        "entry",
        "(",
        "name",
        "data.txt",
        "node",
        "(",
        "type",
        "regular",
        "contents",
        "hello\n",
        ")",
        ")",
        "entry",
        "(",
        "name",
        "link",
        "node",
        "(",
        "type",
        "symlink",
        "target",
        "data.txt",
        ")",
        ")",
        ")"
      ]

-- | Hand-encoded NAR of just @data.txt@, for the on-disk addToStore vector.
-- No executable entry, so the vector stays a fixture for addToStore rather
-- than for the exec bit; 'testExecBit' covers that on both platforms.
narSpecFileVector :: BS.ByteString
narSpecFileVector =
  BS.concat $
    map
      narSpecStr
      [ "nix-archive-1",
        "(",
        "type",
        "directory",
        "entry",
        "(",
        "name",
        "data.txt",
        "node",
        "(",
        "type",
        "regular",
        "contents",
        "hello\n",
        ")",
        ")",
        ")"
      ]

-- | Fetch a path as a build does, from the first cache that offers it: the
-- reference query, then the fetch from its substitute, answering the
-- registration of a path that arrived, which nothing records.  A path no
-- cache offers is 'Subst.SubstNotFound', and a query that fails is
-- 'Subst.SubstError' with its message.
offeredThenFetched :: TransferPolicy -> RetryEffects IO -> Store -> [Subst.CacheConfig] -> StorePath -> IO (Subst.SubstResult PathRegistration)
offeredThenFetched policy effects store caches sp = do
  offer <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger policy effects Realise.NoFallback caches sp)
  case offer of
    Realise.Offered substitute _ -> Subst.fetchSubstituteWith Subst.WaitsForLock policy effects store substitute pure
    Realise.NotOffered -> pure Subst.SubstNotFound
    Realise.QueryFailed failure -> pure (Subst.SubstError failure)

-- | The substitute a cache offered, if one did.
offeredSubstitute :: Realise.Offer s -> Maybe s
offeredSubstitute (Realise.Offered substitute _) = Just substitute
offeredSubstitute Realise.NotOffered = Nothing
offeredSubstitute (Realise.QueryFailed _) = Nothing

-- | What a loopback cache answers for paths with their references: each
-- one's narinfo, signed by 'sigTestKeyText' and naming them, at
-- 'narInfoRequest', and its NAR ('servedNar'), uncompressed at
-- 'narRequest'.  Any other request is a 404.  With the public key that
-- verifies the narinfos.
servedPaths :: [(StorePath, [StorePath])] -> Either String (Text, BS.ByteString -> Reply)
servedPaths entries = do
  publicKey <- Signing.renderPublicKey <$> (Signing.parseSecretKey sigTestKeyText >>= Signing.toPublicKey)
  answers <- Map.fromList . concat <$> traverse served entries
  pure (publicKey, \target -> Send (maybe (httpResponse "404 Not Found" "") (httpResponse "200 OK") (Map.lookup target answers)))
  where
    served (path, references) = do
      (_, narInfo) <- signedTestNarInfo path references (narUrl path) (servedNar path)
      pure [(narInfoRequest path, TE.encodeUtf8 narInfo), (narRequest path, servedNar path)]
    narUrl path = "nar/" <> spName path <> ".nar"

-- | The request target of a path's narinfo.
narInfoRequest :: StorePath -> BS.ByteString
narInfoRequest path = "/" <> TE.encodeUtf8 (spHash path) <> ".narinfo"

-- | The request target of a path's NAR in 'servedPaths'.
narRequest :: StorePath -> BS.ByteString
narRequest path = "/nar/" <> TE.encodeUtf8 (spName path) <> ".nar"

-- | The NAR 'servedPaths' serves for a path: one file holding its name.
servedNar :: StorePath -> BS.ByteString
servedNar path = NAR.serialise (NAR.NarRegular False (TE.encodeUtf8 (spName path) <> "\n"))

-- | The store path a @drvPath@ string spells.
spelledDrvPath :: (MonadEval m) => Text -> m StorePath
spelledDrvPath spelled = maybe (throwEvalError ("not a store path: " <> spelled)) pure (parseStorePath defaultStoreDir spelled)

-- ---------------------------------------------------------------------------
-- builtins.fetchGit against a real repository
-- ---------------------------------------------------------------------------

-- | One git command against a fixture repository, identity and signing
-- pinned so no host configuration participates.  Nonzero exit throws
-- with git's stderr, failing the calling test loudly.
fixtureGit :: FilePath -> [String] -> IO Text
fixtureGit dir args = do
  (code, out, errOut) <-
    Proc.readCreateProcessWithExitCode
      (Proc.proc "git" (["-C", dir, "-c", "user.name=nova-nix-test", "-c", "user.email=test@nova-nix.invalid", "-c", "commit.gpgsign=false", "-c", "core.autocrlf=false"] ++ args))
      ""
  case code of
    ExitSuccess -> pure (T.strip (T.pack out))
    ExitFailure n -> fail ("fixture git " ++ unwords args ++ " exited " ++ show n ++ ": " ++ errOut)

-- | A repository whose history is one commit per given file, oldest
-- first; returns the commit SHAs in that order.  SHA wants are enabled
-- up front: a pinned rev that is no branch tip is only fetchable when
-- the serving side allows it, the same opt-in real servers use.
makeGitFixture :: FilePath -> [(FilePath, Text)] -> IO [Text]
makeGitFixture dir files = do
  Dir.createDirectoryIfMissing True dir
  _ <- fixtureGit dir ["init", "--quiet"]
  _ <- fixtureGit dir ["config", "uploadpack.allowAnySHA1InWant", "true"]
  mapM commitOne files
  where
    commitOne (name, contents) = do
      BS.writeFile (dir </> name) (TE.encodeUtf8 contents)
      _ <- fixtureGit dir ["add", "-A"]
      _ <- fixtureGit dir ["commit", "--quiet", "-m", name]
      fixtureGit dir ["rev-parse", "HEAD"]

-- | 'evalNixIO' against an explicit store directory, for expressions
-- whose evaluation writes store objects.
evalNixIOStore :: StoreDir -> FilePath -> Text -> IO (Either Text NixValue)
evalNixIOStore storeDir baseDir source = do
  st <- testEvalState storeDir baseDir
  evalNixIOIn st baseDir source

-- | 'evalNixIOStore' in a read-only session ('testReadOnlyEvalState').
evalNixIOStoreReadOnly :: StoreDir -> FilePath -> Text -> IO (Either Text NixValue)
evalNixIOStoreReadOnly storeDir baseDir source = do
  st <- testReadOnlyEvalState storeDir baseDir
  evalNixIOIn st baseDir source

-- | Evaluate the source under the IO evaluator in the given state, parsed
-- into the session's symbol table, as the evaluation's imports are.
evalNixIOIn :: EvalState -> FilePath -> Text -> IO (Either Text NixValue)
evalNixIOIn st baseDir source = do
  interned <- sessionNames
  case parseResult (parseNixWithScope PosixHost interned staticGlobalNames baseDir testOrigin (TE.encodeUtf8 source)) of
    Left err -> pure (Left (T.pack (show err)))
    Right parsed -> runEvalIO st (evalParsed (pure (evalBaseEnv st)) parsed)

-- | Whether a node has the form 'canonicalizeMetadata' gives it.  On
-- POSIX that is the given mode and the store's time, as @lstat@ reads
-- them.  Windows has no mode, so there it is a file or directory that is
-- read-only and has the store's time.
canonicalAs :: Word32 -> FilePath -> IO TestResult
canonicalAs expected path = do
  status <- nodeStatus path
  case status of
    Just found -> pure (assertEqual (T.pack path) (NodeStatus expected storeModificationTime) found)
    Nothing -> do
      perms <- getPermissions path
      time <- Dir.getModificationTime path
      pure (assertEqual (T.pack path) (False, storeTime) (writable perms, time))
  where
    storeTime = posixSecondsToUTCTime (fromIntegral storeModificationTime)

-- ---------------------------------------------------------------------------
-- Tests: fromATerm + Derivation Output Population (Phase 2, Batch 3)
-- ---------------------------------------------------------------------------

-- | A simple test derivation for round-trip testing.
simpleTestDrv :: Derivation
simpleTestDrv =
  Derivation
    { drvOutputs =
        [ DerivationOutput
            { doName = "out",
              doPath = StorePath "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "hello-1.0",
              doHashAlgo = "",
              doHash = ""
            }
        ],
      drvInputDrvs = Map.empty,
      drvInputSrcs = [],
      drvPlatform = X86_64_Linux,
      drvBuilder = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-bash-5.2/bin/bash",
      drvArgs = ["-e", "/nix/store/cccccccccccccccccccccccccccccccc-stdenv/setup"],
      drvEnv = Map.fromList [("name", "hello-1.0"), ("system", "x86_64-linux")]
    }

-- ---------------------------------------------------------------------------
-- Tests: input-addressed derivations
-- ---------------------------------------------------------------------------

-- | A derivation name the store accepts, short enough that every output's
-- composed name is accepted too.
genDrvName :: QC.Gen Text
genDrvName = T.pack <$> ((:) <$> QC.elements nameStart <*> QC.resize 15 (QC.listOf (QC.elements (nameStart <> "+-._?="))))
  where
    nameStart = ['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9']

-- | A store path of a generated name, its hash in the nix-base32 alphabet.
genFixturePath :: Text -> QC.Gen StorePath
genFixturePath suffix = StorePath <$> genTextOf 32 "0123456789abcdfghijklmnpqrsvwxyz" <*> ((<> suffix) <$> genDrvName)

-- | Text of a given length drawn from an alphabet.
genTextOf :: Int -> String -> QC.Gen Text
genTextOf len alphabet = T.pack <$> QC.vectorOf len (QC.elements alphabet)

-- ---------------------------------------------------------------------------
-- Tests: Builder (Phase 2, Batch 4)
-- ---------------------------------------------------------------------------

-- | The @.drv@ path a builder test hands 'buildDerivation'.  Only a failure
-- message that names the derivation reads it ('builderFailedMessage').
testDrvPath :: StorePath
testDrvPath = StorePath (T.replicate 32 "d") "test-build.drv"

-- | What a build reports when its builder ended as given, such as
-- @failed with exit code 3@, in upstream's words, written out from the
-- derivation's path, its builder's ending and the paths of its outputs.
builderFailedMessage :: StorePath -> Text -> [StorePath] -> Text
builderFailedMessage drvPath ending outputs =
  "Cannot build '" <> spelled drvPath <> "'.\nReason: builder " <> ending <> ".\nOutput paths:" <> foldMap (("\n  " <>) . spelled) outputs
  where
    spelled = storePathToText defaultStoreDir

-- | What a build reports when its builder exited with a status that is
-- not success, in the words of the platform the tests run on ('exitText').
exitedMessage :: StorePath -> Int -> [StorePath] -> Text
exitedMessage drvPath status = builderFailedMessage drvPath (exitText hostStatusReading status)

-- | The line of a build's report that says why its builder failed, when it
-- exited with a status, in the words of the platform the tests run on.
exitedReason :: Int -> Text
exitedReason status = "Reason: builder " <> exitText hostStatusReading status <> "."

-- | What a build reports when a fixed output's hash is not the one its
-- derivation fixes, in upstream's words, written out from the derivation's
-- path, the hash algorithm and the two digests.
hashMismatchMessage :: StorePath -> Text -> BS.ByteString -> BS.ByteString -> Text
hashMismatchMessage drvPath algo specified got =
  "hash mismatch in fixed-output derivation '"
    <> storePathToText defaultStoreDir drvPath
    <> "':\n  specified: "
    <> sri specified
    <> "\n     got:    "
    <> sri got
  where
    sri digest = algo <> "-" <> B64.encode digest

-- | What a check reports when an output asked of the derivation given is
-- not valid and no cache holds it, in upstream's words: the line and the
-- hint that follows it, as its format string has them
-- (@DerivationGoal::haveDerivation@ in derivation-goal.cc at 2.36.0).
cannotCheckMessage :: StorePath -> Text
cannotCheckMessage drvPath =
  "some outputs of '"
    <> storePathToText defaultStoreDir drvPath
    <> "' are not valid, so checking is not possible\n"
    <> "Hint: --rebuild and --check error if the derivation was not previously built and cannot be substituted.\n"
    <> "      Remove it to perform a fresh build, or use --repair to rewrite missing or corrupted builds in the store."

-- | Create a minimal Derivation for builder tests.
-- The shell path is discovered once via 'findTestShell' and threaded through.
-- All scripts are POSIX shell - bash is used on every platform - and may
-- run the host's own tools ('withHostTools').
mkTestBuildDrv :: Text -> StorePath -> Text -> Derivation
mkTestBuildDrv shell outSP script =
  withHostTools
    Derivation
      { drvOutputs =
          [ DerivationOutput
              { doName = "out",
                doPath = outSP,
                doHashAlgo = "",
                doHash = ""
              }
          ],
        drvInputDrvs = Map.empty,
        drvInputSrcs = [],
        drvPlatform = currentPlatform,
        drvBuilder = TE.encodeUtf8 shell,
        drvArgs = ["-c", TE.encodeUtf8 script],
        drvEnv = Map.fromList [("name", "test-build"), ("system", TE.encodeUtf8 (platformToText currentPlatform))]
      }

-- | 'checkDerivation' asked for the outputs of the derivation that have
-- these names.  A name the derivation has no output of is the test's own
-- mistake, which fails it before anything is checked.
checkNamed :: BuildConfig -> Store -> Derivation -> StorePath -> NonEmpty Text -> IO (Either Realise.FailedBuild Realise.CheckVerdict)
checkNamed config store drv drvPath names =
  maybe (ioError (userError ("the derivation has no output of each of " <> show names))) (checkDerivation config store drv drvPath) (traverse named names)
  where
    named name = find ((== name) . doName) (drvOutputs drv)

-- | What a test derivation that runs the host's own tools sets so that it
-- finds them, as any derivation must name the programs it runs: on Unix
-- a @PATH@ of the directories they are in, since a build's own names none;
-- on Windows nothing, since a build's @PATH@ there holds the test shell's
-- own tools.
hostToolsEnv :: Map.Map Text BS.ByteString
hostToolsEnv
  | SI.os == "mingw32" = Map.empty
  | otherwise = Map.singleton "PATH" "/usr/bin:/bin"

-- | A test derivation with 'hostToolsEnv' among its variables, its own
-- winning.
withHostTools :: Derivation -> Derivation
withHostTools drv = drv {drvEnv = Map.union (drvEnv drv) hostToolsEnv}

-- | 'hostToolsEnv' as attributes of a derivation written in source.
hostToolsAttrs :: Text
hostToolsAttrs = Map.foldrWithKey (\name value rest -> name <> " = \"" <> TE.decodeUtf8 value <> "\"; " <> rest) "" hostToolsEnv

-- ---------------------------------------------------------------------------
-- Tests: CLI Integration (Phase 2, Batch 5)
-- ---------------------------------------------------------------------------

-- | End-to-end: eval .nix source, extract derivation, build, verify output.
evalAndBuild :: StoreDir -> Text -> IO (Either Text (BuildResult, Store))
evalAndBuild storeDir source = do
  case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
    Left err -> pure (Left ("parse error: " <> T.pack (show err)))
    Right parsed -> do
      -- The SAME store the build below is given.  Evaluating against the
      -- platform default while building elsewhere is what let a store dir
      -- honored on writes but not on reads pass the whole suite.
      st <- testEvalState storeDir "."
      evalResult <- runEvalIO st $ do
        val <- evalParsed (pure (evalBaseEnv st)) parsed
        -- What the CLI driver does: force drvPath, which runs
        -- derivationStrict (so a missing required attr surfaces as an eval
        -- error) and records the .drv the build reads back by that path.
        drvPathThunk <- case val of
          VAttrs attrs -> attrSetLookup "drvPath" attrs
          _ -> pure Nothing
        case drvPathThunk of
          Just thunk -> do
            pathVal <- force thunk
            case pathVal of
              VStr pathBytes _ -> spelledDrvPath (bytesText pathBytes) >>= lookupSessionDrv >>= traverse (either throwEvalError pure)
              _ -> pure Nothing
          Nothing -> pure Nothing
      case evalResult of
        Left err -> pure (Left ("eval error: " <> err))
        Right Nothing -> pure (Left "result is not a derivation")
        Right (Just drv) -> do
          store <- openStore testLogger storeDir
          let config = defaultBuildConfig storeDir
          -- What evaluation wrote, registered as the CLI driver
          -- registers it before building, but for the derivations, which
          -- the driver registers in one batch with the trees and which
          -- this build is handed as a recipe: eval has no store DB
          -- handle, so anything it wrote is registered here or not at
          -- all.  Skipping it made this harness unable to see a whole
          -- class of driver bug.
          sourceCache <- readIORef (esSourcePathCache st)
          storeWrites <- readIORef (esStoreWriteCache st)
          materializeEvalSources store (sourceCopies sourceCache)
          materializeEvalStoreWrites store storeWrites
          result <- buildDerivation config store drv testDrvPath
          pure (Right (result, store))

-- ---------------------------------------------------------------------------
-- Tests: realising a string's context
-- ---------------------------------------------------------------------------

-- | The operations of a read-only session that should add and realise
-- nothing: each is a failure the test sees.
unexpectedOps :: StoreOps IO
unexpectedOps =
  StoreOps
    { soOpen = pure (),
      soQueries = StoreQueries {sqValidPaths = \_ -> pure Set.empty, sqReferences = \_ -> pure (Right Set.empty), sqValidDerivers = \_ -> pure (Right (Derivers Set.empty))},
      soAddEvalObjects = \_ -> pure (Left (untracedRefusal "an add no test asked for")),
      soAddSourceTree = \_ _ _ -> pure (Left (untracedRefusal "a tree no test asked for")),
      soAddSource = \_ -> pure (Left (untracedRefusal "an object no test asked for")),
      soBuild = \requests -> pure (Left (BuildStop ("a build no test asked for: " <> T.pack (show requests)) 1)),
      soPlanMissing = \requests -> pure (Left (BuildStop ("a plan no test asked for: " <> T.pack (show requests)) 1)),
      soEnsurePath = \path -> pure (Left (BuildStop ("an ensure no test asked for: " <> T.pack (show path)) 1)),
      soCheck = \_ _ -> pure (Left (BuildStop "a check no test asked for" 1)),
      soAddOutLinkRoot = \_ _ -> pure (Left "a root no test asked for"),
      soRootLinks = \_ -> pure (Left "a root no test asked for"),
      soAddFileRoot = \_ _ -> pure (Left "a root no test asked for"),
      soEvalWrites = WrittenInDirectory
    }

-- ---------------------------------------------------------------------------
-- Tests: trust
-- ---------------------------------------------------------------------------

-- | The smallest Portable Executable the scanner recognises: an @MZ@
-- header whose @e_lfanew@, at 0x3C, points at a @PE\\0\\0@ signature at
-- 0x40.
trustPe :: BS.ByteString
trustPe = "MZ" <> BS.replicate 0x3A 0 <> BS.pack [0x40, 0, 0, 0] <> "PE\0\0"

-- ---------------------------------------------------------------------------
-- Arena lifecycle guard (C FFI)
-- ---------------------------------------------------------------------------

-- | Run as a child, evaluate one expression under the IO evaluator, which
-- writes traces and warnings to stderr as it goes, then write its failure
-- to the same stream, so the parent reads them in the order they came.
evalChildFlag :: String
evalChildFlag = "--eval-child"

--
-- Its stderr is written as UTF-8 with no newline translation, as the
-- nova-nix executable writes its own, so the parent reads the same bytes
-- on every platform.
evalChild :: String -> IO ()
evalChild source = do
  hSetEncoding stderr utf8
  hSetNewlineMode stderr noNewlineTranslation
  result <- evalNixIO "." (T.pack source)
  either (\err -> hPutStrLn stderr ("error: " <> T.unpack err)) (const (pure ())) result

-- | Evaluate the source in a child process running 'evalChild' and
-- compare the lines it wrote to stderr with the expected ones.
--
-- The child's stderr is read as the bytes it writes, UTF-8 ('evalChild'),
-- and not through the locale's encoding, which on Windows decodes no byte
-- of a character past ASCII such as the repeated marker's.
emits :: Text -> Text -> [Text] -> IO Bool
emits label source expected = runTestM label $ do
  self <- getExecutablePath
  let child = (Proc.proc self [evalChildFlag, T.unpack source]) {Proc.std_in = Proc.NoStream, Proc.std_err = Proc.CreatePipe}
  err <- Proc.withCreateProcess child $ \_ _ errPipe process -> do
    bytes <- maybe (pure BS.empty) BS.hGetContents errPipe
    bytes <$ Proc.waitForProcess process
  pure (assertEqual label expected (T.lines (bytesText err)))

-- | Run an action in an evaluation session with no search path, as the
-- suite and its children run theirs; a state made inside it is its own.
inTestSession :: IO a -> IO a
inTestSession = inTestSessionUnder unrestrictedPolicy

-- | 'inTestSession' under a policy, which the session's arena is set up
-- under when no session holds it already.
inTestSessionUnder :: EvalPolicy -> IO a -> IO a
inTestSessionUnder policy action = do
  storeDir <- evalNixIOStoreDir
  withEvalSession (SessionSettings policy (pure []) Nothing Map.empty storeDir testBaseDir RegionsCollect (ReadOnlySession (localQueries storeDir) unexpectedOps) testLogger) (const action)

-- ---------------------------------------------------------------------------
-- Tests: store-path name validation at write sinks
-- ---------------------------------------------------------------------------

-- | Entry names upstream's restore writes on POSIX as it finds them and
-- Windows cannot hold, each as compared against @nix-store --restore@
-- 2.33.2: device stems (one with a superscript digit), trailing dots and
-- spaces, colons (perl's man pages carry them), a backslash, the
-- punctuation Win32 reserves, a control character, and links pointing
-- at such names.
posixOnlyEntries :: [(BS.ByteString, NAR.NarEntry)]
posixOnlyEntries =
  [ ("COM1", NAR.NarRegular False "com1"),
    ("ExtUtils::MakeMaker.3", NAR.NarRegular False "man"),
    ("LPT\xC2\xB9.txt", NAR.NarRegular False "lpt"),
    ("NUL", NAR.NarRegular False "nul"),
    ("a:b", NAR.NarRegular False "colon"),
    ("a\\b", NAR.NarRegular False "backslash"),
    ("aux.c", NAR.NarRegular False "aux"),
    ("con.h", NAR.NarRegular False "con"),
    ("ctl\x01", NAR.NarRegular False "control"),
    ("dir.", NAR.NarDirectory [("prn", NAR.NarRegular True "prn")]),
    ("link-aux", NAR.NarSymlink "aux.c"),
    ("link-colon", NAR.NarSymlink "a:b"),
    ("link-dot", NAR.NarSymlink "x."),
    ("q\"*?<>|", NAR.NarRegular False "reserved"),
    ("x.", NAR.NarRegular False "dot"),
    ("y ", NAR.NarRegular False "space")
  ]

-- ---------------------------------------------------------------------------
-- Bytecode tags: what the compiler writes decodes back, and nothing else does
-- ---------------------------------------------------------------------------

-- | A lambda's formals decoded from the bytecode ('decodeBcFormals'),
-- failing on a default kind the compiler never writes.
decodeFormals :: Word8 -> Word32 -> IO (Maybe EvalFormals)
decodeFormals = decodeBcFormals (\kind -> ioError (userError ("a formal's default has kind " <> show kind)))

-- | The bindings of a compiled set or let, their names counted.
compiledBindings :: Word32 -> IO BcBindings
compiledBindings idx = do
  (count, dataOff) <- cbcCountedPayload idx =<< cbcArg1 idx
  decodeBcBindings count dataOff

-- ---------------------------------------------------------------------------
-- Tests: substituter signature verification (the --trusted-key trust gate)
-- ---------------------------------------------------------------------------

-- | Deterministic Ed25519 test keys: a nix secret key file is
-- seed(32) + public(32), and both signing and public-key derivation use
-- only the seed, so the public half can be zeros here.  Both keys carry
-- the SAME name so the wrong-key test exercises the cryptographic
-- verification, not just the name comparison.
sigTestKeyText, sigTestWrongKeyText :: Text
sigTestKeyText = "test-key-1:" <> B64.encode (BS.pack ([1 .. 32] ++ replicate 32 0))
sigTestWrongKeyText = "test-key-1:" <> B64.encode (BS.pack ([101 .. 132] ++ replicate 32 0))

-- | The key 'sigTestKeyText' signs with as a key file holds it, and as
-- upstream reads one: its seed, then the public key of that seed, which
-- upstream reads off as the key's public key, where 'sigTestKeyText'
-- has zeros.
sigTestSecretKeyFile :: Either String BS.ByteString
sigTestSecretKeyFile = do
  secretKey <- Signing.parseSecretKey sigTestKeyText
  publicKey <- Signing.toPublicKey secretKey
  pure (TE.encodeUtf8 (Signing.skName secretKey <> ":" <> B64.encode (BS.take Key.ed25519SeedBytes (Signing.skBytes secretKey) <> Signing.pkBytes publicKey)) <> "\n")

-- | The narinfo of a path whose NAR is these bytes, served uncompressed
-- at this URL and naming these references, signed by 'sigTestKeyText',
-- with the public key that verifies it.  Left on any setup failure.
signedTestNarInfo :: StorePath -> [StorePath] -> Text -> BS.ByteString -> Either String (Text, Text)
signedTestNarInfo path references url nar = do
  secretKey <- Signing.parseSecretKey sigTestKeyText
  publicKey <- Signing.toPublicKey secretKey
  sig <- Signing.sign secretKey unsigned
  pure (Signing.renderPublicKey publicKey, NarInfo.renderNarInfo unsigned {NarInfo.niSigs = [sig]})
  where
    unsigned =
      NarInfo.NarInfo
        { NarInfo.niStorePath = storePathToText defaultStoreDir path,
          NarInfo.niUrl = url,
          NarInfo.niCompression = "none",
          NarInfo.niFileHash = Nothing,
          NarInfo.niFileSize = Nothing,
          NarInfo.niNarHash = CHash.formatNixHash (CHash.hashBytes nar),
          NarInfo.niNarSize = fromIntegral (BS.length nar),
          NarInfo.niReferences = map storePathBasename references,
          NarInfo.niDeriver = Nothing,
          NarInfo.niSigs = [],
          NarInfo.niCA = Nothing
        }

-- ---------------------------------------------------------------------------
-- Tests: resolver static globals stay in sync with the root env
-- ---------------------------------------------------------------------------

-- | The names upstream 2.24.9's base environment binds with default
-- settings, recorded from its source: every @addConstant@ and @addPrimOp@
-- in @createBaseEnv@ (src/libexpr/primops.cc) and every @RegisterPrimOp@
-- in libexpr and libflake not gated on an experimental feature, under the
-- name it registers, and the three flake builtins @__getFlake@,
-- @__parseFlakeRef@ and @__flakeRefToString@, which 2.36.0's @nix@ adds to
-- every evaluator whatever the features (src/libflake/settings.cc).
-- @__importNative@ and @__exec@ need
-- @allow-unsafe-native-code-during-evaluation@ and are not here.
upstreamBaseEnvNames :: Set.Set Text
upstreamBaseEnvNames =
  Set.fromList
    [ "__add",
      "__addDrvOutputDependencies",
      "__addErrorContext",
      "__all",
      "__any",
      "__appendContext",
      "__attrNames",
      "__attrValues",
      "__bitAnd",
      "__bitOr",
      "__bitXor",
      "__catAttrs",
      "__ceil",
      "__compareVersions",
      "__concatLists",
      "__concatMap",
      "__concatStringsSep",
      "__convertHash",
      "__currentSystem",
      "__currentTime",
      "__deepSeq",
      "__div",
      "__elem",
      "__elemAt",
      "__fetchurl",
      "__filter",
      "__filterSource",
      "__findFile",
      "__flakeRefToString",
      "__floor",
      "__foldl'",
      "__fromJSON",
      "__functionArgs",
      "__genList",
      "__genericClosure",
      "__getAttr",
      "__getContext",
      "__getEnv",
      "__getFlake",
      "__groupBy",
      "__hasAttr",
      "__hasContext",
      "__hashFile",
      "__hashString",
      "__head",
      "__intersectAttrs",
      "__isAttrs",
      "__isBool",
      "__isFloat",
      "__isFunction",
      "__isInt",
      "__isList",
      "__isPath",
      "__isString",
      "__langVersion",
      "__length",
      "__lessThan",
      "__listToAttrs",
      "__mapAttrs",
      "__match",
      "__mul",
      "__nixPath",
      "__nixVersion",
      "__parseDrvName",
      "__parseFlakeRef",
      "__partition",
      "__path",
      "__pathExists",
      "__readDir",
      "__readFile",
      "__readFileType",
      "__replaceStrings",
      "__seq",
      "__sort",
      "__split",
      "__splitVersion",
      "__storeDir",
      "__storePath",
      "__stringLength",
      "__sub",
      "__substring",
      "__tail",
      "__toFile",
      "__toJSON",
      "__toPath",
      "__toXML",
      "__trace",
      "__traceVerbose",
      "__tryEval",
      "__typeOf",
      "__unsafeDiscardOutputDependency",
      "__unsafeDiscardStringContext",
      "__unsafeGetAttrPos",
      "__warn",
      "__zipAttrsWith",
      "abort",
      "baseNameOf",
      "break",
      "builtins",
      "derivation",
      "derivationStrict",
      "dirOf",
      "false",
      "fetchGit",
      "fetchMercurial",
      "fetchTarball",
      "fromTOML",
      "import",
      "isNull",
      "map",
      "null",
      "placeholder",
      "removeAttrs",
      "scopedImport",
      "throw",
      "toString",
      "true"
    ]

-- ---------------------------------------------------------------------------
-- Tests: evaluation policy - restricted and pure modes
-- ---------------------------------------------------------------------------

-- | The policies under test.
restrictedPolicy, purePolicy :: EvalPolicy
restrictedPolicy = unrestrictedPolicy {epRestrictEval = True}
purePolicy = unrestrictedPolicy {epPureEval = True}

-- | Parse and evaluate in 'PureEval' with the given policy's builtins
-- table, for the constants the table itself decides.
evalNixWith :: EvalPolicy -> Text -> Either Text NixValue
evalNixWith policy source = case parseResult (parseNixWithScope PosixHost (startupNames policy) (rootScopeNames policy) testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left err -> Left (sourceFailure err)
  Right parsed -> runPureEval (evalParsed (builtinEnv policy 0 []) parsed)

-- | Run an action with a variable set (to an empty value too, which
-- 'setEnv' would unset), restoring what the variable held afterwards.
withEnvVar :: String -> String -> IO a -> IO a
withEnvVar name value action =
  bracket (lookupEnv name) restore (const (Blank.setEnv name value True >> action))
  where
    restore = maybe (unsetEnv name) (\saved -> Blank.setEnv name saved True)

-- ---------------------------------------------------------------------------
-- Logging
-- ---------------------------------------------------------------------------

-- | The logger the suite's stores, builds and evaluations report to:
-- each message and each build line on stderr, as the command line
-- writes them, with every escape sequence dropped from a build line.
testLogger :: Logger
testLogger = handleLogger DropEscapes stderr

-- | 'plainLogger' for a test whose messages are text: each message
-- reaches the sink as the text its bytes are, any that is not UTF-8
-- replaced.
textLogger :: (Level -> Text -> IO ()) -> (BS.ByteString -> IO ()) -> Logger
textLogger message = plainLogger (\level -> message level . TE.decodeUtf8Lenient)

-- | A build and every line it logged, raw and in order, the store's other
-- reports going where they went.
buildRecording :: BuildConfig -> Store -> Derivation -> IO (BuildResult, [BS.ByteString])
buildRecording config store drv = do
  recorded <- newIORef []
  let record line = atomicModifyIORef' recorded (\earlier -> (line : earlier, ()))
  result <- buildDerivation config store {stLogger = plainLogger (logAt (stLogger store)) record} drv testDrvPath
  logged <- readIORef recorded
  pure (result, reverse logged)

-- | A failed build whose report is text, which the suite's reports are
-- unless a test makes a builder write bytes that are not UTF-8.
failedText :: Text -> Int -> BuildResult
failedText message = BuildFailure (TE.encodeUtf8 message)

-- ---------------------------------------------------------------------------
-- Generators shared by the daemon and store tests
-- ---------------------------------------------------------------------------

-- | A signature: a key name of letters, dashes, dots and digits, and
-- bytes that are not empty.
genSignature :: QC.Gen Proto.Signature
genSignature = QC.suchThatMap ((,) <$> keyName <*> (BS.pack <$> QC.resize 70 (QC.listOf1 QC.arbitrary))) (uncurry Proto.signatureFromParts)
  where
    keyName = BS8.pack <$> QC.listOf1 (QC.elements (['a' .. 'z'] ++ "-.0"))

-- | A few signatures, possibly none.
genSignatures :: QC.Gen (Set.Set Proto.Signature)
genSignatures = Set.fromList <$> QC.resize 3 (QC.listOf genSignature)

-- | A content address under each method and algorithm upstream's has.
genContentAddress :: QC.Gen Proto.ContentAddress
genContentAddress = do
  method <- QC.elements [Proto.TextMethod, Proto.FixedMethod FlatIngestion, Proto.FixedMethod NarIngestion]
  algo <- QC.elements ["md5", "sha1", "sha256", "sha512"]
  QC.suchThatMap (BS.pack <$> QC.vectorOf (fromMaybe 0 (hashAlgoBytes algo)) QC.arbitrary) (Proto.contentAddressFromParts method algo)
