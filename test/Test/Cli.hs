{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Tests of the command line and the configuration it reads.
module Test.Cli
  ( testProfileCLI,
    testE2E,
    testExecWrapperCLI,
    testUncaughtIOFailureCLI,
    testClosedStdoutCLI,
    testStoreAddCLI,
    testKeyCLI,
    testEvalOutputCLI,
    testSourceLineEndingsCLI,
    testImportFromDerivationCLI,
    testEnsurePathCLI,
    testCheckCLI,
    testBuildDryRunCLI,
    testDevelopTemporaryDirectoryCLI,
    testDevelopCLI,
    testPrintDevEnvCleanupCLI,
    testBuildUmaskCLI,
    testNamesInPlainLocaleCLI,
    testBuildFileLimitCLI,
    testTerminationCLI,
    testSandboxSessionsCLI,
    testBuildCoresCLI,
    testTargetArgsCLI,
    testOutLinkCLI,
    testStoreOptimiseCLI,
    testInstantiateCLI,
    testTrustCLI,
    testDerivationShowCLI,
    testSubstituterListingsCLI,
    cliJsonPath,
    writeCliJsonFlag,
    testCliReference,
    testConsoleCodePage,
    testNixConfig,
    testEvalPolicyCLI,
    testCorepkgsCLI,
    testSearchPathFetchCLI,
    testFetchRetryCLI,
    testDownloadCacheCLI,
    testResultPrinterCLI,
    testConfigBytesCLI,
    testNixConfigHomeCLI,
    testStoreChoiceCLI,
    testBuildTimeoutsCLI,
  )
where

import qualified Codec.Archive.Tar as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Exception (IOException, bracket, bracket_, displayException, finally, try)
import Control.Monad (filterM, foldM, forM, forM_, unless, void, when)
import Control.Monad.State.Strict (State, modify', runState)
import DaemonLink (builtExecutable, daemonAddress, isolatedStoreEnvironment, noCachesConfig, withEmptyHome)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, toList, traverse_)
import Data.Functor.Identity (Identity (..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (findIndex, inits, intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Traversable (for)
import Data.Word (Word32)
import Foreign.C.Types (CULong)
import GHC.IO.Exception (IOException (ioe_description))
import HttpFixture (FixtureRequest (..), Reply (..), cacheInfoRequest, httpResponse, httpResponseWith, withBinaryCache, withHttpServer, withKeepAliveDirectoryServer, withOpenedBinaryCache, withRequestServer)
import Nix.Builder (BuildResult (..))
import qualified Nix.Builder.Cores as Cores
import Nix.CacheDirectory (directoryUrl)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Console (CodePage (..), OutputTarget (..), codePageToRestore, utf8CodePage)
import Nix.Cli.Flake (FlakeCommand (..))
import Nix.Cli.Missing (missingLines)
import qualified Nix.Cli.Reference as Ref
import qualified Nix.Cli.Self.Plan as Plan
import Nix.Config (NixConfig (..))
import qualified Nix.Config as Config
import Nix.Daemon.Dial (AddressPresence (..), addressPresence)
import qualified Nix.Daemon.Ops as Ops
import qualified Nix.Daemon.Protocol as Proto
import Nix.Daemon.Service (stopWaitSeconds)
import Nix.Derivation (Platform (..), currentPlatform, platformToText)
import Nix.Develop.Environment (BuildEnvironment (..), Variable (..), parseBuildEnvironment)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.Print (XmlLocations (..))
import Nix.Expr.Print (stringOrigin)
import Nix.Expr.Types (SourceOrigin (..), SrcPos (..))
import Nix.Hash (FileIngestionMethod (..), makeFixedOutputPath, makeTextPath, sha256Digest)
import qualified Nix.Hash as Hash
import Nix.Host (Host (..), currentHost)
import Nix.HostPath (asciiPath, hostPathFromBytes)
import Nix.Json (Json (..), parseJson, renderIndentedJson)
import Nix.Key (ed25519SeedBytes)
import Nix.Parser (ParseWarning (..), renderParseWarning)
import qualified Nix.Process as Process
import qualified Nix.Profile.Generation as Gen
import Nix.Realise (BuildFault (..), MissingPaths (..), faultStatus)
import Nix.Store (Store (..), addToStore, canonicalStoreDir, canonicalizeMetadata, closeStore, gcRootsDir, isValid, openStore, pathLockFilePath, prepareLockDirectory)
import Nix.Store.Access (ConfigPlace (..))
import Nix.Store.DB (queryAllValidPaths)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Import (SourceMethod (..))
import Nix.Store.Metadata (executablePermissions, readOnlyPermissions)
import Nix.Store.Optimise (fileNames)
import Nix.Store.Path (StoreDir (..), StorePath, defaultStoreDir, parseStorePathBaseName, storePathBasename, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Size (renderSize)
import qualified NovaCache.Base64 as B64
import qualified NovaCache.NAR as NAR
import qualified NovaCache.Signing as Signing
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory)
import qualified System.Directory as Dir
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (searchPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (IOMode (ReadMode, WriteMode), hClose, hSetBinaryMode, withBinaryFile)
import System.IO.Error (ioeGetErrorString)
import qualified System.Info as SI
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Builder (startWaitMicros, waitUntil, waitUntilWithin)
import Test.DaemonStore (plantPath, rootPath, withRefusingDaemon)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, assertLeft, assertRight, bytesText, canonicalAs, envSpelling, evalAndBuild, evalNixIOStore, exitedReason, fetchedStorePath, fileUrlAt, fileUrlOf, fixtureGit, forceRemoveIfExists, genJson, hostToolsAttrs, makeGitFixture, nixQuotedPath, profileFixture, quickCheckPasses, runTest, runTestM, selfHoldingDerivation, selfHoldingPrinted, selfHoldingPrintedStrict, servedNar, servedPaths, signedTestNarInfo, symlinksAvailable, tarDir, tarFile, testLogger, throwawayKey, trustPe, urlPathOf, whileUnreadable, withDerivationFixtures, withTestShell)
import qualified Test.QuickCheck as QC
import Test.SearchPath (hostEntries)
import Text.Read (readMaybe)
import UserResources (InterruptSignal (..), interruptProcess)

-- ---------------------------------------------------------------------------
-- Tests: profiles
-- ---------------------------------------------------------------------------

-- | The profile commands through the real CLI, in an environment whose
-- every home, state and configuration directory is under the test's own
-- root, which the test checks before it runs anything: adding puts a
-- program under ~/.nix-profile/bin, listing prints upstream's lines and
-- JSON, each generation is a root the collector keeps, removing takes the
-- program off, and a profile of another store or a store upstream Nix
-- manages is refused; a rollback brings back an earlier generation, the
-- history prints upstream's lines, and wiping it deletes old generations,
-- whose roots the next collection drops along with what only they kept.
testProfileCLI :: IO [Bool]
testProfileCLI = withTestShell $ \shell -> do
  putStrLn "cli/profile"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-profile"
  ambient <- isolatedStoreEnvironment root
  if not canLink
    then [] <$ putStrLn "  SKIP  a profile's links need symlink privilege (Windows needs Developer Mode or elevation)"
    else bracket_ (forceRemoveIfExists root >> mapM_ (createDirectoryIfMissing True . (root </>)) ["work", "home", "home-xdg", "home-state-link", "real", "hist"]) (forceRemoveIfExists root) $ do
      -- Run by its path, so the isolated environment reaches only it.
      exe <- builtExecutable
      let locations homeDir stateVars extra =
            [ ("HOME", homeDir),
              ("USERPROFILE", homeDir),
              ("ZDOTDIR", homeDir),
              ("LOCALAPPDATA", root </> "local-app-data"),
              ("XDG_DATA_HOME", root </> "xdg-data"),
              ("XDG_CONFIG_HOME", root </> "xdg-config"),
              ("XDG_CONFIG_DIRS", root </> "xdg-dirs"),
              ("NIX_CONF_DIR", root </> "system")
            ]
              ++ stateVars
              ++ extra
          -- The variables that decide whether stdout is styled, which no
          -- run inherits.
          colourVariables = ["NO_COLOR", "NOCOLOR", "CLICOLOR_FORCE", "FORCE_COLOR"]
          isolated given config =
            ("NIX_CONFIG", noCachesConfig <> config)
              : given
              ++ filter (\(key, _) -> key `notElem` ("NIX_CONFIG" : "NIX_USER_CONF_FILES" : "NIX_CONFIG_HOME" : "NIX_PATH" : "NIX_STATE_HOME" : "XDG_STATE_HOME" : colourVariables ++ map fst given)) ambient
          -- A run's process, given variables that name no location beside
          -- the locations.
          processIn settings given config args = (Proc.proc exe args) {Proc.env = Just (isolated (settings ++ given) config), Proc.cwd = Just (root </> "work")}
          refusedRun = "the test refused to run: a location is outside " <> root
          home = root </> "home"
          state = [("NIX_STATE_HOME", root </> "state")]
          vars = locations home state []
          onWindows = SI.os == "mingw32"
          -- Each run is refused, without starting the binary, unless every
          -- location it is given, and the state directory, profiles and
          -- links the binary computes from them on this host, are under the
          -- root.  On Windows a state directory NIX_STATE_HOME does not name
          -- is the Local AppData folder, which no variable moves.
          runIn = runWith []
          -- A run with variables that name no location beside the
          -- locations it is given.
          runWith settings given config args = do
            inside <- locationsUnder given
            if inside
              then Proc.readCreateProcessWithExitCode (processIn settings given config args) ""
              else pure (ExitFailure 1, "", refusedRun)
          -- A run in the default locations whose stdout is read as bytes,
          -- since a profile's history is not ASCII, with variables beside
          -- them.  stderr is read once stdout ends, which a run that writes
          -- little there allows.
          bytesIn settings args = do
            inside <- locationsUnder vars
            if inside
              then Proc.withCreateProcess ((processIn settings vars "" args) {Proc.std_out = Proc.CreatePipe, Proc.std_err = Proc.CreatePipe}) $ \_ out err process -> do
                printed <- maybe (pure BS.empty) BS.hGetContents out
                complaint <- maybe (pure BS.empty) BS.hGetContents err
                code <- Proc.waitForProcess process
                pure (code, printed, complaint)
              else pure (ExitFailure 1, BS.empty, BS8.pack refusedRun)
          locationsUnder given = do
            rootOsPath <- OP.encodeFS root
            stateHome <- case (lookup "NIX_STATE_HOME" given, onWindows) of
              (Just dir, _) -> Just . Gen.NixStateHome <$> OP.encodeFS dir
              (Nothing, True) -> pure Nothing
              (Nothing, False) -> Just . Gen.XdgStateHome <$> traverse OP.encodeFS (lookup "XDG_STATE_HOME" given)
            homeDir <- traverse OP.encodeFS (lookup (if onWindows then "USERPROFILE" else "HOME") given)
            let under path = OP.splitDirectories rootOsPath `isPrefixOf` OP.splitDirectories path
                computed = case (stateHome, homeDir) of
                  (Just stateFrom, Just homeFrom) ->
                    let env = Gen.ProfileEnvironment stateFrom homeFrom
                     in all under [Gen.stateDirectory env, Gen.profilesDirectory env, Gen.profileLinkPath Gen.HomeProfileLink env, Gen.profileLinkPath Gen.StateProfileLink env]
                  _ -> False
            pure (all ((root `isPrefixOf`) . snd) given && computed)
          nn = runIn vars ""
          outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
          succeeded run@(code, _, _) check = if code == ExitSuccess then check else Fail (outcome run)
          stderrLines (_, _, err) = lines (filter (/= '\r') err)
          profiles = root </> "state" </> "profiles"
          helloPath = home </> ".nix-profile" </> "bin" </> "hello"
          worldPath = home </> ".nix-profile" </> "bin" </> "world"
          hello = profileFixture 'a' "hello-1.0"
          world = profileFixture 'b' "world-2.0"
          other = profileFixture 'c' "other-1.0"
          script message = "#!/bin/sh\necho " <> message <> "\n"
          stage name = root </> "stage" </> name
          writeStaged path bytes = createDirectoryIfMissing True (takeDirectory path) *> BS.writeFile path bytes
          -- A read that fails is the test's to report, not the suite's.
          readIfThere path = either (\(_ :: IOException) -> Nothing) Just <$> try (BS.readFile path)
          linkIfThere path = either (\(_ :: IOException) -> Nothing) Just <$> try (Dir.getSymbolicLinkTarget path)
          twoOutputs =
            "derivation { name = \"two-1.0\"; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; outputs = [ \"out\" \"dev\" ]; args = [ \"-c\" \"echo out > $out; echo dev > $dev\" ]; }"
      do
        -- The store is under a linked directory, so the tree names a
        -- directory it expands at a spelling other than the store's.
        Dir.createDirectoryLink (root </> "real") (root </> "via")
        store <- openStore testLogger (StoreDir (root </> "via" </> "store"))
        let storeDir = stDir store
            storeArg = unStoreDir storeDir
            inStore = storePathToFilePath storeDir
            canonical = storePathToText defaultStoreDir
        writeStaged (stage "hello" </> "bin" </> "hello") (script "hello from the profile")
        writeStaged (stage "world" </> "bin" </> "world") (script "world")
        writeStaged (stage "other" </> "bin" </> "hello") (script "the other hello")
        forM_ [stage "hello" </> "bin" </> "hello", stage "world" </> "bin" </> "world", stage "other" </> "bin" </> "hello"] ExecBit.markExecutable
        mapM_ (\(name, path) -> addToStore store (stage name) path Nothing []) [("hello", hello), ("world", world), ("other", other)]
        closeStore store
        listedEmpty <- nn ["profile", "list", "--store", storeArg]
        emptyLink <- linkIfThere (home </> ".nix-profile")
        addedByFile <- nn ["profile", "add", "--store", storeArg, "--file", inStore hello]
        addHello <- nn ["profile", "add", "--store", storeArg, inStore hello]
        helloContent <- readIfThere helloPath
        ran <-
          if SI.os == "mingw32"
            then pure Nothing
            else Just <$> Proc.readProcessWithExitCode (T.unpack shell) [helloPath] ""
        listedText <- nn ["profile", "list", "--store", storeArg]
        listedStyled <- runWith [("FORCE_COLOR", "1")] vars "" ["profile", "list", "--store", storeArg]
        listedUnstyled <- runWith [("CLICOLOR_FORCE", ""), ("NOCOLOR", "")] vars "" ["profile", "list", "--store", storeArg]
        listedJson <- nn ["profile", "list", "--json", "--store", storeArg]
        prettyJson <- nn ["profile", "list", "--json", "--pretty", "--store", storeArg]
        compactJson <- nn ["profile", "list", "--pretty", "--json", "--no-pretty", "--store", storeArg]
        conflicting <- nn ["profile", "add", "--store", storeArg, inStore other]
        prioritised <- nn ["profile", "add", "--priority", "4", "--store", storeArg, inStore other]
        otherContent <- readIfThere helloPath
        addWorld <- nn ["profile", "add", "--store", storeArg, inStore world]
        roots <- nn ["store", "gc", "--print-roots", "--store", storeArg]
        removed <- nn ["profile", "remove", "--store", storeArg, "hello", "other"]
        helloAfter <- Dir.doesPathExist helloPath
        worldAfter <- Dir.doesPathExist worldPath
        collected <- nn ["store", "gc", "--store", storeArg]
        generationsKept <- traverse (\n -> Dir.doesPathExist (profiles </> ("profile-" <> show (n :: Int) <> "-link") </> "manifest.json")) [1, 2, 3, 4]
        helloKept <- Dir.doesPathExist (inStore hello)
        index <- nn ["profile", "remove", "--store", storeArg, "3"]
        nothingSelected <- nn ["profile", "remove", "--store", storeArg]
        built <- nn ["profile", "add", "--store", storeArg, "--expr", T.unpack twoOutputs]
        toInstall <- nn ["profile", "add", "--store", storeArg, "--expr", "(" <> T.unpack twoOutputs <> ") // { meta.outputsToInstall = [ \"dev\" ]; }"]
        specified <- nn ["profile", "add", "--store", storeArg, "--expr", "(" <> T.unpack twoOutputs <> ").dev // { outputSpecified = true; }"]
        builtJson <- nn ["profile", "list", "--json", "--store", storeArg]
        refusedOther <- nn ["profile", "add", "--store", root </> "other-store", "--expr", T.unpack twoOutputs]
        otherStoreMade <- Dir.doesPathExist (root </> "other-store" </> ".nova-nix")
        listedOther <- nn ["profile", "list", "--store", root </> "other-store"]
        createDirectoryIfMissing True (root </> "up" </> "nix" </> "store")
        writeStaged (root </> "up" </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite") ""
        upstream <- nn ["profile", "add", "--store", root </> "up" </> "nix" </> "store", inStore hello]
        xdgCases <-
          if onWindows
            then [] <$ putStrLn "  SKIP  XDG_STATE_HOME: Windows reads the Local AppData folder in its place"
            else do
              xdgListed <- runIn (locations (root </> "home-xdg") [("XDG_STATE_HOME", root </> "xdg-state")] []) "" ["profile", "list", "--store", storeArg]
              xdgLink <- linkIfThere (root </> "home-xdg" </> ".nix-profile")
              sequence
                [ runTest "with NIX_STATE_HOME unset, profiles are in XDG_STATE_HOME's nix" $
                    succeeded xdgListed (assertEqual "link" (Just (root </> "xdg-state" </> "nix" </> "profiles" </> "profile")) xdgLink)
                ]
        stateLinked <- runIn (locations (root </> "home-state-link") [("NIX_STATE_HOME", root </> "state-link")] []) "use-xdg-base-directories = true\n" ["profile", "list", "--store", storeArg]
        stateLink <- linkIfThere (root </> "state-link" </> "profile")
        homeLinkMade <- Dir.doesPathExist (root </> "home-state-link" </> ".nix-profile")
        -- A profile --profile names, for rollbacks and the history, with
        -- packages of its own, added after the collection above, which took
        -- what no root kept then.
        let historyProfile = root </> "hist" </> "profile"
            alpha = profileFixture 'd' "alpha-1.0"
            beta = profileFixture 'f' "beta-2.0"
            onHistory args = nn (["profile"] ++ args ++ ["--store", storeArg, "--profile", historyProfile])
            historyLink n = historyProfile <> "-" <> show (n :: Int) <> "-link"
            historyLinks = traverse (fmap isJust . linkIfThere . historyLink) [1, 2, 3, 4]
            historyArgs = ["profile", "history", "--store", storeArg, "--profile", historyProfile]
            utcDay = T.pack . formatTime defaultTimeLocale "%Y-%m-%d" <$> getCurrentTime
            defaultProfileState = (,) . sort <$> Dir.listDirectory profiles <*> linkIfThere (profiles </> "profile")
        writeStaged (stage "alpha" </> "bin" </> "alpha") (script "alpha")
        writeStaged (stage "beta" </> "bin" </> "beta") (script "beta")
        historyStore <- openStore testLogger storeDir
        mapM_ (\(name, path) -> addToStore historyStore (stage name) path Nothing []) [("alpha", alpha), ("beta", beta)]
        closeStore historyStore
        dayBefore <- utcDay
        historyMade <- traverse onHistory [["add", inStore alpha], ["add", inStore beta], ["remove", "alpha"]]
        rolledBack <- onHistory ["rollback"]
        rolledLink <- linkIfThere historyProfile
        alphaBack <- Dir.doesPathExist (historyProfile </> "bin" </> "alpha")
        rolledTo <- onHistory ["rollback", "--to", "3"]
        toLink <- linkIfThere historyProfile
        alphaOff <- Dir.doesPathExist (historyProfile </> "bin" </> "alpha")
        dryRolled <- onHistory ["rollback", "--dry-run"]
        dryLink <- linkIfThere historyProfile
        missingVersion <- onHistory ["rollback", "--to", "9"]
        badUnit <- onHistory ["rollback", "--to", "5x", "--to", "2"]
        toOldest <- onHistory ["rollback", "--to", "1"]
        noOlder <- onHistory ["rollback"]
        backToSecond <- onHistory ["rollback", "--to", "2"]
        afterRollback <- onHistory ["remove", "beta"]
        fourthLink <- linkIfThere historyProfile
        wipeDry <- onHistory ["wipe-history", "--dry-run"]
        wipeRecent <- onHistory ["wipe-history", "--older-than", "1d"]
        linksKept <- historyLinks
        wipeUnsuffixed <- onHistory ["wipe-history", "--older-than", "14"]
        wipeZero <- onHistory ["wipe-history", "--older-than", "0d"]
        defaultBefore <- defaultProfileState
        wipeForeign <- nn ["profile", "wipe-history", "--store", root </> "other-store"]
        rollbackForeign <- nn ["profile", "rollback", "--store", root </> "other-store"]
        defaultAfter <- defaultProfileState
        -- The first two generations' links take a store path's time, a
        -- second past the epoch, long before any cutoff.  The other two keep
        -- the time they were made, where the paths they lead to have a store
        -- path's time too, so a date of theirs is their link's own.
        mapM_ (canonicalizeMetadata . historyLink) [1, 2]
        printedHistory <- bytesIn [] historyArgs
        colouredHistory <- bytesIn [("FORCE_COLOR", "1")] historyArgs
        -- NO_COLOR counts as set whatever its value, as upstream reads it:
        -- given one, and given none, which reads as set on Windows too.
        uncolouredHistory <- bytesIn [("FORCE_COLOR", "1"), ("NO_COLOR", "1")] historyArgs
        blankNoColourHistory <- bytesIn [("FORCE_COLOR", "1"), ("NO_COLOR", "")] historyArgs
        wipeOld <- onHistory ["wipe-history", "--older-than", "5d"]
        oldLinks <- historyLinks
        wipeAll <- onHistory ["wipe-history"]
        allLinks <- historyLinks
        swept <- nn ["store", "gc", "--store", storeArg]
        betaSwept <- not <$> Dir.doesPathExist (inStore beta)
        alphaKept <- Dir.doesPathExist (inStore alpha)
        -- A profile of each older version as the release that made it left
        -- one, its first generation's manifest naming neither of the two
        -- packages a flake made: listed, with one of them taken off and
        -- another package added, and rolled back to where it began.
        let gamma = profileFixture 'g' "gamma-1.0"
            delta = profileFixture 'h' "delta-1.0"
            fromFlake urlKey original locked attribute path =
              "{\"active\":true,\"attrPath\":\"packages.x86_64-linux." <> attribute <> "\",\"original" <> urlKey <> "\":\"" <> original <> "\",\"outputs\":null,\"priority\":5,\"storePaths\":[\"" <> canonical path <> "\"],\"" <> T.toLower urlKey <> "\":\"" <> locked <> "\"}"
            deltaTool urlKey = fromFlake urlKey "github:o/tool" "github:o/tool/0123456789abcdef0123456789abcdef01234567" "default" delta
            olderManifest version urlKey =
              "{\"elements\":[" <> fromFlake urlKey "flake:nixpkgs" "github:o/r" "gamma" gamma <> "," <> deltaTool urlKey <> "],\"version\":" <> T.pack (show (version :: Int)) <> "}"
            olderGenerations = [(profileFixture 'i' "profile", olderManifest 1 "Uri"), (profileFixture 'j' "profile", olderManifest 2 "Url")]
        writeStaged (stage "gamma" </> "bin" </> "gamma") (script "gamma")
        writeStaged (stage "delta" </> "bin" </> "delta") (script "delta")
        forM_ olderGenerations $ \(generation, manifest) -> writeStaged (stage (T.unpack (spHash generation)) </> "manifest.json") (TE.encodeUtf8 manifest)
        olderStore <- openStore testLogger storeDir
        mapM_ (\(name, path) -> addToStore olderStore (stage name) path Nothing []) [("gamma", gamma), ("delta", delta)]
        forM_ olderGenerations $ \(generation, _) -> addToStore olderStore (stage (T.unpack (spHash generation))) generation Nothing [gamma, delta]
        closeStore olderStore
        older <- forM olderGenerations $ \(generation, _) -> do
          let profile = root </> T.unpack (spHash generation)
              firstLink = takeFileName profile <> "-1-link"
              locating args = ["profile"] ++ args ++ ["--store", storeArg, "--profile", profile]
              onOlder = nn . locating
          Dir.createDirectoryLink (inStore generation) (root </> firstLink)
          Dir.createDirectoryLink firstLink profile
          listed <- onOlder ["list", "--json"]
          removedGamma <- onOlder ["remove", "gamma"]
          addedWorld <- onOlder ["add", inStore world]
          written <- readIfThere (profile </> "manifest.json")
          programs <- traverse (\name -> Dir.doesPathExist (profile </> "bin" </> name)) ["gamma", "delta", "world"]
          history <- bytesIn [] (locating ["history"])
          back <- onOlder ["rollback", "--to", "1"]
          backLink <- linkIfThere profile
          listedBack <- onOlder ["list", "--json"]
          pure ((listed, removedGamma, addedWorld, written, programs), (history, back, backLink == Just firstLink, listedBack))
        dayAfter <- utcDay
        let jsonOf paths = "{\"elements\":{" <> T.intercalate "," paths <> "},\"version\":3}"
            elementJson name priority paths = "\"" <> name <> "\":{\"active\":true,\"priority\":" <> T.pack (show (priority :: Int)) <> ",\"storePaths\":[" <> T.intercalate "," ["\"" <> path <> "\"" | path <- paths] <> "]}"
            builtPaths = case builtJson of
              (ExitSuccess, out, _) -> either (const []) pathsOf (parseJson (T.strip (T.pack out)))
              _ -> []
            pathsOf json = case json of
              JsonObject top | Just (JsonObject elements) <- Map.lookup "elements" top -> [(name, [p | JsonString p <- paths]) | (name, JsonObject element) <- Map.toList elements, Just (JsonArray paths) <- [Map.lookup "storePaths" element]]
              _ -> []
            outputOf name = filter (T.isSuffixOf ("-two-1.0" <> name))
            ranWell (code, _, _) = code == ExitSuccess
            exitOf (code, _, _) = code
            -- A version line names the day its generation was made, which
            -- for a generation this run made is the day it began or ended.
            undated line = foldr (\day -> T.replace ("(" <> day <> ")") "(DAY)") line [dayBefore, dayAfter]
            historyIs (code, printed, complaint) expected = case (code, TE.decodeUtf8' (BS8.filter (/= '\r') printed)) of
              (ExitSuccess, Right text) -> assertEqual "lines" expected (map undated (T.lines text))
              _ -> Fail ("exit " <> T.pack (show code) <> "; stdout=" <> T.pack (show printed) <> "; stderr=" <> T.pack (show complaint))
            historyLines = versionLines ("", "")
            colouredLines = versionLines ("\ESC[1m", "\ESC[32;1m")
            versionLines (bold, green) =
              [ "Version " <> bold <> "1" <> reset bold <> " (1970-01-01):",
                "  alpha: \x2205 -> 1.0",
                "",
                "Version " <> bold <> "2" <> reset bold <> " (1970-01-01) <- 1:",
                "  beta: \x2205 -> 2.0",
                "",
                "Version " <> bold <> "3" <> reset bold <> " (DAY) <- 2:",
                "  alpha: 1.0 -> \x2205",
                "",
                "Version " <> green <> "4" <> reset green <> " (DAY) <- 3:",
                "  alpha: \x2205 -> 1.0",
                "  beta: 2.0 -> \x2205"
              ]
            reset escape = if T.null escape then "" else "\ESC[0m"
            olderListing = jsonOf ["\"gamma\":" <> fromFlake "Url" "flake:nixpkgs" "github:o/r" "gamma" gamma, "\"tool\":" <> deltaTool "Url"]
            printedJson (_, out, _) = T.strip (T.pack out)
            staleRecordOf n line = "removing stale link from \"" `isPrefixOf` line && "hist" `isInfixOf` line && ("profile-" <> show n <> "-link\"") `isSuffixOf` line
        (++ xdgCases)
          <$> sequence
            [ runTest "profile list of a profile that is not there prints nothing and makes ~/.nix-profile" $
                succeeded listedEmpty (assertEqual "stdout" "" (let (_, out, _) = listedEmpty in out) `andThen` assertEqual "link" (Just (root </> "state" </> "profiles" </> "profile")) emptyLink),
              runTest "profile add --file evaluates a store path, which holds no default.nix, and adds nothing" $
                assertEqual "status" (ExitFailure 1) (exitOf addedByFile)
                  `andThen` assertEqual "refusal" [True] (map (\line -> "cannot read " `isPrefixOf` line && "default.nix" `isInfixOf` line) (take 1 (stderrLines addedByFile))),
              runTest "profile add puts the program under ~/.nix-profile/bin" $
                succeeded addHello (assertEqual "bin/hello" (Just (script "hello from the profile")) helloContent),
              runTest "the program runs through ~/.nix-profile/bin" $
                case ran of
                  Nothing -> Pass
                  Just (code, out, err) -> assertEqual "run" (ExitSuccess, "hello from the profile\n") (code, out) `andThen` assertEqual "stderr" "" err,
              runTest "profile list prints upstream's lines, the name in bold where colour is forced and in neither a pipe nor under NOCOLOR"
                $ succeeded listedText . succeeded listedStyled . succeeded listedUnstyled
                $ let printed (_, out, _) = lines (filter (/= '\r') out)
                      paths = "Store paths:        " <> inStore hello
                   in assertEqual "a pipe" ["Name:               hello", paths] (printed listedText)
                        `andThen` assertEqual "forced" ["Name:               \ESC[1mhello\ESC[0m", paths] (printed listedStyled)
                        `andThen` assertEqual "NOCOLOR" ["Name:               hello", paths] (printed listedUnstyled),
              runTest "profile list --json prints the manifest, paths in the canonical spelling"
                $ succeeded listedJson
                $ assertEqual "json" (jsonOf [elementJson "hello" 5 [canonical hello]]) (let (_, out, _) = listedJson in T.strip (T.pack out)),
              runTest "profile list --json --pretty indents the manifest, and a later --no-pretty puts it on one line"
                $ succeeded prettyJson . succeeded compactJson
                $ let (_, compactOut, _) = compactJson
                      (_, prettyOut, _) = prettyJson
                   in case parseJson (T.strip (T.pack compactOut)) of
                        Right json ->
                          assertEqual "indented" (renderIndentedJson json) (TE.encodeUtf8 (T.pack (filter (/= '\r') prettyOut)))
                            `andThen` assertEqual "one line" 1 (length (lines compactOut))
                        Left err -> Fail err,
              runTest "a file at one path in two packages of one priority fails the add in upstream's words, with nova-nix's commands" $
                case conflicting of
                  (ExitFailure 1, _, _) ->
                    assertEqual "first line" (Just "error: An existing package already provides the following file:") (listToMaybe (stderrLines conflicting))
                      `andThen` assertEqual "hint" True (("         nova-nix profile remove hello" :: String) `elem` stderrLines conflicting)
                  _ -> Fail (outcome conflicting),
              runTest "each generation is a root, listed by its link"
                $ succeeded addWorld . succeeded roots
                $ let (_, out, _) = roots
                      rootLinks = [takeFileName (takeWhile (/= ' ') line) | line <- lines (filter (/= '\r') out)]
                   in assertEqual "links" ["profile-1-link", "profile-2-link", "profile-3-link"] (filter ("profile-" `isPrefixOf`) rootLinks),
              runTest "profile remove takes the program off, in upstream's words, and keeps the rest"
                $ succeeded removed
                $ assertEqual "lines" ["removing 'hello'", "removing 'other'", "removed 2 packages, kept 1 packages"] (stderrLines removed)
                  `andThen` assertEqual "bin/hello, bin/world" (False, True) (helloAfter, worldAfter),
              runTest "store gc keeps every generation and what only an old one holds" $
                succeeded collected (assertEqual "generations" [True, True, True, True] generationsKept `andThen` assertEqual "hello" True helloKept),
              runTest "a lower priority number puts a package's file in place of one already there" $
                succeeded prioritised (assertEqual "bin/hello" (Just (script "the other hello")) otherContent),
              runTest "a number is refused as upstream refuses an index" $
                assertEqual "index" (ExitFailure 1, ["error: 'nova-nix profile' does not support indices ('3')"]) (let (code, _, _) = index in code, stderrLines index),
              runTest "profile remove with nothing selected is a usage error, before the profile is read" $
                assertEqual "usage" (ExitFailure 1, ["profile remove: no packages specified"]) (let (code, _, _) = nothingSelected in code, stderrLines nothingSelected),
              runTest "a derivation is built and added for every output, the one its outputSpecified selects, or those meta.outputsToInstall names" $
                succeeded built . succeeded toInstall . succeeded specified $
                  case (lookup "two" builtPaths, lookup "two-1" builtPaths, lookup "two-2" builtPaths) of
                    (Just every, Just installed, Just selected) ->
                      assertEqual "every output" 2 (length every)
                        `andThen` assertEqual "outputsToInstall" (outputOf "-dev" every) installed
                        `andThen` assertEqual "outputSpecified" (outputOf "-dev" every) selected
                    _ -> Fail (T.pack (show builtPaths)),
              runTest "a profile whose generation is in another store is refused before anything is built" $
                case refusedOther of
                  (ExitFailure 1, _, _) ->
                    assertEqual "names the flags" True (any (\line -> "--store" `isInfixOf` line && "--profile" `isInfixOf` line) (stderrLines refusedOther))
                      `andThen` assertEqual "nothing built" False otherStoreMade
                  _ -> Fail (outcome refusedOther),
              runTest "profile list refuses a profile whose generation is in another store, as the commands that change one do" $
                case listedOther of
                  (ExitFailure 1, "", _) -> assertEqual "names the flags" True (any (\line -> "--store" `isInfixOf` line && "--profile" `isInfixOf` line) (stderrLines listedOther))
                  _ -> Fail (outcome listedOther),
              runTest "a store upstream Nix manages is refused, as build refuses it" $
                case upstream of
                  (ExitFailure 1, _, err) | "profile add: " `isPrefixOf` err -> Pass
                  _ -> Fail (outcome upstream),
              runTest "use-xdg-base-directories links the default profile from the state directory, not the home" $
                succeeded stateLinked (assertEqual "link" (Just (root </> "state-link" </> "profiles" </> "profile")) stateLink `andThen` assertEqual "home link" False homeLinkMade),
              runTest "a rollback switches the profile to the generation before the current one, which brings back what a later change took off" $
                case filter (not . ranWell) historyMade of
                  [] -> succeeded rolledBack (assertEqual "line" ["switching profile from version 3 to 2"] (stderrLines rolledBack) `andThen` assertEqual "link" (Just "profile-2-link") rolledLink `andThen` assertEqual "bin/alpha" True alphaBack)
                  failed -> Fail (T.intercalate "; " (map outcome failed)),
              runTest "rollback --to switches the profile to the generation it names" $
                succeeded rolledTo (assertEqual "line" ["switching profile from version 2 to 3"] (stderrLines rolledTo) `andThen` assertEqual "link" (Just "profile-3-link") toLink `andThen` assertEqual "bin/alpha" False alphaOff),
              runTest "rollback --dry-run says where it would switch the profile, and switches nothing" $
                succeeded dryRolled (assertEqual "line" ["switching profile from version 3 to 2"] (stderrLines dryRolled) `andThen` assertEqual "link" (Just "profile-3-link") dryLink),
              runTest "a rollback to a generation the profile lacks, or from its oldest, and one with any --to that does not read, are refused in upstream's words" $
                assertEqual "--to 9" (ExitFailure 1, ["error: profile version 9 does not exist"]) (exitOf missingVersion, stderrLines missingVersion)
                  `andThen` assertEqual "--to 5x before a --to that reads" (ExitFailure 1, ["error: invalid unit specifier 'X'"]) (exitOf badUnit, stderrLines badUnit)
                  `andThen` succeeded toOldest (assertEqual "from the oldest" (ExitFailure 1, ["error: no profile version older than the current (1) exists"]) (exitOf noOlder, stderrLines noOlder)),
              runTest "a change after a rollback makes the generation after the newest, not after the current one"
                $ succeeded backToSecond . succeeded afterRollback
                $ assertEqual "link" (Just "profile-4-link") fourthLink,
              runTest "wipe-history --dry-run names every generation but the current one, and --older-than keeps those made since its cutoff"
                $ succeeded wipeDry . succeeded wipeRecent
                $ assertEqual "dry run" ["would remove profile version 1", "would remove profile version 2", "would remove profile version 3"] (stderrLines wipeDry)
                  `andThen` assertEqual "since the cutoff" [] (stderrLines wipeRecent)
                  `andThen` assertEqual "links" [True, True, True, True] linksKept,
              runTest "an --older-than without its d, or of fewer than one day, is refused in upstream's words" $
                assertEqual "14" (ExitFailure 1, ["error: invalid number of days specifier '14', expected something like '14d'"]) (exitOf wipeUnsuffixed, stderrLines wipeUnsuffixed)
                  `andThen` assertEqual "0d" (ExitFailure 1, ["error: invalid number of days specifier '0d'"]) (exitOf wipeZero, stderrLines wipeZero),
              runTest "rollback and wipe-history refuse a profile whose current generation is in another store, and change nothing" $
                case (exitOf wipeForeign, exitOf rollbackForeign) of
                  (ExitFailure 1, ExitFailure 1) ->
                    assertEqual "names the flags" [True, True] [any (\line -> "--store" `isInfixOf` line && "--profile" `isInfixOf` line) (stderrLines run) | run <- [wipeForeign, rollbackForeign]]
                      `andThen` assertEqual "the default profile" defaultBefore defaultAfter
                  _ -> Fail (outcome wipeForeign <> "; " <> outcome rollbackForeign),
              runTest "profile history prints each generation's day in UTC by its link's own time, and what changed from the one before it, in upstream's lines" $
                historyIs printedHistory historyLines,
              runTest "profile history sets the current generation's number in green and the others' in bold where colour is forced, and in neither under NO_COLOR" $
                historyIs colouredHistory colouredLines `andThen` historyIs uncolouredHistory historyLines `andThen` historyIs blankNoColourHistory historyLines,
              runTest "wipe-history --older-than deletes what was made before its cutoff but the newest of those" $
                succeeded wipeOld (assertEqual "line" ["removing profile version 1"] (stderrLines wipeOld) `andThen` assertEqual "links" [False, True, True, True] oldLinks),
              runTest "wipe-history deletes every generation but the current one" $
                succeeded wipeAll (assertEqual "lines" ["removing profile version 2", "removing profile version 3"] (stderrLines wipeAll) `andThen` assertEqual "links" [False, False, False, True] allLinks),
              runTest "the next collection drops the deleted generations' records in upstream's line and deletes what only they kept"
                $ succeeded swept
                $ assertEqual "stale records" [1, 2, 3] [n | n <- [1, 2, 3 :: Int], any (staleRecordOf n) (stderrLines swept)]
                  `andThen` assertEqual "beta deleted, alpha kept" (True, True) (betaSwept, alphaKept),
              runTest "a profile of version 1 or 2 is changed, a flake's package taken off by the name its flake gives it, and its manifest is written as version 3" $
                let changed (listed, removedGamma, addedWorld, written, programs) =
                      succeeded listed . succeeded removedGamma . succeeded addedWorld $
                        assertEqual "listed" olderListing (printedJson listed)
                          `andThen` assertEqual "removed" ["removing 'flake:nixpkgs#packages.x86_64-linux.gamma'", "removed 1 packages, kept 1 packages"] (stderrLines removedGamma)
                          `andThen` assertEqual "manifest" (Just (TE.encodeUtf8 (jsonOf ["\"tool\":" <> deltaTool "Url", elementJson "world" 5 [canonical world]]))) written
                          `andThen` assertEqual "bin/gamma, bin/delta, bin/world" [False, True, True] programs
                 in foldr (andThen . changed . fst) Pass older,
              runTest "a generation of version 1 or 2 is in the history, each of its packages by its flake, and a rollback to it brings it back" $
                let returned (history, back, linked, listedBack) =
                      historyIs
                        history
                        [ "Version 1 (DAY):",
                          "  flake:nixpkgs#packages.x86_64-linux.gamma: \x2205 -> 1.0",
                          "  github:o/tool#packages.x86_64-linux.default: \x2205 -> 1.0",
                          "",
                          "Version 2 (DAY) <- 1:",
                          "  flake:nixpkgs#packages.x86_64-linux.gamma: 1.0 -> \x2205",
                          "",
                          "Version 3 (DAY) <- 2:",
                          "  world: \x2205 -> 2.0"
                        ]
                        `andThen` succeeded back (assertEqual "line" ["switching profile from version 3 to 1"] (stderrLines back))
                        `andThen` assertEqual "link" True linked
                        `andThen` succeeded listedBack (assertEqual "listed" olderListing (printedJson listedBack))
                 in foldr (andThen . returned . snd) Pass older
            ]

-- ---------------------------------------------------------------------------
-- Tests: CLI Integration (Phase 2, Batch 5)
-- ---------------------------------------------------------------------------

-- | A tree holding a reserved device stem, a colon and a trailing dot,
-- names POSIX holds and Windows does not, in the order a sorted listing
-- gives them.
reservedNameFiles :: [(FilePath, BS.ByteString)]
reservedNameFiles = [("aux.c", "device\n"), ("dot.", "dot\n"), ("key:value", "colon\n")]

-- | Where upstream stores 'reservedNameFiles' as a coerced source
-- directory named @src@ (nix-instantiate 2.33.2, @"${./src}"@) and as
-- the tree of a fetchTarball (with @--store 'local?root=...'@, which
-- holds it under exactly these names).
reservedNameSourcePath, reservedNameTarballPath :: StorePath
reservedNameSourcePath = StorePath "42hs0hrpla9b23iz9p3nj0px0np0jv6f" "src"
reservedNameTarballPath = StorePath "rlwykawmqrmdiq4xmcr4rf2zxf6y9k09" "source"

testE2E :: IO [Bool]
testE2E = withTestShell $ \shell -> do
  putStrLn "cli/e2e"
  sequence
    [ -- End-to-end: eval -> build a simple derivation
      runTestM "e2e eval -> build" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-e2e1"
        forceRemoveIfExists tmpStore
        -- Build the Nix source with the discovered shell path.
        -- Nix strings use \\ for literal backslash, \" for literal quote.
        let nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
            e2eSource =
              T.concat
                [ "derivation { name = \"e2e-test\"; system = builtins.currentSystem; " <> hostToolsAttrs,
                  "builder = \"" <> nixEscape shell <> "\"; ",
                  "args = [\"-c\" \"mkdir -p $out && echo e2e > $out/e2e.txt\"]; }"
                ]
        result <- evalAndBuild (StoreDir tmpStore) e2eSource
        ret <- case result of
          Left err -> pure (Fail err)
          Right (BuildSuccess _, store) -> do
            closeStore store
            pure Pass
          Right (BuildFailure msg code, store) -> do
            closeStore store
            pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
        forceRemoveIfExists tmpStore
        forceRemoveIfExists (tmpBase </> "nova-nix-e2e-tmp")
        pure ret,
      -- Every eval-time store writer must register, not only toFile: an
      -- unrecorded write reaches drvInputSrcs and the build dies with
      -- "path '...' is not valid".
      runTestM "e2e eval-time store writes register as derivation inputs" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-e2e-inputs"
            srcDir = tmpBase </> "nova-nix-test-e2e-inputs-src"
            nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
            drvWith srcExpr =
              T.concat
                [ "derivation { name = \"inputs-test\"; system = builtins.currentSystem; ",
                  "builder = \"" <> nixEscape shell <> "\"; ",
                  "args = [\"-c\" \"echo ok > $out\"]; ",
                  "src = " <> srcExpr <> "; }"
                ]
        forceRemoveIfExists tmpStore
        forceRemoveIfExists srcDir
        Dir.createDirectoryIfMissing True srcDir
        writeFile (srcDir </> "f.txt") "content\n"
        let cases =
              [ ("toFile", "builtins.toFile \"note\" \"text\""),
                -- A path LITERAL, not a string, so it must be spelled the
                -- way the evaluator spells path values: the lexer rejects a
                -- backslash, and a native Windows temp dir is full of them.
                -- Through 'canonPathValue' rather than a separator replace,
                -- because a backslash is an ordinary file-name character on
                -- POSIX and only a separator on Windows.
                ("path", "builtins.path { path = " <> canonPathValue (T.pack srcDir) <> "; name = \"sd\"; }")
              ]
        outcomes <-
          mapM
            ( \(label, expr) -> do
                result <- evalAndBuild (StoreDir tmpStore) (drvWith expr)
                pure (label, result)
            )
            cases
        let failures =
              [ label <> ": " <> reason
              | (label, result) <- outcomes,
                Just reason <-
                  [ case result of
                      Left err -> Just err
                      Right (BuildFailure msg _, _) -> Just (bytesText msg)
                      Right (BuildSuccess _, _) -> Nothing
                  ]
              ]
        mapM_
          ( \(_, result) -> case result of
              Right (_, store) -> closeStore store
              Left _ -> pure ()
          )
          outcomes
        forceRemoveIfExists tmpStore
        forceRemoveIfExists srcDir
        pure $ case failures of
          [] -> Pass
          errs -> Fail (T.intercalate "; " errs),
      -- POSIX holds names Windows reserves, and upstream stores them as
      -- their bytes there.  A coerced source and a fetchTarball
      -- tree holding a device stem, a colon and a trailing dot restore
      -- with exactly those names, under the paths upstream computes
      -- for them ('reservedNameSourcePath'), as the raw copy they
      -- replace stored them.
      runTestM "e2e sources holding names Windows reserves restore with their names" $
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  a Windows volume cannot hold these names"
          else do
            tmpBase <- getTemporaryDirectory
            environment <- getEnvironment
            let root = tmpBase </> "nova-nix-test-e2e-names"
                srcDir = root </> "src"
                stage = root </> "stage"
                tarball = root </> "names.tar.gz"
                tmpStore = tmpBase </> "nova-nix-test-e2e-names-store"
                nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
                source =
                  T.concat
                    [ "derivation { name = \"names\"; system = builtins.currentSystem; ",
                      "builder = \"" <> nixEscape shell <> "\"; ",
                      "args = [\"-c\" \"echo ok > $out\"]; ",
                      "srcs = [ " <> canonPathValue (T.pack srcDir) <> " ",
                      "(builtins.fetchTarball \"" <> fileUrlOf tarball <> "\") ]; }"
                    ]
                -- bsdtar would otherwise add AppleDouble entries for
                -- any extended attributes the files carry.
                tarProcess =
                  (Proc.proc "tar" ["-czf", tarball, "-C", stage, "top"])
                    { Proc.env = Just (("COPYFILE_DISABLE", "1") : environment)
                    }
                writeTree dir = do
                  createDirectoryIfMissing True dir
                  mapM_ (\(name, bytes) -> BS.writeFile (dir </> name) bytes) reservedNameFiles
                storedAs store sp = do
                  let dest = storePathToFilePath (stDir store) sp
                  present <- doesDirectoryExist dest
                  if not present
                    then pure (Just (spName sp <> ": no tree at " <> T.pack dest))
                    else do
                      names <- sort <$> Dir.listDirectory dest
                      contents <- traverse (BS.readFile . (dest </>)) names
                      valid <- isValid store sp
                      pure $
                        if valid && zip names contents == reservedNameFiles
                          then Nothing
                          else Just (spName sp <> " valid " <> T.pack (show valid) <> ", stored as " <> T.pack (show (zip names contents)))
            forceRemoveIfExists root
            forceRemoveIfExists tmpStore
            writeTree srcDir
            writeTree (stage </> "top")
            (tarCode, _, tarErr) <- Proc.readCreateProcessWithExitCode tarProcess ""
            verdict <- case tarCode of
              ExitFailure n -> pure (Fail ("tar exited " <> T.pack (show n) <> ": " <> T.pack tarErr))
              ExitSuccess -> do
                built <- evalAndBuild (StoreDir tmpStore) source
                case built of
                  Left err -> pure (Fail err)
                  Right (BuildFailure msg _, store) -> Fail (bytesText msg) <$ closeStore store
                  Right (BuildSuccess _, store) -> do
                    problems <- catMaybes <$> traverse (storedAs store) [reservedNameSourcePath, reservedNameTarballPath]
                    closeStore store
                    pure (if null problems then Pass else Fail (T.intercalate "; " problems))
            forceRemoveIfExists root
            forceRemoveIfExists tmpStore
            pure verdict,
      -- The tree the issue compared with nix-instantiate's: an evaluation
      -- alone, which registers nothing, leaves it as upstream's
      -- addToStoreFromDump does, a file 0444 and an executable 0555, each
      -- with the store's time, whatever modes the archive held.
      runTestM "an eval-time fetchTarball's tree takes upstream's modes and the store's time" $
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  the modes the issue compares are POSIX's"
          else do
            tmpBase <- getTemporaryDirectory
            environment <- getEnvironment
            let root = tmpBase </> "nova-nix-test-eval-tarball"
                stage = root </> "stage"
                tarball = root </> "tree.tar.gz"
                storeDir = StoreDir (root </> "store")
                tarProcess =
                  (Proc.proc "tar" ["-czf", tarball, "-C", stage, "top"])
                    { Proc.env = Just (("COPYFILE_DISABLE", "1") : environment)
                    }
            forceRemoveIfExists root
            createDirectoryIfMissing True (stage </> "top")
            BS.writeFile (stage </> "top" </> "data") "data\n"
            BS.writeFile (stage </> "top" </> "run") "#!/bin/sh\n"
            ExecBit.markExecutable (stage </> "top" </> "run")
            (tarCode, _, tarErr) <- Proc.readCreateProcessWithExitCode tarProcess ""
            verdict <- case tarCode of
              ExitFailure n -> pure (Fail ("tar exited " <> T.pack (show n) <> ": " <> T.pack tarErr))
              ExitSuccess -> do
                fetched <- evalNixIOStore storeDir root ("builtins.fetchTarball \"" <> fileUrlOf tarball <> "\"")
                case fetched of
                  Right val | Just sp <- fetchedStorePath val -> do
                    let dest = storePathToFilePath storeDir sp
                    foldr andThen Pass
                      <$> traverse
                        (uncurry canonicalAs)
                        [(executablePermissions, dest), (readOnlyPermissions, dest </> "data"), (executablePermissions, dest </> "run")]
                  other -> pure (Fail ("fetchTarball gave " <> T.pack (show other)))
            forceRemoveIfExists root
            pure verdict,
      -- The writer half of the eval-write pair: an interrupted earlier
      -- run's truncated file at a toFile path must be rewritten, not
      -- adopted on bare existence (adopting it would register such a file
      -- valid under the full content's hash, seal it read-only, and let a
      -- build consume it).
      runTestM "a truncated pre-existing toFile write is rewritten, not adopted" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-tofile-verify"
            nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
            goodText = "the full intended content" :: Text
            goodBytes = TE.encodeUtf8 goodText
        forceRemoveIfExists tmpStore
        case makeTextPath "note" (sha256Digest goodBytes) [] of
          Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
          Right sp -> do
            let dest = storePathToFilePath (StoreDir tmpStore) sp
            Dir.createDirectoryIfMissing True (takeDirectory dest)
            BS.writeFile dest (TE.encodeUtf8 "the full")
            let expr =
                  "derivation { name = \"tofile-verify\"; system = builtins.currentSystem; "
                    <> "builder = \""
                    <> nixEscape shell
                    <> "\"; "
                    <> "args = [\"-c\" \"echo ok > $out\"]; "
                    <> "src = builtins.toFile \"note\" \""
                    <> goodText
                    <> "\"; }"
            result <- evalAndBuild (StoreDir tmpStore) expr
            rewritten <- BS.readFile dest
            outcome <- case result of
              Left err -> pure (Fail err)
              Right (BuildFailure msg _, store) -> closeStore store >> pure (Fail (bytesText msg))
              Right (BuildSuccess _, store) -> do
                registered <- isValid store sp
                closeStore store
                pure $
                  if rewritten == goodBytes && registered
                    then Pass
                    else Fail "adopted the truncated file instead of rewriting it"
            forceRemoveIfExists tmpStore
            pure outcome,
      -- Same guarantee for the tree writer behind builtins.path: a
      -- corrupted partial tree at the computed path is cleared and
      -- re-unpacked, never adopted.
      runTestM "a corrupted pre-existing builtins.path tree is re-copied, not adopted" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-path-verify"
            srcDir = tmpBase </> "nova-nix-test-path-verify-src"
            nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
        forceRemoveIfExists tmpStore
        forceRemoveIfExists srcDir
        Dir.createDirectoryIfMissing True srcDir
        BS.writeFile (srcDir </> "f.txt") (TE.encodeUtf8 "real content\n")
        entry <- NAR.serialiseFromPath srcDir
        case makeFixedOutputPath "sd" "sha256" NarIngestion (sha256Digest (NAR.serialise entry)) of
          Left err -> pure (Fail ("test store path rejected: " <> T.pack (show err)))
          Right sp -> do
            let dest = storePathToFilePath (StoreDir tmpStore) sp
            Dir.createDirectoryIfMissing True dest
            BS.writeFile (dest </> "f.txt") (TE.encodeUtf8 "partial garbage")
            let expr =
                  "derivation { name = \"path-verify\"; system = builtins.currentSystem; "
                    <> "builder = \""
                    <> nixEscape shell
                    <> "\"; "
                    <> "args = [\"-c\" \"echo ok > $out\"]; "
                    <> "src = builtins.path { path = "
                    <> canonPathValue (T.pack srcDir)
                    <> "; name = \"sd\"; }; }"
            result <- evalAndBuild (StoreDir tmpStore) expr
            outcome <- case result of
              Left err -> pure (Fail err)
              Right (BuildFailure msg _, store) -> closeStore store >> pure (Fail (bytesText msg))
              Right (BuildSuccess _, store) -> do
                -- Strict bytes: a lazy read here holds the file open past
                -- the cleanup below, and Windows refuses to delete it.
                adopted <- BS.readFile (dest </> "f.txt")
                registered <- isValid store sp
                closeStore store
                pure $
                  if adopted == TE.encodeUtf8 "real content\n" && registered
                    then Pass
                    else Fail ("adopted the corrupted tree: " <> T.pack (show adopted))
            forceRemoveIfExists tmpStore
            forceRemoveIfExists srcDir
            pure outcome,
      -- The build path joins the per-path lock protocol that delete,
      -- materialize and register use.  Lock files persist
      -- by design, so the one guarding the output is the observable
      -- evidence the build took it; without it two concurrent builds share
      -- a build directory and interleave into one tree.
      runTestM "e2e a build takes its output's path lock" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-e2e-lock"
            nixEscape = T.concatMap (\c -> if c == '\\' then "\\\\" else if c == '"' then "\\\"" else T.singleton c)
            lockSource =
              T.concat
                [ "derivation { name = \"lock-test\"; system = builtins.currentSystem; ",
                  "builder = \"" <> nixEscape shell <> "\"; ",
                  "args = [\"-c\" \"echo locked > $out\"]; }"
                ]
        forceRemoveIfExists tmpStore
        result <- evalAndBuild (StoreDir tmpStore) lockSource
        ret <- case result of
          Left err -> pure (Fail err)
          Right (BuildFailure msg code, store) -> do
            closeStore store
            pure (Fail ("build failed (" <> T.pack (show code) <> "): " <> bytesText msg))
          Right (BuildSuccess sp, store) -> do
            closeStore store
            locked <- Dir.doesFileExist (pathLockFilePath (StoreDir tmpStore) sp)
            pure $
              if locked
                then Pass
                else Fail "no lock file for the built output"
        forceRemoveIfExists tmpStore
        forceRemoveIfExists (tmpBase </> "nova-nix-e2e-tmp")
        pure ret,
      -- Parse error produces Left
      runTestM "e2e parse error" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-e2e2"
        forceRemoveIfExists tmpStore
        result <- evalAndBuild (StoreDir tmpStore) "{{ invalid nix"
        forceRemoveIfExists tmpStore
        pure $ case result of
          Left msg ->
            if "parse error" `T.isInfixOf` msg
              then Pass
              else Fail ("expected parse error, got: " <> msg)
          Right _ -> Fail "expected error but got success",
      -- Eval error produces Left
      runTestM "e2e eval error" $ do
        tmpBase <- getTemporaryDirectory
        let tmpStore = tmpBase </> "nova-nix-test-e2e3"
        forceRemoveIfExists tmpStore
        result <- evalAndBuild (StoreDir tmpStore) "derivation { }"
        forceRemoveIfExists tmpStore
        pure $ case result of
          Left msg ->
            if "error" `T.isInfixOf` T.toLower msg
              then Pass
              else Fail ("expected eval error, got: " <> msg)
          Right _ -> Fail "expected error but got success",
      -- E2E with subprocess: nova-nix eval on a .nix file
      runTestM "e2e nova-nix eval subprocess" $ do
        tmpBase <- getTemporaryDirectory
        let tmpDir = tmpBase </> "nova-nix-test-e2e-sub"
            nixFile = tmpDir </> "test.nix"
        ambient <- isolatedStoreEnvironment tmpDir
        forceRemoveIfExists tmpDir
        createDirectoryIfMissing True tmpDir
        writeFile nixFile "1 + 2"
        -- Run nova-nix eval via Process
        (exitCode, stdoutStr, stderrStr) <-
          Proc.readCreateProcessWithExitCode
            (Proc.proc "cabal" ["run", "exe:nova-nix", "--", "eval", nixFile]) {Proc.env = Just ambient}
            ""
        forceRemoveIfExists tmpDir
        pure $ case exitCode of
          ExitSuccess ->
            let nonEmpty = filter (not . T.null) (T.lines (T.pack stdoutStr))
                lastLine = case reverse nonEmpty of
                  (l : _) -> Just l
                  [] -> Nothing
             in if lastLine == Just "3"
                  then Pass
                  else Fail ("expected 3 as last line, got: " <> T.pack stdoutStr)
          ExitFailure code ->
            Fail ("nova-nix eval failed (" <> T.pack (show code) <> "): stderr=" <> T.pack stderrStr)
    ]

-- | Exercise the real CLI: testing 'execWrapperConfig' alone cannot catch
-- a sub-parser that never passes the option to it. The foreign builder is
-- deliberately "-c", so only launching it through the shell can succeed.
testExecWrapperCLI :: IO [Bool]
testExecWrapperCLI = withTestShell $ \shell -> do
  putStrLn "cli/exec-wrapper"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-wrapper"
  ambient <- isolatedStoreEnvironment root
  let system = platformToText (if currentPlatform == X86_64_Windows then X86_64_Linux else X86_64_Windows)
      wrapper = ["--exec-wrapper", T.unpack (system <> "=" <> shell)]
      otherWrapper = ["--exec-wrapper", T.unpack (platformToText currentPlatform <> "=" <> shell)]
      source =
        "derivation { name = \"cli-wrapper\"; system = \""
          <> T.unpack system
          <> "\"; builder = \"-c\"; args = [\"printf wrapped > \\\"$out\\\"\"]; }"
      target = ["--expr", source]
      isolatedEnv settings =
        ("NIX_CONFIG", noCachesConfig <> settings)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      runCLI = runCLIWith ""
      runCLIWith settings args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just (isolatedEnv settings)})
          ""
      -- The derivation again, with the shell as its builder.
      nativeTarget =
        [ "--expr",
          "derivation { name = \"cli-extra-platform\"; system = \""
            <> T.unpack system
            <> "\"; builder = \""
            <> T.unpack (T.replace "\\" "/" shell)
            <> "\"; args = [\"-c\" \"printf native > \\\"$out\\\"\"]; }"
        ]
      buildCases =
        [ ("before build", wrapper ++ ["build"] ++ target),
          ("before target", ["build"] ++ wrapper ++ target),
          ("after target", ["build"] ++ target ++ wrapper),
          ("repeated across build", otherWrapper ++ ["build"] ++ target ++ wrapper)
        ]
      errorCases =
        [ ("missing value", ["build"] ++ target ++ ["--exec-wrapper"], "--exec-wrapper requires a value"),
          ("malformed spec", ["build"] ++ target ++ ["--exec-wrapper", "invalid"], "--exec-wrapper expects SYSTEM=PATH, got: invalid"),
          ("duplicate system", wrapper ++ ["build"] ++ target ++ wrapper, "--exec-wrapper names " <> system <> " twice"),
          ("missing launcher", ["build"] ++ target ++ ["--exec-wrapper", T.unpack system ++ "=" ++ (root </> "missing-launcher")], "does not exist")
        ]
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        builds <-
          mapM
            ( \(label, args) -> runTestM ("CLI wrapper " <> label) $ do
                (code, out, err) <- runCLI (args ++ ["--store", root </> T.unpack label, "--no-out-link"])
                case (code, reverse (filter (not . null) (lines out))) of
                  (ExitSuccess, path : _) -> assertEqual "wrapped output" "wrapped" <$> BS.readFile path
                  _ -> pure (Fail ("CLI failed: " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err))
            )
            buildCases
        errors <-
          mapM
            ( \(label, args, expected) -> runTestM ("CLI wrapper " <> label) $ do
                (code, _, err) <- runCLI args
                pure $
                  if code /= ExitSuccess && expected `T.isInfixOf` T.pack err
                    then Pass
                    else Fail ("expected failure containing " <> expected <> ", got " <> T.pack (show (code, err)))
            )
            errorCases
        native <- runTestM "CLI extra-platforms makes a system this machine's, and without it the system is refused" $ do
          (refusedCode, _, refusedErr) <- runCLI (["build"] ++ nativeTarget ++ ["--store", root </> "native", "--no-out-link"])
          (code, out, err) <- runCLIWith ("extra-platforms = " <> T.unpack system <> "\n") (["build"] ++ nativeTarget ++ ["--store", root </> "native", "--no-out-link"])
          case (code, reverse (filter (not . null) (lines out))) of
            (ExitSuccess, path : _)
              | refusedCode /= ExitSuccess && ("no way to run a " <> system <> " builder") `T.isInfixOf` T.pack refusedErr -> assertEqual "native output" "native" <$> BS.readFile path
              | otherwise -> pure (Fail ("expected a refusal with no setting, got " <> T.pack (show (refusedCode, refusedErr))))
            _ -> pure (Fail ("CLI failed: " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err))
        pure (builds ++ errors ++ [native])
    )

-- | A failure no command handles prints as upstream's handleExceptions
-- prints one, a single @error:@ line and exit status 1, not GHC's
-- "Uncaught exception" report.  A store made at one directory and moved
-- to another meets the store's refusal of its rows as a build opens it,
-- once evaluation is done, to add what evaluation made.
testUncaughtIOFailureCLI :: IO [Bool]
testUncaughtIOFailureCLI = do
  putStrLn "cli/uncaught-io-failure"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-io-failure"
  ambient <- isolatedStoreEnvironment root
  let source = "derivation { name = \"moved\"; system = builtins.currentSystem; builder = \"/bin/sh\"; }"
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      runCLI args = Proc.readCreateProcessWithExitCode ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv}) ""
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        made <- runCLI ["eval", "--read-write-mode", "--expr", "builtins.toFile \"moved\" \"x\"", "--store", root </> "made"]
        madeAt <- canonicalStoreDir (StoreDir (root </> "made"))
        Dir.renameDirectory (root </> "made") (root </> "moved")
        movedTo <- canonicalStoreDir (StoreDir (root </> "moved"))
        (code, _, err) <- runCLI ["build", "--no-out-link", "--expr", source, "--store", root </> "moved"]
        let refusal = "error: store '" <> unStoreDir movedTo <> "' was made at '" <> unStoreDir madeAt <> "', and its paths and the outputs built in it name that directory; use it from there"
        sequence
          [ runTest "uncaught I/O failure exits 1" (assertEqual ("exit code; making the store: " <> T.pack (show made)) (ExitFailure 1) code),
            runTest "uncaught I/O failure prints upstream's error line" $
              assertEqual "stderr" [refusal] (map (filter (/= '\r')) (lines err))
          ]
    )

-- | Runs whose stdout is a pipe nothing reads, as after @| head -1@ has
-- read its line, and runs whose stdout takes no write at all.  Upstream's
-- writes to stdout then fail with the stream's error state alone, its main
-- thread blocking SIGPIPE, so nothing is reported and the command ends
-- with its own status: an eval or @--help@ exits 0, @store delete@, which
-- prints its summary once it has deleted every path it names, deletes them
-- all, and a delete whose summary cannot be written is refused, or done,
-- as its delete is.  The read end is closed before the process starts, so
-- its first write meets it.
testClosedStdoutCLI :: IO [Bool]
testClosedStdoutCLI = do
  putStrLn "cli/closed-stdout"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-closed-stdout"
  ambient <- isolatedStoreEnvironment root
  let store = root </> "store"
      doomed = [T.unpack (T.replicate 32 letter) <> "-doomed" | letter <- ["a", "b"]]
      spare = T.unpack (T.replicate 32 "c") <> "-spare"
      rooted = StorePath (T.replicate 32 "d") "rooted"
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      runClosed args =
        bracket Proc.createPipe (\(readEnd, writeEnd) -> hClose readEnd >> hClose writeEnd) $ \(readEnd, writeEnd) -> do
          hClose readEnd
          Proc.withCreateProcess
            ( (Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args))
                { Proc.env = Just isolatedEnv,
                  Proc.std_out = Proc.UseHandle writeEnd,
                  Proc.std_err = Proc.CreatePipe
                }
            )
            $ \_ _ errPipe process -> do
              err <- maybe (pure BS.empty) BS.hGetContents errPipe
              code <- Proc.waitForProcess process
              pure (code, filter (not . BS.null) (BS8.lines (BS8.filter (/= '\r') err)))
      -- A run whose stdout is open for reading alone, so that every write
      -- to it fails, as it does where stdout is closed.
      runUnwritable args = do
        let blank = root </> "read-only-stdout"
        BS.writeFile blank ""
        withBinaryFile blank ReadMode $ \readOnly ->
          Proc.withCreateProcess
            ( (Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args))
                { Proc.env = Just isolatedEnv,
                  Proc.std_out = Proc.UseHandle readOnly,
                  Proc.std_err = Proc.CreatePipe
                }
            )
            $ \_ _ errPipe process -> do
              err <- maybe (pure BS.empty) BS.hGetContents errPipe
              code <- Proc.waitForProcess process
              pure (code, filter (not . BS.null) (BS8.lines (BS8.filter (/= '\r') err)))
      quiet label args =
        runTestM ("CLI " <> label <> " into a closed pipe exits 0 and reports nothing") $
          assertEqual "status and stderr" (ExitSuccess, []) <$> runClosed args
      planted = do
        mapM_ (\name -> BS.writeFile (store </> name) "doomed\n") (spare : doomed)
        bracket (openStore testLogger (StoreDir store)) closeStore (\opened -> plantPath opened rooted [] >> rootPath opened rooted)
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True store >> planted)
    (forceRemoveIfExists root)
    $ sequence
      [ quiet "--help" ["--help"],
        quiet "eval" ["eval", "--expr", "1 + 2"],
        runTestM "CLI store delete into a closed pipe deletes every path it names and exits 0" $ do
          (code, err) <- runClosed (["store", "delete", "--store", store] ++ doomed)
          left <- filterM (Dir.doesPathExist . (store </>)) doomed
          let said = ["finding garbage collector roots...", "deleting specified paths..."] ++ ["deleting '/nix/store/" <> BS8.pack name <> "'" | name <- doomed] ++ ["deleting unused links..."]
              (opening, closing) = splitAt (length said) err
          pure
            ( assertEqual
                "status, stderr and what is left"
                (ExitSuccess, said, [True], [])
                (code, opening, ["note: hard linking is currently saving " `BS.isPrefixOf` line | line <- closing], left)
            ),
        -- Upstream's summary goes to a stream whose failure only marks the
        -- stream failed, so a summary that cannot be written leaves the
        -- delete's own outcome: its refusal, reported, and its status.
        runTestM "CLI store delete whose summary cannot be written ends as its delete does: refused with the refusal reported, or done with status 0" $ do
          (refusedCode, refusedErr) <- runUnwritable ["store", "delete", "--store", store, T.unpack (storePathBasename rooted)]
          (deletedCode, _) <- runUnwritable ["store", "delete", "--store", store, spare]
          spareLeft <- Dir.doesPathExist (store </> spare)
          let refusal = "store delete: Cannot delete path '/nix/store/" <> TE.encodeUtf8 (storePathBasename rooted) <> "' since it is still alive"
          pure $
            assertEqual "the refusal" (ExitFailure 1, True) (refusedCode, any (refusal `BS.isPrefixOf`) refusedErr)
              `andThen` assertEqual "the delete" (ExitSuccess, False) (deletedCode, spareLeft)
      ]

-- | @store add@ and @store add-fixed@ through the binary, in a store opened
-- directly and through a daemon that does not trust its client.  Each form
-- adds what it names at the path a fixed output of the same name, method
-- and hash has, which 'makeFixedOutputPath' and the evaluated @outPath@ of
-- such a derivation agree on, and prints it under the store's directory:
-- a file's bytes or a tree's NAR, under each algorithm.  @store add@ names
-- the path after the last component of what it adds, or as @--name@ says,
-- and with @--dry-run@ adds nothing; @store add-fixed@ drops the separators
-- after the last component.  The tree is upstream's documented example,
-- whose path its manual gives.  A path that cannot be opened is refused in
-- upstream's words, made absolute against the working directory, and so
-- are an algorithm and a method upstream does not know, each flag's value
-- as the flag is read, so the first on the command line is the one
-- refused; git's hash and a text under another algorithm than SHA-256 are
-- refused once the path is read, as upstream refuses them where it makes
-- the path, so a path that is not there is refused first; and no refusal
-- adds anything.  The store is opened before anything else is read, as
-- upstream's commands open theirs, so a store that cannot be opened, one
-- moved from the directory it was made at, is refused before a path that
-- is not there, with @--dry-run@ too, and before an algorithm upstream
-- does not know.  Under @auto-optimise-store@ each path added is
-- optimised, as upstream's local store optimises a path it adds, so two
-- holding the same bytes are one file.  Where the system makes a FIFO, a
-- directory holding one is refused as the walk of its archive refuses it,
-- with nothing added.
-- Where the system makes a symlink with an empty target,
-- as macOS does, a directory holding one is refused as upstream's parse of
-- its archive refuses it, and with @--dry-run@ is given its path, as
-- upstream's dry run, which does not parse the archive, gives it.  A
-- derivation shaped as nixpkgs' @requireFile@ makes one,
-- a fixed output whose builder only says where to get the file, fails to
-- build until the file is added, and then builds without its builder
-- running.
testStoreAddCLI :: IO [Bool]
testStoreAddCLI = withTestShell $ \shell -> do
  putStrLn "cli/store-add"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nn-sa"
      files = root </> "files"
      installerBytes = "an installer nothing can download\n"
      installer = files </> "installer.bin"
      other = files </> "other.bin"
      otherBytes = "another file\n"
      -- Upstream's manual adds this tree with nix store add and prints
      -- the path that follows.
      tree = files </> "dir"
      treeNar = NAR.serialise (NAR.NarDirectory [("bar", NAR.NarRegular False "foo\n")])
      documentedTree = "6pmjx56pm94n66n4qw1nff0y1crm8nqg-dir"
      store = root </> "store"
      quiet = noCachesConfig <> "sandbox = false\n"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let environmentWith extra = ("NIX_CONFIG", quiet <> extra) : filter ((/= "NIX_CONFIG") . fst) ambient
      environment = environmentWith ""
      runWith extra args = do
        (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe args) {Proc.env = Just (environmentWith extra), Proc.cwd = Just files}) ""
        pure (code, lines (filter (/= '\r') out), filter (/= '\r') err)
      run = runWith ""
      named name algo method digest = either (const "") (T.unpack . storePathBasename) (makeFixedOutputPath name algo method digest)
      digestOf algo bytes = fromMaybe BS.empty (Hash.rawHashWithAlgo algo bytes)
      flat name algo bytes = named name algo FlatIngestion (digestOf algo bytes)
      recursive name algo nar = named name algo NarIngestion (digestOf algo nar)
      fileNar bytes = NAR.serialise (NAR.NarRegular False bytes)
      printedNames (code, out, err) = (code, map takeFileName out, err)
      -- A fixed output of the name, method and hash given, built by a
      -- builder that fails saying where to get the file, as the
      -- derivations nixpkgs' requireFile makes are.
      requireFile name mode algo digest =
        "derivation { name = \""
          <> name
          <> "\"; system = builtins.currentSystem; builder = "
          <> T.unpack (nixQuotedPath (T.unpack shell))
          <> "; args = [ \"-c\" \"echo 'Add "
          <> name
          <> " to the store with store add-fixed' >&2; exit 1\" ]; outputHashMode = \""
          <> mode
          <> "\"; outputHashAlgo = \""
          <> T.unpack algo
          <> "\"; outputHash = \""
          <> T.unpack (Hash.bytesToHexText digest)
          <> "\"; preferLocalBuild = true; allowSubstitutes = false; }"
      outPathOf expression = run ["eval", "--store", store, "--raw", "--expr", "(" <> expression <> ").outPath"]
      validIn dir names = bracket (openStore testLogger (StoreDir dir)) closeStore $ \opened -> traverse (traverse (isValid opened) . parseStorePathBaseName . T.pack) names
      everyValidIn dir = bracket (openStore testLogger (StoreDir dir)) closeStore (queryAllValidPaths . stDB)
      -- Each form's flags, what it names, and the path it adds that
      -- object at, with the outputHashMode, algorithm and hash of the
      -- fixed output whose path that is.
      forms =
        [ ("a file's bytes under SHA-256", [], installer, flat "installer.bin" "sha256" installerBytes, "flat", "sha256", digestOf "sha256" installerBytes),
          ("a file's bytes under SHA-1", [], installer, flat "installer.bin" "sha1" installerBytes, "flat", "sha1", digestOf "sha1" installerBytes),
          ("a file's bytes under MD5", [], installer, flat "installer.bin" "md5" installerBytes, "flat", "md5", digestOf "md5" installerBytes),
          ("a file's NAR under SHA-512", ["--recursive"], installer, recursive "installer.bin" "sha512" (fileNar installerBytes), "recursive", "sha512", digestOf "sha512" (fileNar installerBytes)),
          ("a tree's NAR under SHA-256", ["--recursive"], tree, documentedTree, "recursive", "sha256", digestOf "sha256" treeNar)
        ]
  bracket_
    ( do
        forceRemoveIfExists root
        createDirectoryIfMissing True tree
        BS.writeFile installer installerBytes
        BS.writeFile other otherBytes
        BS.writeFile (tree </> "bar") "foo\n"
    )
    (forceRemoveIfExists root)
    $ do
      -- The store's own spelling of its directory, which a printed path
      -- is under.
      canonicalStore <- unStoreDir <$> canonicalStoreDir (StoreDir store)
      canonicalFiles <- canonicalizePath files
      -- A directory holding a symlink with an empty target, which macOS
      -- makes, and Linux and Windows refuse to.
      let hollow = root </> "hollow"
      hollowMade <- either (\(_ :: IOException) -> False) (const True) <$> try (createDirectoryIfMissing True hollow >> Dir.createFileLink "" (hollow </> "link"))
      unless hollowMade (putStrLn "  SKIP  a symlink with an empty target: this system makes none")
      -- A directory holding a FIFO, which Windows has none of.
      let piped = files </> "piped"
          fifoMade = SI.os /= "mingw32"
      if fifoMade
        then createDirectoryIfMissing True piped >> Proc.callProcess "mkfifo" [piped </> "pipe"]
        else putStrLn "  SKIP  a FIFO in what is added: Windows has none"
      sequence $
        [ runTest "store add reads --dry-run as a change it does not make, as the other commands that take it do, wherever it stands, and makes the add without it" $
            let parsed = fmap Cli.optCommand . Cli.parseArgs
                adding changes = Right (Cli.CmdStoreAdd (Right (Cli.StoreAddArgs "dir" Nothing (AddressedBy (Proto.FixedMethod NarIngestion)) Hash.sha256Algo changes)))
             in assertEqual "before the path" (adding Gen.DryRun) (parsed ["store", "add", "--dry-run", "dir"])
                  `andThen` assertEqual "after the path" (adding Gen.DryRun) (parsed ["store", "add", "dir", "--dry-run"])
                  `andThen` assertEqual "without it" (adding Gen.MakeChanges) (parsed ["store", "add", "dir"]),
          runTest "store gc collects, or with --print-roots or --dry-run lists, wherever the flag stands, and the two together are refused" $
            let parsed = fmap (\opts -> (Cli.optCommand opts, Cli.optStore opts)) . Cli.parseArgs . (["store", "gc"] ++)
                bothRefused = Left "store gc: options --print-roots and --dry-run cannot be combined"
             in allFailures
                  [ assertEqual "no flag" (Right (Cli.CmdStoreGc Cli.GcDelete, Nothing)) (parsed []),
                    assertEqual "--print-roots" (Right (Cli.CmdStoreGc Cli.GcPrintRoots, Nothing)) (parsed ["--print-roots"]),
                    assertEqual "--dry-run" (Right (Cli.CmdStoreGc Cli.GcDryRun, Nothing)) (parsed ["--dry-run"]),
                    assertEqual "--dry-run twice" (Right (Cli.CmdStoreGc Cli.GcDryRun, Nothing)) (parsed ["--dry-run", "--dry-run"]),
                    assertEqual "before the store" (Right (Cli.CmdStoreGc Cli.GcDryRun, Just "S")) (parsed ["--dry-run", "--store", "S"]),
                    assertEqual "after the store" (Right (Cli.CmdStoreGc Cli.GcDryRun, Just "S")) (parsed ["--store", "S", "--dry-run"]),
                    assertEqual "both" bothRefused (parsed ["--print-roots", "--dry-run"]),
                    assertEqual "both, the other way round" bothRefused (parsed ["--dry-run", "--print-roots"])
                  ],
          runTestM "store add-fixed adds a file's bytes, or with --recursive its NAR, under each algorithm, at the path a fixed output with that hash has, and prints it under the store's directory" $ do
            results <- for forms $ \(label, flags, source, expected, mode, algo, digest) -> do
              added <- run (["store", "add-fixed", "--store", store] ++ flags ++ [T.unpack algo, source])
              evaluated <- outPathOf (requireFile (takeFileName source) mode algo digest)
              pure (label, added, expected, evaluated)
            valid <- validIn store [expected | (_, _, expected, _) <- results]
            pure $
              allFailures
                [ assertEqual label (ExitSuccess, [canonicalStore </> expected], "", [expected]) (code, out, err, map takeFileName evaluatedOut)
                | (label, (code, out, err), expected, (_, evaluatedOut, _)) <- results
                ]
                `andThen` assertEqual "each is valid" (map (const (Just True)) forms) valid
                `andThen` assertEqual "the documented tree's path" documentedTree (recursive "dir" "sha256" treeNar),
          runTestM "store add-fixed adds each path in order, prints each, and names one for its last component with the separators after it dropped" $ do
            both <- printedNames <$> run ["store", "add-fixed", "--store", store, "sha256", installer, "other.bin"]
            slashed <- printedNames <$> run ["store", "add-fixed", "--store", store, "--recursive", "sha256", "dir/"]
            pure $
              assertEqual "two paths" (ExitSuccess, [flat "installer.bin" "sha256" installerBytes, flat "other.bin" "sha256" otherBytes], "") both
                `andThen` assertEqual "a trailing separator" (ExitSuccess, [documentedTree], "") slashed,
          runTestM "store add adds what is at a path as its NAR under SHA-256, as --mode, --hash-algo and --name say, and with --dry-run only prints the path" $ do
            plain <- run ["store", "add", "--store", store, "./dir"]
            renamed <- printedNames <$> run ["store", "add", "--store", store, "--mode", "flat", "--hash-algo", "sha1", "-n", "renamed", installer]
            text <- printedNames <$> run ["store", "add", "--store", store, "--mode", "text", "installer.bin"]
            dryRun <- printedNames <$> run ["store", "add", "--store", store, "--dry-run", "--hash-algo", "sha512", "--name", "dry", "dir"]
            unnamed <- run ["store", "add", "--store", store, "dir/"]
            let renamedPath = flat "renamed" "sha1" installerBytes
                textPath = either (const "") (T.unpack . storePathBasename) (makeTextPath "installer.bin" (sha256Digest installerBytes) [])
                dryPath = recursive "dry" "sha512" treeNar
                (unnamedCode, unnamedOut, unnamedErr) = unnamed
            valid <- validIn store [documentedTree, renamedPath, textPath, dryPath]
            pure $
              allFailures
                [ assertEqual "the default, the tree upstream's manual adds" (ExitSuccess, [canonicalStore </> documentedTree], "") plain,
                  assertEqual "flat, SHA-1 and a name" (ExitSuccess, [renamedPath], "") renamed,
                  assertEqual "text" (ExitSuccess, [textPath], "") text,
                  assertEqual "--dry-run" (ExitSuccess, [dryPath], "") dryRun,
                  assertEqual "a path whose last component is empty names nothing" (ExitFailure 1, [], True) (unnamedCode, unnamedOut, "name must not be empty\n" `isSuffixOf` unnamedErr),
                  assertEqual "valid but for the dry run's" [Just True, Just True, Just True, Just False] valid
                ],
          runTestM "a path that cannot be opened, an algorithm, a method and an object the method cannot read are refused in upstream's words and in upstream's order, and nothing is added" $ do
            validBefore <- everyValidIn store
            missingRelative <- run ["store", "add-fixed", "--store", store, "sha256", "missing"]
            missingAbsolute <- run ["store", "add", "--store", store, files </> "missing"]
            algorithm <- run ["store", "add-fixed", "--store", store, "sha3", installer]
            blake <- run ["store", "add", "--store", store, "--hash-algo", "blake3", installer]
            method <- run ["store", "add", "--store", store, "--mode", "fixed", installer]
            directory <- run ["store", "add", "--store", store, "--mode", "flat", tree]
            directoryDryRun <- run ["store", "add", "--store", store, "--dry-run", "--mode", "flat", tree]
            directoryFixed <- run ["store", "add-fixed", "--store", store, "sha256", tree]
            -- Each flag's value is read as the flag is, so the first value
            -- refused is refused whatever follows it, and a later value of
            -- the same flag does not take its place.
            repeatedMethod <- run ["store", "add", "--store", store, "--mode", "fixed", "--mode", "nar", installer]
            repeatedAlgorithm <- run ["store", "add", "--store", store, "--hash-algo", "sha3", "--hash-algo", "sha256", installer]
            algorithmFirst <- run ["store", "add", "--store", store, "--hash-algo", "sha3", "--mode", "fixed", installer]
            methodBeforeExtra <- run ["store", "add", "--store", store, "--mode", "fixed", installer, "other.bin"]
            -- Git's hash and a text's algorithm are refused where the path
            -- is made, once what is at the path is read.
            gitMissing <- run ["store", "add", "--store", store, "--mode", "git", files </> "missing"]
            git <- run ["store", "add", "--store", store, "--mode", "git", installer]
            gitMd5 <- run ["store", "add", "--store", store, "--mode", "git", "--hash-algo", "md5", installer]
            textMd5Missing <- run ["store", "add", "--store", store, "--mode", "text", "--hash-algo", "md5", files </> "missing"]
            textMd5 <- run ["store", "add", "--store", store, "--mode", "text", "--hash-algo", "md5", installer]
            validAfter <- everyValidIn store
            let opening path (code, out, err) = (code, out, ("error: opening file \"" <> path <> "\": ") `isPrefixOf` err)
                unknownMethod = "error: Unknown file ingestion method 'fixed', expect `flat`, `nar`, or `git`\n"
                unknownAlgorithm = "error: unknown hash algorithm 'sha3', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'\n"
                -- The working directory a relative path is made absolute
                -- against is the one the system gives, which on Windows
                -- may spell the directory otherwise than the test does.
                relative =
                  [ assertEqual "store add-fixed of a relative path not there" (ExitFailure 1, [], "error: opening file \"" <> canonicalFiles </> "missing\": No such file or directory\n") missingRelative
                  | SI.os /= "mingw32"
                  ]
            pure . allFailures $
              relative
                ++ [ assertEqual "store add of a path not there" (ExitFailure 1, [], True) (opening (files </> "missing") missingAbsolute),
                     assertEqual "an algorithm upstream does not know" (ExitFailure 1, [], unknownAlgorithm) algorithm,
                     assertEqual "blake3, which needs an experimental feature" (ExitFailure 1, [], "error: experimental Nix feature 'blake3-hashes' is disabled; add '--extra-experimental-features blake3-hashes' to enable it\n") blake,
                     assertEqual "a method upstream does not know" (ExitFailure 1, [], unknownMethod) method,
                     assertEqual "store add of a directory as a file's bytes" (ExitFailure 1, [], "error: '" <> tree <> "' is not a regular file\n") directory,
                     assertEqual "store add --dry-run of a directory as a file's bytes" (ExitFailure 1, [], "error: '" <> tree <> "' is not a regular file\n") directoryDryRun,
                     assertEqual "store add-fixed of a directory as a file's bytes" (ExitFailure 1, [], "error: '" <> tree <> "' is not a regular file\n") directoryFixed,
                     assertEqual "a method refused, then a method that is valid" (ExitFailure 1, [], unknownMethod) repeatedMethod,
                     assertEqual "an algorithm refused, then an algorithm that is valid" (ExitFailure 1, [], unknownAlgorithm) repeatedAlgorithm,
                     assertEqual "an algorithm refused before a method that is not valid" (ExitFailure 1, [], unknownAlgorithm) algorithmFirst,
                     assertEqual "a method refused before a second path" (ExitFailure 1, [], unknownMethod) methodBeforeExtra,
                     assertEqual "git's hash of a path not there" (ExitFailure 1, [], True) (opening (files </> "missing") gitMissing),
                     assertEqual "git's hash, which needs an experimental feature" (ExitFailure 1, [], "error: experimental Nix feature 'git-hashing' is disabled; add '--extra-experimental-features git-hashing' to enable it\n") git,
                     assertEqual "git's hash under MD5" (ExitFailure 1, [], "error: Git file ingestion must use SHA-1 or SHA-256 hash, but instead using: md5\n") gitMd5,
                     assertEqual "a text under MD5 of a path not there" (ExitFailure 1, [], True) (opening (files </> "missing") textMd5Missing),
                     assertEqual "a text under MD5" (ExitFailure 1, [], "error: cannot add 'installer.bin' as a text hashed with md5: a text's content address is its sha256 hash\n") textMd5,
                     assertEqual "the valid paths" validBefore validAfter
                   ],
          runTestM "a store that cannot be opened is refused before what is added is read and before the algorithm is read, with --dry-run too" $ do
            let made = root </> "made"
                moved = root </> "moved"
            madeAt <- canonicalStoreDir (StoreDir made)
            movedTo <- canonicalStoreDir (StoreDir moved)
            (madeCode, _, _) <- run ["store", "add-fixed", "--store", made, "sha256", installer]
            Dir.renameDirectory made moved
            missing <- run ["store", "add", "--store", moved, files </> "missing"]
            missingDryRun <- run ["store", "add", "--store", moved, "--dry-run", files </> "missing"]
            algorithm <- run ["store", "add-fixed", "--store", moved, "sha3", "missing"]
            let refused = (ExitFailure 1, [], "error: store '" <> unStoreDir movedTo <> "' was made at '" <> unStoreDir madeAt <> "', and its paths and the outputs built in it name that directory; use it from there\n")
            pure $
              allFailures
                [ assertEqual "the store made" ExitSuccess madeCode,
                  assertEqual "store add of a path not there" refused missing,
                  assertEqual "store add --dry-run of a path not there" refused missingDryRun,
                  assertEqual "store add-fixed under an algorithm upstream does not know" refused algorithm
                ],
          runTestM "with auto-optimise-store, store add-fixed and store add optimise each path they add, as upstream's local store does, so that two paths holding the same bytes are one file, and without it they are two" $ do
            let optimising = root </> "optimising"
                leaving = root </> "leaving"
                -- The same bytes added under two names, by each command.
                addBoth extra dir = do
                  fixedAdd <- runWith extra ["store", "add-fixed", "--store", dir, "sha256", installer]
                  added <- runWith extra ["store", "add", "--store", dir, "--mode", "flat", "--name", "copy", installer]
                  names <- traverse (fileNames . (dir </>)) [flat "installer.bin" "sha256" installerBytes, flat "copy" "sha256" installerBytes]
                  pure (map (\(code, _, _) -> code) [fixedAdd, added], names)
                oneFile names = case names of
                  [(one, _), (two, _)] -> one == two
                  _ -> False
            (optimisingCodes, optimisedNames) <- addBoth "auto-optimise-store = true\n" optimising
            (leavingCodes, leftNames) <- addBoth "" leaving
            pure $
              assertEqual "with the setting, one file with a third name in the links directory" ([ExitSuccess, ExitSuccess], True, [3, 3]) (optimisingCodes, oneFile optimisedNames, map snd optimisedNames)
                `andThen` assertEqual "without it, two files" ([ExitSuccess, ExitSuccess], False, [1, 1]) (leavingCodes, oneFile leftNames, map snd leftNames),
          runTestM "a derivation shaped as nixpkgs' requireFile makes one fails to build until its file is added, and then builds without its builder" $ do
            let expression = requireFile "installer.bin" "flat" "sha256" (digestOf "sha256" installerBytes)
                fresh = root </> "required"
            before <- run ["build", "--no-out-link", "--store", fresh, "--expr", expression]
            added <- run ["store", "add-fixed", "--store", fresh, "sha256", installer]
            after <- run ["build", "--no-out-link", "--store", fresh, "--expr", expression]
            let (beforeCode, beforeOut, beforeErr) = before
                (_, addedOut, _) = added
                (afterCode, afterOut, afterErr) = after
            stored <- traverse (BS.readFile . (fresh </>) . takeFileName) (listToMaybe addedOut)
            pure $
              assertEqual "before the add" (ExitFailure 1, [], True) (beforeCode, beforeOut, "Add installer.bin to the store with store add-fixed" `isInfixOf` beforeErr)
                `andThen` assertEqual "the add" (ExitSuccess, 1) (let (code, out, _) = added in (code, length out))
                `andThen` assertEqual "after the add, the path the add printed, and no builder ran" (ExitSuccess, addedOut, False) (afterCode, afterOut, "store add-fixed" `isInfixOf` afterErr)
                `andThen` assertEqual "the output's bytes" (Just installerBytes) stored,
          runTestM "through a daemon that does not trust the client, store add-fixed and store add add at the same paths, an add of a path the daemon holds succeeds, store add's --store is sent as the store setting, and a requireFile derivation builds once its file is added" $ do
            let dir = root </> "d"
                expression = requireFile "installer.bin" "flat" "sha256" (digestOf "sha256" installerBytes)
            outcome <- withDaemonProcess exe environment dir "--force-untrusted" $ \address -> do
              let through = ["--store", "unix://" <> address]
              before <- run (["build", "--no-out-link"] ++ through ++ ["--expr", expression])
              fixed <- printedNames <$> run (["store", "add-fixed"] ++ through ++ ["sha256", installer])
              again <- printedNames <$> run (["store", "add-fixed"] ++ through ++ ["sha256", installer])
              treeAdded <- printedNames <$> run (["store", "add"] ++ through ++ ["dir"])
              after <- printedNames <$> run (["build", "--no-out-link"] ++ through ++ ["--expr", expression])
              pure (before, fixed, again, treeAdded, after)
            case outcome of
              Left problem -> pure (Fail problem)
              Right ((beforeCode, beforeOut, _), fixed, again, treeAdded, after) -> do
                let flatPath = flat "installer.bin" "sha256" installerBytes
                    -- store add models nix store add, whose --store sets
                    -- the store setting, which the daemon ignores from a
                    -- client it does not trust; add-fixed's only gives
                    -- the setting a value, so it is not sent.
                    sentStore (code, out, err) = (code, out, "ignoring the client-specified setting 'store', because it is a restricted setting and you are not a trusted user" `isInfixOf` err)
                valid <- validIn (dir </> "store") [flatPath, documentedTree]
                pure $
                  allFailures
                    [ assertEqual "before the add" (ExitFailure 1, []) (beforeCode, beforeOut),
                      assertEqual "store add-fixed" (ExitSuccess, [flatPath], False) (sentStore fixed),
                      assertEqual "the same add again" (ExitSuccess, [flatPath], False) (sentStore again),
                      assertEqual "store add" (ExitSuccess, [documentedTree], True) (sentStore treeAdded),
                      assertEqual "the build after the add" (ExitSuccess, [flatPath]) (let (code, out, _) = after in (code, out)),
                      assertEqual "valid in the daemon's store" [Just True, Just True] valid
                    ]
        ]
          ++ [ runTestM "a directory holding a symlink with an empty target is refused as upstream's parse of its archive refuses it, nothing added, and --dry-run prints its path" $ do
                 validBefore <- everyValidIn store
                 added <- run ["store", "add", "--store", store, hollow]
                 fixedAdd <- run ["store", "add-fixed", "--store", store, "--recursive", "sha256", hollow]
                 dryRun <- printedNames <$> run ["store", "add", "--store", store, "--dry-run", hollow]
                 validAfter <- everyValidIn store
                 let refused = (ExitFailure 1, [], "error: bad archive: NAR contains invalid symlink target\n")
                     hollowNar = NAR.serialise (NAR.NarDirectory [("link", NAR.NarSymlink "")])
                 pure . allFailures $
                   [ assertEqual "store add" refused added,
                     assertEqual "store add-fixed --recursive" refused fixedAdd,
                     assertEqual "store add --dry-run" (ExitSuccess, [recursive "hollow" "sha256" hollowNar], "") dryRun,
                     assertEqual "the valid paths" validBefore validAfter
                   ]
             | hollowMade
             ]
          ++ [ runTestM "a directory holding a FIFO is refused as the walk of its archive refuses it, by store add, store add --dry-run and store add-fixed --recursive, and nothing is added" $ do
                 validBefore <- everyValidIn store
                 added <- run ["store", "add", "--store", store, piped]
                 dryRun <- run ["store", "add", "--store", store, "--dry-run", piped]
                 fixedAdd <- run ["store", "add-fixed", "--store", store, "--recursive", "sha256", piped]
                 validAfter <- everyValidIn store
                 let refused = (ExitFailure 1, [], "error: file '" <> (piped </> "pipe") <> "' has an unsupported type\n")
                 pure . allFailures $
                   [ assertEqual "store add" refused added,
                     assertEqual "store add --dry-run" refused dryRun,
                     assertEqual "store add-fixed --recursive" refused fixedAdd,
                     assertEqual "the valid paths" validBefore validAfter
                   ]
             | fifoMade
             ]

-- | @key generate-secret@ and @key convert-secret-to-public@ through the
-- binary: the bytes each writes, with no line feed after them, the
-- generated key's public key as nova-cache derives it from the seed,
-- upstream's documented pair, and the refusals with their status; and the
-- secret key file a push to a directory signs with, read as upstream reads
-- one.
testKeyCLI :: IO [Bool]
testKeyCLI = do
  putStrLn "cli/key"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-key"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("NIX_CONF_DIR", root </> "system")
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CONFIG_DIRS", root </> "config-dirs")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS"]) ambient
      upstreamSecret = "cache.example.org-0:E7lAO+MsPwTFfPXsdPtW8GKui/5ho4KQHVcAGnX+Tti1V4dUxoVoqLyWJ4YESuZJwQ67GVIksDt47og+tPVUZw=="
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    -- Run by its path, so stdin and stdout reach it as bytes.
    exe <- builtExecutable
    let run = runWithBytes exe isolatedEnv
    generated@(_, secret, _) <- run ["key", "generate-secret", "--key-name", "cache.example.org-1"] ""
    converted <- run ["key", "convert-secret-to-public"] secret
    upstream <- run ["key", "convert-secret-to-public"] (upstreamSecret <> "\n")
    corrupt <- run ["key", "convert-secret-to-public"] "no-colon"
    outside <- run ["key", "convert-secret-to-public"] (BS.takeWhile (/= 0x3d) upstreamSecret <> "@==")
    short <- run ["key", "convert-secret-to-public"] "k:AAAA"
    nameless <- run ["key", "generate-secret"] ""
    -- A push to a directory, of no path, signed with the key in each file:
    -- its status, stdout and stderr, and whether it made the cache.  Its
    -- summary goes to stdout as text, whose line feeds Windows writes as
    -- CRLF.
    createDirectoryIfMissing True root
    let pushSigned name contents = do
          let keyFile = root </> name
              cache = root </> ("cache-" <> name)
          traverse_ (BS.writeFile keyFile) contents
          (code, out, err) <- run ["push", "--store", root </> "store", "--cache", T.unpack (directoryUrl cache), "--secret-key-file", keyFile, "--all"] ""
          (,) (code, BS8.filter (/= '\r') out, err) <$> doesDirectoryExist cache
    -- The seed of a key upstream generated and another key's public key.
    mismatchedKey <- pushSigned "mismatched-key" (Just "cache-2:iUOq1HGNZhNK5HlPZyfiEl6y3FCfDJ5USmPXr57s7D7tWaHd+zXrHhRfC+tEhZe79yaWdH6s+S/oqA91Ydm0lw==")
    missingKey <- pushSigned "missing-key" Nothing
    emptyKey <- pushSigned "empty-key" (Just "")
    shortKey <- pushSigned "short-key" (Just "k:AAAA")
    missingReason <- either (TE.encodeUtf8 . T.pack . ioe_description) (const "read") <$> try (BS.readFile (root </> "missing-key"))
    let derived = either (const Nothing) (Just . TE.encodeUtf8 . Signing.renderPublicKey) (Signing.parseSecretKey (TE.decodeLatin1 secret) >>= Signing.toPublicKey)
    sequence
      [ runTest "generate-secret prints the name, a colon and 88 characters of base64, with no line feed" $
          assertEqual "status, length after the name, stderr" (ExitSuccess, Just 88, "") (fst3 generated, BS.length <$> BS.stripPrefix "cache.example.org-1:" secret, thd3 generated),
        runTest "convert-secret-to-public prints the generated key's public key, the one its seed gives, with no line feed" $
          assertEqual "status, stdout, stderr" (ExitSuccess, derived, "") (fst3 converted, Just (snd3 converted), thd3 converted),
        runTest "convert-secret-to-public prints for upstream's example key, echoed, the public key upstream's documentation prints" $
          assertEqual "status and stdout" (ExitSuccess, "cache.example.org-0:tVeHVMaFaKi8lieGBErmScEOuxlSJLA7eO6IPrT1VGc=") (fst3 upstream, snd3 upstream),
        -- What nix key convert-secret-to-public of 2.34.9 and 2.36.0
        -- writes for each, byte for byte; 2.24.9 names the key in the
        -- second one's trace.
        runTest "a key that does not read fails with status 1 and upstream's report, which shows no character for one outside base64, and one of the wrong size with upstream's line" $
          assertEqual
            "status, stdout, stderr"
            [ (ExitFailure 1, "", traced "key is corrupt"),
              (ExitFailure 1, "", traced "invalid character in Base64 string: ''"),
              (ExitFailure 1, "", "error: secret key is not valid\n")
            ]
            [corrupt, outside, short],
        runTest "generate-secret without --key-name is refused in upstream's words" $
          assertEqual "status and stderr" (ExitFailure 1, "key generate-secret: required argument '--key-name' is missing\n") (fst3 nameless, BS8.filter (/= '\r') (thd3 nameless)),
        -- Upstream's binary cache store reads its secret-key file as a
        -- store reads secret-key-files, when it is opened, and signs with
        -- a key of the right size whatever its second half holds.
        runTest "push takes a secret key file whose second half is not its seed's public key, as upstream's copy does" $
          assertEqual "status, stdout, stderr, and the cache made" ((ExitSuccess, "pushed 0 path(s), 0 already cached\n", ""), True) mismatchedKey,
        runTest "push refuses a secret key file that cannot be read or holds no key with status 1 and upstream's report, before it makes the cache" $
          assertEqual
            "status, stdout, stderr, and the cache made"
            [ ((ExitFailure 1, "", "error: opening file \"" <> TE.encodeUtf8 (T.pack (root </> "missing-key")) <> "\": " <> missingReason <> "\n"), False),
              ((ExitFailure 1, "", "error:\n       " <> TE.encodeUtf8 (T.singleton '\x2026') <> " while decoding key named ''\n\n       error: key is corrupt\n"), False),
              ((ExitFailure 1, "", "error: secret key is not valid\n"), False)
            ]
            [missingKey, emptyKey, shortKey]
      ]
  where
    fst3 (code, _, _) = code
    snd3 (_, out, _) = out
    thd3 (_, _, err) = err
    traced reason = "error:\n       " <> TE.encodeUtf8 (T.singleton '\x2026') <> " while decoding key named ''\n\n       error: " <> reason <> "\n"

-- | Run a program with bytes on its stdin: its status and the bytes it
-- wrote to stdout and stderr.
runWithBytes :: FilePath -> [(String, String)] -> [String] -> BS.ByteString -> IO (ExitCode, BS.ByteString, BS.ByteString)
runWithBytes exe environment args input =
  Proc.withCreateProcess
    (Proc.proc exe args) {Proc.env = Just environment, Proc.std_in = Proc.CreatePipe, Proc.std_out = Proc.CreatePipe, Proc.std_err = Proc.CreatePipe}
    $ \inPipe outPipe errPipe process -> do
      mapM_ (`hSetBinaryMode` True) (catMaybes [inPipe, outPipe, errPipe])
      traverse_ (\toChild -> BS.hPut toChild input >> hClose toChild) inPipe
      out <- maybe (pure BS.empty) BS.hGetContents outPipe
      err <- maybe (pure BS.empty) BS.hGetContents errPipe
      code <- Proc.waitForProcess process
      pure (code, out, err)

-- ---------------------------------------------------------------------------
-- Tests: the output flags of eval
-- ---------------------------------------------------------------------------

-- | @eval --json@, @--xml@, @--raw@ and @--no-location@ through the real
-- CLI: how the flags parse (the last of the three output flags gives the
-- output, a command that is not @eval@ takes none), and what reaches
-- stdout and stderr, which is bytes: a string that is no UTF-8 reads back
-- as it was written, @--raw@ ends in no newline, and a refusal prints a
-- message and leaves stdout empty.  What the parser warns of is on
-- stderr, ahead of the failure of a source that then fails.
testEvalOutputCLI :: IO [Bool]
testEvalOutputCLI = do
  putStrLn "cli/eval-output"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-eval-output"
      at = (root </>)
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("NIX_CONFIG", "substituters =\ntrusted-public-keys =\n")
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH"]) ambient
      outputOf args = (\opts -> (Cli.optOutput opts, Cli.optLocations opts)) <$> Cli.parseArgs args
      positioned kind = Right (kind, XmlWithLocations)
      outputFlags = ["--raw", "--xml", "--json", "--no-location"]
  parses <-
    sequence
      [ runTest "eval writes the value as nix-instantiate prints it, with positions in XML, unless an output flag says otherwise" $
          assertEqual "no flag" (positioned (Cli.OutputValue Cli.AsPrinted)) (outputOf ["eval", "--expr", "1"])
            `andThen` assertEqual "--json" (positioned (Cli.OutputValue Cli.AsJson)) (outputOf ["eval", "--json", "--expr", "1"])
            `andThen` assertEqual "--xml" (positioned (Cli.OutputValue Cli.AsXml)) (outputOf ["eval", "--xml", "--expr", "1"])
            `andThen` assertEqual "--raw" (positioned (Cli.OutputValue Cli.AsRaw)) (outputOf ["eval", "--raw", "--expr", "1"])
            `andThen` assertEqual "--no-location" (Right (Cli.OutputValue Cli.AsPrinted, XmlWithoutLocations)) (outputOf ["eval", "--no-location", "--expr", "1"])
            `andThen` assertEqual "after the target" (positioned (Cli.OutputValue Cli.AsJson)) (outputOf ["eval", "--expr", "1", "--json"]),
        runTest "the last of --aterm, --raw, --xml and --json gives the output" $
          assertEqual "json then xml" (positioned (Cli.OutputValue Cli.AsXml)) (outputOf ["eval", "--json", "--xml", "--expr", "1"])
            `andThen` assertEqual "xml then json" (positioned (Cli.OutputValue Cli.AsJson)) (outputOf ["eval", "--xml", "--json", "--expr", "1"])
            `andThen` assertEqual "raw last" (positioned (Cli.OutputValue Cli.AsRaw)) (outputOf ["eval", "--json", "--xml", "--raw", "--expr", "1"])
            `andThen` assertEqual "one given after the target" (positioned (Cli.OutputValue Cli.AsRaw)) (outputOf ["eval", "--json", "--expr", "1", "--raw"]),
        runTest "--no-location and --strict leave the output the last flag gave, in either order" $
          assertEqual "no-location first" (Right (Cli.OutputValue Cli.AsJson, XmlWithoutLocations)) (outputOf ["eval", "--no-location", "--json", "--expr", "1"])
            `andThen` assertEqual "strict between" (Right (Cli.OutputValue Cli.AsXml, XmlWithoutLocations)) (outputOf ["eval", "--xml", "--strict", "--no-location", "--expr", "1"]),
        runTest "--aterm is one of the output flags, the last of which stands" $
          assertEqual "--aterm" (positioned Cli.OutputAterm) (outputOf ["eval", "--aterm", "--expr", "1"])
            `andThen` assertEqual "--aterm then --json" (positioned (Cli.OutputValue Cli.AsJson)) (outputOf ["eval", "--aterm", "--json", "--expr", "1"])
            `andThen` assertEqual "--json then --aterm" (positioned Cli.OutputAterm) (outputOf ["eval", "--json", "--aterm", "--expr", "1"])
            `andThen` assertEqual "--aterm given after the target" (positioned Cli.OutputAterm) (outputOf ["eval", "--raw", "--expr", "1", "--aterm"]),
        runTest "instantiate takes none of the output flags" $
          assertEqual
            "refusals"
            [Left ("unknown instantiate flag: " <> flag) | flag <- outputFlags]
            [void (Cli.parseArgs ["instantiate", flag, "--expr", "1"]) | flag <- outputFlags]
      ]
  -- Run by its path, so stdout reaches the test as bytes.
  exe <- builtExecutable
  runs <-
    bracket_
      ( do
          forceRemoveIfExists root
          createDirectoryIfMissing True root
          BS.writeFile (at "latin1.bin") (BS.pack [0x61, 0xFC, 0x62])
          BS.writeFile (at "located.nix") "{ a = 1;\n  f = x: x;\n}\n"
      )
      (forceRemoveIfExists root)
      $ do
        let evalWith flags target = runWithBytes exe isolatedEnv (["eval", "--store", at "store"] ++ flags ++ target) ""
            evalExpr flags expr = evalWith flags ["--expr", T.unpack expr]
            -- A call, which is a thunk until something forces it.
            call = "builtins.add 1 1"
            wrote expected (code, out, _) = assertEqual "status and stdout" (ExitSuccess, expected) (code, out)
            refusedWith message (code, out, err) =
              assertEqual "status and stdout" (ExitFailure 1, "") (code, out)
                `andThen` (if message `BS.isInfixOf` err then Pass else Fail ("stderr " <> bytesText err <> " lacks " <> bytesText message))
            attrDocument inner = "<?xml version='1.0' encoding='utf-8'?>\n<expr>\n  <attrs>\n    <attr name=\"a\">\n      " <> inner <> "\n    </attr>\n  </attrs>\n</expr>\n"
            -- What a call with or in the expression is warned of with.
            calledWarning column called = "warning: " <> renderParseWarning (OrAsIdentifier (SrcPos (SourceText stringOrigin) 1 column) called) <> "\n"
        -- A file is read by the path it canonicalizes to, which a
        -- temporary directory behind a symbolic link spells differently.
        fileText <- TE.encodeUtf8 . T.pack <$> canonicalizePath (at "located.nix")
        jsonLiteral <- evalExpr ["--json"] "{ a = 1; b = \"x\"; }"
        jsonThunk <- evalExpr ["--json"] ("{ a = " <> call <> "; }")
        jsonStrict <- evalExpr ["--json", "--strict"] ("{ a = " <> call <> "; b = [ true null ]; }")
        jsonFunction <- evalExpr ["--json"] "x: x"
        jsonThenXml <- evalExpr ["--json", "--xml", "--no-location"] "{ a = 1; }"
        xmlThenJson <- evalExpr ["--xml", "--json"] "{ a = 1; }"
        xmlBare <- evalExpr ["--xml", "--no-location"] "{ a = 1; }"
        xmlLazy <- evalExpr ["--xml", "--no-location"] ("{ a = " <> call <> "; }")
        xmlStrict <- evalExpr ["--xml", "--no-location", "--strict"] ("{ a = " <> call <> "; }")
        xmlPlaced <- evalExpr ["--xml"] "{ a = 1; }"
        xmlFailing <- evalExpr ["--xml", "--no-location", "--strict"] "{ a = 1; b = throw \"x\"; }"
        xmlFile <- evalWith ["--xml", "--strict"] [at "located.nix"]
        rawString <- evalExpr ["--raw"] "\"hi\""
        rawBytes <- evalExpr ["--raw"] ("builtins.readFile " <> nixQuotedPath (at "latin1.bin"))
        rawOutPath <- evalExpr ["--raw", "--strict"] "{ outPath = \"/o\"; }"
        rawInteger <- evalExpr ["--raw"] "1"
        selected <- evalWith ["--json", "-A", "a.b"] ["--expr", "{ a = { c ? 1 }: { b = c + 1; }; }"]
        selectedBeside <- evalWith ["--json", "--file", at "located.nix"] ["a"]
        selectedAterm <- evalWith ["--aterm", "--expr", "{ d = derivation { name = \"x\"; system = \"x86_64-linux\"; builder = \"/b\"; }; }"] ["d"]
        selectedAbsent <- evalWith ["--json", "-A", "b"] ["--expr", "{ a = 1; }"]
        warned <- evalExpr [] "let or = 1; in [ 1 or ]"
        warnedUnbound <- evalExpr [] "[ g or ]"
        warnedArgument <- evalExpr ["--arg", "a", "let or = 1; in [ 1 or ]"] "{ a }: let or = 2; in builtins.length a + builtins.length [ 2 or ]"
        sequence
          [ runTest "--json writes the value's JSON and a newline" $ wrote "{\"a\":1,\"b\":\"x\"}\n" jsonLiteral,
            runTest "--json refuses a value nothing forced, with status 1 and nothing on stdout, and --strict writes it" $
              refusedWith "cannot convert a thunk to JSON" jsonThunk
                `andThen` wrote "{\"a\":2,\"b\":[true,null]}\n" jsonStrict,
            runTest "-A, or an argument beside --file or --expr, selects what is written, each function on the way called" $
              wrote "2\n" selected
                `andThen` wrote "1\n" selectedBeside
                `andThen` (let (code, out, _) = selectedAterm in assertEqual "aterm" (ExitSuccess, True) (code, "Derive(" `BS.isPrefixOf` out))
                `andThen` refusedWith "error: attribute 'b' in selection path 'b' not found" selectedAbsent,
            runTest "--json refuses a function" $ refusedWith "cannot convert a function to JSON" jsonFunction,
            runTest "the last output flag gives the output, and --no-location changes nothing else" $
              wrote (attrDocument "<int value=\"1\" />") jsonThenXml
                `andThen` wrote "{\"a\":1}\n" xmlThenJson,
            runTest "--xml --no-location writes the document with no position" $ wrote (attrDocument "<int value=\"1\" />") xmlBare,
            runTest "--xml writes what nothing forced as unevaluated, and --strict forces it" $
              wrote (attrDocument "<unevaluated />") xmlLazy
                `andThen` wrote (attrDocument "<int value=\"2\" />") xmlStrict,
            runTest "--xml --strict writes the document up to a part that fails, its open elements closed, and exits with status 1" $
              let (code, out, err) = xmlFailing
               in assertEqual
                    "status and stdout"
                    (ExitFailure 1, "<?xml version='1.0' encoding='utf-8'?>\n<expr>\n  <attrs>\n    <attr name=\"a\">\n      <int value=\"1\" />\n    </attr>\n    <attr name=\"b\">\n    </attr>\n  </attrs>\n</expr>\n")
                    (code, out)
                    `andThen` (if "error: x" `BS.isInfixOf` err then Pass else Fail ("stderr " <> bytesText err <> " lacks the failure")),
            runTest "--xml gives an attribute written in an expression its line and column, and no path" $
              wrote "<?xml version='1.0' encoding='utf-8'?>\n<expr>\n  <attrs>\n    <attr column=\"3\" line=\"1\" name=\"a\">\n      <int value=\"1\" />\n    </attr>\n  </attrs>\n</expr>\n" xmlPlaced,
            runTest "--xml gives an attribute and a function written in a file the file's path, line and column" $
              let (code, out, _) = xmlFile
                  placed element = BS.isInfixOf (element <> " path=\"" <> fileText <> "\">") out
               in assertEqual "status" ExitSuccess code
                    `andThen` assertEqual "attribute" True (placed "<attr column=\"3\" line=\"1\" name=\"a\"")
                    `andThen` assertEqual "function" True (placed "<function column=\"7\" line=\"2\""),
            runTest "--raw writes a string with no newline, and the bytes of one that is not UTF-8" $
              wrote "hi" rawString
                `andThen` wrote (BS.pack [0x61, 0xFC, 0x62]) rawBytes
                `andThen` wrote "/o" rawOutPath,
            runTest "--raw refuses a value no string interpolation takes, naming what it was generating" $
              refusedWith "while generating the nix-instantiate output" rawInteger
                `andThen` refusedWith "cannot coerce an integer to a string: 1" rawInteger,
            -- Upstream's parser prints a warning as it reads the source, so
            -- one is on stderr whether the source goes on to give a value
            -- or to fail, and ahead of the failure.  An --arg is read
            -- before the expression it is passed to.
            runTest "a parse warning is written to stderr, ahead of the failure of a source that does not bind" $
              assertEqual "with the value" (ExitSuccess, "[ <CODE> ]\n", calledWarning 18 "1 or") warned
                `andThen` refusedWith (calledWarning 3 "g or" <> "error: undefined variable 'g'\n") warnedUnbound
                `andThen` assertEqual "of an --arg, then of the expression" (ExitSuccess, "2\n", calledWarning 18 "1 or" <> calledWarning 61 "2 or") warnedArgument
          ]
  -- A path literal is a POSIX spelling, which a Windows file's is not.
  pathRuns <-
    if SI.os == "mingw32"
      then [True] <$ putStrLn "  SKIP  --raw writes a path as interpolation writes it: a Windows path is no path literal"
      else bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True root >> BS.writeFile (at "located.nix") "{ a = 1; }\n")
        (forceRemoveIfExists root)
        $ do
          let rawOf expr = runWithBytes exe isolatedEnv ["eval", "--store", at "store", "--raw", "--expr", T.unpack expr] ""
              file = "/. + " <> nixQuotedPath (at "located.nix")
          (_, written, _) <- rawOf file
          (_, interpolated, _) <- rawOf ("\"${" <> file <> "}\"")
          sequence
            [ runTest "--raw writes a path as interpolation writes it, with no newline" $
                assertEqual "as interpolation" interpolated written
                  `andThen` assertEqual "a store path of the file" True ("-located.nix" `BS.isSuffixOf` written)
            ]
  pure (parses <> runs <> pathRuns)

-- ---------------------------------------------------------------------------
-- Tests: a source's line endings
-- ---------------------------------------------------------------------------

-- | A source whose lines end in CRLF through the real CLI, as a file, as
-- standard input, as an import and through scopedImport.  On Windows it
-- evaluates as its LF copy does: the same string, and the same derivation
-- path for a derivation whose script is an indented string.  On any other system an
-- indented string keeps each CR, as upstream's does, so the string differs
-- and so does the derivation.
testSourceLineEndingsCLI :: IO [Bool]
testSourceLineEndingsCLI = do
  putStrLn "cli/source-line-endings"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-source-line-endings"
      at = (root </>)
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let isolatedEnv =
        ("NIX_CONFIG", "substituters =\ntrusted-public-keys =\n")
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH"]) ambient
      -- Each source is its lines joined by the line ending under test.
      stringLines = ["''", "  one", "  two", "''", ""]
      derivationLines =
        [ "derivation {",
          "  name = \"phase\";",
          "  system = \"x86_64-linux\";",
          "  builder = \"/bin/sh\";",
          "  args = [ \"-c\" ''",
          "    echo one",
          "    echo two",
          "  '' ];",
          "}",
          ""
        ]
      withEndings = BS.intercalate
      sources =
        [ ("string-lf.nix", withEndings "\n" stringLines),
          ("string-crlf.nix", withEndings "\r\n" stringLines),
          ("derivation-lf.nix", withEndings "\n" derivationLines),
          ("derivation-crlf.nix", withEndings "\r\n" derivationLines)
        ]
      run command flags target = runWithBytes exe isolatedEnv ([command, "--store", at "store"] ++ flags ++ target)
      evalRaw = run "eval" ["--raw"]
      instantiate = run "instantiate" []
      importing name = ["--expr", "import " <> T.unpack (nixQuotedPath (at name))]
      scopedImporting name = ["--expr", "builtins.scopedImport { } " <> T.unpack (nixQuotedPath (at name))]
      -- What an indented string whose opener a CRLF follows holds where
      -- the CR stays: the opener is no line of its own, so the first line
      -- holds the CR alone, the least indentation is none, and no line is
      -- stripped.
      lfString = "one\ntwo\n"
      crlfString = case currentHost of
        WindowsHost -> lfString
        PosixHost -> "\r\n  one\r\n  two\r\n"
      wrote expected (code, out, _) = assertEqual "status and stdout" (ExitSuccess, expected) (code, out)
      stdoutOf (_, out, _) = out
      statusOf (code, _, _) = code
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root >> traverse_ (\(name, bytes) -> BS.writeFile (at name) bytes) sources)
    (forceRemoveIfExists root)
    $ do
      lfFile <- evalRaw [at "string-lf.nix"] ""
      crlfFile <- evalRaw [at "string-crlf.nix"] ""
      crlfStdin <- evalRaw ["-"] (withEndings "\r\n" stringLines)
      lfImport <- evalRaw (importing "string-lf.nix") ""
      crlfImport <- evalRaw (importing "string-crlf.nix") ""
      crlfScopedImport <- evalRaw (scopedImporting "string-crlf.nix") ""
      lfDerivation <- instantiate [at "derivation-lf.nix"] ""
      crlfDerivation <- instantiate [at "derivation-crlf.nix"] ""
      lfImportedDerivation <- instantiate (importing "derivation-lf.nix") ""
      crlfImportedDerivation <- instantiate (importing "derivation-crlf.nix") ""
      sequence
        [ runTest "a file with LF line endings evaluates as written, whatever the system" $
            wrote lfString lfFile
              `andThen` wrote lfString lfImport,
          runTest "an indented string in a file, in standard input, in an import and in a scopedImport reads a CRLF as the system reads it" $
            wrote crlfString crlfFile
              `andThen` wrote crlfString crlfStdin
              `andThen` wrote crlfString crlfImport
              `andThen` wrote crlfString crlfScopedImport,
          -- The derivation's script is an indented string across line
          -- endings, so on Windows its path is the LF copy's, and elsewhere
          -- it is not.
          runTest "a derivation whose script is an indented string has its LF copy's path only where a CRLF reads as an LF" $
            let derivations = [lfDerivation, crlfDerivation, lfImportedDerivation, crlfImportedDerivation]
             in assertEqual "status" (ExitSuccess <$ derivations) (map statusOf derivations)
                  `andThen` assertEqual "printed" (True <$ derivations) [".drv" `BS.isInfixOf` stdoutOf outcome | outcome <- derivations]
                  `andThen` assertEqual "file" (currentHost == WindowsHost) (stdoutOf lfDerivation == stdoutOf crlfDerivation)
                  `andThen` assertEqual "import" (currentHost == WindowsHost) (stdoutOf lfImportedDerivation == stdoutOf crlfImportedDerivation)
        ]

-- | The line of a failed build's report that says its builder exited with
-- status 1, in the words of the platform the tests run on, before the
-- indentation the command prints it under: 'Test.Harness.exitedReason'.
exitedOneReason :: String
exitedOneReason = T.unpack (exitedReason 1)

-- ---------------------------------------------------------------------------
-- Tests: realising a string's context
-- ---------------------------------------------------------------------------

-- | Import from derivation through the real CLI: a build imports and reads
-- an output it builds and one it substitutes, a value forced before the
-- build reads the same after it, the outputs and what they reference are
-- readable under restrict-eval and pure-eval, @eval --aterm@ builds as
-- @build@ does, @eval@ refuses a derivation it computed in upstream's
-- words, builds an output that may not be substituted and refuses one
-- that may, and reads what a fetcher fetched.
testImportFromDerivationCLI :: IO [Bool]
testImportFromDerivationCLI = withTestShell $ \shell -> do
  putStrLn "cli/import-from-derivation"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-ifd"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnvWith extraConfig =
        ("NIX_CONFIG", noCachesConfig <> extraConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CACHE_HOME", root </> "cache")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CACHE_HOME"]) ambient
      runCLIWith extraConfig args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just (isolatedEnvWith extraConfig)})
          ""
      runCLI = runCLIWith ""
      nixString text = "\"" <> T.replace "${" "\\${" (T.replace "\"" "\\\"" (T.replace "\\" "\\\\" text)) <> "\""
      system = nixString (platformToText currentPlatform)
      derivationOf name script extra =
        "derivation { name = " <> nixString name <> "; system = " <> system <> "; builder = " <> nixString shell <> "; args = [ \"-c\" " <> nixString script <> " ]; " <> hostToolsAttrs <> extra <> " }"
      -- A build of its own makes the file the expression imports and the
      -- one it reads; what the top derivation writes is what it read.
      ifd = derivationOf "ifd-made" "mkdir $out && printf '{ v = \"built\"; }' > $out/default.nix && printf data > $out/data" ""
      topWriting value = derivationOf "ifd-top" "printf %s \"$value\" > $out" ("value = " <> value <> ";")
      -- A value forced before the build and read after it.
      built = T.unpack ("let made = " <> ifd <> "; before = { kept = \"kept\"; }; read = builtins.seq before.kept ((import made).v + builtins.readFile \"${made}/data\"); in " <> topWriting "before.kept + read")
      substitutedBytes = "{ v = \"substituted\"; }" :: BS.ByteString
      fixedAttrs = "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"" <> Hash.bytesToHexText (sha256Digest substitutedBytes) <> "\";"
      substituted = T.unpack ("let fetched = " <> derivationOf "ifd-fetched.nix" "exit 1" fixedAttrs <> "; in " <> topWriting "(import fetched).v")
      readOnly = "import (derivation { name = \"ifd-read-only\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; })"
      -- A build that evaluation starts and that fails: one whose builder
      -- fails, and a fixed output of a hash its derivation does not fix.
      failingBuild = derivationOf "ifd-fails" "exit 1" ""
      mismatchedBuild = derivationOf "ifd-mismatched" "echo x > $out" "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855\";"
      importing derivation = "import (" <> derivation <> ")"
      -- Forced before the derivation is the result, for the commands that
      -- print or build one.
      importedFirst derivation = "builtins.seq (" <> importing derivation <> ") (" <> derivation <> ")"
      -- The file read is in a dependency of the output imported, which the
      -- output's references name: readable only through its closure.  The
      -- output names it by its logical path, which a build in a store kept
      -- elsewhere would rewrite to where it is kept, so the path is put
      -- together from the dependency's base name, which keeps its context.
      dependency = derivationOf "ifd-dependency" "mkdir $out && printf depvalue > $out/value" ""
      reading = derivationOf "ifd-reading" "mkdir $out && printf 'builtins.readFile \"/nix/%s/%s/value\"' store \"$dependencyName\" > $out/default.nix" ("dependencyName = builtins.baseNameOf \"${" <> dependency <> "}\";")
      throughDependency = T.unpack (topWriting ("import (" <> reading <> ")"))
      -- A build of something else adds both derivations, as every
      -- derivation evaluation recorded goes in, and builds neither.
      unsubstitutable = derivationOf "ifd-unsubstitutable" "mkdir $out && printf built-read-only > $out/data" "allowSubstitutes = false;"
      substitutable = derivationOf "ifd-substitutable" "mkdir $out && printf never > $out/data" ""
      -- Two that may be substituted, for evaluations that substitute
      -- nothing: under substitute = false, and under --no-substitute.
      substituteOff = derivationOf "ifd-substitute-off" "mkdir $out && printf built-substitute-off > $out/data" ""
      noSubstitute = derivationOf "ifd-no-substitute" "mkdir $out && printf built-no-substitute > $out/data" ""
      holder = T.unpack ("builtins.seq (" <> unsubstitutable <> ").drvPath (builtins.seq (" <> substitutable <> ").drvPath (builtins.seq (" <> substituteOff <> ").drvPath (builtins.seq (" <> noSubstitute <> ").drvPath (" <> derivationOf "ifd-holder" "printf held > $out" "" <> "))))")
      readData derivation = T.unpack ("builtins.readFile \"${" <> derivation <> "}/data\"")
      -- A derivation the store holds that nothing has built: a build of
      -- something else adds it, as every derivation evaluation recorded
      -- goes in, so the targets below name it by the path it has there.
      stored = derivationOf "ifd-stored" "printf stored > $out" ""
      storedHolder = T.unpack ("builtins.seq (" <> stored <> ").drvPath (" <> derivationOf "ifd-stored-holder" "printf held > $out" "" <> ")")
      storedDrvPath = T.unpack ("(" <> stored <> ").drvPath")
      stage = root </> "stage"
      tarball = root </> "fetched.tar.gz"
      repo = root </> "repo"
      tarProcess =
        (Proc.proc "tar" ["-czf", tarball, "-C", stage, "top"])
          { Proc.env = Just (("COPYFILE_DISABLE", "1") : ambient)
          }
      evalAt store source = runCLI ["eval", "--expr", source, "--store", root </> store]
      lastLineOf err = listToMaybe (reverse (filter (not . T.null) (map T.strip (T.lines (T.pack err)))))
      refusesImport line =
        "error: cannot build '/nix/store/" `T.isPrefixOf` line
          && "-ifd-made.drv^out' during evaluation because the option 'allow-import-from-derivation' is disabled" `T.isSuffixOf` line
      -- A store upstream Nix's database manages, holding the derivation
      -- of substitutable and not its output.
      upstreamRoot = root </> "upstream"
      upstreamStore = upstreamRoot </> "nix" </> "store"
      upstreamDb = upstreamRoot </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
      substitutableDrvPath = T.unpack ("(" <> substitutable <> ").drvPath")
      buildWith extraConfig store source flags = runCLIWith extraConfig (["build", "--expr", source, "--store", root </> store, "--no-out-link"] ++ flags)
      build = buildWith ""
      printed out = listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))
      contentsOf out = maybe (pure Nothing) (fmap Just . BS.readFile) (printed out)
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      narInfoTarget out = "/" <> TE.encodeUtf8 (spHash out) <> ".narinfo"
      substitutedNar = NAR.serialise (NAR.NarRegular False substitutedBytes)
  fetchedOut <- either (fail . show) pure (makeFixedOutputPath "ifd-fetched.nix" "sha256" FlatIngestion (sha256Digest substitutedBytes))
  (trustedKey, fetchedNarInfo) <- either fail pure (signedTestNarInfo fetchedOut [] "nar/fetched.nar" substitutedNar)
  let route target _
        | target == narInfoTarget fetchedOut = Send (httpResponse "200 OK" (TE.encodeUtf8 fetchedNarInfo))
        | target == "/nar/fetched.nar" = Send (httpResponse "200 OK" substitutedNar)
        | otherwise = Send (httpResponse "404 Not Found" "missing")
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        madeRun@(_, madeOut, _) <- build "built" built []
        made <- contentsOf madeOut
        -- The same store, where the outputs are valid now.
        flagOffRun@(flagOffCode, _, flagOffErr) <- build "built" built ["--no-allow-import-from-derivation"]
        configOffRun@(configOffCode, _, configOffErr) <- buildWith "allow-import-from-derivation = false\n" "import-off" built []
        tracedRun@(_, tracedOut, tracedErr) <- buildWith "trace-import-from-derivation = true\n" "traced" built []
        traced <- contentsOf tracedOut
        restrictedRun@(_, restrictedOut, _) <- build "restricted" throughDependency ["--restrict-eval"]
        restricted <- contentsOf restrictedOut
        pureRun@(_, pureOut, _) <- build "pure" throughDependency ["--pure-eval"]
        pureRead <- contentsOf pureOut
        atermRun@(atermCode, atermOut, _) <- runCLI ["eval", "--aterm", "--expr", built, "--store", root </> "aterm"]
        holderRun@(holderCode, _, _) <- build "read-only-build" holder []
        unsubstitutableRun@(_, unsubstitutableOut, _) <- evalAt "read-only-build" (readData unsubstitutable)
        substitutableRun@(substitutableCode, _, substitutableErr) <- evalAt "read-only-build" (readData substitutable)
        substituteOffRun@(_, substituteOffOut, _) <- runCLIWith "substitute = false\n" ["eval", "--expr", readData substituteOff, "--store", root </> "read-only-build"]
        noSubstituteRun@(_, noSubstituteOut, _) <- runCLI ["eval", "--no-substitute", "--expr", readData noSubstitute, "--store", root </> "read-only-build"]
        substituteFlagRun@(substituteFlagCode, _, substituteFlagErr) <- runCLIWith "substitute = false\n" ["eval", "--substitute", "--expr", readData substitutable, "--store", root </> "read-only-build"]
        (_, drvPathOut, _) <- evalAt "upstream-source" substitutableDrvPath
        (_, atermOfSubstitutable, _) <- runCLI ["eval", "--aterm", "--expr", T.unpack substitutable, "--store", root </> "upstream-source"]
        createDirectoryIfMissing True upstreamStore
        createDirectoryIfMissing True (takeDirectory upstreamDb)
        BS.writeFile upstreamDb ""
        forM_ (printed drvPathOut) $ \quoted ->
          BS.writeFile (upstreamStore </> takeFileName (filter (/= '"') quoted)) (BS8.pack (filter (`notElem` ("\r\n" :: String)) atermOfSubstitutable))
        upstreamRun@(upstreamCode, _, upstreamErr) <- runCLI ["eval", "--expr", readData substitutable, "--store", upstreamStore]
        upstreamOffRun@(upstreamOffCode, _, upstreamOffErr) <- runCLIWith "substitute = false\n" ["eval", "--expr", readData substitutable, "--store", upstreamStore]
        -- A target that imports a derivation the store holds, on the
        -- commands that read a target's derivation: evaluation records
        -- none for it.
        storedHolderRun@(storedHolderCode, _, _) <- build "stored-drv" storedHolder []
        (_, storedDrvOut, _) <- evalAt "stored-drv" storedDrvPath
        let storedImport = maybe "" (\quoted -> "import " <> filter (/= '"') quoted) (printed storedDrvOut)
            storedStore = root </> "stored-drv"
        storedTrustRun@(storedTrustCode, storedTrustOut, _) <- runCLI ["trust", "--expr", storedImport, "--store", storedStore]
        directTrustRun@(directTrustCode, directTrustOut, _) <- runCLI ["trust", "--expr", T.unpack stored, "--store", storedStore]
        storedAtermRun@(storedAtermCode, storedAtermOut, _) <- runCLI ["eval", "--aterm", "--expr", storedImport, "--store", storedStore]
        directAtermRun@(directAtermCode, directAtermOut, _) <- runCLI ["eval", "--aterm", "--expr", T.unpack stored, "--store", storedStore]
        storedBuildRun@(storedBuildCode, storedBuildOut, _) <- build "stored-drv" storedImport []
        storedBuilt <- contentsOf storedBuildOut
        -- What eval writes, read-only by default and under --read-write-mode.
        BS.writeFile (root </> "eval-source.txt") "a source\n"
        let pathExpr = T.unpack ("builtins.path { path = " <> nixString (T.pack (root </> "eval-source.txt")) <> "; }")
            toFileExpr = "builtins.toFile \"eval-written\" \"written\""
        computedRun@(computedCode, computedOut, _) <- evalAt "eval-read-only" toFileExpr
        computedStoreMade <- Dir.doesPathExist (root </> "eval-read-only")
        upstreamPathRun@(upstreamPathCode, upstreamPathOut, _) <- runCLI ["eval", "--expr", pathExpr, "--store", upstreamStore]
        upstreamPathWritten <- maybe (pure False) (\line -> Dir.doesPathExist (upstreamStore </> takeFileName (filter (/= '"') line))) (printed upstreamPathOut)
        -- An evaluation that made nothing adds nothing there, and one that
        -- must write is refused.
        nothingMadeRun@(nothingMadeCode, nothingMadeOut, _) <- runCLI ["eval", "--read-write-mode", "--expr", "1", "--store", upstreamStore]
        neededWriteRun@(neededWriteCode, _, _) <- runCLI ["eval", "--read-write-mode", "--expr", toFileExpr, "--store", upstreamStore]
        -- A pinned fetch, then the same fetch with its source gone.
        createDirectoryIfMissing True (root </> "fetch-source")
        BS.writeFile (root </> "fetch-source" </> "eval-pinned") "pinned\n"
        let pinnedExpr = T.unpack ("builtins.fetchurl { url = " <> nixString (fileUrlOf (root </> "fetch-source" </> "eval-pinned")) <> "; sha256 = \"" <> Hash.bytesToHexText (sha256Digest "pinned\n") <> "\"; }")
        firstFetchRun@(_, firstFetchOut, _) <- evalAt "eval-fetching" pinnedExpr
        Dir.removeFile (root </> "fetch-source" </> "eval-pinned")
        secondFetchRun@(secondFetchCode, secondFetchOut, _) <- evalAt "eval-fetching" pinnedExpr
        writtenRun@(writtenCode, writtenOut, _) <- runCLI ["eval", "--read-write-mode", "--expr", toFileExpr, "--store", root </> "eval-read-write"]
        readBackRun@(_, readBackOut, _) <- evalAt "eval-read-write" ("builtins.readFile (" <> toFileExpr <> ")")
        evalBuiltRun@(_, evalBuiltOut, _) <-
          runCLI ["eval", "--read-write-mode", "--expr", T.unpack ("let made = " <> ifd <> "; in (import made).v + builtins.readFile \"${made}/data\""), "--store", root </> "eval-built"]
        evalSubstitutedRun@(_, evalSubstitutedOut, _) <-
          withBinaryCache route $ \base _ ->
            runCLI ["eval", "--read-write-mode", "--substituter", T.unpack base, "--trusted-key", T.unpack trustedKey, "--expr", T.unpack ("(import (" <> derivationOf "ifd-fetched.nix" "exit 1" fixedAttrs <> ")).v"), "--store", root </> "eval-substituted"]
        createDirectoryIfMissing True (stage </> "top")
        BS.writeFile (stage </> "top" </> "default.nix") "{ v = \"from a tarball\"; }\n"
        tarballRun <-
          if SI.os == "mingw32"
            then pure Nothing
            else do
              (tarCode, _, tarErr) <- Proc.readCreateProcessWithExitCode tarProcess ""
              case tarCode of
                ExitFailure _ -> pure (Just (tarCode, "", tarErr))
                ExitSuccess -> Just <$> evalAt "fetching" (T.unpack ("(import \"${builtins.fetchTarball " <> nixString (fileUrlOf tarball) <> "}/default.nix\").v"))
        _ <- makeGitFixture repo [("VERSION", "1.2.3\n")]
        gitRun@(_, gitOut, _) <- evalAt "fetching" (T.unpack ("builtins.readFile \"${builtins.fetchGit { url = " <> nixString (T.pack repo) <> "; }}/VERSION\""))
        substitutedRun@(_, substitutedOut, _) <-
          withBinaryCache route $ \base _ ->
            build "substituted" substituted ["--substituter", T.unpack base, "--trusted-key", T.unpack trustedKey]
        fetched <- contentsOf substitutedOut
        refusedRun@(refusedCode, _, refusedErr) <- runCLI ["eval", "--expr", readOnly, "--store", root </> "read-only"]
        readOnlyStoreMade <- Dir.doesPathExist (root </> "read-only")
        -- The commands that evaluate and start a build, and the build's
        -- failure exits each with its status.
        let failingRun command source store = runCLI (command ++ ["--expr", T.unpack source, "--store", root </> store])
        ifdEvalRun@(ifdEvalCode, _, ifdEvalErr) <- failingRun ["eval", "--read-write-mode"] (importing failingBuild) "ifd-fails-eval"
        ifdTriedRun@(ifdTriedCode, _, ifdTriedErr) <- failingRun ["eval", "--read-write-mode"] ("builtins.tryEval (" <> importing failingBuild <> ")") "ifd-fails-tried"
        ifdAtermRun@(ifdAtermCode, _, _) <- failingRun ["eval", "--aterm"] (importedFirst failingBuild) "ifd-fails-aterm"
        ifdBuildRun@(ifdBuildCode, _, _) <- failingRun ["build", "--no-out-link"] (importedFirst failingBuild) "ifd-fails-build"
        ifdMismatchedRun@(ifdMismatchedCode, _, ifdMismatchedErr) <- failingRun ["eval", "--read-write-mode"] (importing mismatchedBuild) "ifd-mismatched"
        let lastLine = lastLineOf refusedErr
        sequence
          [ runTest "build imports and reads an output it builds, and a value forced before the build reads the same after it" $
              if made == Just "keptbuiltdata" then Pass else Fail (outcome madeRun),
            -- realiseContext refuses before it builds, once the paths are
            -- valid (primops.cc), naming the first Built element as
            -- upstream renders it (DerivedPath::Built::to_string in
            -- derived-path.cc).
            runTest "--no-allow-import-from-derivation refuses an import from a derivation whose output is valid, in upstream's words" $
              if flagOffCode == ExitFailure 1 && maybe False refusesImport (lastLineOf flagOffErr) then Pass else Fail (outcome flagOffRun),
            runTest "allow-import-from-derivation = false in NIX_CONFIG refuses an import from a derivation before anything is built" $
              if configOffCode == ExitFailure 1 && maybe False refusesImport (lastLineOf configOffErr) && not ("building '" `isInfixOf` configOffErr)
                then Pass
                else Fail (outcome configOffRun),
            -- The warning comes before the build (realiseContext in
            -- primops.cc at 2.34.9), so it precedes the build's own lines.
            runTest "trace-import-from-derivation in NIX_CONFIG warns of the import, naming its output, before the build" $
              case break (\line -> "building '/nix/store/" `isPrefixOf` line && "-ifd-made.drv'..." `isSuffixOf` line) (lines (filter (/= '\r') tracedErr)) of
                (before, _ : _)
                  | traced == Just "keptbuiltdata",
                    any (\line -> "warning: built '/nix/store/" `isPrefixOf` line && "-ifd-made.drv^out' during evaluation due to an import from derivation" `isSuffixOf` line) before ->
                      Pass
                _ -> Fail (outcome tracedRun),
            runTest "build imports an output a cache holds, and runs no builder for it" $
              if fetched == Just "substituted" then Pass else Fail (outcome substitutedRun),
            runTest "an output built during evaluation, and a file in what it references, are readable under restrict-eval" $
              if restricted == Just "depvalue" then Pass else Fail (outcome restrictedRun),
            runTest "an output built during evaluation, and a file in what it references, are readable under pure-eval" $
              if pureRead == Just "depvalue" then Pass else Fail (outcome pureRun),
            runTest "eval --aterm adds and builds what an import from derivation names, as plain nix-instantiate does" $
              if atermCode == ExitSuccess && "keptbuiltdata" `T.isInfixOf` T.pack atermOut then Pass else Fail (outcome atermRun),
            -- Upstream's read-only evaluation refuses a substitution and
            -- builds an output that may not be substituted
            -- (PathSubstitutionGoal::init in substitution-goal.cc at
            -- 2.24.9, PathSubstitutionGoal::substitute at 2.36.0, and
            -- DerivationGoal::haveDerivation in derivation-goal.cc).
            runTest "eval builds an output of a derivation the store holds that may not be substituted, and reads it" $
              if holderCode == ExitSuccess && printed unsubstitutableOut == Just "\"built-read-only\"" then Pass else Fail (outcome holderRun <> "; " <> outcome unsubstitutableRun),
            runTest "eval refuses to substitute an output of a derivation the store holds, in upstream's words" $
              case lastLineOf substitutableErr of
                Just line
                  | substitutableCode == ExitFailure 1,
                    "error: cannot substitute path '/nix/store/" `T.isPrefixOf` line,
                    "-ifd-substitutable' - no write access to the Nix store" `T.isSuffixOf` line ->
                      Pass
                _ -> Fail (outcome substitutableRun),
            -- Under substitute = false upstream starts no substitution for
            -- the output, so nothing refuses it and the output is built
            -- (DerivationGoal::haveDerivation in derivation-goal.cc).
            runTest "eval under substitute = false in NIX_CONFIG builds an output of a derivation the store holds, and reads it" $
              if printed substituteOffOut == Just "\"built-substitute-off\"" then Pass else Fail (outcome substituteOffRun),
            runTest "eval --no-substitute builds an output of a derivation the store holds, and reads it" $
              if printed noSubstituteOut == Just "\"built-no-substitute\"" then Pass else Fail (outcome noSubstituteRun),
            runTest "eval --substitute over substitute = false refuses to substitute an output, in upstream's words" $
              case lastLineOf substituteFlagErr of
                Just line
                  | substituteFlagCode == ExitFailure 1,
                    "error: cannot substitute path '/nix/store/" `T.isPrefixOf` line,
                    "-ifd-substitutable' - no write access to the Nix store" `T.isSuffixOf` line ->
                      Pass
                _ -> Fail (outcome substituteFlagRun),
            -- Upstream's substitution goal refuses before anything is built
            -- or written (PathSubstitutionGoal::init in substitution-goal.cc
            -- at 2.24.9, PathSubstitutionGoal::substitute at 2.36.0), so the
            -- store's own refusal is never reached.
            runTest "eval refuses to substitute an output in a store upstream Nix manages in upstream's words, before refusing the store" $
              case lastLineOf upstreamErr of
                Just line
                  | upstreamCode == ExitFailure 1,
                    "error: cannot substitute path '/nix/store/" `T.isPrefixOf` line,
                    "-ifd-substitutable' - no write access to the Nix store" `T.isSuffixOf` line ->
                      Pass
                _ -> Fail (outcome upstreamRun),
            -- With no substitution to refuse, the build that follows is
            -- refused, as one in that store always is.
            runTest "eval under substitute = false in a store upstream Nix manages refuses the build of an output, as the store refuses any" $
              if upstreamOffCode == ExitFailure 1 && "upstream Nix's database '" `isInfixOf` upstreamOffErr && not ("cannot substitute path" `isInfixOf` upstreamOffErr)
                then Pass
                else Fail (outcome upstreamOffRun),
            -- nix-instantiate --eval computes these paths without writing
            -- them (prim_toFile and addPath in primops.cc).
            runTest "eval prints a toFile result's path and makes no store" $
              if computedCode == ExitSuccess && printed computedOut == printed writtenOut && not computedStoreMade then Pass else Fail (outcome computedRun <> "; " <> outcome writtenRun),
            runTest "eval prints a builtins.path copy's path in a store upstream Nix manages, writing nothing there" $
              case printed upstreamPathOut of
                Just line
                  | upstreamPathCode == ExitSuccess,
                    "\"/nix/store/" `isPrefixOf` line,
                    "-eval-source.txt\"" `isSuffixOf` line,
                    not upstreamPathWritten ->
                      Pass
                _ -> Fail (outcome upstreamPathRun),
            runTest "eval --read-write-mode that makes nothing adds nothing, so a store upstream Nix manages refuses nothing" $
              if nothingMadeCode == ExitSuccess && printed nothingMadeOut == Just "1" then Pass else Fail (outcome nothingMadeRun),
            runTest "eval --read-write-mode that must write in a store upstream Nix manages is refused" $
              if neededWriteCode == ExitFailure 1 then Pass else Fail (outcome neededWriteRun),
            -- Upstream's local store adds a fetch as it lands, in any mode
            -- (downloadFile in tarball.cc), so its next evaluation takes the
            -- pinned fetch's early exit (fetch in fetchTree.cc).
            runTest "eval registers what a pinned fetch writes, so a second eval of it needs no source" $
              if secondFetchCode == ExitSuccess && isJust (printed firstFetchOut) && printed secondFetchOut == printed firstFetchOut
                then Pass
                else Fail (outcome firstFetchRun <> "; " <> outcome secondFetchRun),
            -- Upstream's read-write evaluation adds what it makes as it goes
            -- (prim_toFile in primops.cc), so a later evaluation finds it
            -- valid.
            runTest "eval --read-write-mode writes and registers a toFile result, which a read-only eval then reads" $
              if writtenCode == ExitSuccess && printed readBackOut == Just "\"written\"" then Pass else Fail (outcome writtenRun <> "; " <> outcome readBackRun),
            runTest "eval --read-write-mode imports and reads an output it builds" $
              if printed evalBuiltOut == Just "\"builtdata\"" then Pass else Fail (outcome evalBuiltRun),
            runTest "eval --read-write-mode imports an output a cache holds, through --substituter and --trusted-key" $
              if printed evalSubstitutedOut == Just "\"substituted\"" then Pass else Fail (outcome evalSubstitutedRun),
            runTest "eval imports a fetchTarball result through its context" $
              case tarballRun of
                Nothing -> Pass
                Just run@(_, tarballOut, _) -> if printed tarballOut == Just "\"from a tarball\"" then Pass else Fail (outcome run),
            runTest "eval reads a fetchGit result through its context" $
              if printed gitOut == Just "\"1.2.3\\n\"" then Pass else Fail (outcome gitRun),
            -- Upstream's realiseContext starts the build with nothing
            -- between it and the command's exit that catches its failure,
            -- which carries the status of the build, as the worker gives
            -- it; tryEval catches only an assertion.
            runTest "a build that evaluation starts and that fails exits with the status a failed build exits with, from eval, eval --aterm and build" $
              assertEqual "eval" (ExitFailure 100) ifdEvalCode
                `andThen` assertEqual ("report: " <> outcome ifdEvalRun) True (exitedOneReason `isInfixOf` ifdEvalErr)
                `andThen` assertEqual ("eval --aterm: " <> outcome ifdAtermRun) (ExitFailure 100) ifdAtermCode
                `andThen` assertEqual ("build: " <> outcome ifdBuildRun) (ExitFailure 100) ifdBuildCode
                `andThen` assertEqual ("fixed output: " <> outcome ifdMismatchedRun) (ExitFailure 102, True) (ifdMismatchedCode, "hash mismatch in fixed-output derivation '" `isInfixOf` ifdMismatchedErr),
            runTest "builtins.tryEval does not catch the failure of a build that evaluation starts" $
              assertEqual ("tryEval: " <> outcome ifdTriedRun) (ExitFailure 100, True) (ifdTriedCode, exitedOneReason `isInfixOf` ifdTriedErr),
            runTest "build builds a derivation the store holds, which an import names" $
              if storedHolderCode == ExitSuccess && storedBuildCode == ExitSuccess && storedBuilt == Just "stored"
                then Pass
                else Fail (outcome storedHolderRun <> "; " <> outcome storedBuildRun),
            runTest "trust reads the graph of a derivation the store holds as it reads the one evaluation made" $
              if storedTrustCode == ExitSuccess && directTrustCode == ExitSuccess && storedTrustOut == directTrustOut
                then Pass
                else Fail (outcome storedTrustRun <> "; " <> outcome directTrustRun),
            runTest "eval --aterm prints a derivation the store holds as it prints the one evaluation made" $
              if storedAtermCode == ExitSuccess && directAtermCode == ExitSuccess && not (null storedAtermOut) && storedAtermOut == directAtermOut
                then Pass
                else Fail (outcome storedAtermRun <> "; " <> outcome directAtermRun),
            runTest "eval refuses an import from a derivation in upstream's words, under its line of context, and makes no store" $
              case lastLine of
                Just line
                  | refusedCode == ExitFailure 1,
                    "error: path '/nix/store/" `T.isPrefixOf` line,
                    "-ifd-read-only.drv' is not valid" `T.isSuffixOf` line,
                    "while realising the context of path '/nix/store/" `T.isInfixOf` T.pack refusedErr,
                    not readOnlyStoreMade ->
                      Pass
                _ -> Fail (outcome refusedRun)
          ]
    )

-- | @builtins.storePath@ and @builtins.appendContext@ through the real
-- CLI: under @build@ and @eval --read-write-mode@ each makes the path it
-- names valid during evaluation, substituting it from a cache that holds
-- it and failing in upstream's words when none does, and a read-only
-- @eval@ does neither, as upstream's do unless its store is read-only
-- (@prim_storePath@ in primops.cc and @prim_appendContext@ in
-- context.cc, at 2.36.0).
testEnsurePathCLI :: IO [Bool]
testEnsurePathCLI = do
  putStrLn "cli/ensure-path"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-ensure-path"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CACHE_HOME", root </> "cache")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CACHE_HOME"]) ambient
      runCLI args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv})
          ""
      cachedBytes = "held by a cache\n" :: BS.ByteString
      cachedNar = NAR.serialise (NAR.NarRegular False cachedBytes)
      quoted path = "\"" <> T.unpack (storePathToText defaultStoreDir path) <> "\""
      storePathOf path = "builtins.storePath " <> quoted path
      appending path = "builtins.appendContext " <> quoted path <> " { " <> quoted path <> " = { path = true; }; }"
      dependingOn source = "derivation { name = \"ensure-dependent\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; src = " <> source <> "; }"
      readThrough source = "builtins.readFile (" <> source <> ")"
      evalIn store flags source = runCLI (["eval"] ++ flags ++ ["--expr", source, "--store", root </> store])
      lastLineOf err = listToMaybe (reverse (filter (not . T.null) (map T.strip (T.lines (T.pack err)))))
      printed out = listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
  absent <- either (fail . show) pure (makeFixedOutputPath "ensure-absent" "sha256" FlatIngestion (sha256Digest "no cache holds this\n"))
  cached <- either (fail . show) pure (makeFixedOutputPath "ensure-cached" "sha256" FlatIngestion (sha256Digest cachedBytes))
  (trustedKey, cachedNarInfo) <- either fail pure (signedTestNarInfo cached [] "nar/cached.nar" cachedNar)
  let referrer = StorePath (T.replicate 32 "r") "ensure-referrer"
  (_, referrerNarInfo) <- either fail pure (signedTestNarInfo referrer [cached] "nar/referrer.nar" (NAR.serialise (NAR.NarRegular False "references a path\n")))
  let route target _
        | target == "/" <> TE.encodeUtf8 (spHash cached) <> ".narinfo" = Send (httpResponse "200 OK" (TE.encodeUtf8 cachedNarInfo))
        | target == "/nar/cached.nar" = Send (httpResponse "200 OK" cachedNar)
        | otherwise = Send (httpResponse "404 Not Found" "missing")
      -- The cache holds the referrer too, and fails to deliver the NAR of
      -- the path it references.
      referenceFailing target requests
        | target == "/" <> TE.encodeUtf8 (spHash referrer) <> ".narinfo" = Send (httpResponse "200 OK" (TE.encodeUtf8 referrerNarInfo))
        | target == "/nar/cached.nar" = Send (httpResponse "501 Not Implemented" "")
        | otherwise = route target requests
      cacheFlags base = ["--substituter", T.unpack base, "--trusted-key", T.unpack trustedKey]
      unobtainable = "error: path '" <> storePathToText defaultStoreDir absent <> "' is required, but there is no substituter that can build it"
      unrealised = "error: some references of path '" <> storePathToText defaultStoreDir referrer <> "' could not be realised"
      refusedAbsent run@(code, _, err) = case lastLineOf err of
        Just line | code == ExitFailure 1, line == unobtainable -> Pass
        _ -> Fail (outcome run)
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        storedRun <- evalIn "read-write" ["--read-write-mode"] (storePathOf absent)
        appendedRun <- evalIn "read-write" ["--read-write-mode"] (appending absent)
        builtRuns <- traverse (\source -> runCLI ["build", "--no-out-link", "--expr", dependingOn source, "--store", root </> "build"]) [storePathOf absent, appending absent]
        (readOnlyRuns, readOnlyRequests) <-
          withBinaryCache route $ \base requests ->
            (,) <$> traverse (evalIn "read-only" (cacheFlags base)) [storePathOf absent, appending absent, storePathOf cached] <*> requests
        readOnlyStoreMade <- Dir.doesPathExist (root </> "read-only")
        substitutedRuns <-
          withBinaryCache route $ \base _ ->
            traverse
              (\(store, source) -> evalIn store ("--read-write-mode" : cacheFlags base) (readThrough source))
              [("substituted-by-storepath", storePathOf cached), ("substituted-by-appendcontext", appending cached)]
        referenceFailedRun <- withBinaryCache referenceFailing $ \base _ -> evalIn "reference-failed" ("--read-write-mode" : cacheFlags base) (storePathOf referrer)
        sequence
          [ runTest "eval --read-write-mode fails storePath of a path no cache holds during evaluation, in upstream's words" (refusedAbsent storedRun),
            runTest "eval --read-write-mode fails appendContext naming a path no cache holds during evaluation, in upstream's words" (refusedAbsent appendedRun),
            runTest "build fails evaluating a derivation that depends on a storePath or an appendContext no cache holds, in upstream's words" (allFailures (map refusedAbsent builtRuns)),
            runTest "eval returns storePath and appendContext of a path the store does not hold, asks no cache and makes no store" $
              case readOnlyRuns of
                [(ExitSuccess, storedOut, _), (ExitSuccess, appendedOut, _), (ExitSuccess, cachedOut, _)]
                  | printed storedOut == Just (quoted absent),
                    printed appendedOut == Just (quoted absent),
                    printed cachedOut == Just (quoted cached),
                    null readOnlyRequests,
                    not readOnlyStoreMade ->
                      Pass
                runs -> Fail (T.intercalate "; " (map outcome runs) <> "; requests=" <> T.pack (show readOnlyRequests)),
            runTest "eval --read-write-mode substitutes the path storePath and appendContext name from a cache before they return" $
              if map (\(_, out, _) -> printed out) substitutedRuns == replicate 2 (Just "\"held by a cache\\n\"")
                then Pass
                else Fail (T.intercalate "; " (map outcome substitutedRuns)),
            runTest "eval --read-write-mode fails storePath of a path whose reference's NAR the cache fails to deliver, in upstream's words for references that could not be realised" $
              case referenceFailedRun of
                (ExitFailure 1, _, err) | lastLineOf err == Just unrealised -> Pass
                run -> Fail (outcome run)
          ]
    )

-- | @build --dry-run@: that the flag is @build@'s alone, the lines a plan
-- is printed in, and through the real CLI against a cache that holds one
-- input, that it prints them on stderr alone, writes the derivations to
-- the store, and makes no output, no link and no download, that it asks
-- about each output on its own, that it names a path there is no way to
-- make, and that it says nothing of an output that is valid.
testBuildDryRunCLI :: IO [Bool]
testBuildDryRunCLI = do
  putStrLn "cli/build-dry-run"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-build-dry-run"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      runCLI args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv})
          ""
      fetchedBytes = "held by a cache\n" :: BS.ByteString
      fetchedNar = NAR.serialise (NAR.NarRegular False fetchedBytes)
      fetchedHash = "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"" <> Hash.bytesToHexText (sha256Digest fetchedBytes) <> "\"; "
      failing name extra = "derivation { name = \"" <> name <> "\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"exit 1\" ]; " <> extra <> "}"
      expression =
        T.unpack
          ( "let fetched = "
              <> failing "dry-fetched" fetchedHash
              <> "; input = "
              <> failing "dry-input" ""
              <> "; in "
              <> failing "dry-top" "inherit fetched input; "
          )
      storeDir = root </> "store"
      linkDir = root </> "links"
      -- What the store holds of these derivations, but for the lock files
      -- it keeps beside its paths on some systems.
      heldNames entries = sort [name | name <- map (afterHash . T.pack) entries, "dry-" `T.isPrefixOf` name, not (".lock" `T.isSuffixOf` name)]
      -- What follows the hash in a store path's name.
      afterHash = T.drop 1 . T.dropWhile (/= '-')
      unhashed line = maybe line (("  " <>) . afterHash) (T.stripPrefix "  /nix/store/" line)
      -- The lines of stderr, each store path in them by its name.
      reported err = map unhashed (T.lines (T.filter (/= '\r') (T.pack err)))
      fetchedLine nar = "this path will be fetched (0.0 KiB download, " <> renderSize (toInteger (BS.length nar)) <> " unpacked):"
      inFreshRoot = bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True linkDir) (forceRemoveIfExists root)
      dryRun base key expr flags =
        runCLI (["build", "--dry-run", "--expr", expr, "--store", storeDir, "--out-link", linkDir </> "result", "--substituter", T.unpack base, "--trusted-key", T.unpack key] ++ flags)
      -- A check given the address of a cache that holds these paths and the
      -- key that signs them.
      againstPaths entries check = case servedPaths entries of
        Left failure -> pure (Fail (T.pack failure))
        Right (key, answer) -> withBinaryCache (\target _ -> answer target) (\base _ -> check base key)
      parsed = fmap Cli.optCommand . Cli.parseArgs
      buildOf = Cli.CmdBuild (Cli.FromSource (Cli.TargetExpr "1") Nothing) (Cli.OutLinkAt "result")
      nothingMissing = MissingPaths {mpBuild = Set.empty, mpSubstitute = Set.empty, mpUnknown = Set.empty, mpDownloadSize = 0, mpNarSize = 0}
      early = StorePath (T.replicate 32 "0")
      late = StorePath (T.replicate 32 "1")
  fetchedOut <- either (fail . show) pure (makeFixedOutputPath "dry-fetched" "sha256" FlatIngestion (sha256Digest fetchedBytes))
  (trustedKey, fetchedNarInfo) <- either fail pure (signedTestNarInfo fetchedOut [] "nar/fetched.nar" fetchedNar)
  let route target _
        | target == "/" <> TE.encodeUtf8 (spHash fetchedOut) <> ".narinfo" = Send (httpResponse "200 OK" (TE.encodeUtf8 fetchedNarInfo))
        | target == "/nar/fetched.nar" = Send (httpResponse "200 OK" fetchedNar)
        | otherwise = Send (httpResponse "404 Not Found" "missing")
  sequence
    [ runTest "--dry-run is a flag of build, before its target or after it, and not of bundle" $
        assertEqual "without it" (Right (buildOf Gen.MakeChanges)) (parsed ["build", "--expr", "1"])
          `andThen` assertEqual "before the target" (Right (buildOf Gen.DryRun)) (parsed ["build", "--dry-run", "--expr", "1"])
          `andThen` assertEqual "after the target" (Right (buildOf Gen.DryRun)) (parsed ["build", "--expr", "1", "--dry-run"])
          `andThen` assertEqual "bundle" (Left "unknown bundle flag: --dry-run") (parsed ["bundle", "--expr", "1", "--dry-run"]),
      runTest "one derivation to build and one path to download are each said in the singular" $
        assertEqual
          "lines"
          ( Right
              [ "this derivation will be built:",
                "  /nix/store/00000000000000000000000000000000-made.drv",
                "this path will be fetched (1.5 KiB download, 3.0 MiB unpacked):",
                "  /nix/store/11111111111111111111111111111111-taken"
              ]
          )
          (missingLines Map.empty nothingMissing {mpBuild = Set.singleton (early "made.drv"), mpSubstitute = Set.singleton (late "taken"), mpDownloadSize = 1536, mpNarSize = 3 * 1024 * 1024}),
      runTest "several are counted, a derivation after the one it references, downloads by name, and paths nothing makes by path" $
        assertEqual
          "lines"
          ( Right
              [ "these 2 derivations will be built:",
                "  /nix/store/11111111111111111111111111111111-input.drv",
                "  /nix/store/00000000000000000000000000000000-top.drv",
                "these 2 paths will be fetched (0.0 KiB download, 0.0 KiB unpacked):",
                "  /nix/store/11111111111111111111111111111111-alpha",
                "  /nix/store/00000000000000000000000000000000-beta",
                "don't know how to build these paths:",
                "  /nix/store/00000000000000000000000000000000-unknown-b",
                "  /nix/store/11111111111111111111111111111111-unknown-a"
              ]
          )
          ( missingLines
              (Map.singleton (early "top.drv") (Set.singleton (late "input.drv")))
              nothingMissing
                { mpBuild = Set.fromList [early "top.drv", late "input.drv"],
                  mpSubstitute = Set.fromList [early "beta", late "alpha"],
                  mpUnknown = Set.fromList [late "unknown-a", early "unknown-b"]
                }
          ),
      runTest "a build with nothing to do has no line" $
        assertEqual "lines" (Right []) (missingLines Map.empty nothingMissing),
      runTestM "every derivation to build is listed once, after each of the others it references" $
        quickCheckPasses (QC.forAll genBuildReferences (listedAfterReferences nothingMissing)),
      runTestM "build --dry-run says what it would build and download on stderr alone, with --check too, writes the derivations, and makes no output, no link and no download" . inFreshRoot $
        withBinaryCache route $ \base requests -> do
          planned@(code, out, err) <- dryRun base trustedKey expression []
          checked <- dryRun base trustedKey expression ["--check"]
          held <- Dir.listDirectory storeDir
          links <- Dir.listDirectory linkDir
          asked <- requests
          pure $
            assertEqual "status and stdout" (ExitSuccess, "") (code, out)
              `andThen` assertEqual
                "stderr"
                [ "these 2 derivations will be built:",
                  "  dry-input.drv",
                  "  dry-top.drv",
                  fetchedLine fetchedNar,
                  "  dry-fetched"
                ]
                (reported err)
              `andThen` assertEqual "with --check" planned checked
              `andThen` assertEqual "in the store" ["dry-fetched.drv", "dry-input.drv", "dry-top.drv"] (heldNames held)
              `andThen` assertEqual "links" [] links
              `andThen` assertEqual "requests for anything but a narinfo" [] (filter (not . (".narinfo" `BS.isSuffixOf`)) asked),
      runTestM "build --dry-run of two outputs of one derivation, of which a cache holds one, downloads that one and builds the derivation for the other" . inFreshRoot $ do
        let pair = failing "dry-pair" "outputs = [ \"out\" \"dev\" ]; "
        (_, printed, evalErr) <- runCLI ["eval", "--store", storeDir, "--raw", "--expr", T.unpack ("(" <> pair <> ").outPath")]
        case parseStorePathBaseName (T.takeWhileEnd (`notElem` ['/', '\\']) (T.pack printed)) of
          Nothing -> pure (Fail ("no store path: " <> T.pack (printed <> evalErr)))
          Just pairOut -> againstPaths [(pairOut, [])] $ \base key -> do
            (code, out, err) <- dryRun base key (T.unpack ("let pair = " <> pair <> "; in [ pair pair.dev ]")) []
            pure $
              assertEqual "status and stdout" (ExitSuccess, "") (code, out)
                `andThen` assertEqual "stderr" ["this derivation will be built:", "  dry-pair.drv", fetchedLine (servedNar pairOut), "  dry-pair"] (reported err),
      runTestM "build --dry-run names a path there is no way to make, and exits 0" . inFreshRoot $
        againstPaths [(fetchedOut, [early "dry-lacking"])] $ \base key -> do
          (code, out, err) <- dryRun base key (T.unpack (failing "dry-fetched" fetchedHash)) []
          pure $
            assertEqual "status and stdout" (ExitSuccess, "") (code, out)
              `andThen` assertEqual "stderr" [fetchedLine (servedNar fetchedOut), "  dry-fetched", "don't know how to build these paths:", "  dry-lacking"] (reported err),
      runTestM "build --dry-run of an output that is valid already prints nothing" . inFreshRoot $ do
        let staged = root </> "staged"
        BS.writeFile staged fetchedBytes
        bracket (openStore testLogger (StoreDir storeDir)) closeStore $ \store -> addToStore store staged fetchedOut Nothing []
        againstPaths [(fetchedOut, [])] $ \base key ->
          assertEqual "status, stdout and stderr" (ExitSuccess, "", "") <$> dryRun base key (T.unpack (failing "dry-fetched" fetchedHash)) []
    ]

-- | Derivations to build, each with the references it has: some of those
-- made before it, whatever the order of their paths, and one that is not
-- to be built.
genBuildReferences :: QC.Gen (Map.Map StorePath (Set.Set StorePath))
genBuildReferences = do
  shuffled <- QC.shuffle "0123456789"
  count <- QC.choose (1, length shuffled)
  let built = [StorePath (T.replicate 32 (T.singleton digit)) "generated.drv" | digit <- take count shuffled]
      outside = StorePath (T.replicate 32 "z") "outside.drv"
      referencing (position, path) = (,) path . Set.fromList . (outside :) <$> QC.sublistOf (take position built)
  Map.fromList <$> traverse referencing (zip [0 ..] built)

-- | Whether the lines for these derivations to build hold each once, after
-- those it references that are listed too.
listedAfterReferences :: MissingPaths -> Map.Map StorePath (Set.Set StorePath) -> QC.Property
listedAfterReferences nothingMissing references = case missingLines references nothingMissing {mpBuild = Map.keysSet references} of
  Left failure -> QC.counterexample (T.unpack failure) False
  Right report ->
    let listed = drop 1 report
        lineOf path = "  " <> storePathToText defaultStoreDir path
        position = Map.fromList (zip listed [0 :: Int ..])
        follows path reference = case (Map.lookup (lineOf reference) position, Map.lookup (lineOf path) position) of
          (Just earlier, Just later) -> earlier < later
          _ -> True
     in QC.conjoin
          [ QC.counterexample "each once" (sort listed QC.=== sort (map lineOf (Map.keys references))),
            QC.counterexample "references first" (and [follows path reference | (path, named) <- Map.toList references, reference <- Set.toList named])
          ]

-- | @build --check@ and @keep-failed@ through the real CLI, which the
-- tests of the build itself cannot show: that the flags and the setting
-- reach the build, that a check which passes prints the path a build
-- prints, that one which finds a difference exits with upstream's status
-- for it, and what a build that fails keeps and names on stderr.
testCheckCLI :: IO [Bool]
testCheckCLI = withTestShell $ \shell -> do
  putStrLn "cli/check"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-check"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv configText =
        ("NIX_CONFIG", noCachesConfig <> configText)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      runCLIWith configText args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just (isolatedEnv configText)})
          ""
      nixString text = "\"" <> T.replace "${" "\\${" (T.replace "\"" "\\\"" (T.replace "\\" "\\\\" text)) <> "\""
      expression name script = expressionWith name script ""
      expressionWith name script extra =
        T.unpack
          ( "derivation { name = "
              <> nixString name
              <> "; system = builtins.currentSystem; builder = "
              <> nixString shell
              <> "; args = [ \"-c\" "
              <> nixString script
              <> " ]; "
              <> extra
              <> "}"
          )
      -- A fixed output that must be empty.
      emptyFixed = "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855\"; "
      -- Its output holds its own path, which a rebuild beside the valid
      -- output writes as the scratch path and the check rewrites.
      same = expression "check-same" "echo $out > $out"
      -- Its output holds the hash of its own path cut in two, where no
      -- rewrite of the whole hash reaches it, so a rebuild at a scratch
      -- path comes out different.
      differing =
        expression
          "check-differs"
          "stem=${out%-check-differs}; front=${stem%????????????????}; printf '%s\\n%s\\n' \"$front\" \"${stem#\"$front\"}\" > \"$out\""
      -- It has two outputs, the second selected by its attribute.
      pair = expressionWith "check-pair" "echo out > $out; echo dev > $dev" "outputs = [ \"out\" \"dev\" ]; "
      pairDev = "(" <> pair <> ").dev"
      -- It leaves a file where it works, then fails.
      failing = expression "keep-failed" "echo left > left; exit 1"
      -- A fixed-output derivation whose builder fails, and one whose
      -- output is not the one its hash fixes.
      fixedFailing = expressionWith "fixed-failing" "exit 1" emptyFixed
      fixedMismatched = expressionWith "fixed-mismatched" "echo x > $out" emptyFixed
      -- A derivation whose one input's builder fails.
      dependent =
        "let input = "
          <> expression "dependency-fails" "exit 1"
          <> "; in "
          <> expressionWith "dependent" "echo built > $out" "inherit input; "
      buildWith configText source store flags = runCLIWith configText (["build", "--expr", source, "--store", root </> store, "--no-out-link"] ++ flags)
      build = buildWith ""
      printed out = listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      stderrLines err = lines (filter (/= '\r') err)
      -- Each report that a derivation cannot be built, as its first line
      -- and its second.
      cannotBuild err = [(line, reason) | (line, reason) <- zip (stderrLines err) (drop 1 (stderrLines err)), "error: Cannot build '" `isPrefixOf` line]
      -- The directories upstream's note names, in the order it names them.
      keptDirs err = [dir | line <- stderrLines err, Just quoted <- [stripPrefix "note: keeping build directory \"" line], Just dir <- [stripSuffix "\"" quoted]]
      stripSuffix suffix text = reverse <$> stripPrefix (reverse suffix) (reverse text)
      -- What the builder left in the directory a note names, if it is
      -- there.
      leftIn dir = do
        present <- Dir.doesFileExist (dir </> "left")
        if present then Just <$> BS.readFile (dir </> "left") else pure Nothing
      buildsUnder store = do
        let builds = root </> store </> ".nova-nix" </> "builds"
        present <- doesDirectoryExist builds
        if present then Dir.listDirectory builds else pure []
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        sameBuilt@(_, sameOut, _) <- build same "same" []
        sameChecked@(sameCode, sameCheckedOut, sameErr) <- build same "same" ["--check"]
        unbuilt@(unbuiltCode, _, unbuiltErr) <- build same "unbuilt" ["--check"]
        differingBuilt@(_, differingOut, _) <- build differing "differing" []
        differingChecked@(differingCode, _, differingErr) <- build differing "differing" ["--check"]
        keptChecked@(keptCode, _, keptErr) <- build differing "differing" ["--check", "--keep-failed"]
        keptRebuild <- traverse (\path -> Dir.doesPathExist (path <> ".check")) (printed differingOut)
        pairDevBuilt@(_, pairDevOut, _) <- build pairDev "pair" []
        pairDeleted@(pairDeletedCode, _, _) <- maybe (pure (ExitFailure 1, "", "no path printed")) (\path -> runCLIWith "" ["store", "delete", "--store", root </> "pair", path]) (printed pairDevOut)
        pairChecked@(pairCode, pairCheckedOut, _) <- build pair "pair" ["--check"]
        pairDevChecked@(pairDevCode, _, pairDevErr) <- build pairDev "pair" ["--check"]
        flagKept@(flagKeptCode, _, flagKeptErr) <- build failing "failing-flag" ["-K"]
        flagLeft <- traverse leftIn (keptDirs flagKeptErr)
        configKept@(configKeptCode, _, configKeptErr) <- buildWith "keep-failed = true\n" failing "failing-config" []
        configLeft <- traverse leftIn (keptDirs configKeptErr)
        removed@(removedCode, _, removedErr) <- build failing "failing-removed" []
        fixedFailed@(fixedFailedCode, _, _) <- build fixedFailing "fixed-failing" []
        mismatched@(mismatchedCode, _, mismatchedErr) <- build fixedMismatched "fixed-mismatched" []
        dependentFailed@(dependentCode, _, dependentErr) <- build dependent "dependent" []
        removedLeft <- buildsUnder "failing-removed"
        sequence
          [ runTest "a check that passes exits 0 and prints the path the build printed" $
              case (printed sameOut, sameCode) of
                (Just path, ExitSuccess)
                  | printed sameCheckedOut == Just path && any (\line -> "checking outputs of '/nix/store/" `isPrefixOf` line && ".drv'..." `isSuffixOf` line) (stderrLines sameErr) -> Pass
                _ -> Fail ("build: " <> outcome sameBuilt <> "; check: " <> outcome sameChecked),
            -- Upstream lays the hint's lines under its first line,
            -- indented as wide as @error: @, and the hint's second line
            -- under the first's text.
            runTest "a check with no valid output exits 1 with upstream's message and the hint under it" $
              case break ("error: some outputs of '" `isPrefixOf`) (stderrLines unbuiltErr) of
                (_, failure : under)
                  | unbuiltCode == ExitFailure 1
                      && "-check-same.drv' are not valid, so checking is not possible" `isSuffixOf` failure
                      && under
                        == [ "       Hint: --rebuild and --check error if the derivation was not previously built and cannot be substituted.",
                             "             Remove it to perform a fresh build, or use --repair to rewrite missing or corrupted builds in the store."
                           ] ->
                      Pass
                _ -> Fail (outcome unbuilt),
            runTest "a check that finds a difference exits 104 with upstream's message" $
              case printed differingOut of
                Just path
                  | differingCode == ExitFailure 104
                      && ("may not be deterministic: output \"" <> T.pack path <> "\" differs\n") `T.isInfixOf` T.pack differingErr
                      && null (keptDirs differingErr) ->
                      Pass
                _ -> Fail ("build: " <> outcome differingBuilt <> "; check: " <> outcome differingChecked),
            -- nix-build asks a check of the output it selected alone, and
            -- upstream's goal for it needs that output valid and no other.
            runTest "a check needs the output selected valid, and no other" $
              case printed pairCheckedOut of
                Just path
                  | pairDeletedCode == ExitSuccess
                      && pairCode == ExitSuccess
                      && "-check-pair" `isSuffixOf` path
                      && pairDevCode == ExitFailure 1
                      && "are not valid, so checking is not possible" `T.isInfixOf` T.pack pairDevErr ->
                      Pass
                _ -> Fail ("build: " <> outcome pairDevBuilt <> "; delete: " <> outcome pairDeleted <> "; check of out: " <> outcome pairChecked <> "; check of dev: " <> outcome pairDevChecked),
            -- The check's failure keeps its build directory too, as any
            -- failure does under keep-failed.
            runTest "a check under --keep-failed that finds a difference keeps the rebuild as PATH.check and names it" $
              case (printed differingOut, keptDirs keptErr) of
                (Just path, [_])
                  | keptCode == ExitFailure 104
                      && ("may not be deterministic: output \"" <> T.pack path <> "\" differs from \"" <> T.pack path <> ".check\"") `T.isInfixOf` T.pack keptErr
                      && keptRebuild == Just True ->
                      Pass
                _ -> Fail ("check: " <> outcome keptChecked <> "; kept: " <> T.pack (show keptRebuild)),
            -- Upstream prints its note when it cleans up after the
            -- builder, before the failure is reported, which lays its
            -- reason under its first line, indented as wide as @error: @.
            runTest "a build that fails under -K keeps the directory its builder worked in and names it before the failure" $
              case (flagLeft, findIndex ("note: keeping build directory " `isPrefixOf`) (stderrLines flagKeptErr), findIndex ("error: Cannot build " `isPrefixOf`) (stderrLines flagKeptErr)) of
                ([Just "left\n"], Just note, Just failure)
                  | flagKeptCode == ExitFailure 100 && note < failure && listToMaybe (drop (failure + 1) (stderrLines flagKeptErr)) == Just ("       " <> exitedOneReason) -> Pass
                _ -> Fail (outcome flagKept <> "; left: " <> T.pack (show flagLeft)),
            runTest "a build that fails with keep-failed in nix.conf keeps its directory" $
              if configKeptCode == ExitFailure 100 && configLeft == [Just "left\n"]
                then Pass
                else Fail (outcome configKept <> "; left: " <> T.pack (show configLeft)),
            runTest "a build that fails without keep-failed keeps no directory and names none" $
              if removedCode == ExitFailure 100 && null (keptDirs removedErr) && null removedLeft
                then Pass
                else Fail (outcome removed <> "; left under builds: " <> T.pack (show removedLeft)),
            -- Upstream's worker records a failed builder of a derivation it
            -- sandboxes as a permanent failure and a fixed output of the
            -- wrong hash as a hash mismatch, and exits with the status it
            -- composes from them; a fixed-output builder's failure is
            -- transient, which it records nothing of.
            runTest "a failed build exits as upstream's worker composes it: 100 for its builder, 1 for a fixed-output builder, 102 for a fixed output of the wrong hash" $
              assertEqual "input-addressed" (ExitFailure 100) removedCode
                `andThen` assertEqual ("fixed-output builder: " <> outcome fixedFailed) (ExitFailure 1) fixedFailedCode
                `andThen` assertEqual ("hash mismatch: " <> outcome mismatched) (ExitFailure 102, True) (mismatchedCode, "error: hash mismatch in fixed-output derivation '" `isInfixOf` mismatchedErr),
            -- Upstream logs the failure of the input, then fails with the
            -- report that the derivation was not built because one failed,
            -- and exits as the input's failed build does.
            runTest "a build whose input fails reports the input's failure, then that the build's own derivation was not built for it" $
              case (dependentCode, cannotBuild dependentErr) of
                (ExitFailure 100, [(input, inputReason), (built, "       Reason: 1 dependency failed.")])
                  | inputReason == "       " <> exitedOneReason && "-dependency-fails.drv'." `isSuffixOf` input && "-dependent.drv'." `isSuffixOf` built -> Pass
                _ -> Fail (outcome dependentFailed)
          ]
    )

-- | @develop@ on POSIX starts the shell whatever becomes of the directory
-- it makes for the structured attributes' files, which upstream's never
-- removes once its shell has started: the directory is left where it was
-- made, empty where there are no files, and a TMPDIR that cannot be read,
-- where it could not be removed, does not stop the shell.  The stand-in
-- @bash@ is the shell too ('withStandInBash').  The run with the
-- unreadable TMPDIR is skipped where this process reads it anyway, as root
-- does.
testDevelopTemporaryDirectoryCLI :: IO [Bool]
testDevelopTemporaryDirectoryCLI = do
  putStrLn "cli/develop-temporary-directory"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  POSIX only"
    else withStandInBash "develop-temporary-directory" $ \temp run -> do
      let developing = run "develop" ["--command", "true"]
          started (code, out, err) = code == ExitSuccess && out == "started\n" && not (any ("error" `isPrefixOf`) (lines err))
      readable <- developing
      made <- filter ("nix-develop-" `isPrefixOf`) <$> Dir.listDirectory temp
      leftInside <- traverse (Dir.listDirectory . (temp </>)) made
      unreadable <- whileUnreadable temp developing
      sequence
        [ runTest "develop starts the shell and leaves the directory for the structured attributes' files, empty where there are none" $
            if started readable then assertEqual "left" [[]] leftInside else Fail (T.pack (show readable)),
          runTestM "develop starts the shell where TMPDIR cannot be read, so the directory it makes there could not be removed" $
            case unreadable of
              Nothing -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
              Just result
                | started result -> pure Pass
                | otherwise -> pure (Fail (T.pack (show result)))
        ]

-- | @develop@ and @print-dev-env@ through the built CLI, over
-- test/data/develop/shell.nix: what a command, a phase and the
-- environment flags see, the refusals before and after the capture and
-- their order, the descriptors the command starts with after a
-- substitution over HTTP, structured attributes' files, the JSON
-- layouts, the temporary files left behind, and that a second run builds
-- nothing.  The binary runs itself, with every descriptor of the suite's
-- closed, and reads get-env.sh from the repository's data directory.
-- The fixture's builder is a bash whose @declare -p@, given no name,
-- prints declare commands, which get-env.sh reads: macOS's /bin/bash 3.2
-- prints @NAME=value@ lines there, from which it captures no variable.
-- The same bash leads @PATH@, so that it is the shell too, which needs
-- @declare -A@ under structured attributes.  Each command removes the
-- fresh @NIX_BUILD_TOP@ the rcfile makes, which macOS's @mktemp -t@ puts
-- in the user's temporary directory whatever @TMPDIR@ says.  This test
-- does not run on Windows, whose CI step starts the shell of a derivation
-- built by Git for Windows' bash.
testDevelopCLI :: IO [Bool]
testDevelopCLI = do
  putStrLn "cli/develop"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-develop"
  ambient <- isolatedStoreEnvironment root
  let store = root </> "store"
      marker = root </> "marker"
      shellTemp = root </> "tmp"
      isolatedNames = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS", "XDG_STATE_HOME", "XDG_DATA_HOME", "NIX_STATE_HOME", "HOME", "ZDOTDIR", "BASH_ENV", "ENV", "TMPDIR", "NIX_DATA_DIR", "nova_nix_datadir", "DEVELOP_KEEP", "DEVELOP_DROP", "DEVELOP_NEW"]
      isolatedEnv dataDir =
        [ ("NIX_CONFIG", noCachesConfig),
          ("NIX_CONF_DIR", root </> "system"),
          ("NIX_USER_CONF_FILES", ""),
          ("XDG_CONFIG_HOME", root </> "home" </> "config"),
          ("XDG_STATE_HOME", root </> "home" </> "state"),
          ("XDG_DATA_HOME", root </> "home" </> "data"),
          ("NIX_STATE_HOME", root </> "home" </> "nix"),
          ("HOME", root </> "home"),
          ("ZDOTDIR", root </> "home"),
          ("TMPDIR", shellTemp),
          ("NIX_DATA_DIR", dataDir),
          ("DEVELOP_KEEP", "kept"),
          ("DEVELOP_DROP", "dropped")
        ]
          <> filter ((`notElem` isolatedNames) . fst) ambient
  if SI.os == "mingw32"
    then [True] <$ putStrLn "  SKIP  Windows runs develop in the CI step over Git for Windows' bash"
    else do
      builder <- declaringBash
      case builder of
        Nothing -> [True] <$ putStrLn "  SKIP  no bash whose declare -p prints declare commands"
        Just bash -> do
          binary <- builtExecutable
          dataDir <- Dir.makeAbsolute "data"
          fixture <- Dir.makeAbsolute ("test" </> "data" </> "develop" </> "shell.nix")
          bracket_
            (forceRemoveIfExists root >> mapM_ (createDirectoryIfMissing True) [root </> "home", shellTemp])
            (forceRemoveIfExists root)
            (runDevelopCLI bash binary fixture (isolatedEnv dataDir) root store marker shellTemp)
  where
    -- A bash get-env.sh can run: the first whose declare -p, given no
    -- name as get-env.sh gives it none, prints a declare command for a
    -- variable.
    declaringBash = do
      onPath <- Dir.findExecutable "bash"
      firstM declares (["/bin/bash", "/usr/bin/bash", "/opt/homebrew/bin/bash", "/usr/local/bin/bash"] <> maybeToList onPath)
    declares candidate = do
      present <- Dir.doesFileExist candidate
      if not present
        then pure False
        else do
          (code, out, _) <- Proc.readCreateProcessWithExitCode (Proc.proc candidate ["-c", "x=1; declare -p"]) ""
          pure (code == ExitSuccess && any ("declare -- x=" `isPrefixOf`) (lines out))
    firstM _ [] = pure Nothing
    firstM check (candidate : rest) = do
      found <- check candidate
      if found then pure (Just candidate) else firstM check rest

-- | The runs of 'testDevelopCLI' on a POSIX host, given the bash the
-- fixture's builder is, the binary, the fixture, the environment, and
-- the root, store, marker file and temporary directory under it.
runDevelopCLI :: FilePath -> FilePath -> FilePath -> [(String, String)] -> FilePath -> FilePath -> FilePath -> FilePath -> IO [Bool]
runDevelopCLI bash binary fixture ambientEnv root store marker shellTemp = do
  let env = ("PATH", takeDirectory bash <> maybe "" (searchPathSeparator :) (lookup "PATH" ambientEnv)) : filter ((/= "PATH") . fst) ambientEnv
      runIn environment args = Proc.readCreateProcessWithExitCode (Proc.proc binary args) {Proc.env = Just environment, Proc.close_fds = True} ""
      run = runIn env
      target command builder markerFile = [command, fixture, "--argstr", "marker", markerFile, "--argstr", "builder", builder, "--no-sandbox"]
      developIn environment storeDir flags = runIn environment (target "develop" bash marker <> ["--store", storeDir] <> flags)
      develop = developIn env
      -- A command that first removes the fresh NIX_BUILD_TOP, which only
      -- an empty directory lets it do.
      inShell script = ["--command", "/bin/sh", "-c", "rmdir \"$NIX_BUILD_TOP\" && " <> script]
      probe = "printf '%s/%s/%s' \"${DEVELOP_KEEP-unset}\" \"${DEVELOP_DROP-unset}\" \"${DEVELOP_NEW-unset}\""
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      -- Refused with status 1 and the message as stderr's last line, after
      -- what the capture's build logged.
      refusedWith message result@(code, _, err)
        | code == ExitFailure 1 && listToMaybe (reverse (lines err)) == Just message = Pass
        | otherwise = Fail (outcome result)
      -- Refused as an evaluation failure is, with the line naming the
      -- target before the message, which is the last line.
      refusedAfterTrace message result@(code, _, err)
        | code == ExitFailure 1 && listToMaybe (reverse (lines err)) == Just ("       error: " <> message) = Pass
        | otherwise = Fail (outcome result)
      structuredTemp = root </> "structured-tmp"
      structuredEnv = ("TMPDIR", structuredTemp) : filter ((/= "TMPDIR") . fst) env
      -- A variant's capture is another derivation, with a marker of its
      -- own, so that the main one counts the main capture's runs alone.
      structured command flags = runIn structuredEnv (target command bash (root </> "structured-marker") <> ["--store", store, "--arg", "structured", "true"] <> flags)
      substituting storeDir flags = run (target "develop" bash (root </> "substitution-marker") <> ["--store", storeDir] <> flags)
  createDirectoryIfMissing True structuredTemp
  seen@(_, seenOut, _) <- develop store (inShell "develop-tool && printf '%s|%s' \"$greeting\" \"$NIX_GCROOT\"")
  exited <- develop store (inShell "exit 7")
  phase <- develop store ["--phase", "build"]
  phaseFlag <- develop store ["--build"]
  ignored <- develop store (["-i", "-k", "DEVELOP_KEEP", "-k", "PATH"] <> inShell probe)
  changed <- develop store (["-u", "DEVELOP_DROP", "-s", "DEVELOP_NEW", "new"] <> inShell probe)
  emptyName <- developIn (("", "x") : env) store (inShell "true")
  -- The runtime takes no +RTS ... -RTS from the command line, so the words
  -- reach the command, as upstream passes every word through.
  rtsWords <- develop store (inShell "printf '%s ' \"$0\" \"$@\"" <> ["+RTS", "-s", "-RTS"])
  unsetIgnored <- develop store ["-i", "-u", "X", "--command", "true"]
  keptWithout <- develop store ["-k", "X", "--command", "true"]
  both <- develop store ["--phase", "build", "--command", "true"]
  scriptFirst <- run (target "develop" bash (root </> "array-marker") <> ["--store", store, "--arg", "arrayOutput", "true", "-i", "-u", "X", "--phase", "build", "--command", "true"])
  unexecutable <- develop store ["-s", "PATH", "/nonexistent", "--command", "true"]
  parseRefused <- develop store ["-u", "X", "-s", "X", "1", "--command", "true"]
  commandless <- develop store ["--command"]
  notBash <- run (target "develop" "/bin/sh" marker <> ["--store", root </> "refused-store", "--command", "true"])
  let pair = "let mk = n: derivation { name = n; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; in "
  twoPrinted <- run ["print-dev-env", "--store", store, "--expr", pair <> "{ s = { recurseForDerivations = true; a = mk \"a\"; b = mk \"b\"; }; }", "-A", "s"]
  nonePrinted <- run ["print-dev-env", "--store", store, "--expr", "{ }"]
  twoDeveloped <- run ["develop", "--store", store, "--expr", pair <> "[ (mk \"a\") (mk \"b\") ]", "--command", "true"]
  stringPrinted <- run ["print-dev-env", "--store", store, "--expr", "\"s\""]
  BS.writeFile (root </> "source.txt") "a file a path value copies to the store\n"
  pathPrinted <- run ["print-dev-env", "--store", store, "--expr", root </> "source.txt"]
  printed@(_, printedOut, _) <- run (target "print-dev-env" bash marker <> ["--store", store])
  -- The derivation the run above built, named by the path of its .drv as a
  -- string a later session did not evaluate, which it reads from the store.
  (_, drvPathOut, _) <- run ["eval", "--store", store, "--expr", "(import " <> fixture <> " { marker = \"" <> marker <> "\"; builder = \"" <> bash <> "\"; }).drvPath"]
  storedPrinted <- run ["print-dev-env", "--store", store, "--expr", "builtins.storePath " <> filter (/= '\n') drvPathOut]
  let printedScript = root </> "printed.sh"
  BS.writeFile printedScript (TE.encodeUtf8 (T.pack printedOut))
  sourced <- Proc.readCreateProcessWithExitCode (Proc.proc bash ["-c", ". \"$1\" && rmdir \"$NIX_BUILD_TOP\" && printf '%s' \"$greeting\"", "bash", printedScript]) {Proc.env = Just env} ""
  json@(_, jsonOut, _) <- run (target "print-dev-env" bash marker <> ["--store", store, "--json"])
  pretty@(_, prettyOut, _) <- run (target "print-dev-env" bash marker <> ["--store", store, "--no-pretty", "--json", "--pretty"])
  notPretty@(_, notPrettyOut, _) <- run (target "print-dev-env" bash marker <> ["--store", store, "--pretty", "--json", "--no-pretty"])
  structuredSeen@(_, structuredOut, _) <- structured "develop" (inShell "printf '%s|%s' \"$NIX_ATTRS_SH_FILE\" \"$NIX_ATTRS_JSON_FILE\"")
  structuredRoot <- Dir.canonicalizePath structuredTemp
  structuredFiles <- case T.splitOn "|" (T.pack structuredOut) of
    [shFile, jsonFile] -> do
      sh <- BS.readFile (T.unpack shFile)
      jsonBytes <- BS.readFile (T.unpack jsonFile)
      pure (Right (T.unpack shFile, T.unpack jsonFile, sh, jsonBytes))
    _ -> pure (Left ())
  structuredPrinted@(_, structuredPrintedOut, _) <- structured "print-dev-env" []
  structuredLeft <- sort <$> Dir.listDirectory structuredTemp
  descriptors <- substitutedDescriptors run substituting inShell fixture root "http" withKeepAliveDirectoryServer
  directDescriptors <- substitutedDescriptors run substituting inShell fixture root "file" (\cache use -> use (directoryUrl cache))
  direct <- Proc.readCreateProcessWithExitCode (Proc.proc "/bin/sh" ["-c", "ls /dev/fd/"]) {Proc.env = Just env, Proc.close_fds = True} ""
  gcrootEnvironment <- case T.splitOn "|" (T.pack seenOut) of
    [_, gcroot] -> Right <$> BS.readFile (T.unpack gcroot)
    _ -> pure (Left ())
  refusedStore <- Dir.doesDirectoryExist (root </> "refused-store")
  refusedScripts <- if refusedStore then filter ("-get-env.sh" `isSuffixOf`) <$> Dir.listDirectory (root </> "refused-store") else pure []
  storedScriptNames <- filter ("-get-env.sh" `isSuffixOf`) <$> Dir.listDirectory store
  storedScripts <- traverse (BS.readFile . (store </>)) storedScriptNames
  scriptFile <- BS.readFile ("data" </> "develop" </> "get-env.sh")
  runs <- BS8.lines <$> BS.readFile marker
  leftBehind <- Dir.listDirectory shellTemp
  leftInside <- traverse (\name -> try (Dir.listDirectory (shellTemp </> name)) :: IO (Either IOException [FilePath])) leftBehind
  -- The runs above whose shell started, each leaving its directory, and
  -- the develop of each of the two substitutions.
  let shellsStarted = length [seen, exited, phase, phaseFlag, ignored, changed, emptyName, rtsWords] + 2
  sequence
    [ runTest "--command sees the captured variables and the build input on PATH" $
        case T.splitOn "|" (T.pack seenOut) of
          [greetingSeen, gcroot]
            | greetingSeen == "tool ran\n" <> fixtureGreeting
                && T.pack store `T.isPrefixOf` gcroot
                && "-develop-fixture-env" `T.isSuffixOf` gcroot ->
                Pass
          _ -> Fail (outcome seen),
      runTest "NIX_GCROOT names the output the environment was read from" $
        assertRight "read" gcrootEnvironment $ \bytes ->
          assertRight "parsed" (parseBuildEnvironment bytes) $
            assertEqual "greeting" (Just (ExportedString fixtureGreeting)) . Map.lookup "greeting" . beVariables,
      runTest "the shell's exit status is the command's" $
        assertEqual "status" (ExitFailure 7) (fst3 exited),
      runTest "--phase and a phase flag run the phase through runPhase" $
        assertEqual "phase" (ExitSuccess, "build phase ran: tool ran\n") (fst3 phase, snd3 phase)
          `andThen` assertEqual "flag" (ExitSuccess, "build phase ran: tool ran\n") (fst3 phaseFlag, snd3 phaseFlag),
      runTest "--ignore-env keeps what --keep-env-var names" $
        assertEqual "seen" (ExitSuccess, "kept/unset/unset") (fst3 ignored, snd3 ignored),
      runTest "--unset-env-var and --set-env-var change the caller's environment" $
        assertEqual "seen" (ExitSuccess, "kept/unset/new") (fst3 changed, snd3 changed),
      runTest "an environment entry with an empty name, which unsetenv refuses, does not stop the shell" $
        assertEqual "status" ExitSuccess (fst3 emptyName),
      runTest "+RTS ... -RTS among the command's words reaches the command" $
        assertEqual "seen" (ExitSuccess, "+RTS -s -RTS ") (fst3 rtsWords, snd3 rtsWords),
      runTest "upstream's refusals once the environment is built are its whole lines" $
        refusedWith "error: --unset-env-var does not make sense with --ignore-env" unsetIgnored
          `andThen` refusedWith "error: --keep-env-var does not make sense without --ignore-env" keptWithout
          `andThen` refusedWith "error: you cannot use both '--command' and '--phase'" both,
      runTest "a target that holds other than one derivation is refused in upstream's words" $
        refusedWith "error: 's' needs to evaluate to a single derivation, but it evaluated to 2 derivations" twoPrinted
          `andThen` refusedWith "error: '' needs to evaluate to a single derivation, but it evaluated to 0 derivations" nonePrinted
          `andThen` refusedWith "error: '' needs to evaluate to a single derivation, but it evaluated to 2 derivations" twoDeveloped
          `andThen` refusedAfterTrace "string 's' has 0 entries in its context. It should only have exactly one entry" stringPrinted
          `andThen` refusedWith "error: argument '' did not evaluate to a derivation" pathPrinted,
      runTest "a .drv a string names is read from the store when evaluation did not make it" $
        assertEqual "stored" (ExitSuccess, printedOut) (fst3 storedPrinted, snd3 storedPrinted),
      runTest "a script that cannot be made is refused before the flags, as upstream makes the script first" $
        refusedWith "error: bash variable is not a string" scriptFirst,
      runTest "a shell that cannot start is reported in upstream's words" $
        refusedWith "error: unable to execute 'bash': No such file or directory" unexecutable,
      runTest "the refusals made as the command line is read are whole lines after error:" $
        refusedWith "error: Cannot set environment variable 'X' that is unset with '--unset-env-var'" parseRefused
          `andThen` refusedWith "error: --command requires at least one argument" commandless,
      runTest "a builder that is not bash is refused in upstream's words, and get-env.sh is not written" $
        refusedWith "error: 'nix develop' only works on derivations that use 'bash' as their builder" notBash
          `andThen` assertEqual "written" [] refusedScripts,
      -- The line bash reports for a command is a line of the stored script,
      -- so a line put before the file moves every LINENO it captures.
      runTest "get-env.sh is stored as the file's own bytes, with no line before it" $
        assertEqual "stored" [scriptFile] storedScripts,
      runTest "after a substitution over HTTP, the command starts with the descriptors a process started directly has" $
        assertRight "substituted" descriptors $ \listing ->
          assertEqual "descriptors" (snd3 direct) listing,
      runTest "after a substitution from a file:// cache, the command starts with the descriptors a process started directly has" $
        assertRight "substituted" directDescriptors $ \listing ->
          assertEqual "descriptors" (snd3 direct) listing,
      runTest "print-dev-env prints a script bash sources, followed by a newline" $
        assertEqual "sourced" (ExitSuccess, T.unpack fixtureGreeting) (fst3 sourced, snd3 sourced)
          `andThen` (if "eval \"${shellHook:-}\"\n\n" `isSuffixOf` printedOut then Pass else Fail (outcome printed)),
      runTest "print-dev-env --json prints the environment on one line where stdout is no terminal, and --pretty and --no-pretty choose, the last winning" $
        case (lines jsonOut, lines prettyOut, lines notPrettyOut) of
          ([line], _ : _ : _, [notPrettyLine]) ->
            assertRight "parsed" (parseBuildEnvironment (TE.encodeUtf8 (T.pack line))) $ \environment ->
              assertEqual "greeting" (Just (ExportedString fixtureGreeting)) (Map.lookup "greeting" (beVariables environment))
                `andThen` assertEqual "pretty" (Right environment) (parseBuildEnvironment (TE.encodeUtf8 (T.pack prettyOut)))
                `andThen` assertEqual "no-pretty" line notPrettyLine
          _ -> Fail (outcome json <> "; " <> outcome pretty <> "; " <> outcome notPretty),
      runTest "under structured attributes the shell reads the files from a directory develop leaves for it" $
        assertRight "files" structuredFiles $ \(shFile, jsonFile, sh, jsonBytes) ->
          assertEqual "status" ExitSuccess (fst3 structuredSeen)
            `andThen` assertEqual "directory" (takeDirectory shFile) (takeDirectory jsonFile)
            `andThen` assertEqual "under TMPDIR, its links resolved" structuredRoot (takeDirectory (takeDirectory shFile))
            `andThen` assertEqual "named" True ("nix-develop-" `isPrefixOf` takeFileName (takeDirectory shFile))
            `andThen` assertEqual "names" (".attrs.sh", ".attrs.json") (takeFileName shFile, takeFileName jsonFile)
            `andThen` assertEqual "written" (True, True) ("greeting" `BS.isInfixOf` sh, "greeting" `BS.isInfixOf` jsonBytes)
            `andThen` assertEqual "left" [takeFileName (takeDirectory shFile)] structuredLeft,
      runTest "print-dev-env names the structured attributes' files in a directory it removes" $
        if fst3 structuredPrinted == ExitSuccess && (T.pack structuredRoot <> "/nix-dev-env-") `T.isInfixOf` T.pack structuredPrintedOut
          then assertEqual "left" 1 (length structuredLeft)
          else Fail (outcome structuredPrinted),
      runTest "the capture is built once" $
        assertEqual "runs" ["ran"] runs,
      runTest "what is left in the temporary directory is the directory each shell started has for the structured attributes' files, empty, as upstream leaves it: the rcfile removes itself" $
        assertEqual "directories left, one for each shell started" shellsStarted (length (filter ("nix-develop-" `isPrefixOf`) leftBehind))
          `andThen` assertEqual "anything else left" [] [name | (name, inside) <- zip leftBehind leftInside, not ("nix-develop-" `isPrefixOf` name && either (const False) null inside)]
    ]
  where
    fixtureGreeting = "it's \"quoted\"\nand on two lines"
    fst3 (code, _, _) = code
    snd3 (_, out, _) = out

-- | What @ls /dev/fd/@ prints in a @develop@ shell whose capture first
-- substitutes the fixture's build input from a binary cache: the input is
-- built into a store of its own, pushed to a directory as a signed cache,
-- and the directory handed to the substitution by its URL, as the given
-- function serves it.  Served over HTTP by a server that keeps its
-- connections open, the substitution leaves one in the HTTP client's pool;
-- read through its @file:\/\/@ URL, it opens the cache's files.  Given the
-- CLI, @develop@ into a store with flags, the command the shell runs, the
-- fixture, the root, a label naming this run's cache and store under it,
-- and the serving.  'Left' with what went wrong.
substitutedDescriptors ::
  ([String] -> IO (ExitCode, String, String)) ->
  (FilePath -> [String] -> IO (ExitCode, String, String)) ->
  (String -> [String]) ->
  FilePath ->
  FilePath ->
  String ->
  (FilePath -> (Text -> IO (ExitCode, String, String)) -> IO (ExitCode, String, String)) ->
  IO (Either Text String)
substitutedDescriptors run develop inShell fixture root label serving = do
  seed <- BS.pack <$> QC.generate (QC.vectorOf ed25519SeedBytes QC.arbitrary)
  case throwawayKey seed of
    Left err -> pure (Left (T.pack err))
    Right (keyText, publicKey) -> do
      let keyFile = root </> ("cache-secret-key-" <> label)
          cache = root </> ("cache-" <> label)
          source = root </> "source-store"
      BS.writeFile keyFile (TE.encodeUtf8 keyText)
      built@(_, builtOut, _) <- run ["build", "--expr", "{ fixture }: builtins.head (import fixture { marker = \"\"; }).buildInputs", "--argstr", "fixture", fixture, "--store", source, "--no-out-link", "--no-sandbox"]
      case listToMaybe (reverse (lines builtOut)) of
        Nothing -> pure (Left ("build: " <> T.pack (show built)))
        Just tool -> do
          pushed <- run ["push", "--cache", "file://" <> cache, "--secret-key-file", keyFile, "--store", source, tool]
          shown <- serving cache $ \base ->
            develop
              (root </> ("substituted-store-" <> label))
              (["--substituter", T.unpack base, "--trusted-key", T.unpack (Signing.renderPublicKey publicKey)] <> inShell "ls /dev/fd/")
          pure $ case shown of
            (ExitSuccess, listing, err)
              | any (\line -> "copying path '" `isPrefixOf` line && "-develop-tool' from '" `isInfixOf` line) (lines err) -> Right listing
            _ -> Left ("push: " <> T.pack (show pushed) <> "; develop: " <> T.pack (show shown))

-- | @print-dev-env@ reports a temporary directory it cannot remove as an
-- ignored error, and still prints the script and exits 0, as upstream does.
-- The TMPDIR is unreadable, so the removal fails.  POSIX only, and skipped
-- where this process reads it anyway, as root does.
testPrintDevEnvCleanupCLI :: IO [Bool]
testPrintDevEnvCleanupCLI = do
  putStrLn "cli/print-dev-env-cleanup"
  if SI.os == "mingw32"
    then [] <$ putStrLn "  SKIP  POSIX only"
    else withStandInBash "print-dev-env-cleanup" $ \temp run -> do
      let printing = run "print-dev-env" []
      printed <- printing
      unremoved <- whileUnreadable temp printing
      sequence
        [ runTestM "print-dev-env reports a temporary directory it cannot remove as an ignored error, and prints the script" $
            case (printed, unremoved) of
              (_, Nothing) -> Pass <$ putStrLn "  SKIP  this process reads a directory its owner may not"
              ((ExitSuccess, script, _), Just (ExitSuccess, out, err))
                | out == script,
                  [line] <- filter ("error" `isPrefixOf`) (lines err),
                  "error (ignored): " `isPrefixOf` line ->
                    pure Pass
              _ -> pure (Fail (T.pack (show (printed, unremoved))))
        ]

-- | Run an action over a stand-in @bash@, in a root of its own named after
-- the label given in the temporary directory, removed afterwards.  As the
-- builder of an environment's capture, where @out@ is set, the stand-in
-- writes an environment with one output and no structured attributes'
-- files; as a shell it prints @started@.  The action is given the TMPDIR
-- under the root and a run of the built CLI's command given, with the
-- arguments given, over a derivation the stand-in builds, in a store under
-- the root, with the stand-in first on PATH, that TMPDIR, the repository's
-- data directory, and no @out@ of the caller's.  POSIX only.
withStandInBash :: String -> (FilePath -> (String -> [String] -> IO (ExitCode, String, String)) -> IO a) -> IO a
withStandInBash label use = do
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> ("nova-nix-test-cli-" <> label)
      bin = root </> "bin"
      bash = bin </> "bash"
      temp = root </> "tmp"
      expression = "derivation { name = " <> show label <> "; system = builtins.currentSystem; builder = " <> T.unpack (nixQuotedPath bash) <> "; }"
  ambient <- isolatedStoreEnvironment root
  binary <- builtExecutable
  dataDir <- Dir.makeAbsolute "data"
  let env = ("PATH", bin <> maybe "" (searchPathSeparator :) (lookup "PATH" ambient)) : ("TMPDIR", temp) : ("NIX_DATA_DIR", dataDir) : filter ((`notElem` ["PATH", "TMPDIR", "NIX_DATA_DIR", "out"]) . fst) ambient
      run command args = Proc.readCreateProcessWithExitCode (Proc.proc binary ([command, "--store", root </> "store", "--no-sandbox", "--expr", expression] <> args)) {Proc.env = Just env} ""
  bracket_
    (forceRemoveIfExists root >> mapM_ (createDirectoryIfMissing True) [bin, temp])
    (forceRemoveIfExists root)
    ( do
        writeFile bash "#!/bin/sh\nif [ -n \"${out:-}\" ]; then\n  printf '{\"bashFunctions\":{},\"variables\":{\"outputs\":{\"type\":\"exported\",\"value\":\"out\"},\"out\":{\"type\":\"exported\",\"value\":\"%s\"}}}' \"$out\" > \"$out\"\nelse\n  echo started\nfi\n"
        Dir.getPermissions bash >>= Dir.setPermissions bash . Dir.setOwnerExecutable True
        use temp run
    )

-- | The CLI runs with upstream's file-creation mask, 0022, whatever the one
-- it was started with, so a builder it runs does too.  POSIX only: Windows
-- has no such mask.
testBuildUmaskCLI :: IO [Bool]
testBuildUmaskCLI = do
  putStrLn "cli/build-umask"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-cli-build-umask"
      ambient <- isolatedStoreEnvironment root
      let configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]
          expression = "derivation { name = \"umask-cli\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"umask > $out\" ]; }"
          started =
            (Proc.proc "/bin/sh" ["-c", "umask 077; exec cabal run -v0 exe:nova-nix -- build --expr \"$1\" --store \"$2\" --no-out-link", "sh", expression, root </> "store"])
              { Proc.env = Just (("NIX_CONFIG", noCachesConfig <> "sandbox = false\n") : ("NIX_CONF_DIR", root </> "system") : ("NIX_USER_CONF_FILES", "") : filter ((`notElem` configVars) . fst) ambient)
              }
      bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True root)
        (forceRemoveIfExists root)
        ( do
            (code, out, err) <- Proc.readCreateProcessWithExitCode started ""
            seen <- case (code, listToMaybe (reverse (filter (not . null) (lines out)))) of
              (ExitSuccess, Just path) -> Right . T.strip <$> TIO.readFile path
              _ -> pure (Left ("exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err))
            sequence [runTest "a builder the CLI runs gets upstream's file-creation mask, whatever the CLI was started with" (assertEqual "umask" (Right "0022") seen)]
        )

-- | The CLI takes a name for its bytes in the C locale too, whose letters
-- are ASCII's, as a service or a container is often run in it.  The store,
-- the directory for scratch files and a Git repository are here in a folder
-- with another letter in its name.  POSIX only: a name on Windows is UTF-16
-- in any locale.
testNamesInPlainLocaleCLI :: IO [Bool]
testNamesInPlainLocaleCLI = do
  putStrLn "cli/names-in-plain-locale"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-cli-names"
          accented = "caf\233"
          folder = root </> accented
          scratch = folder </> "tmp"
          store = folder </> "store"
          -- A byte that is no UTF-8, as base holds one.
          unspelled = "\56553"
          quoted text = "\"" <> text <> "\""
      ambient <- isolatedStoreEnvironment root
      exe <- builtExecutable
      let set = [("LC_ALL", "C"), ("TMPDIR", scratch), ("NIX_CONFIG", noCachesConfig <> "sandbox = false\n")]
          started command args =
            (Proc.proc exe (command : "--store" : store : args))
              { Proc.env = Just (set <> filter ((`notElem` map fst set) . fst) ambient),
                Proc.std_in = Proc.NoStream,
                Proc.std_out = Proc.CreatePipe
              }
          -- Its exit, and the line it prints.
          run command args = Process.withCreateProcess (started command args) $ \_ out _ process -> do
            printed <- maybe (pure BS.empty) BS.hGetContents out
            (,T.unpack (T.strip (bytesText printed))) <$> Proc.waitForProcess process
          -- Write a file, and answer whether the volume took its name: APFS
          -- takes none that is no UTF-8.
          written file bytes = isRight <$> (try (createDirectoryIfMissing True (takeDirectory file) >> BS.writeFile file bytes) :: IO (Either IOException ()))
      bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True scratch)
        (forceRemoveIfExists root)
        $ sequence
          [ runTestM "fetchGit fetches a repository in a folder with an accented name, in the C locale" $ do
              _ <- makeGitFixture (root </> "made") [("a.txt", "one\n")]
              names <- filterM (\name -> written (root </> "made" </> name) "two\n") [accented, unspelled]
              _ <- fixtureGit (root </> "made") ["add", "-A"]
              _ <- fixtureGit (root </> "made") ["commit", "--quiet", "-m", "names"]
              Dir.renameDirectory (root </> "made") (folder </> "repository")
              (code, tree) <- run "eval" ["--raw", "--expr", "(builtins.fetchGit " <> quoted (folder </> "repository") <> ").outPath"]
              fetched <- if code == ExitSuccess then Dir.listDirectory (store </> takeFileName tree) else pure []
              pure (assertEqual "fetched" (ExitSuccess, sort ("a.txt" : names)) (code, sort fetched)),
            runTestM "a builder is given an argument with its bytes, in the C locale" $ do
              (code, path) <- run "build" ["--no-out-link", "--expr", "derivation { name = \"argument\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" ''printf %s \"$1\" > \"$out\"'' \"sh\" " <> quoted accented <> " ]; }"]
              given <- if code == ExitSuccess then BS.readFile path else pure BS.empty
              pure (assertEqual "given" (ExitSuccess, "caf\xC3\xA9") (code, given)),
            runTestM "the encoding of names keeps a byte that is no UTF-8, so a file in a folder named with one is evaluated, in the C locale" $ do
              let file = folder </> unspelled </> "one.nix"
              held <- written file "\"read\""
              if held
                then assertEqual "evaluated" (ExitSuccess, "read") <$> run "eval" ["--raw", file]
                else Pass <$ putStrLn "  SKIP  this volume names files in UTF-8"
          ]

-- | The CLI raises its soft limit on open files as far as the process may,
-- whatever it was started with, and a builder it runs inherits the raised
-- limit: the hard limit, or on macOS the kernel's limit on the files one
-- process may have open, where the hard limit allows it.  A soft limit the
-- CLI is started with above what it raises to is not lowered.  The test
-- starts one there where the hard limit allows it, as on macOS; on Linux
-- the CLI raises to the hard limit, which no soft limit may pass, so the
-- test starts one at the hard limit and checks that it is left there.
-- The CLI is run by its path under a shell that sets its soft limit
-- first.  POSIX only: Windows has no such limit.
testBuildFileLimitCLI :: IO [Bool]
testBuildFileLimitCLI = do
  putStrLn "cli/build-file-limit"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-cli-build-file-limit"
      ambient <- isolatedStoreEnvironment root
      exe <- builtExecutable
      hardRead <- printedLimit "/bin/sh" ["-c", "ulimit -H -n"]
      perProcessRead <-
        if SI.os == "darwin"
          then Just <$> printedLimit "/usr/sbin/sysctl" ["-n", "kern.maxfilesperproc"]
          else pure Nothing
      let configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]
          isolated = ("NIX_CONFIG", noCachesConfig <> "sandbox = false\n") : ("NIX_CONF_DIR", root </> "system") : ("NIX_USER_CONF_FILES", "") : filter ((`notElem` configVars) . fst) ambient
          expression = "derivation { name = \"file-limit-cli\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"ulimit -n > $out\" ]; }"
          buildStartedUnder store start = do
            (code, out, err) <-
              Proc.readCreateProcessWithExitCode
                ((Proc.proc "/bin/sh" ["-c", "ulimit -S -n \"$1\" && exec \"$2\" build --expr \"$3\" --store \"$4\" --no-out-link", "sh", renderShellLimit start, exe, expression, root </> store]) {Proc.env = Just isolated})
                ""
            case (code, listToMaybe (reverse (filter (not . null) (lines out)))) of
              (ExitSuccess, Just path) -> Right . T.strip <$> TIO.readFile path
              _ -> pure (Left ("exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err))
      bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True root)
        (forceRemoveIfExists root)
        ( case (,) <$> hardRead <*> sequence perProcessRead of
            Left unread -> sequence [runTest "the limits the CLI raises to can be read" (Fail unread)]
            Right (hard, perProcess) -> do
              let target = fromMaybe hard perProcess
                  -- The kernel refuses a soft limit above the hard one,
                  -- and the CLI then runs under the one it was given.
                  raisedFrom start
                    | start < target && target <= hard = target
                    | otherwise = start
                  lowered = LimitOf 256
                  (kept, keptLabel) = case target of
                    LimitOf count
                      | LimitOf (count + 1) <= hard ->
                          (LimitOf (count + 1), "a soft limit on open files the CLI is started with above what it raises to is not lowered")
                    _ -> (hard, "a soft limit on open files the CLI is started with at the hard limit is left there")
                  expectedFrom start = Right (T.pack (renderShellLimit (raisedFrom start)))
              fromLowered <- buildStartedUnder "lowered" lowered
              fromKept <- buildStartedUnder "kept" kept
              sequence
                [ runTest "a builder the CLI runs gets the soft limit on open files raised as far as the process may, whatever the CLI was started with" $
                    assertEqual "ulimit -n" (expectedFrom lowered) fromLowered,
                  runTest keptLabel $
                    assertEqual "ulimit -n" (expectedFrom kept) fromKept
                ]
        )

-- | A limit as @ulimit@ and @sysctl@ print one: a count, or @unlimited@,
-- which is above every count.
data ShellLimit = LimitOf !Integer | Unlimited
  deriving (Eq, Ord, Show)

-- | The limit a program prints, or why there is none.
printedLimit :: FilePath -> [String] -> IO (Either Text ShellLimit)
printedLimit program args = do
  (code, out, err) <- Proc.readProcessWithExitCode program args ""
  pure $ case (code, words out) of
    (ExitSuccess, ["unlimited"]) -> Right Unlimited
    (ExitSuccess, [count]) | Just limit <- readMaybe count -> Right (LimitOf limit)
    _ -> Left (T.pack (unwords (program : args)) <> ": exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err)

-- | A limit as @ulimit@ takes and prints it.
renderShellLimit :: ShellLimit -> String
renderShellLimit (LimitOf count) = show count
renderShellLimit Unlimited = "unlimited"

-- | SIGTERM to the CLI mid-build is an interrupt, as upstream takes
-- SIGINT, SIGTERM and SIGHUP alike: the build ends every process of its
-- builder's group, and the CLI exits 1 saying it was interrupted.  POSIX
-- only: Windows has no SIGTERM.
testTerminationCLI :: IO [Bool]
testTerminationCLI = do
  putStrLn "cli/termination"
  if SI.os == "mingw32"
    then do
      putStrLn "  SKIP  POSIX only"
      pure []
    else do
      tmpBase <- getTemporaryDirectory
      let root = tmpBase </> "nova-nix-test-cli-termination"
      ambient <- isolatedStoreEnvironment root
      let pidFile = root </> "descendant"
          errFile = root </> "stderr"
          configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]
          -- The builder records the process it starts whole, through a
          -- rename, then waits for it.
          script = "/bin/sleep 100 & echo $! > " <> pidFile <> ".new && /bin/mv " <> pidFile <> ".new " <> pidFile <> "; wait"
          expression = "derivation { name = \"termination-cli\"; system = builtins.currentSystem; builder = \"/bin/sh\"; args = [ \"-c\" \"" <> script <> "\" ]; }"
          isolated = ("NIX_CONFIG", noCachesConfig <> "sandbox = false\n") : ("NIX_CONF_DIR", root </> "system") : ("NIX_USER_CONF_FILES", "") : filter ((`notElem` configVars) . fst) ambient
          alive pid = (\(code, _, _) -> code == ExitSuccess) <$> Proc.readProcessWithExitCode "/bin/kill" ["-0", pid] ""
          descendantOf = do
            recorded <- waitUntil (Dir.doesFileExist pidFile)
            if recorded then Just . BS8.unpack . BS8.strip <$> BS.readFile pidFile else pure Nothing
          -- Whatever the CLI did, the process the builder started does not
          -- outlive the test.
          killLeft = Dir.doesFileExist pidFile >>= \present -> when present (BS.readFile pidFile >>= \pid -> void (Proc.readProcessWithExitCode "/bin/kill" ["-9", BS8.unpack (BS8.strip pid)] ""))
      bracket_
        (forceRemoveIfExists root >> createDirectoryIfMissing True root)
        (killLeft >> forceRemoveIfExists root)
        ( do
            -- Run by its path, so the signal reaches the CLI itself.
            exe <- builtExecutable
            (code, descendant) <- withBinaryFile errFile WriteMode $ \errHandle ->
              Proc.withCreateProcess ((Proc.proc exe ["build", "--expr", expression, "--store", root </> "store", "--no-out-link"]) {Proc.env = Just isolated, Proc.std_err = Proc.UseHandle errHandle}) $ \_ _ _ cli -> do
                descendant <- descendantOf
                cliPid <- Proc.getPid cli
                for_ cliPid $ \pid -> Proc.readProcessWithExitCode "/bin/kill" ["-TERM", show pid] ""
                (,) <$> Proc.waitForProcess cli <*> pure descendant
            gone <- maybe (pure False) (\pid -> waitUntil (not <$> alive pid)) descendant
            said <- BS8.lines <$> BS.readFile errFile
            sequence
              [ runTest "SIGTERM to the CLI mid-build ends its builder's group, and the CLI says it was interrupted and exits 1" $
                  assertEqual "the builder's process, recorded and gone" True gone
                    `andThen` assertEqual "exit" (ExitFailure 1) code
                    `andThen` assertEqual "said" True ("error: interrupted by the user" `elem` said)
              ]
        )

-- | Every session the CLI makes builds under the sandbox settings, an
-- import from a derivation included: under @sandbox = true@ a derivation
-- that sets @__noChroot@ is refused with upstream's error, which is decided
-- before the system is probed and so holds on every platform, and under
-- @--relaxed-sandbox@, given after the command, it builds unsandboxed.
-- Each run has a store of its own, so none finds an output another built.
-- A read-only session writes no @.drv@, and builds only a derivation the
-- store holds and only an output that may not be substituted, so for
-- @eval@ and @trust@ a read-write evaluation of the derivation's path
-- writes it first, building nothing, and the derivation sets
-- @allowSubstitutes = false@.
testSandboxSessionsCLI :: IO [Bool]
testSandboxSessionsCLI = withTestShell $ \shell -> do
  putStrLn "cli/sandbox-sessions"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-sandbox-sessions"
  ambient <- isolatedStoreEnvironment root
  let configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CACHE_HOME"]
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig <> "sandbox = true\n")
          : ("NIX_CONF_DIR", root </> "system")
          : ("NIX_USER_CONF_FILES", "")
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CACHE_HOME", root </> "cache")
          : filter ((`notElem` configVars) . fst) ambient
      runCLI store args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args ++ ["--store", root </> store])) {Proc.env = Just isolatedEnv})
          ""
      nixString text = "\"" <> T.replace "${" "\\${" (T.replace "\"" "\\\"" (T.replace "\\" "\\\\" text)) <> "\""
      unsandboxable name script extra =
        "derivation { name = " <> nixString name <> "; system = builtins.currentSystem; builder = " <> nixString shell <> "; args = [ \"-c\" " <> nixString script <> " ]; __noChroot = true; allowSubstitutes = false; " <> extra <> " }"
      made = unsandboxable "sandbox-session-read" "printf made > $out" ""
      reading = "builtins.readFile (" <> made <> ")"
      top = unsandboxable "sandbox-session-top" "printf %s \"$made\" > $out" ("made = " <> reading <> ";")
      writingDrv = ["eval", "--read-write-mode", "--expr", T.unpack ("(" <> made <> ").drvPath")]
      sessions :: [(Text, [[String]], [String], Text)]
      sessions =
        [ ("eval", [writingDrv], ["eval"], reading),
          ("eval --read-write-mode", [], ["eval", "--read-write-mode"], reading),
          ("build", [], ["build", "--no-out-link"], top),
          ("trust", [writingDrv], ["trust"], top)
        ]
      refusal = "has '__noChroot' set, but that's not allowed when 'sandbox' is 'true'"
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      runSession (index, (label, preparing, command, expression)) = do
        let refusedStore = "refused-" <> show index
            relaxedStore = "relaxed-" <> show index
        refusedPrepared <- traverse (runCLI refusedStore) preparing
        refused <- runCLI refusedStore (command ++ ["--expr", T.unpack expression])
        relaxedPrepared <- traverse (runCLI relaxedStore) preparing
        relaxed <- runCLI relaxedStore (take 1 command ++ ["--relaxed-sandbox"] ++ drop 1 command ++ ["--expr", T.unpack expression])
        pure (label, refusedPrepared ++ relaxedPrepared, refused, relaxed)
  bracket_
    (forceRemoveIfExists root)
    (forceRemoveIfExists root)
    ( do
        runs <- traverse runSession (zip [0 :: Int ..] sessions)
        sequence
          [ runTest (label <> " refuses a __noChroot derivation an evaluation builds under sandbox = true, and builds it under --relaxed-sandbox") $
              case (filter (\(code, _, _) -> code /= ExitSuccess) prepared, refused, relaxed) of
                ([], (ExitFailure _, _, refusedErr), (ExitSuccess, _, _)) | refusal `T.isInfixOf` T.pack refusedErr -> Pass
                (failedPreparing, _, _) -> Fail ("preparing: " <> T.intercalate ", " (map outcome failedPreparing) <> "; refused: " <> outcome refused <> "; relaxed: " <> outcome relaxed)
          | (label, prepared, refused, relaxed) <- runs
          ]
    )

-- | nix.conf's cores reaches a builder the CLI runs, and with nothing
-- setting it, or a cores of 0, the builder is told the machine's count, a
-- positive number.
testBuildCoresCLI :: IO [Bool]
testBuildCoresCLI = withTestShell $ \shell -> do
  putStrLn "cli/build-cores"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-build-cores"
  ambient <- isolatedStoreEnvironment root
  let configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]
      -- No nix.conf of the machine's is read: the system file is looked
      -- for under the run's root and an empty NIX_USER_CONF_FILES names
      -- no user file, so NIX_CONFIG alone sets cores.
      buildWith nixConfig store =
        Proc.readCreateProcessWithExitCode
          ( (Proc.proc "cabal" ["run", "-v0", "exe:nova-nix", "--", "build", "--expr", expression, "--store", root </> store, "--no-out-link"])
              { Proc.env =
                  Just
                    ( ("NIX_CONFIG", noCachesConfig <> nixConfig)
                        : ("NIX_CONF_DIR", root </> "system")
                        : ("NIX_USER_CONF_FILES", "")
                        : filter ((`notElem` configVars) . fst) ambient
                    )
              }
          )
          ""
      nixString text = "\"" <> T.replace "${" "\\${" (T.replace "\"" "\\\"" (T.replace "\\" "\\\\" text)) <> "\""
      expression =
        T.unpack
          ("derivation { name = \"cores-cli\"; system = builtins.currentSystem; builder = " <> nixString shell <> "; args = [ \"-c\" \"echo $NIX_BUILD_CORES > $out\" ]; }")
      echoed (code, out, err) = case (code, listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))) of
        (ExitSuccess, Just path) -> Right . T.strip <$> TIO.readFile path
        _ -> pure (Left ("exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err))
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        configured <- buildWith "cores = 3\n" "configured" >>= echoed
        unset <- buildWith "" "unset" >>= echoed
        zero <- buildWith "cores = 0\n" "zero" >>= echoed
        hardware <- Cores.hardwareConcurrency
        sequence
          [ runTest "nix.conf's cores is a CLI build's NIX_BUILD_CORES" $
              assertEqual "configured" (Right "3") configured,
            -- Off Linux there is no cgroup limit to read, so the count is
            -- the hardware's; on Linux the runner's cgroup may limit it.
            runTest "with nothing setting cores a CLI build is told the machine's count" $
              case unset of
                Right value
                  | Just (count :: Word32) <- readMaybe (T.unpack value),
                    count > 0,
                    SI.os == "linux" || count == Cores.defaultCores Nothing hardware ->
                      Pass
                other -> Fail ("unset: " <> T.pack (show other) <> "; hardware count " <> T.pack (show hardware)),
            runTest "a cores of 0 is told the same count as nothing setting it" $
              assertEqual "zero" unset zero
          ]
    )

-- | A target and its arguments through the real CLI: a directory's
-- @default.nix@, a @\<NAME\>@ the search path finds, read as
-- @import \<NAME\>@ reads it, and a function called with @--arg@ and
-- @--argstr@, its defaults filling the rest, as @nix-instantiate --eval@
-- and @nix-build@ call one.  @eval@ calls a function only when an
-- argument is given, and under @--aterm@ always; @build@ calls the value
-- before @-A@ selects from it and once it has.  Where the command line
-- can hold a byte with no UTF-8 reading (POSIX), each value it gives
-- keeps that byte, as does the data directory @NIX_DATA_DIR@ names, which
-- is no search path entry whatever its name holds.
testTargetArgsCLI :: IO [Bool]
testTargetArgsCLI = withTestShell $ \shell -> do
  putStrLn "cli/target-args"
  projectDir <- Dir.getCurrentDirectory
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-target-args"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH"]) ambient
      cliArgs args = ["run", "-v0", "exe:nova-nix", "--"] ++ args
      runCLIWith environment args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (cliArgs args)) {Proc.env = Just environment})
          ""
      runCLI = runCLIWith isolatedEnv
      -- cabal finds the project from the directory it runs in, so the
      -- project is named for a run in another directory.
      runCLIIn dir args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "--project-dir", projectDir, "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv, Proc.cwd = Just dir})
          ""
      -- Read as bytes: a message's position may name a guillemet-quoted
      -- origin, which the locale's encoding need not decode.
      runCLIBytes args = runWithBytes "cabal" isolatedEnv (cliArgs args) ""
      build args = runCLI (["build", "--store", root </> "store", "--no-out-link"] ++ args)
      builder = nixQuotedPath (T.unpack shell)
      derivationWriting name content = "derivation { name = " <> name <> "; system = builtins.currentSystem; builder = " <> builder <> "; args = [ \"-c\" \"printf " <> content <> " > $out\" ]; }"
      files =
        [ ("f.nix", "{ x, y ? 2 }: x + y"),
          ("needs.nix", "{ x, y }: x"),
          ("only-x.nix", "{ x }: x"),
          ("evaldir" </> "default.nix", "\"read from default.nix\""),
          ("pkg" </> "default.nix", "{ name ? \"pkg\" }: " <> derivationWriting "name" "pkg"),
          ("nixpkgs" </> "default.nix", "{ ... }: { hello = " <> derivationWriting "\"hello\"" "hello" <> "; }"),
          ("syntax.nix", "{\n  a = 1;\n  b = ;\n  c = 3;\n}\n"),
          ("syntax-crlf.nix", "{\r\n  a = 1;\r\n  b = ;\r\n}\r\n"),
          ("syntax-empty.nix", ""),
          ("imports-syntax.nix", "import ./syntax.nix\n"),
          ("scoped-syntax.nix", "builtins.scopedImport { } ./syntax.nix\n"),
          ("ellipsis.nix", "{ x, ... }@given: given.z"),
          ("functor.nix", "{ k = 10; __functor = self: { x }: x + self.k; }"),
          ("undefined.nix", "{\n  a = 1;\n  b = y;\n}\n"),
          -- A terminal's hyperlinks, one ended by a bell and one by ESC and
          -- a backslash, in a message and on the lines around a position.
          ("thrown-hyperlink.nix", "throw \"a\ESC]8;;http://x\alink\ESC]8;;\ESC\\\\b\"\n"),
          ("undefined-hyperlink.nix", "{\n  a = \"\ESC]8;;http://x\alink\ESC]8;;\a\";\n  b = y; # \ESC]8;;http://x\ESC\\link\ESC]8;;\ESC\\\n}\n")
        ]
      -- A store path holding a default.nix whose value is a path literal,
      -- which names a place in the store path when the file is read as
      -- import reads it, and the file's on-disk directory otherwise.
      storeDerivation = "derivation { name = \"store-target\"; system = builtins.currentSystem; " <> hostToolsAttrs <> "builder = " <> builder <> "; args = [ \"-c\" \"mkdir $out; printf ./data > $out/default.nix; printf hi > $out/data\" ]; }"
      md5OfFf = "\"00594fd4f42ba43fc1ca0427a0576295\""
      lastLine out = listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))
      printed (code, out, _) = case code of
        ExitSuccess -> lastLine out
        ExitFailure _ -> Nothing
      errorLines (code, _, err) = (code, lines (filter (/= '\r') err))
      reportLines (code, _, err) = (code, BS8.lines (BS8.filter (/= '\r') err))
      -- A syntax error of a file: its message, its position, which names
      -- the file by a path of the test's root, and the lines under it.
      syntaxReport place excerpt run = case reportLines run of
        (ExitFailure 1, message : position : under)
          | "       at " `BS.isPrefixOf` position,
            place `BS.isSuffixOf` position ->
              assertEqual "report" ("error: unexpected ';'" : excerpt) (message : under)
        other -> Fail (T.pack (show other))
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      prints expected run = if printed run == Just expected then Pass else Fail (outcome run)
      missingArgumentLines name =
        [ "error: cannot evaluate a function that has an argument without a value ('" <> name <> "')",
          "       Nix attempted to evaluate a function as a top level expression; in",
          "       this case it must have its arguments supplied either by default",
          "       values, or passed explicitly with '--arg' or '--argstr'. See",
          "       https://nix.dev/manual/nix/stable/language/syntax.html#functions."
        ]
      at = (root </>)
  bracket_
    ( do
        forceRemoveIfExists root
        mapM_ (\(name, source) -> createDirectoryIfMissing True (takeDirectory (at name)) >> BS.writeFile (at name) (TE.encodeUtf8 source)) files
    )
    (forceRemoveIfExists root)
    ( do
        uncalled <- runCLI ["eval", at "f.nix"]
        called <- runCLI ["eval", "--arg", "x", "1", at "f.nix"]
        stringArg <- runCLI ["eval", "--argstr", "s", "hi", "--expr", "{ s }: s + \"!\""]
        missing <- runCLI ["eval", "--arg", "y", "1", at "needs.nix"]
        unused <- runCLI ["eval", "--arg", "x", "1", "--arg", "z", "throw \"never\"", at "only-x.nix"]
        directory <- runCLI ["eval", at "evaldir"]
        -- nix-instantiate reads ./default.nix given no file, and nix-build
        -- builds . given no target (nix-instantiate.cc and nix-build.cc).
        noTargetEval <- runCLIIn (at "evaldir") ["eval"]
        noTargetBuild <- runCLIIn (at "pkg") ["build", "--store", root </> "store", "--no-out-link"]
        noTargetInstantiate <- runCLIIn (at "pkg") ["instantiate", "--store", root </> "store"]
        noTargetTrust <- runCLIIn (at "pkg") ["trust", "--store", root </> "store"]
        createDirectoryIfMissing True (at "empty")
        noDefault <- runCLIIn (at "empty") ["eval"]
        noDefaultBuild <- runCLIIn (at "empty") ["build", "--store", root </> "store", "--no-out-link"]
        instantiated <- runCLI ["instantiate", "--store", root </> "store", at "pkg"]
        trusted <- runCLI ["trust", "--store", root </> "store", at "pkg"]
        defaulted <- build [at "pkg"]
        renamed <- build ["--argstr", "name", "renamed", at "pkg"]
        found <- build ["-I", "nixpkgs=" <> at "nixpkgs", "<nixpkgs>", "-A", "hello"]
        imported <- build ["-I", "nixpkgs=" <> at "nixpkgs", "--expr", "(import <nixpkgs> { }).hello"]
        notFound <- build ["<nope>"]
        builtContent <- traverse BS.readFile (printed found)
        ellipsis <- runCLI ["eval", "--arg", "x", "1", "--arg", "z", "2", at "ellipsis.nix"]
        functor <- runCLI ["eval", "--arg", "x", "1", at "functor.nix"]
        strictCalled <- runCLI ["eval", "--strict", "--arg", "x", "1", "--expr", "{ x }: { a = x + 1; }"]
        lazyCalled <- runCLI ["eval", "--arg", "x", "1", "--expr", "{ x }: { a = x + 1; }"]
        (mergedCode, _, mergedErr) <- runCLIBytes ["eval", "--arg", "x", "{ zz = 1; }", "--arg", "y", "{ a = { pp = 1; zz = 1; }; a = { pp = 2; zz = 2; }; }", "--expr", "{ x, y }: 1"]
        syntaxExpr <- runCLIBytes ["eval", "--expr", "1 +"]
        syntaxTabs <- runCLIBytes ["eval", "--expr", "{\ta = 1;\tb = ; }"]
        syntaxFormal <- runCLIBytes ["eval", "--expr", "{ a, a }: 1"]
        syntaxArg <- runCLIBytes ["eval", "--arg", "x", "1 +", "--expr", "{ x }: x"]
        syntaxFile <- runCLIBytes ["eval", at "syntax.nix"]
        syntaxCrlf <- runCLIBytes ["eval", at "syntax-crlf.nix"]
        syntaxEmpty <- runCLIBytes ["eval", at "syntax-empty.nix"]
        syntaxImported <- runCLIBytes ["eval", at "imports-syntax.nix"]
        syntaxScoped <- runCLIBytes ["eval", at "scoped-syntax.nix"]
        (unboundCode, _, unboundErr) <- runCLIBytes ["eval", "--expr", "let a = 1; in a + b"]
        (unboundFileCode, _, unboundFileErr) <- runCLIBytes ["eval", at "undefined.nix"]
        (thrownLinkCode, _, thrownLinkErr) <- runCLIBytes ["eval", at "thrown-hyperlink.nix"]
        (unboundLinkCode, _, unboundLinkErr) <- runCLIBytes ["eval", at "undefined-hyperlink.nix"]
        aterm <- runCLI ["eval", "--aterm", at "pkg"]
        storeOutput <- build ["--expr", T.unpack storeDerivation]
        let storeBase = maybe "" takeFileName (printed storeOutput)
            storeEntry = "st=/nix/store/" <> storeBase
        storeTarget <- runCLI ["eval", "--store", root </> "store", "-I", storeEntry, "<st>"]
        storeImport <- runCLI ["eval", "--store", root </> "store", "-I", storeEntry, "--expr", "import <st>"]
        -- `-` reads the expression from standard input, which the binary,
        -- run by its path, is given whole; a relative path in it resolves
        -- against the working directory, the project's.
        exe <- builtExecutable
        let fromStdin args input = (\(code, out, err) -> (code, BS8.lines (BS8.filter (/= '\r') out), BS8.lines (BS8.filter (/= '\r') err))) <$> runWithBytes exe isolatedEnv args input
            pkgSource = maybe "" TE.encodeUtf8 (lookup ("pkg" </> "default.nix") files)
        stdinValue <- fromStdin ["eval", "-"] "{ x = 1 + 2; }.x"
        stdinRelative <- fromStdin ["eval", "-"] "./."
        stdinPositions <- fromStdin ["eval", "--strict", "-"] "[ __curPos (builtins.unsafeGetAttrPos \"a\" { a = 1; }) ]"
        stdinUnbound <- fromStdin ["eval", "-"] "let a = 1; in a + b"
        stdinLambda <- fromStdin ["eval", "-"] "let f = x: x; in \"${f}\""
        stdinInstantiated <- fromStdin ["instantiate", "--store", root </> "store", "-"] pkgSource
        bytes <-
          if SI.os == "mingw32"
            then [True] <$ putStrLn "  SKIP  a command-line value keeps a byte with no UTF-8 reading: a Windows command line cannot hold one"
            else do
              -- The shell makes the byte, 0xFF, so no codec on this side
              -- stands between it and the binary's arguments, and the
              -- binary runs itself: cabal run drops such a byte from the
              -- arguments it passes on (cabal-install 3.18.2).  Run by
              -- its path, the binary takes an environment whose home holds
              -- no channels, which a lookup path that is printed must not
              -- find.
              let emptyHomeEnv = withEmptyHome root isolatedEnv
                  withFf script =
                    Proc.readCreateProcessWithExitCode
                      ((Proc.proc (T.unpack shell) ["-c", "ff=$(printf '\\377'); " <> script, exe, at "evaldir"]) {Proc.env = Just emptyHomeEnv})
                      ""
              argstr <- withFf "exec \"$0\" eval --argstr s \"$ff\" --expr '{ s }: builtins.hashString \"md5\" s'"
              argExpr <- withFf "exec \"$0\" eval --arg s \"\\\"$ff\\\"\" --expr '{ s }: builtins.hashString \"md5\" s'"
              expr <- withFf "exec \"$0\" eval --expr \"builtins.hashString \\\"md5\\\" \\\"$ff\\\"\""
              searchName <- withFf "NIX_PATH=\"$ff=$1\" exec \"$0\" eval \"<$ff>\""
              badName <- withFf "exec \"$0\" eval --arg \"$ff\" 1 --expr '{ ... }: 1'"
              nixPathName <- withFf "exec \"$0\" eval -I \"$ff=$1\" \"<$ff>\""
              dataDirEntry <- withFf "NIX_DATA_DIR=\"$1$ff\" exec \"$0\" eval --expr 'builtins.nixPath'"
              dataDirLookup <- withFf "NIX_DATA_DIR=\"$1$ff\" exec \"$0\" eval --expr '<nix/fetchurl.nix>'"
              -- A directory name may hold '=' and ':', which NIX_PATH syntax
              -- reads as a prefix's end and an entry's end, and the data dir
              -- is a path, not that syntax.  A Windows file name cannot hold
              -- ':', so this case runs only where this block does.
              let punctuatedDir = at "data=dir:name"
              createDirectoryIfMissing True (punctuatedDir </> "nix")
              BS.writeFile (punctuatedDir </> "nix" </> "fetchurl.nix") "\"read through the data dir\""
              punctuatedDataDir <-
                Proc.readCreateProcessWithExitCode
                  ( (Proc.proc exe ["eval", "--strict", "--expr", "[ builtins.nixPath (import <nix/fetchurl.nix>) <nix/fetchurl.nix> ]"])
                      { Proc.env = Just (("NIX_DATA_DIR", punctuatedDir) : filter ((/= "NIX_DATA_DIR") . fst) emptyHomeEnv)
                      }
                  )
                  ""
              badAttrPath <- withFf "exec \"$0\" build --expr '{ }' -A \"$ff\""
              -- Restricted evaluation allows no root with no UTF-8 reading,
              -- and looks for it all the same as it starts, as upstream
              -- looks for every root it allows, so a lookup that reaches
              -- this one, outside every allowed root, passes it over.
              unreadableRoot <- withFf "exec \"$0\" eval --strict --restrict-eval -I \"/nova-nix-test-nonexistent/missing-$ff\" -I \"foo=$1\" --expr '[ <foo/default.nix> <foo/default.nix> ]'"
              -- A lookup gives what it finds with every symlink followed.
              defaultFile <- T.unpack . canonPathValue . T.pack <$> Dir.canonicalizePath (at "evaldir" </> "default.nix")
              sequence
                [ runTest "--argstr keeps a byte with no UTF-8 reading" $
                    prints md5OfFf argstr,
                  runTest "--arg parses its expression's bytes" $
                    prints md5OfFf argExpr,
                  runTest "--expr parses its expression's bytes" $
                    prints md5OfFf expr,
                  runTest "a <NAME> is looked up by its bytes" $
                    prints "\"read from default.nix\"" searchName,
                  runTest "an argument name with no UTF-8 reading is refused, as an attribute name here is text" $
                    assertEqual "name" (ExitFailure 1, ["error: --arg: invalid UTF-8 in argument name"]) (errorLines badName),
                  runTest "an -I entry is looked up by its bytes" $
                    prints "\"read from default.nix\"" nixPathName,
                  runTest "a data dir whose name has a byte with no UTF-8 reading is no search path entry" $
                    prints "[ ]" dataDirEntry,
                  runTest "a <nix/...> lookup through such a data dir is refused as one through NIX_PATH is, not given a misspelt path" $
                    assertEqual "lookup" (ExitFailure 1, ["error: builtins.findFile: invalid UTF-8 in string"]) (errorLines dataDirLookup),
                  runTest "a data dir holding = and : is no search path entry, and a lookup gives its file's path whole" $
                    prints ("[ [ ] \"read through the data dir\" " <> T.unpack (canonPathValue (T.pack (punctuatedDir </> "nix" </> "fetchurl.nix"))) <> " ]") punctuatedDataDir,
                  runTest "an -A path with no UTF-8 reading is refused, as an attribute name here is text" $
                    assertEqual "attribute path" (ExitFailure 1, ["error: the attribute path is not valid UTF-8"]) (errorLines badAttrPath),
                  -- The warning names the root by its UTF-8 reading, U+FFFD
                  -- for the byte, where upstream writes the byte.
                  runTest "a root with no UTF-8 reading that is not there is warned of once as restricted evaluation starts, and the next root is found" $
                    assertEqual
                      "restricted lookups"
                      (ExitSuccess, Just ("[ " <> defaultFile <> " " <> defaultFile <> " ]"), ["warning: Nix search path entry '/nova-nix-test-nonexistent/missing-\xfffd' does not exist, ignoring"])
                      (case unreadableRoot of (code, out, err) -> (code, lastLine out, lines (filter (/= '\r') err)))
                ]
        -- A FILE that is no regular file is refused as an import's read
        -- refuses it: a device, and a FIFO, a pipe as a shell's <(...)
        -- gives one, once a writer opens it.
        nonRegular <-
          if SI.os == "mingw32"
            then [True] <$ putStrLn "  SKIP  a FILE that is a device or a FIFO: Windows has neither"
            else do
              deviceFile <- runCLI ["eval", "/dev/null"]
              Proc.callProcess "mkfifo" [at "pipe"]
              let writing = Proc.spawnProcess "/bin/sh" ["-c", "printf 1 > \"$0\"", at "pipe"]
                  ended writer = Proc.terminateProcess writer >> void (Proc.waitForProcess writer)
              pipeFile <- bracket writing ended (const (timeout startWaitMicros (runCLI ["eval", at "pipe"])))
              pipeShown <- T.unpack . canonPathValue . T.pack <$> Dir.canonicalizePath (at "pipe")
              sequence
                [ runTest "a FILE that is a device is refused as no regular file" $
                    assertEqual "device" (ExitFailure 1, ["error: file '/dev/null' is not a regular file"]) (errorLines deviceFile),
                  runTest "a FILE that is a FIFO is refused as no regular file once a writer opens it" $ case pipeFile of
                    Nothing -> Fail "the read did not return once a writer opened the FIFO"
                    Just run -> assertEqual "FIFO" (ExitFailure 1, ["error: file '" <> pipeShown <> "' is not a regular file"]) (errorLines run)
                ]
        (++ bytes ++ nonRegular)
          <$> sequence
            [ runTest "eval prints a function given no argument, as nix-instantiate --eval does" $
                prints "<LAMBDA>" uncalled,
              runTest "eval calls a function with --arg, its default filling the rest" $
                prints "3" called,
              runTest "eval calls a function with --argstr's string" $
                prints "\"hi!\"" stringArg,
              runTest "a function missing an argument fails with upstream's message" $
                assertEqual "missing" (ExitFailure 1, missingArgumentLines "x") (errorLines missing),
              runTest "an --arg the function does not take is neither passed nor evaluated" $
                prints "1" unused,
              runTest "eval reads a directory's default.nix" $
                prints "\"read from default.nix\"" directory,
              runTest "eval given no target reads ./default.nix, as nix-instantiate does" $
                prints "\"read from default.nix\"" noTargetEval,
              runTest "build given no target builds the working directory's default.nix, as nix-build builds ." $
                case (printed noTargetBuild, printed defaulted) of
                  (Just built, Just expected) | built == expected -> Pass
                  _ -> Fail ("no target: " <> outcome noTargetBuild <> "; the directory named: " <> outcome defaulted),
              runTest "instantiate given no target writes the derivation ./default.nix holds, as nix-instantiate does" $
                case (printed noTargetInstantiate, printed instantiated) of
                  (Just written, Just expected) | written == expected, "-pkg.drv" `isSuffixOf` written -> Pass
                  _ -> Fail ("no target: " <> outcome noTargetInstantiate <> "; the directory named: " <> outcome instantiated),
              runTest "trust given no target reports on the working directory's default.nix" $
                case (noTargetTrust, trusted) of
                  ((ExitSuccess, report, _), (ExitSuccess, expected, _))
                    | report == expected, "Builders outside the closure: 1" `elem` lines (filter (/= '\r') report) -> Pass
                  _ -> Fail ("no target: " <> outcome noTargetTrust <> "; the directory named: " <> outcome trusted),
              runTest "eval given no target where no default.nix exists fails naming ./default.nix" $
                case errorLines noDefault of
                  (ExitFailure 1, line : _) | "cannot read ./default.nix: " `isPrefixOf` line -> Pass
                  _ -> Fail (outcome noDefault),
              runTest "build given no target where no default.nix exists fails naming ." $
                case errorLines noDefaultBuild of
                  (ExitFailure 1, line : _) | "cannot read .: " `isPrefixOf` line -> Pass
                  _ -> Fail (outcome noDefaultBuild),
              runTest "build reads a directory's default.nix and calls its function with the defaults" $
                case printed defaulted of
                  Just path | "-pkg" `isSuffixOf` path -> Pass
                  _ -> Fail (outcome defaulted),
              runTest "build calls the function with --argstr's string" $
                case printed renamed of
                  Just path | "-renamed" `isSuffixOf` path -> Pass
                  _ -> Fail (outcome renamed),
              runTest "build <nixpkgs> -A hello calls the function the search path finds and selects from what it gives" $
                if isJust (printed found) && printed found == printed imported && builtContent == Just "hello"
                  then Pass
                  else Fail (outcome found <> "; the import: " <> outcome imported),
              runTest "a <NAME> the search path does not hold fails as the expression <NAME> does" $
                assertEqual "not found" (ExitFailure 1, ["error: file 'nope' was not found in the Nix search path (add it using $NIX_PATH or -I)"]) (errorLines notFound),
              runTest "a function that takes ... is passed every argument" $
                prints "2" ellipsis,
              runTest "a set with __functor is called as the function its functor gives" $
                prints "11" functor,
              runTest "--strict evaluates the whole of what the call gives" $
                prints "{ a = 2; }" strictCalled `andThen` prints "{ a = <CODE>; }" lazyCalled,
              -- Each --arg expression is parsed into the symbol table the
              -- ones before it filled, as upstream's getAutoArgs parses
              -- them, so a merge in y meets the name x interned first.
              runTest "an --arg expression is parsed after the names of the ones before it are interned" $
                assertEqual
                  "merge"
                  ( ExitFailure 1,
                    map
                      TE.encodeUtf8
                      [ "error: attribute 'a.zz' already defined at \x00ABstring\x00BB:1:17",
                        "       at \x00ABstring\x00BB:1:42:",
                        "            1| { a = { pp = 1; zz = 1; }; a = { pp = 2; zz = 2; }; }",
                        "             |" <> T.replicate 42 " " <> "^"
                      ]
                  )
                  (mergedCode, BS8.lines (BS8.filter (/= '\r') mergedErr)),
              -- Upstream follows a syntax error's position with the lines
              -- of source around it and a caret under its column, as it
              -- follows any position (printPosMaybe in error.cc).
              runTest "a syntax error in an expression is reported at its position, above the line and a caret past its end" $
                assertEqual
                  "expression"
                  (ExitFailure 1, map TE.encodeUtf8 ["error: unexpected end of input", "       at \x00ABstring\x00BB:1:4:", "            1| 1 +", "             |    ^"])
                  (reportLines syntaxExpr),
              runTest "a syntax error in an --arg expression is reported above its line" $
                assertEqual
                  "argument"
                  (ExitFailure 1, map TE.encodeUtf8 ["error: unexpected end of input", "       at \x00ABstring\x00BB:1:4:", "            1| 1 +", "             |    ^"])
                  (reportLines syntaxArg),
              runTest "a duplicate formal is reported above its line" $
                assertEqual
                  "formal"
                  (ExitFailure 1, map TE.encodeUtf8 ["error: duplicate formal function argument 'a'", "       at \x00ABstring\x00BB:1:6:", "            1| { a, a }: 1", "             |      ^"])
                  (reportLines syntaxFormal),
              -- The logger runs a tab to the next multiple of eight
              -- columns, counted through the whole report from its lead
              -- on, so the message above a line decides where its tabs
              -- stop (filterANSIEscapes in terminal.cc).
              runTest "a syntax error on a line with tabs is reported with each tab run to its stop in the report" $
                assertEqual
                  "tabs"
                  (ExitFailure 1, map TE.encodeUtf8 ["error: unexpected ';'", "       at \x00ABstring\x00BB:1:14:", "            1| {   a = 1;  b = ; }", "             |" <> T.replicate 14 " " <> "^"])
                  (reportLines syntaxTabs),
              runTest "a syntax error in a file is reported above the lines before, at and after its position" $
                syntaxReport "syntax.nix:3:7:" ["            2|   a = 1;", "            3|   b = ;", "             |       ^", "            4|   c = 3;"] syntaxFile,
              runTest "a syntax error in a file whose lines end in CRLF is reported above lines without their endings" $
                syntaxReport "syntax-crlf.nix:3:7:" ["            2|   a = 1;", "            3|   b = ;", "             |       ^", "            4| }"] syntaxCrlf,
              runTest "a syntax error in an empty file is reported at its position alone" $
                case reportLines syntaxEmpty of
                  (ExitFailure 1, ["error: unexpected end of input", position]) | "syntax-empty.nix:1:1:" `BS.isSuffixOf` position -> Pass
                  other -> Fail (T.pack (show other)),
              runTest "a syntax error in an imported file is reported above the file's lines" $
                syntaxReport "syntax.nix:3:7:" ["            2|   a = 1;", "            3|   b = ;", "             |       ^", "            4|   c = 3;"] syntaxImported,
              runTest "a syntax error in a file imported in a scope is reported above the file's lines" $
                syntaxReport "syntax.nix:3:7:" ["            2|   a = 1;", "            3|   b = ;", "             |       ^", "            4|   c = 3;"] syntaxScoped,
              -- Upstream follows the message with the position and the
              -- lines of source around it (printPosMaybe in error.cc).
              runTest "an undefined variable is reported at its position, above the lines around it" $
                assertEqual
                  "expression"
                  (ExitFailure 1, map TE.encodeUtf8 ["error: undefined variable 'b'", "       at \x00ABstring\x00BB:1:19:", "            1| let a = 1; in a + b", "             |                   ^"])
                  (unboundCode, BS8.lines (BS8.filter (/= '\r') unboundErr)),
              -- The file is named by the path given, which is checked by
              -- its name alone.
              runTest "an undefined variable in a file is reported at its position in the file" $
                case (unboundFileCode, BS8.lines (BS8.filter (/= '\r') unboundFileErr)) of
                  (ExitFailure 1, message : position : excerpt)
                    | "       at " `BS.isPrefixOf` position,
                      "undefined.nix:3:7:" `BS.isSuffixOf` position ->
                        assertEqual
                          "file"
                          ("error: undefined variable 'y'" : ["            2|   a = 1;", "            3|   b = y;", "             |       ^", "            4| }"])
                          (message : excerpt)
                  other -> Fail (T.pack (show other)),
              -- The logger drops an operating system command with all it
              -- holds, as upstream's does (filterANSIEscapes in terminal.cc).
              runTest "a thrown message is printed without the terminal hyperlinks it holds" $
                assertEqual "message" (ExitFailure 1, ["error: alinkb"]) (thrownLinkCode, BS8.lines (BS8.filter (/= '\r') thrownLinkErr)),
              runTest "the lines of source under a position are printed without the terminal hyperlinks they hold" $
                case (unboundLinkCode, BS8.lines (BS8.filter (/= '\r') unboundLinkErr)) of
                  (ExitFailure 1, message : _ : excerpt) ->
                    assertEqual
                      "file"
                      ("error: undefined variable 'y'" : ["            2|   a = \"link\";", "            3|   b = y; # link", "             |       ^", "            4| }"])
                      (message : excerpt)
                  other -> Fail (T.pack (show other)),
              runTest "--aterm takes a file target and calls its function with the defaults" $
                case printed aterm of
                  Just line | "Derive(" `isPrefixOf` line, "-pkg\"" `isInfixOf` line -> Pass
                  _ -> Fail (outcome aterm),
              runTest "a <NAME> in the store is read as import <NAME> reads it, its path literals naming places in the store path" $
                case (printed storeTarget, printed storeImport) of
                  (Just fromTarget, Just fromImport)
                    | not (null storeBase), fromTarget == fromImport, fromTarget == "/nix/store/" <> storeBase <> "/data" -> Pass
                  _ -> Fail (outcome storeOutput <> "; the target: " <> outcome storeTarget <> "; the import: " <> outcome storeImport),
              runTest "- evaluates the expression read from standard input, its relative paths against the working directory" $
                assertEqual "value" (ExitSuccess, ["3"], []) stdinValue
                  `andThen` assertEqual "relative path" (ExitSuccess, [TE.encodeUtf8 (canonPathValue (T.pack projectDir))], []) stdinRelative,
              -- Upstream names standard input in a position, which no
              -- file stands behind (Pos::Stdin in position.cc).
              runTest "a position in what - reads names standard input in a message, and no file in a value" $
                assertEqual "positions" (ExitSuccess, ["[ null null ]"], []) stdinPositions
                  `andThen` assertEqual
                    "undefined variable"
                    (ExitFailure 1, [], map TE.encodeUtf8 ["error: undefined variable 'b'", "       at \x00ABstdin\x00BB:1:19:", "            1| let a = 1; in a + b", "             |                   ^"])
                    stdinUnbound
                  `andThen` assertEqual
                    "a function's position"
                    (ExitFailure 1, Just (TE.encodeUtf8 "       error: cannot coerce a function to a string: \x00ABlambda f @ \x00ABstdin\x00BB:1:9\x00BB"))
                    (case stdinLambda of (code, _, err) -> (code, listToMaybe (reverse err))),
              runTest "instantiate - writes the derivation the expression read from standard input holds, as the file holding it gives" $
                case (stdinInstantiated, printed instantiated) of
                  ((ExitSuccess, written, _), Just expected) | listToMaybe (reverse written) == Just (BS8.pack expected) -> Pass
                  _ -> Fail (T.pack (show stdinInstantiated) <> "; the directory named: " <> outcome instantiated)
            ]
    )

-- | @store optimise@ and @auto-optimise-store@ through the real CLI: two
-- paths an evaluation writes with the same bytes are two files until the
-- store is optimised, which says on stderr what it freed and leaves one
-- file with a third name in the links directory, and one file as they are
-- written, or built, where the setting is on.  In a store upstream Nix's
-- database also manages, the optimisation is refused and links nothing.
testStoreOptimiseCLI :: IO [Bool]
testStoreOptimiseCLI = withTestShell $ \shell -> do
  putStrLn "cli/store-optimise"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-optimise"
  forceRemoveIfExists root
  createDirectoryIfMissing True root
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let environment config = ("NIX_CONFIG", noCachesConfig <> config) : filter ((/= "NIX_CONFIG") . fst) ambient
      run config args = Proc.readCreateProcessWithExitCode ((Proc.proc exe args) {Proc.env = Just (environment config)}) ""
      write store config = run config ["eval", "--strict", "--read-write-mode", "--store", root </> store, "--expr", "[ (builtins.toFile \"one\" \"same\\n\") (builtins.toFile \"two\" \"same\\n\") ]"]
      filesOf store = do
        there <- Dir.doesDirectoryExist (root </> store)
        entries <- if there then Dir.listDirectory (root </> store) else pure []
        traverse (fileNames . ((root </> store) </>)) (sort [entry | entry <- entries, any (`isSuffixOf` entry) ["-one", "-two"]])
      oneFile names = case names of
        [(one, _), (two, _)] -> one == two
        _ -> False
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      succeeded ran check = case ran of
        (ExitSuccess, _, _) -> check
        failed -> Fail (outcome failed)
      -- Two derivations whose builders write the same bytes, which a build
      -- of the list builds both of.
      builtTwice =
        T.unpack
          ( "let mk = n: derivation { name = n; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; args = [ \"-c\" \"echo same > $out\" ]; }; in [ (mk \"one\") (mk \"two\") ]"
          )
  plain <- write "plain" ""
  before <- filesOf "plain"
  optimised@(_, _, said) <- run "" ["store", "optimise", "--store", root </> "plain"]
  after <- filesOf "plain"
  auto <- write "auto" "auto-optimise-store = true\n"
  autoFiles <- filesOf "auto"
  built <- run "auto-optimise-store = true\n" ["build", "--no-out-link", "--store", root </> "built", "--expr", builtTwice]
  builtFiles <- filesOf "built"
  -- Two paths written before upstream's database was there.
  let upstreamStore = "up" </> "nix" </> "store"
      upstreamDatabase = root </> "up" </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
  upstreamWritten <- write upstreamStore ""
  createDirectoryIfMissing True (takeDirectory upstreamDatabase)
  BS.writeFile upstreamDatabase ""
  refused@(refusedCode, _, refusedSaid) <- run "" ["store", "optimise", "--store", root </> upstreamStore]
  upstreamFiles <- filesOf upstreamStore
  forceRemoveIfExists root
  sequence
    [ runTest "paths written with the same bytes are two files until the store is optimised" $
        succeeded plain (assertEqual "two files" (False, [1, 1]) (oneFile before, map snd before)),
      runTest "store optimise links them to one file and says what it freed"
        $ succeeded optimised
        $ assertEqual "one file" (True, [3, 3]) (oneFile after, map snd after)
          `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 1 files"] (lines (filter (/= '\r') said)),
      runTest "with auto-optimise-store the paths are one file as they are written" $
        succeeded auto (assertEqual "one file" (True, [3, 3]) (oneFile autoFiles, map snd autoFiles)),
      runTest "with auto-optimise-store two builds' outputs are one file as they are built" $
        succeeded built (assertEqual "one file" (True, [3, 3]) (oneFile builtFiles, map snd builtFiles)),
      runTest "store optimise refuses a store upstream Nix's database also manages, and links nothing" $
        succeeded upstreamWritten $ case lines (filter (/= '\r') refusedSaid) of
          [line] ->
            assertEqual
              "refused"
              (ExitFailure 1, True, True)
              ( refusedCode,
                "store optimise: upstream Nix's database '" `isPrefixOf` line,
                "so nova-nix would optimise none of those paths, which upstream's nix-store --optimise optimises" `isSuffixOf` line
              )
              `andThen` assertEqual "two files" (False, [1, 1]) (oneFile upstreamFiles, map snd upstreamFiles)
          _ -> Fail (outcome refused)
    ]

-- | The link a build makes to its output, through the real CLI run in a
-- directory of the test's own: @./result@ when no flag names another,
-- with @-NAME@ appended for an output other than @out@, each a root that
-- @store gc@ keeps, as nix-build links and roots them; with
-- @--no-out-link@ no link and no root.  The parse and the names are
-- checked on their own first.
testOutLinkCLI :: IO [Bool]
testOutLinkCLI = withTestShell $ \shell -> do
  putStrLn "cli/out-link"
  canLink <- symlinksAvailable
  projectDir <- Dir.getCurrentDirectory
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-out-link"
  ambient <- isolatedStoreEnvironment root
  let linkedDir = root </> "linked"
      multipleDir = root </> "multiple"
      unlinkedDir = root </> "unlinked"
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      -- cabal finds the project from the directory it runs in, which is
      -- the directory the link is made in, so the project is named.
      runIn dir args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "--project-dir", projectDir, "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv, Proc.cwd = Just dir})
          ""
      expression =
        T.unpack
          ( "derivation { name = \"out-link\"; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; outputs = [ \"out\" \"dev\" ]; args = [ \"-c\" \"echo out > $out; echo dev > $dev\" ]; }"
          )
      buildIn dir store flags = runIn dir (["build", "--expr", expression, "--store", root </> store] ++ flags)
      collectIn dir store = runIn dir ["store", "gc", "--store", root </> store]
      -- A list of three derivations whose first two are one.
      multiple =
        T.unpack
          ( "let mk = n: derivation { name = n; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; args = [ \"-c\" \"echo ${n} > $out\" ]; }; in [ (mk \"one\") (mk \"one\") (mk \"two\") ]"
          )
      printedAll (code, out, _) = case code of
        ExitSuccess -> filter (not . null) (lines (filter (/= '\r') out))
        ExitFailure _ -> []
      printed (code, out, _) = case code of
        ExitSuccess -> listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') out))))
        ExitFailure _ -> Nothing
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
      linkTarget path = either (\(_ :: IOException) -> Nothing) Just <$> try (Dir.getSymbolicLinkTarget path)
      parsed = fmap Cli.optCommand . Cli.parseArgs
      buildOf outLink = Cli.CmdBuild (Cli.FromSource (Cli.TargetExpr "1") Nothing) outLink Gen.MakeChanges
  parses <-
    sequence
      [ runTest "build links ./result unless --out-link names another path, or --no-out-link or --no-link none" $
          assertEqual "no flag" (Right (buildOf (Cli.OutLinkAt "result"))) (parsed ["build", "--expr", "1"])
            `andThen` assertEqual "--out-link" (Right (buildOf (Cli.OutLinkAt "out"))) (parsed ["build", "-o", "out", "--expr", "1"])
            `andThen` assertEqual "--no-out-link" (Right (buildOf Cli.NoOutLink)) (parsed ["build", "--expr", "1", "--no-out-link"])
            `andThen` assertEqual "--no-link" (Right (buildOf Cli.NoOutLink)) (parsed ["build", "--no-link", "--expr", "1"])
            `andThen` assertEqual "--no-out-link twice" (Right (buildOf Cli.NoOutLink)) (parsed ["build", "--no-out-link", "--expr", "1", "--no-out-link"]),
        runTest "a --no-out-link after an --out-link links nothing, as nix-build's later flag wins" $
          assertEqual "--no-out-link" (Right (buildOf Cli.NoOutLink)) (parsed ["build", "-o", "out", "--no-out-link", "--expr", "1"])
            `andThen` assertEqual "--no-link" (Right (buildOf Cli.NoOutLink)) (parsed ["build", "-o", "out", "--expr", "1", "--no-link"]),
        runTest "an --out-link after a --no-out-link links its path, as nix-build's later flag wins" $
          assertEqual "--no-out-link" (Right (buildOf (Cli.OutLinkAt "out"))) (parsed ["build", "--no-out-link", "--expr", "1", "--out-link", "out"])
            `andThen` assertEqual "--no-link" (Right (buildOf (Cli.OutLinkAt "out"))) (parsed ["build", "--no-link", "-o", "out", "--expr", "1"]),
        runTest "a second --out-link replaces the first, as nix-build's later flag wins" $
          assertEqual "two links" (Right (buildOf (Cli.OutLinkAt "b"))) (parsed ["build", "-o", "a", "--expr", "1", "--out-link", "b"]),
        runTest "an output other than out is linked with -NAME appended to the out-link, as nix-build names it" $
          assertEqual "out" (Just "result") (Cli.outLinkFor (Cli.OutLinkAt "result") 0 "out")
            `andThen` assertEqual "dev" (Just "result-dev") (Cli.outLinkFor (Cli.OutLinkAt "result") 0 "dev")
            `andThen` assertEqual "second" (Just "result-2") (Cli.outLinkFor (Cli.OutLinkAt "result") 1 "out")
            `andThen` assertEqual "third, an output" (Just "result-3-dev") (Cli.outLinkFor (Cli.OutLinkAt "result") 2 "dev")
            `andThen` assertEqual "a path" (Just ("links" </> "hello-bin")) (Cli.outLinkFor (Cli.OutLinkAt ("links" </> "hello")) 0 "bin")
            `andThen` assertEqual "no link" Nothing (Cli.outLinkFor Cli.NoOutLink 3 "dev")
      ]
  runs <-
    bracket_
      (forceRemoveIfExists root >> mapM_ (createDirectoryIfMissing True) [linkedDir, multipleDir, unlinkedDir])
      (forceRemoveIfExists root)
      ( do
          linked <-
            if not canLink
              then [] <$ putStrLn "  SKIP  a build's link needs symlink privilege"
              else do
                outBuilt <- buildIn linkedDir "linked-store" []
                devBuilt <- buildIn linkedDir "linked-store" ["-A", "dev"]
                outLink <- linkTarget (linkedDir </> "result")
                devLink <- linkTarget (linkedDir </> "result-dev")
                -- Three derivations found, the first twice over: a line each,
                -- and a link for each derivation, numbered by how many
                -- distinct ones came before it.  The links are made in a
                -- directory of their own, so they do not replace the links
                -- the collection below must find kept.
                multiBuilt <- runIn multipleDir ["build", "--expr", multiple, "--store", root </> "linked-store"]
                firstLink <- linkTarget (multipleDir </> "result")
                secondLink <- linkTarget (multipleDir </> "result-2")
                thirdLink <- linkTarget (multipleDir </> "result-3")
                collected@(collectedCode, _, _) <- collectIn linkedDir "linked-store"
                kept <- traverse Dir.doesPathExist (catMaybes [printed outBuilt, printed devBuilt])
                sequence
                  [ runTest "build links its output from ./result" $
                      case printed outBuilt of
                        Just path | outLink == Just path -> Pass
                        _ -> Fail (outcome outBuilt <> "; link: " <> T.pack (show outLink)),
                    runTest "build links an output other than out from ./result-NAME" $
                      case printed devBuilt of
                        Just path | devLink == Just path -> Pass
                        _ -> Fail (outcome devBuilt <> "; link: " <> T.pack (show devLink)),
                    runTest "build of a list prints a path for each derivation found and links each as nix-build numbers them" $
                      case printedAll multiBuilt of
                        [one, again, two]
                          | one == again,
                            one /= two ->
                              assertEqual "first" (Just one) firstLink
                                `andThen` assertEqual "second" (Just two) secondLink
                                `andThen` assertEqual "no third" Nothing thirdLink
                        _ -> Fail (outcome multiBuilt),
                    runTest "store gc keeps the outputs a build's links root" $
                      if collectedCode == ExitSuccess && kept == [True, True]
                        then Pass
                        else Fail (outcome collected <> "; kept: " <> T.pack (show kept))
                  ]
          unlinkedBuilt <- buildIn unlinkedDir "unlinked-store" ["--no-out-link"]
          left <- Dir.listDirectory unlinkedDir
          unlinkedCollected@(unlinkedCode, _, _) <- collectIn unlinkedDir "unlinked-store"
          survived <- traverse Dir.doesPathExist (printed unlinkedBuilt)
          unlinked <-
            runTest "build --no-out-link links nothing, and store gc then deletes the output" $
              if null left && unlinkedCode == ExitSuccess && survived == Just False
                then Pass
                else Fail (outcome unlinkedBuilt <> "; left: " <> T.pack (show left) <> "; gc: " <> outcome unlinkedCollected)
          -- nix-build realises only the output outputName names: with
          -- out valid and dev deleted, building out builds nothing.
          let marked = T.unpack ("derivation { name = \"one-output\"; system = builtins.currentSystem; builder = " <> nixQuotedPath (T.unpack shell) <> "; outputs = [ \"out\" \"dev\" ]; args = [ \"-c\" \"echo the-builder-ran >&2; echo out > $out; echo dev > $dev\" ]; }")
              buildMarked flags = runIn unlinkedDir (["build", "--expr", marked, "--store", root </> "one-output-store", "--no-out-link"] ++ flags)
          devBuilt <- buildMarked ["-A", "dev"]
          deleted <- traverse (\path -> runIn unlinkedDir ["store", "delete", "--store", root </> "one-output-store", path]) (printed devBuilt)
          outBuilt@(_, _, outErr) <- buildMarked []
          devGone <- traverse (fmap not . Dir.doesPathExist) (printed devBuilt)
          oneOutput <-
            runTest "build realises only the output its outputName names, as nix-build does" $
              case (deleted, printed outBuilt, devGone) of
                (Just (ExitSuccess, _, _), Just _, Just True)
                  | not ("the-builder-ran" `isInfixOf` outErr) -> Pass
                _ -> Fail (outcome outBuilt <> "; dev: " <> outcome devBuilt <> "; dev gone: " <> T.pack (show devGone))
          pure (linked ++ [unlinked, oneOutput])
      )
  pure (parses ++ runs)

-- ---------------------------------------------------------------------------
-- Tests: instantiate
-- ---------------------------------------------------------------------------

-- | @instantiate@ through the real CLI, in a directory and a store of the
-- test's own: it writes each derivation found, and the closure evaluation
-- recorded, to the store and prints their @.drv@ paths in the order found,
-- @!NAME@ after an output other than @out@, with a warning on stderr, once,
-- that nothing roots them; with @--add-root@ it links the first from the
-- path and the later ones with @-2@, @-3@ and so on after it, prints the
-- links in place of the paths and warns of nothing, and the links keep what
-- @store gc@ deletes without them.  The parse and the names are checked on
-- their own first.
testInstantiateCLI :: IO [Bool]
testInstantiateCLI = do
  putStrLn "cli/instantiate"
  canLink <- symlinksAvailable
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nn-inst"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let isolatedNames = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS"]
      environment =
        [ ("NIX_CONFIG", noCachesConfig <> "sandbox = false\n"),
          ("NIX_CONF_DIR", root </> "system"),
          ("NIX_USER_CONF_FILES", ""),
          ("XDG_CONFIG_HOME", root </> "config"),
          ("XDG_CONFIG_DIRS", root </> "config-dirs")
        ]
          ++ filter ((`notElem` isolatedNames) . fst) ambient
      run dir args = do
        (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe args) {Proc.env = Just environment, Proc.cwd = Just dir}) ""
        pure (code, filter (/= '\r') out, filter (/= '\r') err)
      -- A directory of the test's own, under its canonical spelling, which
      -- is the one a link made in it is printed under.
      workIn name = do
        let dir = root </> name
        createDirectoryIfMissing True dir
        Dir.canonicalizePath dir
      storeIn work = work </> "store"
      -- A command in a directory, its store the directory's own.
      instantiate work flags = run work (["instantiate", "--store", storeIn work] ++ flags)
      printedLines out = filter (not . null) (lines out)
      baseNames = map takeFileName . printedLines
      -- What the evaluator says a derivation's drvPath is, as a base name.
      evaluatedName work expression = do
        (_, out, _) <- run work ["eval", "--expr", "(" <> expression <> ").drvPath"]
        pure (takeFileName (concatMap (filter (/= '"')) (printedLines out)))
      linkTarget path = either (\(_ :: IOException) -> Nothing) Just <$> try (Dir.getSymbolicLinkTarget path)
      linkedName path = fmap takeFileName <$> linkTarget path
      -- Whether the store holds each named path as valid.
      validIn dir paths = do
        store <- openStore testLogger (StoreDir dir)
        valid <- traverse (traverse (isValid store) . parseStorePathBaseName . T.pack) paths
        closeStore store
        pure valid
      warning = "warning: you did not specify '--add-root'; the result might be removed by the garbage collector\n"
      derivationOf name extra = "derivation { name = \"" <> name <> "\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; " <> extra <> "}"
      single = derivationOf "single" ""
      -- A derivation for each name given, as a function of it.
      maker = "let mk = n: derivation { name = n; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; in "
      pair = maker <> "{ b = mk \"b\"; a = mk \"a\"; }"
      -- The first two are one derivation, found twice.
      repeated = maker <> "[ (mk \"one\") (mk \"one\") (mk \"two\") ]"
      multiple = "(" <> derivationOf "multiple" "outputs = [ \"out\" \"dev\" ]; " <> ")"
      dependency = derivationOf "dependency" ""
      dependent = "let dep = " <> dependency <> "; in " <> derivationOf "dependent" "args = [ \"-c\" \"echo ${dep}\" ]; "
      parsed = fmap Cli.optCommand . Cli.parseArgs
      targetOf = fmap Cli.commandTarget . parsed
      instantiating = Cli.CmdInstantiate (Cli.FromSource (Cli.TargetExpr "1") Nothing)
  parses <-
    sequence
      [ runTest "instantiate roots nothing unless --add-root names a path, the last giving it, and an empty path none" $
          assertEqual "no flag" (Right (instantiating Nothing)) (parsed ["instantiate", "--expr", "1"])
            `andThen` assertEqual "--add-root" (Right (instantiating (Just "root"))) (parsed ["instantiate", "--add-root", "root", "--expr", "1"])
            `andThen` assertEqual "after the target" (Right (instantiating (Just "root"))) (parsed ["instantiate", "--expr", "1", "--add-root", "root"])
            `andThen` assertEqual "the last wins" (Right (instantiating (Just "second"))) (parsed ["instantiate", "--add-root", "first", "--expr", "1", "--add-root", "second"])
            `andThen` assertEqual "an empty path" (Right (instantiating Nothing)) (parsed ["instantiate", "--add-root", "first", "--expr", "1", "--add-root", ""]),
        runTest "instantiate takes the targets and the attribute path build does" $
          assertEqual "a file" (Right (Cli.CmdInstantiate (Cli.FromSource (Cli.TargetFile "f.nix") (Just (Cli.AttributeFlag "a.b"))) Nothing)) (parsed ["instantiate", "f.nix", "-A", "a.b"])
            `andThen` assertEqual "a search path name" (Right (Cli.CmdInstantiate (Cli.FromSource (Cli.TargetSearchPath "nixpkgs") (Just (Cli.AttributeFlag "hello"))) Nothing)) (parsed ["instantiate", "<nixpkgs>", "--attr", "hello"])
            `andThen` assertEqual "no target" (Right (Cli.CmdInstantiate (Cli.FromSource (Cli.TargetFile "./default.nix") Nothing) Nothing)) (parsed ["instantiate"])
            `andThen` assertEqual "two targets" (Left "instantiate takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two") (parsed ["instantiate", "a.nix", "b.nix"]),
        -- nix-instantiate reads ./default.nix given no file and nix-build
        -- builds . given no target; a bare nova-nix is still a usage error.
        runTest "eval and instantiate given no target read nix-instantiate's default, build and trust nix-build's, and the rest the flake of the working directory" $
          assertEqual "eval" (Right (Cli.CmdEval (Cli.FromSource (Cli.TargetFile "./default.nix") Nothing))) (parsed ["eval"])
            `andThen` assertEqual "eval with a flag" (Right (Cli.CmdEval (Cli.FromSource (Cli.TargetFile "./default.nix") Nothing))) (parsed ["eval", "--strict"])
            `andThen` assertEqual "build" (Right (Cli.CmdBuild (Cli.FromSource (Cli.TargetFile ".") (Just (Cli.AttributeFlag "hello"))) (Cli.OutLinkAt "result") Gen.MakeChanges)) (parsed ["build", "-A", "hello"])
            `andThen` assertEqual "trust" (Right (Cli.CmdTrust (Cli.FromSource (Cli.TargetFile ".") Nothing) Cli.TrustLines Cli.IndentedOnTerminal)) (parsed ["trust"])
            `andThen` assertEqual "no command" (Right Cli.CmdUsage) (parsed [])
            `andThen` assertEqual "develop" (Right (Just (Cli.FromFlake "."))) (targetOf ["develop"])
            `andThen` assertEqual "print-dev-env" (Right (Just (Cli.FromFlake "."))) (targetOf ["print-dev-env"])
            `andThen` assertEqual "profile add" (Right (Just (Cli.FromFlake "."))) (targetOf ["profile", "add"]),
        -- `-` stands for the file each command reads, as upstream's `-`
        -- (nix-instantiate, nix-build) and `--file -` (the nix commands).
        runTest "- names standard input as the target of every command that takes one, and is one target" $
          let targetCommands = [["eval"], ["instantiate"], ["build"], ["bundle"], ["develop"], ["print-dev-env"], ["trust"], ["derivation", "show"], ["profile", "add"]]
           in assertEqual "each command" (map (const (Right (Just (Cli.FromSource Cli.TargetStdin Nothing)))) targetCommands) [targetOf (command ++ ["-"]) | command <- targetCommands]
                `andThen` assertEqual "among flags" (Right (Cli.CmdInstantiate (Cli.FromSource Cli.TargetStdin (Just (Cli.AttributeFlag "a"))) (Just "root"))) (parsed ["instantiate", "--add-root", "root", "-", "-A", "a"])
                `andThen` assertEqual "eval's flags after it" (Right (Cli.CmdEval (Cli.FromSource Cli.TargetStdin Nothing))) (parsed ["eval", "-", "--strict"])
                `andThen` assertEqual "a second target" (Left "build takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two") (parsed ["build", "-", "f.nix"])
                `andThen` assertEqual "a file named -" (Right (Cli.CmdEval (Cli.FromSource (Cli.TargetFile "./-") Nothing))) (parsed ["eval", "./-"]),
        runTest "a command's name after eval's target is an argument eval does not take, not a second command" $
          assertEqual "eval" (Left "eval takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two") (parsed ["eval", "f.nix", "eval"])
            `andThen` assertEqual "build with a target" (Left "eval takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two") (parsed ["eval", "f.nix", "build", "g.nix"]),
        runTest "--file names the file whatever its name, and - standard input" $
          assertEqual
            "files"
            [ Right (Just (Cli.FromFile (Cli.TargetFile "./a#b.nix") Nothing)),
              Right (Just (Cli.FromFile (Cli.TargetFile "github:x") (Just (Cli.AttributeFlag "a.b")))),
              Right (Just (Cli.FromFile Cli.TargetStdin Nothing)),
              Right (Just (Cli.FromFile (Cli.TargetSearchPath "nixpkgs") Nothing))
            ]
            (map targetOf [["build", "--file", "./a#b.nix"], ["build", "-f", "github:x", "-A", "a.b"], ["develop", "-f", "-"], ["eval", "--file", "<nixpkgs>"]]),
        runTest "beside --file or --expr the argument is an attribute path, as -A is" $
          assertEqual
            "attributes"
            [ Right (Just (Cli.FromFile (Cli.TargetFile "f.nix") (Just (Cli.AttributeArgument "a.b")))),
              Right (Just (Cli.FromFile (Cli.TargetFile "f.nix") (Just (Cli.AttributeArgument ".#a")))),
              Right (Just (Cli.FromSource (Cli.TargetExpr "{ }") (Just (Cli.AttributeArgument "a")))),
              Right (Just (Cli.FromSource (Cli.TargetExpr "{ }") (Just (Cli.AttributeFlag "a"))))
            ]
            (map targetOf [["build", "a.b", "--file", "f.nix"], ["eval", "--file", "f.nix", ".#a"], ["eval", "--expr", "{ }", "a"], ["eval", "--expr", "{ }", "-A", "a"]])
            `andThen` assertEqual "two" (Left "build accepts one attribute path") (parsed ["build", "--expr", "1", "a", "-A", "b"]),
        runTest "beside --file or --expr a dot is an argument like another, and beside neither the directory" $
          assertEqual
            "dots"
            [Right (Just (Cli.FromFile (Cli.TargetFile "f.nix") (Just (Cli.AttributeArgument ".")))), Right (Just (Cli.FromSource (Cli.TargetExpr "{ }") (Just (Cli.AttributeArgument ".")))), Right (Just (Cli.FromSource (Cli.TargetFile ".") Nothing))]
            (map targetOf [["build", "--file", "f.nix", "."], ["eval", ".", "--expr", "{ }"], ["build", "."]]),
        runTest "--file goes with no --expr, and one of each is taken" $
          assertEqual "both" (replicate 2 (Left "error: '--file' and '--expr' are exclusive")) (map parsed [["build", "--file", "f.nix", "--expr", "1"], ["eval", "--expr", "1", "-f", "f.nix"]])
            `andThen` assertEqual "two" [Left "build takes one --file, not two", Left "eval takes one --expr, not two"] (map parsed [["build", "--file", "a", "--file", "b"], ["eval", "--expr", "1", "--expr", "2"]]),
        runTest "instantiate takes none of the flags build and eval take for what they print" $
          assertEqual "--check" (Left "unknown instantiate flag: --check") (parsed ["instantiate", "--check", "--expr", "1"])
            `andThen` assertEqual "--no-out-link" (Left "unknown instantiate flag: --no-out-link") (parsed ["instantiate", "--no-out-link", "--expr", "1"])
            `andThen` assertEqual "--strict" (Left "unknown instantiate flag: --strict") (parsed ["instantiate", "--strict", "--expr", "1"])
            `andThen` assertEqual "a missing path" (Left "--add-root requires a value") (parsed ["instantiate", "--expr", "1", "--add-root"]),
        runTest "a root is named for how many derivations were printed before it, and a line for the output it names" $
          assertEqual "first" "root" (Cli.numberedLink "root" 0)
            `andThen` assertEqual "second" "root-2" (Cli.numberedLink "root" 1)
            `andThen` assertEqual "third" ("dir" </> "root-3") (Cli.numberedLink ("dir" </> "root") 2)
            `andThen` assertEqual "out" "" (Cli.outputSelector "out")
            `andThen` assertEqual "dev" "!dev" (Cli.outputSelector "dev")
      ]
  runs <-
    bracket_
      (forceRemoveIfExists root >> createDirectoryIfMissing True root)
      (forceRemoveIfExists root)
      ( sequence $
          [ runTestM "a derivation's .drv path is printed as evaluation names it, the .drv is valid in the store, and a warning says nothing roots it" $ do
              work <- workIn "single"
              (code, out, err) <- instantiate work ["--expr", single]
              expected <- evaluatedName work single
              valid <- validIn (storeIn work) (baseNames out)
              pure $
                assertEqual "status and stderr" (ExitSuccess, warning) (code, err)
                  `andThen` assertEqual "printed" [expected] (baseNames out)
                  `andThen` assertEqual "valid" [Just True] valid,
            runTestM "the closure evaluation recorded is written too" $ do
              work <- workIn "closure"
              (code, out, _) <- instantiate work ["--expr", dependent]
              dependencyName <- evaluatedName work dependency
              valid <- validIn (storeIn work) (dependencyName : baseNames out)
              pure $
                assertEqual "status" ExitSuccess code
                  `andThen` assertEqual "printed" 1 (length (baseNames out))
                  `andThen` assertEqual "the dependency and the derivation that names it" [Just True, Just True] valid,
            -- The source's text names the dependency's .drv, which upstream
            -- has written by the time it adds the source.
            runTestM "a source whose text names a derivation is added with that derivation" $ do
              work <- workIn "source-naming"
              let noted = "let dep = " <> dependency <> "; note = builtins.toFile \"note\" (builtins.unsafeDiscardOutputDependency dep.drvPath); in " <> derivationOf "noted" "args = [ note ]; "
              (code, out, err) <- instantiate work ["--expr", noted]
              dependencyName <- evaluatedName work dependency
              valid <- validIn (storeIn work) (dependencyName : baseNames out)
              pure $
                assertEqual "status and stderr" (ExitSuccess, warning) (code, err)
                  `andThen` assertEqual "the dependency and the derivation whose source names it" [Just True, Just True] valid,
            runTestM "a set prints its derivations in name order, the warning once, and -A selects one" $ do
              work <- workIn "pair"
              (code, out, err) <- instantiate work ["--expr", pair]
              (_, selectedOut, _) <- instantiate work ["--expr", pair, "-A", "b"]
              valid <- validIn (storeIn work) (baseNames out)
              pure $
                assertEqual "status and stderr" (ExitSuccess, warning) (code, err)
                  `andThen` assertEqual "printed" [True, True] (zipWith isSuffixOf ["-a.drv", "-b.drv"] (baseNames out))
                  `andThen` assertEqual "valid" [Just True, Just True] valid
                  `andThen` assertEqual "-A selects one" [True] (map ("-b.drv" `isSuffixOf`) (baseNames selectedOut)),
            runTestM "an output other than out is printed after !, and out is not" $ do
              work <- workIn "multiple"
              (devCode, devOut, devErr) <- instantiate work ["--expr", multiple <> ".dev"]
              (outCode, outOut, _) <- instantiate work ["--expr", multiple]
              pure $
                assertEqual "dev" (ExitSuccess, warning, [True]) (devCode, devErr, map ("-multiple.drv!dev" `isSuffixOf`) (baseNames devOut))
                  `andThen` assertEqual "out" (ExitSuccess, [True]) (outCode, map ("-multiple.drv" `isSuffixOf`) (baseNames outOut)),
            runTestM "a function is called with --arg and --argstr" $ do
              work <- workIn "function"
              (code, out, _) <- instantiate work ["--argstr", "n", "called", "--expr", "{ n }: " <> derivationOf "${n}" ""]
              pure (assertEqual "status and printed" (ExitSuccess, [True]) (code, map ("-called.drv" `isSuffixOf`) (baseNames out))),
            runTestM "a value holding no derivation prints nothing, says nothing, and links nothing" $ do
              work <- workIn "none"
              results <- traverse (\flags -> traverse (\expression -> instantiate work (flags ++ ["--expr", expression])) ["{ a = 1; }", "[ ]"]) [[], ["--add-root", "none-root"]]
              linked <- Dir.doesPathExist (work </> "none-root")
              pure (assertEqual "status, stdout and stderr" (replicate 2 (replicate 2 (ExitSuccess, "", ""))) results `andThen` assertEqual "no link" False linked),
            runTestM "a derivation with no outputName fails, naming it, and nothing is printed" $ do
              work <- workIn "no-output-name"
              (code, out, err) <- instantiate work ["--expr", "let d = " <> single <> "; in { type = \"derivation\"; name = \"single\"; inherit (d) drvPath; }"]
              pure $
                assertEqual "status and stdout" (ExitFailure 1, "") (code, out)
                  `andThen` assertEqual "stderr" True ("error: derivation '/nix/store/" `isPrefixOf` err && "-single.drv' lacks an 'outputName' attribute\n" `isSuffixOf` err),
            -- Upstream prints each derivation's line as it reaches it, so a
            -- later one failing leaves the earlier lines printed and their
            -- .drv files written.
            runTestM "a derivation that fails to evaluate stops the command after the lines for those before it" $ do
              work <- workIn "stops"
              (code, out, err) <- instantiate work ["--expr", maker <> "[ (mk \"first\") (mk \"second\" // { drvPath = throw \"second fails\"; }) (mk \"third\") ]"]
              valid <- validIn (storeIn work) (baseNames out)
              pure $
                assertEqual "status and printed" (ExitFailure 1, [True]) (code, map ("-first.drv" `isSuffixOf`) (baseNames out))
                  `andThen` assertEqual "written" [Just True] valid
                  `andThen` assertEqual "stderr" (True, True) (warning `isPrefixOf` err, "second fails" `isInfixOf` err)
          ]
            ++ ( if not canLink
                   then []
                   else
                     [ runTestM "--add-root links the first derivation from the path and the later ones with -2, -3, prints the links, and warns of nothing" $ do
                         work <- workIn "rooted"
                         (code, out, err) <- instantiate work ["--add-root", "result", "--expr", pair]
                         firstLink <- linkedName (work </> "result")
                         secondLink <- linkedName (work </> "result-2")
                         thirdLink <- linkTarget (work </> "result-3")
                         pure $
                           assertEqual "status, stdout and stderr" (ExitSuccess, [work </> "result", work </> "result-2"], "") (code, printedLines out, err)
                             `andThen` assertEqual "the links name the derivations in order" (True, True, Nothing) (maybe False ("-a.drv" `isSuffixOf`) firstLink, maybe False ("-b.drv" `isSuffixOf`) secondLink, thirdLink),
                       runTestM "a derivation found twice is printed and linked twice, and an output other than out is printed after its link with !NAME" $ do
                         work <- workIn "repeated"
                         (code, out, _) <- instantiate work ["--add-root", "result", "--expr", repeated]
                         links <- traverse (linkedName . (work </>)) ["result", "result-2", "result-3"]
                         (devCode, devOut, _) <- instantiate work ["--add-root", "dev", "--expr", multiple <> ".dev"]
                         devLink <- linkedName (work </> "dev")
                         pure $
                           assertEqual "printed" (ExitSuccess, map (work </>) ["result", "result-2", "result-3"]) (code, printedLines out)
                             `andThen` assertEqual "linked" True (case links of [Just one, Just again, Just two] -> one == again && one /= two; _ -> False)
                             `andThen` assertEqual "dev" (ExitSuccess, [(work </> "dev") <> "!dev"], Just True) (devCode, printedLines devOut, ("-multiple.drv" `isSuffixOf`) <$> devLink),
                       runTestM "the links are roots store gc keeps, and without them it deletes the .drv" $ do
                         rootedWork <- workIn "rooted-collected"
                         unrootedWork <- workIn "unrooted-collected"
                         _ <- instantiate rootedWork ["--add-root", "result", "--expr", single]
                         (_, unrootedOut, _) <- instantiate unrootedWork ["--expr", single]
                         rootedName <- linkedName (rootedWork </> "result")
                         (rootedCode, _, _) <- run rootedWork ["store", "gc", "--store", storeIn rootedWork]
                         (unrootedCode, _, _) <- run unrootedWork ["store", "gc", "--store", storeIn unrootedWork]
                         kept <- traverse (\name -> Dir.doesPathExist (storeIn rootedWork </> name)) rootedName
                         deleted <- traverse (fmap not . Dir.doesPathExist . (storeIn unrootedWork </>)) (baseNames unrootedOut)
                         pure $
                           assertEqual "collections" (ExitSuccess, ExitSuccess) (rootedCode, unrootedCode)
                             `andThen` assertEqual "kept" (Just True) kept
                             `andThen` assertEqual "deleted" [True] deleted,
                       runTestM "--add-root refuses a path inside the store and one that is not a link, printing nothing" $ do
                         work <- workIn "refused"
                         writeFile (work </> "plain") "not a link"
                         (insideCode, insideOut, insideErr) <- instantiate work ["--add-root", storeIn work </> "inside", "--expr", single]
                         (plainCode, plainOut, plainErr) <- instantiate work ["--add-root", "plain", "--expr", single]
                         pure $
                           assertEqual "inside the store" (ExitFailure 1, "", True) (insideCode, insideOut, "instantiate: creating a garbage collector root (" `isPrefixOf` insideErr)
                             `andThen` assertEqual "a file" (ExitFailure 1, "", "instantiate: cannot create symlink \"" <> work </> "plain" <> "\"; already exists\n") (plainCode, plainOut, plainErr)
                     ]
               )
            ++ [ runTestM "through a daemon the derivations are added to its store, and the link roots one" $ do
                   work <- workIn "daemon"
                   outcome <- withDaemonProcess exe environment (root </> "d") "--force-trusted" $ \address -> do
                     let viaDaemon flags = run work (["instantiate", "--store", "unix://" <> address] ++ flags ++ ["--expr", single])
                     unrooted <- viaDaemon []
                     rooted <- if canLink then Just <$> viaDaemon ["--add-root", "result"] else pure Nothing
                     pure (unrooted, rooted)
                   case outcome of
                     Left problem -> pure (Fail problem)
                     Right ((code, out, err), rooted) -> do
                       valid <- validIn (root </> "d" </> "store") (baseNames out)
                       linked <- linkedName (work </> "result")
                       let rootedResult = (\(rootedCode, rootedOut, rootedErr) -> (rootedCode, printedLines rootedOut, rootedErr)) <$> rooted
                       pure $
                         assertEqual "status and stderr" (ExitSuccess, warning) (code, err)
                           `andThen` assertEqual "valid in the daemon's store" [Just True] valid
                           `andThen` assertEqual "rooted" (if canLink then Just (ExitSuccess, [work </> "result"], "") else Nothing) rootedResult
                           `andThen` assertEqual "the link names the derivation" (if canLink then baseNames out else []) (maybeToList linked)
               ]
      )
  pure (parses ++ runs)

-- ---------------------------------------------------------------------------
-- Tests: derivation show
-- ---------------------------------------------------------------------------

-- | @derivation show@ end to end: a derivation that takes two outputs of
-- another, printed alone and with @--recursive@, on one line when stdout
-- is a pipe and over several under @--pretty@; a derivation that reaches
-- another only through the text of a source it writes, which the
-- read-write evaluation adds to the store with its derivations; a @.drv@
-- in the store named as the target; a @builtins.storePath@ no cache has;
-- a text with no deriver as the target, added before the deriver is
-- looked up; a store upstream Nix's database manages and one a daemon
-- serves; and the targets it refuses, a store path that is not a
-- derivation or not valid among them.  The store directory decides every
-- hash, so the checks read the JSON for what it names and not for its
-- bytes; the encoder's tests hold the bytes.  The derivations the store
-- holds are upstream's fixtures ('derivationFixturesVar'), and the group
-- skips where they are not named.
testDerivationShowCLI :: IO [Bool]
testDerivationShowCLI = do
  putStrLn "cli/derivation-show"
  withDerivationFixtures derivationShowAgainst

-- | The checks of 'testDerivationShowCLI', with the directory of upstream's
-- derivation fixtures.
derivationShowAgainst :: FilePath -> IO [Bool]
derivationShowAgainst fixtures = do
  projectDir <- Dir.getCurrentDirectory
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-derivation-show"
  ambient <- isolatedStoreEnvironment root
  let isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH"]) ambient
      -- cabal finds the project from the directory it runs in, so a run in
      -- another directory names the project.
      runShowAt store dir target flags =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "--project-dir", projectDir, "exe:nova-nix", "--", "derivation", "show", "--store", store] ++ flags ++ target)) {Proc.env = Just isolatedEnv, Proc.cwd = Just dir})
          ""
      runShowIn = runShowAt (root </> "store")
      runShowOf = runShowIn projectDir
      runShow = runShowOf ["--expr", expression]
      storeDir = StoreDir (root </> "store")
      storedName = "c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9-simple-derivation.drv"
      storedDrv = root </> "store" </> storedName
      -- The input derivation of the stored .drv, registered once the closure
      -- of the stored .drv has been asked for without it.
      inputDrv = StorePath "c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "dep2.drv"
      inputDrvFile = root </> "store" </> "c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9-dep2.drv"
      plainFile = StorePath "f015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "plain"
      -- A file of Nix that is a store path.
      storedNix = StorePath "i015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "stored.nix"
      -- A derivation whose one output, which the store need not hold, is at
      -- a path of another name than its own.
      madeDrv = StorePath "d015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "advanced-attributes-defaults.drv"
      -- A second derivation of that output, whose path sorts after the
      -- first's, which is the one shown.
      laterDrv = StorePath "g015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "advanced-attributes-defaults.drv"
      madeOutput = StorePath "1qsc7svv43m4dw2prh6mvyf7cai5czji" "advanced-attributes-defaults"
      sourceName = "source.txt"
      sourceFile = root </> sourceName
      -- A store path a derivation is at that the store does not hold.
      unregisteredName = "b015dhfh5l0lp6wxyvdn7bmwhbbr6hr9-unregistered.drv"
      unregistered = root </> "store" </> unregisteredName
      -- A derivation the store holds as valid whose file, put there once it
      -- was registered, is not one, and whose path sorts before the
      -- unregistered one's, which a list names first.
      garbageDrv = StorePath "a015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "garbage.drv"
      garbageFile = storePathToFilePath storeDir garbageDrv
      -- A store path the store has no file at.
      absentName = "h015dhfh5l0lp6wxyvdn7bmwhbbr6hr9-absent.drv"
      absent = root </> "store" </> absentName
      -- A derivation whose drvPath is a store path the evaluation did not
      -- make.
      namedByDrvPath name = "{ type = \"derivation\"; name = \"n\"; drvPath = \"/nix/store/" <> name <> "\"; }"
      -- A file in the test data, placed in the store under a path and
      -- registered, so the store holds it as valid.
      register store path fixture = do
        let staged = root </> "stage" </> T.unpack (spName path)
        createDirectoryIfMissing True (root </> "stage")
        BS.readFile fixture >>= BS.writeFile staged
        addToStore store staged path Nothing []
      dataFile name = fixtures </> name
      -- A derivation for the platform of the machine, which pure
      -- evaluation does not name, as a target.
      currentSystemExpression = "derivation { name = \"cs\"; system = builtins.currentSystem; builder = \"/bin/sh\"; }"
      currentSystemFile = root </> "current-system.nix"
      expression =
        "let dep = derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"true\" ]; outputs = [ \"out\" \"dev\" ]; }; "
          <> "in derivation { name = \"top\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo ${dep.dev} ${dep.out}\" ]; }"
      -- A store path no cache holds, which a derivation takes as its source.
      unheldPath = "/nix/store/00000000000000000000000000000000-unheld"
      unheldExpression = "derivation { name = \"top\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; src = builtins.storePath \"" <> unheldPath <> "\"; }"
      -- A store directory upstream Nix's database also manages.
      upstreamStore = root </> "upstream" </> "nix" </> "store"
      upstreamDb = root </> "upstream" </> "nix" </> "var" </> "nix" </> "db" </> "db.sqlite"
      document (code, out, _) = case code of
        ExitSuccess -> either (const Nothing) Just (parseJson (T.pack out))
        ExitFailure _ -> Nothing
      member key json = case json of
        JsonObject members -> Map.lookup key members
        _ -> Nothing
      derivations json = case member "derivations" json of
        Just (JsonObject byName) -> Map.toList byName
        _ -> []
      -- A derivation whose only link to another is the text of a source it
      -- reads: the source holds the other's @.drv@ path with only its
      -- output dependency discarded, so the source still references the
      -- @.drv@ and the recipe names no input derivation.
      sourceExpression =
        "let dep = derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; "
          <> "note = builtins.toFile \"note\" (builtins.unsafeDiscardOutputDependency dep.drvPath); "
          <> "in derivation { name = \"top\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ note ]; }"
      -- The same two derivations as members of a set and of a list, and a
      -- set that searches inside only the member that asks for it.
      sharedDerivations =
        "let dep = derivation { name = \"dep\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"true\" ]; outputs = [ \"out\" \"dev\" ]; }; "
          <> "top = derivation { name = \"top\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo ${dep.dev} ${dep.out}\" ]; }; in "
      setExpression = sharedDerivations <> "{ z = top; a = dep; }"
      -- A set whose one member needs a derivation the set does not hold.
      closureSetExpression = sharedDerivations <> "{ only = top; }"
      listExpression = sharedDerivations <> "[ top dep top ]"
      nestedExpression = sharedDerivations <> "{ searched = { recurseForDerivations = true; one = dep; }; skipped = { two = top; }; }"
      shownNames json = sort [name | (_, shown) <- derivations json, Just (JsonString name) <- [member "name" shown]]
      depName = ("-dep.drv" `T.isSuffixOf`)
      topName = ("-top.drv" `T.isSuffixOf`)
      inputDrvs derivation = case member "inputs" derivation >>= member "drvs" of
        Just (JsonObject byName) -> Map.toList byName
        _ -> []
      outputNames derivation = case member "outputs" derivation of
        Just (JsonObject byName) -> Map.keys byName
        _ -> []
      outputsTaken input = case member "outputs" input of
        Just (JsonArray names) -> names
        _ -> []
      expressionRefusal = "expression does not evaluate to a derivation (or a set or list of those)"
      outcome (code, out, err) = "exit " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( do
        createDirectoryIfMissing True (root </> "store")
        store <- openStore testLogger storeDir
        register store (StorePath "c015dhfh5l0lp6wxyvdn7bmwhbbr6hr9" "simple-derivation.drv") (dataFile "simple-derivation.drv")
        register store plainFile (dataFile "simple-derivation.json")
        BS.writeFile (root </> "stored.nix") "derivation { name = \"stored\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }"
        register store storedNix (root </> "stored.nix")
        register store garbageDrv (dataFile "simple-derivation.drv")
        register store laterDrv (dataFile ("ia" </> "advanced-attributes-defaults.drv"))
        register store madeDrv (dataFile ("ia" </> "advanced-attributes-defaults.drv"))
        BS.writeFile sourceFile "a file a path value copies to the store\n"
        closeStore store
        BS.readFile (dataFile "simple-derivation.drv") >>= BS.writeFile unregistered
        -- The store holds its files read-only, so the one it registered is
        -- opened for writing to put something that is no derivation there.
        Dir.getPermissions garbageFile >>= Dir.setPermissions garbageFile . Dir.setOwnerWritable True
        BS.readFile (dataFile "simple-derivation.json") >>= BS.writeFile garbageFile
        alone <- runShow []
        pretty <- runShow ["--pretty"]
        recursive <- runShow ["-r", "--no-pretty"]
        refused <- runShow ["--json"]
        TIO.writeFile currentSystemFile (T.pack currentSystemExpression)
        purely <- runShowOf ["--expr", currentSystemExpression] ["--no-pretty"]
        impurely <- runShowOf ["--expr", currentSystemExpression] ["--impure", "--no-pretty"]
        impureThenPure <- runShowOf ["--expr", currentSystemExpression] ["--impure", "--pure-eval", "--no-pretty"]
        pureThenImpure <- runShowOf ["--expr", currentSystemExpression] ["--pure-eval", "--impure", "--no-pretty"]
        shownFromFile <- runShowOf [currentSystemFile] ["--no-pretty"]
        searchPathPurely <- runShowOf ["--expr", "<nixpkgs>"] []
        throughSource <- runShowOf ["--expr", sourceExpression] ["-r", "--no-pretty"]
        -- The derivation that run made, read back from the store by its path,
        -- with its closure.
        storedSource <- traverse (\name -> runShowOf [root </> "store" </> T.unpack name] ["-r", "--no-pretty"]) (listToMaybe [name | Just json <- [document throughSource], (name, _) <- derivations json, topName name])
        unheld <- runShowOf ["--expr", unheldExpression] ["--impure"]
        -- A text no derivation made: the lookup of its deriver fails, once
        -- the text is added.
        textTarget <- runShowOf ["--expr", "builtins.toFile \"tf\" \"x\""] []
        textValid <- case makeTextPath "tf" (sha256Digest "x") [] of
          Left _ -> pure Nothing
          Right textPath -> do
            textStore <- openStore testLogger storeDir
            valid <- isValid textStore textPath
            closeStore textStore
            pure (Just valid)
        stored <- runShowOf [storedDrv] ["--no-pretty"]
        storedClosure <- runShowOf [storedDrv] ["-r"]
        notValid <- runShowOf [unregistered] []
        notValidClosure <- runShowOf [unregistered] ["-r"]
        unregisteredByDrvPath <- runShowOf ["--expr", namedByDrvPath unregisteredName] ["--no-pretty"]
        absentByDrvPath <- runShowOf ["--expr", namedByDrvPath absentName] ["--no-pretty"]
        inOrder <- runShowOf ["--expr", "[ " <> namedByDrvPath unregisteredName <> " " <> namedByDrvPath (T.unpack (spHash garbageDrv) <> "-garbage.drv") <> " ]"] ["--no-pretty"]
        inputStore <- openStore testLogger storeDir
        register inputStore inputDrv (dataFile "simple-derivation.drv")
        closeStore inputStore
        -- The store holds its files read-only, so the one it registered is
        -- opened for writing to put a derivation there that needs a feature.
        Dir.getPermissions inputDrvFile >>= Dir.setPermissions inputDrvFile . Dir.setOwnerWritable True
        BS.readFile (dataFile ("ca" </> "advanced-attributes.drv")) >>= BS.writeFile inputDrvFile
        floatingInput <- runShowOf [storedDrv] ["-r"]
        notDrv <- runShowOf [storePathToFilePath storeDir plainFile] []
        storedArgument <- runShowOf [storePathToFilePath storeDir storedNix] []
        storedByFile <- runShowOf ["--file", storePathToFilePath storeDir storedNix] ["--no-pretty"]
        byDeriver <- runShowOf [storePathToFilePath storeDir madeOutput] ["--no-pretty"]
        byOutput <- runShowOf ["--expr", sharedDerivations <> "top.outPath"] ["--no-pretty"]
        byInterpolation <- runShowOf ["--expr", sharedDerivations <> "\"${top}\""] ["--no-pretty"]
        bareString <- runShowOf ["--expr", "\"plain\""] []
        -- A relative literal, resolved against the working directory: an
        -- absolute Windows path (C:/...) matches the URI rule and lexes as a
        -- string, never a path.
        pathValue <- runShowIn root ["--expr", "./" <> sourceName] ["--impure"]
        aList <- runShowOf ["--expr", "[ 1 ]"] []
        aSet <- runShowOf ["--expr", "{ a = 1; }"] ["--no-pretty"]
        anInteger <- runShowOf ["--expr", "1"] []
        inSet <- runShowOf ["--expr", setExpression] ["--no-pretty"]
        inClosureSet <- runShowOf ["--expr", closureSetExpression] ["--no-pretty"]
        inClosureSetClosure <- runShowOf ["--expr", closureSetExpression] ["-r", "--no-pretty"]
        inList <- runShowOf ["--expr", listExpression] ["--no-pretty"]
        inNested <- runShowOf ["--expr", nestedExpression] ["--no-pretty"]
        inNestedAttr <- runShowOf ["--expr", nestedExpression] ["--no-pretty", "-A", "skipped"]
        createDirectoryIfMissing True upstreamStore
        createDirectoryIfMissing True (takeDirectory upstreamDb)
        BS.writeFile upstreamDb ""
        BS.readFile (dataFile "simple-derivation.drv") >>= BS.writeFile (upstreamStore </> storedName)
        upstreamEvaluated <- runShowAt upstreamStore projectDir ["--expr", expression] []
        upstreamStored <- runShowAt upstreamStore projectDir [upstreamStore </> storedName] ["--no-pretty"]
        upstreamHeld <- Dir.listDirectory upstreamStore
        exe <- builtExecutable
        throughDaemon <- withDaemonProcess exe isolatedEnv (root </> "d") "--force-trusted" $ \address -> runShowAt ("unix://" <> address) projectDir ["--expr", expression] ["-r", "--no-pretty"]
        daemonValid <- case throughDaemon of
          Right shown | Just json <- document shown -> do
            daemonStore <- openStore testLogger (StoreDir (root </> "d" </> "store"))
            valid <- traverse (traverse (isValid daemonStore) . parseStorePathBaseName . fst) (derivations json)
            closeStore daemonStore
            pure valid
          _ -> pure []
        sequence
          [ runTest "derivation show prints the version and the derivation, with the outputs it takes of its input, on one line" $
              case (alone, document alone) of
                ((_, out, _), Just json)
                  | [(name, top)] <- derivations json,
                    topName name,
                    [(input, taken)] <- inputDrvs top ->
                      assertEqual "version" (Just (JsonInt 4)) (member "version" json)
                        `andThen` assertEqual "derivation version" (Just (JsonInt 4)) (member "version" top)
                        `andThen` assertEqual "name" (Just (JsonString "top")) (member "name" top)
                        `andThen` assertEqual "builder" (Just (JsonString "/bin/sh")) (member "builder" top)
                        `andThen` assertEqual "outputs" ["out"] (outputNames top)
                        `andThen` assertEqual "input" True (depName input)
                        `andThen` assertEqual "taken" [JsonString "dev", JsonString "out"] (outputsTaken taken)
                        `andThen` assertEqual "lines" (1 :: Int) (length (lines out))
                        `andThen` assertEqual "newline" True ("\n" `isSuffixOf` out)
                _ -> Fail (outcome alone),
            runTest "--pretty prints the same document over several lines" $
              case (document alone, document pretty) of
                (Just compact, Just indented)
                  | compact == indented ->
                      assertEqual "newline" True ("\n" `isSuffixOf` (\(_, out, _) -> out) pretty)
                        `andThen` assertEqual "indented" True (length (lines ((\(_, out, _) -> out) pretty)) > 1)
                _ -> Fail ("compact: " <> outcome alone <> "; pretty: " <> outcome pretty),
            runTest "--recursive adds the derivation it takes outputs of, which names its own outputs" $
              case document recursive of
                Just json
                  | [(depKey, dep), (_, top)] <- sortOn (topName . fst) (derivations json),
                    depName depKey ->
                      assertEqual "top's input" (map fst (inputDrvs top)) [depKey]
                        `andThen` assertEqual "dep name" (Just (JsonString "dep")) (member "name" dep)
                        `andThen` assertEqual "dep outputs" ["dev", "out"] (outputNames dep)
                _ -> Fail (outcome recursive),
            runTest "derivation show takes no --json" $
              case refused of
                (ExitFailure _, "", err) | "unknown derivation show flag: --json" `isInfixOf` err -> Pass
                _ -> Fail (outcome refused),
            runTest "an expression is evaluated purely, which has no builtins.currentSystem, and --impure gives it" $
              case (purely, document impurely) of
                ((ExitFailure _, "", err), Just json)
                  | "attribute 'currentSystem' missing" `isInfixOf` err -> assertEqual "names" ["cs"] (shownNames json)
                _ -> Fail ("pure: " <> outcome purely <> "; impure: " <> outcome impurely),
            runTest "the later of --impure and --pure-eval stands" $
              case (impureThenPure, document pureThenImpure) of
                ((ExitFailure _, "", err), Just json)
                  | "attribute 'currentSystem' missing" `isInfixOf` err -> assertEqual "names" ["cs"] (shownNames json)
                _ -> Fail ("impure then pure: " <> outcome impureThenPure <> "; pure then impure: " <> outcome pureThenImpure),
            runTest "a search path entry in an expression is refused as impure, in upstream's words, and a file is evaluated impurely, as --file is" $
              case (searchPathPurely, document shownFromFile) of
                ((ExitFailure _, "", err), Just json)
                  | "cannot look up '<nixpkgs>' in pure evaluation mode (use '--impure' to override)" `isInfixOf` err -> assertEqual "names" ["cs"] (shownNames json)
                _ -> Fail ("search path: " <> outcome searchPathPurely <> "; file: " <> outcome shownFromFile),
            runTest "--recursive follows the references of a source, so a derivation its text names is shown" $
              case document throughSource of
                Just json
                  | [(depKey, dep), (_, top)] <- sortOn (topName . fst) (derivations json),
                    depName depKey ->
                      assertEqual "top has no input derivation" [] (inputDrvs top)
                        `andThen` assertEqual "dep name" (Just (JsonString "dep")) (member "name" dep)
                _ -> Fail (outcome throughSource),
            -- Read back by its path, the closure is the store's own, so the
            -- derivation the source names is reached through the references
            -- the source was registered with.
            runTest "what evaluation made is added to the store, each .drv and the source naming one, so the derivation is read back by its path with the same closure" $
              case (document throughSource, storedSource >>= document) of
                (Just evaluated, Just readBack) -> assertEqual "the same document" evaluated readBack
                _ -> Fail ("evaluated: " <> outcome throughSource <> "; read back: " <> maybe "not run" outcome storedSource),
            runTest "evaluation is read-write: a store path builtins.storePath names that no cache has fails the command, in upstream's words" $
              case unheld of
                (ExitFailure 1, "", err) | ("path '" <> unheldPath <> "' is required, but there is no substituter that can build it") `isInfixOf` err -> Pass
                _ -> Fail (outcome unheld),
            -- Upstream's evaluation has written the text by the time it
            -- looks the deriver up (toDerivations in installables.cc).
            runTest "what evaluation made is added before the deriver of a store path the target names is looked up, so a text with none is refused and left valid" $
              case textTarget of
                (ExitFailure 1, "", err) | "error: '' does not have a known deriver" `isInfixOf` err -> assertEqual "valid" (Just True) textValid
                _ -> Fail (outcome textTarget),
            runTest "in a store upstream Nix's database also manages, an expression is refused before it is evaluated, and a .drv there is read by its path" $
              case (upstreamEvaluated, document upstreamStored) of
                ((ExitFailure 1, "", err), Just json)
                  | "derivation show: upstream Nix's database '" `isPrefixOf` err ->
                      assertEqual "shown" [T.pack storedName] (map fst (derivations json))
                        `andThen` assertEqual "nothing written" [storedName] upstreamHeld
                _ -> Fail ("evaluated: " <> outcome upstreamEvaluated <> "; stored: " <> outcome upstreamStored),
            runTest "through a daemon the derivations evaluation made are added to the daemon's store" $
              case throughDaemon of
                Right shown
                  | Just json <- document shown ->
                      assertEqual "shown" ["dep", "top"] (shownNames json)
                        `andThen` assertEqual "valid in the daemon's store" [Just True, Just True] daemonValid
                  | otherwise -> Fail (outcome shown)
                Left problem -> Fail problem,
            runTest "a target that is a .drv in the store is read from it and shown" $
              case document stored of
                Just json
                  | [(name, drv)] <- derivations json ->
                      assertEqual "key" (T.pack storedName) name
                        `andThen` assertEqual "name" (Just (JsonString "simple-derivation")) (member "name" drv)
                        `andThen` assertEqual "system" (Just (JsonString "wasm-sel4")) (member "system" drv)
                _ -> Fail (outcome stored),
            runTest "--recursive on a .drv whose input derivation the store does not hold as valid fails, as not valid, naming it as the store's directory does" $
              case storedClosure of
                (ExitFailure _, "", err) | ("path '" <> inputDrvFile <> "' is not valid") `isInfixOf` err -> Pass
                _ -> Fail (outcome storedClosure),
            runTest "a .drv the store does not hold as valid is refused as not a valid store path, and with --recursive as not valid" $
              case (notValid, notValidClosure) of
                ((ExitFailure _, "", err), (ExitFailure _, "", closureErr))
                  | ("path '" <> unregistered <> "' is not a valid store path") `isInfixOf` err,
                    ("path '" <> unregistered <> "' is not valid") `isInfixOf` closureErr,
                    not ("a valid store path" `isInfixOf` closureErr) ->
                      Pass
                _ -> Fail (outcome notValid <> "; " <> outcome notValidClosure),
            runTest "a .drv a derivation names is refused as not a valid store path when the store does not hold it as valid, whether its file is there or not" $
              case (unregisteredByDrvPath, absentByDrvPath) of
                ((ExitFailure _, "", unregisteredErr), (ExitFailure _, "", absentErr))
                  | ("path '" <> unregistered <> "' is not a valid store path") `isInfixOf` unregisteredErr,
                    ("path '" <> absent <> "' is not a valid store path") `isInfixOf` absentErr,
                    not ("cannot read" `isInfixOf` absentErr) ->
                      Pass
                _ -> Fail (outcome unregisteredByDrvPath <> "; " <> outcome absentByDrvPath),
            runTest "the derivations a target holds are taken in path order, checked and read in turn, so one that is valid and unreadable is reported before one that is not valid, whichever the target names first" $
              case inOrder of
                (ExitFailure _, "", err)
                  | "error parsing derivation '/nix/store/" `isInfixOf` err,
                    "-garbage.drv'" `isInfixOf` err,
                    not ("is not a valid store path" `isInfixOf` err) ->
                      Pass
                _ -> Fail (outcome inOrder),
            runTest "--recursive on an input derivation that needs an experimental feature fails for the feature, not as unreadable" $
              case floatingInput of
                (ExitFailure _, "", err)
                  | "experimental Nix feature 'ca-derivations' is disabled" `isInfixOf` err,
                    not ("cannot read" `isInfixOf` err) ->
                      Pass
                _ -> Fail (outcome floatingInput),
            runTest "a store path that is not a derivation's, with no valid derivation making it, is refused as upstream refuses it, and is not evaluated as a file" $
              case notDrv of
                (ExitFailure _, "", err) | ("'" <> storePathToFilePath storeDir plainFile <> "' does not have a known deriver") `isInfixOf` err -> Pass
                _ -> Fail (outcome notDrv),
            runTest "--file evaluates a store path, where one that is an argument stands for its derivation" $
              ( case storedArgument of
                  (ExitFailure _, "", err) | "does not have a known deriver" `isInfixOf` err -> Pass
                  _ -> Fail (outcome storedArgument)
              )
                `andThen` case document storedByFile of
                  Just json | [(_, drv)] <- derivations json -> assertEqual "name" (Just (JsonString "stored")) (member "name" drv)
                  _ -> Fail (outcome storedByFile),
            runTest "a store path that is an output of valid derivations shows the first of them in path order, whether or not the path is valid" $
              case document byDeriver of
                Just json
                  | [(name, drv)] <- derivations json ->
                      assertEqual "key" (spHash madeDrv <> "-" <> spName madeDrv) name
                        `andThen` assertEqual "name" (Just (JsonString "advanced-attributes-defaults")) (member "name" drv)
                _ -> Fail (outcome byDeriver),
            runTest "a string that is an output's path with its context shows the derivation the output is of" $
              case (document byOutput, document byInterpolation) of
                (Just viaOutPath, Just viaString) ->
                  assertEqual "outPath" ["top"] (shownNames viaOutPath)
                    `andThen` assertEqual "interpolated" ["top"] (shownNames viaString)
                _ -> Fail ("outPath: " <> outcome byOutput <> "; interpolated: " <> outcome byInterpolation),
            runTest "a string with no context and a path value whose copy no derivation made are refused in upstream's words" $
              case (bareString, pathValue) of
                ((ExitFailure _, "", stringErr), (ExitFailure _, "", pathErr))
                  | "string 'plain' has 0 entries in its context. It should only have exactly one entry" `isInfixOf` stringErr,
                    "error: '' does not have a known deriver" `isInfixOf` pathErr ->
                      Pass
                _ -> Fail ("string: " <> outcome bareString <> "; path: " <> outcome pathValue),
            runTest "a set or a list gives every derivation in it, each once, whatever its order" $
              case (document inSet, document inList) of
                (Just set, Just list) ->
                  assertEqual "set" ["dep", "top"] (shownNames set)
                    `andThen` assertEqual "list" ["dep", "top"] (shownNames list)
                _ -> Fail ("set: " <> outcome inSet <> "; list: " <> outcome inList),
            runTest "--recursive adds to the derivations of a set the ones they take, which the set does not hold" $
              case (document inClosureSet, document inClosureSetClosure) of
                (Just direct, Just closure) ->
                  assertEqual "without --recursive" ["top"] (shownNames direct)
                    `andThen` assertEqual "with --recursive" ["dep", "top"] (shownNames closure)
                _ -> Fail ("set: " <> outcome inClosureSet <> "; closure: " <> outcome inClosureSetClosure),
            runTest "a set is searched inside only where it says recurseForDerivations, and -A selects the set first" $
              case (document inNested, document inNestedAttr) of
                (Just whole, Just attr) ->
                  assertEqual "whole" ["dep"] (shownNames whole)
                    `andThen` assertEqual "-A skipped" ["top"] (shownNames attr)
                _ -> Fail ("whole: " <> outcome inNested <> "; -A: " <> outcome inNestedAttr),
            runTest "a set that holds no derivation shows none" $
              case document aSet of
                Just json -> assertEqual "derivations" [] (derivations json)
                Nothing -> Fail (outcome aSet),
            runTest "a value that is neither a derivation nor a set or list of them is refused in upstream's words" $
              case (aList, anInteger) of
                ((ExitFailure _, "", listErr), (ExitFailure _, "", integerErr))
                  | expressionRefusal `isInfixOf` listErr && expressionRefusal `isInfixOf` integerErr -> Pass
                _ -> Fail ("list: " <> outcome aList <> "; integer: " <> outcome anInteger)
          ]
    )

-- ---------------------------------------------------------------------------
-- Tests: trust
-- ---------------------------------------------------------------------------

-- | @trust@ end to end: a derivation built by a seed a loopback server
-- serves, taking an archive it serves too, both fetched by
-- builtin:fetchurl into a store of the run's own, scanned, and reported,
-- and two fixed-output derivations whose builder is a host program, which
-- trust must not build: one the server holds as a binary cache, which is
-- substituted and scanned, and one it does not, which is not read.  Each
-- host program fails if it runs, and a failed build stops the command.
-- The archive's program is the seed's bytes, so the report names it as
-- the seed.  The report is read as lines and, from a second run, as
-- JSON.
testTrustCLI :: IO [Bool]
testTrustCLI = do
  putStrLn "cli/trust"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-trust"
  ambient <- isolatedStoreEnvironment root
  let archive = BL.toStrict (GZip.compress (Tar.write [tarFile "tool/bin/tool.exe" (BL.fromStrict trustPe), tarFile "tool/bin/run.sh" "#!/bin/sh\necho hi\n"]))
      madeBytes = "what a host program would make\n" :: BS.ByteString
      unheldBytes = "what no cache holds\n" :: BS.ByteString
      -- What a fetch's derivation fixes, and what the server sends instead.
      fixedBytes = "what the derivation fixes\n" :: BS.ByteString
      sentBytes = "what the server sends\n" :: BS.ByteString
      madeNar = NAR.serialise (NAR.NarRegular False madeBytes)
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("NIX_CONF_DIR", root </> "system")
          : ("NIX_USER_CONF_FILES", "")
          : filter ((`notElem` ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]) . fst) ambient
      fixedAttrs bytes = "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"" <> Hash.bytesToHexText (sha256Digest bytes) <> "\";"
      fetch base name target bytes =
        "derivation { name = \"" <> name <> "\"; url = \"" <> base <> target <> "\"; system = \"builtin\"; builder = \"builtin:fetchurl\"; " <> fixedAttrs bytes <> " }"
      hostBuilt name bytes =
        "derivation { name = \"" <> name <> "\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"exit 1\" ]; " <> fixedAttrs bytes <> " }"
      expression base =
        "let seed = "
          <> fetch base "seed.exe" "/seed" trustPe
          <> "; archive = "
          <> fetch base "tool.tar.gz" "/archive" archive
          <> "; made = "
          <> hostBuilt "made.txt" madeBytes
          <> "; unheld = "
          <> hostBuilt "unheld.txt" unheldBytes
          <> "; in derivation { name = \"tool\"; system = \"x86_64-linux\"; builder = \"${seed}\"; args = [ \"${archive}\" \"${made}\" \"${unheld}\" ]; }"
      mismatching base =
        "let wrong = "
          <> fetch base "wrong.txt" "/wrong" fixedBytes
          <> "; in derivation { name = \"tool\"; system = \"x86_64-linux\"; builder = \"${wrong}\"; args = [ ]; }"
      narInfoTarget out = "/" <> TE.encodeUtf8 (spHash out) <> ".narinfo"
  seedOut <- either (fail . show) pure (makeFixedOutputPath "seed.exe" "sha256" FlatIngestion (sha256Digest trustPe))
  archiveOut <- either (fail . show) pure (makeFixedOutputPath "tool.tar.gz" "sha256" FlatIngestion (sha256Digest archive))
  madeOut <- either (fail . show) pure (makeFixedOutputPath "made.txt" "sha256" FlatIngestion (sha256Digest madeBytes))
  unheldOut <- either (fail . show) pure (makeFixedOutputPath "unheld.txt" "sha256" FlatIngestion (sha256Digest unheldBytes))
  (trustedKey, madeNarInfo) <- either fail pure (signedTestNarInfo madeOut [] "nar/made.nar" madeNar)
  let route target _
        | target == "/seed" = Send (httpResponse "200 OK" trustPe)
        | target == "/archive" = Send (httpResponse "200 OK" archive)
        | target == narInfoTarget madeOut = Send (httpResponse "200 OK" (TE.encodeUtf8 madeNarInfo))
        | target == "/nar/made.nar" = Send (httpResponse "200 OK" madeNar)
        | target == "/wrong" = Send (httpResponse "200 OK" sentBytes)
        | otherwise = Send (httpResponse "404 Not Found" "missing")
  (code, out, err, seen, (jsonCode, jsonOut, jsonErr), (mismatchCode, _, mismatchErr), (listCode, listOut, listErr)) <-
    bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $
      withOpenedBinaryCache route $ \base requests -> do
        let trustRun source store flags =
              Proc.readCreateProcessWithExitCode
                ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--", "trust", "--store", root </> store, "--substituter", T.unpack base, "--trusted-key", T.unpack trustedKey, "--expr", T.unpack source] ++ flags)) {Proc.env = Just isolatedEnv})
                ""
        (code, out, err) <- trustRun (expression base) "store" []
        seen <- requests
        jsonRun <- trustRun (expression base) "store" ["--json", "--no-pretty"]
        mismatchRun <- trustRun (mismatching base) "mismatch-store" []
        -- A list of two derivations that share nothing: the report is of
        -- both closures together.
        listRun <- trustRun ("[ (" <> hostBuilt "made.txt" madeBytes <> ") (" <> hostBuilt "unheld.txt" unheldBytes <> ") ]") "store" ["--json", "--no-pretty"]
        pure (code, out, err, seen, jsonRun, mismatchRun, listRun)
  let path = storePathToText defaultStoreDir
      asked = [narInfoTarget madeOut, "/nar/made.nar", narInfoTarget unheldOut]
  sequence
    [ runTest "trust fetches what a builtin fetches, substitutes what a cache holds, scans both, and builds nothing" $
        case code of
          ExitSuccess ->
            assertEqual
              "stdout"
              [ "Fixed-output inputs run as builders: 1",
                "  " <> path seedOut,
                "    fetched by builtin:fetchurl",
                "    builder of 1 derivation: " <> path seedOut,
                "    PE image: the fetched file",
                "Fixed-output inputs holding prebuilt code: 1",
                "  " <> path archiveOut,
                "    fetched by builtin:fetchurl",
                "    PE image: tool/bin/tool.exe, the bytes of " <> path seedOut,
                "Fixed-output inputs not fully read: 1",
                "  " <> path unheldOut,
                "    built in the closure by /bin/sh, its bytes pinned by its hash",
                "    not read: the store does not hold it",
                "Fixed-output inputs holding no prebuilt code: 1",
                "Builders outside the closure: 1",
                "  /bin/sh, for 2 derivations",
                "Builders in input sources: 0",
                "Builtin builders: 1",
                "  builtin:fetchurl, for 2 derivations",
                "Input sources: 0",
                "This reports what the closure relies on, not whether any of it is safe."
              ]
              (map (T.filter (/= '\r')) (T.lines (T.pack out)))
          _ -> Fail ("exited " <> T.pack (show code) <> ": " <> T.pack err),
      -- A fetch that fails is a build that fails, which exits with the
      -- status of a fixed output that is not the one its derivation fixes.
      runTest "trust exits with the status of the build when a fetch fails, 102 for a fixed output that is not the one its derivation fixes" $
        assertEqual
          ("exited " <> T.pack (show mismatchCode) <> ": " <> T.pack mismatchErr)
          (ExitFailure 102, True)
          (mismatchCode, any ("trust: hash mismatch in fixed-output derivation '" `isPrefixOf`) (lines mismatchErr)),
      runTest "trust asks the caches for each input no builtin fetches before it reports one as not read" $
        assertEqual "requests" (sort asked) (sort (nub (filter (`elem` asked) seen))),
      -- Each input is a run of its own, and the command is one scope.
      runTest "trust fetches a cache's nix-cache-info once, however many of its inputs ask the cache" $
        assertEqual "requests for nix-cache-info" 1 (length (filter (== cacheInfoRequest) seen)),
      runTest "trust --json prints the same report as one JSON document on one line" $
        case (jsonCode, parseJson (T.strip (T.pack jsonOut))) of
          (ExitSuccess, Right report) ->
            let input output = member "fixedOutputInputs" report >>= member (path output)
                field name output = input output >>= member name
                classes = case member "fixedOutputInputs" report of
                  Just (JsonObject inputs) -> Map.map (member "class") inputs
                  _ -> Map.empty
             in assertEqual "one line" 1 (length (T.lines (T.strip (T.pack jsonOut))))
                  `andThen` assertEqual
                    "classes"
                    ( Map.fromList
                        [ (path seedOut, Just (JsonString "runAsBuilder")),
                          (path archiveOut, Just (JsonString "holdsPrebuiltCode")),
                          (path madeOut, Just (JsonString "holdsNoPrebuiltCode")),
                          (path unheldOut, Just (JsonString "notFullyRead"))
                        ]
                    )
                    classes
                  `andThen` assertEqual
                    "the archive's program, the seed's bytes"
                    ( Just
                        ( JsonArray
                            [ JsonObject
                                ( Map.fromList
                                    [ ("kind", JsonString "peImage"),
                                      ("file", JsonNull),
                                      ("member", JsonString "tool/bin/tool.exe"),
                                      ("sha256", JsonString (Hash.bytesToHexText (sha256Digest trustPe))),
                                      ("sameBytesAs", JsonArray [JsonString (path seedOut)])
                                    ]
                                )
                            ]
                        )
                    )
                    (field "prebuiltCode" archiveOut)
                  `andThen` assertEqual
                    "builders"
                    (Just (JsonObject (Map.singleton "/bin/sh" (JsonInt 2))), Just (JsonObject (Map.singleton "builtin:fetchurl" (JsonInt 2))))
                    (member "buildersOutsideClosure" report, member "builtinBuilders" report)
          (ExitSuccess, Left failure) -> Fail ("not JSON: " <> failure)
          _ -> Fail ("exited " <> T.pack (show jsonCode) <> ": " <> T.pack jsonErr),
      runTest "trust of a list reports the closures of every derivation in it together" $
        case (listCode, parseJson (T.strip (T.pack listOut))) of
          (ExitSuccess, Right report) ->
            let classes = case member "fixedOutputInputs" report of
                  Just (JsonObject inputs) -> Map.map (member "class") inputs
                  _ -> Map.empty
             in assertEqual
                  "classes"
                  ( Map.fromList
                      [ (path madeOut, Just (JsonString "holdsNoPrebuiltCode")),
                        (path unheldOut, Just (JsonString "notFullyRead"))
                      ]
                  )
                  classes
          (ExitSuccess, Left failure) -> Fail ("not JSON: " <> failure)
          _ -> Fail ("exited " <> T.pack (show listCode) <> ": " <> T.pack listErr)
    ]
  where
    member name value = case value of
      JsonObject members -> Map.lookup name members
      _ -> Nothing

-- | A substituter listed twice is asked once, at its first listing, as
-- upstream drops a repeated one: a loopback cache holds the narinfo of a
-- builtin:fetchurl output but not its NAR, which is a substitute gone, so
-- every listing left asks for the NAR again before the build fetches the
-- file itself.  The NAR is asked for once however the listing repeats,
-- in nix.conf or between nix.conf and @--substituter@, and twice for two
-- spellings of the cache, one with a trailing slash, which upstream also
-- takes for two substituters.
testSubstituterListingsCLI :: IO [Bool]
testSubstituterListingsCLI = do
  putStrLn "cli/substituter-listings"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-substituter-listings"
  ambient <- isolatedStoreEnvironment root
  let fileBytes = "what the cache lacks the NAR of\n" :: BS.ByteString
      narTarget = "/nar/listed.nar"
      expression base = "derivation { name = \"listed.txt\"; system = \"builtin\"; builder = \"builtin:fetchurl\"; url = \"" <> base <> "/file\"; outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"" <> Hash.bytesToHexText (sha256Digest fileBytes) <> "\"; }"
      environment config =
        ("NIX_CONFIG", config)
          : ("NIX_CONF_DIR", root </> "system")
          : ("NIX_USER_CONF_FILES", "")
          : filter ((`notElem` ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES"]) . fst) ambient
  out <- either (fail . show) pure (makeFixedOutputPath "listed.txt" "sha256" FlatIngestion (sha256Digest fileBytes))
  (trustedKey, narInfo) <- either fail pure (signedTestNarInfo out [] (T.drop 1 (TE.decodeUtf8 narTarget)) (NAR.serialise (NAR.NarRegular False fileBytes)))
  let route target _
        | target == "/" <> TE.encodeUtf8 (spHash out) <> ".narinfo" = Send (httpResponse "200 OK" (TE.encodeUtf8 narInfo))
        | target == "/file" = Send (httpResponse "200 OK" fileBytes)
        | otherwise = Send (httpResponse "404 Not Found" "missing")
      -- A build in a store of its own, with nix.conf's substituters as
      -- given, the settings after them and the flags after those: its
      -- status, every request the server was sent, and its stderr.
      buildWith label listed settings flags = withOpenedBinaryCache route $ \base requests -> do
        let config = "substituters = " <> T.unwords (map ($ base) listed) <> "\ntrusted-public-keys = " <> trustedKey <> "\n" <> settings
        (code, _, err) <-
          Proc.readCreateProcessWithExitCode
            ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--", "build", "--store", root </> label, "--no-out-link", "--expr", T.unpack (expression base)] ++ map ($ T.unpack base) flags)) {Proc.env = Just (environment (T.unpack config))})
            ""
        seen <- requests
        pure (code, seen, err)
      outcome (code, seen, err) = "exit " <> T.pack (show code) <> ", requests " <> T.pack (show seen) <> "; stderr=" <> T.pack err
      asks expected run@(code, seen, _)
        | (code, length (filter (== narTarget) seen)) == (ExitSuccess, expected) = Pass
        | otherwise = Fail (outcome run)
      -- Built by its builder, which downloads the file, with the cache
      -- never opened.
      builtUnasked run@(code, seen, _)
        | (code, seen) == (ExitSuccess, ["/file"]) = Pass
        | otherwise = Fail (outcome run)
      substituteOff = "substitute = false\n"
  bracket_ (forceRemoveIfExists root >> createDirectoryIfMissing True root) (forceRemoveIfExists root) $ do
    inConfig <- buildWith "in-config" [id, id] "" []
    withFlag <- buildWith "with-flag" [id] "" [const "--substituter", id]
    spelledTwice <- buildWith "spelled-twice" [id, (<> "/")] "" []
    offInConfig <- buildWith "substitute-off" [id] substituteOff []
    offByFlag <- buildWith "no-substitute" [id] "" [const "--no-substitute"]
    onByFlag <- buildWith "substitute-flag" [id] substituteOff [const "--substitute"]
    sequence
      [ runTest "a substituter nix.conf lists twice is asked once" $
          asks 1 inConfig,
        runTest "a substituter nix.conf lists and --substituter names again is asked once" $
          asks 1 withFlag,
        runTest "a substituter spelled with a trailing slash and without is two, as upstream reads them" $
          asks 2 spelledTwice,
        -- Upstream's worker has no substituter under substitute = false
        -- (Worker::getSubstituters in worker.cc) and starts no
        -- substitution for a derivation's outputs
        -- (DerivationGoal::haveDerivation in derivation-goal.cc).
        runTest "substitute = false in NIX_CONFIG builds what a substituter holds, and opens no cache" $
          builtUnasked offInConfig,
        runTest "--no-substitute builds what a substituter holds, and opens no cache" $
          builtUnasked offByFlag,
        runTest "--substitute substitutes over substitute = false in NIX_CONFIG" $
          asks 1 onByFlag
      ]

-- ---------------------------------------------------------------------------
-- Tests: the CLI reference
-- ---------------------------------------------------------------------------

-- | Where the reference's JSON is committed, from the repository root.
cliJsonPath :: FilePath
cliJsonPath = "docs" </> "cli.json"

-- | The argument that writes 'Ref.referenceJson' to 'cliJsonPath' in place
-- of running the suite.
writeCliJsonFlag :: String
writeCliJsonFlag = "--write-cli-json"

-- | When a run sets its console's output code page to UTF-8, and which
-- one it sets back.
testConsoleCodePage :: IO [Bool]
testConsoleCodePage = do
  putStrLn "cli/console-code-page"
  mapM
    (uncurry runTest)
    [ ("a console in code page 437 is set back to 437", assertEqual "restore" (Just (CodePage 437)) (codePageToRestore ConsoleOutput (CodePage 437))),
      ("a console already in UTF-8 is left as it is", assertEqual "restore" Nothing (codePageToRestore ConsoleOutput utf8CodePage)),
      ("a process with no console has no code page to set", assertEqual "restore" Nothing (codePageToRestore ConsoleOutput (CodePage 0))),
      ("output that goes to no console leaves the code page as it is", assertEqual "restore" Nothing (codePageToRestore OtherOutput (CodePage 437)))
    ]

-- | The reference against the parser it documents, the committed JSON
-- against the reference, and each example that shows output against what
-- the CLI prints.
testCliReference :: IO [Bool]
testCliReference = do
  putStrLn "cli/reference"
  committed <- try (BS.readFile cliJsonPath)
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-reference"
  ambient <- isolatedStoreEnvironment root
  let -- No nix.conf of the machine's is read: each directory the config
      -- files are looked for in is under the run's own root.
      isolatedEnv =
        ("NIX_CONFIG", noCachesConfig)
          : ("NIX_CONF_DIR", root </> "system")
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CONFIG_DIRS", root </> "config-dirs")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS"]) ambient
      runCLI args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolatedEnv})
          ""
      printsHelp label args = runTestM label $ do
        (code, out, err) <- runCLI args
        pure $ case code of
          ExitSuccess -> assertEqual "stdout" Ref.helpLines (map (T.filter (/= '\r')) (T.lines (T.pack out)))
          _ -> Fail ("exited " <> T.pack (show code) <> ": " <> T.pack err)
      shown =
        [ example
        | entry <- Ref.globalForm : map Ref.command Ref.commandNames,
          example <- toList (Ref.commandExamples entry),
          not (null (Ref.exampleOutput example))
        ]
  checks <-
    sequence
      [ runTest "docs/cli.json is the reference's JSON" $ case committed of
          Left (err :: IOException) -> Fail (T.pack (cliJsonPath <> ": " <> displayException err <> "; " <> regenerateCliJson))
          Right bytes
            | bytes == Ref.referenceJson -> Pass
            | otherwise -> Fail (T.pack (cliJsonPath <> " differs from what Nix.Cli.Reference renders; " <> regenerateCliJson)),
        runTest "every command a flag lists accepts it" $
          allPass
            [ case Cli.parseArgs args of
                Right opts | cliSelects name (Cli.optCommand opts) -> Pass
                other -> Fail (T.pack (unwords args <> ": " <> show (Cli.optCommand <$> other)))
            | (flagName, entry) <- referenceFlags,
              Ref.CommandFlag names <- [Ref.flagScope entry],
              name <- toList names,
              spelling <- toList (Ref.flagSpellings entry),
              let args = cliLine name flagName spelling (cliValue entry)
            ],
        -- The other way round, so --help lists exactly what each command
        -- takes after its words.  A global flag is answered anywhere, and
        -- a spelling two commands give different flags, as build's and
        -- develop's --check, is the other flag's there.
        runTest "no command takes, after its words, a flag the reference does not list for it" $
          allPass
            [ case Cli.parseArgs args of
                Right opts | cliSelects name (Cli.optCommand opts) -> Fail (T.pack (unwords args))
                _ -> Pass
            | (flagName, entry) <- referenceFlags,
              Ref.CommandFlag names <- [Ref.flagScope entry],
              name <- Ref.commandNames,
              name `notElem` names,
              spelling <- toList (Ref.flagSpellings entry),
              spelling `notElem` commandSpellings name,
              let args = cliLine name flagName spelling (cliValue entry)
            ],
        runTest "store optimise takes upstream's other spelling, and no operand" $
          assertEqual "optimize" (Right Cli.CmdStoreOptimise) (Cli.optCommand <$> Cli.parseArgs ["store", "optimize"])
            `andThen` assertEqual "an operand" (Left "unknown store optimise argument: x") (Cli.optCommand <$> Cli.parseArgs ["store", "optimise", "x"]),
        runTest "push and store delete take their paths in the order given, flags among them" $
          assertEqual "store delete" (Right (Cli.CmdStoreDelete ["a", "b", "c"])) (Cli.optCommand <$> Cli.parseArgs ["store", "delete", "a", "b", "--store", "/s", "c"])
            `andThen` assertEqual "push" (Right (Cli.CmdPush (Cli.PushArgs (Just "u") Nothing Nothing Nothing False ["a", "b", "c"]))) (Cli.optCommand <$> Cli.parseArgs ["push", "a", "--cache", "u", "b", "c"]),
        runTest "a global flag is answered on its own" $
          allPass
            [ case Cli.parseArgs [T.unpack spelling] of
                Right opts | Cli.optCommand opts `elem` [Cli.CmdHelp, Cli.CmdVersion] -> Pass
                other -> Fail (spelling <> ": " <> T.pack (show (Cli.optCommand <$> other)))
            | flagName <- Ref.globalFlags,
              spelling <- toList (Ref.flagSpellings (Ref.flag flagName))
            ],
        runTest "a global flag is answered after each command's words and after its operands" $
          allPass
            [ case Cli.optCommand <$> Cli.parseArgs args of
                Right answer | Just answer == globalAnswer flagName -> Pass
                other -> Fail (T.pack (unwords args <> ": " <> show other))
            | flagName <- Ref.globalFlags,
              spelling <- toList (Ref.flagSpellings (Ref.flag flagName)),
              prefix <- nub (concatMap cliPrefixes Ref.commandNames ++ [cliWords name ++ cliOperands name flagName | name <- Ref.commandNames]),
              let args = prefix ++ [T.unpack spelling]
            ],
        -- A flag with values is asked for them when the line ends before
        -- it has them all; one without parses when it ends a complete
        -- line, where a clause that wanted a value would have nothing to
        -- take.
        runTest "a flag asks for values exactly when its entry names them" $
          allPass
            [ let values = cliValue entry
                  missing = Left (cliShortfall flagName spelling values)
                  given count = Cli.optCommand <$> Cli.parseArgs (prefix ++ [T.unpack spelling] ++ take count values)
                  complete = prefix ++ operands ++ [T.unpack spelling]
               in case (values, Cli.parseArgs complete) of
                    (_ : _, _) | all ((== missing) . given) [0 .. length values - 1] -> Pass
                    ([], Right _) | given 0 /= missing -> Pass
                    (_, completed) -> Fail (T.pack (unwords (prefix ++ [T.unpack spelling]) <> ": " <> show (map given [0 .. length values]) <> "; " <> unwords complete <> ": " <> show (Cli.optCommand <$> completed)))
            | (flagName, entry) <- referenceFlags,
              (prefix, operands) <- case Ref.flagScope entry of
                Ref.GlobalFlag -> [([], [])]
                Ref.CommandFlag names -> [(cliWords name, cliOperands name flagName) | name <- toList names],
              spelling <- toList (Ref.flagSpellings entry)
            ],
        runTest "every example parses as the command it documents" $
          allPass
            ( [ exampleParses (`elem` [Cli.CmdHelp, Cli.CmdVersion]) example
              | example <- toList (Ref.commandExamples Ref.globalForm)
              ]
                ++ [ exampleParses (cliSelects name) example
                   | name <- Ref.commandNames,
                     example <- toList (Ref.commandExamples (Ref.command name))
                   ]
            ),
        runTest "spellings are well formed and name one flag each where they apply" $
          let spellings = [(scope, spelling) | (_, entry) <- referenceFlags, scope <- scopeCommands (Ref.flagScope entry), spelling <- toList (Ref.flagSpellings entry)]
              scopeCommands scope = case scope of
                Ref.GlobalFlag -> [Nothing]
                Ref.CommandFlag names -> map Just (toList names)
              longFormed = all (\part -> not (T.null part) && T.all isAsciiLower part) . T.splitOn "-"
              wellFormed entry =
                all longFormed (Ref.flagLong entry : toList (Ref.flagAlias entry))
                  && maybe True isAsciiLetter (Ref.flagShort entry)
           in assertEqual "malformed" [] [Ref.flagLong entry | (_, entry) <- referenceFlags, not (wellFormed entry)]
                `andThen` assertEqual "repeated" [] [spelling | (spelling, count) <- Map.toList (Map.fromListWith (+) [(spelling, 1 :: Int) | spelling <- spellings]), count > 1],
        -- A value of 1 or 0 moves each from its default, a Boolean that is
        -- on by default by 0, sandbox, whose values are words, by relaxed,
        -- and access-tokens by a token for a host.  Each is set with flakes
        -- on, without which flake-registry is ignored.
        runTest "every setting is one nix.conf resolves" $
          let resolved assignments = Config.resolveConfig (Config.ConfigAssignment "experimental-features" "flakes" : assignments)
              moves setting value = case resolved [Config.ConfigAssignment (TE.encodeUtf8 (Ref.settingName setting)) value] of
                Left _ -> False
                moved -> moved /= resolved []
           in allPass
                [ if any (moves setting) ["1", "0", "relaxed", "host=token"] then Pass else Fail (Ref.settingName setting <> ": none of 1, 0, relaxed and host=token moves the configuration")
                | setting <- toList (Ref.configSettings Ref.configuration)
                ],
        runTest "the settings reference states each host's default substituters, and the names of its default trusted keys, as code" $
          let described name = T.concat [Ref.settingDescription setting | setting <- toList (Ref.configSettings Ref.configuration), Ref.settingName setting == name]
              unstated name field =
                [ (host, entry)
                | host <- [minBound .. maxBound],
                  entry <- field (Config.defaultNixConfigFor host),
                  not ((T.singleton Ref.codeMark <> entry <> T.singleton Ref.codeMark) `T.isInfixOf` described name)
                ]
           in assertEqual "substituters" [] (unstated "substituters" ncSubstituters)
                `andThen` assertEqual "trusted-public-keys" [] (unstated "trusted-public-keys" (map (T.takeWhile (/= ':')) . ncTrustedPublicKeys)),
        runTest "the global form names the exit status of each way a builder fails that has one" $
          let paragraphs = T.unwords (toList (Ref.commandDescription Ref.globalForm))
              named fault = (" " <> T.pack (show (faultStatus fault)) <> " when") `T.isInfixOf` paragraphs
           in assertEqual "named" [True, True, True] (map named [PermanentFault, TimedOutFault, HashMismatchFault]),
        runTest "help lists --no-allow-import-from-derivation" $
          if any ("--no-allow-import-from-derivation" `T.isInfixOf`) Ref.helpLines then Pass else Fail (T.unlines Ref.helpLines),
        runTest "marked text closes every code span, and help prints no marks" $
          let marked =
                [ text
                | entry <- Ref.globalForm : map Ref.command Ref.commandNames,
                  text <-
                    toList (Ref.commandDescription entry)
                      ++ map Ref.formSummary (toList (Ref.commandForms entry))
                      ++ map Ref.exampleDescription (toList (Ref.commandExamples entry))
                ]
                  ++ [Ref.flagDescription (Ref.flag name) | name <- Ref.flagNames]
                  ++ [Ref.settingDescription setting | setting <- toList (Ref.configSettings Ref.configuration)]
                  ++ [Ref.configDescription Ref.configuration]
           in assertEqual "unclosed" [] (filter (odd . T.count (T.singleton Ref.codeMark)) marked)
                `andThen` assertEqual "printed" [] (filter (T.any (== Ref.codeMark)) Ref.helpLines),
        runTest "the JSON holds each description's paragraphs with a blank line between them" $
          let paragraphs = map (toList . Ref.commandDescription . Ref.command) Ref.commandNames
              described =
                [ T.splitOn "\n\n" description
                | Right (JsonObject reference) <- [parseJson (TE.decodeUtf8 Ref.referenceJson)],
                  Just (JsonArray entries) <- [Map.lookup "commands" reference],
                  JsonObject entry <- entries,
                  Just (JsonString description) <- [Map.lookup "description" entry]
                ]
              broken paragraph = T.null (T.strip paragraph) || T.any (`elem` ("\r\n" :: String)) paragraph
           in assertEqual "descriptions" paragraphs described
                `andThen` assertEqual "empty or holding a line break" [] (filter broken (toList (Ref.commandDescription Ref.globalForm) ++ concat paragraphs)),
        runTest "help fits its width" $
          assertEqual "longer" [] (filter ((> Ref.helpWidth) . T.length) Ref.helpLines),
        runTest "the reference says how long daemon uninstall waits for the service to stop, which is how long the service is given" $
          let waiting = "waiting up to " <> T.pack (show stopWaitSeconds) <> " seconds for it to stop"
           in assertEqual "the wait" True (any (waiting `T.isInfixOf`) (Ref.commandDescription (Ref.command Ref.DaemonUninstallCommand))),
        runTest "an example reads as it is typed" $
          assertEqual "shell" "nova-nix eval --expr '1 + 2'" (Ref.exampleCommandLine (Ref.Example "" ("eval" :| ["--expr", "1 + 2"]) []))
            `andThen` assertEqual "quote" "'it'\\''s'" (Ref.shellQuote "it's")
            `andThen` assertEqual "empty" "''" (Ref.shellQuote "")
            `andThen` assertEqual "zsh's equals expansion" "'=ls'" (Ref.shellQuote "=ls"),
        runTestM "a quoted argument reads back as itself" $
          quickCheckPasses $
            QC.forAll genShellText $
              \text -> readShellWord (Ref.shellQuote text) QC.=== Just text,
        runTestM "wrapped text keeps its words and fits its width" $
          quickCheckPasses $
            QC.forAll ((,) <$> QC.chooseInt (1, 40) <*> genWrapText) $ \(width, text) ->
              let wrapped = Ref.wrapWords width text
               in T.words (T.unwords wrapped) QC.=== T.words text
                    QC..&&. all (\line -> T.length line <= width || length (T.words line) == 1) wrapped,
        runTestM "indented JSON parses back to the value it came from" $
          quickCheckPasses $
            QC.forAll (genJson 3) $ \json ->
              (parseJson =<< either (Left . T.pack . show) Right (TE.decodeUtf8' (renderIndentedJson json))) QC.=== Right json
      ]
  ran <-
    bracket_
      (forceRemoveIfExists root >> createDirectoryIfMissing True root)
      (forceRemoveIfExists root)
      ( do
          examples <-
            mapM
              ( \example -> runTestM ("example prints what it shows: " <> Ref.exampleCommandLine example) $ do
                  (code, out, err) <- runCLI (map T.unpack (toList (Ref.exampleArguments example)))
                  pure $ case code of
                    ExitSuccess -> assertEqual "stdout" (Ref.exampleOutput example) (map (T.filter (/= '\r')) (T.lines (T.pack out)))
                    _ -> Fail ("exited " <> T.pack (show code) <> ": " <> T.pack err)
              )
              shown
          helps <-
            mapM
              (\prefix -> printsHelp ("nova-nix " <> T.pack (unwords prefix) <> " --help prints the help and exits 0") (prefix ++ ["--help"]))
              (nub (concatMap cliPrefixes Ref.commandNames))
          pure (examples ++ helps)
      )
  pure (checks ++ ran)
  where
    referenceFlags = [(name, Ref.flag name) | name <- Ref.flagNames]
    commandSpellings name =
      [ spelling
      | (_, entry) <- referenceFlags,
        Ref.CommandFlag names <- [Ref.flagScope entry],
        name `elem` names,
        spelling <- toList (Ref.flagSpellings entry)
      ]
    regenerateCliJson = "from the repository root, regenerate it with: cabal run --enable-tests -v0 nova-nix-test -- " <> writeCliJsonFlag
    allPass = foldr andThen Pass
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c
    exampleParses accepts example =
      let args = map T.unpack (toList (Ref.exampleArguments example))
       in case Cli.parseArgs args of
            Right opts | accepts (Cli.optCommand opts) -> Pass
            other -> Fail (T.pack (unwords args <> ": " <> show (Cli.optCommand <$> other)))

-- | The arguments that select a command.
cliWords :: Ref.CommandName -> [String]
cliWords = map T.unpack . Ref.commandWords

-- | The words that start a command: its first word, as @store@, through
-- all of them.
cliPrefixes :: Ref.CommandName -> [[String]]
cliPrefixes = drop 1 . inits . cliWords

-- | The command a global flag selects.
globalAnswer :: Ref.FlagName -> Maybe Cli.Command
globalAnswer flagName = case flagName of
  Ref.HelpFlag -> Just Cli.CmdHelp
  Ref.VersionFlag -> Just Cli.CmdVersion
  _ -> Nothing

-- | A value for each value a flag needs, one for each name its entry gives
-- outside brackets: a number for @N@, which the flags that set a number of
-- seconds read as they are parsed, and for @UID@, and otherwise a word, which the parser
-- accepts unchecked, or, for a flag whose value it reads as it reads the
-- flag, as @store add@'s @--mode@ and @--hash-algo@, refuses, which still
-- selects the command.
cliValue :: Ref.FlagEntry -> [String]
cliValue entry = maybe [] (map sample . filter (not . ("[" `T.isPrefixOf`)) . T.words) (Ref.flagArgument entry)
  where
    sample name
      | name `elem` ["N", "UID"] = "1"
      | otherwise = "value"

-- | A command line with a flag and its values in it, completed by the
-- operands the command needs: after the flag, or before it for
-- @--command@, which takes every argument after it.
cliLine :: Ref.CommandName -> Ref.FlagName -> Text -> [String] -> [String]
cliLine name flagName spelling values = case flagName of
  Ref.ShellCommandFlag -> cliWords name ++ cliOperands name flagName ++ [T.unpack spelling] ++ values
  _ -> cliWords name ++ [T.unpack spelling] ++ values ++ cliOperands name flagName

-- | What the parser says to a flag given fewer values than it needs:
-- upstream's words after @error: @ for @--command@, under either
-- spelling.
cliShortfall :: Ref.FlagName -> Text -> [String] -> String
cliShortfall flagName spelling values = case (flagName, values) of
  (Ref.ShellCommandFlag, _) -> "error: --command requires at least one argument"
  (Ref.OverrideFlakeFlag, _) -> "--override-flake requires two flake references"
  (Ref.OverrideInputFlag, _) -> "--override-input requires an input path and a flake reference"
  (_, [_, _]) -> T.unpack spelling <> " requires a name and a value"
  _ -> T.unpack spelling <> " requires a value"

-- | What completes a command line once a flag is in it: the operands the
-- command needs, but an expression when the flag gives one, as @--expr@ and
-- @--file@ do, and a flake in its place when the flag is about a lock file.
cliOperands :: Ref.CommandName -> Ref.FlagName -> [String]
cliOperands name flagName = case name of
  Ref.EvalCommand -> expression
  Ref.InstantiateCommand -> expression
  Ref.BuildCommand -> expression
  Ref.BundleCommand -> expression
  Ref.DevelopCommand -> expression
  Ref.PrintDevEnvCommand -> expression
  Ref.TrustCommand -> expression
  Ref.DerivationShowCommand -> expression
  Ref.FlakeLockCommand -> []
  Ref.FlakeUpdateCommand -> []
  Ref.FlakeCheckCommand -> []
  Ref.FlakeShowCommand -> []
  Ref.FlakeMetadataCommand -> []
  Ref.FlakeInfoCommand -> []
  Ref.FlakePrefetchCommand -> []
  Ref.FlakePrefetchInputsCommand -> []
  Ref.FlakeArchiveCommand -> []
  Ref.FlakeCloneCommand -> []
  Ref.FlakeInitCommand -> []
  Ref.FlakeNewCommand -> ["directory"]
  Ref.PushCommand -> ["--cache", "https://cache.example.org", "hash-name"]
  Ref.StoreAddCommand -> ["file"]
  Ref.StoreAddFixedCommand -> ["sha256", "file"]
  Ref.StoreDeleteCommand -> ["hash-name"]
  Ref.StoreGcCommand -> []
  Ref.StoreOptimiseCommand -> []
  Ref.ProfileAddCommand -> expression
  Ref.ProfileRemoveCommand -> ["hello" | flagName /= Ref.AllFlag]
  Ref.ProfileUpgradeCommand -> ["hello" | flagName /= Ref.AllFlag] ++ ["--dry-run" | flagName == Ref.JsonFlag]
  Ref.ProfileListCommand -> []
  Ref.ProfileHistoryCommand -> []
  Ref.ProfileRollbackCommand -> []
  Ref.ProfileWipeHistoryCommand -> []
  Ref.RegistryListCommand -> []
  Ref.RegistryAddCommand -> ["nixpkgs", "path:/nixpkgs"]
  Ref.RegistryRemoveCommand -> ["nixpkgs"]
  Ref.RegistryPinCommand -> ["nixpkgs"]
  Ref.RegistryResolveCommand -> ["nixpkgs"]
  Ref.KeyGenerateSecretCommand -> concat [["--key-name", "value"] | flagName /= Ref.KeyNameFlag]
  Ref.KeyConvertSecretToPublicCommand -> []
  Ref.DaemonCommand -> []
  Ref.DaemonInstallCommand -> []
  Ref.DaemonUninstallCommand -> []
  Ref.DaemonGrantDevicesCommand -> []
  Ref.InitCommand -> []
  Ref.PcSwitchCommand -> []
  Ref.PcRollbackCommand -> []
  Ref.PcHistoryCommand -> []
  Ref.PcRemoveCommand -> []
  Ref.SelfUpgradeCommand -> []
  Ref.SelfUninstallCommand -> ["--remove-store" | flagName == Ref.OwnerFlag]
  Ref.SelfInstallCommand -> ["--store-only" | flagName == Ref.OwnerFlag]
  where
    expression
      | flagName `elem` [Ref.ExprFlag, Ref.FileFlag] = []
      | flagName `elem` [Ref.OverrideInputFlag, Ref.ReferenceLockFileFlag, Ref.OutputLockFileFlag, Ref.NoUpdateLockFileFlag, Ref.NoWriteLockFileFlag, Ref.CommitLockFileFlag, Ref.AllowDirtyLocksFlag, Ref.NoAllowDirtyLocksFlag] = [".#"]
      | otherwise = ["--expr", "1"]

-- | Whether a parsed command is the reference's command.
cliSelects :: Ref.CommandName -> Cli.Command -> Bool
cliSelects name parsed = case (name, parsed) of
  (Ref.EvalCommand, Cli.CmdEval _) -> True
  (Ref.InstantiateCommand, Cli.CmdInstantiate {}) -> True
  (Ref.BuildCommand, Cli.CmdBuild {}) -> True
  (Ref.BundleCommand, Cli.CmdBundle {}) -> True
  (Ref.DevelopCommand, Cli.CmdDevelop {}) -> True
  (Ref.PrintDevEnvCommand, Cli.CmdPrintDevEnv {}) -> True
  (Ref.TrustCommand, Cli.CmdTrust {}) -> True
  (Ref.DerivationShowCommand, Cli.CmdDerivationShow {}) -> True
  (Ref.FlakeLockCommand, Cli.CmdFlake (FlakeLock _)) -> True
  (Ref.FlakeUpdateCommand, Cli.CmdFlake (FlakeUpdate _ _)) -> True
  (Ref.FlakeCheckCommand, Cli.CmdFlake (FlakeCheck _ _)) -> True
  (Ref.FlakeShowCommand, Cli.CmdFlake (FlakeShow _ _)) -> True
  (Ref.FlakeMetadataCommand, Cli.CmdFlake (FlakeMetadata _ _)) -> True
  (Ref.FlakeInfoCommand, Cli.CmdFlake (FlakeInfo _ _)) -> True
  (Ref.FlakePrefetchCommand, Cli.CmdFlake (FlakePrefetch _ _)) -> True
  (Ref.FlakePrefetchInputsCommand, Cli.CmdFlake (FlakePrefetchInputs _)) -> True
  (Ref.FlakeArchiveCommand, Cli.CmdFlake (FlakeArchive _ _)) -> True
  (Ref.FlakeCloneCommand, Cli.CmdFlake (FlakeClone _ _)) -> True
  (Ref.FlakeInitCommand, Cli.CmdFlake (FlakeInit _)) -> True
  (Ref.FlakeNewCommand, Cli.CmdFlake (FlakeNew _ _)) -> True
  (Ref.PushCommand, Cli.CmdPush _) -> True
  (Ref.StoreAddCommand, Cli.CmdStoreAdd _) -> True
  (Ref.StoreAddFixedCommand, Cli.CmdStoreAddFixed {}) -> True
  (Ref.StoreDeleteCommand, Cli.CmdStoreDelete _) -> True
  (Ref.StoreGcCommand, Cli.CmdStoreGc _) -> True
  (Ref.StoreOptimiseCommand, Cli.CmdStoreOptimise) -> True
  (Ref.ProfileAddCommand, Cli.CmdProfileAdd {}) -> True
  (Ref.ProfileRemoveCommand, Cli.CmdProfileRemove {}) -> True
  (Ref.ProfileUpgradeCommand, Cli.CmdProfileUpgrade {}) -> True
  (Ref.ProfileListCommand, Cli.CmdProfileList {}) -> True
  (Ref.ProfileHistoryCommand, Cli.CmdProfileHistory {}) -> True
  (Ref.ProfileRollbackCommand, Cli.CmdProfileRollback {}) -> True
  (Ref.ProfileWipeHistoryCommand, Cli.CmdProfileWipeHistory {}) -> True
  (Ref.RegistryListCommand, Cli.CmdRegistry Cli.RegistryList) -> True
  (Ref.RegistryAddCommand, Cli.CmdRegistry (Cli.RegistryAdd {})) -> True
  (Ref.RegistryRemoveCommand, Cli.CmdRegistry (Cli.RegistryRemove {})) -> True
  (Ref.RegistryPinCommand, Cli.CmdRegistry (Cli.RegistryPin {})) -> True
  (Ref.RegistryResolveCommand, Cli.CmdRegistry (Cli.RegistryResolve _)) -> True
  (Ref.KeyGenerateSecretCommand, Cli.CmdKeyGenerateSecret _) -> True
  (Ref.KeyConvertSecretToPublicCommand, Cli.CmdKeyConvertSecretToPublic) -> True
  (Ref.DaemonCommand, Cli.CmdDaemon {}) -> True
  (Ref.DaemonInstallCommand, Cli.CmdDaemonInstall {}) -> True
  (Ref.DaemonUninstallCommand, Cli.CmdDaemonUninstall {}) -> True
  (Ref.DaemonGrantDevicesCommand, Cli.CmdDaemonGrantDevices) -> True
  (Ref.InitCommand, Cli.CmdInit _) -> True
  (Ref.PcSwitchCommand, Cli.CmdPc (Cli.PcSwitch {})) -> True
  (Ref.PcRollbackCommand, Cli.CmdPc (Cli.PcRollback {})) -> True
  (Ref.PcHistoryCommand, Cli.CmdPc Cli.PcHistory) -> True
  (Ref.PcRemoveCommand, Cli.CmdPc (Cli.PcRemove {})) -> True
  (Ref.SelfUpgradeCommand, Cli.CmdSelfUpgrade _ _) -> True
  (Ref.SelfUninstallCommand, Cli.CmdSelfUninstall {}) -> True
  (Ref.SelfInstallCommand, Cli.CmdSelfInstall {}) -> True
  -- --owner makes either command root's part alone.
  (Ref.SelfInstallCommand, Cli.CmdSelfStorePart (Plan.SetUpStore _) _ _ _) -> True
  (Ref.SelfUninstallCommand, Cli.CmdSelfStorePart Plan.TakeDownStore _ _ _) -> True
  (Ref.SelfUninstallCommand, Cli.CmdSelfDaemonPart {}) -> True
  _ -> False

-- | One word read back as a POSIX shell reads it, for what
-- 'Ref.shellQuote' writes: plain characters, single-quoted runs, and a
-- character escaped by a backslash.  A character the shell would act on
-- is no reading at all.
readShellWord :: Text -> Maybe Text
readShellWord = go ""
  where
    go acc rest = case T.uncons rest of
      Nothing -> Just acc
      Just ('\'', more) -> case T.break (== '\'') more of
        (quoted, closing) -> case T.uncons closing of
          Just (_, after) -> go (acc <> quoted) after
          Nothing -> Nothing
      Just ('\\', more) -> case T.uncons more of
        Just (escaped, after) -> go (T.snoc acc escaped) after
        Nothing -> Nothing
      Just (c, more)
        | c `elem` shellSpecial -> Nothing
        | otherwise -> go (T.snoc acc c) more
    shellSpecial = " \t\n\"#$&()*;<>?[]`{|}~!" :: String

-- | Text with the characters a shell acts on mixed among plain ones.
genShellText :: QC.Gen Text
genShellText = T.pack <$> QC.listOf (QC.elements "a1_-=:/.,@%+ '\"\\$`;&|<>()*?[]#~{}!\t\n")

-- | Words of a few lengths, runs of spaces between them.
genWrapText :: QC.Gen Text
genWrapText = T.pack <$> QC.listOf (QC.elements "abcdefghij        ")

-- | An assignment of a setting the store sends a daemon, under any of the
-- spellings that set it, to a value the setting takes.
genStoreAssignment :: QC.Gen Config.ConfigAssignment
genStoreAssignment =
  QC.oneof
    [ assign (spellings ["substituters", "binary-caches", "trusted-public-keys", "trusted-substituters", "secret-key-files"]) genTokens,
      assign (QC.elements ["require-sigs", "always-allow-substitutes", "sandbox-fallback", "darwin-log-sandbox-violations", "require-drop-supplementary-groups", "filter-syscalls", "allow-new-privileges"]) (QC.elements ["true", "false", "yes", "no", "1", "0"]),
      assign (pure "sandbox") (QC.elements ["true", "relaxed", "false"]),
      assign (spellings ["sandbox-paths", "build-chroot-dirs", "allowed-impure-host-deps"]) genTokens,
      assign (QC.elements ["sandbox-build-dir", "sandbox-dev-shm-size", "ssl-cert-file", "build-users-group", "pasta-path"]) genToken,
      assign (QC.elements ["max-substitution-jobs", "substitution-max-jobs", "filetransfer-retry-attempts", "download-attempts", "log-lines", "connect-timeout", "stalled-download-timeout"]) (BS8.pack . show <$> QC.choose (0 :: Int, 99)),
      assign (QC.elements ["timeout", "build-timeout"]) (BS8.pack . show <$> QC.choose (-99 :: Int, 99))
    ]
  where
    assign name value = Config.ConfigAssignment <$> name <*> value
    spellings names = (<>) <$> QC.elements ["", "extra-"] <*> QC.elements names
    genTokens = BS8.unwords <$> QC.listOf1 genToken
    genToken = BS8.pack <$> QC.listOf1 (QC.elements ['a' .. 'z'])

-- ---------------------------------------------------------------------------
-- Tests: substituter signature verification (the --trusted-key trust gate)
-- ---------------------------------------------------------------------------

-- | The nix.conf / NIX_CONFIG resolver: parsing, aliases, the extra-
-- append rule, the precedence fold, include expansion over an in-memory
-- file map, and the file cascade.  The trusted-key cases are the
-- security-relevant ones, a plain assignment in a higher source replaces
-- the trusted set, an extra- widens it.
testNixConfig :: IO [Bool]
testNixConfig = do
  putStrLn "config/nix-conf"
  let -- A root the platform agrees is absolute: "/" is not one on
      -- Windows, for System.FilePath and for upstream's canonPath alike.
      root = if SI.os == "mingw32" then "C:\\" else "/"
      etcNix = root </> "etc" </> "nix"
      etcXdg = root </> "etc" </> "xdg"
      etcXdgLocal = root </> "etc" </> "xdg-local"
      configHome = root </> "home" </> "u" </> ".config"
      nixConfigHome = root </> "home" </> "u" </> "nix-config"
      systemConf = etcNix </> "nix.conf"
      xdgConf dir = dir </> "nix" </> "nix.conf"
      -- The expander's one effect, served from an in-memory map: a path
      -- is in it or there is nothing there.
      readFrom files path = Identity (maybe (Left Config.ConfigFileMissing) Right (Map.lookup path files))
      resolveWith files paths env = runIdentity (Config.loadConfig (readFrom files) paths env)
      substitutersOf files paths env = ncSubstituters <$> resolveWith files paths env
      fileMap = Map.mapKeys asciiPath . Map.fromList
      -- The same, over the cascade a 'ConfigLocations' computes.
      substitutersAt files locations env = Config.configFilePaths locations >>= \paths -> substitutersOf files paths env
      firstPathOf locations = listToMaybe <$> Config.configFilePaths locations
      -- Successive texts as successive files, weakest first.
      resolveTexts texts =
        let paths = [asciiPath (root </> "src" </> (show index ++ ".conf")) | index <- [1 .. length texts]]
         in resolveWith (Map.fromList (zip paths texts)) paths Nothing
      subs = fmap ncSubstituters . resolveTexts
      keys = fmap ncTrustedPublicKeys . resolveTexts
      secretKeyFiles = fmap ncSecretKeyFiles . resolveTexts
      requireSigs = fmap ncRequireSigs . resolveTexts
      fallback = fmap ncFallback . resolveTexts
      substitute = fmap ncSubstitute . resolveTexts
      keepFailed = fmap ncKeepFailed . resolveTexts
      autoOptimise = fmap ncAutoOptimiseStore . resolveTexts
      alwaysAllowSubstitutes = fmap ncAlwaysAllowSubstitutes . resolveTexts
      uris = fmap ncAllowedUris . resolveTexts
      -- What each host substitutes from and trusts when nothing says
      -- otherwise: upstream's cache and key, and on Windows the Windows
      -- cache and key alone.
      upstreamCache = "https://cache.nixos.org/" :: Text
      upstreamKey = "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=" :: Text
      windowsCache = "https://cache.novavero.ai" :: Text
      windowsKey = "cache.novavero.ai-1:9gQ7tLWMM+2tdC9H5sKMJltDIPfD7X2GWlZe8Aa8hHQ=" :: Text
      hostDefaults = [(PosixHost, upstreamCache, upstreamKey), (WindowsHost, windowsCache, windowsKey)]
      -- The configuration assignments make from a host's defaults, whatever
      -- host the suite runs on.
      resolvedOn host assignments = foldM Config.applyAssignment (Config.defaultNixConfigFor host) (map (uncurry Config.ConfigAssignment) assignments)
      cascade =
        Config.ConfigLocations
          { Config.clConfDir = Nothing,
            Config.clSystemConfDir = Just (asciiPath etcNix),
            Config.clUserConfFiles = Nothing,
            Config.clNixConfigHome = Nothing,
            Config.clConfigHome = asciiPath configHome,
            Config.clConfigDirs = map asciiPath [etcXdg, etcXdgLocal]
          }
      cascadeFiles =
        fileMap
          [ (systemConf, "substituters = https://system"),
            (xdgConf etcXdgLocal, "substituters = https://xdg-local"),
            (xdgConf etcXdg, "substituters = https://xdg"),
            (xdgConf configHome, "substituters = https://home")
          ]
      listVar = BS8.pack . intercalate [searchPathSeparator]
      depth = fmap ncMaxCallDepth . resolveTexts
      depthOf value = depth ["max-call-depth = " <> value]
      refused = either (const True) (const False) . depthOf
      cores = fmap ncCores . resolveTexts
      attempts = fmap ncDownloadAttempts . resolveTexts
      substitutionJobs = fmap ncMaxSubstitutionJobs . resolveTexts
      tarballTtl = fmap ncTarballTtl . resolveTexts
      logLines = fmap ncLogLines . resolveTexts
      waits = fmap (\config -> (ncConnectTimeout config, ncStalledDownloadTimeout config)) . resolveTexts
      limits = fmap (\config -> (ncBuildTimeout config, ncMaxSilentTime config)) . resolveTexts
      -- The global flake registry and the warnings successive texts as
      -- successive files give.
      loadedRegistry texts =
        let paths = [asciiPath (root </> "src" </> (show index ++ ".conf")) | index <- [1 .. length texts]]
         in fmap (ncFlakeRegistry . fst) <$> runIdentity (Config.loadConfigAssigned (readFrom (Map.fromList (zip paths texts))) paths Nothing)
      ignoredRegistry = "Ignoring setting 'flake-registry' because experimental feature 'flakes' is not enabled"
      -- Bytes with no UTF-8 reading (0xE9, Latin-1's e-acute).  They are
      -- a host path on POSIX and none on Windows, whose paths are UTF-16,
      -- so the cases holding them branch on whether they spell one.
      latin1 = "caf\xE9" :: BS.ByteString
      -- What a lossy decode would open instead: U+FFFD's UTF-8.
      replaced = "caf\xEF\xBF\xBD"
      nixConfName = asciiPath "nix.conf"
  sequence
    [ runTest "parses a whitespace-split substituters list" $
        assertEqual "subs" (Right ["https://a", "https://b"]) (subs ["substituters = https://a https://b"]),
      runTest "a comment truncates the line" $
        assertEqual "comment" (Right ["https://a"]) (subs ["substituters = https://a # not https://b"]),
      runTest "a plain assignment replaces across sources" $
        assertEqual "replace" (Right ["https://b"]) (subs ["substituters = https://a", "substituters = https://b"]),
      runTest "extra- appends within a source set" $
        assertEqual "append" (Right ["https://a", "https://b"]) (subs ["substituters = https://a", "extra-substituters = https://b"]),
      runTest "binary-caches aliases substituters" $
        assertEqual "alias" (Right ["https://a"]) (subs ["binary-caches = https://a"]),
      runTest "extra- composes with an alias" $
        assertEqual "extra-alias" (Right ["https://a", "https://b"]) (subs ["substituters = https://a", "extra-binary-caches = https://b"]),
      runTest "binary-cache-public-keys aliases trusted-public-keys" $
        assertEqual "key-alias" (Right ["k1"]) (keys ["binary-cache-public-keys = k1"]),
      runTest "a higher source plainly replaces the trusted set" $
        assertEqual "trust-replace" (Right ["k2"]) (keys ["trusted-public-keys = k1", "trusted-public-keys = k2"]),
      runTest "a higher source with extra- widens the trusted set" $
        assertEqual "trust-widen" (Right ["k1", "k2"]) (keys ["trusted-public-keys = k1", "extra-trusted-public-keys = k2"]),
      runTest "secret-key-files is a list of files, empty by default, that a higher source replaces and extra- widens" $
        assertEqual "default" (Right []) (secretKeyFiles [])
          `andThen` assertEqual "replace" (Right ["/b"]) (secretKeyFiles ["secret-key-files = /a", "secret-key-files = /b"])
          `andThen` assertEqual "widen" (Right ["/a", "/b", "/c"]) (secretKeyFiles ["secret-key-files = /a /b", "extra-secret-key-files = /c"]),
      runTest "require-sigs is a Boolean, on by default" $
        assertEqual "default" (Right True) (requireSigs [])
          `andThen` assertEqual "off" (Right False) (requireSigs ["require-sigs = false"])
          `andThen` assertEqual "refused" (Left "Boolean setting 'require-sigs' has invalid value 'maybe'") (requireSigs ["require-sigs = maybe"]),
      runTest "fallback is a Boolean, off by default, and build-fallback aliases it" $
        assertEqual "default" (Right False) (fallback [])
          `andThen` assertEqual "on" (Right True) (fallback ["fallback = true"])
          `andThen` assertEqual "alias" (Right True) (fallback ["build-fallback = yes"])
          `andThen` assertEqual "replaced" (Right False) (fallback ["fallback = true", "fallback = false"])
          `andThen` assertEqual "typo" (Left "Boolean setting 'fallback' has invalid value 'ture'") (fallback ["fallback = ture"]),
      runTest "an invalid build-fallback is refused naming fallback, as upstream's error names the setting" $
        assertEqual "alias-typo" (Left "Boolean setting 'fallback' has invalid value 'maybe'") (fallback ["build-fallback = maybe"]),
      runTest "substitute is a Boolean, on by default, and build-use-substitutes aliases it" $
        assertEqual "default" (Right True) (substitute [])
          `andThen` assertEqual "off" (Right False) (substitute ["substitute = false"])
          `andThen` assertEqual "alias" (Right False) (substitute ["build-use-substitutes = 0"])
          `andThen` assertEqual "refused" (Left "Boolean setting 'substitute' has invalid value 'maybe'") (substitute ["build-use-substitutes = maybe"]),
      -- Upstream's two flags for a Boolean setting, each registered under
      -- the setting's older name too, the later registration holding it
      -- (BaseSetting<bool>::convertToArg in configuration.cc,
      -- Args::addFlag in args.cc).
      runTest "build, eval and trust take upstream's --substitute and --no-substitute, its older name meaning --no-substitute as upstream's does, the later flag winning" $
        let substituting args = Cli.optSubstitute <$> Cli.parseArgs args
         in foldr
              andThen
              Pass
              [ assertEqual (T.pack (unwords arguments)) (Right (Just expected)) (substituting arguments)
              | (flag, expected) <- [("--substitute", True), ("--no-substitute", False), ("--build-use-substitutes", False)],
                command <- ["build", "eval", "trust"],
                arguments <- [[flag, command, "--expr", "1"], [command, flag, "--expr", "1"], [command, "--expr", "1", flag]]
              ]
              `andThen` assertEqual "the later" (Right (Just True)) (substituting ["build", "--no-substitute", "--expr", "1", "--substitute"])
              `andThen` assertEqual "none" (Right Nothing) (substituting ["build", "--expr", "1"]),
      -- The flags upstream's legacy commands take for the limits on a
      -- builder's time, each followed by the seconds, which the command's
      -- settings then take.
      runTest "the commands that build take --timeout and --max-silent-time, before the command or after it, the later flag winning, and a value no setting takes is refused in upstream's words" $
        let limitsOf args = (\opts -> (Cli.optTimeout opts, Cli.optMaxSilentTime opts)) <$> Cli.parseArgs args
         in foldr
              andThen
              Pass
              [ assertEqual (T.pack (unwords arguments)) (Right expected) (limitsOf arguments)
              | (flag, expected) <- [("--timeout", (Just 2, Nothing)), ("--max-silent-time", (Nothing, Just 2))],
                command <- ["build", "eval", "instantiate", "develop"],
                arguments <- [[flag, "2", command, "--expr", "1"], [command, flag, "2", "--expr", "1"], [command, "--expr", "1", flag, "2"]]
              ]
              `andThen` assertEqual "both, and the later" (Right (Just 1024, Just 3)) (limitsOf ["build", "--timeout", "5", "--max-silent-time", "3", "--expr", "1", "--timeout", "1K"])
              `andThen` assertEqual "none" (Right (Nothing, Nothing)) (limitsOf ["build", "--expr", "1"])
              `andThen` assertEqual "a letter" (Left "error: invalid unit specifier 'C'") (limitsOf ["build", "--timeout", "abc", "--expr", "1"])
              `andThen` assertEqual "a minus" (Left "error: '-1' is not an integer") (limitsOf ["build", "--max-silent-time", "-1", "--expr", "1"])
              `andThen` assertEqual "past the setting" (Left "error: setting 'timeout' has invalid value '9223372036854775808'") (limitsOf ["--timeout", "9223372036854775808", "build", "--expr", "1"])
              `andThen` assertEqual "no value" (Left "--timeout requires a value") (limitsOf ["build", "--expr", "1", "--timeout"])
              `andThen` assertEqual "trust runs no builder" (Left "unknown trust flag: --timeout") (limitsOf ["trust", "--expr", "1", "--timeout", "2"]),
      runTest "keep-failed is a Boolean, off by default" $
        assertEqual "default" (Right False) (keepFailed [])
          `andThen` assertEqual "on" (Right True) (keepFailed ["keep-failed = yes"])
          `andThen` assertEqual "replaced" (Right False) (keepFailed ["keep-failed = true", "keep-failed = false"])
          `andThen` assertEqual "typo" (Left "Boolean setting 'keep-failed' has invalid value 'maybe'") (keepFailed ["keep-failed = maybe"]),
      runTest "auto-optimise-store is a Boolean, off by default" $
        assertEqual "default" (Right False) (autoOptimise [])
          `andThen` assertEqual "on" (Right True) (autoOptimise ["auto-optimise-store = true"])
          `andThen` assertEqual "replaced" (Right False) (autoOptimise ["auto-optimise-store = true", "auto-optimise-store = 0"])
          `andThen` assertEqual "typo" (Left "Boolean setting 'auto-optimise-store' has invalid value 'maybe'") (autoOptimise ["auto-optimise-store = maybe"]),
      runTest "always-allow-substitutes is a Boolean, off by default" $
        assertEqual "default" (Right False) (alwaysAllowSubstitutes [])
          `andThen` assertEqual "on" (Right True) (alwaysAllowSubstitutes ["always-allow-substitutes = true"])
          `andThen` assertEqual "replaced" (Right False) (alwaysAllowSubstitutes ["always-allow-substitutes = true", "always-allow-substitutes = no"])
          `andThen` assertEqual
            "typo"
            (Left "Boolean setting 'always-allow-substitutes' has invalid value 'ture'")
            (alwaysAllowSubstitutes ["always-allow-substitutes = ture"]),
      runTest "an unknown setting is ignored, not an error" $
        assertEqual "unknown" (Right ["https://a"]) (subs ["cores = 4\nsubstituters = https://a"]),
      runTest "blank and comment-only lines are skipped" $
        assertEqual "blanks" (Right ["https://a"]) (subs ["# a comment\n\nsubstituters = https://a\n"]),
      runTest "a line missing = is a syntax error quoting the line as truncated, untrimmed" $
        let expected = "nix.conf: syntax error in configuration line '   substituters https://a ' in '" <> T.pack (root </> "src" </> "1.conf") <> "'"
         in assertEqual "syntax" (Left expected) (resolveTexts ["   substituters https://a # comment"]),
      runTest "with no source, the default substituter and trusted key are the host's: upstream's on Linux and macOS, the Windows cache alone on Windows" $
        allFailures
          [ assertEqual "posix" (upstreamCache, upstreamKey) (let config = Config.defaultNixConfigFor PosixHost in (T.unwords (ncSubstituters config), T.unwords (ncTrustedPublicKeys config))),
            assertEqual "windows" (windowsCache, windowsKey) (let config = Config.defaultNixConfigFor WindowsHost in (T.unwords (ncSubstituters config), T.unwords (ncTrustedPublicKeys config))),
            assertEqual "no source" (Right Config.defaultNixConfig) (resolveTexts []),
            assertEqual "no source, as the settings" (Right (ncSubstituters Config.defaultNixConfig, ncTrustedPublicKeys Config.defaultNixConfig)) ((,) <$> subs [] <*> keys [])
          ],
      runTest "an assignment with no value clears the default substituters and trusted keys, under any of their names" $
        allFailures
          [ assertEqual (T.pack (show host) <> " " <> TE.decodeUtf8 name) (Right []) (field <$> resolvedOn host [(name, "")])
          | (host, _, _) <- hostDefaults,
            (name, field) <- [("substituters", ncSubstituters), ("binary-caches", ncSubstituters), ("trusted-public-keys", ncTrustedPublicKeys), ("binary-cache-public-keys", ncTrustedPublicKeys)]
          ]
          `andThen` assertEqual "from a file" (Right ([], [])) ((,) <$> subs ["substituters ="] <*> keys ["trusted-public-keys ="])
          `andThen` assertEqual "an earlier source's extra- is cleared" (Right []) (subs ["extra-substituters = https://a", "substituters ="])
          `andThen` assertEqual "a later source's extra- adds to nothing" (Right ["https://a"]) (subs ["substituters =", "extra-substituters = https://a"]),
      runTest "extra- adds to the default substituters and trusted keys, after them, under any of their names" $
        allFailures
          ( concat
              [ [ assertEqual (T.pack (show host) <> " substituters") (Right [cache, "https://a", "https://b"]) (ncSubstituters <$> resolvedOn host [("extra-substituters", "https://a"), ("extra-binary-caches", "https://b")]),
                  assertEqual (T.pack (show host) <> " keys") (Right [key, "k1", "k2"]) (ncTrustedPublicKeys <$> resolvedOn host [("extra-trusted-public-keys", "k1"), ("extra-binary-cache-public-keys", "k2")]),
                  assertEqual (T.pack (show host) <> " nothing added") (Right ([cache], [key])) ((\config -> (ncSubstituters config, ncTrustedPublicKeys config)) <$> resolvedOn host [("extra-substituters", ""), ("extra-trusted-public-keys", "")])
                ]
              | (host, cache, key) <- hostDefaults
              ]
          )
          `andThen` assertEqual "from a file" (Right (ncSubstituters Config.defaultNixConfig ++ ["https://a"], ncTrustedPublicKeys Config.defaultNixConfig ++ ["k1"])) ((,) <$> subs ["extra-substituters = https://a"] <*> keys ["extra-trusted-public-keys = k1"])
          `andThen` assertEqual "across sources" (Right (ncSubstituters Config.defaultNixConfig ++ ["https://a", "https://b"])) (subs ["extra-substituters = https://a", "extra-substituters = https://b"]),
      runTest "a plain assignment replaces the default, and extra- adds to what it set, or is replaced by a plain one after it" $
        allFailures
          ( concat
              [ [ assertEqual (T.pack (show host) <> " replaced") (Right ["https://a"]) (ncSubstituters <$> resolvedOn host [("substituters", "https://a")]),
                  assertEqual (T.pack (show host) <> " replaced, then extended") (Right ["https://a", "https://b"]) (ncSubstituters <$> resolvedOn host [("substituters", "https://a"), ("extra-substituters", "https://b")]),
                  assertEqual (T.pack (show host) <> " extended, then replaced") (Right ["https://b"]) (ncSubstituters <$> resolvedOn host [("extra-substituters", "https://a"), ("substituters", "https://b")]),
                  assertEqual (T.pack (show host) <> " keys replaced") (Right ["k1"]) (ncTrustedPublicKeys <$> resolvedOn host [("trusted-public-keys", "k1")])
                ]
              | (host, _, _) <- hostDefaults
              ]
          ),
      -- Tokens, as upstream's tokenizeString splits them: on space, tab,
      -- CR and LF only, which nix config show 2.33.2 agrees with.
      runTest "a value splits on space, tab and CR, and not on other spaces" $
        assertEqual
          "separators"
          (Right ["https://a\xA0https://b\vhttps://c\fhttps://d", "https://e", "https://f", "https://g"])
          (uris ["allowed-uris = https://a\xC2\xA0https://b\vhttps://c\fhttps://d https://e\rhttps://f\thttps://g"]),
      runTest "a CRLF line ends where its LF does" $
        assertEqual "crlf" (Right ["https://a"]) (subs ["substituters = https://a\r\n"]),
      runTest "a UTF-8 byte order mark at the start of a source is no part of its first line on Windows, and is of it elsewhere, as upstream has it" $
        let marked text = "\xEF\xBB\xBF" <> text
            parsed host = Config.parseConfigLines host (asciiPath "nix.conf")
            setting name = Config.LineAssignment (Config.ConfigAssignment name "a")
         in assertEqual "windows" (Right [setting "store"]) (parsed WindowsHost (marked "store = a\n"))
              `andThen` assertEqual "windows, a comment" (Right [setting "store"]) (parsed WindowsHost (marked "# a comment\nstore = a\n"))
              `andThen` assertEqual "windows, a later line" (Right [setting (marked "store")]) (parsed WindowsHost ("\n" <> marked "store = a\n"))
              `andThen` assertEqual "elsewhere" (Right [setting (marked "store")]) (parsed PosixHost (marked "store = a\n"))
              `andThen` assertEqual
                "a file"
                (Right (if currentHost == WindowsHost then ["https://a"] else ncSubstituters Config.defaultNixConfig))
                (subs [marked "substituters = https://a\n"]),
      runTest "a Boolean value ending in a no-break space is upstream's invalid-value error" $
        assertEqual "nbsp-bool" (Left "Boolean setting 'pure-eval' has invalid value 'true\xA0'") (ncPureEval <$> resolveTexts ["pure-eval = true\xC2\xA0"]),
      -- Bytes with no UTF-8 reading in a setting.
      runTest "a comment and an unknown setting holding a byte with no UTF-8 reading are never decoded" $
        assertEqual "bytes-ignored" (Right ["https://a"]) (substitutersOf Map.empty [] (Just ("max-jobs = " <> latin1 <> "\nsubstituters = https://a # " <> latin1))),
      runTest "a list setting holding a byte with no UTF-8 reading is refused under its own name" $
        let expected = "setting 'substituters' has invalid value 'https://caf\xFFFD.example': not valid UTF-8"
         in assertEqual "list-bytes" (Left expected) (substitutersOf Map.empty [] (Just ("extra-binary-caches = https://" <> latin1 <> ".example"))),
      runTest "the daemon's lists of users keep a byte with no UTF-8 reading, and extra- adds to them" $
        assertEqual
          "users"
          (Right ["root", "caf\xE9", "@wheel"])
          (Config.ncTrustedUsers <$> Config.resolveConfig [Config.ConfigAssignment "trusted-users" "root caf\xE9", Config.ConfigAssignment "extra-trusted-users" "@wheel"]),
      runTest "trusted-users defaults to root, and on Windows, which has no root, to the machine's administrators by their SID" $
        assertEqual
          "trusted-users"
          (Right (if SI.os == "mingw32" then ["@S-1-5-32-544"] else ["root"]))
          (Config.ncTrustedUsers <$> Config.resolveConfig []),
      runTest "a Boolean or integer setting holding such a byte is upstream's invalid-value error" $
        assertEqual
          "scalar-bytes"
          (Left "Boolean setting 'pure-eval' has invalid value 'true\xFFFD'", Left "setting 'max-call-depth' has invalid value '5\xFFFD'")
          (ncPureEval <$> resolveTexts ["pure-eval = true\xE9"], depthOf "5\xE9"),
      -- max-call-depth: a scalar under upstream's unsigned-integer grammar.
      runTest "max-call-depth defaults to upstream's 10000" $
        assertEqual "depth-default" (Right 10000) (depth []),
      runTest "max-call-depth parses a decimal" $
        assertEqual "depth-decimal" (Right 5) (depthOf "5"),
      runTest "a higher source replaces max-call-depth" $
        assertEqual "depth-replace" (Right 7) (depth ["max-call-depth = 5", "max-call-depth = 7"]),
      runTest "max-call-depth takes a binary unit suffix in either case" $
        assertEqual "depth-unit" (Right [10240, 5120, 1048576]) (traverse depthOf ["10K", "5k", "1M"]),
      runTest "max-call-depth takes a leading plus and leading zeros" $
        assertEqual "depth-plus" (Right [5, 7]) (traverse depthOf ["+5", "007"]),
      runTest "max-call-depth accepts the top of unsigned int" $
        assertEqual "depth-top" (Right 4294967295) (depthOf "4294967295"),
      runTest "an invalid max-call-depth is refused with upstream's words" $
        assertEqual "depth-invalid" (Left "setting 'max-call-depth' has invalid value 'abc'") (depthOf "abc"),
      runTest "max-call-depth refuses a sign, a fraction, hex, an unknown unit, an empty value and a second token" $
        assertEqual "depth-refused" (True, 6) (all refused rejects, length rejects),
      runTest "max-call-depth refuses a value past unsigned int, a unit product included" $
        assertEqual "depth-range" True (refused "4294967296" && refused "5G"),
      runTest "extra-max-call-depth is an unknown name, not an append" $
        assertEqual "depth-extra" (Right 10000) (depth ["extra-max-call-depth = 5"]),
      -- cores: a scalar under the same grammar, unset until a source sets
      -- it, since its default is the machine's.
      runTest "cores is unset when no source sets it" $
        assertEqual "cores-unset" (Right Nothing) (cores []),
      runTest "cores and its alias build-cores set it, 0 included" $
        assertEqual "cores-set" (Right [Just 4, Just 6, Just 0, Just 2048]) (traverse (cores . pure) ["cores = 4", "build-cores = 6", "cores = 0", "cores = 2K"]),
      runTest "a higher source replaces cores, whichever name each uses" $
        assertEqual "cores-replace" (Right (Just 2)) (cores ["cores = 8", "build-cores = 2"]),
      runTest "an invalid cores is refused in upstream's words, which name the setting and not the alias" $
        assertEqual
          "cores-invalid"
          (Left "setting 'cores' has invalid value 'all'", Left "setting 'cores' has invalid value '-1'")
          (cores ["cores = all"], cores ["build-cores = -1"]),
      runTest "extra-cores and extra-build-cores are unknown names, not appends" $
        assertEqual "cores-extra" (Right Nothing) (cores ["extra-cores = 4", "extra-build-cores = 4"]),
      runTest "the paths substituted at once are upstream's 16 until a source sets them by either name, 0 included, and a count that does not read is refused under the setting's name" $
        assertEqual
          "jobs-set"
          (Right [16, 3, 1, 0, 2])
          (traverse substitutionJobs [[], ["substitution-max-jobs = 3"], ["max-substitution-jobs = 1"], ["max-substitution-jobs = 0"], ["max-substitution-jobs = 9", "substitution-max-jobs = 2"]])
          `andThen` assertEqual "jobs-invalid" (Left "setting 'max-substitution-jobs' has invalid value 'many'") (substitutionJobs ["substitution-max-jobs = many"]),
      -- filetransfer-retry-attempts: a scalar under the same grammar, whose
      -- older name download-attempts is its alias.
      runTest "the download attempts are upstream's 5 until a source sets them by either name, 0 included" $
        assertEqual
          "attempts-set"
          (Right [5, 3, 1, 0, 2])
          (traverse attempts [[], ["download-attempts = 3"], ["filetransfer-retry-attempts = 1"], ["download-attempts = 0"], ["filetransfer-retry-attempts = 9", "download-attempts = 2"]]),
      runTest "the lines of a failed build's log its report shows are upstream's 25 until a source sets them, 0 included" $
        assertEqual
          "lines-set"
          (Right [25, 3, 0, 2])
          (traverse logLines [[], ["log-lines = 3"], ["log-lines = 0"], ["log-lines = 9", "log-lines = 2"]]),
      -- Upstream holds the count in a size_t, read as an integer with a
      -- binary unit letter, up to 2^64 - 1.
      runTest "log-lines is a count of up to 2^64 - 1, as upstream reads one, with a binary unit letter" $
        assertEqual
          "lines-sizes"
          (Right [1024, 5368709120, 18446744073709551615])
          (traverse logLines [["log-lines = 1K"], ["log-lines = 5G"], ["log-lines = 18446744073709551615"]])
          `andThen` assertEqual "lines-past-size" (Left "setting 'log-lines' has invalid value '18446744073709551616'") (logLines ["log-lines = 18446744073709551616"])
          `andThen` assertEqual "lines-past-size-with-unit" (Left "setting 'log-lines' has invalid value '17179869184G'") (logLines ["log-lines = 17179869184G"]),
      runTest "an invalid log-lines is refused in upstream's words" $
        assertEqual "lines-invalid" (Left "setting 'log-lines' has invalid value 'many'") (logLines ["log-lines = many"]),
      -- Upstream holds both in an unsigned long, as wide as the system's:
      -- 64 bits on Linux and macOS, 32 on Windows.
      runTest "connect-timeout and stalled-download-timeout are upstream's 15 and 300 until a source sets them, 0 and the largest unsigned long included" $
        let largest = show (maxBound :: CULong)
            past = show (toInteger (maxBound :: CULong) + 1)
         in assertEqual
              "waits-set"
              (Right [(15, 300), (2, 300), (15, 0), (0, 4096), (maxBound, maxBound)])
              (traverse waits [[], ["connect-timeout = 2"], ["stalled-download-timeout = 0"], ["connect-timeout = 0", "stalled-download-timeout = 4K"], ["connect-timeout = " <> BS8.pack largest, "stalled-download-timeout = " <> BS8.pack largest]])
              `andThen` assertEqual "connect-past" (Left ("setting 'connect-timeout' has invalid value '" <> T.pack past <> "'")) (waits ["connect-timeout = " <> BS8.pack past])
              `andThen` assertEqual "stalled-invalid" (Left "setting 'stalled-download-timeout' has invalid value '-1'") (waits ["stalled-download-timeout = -1"])
              `andThen` assertEqual "extra-unknown" (Right (15, 300)) (waits ["extra-connect-timeout = 4"]),
      runTest "an invalid download-attempts is refused in upstream's words, which name the setting and not the alias" $
        assertEqual "attempts-invalid" (Left "setting 'filetransfer-retry-attempts' has invalid value 'many'") (attempts ["download-attempts = many"]),
      -- tarball-ttl: an unsigned scalar of the same grammar, upstream's
      -- hour until a source sets it.
      runTest "the tarball ttl is upstream's 3600 until a source sets it, 0 and the largest count included" $
        assertEqual
          "ttl-set"
          (Right [3600, 60, 0, 2, 4294967295])
          (traverse tarballTtl [[], ["tarball-ttl = 60"], ["tarball-ttl = 0"], ["tarball-ttl = 9", "tarball-ttl = 2"], ["tarball-ttl = 4294967295"]]),
      runTest "an invalid tarball-ttl is refused in upstream's words" $
        assertEqual
          "ttl-invalid"
          (Left "setting 'tarball-ttl' has invalid value 'soon'", Left "setting 'tarball-ttl' has invalid value '4294967296'", Left "setting 'tarball-ttl' has invalid value '-1'")
          (tarballTtl ["tarball-ttl = soon"], tarballTtl ["tarball-ttl = 4294967296"], tarballTtl ["tarball-ttl = -1"]),
      -- timeout and max-silent-time: seconds, which upstream holds in a
      -- signed time_t, of the same grammar with a sign.
      runTest "timeout and max-silent-time are seconds, 0 until a source sets them, which build-timeout and build-max-silent-time alias, with a sign and a unit letter" $
        assertEqual "defaults" (Right (0, 0)) (limits [])
          `andThen` assertEqual "set" (Right (5, 7)) (limits ["timeout = 5", "max-silent-time = 7"])
          `andThen` assertEqual "aliases" (Right (3, 4)) (limits ["build-timeout = 3", "build-max-silent-time = 4"])
          `andThen` assertEqual "replaced" (Right (2, 0)) (limits ["timeout = 9", "build-timeout = 2"])
          `andThen` assertEqual "signs" (Right (-1, 2)) (limits ["timeout = -1", "max-silent-time = +2"])
          `andThen` assertEqual "units" (Right (1024, -2097152)) (limits ["timeout = 1K", "max-silent-time = -2m"])
          `andThen` assertEqual "the widest" (Right (9223372036854775807, -9223372036854775808)) (limits ["timeout = 9223372036854775807", "max-silent-time = -9223372036854775808"]),
      runTest "a timeout or max-silent-time that is no number of seconds is refused in upstream's words, which name the setting, and extra- names neither" $
        assertEqual "a word" (Left "setting 'timeout' has invalid value 'soon'") (limits ["timeout = soon"])
          `andThen` assertEqual "past 64 bits" (Left "setting 'timeout' has invalid value '9223372036854775808'") (limits ["timeout = 9223372036854775808"])
          `andThen` assertEqual "a unit past 64 bits" (Left "setting 'max-silent-time' has invalid value '-8589934593G'") (limits ["max-silent-time = -8589934593G"])
          `andThen` assertEqual "through an alias" (Left "setting 'max-silent-time' has invalid value '1.5'") (limits ["build-max-silent-time = 1.5"])
          `andThen` assertEqual "two signs" (Left "setting 'timeout' has invalid value '--1'") (limits ["timeout = --1"])
          `andThen` assertEqual "extra-" (Right (0, 0)) (limits ["extra-timeout = 5", "extra-max-silent-time = 5"]),
      -- A flag of upstream's legacy commands takes an unsigned number
      -- with a unit letter, then sets the setting to it, which takes it as
      -- a number of seconds.
      runTest "--timeout and --max-silent-time take an unsigned number of 64 bits with a unit letter, refused in upstream's words, which the setting then takes" $
        assertEqual "a number" (Right 2) (Config.parseSecondsFlag "timeout" "2")
          `andThen` assertEqual "a plus and a unit" (Right 3072) (Config.parseSecondsFlag "timeout" "+3k")
          `andThen` assertEqual "another letter" (Left "invalid unit specifier 'C'") (Config.parseSecondsFlag "timeout" "abc")
          `andThen` assertEqual "no number" (Left "'x1' is not an integer") (Config.parseSecondsFlag "timeout" "x1")
          `andThen` assertEqual "a unit alone" (Left "'' is not an integer") (Config.parseSecondsFlag "timeout" "K")
          `andThen` assertEqual "a minus" (Left "'-1' is not an integer") (Config.parseSecondsFlag "max-silent-time" "-1")
          `andThen` assertEqual "past 64 bits" (Left "'18446744073709551616' is not an integer") (Config.parseSecondsFlag "timeout" "18446744073709551616")
          `andThen` assertEqual "past the setting" (Left "setting 'max-silent-time' has invalid value '9223372036854775808'") (Config.parseSecondsFlag "max-silent-time" "9223372036854775808")
          `andThen` assertEqual "a product past the setting" (Left "setting 'timeout' has invalid value '9223372036854775808'") (Config.parseSecondsFlag "timeout" "8589934592G"),
      runTest "tarball-ttl is a setting the client keeps, so no daemon is sent it" $
        assertEqual "ttl-kept" Map.empty (Config.storeSettingOverrides (Config.AssignedSettings (Set.fromList ["tarball-ttl"])) Config.defaultNixConfig {ncTarballTtl = 7}),
      -- Includes.
      runTest "an include is spliced in at its line, resolved against the including file's directory" $
        let files =
              fileMap
                [ (systemConf, "substituters = https://a\ninclude site.conf\nextra-substituters = https://c"),
                  (etcNix </> "site.conf", "extra-substituters = https://b")
                ]
         in assertEqual "inline" (Right ["https://a", "https://b", "https://c"]) (substitutersOf files [asciiPath systemConf] Nothing),
      runTest "a nested include resolves against the nested file, with .. collapsed" $
        let files =
              fileMap
                [ (systemConf, "include sub/one.conf"),
                  (etcNix </> "sub" </> "one.conf", "include ../two.conf"),
                  (etcNix </> "two.conf", "substituters = https://two")
                ]
         in assertEqual "nested" (Right ["https://two"]) (substitutersOf files [asciiPath systemConf] Nothing),
      runTest "!include of a file that cannot be read is skipped" $
        let files = fileMap [(systemConf, "substituters = https://a\n!include missing.conf\nextra-substituters = https://b")]
         in assertEqual "optional" (Right ["https://a", "https://b"]) (substitutersOf files [asciiPath systemConf] Nothing),
      runTest "include of a missing file is an error in upstream's words, naming both files" $
        let files = fileMap [(systemConf, "include missing.conf")]
            expected = "nix.conf: file '" <> T.pack (etcNix </> "missing.conf") <> "' included from '" <> T.pack systemConf <> "' not found"
         in assertEqual "required" (Left expected) (substitutersOf files [asciiPath systemConf] Nothing),
      -- A file that exists but will not open: upstream drops it, here a
      -- required include of it is an error in its own words.
      runTest "include of a file that exists but cannot be read is an error, not a silent drop" $
        let locked = etcNix </> "locked.conf"
            readLocked path = Identity (if path == asciiPath locked then Left Config.ConfigFileUnreadable else Right "include locked.conf")
            expected = "nix.conf: file '" <> T.pack locked <> "' included from '" <> T.pack systemConf <> "' cannot be read"
         in assertEqual "unreadable" (Left expected) (ncSubstituters <$> runIdentity (Config.loadConfig readLocked [asciiPath systemConf] Nothing)),
      runTest "!include of a file that exists but cannot be read is skipped" $
        let locked = etcNix </> "locked.conf"
            readLocked path = Identity (if path == asciiPath locked then Left Config.ConfigFileUnreadable else Right "!include locked.conf\nsubstituters = https://a")
         in assertEqual "unreadable-optional" (Right ["https://a"]) (ncSubstituters <$> runIdentity (Config.loadConfig readLocked [asciiPath systemConf] Nothing)),
      runTest "an include cycle is refused rather than followed" $
        let files = fileMap [(systemConf, "include site.conf"), (etcNix </> "site.conf", "include nix.conf")]
         in assertLeft "cycle" (substitutersOf files [asciiPath systemConf] Nothing),
      runTest "an include with no path or two paths is a syntax error" $
        assertEqual "arity" [True, True, True] (map (either (const True) (const False) . resolveTexts . pure) ["include", "include a b", "!include"]),
      runTest "a relative include from NIX_CONFIG is refused as not absolute" $
        let expected = "nix.conf: not an absolute path: '" <> T.pack ("." </> "rel.conf") <> "'"
         in assertEqual "env-relative" (Left expected) (substitutersOf Map.empty [] (Just "include rel.conf")),
      runTest "an absolute include from NIX_CONFIG is expanded" $
        let files = fileMap [(etcNix </> "x.conf", "substituters = https://x")]
         in assertEqual "env-absolute" (Right ["https://x"]) (substitutersOf files [] (Just ("include " <> BS8.pack (etcNix </> "x.conf")))),
      -- An include target is bytes from the line to the open: the
      -- file its bytes name is read, never the one a lossy decode names.
      runTest "an include target with no UTF-8 reading opens the file its bytes name" $
        let target = latin1 <> ".conf"
            including = fileMap [(systemConf, "include " <> target)]
            decoy = maybe including (\name -> Map.insert (asciiPath etcNix OP.</> name) "substituters = https://replacement" including) (hostPathFromBytes (replaced <> ".conf"))
         in case hostPathFromBytes target of
              Just name ->
                let files = Map.insert (asciiPath etcNix OP.</> name) "substituters = https://latin1" decoy
                 in assertEqual "include-bytes" (Right ["https://latin1"]) (substitutersOf files [asciiPath systemConf] Nothing)
              Nothing ->
                let expected = "nix.conf: file 'caf\xFFFD.conf' included from '" <> T.pack systemConf <> "' is not valid UTF-8, so it names no Windows file"
                 in assertEqual "include-bytes-windows" (Left expected) (substitutersOf decoy [asciiPath systemConf] Nothing),
      runTest "!include of a target with no UTF-8 reading that names nothing goes on without it" $
        let files = fileMap [(systemConf, "!include " <> latin1 <> ".conf\nsubstituters = https://a")]
         in assertEqual "optional-bytes" (Right ["https://a"]) (substitutersOf files [asciiPath systemConf] Nothing),
      -- The directories a cascade names keep their bytes too, so the
      -- system file under such a NIX_CONF_DIR, and an include beside a
      -- file under such a config home, are the files those bytes name.
      runTest "NIX_CONF_DIR holding a byte with no UTF-8 reading names the system file by its bytes" $
        let confDir = BS8.pack (etcNix ++ "-") <> latin1
            located = cascade {Config.clConfDir = Just confDir, Config.clUserConfFiles = Just ""}
         in case hostPathFromBytes confDir of
              Just dir ->
                let files = Map.fromList [(dir OP.</> nixConfName, "include site.conf"), (dir OP.</> asciiPath "site.conf", "substituters = https://conf-dir")]
                 in assertEqual "conf-dir-bytes" (Right (Just (dir OP.</> nixConfName)), Right ["https://conf-dir"]) (firstPathOf located, substitutersAt files located Nothing)
              Nothing -> assertLeft "conf-dir-bytes-windows" (firstPathOf located),
      runTest "an include beside a user file under a config home holding such a byte resolves beneath it" $
        case hostPathFromBytes (BS8.pack (configHome ++ "-") <> latin1) of
          Just home ->
            let located = cascade {Config.clSystemConfDir = Nothing, Config.clConfigHome = home, Config.clConfigDirs = []}
                userDir = home OP.</> asciiPath "nix"
                files = Map.fromList [(userDir OP.</> nixConfName, "include more.conf"), (userDir OP.</> asciiPath "more.conf", "substituters = https://home-bytes")]
             in assertEqual "home-bytes" (Right ["https://home-bytes"]) (substitutersAt files located Nothing)
          Nothing -> assertEqual "home-bytes-windows" "mingw32" SI.os,
      -- The cascade: which files, in which order, and who wins.
      runTest "the cascade is the system file, XDG_CONFIG_DIRS back to front, then the config home" $
        assertEqual "order" (Right (map asciiPath [systemConf, xdgConf etcXdgLocal, xdgConf etcXdg, xdgConf configHome])) (Config.configFilePaths cascade),
      runTest "the system file is the first the cascade names, where there is one, and NIX_CONF_DIR moves it" $
        assertEqual "system-file" (Right (Just (asciiPath systemConf))) (Config.systemConfigFile cascade)
          `andThen` assertEqual "moved" (Right (Just (asciiPath (etcXdg </> "nix.conf")))) (Config.systemConfigFile cascade {Config.clConfDir = Just (BS8.pack etcXdg)})
          `andThen` assertEqual "none" (Right Nothing) (Config.systemConfigFile cascade {Config.clSystemConfDir = Nothing})
          `andThen` assertEqual "relative" (Left "nix.conf: not an absolute path: 'rel'") (Config.systemConfigFile cascade {Config.clConfDir = Just "rel"}),
      runTest "the system file and each file it includes are read once, through the checked readers, the system file's for the first and the included files' for the rest, in the order their lines come, and the settings come from those reads alone" $
        let zConf = asciiPath (etcNix </> "z.conf")
            aConf = asciiPath (etcNix </> "a.conf")
            system = asciiPath systemConf
            files = fileMap [(systemConf, "include z.conf\ninclude a.conf"), (etcNix </> "z.conf", "substituters = https://z"), (etcNix </> "a.conf", "include z.conf\nextra-substituters = https://a")]
            check :: ConfigPlace -> OP.OsPath -> State [(ConfigPlace, OP.OsPath)] Config.CheckedFile
            check place path = do
              modify' (<> [(place, path)])
              pure (maybe (Config.CheckedUnread Config.ConfigFileMissing) Config.CheckedBytes (Map.lookup path files))
            readers = Config.CheckedReaders {Config.readSystemFile = check SystemConfigFile, Config.readIncludedFile = check IncludedConfigFile}
            (checked, readCalls) = runState (Config.checkedSystemSources readers system) []
            applied = runIdentity (Config.loadConfig (\path -> Identity (fromMaybe (Left Config.ConfigFileMissing) (Map.lookup path (Config.checkedFiles checked)))) [system] Nothing)
         in assertEqual "each is read once, the system file first, an include where its line is" [(SystemConfigFile, system), (IncludedConfigFile, zConf), (IncludedConfigFile, aConf)] readCalls
              `andThen` assertEqual "what each gave" (Map.keys files) (Map.keys (Config.checkedFiles checked))
              `andThen` assertEqual "none was refused" [] (Config.checkedRefusals checked)
              `andThen` assertEqual "the settings are those of the bytes that were read" (Right ["https://z", "https://a"]) (ncSubstituters <$> applied),
      runTest "a file the checked readers refuse is read as unreadable and is never followed, so its bytes are not in what the settings come from, and every refusal is given in the order the files were read" $
        let zConf = asciiPath (etcNix </> "z.conf")
            aConf = asciiPath (etcNix </> "a.conf")
            system = asciiPath systemConf
            files = fileMap [(systemConf, "!include z.conf\ninclude a.conf"), (etcNix </> "z.conf", "substituters = https://z"), (etcNix </> "a.conf", "extra-substituters = https://a")]
            refusalAt path = Map.lookup path (Map.fromList [(zConf, "z.conf is refused"), (aConf, "a.conf is refused")])
            check :: ConfigPlace -> OP.OsPath -> State [(ConfigPlace, OP.OsPath)] Config.CheckedFile
            check place path = do
              modify' (<> [(place, path)])
              pure (maybe (maybe (Config.CheckedUnread Config.ConfigFileMissing) Config.CheckedBytes (Map.lookup path files)) Config.CheckedRefused (refusalAt path))
            readers = Config.CheckedReaders {Config.readSystemFile = check SystemConfigFile, Config.readIncludedFile = check IncludedConfigFile}
            (checked, readCalls) = runState (Config.checkedSystemSources readers system) []
            held = Map.lookup zConf (Config.checkedFiles checked)
         in assertEqual "an optional include that was refused does not stop the lines after it" [(SystemConfigFile, system), (IncludedConfigFile, zConf), (IncludedConfigFile, aConf)] readCalls
              `andThen` assertEqual "a refused file holds no bytes" (Just (Left Config.ConfigFileUnreadable)) held
              `andThen` assertEqual "the refusals, in the order the files were read" ["z.conf is refused", "a.conf is refused"] (Config.checkedRefusals checked),
      runTest "each source reads the files it includes through its own reader, so a file the checked reads do not hold is an error for the system source, and the other sources read plainly" $
        let system = asciiPath systemConf
            userConf = asciiPath (xdgConf configHome)
            held = fileMap [(systemConf, "substituters = https://system\ninclude held.conf"), (etcNix </> "held.conf", "extra-substituters = https://held")]
            plain = fileMap [(xdgConf configHome, "include more.conf"), (configHome </> "nix" </> "more.conf", "extra-substituters = https://more")]
            readerFor checkedFiles name path
              | name == system = maybe (Left (T.pack "not checked")) (Right . Right) (Map.lookup path checkedFiles)
              | otherwise = Right (maybe (Left Config.ConfigFileMissing) Right (Map.lookup path plain))
            loaded checkedFiles = (\(_, result) -> ncSubstituters . fst <$> result) <$> Config.loadConfigAssignedWith (readerFor checkedFiles) [system, userConf] Nothing
         in assertEqual "what the checked reads hold is read, and the other source reads plainly" (Right (Right ["https://system", "https://held", "https://more"])) (loaded held)
              `andThen` assertEqual "an include the checked reads do not hold is no plain read" (Left "not checked") (loaded (Map.delete (asciiPath (etcNix </> "held.conf")) held)),
      runTest "the config home beats XDG_CONFIG_DIRS beats the system file" $
        assertEqual "home-wins" (Right ["https://home"]) (substitutersAt cascadeFiles cascade Nothing),
      runTest "the first XDG_CONFIG_DIRS entry beats the later ones" $
        assertEqual "xdg-first" (Right ["https://xdg"]) (substitutersAt (Map.delete (asciiPath (xdgConf configHome)) cascadeFiles) cascade Nothing),
      runTest "a listed file that cannot be read is absent, not an error" $
        assertEqual "absent" (Right ["https://system"]) (substitutersAt (Map.filterWithKey (\path _ -> path == asciiPath systemConf) cascadeFiles) cascade Nothing),
      runTest "extra- in a stronger file widens what a weaker file set" $
        let files = fileMap [(systemConf, "trusted-public-keys = k1"), (xdgConf configHome, "extra-trusted-public-keys = k2")]
         in assertEqual "widen-across-files" (Right ["k1", "k2"]) (fmap ncTrustedPublicKeys (Config.configFilePaths cascade >>= \paths -> resolveWith files paths Nothing)),
      runTest "NIX_CONFIG beats every file" $
        assertEqual "env-wins" (Right ["https://env"]) (substitutersAt cascadeFiles cascade (Just "substituters = https://env")),
      runTest "NIX_USER_CONF_FILES replaces the XDG files, first listed strongest" $
        let listed = cascade {Config.clUserConfFiles = Just (listVar [etcNix </> "a.conf", etcNix </> "b.conf"])}
         in assertEqual "listed" (Right (map asciiPath [systemConf, etcNix </> "b.conf", etcNix </> "a.conf"])) (Config.configFilePaths listed),
      runTest "NIX_CONFIG_HOME holds the config home's nix.conf itself, ahead of XDG_CONFIG_DIRS" $
        assertEqual
          "nix-config-home"
          (Right (map asciiPath [systemConf, xdgConf etcXdgLocal, xdgConf etcXdg, nixConfigHome </> "nix.conf"]))
          (Config.configFilePaths cascade {Config.clNixConfigHome = Just (BS8.pack nixConfigHome)}),
      runTest "NIX_CONFIG_HOME's nix.conf beats XDG_CONFIG_DIRS, and the XDG config home's is not read" $
        let files = Map.insert (asciiPath (nixConfigHome </> "nix.conf")) "substituters = https://nix-config-home" cascadeFiles
         in assertEqual "nix-config-home-wins" (Right ["https://nix-config-home"]) (substitutersAt files cascade {Config.clNixConfigHome = Just (BS8.pack nixConfigHome)} Nothing),
      runTest "an empty NIX_CONFIG_HOME is set, and names nix.conf in the working directory" $
        assertEqual
          "nix-config-home-empty"
          (Right (map asciiPath [systemConf, xdgConf etcXdgLocal, xdgConf etcXdg, "nix.conf"]))
          (Config.configFilePaths cascade {Config.clNixConfigHome = Just ""}),
      runTest "NIX_USER_CONF_FILES replaces NIX_CONFIG_HOME's file with the rest" $
        let listed = cascade {Config.clUserConfFiles = Just (listVar [etcNix </> "a.conf"]), Config.clNixConfigHome = Just (BS8.pack nixConfigHome)}
         in assertEqual "listed-over-home" (Right (map asciiPath [systemConf, etcNix </> "a.conf"])) (Config.configFilePaths listed),
      runTest "an empty NIX_USER_CONF_FILES names no user files" $
        assertEqual "none" (Right [asciiPath systemConf]) (Config.configFilePaths cascade {Config.clUserConfFiles = Just ""}),
      runTest "empty NIX_USER_CONF_FILES entries are dropped" $
        assertEqual "empties" (Right (map asciiPath [systemConf, etcNix </> "a.conf"])) (Config.configFilePaths cascade {Config.clUserConfFiles = Just (listVar ["", etcNix </> "a.conf", ""])}),
      runTest "NIX_CONF_DIR moves the system file" $
        assertEqual "conf-dir" (Right (Just (asciiPath (etcXdg </> "nix.conf")))) (firstPathOf cascade {Config.clConfDir = Just (BS8.pack etcXdg)}),
      runTest "an empty NIX_CONF_DIR is unset" $
        assertEqual "conf-dir-empty" (Right (Just (asciiPath systemConf))) (firstPathOf cascade {Config.clConfDir = Just ""}),
      runTest "a relative NIX_CONF_DIR is refused with upstream's complaint" $
        assertEqual "conf-dir-relative" (Left "nix.conf: not an absolute path: 'rel'") (firstPathOf cascade {Config.clConfDir = Just "rel"}),
      runTest "dot and dot-dot in NIX_CONF_DIR collapse, so the system file is named canonically" $
        assertEqual "conf-dir-canonical" (Right (Just (asciiPath systemConf))) (firstPathOf cascade {Config.clConfDir = Just (BS8.pack (root </> "etc" </> "x" </> ".." </> "." </> "nix"))}),
      -- A UNC directory keeps its server on Windows, where System.FilePath
      -- and std::filesystem both read it as the drive; a doubled POSIX
      -- root is one root, as upstream's canonPath folds it.
      runTest "a UNC NIX_CONF_DIR keeps its root, and its include resolves beneath it" $
        let (dir, expected) =
              if SI.os == "mingw32"
                then ("\\\\server\\share", "\\\\server\\share\\nix.conf")
                else ("//server/share", "/server/share/nix.conf")
            uncConf = takeDirectory expected </> "site.conf"
            files = fileMap [(expected, "include site.conf"), (uncConf, "substituters = https://unc")]
            unc = cascade {Config.clConfDir = Just (BS8.pack dir), Config.clUserConfFiles = Just ""}
         in assertEqual "unc" (Right (Just (asciiPath expected)), Right ["https://unc"]) (firstPathOf unc, substitutersAt files unc Nothing),
      runTest "a platform with no machine-wide directory has no system file" $
        assertEqual "no-system-dir" (Right (map asciiPath [xdgConf etcXdgLocal, xdgConf etcXdg, xdgConf configHome])) (Config.configFilePaths cascade {Config.clSystemConfDir = Nothing}),
      runTest "NIX_CONF_DIR names a system file even where the platform has no directory for one" $
        assertEqual "conf-dir-no-default" (Right (Just (asciiPath (etcXdg </> "nix.conf")))) (firstPathOf cascade {Config.clSystemConfDir = Nothing, Config.clConfDir = Just (BS8.pack etcXdg)}),
      runTest "the flake registries are registry.json beside the config home's nix.conf and the system's, NIX_USER_CONF_FILES moving neither" $
        let registry dir = asciiPath (dir </> "registry.json")
         in assertEqual
              "registries"
              [ Right (registry (configHome </> "nix"), Just (registry etcNix)),
                Right (registry nixConfigHome, Just (registry etcXdg)),
                Right (registry (configHome </> "nix"), Just (registry etcNix)),
                Right (registry (configHome </> "nix"), Nothing)
              ]
              [ Config.flakeRegistryPaths cascade,
                Config.flakeRegistryPaths cascade {Config.clNixConfigHome = Just (BS8.pack nixConfigHome), Config.clConfDir = Just (BS8.pack etcXdg)},
                Config.flakeRegistryPaths cascade {Config.clUserConfFiles = Just (listVar [etcNix </> "a.conf"])},
                Config.flakeRegistryPaths cascade {Config.clSystemConfDir = Nothing}
              ],
      runTest "flake-registry set while flakes is off is ignored with upstream's warning, a source's experimental features applied before its other settings" $
        let unset = ncFlakeRegistry Config.defaultNixConfig
         in assertEqual
              "gated"
              [([ignoredRegistry], Right unset), ([], Right "/r.json"), ([], Right "/r.json"), ([ignoredRegistry], Right unset)]
              [ loadedRegistry ["flake-registry = /r.json"],
                loadedRegistry ["experimental-features = flakes", "flake-registry = /r.json"],
                loadedRegistry ["flake-registry = /r.json\nextra-experimental-features = flakes"],
                loadedRegistry ["flake-registry = /r.json", "extra-experimental-features = flakes"]
              ],
      runTest "warnings are given as each source is applied, a name experimental-features does not know as it is set, and those before a refusal with it" $
        let unset = ncFlakeRegistry Config.defaultNixConfig
            unknown name = "unknown experimental feature '" <> name <> "'"
            badCores = Left "setting 'cores' has invalid value 'x'"
         in assertEqual
              "warnings"
              [ ([unknown "bogus", ignoredRegistry], Right unset),
                ([ignoredRegistry], badCores),
                ([unknown "bogus"], badCores),
                ([ignoredRegistry], badCores)
              ]
              [ loadedRegistry ["experimental-features = bogus\nflake-registry = /r.json"],
                loadedRegistry ["flake-registry = /r.json\ncores = x"],
                loadedRegistry ["cores = x\nexperimental-features = bogus"],
                loadedRegistry ["flake-registry = /r.json", "cores = x"]
              ]
              `andThen` assertEqual
                "include refused"
                ([ignoredRegistry], True)
                (isLeft <$> loadedRegistry ["flake-registry = /r.json", "include " <> BS8.pack (root </> "absent.conf")]),
      runTest "a setting set through an alias or extra- counts as the setting, and a name no setting has counts as none" $
        let assigned = Config.assignedSettings . map (uncurry Config.ConfigAssignment)
         in assertEqual
              "substituters"
              (assignedNames ["substituters"])
              (assigned [("binary-caches", "https://a"), ("extra-substituters", "https://b"), ("no-such-setting", "x"), ("extra-no-such-setting", "x")])
              `andThen` assertEqual
                "aliases"
                (assignedNames ["cores", "filetransfer-retry-attempts", "max-silent-time", "sandbox", "sandbox-paths", "timeout", "trusted-public-keys"])
                (assigned [("build-cores", "2"), ("download-attempts", "3"), ("build-use-chroot", "false"), ("extra-build-chroot-dirs", "/bin"), ("extra-binary-cache-public-keys", "k"), ("build-timeout", "4"), ("build-max-silent-time", "5")])
              `andThen` assertEqual "extra- on a setting that has no list is no setting" (assignedNames []) (assigned [("extra-max-call-depth", "5"), ("extra-sandbox", "true")]),
      runTest "the settings the sources set are told with the configuration they make, whichever source sets them, and a value no setting takes fails as it does without them" $
        let files = Map.fromList [(asciiPath (root </> "a.conf"), "binary-caches = https://a\nbuild-cores = 2"), (asciiPath (root </> "b.conf"), "restrict-eval = yes")]
            paths = map asciiPath [root </> "a.conf", root </> "b.conf"]
            loaded = runIdentity (Config.loadConfigAssigned (readFrom files) paths (Just "extra-substituters = https://b"))
            plain = runIdentity (Config.loadConfig (readFrom files) paths (Just "extra-substituters = https://b"))
            broken = Map.insert (asciiPath (root </> "b.conf")) "restrict-eval = maybe" files
         in assertEqual "assigned" (Right (assignedNames ["substituters", "cores", "restrict-eval"])) (snd <$> snd loaded)
              `andThen` assertEqual "configuration" plain (fst <$> snd loaded)
              `andThen` assertEqual "refused" (runIdentity (Config.loadConfig (readFrom broken) paths Nothing)) (fst <$> snd (runIdentity (Config.loadConfigAssigned (readFrom broken) paths Nothing))),
      runTest "only the store settings a source set are sent, each spelled as nix.conf spells it" $
        let sent =
              overridesOf
                [ ("binary-caches", "https://a https://b"),
                  ("sandbox", "relaxed"),
                  ("restrict-eval", "true"),
                  ("keep-failed", "true"),
                  ("extra-sandbox-paths", "/bin/sh=/bin/sh /usr"),
                  ("secret-key-files", "/k1 /k2"),
                  ("require-sigs", "no")
                ]
         in assertEqual
              "sent"
              ( Right
                  ( Map.fromList
                      [ ("substituters", "https://a https://b"),
                        ("sandbox", "relaxed"),
                        ("extra-sandbox-paths", "/bin/sh=/bin/sh /usr"),
                        ("secret-key-files", "/k1 /k2"),
                        ("require-sigs", "false")
                      ]
                  )
              )
              sent,
      runTest "each kind of store setting is spelled as nix.conf spells it, and the settings that are not the store's, or that travel in the options message, are not sent" $
        let sent =
              overridesOf
                [ ("trusted-public-keys", "k1 k2"),
                  ("trusted-substituters", "https://t"),
                  ("always-allow-substitutes", "yes"),
                  ("sandbox-fallback", "0"),
                  ("sandbox", "true"),
                  ("sandbox-paths", "/b /a"),
                  ("allowed-impure-host-deps", "/lib"),
                  ("extra-platforms", "c-d a-b"),
                  ("ssl-cert-file", "/ca.pem"),
                  ("build-users-group", "nixbld"),
                  ("substitution-max-jobs", "8"),
                  ("download-attempts", "4"),
                  ("filetransfer-retry-delay", "50"),
                  ("filetransfer-retry-jitter", "no"),
                  ("connect-timeout", "+2"),
                  ("stalled-download-timeout", "1K"),
                  ("cores", "3"),
                  ("fallback", "true"),
                  ("substitute", "false"),
                  ("build-timeout", "-5"),
                  ("build-max-silent-time", "9"),
                  ("experimental-features", "nix-command"),
                  ("use-xdg-base-directories", "true"),
                  ("max-call-depth", "7"),
                  ("allowed-uris", "https://u"),
                  ("pure-eval", "true"),
                  ("trace-verbose", "true"),
                  ("allow-import-from-derivation", "false"),
                  ("trace-import-from-derivation", "true"),
                  ("allow-dirty", "false"),
                  ("warn-dirty", "false"),
                  ("trust-tarballs-from-git-forges", "false"),
                  ("bash-prompt", "p"),
                  ("bash-prompt-prefix", "p"),
                  ("bash-prompt-suffix", "p"),
                  ("trusted-users", "root"),
                  ("allowed-users", "*")
                ]
         in assertEqual
              "sent"
              ( Right
                  ( Map.fromList
                      ( [ ("trusted-public-keys", "k1 k2"),
                          ("trusted-substituters", "https://t"),
                          ("always-allow-substitutes", "true"),
                          ("sandbox-fallback", "false"),
                          ("sandbox", "true"),
                          ("sandbox-paths", "/a /b"),
                          ("allowed-impure-host-deps", "/lib"),
                          ("extra-platforms", "a-b c-d"),
                          ("ssl-cert-file", "/ca.pem"),
                          ("max-substitution-jobs", "8"),
                          ("filetransfer-retry-attempts", "4"),
                          ("filetransfer-retry-delay", "50"),
                          ("filetransfer-retry-jitter", "false"),
                          ("connect-timeout", "2"),
                          ("stalled-download-timeout", "1024"),
                          ("timeout", "-5")
                        ]
                          -- A Windows client leaves the build users' group to its daemon.
                          ++ [("build-users-group", "nixbld") | SI.os /= "mingw32"]
                      )
                  )
              )
              sent,
      runTest "a setting no source set is not sent, nor one a source set whose value only the machine can tell and the configuration holds none of, nor a set of paths that keeps its default and adds none" $
        let config = Config.defaultNixConfig {ncSubstituters = ["https://a"], ncKeepFailed = True}
            assigned = assignedNames
         in assertEqual "none assigned" Map.empty (Config.storeSettingOverrides (assigned []) config)
              `andThen` assertEqual "no value" Map.empty (Config.storeSettingOverrides (assigned ["sandbox", "require-drop-supplementary-groups", "ssl-cert-file", "build-users-group", "sandbox-paths", "allowed-impure-host-deps", "extra-platforms"]) config)
              `andThen` assertEqual "unknown" Map.empty (Config.storeSettingOverrides (assigned ["no-such-setting"]) config),
      -- The defaults are the host's, which on Linux and macOS are what
      -- upstream's client holds: its substituters default rendered with
      -- the trailing slash, and its trusted key.
      runTest "a list that only extra- assignments built is sent under its name with the host's default before its entries, none merged, and one a plain assignment replaced is sent as it resolved" $
        let cache = BS8.unwords (map TE.encodeUtf8 (ncSubstituters Config.defaultNixConfig))
            key = BS8.unwords (map TE.encodeUtf8 (ncTrustedPublicKeys Config.defaultNixConfig))
         in assertEqual
              "extra- alone"
              (Right (Map.fromList [("substituters", cache <> " https://a https://b"), ("trusted-public-keys", key <> " k1 k2")]))
              (overridesOf [("extra-substituters", "https://a"), ("extra-binary-caches", "https://b"), ("extra-trusted-public-keys", "k1"), ("extra-binary-cache-public-keys", "k2")])
              `andThen` assertEqual "extra- of the default's own entry" (Right (Map.fromList [("substituters", cache <> " " <> cache), ("trusted-public-keys", key <> " " <> key)])) (overridesOf [("extra-substituters", cache), ("extra-trusted-public-keys", key)])
              `andThen` assertEqual "extra- and empty" (Right (Map.fromList [("substituters", cache), ("trusted-public-keys", key)])) (overridesOf [("extra-substituters", ""), ("extra-trusted-public-keys", "")])
              `andThen` assertEqual "plain" (Right (Map.fromList [("substituters", "https://a"), ("trusted-public-keys", "k1")])) (overridesOf [("binary-caches", "https://a"), ("trusted-public-keys", "k1")])
              `andThen` assertEqual "plain, then extra-" (Right (Map.fromList [("substituters", "https://a https://b")])) (overridesOf [("substituters", "https://a"), ("extra-substituters", "https://b")])
              `andThen` assertEqual "extra-, then plain" (Right (Map.fromList [("substituters", "https://b")])) (overridesOf [("extra-substituters", "https://a"), ("substituters", "https://b")])
              `andThen` assertEqual "plain and empty" (Right (Map.fromList [("substituters", "")])) (overridesOf [("substituters", "")])
              `andThen` assertEqual "neither" (Right Map.empty) (overridesOf []),
      runTest "each host sends the entries its own default holds before an extra- assignment's, and upstream's client's are the Linux and macOS ones" $
        let sentOn host = fmap (Config.storeSettingOverrides (Config.assignedSettings extras)) (foldM Config.applyAssignment (Config.defaultNixConfigFor host) extras)
            extras = [Config.ConfigAssignment "extra-substituters" "https://a", Config.ConfigAssignment "extra-trusted-public-keys" "k1"]
         in assertEqual
              "posix"
              (Right (Map.fromList [("substituters", "https://cache.nixos.org/ https://a"), ("trusted-public-keys", "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY= k1")]))
              (sentOn PosixHost)
              `andThen` assertEqual
                "windows"
                (Right (Map.fromList [("substituters", "https://cache.novavero.ai https://a"), ("trusted-public-keys", "cache.novavero.ai-1:9gQ7tLWMM+2tdC9H5sKMJltDIPfD7X2GWlZe8Aa8hHQ= k1")]))
                (sentOn WindowsHost),
      runTest "a list whose default is empty in upstream's client too, and a list of words, are sent as they resolved whether an extra- assignment built them or not" $
        assertEqual
          "sent"
          (Right (Map.fromList [("trusted-substituters", "https://t"), ("secret-key-files", "/k1 /k2")]))
          (overridesOf [("extra-trusted-substituters", "https://t"), ("extra-secret-key-files", "/k1"), ("extra-secret-key-files", "/k2")])
          `andThen` assertEqual "extra- and empty" (Right (Map.fromList [("trusted-substituters", ""), ("secret-key-files", "")])) (overridesOf [("extra-trusted-substituters", ""), ("extra-secret-key-files", "")]),
      runTest "a setting declared on some systems only is sent from those alone, and a Windows client does not send the build users' group, which a Windows daemon takes from its own configuration" $
        let platformOnly = [("sandbox-dev-shm-size", "25%"), ("sandbox-build-dir", "/build2"), ("darwin-log-sandbox-violations", "1"), ("require-drop-supplementary-groups", "no"), ("filter-syscalls", "0"), ("allow-new-privileges", "1"), ("build-users-group", "elsewhere"), ("pasta-path", "/usr/bin/pasta")]
            -- Upstream declares sandbox-dev-shm-size, filter-syscalls and
            -- allow-new-privileges on Linux, sandbox-build-dir on Linux and
            -- FreeBSD, darwin-log-sandbox-violations on macOS and
            -- require-drop-supplementary-groups everywhere but Windows.
            -- pasta-path, which only the Linux sandbox reads, is declared on
            -- Linux alone.  A Windows daemon ignores a client's
            -- build-users-group, so only a client elsewhere sends it.
            declaredHere = case SI.os of
              "linux" -> [("sandbox-dev-shm-size", "25%"), ("sandbox-build-dir", "/build2"), ("require-drop-supplementary-groups", "false"), ("filter-syscalls", "false"), ("allow-new-privileges", "true"), ("build-users-group", "elsewhere"), ("pasta-path", "/usr/bin/pasta")]
              "freebsd" -> [("sandbox-build-dir", "/build2"), ("require-drop-supplementary-groups", "false"), ("build-users-group", "elsewhere")]
              "darwin" -> [("darwin-log-sandbox-violations", "true"), ("require-drop-supplementary-groups", "false"), ("build-users-group", "elsewhere")]
              "mingw32" -> []
              _ -> [("require-drop-supplementary-groups", "false"), ("build-users-group", "elsewhere")]
         in assertEqual (T.pack SI.os) (Right (Map.fromList declaredHere)) (overridesOf platformOnly),
      runTest "store = daemon sets the store setting and the last source wins, and the configuration leaves sending it to the client" $
        let stored = fmap ncStore . Config.resolveConfig . map (uncurry Config.ConfigAssignment)
         in allFailures
              [ assertEqual "default" Nothing (ncStore Config.defaultNixConfig),
                assertEqual "set" (Right (Just "daemon")) (stored [("store", "daemon")]),
                assertEqual "the last wins" (Right (Just "local")) (stored [("store", "daemon"), ("store", "local")]),
                assertEqual "set to nothing" (Right (Just "")) (stored [("store", "")]),
                assertEqual "not among the overrides" (Right False) (Map.member "store" <$> overridesOf [("store", "daemon")]),
                assertEqual "nor when set to nothing" (Right False) (Map.member "store" <$> overridesOf [("store", "")]),
                assertEqual "extra- has no list to extend" (assignedNames []) (Config.assignedSettings [Config.ConfigAssignment "extra-store" "daemon"])
              ],
      runTest "the records of two sets of assignments make the record of both" $
        let assigned = Config.assignedSettings . map (uncurry Config.ConfigAssignment)
            appended = assigned [("extra-substituters", "https://a")]
            overridden = assigned [("substituters", "https://b")]
         in allFailures
              [ assertEqual "a setting both name, however each set it" appended (appended <> overridden),
                assertEqual "twice" appended (appended <> appended),
                assertEqual "different settings" (assignedNames ["substituters", "sandbox"]) (appended <> assigned [("sandbox", "true")]),
                assertEqual "nothing" appended (appended <> assigned [])
              ],
      runTestM "the substituters resolve to the host's default, each plain assignment replacing what came before it and each extra- one adding after it" $ do
        let genStep = (,) <$> QC.elements ["substituters", "extra-substituters", "binary-caches", "extra-binary-caches"] <*> QC.listOf (BS8.pack <$> QC.listOf1 (QC.elements ['a' .. 'z']))
            resolved host steps = fmap (map TE.encodeUtf8 . ncSubstituters) (foldM Config.applyAssignment (Config.defaultNixConfigFor host) [Config.ConfigAssignment name (BS8.unwords entries) | (name, entries) <- steps])
            expected host = foldl' (\acc (name, entries) -> if "extra-" `BS.isPrefixOf` name then acc ++ entries else entries) (map TE.encodeUtf8 (ncSubstituters (Config.defaultNixConfigFor host)))
        quickCheckPasses $
          QC.forAll ((,) <$> QC.elements [minBound .. maxBound] <*> QC.listOf genStep) $ \(host, steps) ->
            resolved host steps QC.=== Right (expected host steps),
      runTestM "recording assignments one set after another is recording each and combining the records" $
        quickCheckPasses $
          QC.forAll ((,,) <$> QC.listOf genStoreAssignment <*> QC.listOf genStoreAssignment <*> QC.listOf genStoreAssignment) $ \(first, second, third) ->
            let record = Config.assignedSettings
             in record (first ++ second) QC.=== record first <> record second
                  QC..&&. (record first <> record second) <> record third QC.=== record first <> (record second <> record third),
      runTestM "what a daemon reads from the overrides makes the same overrides" $
        quickCheckPasses $
          QC.forAll (QC.listOf genStoreAssignment) $ \assignments ->
            let overrides = overridesFrom assignments
                reread = overridesFrom [Config.ConfigAssignment name value | (name, value) <- foldMap Map.toAscList overrides]
             in reread QC.=== overrides
    ]
  where
    rejects = ["-1", "1.5", "0x10", "5X", "", "5 6"]
    assignedNames = Config.AssignedSettings . Set.fromList
    -- The overrides a client sends for assignments, or why they make no
    -- configuration.
    overridesFrom assignments = Config.storeSettingOverrides (Config.assignedSettings assignments) <$> Config.resolveConfig assignments
    overridesOf = overridesFrom . map (uncurry Config.ConfigAssignment)

-- ---------------------------------------------------------------------------
-- Tests: download attempts
-- ---------------------------------------------------------------------------

-- | A fetch through the binary is tried as often as nix.conf says: once
-- under @download-attempts = 1@, so a server that fails the first request
-- fails the fetch, and under upstream's default otherwise, so the second
-- request is made and its file is the result.
testFetchRetryCLI :: IO [Bool]
testFetchRetryCLI = do
  putStrLn "cli/fetch-retry"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-fetch-retry"
  ambient <- isolatedStoreEnvironment root
  let isolate extraConfig =
        ("NIX_CONFIG", noCachesConfig <> extraConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : ("XDG_CACHE_HOME", root </> "cache")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CACHE_HOME"]) ambient
      fetchUnder extraConfig url =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc "cabal" ["run", "-v0", "exe:nova-nix", "--", "eval", "--store", root </> "store", "--expr", "builtins.fetchurl \"" <> T.unpack url <> "\""]) {Proc.env = Just (isolate extraConfig)})
          ""
      -- Each path fails its first request and serves the file after.
      route _ earlier
        | earlier == 0 = Send (httpResponse "503 Service Unavailable" "busy")
        | otherwise = Send (httpResponse "200 OK" "served\n")
  expected <- either (fail . show) pure (makeFixedOutputPath "twice" "sha256" FlatIngestion (sha256Digest "served\n"))
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $
    withHttpServer route $ \base requests _ -> do
      (onceCode, _, onceErr) <- fetchUnder "download-attempts = 1\n" (base <> "/once")
      (twiceCode, twiceOut, twiceErr) <- fetchUnder "" (base <> "/twice")
      seen <- requests
      sequence
        [ runTest "download-attempts = 1 makes one attempt, and its failure is the fetch's" $
            case onceCode of
              ExitFailure _ | ("unable to download '" <> T.unpack base <> "/once': HTTP error 503") `isInfixOf` onceErr, length (filter (== "/once") seen) == 1 -> Pass
              _ -> Fail ("expected one failed attempt, got: " <> T.pack (show (onceCode, onceErr, seen))),
          runTest "with no setting a failed first attempt is tried again" $
            case twiceCode of
              ExitSuccess | T.strip (T.pack twiceOut) == "\"" <> storePathToText defaultStoreDir expected <> "\"", length (filter (== "/twice") seen) == 2 -> Pass
              _ -> Fail ("expected the second attempt's file, got: " <> T.pack (show (twiceCode, twiceOut, twiceErr, seen)))
        ]

-- ---------------------------------------------------------------------------
-- Tests: the download cache
-- ---------------------------------------------------------------------------

-- | The download cache through the binary: a fetch run twice sends one
-- request within @tarball-ttl@, and with @tarball-ttl = 0@ the second run
-- sends the first one's validator, which a 304 answers; and the entries
-- are kept in the directory upstream names, @NIX_CACHE_HOME@ before
-- @XDG_CACHE_HOME@ before the home, on a host where those name it.
testDownloadCacheCLI :: IO [Bool]
testDownloadCacheCLI = do
  putStrLn "cli/download-cache"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-download-cache"
      -- The home 'withEmptyHome' gives every run.
      home = root </> "empty-home"
      served = "served\n" :: BS.ByteString
      validator = "\"tag\"" :: BS.ByteString
      locationNames = ["XDG_CONFIG_HOME", "XDG_CACHE_HOME", "NIX_CACHE_HOME", "NIX_CONFIG", "NIX_CONFIG_HOME", "NIX_USER_CONF_FILES", "NIX_PATH"]
      -- The entries a cache directory holds.
      entries directory = do
        listed <- try (Dir.listDirectory (directory </> "nova-nix-fetcher-v1"))
        pure (either (\(_ :: IOException) -> 0) length listed)
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  -- What a run prints: the store path of the file, named by the last
  -- component of the URL.
  let printedFor name = do
        path <- either (fail . show) pure (makeFixedOutputPath name "sha256" FlatIngestion (sha256Digest served))
        pure ("\"" <> storePathToText defaultStoreDir path <> "\"")
  withinPrinted <- printedFor "within"
  zeroPrinted <- printedFor "zero"
  xdgPrinted <- printedFor "xdg"
  homePrinted <- printedFor "home"
  bracket_ (forceRemoveIfExists root) (forceRemoveIfExists root) $ do
    let environment extraConfig locations =
          ("NIX_CONFIG", noCachesConfig <> extraConfig)
            : ("XDG_CONFIG_HOME", root </> "config")
            : locations
            ++ filter (\(key, _) -> key `notElem` (map fst locations ++ locationNames)) ambient
        fetchUnder extraConfig locations url =
          Proc.readCreateProcessWithExitCode
            ((Proc.proc exe ["eval", "--store", root </> "store", "--expr", "builtins.fetchurl \"" <> T.unpack url <> "\""]) {Proc.env = Just (environment extraConfig locations)})
            ""
        -- Why a run did not print the fetched file's store path, when it did not.
        printedPath printed (code, out, err) = case code of
          ExitSuccess | T.strip (T.pack out) == printed -> Nothing
          _ -> Just ("expected " <> printed <> ", got " <> T.pack (show (code, out, err)))
        -- A test of what runs printed and what the server was asked.
        ranAs label printed runs asked wanted = runTest label $ case (mapMaybe (printedPath printed) runs, asked == wanted) of
          (reason : _, _) -> Fail reason
          ([], True) -> Pass
          ([], False) -> Fail ("expected the requests " <> T.pack (show wanted) <> ", got " <> T.pack (show asked))
    requests <- newIORef []
    -- A request that carries the validator is answered that the copy is
    -- current.
    let answer request = do
          modifyIORef' requests ((frTarget request, lookup "if-none-match" (frHeaders request)) :)
          pure . Send $
            if lookup "if-none-match" (frHeaders request) == Just validator
              then httpResponseWith "304 Not Modified" [("ETag", validator)] ""
              else httpResponseWith "200 OK" [("ETag", validator)] served
    withRequestServer answer $ \base -> do
      let requestsFor target = reverse . filter ((== target) . fst) <$> readIORef requests
      firstWithin <- fetchUnder "" [("NIX_CACHE_HOME", root </> "named"), ("XDG_CACHE_HOME", root </> "xdg")] (base <> "/within")
      secondWithin <- fetchUnder "" [("NIX_CACHE_HOME", root </> "named"), ("XDG_CACHE_HOME", root </> "xdg")] (base <> "/within")
      within <- requestsFor "/within"
      namedEntries <- entries (root </> "named")
      xdgEntries <- entries (root </> "xdg" </> "nix")
      firstZero <- fetchUnder "tarball-ttl = 0\n" [("NIX_CACHE_HOME", root </> "zero")] (base <> "/zero")
      secondZero <- fetchUnder "tarball-ttl = 0\n" [("NIX_CACHE_HOME", root </> "zero")] (base <> "/zero")
      zero <- requestsFor "/zero"
      -- Elsewhere than on Windows the environment names the directory
      -- without NIX_CACHE_HOME: XDG_CACHE_HOME's nix directory, and
      -- without that the home's .cache/nix.  On Windows it is the known
      -- folder, which no variable here moves, so these runs are not made
      -- there and cannot write the developer's own cache.
      elsewhereTests <-
        if SI.os == "mingw32"
          then pure []
          else do
            byXdg <- fetchUnder "" [("XDG_CACHE_HOME", root </> "xdg-only")] (base <> "/xdg")
            xdgOnlyEntries <- entries (root </> "xdg-only" </> "nix")
            byHome <- fetchUnder "" [] (base <> "/home")
            homeEntries <- entries (home </> ".cache" </> "nix")
            pure
              [ runTest "without NIX_CACHE_HOME the entries are kept in XDG_CACHE_HOME's nix directory" $
                  assertEqual "kept" (Nothing, 1 :: Int) (printedPath xdgPrinted byXdg, xdgOnlyEntries),
                runTest "without either variable the entries are kept in the home's .cache/nix directory" $
                  assertEqual "kept" (Nothing, 1 :: Int) (printedPath homePrinted byHome, homeEntries)
              ]
      sequence
        ( [ ranAs "a second run within the ttl sends no request" withinPrinted [firstWithin, secondWithin] within [("/within", Nothing)],
            runTest "NIX_CACHE_HOME names the directory the entries are kept in, and XDG_CACHE_HOME is not used beside it" $
              assertEqual "entries" (1 :: Int, 0 :: Int) (namedEntries, xdgEntries),
            ranAs "with a ttl of 0 a second run sends the stored validator, and a 304 is the first run's result" zeroPrinted [firstZero, secondZero] zero [("/zero", Nothing), ("/zero", Just validator)]
          ]
            <> elsewhereTests
        )

-- ---------------------------------------------------------------------------
-- Tests: evaluation policy - restricted and pure modes
-- ---------------------------------------------------------------------------

-- | The flags and settings through the binary: the modes and
-- @trace-verbose@ select themselves from the command line and from
-- NIX_CONFIG, and a refusal surfaces as the eval error it is.  Under
-- @trace-verbose@, @builtins.traceVerbose@ is upstream's @prim_trace@
-- (primops.cc at 2.24.9).
testEvalPolicyCLI :: IO [Bool]
testEvalPolicyCLI = do
  putStrLn "cli/eval-policy"
  tmpBase <- getTemporaryDirectory >>= Dir.canonicalizePath
  cwd <- Dir.getCurrentDirectory
  let root = tmpBase </> "nova-nix-test-cli-policy"
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  let allowed = root </> "allowed"
      -- A string, since a drive-letter path (C:/...) is a URI token and
      -- a native spelling (C:\...) is no token at all; an absolute
      -- string is coerced to a path on every platform.
      outsideFile = T.unpack (canonPathValue (T.pack (root </> "outside.txt")))
      helpFirstLine = maybe "" T.unpack (listToMaybe Ref.helpLines)
      forgeIn = "experimental-features = flakes\npure-eval = true\nrestrict-eval = true\n"
      forgeUrl = "github:owner/repo/" <> replicate 40 '1'
      forgeRevision = "builtins.fetchTree \"" <> forgeUrl <> "\""
      isolate extraConfig =
        ("NIX_CONFIG", noCachesConfig <> extraConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH"]) ambient
      runCLIIn environment args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc exe args) {Proc.env = Just environment})
          ""
      runCLI = runCLIIn . isolate
      expectOut label extraConfig args expected =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLI extraConfig args
          pure $ case (code, lines out) of
            (ExitSuccess, line : _) -> assertEqual label expected line
            _ -> Fail ("CLI: " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err)
      expectErr label extraConfig args needle =
        runTestM ("CLI " <> label) $ do
          (code, _, err) <- runCLI extraConfig args
          pure $
            if code /= ExitSuccess && needle `T.isInfixOf` T.pack err
              then Pass
              else Fail ("expected a failure mentioning " <> needle <> ", got " <> T.pack (show (code, err)))
      -- The whole run: the exit code, then stdout and stderr line by line.
      expectRun label extraConfig args expected =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLI extraConfig args
          pure (assertEqual label expected (code, lines out, lines err))
      -- The whole run, with NIX_DATA_DIR naming a directory that is not
      -- there.
      expectAbsentDataDir label args expected =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLIIn (("NIX_DATA_DIR", root </> "absent-data") : filter ((/= "NIX_DATA_DIR") . fst) (isolate "")) args
          pure (assertEqual label (ExitSuccess, expected, []) (code, lines out, lines err))
      notThere entry = "warning: Nix search path entry '" <> entry <> "' does not exist, ignoring"
      cannotDownload entry = "warning: Nix search path entry '" <> entry <> "' cannot be downloaded, ignoring"
      -- File URLs naming no archive, so their downloads fail; the first
      -- is spelled in the root as the working directory reads it.
      absentRootUrl = "file:///nova-nix-test-absent/t.tar.gz"
      absentUrl = T.unpack (fileUrlOf (root </> "absent.tar.gz"))
      absentRoot = root </> "absent-root"
      -- Relative to the working directory, the checkout, where nothing
      -- has this name.
      relativeAbsent = "nova-nix-test-absent-entry"
      readAllowed = ["-I", "allowed=" ++ allowed, "--expr", "builtins.readFile <allowed/data.txt>"]
      traceVerboseHi = ["eval", "--expr", "builtins.traceVerbose \"hi\" 1"]
      -- A repository whose tracked file is not the one its commit holds,
      -- by the path the fetch reads and names it by.
      dirtyTree = root </> "dirty"
      dirtyTreeSource = T.unpack (T.replace "\\" "/" (T.pack dirtyTree))
      fetchDirtyTree = ["eval", "--store", root </> "store", "--expr", "(builtins.fetchGit \"" ++ dirtyTreeSource ++ "\").revCount"]
      dirtyTreeMessage = "Git tree '" ++ dirtyTreeSource ++ "' is dirty"
  bracket_
    ( do
        forceRemoveIfExists root
        createDirectoryIfMissing True allowed
        BS.writeFile (allowed </> "data.txt") "hello\n"
        BS.writeFile (root </> "outside.txt") "no\n"
        BS.writeFile (root </> "value.nix") "1"
        _ <- makeGitFixture dirtyTree [("tracked.txt", "committed\n")]
        BS.writeFile (dirtyTree </> "tracked.txt") "changed\n"
        unless (SI.os == "mingw32") $ do
          createDirectoryIfMissing True (root </> "file:" </> "nova-nix-test-absent" </> "t.tar.gz")
          BS.writeFile (root </> "file:" </> "nova-nix-test-absent" </> "t.tar.gz" </> "x.txt") "hi\n"
    )
    (forceRemoveIfExists root)
    $ sequence
      [ expectOut "--pure-eval hides currentTime" "" ["eval", "--pure-eval", "--expr", "builtins ? currentTime"] "false",
        -- addConstant installs an impureOnly constant, and so interns its
        -- names as the evaluator starts, only outside pure-eval (eval.cc),
        -- so under it a program's own names come first.
        expectErr "--pure-eval interns no currentTime at startup, so a merge meets the program's name first" "" ["eval", "--pure-eval", "--expr", "{ a = { zz = 1; currentTime = 1; }; a = { zz = 2; currentTime = 2; }; }"] "attribute 'a.zz' already defined",
        expectErr "--pure-eval interns no currentTime at startup, so a call misses the program's name first" "" ["eval", "--pure-eval", "--expr", "({ zz, currentTime }: 1) { }"] "called without required argument 'zz'",
        expectOut "--restrict-eval empties getEnv" "" ["eval", "--restrict-eval", "--expr", "builtins.getEnv \"HOME\""] "\"\"",
        expectOut "pure-eval from NIX_CONFIG" "pure-eval = true\n" ["eval", "--expr", "builtins ? currentSystem"] "false",
        expectOut "--impure turns off the pure-eval of NIX_CONFIG" "pure-eval = true\n" ["eval", "--impure", "--expr", "builtins ? currentSystem"] "true",
        expectErr "--file is refused under the pure-eval of NIX_CONFIG, as under the flag" "pure-eval = true\n" ["eval", "--file", root </> "value.nix"] "error: '--file' is not compatible with '--pure-eval'",
        expectErr "--file - is refused under --pure-eval" "" ["build", "--pure-eval", "--file", "-", "a"] "error: '--file' is not compatible with '--pure-eval'",
        expectOut "--file is evaluated under a configured pure-eval with --impure" "pure-eval = true\n" ["eval", "--impure", "--file", root </> "value.nix"] "1",
        expectOut "a file that is an argument is evaluated purely" "pure-eval = true\n" ["eval", root </> "value.nix"] "1",
        runTestM "CLI --impure turns it off for a command that wants a derivation too" $ do
          let instantiated flags = do
                (code, out, _) <- runCLI "pure-eval = true\n" (["instantiate", "--store", root </> "store"] ++ flags ++ ["--expr", "derivation { name = if builtins ? currentSystem then \"impure\" else \"pure\"; system = \"x\"; builder = \"/b\"; }"])
                pure (code, [drop 33 (takeFileName path) | path <- lines out])
          configured <- instantiated []
          flagged <- instantiated ["--impure"]
          pure (assertEqual "without" (ExitSuccess, ["pure.drv"]) configured `andThen` assertEqual "with" (ExitSuccess, ["impure.drv"]) flagged),
        expectOut "an -I root is readable under --restrict-eval" "" ["eval", "--restrict-eval", "-I", "allowed=" ++ allowed, "--expr", "builtins.readFile <allowed/data.txt>"] "\"hello\\n\"",
        expectErr "a read outside the roots fails the command" "" ["eval", "--restrict-eval", "--expr", "builtins.readFile \"" ++ outsideFile ++ "\""] "is forbidden in restricted mode",
        -- A URL entry whose download fails is looked for in the working
        -- directory, as upstream looks for it next, and is allowed there as
        -- upstream allows it.  It starts in the root, and a Windows file name
        -- cannot hold ':'.
        runTestM "CLI a URL root whose download fails is read in the working directory under --restrict-eval" $
          if SI.os == "mingw32"
            then Pass <$ putStrLn "  SKIP  a Windows file name cannot hold ':'"
            else do
              (code, out, err) <-
                Proc.readCreateProcessWithExitCode
                  ((Proc.proc exe ["eval", "--restrict-eval", "-I", absentRootUrl, "--expr", "builtins.readFile <x.txt>"]) {Proc.env = Just (isolate ""), Proc.cwd = Just root})
                  ""
              pure (assertEqual "URL root" (ExitSuccess, ["\"hi\\n\""], [cannotDownload absentRootUrl]) (code, lines out, lines err)),
        -- A flake: root is resolved by upstream's lookup path hook as
        -- restricted evaluation starts, so its refusal fails the start.
        expectRun "under --restrict-eval a flake: root needs the flakes feature as evaluation starts" "" ["eval", "--restrict-eval", "-I", "x=flake:nova-probe-nonexistent", "--expr", "1"] (ExitFailure 1, [], ["error: experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"]),
        expectRun "under --restrict-eval a flake: root naming a flake ID is refused as evaluation starts, as one no registry holds" "experimental-features = flakes\nflake-registry =\n" ["eval", "--restrict-eval", "-I", "x=flake:nova-probe-nonexistent", "--expr", "1"] (ExitFailure 1, [], ["error: cannot find flake 'flake:nova-probe-nonexistent' in the flake registries"]),
        expectRun "a flake: root no lookup reaches is not read" "" ["eval", "-I", "x=flake:nova-probe-nonexistent", "--expr", "1"] (ExitSuccess, ["1"], []),
        -- The bundled expressions stand in for upstream's built-in
        -- corepkgs, which are no search path entry, so a data dir that is
        -- not installed is not looked for as restricted evaluation starts,
        -- and a lookup gives the file below it without looking.
        expectAbsentDataDir "restricted evaluation does not warn of an absent data dir" ["eval", "--restrict-eval", "--expr", "1"] ["1"],
        expectAbsentDataDir "a <nix/...> lookup through an absent data dir does not warn of it" ["eval", "--expr", "builtins.pathExists <nix/fetchurl.nix>"] ["false"],
        -- What refuses the second is reached only past what refuses the first,
        -- and stops it before anything is asked of the forge.
        expectRun "in pure mode a forge's revision is refused where the setting says its forge is not trusted" (forgeIn <> "trust-tarballs-from-git-forges = false\n") ["eval", "--expr", forgeRevision] (ExitFailure 1, [], ["error: in pure evaluation mode, 'fetchTree' doesn't fetch unlocked input '" <> forgeUrl <> "'"]),
        expectRun "in pure mode a forge's revision may be fetched where the forge is trusted, as it is by default" forgeIn ["eval", "--expr", forgeRevision] (ExitFailure 1, [], ["error: access to URI '" <> forgeUrl <> "' is forbidden in restricted mode"]),
        -- Upstream resolves each root as it allows it under restricted
        -- evaluation (EvalState's constructor, eval.cc), each on its own,
        -- and keeps the answer for every lookup.  Each is compared with
        -- nix-instantiate 2.36.0.
        expectRun "restricted evaluation warns of a root that is not there as it starts" "" ["eval", "--restrict-eval", "-I", absentRoot, "--expr", "1"] (ExitSuccess, ["1"], [notThere absentRoot]),
        expectRun "a root warned of as restricted evaluation starts is not warned of again by a lookup" "" (["eval", "--restrict-eval", "-I", absentRoot] ++ readAllowed) (ExitSuccess, ["\"hello\\n\""], [notThere absentRoot]),
        expectRun "under --restrict-eval a relative root is looked for against the working directory" "" (["eval", "--restrict-eval", "-I", relativeAbsent] ++ readAllowed) (ExitSuccess, ["\"hello\\n\""], [notThere relativeAbsent]),
        expectRun "under --restrict-eval a relative root that is there is found against the working directory" "" ["eval", "--restrict-eval", "-I", "bar=data", "--expr", "<bar>"] (ExitSuccess, [T.unpack (canonPathValue (T.pack (cwd </> "data")))], []),
        expectRun "every root is looked for as restricted evaluation starts, past a relative one" "" ["eval", "--restrict-eval", "-I", relativeAbsent, "-I", absentRoot, "--expr", "1"] (ExitSuccess, ["1"], [notThere relativeAbsent, notThere absentRoot]),
        -- A URL entry whose download fails is warned of as upstream warns
        -- of it, and then looked for in the working directory, as upstream
        -- looks for it next.
        expectRun "a URL root whose download fails is warned of, then as one that is not there, and the next root is found" "" (["eval", "--restrict-eval", "-I", absentUrl] ++ readAllowed) (ExitSuccess, ["\"hello\\n\""], [cannotDownload absentUrl, notThere absentUrl]),
        expectRun "a lookup through a URL entry whose download fails warns as upstream does" "" ["eval", "-I", "nixpkgs=" ++ absentUrl, "--expr", "<nixpkgs>"] (ExitFailure 1, [], [cannotDownload absentUrl, notThere absentUrl, "error: file 'nixpkgs' was not found in the Nix search path (add it using $NIX_PATH or -I)"]),
        expectOut "build accepts the flag before its target" "" ["build", "--pure-eval", "--help"] helpFirstLine,
        expectRun "traceVerbose prints nothing by default" "" traceVerboseHi (ExitSuccess, ["1"], []),
        expectRun "--trace-verbose makes traceVerbose trace" "" ("--trace-verbose" : traceVerboseHi) (ExitSuccess, ["1"], ["trace: hi"]),
        expectRun "trace-verbose from NIX_CONFIG makes traceVerbose trace" "trace-verbose = true\n" traceVerboseHi (ExitSuccess, ["1"], ["trace: hi"]),
        expectRun "under --trace-verbose traceVerbose forces its first argument" "" ["eval", "--trace-verbose", "--expr", "builtins.traceVerbose (throw \"a\") 1"] (ExitFailure 1, [], ["error: a"]),
        expectRun "under --trace-verbose traceVerbose prints before its second argument fails" "" ["eval", "--trace-verbose", "--expr", "builtins.traceVerbose \"hi\" (throw \"b\")"] (ExitFailure 1, [], ["trace: hi", "error: b"]),
        -- Upstream's logger filters every message for what standard error
        -- is, so the escapes in an error's text, which may hold lines a
        -- builder wrote, are dropped where it is not a terminal.
        expectRun "an error's text is filtered for what standard error is" "" ["eval", "--expr", "throw (builtins.fromJSON ''\"x\\u001b[31my\\u001b[2Jz\"'')"] (ExitFailure 1, [], ["error: xyz"]),
        -- prim_trace runs only once it has both arguments (callFunction,
        -- eval.cc at 2.24.9), so a partial application forces nothing.
        expectRun "under --trace-verbose a partial traceVerbose leaves its argument unforced" "" ["eval", "--trace-verbose", "--expr", "builtins.seq (builtins.traceVerbose (throw \"a\")) 1"] (ExitSuccess, ["1"], []),
        expectRun "a dirty work tree is fetched with a warning by default" "" fetchDirtyTree (ExitSuccess, ["0"], ["warning: " ++ dirtyTreeMessage]),
        expectRun "warn-dirty = false fetches a dirty work tree without a warning" "warn-dirty = false\n" fetchDirtyTree (ExitSuccess, ["0"], []),
        expectErr "allow-dirty = false refuses a dirty work tree" "allow-dirty = false\n" fetchDirtyTree (T.pack ("error: " ++ dirtyTreeMessage)),
        expectErr "allow-dirty = false refuses a dirty work tree whatever warn-dirty says" "allow-dirty = false\nwarn-dirty = false\n" fetchDirtyTree (T.pack ("error: " ++ dirtyTreeMessage)),
        expectOut "build accepts --trace-verbose before its target" "" ["build", "--trace-verbose", "--help"] helpFirstLine,
        expectOut "build accepts --no-allow-import-from-derivation before its target" "" ["build", "--no-allow-import-from-derivation", "--help"] helpFirstLine,
        expectOut "trust accepts --no-allow-import-from-derivation before its target" "" ["trust", "--no-allow-import-from-derivation", "--help"] helpFirstLine,
        expectOut "eval accepts --no-allow-import-from-derivation" "" ["eval", "--no-allow-import-from-derivation", "--expr", "1"] "1",
        -- A flag only moves a setting from its default, so none turns an
        -- import from derivation the configuration refuses back on.
        expectErr "there is no --allow-import-from-derivation to undo the configuration's refusal" "" ["eval", "--allow-import-from-derivation", "--expr", "1"] "unknown eval flag"
      ]

-- ---------------------------------------------------------------------------
-- Tests: the bundled <nix/*> expressions
-- ---------------------------------------------------------------------------

-- | The bundled expressions in the data directory @NIX_DATA_DIR@ names,
-- through the binary, each compared with nix-instantiate 2.36.0, whose
-- built-in corepkgs they stand in for: they are no search path entry, so
-- @builtins.nixPath@ holds only what @NIX_PATH@ and @-I@ give, and the
-- host's own default entries ('hostEntries');
-- after every entry a name below @nix/@ is the file below the data
-- directory's @nix@ directory, without looking for it, which every mode
-- may read; and nothing else of the data directory is found.  A path in
-- upstream's corepkgs prints as @\<nix/...\>@; these are files, so a
-- lookup gives the file's path.
testCorepkgsCLI :: IO [Bool]
testCorepkgsCLI = do
  putStrLn "cli/corepkgs"
  tmpBase <- getTemporaryDirectory >>= Dir.canonicalizePath
  let root = tmpBase </> "nova-nix-test-cli-corepkgs"
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  let dataDir = root </> "data"
      own = root </> "own"
      empty = root </> "empty"
      pathValue = T.unpack . canonPathValue . T.pack
      bundledFile = pathValue (dataDir </> "nix" </> "fetchurl.nix")
      environment extra =
        ("NIX_CONFIG", noCachesConfig)
          : ("XDG_CONFIG_HOME", root </> "config")
          : extra
          ++ filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_PATH", "NIX_DATA_DIR"]) ambient
      runCLI extra args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc exe args) {Proc.env = Just (environment (("NIX_DATA_DIR", dataDir) : extra))})
          ""
      -- The whole run: the exit code, then stdout and stderr line by line.
      expectRun label extra args expected =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLI extra args
          pure (assertEqual label expected (code, lines out, lines err))
      expectErr label args needle =
        runTestM ("CLI " <> label) $ do
          (code, _, err) <- runCLI [] args
          pure $
            if code /= ExitSuccess && needle `T.isInfixOf` T.pack err
              then Pass
              else Fail ("expected a failure mentioning " <> needle <> ", got " <> T.pack (show (code, err)))
      prints label args expected = expectRun label [] args (ExitSuccess, [expected], [])
      notFound name = (ExitFailure 1, [], ["error: file '" <> name <> "' was not found in the Nix search path (add it using $NIX_PATH or -I)"])
  bracket_
    ( do
        forceRemoveIfExists root
        createDirectoryIfMissing True (dataDir </> "nix")
        createDirectoryIfMissing True (dataDir </> "develop")
        createDirectoryIfMissing True own
        createDirectoryIfMissing True empty
        BS.writeFile (dataDir </> "nix" </> "fetchurl.nix") "\"bundled\""
        BS.writeFile (dataDir </> "develop" </> "get-env.sh") "echo\n"
        BS.writeFile (own </> "fetchurl.nix") "\"own\""
    )
    (forceRemoveIfExists root)
    $ do
      -- The working directory a relative NIX_DATA_DIR is read against is
      -- the root.
      relative <-
        Proc.readCreateProcessWithExitCode
          ( (Proc.proc exe ["eval", "--strict", "--restrict-eval", "--expr", "[ <nix/fetchurl.nix> (import <nix/fetchurl.nix>) ]"])
              { Proc.env = Just (environment [("NIX_DATA_DIR", "data")]),
                Proc.cwd = Just root
              }
          )
          ""
      sequence
        [ expectRun "builtins.nixPath lists only the entries NIX_PATH and -I give, and the host's own default ones" [("NIX_PATH", "a=" <> own)] ["eval", "--strict", "-I", "b=" <> empty, "--expr", "map (entry: entry.prefix) builtins.nixPath"] (ExitSuccess, ["[ " <> unwords (map show (["b", "a"] ++ map (takeWhile (/= '=')) hostEntries)) <> " ]"], []),
          expectRun "under --pure-eval builtins.nixPath is empty" [("NIX_PATH", "a=" <> own)] ["eval", "--pure-eval", "--expr", "builtins.nixPath"] (ExitSuccess, ["[ ]"], []),
          prints "a name below nix/ that no entry holds is the bundled file" ["eval", "--expr", "builtins.findFile [ ] \"nix/fetchurl.nix\""] bundledFile,
          prints "a <nix/...> lookup reads the bundled file" ["eval", "--expr", "import <nix/fetchurl.nix>"] "\"bundled\"",
          prints "an entry holding the name answers it before the bundled file" ["eval", "-I", "nix=" <> own, "--expr", "<nix/fetchurl.nix>"] (pathValue (own </> "fetchurl.nix")),
          prints "an entry not holding the name is passed for the bundled file" ["eval", "-I", "nix=" <> empty, "--expr", "<nix/fetchurl.nix>"] bundledFile,
          prints "the bundled file is given without being looked for" ["eval", "--expr", "<nix/missing.nix>"] (pathValue (dataDir </> "nix" </> "missing.nix")),
          prints "a .. in the name stays in the bundled expressions' directory" ["eval", "--expr", "builtins.findFile [ ] \"nix/../develop/get-env.sh\""] (pathValue (dataDir </> "nix" </> "develop" </> "get-env.sh")),
          expectRun "the bundled expressions' directory is no <nix>" [] ["eval", "--expr", "<nix>"] (notFound "nix"),
          expectRun "the rest of the data directory is not found" [] ["eval", "--expr", "<develop/get-env.sh>"] (notFound "develop/get-env.sh"),
          prints "under --restrict-eval the bundled file reads" ["eval", "--restrict-eval", "--expr", "import <nix/fetchurl.nix>"] "\"bundled\"",
          prints "under --pure-eval the bundled file reads" ["eval", "--pure-eval", "--expr", "import <nix/fetchurl.nix>"] "\"bundled\"",
          expectErr "under --restrict-eval the rest of the data directory is not readable" ["eval", "--restrict-eval", "--expr", "builtins.readFile \"" <> pathValue (dataDir </> "develop" </> "get-env.sh") <> "\""] "is forbidden in restricted mode",
          runTest "CLI a relative NIX_DATA_DIR is read against the working directory" $
            assertEqual "relative" (ExitSuccess, ["[ " <> bundledFile <> " \"bundled\" ]"], []) (case relative of (code, out, err) -> (code, lines out, lines err))
        ]

-- ---------------------------------------------------------------------------
-- Tests: search path entries that are fetched
-- ---------------------------------------------------------------------------

-- | Search path entries upstream resolves to the store, through the
-- binary, each compared with nix-instantiate 2.36.0 in the same
-- environment: a @flake:@ entry's flake ID looked up in the user's
-- registry, then the system's, then the global one @flake-registry@
-- names, and fetched; a URL entry downloaded and unpacked; a
-- @-I@ value one entry; and, under
-- restricted evaluation, a store root's closure allowed.  No test reaches
-- the network: every URL is a file URL, and @flake-registry@ is empty or
-- names a file.
testSearchPathFetchCLI :: IO [Bool]
testSearchPathFetchCLI = do
  putStrLn "cli/search-path-fetch"
  tmpBase <- getTemporaryDirectory >>= Dir.canonicalizePath
  let root = tmpBase </> "nova-nix-test-cli-search-path-fetch"
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  let pathValue = T.unpack . canonPathValue . T.pack
      fileUrl = T.unpack . fileUrlOf
      -- A file URL whose authority names this machine, which curl reads
      -- and upstream's URL parser refuses.
      localhostUrl = T.unpack . fileUrlAt "localhost"
      pathUrl path = "path:" <> T.unpack (urlPathOf path)
      fx = root </> "fx"
      fx2 = root </> "fx2"
      archive = root </> "t.tar.gz"
      registry entries = "{\"version\": 2, \"flakes\": [" <> T.intercalate ", " entries <> "]}"
      entry ident to = "{\"from\": {\"type\": \"indirect\", \"id\": \"" <> ident <> "\"}, \"to\": " <> to <> "}"
      pathTo dir = "{\"type\": \"path\", \"path\": " <> nixQuotedPath (pathValue dir) <> "}"
      tarballTo url = "{\"type\": \"tarball\", \"url\": " <> nixQuotedPath url <> "}"
      gitTo url pin = "{\"type\": \"git\", \"url\": " <> nixQuotedPath url <> foldMap (\hash -> ", \"narHash\": \"" <> T.pack hash <> "\"") pin <> "}"
      -- A variable a row gives replaces the one set here: the binary is run
      -- by its path, which reads the first of two of a name.
      environment config extra =
        filter
          ((`notElem` map fst extra) . fst)
          [ ("NIX_CONFIG", noCachesConfig <> "experimental-features = flakes\n" <> config),
            ("XDG_CONFIG_HOME", root </> "config"),
            ("NIX_CONF_DIR", root </> "conf")
          ]
          ++ extra
          ++ filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "NIX_CONF_DIR", "NIX_PATH", "NIX_USER_CONF_FILES"]) ambient
      runCLI config extra args =
        Proc.readCreateProcessWithExitCode
          ((Proc.proc exe (["eval", "--store", root </> "store"] ++ args)) {Proc.env = Just (environment config extra)})
          ""
      -- The whole run: the exit code, then stdout and stderr line by line.
      expectRunWith label config extra args expected =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLI config extra args
          pure (assertEqual label expected (code, lines out, lines err))
      expectRun label = expectRunWith label "flake-registry =\n" []
      prints label args expected = expectRun label args (ExitSuccess, [expected], [])
      readThrough name file = ["-I", "p=flake:" <> name, "--expr", "builtins.readFile <p/" <> file <> ">"]
      -- The whole run, held to a check where part of it is the host's.
      expectThat label config extra args what check =
        runTestM ("CLI " <> label) $ do
          (code, out, err) <- runCLI config extra args
          let result = (code, lines out, lines err)
          pure (if check result then Pass else Fail ("expected " <> what <> ", got " <> T.pack (show result)))
      onWindows = SI.os == "mingw32"
      skipping reason = Pass <$ putStrLn ("  SKIP  " <> reason)
      -- A refusal under the line naming the input, whose leading
      -- ellipsis is left out: how a pipe decodes it is the platform's.
      underFetch = underFetchExiting 1
      underFetchExiting status input message = \case
        (ExitFailure code, [], ["error:", traceLine, "", refusal]) ->
          code == status && ("while fetching the input '" <> input <> "'") `isSuffixOf` traceLine && refusal == "       error: " <> message
        _ -> False
      zeroHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="
      -- The hash of the tree the Git repository's first branch holds.
      committedHash = "sha256-" <> T.unpack (B64.encode (sha256Digest (NAR.serialise (NAR.NarDirectory [("g.txt", NAR.NarRegular False "committed\n")]))))
      zeroPin = "?narHash=sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA%3D"
      plain = root </> "plain.txt"
      nothere = root </> "nothere"
      repository = root </> "repository"
      target = root </> "tgt"
      lookupNope = ["-I", "p=flake:nope", "--expr", "<p>"]
      cannotFindNope = "error: cannot find flake 'flake:nope' in the flake registries"
  bracket_
    ( do
        forceRemoveIfExists root
        createDirectoryIfMissing True (fx </> "sub")
        createDirectoryIfMissing True (fx2 </> "sub")
        createDirectoryIfMissing True target
        createDirectoryIfMissing True (root </> "regdir")
        createDirectoryIfMissing True (root </> "realdir")
        createDirectoryIfMissing True (root </> "nch")
        BS.writeFile plain "hello\n"
        _ <- makeGitFixture repository [("g.txt", "committed\n")]
        _ <- fixtureGit repository ["checkout", "--quiet", "-b", "other"]
        BS.writeFile (repository </> "g.txt") "on the other branch\n"
        _ <- fixtureGit repository ["commit", "--quiet", "--all", "-m", "other"]
        _ <- fixtureGit repository ["checkout", "--quiet", "-"]
        BS.writeFile (target </> "who.txt") "tw\n"
        BS.writeFile (root </> "realdir" </> "garbage.json") "garbage"
        BS.writeFile (root </> "garbage.json") "garbage"
        TIO.writeFile (root </> "realdir" </> "noperm.json") (registry [])
        forM_ ["deep" </> "sib", "far" </> "sib", "far" </> "inner", "secret", "a", "allowed", "regs"] (createDirectoryIfMissing True . (root </>))
        BS.writeFile (root </> "deep" </> "sib" </> "which.txt") "lexical\n"
        BS.writeFile (root </> "far" </> "sib" </> "which.txt") "physical\n"
        BS.writeFile (root </> "secret" </> "s.txt") "secret\n"
        BS.writeFile (root </> "a" </> "who.txt") "A\n"
        unless onWindows $ do
          Dir.createDirectoryLink target (root </> "lnk")
          Dir.createDirectoryLink (root </> "realdir") (root </> "linkdir")
          Dir.createDirectoryLink (root </> "far" </> "inner") (root </> "deep" </> "l")
          Dir.createDirectoryLink (root </> "secret") (root </> "abs-link-secret")
          Dir.createFileLink (root </> "regs" </> "loop2") (root </> "regs" </> "loop1")
          Dir.createFileLink (root </> "regs" </> "loop1") (root </> "regs" </> "loop2")
        -- Written as it is, so the path keeps its .. for the fetch.
        TIO.writeFile (root </> "regs" </> "lexical.json") (registry [entry "lexical" ("{\"type\": \"path\", \"path\": " <> nixQuotedPath (pathValue (root </> "deep" </> "l") <> "/../sib") <> "}")])
        createDirectoryIfMissing True (root </> "config" </> "nix")
        createDirectoryIfMissing True (root </> "badconfig" </> "nix")
        createDirectoryIfMissing True (root </> "conf")
        BS.writeFile (fx </> "sub" </> "data.txt") "data\n"
        BS.writeFile (fx2 </> "sub" </> "data.txt") "data2\n"
        BS.writeFile archive (BL.toStrict (GZip.compress (Tar.write [tarDir "top", tarFile "top/f" "tarball\n"])))
        TIO.writeFile
          (root </> "config" </> "nix" </> "registry.json")
          ( registry
              [ entry "probe" (pathTo fx),
                entry "probe-tar" (tarballTo (fileUrl archive)),
                entry "probe-host" (tarballTo (localhostUrl archive)),
                entry "probe-hg" "{\"type\": \"hg\", \"url\": \"https://nova-nix.invalid/repo\"}",
                entry "probe-git" (gitTo (fileUrl repository) Nothing),
                entry "probe-git-pinned" (gitTo (fileUrl repository) (Just committedHash)),
                entry "probe-git-mispinned" (gitTo (fileUrl repository) (Just zeroHash)),
                entry "probe-git-held" (gitTo (fileUrl nothere) (Just committedHash)),
                entry "probe-named" ("{\"type\": \"tarball\", \"url\": " <> nixQuotedPath (fileUrl archive) <> ", \"name\": \"foo\"}")
              ]
          )
        TIO.writeFile (root </> "nch" </> "registry.json") (registry [entry "nchprobe" (pathTo fx)])
        TIO.writeFile (root </> "conf" </> "registry.json") (registry [entry "probe" (pathTo fx2), entry "sysprobe" (pathTo fx2)])
        TIO.writeFile (root </> "global.json") (registry [entry "gprobe" (pathTo fx), entry "gflake" (pathTo (root </> "gflake"))])
        Dir.createDirectoryIfMissing True (root </> "gflake")
        TIO.writeFile (root </> "gflake" </> "flake.nix") "{ outputs = { self }: { value = \"found\"; }; }"
        TIO.writeFile (root </> "badconfig" </> "nix" </> "registry.json") "{\"version\": 2, \"flakes\": ["
    )
    (forceRemoveIfExists root)
    $ do
      -- A store root that refers to another store object, written first.
      (_, referrerOut, _) <- runCLI "flake-registry =\n" [] ["--read-write-mode", "--expr", "builtins.toFile \"referrer\" \"${builtins.toFile \"referred\" \"referred\\n\"}\""]
      (_, referredOut, _) <- runCLI "flake-registry =\n" [] ["--expr", "builtins.toFile \"referred\" \"referred\\n\""]
      -- Why the host refuses a path that is not there, in its own words:
      -- strerror's, and on Windows the system's message for the error,
      -- which it writes in the user's language, so it is asked for.
      absentReason <-
        if onWindows
          then either (\(failure :: IOException) -> ioe_description failure) (const "the path is there") <$> try (Dir.pathIsSymbolicLink nothere)
          else pure "No such file or directory"
      let unquoted = concatMap (filter (/= '"')) . lines
          referrer = unquoted referrerOut
          referred = unquoted referredOut
      sequence
        [ prints "a flake ID is looked up in the user's registry before the system's" (readThrough "probe" "sub/data.txt") "\"data\\n\"",
          prints "a flake ID only the system's registry maps is found there" (readThrough "sysprobe" "sub/data.txt") "\"data2\\n\"",
          expectRunWith "the global registry flake-registry names by a path is read" ("flake-registry = " <> (root </> "global.json") <> "\n") [] (readThrough "gprobe" "sub/data.txt") (ExitSuccess, ["\"data\\n\""], []),
          expectRunWith "the global registry flake-registry names by a URL is downloaded" ("flake-registry = " <> fileUrl (root </> "global.json") <> "\n") [] (readThrough "gprobe" "sub/data.txt") (ExitSuccess, ["\"data\\n\""], []),
          expectRunWith "fetchTree looks a flake ID up in the global registry" ("flake-registry = " <> (root </> "global.json") <> "\n") [] ["--expr", "builtins.readFile \"${builtins.fetchTree \"flake:gprobe\"}/sub/data.txt\""] (ExitSuccess, ["\"data\\n\""], []),
          expectRunWith "getFlake looks a flake ID up in the registries" ("flake-registry = " <> (root </> "global.json") <> "\n") [] ["--expr", "(builtins.getFlake \"gflake\").value"] (ExitSuccess, ["\"found\""], []),
          expectRunWith "with use-registries off getFlake looks up no flake ID" ("flake-registry = " <> (root </> "global.json") <> "\nuse-registries = false\n") [] ["--expr", "builtins.getFlake \"gflake\""] (ExitFailure 1, [], ["error: 'flake:gflake' is an indirect flake reference, but registry lookups are not allowed"]),
          expectRun "fetchTree looks no flake ID up in the user's registry or the system's" ["--expr", "builtins.fetchTree \"flake:probe\""] (ExitFailure 1, [], ["error: cannot find flake 'flake:probe' in the flake registries"]),
          expectRun "a flake ID no registry holds is refused in upstream's words" ["-I", "p=flake:nope", "--expr", "<p>"] (ExitFailure 1, [], ["error: cannot find flake 'flake:nope' in the flake registries"]),
          prints "a flake a registry maps to a tarball is downloaded and unpacked" (readThrough "probe-tar" "f") "\"tarball\\n\"",
          -- The input is named by its URL before it is fetched, and the
          -- URL parser refuses a file URL whose authority names a host
          -- (parseURL in url.cc).
          expectRun
            "a tarball flake whose file URL names a host is refused as the URL parser refuses it"
            (readThrough "probe-host" "f")
            (ExitFailure 1, [], ["error: file:// URL '" <> localhostUrl archive <> "' has unexpected authority 'localhost'"]),
          expectThat
            "a Mercurial flake is refused, under the line naming the flake"
            "flake-registry =\n"
            []
            ["-I", "p=flake:probe-hg", "--expr", "<p>"]
            "the refusal"
            (underFetch "hg+https://nova-nix.invalid/repo" "nova-nix does not fetch Mercurial repositories"),
          prints "a flake a registry maps to a Git repository is fetched" (readThrough "probe-git" "g.txt") "\"committed\\n\"",
          prints "a flake reference's branch is the one a Git repository is fetched at" (readThrough "probe-git/other" "g.txt") "\"on the other branch\\n\"",
          prints "a Git repository whose tree is the one the registry's narHash names is fetched" (readThrough "probe-git-pinned" "g.txt") "\"committed\\n\"",
          expectThat
            "a Git repository whose tree is another than the registry's narHash names is refused, under the line naming the flake"
            "flake-registry =\n"
            []
            (readThrough "probe-git-mispinned" "g.txt")
            "the NAR hash mismatch"
            (underFetchExiting 102 ("git+" <> fileUrl repository) ("NAR hash mismatch in input 'git+" <> fileUrl repository <> "', expected '" <> zeroHash <> "' but got '" <> committedHash <> "'")),
          prints "a Git repository's tree that the store holds under the registry's narHash is taken with no fetch" (readThrough "probe-git-held" "g.txt") "\"committed\\n\"",
          expectRun "a flake reference's branch is set on what the registry maps it to, as upstream sets it" ["-I", "p=flake:probe/main", "--expr", "<p>"] (ExitFailure 1, [], ["error: don't know how to set branch/tag name of input '" <> pathUrl fx <> "' to 'main'"]),
          expectRunWith
            "a registry that does not parse is warned of with nlohmann's text, and holds nothing"
            "flake-registry =\n"
            [("XDG_CONFIG_HOME", root </> "badconfig")]
            ["-I", "p=flake:nope", "--expr", "<p>"]
            ( ExitFailure 1,
              [],
              [ "warning: cannot parse flake registry '" <> pathValue (root </> "badconfig" </> "nix" </> "registry.json") <> "': [json.exception.parse_error.101] parse error at line 1, column 27: syntax error while parsing value - unexpected end of input; expected '[', '{', or a literal",
                "error: cannot find flake 'flake:nope' in the flake registries"
              ]
            ),
          prints "under --restrict-eval a flake: root is resolved as evaluation starts and is readable" ("--restrict-eval" : readThrough "probe" "sub/data.txt") "\"data\\n\"",
          prints "under --restrict-eval a flake: root that resolves lets the evaluation start" ["--restrict-eval", "-I", "nixpkgs=flake:probe", "--expr", "1"] "1",
          prints "a URL entry is downloaded and unpacked" ["-I", "t=" <> fileUrl archive, "--expr", "builtins.readFile <t/f>"] "\"tarball\\n\"",
          -- The fetcher's URL parser warns of a query parameter with no
          -- value, which it drops, as upstream's does (parseURL in url.cc).
          -- Upstream warns each time it writes the input's URL, so how
          -- many times is not held to.
          expectThat
            "a URL entry's parse warns of a query parameter with no value, and the entry is downloaded"
            "flake-registry =\n"
            []
            ["-I", "t=" <> fileUrl archive <> "?foo", "--expr", "builtins.readFile <t/f>"]
            "the archive's file read, after the parser's warning"
            ( \case
                (ExitSuccess, ["\"tarball\\n\""], warnings@(_ : _)) -> all (== "warning: dubious URI query 'foo' is missing equal sign '=', ignoring") warnings
                _ -> False
            ),
          -- The tarball fetcher parses the URL before it reads anything
          -- (downloadTarball_ in tarball.cc), so the entry is not
          -- downloaded, though the archive is there, and is then looked
          -- for as a path.
          expectRun
            "a URL entry whose file URL names a host is not downloaded"
            ["-I", "t=" <> localhostUrl archive, "--expr", "builtins.readFile <t/f>"]
            ( ExitFailure 1,
              [],
              [ "warning: Nix search path entry '" <> localhostUrl archive <> "' cannot be downloaded, ignoring",
                "warning: Nix search path entry '" <> localhostUrl archive <> "' does not exist, ignoring",
                "error: file 't/f' was not found in the Nix search path (add it using $NIX_PATH or -I)"
              ]
            ),
          runTestM "CLI under --restrict-eval a downloaded root is not readable, as upstream does not allow it" $ do
            (code, out, err) <- runCLI "flake-registry =\n" [] ["--restrict-eval", "-I", "t=" <> fileUrl archive, "--expr", "builtins.readFile <t/f>"]
            pure $ case (code, lines out, lines err) of
              (ExitFailure 1, [], [refusal])
                | "error: access to absolute path '/nix/store/" `isPrefixOf` refusal && "-source/f' is forbidden in restricted mode" `isSuffixOf` refusal -> Pass
              other -> Fail ("expected the downloaded root refused, got " <> T.pack (show other)),
          prints "each -I value is one entry" ["--strict", "-I", "n=flake:github:NixOS/nixpkgs", "-I", "a:b", "--expr", "map (entry: entry.prefix + \"=\" + entry.path) builtins.nixPath"] ("[ " <> unwords (map show (["n=flake:github:NixOS/nixpkgs", "=a:b"] ++ hostEntries)) <> " ]"),
          prints "under --restrict-eval a store root allows the closure the store reports" ["--restrict-eval", "-I", "r=" <> referrer, "--expr", "builtins.readFile \"" <> referred <> "\""] "\"referred\\n\"",
          expectRun
            "under --restrict-eval a root in the store directory that names no store path fails the start in upstream's words"
            ["--restrict-eval", "-I", "r=/nix/store/short", "--expr", "1"]
            (ExitFailure 1, [], ["error: 'short' is too short to be a valid store path basename"]),
          prints "under --restrict-eval the store directory itself is a root" ["--restrict-eval", "-I", "r=/nix/store", "--expr", "1"] "1",
          -- A path flake, as upstream's path input fetches one.
          expectThat
            "a relative path flake is refused in upstream's words under the input's line"
            "flake-registry =\n"
            []
            ["-I", "p=flake:path:user", "--expr", "<p>"]
            "the relative path refused"
            (underFetch "path:user" "cannot fetch input 'path:user' because it uses a relative path"),
          expectThat
            "a path flake that is not there is refused in upstream's words under the input's line"
            "flake-registry =\n"
            []
            ["-I", "p=flake:" <> pathUrl nothere, "--expr", "<p>"]
            "the missing path refused"
            (underFetch (pathUrl nothere) ("opening file \"" <> pathValue nothere <> "\": " <> absentReason)),
          runTestM "CLI a path flake below a symlink loop is refused as upstream refuses the open of the directory above it" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                let below = root </> "regs" </> "loop1" </> "x"
                (code, out, err) <- runCLI "flake-registry =\n" [] ["-I", "p=flake:" <> pathUrl below, "--expr", "<p>"]
                let result = (code, lines out, lines err)
                    refusal = "opening \"" <> pathValue below <> "\": Too many levels of symbolic links"
                pure (if underFetch (pathUrl below) refusal result then Pass else Fail ("expected the loop refused, got " <> T.pack (show result))),
          runTestM "CLI a path flake that names a symlink is archived as the link, its target then read from the host" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                (shownCode, shownOut, shownErr) <- runCLI "flake-registry =\n" [] ["-I", "p=flake:" <> pathUrl (root </> "lnk"), "--expr", "toString <p>"]
                (readCode, readOut, readErr) <- runCLI "flake-registry =\n" [] ["--restrict-eval", "-I", "p=flake:" <> pathUrl (root </> "lnk"), "--expr", "builtins.readFile <p/who.txt>"]
                pure
                  ( assertEqual
                      "link"
                      ( (ExitSuccess, ["\"" <> pathValue target <> "\""], []),
                        (ExitFailure 1, [], ["error: access to absolute path '" <> pathValue (target </> "who.txt") <> "' is forbidden in restricted mode"])
                      )
                      ((shownCode, lines shownOut, lines shownErr), (readCode, lines readOut, lines readErr))
                  ),
          runTestM "CLI a path flake in the host's store directory is read from the host, whatever store the evaluation uses" $ do
            hostStore <- doesDirectoryExist "/nix/store"
            listed <- if hostStore then Dir.listDirectory "/nix/store" else pure []
            case filter (".drv" `isSuffixOf`) listed of
              [] -> skipping "no host store holds a derivation to read"
              drv : _ -> do
                let hostPath = "/nix/store/" <> drv
                bytes <- BS.readFile hostPath
                (code, out, err) <- runCLI "flake-registry =\n" [] ["-I", "p=flake:path:" <> hostPath, "--expr", "builtins.hashFile \"sha256\" <p>"]
                pure (assertEqual "host" (ExitSuccess, ["\"" <> T.unpack (Hash.bytesToHexText (sha256Digest bytes)) <> "\""], []) (code, lines out, lines err)),
          -- A file flake, as upstream's file input fetches one.
          prints "a flake: entry's file URL names a file, downloaded into the store" ["-I", "p=flake:" <> fileUrl plain, "--expr", "builtins.readFile <p>"] "\"hello\\n\"",
          expectThat
            "a file flake held to a narHash it does not have is refused under the input's line"
            "flake-registry =\n"
            []
            ["-I", "p=flake:" <> fileUrl plain <> zeroPin, "--expr", "<p>"]
            "the NAR hash mismatch"
            ( \case
                (ExitFailure 102, [], ["error:", traceLine, "", mismatch]) ->
                  "while fetching the input '" `isInfixOf` traceLine
                    && "       error: NAR hash mismatch in input '" `isPrefixOf` mismatch
                    && ("', expected '" <> zeroHash <> "' but got 'sha256-HDfQGvQL4ugGkd48w99EN3ppmvuxfGjwgJZLL9Bx/BM='") `isSuffixOf` mismatch
                _ -> False
            ),
          expectThat
            "a tarball flake held to a narHash it does not have is refused under the input's line"
            "flake-registry =\n"
            []
            ["-I", "p=flake:" <> fileUrl archive <> zeroPin, "--expr", "<p>"]
            "the NAR hash mismatch"
            ( \case
                (ExitFailure 102, [], ["error:", traceLine, "", mismatch]) ->
                  "while fetching the input '" `isInfixOf` traceLine
                    && "       error: NAR hash mismatch in input '" `isPrefixOf` mismatch
                    && ("', expected '" <> zeroHash <> "' but got 'sha256-") `isInfixOf` mismatch
                _ -> False
            ),
          expectThat
            "a tarball flake is stored under the name its input gives"
            "flake-registry =\n"
            []
            ["-I", "p=flake:probe-named", "--expr", "toString <p>"]
            "a store path named foo"
            (\case (ExitSuccess, [shown], []) -> "-foo\"" `isSuffixOf` shown; _ -> False),
          -- Registries.
          expectRunWith "the user's registry is registry.json in NIX_CONFIG_HOME when that is set" "flake-registry =\n" [("NIX_CONFIG_HOME", root </> "nch")] (readThrough "nchprobe" "sub/data.txt") (ExitSuccess, ["\"data\\n\""], []),
          expectRunWith
            "a registry that is a directory is warned of in upstream's words, and holds nothing"
            ("flake-registry = " <> (root </> "regdir") <> "\n")
            []
            lookupNope
            (ExitFailure 1, [], ["warning: cannot read flake registry '" <> pathValue (root </> "regdir") <> "': error: file '" <> pathValue (root </> "regdir") <> "' is not a regular file", cannotFindNope]),
          runTestM "CLI a registry that cannot be opened is warned of in upstream's words, and holds nothing" $
            if onWindows
              then skipping "the permissions the case takes away are POSIX's"
              else do
                let file = root </> "realdir" </> "noperm.json"
                Dir.setPermissions file Dir.emptyPermissions
                readable <- either (\(_ :: IOException) -> False) (const True) <$> try (BS.readFile file)
                result <- runCLI ("flake-registry = " <> file <> "\n") [] lookupNope
                Dir.setPermissions file (Dir.setOwnerReadable True (Dir.setOwnerWritable True Dir.emptyPermissions))
                if readable
                  then skipping "the user reads a file whatever its permissions"
                  else pure (assertEqual "unreadable" (ExitFailure 1, [], ["warning: cannot read flake registry '" <> file <> "': error: opening '" <> file <> "': Permission denied", cannotFindNope]) (case result of (code, out, err) -> (code, lines out, lines err))),
          runTestM "CLI a registry is named by its path with every symlink resolved" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                (code, out, err) <- runCLI ("flake-registry = " <> (root </> "linkdir" </> "garbage.json") <> "\n") [] lookupNope
                pure
                  ( assertEqual
                      "named"
                      (ExitFailure 1, [], ["warning: cannot parse flake registry '" <> (root </> "realdir" </> "garbage.json") <> "': [json.exception.parse_error.101] parse error at line 1, column 1: syntax error while parsing value - invalid literal; last read: 'g'", cannotFindNope])
                      (code, lines out, lines err)
                  ),
          expectThat
            "a global registry downloaded that is no registry is warned of, and holds nothing"
            ("flake-registry = " <> fileUrl (root </> "garbage.json") <> "\n")
            []
            lookupNope
            "the parse warning, then the lookup's refusal"
            ( \case
                (ExitFailure 1, [], [warning, refusal]) ->
                  "warning: cannot parse flake registry '" `isPrefixOf` warning
                    && "': [json.exception.parse_error.101] parse error at line 1, column 1: syntax error while parsing value - invalid literal; last read: 'g'" `isSuffixOf` warning
                    && refusal == cannotFindNope
                _ -> False
            ),
          expectThat
            "a global registry whose download fails fails the lookup"
            ("flake-registry = " <> fileUrl (root </> "absent.json") <> "\n")
            []
            lookupNope
            "a failure naming the URL"
            (\case (ExitFailure 1, [], failure) -> any ("absent.json" `isInfixOf`) failure; _ -> False),
          expectRunWith "a global registry whose download would fail is not downloaded when no lookup needs it" ("flake-registry = " <> fileUrl (root </> "absent.json") <> "\n") [] ["--expr", "1"] (ExitSuccess, ["1"], []),
          expectRunWith
            "flake-registry set while flakes is off is ignored with upstream's warning"
            "flake-registry = /nova-nix-test-registry.json\nexperimental-features =\n"
            []
            ["--expr", "1"]
            (ExitSuccess, ["1"], ["warning: Ignoring setting 'flake-registry' because experimental feature 'flakes' is not enabled"]),
          expectRunWith
            "use-registries set while flakes is off is ignored with a warning"
            "use-registries = false\nexperimental-features =\n"
            []
            ["--expr", "1"]
            (ExitSuccess, ["1"], ["warning: Ignoring setting 'use-registries' because experimental feature 'flakes' is not enabled"]),
          expectRunWith
            "the warnings applying the settings give come as upstream gives them, a flag's after the configuration's"
            "experimental-features = bogus\nflake-registry = /nova-nix-test-registry.json\n"
            []
            ["--extra-experimental-features", "bogus2", "--expr", "1"]
            (ExitSuccess, ["1"], ["warning: unknown experimental feature 'bogus'", "warning: Ignoring setting 'flake-registry' because experimental feature 'flakes' is not enabled", "warning: unknown experimental feature 'bogus2'"]),
          -- A path flake's path is canonical lexically before anything is
          -- read, as upstream's path input makes it.
          prints "a path flake's .. is taken lexically" ["-I", "p=flake:" <> pathUrl (root </> "far") <> "/../a", "--expr", "builtins.readFile <p/who.txt>"] "\"A\\n\"",
          prints "a path flake's .. past a directory that is not there is taken lexically" ["-I", "p=flake:" <> pathUrl (root </> "nonexistent") <> "/../a", "--expr", "builtins.readFile <p/who.txt>"] "\"A\\n\"",
          prints "a path flake's trailing separator is dropped, so a file is a file" ["-I", "p=flake:" <> pathUrl (root </> "a" </> "who.txt") <> "/", "--expr", "builtins.readFile <p>"] "\"A\\n\"",
          expectThat
            "a path flake that is not there is named by its lexical path"
            "flake-registry =\n"
            []
            ["-I", "p=flake:" <> pathUrl (root </> "deep") <> "/../nothere/", "--expr", "<p>"]
            "the lexical path named"
            -- The input is shown as upstream writes its URL, the trailing
            -- separator an empty segment.
            (underFetch (pathUrl (root </> "deep") <> "/../nothere//") ("opening file \"" <> pathValue nothere <> "\": " <> absentReason)),
          runTestM "CLI a path flake's .. after a symlink is taken lexically, in each spelling and through a registry, restricted or not" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                let viaLink = pathValue (root </> "deep" </> "l") <> "/../sib"
                    readWhich args = (\(code, out, err) -> (code, lines out, lines err)) <$> runCLI "flake-registry = " [] (args ++ ["--expr", "builtins.readFile <p/which.txt>"])
                results <-
                  sequence
                    [ readWhich ["-I", "p=flake:path:" <> viaLink],
                      readWhich ["-I", "p=flake:" <> viaLink],
                      (\(code, out, err) -> (code, lines out, lines err)) <$> runCLI ("flake-registry = " <> (root </> "regs" </> "lexical.json") <> "\n") [] ["-I", "p=flake:lexical", "--expr", "builtins.readFile <p/which.txt>"],
                      readWhich ["--restrict-eval", "-I", "p=flake:path:" <> viaLink]
                    ]
                pure (assertEqual "lexical" (replicate 4 (ExitSuccess, ["\"lexical\\n\""], [])) results),
          runTestM "CLI a path flake through a symlink with a trailing separator archives the link, so its target is read from the host and a restricted read is refused" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                let linked = "p=flake:" <> pathUrl (root </> "abs-link-secret") <> "/"
                (shownCode, shownOut, shownErr) <- runCLI "flake-registry =\n" [] ["-I", linked, "--expr", "toString <p>"]
                (readCode, readOut, readErr) <- runCLI "flake-registry =\n" [] ["--restrict-eval", "-I", "a=" <> (root </> "allowed"), "-I", linked, "--expr", "builtins.readFile <p/s.txt>"]
                pure
                  ( assertEqual
                      "link"
                      ( (ExitSuccess, ["\"" <> pathValue (root </> "secret") <> "\""], []),
                        (ExitFailure 1, [], ["error: access to absolute path '" <> pathValue (root </> "secret" </> "s.txt") <> "' is forbidden in restricted mode"])
                      )
                      ((shownCode, lines shownOut, lines shownErr), (readCode, lines readOut, lines readErr))
                  ),
          runTestM "CLI a registry that is a device is warned of as no regular file, and holds nothing" $
            if onWindows
              then skipping "Windows has no /dev/null"
              else do
                (code, out, err) <- runCLI "flake-registry = /dev/null\n" [] lookupNope
                pure (assertEqual "device" (ExitFailure 1, [], ["warning: cannot read flake registry '/dev/null': error: file '/dev/null' is not a regular file", cannotFindNope]) (code, lines out, lines err)),
          runTestM "CLI a registry path in a symlink loop fails the lookup in upstream's words, and a run that looks nothing up" $
            if onWindows
              then skipping "a link needs symlink privilege"
              else do
                let looped = root </> "regs" </> "loop1"
                (code, out, err) <- runCLI ("flake-registry = " <> looped <> "\n") [] lookupNope
                (quietCode, quietOut, quietErr) <- runCLI ("flake-registry = " <> looped <> "\n") [] ["--expr", "1"]
                pure
                  ( assertEqual
                      "loop"
                      ((ExitFailure 1, [], ["error: infinite symlink recursion in path '" <> pathValue looped <> "'"]), (ExitSuccess, ["1"], []))
                      ((code, lines out, lines err), (quietCode, lines quietOut, lines quietErr))
                  )
        ]

-- | The eval result through the binary: stdout carries the printer's bytes
-- and a bare newline, with no text encoding or newline translation between.
testResultPrinterCLI :: IO [Bool]
testResultPrinterCLI = do
  putStrLn "cli/eval-result"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-result"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let file = root </> "latin1"
      notUtf8 = "a" <> BS.singleton 0xfc <> "b"
      -- A string, as in testEvalPolicyCLI: a drive-letter path is no
      -- path literal.
      fileString = T.unpack (canonPathValue (T.pack file))
      isolated =
        ("XDG_CONFIG_HOME", root </> "config")
          : filter (\(key, _) -> key `notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) ambient
      cliProcess args = (Proc.proc "cabal" (["run", "-v0", "exe:nova-nix", "--"] ++ args)) {Proc.env = Just isolated, Proc.std_out = Proc.CreatePipe}
      printsThrough label args expected = runTestM label (Proc.withCreateProcess (cliProcess args) (checkPrinted label expected))
      -- The binary's heap is capped for a derivation, which holds itself:
      -- an eval that forgets what it has entered then exhausts the cap
      -- and fails, where it would run until the machine had no memory
      -- left.  The eval needs a few megabytes.  The cap is the runtime's
      -- option, which it reads from GHCRTS alone, so the binary runs by
      -- its path: cabal, a GHC program too, would take the cap itself.
      cappedProcess args = (Proc.proc exe args) {Proc.env = Just (("GHCRTS", "-M64m") : filter ((/= "GHCRTS") . fst) isolated), Proc.std_out = Proc.CreatePipe}
      printsCapped label args expected = runTestM label (Proc.withCreateProcess (cappedProcess args) (checkPrinted label expected))
      checkPrinted label expected _ stdoutPipe _ process = case stdoutPipe of
        Nothing -> pure (Fail "no stdout pipe")
        Just out -> do
          printed <- BS.hGetContents out
          code <- Proc.waitForProcess process
          pure $ case code of
            ExitSuccess -> assertEqual label expected printed
            ExitFailure _ -> Fail ("CLI: " <> T.pack (show code))
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root >> BS.writeFile file notUtf8)
    (forceRemoveIfExists root)
    $ sequence
      [ printsThrough "CLI eval writes a string's bytes and a bare newline" ["eval", "--expr", "builtins.readFile \"" ++ fileString ++ "\""] ("\"" <> notUtf8 <> "\"\n"),
        -- The runtime takes no +RTS ... -RTS from the command line, so the
        -- words reach the parser, which reads the first as an attribute path
        -- and refuses the flag after it; the runtime reads GHCRTS instead.
        runTestM "+RTS ... -RTS on the command line is the program's, not the runtime's" $ do
          (code, _, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe ["eval", "--expr", "1", "+RTS", "-s", "-RTS"]) {Proc.env = Just isolated}) ""
          pure (assertEqual "refused" (ExitFailure 1, ["unknown eval flag: -s"]) (code, lines (filter (/= '\r') err))),
        printsCapped
          "CLI eval prints a derivation once and its output as repeated"
          ["eval", "--expr", T.unpack selfHoldingDerivation]
          (TE.encodeUtf8 selfHoldingPrinted <> "\n"),
        printsCapped
          "CLI eval --strict prints a derivation, its outputs in all and out as repeated"
          ["eval", "--strict", "--expr", T.unpack selfHoldingDerivation]
          (TE.encodeUtf8 selfHoldingPrintedStrict <> "\n"),
        -- A cap the evaluation needs many times over ends the binary, run
        -- by its path, in the runtime's report, whose advice is the
        -- variable nova-nix's runtime reads its options from.
        runTestM "CLI a run that exhausts the heap cap GHCRTS sets says which cap it hit and that GHCRTS=-M<size> raises it" $ do
          let exhausting = (Proc.proc exe ["eval", "--expr", "builtins.length (builtins.genList (x: toString x) 2000000)"]) {Proc.env = Just (("GHCRTS", "-M16m") : filter ((/= "GHCRTS") . fst) isolated)}
          (code, _, err) <- Proc.readCreateProcessWithExitCode exhausting ""
          -- Each line after the program's name, which on Windows ends in
          -- .exe.
          let said = map (dropWhile (== ' ') . drop 1 . dropWhile (/= ':')) (lines (filter (/= '\r') err))
          pure (assertEqual "status and report" (ExitFailure 251, ["Heap exhausted;", "Current maximum heap size is 16777216 bytes (16 MB).", "Use `GHCRTS=-M<size>' to increase it."]) (code, said)),
        -- stderr is a pipe here, so whether a message keeps its colour is
        -- the variables' to say, as upstream's logger reads them
        -- (shouldANSI in terminal.cc at 2.36.0).
        runTestM "CLI stderr keeps a message's colour where CLICOLOR_FORCE or FORCE_COLOR is set, whatever its value, and never while NO_COLOR or NOCOLOR is" $ do
          let colourVariables = ["NO_COLOR", "NOCOLOR", "CLICOLOR_FORCE", "FORCE_COLOR"]
              traced set = do
                let tracing = (Proc.proc exe ["eval", "--expr", "builtins.trace (builtins.fromJSON \"\\\"\\\\u001b[1mx\\\\u001b[0m\\\"\") null"]) {Proc.env = Just (set ++ filter ((`notElem` colourVariables) . fst) isolated)}
                (_, _, err) <- Proc.readCreateProcessWithExitCode tracing ""
                pure (lines (filter (/= '\r') err))
              coloured = ["trace: \ESC[1mx\ESC[0m"]
              plain = ["trace: x"]
          outcomes <- traverse traced [[], [("FORCE_COLOR", "1")], [("CLICOLOR_FORCE", "")], [("FORCE_COLOR", "1"), ("NO_COLOR", "")], [("CLICOLOR_FORCE", "1"), ("NOCOLOR", "1")]]
          pure (assertEqual "stderr" [plain, coloured, coloured, plain, plain] outcomes)
      ]

-- | The user's @nix.conf@ in @NIX_CONFIG_HOME@, as upstream 2.36.0 reads
-- it: the file there is read in place of the XDG config home's, the XDG
-- config home's is read when the variable is unset, and an empty one
-- names @nix.conf@ in the working directory.  The environment
-- 'isolatedStoreEnvironment' gives reads no user nix.conf at all, so a
-- test does not see the settings of whoever runs the suite.  @pure-eval@
-- in the file read is what each run sees.  Every place a run reads a
-- config file from is under the test's root, the home and @ZDOTDIR@
-- included, so the binary is found by @cabal@ first and run by its path.
testNixConfigHomeCLI :: IO [Bool]
testNixConfigHomeCLI = do
  putStrLn "cli/nix-config-home"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-nix-config-home"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let home = root </> "home"
      pureConf dir = createDirectoryIfMissing True dir >> BS.writeFile (dir </> "nix.conf") "pure-eval = true\n"
      isolatedNames = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS", "HOME", "USERPROFILE", "APPDATA", "ZDOTDIR"]
      environment configHome nixConfigHome =
        [ ("HOME", home),
          ("USERPROFILE", home),
          ("ZDOTDIR", home),
          ("APPDATA", configHome),
          ("XDG_CONFIG_HOME", configHome),
          ("XDG_CONFIG_DIRS", root </> "xdg-dirs"),
          ("NIX_CONF_DIR", root </> "system")
        ]
          ++ [("NIX_CONFIG_HOME", dir) | Just dir <- [nixConfigHome]]
          ++ filter ((`notElem` isolatedNames) . fst) ambient
      -- The isolated environment, its user file list kept, with the XDG
      -- config home moved.
      isolated configHome = environment configHome Nothing ++ filter ((== "NIX_USER_CONF_FILES") . fst) ambient
      expect label expected cwd configHome nixConfigHome = expectIn label expected cwd (environment configHome nixConfigHome)
      -- What @builtins ? currentSystem@ prints: false under pure-eval.
      expectIn label expected cwd given = runTestM label $ do
        (code, out, err) <-
          Proc.readCreateProcessWithExitCode
            ((Proc.proc exe ["eval", "--expr", "builtins ? currentSystem"]) {Proc.env = Just given, Proc.cwd = Just cwd})
            ""
        pure $ case (code, lines out) of
          (ExitSuccess, line : _) -> assertEqual label expected line
          _ -> Fail ("CLI: " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err)
      work = root </> "work"
      plainHome = root </> "xdg-plain"
      pureHome = root </> "xdg-pure"
      nixHome = root </> "nix-home"
      emptyNixHome = root </> "nix-home-empty"
      pureWork = root </> "pure-work"
  bracket_
    ( do
        forceRemoveIfExists root
        mapM_ (createDirectoryIfMissing True) [home, work, plainHome, emptyNixHome]
        pureConf nixHome
        pureConf (pureHome </> "nix")
        pureConf pureWork
    )
    (forceRemoveIfExists root)
    $ sequence
      [ expect "NIX_CONFIG_HOME's nix.conf is read" "false" work plainHome (Just nixHome),
        expect "with NIX_CONFIG_HOME unset, a nix.conf in the directory it would name is not read" "true" work plainHome Nothing,
        expect "with NIX_CONFIG_HOME unset, the XDG config home's nix.conf is read" "false" work pureHome Nothing,
        expect "NIX_CONFIG_HOME takes the XDG config home's place" "true" work pureHome (Just emptyNixHome),
        expect "an empty NIX_CONFIG_HOME names nix.conf in the working directory" "false" pureWork plainHome (Just ""),
        expectIn "a test's isolated environment reads no nix.conf from the XDG config home" "true" work (isolated pureHome)
      ]

-- | nix.conf bytes through the binary: an include target, the
-- system directory and NIX_CONFIG reach the file system and the settings
-- as the bytes they hold.  Each case reads whether pure-eval came on,
-- which hides currentSystem.  A name that is not UTF-8 exists only on a
-- volume that holds one, so a case needing such a name makes it first
-- and skips, with the reason, where the temp volume refuses it: APFS
-- refuses the name, and HFS+ holds it but opens no path beneath a
-- directory so named.  A Windows name or variable is UTF-16 and holds no
-- such byte at all.  The decoy cases need no such name: a file named by
-- U+FFFD's UTF-8, which a lossy decode of the byte would open instead,
-- must stay unread, as it does under nix-instantiate 2.33.2.
testConfigBytesCLI :: IO [Bool]
testConfigBytesCLI = do
  putStrLn "cli/config-bytes"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nova-nix-test-cli-config-bytes"
  ambient <- isolatedStoreEnvironment root
  let confDir = root </> "etc"
      noConfDir = root </> "none"
      configVars = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "XDG_CONFIG_DIRS"]
      -- An empty NIX_USER_CONF_FILES names no user files, so only the
      -- system file under NIX_CONF_DIR and NIX_CONFIG are read.
      runCLI dir nixConfig =
        Proc.readCreateProcessWithExitCode
          ( (Proc.proc "cabal" ["run", "-v0", "exe:nova-nix", "--", "eval", "--expr", "builtins ? currentSystem"])
              { Proc.env = Just (("NIX_CONF_DIR", dir) : ("NIX_USER_CONF_FILES", "") : ("NIX_CONFIG", nixConfig) : filter ((`notElem` configVars) . fst) ambient)
              }
          )
          ""
      expectAnswer label expected dir nixConfig = do
        (code, out, err) <- runCLI dir nixConfig
        pure $ case (code, lines out) of
          (ExitSuccess, line : _) -> assertEqual label expected line
          _ -> Fail ("CLI: " <> T.pack (show code) <> "; stdout=" <> T.pack out <> "; stderr=" <> T.pack err)
      expectPure label = expectAnswer label "false"
      expectImpure label = expectAnswer label "true"
      expectRefusal nixConfig needle = do
        (code, _, err) <- runCLI noConfDir nixConfig
        pure $
          if code /= ExitSuccess && needle `T.isInfixOf` T.pack err
            then Pass
            else Fail ("expected a failure mentioning " <> needle <> ", got " <> T.pack (show (code, err)))
      -- A case whose name or value holds bytes, spelled as the
      -- platform's strings carry them.
      spelledCase label bytes check = do
        spelled <- envSpelling bytes
        case spelled of
          Nothing -> True <$ putStrLn ("  SKIP  " <> T.unpack label <> ": a Windows name or variable cannot hold a byte with no UTF-8 reading")
          Just spelling -> check spelling
      envCase label bytes check = spelledCase label bytes (runTestM label . check)
      -- A case over a file whose name holds bytes, made before the case
      -- runs and skipped where the temp volume refuses it.
      -- A decoy's name is UTF-8, which every volume holds.
      decoyCase label bytes make check = spelledCase label bytes $ \name -> make name >> runTestM label (check name)
      fileCase label bytes make check = spelledCase label bytes $ \name -> do
        made <- try (make name)
        case made of
          -- The error string alone: the path in the full message holds
          -- the very byte stdout's encoding cannot write.
          Left (err :: IOException) -> True <$ putStrLn ("  SKIP  " <> T.unpack label <> ": the temp volume cannot hold a name that is not UTF-8 (" <> ioeGetErrorString err <> ")")
          Right () -> runTestM label (check name)
      latin1 = "caf\xE9" :: BS.ByteString
      -- The name a lossy decode of latin1 spells: U+FFFD's UTF-8.
      decoy = "caf\xEF\xBF\xBD" :: BS.ByteString
      decoyDir = root </> "decoy"
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True confDir >> createDirectoryIfMissing True decoyDir)
    (forceRemoveIfExists root)
    $ sequence
      [ fileCase
          "CLI an include target with no UTF-8 reading opens the file it names"
          (latin1 <> ".conf")
          ( \name -> do
              BS.writeFile (confDir </> name) "pure-eval = true\n"
              BS.writeFile (confDir </> "nix.conf") ("include " <> latin1 <> ".conf\n")
          )
          (const (expectPure "include-bytes" confDir "")),
        fileCase
          "CLI a NIX_CONF_DIR holding a byte with no UTF-8 reading names the system file"
          latin1
          ( \name -> do
              createDirectoryIfMissing True (root </> name)
              BS.writeFile (root </> name </> "nix.conf") "pure-eval = true\n"
          )
          (\name -> expectPure "conf-dir-bytes" (root </> name) ""),
        decoyCase
          "CLI an !include target with no UTF-8 reading leaves the U+FFFD-named file unread"
          (decoy <> ".conf")
          ( \name -> do
              BS.writeFile (decoyDir </> name) "pure-eval = true\n"
              BS.writeFile (decoyDir </> "nix.conf") ("!include " <> latin1 <> ".conf\n")
          )
          (const (expectImpure "include-decoy" decoyDir "")),
        spelledCase "CLI a NIX_CONF_DIR holding such a byte leaves the U+FFFD-named directory unread" latin1 $ \confName ->
          decoyCase
            "CLI a NIX_CONF_DIR holding such a byte leaves the U+FFFD-named directory unread"
            decoy
            ( \name -> do
                createDirectoryIfMissing True (decoyDir </> name)
                BS.writeFile (decoyDir </> name </> "nix.conf") "pure-eval = true\n"
            )
            (const (expectImpure "conf-dir-decoy" (decoyDir </> confName) "")),
        envCase
          "CLI NIX_CONFIG holding such a byte in a comment and an unknown setting applies the rest"
          ("max-jobs = " <> latin1 <> "\npure-eval = true # " <> latin1 <> "\n")
          (expectPure "env-bytes-ignored" noConfDir),
        envCase
          "CLI NIX_CONFIG holding such a byte in a list setting is refused"
          ("pure-eval = true\nextra-substituters = https://" <> latin1 <> ".example\n")
          (`expectRefusal` "setting 'substituters' has invalid value"),
        envCase
          "CLI a Boolean ending in a no-break space is invalid, as upstream splits the line"
          "pure-eval = true\xC2\xA0\n"
          (`expectRefusal` "Boolean setting 'pure-eval' has invalid value")
      ]

-- ---------------------------------------------------------------------------
-- Tests: which store a command uses
-- ---------------------------------------------------------------------------

-- | A daemon the suite's binary runs for a test, serving a store of its
-- own in the directory it is given, trusting every client or none as the
-- flag says, until the test is done.  The test is given the address the
-- daemon listens at; a daemon that does not listen is a failure, with
-- what it said.
withDaemonProcess :: FilePath -> [(String, String)] -> FilePath -> String -> (String -> IO a) -> IO (Either Text a)
withDaemonProcess = withDaemonFlagged []

-- | 'withDaemonProcess' for a daemon that is run with flags before its
-- command's name.
withDaemonFlagged :: [String] -> FilePath -> [(String, String)] -> FilePath -> String -> (String -> IO a) -> IO (Either Text a)
withDaemonFlagged flags exe environment dir trustFlag test =
  withListeningDaemonFlagged flags exe environment dir trustFlag $ \address daemon -> do
    result <- test address
    Proc.terminateProcess daemon
    _ <- Proc.waitForProcess daemon
    pure result

-- | Where a daemon 'withListeningDaemon' runs in a directory writes what
-- it says, on stdout and stderr both.
daemonLog :: FilePath -> FilePath
daemonLog dir = dir </> "daemon.log"

-- | A daemon the suite's binary runs, as 'withDaemonProcess' runs one,
-- given to the action with the address it listens at once it listens.
-- The action stops it; one it leaves running is ended as the action
-- returns.  A daemon that does not listen is a failure, with what it
-- said ('daemonLog').
withListeningDaemon :: FilePath -> [(String, String)] -> FilePath -> String -> (String -> Proc.ProcessHandle -> IO a) -> IO (Either Text a)
withListeningDaemon = withListeningDaemonFlagged []

-- | 'withListeningDaemon' for a daemon that is run with flags before its
-- command's name.
withListeningDaemonFlagged :: [String] -> FilePath -> [(String, String)] -> FilePath -> String -> (String -> Proc.ProcessHandle -> IO a) -> IO (Either Text a)
withListeningDaemonFlagged flags exe environment dir trustFlag action = do
  createDirectoryIfMissing True dir
  address <- daemonAddress dir
  case address of
    Nothing -> pure (Left "the daemon's address has no spelling as bytes")
    Just bytes ->
      withBinaryFile logFile WriteMode $ \logHandle ->
        Proc.withCreateProcess (daemonProcess (BS8.unpack bytes) logHandle) $ \_ _ _ daemon -> do
          _ <- waitUntilWithin startWaitMicros (settled daemon bytes)
          listening <- (== AddressPresent) <$> addressPresence bytes
          if listening
            then Right <$> action (BS8.unpack bytes) daemon
            else do
              said <- BS.readFile logFile
              pure (Left ("the daemon did not listen: " <> TE.decodeUtf8Lenient said))
  where
    logFile = daemonLog dir
    daemonProcess address logHandle =
      (Proc.proc exe (flags ++ ["daemon", "--store", dir </> "store", "--socket-path", address, trustFlag]))
        { Proc.env = Just environment,
          Proc.std_out = Proc.UseHandle logHandle,
          Proc.std_err = Proc.UseHandle logHandle
        }
    -- Listening, or gone: either ends the wait.
    settled daemon bytes = do
      exited <- isJust <$> Proc.getProcessExitCode daemon
      present <- (== AddressPresent) <$> addressPresence bytes
      pure (exited || present)

-- | The limits on a builder's time through the real CLI: a build past
-- @--timeout@, past @--max-silent-time@ or past the @timeout@ setting
-- fails with upstream's message and status 101, as @nix-build@'s does;
-- through a daemon, which the client sends both limits, it fails with the
-- daemon's message and status 1, as upstream's client reports its
-- daemon's failure.  The daemon trusts the client, as a Windows daemon
-- runs a builder only for one it trusts.  Each builder ends by itself well
-- after its limit, so a limit that is not kept fails its test rather than
-- holding the suite.
testBuildTimeoutsCLI :: IO [Bool]
testBuildTimeoutsCLI = withTestShell $ \shell -> do
  putStrLn "cli/build-timeouts"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nn-bt"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let environment config =
        ("NIX_CONFIG", noCachesConfig <> "sandbox = false\n" <> config)
          : ("XDG_CONFIG_HOME", root </> "config")
          : filter ((`notElem` ["NIX_CONFIG", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME"]) . fst) ambient
      -- How a build ended: its status and the last line it wrote on stderr.
      run config args = do
        (code, _, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe args) {Proc.env = Just (environment config)}) ""
        pure (code, listToMaybe (reverse (filter (not . null) (lines (filter (/= '\r') err)))))
      -- A derivation of its own name whose builder writes nothing for ten
      -- seconds, or for the seconds given.
      silent = sleeping 10
      sleeping seconds name =
        T.unpack
          ( "derivation { name = \""
              <> name
              <> "\"; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; args = [ \"-c\" \"sleep "
              <> T.pack (show (seconds :: Int))
              <> "; echo built > $out\" ]; "
              <> hostToolsAttrs
              <> "}"
          )
      built config store flags name = run config (["build", "--no-out-link", "--store", store] ++ flags ++ ["--expr", silent name])
      timedOut = Just "error: timed out after 1 seconds"
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( sequence
        [ runTestM "a build past --timeout, past --max-silent-time or past the timeout setting fails with upstream's message and status 101" $ do
            flagged <- built "" (root </> "s") ["--timeout", "1"] "past-timeout"
            silenced <- built "" (root </> "s") ["--max-silent-time", "1"] "past-silence"
            configured <- built "timeout = 1\n" (root </> "s") [] "past-setting"
            pure $
              assertEqual "--timeout" (ExitFailure 101, timedOut) flagged
                `andThen` assertEqual "--max-silent-time" (ExitFailure 101, timedOut) silenced
                `andThen` assertEqual "the setting" (ExitFailure 101, timedOut) configured,
          runTestM "a build through a daemon past --timeout or --max-silent-time fails with the daemon's message and status 1" $ do
            outcome <- withDaemonProcess exe (environment "") (root </> "d") "--force-trusted" $ \address -> do
              flagged <- built "" ("unix://" <> address) ["--timeout", "1"] "daemon-past-timeout"
              silenced <- built "" ("unix://" <> address) ["--max-silent-time", "1"] "daemon-past-silence"
              pure (flagged, silenced)
            pure $ case outcome of
              Left problem -> Fail problem
              Right (flagged, silenced) ->
                assertEqual "--timeout" (ExitFailure 1, timedOut) flagged
                  `andThen` assertEqual "--max-silent-time" (ExitFailure 1, timedOut) silenced,
          -- The client tells the daemon of no limit.
          runTestM "a daemon does not hold its builds to the --timeout of its own command line" $ do
            outcome <- withDaemonFlagged ["--timeout", "1"] exe (environment "") (root </> "f") "--force-trusted" $ \address ->
              run "" ["build", "--no-out-link", "--store", "unix://" <> address, "--expr", sleeping 3 "daemon-flagged"]
            pure (either Fail (assertEqual "status" ExitSuccess . fst) outcome)
        ]
    )

-- | Which store a command uses, through the real CLI.  What each command
-- needs of the store is refused where the store is reached through a
-- daemon and that cannot be done there yet, in words that say how to get
-- on; a command that never asks the store does not connect to the daemon,
-- and one that does fails in upstream's words when it is not there; the
-- @store@ setting overrides @NIX_REMOTE@ and @--store@ overrides both; and
-- a command given a running daemon's address adds and builds into that
-- daemon's store, the flags that set a setting reaching it as the settings
-- they stand for.
testStoreChoiceCLI :: IO [Bool]
testStoreChoiceCLI = withTestShell $ \shell -> do
  putStrLn "cli/store-choice"
  tmpBase <- getTemporaryDirectory
  let root = tmpBase </> "nn-sc"
  ambient <- isolatedStoreEnvironment root
  exe <- builtExecutable
  let noDaemon = fromMaybe "" (lookup "NIX_DAEMON_SOCKET_PATH" ambient)
      isolatedNames = ["NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS"]
      environment config additions =
        additions
          ++ [ ("NIX_CONFIG", config),
               ("NIX_CONF_DIR", root </> "system"),
               ("NIX_USER_CONF_FILES", ""),
               ("XDG_CONFIG_HOME", root </> "config"),
               ("XDG_CONFIG_DIRS", root </> "config-dirs")
             ]
          ++ filter ((`notElem` (isolatedNames ++ map fst additions)) . fst) ambient
      quiet = noCachesConfig <> "sandbox = false\n"
      run config additions args = do
        (code, out, err) <- Proc.readCreateProcessWithExitCode ((Proc.proc exe args) {Proc.env = Just (environment config additions)}) ""
        pure (code, filter (/= '\r') out, filter (/= '\r') err)
      toFileExpression = "builtins.toFile \"a\" \"b\""
      buildExpression =
        T.unpack
          ( "derivation { name = \"through-the-daemon\"; system = builtins.currentSystem; builder = "
              <> nixQuotedPath (T.unpack shell)
              <> "; args = [ \"-c\" \"echo built > $out\" ]; }"
          )
      fixedOutputExpression =
        "derivation { name = \"fetched\"; system = \"builtin\"; builder = \"builtin:fetchurl\"; url = \"http://127.0.0.1:9/fetched\"; "
          <> "outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855\"; }"
      -- The last line a command printed, a string's quotes taken off, as
      -- the base name of the store path it names.
      printedName out = takeFileName . filter (/= '"') <$> listToMaybe (reverse (filter (not . null) (lines out)))
      refused label args expected =
        runTestM label $ do
          (code, out, err) <- run quiet [] args
          pure (assertEqual "status, stdout and stderr" (ExitFailure 1, "", expected <> "\n") (code, out, err))
      daemonRefusal = "daemon: --store names a store reached through a daemon; the daemon serves a store it opens itself"
      noSuchSocket = root </> "none"
      -- A store path the daemon holds nothing at.
      absentStorePath = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-gone"
      connectReason = "cannot connect to socket at \"" <> noSuchSocket <> "\": No such file or directory\n"
      connectFailure = "error: " <> connectReason
      posixOnly tests = if SI.os == "mingw32" then [] else tests
      daemonEnvironment config = environment config [("NIX_REMOTE", "daemon")]
      expectWarning err phrase = T.pack phrase `T.isInfixOf` T.pack err
      -- What an untrusted daemon says of a cache it will not use, and the
      -- caches a daemon at its host's defaults trusts.
      untrusted cache = "ignoring untrusted substituter '" <> cache <> "'"
      defaultCaches = ncSubstituters Config.defaultNixConfig
      -- The settings an untrusted daemon says it ignored, of the three
      -- flags that set one and of the store setting.
      ignoredSetting name = "ignoring the client-specified setting '" <> name <> "', because it is a restricted setting and you are not a trusted user"
  bracket_
    (forceRemoveIfExists root >> createDirectoryIfMissing True root)
    (forceRemoveIfExists root)
    ( sequence $
        [ refused "store delete of a name that is no store path through the daemon is refused before the daemon is asked" ["store", "delete", "--store", "daemon", "gone"] "store delete: gone: not a store path name, and the daemon deletes store paths only",
          -- Upstream refuses the first argument that names no store path,
          -- so a name before a path outside the store is the one refused.
          refused "store delete through the daemon refuses the first argument in order that names no store path" ["store", "delete", "--store", "daemon", "gone", "/elsewhere/x"] "store delete: gone: not a store path name, and the daemon deletes store paths only",
          refused
            "--exec-wrapper through the daemon is refused, saying why"
            ["build", "--store", "daemon", "--exec-wrapper", T.unpack (platformToText currentPlatform) <> "=" <> T.unpack shell, "--no-out-link", "--expr", "1"]
            "error: --exec-wrapper needs a store nova-nix builds in itself; give --store local, or a store directory",
          refused "the daemon refuses a store reached through a daemon" ["daemon", "--store", "daemon"] daemonRefusal,
          refused "the daemon refuses a socket's address as its store" ["daemon", "--store", "unix://" <> noDaemon] daemonRefusal,
          runTestM "a command that never asks the store does not connect to the daemon" $ do
            (code, out, err) <- run quiet [] ["eval", "--store", "daemon", "--expr", "1 + 1"]
            pure (assertEqual "status, stdout and stderr" (ExitSuccess, "2\n", "") (code, out, err))
        ]
          ++ posixOnly
            [ runTestM "a daemon whose socket's path a directory holds fails to bind in upstream's words, the directory left as it was" $ do
                -- Upstream removes what is at the path and ignores a
                -- failure to, as removing a directory fails, and its bind
                -- then fails.  A daemon that bound would serve until
                -- stopped, so the wait for it is bounded.
                let occupied = root </> "occupied"
                createDirectoryIfMissing True (occupied </> "kept")
                failed <- timeout startWaitMicros (run quiet [] ["daemon", "--store", root </> "occupied-store", "--socket-path", occupied])
                kept <- doesDirectoryExist (occupied </> "kept")
                pure $
                  assertEqual "status, stdout and stderr" (Just (ExitFailure 1, "", "error: cannot bind to socket at \"" <> occupied <> "\": Address already in use\n")) failed
                    `andThen` assertEqual "kept" True kept,
              -- Upstream's nix command writes the line as the interrupt
              -- arrives (its progress bar's interrupt callback), and its
              -- daemon then returns from serving (daemonLoop in daemon.cc,
              -- at 2.36.0).
              runTestM "an interrupt stops the daemon, which writes upstream's shutting down line on stderr and exits 0, at SIGTERM, SIGINT and SIGHUP alike" $ do
                let stoppedBy signal = do
                      let dir = root </> ("stop-" <> show signal)
                      stopped <- withListeningDaemon exe (environment noCachesConfig []) dir "--force-untrusted" $ \_ daemon -> do
                        interruptProcess signal daemon
                        timeout startWaitMicros (Proc.waitForProcess daemon)
                      said <- BS.readFile (daemonLog dir)
                      pure (fmap (fmap (,said)) stopped)
                stops <- traverse stoppedBy [SigTerm, SigInt, SigHup]
                pure (assertEqual "status and stderr" (replicate 3 (Right (Just (ExitSuccess, "\rshutting down\ESC[K")))) stops),
              runTestM "a daemon that is not there fails in upstream's words, whether --store or NIX_REMOTE names it" $ do
                named <- run quiet [] ["build", "--no-out-link", "--store", "unix://" <> noSuchSocket, "--expr", buildExpression]
                environmental <- run quiet [("NIX_REMOTE", "daemon"), ("NIX_DAEMON_SOCKET_PATH", noSuchSocket)] ["build", "--no-out-link", "--expr", buildExpression]
                pure $
                  allFailures
                    [ assertEqual "--store" (ExitFailure 1, "", connectFailure) named,
                      assertEqual "NIX_REMOTE" (ExitFailure 1, "", connectFailure) environmental
                    ],
              runTestM "push and trust through a daemon that is not there fail with the connection failure, each going to the daemon" $ do
                let store = ["--store", "unix://" <> noSuchSocket]
                    cache = ["--cache", "https://cache.invalid"]
                pushedAll <- run quiet [] (["push"] ++ store ++ cache ++ ["--all"])
                pushedNamed <- run quiet [] (["push"] ++ store ++ cache ++ [absentStorePath])
                trusted <- run quiet [] (["trust"] ++ store ++ ["--expr", fixedOutputExpression])
                pure $
                  allFailures
                    [ assertEqual "push --all" (ExitFailure 1, "", "push failed: " <> connectReason) pushedAll,
                      assertEqual "push of a named path" (ExitFailure 1, "", "push failed: " <> connectReason) pushedNamed,
                      assertEqual "trust" (ExitFailure 1, "", "trust: " <> connectReason) trusted
                    ],
              runTestM "store gc and store delete through a daemon that is not there fail with the connection failure" $ do
                let store = ["--store", "unix://" <> noSuchSocket]
                collected <- run quiet [] (["store", "gc"] ++ store)
                deleted <- run quiet [] (["store", "delete"] ++ store ++ [takeFileName absentStorePath])
                pure $
                  allFailures
                    [ assertEqual "store gc" (ExitFailure 1, "", "store gc: " <> connectReason) collected,
                      assertEqual "store delete, which ends with its summary once it has asked" (ExitFailure 1, "0 store paths deleted, 0.0 KiB freed\n", "store delete: " <> connectReason) deleted
                    ],
              runTestM "the store setting overrides NIX_REMOTE, and --store overrides both" $ do
                let additions = [("NIX_REMOTE", "daemon"), ("NIX_DAEMON_SOCKET_PATH", noSuchSocket)]
                    configured = quiet <> "store = " <> root </> "store\n"
                setting <- run configured additions ["eval", "--read-write-mode", "--expr", toFileExpression]
                flagged <- run configured additions ["eval", "--read-write-mode", "--store", "unix://" <> noSuchSocket, "--expr", toFileExpression]
                let (settingCode, settingOut, settingErr) = setting
                written <- traverse (\name -> BS.readFile (root </> "store" </> name)) (printedName settingOut)
                pure $
                  assertEqual "the setting names a directory, which is written to" (ExitSuccess, Just "b", "") (settingCode, written, settingErr)
                    `andThen` assertEqual "the flag names a daemon that is not there" (ExitFailure 1, "", connectFailure) flagged,
              runTestM "--store sets the store setting for a command that models upstream's nix command, and for one that models nix-build it only gives the setting a value" $ do
                outcome <- withDaemonProcess exe (environment noCachesConfig []) (root </> "v") "--force-untrusted" $ \address -> do
                  let store = ["--store", "unix://" <> address]
                  built <- run "" [] (["build", "--no-out-link"] ++ store ++ ["--expr", buildExpression])
                  added <- run "" [] (["profile", "add", "--profile", root </> "v" </> "profile"] ++ store ++ [absentStorePath])
                  pure (built, added)
                pure $ case outcome of
                  Left problem -> Fail problem
                  Right ((builtCode, _, builtErr), (addedCode, _, addedErr)) ->
                    allFailures
                      [ assertEqual "build, as nix-build, sends nothing for --store" (ExitSuccess, False) (builtCode, expectWarning builtErr (ignoredSetting "store")),
                        assertEqual "profile add, as nix profile add, sends the setting" (ExitFailure 1, True) (addedCode, expectWarning addedErr (ignoredSetting "store"))
                      ]
            ]
          ++ [ runTestM "a command through a running daemon adds and builds into the daemon's store, which --store names whatever NIX_REMOTE and the store setting say" $ do
                 outcome <- withDaemonProcess exe (daemonEnvironment ("store = daemon\n" <> quiet)) (root </> "t") "--force-trusted" $ \address -> do
                   written <- run quiet [] ["eval", "--read-write-mode", "--store", "unix://" <> address, "--expr", toFileExpression]
                   built <- run quiet [] ["build", "--no-out-link", "--store", "unix://" <> address, "--expr", buildExpression]
                   pure (written, built)
                 case outcome of
                   Left problem -> pure (Fail problem)
                   Right ((writtenCode, writtenOut, writtenErr), (builtCode, builtOut, _)) -> do
                     let names = catMaybes [printedName writtenOut, printedName builtOut]
                         parsed = traverse (parseStorePathBaseName . T.pack) names
                     store <- openStore testLogger (StoreDir (root </> "t" </> "store"))
                     valid <- traverse (traverse (isValid store)) parsed
                     closeStore store
                     built <- traverse (\name -> BS.readFile (root </> "t" </> "store" </> name)) (printedName builtOut)
                     pure $
                       assertEqual "toFile" (ExitSuccess, "") (writtenCode, writtenErr)
                         `andThen` assertEqual "build" ExitSuccess builtCode
                         `andThen` assertEqual "both paths are valid in the daemon's store" (Just [True, True]) valid
                         `andThen` assertEqual "the build's output" (Just "built\n") (BS8.filter (/= '\r') <$> built),
               -- The daemon's store checks a derivation it registers, and
               -- its refusal reaches the client under the line that names
               -- the derivation, as upstream's does from 2.33.0 on
               -- (checkInvariants in derivations.cc).  The report is read
               -- as bytes: its ellipsis is not ASCII.
               runTestM "a .drv builtins.toFile writes that the daemon's store refuses is reported under the line that names it" $ do
                 outcome <- withDaemonProcess exe (environment quiet []) (root </> "k") "--force-trusted" $ \address ->
                   runWithBytes exe (environment quiet []) ["eval", "--read-write-mode", "--store", "unix://" <> address, "--expr", "builtins.toFile \"none.drv\" \"Derive([],[],[],\\\"x86_64-linux\\\",\\\"/bin/sh\\\",[],[])\""] ""
                 pure $ case outcome of
                   Left problem -> Fail problem
                   Right (code, out, err) ->
                     assertEqual
                       "status, stdout and stderr"
                       (ExitFailure 1, "", "error:\n       " <> TE.encodeUtf8 (T.singleton '\x2026') <> " while checking derivation '/nix/store/6jsrwlqii951y1vjjrcvnxcg1plwwnfw-none.drv'\n\n       error: must have at least one output\n")
                       (code, out, BS8.filter (/= '\r') err),
               -- A daemon's refusal of an add reaches the command with the
               -- lines of context its error carries, which upstream's
               -- client prints above the message: eval, instantiate and a
               -- build print an error's report, and trust its own words
               -- for a stop under its name.  The daemon is scripted, as no
               -- daemon refuses the derivations these evaluations make.
               runTestM "a daemon's refusal of the derivation a command added is printed under the lines of context it carries, by eval, instantiate, build and trust" $ do
                 let refusal = (Ops.daemonError "the daemon refuses this") {Proto.errTraces = ["while checking derivation 'the one refused'", "while reading its input"]}
                     ellipsis = TE.encodeUtf8 (T.singleton '\x2026')
                     report prefix = prefix <> ":\n       " <> ellipsis <> " while checking derivation 'the one refused'\n\n       " <> ellipsis <> " while reading its input\n\n       " <> prefix <> ": the daemon refuses this\n"
                     refusedDerivation = "derivation { name = \"refused\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }"
                     commands =
                       [ ("eval", ["eval", "--read-write-mode"], "(" <> refusedDerivation <> ").drvPath", report "error"),
                         ("instantiate", ["instantiate"], refusedDerivation, report "error"),
                         ("build", ["build", "--no-out-link"], refusedDerivation, report "error"),
                         ("trust", ["trust"], fixedOutputExpression, report "trust")
                       ]
                 outcome <- withRefusingDaemon (root </> "refusing") refusal $ \address ->
                   for commands $ \(label, command, expression, expected) -> do
                     (code, out, err) <- runWithBytes exe (environment quiet []) (command ++ ["--store", "unix://" <> address, "--expr", expression]) ""
                     pure (assertEqual label (ExitFailure 1, "", expected) (code, out, BS8.filter (/= '\r') err))
                 pure (either Fail allFailures outcome),
               -- This daemon keeps the host's default caches, which the
               -- assertion about the client's default cache needs.  It
               -- reaches none of them: every command here only evaluates
               -- builtins.toFile, which adds a text to the store and
               -- substitutes nothing.
               runTestM "the flags that set a setting reach an untrusted daemon as the settings they stand for, and --store is not one" $ do
                 outcome <- withDaemonProcess exe (environment "" []) (root </> "u") "--force-untrusted" $ \address -> do
                   let eval config flags = run config [] (["eval", "--read-write-mode", "--store", "unix://" <> address] ++ flags ++ ["--expr", toFileExpression])
                       reported (code, _, err) = (code, err)
                   plain <- reported <$> eval "" []
                   substituter <- reported <$> eval "" ["--substituter", "http://example.invalid"]
                   key <- reported <$> eval "" ["--trusted-key", "example.invalid-1:AAAA"]
                   sandbox <- reported <$> eval "" ["--no-sandbox"]
                   configured <- reported <$> run ("store = unix://" <> address <> "\n") [] ["eval", "--read-write-mode", "--expr", toFileExpression]
                   overSetting <- reported <$> run "store = local\n" [] ["eval", "--read-write-mode", "--store", "unix://" <> address, "--expr", toFileExpression]
                   pure (plain, substituter, key, sandbox, configured, overSetting)
                 pure $ case outcome of
                   Left problem -> Fail problem
                   Right ((plainCode, plainErr), (substituterCode, substituterErr), (keyCode, keyErr), (sandboxCode, sandboxErr), (configuredCode, configuredErr), (overSettingCode, overSettingErr)) ->
                     allFailures
                       [ assertEqual "nothing is sent for what no flag set" (ExitSuccess, "") (plainCode, plainErr),
                         assertEqual "--substituter" (ExitSuccess, True) (substituterCode, expectWarning substituterErr (untrusted "http://example.invalid")),
                         assertEqual "--substituter is sent beside the default cache, which the daemon at its defaults trusts, so only the added one is warned of" [] [entry | entry <- defaultCaches, expectWarning substituterErr (untrusted (T.unpack entry))],
                         assertEqual "--trusted-key" (ExitSuccess, True) (keyCode, expectWarning keyErr (ignoredSetting "trusted-public-keys")),
                         assertEqual "--no-sandbox" (ExitSuccess, True) (sandboxCode, expectWarning sandboxErr (ignoredSetting "sandbox")),
                         assertEqual "the store setting is sent" (ExitSuccess, True) (configuredCode, expectWarning configuredErr (ignoredSetting "store")),
                         assertEqual "--store over a store setting, which is the setting that is sent" (ExitSuccess, True) (overSettingCode, expectWarning overSettingErr (ignoredSetting "store"))
                       ],
               -- The test above cannot tell a default cache that is sent and
               -- trusted from one that is not sent.  A daemon that lists no
               -- substituter trusts none, so each of the client's default
               -- caches, sent beside the flag's, is warned of.
               runTestM "--substituter is sent beside the client's default caches, which a daemon that lists no substituter does not trust" $ do
                 outcome <- withDaemonProcess exe (environment "substituters =\n" []) (root </> "n") "--force-untrusted" $ \address ->
                   run "" [] ["eval", "--read-write-mode", "--store", "unix://" <> address, "--substituter", "http://example.invalid", "--expr", toFileExpression]
                 let caches = map T.unpack defaultCaches ++ ["http://example.invalid"]
                 pure $ case outcome of
                   Left problem -> Fail problem
                   Right (code, _, err) ->
                     allFailures
                       [ assertEqual "status" ExitSuccess code,
                         assertEqual "each cache is warned of" [(cache, True) | cache <- caches] [(cache, expectWarning err (untrusted cache)) | cache <- caches]
                       ],
               -- A client the daemon does not trust has it collect, as
               -- upstream's daemon does for any client it serves, and
               -- what it deleted comes back for the command to count.
               runTestM "store gc and store delete through a running daemon delete in the daemon's store and end with upstream's summary of what it deleted, and a delete of a path a root keeps is refused in upstream's words" $ do
                 let dir = root </> "g"
                     daemonStore = StoreDir (dir </> "store")
                     garbage = StorePath (T.replicate 32 "a") "garbage"
                     named = StorePath (T.replicate 32 "b") "named"
                     kept = StorePath (T.replicate 32 "c") "kept"
                     baseName = T.unpack . storePathBasename
                     withPlantedStore = bracket (openStore testLogger daemonStore) closeStore
                     directStore = dir </> "store"
                     refusedDirectly verb err = ("a daemon serves the store at " `T.isInfixOf` T.pack err) && (("; " <> verb <> " through it with --store daemon\n") `T.isSuffixOf` T.pack err)
                 rootLink <- withPlantedStore $ \store -> do
                   traverse_ (\path -> plantPath store path []) [garbage, named, kept]
                   rootPath store kept
                   pure (gcRootsDir (stDir store) </> baseName kept)
                 outcome <- withDaemonProcess exe (environment quiet []) dir "--force-untrusted" $ \address -> do
                   let store = ["--store", "unix://" <> address]
                   roots <- run quiet [] (["store", "gc", "--print-roots"] ++ store)
                   directlyCollected <- run quiet [] ["store", "gc", "--store", directStore]
                   directlyDeleted <- run quiet [] ["store", "delete", "--store", directStore, baseName named]
                   keptRefused <- run quiet [] (["store", "delete"] ++ store ++ [baseName kept])
                   namedDeleted <- run quiet [] (["store", "delete"] ++ store ++ [baseName named])
                   collected <- run quiet [] (["store", "gc"] ++ store)
                   pure (roots, directlyCollected, directlyDeleted, keptRefused, namedDeleted, collected)
                 afterwards <- withPlantedStore $ \store -> traverse (\path -> (,) <$> isValid store path <*> Dir.doesPathExist (storePathToFilePath daemonStore path)) [garbage, named, kept]
                 pure $ case outcome of
                   Left problem -> Fail problem
                   Right ((rootsCode, rootsOut, _), (directGcCode, directGcOut, directGcErr), (directDeleteCode, directDeleteOut, directDeleteErr), (keptCode, keptOut, keptErr), (namedCode, namedOut, _), (collectedCode, collectedOut, _)) ->
                     allFailures
                       [ assertEqual "the roots the daemon keeps, listed as a store opened directly lists them" (ExitSuccess, T.pack rootLink <> " -> /nix/store/" <> storePathBasename kept <> "\n") (rootsCode, T.pack rootsOut),
                         assertEqual "a collection beside the daemon is refused, in words that say to collect with --store daemon" (ExitFailure 1, "", True) (directGcCode, directGcOut, refusedDirectly "collect" directGcErr),
                         assertEqual "a delete beside the daemon is refused, in words that say to delete with --store daemon, and with no summary, as it has not started" (ExitFailure 1, "", True) (directDeleteCode, directDeleteOut, refusedDirectly "delete" directDeleteErr),
                         assertEqual "a path a root keeps, after a summary of nothing deleted" (ExitFailure 1, "0 store paths deleted, 0.0 KiB freed\n", True) (keptCode, keptOut, ("store delete: Cannot delete path '/nix/store/" <> storePathBasename kept <> "' since it is still alive") `T.isInfixOf` T.pack keptErr),
                         assertEqual "a dead path named" (ExitSuccess, "1 store paths deleted, 0.0 KiB freed\n") (namedCode, namedOut),
                         assertEqual "the dead paths left" (ExitSuccess, "1 store paths deleted, 0.0 KiB freed\n") (collectedCode, collectedOut),
                         assertEqual "valid and on disk afterwards" [(False, False), (False, False), (True, True)] afterwards
                       ],
               -- The NAR of a file that holds one byte is 120 bytes.  The tree
               -- no row bears has no size recorded.
               runTestM "store gc --dry-run prints the store paths a collection then deletes, alone on stdout, and their number and recorded size on stderr, through a running daemon as from a store opened directly, and deletes nothing" $ do
                 let dir = root </> "y"
                     dryStore = StoreDir (dir </> "store")
                     garbage = StorePath (T.replicate 32 "a") "dry-garbage"
                     unregistered = StorePath (T.replicate 32 "b") "dry-unregistered"
                     kept = StorePath (T.replicate 32 "c") "dry-kept"
                     staged = dir </> "staged"
                     inDryStore = storePathToFilePath dryStore
                     expected =
                       ( ExitSuccess,
                         unlines ["/nix/store/" <> T.unpack (storePathBasename path) | path <- [garbage, unregistered]],
                         unlines ["finding garbage collector roots...", "determining live/dead paths...", "2 store paths would be deleted, with a total NAR size of 0.1 KiB (no size recorded for 1)"]
                       )
                 bracket (openStore testLogger dryStore) closeStore $ \store -> do
                   for_ [garbage, kept] $ \path -> BS.writeFile staged "x" >> addToStore store staged path Nothing []
                   BS.writeFile (inDryStore unregistered) "left"
                   rootPath store kept
                 directly <- run "" [] ["store", "gc", "--dry-run", "--store", dir </> "store"]
                 outcome <- withDaemonProcess exe (environment quiet []) dir "--force-untrusted" $ \address -> do
                   let store = ["--store", "unix://" <> address]
                   listed <- run "" [] (["store", "gc", "--dry-run"] ++ store)
                   standing <- traverse (Dir.doesPathExist . inDryStore) [garbage, unregistered, kept]
                   collected <- run quiet [] (["store", "gc"] ++ store)
                   remaining <- traverse (Dir.doesPathExist . inDryStore) [garbage, unregistered, kept]
                   pure (listed, standing, collected, remaining)
                 pure $ case outcome of
                   Left problem -> Fail problem
                   Right (listed, standing, (collectedCode, collectedOut, _), remaining) ->
                     allFailures
                       [ assertEqual "opened directly" expected directly,
                         assertEqual "through the daemon" expected listed,
                         assertEqual "on disk after both" [True, True, True] standing,
                         assertEqual "the collection" (ExitSuccess, "2 store paths deleted, 0.0 KiB freed\n") (collectedCode, collectedOut),
                         assertEqual "on disk after it" [False, False, True] remaining
                       ],
               -- Upstream prints its summary from a guard around its
               -- collector's call, so a delete a refusal stops ends with it
               -- too, counting the paths deleted before the refusal.  It
               -- counts what its collector counts: a registered path's lock
               -- file, which upstream's store does not have, goes with the
               -- path uncounted, and the lock file a failed build left
               -- beside the output it did not make, named, is a path, which
               -- no row bears.
               runTestM "store delete ends with upstream's summary of the paths it deleted and the space they held, and so does a delete a refusal stops" $ do
                 let dir = StoreDir (root </> "summary" </> "store")
                     large = StorePath (T.replicate 32 "a") "summary-large"
                     small = StorePath (T.replicate 32 "b") "summary-small"
                     before = StorePath (T.replicate 32 "c") "summary-before"
                     kept = StorePath (T.replicate 32 "d") "summary-kept"
                     failedLock = StorePath (T.replicate 32 "f") "summary-failed.lock"
                     baseName = T.unpack . storePathBasename
                     holding store path bytes = do
                       plantPath store path []
                       BS.writeFile (storePathToFilePath (stDir store) path </> "data") (BS.replicate bytes 0)
                     deleting = run quiet [] . (["store", "delete", "--store", unStoreDir dir] ++) . map baseName
                     said = ("deleting '/nix/store/" <>) . (<> "'") . baseName
                 bracket (openStore testLogger dir) closeStore $ \store -> do
                   holding store large 1024
                   holding store small 512
                   traverse_ (\path -> holding store path 1) [before, kept]
                   rootPath store kept
                   prepareLockDirectory dir
                   traverse_ (\path -> BS.writeFile (pathLockFilePath dir path) "") [large, small]
                   BS.writeFile (storePathToFilePath dir failedLock) ""
                 (deletedCode, deletedOut, deletedErr) <- deleting [large, small]
                 locksLeft <- traverse (Dir.doesPathExist . pathLockFilePath dir) [large, small]
                 (failedCode, failedOut, failedErr) <- deleting [failedLock]
                 (refusedCode, refusedOut, refusedErr) <- deleting [before, kept]
                 pure $
                   allFailures
                     [ assertEqual "two paths deleted" (ExitSuccess, "2 store paths deleted, 1.5 KiB freed\n") (deletedCode, deletedOut),
                       assertEqual
                         "upstream's lines, the last what the links save"
                         (["finding garbage collector roots...", "deleting specified paths...", said large, said small, "deleting unused links..."], [True])
                         (map ("note: hard linking is currently saving " `isPrefixOf`) <$> splitAt 5 (lines deletedErr)),
                       assertEqual "their lock files, gone uncounted" [False, False] locksLeft,
                       assertEqual "the lock file a failed build left, deleted as a path" (ExitSuccess, "1 store paths deleted, 0.0 KiB freed\n", True) (failedCode, failedOut, said failedLock `isInfixOf` failedErr),
                       assertEqual "a delete stopped by a path a root keeps" (ExitFailure 1, "1 store paths deleted, 0.0 KiB freed\n") (refusedCode, refusedOut),
                       assertEqual
                         "the path deleted before the refusal is said, and the refusal after it, with no links cleanup, as upstream's refusal ends its collection"
                         (True, True, True, False)
                         (said before `isInfixOf` refusedErr, "store delete: Cannot delete path '" `isInfixOf` refusedErr, (baseName kept <> "' since it is still alive") `isInfixOf` refusedErr, "deleting unused links..." `isInfixOf` refusedErr)
                     ],
               -- Upstream deletes the paths it is named as a set: in path
               -- order whatever order they are named in, each with the named
               -- paths that reference it, the referrers first, a path named
               -- twice once, and one that is not there as any other, freeing
               -- nothing.  So a refusal in path order comes before a path
               -- named ahead of it, which stays.  A path that a path not
               -- named references is refused naming that path, and a name
               -- that is no store path's with nothing in the store refuses
               -- the delete before it starts, with no summary, as the first
               -- argument in order that names no store entry, whether the
               -- store or its text refuses it.
               runTestM "store delete deletes the paths it names as upstream's set of them: in path order, each with the named paths that reference it, a path named twice once, and one not in the store freeing nothing" $ do
                 let dir = StoreDir (root </> "set" </> "store")
                     dep = StorePath (T.replicate 32 "a") "set-dep"
                     user = StorePath (T.replicate 32 "b") "set-user"
                     absent = StorePath (T.replicate 32 "c") "set-absent"
                     rooted = StorePath (T.replicate 32 "d") "set-rooted"
                     later = StorePath (T.replicate 32 "f") "set-later"
                     held = StorePath (T.replicate 32 "g") "set-held"
                     holder = StorePath (T.replicate 32 "h") "set-holder"
                     baseName = T.unpack . storePathBasename
                     deleting = run quiet [] . (["store", "delete", "--store", unStoreDir dir] ++) . map baseName
                     said = ("deleting '/nix/store/" <>) . (<> "'") . baseName
                 bracket (openStore testLogger dir) closeStore $ \store -> do
                   plantPath store dep []
                   plantPath store user [dep]
                   traverse_ (\path -> plantPath store path []) [rooted, later, held]
                   plantPath store holder [held]
                   rootPath store rooted
                 (setCode, setOut, setErr) <- deleting [user, dep, absent, dep]
                 (refusedCode, refusedOut, refusedErr) <- deleting [later, rooted]
                 laterLeft <- Dir.doesPathExist (storePathToFilePath dir later)
                 (_, _, heldErr) <- deleting [held]
                 (junkCode, junkOut, junkErr) <- run quiet [] ["store", "delete", "--store", unStoreDir dir, baseName later, "result"]
                 (_, _, firstErr) <- run quiet [] ["store", "delete", "--store", unStoreDir dir, "result", "/elsewhere/x"]
                 (_, _, secondErr) <- run quiet [] ["store", "delete", "--store", unStoreDir dir, "/elsewhere/x", "result"]
                 laterKept <- Dir.doesPathExist (storePathToFilePath dir later)
                 pure $
                   allFailures
                     [ assertEqual "all deleted, each counted once" (ExitSuccess, "3 store paths deleted, 0.0 KiB freed\n") (setCode, setOut),
                       assertEqual "each said once, the referrer before the path it references" [said user, said dep, said absent] (filter ("deleting '" `isPrefixOf`) (lines setErr)),
                       assertEqual "refused at the first in path order" (ExitFailure 1, "0 store paths deleted, 0.0 KiB freed\n", True) (refusedCode, refusedOut, (baseName rooted <> "' since it is still alive") `isInfixOf` refusedErr),
                       assertEqual "the path named first, after it in path order, left" True laterLeft,
                       assertEqual "the path not named that stands in the way" True (("It is referenced by '/nix/store/" <> baseName holder <> "', which is not named.") `isInfixOf` heldErr),
                       assertEqual "refused before it starts, with no summary" (ExitFailure 1, "", True, True) (junkCode, junkOut, "store delete: result: not in this store" `isInfixOf` junkErr, laterKept),
                       assertEqual
                         "the first argument in order that names no store entry, the store or its text refusing it"
                         (True, False, True, False)
                         ("result: not in this store" `isInfixOf` firstErr, "/elsewhere/x" `isInfixOf` firstErr, "/elsewhere/x: not a path under this store" `isInfixOf` secondErr, "result" `isInfixOf` secondErr)
                     ],
               -- A node the delete cannot remove ends it with the removal's
               -- failure, and upstream's guard prints the summary first,
               -- counting the path whose tree held the node, from its line
               -- on, with none of its bytes, and the path's lock file goes
               -- with its row as the failure goes on.  An owner can make a
               -- file one it cannot remove on macOS, with the user immutable
               -- flag; elsewhere no such file can be made without
               -- privileges, and the count of a failed removal is held there
               -- by the delete's library tests.
               runTestM "store delete ended by a node it cannot remove prints its summary, counting that path, before the failure, and leaves no lock file of the path" $
                 if SI.os /= "darwin"
                   then Pass <$ putStrLn "  SKIP  the user immutable flag is macOS's"
                   else do
                     let dir = StoreDir (root </> "unremovable" </> "store")
                         freed = StorePath (T.replicate 32 "a") "unremovable-before"
                         stuck = StorePath (T.replicate 32 "b") "unremovable-stuck"
                         stuckFile = storePathToFilePath dir stuck </> "data"
                         baseName = T.unpack . storePathBasename
                     bracket (openStore testLogger dir) closeStore $ \store ->
                       for_ [(freed, 1024), (stuck, 512)] $ \(path, bytes) -> do
                         plantPath store path []
                         BS.writeFile (storePathToFilePath (stDir store) path </> "data") (BS.replicate bytes 0)
                     BS.writeFile (pathLockFilePath dir stuck) ""
                     Proc.callProcess "chflags" ["uchg", stuckFile]
                     (code, out, err) <-
                       run quiet [] ["store", "delete", "--store", unStoreDir dir, baseName freed, baseName stuck]
                         `finally` Proc.callProcess "chflags" ["nouchg", stuckFile]
                     lockLeft <- Dir.doesPathExist (pathLockFilePath dir stuck)
                     let afterStuck = drop 1 (dropWhile (/= ("deleting '/nix/store/" <> baseName stuck <> "'")) (lines err))
                     pure $
                       allFailures
                         [ assertEqual "a failure, after the summary of both paths and the bytes of the first" (True, "2 store paths deleted, 1.0 KiB freed\n") (code /= ExitSuccess, out),
                           assertEqual "the stuck path's line, and then the failure naming its node" True (any ((baseName stuck <> "/data") `isInfixOf`) afterStuck),
                           assertEqual "the stuck path's lock file left" False lockLeft
                         ]
             ]
    )
