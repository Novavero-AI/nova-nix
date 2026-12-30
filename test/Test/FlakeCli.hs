{-# LANGUAGE LambdaCase #-}

-- | Tests of the commands that take a flake: which arguments name one, and,
-- through the program itself, how one is found, what each command makes of its
-- outputs, and the settings it asks for.
module Test.FlakeCli
  ( testFlakeArguments,
    testFlakeEvalCLI,
    testFlakeInputsCLI,
    testFlakeBuildCLI,
    testFlakeShellCLI,
    testFlakeSettingsCLI,
    testFlakeProfileCLI,
    testFlakeLockCLI,
    testFlakeCheckCLI,
    testFlakeShowCLI,
    testFlakeMetadataCLI,
    testFlakeFetchedCLI,
    testFlakeTreesCLI,
    testFlakeTemplateCLI,
    testFlakeUpgradeCLI,
    testFlakeUpgradeSettingsCLI,
    testFlakeUpgradeLockCLI,
    testFlakeUpgradeDownloadsCLI,
    testFlakeUpgradeMeanwhileCLI,
  )
where

import qualified Codec.Archive.Tar as Tar
import Control.Concurrent.Async (wait, withAsync)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (filterM, unless, void, when)
import DaemonLink (builtExecutable, isolatedStoreEnvironment, noCachesConfig, withEmptyHome)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight, isLeft)
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, isSuffixOf, partition, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import HttpFixture (FixtureRequest (..), Reply (..), httpResponse, httpResponseWith, withCountedDirectoryServer, withHttpServer, withRequestServer)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Flake (FlakeCommand (..))
import Nix.Cli.FlakeOutputs (CheckFlags (..), ChecksBuilt (..), PathsPrinted (..), ShowFlags (..), ShownAs (..))
import Nix.Cli.FlakeTrees (ArchiveFlags (..), JsonFlags (..), PrefetchFlags (..))
import Nix.Cli.Locking (LockFlag (..))
import Nix.Eval (currentSystemStr)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.Policy (ForgeArchives (..), hostPathRules)
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), narHashText)
import Nix.Fetch.Url (bytesToTextLossy, runChecked)
import Nix.Flake.Check.Build (AfterFailure (..))
import Nix.Flake.Lock (LockedNode (..), NodeInput (..), inputPathText, inputsByPath, readLockFile)
import Nix.Flake.Output (Coverage (..))
import Nix.Flake.Ref (flakeRefToString)
import Nix.Flake.Show (LegacyPackages (..))
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, makeFixedOutputPath, sha256Digest)
import Nix.HostPath (hostPathFromBytes)
import Nix.Json (Json (..), parseJson)
import qualified Nix.Profile.Generation as Gen
import Nix.Store (Store (..), closeStore, isValid, openStore)
import Nix.Store.DB (queryAllValidPaths)
import Nix.Store.Path (StoreDir (..), parseStorePathBaseName)
import qualified NovaCache.NAR as NAR
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (searchPathSeparator, splitDirectories, takeFileName, (</>))
import System.IO (IOMode (WriteMode), hSetBinaryMode, withBinaryFile)
import qualified System.Info as SI
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.BuildUser (runsAsRoot)
import Test.Builder (waitUntilWithin)
import Test.Harness (TestResult (..), andThen, assertEqual, bytesText, exitedReason, fileUrlOf, fixtureGit, forceRemoveIfExists, hostToolsAttrs, makeGitFixture, nixQuotedPath, runTest, runTestM, symlinksAvailable, tarDir, tarFile, testLogger, urlPathOf, withTestShell)

-- ---------------------------------------------------------------------------
-- The command line
-- ---------------------------------------------------------------------------

-- | Which arguments of a command name a flake.
testFlakeArguments :: IO [Bool]
testFlakeArguments = do
  putStrLn "flake-arguments"
  sequence
    [ runTest "an argument names a flake by its spelling alone" $
        assertEqual "flakes" [] (filter (not . Cli.namesFlake) flakes)
          `andThen` assertEqual "files" [] (filter Cli.namesFlake files),
      runTest "every command takes a flake" $
        assertEqual
          "commands"
          [ Right (Cli.CmdEval flake),
            Right (Cli.CmdBuild flake (Cli.OutLinkAt "result") Gen.MakeChanges),
            Right (Cli.CmdInstantiate flake Nothing),
            Right (Cli.CmdBundle flake Nothing),
            Right (Cli.CmdTrust flake Cli.TrustLines Cli.IndentedOnTerminal),
            Right (Cli.CmdDerivationShow flake Cli.TargetDerivation Cli.IndentedOnTerminal),
            Right (Cli.CmdPrintDevEnv flake Cli.DevEnvScript Cli.IndentedOnTerminal),
            Right (Cli.CmdProfileAdd flake Cli.DefaultProfile Nothing)
          ]
          [parsed (command ++ [".#a^dev"]) | command <- [["eval"], ["build"], ["instantiate"], ["bundle"], ["trust"], ["derivation", "show"], ["print-dev-env"], ["profile", "add"]]],
      runTest "with no target the commands that model nix's read the flake of the working directory, and the others a file" $
        assertEqual
          "targets"
          (replicate 4 (Right (Just (Cli.FromFlake "."))) ++ replicate 3 (Right (Just (Cli.FromSource (Cli.TargetFile ".") Nothing))) ++ replicate 2 (Right (Just (Cli.FromSource (Cli.TargetFile "./default.nix") Nothing))))
          (map targetOf [["develop"], ["print-dev-env"], ["derivation", "show"], ["profile", "add"], ["build"], ["bundle"], ["trust"], ["eval"], ["instantiate"]]),
      runTest "a flake is evaluated purely by every command, and a file is not" $
        assertEqual "flakes" (replicate 3 (Right True)) (map purely [["eval", ".#a"], ["build", "path:."], ["develop"]])
          `andThen` assertEqual "files" (replicate 2 (Right False)) (map purely [["eval", "."], ["build"]]),
      runTest "--arg and --argstr are refused beside a flake, wherever they are" $
        assertEqual
          "refused"
          (replicate 4 (Left "error: '--arg' and '--argstr' are incompatible with flakes"))
          (map parsed [["eval", ".#a", "--argstr", "x", "y"], ["--arg", "x", "1", "eval", ".#a"], ["build", "--arg", "x", "1", ".#a"], ["develop", "--arg", "x", "1"]]),
      runTest "-A is refused beside a flake, in either order, and beside the flake a command reads by default" $
        assertEqual "refused" [True, True, True] (map (isLeft . parsed) [["build", ".#", "-A", "a"], ["build", "-A", "a", "path:."], ["develop", "-A", "a"]])
          `andThen` assertEqual "message" (Left "build: -A selects from a file or an expression; name an attribute of a flake after its #, as in path:.#a") (parsed ["build", "-A", "a", "path:."]),
      runTest "a flag about a lock file is kept for a flake, wherever it is, and refused beside any other target" $
        assertEqual
          "flags"
          [Right [NoWriteLockFile], Right [OverrideInput "a/b" "github:o/r", NoUpdateLockFile], Right [CommitLockFile]]
          (map (fmap Cli.optLockFlags . Cli.parseArgs) [["build", ".#a", "--no-write-lock-file"], ["eval", "--override-input", "a/b", "github:o/r", ".#a", "--no-update-lock-file"], ["develop", "--commit-lock-file"]])
          `andThen` assertEqual
            "refused"
            [Left (word <> ": a flag about a lock file, such as --no-write-lock-file, goes with a flake, as in '.#', and this target is not one") | word <- ["build", "build", "eval", "build"]]
            (map parsed [["build", ".", "--no-write-lock-file"], ["build", "--no-write-lock-file"], ["eval", "--no-update-lock-file", "--expr", "1"], ["build", "--file", "f.nix", "--commit-lock-file"]]),
      runTest "one target is taken, a flake or not" $
        assertEqual "two" (Left "build takes one FLAKE#ATTRIBUTE, PATH, <NAME> or -, not two") (parsed ["build", ".#a", "."])
          `andThen` assertEqual "eval" True (isLeft (parsed ["eval", ".#a", ".#b"])),
      runTest "profile upgrade takes the packages profile remove does, builds with no flag, and prints JSON beside --dry-run alone" $
        assertEqual
          "upgrades"
          [ Right (Cli.CmdProfileUpgrade Cli.DefaultProfile Cli.AllPackages Cli.MakeUpgrades),
            Right (Cli.CmdProfileUpgrade (Cli.ProfileAt "p") (Cli.SomePackages (Cli.PackagesMatching "b" :| [Cli.PackageNamed "a"])) Cli.TellUpgrades),
            Right (Cli.CmdProfileUpgrade Cli.DefaultProfile (Cli.SomePackages (Cli.PackageNamed "a" :| [])) (Cli.ReportUpgrades Cli.Compact))
          ]
          (map (parsed . (["profile", "upgrade"] ++)) [["--all"], ["a", "--dry-run", "--profile", "p", "--regex", "b"], ["--json", "a", "--no-pretty", "--dry-run"]])
          `andThen` assertEqual
            "refused"
            [Left "profile upgrade: no packages specified", Left "profile upgrade: --all cannot be used with package names or regular expressions", Left "profile upgrade: --json prints what there is to upgrade, and needs --dry-run", Left "unknown profile upgrade flag: --priority"]
            (map (parsed . (["profile", "upgrade"] ++)) [[], ["--all", "a"], ["--all", "--json"], ["--all", "--priority", "3"]])
          `andThen` assertEqual "pure" [Right True, Right False] (map (fmap Cli.evaluatesPurelyByDefault . parsed) [["profile", "upgrade", "--all"], ["profile", "remove", "--all"]]),
      runTest "the last of --accept-flake-config and --no-accept-flake-config stands" $
        assertEqual
          "accepts"
          [Right Nothing, Right (Just True), Right (Just False), Right (Just True)]
          (map (fmap Cli.optAcceptFlakeConfig . Cli.parseArgs) [["eval", ".#a"], ["eval", "--accept-flake-config", ".#a"], ["build", "--accept-flake-config", ".#a", "--no-accept-flake-config"], ["eval", ".#a", "--accept-flake-config"]]),
      runTest "flake check builds the checks of this system and stops at a failure, unless a flag says otherwise" $
        assertEqual
          "checks"
          [ Right (Cli.CmdFlake (FlakeCheck Nothing (CheckFlags BuildChecks LocalSystem StopBuilding PrintNoPaths Nothing))),
            Right (Cli.CmdFlake (FlakeCheck (Just "./x") (CheckFlags LeaveChecks AllSystems BuildTheRest PrintOutPaths (Just "r"))))
          ]
          (map parsed [["flake", "check"], ["flake", "check", "--no-build", "--all-systems", "./x", "--keep-going", "--print-out-paths", "--out-link", "r"]])
          `andThen` assertEqual "short" (parsed ["flake", "check", "--out-link", "r"]) (parsed ["flake", "check", "-o", "r"])
          `andThen` assertEqual "no value" (Left "--out-link requires a value") (parsed ["flake", "check", "--out-link"]),
      runTest "flake show lists the packages of this system, unless a flag says otherwise" $
        assertEqual
          "listings"
          [ Right (Cli.CmdFlake (FlakeShow Nothing (ShowFlags LocalSystem OmitLegacyPackages ShownAsLines Cli.IndentedOnTerminal))),
            Right (Cli.CmdFlake (FlakeShow (Just "./x") (ShowFlags AllSystems ShowLegacyPackages ShownAsJson Cli.Indented)))
          ]
          (map parsed [["flake", "show"], ["flake", "show", "--json", "--pretty", "--legacy", "./x", "--all-systems"]]),
      runTest "flake check and flake show take what an evaluation takes, purely, and flake lock does not" $
        assertEqual "taken" (replicate 2 (Right True)) (map purely [["flake", "check", "--no-allow-import-from-derivation"], ["flake", "show", "--no-allow-import-from-derivation"]])
          `andThen` assertEqual "lock" (Right False) (purely ["flake", "lock"]),
      runTest "a flag of one of them is not the other's, and each takes one flake" $
        assertEqual
          "refused"
          [ Left "unknown flake check flag: --json",
            Left "unknown flake show flag: --keep-going",
            Left "flake check takes one FLAKE, not two",
            Left "flake show takes one FLAKE, not two"
          ]
          (map parsed [["flake", "check", "--json"], ["flake", "show", "--keep-going"], ["flake", "check", ".", "."], ["flake", "show", ".", "."]]),
      runTest "flake metadata takes its own flags and a flake, evaluates nothing and locks the flake" $
        assertEqual
          "read"
          [ Right (Cli.CmdFlake (FlakeMetadata (Just "./x") (JsonFlags ShownAsJson Cli.Compact))),
            Left "flake metadata takes one FLAKE, not two"
          ]
          (map parsed [["flake", "metadata", "--json", "./x", "--no-pretty"], ["flake", "metadata", ".", "."]])
          `andThen` assertEqual "pure" (Right False) (purely ["flake", "metadata"])
          `andThen` assertEqual "locking" False (refusesLocking ["metadata"]),
      runTest "flake info takes the same" $
        assertEqual
          "read"
          [ Right (Cli.CmdFlake (FlakeInfo (Just "./x") (JsonFlags ShownAsJson Cli.Compact))),
            Left "flake info takes one FLAKE, not two"
          ]
          (map parsed [["flake", "info", "--json", "./x", "--no-pretty"], ["flake", "info", ".", "."]])
          `andThen` assertEqual "pure" (Right False) (purely ["flake", "info"])
          `andThen` assertEqual "locking" False (refusesLocking ["info"]),
      runTest "so do the commands that fetch a flake's trees, and those that fetch its inputs lock it" $
        assertEqual
          "read"
          [ Right (Cli.CmdFlake (FlakePrefetch Nothing (PrefetchFlags (JsonFlags ShownAsLines Cli.IndentedOnTerminal) (Just "r")))),
            Right (Cli.CmdFlake (FlakePrefetchInputs (Just "./x"))),
            Right (Cli.CmdFlake (FlakeArchive (Just "./x") (ArchiveFlags (JsonFlags ShownAsJson Cli.IndentedOnTerminal) Gen.DryRun))),
            Right (Cli.CmdFlake (FlakeClone (Just "./x") (Just "d"))),
            Left "unknown flake prefetch flag: --dry-run",
            Left "-f requires a value"
          ]
          (map parsed [["flake", "prefetch", "-o", "r"], ["flake", "prefetch-inputs", "./x"], ["flake", "archive", "--dry-run", "./x", "--json"], ["flake", "clone", "./x", "--dest", "d"], ["flake", "prefetch", "--dry-run"], ["flake", "clone", "-f"]])
          `andThen` assertEqual "pure" (Right False) (purely ["flake", "prefetch"])
          `andThen` assertEqual "locking" [False, False, True, True] (map refusesLocking [["archive"], ["prefetch-inputs"], ["prefetch"], ["clone"]]),
      runTest "flake init and flake new take a template, which is evaluated purely, and lock no flake" $
        assertEqual
          "read"
          [ Right (Cli.CmdFlake (FlakeInit (Just "./x#t"))),
            Right (Cli.CmdFlake (FlakeNew (Just "d") Nothing)),
            Left "flake new takes one DIRECTORY, not two",
            Left "flake init writes to the working directory and takes no other; use flake new for one"
          ]
          (map parsed [["flake", "init", "-t", "./x#t"], ["flake", "new", "d"], ["flake", "new", "a", "b"], ["flake", "init", "a"]])
          `andThen` assertEqual "pure" [Right True, Right True] (map purely [["flake", "init"], ["flake", "new", "d"]])
          `andThen` assertEqual "locking" [True, True] (map refusesLocking [["init"], ["new"]])
    ]
  where
    -- Whether a command is refused a flag that says how a flake is locked.
    refusesLocking command = isLeft (parsed (["flake"] ++ command ++ ["--no-write-lock-file"]))
    flake = Cli.FromFlake ".#a^dev"
    parsed args = Cli.optCommand <$> Cli.parseArgs args
    targetOf args = Cli.commandTarget <$> parsed args
    purely args = Cli.evaluatesPurelyByDefault <$> parsed args
    flakes = [".#", ".#hello", "#hello", "./x#", "nixpkgs#", "github:o/r", "github:o/r#hello", "path:./x", "flake:nixpkgs", "gitlab:o/r", "sourcehut:~o/r", "git+file:///x", "git+https://h/x", "hg+file:///x", "tarball+https://h/x", "file+https://h/x", "https://host/x.tar.gz#hello", "./a#b.nix"]
    files = [".", "./x", "x.nix", "nixpkgs", "./github:x", "https://host/x.tar.gz", "/nix/store/x", "C:\\x", "path", "github", "flake.nix", "fileplus"]

-- ---------------------------------------------------------------------------
-- Running the program
-- ---------------------------------------------------------------------------

-- | What a run came to: its status, and the lines of its standard output and
-- error.
type Ran = (ExitCode, [Text], [Text])

-- | A run of the program, in a directory below the fixture's, with lines
-- added to its configuration.
type Run = FilePath -> String -> [String] -> IO Ran

-- | The same as a process that is not started yet.
type Program = FilePath -> String -> [String] -> Proc.CreateProcess

-- | Run a group of tests over a directory of flakes, each given by its name
-- and its files, with a run of the program that has the feature flakes need
-- turned on, a store and a home of its own, no registry and no sandbox, and
-- looks for programs in the directory's @bin@ first.
withFlakes :: String -> [(FilePath, [(FilePath, Text)])] -> (FilePath -> Run -> IO [Bool]) -> IO [Bool]
withFlakes name flakes group = withFlakeProgram name flakes $ \root program -> group root (runOf program)

-- | 'withFlakes' for a group that starts the program itself.
withFlakeProgram :: String -> [(FilePath, [(FilePath, Text)])] -> (FilePath -> Program -> IO [Bool]) -> IO [Bool]
withFlakeProgram name flakes group = do
  putStrLn ("cli/" <> name)
  tmpBase <- getTemporaryDirectory >>= Dir.canonicalizePath
  let root = tmpBase </> ("nova-nix-test-cli-" <> name)
  forceRemoveIfExists root
  ambient <- withEmptyHome root <$> isolatedStoreEnvironment root
  exe <- builtExecutable
  dataDir <- Dir.makeAbsolute "data"
  let environment config =
        [ ("NIX_CONFIG", noCachesConfig <> "sandbox = false\nexperimental-features = flakes\nflake-registry =\n" <> config),
          ("NIX_DATA_HOME", root </> "data"),
          ("NIX_DATA_DIR", dataDir),
          ("PATH", (root </> "bin") <> maybe "" (searchPathSeparator :) (lookup "PATH" ambient))
        ]
          ++ filter ((`notElem` ["NIX_CONFIG", "NIX_DATA_HOME", "NIX_DATA_DIR", "PATH", "out"]) . fst) ambient
      program directory config args = (Proc.proc exe (args ++ ["--store", root </> "store"])) {Proc.env = Just (environment config), Proc.cwd = Just (root </> directory), Proc.std_in = Proc.NoStream}
  flip finally (forceRemoveIfExists root) $ do
    mapM_ (\(flake, files) -> mapM_ (uncurry (writeBelow (root </> flake))) files) flakes
    group root program
  where
    writeBelow directory file text = do
      createDirectoryIfMissing True directory
      BS.writeFile (directory </> file) (TE.encodeUtf8 text)

-- | The runs of a program.
runOf :: Program -> Run
runOf program directory config args = ranOf (program directory config args)

-- | What a process comes to.
ranOf :: Proc.CreateProcess -> IO Ran
ranOf program = withPipes program (\_ outcome -> outcome)

-- | What a process comes to that is ended, and then has failed, where it takes
-- longer than the microseconds given.
ranWithin :: Int -> Proc.CreateProcess -> IO Ran
ranWithin limit program = withPipes program $ \process outcome -> withAsync outcome $ \running ->
  timeout limit (wait running) >>= maybe (Proc.terminateProcess process >> overdue <$> wait running) pure
  where
    overdue (_, out, err) = (ExitFailure (-1), out, err ++ ["ended, as it took too long"])

-- | Run an action with a process that has been started, and what reads its
-- output to the end and says what it comes to.
withPipes :: Proc.CreateProcess -> (Proc.ProcessHandle -> IO Ran -> IO a) -> IO a
withPipes program action =
  Proc.withCreateProcess program {Proc.std_out = Proc.CreatePipe, Proc.std_err = Proc.CreatePipe} $ \_ outPipe errPipe process -> do
    mapM_ (`hSetBinaryMode` True) (catMaybes [outPipe, errPipe])
    action process $ do
      out <- maybe (pure BS.empty) BS.hGetContents outPipe
      err <- maybe (pure BS.empty) BS.hGetContents errPipe
      code <- Proc.waitForProcess process
      pure (code, textLines out, textLines err)
  where
    -- A byte that is not UTF-8 is read as the character of its number, so
    -- that it differs from the character that stands for one.
    textLines = T.lines . T.filter (/= '\r') . TE.decodeUtf8With (const (fmap (toEnum . fromIntegral)))

-- | A test that a run comes to this.
comesTo :: Text -> IO Ran -> Ran -> IO Bool
comesTo label ran expected = runTestM label (assertEqual label expected <$> ran)

-- | A test that a run succeeds, prints these lines and says nothing.
prints :: Text -> IO Ran -> [Text] -> IO Bool
prints label ran expected = comesTo label ran (ExitSuccess, expected, [])

-- | A test that a run fails with these lines and prints nothing.
fails :: Text -> IO Ran -> [Text] -> IO Bool
fails label ran expected = comesTo label ran (ExitFailure 1, [], expected)

-- ---------------------------------------------------------------------------
-- The flakes
-- ---------------------------------------------------------------------------

-- | A flake with outputs of every kind a target reaches, whose packages the
-- shell given builds.
namedFlake :: Text -> Text
namedFlake shell =
  T.unlines
    [ "{",
      "  outputs = { self }:",
      "    let",
      "      system = \"" <> currentSystemStr <> "\";",
      "      builder = " <> nixQuotedPath (T.unpack shell) <> ";",
      "      package = name: derivation { inherit name system builder; args = [ \"-c\" \"printf ${name} > $out\" ]; };",
      "      two = derivation { name = \"two\"; inherit system builder; outputs = [ \"out\" \"dev\" ]; args = [ \"-c\" \"printf out > $out; printf dev > $dev\" ]; };",
      "    in {",
      "      packages.${system} = {",
      "        default = package \"default\";",
      "        hello = package \"hello\" // { meta.priority = 3; };",
      "        far = package \"far\" // { meta.priority = 4294967299; };",
      "        inherit two;",
      "        man = two // { meta.outputsToInstall = [ \"out\" \"dev\" ]; };",
      "        string = \"${two.dev}\";",
      "        file = ./data;",
      "        \"dotted.name\" = package \"dotted\";",
      "      };",
      "      legacyPackages.${system} = { old = package \"old\"; hello = package \"hidden\"; };",
      "      devShells.${system}.hello = 1;",
      "      set = { a = 1; b = [ \"x\" null ]; };",
      "      shown = { drv = two; fails = throw \"no\\nmore\"; };",
      "      twice = let once = { a = 1; }; in { first = once; second = once; };",
      "      endless = let next = n: { inherit n; below = next (n + 1); }; in next 0;",
      "      impure = builtins ? currentSystem;",
      "      broken = throw \"broken\";",
      "    };",
      "}"
    ]

-- | A file with a derivation of two outputs, by itself and twice in a list,
-- which the shell given builds.
outputsFile :: Text -> Text
outputsFile shell =
  T.unlines
    [ "let",
      "  two = derivation { name = \"two\"; system = \"" <> currentSystemStr <> "\"; builder = " <> nixQuotedPath (T.unpack shell) <> "; outputs = [ \"out\" \"dev\" ]; args = [ \"-c\" \"printf out > $out; printf dev > $dev\" ]; };",
      "in { inherit two; pair = [ two two ]; }"
    ]

-- ---------------------------------------------------------------------------
-- Naming and evaluating
-- ---------------------------------------------------------------------------

-- | Flakes given to @eval@: how each is named, found and evaluated, and how a
-- value of one prints.
testFlakeEvalCLI :: IO [Bool]
testFlakeEvalCLI = withTestShell $ \shell ->
  withFlakes
    "flake-eval"
    [ ("named", [("flake.nix", namedFlake shell), ("data", "data"), ("default.nix", "\"the file\"")]),
      ("named" </> "below", [("nothing", "")]),
      ("latin", [("flake.nix", "{ outputs = { self }: { read = [ (builtins.readFile ./word) ]; }; }")]),
      ("cursed", [("flake.nix", "{ outputs = { self }: let or = 1; same = x: x; in { value = builtins.length [ same or ]; }; }")]),
      ("other", [("flake.nix", "{ outputs = { self }: { set.a = 2; }; }")]),
      ("empty", [("nothing", "")])
    ]
    $ \root run -> do
      _ <- makeGitFixture (root </> "tracked") [("flake.nix", "{ outputs = { self }: { files = builtins.attrNames (builtins.readDir ./.); }; }")]
      BS.writeFile (root </> "tracked" </> "loose") "loose"
      BS.writeFile (root </> "latin" </> "word") "caf\xE9"
      BS.writeFile (root </> "registry.json") (TE.encodeUtf8 ("{\"version\":2,\"flakes\":[{\"from\":{\"type\":\"indirect\",\"id\":\"known\"},\"to\":{\"type\":\"path\",\"path\":" <> nixQuotedPath (T.unpack (canonPathValue (T.pack (root </> "named")))) <> "}}]}"))
      createDirectoryIfMissing True (root </> "needy")
      BS.writeFile (root </> "needy" </> "flake.nix") (TE.encodeUtf8 ("{ inputs.leaf.url = \"path:" <> urlPathOf (root </> "named") <> "\"; outputs = { self, leaf }: { value = leaf.set.a; }; }"))
      let named = root </> "named"
          eval directory args = run directory "" ("eval" : args)
          shownPath path = "\"" <> canonPathValue (T.pack path) <> "\""
          pathUrl = "path:" <> T.unpack (urlPathOf named)
          notProvided attributes = "error: flake '" <> T.pack pathUrl <> "' does not provide attribute " <> attributes
          onSystem = T.replace "SYSTEM" currentSystemStr
          lockWritten = doesFileExist (root </> "needy" </> "flake.lock")
          -- A run, with whether a line of its standard error holds the words.
          saying text (code, out, err) = (code, out, any (text `T.isInfixOf`) err)
      dirtied <- eval "tracked" ["--json", ".#files"]
      _ <- fixtureGit (root </> "tracked") ["add", "-N", "loose"]
      changed <- eval "tracked" ["--json", ".#files"]
      sequence
        [ prints "a flake is named by a path, a URL, a fragment alone and from below it" (concatRuns [eval "named" ["--json", ".#set.a"], eval "named" ["--json", "#set.a"], eval "empty" ["--json", "../named#set.a"], eval "empty" ["--json", pathUrl <> "#set.a"], eval "empty" ["--json", named <> "#set.a"]]) (replicate 5 "1"),
          comesTo "a flake above the directory is found, and that is said" (eval ("named" </> "below") ["--json", ".#set.a"]) (ExitSuccess, ["1"], ["path " <> shownPath (named </> "below") <> " does not contain a 'flake.nix', searching up"]),
          prints "a directory is its default.nix, and with a # its flake" (concatRuns [eval "named" ["."], eval "named" ["--raw", ".#default.name"], eval "named" []]) ["\"the file\"", "default", "\"the file\""],
          prints "a value prints whole, with no --strict" (eval "named" [".#set"]) ["{ a = 1; b = [ \"x\" null ]; }"],
          prints "--json writes the whole value with no --strict" (eval "named" ["--json", ".#set"]) ["{\"a\":1,\"b\":[\"x\",null]}"],
          runTestM "a derivation in a value prints as its path, and a part that fails as its error" $ do
            (code, path, _) <- eval "named" ["--raw", ".#two.drvPath"]
            shown <- eval "named" [".#shown"]
            pure (assertEqual "path" ExitSuccess code `andThen` assertEqual "shown" (ExitSuccess, ["{ drv = \x00AB" <> "derivation " <> T.concat path <> "\x00BB; fails = \x00AB" <> "error: no", "more\x00BB; }"], []) shown),
          prints "a set in it twice prints as repeated the second time" (eval "named" [".#twice"]) ["{ first = { a = 1; }; second = \x00ABrepeated\x00BB; }"],
          prints "a string that is not UTF-8 prints as its own bytes" (eval "latin" [".#read"]) ["[ \"caf\xE9\" ]"],
          runTestM "what the parse of a flake.nix warns of is said once" $ do
            (code, out, err) <- eval "cursed" ["--json", ".#value"]
            pure (assertEqual "warned" (ExitSuccess, ["1"], 1) (code, out, length (filter ("uses `or` as an identifier" `T.isInfixOf`) err))),
          fails "a value with no end is refused" (run "named" "max-call-depth = 100\n" ["eval", ".#endless"]) ["error: stack overflow; max-call-depth exceeded"],
          prints "a name is looked for in packages, then in legacyPackages, then in the outputs" (concatRuns [eval "named" ["--raw", ".#hello.name"], eval "named" ["--raw", ".#old.name"], eval "named" ["--json", ".#set.a"]]) ["hello", "old", "1"],
          prints "what follows a ^ is passed over" (eval "named" ["--json", ".#set.a^absent"]) ["1"],
          prints "evaluation is pure, and is not with --impure" (concatRuns [eval "named" ["--json", ".#impure"], eval "named" ["--json", ".#impure", "--impure"]]) ["false", "true"],
          fails "an output a flake has not is refused, with the places it was looked for in" (eval "empty" ["--json", pathUrl <> "#absent"]) [onSystem (notProvided "'packages.SYSTEM.absent', 'legacyPackages.SYSTEM.absent' or 'absent'")],
          fails "an output misspelt is asked about" (eval "empty" ["--json", pathUrl <> "#helo"]) [onSystem (notProvided "'packages.SYSTEM.helo', 'legacyPackages.SYSTEM.helo' or 'helo'"), "       Did you mean hello?"],
          prints "a registry names a flake" (run "empty" ("flake-registry = " <> (root </> "registry.json") <> "\n") ["eval", "--json", "known#set.a"]) ["1"],
          fails "no registry names a flake" (eval "empty" ["absent#set"]) ["error: cannot find flake 'flake:absent' in the flake registries"],
          fails "flakes have to be turned on" (run "named" "experimental-features =\n" ["eval", ".#set"]) ["warning: Ignoring setting 'flake-registry' because experimental feature 'flakes' is not enabled", "error: experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"],
          fails "an outputs specifier that does not read is refused" (eval "named" [".#two^"]) ["error: invalid extended outputs specifier '.#two^'"],
          runTestM "--no-update-lock-file refuses a lock file that has to change, and --no-write-lock-file and --override-input leave it as it is" $ do
            refused <- eval "needy" ["--json", "--no-update-lock-file", ".#value"]
            kept <- eval "needy" ["--json", ".#value", "--no-write-lock-file"]
            overridden <- eval "needy" ["--json", "--override-input", "leaf", "path:" <> T.unpack (urlPathOf (root </> "other")), ".#value"]
            written <- lockWritten
            pure $
              assertEqual "refused" (ExitFailure 1, [], True) (saying "requires lock file changes but they're not allowed due to '--no-update-lock-file'" refused)
                `andThen` assertEqual "kept" (ExitSuccess, ["1"], True) (saying "not writing modified lock file of flake" kept)
                `andThen` assertEqual "overridden" (ExitSuccess, ["2"], True) (saying "not writing modified lock file of flake" overridden)
                `andThen` assertEqual "written" False written,
          runTestM "an input that a flake's lock file lacks is locked and the file written, and nothing is said of it after" $ do
            first <- eval "needy" ["--json", ".#value"]
            written <- lockWritten
            again <- eval "needy" ["--json", "--no-update-lock-file", ".#value"]
            pure $
              assertEqual "first" (ExitSuccess, ["1"], True) (saying "Added input 'leaf'" first)
                `andThen` assertEqual "written" True written
                `andThen` assertEqual "again" (ExitSuccess, ["1"], []) again,
          runTestM "a flake.nix that Git does not track is told of with the command that has it tracked, and one that is not there as such" $ do
            _ <- makeGitFixture (root </> "forgotten") [("other", "")]
            (_, _, missing) <- eval "forgotten" ["--json", "git+file://" <> T.unpack (urlPathOf (root </> "forgotten")) <> "#value"]
            BS.writeFile (root </> "forgotten" </> "flake.nix") "{ outputs = { self }: { value = 1; }; }"
            (code, _, untracked) <- eval "forgotten" ["--json", ".#value"]
            pure $
              assertEqual "missing" [True] (map ("error: Path 'flake.nix' does not exist in Git repository " `T.isPrefixOf`) (take 1 missing))
                `andThen` assertEqual "untracked" (ExitFailure 1, [True], True) (code, map (" is not tracked by Git." `T.isSuffixOf`) (take 1 untracked), any ("add -N \"flake.nix\"" `T.isSuffixOf`) untracked),
          runTestM "a work tree is what Git tracks, and a changed one is warned of once"
            $ pure
            $ assertEqual "clean but for a file Git does not know" (ExitSuccess, ["[\"flake.nix\"]"], []) dirtied
              `andThen` assertEqual "changed" (ExitSuccess, ["[\"flake.nix\",\"loose\"]"], ["warning: Git tree '" <> canonPathValue (T.pack (root </> "tracked")) <> "' is dirty"]) changed
        ]

-- | What a command downloaded for a flake is valid in the store once it is
-- through, and the next one asks the server for nothing.  Each input is a file
-- that holds its own name.  The derivation names the second and nothing reads
-- it, since a read has it added there and then.
testFlakeInputsCLI :: IO [Bool]
testFlakeInputsCLI = withTestShell $ \shell ->
  withFlakes "flake-inputs" [("fetches", [])] $ \root run ->
    withHttpServer (\path _ -> Send (httpResponse "200 OK" path)) $ \base requests _ -> do
      let digest name = sha256Digest (NAR.serialise (NAR.NarRegular False ("/" <> TE.encodeUtf8 name)))
          input name = "\"" <> name <> "\":{\"flake\":false,\"locked\":{\"narHash\":\"" <> bytesText (narHashText (digest name)) <> "\",\"type\":\"file\",\"url\":\"" <> base <> "/" <> name <> "\"},\"original\":{\"type\":\"file\",\"url\":\"" <> base <> "/" <> name <> "\"}}"
          write file = BS.writeFile (root </> "fetches" </> file) . TE.encodeUtf8
          eval args = run "fetches" "tarball-ttl = 0\n" ("eval" : args)
          aterm = eval ["--aterm", ".#drv"]
      createDirectoryIfMissing True (root </> "fetches")
      write "flake.nix" . T.unlines $
        [ "{",
          "  inputs.one = { url = \"file+" <> base <> "/one\"; flake = false; };",
          "  inputs.two = { url = \"file+" <> base <> "/two\"; flake = false; };",
          "  outputs = { self, one, two }: {",
          "    value = builtins.readFile one;",
          "    drv = derivation { name = \"read\"; system = \"" <> currentSystemStr <> "\"; builder = " <> nixQuotedPath (T.unpack shell) <> "; inherit two; };",
          "  };",
          "}"
        ]
      write "flake.lock" ("{\"nodes\":{" <> input "one" <> "," <> input "two" <> ",\"root\":{\"inputs\":{\"one\":\"one\",\"two\":\"two\"}}},\"root\":\"root\",\"version\":7}")
      values <- concatRuns [eval ["--json", ".#value"], eval ["--json", ".#value"]]
      (code, first, _) <- aterm
      (codeAgain, again, _) <- aterm
      asked <- requests
      paths <- either (fail . show) pure (traverse (makeFixedOutputPath "source" "sha256" NarIngestion . digest) ["one", "two"])
      valid <- bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore (\store -> traverse (isValid store) paths)
      sequence
        [ runTestM "an input of a flake is downloaded once, and the command that did adds it to the store" . pure $
            assertEqual "values" (ExitSuccess, ["\"/one\"", "\"/one\""], []) values
              `andThen` assertEqual "derivations" (ExitSuccess, ExitSuccess, True) (code, codeAgain, first == again)
              `andThen` assertEqual "requests" ["/one", "/two"] asked
              `andThen` assertEqual "valid" [True, True] valid
        ]

-- | The runs after one another, as one: the first that fails, or else what
-- they all wrote.
concatRuns :: [IO Ran] -> IO Ran
concatRuns runs = foldr joined (ExitSuccess, [], []) <$> sequence runs
  where
    joined (ExitSuccess, out, err) (code, outs, errs) = (code, out ++ outs, err ++ errs)
    joined failed _ = failed

-- ---------------------------------------------------------------------------
-- Building
-- ---------------------------------------------------------------------------

testFlakeBuildCLI :: IO [Bool]
testFlakeBuildCLI = withTestShell $ \shell ->
  withFlakes
    "flake-build"
    [("named", [("flake.nix", namedFlake shell), ("data", "data"), ("default.nix", "{ }"), ("outputs.nix", outputsFile shell)])]
    $ \root run -> do
      links <- symlinksAvailable
      let command = run "named" ""
          build args = command (["build", "--no-out-link"] ++ args)
          names (code, out, _) = (code, map (T.drop 33 . T.pack . takeFileName . T.unpack) out)
          builds label args expected = runTestM label (assertEqual label (ExitSuccess, expected) . names <$> build args)
          onSystem = T.replace "SYSTEM" currentSystemStr
      sequence $
        [ builds "a package is built and its path printed" [".#hello"] ["hello"],
          builds "with no attribute the default package is" [".#"] ["default"],
          builds "of a package with several outputs out is built" [".#two"] ["two"],
          builds "or those it installs, in the order of their names" [".#man"] ["two-dev", "two"],
          builds "or those after a ^" [".#man^dev"] ["two-dev"],
          builds "or every one" [".#two^*"] ["two-dev", "two"],
          builds "an output of a derivation that a string names is built" [".#string"] ["two-dev"],
          builds "a path is copied to the store and printed" [".#file"] ["source"],
          fails "an output a package has not is refused" (withoutPath <$> build [".#hello^absent"]) ["error: derivation 'DRV' does not have wanted outputs 'absent'"],
          builds "beside --file an attribute may have outputs after a ^ too" ["--file", "outputs.nix", "two^dev"] ["two-dev"],
          builds "of each derivation found there, once" ["--file", "outputs.nix", "pair^*"] ["two-dev", "two"],
          builds "and of the whole value, which a dot is" ["--file", "outputs.nix", ".^dev"] ["two-dev"],
          builds "with none it is built as with -A" ["--file", "outputs.nix", "two"] ["two"],
          fails "an output that is not there is refused beside --file too" (withoutPath <$> build ["--file", "outputs.nix", "two^absent"]) ["error: derivation 'DRV' does not have wanted outputs 'absent'"],
          fails "and so is a ^ with none after it" (build ["--file", "outputs.nix", "two^"]) ["error: invalid extended outputs specifier 'two^'"],
          fails "-A takes a path alone" (build ["--file", "outputs.nix", "-A", "two^dev"]) ["error: attribute 'two^dev' in selection path 'two^dev' not found"],
          fails "a set is not searched for packages" (build [".#set"]) ["error: expected flake output attribute 'set' to be a derivation or path but found a set: { a = 1; b = \x00ABthunk\x00BB; }"],
          fails "-A does not go with a flake" (build [".#", "-A", "hello"]) ["build: -A selects from a file or an expression; name an attribute of a flake after its #, as in .#hello"],
          runTestM "instantiate, derivation show, trust and eval --aterm read the one derivation" $ do
            (_, drv, _) <- command ["eval", "--raw", ".#two.drvPath"]
            instantiated <- command ["instantiate", ".#two^dev"]
            shown <- command ["derivation", "show", ".#two^dev"]
            byDefault <- command ["derivation", "show"]
            shownByFile <- command ["derivation", "show", "--file", "outputs.nix", "two^absent"]
            trusted <- command ["trust", "--json", ".#two"]
            aterm <- command ["eval", "--aterm", ".#two"]
            let shownNames (_, out, _) = case parseJson (T.concat out) of
                  Right (JsonObject top) | Just (JsonObject derivations) <- Map.lookup "derivations" top -> map (T.drop 33) (Map.keys derivations)
                  _ -> []
                status (code, _, _) = code
            pure $
              assertEqual "instantiate" (map (T.pack . takeFileName . T.unpack) drv) ((\(_, out, _) -> map (T.pack . takeFileName . T.unpack) out) instantiated)
                `andThen` assertEqual "derivation show" ["two.drv"] (shownNames shown)
                `andThen` assertEqual "derivation show with no target" ["default.drv"] (shownNames byDefault)
                `andThen` assertEqual "derivation show beside --file" ["two.drv"] (shownNames shownByFile)
                `andThen` assertEqual "trust" ExitSuccess (status trusted)
                `andThen` assertEqual "aterm" True ((\(_, out, _) -> any ("Derive(" `T.isPrefixOf`) out) aterm),
          fails "a shell is looked for in devShells first" (command ["print-dev-env", ".#hello"]) ["error: expected flake output attribute '" <> onSystem "devShells.SYSTEM.hello" <> "' to be a derivation or path but found an integer: 1"],
          runTestM "and then where a package is" $ do
            (code, out, err) <- command ["develop", ".#absent"]
            pure (assertEqual "looked for" (ExitFailure 1, [], [True]) (code, out, map (onSystem "attribute 'devShells.SYSTEM.absent', 'packages.SYSTEM.absent', 'legacyPackages.SYSTEM.absent' or 'absent'" `T.isInfixOf`) err))
        ]
          ++ [ runTestM "each output is linked by its name" $ do
                 _ <- command ["build", ".#two^*"]
                 _ <- command ["build", "--out-link", "file", ".#file"]
                 targets <- traverse (Dir.getSymbolicLinkTarget . ((root </> "named") </>)) ["result", "result-dev", "file"]
                 pure (assertEqual "links" ["two", "two-dev", "source"] (map (drop 33 . takeFileName) targets))
             | links
             ]
  where
    -- A message about a derivation, whose path the test shell decides.
    withoutPath (code, out, err) = (code, out, map (\line -> let (start, path) = T.breakOn "/nix/store/" line in start <> if T.null path then "" else "DRV" <> T.dropWhile (/= '\'') path) err)

-- ---------------------------------------------------------------------------
-- Shells
-- ---------------------------------------------------------------------------

-- | A flake given to @develop@ and @print-dev-env@, with a stand-in for
-- @bash@ that writes an environment as the builder of one, and as a shell
-- prints its working directory and the file it is started with.
testFlakeShellCLI :: IO [Bool]
testFlakeShellCLI
  | SI.os == "mingw32" = [] <$ (putStrLn "cli/flake-shell" >> putStrLn "  SKIP  POSIX only")
  | otherwise =
      withFlakes "flake-shell" [("shells" </> "below", [("nothing", "")]), ("bin", [("bash", standIn)])] $ \root run -> do
        let bash = root </> "bin" </> "bash"
            shells = root </> "shells"
            shell args = run ("shells" </> "below") "" (args ++ ["--no-sandbox"])
            text (_, out, _) = T.unlines out
            holds piece = T.isInfixOf piece . text
        BS.writeFile (shells </> "flake.nix") (TE.encodeUtf8 (shellFlake bash))
        Dir.getPermissions bash >>= Dir.setPermissions bash . Dir.setOwnerExecutable True
        interactive <- shell ["develop", "..#"]
        phase <- shell ["develop", "..#", "--phase", "build"]
        package <- shell ["develop", "..#package"]
        printed <- shell ["print-dev-env", "..#"]
        sequence
          [ runTestM "the shell is devShells' default, with the prompt the flake asks for" . pure $
              assertEqual "shell" [True, True] [holds "the-shell" interactive, holds "PS1='flake $(prompt)'" interactive],
            runTestM "and an attribute that is no shell's is a package's" . pure $
              assertEqual "package" [True, False] [holds "the-package" package, holds "the-shell" package],
            runTestM "a phase runs in the flake's own directory, and a shell where it is started" . pure $
              assertEqual "directories" (map T.pack [shells </> "below", shells]) (concatMap (\(_, out, _) -> take 1 out) [interactive, phase]),
            runTestM "print-dev-env does not print the prompt" . pure $
              assertEqual "script" [True, False] [holds "the-shell" printed, holds "prompt" printed]
          ]
  where
    standIn =
      T.unlines
        [ "#!/bin/sh",
          "if [ -n \"${out:-}\" ]; then",
          "  printf '{\"bashFunctions\":{},\"variables\":{\"outputs\":{\"type\":\"exported\",\"value\":\"out\"},\"name\":{\"type\":\"exported\",\"value\":\"%s\"},\"out\":{\"type\":\"exported\",\"value\":\"%s\"}}}' \"$name\" \"$out\" > \"$out\"",
          "else",
          "  pwd",
          "  for file; do :; done",
          "  cat \"$file\"",
          "fi"
        ]
    shellFlake bash =
      T.unlines
        [ "{",
          "  nixConfig.bash-prompt = \"flake $(prompt)\";",
          "  outputs = { self }:",
          "    let made = name: derivation { inherit name; system = \"" <> currentSystemStr <> "\"; builder = " <> nixQuotedPath bash <> "; }; in {",
          "      devShells." <> currentSystemStr <> ".default = made \"the-shell\";",
          "      packages." <> currentSystemStr <> " = { default = made \"the-default\"; package = made \"the-package\"; };",
          "    };",
          "}"
        ]

-- ---------------------------------------------------------------------------
-- Settings
-- ---------------------------------------------------------------------------

-- | The settings a flake asks for, with no terminal to ask in: those used
-- without asking, those the user accepts or has kept an answer about, and
-- those ignored.
testFlakeSettingsCLI :: IO [Bool]
testFlakeSettingsCLI = withTestShell $ \shell ->
  withFlakeProgram
    "flake-settings"
    [ ("asks", [("flake.nix", asking shell "{ allow-import-from-derivation = false; bash-prompt = \"x\"; }")]),
      ("bad", [("flake.nix", asking shell "{ max-call-depth = \"many\"; }")]),
      ("computes", [("flake.nix", asking shell "{ sandbox = 1 == 1; }")]),
      ("copies", [("flake.nix", asking shell "{ max-call-depth = ./data; }"), ("data", "data")]),
      ("moves", [("flake.nix", asking shell "{ store = \"/nowhere\"; pure-eval = false; }")]),
      ("loosens", [("flake.nix", asking shell "{ allow-import-from-derivation = true; }")]),
      ("shows", [("flake.nix", asking shell "{ max-call-depth = \"ma\\nny\"; }")])
    ]
    $ \root program -> do
      asRoot <- runsAsRoot
      createDirectoryIfMissing True (root </> "opens")
      BS.writeFile (root </> "opens" </> "flake.nix") (TE.encodeUtf8 ("{ nixConfig.restrict-eval = false; outputs = { self }: { value = builtins.readFile " <> nixQuotedPath (root </> "asks" </> "flake.nix") <> "; }; }"))
      let run = runOf program
          kept = root </> "data" </> "trusted-settings.json"
          -- An import from derivation is refused only where the flake's
          -- setting is used.
          imports flags = ["eval", "--raw", ".#imported"] ++ flags
          keeping answers action = do
            createDirectoryIfMissing True (root </> "data")
            BS.writeFile kept answers
            action `finally` Dir.removeFile kept
          -- The single files in the store that a path was copied to.
          copies = Dir.listDirectory (root </> "store") >>= filterM (\entry -> ("-source" `isSuffixOf` entry &&) <$> doesFileExist (root </> "store" </> entry))
          ignored name = ["warning: ignoring untrusted flake configuration setting '" <> name <> "'.", "Pass '--accept-flake-config' to trust it"]
          -- A run without the line that says what it built, as only the first
          -- one builds.
          built (code, out, err) = (code, out, filter (not . ("building '" `T.isPrefixOf`)) err)
          refused (code, _, err) = (code, any ("allow-import-from-derivation" `T.isInfixOf`) err, any ("ignoring untrusted" `T.isInfixOf`) err)
          -- The program with a home that belongs to the superuser, so that it
          -- goes on to the one the password database gives: that of whoever
          -- runs the suite, which it only reads.  No variable names the data
          -- directory without a home.
          atHomeOfAnother started = started {Proc.env = (("HOME", "/") :) . filter ((`notElem` ["HOME", "NIX_DATA_HOME", "XDG_DATA_HOME"]) . fst) <$> Proc.env started}
      sequence $
        [ comesTo "a setting nobody trusts is ignored with a warning, and a prompt is used without one" (built <$> run "asks" "" (imports [])) (ExitSuccess, ["made"], ignored "allow-import-from-derivation"),
          runTestM "with --accept-flake-config it is used, and nothing is said" $
            assertEqual "refused" (ExitFailure 1, True, False) . refused <$> run "asks" "" (imports ["--accept-flake-config"]),
          runTestM "and with the accept-flake-config setting, unless the flag turns it off" $ do
            bySetting <- run "asks" "accept-flake-config = true\n" (imports [])
            turnedOff <- run "asks" "accept-flake-config = true\n" (imports ["--no-accept-flake-config"])
            pure (assertEqual "setting" (ExitFailure 1, True, False) (refused bySetting) `andThen` assertEqual "flag" (ExitSuccess, ["made"], ignored "allow-import-from-derivation") turnedOff),
          runTestM "an answer that was kept is used, and said" $ do
            (code, _, err) <- keeping "{\"allow-import-from-derivation\":{\"false\":true}}" (run "asks" "" (imports []))
            no <- keeping "{\"allow-import-from-derivation\":{\"false\":false}}" (run "asks" "" (imports []))
            let notice = "Using saved setting for 'allow-import-from-derivation = false' from " <> T.pack kept <> "."
            pure $
              assertEqual "trusted" (ExitFailure 1, [notice]) (code, take 1 err)
                `andThen` assertEqual "untrusted" (ExitSuccess, ["made"], notice : ignored "allow-import-from-derivation") no,
          runTestM "an answer about another value is none" $
            assertEqual "ignored" (ExitSuccess, ["made"], ignored "allow-import-from-derivation") <$> keeping "{\"allow-import-from-derivation\":{\"true\":true}}" (run "asks" "" (imports [])),
          runTestM "answers that do not read are refused, and are not written over" $ do
            (code, out, err) <- keeping "{" (run "asks" "" (imports []))
            pure (assertEqual "refused" (ExitFailure 1, [], [True]) (code, out, map (("error: cannot read the trusted settings in " <> T.pack kept) `T.isPrefixOf`) (take 1 err))),
          fails "in the message a control character of the flake's is written as its escape" (run "shows" "" ["eval", "--json", ".#value", "--accept-flake-config"]) ["error: setting 'max-call-depth' has invalid value 'ma\\u000any'"],
          runTestM "a flag that confines the evaluation holds whatever setting the user allows" $ do
            open <- run "loosens" "allow-import-from-derivation = false\n" (imports ["--accept-flake-config"])
            imported <- run "loosens" "" (imports ["--accept-flake-config", "--no-allow-import-from-derivation"])
            (code, out, err) <- run "opens" "" ["eval", "--json", ".#value", "--impure", "--accept-flake-config", "--restrict-eval"]
            pure $
              assertEqual "over the configuration" (ExitSuccess, ["made"], []) (built open)
                `andThen` assertEqual "no import from derivation" (ExitFailure 1, True, False) (refused imported)
                `andThen` assertEqual "restricted" (ExitFailure 1, [], True) (code, out, any ("restricted mode" `T.isInfixOf`) err),
          fails "a value a setting cannot take fails the command" (run "bad" "" ["eval", "--json", ".#value", "--accept-flake-config"]) ["error: setting 'max-call-depth' has invalid value 'many'"],
          runTestM "a path is copied to the store once its setting is taken, and is the path of the copy" $ do
            untaken <- run "copies" "" ["eval", "--json", ".#value"]
            before <- copies
            (code, _, err) <- run "copies" "" ["eval", "--json", ".#value", "--accept-flake-config"]
            after <- copies
            pure $
              assertEqual "not taken" (ExitSuccess, ["1"], ignored "max-call-depth") untaken
                `andThen` assertEqual "copies" ([], 1) (before, length after)
                `andThen` assertEqual "refused" (ExitFailure 1, ["error: setting 'max-call-depth' has invalid value '/nix/store/" <> T.pack copy <> "'" | copy <- after]) (code, err),
          runTestM "a setting is written out, and never computed" $ do
            (code, _, err) <- run "computes" "" ["eval", "--json", ".#value"]
            pure (assertEqual "refused" (ExitFailure 1, True) (code, any ("nixConfig" `T.isInfixOf`) err || any ("sandbox" `T.isInfixOf`) err)),
          comesTo
            "a flake moves neither the store nor pure evaluation, whatever is accepted, and that is said"
            (run "moves" "" ["eval", "--json", ".#impure", "--accept-flake-config"])
            (ExitSuccess, ["false"], ["warning: ignoring flake configuration setting '" <> name <> "', which no flake sets" | name <- ["pure-eval", "store"]]),
          prints "a file's own nixConfig is no flake's" (run "asks" "" ["eval", "--json", "--expr", "(import ./flake.nix).nixConfig.bash-prompt", "--strict"]) ["\"x\""]
        ]
          ++ [ if SI.os == "mingw32" || asRoot
                 then True <$ putStrLn "  SKIP  a home that is another user's (POSIX only, and not as root)"
                 else runTestM "a home that is another user's is told of once, though the kept answers and the search path are both looked for in it" $ do
                   (code, out, err) <- ranOf (atHomeOfAnother (program "asks" "" ["eval", "--json", ".#value", "--impure"]))
                   pure (assertEqual "told" (ExitSuccess, ["1"], 1) (code, out, length (filter ("$HOME ('/') is not owned by you" `T.isInfixOf`) err)))
             ]
  where
    asking shell settings =
      T.unlines
        [ "{",
          "  nixConfig = " <> settings <> ";",
          "  outputs = { self }: {",
          "    value = 1;",
          "    impure = builtins ? currentSystem;",
          "    imported = builtins.readFile (derivation { name = \"made\"; system = \"" <> currentSystemStr <> "\"; builder = " <> nixQuotedPath (T.unpack shell) <> "; args = [ \"-c\" \"printf made > $out\" ]; });",
          "  };",
          "}"
        ]

-- ---------------------------------------------------------------------------
-- Profiles
-- ---------------------------------------------------------------------------

-- | What @profile add@ records of a flake's package.
testFlakeProfileCLI :: IO [Bool]
testFlakeProfileCLI = withTestShell $ \shell ->
  withFlakes "flake-profile" [("named", [("flake.nix", namedFlake shell), ("data", "data"), ("outputs.nix", outputsFile shell)])] $ \root run -> do
    links <- symlinksAvailable
    let profile = root </> "profile"
        add args = run "named" "" (["profile", "add", "--profile", profile] ++ args)
        elements = do
          manifest <- BS.readFile (profile </> "manifest.json")
          pure $ case parseJson (TE.decodeUtf8Lenient manifest) of
            Right (JsonObject top) | Just (JsonObject held) <- Map.lookup "elements" top -> held
            _ -> Map.empty
        member name element = case element of
          JsonObject members -> Map.lookup name members
          _ -> Nothing
        recorded element = map (`member` element) ["attrPath", "originalUrl", "outputs", "priority", "active"]
        flakeUrl = "path:" <> urlPathOf (root </> "named")
        entry attribute outputs priority = map Just [JsonString (onSystem attribute), JsonString flakeUrl, outputs, JsonInt priority, JsonBool True]
        onSystem = T.replace "SYSTEM" currentSystemStr
    if not links
      then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
      else do
        _ <- add [".#hello"]
        _ <- add [".#man^dev", "--priority", "7"]
        _ <- add [".#"]
        _ <- add [".#\"dotted.name\""]
        _ <- add [".#far"]
        again <- add [".#hello"]
        held <- elements
        dotted <- add [".#\"dotted.name\""]
        other <- add [".#hello", "--priority", "4"]
        afterOther <- elements
        sequence
          [ runTestM "a package is named after its attribute, or its flake, with where it is from, the outputs asked for and the priority it asks for" . pure $
              assertEqual
                "elements"
                ( Map.fromList
                    [ ("hello", entry "packages.SYSTEM.hello" JsonNull 3),
                      ("far", entry "packages.SYSTEM.far" JsonNull 3),
                      ("man", entry "packages.SYSTEM.man" (JsonArray [JsonString "dev"]) 7),
                      ("named", entry "packages.SYSTEM.default" JsonNull 5),
                      ("name", entry "packages.SYSTEM.\"dotted.name\"" JsonNull 5)
                    ]
                )
                (Map.map recorded held),
            runTestM "the reference of the tree it was fetched as is kept" . pure $
              assertEqual "locked" [True] [(flakeUrl <> "?lastModified=") `T.isPrefixOf` url && "narHash=sha256-" `T.isInfixOf` url | Just (JsonString url) <- [Map.lookup "hello" held >>= member "url"]],
            runTestM "beside --file the outputs after a ^ are added, and no others" $ do
              (code, _, _) <- add ["--file", "outputs.nix", "two^dev"]
              now <- elements
              pure (assertEqual "added" (ExitSuccess, [True]) (code, ["-two-dev" `T.isSuffixOf` path | Just element <- [Map.lookup "two-dev" now], Just (JsonArray [JsonString path]) <- [member "storePaths" element]])),
            runTestM "a priority of more than 32 bits is cut as upstream cuts it, and the profile reads" $ do
              (code, _, _) <- run "named" "" ["profile", "list", "--profile", profile]
              pure (assertEqual "list" ExitSuccess code),
            runTestM "one that is there already is left, with a warning" . pure $
              assertEqual "warned" (ExitSuccess, [], ["warning: 'hello' is already added"]) again
                `andThen` assertEqual "with a dot in its name" (ExitSuccess, [], ["warning: 'name' is already added"]) dotted,
            runTestM "at another priority it is another element" . pure $
              assertEqual "added" (True, Just (entry "packages.SYSTEM.hello" JsonNull 4)) ((\(code, _, _) -> code == ExitSuccess) other, recorded <$> Map.lookup "hello-1" afterOther)
          ]

-- ---------------------------------------------------------------------------
-- Locking
-- ---------------------------------------------------------------------------

-- | @flake lock@ and @flake update@: what each writes and says, what the
-- flags make of it, and what is refused.
testFlakeLockCLI :: IO [Bool]
testFlakeLockCLI =
  withFlakes "flake-lock" [("leaf", [("flake.nix", leafAt "1")]), ("other", [("flake.nix", leafAt "2")]), ("empty", [("nothing", "")])] $ \root run -> do
    let put name text = createDirectoryIfMissing True (root </> name) *> BS.writeFile (root </> name </> "flake.nix") (TE.encodeUtf8 text)
        pathTo name = "path:" <> urlPathOf (root </> name)
        gitTo name = "git+file://" <> urlPathOf (root </> name)
        flake name args = run name "" ("flake" : args)
        lockOf name = root </> name </> "flake.lock"
        isThere name = doesFileExist (lockOf name)
        same path = T.replace "\\" "/" (T.pack path)
        worktree name inputs = do
          _ <- makeGitFixture (root </> name) [("flake.nix", inputs)]
          for_ [("user.name", "nova-nix-test"), ("user.email", "test@nova-nix.invalid"), ("commit.gpgsign", "false")] $ \(key, value) -> fixtureGit (root </> name) ["config", key, value]
    sequence
      [ runTestM "flake lock locks what the lock file lacks, says what it adds, and has nothing to say the next time" $ do
          put "one" (taking [("leaf", pathTo "leaf")])
          (code, out, err) <- flake "one" ["lock"]
          held <- lockedIn (lockOf "one")
          again <- flake "one" ["lock"]
          pure $
            assertEqual "first" (ExitSuccess, []) (code, out)
              `andThen` assertEqual "said" ["warning: creating lock file \"" <> same (lockOf "one") <> "\": ", "\8226 Added input 'leaf':", "    '" <> pathTo "leaf"] (map (T.takeWhile (/= '?') . T.replace "\\" "/") err)
              `andThen` assertEqual "locked" [("leaf", pathTo "leaf")] (map (fmap (T.takeWhile (/= '?'))) held)
              `andThen` assertEqual "again" (ExitSuccess, [], []) again,
        runTestM "flake update locks the inputs it is given anew, and every one when it is given none" $ do
          let moving value = mapM_ (\name -> put name (leafAt value)) ["moving-a", "moving-b"]
              held = lockedIn (lockOf "both")
              ran = map (\(code, _, _) -> code)
          moving "1"
          put "both" (taking [("a", pathTo "moving-a"), ("b", pathTo "moving-b")])
          first <- flake "both" ["lock"]
          before <- held
          moving "2"
          locked <- flake "both" ["lock"]
          kept <- held
          updated <- flake "empty" ["update", "a", "--flake", "../both"]
          named <- held
          whole <- flake "both" ["update"]
          after <- held
          let changed from to = [name | ((name, was), (_, is)) <- zip from to, was /= is]
          pure $
            assertEqual "ran" (replicate 4 ExitSuccess) (ran [first, locked, updated, whole])
              `andThen` assertEqual "locked" ["a", "b"] (map fst before)
              `andThen` assertEqual "changed" [[], ["a"], ["b"]] [changed before kept, changed kept named, changed named after],
        runTestM "an override is written, and stays until the input is updated" $ do
          put "overridden" (taking [("leaf", pathTo "leaf")])
          let step args = flake "overridden" args *> (map (T.takeWhile (/= '?') . snd) <$> lockedIn (lockOf "overridden"))
          steps <- traverse step [["lock", "--override-input", "leaf", "../other"], ["lock"], ["update", "leaf"]]
          pure (assertEqual "locked" [[pathTo "other"], [pathTo "other"], [pathTo "leaf"]] steps),
        runTestM "the lock file is read from one file and written to another where that is asked for" $ do
          put "source" (leafAt "1")
          put "aside" (taking [("leaf", pathTo "source")])
          written <- flake "aside" ["lock", "--output-lock-file", "out.lock"]
          put "source" (leafAt "2")
          referred <- flake "aside" ["lock", "--reference-lock-file", "out.lock"]
          held <- lockedIn (root </> "aside" </> "out.lock")
          own <- isThere "aside"
          refused <- run "aside" "allow-dirty = false\n" ["flake", "lock", "--reference-lock-file", "out.lock"]
          BS.writeFile (root </> "aside" </> "broken.lock") "{"
          broken <- flake "aside" ["lock", "--reference-lock-file", "broken.lock"]
          unread <- flake "aside" ["lock", "--reference-lock-file", "."]
          pure $
            assertEqual "quiet" [(ExitSuccess, [], []), (ExitSuccess, [], [])] [written, referred]
              `andThen` assertEqual "written" (["leaf"], False) (map fst held, own)
              `andThen` failsWith "reference lock file was provided, but the `allow-dirty` setting is set to false" refused
              `andThen` failsWith ("Could not parse '" <> same (root </> "aside" </> "broken.lock") <> "'") broken
              `andThen` failsWith ("opening '" <> same (root </> "aside") <> "': ") unread,
        runTestM "a lock file that may not change is refused, in the flake it is of" $ do
          put "fixed" (taking [("leaf", pathTo "leaf")])
          refused <- flake "fixed" ["lock", "--no-update-lock-file"]
          written <- isThere "fixed"
          pure $
            failsWith ("flake '" <> pathTo "fixed" <> "' requires lock file changes but they're not allowed due to '--no-update-lock-file'") refused
              `andThen` failsWith ("while updating the lock file of flake '" <> pathTo "fixed" <> "?") refused
              `andThen` assertEqual "written" False written,
        runTestM "in a work tree the lock file is made known to Git, and is what the next command reads" $ do
          worktree "tree" (taking [("leaf", pathTo "leaf")])
          (code, _, _) <- flake "tree" ["lock"]
          status <- fixtureGit (root </> "tree") ["diff", "--name-only"]
          (_, _, again) <- flake "tree" ["lock"]
          pure $
            assertEqual "locked" (ExitSuccess, ["flake.lock"]) (code, T.lines status)
              `andThen` assertEqual "again" ["warning: Git tree '" <> same (root </> "tree") <> "' is dirty"] (map (T.replace "\\" "/") again),
        runTestM "the lock file is committed alone, with the summary the flake asks for in its nixConfig" $ do
          worktree "committed" (T.replace "outputs =" "nixConfig.commit-lock-file-summary = \"lock: bump\"; outputs =" (taking [("leaf", pathTo "leaf")]))
          BS.writeFile (root </> "committed" </> "staged") ""
          _ <- fixtureGit (root </> "committed") ["add", "staged"]
          (code, _, _) <- flake "committed" ["lock", "--commit-lock-file"]
          shown <- fixtureGit (root </> "committed") ["show", "--format=%s", "--name-only", "HEAD"]
          pure (assertEqual "commit" (ExitSuccess, ["lock: bump", "flake.lock"]) (code, filter (not . T.null) (T.lines shown))),
        runTestM "an input that is not locked is refused by flake lock and kept from the file by flake update, unless it is allowed" $ do
          worktree "changing" (leafAt "1")
          put "changing" (leafAt "2")
          put "unlocked" (taking [("leaf", gitTo "changing")])
          refused <- flake "unlocked" ["lock"]
          (updated, _, warned) <- flake "unlocked" ["update"]
          before <- isThere "unlocked"
          (allowed, _, _) <- flake "unlocked" ["lock", "--allow-dirty-locks"]
          held <- lockedIn (lockOf "unlocked")
          let unlocked = "ot writing lock file of flake '" <> pathTo "unlocked" <> "' because it has an unlocked input ('" <> gitTo "changing"
          pure $
            failsWith ("N" <> unlocked) refused
              `andThen` assertEqual "updated" (ExitSuccess, True, False) (updated, any (("warning: n" <> unlocked) `T.isPrefixOf`) warned, before)
              `andThen` assertEqual "allowed" (ExitSuccess, ["leaf"]) (allowed, map fst held),
        runTestM "what a flake asks for of such an input stands over the flag, once it is taken" $ do
          worktree "changed" (leafAt "1")
          put "changed" (leafAt "2")
          put "asking" (T.replace "outputs =" "nixConfig.allow-dirty-locks = true; outputs =" (taking [("leaf", gitTo "changed")]))
          (taken, _, _) <- flake "asking" ["lock", "--no-allow-dirty-locks", "--accept-flake-config"]
          written <- isThere "asking"
          pure (assertEqual "written" (ExitSuccess, True) (taken, written)),
        runTestM "a flake in the store has no place for a lock file" $ do
          let stored = "store/00000000000000000000000000000000-flake"
          Dir.createDirectoryIfMissing True (root </> stored)
          put stored (taking [("leaf", pathTo "leaf")])
          refused <- flake "leaf" ["lock", T.unpack (pathTo stored)]
          written <- isThere stored
          pure $
            failsWith ("cannot write modified lock file of flake '" <> pathTo stored <> "'") refused
              `andThen` assertEqual "written" False written,
        runTestM "a command that evaluates a flake commits its lock file as flake lock does, and evaluates the flake as it was before" $ do
          worktree "seeing" ("{ inputs.leaf.url = \"" <> pathTo "leaf" <> "\"; nixConfig.commit-lock-file-summary = \"lock: bump\"; outputs = { self, leaf }: { seen = [ (self ? rev) (builtins.pathExists ./flake.lock) ]; }; }")
          (code, out, _) <- run "seeing" "" ["eval", "--json", "--commit-lock-file", ".#seen"]
          shown <- fixtureGit (root </> "seeing") ["show", "--format=%s", "--name-only", "HEAD"]
          pure $
            assertEqual "seen" (ExitSuccess, ["[true,false]"]) (code, out)
              `andThen` assertEqual "commit" ["lock: bump", "flake.lock"] (filter (not . T.null) (T.lines shown)),
        runTestM "with an input that is not locked it warns and keeps the lock file from being written, unless it is allowed" $ do
          worktree "shifting" (leafAt "1")
          put "shifting" (leafAt "2")
          put "using" ("{ inputs.leaf.url = \"" <> gitTo "shifting" <> "\"; outputs = { self, leaf }: { inherit (leaf) value; }; }")
          (code, out, warned) <- run "using" "" ["eval", "--json", ".#value"]
          before <- isThere "using"
          (allowed, again, _) <- run "using" "" ["eval", "--json", "--allow-dirty-locks", ".#value"]
          after <- isThere "using"
          pure $
            assertEqual "not written" (ExitSuccess, ["2"], True, False) (code, out, any (("warning: not writing lock file of flake '" <> pathTo "using" <> "' because it has an unlocked input ('" <> gitTo "shifting") `T.isPrefixOf`) warned, before)
              `andThen` assertEqual "allowed" (ExitSuccess, ["2"], True) (allowed, again, after),
        runTestM "an input's flake ID is not looked up where the registries are turned off" $ do
          put "by-name" (taking [("known", "known")])
          failsWith "'flake:known' is an indirect flake reference, but registry lookups are not allowed" <$> run "by-name" "use-registries = false\n" ["flake", "lock"],
        runTestM "a name is what a flag maps it to, for a flake's inputs too, and the first flag that maps it is the one" $ do
          put "by-known" (taking [("known", "known")])
          let leafAs flags = (\(code, out, _) -> (code, out)) <$> run "empty" "" (["eval", "--json"] ++ flags ++ ["known#value"])
          mapped <- leafAs ["--override-flake", "known", "../leaf"]
          first <- leafAs ["--override-flake", "known", "../other", "--override-flake", "known", "../leaf"]
          (code, _, _) <- flake "by-known" ["lock", "--override-flake", "known", "../leaf"]
          held <- lockedIn (lockOf "by-known")
          pure $
            assertEqual "mapped" [(ExitSuccess, ["1"]), (ExitSuccess, ["2"])] [mapped, first]
              `andThen` assertEqual "locked" (ExitSuccess, [("known", pathTo "leaf")]) (code, map (fmap (T.takeWhile (/= '?'))) held),
        runTestM "the inputs of a flake are what it locks them to, whatever their references name now, and its lock file stays as it is" $ do
          worktree "source-of" (leafAt "1")
          put "having" (taking [("known", gitTo "source-of"), ("unlocked", pathTo "leaf")])
          _ <- flake "having" ["lock"]
          put "having" (taking [("known", gitTo "source-of"), ("unlocked", pathTo "leaf"), ("also", pathTo "other")])
          before <- BS.readFile (lockOf "having")
          put "source-of" (leafAt "2")
          _ <- fixtureGit (root </> "source-of") ["commit", "--quiet", "--all", "-m", "2"]
          let named name flags = (\(code, out, _) -> (code, out)) <$> run "empty" "" (["eval", "--json"] ++ flags ++ [name <> "#value"])
          locked <- named "known" ["--inputs-from", "../having"]
          added <- named "also" ["--inputs-from", "../having"]
          overridden <- named "known" ["--override-flake", "known", "../other", "--inputs-from", "../having"]
          after <- BS.readFile (lockOf "having")
          pure $
            assertEqual "values" [(ExitSuccess, ["1"]), (ExitSuccess, ["2"]), (ExitSuccess, ["2"])] [locked, added, overridden]
              `andThen` assertEqual "lock file" before after,
        fails
          "flake update is given inputs, and a flake by --flake"
          (flake "leaf" ["update", "./leaf"])
          ["warning: Invalid flake input './leaf'. To update a specific flake, use 'nova-nix flake update --flake ./leaf' instead.", "error: invalid flake input attribute path element '.'"],
        fails "a fragment names no flake" (flake "leaf" ["lock", ".#value"]) ["error: unexpected fragment 'value' in flake reference '.#value'"],
        fails "flake lock needs the flakes feature" (run "leaf" "experimental-features =\n" ["flake", "lock"]) ["warning: Ignoring setting 'flake-registry' because experimental feature 'flakes' is not enabled", "error: experimental Nix feature 'flakes' is disabled; add '--extra-experimental-features flakes' to enable it"]
      ]
  where
    leafAt value = "{ outputs = { self }: { value = " <> value <> "; }; }"
    taking inputs = "{ " <> T.concat ["inputs." <> name <> ".url = \"" <> url <> "\"; " | (name, url) <- inputs] <> "outputs = inputs: { }; }"
    failsWith message (code, out, err)
      | (code, out) == (ExitFailure 1, []), any ((message `T.isInfixOf`) . T.replace "\\" "/") err = Pass
      | otherwise = Fail ("expected a failure with " <> message <> ", got " <> T.pack (show (code, out, err)))
    -- What each input of a lock file is locked to, by its path.
    lockedIn file = do
      bytes <- BS.readFile file
      pure . either (\why -> [("unread", why)]) id . fst . runChecked $ do
        lock <- readLockFile ctx (T.pack file) bytes
        traverse shownInput (inputsByPath lock)
    shownInput (path, input) =
      (,) (inputPathText path) <$> case input of
        LeadsTo (_, node) -> bytesToTextLossy <$> flakeRefToString ctx (nodeLocked node)
        Follows target -> pure ("-> " <> inputPathText target)
    ctx = InputContext (parseFeatures "flakes") hostPathRules TrustForgeArchives

-- ---------------------------------------------------------------------------
-- Checking and showing the outputs
-- ---------------------------------------------------------------------------

-- | A flake whose outputs are given, with a function that builds with the
-- shell given: of a name and a script, with the names of its outputs.
outputsFlake :: Text -> Text -> Text
outputsFlake shell outputs =
  T.unlines
    [ "{",
      "  outputs = { self }:",
      "    let",
      "      system = \"" <> currentSystemStr <> "\";",
      "      builds = name: outputs: script: derivation { inherit name system outputs; builder = " <> nixQuotedPath (T.unpack shell) <> "; args = [ \"-c\" script ]; };",
      "      good = name: builds name [ \"out\" ] \"printf ${name} > $out\";",
      "      bad = name: builds name [ \"out\" ] \"exit 3\";",
      "    in " <> outputs <> ";",
      "}"
    ]

-- | A line with the hash of each store path in it left out, since the shell
-- the test runs decides it.
withoutHashes :: Text -> Text
withoutHashes line = case T.breakOn storeLead line of
  (before, found)
    | T.null found -> before
    | otherwise -> before <> storeLead <> withoutHashes (T.drop (T.length storeLead + 33) found)
  where
    storeLead = "/nix/store/"

-- | Commands on a flake, each with a name of its own, whose input is an archive
-- a server has and the store lost once the flake was locked: the first run of
-- each fetches it, the second asks the server for nothing, and every source in
-- the store is one it holds.  The input is no flake, and is first needed by the
-- outputs for its hash alone.  Reading a file of it would add it to the store.
fetchesOnce :: FilePath -> Run -> [(FilePath, [String])] -> IO TestResult
fetchesOnce root run commands = do
  createDirectoryIfMissing True (root </> "served")
  withCountedDirectoryServer (root </> "served") $ \base count -> do
    endings <- for commands $ \(name, args) -> do
      let named = T.pack name
          ran arguments = (\(code, _, _) -> code) <$> run name "" arguments
      BL.writeFile (root </> "served" </> (name <> ".tar")) (Tar.write [tarDir "leaf", tarFile "leaf/name" (BL.fromStrict (TE.encodeUtf8 named))])
      createDirectoryIfMissing True (root </> name)
      BS.writeFile (root </> name </> "flake.nix") . TE.encodeUtf8 $
        "{ inputs.leaf = { url = \"" <> base <> "/" <> named <> ".tar\"; flake = false; }; outputs = { self, leaf }: { templates = if leaf.narHash == \"\" then 1 else { }; }; }"
      locked <- ran ["flake", "lock"]
      lost <- sources >>= \held -> ran (["store", "delete"] ++ held)
      before <- count
      first <- ran ("flake" : args)
      between <- count
      second <- ran ("flake" : args)
      after <- count
      pure (name, [locked, lost, first, second], between > before, after - between)
    left <- sources
    store <- openStore testLogger (StoreDir (root </> "store"))
    held <- traverse (maybe (pure False) (isValid store) . parseStorePathBaseName . T.pack) left
    closeStore store
    pure $
      assertEqual "runs" [(name, replicate 4 ExitSuccess, True, 0) | (name, _) <- commands] endings
        `andThen` assertEqual "a flake's tree and its input's" True (length left >= 2)
        `andThen` assertEqual "held" [] [source | (source, False) <- zip left held]
  where
    sources = filter ("-source" `isSuffixOf`) <$> Dir.listDirectory (root </> "store")

-- | @flake check@: what it says of outputs, which checks it builds and in
-- what order, and what it prints and links.
testFlakeCheckCLI :: IO [Bool]
testFlakeCheckCLI = withTestShell $ \shell -> do
  let flake name outputs = (name, [("flake.nix", outputsFlake shell outputs)])
      checks set = "{ checks.${system} = " <> set <> "; }"
  withFlakes
    "flake-check"
    [ flake "passing" "{ checks.${system}.a = good \"passes\"; packages.a-b.left = 1; }",
      flake "failing" (checks "{ a = bad \"first\"; b = bad \"second\"; }"),
      flake "below" (checks "{ a = builds \"above\" [ \"out\" ] \"cat ${bad \"below\"} > $out\"; }"),
      flake "pair" (checks "{ a = builds \"pair\" [ \"out\" \"dev\" ] \"printf out > $out; printf dev > $dev\"; b = good \"single\"; }"),
      flake "wrong" "{ checks.${system}.a = 1; overlays.a = 1; }",
      flake "importing" "{ packages.${system}.a = derivation { name = \"x${toString (import (good \"1\"))}\"; inherit system; builder = \"/none\"; }; hydraJobs = { }; }",
      flake "jobs" importingJob,
      ("allowing", [("flake.nix", T.replace "{\n  outputs" "{\n  nixConfig.allow-import-from-derivation = true;\n  outputs" (outputsFlake shell importingJob))]),
      flake "choosing" "(if import (good \"3\") == 3 then { overlays.default = final: prev: { }; } else { })",
      flake "unheld" (checks "{ a = { type = \"derivation\"; name = \"n\"; drvPath = \"/nix/store/00000000000000000000000000000000-absent.drv\"; }; }"),
      flake "cached" (checks "{ a = good \"cached\"; b = good \"cached-too\"; }"),
      flake "packaged" "{ packages.${system}.a = good \"packaged\"; }",
      ("searching", [("flake.nix", searchingFlake), ("found.nix", foundTemplate)]),
      ("leaf", [("flake.nix", "{ outputs = { self }: { }; }")])
    ]
    $ \root run -> do
      links <- symlinksAvailable
      let check name args = (\(code, out, err) -> (code, map withoutHashes out, map withoutHashes err)) <$> run name "" (["flake", "check"] ++ args)
          onSystem = T.replace "SYSTEM" currentSystemStr
          evaluated output name = [onSystem ("checking derivation checks.SYSTEM." <> output <> "..."), "derivation evaluated to /nix/store/" <> name <> ".drv"]
          cannotBuild name reason = ["Cannot build '/nix/store/" <> name <> ".drv'.", "       " <> reason, "       Output paths:", "         /nix/store/" <> name]
          failed lead name reason = case cannotBuild name reason of
            first : rest -> (lead <> first) : rest
            [] -> []
          attribute output name = onSystem ("error: failed to build attribute 'checks.SYSTEM." <> output <> "', build of '/nix/store/" <> name <> ".drv^*' failed: ")
          building name = "building '/nix/store/" <> name <> ".drv'..."
          opening = ["evaluating flake...", "checking flake output 'checks'..."]
          same (code, out, err) = (code, out, map (T.replace "\\" "/") err)
          comes label name args = comesTo label (same <$> check name args)
          runs (code, out, err) = (code, out, filter ("running " `T.isPrefixOf`) err)
      sequence $
        [ runTestM "a check is built, and found built the next time, and what was left out is said at the end" $ do
            (code, out, err) <- check "passing" []
            again <- check "passing" []
            pure $
              assertEqual "first" (ExitSuccess, [], []) (code, out, filter (`notElem` err) (evaluated "a" "passes" ++ ["running 1 flake checks...", building "passes", "all checks passed!"]))
                `andThen` assertEqual "end" ["all checks passed!", "warning: The check omitted these incompatible systems: a-b", "Use '--all-systems' to check all."] (reverse (take 3 (reverse err)))
                `andThen` assertEqual "again" (ExitSuccess, [], ["running 0 flake checks..."]) (runs again),
          comes "the first check that fails ends the command, with status 1" "failing" [] (ExitFailure 1, [], opening ++ evaluated "a" "first" ++ evaluated "b" "second" ++ ["running 2 flake checks...", building "first"] ++ failed (attribute "a" "first") "first" (exitedReason 3)),
          runTestM "with --keep-going each is built and reported" $ do
            (code, out, err) <- check "failing" ["--keep-going"]
            pure $
              assertEqual "status" (ExitFailure 1, []) (code, out)
                `andThen` assertEqual "built" [building "first", building "second"] (filter ("building " `T.isPrefixOf`) err)
                `andThen` assertEqual "reported" (Set.fromList [attribute "a" "first" <> "Cannot build '/nix/store/first.drv'.", attribute "b" "second" <> "Cannot build '/nix/store/second.drv'."]) (Set.fromList (filter ("error: failed to build" `T.isPrefixOf`) err))
                `andThen` assertEqual "end" ["error: some errors were encountered during the evaluation"] (take 1 (reverse err)),
          runTestM "an input that fails is reported at once and at the end, and the check that needs it with it" $ do
            (code, out, err) <- check "below" ["--keep-going"]
            let reason = exitedReason 3
                reports = Set.fromList [failed (attribute "a" "above") "above" "Reason: 1 dependency failed.", failed "error: build of '/nix/store/below.drv^*' failed: " "below" reason]
                expected = opening ++ evaluated "a" "above" ++ ["running 2 flake checks...", building "below"] ++ failed "error: " "below" reason
            pure $
              assertEqual "status" (ExitFailure 1, []) (code, out)
                `andThen` assertEqual "before" expected (take (length expected) err)
                `andThen` assertEqual "reports" reports (Set.fromList (chunksOf 4 (take 8 (drop (length expected) err)))),
          comes "without it the input alone is reported" "below" [] (ExitFailure 1, [], opening ++ evaluated "a" "above" ++ ["running 2 flake checks...", building "below"] ++ failed "error: build of '/nix/store/below.drv^*' failed: " "below" (exitedReason 3)),
          runTestM "an output that is wrong is reported before anything is built, and --keep-going reports each" $ do
            stopped <- check "wrong" ["--no-build"]
            (code, _, err) <- check "wrong" ["--no-build", "--keep-going"]
            let messages (_, _, said) = filter (\line -> "is not a derivation" `T.isInfixOf` line || "is not a function" `T.isInfixOf` line || "drvPath" `T.isInfixOf` line || "some errors" `T.isInfixOf` line) said
            pure $
              assertEqual "stopped" [onSystem "       error: flake attribute 'checks.SYSTEM.a' is not a derivation"] (messages stopped)
                `andThen` assertEqual "status" (ExitFailure 1) code
                `andThen` assertEqual "each" [onSystem "       error: flake attribute 'checks.SYSTEM.a' is not a derivation", onSystem "error: 'checks.SYSTEM.drvPath' does not exist", "       error: overlay is not a function, but an integer instead", "error: some errors were encountered during the evaluation"] (messages (code, [], err)),
          runTestM "an import from derivation is built, but not under --no-build, which writes no derivation" $ do
            -- Before the other, which leaves the derivation in the store.
            (left, _, err) <- check "importing" ["--no-build"]
            (code, _, _) <- check "importing" []
            pure (assertEqual "left" (ExitFailure 1, ["       error: path '/nix/store/1.drv' is not valid"]) (left, take 1 (reverse err)) `andThen` assertEqual "built" ExitSuccess code),
          runTestM "Hydra's jobs import from no derivation, unless a setting of the user or one taken from the flake says that they may" $ do
            let jobs name config args = (\(code, _, err) -> (code, any ("because the option 'allow-import-from-derivation' is disabled" `T.isSuffixOf`) err)) <$> run name config (["flake", "check"] ++ args)
            left <- jobs "jobs" "" []
            set <- jobs "jobs" "allow-import-from-derivation = true\n" []
            untaken <- jobs "allowing" "" ["--no-accept-flake-config"]
            taken <- jobs "allowing" "" ["--accept-flake-config"]
            pure (assertEqual "endings" [(ExitFailure 1, True), (ExitSuccess, False), (ExitFailure 1, True), (ExitSuccess, False)] [left, set, untaken, taken]),
          runTestM "under --no-build the outputs themselves import from no derivation, unless a setting says that they may" $ do
            let choosing config args = (\(code, _, err) -> (code, any ("because the option 'allow-import-from-derivation' is disabled" `T.isSuffixOf`) err)) <$> run "choosing" config (["flake", "check"] ++ args)
            built <- choosing "" []
            -- The store holds the derivation by now.
            left <- choosing "" ["--no-build"]
            set <- choosing "allow-import-from-derivation = true\n" ["--no-build"]
            pure (assertEqual "endings" [(ExitSuccess, False), (ExitFailure 1, True), (ExitSuccess, False)] [built, left, set]),
          runTestM "a check whose derivation the store does not hold is not built" $ do
            (code, _, err) <- check "unheld" []
            (asked, _, why) <- check "unheld" ["--print-out-paths"]
            pure $
              assertEqual "ending" (ExitSuccess, True) (code, "running 0 flake checks..." `elem` err)
                `andThen` assertEqual "asked for its paths" (ExitFailure 1, True) (asked, any ("/nix/store/absent.drv" `T.isInfixOf`) why),
          runTestM "a derivation that is checked and not built is in the store" $ do
            (code, _, err) <- run "packaged" "" ["flake", "check"]
            let named = mapMaybe (T.stripPrefix "derivation evaluated to /nix/store/") err
            written <- traverse (doesFileExist . (\name -> root </> "store" </> T.unpack name)) named
            pure (assertEqual "written" (ExitSuccess, [True]) (code, written)),
          runTestM "what a check fetched is in the store, and a second one asks for nothing" $
            fetchesOnce root run [("checked", ["check"]), ("checked-only", ["check", "--no-build"])],
          runTestM "an impure check finds what the command line and the configuration put on the search path" $ do
            let found = "found=" <> (root </> "searching" </> "found.nix")
                ending config args = (\(code, _, err) -> (code, any ("cannot look up '<found>' in pure evaluation mode" `T.isInfixOf`) err)) <$> run "searching" config (["flake", "check"] ++ args)
            flagged <- ending "" ["--impure", "-I", found]
            configured <- ending ("nix-path = " <> found <> "\n") ["--impure"]
            purely <- ending "" ["-I", found]
            pure (assertEqual "endings" [(ExitSuccess, False), (ExitSuccess, False), (ExitFailure 1, True)] [flagged, configured, purely]),
          runTestM "a check locks an input that is not locked, and writes the lock file unless a flag says otherwise" $ do
            createDirectoryIfMissing True (root </> "taking")
            BS.writeFile (root </> "taking" </> "flake.nix") (TE.encodeUtf8 ("{ inputs.leaf.url = \"path:" <> urlPathOf (root </> "leaf") <> "\"; outputs = { self, leaf }: { overlays.default = final: prev: { }; }; }"))
            let ending args = do
                  (code, _, err) <- check "taking" args
                  written <- doesFileExist (root </> "taking" </> "flake.lock")
                  pure (code, any ("requires lock file changes but they're not allowed due to '--no-update-lock-file'" `T.isInfixOf`) err, written)
            endings <- traverse ending [["--no-write-lock-file"], ["--no-update-lock-file"], ["--override-input", "leaf", "../passing"], []]
            pure (assertEqual "endings" [(ExitSuccess, False, False), (ExitFailure 1, True, False), (ExitSuccess, False, False), (ExitSuccess, False, True)] endings),
          runTestM "what a cache has is neither built nor downloaded, unless its paths are asked for" $ do
            let cache = root </> "cache"
                cached args = run "cached" ("substituters = " <> T.unpack (fileUrlOf cache) <> "\nrequire-sigs = false\n") (["flake", "check"] ++ args)
                counted (code, _, err) = (code, filter (\line -> any (`T.isPrefixOf` line) ["running ", "building "]) err)
            (_, key, _) <- run "cached" "" ["key", "generate-secret", "--key-name", "flake-check-1"]
            BS.writeFile (root </> "key") (TE.encodeUtf8 (T.concat key))
            (_, made, _) <- run "cached" "" ["flake", "check", "--print-out-paths"]
            let outputs = map T.unpack made
                names = map takeFileName outputs
                ran args = (\(code, _, _) -> code) <$> run "cached" "" args
                removed = ran (["store", "delete"] ++ names)
            pushed <- ran (["push", "--cache", T.unpack (fileUrlOf cache), "--secret-key-file", root </> "key"] ++ names)
            deleted <- removed
            left <- cached []
            fetchedYet <- traverse Dir.doesPathExist outputs
            asked <- cached ["--print-out-paths"]
            fetched <- traverse Dir.doesPathExist outputs
            -- What the cache sends is no longer what it says it has.
            deletedAgain <- removed
            archives <- Dir.listDirectory (cache </> "nar")
            for_ archives $ \archive -> BS.writeFile (cache </> "nar" </> archive) "broken"
            (failedCode, _, first) <- cached ["--print-out-paths"]
            (keptCode, _, both) <- cached ["--print-out-paths", "--keep-going"]
            let blamed err = [attributeName | line <- err, attributeName <- ["a", "b"], onSystem ("error: failed to build attribute 'checks.SYSTEM." <> attributeName <> "', build of '/nix/store/") `T.isPrefixOf` line]
            pure $
              assertEqual "moved" (2, replicate 3 ExitSuccess) (length names, [pushed, deleted, deletedAgain])
                `andThen` assertEqual "left" ((ExitSuccess, ["running 0 flake checks..."]), [False, False]) (counted left, fetchedYet)
                `andThen` assertEqual "asked" ((ExitSuccess, ["running 0 flake checks..."]), [True, True]) (counted asked, fetched)
                `andThen` assertEqual "a fetch that fails" (ExitFailure 1, 1) (failedCode, length (blamed first))
                `andThen` assertEqual "with --keep-going" (ExitFailure 1, ["a", "b"]) (keptCode, sort (blamed both)),
          runTestM "the paths of a check's outputs are printed in the order of their names" $ do
            (code, out, _) <- check "pair" ["--print-out-paths"]
            let printed = map (T.drop 33 . T.pack . takeFileName . T.unpack) out
            pure (assertEqual "printed" (ExitSuccess, True) (code, printed `elem` [["pair-dev", "pair", "single"], ["single", "pair-dev", "pair"]]))
        ]
          ++ [ runTestM "the outputs of each check are printed and linked in one order" $ do
                 (code, out, _) <- check "pair" ["--print-out-paths", "--out-link", "r"]
                 names <- filter ("r" `isPrefixOf`) <$> Dir.listDirectory (root </> "pair")
                 leads <- traverse (\name -> (,) name . drop 33 . takeFileName <$> Dir.getSymbolicLinkTarget (root </> "pair" </> name)) (sort names)
                 let printed = map (T.pack . takeFileName . T.unpack) out
                     pairFirst = [("r", "pair"), ("r-1", "single"), ("r-dev", "pair-dev")]
                     singleFirst = [("r", "single"), ("r-1", "pair"), ("r-1-dev", "pair-dev")]
                 pure $
                   assertEqual "status" ExitSuccess code
                     `andThen` assertEqual "one order" True ((map (T.drop 33) printed, leads) `elem` [(["pair-dev", "pair", "single"], pairFirst), (["single", "pair-dev", "pair"], singleFirst)])
             | links
             ]
  where
    searchingFlake = "{ outputs = { self }: { templates = import <found>; }; }"
    foundTemplate = "{ t = { path = ./.; description = \"found\"; }; }"
    importingJob = "{ hydraJobs.a = derivation { name = \"x${toString (import (good \"2\"))}\"; inherit system; builder = \"/none\"; }; }"
    chunksOf size items = case splitAt size items of
      (_, []) -> [items | not (null items)]
      (chunk, rest) -> chunk : chunksOf size rest

-- | @flake show@: the lines and the JSON it prints, and what of the
-- configuration it takes.
testFlakeShowCLI :: IO [Bool]
testFlakeShowCLI = withTestShell $ \shell -> do
  let flake name outputs = (name, [("flake.nix", outputsFlake shell outputs)])
  withFlakes
    "flake-show"
    [ flake "listed" "{ packages = { ${system}.default = good \"listed\"; a-b.default = 1; }; legacyPackages.${system}.old = good \"old\"; lib.f = throw \"unread\"; }",
      flake "importing" "{ checks.${system}.a = import (good \"1\"); }",
      ("searching", [("flake.nix", "{ outputs = { self }: { templates = import <found>; }; }"), ("found.nix", "{ t = { path = ./.; description = \"found\"; }; }")]),
      ("asking", [("flake.nix", "{ nixConfig.allow-import-from-derivation = \"yes?\"; outputs = { self }: { templates.\"a\\nb\" = { path = ./.; description = \"c\\nd\"; }; }; }")])
    ]
    $ \root run -> do
      let listing name config args = run name config (["flake", "show"] ++ args)
          onSystem = T.replace "SYSTEM" currentSystemStr
          drawn = map (T.replace "|   " "\x2502   " . T.replace "`---" "\x2514\x2500\x2500\x2500" . T.replace "|---" "\x251C\x2500\x2500\x2500" . onSystem)
          below (code, out, err) = (code, drop 1 out, err)
      sequence
        [ runTestM "the flake is named by the tree that was read, over its outputs" $ do
            (code, out, err) <- listing "listed" "" []
            pure $
              assertEqual "status" (ExitSuccess, []) (code, err)
                `andThen` assertEqual "flake" ["path:" <> urlPathOf (root </> "listed")] (map (T.takeWhile (/= '?')) (take 1 out))
                `andThen` assertEqual "lines" (sortedDrawn drawn) (Set.fromList (drop 1 out)),
          runTestM "the JSON is on one line, or indented when that is asked for" $ do
            (code, out, err) <- listing "listed" "" ["--json", "--all-systems"]
            (_, indented, _) <- listing "listed" "" ["--json", "--pretty"]
            pure $
              assertEqual "failed" (ExitSuccess, 1, [onSystem "warning: legacyPackages.SYSTEM omitted (use '--legacy' to show)", "warning: packages.a-b.default.name is not a derivation"]) (code, length out, err)
                `andThen` assertEqual "indented" True (length indented > 1),
          runTestM "an import from derivation is not built, unless a setting says that it may be" $ do
            left <- below <$> listing "importing" "" []
            built <- below <$> listing "importing" "allow-import-from-derivation = true\n" []
            pure $
              assertEqual "left" (ExitSuccess, drawn ["`---checks", "    `---SYSTEM", "        `---a omitted due to use of import from derivation"], []) left
                `andThen` assertEqual "built" (drawn ["`---checks", "    `---SYSTEM"], [onSystem "warning: checks.SYSTEM.a.name is not a derivation"]) ((\(_, out, err) -> (out, filter ("warning: " `T.isPrefixOf`) err)) built),
          runTestM "the flake's nixConfig is not read, whatever flag is given for it, and a control character is escaped" $ do
            listed <- traverse (fmap below . listing "asking" "") [[], ["--accept-flake-config"], ["--no-accept-flake-config"]]
            pure (assertEqual "lines" (replicate 3 (ExitSuccess, drawn ["`---templates", "    `---\"a\\nb\": template: c\\u000ad"], [])) listed),
          runTestM "what a listing fetched is in the store, and a second one asks for nothing" $
            fetchesOnce root run [("listed-once", ["show"])],
          runTestM "an impure listing finds what the command line puts on the search path" $ do
            listed <- below <$> listing "searching" "" ["--impure", "-I", "found=" <> (root </> "searching" </> "found.nix")]
            pure (assertEqual "lines" (ExitSuccess, drawn ["`---templates", "    `---t: template: found"], []) listed)
        ]
  where
    sortedDrawn drawn =
      Set.fromList . drawn $
        ["|---legacyPackages", "|   `---SYSTEM omitted (use '--legacy' to show)", "|---lib: unknown", "`---packages", "    |---a-b", "    |   `---default omitted (use '--all-systems' to show)", "    `---SYSTEM", "        `---default: package 'listed'"]

-- ---------------------------------------------------------------------------
-- What is known of a flake
-- ---------------------------------------------------------------------------

-- | The members of the object that a run printed.
printedObject :: Ran -> Map.Map Text Json
printedObject (_, out, _) = case parseJson (T.concat out) of
  Right (JsonObject members) -> members
  _ -> Map.empty

-- | @flake metadata@: what is printed of a flake, of its inputs and of a
-- repository with changes.
testFlakeMetadataCLI :: IO [Bool]
testFlakeMetadataCLI =
  withFlakes "flake-metadata" [("leaf", [("flake.nix", "{ description = \"one\\ntwo\"; outputs = { self }: throw \"evaluated\"; }")])] $ \root run -> do
    createDirectoryIfMissing True (root </> "mid")
    BS.writeFile (root </> "mid" </> "flake.nix") (TE.encodeUtf8 ("{ nixConfig.nothing = \"asked\"; inputs.leaf.url = \"path:" <> urlPathOf (root </> "leaf") <> "\"; outputs = inputs: { }; }"))
    _ <- makeGitFixture (root </> "tracked") [("flake.nix", "{ outputs = { self }: { }; }"), ("other", "1")]
    let metadata name args = run name "" (["flake", "metadata"] ++ args)
        labels (code, out, err) = (code, map (T.takeWhile (/= ':')) out, err)
        ofTree args = printedObject <$> metadata "tracked" ("--json" : args)
        change name = BS.writeFile (root </> "tracked" </> name)
        fingerprint = Map.lookup "fingerprint"
    first <- metadata "mid" []
    again <- metadata "mid" []
    leaf <- metadata "leaf" []
    leafInfo <- run "leaf" "" ["flake", "info"]
    json <- metadata "mid" ["--json", "--accept-flake-config"]
    clean <- ofTree []
    change "other" "2"
    changed <- ofTree []
    sameChange <- ofTree []
    change "other" "3"
    changedAgain <- ofTree []
    change ".gitmodules" "[submodule \"s\"]\n\tpath = s\n\turl = ./s\n"
    withSubmodule <- ofTree []
    sequence
      [ runTestM "the inputs are locked, the lock file is written, and what is known is printed" . pure $
          assertEqual "first" (ExitSuccess, True) ((\(code, _, err) -> (code, any ("warning: creating lock file" `T.isPrefixOf`) err)) first)
            `andThen` assertEqual "again" (ExitSuccess, ["Resolved URL", "Locked URL", "Path", "Last modified", "Fingerprint", "Inputs", "\x2514\x2500\x2500\x2500leaf"], []) (labels again),
        runTestM "nothing of the outputs is evaluated, and the description is one line" . pure $
          assertEqual "leaf" (ExitSuccess, ["Description:   one\\u000atwo"], []) ((\(code, out, err) -> (code, filter ("Description" `T.isPrefixOf`) out, err)) leaf),
        runTestM "flake info prints the same, after a warning that the name is deprecated" . pure $
          assertEqual "info" ((\(code, out, err) -> (code, out, "warning: 'nix flake info' is a deprecated alias for 'nix flake metadata'" : err)) leaf) leafInfo,
        runTestM "the JSON has the lines' values and the lock file, and nothing the flake asks for is used" . pure $
          assertEqual "said" [] ((\(_, _, err) -> err) json)
            `andThen` assertEqual "members" ["fingerprint", "lastModified", "locked", "locks", "original", "originalUrl", "path", "resolved", "resolvedUrl", "url"] (Map.keys (printedObject json))
            `andThen` assertEqual "fingerprint" [value | (_, out, _) <- [again], line <- out, Just value <- [T.stripPrefix "Fingerprint:   " line]] [value | Just (JsonString value) <- [fingerprint (printedObject json)]],
        runTestM "a repository with changes has a fingerprint of them, and one with submodules has none" . pure $
          assertEqual "revisions" [(True, False), (False, True)] (map (\known -> (Map.member "revision" known, Map.member "dirtyRevision" known)) [clean, changed])
            `andThen` assertEqual "there" [True, True, True, True, False] (map (isJust . fingerprint) [clean, changed, sameChange, changedAgain, withSubmodule])
            `andThen` assertEqual "different" 3 (Set.size (Set.fromList (map (fmap rendered . fingerprint) [clean, changed, sameChange, changedAgain]))),
        runTestM "the lock file may be kept from being written" $ do
          _ <- Dir.removeFile (root </> "mid" </> "flake.lock")
          (code, _, err) <- metadata "mid" ["--no-write-lock-file"]
          written <- doesFileExist (root </> "mid" </> "flake.lock")
          pure (assertEqual "kept" (ExitSuccess, True, False) (code, any ("warning: not writing modified lock file" `T.isPrefixOf`) err, written))
      ]
  where
    rendered value = case value of
      JsonString text -> text
      _ -> ""

-- ---------------------------------------------------------------------------
-- What a command fetched
-- ---------------------------------------------------------------------------

-- | Each command that fetches a flake or its inputs leaves their trees in the
-- store as valid ones, so that another run asks no server for them.
testFlakeFetchedCLI :: IO [Bool]
testFlakeFetchedCLI =
  withFlakes "flake-fetched" [("work", [("there", "")])] $ \root run ->
    withHttpServer (\target _ -> served [("of", target)]) $ \inputsAt inputsAsked _ ->
      withHttpServer (\target _ -> served (flakeWith inputsAt target)) $ \flakesAt flakesAsked _ -> do
        let valid = bracket (openStore testLogger (StoreDir (root </> "store"))) closeStore (queryAllValidPaths . stDB)
            trees = length . filter ("-source" `T.isSuffixOf`)
            keeps (name, fetched, arguments) = runTestM ("flake " <> name <> " leaves what it fetched in the store, and fetches nothing the next time") $ do
              let once time = (\(code, _, _) -> code) <$> run "work" "" ("flake" : arguments time (T.unpack (flakesAt <> "/" <> name <> ".tar")))
                  asked = traverse (fmap (length . filter (== "/" <> TE.encodeUtf8 name <> ".tar"))) [flakesAsked, inputsAsked]
              before <- trees <$> valid
              first <- once 1
              after <- trees <$> valid
              askedFirst <- asked
              second <- once 2
              askedThen <- asked
              pure $
                assertEqual "ended" (ExitSuccess, ExitSuccess) (first, second)
                  `andThen` assertEqual "asked for the flake and its input" fetched askedFirst
                  `andThen` assertEqual "valid" (sum fetched) (after - before)
                  `andThen` assertEqual "asked again" fetched askedThen
        traverse keeps commands
  where
    -- A command, how often it is to ask for the flake and for its input, and
    -- its arguments for the first and the second run.
    commands :: [(Text, [Int], Int -> String -> [String])]
    commands =
      [ ("metadata", [1, 1], \_ flake -> ["metadata", "--no-write-lock-file", flake]),
        ("prefetch", [1, 0], \_ flake -> ["prefetch", flake]),
        ("prefetch-inputs", [1, 1], \_ flake -> ["prefetch-inputs", "--no-write-lock-file", flake]),
        ("archive", [1, 1], \_ flake -> ["archive", "--no-write-lock-file", flake]),
        ("clone", [1, 0], \time flake -> ["clone", flake, "--dest", "clone" <> show time]),
        ("init", [1, 1], \_ flake -> ["init", "--template", flake]),
        ("new", [1, 1], \_ flake -> ["new", "new", "--template", flake])
      ]
    -- A tarball of a tree with these files.
    served files =
      Send . httpResponse "200 OK" . BL.toStrict . Tar.write $
        tarDir "tree" : [tarFile ("tree/" <> file) (BL.fromStrict text) | (file, text) <- files]
    -- Each target's tree is another, as it names the target.  Evaluating the
    -- template needs the input only once it has read all else.  The flake of
    -- @flake metadata@ has no lock file, since that fetches an input only to
    -- lock it.
    flakeWith inputsAt target =
      [ ("flake.nix", "{ inputs.source = { url = \"" <> TE.encodeUtf8 inputsAt <> target <> "\"; flake = false; }; outputs = { self, source }: { templates.default = { path = ./.; welcomeText = source.narHash; }; }; }"),
        ("of", target)
      ]
        ++ [("flake.lock", lockOf (TE.encodeUtf8 inputsAt <> target) target) | target /= "/metadata.tar"]
    lockOf url target =
      let input = "\"type\":\"tarball\",\"url\":\"" <> url <> "\"}"
          narHash = narHashText (sha256Digest (NAR.serialise (NAR.NarDirectory [("of", NAR.NarRegular False target)])))
       in "{\"nodes\":{\"root\":{\"inputs\":{\"source\":\"source\"}},\"source\":{\"flake\":false,\"locked\":{\"narHash\":\"" <> narHash <> "\"," <> input <> ",\"original\":{" <> input <> "}},\"root\":\"root\",\"version\":7}"

-- ---------------------------------------------------------------------------
-- Fetching a flake's trees
-- ---------------------------------------------------------------------------

-- | @flake prefetch@, @flake archive@ and @flake clone@.
testFlakeTreesCLI :: IO [Bool]
testFlakeTreesCLI =
  withFlakes "flake-trees" [("leaf", [("flake.nix", "{ outputs = { self }: { }; }")]), ("changed", [("flake.nix", "{ outputs = { self }: { is = \"changed\"; }; }")]), ("present", [("flake.nix", "{ outputs = { self }: { is = \"present\"; }; }")]), ("tree", [("file", "text")]), ("work", [("there", "")])] $ \root run -> do
    links <- symlinksAvailable
    for_ ["mid", "partly"] $ createDirectoryIfMissing True . (root </>)
    BS.writeFile (root </> "partly" </> "flake.nix") (TE.encodeUtf8 ("{ inputs.a.url = \"path:" <> urlPathOf (root </> "changed") <> "\"; inputs.b.url = \"path:" <> urlPathOf (root </> "present") <> "\"; outputs = inputs: { }; }"))
    BS.writeFile (root </> "mid" </> "flake.nix") (TE.encodeUtf8 ("{ inputs.leaf.url = \"path:" <> urlPathOf (root </> "leaf") <> "\"; inputs.same.follows = \"leaf\"; outputs = inputs: { }; }"))
    commits <- makeGitFixture (root </> "repository") [("flake.nix", "{ outputs = { self }: { }; }")]
    let flake name args = run name "" ("flake" : args)
        inStore path = Dir.doesPathExist (root </> "store" </> takeFileName (T.unpack path))
        gitUrl = "git+file://" <> T.unpack (urlPathOf (root </> "repository"))
        withoutUrl = T.replace (urlPathOf root) "ROOT"
        upToQuery = T.takeWhile (/= '?') . withoutUrl
        paths value = case value of
          JsonObject members -> [path | Just (JsonString path) <- [Map.lookup "path" members]] ++ concat [paths inner | Just (JsonObject inputs) <- [Map.lookup "inputs" members], inner <- Map.elems inputs]
          _ -> []
        printed (_, out, _) = fromRight JsonNull (parseJson (T.concat out))
    sequence $
      [ runTestM "flake prefetch puts a tree that holds no flake into the store, and says where" $ do
          (code, out, err) <- flake "work" ["prefetch", "path:../tree"]
          json <- flake "work" ["prefetch", "--json", "path:../tree"]
          let known = printedObject json
              said = [(path, hash) | Just (JsonString path) <- [Map.lookup "storePath" known], Just (JsonString hash) <- [Map.lookup "hash" known]]
          held <- traverse (inStore . fst) said
          pure $
            assertEqual "json" (["hash", "locked", "original", "storePath"], [True]) (Map.keys known, held)
              `andThen` assertEqual "line" (ExitSuccess, [], [True]) (code, out, [("Downloaded 'path:ROOT/tree?lastModified=" `T.isPrefixOf` withoutUrl line) && (("' to '" <> path <> "' (hash '" <> hash <> "').") `T.isSuffixOf` line) | line <- err, (path, hash) <- said]),
        runTestM "flake archive tells the same store paths whether it fetches the inputs or not, and then they are there" $ do
          _ <- flake "mid" ["lock"]
          worked <- flake "mid" ["archive", "--json", "--dry-run"]
          fetched <- flake "mid" ["archive", "--json"]
          quiet <- flake "mid" ["archive"]
          held <- traverse inStore (paths (printed fetched))
          pure $
            assertEqual "same" (printed worked) (printed fetched)
              `andThen` assertEqual "there" [True, True] held
              `andThen` assertEqual "quiet" (ExitSuccess, [], []) quiet,
        runTestM "flake prefetch-inputs fetches each input once, and says which" $ do
          ran <- flake "mid" ["prefetch-inputs"]
          pure (assertEqual "ran" (ExitSuccess, [], ["fetching 'path:ROOT/leaf"]) ((\(code, out, err) -> (code, out, map upToQuery err)) ran)),
        runTestM "an input that cannot be fetched is told of, and keeps no other from being fetched" $ do
          _ <- flake "partly" ["lock"]
          -- The hash of its first input is made another, so that no store has it.
          locked <- TE.decodeUtf8 <$> BS.readFile (root </> "partly" </> "flake.lock")
          let from mark = snd . T.breakOn mark
              hash = T.take 51 (from "sha256-" (from "\"a\": {" locked))
          BS.writeFile (root </> "partly" </> "flake.lock") (TE.encodeUtf8 (T.replace hash ("sha256-" <> T.replicate 43 "A" <> "=") locked))
          worked <- flake "partly" ["archive", "--json", "--dry-run"]
          (code, out, err) <- flake "partly" ["prefetch-inputs"]
          held <- traverse inStore (drop 1 (paths (printed worked)))
          let (fetching, others) = partition ("fetching '" `T.isPrefixOf`) err
          pure $
            assertEqual "ended" (ExitFailure 1, []) (code, out)
              `andThen` assertEqual "fetching" ["fetching 'path:ROOT/changed", "fetching 'path:ROOT/present"] (map upToQuery fetching)
              `andThen` assertEqual "why" True (any (\line -> "NAR hash mismatch in input 'path:ROOT/changed" `T.isInfixOf` withoutUrl line) others)
              `andThen` assertEqual "no more is said" (take 1 (reverse fetching)) (take 1 (reverse err))
              `andThen` assertEqual "in the store" [False, True] held,
        runTestM "flake clone clones a repository" $ do
          (code, _, _) <- flake "work" ["clone", gitUrl, "--dest", "cloned"]
          at <- fixtureGit (root </> "work" </> "cloned") ["rev-parse", "HEAD"]
          pure (assertEqual "cloned" (ExitSuccess, commits) (code, [at])),
        fails "but not at a revision" (flake "work" ["clone", gitUrl <> "?rev=" <> concatMap T.unpack commits, "--dest", "at"]) ["error: cloning a specific revision is not implemented"],
        runTestM "and copies any other tree, where nothing is yet" $ do
          first <- flake "work" ["clone", "path:../tree", "--dest", "copied"]
          copied <- BS.readFile (root </> "work" </> "copied" </> "file")
          again <- flake "work" ["clone", "path:../tree", "--dest", "copied"]
          pure (assertEqual "copied" ((ExitSuccess, [], []), "text") (first, copied) `andThen` assertEqual "again" (ExitFailure 1, [], ["error: cannot clone into existing path \"copied\""]) again),
        runTestM "a separator after the name of the copy is no part of it" $ do
          first <- flake "work" ["clone", "path:../tree", "--dest", "parted/"]
          copied <- BS.readFile (root </> "work" </> "parted" </> "file")
          again <- flake "work" ["clone", "path:../tree", "--dest", "parted//"]
          pure (assertEqual "copied" ((ExitSuccess, [], []), "text") (first, copied) `andThen` assertEqual "again" (ExitFailure 1, [], ["error: cannot clone into existing path \"parted//\""]) again),
        fails "it has to be told where to" (flake "work" ["clone", gitUrl]) ["error: missing flag '--dest'"],
        fails "an empty path is no answer to that" (flake "work" ["clone", gitUrl, "--dest", ""]) ["error: missing flag '--dest'"]
      ]
        ++ [ runTestM "a link keeps a tree that was fetched" $ do
               (code, _, _) <- flake "work" ["prefetch", "path:../tree", "--out-link", "kept"]
               target <- Dir.getSymbolicLinkTarget (root </> "work" </> "kept")
               pure (assertEqual "linked" (ExitSuccess, "source") (code, drop 33 (takeFileName target)))
           | links
           ]

-- ---------------------------------------------------------------------------
-- Templates
-- ---------------------------------------------------------------------------

-- | @flake init@ and @flake new@.
testFlakeTemplateCLI :: IO [Bool]
testFlakeTemplateCLI =
  withFlakes
    "flake-template"
    [ ("templates", [("flake.nix", "{ outputs = { self }: { templates = { default = { path = ./start; }; welcoming = { path = ./start/src; welcomeText = \"# Hello\\n\\tthere\"; }; git = { path = ./git; }; stored = { path = \"${./start}/src\"; }; none = { }; found.path = <there>; telling = { path = ./start/src; welcomeText = \"made from ${./start}\"; }; numbered = { path = ./start; welcomeText = 1; }; plain = 1; linking.path = ./linking; accented.path = ./accented; }; }; }")]),
      ("templates" </> "start", [("flake.nix", "{ }\n")]),
      ("templates" </> "start" </> "src", [("run.sh", "#!/bin/sh\n")]),
      ("templates" </> "linking" </> "src", [("run.sh", "#!/bin/sh\n")]),
      ("templates" </> "git", [("kept", "")]),
      ("templates" </> "git" </> ".git", [("config", "[core]\n\tfsmonitor = false\n")]),
      ("outside", [("nothing", "")])
    ]
    $ \root run -> do
      links <- symlinksAvailable
      when links $ do
        Dir.createDirectoryLink "src" (root </> "templates" </> "linking" </> "to-directory")
        Dir.createFileLink ("src" </> "run.sh") (root </> "templates" </> "linking" </> "to-file")
      -- A name whose accent is a character of its own.
      createDirectoryIfMissing True (root </> "templates" </> "accented")
      for_ (hostPathFromBytes "cafe\204\129") $ \name -> do
        file <- OP.decodeFS name
        BS.writeFile (root </> "templates" </> "accented" </> file) ""
      closes <- closesDirectories (root </> "outside")
      let place name = createDirectoryIfMissing True (root </> name)
          from template = ["-t", "path:../templates" <> template]
          initIn name template = place name *> run name "" (["flake", "init"] ++ from template)
          same (code, out, err) = (code, out, map (T.replace "\\" "/" . T.replace (T.pack root) "ROOT") err)
          source = T.replace "/nix/store/" "STORE/"
          withoutHash line = case T.breakOn "STORE/" (source line) of
            (start, path) | not (T.null path) -> start <> "STORE/" <> T.drop 39 path
            _ -> line
          said (code, out, err) = (code, out, map withoutHash err)
          wrote name = "wrote: \"ROOT/" <> name <> "\""
          contents name = BS.readFile (root </> name)
      sequence $
        [ runTestM "flake init makes the default template's files, and leaves them the next time" $ do
            first <- same <$> initIn "empty" ""
            again <- said . same <$> initIn "empty" ""
            made <- traverse (contents . ("empty" </>)) ["flake.nix", "src" </> "run.sh"]
            pure $
              assertEqual "first" (ExitSuccess, [], [wrote "empty/flake.nix", wrote "empty/src/run.sh", wrote "empty/src"]) first
                `andThen` assertEqual "again" (ExitSuccess, [], ["skipping identical file: STORE/source/start/flake.nix", "skipping identical file: STORE/source/start/src/run.sh", wrote "empty/src"]) again
                `andThen` assertEqual "made" ["{ }\n", "#!/bin/sh\n"] made,
          runTestM "what is there with other contents stays, the rest is written, and the status is 1" $ do
            place "begun"
            BS.writeFile (root </> "begun" </> "flake.nix") "mine"
            ran <- said . same <$> initIn "begun" ""
            mine <- contents ("begun" </> "flake.nix")
            pure $
              assertEqual "ran" (ExitFailure 1, [], ["refusing to overwrite existing file \"ROOT/begun/flake.nix\"", " please merge it manually with 'STORE/source/start/flake.nix'", wrote "begun/src/run.sh", wrote "begun/src", "error: encountered 1 conflicts - see above"]) ran
                `andThen` assertEqual "mine" "mine" mine,
          runTestM "flake new makes the directory, and a welcome ends what is said" $ do
            ran <- same <$> run "outside" "" (["flake", "new", "made" </> "deep"] ++ from "#welcoming")
            pure (assertEqual "ran" (ExitSuccess, [], [wrote "outside/made/deep/run.sh", "", "", "# Hello", "        there", ""]) ran),
          runTestM "a welcome may name a path of the store" $ do
            (code, _, err) <- run "outside" "" (["flake", "new", "told"] ++ from "#telling")
            pure (assertEqual "told" (ExitSuccess, [True]) (code, [("made from /nix/store/" `T.isPrefixOf` line) && ("-start" `T.isSuffixOf` line) | line <- err, "made from" `T.isPrefixOf` line])),
          runTestM "a template may be in what the store holds of a string" $ do
            (code, _, _) <- initIn "stored" "#stored"
            made <- contents ("stored" </> "run.sh")
            pure (assertEqual "made" (ExitSuccess, "#!/bin/sh\n") (code, made)),
          runTestM "under --impure a template may be in the search path, which is empty without it" $ do
            place "searched"
            let search purity = run "searched" ("nix-path = there=" <> (root </> "templates" </> "start") <> "\n") (["flake", "init"] ++ purity ++ from "#found")
            (purely, _, _) <- search []
            (impure, _, _) <- search ["--impure"]
            made <- contents ("searched" </> "flake.nix")
            pure (assertEqual "endings" (ExitFailure 1, ExitSuccess, "{ }\n") (purely, impure, made)),
          runTestM "in a repository Git is told of what was written, and of nothing else that is there" $ do
            _ <- makeGitFixture (root </> "tracked") [(".gitignore", ".env\n")]
            place ("tracked" </> "src")
            for_ [".env", "loose"] $ \name -> BS.writeFile (root </> "tracked" </> "src" </> name) "secret"
            (code, _, _) <- initIn "tracked" ""
            known <- fixtureGit (root </> "tracked") ["ls-files"]
            pure (assertEqual "known" (ExitSuccess, [".gitignore", "flake.nix", "src/run.sh"]) (code, T.lines known)),
          runTestM "Git is told of a file whatever characters its name is spelled in" $ do
            _ <- makeGitFixture (root </> "spelled") [("README", "")]
            (code, _, _) <- initIn "spelled" "#accented"
            known <- fixtureGit (root </> "spelled") ["ls-files"]
            pure (assertEqual "known" (ExitSuccess, 2) (code, length (T.lines known))),
          runTestM "a file in conflict that is written again stays in conflict" $ do
            let repository = root </> "conflicting"
                commit text = BS.writeFile (repository </> "flake.nix") text *> fixtureGit repository ["commit", "--quiet", "--all", "-m", "change"]
            _ <- makeGitFixture repository [("flake.nix", "base")]
            _ <- fixtureGit repository ["checkout", "--quiet", "-b", "side"]
            _ <- commit "side"
            _ <- fixtureGit repository ["checkout", "--quiet", "-"]
            _ <- commit "here"
            merged <- try (fixtureGit repository ["merge", "side"])
            Dir.removeFile (repository </> "flake.nix")
            (code, _, _) <- initIn "conflicting" ""
            unmerged <- fixtureGit repository ["ls-files", "--unmerged"]
            pure (assertEqual "conflict" (True, ExitSuccess, 3) (isLeft (merged :: Either IOException Text), code, length (T.lines unmerged))),
          runTestM "where Git would not take a file, nothing is written" $ do
            let repository = root </> "divided"
            commits <- makeGitFixture repository [("README", "")]
            _ <- fixtureGit repository ["update-index", "--add", "--cacheinfo", "160000," <> T.unpack (T.concat commits) <> ",src"]
            place ("divided" </> "src")
            (code, _, err) <- initIn "divided" ""
            left <- (,) <$> doesFileExist (repository </> "flake.nix") <*> Dir.listDirectory (repository </> "src")
            pure (assertEqual "refused" (ExitFailure 1, ["error: program \"git\" failed with exit code 128"], (False, [])) (code, take 1 (reverse err), left)),
          runTestM "a repository's own directory in a template is left out, with a warning" $ do
            (code, _, err) <- said . same <$> initIn "guarded" "#git"
            copied <- Dir.doesPathExist (root </> "guarded" </> ".git")
            pure (assertEqual "left out" (ExitSuccess, ["warning: leaving out 'STORE/source/git/.git' and all that is below it, which would be a Git repository's own", wrote "guarded/kept"], False) (code, err, copied)),
          runTestM "a template the flake has not, and one with no path, are refused before anything is written" $ do
            absent <- initIn "nothing" "#absent"
            none <- initIn "nothing" "#none"
            plain <- initIn "nothing" "#plain"
            numbered <- initIn "nothing" "#numbered"
            left <- Dir.listDirectory (root </> "nothing")
            pure $
              assertEqual "refused" [(ExitFailure 1, [], ["error: flake 'path:" <> urlPathOf (root </> "templates") <> "' does not provide attribute 'templates.absent' or 'absent'"]), (ExitFailure 1, [], ["error: attribute 'templates.none.path' does not exist"]), (ExitFailure 1, [], ["error: attribute 'templates.plain.path' does not exist"]), (ExitFailure 1, [], ["error: 'templates.numbered.welcomeText' is not a string but an integer"])] [absent, none, plain, numbered]
                `andThen` assertEqual "left" [] left,
          fails "flake new has to be told where to" (run "outside" "" ["flake", "new"]) ["error: flake new takes the DIRECTORY to make"]
        ]
          ++ [ runTestM "a link in the place of a directory is not followed" $ do
                 place "linked"
                 Dir.createDirectoryLink (root </> "outside") (root </> "linked" </> "src")
                 (code, _, err) <- said . same <$> initIn "linked" ""
                 through <- doesFileExist (root </> "outside" </> "run.sh")
                 pure (assertEqual "kept" (ExitFailure 1, [wrote "linked/flake.nix", "refusing to overwrite existing file \"ROOT/linked/src\"", " please merge it manually with 'STORE/source/start/src'", "error: encountered 1 conflicts - see above"], False) (code, err, through))
             | links
             ]
          ++ [ runTestM "the links of a template lead to what they led to, one to a directory and one to a file" $ do
                 (code, _, _) <- initIn "leading" "#linking"
                 targets <- traverse (fmap (T.replace "\\" "/" . T.pack) . Dir.getSymbolicLinkTarget . ((root </> "leading") </>)) ["to-directory", "to-file"]
                 through <- traverse (contents . ("leading" </>)) ["to-directory" </> "run.sh", "to-file"]
                 pure (assertEqual "led" (ExitSuccess, ["src", "src/run.sh"], ["#!/bin/sh\n", "#!/bin/sh\n"]) (code, targets, through))
             | links
             ]
          ++ [ runTestM "Git is told of what was written before a failure" $ do
                 let closed = root </> "partly" </> "src"
                 _ <- makeGitFixture (root </> "partly") [("README", "")]
                 createDirectoryIfMissing True closed
                 (code, _, _) <- closing closed (initIn "partly" "")
                 known <- fixtureGit (root </> "partly") ["ls-files"]
                 left <- Dir.listDirectory closed
                 pure (assertEqual "known" (ExitFailure 1, ["README", "flake.nix"], []) (code, T.lines known, left))
             | closes
             ]
  where
    -- An action while no file can be made in a directory, and whether this
    -- account is one that can be kept from making one.
    closing directory action = do
      open <- Dir.getPermissions directory
      Dir.setPermissions directory (Dir.setOwnerWritable False open)
      action `finally` Dir.setPermissions directory open
    closesDirectories directory = isLeft <$> closing directory (try (BS.writeFile (directory </> "new") "") :: IO (Either IOException ()))

-- ---------------------------------------------------------------------------
-- Upgrades
-- ---------------------------------------------------------------------------

-- | A flake that asks for these settings, with these packages, each given by its
-- name and an expression.
flakeOf :: Text -> [(Text, Text)] -> Text
flakeOf settings packages =
  "{ nixConfig = " <> settings <> "; outputs = { self }: { packages." <> currentSystemStr <> " = { " <> foldMap (\(name, expression) -> name <> " = " <> expression <> "; ") packages <> "}; }; }"

-- | A derivation of a name with these outputs, which the shell given makes by
-- a script that finds the host's tools.
madeBy :: Text -> Text -> [Text] -> Text -> Text
madeBy shell name outputs script =
  "derivation { name = \"" <> name <> "\"; outputs = [ " <> T.unwords (map (\output -> "\"" <> output <> "\"") outputs) <> " ]; system = \"" <> currentSystemStr <> "\"; builder = " <> nixQuotedPath (T.unpack shell) <> "; " <> hostToolsAttrs <> "args = [ \"-c\" \"" <> script <> "\" ]; }"

-- | The elements of the profile at a path, by their names.
profileElements :: FilePath -> IO (Map.Map Text Json)
profileElements profile = do
  manifest <- BS.readFile (profile </> "manifest.json")
  pure $ case parseJson (TE.decodeUtf8Lenient manifest) of
    Right (JsonObject top) | Just (JsonObject held) <- Map.lookup "elements" top -> held
    _ -> Map.empty

jsonMember :: Text -> Json -> Maybe Json
jsonMember name = \case
  JsonObject members -> Map.lookup name members
  _ -> Nothing

-- | The names of an element's store paths, each with its hash.
elementPathNames :: Json -> [FilePath]
elementPathNames element = [takeFileName (T.unpack path) | Just (JsonArray paths) <- [jsonMember "storePaths" element], JsonString path <- paths]

-- | The names of those paths alone.
elementNames :: Json -> [String]
elementNames = map (drop 33) . elementPathNames

-- | The generation a profile links to, by its link's name.
profileGeneration :: FilePath -> IO FilePath
profileGeneration = fmap takeFileName . Dir.getSymbolicLinkTarget

-- | What a run said but for the lines of its builds, each up to the hash of a
-- locked reference.
told :: Ran -> [Text]
told (_, _, err) = [T.takeWhile (/= '?') line | line <- err, not ("building '" `T.isPrefixOf` line)]

ranWith :: Ran -> ExitCode
ranWith (code, _, _) = code

leftAsItWas :: Text
leftAsItWas = "The profile is as it was."

-- | What @profile upgrade@ makes of flakes that change on the disk.
testFlakeUpgradeCLI :: IO [Bool]
testFlakeUpgradeCLI = withTestShell $ \shell -> do
  let made name outputs = madeBy shell name outputs "printf made > $out; if [ -n \\\"$dev\\\" ]; then printf dev > $dev; fi"
      package name version = (name, made (name <> "-" <> version) ["out"])
      two version = ("two", made ("two-" <> version) ["out", "dev"])
      named settings version = flakeOf settings [package "steady" "1.0", two version]
      other settings version = flakeOf settings [package "broken" version]
  withFlakes
    "flake-upgrade"
    [ ("named", [("flake.nix", named "{ }" "1.0"), ("outputs.nix", outputsFile shell)]),
      ("other", [("flake.nix", other "{ }" "1.0")]),
      ("clash", [("flake.nix", clashing shell "left" "right" "1.0")])
    ]
    $ \root run -> do
      links <- symlinksAvailable
      let profile = root </> "profile"
          command verb args = run "named" "" (["profile", verb, "--profile", profile] ++ args)
          add = command "add"
          upgrade = command "upgrade"
          generation = profileGeneration profile
          write directory = BS.writeFile (root </> directory </> "flake.nix") . TE.encodeUtf8
          attribute name = "packages." <> currentSystemStr <> "." <> name
          flakeUrl directory = "path:" <> urlPathOf (root </> directory)
          upgrading directory name = "upgrading '" <> attribute name <> "' from flake '" <> flakeUrl directory
          versions (_, out, _) = case parseJson (T.concat out) of
            Right (JsonObject packages) -> Map.map (\reported -> map (`jsonMember` reported) ["version", "newVersion"]) packages
            _ -> Map.empty
          unsourced = "warning: Found package 'two', but it was not added from a flake, so it can't be checked for upgrades!"
          lastOf n lines' = drop (length lines' - n) lines'
          trusting answers = createDirectoryIfMissing True (root </> "data") >> BS.writeFile (root </> "data" </> "trusted-settings.json") answers
      if not links
        then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
        else do
          mapM_ add [[".#two^dev", "--priority", "3"], [".#steady"], [T.unpack (flakeUrl "other") <> "#broken"], ["--file", "outputs.nix", "two^out"]]
          start <- generation
          current <- upgrade ["--all"]
          afterCurrent <- generation
          write "named" (named "{ }" "2.0")
          first <- upgrade ["--all", "--dry-run", "--json"]
          second <- upgrade ["--all", "--dry-run"]
          afterDry <- generation
          upgraded <- upgrade ["--all"]
          afterUpgrade <- generation
          held <- profileElements profile
          again <- upgrade ["--all"]
          none <- upgrade ["absent"]
          noneReported <- upgrade ["absent", "--dry-run", "--json"]
          afterAgain <- generation
          _ <- command "rollback" []
          rolledBack <- profileElements profile
          _ <- upgrade ["two"]
          afterRollback <- generation
          heldAfterRollback <- profileElements profile
          -- The first flake that is built does not build.
          write "named" (named "{ }" "3.0")
          write "other" (flakeOf "{ }" [("broken", madeBy shell "broken-3.0" ["out"] "exit 1")])
          failed <- upgrade ["--all"]
          afterFailed <- generation
          write "other" (other "{ allow-import-from-derivation = false; }" "3.0")
          asking <- upgrade ["broken", "--dry-run"]
          -- The user takes accept-flake-config of the first flake that is read.
          write "other" (other "{ accept-flake-config = true; }" "3.0")
          write "named" (named "{ allow-import-from-derivation = false; }" "3.0")
          trusting "{\"accept-flake-config\":{\"true\":true}}"
          accepting <- upgrade ["--all", "--dry-run"]
          -- The user takes a setting of the first flake that would stop the
          -- second one.
          write "other" (other "{ allow-import-from-derivation = false; }" "3.0")
          write "named" (flakeOf "{ }" [package "steady" "1.0", ("two", made ("two-${builtins.readFile (" <> made "version" ["out"] <> ")}") ["out", "dev"])])
          trusting "{\"allow-import-from-derivation\":{\"false\":true}}"
          importing <- upgrade ["--all", "--dry-run"]
          besideSetting <- upgrade ["--all"]
          heldBesideSetting <- profileElements profile
          write "other" ("{ outputs = { self }: { " <> attribute "broken" <> " = builtins.toFile \"stored\" \"stored\"; }; }")
          noPackage <- upgrade ["broken"]
          write "other" "{ outputs = { self }: { }; }"
          gone <- upgrade ["broken", "--dry-run"]
          write "named" (named "{ }" "4.0")
          Dir.removeDirectoryRecursive (root </> "other")
          beforeUnfetched <- generation
          unfetched <- upgrade ["--all"]
          afterUnfetched <- generation
          let clashes verb args = run "clash" "" (["profile", verb, "--profile", root </> "clashing"] ++ args)
          _ <- clashes "add" [".#a"]
          _ <- clashes "add" [".#b"]
          beforeClash <- profileGeneration (root </> "clashing")
          write "clash" (clashing shell "same" "same" "2.0")
          clashed <- clashes "upgrade" ["--all"]
          afterClash <- profileGeneration (root </> "clashing")
          sequence
            [ runTestM "where no flake has changed the profile is left, and only a package from no flake is warned of" . pure $
                assertEqual "said" (ExitSuccess, [unsourced]) (ranWith current, told current) `andThen` assertEqual "generation" start afterCurrent,
              runTestM "--dry-run says what there is to upgrade and leaves the profile, once and again" . pure $
                assertEqual "said" (replicate 2 (ExitSuccess, [unsourced, upgrading "named" "steady", upgrading "named" "two"])) [(ranWith ran, told ran) | ran <- [first, second]]
                  `andThen` assertEqual "generation" start afterDry,
              runTestM "with --json it prints the packages whose store paths would change, and their versions" . pure $
                assertEqual "report" (Map.singleton "two" [Just (JsonString "1.0"), Just (JsonString "2.0")]) (versions first),
              runTestM "every package goes into one generation, under its name and priority, for the outputs it was added for" . pure $
                assertEqual "status" ExitSuccess (ranWith upgraded)
                  `andThen` assertEqual "generation" (nextOf start) afterUpgrade
                  `andThen` assertEqual "paths" (Map.fromList [("broken", ["broken-1.0"]), ("steady", ["steady-1.0"]), ("two", ["two-2.0-dev"]), ("two-1", ["two"])]) (Map.map elementNames held)
                  `andThen` assertEqual "recorded" (Just [Just (JsonInt 3), Just (JsonString (flakeUrl "named")), Just (JsonString (attribute "two"))]) ((\element -> map (`jsonMember` element) ["priority", "originalUrl", "attrPath"]) <$> Map.lookup "two" held),
              runTestM "a second upgrade makes no generation, nor does one of a package that is not there" . pure $
                assertEqual "said" [(ExitSuccess, [unsourced]), (ExitSuccess, ["warning: Package name 'absent' does not match any packages in the profile.", "warning: No packages to upgrade. Use 'nova-nix profile list' to see the current profile."])] [(ranWith ran, told ran) | ran <- [again, none]]
                  `andThen` assertEqual "generation" afterUpgrade afterAgain,
              runTestM "and its report is of none" . pure $
                assertEqual "report" (ExitSuccess, ["{}"]) ((\(code, out, _) -> (code, out)) noneReported),
              runTestM "a rollback brings back what was upgraded, and an upgrade after it is a generation of its own" . pure $
                assertEqual "rolled back" (Just ["two-1.0-dev"]) (elementNames <$> Map.lookup "two" rolledBack)
                  `andThen` assertEqual "upgraded" (Just ["two-2.0-dev"], Just ["steady-1.0"]) (elementNames <$> Map.lookup "two" heldAfterRollback, elementNames <$> Map.lookup "steady" heldAfterRollback)
                  `andThen` assertEqual "generation" (nextOf afterUpgrade) afterRollback,
              runTestM "one package that does not build stops them all, and those not built are named after why" . pure $
                assertEqual "said" (["error: not built: 'broken', 'two'", leftAsItWas], True) (lastOf 2 (told failed), ranWith failed /= ExitSuccess)
                  `andThen` assertEqual "generation" afterRollback afterFailed,
              runTestM "a setting that is not used is warned of with the flake that asks for it" . pure $
                assertEqual "warned" True (("warning: ignoring untrusted flake configuration setting 'allow-import-from-derivation' of flake '" <> flakeUrl "other" <> "'.") `elem` told asking),
              runTestM "a flake that says to accept every flake's settings, and may, does not speak for the next, and each is settled before any is evaluated" . pure $
                let settling = takeWhile (not . ("upgrading '" `T.isPrefixOf`)) (told accepting)
                 in assertEqual "said" [True, True] [any (begins `T.isPrefixOf`) settling | begins <- ["Using saved setting for 'accept-flake-config = true'", "warning: ignoring untrusted flake configuration setting 'allow-import-from-derivation' of flake '" <> flakeUrl "named"]],
              runTestM "--dry-run builds what an import needs" . pure $
                assertEqual "said" (ExitSuccess, [upgrading "other" "broken", upgrading "named" "steady", upgrading "named" "two"]) (ranWith importing, filter ("upgrading '" `T.isPrefixOf`) (told importing)),
              runTestM "a setting that one flake asks for does not hold for another" . pure $
                assertEqual "upgraded" (ExitSuccess, Just ["broken-3.0"], Just ["two-made-dev"]) (ranWith besideSetting, elementNames <$> Map.lookup "broken" heldBesideSetting, elementNames <$> Map.lookup "two" heldBesideSetting),
              runTestM "an attribute that is no package any more is refused with what it is, under the package's name" . pure $
                assertEqual
                  "refused"
                  (ExitFailure 1, True, True, [leftAsItWas])
                  ( ranWith noPackage,
                    any ("while looking for an upgrade of 'broken'" `T.isSuffixOf`) (told noPackage),
                    any (("error: the attribute '" <> attribute "broken" <> "' of flake '" <> flakeUrl "other" <> "' is no package any more, but the store path '/nix/store/") `T.isInfixOf`) (told noPackage),
                    lastOf 1 (told noPackage)
                  ),
              runTestM "and so is one that is gone, by --dry-run too, which has no profile to speak of" . pure $
                assertEqual "refused" (ExitFailure 1, True, True, False) (ranWith gone, any ("while looking for an upgrade of 'broken'" `T.isSuffixOf`) (told gone), any ("does not provide attribute" `T.isInfixOf`) (told gone), leftAsItWas `elem` told gone),
              runTestM "a flake that cannot be fetched stops the others, before any is evaluated" . pure $
                assertEqual "refused" (ExitFailure 1, True, False, [leftAsItWas]) (ranWith unfetched, any (("while fetching the input '" <> flakeUrl "other" <> "'") `T.isSuffixOf`) (told unfetched), any ("upgrading '" `T.isPrefixOf`) (told unfetched), lastOf 1 (told unfetched))
                  `andThen` assertEqual "generation" beforeUnfetched afterUnfetched,
              runTestM "two packages that come to hold one file are refused in the tree's words, with the profile left" . pure $
                assertEqual "status" (ExitFailure 1) (ranWith clashed)
                  `andThen` assertEqual "said" ("error: Unable to build profile. There is a conflict for the following files:", [["a-2.0", "bin", "same"], ["b-2.0", "bin", "same"]], leftAsItWas) (clashSaid (told clashed))
                  `andThen` assertEqual "generation" beforeClash afterClash
            ]
  where
    -- The name of the generation after one, of a profile called "profile".
    nextOf name = case reads (drop (length ("profile-" :: String)) name) of
      [(number, rest)] -> "profile-" <> show (number + 1 :: Int) <> rest
      _ -> name
    -- Two packages, each with one program of the name given.
    clashing shell left right version = flakeOf "{ }" [(name, madeBy shell (name <> "-" <> version) ["out"] ("mkdir -p $out/bin && printf " <> name <> " > $out/bin/" <> program)) | (name, program) <- [("a", left), ("b", right)]]
    -- What was said of a conflict: its first line, each file it quotes, below
    -- the store and without the hash, and the last line.  The files are sorted,
    -- since they come in the order of the hashes, which each system has its own of.
    clashSaid said = case dropWhile (not . ("error: Unable" `T.isPrefixOf`)) said of
      begins : more -> (begins, sort (map (belowStore . T.unpack) (mapMaybe quoted more)), T.concat (drop (length more - 1) more))
      [] -> ("", [], "")
    quoted line = T.stripPrefix "\"" (T.strip line) >>= T.stripSuffix "\""
    belowStore path = case reverse (splitDirectories path) of
      program : folder : stored : _ -> [drop 33 stored, folder, program]
      parts -> parts

-- | The settings that hold while the packages of two flakes are built, of which
-- the first asks for one that the user takes.
testFlakeUpgradeSettingsCLI :: IO [Bool]
testFlakeUpgradeSettingsCLI = withTestShell $ \shell -> do
  let flake name settings version = flakeOf settings [(name, madeBy shell (name <> "-" <> version) ["out"] "printf $NIX_BUILD_CORES > $out")]
      asking = flake "asking" "{ cores = 3; }"
      plain = flake "plain" "{ }"
  withFlakes "flake-upgrade-settings" [("asking", [("flake.nix", asking "1.0")]), ("plain", [("flake.nix", plain "1.0")]), ("data", [("trusted-settings.json", "{\"cores\":{\"3\":true}}")])] $ \root run -> do
    links <- symlinksAvailable
    let profile = root </> "profile"
        command args = run "plain" "cores = 2\n" (["profile"] ++ args ++ ["--profile", profile])
        write directory = BS.writeFile (root </> directory </> "flake.nix") . TE.encodeUtf8
    if not links
      then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
      else do
        _ <- command ["add", ".#plain"]
        _ <- command ["add", T.unpack ("path:" <> urlPathOf (root </> "asking")) <> "#asking"]
        write "asking" (asking "2.0")
        write "plain" (plain "2.0")
        upgraded <- command ["upgrade", "--all"]
        held <- profileElements profile
        made <- traverse (traverse (\name -> (,) (drop 33 name) <$> BS.readFile (root </> "store" </> name)) . elementPathNames) held
        sequence
          [ runTestM "the packages of a flake are built under the settings it asks for, and those of another are not" . pure $
              assertEqual "built" (ExitSuccess, Map.fromList [("asking", [("asking-2.0", "3")]), ("plain", [("plain-2.0", "2")])]) (ranWith upgraded, made)
          ]

-- | How @profile upgrade@ locks a flake that has come to take an input since
-- its package was added.
testFlakeUpgradeLockCLI :: IO [Bool]
testFlakeUpgradeLockCLI = withTestShell $ \shell -> do
  let package version = madeBy shell ("taking-" <> version) ["out"] "printf made > $out"
      leaf version = "{ outputs = { self }: { version = \"" <> version <> "\"; }; }"
      taking input = "{ inputs.leaf.url = \"" <> input <> "\"; outputs = { self, leaf }: { packages." <> currentSystemStr <> ".taking = " <> package "${leaf.version}" <> "; }; }"
  withFlakes "flake-upgrade-lock" [("taking", [("flake.nix", flakeOf "{ }" [("taking", package "1.0")])]), ("leaf", [("flake.nix", leaf "2.0")]), ("other", [("flake.nix", leaf "3.0")])] $ \root run -> do
    links <- symlinksAvailable
    let profile = root </> "profile"
        pathTo name = "path:" <> urlPathOf (root </> name)
        lockFile = root </> "taking" </> "flake.lock"
        overriding = ["--override-input", "leaf", T.unpack (pathTo "other")]
        command args = run "taking" "" (["profile"] ++ args ++ ["--profile", profile])
        upgrade flags = (,) <$> command (["upgrade", "--all"] ++ flags) <*> doesFileExist lockFile
    if not links
      then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
      else do
        _ <- command ["add", ".#taking"]
        BS.writeFile (root </> "taking" </> "flake.nix") (TE.encodeUtf8 (taking (pathTo "leaf")))
        (refused, afterRefused) <- upgrade ["--no-update-lock-file"]
        (overridden, afterOverridden) <- upgrade (["--dry-run", "--json"] ++ overriding)
        (dryRun, afterDryRun) <- upgrade ["--dry-run"]
        Dir.removeFile lockFile
        (upgraded, afterUpgraded) <- upgrade []
        held <- profileElements profile
        -- The lock file is in the tree now, which the package is made from next.
        _ <- upgrade []
        generation <- profileGeneration profile
        (same, _) <- upgrade overriding
        heldAfterSame <- profileElements profile
        afterSame <- profileGeneration profile
        sequence
          [ runTestM "an upgrade locks an input that is not locked, and writes the lock file unless a flag says otherwise" . pure $
              assertEqual
                "refused"
                (ExitFailure 1, True, [leftAsItWas], False)
                (ranWith refused, any ("requires lock file changes but they're not allowed due to '--no-update-lock-file'" `T.isInfixOf`) (told refused), drop (length (told refused) - 1) (told refused), afterRefused)
                `andThen` assertEqual "overridden" (ExitSuccess, True, False) (ranWith overridden, "\"newVersion\":\"3.0\"" `T.isInfixOf` printed overridden, afterOverridden)
                `andThen` assertEqual "upgraded" (ExitSuccess, True, Just ["taking-2.0"]) (ranWith upgraded, afterUpgraded, elementNames <$> Map.lookup "taking" held),
            runTestM "--dry-run writes the lock file too" . pure $
              assertEqual "written" (ExitSuccess, True) (ranWith dryRun, afterDryRun),
            runTestM "a package whose flake is the tree it was made from is left, whatever a flag gives an input" . pure $
              assertEqual "said" (ExitSuccess, []) (ranWith same, told same)
                `andThen` assertEqual "left" (generation, Just ["taking-2.0"]) (afterSame, elementNames <$> Map.lookup "taking" heldAfterSame)
          ]
  where
    printed (_, out, _) = T.concat out

-- | What @profile upgrade@ asks of the server a flake is downloaded from.
testFlakeUpgradeDownloadsCLI :: IO [Bool]
testFlakeUpgradeDownloadsCLI = withTestShell $ \shell -> withFlakes "flake-upgrade-downloads" [("work", [("nothing", "")])] $ \root run -> do
  links <- symlinksAvailable
  requests <- newIORef []
  served <- newIORef "1.0"
  let archive version = flakeArchive (flakeOf "{ }" [(name, madeBy shell (name <> "-" <> version) ["out"] "printf made > $out") | name <- ["steady", "two"]])
      tag version = "\"" <> TE.encodeUtf8 version <> "\""
      -- A copy that is current is not sent again.
      answered request = do
        version <- readIORef served
        let current = lookup "if-none-match" (frHeaders request) == Just (tag version)
        modifyIORef' requests ((frTarget request, current) :)
        pure . Send $ if current then httpResponseWith "304 Not Modified" [("ETag", tag version)] "" else httpResponseWith "200 OK" [("ETag", tag version)] (archive version)
      asked = atomicModifyIORef' requests (\seen -> ([], reverse seen))
      command args = run "work" "" (["profile"] ++ args ++ ["--profile", root </> "profile"])
      dryRun = command ["upgrade", "--all", "--dry-run"]
      upgradesIn (code, _, err) = (code, length (filter ("upgrading '" `T.isPrefixOf`) err))
  if not links
    then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
    else withRequestServer answered $ \base -> do
      _ <- command ["add", T.unpack base <> "/tool.tar#two"]
      _ <- command ["add", T.unpack base <> "/tool.tar#steady"]
      _ <- asked
      unchanged <- dryRun
      askedUnchanged <- asked
      writeIORef served "2.0"
      first <- dryRun
      askedFirst <- asked
      second <- dryRun
      askedSecond <- asked
      sequence
        [ runTestM "a flake that several packages are from is asked for once, and one that is still current is not sent again" . pure $
            assertEqual "asked" ((ExitSuccess, 0), [("/tool.tar", True)]) (upgradesIn unchanged, askedUnchanged),
          runTestM "one that has changed is downloaded by the first --dry-run, and by none after it" . pure $
            assertEqual "asked" [((ExitSuccess, 2), [("/tool.tar", False)]), ((ExitSuccess, 2), [("/tool.tar", True)])] [(upgradesIn first, askedFirst), (upgradesIn second, askedSecond)]
        ]

-- | An archive with a flake in it, given its @flake.nix@.
flakeArchive :: Text -> BS.ByteString
flakeArchive flake = BL.toStrict (Tar.write [tarDir "tool", tarFile "tool/flake.nix" (BL.fromStrict (TE.encodeUtf8 flake))])

-- | What another command does to the store and the profile while an upgrade
-- runs: it is run as the server is asked for something, which is when the
-- second of two flakes is fetched, when its package is evaluated, which imports
-- a download, and when that is built, which is another.
testFlakeUpgradeMeanwhileCLI :: IO [Bool]
testFlakeUpgradeMeanwhileCLI = withTestShell $ \shell -> withFlakeProgram "flake-upgrade-meanwhile" [("first", [("flake.nix", firstFlake shell "1.0")])] $ \root program -> do
  links <- symlinksAvailable
  meanwhile <- newIORef (\_ -> pure ())
  served <- newIORef "1.0"
  collections <- newIORef []
  let answered request = do
        readIORef meanwhile >>= ($ frTarget request)
        version <- readIORef served
        let base = "http://" <> maybe "" bytesText (lookup "host" (frHeaders request))
        pure . Send . httpResponse "200 OK" $ if frTarget request == "/second.tar" then flakeArchive (secondFlake base version) else download version
      profile = root </> "profile"
      command args = ranWithin runLimit (program "first" "" (["profile"] ++ args ++ ["--profile", profile]))
      moveTo version = writeIORef served version >> BS.writeFile (root </> "first" </> "flake.nix") (TE.encodeUtf8 (firstFlake shell version))
      -- Start a collection, and wait until it has ended or says that it
      -- waits for the store.
      collect = do
        before <- length <$> readIORef collections
        let said = root </> ("collection-" <> show before)
            waits = ("waiting for the big garbage collector lock" `BS.isInfixOf`) <$> BS.readFile said
        process <- withBinaryFile said WriteMode $ \file ->
          (\(_, _, _, started) -> started) <$> Proc.createProcess (program "first" "" ["store", "gc"]) {Proc.std_out = Proc.UseHandle file, Proc.std_err = Proc.UseHandle file}
        _ <- waitUntilWithin runLimit ((||) . isJust <$> Proc.getProcessExitCode process <*> waits)
        waited <- waits
        modifyIORef' collections ((process, waited) :)
      ended (process, waited) = do
        done <- waitUntilWithin runLimit (isJust <$> Proc.getProcessExitCode process)
        unless done (Proc.terminateProcess process)
        (,) waited <$> Proc.waitForProcess process
  if not links
    then [True] <$ putStrLn "  SKIP  a profile is a symlink, which this account may not make"
    else withRequestServer answered $ \base -> do
      _ <- command ["add", ".#alpha"]
      _ <- command ["add", T.unpack base <> "/second.tar#omega"]
      moveTo "2.0"
      writeIORef meanwhile (\target -> unless (target == "/second.tar") collect)
      upgraded <- command ["upgrade", "--all"]
      writeIORef meanwhile (\_ -> pure ())
      collected <- readIORef collections >>= traverse ended
      held <- profileElements profile
      there <- traverse (\name -> Dir.doesPathExist (root </> "store" </> name)) (concatMap elementPathNames (Map.elems held))
      moveTo "3.0"
      writeIORef meanwhile (\_ -> writeIORef meanwhile (\_ -> pure ()) >> void (command ["remove", "alpha"]))
      beside <- command ["upgrade", "--all"]
      left <- profileElements profile
      sequence
        [ runTestM "a collection that starts while the second flake is evaluated, or built, waits for the upgrade and takes nothing of it" . pure $
            assertEqual "upgraded" (ExitSuccess, Map.fromList [("alpha", ["alpha-2.0"]), ("omega", ["omega-2.0"])]) (ranWith upgraded, Map.map elementNames held)
              `andThen` assertEqual "collections" (replicate 2 (True, ExitSuccess)) collected
              `andThen` assertEqual "there" [True, True] there,
          runTestM "a package that another command changes meanwhile is told of and left" . pure $
            assertEqual "upgraded" (ExitSuccess, True, Map.singleton "omega" ["omega-3.0"]) (ranWith beside, "warning: 'alpha' was changed meanwhile and is left as it is" `elem` told beside, Map.map elementNames left)
        ]
  where
    firstFlake shell version = flakeOf "{ }" [("alpha", madeBy shell ("alpha-" <> version) ["out"] "printf made > $out")]
    secondFlake base version =
      let downloaded name = "derivation { name = \"" <> name <> "\"; system = \"builtin\"; builder = \"builtin:fetchurl\"; url = \"" <> base <> "/" <> name <> "\"; outputHashMode = \"flat\"; outputHashAlgo = \"sha256\"; outputHash = \"" <> bytesToHexText (sha256Digest (download version)) <> "\"; }"
       in flakeOf "{ }" [("omega", "assert builtins.readFile (" <> downloaded ("import-" <> version) <> ") != \"\"; " <> downloaded ("omega-" <> version))]
    download version = "download " <> TE.encodeUtf8 version <> "\n"
    -- A minute, for a run that takes seconds.
    runLimit = 60000000
