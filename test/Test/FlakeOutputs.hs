-- | What is made of a flake's outputs, each set of them written as a Nix
-- expression: what an output is by its name ("Nix.Flake.Output") and what a
-- check says of them ("Nix.Flake.Check").
module Test.FlakeOutputs
  ( testFlakeCheck,
  )
where

import Control.Monad ((>=>))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (absurd)
import Data.Word (Word32)
import Nix.Eval (EvalPolicy, MonadEval (..), NixValue, evalParsed, unrestrictedPolicy)
import Nix.Eval.CallDepth (defaultMaxCallDepth, topLevelCallDepth)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (EvalFailure (..), EvalIO, EvalState (esCallDepth), SessionStore (..), allowEvalPath, evalBaseEnv, failureRaised, newEvalStateWith, refusingImports, renderEvalFailure, runEvalIOTraced, untracedFailure)
import Nix.Flake.Check (CheckEffects (..), Checked (..), Verdict (..), checkOutputs, omittedSystemsWarning)
import Nix.Flake.Output (Coverage (..), OutputKind (..), Shape (..), Systems (..), outputKind)
import Nix.Host (Host (..))
import Nix.Logger (Level (..), plainLogger)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNix)
import Nix.Store.Ops (localQueries)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, parseStorePath)
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, getTemporaryDirectory)
import System.FilePath ((</>))
import Test.Harness (TestResult (..), andThen, assertEqual, evalNixIOStoreDir, forceRemoveIfExists, purePolicy, runTest, runTestM, symlinksAvailable, testSessionStore, unexpectedOps)

-- ---------------------------------------------------------------------------
-- Outputs as an expression
-- ---------------------------------------------------------------------------

-- | What an action over outputs ended in, and what it logged, first to last.
data Run a = Run
  { ended :: !(Either EvalFailure a),
    logged :: ![(Level, Text)]
  }

-- | A source file no test reads, which gives a position something to name.
flakeFile :: Text
flakeFile = "/flake/flake.nix"

-- | The system the commands run for.
system :: Text
system = "x86_64-linux"

-- | Run an action over the outputs an expression gives, against a store and
-- in a directory, with a derivation bound to @x@.
runIn :: (StoreDir -> SessionStore) -> FilePath -> (NixValue -> EvalIO a) -> Text -> IO (Run a)
runIn = runUnder unrestrictedPolicy [] defaultMaxCallDepth

-- | 'runIn' under a policy, with the directories it may read, and within a
-- limit on the depth of calls.
runUnder :: EvalPolicy -> [FilePath] -> Word32 -> (StoreDir -> SessionStore) -> FilePath -> (NixValue -> EvalIO a) -> Text -> IO (Run a)
runUnder policy readable deepest store dir act source = do
  storeDir <- evalNixIOStoreDir
  messages <- newIORef []
  let logger = plainLogger (\level message -> modifyIORef' messages ((level, TE.decodeUtf8Lenient message) :)) (const (pure ()))
  result <- case parseResult (parseNix PosixHost dir (SourceFile flakeFile) (TE.encodeUtf8 (withDerivation source))) of
    Left err -> pure (Left (untracedFailure (T.pack (show err))))
    Right parsed -> do
      session <- newEvalStateWith logger policy [] (store storeDir) storeDir dir
      let st = session {esCallDepth = topLevelCallDepth deepest}
      mapM_ (allowEvalPath st . T.pack) readable
      runEvalIOTraced st (evalParsed (pure (evalBaseEnv st)) parsed >>= act)
  Run result . reverse <$> readIORef messages

-- | The source with @x@ bound to a derivation, on one line, so that the
-- source starts on the second.
withDerivation :: Text -> Text
withDerivation source = "let x = derivation { name = \"x\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; in\n" <> source

-- | The outputs of other tools.
otherTools :: [Text]
otherTools = ["darwinConfigurations", "darwinModules", "flakeModule", "flakeModules", "herculesCI", "homeConfigurations", "homeModule", "homeModules", "lib", "nixopsConfigurations"]

-- | The path of the @.drv@ of @x@.
derivationOfX :: Text
derivationOfX = "/nix/store/97qlv6h78lxlm9zc8849ahsbcklhsi2y-x.drv"

-- | The refusal to build @x@ for the evaluation to read.
importRefusal :: Text
importRefusal = "cannot build '" <> derivationOfX <> "^out' during evaluation because the option 'allow-import-from-derivation' is disabled"

-- ---------------------------------------------------------------------------
-- Checking
-- ---------------------------------------------------------------------------

-- | Check the outputs an expression gives, in a directory.
checkIn :: FilePath -> CheckEffects EvalIO -> Coverage -> Text -> IO (Run Checked)
checkIn dir effects coverage = runIn testSessionStore dir (checkOutputs (Systems system coverage) effects)

-- | A store a session writes no derivation to, as under @--no-build@.
readingOnly :: StoreDir -> SessionStore
readingOnly storeDir = ReadOnlySession (localQueries storeDir) unexpectedOps

-- | Let the first failure end the check.
stopping :: CheckEffects EvalIO
stopping = CheckEffects (fmap absurd) refusingImports

-- | Log each failure and go on.
goingOn :: CheckEffects EvalIO
goingOn = CheckEffects (failureRaised >=> logMessageAt LevelError . TE.encodeUtf8 . renderEvalFailure) refusingImports

-- | An empty directory for a test, with no symlink on the way to it.
inTestDirectory :: (FilePath -> IO a) -> IO a
inTestDirectory use = do
  tmpBase <- getTemporaryDirectory >>= canonicalizePath
  let dir = tmpBase </> "nova-nix-test-flake-check"
  forceRemoveIfExists dir
  createDirectoryIfMissing True dir
  use dir <* forceRemoveIfExists dir

-- | The lines of context and the message a run failed with.
failedWith :: Run Checked -> Either ([Text], Text) Checked
failedWith = either (\failure -> Left (failureTrace failure, failureMessage failure)) Right . ended

-- | The warnings a run logged, without the word they start with, and what
-- it warns of once it has passed.
warnings :: Run Checked -> [Text]
warnings run =
  [T.drop (T.length "warning: ") message | (LevelWarn, message) <- logged run]
    <> foldMap (foldMap pure . omittedSystemsWarning) (ended run)

-- | What a run logged for each output, sorted by output: the order outputs
-- are checked in depends on every name the suite has evaluated.
byOutput :: Run Checked -> [[Text]]
byOutput = sort . blocks . map snd . logged
  where
    blocks [] = []
    blocks (message : rest) = let (block, others) = break ("checking flake output" `T.isPrefixOf`) rest in (message : block) : blocks others

-- | Nothing to build, nothing left out and nothing failed.
passed :: Checked
passed = Checked Map.empty Set.empty AllPassed

-- | The line of context of a failure in an output.
inOutput :: Text -> Text
inOutput name = "while checking flake output '" <> name <> "'"

buildsOfX :: [Text] -> [(Maybe StorePath, [Text])]
buildsOfX paths = [(parseStorePath defaultStoreDir derivationOfX, paths)]

builds :: Checked -> [(Maybe StorePath, [Text])]
builds checked = [(Just drvPath, first : rest) | (drvPath, first :| rest) <- Map.toList (checkedBuilds checked)]

-- ---------------------------------------------------------------------------
-- Tests
-- ---------------------------------------------------------------------------

testFlakeCheck :: IO [Bool]
testFlakeCheck = do
  putStrLn "flake-check"
  inTestDirectory $ \dir -> do
    let run = checkIn dir stopping LocalSystem
        -- Outputs that pass, with what they are warned of.
        passes label source expected = runTestM label $ do
          checked <- run source
          pure (assertEqual "result" (Right passed) (failedWith checked) `andThen` assertEqual "warnings" expected (warnings checked))
        -- Outputs that fail, with the lines of context and the message.
        fails label source trace message = runTestM label $ do
          checked <- run source
          pure (assertEqual label (Left (trace, message)) (failedWith checked))
        failsApp label app = fails label ("{ apps.x86_64-linux.x = " <> app <> "; }") [inOutput "apps", "while checking the app definition 'apps.x86_64-linux.x'"]
        failsOverlay label overlay = fails label ("{ overlays.default = " <> overlay <> "; }") [inOutput "overlays", "while checking the overlay 'overlays.default'"]
        failsTemplate label template = fails label ("{ templates.t = " <> template <> "; }") [inOutput "templates", "while checking the template 'templates.t'"]
        failsJobs label jobs trace = fails label ("{ hydraJobs = " <> jobs <> "; }") (inOutput "hydraJobs" : trace)
        jobset path = "while checking the Hydra jobset '" <> path <> "'"
    sequence
      [ runTestM "each output says what is checked, and the local system's checks are left to build" $ do
          checked <-
            run
              "{ packages.x86_64-linux.default = x; checks.x86_64-linux.check = x; devShells.x86_64-linux.default = x; formatter.x86_64-linux = x; apps.x86_64-linux.default = { type = \"app\"; program = \"/bin/x\"; }; overlays.default = final: prev: { }; nixosModules.default = { }; templates.default = { path = ./.; description = \"a template\"; }; lib.answer = 42; }"
          let evaluated path = ["checking derivation " <> path <> "...", "derivation evaluated to " <> derivationOfX]
          pure $
            assertEqual
              "log"
              ( sort
                  [ "checking flake output 'packages'..." : evaluated "packages.x86_64-linux.default",
                    "checking flake output 'checks'..." : evaluated "checks.x86_64-linux.check",
                    "checking flake output 'devShells'..." : evaluated "devShells.x86_64-linux.default",
                    "checking flake output 'formatter'..." : evaluated "formatter.x86_64-linux",
                    ["checking flake output 'apps'...", "checking app 'apps.x86_64-linux.default'...", "warning: app 'apps.x86_64-linux.default' lacks attribute 'meta'"],
                    ["checking flake output 'overlays'...", "checking overlay 'overlays.default'..."],
                    ["checking flake output 'nixosModules'...", "checking NixOS module 'nixosModules.default'..."],
                    ["checking flake output 'templates'...", "checking template 'templates.default'..."],
                    ["checking flake output 'lib'..."]
                  ]
              )
              (byOutput checked)
              `andThen` assertEqual "builds" (Right (buildsOfX ["checks.x86_64-linux.check"])) (builds <$> failedWith checked)
              `andThen` assertEqual "result" (Right (Set.empty, AllPassed)) ((\found -> (checkedOmitted found, checkedVerdict found)) <$> failedWith checked),
        runTestM "a check is left to build under the path a failed build is reported with" $ do
          checked <- run "{ checks.x86_64-linux.fails = derivation { name = \"fails\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"exit 3\" ]; }; }"
          let drvPath = "/nix/store/8k8rl7pzqd9v586v1lfzwq4b4lq9hlka-fails.drv"
          pure $
            assertEqual "builds" (Right [(parseStorePath defaultStoreDir drvPath, ["checks.x86_64-linux.fails"])]) (builds <$> failedWith checked)
              `andThen` assertEqual "log" ["checking flake output 'checks'...", "checking derivation checks.x86_64-linux.fails...", "derivation evaluated to " <> drvPath] (map snd (logged checked)),
        runTestM "outputs are checked in the order their names are first met, Hydra's jobs before the rest" $ do
          checked <- run "{ zuluFlakeCheckOutput = 1; alphaFlakeCheckOutput = 2; hydraJobs = { }; }"
          pure . assertEqual "order" ["hydraJobs", "zuluFlakeCheckOutput", "alphaFlakeCheckOutput"] $
            [T.takeWhile (/= '\'') name | (LevelInfo, message) <- logged checked, Just name <- [T.stripPrefix "checking flake output '" message]],
        -- Overlays.
        passes "an overlay takes an argument named final" "{ overlays.default = final: prev: { }; }" [],
        passes "an overlay may say it does not use its argument" "{ overlays = { a = _: _: { }; b = _final: prev: { }; }; }" [],
        failsOverlay "an overlay of another argument is refused" "finall: prev: { }" "overlay does not take an argument named 'final'",
        failsOverlay "a set pattern is no plain name, whatever it holds" "{ final, ... }: { }" "overlay does not take an argument named 'final'",
        failsOverlay "nor is a set pattern with that name" "final@{ ... }: { }" "overlay does not take an argument named 'final'",
        failsOverlay "an overlay that is an integer is refused" "1" "overlay is not a function, but an integer instead",
        failsOverlay "a builtin is no overlay" "builtins.map" "overlay is not a function, but the built-in function 'map' instead",
        fails "overlays by system are refused, since each is a set" "{ overlays.x86_64-linux.foo = final: prev: { }; }" [inOutput "overlays", "while checking the overlay 'overlays.x86_64-linux'"] "overlay is not a function, but a set instead",
        -- Systems.
        runTestM "another system is left out, and the warning after the check says so" $ do
          checked <- run "{ packages.a-b.default = \"x\"; apps.c-d = throw \"unread\"; legacyPackages.a-b = throw \"unread\"; }"
          pure $
            assertEqual "result" (Right passed {checkedOmitted = Set.fromList ["a-b", "c-d"]}) (failedWith checked)
              `andThen` assertEqual "warnings" ["The check omitted these incompatible systems: a-b, c-d\nUse '--all-systems' to check all."] (warnings checked),
        runTestM "with all systems another system is checked, and its checks are not built" $ do
          refused <- checkIn dir stopping AllSystems "{ packages.a-b.default = \"x\"; }"
          other <- checkIn dir stopping AllSystems "{ checks = { a-b.c = x; x86_64-linux.c = x; }; }"
          pure $
            assertEqual "refused" (Left ([inOutput "packages", "while checking the derivation 'packages.a-b.default'"], "flake attribute 'packages.a-b.default' is not a derivation")) (failedWith refused)
              `andThen` assertEqual "builds" (Right (buildsOfX ["checks.x86_64-linux.c"])) (builds <$> failedWith other)
              `andThen` assertEqual "omitted" (Right Set.empty) (checkedOmitted <$> failedWith other),
        fails "a system's name holds a dash" "{ packages.foo.default = \"x\"; }" [inOutput "packages"] ("'foo' is not a valid system type, at " <> flakeFile <> ":2:3"),
        fails "of legacyPackages too" "{ legacyPackages.foo = { }; }" [inOutput "legacyPackages"] ("'foo' is not a valid system type, at " <> flakeFile <> ":2:3"),
        passes "nothing of legacyPackages is evaluated but its systems" "{ legacyPackages.x86_64-linux = throw \"unread\"; }" [],
        fails "an output by system must be a set" "{ packages = 1; }" [inOutput "packages"] "expected a set but found an integer: 1",
        fails "and so must what it holds for a system, under no line of its own" "{ packages.x86_64-linux = 1; }" [inOutput "packages"] "expected a set but found an integer: 1",
        -- Derivations.
        fails "a package that is no derivation is refused" "{ packages.x86_64-linux.default = 1; }" [inOutput "packages", "while checking the derivation 'packages.x86_64-linux.default'"] "flake attribute 'packages.x86_64-linux.default' is not a derivation",
        fails "a derivation has a name" "{ formatter.x86_64-linux = { type = \"derivation\"; }; }" [inOutput "formatter", "while checking the derivation 'formatter.x86_64-linux'"] "derivation name missing",
        passes "a derivation other than a check may have no drvPath" "{ packages.x86_64-linux.default = { type = \"derivation\"; name = \"n\"; }; }" [],
        fails "a check must have one, and the refusal names the system alone" "{ checks.x86_64-linux.c = { type = \"derivation\"; name = \"n\"; }; }" [inOutput "checks"] "'checks.x86_64-linux.drvPath' does not exist",
        runTestM "a failure of a check itself is told where it was" $ do
          checked <- run "{ checks.x86_64-linux.x = throw \"parity\"; }"
          pure . assertEqual "failure" (Left ([inOutput "checks", "while checking the derivation 'checks.x86_64-linux.x'"], "parity")) $
            either (\(trace, message) -> Left (take 2 trace, message)) Right (failedWith checked),
        -- Apps.
        passes "an app with no meta is warned of" "{ apps.x86_64-linux.x = { type = \"app\"; program = \"p\"; }; }" ["app 'apps.x86_64-linux.x' lacks attribute 'meta'"],
        passes "and one whose meta has no description" "{ apps.x86_64-linux.x = { type = \"app\"; program = \"p\"; meta = { }; }; }" ["app 'apps.x86_64-linux.x' lacks attribute 'meta.description'"],
        passes "an app may be of any type, and its program refer to a store path" "{ apps.x86_64-linux.x = { type = \"other\"; program = \"${x}/bin/x\"; meta.description = \"d\"; }; }" [],
        failsApp "an app has a type" "{ program = \"p\"; }" "app 'apps.x86_64-linux.x' lacks attribute 'type'",
        failsApp "an app has a program" "{ type = \"app\"; }" "app 'apps.x86_64-linux.x' lacks attribute 'program'",
        failsApp "an app's program is a string" "{ type = \"app\"; program = 1; }" "expected a string but found an integer: 1",
        failsApp "an app's description is a string" "{ type = \"app\"; program = \"p\"; meta.description = 1; }" "expected a string but found an integer: 1",
        fails "a name is quoted where Nix would have to quote it" "{ packages.x86_64-linux.\"a.b\\n\" = 1; }" [inOutput "packages", "while checking the derivation 'packages.x86_64-linux.\"a.b\\n\"'"] "flake attribute 'packages.x86_64-linux.\"a.b\\n\"' is not a derivation",
        failsJobs "but a job's is not" "{ \"a.b\".c = 1; }" [jobset "hydraJobs", jobset "hydraJobs.a.b"] "expected a set but found an integer: 1",
        runTestM "nor a check's under which a failed build is reported" $ do
          checked <- run "{ checks.x86_64-linux.\"a.b\" = x; }"
          pure $
            assertEqual "builds" (Right (buildsOfX ["checks.x86_64-linux.a.b"])) (builds <$> failedWith checked)
              `andThen` assertEqual "log" True ((LevelInfo, "checking derivation checks.x86_64-linux.\"a.b\"...") `elem` logged checked),
        failsApp "an app has no other attribute" "{ type = \"app\"; program = \"p\"; y = 1; }" "app 'apps.x86_64-linux.x' has unsupported attribute 'y'",
        -- Templates.
        failsTemplate "a template's path is there" "{ path = ./no; description = \"d\"; }" ("template 'templates.t' refers to a non-existent path '" <> canonPathValue (T.pack (dir </> "no")) <> "'"),
        failsTemplate "a template has a path" "{ description = \"d\"; }" "template 'templates.t' lacks attribute 'path'",
        failsTemplate "a template has a description" "{ path = ./.; }" "template 'templates.t' lacks attribute 'description'",
        failsTemplate "a template has no other attribute" "{ path = ./.; description = \"d\"; welcomeText = 1; other = 1; }" "template 'templates.t' has unsupported attribute 'other'",
        runTestM "a template may be below a path that evaluation copies to the store, where the session writes to it" $ do
          -- The store is the whole suite's, so what is not to be in it has a
          -- name of its own.
          createDirectoryIfMissing True (dir </> "templates" </> "t")
          createDirectoryIfMissing True (dir </> "unwritten" </> "t")
          let template path = "{ templates.t = { path = \"" <> path <> "\"; description = \"d\"; }; }"
              checking = checkOutputs (Systems system LocalSystem) stopping
              readingPurely = runUnder purePolicy [dir] defaultMaxCallDepth readingOnly dir checking
              -- What is said before the path, and what after its hash.
              refusal checked = either (Left . fmap (T.drop 33) . T.breakOnEnd "/nix/store/" . failureMessage) Right (ended checked)
              absentAt path = Left ("template 'templates.t' refers to a non-existent path '/nix/store/", path <> "'")
          copied <- run (template "${./templates}/t")
          absent <- run (template "${./templates}/no")
          unbuilt <- run (template "${x}/t")
          unwritten <- runIn readingOnly dir checking (template "${./unwritten}/t")
          purelyUnbuilt <- readingPurely (template "${x}/t")
          purelyUnwritten <- readingPurely (template "${./unwritten}/t")
          pure $
            assertEqual "copied" (Right passed) (failedWith copied)
              `andThen` assertEqual "absent" (absentAt "templates/no") (refusal absent)
              `andThen` assertEqual "unbuilt" (absentAt "x/t") (refusal unbuilt)
              `andThen` assertEqual "unwritten" (absentAt "unwritten/t") (refusal unwritten)
              `andThen` assertEqual "unbuilt, purely" (absentAt "x/t") (refusal purelyUnbuilt)
              `andThen` assertEqual "unwritten, purely" (Left ("path '/nix/store/", "unwritten' is not a valid store path")) (refusal purelyUnwritten),
        runTestM "a template's path may not lead through a symlink, whether anything is there or not" $ do
          canLink <- symlinksAvailable
          if canLink
            then do
              createDirectoryIfMissing True (dir </> "real" </> "inner")
              createDirectoryLink (dir </> "real") (dir </> "link")
              checked <- traverse (\name -> run ("{ templates.t = { path = ./link/" <> name <> "; description = \"d\"; }; }")) ["inner", "no"]
              pure (assertEqual "failures" (replicate 2 (Left ("path '" <> canonPathValue (T.pack (dir </> "link")) <> "' (or its ancestor) is a symlink"))) (map (either (Left . failureMessage) Right . ended) checked))
            else Pass <$ putStrLn "  SKIP  needs symlink privilege",
        -- Hydra's jobs.
        runTestM "Hydra's jobs are derivations in sets at any depth" $ do
          checked <- run "{ hydraJobs = { a.b = x; }; }"
          pure $
            assertEqual "result" (Right passed) (failedWith checked)
              `andThen` assertEqual
                "log"
                [["checking flake output 'hydraJobs'...", "checking Hydra job 'hydraJobs'...", "checking Hydra job 'hydraJobs.a'...", "checking Hydra job 'hydraJobs.a.b'...", "checking derivation hydraJobs.a.b...", "derivation evaluated to " <> derivationOfX]]
                (byOutput checked),
        failsJobs "a job is a set" "{ x = 1; }" [jobset "hydraJobs"] "expected a set but found an integer: 1",
        failsJobs "each jobset a failure is in is named" "{ a.b = 1; }" [jobset "hydraJobs", jobset "hydraJobs.a"] "expected a set but found an integer: 1",
        failsJobs "the jobs are not one derivation" "x" [jobset "hydraJobs"] "jobset should not be a derivation at top-level",
        runTestM "a jobset that holds itself ends at the call depth's limit, and the check goes on past it" $ do
          let endless = "let a = { b = a; }; in { hydraJobs = a; lib = 1; }"
              checkedBy effects = runUnder unrestrictedPolicy [] 10 testSessionStore dir (checkOutputs (Systems system LocalSystem) effects) endless
              tooDeep = "stack overflow; max-call-depth exceeded"
          stopped <- checkedBy stopping
          gone <- checkedBy goingOn
          pure $
            assertEqual "stopped" (Left (inOutput "hydraJobs" : [jobset (T.intercalate "." ("hydraJobs" : replicate depth "b")) | depth <- [0 .. 10]], tooDeep)) (failedWith stopped)
              `andThen` assertEqual "reported" [True] [tooDeep `T.isSuffixOf` message | (LevelError, message) <- logged gone]
              `andThen` assertEqual "gone on" (Right passed {checkedVerdict = SomeFailed}) (failedWith gone)
              `andThen` assertEqual "to the next output" True ((LevelInfo, "checking flake output 'lib'...") `elem` logged gone),
        runTestM "import from derivation is refused in Hydra's jobs" $ do
          checked <- run "{ hydraJobs = import x; }"
          pure (assertEqual "failure" (Left importRefusal) (either (Left . failureMessage) Right (ended checked))),
        runTestM "where no derivation is written, one to import from is refused as not valid" $ do
          checked <-
            runIn
              readingOnly
              dir
              (checkOutputs (Systems system LocalSystem) stopping)
              "{ packages.x86_64-linux.default = derivation { name = \"x${toString (import (derivation { name = \"number\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"-c\" \"echo 1 > $out\" ]; }))}\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; }"
          pure . assertEqual "failure" (Left ([inOutput "packages", "while checking the derivation 'packages.x86_64-linux.default'"], "path '/nix/store/9vf1wfjwx30yrjydvkmi3rdas0an7lcd-number.drv' is not valid")) $
            either (\(trace, message) -> Left (take 2 trace, message)) Right (failedWith checked),
        runTestM "import from derivation is refused in no output but Hydra's jobs" $ do
          checked <- checkIn dir stopping {withoutImports = \part -> logMessageAt LevelNotice "refused" *> part <* logMessageAt LevelNotice "allowed"} LocalSystem "{ hydraJobs = { }; packages = { }; lib = { }; }"
          pure $
            assertEqual "around the jobs" ["checking flake output 'hydraJobs'...", "refused", "checking Hydra job 'hydraJobs'...", "allowed"] (map snd (take 4 (logged checked)))
              `andThen` assertEqual "and once" ["refused", "allowed"] [message | (LevelNotice, message) <- logged checked],
        -- What is left.
        fails "a bundler is a function" "{ bundlers.x86_64-linux.default = { }; }" [inOutput "bundlers", "while checking the template 'bundlers.x86_64-linux.default'"] "bundler must be a function",
        passes "a module is evaluated and nothing is asked of it" "{ nixosModules.a = 1; }" [],
        fails "a module that fails is named" "{ nixosModules.a = builtins.head [ ]; }" [inOutput "nixosModules", "while checking the NixOS module 'nixosModules.a'"] "'builtins.head' called on an empty list",
        passes "a configuration's system is a derivation" "{ nixosConfigurations.m = { }: { config.system.build.toplevel = x; }; }" [],
        fails "a configuration whose system is none is refused" "{ nixosConfigurations.m.config.system.build.toplevel = 1; }" [inOutput "nixosConfigurations", "while checking the NixOS configuration 'nixosConfigurations.m'"] "attribute 'config.system.build.toplevel' is not a derivation",
        fails "and so is one with no system" "{ nixosConfigurations.m = { }; }" [inOutput "nixosConfigurations", "while checking the NixOS configuration 'nixosConfigurations.m'"] "attribute 'config' in selection path 'config.system.build.toplevel' not found",
        passes "an old name is warned of" "{ overlay = final: prev: { }; }" ["flake output attribute 'overlay' is deprecated; use 'overlays.default' instead"],
        passes "and so is one of a module" "{ nixosModule = { }; }" ["flake output attribute 'nixosModule' is deprecated; use 'nixosModules.default' instead"],
        passes "an output of no known name is warned of" "{ foo = 1; }" ["unknown flake output 'foo'"],
        fails "and must evaluate" "{ foo = builtins.head [ ]; }" [inOutput "foo"] "'builtins.head' called on an empty list",
        passes "nothing in another tool's output is evaluated, or warned of" ("{ " <> T.concat [name <> ".x = throw \"unread\"; " | name <- otherTools] <> "}") [],
        fails "a flake's outputs are a set" "1" ["while evaluating the outputs of a flake"] "expected a set but found an integer: 1",
        -- Going on.
        runTestM "a check that goes on reports each failure, and keeps what it found around them" $ do
          checked <- checkIn dir goingOn LocalSystem "{ checks.x86_64-linux = { zuluFlakeCheck = x; yankeeFlakeCheck = 1; xrayFlakeCheck = x; }; packages.foo = { }; apps.x86_64-linux = 1; }"
          let failures = [message | (LevelError, message) <- logged checked]
              expected =
                [ report [inOutput "apps"] "expected a set but found an integer: 1",
                  report [] ("'foo' is not a valid system type, at " <> flakeFile <> ":2:92"),
                  report [] "'checks.x86_64-linux.drvPath' does not exist",
                  report ["while checking the derivation 'checks.x86_64-linux.yankeeFlakeCheck'"] "flake attribute 'checks.x86_64-linux.yankeeFlakeCheck' is not a derivation"
                ]
              report trace message = renderEvalFailure (untracedFailure message) {failureTrace = trace}
          pure $
            assertEqual "failures" (sort expected) (sort failures)
              `andThen` assertEqual "builds" (Right (buildsOfX ["checks.x86_64-linux.zuluFlakeCheck", "checks.x86_64-linux.xrayFlakeCheck"])) (builds <$> failedWith checked)
              `andThen` assertEqual "result" (Right (Set.singleton "foo", SomeFailed)) ((\found -> (checkedOmitted found, checkedVerdict found)) <$> failedWith checked),
        runTest "an old output's replacement holds the same thing one name deeper" $
          foldr (andThen . replaced) Pass ["defaultApp", "defaultBundler", "defaultPackage", "defaultTemplate", "devShell", "nixosModule", "overlay"]
      ]

-- | Whether what replaces an old output holds what it held, under a name.
replaced :: Text -> TestResult
replaced name = case kindReplacement old of
  Nothing -> Fail (name <> " has no replacement")
  Just path -> assertEqual "path" (new <> way) path `andThen` assertEqual "kind" (OutputKind shape (kindContent old) Nothing) (outputKind new)
    where
      new = T.takeWhile (/= '.') path
  where
    old = outputKind name
    (shape, way) = case kindShape old of
      Itself -> (ByName, ".default")
      _ -> (BySystemAndName, ".<system>.default")
