-- | What is made of a flake's outputs, each set of them written as a Nix
-- expression: what an output is by its name ("Nix.Flake.Output") and what a
-- check says of them ("Nix.Flake.Check"), and how they are shown
-- ("Nix.Flake.Show").
module Test.FlakeOutputs
  ( testFlakeCheck,
    testFlakeShow,
  )
where

import Control.Monad ((>=>))
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (absurd)
import Data.Word (Word32)
import Nix.Eval (EvalPolicy (..), MonadEval (..), NixValue (..), evalParsed, unrestrictedPolicy)
import Nix.Eval.CallDepth (defaultMaxCallDepth, topLevelCallDepth)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.IO (EvalFailure (..), EvalIO, EvalState (esCallDepth), SessionStore (..), allowEvalPath, evalBaseEnv, failureRaised, newEvalStateWith, refusingImports, renderEvalFailure, runEvalIOTraced, untracedFailure)
import Nix.Eval.Policy (ImportFromDerivation (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Flake.Check (CheckEffects (..), Checked (..), Verdict (..), checkOutputs, omittedSystemsWarning)
import Nix.Flake.Output (Coverage (..), DerivationUse (..), OutputKind (..), Shape (..), Systems (..), outputKind)
import Nix.Flake.Rails (Rail (..))
import Nix.Flake.Show (Leaf (..), LegacyPackages (..), NamedThing (..), Omission (..), ShowOptions (..), ShownLine (..), outputsJson, renderHeading, renderLine, showOutputs)
import Nix.Host (Host (..), currentHost)
import Nix.Json (jsonText)
import Nix.Logger (EscapeFilter (..), Level (..), filterLogLine, plainLogger)
import Nix.Parser (Parse (..), SourceOrigin (..), parseNix)
import Nix.Store.Ops (EvalWrites (..), MadeOps (..), StoreOps (..), localQueries)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, parseStorePath)
import Nix.Store.Refusal (StoreRefusal (..))
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, getTemporaryDirectory)
import System.FilePath ((</>))
import System.Process (callProcess)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, evalNixIO, evalNixIOStoreDir, fileUrlOf, fixtureGit, forceRemoveIfExists, makeGitFixture, nixQuotedPath, purePolicy, quickly, runTest, runTestM, symlinksAvailable, testSessionStore, unexpectedOps, urlPathOf)
import qualified Test.QuickCheck as QC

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
builds checked = [(Just drvPath, NE.toList paths) | (drvPath, paths) <- Map.toList (checkedBuilds checked)]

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
        runTestM "a control character in a name is escaped, so that it is no line of its own" $ do
          job <- run "{ hydraJobs.\"a\\nb\".c = 1; }"
          output <- run "{ \"a\\nb\" = { }; }"
          omitted <- run "{ packages.\"a-\\nb\" = { }; }"
          pure $
            assertEqual "job" (Left ([inOutput "hydraJobs", jobset "hydraJobs", jobset "hydraJobs.a\\u000ab"], "expected a set but found an integer: 1")) (failedWith job)
              `andThen` assertEqual "output" [(LevelInfo, "checking flake output 'a\\u000ab'..."), (LevelWarn, "warning: unknown flake output 'a\\u000ab'")] (logged output)
              `andThen` assertEqual "system" ["The check omitted these incompatible systems: a-\\u000ab\nUse '--all-systems' to check all."] (warnings omitted),
        runTestM "nor a check's under which a failed build is reported" $ do
          checked <- run "{ checks.x86_64-linux.\"a.b\" = x; }"
          pure $
            assertEqual "builds" (Right (buildsOfX ["checks.x86_64-linux.a.b"])) (builds <$> failedWith checked)
              `andThen` assertEqual "log" True ((LevelInfo, "checking derivation checks.x86_64-linux.\"a.b\"...") `elem` logged checked),
        failsApp "an app has no other attribute" "{ type = \"app\"; program = \"p\"; y = 1; }" "app 'apps.x86_64-linux.x' has unsupported attribute 'y'",
        -- Templates.
        failsTemplate "a template's path is there" "{ path = ./no; description = \"d\"; }" ("template 'templates.t' refers to a non-existent path '" <> canonPathValue (T.pack (dir </> "no")) <> "'"),
        failsTemplate "a control character in a template's path is escaped" "{ path = \"/nova-nix-absent\DEL\"; description = \"d\"; }" "template 'templates.t' refers to a non-existent path '/nova-nix-absent\\u007f'",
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

-- ---------------------------------------------------------------------------
-- Showing
-- ---------------------------------------------------------------------------

-- | Outputs of every kind, for the local system and another.
everyKind :: Text
everyKind =
  "let each = output: { x86_64-linux = output; aarch64-linux = output; }; in {\
  \ packages = each { default = x; described = x // { meta.description = \"described\"; }; };\
  \ devShells = each { default = x; };\
  \ checks = each { check = x; };\
  \ formatter = each x;\
  \ apps = each { default = { type = \"app\"; program = \"/bin/x\"; }; described = { type = \"app\"; program = \"/bin/x\"; meta.description = \"described\"; }; };\
  \ legacyPackages = each { old = x; nested.deep = x; };\
  \ hydraJobs = { job = x; set.job = x; };\
  \ overlays.default = final: prev: { };\
  \ nixosModules.default = { };\
  \ nixosConfigurations.machine = { };\
  \ templates.default = { path = ./.; description = \"a template\"; };\
  \ defaultPackage = each x;\
  \ lib.answer = 42;\
  \ parity = 1;\
  \ empty = { };\
  \ }"

-- | The lines upstream shows of 'everyKind', but the first, which names the
-- flake.
everyKindLines :: [Text]
everyKindLines =
  [ "|---apps",
    "|   |---aarch64-linux",
    "|   |   |---default: app: no description",
    "|   |   `---described: app: described",
    "|   `---x86_64-linux",
    "|       |---default: app: no description",
    "|       `---described: app: described",
    "|---checks",
    "|   |---aarch64-linux",
    "|   |   `---check omitted (use '--all-systems' to show)",
    "|   `---x86_64-linux",
    "|       `---check: derivation 'x'",
    "|---defaultPackage",
    "|   |---aarch64-linux omitted (use '--all-systems' to show)",
    "|   `---x86_64-linux: package 'x'",
    "|---devShells",
    "|   |---aarch64-linux",
    "|   |   `---default omitted (use '--all-systems' to show)",
    "|   `---x86_64-linux",
    "|       `---default: development environment 'x'",
    "|---empty: unknown",
    "|---formatter",
    "|   |---aarch64-linux omitted (use '--all-systems' to show)",
    "|   `---x86_64-linux: package 'x'",
    "|---hydraJobs",
    "|   |---job: derivation 'x'",
    "|   `---set",
    "|       `---job: derivation 'x'",
    "|---legacyPackages",
    "|   |---aarch64-linux omitted (use '--legacy' to show)",
    "|   `---x86_64-linux omitted (use '--legacy' to show)",
    "|---lib: unknown",
    "|---nixosConfigurations",
    "|   `---machine: NixOS configuration",
    "|---nixosModules",
    "|   `---default: NixOS module",
    "|---overlays",
    "|   `---default: Nixpkgs overlay",
    "|---packages",
    "|   |---aarch64-linux",
    "|   |   |---default omitted (use '--all-systems' to show)",
    "|   |   `---described omitted (use '--all-systems' to show)",
    "|   `---x86_64-linux",
    "|       |---default: package 'x'",
    "|       `---described: package 'x'",
    "|---parity: unknown",
    "`---templates",
    "    `---default: template: a template"
  ]

-- | Its lines with all systems and legacy packages.
everyKindAllLines :: [Text]
everyKindAllLines =
  [ "|---apps",
    "|   |---aarch64-linux",
    "|   |   |---default: app: no description",
    "|   |   `---described: app: described",
    "|   `---x86_64-linux",
    "|       |---default: app: no description",
    "|       `---described: app: described",
    "|---checks",
    "|   |---aarch64-linux",
    "|   |   `---check: derivation 'x'",
    "|   `---x86_64-linux",
    "|       `---check: derivation 'x'",
    "|---defaultPackage",
    "|   |---aarch64-linux: package 'x'",
    "|   `---x86_64-linux: package 'x'",
    "|---devShells",
    "|   |---aarch64-linux",
    "|   |   `---default: development environment 'x'",
    "|   `---x86_64-linux",
    "|       `---default: development environment 'x'",
    "|---empty: unknown",
    "|---formatter",
    "|   |---aarch64-linux: package 'x'",
    "|   `---x86_64-linux: package 'x'",
    "|---hydraJobs",
    "|   |---job: derivation 'x'",
    "|   `---set",
    "|       `---job: derivation 'x'",
    "|---legacyPackages",
    "|   |---aarch64-linux",
    "|   |   `---old: package 'x'",
    "|   `---x86_64-linux",
    "|       `---old: package 'x'",
    "|---lib: unknown",
    "|---nixosConfigurations",
    "|   `---machine: NixOS configuration",
    "|---nixosModules",
    "|   `---default: NixOS module",
    "|---overlays",
    "|   `---default: Nixpkgs overlay",
    "|---packages",
    "|   |---aarch64-linux",
    "|   |   |---default: package 'x'",
    "|   |   `---described: package 'x'",
    "|   `---x86_64-linux",
    "|       |---default: package 'x'",
    "|       `---described: package 'x'",
    "|---parity: unknown",
    "`---templates",
    "    `---default: template: a template"
  ]

-- | Its JSON.
everyKindJson :: Text
everyKindJson = "{\"apps\":{\"aarch64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}},\"x86_64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}}},\"checks\":{\"aarch64-linux\":{\"check\":{}},\"x86_64-linux\":{\"check\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"defaultPackage\":{\"aarch64-linux\":{},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"devShells\":{\"aarch64-linux\":{\"default\":{}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"empty\":{\"type\":\"unknown\"},\"formatter\":{\"aarch64-linux\":{},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"hydraJobs\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"set\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"legacyPackages\":{\"aarch64-linux\":{},\"x86_64-linux\":{}},\"lib\":{\"type\":\"unknown\"},\"nixosConfigurations\":{\"machine\":{\"type\":\"nixos-configuration\"}},\"nixosModules\":{\"default\":{\"type\":\"nixos-module\"}},\"overlays\":{\"default\":{\"type\":\"nixpkgs-overlay\"}},\"packages\":{\"aarch64-linux\":{\"default\":{},\"described\":{}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"described\":{\"description\":\"described\",\"name\":\"x\",\"type\":\"derivation\"}}},\"parity\":{\"type\":\"unknown\"},\"templates\":{\"default\":{\"description\":\"a template\",\"type\":\"template\"}}}"

-- | Its JSON with all systems.
everyKindAllJson :: Text
everyKindAllJson = "{\"apps\":{\"aarch64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}},\"x86_64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}}},\"checks\":{\"aarch64-linux\":{\"check\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"x86_64-linux\":{\"check\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"defaultPackage\":{\"aarch64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"devShells\":{\"aarch64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"empty\":{\"type\":\"unknown\"},\"formatter\":{\"aarch64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"hydraJobs\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"set\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"legacyPackages\":{\"aarch64-linux\":{},\"x86_64-linux\":{}},\"lib\":{\"type\":\"unknown\"},\"nixosConfigurations\":{\"machine\":{\"type\":\"nixos-configuration\"}},\"nixosModules\":{\"default\":{\"type\":\"nixos-module\"}},\"overlays\":{\"default\":{\"type\":\"nixpkgs-overlay\"}},\"packages\":{\"aarch64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"described\":{\"description\":\"described\",\"name\":\"x\",\"type\":\"derivation\"}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"described\":{\"description\":\"described\",\"name\":\"x\",\"type\":\"derivation\"}}},\"parity\":{\"type\":\"unknown\"},\"templates\":{\"default\":{\"description\":\"a template\",\"type\":\"template\"}}}"

-- | Its JSON with legacy packages.
everyKindLegacyJson :: Text
everyKindLegacyJson = "{\"apps\":{\"aarch64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}},\"x86_64-linux\":{\"default\":{\"type\":\"app\"},\"described\":{\"description\":\"described\",\"type\":\"app\"}}},\"checks\":{\"aarch64-linux\":{\"check\":{}},\"x86_64-linux\":{\"check\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"defaultPackage\":{\"aarch64-linux\":{},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"devShells\":{\"aarch64-linux\":{\"default\":{}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"empty\":{\"type\":\"unknown\"},\"formatter\":{\"aarch64-linux\":{},\"x86_64-linux\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}},\"hydraJobs\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"set\":{\"job\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"legacyPackages\":{\"aarch64-linux\":{},\"x86_64-linux\":{\"nested\":{},\"old\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}}},\"lib\":{\"type\":\"unknown\"},\"nixosConfigurations\":{\"machine\":{\"type\":\"nixos-configuration\"}},\"nixosModules\":{\"default\":{\"type\":\"nixos-module\"}},\"overlays\":{\"default\":{\"type\":\"nixpkgs-overlay\"}},\"packages\":{\"aarch64-linux\":{\"default\":{},\"described\":{}},\"x86_64-linux\":{\"default\":{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"},\"described\":{\"description\":\"described\",\"name\":\"x\",\"type\":\"derivation\"}}},\"parity\":{\"type\":\"unknown\"},\"templates\":{\"default\":{\"description\":\"a template\",\"type\":\"template\"}}}"

-- | A tree as upstream draws it, from one drawn in ASCII.
drawn :: [Text] -> [Text]
drawn = map (T.replace "|   " "\x2502   " . T.replace "`---" "\x2514\x2500\x2500\x2500" . T.replace "|---" "\x251C\x2500\x2500\x2500")

-- | How a test shows outputs: the policy they are evaluated under and what
-- is shown of them.
data Showing = Showing !EvalPolicy !ShowOptions

-- | The local system's outputs without legacy packages, every system's with
-- them, and the local system's with them and import from derivation refused.
plainly, wholly, refusing :: Showing
plainly = Showing unrestrictedPolicy (ShowOptions (Systems system LocalSystem) OmitLegacyPackages)
wholly = Showing unrestrictedPolicy (ShowOptions (Systems system AllSystems) ShowLegacyPackages)
refusing = Showing unrestrictedPolicy {epImportFromDerivation = RefuseImportFromDerivation} (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)

-- | The lines given out for the outputs an expression gives, with no
-- styling, and the failure that ended them if one did.
linesOf :: Showing -> Text -> IO ([Text], Either Text ())
linesOf (Showing policy options) source = do
  run <- runUnder policy [] defaultMaxCallDepth testSessionStore "/" (showOutputs options (logMessageAt LevelNotice . filterLogLine DropEscapes . renderLine)) source
  pure ([message | (LevelNotice, message) <- logged run], first failureMessage (ended run))

-- | The JSON of the outputs an expression gives, and what it warns of.
jsonOf :: Showing -> Text -> IO (Either Text Text, [Text])
jsonOf (Showing policy options) source = do
  run <- runUnder policy [] defaultMaxCallDepth testSessionStore "/" (outputsJson options) source
  pure (bimap failureMessage jsonText (ended run), [T.drop (T.length "warning: ") message | (LevelWarn, message) <- logged run])

-- | The JSON of @x@.
jsonOfX :: Text
jsonOfX = "{\"description\":\"\",\"name\":\"x\",\"type\":\"derivation\"}"

testFlakeShow :: IO [Bool]
testFlakeShow = do
  putStrLn "flake-show"
  let -- Lines given out, to the end or to a failure, and JSON with what it
      -- warns of.
      lists showing label source expected = runTestM label (assertEqual label (drawn expected, Right ()) <$> linesOf showing source)
      stops label source expected message = runTestM label (assertEqual label (drawn expected, Left message) <$> linesOf plainly source)
      tells showing label source expected warned = runTestM label (assertEqual label (Right expected, warned) <$> jsonOf showing source)
      failsJson label source message = runTestM label (assertEqual label (Left message, []) <$> jsonOf plainly source)
      everyLegacy = map legacyPackage ["legacyPackages.aarch64-linux", "legacyPackages.x86_64-linux"]
      otherChecks = map otherSystem ["checks.aarch64-linux.check", "defaultPackage.aarch64-linux", "devShells.aarch64-linux.default", "formatter.aarch64-linux"]
      otherPackages = map otherSystem ["packages.aarch64-linux.default", "packages.aarch64-linux.described"]
  sequence
    [ lists plainly "a line shows each output, and says what of it is left out" everyKind everyKindLines,
      lists wholly "with all systems and legacy packages nothing is left out" everyKind everyKindAllLines,
      tells plainly "the JSON has an object for each output, and what it leaves out is warned of" everyKind everyKindJson (otherChecks <> everyLegacy <> otherPackages),
      tells (Showing unrestrictedPolicy (ShowOptions (Systems system AllSystems) OmitLegacyPackages)) "with all systems the JSON leaves out legacy packages alone" everyKind everyKindAllJson everyLegacy,
      tells (Showing unrestrictedPolicy (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)) "with legacy packages the JSON has those in the set itself" everyKind everyKindLegacyJson (otherChecks <> [otherSystem "legacyPackages.aarch64-linux"] <> otherPackages),
      -- What is left out, and what is not.
      lists
        plainly
        "a set with nothing in it for a system, or for any, is left out"
        "{ packages = { x86_64-linux.a = x; aarch64-linux = { }; }; checks = { x86_64-linux = { }; aarch64-linux = { }; }; legacyPackages.x86_64-linux = { }; devShells = { }; formatter = { }; overlays = { }; nixosModules = { }; nixosConfigurations = { }; apps = { }; }"
        ["`---packages", "    `---x86_64-linux", "        `---a: package 'x'"],
      lists
        plainly
        "but not a set of templates, of jobs or of an old name"
        "{ templates = { }; hydraJobs = { }; defaultPackage = { }; packages = { }; }"
        ["|---defaultPackage", "|---hydraJobs", "`---templates"],
      tells plainly "a package that is no derivation is warned of" "{ packages.x86_64-linux.b = 1; }" "{\"packages\":{\"x86_64-linux\":{\"b\":{}}}}" ["packages.x86_64-linux.b.name is not a derivation"],
      lists plainly "and has no line, though it holds its place among those that have" "{ packages.x86_64-linux = { a = x; b = 1; }; }" ["`---packages", "    `---x86_64-linux", "        |---a: package 'x'"],
      lists plainly "a bundler is shown as an output of no known name is" "{ bundlers.x86_64-linux.a = throw \"unread\"; b = throw \"unread\"; }" ["|---b: unknown", "`---bundlers: unknown"],
      lists plainly "old names are shown as what they hold" "{ defaultApp.a-b.type = \"app\"; defaultTemplate.description = \"d\"; devShell.x86_64-linux = x; nixosModule = 1; overlay = 1; }" ["|---defaultApp", "|   `---a-b: app: no description", "|---defaultTemplate: template: d", "|---devShell", "|   `---x86_64-linux: development environment 'x'", "|---nixosModule: NixOS module", "`---overlay: Nixpkgs overlay"],
      runTestM "a name and a description may hold an escape sequence and a line feed" $ do
        let source = "let esc = builtins.fromJSON ''\"\\u001b\"''; in { templates.\"a${esc}[31m\\nb\" = { path = ./.; description = \"c${esc}[31md\\ne\"; }; }"
        listed <- linesOf plainly source
        told <- jsonOf plainly source
        pure $
          assertEqual "lines" (drawn ["`---templates", "    `---\"a\\u001b[31m\\nb\": template: c\\u001b[31md\\u000ae"], Right ()) listed
            `andThen` assertEqual "json" (Right "{\"templates\":{\"a\\u001b[31m\\nb\":{\"description\":\"c\\u001b[31md\\ne\",\"type\":\"template\"}}}", []) told,
      -- What fails.
      failsJson "an app that is none is refused" "{ apps.x86_64-linux.default = { program = \"/bin/x\"; }; }" "not an app definition",
      stops
        "the lines before a failure have been given out"
        "{ checks.x86_64-linux = { a = x; b = throw \"b\"; }; packages.x86_64-linux.c = x; }"
        ["|---checks", "|   `---x86_64-linux", "|       |---a: derivation 'x'"]
        "b",
      stops "an output that is no set is named before it is refused" "{ packages = 1; }" ["`---packages"] "'packages' is not an attribute set",
      stops "and so is a job" "{ hydraJobs.a = 1; }" ["`---hydraJobs", "    `---a"] "'hydraJobs.a' is not an attribute set",
      stops "outputs that are no set are refused" "1" [] "'' is not an attribute set",
      stops "a type that is no string is refused" "{ formatter.x86_64-linux.type = 1; }" ["`---formatter"] "'formatter.x86_64-linux.type' is not a string but an integer",
      stops "a derivation has a name" "{ formatter.x86_64-linux.type = \"derivation\"; }" ["`---formatter"] "attribute 'formatter.x86_64-linux.name' does not exist",
      stops "a template has a description" "{ defaultTemplate = { }; }" [] "attribute 'defaultTemplate.description' does not exist",
      lists plainly "a line evaluates no package's description" "{ formatter.x86_64-linux = x // { meta = throw \"meta\"; }; }" ["`---formatter", "    `---x86_64-linux: package 'x'"],
      failsJson "which the JSON tells" "{ formatter.x86_64-linux = x // { meta = throw \"meta\"; }; }" "meta",
      lists wholly "what fails in legacy packages has no line" failingLegacy ["`---legacyPackages", "    `---x86_64-linux", "        |---b: package 'x'", "        `---c: package 'x'"],
      tells wholly "and is an empty object" failingLegacy ("{\"legacyPackages\":{\"a-b\":{},\"x86_64-linux\":{\"a\":{},\"b\":{},\"c\":" <> jsonOfX <> "}}}") [],
      lists wholly "legacy packages that fail as a whole are named" "{ legacyPackages = throw \"whole\"; }" ["`---legacyPackages"],
      lists wholly "and so are those that abort or are wrong" "{ legacyPackages.x86_64-linux = { a = abort \"a\"; b = 1 + \"b\"; c = x; d = { }.missing; }; }" ["`---legacyPackages", "    `---x86_64-linux", "        |---c: package 'x'"],
      endsLegacy "a derivation with no name in legacy packages ends the command" "{ type = \"derivation\"; }" (== "attribute 'legacyPackages.x86_64-linux.a.name' does not exist"),
      endsLegacy "and so does a file that is not there" "import ./nova-nix-absent.nix" ("nova-nix-absent.nix' does not exist" `T.isSuffixOf`),
      endsLegacy "and source that does not parse" "import (builtins.toFile \"unparsed.nix\" \"{\")" ("expected attribute key, got end of input" `T.isPrefixOf`),
      endsLegacy "and a derivation that cannot be built" "builtins.readFile (derivation { name = \"unbuilt\"; system = \"none-none\"; builder = \"/none\"; })" ("no way to run a none-none builder on this machine" `T.isPrefixOf`),
      endsLegacy "and JSON that does not parse" "builtins.fromJSON \"{\"" ("[json.exception.parse_error.101]" `T.isPrefixOf`),
      endsLegacy "and an integer in it out of range" "builtins.fromJSON \"18446744073709551615\"" (== "unsigned json number 18446744073709551615 outside of Nix integer range"),
      endsLegacy "and a name no store path can have" "builtins.toFile \"a b\" \"\"" ("a b" `T.isInfixOf`),
      endsLegacy "and one of an output" "(derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; outputs = [ \"a@b\" ]; }).drvPath" ("derivation \"d\": invalid derivation output name 'a@b'" `T.isPrefixOf`),
      endsLegacy "and one of a pinned source" "builtins.path { path = ./.; name = \"a b\"; sha256 = \"0000000000000000000000000000000000000000000000000000\"; }" ("a b" `T.isInfixOf`),
      lists wholly "but a derivation is not made to list it" "{ legacyPackages.x86_64-linux = { a = derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; outputs = [ \"a@b\" ]; }; c = x; }; }" ["`---legacyPackages", "    `---x86_64-linux", "        |---a: package 'd'", "        `---c: package 'x'"],
      endsLegacy "and structured attributes that are no JSON" "(derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; __json = \"{\"; }).drvPath" ("cannot process __json attribute: " `T.isPrefixOf`),
      endsLegacy "and one of them of another type than it has to be" "(derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; __structuredAttrs = true; allowSubstitutes = 1; }).drvPath" ("Expected JSON value to be of type 'boolean'" `T.isPrefixOf`),
      endsLegacy "and a string that JSON cannot hold" "builtins.toJSON (builtins.substring 0 1 \"\233\")" (== "builtins.toJSON: invalid UTF-8 in string"),
      lists wholly "but a variable that nothing binds in a file is the expression's mistake" "{ legacyPackages.x86_64-linux = { a = import (builtins.toFile \"unbound.nix\" \"unboundInFlakeOutputs\"); c = x; }; }" ["`---legacyPackages", "    `---x86_64-linux", "        `---c: package 'x'"],
      endsLegacy "and a tarball that is not there" "builtins.fetchTarball { url = \"file:///nova-nix-absent.tar.gz\"; sha256 = \"sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=\"; }" ("nova-nix-absent" `T.isInfixOf`),
      endsLegacy "and a repository that is not there" "builtins.fetchGit { url = \"file:///nova-nix-absent\"; ref = \"main\"; }" ("nova-nix-absent" `T.isInfixOf`),
      runTestM "and what a repository does not have, a revision, a ref or a count of revisions" . inTestDirectory $ \dir -> do
        _ <- makeGitFixture (dir </> "repo") [("a", "1"), ("b", "2")]
        _ <- fixtureGit dir ["clone", "--quiet", "--depth", "1", "--", T.unpack (fileUrlOf (dir </> "repo")), "cut"]
        let fetched name more what = legacyOf ("(builtins.fetchGit { url = \"" <> fileUrlOf (dir </> name) <> "\"; " <> more <> "})." <> what)
            absent = T.replicate 40 "1"
        shown <- traverse (linesOf wholly) [fetched "repo" ("rev = \"" <> absent <> "\"; ") "outPath", fetched "repo" "ref = \"absent\"; " "outPath", fetched "cut" "" "revCount"]
        pure (allFailures (zipWith endedBefore [T.isPrefixOf ("getting Git object '" <> absent), T.isPrefixOf "resolving Git reference 'absent'", T.isSuffixOf "is a shallow Git repository, so 'revCount' is not available"] shown)),
      runTestM "and a flake that builtins.getFlake refuses, for its reference or for what is there" . inTestDirectory $ \dir -> do
        mapM_ (createDirectoryIfMissing True . (dir </>)) ["none", "empty", "climbing"]
        BS.writeFile (dir </> "empty" </> "flake.nix") "{ }"
        BS.writeFile (dir </> "climbing" </> "flake.nix") "{ inputs.out.url = \"path:../outside\"; outputs = _: { }; }"
        let getting policy ref = linesOf (Showing policy {epExperimentalFeatures = parseFeatures "flakes"} (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)) (legacyOf ("builtins.getFlake \"" <> ref <> "\""))
            pathTo name = "path:" <> urlPathOf (dir </> name)
        shown <- traverse (uncurry getting) [(purePolicy, "github:o/r"), (unrestrictedPolicy, pathTo "none"), (unrestrictedPolicy, pathTo "empty"), (unrestrictedPolicy, pathTo "climbing")]
        pure (allFailures (zipWith endedBefore [T.isPrefixOf "cannot call 'getFlake' on unlocked flake reference 'github:o/r'", T.isSuffixOf "flake.nix' does not exist", T.isSuffixOf "lacks attribute 'outputs'", T.isPrefixOf "'../outside' leads out of the source tree"] shown)),
      endsLegacy "and a hash that does not parse" "builtins.convertHash { hash = \"sha256-A\"; toHashFormat = \"base16\"; }" ("invalid SRI hash 'A'" `T.isPrefixOf`),
      endsLegacy "and an algorithm there is none of" "builtins.hashString \"none\" \"\"" ("unknown hash algorithm 'none'" `T.isPrefixOf`),
      endsLegacy "and an experimental feature that is off" "(derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; outputHash = \"\"; outputHashMode = \"git\"; }).drvPath" ("experimental Nix feature 'git-hashing' is disabled" `T.isPrefixOf`),
      lists wholly "but a mode of hashing there is none of is the expression's mistake" "{ legacyPackages.x86_64-linux = { a = (derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; outputHash = \"\"; outputHashMode = \"none\"; }).drvPath; c = x; }; }" ["`---legacyPackages", "    `---x86_64-linux", "        `---c: package 'x'"],
      endsLegacy "and calls too deep" "let f = n: f n + 1; in f 0" (== "stack overflow; max-call-depth exceeded"),
      runTestM "and a path the policy forbids" $ do
        shown <- linesOf (Showing purePolicy (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)) (legacyOf "builtins.readFile /nova-nix-forbidden")
        pure (endedBefore ("access to absolute path '" `T.isPrefixOf`) shown),
      endsLegacy "and a flat copy of what refers to a store path" "let text = builtins.toFile \"text\" (builtins.toFile \"dep\" \"\"); in builtins.path { path = text; name = \"flat\"; recursive = false; }" ("fixed output derivation 'flat' is not allowed to refer to other store paths" `T.isPrefixOf`),
      runTestM "and a derivation the store does not hold, which another refers to" $ do
        let absent = "/nix/store/00000000000000000000000000000000-absent.drv"
            refersTo context = legacyOf ("(derivation { name = \"d\"; system = \"none-none\"; builder = \"/none\"; input = builtins.appendContext \"\" { \"" <> absent <> "\" = " <> context <> "; }; }).drvPath")
            ending source = bimap failureMessage jsonText . ended <$> runUnder unrestrictedPolicy [] defaultMaxCallDepth readingOnly "/" (outputsJson (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)) source
        whole <- ending (refersTo "{ allOutputs = true; }")
        one <- ending (refersTo "{ outputs = [ \"out\" ]; }")
        pure $
          assertEqual "whole" (Left ("path '" <> absent <> "' is not valid")) whole
            `andThen` assertEqual "one output" (Left True) (first (("derivation: cannot compute the input-derivation modulo hash for " <> absent) `T.isPrefixOf`) one),
      runTestM "and a source with a file no archive can hold" $
        if currentHost == PosixHost
          then inTestDirectory $ \dir -> do
            callProcess "mkfifo" [dir </> "pipe"]
            endedBefore (("file '" <> T.pack (dir </> "pipe") <> "' has an unsupported type") ==) <$> linesOf wholly (legacyOf ("builtins.filterSource (path: type: true) (/. + " <> nixQuotedPath dir <> ")"))
          else Pass <$ putStrLn "  SKIP  a named pipe needs POSIX",
      runTestM "and a store that refuses what evaluation adds to it" $ do
        let fullStore storeDir = case testSessionStore storeDir of
              ReadWriteSession ops -> ReadWriteSession ops {soEvalWrites = AddedAsMade (MadeOps (\_ -> pure (Left (StoreRefusal [] "the store refuses"))) (\_ -> pure (Right ())))}
              readOnly -> readOnly
        run <- runUnder unrestrictedPolicy [] defaultMaxCallDepth fullStore "/" (outputsJson (ShowOptions (Systems system LocalSystem) ShowLegacyPackages)) (legacyOf "builtins.toFile \"refused\" \"\"")
        pure (assertEqual "failure" (Left "the store refuses") (bimap failureMessage jsonText (ended run))),
      runTestM "a set that takes a file that is not there ends the command before its output is named, where a throw is named" $ do
        absent <- linesOf plainly "{ lib = 1; packages.x86_64-linux = import ./nova-nix-absent.nix; }"
        thrown <- linesOf plainly "{ lib = 1; packages.x86_64-linux = throw \"thrown\"; }"
        pure (assertEqual "absent" [] (fst absent) `andThen` assertEqual "thrown" (drawn ["|---lib: unknown", "`---packages", "    `---x86_64-linux"], Left "thrown") thrown),
      runTestM "a set of jobs that holds itself ends at the call depth's limit" $ do
        run <- runUnder unrestrictedPolicy [] 20 testSessionStore "/" (outputsJson (ShowOptions (Systems system LocalSystem) OmitLegacyPackages)) "let a = { b = a; }; in { hydraJobs = a; }"
        pure (assertEqual "failure" (Left "stack overflow; max-call-depth exceeded") (bimap failureMessage jsonText (ended run))),
      -- What a type, a name and a description may be.
      runTestM "a path stands for its text in a name and a description, and is no type of a derivation" $ do
        name <- evalNixIO "/" "toString /name"
        description <- evalNixIO "/" "toString /description"
        told <- jsonOf plainly "{ formatter.x86_64-linux = { type = \"derivation\"; name = /name; meta.description = /description; }; defaultPackage.x86_64-linux.type = /derivation; }"
        pure $ case (name, description) of
          (Right (VStr named _), Right (VStr described _)) ->
            assertEqual
              "json"
              ( Right ("{\"defaultPackage\":{\"x86_64-linux\":{}},\"formatter\":{\"x86_64-linux\":{\"description\":\"" <> TE.decodeUtf8Lenient described <> "\",\"name\":\"" <> TE.decodeUtf8Lenient named <> "\",\"type\":\"derivation\"}}}"),
                ["defaultPackage.x86_64-linux.name is not a derivation"]
              )
              told
          other -> Fail (T.pack (show other)),
      failsJson "an app's description is read before its type" "{ apps.x86_64-linux.a = { type = \"other\"; meta.description = throw \"description\"; }; }" "description",
      tells plainly "a name with a dot is not told from two" "{ packages.a-b.\"a.b\" = x; }" "{\"packages\":{\"a-b\":{\"a.b\":{}}}}" [otherSystem "packages.a-b.a.b"],
      lists plainly "another tool's output is unknown, and not evaluated" ("{ " <> T.concat [name <> " = throw \"unread\"; " | name <- otherTools] <> "nova = 1; }") (["|---" <> name <> ": unknown" | name <- otherTools] <> ["`---nova: unknown"]),
      -- Import from derivation.
      lists
        refusing
        "a derivation, a job and a legacy package that need an import from derivation are named and left out"
        importing
        [ "|---checks",
          "|   `---x86_64-linux",
          "|       `---a omitted due to use of import from derivation",
          "|---hydraJobs",
          "|   |---b omitted due to use of import from derivation",
          "|   `---c: derivation 'x'",
          "`---legacyPackages",
          "    `---x86_64-linux",
          "        `---d omitted due to use of import from derivation"
        ],
      tells
        refusing
        "and warned of by the JSON"
        importing
        ("{\"checks\":{\"x86_64-linux\":{\"a\":{}}},\"hydraJobs\":{\"b\":{},\"c\":" <> jsonOfX <> "},\"legacyPackages\":{\"x86_64-linux\":{\"d\":{}}}}")
        [path <> " omitted due to use of import from derivation" | path <- ["checks.x86_64-linux.a", "hydraJobs.b", "legacyPackages.x86_64-linux.d"]],
      runTestM "a set that needs one ends the command, in legacy packages too" $ do
        packages <- linesOf refusing "{ packages.x86_64-linux = import x; }"
        legacy <- linesOf refusing "{ legacyPackages.x86_64-linux = import x; }"
        pure (assertEqual "packages" ([], Left importRefusal) packages `andThen` assertEqual "legacy packages" ([], Left importRefusal) legacy),
      runTestM "a value that needed one is refused again as an import from derivation" $ do
        shown <- linesOf refusing "let y = import x; in { hydraJobs = { a = y; b = y; }; }"
        pure (assertEqual "lines" (drawn ["`---hydraJobs", "    |---a omitted due to use of import from derivation", "    `---b omitted due to use of import from derivation"], Right ()) shown),
      -- Lines.
      runTest "a line is styled as upstream styles it" $
        assertEqual "heading" "\ESC[1mpath:/x\ESC[0m" (renderHeading "path:/x")
          `andThen` styledAs "a set" Continues Nothing ""
          `andThen` styledAs "a derivation" Ends (Just (DerivationLeaf Package "x")) ": package 'x'"
          `andThen` styledAs "a template" Ends (Just (TemplateLeaf "d")) ": template: \ESC[1md\ESC[0m"
          `andThen` styledAs "unknown" Ends (Just (NamedLeaf UnknownThing)) ": \ESC[35;1munknown\ESC[0m"
          `andThen` styledAs "omitted" Ends (Just (OmittedLeaf LegacyPackage)) " \ESC[35;1momitted\ESC[0m (use '--legacy' to show)",
      runTest "a name is quoted where it must be, and a control character in it or in what is shown of it is escaped" $
        assertEqual "name" ("\ESC[32;1m" <> joining Ends <> "\ESC[0m\ESC[1m\"a\\nb\\u001b[2J\"\ESC[0m: package 'c\\u000ad\\u001b[2J'") (TE.decodeUtf8Lenient (renderLine (ShownLine [Ends] "a\nb\ESC[2J" (Just (DerivationLeaf Package "c\nd\ESC[2J")))))
          `andThen` styledAs "a description" Ends (Just (AppLeaf (Just "e\nf\ESC[2J"))) ": app: \ESC[1me\\u000af\\u001b[2J\ESC[0m",
      runTestM "a line's rails are read back from it" . quickly $
        QC.forAll (QC.listOf1 (QC.elements [Continues, Ends])) $
          \rails -> railsOf (renderLine (ShownLine rails "name" Nothing)) QC.=== rails
    ]
  where
    otherSystem path = path <> " omitted (use '--all-systems' to show)"
    legacyPackage path = path <> " omitted (use '--legacy' to show)"
    legacyOf value = "{ legacyPackages.x86_64-linux.a = " <> value <> "; }"
    -- A value in legacy packages that ends the command once the sets it is
    -- in are named.
    endsLegacy label value expected = runTestM label (endedBefore expected <$> linesOf wholly (legacyOf value))
    endedBefore expected (shown, end) =
      assertEqual "lines" (drawn ["`---legacyPackages", "    `---x86_64-linux"]) shown `andThen` case end of
        Left message | expected message -> Pass
        other -> Fail ("ended in " <> T.pack (show other))
    failingLegacy = "{ legacyPackages = { a-b = throw \"system\"; x86_64-linux = { a = throw \"a\"; b = x // { meta = throw \"meta\"; }; c = x; }; }; }"
    importing = "{ checks.x86_64-linux.a = import x; hydraJobs = { b = import x; c = x; }; legacyPackages.x86_64-linux.d = import x; }"
    -- A line of a name in the outputs themselves.
    styledAs label rail leaf written =
      assertEqual label ("\ESC[32;1m" <> joining rail <> "\ESC[0m\ESC[1mname\ESC[0m" <> written) (TE.decodeUtf8Lenient (renderLine (ShownLine [rail] "name" leaf)))
    joining Continues = "\x251C\x2500\x2500\x2500"
    joining Ends = "\x2514\x2500\x2500\x2500"

-- | The rails before the name @name@, the innermost first, each drawn in four
-- characters.
railsOf :: ByteString -> [Rail]
railsOf = reverse . map rail . T.chunksOf 4 . T.dropEnd (T.length "name") . TE.decodeUtf8Lenient . filterLogLine DropEscapes
  where
    rail drawing
      | T.any (`elem` ("\x2502\x251C" :: String)) drawing = Continues
      | otherwise = Ends
