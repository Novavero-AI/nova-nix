{-# LANGUAGE LambdaCase #-}

-- | @flake check@: a flake's outputs held to what each is to be
-- ("Nix.Flake.Check"), and its checks built ("Nix.Flake.Check.Build").
module Command.FlakeCheck
  ( checkFlakeOutputs,
  )
where

import Command.Locking (LockOptions, lockFlakeWith)
import Command.NamedFlake (NamedFlake (..), openNamedFlake, settleFlake)
import Command.Session (BuildCommandStop (..), CommandStore, addMade, cliLogger, commandStoreDir, evalOrExit, failError, failWithBytes, printBytes, printError, refuseUpstreamManaged, reportStop, withCliSession, withReadOnlySession, withReadWriteSession)
import Command.Target (flakeOutputs)
import Control.Monad (when, (>=>))
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (Void, absurd)
import Nix.Builder (BuildStop (..), stopReported)
import Nix.Cli.Args (CliOpts, unsuffixedOutput)
import Nix.Cli.FlakeOutputs (CheckFlags (..), ChecksBuilt (..), PathsPrinted (..))
import Nix.Config (AssignedSettings, NixConfig, isAssigned)
import qualified Nix.Config as Config
import Nix.Derivation (Derivation (..), DerivationOutput (..))
import Nix.ErrorText (errorPrefix, reportUnder)
import Nix.Eval (currentSystemStr, derivationAt, force)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.IO (EvalIO, EvalState, SessionStore (..), failureRaised, refusingImports, renderEvalFailure, wrapIO)
import Nix.Flake.Check (CheckEffects (..), Checked (..), Verdict (..), checkOutputs, omittedSystemsWarning)
import Nix.Flake.Check.Build (AfterFailure (..), Builder (..), buildEach, failedBuilds)
import Nix.Flake.Output (Systems (..))
import Nix.Logger (Logger, ansiGreen, ansiNormal, logError, logMessage, logWarning)
import Nix.Realise (MissingPaths (..), cannotBuildMessage, dependenciesFailed, ordinaryFailureStatus)
import Nix.Store.Ops (StoreOps (..), StoreQueries (..))
import Nix.Store.Path (StorePath, storePathToFilePath)
import Nix.Substituter (OpeningScope)
import System.Directory (getCurrentDirectory)

-- | Check a flake's outputs under the settings the flake asks for that the
-- user takes, and build its checks unless the flags leave them.  The settings
-- given are those a file, the environment or a flag has set.
checkFlakeOutputs :: NixConfig -> CliOpts -> AssignedSettings -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> CheckFlags -> NamedFlake -> IO ()
checkFlakeOutputs configured opts assigned chosen openings dataDir options flags given = do
  when (cfChecks flags == BuildChecks) (refuseUpstreamManaged "flake check" chosen)
  (config, store, named) <- settleFlake configured opts chosen openings dataDir given
  logger <- cliLogger
  cwd <- getCurrentDirectory
  let storeDir = commandStoreDir store
      inSession = case cfChecks flags of
        BuildChecks -> withReadWriteSession
        LeaveChecks -> withReadOnlySession
      importing :: EvalIO a -> EvalIO a
      importing = importsUnder (assigned <> nfTaken named)
      -- The outputs themselves are evaluated before the first of them says
      -- whether its evaluation may import from a derivation.
      beforeOutputs = case cfChecks flags of
        BuildChecks -> id
        LeaveChecks -> importing
  inSession config opts store openings $ \session -> do
    -- The evaluation ends here, before a build starts, and its memory is
    -- freed: the builds need only what the plan holds.
    (checked, plan) <- withCliSession opts config storeDir session dataDir cwd RegionsCollect $ \st -> do
      checked <- evalOrExit st $ do
        callable <- openNamedFlake named >>= lockFlakeWith config options named
        wrapIO (logMessage logger "evaluating flake...")
        beforeOutputs (flakeOutputs named callable >>= force) >>= checkOutputs (Systems currentSystemStr (cfCoverage flags)) (CheckEffects failing importing)
      (,) checked <$> planChecks flags session st checked
    reports <- maybe (pure []) (uncurry (buildChecks logger (cfAfterFailure flags) (checkedBuilds checked))) plan
    reportFailures logger (cfAfterFailure flags) reports
    when (checkedVerdict checked == SomeFailed || not (null reports)) $
      failError "some errors were encountered during the evaluation"
    logMessage logger (ansiGreen <> "all checks passed!" <> ansiNormal)
    traverse_ (logWarning logger) (omittedSystemsWarning checked)
    for_ plan $ \(ops, Plan {planWanted = wanted}) -> do
      when (cfPaths flags == PrintOutPaths) $
        for_ (Map.elems wanted) (traverse_ (printPath storeDir . doPath) . outputsByName)
      for_ (cfOutLink flags) (linkOutputs ops (Map.elems wanted))
  where
    printPath storeDir path = printBytes (TE.encodeUtf8 (T.pack (storePathToFilePath storeDir path)) <> "\n")
    failing :: EvalIO Void -> EvalIO ()
    failing = case cfAfterFailure flags of
      StopBuilding -> fmap absurd
      BuildTheRest -> failureRaised >=> wrapIO . printError . TE.encodeUtf8 . renderEvalFailure

-- | Evaluate with import from derivation refused, as Hydra evaluates its
-- jobs, unless one of the settings given is whether it is.
importsUnder :: AssignedSettings -> EvalIO a -> EvalIO a
importsUnder settings
  | isAssigned Config.allowImportFromDerivationKey settings = id
  | otherwise = refusingImports

-- | Say why the checks that failed did, or end with the first of them.
reportFailures :: Logger -> AfterFailure -> [ByteString] -> IO ()
reportFailures logger = \case
  StopBuilding -> traverse_ (failWithBytes ordinaryFailureStatus . reportUnder (TE.encodeUtf8 errorPrefix) []) . take 1
  BuildTheRest -> traverse_ (logError logger)

-- ---------------------------------------------------------------------------
-- Building
-- ---------------------------------------------------------------------------

-- | What is built and fetched for the checks.
data Plan = Plan
  { -- | The checks whose outputs a flag asks for the paths of.
    planWanted :: !(Map StorePath Derivation),
    -- | The derivations to build, inputs of the checks among them.
    planBuilds :: !(Map StorePath Derivation)
  }

-- | Add what an evaluation fetched and made to its store, and plan the
-- building of the checks it found where the session writes to that store, with
-- the store's operations.  What the store holds, or a cache has, is not built,
-- and neither is a check the store holds no derivation of, unless its paths
-- are asked for.
planChecks :: CheckFlags -> SessionStore -> EvalState -> Checked -> IO (Maybe (StoreOps IO, Plan))
planChecks flags session st checked =
  addMade session st *> case session of
    ReadWriteSession ops | not (Set.null checks) -> do
      held <- if wantsPaths then pure checks else sqValidPaths (soQueries ops) checks
      asked <- described held
      missing <- soPlanMissing ops (requests asked) >>= either (reportStop . BuildStopped) pure
      builds <- described (mpBuild missing)
      pure (Just (ops, Plan (if wantsPaths then asked else Map.empty) builds))
    _ -> pure Nothing
  where
    checks = Map.keysSet (checkedBuilds checked)
    wantsPaths = cfPaths flags == PrintOutPaths || isJust (cfOutLink flags)
    described = evalOrExit st . sequenceA . Map.fromSet derivationAt

-- | Carry out a plan, and give what is said of each check that failed, whose
-- attribute paths are given.
buildChecks :: Logger -> AfterFailure -> Map StorePath (NonEmpty Text) -> StoreOps IO -> Plan -> IO [ByteString]
buildChecks logger after checks ops Plan {planWanted = wanted, planBuilds = builds} = do
  logMessage logger ("running " <> T.pack (show (Map.size builds)) <> " flake checks...")
  unfetched <- fetchAll logger after ops (Map.difference wanted builds)
  failedBuilds checks . (unfetched <>)
    <$> if after == StopBuilding && not (Map.null unfetched)
      then pure Map.empty
      else buildEach after (storeBuilder logger ops builds) asked (inputsAmong builds)
  where
    -- Without a flag for the paths each that is built is asked for, as
    -- upstream asks for them, and an input that fails is reported as one.
    asked
      | Map.null wanted = Map.keysSet builds
      | otherwise = Map.keysSet (Map.intersection builds wanted)

-- | Fetch the outputs of derivations that need no build, where the store does
-- not hold them, and give why each that failed did.  All are asked for in one
-- request.  Which of them a failure is of only a request for each tells.
fetchAll :: Logger -> AfterFailure -> StoreOps IO -> Map StorePath Derivation -> IO (Map StorePath ByteString)
fetchAll logger after ops drvs
  | Map.null drvs = pure Map.empty
  | otherwise =
      soBuild ops (requests drvs) >>= \case
        Right () -> pure Map.empty
        Left _ -> buildEach after (storeBuilder logger ops drvs) (Map.keysSet drvs) (Set.empty <$ drvs)

-- | Every output of each derivation, as a store is asked for them.
requests :: Map StorePath Derivation -> [(StorePath, Set Text)]
requests = Map.toAscList . Map.map outputNames

-- | Those of some derivations that each of them needs.
inputsAmong :: Map StorePath Derivation -> Map StorePath (Set StorePath)
inputsAmong drvs = Map.map (Map.keysSet . Map.intersection drvs . drvInputDrvs) drvs

-- | How a store builds one of some derivations.
storeBuilder :: Logger -> StoreOps IO -> Map StorePath Derivation -> Builder IO ByteString
storeBuilder logger ops drvs =
  Builder
    { buildOne = \drvPath ->
        soBuild ops [(drvPath, foldMap outputNames (Map.lookup drvPath drvs))] >>= \case
          -- The store took no derivation, so there is no build that failed.
          Left refused@(DerivationRefused _) -> reportStop (BuildStopped refused)
          Left stop -> pure (Left (fst (stopReported stop)))
          Right () -> pure (Right ()),
      inputsFailed = \drvPath lost -> pure (TE.encodeUtf8 (cannotBuildMessage drvPath (Map.lookup drvPath drvs) (dependenciesFailed lost))),
      sayFailed = logError logger
    }

outputNames :: Derivation -> Set Text
outputNames = Set.fromList . map doName . drvOutputs

-- | A derivation's outputs in the order of their names.
outputsByName :: Derivation -> [DerivationOutput]
outputsByName drv = Map.elems (Map.fromList [(doName output, output) | output <- drvOutputs drv])

-- | Link the outputs of derivations from names made of a path: the path
-- itself for the first and with @-1@, @-2@ and so on after it for the later
-- ones, as upstream numbers these links and not a build's, then @-NAME@ for
-- an output that is not @out@.
linkOutputs :: StoreOps IO -> [Derivation] -> FilePath -> IO ()
linkOutputs ops drvs from =
  for_ (zip [0 :: Int ..] drvs) $ \(number, drv) ->
    for_ (outputsByName drv) $ \output ->
      soAddOutLinkRoot ops (from <> numbered number <> named (doName output)) (doPath output) >>= either failError (const (pure ()))
  where
    numbered number = if number == 0 then "" else "-" <> show number
    named name = if name == unsuffixedOutput then "" else "-" <> T.unpack name
