{-# LANGUAGE LambdaCase #-}

-- | @profile upgrade@: the packages of a profile as their flakes have them
-- now.  What there is to upgrade is worked out in "Nix.Profile.Upgrade".
--
-- A flake is looked at once for all the packages that are from it, and the
-- settings it asks for hold for them alone, as they are evaluated and as they
-- are built.  Each step is taken for every flake before the next one: what the
-- user is asked comes before any evaluation, and what does not evaluate before
-- any build but those an evaluation needs.
module Command.ProfileUpgrade
  ( profileUpgradeCommand,
  )
where

import Command.Locking (LockOptions, lockFlakeWith, readLockFlags)
import Command.NamedFlake (NamedFlake (..), namedFlake, openNamedFlake, settleOneOfSeveral)
import Command.Profile (chosenProfile, failProfile, packageSelector)
import Command.Session (BuildCommandStop (..), CommandStore, addMade, buildConfigFor, cliLogger, commandInputContext, commandOpenings, commandStoreDir, evalOrExit, failError, printJson, refuseUpstreamManaged, reportStop, withCliSession, withCommandStore, withReadWriteSession)
import Command.Target (FlakeOutput (..), flakeOutputs, outputAmong)
import Control.Exception (onException)
import Control.Monad (unless, when)
import Data.Foldable (traverse_)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Nix.Cli.Args (CliOpts (..), PackageSelection, ProfileSelection, UpgradeUse (..))
import Nix.Cli.Locking (Locker (..))
import Nix.Config (NixConfig (..))
import Nix.Derivation (Derivation (..), DerivationOutput (..))
import Nix.Eval (MonadEval (..), Thunk, derivationAt, inputStep)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.DerivedPath (DerivedTarget (..))
import Nix.Eval.IO (EvalIO)
import Nix.Fetch.Url (Checked, bytesToTextLossy, runChecked)
import Nix.Flake.Callable (CallableFlake)
import Nix.Flake.Installable (Installable (..), Package (..), flakeInstallable, wantedOutputs)
import Nix.Flake.Open (OpenFlake (..), lockedReference)
import Nix.Flake.Ref (flakeRefToString)
import Nix.Logger (logWarning)
import Nix.Profile.Generation (Change (..), ProfileFailure (..), checkProfileStore, readManifest, updateProfile)
import Nix.Profile.Manifest (FlakeSource (..), Manifest (..), Selection (..), selectElements)
import Nix.Profile.Upgrade (FlakePackages (..), Latest (..), Recorded (..), Upgrade (..), changedPackages, flakePackages, latestPaths, upgradeLine, upgradeManifest, upgradeReport)
import Nix.Store.Ops (StoreOps (..), StoreQueries (..), holdPaths)
import Nix.Store.Path (StoreDir, StorePath, defaultStoreDir, storePathToText)
import Nix.Substituter (OpeningScope)
import System.Directory (getCurrentDirectory)
import System.IO (stderr)
import System.OsPath (OsPath)

-- | Upgrade the packages a command line selects, or only say what there is to
-- upgrade.  The profile gets one generation for all of them, or none where
-- nothing changed.
--
-- What was downloaded before is asked for again, since the point is to find
-- what a reference names now.  A store directory upstream Nix's database also
-- manages is refused before anything is evaluated, which can write to the
-- store too, when the store is opened directly.
profileUpgradeCommand :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> ProfileSelection -> PackageSelection -> UpgradeUse -> IO ()
profileUpgradeCommand configured opts store openings dataDir selection packages use = do
  options <- readLockFlags configured UsesFlake (optLockFlags opts)
  refuseUpstreamManaged "profile upgrade" store
  selector <- packageSelector storeDir packages
  profile <- chosenProfile configured selection
  checkProfileStore storeDir profile >>= either (failProfile storeDir) pure
  manifest <- readManifest profile >>= either (failProfile storeDir) pure
  let Selection names warnings = selectElements selector manifest
  traverse_ warning warnings
  when (Set.null names) $ warning "No packages to upgrade. Use 'nova-nix profile list' to see the current profile."
  flakes <- checked (flakePackages (commandInputContext configured) (Map.restrictKeys (manifestElements manifest) names))
  if null flakes
    then report Map.empty
    else do
      settled <- leaving (traverse (settledFlake configured {ncTarballTtl = 0} opts store openings dataDir) flakes)
      -- What is made is held in this store, which is opened for the first of
      -- it, once nothing is left to ask the user, and stays open until the
      -- generation roots it all, so that no collection comes between.  Each
      -- flake is evaluated and built over a store of its own beside it, opened
      -- under the settings that hold for that flake.  Two are open then, which
      -- is wrong only in a process that collects: it would wait for itself.
      withCommandStore store configured opts (buildConfigFor configured opts openings) $ \holding -> do
        found <- leaving (traverse (lookAtFlake opts dataDir options holding) settled)
        report (foldMap snd found)
        when (use == MakeUpgrades && not (all (Map.null . snd) found)) $ makeUpgrades opts holding storeDir profile found
  where
    storeDir = commandStoreDir store
    leaving = if use == MakeUpgrades then leavingProfile else id
    report upgrades = case use of
      ReportUpgrades layout -> printJson layout (upgradeReport upgrades)
      TellUpgrades -> pure ()
      MakeUpgrades -> pure ()

-- ---------------------------------------------------------------------------
-- Looking for upgrades
-- ---------------------------------------------------------------------------

-- | A flake that has been fetched, with its packages and with what holds for
-- them: the user's configuration under the settings of the flake's that the
-- user takes.
data SettledFlake = SettledFlake
  { sfFlake :: !NamedFlake,
    sfPackages :: !(Map Text Recorded),
    sfConfig :: !NixConfig,
    sfStore :: !CommandStore,
    sfOpenings :: !OpeningScope
  }

-- | Fetch a flake and settle what it asks for.  A cache that cannot be reached
-- is passed over from then on, which the settings of one flake may bring about
-- and must not for another, so a flake whose settings are taken opens the
-- caches for itself.
settledFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> FlakePackages -> IO SettledFlake
settledFlake configured opts chosen openings dataDir (FlakePackages given packages) = do
  named <- namedFlake configured given
  (config, store, flake) <- settleOneOfSeveral configured opts chosen openings dataDir named
  SettledFlake flake packages config store <$> if config == configured then pure openings else commandOpenings

-- | Evaluate those of a flake's packages that may have changed, in one session.
-- What it makes is added for a build, and held in the store that stays open.
lookAtFlake :: CliOpts -> FilePath -> LockOptions -> StoreOps IO -> SettledFlake -> IO (SettledFlake, Map Text Upgrade)
lookAtFlake opts dataDir options holding settled = do
  cwd <- getCurrentDirectory
  upgrades <- withReadWriteSession (sfConfig settled) opts (sfStore settled) (sfOpenings settled) $ \session -> do
    found <- withCliSession opts (sfConfig settled) (commandStoreDir (sfStore settled)) session dataDir cwd RegionsCollect $ \st ->
      evalOrExit st (upgradesFrom (sfConfig settled) options (sfFlake settled) (sfPackages settled)) <* addMade session st
    found <$ hold holding (foldMap (Set.singleton . ltDerivation . upgradeLatest) found)
  traverse_ (TIO.hPutStrLn stderr . upgradeLine) upgrades
  pure (settled, upgrades)

-- | Hold paths in the store that stays open.
hold :: StoreOps IO -> Set StorePath -> IO ()
hold holding paths = holdPaths holding paths >>= either failError pure

-- | The upgrades of a flake's packages.  The flake is locked as the command line
-- says and called for them once, and neither where each of them was made from
-- the tree that it is.
upgradesFrom :: NixConfig -> LockOptions -> NamedFlake -> Map Text Recorded -> EvalIO (Map Text Upgrade)
upgradesFrom config options flake packages = do
  open <- openNamedFlake flake
  let fetched = fromMaybe (nfResolved flake) (lockedReference (ofLocation open))
  changed <- inputStep (\ctx -> changedPackages ctx fetched packages)
  if Map.null changed
    then pure Map.empty
    else do
      url <- bytesToTextLossy <$> inputStep (`flakeRefToString` fetched)
      callable <- lockFlakeWith config options flake open
      outputs <- flakeOutputs flake callable
      let upgrade name recorded =
            addErrorTrace ("while looking for an upgrade of '" <> name <> "'") $
              Upgrade recorded url <$> latestPackage flake callable outputs (recordedSource recorded)
      Map.traverseWithKey upgrade changed

-- | What a flake has now where a package is from: at its attribute path and no
-- other, and for the outputs it was asked for.
latestPackage :: NamedFlake -> CallableFlake -> Thunk -> FlakeSource -> EvalIO Latest
latestPackage flake callable outputs source = do
  found <- outputAmong flake callable outputs (NE.singleton (sourceAttrPath source))
  flakeInstallable (sourceOutputs source) (foPath found) (foValue found) >>= \case
    NamedPackage (Package derivation asked _) -> do
      drv <- derivationAt derivation
      wanted <- either throwEvalError pure (wantedOutputs derivation drv asked)
      pure (Latest derivation (Map.fromList [(doName output, doPath output) | output <- wanted]) (Set.fromList (map doName (drvOutputs drv))))
    NamedPath path -> throwEvalError ("the attribute '" <> sourceAttrPath source <> "' of flake '" <> nfShown flake <> "' is no package any more, but " <> described path)
  where
    described = \case
      OpaqueTarget path -> "the store path '" <> storePathToText defaultStoreDir path <> "'"
      BuiltTarget derivation output -> "the output '" <> output <> "' of '" <> storePathToText defaultStoreDir derivation <> "'"

-- ---------------------------------------------------------------------------
-- Upgrading
-- ---------------------------------------------------------------------------

-- | Build the packages, those of each flake under its settings, and switch the
-- profile to one generation with all of them.
makeUpgrades :: CliOpts -> StoreOps IO -> StoreDir -> OsPath -> [(SettledFlake, Map Text Upgrade)] -> IO ()
makeUpgrades opts holding storeDir profile found = do
  leavingProfile (traverse_ (uncurry build) found)
  logger <- cliLogger
  updateProfile logger holding storeDir profile changing >>= either (leavingProfile . failUpgrade) (const (pure ()))
  where
    upgrades = foldMap snd found
    pathsOf = latestPaths . upgradeLatest

    build settled ofFlake = unless (Map.null ofFlake) $
      withCommandStore (sfStore settled) (sfConfig settled) opts (buildConfigFor (sfConfig settled) opts (sfOpenings settled)) $ \ops -> do
        soBuild ops (Map.toList (wantedOf ofFlake)) >>= either stopped pure
        hold holding (foldMap pathsOf ofFlake)
    wantedOf packages = Map.fromListWith Set.union [(ltDerivation package, Map.keysSet (ltOutputs package)) | package <- map upgradeLatest (Map.elems packages)]

    -- A stop says which derivation it is of.  Which packages are not built for
    -- it is seen in the store.
    stopped stop =
      reportStop (BuildStopped stop) `onException` do
        held <- sqValidPaths (soQueries holding) (foldMap pathsOf upgrades)
        let unbuilt = Map.keys (Map.filter (not . (`Set.isSubsetOf` held) . pathsOf) upgrades)
        unless (null unbuilt) $ TIO.hPutStrLn stderr ("error: not built: " <> T.intercalate ", " (map quoted unbuilt))

    changing current = do
      let (next, left) = upgradeManifest upgrades current
      traverse_ (\name -> warning (quoted name <> " was changed meanwhile and is left as it is")) left
      pure (if next == current then Unchanged else Changed next)
    quoted name = "'" <> name <> "'"

    -- The package a file conflicts with may be any other of the profile, so
    -- the tree's own words are said, and not those that help to add one.
    failUpgrade = \case
      TreeConflict failure _ -> failProfile storeDir (TreeFailed failure)
      failure -> failProfile storeDir failure

-- ---------------------------------------------------------------------------
-- Saying so
-- ---------------------------------------------------------------------------

-- | Run what does not change the profile, and where that stops the command say
-- so of the profile.
leavingProfile :: IO a -> IO a
leavingProfile = (`onException` TIO.hPutStrLn stderr "The profile is as it was.")

-- | What a checked step gives, once its warnings are said, or the end of the
-- command with its refusal.
checked :: Checked a -> IO a
checked step = traverse_ warning warnings *> either failError pure result
  where
    (result, warnings) = runChecked step

warning :: Text -> IO ()
warning message = cliLogger >>= (`logWarning` message)
