-- | The commands on a flake itself ("Nix.Cli.Flake").
module Command.Flake
  ( flakeCommand,
  )
where

import Command.FlakeArchive (archiveFlake)
import Command.FlakeCheck (checkFlakeOutputs)
import Command.FlakeClone (cloneFlake)
import Command.FlakeMetadata (showFlakeMetadata)
import Command.FlakePrefetch (prefetchFlake)
import Command.FlakePrefetchInputs (prefetchFlakeInputs)
import Command.FlakeShow (showFlakeOutputs)
import Command.FlakeTemplate (TemplateTarget (..), makeFromTemplate)
import Command.Locking (LockOptions, lockFlakeWith, readLockFlags, readWholeFlake, updating)
import Command.NamedFlake (NamedFlake, openNamedFlake, settleFlake)
import Command.Session (CommandStore, cliLogger, commandLineBytes, commandStoreDir, evalOrExit, failError, withFetchingSession, withReadOnlySession)
import Control.Monad (void)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe)
import Nix.Cli.Args (CliOpts (..), flakeByDefault)
import Nix.Cli.Flake (FlakeCommand (..), flakeLocker)
import Nix.Cli.Locking (Locker (..), updatedInputs)
import Nix.Config (AssignedSettings, NixConfig (..))
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Lock.Walk (UpdatedInputs)
import Nix.Logger (logWarning)
import Nix.Substituter (OpeningScope)

-- | Run one of the commands.  What the command line says is read whole
-- before the store is chosen.  The settings given are those a file, the
-- environment or a flag has set.
flakeCommand :: NixConfig -> CliOpts -> AssignedSettings -> IO CommandStore -> OpeningScope -> FilePath -> FlakeCommand -> IO ()
flakeCommand config opts assigned chosenStore openings dataDir command = do
  options <- readLockFlags config (fromMaybe UsesFlake (flakeLocker command)) (optLockFlags opts)
  case command of
    FlakeLock given -> lockedAs options given
    FlakeUpdate given inputs -> inputsToUpdate inputs >>= \updates -> lockedAs (updating updates options) given
    FlakeCheck given flags -> reading given $ \named store -> checkFlakeOutputs config opts assigned store openings dataDir options flags named
    FlakeShow given flags -> reading given $ \named store -> showFlakeOutputs config opts assigned store openings dataDir options flags named
    FlakeMetadata given flags -> metadata options given flags
    FlakeInfo given flags -> do
      logger <- cliLogger
      logWarning logger "'nix flake info' is a deprecated alias for 'nix flake metadata'"
      metadata options given flags
    FlakePrefetch given flags -> reading given $ \named store -> prefetchFlake config opts store openings dataDir flags named
    FlakePrefetchInputs given -> reading given $ \named store -> prefetchFlakeInputs config opts store openings dataDir options named
    FlakeArchive given flags -> reading given $ \named store -> archiveFlake config opts store openings dataDir options flags named
    FlakeClone given to -> reading given $ \named store -> cloneFlake config opts store openings dataDir to named
    FlakeInit template -> makeFromTemplate config opts chosenStore openings dataDir WorkingDirectory template
    FlakeNew Nothing _ -> failError "flake new takes the DIRECTORY to make"
    FlakeNew (Just to) template -> makeFromTemplate config opts chosenStore openings dataDir (NewDirectory to) template
  where
    lockedAs options given = reading given (\named store -> lockGivenFlake config opts store openings dataDir options named)
    metadata options given flags = reading given $ \named store -> showFlakeMetadata config opts store openings dataDir options flags named
    reading given action = do
      named <- readWholeFlake config SearchUp (fromMaybe flakeByDefault given)
      chosenStore >>= action named

-- | The inputs that @flake update@ is given, with what there is to say of
-- them.
inputsToUpdate :: [String] -> IO UpdatedInputs
inputsToUpdate inputs = do
  (warnings, updates) <- updatedInputs <$> traverse (commandLineBytes "the input") inputs
  logger <- cliLogger
  traverse_ (logWarning logger) warnings
  either failError pure updates

-- | Lock a flake and write its lock file, under the settings the flake asks
-- for that the user takes.  What was downloaded before is asked for again,
-- since the point is to lock what a reference names now.
lockGivenFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> NamedFlake -> IO ()
lockGivenFlake configured opts chosen openings dataDir options given = do
  (config, store, named) <- settleFlake configured {ncTarballTtl = 0} opts chosen openings dataDir given
  withReadOnlySession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
      void (evalOrExit st (openNamedFlake named >>= lockFlakeWith config options named))
