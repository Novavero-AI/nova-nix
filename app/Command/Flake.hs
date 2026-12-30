-- | The commands on a flake itself ("Nix.Cli.Flake").
module Command.Flake
  ( flakeCommand,
  )
where

import Command.Locking (LockOptions, lockFlakeWith, readLockFlags, readWholeFlake, updating)
import Command.NamedFlake (NamedFlake, openNamedFlake, settleFlake)
import Command.Session (CommandStore, cliLogger, commandLineBytes, commandStoreDir, evalOrExit, failError, withFetchingSession, withReadOnlySession)
import Control.Monad (void)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe)
import Nix.Cli.Args (CliOpts (..), flakeByDefault)
import Nix.Cli.Flake (FlakeCommand (..), flakeLocker)
import Nix.Cli.Locking (updatedInputs)
import Nix.Config (NixConfig (..))
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Lock.Walk (UpdatedInputs)
import Nix.Logger (logWarning)
import Nix.Substituter (OpeningScope)

-- | Run one of the commands.  What the command line says is read whole
-- before the store is chosen.
flakeCommand :: NixConfig -> CliOpts -> IO CommandStore -> OpeningScope -> FilePath -> FlakeCommand -> IO ()
flakeCommand config opts chosenStore openings dataDir command = do
  options <- readLockFlags config (flakeLocker command) (optLockFlags opts)
  case command of
    FlakeLock given -> lockedAs options given
    FlakeUpdate given inputs -> inputsToUpdate inputs >>= \updates -> lockedAs (updating updates options) given
  where
    lockedAs options given = do
      named <- readWholeFlake config SearchUp (fromMaybe flakeByDefault given)
      store <- chosenStore
      lockGivenFlake config opts store openings dataDir options named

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
