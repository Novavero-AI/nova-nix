-- | @flake prefetch-inputs@: the trees of a flake's inputs put into the
-- store.
module Command.FlakePrefetchInputs
  ( prefetchFlakeInputs,
  )
where

import Command.FlakeArchive (inputTree)
import Command.Locking (LockOptions, lockFlakeWith)
import Command.NamedFlake (NamedFlake, openNamedFlake)
import Command.Session (CommandStore, cliLogger, commandStoreDir, evalOrExit, exitWithStatus, printError, withFetchingSession, withReadWriteSession)
import Control.Monad (unless)
import Data.Either (lefts)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Nix.Cli.Args (CliOpts)
import Nix.Config (NixConfig)
import Nix.Eval (inputStep)
import Nix.Eval.IO (renderEvalFailure, runEvalIOTraced, wrapIO)
import Nix.Flake.Archive (fetchingLine, inputsWithTrees)
import Nix.Flake.Callable (CallableFlake (..))
import Nix.Flake.Lock (LockedNode (..))
import Nix.Logger (logMessage)
import Nix.Realise (ordinaryFailureStatus)
import Nix.Substituter (OpeningScope)

-- | Lock a flake as the options say, and fetch every input its lock file
-- names into the store, each named before it is fetched.
--
-- A lock file is someone else's, so an input that cannot be fetched keeps none
-- of the others from it: its failure is printed, and the command fails once
-- all have been tried, with no more to say.  Nothing the flake asks for in its
-- @nixConfig@ is used, as upstream uses none here.
prefetchFlakeInputs :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> NamedFlake -> IO ()
prefetchFlakeInputs config opts store openings dataDir options named = do
  failures <- withReadWriteSession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st -> do
      logger <- cliLogger
      (callable, inputs) <- evalOrExit st $ do
        callable <- openNamedFlake named >>= lockFlakeWith config options named
        (,) callable <$> inputStep (\ctx -> pure (inputsWithTrees ctx (cfLock callable)))
      fetched <- for (Map.toList inputs) $ \(key, node) -> do
        tree <- runEvalIOTraced st $ do
          inputStep (\ctx -> fetchingLine ctx (nodeLocked node)) >>= wrapIO . logMessage logger
          inputTree callable key node
        tree <$ either (printError . TE.encodeUtf8 . renderEvalFailure) (const (pure ())) tree
      pure (lefts fetched)
  unless (null failures) $ exitWithStatus ordinaryFailureStatus
