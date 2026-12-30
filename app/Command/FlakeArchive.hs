-- | @flake archive@: a flake's tree and those of its inputs put into the
-- store.
module Command.FlakeArchive
  ( archiveFlake,
  )
where

import Command.Locking (LockOptions, lockFlakeWith)
import Command.NamedFlake (NamedFlake, fetchedFor, openNamedFlake)
import Command.Session (CommandStore, commandStoreDir, evalOrExit, printJson, withFetchingSession, withReadOnlySession, withReadWriteSession)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Nix.Cli.Args (CliOpts)
import Nix.Cli.FlakeOutputs (ShownAs (..))
import Nix.Cli.FlakeTrees (ArchiveFlags (..), JsonFlags (..))
import Nix.Config (NixConfig)
import Nix.Eval (fetchInput, inputStep)
import Nix.Eval.IO (EvalIO)
import Nix.Fetch.Input (FetchedInput (..), finalInput)
import Nix.Fetch.Url (refuse)
import Nix.Flake.Archive (archiveJson, inputsWithTrees, lockedStorePath)
import Nix.Flake.Callable (CallableFlake (..))
import Nix.Flake.Lock (LockedNode (..), NodeKey)
import Nix.Flake.Open (FlakeLocation (..), TreeOrigin (..))
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Profile.Generation (Changes (..))
import Nix.Store.Path (defaultStoreDir, storePathToText)
import Nix.Substituter (OpeningScope)

-- | Lock a flake as the options say, fetch it and every input its lock file
-- names, and print their store paths where JSON is asked for.  On a dry run
-- no input is fetched for this: its path follows from its NAR hash.  Nothing
-- the flake asks for in its @nixConfig@ is used, as upstream uses none here.
archiveFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> ArchiveFlags -> NamedFlake -> IO ()
archiveFlake config opts store openings dataDir options flags named = do
  told <- inSession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
      evalOrExit st $ do
        flake <- openNamedFlake named
        (_, fetched) <- fetchedFor named flake
        callable <- lockFlakeWith config options named flake
        paths <- treePaths (afChanges flags) callable
        inputStep (const (either refuse pure (archiveJson (fetchedPath fetched) paths (cfLock callable))))
  -- The trees are in the store by now, as the session adds them.
  case jfShownAs (afJson flags) of
    ShownAsJson -> printJson (jfLayout (afJson flags)) told
    ShownAsLines -> pure ()
  where
    inSession = case afChanges flags of
      MakeChanges -> withReadWriteSession
      DryRun -> withReadOnlySession

-- | The store path of each input's tree.  What locking fetched already is not
-- looked for again.
treePaths :: Changes -> CallableFlake -> EvalIO (Map NodeKey Text)
treePaths changes callable =
  inputStep (\ctx -> pure (inputsWithTrees ctx (cfLock callable))) >>= Map.traverseWithKey treePath
  where
    treePath key node = case flOrigin <$> Map.lookup key (cfPlaces callable) of
      Just (FetchedFor _ fetched) -> pure (fetchedPath fetched)
      _ -> found (nodeLocked node)
    found ref = case changes of
      MakeChanges -> fetchedPath <$> fetchInput (finalInput (flakeInput ref))
      DryRun -> storePathToText defaultStoreDir <$> inputStep (`lockedStorePath` ref)
