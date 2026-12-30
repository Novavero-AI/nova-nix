-- | @flake prefetch@: the tree a reference names put into the store.
module Command.FlakePrefetch
  ( prefetchFlake,
  )
where

import Command.NamedFlake (NamedFlake (..))
import Command.Session (CommandStore, cliLogger, commandStoreDir, evalOrExit, failError, printJson, withFetchingSession, withReadWriteSession)
import Data.Foldable (for_)
import Nix.Cli.Args (CliOpts)
import Nix.Cli.FlakeOutputs (ShownAs (..))
import Nix.Cli.FlakeTrees (JsonFlags (..), PrefetchFlags (..))
import Nix.Config (NixConfig)
import Nix.Eval (MonadEval (..), fetchInput, inputStep)
import Nix.Eval.IO (SessionStore (..))
import Nix.Fetch.Input (FetchedInput (..))
import Nix.Flake.Archive (prefetchJson, prefetchLine)
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Flake.Registry (RegistryUse (..))
import Nix.Logger (Level (..), logTextAt)
import Nix.Store.Ops (StoreOps (..))
import Nix.Store.Path (defaultStoreDir, parseStorePath)
import Nix.Substituter (OpeningScope)

-- | Fetch the tree a reference names into the store and say where it is.
--
-- The tree need hold no flake.  The registries are asked of any reference
-- here, one that names a tree already too, and whether or not the
-- @use-registries@ setting has the inputs of flakes looked up in them.
prefetchFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> PrefetchFlags -> NamedFlake -> IO ()
prefetchFlake config opts store openings dataDir flags named =
  withReadWriteSession config opts store openings $ \session -> do
    (fetched, told) <- withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
      evalOrExit st $ do
        resolved <- registryFlake AllRegistries (nfReference named)
        fetched <- fetchInput (flakeInput resolved)
        (,) fetched <$> inputStep (telling resolved fetched)
    -- The tree is in the store by now, as the session adds it, and a link can
    -- be made to it.
    told
    for_ (pfOutLink flags) (linkTree session fetched)
  where
    telling resolved fetched ctx = case jfShownAs (pfJson flags) of
      ShownAsJson -> printJson (jfLayout (pfJson flags)) <$> prefetchJson resolved fetched
      ShownAsLines -> (\line -> cliLogger >>= \logger -> logTextAt logger LevelNotice line) <$> prefetchLine ctx resolved fetched

-- | Make a link to a tree that keeps it in the store.
linkTree :: SessionStore -> FetchedInput -> FilePath -> IO ()
linkTree session fetched link = case (session, parseStorePath defaultStoreDir (fetchedPath fetched)) of
  (ReadWriteSession ops, Just path) -> soAddOutLinkRoot ops link path >>= either failError (const (pure ()))
  _ -> failError ("cannot link to '" <> fetchedPath fetched <> "', which is not in the store")
