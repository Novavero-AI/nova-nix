{-# LANGUAGE LambdaCase #-}

-- | The flake registries of a command: the entries that its line's flags give
-- them ("Nix.Cli.RegistryFlag"), read before the command runs, and what the
-- commands on the registries work through ("Nix.Cli.Registry").
module Command.Registries
  ( withFlagEntries,
    registryAccess,
  )
where

import Command.Locking (lockFlakeWith, readLockFlags, readWholeFlake)
import Command.NamedFlake (NamedFlake (..), openNamedFlake)
import Command.Session (CommandStore, cliLogger, commandInputContext, commandStoreDir, evalOrExit, flakeRegistryFiles, flakeRegistrySources, toStdout, userHome, withFetchingSession, withReadOnlySession)
import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Nix.Builder.Settings (settingsTransferPolicy)
import Nix.Cli.Args (CliOpts (..))
import Nix.Cli.Locking (LockFlag (..), Locker (..))
import Nix.Cli.Registry (RegistryAccess (..))
import Nix.Cli.RegistryFlag (RegistryFlag (..))
import Nix.Config (NixConfig (..))
import Nix.Eval (MonadEval (..), fetchInput, inputStep)
import Nix.Eval.IO (EvalIO, readKeptUrl)
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.CacheHome (lazyDownloadCache)
import Nix.Fetch.Input (Scheme (..), schemeName)
import Nix.Flake.Callable (CallableFlake (..))
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Lock (FoundNode (..), InputPath (..), LockFile, findInput, lockInputs, nodeLocked)
import Nix.Flake.Ref (flakeRefFromAttrs)
import Nix.Flake.Registry (RegistryEntry, registryEntry)
import Nix.Substituter (OpeningScope)

-- | The command line with the registry entries its flags come to.  Each flag
-- is read under the entries of those before it, which are looked at first.
withFlagEntries :: NixConfig -> IO CommandStore -> OpeningScope -> FilePath -> CliOpts -> IO CliOpts
withFlagEntries config chosenStore openings dataDir given = foldM reading given (optRegistryFlags given)
  where
    reading opts flag = (\entries -> opts {optRegistryEntries = optRegistryEntries opts ++ entries}) <$> entriesOf opts flag
    entriesOf opts = \case
      OverrideFlake from to -> (\source target -> [registryEntry source target]) <$> reference from <*> reference to
      InputsFrom ref -> readWholeFlake config SearchUp ref >>= lockedInputs opts
    reference = fmap nfReference . readWholeFlake config SearchUp
    -- The flake is locked as a command that only uses it locks it.
    lockedInputs :: CliOpts -> NamedFlake -> IO [RegistryEntry]
    lockedInputs opts named = do
      options <- readLockFlags config UsesFlake [NoWriteLockFile]
      store <- chosenStore
      withReadOnlySession config opts store openings $ \session ->
        withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
          evalOrExit st $
            openNamedFlake named >>= lockFlakeWith config options named >>= inputEntries . cfLock

-- | What the commands on flake registries work through.  A store is chosen
-- only for the download of the global registry, as a lookup downloads it, and
-- opened only for the flake that a pin fetches.
registryAccess :: CliOpts -> NixConfig -> IO CommandStore -> OpeningScope -> FilePath -> IO RegistryAccess
registryAccess opts config chosenStore openings dataDir = do
  logger <- cliLogger
  (user, _) <- flakeRegistryFiles
  sources <- flakeRegistrySources opts config
  cache <- lazyDownloadCache logger (ncTarballTtl config) userHome
  pure
    RegistryAccess
      { raContext = commandInputContext config,
        raUserRegistry = user,
        raSources = sources,
        raDownload = \url -> chosenStore >>= \store -> readKeptUrl logger (settingsTransferPolicy config) cache (commandStoreDir store) url,
        raFetch = fetched,
        raLogger = logger,
        raPrint = toStdout . TIO.putStrLn
      }
  where
    fetched input = do
      store <- chosenStore
      withReadOnlySession config opts store openings $ \session ->
        withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
          evalOrExit st (fetchInput input)

-- | An entry for each input of the flake a lock file is of, from the input's
-- name to what it is locked to, through the inputs it follows.
inputEntries :: LockFile -> EvalIO [RegistryEntry]
inputEntries lock = concat <$> traverse entry (Map.keys (lockInputs lock))
  where
    entry name =
      either throwEvalError pure (findInput lock (InputPath [name])) >>= \case
        Just (FoundNode _ node) -> (\from -> [registryEntry from (nodeLocked node)]) <$> inputStep (`flakeRefFromAttrs` byName name)
        _ -> pure []
    byName name = Map.map (AttrString . TE.encodeUtf8) (Map.fromList [("type", schemeName SchemeIndirect), ("id", name)])
