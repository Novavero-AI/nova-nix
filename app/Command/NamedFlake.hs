{-# LANGUAGE LambdaCase #-}

-- | A flake that the command line names: reading its reference, and opening
-- it for a command.
--
-- A flake is opened twice.  Its @nixConfig@ may say what a command's store is
-- opened with, so it is first fetched and read in a short session of its own
-- ('settleFlake'), and what the user takes of its settings is in force before
-- the command starts.  The command's own session goes on from what the first
-- one fetched ('openNamedFlake').
module Command.NamedFlake
  ( NamedFlake (..),
    readNamedFlake,
    namedFlake,
    settleFlake,
    settleOneOfSeveral,
    openNamedFlake,
    fetchedFor,
    registriesFor,
  )
where

import Command.Session (CommandStore, alsoAssigned, cliLogger, commandInputContext, commandStoreDir, evalOrExit, failError, failWith, userHome, withFetchingSession, withReadOnlySession, withReadWriteSession)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Cli.Args (CliOpts)
import Nix.Cli.FlakeSettings (settledConfig, takenSettings, terminalQuestion)
import Nix.Config (AssignedSettings, NixConfig (..), assignedSettings)
import Nix.Eval (EvalPolicy (..), GitRemote (..), MonadEval (..), decodedText, gitRemote)
import Nix.Eval.IO (EvalIO, SessionFetches, adoptFetches, noFetches, sessionFetches)
import Nix.Eval.Policy (hostPathRules)
import Nix.ExperimentalFeature (flakesFeature, requireFeature)
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.Input (FetchedInput, Input (..), Scheme (..))
import Nix.Fetch.Url (runChecked)
import Nix.Flake.Directory (FlakeSearch, Remark (..), parseFlakeRefIn)
import Nix.Flake.File (FlakeFile (..), FlakeSetting (..))
import Nix.Flake.Look (lookAtPath)
import Nix.Flake.Open (FlakeLocation (..), OpenFlake (..), TreeOrigin (..), fetchFlake, flakeSettings, throughRegistries)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString)
import Nix.Flake.Registry (RegistryUse (..))
import Nix.Flake.Settings (AcceptSettings (..), AskedSetting (..), Asker (..), askedSettings)
import Nix.HostPath (hostPathBytes)
import Nix.Logger (Level (..), logTextAt, logWarning)
import Nix.Substituter (OpeningScope)
import qualified System.Directory.OsPath as OsDir

-- | A flake the command line names.
data NamedFlake = NamedFlake
  { -- | Its reference as it was given, a path in it made absolute.
    nfReference :: !FlakeRef,
    -- | That reference as messages write it.
    nfShown :: !Text,
    -- | The reference its tree is fetched by: what the registries said of the
    -- one that was given, once they have been asked.
    nfResolved :: !FlakeRef,
    -- | The directory on this machine that its tree is read from, when it is
    -- one: the path of a @path:@ flake, or the top of a Git work tree.
    nfDirectory :: !(Maybe Text),
    -- | What has been fetched for it.
    nfFetches :: !SessionFetches,
    -- | The settings it asks for that the user takes, once they were asked.
    nfTaken :: !AssignedSettings
  }

-- | Read a flake's reference against the working directory, and give its
-- fragment as it is spelled.  What the reading remarks is said before
-- anything is refused, and the experimental feature is asked for last.
readNamedFlake :: NixConfig -> FlakeSearch -> ByteString -> IO (NamedFlake, ByteString)
readNamedFlake config search given = do
  directory <- OsDir.getCurrentDirectory >>= maybe (failError "the working directory has no UTF-8 form") pure . hostPathBytes
  (result, remarks) <- parseFlakeRefIn ctx lookAtPath search directory given
  logger <- cliLogger
  for_ remarks $ \case
    RemarkWarning message -> logWarning logger message
    RemarkNotice message -> logTextAt logger LevelNotice message
  (ref, fragment) <- either failError pure result
  flake <- namedFlake config ref
  pure (flake, fragment)
  where
    ctx = commandInputContext config

-- | The flake of a reference that has been read, for which the experimental
-- feature is asked for.
namedFlake :: NixConfig -> FlakeRef -> IO NamedFlake
namedFlake config ref = do
  shown <- either failError (pure . TE.decodeUtf8Lenient) (fst (runChecked (flakeRefToString (commandInputContext config) ref)))
  either failError pure (requireFeature flakesFeature (ncExperimentalFeatures config))
  pure (NamedFlake ref shown ref Nothing noFetches (assignedSettings []))

-- | Settle the one flake a command reads ('settleFor').
settleFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> NamedFlake -> IO (NixConfig, CommandStore, NamedFlake)
settleFlake = settleFor OnlyFlake

-- | Settle one of the flakes a command reads, which what is said of its
-- settings then names.  Each is given the user's own configuration, and not
-- what another flake made of that, so that what the user allows one flake is
-- allowed to no other, unless the user has the answer kept, which is for that
-- value whichever flake asks.
settleOneOfSeveral :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> NamedFlake -> IO (NixConfig, CommandStore, NamedFlake)
settleOneOfSeveral config opts store openings dataDir named = settleFor (OneOfSeveral (nfShown named)) config opts store openings dataDir named

-- | Fetch and read a flake, and give the configuration and the store that a
-- command goes on with.  The settings the flake asks for that the user takes
-- ('takenSettings') are set over the command line's ('settledConfig').
-- A path among them is copied to the store, which nothing does for a setting
-- that is not taken.  The store stays the one that was chosen, which no flake
-- moves.
settleFor :: Asker -> NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> NamedFlake -> IO (NixConfig, CommandStore, NamedFlake)
settleFor asker config opts store openings dataDir named = do
  (fetched, asked) <- withReadOnlySession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st -> do
      (resolved, directory, flake) <- evalOrExit st $ do
        registries <- registriesFor AllRegistries <$> evalPolicy
        resolved <- throughRegistries registries (nfReference named)
        (,,) resolved <$> sourceDirectory resolved <*> fetchFlake resolved
      fetches <- sessionFetches st
      pure (named {nfResolved = resolved, nfDirectory = directory, nfFetches = fetches}, ffConfig (ofFile flake))
  logger <- cliLogger
  question <- terminalQuestion
  taken <- takenSettings logger question userHome asker (if ncAcceptFlakeConfig config then AcceptEvery else AcceptTrusted) (askedSettings asked) >>= either failError pure
  (warnings, applied) <- settledConfig config <$> ready fetched (Map.restrictKeys asked (Set.fromList (map asName taken)))
  traverse_ (logWarning logger) warnings
  (settled, added) <- either (failWith . ("error: " <>)) pure applied
  pure (settled, alsoAssigned added store, fetched {nfTaken = added})
  where
    ready flake settings = maybe (copied flake settings) pure (traverse written settings)
    written = \case
      SettingValue setting -> Just setting
      SettingPath _ -> Nothing
    copied flake settings = withReadWriteSession config opts store openings $ \session ->
      withFetchingSession opts config (commandStoreDir store) session dataDir $ \st ->
        evalOrExit st (openNamedFlake flake >>= (`flakeSettings` settings))

-- | Open a flake in a command's session, going on from what was fetched for it
-- already.
openNamedFlake :: NamedFlake -> EvalIO OpenFlake
openNamedFlake named = do
  adoptFetches (nfFetches named)
  registries <- registriesFor AllRegistries <$> evalPolicy
  throughRegistries registries (nfResolved named) >>= fetchFlake

-- | What a flake that was opened was fetched for, and what the fetch gave.
fetchedFor :: NamedFlake -> OpenFlake -> EvalIO (FlakeRef, FetchedInput)
fetchedFor named flake = case flOrigin (ofLocation flake) of
  FetchedFor ref fetched -> pure (ref, fetched)
  FoundInStore _ -> throwEvalError ("flake '" <> nfShown named <> "' was not fetched")

-- | The registries a command looks a reference up in, of those that hold for
-- who gives it: none where the @use-registries@ setting is off.  Unlike an
-- expression, a command consults them in pure evaluation too.
registriesFor :: RegistryUse -> EvalPolicy -> RegistryUse
registriesFor use policy
  | epUseRegistries policy = use
  | otherwise = NoRegistries

-- | The directory on this machine that a reference's tree is read from, when
-- it is one ('nfDirectory').
sourceDirectory :: FlakeRef -> EvalIO (Maybe Text)
sourceDirectory ref = case (inputScheme input, attribute "path", attribute "url") of
  (Just SchemePath, Just path, _) -> Just <$> decodedText "the path of a flake" path
  (Just SchemeGit, _, Just url) ->
    decodedText "the URL of a Git repository" url >>= gitRemote hostPathRules >>= \case
      LocalRepository path -> (\bare -> if bare then Nothing else Just path) <$> isBareGitRepository path
      RemoteRepository _ -> pure Nothing
  _ -> pure Nothing
  where
    input = flakeInput ref
    attribute name = case Map.lookup name (inputAttrs input) of
      Just (AttrString value) -> Just value
      _ -> Nothing
