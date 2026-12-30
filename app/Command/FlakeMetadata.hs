-- | @flake metadata@: what is known of a flake's tree and its inputs
-- ("Nix.Flake.Metadata").
module Command.FlakeMetadata
  ( showFlakeMetadata,
  )
where

import Command.Locking (LockOptions, acceptedLocks, lockFlakeWith)
import Command.NamedFlake (NamedFlake (..), fetchedFor, openNamedFlake)
import Command.Session (CommandStore, commandStoreDir, evalOrExit, printBytes, printJson, withFetchingSession, withReadOnlySession)
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTimeZone, getTimeZone)
import Nix.Cli.Args (CliOpts)
import Nix.Cli.FlakeOutputs (ShownAs (..))
import Nix.Cli.FlakeTrees (JsonFlags (..))
import Nix.Config (NixConfig)
import Nix.Eval (inputStep, workTreeChanges)
import Nix.Eval.IO (EvalIO, wrapIO)
import Nix.Fetch.Input (FetchedInput (..), Input (..))
import Nix.Fetch.WorkTree (WorkTreeChanges)
import Nix.Flake.Callable (CallableFlake (..))
import Nix.Flake.File (FlakeFile (..))
import Nix.Flake.Metadata (FlakeMetadata (..), flakeFingerprint, lastModifiedTime, metadataJson, metadataLines)
import Nix.Flake.Open (FlakeLocation (..), OpenFlake (..))
import Nix.Logger (escapeFilterFor, filterLogLine)
import Nix.Substituter (OpeningScope)
import System.IO (stdout)

-- | Lock a flake as the options say, and print what is known of it.  Nothing
-- it asks for in its @nixConfig@ is used, as upstream uses none of it here.
showFlakeMetadata :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> JsonFlags -> NamedFlake -> IO ()
showFlakeMetadata config opts store openings dataDir options flags named =
  withReadOnlySession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st -> do
      (flake, fingerprint) <- evalOrExit st $ do
        flake <- openNamedFlake named
        (resolved, fetched) <- fetchedFor named flake
        -- Asked before the lock file is written, which changes the tree.
        changes <- treeChanges (ofLocation flake) fetched
        callable <- lockFlakeWith config options named flake
        let known = FlakeMetadata (ffDescription (ofFile flake)) (nfReference named) resolved fetched (cfLock callable)
        (,) known <$> inputStep (\ctx -> flakeFingerprint ctx (acceptedLocks config options) changes known)
      case jfShownAs flags of
        ShownAsJson -> evalOrExit st (inputStep (\ctx -> metadataJson ctx fingerprint flake)) >>= printJson (jfLayout flags)
        ShownAsLines -> do
          shown <- evalOrExit st $ do
            modified <- inputStep (const (lastModifiedTime flake))
            zone <- wrapIO (maybe getCurrentTimeZone getTimeZone modified)
            inputStep (\ctx -> metadataLines ctx zone fingerprint flake)
          escapes <- escapeFilterFor stdout
          traverse_ (\line -> printBytes (filterLogLine escapes (TE.encodeUtf8 line) <> "\n")) shown

-- | What changed in the work tree that a flake was fetched from, where it was
-- fetched from one that is dirty.
treeChanges :: FlakeLocation -> FetchedInput -> EvalIO (Maybe WorkTreeChanges)
treeChanges location fetched = case flWorkTree location of
  Just path | Map.notMember "rev" (inputAttrs (fetchedInput fetched)) -> workTreeChanges path
  _ -> pure Nothing
