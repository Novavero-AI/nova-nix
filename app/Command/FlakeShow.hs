-- | @flake show@: a flake's outputs listed ("Nix.Flake.Show").
module Command.FlakeShow
  ( showFlakeOutputs,
  )
where

import Command.Locking (LockOptions, lockFlakeWith)
import Command.NamedFlake (NamedFlake (..), openNamedFlake)
import Command.Session (CommandStore, addMade, commandStoreDir, evalOrExit, printBytes, printJson, withCliSession, withReadWriteSession)
import Command.Target (flakeOutputs)
import Data.ByteString (ByteString)
import qualified Data.Text.Encoding as TE
import Nix.Cli.Args (CliOpts)
import Nix.Cli.FlakeOutputs (ShowFlags (..), ShownAs (..))
import Nix.Config (AssignedSettings, NixConfig (..), isAssigned)
import qualified Nix.Config as Config
import Nix.Eval (NixValue, currentSystemStr, force, inputStep)
import Nix.Eval.CRegion (Regions (..))
import Nix.Eval.IO (EvalIO, wrapIO)
import Nix.Flake.Callable (CallableFlake (..))
import Nix.Flake.Open (OpenFlake (..), lockedReference)
import Nix.Flake.Output (Systems (..))
import Nix.Flake.Ref (flakeRefToString)
import Nix.Flake.Show (ShowOptions (..), outputsJson, renderHeading, renderLine, showOutputs)
import Nix.Logger (escapeFilterFor, filterLogLine)
import Nix.Substituter (OpeningScope)
import System.Directory (getCurrentDirectory)
import System.IO (stdout)

-- | List a flake's outputs.  Nothing the flake asks for in its @nixConfig@
-- is used, as upstream uses none of it here.  A derivation is not built to
-- find out what an output is, unless someone set that one may be: the
-- settings given are those a file, the environment or a flag has set.
showFlakeOutputs :: NixConfig -> CliOpts -> AssignedSettings -> CommandStore -> OpeningScope -> FilePath -> LockOptions -> ShowFlags -> NamedFlake -> IO ()
showFlakeOutputs configured opts assigned store openings dataDir options flags named = do
  escapes <- escapeFilterFor stdout
  cwd <- getCurrentDirectory
  let -- The only escape sequences in a line are its own styles.
      put :: ByteString -> EvalIO ()
      put line = wrapIO (printBytes (filterLogLine escapes line <> "\n"))
  -- The session may write to its store, as upstream's may: in one that may
  -- not, a derivation to import from is missing and not refused.  What it
  -- fetched and made is added, so that the next command need not fetch it.
  withReadWriteSession config opts store openings $ \session ->
    withCliSession opts config (commandStoreDir store) session dataDir cwd RegionsCollect $ \st -> case sfShownAs flags of
      ShownAsLines -> do
        evalOrExit st $ do
          callable <- locked
          reference callable >>= put . renderHeading
          outputsOf callable >>= showOutputs shown (put . renderLine)
        addMade session st
      ShownAsJson -> do
        json <- evalOrExit st (locked >>= outputsOf >>= outputsJson shown)
        addMade session st
        printJson (sfLayout flags) json
  where
    config
      | isAssigned Config.allowImportFromDerivationKey assigned = configured
      | otherwise = configured {ncAllowImportFromDerivation = False}
    shown = ShowOptions (Systems currentSystemStr (sfCoverage flags)) (sfLegacy flags)
    locked = openNamedFlake named >>= lockFlakeWith config options named
    outputsOf :: CallableFlake -> EvalIO NixValue
    outputsOf callable = flakeOutputs named callable >>= force
    -- The reference of the tree that was fetched, or what was asked for where
    -- that has none.
    reference callable =
      maybe (pure (nfShown named)) (fmap TE.decodeUtf8Lenient . inputStep . flip flakeRefToString) (lockedReference (ofLocation (cfFlake callable)))
