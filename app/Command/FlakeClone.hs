-- | @flake clone@: a flake's repository cloned into a directory, or its tree
-- copied there ("Nix.Flake.Clone").
module Command.FlakeClone
  ( cloneFlake,
  )
where

import Command.NamedFlake (NamedFlake (..))
import Command.Session (CommandStore, bytesHostPath, commandLineBytes, commandStoreDir, evalOrExit, failError, withFetchingSession, withReadOnlySession)
import Control.Monad (mfilter, when)
import Data.Text (Text)
import Nix.Cli.Args (CliOpts)
import Nix.Config (NixConfig)
import Nix.ErrorText (escapedControls, ioFailureMessage)
import Nix.Eval (GitRemote (..), MonadEval (..), fetchInput, gitRemote, inputStep, repositoryVariables)
import Nix.Eval.IO (sourceTree)
import Nix.Eval.Policy (hostPathRules)
import Nix.Eval.Types (ErrorStream (..), InputStream (..), ProgramResult (..), ProgramRun (..))
import Nix.Fetch.Input (FetchedInput (..))
import Nix.Flake.Clone (CloneSource (..), checkCopied, cloneArguments, cloneSource)
import Nix.Flake.Ref (FlakeRef (..))
import Nix.Flake.Registry (RegistryUse (..))
import Nix.Flake.WorkTree (gitFailed, gitResult, pathArgument)
import Nix.HostPath (hostPathText)
import Nix.Store (unpackNarEntry)
import Nix.Store.CaseSensitive (nearestCaseSensitivity)
import Nix.Substituter (OpeningScope)
import qualified System.Directory.OsPath as OsDir
import System.IO.Error (tryIOError)
import System.OsPath (OsPath)
import qualified System.OsPath as OP

-- | Clone what a reference names into the directory given, which has to be
-- given.  The registries are asked of any reference, as @flake prefetch@ asks
-- them.
cloneFlake :: NixConfig -> CliOpts -> CommandStore -> OpeningScope -> FilePath -> Maybe FilePath -> NamedFlake -> IO ()
cloneFlake config opts store openings dataDir given named = do
  to <- maybe (failError "missing flag '--dest'") pure (mfilter (not . null) given)
  path <- commandLineBytes "--dest" to >>= bytesHostPath
  -- A separator at its end would name what is in the directory.
  let place = OP.dropTrailingPathSeparator path
  withReadOnlySession config opts store openings $ \session ->
    withFetchingSession opts config (commandStoreDir store) session dataDir $ \st -> do
      resolved <- evalOrExit st (registryFlake AllRegistries (nfReference named))
      source <- evalOrExit st (inputStep (\ctx -> cloneSource ctx (flakeInput resolved)))
      case source of
        ClonedRepository url branch -> do
          remote <- evalOrExit st (gitRemote hostPathRules url)
          cloneRepository remote branch path
        CopiedTree -> do
          -- A link to nothing is there too, and nothing is made through it.
          taken <- either (const False) (const True) <$> tryIOError (OsDir.pathIsSymbolicLink place)
          when taken $ failError ("cannot clone into existing path \"" <> hostPathText path <> "\"")
          tree <- evalOrExit st (fetchInput (flakeInput resolved) >>= sourceTree . fetchedPath)
          file <- OP.decodeFS place
          sensitivity <- nearestCaseSensitivity place
          either failError pure (checkCopied sensitivity tree)
          -- The names in the tree are someone else's, and a failure has them.
          tryIOError (unpackNarEntry sensitivity file tree) >>= either (failError . escapedControls . ioFailureMessage) (either (failError . escapedControls) pure)

-- | Have Git clone a repository, with this process's own standard input and
-- error, since it may ask for a password.  No variable of another repository
-- reaches it, which would have it write there.
cloneRepository :: GitRemote -> Maybe Text -> OsPath -> IO ()
cloneRepository remote branch to = do
  directory <- either failError pure (pathArgument to)
  cloned <- gitResult (ProgramRun "git" (cloneArguments repository branch directory) repositoryVariables [] InheritedInput InheritedErrors)
  case resultStatus <$> cloned of
    Left why -> failError why
    Right 0 -> pure ()
    Right status -> failError (gitFailed status)
  where
    repository = case remote of
      LocalRepository path -> path
      RemoteRepository url -> url
