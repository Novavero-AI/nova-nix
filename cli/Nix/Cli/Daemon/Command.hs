{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix daemon install@ and @daemon uninstall@ on a POSIX system, where
-- Linux and macOS are served.  Windows has its own, in the library.
module Nix.Cli.Daemon.Command
  ( Output (..),
    posixInstall,
    windowsOnly,
    posixUninstall,

    -- * What @self install --daemon@ does too
    asTheService,
  )
where

import Control.Applicative ((<|>))
import Data.Text (Text)
import Data.Word (Word32)
import Nix.Profile.Generation (Changes (..))
import qualified System.Environment as Environment
#if !defined(mingw32_HOST_OS)
import Control.Exception (try)
import Data.Bifunctor (first)
import qualified Data.Text as T
import qualified Nix.Cli.Daemon.Posix as Posix
import Nix.Cli.Daemon.Posix.Host (Host (..), Places (..))
import Nix.Cli.Daemon.Posix.InstallPlan (installPlan, stepsAfterMaking)
import Nix.Cli.Daemon.Posix.Plan (Caller (..), Step, describeStep, ownerAsked, planInstalled, planNotes, planSteps, refusalText, uninstallPlan)
import Nix.Cli.Self.Plan (EncryptAsked (..), carryOnText, posixScriptUninstall, refusedWith, stoppedWith)
import Nix.Cli.Self.Run (Ended (..), runSteps)
import Nix.Store.Tree (removalFailureMessage)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv)
import System.Info (os)
import System.Posix.User (getEffectiveUserID)
#endif

-- | Where a command says what it does.
data Output = Output
  { outputSay :: !(Text -> IO ()),
    -- | The changes a dry run would make.
    outputDryRun :: !([Text] -> IO ())
  }

-- | @daemon install@, given the id @--owner@ names and how to read
-- @build-users-group@ as the daemon would, which answers the files read for it
-- too, or 'Nothing' on Windows.  It answers why it did not do all it was to.
posixInstall :: Maybe (Maybe Word32 -> Changes -> IO (Either Text (Maybe Text, [FilePath])) -> Output -> IO (Either Text ()))

-- | Why @daemon install@ on a POSIX system refuses the flags that are
-- Windows's, given @--store@, @--build-accounts@ and
-- @--fixed-output-accounts@.
windowsOnly :: Maybe a -> Maybe b -> Maybe b -> Maybe Text
windowsOnly store accounts fixedOutput
  | Just _ <- store = Just "--store names a Windows service's store; the store here is /nix/store"
  | Just _ <- accounts <|> fixedOutput = Just "--build-accounts and --fixed-output-accounts are for Windows"
  | otherwise = Nothing

-- | @daemon uninstall@, as 'posixInstall' is.
posixUninstall :: Maybe (Maybe Word32 -> Changes -> Output -> IO (Either Text ()))

-- | Read the configuration as the daemon's service does from here on: with
-- none of the variables of the caller's that move the files or add to them,
-- and no @HOME@, so that the home is that of the account that runs, root.
asTheService :: IO ()
asTheService =
  mapM_ Environment.unsetEnv ["HOME", "NIX_CONFIG", "NIX_CONF_DIR", "NIX_USER_CONF_FILES", "NIX_CONFIG_HOME", "XDG_CONFIG_HOME", "XDG_CONFIG_DIRS"]

#if defined(mingw32_HOST_OS)

posixInstall = Nothing

posixUninstall = Nothing

#else

posixInstall = Just install

posixUninstall = Just uninstall

install :: Maybe Word32 -> Changes -> IO (Either Text (Maybe Text, [FilePath])) -> Output -> IO (Either Text ())
install named changes readSettings output
  | os `notElem` servedSystems = pure (Left "this system is not served yet")
  | otherwise = asked "install" named changes $ \owner -> do
      program <- getExecutablePath >>= Dir.canonicalizePath
      asTheService
      settings <- readSettings
      let planned = do
            found <- Posix.lookToInstall machine owner program settings
            pure (first (refusedWith refusalText) (installPlan found))
      start <- hostStartText host machine
      -- How the folder of the store comes to be is planned first, and both
      -- are refused before either changes anything.
      hostMakeNix host WhereFileVault owner >>= \case
        Left why -> pure (Left why)
        Right making ->
          planned >>= \case
            Left why -> pure (Left why)
            Right steps
              | null making, null steps -> Right <$> say ["nova-nix is installed for every user already; nothing was changed.", start]
              | changes == DryRun -> Right <$> outputDryRun output (map fst making <> map (describe machine) (stepsAfterMaking making steps))
              | null making -> installed start steps
              | otherwise ->
                  -- What is at the folder is another thing once it is made.
                  doAll output fst snd making >>= \case
                    Left why -> pure (Left why)
                    Right () -> planned >>= either (pure . Left) (installed start)
  where
    machine = Posix.thisMachine (outputSay output)
    host = placeHost machine
    say = mapM_ (outputSay output)
    installed start steps = carryOut machine output steps ["nova-nix's daemon is installed.", start]

uninstall :: Maybe Word32 -> Changes -> Output -> IO (Either Text ())
uninstall named changes output
  | os `notElem` servedSystems = pure (Left ("this system is not served yet; run " <> posixScriptUninstall <> " --daemon"))
  | otherwise = asked "uninstall" named changes $ \owner -> do
      found <- Posix.lookAt machine owner
      case first (refusedWith refusalText) (uninstallPlan found) of
        Left why -> pure (Left why)
        Right plan
          | not (planInstalled plan) ->
              Right <$> say ("nova-nix is not installed for every user on this machine; nothing was changed." : planNotes plan)
          | changes == DryRun -> do
              outputDryRun output (map (describe machine) (planSteps plan))
              Right <$> say (planNotes plan)
          | otherwise -> carryOut machine output (planSteps plan) (done plan : planNotes plan)
  where
    machine = Posix.thisMachine (outputSay output)
    say = mapM_ (outputSay output)
    done plan
      | null (planSteps plan) = "Nothing was changed."
      | otherwise = "nova-nix's daemon is removed."

-- | Go on with whose store the command is about, where this process may run
-- it ('ownerAsked').
asked :: Text -> Maybe Word32 -> Changes -> (Word32 -> IO (Either Text ())) -> IO (Either Text ())
asked verb named changes go = do
  user <- getEffectiveUserID
  sudoUser <- lookupEnv "SUDO_UID"
  program <- getExecutablePath
  either (pure . Left) go (ownerAsked verb (Caller (fromIntegral user) sudoUser program) changes named)

-- | Do the steps, saying each, and then what is given.
carryOut :: Places -> Output -> [Step] -> [Text] -> IO (Either Text ())
carryOut machine output steps said =
  doAll output (describe machine) perform steps >>= either (pure . Left) (const (Right <$> mapM_ (outputSay output) said))
  where
    perform one = first (T.pack . removalFailureMessage) <$> try (Posix.perform machine one)

-- | Do the steps, saying each, given what each is and how it is done.
doAll :: Output -> (step -> Text) -> (step -> IO (Either Text ())) -> [step] -> IO (Either Text ())
doAll output describing perform steps = do
  ended <- runSteps one steps
  pure $ case ended of
    Finished -> Right ()
    Stopped {} -> Left (T.intercalate "\n" (stoppedWith describing ended <> [carryOnText]))
  where
    one step = do
      outputSay output (describing step <> ".")
      perform step

-- | A step of the daemon's, as the system of the machine says it.
describe :: Places -> Step -> Text
describe = describeStep . hostConvention . placeHost

-- | The systems the @daemon@ commands serve, as 'os' names them.
servedSystems :: [String]
servedSystems = ["linux", "darwin"]

#endif
