{-# LANGUAGE CPP #-}

-- | @nova-nix daemon uninstall@ on a POSIX system, where only Linux is
-- served.  Windows has its own, in the library.
module Nix.Cli.Daemon.Uninstall
  ( Output (..),
    posixUninstall,
  )
where

import Data.Text (Text)
import Data.Word (Word32)
import Nix.Profile.Generation (Changes (..))
#if !defined(mingw32_HOST_OS)
import Data.Bifunctor (first)
import qualified Data.Text as T
import qualified Nix.Cli.Daemon.Posix as Posix
import Nix.Cli.Daemon.Posix.Plan
import Nix.Cli.Self.Plan (carryOnText, posixScriptUninstall, refusedWith, stoppedWith)
import Nix.Cli.Self.Run (Ended (..), runSteps)
import System.Environment (getExecutablePath, lookupEnv)
import System.Info (os)
import System.Posix.User (getEffectiveUserID)
import Control.Exception (try)
import Nix.Store.Tree (removalFailureMessage)
#endif

-- | Where the command says what it does.
data Output = Output
  { outputSay :: !(Text -> IO ()),
    -- | The changes a dry run would make.
    outputDryRun :: !([Text] -> IO ())
  }

-- | The command, given the id @--owner@ names, or 'Nothing' on Windows.  It
-- answers why it did not do all it was to.
posixUninstall :: Maybe (Maybe Word32 -> Changes -> Output -> IO (Either Text ()))

#if defined(mingw32_HOST_OS)

posixUninstall = Nothing

#else

posixUninstall = Just uninstall

uninstall :: Maybe Word32 -> Changes -> Output -> IO (Either Text ())
uninstall named changes output
  | os /= "linux" = pure (Left ("this system is not served yet; run " <> posixScriptUninstall <> " --daemon"))
  | otherwise = do
      user <- getEffectiveUserID
      sudoUser <- lookupEnv "SUDO_UID"
      program <- getExecutablePath
      case ownerAsked (Caller (fromIntegral user) sudoUser program) changes named of
        Left why -> pure (Left why)
        Right owner -> do
          found <- Posix.lookAt Posix.thisMachine owner
          case first (refusedWith refusalText) (uninstallPlan found) of
            Left why -> pure (Left why)
            Right plan -> carryOut plan
  where
    say = mapM_ (outputSay output)
    carryOut plan
      | not (planInstalled plan) =
          Right <$> say ["nova-nix is not installed for every user on this machine; nothing was changed."]
      | changes == DryRun = do
          outputDryRun output (map describeStep (planSteps plan))
          Right <$> say (planNotes plan)
      | otherwise = do
          ended <- runSteps step (planSteps plan)
          case ended of
            Finished -> Right <$> say (done plan : planNotes plan)
            Stopped {} -> pure (Left (T.intercalate "\n" (stoppedWith describeStep ended <> [carryOnText])))
    done plan
      | null (planSteps plan) = "Nothing was changed."
      | otherwise = "nova-nix's daemon is removed."
    step one = do
      say [describeStep one <> "."]
      first (T.pack . removalFailureMessage) <$> try (Posix.perform Posix.thisMachine one)

#endif
