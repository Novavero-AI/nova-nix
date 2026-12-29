{-# LANGUAGE CPP #-}

-- | What @nova-nix self install@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows.Install@) or a POSIX one
-- (@Nix.Cli.Self.Posix.Install@), of which only Linux is served.
module Nix.Cli.Self.Install
  ( installOn,
  )
where

import Data.Text (Text)
import Data.Version (Version)
import Nix.Cli.Self.Elevate (Again (..))
#if defined(mingw32_HOST_OS)
import Data.Bifunctor (first)
import Nix.Cli.Self.Elevate (rightsFor)
import Nix.Cli.Self.Plan (Audience (..), Consent (..), Escalation (..), Prepared (..), Scope (..), SelfPlan (..), refusedWith)
import Nix.Cli.Self.Run (Rights (..))
import qualified Nix.Cli.Self.Windows.Install as Windows
import qualified Nix.Cli.Self.Windows.InstallPlan as Plan
#else
import Data.Bifunctor (bimap)
import Nix.Cli.Self.Plan (Asked (..), Prepared (..), Scope, refusedWith, systemRefusal)
import qualified Nix.Cli.Self.Posix.Install as Posix
import qualified Nix.Cli.Self.Posix.InstallPlan as Plan
import System.Info (os)
#endif

-- | This machine, for the install asked for, or why there is no install on it.
-- It is given the release of the running program, where to say what a step
-- waits for or leaves, and where to warn of what the machine lacks once an
-- install is done.
installOn :: Scope -> Version -> (Text -> IO ()) -> ([Text] -> IO ()) -> IO (Either Text (Prepared Again))

#if defined(mingw32_HOST_OS)

installOn scope version say warn = do
  rights <- case scope of
    WholeInstall audience -> rightsFor audience
    StoreOnly -> pure RightsHeld
  let audience = case scope of
        StoreOnly -> OneUser
        WholeInstall chosen -> chosen
      planned = first (refusedWith (Plan.refusalText audience)) . Plan.installPlan
      shown plan =
        SelfPlan
          { selfVerb = "install",
            selfSteps = Plan.planSteps plan,
            selfDescribe = Plan.describeStep audience,
            selfChanges = const [],
            selfNothing = Plan.nothingLines plan,
            selfNotes = Plan.planNotes plan,
            selfConsent = UnlessNo,
            selfQuestion = Plan.questionLines plan,
            selfFinished = Plan.finishedLines plan,
            selfAfter = Windows.hostWarnings scope >>= warn,
            selfEscalation =
              if rights == RightsHeld
                then Nothing
                else Just (Escalation rights (const False) InstallEveryUser)
          }
  fmap (\machine -> Prepared machine () (fmap shown . planned)) <$> Windows.thisMachine scope version say

#else

installOn scope version say _ = case systemRefusal os (ToInstall scope) of
  Just why -> pure (Left why)
  Nothing -> do
    let planned = bimap (refusedWith Plan.refusalText) Plan.selfPlan . Plan.installPlan
    fmap (\machine -> Prepared machine () planned) <$> Posix.thisMachine scope version say

#endif
