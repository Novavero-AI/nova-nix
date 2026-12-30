{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self install@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows.Install@) or a POSIX one
-- (@Nix.Cli.Self.Posix.Install@), where Linux and macOS are served.
module Nix.Cli.Self.Install
  ( installOn,
    storePartOn,
    rootInstallOn,
    handedToRoot,
  )
where

import Data.Text (Text)
import Data.Version (Version)
import Data.Word (Word32)
import Nix.Cli.Self.Elevate (Again (..))
#if defined(mingw32_HOST_OS)
import Data.Bifunctor (first)
import Nix.Cli.Self.Elevate (rightsFor)
import Nix.Cli.Self.Plan (Audience (..), Consent (..), EncryptAsked (..), Escalation (..), Prepared (..), Scope (..), SelfPlan (..), StorePart, refusedWith)
import Nix.Cli.Self.Run (Rights (..))
import qualified Nix.Cli.Self.Windows.Install as Windows
import qualified Nix.Cli.Self.Windows.InstallPlan as Plan
#else
import Data.Bifunctor (bimap)
import Data.Maybe (isJust)
import Nix.Cli.Self.Plan (Asked (..), Audience (..), EncryptAsked (..), Prepared (..), Scope (..), StorePart (..), refusedWith, sudoRefusal, systemRefusal)
import qualified Nix.Cli.Self.Posix as OneUser
import qualified Nix.Cli.Self.Posix.DaemonInstall as DaemonInstall
import qualified Nix.Cli.Self.Posix.Install as Posix
import qualified Nix.Cli.Self.Posix.InstallPlan as Plan
import qualified Nix.Cli.Self.Posix.Volume as Volume
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import System.Environment (getArgs, lookupEnv)
import System.Info (os)
import qualified System.Posix.User as User
#endif

-- | @build-users-group@ as the daemon would read it, with the files read for
-- it, which an install for every user on Linux and macOS asks.
type Settings = IO (Either Text (Maybe Text, [FilePath]))

-- | This machine, for the install asked for, or why there is no install on it.
-- It is given when the store's volume is encrypted, the release of the
-- running program, where to say what a step waits for or leaves, and where to
-- warn of what the machine lacks once an install is done, and how the
-- daemon's settings are read.
installOn :: Scope -> EncryptAsked -> Version -> (Text -> IO ()) -> ([Text] -> IO ()) -> Settings -> IO (Either Text (Prepared Again))

-- | Root's part of an install for every user on Linux or macOS, for the store
-- of the user with this id, which a run of the user's starts, or why this
-- process does not do it.
rootInstallOn :: EncryptAsked -> Version -> Settings -> Word32 -> (Text -> IO ()) -> IO (Either Text (Prepared Again))

-- | Where the install asked for is that of every user on a POSIX system and
-- the process is not root's: have a process of root's do it, and answer how
-- that went.
handedToRoot :: Scope -> (Text -> IO ()) -> IO (Maybe (Either Text ()))

-- | Root's part of an install or an uninstall for the user with this id
-- ("Nix.Cli.Self.Posix.Volume"), or why it is not done here.  It is given
-- where to say what a step passes over.
storePartOn :: StorePart -> Word32 -> (Text -> IO ()) -> IO (Either Text (Prepared Again))

-- | Why @--owner@ and @--encrypt@ are refused where there is no store on a
-- volume.
ownerElsewhere, encryptElsewhere :: Text
ownerElsewhere = "--owner is for macOS"
encryptElsewhere = "--encrypt is for macOS"

#if defined(mingw32_HOST_OS)

storePartOn _ _ _ = pure (Left ownerElsewhere)

rootInstallOn _ _ _ _ _ = pure (Left "--owner is for Linux and macOS")

handedToRoot _ _ = pure Nothing

installOn _ EncryptAnyway _ _ _ _ = pure (Left encryptElsewhere)
installOn scope WhereFileVault version say warn _ = do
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

storePartOn part owner say
  | os /= "darwin" = pure (Left ownerElsewhere)
  | otherwise = do
      user <- User.getEffectiveUserID
      pure $
        if user /= 0
          then Left "--owner is for root: leave it out, and root is asked for where it is needed"
          else
            let planned found = found >>= \facts -> Volumes.selfPlan part (steps (Volume.systemNix system) facts)
                system = Volume.macSystem say
             in Right (Prepared (Volume.volumeMachine system (fromIntegral owner)) part planned)
  where
    steps nix facts = case part of
      SetUpStore asked -> Volumes.setUpSteps nix asked facts
      TakeDownStore -> Volumes.removeSteps nix facts

rootInstallOn asked version settings owner say = case systemRefusal os (ToInstall (WholeInstall EveryUser)) of
  Just why -> pure (Left why)
  Nothing
    | asked == EncryptAnyway, os /= "darwin" -> pure (Left encryptElsewhere)
    | otherwise -> do
        user <- User.getEffectiveUserID
        if user /= 0
          then pure (Left "--owner is for root: leave it out, and root is asked for where it is needed")
          else Right <$> DaemonInstall.rootPart asked version settings owner say

handedToRoot scope say
  | scope /= WholeInstall EveryUser || isJust (systemRefusal os (ToInstall scope)) = pure Nothing
  | otherwise = do
      user <- User.getEffectiveUserID
      if user == 0
        then pure Nothing
        else
          Just
            <$> ( OneUser.commonPlaces say >>= \case
                    Left why -> pure (Left why)
                    Right common -> do
                      arguments <- getArgs
                      OneUser.runAsRoot common (arguments <> ["--owner", show user])
                )

installOn scope asked version say _ settings = case systemRefusal os (ToInstall scope) of
  Just why -> pure (Left why)
  Nothing
    | asked == EncryptAnyway, os /= "darwin" -> pure (Left encryptElsewhere)
    | scope == WholeInstall EveryUser -> do
        -- Root's own run, since 'handedToRoot' takes any other.
        refusal <- sudoRefusal <$> lookupEnv "SUDO_UID"
        maybe (rootInstallOn asked version settings 0 say) (pure . Left) refusal
    | otherwise -> do
        let planned = bimap (refusedWith Plan.refusalText) Plan.selfPlan . Plan.installPlan
        fmap (\machine -> Prepared machine () planned) <$> Posix.thisMachine scope asked version say

#endif
