{-# LANGUAGE CPP #-}

-- | The PC that a command of @nova-nix pc@ works on, which is the signed-in
-- user's.  Only Windows has one: elsewhere each command is refused.
module Nix.Pc.User
  ( withUserSession,
    userPlanFile,
  )
where

import Data.Text (Text)
import Nix.Pc (Session (..))
import Nix.Pc.Run (Purpose)
import System.Directory (getAppUserDataDirectory)
import System.FilePath ((</>))
#if defined(mingw32_HOST_OS)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Nix.Pc.Win32 (isElevatedHalf)
import Nix.Pc.Windows (freePackages, keepsPackages, keptAt, packagesAt, pcMachine, readRecord, readSavedPlan, saveContents, savePlan, userPlaces, withPc)
import Nix.Profile.Generation (currentEpochSeconds)
import System.Win32.Info (getUserName)
#endif

-- | The file of settings a command reads when none is named.  It is in the
-- user's own folder, wherever the command runs, so that a folder of somebody
-- else's never chooses the settings.  Windows finds it by the variable
-- @USERPROFILE@, which 'withUserSession' holds to the profile folder.
userPlanFile :: IO FilePath
userPlanFile = (</> "pc.nix") <$> getAppUserDataDirectory "nova-nix"

-- | Run a command on the user's PC, given what it is for and how it says lines
-- to the user, or answer why it cannot run.
withUserSession :: Purpose -> ([Text] -> IO ()) -> (Session IO -> IO (Either Text a)) -> IO (Either Text a)
#if defined(mingw32_HOST_OS)
withUserSession purpose tell command = do
  elevated <- isElevatedHalf
  if elevated
    then pure (Left "this window runs as administrator, and your own settings take no administrator's rights; run nova-nix pc in a window that does not")
    else userPlaces >>= either (pure . Left) onPlaces
  where
    onPlaces places = do
      account <- T.pack <$> getUserName
      fromMaybe (Left "another nova-nix pc is at work on these settings") <$> withPc purpose places (command . session account)
    session account pc =
      Session
        { sessionMachine = pcMachine pc,
          sessionAccount = account,
          sessionState = readRecord pc,
          sessionKeep = saveContents pc,
          sessionSavePlan = savePlan pc,
          sessionPlanOf = readSavedPlan pc,
          sessionKeptAt = T.pack . keptAt pc,
          sessionPackagesAt = packagesAt pc,
          sessionFreePackages = freePackages pc,
          sessionKeepsPackages = keepsPackages pc,
          sessionTime = currentEpochSeconds,
          sessionSay = tell
        }
#else
withUserSession _ _ _ = pure (Left "nova-nix pc sets up a Windows PC, and this system is not Windows")
#endif
