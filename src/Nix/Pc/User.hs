{-# LANGUAGE CPP #-}

-- | The PC that a command of @nova-nix pc@ works on, which is the signed-in
-- user's.  Only Windows has one: elsewhere each command is refused.
module Nix.Pc.User
  ( withUserSession,
    userSessionRefusal,
    userPlanFile,
  )
where

import Data.Text (Text)
import Nix.Pc (Session)
import Nix.Pc.Run (Purpose)
import System.Directory (getAppUserDataDirectory)
import System.FilePath ((</>))
#if defined(mingw32_HOST_OS)
import Nix.Pc.Win32 (isElevatedHalf)
import Nix.Pc.Windows (userPlaces, withPcSession)
#endif

-- | The file of settings a command reads when none is named.  It is in the
-- user's own folder, wherever the command runs, so that a folder of somebody
-- else's never chooses the settings.  Windows finds it by the variable
-- @USERPROFILE@, which 'withUserSession' holds to the profile folder.
userPlanFile :: IO FilePath
userPlanFile = (</> "pc.nix") <$> getAppUserDataDirectory "nova-nix"

-- | Why the settings of the user are not changed from this process, if they
-- are not: it runs as administrator.
userSessionRefusal :: IO (Maybe Text)

-- | Run a command on the user's PC, given what it is for and how it says lines
-- to the user, or answer why it cannot run.
withUserSession :: Purpose -> ([Text] -> IO ()) -> (Session IO -> IO (Either Text a)) -> IO (Either Text a)
#if defined(mingw32_HOST_OS)
userSessionRefusal = do
  elevated <- isElevatedHalf
  pure $
    if elevated
      then Just "this window runs as administrator, and your own settings take no administrator's rights"
      else Nothing

withUserSession purpose tell command =
  userSessionRefusal >>= maybe onOwn (\why -> pure (Left (why <> "; run nova-nix pc in a window that does not")))
  where
    onOwn = userPlaces >>= either (pure . Left) (\places -> withPcSession purpose places tell command)
#else
userSessionRefusal = pure Nothing

withUserSession _ _ _ = pure (Left "nova-nix pc sets up a Windows PC, and this system is not Windows")
#endif
