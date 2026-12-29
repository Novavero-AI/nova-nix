{-# LANGUAGE CPP #-}

-- | What @nova-nix self install@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows.Install@), and on any other system the reason there
-- is none.
module Nix.Cli.Self.Install
  ( installMachine,
  )
where

import Data.Text (Text)
import Data.Version (Version)
import Nix.Cli.Self.Plan (Scope)
import Nix.Cli.Self.Run (Machine)
import Nix.Cli.Self.Windows.InstallPlan (Found, Step)
#if defined(mingw32_HOST_OS)
import qualified Nix.Cli.Self.Windows.Install as Windows
#endif

-- | This machine, and what it warns of once an install is done, or why there
-- is no install on it.  It is given what is installed, the release of the
-- running program and where to say what a step waits for.
installMachine :: Scope -> Version -> (Text -> IO ()) -> IO (Either Text (Machine () Found Step, IO [Text]))

#if defined(mingw32_HOST_OS)

installMachine scope version say =
  fmap (\machine -> (machine, Windows.hostWarnings scope)) <$> Windows.thisMachine scope version say

#else

installMachine _ _ _ =
  pure (Left "nova-nix self install installs on Windows; here, run the installer of https://github.com/Novavero-AI/install-nova-nix, with --store-only for the store alone")

#endif
