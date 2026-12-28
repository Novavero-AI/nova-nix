{-# LANGUAGE CPP #-}

-- | What @nova-nix self install@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows.Install@), and on any other system the reason there
-- is none.
module Nix.Cli.Self.Install
  ( installMachine,
  )
where

import Data.Text (Text)
import Nix.Cli.Self.Run (Machine)
import Nix.Cli.Self.Windows.InstallPlan (Found, Step)
#if defined(mingw32_HOST_OS)
import qualified Nix.Cli.Self.Windows.Install as Windows
#endif

-- | This machine, or why there is no install on it.
installMachine :: Either Text (Machine () Found Step)

#if defined(mingw32_HOST_OS)

installMachine = Right Windows.thisMachine

#else

installMachine =
  Left "nova-nix self install sets up a store on Windows; here, run the installer of https://github.com/Novavero-AI/install-nova-nix with --store-only"

#endif
