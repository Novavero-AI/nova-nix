{-# LANGUAGE CPP #-}

-- | What @nova-nix self uninstall@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows@), and on any other system the reason there is none.
module Nix.Cli.Self.Uninstall
  ( uninstallMachine,
    selfDeleteFinish,
  )
where

import Data.Text (Text)
import Nix.Cli.Self.Run (Machine, Rights)
import Nix.Cli.Self.Windows.Plan (Audience, Found, Step, StoreFate)
import System.Exit (ExitCode)
#if defined(mingw32_HOST_OS)
import qualified Nix.Cli.Self.Windows as Windows
#endif

-- | This machine, for the install of the audience given, and given the rights
-- of this process and where to say what a step passes over or leaves, or why
-- there is no uninstall on it.
uninstallMachine :: Audience -> Rights -> (Text -> IO ()) -> IO (Either Text (Machine StoreFate Found Step))

-- | The work of the copy of the program that deletes the program an
-- uninstall ran, for a command line that asks for it, and 'Nothing' for any
-- other.
selfDeleteFinish :: [String] -> Maybe (IO ExitCode)

#if defined(mingw32_HOST_OS)

uninstallMachine = Windows.thisMachine

selfDeleteFinish = Windows.finishSelfDelete

#else

uninstallMachine _ _ _ =
  pure (Left "nova-nix self uninstall removes an install on Windows; here, run the installer of https://github.com/Novavero-AI/install-nova-nix with --uninstall")

selfDeleteFinish _ = Nothing

#endif
