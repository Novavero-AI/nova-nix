{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | What @nova-nix self uninstall@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows@) or a POSIX one (@Nix.Cli.Self.Posix@), of which
-- only Linux is served.
module Nix.Cli.Self.Uninstall
  ( Uninstall (..),
    uninstallOn,
    selfDeleteFinish,
  )
where

import Data.Text (Text)
import Nix.Cli.Self.Elevate (Again)
import Nix.Cli.Self.Plan (Audience, SelfPlan, StoreFate)
import Nix.Cli.Self.Run (Machine)
import System.Exit (ExitCode)
#if defined(mingw32_HOST_OS)
import Data.Bifunctor (first)
import Nix.Cli.Self.Elevate (rightsFor)
import qualified Nix.Cli.Self.Windows as Windows
import qualified Nix.Cli.Self.Windows.Plan as Plan
#else
import Data.Bifunctor (bimap)
import qualified Nix.Cli.Self.Posix as Posix
import qualified Nix.Cli.Self.Posix.Plan as Plan
import System.Info (os)
#endif

-- | A machine that an uninstall looks at and changes, and the plan of what is
-- found on it, or why it is refused.
data Uninstall
  = forall found step.
    (Eq step) =>
    Uninstall !(Machine StoreFate found step) !(found -> Either Text (SelfPlan step Again))

-- | This machine, for the install of the audience and with the store's fate
-- given, and given where to say what a step passes over or leaves, or why
-- there is no uninstall on it.
uninstallOn :: Audience -> StoreFate -> (Text -> IO ()) -> IO (Either Text Uninstall)

-- | The work of the copy of the program that deletes the program an
-- uninstall ran, for a command line that asks for it, and 'Nothing' for any
-- other.
selfDeleteFinish :: [String] -> Maybe (IO ExitCode)

#if defined(mingw32_HOST_OS)

uninstallOn audience fate say = do
  rights <- rightsFor audience
  let planned = first Plan.refusedLines . Plan.uninstallPlan audience fate
  fmap (\machine -> Uninstall machine (fmap (Plan.selfPlan audience fate rights) . planned)) <$> Windows.thisMachine audience rights say

selfDeleteFinish = Windows.finishSelfDelete

#else

uninstallOn audience fate say = case Plan.systemRefusal os audience of
  Just why -> pure (Left why)
  Nothing -> do
    let planned = bimap Plan.refusedLines Plan.selfPlan . Plan.uninstallPlan fate
    fmap (`Uninstall` planned) <$> Posix.thisMachine say

selfDeleteFinish _ = Nothing

#endif
