{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall@ runs on: a Windows machine
-- (@Nix.Cli.Self.Windows@) or a POSIX one (@Nix.Cli.Self.Posix@), of which
-- Linux and macOS are served.
module Nix.Cli.Self.Uninstall
  ( uninstallOn,
    rootPartOn,
    handedToRoot,
    removingCopy,
    selfDeleteFinish,
  )
where

import Data.Text (Text)
import Data.Word (Word32)
import Nix.Cli.Self.Elevate (Again)
import Nix.Profile.Generation (Changes)
import System.Exit (ExitCode)
#if defined(mingw32_HOST_OS)
import Data.Bifunctor (first)
import Nix.Cli.Self.Elevate (rightsFor)
import Nix.Cli.Self.Plan (Audience, Prepared (..), StoreFate)
import qualified Nix.Cli.Self.Windows as Windows
import qualified Nix.Cli.Self.Windows.Plan as Plan
#else
import Data.Bifunctor (bimap)
import Data.Maybe (isJust)
import Nix.Cli.Self.Plan (Asked (..), Audience (..), Prepared (..), StoreFate (..), systemRefusal)
import qualified Nix.Cli.Self.Posix as Posix
import qualified Nix.Cli.Self.Posix.Daemon as Daemon
import qualified Nix.Cli.Self.Posix.Plan as Plan
import System.Environment (lookupEnv)
import System.Info (os)
import System.Posix.User (getEffectiveUserID)
#endif

-- | This machine, for the install of the audience and with the store's fate
-- given, and given where to say what a step passes over or leaves, or why
-- there is no uninstall on it.
uninstallOn :: Audience -> StoreFate -> (Text -> IO ()) -> IO (Either Text (Prepared Again))

-- | Root's part of an uninstall of the install for every user, for the store
-- of the user with this id, which a run of the user's starts, or why this
-- process does not do it.
rootPartOn :: StoreFate -> Word32 -> (Text -> IO ()) -> IO (Either Text (Prepared Again))

-- | Where the command is for the install of every user on a POSIX system
-- and the process is not root's: have a process of root's do it, and answer
-- how that went.
handedToRoot :: Audience -> StoreFate -> Changes -> (Text -> IO ()) -> IO (Maybe (Either Text ()))

-- | Run a command that may be that of a copy of the program, which removes
-- its folder.
removingCopy :: IO a -> IO a

-- | The work of the copy of the program that deletes the program an
-- uninstall ran, for a command line that asks for it, and 'Nothing' for any
-- other.
selfDeleteFinish :: [String] -> Maybe (IO ExitCode)

#if defined(mingw32_HOST_OS)

rootPartOn _ _ _ = pure (Left "--owner is for Linux and macOS")

handedToRoot _ _ _ _ = pure Nothing

removingCopy = id

uninstallOn audience fate say = do
  rights <- rightsFor audience
  let planned = first Plan.refusedLines . Plan.uninstallPlan audience fate
  fmap (\machine -> Prepared machine fate (fmap (Plan.selfPlan audience fate rights) . planned)) <$> Windows.thisMachine audience rights say

selfDeleteFinish = Windows.finishSelfDelete

#else

uninstallOn audience fate say = case systemRefusal os (ToUninstall audience) of
  Just why -> pure (Left why)
  Nothing -> case audience of
    EveryUser -> do
      sudoUser <- lookupEnv "SUDO_UID"
      -- Root's own run, since 'handedToRoot' takes any other.
      if maybe False (/= "0") sudoUser
        then pure (Left "under sudo, run this without sudo, which it asks for itself; or name whose store it is with --owner UID")
        else
          Posix.thisPlaces say >>= \case
            Left why -> pure (Left why)
            Right own -> do
              -- Root's own state is below its home folder, and is no one else's.
              ours <- Posix.ownHome (Posix.placeCommon own)
              pure $
                if fate == RemoveStore && not ours
                  then Left (Plan.refusalText (Plan.HomeOfAnother (Posix.placeHome (Posix.placeCommon own))))
                  else Right (Daemon.rootPart fate 0 (Just (Posix.userState say own)) say)
    OneUser -> do
      let planned = bimap Plan.refusedLines Plan.selfPlan . Plan.uninstallPlan fate
      fmap (\machine -> Prepared machine fate planned) <$> Posix.thisMachine say

rootPartOn fate owner say = case systemRefusal os (ToUninstall EveryUser) of
  Just why -> pure (Left why)
  Nothing -> do
    user <- getEffectiveUserID
    pure $
      if user /= 0
        then Left "--owner is for root: leave it out, and root is asked for where it is needed"
        else Right (Daemon.rootPart fate owner Nothing say)

handedToRoot audience fate changes say
  | audience == OneUser || isJust (systemRefusal os (ToUninstall audience)) = pure Nothing
  | otherwise = do
      user <- getEffectiveUserID
      if user == 0 then pure Nothing else Just <$> Daemon.userPart fate changes say

removingCopy = Daemon.removingCopy

selfDeleteFinish _ = Nothing

#endif
