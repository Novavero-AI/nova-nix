{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | What @daemon install@ and @daemon uninstall@ do Linux's way: the build
-- users through shadow's programs, the service through systemd, and
-- attributes by path.
module Nix.Cli.Daemon.Posix.Linux
  ( linuxPlaces,
    linuxHost,
  )
where

import Control.Monad (filterM, when)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, isJust, isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Nix.Cli.Daemon.Posix.Host (Accounts (..), Host (..), Places (..), findProgram, runProgram, succeeding, systemAccounts, systemStartup)
import Nix.Cli.Daemon.Posix.InstallPlan (Platform (..), unitText)
import Nix.Cli.Daemon.Posix.Plan (Convention (..), ServiceFile (..), Should (..), buildGroupName, buildUserId, buildUserName, buildUserNote, buildUserNumbers, linuxConvention, mountInfo)
import Nix.Cli.Exchange (posixDaemonUnit)
import Nix.Cli.Self.Posix.Files (statusAt)
import Nix.Store.Metadata (removableAttributes, removeExtendedAttributes)
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.Posix.Files as Posix

-- | This machine, where it runs Linux.
linuxPlaces :: Places
linuxPlaces =
  Places
    { placeNix = takeDirectory (unStoreDir defaultStoreDir),
      placeUnit = posixDaemonUnit,
      placeSystemd = "/run/systemd/system",
      placeStartup = systemStartup,
      placeRootUser = 0,
      placeRootGroup = 0,
      placeAccounts = systemAccounts,
      placeRoot = "/",
      placePrograms = folders,
      placeMounts = mountInfo . TE.decodeUtf8Lenient <$> BS.readFile "/proc/self/mountinfo",
      placeUserOf = fromIntegral . Posix.fileOwner,
      placeRun = runProgram folders,
      placeHost = linuxHost
    }
  where
    folders = ["/usr/sbin", "/usr/bin", "/sbin", "/bin"]

linuxHost :: Host
linuxHost =
  Host
    { hostConvention = linuxConvention,
      hostPlatform = platformOf,
      hostNeedsHelper = True,
      hostSystemNames = [],
      hostStoreVolume = False,
      hostMakeNix = \_ _ -> pure (Right []),
      hostServiceFiles = \places program ->
        ServiceFile (placeUnit places) unitMode (unitText (placeNix places) program) :| [],
      hostServicePaths = \places -> [placeUnit places],
      hostServiceJudged = const [],
      hostServiceRuns = \places -> isRight <$> ask places ["is-active", "--quiet"],
      hostServiceEnabled = \places -> do
        enabled <- isRight <$> ask places ["is-enabled", "--quiet"]
        reload <- ask places ["show", "--property=NeedDaemonReload", "--value"]
        pure (enabled && fmap T.strip reload == Right "no"),
      hostEnableService = \places -> do
        succeeding places "systemctl" ["daemon-reload"]
        succeeding places "systemctl" ["enable", takeFileName (placeUnit places)],
      hostRemoveService = removeService,
      hostStopService = \places -> succeeding places "systemctl" ["stop", takeFileName (placeUnit places)],
      hostStartService = \places -> do
        -- A unit that has failed too often is not started until that is
        -- cleared, which answers a failure where there is nothing to clear.
        _ <- ask places ["reset-failed"]
        succeeding places "systemctl" ["restart", takeFileName (placeUnit places)],
      hostLogText = \places -> "journalctl -u " <> T.pack (takeFileName (placeUnit places)),
      -- A restart starts a daemon that is stopped, and has one that runs take
      -- up the program that is there now.
      hostStartText = \_ -> pure "Start the daemon with: systemctl restart nova-nix-daemon",
      hostBuildUsers = \places -> do
        users <- for buildUserNumbers $ \number -> fmap (number,) <$> accountNamed (placeAccounts places) (userName number)
        pure (catMaybes users, []),
      hostMakeGroup = \places -> succeeding places "groupadd" ["--system", "--gid", show (conventionGroupId linuxConvention), group],
      hostRemoveGroup = \places -> succeeding places "groupdel" [group],
      hostMakeUser = \places number ->
        succeeding
          places
          "useradd"
          [ "--system",
            "--no-user-group",
            "--uid",
            show (buildUserId linuxConvention number),
            "--gid",
            group,
            "--groups",
            group,
            "--home-dir",
            "/var/empty",
            "--shell",
            "/sbin/nologin",
            "--comment",
            T.unpack (buildUserNote number),
            "--password",
            "!",
            T.unpack (userName number)
          ],
      hostJoinGroup = \places number -> succeeding places "usermod" ["--append", "--groups", group, T.unpack (userName number)],
      hostRemoveUser = \places number -> succeeding places "userdel" [T.unpack (userName number)],
      hostHasAttributes = \should _ path ->
        if shouldStrip should then not . null <$> (path >>= removableAttributes) else pure False,
      hostStripAttributes = \should _ path -> when (shouldStrip should) $ path >>= removeExtendedAttributes,
      -- The mask of a POSIX ACL shows in the group's bits of the mode.
      hostAclAllows = \_ -> pure False,
      -- What keeps root from changing a node is not a flag its owner sets.
      hostClearFlags = \_ -> pure ()
    }
  where
    group = T.unpack buildGroupName
    userName = buildUserName linuxConvention
    unitMode = 0o644
    ask places arguments = placeRun places "systemctl" (arguments <> [takeFileName (placeUnit places)])

platformOf :: Places -> Bool -> IO Platform
platformOf places hasNix = do
  let at path = placeRoot places </> path
      textOf path =
        statusAt path >>= \case
          Just _ -> BS.readFile path
          Nothing -> pure BS.empty
  nixos <- isJust <$> statusAt (at "etc/NIXOS")
  kernel <- textOf (at "proc/sys/kernel/osrelease")
  enforcing <- textOf (at "sys/fs/selinux/enforce")
  missing <- filterM (fmap isNothing . findProgram (placePrograms places)) ["useradd", "groupadd"]
  -- A system whose root or /etc is read-only cannot take an install, whatever
  -- its name is.
  unwritable <-
    filterM
      (\path -> not <$> Posix.fileAccess path False True False)
      (at "etc" : [placeRoot places | not hasNix])
  pure
    Platform
      { platformNixOS = nixos,
        platformWsl = "microsoft" `BS.isInfixOf` BS.map lower kernel,
        platformSelinux = BS.take 1 enforcing == "1",
        platformMissing = map T.pack missing,
        platformUnwritable = unwritable
      }
  where
    lower byte = if byte >= 65 && byte <= 90 then byte + 32 else byte

-- | Stop the daemon and take its unit away.  Stopping waits until every
-- process of the service has ended, its builds among them.
removeService :: Places -> IO ()
removeService places = do
  let unit = placeUnit places
      name = takeFileName unit
  there <- isJust <$> statusAt unit
  succeeding places "systemctl" (if there then ["disable", "--now", name] else ["stop", name])
  -- systemd lists a failed unit until it is cleared, the file gone or not.
  failed <- isRight <$> placeRun places "systemctl" ["is-failed", "--quiet", name]
  when failed $ succeeding places "systemctl" ["reset-failed", name]
  for_ [unit | there] Posix.removeLink
  succeeding places "systemctl" ["daemon-reload"]
