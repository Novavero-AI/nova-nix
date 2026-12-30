{-# LANGUAGE LambdaCase #-}

-- | What @daemon install@ and @daemon uninstall@ ask a POSIX system
-- ("Nix.Cli.Daemon.Posix"): where the parts of an install are, and what
-- Linux ("Nix.Cli.Daemon.Posix.Linux") and macOS
-- ("Nix.Cli.Daemon.Posix.Darwin") each do their own way.
module Nix.Cli.Daemon.Posix.Host
  ( Places (..),
    Accounts (..),
    Host (..),
    systemAccounts,
    systemStartup,
    runProgram,
    findProgram,
    succeeding,
  )
where

import Control.Exception (try)
import Control.Monad (filterM)
import Data.List (intercalate, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Cli.Daemon.Posix.InstallPlan (Platform)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Convention, Group (..), Owner (..), ServiceFile, Should)
import Nix.Cli.Self.Plan (EncryptAsked)
import Nix.Cli.Self.Posix.Install (privateGroup)
import Nix.Process (readCreateProcessWithExitCode)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.Files as Posix
import System.Posix.Types (Fd)
import qualified System.Posix.User as User
import qualified System.Process as Process

-- | The user database, as both commands read it.  Each answers 'Nothing'
-- where there is no such entry.
data Accounts = Accounts
  { accountNamed :: !(Text -> IO (Maybe Account)),
    nameOfId :: !(Word32 -> IO (Maybe Text)),
    ownerOfId :: !(Word32 -> IO (Maybe Owner)),
    groupNamed :: !(Text -> IO (Maybe Group)),
    groupNameOfId :: !(Word32 -> IO (Maybe Text)),
    -- | The owner's primary group, where it is theirs alone.
    privateGroupOf :: !(Owner -> IO (Maybe Word32))
  }

-- | Where the parts of an install for every user are.
data Places = Places
  { -- | The folder that holds the store.
    placeNix :: !FilePath,
    -- | The file that makes the daemon a service.
    placeUnit :: !FilePath,
    -- | What is there where the service's manager runs the machine.
    placeSystemd :: !FilePath,
    -- | The startup files of the system that an install adds its @PATH@
    -- lines to.
    placeStartup :: ![FilePath],
    placeRootUser, placeRootGroup :: !Word32,
    placeAccounts :: !Accounts,
    -- | The folder of the system's own files, @\/@.
    placeRoot :: !FilePath,
    -- | The folders the system's programs are in.
    placePrograms :: ![FilePath],
    -- | The mount points, each with its file system, which is @fuse@ or
    -- begins with @fuse.@ for one an account other than root can make.
    placeMounts :: !(IO [(FilePath, Text)]),
    -- | The id of the user a node of the store belongs to.
    placeUserOf :: !(Posix.FileStatus -> Word32),
    -- | Run a program of the system's, by its name, and answer what it wrote,
    -- or why it failed with what it said.
    placeRun :: !(FilePath -> [String] -> IO (Either Text Text)),
    placeHost :: !Host
  }

-- | What Linux and macOS each do their own way.
data Host = Host
  { hostConvention :: !Convention,
    hostPlatform :: !(Places -> Bool -> IO Platform),
    -- | Whether every build runs through the sandbox helper.
    hostNeedsHelper :: !Bool,
    -- | The folders the system keeps in a volume, which are no part of a
    -- store.
    hostSystemNames :: ![FilePath],
    -- | Whether the folder of the store is a volume of its own, which may not
    -- be mounted.
    hostStoreVolume :: !Bool,
    -- | How the folder of the store comes to be, for the user with this id,
    -- where it has not: each step with what it is and how it is done, or why
    -- none is.
    hostMakeNix :: !(EncryptAsked -> Word32 -> IO (Either Text [(Text, IO (Either Text ()))])),
    -- | The files of a service that runs the program given, with the one that
    -- its manager reads at the end.
    hostServiceFiles :: !(Places -> FilePath -> NonEmpty ServiceFile),
    -- | What a service leaves, in the order it is removed in.
    hostServicePaths :: !(Places -> [FilePath]),
    -- | What of the service root runs or is run by, which no other account may
    -- be able to change.
    hostServiceJudged :: !(Places -> [FilePath]),
    hostServiceRuns :: !(Places -> IO Bool),
    -- | Of a service whose file is there: whether its manager has it as the
    -- file is and starts it with the machine.
    hostServiceEnabled :: !(Places -> IO Bool),
    hostEnableService, hostRemoveService :: !(Places -> IO ()),
    -- | Stop the daemon of a service that is there, and start it, anew where it
    -- runs.
    hostStopService, hostStartService :: !(Places -> IO ()),
    -- | Where the daemon says why it did not start.
    hostLogText :: !(Places -> Text),
    -- | What an install says of starting the daemon.
    hostStartText :: !(Places -> IO Text),
    -- | The build users there are, and the numbers of those left unfinished.
    hostBuildUsers :: !(Places -> IO ([(Word32, Account)], [Word32])),
    hostMakeGroup, hostRemoveGroup :: !(Places -> IO ()),
    -- | Make the build user with this number, in the group; list one that is
    -- there in it; and remove one.
    hostMakeUser, hostJoinGroup, hostRemoveUser :: !(Places -> Word32 -> IO ()),
    -- | Whether a node the walk holds has attributes a change of it removes,
    -- given its descriptor and a path that names it.
    hostHasAttributes :: !(Should -> Fd -> IO FilePath -> IO Bool),
    hostStripAttributes :: !(Should -> Fd -> IO FilePath -> IO ()),
    -- | Whether an access control list of the node at a path, a link as
    -- itself, allows something that its owner and mode do not tell.
    hostAclAllows :: !(FilePath -> IO Bool),
    -- | Clear the flags that keep a node held open from being changed.
    hostClearFlags :: !(Fd -> IO ())
  }

-- | The startup files of the system that an install adds its @PATH@ lines to.
systemStartup :: [FilePath]
systemStartup =
  [ "/etc/profile.d/nova-nix.sh",
    "/etc/bash.bashrc",
    "/etc/bash.bashrc.local",
    "/etc/bashrc",
    "/etc/zsh/zshrc",
    "/etc/zshrc",
    "/etc/fish/conf.d/nova-nix.fish",
    "/usr/local/etc/fish/conf.d/nova-nix.fish"
  ]

-- | Run a program from the system's own folders, with an environment that
-- holds nothing of the caller's.  What it says is shown only where it fails:
-- some warn about what an install does on purpose.
runProgram :: [FilePath] -> FilePath -> [String] -> IO (Either Text Text)
runProgram folders name arguments = do
  found <- findProgram folders name
  case found of
    Nothing -> pure (Left (T.pack name <> " is not on this system"))
    Just program -> do
      (exit, out, err) <- readCreateProcessWithExitCode (Process.proc program arguments) {Process.env = Just environment} ""
      pure $ case exit of
        ExitSuccess -> Right (T.pack out)
        ExitFailure status -> Left (said status (T.strip (T.pack (err <> out))))
  where
    environment = [("PATH", intercalate ":" folders), ("LC_ALL", "C")]
    said status text
      | T.null text = "it exited " <> T.pack (show status)
      | otherwise = text

findProgram :: [FilePath] -> FilePath -> IO (Maybe FilePath)
findProgram folders name = listToMaybe <$> filterM Dir.doesFileExist (map (</> name) folders)

-- | Run a program that has to succeed.
succeeding :: Places -> FilePath -> [String] -> IO ()
succeeding places name arguments =
  placeRun places name arguments >>= either failed (const (pure ()))
  where
    failed why = ioError (userError (unwords (name : arguments) <> " failed: " <> T.unpack why))

systemAccounts :: Accounts
systemAccounts =
  Accounts
    { accountNamed = \name ->
        fmap account <$> entry (User.getUserEntryForName (T.unpack name)),
      nameOfId = \user -> fmap (T.pack . User.userName) <$> entry (User.getUserEntryForID (fromIntegral user)),
      ownerOfId = \user ->
        fmap (Owner user . fromIntegral . User.userGroupID) <$> entry (User.getUserEntryForID (fromIntegral user)),
      groupNamed = \name ->
        entry (User.getGroupEntryForName (T.unpack name)) >>= traverse group,
      groupNameOfId = \number -> fmap (T.pack . User.groupName) <$> entry (User.getGroupEntryForID (fromIntegral number)),
      privateGroupOf = \owner ->
        fmap fromIntegral <$> privateGroup (fromIntegral (ownerUser owner)) (fromIntegral (ownerGroup owner))
    }
  where
    -- A database that cannot be read is a failure, and not an absence.
    entry look =
      try look >>= \case
        Right found -> pure (Just found)
        Left failure
          | isDoesNotExistError failure -> pure Nothing
          | otherwise -> ioError failure
    account found =
      Account
        (fromIntegral (User.userID found))
        (fromIntegral (User.userGroupID found))
        (T.pack (User.userGecos found))
    group found = do
      users <- User.getAllUserEntries
      let primary = [User.userName user | user <- users, User.userGroupID user == User.groupID found]
      pure
        ( Group
            (fromIntegral (User.groupID found))
            (map T.pack (nub (User.groupMembers found <> primary)))
            (map T.pack (User.groupMembers found))
        )
