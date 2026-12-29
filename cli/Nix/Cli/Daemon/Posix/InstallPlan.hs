-- | What @nova-nix daemon install@ does on Linux, given what it found: the
-- reasons to refuse, the steps still to be done, and the service's unit.
module Nix.Cli.Daemon.Posix.InstallPlan
  ( InstallFound (..),
    Platform (..),
    installPlan,
    unitText,
  )
where

import Data.Bits ((.&.))
import Data.Char (isControl, isSpace)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Cli.Daemon.Posix.Plan
import System.FilePath.Posix (takeDirectory, takeFileName)

-- | What the machine is, as far as it decides whether it can have a daemon.
data Platform = Platform
  { platformNixOS, platformWsl, platformSelinux :: !Bool,
    -- | The programs that make accounts that it does not have.
    platformMissing :: ![Text],
    platformUnwritable :: ![FilePath]
  }
  deriving (Eq, Show)

-- | What a look finds for an install.
data InstallFound = InstallFound
  { -- | What an uninstall looks at too.  Its owner is whose store may be
    -- taken, root where none is named, and its survey is of the take, which a
    -- finished install has none of.
    installSeen :: !Found,
    installPlatform :: !Platform,
    -- | The names in the folder of the store.
    installNixNames :: ![FilePath],
    -- | The folder of the store, the store and the daemon's folders, those
    -- that are there, with whose they are.
    installFolders :: ![(FilePath, NixDir)],
    -- | The group that has the build users' group id, where it is another.
    installGroupIdHolder :: !(Maybe Text),
    -- | The owner's primary group, where it is theirs alone, through which
    -- only they write.
    installPrivateGroup :: !(Maybe Word32),
    -- | The accounts that have a build user's id under another name.
    installUserIdHolders :: ![(Word32, Text)],
    -- | @build-users-group@ as the system's configuration sets it.
    installConfigGroup :: !(Either Text (Maybe Text)),
    -- | The files of the configuration that accounts other than root can
    -- change, each with what lets them.
    installConfigOpen :: ![(FilePath, NonEmpty FilePath)],
    -- | The program the daemon is to run.
    installProgram :: !FilePath,
    -- | What lets an account other than root change that program or what it
    -- runs.
    installProgramOpen :: ![FilePath],
    -- | The sandbox helper beside the program, where it is missing.
    installNoHelper :: !(Maybe FilePath),
    installUnitPath :: !FilePath,
    installUnit :: !(Maybe Text),
    -- | Whether systemd has the unit as it is and starts it at boot.
    installSystemdHasUnit :: !Bool,
    installRootGroup :: !Word32
  }
  deriving (Eq, Show)

-- | The steps an install still has to do, or every reason there is to refuse
-- it.
installPlan :: InstallFound -> Either (NonEmpty Refusal) [Step]
installPlan found = maybe (Right steps) Left (nonEmpty refusals)
  where
    seen = installSeen found
    platform = installPlatform found
    nix = foundNixPath seen
    store = storeIn nix
    rootUser = foundRootUser seen
    ours = [number | (number, account) <- foundUsers seen, isOurAccount number account]
    named = map fst (foundUsers seen)
    refusals =
      [NixOSMachine | platformNixOS platform]
        <> [SystemdOff (platformWsl platform) | not (foundSystemd seen)]
        <> [SelinuxEnforcing | platformSelinux platform]
        <> map NoProgram (platformMissing platform)
        <> map CannotWrite (platformUnwritable platform)
        <> map NotAFolder (foundLinks seen)
        <> [UpstreamStore database | Just database <- [foundUpstream seen]]
        <> [ NixOfAnother nix
           | Just dir <- [foundNix seen],
             nixUser dir /= rootUser,
             Just (nixUser dir) /= fmap ownerUser (foundOwner seen)
           ]
        <> [NoSuchOwner (foundOwnerId seen) | isNothing (foundOwner seen)]
        <> surveyRefusals (foundSurvey seen)
        <> map Mounted (foundMounts seen)
        <> [OthersWrite folder | (folder, dir) <- installFolders found, writableByOthers folder dir]
        <> [ AnotherTool nix
           | Just dir <- [foundNix seen],
             nixUser dir == rootUser,
             -- Root's own, where root is whose store it is.
             foundOwnerId seen /= rootUser,
             -- Neither a volume's own folder nor a record that a run cut
             -- short did not finish is anyone's.
             any (`notElem` ["lost+found", takeFileName (recordIn nix) <> ".new"]) (installNixNames found),
             foundRecord seen == NoRecord,
             not (foundService seen),
             null ours
           ]
        <> [ForeignUser (buildUserName number) | (number, account) <- foundUsers seen, not (isOurAccount number account)]
        <> [UserIdTaken number name | (number, name) <- installUserIdHolders found, number `notElem` named]
        <> map ForeignGroup groupFaults
        <> [ConfigGroup group | Right (Just group) <- [installConfigGroup found], group /= buildGroupName]
        <> [ConfigUnread why | Left why <- [installConfigGroup found]]
        <> [ConfigOpen file through | (file, through) <- installConfigOpen found]
        <> [NoHelper helper | Just helper <- [installNoHelper found]]
        <> [ProgramInStore (installProgram found) | store `covers` installProgram found]
        <> [ProgramName (installProgram found) | T.any unnameable (T.pack (installProgram found))]
        <> map ProgramOpen (foldMap pure (nonEmpty (installProgramOpen found)))
    writableByOthers folder dir =
      nixMode dir .&. 0o002 /= 0 || nixMode dir .&. 0o020 /= 0 && not (trusted folder (nixGroup dir))
    -- The build users write in the store through its group.  A take that is
    -- still to come closes what the owner's own group or root's can write, as
    -- one cut short between an owner and a mode leaves it.
    trusted folder group =
      takes && (Just group == installPrivateGroup found || group == installRootGroup found)
        || folder == store && group == buildGroupId
    buildNames = map buildUserName buildUserNumbers
    groupFaults = case foundGroup seen of
      Just group
        | groupId group /= buildGroupId -> ["its id is " <> decimal (groupId group) <> ", not " <> decimal buildGroupId]
        | otherwise -> ["it holds " <> member | member <- groupMembers group, member `notElem` buildNames]
      Nothing -> ["its id " <> decimal buildGroupId <> " belongs to " <> holder | Just holder <- [installGroupIdHolder found]]
    decimal = T.pack . show
    takes = surveyToGive (foundSurvey seen)
    -- The record says the install is being made before anything is taken,
    -- and that it is made once it is.
    marks = foundRecord seen /= RecordedInstalled || takes
    shared = lookup store (installFolders found) == Just (NixDir rootUser buildGroupId 0o1775)
    listed = maybe [] groupListed (foundGroup seen)
    unit = unitText nix (installProgram found)
    writesUnit = installUnit found /= Just unit
    steps =
      [MakeNixDir nix | isNothing (foundNix seen)]
        <> [MarkConverting (recordIn nix) | marks, foundRecord seen /= RecordedConverting]
        <> [TakeNix nix owner | takes, Just owner <- [foundOwner seen]]
        <> [MakeGroup | isNothing (foundGroup seen)]
        <> each MakeUsers [new | new <- buildUserNumbers, new `notElem` named]
        <> each JoinGroup [old | old <- ours, buildUserName old `notElem` listed]
        <> [ShareStore store | not shared]
        <> [ MakeDaemonDir folder
           | folder <- [varDirIn nix, stateDirIn nix, socketDirIn nix, poolDirIn nix],
             lookup folder (installFolders found) /= Just (NixDir rootUser (installRootGroup found) 0o755)
           ]
        <> [WriteUnit (installUnitPath found) unit | writesUnit]
        <> [EnableUnit | writesUnit || not (installSystemdHasUnit found)]
        <> [MarkInstalled (recordIn nix) | marks]
    each step = foldMap (pure . step) . nonEmpty
    -- What systemd reads as something else in a unit, or not at all.
    unnameable c = isSpace c || isControl c || c `elem` ("\"'\\%$" :: String)

-- | The unit of the daemon's service, which runs the program given.  A
-- program with a path systemd would read otherwise is refused before this.
unitText :: FilePath -> FilePath -> Text
unitText nix program =
  T.unlines
    [ "[Unit]",
      "Description=nova-nix daemon",
      "RequiresMountsFor=" <> T.unwords (map T.pack [storeIn nix, stateDirIn nix, takeDirectory program]),
      "StartLimitIntervalSec=60",
      "StartLimitBurst=5",
      "",
      "[Service]",
      -- A start ends once the daemon says that it listens, so that a client
      -- after it finds the daemon.
      "Type=notify",
      "ExecStart=" <> T.pack program <> " daemon",
      "Restart=on-failure",
      "RestartSec=5",
      "LimitNOFILE=1048576",
      "TasksMax=1048576",
      "OOMPolicy=continue",
      "",
      "[Install]",
      "WantedBy=multi-user.target"
    ]
