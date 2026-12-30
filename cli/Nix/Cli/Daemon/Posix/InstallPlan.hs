{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix daemon install@ does on Linux and macOS, given what it
-- found: the reasons to refuse, the steps still to be done, and the files of
-- the service.
module Nix.Cli.Daemon.Posix.InstallPlan
  ( InstallFound (..),
    Platform (..),
    installPlan,
    stepsAfterMaking,
    unitText,
    darwinPlist,
    darwinScript,
  )
where

import Data.Bits ((.&.))
import Data.Char (isControl, isSpace)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Cli.Daemon.Posix.Plan (Convention (..), Found (..), Group (..), NixDir (..), Owner (..), Record (..), Refusal (..), ServiceFile (..), Step (..), Survey (..), buildGroupName, buildUserId, buildUserName, buildUserNumbers, covers, isOurAccount, poolDirIn, recordIn, socketDirIn, stateDirIn, storeIn, varDirIn)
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
    -- | The sandbox helper beside the program, where every build runs through
    -- it and it is missing.
    installNoHelper :: !(Maybe FilePath),
    -- | Each file of the service as it is to be, with the mode and text of
    -- what is there, and the one that its manager reads at the end.
    installService :: ![(ServiceFile, Maybe (Word32, Text))],
    -- | Whether the service's manager has it as its files are and starts it
    -- at boot.
    installServiceEnabled :: !Bool,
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
    convention = foundConvention seen
    userName = buildUserName convention
    gid = conventionGroupId convention
    ours = [number | (number, account) <- foundUsers seen, isOurAccount convention number account]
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
             null ours,
             null (foundUnfinished seen)
           ]
        <> [ForeignUser (userName number) | (number, account) <- foundUsers seen, not (isOurAccount convention number account)]
        <> [UserIdTaken (buildUserId convention number) (userName number) name | (number, name) <- installUserIdHolders found, number `notElem` named]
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
        || folder == store && group == gid
    buildNames = map userName buildUserNumbers
    groupFaults = case foundGroup seen of
      Just group
        | groupId group /= gid -> ["its id is " <> decimal (groupId group) <> ", not " <> decimal gid]
        | otherwise -> ["it holds " <> member | member <- groupMembers group, member `notElem` buildNames]
      Nothing -> ["its id " <> decimal gid <> " belongs to " <> holder | Just holder <- [installGroupIdHolder found]]
    decimal = T.pack . show
    takes = surveyToGive (foundSurvey seen)
    -- The record says the install is being made before anything is taken,
    -- and that it is made once it is.
    marks = foundRecord seen /= RecordedInstalled || takes
    shared = lookup store (installFolders found) == Just (NixDir rootUser gid 0o1775)
    listed = maybe [] groupListed (foundGroup seen)
    unwritten = [file | (file, there) <- installService found, there /= Just (serviceFileMode file, serviceFileText file)]
    accounts =
      [MakeGroup | isNothing (foundGroup seen)]
        <> each MakeUsers [new | new <- buildUserNumbers, new `notElem` named]
        <> each JoinGroup [old | old <- ours, userName old `notElem` listed]
    taking =
      [MarkConverting (recordIn nix) | marks, foundRecord seen /= RecordedConverting]
        <> [TakeNix nix owner | takes, Just owner <- [foundOwner seen]]
    steps =
      [MakeNixDir nix | isNothing (foundNix seen)]
        <> (if conventionAccountsFirst convention then accounts <> taking else taking <> accounts)
        <> [ShareStore store | not shared]
        <> [ MakeDaemonDir folder
           | folder <- [varDirIn nix, stateDirIn nix, socketDirIn nix, poolDirIn nix],
             lookup folder (installFolders found) /= Just (NixDir rootUser (installRootGroup found) 0o755)
           ]
        <> map WriteUnit unwritten
        <> [EnableUnit | not (null unwritten) || not (installServiceEnabled found)]
        <> [MarkInstalled (recordIn nix) | marks]
    each step = foldMap (pure . step) . nonEmpty
    -- What systemd reads as something else in a unit, or not at all.
    unnameable c = isSpace c || isControl c || c `elem` ("\"'\\%$" :: String)

-- | The daemon's steps still to be done once the steps given have made the
-- folder of the store, which none of them then makes again.
stepsAfterMaking :: [making] -> [Step] -> [Step]
stepsAfterMaking making steps
  | null making = steps
  | otherwise = [step | step <- steps, not (makesNix step)]
  where
    makesNix = \case
      MakeNixDir _ -> True
      _ -> False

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

-- | The script the daemon's job runs on macOS, under a name of nova-nix's,
-- which is what macOS lists among the login items, given the program, whose
-- path holds no quote.  It waits for the volume the program is on.
darwinScript :: FilePath -> Text
darwinScript program =
  T.unlines
    [ "#!/bin/sh",
      "# Runs the nova-nix daemon.",
      "/bin/wait4path " <> quoted <> " && exec " <> quoted <> " daemon"
    ]
  where
    quoted = "'" <> T.pack program <> "'"

-- | The property list of the daemon's job on macOS, given its label, the
-- script and the file it logs to, none of which holds anything XML would
-- read.
darwinPlist :: Text -> FilePath -> FilePath -> Text
darwinPlist label script logFile =
  T.unlines
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
      "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">",
      "<plist version=\"1.0\">",
      "<dict>",
      "  <key>Label</key>",
      "  <string>" <> label <> "</string>",
      "  <key>RunAtLoad</key>",
      "  <true/>",
      "  <key>KeepAlive</key>",
      "  <true/>",
      "  <key>ProgramArguments</key>",
      "  <array>",
      "    <string>" <> T.pack script <> "</string>",
      "  </array>",
      "  <key>StandardErrorPath</key>",
      "  <string>" <> T.pack logFile <> "</string>",
      "  <key>SoftResourceLimits</key>",
      "  <dict>",
      "    <key>NumberOfFiles</key>",
      "    <integer>1048576</integer>",
      "  </dict>",
      "</dict>",
      "</plist>"
    ]
