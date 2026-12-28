{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | What @nova-nix self install@ does on Windows, for one user or for every
-- user, given what it found: the steps, the reasons to refuse, and the words
-- for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Windows.Install" does).
--
-- The steps only go forward, so a run that fails or is cut short leaves what
-- it did: the install's folder with a release in it, a store root, or an
-- entry in Installed apps or in the Path.  Each harms nothing, and the next
-- run looks again and does what is left.  Where a step has a stopped service
-- of an install for every user to start, the entry in Installed apps is gone
-- until it is done, which is how the next run knows of it.  The exchange of a
-- release takes its own renames back ("Nix.Cli.Exchange"), but a run killed
-- inside it leaves the folder @next@, and may leave parts of two releases or
-- no program, until the @self install@ of a release unpacked elsewhere puts a
-- whole one there.
module Nix.Cli.Self.Windows.InstallPlan
  ( -- * What is asked
    Scope (..),

    -- * What was found
    Found (..),
    Keeper (..),
    DaemonFound (..),
    ServiceFound (..),
    RootFound (..),
    InstallFolder (..),
    ProgramFound (..),
    Listing (..),

    -- * The plan
    Step (..),
    Served (..),
    Plan,
    planSteps,
    Refusal (..),
    installPlan,

    -- * The entry in Installed apps
    appEntry,

    -- * The words
    describeStep,
    refusalText,
    ownStoreText,
    absentRootText,
    nothingLines,
    questionLines,
    finishedLines,
    planNotes,

    -- * What the machine lacks
    Links (..),
    isOn,
    hostWarningTexts,
    symlinkWarning,
    daemonSymlinkWarning,
    longPathWarning,
  )
where

import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version, showVersion)
import Data.Word (Word32)
import Nix.Cli.Exchange (InstallState (..), toStartIt)
import Nix.Cli.Release (releaseName)
import Nix.Cli.Self.Plan (EveryUser (..))
import Nix.Cli.Self.Windows.Plan (Audience (..), Place (..), binPathEntry, profilePathEntry)
import Nix.Daemon.Service (serviceName)
import Nix.Pc.Registry (RegistryValue, dwordValue, textValue)
import Nix.Store.Access (OwnStorePart (..), OwnStoreRefusal (..))
import qualified System.FilePath.Windows as Windows

-- ---------------------------------------------------------------------------
-- What is asked
-- ---------------------------------------------------------------------------

-- | How much is installed.
data Scope
  = -- | The store's root alone, of one user.
    StoreOnly
  | -- | The release the program is part of, with its store, for this audience.
    WholeInstall !Audience
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | What is at the root of the store, the directory that holds the store's.
data RootFound
  = NoRoot
  | -- | It is not this user's to keep a store in, and why.
    RootRefused !OwnStoreRefusal
  | -- | It is this user's, and has the access list of their store.
    RootProtected
  | -- | It is this user's with another access list, and the root of the
    -- volume mounted there, if one is.
    RootOpen !(Maybe FilePath)
  deriving (Eq, Show)

-- | The install's folder, and what is there and elsewhere of an install.
data InstallFolder = InstallFolder
  { installRoot :: !FilePath,
    installPlace :: !Place,
    installProgram :: !ProgramFound,
    -- | The release of the program that runs.
    installVersion :: !Version,
    installListing :: !Listing,
    -- | The entries of the installer's that the user's Path lacks, in the
    -- order they go in it, or nothing where the Path is no text.
    installPathLacks :: !(Maybe [Text]),
    -- | Another folder with an install that the entry in Installed apps
    -- names.
    installElsewhere :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | What the program that runs is to the install.
data ProgramFound
  = -- | It is the installed program.  The install is 'CutShort' where files
    -- of the release may be missing in it.
    InstalledProgram !InstallState
  | -- | It is the program of the release unpacked in this folder, which lacks
    -- these.
    ReleaseProgram !FilePath ![FilePath]
  | -- | It is at this path, and is neither.
    LooseProgram !FilePath
  deriving (Eq, Show)

-- | What there is of the service of an install for every user.
data ServiceFound
  = NoService
  | -- | A service of the name that is not this install's, and why.
    ServiceOfAnother !Text
  | StoppedService
  | -- | It runs, and is the release it says, where it says one.
    RunningService !(Maybe Version)
  deriving (Eq, Show)

-- | What there is of an install for every user besides what an install for
-- one user has.
data DaemonFound = DaemonFound
  { daemonService :: !ServiceFound,
    -- | 'CutShort' where a release arrived in part, or where no entry in
    -- Installed apps names the folder, as after a first install that stopped.
    daemonRun :: !InstallState,
    -- | Whether Windows' long path setting is on.
    daemonLongPaths :: !Bool,
    -- | Whether this account has an install for one user.
    daemonOneUser :: !Bool
  }
  deriving (Eq, Show)

-- | Who keeps the store, and what was found that goes with that.
data Keeper
  = -- | The user, in an install for one user or with the store alone: whether
    -- there is an install for every user, and what is at the store's root.
    KeptByUser !EveryUser !RootFound
  | -- | The service, in an install for every user.
    KeptByService !DaemonFound
  deriving (Eq, Show)

-- | Whether the entry in Installed apps is the one an install writes, with no
-- uninstaller of the install script's left beside it.
data Listing = ListedRight | ListedOtherwise
  deriving (Eq, Show)

-- | What a look at the machine found.
data Found = Found
  { -- | The store directory.
    foundStoreDir :: !FilePath,
    foundKeeper :: !Keeper,
    -- | The install, where more than the store is asked for.
    foundInstall :: !(Maybe InstallFolder)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | One thing the install does.  Each can be done again after it was cut
-- short.
data Step
  = -- | Make the root of the store directory.
    MakeStoreRoot !FilePath
  | -- | Write the root's access list, and that of the root of the volume
    -- mounted there.
    ProtectStoreRoot !FilePath !(Maybe FilePath)
  | -- | Put the release of this version, from the first folder, in the
    -- install's folder, given how it meets the service there.
    PlaceRelease !Version !FilePath !FilePath !Served
  | -- | Turn Windows' long path setting on.
    TurnOnLongPaths
  | -- | Have the program of this version in the install's folder set the
    -- service up for the store, start it, and check that it is that release.
    -- The entry in Installed apps goes first, for 'ListApp' to write after.
    SetUpService !Version !FilePath !FilePath
  | -- | Write the entry in Installed apps of the install in a folder, and then
    -- remove the install script's uninstaller from it.
    ListApp !Version !FilePath
  | -- | Put these entries in the Path: first in the user's, and last in the
    -- machine's, behind Windows' own folders.
    AddToPath !(NonEmpty Text)
  deriving (Eq, Show)

-- | The service a release is put over.
data Served
  = Unserved
  | -- | It runs, so it is stopped for the exchange and started again.
    ServedRunning
  | -- | It is stopped, and the exchange does not start it.
    ServedStopped
  | -- | It is stopped by a run that did not finish, and a step after the
    -- exchange starts it.  The entry in Installed apps goes with the exchange.
    ServedUnfinished
  deriving (Eq, Show)

-- | The steps of an install that passed every check, and what else there is
-- to say.  Only 'installPlan' makes one.
data Plan = Plan
  { plannedStoreDir :: !FilePath,
    plannedSteps :: ![Step],
    -- | Who is installed for and the release, where more than the store is
    -- installed.
    plannedInstall :: !(Maybe (Audience, Version)),
    plannedNotes :: ![Text]
  }
  deriving (Eq, Show)

-- | The steps, in the order they are done.  There are none where all is as it
-- should be.
planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | What the install leaves as it is.
planNotes :: Plan -> [Text]
planNotes = plannedNotes

-- | A reason the install changes nothing.
data Refusal
  = InstalledForEveryUser
  | -- | This account has an install for one user, where one for every user is
    -- asked for.
    InstalledForThisUser
  | -- | The service is another install's, and why.
    ServiceStays !Text
  | -- | The store is not this user's to keep, and why.
    StoreUntrusted !Text
  | -- | The install's place holds something else.
    NotAnInstall !FilePath
  | -- | The program, at this path, is no program of a release to install.
    NoRelease !FilePath
  | -- | The release unpacked in this folder lacks these.
    IncompleteRelease !FilePath !(NonEmpty FilePath)
  deriving (Eq, Show)

-- | The plan of an install, or every reason there is to refuse it.
--
-- The release is placed before the store is written, so that no store is set
-- up for a release that cannot be placed.
installPlan :: Found -> Either (NonEmpty Refusal) Plan
installPlan found = maybe (Right (Plan storeDir steps install notes)) Left (nonEmpty refusals)
  where
    storeDir = foundStoreDir found
    keeper = foundKeeper found
    audience = case keeper of
      KeptByUser _ _ -> OneUser
      KeptByService _ -> EveryUser
    folder = foundInstall found
    install = (audience,) . installVersion <$> folder
    steps = maybe [] placing folder <> storeSteps <> maybe [] registering folder
    placing there = case installProgram there of
      ReleaseProgram from _ -> [PlaceRelease (installVersion there) from (installRoot there) served]
      _ -> []
    served = case keeper of
      KeptByUser _ _ -> Unserved
      KeptByService daemon -> case daemonService daemon of
        NoService -> Unserved
        ServiceOfAnother _ -> Unserved
        StoppedService
          | maybe False (setUpNeeded daemon) folder -> ServedUnfinished
          | otherwise -> ServedStopped
        RunningService _ -> ServedRunning
    storeSteps = case keeper of
      KeptByUser _ root -> case root of
        NoRoot -> [MakeStoreRoot storeDir]
        RootOpen volume -> [ProtectStoreRoot storeDir volume]
        RootProtected -> []
        RootRefused _ -> []
      KeptByService daemon ->
        [TurnOnLongPaths | not (daemonLongPaths daemon)]
          <> [SetUpService (installVersion there) (installRoot there) storeDir | Just there <- [folder], setUpNeeded daemon there]
    -- Whether the service is left to set up once a release that is to be
    -- placed is there, whose exchange does that for a service that runs.
    setUpNeeded daemon there = case daemonService daemon of
      NoService -> True
      ServiceOfAnother _ -> False
      -- One that was stopped on purpose stays so.
      StoppedService -> daemonRun daemon == CutShort
      RunningService release -> null (placing there) && maybe False (/= installVersion there) release
    staysStopped = case (keeper, folder) of
      (KeptByService daemon, Just there) -> daemonService daemon == StoppedService && not (setUpNeeded daemon there)
      _ -> False
    -- The service's step takes the entry out, so it is written again.
    unlisting there = case keeper of
      KeptByService daemon -> setUpNeeded daemon there
      KeptByUser _ _ -> False
    registering there =
      catMaybes
        [ if installListing there == ListedOtherwise || unlisting there
            then Just (ListApp (installVersion there) (installRoot there))
            else Nothing,
          AddToPath <$> nonEmpty (fromMaybe [] (installPathLacks there))
        ]
    refusals = keeperRefusals <> maybe [] installRefusals folder
    keeperRefusals = case keeper of
      KeptByUser everyUser root ->
        catMaybes
          [ if everyUser == HasEveryUser then Just InstalledForEveryUser else Nothing,
            case root of
              -- A store of the service's is never to be moved aside, so no
              -- advice goes with what is wrong with one.
              RootRefused refusal
                | everyUser == HasEveryUser -> Just (StoreUntrusted (T.pack (refusedWhy refusal)))
                | otherwise -> Just (StoreUntrusted (ownStoreText storeDir refusal))
              _ -> Nothing
          ]
      KeptByService daemon ->
        catMaybes
          [ if daemonOneUser daemon then Just InstalledForThisUser else Nothing,
            case daemonService daemon of
              ServiceOfAnother why -> Just (ServiceStays why)
              _ -> Nothing
          ]
    installRefusals there =
      catMaybes
        [ if installPlace there == HoldsSomethingElse then Just (NotAnInstall (installRoot there)) else Nothing,
          case installProgram there of
            LooseProgram program -> Just (NoRelease program)
            ReleaseProgram from lacking -> IncompleteRelease from <$> nonEmpty lacking
            InstalledProgram _ -> Nothing
        ]
    notes = maybe [] notesOn folder
    notesOn there =
      let root = T.pack (installRoot there)
       in catMaybes
            [ case installProgram there of
                InstalledProgram CutShort ->
                  Just ("Files of the release may be missing in " <> root <> "; " <> "nova-nix " <> selfInstall audience <> " of a release unpacked elsewhere puts a whole one there.")
                _ -> Nothing,
              if staysStopped
                then Just ("The service " <> serviceName <> " is stopped, and is not started. " <> toStartIt)
                else Nothing,
              case keeper of
                KeptByService daemon
                  | daemonService daemon == RunningService Nothing,
                    null (placing there) ->
                      Just ("The service " <> serviceName <> " runs and does not answer with its release. To start it again, run Restart-Service " <> serviceName <> ", which ends any build it runs.")
                _ -> Nothing,
              case installPathLacks there of
                Nothing ->
                  Just (pathOf audience <> " is not a text that can be edited, and it is left as it is; add " <> profilePathEntry <> " and " <> binPathEntry (installRoot there) <> " to it yourself.")
                Just _ -> Nothing,
              (\other -> "The install in " <> T.pack other <> " stays there; the entry in Installed apps is for the one in " <> root <> ".") <$> installElsewhere there
            ]
    pathOf = \case
      OneUser -> "Your Path"
      EveryUser -> "The machine's Path"

-- | The command that installs for an audience.
selfInstall :: Audience -> Text
selfInstall = \case
  OneUser -> "self install"
  EveryUser -> "self install --daemon"

-- ---------------------------------------------------------------------------
-- The entry in Installed apps
-- ---------------------------------------------------------------------------

-- | The values of the entry of the install in a folder, given its release and
-- its size in kilobytes: those the install script writes, with the program's
-- own uninstall in the place of the script's.
appEntry :: Audience -> Version -> FilePath -> Word32 -> [(String, RegistryValue)]
appEntry audience version root kilobytes =
  [ (name, textValue value)
  | (name, value) <-
      [ ("DisplayName", title),
        ("DisplayVersion", T.pack (showVersion version)),
        ("Publisher", "Novavero AI Inc."),
        ("InstallLocation", T.pack root),
        ("DisplayIcon", program),
        ("URLInfoAbout", "https://github.com/Novavero-AI/nova-nix"),
        ("UninstallString", uninstall),
        ("QuietUninstallString", uninstall <> " --yes")
      ]
  ]
    <> [(name, dwordValue value) | (name, value) <- [("EstimatedSize", kilobytes), ("NoModify", 1), ("NoRepair", 1)]]
  where
    program = T.pack (root Windows.</> "bin\\nova-nix.exe")
    (title, flags) = case audience of
      OneUser -> ("nova-nix", "")
      EveryUser -> ("nova-nix (all users)", " --daemon")
    uninstall = "\"" <> program <> "\" self uninstall" <> flags

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | What is wrong with a store and what puts it right, given the store
-- directory.
ownStoreText :: FilePath -> OwnStoreRefusal -> Text
ownStoreText storeDir (OwnStoreRefusal part why) = T.pack why <> remedy
  where
    root = rootOf storeDir
    untrusted advice = ", so the store in " <> root <> " cannot be trusted; " <> advice <> ", then run this again"
    remedy = case part of
      OwnRoot -> untrusted ("move " <> root <> " aside")
      MountFolder -> untrusted ("unmount the volume from " <> root <> ", move " <> root <> " aside, make it again with nova-nix self install --store-only and mount the volume in it")
      OnVolume -> untrusted ("correct that on the volume, or mount another volume at " <> root)
      VolumeElsewhere -> ", so the store would have more than one path; take those away (Remove-PartitionAccessPath), then run this again"
      Unchecked -> ""

-- | Why a step fails where the root it is to write has gone, given the store
-- directory.
absentRootText :: FilePath -> Text
absentRootText storeDir = "nothing is at " <> rootOf storeDir <> "; run this again"

rootOf :: FilePath -> Text
rootOf = T.pack . Windows.takeDirectory

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Audience -> Step -> Text
describeStep audience = \case
  MakeStoreRoot storeDir -> "make " <> rootOf storeDir <> " for the store, which only " <> keepers <> " can change"
  ProtectStoreRoot storeDir Nothing -> "make " <> rootOf storeDir <> " writable only by " <> keepers
  ProtectStoreRoot storeDir (Just _) -> "make " <> rootOf storeDir <> " and the root of the volume mounted there writable only by " <> keepers
  PlaceRelease version _ root served ->
    let put = "put " <> releaseName version <> " in " <> T.pack root
     in case served of
          Unserved -> put
          ServedRunning -> "stop the service " <> serviceName <> ", which ends any build it runs, " <> put <> ", and set the service up and start it again"
          ServedStopped -> put <> " and set up the service " <> serviceName <> " again, without starting it"
          ServedUnfinished -> put
  TurnOnLongPaths -> "turn on Windows' long path setting, which stays on when nova-nix is removed"
  SetUpService _ _ storeDir -> "set up the service " <> serviceName <> " for the store in " <> T.pack storeDir <> ", and start it"
  ListApp {} -> "add nova-nix to Installed apps"
  AddToPath entries ->
    "add " <> T.intercalate " and " (toList entries) <> " to " <> case audience of
      OneUser -> "your Path"
      EveryUser -> "the machine's Path"
  where
    keepers = "you, SYSTEM and Administrators"

-- | Why an install for an audience is refused.
refusalText :: Audience -> Refusal -> Text
refusalText audience = \case
  InstalledForEveryUser ->
    "nova-nix is installed for every user of this machine, and its store belongs to its service. nova-nix self install --daemon puts this release there, and nova-nix self uninstall --daemon removes that install, after which you can set up a store of your own"
  InstalledForThisUser ->
    "nova-nix is installed for one user, the account that runs this; remove that install with nova-nix self uninstall, which keeps the store, then run this again, and --daemon takes the store over"
  ServiceStays why -> why
  StoreUntrusted why -> why
  NotAnInstall root -> T.pack root <> " exists and does not hold a nova-nix install; move it away, then run this again"
  NoRelease program ->
    T.pack program <> " is not the installed program, nor the program of a release unpacked elsewhere; unpack a release and run its bin\\nova-nix.exe " <> selfInstall audience
  IncompleteRelease from lacking ->
    "the release in " <> T.pack from <> " lacks " <> T.intercalate ", " (map T.pack (toList lacking)) <> "; unpack the release again and run its bin\\nova-nix.exe " <> selfInstall audience

-- | What a plan with no step says.
nothingLines :: Plan -> [Text]
nothingLines plan = case (plannedInstall plan, plannedNotes plan) of
  (Nothing, _) -> [rootOf (plannedStoreDir plan) <> " already has the access list of your store; nothing was changed."]
  (Just (_, version), []) -> [releaseName version <> " is installed already, and nothing is missing; nothing was changed."]
  (Just _, notes) -> "Nothing was changed." : notes

-- | The plan as it is shown before it is carried out.
questionLines :: Plan -> [Text]
questionLines plan = heading : map (("  " <>) . describeStep (maybe OneUser fst (plannedInstall plan))) (planSteps plan) <> plannedNotes plan
  where
    heading = case plannedInstall plan of
      Nothing -> "This sets up the store:"
      Just (OneUser, version) -> "This installs " <> releaseName version <> " for you:"
      Just (EveryUser, version) -> "This installs " <> releaseName version <> " for every user of this machine:"

-- | What a run that did every step says.
finishedLines :: Plan -> [Text]
finishedLines plan = case plannedInstall plan of
  Nothing -> [rootOf (plannedStoreDir plan) <> " is ready for your store."]
  Just (_, version) -> (releaseName version <> " is installed. Open a new terminal to use it.") : plannedNotes plan

-- | What says whether the builds of an install can make symbolic links.
data Links
  = -- | For every user: the value of Windows' Developer Mode, since builds run
    -- as other accounts than this one.
    DeveloperMode !(Maybe RegistryValue)
  | -- | Otherwise: whether this process made one.
    LinkMade !Bool

-- | Whether the value of a setting of Windows' turns it on.
isOn :: Maybe RegistryValue -> Bool
isOn = (== Just (dwordValue 1))

-- | What to warn of, given what says whether links can be made and the value
-- of Windows' long path setting.
hostWarningTexts :: Links -> Maybe RegistryValue -> [Text]
hostWarningTexts links longPaths = linkLacking <> [longPathWarning | not (isOn longPaths)]
  where
    linkLacking = case links of
      DeveloperMode value -> [daemonSymlinkWarning | not (isOn value)]
      LinkMade made -> [symlinkWarning | not made]

-- | What is warned of where a link cannot be made.
symlinkWarning :: Text
symlinkWarning = "nova-nix makes symbolic links, which Windows allows only in Developer Mode or an elevated shell. Turn on Developer Mode in Settings, under For developers, or building a path that holds a link fails."

-- | What is warned of where Developer Mode is off and an install is for every
-- user.  The service stores links all the same.  Its builds run as accounts
-- that are no administrator's, and the result link of a build and the links of
-- a profile are made with the rights of the window the command runs in.
daemonSymlinkWarning :: Text
daemonSymlinkWarning = "Developer Mode is off, so a build whose own tool makes a symbolic link fails, and only an elevated shell can make the result link of a build or change a profile. Turn on Developer Mode in Settings, under For developers."

-- | What is warned of where Windows' long paths are off.
longPathWarning :: Text
longPathWarning = "Windows' long path setting is off, so a build whose own files have paths of 260 characters or more fails. To turn it on, run this in an elevated PowerShell: New-ItemProperty 'HKLM:\\SYSTEM\\CurrentControlSet\\Control\\FileSystem' LongPathsEnabled -Value 1 -PropertyType DWord -Force"
