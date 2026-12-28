{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self install@ does on Windows, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Windows.Install" does).
--
-- The steps only go forward, so a run that fails or is cut short leaves what
-- it did: the install's folder with a release in it, a store root, or an
-- entry in Installed apps or in the Path.  Each harms nothing, and the next
-- run looks again and does what is left.  The exchange of a release takes its
-- own renames back ("Nix.Cli.Exchange"), but a run killed inside it leaves the
-- folder @next@, and may leave parts of two releases or no program, until the
-- @self install@ of a release unpacked elsewhere puts a whole one there.
module Nix.Cli.Self.Windows.InstallPlan
  ( -- * What is asked
    Scope (..),

    -- * What was found
    Found (..),
    RootFound (..),
    InstallFolder (..),
    ProgramFound (..),
    Listing (..),

    -- * The plan
    Step (..),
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
    symlinkWarning,
    longPathWarning,
  )
where

import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version, showVersion)
import Data.Word (Word32)
import Nix.Cli.Exchange (InstallState (..))
import Nix.Cli.Release (releaseName)
import Nix.Cli.Self.Plan (EveryUser (..), scriptUninstall)
import Nix.Cli.Self.Windows.Plan (Place (..), binPathEntry, profilePathEntry)
import Nix.Pc.Registry (RegistryValue, dwordValue, textValue)
import Nix.Store.Access (OwnStorePart (..), OwnStoreRefusal (..))
import qualified System.FilePath.Windows as Windows

-- ---------------------------------------------------------------------------
-- What is asked
-- ---------------------------------------------------------------------------

-- | How much is installed.
data Scope
  = -- | The store's root alone.
    StoreOnly
  | -- | The store's root and the release the program is part of.
    WholeInstall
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

-- | Whether the entry in Installed apps is the one an install writes, with no
-- uninstaller of the install script's left beside it.
data Listing = ListedRight | ListedOtherwise
  deriving (Eq, Show)

-- | What a look at the machine found.
data Found = Found
  { -- | The store directory.
    foundStoreDir :: !FilePath,
    foundEveryUser :: !EveryUser,
    foundRoot :: !RootFound,
    -- | The install for one user, where more than the store is asked for.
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
    -- install's folder.
    PlaceRelease !Version !FilePath !FilePath
  | -- | Write the entry in Installed apps of the install in a folder, and then
    -- remove the install script's uninstaller from it.
    ListApp !Version !FilePath
  | -- | Put these entries first in the user's Path.
    AddToPath !(NonEmpty Text)
  deriving (Eq, Show)

-- | The steps of an install that passed every check, and what else there is
-- to say.  Only 'installPlan' makes one.
data Plan = Plan
  { plannedStoreDir :: !FilePath,
    plannedSteps :: ![Step],
    -- | The release, where more than the store is installed.
    plannedVersion :: !(Maybe Version),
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
-- The release is placed before the store's root is written, so that no store
-- is set up for a release that cannot be placed.
installPlan :: Found -> Either (NonEmpty Refusal) Plan
installPlan found = maybe (Right (Plan storeDir steps version notes)) Left (nonEmpty refusals)
  where
    storeDir = foundStoreDir found
    everyUser = foundEveryUser found == HasEveryUser
    storeSteps = case foundRoot found of
      NoRoot -> [MakeStoreRoot storeDir]
      RootOpen volume -> [ProtectStoreRoot storeDir volume]
      RootProtected -> []
      RootRefused _ -> []
    folder = foundInstall found
    version = installVersion <$> folder
    steps = maybe [] placing folder <> storeSteps <> maybe [] registering folder
    placing there = case installProgram there of
      ReleaseProgram from _ -> [PlaceRelease (installVersion there) from (installRoot there)]
      _ -> []
    registering there =
      catMaybes
        [ case installListing there of
            ListedOtherwise -> Just (ListApp (installVersion there) (installRoot there))
            ListedRight -> Nothing,
          AddToPath <$> nonEmpty (fromMaybe [] (installPathLacks there))
        ]
    refusals =
      catMaybes
        [ if everyUser then Just InstalledForEveryUser else Nothing,
          case foundRoot found of
            -- A store of the service's is never to be moved aside, so no
            -- advice goes with what is wrong with one.
            RootRefused refusal
              | everyUser -> Just (StoreUntrusted (T.pack (refusedWhy refusal)))
              | otherwise -> Just (StoreUntrusted (ownStoreText storeDir refusal))
            _ -> Nothing
        ]
        <> maybe [] installRefusals folder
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
                  Just ("Files of the release may be missing in " <> root <> "; nova-nix self install of a release unpacked elsewhere puts a whole one there.")
                _ -> Nothing,
              case installPathLacks there of
                Nothing ->
                  Just ("Your Path is not a text that can be edited, and it is left as it is; add " <> profilePathEntry <> " and " <> binPathEntry (installRoot there) <> " to it yourself.")
                Just _ -> Nothing,
              (\other -> "The install in " <> T.pack other <> " stays there; the entry in Installed apps is for the one in " <> root <> ".") <$> installElsewhere there
            ]

-- ---------------------------------------------------------------------------
-- The entry in Installed apps
-- ---------------------------------------------------------------------------

-- | The values of the entry of the install in a folder, given its release and
-- its size in kilobytes: those the install script writes, with the program's
-- own uninstall in the place of the script's.
appEntry :: Version -> FilePath -> Word32 -> [(String, RegistryValue)]
appEntry version root kilobytes =
  [ (name, textValue value)
  | (name, value) <-
      [ ("DisplayName", "nova-nix"),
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
    uninstall = "\"" <> program <> "\" self uninstall"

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
describeStep :: Step -> Text
describeStep = \case
  MakeStoreRoot storeDir -> "make " <> rootOf storeDir <> " for the store, which only " <> keepers <> " can change"
  ProtectStoreRoot storeDir Nothing -> "make " <> rootOf storeDir <> " writable only by " <> keepers
  ProtectStoreRoot storeDir (Just _) -> "make " <> rootOf storeDir <> " and the root of the volume mounted there writable only by " <> keepers
  PlaceRelease version _ root -> "put " <> releaseName version <> " in " <> T.pack root
  ListApp _ _ -> "add nova-nix to Installed apps"
  AddToPath entries -> "add " <> T.intercalate " and " (toList entries) <> " to your Path"
  where
    keepers = "you, SYSTEM and Administrators"

-- | Why an install is refused.
refusalText :: Refusal -> Text
refusalText = \case
  InstalledForEveryUser ->
    "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with "
      <> scriptUninstall
      <> " -Daemon, from an elevated PowerShell, before setting up a store of your own"
  StoreUntrusted why -> why
  NotAnInstall root -> T.pack root <> " exists and does not hold a nova-nix install; move it away, then run this again"
  NoRelease program ->
    T.pack program <> " is not the installed program, nor the program of a release unpacked elsewhere; unpack a release and run its bin\\nova-nix.exe self install"
  IncompleteRelease from lacking ->
    "the release in " <> T.pack from <> " lacks " <> T.intercalate ", " (map T.pack (toList lacking)) <> "; unpack the release again and run its bin\\nova-nix.exe self install"

-- | What a plan with no step says.
nothingLines :: Plan -> [Text]
nothingLines plan = case (plannedVersion plan, plannedNotes plan) of
  (Nothing, _) -> [rootOf (plannedStoreDir plan) <> " already has the access list of your store; nothing was changed."]
  (Just version, []) -> [releaseName version <> " is installed already, and nothing is missing; nothing was changed."]
  (Just _, notes) -> "Nothing was changed." : notes

-- | The plan as it is shown before it is carried out.
questionLines :: Plan -> [Text]
questionLines plan = heading : map (("  " <>) . describeStep) (planSteps plan) <> plannedNotes plan
  where
    heading = case plannedVersion plan of
      Nothing -> "This sets up the store:"
      Just version -> "This installs " <> releaseName version <> " for you:"

-- | What a run that did every step says.
finishedLines :: Plan -> [Text]
finishedLines plan = case plannedVersion plan of
  Nothing -> [rootOf (plannedStoreDir plan) <> " is ready for your store."]
  Just version -> (releaseName version <> " is installed. Open a new terminal to use it.") : plannedNotes plan

-- | What is warned of where a link cannot be made.
symlinkWarning :: Text
symlinkWarning = "nova-nix makes symbolic links, which Windows allows only in Developer Mode or an elevated shell. Turn on Developer Mode in Settings, under For developers, or building a path that holds a link fails."

-- | What is warned of where Windows' long paths are off.
longPathWarning :: Text
longPathWarning = "Windows' long path setting is off, so a build whose own files have paths of 260 characters or more fails. To turn it on, run this in an elevated PowerShell: New-ItemProperty 'HKLM:\\SYSTEM\\CurrentControlSet\\Control\\FileSystem' LongPathsEnabled -Value 1 -PropertyType DWord -Force"
