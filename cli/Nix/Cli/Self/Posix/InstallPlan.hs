{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self install@ does on Linux and macOS, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Posix.Install" does), so every case is a value.
--
-- The steps only go forward, and each can be done again after it was cut
-- short, so the next run does what is left.
module Nix.Cli.Self.Posix.InstallPlan
  ( -- * Whose the store is
    Node (..),
    Position (..),
    Flaw (..),
    flawOf,
    groupIsPrivate,

    -- * What was found
    Found (..),
    StoreFound (..),
    InstallFound (..),

    -- * The plan
    Step (..),
    Plan,
    planSteps,
    planNotes,
    Refusal (..),
    installPlan,
    selfPlan,

    -- * The words
    pathFolders,
    describeStep,
    refusalText,
  )
where

import Control.Monad (mfilter)
import Data.Bits ((.&.))
import Data.List.NonEmpty (NonEmpty, nonEmpty, toList)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version)
import Data.Word (Word32)
import Nix.Cli.Exchange (InstallState (..), ProgramFound (..), binFolder)
import Nix.Cli.Release (releaseName)
import Nix.Cli.Self.Plan (Consent (..), Place (..), SelfPlan (..), homeOfAnotherText, posixEveryUserText)
import Nix.Cli.Self.Posix.VolumePlan (VolumeWork (..))
import Nix.Cli.Self.StartupFile (StartupFile (..))
import Nix.Store.TreeWalk (TreeKind (..))
import System.FilePath.Posix (takeDirectory, (</>))

-- ---------------------------------------------------------------------------
-- Whose the store is
-- ---------------------------------------------------------------------------

-- | A node of the folder of the store, a link as itself.
data Node = Node
  { nodeKind :: !TreeKind,
    nodeOwner :: !Word32,
    nodeGroup :: !Word32,
    nodeMode :: !Word32
  }
  deriving (Eq, Show)

-- | Whether a node is one of the two folders, of the store and the one that
-- holds it, or is inside the store.
data Position = Top | Below
  deriving (Eq, Show)

-- | Why a node keeps the store from being the user's.
data Flaw
  = -- | A link where a folder has to be.
    Linked
  | NotAFolder
  | AnotherAccounts
  | -- | Others, or a group that is not the user's alone, can write it.
    OpenToOthers
  | -- | A folder its owner cannot write.
    Unwritable
  | Unreadable
  deriving (Eq, Ord, Show)

-- | What is wrong with a node, given the user and the group that is theirs
-- alone, if they have one.  A link's mode says nothing.
flawOf :: Word32 -> Maybe Word32 -> Position -> Node -> Maybe Flaw
flawOf user private position node
  | position == Top, nodeKind node == TreeLink = Just Linked
  | position == Top, nodeKind node == TreeFile = Just NotAFolder
  | nodeOwner node /= user = Just AnotherAccounts
  | nodeKind node /= TreeLink, open = Just OpenToOthers
  | position == Top, nodeMode node .&. 0o200 == 0 = Just Unwritable
  | otherwise = Nothing
  where
    open = nodeMode node .&. 0o002 /= 0 || nodeMode node .&. 0o020 /= 0 && Just (nodeGroup node) /= private

-- | Whether a user's primary group is theirs alone, given their name and the
-- group, its name and listed members, and each account's name and primary
-- group.
groupIsPrivate :: String -> Word32 -> String -> [String] -> [(String, Word32)] -> Bool
groupIsPrivate user group name members accounts =
  name == user && null members && and [account == user | (account, primary) <- accounts, primary == group]

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | What is where the store goes.
data StoreFound
  = -- | Upstream Nix may manage the store, which is left to it, and these are
    -- the words for why.
    UpstreamManaged !Text
  | -- | The folder of the store is missing, or is root's and holds nothing.
    ToMake
  | -- | The folder is there, with the first node of each flaw it and the store
    -- have, which is none where they are the user's.
    Standing ![(Flaw, FilePath)]
  | -- | The volume of macOS has to be set up, which root does.
    VolumeToSetUp !VolumeWork
  | -- | Why that cannot be.
    VolumeRefused !(NonEmpty Text)
  deriving (Eq, Show)

-- | What a look found of the install, where more than the store is asked for.
data InstallFound = InstallFound
  { installRoot :: !FilePath,
    installPlace :: !Place,
    installProgram :: !ProgramFound,
    -- | The release of the program that runs.
    installVersion :: !Version,
    -- | The startup files that an install would change.
    installStartup :: ![StartupFile],
    -- | The startup files' lines that end as the installer's do and are none
    -- of them, and the files that cannot be read.
    installStartupNotes :: ![Text],
    -- | The user's shell, where it reads none of the files an install writes.
    installUnservedShell :: !(Maybe String)
  }
  deriving (Eq, Show)

-- | What a look at the machine found.
data Found = Found
  { foundHome :: !FilePath,
    foundOwnHome :: !Bool,
    -- | Whether there is an install for every user.
    foundEveryUser :: !Bool,
    foundStoreDir :: !FilePath,
    foundStore :: !StoreFound,
    foundInstall :: !(Maybe InstallFound)
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | One thing an install does.
data Step
  = -- | Make the folder that holds the store, or take root's empty one, which
    -- takes root.
    MakeNixRoot !FilePath
  | -- | Root's part for the store's volume on macOS.
    SetUpVolume !VolumeWork
  | -- | Put the release of this version, from the first folder, in the
    -- install's folder.
    PlaceRelease !Version !FilePath !FilePath
  | WriteStartupLine !StartupFile
  deriving (Eq, Show)

-- | The steps of an install that passed every check.  Only 'installPlan' makes
-- one.
data Plan = Plan
  { plannedSteps :: ![Step],
    plannedNotes :: ![Text],
    plannedStoreDir :: !FilePath,
    -- | The release, where more than the store is installed.
    plannedRelease :: !(Maybe Version)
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
  = HomeOfAnother !FilePath
  | InstalledForEveryUser
  | StoreRefused !Flaw !FilePath
  | VolumeRefusal !Text
  | -- | The install's place holds something else.
    NotAnInstall !FilePath
  | -- | The program, at this path, is no program of a release to install.
    NoRelease !FilePath
  | -- | The release unpacked in this folder lacks these.
    IncompleteRelease !FilePath !(NonEmpty FilePath)
  deriving (Eq, Show)

-- | The plan of an install, or every reason there is to refuse it.  The folder
-- of the store comes first: root may be refused, and then nothing has changed.
installPlan :: Found -> Either (NonEmpty Refusal) Plan
installPlan found = maybe (Right (Plan steps notes storeDir (installVersion <$> whole))) Left (nonEmpty refusals)
  where
    storeDir = foundStoreDir found
    install = foundInstall found
    steps =
      [MakeNixRoot (takeDirectory storeDir) | foundStore found == ToMake]
        <> [SetUpVolume work | VolumeToSetUp work <- [foundStore found]]
        <> maybe [] placing install
        <> maybe [] (map WriteStartupLine . installStartup) whole
    -- An installed program that lacks files of its release has no script for
    -- a startup file to read.
    whole = mfilter ((/= InstalledProgram CutShort) . installProgram) install
    placing there = [PlaceRelease (installVersion there) from (installRoot there) | ReleaseProgram from _ <- [installProgram there]]
    refusals =
      [HomeOfAnother (foundHome found) | not (foundOwnHome found)]
        <> [InstalledForEveryUser | foundEveryUser found]
        <> [StoreRefused flaw path | Standing flaws <- [foundStore found], (flaw, path) <- flaws]
        <> [VolumeRefusal why | VolumeRefused whys <- [foundStore found], why <- toList whys]
        <> maybe [] installRefusals install
    installRefusals there =
      [NotAnInstall (installRoot there) | installPlace there == HoldsSomethingElse]
        <> catMaybes
          [ case installProgram there of
              LooseProgram program -> Just (NoRelease program)
              ReleaseProgram from lacking -> IncompleteRelease from <$> nonEmpty lacking
              InstalledProgram _ -> Nothing
          ]
    notes =
      ["Left " <> T.pack storeDir <> " as it is: " <> why <> ". Give nova-nix a store of its own with --store DIR." | UpstreamManaged why <- [foundStore found]]
        <> maybe [] notesOn install
    notesOn there =
      [ "Files of the release may be missing in " <> T.pack (installRoot there) <> "; nova-nix self install of a release unpacked elsewhere puts a whole one there."
      | installProgram there == InstalledProgram CutShort
      ]
        <> installStartupNotes there
        <> [ "Your shell, " <> T.pack shell <> ", reads none of the startup files: add " <> pathFolders (foundHome found) (installRoot there) <> " to the front of its PATH."
           | Just shell <- [installUnservedShell there]
           ]

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | The folders a startup file puts first on @PATH@, given the home folder and
-- the folder of the install.
pathFolders :: FilePath -> FilePath -> Text
pathFolders home root = T.pack (home </> ".nix-profile" </> binFolder) <> " and then " <> T.pack (root </> binFolder)

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Step -> Text
describeStep = \case
  MakeNixRoot root -> "make " <> T.pack root <> " yours, for the store, which takes root"
  SetUpVolume work -> case work of
    PlainVolume -> "set up an APFS volume of its own for your store at /nix, which takes root"
    EncryptedVolume -> "set up an encrypted APFS volume of its own for your store at /nix, which takes root"
    VolumeInPlace -> "have macOS mount nova-nix's volume at /nix, which takes root"
    EncryptionInPlace -> "encrypt nova-nix's volume at /nix, which takes root"
  PlaceRelease version _ root -> "put " <> releaseName version <> " in " <> T.pack root
  WriteStartupLine (StartupFile path _ _) -> "have " <> T.pack path <> " put nova-nix and your profile on PATH"

refusalText :: Refusal -> Text
refusalText = \case
  HomeOfAnother home -> homeOfAnotherText "the account to install for" home
  InstalledForEveryUser -> posixEveryUserText
  StoreRefused flaw path ->
    T.pack path <> case flaw of
      Linked -> " is a symbolic link"
      NotAFolder -> " is not a folder"
      AnotherAccounts -> " belongs to another account"
      OpenToOthers -> " can be changed by other accounts"
      Unwritable -> " cannot be written by you, its owner"
      Unreadable -> " cannot be read, so whose it is cannot be told"
  VolumeRefusal why -> why
  NotAnInstall root -> T.pack root <> " exists and does not hold a nova-nix install; move it away, then run this again"
  NoRelease program -> T.pack program <> " is not the installed program, nor the program of a release unpacked elsewhere; " <> unpack
  IncompleteRelease from lacking -> "the release in " <> T.pack from <> " lacks " <> T.intercalate ", " (map T.pack (toList lacking)) <> "; " <> unpack
  where
    unpack = "unpack a release and run its bin/nova-nix self install"

-- | What @self install@ says of a plan.  The one step that takes root asks for
-- it itself.
selfPlan :: Plan -> SelfPlan Step again
selfPlan plan =
  SelfPlan
    { selfVerb = "install",
      selfSteps = planSteps plan,
      selfDescribe = describeStep,
      selfChanges = const [],
      selfNothing = case (plannedRelease plan, notes) of
        (Nothing, []) -> [root <> " is ready for your store already; nothing was changed."]
        (Just version, []) -> [releaseName version <> " is installed already, and nothing is missing; nothing was changed."]
        _ -> "Nothing was changed." : notes,
      selfNotes = notes,
      selfConsent = UnlessNo,
      selfQuestion = heading : map (("  " <>) . describeStep) (planSteps plan) <> notes,
      selfFinished = case plannedRelease plan of
        Nothing -> (root <> " is ready for your store.") : notes
        Just version -> notes <> [releaseName version <> " is installed. Open a new shell to use it."],
      selfAfter = pure (),
      selfEscalation = Nothing
    }
  where
    notes = planNotes plan
    root = T.pack (takeDirectory (plannedStoreDir plan))
    heading = maybe "This sets up the store:" (\version -> "This installs " <> releaseName version <> " for you:") (plannedRelease plan)
