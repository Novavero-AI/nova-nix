{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall@ does on Linux and macOS, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Posix" does), so every case is a value.
module Nix.Cli.Self.Posix.Plan
  ( -- * Where an install goes
    everyUserMarks,
    placeOf,

    -- * What was found
    Found (..),
    NixRoot (..),
    VolumeRemoval (..),
    VolumeUse (..),
    takesStore,

    -- * The plan
    Step (..),
    Plan,
    planSteps,
    planNotes,
    Refusal (..),
    uninstallPlan,
    selfPlan,

    -- * The words
    describeStep,
    refusalText,
    refusedLines,

    -- * Paths
    insideStore,
  )
where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Exchange (binFolder, lockName, nextName, posixDaemonFolder, posixDaemonRecord, posixDaemonUnit)
import Nix.Cli.Self.Plan (Consent (..), Place (..), SelfPlan (..), StoreFate (..), homeOfAnotherText, posixEveryUserText, posixScriptUninstall, refusedWith)
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..))
import System.FilePath.Posix (splitDirectories, takeDirectory)

-- ---------------------------------------------------------------------------
-- Where an install goes
-- ---------------------------------------------------------------------------

-- | What an install for every user leaves on a POSIX machine: the unit file of
-- Linux or the job of macOS, its folder and its record.
everyUserMarks :: [FilePath]
everyUserMarks = [posixDaemonUnit, "/Library/LaunchDaemons/ai.novavero.nova-nix.daemon.plist", posixDaemonFolder, posixDaemonRecord]

-- | What is in the folder of an install, given the names in it, whether it has
-- the program, and whether @bin@ is missing or an empty folder.  A folder with
-- a release arriving and the lock is an install that was cut short, and one
-- with nothing but the lock and an empty @bin@ is what an uninstall that was
-- cut short at its end leaves.
placeOf :: [FilePath] -> Bool -> Bool -> Place
placeOf names hasProgram emptyBin
  | hasProgram || nextName `elem` names && lockName `elem` names = HoldsInstall
  | all (`elem` [lockName, binFolder]) names, emptyBin = EmptyFolder
  | otherwise = HoldsSomethingElse

-- ---------------------------------------------------------------------------
-- What was found
-- ---------------------------------------------------------------------------

-- | What is to become of the folder that holds the store, once the store is
-- gone from it.
data NixRoot
  = -- | There is none.
    NoNixRoot
  | -- | It is the user's and holds nothing else, so it goes.
    NixRootGoes
  | -- | It stays, and why.
    NixRootStays !Text
  deriving (Eq, Show)

-- | What root has to remove of the store's volume on macOS.
data VolumeRemoval
  = NoVolumeRemoval
  | -- | What mounts it at boot and its password, with the store elsewhere or
    -- gone.
    RemoveRecords
  | -- | The volume with this UUID, all it holds, and what mounts it.
    RemoveVolume !Text !VolumeUse
  deriving (Eq, Show)

-- | Whether the volume that goes is mounted at the folder of the store.
data VolumeUse = AtNix | NotAtNix
  deriving (Eq, Show)

-- | Whether the store goes with the volume.
takesStore :: VolumeRemoval -> Bool
takesStore = \case
  RemoveVolume _ AtNix -> True
  RemoveVolume _ NotAtNix -> False
  NoVolumeRemoval -> False
  RemoveRecords -> False

-- | What a look at the machine found.
data Found = Found
  { foundHome :: !FilePath,
    foundOwnHome :: !Bool,
    -- | The folder of the install.
    foundRoot :: !FilePath,
    foundOwn :: !Place,
    -- | Whether there is an install for every user.
    foundEveryUser :: !Bool,
    foundStoreDir :: !FilePath,
    foundStore :: !Bool,
    foundNixRoot :: !NixRoot,
    -- | Why the store is not the user's to remove, where it is to be.
    foundStoreRefusals :: ![Text],
    foundVolume :: !VolumeRemoval,
    -- | The startup files that hold lines of the installer's.
    foundStartup :: ![StartupFile],
    -- | The startup files' lines that end as the installer's do and are none
    -- of them, and the files that cannot be read.
    foundStartupNotes :: ![Text],
    -- | Whether the program that runs is in the store.
    foundRunsFromStore :: !Bool
  }
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | One thing an uninstall does.  Each can be done again after it was cut
-- short.
data Step
  = -- | Root's part for the store's volume on macOS, with the volume where
    -- one is deleted.
    RemoveStoreVolume !(Maybe (Text, VolumeUse))
  | RemoveStoreTree !FilePath
  | -- | The folder that holds the store, which takes root.
    RemoveNixRoot !FilePath
  | -- | The profiles, fetches and downloads kept for the user.
    RemoveUserState
  | RemoveStartupLines !StartupFile
  | -- | Everything in the install's folder but the program and the lock.
    RemoveFiles !FilePath
  | -- | The program, the lock and the folder.
    RemoveProgram !FilePath
  deriving (Eq, Show)

-- | The steps of an uninstall that passed every check.  Only 'uninstallPlan'
-- makes one.
data Plan = Plan
  { plannedSteps :: ![Step],
    plannedNotes :: ![Text],
    -- | Whether there was an install, as against a store or files alone.
    plannedInstall :: !Bool
  }
  deriving (Eq, Show)

planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | What stays, and how to remove it.
planNotes :: Plan -> [Text]
planNotes = plannedNotes

-- | A reason an uninstall changes nothing.
data Refusal
  = HomeOfAnother !FilePath
  | NotAnInstall !FilePath
  | InstalledForEveryUser
  | -- | The store is not this user's to remove, and why.
    StoreRefused !Text
  | RunsFromStore
  deriving (Eq, Show)

-- | The plan of an uninstall, or every reason there is to refuse it.
uninstallPlan :: StoreFate -> Found -> Either (NonEmpty Refusal) Plan
uninstallPlan fate found = maybe (Right (Plan steps notes hasOwnInstall)) Left (nonEmpty refusals)
  where
    removesStore = fate == RemoveStore
    ours = foundStartup found
    hasOwnInstall = foundOwn found `elem` [HoldsInstall, EmptyFolder] || not (null ours)
    steps =
      catMaybes $
        [ -- First, since root may be refused, and then nothing has changed.
          only removesStore () >> volumeStep,
          only (removesStore && foundStore found && not (takesStore (foundVolume found))) (RemoveStoreTree (foundStoreDir found)),
          only (removesStore && foundNixRoot found == NixRootGoes) (RemoveNixRoot (takeDirectory (foundStoreDir found))),
          only removesStore RemoveUserState
        ]
          <> map (Just . RemoveStartupLines) ours
          <> [ only (foundOwn found == HoldsInstall) (RemoveFiles (foundRoot found)),
               only (foundOwn found `elem` [HoldsInstall, EmptyFolder]) (RemoveProgram (foundRoot found))
             ]
    refusals =
      catMaybes
        [ only (not (foundOwnHome found)) (HomeOfAnother (foundHome found)),
          only (foundOwn found == HoldsSomethingElse) (NotAnInstall (foundRoot found)),
          only (foundEveryUser found && (removesStore || not hasOwnInstall)) InstalledForEveryUser
        ]
        <> [StoreRefused why | removesStore, why <- foundStoreRefusals found]
        <> catMaybes [only (removesStore && foundRunsFromStore found) RunsFromStore]
    notes =
      catMaybes
        [ only (foundEveryUser found) ("nova-nix is installed for every user of this machine; " <> posixScriptUninstall <> " --daemon removes that install."),
          only (not removesStore && not (foundEveryUser found) && foundStore found) ("The store in " <> T.pack (foundStoreDir found) <> " is kept; nova-nix self uninstall --remove-store removes it, or " <> posixScriptUninstall <> " --remove-store once nova-nix is gone.")
        ]
        <> [why | removesStore, NixRootStays why <- [foundNixRoot found]]
        <> foundStartupNotes found
    only condition value = if condition then Just value else Nothing
    volumeStep = case foundVolume found of
      NoVolumeRemoval -> Nothing
      RemoveRecords -> Just (RemoveStoreVolume Nothing)
      RemoveVolume uuid use -> Just (RemoveStoreVolume (Just (uuid, use)))

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Step -> Text
describeStep = \case
  RemoveStoreVolume (Just (uuid, use)) -> "delete nova-nix's volume " <> uuid <> ", with the store and everything else on it, and what mounts it, which takes root" <> elsewhere use
  RemoveStoreVolume Nothing -> "remove what nova-nix keeps to mount its volume at /nix, which takes root"
  RemoveStoreTree store -> "remove the store in " <> T.pack store
  RemoveNixRoot root -> "remove " <> T.pack root <> ", which takes root"
  RemoveUserState -> "remove the profiles, fetches and downloads nova-nix keeps for you"
  RemoveStartupLines (StartupFile path dialect _) ->
    "take the installer's lines out of " <> T.pack path <> case dialect of
      PosixShell -> ""
      Fish -> ", and remove it where nothing is left"
  RemoveFiles root -> "remove nova-nix's files in " <> T.pack root
  RemoveProgram root -> "remove the program and the folder " <> T.pack root
  where
    elsewhere = \case
      AtNix -> ""
      -- Two systems of macOS on one disk share the label, and often the user.
      NotAtNix -> "; it is not mounted at /nix now, and may be another macOS system's on this disk"

refusalText :: Refusal -> Text
refusalText = \case
  HomeOfAnother home -> homeOfAnotherText "the account whose install it is" home
  NotAnInstall root -> T.pack root <> " does not hold a nova-nix install; leaving it in place"
  InstalledForEveryUser -> posixEveryUserText
  StoreRefused why -> why <> "; leave out --remove-store to keep the store"
  RunsFromStore -> "this nova-nix runs from the store that is to be removed; run the installed one"

-- | What a refused uninstall says, every reason on a line of its own.
refusedLines :: NonEmpty Refusal -> Text
refusedLines = refusedWith refusalText

-- | What @self uninstall@ says of a plan.  It has no run with rights: the one
-- step that takes root asks for it itself.
selfPlan :: Plan -> SelfPlan Step again
selfPlan plan =
  SelfPlan
    { selfVerb = "uninstall",
      selfSteps = planSteps plan,
      selfDescribe = describeStep,
      selfChanges = const [],
      selfNothing = "nova-nix is not installed for you; nothing was changed." : planNotes plan,
      selfNotes = planNotes plan,
      selfConsent = OnlyOnYes,
      selfQuestion = heading : map (("  " <>) . describeStep) (planSteps plan) <> planNotes plan,
      selfFinished = done <> planNotes plan,
      selfAfter = pure (),
      selfEscalation = Nothing
    }
  where
    heading = if plannedInstall plan then "This removes nova-nix:" else "This will be done:"
    done
      | plannedInstall plan = ["nova-nix is uninstalled."]
      | otherwise = "Done:" : map (("  " <>) . describeStep) (planSteps plan)

-- ---------------------------------------------------------------------------
-- Paths
-- ---------------------------------------------------------------------------

-- | Whether a path is inside the store, by its text.  One with a @.@ or @..@
-- is not, since it could lead out again.
insideStore :: FilePath -> FilePath -> Bool
insideStore store path =
  all (`notElem` [".", ".."]) parts
    && length parts > length storeParts
    && take (length storeParts) parts == storeParts
  where
    parts = splitDirectories path
    storeParts = splitDirectories store
