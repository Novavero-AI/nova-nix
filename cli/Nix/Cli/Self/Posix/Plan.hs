{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self uninstall@ does on Linux, given what it found: the
-- steps, the reasons to refuse, and the words for both.  Nothing here touches
-- a machine ("Nix.Cli.Self.Posix" does), so every case is a value.
module Nix.Cli.Self.Posix.Plan
  ( -- * Whether this system is served
    systemRefusal,

    -- * Where an install goes
    everyUserMarks,
    placeOf,

    -- * What was found
    Found (..),
    NixRoot (..),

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
import Nix.Cli.Exchange (binFolder, lockName, nextName, posixDaemonFolder)
import Nix.Cli.Self.Plan (Audience (..), Consent (..), Place (..), SelfPlan (..), StoreFate (..), posixScriptUninstall, refusedWith)
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..))
import System.FilePath.Posix (splitDirectories, takeDirectory)

-- | Why no uninstall of an audience runs on a system, by the name
-- @System.Info.os@ gives it.
systemRefusal :: String -> Audience -> Maybe Text
systemRefusal system audience = case audience of
  EveryUser -> Just (instead " --daemon" "the install for every user")
  OneUser
    | system == "linux" -> Nothing
    | otherwise -> Just (instead "" "an install on this system")
  where
    instead flag what = "nova-nix self uninstall does not remove " <> what <> " yet; run " <> posixScriptUninstall <> flag

-- ---------------------------------------------------------------------------
-- Where an install goes
-- ---------------------------------------------------------------------------

-- | What an install for every user leaves on a Linux machine: its unit file,
-- its folder and its record.
everyUserMarks :: [FilePath]
everyUserMarks = ["/etc/systemd/system/nova-nix-daemon.service", posixDaemonFolder, "/nix/.nova-nix-daemon"]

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
  = RemoveStoreTree !FilePath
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
        [ only (removesStore && foundStore found) (RemoveStoreTree (foundStoreDir found)),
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

-- ---------------------------------------------------------------------------
-- The words
-- ---------------------------------------------------------------------------

-- | A step as a line of the plan, of a dry run and of the progress.
describeStep :: Step -> Text
describeStep = \case
  RemoveStoreTree store -> "remove the store in " <> T.pack store
  RemoveNixRoot root -> "remove " <> T.pack root <> ", which takes root"
  RemoveUserState -> "remove the profiles, fetches and downloads nova-nix keeps for you"
  RemoveStartupLines (StartupFile path dialect) ->
    "take the installer's lines out of " <> T.pack path <> case dialect of
      PosixShell -> ""
      Fish -> ", and remove it where nothing is left"
  RemoveFiles root -> "remove nova-nix's files in " <> T.pack root
  RemoveProgram root -> "remove the program and the folder " <> T.pack root

refusalText :: Refusal -> Text
refusalText = \case
  HomeOfAnother home -> "the home folder " <> T.pack home <> " is another account's, as under sudo; run this as the account whose install it is"
  NotAnInstall root -> T.pack root <> " does not hold a nova-nix install; leaving it in place"
  InstalledForEveryUser -> "nova-nix is installed for every user of this machine, and the store is that install's; " <> posixScriptUninstall <> " --daemon removes it"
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
