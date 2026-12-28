{-# LANGUAGE LambdaCase #-}

-- | What @nova-nix self install --store-only@ does on Windows, given what it
-- found: the steps, the reasons to refuse, and the words for both.  Nothing
-- here touches a machine ("Nix.Cli.Self.Windows.Install" does).
module Nix.Cli.Self.Windows.InstallPlan
  ( -- * What was found
    Found (..),
    RootFound (..),

    -- * The plan
    Step (..),
    Plan,
    planSteps,
    Refusal (..),
    installPlan,

    -- * The words
    describeStep,
    refusalText,
    ownStoreText,
    absentRootText,
    nothingLines,
    questionLines,
    finishedLines,
  )
where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Self.Plan (EveryUser (..), scriptUninstall)
import Nix.Store.Access (OwnStorePart (..), OwnStoreRefusal (..))
import qualified System.FilePath.Windows as Windows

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

-- | What a look at the machine found.
data Found = Found
  { -- | The store directory.
    foundStoreDir :: !FilePath,
    foundEveryUser :: !EveryUser,
    foundRoot :: !RootFound
  }
  deriving (Eq, Show)

-- | One thing the install does, given the store directory.  Each can be done
-- again after it was cut short.
data Step
  = MakeStoreRoot !FilePath
  | -- | Write the root's access list, and that of the root of the volume
    -- mounted there.
    ProtectStoreRoot !FilePath !(Maybe FilePath)
  deriving (Eq, Show)

-- | An install of a store that passed every check.  Only 'installPlan' makes
-- one.
data Plan = Plan
  { plannedStoreDir :: !FilePath,
    plannedSteps :: ![Step]
  }
  deriving (Eq, Show)

-- | The steps, in the order they are done.  There are none where the store's
-- root is as it should be.
planSteps :: Plan -> [Step]
planSteps = plannedSteps

-- | A reason the install changes nothing.
data Refusal
  = InstalledForEveryUser
  | -- | The store is not this user's to keep, and why.
    StoreUntrusted !Text
  deriving (Eq, Show)

-- | The plan of an install of a store, or every reason there is to refuse it.
installPlan :: Found -> Either (NonEmpty Refusal) Plan
installPlan found = maybe (Right (Plan storeDir steps)) Left (nonEmpty refusals)
  where
    storeDir = foundStoreDir found
    everyUser = foundEveryUser found == HasEveryUser
    steps = case foundRoot found of
      NoRoot -> [MakeStoreRoot storeDir]
      RootOpen volume -> [ProtectStoreRoot storeDir volume]
      RootProtected -> []
      RootRefused _ -> []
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
  where
    keepers = "you, SYSTEM and Administrators"

-- | Why an install of a store is refused.
refusalText :: Refusal -> Text
refusalText = \case
  InstalledForEveryUser ->
    "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with "
      <> scriptUninstall
      <> " -Daemon, from an elevated PowerShell, before setting up a store of your own"
  StoreUntrusted why -> why

-- | What a plan with no step says.
nothingLines :: Plan -> [Text]
nothingLines plan = [rootOf (plannedStoreDir plan) <> " already has the access list of your store; nothing was changed."]

-- | The plan as it is shown before it is carried out.
questionLines :: Plan -> [Text]
questionLines plan = "This sets up the store:" : map (("  " <>) . describeStep) (planSteps plan)

-- | What a run that did every step says.
finishedLines :: Plan -> [Text]
finishedLines plan = [rootOf (plannedStoreDir plan) <> " is ready for your store."]
