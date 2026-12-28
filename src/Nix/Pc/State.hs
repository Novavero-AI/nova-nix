-- | What nova-nix records of a PC: the generations made, what each item it
-- holds was before nova-nix first set it, and the change under way.
--
-- The record is one file, which is only ever replaced whole.  A change is
-- written into it, step by step with the old and the new state of each, before
-- any of it is made, and the record that replaces it when all is done no
-- longer has it.  So the record says at every moment whether a change is under
-- way, and what takes it back.
module Nix.Pc.State
  ( -- * The record
    State (..),
    GenerationMade (..),
    emptyState,
    holdsSettings,

    -- * What nova-nix holds
    Held (..),
    HeldFile (..),
    OriginalFile (..),
    HeldValue (..),
    HeldPath (..),
    OriginalEntry (..),
    nothingHeld,
    heldItems,
    keptOriginals,

    -- * A change under way
    Pending (..),
    Step (..),
    FileState (..),
    stepItems,
    fileContents,

    -- * Names of contents
    ContentHash (..),
    KeptName (..),

    -- * What items are in
    Container (..),
    itemContainers,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Word (Word64)
import Nix.Pc.PathList (PathEdit (..), PathEntry)
import Nix.Pc.Plan (About, Item (..))
import Nix.Pc.ProfilePath (ProfilePath, foldersAbove)
import Nix.Pc.Registry (RegistryKey, RegistryPlace, RegistryValue, enclosingKeys, pathPlace, placeKey)
import Nix.Profile.Generation (EpochSeconds, GenerationNumber)

-- ---------------------------------------------------------------------------
-- The record
-- ---------------------------------------------------------------------------

-- | All that is recorded of one user's settings on a PC.
data State = State
  { -- | How many changes were begun, which gives each file one keeps a name
    -- of its own.
    stateRun :: !Word64,
    -- | The generation in force, if one is.
    stateCurrent :: !(Maybe GenerationNumber),
    -- | The generations made, the oldest first.
    stateGenerations :: ![GenerationMade],
    -- | What nova-nix holds.
    stateHeld :: !Held,
    -- | The registry keys and folders that nova-nix made and that a held item
    -- is in.
    stateMade :: !(Set Container),
    -- | The change under way, which a run that was stopped leaves.
    statePending :: !(Maybe Pending)
  }
  deriving (Eq, Show)

-- | A generation and when it was made.
data GenerationMade = GenerationMade
  { madeNumber :: !GenerationNumber,
    madeTime :: !EpochSeconds
  }
  deriving (Eq, Show)

-- | The record of a PC that nova-nix has set nothing on.
emptyState :: State
emptyState = State 0 Nothing [] nothingHeld Set.empty Nothing

-- | Whether a record holds a setting, or a change under way, which may have
-- set one.
holdsSettings :: State -> Bool
holdsSettings state = not (null (heldItems (stateHeld state))) || isJust (statePending state)

-- ---------------------------------------------------------------------------
-- What nova-nix holds
-- ---------------------------------------------------------------------------

-- | The items nova-nix set, each with what it was before nova-nix first set
-- it, which stays recorded until the item is given back, and with what
-- nova-nix wrote last.
data Held = Held
  { heldFiles :: !(Map ProfilePath HeldFile),
    heldValues :: !(Map RegistryPlace HeldValue),
    -- | The user's @PATH@, while nova-nix holds an entry in it.
    heldPath :: !(Maybe HeldPath)
  }
  deriving (Eq, Show)

-- | A file nova-nix holds: what was there, and the contents it has now.
data HeldFile = HeldFile !OriginalFile !ContentHash
  deriving (Eq, Show)

-- | What was at a file's path before nova-nix first set it.
data OriginalFile
  = -- | No file.
    NoOriginal
  | -- | A file with the contents the plan asks for, which nova-nix left where
    -- it is.
    OriginalInPlace
  | -- | A file that nova-nix keeps under another name, with these contents,
    -- which are never the ones nova-nix wrote last.
    OriginalKept !KeptName !ContentHash
  deriving (Eq, Show)

-- | A registry value nova-nix holds.
data HeldValue = HeldValue
  { -- | The value that was there, if there was one.
    valueOriginal :: !(Maybe RegistryValue),
    valueWritten :: !RegistryValue,
    valueAbout :: !About
  }
  deriving (Eq, Show)

-- | The user's @PATH@, while nova-nix holds an entry in it.
data HeldPath = HeldPath
  { -- | The whole value before nova-nix first set an entry, if there was one.
    pathBefore :: !(Maybe RegistryValue),
    -- | The entries held, each with whether nova-nix added it.
    pathEntries :: !(Map PathEntry OriginalEntry)
  }
  deriving (Eq, Show)

-- | Whether an entry was in the @PATH@ before nova-nix first set it.
data OriginalEntry
  = EntryWasThere
  | EntryAdded
  deriving (Eq, Show)

-- | No item at all.
nothingHeld :: Held
nothingHeld = Held Map.empty Map.empty Nothing

-- | The items held.
heldItems :: Held -> [Item]
heldItems held =
  map FileItem (Map.keys (heldFiles held))
    <> map ValueItem (Map.keys (heldValues held))
    <> maybe [] (map EntryItem . Map.keys . pathEntries) (heldPath held)

-- | The names of the files that are kept to be given back, each with the
-- contents its file had then.
keptOriginals :: Held -> Map KeptName ContentHash
keptOriginals held = Map.fromList [(name, contents) | HeldFile (OriginalKept name contents) _ <- Map.elems (heldFiles held)]

-- ---------------------------------------------------------------------------
-- A change under way
-- ---------------------------------------------------------------------------

-- | A change, as it is recorded before any of it is made.
data Pending = Pending
  { -- | The steps, in the order they are made.
    pendingSteps :: ![Step],
    -- | The registry keys and folders that were not there and the steps make.
    pendingMade :: !(Set Container)
  }
  deriving (Eq, Show)

-- | A step of a change: an item, its old state and its new one, which
-- differ.
data Step
  = FileStep !ProfilePath !FileState !FileState
  | ValueStep !RegistryPlace !(Maybe RegistryValue) !(Maybe RegistryValue) !About
  | -- | The whole of the user's @PATH@ and the entries that differ.  Where
    -- another program has changed it since, only the entries are taken back.
    PathStep !(Maybe RegistryValue) !(Maybe RegistryValue) !PathEdit
  deriving (Eq, Show)

-- | What is at a file's path.  A file of the user's is known by itself and
-- not by its contents alone: while it is not at its path it is kept under
-- another name, and it goes back by being renamed, with the times it was made
-- and written, its access list and all else that a copy would lose.
data FileState
  = -- | Nothing.
    NoFile
  | -- | A file with these contents, which nova-nix writes.
    OurFile !ContentHash
  | -- | The user's file, with the name that keeps it.
    TheirFile !KeptName !ContentHash
  deriving (Eq, Show)

-- | The items a step changes.
stepItems :: Step -> [Item]
stepItems step = case step of
  FileStep path _ _ -> [FileItem path]
  ValueStep place _ _ _ -> [ValueItem place]
  PathStep _ _ (PathEdit added removed) -> map EntryItem (added <> removed)

-- | The contents of the file a state has, if it has one.
fileContents :: FileState -> Maybe ContentHash
fileContents state = case state of
  NoFile -> Nothing
  OurFile contents -> Just contents
  TheirFile _ contents -> Just contents

-- | The SHA-256 of a file's contents, in hex.
newtype ContentHash = ContentHash Text
  deriving (Eq, Ord, Show)

-- | The name that keeps a file of the user's while it is not at its path.
newtype KeptName = KeptName Text
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- What items are in
-- ---------------------------------------------------------------------------

-- | What an item is in, and what nova-nix makes where it is not there.  Each
-- is before what is in it.
data Container
  = KeyContainer !RegistryKey
  | FolderContainer !ProfilePath
  deriving (Eq, Ord, Show)

-- | What an item is in, the outermost first.
itemContainers :: Item -> [Container]
itemContainers item = case item of
  FileItem path -> map FolderContainer (foldersAbove path)
  ValueItem place -> keysOf place
  EntryItem _ -> keysOf pathPlace
  where
    keysOf = map KeyContainer . enclosingKeys . placeKey
