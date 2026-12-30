-- | What becomes of the lock file a flake's inputs came to: whether it is
-- written, and where, or only used, or refused, and what is said of it.
--
-- Deciding that takes no file: 'planLock' is given what the command lets
-- happen and what is on disk, and says what is to be done.
module Nix.Flake.Lock.Plan
  ( -- * What a command lets happen
    LockUse (..),
    LockWriting (..),
    LockChanges (..),
    UnlockedLock (..),
    LockCommit (..),

    -- * Where the lock file is
    LockedFlake (..),
    LockPlace (..),
    LockTree (..),
    LockPresence (..),

    -- * The plan
    LockPlan (..),
    planLock,
    usedInMemory,
  )
where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Fetch.Input (InputContext)
import Nix.Fetch.Url (Checked, bytesToTextLossy, refuse)
import Nix.Flake.Lock (DirtyLocks (..), LockFile, lockFileDiff, unlockedInput)
import Nix.Flake.Ref (flakeRefToString)
import Nix.HostPath (hostPathText)
import Nix.Logger (EscapeFilter (..), filterLogLine)
import System.OsPath (OsPath)

-- ---------------------------------------------------------------------------
-- What a command lets happen
-- ---------------------------------------------------------------------------

-- | What a command lets become of a lock file.
data LockUse = LockUse
  { luWriting :: !LockWriting,
    -- | A file to write the lock file to in place of the flake's own, even
    -- when it is the one the flake has.
    luOutput :: !(Maybe OsPath),
    luChanges :: !LockChanges,
    luUnlocked :: !UnlockedLock,
    luDirtyLocks :: !DirtyLocks,
    luCommit :: !LockCommit
  }
  deriving (Eq, Show)

-- | Whether a lock file is written.
data LockWriting = WritesLock | KeepsInMemory
  deriving (Eq, Show)

-- | Whether a flake's lock file may have to change.
data LockChanges = AllowsChanges | RefusesChanges
  deriving (Eq, Show)

-- | What is made of a lock file with an input that is not locked, which is
-- not written.
data UnlockedLock = RefusesUnlocked | WarnsOfUnlocked | SilentOfUnlocked
  deriving (Eq, Show)

-- | Whether the flake's lock file is committed once it is written, and the
-- summary of the commit, empty for one that says what was done.
data LockCommit = LeavesUncommitted | CommitsLock !ByteString
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Where the lock file is
-- ---------------------------------------------------------------------------

-- | The flake whose lock file it is.
data LockedFlake = LockedFlake
  { -- | Its reference, as messages call it.
    lfShown :: !Text,
    -- | Where its lock file is on disk, for a flake whose directory can be
    -- written to.
    lfPlace :: !(Maybe LockPlace)
  }
  deriving (Eq, Show)

-- | A lock file's place on disk.
data LockPlace = LockPlace
  { lpPath :: !OsPath,
    lpTree :: !LockTree,
    -- | Its path in that tree, as Git writes one.
    lpInTree :: !Text,
    lpPresence :: !LockPresence
  }
  deriving (Eq, Show)

-- | The tree on disk that a flake is in.
data LockTree
  = -- | A directory.
    PlainTree
  | -- | The Git work tree at a path, whose files count once Git tracks them.
    GitWorkTree !OsPath
  deriving (Eq, Show)

-- | Whether a file is there.
data LockPresence = LockIsThere | LockIsMissing
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | What is to become of a lock file.
data LockPlan
  = -- | Nothing: it is the one the flake has.
    LeaveLock
  | -- | It is only used, with a warning that says what changed.  The flake
    -- is then not what its tree's revision holds.
    UseChanged !Text
  | -- | It is only used, since it has an input that is not locked, with a
    -- warning where one is wanted.
    UseUnlocked !(Maybe Text)
  | -- | It is written to the file that was asked for.
    WriteOutput !OsPath
  | -- | It is written to the flake's directory, once what changed has been
    -- warned of, and committed with a message where that was asked for.
    WriteLock !LockPlace !Text !(Maybe ByteString)
  deriving (Eq, Show)

-- | What is to become of the lock file a flake's inputs came to, given the
-- one the flake has, or why nothing can.
planLock :: InputContext -> LockUse -> LockedFlake -> LockFile -> LockFile -> Checked LockPlan
planLock ctx use flake held lock
  | lock == held && isNothing (luOutput use) = pure LeaveLock
  | luWriting use == KeepsInMemory = UseChanged <$> notWritten ctx (lfShown flake) held lock
  | otherwise = do
      destination <- maybe (refuse ("cannot write modified lock file of flake " <> shown <> " (use '--no-write-lock-file' to ignore)")) pure (writtenTo use flake)
      unlockedInput ctx (luDirtyLocks use) lock >>= maybe (written destination) unlocked
  where
    shown = "'" <> lfShown flake <> "'"
    changes = lockFileDiff ctx held lock
    unlocked ref = do
      input <- bytesToTextLossy <$> flakeRefToString ctx ref
      let because = " lock file of flake " <> shown <> " because it has an unlocked input ('" <> input <> "')"
      case luUnlocked use of
        RefusesUnlocked -> refuse ("Not writing" <> because <> ". Use '--allow-dirty-locks' to allow this anyway.")
        WarnsOfUnlocked -> pure (UseUnlocked (Just ("not writing" <> because)))
        SilentOfUnlocked -> pure (UseUnlocked Nothing)
    written destination
      | luChanges use == RefusesChanges =
          refuse ("flake " <> shown <> " requires lock file changes but they're not allowed due to '--no-update-lock-file'")
      | otherwise = case (destination, luCommit use) of
          (ToOutput _, CommitsLock _) -> refuse "'--commit-lock-file' and '--output-lock-file' are incompatible"
          (ToOutput path, LeavesUncommitted) -> pure (WriteOutput path)
          (ToFlake place, commit) -> writeLock place commit <$> changes

-- | What 'planLock' comes to where a lock file is only ever used, given the
-- flake as messages call it, the lock file it has and the one its inputs came
-- to: the warning of 'UseChanged', with which the flake is not what its tree's
-- revision holds, or nothing where the two are the same.
usedInMemory :: InputContext -> Text -> LockFile -> LockFile -> Checked (Maybe Text)
usedInMemory ctx shown held lock
  | lock == held = pure Nothing
  | otherwise = Just <$> notWritten ctx shown held lock

-- | The warning of a lock file that is only used, given the flake as messages
-- call it, the lock file it has and the one its inputs came to.
notWritten :: InputContext -> Text -> LockFile -> LockFile -> Checked Text
notWritten ctx shown held lock = (("not writing modified lock file of flake '" <> shown <> "':\n") <>) . T.stripEnd <$> lockFileDiff ctx held lock

-- | Where a lock file is to be written.
data Destination = ToOutput !OsPath | ToFlake !LockPlace

-- | Where the lock file of a flake is to be written, if there is a place.
writtenTo :: LockUse -> LockedFlake -> Maybe Destination
writtenTo use flake = (ToOutput <$> luOutput use) <|> (ToFlake <$> lfPlace flake)

-- | The writing of a flake's lock file, given what changed in it.
writeLock :: LockPlace -> LockCommit -> Text -> LockPlan
writeLock place commit changes = WriteLock place warning message
  where
    shownPath = "\"" <> hostPathText (lpPath place) <> "\""
    listed = T.stripEnd changes
    (warning, done) = case lpPresence place of
      LockIsMissing -> ("creating lock file " <> shownPath <> ": \n" <> listed, "Add")
      LockIsThere
        | T.null listed -> ("updating lock file " <> shownPath, "Update")
        | otherwise -> ("updating lock file " <> shownPath <> ":\n" <> listed, "Update")
    message = case commit of
      LeavesUncommitted -> Nothing
      CommitsLock summary ->
        Just ((if BS.null summary then TE.encodeUtf8 (lpInTree place <> ": " <> done) else summary) <> "\n\nFlake lock file updates:\n\n" <> uncoloured changes)
    uncoloured = filterLogLine DropEscapes . TE.encodeUtf8
