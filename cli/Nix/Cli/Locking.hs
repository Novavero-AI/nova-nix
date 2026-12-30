-- | The command line's flags that say how a flake's inputs are locked and
-- what becomes of its lock file, and what they mean for each command.
--
-- A flag is kept as it was given, since reading a reference or a file takes
-- the disk ("Command.Locking").  Everything that can be said of the flags
-- without it is said here.
module Nix.Cli.Locking
  ( -- * The flags
    LockFlag (..),
    lockFlag,

    -- * What they mean
    Locker (..),
    withLockSettings,
    lockUse,
    overriddenInput,
    updatedInputs,
  )
where

import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import Nix.Config (NixConfig (..))
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Flake.Lock (DirtyLocks (..), InputName, InputPath (..), inputPathText, parseInputPath)
import Nix.Flake.Lock.Plan (LockChanges (..), LockCommit (..), LockUse (..), LockWriting (..), UnlockedLock (..))
import Nix.Flake.Lock.Walk (UpdatedInputs (..))
import System.OsPath (OsPath)

-- ---------------------------------------------------------------------------
-- The flags
-- ---------------------------------------------------------------------------

-- | A flag about a flake's lock file, its values as the command line spells
-- them.
data LockFlag
  = -- | @--override-input PATH REF@: the input at a path comes from another
    -- reference.
    OverrideInput !String !String
  | -- | @--reference-lock-file FILE@: the file is read in place of the lock
    -- file the flake has.
    ReferenceLockFile !FilePath
  | -- | @--output-lock-file FILE@: the lock file is written there.
    OutputLockFile !FilePath
  | -- | @--no-update-lock-file@: the flake's lock file must not have to
    -- change.
    NoUpdateLockFile
  | -- | @--no-write-lock-file@: the lock file is used and not written.
    NoWriteLockFile
  | -- | @--commit-lock-file@: a lock file that is written is committed.
    CommitLockFile
  | -- | @--allow-dirty-locks@ and @--no-allow-dirty-locks@: the setting of
    -- that name, whether a lock file may hold an input that is not locked but
    -- that a NAR hash checks ('withLockSettings').
    SetDirtyLocks !DirtyLocks
  deriving (Eq, Show)

-- | The flag at the head of the arguments, where it is one of these and the
-- command takes it: with the arguments after it, or refused where it is short
-- of a value.
lockFlag :: Locker -> [String] -> Maybe (Either String (LockFlag, [String]))
lockFlag locker arguments = case arguments of
  "--override-input" : path : ref : rest -> given (OverrideInput path ref) rest
  "--override-input" : _ -> Just (Left "--override-input requires an input path and a flake reference")
  "--reference-lock-file" : file : rest -> given (ReferenceLockFile file) rest
  "--output-lock-file" : file : rest -> given (OutputLockFile file) rest
  "--no-update-lock-file" : rest -> given NoUpdateLockFile rest
  "--no-write-lock-file" : rest -> given NoWriteLockFile rest
  "--commit-lock-file" : rest -> given CommitLockFile rest
  "--allow-dirty-locks" : rest -> given (SetDirtyLocks AllowDirtyLocks) rest
  "--no-allow-dirty-locks" : rest -> given (SetDirtyLocks RefuseDirtyLocks) rest
  [flag] | flag `elem` ["--reference-lock-file", "--output-lock-file"] -> Just (Left (flag ++ " requires a value"))
  _ -> Nothing
  where
    given flag rest
      | locker `takes` flag = Just (Right (flag, rest))
      | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- What they mean
-- ---------------------------------------------------------------------------

-- | What a command locks a flake for.
data Locker
  = -- | To have its lock file complete, as @flake lock@ does.
    LocksInputs
  | -- | To have its inputs locked anew, as @flake update@ does.
    UpdatesInputs
  | -- | To use it, as every other command does.
    UsesFlake
  deriving (Eq, Show, Enum, Bounded)

-- | Whether a command takes a flag.  One that is there to write the lock file
-- has no use for one that keeps it from being written.
takes :: Locker -> LockFlag -> Bool
takes locker flag = case (locker, flag) of
  (UsesFlake, _) -> True
  (_, NoWriteLockFile) -> False
  (UpdatesInputs, NoUpdateLockFile) -> False
  _ -> True

-- | A configuration with the flags that set a setting applied over it, the
-- last one standing.  The settings that a flake asks for and the user takes
-- come after these, as after every flag that sets one.
withLockSettings :: [LockFlag] -> NixConfig -> NixConfig
withLockSettings flags config =
  config {ncAllowDirtyLocks = maybe (ncAllowDirtyLocks config) (== AllowDirtyLocks) (listToMaybe (reverse [given | SetDirtyLocks given <- flags]))}

-- | What a command lets become of a lock file, given its flags and the file
-- 'OutputLockFile' names, if one was given.  An override makes a lock file
-- that the flake does not say, so a command that only uses the flake writes
-- none then.
lockUse :: NixConfig -> Locker -> [LockFlag] -> Maybe OsPath -> LockUse
lockUse config locker flags output =
  LockUse
    { luWriting = if locker == UsesFlake && any keepsUnwritten flags then KeepsInMemory else WritesLock,
      luOutput = output,
      luChanges = if NoUpdateLockFile `elem` flags then RefusesChanges else AllowsChanges,
      luUnlocked = case locker of
        LocksInputs -> RefusesUnlocked
        _
          | ncWarnDirty config -> WarnsOfUnlocked
          | otherwise -> SilentOfUnlocked,
      luDirtyLocks = if ncAllowDirtyLocks config then AllowDirtyLocks else RefuseDirtyLocks,
      luCommit = if CommitLockFile `elem` flags then CommitsLock (ncCommitLockFileSummary config) else LeavesUncommitted
    }
  where
    keepsUnwritten flag = case flag of
      OverrideInput _ _ -> True
      NoWriteLockFile -> True
      _ -> False

-- | The input that 'OverrideInput' names.
overriddenInput :: ByteString -> Either Text (NonEmpty InputName)
overriddenInput = inputNamed "--override-input was passed a zero-length input path, which would refer to the flake itself, not an input"

-- | The input a path names, refused in the words given where it is empty.
inputNamed :: Text -> ByteString -> Either Text (NonEmpty InputName)
inputNamed whenEmpty given = do
  InputPath names <- parseInputPath given
  maybe (Left whenEmpty) Right (nonEmpty names)

-- | The inputs that the arguments of @flake update@ name, every one where
-- there are none, with what is to be warned of before that is used or
-- refused.
updatedInputs :: [ByteString] -> ([Text], Either Text UpdatedInputs)
updatedInputs [] = ([], Right EveryInput)
updatedInputs arguments = go Set.empty arguments
  where
    go named [] = ([], Right (TheseInputs named))
    go named (given : rest) = case inputNamed "input path to be updated cannot be zero-length; it would refer to the flake itself, not an input" given of
      Left refusal -> ([takenForFlake (bytesToTextLossy given)], Left refusal)
      Right path -> case go (Set.insert path named) rest of
        (warnings, outcome) -> ([twice path | Set.member path named] ++ warnings, outcome)
    takenForFlake given = "Invalid flake input '" <> given <> "'. To update a specific flake, use 'nova-nix flake update --flake " <> given <> "' instead."
    twice path = "Input '" <> inputPathText (InputPath (toList path)) <> "' was specified multiple times. You may have done this by accident."
