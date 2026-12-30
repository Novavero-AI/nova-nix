{-# LANGUAGE LambdaCase #-}

-- | Locking a flake as a command's flags say ("Nix.Cli.Locking"): reading
-- the references and the files they name, and doing with the lock file what
-- they let happen.
module Command.Locking
  ( LockOptions,
    readLockFlags,
    updating,
    readWholeFlake,
    lockFlakeWith,
    acceptedLocks,
  )
where

import Command.NamedFlake (NamedFlake (..), readNamedFlake, registriesFor)
import Command.Session (bytesHostPath, cliLogger, commandLineBytes, failError)
import Control.Monad (unless, when, (>=>))
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Set as Set
import Nix.Cli.Locking (LockFlag (..), Locker, lockUse, overriddenInput)
import Nix.Config (NixConfig (..))
import Nix.Eval (MonadEval (..), inputStep)
import Nix.Eval.IO (EvalIO, sessionStoreDirectory, wrapIO)
import Nix.Eval.SourceError (SourceAccess (..), sourceErrorMessage)
import Nix.Eval.Types (bytesToTextLossy)
import Nix.Flake.Callable (CallableFlake, FlakeStanding (..), LockTerms (..), lockedFlake)
import Nix.Flake.Directory (FlakeSearch (..))
import Nix.Flake.Lock (DirtyLocks, InputName, LockFile, emptyLockFile, readLockFile)
import Nix.Flake.Lock.Plan (LockPlan (..), LockUse (..), LockedFlake (..), planLock)
import Nix.Flake.Lock.Walk (LockRequest (..), UnlockedInputs (..), UpdatedInputs (..))
import Nix.Flake.Lock.Write (carryOut, hostLockWriter, inStoreDirectory, lockPlace)
import Nix.Flake.Open (OpenFlake, flakeLock)
import Nix.Flake.Ref (FlakeRef)
import Nix.Flake.Registry (RegistryUse (..))
import Nix.HostPath (absolutePath, hostPathText)
import Nix.Logger (logWarning)
import qualified System.Directory.OsPath as OsDir
import qualified System.File.OsPath as OsFile
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.OsPath (OsPath)

-- | What a command's flags ask of the locking of a flake, the references and
-- the files they name read as such.
data LockOptions = LockOptions
  { loLocker :: !Locker,
    loFlags :: ![LockFlag],
    loUpdates :: !UpdatedInputs,
    loOverrides :: !(Map (NonEmpty InputName) FlakeRef),
    -- | The lock file that is read in place of the one the flake has.
    loReference :: !(Maybe OsPath),
    -- | The file the lock file is written to in place of the flake's own.
    loOutput :: !(Maybe OsPath)
  }

-- | Read a command's locking flags, the last of those that say one thing
-- standing.  A reference is read against the working directory, and the lock
-- file that is read is named by its whole path, as upstream names it.
readLockFlags :: NixConfig -> Locker -> [LockFlag] -> IO LockOptions
readLockFlags config locker flags =
  LockOptions locker flags (TheseInputs Set.empty) . Map.fromList
    <$> sequence [(,) <$> overridden path <*> replacement ref | OverrideInput path ref <- flags]
    <*> (lastFile "--reference-lock-file" [file | ReferenceLockFile file <- flags] >>= traverse wholePath)
    <*> lastFile "--output-lock-file" [file | OutputLockFile file <- flags]
  where
    overridden path = commandLineBytes "--override-input" path >>= either failError pure . overriddenInput
    replacement ref = nfReference <$> readWholeFlake config TakeAsGiven ref
    lastFile flag files = traverse (commandLineBytes flag >=> bytesHostPath) (listToMaybe (reverse files))
    wholePath file = (`absolutePath` file) <$> OsDir.getCurrentDirectory

-- | The same with inputs that do not keep their entries.
updating :: UpdatedInputs -> LockOptions -> LockOptions
updating updates options = options {loUpdates = updates}

-- | Read an argument that names a flake, and nothing in it.
readWholeFlake :: NixConfig -> FlakeSearch -> String -> IO NamedFlake
readWholeFlake config search given = do
  bytes <- commandLineBytes "the flake reference" given
  (named, fragment) <- readNamedFlake config search bytes
  unless (BS.null fragment) $
    failError ("unexpected fragment '" <> bytesToTextLossy fragment <> "' in flake reference '" <> bytesToTextLossy bytes <> "'")
  pure named

-- | Which lock files count as locked under a command's options.
acceptedLocks :: NixConfig -> LockOptions -> DirtyLocks
acceptedLocks config options = luDirtyLocks (lockUse config (loLocker options) (loFlags options) Nothing)

-- | Lock an open flake as a command's options say, under the configuration
-- the command goes on with, and write its lock file, commit it or refuse to.
-- What changes in it is said first.
lockFlakeWith :: NixConfig -> LockOptions -> NamedFlake -> OpenFlake -> EvalIO CallableFlake
lockFlakeWith config options named flake = do
  registries <- registriesFor FlagsAndGlobal <$> evalPolicy
  lockedFlake (LockTerms registries request held settle) shown flake
  where
    shown = nfShown named
    request = LockRequest (loOverrides options) (loUpdates options) LockUnlocked
    use = lockUse config (loLocker options) (loFlags options) (loOutput options)
    held location = do
      when (isJust (loReference options) && not (ncAllowDirty config)) $
        throwEvalError "reference lock file was provided, but the `allow-dirty` setting is set to false"
      maybe (flakeLock location) referenceLock (loReference options)
    settle old new = do
      ctx <- inputStep pure
      storeDir <- sessionStoreDirectory
      place <- wrapIO (lockPlace OsDir.doesPathExist (inStoreDirectory storeDir) ctx (nfReference named))
      plan <- inputStep (const (planLock ctx use (LockedFlake shown place) old new))
      wrapIO (cliLogger >>= \logger -> carryOut (hostLockWriter (logWarning logger)) new plan) >>= either throwEvalError pure
      pure (standingAfter plan)

-- | The lock file at a path, that of a flake with no inputs where there is
-- none.
referenceLock :: OsPath -> EvalIO LockFile
referenceLock path =
  wrapIO (tryIOError (OsFile.readFile' path)) >>= \case
    Right bytes -> inputStep (\ctx -> readLockFile ctx shown bytes)
    Left failure
      | isDoesNotExistError failure -> pure emptyLockFile
      | otherwise -> throwEvalError (sourceErrorMessage ReadFile shown failure)
  where
    shown = hostPathText path

-- | What a flake is once a plan for its lock file is carried out.  One whose
-- lock file is written is still what was fetched, and one that is not written
-- for an input that is not locked counts as no change, as upstream has both.
standingAfter :: LockPlan -> FlakeStanding
standingAfter = \case
  UseChanged _ -> WithOtherLock
  LeaveLock -> AsFetched
  UseUnlocked _ -> AsFetched
  WriteOutput _ -> AsFetched
  WriteLock {} -> AsFetched
