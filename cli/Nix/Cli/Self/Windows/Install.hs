{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix self install --store-only@ on a Windows machine: the look at
-- it, which answers what "Nix.Cli.Self.Windows.InstallPlan" plans by, and the
-- doing of each step.
module Nix.Cli.Self.Windows.Install
  ( thisMachine,

    -- * A machine at places of its own
    Places (..),
    machineAt,
  )
where

import Control.Exception (IOException, catch, displayException, throwIO, try)
import Control.Monad (unless)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Self.Plan (EveryUser)
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.Windows (everyUserMarks, storeDirectory)
import Nix.Cli.Self.Windows.InstallPlan (Found (..), RootFound (..), Step (..), absentRootText, ownStoreText)
import Nix.Store.Access (DirAccess (..), OwnStoreCheck (..), checkOwnStore, createDirectoryWith, mountedVolumeAt, ownStoreRootProtected, protectOwnStoreRoot)
import System.FilePath (takeDirectory)
import System.IO.Error (isAlreadyExistsError)

-- | Where the store is, and whether the machine has a mark of an install for
-- every user.
data Places = Places
  { placeStoreDir :: !FilePath,
    placeEveryUser :: !(IO EveryUser)
  }

-- | This machine.
thisMachine :: Machine () Found Step
thisMachine = machineAt (Places storeDirectory everyUserMarks)

-- | The store at the places given.  Nothing is held: a step judges what is
-- there again before it writes.
machineAt :: Places -> Machine () Found Step
machineAt places =
  Machine
    { machineLook = \() -> look places,
      machineHold = pure (Right ()),
      machinePerform = \step ->
        try (runExceptT (perform step)) >>= \case
          Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
          Right done -> pure done,
      machineLetGo = pure ()
    }

look :: Places -> IO Found
look places = do
  everyUser <- placeEveryUser places
  found <-
    checkOwnStore storeDir >>= \case
      NotOwnStore refusal -> pure (RootRefused refusal)
      NoRootThere -> pure NoRoot
      OwnStore -> do
        protected <- ownStoreRootProtected storeDir
        if protected then pure RootProtected else RootOpen <$> mountedVolumeAt root
  pure Found {foundStoreDir = storeDir, foundEveryUser = everyUser, foundRoot = found}
  where
    storeDir = placeStoreDir places
    root = takeDirectory storeDir

perform :: Step -> ExceptT Text IO ()
perform = \case
  MakeStoreRoot storeDir -> do
    -- The one call that creates the root gives it its list.  Something else
    -- may have made it first, so what is there is judged all the same.
    liftIO $
      createDirectoryWith StateAccess (takeDirectory storeDir)
        `catch` \failure -> unless (isAlreadyExistsError failure) (throwIO failure)
    mounted <- liftIO (mountedVolumeAt (takeDirectory storeDir))
    putRight storeDir mounted
  ProtectStoreRoot storeDir mounted -> putRight storeDir mounted

-- | Give the store's root its list, where it is this user's and does not
-- have it: judge, write, read back and judge again.
putRight :: FilePath -> Maybe FilePath -> ExceptT Text IO ()
putRight storeDir mounted = do
  judge
  protected <- liftIO (ownStoreRootProtected storeDir)
  unless protected $ do
    liftIO (protectOwnStoreRoot mounted storeDir)
    written <- liftIO (ownStoreRootProtected storeDir)
    unless written $
      throwError ("the permissions set on " <> T.pack (takeDirectory storeDir) <> " did not take effect")
    judge
  where
    judge =
      liftIO (checkOwnStore storeDir) >>= \case
        OwnStore -> pure ()
        NoRootThere -> throwError (absentRootText storeDir)
        NotOwnStore refusal -> throwError (ownStoreText storeDir refusal)
