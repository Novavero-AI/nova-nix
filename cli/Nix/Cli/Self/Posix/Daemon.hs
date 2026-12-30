{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self uninstall --daemon@ on Linux and macOS: the look at the
-- machine, which answers what "Nix.Cli.Self.Posix.DaemonPlan" plans by, and
-- the doing of each step.  All of it is root's but the removal of the user's
-- own state, so a process of another user's starts one of root's, which
-- shows the plan, asks and does it.
module Nix.Cli.Self.Posix.Daemon
  ( userPart,
    rootPart,
    removingCopy,

    -- * What @self install --daemon@ does too

    -- ("Nix.Cli.Self.Posix.DaemonInstall")
    rootAlone,

    -- * A machine at places of its own
    Places (..),
    look,
    perform,
  )
where

import Control.Exception (finally, onException, try)
import Control.Monad (join, mfilter, when)
import Data.Bifunctor (first)
import Data.Foldable (sequenceA_)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (toList)
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import qualified Nix.Cli.Daemon.Posix as Daemon
import qualified Nix.Cli.Daemon.Posix.Host as Host
import qualified Nix.Cli.Daemon.Posix.Plan as DaemonPlan
import Nix.Cli.Exchange (programEntry)
import Nix.Cli.Self.Plan (Prepared (..), StoreFate (..), refusedWith)
import qualified Nix.Cli.Self.Posix as OneUser
import Nix.Cli.Self.Posix.DaemonPlan (FileFound (..), Found (..), StateBy (..), Step (..), SystemFile (..), VolumeFound (..), everyUserInstall, fileFound, rootPlan, rootSelfPlan, systemFile, systemLines)
import Nix.Cli.Self.Posix.Files (attempt, kindAt, statusAt)
import qualified Nix.Cli.Self.Posix.Volume as Volume
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.UserState (leftInPlace)
import Nix.Profile.Generation (Changes (..))
import Nix.Store.Tree (removalFailureMessage, removeTree)
import Nix.Store.TreeWalk (TreeKind (..))
import qualified System.Directory as Dir
import System.Environment (getArgs, getExecutablePath)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Info (os)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Process as Process
import qualified System.Posix.Temp as Temp
import System.Posix.Types (UserID)
import System.Posix.User (getEffectiveUserID)

-- | Where the parts of an install for every user are.
data Places = Places
  { placeDaemon :: !Host.Places,
    -- | The store's volume, where the system keeps the store on one.
    placeVolume :: !(Maybe Volume.System),
    -- | Whether a path is no link, and root alone can change it and every
    -- folder above it.
    placeRootAlone :: !(FilePath -> IO Bool)
  }

thisPlaces :: (Text -> IO ()) -> Places
thisPlaces say =
  Places
    { placeDaemon = daemon,
      -- An install for every user is what goes, so its marks refuse nothing.
      placeVolume = if os == "darwin" then Just (Volume.macSystem say) {Volume.systemEveryUser = []} else Nothing,
      placeRootAlone = rootAlone daemon
    }
  where
    daemon = Daemon.thisMachine say

-- | Whether a path is no link, and root alone can change it and every folder
-- above it.
rootAlone :: Host.Places -> FilePath -> IO Bool
rootAlone daemon path = do
  link <- (== Just TreeLink) <$> kindAt path
  if link then pure False else null <$> Daemon.openToOthers daemon False path

-- | What a process of a user who is not root does: start root's with the
-- arguments it was given and the user's id, and once that one has removed the
-- store, remove what is the user's own.  A volume that goes would take the
-- program of the process that waits for that with it, so a copy waits.
userPart :: StoreFate -> Changes -> (Text -> IO ()) -> IO (Either Text ())
userPart fate changes say =
  OneUser.thisPlaces say >>= \case
    Left why -> pure (Left why)
    Right own -> do
      let places = thisPlaces say
          installed = installedProgram places
          common = OneUser.placeCommon own
      onVolume <- runsFromVolume places
      copy <- isJust <$> copyFolder
      left <- attempt . when (removes && onVolume && not copy) $ Dir.getTemporaryDirectory >>= leaveVolume []
      -- The user's other processes can change a copy, so root runs the
      -- installed program where there is one.
      there <- Dir.doesFileExist installed
      user <- getEffectiveUserID
      arguments <- getArgs
      ran <- case left of
        Left why -> pure (Left why)
        Right () -> OneUser.runAsRoot (if copy && there then common {OneUser.placeProgram = installed} else common) (arguments <> ["--owner", show user])
      case ran of
        Right ()
          | removes ->
              storeGone places user >>= \case
                Right True -> Right <$> OneUser.userState say own
                Right False -> pure (Right ())
                Left why -> Right <$> say ("The profiles, fetches and downloads nova-nix keeps for you are left, since the store's volume was not looked for: " <> why)
        done -> pure done
  where
    removes = fate == RemoveStore && changes == MakeChanges

-- | Whether no store is left, on a volume that is not mounted neither.
storeGone :: Places -> UserID -> IO (Either Text Bool)
storeGone places user = do
  store <- statusAt (DaemonPlan.storeIn (Host.placeNix (placeDaemon places)))
  case placeVolume places of
    _ | isJust store -> pure (Right False)
    Nothing -> pure (Right True)
    Just volume -> fmap (null . Volumes.factVolumes) <$> Volume.lookVolume volume Volume.AsUser user

-- | Root's part, for the store of the user with this id, given how this run
-- removes that user's own state, where it does.
rootPart :: StoreFate -> Word32 -> Maybe (IO ()) -> (Text -> IO ()) -> Prepared again
rootPart fate owner ownState say =
  Prepared
    Machine
      { machineLook = \asked -> look places asked owner,
        machineHold = pure (Right ()),
        machinePerform = \case
          RemoveOwnState _ -> Right <$> sequenceA_ ownState
          step -> perform say places step >>= finishing,
        machineLetGo = pure ()
      }
    fate
    (fmap rootSelfPlan . first (refusedWith id) . rootPlan fate (maybe ByTheUsersRun (const ByThisRun) ownState))
  where
    places = thisPlaces say
    finishing = \case
      Left why -> do
        there <- Dir.doesPathExist (installedProgram places)
        pure . Left $ if there then why else why <> "; the installed program is gone, so run this again with bin/nova-nix of an unpacked release"
      done -> pure done

-- | The name the folder of a copy of the program begins with.
copyPrefix :: FilePath
copyPrefix = "nova-nix-uninstall."

-- | The folder the program is in, where it is a copy 'leaveVolume' made.
copyFolder :: IO (Maybe FilePath)
copyFolder = mfilter ((copyPrefix `isPrefixOf`) . takeFileName) . Just . takeDirectory <$> getExecutablePath

-- | Run a command, and where the program is a copy, remove it and its folder
-- however the command ends.
removingCopy :: IO a -> IO a
removingCopy command = copyFolder >>= maybe command (\folder -> command `finally` remove folder)
  where
    remove folder = getExecutablePath >>= Dir.removeFile >> Dir.removeDirectory folder

-- | Become a copy of the program in a folder below the one given that only the
-- process's user can enter, with these arguments after the ones it has.
leaveVolume :: [String] -> FilePath -> IO ()
leaveVolume more parent = do
  program <- getExecutablePath
  arguments <- getArgs
  folder <- Temp.mkdtemp (parent </> copyPrefix)
  let copy = folder </> takeFileName program
  ( do
      Dir.copyFileWithMetadata program copy
      Dir.setCurrentDirectory "/"
      Process.executeFile copy False (arguments <> more) Nothing
    )
    `onException` removeTree folder

-- | The program an install for every user has.
installedProgram :: Places -> FilePath
installedProgram places = DaemonPlan.programDirIn (Host.placeNix (placeDaemon places)) </> programEntry

-- | Whether the program is on the store's volume, where the system keeps the
-- store on one.
runsFromVolume :: Places -> IO Bool
runsFromVolume places = do
  program <- getExecutablePath >>= Dir.canonicalizePath
  pure (isJust (placeVolume places) && DaemonPlan.covers (Host.placeNix (placeDaemon places)) program)

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | What there is, for the owner with the id given.
look :: Places -> StoreFate -> Word32 -> IO Found
look places fate owner = do
  let system = placeDaemon places
      nix = Host.placeNix system
      store = DaemonPlan.storeIn nix
      rootUser = Host.placeRootUser system
  around <- Daemon.lookAround system owner
  -- A store that goes is not walked.
  daemon <- if fate == KeepStore && everyUserInstall around then Daemon.walkToGive system around else pure around
  mounts <- map fst <$> Host.placeMounts system
  program <- getExecutablePath >>= Dir.canonicalizePath
  atNix <- statusAt nix
  atStore <- if null (DaemonPlan.foundMounts daemon) then statusAt store else pure Nothing
  let storeThere = maybe False Posix.isDirectory atStore
  emptyNix <- case atNix of
    Just status
      | isNothing (placeVolume places),
        Posix.isDirectory status,
        Host.placeUserOf system status == rootUser,
        nix `notElem` mounts ->
          null <$> Dir.listDirectory nix
    _ -> pure False
  volume <- traverse (lookStoreVolume (everyUserInstall daemon)) (mfilter (const (fate == RemoveStore)) (placeVolume places))
  onVolume <- runsFromVolume places
  startup <- traverse startupAt (Host.placeStartup system)
  pure
    Found
      { foundDaemon = daemon,
        foundStartup = catMaybes startup,
        foundStore = storeThere,
        foundStoreMounted = store `elem` mounts,
        foundEmptyNix = emptyNix,
        foundRunsFromStore = storeThere && DaemonPlan.covers store program,
        foundRunsFromVolume = onVolume,
        foundVolume = volume
      }
  where
    -- The volume of an install for every user is root's, and one that was
    -- given back is the user's.
    lookStoreVolume everyUser system =
      volumeOf system owner >>= \case
        Right facts | everyUser || heldInstall facts, holds ((== Volumes.RootsOwn) . Volumes.heldWhose) facts -> judged system 0 <$> volumeOf system 0
        looked -> pure (judged system owner looked)
    heldInstall = holds Volumes.heldEveryUser
    holds test = any (any test . Volumes.volumeHeld) . Volumes.factVolumes
    volumeOf :: Volume.System -> Word32 -> IO (Either Text Volumes.Facts)
    volumeOf system = Volume.lookVolume system Volume.AsRoot . fromIntegral
    judged system user = \case
      Left why -> VolumeFound user False (Left [why]) False
      Right facts -> case Volumes.removeSteps (Volume.systemNix system) facts of
        Left refusals -> VolumeFound user (heldInstall facts) (Left (map Volumes.refusalText (toList refusals))) False
        Right steps ->
          VolumeFound user (heldInstall facts) (Right steps) $
            or
              [ Volumes.volumeMount volume == Just (Volume.systemNix system)
              | Volumes.DeleteVolume uuid <- steps,
                volume <- Volumes.factVolumes facts,
                Volumes.volumeUuid volume == uuid
              ]
    startupAt path = do
      let file = systemFile path
          program = DaemonPlan.programDirIn (Host.placeNix (placeDaemon places))
      OneUser.readStartup path >>= \case
        Left why -> pure (Just (file, FileFound False True [why]))
        Right Nothing -> pure Nothing
        Right (Just bytes) -> do
          alone <- placeRootAlone places path
          pure (Just (file, fileFound program file alone bytes))

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: (Text -> IO ()) -> Places -> Step -> IO (Either Text ())
perform say places = \case
  -- The plan was agreed to, so the copy asks nothing.
  LeaveVolume -> onVolume (done . leaveVolume ["--yes"] . Volume.systemLookParent)
  Daemon step -> done (Daemon.perform system step)
  TakeOutLines file -> done (OneUser.takeOutLines (systemOwn file) (systemLines program file) (systemPath file))
  RemoveProgram folder -> done (removeTree folder)
  RemoveStoreFiles store -> done (removeTree store)
  RemoveNix nix -> done $ do
    names <- Dir.listDirectory nix
    mounted <- isJust . lookup nix <$> Host.placeMounts system
    let end
          | mounted = leftInPlace say nix "a volume is mounted there."
          | null names = Dir.removeDirectory nix
          | otherwise = leftInPlace say nix "it holds more than the daemon keeps there."
    end
  OnVolume user step -> onVolume $ \volume -> join <$> attempt (machinePerform (Volume.volumeMachine volume (fromIntegral user)) step)
  RemoveOwnState _ -> pure (Right ())
  where
    system = placeDaemon places
    program = DaemonPlan.programDirIn (Host.placeNix system)
    done action = first (T.pack . removalFailureMessage) <$> try action
    onVolume act = maybe (pure (Left "this system keeps the store on no volume")) act (placeVolume places)
