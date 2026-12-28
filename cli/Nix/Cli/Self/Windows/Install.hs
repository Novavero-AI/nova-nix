{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix self install@ on a Windows machine: the look at it, which
-- answers what "Nix.Cli.Self.Windows.InstallPlan" plans by, and the doing of
-- each step.
module Nix.Cli.Self.Windows.Install
  ( thisMachine,
    hostWarnings,

    -- * A machine at places of its own
    Places (..),
    machineAt,
  )
where

import Control.Exception (IOException, catch, displayException, throwIO, try)
import Control.Monad (filterM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Bits (toIntegralSized)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList, traverse_)
import Data.IORef (atomicModifyIORef', newIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Data.Version (Version)
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import Nix.Cli.Exchange (InstallState (..), Steps (..), installState, patiently, replaceRelease, uninstallerName)
import Nix.Cli.Release (binFolder, releaseContents, releaseRequired, saysRelease)
import Nix.Cli.Self.Plan (EveryUser)
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.Windows (everyUserMarks, findInstall, heldByAnother, holdInstall, kindAt, listedFolder, placeAt, programIn, samePlace, storeDirectory, userPathVariables)
import qualified Nix.Cli.Self.Windows as Windows
import Nix.Cli.Self.Windows.InstallPlan
  ( Found (..),
    InstallFolder (..),
    Listing (..),
    ProgramFound (..),
    RootFound (..),
    Scope (..),
    Step (..),
    absentRootText,
    appEntry,
    longPathWarning,
    ownStoreText,
    symlinkWarning,
  )
import Nix.Cli.Self.Windows.Plan (Audience (..), Place (..), binPathEntry, insideFolder, pathEntriesIn, profilePathEntry, sameFolderPath)
import Nix.Pc.PathList (Variables)
import Nix.Pc.Registry (dwordValue, expandingValue, valueText)
import Nix.Pc.Win32 (Hive (..), makeKey, peekValueIn, readValue, tellSettingsChanged, writeValue)
import Nix.Store.Access (DirAccess (..), OwnStoreCheck (..), checkOwnStore, createDirectoryWith, mountedVolumeAt, ownStoreRootProtected, protectOwnStoreRoot)
import Nix.Store.Symlink (LinkKind (..), createSymlinkAs, unlinkIfExists)
import Nix.Store.Tree (flushFile)
import qualified System.Directory as Dir
import System.FileLock (unlockFile)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (isAlreadyExistsError, isPermissionError)
import qualified System.OsPath as OP

-- | Where the store and the install are.
data Places = Places
  { placeStoreDir :: !FilePath,
    placeEveryUser :: !(IO EveryUser),
    -- | The folder of the install and the running program, as 'findInstall'
    -- answers them.  Nothing where the store alone is set up, and what follows
    -- is then not read.
    placeInstall :: !(Maybe (FilePath, FilePath)),
    -- | The release of the running program.
    placeVersion :: !Version,
    -- | Whether the program at a path runs, and is that release.
    placeRuns :: !(FilePath -> IO (Either Text ())),
    placeUninstallKey :: !String,
    placeEnvironmentKey :: !String,
    placeVariables :: !Variables,
    -- | Tell the running programs that the Path changed.
    placeTellPath :: !(IO ())
  }

-- | This machine, or why the install's folder cannot be told, given what is
-- installed, the release of the running program and where to say what a step
-- waits for.
thisMachine :: Scope -> Version -> (Text -> IO ()) -> IO (Either Text (Machine () Found Step))
thisMachine scope version say = runExceptT $ do
  found <- case scope of
    StoreOnly -> pure Nothing
    WholeInstall -> Just <$> ExceptT (findInstall OneUser)
  variables <- liftIO userPathVariables
  liftIO . machineAt say $
    Places
      { placeStoreDir = storeDirectory,
        placeEveryUser = everyUserMarks,
        placeInstall = found,
        placeVersion = version,
        placeRuns = saysRelease version,
        placeUninstallKey = Windows.uninstallKey,
        placeEnvironmentKey = Windows.environmentKey,
        placeVariables = variables,
        placeTellPath = tellSettingsChanged Windows.environmentKey
      }

-- | What the machine lacks that building may need, to say after an install.
-- A machine that cannot be asked is a warning too, since the install is done.
hostWarnings :: IO [Text]
hostWarnings =
  asked `catch` \(failure :: IOException) ->
    pure ["Whether this machine allows symbolic links and long paths cannot be told: " <> T.pack (displayException failure)]
  where
    asked = do
      links <- linksAllowed
      long <- peekValueIn MachineHive "SYSTEM\\CurrentControlSet\\Control\\FileSystem" "LongPathsEnabled"
      pure ([symlinkWarning | not links] <> [longPathWarning | long /= Just (dwordValue 1)])

-- | Whether a symbolic link can be made, by making one in the temporary
-- folder.
linksAllowed :: IO Bool
linksAllowed = do
  temporary <- Dir.getTemporaryDirectory
  time <- getMonotonicTimeNSec
  link <- OP.encodeFS (temporary </> ("nova-nix-link-" <> show time))
  target <- OP.encodeFS "nova-nix-link-target"
  made <- createSymlinkAs FileLink link target
  either (const (pure False)) (const (True <$ unlinkIfExists link)) made

-- | The machine at the places given.  The store's root is judged by each step
-- before it writes; an install holds the lock of its folder, which is made
-- where it is not there.
machineAt :: (Text -> IO ()) -> Places -> IO (Machine () Found Step)
machineAt say places = do
  held <- newIORef Nothing
  let letGo = atomicModifyIORef' held (Nothing,) >>= traverse_ unlockFile
      hold = case placeInstall places of
        Just (root, _) -> do
          there <- kindAt root
          maybe (Dir.createDirectoryIfMissing True root) (const (pure ())) there
          holdInstall root (writeIORef held . Just)
        Nothing -> pure (Right ())
  pure
    Machine
      { machineLook = \() -> look places,
        machineHold =
          try hold >>= \case
            Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
            Right done -> pure done,
        machinePerform = \step ->
          try (runExceptT (perform say places step)) >>= \case
            Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
            Right done -> pure done,
        machineLetGo = letGo
      }

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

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
  install <- traverse (lookInstall places) (placeInstall places)
  pure Found {foundStoreDir = storeDir, foundEveryUser = everyUser, foundRoot = found, foundInstall = install}
  where
    storeDir = placeStoreDir places
    root = takeDirectory storeDir

lookInstall :: Places -> (FilePath, FilePath) -> IO InstallFolder
lookInstall places (root, running) = do
  place <- placeAt root
  program <- programAt root running
  -- The release that the folder holds once the install is done.
  release <- case program of
    ReleaseProgram from _ -> pure (Just from)
    InstalledProgram _ -> pure (Just root)
    LooseProgram _ -> pure Nothing
  listing <- maybe (pure ListedOtherwise) (listingOf places root) release
  path <- readValue (placeEnvironmentKey places) "Path"
  let wanted = [profilePathEntry, binPathEntry root]
      lacking text = filter (`notElem` pathEntriesIn (placeVariables places) wanted text) wanted
  listed <- listedFolder UserHive (placeUninstallKey places)
  elsewhere <- maybe (pure Nothing) (installBeside root) listed
  pure
    InstallFolder
      { installRoot = root,
        installPlace = place,
        installProgram = program,
        installVersion = placeVersion places,
        installListing = listing,
        installPathLacks = maybe (Just wanted) (fmap lacking . valueText) path,
        installElsewhere = elsewhere
      }

-- | A listed folder, where it holds an install and is not the one installed
-- in.
installBeside :: FilePath -> FilePath -> IO (Maybe FilePath)
installBeside root listed = do
  here <- samePlace listed root
  there <- placeAt listed
  pure (if not here && there == HoldsInstall then Just listed else Nothing)

-- | What the running program is to the install in a folder.
programAt :: FilePath -> FilePath -> IO ProgramFound
programAt root running
  | sameFolderPath running (programIn root) = do
      state <- installState root
      lacking <- lackedBy root
      pure (InstalledProgram (if null lacking then state else CutShort))
  | otherwise = do
      canonical <- Dir.canonicalizePath root
      let release = takeDirectory (takeDirectory running)
      if insideFolder canonical running || not (sameFolderPath running (programIn release))
        then pure (LooseProgram running)
        else ReleaseProgram release <$> lackedBy release

-- | What a release has to have that a folder lacks.
lackedBy :: FilePath -> IO [FilePath]
lackedBy folder = filterM (fmap not . Dir.doesPathExist . (folder </>)) releaseRequired

-- | The files of the release in a folder, by their path in it.  A link is
-- followed, since Windows shows what a cloud drive keeps as links.
releaseFiles :: FilePath -> IO [FilePath]
releaseFiles folder = concat <$> for releaseContents walk
  where
    walk path = do
      isFolder <- Dir.doesDirectoryExist (folder </> path)
      isFile <- Dir.doesFileExist (folder </> path)
      if isFolder
        then Dir.listDirectory (folder </> path) >>= fmap concat . traverse (walk . (path </>))
        else pure [path | isFile]

-- | The size of the release in a folder, in kilobytes, rounded up.
releaseKilobytes :: FilePath -> IO (Maybe Word32)
releaseKilobytes folder = do
  files <- releaseFiles folder
  bytes <- for files (Dir.getFileSize . (folder </>))
  pure (toIntegralSized ((sum bytes + kilobyte - 1) `div` kilobyte))
  where
    kilobyte = 1024

-- | Whether the entry in Installed apps is the one an install of the release
-- in a folder writes.
listingOf :: Places -> FilePath -> FilePath -> IO Listing
listingOf places root release = do
  script <- Dir.doesFileExist (root </> uninstallerName)
  releaseKilobytes release >>= \case
    Nothing -> pure ListedOtherwise
    Just size -> do
      right <- for (appEntry (placeVersion places) root size) $ \(name, value) ->
        (== Just value) <$> readValue (placeUninstallKey places) name
      pure (if and right && not script then ListedRight else ListedOtherwise)

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: (Text -> IO ()) -> Places -> Step -> ExceptT Text IO ()
perform say places = \case
  MakeStoreRoot storeDir -> do
    -- The one call that creates the root gives it its list.  Something else
    -- may have made it first, so what is there is judged all the same.
    liftIO $
      createDirectoryWith StateAccess (takeDirectory storeDir)
        `catch` \failure -> unless (isAlreadyExistsError failure) (throwIO failure)
    mounted <- liftIO (mountedVolumeAt (takeDirectory storeDir))
    putRight storeDir mounted
  ProtectStoreRoot storeDir mounted -> putRight storeDir mounted
  PlaceRelease _ from root -> ExceptT $ do
    Dir.createDirectoryIfMissing True (root </> binFolder)
    replaceRelease
      Steps
        { fillRelease = \_ to -> copyRelease say from to,
          checkProgram = placeRuns places,
          sayWaiting = say,
          servedBy = Nothing,
          finishUpgrade = pure (),
          runAgain = "Run nova-nix self install of the new release again to put a whole release there."
        }
      root
  ListApp version root -> do
    size <- liftIO (releaseKilobytes root) >>= maybe (throwError ("the size of " <> T.pack root <> " cannot be told")) pure
    liftIO $ do
      let key = placeUninstallKey places
      makeKey key
      for_ (appEntry version root size) (uncurry (writeValue key))
      -- The script's uninstaller goes once no entry runs it.
      let script = root </> uninstallerName
      there <- Dir.doesFileExist script
      when there $ patiently say heldByAnother script (Dir.removeFile script)
  AddToPath entries -> do
    let key = placeEnvironmentKey places
    value <- liftIO (readValue key "Path")
    old <- case value of
      Nothing -> pure ""
      Just held -> maybe (throwError (noText entries)) pure (valueText held)
    let present = pathEntriesIn (placeVariables places) (toList entries) old
        lacking = filter (`notElem` present) (toList entries)
    unless (null lacking) . liftIO $ do
      writeValue key "Path" (expandingValue (T.intercalate ";" (lacking <> [old | not (T.null old)])))
      placeTellPath places
  where
    noText entries = "your Path is not a text that can be edited, and it is left as it is; add " <> T.intercalate " and " (toList entries) <> " to it yourself"

-- | Copy the release in a folder to one that is not there, and answer the path
-- in it of everything written.  Each file is flushed, so that a power cut
-- after the renames of the exchange leaves no file without its bytes.  Windows
-- flushes no file that is read only, which a copy is where its source was.
copyRelease :: (Text -> IO ()) -> FilePath -> FilePath -> ExceptT Text IO [FilePath]
copyRelease say from to = do
  files <- liftIO (releaseFiles from)
  liftIO . for_ files $ \path -> do
    let copy = to </> path
    Dir.createDirectoryIfMissing True (takeDirectory copy)
    patiently say heldByAnother (from </> path) (Dir.copyFile (from </> path) copy)
    Dir.getPermissions copy >>= Dir.setPermissions copy . Dir.setOwnerWritable True
    patiently say isPermissionError copy (flushFile copy)
  lacking <- liftIO (lackedBy to)
  unless (null lacking) $
    throwError ("the release in " <> T.pack from <> " no longer has " <> T.intercalate ", " (map T.pack lacking))
  -- The folders that hold a file are written with it.
  pure (nubOrd (concatMap (takeWhile (/= ".") . iterate takeDirectory) files))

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
