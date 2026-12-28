{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix self install@ on a Windows machine: the look at it, which
-- answers what "Nix.Cli.Self.Windows.InstallPlan" plans by, and the doing of
-- each step, for one user or for every user.  A release goes into an install
-- that has a service by the exchange of @self upgrade@ ("Nix.Cli.Exchange").
module Nix.Cli.Self.Windows.Install
  ( thisMachine,
    hostWarnings,

    -- * A machine at places of its own
    Places (..),
    DaemonPlaces (..),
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
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Traversable (for)
import Data.Version (Version)
import Data.Word (Word32)
import GHC.Clock (getMonotonicTimeNSec)
import Nix.Cli.Exchange (FoundService (..), Install (..), InstallState (..), Service (..), Steps (..), WhenFound (..), checkRelease, findService, installState, patiently, replaceRelease, saying, serviceSteps, uninstallerName)
import Nix.Cli.Release (binFolder, releaseContents, releaseRequired, saidRelease)
import Nix.Cli.Self.Plan (EveryUser)
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.Windows (anotherService, everyUserMarks, findInstall, heldByAnother, holdInstall, kindAt, listedFolder, oneUserInstall, placeAt, programIn, samePlace, storeDirectory, userPathVariables)
import qualified Nix.Cli.Self.Windows as Windows
import Nix.Cli.Self.Windows.InstallPlan
  ( DaemonFound (..),
    Found (..),
    InstallFolder (..),
    Keeper (..),
    Listing (..),
    ProgramFound (..),
    RootFound (..),
    Scope (..),
    Served (..),
    ServiceFound (..),
    Step (..),
    absentRootText,
    appEntry,
    daemonSymlinkWarning,
    longPathWarning,
    ownStoreText,
    symlinkWarning,
  )
import Nix.Cli.Self.Windows.Plan (Audience (..), Place (..), binPathEntry, insideFolder, pathEntriesIn, profilePathEntry, sameFolderPath)
import Nix.Daemon.BuildAccounts (defaultPoolSizes)
import Nix.Daemon.ServiceInstall (actAsAdministrators, registeredCommand)
import Nix.Pc.PathList (Variables)
import Nix.Pc.Registry (RegistryValue, dwordValue, expandingValue, valueText)
import Nix.Pc.Win32 (Hive (..), makeKeyIn, peekValueIn, readValueIn, removeKeyTreeIn, tellSettingsChanged, writeValueIn)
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
    -- | Whether there is an install for every user, which one for one user is
    -- refused beside.
    placeEveryUser :: !(IO EveryUser),
    -- | The folder of the install and the running program, as 'findInstall'
    -- answers them.  Nothing where the store alone is set up, and what follows
    -- is then not read.
    placeInstall :: !(Maybe (FilePath, FilePath)),
    -- | The release of the running program.
    placeVersion :: !Version,
    -- | Whether the program at a path runs, is that release, and would set up
    -- the service, where one is given.
    placeRuns :: !(Maybe FoundService -> FilePath -> IO (Either Text ())),
    -- | The registry that the entry in Installed apps and the Path are in.
    placeHive :: !Hive,
    placeUninstallKey :: !String,
    placeEnvironmentKey :: !String,
    placeVariables :: !Variables,
    -- | Tell the running programs that the Path changed.
    placeTellPath :: !(IO ()),
    -- | What an install for every user has besides, where it is one.
    placeDaemon :: !(Maybe DaemonPlaces)
  }

-- | What an install for every user uses of the machine besides.
data DaemonPlaces = DaemonPlaces
  { -- | Whether this account has an install for one user.
    daemonOwnInstall :: !(IO Bool),
    -- | The command line the service is registered with, where it is.
    daemonRegistered :: !(IO (Maybe String)),
    -- | The registered service of the install in a folder.
    daemonServes :: !(FilePath -> IO (Either Text FoundService)),
    -- | The steps for the service of the install in a folder, given the
    -- release it is, where that is known.
    daemonSteps :: !(FilePath -> Maybe Version -> FoundService -> Service),
    -- | The key, in the registry of 'placeHive', of Windows' long path setting.
    daemonLongPathKey :: !String
  }

-- | This machine, or why the install's folder cannot be told, given what is
-- installed, the release of the running program and where to say what a step
-- waits for.  An install for every user takes an elevated process, which then
-- acts for the machine's administrators.
thisMachine :: Scope -> Version -> (Text -> IO ()) -> IO (Either Text (Machine () Found Step))
thisMachine scope version say = runExceptT $ do
  (audience, found) <- case scope of
    StoreOnly -> pure (OneUser, Nothing)
    WholeInstall audience -> do
      when (audience == EveryUser) (ExceptT actAsAdministrators)
      (audience,) . Just <$> ExceptT (findInstall audience)
  variables <- liftIO userPathVariables
  let (hive, environment, daemon) = case audience of
        OneUser -> (UserHive, Windows.environmentKey, Nothing)
        EveryUser -> (MachineHive, Windows.machineEnvironmentKey, Just thisDaemon)
  liftIO . machineAt say $
    Places
      { placeStoreDir = storeDirectory,
        placeEveryUser = everyUserMarks,
        placeInstall = found,
        placeVersion = version,
        placeRuns = checkRelease version,
        placeHive = hive,
        placeUninstallKey = Windows.uninstallKey,
        placeEnvironmentKey = environment,
        placeVariables = variables,
        -- The area of the settings has the name of the user's key.
        placeTellPath = tellSettingsChanged Windows.environmentKey,
        placeDaemon = daemon
      }
  where
    thisDaemon =
      DaemonPlaces
        { daemonOwnInstall = oneUserInstall,
          daemonRegistered = registeredCommand,
          daemonServes = \root -> (>>= maybe (Left "the service is gone; run this again") Right) <$> findService (SharedInstall root) root,
          daemonSteps = \root from found ->
            (serviceSteps say root from version found)
              { -- The plan and its end say it.
                sayStopped = pure (),
                wholeAgain = releaseAgain EveryUser
              },
          daemonLongPathKey = longPathKey
        }

-- | How an install that could not be moved back becomes whole.
releaseAgain :: Audience -> Text
releaseAgain audience =
  "Run nova-nix self install"
    <> (case audience of OneUser -> ""; EveryUser -> " --daemon")
    <> " of the new release again to put a whole release there."

-- | The key, of the machine's registry, of Windows' long path setting, and the
-- name of its value.
longPathKey, longPathName :: String
longPathKey = "SYSTEM\\CurrentControlSet\\Control\\FileSystem"
longPathName = "LongPathsEnabled"

-- | Whether the value of a setting of Windows' turns it on.
isOn :: Maybe RegistryValue -> Bool
isOn = (== Just (dwordValue 1))

-- | What the machine lacks that building may need, to say after an install.
-- A machine that cannot be asked is a warning too, since the install is done.
hostWarnings :: Scope -> IO [Text]
hostWarnings scope =
  asked `catch` \(failure :: IOException) ->
    pure ["Whether this machine allows symbolic links and long paths cannot be told: " <> T.pack (displayException failure)]
  where
    asked = case scope of
      -- Its builds run as other accounts than this one, so no link made here
      -- would tell of them.
      WholeInstall EveryUser -> do
        developer <- peekValueIn MachineHive "SOFTWARE\\Microsoft\\Windows\\CurrentVersion\\AppModelUnlock" "AllowDevelopmentWithoutDevLicense"
        ([daemonSymlinkWarning | not (isOn developer)] <>) <$> longPaths
      _ -> do
        links <- linksAllowed
        ([symlinkWarning | not links] <>) <$> longPaths
    longPaths = do
      long <- peekValueIn MachineHive longPathKey longPathName
      pure [longPathWarning | not (isOn long)]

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
-- where it is not there, and removed again where nothing was put in it.
machineAt :: (Text -> IO ()) -> Places -> IO (Machine () Found Step)
machineAt say places = do
  held <- newIORef Nothing
  made <- newIORef Nothing
  let letGo = do
        atomicModifyIORef' held (Nothing,) >>= traverse_ unlockFile
        atomicModifyIORef' made (Nothing,) >>= traverse_ removeUnused
      -- A folder in Program Files is a mark of an install for every user.
      removeUnused root = do
        place <- placeAt root
        when (place == EmptyFolder) (Dir.removePathForcibly root)
      hold = case placeInstall places of
        Just (root, _) -> do
          there <- kindAt root
          when (isNothing there) $ do
            Dir.createDirectoryIfMissing True root
            writeIORef made (Just root)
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
  keeper <- case (placeDaemon places, placeInstall places) of
    (Just daemon, Just (folder, _)) -> KeptByService <$> lookDaemon places daemon folder
    _ -> KeptByUser <$> placeEveryUser places <*> lookRoot
  install <- traverse (lookInstall places) (placeInstall places)
  pure Found {foundStoreDir = storeDir, foundKeeper = keeper, foundInstall = install}
  where
    storeDir = placeStoreDir places
    lookRoot =
      checkOwnStore storeDir >>= \case
        NotOwnStore refusal -> pure (RootRefused refusal)
        NoRootThere -> pure NoRoot
        OwnStore -> do
          protected <- ownStoreRootProtected storeDir
          if protected then pure RootProtected else RootOpen <$> mountedVolumeAt (takeDirectory storeDir)

lookDaemon :: Places -> DaemonPlaces -> FilePath -> IO DaemonFound
lookDaemon places daemon root = do
  canonical <- Dir.canonicalizePath root
  service <-
    daemonRegistered daemon >>= \case
      Nothing -> pure NoService
      Just command -> case anotherService canonical (placeStoreDir places) command of
        Just why -> pure (ServiceOfAnother why)
        Nothing -> either ServiceOfAnother running <$> daemonServes daemon canonical
  state <- installState root
  listed <- listedFolder (placeHive places) (placeUninstallKey places)
  listedHere <- maybe (pure False) (samePlace root) listed
  long <- peekValueIn (placeHive places) (daemonLongPathKey daemon) longPathName
  own <- daemonOwnInstall daemon
  pure
    DaemonFound
      { daemonService = service,
        daemonRun = if listedHere then state else CutShort,
        daemonLongPaths = isOn long,
        daemonOneUser = own
      }
  where
    running found = case foundDoing found of
      NotRunning -> StoppedService
      Answering said -> RunningService (saidRelease said)
      Silent -> RunningService Nothing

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
  path <- readValueIn (placeHive places) (placeEnvironmentKey places) "Path"
  let wanted = [profilePathEntry, binPathEntry root]
      lacking text = filter (`notElem` pathEntriesIn (placeVariables places) wanted text) wanted
  listed <- listedFolder (placeHive places) (placeUninstallKey places)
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
      right <- for (appEntry (audienceOf places) (placeVersion places) root size) $ \(name, value) ->
        (== Just value) <$> readValueIn (placeHive places) (placeUninstallKey places) name
      pure (if and right && not script then ListedRight else ListedOtherwise)

audienceOf :: Places -> Audience
audienceOf = maybe OneUser (const EveryUser) . placeDaemon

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
  PlaceRelease _ from root served -> do
    (check, service) <- case placeDaemon places of
      Nothing -> pure (placeRuns places Nothing, Nothing)
      Just daemon -> case served of
        Unserved -> pure (placeRuns places (Just (unregistered places)), Nothing)
        _ -> do
          canonical <- liftIO (Dir.canonicalizePath root)
          found <- ExceptT (daemonServes daemon canonical)
          let release = case foundDoing found of
                Answering said -> saidRelease said
                _ -> Nothing
          pure (placeRuns places (Just found), Just (daemonSteps daemon canonical release found))
    ExceptT $ do
      Dir.createDirectoryIfMissing True (root </> binFolder)
      replaceRelease
        Steps
          { fillRelease = \_ to -> copyRelease say from to,
            checkProgram = check,
            sayWaiting = say,
            servedBy = service,
            -- Before the folder that tells of a release in part goes, the
            -- entry's absence takes over from it.
            finishUpgrade = when (served == ServedUnfinished) unlist,
            runAgain = releaseAgain (audienceOf places)
          }
        root
  -- The install is good without it, and the warnings at its end tell how to
  -- turn it on.
  TurnOnLongPaths -> liftIO . for_ (placeDaemon places) $ \daemon ->
    writeValueIn (placeHive places) (daemonLongPathKey daemon) longPathName (dwordValue 1)
      `catch` \(failure :: IOException) -> saying say ("Windows' long path setting could not be turned on: " <> T.pack (displayException failure))
  SetUpService version root _ -> for_ (placeDaemon places) $ \daemon -> do
    canonical <- liftIO (Dir.canonicalizePath root)
    found <-
      liftIO (daemonRegistered daemon)
        >>= maybe (pure (unregistered places)) (const (ExceptT (daemonServes daemon canonical)))
    -- A release that cannot set the service up is refused with the entry
    -- still there.  With no entry to keep, the set-up's own checks do, since
    -- each check reads the whole store.
    listed <- liftIO (listedFolder (placeHive places) (placeUninstallKey places))
    when (isJust listed) $
      ExceptT (placeRuns places (Just found) (programIn canonical))
    liftIO unlist
    -- The program there sets the service up, so it is to be that release.
    let service = daemonSteps daemon canonical (Just version) found
    ExceptT (setItUp service)
    ExceptT (startNew service)
  ListApp version root -> do
    size <- liftIO (releaseKilobytes root) >>= maybe (throwError ("the size of " <> T.pack root <> " cannot be told")) pure
    liftIO $ do
      let key = placeUninstallKey places
          hive = placeHive places
      makeKeyIn hive key
      for_ (appEntry (audienceOf places) version root size) (uncurry (writeValueIn hive key))
      -- The script's uninstaller goes once no entry runs it.
      let script = root </> uninstallerName
      there <- Dir.doesFileExist script
      when there $ patiently say heldByAnother script (Dir.removeFile script)
  AddToPath entries -> do
    let key = placeEnvironmentKey places
        hive = placeHive places
    value <- liftIO (readValueIn hive key "Path")
    old <- case value of
      Nothing -> pure ""
      Just held -> maybe (throwError (noText entries)) pure (valueText held)
    let present = pathEntriesIn (placeVariables places) (toList entries) old
        lacking = filter (`notElem` present) (toList entries)
    unless (null lacking) . liftIO $ do
      let others = [old | not (T.null old)]
          joined = case audienceOf places of
            OneUser -> lacking <> others
            EveryUser -> others <> lacking
      writeValueIn hive key "Path" (expandingValue (T.intercalate ";" joined))
      placeTellPath places
  where
    unlist = removeKeyTreeIn (placeHive places) (placeUninstallKey places)
    noText entries =
      (case audienceOf places of OneUser -> "your"; EveryUser -> "the machine's")
        <> " Path is not a text that can be edited, and it is left as it is; add "
        <> T.intercalate " and " (toList entries)
        <> " to it yourself"

-- | A service that is not registered, as a release is told to set one up.
unregistered :: Places -> FoundService
unregistered places = FoundService NotRunning (placeStoreDir places) defaultPoolSizes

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
