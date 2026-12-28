{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix self uninstall@ on a Windows machine: the look at it, which
-- answers what "Nix.Cli.Self.Windows.Plan" plans by, and the doing of each
-- step.
module Nix.Cli.Self.Windows
  ( UninstallMachine,
    thisMachine,
    finishSelfDelete,

    -- * The accounts of the machine
    listedProfiles,
    accountOf,

    -- * What the install shares
    everyUserMarks,
    oneUserInstall,
    storeDirectory,
    uninstallKey,
    environmentKey,
    machineEnvironmentKey,
    anotherService,
    userPathVariables,
    findInstall,
    placeAt,
    kindAt,
    programIn,
    holdInstall,
    heldByAnother,
    listedFolder,
    samePlace,

    -- * A machine at places of its own
    installAt,
    Places (..),
    DaemonService (..),
    machineAt,
  )
where

import Control.Exception (IOException, catch, displayException, mask_, onException, throwIO, try)
import Control.Monad (filterM, unless, when)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (bimap)
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import Data.Foldable (for_, toList, traverse_)
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', newIORef, writeIORef)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Foreign.C.String (CString, CWString, peekCString, withCWString)
import Foreign.C.Types (CULong (..))
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOErrorType (UnsatisfiedConstraints))
import Nix.Cli.Exchange (InstallState (..), binFolder, everyUserFolder, installState, lockName, nextName, oneUserFolder, patiently, programEntry, servedStore, uninstallerName)
import Nix.Cli.Self.Plan (EveryUser (..), everyUserOf)
import Nix.Cli.Self.Run (Machine (..), Rights (..))
import Nix.Cli.Self.Windows.Plan
  ( Audience (..),
    Folder (..),
    Found (..),
    Kept (..),
    PathFound (..),
    Place (..),
    ProgramAt (..),
    Refusal (..),
    SettingsFound (..),
    Step (..),
    StoreFate (..),
    StoreFound (..),
    UserFolders (..),
    binPathEntry,
    emptiedFolders,
    insideFolder,
    keptByHandLines,
    linkHop,
    offDriveFolders,
    pathEntriesIn,
    pathWithout,
    profilePathEntry,
    refusalText,
    sameFolderPath,
    unpackedIsEnough,
    unreadChanges,
    userFolders,
  )
import Nix.Daemon.Auth (AccountDatabase (..))
import Nix.Daemon.BuildAccounts (Described (..))
import Nix.Daemon.Pipe (systemAccounts)
import Nix.Daemon.Service (serviceName)
import Nix.Daemon.ServiceInstall (Removal (..), describeUninstall, planUninstall, registeredCommand, sameDirectory, serviceInstalled, uninstallService)
import Nix.Fetch.Cache (downloadCacheName)
import Nix.Fetch.CacheHome (CacheHome (..), cacheDirectory, fetchCacheDirectory, readCacheHome)
import Nix.Logger (Logger, plainLogger)
import Nix.Pc (Session (..), giveBackLeavingHandChanges)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (Variables, entryText, recordedEntry, withVariables)
import Nix.Pc.Registry (valueText, withText)
import Nix.Pc.Run (Purpose (..))
import Nix.Pc.State (State (..), heldItems, holdsSettings)
import Nix.Pc.User (userSessionRefusal)
import Nix.Pc.Win32 (Hive (..), keyThereIn, peekValueIn, readValueIn, removeKeyTreeIn, removeValueIn, subKeysIn, tellSettingsChanged, writeValueIn)
import Nix.Pc.Windows (PcPlaces (..), readRecordBelow, removeRecord, userPlaces, withPcSession)
import Nix.Profile.Generation (Changes (..), ProfileEnvironment (..), StateHome (..), readHome, readProfileEnvironment, stateDirectory)
import Nix.Store.Access (OwnStoreCheck (..), OwnStoreRefusal (..), Sid, checkOwnStore, mountedVolumeAt, sidFromText, storeNamesService, tokenUserSid)
import Nix.Store.Tree (removeTree)
import Nix.Store.TreeWalk (TreeKind (..), attributeDirectory, kindOfAttributes)
import Numeric (showHex)
import qualified System.Directory as Dir
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (FileLock, SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (ioeGetErrorType, isAlreadyInUseError, isDoesNotExistError, isPermissionError)
import qualified System.OsPath as OP
import System.Win32.File (getFileAttributes)
import System.Win32.Info (getSystemDirectory)
import System.Win32.Types (failWith)

-- | A machine that an uninstall looks at and changes.
type UninstallMachine = Machine StoreFate Found Step

-- ---------------------------------------------------------------------------
-- Where an install is
-- ---------------------------------------------------------------------------

-- | Where the parts of an install are.
data Places = Places
  { -- | The folder of the install, as it is listed.
    placeRoot :: !FilePath,
    placeStoreDir :: !FilePath,
    -- | The registry that the two keys below are in.
    placeHive :: !Hive,
    -- | The key of the entry in Installed apps.
    placeUninstallKey :: !String,
    -- | The key that holds the Path.
    placeEnvironmentKey :: !String,
    -- | The variables an entry of the Path may name a folder by.
    placeVariables :: !Variables,
    -- | Where the user's files are, read when they are to be removed, or why
    -- that cannot be told.
    placeFolders :: !(IO (Either Text UserFolders)),
    -- | The program that runs.
    placeProgram :: !FilePath,
    -- | Whether there is an install for the other 'Audience'.
    placeOtherInstall :: !(IO Bool),
    -- | The rights of this process.
    placeRights :: !Rights,
    -- | The service, where the install is one that has it.
    placeService :: !(Maybe DaemonService),
    -- | Where @nova-nix pc@ keeps the user's settings, or why that cannot be
    -- told.
    placePc :: !(IO (Either Text PcPlaces)),
    -- | Why the settings are not changed from this process, if they are not.
    placePcRefusal :: !(IO (Maybe Text)),
    -- | The other accounts whose settings are looked at, each with its profile
    -- folder.
    placeProfiles :: !(IO [(Sid, FilePath)]),
    -- | The name of an account, where its SID has one.
    placeAccountName :: !(Sid -> IO (Maybe Text)),
    -- | Tell the running programs that the Path changed.
    placeTellPath :: !(IO ())
  }

-- | The service of an install for every user, as an uninstall uses it, each
-- call given the store directory it serves.
data DaemonService = DaemonService
  { -- | The command line it is registered with, where it is.
    serviceRegistered :: !(IO (Maybe String)),
    -- | What taking it down would change, or why it cannot be.
    serviceChanges :: !(FilePath -> IO (Either Text Described)),
    -- | Take it down, and answer what was left, or why that stopped.
    serviceTakeDown :: !(FilePath -> IO (Either Text [Text]))
  }

-- | The service of this machine.
daemonService :: DaemonService
daemonService =
  DaemonService
    { serviceRegistered = registeredCommand,
      serviceChanges = \storeDir -> fmap describeUninstall <$> planUninstall (Just storeDir),
      serviceTakeDown = fmap (fmap left) . uninstallService . Just
    }
  where
    left = \case
      NotInstalled _ _ passedOver -> passedOver
      Removed _ _ passedOver -> passedOver

-- | The service as a process without rights knows it: by its registration
-- alone, since what taking it down changes takes rights to read.
unreadService :: DaemonService
unreadService = daemonService {serviceChanges = \_ -> Right . unreadChanges <$> registeredCommand}

-- | The folder of an install and the running program as the steps compare it,
-- given the folder the installer uses, the folder the entry in Installed apps
-- names, and the canonical path of the program.
--
-- The listed folder is the install, spelled as it is listed, where it leads to
-- the place the installer uses or to the folder the program runs from.  The
-- installer writes that spelling into the user's Path too.
installAt :: FilePath -> Maybe FilePath -> FilePath -> IO (FilePath, FilePath)
installAt standard listed program = do
  root <- case listed of
    Nothing -> pure standard
    Just folder -> do
      full <- dropTrailingPathSeparator <$> Dir.makeAbsolute folder
      isStandard <- samePlace full standard
      isOwn <- samePlace full (takeDirectory (takeDirectory program))
      pure (if isStandard || isOwn then full else standard)
  installed <- Dir.canonicalizePath (programIn root)
  pure (root, if sameFolderPath installed program then programIn root else program)

-- | Whether two paths lead to one place, through whatever links are on them.
samePlace :: FilePath -> FilePath -> IO Bool
samePlace left right = sameFolderPath <$> Dir.canonicalizePath left <*> Dir.canonicalizePath right

-- | This machine, for the install of the audience given, and given the rights
-- of this process and where to say what a step passes over or leaves.  Without
-- rights the machine is looked at, and only the steps on the user's own
-- settings can be done.
thisMachine :: Audience -> Rights -> (Text -> IO ()) -> IO (Either Text UninstallMachine)
thisMachine audience rights say = runExceptT $ do
  (root, running) <- ExceptT (findInstall audience)
  variables <- liftIO userPathVariables
  let places =
        Places
          { placeRoot = root,
            placeStoreDir = storeDirectory,
            placeHive = UserHive,
            placeUninstallKey = uninstallKey,
            placeEnvironmentKey = environmentKey,
            placeVariables = variables,
            placeFolders = readUserFolders,
            placeProgram = running,
            placeOtherInstall = (== HasEveryUser) <$> everyUserMarks,
            placeRights = rights,
            placeService = Nothing,
            placePc = userPlaces,
            placePcRefusal = userSessionRefusal,
            placeProfiles = pure [],
            placeAccountName = accountOf,
            placeTellPath = tellSettingsChanged environmentKey
          }
  liftIO . machineAt say $ case audience of
    OneUser -> places
    EveryUser ->
      places
        { placeHive = MachineHive,
          placeEnvironmentKey = machineEnvironmentKey,
          placeOtherInstall = oneUserInstall,
          placeService = Just (if rights == RightsHeld then daemonService else unreadService),
          -- Other users' folders take administrator rights to read.
          placeProfiles = if rights == RightsHeld then otherProfiles else pure []
        }

-- | The profiles of the machine's other accounts, none where they cannot be
-- told.
otherProfiles :: IO [(Sid, FilePath)]
otherProfiles = (tokenUserSid >>= listedProfiles MachineHive profileListKey) `catch` \(_ :: IOException) -> pure []

-- | The folder of the install of an audience and the running program, as
-- 'installAt' answers them on this machine, or why the folder cannot be told.
findInstall :: Audience -> IO (Either Text (FilePath, FilePath))
findInstall audience =
  standardFolder >>= \case
    Left why -> pure (Left why)
    Right standard -> do
      program <- getExecutablePath >>= Dir.canonicalizePath
      listed <- listedFolder hive uninstallKey
      Right <$> installAt standard listed program
  where
    (hive, standardFolder) = case audience of
      OneUser -> (UserHive, oneUserFolder)
      EveryUser -> (MachineHive, everyUserFolder)

-- | Whether this user has an install of their own.
oneUserInstall :: IO Bool
oneUserInstall = do
  listed <- keyThereIn UserHive uninstallKey
  there <- oneUserFolder >>= either (const (pure False)) (fmap (== HoldsInstall) . placeAt)
  pure (listed || there)

-- | The variables that an entry of the user's Path may name a folder of an
-- install by.
userPathVariables :: IO Variables
userPathVariables = do
  values <- for ["USERPROFILE", "LOCALAPPDATA"] $ \name -> fmap (name,) <$> lookupEnv name
  pure (Map.fromList [(AnyCase (T.pack name), T.pack value) | Just (name, value) <- values])

-- | Whether this machine has a mark of an install for every user.
everyUserMarks :: IO EveryUser
everyUserMarks = do
  folder <- everyUserFolder
  everyUserOf
    [ serviceInstalled,
      either (const (pure False)) Dir.doesDirectoryExist folder,
      keyThereIn MachineHive uninstallKey,
      storeNamesService storeDirectory `catch` \(_ :: IOException) -> pure False
    ]

-- | Where nova-nix keeps the user's files, as the commands that write them
-- find those places.
readUserFolders :: IO (Either Text UserFolders)
readUserFolders = runExceptT $ do
  cache <- ExceptT (readCacheHome (readHome quiet))
  profile <- ExceptT (readProfileEnvironment quiet)
  liftIO $ do
    fetches <- fetchCacheDirectory
    downloads <- OP.decodeFS (cacheDirectory cache)
    home <- OP.decodeFS (peHome profile)
    state <- OP.decodeFS (stateDirectory profile)
    let keptCache = case cache of
          NixCacheHome _ -> NamedByVariable
          _ -> MadeInNix
        keptState = case peStateHome profile of
          NixStateHome _ -> NamedByVariable
          _ -> MadeInNix
    pure (userFolders fetches (keptCache downloads) home (keptState state))

-- | The logger of a reading that warns of nothing on Windows.
quiet :: Logger
quiet = plainLogger (\_ _ -> pure ()) (\_ -> pure ())

-- | The store directory the installer makes.
storeDirectory :: FilePath
storeDirectory = "C:\\nix\\store"

-- | The key, of the user's registry, that holds the user's variables.
environmentKey :: String
environmentKey = "Environment"

-- | The key, of the machine's registry, that holds the machine's variables.
machineEnvironmentKey :: String
machineEnvironmentKey = "SYSTEM\\CurrentControlSet\\Control\\Session Manager\\Environment"

-- | The key of the entry in Installed apps, in the user's registry and the
-- machine's alike.
uninstallKey :: String
uninstallKey = "Software\\Microsoft\\Windows\\CurrentVersion\\Uninstall\\nova-nix"

-- | What @nova-nix pc@ holds of this user's settings, and what giving it back
-- would leave, which a dry run of that says.
pcSettings :: Places -> IO SettingsFound
pcSettings places =
  try (placePc places >>= either (pure . Left) onPlaces) >>= \case
    Left (failure :: IOException) -> pure (SettingsUnread (T.pack (displayException failure)))
    Right found -> pure (either SettingsUnread id found)
  where
    onPlaces pc = withPcSession ToLook pc (const (pure ())) $ \session ->
      sessionState session >>= traverse (heldIn session)
    heldIn session state
      | not (holdsSettings state) = pure NoSettings
      | otherwise = placePcRefusal places >>= maybe (preview session) (refusedUnlessByHand session state)
    preview session = either SettingsRefused HoldsSettings <$> giveBackLeavingHandChanges session DryRun
    -- Where giving back would leave all that is held, there is nothing this
    -- process has to change: as after the run without rights that asked for
    -- this one, which gave back the rest.
    refusedUnlessByHand session state why =
      giveBackLeavingHandChanges session DryRun <&> \case
        Right named
          | isNothing (statePending state), length named == length (heldItems (stateHeld state)) -> SettingsKeptByHand named
        _ -> SettingsRefused (why <> "; " <> remedy)
    -- A service is taken down with administrator rights alone.
    remedy = case placeService places of
      Nothing -> "run this command again in a window that does not run as administrator"
      Just _ -> "run nova-nix pc remove in a window that does not, then run this again"

-- ---------------------------------------------------------------------------
-- The other accounts
-- ---------------------------------------------------------------------------

-- | The key, of the machine's registry, with a key for the profile of each
-- account, named by its SID.
profileListKey :: String
profileListKey = "SOFTWARE\\Microsoft\\Windows NT\\CurrentVersion\\ProfileList"

-- | The profiles listed below a key, each as the SID of its account and its
-- folder, but that of the account given.  One that cannot be read is left out,
-- and so are all where the list cannot be.
listedProfiles :: Hive -> String -> Sid -> IO [(Sid, FilePath)]
listedProfiles hive key self = do
  variables <- Map.fromList . map (bimap (AnyCase . T.pack) T.pack) <$> getEnvironment
  names <- subKeysIn hive key `orElse` []
  fmap catMaybes . for names $ \name -> case sidFromText (T.pack name) of
    Just account | account /= self -> listed variables account name `orElse` Nothing
    _ -> pure Nothing
  where
    listed variables account name = do
      value <- peekValueIn hive (key <> "\\" <> name) "ProfileImagePath"
      let folder = entryText . withVariables variables . recordedEntry <$> (value >>= valueText)
      pure ((account,) . T.unpack <$> folder)
    orElse action fallback = action `catch` \(_ :: IOException) -> pure fallback

-- | The name of an account without its domain, where the SID has one.
accountOf :: Sid -> IO (Maybe Text)
accountOf sid = fmap (T.takeWhileEnd (/= '\\') . TE.decodeUtf8Lenient) <$> adAccountName systemAccounts sid

-- | Whether the account of a profile folder keeps settings of @nova-nix pc@.
-- A record that cannot be read counts as one that holds some, and an account
-- whose record cannot be reached keeps none that can be told.
keepsSettings :: FilePath -> IO Bool
keepsSettings profile = maybe False (either (const True) holdsSettings) <$> readRecordBelow profile

-- ---------------------------------------------------------------------------
-- The machine
-- ---------------------------------------------------------------------------

-- | What taking down the service of an install would change, or why it is not
-- done: a service that runs another program than the install's, or serves
-- another store, is another install's.
serviceAt :: Places -> IO (Either Text Described)
serviceAt places = case placeService places of
  Nothing -> pure (Right (Described [] []))
  Just service ->
    try (judged service) >>= \case
      Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
      Right found -> pure found
  where
    storeDir = placeStoreDir places
    judged service = do
      root <- Dir.canonicalizePath (placeRoot places)
      registered <- serviceRegistered service
      case registered >>= anotherService root (Just storeDir) of
        Just why -> pure (Left why)
        Nothing -> serviceChanges service storeDir

-- | Why the service is another install's, where it is, given the canonical
-- folder of an install, the store the service has to serve where one is asked
-- for, and the command line the service is registered with.
anotherService :: FilePath -> Maybe FilePath -> String -> Maybe Text
anotherService root wanted command
  | either (const True) elsewhere (servedStore root (Just command)) =
      Just $
        "the service "
          <> serviceName
          <> " is registered as '"
          <> T.pack command
          <> "', which does not "
          <> maybe ("serve a store with " <> program) (\storeDir -> "run " <> program <> " for the store " <> T.pack storeDir) wanted
          <> "; remove that service with its own nova-nix daemon uninstall, then run this again"
  | otherwise = Nothing
  where
    program = T.pack (programIn root)
    elsewhere served = not (all (`sameDirectory` served) wanted)

-- | The install at the places given.  The lock that
-- 'machineHold' takes is kept in a cell, since the step that removes the
-- install's folder has to give it back first.
machineAt :: (Text -> IO ()) -> Places -> IO UninstallMachine
machineAt say places = do
  held <- newIORef Nothing
  let letGo = atomicModifyIORef' held (Nothing,) >>= traverse_ unlockFile
  pure
    Machine
      { machineLook = look places,
        machineHold = holdInstall (placeRoot places) (writeIORef held . Just),
        machinePerform = \step ->
          try (perform say places letGo step) >>= \case
            Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
            Right done -> pure done,
        machineLetGo = letGo
      }

programName :: FilePath
programName = takeFileName programEntry

programIn :: FilePath -> FilePath
programIn root = root </> programEntry

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | What is at a path, a link as itself, if anything is.
kindAt :: FilePath -> IO (Maybe TreeKind)
kindAt path =
  (Just . kindOfAttributes <$> getFileAttributes path)
    `catch` \failure -> if isDoesNotExistError failure then pure Nothing else throwIO failure

look :: Places -> StoreFate -> IO Found
look places fate = do
  own <- placeAt root
  other <- placeOtherInstall places
  service <- serviceAt places
  -- A service that is to be taken down, or cannot be, may own the store.
  store <- storeAt (placeStoreDir places) $ case service of
    Right (Described [] _) -> fate
    _ -> KeepStore
  path <- peekValueIn (placeHive places) (placeEnvironmentKey places) "Path"
  listed <- listedFolder (placeHive places) (placeUninstallKey places)
  -- The entry may spell the folder another way than the steps do.
  listedAs <- for listed $ \folder -> do
    here <- samePlace folder root
    pure (if here then root else folder)
  settings <- pcSettings places
  running <- Dir.canonicalizePath (placeProgram places)
  storeAsFound <- Dir.canonicalizePath (placeStoreDir places)
  installed <- Dir.doesFileExist (programIn root)
  -- A name can wait on a domain controller, so only those that are said are
  -- asked for.
  keeping <- placeProfiles places >>= filterM (keepsSettings . snd)
  others <- catMaybes <$> traverse (placeAccountName places . fst) keeping
  pure
    Found
      { foundRoot = root,
        foundOwn = own,
        foundOtherInstall = other,
        foundRights = placeRights places,
        foundService = service,
        foundStoreDir = placeStoreDir places,
        foundStore = store,
        foundPath = case path of
          Nothing -> PathEntries []
          Just value -> maybe PathNoText (PathEntries . pathEntriesIn (placeVariables places) [profilePathEntry, binPathEntry root]) (valueText value),
        foundListed = listedAs,
        foundSettings = settings,
        foundProgram =
          if insideFolder storeAsFound running
            then FromStore (if installed then Just (programIn root) else Nothing)
            else FromElsewhere,
        foundOthers = others
      }
  where
    root = placeRoot places

listedFolder :: Hive -> String -> IO (Maybe FilePath)
listedFolder hive key = do
  value <- peekValueIn hive key "InstallLocation"
  pure (value >>= valueText >>= nonEmptyText)
  where
    nonEmptyText text = if T.null text then Nothing else Just (T.unpack text)

-- | What is where an install goes.  An install is a folder with the program,
-- or with the script that installs it.  So is one with the lock and the folder
-- a release arrives in, which an install that was cut short may leave without
-- a program.  A folder with nothing but the lock and an empty @bin@ is what an
-- uninstall that was cut short at its end leaves.
placeAt :: FilePath -> IO Place
placeAt root =
  kindAt root >>= \case
    Nothing -> pure NoFolder
    Just TreeDirectory -> do
      program <- Dir.doesFileExist (programIn root)
      script <- scriptOfTheInstaller (root </> uninstallerName)
      arriving <- (== CutShort) <$> installState root
      locked <- Dir.doesFileExist (root </> lockName)
      if program || script || arriving && locked
        then pure HoldsInstall
        else do
          names <- Dir.listDirectory root
          leftovers <- traverse leftover names
          pure (if and leftovers then EmptyFolder else HoldsSomethingElse)
    Just _ -> pure HoldsSomethingElse
  where
    leftover name
      | sameFolderPath name lockName = (== Just TreeFile) <$> kindAt (root </> name)
      | sameFolderPath name binFolder =
          kindAt (root </> name) >>= \case
            Just TreeDirectory -> null <$> Dir.listDirectory (root </> name)
            _ -> pure False
      | otherwise = pure False
    scriptOfTheInstaller script = do
      there <- Dir.doesFileExist script
      if there
        then BS.isInfixOf "function Invoke-InstallerAction" <$> BS.readFile script
        else pure False

storeAt :: FilePath -> StoreFate -> IO StoreFound
storeAt storeDir fate =
  kindAt (takeDirectory storeDir) >>= \case
    Nothing -> pure NoStoreRoot
    Just _ -> case fate of
      -- One that stays and cannot be looked at is there.
      KeepStore -> present `catch` \(_ :: IOException) -> pure StoreThere
      RemoveStore ->
        checkOwnStore storeDir >>= \case
          NoRootThere -> pure NoStoreRoot
          OwnStore -> present
          NotOwnStore refusal -> pure (StoreNotOurs (T.pack (refusedWhy refusal)))
  where
    present = maybe RootWithoutStore (const StoreThere) <$> kindAt storeDir

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

-- | Keep the lock of an install whose folder is there, the one that an
-- install, an upgrade and an uninstall of it take.
holdInstall :: FilePath -> (FileLock -> IO ()) -> IO (Either Text ())
holdInstall root keep = do
  -- Windows removes and renames no folder that a process is in, and the run
  -- may have started in one that is to go.
  getSystemDirectory >>= Dir.setCurrentDirectory
  kindAt root >>= \case
    Just TreeDirectory ->
      tryLockFile (root </> lockName) Exclusive >>= \case
        Nothing -> pure (Left "another run that changes this install is at work; run the command again when it ends")
        Just lock -> Right () <$ keep lock
    _ -> pure (Right ())

-- | Do a step, and answer why where it could not all be done without an
-- exception.
perform :: (Text -> IO ()) -> Places -> IO () -> Step -> IO (Either Text ())
perform say places letGo = \case
  GiveSettingsBack -> giveSettingsBack say places
  TakeDownService ->
    maybe (pure (Right ())) (\service -> serviceTakeDown service (placeStoreDir places) >>= traverse (traverse_ say)) (placeService places)
  -- Where a service owned the store until the step before, it has not been
  -- judged yet.
  RemoveStoreTree storeDir -> case placeService places of
    Nothing -> done (removeStore say storeDir)
    Just _ ->
      checkOwnStore storeDir >>= \case
        NotOwnStore refusal -> pure (Left (refusalText (StoreUntrusted (T.pack (refusedWhy refusal)))))
        _ -> done (removeStore say storeDir)
  RemoveUserState -> runExceptT $ do
    -- First, so that the folder it is in can be empty by the end.
    record <- ExceptT (forgetSettings say places)
    liftIO $
      placeFolders places >>= \case
        Left why -> say ("Left your profiles, fetches and downloads in place: " <> why)
        Right folders -> removeUserState say (placeStoreDir places) record folders
  EditPath _ entries -> done $ do
    let key = placeEnvironmentKey places
        hive = placeHive places
    value <- readValueIn hive key "Path"
    for_ value $ \old -> for_ (valueText old) $ \text -> do
      let kept = pathWithout (placeVariables places) (toList entries) text
      if T.null kept
        then removeValueIn hive key "Path"
        else when (kept /= text) (writeValueIn hive key "Path" (withText kept old))
      placeTellPath places
  RemoveFiles root -> done $ removeFiles say root
  UnlistApp -> done $ do
    -- The entry may have been written again since the plan was made.
    let key = placeUninstallKey places
        hive = placeHive places
    listed <- listedFolder hive key
    for_ listed $ \folder -> do
      here <- samePlace folder (placeRoot places)
      if here
        then removeKeyTreeIn hive key
        else say ("The entry in Installed apps now names " <> T.pack folder <> ", and it stays.")
  RemoveProgram root -> done $ do
    letGo
    removeProgram say (placeProgram places) root
  where
    done = fmap Right

-- | What the user changed by hand stays theirs, and is named.
giveSettingsBack :: (Text -> IO ()) -> Places -> IO (Either Text ())
giveSettingsBack say places = placePc places >>= either (pure . Left) onPlaces
  where
    onPlaces pc =
      withPcSession ToGoBack pc (traverse_ say) (`giveBackLeavingHandChanges` MakeChanges)
        >>= traverse (named (recordFolder pc))
    named record kept =
      traverse_ say $
        keptByHandLines kept
          <> ["what was there before is kept in " <> T.pack record <> ", and nova-nix pc remove --force gives it back" <> unpackedIsEnough | not (null kept)]

-- | Remove the record of @nova-nix pc@, unless something of the user's
-- depends on it, and the folder it was in once that holds nothing.  Answers
-- the folder of the record where it stays, and fails where another run is at
-- work on it, for the next run to look again.
forgetSettings :: (Text -> IO ()) -> Places -> IO (Either Text (Maybe FilePath))
forgetSettings say places = placePc places >>= either (pure . Left) onPlaces
  where
    onPlaces pc = do
      let record = recordFolder pc
          stays why = Right (Just record) <$ leftInPlace say record why
      try (patiently say heldByAnother record (removeRecord pc)) >>= \case
        Left (failure :: IOException) -> stays ("it cannot be removed: " <> T.pack (displayException failure))
        Right (Left busy) -> pure (Left busy)
        Right (Right (Just why)) -> stays (why <> ".")
        -- The fetches are elsewhere where a variable names the cache folder,
        -- and then nothing else removes this one.
        Right (Right Nothing) -> Right Nothing <$ removeIfNothing (takeDirectory record)
    removeIfNothing folder =
      namesIn folder >>= \case
        Right (Just []) -> removeEmptyWaiting say folder
        _ -> pure ()

-- | Remove what is at a path, a folder with all it holds and a link as
-- itself, waiting for a program that has a part of it open.
removeWaiting :: (Text -> IO ()) -> FilePath -> IO ()
removeWaiting say path = patiently say heldByAnother path (removeTree path)

-- | Remove a folder that holds nothing, waiting likewise.
removeEmptyWaiting :: (Text -> IO ()) -> FilePath -> IO ()
removeEmptyWaiting say path = patiently say heldByAnother path (Dir.removeDirectory path)

heldByAnother :: IOException -> Bool
heldByAnother failure = isPermissionError failure || isAlreadyInUseError failure || ioeGetErrorType failure == UnsatisfiedConstraints

removeStore :: (Text -> IO ()) -> FilePath -> IO ()
removeStore say storeDir = do
  removeWaiting say storeDir
  there <- kindAt root
  for_ there $ \_ -> do
    mounted <- mountedVolumeAt root
    empty <- null <$> Dir.listDirectory root
    case mounted of
      Just _ -> say ("Left " <> T.pack root <> " in place: a volume is mounted there.")
      Nothing
        | empty -> removeEmptyWaiting say root
        | otherwise -> say ("Left " <> T.pack root <> " in place: it holds more than the store.")
  where
    root = takeDirectory storeDir

-- | The most links a profile is followed through.
linkHops :: Int
linkHops = 40

removeUserState :: (Text -> IO ()) -> FilePath -> Maybe FilePath -> UserFolders -> IO ()
removeUserState say storeDir record folders = do
  for_ (offDriveFolders folders) $ \folder -> leftInPlace say folder "it is not on a drive."
  for_ (onDrive (fetchCacheFolder folders)) $ \cache ->
    try (kindAt cache) >>= \case
      Left failure -> unopened cache failure
      Right (Just TreeLink)
        -- The record that stays is reached through this link.
        | any (insideFolder cache) record -> leftInPlace say cache "the record of nova-nix pc is still there through it."
        | otherwise -> removeWaiting say cache
      Right _ -> removeOpened (cache </> "fetch")
  for_ (onDrive (NE.head (downloadCacheFolders folders))) $ \cache -> removeOpened (cache </> downloadCacheName)
  candidates <- profileLinks
  -- Every chain is read before any link goes, since one profile may lead
  -- through another.
  judged <- for candidates $ \profile ->
    try (kindAt profile) >>= \case
      Left failure -> Nothing <$ unopened profile failure
      Right Nothing -> pure Nothing
      Right (Just TreeLink) -> Just . (profile,) <$> leadsIntoStore linkHops profile
      Right (Just _) -> pure (Just (profile, False))
  for_ (catMaybes judged) $ \(profile, ours) ->
    if ours
      then do
        removeLink say profile
        -- The lock nova-nix leaves beside a profile goes with its link.
        lock <- kindAt (profile <> ".lock")
        when (lock == Just TreeFile) $ removeWaiting say (profile <> ".lock")
      else leftInPlace say profile ("it is not a link into " <> T.pack storeDir <> ".")
  -- Each folder that holds nothing now, the innermost first.
  for_ (emptiedFolders folders) $ \folder ->
    namesIn folder >>= \case
      Left failure -> unopened folder failure
      Right Nothing -> pure ()
      Right (Just []) -> removeEmptyWaiting say folder
      Right (Just _) -> leftInPlace say folder "it holds more than --remove-store removes."
  where
    onDrive = \case
      OnDrive path -> Just path
      OffDrive _ -> Nothing
    unopened path (failure :: IOException) = leftInPlace say path ("it cannot be opened: " <> T.pack (displayException failure))
    -- Remove what is at a path, unless it is a folder that cannot be opened.
    removeOpened path =
      namesIn path >>= \case
        Left failure -> unopened path failure
        Right _ -> removeWaiting say path
    profileLinks = do
      entries <- case NE.head (stateFolders folders) of
        OnDrive state -> do
          let profiles = state </> "profiles"
          -- One that cannot be opened is named with the emptied folders.
          either (const []) (maybe [] (map (profiles </>))) <$> namesIn profiles
        OffDrive _ -> pure []
      pure $
        [home </> ".nix-profile" | OnDrive home <- [homeFolder folders]]
          <> [state </> "profile" | OnDrive state <- [NE.head (stateFolders folders)]]
          <> filter (not . (".lock" `T.isSuffixOf`) . T.pack) entries
    -- Whether a link leads into the store, by the text of its targets.
    leadsIntoStore hops link
      | hops <= 0 = pure False
      | otherwise = do
          target <- try (Dir.getSymbolicLinkTarget link)
          case target of
            Left (_ :: IOException) -> pure False
            Right named -> case linkHop link named of
              Nothing -> pure False
              Just next
                | insideFolder storeDir next -> pure True
                | otherwise ->
                    try (kindAt next) >>= \case
                      Right (Just TreeLink) -> leadsIntoStore (hops - 1) next
                      (_ :: Either IOException (Maybe TreeKind)) -> pure False

leftInPlace :: (Text -> IO ()) -> FilePath -> Text -> IO ()
leftInPlace say path why = say ("Left " <> T.pack path <> " in place: " <> why)

-- | The names in a folder, 'Nothing' where there is no folder, or why it
-- cannot be opened.
namesIn :: FilePath -> IO (Either IOException (Maybe [FilePath]))
namesIn folder =
  try $
    kindAt folder >>= \case
      Just TreeDirectory -> Just <$> Dir.listDirectory folder
      _ -> pure Nothing

-- | Remove a link as the one entry it is: should a folder with something in it
-- have taken its place, this fails and the folder stays.
removeLink :: (Text -> IO ()) -> FilePath -> IO ()
removeLink say link = do
  attributes <- getFileAttributes link
  let removal = if attributes .&. attributeDirectory == 0 then Dir.removeFile link else Dir.removeDirectoryLink link
  patiently say heldByAnother link removal

-- | Everything in the install's folder but the program, the script, the folder
-- a release arrives in and the lock, which 'removeProgram' takes.  The folder
-- and the lock are what a folder with no program is known by as an install.
removeFiles :: (Text -> IO ()) -> FilePath -> IO ()
removeFiles say root = do
  names <- Dir.listDirectory root
  for_ (filter (not . keptFor [binFolder, uninstallerName, nextName, lockName]) names) $ \name ->
    removeWaiting say (root </> name)
  let bin = root </> binFolder
  kindAt bin >>= \case
    Just TreeDirectory -> do
      inside <- Dir.listDirectory bin
      for_ (filter (not . keptFor [programName]) inside) $ \name -> removeWaiting say (bin </> name)
    -- A link is removed as itself and nothing is read through it.
    Just _ -> removeWaiting say bin
    Nothing -> pure ()
  where
    keptFor kept name = any (sameFolderPath name) kept

-- | What the name of a file that is left to be deleted begins with.
leftoverPrefix :: FilePath
leftoverPrefix = ".nova-nix-removed-"

-- | A name in a folder that nothing has.
leftoverName :: FilePath -> IO FilePath
leftoverName folder = do
  time <- getMonotonicTimeNSec
  let name = folder </> (leftoverPrefix <> showHex time ".exe")
  there <- kindAt name
  maybe (pure name) (const (leftoverName folder)) there

-- | The program, the script and the folder.  A program that removes itself
-- is renamed to beside the folder, and a copy of it deletes it once this one
-- has ended.  Where the folder cannot be removed, the program goes back, so
-- the next run finds it.  An interrupt waits for the end of this, except
-- while it waits for another program.
removeProgram :: (Text -> IO ()) -> FilePath -> FilePath -> IO ()
removeProgram say running root = mask_ $ do
  let program = programIn root
      beside = takeDirectory root
  self <- if running `sameFolderPath` program then Just <$> leftoverName beside else pure Nothing
  case self of
    Nothing -> do
      there <- kindAt program
      for_ there $ \_ -> removeWaiting say program
      removeRest
    Just aside -> do
      let putBack = do
            Dir.createDirectoryIfMissing True (root </> binFolder)
            Dir.renameFile aside program
          stranded (failure :: IOException) =
            say ("nova-nix could not put its program back: " <> T.pack (displayException failure) <> ". It is now " <> T.pack aside <> "; move it back to " <> T.pack program <> " and run the command again.")
      Dir.renameFile program aside
      removeRest `onException` (putBack `catch` stranded)
      deleteOnceEnded say aside beside
  where
    removeRest = do
      for_ [uninstallerName, nextName, lockName] $ \name -> do
        there <- kindAt (root </> name)
        for_ there $ \_ -> removeWaiting say (root </> name)
      for_ [root </> binFolder, root] $ \folder -> do
        there <- kindAt folder
        for_ there $ \_ -> removeEmptyWaiting say folder

-- | Start the copy that deletes the program, which is in the folder, once this
-- process has ended.  Where it cannot be started, the install is removed all
-- the same, and the file is left.
deleteOnceEnded :: (Text -> IO ()) -> FilePath -> FilePath -> IO ()
deleteOnceEnded say program folder = do
  copy <- leftoverName folder
  started <-
    try . withCWString program $ \cProgram ->
      withCWString copy $ \cCopy ->
        withCWString selfDeleteVerb $ \cVerb ->
          withCWString folder $ \cFolder ->
            checked (c_nn_self_delete_start cProgram cCopy cVerb cFolder)
  case started of
    Right () -> pure ()
    Left (failure :: IOException) ->
      say ("Delete " <> T.pack program <> " yourself: nova-nix could not arrange to: " <> T.pack (displayException failure))

-- | Make a call of the C that answers an error code and names the call that
-- failed, and throw its failure.
checked :: (Ptr CString -> IO CULong) -> IO ()
checked call =
  with nullPtr $ \failed -> do
    code <- call failed
    unless (code == 0) $ do
      name <- peek failed
      called <- if name == nullPtr then pure "nn_self_delete" else peekCString name
      failWith called (fromIntegral code)

-- | The first argument of the command line of the copy.
selfDeleteVerb :: String
selfDeleteVerb = "self-delete-finish"

-- | The work of the copy of the program that deletes the program an
-- uninstall ran, for a command line that asks for it, and 'Nothing' for any
-- other.  The command line is this program's own to write.
finishSelfDelete :: [String] -> Maybe (IO ExitCode)
finishSelfDelete = \case
  [verb, program, caller, running] | verb == selfDeleteVerb -> Just $ do
    finished <-
      try . withCWString program $ \cProgram ->
        withCWString caller $ \cCaller ->
          withCWString running $ \cRunning ->
            checked (c_nn_self_delete_finish cProgram cCaller cRunning)
    case finished of
      Right () -> pure ExitSuccess
      Left (failure :: IOException) -> ExitFailure 1 <$ hPutStrLn stderr ("error: " <> displayException failure)
  _ -> Nothing

-- It waits until the copy runs.
foreign import ccall safe "nn_self_delete_start"
  c_nn_self_delete_start :: CWString -> CWString -> CWString -> CWString -> Ptr CString -> IO CULong

-- It waits for another process.
foreign import ccall safe "nn_self_delete_finish"
  c_nn_self_delete_finish :: CWString -> CWString -> CWString -> Ptr CString -> IO CULong
