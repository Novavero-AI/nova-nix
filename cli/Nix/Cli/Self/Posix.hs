{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix self uninstall@ on a POSIX machine: the look at it, which
-- answers what "Nix.Cli.Self.Posix.Plan" plans by, and the doing of each
-- step.
module Nix.Cli.Self.Posix
  ( thisMachine,

    -- * A machine at places of its own
    Places (..),
    machineAt,

    -- * What @self uninstall --daemon@ does too ("Nix.Cli.Self.Posix.Daemon")
    thisPlaces,
    userState,
    takeOutLines,
    runAsRoot,

    -- * What an install does too ("Nix.Cli.Self.Posix.Install")
    CommonPlaces (..),
    commonPlaces,
    installFolder,
    asRoot,
    runStorePart,
    attempt,
    holdFolder,
    letGoFolder,
    statusAt,
    kindOf,
    kindAt,
    placeAt,
    ownHome,
    unclaimedRoot,
    readStartup,
    putStartup,
    leftAsItWas,
  )
where

import Control.Exception (IOException, try)
import Control.Monad (filterM, join, mfilter, unless, void, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, writeIORef)
import Data.List (sortOn)
import Data.List.NonEmpty (toList)
import Data.Maybe (isJust, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Cli.Exchange (binFolder, lockName, nextName, posixInstallName, programEntry)
import Nix.Cli.Self.Plan (Place (..), StoreFate (..), StorePart (..), storePartArguments, storePartFailed)
import Nix.Cli.Self.Posix.Files (attempt, kindAt, kindOf, renameOver, statusAt)
import Nix.Cli.Self.Posix.Plan (Found (..), NixRoot (..), Step (..), VolumeRemoval (..), VolumeUse (..), everyUserMarks, insideStore, placeOf, takesStore)
import qualified Nix.Cli.Self.Posix.Volume as Volume
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..), ZshReads (..), installerLines, startupFiles, strayNotes, withoutInstallerLines, withoutLines)
import Nix.Cli.Self.UserState (UserState (..), leftInPlace)
import qualified Nix.Cli.Self.UserState as UserState
import Nix.ErrorText (ioFailureMessage)
import Nix.Fetch.CacheHome (cacheDirectory, fetchCacheDirectory, readCacheHome)
import Nix.Logger (plainLogger)
import Nix.Process (runOnConsole)
import Nix.Profile.Generation (ProfileEnvironment (..), readHome, readProfileEnvironment, stateDirectory)
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import Nix.Store.Tree (removeTree)
import Nix.Store.TreeWalk (TreeKind (..))
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (FileLock, SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (dropTrailingPathSeparator, isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO (IOMode (..), openBinaryTempFile, openBinaryTempFileWithDefaultPermissions, withBinaryFile)
import System.Info (os)
import qualified System.OsPath as OP
import qualified System.Posix.Files as Posix
import System.Posix.Types (UserID)
import qualified System.Posix.User as User
import qualified System.Process as Process

-- | What the places of an install and of an uninstall both have.
data CommonPlaces = CommonPlaces
  { placeHome :: !FilePath,
    placeStartup :: ![StartupFile],
    -- | The store directory, in the folder that taking and leaving it takes
    -- root for.
    placeStoreDir :: !FilePath,
    -- | The marks of an install for every user ('everyUserMarks').
    placeEveryUser :: ![FilePath],
    -- | The program that runs.
    placeProgram :: !FilePath,
    placeUser, placeRootUser :: !UserID,
    -- | Run a program that does what takes root, on this console and in @\/@,
    -- and answer how it ended.
    placeRun :: !(FilePath -> [String] -> IO ExitCode),
    -- | The store's volume, where the system keeps the store on one.
    placeVolume :: !(Maybe Volume.System)
  }

-- | Those of this machine, or why there are none.
commonPlaces :: (Text -> IO ()) -> IO (Either Text CommonPlaces)
commonPlaces say = do
  named <- mfilter isAbsolute <$> lookupEnv "HOME"
  there <- traverse Dir.doesDirectoryExist named
  case named of
    Just home | there == Just True -> do
      zdotdir <- lookupEnv "ZDOTDIR"
      configHome <- lookupEnv "XDG_CONFIG_HOME"
      program <- getExecutablePath >>= Dir.canonicalizePath
      user <- User.getEffectiveUserID
      pure $
        Right
          CommonPlaces
            { placeHome = home,
              placeStartup = startupFiles (if onMac then ZprofileAlone else BothZshFiles) home zdotdir configHome,
              placeStoreDir = unStoreDir defaultStoreDir,
              placeEveryUser = everyUserMarks,
              placeProgram = program,
              placeUser = user,
              placeRootUser = 0,
              placeRun = \command arguments -> runOnConsole (Process.proc command arguments) {Process.cwd = Just "/"},
              placeVolume = if onMac then Just (Volume.macSystem say) else Nothing
            }
    _ -> pure (Left "HOME names no home folder")
  where
    onMac = os == "darwin"

-- | Where the parts of an install are.
data Places = Places
  { placeCommon :: !CommonPlaces,
    -- | The fetches, the downloads, the home and the profiles, as
    -- "Nix.Cli.Self.UserState" names them.
    placeFetches, placeDownloads, placeProfileHome, placeState :: !FilePath
  }

-- | This machine, given where to say what a step passes over or leaves.
thisMachine :: (Text -> IO ()) -> IO (Either Text (Machine StoreFate Found Step))
thisMachine say = thisPlaces say >>= traverse (machineAt say)

-- | The places of this machine, or why there are none.
thisPlaces :: (Text -> IO ()) -> IO (Either Text Places)
thisPlaces say =
  commonPlaces say >>= \case
    Left why -> pure (Left why)
    Right common -> do
      let quiet = plainLogger (\_ _ -> pure ()) (\_ -> pure ())
          folder = fmap dropTrailingPathSeparator . OP.decodeFS
      cache <- readCacheHome (readHome quiet)
      profile <- readProfileEnvironment (readHome quiet)
      case (,) <$> cache <*> profile of
        Left why -> pure (Left why)
        Right (cacheHome, environment) -> do
          fetches <- fetchCacheDirectory
          downloads <- folder (cacheDirectory cacheHome)
          profileHome <- folder (peHome environment)
          state <- folder (stateDirectory environment)
          pure $
            Right
              Places
                { placeCommon = common,
                  placeFetches = takeDirectory fetches,
                  placeDownloads = downloads,
                  placeProfileHome = profileHome,
                  placeState = state
                }

-- | Run a program as root, through @sudo@ where the user is another, and
-- answer whether it succeeded.
asRoot :: CommonPlaces -> FilePath -> [String] -> IO Bool
asRoot common command arguments =
  either (const False) (== ExitSuccess)
    <$> attempt
      ( if placeUser common == placeRootUser common
          then placeRun common command arguments
          else placeRun common "/usr/bin/sudo" (["--", command] <> arguments)
      )

-- | Have root do its part for the store's volume ('runAsRoot').
runStorePart :: CommonPlaces -> StorePart -> IO (Either Text ())
runStorePart common part = runAsRoot common (storePartArguments part (fromIntegral (placeUser common)))

-- | Have the program do its part as root, through @sudo@, given the
-- arguments, and say why it was not done.  Where @sudo@ did not run it, the
-- answer is the command for a person to run as root another way.  It does not
-- say where the program is, since a release that an upgrade or the installer
-- unpacked goes once it ends.
runAsRoot :: CommonPlaces -> [String] -> IO (Either Text ())
runAsRoot common arguments = do
  ran <- attempt (placeRun common "/usr/bin/sudo" (["--set-home", "--", placeProgram common] <> arguments))
  pure $ case ran of
    Right ExitSuccess -> Right ()
    Right (ExitFailure status) | status == storePartFailed -> Left "the part that takes root did not finish, for the reason above"
    _ -> Left ("sudo did not run it; to do it another way, run as root: nova-nix " <> T.pack (unwords arguments))

-- | The install at the places given.
machineAt :: (Text -> IO ()) -> Places -> IO (Machine StoreFate Found Step)
machineAt say places = do
  held <- newIORef Nothing
  let root = installFolder (placeCommon places)
  pure
    Machine
      { machineLook = look places,
        machineHold = holdFolder held root,
        machinePerform = \step -> join <$> attempt (perform say places step),
        machineLetGo = letGoFolder held
      }

-- | Take the lock of an install's folder, where that is a folder, and keep it.
holdFolder :: IORef (Maybe FileLock) -> FilePath -> IO (Either Text ())
holdFolder held root =
  kindAt root >>= \case
    Just TreeDirectory ->
      tryLockFile (root </> lockName) Exclusive >>= \case
        Nothing -> pure (Left "another run that changes this install is at work; run the command again when it ends")
        Just lock -> Right () <$ writeIORef held (Just lock)
    _ -> pure (Right ())

-- | Give back the lock that 'holdFolder' took, if it took one.
letGoFolder :: IORef (Maybe FileLock) -> IO ()
letGoFolder held = atomicModifyIORef' held (\lock -> (Nothing, lock)) >>= traverse_ unlockFile

-- | The folder of an install for the user alone.
installFolder :: CommonPlaces -> FilePath
installFolder common = placeHome common </> posixInstallName

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | Whether the home folder is not another account's, as it is under @su -m@.
ownHome :: CommonPlaces -> IO Bool
ownHome common =
  either (\(_ :: IOException) -> True) ((== placeUser common) . Posix.fileOwner)
    <$> try (Posix.getFileStatus (placeHome common))

look :: Places -> StoreFate -> IO Found
look places fate = do
  own <- placeAt (installFolder (placeCommon places))
  everyUser <- any isJust <$> traverse statusAt (placeEveryUser (placeCommon places))
  ownsHome <- ownHome (placeCommon places)
  let removes = fate == RemoveStore
      store = placeStoreDir (placeCommon places)
  storeThere <- (== Just TreeDirectory) <$> kindAt store
  (volume, volumeRefusals) <- if removes then lookRemoval (placeCommon places) else pure (NoVolumeRemoval, [])
  -- macOS makes the folder of the store and removes it, and the volume takes
  -- the store with it.
  nixRoot <- if removes && isNothing (placeVolume (placeCommon places)) then nixRootAt places [takeFileName store] else pure NoNixRoot
  refusals <- if removes && not (takesStore volume) then storeRefusals places else pure []
  startup <- traverse startupAt (placeStartup (placeCommon places))
  runs <-
    if storeThere
      then (`insideStore` placeProgram (placeCommon places)) <$> Dir.canonicalizePath store
      else pure False
  pure
    Found
      { foundHome = placeHome (placeCommon places),
        foundOwnHome = ownsHome,
        foundRoot = installFolder (placeCommon places),
        foundOwn = own,
        foundEveryUser = everyUser,
        foundStoreDir = store,
        foundStore = storeThere,
        foundNixRoot = nixRoot,
        foundStoreRefusals = volumeRefusals <> refusals,
        foundVolume = volume,
        foundStartup = [file | (file, True, _) <- startup],
        foundStartupNotes = concat [notes | (_, _, notes) <- startup],
        foundRunsFromStore = runs
      }

-- | What root has to remove of the store's volume, or why it cannot.
lookRemoval :: CommonPlaces -> IO (VolumeRemoval, [Text])
lookRemoval common = case placeVolume common of
  Nothing -> pure (NoVolumeRemoval, [])
  Just system ->
    Volume.lookVolume system Volume.AsUser (placeUser common) >>= \case
      Left why -> pure (NoVolumeRemoval, [why])
      Right facts -> pure $ case Volumes.removeSteps (Volume.systemNix system) facts of
        Left refusals -> (NoVolumeRemoval, map Volumes.refusalText (toList refusals))
        Right [] -> (NoVolumeRemoval, [])
        Right steps ->
          ( case [volume | Volumes.DeleteVolume uuid <- steps, volume <- Volumes.factVolumes facts, Volumes.volumeUuid volume == uuid] of
              [volume] -> RemoveVolume (Volumes.volumeUuid volume) (useOf volume)
              _ -> RemoveRecords,
            [Volumes.rootAccountText | placeUser common == placeRootUser common]
          )
        where
          useOf volume
            | Volumes.volumeMount volume == Just (Volume.systemNix system) = AtNix
            | otherwise = NotAtNix

placeAt :: FilePath -> IO Place
placeAt root =
  kindAt root >>= \case
    Nothing -> pure NoFolder
    Just TreeDirectory -> do
      names <- Dir.listDirectory root
      program <- Dir.doesFileExist (root </> programEntry)
      emptyBin <-
        kindAt (root </> binFolder) >>= \case
          Nothing -> pure True
          Just TreeDirectory -> null <$> Dir.listDirectory (root </> binFolder)
          Just _ -> pure False
      pure (placeOf names program emptyBin)
    Just _ -> pure HoldsSomethingElse

-- | What a folder that holds a store holds where it is root's, another than
-- the user, and holds nothing but what a new filesystem has, given the two.
-- One that cannot be read is not such a folder.
unclaimedRoot :: UserID -> UserID -> FilePath -> IO (Maybe [FilePath])
unclaimedRoot rootUser user root =
  statusAt root >>= \case
    Just status
      | Posix.isDirectory status,
        Posix.fileOwner status == rootUser,
        rootUser /= user ->
          either (\(_ :: IOException) -> Nothing) (mfilter (all (== "lost+found")) . Just) <$> try (Dir.listDirectory root)
    _ -> pure Nothing

-- | What is to become of the folder of the store, given the names in it that
-- are gone by then.
nixRootAt :: Places -> [FilePath] -> IO NixRoot
nixRootAt places going =
  statusAt root >>= \case
    Nothing -> pure NoNixRoot
    Just status
      | not (Posix.isDirectory status) -> pure (stays "it is no folder")
      | otherwise -> do
          above <- Posix.getFileStatus (takeDirectory root)
          unclaimed <- unclaimedRoot (placeRootUser (placeCommon places)) (placeUser (placeCommon places)) root
          if Posix.deviceID above /= Posix.deviceID status
            then pure (stays "a volume is mounted there")
            else case unclaimed of
              -- rmdir takes an empty folder alone.
              Just [] -> pure (NixRootStays (left "it is root's" <> byHand root))
              Just _ -> pure (stays "it is root's")
              Nothing
                | Posix.fileOwner status /= placeUser (placeCommon places) -> pure (stays "it is not yours")
                | otherwise -> do
                    names <- Dir.listDirectory root
                    pure (if all (`elem` going) names then NixRootGoes else stays "it holds more than the store")
  where
    root = takeDirectory (placeStoreDir (placeCommon places))
    left why = "Left " <> T.pack root <> " in place: " <> why
    stays = NixRootStays . left

-- | The command that removes an empty folder of the store.
byHand :: FilePath -> Text
byHand root = "; to remove it, run: sudo rmdir " <> T.pack root

-- | Why the store is not the user's to remove, every reason there is.
storeRefusals :: Places -> IO [Text]
storeRefusals places = do
  links <- filterM (fmap (== Just TreeLink) . kindAt) [root, store]
  if not (null links)
    then pure [T.pack link <> " is a symbolic link" | link <- links]
    else do
      -- A root's folder with nothing in it holds no one's store, and is left.
      unclaimed <- unclaimedRoot (placeRootUser (placeCommon places)) (placeUser (placeCommon places)) root
      others <- filterM anothers ([root | isNothing unclaimed] <> [store])
      upstream <- upstreamManagedRefusal DeletesUpstreamPaths (StoreDir store)
      devices <- traverse (fmap (fmap Posix.deviceID) . statusAt) [root, store]
      let mounted = case devices of
            [Just above, Just below] | above /= below -> [T.pack store <> " has a volume mounted on it, which has to be unmounted first"]
            _ -> []
      pure (mounted <> [T.pack path <> " belongs to another account" | path <- others] <> maybe [] pure upstream)
  where
    store = placeStoreDir (placeCommon places)
    root = takeDirectory store
    anothers path = maybe False ((/= placeUser (placeCommon places)) . Posix.fileOwner) <$> statusAt path

-- | A startup file, whether it holds what is the installer's to remove, and
-- what is to be said of it.
startupAt :: StartupFile -> IO (StartupFile, Bool, [Text])
startupAt file@(StartupFile path dialect _) =
  readStartup path >>= \case
    Left why -> pure (file, False, [why])
    Right Nothing -> pure (file, False, [])
    Right (Just bytes) -> do
      link <- (== Just TreeLink) <$> kindAt path
      -- The fish file holds the installer's lines alone, so an empty one is
      -- what a run that was cut short leaves.
      let ours = withoutInstallerLines dialect bytes /= bytes || dialect == Fish && BS.null bytes && not link
      pure (file, ours, strayNotes (installerLines dialect) path bytes)

-- | What a startup file holds, where it is there, or why it cannot be read.
readStartup :: FilePath -> IO (Either Text (Maybe ByteString))
readStartup path =
  first (("Cannot read " <> T.pack path <> ": ") <>)
    <$> attempt (Dir.doesFileExist path >>= \there -> if there then Just <$> BS.readFile path else pure Nothing)

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

-- | A variable may name a folder by a relative path, which names no one
-- place, so nothing is looked for there.
userState :: (Text -> IO ()) -> Places -> IO ()
userState say places = do
  for_ [placeDownloads places, placeState places] $ \folder ->
    unless (isAbsolute folder) $ leftInPlace say folder "it is not an absolute path."
  let absolute = mfilter isAbsolute . Just
      store = placeStoreDir (placeCommon places)
  UserState.removeUserState
    say
    UserState
      { stateFetches = absolute (placeFetches places),
        stateDownloads = absolute (placeDownloads places),
        stateHome = absolute (placeProfileHome places),
        stateProfiles = absolute (placeState places),
        stateEmptied =
          sortOn (Down . length) . nubOrd . filter isAbsolute $
            [placeFetches places, placeDownloads places, placeState places </> "profiles", placeState places],
        stateStore = store,
        stateKind = kindAt,
        stateRemove = removeTree,
        stateRemoveEmpty = Dir.removeDirectory,
        stateRemoveLink = Dir.removeFile,
        -- A relative target is taken from the folder of the link.
        stateLeads = \link target -> Just (takeDirectory link </> target),
        stateInStore = insideStore store,
        stateKeepsLink = const Nothing
      }

perform :: (Text -> IO ()) -> Places -> Step -> IO (Either Text ())
perform say places = \case
  RemoveStoreVolume _ -> runStorePart (placeCommon places) TakeDownStore
  RemoveStoreTree store -> done (removeTree store)
  RemoveNixRoot root ->
    done $
      nixRootAt places [] >>= \case
        NoNixRoot -> pure ()
        NixRootStays why -> say why
        NixRootGoes -> do
          removed <- asRoot (placeCommon places) "/bin/rmdir" [root]
          unless removed $
            leftInPlace say root ("/bin/rmdir did not remove it" <> byHand root)
  RemoveUserState -> done (userState say places)
  RemoveStartupLines (StartupFile path dialect _) ->
    -- The fish file holds the installer's lines alone.
    done (leftAsItWas say path (takeOutLines (dialect == Fish) (installerLines dialect) path))
  RemoveFiles root -> done $ do
    let bin = root </> binFolder
    kindAt bin >>= \case
      Just TreeDirectory -> Dir.listDirectory bin >>= traverse_ (removeTree . (bin </>)) . filter (/= takeFileName programEntry)
      _ -> removeTree bin
    names <- Dir.listDirectory root
    -- The folder a release arrives in goes last: with the lock it says what
    -- this is where there is no program.
    for_ (sortOn (== nextName) (filter (`notElem` [binFolder, lockName]) names)) (removeTree . (root </>))
  RemoveProgram root -> done $ do
    removeTree (root </> programEntry)
    -- With the program gone, a folder that will not go is no failed step:
    -- NFS keeps the file of a running program in it.
    let folders =
          for_ [root </> binFolder, root] $ \folder -> do
            kind <- kindAt folder
            when (kind == Just TreeDirectory) (Dir.removeDirectory folder)
    try (removeTree (root </> lockName) >> folders) >>= \case
      Left (failure :: IOException) -> leftInPlace say root (ioFailureMessage failure <> "; to remove it, run: rm -r " <> T.pack root)
      Right () -> pure ()
  where
    done = fmap Right

-- | Take these lines out of a startup file, and where the file is one that
-- goes once nothing is left in it, remove it then.
takeOutLines :: Bool -> [ByteString] -> FilePath -> IO ()
takeOutLines goes ours path = do
  kept <- putStartup path (withoutLines ours)
  link <- (== Just TreeLink) <$> kindAt path
  when (goes && BS.null kept && not link) (Dir.removeFile path)

-- | Do a thing to a startup file, and where that fails say that it is left.
leftAsItWas :: (Text -> IO ()) -> FilePath -> IO () -> IO ()
leftAsItWas say path act =
  attempt act >>= either (say . (("Left " <> T.pack path <> " as it was: ") <>)) pure

-- | Put new bytes in the file a startup file leads to, made where it is not
-- there, by a new one beside it renamed over it, so that a run cut short
-- leaves a whole file.  A file that keeps its bytes is not written.  It
-- answers the bytes.
putStartup :: FilePath -> (ByteString -> ByteString) -> IO ByteString
putStartup path change = do
  target <- Dir.canonicalizePath path
  status <- statusAt target
  -- A link that leads to nothing fails here: what it names is not made.
  link <- (== Just TreeLink) <$> kindAt path
  when (link && isNothing status) $ void (Posix.getFileStatus path)
  bytes <- maybe (pure BS.empty) (const (BS.readFile target)) status
  let changed = change bytes
      -- A new file has the mode the process's file mask gives one.
      create = maybe openBinaryTempFileWithDefaultPermissions (const openBinaryTempFile) status
  unless (changed == bytes) $ do
    case status of
      Nothing -> Dir.createDirectoryIfMissing True (takeDirectory target)
      -- A file that cannot be written fails here: the rename would replace
      -- it all the same.
      Just _ -> withBinaryFile target AppendMode (\_ -> pure ())
    renameOver
      (create (takeDirectory target) (takeFileName target <> posixInstallName))
      ( \temporary -> for_ status $ \kept -> do
          -- The owner first, since a change of owner can clear mode bits.
          Posix.setOwnerAndGroup temporary (Posix.fileOwner kept) (Posix.fileGroup kept)
          Posix.setFileMode temporary (Posix.fileMode kept)
      )
      changed
      target
  pure changed
