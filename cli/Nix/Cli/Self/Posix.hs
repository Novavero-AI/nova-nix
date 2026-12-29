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
  )
where

import Control.Exception (IOException, bracketOnError, displayException, try)
import Control.Monad (filterM, mfilter, unless, when)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', newIORef, writeIORef)
import Data.List (sortOn)
import Data.Maybe (isJust, isNothing)
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Cli.Exchange (binFolder, lockName, nextName, posixInstallName, programEntry)
import Nix.Cli.Self.Plan (Place (..), StoreFate (..))
import Nix.Cli.Self.Posix.Plan
import Nix.Cli.Self.Run (Machine (..))
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..), lineMark, startupFiles, strayLines, withoutInstallerLines)
import Nix.Cli.Self.UserState (UserState (..), leftInPlace)
import qualified Nix.Cli.Self.UserState as UserState
import Nix.Fetch.CacheHome (cacheDirectory, fetchCacheDirectory, readCacheHome)
import Nix.Logger (plainLogger)
import Nix.Process (runOnConsole)
import Nix.Profile.Generation (ProfileEnvironment (..), readHome, readProfileEnvironment, stateDirectory)
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import Nix.Store.Tree (flushFile, removeTree)
import Nix.Store.TreeWalk (TreeKind (..))
import Nix.Store.Upstream (UpstreamHazard (..), upstreamManagedRefusal)
import qualified System.Directory as Dir
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (dropTrailingPathSeparator, isAbsolute, takeDirectory, takeFileName, (</>))
import System.IO (IOMode (..), hClose, openBinaryTempFile, withBinaryFile)
import System.IO.Error (isDoesNotExistError)
import qualified System.OsPath as OP
import qualified System.Posix.Files as Posix
import System.Posix.Types (UserID)
import qualified System.Posix.User as User
import qualified System.Process as Process

-- | Where the parts of an install are.
data Places = Places
  { placeHome :: !FilePath,
    placeStartup :: ![StartupFile],
    -- | The store directory, in the folder that taking and leaving it takes
    -- root for.
    placeStoreDir :: !FilePath,
    -- | The marks of an install for every user ('everyUserMarks').
    placeEveryUser :: ![FilePath],
    -- | The fetches, the downloads, the home and the profiles, as
    -- "Nix.Cli.Self.UserState" names them.
    placeFetches, placeDownloads, placeProfileHome, placeState :: !FilePath,
    -- | The program that runs.
    placeProgram :: !FilePath,
    placeUser, placeRootUser :: !UserID,
    -- | Run a program that does what takes root, and answer whether it did.
    placeRun :: !(FilePath -> [String] -> IO Bool)
  }

-- | This machine, given where to say what a step passes over or leaves.
thisMachine :: (Text -> IO ()) -> IO (Either Text (Machine StoreFate Found Step))
thisMachine say = do
  named <- mfilter isAbsolute <$> lookupEnv "HOME"
  there <- traverse Dir.doesDirectoryExist named
  case named of
    Just home | there == Just True -> do
      zdotdir <- lookupEnv "ZDOTDIR"
      configHome <- lookupEnv "XDG_CONFIG_HOME"
      program <- getExecutablePath >>= Dir.canonicalizePath
      user <- User.getEffectiveUserID
      let quiet = plainLogger (\_ _ -> pure ()) (\_ -> pure ())
          folder = fmap dropTrailingPathSeparator . OP.decodeFS
      cache <- readCacheHome (readHome quiet)
      profile <- readProfileEnvironment quiet
      case (,) <$> cache <*> profile of
        Left why -> pure (Left why)
        Right (cacheHome, environment) -> do
          fetches <- fetchCacheDirectory
          downloads <- folder (cacheDirectory cacheHome)
          profileHome <- folder (peHome environment)
          state <- folder (stateDirectory environment)
          Right
            <$> machineAt
              say
              Places
                { placeHome = home,
                  placeStartup = startupFiles home zdotdir configHome,
                  placeStoreDir = unStoreDir defaultStoreDir,
                  placeEveryUser = everyUserMarks,
                  placeFetches = takeDirectory fetches,
                  placeDownloads = downloads,
                  placeProfileHome = profileHome,
                  placeState = state,
                  placeProgram = program,
                  placeUser = user,
                  placeRootUser = 0,
                  placeRun = \command arguments -> (== ExitSuccess) <$> runOnConsole (Process.proc command arguments)
                }
    _ -> pure (Left "HOME names no home folder")

-- | The install at the places given.
machineAt :: (Text -> IO ()) -> Places -> IO (Machine StoreFate Found Step)
machineAt say places = do
  held <- newIORef Nothing
  let root = installRoot places
  pure
    Machine
      { machineLook = look places,
        machineHold =
          kindAt root >>= \case
            Just TreeDirectory ->
              tryLockFile (root </> lockName) Exclusive >>= \case
                Nothing -> pure (Left "another run that changes this install is at work; run the command again when it ends")
                Just lock -> Right () <$ writeIORef held (Just lock)
            _ -> pure (Right ()),
        machinePerform = \step ->
          try (perform say places step) >>= \case
            Left (failure :: IOException) -> pure (Left (T.pack (displayException failure)))
            Right () -> pure (Right ()),
        machineLetGo = atomicModifyIORef' held (\lock -> (Nothing, lock)) >>= traverse_ unlockFile
      }

installRoot :: Places -> FilePath
installRoot places = placeHome places </> posixInstallName

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | The status of what is at a path, a link as itself, if anything is.
statusAt :: FilePath -> IO (Maybe Posix.FileStatus)
statusAt path =
  try (Posix.getSymbolicLinkStatus path) >>= \case
    Right status -> pure (Just status)
    Left failure
      | isDoesNotExistError failure -> pure Nothing
      | otherwise -> ioError failure

kindAt :: FilePath -> IO (Maybe TreeKind)
kindAt path = fmap kind <$> statusAt path
  where
    kind status
      | Posix.isSymbolicLink status = TreeLink
      | Posix.isDirectory status = TreeDirectory
      | otherwise = TreeFile

look :: Places -> StoreFate -> IO Found
look places fate = do
  own <- placeAt (installRoot places)
  everyUser <- any isJust <$> traverse statusAt (placeEveryUser places)
  homeStatus <- try (Posix.getFileStatus (placeHome places))
  let removes = fate == RemoveStore
      store = placeStoreDir places
  storeThere <- (== Just TreeDirectory) <$> kindAt store
  nixRoot <- if removes then nixRootAt places [takeFileName store] else pure NoNixRoot
  refusals <- if removes then storeRefusals places else pure []
  startup <- traverse startupAt (placeStartup places)
  runs <-
    if storeThere
      then (`insideStore` placeProgram places) <$> Dir.canonicalizePath store
      else pure False
  pure
    Found
      { foundHome = placeHome places,
        foundOwnHome = either (\(_ :: IOException) -> True) ((== placeUser places) . Posix.fileOwner) homeStatus,
        foundRoot = installRoot places,
        foundOwn = own,
        foundEveryUser = everyUser,
        foundStoreDir = store,
        foundStore = storeThere,
        foundNixRoot = nixRoot,
        foundStoreRefusals = refusals,
        foundStartup = [file | (file, True, _) <- startup],
        foundStartupNotes = concat [notes | (_, _, notes) <- startup],
        foundRunsFromStore = runs
      }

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

-- | What the folder of the store holds where it is root's, another than the
-- user, and holds nothing but what a new filesystem has.  One that cannot be
-- read is not such a folder.
unclaimedRoot :: Places -> IO (Maybe [FilePath])
unclaimedRoot places =
  statusAt root >>= \case
    Just status
      | Posix.fileOwner status == placeRootUser places,
        placeRootUser places /= placeUser places ->
          either (\(_ :: IOException) -> Nothing) (mfilter (all (== "lost+found")) . Just) <$> try (Dir.listDirectory root)
    _ -> pure Nothing
  where
    root = takeDirectory (placeStoreDir places)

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
          unclaimed <- unclaimedRoot places
          if Posix.deviceID above /= Posix.deviceID status
            then pure (stays "a volume is mounted there")
            else case unclaimed of
              -- rmdir takes an empty folder alone.
              Just [] -> pure (NixRootStays (left "it is root's" <> byHand root))
              Just _ -> pure (stays "it is root's")
              Nothing
                | Posix.fileOwner status /= placeUser places -> pure (stays "it is not yours")
                | otherwise -> do
                    names <- Dir.listDirectory root
                    pure (if all (`elem` going) names then NixRootGoes else stays "it holds more than the store")
  where
    root = takeDirectory (placeStoreDir places)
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
      unclaimed <- unclaimedRoot places
      others <- filterM anothers ([root | isNothing unclaimed] <> [store])
      upstream <- upstreamManagedRefusal DeletesUpstreamPaths (StoreDir store)
      devices <- traverse (fmap (fmap Posix.deviceID) . statusAt) [root, store]
      let mounted = case devices of
            [Just above, Just below] | above /= below -> [T.pack store <> " has a volume mounted on it, which has to be unmounted first"]
            _ -> []
      pure (mounted <> [T.pack path <> " belongs to another account" | path <- others] <> maybe [] pure upstream)
  where
    store = placeStoreDir places
    root = takeDirectory store
    anothers path = maybe False ((/= placeUser places) . Posix.fileOwner) <$> statusAt path

-- | A startup file, whether it holds what is the installer's to remove, and
-- what is to be said of it.
startupAt :: StartupFile -> IO (StartupFile, Bool, [Text])
startupAt file@(StartupFile path dialect) =
  try (Dir.doesFileExist path >>= \there -> if there then Just <$> BS.readFile path else pure Nothing) >>= \case
    Left (failure :: IOException) -> pure (file, False, ["Cannot read " <> T.pack path <> ": " <> T.pack (displayException failure)])
    Right Nothing -> pure (file, False, [])
    Right (Just bytes) -> do
      link <- (== Just TreeLink) <$> kindAt path
      -- The fish file holds the installer's lines alone, so an empty one is
      -- what a run that was cut short leaves.
      let ours = withoutInstallerLines dialect bytes /= bytes || dialect == Fish && BS.null bytes && not link
      pure (file, ours, map stray (strayLines dialect bytes))
  where
    stray line = T.pack path <> " keeps a line that ends with '" <> TE.decodeUtf8Lenient lineMark <> "' and is not the installer's: " <> TE.decodeUtf8Lenient line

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
      store = placeStoreDir places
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

perform :: (Text -> IO ()) -> Places -> Step -> IO ()
perform say places = \case
  RemoveStoreTree store -> removeTree store
  RemoveNixRoot root ->
    nixRootAt places [] >>= \case
      NoNixRoot -> pure ()
      NixRootStays why -> say why
      NixRootGoes -> do
        let rmdir = "/bin/rmdir"
        removed <-
          try $
            if placeUser places == placeRootUser places
              then placeRun places rmdir [root]
              else placeRun places "/usr/bin/sudo" ["--", rmdir, root]
        unless (either (\(_ :: IOException) -> False) id removed) $
          leftInPlace say root ("/bin/rmdir did not remove it" <> byHand root)
  RemoveUserState -> userState say places
  RemoveStartupLines file ->
    try (rewriteWithout file) >>= \case
      Left (failure :: IOException) -> say ("Left " <> T.pack (startupPath file) <> " as it was: " <> T.pack (displayException failure))
      Right () -> pure ()
  RemoveFiles root -> do
    let bin = root </> binFolder
    kindAt bin >>= \case
      Just TreeDirectory -> Dir.listDirectory bin >>= traverse_ (removeTree . (bin </>)) . filter (/= takeFileName programEntry)
      _ -> removeTree bin
    names <- Dir.listDirectory root
    -- The folder a release arrives in goes last: with the lock it says what
    -- this is where there is no program.
    for_ (sortOn (== nextName) (filter (`notElem` [binFolder, lockName]) names)) (removeTree . (root </>))
  RemoveProgram root -> do
    removeTree (root </> programEntry)
    -- With the program gone, a folder that will not go is no failed step:
    -- NFS keeps the file of a running program in it.
    let folders =
          for_ [root </> binFolder, root] $ \folder -> do
            kind <- kindAt folder
            when (kind == Just TreeDirectory) (Dir.removeDirectory folder)
    try (removeTree (root </> lockName) >> folders) >>= \case
      Left (failure :: IOException) -> leftInPlace say root (T.pack (displayException failure) <> "; to remove it, run: rm -r " <> T.pack root)
      Right () -> pure ()

-- | Take the installer's lines out of the file a startup file leads to, by a
-- new one beside it renamed over it, so that a run cut short leaves a whole
-- file.  The fish file goes once nothing is left in it.
rewriteWithout :: StartupFile -> IO ()
rewriteWithout (StartupFile path dialect) = do
  target <- Dir.canonicalizePath path
  bytes <- BS.readFile target
  let kept = withoutInstallerLines dialect bytes
  unless (kept == bytes) $ do
    -- A file that cannot be written fails here: the rename would replace it
    -- all the same.
    withBinaryFile target AppendMode (\_ -> pure ())
    status <- Posix.getFileStatus target
    bracketOnError
      (openBinaryTempFile (takeDirectory target) (takeFileName target <> posixInstallName))
      (\(temporary, handle) -> hClose handle >> Dir.removeFile temporary)
      $ \(temporary, handle) -> do
        BS.hPut handle kept
        hClose handle
        -- The owner first, since a change of owner can clear mode bits.
        Posix.setOwnerAndGroup temporary (Posix.fileOwner status) (Posix.fileGroup status)
        Posix.setFileMode temporary (Posix.fileMode status)
        flushFile temporary
        Dir.renameFile temporary target
  link <- (== Just TreeLink) <$> kindAt path
  when (dialect == Fish && BS.null kept && not link) (Dir.removeFile path)
