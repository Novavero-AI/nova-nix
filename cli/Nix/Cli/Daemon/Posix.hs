{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix daemon install@ and @daemon uninstall@ on a POSIX machine: the
-- looks at it, which answer what "Nix.Cli.Daemon.Posix.Plan" and
-- "Nix.Cli.Daemon.Posix.InstallPlan" plan by, and the doing of each step.
--
-- The process is root and the trees it walks were written by other
-- accounts, so the store is walked from directories held open: an entry is
-- opened by its name in the folder that holds it, no link is followed, and
-- what is judged is what is changed.
module Nix.Cli.Daemon.Posix
  ( Places (..),
    Accounts (..),
    thisMachine,
    lookAt,
    lookToInstall,
    perform,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (bracket, try)
import Control.Monad (filterM, foldM, mfilter, unless, when)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (intercalate, nub)
import Data.List.NonEmpty (nonEmpty)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Word (Word32, Word64)
import Foreign.C.Error (eNOENT, errnoToIOError, getErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Nix.Builder.Sandbox.Spawn (bytesFilePath)
import Nix.Builder.Settings (bundledFolder, helperBeside)
import Nix.Cli.Daemon.Posix.InstallPlan
import Nix.Cli.Daemon.Posix.Plan
import Nix.Cli.Exchange (posixDaemonUnit)
import Nix.Cli.Self.Posix.Files (statusAt)
import Nix.Cli.Self.Posix.Install (privateGroup)
import Nix.Process (readCreateProcessWithExitCode)
import Nix.Store.Metadata (removableAttributes, removeExtendedAttributes)
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import Nix.Store.Tree (flushFile, removeTree)
import Nix.Store.Upstream (upstreamDatabasePath)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, takeFileName, (</>))
import System.IO (hClose)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Directory.ByteString (closeDirStream, readDirStream)
import System.Posix.Directory.Fd (unsafeOpenDirStreamFd)
import qualified System.Posix.Files as Posix
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, dup, fdToHandle, openFd)
import System.Posix.IO.ByteString (openFdAt)
import System.Posix.Types (Fd (..))
import qualified System.Posix.User as User
import qualified System.Process as Process

-- ---------------------------------------------------------------------------
-- The machine
-- ---------------------------------------------------------------------------

-- | The user database, as both commands read it.  Each answers 'Nothing'
-- where there is no such entry.
data Accounts = Accounts
  { accountNamed :: !(Text -> IO (Maybe Account)),
    nameOfId :: !(Word32 -> IO (Maybe Text)),
    ownerOfId :: !(Word32 -> IO (Maybe Owner)),
    groupNamed :: !(Text -> IO (Maybe Group)),
    groupNameOfId :: !(Word32 -> IO (Maybe Text)),
    -- | The owner's primary group, where it is theirs alone.
    privateGroupOf :: !(Owner -> IO (Maybe Word32))
  }

-- | Where the parts of an install for every user are.
data Places = Places
  { -- | The folder that holds the store.
    placeNix :: !FilePath,
    placeUnit :: !FilePath,
    -- | The folder that is there where systemd runs the machine.
    placeSystemd :: !FilePath,
    -- | The startup files of the system that an install adds its @PATH@
    -- lines to.
    placeStartup :: ![FilePath],
    placeRootUser, placeRootGroup :: !Word32,
    placeAccounts :: !Accounts,
    -- | The folder of the system's own files, @\/@.
    placeRoot :: !FilePath,
    -- | The folders the system's programs are in.
    placePrograms :: ![FilePath],
    -- | The text of the table of mounts.
    placeMounts :: !(IO Text),
    -- | The id of the user a node of the store belongs to.
    placeUserOf :: !(Posix.FileStatus -> Word32),
    -- | Run a program of the system's, by its name, and answer what it wrote,
    -- or why it failed with what it said.
    placeRun :: !(FilePath -> [String] -> IO (Either Text Text))
  }

thisMachine :: Places
thisMachine =
  Places
    { placeNix = takeDirectory (unStoreDir defaultStoreDir),
      placeUnit = posixDaemonUnit,
      placeSystemd = "/run/systemd/system",
      placeStartup =
        [ "/etc/profile.d/nova-nix.sh",
          "/etc/bash.bashrc",
          "/etc/bashrc",
          "/etc/zsh/zshrc",
          "/etc/zshrc",
          "/etc/fish/conf.d/nova-nix.fish",
          "/usr/local/etc/fish/conf.d/nova-nix.fish"
        ],
      placeRootUser = 0,
      placeRootGroup = 0,
      placeAccounts = systemAccounts,
      placeRoot = "/",
      placePrograms = folders,
      placeMounts = TE.decodeUtf8Lenient <$> BS.readFile "/proc/self/mountinfo",
      placeUserOf = fromIntegral . Posix.fileOwner,
      placeRun = runProgram folders
    }
  where
    folders = ["/usr/sbin", "/usr/bin", "/sbin", "/bin"]

-- | Run a program from the system's own folders, with an environment that
-- holds nothing of the caller's.  What it says is shown only where it fails:
-- some warn about what an install does on purpose.
runProgram :: [FilePath] -> FilePath -> [String] -> IO (Either Text Text)
runProgram folders name arguments = do
  found <- findProgram folders name
  case found of
    Nothing -> pure (Left (T.pack name <> " is not on this system"))
    Just program -> do
      (exit, out, err) <- readCreateProcessWithExitCode (Process.proc program arguments) {Process.env = Just environment} ""
      pure $ case exit of
        ExitSuccess -> Right (T.pack out)
        ExitFailure status -> Left (said status (T.strip (T.pack (err <> out))))
  where
    environment = [("PATH", intercalate ":" folders), ("LC_ALL", "C")]
    said status text
      | T.null text = "it exited " <> T.pack (show status)
      | otherwise = text

findProgram :: [FilePath] -> FilePath -> IO (Maybe FilePath)
findProgram folders name = listToMaybe <$> filterM Dir.doesFileExist (map (</> name) folders)

systemAccounts :: Accounts
systemAccounts =
  Accounts
    { accountNamed = \name ->
        fmap account <$> entry (User.getUserEntryForName (T.unpack name)),
      nameOfId = \user -> fmap (T.pack . User.userName) <$> entry (User.getUserEntryForID (fromIntegral user)),
      ownerOfId = \user ->
        fmap (Owner user . fromIntegral . User.userGroupID) <$> entry (User.getUserEntryForID (fromIntegral user)),
      groupNamed = \name ->
        entry (User.getGroupEntryForName (T.unpack name)) >>= traverse group,
      groupNameOfId = \number -> fmap (T.pack . User.groupName) <$> entry (User.getGroupEntryForID (fromIntegral number)),
      privateGroupOf = \owner ->
        fmap fromIntegral <$> privateGroup (fromIntegral (ownerUser owner)) (fromIntegral (ownerGroup owner))
    }
  where
    -- A database that cannot be read is a failure, and not an absence.
    entry look =
      try look >>= \case
        Right found -> pure (Just found)
        Left failure
          | isDoesNotExistError failure -> pure Nothing
          | otherwise -> ioError failure
    account found =
      Account
        (fromIntegral (User.userID found))
        (fromIntegral (User.userGroupID found))
        (T.pack (User.userGecos found))
    group found = do
      users <- User.getAllUserEntries
      let primary = [User.userName user | user <- users, User.userGroupID user == User.groupID found]
      pure
        ( Group
            (fromIntegral (User.groupID found))
            (map T.pack (nub (User.groupMembers found <> primary)))
            (map T.pack (User.groupMembers found))
        )

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | What a look finds, for the owner with the id given.  The store is walked
-- only where there is an install for every user.
lookAt :: Places -> Word32 -> IO Found
lookAt places ownerId = do
  found <- lookAround places ownerId
  let installed =
        foundService found
          || foundRecord found /= NoRecord
          || any (uncurry isOurAccount) (foundUsers found)
  case (foundOwner found, foundNix found) of
    (Just owner, Just _)
      | installed,
        null (foundLinks found),
        null (foundMounts found) -> do
          there <- isJust <$> statusAt (storeIn (foundNixPath found))
          if there
            then do
              (survey, _) <- surveyTrees places (handBackTrees places owner)
              pure found {foundSurvey = survey}
            else pure found
    _ -> pure found

-- | What a look finds for an install, given the id of the user whose store
-- may be taken, the program the daemon is to run, and @build-users-group@ as
-- the daemon would read it with the files that were read for it.
lookToInstall :: Places -> Word32 -> FilePath -> Either Text (Maybe Text, [FilePath]) -> IO InstallFound
lookToInstall places ownerId program configRead = do
  found <- lookAround places ownerId
  let nix = foundNixPath found
      accounts = placeAccounts places
      readable path = not (any (`covers` path) (foundMounts found))
  platform <- platformOf places (isJust (foundNix found))
  -- A finished install is not walked: a build that runs writes in its store.
  let finished = foundRecord found == RecordedInstalled && fmap nixUser (foundNix found) == Just (placeRootUser places)
  survey <- case (foundOwner found, foundNix found) of
    (Just owner, Just _)
      | not finished,
        null (foundLinks found),
        null (foundMounts found) -> do
          there <- isJust <$> statusAt (storeIn nix)
          trees <- takeTrees places owner (foundOwnMounts found)
          fst <$> surveyTrees places [tree | tree <- trees, there || treeRoot tree == nix]
    _ -> pure cleanSurvey
  names <- if isJust (foundNix found) && readable nix then Dir.listDirectory nix else pure []
  -- Each is looked at only where the one above it is a folder, so no link is
  -- followed.
  let folderAt above folder
        | readable folder,
          folder == nix || takeDirectory folder `elem` [path | (path, status) <- above, Posix.isDirectory status] =
            maybe above (\status -> above <> [(folder, status)]) <$> statusAt folder
        | otherwise = pure above
  there <- foldM folderAt [] [nix, storeIn nix, varDirIn nix, stateDirIn nix, socketDirIn nix, poolDirIn nix]
  let folders = [(path, nixDirOf places status) | (path, status) <- there, Posix.isDirectory status]
      -- The folder of the store and the store are 'foundLinks' already.
      others = [path | (path, status) <- there, not (Posix.isDirectory status), path `notElem` [nix, storeIn nix]]
  private <- maybe (pure Nothing) (privateGroupOf accounts) (foundOwner found)
  gidName <- groupNameOfId accounts buildGroupId
  holders <- fmap catMaybes . for buildUserNumbers $ \number -> do
    name <- nameOfId accounts (buildUserId number)
    pure ((number,) <$> mfilter (/= buildUserName number) name)
  -- A take gives root what is in the folder of the store, so what is there is
  -- looked at where there is none.
  let taking = surveyToGive survey
      helper = helperBeside (takeDirectory program)
      bundled = bundledFolder (takeDirectory program)
  hasHelper <- Dir.doesFileExist helper
  inBundled <-
    Dir.doesDirectoryExist bundled >>= \case
      True -> map (bundled </>) <$> Dir.listDirectory bundled
      False -> pure []
  -- The helper and the folder are judged where they are not there too: who can
  -- add one there gives the daemon what it runs.
  open <- nubOrd . concat <$> traverse (openToOthers places taking) ([program, helper, bundled] <> inBundled)
  settings <- for (either (const []) snd configRead) $ \file ->
    fmap (file,) . nonEmpty <$> openToOthers places taking file
  unit <- mfilter Posix.isRegularFile <$> statusAt (placeUnit places)
  content <- traverse (\_ -> TE.decodeUtf8Lenient <$> BS.readFile (placeUnit places)) unit
  let service = takeFileName (placeUnit places)
      ask arguments = placeRun places "systemctl" (arguments <> [service])
  -- Asked about a unit that is not there, systemd has no answer.
  hasUnit <-
    if isJust unit
      then do
        enabled <- isRight <$> ask ["is-enabled", "--quiet"]
        reload <- ask ["show", "--property=NeedDaemonReload", "--value"]
        pure (enabled && fmap T.strip reload == Right "no")
      else pure False
  pure
    InstallFound
      { installSeen = found {foundSurvey = survey, foundLinks = foundLinks found <> others},
        installPrivateGroup = private,
        installPlatform = platform,
        installNixNames = names,
        installFolders = folders,
        installGroupIdHolder = mfilter (/= buildGroupName) gidName,
        installUserIdHolders = holders,
        installConfigGroup = fmap fst configRead,
        installConfigOpen = catMaybes settings,
        installProgram = program,
        installProgramOpen = open,
        installNoHelper = if hasHelper then Nothing else Just helper,
        installUnitPath = placeUnit places,
        installUnit = content,
        installSystemdHasUnit = hasUnit,
        installRootGroup = placeRootGroup places
      }

platformOf :: Places -> Bool -> IO Platform
platformOf places hasNix = do
  let at path = placeRoot places </> path
      textOf path =
        statusAt path >>= \case
          Just _ -> BS.readFile path
          Nothing -> pure BS.empty
  nixos <- isJust <$> statusAt (at "etc/NIXOS")
  kernel <- textOf (at "proc/sys/kernel/osrelease")
  enforcing <- textOf (at "sys/fs/selinux/enforce")
  missing <- filterM (fmap isNothing . findProgram (placePrograms places)) ["useradd", "groupadd"]
  -- A system whose root or /etc is read-only cannot take an install, whatever
  -- its name is.
  unwritable <-
    filterM
      (\path -> not <$> Posix.fileAccess path False True False)
      (at "etc" : [placeRoot places | not hasNix])
  pure
    Platform
      { platformNixOS = nixos,
        platformWsl = "microsoft" `BS.isInfixOf` BS.map lower kernel,
        platformSelinux = BS.take 1 enforcing == "1",
        platformMissing = map T.pack missing,
        platformUnwritable = unwritable
      }
  where
    lower byte = if byte >= 65 && byte <= 90 then byte + 32 else byte

-- | What lets an account other than root change what is at a path the daemon
-- reads or runs: the walk the system makes to it, from the top down, through
-- each link's target.  A folder or a file is named where it is not root's or
-- where its group or others can write it, and a link where it is not root's,
-- as is the link that makes a chain too long to follow.  A node that is not
-- there ends the walk, since only who can write the folder above it could
-- make it.  The store of an install is closed, though its group writes it: the
-- build users add to it and change nothing that is there.
--
-- In the folder of the store a take gives root all there is, so with one to
-- come nothing there is named, and for a path in that folder nothing above it
-- is either.
openToOthers :: Places -> Bool -> FilePath -> IO [FilePath]
openToOthers places taking path = from 0 (splitDirectories path)
  where
    nix = placeNix places
    judged at
      | nix `covers` at = not taking
      | otherwise = not (at `covers` nix && nix `covers` path)
    from links parts = case parts of
      [] -> pure []
      top : rest -> do
        status <- statusAt top
        (<>) [top | judged top, maybe True (open top) status] <$> below links top rest
    below :: Int -> FilePath -> [FilePath] -> IO [FilePath]
    below links folder parts = case parts of
      [] -> pure []
      "." : rest -> below links folder rest
      ".." : rest -> below links (takeDirectory folder) rest
      name : rest -> do
        let at = folder </> name
        statusAt at >>= \case
          Nothing -> pure []
          Just status
            | Posix.isSymbolicLink status ->
                if links == mostLinks
                  then pure [at]
                  else do
                    target <- Posix.readSymbolicLink at
                    (<>) [at | judged at, not (roots status)]
                      <$> if isAbsolute target
                        then from (links + 1) (splitDirectories target <> rest)
                        else below (links + 1) folder (splitDirectories target <> rest)
            | otherwise ->
                (<>) [at | judged at, open at status]
                  <$> if Posix.isDirectory status then below links at rest else pure []
    roots status = placeUserOf places status == placeRootUser places
    open at status =
      not (roots status)
        || fromIntegral (Posix.fileMode status) .&. groupAndOthersWrite /= (0 :: Word32)
          && not (at == storeIn nix && nixDirOf places status == NixDir (placeRootUser places) buildGroupId sharedStoreMode)
    groupAndOthersWrite = 0o022
    -- The most links a system follows on the way to one file.
    mostLinks = 40

-- | What both commands look at.  The store is not walked.
lookAround :: Places -> Word32 -> IO Found
lookAround places ownerId = do
  let nix = placeNix places
      store = storeIn nix
      accounts = placeAccounts places
  owner <- ownerOfId accounts ownerId
  unit <- isJust <$> statusAt (placeUnit places)
  active <- if unit then pure True else isRight <$> placeRun places "systemctl" ["is-active", "--quiet", takeFileName (placeUnit places)]
  table <- placeMounts places
  let mounts = refusedMounts nix table
      -- Root may not read a mount another user made of their own, so
      -- nothing under a refused mount is read.
      readable path = not (any (`covers` path) mounts)
      statusUnder path = if readable path then statusAt path else pure Nothing
  systemd <- isJust <$> statusAt (placeSystemd places)
  record <- if readable (recordIn nix) then recordAt places else pure NoRecord
  users <- for buildUserNumbers $ \number -> fmap (number,) <$> accountNamed accounts (buildUserName number)
  group <- groupNamed accounts buildGroupName
  nixStatus <- statusUnder nix
  storeStatus <- if maybe False Posix.isDirectory nixStatus then statusUnder store else pure Nothing
  let links = [path | (path, Just status) <- [(nix, nixStatus), (store, storeStatus)], not (Posix.isDirectory status)]
  upstream <- filterM (fmap isJust . statusUnder) (maybe [] pure (upstreamDatabasePath store))
  let namesUnder folder = if readable folder then rootNames places folder else pure Nothing
  var <- namesUnder (varDirIn nix)
  state <- if isJust var then namesUnder (stateDirIn nix) else pure Nothing
  daemonDirs <-
    if isJust state
      then filterM (fmap isJust . statusUnder) [socketDirIn nix, poolDirIn nix]
      else pure []
  holds <- holdingPath places (readable (programDirIn nix))
  pure
    Found
      { foundNixPath = nix,
        foundOwnerId = ownerId,
        foundOwner = owner,
        foundRootUser = placeRootUser places,
        foundService = active,
        foundRecord = record,
        foundUsers = catMaybes users,
        foundGroup = group,
        foundNix = nixDirOf places <$> mfilter Posix.isDirectory nixStatus,
        foundLinks = links,
        foundUpstream = listToMaybe upstream,
        foundMounts = mounts,
        foundOwnMounts = ownMounts nix table,
        foundSystemd = systemd,
        foundSurvey = cleanSurvey,
        foundDaemonDirs = daemonDirs,
        foundVar = var,
        foundState = state,
        foundHolds = holds
      }

nixDirOf :: Places -> Posix.FileStatus -> NixDir
nixDirOf places status =
  NixDir
    (placeUserOf places status)
    (fromIntegral (Posix.fileGroup status))
    (fromIntegral (Posix.fileMode status) .&. permissionBits)

-- | The names in a folder, where it is one and root's.
rootNames :: Places -> FilePath -> IO (Maybe [FilePath])
rootNames places folder =
  statusAt folder >>= \case
    Just status
      | Posix.isDirectory status,
        fromIntegral (Posix.fileOwner status) == placeRootUser places ->
          Just <$> Dir.listDirectory folder
    _ -> pure Nothing

-- | What is there of the daemon's program, where it may be read, and of the
-- system's startup files that name its folder.
holdingPath :: Places -> Bool -> IO [FilePath]
holdingPath places readable = do
  let program = programDirIn (placeNix places)
      named = TE.encodeUtf8 (T.pack (program </> ""))
  there <- if readable then isJust <$> statusAt program else pure False
  naming <- filterM (\file -> Dir.doesFileExist file >>= \exists -> if exists then BS.isInfixOf named <$> BS.readFile file else pure False) (placeStartup places)
  pure ([program | there] <> naming)

permissionBits :: Word32
permissionBits = 0o7777

-- ---------------------------------------------------------------------------
-- The record
-- ---------------------------------------------------------------------------

-- | The record's first line, and the line of each state, as the installer's
-- script reads them.
recordNote, convertingState, installedState, removingState :: ByteString
recordNote = "/nix is root's for the nova-nix daemon; install.sh --uninstall --daemon gives it back"
convertingState = "state=converting"
installedState = "state=installed"
removingState = "state=removing"

-- | The record, where it is a file of root's with one name, which no one
-- else could have written or be changing through another.
recordAt :: Places -> IO Record
recordAt places = do
  let record = recordIn (placeNix places)
  status <- statusAt record
  case status of
    Just found
      | Posix.isRegularFile found,
        fromIntegral (Posix.fileOwner found) == placeRootUser places,
        Posix.linkCount found == 1 -> do
          text <- BS.readFile record
          pure (recordOf (BS.split newline text))
    _ -> pure NoRecord
  where
    newline = 10
    recordOf says
      | removingState `elem` says = RecordedRemoving
      | installedState `elem` says = RecordedInstalled
      | otherwise = RecordedConverting

-- | Write a file of root's that everyone reads, beside its place and renamed
-- there, so a run cut short leaves a whole one.  The owner and mode are set
-- through the descriptor, since the folder may be another account's, who
-- could put a link at the name.
writeRootFile :: Places -> FilePath -> ByteString -> IO ()
writeRootFile places path bytes = do
  let beside = path <> ".new"
  stale <- statusAt beside
  when (isJust stale) $ Posix.removeLink beside
  bracket (openFd beside WriteOnly newFile) closeFd $ \fd -> do
    Posix.setFdOwnerAndGroup fd (fromIntegral (placeRootUser places)) (fromIntegral (placeRootGroup places))
    Posix.setFdMode fd fileMode
    bracket (dup fd >>= fdToHandle) hClose $ \handle -> BS.hPut handle bytes
  flushFile beside
  Posix.rename beside path
  where
    fileMode = 0o644
    newFile = defaultFileFlags {creat = Just fileMode, exclusive = True, nofollow = True, cloexec = True}

writeRecord :: Places -> FilePath -> ByteString -> IO ()
writeRecord places record state = writeRootFile places record (BS.concat [recordNote, "\n", state, "\n"])

-- ---------------------------------------------------------------------------
-- The walk of the store
-- ---------------------------------------------------------------------------

-- | A folder a walk starts from, and how it is walked.
data Tree = Tree
  { treeRoot :: !FilePath,
    -- | The rule, given the device of the folder.
    treeRule :: !(Word64 -> Rule),
    -- | What the folder itself is to be.
    treeTop :: !(Node -> Should),
    -- | The paths the walk passes over.
    treeSkips :: ![FilePath],
    -- | The folders it does not go into.
    treeShut :: ![FilePath]
  }

-- | The store, handed back to an owner.
handBackTrees :: Places -> Owner -> [Tree]
handBackTrees places owner =
  [Tree (storeIn (placeNix places)) (handBackRule owner (placeRootUser places) (map buildUserId buildUserNumbers)) (const (handBackStore owner)) [] []]

-- | The folder of the store and then the store, taken for root from the owner
-- given.  The mounts are those of the machine's own.
takeTrees :: Places -> Owner -> [FilePath] -> IO [Tree]
takeTrees places owner mounts = do
  builders <- buildIds places
  let nix = placeNix places
      root = Owner (placeRootUser places) (placeRootGroup places)
  pure
    [ Tree nix (takeOutsideRule root owner mounts) (const (takeTop root)) [storeIn nix] [socketDirIn nix, poolDirIn nix],
      Tree (storeIn nix) (takeStoreRule root owner builders (buildsIn nix)) (takeStoreTop root) [] []
    ]

-- | Open a folder a walk starts from, itself and no link to it, and give it
-- to an action with what it is and with the rule of the walk.
withTree :: Places -> Tree -> (Rule -> Fd -> Node -> IO a) -> IO a
withTree places tree action =
  bracket (openFd (treeRoot tree) ReadOnly folderFlags) closeFd $ \fd -> do
    node <- nodeOfFd places fd
    action (treeRule tree (nodeDevice node)) fd node

folderFlags :: OpenFileFlags
folderFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}

-- | The build users' ids, but for one that another account has.
buildIds :: Places -> IO [Word32]
buildIds places =
  fmap catMaybes . for buildUserNumbers $ \number -> do
    name <- nameOfId (placeAccounts places) (buildUserId number)
    pure $ case name of
      Just other | other /= buildUserName number -> Nothing
      _ -> Just (buildUserId number)

-- | What is in the daemon's socket and pool folders that is not root's, which
-- an install removes: a single-user daemon leaves its socket there.
strays :: Places -> IO [FilePath]
strays places =
  fmap concat . for [socketDirIn nix, poolDirIn nix] $ \folder ->
    statusAt folder >>= \case
      Just status | Posix.isDirectory status -> do
        names <- Dir.listDirectory folder
        filterM (fmap (maybe False ((/= placeRootUser places) . placeUserOf places)) . statusAt) (map (folder </>) names)
      _ -> pure []
  where
    nix = placeNix places

-- | Each entry of the folder held open, with its name and its path for a
-- message.
forEntries :: FilePath -> Fd -> (ByteString -> FilePath -> IO ()) -> IO ()
forEntries path fd visit = do
  names <- bracket (dup fd >>= unsafeOpenDirStreamFd) closeDirStream (collect [])
  for_ names $ \name -> visit name (path </> T.unpack (TE.decodeUtf8Lenient name))
  where
    collect names stream = do
      name <- readDirStream stream
      if BS.null name
        then pure names
        else collect (if name == "." || name == ".." then names else name : names) stream

inFolder :: Fd -> ByteString -> (Fd -> IO a) -> IO a
inFolder parent name = bracket (openFdAt (Just parent) name ReadOnly folderFlags) closeFd

-- | A build that runs while the store is looked at removes folders of its
-- own, which are then nothing to judge.
unlessGone :: IO () -> IO ()
unlessGone action =
  try action >>= \case
    Right () -> pure ()
    Left failure
      | isDoesNotExistError failure -> pure ()
      | otherwise -> ioError failure

-- | A file that has more than one name, by its device and inode.
type Identity = (Word64, Word64)

identity :: Node -> Identity
identity node = (nodeDevice node, nodeInode node)

manyNames :: Node -> Bool
manyNames node = nodeKind node /= Directory && nodeNames node > 1

-- | Whether a node has the owner, group and mode it should have.
asItShould :: Should -> Node -> Bool
asItShould should node =
  ownedBy (shouldOwner should) node && (not hasMode || nodeMode node == shouldMode should)
  where
    hasMode = nodeKind node == Directory || nodeKind node == File

ownedBy :: Owner -> Node -> Bool
ownedBy owner node = nodeUser node == ownerUser owner && nodeGroup node == ownerGroup owner

data Tally = Tally
  { tallyToGive :: !Bool,
    -- | One path for each fault a node has by itself.
    tallyFaults :: !(Map.Map Fault FilePath),
    -- | The files with more than one name: how many they have, how many the
    -- walk has met, and one path.
    tallyNamed :: !(Map.Map Identity (Word64, Word64, FilePath))
  }

-- | Walk the trees and change nothing.  It answers what was found and the
-- files whose every name is in what was walked.
surveyTrees :: Places -> [Tree] -> IO (Survey, Set.Set Identity)
surveyTrees places trees = do
  tally <- newIORef (Tally False Map.empty Map.empty)
  for_ trees $ \tree -> withTree places tree $ \rule fd root -> do
    let settled attributes should node
          | not (asItShould should node) = pure False
          | shouldStrip should = null <$> (attributes >>= removableAttributes)
          | otherwise = pure True
        note path attributes should above node = do
          asIs <- settled attributes should node
          modifyIORef' tally (tallied path asIs (faultOf rule path above node) node)
        walk path above folder = forEntries path folder $ \name child ->
          unless (child `elem` treeSkips tree) $ do
            found <- holding folder name child (nodeOfFd places)
            for_ found $ \node -> do
              unlessGone $ note child (heldEntry folder name) (ruleShould rule child node) (Just above) node
              when (nodeKind node == Directory && entered rule child node && child `notElem` treeShut tree) $
                unlessGone . inFolder folder name $ \deeper -> do
                  opened <- nodeOfFd places deeper
                  walk child opened deeper
    note (treeRoot tree) (pure (folderItself fd)) (treeTop tree root) Nothing root
    walk (treeRoot tree) root fd
  left <- if all (null . treeShut) trees then pure [] else strays places
  found <- readIORef tally
  let outside = take 1 [path | (names, met, path) <- Map.elems (tallyNamed found), met < names]
      inside = Map.keysSet (Map.filter (\(names, met, _) -> met >= names) (tallyNamed found))
      refusals =
        [Unfit fault path | (fault, path) <- Map.toList (tallyFaults found)]
          <> map (Unfit LinkedOutside) outside
  pure (Survey (tallyToGive found || not (null left)) refusals, inside)

-- | Add a node to the tally, with the fault it has by itself.
tallied :: FilePath -> Bool -> Maybe Fault -> Node -> Tally -> Tally
tallied path settled fault node (Tally toGive faults named) =
  Tally
    (toGive || not settled)
    (maybe faults (\found -> Map.insert found path faults) fault)
    (if manyNames node then Map.insertWith met (identity node) (nodeNames node, 1, path) named else named)
  where
    met _ (names, count, one) = (names, count + 1, one)

-- | Make each node of the trees what it should be.  They are walked once to
-- refuse what a look refuses, now that nothing else is to write them, and once
-- to change, where a folder is closed to others before it is read.  A node is
-- judged through a descriptor that holds it, and its owner and a folder's mode
-- are changed through one.  A file's mode is changed through another, judged
-- again, and attributes are removed by the node's name in a folder held.
changeTrees :: Places -> [Tree] -> IO ()
changeTrees places trees = do
  (survey, inside) <- surveyTrees places trees
  unless (null (surveyRefusals survey)) $ refuse (surveyRefusals survey)
  for_ trees $ \tree -> withTree places tree $ \rule fd root -> do
    let check path above node = do
          let linked = if manyNames node && not (Set.member (identity node) inside) then Just LinkedOutside else Nothing
          for_ (faultOf rule path above node <|> linked) $ \fault -> refuse [Unfit fault path]

        changeFolder path folder node should = do
          let handOver = unless (ownedBy (shouldOwner should) node) $ giveFd (shouldOwner should) folder
          when (ruleOrder rule == FolderFirst) handOver
          strip should (pure (folderItself folder))
          -- A take sets it whatever was read, since the owner of before could
          -- change it until the folder was given away.
          when (ruleOrder rule == FolderFirst || nodeMode node /= shouldMode should) $
            Posix.setFdMode folder (fromIntegral (shouldMode should))
          unless (path `elem` treeShut tree) $ forEntries path folder (changeEntry node folder)
          when (ruleOrder rule == FolderLast) handOver

        changeEntry above parent name path =
          unless (path `elem` treeSkips tree) $ do
            subfolder <- holding parent name path $ \held -> do
              node <- nodeOfFd places held
              check path (Just above) node
              let should = ruleShould rule path node
              case nodeKind node of
                Directory -> pure True
                File | nodeMode node /= shouldMode should -> False <$ changeFile above parent name path
                _ -> do
                  unless (ownedBy (shouldOwner should) node) $ ownHeld held path (shouldOwner should)
                  -- A file's owner of before could change its mode until it
                  -- was given away, so a take reads it again.
                  now <- nodeOfFd places held
                  False
                    <$ if nodeKind now == File && ruleOrder rule == FolderFirst && nodeMode now /= shouldMode should
                      then changeFile above parent name path
                      else strip should (heldEntry parent name)
            when (subfolder == Just True) . inFolder parent name $ \folder -> do
              opened <- nodeOfFd places folder
              check path (Just above) opened
              changeFolder path folder opened (ruleShould rule path opened)

        -- A mode is changed through a descriptor that reads the file, so
        -- what that one holds is judged in its turn.
        changeFile above parent name path =
          bracket (openFdAt (Just parent) name ReadOnly fileFlags) closeFd $ \file -> do
            node <- nodeOfFd places file
            check path (Just above) node
            let should = ruleShould rule path node
            unless (ownedBy (shouldOwner should) node) $ giveFd (shouldOwner should) file
            strip should (heldEntry parent name)
            Posix.setFdMode file (fromIntegral (shouldMode should))

    check (treeRoot tree) Nothing root
    changeFolder (treeRoot tree) fd root (treeTop tree root)
  where
    fileFlags = defaultFileFlags {nofollow = True, nonBlock = True, cloexec = True}
    giveFd to fd = Posix.setFdOwnerAndGroup fd (fromIntegral (ownerUser to)) (fromIntegral (ownerGroup to))
    refuse = ioError . userError . T.unpack . T.intercalate "; " . map refusalText
    -- A node's attributes go once it has changed hands, so its owner of
    -- before cannot put one back, and before its mode is set, which the
    -- group's bits of an ACL stand in.
    strip should at = when (shouldStrip should) $ at >>= removeExtendedAttributes

-- | A folder held open, named through the process's own descriptors, the
-- final part so that the folder is meant and not the link to it.
folderItself :: Fd -> FilePath
folderItself (Fd fd) = "/proc/self/fd" </> show fd </> "."

-- | An entry of a folder held open, named through it.
heldEntry :: Fd -> ByteString -> IO FilePath
heldEntry (Fd fd) name = (\entry -> "/proc/self/fd" </> show fd </> entry) <$> bytesFilePath name

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: Places -> Step -> IO ()
perform places step = case step of
  MarkRemoving record -> writeRecord places record removingState
  RemoveService -> removeService places
  GiveStore _ owner -> changeTrees places (handBackTrees places owner)
  RemoveUsers numbers -> for_ numbers $ \number -> run "userdel" [T.unpack (buildUserName number)]
  RemoveGroup -> run "groupdel" [group]
  RemoveDaemonDir folder -> removeTree folder
  RemoveEmptyDir folder -> Dir.removeDirectory folder
  GiveNixDir nix owner -> give nix (ownerUser owner) (ownerGroup owner) folderMode
  RemoveRecord record -> Posix.removeLink record
  MakeNixDir nix -> makeFolder nix
  MarkConverting record -> writeRecord places record convertingState
  TakeNix nix owner -> do
    mounts <- ownMounts nix <$> placeMounts places
    there <- isJust <$> statusAt (storeIn nix)
    trees <- takeTrees places owner mounts
    changeTrees places [tree | tree <- trees, there || treeRoot tree == nix]
    strays places >>= traverse_ removeTree
  MakeGroup -> run "groupadd" ["--system", "--gid", show buildGroupId, group]
  MakeUsers numbers -> for_ numbers $ \number ->
    run
      "useradd"
      [ "--system",
        "--no-user-group",
        "--uid",
        show (buildUserId number),
        "--gid",
        group,
        "--groups",
        group,
        "--home-dir",
        "/var/empty",
        "--shell",
        "/sbin/nologin",
        "--comment",
        T.unpack (buildUserNote number),
        "--password",
        "!",
        T.unpack (buildUserName number)
      ]
  JoinGroup numbers -> for_ numbers $ \number ->
    run "usermod" ["--append", "--groups", group, T.unpack (buildUserName number)]
  ShareStore store -> do
    there <- isJust <$> statusAt store
    unless there $ Dir.createDirectory store
    give store (placeRootUser places) buildGroupId sharedStoreMode
  MakeDaemonDir folder -> makeFolder folder
  WriteUnit unit text -> writeRootFile places unit (TE.encodeUtf8 text)
  EnableUnit -> do
    run "systemctl" ["daemon-reload"]
    run "systemctl" ["enable", takeFileName (placeUnit places)]
  MarkInstalled record -> writeRecord places record installedState
  where
    run = succeeding places
    group = T.unpack buildGroupName
    folderMode = 0o755
    give folder user groupId' mode =
      bracket (openFd folder ReadOnly folderFlags) closeFd $ \fd -> do
        Posix.setFdOwnerAndGroup fd (fromIntegral user) (fromIntegral groupId')
        Posix.setFdMode fd (fromIntegral (mode :: Word32))
    makeFolder folder = do
      there <- isJust <$> statusAt folder
      unless there $ Dir.createDirectory folder
      give folder (placeRootUser places) (placeRootGroup places) folderMode

succeeding :: Places -> FilePath -> [String] -> IO ()
succeeding places name arguments =
  placeRun places name arguments >>= either failed (const (pure ()))
  where
    failed why = ioError (userError (unwords (name : arguments) <> " failed: " <> T.unpack why))

-- | Stop the daemon and take its unit away.  Stopping waits until every
-- process of the service has ended, its builds among them.
removeService :: Places -> IO ()
removeService places = do
  let unit = placeUnit places
      name = takeFileName unit
  there <- isJust <$> statusAt unit
  succeeding places "systemctl" (if there then ["disable", "--now", name] else ["stop", name])
  -- systemd lists a failed unit until it is cleared, the file gone or not.
  failed <- isRight <$> placeRun places "systemctl" ["is-failed", "--quiet", name]
  when failed $ succeeding places "systemctl" ["reset-failed", name]
  when there $ Posix.removeLink unit
  succeeding places "systemctl" ["daemon-reload"]

-- ---------------------------------------------------------------------------
-- Calls
-- ---------------------------------------------------------------------------

-- | Hold the entry of the folder held open, a link as itself, while the
-- action has its descriptor, or answer 'Nothing' where the entry is gone.
holding :: Fd -> ByteString -> FilePath -> (Fd -> IO a) -> IO (Maybe a)
holding (Fd folder) name path action =
  bracket open (traverse_ closeFd) (traverse action)
  where
    open = BS.useAsCString name $ \cname -> do
      node <- c_nn_handback_open folder cname
      if node >= 0
        then pure (Just (Fd node))
        else do
          errno <- getErrno
          if errno == eNOENT
            then pure Nothing
            else ioError (errnoToIOError "openat" errno Nothing (Just path))

nodeOfFd :: Places -> Fd -> IO Node
nodeOfFd places fd = nodeOfStatus (placeUserOf places) <$> Posix.getFdStatus fd

nodeOfStatus :: (Posix.FileStatus -> Word32) -> Posix.FileStatus -> Node
nodeOfStatus userOf status =
  Node
    kind
    (fromIntegral (Posix.fileMode status) .&. permissionBits)
    (userOf status)
    (fromIntegral (Posix.fileGroup status))
    (fromIntegral (Posix.deviceID status))
    (fromIntegral (Posix.fileID status))
    (fromIntegral (Posix.linkCount status))
  where
    kind
      | Posix.isDirectory status = Directory
      | Posix.isRegularFile status = File
      | Posix.isSymbolicLink status = Link
      | Posix.isCharacterDevice status || Posix.isBlockDevice status = Device
      | otherwise = Other

-- | Give the node the descriptor holds to the owner.
ownHeld :: Fd -> FilePath -> Owner -> IO ()
ownHeld (Fd node) path owner = do
  answered <- c_nn_handback_own node (ownerUser owner) (ownerGroup owner)
  unless (answered == 0) $ do
    errno <- getErrno
    ioError (errnoToIOError "fchownat" errno Nothing (Just path))

foreign import ccall unsafe "nn_handback.h nn_handback_open"
  c_nn_handback_open :: CInt -> CString -> IO CInt

foreign import ccall unsafe "nn_handback.h nn_handback_own"
  c_nn_handback_own :: CInt -> Word32 -> Word32 -> IO CInt
