{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix daemon uninstall@ on a POSIX machine: the look at it, which
-- answers what "Nix.Cli.Daemon.Posix.Plan" plans by, and the doing of each
-- step.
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
    perform,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (bracket, try)
import Control.Monad (filterM, unless, when)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Word (Word32, Word64)
import Foreign.C.Error (eNOENT, errnoToIOError, getErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Nix.Cli.Daemon.Posix.Plan
import Nix.Cli.Exchange (posixDaemonUnit)
import Nix.Cli.Self.Posix.Files (statusAt)
import Nix.Process (runOnConsole)
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import Nix.Store.Tree (flushFile, removeTree)
import Nix.Store.Upstream (upstreamDatabasePath)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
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

-- | The user database, as the uninstall reads it.  Each answers 'Nothing'
-- where there is no such entry.
data Accounts = Accounts
  { accountNamed :: !(Text -> IO (Maybe Account)),
    nameOfId :: !(Word32 -> IO (Maybe Text)),
    ownerOfId :: !(Word32 -> IO (Maybe Owner)),
    groupNamed :: !(Text -> IO (Maybe Group))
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
    -- | The text of the table of mounts.
    placeMounts :: !(IO Text),
    -- | The id of the user a node of the store belongs to.
    placeUserOf :: !(Posix.FileStatus -> Word32),
    -- | Run a program of the system's, by its name, and answer whether it
    -- succeeded.
    placeRun :: !(String -> [String] -> IO Bool)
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
      placeMounts = TE.decodeUtf8Lenient <$> BS.readFile "/proc/self/mountinfo",
      placeUserOf = fromIntegral . Posix.fileOwner,
      placeRun = runProgram
    }

-- | Run a program from the system's own folders, with an environment that
-- holds nothing of the caller's.  One that is not there has not succeeded.
runProgram :: String -> [String] -> IO Bool
runProgram name arguments = do
  found <- filterM Dir.doesFileExist (map (</> name) folders)
  case found of
    [] -> pure False
    program : _ ->
      (== ExitSuccess)
        <$> runOnConsole (Process.proc program arguments) {Process.env = Just environment}
  where
    folders = ["/usr/sbin", "/usr/bin", "/sbin", "/bin"]
    environment = [("PATH", "/usr/sbin:/usr/bin:/sbin:/bin"), ("LC_ALL", "C")]

systemAccounts :: Accounts
systemAccounts =
  Accounts
    { accountNamed = \name ->
        fmap account <$> entry (User.getUserEntryForName (T.unpack name)),
      nameOfId = \user -> fmap (T.pack . User.userName) <$> entry (User.getUserEntryForID (fromIntegral user)),
      ownerOfId = \user ->
        fmap (Owner user . fromIntegral . User.userGroupID) <$> entry (User.getUserEntryForID (fromIntegral user)),
      groupNamed = \name ->
        entry (User.getGroupEntryForName (T.unpack name)) >>= traverse group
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
      pure (Group (fromIntegral (User.groupID found)) (map T.pack (nub (User.groupMembers found <> primary))))

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | What a look finds, for the owner with the id given.  The store is walked
-- only where there is an install for every user.
lookAt :: Places -> Word32 -> IO Found
lookAt places ownerId = do
  let nix = placeNix places
      store = storeIn nix
      accounts = placeAccounts places
  owner <- ownerOfId accounts ownerId
  unit <- isJust <$> statusAt (placeUnit places)
  active <- if unit then pure True else placeRun places "systemctl" ["is-active", "--quiet", takeFileName (placeUnit places)]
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
      installed = active || record /= NoRecord || any (uncurry isOurAccount) (catMaybes users)
  upstream <- filterM (fmap isJust . statusUnder) (maybe [] pure (upstreamDatabasePath store))
  survey <- case (owner, storeStatus) of
    (Just to, Just _) | installed, null links, null mounts -> fst <$> surveyStore places to
    _ -> pure cleanSurvey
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
        foundNix = nixDir <$> mfilterDirectory nixStatus,
        foundLinks = links,
        foundUpstream = case upstream of
          database : _ -> Just database
          [] -> Nothing,
        foundMounts = mounts,
        foundOwnMounts = ownMounts nix table,
        foundSystemd = systemd,
        foundSurvey = survey,
        foundDaemonDirs = daemonDirs,
        foundVar = var,
        foundState = state,
        foundHolds = holds
      }
  where
    mfilterDirectory status = case status of
      Just found | Posix.isDirectory found -> Just found
      _ -> Nothing
    nixDir status =
      NixDir
        (fromIntegral (Posix.fileOwner status))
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

recordNote, removingState :: ByteString
recordNote = "/nix is root's for the nova-nix daemon; install.sh --uninstall --daemon gives it back"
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
          pure (if removingState `elem` BS.split newline text then RecordedRemoving else Recorded)
    _ -> pure NoRecord
  where
    newline = 10

-- | Written beside the record and renamed over it, so a run cut short leaves
-- a whole one.  The owner and mode are set through the descriptor, since the
-- folder may be the owner's, who could put a link at the name.
writeRecord :: Places -> FilePath -> IO ()
writeRecord places record = do
  let beside = record <> ".new"
  stale <- statusAt beside
  when (isJust stale) $ Posix.removeLink beside
  bracket (openFd beside WriteOnly newFile) closeFd $ \fd -> do
    Posix.setFdOwnerAndGroup fd (fromIntegral (placeRootUser places)) (fromIntegral (placeRootGroup places))
    Posix.setFdMode fd recordMode
    bracket (dup fd >>= fdToHandle) hClose $ \handle ->
      BS.hPut handle (BS.concat [recordNote, "\n", removingState, "\n"])
  flushFile beside
  Posix.rename beside record
  where
    recordMode = 0o644
    newFile = defaultFileFlags {creat = Just recordMode, exclusive = True, nofollow = True, cloexec = True}

-- ---------------------------------------------------------------------------
-- The walk of the store
-- ---------------------------------------------------------------------------

-- | The build users' ids, but for one that another account has.
buildIds :: Places -> IO [Word32]
buildIds places =
  fmap catMaybes . for buildUserNumbers $ \number -> do
    name <- nameOfId (placeAccounts places) (buildUserId number)
    pure $ case name of
      Just other | other /= buildUserName number -> Nothing
      _ -> Just (buildUserId number)

-- | Open the store's folder, itself and no link to it, and give it to an
-- action with what it is and with the rule of handing it back.
withStore :: Places -> Owner -> (Rule -> Fd -> Node -> IO a) -> IO a
withStore places owner action = do
  builders <- buildIds places
  bracket (openFd (storeIn (placeNix places)) ReadOnly folderFlags) closeFd $ \fd -> do
    node <- nodeOfFd places fd
    action (handBackRule owner (placeRootUser places) builders (nodeDevice node)) fd node

folderFlags :: OpenFileFlags
folderFlags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}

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

-- | Walk the store and change nothing.  It answers what was found and the
-- files whose every name is in the store.
surveyStore :: Places -> Owner -> IO (Survey, Set.Set Identity)
surveyStore places owner =
  withStore places owner $ \rule fd root -> do
    tally <- newIORef (Tally False Map.empty Map.empty)
    let store = storeIn (placeNix places)
        note path should above node = modifyIORef' tally (tallied path should (faultOf rule above node) node)
        walk path above folder = forEntries path folder $ \name child -> do
          found <- holding folder name child (nodeOfFd places)
          for_ found $ \node -> do
            note child (ruleShould rule node) (Just above) node
            when (nodeKind node == Directory && nodeDevice node == ruleDevice rule) $
              unlessGone . inFolder folder name $ \deeper -> do
                opened <- nodeOfFd places deeper
                walk child opened deeper
    note store (handBackStore owner) Nothing root
    walk store root fd
    found <- readIORef tally
    let outside = take 1 [path | (names, met, path) <- Map.elems (tallyNamed found), met < names]
        inside = Map.keysSet (Map.filter (\(names, met, _) -> met >= names) (tallyNamed found))
        refusals =
          [Unfit fault path | (fault, path) <- Map.toList (tallyFaults found)]
            <> map (Unfit LinkedOutside) outside
    pure (Survey (tallyToGive found) refusals, inside)

-- | Add a node to the tally, with the fault it has by itself.
tallied :: FilePath -> Should -> Maybe Fault -> Node -> Tally -> Tally
tallied path should fault node (Tally toGive faults named) =
  Tally
    (toGive || not (asItShould should node))
    (maybe faults (\found -> Map.insert found path faults) fault)
    (if manyNames node then Map.insertWith met (identity node) (nodeNames node, 1, path) named else named)
  where
    met _ (names, count, one) = (names, count + 1, one)

-- | Give the store and all in it to the owner.  It is walked once to refuse
-- what a look refuses, now that the daemon has stopped, and once to give,
-- where a folder is closed to others before it is read and changes hands
-- after what it holds.  Each node is held, judged and changed through one
-- descriptor, so what is put at its name in between is not changed.
giveStore :: Places -> Owner -> IO ()
giveStore places owner = do
  (survey, inside) <- surveyStore places owner
  unless (null (surveyRefusals survey)) $ refuse (surveyRefusals survey)
  withStore places owner $ \rule fd root -> do
    let store = storeIn (placeNix places)

        check path above node = do
          let linked = if manyNames node && not (Set.member (identity node) inside) then Just LinkedOutside else Nothing
          for_ (faultOf rule above node <|> linked) $ \fault -> refuse [Unfit fault path]

        giveFolder path folder node should = do
          when (nodeMode node /= shouldMode should) $
            Posix.setFdMode folder (fromIntegral (shouldMode should))
          forEntries path folder (giveEntry node folder)
          unless (ownedBy (shouldOwner should) node) $ giveFd (shouldOwner should) folder

        giveEntry above parent name path = do
          subfolder <- holding parent name path $ \held -> do
            node <- nodeOfFd places held
            check path (Just above) node
            let should = ruleShould rule node
            case nodeKind node of
              Directory -> pure True
              File | nodeMode node /= shouldMode should -> False <$ giveFile above parent name path
              _ -> False <$ unless (ownedBy (shouldOwner should) node) (ownHeld held path (shouldOwner should))
          when (subfolder == Just True) . inFolder parent name $ \folder -> do
            opened <- nodeOfFd places folder
            check path (Just above) opened
            giveFolder path folder opened (ruleShould rule opened)

        -- A mode is changed through a descriptor that reads the file, so
        -- what that one holds is judged in its turn.
        giveFile above parent name path =
          bracket (openFdAt (Just parent) name ReadOnly fileFlags) closeFd $ \file -> do
            node <- nodeOfFd places file
            check path (Just above) node
            let should = ruleShould rule node
            Posix.setFdMode file (fromIntegral (shouldMode should))
            unless (ownedBy (shouldOwner should) node) $ giveFd (shouldOwner should) file

    check store Nothing root
    giveFolder store fd root (handBackStore owner)
  where
    fileFlags = defaultFileFlags {nofollow = True, nonBlock = True, cloexec = True}
    giveFd to fd = Posix.setFdOwnerAndGroup fd (fromIntegral (ownerUser to)) (fromIntegral (ownerGroup to))
    refuse = ioError . userError . T.unpack . T.intercalate "; " . map refusalText

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

perform :: Places -> Step -> IO ()
perform places step = case step of
  MarkRemoving record -> writeRecord places record
  RemoveService -> removeService places
  GiveStore _ owner -> giveStore places owner
  RemoveUsers numbers -> for_ numbers $ \number -> run "userdel" [T.unpack (buildUserName number)]
  RemoveGroup -> run "groupdel" [T.unpack buildGroupName]
  RemoveDaemonDir folder -> removeTree folder
  RemoveEmptyDir folder -> Dir.removeDirectory folder
  GiveNixDir nix owner ->
    bracket (openFd nix ReadOnly folderFlags) closeFd $ \fd -> do
      Posix.setFdMode fd nixRootMode
      Posix.setFdOwnerAndGroup fd (fromIntegral (ownerUser owner)) (fromIntegral (ownerGroup owner))
  RemoveRecord record -> Posix.removeLink record
  where
    run = succeeding places
    nixRootMode = 0o755

succeeding :: Places -> String -> [String] -> IO ()
succeeding places name arguments = do
  done <- placeRun places name arguments
  unless done $ ioError (userError (unwords (name : arguments) <> " did not succeed"))

-- | Stop the daemon and take its unit away.  Stopping waits until every
-- process of the service has ended, its builds among them.
removeService :: Places -> IO ()
removeService places = do
  let unit = placeUnit places
      name = takeFileName unit
  there <- isJust <$> statusAt unit
  succeeding places "systemctl" (if there then ["disable", "--now", name] else ["stop", name])
  -- systemd lists a failed unit until it is cleared, the file gone or not.
  failed <- placeRun places "systemctl" ["is-failed", "--quiet", name]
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
