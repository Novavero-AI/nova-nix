{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | One release put in the place of another, in the install that nova-nix runs
-- from, as @nova-nix self upgrade@ does with a release ("Nix.Cli.Release").
--
-- A release is downloaded, checked against the hash it lists for its archive,
-- unpacked inside the install's folder and started once, all before anything
-- of the install is touched.  The exchange itself is renames alone: each
-- entry of @bin@ by itself and every other entry whole, with the program
-- last.  Windows renames a program while it runs, but no folder that a
-- terminal is in, and a terminal is often in @bin@, so @bin@ stays where it
-- is.  Where a rename is refused, those before it are taken back, so an
-- upgrade that comes to an end of its own leaves one release or the other and
-- never a part of each.
--
-- One that is cut short from outside, by a loss of power or the end of its
-- process, can leave parts of both.  The folder a release arrives in is there
-- from before the first rename until the install is known to be whole, so an
-- upgrade that finds it puts a whole release in, whatever the version.
--
-- @nova-nix self install@ puts the release it is part of in place by the same
-- exchange, with a copy of that release in the place of a download.
--
-- Beside the release, the install's folder has what an upgrade needs: the
-- lock that a second upgrade is refused by, the folder a release arrives in,
-- and the folder the old one is moved to.  Windows deletes no program that
-- runs, so an old release's program stays in the last one until an upgrade
-- finds that it has ended.
--
-- An install for every user has a service that runs the daemon.  The service is
-- stopped for the exchange, and then set up for the new release, started, and
-- asked which release it is.  Where one of these fails, the old release goes
-- back in its place and its service is set up as it was.  On Windows a service
-- that was stopped is set up and not started.
--
-- On Windows @nova-nix self upgrade@ makes no exchange of its own: it unpacks
-- the release beside the install and has that release's program install
-- itself.
module Nix.Cli.Exchange
  ( -- * Going from one release to another
    Wanted (..),
    wantedRelease,
    nothingToDo,
    upgradedLines,

    -- * The install
    InstallFolders (..),
    posixInstallName,
    posixDaemonFolder,
    posixDaemonUnit,
    posixDaemonRecord,
    darwinDaemonLabel,
    darwinDaemonPlist,
    oneUserFolder,
    everyUserFolder,
    Install (..),
    installOf,
    runningInstall,
    upgradable,
    mayUpgrade,
    InstallState (..),
    installState,
    stateWarnings,

    -- * The exchange
    Move (..),
    RefusedMove (..),
    exchangeMoves,
    undone,
    runMoves,
    saying,
    patiently,
    binFolder,
    programEntry,
    lockName,
    nextName,
    uninstallerName,

    -- * The service of an install for every user
    FoundService (..),
    WhenFound (..),
    findService,
    servedStore,
    setUpArguments,
    serviceSays,
    askDaemon,
    toStartIt,
    Service (..),
    serviceSteps,
    exchangeServed,

    -- * An upgrade
    describeUpgrade,
    installsItself,
    goingBack,
    unlinkedFolder,
    upgradeByInstall,
    runToEnd,
    stagingPrefix,
    Steps (..),
    installRelease,
    replaceRelease,
    unpackRelease,
    putWholeAgain,
    checkRelease,

    -- * A release unpacked in a folder
    releaseFiles,
    lackedBy,
    copyRelease,
    ProgramFound (..),
    programAt,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, allowInterrupt, bracket, catch, displayException, finally, fromException, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (filterM, mfilter, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.Trans (lift)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Version (Version, makeVersion, showVersion)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException (ioe_description))
import Nix.Builder.Devices (devicesRunSeconds)
import Nix.Cli.Release (Offer (..), binFolder, downloadRelease, programEntry, readProgram, releaseContents, releaseFile, releaseName, releaseRequired, saysRelease)
import Nix.Concurrent (overlapped)
import Nix.Daemon.BuildAccounts (PoolSizes (..), madePoolSizes, unSlotCount)
import Nix.Daemon.Client (ClientFailure (..), daemonInfo, offeredVersion, runClient)
import Nix.Daemon.Dial (closeDaemonConnection, connectDaemon, connectionTransport)
import Nix.Daemon.Pipe (defaultPipePath)
import Nix.Daemon.Protocol (DaemonError (errMessage), HandshakeInfo (hiDaemonVersion))
import Nix.Daemon.Service (serviceName)
import Nix.Daemon.ServiceInstall (ServiceState (..), disableService, installedStore, quoteArgument, registeredCommand, serviceEnvironmentVariable, serviceState, splitCommandLine, startService, stopService)
import Nix.Fetch.Archive (FetchFailure (..), unpackArchiveFile)
import Nix.Fetch.Tree (Blob, Tree (..), blobFile)
import Nix.Host (Host (..), currentHost)
import Nix.Process (runOnConsole)
import Nix.Profile.Generation (localAppDataFolder)
import Nix.Store.EntryName (entryNamePath)
import Nix.Store.Path (defaultStoreDir)
import Nix.Store.Tree (flushFile, removeTree)
import Numeric (showHex)
import System.Directory (canonicalizePath, copyFile, createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, getHomeDirectory, getPermissions, listDirectory, pathIsSymbolicLink, removePathForcibly, renamePath, setOwnerWritable, setPermissions)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (Exclusive), tryLockFile, unlockFile, withTryFileLock)
import System.FilePath (equalFilePath, takeDirectory, takeFileName, (</>))
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.OsPath (decodeFS)
import System.Process (CreateProcess (create_group), proc)
import System.Timeout (timeout)
import Text.Read (readMaybe)
#if defined(mingw32_HOST_OS)
import Foreign.Ptr (nullPtr)
import Nix.Daemon.ServiceInstall (actAsAdministrators)
import System.Win32.Shell (cSIDL_PROGRAM_FILES, sHGFP_TYPE_CURRENT, sHGetFolderPath)
#else
import System.Posix.Files (fileOwner, getFileStatus, setFileMode)
import System.Posix.User (getEffectiveUserID)
#endif

-- ---------------------------------------------------------------------------
-- Going from one release to another
-- ---------------------------------------------------------------------------

-- | The release an upgrade goes to.
data Wanted
  = -- | The newest one, given none.
    NewestRelease !Version
  | -- | The one the command line names.
    NamedRelease !Version
  deriving (Eq, Show)

-- | The version of the release an upgrade goes to.
wantedRelease :: Wanted -> Version
wantedRelease (NewestRelease version) = version
wantedRelease (NamedRelease version) = version

-- | Why an upgrade of the release that runs has nothing to do, where it has
-- nothing.  It goes to an older release only where that is named.  The version
-- that runs says nothing of the rest of an install that is not whole, which
-- always has something to do.
nothingToDo :: InstallState -> Version -> Wanted -> Maybe Text
nothingToDo CutShort _ _ = Nothing
nothingToDo Whole running wanted = case wanted of
  NewestRelease newest
    | running == newest -> Just (releaseName running <> " is installed, and it is the newest release.")
    | running > newest -> Just (releaseName running <> " is installed, and the newest release is " <> T.pack (showVersion newest) <> ".")
  NamedRelease named
    | running == named -> Just (releaseName running <> " is installed already.")
  _ -> Nothing

-- | The newest release that has none of the @self@ commands.
lastWithoutSelf :: Version
lastWithoutSelf = makeVersion [0, 25, 0, 0]

-- | What a finished upgrade from one release to another says.  The two are
-- the same where an install that was not whole is so again.
upgradedLines :: Install -> Version -> Version -> [Text]
upgradedLines install from to
  | from == to = [releaseName to <> " is installed again, whole."]
  | otherwise =
      [ releaseName to <> " is installed in the place of " <> T.pack (showVersion from) <> ".",
        if to > lastWithoutSelf
          then goBackLine from
          else releaseName to <> " has no self upgrade command. To come back, run the installer" <> installerFor install
      ]

-- | How an upgrade from a release is taken back.
goBackLine :: Version -> Text
goBackLine from = "To go back, run: nova-nix self upgrade " <> T.pack (showVersion from)

-- | What an upgrade on Windows says once the new release has installed itself,
-- besides what that release said.
goingBack :: Version -> Version -> [Text]
goingBack from to = [goBackLine from | from /= to]

-- | Why an upgrade does not go to a release: on Windows the release installs
-- itself, so it has to have a @self install@.
installsItself :: Host -> Install -> Version -> Either Text ()
installsItself WindowsHost install to
  | to <= lastWithoutSelf =
      Left
        ( releaseName to
            <> " has no self install command, so nova-nix self upgrade cannot install it. To install it, run in "
            <> shell
            <> ": & ([scriptblock]::Create((irm "
            <> scriptWithoutSelf
            <> "))) -Version "
            <> T.pack (showVersion to)
            <> daemonFlag
        )
  where
    (shell, daemonFlag) = case install of
      SharedInstall _ -> ("an elevated PowerShell", " -Daemon")
      _ -> ("PowerShell", "")
installsItself _ _ _ = Right ()

-- | The last script of the installer that puts a release in place itself on
-- Windows.  Those after it run the release's @self install@.
scriptWithoutSelf :: Text
scriptWithoutSelf = "https://raw.githubusercontent.com/Novavero-AI/install-nova-nix/v1.9.2/install.ps1"

-- | Refuse an install whose folder is a link.  A release is unpacked and
-- started beside the folder, which for a link is beside where it leads, where
-- others may be able to write.
unlinkedFolder :: FilePath -> IO (Either Text ())
unlinkedFolder folder = verdict <$> pathIsSymbolicLink folder
  where
    verdict linked
      | linked = Left (T.pack folder <> " is a link, so nothing was changed. Make it a folder that holds the install, then run this again.")
      | otherwise = Right ()

-- | How the installer is named for an install, after the words for it.  It
-- refuses to put an install for one user beside one for every user, so it is
-- told which this is.
installerFor :: Install -> Text
installerFor = \case
  SharedInstall _ -> " with -Daemon: " <> multiUserUrl
  OwnInstall _ -> ": " <> installerUrl
  OtherInstall _ -> ": " <> installerUrl

-- | Where the installer is.
installerUrl :: Text
installerUrl = "https://github.com/Novavero-AI/install-nova-nix"

-- ---------------------------------------------------------------------------
-- The install
-- ---------------------------------------------------------------------------

-- | The folders the installer puts nova-nix in, where the system has them.
data InstallFolders = InstallFolders
  { -- | For one user.
    ownFolder :: !(Maybe FilePath),
    -- | For every user of the machine.
    sharedFolder :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

-- | The folder the installer's POSIX script puts nova-nix in for one user,
-- below the home folder.
posixInstallName :: FilePath
posixInstallName = ".nova-nix"

-- | The folder it puts nova-nix in for every user.
posixDaemonFolder :: FilePath
posixDaemonFolder = "/nix/var/nova-nix"

-- | The unit file of the daemon of an install for every user on Linux, and
-- the record in the folder of the store of why that folder is root's.
posixDaemonUnit, posixDaemonRecord :: FilePath
posixDaemonUnit = "/etc/systemd/system/nova-nix-daemon.service"
posixDaemonRecord = "/nix/.nova-nix-daemon"

-- | The label and the property list of the daemon's job on macOS.
darwinDaemonLabel, darwinDaemonPlist :: FilePath
darwinDaemonLabel = "ai.novavero.nova-nix.daemon"
darwinDaemonPlist = "/Library/LaunchDaemons/" <> darwinDaemonLabel <> ".plist"

-- | Where the installer puts nova-nix on Windows for one user, below the
-- Local AppData folder, and for every user, below Program Files, which to a
-- 64-bit process is the 64-bit one.  Windows is asked for both and no
-- variable names them, since a user can set a variable and an install for
-- every user is changed with full rights.
oneUserFolder, everyUserFolder :: IO (Either Text FilePath)
oneUserFolder = localAppDataFolder >>= traverse (fmap (</> "Programs" </> "nova-nix") . decodeFS)
#if defined(mingw32_HOST_OS)
everyUserFolder = tried (Right . (</> "nova-nix") <$> sHGetFolderPath nullPtr cSIDL_PROGRAM_FILES nullPtr sHGFP_TYPE_CURRENT)
#else
everyUserFolder = pure (Left "this host has no Program Files folder")
#endif

-- | How the nova-nix that runs was installed.
data Install
  = -- | By the installer for one user, in this folder.
    OwnInstall !FilePath
  | -- | By the installer for every user, in this folder.
    SharedInstall !FilePath
  | -- | In some other way, with the program at this path.
    OtherInstall !FilePath
  deriving (Eq, Show)

-- | The install that a program is of.  The paths are canonical.
installOf :: InstallFolders -> FilePath -> Install
installOf folders program
  | isIn (ownFolder folders) = OwnInstall root
  | isIn (sharedFolder folders) = SharedInstall root
  | otherwise = OtherInstall program
  where
    root = takeDirectory (takeDirectory program)
    isIn = any (\folder -> equalFilePath (folder </> programEntry) program)

-- | The install this process runs from.
runningInstall :: IO Install
runningInstall = installOf <$> folders <*> (getExecutablePath >>= canonicalizePath)
  where
    folders = case currentHost of
      WindowsHost -> InstallFolders <$> known oneUserFolder <*> known everyUserFolder
      PosixHost -> do
        home <- getHomeDirectory
        InstallFolders <$> canonical (Just (home </> posixInstallName)) <*> canonical (Just posixDaemonFolder)
    known folder = folder >>= canonical . either (const Nothing) Just
    canonical = traverse canonicalizePath

-- | The folder of an install that @nova-nix self upgrade@ works on, or why it
-- leaves the install alone.
upgradable :: Host -> Install -> Either Text FilePath
upgradable host = \case
  OwnInstall root -> Right root
  SharedInstall root -> case host of
    WindowsHost -> Right root
    PosixHost ->
      Left ("nova-nix is installed for every user of this machine, in " <> T.pack root <> ". Run the installer again with --daemon to upgrade it: " <> multiUserUrl)
  OtherInstall program ->
    Left (T.pack program <> " is not where the installer puts nova-nix. Upgrade it the way it was installed.")

-- | The installer's page on installs for every user.
multiUserUrl :: Text
multiUserUrl = installerUrl <> "/blob/main/docs/guides/multi-user.md"

-- | Refuse an install that this process may not change, given the install and
-- its folder.  One for every user on Windows needs an elevated process, which
-- then acts for the machine's administrators.  On POSIX the install has to be
-- the user's who runs this: on macOS @sudo@ leaves @HOME@ as it was, so root
-- would find the user's install and leave files in it that the user can neither
-- upgrade nor remove.
mayUpgrade :: Install -> FilePath -> IO (Either Text ())
#if defined(mingw32_HOST_OS)
mayUpgrade install _ = case install of
  SharedInstall _ -> tried actAsAdministrators
  _ -> pure (Right ())
#else
mayUpgrade _ root = verdict . fileOwner <$> getFileStatus root <*> getEffectiveUserID
  where
    verdict owner user
      | owner == user = Right ()
      | otherwise = Left (T.pack root <> " belongs to uid " <> T.pack (show owner) <> ", not to uid " <> T.pack (show user) <> "; leaving it in place. Run the upgrade as the user who installed nova-nix, without sudo.")
#endif

-- | Whether an install's folder holds one release.
data InstallState
  = -- | It does.
    Whole
  | -- | An upgrade that was cut short may have left parts of two there.
    CutShort
  deriving (Eq, Show)

-- | The state of the install in a folder, told by whether the folder that a
-- release arrives in is there.
installState :: FilePath -> IO InstallState
installState root = (\there -> if there then CutShort else Whole) <$> doesPathExist (root </> nextName)

-- | What to warn of before an upgrade of an install in a state.
stateWarnings :: InstallState -> [Text]
stateWarnings = \case
  Whole -> []
  CutShort -> ["an earlier upgrade was cut short, and may have left parts of two releases"]

-- | The names in an install's folder that are no part of a release: where a
-- release arrives, where the old one goes, the lock, and what the installer
-- puts beside a release on Windows.
nextName, previousName, lockName, uninstallerName :: FilePath
nextName = "next"
previousName = "previous"
lockName = "upgrade.lock"
uninstallerName = "uninstall.ps1"

-- | What a release is moved by, given the names in its @bin@ and in its
-- folder: each entry of @bin@, and every other entry of the folder.
releaseEntries :: [FilePath] -> [FilePath] -> [FilePath]
releaseEntries programs others = map (binFolder </>) programs <> filter (`notElem` [binFolder, nextName, previousName, lockName, uninstallerName]) others

-- ---------------------------------------------------------------------------
-- The exchange
-- ---------------------------------------------------------------------------

-- | A rename, from a path to one where nothing is, or where the file is that
-- it replaces.
data Move = Move
  { moveFrom :: !FilePath,
    moveTo :: !FilePath
  }
  deriving (Eq, Show)

-- | An exchange that stopped at a move.
data RefusedMove = RefusedMove
  { refusedMove :: !Move,
    -- | Why the system refused it, or 'Nothing' where an interrupt stopped it.
    refusedFor :: !(Maybe IOException),
    -- | The moves before it that could not be taken back.
    refusedLeft :: ![Move]
  }
  deriving (Eq, Show)

-- | The moves that put a new release in the place of an old one, given the
-- install's folder, the folder the old release goes to, the folder the new
-- one is in, and the entries of the old and of the new one.  The program is
-- exchanged last.  POSIX renames the new one over the old one, so there is
-- always a program: without one the installer takes the folder for no install
-- of its own.  Windows replaces no program that runs, so there the old one
-- goes out first, and the program is missing between the last two moves.
exchangeMoves :: Host -> FilePath -> FilePath -> FilePath -> [FilePath] -> [FilePath] -> [Move]
exchangeMoves host root outgoing incoming oldEntries newEntries =
  map out oldOthers <> map enter newOthers <> programOut <> map enter newProgram
  where
    (oldProgram, oldOthers) = partition (== programEntry) oldEntries
    (newProgram, newOthers) = partition (== programEntry) newEntries
    programOut = case host of
      WindowsHost -> map out oldProgram
      PosixHost -> []
    out entry = Move (root </> entry) (outgoing </> entry)
    enter entry = Move (incoming </> entry) (root </> entry)

-- | Make every move in order and then finish, or make none: where a move
-- fails, those before it are taken back, the latest first.  Interrupts are
-- held off until the end, so one that comes once the last move is made cannot
-- keep the finish from saying so.  The exception is a rename that waits for
-- its next try.  An interrupt there takes the moves back too, and goes on once
-- everything is as it was; where something is not, that is answered in its
-- place, since the person has to know it.
runMoves :: (Move -> IO ()) -> IO () -> [Move] -> IO (Either RefusedMove ())
runMoves rename finish = mask_ . go []
  where
    go _ [] = Right <$> finish
    go made (move : rest) =
      try (rename move) >>= \case
        Right () -> go (move : made) rest
        Left (failure :: SomeException) -> do
          left <- uninterruptibleMask_ (catMaybes <$> traverse takeBack made)
          case fromException failure of
            Nothing | null left -> throwIO failure
            refusal -> pure (Left (RefusedMove move refusal left))
    takeBack move = (Nothing <$ rename (flipped move)) `catch` \(_ :: IOException) -> pure (Just move)

-- | The move that takes a move back.
flipped :: Move -> Move
flipped (Move from to) = Move to from

-- | The moves that take back moves that were all made, the latest first.
undone :: [Move] -> [Move]
undone = map flipped . reverse

-- | Say a line, and drop one that cannot be written, as where a full disk holds
-- the output: what the line is about has to go on, or half an exchange stays.
saying :: (Text -> IO ()) -> Text -> IO ()
saying say line = say line `catch` \(_ :: IOException) -> pure ()

-- | Do what an open file may refuse on Windows, where a virus scanner or the
-- indexer has a new file open for a moment: a failure of the kind to wait for
-- is tried again, and the first wait names the path it is for.
patiently :: (Text -> IO ()) -> (IOException -> Bool) -> FilePath -> IO a -> IO a
patiently say waitsFor path act = go $ case currentHost of
  WindowsHost -> zipWith (*>) (saying say waiting : repeat (pure ())) (map threadDelay openFileWaits)
  PosixHost -> []
  where
    waiting = "Waiting for another program to let go of " <> T.pack path <> "."
    go waits =
      try act >>= \case
        Right done -> pure done
        Left failure
          | wait : later <- waits, waitsFor failure -> wait *> go later
          | otherwise -> throwIO failure

-- | The waits between the tries of what an open file refuses, in
-- microseconds: 9.5 seconds in all.  Where the program that has the file open
-- shares it with nobody, the Win32 package repeats each of the eight tries of a
-- rename or a removal for 2 seconds by itself, which makes that 25.5 seconds.
openFileWaits :: [Int]
openFileWaits = map (* 100000) [1, 2, 4, 8, 16, 32, 32]

-- | What to say of an exchange that stopped, given how an install that is not
-- whole becomes so.
refusedText :: Text -> RefusedMove -> Text
refusedText remedy refused = case refusedLeft refused of
  [] -> stoppedAt refused <> " Nothing was changed." <> hint
  left -> stoppedAt refused <> " These could not be moved back: " <> T.intercalate ", " [moved move | move <- left] <> ". " <> remedy
  where
    moved move = T.pack (moveFrom move) <> ", now " <> T.pack (moveTo move)
    hint = case currentHost of
      WindowsHost | any isPermissionError (refusedFor refused) -> " Close the program that has it open, or the terminal that is in it, and run the command again."
      _ -> ""

-- | The move that an exchange stopped at, and why.
stoppedAt :: RefusedMove -> Text
stoppedAt refused = "cannot move " <> T.pack (moveFrom (refusedMove refused)) <> " (" <> reason <> ")."
  where
    reason = maybe "interrupted" (T.dropWhileEnd (== '.') . T.pack . ioe_description) (refusedFor refused)

-- | How an install that is not whole becomes so.
putWholeAgain :: Install -> Text
putWholeAgain install =
  "Run the command again to put a whole release there, or, where nova-nix does not run, the installer" <> case install of
    SharedInstall _ -> " with -Daemon (" <> multiUserUrl <> ")."
    _ -> " (" <> installerUrl <> ")."

-- | The state that an exchange which stopped leaves an install in, given the
-- one before it.
stateAfter :: InstallState -> RefusedMove -> InstallState
stateAfter before refused
  | null (refusedLeft refused) = before
  | otherwise = CutShort

-- ---------------------------------------------------------------------------
-- The service of an install for every user
-- ---------------------------------------------------------------------------

-- | What the service does when an upgrade first looks at it.  Whether it runs is
-- asked again as it is stopped.
data WhenFound
  = -- | It is stopped.
    NotRunning
  | -- | It runs, and says it is this.
    Answering !Text
  | -- | It runs, and does not answer, as where @allowed-users@ does not name the
    -- account that upgrades.
    Silent
  deriving (Eq, Show)

-- | The service as an upgrade finds it.
data FoundService = FoundService
  { foundDoing :: !WhenFound,
    -- | The store it serves.
    foundStore :: !FilePath,
    -- | How many build accounts of each kind there are.
    foundAccounts :: !PoolSizes
  }

-- | The service of an install in a folder, where the install has one, or why an
-- upgrade leaves the install alone.
findService :: Install -> FilePath -> IO (Either Text (Maybe FoundService))
findService install root = case install of
  SharedInstall _ -> tried $ do
    store <- servedStore root <$> registeredCommand
    traverse (\served -> Just <$> (FoundService <$> doing <*> pure served <*> madePoolSizes)) store
  _ -> pure (Right Nothing)
  where
    doing =
      serviceState >>= \case
        ServiceNotRunning -> pure NotRunning
        ServiceRunning -> either (const Silent) Answering <$> askService

-- | The store that the service serves, given an install's folder and the command
-- line the service is registered with, or why it is not the install's.
servedStore :: FilePath -> Maybe String -> Either Text FilePath
servedStore root = \case
  Nothing -> refuse "is not registered"
  Just command -> case (splitCommandLine command, installedStore command) of
    (program : _, Just store) | equalFilePath program (root </> programEntry) -> Right store
    _ -> refuse ("does not serve a store with the nova-nix in " <> T.pack root <> ", but runs " <> T.pack command)
  where
    refuse why = Left ("the service " <> serviceName <> " " <> why <> ". Run the installer again with -Daemon: " <> multiUserUrl)

-- | The arguments that a release sets the service up with as it is.  The numbers
-- of build accounts are named, since a release that is not told them may make or
-- remove some.
setUpArguments :: FoundService -> [String]
setUpArguments found =
  ["daemon", "install", "--store", foundStore found]
    <> count "--build-accounts" (ordinarySlots (foundAccounts found))
    <> count "--fixed-output-accounts" (fixedOutputSlots (foundAccounts found))
  where
    count flag = maybe [] (\slots -> [flag, show (unSlotCount slots)])

-- | Run a program of a release, and answer what it says where it fails.  It is
-- in a process group of its own, so that Ctrl-C does not end it halfway.
runInstalled :: FilePath -> [String] -> IO (Either Text ())
runInstalled program arguments = tried (ended <$> readProgram (proc program arguments) {create_group = True})
  where
    ended = \case
      (ExitSuccess, _, _) -> Right ()
      (_, printed, errors) -> Left (T.strip (printed <> errors))

-- | Which release the service says it is, or why it does not say it.  It is
-- asked where it listens, whatever the environment of this process names.
askService :: IO (Either Text Text)
askService = do
  address <- maybe defaultPipePath TE.encodeUtf8 . mfilter (not . T.null) <$> serviceEnvironmentVariable "NIX_DAEMON_SOCKET_PATH"
  -- The time runs out on another thread, since interrupts may be held off on
  -- this one.
  askDaemon answerWait address

-- | Which release the daemon at an address says it is, or why it does not say
-- it in the time given, in microseconds.
askDaemon :: Int -> ByteString -> IO (Either Text Text)
askDaemon wait address = do
  (answer, ()) <- overlapped (timeout wait (tried (ask address))) (pure ())
  pure (fromMaybe (Left "it does not answer") answer)
  where
    ask at = bracket (connectDaemon at) (traverse_ closeDaemonConnection) (either (pure . Left) greet)
    greet connection = either (Left . failureText) named <$> runClient defaultStoreDir offeredVersion (connectionTransport connection) (const (pure ())) daemonInfo
    named info = maybe (Left "it does not say its version") (Right . TE.decodeUtf8Lenient) (info >>= hiDaemonVersion)
    failureText = \case
      DaemonFailed refusal -> TE.decodeUtf8Lenient (errMessage refusal)
      NotSent why -> why
      ConnectionLost why -> why

-- | How long the service has to say which release it is, in microseconds.  It is
-- running for Windows before it waits for the service that gives a build its
-- devices, and answers only after that wait.
answerWait :: Int
answerWait = (devicesRunSeconds + answerSeconds) * 1000000

-- | How long, in seconds, the service has for the answer itself.
answerSeconds :: Int
answerSeconds = 30

-- | Whether the service is a release, given what it did before the upgrade and
-- what it answers now.  One that ran and did not answer this account before says
-- nothing by its silence.  One that was started since has shown nothing of the
-- kind, so it has to answer.
serviceSays :: Version -> WhenFound -> Either Text Text -> Either Text ()
serviceSays version found = \case
  Right said
    | said == releaseName version -> Right ()
    | otherwise -> Left ("it is " <> said <> ", not " <> releaseName version)
  Left why
    | found == Silent -> Right ()
    | otherwise -> Left why

-- | What an exchange does with the service.  Each step says why it failed.
data Service = Service
  { -- | What it is called in a message.
    called :: !Text,
    -- | What it does while the folder holds parts of two releases.
    leftDown :: !Text,
    -- | Disables it, where the system would start it meanwhile, and answers what
    -- gives it back its start type.
    disableIt :: !(IO (Either Text (IO (Either Text ())))),
    -- | Stops it, which ends the builds it runs, and answers whether it ran.
    stopIt :: !(IO (Either Text ServiceState)),
    -- | Sets it up for the program that is in the install's folder, after which
    -- the system starts it by itself.
    setItUp :: !(IO (Either Text ())),
    -- | Sets it up as it was, once the old release is back in its place.
    setOldUp :: !(IO (Either Text ())),
    -- | Starts it, and checks that it is the release upgraded from.
    startOld :: !(IO (Either Text ())),
    -- | Starts it, and checks that it is the release upgraded to.
    startNew :: !(IO (Either Text ())),
    -- | How it is set up and started by hand, as a sentence.
    byHand :: !(IO Text),
    -- | How an install that could not be moved back becomes whole.
    wholeAgain :: !Text
  }

-- | The steps for the service of the install in a folder, given what says what
-- they do, how an install that could not be moved back becomes whole, and the
-- versions upgraded from and to.  Where which release it is upgraded from is
-- not known, any answer of the service is taken for it.
serviceSteps :: (Text -> IO ()) -> Text -> FilePath -> Maybe Version -> Version -> FoundService -> Service
serviceSteps say whole root from to found =
  Service
    { called = "The service " <> serviceName,
      leftDown = "is disabled until then",
      disableIt = fmap tried <$> tried (Right . fmap Right <$> disableService),
      stopIt = step ("Stopping the service " <> serviceName <> ", which ends any build it runs.") stopService,
      setItUp = setUp,
      setOldUp = setUp,
      startOld = startAs from,
      startNew = startAs (Just to),
      byHand = pure ("To set it up and start it, run: nova-nix " <> T.pack (unwords (map quoteArgument arguments)) <> "; Start-Service " <> serviceName),
      wholeAgain = whole
    }
  where
    arguments = setUpArguments found
    setUp = step ("Setting up the service " <> serviceName <> ". This can take a while on a large store: do not close this window.") (runInstalled (root </> programEntry) arguments)
    step :: Text -> IO (Either Text a) -> IO (Either Text a)
    step line act = saying say line *> tried act
    startAs release =
      step ("Starting the service " <> serviceName <> maybe "" ((" with " <>) . releaseName) release <> ".") . runExceptT $
        ExceptT startService *> ExceptT (maybe anyRelease (`serviceSays` foundDoing found) release <$> askService)
    anyRelease = \case
      Left why | foundDoing found /= Silent -> Left why
      _ -> Right ()

-- | Make an exchange with the service stopped, given the state of the install,
-- the moves and the moves back, each as 'runMoves' makes them, and the finish.
-- The service is disabled and stopped, the moves are made, the service is set up
-- for the new release, and it is started if it ran.  Where one of these fails,
-- the old release goes back and its service is set up and started in the same
-- way, and the answer says what failed and what the service does.  Where the
-- folder is left with parts of two releases, the service stays as it is then,
-- stopped and disabled.  An interrupt stops it only until the moves are made,
-- and goes on once everything is as it was.  The service of Linux or macOS is
-- not disabled, and says that it ran, so it is always started.
--
-- On Windows a service that was stopped is never started.  In a whole install it
-- has its start type back at the end, after any start.  Windows plans to
-- start one again that failed as it started, so a start that fails could
-- leave a stopped service running once the upgrade has ended.
exchangeServed :: Service -> InstallState -> IO (Either RefusedMove ()) -> IO (Either RefusedMove ()) -> IO () -> IO (Either (InstallState, Text) ())
exchangeServed service before there back finish =
  mask_ . whileDisabled $ \giveBack ->
    uninterruptibleMask_ (stopIt service) >>= \case
      -- A service that is stopped needs no stop that could fail, so this one is
      -- taken to have been running.
      Left why -> stoppedWith giveBack ServiceRunning (why <> ". Nothing was changed.")
      Right ran ->
        try (allowInterrupt *> there) >>= \case
          Left (failure :: SomeException) -> resume giveBack ran >>= either (answer ran "the run was interrupted. Nothing was changed." . Left) (const (throwIO failure))
          Right (Left refused)
            | null (refusedLeft refused) -> stoppedWith giveBack ran (refusedText (wholeAgain service) refused)
            | otherwise -> pure (Left (CutShort, refusedText (wholeAgain service) refused <> staysDisabled))
          Right (Right ()) -> uninterruptibleMask_ (runExceptT (ExceptT (setItUp service) *> ExceptT (startIf ran (startNew service)) *> ExceptT (asFound giveBack)) >>= either (goBack giveBack ran) (const (Right <$> finish)))
  where
    whileDisabled rest = uninterruptibleMask_ (disableIt service) >>= either (\why -> pure (Left (before, why <> ". Nothing was changed."))) rest
    stoppedWith giveBack ran why = resume giveBack ran >>= answer ran why
    answer ran why outcome = (\now -> Left (before, why <> now)) <$> serviceNow ran outcome
    startIf ran start = case ran of
      ServiceNotRunning -> pure (Right ())
      ServiceRunning -> start
    -- A set-up has Windows start the service by itself from then on, so it
    -- gets its start type back, and a disabled or manual one stays so.  That is
    -- after any start, which Windows refuses a disabled one.  In an install
    -- that was not whole, the run that was cut short may be what disabled it.
    asFound giveBack = case before of
      Whole -> giveBack
      CutShort -> pure (Right ())
    resume giveBack ran = uninterruptibleMask_ (runExceptT (ExceptT giveBack *> ExceptT (startIf ran (startOld service))))
    staysDisabled = " " <> called service <> " " <> leftDown service <> "."
    goBack giveBack ran why = do
      let failed = "the service does not work with the new release."
          -- What a release says of the service as its set-up fails is over once
          -- the other release is back, so it comes last and as what was said.
          saidThen = "\nThe new release failed with: " <> why
      disabled <- disableIt service
      stopped <- stopIt service
      back >>= \case
        Left refused -> pure (Left (CutShort, failed <> " The old one could not be put back: " <> stoppedAt refused <> " " <> wholeAgain service <> either (\problem -> " " <> called service <> " may not run (" <> problem <> ").") (const staysDisabled) (void disabled *> void stopped) <> saidThen))
        Right () -> runExceptT (ExceptT (setOldUp service) *> ExceptT (resume (pure (Right ())) ran) *> ExceptT (asFound giveBack)) >>= fmap (\now -> Left (before, failed <> " The old one is back in its place." <> now <> saidThen)) . serviceNow ran
    serviceNow ran = \case
      Right () -> pure $ case ran of
        -- Windows may still start it later: one that failed a moment before,
        -- that starts late after a boot or that a client asks for.
        ServiceNotRunning -> " " <> called service <> " was stopped, and was not started."
        ServiceRunning -> " " <> called service <> " runs again."
      Left why -> ((" " <> called service <> " is not as it was before, and may be disabled (" <> why <> "). ") <>) <$> byHand service

-- | How a service that is stopped is started.  Windows refuses to start a
-- disabled one.
toStartIt :: Text
toStartIt = "To start it, run: Start-Service " <> serviceName <> ". A disabled one needs Set-Service " <> serviceName <> " -StartupType Automatic first."

-- | Run a step, and answer a failure of the system as the step's own.
tried :: IO (Either Text a) -> IO (Either Text a)
tried step = step `catch` \(failure :: IOException) -> pure (Left (T.pack (displayException failure)))

-- ---------------------------------------------------------------------------
-- An upgrade
-- ---------------------------------------------------------------------------

-- | What an upgrade of the install in a folder changes, a line each.  On
-- Windows the new release installs itself, and what it does is its own to say.
describeUpgrade :: Host -> Install -> FilePath -> Version -> Offer -> [Text]
describeUpgrade host install root from offer =
  ("downloading " <> releaseFile to (offerArchive offer)) : case host of
    PosixHost -> ["putting " <> releaseName to <> " in the place of " <> old <> " in " <> T.pack root]
    WindowsHost ->
      ("having " <> releaseName to <> " install itself in " <> T.pack root <> ", in the place of " <> old)
        : ["which stops the service " <> serviceName <> " if it runs, ending any build it runs, and sets it up with the new release" | SharedInstall _ <- [install]]
  where
    to = offerRelease offer
    old = T.pack (showVersion from)

-- | How a release is put in an install's folder.
data Steps = Steps
  { -- | Writes the release in the second folder, which is not there, given the
    -- folder it arrives in, and answers the path in the second of every file
    -- and folder written.
    fillRelease :: !(FilePath -> FilePath -> ExceptT Text IO [FilePath]),
    -- | Checks the release's program, at this path, once it is there.
    checkProgram :: !(FilePath -> IO (Either Text ())),
    -- | Says that it waits.
    sayWaiting :: !(Text -> IO ()),
    -- | What to do with the service of an install that has one.
    servedBy :: !(Maybe Service),
    -- | Records and reports the release, once it is in place and before an
    -- interrupt can come.
    finishUpgrade :: !(IO ()),
    -- | How an install with no service that could not be moved back becomes
    -- whole.
    runAgain :: !Text
  }

-- | Put another release in the place of the one in an install's folder.  A
-- refusal leaves the install as it was, unless it says otherwise, and so does
-- an upgrade of the same install that is running already.
installRelease :: Steps -> FilePath -> IO (Either Text ())
installRelease steps root = holding root (replaceRelease steps root)

-- | Do a thing with the lock of an install, or say that it is taken.
holding :: FilePath -> IO (Either Text a) -> IO (Either Text a)
holding root act =
  fromMaybe (Left ("another run that changes the nova-nix in " <> T.pack root <> " is at work"))
    <$> withTryFileLock (root </> lockName) Exclusive (const act)

-- | What the name of a folder that a release is unpacked in, beside an
-- install's folder, begins with.
stagingPrefix :: FilePath
stagingPrefix = ".nova-nix-upgrade-"

-- | Have the release of an offer install itself over the install in a folder,
-- as @self upgrade@ does on Windows, and answer how its program ended.  It is
-- downloaded, checked, and unpacked in a folder of its own beside the install,
-- where only who may change the install may write, and is removed once the
-- program has ended.  A lock in that folder keeps another run from removing it
-- meanwhile.  The lock of the install is let go before the program starts,
-- since that takes it.
upgradeByInstall ::
  (Text -> IO ()) ->
  Install ->
  FilePath ->
  Offer ->
  -- | Reads what is at a URL.
  (Text -> IO (Either Text ByteString)) ->
  -- | Checks the release's program.
  (FilePath -> IO (Either Text ())) ->
  -- | Runs a program to its end.
  (FilePath -> [String] -> IO ExitCode) ->
  IO (Either Text ExitCode)
upgradeByInstall say install root offer download check start = do
  time <- getMonotonicTimeNSec
  own <- newIORef Nothing
  let beside = takeDirectory root
      staging = beside </> (stagingPrefix <> showHex time "")
      release = staging </> "release"
      program = release </> programEntry
      -- A folder that a run holds is left, and a link is removed as itself.
      sweep folder = tidy say folder $ do
        -- Another upgrade removes its own folder with no lock of the install,
        -- so one that has gone meanwhile is done.
        let clear = do
              linked <- pathIsSymbolicLink folder
              free <- if linked then pure True else isJust <$> withTryFileLock (folder </> lockName) Exclusive (const (pure ()))
              when free (removeTree folder)
        clear `catch` \failure -> unless (isDoesNotExistError failure) (throwIO failure)
      unpack = runExceptT $ do
        lift $ do
          left <- filter (stagingPrefix `isPrefixOf`) <$> listDirectory beside
          traverse_ (sweep . (beside </>)) left
          createDirectory staging
          tryLockFile (staging </> lockName) Exclusive >>= writeIORef own
        _ <- unpackRelease say (downloadRelease download offer) staging release
        ExceptT (check program)
      arguments = ["self", "install"] <> ["--daemon" | SharedInstall _ <- [install]] <> ["--yes"]
      finished = do
        readIORef own >>= traverse_ unlockFile
        tidy say staging (removeTree staging)
  ( holding root unpack
      >>= traverse (const (start program arguments))
    )
    `finally` finished

-- | Fill the folder of a release from its archive, which is read and unpacked
-- in the folder the release arrives in, saying where that waits.
unpackRelease :: (Text -> IO ()) -> IO (Either Text ByteString) -> FilePath -> FilePath -> ExceptT Text IO [FilePath]
unpackRelease say readArchive next release = do
  let archive = next </> "archive"
      unpacked = next </> "unpacked"
  lift (createDirectoryIfMissing True unpacked)
  bytes <- ExceptT readArchive
  lift (BS.writeFile archive bytes)
  tree <- ExceptT (first fetchMessage . snd <$> unpackArchiveFile unpacked archive)
  placeTree say unpacked release tree

-- | Bring a release into an install's folder, which has a @bin@, and exchange
-- it for the one there.  The caller holds the lock of the install.
replaceRelease :: Steps -> FilePath -> IO (Either Text ())
replaceRelease steps root = do
  before <- installState root
  outcome <- runExceptT (withExceptT (before,) arrive >>= exchange steps before root release) `onException` leave before
  leave (either fst (const Whole) outcome)
  pure (first snd outcome)
  where
    next = root </> nextName
    release = next </> "release"
    says = sayWaiting steps
    -- The next upgrade knows by this folder that the install is not whole, so
    -- the folder is emptied and never away for a moment.
    empty = listDirectory next >>= traverse_ (removePathForcibly . (next </>))
    leave = \case
      Whole -> tidy says next (removePathForcibly next)
      CutShort -> tidy says next empty
    -- Answers what a whole release has in its folder and in its @bin@.
    arrive = do
      lift (createDirectoryIfMissing True next *> patiently says (const True) next empty)
      placed <- fillRelease steps next release
      unless (programEntry `elem` placed) (throwError ("the release's archive does not hold " <> T.pack programEntry))
      ExceptT (checkProgram steps (release </> programEntry))
      gone <- lift (filterM (fmap not . doesPathExist . (release </>)) placed)
      unless (null gone) (throwError ("another program, such as a virus scanner, took these files of the new release away, so nothing was changed: " <> T.intercalate ", " (map T.pack gone)))
      let entriesOf folder = [takeFileName path | path <- placed, takeDirectory path == folder]
      pure (releaseEntries (entriesOf binFolder) (entriesOf "."))

-- | Exchange the release in an install's folder, which is in this state, for
-- the one in another folder, given the new one's entries.  A failure comes
-- with the state it leaves.  The old release goes to a numbered folder of its
-- own: an old release's program may still run from an earlier one, which is
-- then not removed.
exchange :: Steps -> InstallState -> FilePath -> FilePath -> [FilePath] -> ExceptT (InstallState, Text) IO ()
exchange steps before root incoming newEntries = do
  (outgoing, oldEntries) <- lift $ do
    removeWhatGoes previous
    inUse <- listDirectory previous `catch` \(_ :: IOException) -> pure []
    let outgoing = previous </> show (1 + foldl' max 0 (mapMaybe readMaybe inUse) :: Int)
    createDirectoryIfMissing True (outgoing </> binFolder)
    entries <- releaseEntries <$> listDirectory (root </> binFolder) <*> listDirectory root
    -- The startup files read the scripts in etc, so a release that has none
    -- leaves them there.
    pure (outgoing, filter (\entry -> entry /= scriptsFolder || scriptsFolder `elem` newEntries) entries)
  let rename (Move from to) = patiently (sayWaiting steps) isPermissionError from (renamePath from to)
      -- The way back from a service that does not work needs the old program,
      -- which only the order for Windows keeps.
      host = maybe currentHost (const WindowsHost) (servedBy steps)
      moves = exchangeMoves host root outgoing incoming oldEntries newEntries
      exchanged = case servedBy steps of
        Nothing -> first (\refused -> (stateAfter before refused, refusedText (runAgain steps) refused)) <$> runMoves rename (finishUpgrade steps) moves
        Just service -> exchangeServed service before (runMoves rename (pure ()) moves) (runMoves rename (pure ()) (undone moves)) (finishUpgrade steps)
      -- The old program is the one that runs this, which Windows removes only
      -- once it has ended, so no wait is for it.
      removeOld = do
        tidy (sayWaiting steps) outgoing (traverse_ (removePathForcibly . (outgoing </>)) (filter (/= programEntry) oldEntries))
        removeWhatGoes previous
  outcome <- lift (exchanged `onException` removeOld)
  -- What could not be moved back is still there for the person who is told.
  unless (either fst (const Whole) outcome == CutShort) (lift removeOld)
  ExceptT (pure outcome)
  where
    previous = root </> previousName
    scriptsFolder = "etc"

-- | Remove what is at a path, waiting for what has it open, and leave what
-- does not go.
tidy :: (Text -> IO ()) -> FilePath -> IO () -> IO ()
tidy say path remove = patiently say (const True) path remove `catch` \(_ :: IOException) -> pure ()

-- | Remove a folder, or as much of it as goes at once: Windows keeps a program
-- that runs, and the next upgrade removes what is left.
removeWhatGoes :: FilePath -> IO ()
removeWhatGoes path = removePathForcibly path `catch` \(_ :: IOException) -> pure ()

-- | Write an unpacked archive's tree in a folder, and answer the path in that
-- folder of every file and folder written.  A file is copied, not moved, since
-- two names of a tree may share the file they were unpacked to, and flushed, so
-- that a power cut after the renames leaves no file without its bytes.  A
-- release holds no link, so one is refused.
placeTree :: (Text -> IO ()) -> FilePath -> FilePath -> Tree Blob -> ExceptT Text IO [FilePath]
placeTree say unpacked folder = place ""
  where
    place path = \case
      TreeFile executable blob -> lift $ do
        let file = folder </> path
        copyFile (blobFile unpacked blob) file
        when executable (makeExecutable file)
        [] <$ patiently say isPermissionError file (flushFile file)
      TreeSymlink _ -> throwError ("the release's archive holds a link, at " <> T.pack path)
      TreeDirectory entries -> do
        lift (createDirectoryIfMissing True (folder </> path))
        concat <$> traverse (placeEntry path) (Map.toList entries)
    placeEntry path (name, entry) = do
      spelled <- ExceptT (entryNamePath name) >>= lift . decodeFS
      let below = path </> spelled
      (below :) <$> place below entry

-- | Let every user run a file, as the archive's mode does.  A build user runs
-- the shell and the network helper of a Linux release, so the owner's right
-- alone is not enough.
makeExecutable :: FilePath -> IO ()
#if defined(mingw32_HOST_OS)
makeExecutable _ = pure ()
#else
makeExecutable path = setFileMode path 0o755
#endif

-- | Refuse a release's program that does not run, or that would not set up the
-- service of the install, where it has one.  Neither changes anything.
checkRelease :: Version -> Maybe FoundService -> FilePath -> IO (Either Text ())
checkRelease version found program = runExceptT (ExceptT (saysRelease version program) *> traverse_ (ExceptT . setsUp) found)
  where
    setsUp service = first refused <$> runInstalled program (setUpArguments service <> ["--dry-run"])
    refused why = releaseName version <> " cannot set up the service " <> serviceName <> ": " <> why

-- | What a release has to have that a folder lacks.
lackedBy :: FilePath -> IO [FilePath]
lackedBy folder = filterM (fmap not . doesPathExist . (folder </>)) releaseRequired

-- | The files of the release in a folder, by their path in it.  A link is
-- followed, since Windows shows what a cloud drive keeps as links.
releaseFiles :: FilePath -> IO [FilePath]
releaseFiles folder = concat <$> for releaseContents walk
  where
    walk path = do
      isFolder <- doesDirectoryExist (folder </> path)
      isFile <- doesFileExist (folder </> path)
      if isFolder
        then listDirectory (folder </> path) >>= fmap concat . traverse (walk . (path </>))
        else pure [path | isFile]

-- | Copy the release in a folder to one that is not there, and answer the path
-- in it of everything written, given what says that it waits and which failure
-- is waited out.  Each file is flushed, so that a power cut after the renames
-- of the exchange leaves no file without its bytes.  Windows flushes no file
-- that is read only, which a copy is where its source was.
copyRelease :: (Text -> IO ()) -> (IOException -> Bool) -> FilePath -> FilePath -> ExceptT Text IO [FilePath]
copyRelease say heldOpen from to = do
  files <- lift (releaseFiles from)
  lift . for_ files $ \path -> do
    let copy = to </> path
    createDirectoryIfMissing True (takeDirectory copy)
    patiently say heldOpen (from </> path) (copyFile (from </> path) copy)
    getPermissions copy >>= setPermissions copy . setOwnerWritable True
    patiently say isPermissionError copy (flushFile copy)
  lacking <- lift (lackedBy to)
  unless (null lacking) $
    throwError ("the release in " <> T.pack from <> " no longer has " <> T.intercalate ", " (map T.pack lacking))
  -- The folders that hold a file are written with it.
  pure (nubOrd (concatMap (takeWhile (/= ".") . iterate takeDirectory) files))

-- | What the program that runs is to the install.
data ProgramFound
  = -- | It is the installed program.  The install is 'CutShort' where files of
    -- the release may be missing in it.
    InstalledProgram !InstallState
  | -- | It is the program of the release unpacked in this folder, which lacks
    -- these.
    ReleaseProgram !FilePath ![FilePath]
  | -- | It is at this path, and is neither.
    LooseProgram !FilePath
  deriving (Eq, Show)

-- | What the running program is to the install in a folder, given how two
-- paths are compared, whether one is inside a folder, and the path of the
-- installed program.
programAt :: (FilePath -> FilePath -> Bool) -> (FilePath -> FilePath -> Bool) -> FilePath -> FilePath -> FilePath -> IO ProgramFound
programAt same inside installed root running
  | same running installed = do
      state <- installState root
      lacking <- lackedBy root
      pure (InstalledProgram (if null lacking then state else CutShort))
  | otherwise = do
      canonical <- canonicalizePath root
      let release = takeDirectory (takeDirectory running)
      if inside canonical running || not (same running (release </> programEntry))
        then pure (LooseProgram running)
        else ReleaseProgram release <$> lackedBy release

-- | Run a program to its end on this process's console ('runOnConsole') and
-- answer how it ended.
runToEnd :: FilePath -> [String] -> IO ExitCode
runToEnd program arguments = runOnConsole (proc program arguments)
