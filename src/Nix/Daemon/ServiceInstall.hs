{-# LANGUAGE CPP #-}

-- | Installing and removing the daemon's Windows service: what
-- @nova-nix daemon install@ and @nova-nix daemon uninstall@ do.  The
-- service runs the daemon ("Nix.Daemon.Service") over one store, as the
-- virtual account @NT SERVICE\\nova-nix@, and the commands change the
-- machine, so they run elevated and on Windows alone.  @nova-nix self upgrade@
-- stops and starts the service that is there around an install of another
-- release's.
--
-- == A service that is stopped for a change
--
-- When the service fails, Windows plans to start it again, up to a minute later,
-- and does so at that time even where the service was started and stopped since.
-- So the service is disabled before it is stopped ('disableService'), and
-- Windows then refuses it that start and does not try it again.  Nor does it
-- start a disabled service for a client that opens the pipe.  An install
-- registers it as one that starts automatically, and a command that fails or is
-- interrupted gives it back the start type it had.  It stays disabled after an
-- uninstall that stopped once it may have begun to hand the store back, since
-- the store may not be the service's to serve, and after a command that ended
-- with the machine or was killed, until an install is run.
--
-- == Checks and changes
--
-- Each command is its checks followed by its changes.  'planInstall' makes
-- the checks the install section below gives, and 'planUninstall' those the
-- uninstall section gives, and neither changes the machine, the store or
-- @%ProgramData%\\nix@.  Each answers what the changes need: the path the
-- executable was checked at, the store as its volume spells it, the command
-- line of the service that is there, the handover found and the plans of the
-- build accounts.  'carryOutInstall' and 'carryOutUninstall' make the changes
-- from what they were given.  'installService' and 'uninstallService' are the
-- two together.  A dry run is the checks alone, and 'describeInstall' and
-- 'describeUninstall' say what the changes would do, as the changes themselves
-- do not run: the dry run of a command whose checks refuse is refused with the
-- command's own words.
--
-- A check sees the machine as it is when it is made, so a plan finds what a
-- change would find unless the machine changes in between.  What it cannot
-- find is what only a change shows: a password file, or the file staged beside
-- it by an install that stopped, that another process holds open without
-- sharing its deletion is found by the uninstall when it removes the file,
-- after it stopped the service, and the install's checks cannot know the
-- access of the service's own account.  The executable it checks, and the
-- sandbox helper beside it, are those of the program that runs it: a dry run
-- says nothing of another copy of the program.
--
-- == Install
--
-- Everything that can refuse is checked before anything changes: the
-- account that runs the install, the executable and the directories on
-- the way to it (@checkServiceBinary@ of "Nix.Store.Access", which gives
-- the path it checked, and that is the path registered), the sandbox helper
-- beside that executable, which must be there and pass the same check
-- ('checkServiceHelper'), a service
-- installed for another store, every node of the store
-- (@checkHandoverGivingBack@),
-- and the build accounts' part (@checkBuildAccounts@ of
-- "Nix.Daemon.BuildAccounts"): a domain controller, a group or an account
-- of their names that nova-nix did not make, a directory that cannot have
-- its entry, a place the password file cannot go, and a system configuration
-- folder or @nix.conf@ that cannot be made the machine's.  A store that does
-- not exist is not refused: the install makes it, as the handover below says,
-- and refuses only where it cannot, a directory above the store's root that
-- does not exist being one.  The store's path must be the volume's own, as
-- upstream Nix requires of a store and its parent directories, which may not
-- be symlinks: it begins with a drive letter, no part of it ends in a space or
-- a dot, the drive is a volume's root and not one made by @subst@ or a mapped
-- network drive, and no directory on it from the drive's root down is a
-- symlink, a junction or a volume mount point, but for the store's root, which
-- may be the folder a volume is mounted in.  A directory of the path that
-- exists is taken by the name its volume gives it (@longStorePath@ of
-- "Nix.Store.Access"), so that a short 8.3 name is the long name it stands
-- for.
--
-- Then the system configuration folder, @%ProgramData%\\nix@, is made, or given
-- its owner and access list where it is there and no account but SYSTEM,
-- Administrators, TrustedInstaller and an administrator owns or can add to it
-- (@makeSystemConfig@).  It is taken before the service is stopped and the
-- store is handed over, so that a folder an account swapped in since the
-- check, which the step looks at again through the handle it changes, fails
-- the install before it has changed anything else, and a failure after it
-- keeps the folder it made, empty and protected so that no other account can
-- make it first, or puts back the owner and access list the folder had.  The
-- service reads the system @nix.conf@ only through a walk of the path to it
-- that finds each folder and the file one that no account but those can change,
-- and an install is what makes the folder one; it never changes the
-- @nix.conf@, which it keeps only as it is.  The check before the first change
-- walks the paths the service reads the same way, so that an install does not
-- leave a service that refuses to start: the @nix.conf@ and each file it
-- includes, in the folder the install makes or in the folder @NIX_CONF_DIR@
-- names for the service, which is the variable as the machine's environment
-- and the service's own registry key hold it ('serviceEnvironmentVariable'),
-- and not the installing process's.  What the check cannot know is the access
-- of the service's own account, so a refusal does not promise that the
-- service starts, and an install that passes it does not.
--
-- Then a service already there is stopped, and the store is handed to the
-- service (@handStore@, given the plan of @checkHandoverGivingBack@).  The
-- build accounts a build set aside, for processes it left running, are given
-- back as that walk enters the build accounts' directory: each file that sets
-- an account aside is removed through the handle of the directory that holds
-- it, once the root, the store's directory and the state directory are each
-- held to the directory the check found, so that a file that sets an account
-- aside is not among what the handover changes and no path is followed to it.
-- The check before it gives them back in the same way, so that a file the
-- install removes neither counts among the nodes it hands over nor refuses
-- the install, and the dry run names each.  The check opens each file for the
-- removal, as the install does, and refuses a directory of that name, which
-- the removal does not remove, and a file that another process holds open
-- without sharing its deletion, which the removal would stop at once the
-- service is stopped.  Removing the files that end in @.quarantine@ in the
-- build accounts' directory gives them back without an install.  In the store's root and every node in it, the
-- user who runs the install is replaced by the service in the access list, and
-- in the owner too where the user owns the node, which then goes to
-- Administrators; so is every other administrator who can change the root, the
-- store's directory or the state directory, as the one who ran an uninstall
-- that kept the store can.  A node another account owns keeps its owner.  The
-- service is then the one account that writes the store, and a user who
-- cannot write it reads it and has paths added to it through the daemon.
-- What the store lacks of its root, its directory and its state directory,
-- each inside the one before, is made as that handover begins, before any
-- node is changed, by one call each that gives the directory its owner,
-- Administrators, and its list, so that no account but the service, SYSTEM
-- and Administrators can change it from its first moment, and a name that
-- something takes since the check fails the install with nothing of the store
-- changed.
-- The database is no part of that: the service makes it when it first
-- starts.  A failure after a directory is made keeps it, and says so.
--
-- Then the build accounts are made ("Nix.Daemon.BuildAccounts" says what each
-- is), and last of them the service's account is granted the two privileges
-- that start a process as another account, which the service needs to run
-- each build as one of them, and the one that creates a symbolic link, which
-- it needs to store a path that holds one; a failure after they are made
-- undoes them as far as it can, and says what it could not.  The store stays
-- handed over to the service where a later step fails, which a failure says,
-- and @nova-nix daemon uninstall --store@ hands it back.
--
-- Last, the service is registered under 'serviceName': a service with a
-- process of its own that starts at boot, and when a client opens the daemon's
-- pipe while the service is stopped, runs
-- @nova-nix daemon --store DIR@ as the virtual account, has its SID in its
-- token, and is started again when it fails.  Its token keeps
-- SeChangeNotifyPrivilege and the three privileges its account was granted,
-- and no other privilege.  Registering last means a failure before it leaves
-- no service, and a run again carries on from the nodes already handed over.
-- An install over a service already there updates it, so that moving or
-- upgrading nova-nix is one install and not an uninstall first, which would
-- hand the whole store back and forth, and it sets the build accounts'
-- passwords again; it refuses a service installed for another store, which
-- an uninstall hands back.
-- The Event Log source the service writes under is registered before it, with a
-- message file that gives each message as it is written, so that the
-- event viewer shows it with no note that the source has no description.
-- Before the service, the service that gives a build's container its devices
-- ("Nix.Builder.Devices") is registered under 'devicesServiceName': a service
-- with a process of its own that starts only when it is asked to, runs
-- @nova-nix daemon grant-devices@ as SYSTEM, has SeChangeNotifyPrivilege in
-- its token and no other privilege, and lets the service start it and read its
-- status and no more ('devicesAccessList').  The service comes after all of
-- these, since a client may start it once it is registered.  A failure of a
-- step deletes a devices service that the install made, and leaves the source,
-- which an uninstall removes.  A failure after a service was stopped says the
-- service is left stopped.  The services are not started.
--
-- == Uninstall
--
-- The store the service was installed for, read from its command line, or the
-- one named where the service is gone, is checked first, before anything
-- changes.  Where a group of the build accounts that an install made is still
-- there (a domain controller has none, and one removed by hand is gone), a
-- named store whose directory is not there or cannot be read is refused, and
-- so is a store that cannot be handed back, among the reasons an entry that
-- may name such a group and is anything but a plain allow entry, and a store
-- directory that is a link; where no such group is there, a store whose
-- directory is not there has nothing to hand back, and the uninstall goes
-- on.  Where the service is gone nothing records which store it served, so
-- the store named is taken as given, and naming another store that exists
-- hands that one back.  Then the service is stopped, waiting a bounded time
-- for it to stop.  The password file, and what an install that stopped
-- staged beside it, are removed first, so that none is in the store when it
-- is handed back; a password file or a staged file that cannot be removed
-- stops the uninstall before anything of the store changes, names the file,
-- and says to close whatever holds it, or to remove it, and to run the
-- uninstall again, or to start the service, which is left stopped.  A staged
-- link or directory holds no password, and one that cannot be removed is
-- left in the store, and said.  Then every right the policy holds for the
-- service's account is taken, the privileges its install granted among
-- them, whether or not the service is still there, since the account goes
-- with the service.  Then the store is handed back: in the store's root and
-- every node in it, the service is replaced by the user who runs the
-- uninstall in the access list, and in the owner too where the service owns
-- the node, and the entries of the build accounts' groups are taken off, so
-- that no node names a group the uninstall then deletes; a node another
-- account owns keeps its owner.  What a build left, which is what the build
-- accounts own and what is in the build directories, becomes that user's
-- alone.  The store goes to the user who runs
-- it, and not to whoever installed the service, because nothing records who
-- that was.  The build accounts are removed after that, each only where
-- nova-nix made it, and the groups last ("Nix.Daemon.BuildAccounts" says what
-- is removed and in what order).  Where no store is known no file is looked
-- for, which is said, and the groups stay, since the store may still name
-- them, which is said too, and a later run that names the store hands it back
-- and removes them.  Any other failure stops the uninstall.  Where the
-- hand back had begun, it says the store may have been handed back, in whole
-- or in part, so that the service is not started again, and to run the
-- uninstall again, which finishes it from any point.  Before that, where a
-- store is named, the service's account still holds its rights, and the
-- failure says the service is left stopped and starts with @Start-Service@.
-- Where no store is named the run takes those rights first, and the failure
-- says the service is left stopped and may not start until the command is run
-- again.  The system configuration folder and its @nix.conf@ are left as
-- they are: they hold the machine's settings, and a later install finds them
-- protected.  Then the service is deleted, the devices service is stopped and
-- deleted, and the entries it gave nova-nix's store capability on the access
-- lists of the devices are taken off, each only where there is one: a list
-- that holds none is left as it is.  Last, the Event Log source is removed.  A run of either command after one that stopped carries on from
-- where it stopped: a service already gone, a store already handed back,
-- build accounts already removed and a source already removed are not
-- failures.
module Nix.Daemon.ServiceInstall
  ( -- * The service's registration
    serviceAccount,
    serviceDisplayName,
    serviceDescription,
    serviceCommandLine,
    devicesDisplayName,
    devicesDescription,
    devicesAccount,
    devicesCommandLine,
    devicesAccessList,
    commandLineRefusal,
    checkServiceHelper,
    installedStore,
    sameDirectory,
    serviceEnvironmentVariable,

    -- * Command lines
    quoteArgument,
    splitCommandLine,

    -- * Installing
    Registration (..),
    Installation (..),
    installSpellingRefusal,
    InstallPlan,
    planInstall,
    carryOutInstall,
    describeInstall,
    installService,

    -- * Uninstalling
    Removal (..),
    UninstallPlan,
    planUninstall,
    carryOutUninstall,
    describeUninstall,
    uninstallService,

    -- * The service that is there
    actAsAdministrators,
    registeredCommand,
    ServiceState (..),
    serviceState,
    serviceInstalled,
    disableService,
    stopService,
    startService,
  )
where

import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Builder.Devices (deviceNtName, devicesServiceName)
import Nix.Builder.Settings (helperBeside)
import Nix.Daemon.BuildAccounts (AccountPool, ConfigPlaces, Described (..), Plan (..), PoolSizes, Uninstall (..), describeEntries, describeRemoval, describeStep, passwordFileName, stateDirectory)
import Nix.Daemon.Pipe (defaultPipeName)
import Nix.Daemon.Service (serviceName)
import Nix.Daemon.ServiceInstall.Internal (EventSource (..), InstallPlan (..), ServiceState (..), UninstallPlan (..))
import Nix.Host (Host (..))
import Nix.Store.Access (Given (..), GivenKind (..), HandoverPlan, Sid, checkServiceBinary, handoverLayout, madeDirectories, planGivenBack, planMaking, planNodes, planTakenFrom, sameDirectory, sidText, storeSpellingRefusal)
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory, takeFileName)
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket, onException, try)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (fromMaybe)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, withCWString)
import Foreign.C.Types (CInt, CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Nix.Builder.BuildDir (buildsDirName)
import Nix.Builder.BuildUser (userPoolDir)
import Nix.Builder.Devices (Device, DeviceFailure (..), allDevices, exitText, holdsCapabilityEntry, readDeviceAccess, revokeDevices)
import Nix.Builder.Quarantine (quarantineSuffix)
import Nix.Daemon.BuildAccounts (AccountsRemoval (..), HandBackStage (..), Made, StoreHandBack (handBackStore), UninstallStop (..), checkBuildAccounts, handBackDirection, handBackRemoved, madeAccounts, makeBuildAccounts, makeSystemConfig, planPrincipals, planRemoval, previewing, removeBuildAccounts, undoConfigMade, undoMade, uninstallStoreDirectory)
import Nix.Daemon.Service (stopWaitSeconds)
import Nix.ErrorText (ioFailureMessage)
import Nix.Store.Access (DirSecurity, GiveBack (..), Handed (..), HandoverDirection (..), HandoverLayout (..), ListingWay (..), changeContainerListing, checkHandoverAfterRemoving, checkHandoverGivingBack, containerListedAbove, containerListedInside, containerListingChanges, handStore, longStorePath, mountedVolumeAt, novaNixServiceSid)
import System.FilePath ((</>))
import System.Win32.Types (ErrCode, failWith, localFree)
#endif

-- ---------------------------------------------------------------------------
-- The service's registration
-- ---------------------------------------------------------------------------

-- | The account the service runs as: the virtual account Windows makes for
-- a service of its name, which needs no password and which no one can log
-- on as.
serviceAccount :: Text
serviceAccount = "NT SERVICE\\" <> serviceName

-- | The name the service is listed under.
serviceDisplayName :: Text
serviceDisplayName = "nova-nix daemon"

-- | What the service says it is.
serviceDescription :: Text
serviceDescription = "Keeps the nova-nix store and serves it to the users who cannot write it, over the named pipe " <> defaultPipeName <> "."

-- | The command line the service is registered with, given the path of
-- the nova-nix executable and of the store's directory: the executable,
-- always quoted, so that a path with a space in it is one and the
-- service's start is not the program a path's first word names, and the
-- daemon with the store named.  They are text in the form Windows takes a
-- path in, which a command line holds, so they are not decoded.
serviceCommandLine :: FilePath -> FilePath -> String
serviceCommandLine executable store =
  unwords (('"' : executable <> "\"") : map quoteArgument daemonArguments)
  where
    daemonArguments = ["daemon", "--store", store]

-- | The name the devices service is listed under.
devicesDisplayName :: Text
devicesDisplayName = "nova-nix devices"

-- | What the devices service says it is.
devicesDescription :: Text
devicesDescription = "Gives the builds of nova-nix the access to NUL and to the mount point manager that Windows 11 gives containers, when the nova-nix service asks."

-- | The account the devices service runs as: SYSTEM, whose entry on each
-- device's access list is what lets the service change it.
devicesAccount :: Text
devicesAccount = "LocalSystem"

-- | The command line the devices service is registered with, given the path
-- of the nova-nix executable: the executable, always quoted as
-- 'serviceCommandLine' quotes it, and the command that does what the service
-- is for.
devicesCommandLine :: FilePath -> String
devicesCommandLine executable = unwords (('"' : executable <> "\"") : ["daemon", "grant-devices"])

-- | The access list of the devices service, as an SDDL string, given the
-- SID of the nova-nix service: SYSTEM may read, start and stop it,
-- administrators may change it, every authenticated account may read its
-- configuration, status and access list, interrogate it and send it the
-- user-defined control (which it refuses, as it handles none), and the
-- nova-nix service may start it and read its status and nothing else.
devicesAccessList :: Sid -> Text
devicesAccessList service = "D:(A;;CCLCSWRPWPDTLOCRRC;;;SY)(A;;CCDCLCSWRPWPDTLOCRSDRCWDWO;;;BA)(A;;CCLCSWLOCRRC;;;AU)(A;;LCRP;;;" <> sidText service <> ")"

-- | Why a service cannot be registered for the executable and the store
-- given, or 'Nothing' where it can.  The Service Control Manager replaces
-- each @%NAME%@ in a service's command line with the value of that
-- environment variable, so a path with a percent sign in it could run
-- another program or serve another store.
commandLineRefusal :: FilePath -> FilePath -> Maybe Text
commandLineRefusal executable store
  | any ('%' `elem`) [executable, store] = Just "the service's command line is one Windows expands environment variable references in, and a path with a percent sign in it would be expanded; install nova-nix and the store where no path holds one"
  | otherwise = Nothing

-- | Why the sandbox helper beside the executable at the path, which is the
-- path 'checkServiceBinary' answered, cannot be run by the service, or
-- 'Right' where it can.  The service runs every builder through the helper
-- beside its own executable, with the privileges that start a build as a
-- build account, and refuses a helper it cannot trust as it refuses its
-- executable, so the helper is checked here the way the executable is: it
-- is there, and it and each directory on the way to it are ones only
-- SYSTEM, Administrators and TrustedInstaller own and change.  A
-- service registered beside a helper it would refuse would fail every
-- build that runs a program.  On POSIX there is no service, so only a
-- helper that is missing is refused.
checkServiceHelper :: FilePath -> IO (Either Text ())
checkServiceHelper executable = do
  let helper = helperBeside (takeDirectory executable)
  present <- doesFileExist helper
  if present
    then either (Left . T.pack) (const (Right ())) <$> checkServiceBinary helper
    else pure (Left (helperMissing executable helper))

-- | Why a helper that is not beside the executable is refused, given the
-- executable and where the helper is looked for.
helperMissing :: FilePath -> FilePath -> Text
helperMissing executable helper =
  "the sandbox helper " <> T.pack helper <> " does not exist, and the service runs every builder through the helper beside its own executable; install " <> T.pack (takeFileName helper) <> " beside " <> T.pack (takeFileName executable) <> ", where only administrators can change it, and run daemon install from there"

-- | The store a command line, as 'serviceCommandLine' writes it, serves:
-- the argument after @--store@ of a command line that runs the daemon.
-- 'Nothing' for any other command line.
installedStore :: String -> Maybe FilePath
installedStore command = case splitCommandLine command of
  _ : "daemon" : arguments -> storeOf arguments
  _ -> Nothing
  where
    storeOf arguments = case dropWhile (/= "--store") arguments of
      _ : store : _ -> Just store
      _ -> Nothing

-- | What the service is started with as the environment variable named, as
-- the registry holds it now, or 'Nothing' where neither place sets it: the
-- service's own @Environment@ value, which takes the place of the machine's,
-- or the machine's environment, in which a value that names variables is
-- expanded as this process knows them.  It is not what the environment of a
-- running service holds, which the Service Control Manager made when it
-- started it.  A system with no Windows services has no such service, so it
-- is 'Nothing' there.
serviceEnvironmentVariable :: Text -> IO (Maybe Text)

-- ---------------------------------------------------------------------------
-- Command lines
-- ---------------------------------------------------------------------------

-- | An argument as the C runtime's reading of a command line gives it
-- back: as it is where it holds no space, tab, line feed, vertical tab or
-- quote and is not empty, and otherwise in quotes, in which a quote is
-- written @\\"@, and the backslashes before it, or before the closing
-- quote, are doubled.
quoteArgument :: String -> String
quoteArgument argument
  | not (null argument) && not (any (`elem` needsQuotes) argument) = argument
  | otherwise = '"' : quoted argument
  where
    needsQuotes = " \t\n\v\"" :: String
    quoted rest = case span (== '\\') rest of
      (slashes, []) -> slashes <> slashes <> "\""
      (slashes, '"' : more) -> slashes <> slashes <> "\\\"" <> quoted more
      (slashes, char : more) -> slashes <> [char] <> quoted more

-- | Whether the characters read so far of an argument are in quotes.
data Quoting = Unquoted | Quoted
  deriving (Eq)

-- | The words of a command line as the C runtime reads them: the program's
-- name first, which is the text to the next quote where it starts with
-- one, with no escapes, and otherwise to the next blank, then each
-- argument, separated by blanks outside quotes.  In an argument a quote
-- starts or ends quotes, unless backslashes lead it: each pair of
-- backslashes before one is one backslash, and an odd one out makes the
-- quote a character of the argument.  Backslashes before anything else are
-- themselves, and a quote in quotes that another follows is one character
-- of the argument, as the C runtime reads it.
splitCommandLine :: String -> [String]
splitCommandLine line = case dropWhile isBlank line of
  [] -> []
  '"' : rest ->
    let (program, after) = break (== '"') rest
     in program : splitArguments (drop 1 after)
  rest ->
    let (program, after) = break isBlank rest
     in program : splitArguments after

-- | The arguments of the part of a command line after the program's name.
splitArguments :: String -> [String]
splitArguments line = case dropWhile isBlank line of
  [] -> []
  rest ->
    let (argument, after) = readArgument Unquoted rest
     in argument : splitArguments after

-- | The characters of the argument a command line starts with, in or out
-- of quotes as the first argument says, and what follows it.
readArgument :: Quoting -> String -> (String, String)
readArgument quoting input = case input of
  [] -> ([], [])
  char : rest
    | quoting == Unquoted && isBlank char -> ([], input)
    | char == '\\' ->
        let (slashes, after) = span (== '\\') input
            halved = replicate (length slashes `div` 2) '\\'
         in case after of
              '"' : more
                | even (length slashes) -> prepend halved (readArgument (toggled quoting) more)
                | otherwise -> prepend (halved <> "\"") (readArgument quoting more)
              _ -> prepend slashes (readArgument quoting after)
    | char == '"' -> case rest of
        '"' : more | quoting == Quoted -> prepend "\"" (readArgument quoting more)
        _ -> readArgument (toggled quoting) rest
    | otherwise -> prepend [char] (readArgument quoting rest)
  where
    prepend front (argument, after) = (front <> argument, after)
    toggled Unquoted = Quoted
    toggled Quoted = Unquoted

-- | A space or a tab, which separate the words of a command line.
isBlank :: Char -> Bool
isBlank char = char == ' ' || char == '\t'

-- ---------------------------------------------------------------------------
-- Installing
-- ---------------------------------------------------------------------------

-- | What an install did to the service.
data Registration
  = -- | It made the service.
    Registered
  | -- | It found the service and changed it to what an install registers.
    Updated
  deriving (Eq, Show)

-- | What an install did.
data Installation = Installation
  { -- | What it did to the service.
    insRegistration :: !Registration,
    -- | What it did to the devices service.
    insDevices :: !Registration,
    -- | The directory of the store the service is registered for, with each
    -- directory of its path that exists spelled as its volume spells it.
    insStore :: !FilePath,
    -- | How many nodes of the store it handed to the service: none for a
    -- store the service already keeps.
    insNodes :: !Int,
    -- | The directories of the store it made, outermost first: none for a
    -- store that was there.
    insMade :: ![FilePath],
    -- | How many build accounts of each pool it made, or set the password
    -- of.
    insAccounts :: !(Map AccountPool Int),
    -- | The principals the filters it added to the network rule name, as the
    -- socket driver's access list allows them: none where it added none.
    insPrincipals :: ![Sid]
  }
  deriving (Eq, Show)

-- | Why an install refuses the spelling of the store's path before it reads
-- it as a path, given the host it runs on, or 'Nothing': a host with no
-- Windows services refuses every store, saying so, so that a path of
-- another system is not answered as a misspelt drive; on Windows the path
-- must be one 'storeSpellingRefusal' takes.
installSpellingRefusal :: Host -> FilePath -> Maybe Text
installSpellingRefusal host path = case host of
  PosixHost -> Just notWindows
  WindowsHost -> T.pack <$> storeSpellingRefusal path

-- | Why a system with no Windows services refuses.
notWindows :: Text
notWindows = "the daemon runs as a service on Windows only"

-- | The directories of the store at the path that an install with the
-- handover given makes, outermost first.
madeByInstall :: FilePath -> HandoverPlan -> [FilePath]
madeByInstall store found = [directory | layout <- maybeToList (handoverLayout store), (directory, _) <- madeDirectories layout (stateDirectory store) (planMaking found)]

-- | Make the checks of an install, given what 'installService' is given, and
-- change nothing: the machine, the store and @%ProgramData%\\nix@ are as they
-- were.  The reasons for a refusal are those of 'installService'.  The
-- executable is the one the plan is made for, and is checked where it is, with
-- the sandbox helper beside it.
planInstall :: FilePath -> FilePath -> PoolSizes -> Maybe ConfigPlaces -> IO (Either Text InstallPlan)

-- | Make the changes of an install, which 'planInstall' found it may make,
-- and say what it did, or why it could not.  A failure is as 'installService'
-- says.
carryOutInstall :: InstallPlan -> IO (Either Text Installation)

-- | What an install would change, each change as a message, in the order the
-- install makes them: the system configuration, the stop of a service that is
-- there, the directories of the store it makes, the files that set a build
-- account aside, which it removes as it hands over the entries, the entries
-- it hands over, each other administrator the store is taken over from, the
-- right to list each directory on the way to the store
-- that the containers builds run in do not have yet, the build accounts, and
-- the registration of the devices service, of the service and of its Event
-- Log source.  A handover that rewrites no node is no change.
describeInstall :: InstallPlan -> [Text]
describeInstall plan =
  map describeStep (planConfig accounts)
    <> [stoppingService | ipState plan == ServiceRunning]
    <> map (("making the directory " <>) . T.pack) made
    <> map removing (planGivenBack found)
    <> [handingLine | nodes > 0]
    <> map takingFrom (planTakenFrom found)
    <> map listing (ipListing plan)
    <> map describeStep (planSteps accounts)
    <> [devicesRegistration, "registering the Event Log source " <> serviceName, registration]
  where
    accounts = ipAccounts plan
    found = ipHandover plan
    nodes = planNodes found
    made = madeByInstall (ipStore plan) found
    removing (Given file kind) = "removing the " <> givenWord kind <> " " <> T.pack file <> ", which sets a build account aside"
    handingLine = "handing " <> describeEntries nodes <> " of the store " <> T.pack (ipStore plan) <> " to the service"
    takingFrom administrator = "taking the store " <> T.pack (ipStore plan) <> " over from " <> sidText administrator <> ", an administrator who can change it"
    listing directory = "giving the containers builds run in the right to list " <> T.pack directory
    registration = verb <> " the service " <> serviceName <> " to run " <> T.pack (serviceCommandLine (ipExecutable plan) (ipStore plan)) <> " as " <> serviceAccount
    verb = maybe "registering" (const "updating") (ipRegistered plan)
    devicesRegistration = maybe "registering" (const "updating") (ipDevices plan) <> " the service " <> devicesServiceName <> " to run " <> T.pack (devicesCommandLine (ipExecutable plan)) <> " as " <> devicesAccount

-- | What an entry that a give-back removes is called in a message.
givenWord :: GivenKind -> Text
givenWord GivenFile = "file"
givenWord GivenLink = "link"

-- | The stop of the service as a message, which a plan lists for a service
-- that is running: the stop of one that is stopped changes nothing.
stoppingService :: Text
stoppingService = "stopping the service " <> serviceName

-- | Install the service, given the path of the nova-nix executable it runs,
-- the directory of the store it serves, the count of build accounts asked for
-- in each pool and where the system configuration is where the machine has one
-- (the module header says what that does), or why it was refused.  The store's
-- path is spelled as its volume spells it once the process is known to be
-- elevated, since the names of the directories of a path that is closed to
-- other accounts are for an administrator to read, and the service is
-- registered for that spelling ('insStore').  The reasons for a refusal are a
-- system with no Windows services, a process that is not elevated, an account
-- the install is not made for, an executable, or the sandbox helper beside
-- it, that is missing or that an account other than administrators could
-- change, a service installed for another store, a store that cannot be
-- handed to the service or made, a directory above its root that does not
-- exist or a drive's root another account can replace an entry of among the
-- reasons, a group, an account or a directory that the build accounts cannot
-- be made beside, or a system configuration that cannot be made the
-- machine's.  A
-- failure of a call to Windows before the system configuration is made is
-- thrown as the error it is.  One after it is a refusal that says what could
-- not be undone, that the store stays handed over to the service where the
-- failure came after the store was handed over, and that the service is left
-- stopped where the install stopped it.
installService :: FilePath -> FilePath -> PoolSizes -> Maybe ConfigPlaces -> IO (Either Text Installation)
installService executable given accounts configPlaces = planInstall executable given accounts configPlaces >>= either (pure . Left) carryOutInstall

-- | What an uninstall did.
data Removal
  = -- | There was no service.  It handed back this many nodes of the store
    -- it was given, none where it was given none, and removed this many
    -- build accounts, and it says what it left.
    NotInstalled !Int !Int ![Text]
  | -- | It deleted the service, after handing back this many nodes of the
    -- store it served: none for one already handed back, or one the
    -- service's command line does not name; and removing this many build
    -- accounts, and it says what it left.
    Removed !Int !Int ![Text]
  deriving (Eq, Show)

-- | Make the checks of an uninstall, given what 'uninstallService' is given,
-- and change nothing: the machine, the store and @%ProgramData%\\nix@ are as
-- they were, and the service keeps running.  The reasons for a refusal are
-- those of 'uninstallService', but for a password file, or the file staged
-- beside it, that another process holds open without sharing its deletion,
-- which the uninstall finds when it removes the file, after it stopped the
-- service.
planUninstall :: Maybe FilePath -> IO (Either Text UninstallPlan)

-- | Make the changes of an uninstall, which 'planUninstall' found it may make,
-- and say what it did, or why it stopped.  A failure is as 'uninstallService'
-- says.
carryOutUninstall :: UninstallPlan -> IO (Either Text Removal)

-- | What an uninstall would change, each change as a message, in the order the
-- uninstall makes them: the stop of a service that is running, the build
-- accounts and the store, the right to list the directories above the
-- store's root that the install gave the containers builds run in, the
-- deletion of the service and of the devices service where each is there,
-- the entries each device's access list holds for nova-nix's store
-- capability, and the removal of the Event Log source where it is there; and
-- what it would say it left, each as the message the uninstall gives, which
-- are no change.
describeUninstall :: UninstallPlan -> Described
describeUninstall plan = Described changes (describedNotes removing <> unnamedStoreNotes (upTarget plan) (upRemoval plan))
  where
    registered = isJust (upRegistered plan)
    removing = describeRemoval planNodes (upRemoval plan)
    changes =
      [stoppingService | upState plan == ServiceRunning]
        <> describedChanges removing
        <> map takingListingOff (upListed plan)
        <> ["deleting the service " <> serviceName | registered]
        <> ["deleting the service " <> devicesServiceName | isJust (upDevices plan)]
        <> map takingOff (upDeviceEntries plan)
        <> ["removing the Event Log source " <> serviceName | upSource plan == SourceRegistered]
    takingOff device = "taking the entry for nova-nix's store capability off the access list of " <> deviceNtName device
    takingListingOff directory = "taking the right to list " <> T.pack directory <> " off the containers builds run in"

-- | What an uninstall says it leaves where it names no store: the right to
-- list the directories on the way to that store, which the install gave the
-- containers builds run in, whatever there is to remove, since a run after
-- one that stopped past the deletion of the service, or after the service
-- was deleted by hand, has nothing that names the store; and, where it has
-- accounts to remove, the file of their passwords, which is in the state
-- directory of the store it does not know.
unnamedStoreNotes :: Maybe FilePath -> Uninstall preview -> [Text]
unnamedStoreNotes target removal = [passwordFileLeft | unnamed, not (null (uninstallPools removal))] <> [listingLeft | unnamed]
  where
    unnamed = isNothing target

-- | What an uninstall says where no store is named and none could be read
-- from a service: the file of the build accounts' passwords is in the
-- state directory of a store it does not know, and is left there.
passwordFileLeft :: Text
passwordFileLeft = "no store is named, so the file of the build accounts' passwords, " <> T.pack passwordFileName <> " in the store's state directory, is left in place if there is one; nova-nix daemon uninstall --store DIR removes it"

-- | What an uninstall says where no store is named and none could be read
-- from a service: the right the install gave the containers builds run in to
-- list the drive's root and the directories above the store's root is left on
-- them.
listingLeft :: Text
listingLeft = "no store is named, so the right the install gave the containers builds run in to list the drive's root and the directories above the store's root is left in place if there is one; nova-nix daemon uninstall --store DIR takes it off"

-- | Remove the service and the build accounts (the module header says what
-- that does), handing back the store given (spelled as its volume spells it,
-- after the check that the process is elevated), or where none is the one the
-- service is installed for, or say why it did not: a system with no
-- Windows services, a process that is not elevated, an account the removal
-- is not made for, a store other than the one the service is installed
-- for, a store whose directory is not there or cannot be read where a group
-- of the build accounts is nova-nix's, a service that did not stop in time,
-- a store that cannot be handed back, a password file or a staged file that
-- could not be removed, which says the service is left stopped and to close what holds the
-- file, or a build account that could not be removed, which says the store
-- may have been handed back and to run the uninstall again, or where no store
-- is named that the service is left stopped.  A group of the build accounts
-- that is kept because no store is named to take its entries off, and a password file that was not
-- looked for for want of a store, do not stop it: what it left is in the
-- result.  A failure of a call to Windows is thrown as the error it is.
uninstallService :: Maybe FilePath -> IO (Either Text Removal)
uninstallService given = planUninstall given >>= either (pure . Left) carryOutUninstall

-- ---------------------------------------------------------------------------
-- The service that is there
-- ---------------------------------------------------------------------------

-- | Have this process act for the machine's administrators, or say why it may
-- not: it runs on a system with no Windows services, or is not elevated.  What
-- it makes from then on belongs to the group Administrators where it names no
-- other owner, as the service asks of its program and of each folder on the
-- way to it (@checkServiceBinary@ of "Nix.Store.Access").  A failure of a call
-- to Windows is thrown as the error it is.
actAsAdministrators :: IO (Either Text ())

-- | The command line the service is registered with ('serviceCommandLine'), or
-- 'Nothing' where there is no service.
registeredCommand :: IO (Maybe String)

-- | Whether the service is running, which changes nothing: one that is not
-- registered is not.
serviceState :: IO ServiceState

-- | Whether the service is installed, which any user's command may ask.
serviceInstalled :: IO Bool

-- | Disable the service, so that Windows does not start it, whatever it planned
-- and whoever asks, and answer what gives it back the start type it had.  One
-- that is not registered is no failure.  A failure of a call to Windows is
-- thrown as the error it is, in giving it back too.
disableService :: IO (IO ())

-- | Stop the service, which ends the builds it runs, and wait for it as long as
-- an install does.  The answer is whether it was running.  One that is stopped,
-- or not registered, is no failure.  A failure of a call to Windows is thrown as
-- the error it is.
stopService :: IO (Either Text ServiceState)

-- | Start the service and wait until it says that it runs, which it does once
-- it listens for clients, or say why it does not.  One that runs is left as it
-- is, and one that is stopping is started once it has stopped.  A failure of a
-- call to Windows is thrown as the error it is.
startService :: IO (Either Text ())

#if defined(mingw32_HOST_OS)

planInstall executable given accounts configPlaces = runExceptT $ do
  requireElevated
  store <- spelledByVolume given
  verdict <- liftIO (checkServiceBinary executable)
  path <- either (throwError . T.pack) pure verdict
  forM_ (commandLineRefusal path store) throwError
  ExceptT (checkServiceHelper path)
  existing <- liftIO (commandOf serviceName)
  forM_ (existing >>= installedStore) $ \other ->
    unless (sameDirectory other store) (throwError (installedElsewhere other))
  state <- liftIO serviceState
  found <- handover (checkHandoverGivingBack (setAsideFiles store) (stateDirectory store))
  listed <- liftIO (installListed store)
  changed <- listingChanges GivingListing listed
  let listing = filter (\directory -> directory `elem` changed || directory `elem` madeByInstall store found) listed
  accountPlan <- ExceptT (checkBuildAccounts accounts store (planMaking found) configPlaces)
  devices <- liftIO (commandOf devicesServiceName)
  pure (InstallPlan path store existing state found listing accountPlan devices)

-- | The directories an install of the store given gives the containers builds
-- run in the right to list, outermost first: each one on the way from the
-- volume's root to the store's root, the root where it is not the store's
-- directory, by the root of the volume mounted there where one is, since that
-- is what listing the folder lists, the state directory and the directory
-- that holds the build directories, which a build makes where it is not
-- there and which has the right then.  The store's directory has it in the
-- list the install gives it with the build accounts' groups.
installListed :: FilePath -> IO [FilePath]
installListed store = maybe (pure []) listedOf (handoverLayout store)
  where
    listedOf layout = do
      volume <- mountedVolumeAt (hlRoot layout)
      pure (containerListedAbove layout <> containerListedInside layout {hlRoot = fromMaybe (hlRoot layout) volume} state <> [state </> buildsDirName])
    state = stateDirectory store

-- | The directories an uninstall of the store given takes that right off
-- itself: those above the store's root, which the hand back of the store
-- does not reach.  What is in the root goes with the hand back.
uninstallListed :: FilePath -> [FilePath]
uninstallListed = maybe [] containerListedAbove . handoverLayout

-- | The entries an install gives back as it hands the store over: the files
-- that set a build account aside, in the build accounts' directory of the
-- store's state directory.
setAsideFiles :: FilePath -> GiveBack
setAsideFiles store = GiveBack (userPoolDir (stateDirectory store)) quarantineSuffix

carryOutInstall (InstallPlan path store existing _ found listing accountPlan _) = runExceptT $ do
  configMade <- ExceptT (makeSystemConfig accountPlan)
  undoingConfig configMade $ liftIO disableService >>= \giveBack -> givingBack giveBack $ do
    when (isJust existing) (void (ExceptT stopService))
    leavingStopped (stopOf existing) $ do
      handed <- handing (handStore found ToService (stateDirectory store))
      keepingHandover store (handedMade handed) $ do
        changingListing GivingListing listing
        made <- ExceptT (makeBuildAccounts accountPlan)
        (registration, devices) <- ExceptT (registerAndSource made (devicesCommandLine path) (serviceCommandLine path store))
        pure (Installation registration devices store (handedNodes handed) (handedMade handed) (madeAccounts made) (planPrincipals accountPlan))

planUninstall given = runExceptT $ do
  requireElevated
  named <- traverse spelledByVolume given
  existing <- liftIO (commandOf serviceName)
  let registered = existing >>= installedStore
  target <- case (named, registered) of
    (Just wanted, Just other)
      | not (sameDirectory wanted other) -> throwError (uninstallElsewhere wanted other)
    (Just wanted, _) -> pure (Just wanted)
    (Nothing, _) -> pure registered
  removals <- ExceptT (planRemoval target)
  previewed <- previewing previewHandBack removals
  state <- liftIO serviceState
  source <- liftIO eventSourceRegistration
  devices <- liftIO (commandOf devicesServiceName)
  entries <- liftIO (holdingEntries <$> traverse (\device -> fmap ((,) device) <$> readDeviceAccess device) allDevices)
  listed <- listingChanges TakingListingOff (maybe [] uninstallListed target)
  pure (UninstallPlan existing state target source previewed listed devices entries)

-- | The devices whose access lists are read and hold an entry for nova-nix's
-- store capability.  A list that could not be read is no reason to refuse
-- the uninstall: the run takes the entries off every device it can, and
-- says what it could not ('takeDevicesAccessOff').
holdingEntries :: [Either Text (Device, DirSecurity)] -> [Device]
holdingEntries lists = [device | Right (device, security) <- lists, holdsCapabilityEntry security]

carryOutUninstall (UninstallPlan existing _ target _ previewed listed devices _) = runExceptT $ do
  giveBack <- liftIO disableService
  when (isJust existing) (void (givingBack giveBack (ExceptT stopService)))
  AccountsRemoval accounts nodes passedOver <- leavingUninstalled giveBack (uninstallStoreDirectory previewed) (stopOf existing) (removeBuildAccounts previewed)
  -- The right to list the way to the store comes off while the service is
  -- still registered, since its command line is what names the store: an
  -- uninstall that stops after the service is deleted finds no store to take
  -- the right off, and a run again leaves it.
  withExceptT (<> uninstallAdvice target (stopOf existing) (Just HandBackBegun)) (changingListing TakingListingOff listed)
  when (isJust existing) (liftIO (deleteServiceNamed serviceName))
  when (isJust devices) (ExceptT (stopServiceNamed devicesServiceName) >> liftIO (deleteServiceNamed devicesServiceName))
  devicesLeft <- liftIO takeDevicesAccessOff
  liftIO removeEventSource
  let left = passedOver <> devicesLeft <> unnamedStoreNotes target previewed
  pure (if isJust existing then Removed nodes accounts left else NotInstalled nodes accounts left)

-- | The preview of the hand back an uninstall makes of its store: every node
-- of the store read, but for the files the uninstall removes first, which the
-- hand back does not meet, and the entries of the groups the hand back takes
-- off, checked to be ones a hand back can carry.  Nothing is written.
previewHandBack :: StoreHandBack () -> ExceptT Text IO HandoverPlan
previewHandBack store = handover (checkHandoverAfterRemoving (handBackDirection store) (handBackRemoved store) (stateDirectory (handBackStore store)))

-- | The directories the way given would change the list of, as a check of an
-- install or an uninstall, a refusal as the text of one.
listingChanges :: ListingWay -> [FilePath] -> ExceptT Text IO [FilePath]
listingChanges way = withExceptT T.pack . ExceptT . containerListingChanges way

-- | The change of the lists of the directories given, as a step of an
-- install or an uninstall, a refusal as the text of one.
changingListing :: ListingWay -> [FilePath] -> ExceptT Text IO ()
changingListing way = withExceptT T.pack . ExceptT . changeContainerListing way

-- | The rest of an install, which follows the making of the system
-- configuration folder: a failure of it, a refusal or an error thrown,
-- removes the folder the install made, or puts back the owner and access list
-- the folder had, and says what could not be put back.
undoingConfig :: Made -> ExceptT Text IO a -> ExceptT Text IO a
undoingConfig configMade rest = ExceptT $ do
  outcome <- settled rest
  case outcome of
    Left cause -> Left <$> undoConfigMade configMade cause
    Right done -> pure (Right done)

-- | A store's directory with each directory of its path that exists spelled
-- as its volume spells it ('longStorePath'), as a step of an install or an
-- uninstall.
spelledByVolume :: FilePath -> ExceptT Text IO FilePath
spelledByVolume = withExceptT T.pack . ExceptT . longStorePath

-- | A check of a handover as a step of an install or an uninstall, its
-- refusal as the text of one.
handover :: IO (Either String HandoverPlan) -> ExceptT Text IO HandoverPlan
handover = withExceptT T.pack . ExceptT

-- | A handover that writes, as a step of an install or an uninstall, its
-- refusal as the text of one.
handing :: IO (Either String Handed) -> ExceptT Text IO Handed
handing = withExceptT T.pack . ExceptT

-- | The result of the steps given, an error they throw being the refusal that
-- says it.
settled :: ExceptT Text IO a -> IO (Either Text a)
settled rest = either (Left . ioFailureMessage) id <$> tryIO (runExceptT rest)

-- | The rest of an install, which follows the handing of the store to the
-- service, given the directories that handing made: the store stays handed
-- over, and what was made stays, where it fails, which a failure says, as no
-- step of the install hands it back or removes it.
keepingHandover :: FilePath -> [FilePath] -> ExceptT Text IO a -> ExceptT Text IO a
keepingHandover store made rest = withExceptT (<> storeStaysHanded store made) (ExceptT (settled rest))

-- | What a failure of an install after it handed the store at the path to the
-- service adds, given the directories it made: the store is the service's
-- still, those directories stay, and how to hand the store back.
storeStaysHanded :: FilePath -> [FilePath] -> Text
storeStaysHanded store made = "; the store was handed to the service, and stays handed over" <> madeStay <> "; nova-nix daemon uninstall --store \"" <> T.pack store <> "\" hands it back"
  where
    madeStay
      | null made = ""
      | otherwise = " with " <> T.intercalate ", " (map T.pack made) <> ", which the install made and keeps"

-- | Whether a command stopped the service before the steps that follow.
data ServiceStop
  = -- | It did, for a service is registered: a failure of a step after it
    -- leaves the service stopped.
    ServiceStopped
  | -- | There is no service, so nothing is stopped.
    NoServiceToStop

-- | Whether the command stopped the service, given the command line it is
-- registered with, where it is.
stopOf :: Maybe String -> ServiceStop
stopOf (Just _) = ServiceStopped
stopOf Nothing = NoServiceToStop

-- | Steps that follow the disabling of the service, given what gives it back
-- its start type: a failure of them, a refusal, an error thrown or an
-- interrupt, does so.
givingBack :: IO () -> ExceptT Text IO a -> ExceptT Text IO a
givingBack giveBack rest = ExceptT ((settled rest `onException` tryIO giveBack) >>= either (fmap Left . afterGivingBack giveBack) (pure . Right))

-- | Give the service back its start type after this failure, and answer the
-- failure, which also says so where that fails.
afterGivingBack :: IO () -> Text -> IO Text
afterGivingBack giveBack cause = either (\problem -> cause <> "; the service " <> serviceName <> " may be disabled: " <> ioFailureMessage problem) (const cause) <$> tryIO giveBack

-- | The rest of an install, which follows the stop of the service where it
-- stopped one: a failure of it, a refusal or an error thrown, says the
-- service is left stopped.
leavingStopped :: ServiceStop -> ExceptT Text IO a -> ExceptT Text IO a
leavingStopped ServiceStopped rest = withExceptT (<> serviceLeftStopped) (ExceptT (settled rest))
leavingStopped NoServiceToStop rest = rest

-- | The rest of an uninstall, which follows the stop of the service where it
-- stopped one, given the store it hands back where it names one, and its
-- result.  A failure of it, a refusal or an error thrown, says the service is
-- left stopped where the run stopped before the hand back began
-- ('HandBackNotBegun'), so that the store is as the service had it and the
-- service's rights are still held, and so the service starts; where no store
-- is named it says the service is left stopped and may not start, since the
-- rights are the first thing the run takes.  Where a store is named and the
-- hand back had begun, or an error was thrown and nothing shows how far the
-- run went, the store may be the user's by now, in whole or in part, and the
-- failure says so and to run the uninstall again, and does not say to start
-- the service, which the store is no longer the service's to serve.
-- The action gives the service back its start type, which a failure does only
-- where the hand back had not begun.
leavingUninstalled :: IO () -> Maybe FilePath -> ServiceStop -> IO (Either UninstallStop a) -> ExceptT Text IO a
leavingUninstalled giveBack store stop run = ExceptT (tryIO run >>= advised)
  where
    advised outcome = case outcome of
      Right (Right done) -> pure (Right done)
      Right (Left (UninstallStop stage cause)) -> Left <$> settling stage (cause <> uninstallAdvice store stop (Just stage))
      Left problem -> pure (Left (ioFailureMessage problem <> uninstallAdvice store stop Nothing))
    settling stage = case stage of
      HandBackNotBegun -> afterGivingBack giveBack
      HandBackBegun -> pure

-- | What a failure of an uninstall adds, given the store it hands back where
-- it names one, whether it stopped the service, and how far it had gone with
-- the store, where that is known.
uninstallAdvice :: Maybe FilePath -> ServiceStop -> Maybe HandBackStage -> Text
uninstallAdvice (Just store) stop Nothing = storeMayBeHandedBack store stop
uninstallAdvice (Just store) stop (Just HandBackBegun) = storeMayBeHandedBack store stop
uninstallAdvice (Just _) ServiceStopped (Just HandBackNotBegun) = serviceLeftToStart
uninstallAdvice Nothing ServiceStopped _ = serviceLeftStopped
uninstallAdvice _ NoServiceToStop _ = ""

-- | What a failure of an uninstall after it began to hand back the store at
-- the path adds: the store may be the user's, which the uninstall run again
-- finishes, and the service is left stopped and disabled where the uninstall
-- stopped it.
storeMayBeHandedBack :: FilePath -> ServiceStop -> Text
storeMayBeHandedBack store stop = "; the store may have been handed back, in whole or in part" <> stopped <> "; run nova-nix daemon uninstall --store \"" <> T.pack store <> "\" again to finish"
  where
    stopped = case stop of
      ServiceStopped -> ", so the service " <> serviceName <> " is left stopped and disabled"
      NoServiceToStop -> ""

-- | An I\/O action, with the I\/O error it throws as a value.
tryIO :: IO a -> IO (Either IOException a)
tryIO = try

-- | What a failure of an uninstall that stopped the service before it took
-- anything from the service's account adds: the service is not running, and
-- starts by being started, unless an earlier run left it disabled.
serviceLeftToStart :: Text
serviceLeftToStart = "; the service " <> serviceName <> " is left stopped, and starts with: Start-Service " <> serviceName <> ", unless it is disabled"

-- | What a failure of an install or an uninstall after it stopped the
-- service adds: the service is not running, and does not start by being
-- started.  A registration that names the privileges the service starts
-- builds with, kept where the failure took the grant of them back, is one
-- Windows refuses to start the service for (error 1297), so the way back is
-- another run of the command: an install restores the service and an
-- uninstall removes it.
serviceLeftStopped :: Text
serviceLeftStopped = "; the service " <> serviceName <> " is left stopped, and may not start until the command is run again: nova-nix daemon install restores it, and nova-nix daemon uninstall removes it"

-- | Register the devices service, the service's Event Log source and then the
-- service, which a client may start from then on.  A failure undoes the devices
-- service and the build accounts made, and says what a registration that
-- changed a service that was there did not put back.
registerAndSource :: Made -> String -> String -> IO (Either Text (Registration, Registration))
registerAndSource made devicesCommand command = do
  devices <- tryIO (registerDevices devicesCommand)
  case devices of
    Left problem -> abandon problem []
    Right devicesRegistration -> do
      registered <- tryIO (addEventSource *> registerService command)
      case registered of
        Left problem -> undoRegistration devicesServiceName devicesRegistration >>= abandon problem
        Right registration -> pure (Right (registration, devicesRegistration))
  where
    abandon :: IOException -> [Text] -> IO (Either Text a)
    abandon problem leftovers = Left <$> undoMade made (ioFailureMessage problem) leftovers

-- | Undo the registration of the service of the name given where a later
-- step failed, and say what could not be undone.  A service made by this
-- install is deleted; one that existed is changed, and what it was is not
-- kept.
undoRegistration :: Text -> Registration -> IO [Text]
undoRegistration serviceNamed Registered = do
  deleted <- tryIO (deleteServiceNamed serviceNamed)
  pure (either (\problem -> ["deleting the service " <> serviceNamed <> ": " <> ioFailureMessage problem]) (const []) deleted)
undoRegistration serviceNamed Updated = pure ["the service " <> serviceNamed <> " was changed, and the registration it had is not kept"]

-- | Fail unless the process is elevated.
requireElevated :: ExceptT Text IO ()
requireElevated = do
  elevated <- liftIO isElevated
  unless elevated (throwError notElevated)

-- | Why a process that is not elevated is refused.
notElevated :: Text
notElevated = "this changes the system's services and needs an elevated session: run it from a terminal started as an administrator"

-- | Why an install is refused where the service is installed for another
-- store, given that store.
installedElsewhere :: FilePath -> Text
installedElsewhere other =
  "the service " <> serviceName <> " is installed for the store " <> T.pack other <> ", not this one; run nova-nix daemon uninstall first, which hands that store back"

-- | Why an uninstall of the store given is refused where the service is
-- installed for another, given that store.
uninstallElsewhere :: FilePath -> FilePath -> Text
uninstallElsewhere wanted other =
  "the service " <> serviceName <> " is installed for the store " <> T.pack other <> ", not " <> T.pack wanted <> "; run nova-nix daemon uninstall without --store to hand that store back"

-- ---------------------------------------------------------------------------
-- The calls to Windows
-- ---------------------------------------------------------------------------

-- | Milliseconds in a second, which the wait is given in.
millisecondsPerSecond :: Int
millisecondsPerSecond = 1000

-- | The start type of a service that nothing starts, @SERVICE_DISABLED@
-- (winnt.h).
startDisabled :: CULong
startDisabled = 4

-- | The Win32 errors the calls answer that are no failure of an install
-- or an uninstall, or are one a message is made for: @ERROR_SERVICE_DOES_NOT_EXIST@,
-- @ERROR_SERVICE_NOT_ACTIVE@ and @ERROR_TIMEOUT@ (winerror.h).
errorServiceDoesNotExist, errorServiceNotActive, errorTimeout :: ErrCode
errorServiceDoesNotExist = 1060
errorServiceNotActive = 1062
errorTimeout = 1460

-- | Throw the failure of a call that answered the error code, naming the
-- call it says failed.
failure :: Ptr CString -> ErrCode -> IO a
failure failedOut code = do
  call <- maybePeek peekCString =<< peek failedOut
  failWith (fromMaybe "nn_service_admin" call) code

-- | Run a call that answers an error code and names the call that failed,
-- throwing its failure.
checked :: (Ptr CString -> IO ErrCode) -> IO ()
checked call = alloca $ \failedOut -> do
  code <- call failedOut
  when (code /= 0) (failure failedOut code)

-- | Run an action given a service's name, as Windows takes one.
withNamed :: Text -> (CWString -> IO a) -> IO a
withNamed serviceNamed = withCWString (T.unpack serviceNamed)

-- | Run an action given the service's name, as Windows takes one.
withServiceName :: (CWString -> IO a) -> IO a
withServiceName = withNamed serviceName

-- | Whether this process is elevated.
isElevated :: IO Bool
isElevated = alloca $ \elevatedOut -> do
  checked (c_elevated elevatedOut)
  (/= 0) <$> peek elevatedOut

serviceEnvironmentVariable variable =
  withServiceName $ \name -> withCWString (T.unpack variable) $ \cVariable -> alloca $ \valueOut -> alloca $ \failedOut -> do
    code <- c_variable name cVariable valueOut failedOut
    when (code /= 0) (failure failedOut code)
    value <- peek valueOut
    if value == nullPtr
      then pure Nothing
      else Just . T.pack <$> bracket (pure value) (void . localFree) peekCWString

-- | The command line the service of the name given is registered with, or
-- 'Nothing' where there is no such service.
commandOf :: Text -> IO (Maybe String)
commandOf serviceNamed =
  withNamed serviceNamed $ \name -> alloca $ \commandOut -> alloca $ \failedOut -> do
    code <- c_command name commandOut failedOut
    case code of
      0 -> Just <$> bracket (peek commandOut) (void . localFree) peekCWString
      _
        | code == errorServiceDoesNotExist -> pure Nothing
        | otherwise -> failure failedOut code

-- | Register the service for the command line, or change one registered.
registerService :: String -> IO Registration
registerService command =
  withServiceName $ \name ->
    withCWString (T.unpack serviceDisplayName) $ \display ->
      withCWString (T.unpack serviceDescription) $ \description ->
        withCWString command $ \cCommand ->
          withCWString (T.unpack serviceAccount) $ \account ->
            withCWString (T.unpack defaultPipeName) $ \pipe ->
              alloca $ \createdOut -> do
                checked (c_install name display description cCommand account pipe createdOut)
                created <- peek createdOut
                pure (if created /= 0 then Registered else Updated)

-- | Stop the service of the name given, waiting at most 'stopWaitSeconds', and
-- answer whether it was running: it is stopped, or there is none, when this
-- answers a success.
stopServiceNamed :: Text -> IO (Either Text ServiceState)
stopServiceNamed serviceNamed =
  withNamed serviceNamed $ \name -> alloca $ \ranOut -> alloca $ \failedOut -> do
    code <- c_stop name (fromIntegral (stopWaitSeconds * millisecondsPerSecond)) ranOut failedOut
    case code of
      0 -> (\ran -> Right (if ran /= 0 then ServiceRunning else ServiceNotRunning)) <$> peek ranOut
      _
        | code == errorServiceDoesNotExist -> pure (Right ServiceNotRunning)
        | code == errorTimeout -> pure (Left (stoppingTimedOut serviceNamed stopWaitSeconds))
        | otherwise -> failure failedOut code

-- | Why an install or an uninstall stopped when the service of the name given
-- did not stop in time, given how many seconds it waited.
stoppingTimedOut :: Text -> Int -> Text
stoppingTimedOut serviceNamed seconds =
  "the service " <> serviceNamed <> " did not stop within " <> T.pack (show seconds) <> " seconds, and is left as it is"

-- | Delete the service of the name given, which is no failure where it is
-- already gone.
deleteServiceNamed :: Text -> IO ()
deleteServiceNamed serviceNamed =
  withNamed serviceNamed $ \name -> alloca $ \failedOut -> do
    code <- c_delete name failedOut
    unless (code == 0 || code == errorServiceDoesNotExist) (failure failedOut code)

-- | Register the devices service for the command line, or change the one
-- registered.
registerDevices :: String -> IO Registration
registerDevices command =
  withNamed devicesServiceName $ \name ->
    withCWString (T.unpack devicesDisplayName) $ \display ->
      withCWString (T.unpack devicesDescription) $ \description ->
        withCWString command $ \cCommand ->
          withCWString (T.unpack (devicesAccessList novaNixServiceSid)) $ \accessList ->
            alloca $ \createdOut -> do
              checked (c_install_devices name display description cCommand accessList createdOut)
              created <- peek createdOut
              pure (if created /= 0 then Registered else Updated)

-- | Take the entries for nova-nix's store capability off the devices' access
-- lists, whether or not the plan saw any, and say what could not be taken
-- off: a list that cannot be read or changed keeps its entry, if it holds
-- one, until the machine restarts and builds the lists again, and the
-- devices after it are done.
takeDevicesAccessOff :: IO [Text]
takeDevicesAccessOff = either (\(DeviceFailure win32 step) -> [devicesLeft win32 step]) (const []) <$> revokeDevices
  where
    devicesLeft win32 step = "an entry for nova-nix's store capability may stay on the access list of a device, which Windows builds again when the machine restarts (error " <> exitText win32 step <> ")"

-- | Register the Event Log source the service writes under.
addEventSource :: IO ()
addEventSource = withServiceName $ \name -> checked (c_source_add name)

-- | Remove the Event Log source.
removeEventSource :: IO ()
removeEventSource = withServiceName $ \name -> checked (c_source_remove name)

registeredCommand = commandOf serviceName

actAsAdministrators = runExceptT (requireElevated *> liftIO (checked c_own))

disableService = maybe (pure ()) (void . setStartType) <$> setStartType startDisabled

-- | Give the service this start type, and answer the one it had, or 'Nothing'
-- where there is no service.
setStartType :: CULong -> IO (Maybe CULong)
setStartType start = withServiceName $ \name -> alloca $ \beforeOut -> alloca $ \failedOut -> do
  code <- c_set_start_type name start beforeOut failedOut
  case code of
    0 -> Just <$> peek beforeOut
    _
      | code == errorServiceDoesNotExist -> pure Nothing
      | otherwise -> failure failedOut code

stopService = stopServiceNamed serviceName

startService = withServiceName $ \name -> alloca $ \win32Out -> alloca $ \specificOut -> alloca $ \failedOut -> do
  code <- c_start name (fromIntegral (startWaitSeconds * millisecondsPerSecond)) win32Out specificOut failedOut
  case code of
    0 -> pure (Right ())
    _
      | code == errorTimeout -> pure (Left ("the service " <> serviceName <> " did not start within " <> T.pack (show startWaitSeconds) <> " seconds" <> inEventLog))
      | code == errorServiceNotActive -> Left <$> (stoppedText <$> peek win32Out <*> peek specificOut)
      | otherwise -> failure failedOut code
  where
    stoppedText win32 specific = "the service " <> serviceName <> " stopped as it started, with the exit codes " <> T.pack (show win32) <> " and " <> T.pack (show specific) <> inEventLog
    inEventLog = "; it says why in the Application event log, under the source " <> serviceName

-- | How long, in seconds, a start of the service is waited for: the daemon
-- opens its store before it listens.
startWaitSeconds :: Int
startWaitSeconds = 60

serviceState = withServiceName $ \name -> alloca $ \runningOut -> alloca $ \failedOut -> do
  code <- c_running name runningOut failedOut
  case code of
    0 -> (\running -> if running /= 0 then ServiceRunning else ServiceNotRunning) <$> peek runningOut
    _
      | code == errorServiceDoesNotExist -> pure ServiceNotRunning
      | otherwise -> failure failedOut code

serviceInstalled = withServiceName $ \name -> alloca $ \installedOut -> do
  checked (c_installed name installedOut)
  (/= 0) <$> peek installedOut

-- | Whether the Event Log source is registered, which changes nothing.
eventSourceRegistration :: IO EventSource
eventSourceRegistration = withServiceName $ \name -> alloca $ \presentOut -> do
  checked (c_source_present name presentOut)
  (\present -> if present /= 0 then SourceRegistered else SourceAbsent) <$> peek presentOut

-- ---------------------------------------------------------------------------
-- Foreign calls
-- ---------------------------------------------------------------------------

-- The calls that reach the Service Control Manager or the registry are
-- safe, so they block only the thread that makes them.

foreign import ccall unsafe "nn_service_admin.h nn_service_admin_elevated"
  c_elevated :: Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_install"
  c_install :: CWString -> CWString -> CWString -> CWString -> CWString -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_install_devices"
  c_install_devices :: CWString -> CWString -> CWString -> CWString -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_command"
  c_command :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_variable"
  c_variable :: CWString -> CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_set_start_type"
  c_set_start_type :: CWString -> CULong -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_stop"
  c_stop :: CWString -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_service_admin.h nn_service_admin_own"
  c_own :: Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_admin_start"
  c_start :: CWString -> CULong -> Ptr CULong -> Ptr CULong -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_admin_running"
  c_running :: CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_installed"
  c_installed :: CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_service_delete"
  c_delete :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_event_source_add"
  c_source_add :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_event_source_remove"
  c_source_remove :: CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_service_admin.h nn_event_source_present"
  c_source_present :: CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

#else

serviceEnvironmentVariable _ = pure Nothing

planInstall _ _ _ _ = pure (Left notWindows)

carryOutInstall _ = pure (Left notWindows)

planUninstall _ = pure (Left notWindows)

carryOutUninstall _ = pure (Left notWindows)

actAsAdministrators = pure (Left notWindows)

registeredCommand = pure Nothing

serviceState = pure ServiceNotRunning

serviceInstalled = pure False

disableService = pure (pure ())

stopService = pure (Left notWindows)

startService = pure (Left notWindows)

#endif
