{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Build users: the accounts a build runs as when nova-nix runs as root,
-- as upstream's do, so that a builder can change neither the store nor
-- another build, and every process it leaves can be found by its user.
-- On Windows they are build slots: the local accounts @nixbld1@ to
-- @nixbldN@ that @nova-nix daemon install@ makes, one of which the
-- process that can start a build as another account takes for each build.
--
-- == The setting
--
-- @build-users-group@ names the group whose members are the build users.
-- Upstream defaults it to @nixbld@ for root and to nothing for anyone
-- else, and builds as its members only when it runs as root on Linux or
-- macOS ('buildUsersFor'); a build run otherwise runs as the user nova-nix
-- runs as.  On Windows root's counterpart is a process whose token holds
-- the two privileges that start a process as another account,
-- @SeAssignPrimaryTokenPrivilege@ and @SeIncreaseQuotaPrivilege@
-- ('CanStartAsAccount'): it defaults the group to @nixbld@ too, and builds
-- as its members.  Where its own configuration sets the group to nothing
-- it builds as its own account, as upstream's root does with the setting
-- empty.  A process that holds only one of the two privileges builds as
-- its own account.  The service the daemon runs as is the exception to
-- both: it runs a program as a build account only, where it holds both
-- privileges, and as its own account only where its token holds no
-- privilege but @SeChangeNotifyPrivilege@ and its own configuration sets
-- the group to nothing; any other service runs no program
-- (@Nix.Daemon.Ops.serviceBuilderAccount@).  The group a daemon's
-- client sends is never applied on Windows
-- (@Nix.Daemon.Ops.applyClientSettings@).  A daemon is to refuse a
-- connection from a peer whose primary group is the one the setting names
-- ('peerInBuildUsersGroup'); on Windows the daemon's admission of an
-- account does so by the groups the account belongs to
-- ("Nix.Daemon.Auth").
--
-- == The pool
--
-- Each build takes one member for itself, as upstream's does: a member is
-- free when no process holds the lock on its file in the user pool,
-- @userpool\/UID@ in upstream's state directory, which every process that
-- builds as these users shares, nova-nix's and upstream's alike, so that
-- no two builds run as one user at once.  The choice is made over a
-- t'UserDatabase', a capability record, so the rules run over a model of
-- the user database in tests ('acquireBuildUser'), and a build waits,
-- polling as upstream does, while every member is taken ('withBuildUser').
-- A member is identified by a number on POSIX and by a SID on Windows, and
-- the choice is the same over either.
--
-- == Build slots
--
-- On Windows the pool is the directory @userpool@ in the store's state
-- directory, and a member's lock is a file named by its SID that the
-- process opens with no sharing at all, which Windows refuses every other
-- open of for as long as one handle to the file exists, the sandbox
-- helper's duplicate of it included, so a slot stays taken until the
-- helper's handle is closed, which is when the helper ends, even if the
-- process that took the slot has ended first.  The pool is the store's, in
-- its state directory beside the password file: one service serves one
-- store on a machine, and the services of two stores would share the
-- accounts and take no lock of each other's.  Only the members of the
-- group that are build accounts of its pool, which the password file holds
-- a password for, are slots ('poolMembers').  A fixed-output build takes
-- its slot from the pool of the group @nixfod@ and any other build from
-- the pool of @build-users-group@, so that neither waits on the other
-- ('fixedOutputUsers').  A slot that waits for the logon session of its last
-- build to end is passed over, as a taken one is ("Nix.Builder.SlotWait").
--
-- The slot's account is then logged on as a batch job with the password
-- the install wrote to the password file.  The password is read at each
-- logon and is not kept past it, but it lives in the service's memory as
-- text and as the wide string the logon call takes, and the runtime
-- reclaims its copies when it does.  The token's default access list
-- grants full control to SYSTEM, the service and the logon session's own
-- SID, which the token holds as a group, and read access to its own list
-- to its owner: a process of the same account in another logon session
-- holds none of those, and can open nothing the build made but to read its
-- access list, which the entry for OWNER RIGHTS leaves the owner, and which
-- shows the build's logon SID.  A launcher that makes a new logon of the
-- account can do that much, and no more: it is accepted.  The logon is
-- refused for an account that is the service's own, whose token holds
-- Administrators, a privilege a standard user's does not, or a group but
-- the build accounts' and the ones a batch logon of a local account
-- holds, or runs above the Medium integrity level, and for one that is
-- not the account the slot's lock was taken for ('checkLogonSid'), which
-- a rename of the account while a build waited would make.  The service
-- then lowers the token to the Low integrity level, at which a process
-- cannot write what is labelled above it, whatever an access list grants
-- its account, and the sandbox helper refuses a token that is not Low.  The
-- token is never inheritable: the helper is started, and then the token and
-- the lock are duplicated into the helper's process ('handOverSlot')
-- before the plan that names the token is written, so a helper that ends
-- first takes them with it and no other process the service starts holds
-- them.  When the build ends and the helper is gone, the service logs the
-- account on a second time, asks that logon whether the build's own session
-- is the account's, closes the build's token and asks whether the build's
-- session ended, and asks the second logon whether the account has any
-- session but the build's and its own ('endSlotLogon'), before anything the
-- build wrote is registered and before the build directory is removed or
-- kept, and its own handle on the lock last.  A token that was never handed
-- over is closed and nothing is asked: only the service held it.  The same
-- questions are asked, and the slot set aside for what they find, where the
-- build did not end in the ordinary way: a build the service stopped, one
-- whose lease was lost, one that threw.
--
-- == A slot set aside
--
-- A slot whose account had a process running when no build of it was is set
-- aside, so that the pool passes over it ('quarantineSlot',
-- "Nix.Builder.Quarantine"): the sandbox helper says so after a build, which
-- fails, and before one, which is then made again in the next free slot.  So
-- is a slot whose account has another logon session than the build's, which
-- the system still lists after the build ended ('endSlotLogon'), which fails
-- the build, or before a build started in it, which goes on to the next free
-- slot.  Setting a slot aside ends every process of its account that the
-- service can end, and says which it could not.  A build whose own logon
-- session the system still lists after the build ended, with a process of
-- the account that the service can open running, fails and sets the slot
-- aside.  With none the build stands and the slot waits for the session
-- ('SlotWaits'): the build's outputs are registered from a copy no process
-- of the account has open, since a process the service cannot open, which a
-- process of the account makes itself by rewriting its own access list, would
-- keep the session listed as well, and the pool passes over the slot, as over
-- a slot that is taken, until the system no longer lists the session.  A
-- process that hides from the sweep is not ended: it runs as the slot's
-- account with what a build that is running has, and the slot stays out of
-- use for as long as it keeps the session.  The slot is set aside if the
-- session is still listed
-- 'Nix.Builder.LogonSession.lingeringSessionLimitSeconds' after the build
-- ended ("Nix.Builder.SlotWait"), and the processes of the account that the
-- service can open are ended as setting a slot aside does.  A logon that
-- fails because the account is locked out skips the slot for that build, says
-- so in the log and sets nothing aside; a build can lock its own account out,
-- by logging on as it with a wrong password, where the machine's policy locks
-- an account out.
--
-- == The processes
--
-- Every process of the build user is killed before its build starts and
-- after it ends ('killBuildUser'), as upstream kills them, so a process a
-- builder left behind cannot outlive its build or reach the next one.  On
-- Windows the sandbox helper ends every process of the slot's account
-- before it starts the builder and after the build, so 'killBuildUser'
-- does nothing there.  A builder outside the sandbox is started as the
-- build user by a small C
-- shim that drops to the user between the fork and the exec
-- ('spawnAsBuildUser'), with the groups looked up beforehand, since the
-- process library can drop to another user only by looking the user up in
-- the forked child of this threaded process.  On Linux and macOS the shim
-- starts every builder outside the sandbox, a build that runs as the user
-- nova-nix runs as too, with no drop ('runAsInvoker'), so each starts as
-- upstream's child starts one and ends as upstream ends one.
module Nix.Builder.BuildUser
  ( -- * The setting
    ProcessPrivilege (..),
    processPrivilege,
    heldPrivileges,
    disableServicePrivileges,
    classifyPrivileges,
    changeNotifyPrivilege,
    privilegesBeyondChangeNotify,
    defaultBuildUsersGroup,
    BuildUsers (NoBuildUsers),
    buildUsersFor,
    fixedOutputUsers,
    buildUsersSupported,
    userPoolDir,
    quarantineSlot,
    buildUsersRefusal,

    -- * Who may not connect
    peerInBuildUsersGroup,

    -- * Choosing a build user
    BuildUser,
    buUid,
    buGid,
    buSupplementaryGids,
    buildUserSid,
    buildUserSlot,
    Member (..),
    UserDatabase (..),
    acquireBuildUser,
    skippingPassedOver,
    withBuildUser,
    waitingForBuildUserMessage,
    pollIntervalMicros,

    -- * Handing a slot to the sandbox helper
    SlotToken (..),
    SlotLogon (..),
    ContainerToken (..),
    SlotLock (..),
    SlotEnd (..),
    logOn,
    containerName,
    containerCapabilities,
    buildUserContainer,
    handOverSlot,
    endSlotLogon,
    currentMoment,
    duplicateToken,
    duplicateLock,
    checkLogonSid,
    poolMembers,

    -- * A build user's processes and files
    killBuildUser,
    giveToBuildUser,
    giveBuildDirToBuildUser,
    runAsBuildUser,
    runAsInvoker,
    openStoreToBuildUsers,
    worldWritableAncestor,
    worldWritableMessage,
    invokingUserIds,
    signalDescription,
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32, Word64)
import Foreign.Ptr (Ptr, nullPtr)
import Nix.Builder.LogonSession (LogonSession (..))
import Nix.Builder.SlotWait (Moment (..))
import Nix.Builder.Timeout (BuildTimeouts, BuilderExit (..))
import Nix.Daemon.BuildAccounts (AccountPool (..), Slot (..), parseSlotName, servicePrivilegeName, startPrivileges)
import Nix.Logger (Logger, logMessage)
import Nix.Store.Access (Sid, SlotIdentity (..), internetClientCapability, registryReadCapability, sidText, storeCapability)
import Numeric (showHex)
import qualified System.Process as Proc

#if defined(mingw32_HOST_OS)

import Control.Exception (IOException, bracket, displayException, finally, mask, mask_, onException, try, uninterruptibleMask_)
import Control.Monad (filterM, guard, unless, void, when)
import Data.Bits (toIntegralSized)
import Data.Bifunctor (first)
import Data.Either (isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Traversable (for)
import Foreign.C.String (CString, CWString, peekCString, peekCWString, peekCWStringLen, withCWString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (advancePtr, lengthArray0)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (ptrToWordPtr)
import Foreign.Storable (peek)
import Data.Int (Int64)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Nix.Builder.LogonSession (Ending (..), Findings (..), Sessions (..), awaitAbsent, decideEnding, logonSessionEndSeconds, processSweepSeconds, sessionPollMicros, sessionText)
import Nix.Builder.Protection (Protections)
import Nix.Builder.Quarantine (allSetAsideMessage, setSlotAside, slotSetAside)
import Nix.Builder.Sandbox (Network (..), SlotContainment (..))
import Nix.Builder.SlotWait (SlotWait (..), Standing (..), recordWait, settleWait, waitNotRecordedMessage, waitedTooLongMessage)
import Nix.Daemon.BuildAccounts (Password, comLimitsRefusal, parsePasswordFile, passwordFileName, passwordText, poolName)
import Nix.Daemon.NetworkRule (networkRuleRefusal)
import Nix.Logger (logWarning)
import Nix.Store.Access (DirAccess (PoolAccess), appContainerSid, createDirectoryWith, giveSlotDirectory, sidFromText, storeSlotsRefusal)
import System.Random (randomIO)
import Nix.Store.Win32Path (win32FilePath)
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (ioeGetErrorString, isAlreadyExistsError, isUserError)
import System.Process.Internals (ProcessHandle__ (..), withProcessHandle)
import System.Win32.File (closeHandle)
import System.Win32.Types (ErrCode, failWith, getErrorMessage, localFree)

#else

import Control.Exception (IOException, bracket, displayException, finally, mask, onException, try, uninterruptibleMask_)
import Control.Monad (unless, void)
import Data.Bits (complement, (.&.))
import Data.List (dropWhileEnd, find)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Foreign.C.Error (Errno (..), eINVAL, ePERM)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray0, withArrayLen)
import Foreign.Marshal.Utils (fromBool, withMany)
import Foreign.Storable (peek)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import Nix.Builder.Log (BuilderEnd (..), childErrorStatus, execFailureOutput, logOutput, openLogPipe, streamBuildLog)
import Nix.Builder.Protection (NewPrivileges (..), Personality (..), ProtectionStep (..), Protections (..), SyscallFilter (..))
import Nix.Builder.Sandbox (Network (..), SlotContainment (..), errnoSuffix, protectionFailureMessage, setupContext)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FileLock (FileLock, SharedExclusive (Exclusive), tryLockFile, unlockFile)
import System.FilePath (dropTrailingPathSeparator, takeDirectory, (</>))
import System.IO (hClose)
import System.Posix.Files (fileGroup, fileMode, fileOwner, fileTypeModes, getFileStatus, getSymbolicLinkStatus, otherWriteMode, setFileMode, setOwnerAndGroup)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite, WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Process (ProcessStatus (..), getProcessStatus)
import qualified System.Info
import System.IO.Error (catchIOError, ioeGetErrorString, isPermissionError)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Posix.Types (Fd (..), ProcessID)
import qualified System.Posix.User.ByteString as User

#endif

#if defined(linux_HOST_OS)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Storable (poke)
#endif

-- ---------------------------------------------------------------------------
-- The setting
-- ---------------------------------------------------------------------------

-- | What a process may do about the accounts builds run as, which
-- upstream's build users need of root.
data ProcessPrivilege
  = -- | It runs as root, upstream's test, on Linux and macOS.
    RunsAsRoot
  | -- | Its token holds both privileges that start a process as another
    -- account, @SeAssignPrimaryTokenPrivilege@ and
    -- @SeIncreaseQuotaPrivilege@, enabled or not, on Windows.  Windows
    -- gives both to SYSTEM, LocalService and NetworkService, so they are
    -- held by a process that runs as one of them, and by a service that
    -- runs as one unless its required privileges leave them out; a
    -- service whose account is granted them and whose required privileges
    -- name them holds them too, as the service that @nova-nix daemon
    -- install@ registers does, a virtual account that the install grants
    -- them, and as CI's test service does.  It is the capability that
    -- matters, not the name of the account that holds it.
    CanStartAsAccount
  | -- | Its token holds one of the two privileges, not both, so it cannot
    -- start a build as another account and builds run as the user nova-nix
    -- runs as, a user whose token has that privilege.  An elevated
    -- administrator's token holds @SeIncreaseQuotaPrivilege@, and a
    -- service whose required privileges name one of them holds only that.
    -- A service that holds one runs no program at all
    -- (@Nix.Daemon.Ops.serviceBuilderAccount@).
    HoldsOneStartPrivilege
  | -- | Neither: builds run as the user nova-nix runs as.  A service that
    -- holds neither runs a program as its own account only where its
    -- token holds no privilege besides 'changeNotifyPrivilege' and its own
    -- configuration sets @build-users-group@ to nothing
    -- (@Nix.Daemon.Ops.serviceBuilderAccount@).
    RunsUnprivileged
  deriving (Eq, Show)

-- | What this process may do ('ProcessPrivilege'): on POSIX it runs as
-- root when its real user is uid 0, upstream's test; on Windows it holds
-- the privileges that start a process as another account when its token
-- has both, and holds one of them when its token has one of the two
-- ('classifyPrivileges').  A failure to read the token's privileges
-- throws.
processPrivilege :: IO ProcessPrivilege
#if defined(mingw32_HOST_OS)
processPrivilege = classifyPrivileges <$> heldPrivileges
#else
processPrivilege = (\uid -> if uid == 0 then RunsAsRoot else RunsUnprivileged) <$> User.getRealUserID
#endif

-- | The names of the privileges this process's token holds, enabled or
-- not, as Windows spells them (@SeChangeNotifyPrivilege@), in the order the
-- token lists them; none where the system has no such tokens.  A failure
-- to read the token's privileges throws.
heldPrivileges :: IO [Text]
#if defined(mingw32_HOST_OS)
heldPrivileges = alloca $ \namesOut -> alloca $ \failedOut -> do
  code <- c_nn_slot_privileges namesOut failedOut
  when (code /= 0) (failure failedOut code)
  pointer <- peek namesOut
  if pointer == nullPtr then pure [] else map T.pack <$> peekMultiString pointer <* localFree pointer
#else
heldPrivileges = pure []
#endif

-- | Disable the privileges the service's account is granted
-- ('Nix.Daemon.BuildAccounts.allServicePrivileges'), the two that start a
-- process as another account, @SeAssignPrimaryTokenPrivilege@ and
-- @SeIncreaseQuotaPrivilege@, and @SeCreateSymbolicLinkPrivilege@, in this
-- process's own token, which holds them still: the process and every
-- process it starts afterwards have them disabled, until one enables them
-- in its own token for a call that needs them.  A privilege the token lacks
-- is left as it is.  A failure to change the token throws.  Does nothing
-- off Windows.
disableServicePrivileges :: IO ()
#if defined(mingw32_HOST_OS)
disableServicePrivileges = alloca $ \failedOut -> do
  code <- c_nn_slot_disable_service_privileges failedOut
  when (code /= 0) (failure failedOut code)
#else
disableServicePrivileges = pure ()
#endif

-- | What a Windows token that holds the privileges named may do about the
-- accounts builds run as: it starts a process as another account when it
-- holds both privileges that do, and holds one of them when it holds one.
classifyPrivileges :: [Text] -> ProcessPrivilege
classifyPrivileges held
  | all (`elem` held) startNames = CanStartAsAccount
  | any (`elem` held) startNames = HoldsOneStartPrivilege
  | otherwise = RunsUnprivileged
  where
    startNames = servicePrivilegeName <$> startPrivileges

-- | The one privilege the registration an earlier release made for the
-- service keeps, and which every account's token holds: bypass traverse
-- checking, @SeChangeNotifyPrivilege@.
changeNotifyPrivilege :: Text
changeNotifyPrivilege = "SeChangeNotifyPrivilege"

-- | The privileges among those given other than 'changeNotifyPrivilege', in
-- the order given.  A builder that ran as the service's own account could
-- use each one the service's token holds, so a service whose token holds
-- one runs no program as its own account.
privilegesBeyondChangeNotify :: [Text] -> [Text]
privilegesBeyondChangeNotify = filter (/= changeNotifyPrivilege)

-- | @build-users-group@ where no source sets it: upstream's @nixbld@ for
-- root, the same for a process that can start one as another account, and
-- for anyone else nothing, which builds as the user nova-nix runs as.
defaultBuildUsersGroup :: ProcessPrivilege -> ByteString
defaultBuildUsersGroup privilege = case privilege of
  RunsAsRoot -> defaultGroup
  CanStartAsAccount -> defaultGroup
  HoldsOneStartPrivilege -> ""
  RunsUnprivileged -> ""
  where
    defaultGroup = "nixbld"

-- | Whom a spawned builder runs as.  Only 'buildUsersFor' makes the
-- first, for root or a process that can start one as another account, so
-- a build user is taken only where builds are to run as one
-- ('withBuildUser').
data BuildUsers
  = -- | A member of this group, taken from the pool in this directory.  On
    -- Windows the member is an account of this pool of build accounts, the
    -- one that runs builds that are not fixed-output or the one that runs
    -- those that are; elsewhere there is one group, and the pool says
    -- nothing.
    BuildUsersOf !AccountPool !ByteString !FilePath
  | -- | The user nova-nix runs as.
    NoBuildUsers
  deriving (Eq, Show)

-- | Whom builds run as, given what this process may do ('ProcessPrivilege'),
-- the user pool's directory ('userPoolDir') and @build-users-group@: its
-- members, for root on Linux and macOS and for a process that can start
-- one as another account on Windows, with the group named, as upstream
-- decides; otherwise the user nova-nix runs as, whose builds cannot be
-- another user's.
buildUsersFor :: ProcessPrivilege -> FilePath -> ByteString -> BuildUsers
buildUsersFor privilege pool group
  | buildUsersSupported, startsAsAccount, not (BS.null group) = BuildUsersOf OrdinaryPool group pool
  | otherwise = NoBuildUsers
  where
    startsAsAccount = case privilege of
      RunsAsRoot -> True
      CanStartAsAccount -> True
      HoldsOneStartPrivilege -> False
      RunsUnprivileged -> False

-- | Whom a fixed-output build runs as, given whom builds run as.  On
-- Windows a fixed-output build is the one build that may reach the network,
-- which the account decides, so it runs as a member of the group @nixfod@,
-- from a pool of its own beside the one the other builds take theirs from.
-- Elsewhere there is one group, as upstream's, and a fixed-output build
-- runs as whom every build does.
fixedOutputUsers :: BuildUsers -> BuildUsers

-- | Whether this system has build users: Linux and macOS, as upstream's,
-- and Windows, where they are build slots.
buildUsersSupported :: Bool
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS) || defined(mingw32_HOST_OS)
buildUsersSupported = True
#else
buildUsersSupported = False
#endif

-- | The user pool's directory in a state directory: @userpool@ in it.  On
-- POSIX the state directory is the system's ("Nix.StateDir"), whose pool
-- upstream's daemon shares, so that its builds and nova-nix's never take
-- one user at once; on Windows it is the store's own, beside its password
-- file.
userPoolDir :: FilePath -> FilePath
userPoolDir stateDir = stateDir </> "userpool"

-- | Set the slot of a build user aside, given the reason, which the file
-- keeps: the pool passes over the slot until the file is removed
-- ("Nix.Builder.Quarantine").  Every process of the slot's account that
-- this process may end is ended first, and the reason says which could not
-- be.  A slot already set aside stays so.  'Left' is why the file could not
-- be written, which leaves the slot in the pool.  The slot's logon is then
-- taken as ended for the reason given, so that 'endSlotLogon' waits for
-- nothing.  POSIX has no slots, and sets none aside.
quarantineSlot :: BuildUser -> Text -> IO (Either Text ())

-- ---------------------------------------------------------------------------
-- Who may not connect
-- ---------------------------------------------------------------------------

-- | Whether a daemon is to refuse a peer for its primary group, given
-- @build-users-group@ and the name of the peer's primary group, where the
-- system gives one: a peer whose primary group is the build users' is
-- refused, whatever @trusted-users@ says, as upstream's daemon refuses
-- one, since a build user is whom a build runs as.  Linux and macOS both
-- give a socket's peer its primary group, as upstream reads it on each.
peerInBuildUsersGroup :: ByteString -> Maybe ByteString -> Bool
peerInBuildUsersGroup group peerGroup = not (BS.null group) && peerGroup == Just group

-- ---------------------------------------------------------------------------
-- Choosing a build user
-- ---------------------------------------------------------------------------

-- | A member of the build users' group a build may run as, whose ids are
-- of the type given: a @Word32@ on POSIX and a 'Sid' on Windows, which
-- has no number for a user.  It has the member's name, its id and the
-- build users' group's, and its supplementary groups but that one.
data Member ident = Member
  { -- | The name the group lists the member by, which the account is
    -- logged on by on Windows.
    memberAccount :: !ByteString,
    -- | The user's id, a uid or the account's SID.
    memberUid :: !ident,
    -- | The build users' group, which a build user builds as.
    memberGid :: !ident,
    -- | The groups the member keeps but the build users' own.
    memberGroups :: ![ident]
  }
  deriving (Eq, Show)

-- | The primary token of a slot's logon: a handle of this process, which
-- the sandbox helper is given a copy of ('duplicateToken').
newtype SlotToken = SlotToken (Ptr ())

-- | The token of the less privileged AppContainer a slot's logon made for a
-- build, and the container's SID.  The token's user is the slot's account
-- and its logon session the logon's.
data ContainerToken = ContainerToken
  { -- | The container's SID, one of this build's own.
    containerSid :: !Sid,
    -- | The primary token of the container, which the sandbox helper is
    -- given a copy of in place of the logon's.
    containerToken :: !SlotToken
  }

-- | What a slot's logon made: its primary token, the SID of the logon
-- session the token belongs to, which the build's files are open to (a
-- t'Nix.Store.Access.SlotIdentity'), and the session's identifier, which
-- the system lists until the last handle to the token is closed and the
-- last process in the session ends ('endSlotLogon').
data SlotLogon = SlotLogon
  { -- | The logon's primary token, at the Low integrity level, which the
    -- service asks the system about the account's sessions as.
    logonToken :: !SlotToken,
    -- | The container's token where the build runs in one, which is what
    -- the sandbox helper starts the builder as.
    logonContainer :: !(Maybe ContainerToken),
    -- | The logon session's SID, a group of the token.
    logonSid :: !Sid,
    -- | The logon session's identifier.
    logonSession :: !LogonSession
  }

-- | The handle of the lock file of a slot, held open with no sharing for as
-- long as the slot is taken: a handle of this process, which the sandbox
-- helper is given a copy of ('duplicateLock').
newtype SlotLock = SlotLock (Ptr ())

-- | What the end of a slot's logon left of its logon session ('endSlotLogon').
data SlotEnd
  = -- | Nothing: the build's session ended, or was never shared.
    SlotEnded
  | -- | The system still lists the build's own session and no process of the
    -- account that the service can open runs, so the build stands, its
    -- outputs are registered from a copy, and the slot waits for the session
    -- to end ("Nix.Builder.SlotWait"), which the build says in its log.
    SlotWaits !LogonSession
  deriving (Eq, Show)

-- | A member a build holds and runs as.  Only 'withBuildUser' makes one,
-- for a process that runs as root with build users ('buildUsersFor'), its
-- lock held and its uid neither root's nor this process's, so a build
-- user's processes, which 'killBuildUser' ends and 'runAsBuildUser'
-- starts, are never the caller's own.  On Windows it is a build slot: its
-- account, the primary token its logon made, and the handle of the lock
-- file, which 'withBuildUser' closes after the action.
#if defined(mingw32_HOST_OS)
data BuildUser = BuildUser
  { slotMember :: !(Member Sid),
    -- | The primary token its logon made, until 'endSlotLogon' or the
    -- release of the slot closes it, and nothing after.  The reference is
    -- the one place that says whether the handle is still open.
    slotToken :: !(IORef (Maybe SlotToken)),
    -- | The SID of the logon session the token belongs to.
    slotLogonSid :: !Sid,
    -- | The SID of the container the build runs in, where it runs in one.
    slotContainer :: !(Maybe Sid),
    -- | The container's token, until the release of the slot or the end of
    -- its logon closes it, as 'slotToken' is held.
    slotContainerToken :: !(IORef (Maybe SlotToken)),
    -- | The logon session's identifier.
    slotSession :: !LogonSession,
    slotLock :: !SlotLock,
    -- | The pool the slot is taken from, where it is set aside.
    slotPool :: !FilePath,
    -- | Whether the token was duplicated into another process
    -- ('handOverSlot'): until it is, only this process held it, so no
    -- process of the account can have started in its session and no copy of
    -- it can be held, and there is nothing to check when the slot is
    -- released.
    slotHandedOver :: !(IORef Bool),
    -- | How the slot's logon ended once it has, or that the slot was set
    -- aside, and nothing before: the one place that says whether the
    -- checks of the logon's sessions have run, and what they found.  The
    -- build runs them before it registers anything, and the release of the
    -- slot runs them where the build did not, on every path, so each is
    -- asked once between the two, by the build's own thread.
    slotEnded :: !(IORef (Maybe LogonEnding))
  }

-- | How a slot's logon ended, which says what the build and the pool do
-- about it.
data LogonEnding
  = -- | The checks found nothing, or there was nothing to check.
    LogonEnded
  | -- | The build stands and its slot waits for this session, which is
    -- recorded in the pool.
    LogonWaits !LogonSession
  | -- | The build fails and the slot stays in the pool, for this reason:
    -- the system could not be asked, or the second logon's own session was
    -- still listed after the wait, which another build's check of the
    -- account's sessions settles.
    LogonUnsure !Text
  | -- | The build fails and the slot is to be set aside, for this reason: a
    -- process of the account outlived the build, or another session of the
    -- account was found.
    LogonFound !Text
  | -- | The slot was set aside, for this reason.
    LogonAside !Text

-- | What a build's logon came to, as 'endSlotLogon' answers it: 'Right' for
-- one that ended with nothing found, or whose build stands.
endingResult :: LogonEnding -> Either Text SlotEnd
endingResult ending = case ending of
  LogonEnded -> Right SlotEnded
  LogonWaits session -> Right (SlotWaits session)
  LogonUnsure reason -> Left reason
  LogonFound reason -> Left reason
  LogonAside reason -> Left reason
#else
newtype BuildUser = BuildUser (Member Word32)
  deriving (Eq, Show)
#endif

-- | A build user's uid.  Windows has none, and answers zero, as
-- 'invokingUserIds' does.
buUid :: BuildUser -> Word32
#if defined(mingw32_HOST_OS)
buUid _ = 0
#else
buUid (BuildUser member) = memberUid member
#endif

-- | The build users' group, which a build user builds as.  Windows has
-- no gid, and answers zero.
buGid :: BuildUser -> Word32
#if defined(mingw32_HOST_OS)
buGid _ = 0
#else
buGid (BuildUser member) = memberGid member
#endif

-- | A build user's supplementary groups but the build users' own.  A
-- build slot keeps none.
buSupplementaryGids :: BuildUser -> [Word32]
#if defined(mingw32_HOST_OS)
buSupplementaryGids _ = []
#else
buSupplementaryGids (BuildUser member) = memberGroups member
#endif

-- | The SID of a build slot's account, for the plan that names it and for
-- the access list of its build directory.  POSIX has none.
buildUserSid :: BuildUser -> Maybe Sid
#if defined(mingw32_HOST_OS)
buildUserSid = Just . memberUid . slotMember
#else
buildUserSid _ = Nothing
#endif

-- | The SIDs that name a slot's build, its account's and its logon
-- session's, for the check of what the build made and for the access list
-- of its build directory.  POSIX has none.
buildUserSlot :: BuildUser -> Maybe SlotIdentity
#if defined(mingw32_HOST_OS)
buildUserSlot user = Just (SlotIdentity (memberUid (slotMember user)) (slotLogonSid user) (slotContainer user))
#else
buildUserSlot _ = Nothing
#endif

-- | The SID of the less privileged AppContainer a slot's build runs in,
-- for the plan that names it, where it runs in one.  POSIX has none.
buildUserContainer :: BuildUser -> Maybe Sid
#if defined(mingw32_HOST_OS)
buildUserContainer = slotContainer
#else
buildUserContainer _ = Nothing
#endif

-- | The name of the less privileged AppContainer a build runs in, given a
-- number drawn for the build: one of its own, so that its SID, and with it
-- the directory of named objects Windows gives the container, is no other
-- build's.  Lower case, as Windows takes such a name.
containerName :: Word64 -> Text
containerName number = "nova-nix-build-" <> T.pack (showHex number "")

-- | The capabilities a build's container holds, given the network it is
-- given: @registryRead@, which a process in a less privileged container
-- needs to start a child or a 32-bit image, and nova-nix's own, which the
-- store grants ('storeCapability'), and @internetClient@ for the host's
-- network, which a fixed-output build has.  A container without it has no
-- socket at all, as upstream's build that is not fixed-output has no
-- network.  None of them is @lpacCom@, which Windows' own COM limits grant
-- to such a container, so a build is refused COM.
containerCapabilities :: Network -> [Sid]
containerCapabilities network = [registryReadCapability, storeCapability] <> [internetClientCapability | network == HostNetwork]

-- | What choosing a build user reads and locks, over a monad, with ids
-- of type @ident@, holding a lock of type @lock@.
data UserDatabase m ident lock = UserDatabase
  { -- | A group's id and its members' names, by its name, or nothing when
    -- there is no such group.
    udGroup :: ByteString -> m (Maybe (ident, [ByteString])),
    -- | A user's id and primary group, by name, or nothing when there is
    -- no such user.  A system with no primary group gives any id, which
    -- 'udGroups' is the only reader of.
    udUser :: ByteString -> m (Maybe (ident, ident)),
    -- | Every group a user is in, given its name and primary group: the
    -- groups a build as it keeps.
    udGroups :: ByteString -> ident -> m [ident],
    -- | Take the lock on a user's file in the pool, or nothing when
    -- another holder has it; 'Left' is why the file cannot be opened.
    udTryLock :: ident -> m (Either Text (Maybe lock)),
    -- | Give a lock back.
    udRelease :: lock -> m ()
  }

-- | A database in which a member that is to be passed over, by the check
-- given of its id once its lock is held, is taken by no one: a member whose
-- lock is held and which is passed over is let go and counted as taken, so
-- the choice goes on to the next.  A member is passed over where it is set
-- aside, which another build can do between the listing of the members and
-- the lock, or waits for a logon session to end ("Nix.Builder.SlotWait").  A
-- check that cannot answer fails the choice with its reason, and the lock is
-- let go too.
skippingPassedOver :: (Monad m) => (ident -> m (Either Text Bool)) -> UserDatabase m ident lock -> UserDatabase m ident lock
skippingPassedOver passedOver database = database {udTryLock = tryLock}
  where
    tryLock ident = udTryLock database ident >>= either (pure . Left) (maybe (pure (Right Nothing)) (checked ident))
    checked ident lock = passedOver ident >>= either (unanswered lock) (keepUnlessPassedOver lock)
    unanswered lock reason = Left reason <$ udRelease database lock
    keepUnlessPassedOver lock skip
      | skip = Right Nothing <$ udRelease database lock
      | otherwise = pure (Right (Just lock))

-- | The first member of the build users' group whose lock is free, with
-- the lock, given the ids this process runs as and the group's name;
-- nothing while every member is taken; or, in upstream's words, why there
-- is none to take: the group is missing or has no members, a member names
-- no user, or the member a build would take is the user nova-nix runs as.
-- Members are tried in the order the group lists them, and each is looked
-- up only as far as the first free one, as upstream looks them up.  On
-- Linux the user keeps its supplementary groups, as upstream lets an
-- administrator give a build one such as @kvm@.
acquireBuildUser :: (Monad m, Eq ident) => UserDatabase m ident lock -> [ident] -> ByteString -> m (Either Text (Maybe (Member ident, lock)))
acquireBuildUser database ownUids group = do
  found <- udGroup database group
  case found of
    Nothing -> pure (Left (groupMissingMessage group))
    Just (_, []) -> pure (Left (groupEmptyMessage group))
    Just (gid, members) -> runExceptT (firstFree gid members)
  where
    inner action = ExceptT (Right <$> action)
    firstFree _ [] = pure Nothing
    firstFree gid (member : rest) = do
      entry <- inner (udUser database member)
      case entry of
        Nothing -> throwError ("the user '" <> shownName member <> "' in the group '" <> shownName group <> "' does not exist")
        Just (uid, primary) -> do
          locked <- ExceptT (udTryLock database uid)
          case locked of
            Nothing -> firstFree gid rest
            Just lock
              | uid `elem` ownUids -> do
                  inner (udRelease database lock)
                  throwError ("the Nix user should not be a member of '" <> shownName group <> "'")
              | otherwise -> do
                  groups <- inner (udGroups database member primary)
                  pure (Just (Member member uid gid (filter (/= gid) groups), lock))

-- | A name in a message, shown with any byte that is not UTF-8 replaced.
shownName :: ByteString -> Text
shownName = TE.decodeUtf8Lenient

-- | Why there is no group to take a build user from, in upstream's words.
groupMissingMessage :: ByteString -> Text
groupMissingMessage group = "the group '" <> shownName group <> "' specified in 'build-users-group' does not exist"

-- | Why there is no member of the group to take, in upstream's words.
groupEmptyMessage :: ByteString -> Text
groupEmptyMessage group = "the build users group '" <> shownName group <> "' has no members"

-- | The members of a build users' group that are build accounts of a pool,
-- in the group's order, given the accounts the password file holds a
-- password for: a name that is not a build account's ('parseSlotName'), or
-- is one of the other pool, or is one the file has no password for, is a
-- member of the group that is no slot, and a build neither takes it nor
-- fails for it.  A name that is not UTF-8 names no account.
poolMembers :: AccountPool -> [Slot] -> [ByteString] -> [ByteString]
poolMembers pool accounts = filter isSlot
  where
    slots = Set.fromList [slot | slot@(Slot owner _) <- accounts, owner == pool]
    isSlot name = either (const False) holdsPassword (TE.decodeUtf8' name)
    holdsPassword name = maybe False (`Set.member` slots) (parseSlotName name)

-- | The SID a slot's logon answered, given the account's name, the SID the
-- slot's lock was taken for and the one the logon gave: the logon's, when
-- they are the same account; and otherwise why the build is refused, since
-- an account renamed or made again while the build waited is another
-- account than the one whose lock is held.
checkLogonSid :: Text -> Sid -> Sid -> Either Text Sid
checkLogonSid account locked logged
  | logged == locked = Right logged
  | otherwise = Left ("the build account '" <> account <> "' logged on as " <> sidText logged <> ", not as " <> sidText locked <> ", the account whose slot was taken; it was renamed or made again while the build waited")

-- | The line a build waiting for a free build user says once, in
-- upstream's words, given the @.drv@ path.
waitingForBuildUserMessage :: Text -> Text
waitingForBuildUserMessage drvPath = "waiting for a free build user ID for '" <> drvPath <> "'"

-- | How long a wait on something another process holds goes before it
-- looks again: upstream's default @poll-interval@, five seconds.  A build
-- waiting for a free build user waits this long, and so does a daemon's
-- collection waiting for the other processes that have the store open.
pollIntervalMicros :: Int
pollIntervalMicros = 5 * 1000000

-- | Run an action as whom builds run as, given the @.drv@ path the build
-- is of: with no build users, as the user nova-nix runs as ('Nothing');
-- otherwise as a free member of the build users' group, taken
-- ('acquireBuildUser') and given back when the action ends, however it
-- ends.  While every member is taken the build says so once
-- ('waitingForBuildUserMessage') and looks again at upstream's default
-- @poll-interval@, since a member another process gives back announces
-- nothing.  'Left' is why there is no member to take, a process that is
-- not root, or on Windows one that cannot start a process as another
-- account, among the reasons, whatever privilege 'buildUsersFor' was told
-- of; on Windows it is also why the slot's account cannot be logged on,
-- which fails the build and tries no other slot.  On Windows the action's
-- result says whether the slot was refused before anything ran in it, by
-- the function given: the slot is then set aside ('quarantineSlot') and the
-- action is run again in the next free one, so a slot whose account has a
-- process running does not fail every build; where the slot cannot be set
-- aside the result is the build's.  The same is done for a slot whose
-- account has another logon session than the build's when the build is
-- about to start.  A slot is also refused where the machine's COM limits do
-- not keep the group from asking COM to start a server, or, for a build
-- that is not fixed-output, the filters that keep the group off the
-- network are not in place, or the store was not handed to the service
-- ('buildUsersRefusal'), which fails the build and leaves the slot.  The
-- slot's account is logged on with a container of the build's own where the
-- build runs in one ('SlotContainment').  A slot whose account is locked out
-- is passed over for this build alone, and the build fails when every slot
-- is.  However the action ends, returned or threw, the logon's sessions are
-- checked and the slot is set aside if a process or another session of the
-- account was found, or made to wait for the build's own session where no
-- process holds it ('endSlotLogon'), with asynchronous exceptions masked.
-- POSIX has no slots to refuse.
withBuildUser :: Logger -> BuildUsers -> SlotContainment -> Text -> (a -> Maybe Text) -> (Maybe BuildUser -> IO a) -> IO (Either Text a)

-- | Kill every process of a build user, as upstream kills them before and
-- after a build, from a child of this process that is that user, so the
-- kill reaches the user's processes alone.  'Left' is why it could not, in
-- upstream's words.  On Windows it succeeds and does nothing: the sandbox
-- helper ends every process of the slot's account before it starts the
-- builder and after the build, and the slot stays taken, by its lock,
-- until the build has ended.
killBuildUser :: BuildUser -> IO (Either Text ())

-- | Why a build cannot run as a build account, or 'Nothing' where builds are
-- not run as build accounts or they can: the machine's COM limits do not
-- keep the build accounts' group from asking COM to start a server
-- ('Nix.Daemon.BuildAccounts.comLimitsRefusal'), the filters that keep the
-- group of the builds that are not fixed-output off the network are not in
-- place ('Nix.Daemon.NetworkRule.networkRuleRefusal'), or the store's
-- directory lacks what the install gives it for the group and the builds'
-- containers ('Nix.Store.Access.storeSlotsRefusal').  It is what a daemon
-- says as it starts, which 'withBuildUser' enforces by refusing a build as
-- a slot, each time one is to be logged on.  The group's lookup that fails
-- is a refusal that says so.  POSIX has no COM limits and no slots, and
-- refuses nothing.
buildUsersRefusal :: BuildUsers -> IO (Maybe Text)

-- | Give a file or directory nova-nix made for a build to its build user,
-- as upstream gives a build its directory and the files it writes there.
-- On Windows it does nothing: a file made in the slot's build directory
-- ('giveBuildDirToBuildUser') takes the access that directory passes down.
giveToBuildUser :: BuildUser -> FilePath -> IO ()

-- | Give a build's own directory, empty, to its build user: as
-- 'giveToBuildUser' does on POSIX; on Windows it replaces the directory's
-- access list with the slot's ('Nix.Store.Access.giveSlotDirectory').
giveBuildDirToBuildUser :: BuildUser -> FilePath -> IO ()

-- | Log a slot's account on for one build, given the password file, what
-- the build runs in besides the slot ('SlotContainment') and the member of
-- the build accounts' group, with asynchronous exceptions masked by the
-- caller, so that the tokens the logon makes are closed on every path: the
-- account's password, read from the password file now and not kept, its
-- batch logon, its token, and for a contained build the token of a
-- container of the build's own, with the capabilities its network gives it
-- ('containerCapabilities').  A logon that fails, or that gives
-- another account than the one the slot's lock was taken for
-- ('checkLogonSid'), fails the build, naming the account and the reason,
-- and no other slot is tried.  Windows only: 'Left' is why it could not.
logOn :: FilePath -> SlotContainment -> Member Sid -> IO (Either Text SlotLogon)

-- | Give the sandbox helper the slot's primary token, or its container's
-- where the build runs in one, and the handle of its lock, given the
-- helper's process, and answer the value of the token's handle in the
-- helper, which the plan names.  The helper must be
-- running and must not yet have read its plan; a helper that ends first
-- takes both handles with it.  Windows only: 'Left' is why it could not.
handOverSlot :: BuildUser -> Proc.ProcessHandle -> IO (Either Text Word32)

-- | End a slot's logon once the sandbox helper that was given its token has
-- ended and its post-build sweep with it.  A token that was handed over
-- ('handOverSlot') is checked: the account is logged on a second time,
-- before the build's token is closed, and that logon must be told the
-- build's own session is the account's, as the check of the others depends
-- on it; the build's token is closed and its session is to end; and the
-- second logon is to find no session of the account but the build's and its
-- own, and is closed and its session waited for too.  A session the system
-- still lists after a wait is held by something the build's job did not
-- hold.  Where the processes of the account that can be ended are swept and
-- one is found, or cannot be ended or listed, it is a process the build
-- started outside its job: 'Left' names the session, for the caller to fail
-- the build, which is to do so before it registers anything, and the slot is
-- set aside when it is released.  Where none is found the build's own
-- session is held by something the service did not find, which is a
-- process it cannot open or Windows itself, which keeps a session for
-- minutes after a large build: the answer is 'SlotWaits', the build stands,
-- its outputs are registered from a copy, and the slot waits for the
-- session, which is recorded in the pool ("Nix.Builder.SlotWait") before this
-- answers, so the pool passes over the slot until the system no longer lists
-- it.  Another session of the account sets the slot aside, as does a process
-- of it, when the slot is released; a system that could not be asked, or a
-- second logon whose own session is still listed, fails the build and leaves
-- the slot in the pool for the next build's check of the account's
-- sessions.  A token never
-- handed over is closed and nothing is asked, since only the service held
-- it.  The checks run once: a later call, and the release of the slot when
-- 'withBuildUser' ends, which runs them if the build did not, answer what
-- the first found.  A slot set aside ('quarantineSlot') is the answer too,
-- with no wait.  They are uninterruptible, and bounded by
-- 'Nix.Builder.LogonSession.logonSessionEndSeconds' for each session asked
-- about.  The token's handle is closed at most once, here or when
-- 'withBuildUser' ends, whichever is first.  Windows only: POSIX has no
-- sessions and succeeds.
endSlotLogon :: BuildUser -> IO (Either Text SlotEnd)

-- | The system's clock now and when the machine started by it, which is the
-- clock less how long the machine has run.  An identifier of a logon session
-- is unique only until the machine restarts, so a wait recorded before it
-- started names another session's identifier by now
-- ('Nix.Builder.SlotWait.judgeWait').  Windows only: POSIX has no sessions
-- and no wait, and answers the time now as when the machine started.
currentMoment :: IO Moment

-- | Duplicate a slot's token into a process this one started, not
-- inheritable, and answer its value there, which is meaningless here.
-- Windows only: 'Left' is why it could not.
duplicateToken :: Proc.ProcessHandle -> SlotToken -> IO (Either Text Word32)

-- | Duplicate a slot's lock into a process this one started, as
-- 'duplicateToken' does a token.
duplicateLock :: Proc.ProcessHandle -> SlotLock -> IO (Either Text Word32)

-- | Run a builder as a build user, outside any sandbox, given the logger
-- its lines go to ('streamBuildLog'), the limits it runs under
-- ("Nix.Builder.Timeout"), its protections ("Nix.Builder.Protection"), the
-- user, the program, its arguments, its environment as @NAME=VALUE@
-- entries, and the directory it starts in.  It is started and ended as
-- 'runAsInvoker' starts and ends one, with the user's uid, the build users'
-- group and the user's supplementary groups, set between the fork and the
-- exec.  The processes it leaves outside its process group are the
-- caller's to kill ('killBuildUser').
runAsBuildUser :: Logger -> BuildTimeouts -> Protections -> BuildUser -> FilePath -> [String] -> [ByteString] -> FilePath -> IO (Either Text BuilderExit)

-- | Run a builder outside any sandbox as the user nova-nix runs as, given
-- what 'runAsBuildUser' is given but the user, as upstream runs one.  The
-- program is executed by its path, with no search of @PATH@, and gets its
-- base name as its first argument.  It leads a session of its own, so it
-- has no controlling terminal and its process group holds what it starts;
-- it has @\/dev\/null@, open to read and write, as its standard input,
-- and writes its standard output and error to one pipe, the build log,
-- with every other descriptor of this process closed; and its core limit
-- is set as upstream's child sets it, a soft limit of 0 and no hard limit,
-- which a process that is not root is refused where its hard limit is
-- finite, keeping its soft limit.  Once the log ends, or when an
-- interrupt comes, every process left in its group is sent SIGKILL and
-- the builder is reaped, as upstream takes a builder's status, so a
-- builder that closed its log and ran on ends on SIGKILL.  So does one
-- that runs past a limit, as upstream's worker kills one.  Answers how it
-- exited, a signal as the process library reports one (the signal's
-- number, negated), the limit it ran past, or why its setup failed, in
-- upstream's words for each step; a program that could not be executed
-- is, as upstream's, a line in the build log and an exit of 1.  Linux and
-- macOS only.
runAsInvoker :: Logger -> BuildTimeouts -> Protections -> FilePath -> [String] -> [ByteString] -> FilePath -> IO (Either Text BuilderExit)

-- | Open a store's directory to the build users, as upstream opens it
-- when it runs as root with build users: owned by root and their group,
-- with mode 1775, so a builder can write its outputs there and remove none
-- but its own.  A directory already so is left as it is.
openStoreToBuildUsers :: FilePath -> BuildUser -> IO ()

-- | The first of a directory and its ancestors, read without following a
-- symlink, whose mode lets every user write it, which on Linux every
-- symlink's does; nothing when there is none.  Upstream refuses to build
-- as a build user in a directory below one, since any user could replace
-- the build's directory there.
worldWritableAncestor :: FilePath -> IO (Maybe FilePath)

-- | Upstream's refusal of a build directory below a directory every user
-- may write.
worldWritableMessage :: FilePath -> Text
worldWritableMessage path = "Path \"" <> T.pack path <> "\" is world-writable or a symlink. That's not allowed for security."

-- | The system's description of the signal with this number, as upstream
-- words a process a signal ended.  Windows has no signals, and describes
-- none.
signalDescription :: Int -> IO Text

-- | The ids of the user nova-nix runs as: its real uid and gid.  Windows
-- has none, and answers zero for each.
invokingUserIds :: IO (Word32, Word32)

#if defined(mingw32_HOST_OS)

-- | Why there is no member of the group to take where it has members and
-- none is a build account: a member is one only if the password file the
-- install wrote holds a password for it ('poolMembers').
groupNoSlotsMessage :: ByteString -> Text
groupNoSlotsMessage group = "the build users group '" <> shownName group <> "' has members, but none is a build account the password file holds a password for"


withBuildUser logger users containment drvPath refusal action = case users of
  NoBuildUsers -> Right <$> action Nothing
  BuildUsersOf accounts group pool -> do
    privilege <- processPrivilege
    case privilege of
      CanStartAsAccount -> takeSlot logger accounts group pool containment drvPath refusal action
      _ -> pure (Left ("builds run as the members of '" <> shownName group <> "' only for a process that can start one as another account, and this process cannot"))

-- | Run an action in the first free slot of the group, making the pool
-- where it is missing and waiting while every slot is taken.  The account
-- is logged on with asynchronous exceptions masked, and the action runs
-- with the state the caller's had, so neither the token nor the lock
-- outlives the call however it ends: once the action has ended, returned
-- or thrown, the slot is released ('releaseSlot') with the exceptions
-- masked again.  A slot found set aside once its lock is held is passed
-- over ('skippingPassedOver'), and so is one that waits for the logon
-- session of its last build to end, which is not set aside until the session
-- has outlasted its limit ('slotPassedOver'), one whose account has another
-- logon session than the build's, which is set aside, and one the action's
-- result says was refused ('withBuildUser'); one whose account is locked
-- out is passed over for this call alone.
takeSlot :: Logger -> AccountPool -> ByteString -> FilePath -> SlotContainment -> Text -> (a -> Maybe Text) -> (Maybe BuildUser -> IO a) -> IO (Either Text a)
takeSlot logger accounts group pool containment drvPath refusal action = do
  prepared <- try (createPool pool *> ownSid)
  case prepared of
    Left problem -> pure (Left (slotFailure problem))
    Right own -> attempt own False []
  where
    passwordFile = passwordFileIn pool
    attempt own announced lockedOut = mask $ \restore -> do
      found <- try (acquireBuildUser (skippingPassedOver (slotPassedOver logger pool) (slotDatabase accounts pool passwordFile lockedOut)) [own] group)
      case found of
        Left (problem :: IOException) -> pure (Left (withWayOut (slotFailure problem)))
        Right (Left reason) -> pure (Left (withWayOut reason))
        Right (Right (Just (member, lock))) -> do
          ran <- inSlot restore member lock `finally` closeLock lock
          case ran of
            SlotRan result -> pure result
            SlotPassedOver -> restore (attempt own announced lockedOut)
            SlotLockedOut -> restore (attempt own announced (memberAccount member : lockedOut))
        Right (Right Nothing) -> restore $ do
          unless announced (logMessage logger (waitingForBuildUserMessage drvPath))
          threadDelay pollIntervalMicros
          attempt own True lockedOut
    inSlot restore member lock = do
      refused <- slotRefusal accounts (poolStoreDirectory pool) (memberGid member)
      maybe (loggedOn restore member lock) (pure . SlotRan . Left) refused
    -- A logon that fails because the account is locked out says nothing
    -- of the slot, and trying every other slot, as a wrong password would
    -- be, adds no failed logon to an account that is not locked out.
    loggedOn restore member lock = do
      logged <- attemptLogon passwordFile containment member
      case logged of
        Left (AccountLockedOut reason) -> SlotLockedOut <$ logWarning logger (lockedOutMessage reason)
        Left (LogonRefused reason) -> pure (SlotRan (Left reason))
        Right logon -> do
          user <- slotUserOf member logon lock pool
          inLogon restore user `finally` releaseSlot logger user
    -- The account's other logon sessions are asked about before the build
    -- starts: another one is a process that outlived an earlier build or a
    -- restart of this service, and its slot is set aside, as one the helper
    -- finds a process in is.  Where the system cannot be asked the build
    -- fails and the slot stays, as it does where the helper cannot list the
    -- processes.
    inLogon restore user = do
      before <- awaitAbsent (otherLogon user) (threadDelay sessionPollMicros)
      case before of
        Left reason -> pure (SlotRan (Left reason))
        Right (Just other) -> let reason = otherLogonBeforeMessage (memberUid (slotMember user)) other in passOver user (Left reason) reason
        Right Nothing -> do
          result <- restore (action (Just user))
          case refusal result of
            Nothing -> pure (SlotRan (Right result))
            Just reason -> passOver user (Right result) reason
    -- Set the slot aside and take the next, or give the outcome given where
    -- it cannot be set aside.
    passOver user outcome reason = do
      marked <- quarantineSlot user reason
      either (\problem -> SlotRan outcome <$ logWarning logger problem) (const (pure SlotPassedOver)) marked
    withWayOut reason
      | reason `elem` [groupMissingMessage group, groupEmptyMessage group, groupNoSlotsMessage group] = namingPool reason <> "; " <> wayOut
      | otherwise = reason
    -- The group of fixed-output builds is not the one @build-users-group@
    -- names, so the refusal for its absence does not say it is.
    namingPool reason = case accounts of
      FixedOutputPool | reason == groupMissingMessage group -> fixedOutputGroupMissingMessage group
      _ -> reason

-- | Whether the slot of the account with the SID given is to be passed over
-- once its lock is held: it is set aside, or it waits for the logon session
-- of its last build to end, which 'settleWait' finds, given the pool's
-- directory.  A wait that has outlasted its limit sets the slot aside there
-- ('quarantineAccount'), which is said in the log.  'Left' is why the slot
-- cannot be told, which fails the choice, as a build that cannot be told
-- whether its slot is shared fails.
slotPassedOver :: Logger -> FilePath -> Sid -> IO (Either Text Bool)
slotPassedOver logger pool account = slotSetAside pool account >>= passedOver
  where
    passedOver aside
      | aside = pure (Right True)
      | otherwise = settled
    settled = settleWait pool account sessionListed (quarantineAccount pool account) currentMoment >>= traverse passes
    passes standing = case standing of
      NotWaiting -> pure False
      WaitingFor _ -> pure True
      SetAsideFor session -> True <$ logWarning logger (waitedTooLongMessage account session)

-- | What taking a slot and running in it came to.
data SlotTry a
  = -- | The action ran, or the build is refused for a reason that is no slot's:
    -- this is the result.
    SlotRan !(Either Text a)
  | -- | The slot was set aside, so the next one is taken.
    SlotPassedOver
  | -- | The slot's account is locked out, so the next one is taken, and
    -- this one is not asked for again by this call.
    SlotLockedOut

-- | Why a build is refused as a build account of the pool and of the group
-- with the SID given, whatever the slot: the machine's COM limits do not
-- deny the group, the pool is the one that runs the builds that are not
-- fixed-output and the filters that keep its group off the network are not
-- in place ('networkRuleRefusal'), or the directory of the store given was
-- not handed to the service.  Each is asked about in that order, and only
-- until one refuses.
slotRefusal :: AccountPool -> FilePath -> Sid -> IO (Maybe Text)
slotRefusal accounts store group =
  firstRefusal
    [ comLimitsRefusal group,
      networkRefusal accounts group,
      storeSlotsRefusal group store
    ]

-- | The first refusal the checks give, asking each in turn and none after
-- one refuses.
firstRefusal :: [IO (Maybe Text)] -> IO (Maybe Text)
firstRefusal = foldr (\check rest -> check >>= maybe rest (pure . Just)) (pure Nothing)

-- | Why the pool's builds may not run, for want of the network rule: the
-- pool that runs the builds that are not fixed-output needs the filters
-- that keep its group off the network, and the pool that runs the
-- fixed-output builds, which reach the network, none.
networkRefusal :: AccountPool -> Sid -> IO (Maybe Text)
networkRefusal accounts group = case accounts of
  OrdinaryPool -> networkRuleRefusal group
  FixedOutputPool -> pure Nothing

-- | The directory of the store whose state directory holds a user pool: the
-- pool is @userpool@ in the store's state directory, which is a directory
-- of the store's own ('userPoolDir'), and the pool of a build user a Windows
-- service takes is always one.
poolStoreDirectory :: FilePath -> FilePath
poolStoreDirectory = takeDirectory . takeDirectory

-- | What the log says of a build account that is locked out and passed over.
lockedOutMessage :: Text -> Text
lockedOutMessage reason = reason <> "; the slot is passed over for this build and stays in the pool, and an administrator unlocks the account, or the machine's lockout policy does after its duration"

-- | Why there is no group of fixed-output builds to take a build account
-- from, which the install makes beside the group of the other builds.
fixedOutputGroupMissingMessage :: ByteString -> Text
fixedOutputGroupMissingMessage group = "the group '" <> shownName group <> "' of the build accounts of fixed-output builds does not exist"

-- | What a refusal for a group of a pool with no build account to take,
-- because it is missing, empty or holds none, adds: that this process holds
-- the privileges that start a build as another account, which is why it
-- takes a build account, and the command that makes the accounts and the
-- groups that hold them.  No group at all would build as this process's own
-- account, which owns the store, so the refusal does not offer it.
wayOut :: Text
wayOut = "this process holds SeAssignPrimaryTokenPrivilege and SeIncreaseQuotaPrivilege, so it builds as a build account; 'nova-nix daemon install' makes the build accounts and the groups that hold them"

-- | The file of the build accounts' passwords, which the pool's directory
-- is beside: both are in the store's state directory.
passwordFileIn :: FilePath -> FilePath
passwordFileIn pool = takeDirectory pool </> passwordFileName

-- | Make the user pool's directory where it is missing, open to the
-- service, SYSTEM and Administrators alone, so that no slot can open a
-- lock file and hold it.  Its parent, the store's state directory, exists.
createPool :: FilePath -> IO ()
createPool pool = do
  created <- try (createDirectoryWith PoolAccess pool)
  case created of
    Left problem | not (isAlreadyExistsError problem) -> ioError problem
    _ -> pure ()

-- | The pool, as the system's accounts and the lock files in the pool's
-- directory give it, given which accounts it holds and the password file
-- whose accounts are its slots.
-- A member's lock file is named by its SID and opened with no sharing
-- ('lockOpen'), so a holder in any process excludes the next.  A user is
-- its own primary group: Windows has none, and a build slot keeps no group
-- but the build accounts'.  A password file that cannot be read fails the
-- choice, with the reason.
slotDatabase :: AccountPool -> FilePath -> FilePath -> [ByteString] -> UserDatabase IO Sid SlotLock
slotDatabase accounts pool passwordFile lockedOut =
  UserDatabase
    { udGroup = slotGroup accounts pool passwordFile lockedOut,
      udUser = fmap (fmap (\sid -> (sid, sid))) . accountSid,
      udGroups = \_ _ -> pure [],
      udTryLock = lockOpen pool,
      udRelease = closeLock
    }

-- | A group's SID and its members that are slots ('poolMembers') and not
-- set aside ('quarantineSlot') or locked out, given the names of the
-- accounts a build found locked out, or 'Nothing' for a name that is no
-- local group.  A group with members of which none is a slot is refused,
-- with 'groupNoSlotsMessage', and so is one whose slots are all set aside,
-- with 'allSetAsideMessage', or all set aside or locked out, with
-- 'allUnavailableMessage', where a group with no members at all is the
-- choice's to refuse ('groupEmptyMessage').
slotGroup :: AccountPool -> FilePath -> FilePath -> [ByteString] -> ByteString -> IO (Maybe (Sid, [ByteString]))
slotGroup accounts pool passwordFile lockedOut name = do
  found <- localGroup name
  for found $ \(sid, members) -> do
    held <- readPasswordFile passwordFile
    slots <- either (ioError . userError . T.unpack) (\entries -> pure (poolMembers accounts (map fst entries) members)) held
    when (null slots && not (null members)) (ioError (userError (T.unpack (groupNoSlotsMessage name))))
    kept <- filterM (fmap not . accountSetAside pool) slots
    let available = filter (`notElem` lockedOut) kept
    when (null kept && not (null slots)) (ioError (userError (T.unpack (allSetAsideMessage name pool))))
    when (null available && not (null kept)) (ioError (userError (T.unpack (allUnavailableMessage name lockedOut))))
    pure (sid, available)

-- | Why a build is refused where every build account that is not set aside
-- is locked out, given the group's name and the names of the accounts that
-- were.
allUnavailableMessage :: ByteString -> [ByteString] -> Text
allUnavailableMessage group lockedOut = "every build account of the group '" <> shownName group <> "' that is not set aside is locked out (" <> T.intercalate ", " (map shownName lockedOut) <> "): a lockout ends by itself where the machine's policy gives it a duration, and an administrator ends it otherwise"

-- | Whether a slot, given its account's name, is set aside.  A name that
-- names no account is not: the choice refuses it, saying so.
accountSetAside :: FilePath -> ByteString -> IO Bool
accountSetAside pool account = accountSid account >>= maybe (pure False) (slotSetAside pool)

-- | A name Windows is given, from the bytes a setting or a group's member
-- list holds: its UTF-8 text.  A name that is not UTF-8 names no account
-- there and is refused, not changed to one that is.
windowsName :: ByteString -> IO Text
windowsName bytes = either (const (ioError (userError ("the name '" <> T.unpack (shownName bytes) <> "' is not UTF-8, which Windows names are")))) pure (TE.decodeUtf8' bytes)

-- | A local group's SID and the names of its members, in the order
-- Windows lists them, or 'Nothing' for a name that is no local group.
localGroup :: ByteString -> IO (Maybe (Sid, [ByteString]))
localGroup name = do
  text <- windowsName name
  withCWString (T.unpack text) $ \cName -> do
    found <- alloca $ \sidOut -> alloca $ \failedOut -> do
      code <- c_nn_local_group_sid cName sidOut failedOut
      when (code /= 0) (failure failedOut code)
      takeSid =<< peek sidOut
    case found of
      Nothing -> pure Nothing
      Just sid -> do
        names <- alloca $ \namesOut -> alloca $ \failedOut -> do
          code <- c_nn_slot_members cName namesOut failedOut
          when (code /= 0) (failure failedOut code)
          pointer <- peek namesOut
          if pointer == nullPtr then pure [] else peekMultiString pointer <* localFree pointer
        pure (Just (sid, map (TE.encodeUtf8 . T.pack) names))

-- | The SID of the local user a name names, or 'Nothing' for a name that
-- names none on this machine.
accountSid :: ByteString -> IO (Maybe Sid)
accountSid name = do
  text <- windowsName name
  withCWString (T.unpack text) $ \cName -> alloca $ \sidOut -> alloca $ \failedOut -> do
    code <- c_nn_account_sid cName userAccount sidOut failedOut
    when (code /= 0) (failure failedOut code)
    takeSid =<< peek sidOut

-- | The SID, in string form, that a call gave and that is released, or
-- 'Nothing' where it gave none.
takeSid :: CWString -> IO (Maybe Sid)
takeSid pointer
  | pointer == nullPtr = pure Nothing
  | otherwise = do
      text <- T.pack <$> peekCWString pointer
      void (localFree pointer)
      maybe (ioError (userError ("Windows gave a SID that is not one: " <> show text))) (pure . Just) (sidFromText text)

-- | The user this process runs as.
ownSid :: IO Sid
ownSid = alloca $ \sidOut -> alloca $ \failedOut -> do
  code <- c_nn_token_user_sid sidOut failedOut
  when (code /= 0) (failure failedOut code)
  found <- takeSid =<< peek sidOut
  maybe (ioError (userError "Windows gave no user for this process's token")) pure found

-- | The strings of a multi-string: each ends with a NUL and the list with
-- another.
peekMultiString :: CWString -> IO [String]
peekMultiString pointer = do
  units <- lengthArray0 0 pointer
  if units == 0
    then pure []
    else do
      entry <- peekCWStringLen (pointer, units)
      (entry :) <$> peekMultiString (advancePtr pointer (units + 1))

-- | Take the lock on a slot's file in the pool, named by the account's
-- SID: 'Nothing' where another handle to the file holds it.  'Left' is why
-- the file cannot be opened.
lockOpen :: FilePath -> Sid -> IO (Either Text (Maybe SlotLock))
lockOpen pool sid = do
  let file = pool </> T.unpack (sidText sid)
  target <- win32FilePath file
  withCWString target $ \cTarget -> alloca $ \lockOut -> alloca $ \failedOut -> do
    code <- c_nn_slot_lock_open cTarget lockOut failedOut
    case code of
      0 -> Right . Just . SlotLock <$> peek lockOut
      _
        | code == errorSharingViolation -> pure (Right Nothing)
        | otherwise -> do
            reason <- failureReason failedOut code
            pure (Left ("opening user lock \"" <> T.pack file <> "\": " <> reason))

-- | Close a lock's handle, which gives the slot back unless the sandbox
-- helper's copy of it is still open.
closeLock :: SlotLock -> IO ()
closeLock (SlotLock handle) = closeHandle handle

-- | Close a slot's token.
closeToken :: SlotToken -> IO ()
closeToken (SlotToken handle) = closeHandle handle

-- | Close the tokens a build user holds, its logon's and its container's,
-- once: each reference is emptied first, so a second call, or one that
-- races the first, closes nothing.
closeSlotToken :: BuildUser -> IO ()
closeSlotToken user = mask_ $ do
  held <- atomicModifyIORef' (slotToken user) (\token -> (Nothing, token))
  contained <- atomicModifyIORef' (slotContainerToken user) (\token -> (Nothing, token))
  for_ held closeToken
  for_ contained closeToken

endSlotLogon user = endingResult <$> recordedEnding user

-- | How the slot's logon ended: what the first call found, or the checks of
-- a first call, which are made once, uninterruptibly.
recordedEnding :: BuildUser -> IO LogonEnding
recordedEnding user = uninterruptibleMask_ $ do
  recorded <- readIORef (slotEnded user)
  case recorded of
    Just ending -> pure ending
    Nothing -> do
      ending <- logonEnding user
      atomicModifyIORef' (slotEnded user) (const (Just ending, ()))
      pure ending

-- | The checks 'endSlotLogon' makes, once.  A token that was never handed
-- to another process is closed, and nothing is asked.  Otherwise the account
-- is logged on a second time while the build's token is still held, and that
-- logon is asked whether the build's own session is the account's, which
-- the question about other sessions depends on and which fails the check
-- where the system does not say so.  The build's token is then closed and
-- its session waited for.  Where it is still listed, the processes of the
-- account that the service can open are swept: one found fails the build,
-- and where none is, the build goes on to the question about other
-- sessions with its own session still listed.  That is asked of the
-- second logon, for any session of the account besides the build's and the
-- second logon's own, and the second logon is then closed and its session
-- waited for.  A session of the account that a process starts after the
-- build's token is closed is found by the second logon, which asks after the
-- build's session is gone or found held by no process.  What the answers say
-- is for 'decideEnding' to say ('settledEnding').
logonEnding :: BuildUser -> IO LogonEnding
logonEnding user = do
  handed <- readIORef (slotHandedOver user)
  if handed then checkedEnding user else LogonEnded <$ closeSlotToken user

-- | 'logonEnding' for a token that was handed over.
checkedEnding :: BuildUser -> IO LogonEnding
checkedEnding user = do
  logged <- logOn (passwordFileIn (slotPool user)) Uncontained (slotMember user)
  ending <- case logged of
    Left reason -> pure (Unanswered (secondLogonFailedMessage reason))
    Right second -> withClosableToken (logonToken second) (checkedBy second)
  closeSlotToken user
  settledEnding user ending
  where
    account = memberUid (slotMember user)
    build = slotSession user
    pause = threadDelay sessionPollMicros
    checkedBy :: SlotLogon -> IO () -> IO Ending
    checkedBy second closeSecond = do
      sees <- sessionOf (logonToken second) build account
      case sees of
        Left reason -> pure (Unanswered (sessionLookupFailedMessage reason))
        Right False -> pure (Unanswered sessionNotToldMessage)
        Right True -> do
          closeSlotToken user
          remains <- awaitAbsent (sessionListed build) pause
          decideEnding <$> findings second closeSecond remains
    findings :: SlotLogon -> IO () -> Either Text (Maybe LogonSession) -> IO Findings
    findings second closeSecond remains = case remains of
      Left reason -> pure (BuildUnanswered reason)
      Right Nothing -> BuildChecked <$> sessionsBesides second closeSecond Nothing
      Right (Just session) -> do
        Swept ended unended <- endSlotProcesses account
        case (unended, ended) of
          (Just reason, _) -> pure (BuildHeld session reason)
          (Nothing, 0) -> BuildChecked <$> sessionsBesides second closeSecond (Just session)
          (Nothing, _) -> pure (BuildHeld session (processesEndedMessage ended))
    sessionsBesides :: SlotLogon -> IO () -> Maybe LogonSession -> IO Sessions
    sessionsBesides second closeSecond remaining = do
      others <- awaitAbsent (otherLogonIn account (logonToken second) (logonSession second) build) pause
      closeSecond
      lingers <- awaitAbsent (sessionListed (logonSession second)) pause
      pure (Sessions remaining others lingers)

-- | What the checks after a build came to, as the slot's logon ends: a slot
-- whose build stands and whose session remains is recorded as waiting for it,
-- in the pool, and a build is not trusted where that cannot be.
settledEnding :: BuildUser -> Ending -> IO LogonEnding
settledEnding user ending = case ending of
  NothingLeft -> pure LogonEnded
  BuildSessionRemains session -> do
    listed <- sessionListed session
    case listed of
      Left reason -> pure (LogonUnsure (sessionLookupFailedMessage reason))
      -- The session ended since the last asking: nothing holds it.
      Right Nothing -> pure LogonEnded
      Right (Just _) -> do
        Moment since boot <- currentMoment
        recorded <- recordWait (slotPool user) account (SlotWait session since boot)
        pure (either (LogonUnsure . waitNotRecordedMessage account session) (const (LogonWaits session)) recorded)
  Unanswered reason -> pure (LogonUnsure reason)
  HeldByProcess session reason -> pure (LogonFound (sessionHeldMessage account session reason))
  AnotherSession session -> pure (LogonFound (otherLogonAfterMessage account session))
  SecondRemains session -> pure (LogonUnsure (secondSessionRemainsMessage account session))
  where
    account = memberUid (slotMember user)

-- | The system's clock, in whole seconds since 1970, which a slot's wait is
-- measured by since it must mean the same after a restart of the service.
secondsNow :: IO Int64
secondsNow = floor <$> getPOSIXTime

currentMoment = do
  now <- secondsNow
  uptimeMilliseconds <- c_nn_slot_uptime_milliseconds
  -- A thousandth of a 'Word64' fits an 'Int64'.
  let uptimeSeconds = fromIntegral (uptimeMilliseconds `div` millisecondsPerSecond)
  pure (Moment now (now - uptimeSeconds))
  where
    millisecondsPerSecond = 1000

-- | Run an action given a way to close a token it holds, which closes it
-- once however many times it is called, and once more after the action if
-- it has not: a handle closed twice could be another's by then.
withClosableToken :: SlotToken -> (IO () -> IO a) -> IO a
withClosableToken token use = do
  held <- newIORef (Just token)
  let close = mask_ (atomicModifyIORef' held (\kept -> (Nothing, kept)) >>= traverse_ closeToken)
  use close `finally` close

-- | End a slot's hold on its logon when its build is over, however it
-- ended: the checks of its sessions run if the build did not run them
-- ('endSlotLogon'), the slot is set aside where they found another
-- session of the account ('quarantineSlot'), and the token is closed.  The
-- whole release is uninterruptible and every wait in it is bounded
-- ('Nix.Builder.LogonSession.slotReleaseSeconds'), so a build that was
-- stopped, or whose lease on the slot was lost, or that threw, leaves
-- nothing the next build can run in.
releaseSlot :: Logger -> BuildUser -> IO ()
releaseSlot logger user = uninterruptibleMask_ $ (recordedEnding user >>= setAside) `finally` closeSlotToken user
  where
    setAside ending = case ending of
      LogonFound reason -> quarantineSlot user reason >>= either (logWarning logger) pure
      _ -> pure ()

-- | A slot's user once it is logged on: its logon's token held, never handed
-- over, and nothing yet said of how the logon ends.
slotUserOf :: Member Sid -> SlotLogon -> SlotLock -> FilePath -> IO BuildUser
slotUserOf member logon lock pool = do
  held <- newIORef (Just (logonToken logon))
  contained <- newIORef (containerToken <$> logonContainer logon)
  handed <- newIORef False
  ended <- newIORef Nothing
  pure (BuildUser member held (logonSid logon) (containerSid <$> logonContainer logon) contained (logonSession logon) lock pool handed ended)

-- | What a slot is set aside for when a process of its account outlived the
-- build and holds the build's own logon session, given the account's SID, the
-- session and what the sweep found of the processes.
sessionHeldMessage :: Sid -> LogonSession -> Text -> Text
sessionHeldMessage account session found =
  "the logon session " <> sessionText session <> " of the build account " <> sidText account <> " was still listed " <> secondsWaited <> " after the build ended, and a process of the account outlived the build: " <> found

-- | What a slot is set aside for when its account has another logon
-- session than the build's before the build starts, given the account's
-- SID and that session.
otherLogonBeforeMessage :: Sid -> LogonSession -> Text
otherLogonBeforeMessage account session =
  "the build account " <> sidText account <> " has the logon session " <> sessionText session <> " besides the build's before a build started in it, which the system still listed " <> secondsWaited <> " after the build account was logged on, so a process of the account outlived an earlier build or a restart of the service"

-- | What a build fails with when the account has a session besides the
-- build's own and the second logon's that asked, given the account's SID and
-- that session.  The slot is set aside.
otherLogonAfterMessage :: Sid -> LogonSession -> Text
otherLogonAfterMessage account session =
  "the build account " <> sidText account <> " has the logon session " <> sessionText session <> " besides the build's own after the build ended, which the system still listed " <> secondsWaited <> " after, so a process that was started in a logon of its own, or a copy of that logon's token, outlived the build"

-- | What a build fails with when the second logon's own session is still
-- listed after its token was closed, given the account's SID and the
-- session.  The slot stays in the pool, and the next build to take it finds
-- the session among the account's other sessions.
secondSessionRemainsMessage :: Sid -> LogonSession -> Text
secondSessionRemainsMessage account session =
  "the logon session " <> sessionText session <> " that asked about the sessions of the build account " <> sidText account <> " was still listed " <> secondsWaited <> " after its token was closed, so a copy of the token is held; the slot stays in the pool, and the next build to take it sets it aside if the session is still listed"

-- | What a build fails with when the account cannot be logged on a second
-- time to ask about its sessions, given why.
secondLogonFailedMessage :: Text -> Text
secondLogonFailedMessage reason = "the build account could not be logged on a second time to ask whether the build left a logon session of its own, so the build is not trusted: " <> reason

-- | What a build fails with when the system cannot be asked about the
-- account's sessions, given why.
sessionLookupFailedMessage :: Text -> Text
sessionLookupFailedMessage reason = "the system could not be asked which logon sessions the build account has, so the build is not trusted: " <> reason

-- | What a build fails with when the system does not tell a second logon of
-- the account that the build's own session is the account's, which every
-- answer about its other sessions depends on.
sessionNotToldMessage :: Text
sessionNotToldMessage = "the system does not tell a second logon of the build account that the build's own logon session is the account's, so it cannot be asked whether the build left another session of the account, and the build is not trusted"

-- | How long the sessions are waited for, as the messages say it.
secondsWaited :: Text
secondsWaited = T.pack (show logonSessionEndSeconds) <> " seconds"

-- | The logon session whose identifier is given, if the system lists it,
-- or why the system could not be asked.
sessionListed :: LogonSession -> IO (Either Text (Maybe LogonSession))
sessionListed session@(LogonSession identifier) = alloca $ \presentOut -> alloca $ \failedOut -> do
  code <- c_nn_slot_session_present identifier presentOut failedOut
  if code == 0
    then (\present -> Right (if present /= 0 then Just session else Nothing)) <$> peek presentOut
    else Left <$> failureReason failedOut code

-- | Another logon session of the slot's account than the build's, if the
-- system lists one, or why it could not be asked.  The system answers
-- what account a session is of only to a thread that answers for the
-- account, so the call impersonates the slot's token, and what it is told
-- of a session of another account, the service's own among them, is that
-- it may not know.
otherLogon :: BuildUser -> IO (Either Text (Maybe LogonSession))
otherLogon user = do
  held <- readIORef (slotToken user)
  case held of
    Nothing -> pure (Left "the slot's logon has ended")
    Just token -> otherLogonIn (memberUid (slotMember user)) token (slotSession user) (slotSession user)

-- | Whether the logon session given is the account's, as the system tells it
-- to a thread that impersonates the token given: the question about the
-- build's own session that the question about the others is trusted only
-- after, since an answer of none from a system that tells nothing would pass
-- for a clean account.
sessionOf :: SlotToken -> LogonSession -> Sid -> IO (Either Text Bool)
sessionOf (SlotToken handle) (LogonSession session) account = withCWString (T.unpack (sidText account)) $ \cAccount ->
  alloca $ \ofOut -> alloca $ \failedOut -> do
    code <- c_nn_slot_session_of handle session cAccount ofOut failedOut
    if code == 0
      then Right . (/= 0) <$> peek ofOut
      else Left <$> failureReason failedOut code

-- | What ending the processes of an account came to: how many it found
-- running and ended, and why it could not end or list the rest, where it
-- could not.
data Swept = Swept !Word64 !(Maybe Text)

-- | End every process of the account with the SID given that this process
-- may end ('Nix.Builder.LogonSession.processSweepSeconds' at most), and say
-- how many it ended and which it could not.
endSlotProcesses :: Sid -> IO Swept
endSlotProcesses account = withCWString (T.unpack (sidText account)) $ \cAccount ->
  alloca $ \endedOut -> alloca $ \pidOut -> alloca $ \failedOut -> do
    code <- c_nn_slot_end_processes cAccount (fromIntegral processSweepSeconds) endedOut pidOut failedOut
    ended <- peek endedOut
    if code == 0
      then pure (Swept ended Nothing)
      else do
        pid <- peek pidOut
        reason <- failureReason failedOut code
        pure (Swept ended (Just (unendedMessage pid reason)))

-- | What is said of the processes of a slot's account that were running and
-- were ended, given how many.
processesEndedMessage :: Word64 -> Text
processesEndedMessage ended = "the service found " <> T.pack (show ended) <> " processes of the account running, and ended them"

-- | What is said of the processes of a slot's account that could not all be
-- ended, given the process that was the one, where one was, and why.
unendedMessage :: Word32 -> Text -> Text
unendedMessage pid reason = "the processes of the build account could not all be ended" <> which <> ": " <> reason
  where
    which = if pid == 0 then "" else " (process " <> T.pack (show pid) <> ")"

-- | 'otherLogon' for the logon whose token and session are given, for the
-- account with the SID given, and besides a second session that is left out
-- too, which a caller with none gives as the first.
otherLogonIn :: Sid -> SlotToken -> LogonSession -> LogonSession -> IO (Either Text (Maybe LogonSession))
otherLogonIn account (SlotToken handle) (LogonSession own) (LogonSession also) = withCWString (T.unpack (sidText account)) $ \cAccount ->
  alloca $ \foundOut -> alloca $ \otherOut -> alloca $ \failedOut -> do
    code <- c_nn_slot_other_logon handle own also cAccount foundOut otherOut failedOut
    if code == 0
      then do
        found <- peek foundOut
        other <- peek otherOut
        pure (Right (if found /= 0 then Just (LogonSession other) else Nothing))
      else Left <$> failureReason failedOut code

logOn passwordFile containment member = first logonFailureText <$> attemptLogon passwordFile containment member

-- | Why a slot's account cannot be logged on: it is locked out, which says
-- nothing of the slot, or the logon is refused for another reason, which
-- fails the build.
data LogonFailure
  = AccountLockedOut !Text
  | LogonRefused !Text

-- | The reason a logon failed, as text.
logonFailureText :: LogonFailure -> Text
logonFailureText failed = case failed of
  AccountLockedOut reason -> reason
  LogonRefused reason -> reason

-- | 'logOn', with the failure that says the account is locked out told from
-- the others.  A contained build's container is named for a number drawn
-- now ('containerName').
attemptLogon :: FilePath -> SlotContainment -> Member Sid -> IO (Either LogonFailure SlotLogon)
attemptLogon passwordFile containment member = do
  named <- try (windowsName (memberAccount member))
  case named of
    Left (problem :: IOException) -> pure (Left (LogonRefused (cannotLogOn (shownName (memberAccount member)) (slotFailure problem))))
    Right account -> do
      password <- readPassword passwordFile account
      container <- case containment of
        Contained network -> (\number -> Just (appContainerSid (containerName number), containerCapabilities network)) <$> randomIO
        Uncontained -> pure Nothing
      either (pure . Left . LogonRefused) (logOnWith account container) password
  where
    logOnWith account container secret = withCWString (T.unpack account) $ \cName -> withCWString (T.unpack secret) $ \cPassword -> withCWString (T.unpack (sidText (memberGid member))) $ \cGroup ->
      withContainer container $ \cContainer cCapabilities ->
        alloca $ \sidOut -> alloca $ \logonOut -> alloca $ \sessionOut -> alloca $ \tokenOut -> alloca $ \containedOut -> alloca $ \whyOut -> alloca $ \failedOut -> do
          code <- c_nn_slot_logon cName cPassword cGroup cContainer cCapabilities sidOut logonOut sessionOut tokenOut containedOut whyOut failedOut
          if code == 0
            then do
              token <- SlotToken <$> peek tokenOut
              contained <- (\handle -> SlotToken handle <$ guard (handle /= nullPtr)) <$> peek containedOut
              let closeBoth = traverse_ closeToken (token : maybe [] pure contained)
              found <- takeSids sidOut logonOut `onException` closeBoth
              session <- LogonSession <$> peek sessionOut
              case (found, contained, container) of
                ((Just sid, Just _), _, _)
                  | Left reason <- checkLogonSid account (memberUid member) sid -> Left (LogonRefused reason) <$ closeBoth
                ((Just _, Just logon), Just made, Just (package, _)) -> pure (Right (SlotLogon token (Just (ContainerToken package made)) logon session))
                ((Just _, Just logon), Nothing, Nothing) -> pure (Right (SlotLogon token Nothing logon session))
                ((Just _, Just _), _, _) -> Left (LogonRefused (cannotLogOn account "the logon made a container where none was asked for, or none where one was")) <$ closeBoth
                _ -> Left (LogonRefused (cannotLogOn account "Windows gave no SID for the account or its logon")) <$ closeBoth
            else do
            reason <- cannotLogOn account <$> refusal code whyOut failedOut
            pure (Left (if code == errorAccountLockedOut then AccountLockedOut reason else LogonRefused reason))
    -- The container's SID and its capabilities, as a multi-string, for the
    -- logon, or two null pointers for a build in none.
    withContainer container use = case container of
      Nothing -> use nullPtr nullPtr
      Just (package, capabilities) ->
        withCWString (T.unpack (sidText package)) $ \cPackage ->
          withCWString (concatMap ((<> "\0") . T.unpack . sidText) capabilities) $ \cCapabilities -> use cPackage cCapabilities
    -- The account's SID and the logon's, each released once read.  The
    -- logon's string is released too where the account's is no SID, so that
    -- the read that throws leaves neither.
    takeSids sidOut logonOut = do
      sid <- (takeSid =<< peek sidOut) `onException` (peek logonOut >>= void . localFree)
      logon <- takeSid =<< peek logonOut
      pure (sid, logon)
    refusal code whyOut failedOut
      | code == ownAccountRefusal = pure "it is the account this process runs as, which may not be a build slot"
      | code == administratorRefusal = pure "its token is a member of Administrators, which no build slot may be"
      | code == integrityRefusal = pure "its token runs above the Medium integrity level, which no build slot may"
      | code == notLowRefusal = pure "its token is not at the Low integrity level once it is lowered, which every build slot's is"
      | code == privilegedRefusal = do
          privilege <- nameFound "a privilege" whyOut
          pure ("its token holds " <> privilege <> ", which a standard user's does not, and no build slot may hold")
      | code == groupRefusal = do
          group <- nameFound "a group" whyOut
          pure ("its token holds the group " <> group <> ", which a build account's does not, and no build slot may be in")
      | code == lacksGroupRefusal = do
          group <- nameFound "the group of its pool" whyOut
          pure ("its token does not hold the group " <> group <> " as a mandatory, enabled group, which every build slot's of its pool does")
      | otherwise = failureReason failedOut code
    -- The name a refusal gives in *why, which the caller releases, or the
    -- words given where it gave none.
    nameFound fallback whyOut = do
      pointer <- peek whyOut
      if pointer == nullPtr then pure fallback else T.pack <$> peekCWString pointer <* localFree pointer
    cannotLogOn account reason = "cannot log on as the build account '" <> account <> "': " <> reason

-- | The accounts the password file holds, or the reason it cannot be read.
readPasswordFile :: FilePath -> IO (Either Text [(Slot, Password)])
readPasswordFile passwordFile = do
  contents <- try (BS.readFile passwordFile)
  pure $ case contents of
    Left (problem :: IOException) -> Left (unreadable (slotFailure problem))
    Right bytes -> either (Left . unreadable) Right (parsePasswordFile bytes)
  where
    unreadable reason = "cannot read the build accounts' password file '" <> T.pack passwordFile <> "': " <> reason

-- | The password of the build account named, from the password file.
readPassword :: FilePath -> Text -> IO (Either Text Text)
readPassword passwordFile account = do
  entries <- readPasswordFile passwordFile
  pure $ do
    accounts <- entries
    slot <- maybe (Left ("'" <> account <> "' is not the name of a build account")) Right (parseSlotName account)
    maybe (Left ("the password file holds no password for the build account '" <> account <> "'")) (Right . passwordText) (lookup slot accounts)

killBuildUser _ = pure (Right ())

giveToBuildUser _ _ = pure ()

giveBuildDirToBuildUser user path = for_ (buildUserSlot user) (`giveSlotDirectory` path)

fixedOutputUsers users = case users of
  NoBuildUsers -> NoBuildUsers
  BuildUsersOf _ _ pool -> BuildUsersOf FixedOutputPool (TE.encodeUtf8 (poolName FixedOutputPool)) pool

buildUsersRefusal users = case users of
  NoBuildUsers -> pure Nothing
  BuildUsersOf accounts group pool -> do
    found <- try (localGroup group)
    case found of
      Left (problem :: IOException) -> pure (Just ("the build accounts' group '" <> shownName group <> "' cannot be looked up: " <> slotFailure problem))
      Right looked -> maybe (pure Nothing) (slotRefusal accounts (poolStoreDirectory pool) . fst) looked

quarantineSlot user reason = uninterruptibleMask_ $ do
  kept <- endingProcesses account reason
  written <- setSlotAside (slotPool user) account kept
  atomicModifyIORef' (slotEnded user) (const (Just (LogonAside kept), ()))
  pure written
  where
    account = memberUid (slotMember user)

-- | Set the slot of the account with the SID given aside, in the pool's
-- directory given, as 'quarantineSlot' does for a slot a build holds, which
-- this is for one that is not held: every process of the account that this
-- process may end is ended first, and the reason kept says which could not
-- be.
quarantineAccount :: FilePath -> Sid -> Text -> IO (Either Text ())
quarantineAccount pool account reason = uninterruptibleMask_ (endingProcesses account reason >>= setSlotAside pool account)

-- | End every process of the account with the SID given that this process
-- may end ('endSlotProcesses'), and give the reason a slot is set aside
-- for, with why the processes that could not be ended could not, if some
-- could not.
endingProcesses :: Sid -> Text -> IO Text
endingProcesses account reason = do
  Swept _ unended <- endSlotProcesses account
  pure (maybe reason (\unfinished -> reason <> "; " <> unfinished) unended)

handOverSlot user child = do
  held <- case slotContainer user of
    Just _ -> readIORef (slotContainerToken user)
    Nothing -> readIORef (slotToken user)
  case held of
    Nothing -> pure (Left "the slot's logon has ended")
    Just token -> do
      duplicated <- mask_ (duplicateToken child token >>= \done -> done <$ when (isRight done) (atomicModifyIORef' (slotHandedOver user) (const (True, ()))))
      case duplicated of
        Left reason -> pure (Left reason)
        Right value -> fmap (value <$) (duplicateLock child (slotLock user))

duplicateToken child (SlotToken handle) = withProcessHandle child (duplicatedInto handle)

duplicateLock child (SlotLock handle) = withProcessHandle child (duplicatedInto handle)

-- | Duplicate a handle into the process a process handle is of, which
-- must still be open.
duplicatedInto :: Ptr () -> ProcessHandle__ -> IO (Either Text Word32)
duplicatedInto source handle = case handle of
  OpenHandle process -> duplicated process
  OpenExtHandle process _ -> duplicated process
  ClosedHandle _ -> pure (Left "the sandbox helper ended before it was given the slot")
  where
    duplicated process = alloca $ \copyOut -> alloca $ \failedOut -> do
      code <- c_nn_slot_duplicate_into process source copyOut failedOut
      if code == 0
        then handleValue <$> peek copyOut
        else Left <$> failureReason failedOut code

-- | The value of a handle in another process, which fits the 32 bits a
-- handle value has on every Windows: 'Left' for one that does not, which
-- no plan could name.
handleValue :: Ptr () -> Either Text Word32
handleValue handle = maybe (Left "the sandbox helper's handle is not a value a 32-bit handle has") Right (toIntegralSized (ptrToWordPtr handle))

runAsBuildUser _ _ _ _ _ _ _ _ = pure (Left unsupported)

runAsInvoker _ _ _ _ _ _ _ = pure (Left unsupported)

openStoreToBuildUsers _ _ = pure ()

worldWritableAncestor _ = pure Nothing

invokingUserIds = pure (0, 0)

signalDescription _ = pure ""

-- | Why a builder is refused where it is asked to run as a build user
-- outside the sandbox: a build slot runs through the sandbox helper alone.
unsupported :: Text
unsupported = "a build slot runs builders through the sandbox helper only"

-- | @ERROR_SHARING_VIOLATION@ (winerror.h): another handle to the file is
-- open without sharing it, which is how a lock that is taken answers.
errorSharingViolation :: ErrCode
errorSharingViolation = 32

-- | @ERROR_ACCOUNT_LOCKED_OUT@ (winerror.h): the account is locked out, which
-- is how a logon with its password answers while a lockout lasts.
errorAccountLockedOut :: ErrCode
errorAccountLockedOut = 1909

-- | What 'logOn' is told of an account it refuses, which are the values of
-- the @NN_SLOT_@ errors of @cbits\/nn_build_slots.h@, read from it.
ownAccountRefusal, administratorRefusal, privilegedRefusal, groupRefusal, lacksGroupRefusal, integrityRefusal, notLowRefusal :: ErrCode
ownAccountRefusal = c_NN_SLOT_OWN_ACCOUNT
administratorRefusal = c_NN_SLOT_ADMINISTRATOR
privilegedRefusal = c_NN_SLOT_PRIVILEGED
groupRefusal = c_NN_SLOT_GROUP
lacksGroupRefusal = c_NN_SLOT_LACKS_GROUP
integrityRefusal = c_NN_SLOT_INTEGRITY
notLowRefusal = c_NN_SLOT_NOT_LOW

-- | The kind of account @nn_account_sid@ looks for: a user, which is
-- @NN_ACCOUNT_USER@ in @cbits\/nn_winfs.h@, read from it.
foreign import capi unsafe "nn_winfs.h value NN_ACCOUNT_USER"
  userAccount :: CInt

-- | A failure of a call to Windows as the message it is: a 'userError' is
-- its text alone, which a plain show would wrap, and any other error names
-- the call and what failed.
slotFailure :: IOException -> Text
slotFailure problem
  | isUserError problem = T.pack (ioeGetErrorString problem)
  | otherwise = T.strip (T.pack (displayException problem))

-- | Throw the failure of a call that answered the error code, naming the
-- call it says failed.
failure :: Ptr CString -> ErrCode -> IO a
failure failedOut code = do
  call <- callName failedOut
  failWith call code

-- | The failure of a call that answered the error code, as text, naming
-- the call it says failed and Windows' words for the error, and the code.
failureReason :: Ptr CString -> ErrCode -> IO Text
failureReason failedOut code = do
  call <- callName failedOut
  message <- bracket (getErrorMessage code) (void . localFree) peekCWString
  pure (T.pack call <> ": " <> T.strip (T.pack message) <> " (error " <> T.pack (show code) <> ")")

-- | The name of the call a C function says failed.
callName :: Ptr CString -> IO String
callName failedOut = fromMaybe "nn_build_slots" <$> (maybePeek peekCString =<< peek failedOut)

foreign import ccall safe "nn_build_slots.h nn_slot_privileges"
  c_nn_slot_privileges :: Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_disable_service_privileges"
  c_nn_slot_disable_service_privileges :: Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_members"
  c_nn_slot_members :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_lock_open"
  c_nn_slot_lock_open :: CWString -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_logon"
  c_nn_slot_logon :: CWString -> CWString -> CWString -> CWString -> CWString -> Ptr CWString -> Ptr CWString -> Ptr Word64 -> Ptr (Ptr ()) -> Ptr (Ptr ()) -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_session_present"
  c_nn_slot_session_present :: Word64 -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_build_slots.h nn_slot_uptime_milliseconds"
  c_nn_slot_uptime_milliseconds :: IO Word64

foreign import ccall safe "nn_build_slots.h nn_slot_other_logon"
  c_nn_slot_other_logon :: Ptr () -> Word64 -> Word64 -> CWString -> Ptr CInt -> Ptr Word64 -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_session_of"
  c_nn_slot_session_of :: Ptr () -> Word64 -> CWString -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_build_slots.h nn_slot_end_processes"
  c_nn_slot_end_processes :: CWString -> Word32 -> Ptr Word64 -> Ptr Word32 -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_build_slots.h nn_slot_duplicate_into"
  c_nn_slot_duplicate_into :: Ptr () -> Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_OWN_ACCOUNT"
  c_NN_SLOT_OWN_ACCOUNT :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_ADMINISTRATOR"
  c_NN_SLOT_ADMINISTRATOR :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_PRIVILEGED"
  c_NN_SLOT_PRIVILEGED :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_GROUP"
  c_NN_SLOT_GROUP :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_LACKS_GROUP"
  c_NN_SLOT_LACKS_GROUP :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_INTEGRITY"
  c_NN_SLOT_INTEGRITY :: ErrCode

foreign import capi unsafe "nn_build_slots.h value NN_SLOT_NOT_LOW"
  c_NN_SLOT_NOT_LOW :: ErrCode

foreign import ccall safe "nn_winfs.h nn_local_group_sid"
  c_nn_local_group_sid :: CWString -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_account_sid"
  c_nn_account_sid :: CWString -> CInt -> Ptr CWString -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_token_user_sid"
  c_nn_token_user_sid :: Ptr CWString -> Ptr CString -> IO ErrCode

#else

withBuildUser logger users _ drvPath _ action = case users of
  NoBuildUsers -> Right <$> action Nothing
  BuildUsersOf _ group pool -> do
    ownUids <- traverse (fmap fromIntegral) [User.getRealUserID, User.getEffectiveUserID]
    if any (/= 0) ownUids
      then pure (Left ("builds run as the members of '" <> TE.decodeUtf8Lenient group <> "' only for root, and this process is not root"))
      else do
        createDirectoryIfMissing True pool
        let attempt announced = mask $ \restore -> do
              found <- acquireBuildUser (systemUserDatabase pool) ownUids group
              case found of
                Left reason -> pure (Left reason)
                Right (Just (member, lock)) -> Right <$> (restore (action (Just (BuildUser member))) `finally` unlockFile lock)
                Right Nothing -> restore $ do
                  unless announced (logMessage logger (waitingForBuildUserMessage drvPath))
                  threadDelay pollIntervalMicros
                  attempt True
        attempt False

-- | The system's user database and the pool's locks.  A group or user
-- the system cannot look up is one it does not have, as upstream reads a
-- failed lookup.  A member's lock file is made with mode 0600, as
-- upstream makes it, and locked with @flock@, as upstream's is, so a
-- holder in either excludes the other.
systemUserDatabase :: FilePath -> UserDatabase IO Word32 FileLock
systemUserDatabase pool =
  UserDatabase
    { udGroup = \name -> either (\(_ :: IOException) -> Nothing) (\entry -> Just (fromIntegral (User.groupID entry), User.groupMembers entry)) <$> try (User.getGroupEntryForName name),
      udUser = \name -> either (\(_ :: IOException) -> Nothing) (\entry -> Just (fromIntegral (User.userID entry), fromIntegral (User.userGroupID entry))) <$> try (User.getUserEntryForName name),
      udGroups = groupList,
      udTryLock = \uid -> do
        let file = pool </> show uid
        opened <- try (openFd file WriteOnly defaultFileFlags {creat = Just lockFileMode, cloexec = True} >>= closeFd)
        case opened of
          Left (failure :: IOException) -> pure (Left ("opening user lock \"" <> T.pack file <> "\": " <> T.pack (displayException failure)))
          Right () -> Right <$> tryLockFile file Exclusive,
      udRelease = unlockFile
    }
  where
    lockFileMode = 0o600

killBuildUser user = alloca $ \statusPtr -> do
  failure <- c_nn_kill_user (fromIntegral (buUid user)) statusPtr
  status <- peek statusPtr
  if failure /= 0
    then pure (Left (refused (Errno failure)))
    else killOutcome status
  where
    -- The shim refuses uid 0 and a caller that is not root before it
    -- forks, which a build user never is; any other errno is the fork's
    -- or the wait's.
    refused errno@(Errno number)
      | errno == eINVAL = cannot "uid 0 is root's, whose kill would reach every process"
      | errno == ePERM = cannot "only root may kill a build user's processes"
      | otherwise = "unable to fork" <> errnoSuffix (fromIntegral number)
    killOutcome status
      | status == 0 = pure (Right ())
      | status > signalledBase = do
          let signal = status - signalledBase
          description <- signalDescription (fromIntegral signal)
          pure (Left (cannot ("failed due to signal " <> T.pack (show signal) <> " (" <> description <> ")")))
      | otherwise = pure (Left (cannot ("failed with exit code " <> T.pack (show status))))
    cannot reason = "cannot kill processes for uid '" <> T.pack (show (buUid user)) <> "': " <> reason
    -- What nn_kill_user adds to the number of a signal that ended its child.
    signalledBase = 256

signalDescription signal = T.pack <$> (c_nn_signal_text (fromIntegral signal) >>= peekCString)

giveToBuildUser user path = setOwnerAndGroup path (fromIntegral (buUid user)) (fromIntegral (buGid user))

giveBuildDirToBuildUser = giveToBuildUser

quarantineSlot _ _ = pure (Right ())

fixedOutputUsers = id

buildUsersRefusal _ = pure Nothing

logOn _ _ _ = pure (Left unsupported)

handOverSlot _ _ = pure (Left unsupported)

endSlotLogon _ = pure (Right SlotEnded)

currentMoment = (\now -> Moment now now) . floor <$> getPOSIXTime

duplicateToken _ _ = pure (Left unsupported)

duplicateLock _ _ = pure (Left unsupported)

-- | Why a build slot is refused where there are none.
unsupported :: Text
unsupported = "build slots need Windows"

runAsBuildUser logger limits protections user program arguments environment workDir =
  runStarted logger limits (spawnAsBuildUser protections user program arguments environment workDir)

runAsInvoker logger limits protections program arguments environment workDir =
  runStarted logger limits (spawnAsInvoker protections program arguments environment workDir)

-- | Why a builder did not start: a step of its setup failed, given in
-- upstream's words for the build's failure, or its program could not be
-- executed, given as the program, bytes since its name may be any, and the
-- @errno@ it failed with, which upstream's child writes to the build log.
data StartFailure
  = SetupFailed !Text
  | ExecFailed !ByteString !Int

-- | Run the builder a start begins, given its standard input and its log,
-- to its end, or until it runs past a limit, as 'runAsInvoker' says.
runStarted :: Logger -> BuildTimeouts -> (Fd -> Fd -> IO (Either StartFailure ProcessID)) -> IO (Either Text BuilderExit)
runStarted logger limits start =
  bracket openLogPipe closePipe $ \(fromBuilder, toLog) ->
    bracket (openFd nullDevice ReadWrite defaultFileFlags {cloexec = True}) closeFd $ \input -> do
      output <- Fd . fdFD <$> handleToFd toLog
      -- Until the builder is reaped its process id names it alone, and
      -- names its process group, so a kill of the group can reach no other
      -- process; the reap runs where no interrupt can cut it short, once
      -- the group has been sent SIGKILL.
      mask $ \restore -> do
        spawned <- start input output
        case spawned of
          Left (SetupFailed reason) -> pure (Left reason)
          -- Upstream's child writes why its exec failed to the build log,
          -- as an error, and exits 1.
          Left (ExecFailed program errno) -> Right (BuilderExited (ExitFailure childErrorStatus)) <$ logOutput logger (execFailureOutput program errno)
          Right pid -> do
            let reap = getProcessStatus True False pid
                -- An interrupt, or a limit, may come once the group has
                -- ended, which the kill then fails on.
                quietly action = void (try action :: IO (Either IOException ()))
                killGroup = quietly (signalProcessGroup sigKILL pid)
                stop = uninterruptibleMask_ (killGroup *> quietly (void reap))
                -- The builder's tree holds the only write ends once this
                -- process closes its own, so the tree's end ends the log.
                follow = hClose toLog *> streamBuildLog limits killGroup (EndsWithLog ()) fromBuilder logger
            logged <- (restore follow <* endGroup logger pid) `onException` stop
            ended <- uninterruptibleMask_ reap
            pure (Right (either BuilderTimedOut (const (BuilderExited (exitOf ended))) logged))
  where
    closePipe (fromBuilder, toLog) = hClose fromBuilder *> hClose toLog
    nullDevice = "/dev/null"
    exitOf ended = case ended of
      Just (Exited code) -> code
      Just (Terminated signal _) -> ExitFailure (negate (fromIntegral signal))
      Just (Stopped signal) -> ExitFailure (negate (fromIntegral signal))
      Nothing -> ExitFailure 1

-- | Send SIGKILL to what is left of a builder's process group once its log
-- has ended.  A kill that fails is logged, as upstream logs it, and the
-- builder is still reaped for its own status; but macOS refuses the
-- signal to a group whose only process is the builder, ended and not yet
-- reaped (EPERM), which upstream passes over.
endGroup :: Logger -> ProcessID -> IO ()
endGroup logger pid = signalProcessGroup sigKILL pid `catchIOError` \err -> unless (zombieGroup err) (logMessage logger (killFailure err))
  where
    zombieGroup err = isPermissionError err && System.Info.os == "darwin"
    killFailure err = "error: killing process " <> T.pack (show pid) <> ": " <> T.pack (ioeGetErrorString err)

openStoreToBuildUsers storeDir user = do
  status <- getFileStatus storeDir
  let group = fromIntegral (buGid user)
  unless (fileOwner status == 0 && fileGroup status == group && fileMode status .&. complement fileTypeModes == storeMode) $ do
    setOwnerAndGroup storeDir 0 group
    setFileMode storeDir storeMode
  where
    storeMode = 0o1775

worldWritableAncestor start = go (dropTrailingPathSeparator start)
  where
    go path = do
      status <- getSymbolicLinkStatus path
      let parent = takeDirectory path
      if fileMode status .&. otherWriteMode /= 0
        then pure (Just path)
        else if parent == path then pure Nothing else go parent

invokingUserIds = (\uid gid -> (fromIntegral uid, fromIntegral gid)) <$> User.getRealUserID <*> User.getRealGroupID

-- | Start a builder as a build user, outside any sandbox: its protections
-- ("Nix.Builder.Protection"), the user, the program, its arguments, its
-- environment as @NAME=VALUE@ entries, the directory it starts in, and the
-- descriptors its standard input and its standard output and error are,
-- every other descriptor closed.  Answers its process id once the program
-- has replaced the child, or why it could not, in upstream's words for
-- each step.
spawnAsBuildUser :: Protections -> BuildUser -> FilePath -> [String] -> [ByteString] -> FilePath -> Fd -> Fd -> IO (Either StartFailure ProcessID)
spawnAsBuildUser protections user = spawnWith $ \cProgram argv envp cWorkDir input output pidPtr stepPtr ->
  withArrayLen (map fromIntegral (buSupplementaryGids user)) $ \groupCount groups ->
    protecting protections (c_nn_spawn_as_user cProgram argv envp cWorkDir input output) (fromIntegral (buUid user)) (fromIntegral (buGid user)) (fromIntegral groupCount) groups pidPtr stepPtr

-- | Start a builder as the user nova-nix runs as, given what
-- 'spawnAsBuildUser' is given but the user.
spawnAsInvoker :: Protections -> FilePath -> [String] -> [ByteString] -> FilePath -> Fd -> Fd -> IO (Either StartFailure ProcessID)
spawnAsInvoker protections = spawnWith $ \cProgram argv envp cWorkDir input output ->
  protecting protections (c_nn_spawn_as_invoker cProgram argv envp cWorkDir input output)

-- | Give one of the shim's calls the three arguments that choose a
-- builder's protections.
protecting :: Protections -> (CInt -> CInt -> CInt -> call) -> call
protecting protections call =
  call
    (fromBool (prSyscallFilter protections == SyscallsFiltered))
    (fromBool (prNewPrivileges protections == NewPrivilegesAllowed))
    (fromBool (prPersonality protections == Linux32Personality))

-- | Start a builder through the shim's call given, which takes the
-- program, its argument and environment vectors, its directory, its
-- input and output descriptors, and where to put its process id and the
-- step that failed.  Its first argument is the program's base name, as
-- upstream passes it.
spawnWith ::
  (CString -> Ptr CString -> Ptr CString -> CString -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt) ->
  FilePath ->
  [String] ->
  [ByteString] ->
  FilePath ->
  Fd ->
  Fd ->
  IO (Either StartFailure ProcessID)
spawnWith spawn program arguments environment workDir (Fd input) (Fd output) = do
  encoding <- getFileSystemEncoding
  let withPath = GHC.withCString encoding
  programBytes <- GHC.withCStringLen encoding program BS.packCStringLen
  withPath program $ \cProgram ->
    withMany withPath (baseName program : arguments) $ \cArguments ->
      withArray0 nullPtr cArguments $ \argv ->
        withMany BS.useAsCString environment $ \cEnvironment ->
          withArray0 nullPtr cEnvironment $ \envp ->
            withPath workDir $ \cWorkDir ->
              alloca $ \pidPtr ->
                alloca $ \stepPtr -> do
                  failure <- spawn cProgram argv envp cWorkDir input output pidPtr stepPtr
                  if failure == 0
                    then Right . fromIntegral <$> peek pidPtr
                    else Left . startFailure programBytes failure <$> (peek stepPtr >>= spawnStepOf)
  where
    -- A step of the setup in upstream's words for it, and the exec as
    -- what 'runStarted' writes to the build log.
    startFailure programBytes failure step = case step of
      SpawnPipe -> setup "creating pipe"
      SpawnFork -> setup "unable to fork"
      SpawnSession -> setup "creating a new session"
      SpawnInput -> setup "cannot dup null device into stdin"
      SpawnOutput -> setup "cannot dup output pipe into stdout"
      SpawnChdir -> setup ("changing into \"" <> T.pack workDir <> "\"")
      SpawnGroups -> setup "cannot set supplementary groups of build user"
      SpawnGid -> setup "setgid failed"
      SpawnUid -> setup "setuid failed"
      SpawnNoNewPrivileges -> unprotected NoNewPrivilegesStep
      SpawnNoFilter -> unprotected NoFilterStep
      SpawnFilter -> unprotected FilterStep
      SpawnRuleset -> unprotected RulesetStep
      SpawnLandlock -> unprotected LandlockStep
      SpawnPersonality -> unprotected PersonalityStep
      SpawnExec -> ExecFailed programBytes (fromIntegral failure)
      where
        setup doing = SetupFailed (setupContext <> doing <> errnoSuffix (fromIntegral failure))
        unprotected protection = SetupFailed (setupContext <> protectionFailureMessage protection (fromIntegral failure))
    -- The base name upstream takes of a path: what follows its last slash,
    -- trailing slashes aside.
    baseName path = case break (== '/') (reverse (dropWhileEnd (== '/') path)) of
      (name, _) -> reverse name

-- | The step of a start that failed, one for each name of
-- @enum nn_spawn_step@ in @cbits\/nn_buildusers.h@, which alone gives each
-- its value.
data SpawnStep
  = SpawnPipe
  | SpawnFork
  | SpawnSession
  | SpawnInput
  | SpawnOutput
  | SpawnChdir
  | SpawnGroups
  | SpawnGid
  | SpawnUid
  | SpawnNoNewPrivileges
  | SpawnNoFilter
  | SpawnFilter
  | SpawnRuleset
  | SpawnLandlock
  | SpawnPersonality
  | SpawnExec
  deriving (Bounded, Enum)

-- | The value the header gives a step's name.
spawnStepValue :: SpawnStep -> CInt
spawnStepValue step = case step of
  SpawnPipe -> c_NN_SPAWN_PIPE
  SpawnFork -> c_NN_SPAWN_FORK
  SpawnSession -> c_NN_SPAWN_SESSION
  SpawnInput -> c_NN_SPAWN_INPUT
  SpawnOutput -> c_NN_SPAWN_OUTPUT
  SpawnChdir -> c_NN_SPAWN_CHDIR
  SpawnGroups -> c_NN_SPAWN_GROUPS
  SpawnGid -> c_NN_SPAWN_GID
  SpawnUid -> c_NN_SPAWN_UID
  SpawnNoNewPrivileges -> c_NN_SPAWN_NO_NEW_PRIVILEGES
  SpawnNoFilter -> c_NN_SPAWN_NO_FILTER
  SpawnFilter -> c_NN_SPAWN_FILTER
  SpawnRuleset -> c_NN_SPAWN_RULESET
  SpawnLandlock -> c_NN_SPAWN_LANDLOCK
  SpawnPersonality -> c_NN_SPAWN_PERSONALITY
  SpawnExec -> c_NN_SPAWN_EXEC

-- | The step that has a value the shim answered.  A value none has is a
-- fault of the shim, raised as an 'IOError' that shows it.
spawnStepOf :: CInt -> IO SpawnStep
spawnStepOf answered = maybe unnamed pure (find ((== answered) . spawnStepValue) [minBound .. maxBound])
  where
    unnamed = ioError (userError ("the builder's start failed at step " <> show answered <> ", which is not an nn_spawn_step"))

-- | Every group a user is in, given its name and primary group, as the
-- system's @getgrouplist@ answers on Linux, where upstream keeps a build
-- user's supplementary groups; none elsewhere, where upstream keeps none.
groupList :: ByteString -> Word32 -> IO [Word32]
#if defined(linux_HOST_OS)
groupList name primary = BS.useAsCString name (grow initialGroups)
  where
    -- getgrouplist answers -1, with the count it needs in place of the
    -- count it was given, only when the list does not fit.
    grow capacity cName = allocaArray capacity $ \groups ->
      alloca $ \countPtr -> do
        poke countPtr (fromIntegral capacity :: CInt)
        answer <- c_getgrouplist cName (fromIntegral primary) groups countPtr
        count <- fromIntegral <$> peek countPtr
        if answer < 0
          then grow (max count (2 * capacity)) cName
          else map fromIntegral <$> peekArray count groups
    initialGroups = 32

foreign import ccall safe "grp.h getgrouplist"
  c_getgrouplist :: CString -> CUInt -> Ptr CUInt -> Ptr CInt -> IO CInt
#else
groupList _ _ = pure []
#endif

foreign import ccall safe "nn_buildusers.h nn_kill_user"
  c_nn_kill_user :: CUInt -> Ptr CInt -> IO CInt

foreign import ccall unsafe "nn_buildusers.h nn_signal_text"
  c_nn_signal_text :: CInt -> IO CString

foreign import ccall safe "nn_buildusers.h nn_spawn_as_user"
  c_nn_spawn_as_user :: CString -> Ptr CString -> Ptr CString -> CString -> CInt -> CInt -> CInt -> CInt -> CInt -> CUInt -> CUInt -> CInt -> Ptr CUInt -> Ptr CInt -> Ptr CInt -> IO CInt

foreign import ccall safe "nn_buildusers.h nn_spawn_as_invoker"
  c_nn_spawn_as_invoker :: CString -> Ptr CString -> Ptr CString -> CString -> CInt -> CInt -> CInt -> CInt -> CInt -> Ptr CInt -> Ptr CInt -> IO CInt

-- The values of enum nn_spawn_step, read from the header.
foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_PIPE"
  c_NN_SPAWN_PIPE :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_FORK"
  c_NN_SPAWN_FORK :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_SESSION"
  c_NN_SPAWN_SESSION :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_INPUT"
  c_NN_SPAWN_INPUT :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_OUTPUT"
  c_NN_SPAWN_OUTPUT :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_CHDIR"
  c_NN_SPAWN_CHDIR :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_GROUPS"
  c_NN_SPAWN_GROUPS :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_GID"
  c_NN_SPAWN_GID :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_UID"
  c_NN_SPAWN_UID :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_NO_NEW_PRIVILEGES"
  c_NN_SPAWN_NO_NEW_PRIVILEGES :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_NO_FILTER"
  c_NN_SPAWN_NO_FILTER :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_FILTER"
  c_NN_SPAWN_FILTER :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_RULESET"
  c_NN_SPAWN_RULESET :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_LANDLOCK"
  c_NN_SPAWN_LANDLOCK :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_PERSONALITY"
  c_NN_SPAWN_PERSONALITY :: CInt

foreign import capi unsafe "nn_buildusers.h value NN_SPAWN_EXEC"
  c_NN_SPAWN_EXEC :: CInt

#endif
