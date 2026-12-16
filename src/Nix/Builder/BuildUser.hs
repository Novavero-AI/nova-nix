{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Build users: the accounts a build runs as when nova-nix runs as root,
-- as upstream's do, so that a builder can change neither the store nor
-- another build, and every process it leaves can be found by its user.
--
-- == The setting
--
-- @build-users-group@ names the group whose members are the build users.
-- Upstream defaults it to @nixbld@ for root and to nothing for anyone
-- else, and builds as its members only when it runs as root on Linux or
-- macOS ('buildUsersFor'); a build run otherwise runs as the user nova-nix
-- runs as.  A daemon is to refuse a connection from a peer whose primary
-- group is the one the setting names ('peerInBuildUsersGroup').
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
--
-- == The processes
--
-- Every process of the build user is killed before its build starts and
-- after it ends ('killBuildUser'), as upstream kills them, so a process a
-- builder left behind cannot outlive its build or reach the next one.  A
-- builder outside the sandbox is started as the build user by a small C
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
    defaultBuildUsersGroup,
    BuildUsers (NoBuildUsers),
    buildUsersFor,
    buildUsersSupported,
    userPoolDir,

    -- * Who may not connect
    peerInBuildUsersGroup,

    -- * Choosing a build user
    BuildUser,
    buUid,
    buGid,
    buSupplementaryGids,
    Member (..),
    UserDatabase (..),
    acquireBuildUser,
    withBuildUser,
    waitingForBuildUserMessage,
    pollIntervalMicros,

    -- * A build user's processes and files
    killBuildUser,
    giveToBuildUser,
    runAsBuildUser,
    runAsInvoker,
    openStoreToBuildUsers,
    worldWritableAncestor,
    worldWritableMessage,
    invokingUserIds,
    signalDescription,
  )
where

import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import System.Exit (ExitCode (..))
import qualified System.FilePath.Posix as PosixPath

#if defined(mingw32_HOST_OS)

import Nix.Builder.Protection (Protections)
import Nix.Logger (Logger)

#else

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, displayException, finally, mask, onException, try, uninterruptibleMask_)
import Control.Monad (unless, void)
import Data.Bits (complement, (.&.))
import Data.List (dropWhileEnd, find)
import Foreign.C.Error (Errno (..), eINVAL, ePERM)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray0, withArrayLen)
import Foreign.Marshal.Utils (fromBool, withMany)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import Nix.Builder.Log (childErrorStatus, execFailureOutput, logOutput, openLogPipe, streamBuildLog)
import Nix.Builder.Protection (NewPrivileges (..), Personality (..), ProtectionStep (..), Protections (..), SyscallFilter (..))
import Nix.Builder.Sandbox (errnoSuffix, protectionFailureMessage, setupContext)
import Nix.Logger (Logger, logMessage)
import System.Directory (createDirectoryIfMissing)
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

-- | Whether nova-nix runs as root, which upstream's build users need.
data ProcessPrivilege = RunsAsRoot | RunsUnprivileged
  deriving (Eq, Show)

-- | Whether this process runs as root: its real user is uid 0, upstream's
-- test.  Never on Windows, which has no uid.
processPrivilege :: IO ProcessPrivilege
#if defined(mingw32_HOST_OS)
processPrivilege = pure RunsUnprivileged
#else
processPrivilege = (\uid -> if uid == 0 then RunsAsRoot else RunsUnprivileged) <$> User.getRealUserID
#endif

-- | @build-users-group@ where no source sets it: upstream's @nixbld@ for
-- root, and for anyone else nothing, which builds as the user nova-nix
-- runs as.
defaultBuildUsersGroup :: ProcessPrivilege -> ByteString
defaultBuildUsersGroup privilege = case privilege of
  RunsAsRoot -> "nixbld"
  RunsUnprivileged -> ""

-- | Whom a spawned builder runs as.  Only 'buildUsersFor' makes the
-- first, for root, so a build user is taken only where builds are to run
-- as one ('withBuildUser').
data BuildUsers
  = -- | A member of this group, taken from the pool in this directory.
    BuildUsersOf !ByteString !FilePath
  | -- | The user nova-nix runs as.
    NoBuildUsers
  deriving (Eq, Show)

-- | Whom builds run as, given whether nova-nix runs as root, the user pool's
-- directory ('userPoolDir') and @build-users-group@: its members, for root
-- on Linux and macOS with the group named, as upstream decides; otherwise
-- the user nova-nix runs as, whose builds cannot be another user's.
buildUsersFor :: ProcessPrivilege -> FilePath -> ByteString -> BuildUsers
buildUsersFor privilege pool group
  | buildUsersSupported, privilege == RunsAsRoot, not (BS.null group) = BuildUsersOf group pool
  | otherwise = NoBuildUsers

-- | Whether this system has build users: Linux and macOS, as upstream's.
buildUsersSupported :: Bool
#if defined(linux_HOST_OS) || defined(darwin_HOST_OS)
buildUsersSupported = True
#else
buildUsersSupported = False
#endif

-- | The user pool's directory in a system state directory
-- ("Nix.StateDir"): @userpool@ in it, which upstream's daemon shares, so
-- that its builds and nova-nix's never take one user at once.  It is
-- joined with a slash, whatever the host, since it is asked for only where
-- this system has build users ('buildUsersSupported'), whose paths are
-- POSIX ones.
userPoolDir :: FilePath -> FilePath
userPoolDir stateDir = stateDir PosixPath.</> "userpool"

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

-- | A member of the build users' group a build may run as: its uid, the
-- build users' group, and its supplementary groups but that one.
data Member = Member
  { memberUid :: !Word32,
    memberGid :: !Word32,
    memberGroups :: ![Word32]
  }
  deriving (Eq, Show)

-- | A member a build holds and runs as.  Only 'withBuildUser' makes one,
-- for a process that runs as root with build users ('buildUsersFor'), its
-- lock held and its uid neither root's nor this process's, so a build
-- user's processes, which 'killBuildUser' ends and 'runAsBuildUser'
-- starts, are never the caller's own.
newtype BuildUser = BuildUser Member
  deriving (Eq, Show)

-- | A build user's uid.
buUid :: BuildUser -> Word32
buUid (BuildUser member) = memberUid member

-- | The build users' group, which a build user builds as.
buGid :: BuildUser -> Word32
buGid (BuildUser member) = memberGid member

-- | A build user's supplementary groups but the build users' own.
buSupplementaryGids :: BuildUser -> [Word32]
buSupplementaryGids (BuildUser member) = memberGroups member

-- | What choosing a build user reads and locks, over a monad, holding a
-- lock of type @lock@.
data UserDatabase m lock = UserDatabase
  { -- | A group's id and its members' names, by its name, or nothing when
    -- there is no such group.
    udGroup :: ByteString -> m (Maybe (Word32, [ByteString])),
    -- | A user's uid and primary group, by name, or nothing when there is
    -- no such user.
    udUser :: ByteString -> m (Maybe (Word32, Word32)),
    -- | Every group a user is in, given its name and primary group: the
    -- groups a build as it keeps.
    udGroups :: ByteString -> Word32 -> m [Word32],
    -- | Take the lock on a uid's file in the pool, or nothing when another
    -- holder has it; 'Left' is why the file cannot be opened.
    udTryLock :: Word32 -> m (Either Text (Maybe lock)),
    -- | Give a lock back.
    udRelease :: lock -> m ()
  }

-- | The first member of the build users' group whose lock is free, with
-- the lock, given the uids this process runs as and the group's name;
-- nothing while every member is taken; or, in upstream's words, why there
-- is none to take: the group is missing or has no members, a member names
-- no user, or the member a build would take is the user nova-nix runs as.
-- Members are tried in the order the group lists them, and each is looked
-- up only as far as the first free one, as upstream looks them up.  On
-- Linux the user keeps its supplementary groups, as upstream lets an
-- administrator give a build one such as @kvm@.
acquireBuildUser :: (Monad m) => UserDatabase m lock -> [Word32] -> ByteString -> m (Either Text (Maybe (Member, lock)))
acquireBuildUser database ownUids group = do
  found <- udGroup database group
  case found of
    Nothing -> pure (Left ("the group '" <> shown group <> "' specified in 'build-users-group' does not exist"))
    Just (_, []) -> pure (Left ("the build users group '" <> shown group <> "' has no members"))
    Just (gid, members) -> runExceptT (firstFree gid members)
  where
    inner action = ExceptT (Right <$> action)
    firstFree _ [] = pure Nothing
    firstFree gid (member : rest) = do
      entry <- inner (udUser database member)
      case entry of
        Nothing -> throwError ("the user '" <> shown member <> "' in the group '" <> shown group <> "' does not exist")
        Just (uid, primary) -> do
          locked <- ExceptT (udTryLock database uid)
          case locked of
            Nothing -> firstFree gid rest
            Just lock
              | uid `elem` ownUids -> do
                  inner (udRelease database lock)
                  throwError ("the Nix user should not be a member of '" <> shown group <> "'")
              | otherwise -> do
                  groups <- inner (udGroups database member primary)
                  pure (Just (Member uid gid (filter (/= gid) groups), lock))
    -- A name in a message, shown with any byte that is not UTF-8 replaced.
    shown = TE.decodeUtf8Lenient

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
-- not root among the reasons, whatever privilege 'buildUsersFor' was
-- told of.
withBuildUser :: Logger -> BuildUsers -> Text -> (Maybe BuildUser -> IO a) -> IO (Either Text a)

-- | Kill every process of a build user, as upstream kills them before and
-- after a build, from a child of this process that is that user, so the
-- kill reaches the user's processes alone.  'Left' is why it could not, in
-- upstream's words.
killBuildUser :: BuildUser -> IO (Either Text ())

-- | Give a file or directory nova-nix made for a build to its build user,
-- as upstream gives a build its directory and the files it writes there.
giveToBuildUser :: BuildUser -> FilePath -> IO ()

-- | Run a builder as a build user, outside any sandbox, given the logger
-- its lines go to ('streamBuildLog'), its protections
-- ("Nix.Builder.Protection"), the user, the program, its arguments, its
-- environment as @NAME=VALUE@ entries, and the directory it starts in.
-- It is started and ended as 'runAsInvoker' starts and ends one, with the
-- user's uid, the build users' group and the user's supplementary groups,
-- set between the fork and the exec.  The processes it leaves outside its
-- process group are the caller's to kill ('killBuildUser').
runAsBuildUser :: Logger -> Protections -> BuildUser -> FilePath -> [String] -> [ByteString] -> FilePath -> IO (Either Text ExitCode)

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
-- builder that closed its log and ran on ends on SIGKILL.  Answers how it
-- exited, a signal as the process library reports one (the signal's
-- number, negated), or why its setup failed, in upstream's words for each
-- step; a program that could not be executed is, as upstream's, a line in
-- the build log and an exit of 1.  Linux and macOS only.
runAsInvoker :: Logger -> Protections -> FilePath -> [String] -> [ByteString] -> FilePath -> IO (Either Text ExitCode)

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

withBuildUser _ users _ action = case users of
  NoBuildUsers -> Right <$> action Nothing
  BuildUsersOf _ _ -> pure (Left unsupported)

killBuildUser _ = pure (Left unsupported)

giveToBuildUser _ _ = pure ()

runAsBuildUser _ _ _ _ _ _ _ = pure (Left unsupported)

runAsInvoker _ _ _ _ _ _ = pure (Left unsupported)

openStoreToBuildUsers _ _ = pure ()

worldWritableAncestor _ = pure Nothing

invokingUserIds = pure (0, 0)

signalDescription _ = pure ""

-- | Why a build user is refused where there are none.
unsupported :: Text
unsupported = "build users need Linux or macOS"

#else

withBuildUser logger users drvPath action = case users of
  NoBuildUsers -> Right <$> action Nothing
  BuildUsersOf group pool -> do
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
systemUserDatabase :: FilePath -> UserDatabase IO FileLock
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

runAsBuildUser logger protections user program arguments environment workDir =
  runStarted logger (spawnAsBuildUser protections user program arguments environment workDir)

runAsInvoker logger protections program arguments environment workDir =
  runStarted logger (spawnAsInvoker protections program arguments environment workDir)

-- | Why a builder did not start: a step of its setup failed, given in
-- upstream's words for the build's failure, or its program could not be
-- executed, given as the program, bytes since its name may be any, and the
-- @errno@ it failed with, which upstream's child writes to the build log.
data StartFailure
  = SetupFailed !Text
  | ExecFailed !ByteString !Int

-- | Run the builder a start begins, given its standard input and its log,
-- to its end, as 'runAsInvoker' says.
runStarted :: Logger -> (Fd -> Fd -> IO (Either StartFailure ProcessID)) -> IO (Either Text ExitCode)
runStarted logger start =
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
          Left (ExecFailed program errno) -> Right (ExitFailure childErrorStatus) <$ logOutput logger (execFailureOutput program errno)
          Right pid -> do
            let reap = getProcessStatus True False pid
                -- An interrupt may come once the group has ended, which
                -- the kill then fails on.
                quietly action = void (try action :: IO (Either IOException ()))
                stop = uninterruptibleMask_ (quietly (signalProcessGroup sigKILL pid) *> quietly (void reap))
                -- The builder's tree holds the only write ends once this
                -- process closes its own, so the tree's end ends the log.
                follow = hClose toLog *> streamBuildLog fromBuilder logger
            (restore follow *> endGroup logger pid) `onException` stop
            Right . exitOf <$> uninterruptibleMask_ reap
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
