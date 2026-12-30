{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Where a daemon listens for clients, as upstream's daemon does on a
-- POSIX system: a Unix socket at upstream's path, created with the
-- directories above it and made writable by every user, so the
-- directory's own mode decides who reaches it.  Each connection is
-- served on a thread of its own, its peer's identity read from the
-- socket and judged by "Nix.Daemon.Auth" unless the daemon was told to
-- trust or not trust every client.  The listener stops the connections it
-- serves as it stops, and waits for them.
--
-- On Windows the daemon listens on a named pipe ("Nix.Daemon.Pipe"),
-- each client connecting to an instance of its own, and the next
-- instance made as one connects.  The client is named by the account it
-- connected as, which the pipe gives as the client connects, so a client
-- is judged before anything is read from it, and one the daemon refuses
-- holds neither its instance nor its thread.  The daemon does not watch a
-- Windows client for its hangup: the work for a client that has gone
-- stops when the daemon next fails to send to it, and a collection that
-- waits for other processes asks the pipe whether its client is still
-- there between its attempts.
module Nix.Daemon.Listen
  ( TrustOverride (..),
    DaemonOptions (..),
    daemonSocketPath,
    authSettingsFor,
    Listener,
    ListenFailure (..),
    listenFailureText,
    openListener,
    closeListener,
    serveListener,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder.BuildUser (defaultBuildUsersGroup, processPrivilege)
import Nix.Config (NixConfig (..))
import Nix.Daemon.Auth (AuthSettings (..))
import qualified Nix.Daemon.Auth as Auth
import Nix.Daemon.Connection (ConnectionEnd (..), Transport)
import Nix.Daemon.Protocol (Trust (..))
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.Http (exceptionMessage)
import Nix.Logger (Logger, logMessage)
#if !defined(mingw32_HOST_OS)
import Data.Bifunctor (bimap)
import Nix.StateDir (readSystemStateDirectoryBytes)
import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import Control.Exception (Exception (..), IOException, asyncExceptionFromException, asyncExceptionToException, bracket, catch, finally, mask, mask_, onException, try)
import Control.Monad (forever, when)
import Data.Bits ((.&.))
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Data.Word (Word32)
import GHC.IO.Exception (ioe_description)
import Network.Socket (Socket, accept, close, listen, withFdSocket)
import Nix.Daemon.Socket (bindSocket, quoted, socketTransport, withReason)
import Nix.HostPath (hostPathFromBytes, hostPathText)
import qualified System.Directory.OsPath as OsDir
import qualified System.OsPath as OP
import System.Posix.Files.ByteString (setFileMode)
import System.Posix.IO (FdOption (CloseOnExec), closeFd, createPipe, setFdOption)
import qualified System.Posix.User.ByteString as Posix
#endif
#if defined(mingw32_HOST_OS)
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, myThreadId, threadDelay)
import Control.Exception (IOException, finally, mask_, onException, toException, try)
import Data.Foldable (traverse_)
import qualified Nix.Daemon.Pipe as Pipe
#endif
#if defined(darwin_HOST_OS)
import Foreign.C.Types (CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Data.Word (Word8)
#endif

-- ---------------------------------------------------------------------------
-- Options
-- ---------------------------------------------------------------------------

-- | Whether the daemon trusts its clients by who they are or by what it
-- was told.
data TrustOverride
  = -- | Trust every client, without reading who it is.
    ForceTrusted
  | -- | Trust no client, without reading who it is.
    ForceUntrusted
  | -- | Admit and trust each client as @trusted-users@ and
    -- @allowed-users@ say.
    DefaultTrust
  deriving (Eq, Show)

-- | How a daemon admits each client and what it does with one it admits.
data DaemonOptions = DaemonOptions
  { doTrust :: !TrustOverride,
    doAuth :: !AuthSettings,
    -- | Serve one admitted client, trusted or not, over its connection.
    doServe :: !(Trust -> Transport IO -> IO ConnectionEnd)
  }

-- | The socket a daemon listens on unless it is told another, as
-- upstream's names it for the local store: @NIX_DAEMON_SOCKET_PATH@ when
-- it is set and not empty, and otherwise @daemon-socket\/socket@ in the
-- system state directory ("Nix.StateDir"), where a relative
-- @NIX_STATE_DIR@ is refused.  On Windows it is a named pipe:
-- @NIX_DAEMON_SOCKET_PATH@ when it is set and not empty, and otherwise
-- @\\\\.\\pipe\\nova-nix-daemon@.
daemonSocketPath :: IO (Either Text ByteString)
daemonSocketPath =
  lookupEnvBytes "NIX_DAEMON_SOCKET_PATH" >>= \case
    EnvValue path | path /= "" -> pure (Right path)
#if defined(mingw32_HOST_OS)
    _ -> pure (Right Pipe.defaultPipePath)
#else
    _ -> fmap (<> "/" <> socketBelowStateDir) <$> readSystemStateDirectoryBytes
#endif

-- | The admission settings a daemon's configuration gives, the build
-- users' group, where none is set, @nixbld@ for a daemon run as root and,
-- on Windows, for the service that can start a process as another account,
-- and none otherwise, as upstream's defaults it ("Nix.Builder.BuildUser").
authSettingsFor :: NixConfig -> IO AuthSettings
authSettingsFor config = AuthSettings (ncTrustedUsers config) (ncAllowedUsers config) . buildUsersGroup <$> processPrivilege
  where
    buildUsersGroup privilege = fromMaybe (defaultBuildUsersGroup privilege) (ncBuildUsersGroup config)

#if !defined(mingw32_HOST_OS)
-- | Where the socket is beneath the system state directory.
socketBelowStateDir :: ByteString
socketBelowStateDir = "daemon-socket/socket"
#endif

-- ---------------------------------------------------------------------------
-- Serving
-- ---------------------------------------------------------------------------

-- | A socket a daemon listens on, or on Windows a named pipe: the
-- instance waiting for the next client, until the listener is closed.
#if defined(mingw32_HOST_OS)
newtype Listener = Listener (MVar (Maybe Pipe.PipeInstance))
#else
newtype Listener = Listener Socket
#endif

-- | Why a daemon cannot listen at its address, which says whose words
-- the failure is in.
data ListenFailure
  = -- | The socket could not be made, bound or listened on, as upstream's
    -- daemon says it.
    SocketFailure !Text
  | -- | The named pipe could not be listened on, in nova-nix's own words,
    -- as upstream has no daemon on Windows.
    PipeFailure !Text
  deriving (Eq, Show)

-- | What is said of a failure to listen, whoever's words it is in.
listenFailureText :: ListenFailure -> Text
listenFailureText = \case
  SocketFailure said -> said
  PipeFailure said -> said

-- | Make the socket at a path and listen on it, or say why not
-- ('SocketFailure').  On Windows the path is a named pipe's,
-- @\\\\.\\pipe\\NAME@, and a pipe some process already has is refused
-- ('PipeFailure').
openListener :: ByteString -> IO (Either ListenFailure Listener)
#if defined(mingw32_HOST_OS)
openListener path = case Pipe.pipePath path of
  Left reason -> pure (Left (refused reason))
  Right pipe -> Pipe.listenPipe pipe >>= either (pure . Left . refused) (fmap (Right . Listener) . newMVar . Just)
  where
    refused reason = PipeFailure ("cannot listen on '" <> TE.decodeUtf8Lenient path <> "': " <> reason)
#else
openListener path = bimap SocketFailure Listener <$> listenAt path
#endif

-- | Stop listening, once the thread serving the listener has stopped.  The
-- socket's file stays, as upstream's daemon leaves it.  On Windows the
-- pipe's waiting instance is closed, and the pipe goes once its last
-- connection does.
closeListener :: Listener -> IO ()
#if defined(mingw32_HOST_OS)
closeListener (Listener waiting) = modifyMVar_ waiting (\held -> Nothing <$ traverse_ Pipe.closeInstance held)
#else
closeListener (Listener sock) = close sock
#endif

-- | Serve each client that connects, until the thread running this is
-- stopped, which stops every connection it is serving and waits for each
-- to end.  The line each connection is accepted with, and the reason one
-- is refused or fails its handshake, go to the logger.
serveListener :: Logger -> DaemonOptions -> Listener -> IO a
#if defined(mingw32_HOST_OS)
serveListener logger options (Listener waiting) = withConnections (`acceptFrom` 0)
  where
    -- A closed listener has no instance to wait on, which ends the loop.
    -- A failure to take one client is said and the loop waits, so a pipe
    -- that keeps failing is not spun on, and goes on; one that fails
    -- 'acceptFailureLimit' times in a row has failed for good, which ends
    -- the loop.
    acceptFrom spawn failures =
      readMVar waiting >>= \case
        Nothing -> ioError (userError "the listener is closed")
        Just inst ->
          try (Pipe.awaitClient inst >> handOver spawn inst) >>= \case
            Right () -> acceptFrom spawn (0 :: Int)
            Left (err :: IOException) -> do
              logMessage logger ("error: while processing connection: accepting connection: " <> exceptionMessage (toException err))
              if failures + 1 >= acceptFailureLimit
                then ioError (userError ("accepting connections failed " <> show acceptFailureLimit <> " times in a row, the last with: " <> T.unpack (exceptionMessage (toException err))))
                else threadDelay acceptRetryMicros >> acceptFrom spawn (failures + 1)
    -- The next instance is made before the connected one is handed to
    -- its thread, so the pipe always has an instance of the daemon's and
    -- no other process can make it anew.  Where none can be made, the
    -- client is let go and its instance waits again.
    handOver spawn connected =
      mask_ $
        Pipe.nextInstance connected >>= \case
          Left reason -> do
            Pipe.dropClient connected
            logMessage logger ("error: while processing connection: accepting connection: " <> reason)
          Right fresh -> do
            modifyMVar_ waiting (\_ -> pure (Just fresh))
            spawn (serveClient logger options connected `finally` Pipe.closeInstance connected) `onException` Pipe.closeInstance connected
#else
serveListener logger options (Listener sock) = withConnections (forever . acceptOne)
  where
    -- Masked from the accept to the thread's start, so a connection the
    -- loop accepts as it is stopped is still closed; the wait in accept
    -- stays interruptible.  A failure to take one client is said and the
    -- loop waits, since accept fails again at once while the process has
    -- no file descriptor left, until a connection being served ends.
    acceptOne spawn =
      mask_ (accept sock >>= \(conn, _) -> spawn (serveClient logger options conn `finally` close conn) `onException` close conn)
        `catch` \(err :: IOException) -> do
          logMessage logger ("error: while processing connection: accepting connection: " <> exceptionMessage (toException err))
          threadDelay acceptRetryMicros
#endif

-- | How long, in microseconds, the daemon's accept loop waits after an
-- accept that fails.
acceptRetryMicros :: Int
acceptRetryMicros = 500 * 1000

-- | Run the accept loop with what it spawns each connection's thread by,
-- and on the way out stop every connection still being served and wait
-- for each to finish.
withConnections :: ((IO () -> IO ()) -> IO a) -> IO a
withConnections body = do
  live <- newMVar Map.empty
  body (spawn live) `finally` stopAll live
  where
    spawn :: MVar (Map ThreadId (MVar ())) -> IO () -> IO ()
    spawn live action = mask_ $ modifyMVar_ live $ \running -> do
      done <- newEmptyMVar
      thread <- forkIOWithUnmask (\unmask -> unmask action `finally` finished live done)
      pure (Map.insert thread done running)
    finished live done = do
      me <- myThreadId
      modifyMVar_ live (pure . Map.delete me)
      putMVar done ()
    stopAll live = do
      running <- readMVar live
      mapM_ killThread (Map.keys running)
      mapM_ takeMVar (Map.elems running)

#if defined(mingw32_HOST_OS)
-- | Serve one client of the pipe: read who it is, which the pipe gives as
-- the client connects, admit the client, say so, and serve it, or say why
-- not.  A client that is refused is closed without a byte read from it.
serveClient :: Logger -> DaemonOptions -> Pipe.PipeInstance -> IO ()
serveClient logger options conn = case doTrust options of
  ForceTrusted -> serveAdmitted Nothing (Auth.Admitted Trusted Nothing)
  ForceUntrusted -> serveAdmitted Nothing (Auth.Admitted NotTrusted Nothing)
  DefaultTrust ->
    Pipe.clientAccount conn >>= \case
      Left reason -> logMessage logger ("error: while processing connection: " <> reason)
      Right peer -> Auth.admitAccount Pipe.systemAccounts (doAuth options) peer >>= serveAdmitted (Auth.accountProcess peer)
  where
    serveAdmitted process admission = case admission of
      Auth.Refused reason -> logMessage logger ("error: while processing connection: " <> reason)
      Auth.Admitted trust _ -> do
        logMessage logger (Auth.acceptedMessage process admission)
        try (doServe options trust (Pipe.instanceTransport conn)) >>= \case
          Left (err :: IOException) -> logMessage logger ("error: " <> exceptionMessage (toException err))
          Right (HandshakeFailed reason) -> logMessage logger ("error: " <> reason)
          Right _ -> pure ()

-- | How many accepts that fail in a row end the daemon's accept loop.
acceptFailureLimit :: Int
acceptFailureLimit = 10
#else
-- | How many connections may wait to be accepted, as upstream's daemon
-- lets them.
listenBacklog :: Int
listenBacklog = 100

-- | The mode the socket gets, every user's read and write, so the
-- directory around it decides who can reach it.
socketMode :: Word32
socketMode = 0o666

-- | Make the socket as upstream's daemon makes it: the directory it is
-- in, with those above it, then bound ('bindSocket'), a path too long for
-- a socket address through its directory, given 'socketMode', and
-- listening, each failure in upstream's words.
listenAt :: ByteString -> IO (Either Text Socket)
listenAt path = case hostPathFromBytes path of
  Nothing -> pure (Left ("cannot bind to socket at " <> shown <> ": not a path"))
  Just osPath ->
    let directory = OP.takeDirectory osPath
     in calling ("creating directory " <> quoted (hostPathText directory)) (OsDir.createDirectoryIfMissing True directory) `andThen` \() ->
          bindSocket path `andThen` \sock ->
            let ready =
                  calling ("setting permissions on " <> shown) (setFileMode path (fromIntegral socketMode)) `andThen` \() ->
                    calling ("cannot listen on socket " <> shown) (listen sock listenBacklog)
             in (ready `onException` close sock) >>= either (\failure -> Left failure <$ close sock) (\() -> pure (Right sock))
  where
    shown = quoted (TE.decodeUtf8Lenient path)
    andThen step next = step >>= either (pure . Left) next
    -- A system call that failed and the system's reason.
    calling what action = either (\(err :: IOException) -> Left (withReason what (T.pack (ioe_description err)))) Right <$> try action

-- | Serve one client: admit it, say so, and serve it, or say why not.
serveClient :: Logger -> DaemonOptions -> Socket -> IO ()
serveClient logger options conn = do
  (peer, admission) <- case doTrust options of
    ForceTrusted -> pure (Auth.unknownPeer, Auth.Admitted Trusted Nothing)
    ForceUntrusted -> pure (Auth.unknownPeer, Auth.Admitted NotTrusted Nothing)
    DefaultTrust -> do
      peer <- peerOf conn
      (,) peer <$> Auth.admitPeer systemUsers (doAuth options) peer
  case admission of
    Auth.Refused reason -> logMessage logger ("error: while processing connection: " <> reason)
    Auth.Admitted trust _ -> do
      logMessage logger (Auth.acceptedMessage (Auth.peerProcess peer) admission)
      ended <- try (try (watchingHangup conn (doServe options trust (socketTransport conn))))
      case ended of
        Left (err :: IOException) -> logMessage logger ("error: " <> exceptionMessage (toException err))
        Right (Left ClientHungUp) -> pure ()
        Right (Right (HandshakeFailed reason)) -> logMessage logger ("error: " <> reason)
        Right (Right _) -> pure ()

-- | The client of the connection being served hung up.  It is thrown to
-- the connection's thread as an interrupt is, so the work it was doing
-- for the client stops and every resource it held is released, as
-- upstream's daemon stops a client's work when the client goes.
data ClientHungUp = ClientHungUp
  deriving (Show)

instance Exception ClientHungUp where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

-- | Run an action while a thread watches the socket for its client to
-- hang up ("nn_hangup.h"), which stops the action with t'ClientHungUp'.
-- The watch ends as the action does: closing the pipe's write end wakes
-- the watcher, which is waited for, so no hangup is thrown once this
-- returns.  Both ends of the pipe are closed on exec, so a builder does
-- not hold the end whose closing stops the watch.
watchingHangup :: Socket -> IO a -> IO a
watchingHangup conn action = do
  serving <- myThreadId
  watched <- newEmptyMVar
  bracket createPipe (closeFd . fst) $ \(notifyEnd, stopEnd) ->
    mask $ \restore -> do
      let started = do
            setFdOption notifyEnd CloseOnExec True
            setFdOption stopEnd CloseOnExec True
            forkIO (watch serving notifyEnd `finally` putMVar watched ())
      _ <- started `onException` closeFd stopEnd
      restore action `finally` (closeFd stopEnd *> awaitWatch watched)
  where
    watch serving notifyEnd = do
      outcome <- withFdSocket conn (\fd -> c_wait_hangup fd (fromIntegral notifyEnd))
      when (outcome == hungUp) (throwTo serving ClientHungUp)
    -- A hangup the watcher saw as the action ended arrives here, and the
    -- connection is ending anyway.
    awaitWatch watched = takeMVar watched `catch` \ClientHungUp -> awaitWatch watched

-- | What 'c_wait_hangup' answers for a hangup.
hungUp :: CInt
hungUp = 1

foreign import ccall safe "nn_hangup.h nn_wait_hangup" c_wait_hangup :: CInt -> CInt -> IO CInt

-- | What the socket says of its peer, read as upstream's daemon reads it
-- ("nn_peer.h"): its process, its user and its group, each where the
-- system gives it, as Linux and macOS give all three.  What the system
-- does not give, or fails to read, is not known, which is no failure.
peerOf :: Socket -> IO Auth.Peer
peerOf conn =
  withFdSocket conn $ \fd ->
    alloca $ \process ->
      alloca $ \user ->
        alloca $ \group -> do
          known <- c_peer_info fd process user group
          let whereKnown bit value = if known .&. bit /= 0 then Just <$> peek value else pure Nothing
          Auth.Peer <$> whereKnown processKnown process <*> whereKnown userKnown user <*> whereKnown groupKnown group

-- | The bits 'c_peer_info' answers with, one for each of a peer's
-- process, user and group it read: @enum nn_peer_known@ in "nn_peer.h".
processKnown, userKnown, groupKnown :: CInt
processKnown = 1
userKnown = 2
groupKnown = 4

foreign import ccall unsafe "nn_peer.h nn_peer_info" c_peer_info :: CInt -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO CInt

-- | The system's users and groups, an entry that is not there and one
-- that cannot be read alike missing.
systemUsers :: Auth.UserDatabase IO
systemUsers =
  Auth.UserDatabase
    { Auth.udUserName = \uid -> entry (Posix.userName <$> Posix.getUserEntryForID (fromIntegral uid)),
      Auth.udGroupName = \gid -> entry (Posix.groupName <$> Posix.getGroupEntryForID (fromIntegral gid)),
      Auth.udGroup = \name -> entry ((\group -> Auth.GroupEntry (fromIntegral (Posix.groupID group)) (Posix.groupMembers group)) <$> Posix.getGroupEntryForName name),
      Auth.udMembership = membership
    }
  where
    entry query = either (\(_ :: IOException) -> Nothing) Just <$> try query

-- | Whether the directory counts a user a member of a group, as macOS
-- answers apart from a group's member list; elsewhere there is no such
-- answer.
membership :: Word32 -> Word32 -> IO (Maybe Bool)
#if defined(darwin_HOST_OS)
membership uid gid =
  allocaBytes uuidSize $ \userUuid ->
    allocaBytes uuidSize $ \groupUuid ->
      alloca $ \isMember -> do
        userMapped <- c_mbr_uid_to_uuid (fromIntegral uid) userUuid
        groupMapped <- c_mbr_gid_to_uuid (fromIntegral gid) groupUuid
        if userMapped /= 0 || groupMapped /= 0
          then pure Nothing
          else do
            checked <- c_mbr_check_membership userUuid groupUuid isMember
            if checked /= 0 then pure Nothing else Just . (/= 0) <$> peek isMember

-- | The size of a @uuid_t@.
uuidSize :: Int
uuidSize = 16

foreign import ccall safe "membership.h mbr_uid_to_uuid" c_mbr_uid_to_uuid :: CUInt -> Ptr Word8 -> IO CInt

foreign import ccall safe "membership.h mbr_gid_to_uuid" c_mbr_gid_to_uuid :: CUInt -> Ptr Word8 -> IO CInt

foreign import ccall safe "membership.h mbr_check_membership" c_mbr_check_membership :: Ptr Word8 -> Ptr Word8 -> Ptr CInt -> IO CInt
#else
membership _ _ = pure Nothing
#endif
#endif
