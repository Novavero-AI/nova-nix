{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The daemon as a Windows service.  A process the Service Control
-- Manager starts for the service connects to it, reports its state, hears
-- its requests to stop, and writes what it says to the Application event
-- log.  A process started any other way, and any process on another
-- system, runs in a console.  'withServiceHost' tells the two apart, and
-- the code it runs is told which it is in a t'ServiceHost'.  On another
-- system a service manager that wants to hear when the daemon listens, as
-- systemd does of a unit of @Type=notify@, is told through the socket it
-- names ('reportRunning').
--
-- == As a service
--
-- The connection to the Service Control Manager is made by a thread that
-- @cbits\/nn_service.c@ starts, which also handles the Service Control
-- Manager's requests, and the service's main function runs on a thread the
-- connection starts, so no Haskell code runs on either: they touch that
-- file's state and kernel events alone.  A process makes the connection
-- once, as Windows allows no more, so a process the Service Control
-- Manager did not start finds that out on its first call of
-- 'withServiceHost' and every later call runs in a console, and a call
-- after a service has run fails.
--
-- The work of the service runs on a thread of its own, and the thread that
-- called 'withServiceHost' waits in a call that returns when the service is
-- asked to stop or the work has ended.  A request to stop, or a system
-- shutdown, is reported as pending to the Service Control Manager and
-- cancels the work as any thread is cancelled, so the daemon ends its
-- connections as it does on any cancellation, and the wait is for them.
-- Only then is the service reported stopped, since the Service Control
-- Manager may end the process once it has been: with exit code 0 where the
-- work ended by that cancellation or returned, and otherwise with the
-- service-specific code 'serviceExitCode' gives the exception that ended
-- it, which the Service Control Manager shows as the service's exit code
-- @ERROR_SERVICE_SPECIFIC_ERROR@.  That exception is thrown on from
-- 'withServiceHost' once the service is reported stopped, and written to
-- the event log first unless it is an exit status, which the command said
-- as it ended the work.  The threads wait beside one another only under
-- GHC's threaded runtime, which nova-nix is built with.
--
-- == The wait to stop
--
-- A service that is asked to stop waits for every build that is running to
-- end, and for the thread that removes what it moved aside from the store's
-- leftover directory, which ends beside them.  'stopWaitSeconds' is how long
-- the Service Control Manager is told to wait for that, and how long an
-- install and an uninstall wait for the service to stop.
--
-- == The event log
--
-- A service has no console, so 'hostLogger' gives it a logger that writes
-- each message to the Application event log under the source
-- 'serviceName', at the level the message has.  The install of the service
-- ("Nix.Daemon.ServiceInstall") registers a message file for the source
-- that renders each event as the message, so the event viewer shows it as
-- written; a source nothing registered shows each message after a note
-- that the source has no description.
module Nix.Daemon.Service
  ( -- * The host
    ServiceHost (InConsole, AsService),
    serviceName,
    withServiceHost,
    reportRunning,

    -- * The wait to stop
    stopWaitSeconds,

    -- * What the service says
    hostLogger,

    -- * How it ends
    Ending (..),
    endingOutcome,
    failureEvent,
    serviceExitCode,
    ServiceFailure (..),
    serviceExitCodes,
  )
where

import Data.Bits (toIntegralSized)
import Data.Text (Text)
import Data.Word (Word32)
import Nix.Builder.LogonSession (slotLogonSeconds, slotReleaseSeconds)
import Nix.Builder.Sandbox.Spawn (helperEndSeconds)
import Nix.Store.TreeWalk (heldNodeWaitSeconds)
import System.Exit (ExitCode (..))
#if defined(mingw32_HOST_OS)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException (ThreadKilled), Exception, SomeException, fromException, mask, onException, throwIO, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.String (CWString, withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Nix.ErrorText (exceptionMessage)
import Nix.Logger (BuildLogDisplay (..), EscapeFilter (..), Level (..), Logger (..), Started (..), filterLogLine)
import Nix.Utf16 (takeUtf16)
import System.Win32.Types (ErrCode, failWith)
#else
import Control.Exception (AsyncException (ThreadKilled), Exception, IOException, SomeException, bracket, fromException, try)
import qualified Data.ByteString.Char8 as BC
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Datagram), close, defaultProtocol, socket)
import Network.Socket.ByteString (sendAllTo)
import Nix.Environment (EnvLookup (..), lookupEnvBytes)
import Nix.ErrorText (exceptionMessage, ioFailureMessage)
import Nix.Logger (Logger, logWarning)
#endif

-- ---------------------------------------------------------------------------
-- The host
-- ---------------------------------------------------------------------------

-- | How the process runs.  'InConsole' is built by anyone; 'AsService' is
-- matched, and 'withServiceHost' alone makes it.
data ServiceHost
  = -- | The host of a process in a console.
    HostConsole
  | -- | The host of a process that is a service.
    HostService
  deriving (Eq, Show)

-- | As any process does: started by a user in a console, or on a system
-- with no services.  Nothing is reported to the Service Control Manager, and
-- the logger the command line gives is the one in use.
pattern InConsole :: ServiceHost
pattern InConsole = HostConsole

-- | As the service the Service Control Manager started the process for.
-- It is matched and never built, so that only a process the Service
-- Control Manager started, which 'withServiceHost' finds, can be in it.
pattern AsService :: ServiceHost
pattern AsService <- HostService

{-# COMPLETE InConsole, AsService #-}

-- | The name of the service, which is also the event source its messages
-- are written under.
serviceName :: Text
serviceName = "nova-nix"

-- | Run an action as the service the Service Control Manager started this
-- process for, or in a console where it did not.  A service is reported as
-- starting by the time the action runs, and as running once the action
-- says so ('reportRunning'); it is reported as stopped once the action has
-- ended, however it ended.  The result is what the action returns, or
-- @Nothing@ where the service was asked to stop, which cancels the action.
-- An exception the action throws, an exit status included, is thrown on by
-- this, once the service is reported stopped.  A connection to the Service
-- Control Manager that fails for any reason but the Service Control
-- Manager's not having started the process is thrown as the failure it is.
-- The name is the service's ('serviceName').
withServiceHost :: Text -> (ServiceHost -> IO a) -> IO (Maybe a)
#if defined(mingw32_HOST_OS)
withServiceHost name action = do
  started <- withCWString (T.unpack name) (`c_service_start` stopWaitMillis)
  case started of
    0 -> runAsService (action HostService)
    code
      | code == errorNotAService -> Just <$> action HostConsole
      | otherwise -> failWith "nn_service_start" code
#else
withServiceHost _ action = Just <$> action HostConsole
#endif

-- | Report the service as running, which it is once it is listening: to the
-- Service Control Manager, and on another system through the socket
-- @NOTIFY_SOCKET@ names, where a service manager set it.  Started any other
-- way it has nothing to report to.  A socket that takes no message is a
-- warning to the logger, since the daemon serves all the same.
reportRunning :: Logger -> ServiceHost -> IO ()
#if defined(mingw32_HOST_OS)
reportRunning _ HostConsole = pure ()
reportRunning _ HostService = do
  reported <- c_service_running
  unless (reported == 0) (failWith "nn_service_running" reported)
#else
reportRunning logger _ =
  lookupEnvBytes "NOTIFY_SOCKET" >>= \case
    -- The address takes a character for each byte.
    EnvValue name -> case BC.unpack name of
      path@('/' : _) -> tell path
      -- An abstract address, which no file has: its first byte is zero.
      '@' : rest -> tell ('\0' : rest)
      _ -> pure ()
    _ -> pure ()
  where
    tell address =
      try (bracket (socket AF_UNIX Datagram defaultProtocol) close $ \sock -> sendAllTo sock "READY=1" (SockAddrUnix address)) >>= \case
        Right () -> pure ()
        Left (err :: IOException) -> logWarning logger ("daemon: the socket NOTIFY_SOCKET names was not told that the daemon is ready: " <> ioFailureMessage err)
#endif

-- ---------------------------------------------------------------------------
-- What the service says
-- ---------------------------------------------------------------------------

-- | The logger a host reports through, given the one the command line
-- uses: that one in a console, and as a service one that writes each
-- message to the Application event log, an error at its error level, a
-- warning at its warning level and any other message at its information
-- level.  A service has no console, so a builder's lines are not written
-- anywhere, and a failed build's report holds the last of them.
hostLogger :: ServiceHost -> Logger -> Logger
hostLogger HostConsole console = console
#if defined(mingw32_HOST_OS)
hostLogger HostService _ = eventLogLogger
#else
hostLogger HostService console = console
#endif

-- ---------------------------------------------------------------------------
-- How it ends
-- ---------------------------------------------------------------------------

-- | The service-specific exit code a service that ended with an exception
-- reports: 0 for @ExitSuccess@, the status of an @ExitFailure@ where it is
-- one a code can hold (1 to 4294967295), and 1 for any other exception.
serviceExitCode :: SomeException -> Word32
serviceExitCode failure = case fromException failure of
  Just ExitSuccess -> 0
  Just (ExitFailure status)
    | Just code <- toIntegralSized status, code /= 0 -> code
  _ -> failureExitCode

-- | The code of a service that failed with an exception that is no exit
-- status, or one whose status is no code.
failureExitCode :: Word32
failureExitCode = 1

-- | An exception that ends a service with the exit codes it names, as a
-- service reports them to the Service Control Manager: the exit code
-- itself, a Win32 error, and the service-specific exit code, which Windows
-- reads only where the exit code is @ERROR_SERVICE_SPECIFIC_ERROR@.  A
-- service whose work failed at a step of a call to Windows says that call's
-- error as its exit code, and names the step in the second.
data ServiceFailure = ServiceFailure !Word32 !Word32
  deriving (Eq, Show)

instance Exception ServiceFailure

-- | The exit code and the service-specific exit code a service that ended
-- with the exception reports: those a t'ServiceFailure' names, 0 and 0 for
-- an end that is no failure, and otherwise @ERROR_SERVICE_SPECIFIC_ERROR@
-- with 'serviceExitCode'.
serviceExitCodes :: SomeException -> (Word32, Word32)
serviceExitCodes failure = case (fromException failure, serviceExitCode failure) of
  (Just (ServiceFailure win32 specific), _) -> (win32, specific)
  (Nothing, 0) -> (0, 0)
  (Nothing, code) -> (errorServiceSpecific, code)

-- | @ERROR_SERVICE_SPECIFIC_ERROR@ (winerror.h): the exit code that says the
-- service-specific exit code holds the error.
errorServiceSpecific :: Word32
errorServiceSpecific = 1066

-- | How a service's work ended, and what it came to: on its own, or after
-- the request to stop that cancelled it, where it may have come to its
-- result before the cancellation reached it.
data Ending a
  = -- | The service was asked to stop, which cancels the work: what the work
    -- came to is the cancellation, unless it came to a result first.
    StopRequested !(Either SomeException a)
  | -- | The work ended with no request to stop.
    WorkEnded !(Either SomeException a)

-- | What a service's work came to, as 'withServiceHost' answers it: its
-- result, @Nothing@ where the request to stop cancelled it, which is how a
-- service ends as it should, or the exception that is a failure of it.  A
-- cancellation that no request to stop made is a failure.
endingOutcome :: Ending a -> Either SomeException (Maybe a)
endingOutcome (WorkEnded result) = Just <$> result
endingOutcome (StopRequested result) = case result of
  Left failure | Just ThreadKilled <- fromException failure -> Right Nothing
  _ -> Just <$> result

-- | What the event log is told of the exception that ended a service's
-- work: its message, or 'Nothing' for an exit status, which the command
-- already said as it ended the work.
failureEvent :: SomeException -> Maybe Text
failureEvent failure = case fromException failure :: Maybe ExitCode of
  Just _ -> Nothing
  Nothing -> Just (exceptionMessage failure)

-- ---------------------------------------------------------------------------
-- The wait to stop
-- ---------------------------------------------------------------------------

-- | How long, in seconds, a service that is asked to stop is given to stop:
-- the time it tells the Service Control Manager to wait, and the time an
-- install and an uninstall wait for it.  Two things end, beside one another,
-- once it is asked to, and the longer of their times is the wait.  The
-- builds that are running wind down ('buildsWindDownSeconds'), and the
-- thread that removes what the service moved aside from the store's
-- leftover directory ends ('leftoverEndSeconds').
stopWaitSeconds :: Int
stopWaitSeconds = max buildsWindDownSeconds leftoverEndSeconds

-- | How long, in seconds, the builds that are running take to end, one
-- after another as each takes these in turn: the build's helper ends the
-- build and sweeps the slot's processes ('helperEndSeconds'), the build
-- directory is removed, giving up at a node that a process holds open after
-- 'heldNodeWaitSeconds', and the slot is released ('slotReleaseSeconds',
-- and the one logon the release makes, 'slotLogonSeconds').
buildsWindDownSeconds :: Int
buildsWindDownSeconds = fromIntegral helperEndSeconds + heldNodeWaitSeconds + slotReleaseSeconds + slotLogonSeconds

-- | How long, in seconds, the thread that empties the leftover directory
-- takes to end once it is asked to: it is ended where it is not in a call
-- of the system, and a call that waits on a node a process holds open, which
-- cannot be interrupted, ends within 'heldNodeWaitSeconds'.
leftoverEndSeconds :: Int
leftoverEndSeconds = heldNodeWaitSeconds

#if defined(mingw32_HOST_OS)
-- ---------------------------------------------------------------------------
-- As a service
-- ---------------------------------------------------------------------------

-- | Run the work of a service that has started, and report the service
-- stopped as it ends.  A failure of the work is written to the event log,
-- unless it is an exit status, and thrown on once the service is reported
-- stopped.
runAsService :: IO a -> IO (Maybe a)
runAsService work = do
  ending <- serveUntilStopped work `onException` stopService (errorServiceSpecific, failureExitCode)
  case endingOutcome ending of
    Right result -> result <$ stopService (0, 0)
    Left failure -> do
      logFailure failure
      stopService (serviceExitCodes failure)
      throwIO failure

-- | Run the work on a thread of its own and wait, in the one call that the
-- Service Control Manager's stop request and the work's end both end.  A
-- stop request cancels the work, and its cancellation, with everything the
-- work releases as it ends, is waited for.  The thread ends the wait
-- before it hands over its outcome, so that nothing it does after this
-- returns uses what is released next.
serveUntilStopped :: IO a -> IO (Ending a)
serveUntilStopped work = mask $ \restore -> do
  ended <- newEmptyMVar
  worker <- forkIO $ do
    result <- attempt (restore work)
    c_service_work_ended
    putMVar ended result
  stop <- c_service_wait_stop
  if stop /= 0
    then do
      killThread worker
      StopRequested <$> takeMVar ended
    else WorkEnded <$> takeMVar ended

-- | An action's result, or the exception that ended it, of whatever kind,
-- so that the thread that runs the work always hands an outcome over.  No
-- exception is lost by it: 'endingOutcome' says which are a service's end and
-- which a failure, which 'runAsService' throws on.
attempt :: IO a -> IO (Either SomeException a)
attempt = try

-- | Report the service stopped with an exit code and a service-specific exit
-- code, both 0 meaning it ended as it was meant to.  A report the Service
-- Control Manager does not take, and a connection to it that does not end in
-- time, are thrown in their own words.  Nothing is written to the event log
-- after the report, since the Service Control Manager may end the process
-- once it has it.
stopService :: (Word32, Word32) -> IO ()
stopService (win32, specific) = do
  reported <- c_service_stopped (fromIntegral win32) (fromIntegral specific)
  unless (reported == 0) (stopFailure reported)

-- | Throw what @nn_service_stopped@ answered where it did not report the
-- service stopped.
stopFailure :: ErrCode -> IO a
stopFailure reported
  | reported == errorJoinTimeout =
      ioError (userError "the service is stopped, but its connection to the Service Control Manager did not end in time")
  | otherwise = failWith "nn_service_stopped" reported

-- | Write an exception that ended the work to the event log, as
-- 'failureEvent' words it.
logFailure :: SomeException -> IO ()
logFailure = mapM_ (writeEvent eventError) . failureEvent

-- | The Win32 error @nn_service_start@ answers where the Service Control
-- Manager did not start the process: @ERROR_FAILED_SERVICE_CONTROLLER_CONNECT@,
-- which @NN_SERVICE_NOT_A_SERVICE@ in @cbits\/nn_service.h@ is too.
errorNotAService :: ErrCode
errorNotAService = 1063

-- | The Win32 error @nn_service_stopped@ answers where the connection to
-- the Service Control Manager did not end in time: @ERROR_TIMEOUT@, which
-- @NN_SERVICE_JOIN_TIMEOUT@ in @cbits\/nn_service.h@ is too.
errorJoinTimeout :: ErrCode
errorJoinTimeout = 1460

-- | 'stopWaitSeconds' in milliseconds, as the Service Control Manager is
-- told it.
stopWaitMillis :: CULong
stopWaitMillis = fromIntegral (stopWaitSeconds * millisecondsPerSecond)

-- | Milliseconds in a second.
millisecondsPerSecond :: Int
millisecondsPerSecond = 1000

-- ---------------------------------------------------------------------------
-- The event log
-- ---------------------------------------------------------------------------

-- | The logger of a service: each message is written to the event log.
eventLogLogger :: Logger
eventLogLogger =
  Logger
    { logAt = \level bytes -> writeEvent (eventLevel level) (eventText bytes),
      logErrorInfo = \level -> writeEvent (eventLevel level) . eventText,
      logBuildDisplay = OmitsBuildLog,
      logBuildLine = const (pure ()),
      logBuilderRuns = pure (),
      logActivity = quietActivity
    }
  where
    quietActivity _ = pure Started {startedLine = const (pure ()), startedActivity = quietActivity, startedStop = pure ()}

-- | A message's text as the event log takes it: its escape sequences
-- dropped, which no reader of the log shows.
eventText :: BS.ByteString -> Text
eventText = TE.decodeUtf8Lenient . filterLogLine DropEscapes

-- | Write a message to the event log at a level ('eventInformation',
-- 'eventWarning', 'eventError'), cut to what an event's string can hold.
writeEvent :: CInt -> Text -> IO ()
writeEvent level message = withCWString (T.unpack (takeUtf16 eventStringLimit message)) (c_service_log level)

-- | The level a message of a logger is written at.
eventLevel :: Level -> CInt
eventLevel LevelError = eventError
eventLevel LevelWarn = eventWarning
eventLevel LevelNotice = eventInformation
eventLevel LevelInfo = eventInformation

-- | The levels @cbits\/nn_service.h@ writes a message at, as the event
-- log's information, warning and error types.
eventInformation, eventWarning, eventError :: CInt
eventInformation = 0
eventWarning = 1
eventError = 2

-- | The most UTF-16 code units one string of an event may hold, which is
-- the characters Windows counts it in.
eventStringLimit :: Int
eventStringLimit = 31839

-- ---------------------------------------------------------------------------
-- Foreign calls
-- ---------------------------------------------------------------------------

-- The calls that wait or reach another process are safe, so they block only
-- the thread that makes them.

foreign import ccall safe "nn_service.h nn_service_start"
  c_service_start :: CWString -> CULong -> IO ErrCode

foreign import ccall safe "nn_service.h nn_service_running"
  c_service_running :: IO ErrCode

foreign import ccall safe "nn_service.h nn_service_wait_stop"
  c_service_wait_stop :: IO CInt

foreign import ccall unsafe "nn_service.h nn_service_work_ended"
  c_service_work_ended :: IO ()

foreign import ccall safe "nn_service.h nn_service_stopped"
  c_service_stopped :: CULong -> CULong -> IO ErrCode

foreign import ccall safe "nn_service.h nn_service_log"
  c_service_log :: CInt -> CWString -> IO ()
#endif
