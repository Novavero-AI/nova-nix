{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | The client's end of a daemon's address: a Unix socket on a POSIX
-- system ("Nix.Daemon.Socket") and a named pipe on Windows
-- ("Nix.Daemon.Pipe"), which 'connectDaemon' connects to and
-- 'connectionTransport' reads and writes as the t'Transport' a client
-- session runs over ("Nix.Daemon.Client").  On Windows the connection is
-- the pipe client's, which refuses a pipe no trusted account made before
-- it sends a byte.  'addressPresence' asks whether anything is at an
-- address without connecting to it.
--
-- On Windows the daemon's default pipe is the service's
-- ("Nix.Daemon.Service"), and a client's open of it starts the service where
-- the service is stopped, as systemd starts upstream's daemon for the first
-- client of its socket.
module Nix.Daemon.Dial
  ( DaemonConnection,
    connectDaemon,
    connectionTransport,
    closeDaemonConnection,
    connectFailureText,
    unservedText,
    AddressPresence (..),
    addressPresence,
  )
where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Nix.Daemon.Connection (Transport)
import Nix.Daemon.Pipe (PipeMissing (..))
import Nix.Daemon.Service (serviceName)
#if !defined(mingw32_HOST_OS)
import Control.Exception (try)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (Errno (..), eNOENT, eNOTDIR)
import GHC.IO.Exception (IOException (ioe_description, ioe_errno))
import Network.Socket (Socket, close)
import Nix.Daemon.Socket (Addressing (Connect), addressFailureText, connectSocket, socketTransport)
import System.Posix.Files.ByteString (getSymbolicLinkStatus)
#endif
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, try)
import qualified Data.Text.Encoding as TE
import qualified Nix.Daemon.Pipe as Pipe
import Nix.Daemon.ServiceInstall (serviceInstalled)
#endif

-- | A connection to a daemon, which 'closeDaemonConnection' closes.
#if defined(mingw32_HOST_OS)
newtype DaemonConnection = DaemonConnection Pipe.PipeConnection
#else
newtype DaemonConnection = DaemonConnection Socket
#endif

-- | Connect to the daemon listening at an address, or say why it cannot
-- be reached, as upstream's client says it.  On a POSIX system the
-- address is a socket's path, connected as "Nix.Daemon.Socket" connects
-- one: a path too long for a socket address is reached through its
-- directory, and a daemon whose queue of connections is full is waited on
-- where the system makes a connect wait, as Linux does.  A connect that
-- fails is said as 'connectFailureText' says it, with the operating
-- system's reason, as in
-- @cannot connect to socket at \"PATH\": Connection refused@; a socket
-- whose file name alone is too long for the address is refused in
-- upstream's words for the system, @socket path \"PATH\" is too long@ on
-- Linux and @cannot connect to socket at \"PATH\"@, with no reason,
-- elsewhere.  On Windows the address is a named pipe's path
-- (@\\\\.\\pipe\\NAME@) and the reason is the pipe client's
-- ("Nix.Daemon.Pipe"), said as 'connectFailureText' says it.  Where the
-- installed service's pipe is missing, the reason goes on as 'unservedText'
-- says it.
connectDaemon :: ByteString -> IO (Either Text DaemonConnection)
#if defined(mingw32_HOST_OS)
connectDaemon address = case Pipe.pipePath address of
  Left reason -> pure (failed reason)
  Right path ->
    Pipe.connectPipe path >>= \case
      Right connection -> pure (Right (DaemonConnection connection))
      Left (Pipe.ConnectFailure missing reason) -> do
        asked <- try (servicePipe path)
        pure . failed $ case asked :: Either IOException Bool of
          Right True -> unservedText missing reason
          _ -> reason
  where
    failed = Left . connectFailureText (TE.decodeUtf8Lenient address)

-- | Whether the pipe at the path is that of the installed service, which
-- listens on the default one.
servicePipe :: Pipe.PipePath -> IO Bool
servicePipe path
  | Right path == Pipe.pipePath Pipe.defaultPipePath = serviceInstalled
  | otherwise = pure False
#else
connectDaemon path = fmap DaemonConnection <$> connectSocket path
#endif

-- | A connection's transport.  A read of nothing is the end of the
-- daemon's output, which every read after it gives too.
connectionTransport :: DaemonConnection -> Transport IO
#if defined(mingw32_HOST_OS)
connectionTransport (DaemonConnection conn) = Pipe.connectionTransport conn
#else
connectionTransport (DaemonConnection conn) = socketTransport conn
#endif

-- | Close the connection.
closeDaemonConnection :: DaemonConnection -> IO ()
#if defined(mingw32_HOST_OS)
closeDaemonConnection (DaemonConnection conn) = Pipe.closeConnection conn
#else
closeDaemonConnection (DaemonConnection sock) = close sock
#endif

-- | Whether anything is at an address, which a client asks to decide
-- whether to go through a daemon.
data AddressPresence
  = -- | Something is there: a socket's path names an entry, a pipe's
    -- name is in the machine's pipes, or the service that listens on it is
    -- installed.  Whether a daemon answers is not known.
    AddressPresent
  | -- | Nothing is.
    AddressAbsent
  deriving (Eq, Show)

-- | Whether anything is at the address, without connecting to it, as
-- upstream's @auto@ store looks for the daemon's socket: the address
-- itself, a link not followed, on a POSIX system, and on Windows the
-- list of the machine's pipes ("Nix.Daemon.Pipe.pipePresent"), since
-- opening a pipe takes one of its instances.  Where the daemon's default pipe
-- is not listed, the service is there if it is installed, whether or not it is
-- disabled, since the store is the service's.  An address that names a
-- missing entry, or one below something that is not a directory, is
-- absent; so is a pipe's path that is not one.  Any other failure to
-- look, such as a directory the process may not search, is thrown as
-- upstream words it: @getting status of "PATH": REASON@, the path as it is
-- given, shown as UTF-8 where it is, and the operating system's reason.
addressPresence :: ByteString -> IO AddressPresence
#if defined(mingw32_HOST_OS)
addressPresence address = case Pipe.pipePath address of
  Left _ -> pure AddressAbsent
  Right path -> do
    listed <- Pipe.pipePresent path
    there <- if listed then pure True else servicePipe path
    pure (if there then AddressPresent else AddressAbsent)
#else
addressPresence path =
  try (getSymbolicLinkStatus path) >>= \case
    Right _ -> pure AddressPresent
    Left failure
      | fmap Errno (ioe_errno failure) `elem` [Just eNOENT, Just eNOTDIR] -> pure AddressAbsent
      | otherwise -> ioError (userError ("getting status of \"" <> T.unpack (TE.decodeUtf8Lenient path) <> "\": " <> ioe_description failure))
#endif

-- | A connection that cannot be made, given the address as it is shown
-- and the reason, as upstream's client words it for a socket and as
-- "Nix.Daemon.Socket" says a connect that fails: the socket named in
-- double quotes, then the reason.  On Windows the address is a named
-- pipe's and the message says so.
connectFailureText :: Text -> Text -> Text
#if defined(mingw32_HOST_OS)
connectFailureText shownAddress reason = "cannot connect to named pipe at \"" <> shownAddress <> "\": " <> reason
#else
connectFailureText shownAddress = addressFailureText Connect shownAddress . Just
#endif

-- | The reason a connection to the installed service's pipe failed, given
-- whether the pipe is missing and Windows' reason: that reason, and for a
-- missing pipe what it says of the service and what to do about it.
unservedText :: PipeMissing -> Text -> Text
unservedText missing reason = case missing of
  NotMissing -> reason
  MissingAtOnce -> reason <> theService <> "is stopped, and Windows starts it for no command, as while an install, an upgrade or an uninstall changes it: wait for that command, or run it again if it was cut short; otherwise an administrator sets the service up again with nova-nix daemon install and the --store it was installed with"
  MissingAfterWait -> reason <> theService <> "was asked to start and has not: it says why in the Application event log, under the source " <> serviceName <> "; try again, and if it stays so, an administrator starts it with: Start-Service " <> serviceName
  where
    theService = " The service " <> serviceName <> ", which listens there, "
