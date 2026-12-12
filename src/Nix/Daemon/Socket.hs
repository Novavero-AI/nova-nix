-- | A daemon connection's Unix socket on a POSIX system: made, bound and
-- connected as upstream's is (unix-domain-socket.cc at 2.36.0), a path
-- too long for a socket address reached through its directory, a failure
-- in upstream's words, and once connected the transport the client's end
-- ("Nix.Daemon.Dial") and the daemon's ("Nix.Daemon.Listen") read and
-- write alike.  On Windows the pipe ("Nix.Daemon.Pipe") takes its place.
module Nix.Daemon.Socket
  ( Addressing (..),
    bindSocket,
    connectSocket,
    addressFailureText,
    withReason,
    quoted,
    socketTransport,
  )
where

import Control.Exception (IOException, mask, onException, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (Errno (..), errnoToIOError, getErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek, poke)
import GHC.IO.Exception (IOException (ioe_description))
import Network.Socket (Socket, close, mkSocket, setNonBlockIfNeeded, withFdSocket)
import Network.Socket.ByteString (recv)
import qualified Network.Socket.ByteString.Lazy as SocketLazy
import Nix.Daemon.Connection (Transport (..), receiveChunkSize)
import System.Posix.Files.ByteString (removeLink)

-- | A socket bound at a path, as upstream's daemon binds its own: what is
-- at the path removed first where it can be, which the bind then meets
-- where it cannot, and the socket given the path as 'addressed' gives
-- one.  Or why it cannot be bound, as upstream says it.
bindSocket :: ByteString -> IO (Either Text Socket)
bindSocket path = do
  _ <- try (removeLink path) :: IO (Either IOException ())
  addressed Bind path

-- | A socket connected to the socket at a path, as upstream's client
-- connects one, given the path as 'addressed' gives one: a listener whose
-- queue of connections is full is waited on, where the system makes a
-- connect wait for room as Linux does, and not failed.  Or why it cannot
-- be connected, as upstream says it.
connectSocket :: ByteString -> IO (Either Text Socket)
connectSocket = addressed Connect

-- | A connection's transport over its socket.  A read of nothing is the
-- end of the peer's output, which every read after it gives too.
socketTransport :: Socket -> Transport IO
socketTransport conn =
  Transport
    { transportReceive = (\chunk -> if BS.null chunk then Nothing else Just chunk) <$> recv conn receiveChunkSize,
      transportSend = SocketLazy.sendAll conn . BB.toLazyByteString
    }

-- | Which of the two a socket is given its path by.
data Addressing
  = -- | A bind, which makes the socket at the path.
    Bind
  | -- | A connect, to the socket at the path.
    Connect

-- | A socket made as upstream makes one, closed on exec and blocking,
-- bound or connected at a path as @nn_unix_address@ does it, which
-- reaches a path too long for a socket address through its directory,
-- and then made non-blocking, as the IO manager reads and writes it.  Or
-- why it cannot be, in upstream's words.
addressed :: Addressing -> ByteString -> IO (Either Text Socket)
addressed addressing path = mask $ \restore ->
  c_nn_unix_socket >>= \fd ->
    if fd < 0
      then Left . withReason "cannot create Unix domain socket" . errnoReason <$> getErrno
      else do
        sock <- mkSocket fd
        given <- restore (withFdSocket sock giveAddress) `onException` close sock
        either (\failure -> Left failure <$ close sock) (\() -> pure (Right sock)) given
  where
    giveAddress fd =
      BS.useAsCString path $ \cPath ->
        alloca $ \errorPtr -> do
          poke errorPtr 0
          outcome <- c_nn_unix_address fd connecting cPath errorPtr
          if outcome == 0
            then Right () <$ setNonBlockIfNeeded fd
            else Left . failureText addressing path outcome . Errno <$> peek errorPtr
    connecting = case addressing of
      Bind -> 0
      Connect -> 1

-- | Why a socket could not be given its path, from the outcome
-- @nn_unix_address@ answers and its errno, as upstream words it.
failureText :: Addressing -> ByteString -> CInt -> Errno -> Text
failureText addressing path outcome errno = case outcome of
  -- The values of nn_unix_outcome in nn_unixsock.h.
  1 -> addressFailureText addressing shown (Just (errnoReason errno))
  2 -> "socket path " <> quoted shown <> " is too long"
  4 -> withReason "creating pipe" (errnoReason errno)
  5 -> withReason "unable to fork" (errnoReason errno)
  _ -> addressFailureText addressing shown Nothing
  where
    shown = TE.decodeUtf8Lenient path

-- | A socket that could not be bound or connected, given its path as it is
-- shown, as upstream words it: the operation and the path in double
-- quotes, then the system's reason where there is one, which a child that
-- failed with none does not give.
addressFailureText :: Addressing -> Text -> Maybe Text -> Text
addressFailureText addressing shownPath = maybe unaddressed (withReason unaddressed)
  where
    unaddressed = "cannot " <> operation <> " to socket at " <> quoted shownPath
    operation = case addressing of
      Bind -> "bind"
      Connect -> "connect"

-- | A step that failed and the system's reason for it, as upstream's
-- @SysError@ joins them.
withReason :: Text -> Text -> Text
withReason step reason = step <> ": " <> reason

-- | The system's reason for an errno, as @strerror@ gives it.
errnoReason :: Errno -> Text
errnoReason errno = T.pack (ioe_description (errnoToIOError "" errno Nothing Nothing))

-- | A path as upstream shows one in a message, in double quotes.
quoted :: Text -> Text
quoted shownPath = "\"" <> shownPath <> "\""

foreign import ccall unsafe "nn_unixsock.h nn_unix_socket"
  c_nn_unix_socket :: IO CInt

-- Safe: a connect waits while the listener's queue is full, and a path too
-- long for the address forks a child and waits for it.
foreign import ccall safe "nn_unixsock.h nn_unix_address"
  c_nn_unix_address :: CInt -> CInt -> CString -> Ptr CInt -> IO CInt
