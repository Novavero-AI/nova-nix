-- | The transport a daemon connection runs over on a POSIX system: a
-- connected Unix socket, which the client's end ("Nix.Daemon.Dial") and
-- the daemon's ("Nix.Daemon.Listen") read and write alike.  On Windows
-- the pipe's transport ("Nix.Daemon.Pipe") takes its place.
module Nix.Daemon.Socket
  ( socketTransport,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import Network.Socket (Socket)
import Network.Socket.ByteString (recv)
import qualified Network.Socket.ByteString.Lazy as SocketLazy
import Nix.Daemon.Connection (Transport (..), receiveChunkSize)

-- | A connection's transport over its socket.  A read of nothing is the
-- end of the peer's output, which every read after it gives too.
socketTransport :: Socket -> Transport IO
socketTransport conn =
  Transport
    { transportReceive = (\chunk -> if BS.null chunk then Nothing else Just chunk) <$> recv conn receiveChunkSize,
      transportSend = SocketLazy.sendAll conn . BB.toLazyByteString
    }
