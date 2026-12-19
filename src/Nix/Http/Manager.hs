{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The HTTP manager every download and upload goes through, its requests
-- and connections routed as upstream's curl routes them for the proxy
-- variables of the environment ("Nix.Http.Proxy").
--
-- The routing is upstream's at each hop of a transfer, a redirect
-- included, through http-client's public hooks: the request is given its
-- HTTP proxy, and its credentials as @Proxy-Authorization@, which
-- http-client sends on the @CONNECT@ of an @https@ URL, and a connection
-- to a host a SOCKS proxy reaches is made through it, with the SOCKS4,
-- SOCKS4a or SOCKS5 exchange curl makes (lib\/socks.c at curl 8.23.0),
-- the TLS of an @https@ URL on top.  nova-nix offers a SOCKS5 proxy no
-- GSS-API, which upstream's libcurl offers when it links a GSS-API
-- library, as nixpkgs builds it, so a proxy that requires GSS-API
-- refuses nova-nix.  A failed SOCKS exchange is an
-- 'IOException' naming the proxy and curl's words for the failure, which
-- http-client raises as the connection's failure, so it is retried as
-- upstream retries one; so is a Unix socket's path too long for the
-- system's socket address, which curl refuses before it connects.  A
-- refused proxy fails the request before it connects
-- ('Nix.Http.Proxy.ProxyRefusal').  A request given a proxy's credentials
-- redacts them when it is shown.
--
-- A transfer reads the variables as it starts, as curl does, and goes
-- through the manager made for them and for its timeouts, which is made
-- once and kept for the process, so the connections of transfers that
-- share both are pooled, as those of http-client-tls's global manager
-- are.  A manager holds one TLS context, which its TLS connections share.
--
-- Each connection is made within the connect timeout and then watched
-- for the stall timeout ("Nix.Http.Timeout"), in place of http-client's
-- own wait for a response to begin, which a manager here does not set.
-- A wait that runs out of time is ended where it waits, by the thread
-- waiting, and no other thread acts on its socket: nothing but the
-- connection closes a socket, so none is closed twice, or under a wait,
-- or by its handle once the system has given the handle to another
-- socket ('waitWithin').  On Linux and macOS a timeout interrupts the
-- wait; on Windows, whose socket calls block where no exception reaches,
-- the waiting thread gives the socket the time it has.  A name's
-- resolution, a foreign call, cannot be ended, so a connection still
-- resolving when its time runs out fails once the resolver answers.  An
-- exchange on a pooled connection starts its speed check afresh, as each
-- of curl's requests does: an exchange is the writing of a request and
-- the reading of its response, so a write that follows a read starts the
-- next one.
--
-- Each socket a connection is made on is marked so that no program this
-- process starts inherits it ('closeOnExec'), as upstream marks each of
-- curl's (@cloexecCallback@ in filetransfer.cc at 2.36.0), before it
-- connects: the one http-client opens for a plain connection, which it
-- hands over then, and every other, which is opened here.  The connection
-- package, which http-client-tls makes a TLS connection by, hands over no
-- socket it opens, so a TLS connection is made here, as http-client-tls
-- makes one (@getTlsConnection@ and @getTlsProxyConnection@), on a socket
-- connected as that package connects one ('hostSocket').  The setting a
-- TLS connection through an HTTP proxy is made by is named by
-- http-client's internal module alone, which http-client-tls sets it
-- through.  A socket that cannot be marked fails its connection, and the
-- transfer is not retried ('unmarkedSocket').
module Nix.Http.Manager
  ( transferManager,
    routeRequest,
    UnmarkedSocket (..),
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (Exception (..), IOException, SomeAsyncException (..), SomeException, bracketOnError, catch, throwIO, toException, try, tryJust)
import Control.Monad (filterM, unless, when)
import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Default.Class (def)
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word16, Word64, Word8)
import Foreign.C.Types (CSize (..))
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (ioe_description))
import qualified Network.Connection as NC
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Connection (connectionClose, connectionRead, connectionWrite), managerTlsProxyConnection, throwHttp)
import qualified Network.HTTP.Client.TLS as HTTPS
import Network.HTTP.Types.Header (hProxyAuthorization)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Nix.Http.Proxy
  ( ProxyCredentials (..),
    ProxyEndpoint (..),
    ProxyEnvironment,
    ProxyRoute (..),
    SocksPlace (..),
    SocksProxy (..),
    SocksVersion (..),
    TransferScheme (..),
    inetPton4,
    inetPton6,
    proxyRoute,
    readProxyEnvironment,
  )
import Nix.Http.Timeout
  ( ConnectPhase (..),
    SpeedCheck,
    TransferTimeout (..),
    TransferTimeouts,
    connectLimitMicros,
    newSpeedCheck,
    speedCheckAllowance,
    speedCheckWaited,
    stallLimitSeconds,
  )
import System.IO.Error (mkIOError)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
#if defined(mingw32_HOST_OS)
import Data.Word (Word32)
import Foreign.C.Types (CInt)
import Foreign.Ptr (intPtrToPtr)
import System.Win32.Types (BOOL, DWORD, HANDLE, failIfFalse_)
#endif

-- | The manager for the proxy variables the environment holds now and the
-- timeouts given: the one made for them before, or a new one.
transferManager :: TransferTimeouts -> IO HTTP.Manager
transferManager timeouts = do
  env <- readProxyEnvironment
  let key = (env, timeouts)
  modifyMVar transferManagers $ \managers -> case Map.lookup key managers of
    Just manager -> pure (managers, manager)
    Nothing -> do
      manager <- newTransferManager env timeouts
      pure (Map.insert key manager managers, manager)

-- | The manager made for each set of proxy variables and timeouts a
-- transfer had.  One map serves the whole process: making the 'MVar' is
-- the only effect of the 'unsafePerformIO', and does not depend on when
-- it runs, and @NOINLINE@ keeps GHC from inlining the application and so
-- making the 'MVar' more than once.
transferManagers :: MVar (Map (ProxyEnvironment, TransferTimeouts) HTTP.Manager)
transferManagers = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE transferManagers #-}

-- | A manager whose requests and connections go where curl's would for
-- the proxy variables given, and give up waiting when curl's would for
-- the timeouts given: http-client-tls's settings over one TLS context,
-- with no wait of http-client's own for a response to begin, each request
-- given the proxy its URL's route names ('routeRequest'), and each
-- connection made through the SOCKS proxy the route to its host names, or
-- straight to the host, within the connect timeout and watched for the
-- stall timeout ('timedConnection').  A connection to an HTTP proxy is
-- one to a host whose route is that proxy, so it goes straight there.
newTransferManager :: ProxyEnvironment -> TransferTimeouts -> IO HTTP.Manager
newTransferManager env timeouts = do
  context <- NC.initConnectionContext
  let settings = HTTPS.mkManagerSettingsContext (Just context) tlsSettings Nothing
      timed = timedConnection timeouts
  HTTP.newManager
    (HTTP.managerSetProxy HTTP.proxyFromRequest settings)
      { HTTP.managerModifyRequest = routeRequest env,
        HTTP.managerResponseTimeout = HTTP.responseTimeoutNone,
        HTTP.managerRawConnection = pure (\address host port -> timed (\sockets -> rawConnection sockets address host port)),
        HTTP.managerTlsConnection = pure (\address host port -> timed (\sockets -> tlsConnection context sockets address host port)),
        HTTP.managerTlsProxyConnection = pure (\connect checkAnswer origin address proxyHost proxyPort -> timed (\sockets -> tunnelConnection context sockets connect checkAnswer origin address proxyHost proxyPort))
      }
  where
    -- The plain connection of an @http@ URL's route.  http-client hands
    -- the host over as the request's bytes, one character a byte.
    rawConnection sockets address host port = case proxyRoute env PlainScheme (BS8.pack host) of
      Right (SocksRoute socks) ->
        bracketOnError (socksSocket sockets socks host port) Socket.close (`HTTP.socketConnection` chunkSize)
      _ -> plainConnection sockets address host port
    -- The TLS connection of an @https@ URL's route: TLS on a socket the
    -- route's SOCKS proxy has connected to the host, or on one connected
    -- to it.
    tlsConnection context sockets _ host port =
      bracketOnError reached Socket.close $ \sock ->
        bracketOnError (NC.connectFromSocket context sock (connectionParams host port (Just tlsSettings))) NC.connectionClose clientConnection
      where
        reached = case proxyRoute env SecureScheme (BS8.pack host) of
          Right (SocksRoute socks) -> socksSocket sockets socks host port
          _ -> hostSocket sockets (HTTP.strippedHostName host) port
    -- The TLS connection of an @https@ URL through an HTTP proxy: the
    -- @CONNECT@ http-client wrote, sent on a socket connected to the
    -- proxy, the proxy's answer, which http-client checks, and then TLS
    -- with the origin.  http-client gives the proxy's port and not the
    -- origin's, so the connection is named by the origin's host and the
    -- proxy's port, as http-client-tls names it.
    tunnelConnection context sockets connect checkAnswer origin _ proxyHost proxyPort =
      bracketOnError (hostSocket sockets (HTTP.strippedHostName proxyHost) proxyPort) Socket.close $ \sock ->
        bracketOnError (NC.connectFromSocket context sock (connectionParams origin proxyPort Nothing)) NC.connectionClose $ \connection -> do
          NC.connectionPut connection connect
          tunnel <- clientConnection connection
          checkAnswer tunnel *> NC.connectionSetSecure context connection tlsSettings
          pure tunnel
    connectionParams host port secure =
      NC.ConnectionParams
        { NC.connectionHostname = HTTP.strippedHostName host,
          NC.connectionPort = fromIntegral (port :: Int),
          NC.connectionUseSecure = secure,
          NC.connectionUseSocks = Nothing
        }
    -- A connection of the connection package as one of http-client's, as
    -- http-client-tls's @convertConnection@ makes it.
    clientConnection connection =
      HTTP.makeConnection
        (NC.connectionGetChunk connection)
        (NC.connectionPut connection)
        -- Closing TLS writes to the socket, which may be gone by then.
        (NC.connectionClose connection `catch` \(_ :: IOException) -> pure ())
    chunkSize = 8192

-- | http-client-tls's default TLS settings, its @tlsManagerSettings@'s.
tlsSettings :: NC.TLSSettings
tlsSettings = def

-- | http-client's plain connection to a host, each socket it opens
-- told to the connection's sockets and marked ('closeOnExec') as it hands
-- the socket over, between its opening and its connect
-- ('HTTP.rawConnectionModifySocket').  http-client takes a failure there
-- as that address's and goes on to the next, as curl goes on past a
-- socket its callback refused, but only an 'IOException': on any other
-- its connect waits for an answer no attempt gives.  So a socket that
-- cannot be marked fails its address with the system's failure, and the
-- connection then fails as 'unmarkedSocket' fails it, whatever the other
-- addresses did; and one opened once the time to connect has run out
-- fails its address as 'socketOpened' fails it.
plainConnection :: ConnectionSockets -> Maybe Socket.HostAddress -> String -> Int -> IO HTTP.Connection
plainConnection sockets address host port = do
  unmarked <- newIORef Nothing
  open <- HTTP.rawConnectionModifySocket $ \sock -> do
    socketOpened sockets sock
    closeOnExec sock `catch` \failure -> writeIORef unmarked (Just failure) *> throwIO failure
  connection <- open address host port `catch` \(failure :: IOException) -> readIORef unmarked >>= maybe (throwIO failure) unmarkedSocket
  readIORef unmarked >>= traverse_ (\failure -> HTTP.connectionClose connection *> unmarkedSocket failure)
  pure connection

-- | A request with the HTTP proxy its URL's route names, and its
-- credentials, and with none when the route names none; a refused proxy
-- fails it, as the 'Nix.Http.Proxy.ProxyRefusal' inside an
-- 'HTTP.InternalException'.
-- http-client asks again at each redirect, with the request the last hop
-- made, so a proxy and credentials from before are dropped first.  The
-- credentials' header is redacted when the request is shown, as
-- http-client redacts @Authorization@.
routeRequest :: ProxyEnvironment -> HTTP.Request -> IO HTTP.Request
routeRequest env request = case proxyRoute env scheme (HTTP.host request) of
  Left refusal -> throwIO (HTTP.HttpExceptionRequest request (HTTP.InternalException (toException refusal)))
  Right (HttpProxyRoute endpoint credentials) ->
    pure (maybe id authorized credentials direct {HTTP.proxy = Just (HTTP.Proxy (endpointHost endpoint) (endpointPort endpoint))})
  Right _ -> pure direct
  where
    scheme = if HTTP.secure request then SecureScheme else PlainScheme
    direct =
      request
        { HTTP.proxy = Nothing,
          HTTP.requestHeaders = filter ((/= hProxyAuthorization) . fst) (HTTP.requestHeaders request),
          HTTP.redactHeaders = Set.insert hProxyAuthorization (HTTP.redactHeaders request)
        }
    authorized (ProxyCredentials user password) = HTTP.applyBasicProxyAuth user password

-- ---------------------------------------------------------------------------
-- Timeouts
-- ---------------------------------------------------------------------------

-- | The sockets one connection has opened, each told to it as it opens
-- ('socketOpened') with what restores the waits the system was given for
-- it, when the connection was begun, and the microseconds it may take to
-- be made, if it has a limit.
data ConnectionSockets = ConnectionSockets !(MVar [(Socket.Socket, IO ())]) !Word64 !(Maybe Int)

-- | A connection made by the action given within the connect timeout,
-- each socket the action opens told to the connection's sockets, and,
-- when the stall timeout is on, each of its waits watched for it
-- ('stallWatched').
timedConnection :: TransferTimeouts -> (ConnectionSockets -> IO HTTP.Connection) -> IO HTTP.Connection
timedConnection timeouts connect = do
  started <- getMonotonicTimeNSec
  cell <- newMVar []
  let sockets = ConnectionSockets cell started (connectLimitMicros timeouts)
  connection <- withinConnectTime sockets (connect sockets)
  case stallLimitSeconds timeouts of
    Nothing -> pure connection
    Just limit -> openSockets sockets >>= \opened -> stallWatched limit opened connection

-- | Tell a connection's sockets of one that has opened, before it
-- connects, giving the system the time the connection has left for it
-- ('connectingWithin').  Once that time has run out the socket is not
-- taken, and the address it was opened for fails as one whose connect
-- timed out does, with an 'IOException', which every route takes as that
-- address's failure and closes the socket for, as its opener.
socketOpened :: ConnectionSockets -> Socket.Socket -> IO ()
socketOpened (ConnectionSockets cell started limit) sock = do
  now <- getMonotonicTimeNSec
  let left = (\micros -> toInteger micros - toInteger (now - started) `div` nanosPerMicro) <$> limit
  case left of
    Just remaining | remaining <= 0 -> ioError (mkIOError TimeExpired "connect" Nothing Nothing)
    _ -> do
      restore <- maybe (pure (pure ())) (connectingWithin sock) left
      modifyMVar_ cell (pure . ((sock, restore) :))

-- | The sockets a connection made has open: the one it is made on, the
-- sockets of the addresses it gave up on being closed by whoever opened
-- them before the connection was made.
openSockets :: ConnectionSockets -> IO [Socket.Socket]
openSockets (ConnectionSockets cell _ _) = filterM isOpen . map fst =<< readMVar cell
  where
    isOpen sock = Socket.withFdSocket sock (pure . (/= -1))

-- | Make a connection within the connection's time, as curl measures it
-- from when the connection was begun.  When it runs out the connection
-- fails with how far it had come, its name resolved once a socket has
-- opened ('ConnectTimedOut'), inside an 'HTTP.ConnectionFailure', as
-- http-client raises a failure to connect; one made as the time ran out
-- is closed, by this, its owner.  Once a connection is made, the waits
-- the system was given for its socket are restored to the system's own.
-- A name's resolution, a foreign call, cannot be ended, so a connection
-- still resolving when its time runs out fails once the resolver answers.
withinConnectTime :: ConnectionSockets -> IO HTTP.Connection -> IO HTTP.Connection
withinConnectTime (ConnectionSockets _ _ Nothing) connect = connect
withinConnectTime (ConnectionSockets cell started (Just micros)) connect = do
  made <- trySync (timeout micros connect)
  ended <- getMonotonicTimeNSec
  opened <- readMVar cell
  let elapsed = toInteger (ended - started) `div` nanosPerMicro
      outOfTime = HTTP.throwHttp (HTTP.ConnectionFailure (toException (ConnectTimedOut (if null opened then Resolving else Connecting) (elapsed `div` microsPerMilli))))
      inTime = elapsed < toInteger micros
  case made of
    Right (Just connection)
      | inTime -> connection <$ traverse_ restoreWaits opened
      | otherwise -> trySync (HTTP.connectionClose connection) *> outOfTime
    Right Nothing -> outOfTime
    Left failure
      | inTime -> throwIO failure
      | otherwise -> outOfTime
  where
    restoreWaits (sock, restore) = Socket.withFdSocket sock $ \fd -> when (fd /= -1) restore

-- | Which way a watched connection last moved bytes, and the speed check
-- of the exchange under way.
data Exchange = Exchange !Direction !SpeedCheck

-- | Which way a wait moves bytes.
data Direction = Reading | Writing
  deriving (Eq)

-- | A connection each of whose waits is watched for the stall timeout's
-- seconds: each read and each write is a wait, ended once it outlasts what
-- the exchange's speed check, a t'SpeedCheck', allows ('waitWithin'), when
-- it fails with 'TransferTooSlow' inside an 'HTTP.InternalException'.
-- The check counts every byte a wait moves, a request's and a response's
-- head among them, since the connection reads no HTTP, where curl counts
-- only bodies; and its seconds are those spent waiting, the time the
-- connection's reader spends between reads not counting, where upstream
-- pauses a transfer whose reader is slow, which it then does not check.
-- A write that follows a read begins the next exchange, whose check
-- starts afresh.  A long write is made a slice at a time ('slices'), so
-- its bytes count as they move.  The waits are those of the connection
-- http-client was given, read and written through the fields of
-- http-client's internal module, the one that names them.  One thread uses
-- a connection at a time, and the next takes it from http-client's pool,
-- so the exchange is handed over in an 'MVar'.
stallWatched :: Word16 -> [Socket.Socket] -> HTTP.Connection -> IO HTTP.Connection
stallWatched limit sockets connection = do
  watch <- newMVar (Exchange Writing (newSpeedCheck limit))
  HTTP.makeConnection
    (waiting watch Reading (HTTP.connectionRead connection) BS.length)
    (traverse_ (\slice -> waiting watch Writing (HTTP.connectionWrite connection slice) (const (BS.length slice))) . slices)
    (HTTP.connectionClose connection)
  where
    waiting :: MVar Exchange -> Direction -> IO a -> (a -> Int) -> IO a
    waiting watch direction wait moved = do
      outcome <- modifyMVar watch $ \(Exchange previous current) -> do
        let check = if direction == Writing && previous == Reading then newSpeedCheck limit else current
        started <- getMonotonicTimeNSec
        result <- waitWithin direction (speedCheckAllowance check) sockets wait
        ended <- getMonotonicTimeNSec
        let elapsed = toInteger (ended - started) `div` nanosPerMicro
        pure $ case result of
          Just value | Just after <- speedCheckWaited elapsed (moved value) check -> (Exchange direction after, Just value)
          _ -> (Exchange direction check, Nothing)
      maybe (HTTP.throwHttp (HTTP.InternalException (toException (TransferTooSlow limit)))) pure outcome

-- | The bytes of a write as the slices it is made in, each one wait.
slices :: ByteString -> [ByteString]
slices bytes
  | BS.length bytes <= writeSliceBytes = [bytes]
  | otherwise = let (slice, rest) = BS.splitAt writeSliceBytes bytes in slice : slices rest

-- | The most bytes one wait of a watched write sends.
writeSliceBytes :: Int
writeSliceBytes = 65536

-- | Run an action, giving its synchronous exception as the 'Left'; an
-- asynchronous one, an interrupt among them, passes as it came.
trySync :: IO a -> IO (Either SomeException a)
trySync = tryJust $ \failure -> case fromException failure of
  Just (SomeAsyncException _) -> Nothing
  Nothing -> Just failure

nanosPerMicro, microsPerMilli :: Integer
nanosPerMicro = 1000
microsPerMilli = 1000

-- | Run one wait of a connection on its sockets for at most the
-- microseconds given: 'Nothing' when they ran out, or the wait's own
-- outcome.  No thread acts on a socket but the one waiting on it, so the
-- wait's socket is never closed under it, nor its handle reused while it
-- still names it, and nothing but the connection closes it.
waitWithin :: Direction -> Integer -> [Socket.Socket] -> IO a -> IO (Maybe a)

-- | Give the system the microseconds a connection has left for a socket
-- that is about to connect, and what restores the system's own waits.
connectingWithin :: Socket.Socket -> Integer -> IO (IO ())
#if defined(mingw32_HOST_OS)
-- On Windows network's socket calls block in foreign calls, which no
-- exception reaches, so the system ends a wait itself: the waiting thread
-- gives the socket its receive or send timeout, the time the wait has, and
-- a wait that fails once that has passed ran out of it.
waitWithin direction micros sockets wait
  | micros <= 0 = pure Nothing
  | otherwise = do
      traverse_ (\sock -> Socket.setSockOpt sock option (systemMillis micros)) sockets
      started <- getMonotonicTimeNSec
      outcome <- trySync wait
      ended <- getMonotonicTimeNSec
      case outcome of
        Right value -> pure (Just value)
        Left failure
          | toInteger (ended - started) `div` nanosPerMicro > micros -> pure Nothing
          | otherwise -> throwIO failure
  where
    option = case direction of
      Reading -> Socket.RecvTimeOut
      Writing -> Socket.SendTimeOut

-- TCP gives up connecting once TCP_MAXRT's seconds have passed, and the
-- exchanges of a proxy and of TLS that make the rest of the connection
-- end at the receive and send timeouts.  A socket that is not TCP's, a
-- SOCKS proxy's Unix socket, has no TCP_MAXRT, and connects at once.
connectingWithin sock micros = do
  given <- try (Socket.getSockOpt sock tcpMaxRetransmission) :: IO (Either IOException CInt)
  traverse_ (const (Socket.setSockOpt sock tcpMaxRetransmission (fromInteger (min (toInteger (maxBound :: CInt)) ((micros + microsPerSecond - 1) `div` microsPerSecond)) :: CInt))) given
  setWaits (systemMillis micros)
  pure (traverse_ (Socket.setSockOpt sock tcpMaxRetransmission) given *> setWaits 0)
  where
    setWaits :: Word32 -> IO ()
    setWaits millis = Socket.setSockOpt sock Socket.RecvTimeOut millis *> Socket.setSockOpt sock Socket.SendTimeOut millis
    microsPerSecond = 1000000

-- | A wait of so many microseconds as Windows takes one for a socket:
-- milliseconds in a DWORD, one past the microseconds' last whole one, so
-- that a wait ended by it has outlasted them.  0 is no limit there, and
-- never results.
systemMillis :: Integer -> Word32
systemMillis micros = fromInteger (min (toInteger (maxBound :: Word32)) (micros `div` microsPerMilli + 1))

-- | Windows' TCP_MAXRT, at IPPROTO_TCP: the seconds TCP retransmits for,
-- a connection's first segment among them, before it gives up.
tcpMaxRetransmission :: Socket.SocketOption
tcpMaxRetransmission = Socket.SockOpt 6 5
#else
-- On Linux and macOS a wait is on the runtime's I/O manager, which a
-- timeout interrupts where it waits, in the thread waiting.
waitWithin _ micros _ wait
  | micros <= 0 = pure Nothing
  | otherwise = timeout (fromInteger (min micros (toInteger (maxBound :: Int)))) wait

-- The connection's own timeout ends its waits ('withinConnectTime').
connectingWithin _ _ = pure (pure ())
#endif

-- ---------------------------------------------------------------------------
-- SOCKS
-- ---------------------------------------------------------------------------

-- | A socket connected to a SOCKS proxy, and how a failure of the
-- exchange on it is raised: an 'IOException' naming the proxy.
data SocksExchange = SocksExchange !Socket.Socket !(forall a. String -> IO a)

-- | A socket the SOCKS proxy given has connected to the host and port,
-- by curl's exchange for its version (lib\/socks.c).
socksSocket :: ConnectionSockets -> SocksProxy -> String -> Int -> IO Socket.Socket
socksSocket sockets (SocksProxy version place credentials) host port =
  bracketOnError (proxySocket sockets place) Socket.close $ \sock -> do
    let exchange = SocksExchange sock (socksFailure place)
    case version of
      Socks4 -> socks4 exchange credentials target port
      Socks4a -> socks4a exchange credentials target port
      Socks5 -> socks5 exchange credentials version target port
      Socks5h -> socks5 exchange credentials version target port
    pure sock
  where
    target = HTTP.strippedHostName host

-- | A failure of a SOCKS proxy, in curl's words after the proxy's name.
socksFailure :: SocksPlace -> String -> IO a
socksFailure place message = ioError (userError ("the SOCKS proxy " <> placeName place <> ": " <> message))

-- | The SOCKS4 request: the host resolved here to an IPv4 address, and
-- the proxy user as the user ID.
socks4 :: SocksExchange -> Maybe ProxyCredentials -> String -> Int -> IO ()
socks4 exchange@(SocksExchange _ failure) credentials target port = do
  addresses <- resolve exchange target
  address <- case [a | Socket.SockAddrInet _ a <- addresses] of
    a : _ -> pure a
    [] -> failure ("SOCKS4 connection to " <> shownName target <> " not supported")
  user <- socks4User exchange credentials
  let (a, b, c, d) = Socket.hostAddressToTuple address
  send exchange (BS.pack ([4, 1] <> portBytes port <> [a, b, c, d]) <> user)
  socks4Reply exchange

-- | The SOCKS4a request: an address of @0.0.0.1@, the proxy user as the
-- user ID, then the host's name, which the proxy resolves.
socks4a :: SocksExchange -> Maybe ProxyCredentials -> String -> Int -> IO ()
socks4a exchange@(SocksExchange _ failure) credentials target port = do
  when (length target + 1 > 255) (failure "SOCKS4: too long hostname")
  user <- socks4User exchange credentials
  send exchange (BS.pack ([4, 1] <> portBytes port <> [0, 0, 0, 1]) <> user <> BS8.pack target <> BS.singleton 0)
  socks4Reply exchange

-- | The user ID of a SOCKS4 request, ended by a zero byte: the proxy's
-- user, of at most 255 bytes, or none.
socks4User :: SocksExchange -> Maybe ProxyCredentials -> IO ByteString
socks4User (SocksExchange _ failure) credentials = case credentials of
  Just (ProxyCredentials user _)
    | BS.length user > 255 -> failure "Too long SOCKS proxy username"
    | otherwise -> pure (user <> BS.singleton 0)
  Nothing -> pure (BS.singleton 0)

-- | A SOCKS4 reply: version 0, then 90 for a granted request, or the
-- reason it was refused, then the port and address it names.
socks4Reply :: SocksExchange -> IO ()
socks4Reply exchange@(SocksExchange _ failure) = do
  reply <- receiveBytes exchange 8
  case reply of
    [version, code, portHigh, portLow, a, b, c, d] -> do
      let destination = show a <> "." <> show b <> "." <> show c <> "." <> show d <> ":" <> show (fromIntegral portHigh * 256 + fromIntegral portLow :: Int)
          refused reason = failure ("cannot complete SOCKS4 connection to " <> destination <> ". (" <> show code <> "), " <> reason)
      unless (version == 0) (failure "SOCKS4 reply has wrong version, version should be 0.")
      case code of
        90 -> pure ()
        91 -> refused "request rejected or failed."
        92 -> refused "request rejected because SOCKS server cannot connect to identd on the client."
        93 -> refused "request rejected because the client program and identd report different user-ids."
        _ -> refused "Unknown."
    _ -> failure closedEarly

-- | The SOCKS5 exchange: the methods (none, and a user and password when
-- the proxy has credentials, however empty, but no GSS-API), the user and
-- password when the proxy picks them, and the request, the host resolved here for @socks5@, an IPv6
-- address first, and given as it is for @socks5h@: an address as one,
-- and any other host as a name for the proxy to resolve.
socks5 :: SocksExchange -> Maybe ProxyCredentials -> SocksVersion -> String -> Int -> IO ()
socks5 exchange@(SocksExchange _ failure) credentials version target port = do
  when (version == Socks5h && length target > 255) (failure "SOCKS5: the destination hostname is too long to be resolved remotely by the proxy.")
  let methods = 0 : [2 | Just _ <- [credentials]]
  send exchange (BS.pack ([5, fromIntegral (length methods)] <> methods))
  chosen <- receiveBytes exchange 2
  case chosen of
    [5, method] -> case method of
      0 -> pure ()
      1 -> failure "SOCKS5 GSSAPI per-message authentication is not supported."
      2 -> authenticate
      255 -> failure "No authentication method was acceptable."
      _ -> failure "Unknown SOCKS5 mode attempted to be used by server."
    [_, _] -> failure "Received invalid version in initial SOCKS5 response."
    _ -> failure closedEarly
  destination <- if version == Socks5h then pure (asGiven target) else resolvedHere target
  send exchange (BS.pack [5, 1, 0] <> destination <> BS.pack (portBytes port))
  reply <- receiveBytes exchange 8
  -- What is left of the address the reply binds after its first eight
  -- bytes, which the stream starts after.
  remaining <- case reply of
    replyVersion : code : _ : addressType : firstAddressByte : _ -> do
      unless (replyVersion == 5) (failure "SOCKS5 reply has wrong version, version should be 5.")
      unless (code == 0) (failure ("cannot complete SOCKS5 connection to " <> shownName target <> ". (" <> show code <> ")"))
      case addressType of
        1 -> pure (4 + 4 + 2 - 8)
        3 -> pure (4 + 1 + fromIntegral firstAddressByte + 2 - 8)
        4 -> pure (4 + 16 + 2 - 8)
        _ -> failure "SOCKS5 reply has wrong address type."
    _ -> failure closedEarly
  _ <- receive exchange remaining
  pure ()
  where
    -- RFC 1929's user and password, each at most 255 bytes, empty when
    -- the proxy has no credentials and picks them anyway, as curl sends.
    authenticate = do
      let (user, password) = maybe (BS.empty, BS.empty) (\(ProxyCredentials u p) -> (u, p)) credentials
      when (BS.length user > 255) (failure "Excessive username length for proxy auth")
      when (BS.length password > 255) (failure "Excessive password length for proxy auth")
      send exchange (BS.pack [1, fromIntegral (BS.length user)] <> user <> BS.singleton (fromIntegral (BS.length password)) <> password)
      status <- receiveBytes exchange 2
      case status of
        [_, 0] -> pure ()
        [subnegotiation, code] -> failure ("User was rejected by the SOCKS5 server (" <> show subnegotiation <> " " <> show code <> ").")
        _ -> failure closedEarly
    -- The host as @socks5h@ gives it (@socks5_req1_init@).
    asGiven name
      | ':' `elem` name, Just address <- inetPton6 (BS8.pack name) = BS.cons 4 address
      | Just address <- inetPton4 (BS8.pack name) = BS.pack (1 : wordBytes address)
      | otherwise = BS.pack [3, fromIntegral (length name)] <> BS8.pack name
    -- The host resolved here (@socks5_resolving@).
    resolvedHere name = do
      addresses <- resolve exchange name
      case ([a | Socket.SockAddrInet6 _ _ a _ <- addresses], [a | Socket.SockAddrInet _ a <- addresses]) of
        (a : _, _) -> pure (BS.pack (4 : ipv6Bytes a))
        ([], a : _) -> let (w, x, y, z) = Socket.hostAddressToTuple a in pure (BS.pack [1, w, x, y, z])
        ([], []) -> failure ("Failed to resolve \"" <> shownName name <> "\" for SOCKS5 connect.")
    ipv6Bytes address =
      let (a, b, c, d, e, f, g, h) = Socket.hostAddress6ToTuple address
       in concatMap (\w -> [fromIntegral (w `shiftR` 8), fromIntegral (w .&. 0xff)]) [a, b, c, d, e, f, g, h]
    wordBytes w = [fromIntegral (w `shiftR` 24), fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 8), fromIntegral w]

-- | The addresses a host resolves to here, or the exchange's failure in
-- curl's words when it resolves to none.
resolve :: SocksExchange -> String -> IO [Socket.SockAddr]
resolve (SocksExchange _ failure) name = do
  infos <- Socket.getAddrInfo (Just streamHints) (Just name) Nothing `catch` \(_ :: IOException) -> pure []
  case infos of
    [] -> failure ("Could not resolve host: " <> shownName name)
    _ -> pure (map Socket.addrAddress infos)

-- | A port's two bytes, the high one first.
portBytes :: Int -> [Word8]
portBytes port = [fromIntegral (port `shiftR` 8), fromIntegral port]

-- | Send bytes on the exchange's socket.
send :: SocksExchange -> ByteString -> IO ()
send (SocksExchange sock _) = SocketBS.sendAll sock

-- | Exactly so many bytes from the exchange's socket, or its failure in
-- curl's words (@socks_recv@) when the proxy closes before they come.
receive :: SocksExchange -> Int -> IO ByteString
receive (SocksExchange sock failure) count = go BS.empty
  where
    go got
      | BS.length got >= count = pure got
      | otherwise = do
          more <- SocketBS.recv sock (count - BS.length got)
          if BS.null more then failure closedEarly else go (got <> more)

-- | 'receive' as the bytes, for a reply read field by field.
receiveBytes :: SocksExchange -> Int -> IO [Word8]
receiveBytes exchange count = BS.unpack <$> receive exchange count

-- | curl's words for a proxy that closes before its reply is whole.
closedEarly :: String
closedEarly = "Failed to receive SOCKS response, proxy closed connection"

-- | A socket connected to the SOCKS proxy: a Unix socket, or a stream to
-- its host and port, without Nagle's delay, as http-client and curl make
-- theirs.  A Unix socket's path and its terminating zero must fit the
-- socket address's room for them, as curl's @Curl_unix2addr@ requires
-- before it connects; network's 'Socket.SockAddrUnix' takes each
-- character of the path as one byte, so the path's bytes are the ones the
-- proxy's URL named.
proxySocket :: ConnectionSockets -> SocksPlace -> IO Socket.Socket
proxySocket sockets place = case place of
  SocksUnixSocket path -> do
    when (BS.length path + 1 > fromIntegral c_nn_unix_path_size) (socksFailure place "Unix socket path too long")
    streamSocket sockets Socket.AF_UNIX Socket.defaultProtocol (Socket.SockAddrUnix (BS8.unpack path))
  SocksAt (ProxyEndpoint host port) ->
    bracketOnError (connectedSocket sockets (BS8.unpack host) port) Socket.close $ \sock -> do
      Socket.setSocketOption sock Socket.NoDelay 1
      pure sock

-- | The size of a Unix socket address's room for a path and its
-- terminating zero (@sun_path@), on this system.
foreign import ccall unsafe "nn_unixsock.h nn_unix_path_size"
  c_nn_unix_path_size :: CSize

-- | How a SOCKS proxy is named in a failure.
placeName :: SocksPlace -> String
placeName place = shownBytes $ case place of
  SocksUnixSocket path -> path
  SocksAt (ProxyEndpoint host port) -> (if BS8.elem ':' host then "[" <> host <> "]" else host) <> ":" <> BS8.pack (show port)

-- | Bytes as a message shows them: decoded as UTF-8, leniently, as
-- nova-nix shows text it only displays.
shownBytes :: ByteString -> String
shownBytes = T.unpack . TE.decodeUtf8Lenient

-- | A host's name as a message shows it.  http-client and the proxy's
-- endpoint give a name as its bytes, one character a byte, which is what
-- goes on the wire.
shownName :: String -> String
shownName = shownBytes . BS8.pack

-- | A stream socket connected to the host and port, trying each address
-- the name resolves to in turn until one connects.
connectedSocket :: ConnectionSockets -> String -> Int -> IO Socket.Socket
connectedSocket sockets host port = Socket.getAddrInfo (Just streamHints) (Just host) (Just (show port)) >>= tryEach
  where
    tryEach infos = case infos of
      [] -> ioError (userError ("the proxy " <> shownName host <> " resolves to no address"))
      [info] -> addressSocket sockets info
      info : rest -> try (addressSocket sockets info) >>= either (\(_ :: IOException) -> tryEach rest) pure

-- | A stream socket connected to the host and port as the connection
-- package's @connectTo@ connects one, so a TLS connection is made, and
-- fails, as one of http-client-tls's: to each address the name resolves
-- to, of the families this machine has an address of, in turn until one
-- connects.  A name that resolves to no address fails with that
-- package's 'NC.HostNotResolved', and one none of whose addresses
-- connects with its 'NC.HostCannotConnect', which holds each address's
-- failure, the last first.
hostSocket :: ConnectionSockets -> String -> Int -> IO Socket.Socket
hostSocket sockets host port = Socket.getAddrInfo (Just hints) (Just host) (Just (show port)) >>= tryEach []
  where
    hints = streamHints {Socket.addrFlags = [Socket.AI_ADDRCONFIG]}
    tryEach failures infos = case infos of
      info : rest -> try (addressSocket sockets info) >>= either (\failure -> tryEach (failure : failures) rest) pure
      []
        | null failures -> throwIO (NC.HostNotResolved host)
        | otherwise -> throwIO (NC.HostCannotConnect host failures)

-- | A stream socket connected to an address a name resolved to.
addressSocket :: ConnectionSockets -> Socket.AddrInfo -> IO Socket.Socket
addressSocket sockets info = streamSocket sockets (Socket.addrFamily info) (Socket.addrProtocol info) (Socket.addrAddress info)

-- | A stream socket of a family and protocol connected to an address,
-- told to the connection's sockets as it opens ('socketOpened'), which no
-- program this process starts inherits ('closeOnExec').  One that cannot
-- be marked fails the connection at once ('unmarkedSocket'), whatever
-- addresses are left to try.
streamSocket :: ConnectionSockets -> Socket.Family -> Socket.ProtocolNumber -> Socket.SockAddr -> IO Socket.Socket
streamSocket sockets family protocol address =
  bracketOnError (Socket.socket family Socket.Stream protocol) Socket.close $ \sock -> do
    socketOpened sockets sock
    closeOnExec sock `catch` unmarkedSocket
    Socket.connect sock address
    pure sock

-- | A socket that could not be marked so that no program this process
-- starts inherits it ('closeOnExec'), with the system's failure, shown in
-- upstream's words.  The connection fails with it ('unmarkedSocket'), and
-- the transfer is not retried: upstream fails the transfer with the
-- mark's failure, whatever the host's other addresses did, and never
-- retries it (@cloexecCallback@ and @finish@ in filetransfer.cc at
-- 2.36.0).
newtype UnmarkedSocket = UnmarkedSocket IOException
  deriving (Show)

instance Exception UnmarkedSocket where
  displayException (UnmarkedSocket failure) = closeOnExecFailure <> ": " <> ioe_description failure

-- | Fail a connection with a socket that could not be marked: as the
-- t'UnmarkedSocket' inside an 'HTTP.ConnectionFailure', which http-client
-- gives the request when it raises it, as it raises a failure to connect.
unmarkedSocket :: IOException -> IO a
unmarkedSocket = HTTP.throwHttp . HTTP.ConnectionFailure . toException . UnmarkedSocket

-- | Have no program this process starts inherit a socket, as upstream's
-- @closeOnExec@ has none inherit one of curl's (libutil's
-- file-descriptor.cc for each system at 2.36.0): on POSIX the socket is
-- closed on exec, and on Windows, where a program started with its
-- handles inherited has every socket network opens, its handle is no
-- longer one to inherit.  network opens a socket unmarked and takes no
-- flag for it, so the mark is a call of its own once the socket is open,
-- as curl's is where the system has no @SOCK_CLOEXEC@ (lib\/cf-socket.c
-- at curl 8.23.0), and a program another thread starts between the two
-- calls inherits the socket.
closeOnExec :: Socket.Socket -> IO ()

-- | Upstream's words for a failure of its @closeOnExec@, before the
-- system's.
closeOnExecFailure :: String
#if defined(mingw32_HOST_OS)
closeOnExec sock = Socket.withFdSocket sock $ \handle ->
  failIfFalse_ "SetHandleInformation" (c_SetHandleInformation (intPtrToPtr (fromIntegral handle)) handleFlagInherit 0)

closeOnExecFailure = "changing handle inheritability"

-- | @HANDLE_FLAG_INHERIT@, the flag of a handle a program started with
-- its handles inherited has.
handleFlagInherit :: DWORD
handleFlagInherit = 1

-- | Set the flags of a handle that the mask names to the values given.
foreign import ccall unsafe "windows.h SetHandleInformation"
  c_SetHandleInformation :: HANDLE -> DWORD -> DWORD -> IO BOOL
#else
closeOnExec sock = Socket.withFdSocket sock Socket.setCloseOnExecIfNeeded

closeOnExecFailure = "setting close-on-exec flag"
#endif

-- | Hints for a name a stream connects to.
streamHints :: Socket.AddrInfo
streamHints = Socket.defaultHints {Socket.addrSocketType = Socket.Stream}
