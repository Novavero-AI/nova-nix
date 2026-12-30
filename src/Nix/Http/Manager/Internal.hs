{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | How "Nix.Http.Manager" makes its managers and connections, with the
-- parts its tests reach beside the ones it exports: the managers a
-- process keeps, a t'TransferManagers', and a connection raced over a
-- host's addresses ('connectAddresses').  Everything else imports
-- "Nix.Http.Manager", which says what the manager does.
module Nix.Http.Manager.Internal
  ( -- * Managers
    transferManager,
    TransferManagers,
    newTransferManagers,
    ServerTrust (..),
    systemTrust,
    managerFor,
    keptManagerCount,
    managersKept,
    connectionsPerHost,

    -- * Connections
    attemptOrder,
    connectAddresses,
    ConnectPlace (..),
    plainConnectionOver,

    -- * Routing
    routeRequest,
    UnmarkedSocket (..),
  )
where

import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (Exception (..), IOException, SomeAsyncException (..), SomeException, bracketOnError, catch, finally, mask, onException, throwIO, toException, try, tryJust, uninterruptibleMask_)
import Control.Monad (filterM, unless, void, when)
import Data.Bits (shiftR, toIntegralSized, (.&.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Internal as BSI
import qualified Data.ByteString.Lazy as LBS
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (isDigit)
import Data.Default.Class (def)
import Data.Foldable (traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Void (Void, absurd)
import Data.Word (Word16, Word64, Word8)
import Foreign.C.Types (CInt, CSize (..))
import Foreign.Ptr (castPtr, plusPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOErrorType (TimeExpired), IOException (ioe_description, ioe_errno))
import qualified Network.Connection as NC
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Connection, managerTlsProxyConnection, throwHttp)
import qualified Network.HTTP.Client.TLS as HTTPS
import Network.HTTP.Types.Header (hProxyAuthorization)
import Network.HTTP.Types.Status (Status, mkStatus, statusCode)
import qualified Network.Socket as Socket
import qualified Network.TLS as TLS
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
    TimedOutResponse (..),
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
import System.X509 (getSystemCertificateStore)
#if defined(mingw32_HOST_OS)
import Foreign.Ptr (intPtrToPtr)
import Nix.Http.SystemTrust (systemRefusals)
import System.Environment (lookupEnv)
import System.Win32.Types (BOOL, DWORD, HANDLE, failIfFalse_)
#else
import Foreign.C.Error (Errno (..), eTIMEDOUT)
#endif

-- ---------------------------------------------------------------------------
-- Managers
-- ---------------------------------------------------------------------------

-- | The manager for the proxy variables the environment holds now and the
-- timeouts given, of the process's managers: the one kept for them, or a
-- new one.
transferManager :: TransferTimeouts -> IO HTTP.Manager
transferManager = managerFor processManagers

-- | The process's managers, their servers judged as the system judges
-- them.  Making the managers' 'MVar' is the only effect of the
-- 'unsafePerformIO', and does not depend on when it runs, and @NOINLINE@
-- keeps GHC from inlining the application and so making it more than once.
processManagers :: TransferManagers
processManagers = unsafePerformIO (newTransferManagers systemTrust)
{-# NOINLINE processManagers #-}

-- | Managers kept for reuse, each for a proxy environment and the
-- timeouts its transfers wait by, the ones most recently used, as many as
-- 'managersKept', all judging their servers by one t'ServerTrust', read
-- when the first manager is made.
data TransferManagers = TransferManagers !(IO ServerTrust) !(MVar KeptManagers)

-- | The managers kept, each with the use it was last taken at, the count
-- of uses, and how servers are judged once that has been read.
data KeptManagers = KeptManagers !(Maybe ServerTrust) !Word64 !(Map (ProxyEnvironment, TransferTimeouts) KeptManager)

-- | A manager kept, with the use it was last taken at.
data KeptManager = KeptManager !Word64 !HTTP.Manager

-- | How many managers are kept: more than one process's transfers use,
-- and few enough that every value of the timeouts a daemon's clients set
-- costs nothing once they have moved on.
managersKept :: Int
managersKept = 8

-- | How many idle connections to one host a manager keeps for the next
-- requests, where http-client keeps 10 unless told otherwise, and how many
-- queries "Nix.Substituter" makes at once (@queryEach@), so that each finds a
-- connection kept.  It is no limit on the connections open to a host: the
-- fetches at once are as many as @max-substitution-jobs@ says, and the plans
-- of a daemon's clients each make their own queries.  The number is
-- upstream's default for @http-connections@.
connectionsPerHost :: Int
connectionsPerHost = 25

-- | Managers that judge their servers as the action says, run when the
-- first one is made.
newTransferManagers :: IO ServerTrust -> IO TransferManagers
newTransferManagers readTrust = TransferManagers readTrust <$> newMVar (KeptManagers Nothing 0 Map.empty)

-- | The manager for the proxy variables the environment holds now and the
-- timeouts given: the one kept for them, or a new one, kept in place of
-- the one least recently used when as many as 'managersKept' are kept.
-- A manager no longer kept goes on serving the transfers that hold it,
-- and http-client frees it, with its connections, once none does.
managerFor :: TransferManagers -> TransferTimeouts -> IO HTTP.Manager
managerFor (TransferManagers readTrust cell) timeouts = do
  env <- readProxyEnvironment
  let key = (env, timeouts)
  modifyMVar cell $ \(KeptManagers known uses kept) -> do
    trust <- maybe readTrust pure known
    manager <- case Map.lookup key kept of
      Just (KeptManager _ manager) -> pure manager
      Nothing -> newTransferManager trust env timeouts
    let !use = uses + 1
        !updated = leastRecentGone (Map.insert key (KeptManager use manager) kept)
    pure (KeptManagers (Just trust) use updated, manager)
  where
    leastRecentGone kept
      | Map.size kept <= managersKept = kept
      | otherwise = maybe kept (`Map.delete` kept) (leastRecent kept)
    leastRecent = fmap fst . Map.foldrWithKey older Nothing
    older key (KeptManager use _) found = case found of
      Just (_, earliest) | earliest <= use -> found
      _ -> Just (key, use)

-- | How many managers are kept now.
keptManagerCount :: TransferManagers -> IO Int
keptManagerCount (TransferManagers _ cell) = (\(KeptManagers _ _ kept) -> Map.size kept) <$> readMVar cell

-- | Who judges whether a server's certificate chain is trusted for the
-- host it was reached as.
data ServerTrust
  = -- | The TLS configuration given: its roots and its validation cache.
    JudgedBy !TLS.Shared
#if defined(mingw32_HOST_OS)
  | -- | Windows ("Nix.Http.SystemTrust").
    JudgedBySystem
#endif

-- | How the system's servers are judged: over the system's certificates,
-- as http-client-tls's TLS takes them through the connection package,
-- which @SSL_CERT_FILE@ and @SSL_CERT_DIR@ replace.  On Windows, Windows
-- judges instead where neither is set; someone who sets one has chosen the
-- roots, and the server is judged over those.
systemTrust :: IO ServerTrust
#if defined(mingw32_HOST_OS)
systemTrust = do
  chosen <- traverse lookupEnv rootVariables
  if any isJust chosen then storeTrust else pure JudgedBySystem

-- | The variables that name the roots to trust, as the certificate store's
-- reader takes them.
rootVariables :: [String]
rootVariables = ["SSL_CERT_FILE", "SSL_CERT_DIR"]
#else
systemTrust = storeTrust
#endif

-- | A server judged over the certificate store the system's reader gives.
storeTrust :: IO ServerTrust
storeTrust = (\store -> JudgedBy def {TLS.sharedCAStore = store}) <$> getSystemCertificateStore

-- | The tls package's client parameters for the host and port, with the
-- server's name sent, and the server judged as given.  A TLS 1.2 server
-- without the extended main secret is connected to, as curl, which upstream
-- downloads with, connects to one, where the tls package by default refuses
-- it; a server that has the extension uses it.
clientParams :: ServerTrust -> String -> Int -> TLS.ClientParams
clientParams trust host port =
  let defaults = TLS.defaultParamsClient host (BS8.pack (show port))
      params = defaults {TLS.clientSupported = (TLS.clientSupported defaults) {TLS.supportedExtendedMainSecret = TLS.AllowEMS}}
   in case trust of
        JudgedBy shared -> params {TLS.clientShared = shared}
#if defined(mingw32_HOST_OS)
        JudgedBySystem ->
          params {TLS.clientHooks = (TLS.clientHooks params) {TLS.onServerCertificate = \_ _ (name, _) -> systemRefusals Nothing name}}
#endif

-- | A manager whose requests and connections go where curl's would for
-- the proxy variables given, and give up waiting when curl's would for
-- the timeouts given: http-client-tls's settings, with
-- 'connectionsPerHost' idle connections to a host kept, no wait of
-- http-client's own for a response to begin, each request given the proxy
-- its URL's route names ('routeRequest'), and each connection made
-- through the SOCKS proxy the route to its host names, or straight to the
-- host, within the connect timeout and watched ('timedConnection'), its
-- TLS's server judged as given.  A connection to an HTTP proxy is one
-- to a host whose route is that proxy, so it goes straight there.
newTransferManager :: ServerTrust -> ProxyEnvironment -> TransferTimeouts -> IO HTTP.Manager
newTransferManager trust env timeouts =
  HTTP.newManager
    (HTTP.managerSetProxy HTTP.proxyFromRequest (HTTPS.mkManagerSettings tlsSettings Nothing))
      { HTTP.managerConnCount = connectionsPerHost,
        HTTP.managerModifyRequest = routeRequest env,
        HTTP.managerResponseTimeout = HTTP.responseTimeoutNone,
        HTTP.managerRawConnection = pure (\address host port -> timed (\sockets -> rawConnection sockets address host port)),
        HTTP.managerTlsConnection = pure (\_ host port -> timed (\sockets -> tlsConnection sockets host port)),
        HTTP.managerTlsProxyConnection = pure (\connect checkAnswer origin _ proxyHost proxyPort -> timed (\sockets -> tunnelConnection sockets connect checkAnswer origin proxyHost proxyPort))
      }
  where
    timed = timedConnection timeouts
    -- The plain connection of an @http@ URL's route.  http-client hands
    -- the host over as the request's bytes, one character a byte, and
    -- hands a request through an HTTP proxy a connection to the proxy as
    -- to a host, so a connection the system gives up on names the proxy
    -- as its host.
    rawConnection sockets address host port =
      bracketOnError reached closeTransport (\transport -> pure (plainLink transport, transport))
      where
        reached = case proxyRoute env PlainScheme (BS8.pack host) of
          Right (SocksRoute socks) -> socksTransport sockets socks host port
          _ -> plainSocket sockets address host port >>= newTransport
    -- The TLS connection of an @https@ URL's route: TLS on a socket the
    -- route's SOCKS proxy has connected to the host, or on one connected
    -- to it.
    tlsConnection sockets host port =
      bracketOnError reached closeTransport $ \transport ->
        (,transport) <$> tlsOver trust transport (HTTP.strippedHostName host) port
      where
        reached = case proxyRoute env SecureScheme (BS8.pack host) of
          Right (SocksRoute socks) -> socksTransport sockets socks host port
          _ -> hostSocket sockets (ConnectPlace (HTTP.strippedHostName host) port Nothing) (HTTP.strippedHostName host) port >>= newTransport
    -- The TLS connection of an @https@ URL through an HTTP proxy: the
    -- @CONNECT@ http-client wrote, sent on a socket connected to the
    -- proxy, the proxy's answer, which http-client checks, and then TLS
    -- with the origin, what the answer left unread dropped, as the
    -- connection package drops it.  http-client gives the proxy's port and
    -- not the origin's, so the connection is named by the origin's host
    -- and the proxy's port, as http-client-tls names it, and the origin's
    -- port is the one the @CONNECT@ names.
    tunnelConnection :: ConnectionSockets -> ByteString -> (HTTP.Connection -> IO ()) -> String -> String -> Int -> IO (Link, Transport)
    tunnelConnection sockets connect checkAnswer origin proxyHost proxyPort =
      bracketOnError (hostSocket sockets place (HTTP.strippedHostName proxyHost) proxyPort >>= newTransport) closeTransport $ \transport -> do
        transportSendAll transport connect
        answer <- HTTP.makeConnection (transportRecv transport chunkSize) (transportSendAll transport) (pure ())
        checkAnswer answer
        (,transport) <$> tlsOver trust transport (HTTP.strippedHostName origin) proxyPort
      where
        place = ConnectPlace (HTTP.strippedHostName origin) (fromMaybe proxyPort (connectPort connect)) (Just (HTTP.strippedHostName proxyHost))

-- | http-client-tls's default TLS settings, its @tlsManagerSettings@'s,
-- for the settings of its manager this one is made from.
tlsSettings :: NC.TLSSettings
tlsSettings = def

-- | The bytes a plain connection reads at a time, http-client's.
chunkSize :: Int
chunkSize = 8192

-- | How a connection reads, writes and closes, of which the one
-- http-client connection of a socket is made once it is watched
-- ('watched'), so each socket has one connection, and one close for
-- when nothing holds the connection any more.
data Link = Link !(IO ByteString) !(ByteString -> IO ()) !(IO ())

-- | A plain connection over a transport, as http-client makes one over a
-- socket.
plainLink :: Transport -> Link
plainLink transport = Link (transportRecv transport chunkSize) (transportSendAll transport) (closeTransport transport)

-- | TLS with a host over a transport, made as the connection package
-- makes it for http-client-tls, the server judged as given
-- ('clientParams'); a connection that closes with TLS's goodbye.
-- Closing TLS writes to the socket, which may be gone by then.
tlsOver :: ServerTrust -> Transport -> String -> Int -> IO Link
tlsOver trust transport host port = do
  context <- TLS.contextNew (transportBackend transport) (clientParams trust host port)
  TLS.handshake context
  pure $
    Link
      (TLS.recvData context)
      (TLS.sendData context . LBS.fromStrict)
      ((TLS.bye context `catch` \(_ :: IOException) -> pure ()) `finally` TLS.contextClose context)

-- | The port of the origin a @CONNECT@ names, as http-client writes one:
-- @CONNECT host:port HTTP/1.1@.
connectPort :: ByteString -> Maybe Int
connectPort request = case BS8.words (BS8.takeWhile (/= '\r') request) of
  _ : authority : _
    | Just (port, rest) <- BS8.readInt (snd (BS8.breakEnd (== ':') authority)),
      BS.null rest ->
        Just port
  _ -> Nothing

-- | A plain connection's socket: to the address http-client resolved, or
-- to the host's, resolved as http-client resolves them, raced as curl
-- races them ('racedSocket'), without Nagle's delay, as http-client and
-- curl make theirs.  None connecting fails as the last to fail did, as
-- http-client's own connection fails, unless the system gave up on it for
-- its time ('raceOutcome'); an address http-client resolved, given with a
-- port that is no TCP port, fails it at once.
plainSocket :: ConnectionSockets -> Maybe Socket.HostAddress -> String -> Int -> IO Socket.Socket
plainSocket sockets address host port = do
  infos <- case address of
    Just resolved -> case toIntegralSized port :: Maybe Word16 of
      Just tcpPort -> pure [streamHints {Socket.addrFamily = Socket.AF_INET, Socket.addrAddress = Socket.SockAddrInet (fromIntegral tcpPort) resolved}]
      Nothing -> ioError (userError ("the port " <> show port <> " is no TCP port"))
    Nothing -> Socket.getAddrInfo (Just streamHints) (Just (HTTP.strippedHostName host)) (Just (show port))
  racedSocket sockets withoutDelay infos >>= raceOutcome sockets (ConnectPlace (HTTP.strippedHostName host) port Nothing) failed
  where
    failed failures = case failures of
      failure : _ -> throwIO failure
      [] -> ioError (userError ("the host " <> shownName host <> " resolves to no address"))

-- | Turn Nagle's delay off on a socket.
withoutDelay :: Socket.Socket -> IO ()
withoutDelay sock = Socket.setSocketOption sock Socket.NoDelay 1

-- | A request with the HTTP proxy its URL's route names, and its
-- credentials, and with none when the route names none; a refused proxy
-- fails it, as the 'Nix.Http.Proxy.ProxyRefusal' inside an
-- 'HTTP.InternalException'.  A port over 65535 fails it as a URL that does
-- not parse, in upstream's words: glibc's resolver and a SOCKS request would
-- each keep its low 16 bits and reach another port.  The port is the one
-- http-client read from the URL, as an 'Int', so a number past what an 'Int'
-- holds has wrapped before it is checked.  http-client asks again at each
-- redirect, with the request the last hop made, so a proxy and credentials
-- from before are dropped first.  The credentials' header is redacted when
-- the request is shown, as http-client redacts @Authorization@.
routeRequest :: ProxyEnvironment -> HTTP.Request -> IO HTTP.Request
routeRequest env request
  | HTTP.port request > fromIntegral (maxBound :: Word16) =
      throwIO (HTTP.InvalidUrlException (show (HTTP.getUri request)) ("port '" <> show (HTTP.port request) <> "' is invalid"))
  | otherwise = case proxyRoute env scheme (HTTP.host request) of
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
-- ('socketOpened'), when the connection was begun, the microseconds it
-- may take to be made, if it has a limit, and an action told of each
-- socket as it opens.
data ConnectionSockets = ConnectionSockets !(MVar [Socket.Socket]) !Word64 !(Maybe Int) !(Socket.Socket -> IO ())

-- | The sockets of a connection begun now, with the limit and the action
-- given.
newConnectionSockets :: Maybe Int -> (Socket.Socket -> IO ()) -> IO ConnectionSockets
newConnectionSockets limit told = do
  started <- getMonotonicTimeNSec
  cell <- newMVar []
  pure (ConnectionSockets cell started limit told)

-- | A connection made by the action given within the connect timeout,
-- each socket the action opens told to the connection's sockets, and
-- then watched ('watched'): for the stall timeout when it is on, and
-- whatever the timeouts for a read or a write that does not end as it
-- should.
timedConnection :: TransferTimeouts -> (ConnectionSockets -> IO (Link, Transport)) -> IO HTTP.Connection
timedConnection timeouts connect = do
  sockets <- newConnectionSockets (connectLimitMicros timeouts) (const (pure ()))
  (link, transport) <- withinConnectTime sockets (closeTransport . snd) (connect sockets)
  watched (stallLimitSeconds timeouts) transport link

-- | The plain connection a transfer makes over a socket already
-- connected, watched for the stall timeout given as one made by a
-- manager is ('watched').
plainConnectionOver :: Maybe Word16 -> Socket.Socket -> IO HTTP.Connection
plainConnectionOver limit sock = do
  transport <- newTransport sock
  watched limit transport (plainLink transport)

-- | Where a connection goes, as curl names it when the system gives up on
-- it: the host and port a transfer is for, and the proxy it goes through,
-- if one.
data ConnectPlace = ConnectPlace !String !Int !(Maybe String)

-- | A stream socket connected to one of the addresses given, raced as
-- curl races a host's ('racedSocket'), within the connect timeout given,
-- each socket opened told to the action given before it connects.  None
-- connecting fails as the last to fail did, or, when the system gave up
-- on it for its time, as a timeout that names the place given
-- ('raceOutcome').
connectAddresses :: TransferTimeouts -> ConnectPlace -> (Socket.Socket -> IO ()) -> [Socket.AddrInfo] -> IO Socket.Socket
connectAddresses timeouts place told infos = do
  sockets <- newConnectionSockets (connectLimitMicros timeouts) told
  withinConnectTime sockets Socket.close $
    racedSocket sockets (const (pure ())) infos >>= raceOutcome sockets place failed
  where
    failed failures = case failures of
      failure : _ -> throwIO failure
      [] -> ioError (userError "no address to connect to")

-- | The socket a race connected, or the race's failure: as the timeout
-- curl raises when the last address to fail did so because the system
-- gave up on its connect for its time ('ConnectGaveUp'), named by the
-- place given, inside an 'HTTP.ConnectionFailure', and otherwise as the
-- function given fails with the failures, the last first.  A transfer
-- whose connect timeout is longer than the system's own wait for a
-- connection fails so, and is not tried again, as upstream's is not.
raceOutcome :: ConnectionSockets -> ConnectPlace -> ([IOException] -> IO Socket.Socket) -> Either [IOException] Socket.Socket -> IO Socket.Socket
raceOutcome _ _ _ (Right sock) = pure sock
raceOutcome (ConnectionSockets _ started _ _) (ConnectPlace host port proxy) failed (Left failures) = case failures of
  newest : _
    | ioe_errno newest == Just connectTimedOutErrno -> do
        now <- getMonotonicTimeNSec
        HTTP.throwHttp (HTTP.ConnectionFailure (toException (ConnectGaveUp host port proxy (toInteger (now - started) `div` nanosPerMilli))))
  _ -> failed failures

-- | The error a connect fails with when the system gives up on it for
-- its time: @ETIMEDOUT@, and on Windows, whose socket errors network
-- gives as Winsock's, @WSAETIMEDOUT@.
connectTimedOutErrno :: CInt
#if defined(mingw32_HOST_OS)
connectTimedOutErrno = 10060
#else
connectTimedOutErrno = let Errno code = eTIMEDOUT in code
#endif

-- | Tell a connection's sockets of one that has opened, before it
-- connects.  Once the connection's time has run out the socket is not
-- taken, and the address it was opened for fails as one whose connect
-- timed out does, with an 'IOException', which every route takes as that
-- address's failure, its opener closing the socket.
socketOpened :: ConnectionSockets -> Socket.Socket -> IO ()
socketOpened (ConnectionSockets cell started limit told) sock = do
  now <- getMonotonicTimeNSec
  case limit of
    Just micros
      | toInteger micros <= toInteger (now - started) `div` nanosPerMicro -> ioError (mkIOError TimeExpired "connect" Nothing Nothing)
    _ -> do
      modifyMVar_ cell (pure . (sock :))
      told sock

-- | Make a connection within the connection's time, as curl measures it
-- from when the connection was begun.  When it runs out the connection
-- fails with how far it had come, its name resolved once a socket has
-- opened ('ConnectTimedOut'), inside an 'HTTP.ConnectionFailure', as
-- http-client raises a failure to connect; one made as the time ran out
-- is let go by the action given.  A name's resolution, a foreign call,
-- cannot be ended, so a connection still resolving when its time runs
-- out fails once the resolver answers.  Windows' judgement of a server's
-- chain, a foreign call too, fails one whose time runs out in it once
-- Windows answers.
withinConnectTime :: ConnectionSockets -> (a -> IO ()) -> IO a -> IO a
withinConnectTime (ConnectionSockets _ _ Nothing _) _ connect = connect
withinConnectTime (ConnectionSockets cell started (Just micros) _) letGo connect = do
  made <- trySync (timeout micros connect)
  ended <- getMonotonicTimeNSec
  opened <- readMVar cell
  let elapsed = toInteger (ended - started) `div` nanosPerMicro
      outOfTime = HTTP.throwHttp (HTTP.ConnectionFailure (toException (ConnectTimedOut (if null opened then Resolving else Connecting) (elapsed `div` microsPerMilli))))
      inTime = elapsed < toInteger micros
  case made of
    Right (Just connection)
      | inTime -> pure connection
      | otherwise -> letGo connection *> outOfTime
    Right Nothing -> outOfTime
    Left failure
      | inTime -> throwIO failure
      | otherwise -> outOfTime

-- | Which way a watched transport last moved bytes, and the speed check
-- of the exchange under way.
data Exchange = Exchange !Direction !SpeedCheck

-- | Which way a wait moves bytes.
data Direction = Reading | Writing
  deriving (Eq)

-- | The connection http-client is given, made of the link given over the
-- transport given, its reads and writes watched.  A read or a write that
-- ends by any exception, its time running out, a failure or an
-- interrupt, abandons the connection ('abandonTransport'), which is then
-- closed by closing its socket, as curl closes an aborted transfer's, and
-- not with TLS's goodbye: that is a write, which a peer that stopped
-- reading holds up for ever.  Any other is closed with TLS's goodbye,
-- which the stall timeout, when it is on, bounds as it does every write
-- ('watchTransport').  What the connection reads of each response's
-- heads is told to the transport ('noteRead'), so that a stall once the
-- response's status has arrived fails by that status.
watched :: Maybe Word16 -> Transport -> Link -> IO HTTP.Connection
watched limit transport (Link reading writing close) = do
  traverse_ (watchTransport transport) limit
  HTTP.makeConnection
    (abandoning transport (reading >>= \bytes -> bytes <$ noteRead transport bytes))
    (\bytes -> abandoning transport (noteWrite transport *> writing bytes))
    (closing transport close)

-- | Run a read or a write of a connection, abandoning the connection if
-- it ends by any exception.
abandoning :: Transport -> IO a -> IO a
abandoning transport act = act `onException` abandonTransport transport

-- | Close a watched connection: by closing its socket alone once it has
-- been abandoned, and otherwise with the goodbye given first, the socket
-- closed however that ends.  A goodbye that fails is the peer's affair.
closing :: Transport -> IO () -> IO ()
closing transport goodbye = do
  abandoned <- transportAbandoned transport
  unless abandoned (void (trySync goodbye)) `finally` closeTransport transport

-- | What an exchange has read of its response's heads: those bytes of
-- the head being read that are kept until its status line is whole, and
-- the status of the last status line read; or, once the status line of
-- a final response, one not of 1xx, has been read, or bytes that are no
-- head have, the status curl then holds as the response's code, if any.
data ResponseHead
  = HeadReading !ByteString !(Maybe Status)
  | HeadRead !(Maybe Status)

-- | A response's status as curl holds it while the response's heads are
-- read.
headStatus :: ResponseHead -> Maybe Status
headStatus = \case
  HeadReading _ status -> status
  HeadRead status -> status

-- | What an exchange has read of its response's heads once the bytes
-- given have been read too: each head's status line is read once it is
-- whole, an informational one's head skipped to its end, until a final
-- one's has been.  Bytes that are no status line end the reading, and so
-- do more than 'maxHeadBytes' held, the last status read standing.
headWith :: ByteString -> ResponseHead -> ResponseHead
headWith bytes = \case
  HeadReading held status -> heads (held <> bytes) status
  done -> done
  where
    heads held status
      | BS.length held > maxHeadBytes = HeadRead status
      | otherwise = case BS.breakSubstring "\r\n" held of
          (_, rest) | BS.null rest -> HeadReading held status
          (line, _) -> case statusLine line of
            Nothing -> HeadRead status
            Just parsed
              | statusCode parsed >= 200 -> HeadRead (Just parsed)
              | otherwise -> case BS.breakSubstring "\r\n\r\n" held of
                  (_, end) | BS.null end -> HeadReading held (Just parsed)
                  (_, end) -> heads (BS.drop 4 end) (Just parsed)

-- | The status a response's status line names: @HTTP/@, its version, a
-- space and three digits, then its reason.
statusLine :: ByteString -> Maybe Status
statusLine line = do
  afterName <- BS8.stripPrefix "HTTP/" line
  let afterVersion = BS8.dropWhile (== ' ') (BS8.dropWhile (/= ' ') afterName)
      (digits, reason) = BS.splitAt 3 afterVersion
  (code, rest) <- BS8.readInt digits
  if BS.length digits == 3 && BS.null rest && BS8.all isDigit digits
    then Just (mkStatus code (BS8.dropWhile (== ' ') reason))
    else Nothing

-- | The most bytes of a response's heads kept while a status line is
-- waited for, http-client's longest header line.
maxHeadBytes :: Int
maxHeadBytes = 4096

-- | Run one wait of a connection for at most the microseconds given:
-- 'Nothing' when they ran out, or the wait's own outcome.  The wait is
-- interrupted where it waits, in the thread waiting, so no thread acts on
-- a socket but the one waiting on it, and the wait's socket is never
-- closed under it, nor its handle reused while it still names it.
waitWithin :: Integer -> IO a -> IO (Maybe a)
waitWithin micros wait
  | micros <= 0 = pure Nothing
  | otherwise = timeout (fromInteger (min micros (toInteger (maxBound :: Int)))) wait

-- | Run an action, giving its synchronous exception as the 'Left'; an
-- asynchronous one, an interrupt among them, passes as it came.
trySync :: IO a -> IO (Either SomeException a)
trySync = tryJust $ \failure -> case fromException failure of
  Just (SomeAsyncException _) -> Nothing
  Nothing -> Just failure

nanosPerMicro, nanosPerMilli, microsPerMilli :: Integer
nanosPerMicro = 1000
nanosPerMilli = 1000000
microsPerMilli = 1000

-- ---------------------------------------------------------------------------
-- Transports
-- ---------------------------------------------------------------------------

-- | A socket a connection is made on; whether the connection has been
-- abandoned ('abandoning'); its watch for the stall timeout, once the
-- connection has been made and when the timeout is on
-- ('watchTransport'); and what the exchange under way has read of its
-- response's heads, with which way the connection last moved bytes.
-- Every call it makes of the system is one network lets its caller give
-- up on, so an interrupt ends it where it waits on every system: on
-- Windows, whose socket calls block where no exception reaches, network
-- runs the call on a thread of its own and cancels it, which needs the
-- threaded runtime that nova-nix's programs are built with.
data Transport = Transport !Socket.Socket !(IORef Bool) !(IORef (Maybe Watch)) !(IORef (Direction, ResponseHead))

-- | A transport's watch for the stall timeout: its seconds, and the
-- exchange under way.  One thread uses a connection at a time, and the
-- next takes it from http-client's pool, so the exchange is handed over
-- in an 'MVar'.
data Watch = Watch !Word16 !(MVar Exchange)

-- | The transport of a socket a connection has opened.
newTransport :: Socket.Socket -> IO Transport
newTransport sock = Transport sock <$> newIORef False <*> newIORef Nothing <*> newIORef (Reading, HeadRead Nothing)

-- | Close a transport's socket.
closeTransport :: Transport -> IO ()
closeTransport (Transport sock _ _ _) = Socket.close sock

-- | Abandon a transport's connection.
abandonTransport :: Transport -> IO ()
abandonTransport (Transport _ abandoned _ _) = writeIORef abandoned True

-- | Whether a transport's connection has been abandoned.
transportAbandoned :: Transport -> IO Bool
transportAbandoned (Transport _ abandoned _ _) = readIORef abandoned

-- | Watch a transport's calls of the system for the stall timeout's
-- seconds: each receive and each send is a wait, ended once it outlasts
-- what the exchange's speed check, a t'SpeedCheck', allows
-- ('waitWithin'), when it fails with 'TransferTooSlow' inside an
-- 'HTTP.InternalException', or, once the response's status has arrived,
-- as a t'TimedOutResponse' of that status.  Each call's bytes count as
-- it returns, a part of a write among them, as curl counts each of its
-- sends, so a write that moves at all moves the speed; on Windows, where
-- a send returns once all its bytes are taken, a write's bytes count a
-- call's at a time ('transportSendAll'), so a peer that takes less than
-- a call's bytes in what the check allows fails there.  The check counts
-- every byte the connection moves, a request's and a response's head and
-- TLS's own among them, since the transport reads no HTTP, where curl
-- counts only bodies; and its seconds are those spent waiting, the time
-- the connection's reader spends between reads not counting, where
-- upstream pauses a transfer whose reader is slow, which it then does not
-- check.  A write that follows a read begins the next exchange, whose
-- check starts afresh.
watchTransport :: Transport -> Word16 -> IO ()
watchTransport (Transport _ _ watch _) limit = do
  exchange <- newMVar (Exchange Writing (newSpeedCheck limit))
  writeIORef watch (Just (Watch limit exchange))

-- | Tell a transport that its connection has read the bytes given.
noteRead :: Transport -> ByteString -> IO ()
noteRead (Transport _ _ _ response) bytes = modifyIORef' response (\(_, sofar) -> (Reading, headWith bytes sofar))

-- | Tell a transport that its connection is about to write: a write
-- that follows a read begins the next exchange, whose response has
-- nothing read.
noteWrite :: Transport -> IO ()
noteWrite (Transport _ _ _ response) = modifyIORef' response $ \case
  (Reading, _) -> (Writing, HeadReading BS.empty Nothing)
  writing -> writing

-- | Run one call of a transport's socket that moves the bytes the
-- function given counts, as one wait the transport's watch bounds, if it
-- has one.
transportCall :: Transport -> Direction -> (a -> Int) -> IO a -> IO a
transportCall (Transport _ _ watch response) direction moved call = do
  watching <- readIORef watch
  case watching of
    Nothing -> call
    Just (Watch limit exchange) -> modifyMVar exchange $ \(Exchange previous current) -> do
      let speed = if direction == Writing && previous == Reading then newSpeedCheck limit else current
      started <- getMonotonicTimeNSec
      result <- waitWithin (speedCheckAllowance speed) call
      ended <- getMonotonicTimeNSec
      case result of
        Just value
          | Just after <- speedCheckWaited (toInteger (ended - started) `div` nanosPerMicro) (moved value) speed -> pure (Exchange direction after, value)
        _ -> do
          status <- headStatus . snd <$> readIORef response
          HTTP.throwHttp (HTTP.InternalException (maybe (toException (TransferTooSlow limit)) (\arrived -> toException (TimedOutResponse arrived BS.empty (TransferTooSlow limit))) status))

-- | A transport as the tls package's backend: a receive is of so many
-- bytes, fewer only when the peer ends the stream, as its backend of a
-- socket receives them.
transportBackend :: Transport -> TLS.Backend
transportBackend transport =
  TLS.Backend
    { TLS.backendFlush = pure (),
      TLS.backendClose = closeTransport transport,
      TLS.backendSend = transportSendAll transport,
      TLS.backendRecv = fmap BS.concat . received
    }
  where
    received left
      | left <= 0 = pure []
      | otherwise = do
          chunk <- transportRecv transport left
          if BS.null chunk then pure [] else (chunk :) <$> received (left - BS.length chunk)

-- | Receive at most so many bytes, one call of the system; none when the
-- peer has ended the stream.
transportRecv :: Transport -> Int -> IO ByteString
transportRecv transport@(Transport sock _ _ _) count =
  transportCall transport Reading BS.length $
    BSI.createUptoN count (\buffer -> untilInterrupted (Socket.recvBufWith sock buffer count))

-- | Send all the bytes given, each call of the system a wait of its own
-- that sends at most 'sendBytes' of them, as curl sends an upload a
-- buffer at a time.  On Linux and macOS a call sends what the socket
-- takes and returns; on Windows a call returns once all its bytes are
-- taken, so there a write's bytes count a call's at a time.
transportSendAll :: Transport -> ByteString -> IO ()
transportSendAll transport@(Transport sock _ _ _) bytes = BSU.unsafeUseAsCStringLen bytes (\(start, count) -> go (castPtr start) count)
  where
    go buffer left
      | left <= 0 = pure ()
      | otherwise = do
          sent <- transportCall transport Writing id (untilInterrupted (Socket.sendBufWith sock buffer (min left sendBytes)))
          go (buffer `plusPtr` sent) (left - sent)

-- | The most bytes one call of the system sends: curl's upload buffer,
-- which it sends an upload from.
sendBytes :: Int
sendBytes = 65536

-- | Make a call of a socket that an exception, and nothing else, ends
-- early.
untilInterrupted :: (STM Void -> IO (Either Void a)) -> IO a
untilInterrupted call = either absurd id <$> call retry

-- ---------------------------------------------------------------------------
-- Happy eyeballs
-- ---------------------------------------------------------------------------

-- | The order curl's happy eyeballs tries a host's addresses in: an IPv6
-- address first, then one of IPv4, alternating while both families have
-- some, then the rest of the one that does, each family's in the order
-- the resolver gave them.
attemptOrder :: [Socket.AddrInfo] -> [Socket.AddrInfo]
attemptOrder infos = go Socket.AF_INET sixes others
  where
    (sixes, others) = partition ((== Socket.AF_INET6) . Socket.addrFamily) infos
    go lastFamily six other
      | lastFamily == Socket.AF_INET || null other, next : rest <- six = next : go Socket.AF_INET6 rest other
      | next : rest <- other = next : go Socket.AF_INET six rest
      | otherwise = []

-- | Where a race of a host's addresses stands: the socket that connected
-- first, the failures of the attempts that failed, the last first, and a
-- failure that ends the race, one other than an address's.
data Race = Race !(Maybe Socket.Socket) ![IOException] !(Maybe SomeException)

-- | An attempt of a race: its thread, whether it has been given up on,
-- and whether it has ended.
data Attempt = Attempt !ThreadId !(TVar Bool) !(TVar Bool)

-- | The microseconds curl's happy eyeballs waits after starting an
-- attempt before it starts the next while that one goes on: its default.
attemptDelayMicros :: Integer
attemptDelayMicros = 200000

-- | How many attempts curl lets go on at once; a new one gives up the
-- oldest.
attemptsAtOnce :: Int
attemptsAtOnce = 6

-- | End attempts given up on: each is interrupted where it waits, closes
-- its own socket, and is waited for.
interruptAttempts :: [Attempt] -> IO ()
interruptAttempts attempts = do
  traverse_ (\(Attempt thread _ _) -> killThread thread) attempts
  atomically (traverse_ (\(Attempt _ _ done) -> readTVar done >>= \ended -> unless ended retry) attempts)

-- | A stream socket connected to one of the addresses given, as curl's
-- happy eyeballs connects one: in 'attemptOrder', each attempt on a
-- thread of its own, the next started once the last has gone on for
-- 'attemptDelayMicros', or at once when none goes on; the first to
-- connect wins, and every other attempt is given up and closes its own
-- socket, and is waited for.  The action given readies each socket
-- before it connects.  A failure no address explains, a socket that could
-- not be marked among them, fails the race at once; otherwise all failing
-- is the 'Left' of their failures, the last first.
racedSocket :: ConnectionSockets -> (Socket.Socket -> IO ()) -> [Socket.AddrInfo] -> IO (Either [IOException] Socket.Socket)
racedSocket sockets ready infos = do
  race <- newTVarIO (Race Nothing [] Nothing)
  started <- newIORef []
  mask $ \restore -> do
    outcome <- try (restore (run race started (attemptOrder infos) Nothing)) :: IO (Either SomeException (Either [IOException] Socket.Socket))
    -- Once every attempt is given up no other can win, so the winner read
    -- with that is the last; it is closed here unless it is handed over.
    attempts <- readIORef started
    Race winner _ _ <- atomically (traverse_ (\(Attempt _ givenUp _) -> writeTVar givenUp True) attempts *> readTVar race)
    uninterruptibleMask_ (interruptAttempts attempts)
    case outcome of
      Right (Right sock) -> pure (Right sock)
      _ -> traverse_ Socket.close winner *> either throwIO pure outcome
  where
    run race started queue lastStart = do
      attempts <- readIORef started
      (Race winner failures fatal, going) <- atomically ((,) <$> readTVar race <*> ongoing attempts)
      now <- getMonotonicTimeNSec
      let due = maybe 0 (\at -> attemptDelayMicros - toInteger (now - at) `div` nanosPerMicro) lastStart
      case (winner, fatal, queue) of
        (Just sock, _, _) -> pure (Right sock)
        (_, Just failure, _) -> throwIO failure
        (_, _, info : rest)
          | null going || due <= 0 -> do
              traverse_ giveUp (drop (attemptsAtOnce - 1) going)
              startAttempt race started info
              run race started rest (Just now)
        (_, _, [])
          | null going -> pure (Left failures)
          | otherwise -> atomically (awaitChange race attempts (length going)) *> run race started queue lastStart
        _ -> timeout (fromInteger due) (atomically (awaitChange race attempts (length going))) *> run race started queue lastStart
    -- The attempts still going on and not given up, the newest first.
    ongoing :: [Attempt] -> STM [Attempt]
    ongoing = filterM (\(Attempt _ givenUp done) -> (\given ended -> not (given || ended)) <$> readTVar givenUp <*> readTVar done)
    -- Wait until an attempt connects, fails the race, or ends.
    awaitChange race attempts going = do
      Race winner _ fatal <- readTVar race
      left <- length <$> ongoing attempts
      unless (isJust winner || isJust fatal || left < going) retry
    -- An attempt's thread can be interrupted only in its connect, so the
    -- opening and closing of its socket, and its telling of how it ended,
    -- are never cut short; and it is started and kept among the race's in
    -- one step, so the race gives up every attempt it has started.
    startAttempt race started info = uninterruptibleMask_ $ do
      givenUp <- newTVarIO False
      done <- newTVarIO False
      thread <- forkIOWithUnmask $ \unmask -> do
        outcome <- try (streamSocket sockets ready unmask (Socket.addrFamily info) (Socket.addrProtocol info) (Socket.addrAddress info))
        case outcome of
          Right sock -> do
            won <- atomically $ do
              abandoned <- readTVar givenUp
              Race winner failures fatal <- readTVar race
              if abandoned || isJust winner || isJust fatal then pure False else True <$ writeTVar race (Race (Just sock) failures fatal)
            unless won (Socket.close sock)
          Left failure -> atomically (modifyTVar' race (lost failure))
        atomically (writeTVar done True)
      modifyIORef' started (Attempt thread givenUp done :)
    -- An attempt's failure: an address's, or one that ends the race; an
    -- interruption is the attempt's being given up, which decides nothing.
    lost failure (Race winner failures fatal) = case fromException failure of
      Just ioFailure -> Race winner (ioFailure : failures) fatal
      Nothing
        | Just (SomeAsyncException _) <- fromException failure -> Race winner failures fatal
        | otherwise -> Race winner failures (fatal <|> Just failure)
    giveUp attempt@(Attempt _ givenUp _) = atomically (writeTVar givenUp True) *> interruptAttempts [attempt]

-- ---------------------------------------------------------------------------
-- SOCKS
-- ---------------------------------------------------------------------------

-- | The transport of a socket connected to a SOCKS proxy, and how a
-- failure of the exchange on it is raised: an 'IOException' naming the
-- proxy.
data SocksExchange = SocksExchange !Transport !(forall a. String -> IO a)

-- | The transport of a socket the SOCKS proxy given has connected to the
-- host and port, by the exchange curl makes for its version.
socksTransport :: ConnectionSockets -> SocksProxy -> String -> Int -> IO Transport
socksTransport sockets (SocksProxy version place credentials) host port =
  bracketOnError (proxySocket sockets place (ConnectPlace target port (Just (proxyName place))) >>= newTransport) closeTransport $ \transport -> do
    let exchange = SocksExchange transport (socksFailure place)
    case version of
      Socks4 -> socks4 exchange credentials target port
      Socks4a -> socks4a exchange credentials target port
      Socks5 -> socks5 exchange credentials version target port
      Socks5h -> socks5 exchange credentials version target port
    pure transport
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
-- password when the proxy picks them, and the request, the host resolved
-- here for @socks5@, an IPv6 address first, and given as it is for
-- @socks5h@: an address as one, and any other host as a name for the
-- proxy to resolve.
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
    -- The host as curl's request for @socks5h@ gives it.
    asGiven name
      | ':' `elem` name, Just address <- inetPton6 (BS8.pack name) = BS.cons 4 address
      | Just address <- inetPton4 (BS8.pack name) = BS.pack (1 : wordBytes address)
      | otherwise = BS.pack [3, fromIntegral (length name)] <> BS8.pack name
    -- The host resolved here, as curl resolves it for @socks5@.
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

-- | A port's two bytes, the high one first.  A request's port fits them
-- ('routeRequest').
portBytes :: Int -> [Word8]
portBytes port = [fromIntegral (port `shiftR` 8), fromIntegral port]

-- | Send bytes on the exchange's socket.
send :: SocksExchange -> ByteString -> IO ()
send (SocksExchange transport _) = transportSendAll transport

-- | Exactly so many bytes from the exchange's socket, or its failure in
-- the words curl's receive of a reply fails with when the proxy closes
-- before they come.
receive :: SocksExchange -> Int -> IO ByteString
receive (SocksExchange transport failure) count = go BS.empty
  where
    go got
      | BS.length got >= count = pure got
      | otherwise = do
          more <- transportRecv transport (count - BS.length got)
          if BS.null more then failure closedEarly else go (got <> more)

-- | 'receive' as the bytes, for a reply read field by field.
receiveBytes :: SocksExchange -> Int -> IO [Word8]
receiveBytes exchange count = BS.unpack <$> receive exchange count

-- | curl's words for a proxy that closes before its reply is whole.
closedEarly :: String
closedEarly = "Failed to receive SOCKS response, proxy closed connection"

-- | A socket connected to the SOCKS proxy: a Unix socket, or a stream to
-- its host and port, without Nagle's delay, as http-client and curl make
-- theirs, a connect the system gives up on for its time named by the
-- place given ('raceOutcome').  A Unix socket's path and its terminating
-- zero must fit the socket address's room for them, as curl requires
-- before it connects; network's
-- 'Socket.SockAddrUnix' takes each character of the path as one byte, so
-- the path's bytes are the ones the proxy's URL named.
proxySocket :: ConnectionSockets -> SocksPlace -> ConnectPlace -> IO Socket.Socket
proxySocket sockets place connecting = case place of
  SocksUnixSocket path -> do
    when (BS.length path + 1 > fromIntegral c_nn_unix_path_size) (socksFailure place "Unix socket path too long")
    streamSocket sockets (const (pure ())) id Socket.AF_UNIX Socket.defaultProtocol (Socket.SockAddrUnix (BS8.unpack path))
  SocksAt (ProxyEndpoint host port) -> do
    let name = BS8.unpack host
    infos <- Socket.getAddrInfo (Just streamHints) (Just name) (Just (show port))
    racedSocket sockets withoutDelay infos >>= raceOutcome sockets connecting (failed name)
  where
    failed name failures = case failures of
      failure : _ -> throwIO failure
      [] -> ioError (userError ("the proxy " <> shownName name <> " resolves to no address"))

-- | A SOCKS proxy as curl names the proxy a connection goes through: its
-- host, or its Unix socket's path.
proxyName :: SocksPlace -> String
proxyName place = shownBytes $ case place of
  SocksUnixSocket path -> path
  SocksAt (ProxyEndpoint host _) -> host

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

-- | A stream socket connected to the host and port as the connection
-- package's @connectTo@ resolves its name, so a TLS connection fails as
-- one of http-client-tls's: of the families this machine has an address
-- of, raced as curl races a host's ('racedSocket').  A name that
-- resolves to no address fails with that package's 'NC.HostNotResolved',
-- and one none of whose addresses connects with its
-- 'NC.HostCannotConnect', which holds each address's failure, the last
-- first; one the system gave up on for its time fails as a timeout that
-- names the place given ('raceOutcome').
hostSocket :: ConnectionSockets -> ConnectPlace -> String -> Int -> IO Socket.Socket
hostSocket sockets place host port = do
  infos <- Socket.getAddrInfo (Just streamHints {Socket.addrFlags = [Socket.AI_ADDRCONFIG]}) (Just host) (Just (show port))
  racedSocket sockets (const (pure ())) infos >>= raceOutcome sockets place (failed infos)
  where
    failed infos failures
      | null failures && null infos = throwIO (NC.HostNotResolved host)
      | otherwise = throwIO (NC.HostCannotConnect host failures)

-- | A stream socket of a family and protocol connected to an address,
-- told to the connection's sockets as it opens ('socketOpened'), which no
-- program this process starts inherits ('closeOnExec'), readied by the
-- action given before it connects, its connect, which an interrupt ends
-- on every system, run in the masking state the other function given
-- restores.  One that cannot be marked fails the
-- connection at once ('unmarkedSocket'), whatever addresses are left to
-- try.  Its opener closes it on any failure.
streamSocket :: ConnectionSockets -> (Socket.Socket -> IO ()) -> (forall a. IO a -> IO a) -> Socket.Family -> Socket.ProtocolNumber -> Socket.SockAddr -> IO Socket.Socket
streamSocket sockets ready connecting family protocol address =
  bracketOnError (Socket.socket family Socket.Stream protocol) Socket.close $ \sock -> do
    socketOpened sockets sock
    closeOnExec sock `catch` unmarkedSocket
    ready sock
    connecting (untilInterrupted (Socket.connectWith sock address))
    pure sock

-- | A socket that could not be marked so that no program this process
-- starts inherits it ('closeOnExec'), with the system's failure, shown in
-- upstream's words.  The connection fails with it ('unmarkedSocket'), and
-- the transfer is not retried: upstream's file transfer fails the
-- transfer with the mark's failure, whatever the host's other addresses
-- did, and never retries it.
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
-- marking of a descriptor has none inherit one of curl's, for each
-- system: on POSIX the socket is closed on exec, and on Windows, where a
-- program started with its handles inherited has every socket network
-- opens, its handle is no longer one to inherit.  network opens a socket
-- unmarked and takes no flag for it, so the mark is a call of its own
-- once the socket is open, as curl's is where the system has no
-- @SOCK_CLOEXEC@, and a program another thread starts between the two
-- calls inherits the socket.
closeOnExec :: Socket.Socket -> IO ()

-- | Upstream's words for a descriptor it could not mark so, before the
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
