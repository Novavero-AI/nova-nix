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
-- through the manager made for them, which is made once and kept for the
-- process, so the connections of transfers that share their variables
-- are pooled, as those of http-client-tls's global manager are.  A
-- manager holds one TLS context, which its TLS connections share.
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

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception (..), IOException, bracketOnError, catch, throwIO, toException, try)
import Control.Monad (unless, when)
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
import Data.Word (Word8)
import Foreign.C.Types (CSize (..))
import GHC.IO.Exception (IOException (ioe_description))
import qualified Network.Connection as NC
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Connection (connectionClose), managerTlsProxyConnection, throwHttp)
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
import System.IO.Unsafe (unsafePerformIO)
#if defined(mingw32_HOST_OS)
import Foreign.Ptr (intPtrToPtr)
import System.Win32.Types (BOOL, DWORD, HANDLE, failIfFalse_)
#endif

-- | The manager for the proxy variables the environment holds now: the
-- one made for them before, or a new one.
transferManager :: IO HTTP.Manager
transferManager = do
  env <- readProxyEnvironment
  modifyMVar transferManagers $ \managers -> case Map.lookup env managers of
    Just manager -> pure (managers, manager)
    Nothing -> do
      manager <- newTransferManager env
      pure (Map.insert env manager managers, manager)

-- | The manager made for each set of proxy variables a transfer read.
-- One map serves the whole process: making the 'MVar' is the only effect
-- of the 'unsafePerformIO', and does not depend on when it runs, and
-- @NOINLINE@ keeps GHC from inlining the application and so making the
-- 'MVar' more than once.
transferManagers :: MVar (Map ProxyEnvironment HTTP.Manager)
transferManagers = unsafePerformIO (newMVar Map.empty)
{-# NOINLINE transferManagers #-}

-- | A manager whose requests and connections go where curl's would for
-- the proxy variables given: http-client-tls's settings over one TLS
-- context, each request given the proxy its URL's route names
-- ('routeRequest'), and each connection made through the SOCKS proxy the
-- route to its host names, or straight to the host.  A connection to an
-- HTTP proxy is one to a host whose route is that proxy, so it goes
-- straight there.
newTransferManager :: ProxyEnvironment -> IO HTTP.Manager
newTransferManager env = do
  context <- NC.initConnectionContext
  let settings = HTTPS.mkManagerSettingsContext (Just context) tlsSettings Nothing
  HTTP.newManager
    (HTTP.managerSetProxy HTTP.proxyFromRequest settings)
      { HTTP.managerModifyRequest = routeRequest env,
        HTTP.managerRawConnection = pure rawConnection,
        HTTP.managerTlsConnection = pure (tlsConnection context),
        HTTP.managerTlsProxyConnection = pure (tunnelConnection context)
      }
  where
    -- The plain connection of an @http@ URL's route.  http-client hands
    -- the host over as the request's bytes, one character a byte.
    rawConnection address host port = case proxyRoute env PlainScheme (BS8.pack host) of
      Right (SocksRoute socks) ->
        bracketOnError (socksSocket socks host port) Socket.close (`HTTP.socketConnection` chunkSize)
      _ -> plainConnection address host port
    -- The TLS connection of an @https@ URL's route: TLS on a socket the
    -- route's SOCKS proxy has connected to the host, or on one connected
    -- to it.
    tlsConnection context _ host port =
      bracketOnError reached Socket.close $ \sock ->
        bracketOnError (NC.connectFromSocket context sock (connectionParams host port (Just tlsSettings))) NC.connectionClose clientConnection
      where
        reached = case proxyRoute env SecureScheme (BS8.pack host) of
          Right (SocksRoute socks) -> socksSocket socks host port
          _ -> hostSocket (HTTP.strippedHostName host) port
    -- The TLS connection of an @https@ URL through an HTTP proxy: the
    -- @CONNECT@ http-client wrote, sent on a socket connected to the
    -- proxy, the proxy's answer, which http-client checks, and then TLS
    -- with the origin.  http-client gives the proxy's port and not the
    -- origin's, so the connection is named by the origin's host and the
    -- proxy's port, as http-client-tls names it.
    tunnelConnection context connect checkAnswer origin _ proxyHost proxyPort =
      bracketOnError (hostSocket (HTTP.strippedHostName proxyHost) proxyPort) Socket.close $ \sock ->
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
-- marked ('closeOnExec') as it hands the socket over, between its
-- opening and its connect ('HTTP.rawConnectionModifySocket').  http-client
-- takes a failure there as that address's and goes on to the next, as
-- curl goes on past a socket its callback refused, but only an
-- 'IOException': on any other its connect waits for an answer no
-- attempt gives.  So a socket that cannot be marked fails its address
-- with the system's failure, and the connection then fails as
-- 'unmarkedSocket' fails it, whatever the other addresses did.
plainConnection :: Maybe Socket.HostAddress -> String -> Int -> IO HTTP.Connection
plainConnection address host port = do
  unmarked <- newIORef Nothing
  open <- HTTP.rawConnectionModifySocket $ \sock ->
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
-- SOCKS
-- ---------------------------------------------------------------------------

-- | A socket connected to a SOCKS proxy, and how a failure of the
-- exchange on it is raised: an 'IOException' naming the proxy.
data SocksExchange = SocksExchange !Socket.Socket !(forall a. String -> IO a)

-- | A socket the SOCKS proxy given has connected to the host and port,
-- by curl's exchange for its version (lib\/socks.c).
socksSocket :: SocksProxy -> String -> Int -> IO Socket.Socket
socksSocket (SocksProxy version place credentials) host port =
  bracketOnError (proxySocket place) Socket.close $ \sock -> do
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
proxySocket :: SocksPlace -> IO Socket.Socket
proxySocket place = case place of
  SocksUnixSocket path -> do
    when (BS.length path + 1 > fromIntegral c_nn_unix_path_size) (socksFailure place "Unix socket path too long")
    streamSocket Socket.AF_UNIX Socket.defaultProtocol (Socket.SockAddrUnix (BS8.unpack path))
  SocksAt (ProxyEndpoint host port) ->
    bracketOnError (connectedSocket (BS8.unpack host) port) Socket.close $ \sock -> do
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
connectedSocket :: String -> Int -> IO Socket.Socket
connectedSocket host port = Socket.getAddrInfo (Just streamHints) (Just host) (Just (show port)) >>= tryEach
  where
    tryEach infos = case infos of
      [] -> ioError (userError ("the proxy " <> shownName host <> " resolves to no address"))
      [info] -> addressSocket info
      info : rest -> try (addressSocket info) >>= either (\(_ :: IOException) -> tryEach rest) pure

-- | A stream socket connected to the host and port as the connection
-- package's @connectTo@ connects one, so a TLS connection is made, and
-- fails, as one of http-client-tls's: to each address the name resolves
-- to, of the families this machine has an address of, in turn until one
-- connects.  A name that resolves to no address fails with that
-- package's 'NC.HostNotResolved', and one none of whose addresses
-- connects with its 'NC.HostCannotConnect', which holds each address's
-- failure, the last first.
hostSocket :: String -> Int -> IO Socket.Socket
hostSocket host port = Socket.getAddrInfo (Just hints) (Just host) (Just (show port)) >>= tryEach []
  where
    hints = streamHints {Socket.addrFlags = [Socket.AI_ADDRCONFIG]}
    tryEach failures infos = case infos of
      info : rest -> try (addressSocket info) >>= either (\failure -> tryEach (failure : failures) rest) pure
      []
        | null failures -> throwIO (NC.HostNotResolved host)
        | otherwise -> throwIO (NC.HostCannotConnect host failures)

-- | A stream socket connected to an address a name resolved to.
addressSocket :: Socket.AddrInfo -> IO Socket.Socket
addressSocket info = streamSocket (Socket.addrFamily info) (Socket.addrProtocol info) (Socket.addrAddress info)

-- | A stream socket of a family and protocol connected to an address,
-- which no program this process starts inherits ('closeOnExec').  One
-- that cannot be marked fails the connection at once ('unmarkedSocket'),
-- whatever addresses are left to try.
streamSocket :: Socket.Family -> Socket.ProtocolNumber -> Socket.SockAddr -> IO Socket.Socket
streamSocket family protocol address =
  bracketOnError (Socket.socket family Socket.Stream protocol) Socket.close $ \sock -> do
    closeOnExec sock `catch` unmarkedSocket
    Socket.connect sock address
    pure sock

-- | A socket that could not be marked so that no program this process
-- starts inherits it ('closeOnExec'), with the system's failure, shown in
-- upstream's words.  The connection fails with it ('unmarkedSocket'), and
-- the transfer is not retried: upstream keeps its socket callback's
-- failure while curl goes on to the host's next address (@cf_socket_open@
-- in lib\/cf-socket.c and @cf_ip_ballers_run@ in lib\/cf-ip-happy.c at
-- curl 8.23.0), then fails the transfer with it, whatever curl made of
-- the connection, and never retries it (@cloexecCallback@ and @finish@ in
-- filetransfer.cc at 2.36.0).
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
