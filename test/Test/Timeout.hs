{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The timeouts every transfer waits by ("Nix.Http.Timeout"): the
-- settings as curl reads them, the low-speed check as a model of curl's,
-- the order curl tries a host's addresses in, and, against loopback
-- servers, a connection not made in time, a host whose first address
-- never answers, a connect the system gives up on, a server that stalls
-- a download or an upload, an upload interrupted where it waits, reads
-- interrupted as they begin, a body that arrives slowly but steadily, the
-- managers a process keeps, and timeouts beside transfers they must not
-- touch.
module Test.Timeout
  ( testTransferTimeouts,
    testTransferTimeoutsIO,
    withTlsServerAs,
    readRequestHead,
  )
where

import Control.Concurrent (threadDelay, yield)
import Control.Concurrent.Async (async, cancel, concurrently, forConcurrently, replicateConcurrently, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, bracket, bracketOnError, displayException, finally, fromException, try)
import Control.Monad (foldM, forever, replicateM, unless, when, (>=>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Default.Class (def)
import Data.Either (fromLeft)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (getCurrentTime)
import Data.Word (Word16)
import Foreign.C.Types (CInt, CLong, CULong)
import GHC.Clock (getMonotonicTime)
import HttpFixture (Clients (..), Reply (..), readHeaders, serveListener, withCountedDirectoryServer, withRequestServer, withSilentServer)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (Connection (connectionClose, connectionRead, connectionWrite), unHttpExceptionContentWrapper)
import Network.HTTP.Types.Status (statusCode)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import qualified Network.TLS as TLS
import Nix.Fetch.Download (DownloadSource (..), withUrlBody)
import Nix.Http (AttemptFailure (..), RetryEffects (..), TransferPolicy (..), attemptFailureMessage, defaultTransferPolicy, downloadUrlWith, withTransfer)
import Nix.Http.Manager.Internal (ConnectPlace (..), ServerTrust (..), attemptOrder, connectAddresses, connectionsPerHost, keptManagerCount, managerFor, managersKept, newTransferManagers, plainConnectionOver)
import Nix.Http.Timeout
  ( TransferTimeout (..),
    TransferTimeouts (..),
    connectLimitMicros,
    newSpeedCheck,
    speedCheckAllowance,
    speedCheckWaited,
    stallLimitSeconds,
  )
import Nix.Push (PushCompression (..), PushConfig (..), mkPartSize, pushPaths)
import Nix.Push.Source (localPushSource)
import qualified Nix.Realise as Realise
import Nix.Store (addToStore)
import Nix.Store.Path.Internal (StorePath (..))
import qualified Nix.Substituter as Subst
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import qualified System.Info as SI
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, settled, testLogger, withTempStore)
import Test.Proxy (withProxyVariables)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- The settings and the check
-- ---------------------------------------------------------------------------

-- | The settings as curl reads them, and the low-speed check's laws.
testTransferTimeouts :: IO [Bool]
testTransferTimeouts = do
  putStrLn "http/timeouts"
  sequence
    [ -- curl's connect timeout is its own 300 seconds for 0, and for a
      -- value it refuses, one that is no C long.
      runTest "connect-timeout is a limit of its seconds, 0 and a value past a C long being curl's own 300" $
        assertEqual
          "limits"
          [Just 15000000, Just 1000000, Just 300000000, Just 300000000]
          (map (\seconds -> connectLimitMicros (TransferTimeouts seconds 300)) [15, 1, 0, pastLong]),
      -- curl takes no low-speed check for 0 or a value it refuses, and
      -- holds no more than 65535 seconds.
      runTest "stalled-download-timeout is a limit of its seconds up to 65535, and none for 0 or a value past a C long" $
        assertEqual
          "limits"
          [Just 300, Just 1, Just 65535, Just 65535, Just 65535, Nothing, Nothing]
          (map (stallLimitSeconds . TransferTimeouts 15) [300, 1, 65535, 65536, fromIntegral (maxBound :: CLong), 0, pastLong]),
      runTestM "with nothing moving, a fresh check allows its limit's seconds and no more" $
        property $ \(QC.Positive limit) ->
          speedCheckAllowance (newSpeedCheck limit) QC.=== toInteger limit * microsPerSecond,
      -- curl's speed is whole bytes over the microseconds between its
      -- records, so a byte a second exactly can measure under one; two a
      -- second never does.
      runTestM "waits of at most half a second that each move a byte never fail the check" $
        property $ \(QC.Positive limit) waits ->
          let moved = foldM (\check (QC.Positive micros) -> speedCheckWaited (min micros (microsPerSecond `div` 2)) 1 check) (newSpeedCheck limit) (waits :: [QC.Positive Integer])
           in QC.property (isJust moved),
      runTestM "after any waits, a wait of the allowance with nothing moving fails, and the allowance is within the limit and the window" $
        property $ \(QC.Positive limit) waits ->
          case foldM (\check (QC.NonNegative tenths, QC.NonNegative bytes) -> speedCheckWaited (tenths * microsPerSecond `div` 10) bytes check) (newSpeedCheck limit) (waits :: [(QC.NonNegative Integer, QC.NonNegative Int)]) of
            Nothing -> QC.discard
            Just check ->
              let allowance = speedCheckAllowance check
               in QC.conjoin
                    [ QC.counterexample "the allowance fails" (isNothing (speedCheckWaited allowance 0 check)),
                      QC.counterexample "the allowance is some time" (allowance > 0),
                      QC.counterexample "the allowance is within the limit and the window" (allowance <= (toInteger limit + 7) * microsPerSecond)
                    ],
      runTestM "a transfer moving a byte every two seconds fails once its limit has passed" $
        property $ \limit ->
          let halfSpeed = iterate (>>= speedCheckWaited (2 * microsPerSecond) 1) (Just (newSpeedCheck (QC.getPositive limit)))
              waitsBeforeFailure = length (takeWhile isJust halfSpeed)
           in QC.counterexample (show waitsBeforeFailure) (toInteger waitsBeforeFailure * 2 <= toInteger (QC.getPositive limit :: Word16) + 2),
      -- A GET writes its request's head, a few hundred bytes, and then
      -- waits: the head is in the speed for the five seconds it is taken
      -- over, and the check fails the limit's seconds after it has left.
      runTest "a request's head counts toward the speed until it leaves the five seconds the speed is taken over" $
        assertEqual
          "allowance"
          (Just ((6 + 2) * microsPerSecond))
          (speedCheckAllowance <$> speedCheckWaited 50 200 (newSpeedCheck 2)),
      runTest "a host's addresses are tried as curl's happy eyeballs tries them: IPv6 first, then the families in turn, each in the resolver's order" $
        assertEqual
          "orders"
          [[6, 41, 7, 42, 43], [41, 42], [6, 7]]
          (map (map portOf . attemptOrder) [[four 41, six 6, four 42, six 7, four 43], [four 41, four 42], [six 6, six 7]])
    ]
  where
    pastLong = fromIntegral (maxBound :: CLong) + 1 :: CULong
    four port = Socket.defaultHints {Socket.addrFamily = Socket.AF_INET, Socket.addrAddress = Socket.SockAddrInet port (Socket.tupleToHostAddress (127, 0, 0, 1))}
    six port = Socket.defaultHints {Socket.addrFamily = Socket.AF_INET6, Socket.addrAddress = Socket.SockAddrInet6 port 0 (0, 0, 0, 1) 0}
    portOf info = case Socket.addrAddress info of
      Socket.SockAddrInet port _ -> toInteger port
      Socket.SockAddrInet6 port _ _ _ -> toInteger port
      _ -> 0

-- ---------------------------------------------------------------------------
-- Transfers
-- ---------------------------------------------------------------------------

-- | Each timeout against loopback servers.  The tests that hold servers
-- of their own run at once, their outcomes told in order; those that set
-- the proxy variables, which every transfer reads, the one that interrupts
-- many reads, and the one that runs many transfers beside timeouts, run
-- after them, one at a time.
testTransferTimeoutsIO :: IO [Bool]
testTransferTimeoutsIO = do
  putStrLn "http/timeouts-io"
  outcomes <- forConcurrently independent (\(name, test) -> (,) name <$> settled test)
  told <- traverse (uncurry runTest) outcomes
  alone <- sequence [connectExchange, socksExchange, interrupted, besideTimeouts]
  pure (told <> alone)
  where
    independent =
      [ -- The TLS handshake is part of making the connection, and a server
        -- that takes the connection and never answers it never makes one.
        ( "an https connection not made within connect-timeout fails in upstream's words, once",
          withSilentServer $ \base taken -> do
            let url = secure base <> "/x"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
            connections <- taken
            pure $
              connectTimedOut url result
                `andThen` assertEqual "connections" 1 connections
                `andThen` within 1 10 seconds
        ),
        ( "a plain connection not made within connect-timeout fails in upstream's words",
          withUnansweredAddress $ \dead -> do
            let url = "http://127.0.0.1:" <> T.pack (show (portOfAddress dead)) <> "/x"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
            pure (connectTimedOut url result `andThen` within 1 10 seconds)
        ),
        -- curl starts the next address once the last has gone on for its
        -- happy eyeballs delay, so an address that never answers costs
        -- that much, not the connection's whole time.
        ( "a host whose first address never answers is connected at its second, curl's happy eyeballs delay later, and the first attempt's socket is closed",
          withUnansweredAddress $ \dead -> withListener $ \live -> do
            opened <- newIORef []
            let told sock = atomicModifyIORef' opened (\earlier -> (sock : earlier, ()))
            (result, seconds) <- timed (try (connectAddresses (TransferTimeouts 15 300) (ConnectPlace "127.0.0.1" 80 Nothing) told [addressInfo dead, addressInfo live]))
            case result of
              Just (Right sock) -> do
                peer <- Socket.getPeerName sock
                sockets <- readIORef opened
                others <- traverse isClosed (filter (/= sock) sockets)
                Socket.close sock
                pure $
                  assertEqual "peer" live peer
                    `andThen` assertEqual "the other sockets closed" [True] others
                    `andThen` within 0.2 2 seconds
              other -> pure (Fail ("expected a connection to the second address, got " <> T.pack (show (fmap (either (\failure -> Left (show (failure :: SomeException))) (const (Right ()))) other))))
        ),
        -- curl turns a race whose last connect the system ended for its
        -- time into its timeout, which upstream does not try again; the
        -- system's wait is cut to a second or so here.
        ( "a connect the system gives up on for its time fails as curl's timeout, in curl's words",
          case systemConnectWait of
            Nothing -> skipping "this system's wait for a connection is not set here"
            Just shortened -> withUnansweredAddress $ \dead -> do
              (result, seconds) <- timed (try (connectAddresses (TransferTimeouts 15 300) (ConnectPlace "origin.invalid" 443 (Just "proxy.invalid")) shortened [addressInfo dead]))
              pure $ case result of
                Just (Left failure)
                  | Just (HTTP.ConnectionFailure inner) <- HTTP.unHttpExceptionContentWrapper <$> fromException failure,
                    Just gaveUp@(ConnectGaveUp {}) <- fromException inner ->
                      ( case T.stripPrefix "Failed to connect to origin.invalid:443 over proxy proxy.invalid after " (T.pack (displayException gaveUp)) of
                          Just rest | " ms: Could not connect to server" `T.isSuffixOf` rest -> Pass
                          _ -> Fail ("worded " <> T.pack (displayException gaveUp))
                      )
                        `andThen` within 0.5 12 seconds
                other -> Fail ("expected the system to give up on the connect, got " <> T.pack (show (fmap (either (\failure -> Left (show (failure :: SomeException))) (const (Right ()))) other)))
        ),
        ( "a substitution's connection not made within connect-timeout fails the cache's opening once, which says why",
          withSilentServer $ \base taken -> do
            told <- newIORef []
            let cache = Subst.CacheConfig (secure base) [] [] Subst.RequireSigs
                path = StorePath (T.replicate 32 "a") "waited"
                policy = defaultTransferPolicy {tpDelayMs = 1, tpTimeouts = TransferTimeouts 1 300}
                effects = RetryEffects {reSleepMs = const (pure ()), reDraw = pure . fst, reNow = getCurrentTime, reWarn = \message -> atomicModifyIORef' told (\earlier -> (message : earlier, ()))}
            _ <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger policy effects Realise.NoFallback [cache] path)
            connections <- taken
            warned <- readIORef told
            pure (assertEqual "connections, retries" (1, []) (connections, warned))
        ),
        ( "a push's connection not made within connect-timeout fails the push in upstream's words, once",
          withSilentServer $ \base taken -> do
            tmpBase <- getTemporaryDirectory
            let source = tmpBase </> "nova-nix-test-timeout-push"
                path = StorePath (T.replicate 32 "b") "pushed"
            forceRemoveIfExists source
            createDirectoryIfMissing True source
            BS.writeFile (source </> "payload") "pushed"
            outcome <- newIORef Nothing
            _ <- withTempStore $ \store -> do
              addToStore store source path Nothing []
              case mkPartSize (64 * 1024 * 1024) of
                Nothing -> pure [False]
                Just partSize -> do
                  let config = PushConfig {pcCacheUrl = secure base, pcApiKey = Just "key", pcCompression = PushNone, pcPartSize = partSize, pcTransferPolicy = defaultTransferPolicy {tpDelayMs = 1, tpTimeouts = TransferTimeouts 1 300}}
                  result <- pushPaths config (localPushSource store) [path]
                  atomicModifyIORef' outcome (const (Just result, ()))
                  pure [True]
            forceRemoveIfExists source
            pushed <- readIORef outcome
            connections <- taken
            pure $ case pushed of
              Just (Left message)
                | "Timeout was reached (28) Connection timed out after " `T.isInfixOf` message -> assertEqual "connections" 1 connections
              other -> Fail ("expected the push to time out connecting, got " <> T.pack (show (fmap (fromLeft "a push") other)))
        ),
        -- A server that reads the request and never answers moves nothing
        -- past the request's head, so the check fails once the head has
        -- left the speed, and the download is not tried again.
        ( "a server that never answers fails the download in upstream's words once its stall timeout has passed, and it is not tried again",
          withCountingServer (Hold "") $ \base requests -> do
            let url = base <> "/silent"
            (result, seconds) <- timed (withUrlBody testLogger quickRetries {tpTimeouts = TransferTimeouts 15 1} url (RemoteUrl url) drainBody)
            seen <- requests
            pure $
              assertEqual "failure" (Just (Left ("unable to download '" <> url <> "': Timeout was reached (28) Operation too slow. Less than 1 bytes/sec transferred the last 1 seconds"))) result
                `andThen` assertEqual "requests" 1 seen
                `andThen` within 1 20 seconds
        ),
        ( "a body that stops part way fails the download as an HTTP error of its status, in upstream's words, for good",
          withCountingServer (Hold "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\npartial") $ \base _ -> do
            let url = base <> "/stalled"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 15 1) url drained)
            pure $
              assertEqual "failure" (Just (Left (FatalFailure ("unable to download '" <> url <> "': HTTP error 200 (curl error: Timeout was reached)")))) result
                `andThen` within 1 20 seconds
        ),
        -- curl has the response's code from its status line on, so a head
        -- that stops after it, and a redirect whose body stops while
        -- http-client reads it to follow the redirect, fail by it.
        ( "a head that stops after its status line fails the download as an HTTP error of that status, in upstream's words",
          withCountingServer (Hold "HTTP/1.1 200 OK\r\n") $ \base _ -> do
            let url = base <> "/headless"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 15 1) url drained)
            pure $
              assertEqual "failure" (Just (Left (FatalFailure ("unable to download '" <> url <> "': HTTP error 200 (curl error: Timeout was reached)")))) result
                `andThen` within 1 20 seconds
        ),
        ( "a redirect whose body stops part way fails the download as an HTTP error of the redirect's status, in upstream's words",
          withCountingServer (Hold "HTTP/1.1 301 Moved Permanently\r\nLocation: /elsewhere\r\nContent-Length: 100\r\n\r\npartial") $ \base _ -> do
            let url = base <> "/moved"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 15 1) url drained)
            pure $
              assertEqual "failure" (Just (Left (FatalFailure ("unable to download '" <> url <> "': HTTP error 301 (curl error: Timeout was reached)")))) result
                `andThen` within 1 20 seconds
        ),
        -- The timeout decides before the status, so a 503 is not retried,
        -- and what of its body arrived is shown.
        ( "a failed response whose body stops part way fails for good, its body shown as upstream shows one",
          withCountingServer (Hold "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 100\r\n\r\nbusy") $ \base requests -> do
            let url = base <> "/busy"
            (result, seconds) <- timed (withUrlBody testLogger quickRetries {tpTimeouts = TransferTimeouts 15 1} url (RemoteUrl url) drainBody)
            seen <- requests
            pure $
              assertEqual "failure" (Just (Left ("unable to download '" <> url <> "': HTTP error 503 (curl error: Timeout was reached)\n\nresponse body:\n\nbusy"))) result
                `andThen` assertEqual "requests" 1 seen
                `andThen` within 1 20 seconds
        ),
        -- An upload's bytes count as they are sent, so one whose server
        -- stops reading stalls once the system's buffers are full.
        ( "an upload whose server stops reading fails once its stall timeout has passed",
          withRoutedServer (\_ _ -> forever (threadDelay 1000000)) $ \base -> do
            (result, seconds) <- timed (try (uploadTo (base <> "/upload") =<< freshManager (pure (JudgedBy def))))
            pure (stalledUpload result `andThen` within 1 30 seconds)
        ),
        -- Each call of the system a write makes counts its bytes as it
        -- returns, so an upload that moves steadily is not failed however
        -- long one write of it takes: this one's body is one write, which
        -- takes longer than what the check allows a wait once the
        -- request's head has moved, the limit's second and the five or so
        -- the head keeps the speed up for.
        ( "an upload the server reads slowly but steadily is not failed",
          withSlowReader slowUpload $ \base -> do
            request <- HTTP.parseRequest (T.unpack (base <> "/upload"))
            manager <- freshManager (pure (JudgedBy def))
            (result, seconds) <- timed (try (withTransfer request {HTTP.method = "PUT", HTTP.requestBody = HTTP.RequestBodyBS (BS.replicate slowUpload 0x78)} manager (pure . HTTP.responseStatus)))
            pure $ case result of
              Just (Right status) -> assertEqual "status" 200 (statusCode status) `andThen` within 7.5 60 seconds
              other -> Fail ("expected the upload to be taken, got " <> T.pack (show (fmap (either (\failure -> Left (show (failure :: HTTP.HttpException))) (const (Right ()))) other)))
        ),
        -- curl counts each of its sends, so a peer that takes a write a
        -- little at a time moves the speed with every part it takes, and
        -- one that takes some every tenth of a second is not failed under a
        -- second's stall timeout, however long the write takes.
        ( "a write the peer takes a little at a time, in partial sends, is not failed by a short stall timeout",
          trickledWrite
        ),
        -- Upstream's curl closes a connection whose time ran out without
        -- TLS's goodbye, which a server that stopped reading would hold
        -- up for ever.
        ( "an https upload whose server stops reading fails once its stall timeout has passed, its connection closed without TLS's goodbye",
          withTlsServer id (\_ context -> readRequestHead context *> forever (threadDelay 1000000)) $ \base -> do
            (result, seconds) <- timed (try (uploadTo (base <> "/upload") =<< freshManager (pure trustingAnyCertificate)))
            pure (stalledUpload result `andThen` within 1 30 seconds)
        ),
        -- curl ends an interrupted transfer as an aborted one, closing its
        -- connection without TLS's goodbye, which a server that stopped
        -- reading would hold up for ever: with the stall timeout off,
        -- nothing else would end it.  TLS 1.2 leaves a record's kind in
        -- the clear, so what the client wrote after the request's head is
        -- read as records, for any alert, close_notify among them.
        ( "an https upload interrupted where it waits is closed at once, without TLS's goodbye",
          do
            finished <- newEmptyMVar
            written <- newEmptyMVar
            let serve client context = do
                  readRequestHead context
                  readMVar finished
                  drainRaw client >>= putMVar written
            withTlsServer tls12Only serve $ \base -> do
              manager <- newTransferManagers (pure trustingAnyCertificate) >>= (`managerFor` TransferTimeouts 15 0)
              (result, seconds) <- timed (timeout 1000000 (try (uploadTo (base <> "/upload") manager)))
              putMVar finished ()
              after <- timeout (10 * 1000000) (readMVar written)
              pure $ case result of
                Just Nothing -> within 1 3 seconds `andThen` assertEqual "alert records after the request's head" (Just 0) (alertRecords <$> after)
                Just (Just outcome) -> Fail ("expected the upload to be interrupted, got " <> T.pack (show (outcome :: Either HTTP.HttpException ())))
                Nothing -> Fail "the interrupted upload's connection was not closed"
        ),
        ( "a TLS 1.2 server without the extended main secret is connected to",
          answeredOverTls (tls12Only . withMainSecret TLS.NoEMS)
        ),
        -- A server that requires the extension refuses a client that does
        -- not offer it.
        ( "a TLS 1.2 server that requires the extended main secret is offered it",
          answeredOverTls (tls12Only . withMainSecret TLS.RequireEMS)
        ),
        ( "a body that arrives slowly but steadily is not failed",
          withCountingServer (Paced "HTTP/1.1 200 OK\r\nContent-Length: 8\r\nConnection: close\r\n\r\n" "steadily" 400000) $ \base _ -> do
            (result, _) <- timed (downloadUrlWith (TransferTimeouts 15 1) (base <> "/paced") drained)
            pure (assertEqual "body" (Just (Right "steadily")) (either (Left . attemptFailureMessage) Right <$> result))
        ),
        -- With a stall timeout of 1 the check fails this pause, once the
        -- heads have left the speed.
        ( "with stalled-download-timeout 0 a pause past what the check would allow is waited out",
          withCountingServer (Paced "HTTP/1.1 200 OK\r\nContent-Length: 1\r\nConnection: close\r\n\r\n" "k" 7500000) $ \base _ -> do
            (result, _) <- timed (downloadUrlWith (TransferTimeouts 15 0) (base <> "/paused") drained)
            pure (assertEqual "body" (Just (Right "k")) (either (Left . attemptFailureMessage) Right <$> result))
        ),
        ( "managers are kept for the timeouts most recently used alone, however many a daemon's clients set",
          do
            managers <- newTransferManagers (pure (JudgedBy def))
            traverse_ (\seconds -> managerFor managers (TransferTimeouts seconds 300)) [1 .. 40]
            many <- keptManagerCount managers
            _ <- managerFor managers (TransferTimeouts 40 300)
            again <- keptManagerCount managers
            pure (assertEqual "kept" (managersKept, managersKept) (many, again))
        ),
        ( "the connections of as many requests as are made of a host at once are kept for the next requests",
          withCountedDirectoryServer "." $ \base taken -> do
            manager <- freshManager (pure (JudgedBy def))
            request <- HTTP.parseRequest (T.unpack (base <> "/absent"))
            -- A response holds its connection until its body has been read.
            let together = replicateM connectionsPerHost (HTTP.responseOpen request manager) >>= traverse_ (HTTP.brConsume . HTTP.responseBody)
            together *> together
            assertEqual "connections" connectionsPerHost <$> taken
        )
      ]
    -- The exchange of an HTTP proxy's tunnel, and of a SOCKS proxy, are
    -- part of making the connection.
    connectExchange =
      runTestM "an HTTP proxy's CONNECT exchange that does not end within connect-timeout fails in upstream's words" $
        withSilentServer $ \proxy _ ->
          withProxyVariables [("https_proxy", T.unpack proxy)] $ do
            let url = "https://origin.invalid/x"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
            pure (connectTimedOut url result `andThen` within 1 10 seconds)
    socksExchange =
      runTestM "a SOCKS proxy's exchange that does not end within connect-timeout fails in upstream's words" $
        withSilentServer $ \proxy _ ->
          withProxyVariables [("http_proxy", "socks5h://" <> T.unpack (T.drop (T.length "http://") proxy))] $ do
            let url = "http://origin.invalid/x"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
            pure (connectTimedOut url result `andThen` within 1 10 seconds)
    interrupted =
      runTestM "a read interrupted as it begins leaves no receive behind it to take the bytes of the next" interruptedReads
    -- Connections open and close throughout, so a socket a timeout
    -- touched after its wait, or by a handle the system had since given
    -- to another socket, would break a transfer beside it.  Windows'
    -- waits are ended otherwise than these systems', which its own run
    -- of this test shows.
    besideTimeouts =
      runTestM "timeouts end only their own transfers: bodies read in many short reads beside connections and transfers that time out arrive whole" $
        withSilentServer $ \silent _ ->
          withRoutedServer routed $ \base -> do
            stop <- newIORef False
            outcome <-
              timeout (60 * 1000000) $
                concurrently
                  (forConcurrently [1 :: Int, 2] (const (downloadUrlWith (TransferTimeouts 15 1) (base <> "/stall") drained)) <* atomicWriteIORef stop True)
                  ( concurrently
                      (forConcurrently [1 :: Int .. 6] (const (untilStopped stop (const (downloadUrlWith (TransferTimeouts 1 300) (secure silent <> "/x") drained)))))
                      (forConcurrently [1 :: Int .. 4] (untilStopped stop . pacedOnce base))
                  )
            pure $ case outcome of
              Nothing -> Fail "the transfers did not end"
              Just (stalls, (connects, paced)) ->
                assertEqual "stalls" (replicate 2 (Just ("HTTP error 200 (curl error: Timeout was reached)" :: Text))) (map stalledDetail stalls)
                  `andThen` assertEqual "connections that time out" [] [failure | attempts <- connects, failure <- attempts, not (connectTimedOutDetail failure)]
                  `andThen` assertEqual "bodies that did not arrive whole" [] [answer | answers <- paced, answer@(Left _) <- answers]
                  `andThen` (if not (any null connects) && all ((>= 5) . length) paced then Pass else Fail "too few transfers ran beside the timeouts")
    freshManager readTls = newTransferManagers readTls >>= (`managerFor` TransferTimeouts 15 1)
    answeredOverTls adjust = do
      let serve _ context = do
            readRequestHead context
            TLS.sendData context "HTTP/1.1 200 OK\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
            TLS.bye context
      withTlsServer adjust serve $ \url -> do
        manager <- freshManager (pure trustingAnyCertificate)
        request <- HTTP.parseRequest (T.unpack url)
        status <- withTransfer request manager (pure . statusCode . HTTP.responseStatus)
        pure (assertEqual "status" 200 status)
    slowUpload = 96 * 1024 * 1024
    quickRetries = defaultTransferPolicy {tpDelayMs = 1, tpRateLimitedDelayMs = 1}
    -- A body of the request's own, sent sixteen bytes at a time, two
    -- milliseconds apart; and a body that stops after its first byte.
    routed target client = case BS8.stripPrefix "/paced/" target of
      Just _ -> do
        let body = pacedBody target
        SocketBS.sendAll client ("HTTP/1.1 200 OK\r\nContent-Length: " <> BS8.pack (show (BS.length body)) <> "\r\nConnection: close\r\n\r\n")
        mapM_ (\piece -> threadDelay 2000 >> SocketBS.sendAll client piece) (pieces body)
      Nothing -> do
        SocketBS.sendAll client "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nx"
        drainSocket client
    pieces bytes
      | BS.null bytes = []
      | otherwise = let (piece, rest) = BS.splitAt 16 bytes in piece : pieces rest
    pacedBody target = BS8.take 512 (BS8.concat (replicate 64 (target <> ";")))
    pacedOnce base worker turn = do
      let target = "/paced/" <> BS8.pack (show (worker :: Int)) <> "-" <> BS8.pack (show (turn :: Int))
      answer <- downloadUrlWith (TransferTimeouts 15 1) (base <> TE.decodeUtf8 target) drained
      pure $ case answer of
        Right body | body == pacedBody target -> Right ()
        other -> Left (either attemptFailureMessage (const "a body other than the one sent") other)
    stalledDetail answer = case answer of
      Left (FatalFailure message) -> T.stripPrefix "': " (snd (T.breakOn "': " message))
      _ -> Nothing
    connectTimedOutDetail answer = case answer of
      Left (FatalFailure message) -> "Timeout was reached (28) Connection timed out after " `T.isInfixOf` message
      _ -> False
    secure base = "https://" <> T.drop (T.length "http://") base
    connectTimedOut url result = case result of
      Just (Left (FatalFailure message))
        | Just rest <- T.stripPrefix ("unable to download '" <> url <> "': Timeout was reached (28) Connection timed out after ") message,
          (digits, " milliseconds") <- T.span (`elem` ['0' .. '9']) rest,
          Just elapsed <- readMilliseconds digits,
          elapsed >= 1000 ->
            Pass
      other -> Fail ("expected the connection to time out, got " <> T.pack (show (fmap (either (Left . attemptFailureMessage) (const (Right ()))) other)))
    readMilliseconds digits
      | T.null digits = Nothing
      | otherwise = Just (T.foldl' (\acc digit -> acc * 10 + toInteger (fromEnum digit - fromEnum '0')) 0 digits)

-- | A loopback server that answers every request with the reply given,
-- and how many requests it has read.
withCountingServer :: Reply -> (Text -> IO Int -> IO a) -> IO a
withCountingServer reply action = do
  seen <- newIORef 0
  withRequestServer (\_ -> atomicModifyIORef' seen (\count -> (count + 1, reply))) (\base -> action base (readIORef seen))

-- | A loopback address a connection to is neither taken nor refused, its
-- first packet left unanswered.  Linux and macOS leave one unanswered
-- when a listener's queue is full: a listener that takes no connection,
-- with connections of its own made to it until one is not taken within a
-- moment, as many as the system queues.  Windows refuses one then, and
-- leaves one unanswered when the listener decides on each connection
-- itself (@SO_CONDITIONAL_ACCEPT@) and never does.
withUnansweredAddress :: (Socket.SockAddr -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
withUnansweredAddress action = bracket listener Socket.close (Socket.getSocketName >=> action)
  where
    listener = bracketOnError (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.setSockOpt sock conditionalAccept (1 :: CInt)
      Socket.bind sock (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen sock 8
      pure sock
    -- SO_CONDITIONAL_ACCEPT, at SOL_SOCKET.
    conditionalAccept = Socket.SockOpt 0xffff 0x3002
#else
withUnansweredAddress action =
  bracket (loopbackListener 1) Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    bracket (fill address []) (mapM_ Socket.close) (const (action address))
  where
    fill address queued = do
      sock <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      taken <- timeout queuedMicros (try (Socket.connect sock address) :: IO (Either IOError ()))
      case taken of
        Just (Right ())
          | length queued < maxQueued -> fill address (sock : queued)
        _ -> pure (sock : queued)
    queuedMicros = 300000
    maxQueued = 64 :: Int
#endif

-- | Cut the system's own wait for a connection, on a socket about to
-- connect, to a second or so, where this system lets a socket set it:
-- macOS's @TCP_CONNECTIONTIMEOUT@, in seconds; Linux's @TCP_SYNCNT@, the
-- times a connection's first packet is sent again, once taking three
-- seconds; and Windows' @TCP_MAXRT@, in seconds, each at @IPPROTO_TCP@.
systemConnectWait :: Maybe (Socket.Socket -> IO ())
#if defined(darwin_HOST_OS)
systemConnectWait = Just (\sock -> Socket.setSockOpt sock (Socket.SockOpt 6 0x20) (1 :: CInt))
#elif defined(linux_HOST_OS)
systemConnectWait = Just (\sock -> Socket.setSockOpt sock (Socket.SockOpt 6 7) (1 :: CInt))
#elif defined(mingw32_HOST_OS)
systemConnectWait = Just (\sock -> Socket.setSockOpt sock (Socket.SockOpt 6 5) (1 :: CInt))
#else
systemConnectWait = Nothing
#endif

-- | A loopback address that takes each connection into its backlog,
-- which nothing reads.
withListener :: (Socket.SockAddr -> IO a) -> IO a
withListener action = bracket (loopbackListener 8) Socket.close (Socket.getSocketName >=> action)

-- | A stream socket listening on a free loopback port, with the backlog
-- given.
loopbackListener :: Int -> IO Socket.Socket
loopbackListener backlog = bracketOnError (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
  Socket.bind sock (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
  Socket.listen sock backlog
  pure sock

-- | An address as the resolver would give it for a stream.
addressInfo :: Socket.SockAddr -> Socket.AddrInfo
addressInfo address = Socket.defaultHints {Socket.addrFamily = Socket.AF_INET, Socket.addrSocketType = Socket.Stream, Socket.addrAddress = address}

-- | An address's port.
portOfAddress :: Socket.SockAddr -> Integer
portOfAddress address = case address of
  Socket.SockAddrInet port _ -> toInteger port
  _ -> 0

-- | Whether a socket has been closed.
isClosed :: Socket.Socket -> IO Bool
isClosed sock = Socket.withFdSocket sock (pure . (== -1))

-- | Upload a body far larger than the system's buffers hold with a PUT
-- through the manager given.
uploadTo :: Text -> HTTP.Manager -> IO ()
uploadTo url manager = do
  request <- HTTP.parseRequest (T.unpack url)
  withTransfer request {HTTP.method = "PUT", HTTP.requestBody = HTTP.RequestBodyBS (BS.replicate (32 * 1024 * 1024) 0x78)} manager (const (pure ()))

-- | That an upload failed for moving less than a byte a second for a
-- second.
stalledUpload :: Maybe (Either HTTP.HttpException ()) -> TestResult
stalledUpload result = case result of
  Just (Left (HTTP.HttpExceptionRequest _ (HTTP.InternalException inner)))
    | Just (TransferTooSlow 1) <- fromException inner -> Pass
  Just other -> Fail ("expected the upload to stall, got " <> T.pack (show other))
  Nothing -> Fail "the upload did not end"

-- | A loopback TLS server, with the certificate kept under test\/data
-- and its parameters as the function given makes them, that serves each
-- connection on a thread of its own, with its socket and its TLS, once
-- its handshake is made.  The callback gets the base URL.
withTlsServer :: (TLS.ServerParams -> TLS.ServerParams) -> (Socket.Socket -> TLS.Context -> IO ()) -> (Text -> IO a) -> IO a
withTlsServer = withTlsServerAs "loopback-cert.pem" "loopback-key.pem"

-- | 'withTlsServer' with the certificate and key in the files named, of
-- @test\/data\/tls@.
withTlsServerAs :: FilePath -> FilePath -> (TLS.ServerParams -> TLS.ServerParams) -> (Socket.Socket -> TLS.Context -> IO ()) -> (Text -> IO a) -> IO a
withTlsServerAs certificateFile keyFile adjust serve action = do
  loaded <- TLS.credentialLoadX509 ("test" </> "data" </> "tls" </> certificateFile) ("test" </> "data" </> "tls" </> keyFile)
  credential <- either fail pure loaded
  let params = adjust def {TLS.serverShared = def {TLS.sharedCredentials = TLS.Credentials [credential]}}
  bracket (loopbackListener 8) Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    serveListener EachOnItsOwnThread sock (\client -> TLS.contextNew client params >>= \context -> TLS.handshake context *> serve client context) (action ("https://127.0.0.1:" <> T.pack (show (portOfAddress address))))

-- | A TLS server's parameters with TLS 1.2 alone.
tls12Only :: TLS.ServerParams -> TLS.ServerParams
tls12Only params = params {TLS.serverSupported = (TLS.serverSupported params) {TLS.supportedVersions = [TLS.TLS12]}}

-- | A TLS server's parameters with the extended main secret as given.
withMainSecret :: TLS.EMSMode -> TLS.ServerParams -> TLS.ServerParams
withMainSecret mode params = params {TLS.serverSupported = (TLS.serverSupported params) {TLS.supportedExtendedMainSecret = mode}}

-- | What a client sends, as the bytes on the wire, until it ends the
-- connection.
drainRaw :: Socket.Socket -> IO BS.ByteString
drainRaw client = go []
  where
    go held = do
      chunk <- try (SocketBS.recv client 65536) :: IO (Either IOError BS.ByteString)
      case chunk of
        Right bytes | not (BS.null bytes) -> go (bytes : held)
        _ -> pure (BS.concat (reverse held))

-- | How many of the whole TLS records in bytes that start at a record are
-- alerts (content type 21), a record that the bytes end part way through
-- not counted.
alertRecords :: BS.ByteString -> Int
alertRecords bytes = case BS.unpack (BS.take 5 bytes) of
  [kind, _, _, high, low]
    | size <- fromIntegral high * 256 + fromIntegral low,
      BS.length bytes >= 5 + size ->
        fromEnum (kind == 21) + alertRecords (BS.drop (5 + size) bytes)
  _ -> 0

-- | Read a request's head over TLS, and nothing after it.
readRequestHead :: TLS.Context -> IO ()
readRequestHead context = go BS.empty
  where
    go held = unless ("\r\n\r\n" `BS.isInfixOf` held) $ do
      chunk <- TLS.recvData context
      unless (BS.null chunk) (go (held <> chunk))

-- | TLS that takes any server's certificate, for the loopback server's,
-- which no store vouches for.
trustingAnyCertificate :: ServerTrust
trustingAnyCertificate = JudgedBy def {TLS.sharedValidationCache = TLS.ValidationCache (\_ _ _ -> pure TLS.ValidationCachePass) (\_ _ _ -> pure ())}

-- | Run an action under a limit far past any of the tests', what it gave
-- or nothing when it was still running, and the seconds it took.  They are
-- those of the clock that timeouts are kept by: the system sets the time of
-- day right while a test runs, which can make a second look shorter.
timed :: IO a -> IO (Maybe a, Double)
timed action = do
  started <- getMonotonicTime
  result <- timeout (60 * 1000000) action
  ended <- getMonotonicTime
  pure (result, ended - started)

-- | That a transfer took at least the seconds of its timeout and less than
-- a bound far past it.
within :: Double -> Double -> Double -> TestResult
within least most seconds
  | seconds >= least && seconds < most = Pass
  | otherwise = Fail ("took " <> T.pack (show seconds) <> " seconds, expected from " <> T.pack (show least) <> " to " <> T.pack (show most))

-- | A body read whole, as one attempt's success.
drained :: HTTP.BodyReader -> IO (Either AttemptFailure BS.ByteString)
drained = fmap (Right . BS.concat) . HTTP.brConsume

-- | A pull source read whole.
drainBody :: IO BS.ByteString -> IO BS.ByteString
drainBody pull = go []
  where
    go held = do
      chunk <- pull
      if BS.null chunk then pure (BS.concat (reverse held)) else go (chunk : held)

-- | A property's QuickCheck result as a test's.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | A test this platform does not run, passed and reported as skipped.
skipping :: String -> IO TestResult
skipping reason = Pass <$ putStrLn ("  SKIP  " <> reason)

-- | Whether this is Windows.
onWindows :: Bool
onWindows = SI.os == "mingw32"

microsPerSecond :: Integer
microsPerSecond = 1000000

-- | Run a transfer again and again, given its turn from 1, until the flag
-- is set, each outcome in order.
untilStopped :: IORef Bool -> (Int -> IO a) -> IO [a]
untilStopped stop transfer = go 1 []
  where
    go turn done = do
      stopped <- readIORef stop
      if stopped
        then pure (reverse done)
        else transfer turn >>= \outcome -> go (turn + 1) (outcome : done)

-- | A loopback server that serves each connection on a thread of its own,
-- handing the route the request's target and the client's socket.
withRoutedServer :: (BS.ByteString -> Socket.Socket -> IO ()) -> (Text -> IO a) -> IO a
withRoutedServer route action =
  bracket (loopbackListener 64) Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    serveListener EachOnItsOwnThread sock serve (action ("http://127.0.0.1:" <> T.pack (show (portOfAddress address))))
  where
    serve client = do
      header <- readHeaders client BS.empty
      case BS8.words (BS8.takeWhile (/= '\r') header) of
        _ : target : _ -> route target client
        _ -> pure ()

-- | A loopback server that reads each request's body of so many bytes
-- slowly but steadily, a mebibyte every tenth of a second, and then
-- answers it with a 200.
withSlowReader :: Int -> (Text -> IO a) -> IO a
withSlowReader expected action =
  bracket (loopbackListener 8) Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    serveListener EachOnItsOwnThread sock serve (action ("http://127.0.0.1:" <> T.pack (show (portOfAddress address))))
  where
    serve client = do
      arrived <- readHeaders client BS.empty
      let (_, body) = BS.breakSubstring "\r\n\r\n" arrived
      readSlowly client (expected - (BS.length body - 4))
      SocketBS.sendAll client "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"
    readSlowly client left = when (left > 0) $ do
      threadDelay 100000
      taken <- readUpTo client (min left (1024 * 1024)) 0
      unless (taken == 0) (readSlowly client (left - taken))
    readUpTo client wanted got
      | got >= wanted = pure got
      | otherwise = do
          chunk <- SocketBS.recv client (wanted - got)
          if BS.null chunk then pure got else readUpTo client wanted (got + BS.length chunk)

-- | A plain connection of a transfer's, watched for a second's stall
-- timeout, writing to a peer that takes a kibibyte of the write every
-- tenth of a second, over a socket pair whose buffers hold little of it,
-- so that each send moves a part, with garbage collected throughout: the
-- write's outcome.  Windows returns from a send only once all its bytes
-- are taken, so no send there moves a part of itself.
trickledWrite :: IO TestResult
trickledWrite
  | onWindows = skipping "Windows returns from a send only once all its bytes are taken, so no send moves a part of itself"
  | otherwise =
      bracket (Socket.socketPair Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) (\(writer, taker) -> Socket.close writer *> Socket.close taker) $ \(writer, taker) -> do
        Socket.setSocketOption writer Socket.SendBuffer 2048
        Socket.setSocketOption taker Socket.RecvBuffer 2048
        connection <- plainConnectionOver (Just 1) writer
        -- Collecting garbage throughout finds anything of the connection
        -- that nothing holds and that would close the socket under the write.
        withAsync (taking taker trickleBytes) $ \_ -> withAsync (forever (threadDelay 100000 *> performMajorGC)) $ \_ -> do
          -- http-client's connection closes itself once nothing holds its
          -- record, as http-client holds it across a request: the write
          -- and the close taken from it hold only what they use, so the
          -- record is held here until the write has ended.
          held <- newIORef connection
          (result, seconds) <- timed (try (HTTP.connectionWrite connection (BS.replicate trickleBytes 0x78)) `finally` (readIORef held >>= HTTP.connectionClose))
          pure $ case result of
            Just (Right ()) -> within 1 30 seconds
            other -> Fail ("expected the write to be taken, got " <> T.pack (show (fmap (either (\failure -> Left (show (failure :: SomeException))) Right) other)))
  where
    trickleBytes = 32 * 1024
    taking taker left = when (left > 0) $ do
      threadDelay 100000
      chunk <- SocketBS.recv taker (min left 1024)
      unless (BS.null chunk) (taking taker (left - BS.length chunk))

-- | A read of each of many connections whose peers send nothing,
-- interrupted as it begins, and then a byte from each peer: how many of the
-- next reads did not get theirs.  A receive that an interrupted read had
-- left going would take the byte, since the system fills receives in the
-- order they were made.  Each connection has one such read, since the
-- interrupt of a later one can end what an earlier one left.  A read is
-- begun and not yet waiting for so short a time that few interrupts fall in
-- it, so there are many connections.
interruptedReads :: IO TestResult
interruptedReads = do
  (arrived, _) <- timed (replicateConcurrently threads (replicateM connectionsEach readAfterInterrupt))
  pure (assertEqual "reads that did not get their byte" (Just 0) (length . concatMap (filter (/= Just "x")) <$> arrived))
  where
    threads = 16
    connectionsEach = 40
    readAfterInterrupt =
      withLoopbackPair $ \reader peer -> do
        connection <- plainConnectionOver Nothing reader
        -- Held until the last read has ended, as 'trickledWrite' holds its
        -- connection.
        held <- newIORef connection
        ( do
            reading <- async (HTTP.connectionRead connection)
            -- The reading thread runs, until it waits or the scheduler takes
            -- its turn from it.
            yield
            cancel reading
            SocketBS.sendAll peer "x"
            timeout (5 * 1000000) (HTTP.connectionRead connection)
          )
          `finally` (readIORef held >>= HTTP.connectionClose)

-- | The two ends of a loopback connection.
withLoopbackPair :: (Socket.Socket -> Socket.Socket -> IO a) -> IO a
withLoopbackPair action =
  bracket (loopbackListener 1) Socket.close $ \listener -> do
    address <- Socket.getSocketName listener
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \near -> do
      Socket.connect near address
      bracket (fst <$> Socket.accept listener) Socket.close (action near)

-- | Read what a client sends until it ends the connection.
drainSocket :: Socket.Socket -> IO ()
drainSocket client = do
  chunk <- try (SocketBS.recv client 4096) :: IO (Either IOError BS.ByteString)
  case chunk of
    Right bytes -> unless (BS.null bytes) (drainSocket client)
    Left _ -> pure ()
