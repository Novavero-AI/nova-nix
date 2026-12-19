{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The timeouts every transfer waits by ('Nix.Http.Timeout'): the
-- settings as curl reads them, the low-speed check as a model of curl's,
-- and a connection not made in time, a server that stalls and a body
-- that arrives slowly but steadily, against loopback servers, through
-- each kind of transfer.
module Test.Timeout
  ( testTransferTimeouts,
    testTransferTimeoutsIO,
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, forConcurrently)
import Control.Exception (bracket, bracketOnError, try)
import Control.Monad (foldM, unless)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Either (fromLeft)
import Data.IORef (IORef, atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Word (Word16)
import Foreign.C.Types (CLong, CULong)
import HttpFixture (Clients (..), Reply (..), readHeaders, serveListener, withRequestServer, withSilentServer)
import qualified Network.HTTP.Client as HTTP
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Nix.Fetch.Download (DownloadSource (..), withUrlBody)
import Nix.Http (AttemptFailure (..), RetryEffects (..), TransferPolicy (..), attemptFailureMessage, defaultTransferPolicy, downloadUrlWith)
import Nix.Http.Timeout
  ( TransferTimeouts (..),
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
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, runTest, runTestM, testLogger, withTempStore)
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
      runTestM "waits of at most a second that each move a byte never fail the check" $
        property $ \(QC.Positive limit) waits ->
          let moved = foldM (\check (QC.Positive micros) -> speedCheckWaited (min micros microsPerSecond) 1 check) (newSpeedCheck limit) (waits :: [QC.Positive Integer])
           in QC.property (isJust moved),
      runTestM "after any waits, a wait of the allowance with nothing moving passes and one a microsecond longer fails" $
        property $ \(QC.Positive limit) waits ->
          case foldM (\check (QC.NonNegative tenths, QC.NonNegative bytes) -> speedCheckWaited (tenths * microsPerSecond `div` 10) bytes check) (newSpeedCheck limit) (waits :: [(QC.NonNegative Integer, QC.NonNegative Int)]) of
            Nothing -> QC.discard
            Just check ->
              let allowance = speedCheckAllowance check
               in QC.conjoin
                    [ QC.counterexample "the allowance passes" (isJust (speedCheckWaited allowance 0 check)),
                      QC.counterexample "past the allowance fails" (isNothing (speedCheckWaited (allowance + 1) 0 check)),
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
          (Just ((6 + 2) * microsPerSecond - 50))
          (speedCheckAllowance <$> speedCheckWaited 50 200 (newSpeedCheck 2))
    ]
  where
    pastLong = fromIntegral (maxBound :: CLong) + 1 :: CULong

-- ---------------------------------------------------------------------------
-- Transfers
-- ---------------------------------------------------------------------------

-- | Each timeout against loopback servers: a connection that is not made
-- in time, through a download, a substitution and a push, each failing
-- once, a server that never answers or stops part way through a body, and
-- a body that arrives slowly but steadily.
testTransferTimeoutsIO :: IO [Bool]
testTransferTimeoutsIO = do
  putStrLn "http/timeouts-io"
  sequence
    [ -- The TLS handshake is part of making the connection, and a server
      -- that takes the connection and never answers it never makes one.
      runTestM "an https connection not made within connect-timeout fails in upstream's words, once" $
        withSilentServer $ \base taken -> do
          let url = secure base <> "/x"
          (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
          connections <- taken
          pure $
            connectTimedOut url result
              `andThen` assertEqual "connections" 1 connections
              `andThen` within 1 10 seconds,
      runTestM "a plain connection not made within connect-timeout fails in upstream's words" $
        if onWindows
          then skipping "Windows refuses a connection to a full backlog at once"
          else withFullBacklog $ \base -> do
            let url = base <> "/x"
            (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 1 300) url drained)
            pure (connectTimedOut url result `andThen` within 1 10 seconds),
      runTestM "a substitution's connection not made within connect-timeout fails the cache's opening once, which says why" $
        withSilentServer $ \base taken -> do
          told <- newIORef []
          let cache = Subst.CacheConfig (secure base) [] [] Subst.RequireSigs
              path = StorePath (T.replicate 32 "a") "waited"
              policy = defaultTransferPolicy {tpDelayMs = 1, tpTimeouts = TransferTimeouts 1 300}
              effects = RetryEffects {reSleepMs = const (pure ()), reDraw = pure . fst, reNow = getCurrentTime, reWarn = \message -> atomicModifyIORef' told (\earlier -> (message : earlier, ()))}
          _ <- Subst.runQueries Subst.OpeningsPerRun (Subst.queryReferencesWith testLogger policy effects Realise.NoFallback [cache] path)
          connections <- taken
          warned <- readIORef told
          pure (assertEqual "connections, retries" (1, []) (connections, warned)),
      runTestM "a push's connection not made within connect-timeout fails the push in upstream's words, once" $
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
            other -> Fail ("expected the push to time out connecting, got " <> T.pack (show (fmap (fromLeft "a push") other))),
      -- A server that reads the request and never answers moves nothing
      -- past the request's head, so the check fails once the head has
      -- left the speed, and the download is not tried again.
      runTestM "a server that never answers fails the download in upstream's words once its stall timeout has passed, and it is not tried again" $
        withCountingServer (Hold "") $ \base requests -> do
          let url = base <> "/silent"
          (result, seconds) <- timed (withUrlBody testLogger quickRetries {tpTimeouts = TransferTimeouts 15 1} url (RemoteUrl url) drainBody)
          seen <- requests
          pure $
            assertEqual "failure" (Just (Left ("unable to download '" <> url <> "': Timeout was reached (28) Operation too slow. Less than 1 bytes/sec transferred the last 1 seconds"))) result
              `andThen` assertEqual "requests" 1 seen
              `andThen` within 1 20 seconds,
      runTestM "a body that stops part way fails the download as an HTTP error of its status, in upstream's words, for good" $
        withCountingServer (Hold "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\npartial") $ \base _ -> do
          let url = base <> "/stalled"
          (result, seconds) <- timed (downloadUrlWith (TransferTimeouts 15 1) url drained)
          pure $
            assertEqual "failure" (Just (Left (FatalFailure ("unable to download '" <> url <> "': HTTP error 200 (curl error: Timeout was reached)")))) result
              `andThen` within 1 20 seconds,
      -- The timeout decides before the status, so a 503 is not retried,
      -- and what of its body arrived is shown.
      runTestM "a failed response whose body stops part way fails for good, its body shown as upstream shows one" $
        withCountingServer (Hold "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 100\r\n\r\nbusy") $ \base requests -> do
          let url = base <> "/busy"
          (result, seconds) <- timed (withUrlBody testLogger quickRetries {tpTimeouts = TransferTimeouts 15 1} url (RemoteUrl url) drainBody)
          seen <- requests
          pure $
            assertEqual "failure" (Just (Left ("unable to download '" <> url <> "': HTTP error 503 (curl error: Timeout was reached)\n\nresponse body:\n\nbusy"))) result
              `andThen` assertEqual "requests" 1 seen
              `andThen` within 1 20 seconds,
      runTestM "a body that arrives slowly but steadily is not failed" $
        withCountingServer (Paced "HTTP/1.1 200 OK\r\nContent-Length: 8\r\nConnection: close\r\n\r\n" "steadily" 400000) $ \base _ -> do
          (result, _) <- timed (downloadUrlWith (TransferTimeouts 15 1) (base <> "/paced") drained)
          pure (assertEqual "body" (Just (Right "steadily")) (either (Left . attemptFailureMessage) Right <$> result)),
      -- With a stall timeout of 1 the check fails this pause, once the
      -- heads have left the speed.
      runTestM "with stalled-download-timeout 0 a pause past what the check would allow is waited out" $
        withCountingServer (Paced "HTTP/1.1 200 OK\r\nContent-Length: 1\r\nConnection: close\r\n\r\n" "k" 7500000) $ \base _ -> do
          (result, _) <- timed (downloadUrlWith (TransferTimeouts 15 0) (base <> "/paused") drained)
          pure (assertEqual "body" (Just (Right "k")) (either (Left . attemptFailureMessage) Right <$> result)),
      -- Connections open and close throughout, so a socket a timeout
      -- touched after its wait, or by a handle the system had since given
      -- to another socket, would break a transfer beside it.  Windows'
      -- waits are ended otherwise than these systems', which its own run
      -- of this test shows.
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
    ]
  where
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

-- | A loopback port whose backlog is full, so a connection to it is
-- neither taken nor refused: a listener that takes no connection, with
-- connections of its own made to it until one is not taken within a
-- moment, as many as the system queues.  Linux and macOS drop a
-- connection's first packet when the queue is full.
withFullBacklog :: (Text -> IO a) -> IO a
withFullBacklog action =
  bracket listener Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    case address of
      Socket.SockAddrInet port _ -> bracket (fill address []) (mapM_ Socket.close) (const (action ("http://127.0.0.1:" <> T.pack (show port))))
      _ -> fail "the listener is not IPv4"
  where
    listener = bracketOnError (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.bind sock (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen sock 1
      pure sock
    fill address queued = do
      sock <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
      taken <- timeout queuedMicros (try (Socket.connect sock address) :: IO (Either IOError ()))
      case taken of
        Just (Right ())
          | length queued < maxQueued -> fill address (sock : queued)
        _ -> pure (sock : queued)
    queuedMicros = 300000
    maxQueued = 64 :: Int

-- | Run an action under a limit far past any of the tests', what it gave
-- or nothing when it was still running, and the seconds it took.
timed :: IO a -> IO (Maybe a, Double)
timed action = do
  started <- getCurrentTime
  result <- timeout (60 * 1000000) action
  ended <- getCurrentTime
  pure (result, realToFrac (diffUTCTime ended started))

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

onWindows :: Bool
#if defined(mingw32_HOST_OS)
onWindows = True
#else
onWindows = False
#endif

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
  bracket listener Socket.close $ \sock -> do
    address <- Socket.getSocketName sock
    case address of
      Socket.SockAddrInet port _ -> serveListener EachOnItsOwnThread sock serve (action ("http://127.0.0.1:" <> T.pack (show port)))
      _ -> fail "the listener is not IPv4"
  where
    listener = bracketOnError (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
      Socket.bind sock (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen sock 64
      pure sock
    serve client = do
      header <- readHeaders client BS.empty
      case BS8.words (BS8.takeWhile (/= '\r') header) of
        _ : target : _ -> route target client
        _ -> pure ()

-- | Read what a client sends until it ends the connection.
drainSocket :: Socket.Socket -> IO ()
drainSocket client = do
  chunk <- try (SocketBS.recv client 4096) :: IO (Either IOError BS.ByteString)
  case chunk of
    Right bytes -> unless (BS.null bytes) (drainSocket client)
    Left _ -> pure ()
