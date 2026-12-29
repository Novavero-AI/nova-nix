{-# LANGUAGE CPP #-}

-- | Tests of the daemon's host ("Nix.Daemon.Service"): how a service's work
-- ended and the exit code that reports, the length of what its event log
-- takes ("Nix.Utf16"), the host of a process the Service Control Manager
-- did not start, which is any process the suite runs, on Windows as
-- elsewhere, and what the daemon tells another system's service manager.
-- The service itself, started by the Service Control Manager, is checked by
-- CI's step that runs the daemon as one.
module Test.DaemonService
  ( testDaemonService,
    testDaemonServiceIO,
  )
where

import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Builder.LogonSession (slotLogonSeconds, slotReleaseSeconds)
import Nix.Builder.Sandbox.Spawn (helperEndSeconds)
import Nix.Daemon.Service (Ending (..), ServiceHost (..), endingOutcome, failureEvent, hostLogger, reportRunning, serviceExitCode, serviceName, stopWaitSeconds, withServiceHost)
import Nix.Logger (Level (..), Logger (..), plainLogger)
import Nix.Store.TreeWalk (heldNodeWaitSeconds)
import Nix.Utf16 (takeUtf16, utf16Length)
import System.Exit (ExitCode (..))
import qualified Test.QuickCheck as QC
#if defined(mingw32_HOST_OS)
import Control.Exception (AsyncException (ThreadKilled), IOException, toException, try)
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
#else
import Control.Exception (AsyncException (ThreadKilled), IOException, bracket, toException, try)
import Data.Traversable (for)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Datagram), bind, close, defaultProtocol, socket)
import Network.Socket.ByteString (recv)
import System.FilePath ((</>))
import System.Info (os)
import System.Timeout (timeout)
import Test.DaemonTree (onFolder)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, runTest, runTestM, withEnvVar)
#endif

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | A logger that writes nothing.
silent :: Logger
silent = plainLogger (\_ _ -> pure ()) (const (pure ()))

-- | The exit code a service that ended with an exception reports, what a
-- service's work came to, and the text an event holds.
testDaemonService :: IO [Bool]
testDaemonService = do
  putStrLn "daemon/service"
  sequence
    [ runTest "the event log is told a failure raised in its own words as those words alone, and nothing of an exit status" $
        assertEqual
          "events"
          [Just "the listener is closed", Nothing]
          (map failureEvent [toException (userError "the listener is closed"), toException (ExitFailure 1)]),
      runTest "a service that ended with an exit status reports it, and with any other exception reports 1" $
        assertEqual "success" 0 (codeOf ExitSuccess)
          `andThen` assertEqual "failure" 3 (codeOf (ExitFailure 3))
          `andThen` assertEqual "the largest code" maxCode (codeOf (ExitFailure (fromIntegral maxCode)))
          `andThen` assertEqual "a status no code holds" 1 (codeOf (ExitFailure (fromIntegral maxCode + 1)))
          `andThen` assertEqual "a negative status" 1 (codeOf (ExitFailure (-1)))
          `andThen` assertEqual "another exception" 1 (serviceExitCode (toException (userError "no"))),
      runTest "a service is given the time of each part of a stop in turn: the helper ending the build, the removal of the build directory, which gives up at a held node, and the release of the slot with its logon" $
        assertEqual "the sum" (fromIntegral helperEndSeconds + heldNodeWaitSeconds + slotReleaseSeconds + slotLogonSeconds) stopWaitSeconds
          `andThen` assertEqual "more than any part alone" True (all (< stopWaitSeconds) [fromIntegral helperEndSeconds, heldNodeWaitSeconds, slotReleaseSeconds, slotLogonSeconds]),
      runTestM "an exit status a code can hold is that code, and any other status is 1"
        $ property
        $ QC.conjoin
          [ QC.forAll (QC.choose (1, fromIntegral maxCode)) (\status -> codeOf (ExitFailure status) == fromIntegral status),
            QC.forAll (QC.oneof [QC.choose (minBound, 0), QC.choose (fromIntegral maxCode + 1, maxBound)]) (\status -> codeOf (ExitFailure status) == 1)
          ],
      runTest "a service ends as it should when the request to stop cancelled its work, and any other exception is its failure" $
        assertEqual "cancelled by the request" (Right Nothing) (summary (StopRequested (Left (toException ThreadKilled))))
          `andThen` assertEqual "a result the request did not cancel" (Right (Just 5)) (summary (StopRequested (Right 5)))
          `andThen` assertEqual "an exit status after the request" (Left 3) (summary (StopRequested (Left (toException (ExitFailure 3)))))
          `andThen` assertEqual "another exception after the request" (Left 1) (summary (StopRequested (Left (toException (userError "no")))))
          `andThen` assertEqual "a result with no request" (Right (Just 7)) (summary (WorkEnded (Right 7)))
          `andThen` assertEqual "a cancellation nothing asked for" (Left 1) (summary (WorkEnded (Left (toException ThreadKilled))))
          `andThen` assertEqual "an exit status with no request" (Left 2) (summary (WorkEnded (Left (toException (ExitFailure 2))))),
      runTest "a character past U+FFFF is two UTF-16 units, and a cut never splits one" $
        assertEqual "length" 4 (utf16Length astral)
          `andThen` assertEqual "up to a pair" (T.pack ['a', pair]) (takeUtf16 3 astral)
          `andThen` assertEqual "short of a pair" "a" (takeUtf16 2 astral)
          `andThen` assertEqual "none" "" (takeUtf16 0 astral)
          `andThen` assertEqual "less than none" "" (takeUtf16 (-1) astral),
      runTestM "a text cut to a number of UTF-16 units is the longest prefix that fits in them" $
        property $
          QC.forAll ((,) <$> QC.choose (0, 12) <*> QC.listOf (QC.elements ['a', '\xFFFF', pair])) $ \(limit, chars) ->
            let text = T.pack chars
                cut = takeUtf16 limit text
                next = T.take (T.length cut + 1) text
             in QC.conjoin
                  [ QC.counterexample "a prefix" (cut `T.isPrefixOf` text),
                    QC.counterexample "within the limit" (utf16Length cut <= limit),
                    QC.counterexample "the longest" (cut == text || utf16Length next > limit)
                  ]
    ]
  where
    codeOf :: ExitCode -> Word32
    codeOf = serviceExitCode . toException
    maxCode = maxBound :: Word32
    summary :: Ending Int -> Either Word32 (Maybe Int)
    summary = either (Left . serviceExitCode) Right . endingOutcome
    pair = '\x1F600'
    astral = T.pack ['a', pair, 'b']

-- | The host of a process no Service Control Manager started.
testDaemonServiceIO :: IO [Bool]
testDaemonServiceIO = do
  putStrLn "daemon/service-io"
  sequence $
    [ runTestM "a process the Service Control Manager did not start runs the action in a console, and returns its result" $ do
        seen <- newIORef Nothing
        result <- withServiceHost serviceName $ \host -> writeIORef seen (Just host) >> reportRunning silent host >> pure (42 :: Int)
        host <- readIORef seen
        pure (assertEqual "result and host" (Just 42, Just InConsole) (result, host)),
      runTestM "a host can be asked for again, and the action's failure is the caller's" $ do
        again <- withServiceHost serviceName (const (pure ()))
        failed <- try (withServiceHost serviceName (const (ioError (userError "the action failed"))))
        pure $
          assertEqual "again" (Just ()) again
            `andThen` case failed of
              Left err -> assertEqual "the failure" "user error (the action failed)" (show (err :: IOException))
              Right result -> Fail ("it returned " <> T.pack (show (result :: Maybe ()))),
      runTestM "a console's host reports through the logger it is given" $ do
        written <- newIORef []
        let given = plainLogger (\level bytes -> modifyIORef' written ((level, bytes) :)) (const (pure ()))
        logAt (hostLogger InConsole given) LevelWarn "a message"
        logged <- readIORef written
        pure (assertEqual "logged" [(LevelWarn, "a message")] logged)
    ]
#if !defined(mingw32_HOST_OS)
      <> [ runTestM "the service manager that names a socket for it is told that the daemon is ready" $ onFolder $ \base -> do
             let file = base </> "notify"
                 -- Only Linux has addresses that no file has.
                 names = (file, file) : [('@' : file, '\0' : file) | os == "linux"]
             told <- for names $ \(name, address) ->
               bracket (socket AF_UNIX Datagram defaultProtocol) close $ \sock -> do
                 bind sock (SockAddrUnix address)
                 withEnvVar "NOTIFY_SOCKET" name (reportRunning silent InConsole)
                 (,) name <$> timeout answerMicros (recv sock 64)
             pure (allFailures [assertEqual (T.pack name) (Just "READY=1") said | (name, said) <- told]),
           runTestM "a socket that takes no message is a warning, and what names no socket is passed over" $ onFolder $ \base -> do
             warned <- for [base </> "missing", "", "vsock:2:1"] $ \name -> do
               written <- newIORef []
               let recording = plainLogger (\level _ -> modifyIORef' written (level :)) (const (pure ()))
               withEnvVar "NOTIFY_SOCKET" name (reportRunning recording InConsole)
               readIORef written
             pure (assertEqual "warnings" [[LevelWarn], [], []] warned)
         ]
  where
    -- The message is sent before the wait for it starts.
    answerMicros = 5 * 1000 * 1000
#endif
