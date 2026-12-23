-- | Tests of the records of the slots that wait for a logon session and of
-- how taking a slot settles one ("Nix.Builder.SlotWait").  The question the
-- system answers and the clock are functions the tests supply, and the pool
-- is a directory made for each test, so all of it runs on every system.
module Test.SlotWait (testSlotWait) where

import Control.Exception (bracket, finally)
import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder.LogonSession (LogonSession (..), lingeringSessionLimitSeconds)
import Nix.Builder.Quarantine (quarantineFileName, setSlotAside, slotSetAside)
import Nix.Builder.SlotWait
  ( Moment (..),
    SlotWait (..),
    Standing (..),
    WaitVerdict (..),
    bootDriftSeconds,
    clearWait,
    judgeWait,
    parseWait,
    readWait,
    recordWait,
    renderWait,
    settleWait,
    waitFileName,
    waitSuffix,
    waitedTooLongMessage,
  )
import Nix.Store.Access (Sid, sidFromText, sidText)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | The account whose slot the tests settle.
account :: Maybe Sid
account = sidFromText "S-1-5-21-1-2-3-1001"

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property = propertyOver (QC.maxSuccess QC.stdArgs)

-- | Run a property over the given number of generated cases.
propertyOver :: (QC.Testable prop) => Int -> prop -> IO TestResult
propertyOver cases prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = cases} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The cases of a property that makes and removes files for each: fewer than
-- a pure property's, since each costs file system calls.
fileCases :: Int
fileCases = 40

-- | Run an action with a pool's directory made new for it, removed after.
withPool :: (FilePath -> IO a) -> IO a
withPool use = do
  temporary <- Dir.getTemporaryDirectory
  let pool = temporary </> "nova-nix-test-slot-wait-pool"
  Dir.removePathForcibly pool
  bracket (pool <$ Dir.createDirectoryIfMissing True pool) Dir.removePathForcibly use

-- | What settling a wait found, with the questions the system was asked and
-- the reasons the slot was set aside for, in a pool that holds the record
-- given, if any, the session where the system lists it (or why it cannot be
-- said) and the clock at the moment given.  Setting the slot aside writes
-- its file, as the service's does.
settled :: FilePath -> Sid -> Maybe SlotWait -> Either Text (Maybe LogonSession) -> Moment -> IO (Either Text Standing, [LogonSession], [Text])
settled pool sid record listed moment = do
  mapM_ (BS.writeFile (pool </> waitFileName sid) . renderWait) record
  asked <- newIORef []
  reasons <- newIORef []
  let question session = listed <$ modifyIORef' asked (session :)
      setAside reason = modifyIORef' reasons (reason :) *> setSlotAside pool sid reason
  standing <- settleWait pool sid question setAside (pure moment)
  questions <- readIORef asked
  causes <- readIORef reasons
  pure (standing, reverse questions, reverse causes)

-- | The session the tests wait for.
waitedSession :: LogonSession
waitedSession = LogonSession 0x1abcdef01

-- | When the machine that the tests record waits on had started.
bootedAt :: Int64
bootedAt = 500

-- | A wait for the session, recorded at the time given on that machine.
waitingSince :: Int64 -> SlotWait
waitingSince since = SlotWait waitedSession since bootedAt

-- | The moment at the time given, on the machine that the waits were
-- recorded on, which has not restarted.
runningSince :: Int64 -> Moment
runningSince now = Moment now bootedAt

-- | The tests.
testSlotWait :: IO [Bool]
testSlotWait = do
  putStrLn "builder/slot-wait"
  sequence
    [ runTest "a slot's record is its SID and a suffix, apart from its lock's file and from the file that sets it aside" $
        case account of
          Just sid ->
            assertEqual "named" "S-1-5-21-1-2-3-1001.waiting" (waitFileName sid)
              `andThen` assertEqual "the suffix" ".waiting" waitSuffix
              `andThen` assertEqual "apart from the lock's" True (waitFileName sid /= T.unpack (sidText sid))
              `andThen` assertEqual "apart from the one that sets the slot aside" True (waitFileName sid /= quarantineFileName sid)
          Nothing -> Fail "the tests' SID does not read as a SID",
      runTestM "a record reads back as it was written, whatever the session and the time" $
        property $
          QC.forAll ((,,) <$> QC.arbitrary <*> QC.arbitrary <*> QC.arbitrary) $ \(session, since, boot) ->
            let wait = SlotWait (LogonSession session) since boot
             in parseWait (renderWait wait) QC.=== Just wait,
      runTest "bytes that are not a record read as none: nothing, a cut write, one number or two, four, a number that is not one, a trailing word, a session below zero or past 64 bits, a time past 63 bits" $
        assertEqual "empty" Nothing (parseWait "")
          `andThen` assertEqual "a cut write" Nothing (parseWait "12")
          `andThen` assertEqual "one number and a space" Nothing (parseWait "12 ")
          `andThen` assertEqual "two numbers" Nothing (parseWait "1 2")
          `andThen` assertEqual "four numbers" Nothing (parseWait "1 2 3 4")
          `andThen` assertEqual "not a number" Nothing (parseWait "a 2 3")
          `andThen` assertEqual "a trailing word" Nothing (parseWait "1 2 3x")
          `andThen` assertEqual "a session below zero" Nothing (parseWait "-1 2 3")
          `andThen` assertEqual "a session past 64 bits" Nothing (parseWait "18446744073709551616 2 3")
          `andThen` assertEqual "a time past 63 bits" Nothing (parseWait "1 9223372036854775808 3")
          `andThen` assertEqual "a start past 63 bits" Nothing (parseWait "1 2 9223372036854775808")
          `andThen` assertEqual "a record" (Just (SlotWait (LogonSession 1) 2 3)) (parseWait "1 2 3\n"),
      runTestM "a slot waits only while the system lists the session it recorded, and the wait ends at the limit and stays ended as time goes on, whatever the session and the times" $
        property $
          QC.forAll ((,,) <$> QC.arbitrary <*> QC.choose (-100, 2 * fromIntegral lingeringSessionLimitSeconds) <*> QC.choose (0, 1000)) $ \(session, elapsed, later) ->
            let since = 1000000
                wait = SlotWait (LogonSession session) since bootedAt
                listed = Just (LogonSession session)
                at moment = judgeWait (runningSince (since + moment)) wait listed
                limit = fromIntegral lingeringSessionLimitSeconds
             in QC.conjoin
                  [ QC.counterexample "gone is over, at any time" (judgeWait (runningSince (since + elapsed)) wait Nothing QC.=== WaitOver),
                    QC.counterexample "listed is decided by the limit alone" (at elapsed QC.=== (if elapsed >= limit then WaitedTooLong else WaitContinues)),
                    QC.counterexample "too long stays too long" (at elapsed /= WaitedTooLong || at (elapsed + later) == WaitedTooLong)
                  ],
      runTestM "a record of a machine that has started since is over, whatever the session and the times, since the identifier is another session's: one whose start a clock that was set moved back, or on by the drift at most, waits for the limit in uptime" $
        property $
          QC.forAll ((,,) <$> QC.arbitrary <*> QC.choose (1, 100000) <*> QC.choose (-100, 2 * fromIntegral lingeringSessionLimitSeconds)) $ \(session, extra, elapsed) ->
            let since = 1000000
                wait = SlotWait (LogonSession session) since bootedAt
                listed = Just (LogonSession session)
                judgedMoved seconds = judgeWait (Moment (since + seconds + elapsed) (bootedAt + seconds)) wait listed
                limit = fromIntegral lingeringSessionLimitSeconds
                byTheLimit = if elapsed >= limit then WaitedTooLong else WaitContinues
             in QC.conjoin
                  [ QC.counterexample "started later than the drift after" (judgedMoved (bootDriftSeconds + extra) QC.=== WaitOver),
                    QC.counterexample "started the drift after" (judgedMoved bootDriftSeconds QC.=== byTheLimit),
                    QC.counterexample "started as the record says" (judgedMoved 0 QC.=== byTheLimit),
                    QC.counterexample "started before" (judgedMoved (negate extra) QC.=== byTheLimit)
                  ],
      runTest "the limit is reached at thirty minutes of uptime to the second, a clock set back by an hour included, and a record that holds any time does not wrap it" $
        let wait = waitingSince 5000
            listed = Just waitedSession
            limit = fromIntegral lingeringSessionLimitSeconds
            hour = 3600
            setBack now = Moment (now - hour) (bootedAt - hour)
         in assertEqual "a second before" WaitContinues (judgeWait (runningSince (5000 + limit - 1)) wait listed)
              `andThen` assertEqual "at the limit" WaitedTooLong (judgeWait (runningSince (5000 + limit)) wait listed)
              `andThen` assertEqual "a second before, the clock set back" WaitContinues (judgeWait (setBack (5000 + limit - 1)) wait listed)
              `andThen` assertEqual "at the limit, the clock set back" WaitedTooLong (judgeWait (setBack (5000 + limit)) wait listed)
              `andThen` assertEqual "a record from the farthest past, a clock at the farthest future" WaitedTooLong (judgeWait (runningSince maxBound) (waitingSince minBound) listed)
              `andThen` assertEqual "a record from the farthest future, a clock at the farthest past" WaitContinues (judgeWait (runningSince minBound) (waitingSince maxBound) listed),
      runTestM "a slot with no record waits for nothing, and the system is not asked" $
        case account of
          Just sid -> withPool $ \pool -> do
            (standing, asked, reasons) <- settled pool sid Nothing (Right Nothing) (runningSince 0)
            aside <- slotSetAside pool sid
            pure (assertEqual "standing, asked, set aside for" (Right NotWaiting, [], []) (standing, asked, reasons) `andThen` assertEqual "not set aside" False aside)
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a slot whose session the system lists within the limit waits: the system is asked about that session, the slot is not set aside and the record stays" $
        case account of
          Just sid -> withPool $ \pool -> do
            let wait = waitingSince 1000
            (standing, asked, reasons) <- settled pool sid (Just wait) (Right (Just waitedSession)) (runningSince 1060)
            aside <- slotSetAside pool sid
            kept <- readWait pool sid
            pure $
              assertEqual "standing, asked, set aside for" (Right (WaitingFor (waitSession wait)), [waitSession wait], []) (standing, asked, reasons)
                `andThen` assertEqual "not set aside" False aside
                `andThen` assertEqual "the record stays" (Right (Just wait)) kept
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a slot whose session the system no longer lists is free, and its record is removed" $
        case account of
          Just sid -> withPool $ \pool -> do
            (standing, _, reasons) <- settled pool sid (Just (waitingSince 1000)) (Right Nothing) (runningSince 1060)
            aside <- slotSetAside pool sid
            gone <- not <$> Dir.doesFileExist (pool </> waitFileName sid)
            pure (assertEqual "standing" (Right NotWaiting) standing `andThen` assertEqual "not set aside" (False, []) (aside, reasons) `andThen` assertEqual "record removed" True gone)
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a slot whose record is of a machine that has started since is free where the system lists the identifier, whether or not the limit has passed, and its record is removed" $
        case account of
          Just sid -> withPool $ \pool -> do
            let wait = waitingSince 1000
                now = 1000 + fromIntegral lingeringSessionLimitSeconds
            (standing, _, reasons) <- settled pool sid (Just wait) (Right (Just waitedSession)) (Moment now (bootedAt + bootDriftSeconds + 1))
            aside <- slotSetAside pool sid
            gone <- not <$> Dir.doesFileExist (pool </> waitFileName sid)
            pure (assertEqual "standing" (Right NotWaiting) standing `andThen` assertEqual "not set aside" (False, []) (aside, reasons) `andThen` assertEqual "record removed" True gone)
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a slot whose session the system still lists at the limit is set aside, by the action given, for a reason that names the session, and its record is removed" $
        case account of
          Just sid -> withPool $ \pool -> do
            let wait = waitingSince 1000
                now = 1000 + fromIntegral lingeringSessionLimitSeconds
            (standing, _, reasons) <- settled pool sid (Just wait) (Right (Just waitedSession)) (runningSince now)
            aside <- slotSetAside pool sid
            reason <- TE.decodeUtf8Lenient <$> BS.readFile (pool </> quarantineFileName sid)
            gone <- not <$> Dir.doesFileExist (pool </> waitFileName sid)
            pure $
              assertEqual "standing" (Right (SetAsideFor (waitSession wait))) standing
                `andThen` assertEqual "the action was given the reason, once" [waitedTooLongMessage sid (waitSession wait)] reasons
                `andThen` assertEqual "set aside" True aside
                `andThen` assertEqual "the reason" (waitedTooLongMessage sid (waitSession wait)) reason
                `andThen` assertEqual "it names the session and the limit" True (all (`T.isInfixOf` reason) ["0x1:0xabcdef01", "30 minutes"])
                `andThen` assertEqual "record removed" True gone
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a system that cannot say whether the session is listed fails the choice with its reason, and the record stays" $
        case account of
          Just sid -> withPool $ \pool -> do
            let wait = waitingSince 1000
            (standing, _, _) <- settled pool sid (Just wait) (Left "the system would not say") (runningSince 1060)
            aside <- slotSetAside pool sid
            kept <- readWait pool sid
            pure $
              assertEqual "standing" (Left "the system would not say") standing
                `andThen` assertEqual "not set aside" False aside
                `andThen` assertEqual "the record stays" (Right (Just wait)) kept
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a slot that cannot be set aside at the limit fails the choice with the reason, and the record stays" $
        case account of
          Just sid -> withPool $ \pool -> do
            let wait = waitingSince 1000
                now = 1000 + fromIntegral lingeringSessionLimitSeconds
            BS.writeFile (pool </> waitFileName sid) (renderWait wait)
            standing <- settleWait pool sid (const (pure (Right (Just waitedSession)))) (const (pure (Left "the file could not be written"))) (pure (runningSince now))
            kept <- readWait pool sid
            pure (assertEqual "standing" (Left "the file could not be written") standing `andThen` assertEqual "the record stays" (Right (Just wait)) kept)
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a file that is no record is none, so the slot waits for nothing, and recording a wait replaces it" $
        case account of
          Just sid -> withPool $ \pool -> do
            BS.writeFile (pool </> waitFileName sid) "1"
            standing <- settleWait pool sid (const (pure (Right Nothing))) (const (pure (Right ()))) (pure (runningSince 0))
            recorded <- recordWait pool sid (waitingSince 7)
            reread <- readWait pool sid
            pure $
              assertEqual "no wait" (Right NotWaiting) standing
                `andThen` assertEqual "recorded over it" (Right ()) recorded
                `andThen` assertEqual "read back" (Right (Just (waitingSince 7))) reread
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a record is replaced by the next, and removing one that is not there is no failure" $
        case account of
          Just sid -> withPool $ \pool -> do
            void (recordWait pool sid (waitingSince 1))
            second <- recordWait pool sid (waitingSince 2)
            read2 <- readWait pool sid
            cleared <- clearWait pool sid
            read3 <- readWait pool sid
            clearedAgain <- clearWait pool sid
            pure $
              assertEqual "the second" (Right ()) second
                `andThen` assertEqual "read" (Right (Just (waitingSince 2))) read2
                `andThen` assertEqual "cleared" (Right ()) cleared
                `andThen` assertEqual "none" (Right Nothing) read3
                `andThen` assertEqual "cleared again" (Right ()) clearedAgain
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      -- A directory its owner may not write to keeps what it holds, from
      -- any user but root, and on every system but Windows.
      runTestM "a record that cannot be removed is reported in the failure's own words" $
        case account of
          Just sid -> withPool $ \pool -> do
            void (recordWait pool sid (waitingSince 1))
            writable <- Dir.getPermissions pool
            cleared <- (Dir.setPermissions pool (Dir.setOwnerWritable False writable) *> clearWait pool sid) `finally` Dir.setPermissions pool writable
            pure $ case cleared of
              Right () -> Pass
              Left failure
                | "user error" `T.isInfixOf` failure -> Fail ("the failure holds GHC's wrapping: " <> failure)
                | T.pack (waitFileName sid) `T.isInfixOf` failure -> Pass
                | otherwise -> Fail ("the failure does not name the record: " <> failure)
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "a record that cannot be read fails the choice, as a directory in its place cannot" $
        case account of
          Just sid -> withPool $ \pool -> do
            Dir.createDirectory (pool </> waitFileName sid)
            found <- settleWait pool sid (const (pure (Right Nothing))) (const (pure (Right ()))) (pure (runningSince 0))
            pure (assertEqual "failed, saying what could not be read" True (either ("reading the record" `T.isInfixOf`) (const False) found))
          Nothing -> pure (Fail "the tests' SID does not read as a SID"),
      runTestM "what taking a slot finds follows the verdict for every session, time and answer: the record stays only while the slot waits, and a slot is set aside only at the limit" $
        case account of
          Just sid ->
            propertyOver fileCases $
              QC.forAll ((,,,) <$> QC.arbitrary <*> QC.choose (-50, 2 * fromIntegral lingeringSessionLimitSeconds) <*> QC.choose (negate (2 * bootDriftSeconds), 2 * bootDriftSeconds) <*> QC.arbitrary) $ \(session, elapsed, bootOffset, isListed) -> QC.ioProperty $
                withPool $ \pool -> do
                  let wait = SlotWait (LogonSession session) 10000 bootedAt
                      listed = if isListed then Just (LogonSession session) else Nothing
                      moment = Moment (10000 + elapsed) (bootedAt + bootOffset)
                  (standing, _, _) <- settled pool sid (Just wait) (Right listed) moment
                  aside <- slotSetAside pool sid
                  kept <- Dir.doesFileExist (pool </> waitFileName sid)
                  let expected = case judgeWait moment wait listed of
                        WaitOver -> (Right NotWaiting, False, False)
                        WaitContinues -> (Right (WaitingFor (LogonSession session)), False, True)
                        WaitedTooLong -> (Right (SetAsideFor (LogonSession session)), True, False)
                  pure ((standing, aside, kept) QC.=== expected)
          Nothing -> pure (Fail "the tests' SID does not read as a SID")
    ]
