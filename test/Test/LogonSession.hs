-- | Tests of the wait for a build slot's logon session to end, of how a
-- session is named, and of what the checks after a build make of what they
-- found ("Nix.Builder.LogonSession").  The question the system answers is a
-- function the tests supply, so all of it runs on every system.
module Test.LogonSession (testLogonSession) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Builder.LogonSession
  ( Ending (..),
    Findings (..),
    LogonSession (..),
    Sessions (..),
    awaitAbsent,
    decideEnding,
    lingeringSessionLimitSeconds,
    logonSessionEndSeconds,
    processSweepSeconds,
    sessionAttempts,
    sessionPollMicros,
    sessionText,
    slotReleaseSeconds,
    slotWaitsMessage,
  )
import Nix.Store.Access (sidFromText)
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | What waiting for a thing that is found for the given number of askings
-- and gone after answers: the wait's answer, how many times it asked and
-- how many times it paused.
foundFor :: Int -> IO (Either T.Text (Maybe Int), Int, Int)
foundFor count = do
  asked <- newIORef (0 :: Int)
  paused <- newIORef (0 :: Int)
  let question = do
        modifyIORef' asked (+ 1)
        answered <- readIORef asked
        pure (Right (if answered <= count then Just answered else Nothing))
  result <- awaitAbsent question (modifyIORef' paused (+ 1))
  (,,) result <$> readIORef asked <*> readIORef paused

-- | An answer the system gives about a session: one that is listed, none,
-- or why it could not be asked.
answers :: QC.Gen (Either T.Text (Maybe LogonSession))
answers =
  QC.frequency
    [ (3, pure (Right Nothing)),
      (2, Right . Just . LogonSession <$> QC.arbitrary),
      (1, Left <$> QC.elements ["the system would not say", "access denied"])
    ]

-- | What the checks after a build can find, every constructor and every
-- answer, the build's own session among the sessions where it is listed.
findings :: QC.Gen Findings
findings =
  QC.oneof
    [ BuildUnanswered <$> QC.elements ["the system would not say", "no answer"],
      BuildHeld . LogonSession <$> QC.arbitrary <*> QC.elements ["a process ran", "it could not be ended"],
      BuildChecked <$> (Sessions . fmap LogonSession <$> QC.arbitrary <*> answers <*> answers)
    ]

-- | The tests.
testLogonSession :: IO [Bool]
testLogonSession = do
  putStrLn "builder/logon-session"
  sequence
    [ runTest "a session is named by its high and its low part in hexadecimal, as the system's tools name one" $
        assertEqual "the system's session" "0x0:0x3e7" (sessionText (LogonSession 0x3e7))
          `andThen` assertEqual "a high part" "0x1:0xabcdef01" (sessionText (LogonSession 0x1abcdef01))
          `andThen` assertEqual "the largest" "0xffffffff:0xffffffff" (sessionText (LogonSession maxBound)),
      runTestM "a session's name holds both of its parts, whatever its identifier" $
        property $
          QC.forAll (QC.arbitrary :: QC.Gen Word64) $ \identifier ->
            let named = sessionText (LogonSession identifier)
             in QC.counterexample (T.unpack named) (T.isPrefixOf "0x" named && T.count ":0x" named == 1),
      runTest "a session is asked about for five seconds at a pause of fifty milliseconds, a hundred askings" $
        assertEqual "seconds" 5 logonSessionEndSeconds
          `andThen` assertEqual "pause" 50000 sessionPollMicros
          `andThen` assertEqual "askings" 100 sessionAttempts,
      runTest "a slot's release takes at most twenty-five seconds: three sessions waited for at five seconds and ten for the sweep of the account's processes, which the service's stop wait is longer than" $
        assertEqual "sweep" 10 processSweepSeconds
          `andThen` assertEqual "release" 25 slotReleaseSeconds,
      runTest "a session that outlived its build is waited for thirty minutes, three times the ten for which Windows keeps one after a large build" $
        assertEqual "seconds" (30 * 60) lingeringSessionLimitSeconds,
      runTest "each way the checks after a build can end has its outcome: nothing left, the slot waiting for the build's own session, a system that cannot be asked, a process that holds the session, another session, and the second logon's session remaining" $
        let ours = LogonSession 0x3e8
            other = LogonSession 0x3e9
            second = LogonSession 0x3ea
            nothing = Right Nothing
            checked build others lingers = decideEnding (BuildChecked (Sessions build others lingers))
         in assertEqual "nothing left" NothingLeft (checked Nothing nothing nothing)
              `andThen` assertEqual "the build's session listed, and nothing else" (BuildSessionRemains ours) (checked (Just ours) nothing nothing)
              `andThen` assertEqual "the system could not say whether the build's session is the account's" (Unanswered "no answer") (decideEnding (BuildUnanswered "no answer"))
              `andThen` assertEqual "a process of the account holds the session" (HeldByProcess ours "a process ran") (decideEnding (BuildHeld ours "a process ran"))
              `andThen` assertEqual "another session of the account" (AnotherSession other) (checked (Just ours) (Right (Just other)) nothing)
              `andThen` assertEqual "another session where the build's own is gone" (AnotherSession other) (checked Nothing (Right (Just other)) nothing)
              `andThen` assertEqual "the second logon's own session remains" (SecondRemains second) (checked (Just ours) nothing (Right (Just second)))
              `andThen` assertEqual "the question about other sessions could not be answered" (Unanswered "access denied") (checked (Just ours) (Left "access denied") nothing)
              `andThen` assertEqual "the question about the second logon's session could not be answered" (Unanswered "access denied") (checked Nothing nothing (Left "access denied")),
      runTestM "a process of the account always fails the build, whichever session is listed and whatever else was found" $
        property $
          QC.forAll findings $ \found -> case found of
            BuildHeld session reason -> decideEnding found QC.=== HeldByProcess session reason
            _ -> QC.property True,
      runTestM "a slot waits only while the build's own session is listed and nothing else is found: the session it waits for is that one, and any other finding fails the build" $
        property $
          QC.forAll findings $ \found -> case decideEnding found of
            BuildSessionRemains session -> found QC.=== BuildChecked (Sessions (Just session) (Right Nothing) (Right Nothing))
            NothingLeft -> found QC.=== BuildChecked (Sessions Nothing (Right Nothing) (Right Nothing))
            _ -> QC.property True,
      runTestM "another session of the account sets the slot aside whatever the build's own session did, and a question that cannot be answered never leaves a build standing" $
        property $
          QC.forAll findings $ \found -> case found of
            BuildChecked (Sessions _ (Right (Just session)) _) -> decideEnding found QC.=== AnotherSession session
            BuildChecked (Sessions _ (Left reason) _) -> decideEnding found QC.=== Unanswered reason
            BuildUnanswered reason -> decideEnding found QC.=== Unanswered reason
            _ -> QC.property True,
      runTest "a build says in its log that its slot waits and that its outputs are registered from a copy, naming the session and the account" $
        case sidFromText "S-1-5-21-1-2-3-1001" of
          Just account -> assertEqual "the line" True (all (`T.isInfixOf` slotWaitsMessage account (LogonSession 0x1abcdef01)) ["0x1:0xabcdef01", "S-1-5-21-1-2-3-1001", "the slot waits for Windows to end the session", "registered from a copy"])
          Nothing -> Fail "the tests' SID does not read as a SID",
      runTestM "a thing that is gone at once is asked about once and not waited for" $ do
        outcome <- foundFor 0
        pure (assertEqual "answer, askings, pauses" (Right Nothing, 1, 0) outcome),
      runTestM "a thing found for some askings is waited out with a pause between askings if it goes within the askings, and is still found if it does not" $
        property $
          QC.forAll (QC.choose (0, 2 * sessionAttempts)) $ \count -> QC.ioProperty $ do
            (result, asked, paused) <- foundFor count
            let goes = count < sessionAttempts
            pure $
              QC.conjoin
                [ result QC.=== (if goes then Right Nothing else Right (Just sessionAttempts)),
                  asked QC.=== min (count + 1) sessionAttempts,
                  paused QC.=== asked - 1
                ],
      runTestM "a question that cannot be answered ends the wait with its reason, after the pauses before it" $ do
        asked <- newIORef (0 :: Int)
        paused <- newIORef (0 :: Int)
        let question = do
              modifyIORef' asked (+ 1)
              answered <- readIORef asked
              pure (if answered == 3 then Left "the system would not say" else Right (Just ()))
        result <- awaitAbsent question (modifyIORef' paused (+ 1))
        askings <- readIORef asked
        pauses <- readIORef paused
        pure (assertEqual "answer, askings, pauses" (Left "the system would not say", 3, 2) (result, askings, pauses))
    ]
