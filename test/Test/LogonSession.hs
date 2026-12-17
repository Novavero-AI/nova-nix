-- | Tests of the wait for a build slot's logon session to end and of how a
-- session is named ("Nix.Builder.LogonSession").  The question the system
-- answers is a function the tests supply, so all of it runs on every
-- system.
module Test.LogonSession (testLogonSession) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Data.Word (Word64)
import Nix.Builder.LogonSession
  ( LogonSession (..),
    awaitAbsent,
    logonSessionEndSeconds,
    processSweepSeconds,
    sessionAttempts,
    sessionPollMicros,
    sessionText,
    slotReleaseSeconds,
  )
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
