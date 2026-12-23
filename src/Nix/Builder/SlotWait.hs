-- | The build slots that wait for a logon session to end.
--
-- A build whose own logon session is still listed after the build ended,
-- with no process of the account that the service can open running
-- ("Nix.Builder.LogonSession"), stands, and its slot waits for the session:
-- the service writes the file @SID.waiting@ in the user pool
-- ("Nix.Builder.BuildUser"), beside the lock files and the files that set a
-- slot aside, holding the session's identifier, the time the wait was
-- recorded, within seconds of the build's end, and when the machine had
-- started by then.
-- The pool is the state every process that builds as these accounts shares
-- and a restart of the service keeps, which is why the record is a file in
-- it and not memory of the process that made it.  The slot's lock is held
-- while the record is written and while it is read to be settled, so no two
-- builds change one slot's record at once, and each change is a file made
-- new or removed.
--
-- Taking a slot settles its wait first, once its lock is held
-- ('settleWait'), by asking whether the system still lists the session:
--
-- * Listed, and not yet 'lingeringSessionLimitSeconds' after the build
--   ended: the slot is passed over, as one that is taken is, and is not set
--   aside.
--
-- * No longer listed: the record is removed and the slot is free, to be
--   checked before the build as any slot is.  So is a record of a machine
--   that has restarted since ('bootDriftSeconds'): an identifier is unique
--   only until the machine restarts, so one that is listed now is another
--   session's, and the recorded session is over.
--
-- * Listed past the limit: the slot is set aside
--   ("Nix.Builder.Quarantine"), with a reason that names the session, the
--   processes of the account that the service can open are ended, and the
--   record is removed.
--
-- A record the service cannot read is one it cannot rely on, which fails the
-- choice with the reason, and one that is not a record is none.  The time
-- is the system's clock, since it must mean the same after a restart, and
-- when the machine started is that clock less the machine's uptime.  The
-- wait is measured in uptime, one time less the other, so a clock that is
-- set does not change its length.  A clock set forward moves the start,
-- which can read as a restart and end a wait early, and a slot whose wait
-- ended early is set aside by the next build's look at its account's
-- sessions where the session is still there.  The system tells
-- the service nothing of a session that another account's logon holds, not
-- even when it began, so nothing but the identifier says it is the same
-- session later.
--
-- The module is built on every platform so that the records and the rules
-- are tested everywhere; only Windows has sessions to ask about.
module Nix.Builder.SlotWait
  ( SlotWait (..),
    waitSuffix,
    waitFileName,
    renderWait,
    parseWait,
    recordWait,
    readWait,
    clearWait,
    WaitVerdict (..),
    Moment (..),
    bootDriftSeconds,
    judgeWait,
    Standing (..),
    settleWait,
    waitedTooLongMessage,
    waitNotRecordedMessage,
  )
where

import Control.Exception (toException, try)
import Control.Monad.Except (ExceptT (..), runExceptT)
import Control.Monad.Trans (lift)
import Data.Bits (toIntegralSized)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Builder.LogonSession (LogonSession (..), lingeringSessionLimitSeconds, sessionText)
import Nix.Http (exceptionMessage)
import Nix.Store.Access (Sid, sidText)
import Nix.Store.Tree (removeTree, writeNewFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError)

-- | A slot that waits for a session.
data SlotWait = SlotWait
  { -- | The session the slot waits for.
    waitSession :: !LogonSession,
    -- | When the wait was recorded, within seconds of the build's end, in
    -- whole seconds since 1970 by the system's clock.
    waitSince :: !Int64,
    -- | When the machine had started by then, by the same clock.
    waitBoot :: !Int64
  }
  deriving (Eq, Show)

-- | What ends the name of a file that records a slot's wait.
waitSuffix :: String
waitSuffix = ".waiting"

-- | The name of the file in the pool that records a slot's wait, given its
-- account's SID: the name of the slot's lock file and 'waitSuffix'.
waitFileName :: Sid -> FilePath
waitFileName sid = T.unpack (sidText sid) <> waitSuffix

-- | The bytes of a record: the session's identifier, the time the wait was
-- recorded and when the machine had started, in decimal, apart by spaces and
-- ended by a line end.
renderWait :: SlotWait -> ByteString
renderWait (SlotWait (LogonSession session) since boot) = BS8.pack (show session <> " " <> show since <> " " <> show boot <> "\n")

-- | The record the bytes hold, or nothing for bytes that are not one, which
-- a write that was cut short leaves.
parseWait :: ByteString -> Maybe SlotWait
parseWait bytes = case BS8.words bytes of
  [session, since, boot] -> SlotWait . LogonSession <$> whole session <*> whole since <*> whole boot
  _ -> Nothing
  where
    whole field = case BS8.readInteger field of
      Just (number, rest) | BS.null rest -> toIntegralSized number
      _ -> Nothing

-- | Record that a slot waits, given the pool's directory, the account's SID
-- and the wait: the file is made new, after any file already there is
-- removed, since a slot is taken only once its earlier wait has been settled.
-- 'Left' is why it could not be written.
recordWait :: FilePath -> Sid -> SlotWait -> IO (Either Text ())
recordWait pool sid wait = do
  written <- try (removeTree file *> writeNewFile file (renderWait wait))
  pure $ case written of
    Right () -> Right ()
    Left problem -> Left ("recording that the build account " <> sidText sid <> " waits for its logon session: " <> ioFailure problem)
  where
    file = pool </> waitFileName sid

-- | The wait a slot's file records, nothing where there is no file or what
-- it holds is no record.  'Left' is why a file there could not be read.
readWait :: FilePath -> Sid -> IO (Either Text (Maybe SlotWait))
readWait pool sid = do
  contents <- try (BS.readFile (pool </> waitFileName sid))
  pure $ case contents of
    Right bytes -> Right (parseWait bytes)
    Left problem
      | isDoesNotExistError problem -> Right Nothing
      | otherwise -> Left ("reading the record that the build account " <> sidText sid <> " waits for its logon session: " <> ioFailure problem)

-- | Remove a slot's record, nothing if there is none.  'Left' is why it
-- could not be removed.
clearWait :: FilePath -> Sid -> IO (Either Text ())
clearWait pool sid = do
  removed <- try (removeTree (pool </> waitFileName sid))
  pure $ case removed of
    Right () -> Right ()
    Left problem -> Left ("removing the record that the build account " <> sidText sid <> " waits for its logon session: " <> ioFailure problem)

-- | What a slot's wait has come to.
data WaitVerdict
  = -- | The session is no longer listed: the slot is free.
    WaitOver
  | -- | The session is listed and the limit is not reached: the slot waits.
    WaitContinues
  | -- | The session is still listed at the limit: the slot is set aside.
    WaitedTooLong
  deriving (Eq, Show)

-- | A time, and when the machine had started by then, both in whole seconds
-- since 1970 by the system's clock.
data Moment = Moment
  { -- | The time.
    momentNow :: !Int64,
    -- | When the machine started: the time less how long it had run.
    momentBoot :: !Int64
  }
  deriving (Eq, Show)

-- | How much later the machine may be found to have started than a record
-- says, in seconds, before it is a machine that has restarted.  When the
-- machine started is the clock less its uptime, which moves by the seconds a
-- reading is rounded to and by a clock that is corrected; a restart moves it
-- by the time the machine took to stop and start and for its service to run
-- a build, which is longer.  A clock set forward by more than this ends a
-- wait early, which sets the slot aside at the next build if the session is
-- still there.
bootDriftSeconds :: Int64
bootDriftSeconds = 30

-- | What a slot's wait has come to, given the moment now, the record and the
-- session if the system lists it.  A slot waits only while the system lists
-- the session it recorded, which it does not where the machine has started
-- since the record was made, since the identifier then is another session's;
-- and the limit is reached once the machine has run for
-- 'lingeringSessionLimitSeconds' after the build ended, whatever the clock
-- was set to meanwhile.  The differences are taken as 'Integer', since a
-- record that is corrupt may hold any time.
judgeWait :: Moment -> SlotWait -> Maybe LogonSession -> WaitVerdict
judgeWait (Moment now boot) (SlotWait _ since recordedBoot) listed = case listed of
  Nothing -> WaitOver
  Just _
    | toInteger boot - toInteger recordedBoot > toInteger bootDriftSeconds -> WaitOver
    | uptime now boot - uptime since recordedBoot >= toInteger lingeringSessionLimitSeconds -> WaitedTooLong
    | otherwise -> WaitContinues
  where
    uptime time started = toInteger time - toInteger started

-- | What taking a slot finds of its wait.
data Standing
  = -- | The slot waits for nothing: it had no record, or the session it
    -- waited for is gone and the record is removed.
    NotWaiting
  | -- | The slot waits for this session, which the system still lists.
    WaitingFor !LogonSession
  | -- | The session was still listed at the limit, and the slot is set
    -- aside and its record removed.
    SetAsideFor !LogonSession
  deriving (Eq, Show)

-- | Settle the wait of the slot of the account with the SID given, whose
-- lock is held, in the pool's directory given: read its record, ask whether
-- the session is still listed, given the question and the clock, and act as
-- 'judgeWait' says.  A wait that has outlasted its limit
-- sets the slot aside by the action given, which is given the reason and
-- ends the account's processes as setting a slot aside does
-- ('Nix.Builder.BuildUser.quarantineSlot'), and then the record is removed.
-- 'Left' is why the record could not be read or removed, the slot could not
-- be set aside, or the system could not be asked, which fails the choice of
-- a slot.
settleWait :: FilePath -> Sid -> (LogonSession -> IO (Either Text (Maybe LogonSession))) -> (Text -> IO (Either Text ())) -> IO Moment -> IO (Either Text Standing)
settleWait pool sid isListed setAside clock = runExceptT $ do
  recorded <- ExceptT (readWait pool sid)
  case recorded of
    Nothing -> pure NotWaiting
    Just wait -> do
      listed <- ExceptT (isListed (waitSession wait))
      moment <- lift clock
      case judgeWait moment wait listed of
        WaitOver -> NotWaiting <$ ExceptT (clearWait pool sid)
        WaitContinues -> pure (WaitingFor (waitSession wait))
        WaitedTooLong -> do
          ExceptT (setAside (waitedTooLongMessage sid (waitSession wait)))
          ExceptT (clearWait pool sid)
          pure (SetAsideFor (waitSession wait))

-- | What a slot is set aside for when its session is still listed at the
-- limit, given the account's SID and the session.
waitedTooLongMessage :: Sid -> LogonSession -> Text
waitedTooLongMessage account session =
  "the logon session " <> sessionText session <> " of the build account " <> sidText account <> " was still listed " <> T.pack (show (lingeringSessionLimitSeconds `div` secondsPerMinute)) <> " minutes after its build ended, so something holds it and does not let go"
  where
    secondsPerMinute = 60

-- | What a build fails with when its slot cannot be made to wait for its
-- session, given the account's SID, the session and why.  The slot stays in
-- the pool, and the next build to take it finds the session among the
-- account's other sessions.
waitNotRecordedMessage :: Sid -> LogonSession -> Text -> Text
waitNotRecordedMessage account session reason =
  "the logon session " <> sessionText session <> " of the build account " <> sidText account <> " was still listed after the build ended, and the slot could not be made to wait for it, so the build is not trusted: " <> reason

-- | A failed call as the message it is.
ioFailure :: IOError -> Text
ioFailure = T.strip . exceptionMessage . toException
