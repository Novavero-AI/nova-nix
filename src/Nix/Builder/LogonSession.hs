-- | The logon sessions of the build slots.
--
-- A build slot's token is a batch logon of its account, and the system
-- keeps the logon's session for as long as anything holds the token or
-- runs in it.  A process of the slot's account that was started in the
-- build's session outside the build's job keeps it, and so does a
-- duplicate of the token that any process made, and what holds the session
-- holds the access the build had: its files, and the right to change them
-- after the build is registered.  The service therefore checks the
-- sessions of a slot before the build starts and once the build's helper
-- has ended, and with it the sweep that ended every process of the account:
--
-- * Once the account is logged on for the build, it is to have no other
--   session than that logon's: another is a process of an earlier build, or
--   of a service that has been restarted since, and the slot is set aside.
--   A slot that waits for the session of an earlier build is passed over
--   before its account is logged on ("Nix.Builder.SlotWait"), so the account
--   has none that it waits for here.
--
-- * After the build the account is logged on a second time, before the
--   build's token is closed, and that logon is asked about the build's own
--   session, which it must be told is the account's: the check of the other
--   sessions below is worth only as much as that answer, so a system that
--   gives none fails the build.
--
-- * The build's own session is then to end once the service closes its
--   handle to the token, and is asked about every 'sessionPollMicros' and
--   given up after 'logonSessionEndSeconds'.  A session still listed then
--   is held by something, and the processes of the account that the
--   service can open are swept to tell what.  A process the sweep finds, or
--   cannot end, or a listing that cannot be made, is a process the build
--   started outside its job: the build fails and the slot is set aside.
--   Where the sweep finds none, the build stands, with the session still
--   listed.
--
-- * With the build's own session gone, or waiting, the second logon is
--   asked for any session of the account besides the build's and its own: a
--   process the build started through a service, or a token it copied to a
--   process of another account, can hold a session of its own that the
--   sweep, which ends processes of the account, does not end.  The slot is
--   set aside for what it finds, and the second logon is closed and its
--   session waited for as well.
--
-- A session that outlives a build with no process of the account found is
-- held by something the service cannot name: a process it cannot open,
-- since a process of the account may rewrite its own access list to shut
-- the service out, which the sweep then does not see; a copy of the token
-- some process holds; or Windows itself, which keeps the session of a build
-- of thousands of processes for minutes after the last of them has ended.
-- The service does not tell these apart, and nothing that follows depends on
-- finding a process:
--
-- * The build stands, and what it wrote is registered from a copy that no
--   process of the account ever had a handle to: the service copies each
--   output, through the handles of its nodes and by no path, into a
--   directory the build accounts cannot reach, replaces the output with the
--   copy, and registers it ("Nix.Builder"), so a process that held an
--   output open writes into a tree that is no longer at the path, and one
--   that made a junction of a directory of the output leads the copy
--   nowhere.
--
-- * The slot takes no build while the session is listed: the service
--   records the session in the pool ("Nix.Builder.SlotWait"), where every
--   process that takes slots, and every later run of the service, finds it,
--   and the pool passes over the slot as it passes over one that is taken.
--   A session that is still listed 'lingeringSessionLimitSeconds' after its
--   build ended is held by something that does not let go: the slot is set
--   aside, and the processes of the account the service can open are ended.
--
-- A process that hides from the sweep is not ended by it.  It runs as the
-- slot's account with what a build that is running has, and no more, and the
-- slot stays out of use for as long as it keeps the session.
--
-- A build whose token was never given to another process has nothing to
-- check: only the service held it, so its release closes the token and
-- asks nothing.  A build that fails for what the checks found fails before
-- anything it wrote is registered, and a slot is set aside
-- ("Nix.Builder.Quarantine") with a reason that names the session where
-- another session of the account was found.  The checks after a build run
-- on every path the build can end by, so a build that threw or was stopped
-- sets its slot aside for what it left, and registers nothing.  A session
-- ends within moments of the last handle to its token closing and the last
-- process in it ending, and not at that instant, so each question is asked
-- every 'sessionPollMicros' and given up after 'logonSessionEndSeconds'
-- ('awaitAbsent').
--
-- What the checks found is decided by a pure function of the answers
-- ('decideEnding'), so that the rules run over the answers a test supplies.
--
-- The module is built on every platform so that the wait and the decision
-- are tested everywhere; only Windows has sessions to ask about.
module Nix.Builder.LogonSession
  ( LogonSession (..),
    sessionText,
    awaitAbsent,
    logonSessionEndSeconds,
    sessionPollMicros,
    sessionAttempts,
    processSweepSeconds,
    slotReleaseSeconds,
    slotLogonSeconds,
    lingeringSessionLimitSeconds,

    -- * What the checks after a build found
    Sessions (..),
    Findings (..),
    Ending (..),
    decideEnding,
    slotWaitsMessage,
  )
where

import Data.Bits (shiftR, (.&.))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
import Nix.Store.Access (Sid, sidText)
import Numeric (showHex)

-- | A logon session's identifier, the locally unique identifier the system
-- gives it, as one number: its high part above its low part.
newtype LogonSession = LogonSession Word64
  deriving (Eq, Ord, Show)

-- | How a session is named in a message, as the system's tools name one,
-- its high part and its low part in hexadecimal: @0x0:0x3e7@.
sessionText :: LogonSession -> Text
sessionText (LogonSession identifier) = "0x" <> hex (identifier `shiftR` partBits) <> ":0x" <> hex (identifier .&. partMask)
  where
    hex number = T.pack (showHex number "")

-- | The number of bits in each part of an identifier, and the mask of the
-- low one.
partBits :: Int
partBits = 32

partMask :: Word64
partMask = fromIntegral (maxBound :: Word32)

-- | Ask whether something is still there, given the question, which answers
-- what it found or nothing, and the pause between two askings: ask, and
-- where it is found, pause and ask again, 'sessionAttempts' askings in all.
-- The answer is what the last asking found, so 'Nothing' is that it is
-- gone, and 'Left' is why a question could not be answered, which ends the
-- wait.
awaitAbsent :: IO (Either Text (Maybe found)) -> IO () -> IO (Either Text (Maybe found))
awaitAbsent question pause = go sessionAttempts
  where
    go left = do
      answer <- question
      case answer of
        Right (Just _)
          | left > 1 -> pause *> go (left - 1)
        _ -> pure answer

-- | How long a session is waited for before it is taken to remain, in
-- seconds.  A session ended within 59 milliseconds of its last handle
-- closing where it was measured, so this leaves a wide margin for a
-- machine under load.
logonSessionEndSeconds :: Int
logonSessionEndSeconds = 5

-- | The pause between two askings, in microseconds.
sessionPollMicros :: Int
sessionPollMicros = 50000

-- | How many times a session is asked about in all.
sessionAttempts :: Int
sessionAttempts = logonSessionEndSeconds * microsPerSecond `div` sessionPollMicros
  where
    microsPerSecond = 1000000

-- | How long, in seconds, the service's sweep of a slot's processes may take
-- in all, to end those it finds and to come to a listing that finds none
-- still running.
processSweepSeconds :: Int
processSweepSeconds = 10

-- | The longest the release of a slot takes once its build is over, in
-- seconds, bar the second logon it makes, which the system times: three
-- sessions are waited for, the build's, then the second logon's other
-- sessions, then the second logon's own, each for up to
-- 'logonSessionEndSeconds', and the processes of the account are ended
-- once, for up to 'processSweepSeconds'.  A service that is stopped waits
-- for each build's release, which "Nix.Daemon.Service" counts in the time it
-- gives itself to stop.
slotReleaseSeconds :: Int
slotReleaseSeconds = sessionWaits * logonSessionEndSeconds + processSweepSeconds
  where
    sessionWaits = 3

-- | The time allowed, in seconds, for the one logon a slot's release makes
-- to ask about the account's other sessions: the system times a logon, and
-- one on a machine under load takes more than the moment it takes on an
-- idle one.
slotLogonSeconds :: Int
slotLogonSeconds = 5

-- | How long, in seconds, a session that outlived its build may stay listed
-- before its slot is set aside: thirty minutes.  Windows keeps the session of
-- a build of thousands of processes for up to about ten minutes after the
-- build, and this is three times that, so a session still listed past it is
-- held by something that does not let go.
lingeringSessionLimitSeconds :: Int
lingeringSessionLimitSeconds = lingerMargin * longestLingerSeconds
  where
    longestLingerSeconds = 10 * 60
    lingerMargin = 3

-- | The account's sessions the second logon was asked about, once the
-- build's own session was gone or was found held by no process of the
-- account.
data Sessions = Sessions
  { -- | The build's own session, if it is still listed.
    buildSession :: !(Maybe LogonSession),
    -- | A session of the account besides the build's and the second
    -- logon's, if the system lists one after the wait, or why it could not
    -- be asked.
    otherSession :: !(Either Text (Maybe LogonSession)),
    -- | The second logon's own session once its token was closed, if it is
    -- still listed after the wait, or why it could not be asked.
    secondSession :: !(Either Text (Maybe LogonSession))
  }
  deriving (Eq, Show)

-- | What the checks after a build found, which the later questions are part
-- of only where the earlier ones let them be asked.
data Findings
  = -- | The system could not be asked whether the build's own session is
    -- the account's or is still listed: why.
    BuildUnanswered !Text
  | -- | The build's own session was still listed after the wait and the
    -- sweep found a process of the account that it could open: the session
    -- and why.
    BuildHeld !LogonSession !Text
  | -- | The build's own session ended, or is listed with no process of the
    -- account that the service can open running, and the account's other
    -- sessions were asked about.
    BuildChecked !Sessions
  deriving (Eq, Show)

-- | What the checks after a build came to, one constructor for each way the
-- build and its slot are left.
data Ending
  = -- | Nothing of the build is left in the system: the build stands and the
    -- slot is free.
    NothingLeft
  | -- | The build's own session is still listed and no process of the
    -- account that the service can open runs: the build stands, its outputs
    -- are registered from a copy, and the slot waits for the session.
    BuildSessionRemains !LogonSession
  | -- | The system could not be asked, why: the build fails and the slot
    -- stays in the pool.
    Unanswered !Text
  | -- | A process of the account outlived the build and holds its session,
    -- or the processes could not be listed, why: the build fails and the
    -- slot is set aside.
    HeldByProcess !LogonSession !Text
  | -- | The account has a session besides the build's and the second
    -- logon's: the build fails and the slot is set aside.
    AnotherSession !LogonSession
  | -- | The second logon's own session is still listed after the wait: the
    -- build fails and the slot stays in the pool.
    SecondRemains !LogonSession
  deriving (Eq, Show)

-- | What the checks found, as the build and its slot are left.  A process
-- of the account that the service can open fails the build whatever else was
-- found, and a build whose own session is still listed stands only where
-- nothing but the session is there to find.
decideEnding :: Findings -> Ending
decideEnding findings = case findings of
  BuildUnanswered reason -> Unanswered reason
  BuildHeld session reason -> HeldByProcess session reason
  BuildChecked (Sessions build other second) -> case (other, second) of
    (Left reason, _) -> Unanswered reason
    (Right (Just session), _) -> AnotherSession session
    (_, Left reason) -> Unanswered reason
    (_, Right (Just session)) -> SecondRemains session
    (Right Nothing, Right Nothing) -> maybe NothingLeft BuildSessionRemains build

-- | What a build says in its log when its slot waits for a session, given
-- the account's SID and the session.
slotWaitsMessage :: Sid -> LogonSession -> Text
slotWaitsMessage account session =
  "the logon session " <> sessionText session <> " of the build account " <> sidText account <> " was still listed " <> T.pack (show logonSessionEndSeconds) <> " seconds after the build ended, and no process of the account that the service can open is running; the slot waits for Windows to end the session, and takes no build until it does, and the outputs are registered from a copy no process of the account has open"
