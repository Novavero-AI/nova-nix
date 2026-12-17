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
--
-- * After the build the account is logged on a second time, before the
--   build's token is closed, and that logon is asked about the build's own
--   session, which it must be told is the account's: the check of the other
--   sessions below is worth only as much as that answer, so a system that
--   gives none fails the build.
--
-- * The build's own session is then to end once the service closes its
--   handle to the token.  One that does not is held by something, but it
--   may also be slow to end, so the build fails and the slot is not set
--   aside: the processes of the account the service can end are ended, and
--   the next build's check of the sessions of the slot, which lists the
--   session as another's, sets the slot aside if it is still there.
--
-- * With the build's session gone the second logon is asked for any session
--   of the account but its own: a process the build started through a
--   service, or a token it copied to a process of another account, can hold
--   a session of its own that the sweep, which ends processes of the
--   account, does not end.  The slot is set aside for what it finds, and
--   the second logon is closed and its session waited for as well.
--
-- A build whose token was never given to another process has nothing to
-- check: only the service held it, so its release closes the token and
-- asks nothing.  A session that remains fails the build, before anything
-- the build wrote is registered, and the slot is set aside
-- ("Nix.Builder.Quarantine") with a reason that names the session where
-- another session of the account was found.  The checks after a build run on
-- every path the build can end by, so a build that threw or was stopped
-- sets its slot aside for what it left, and registers nothing.  A session
-- ends within moments of the last handle to its token closing and the last
-- process in it ending, and not at that instant, so each question is asked
-- every 'sessionPollMicros' and given up after 'logonSessionEndSeconds'
-- ('awaitAbsent').
--
-- The module is built on every platform so that the wait is tested
-- everywhere; only Windows has sessions to ask about.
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
  )
where

import Data.Bits (shiftR, (.&.))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word64)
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
