{-# LANGUAGE LambdaCase #-}

-- | How long a builder may run, and how long it may write nothing:
-- upstream's @timeout@ and @max-silent-time@, each a number of seconds, 0
-- for no limit.
--
-- Upstream's worker starts both clocks as a builder starts, once its
-- sandbox is set up, and counts as output any bytes the builder writes to
-- its log, which start its silence over.  Each time it wakes it stops a
-- builder whose silence has lasted @max-silent-time@ seconds, and else one
-- that has run for @timeout@ seconds; a limit below 0, which the settings
-- take, has passed by the time the builder starts.  The builder is killed,
-- its process group or sandbox with it, and its build fails as timed out:
-- @timed out after N seconds@, N the limit it ran past, and the status a
-- command exits with has the timeout's bit ("Nix.Realise").
--
-- What the limits make of a builder at a moment is pure ('watchBuilder');
-- the copy of its log that keeps the clocks, and stops it, is
-- "Nix.Builder.Log"'s, which starts them as the builder's process starts,
-- or for a sandboxed build the sandbox helper's, so that the helper's
-- setup of the sandbox is counted.  Upstream's worker is one thread: it
-- takes the moment it woke to read a builder's output for the builder's
-- last output, hands what it read to the logger, which can be slow to take
-- it, and only then looks at the clocks again, so the time the logger
-- takes counts as silence, but a limit that passes meanwhile is acted on
-- only once the worker has polled again, and what the builder wrote
-- meanwhile is read first, as output.  The copy here holds a builder's
-- silence from when it reads output until it finds nothing more to read,
-- as that worker does ('Silence').
module Nix.Builder.Timeout
  ( -- * The limits
    BuildTimeouts (..),
    noTimeouts,

    -- * A builder past a limit
    TimedOut (..),
    timedOutMessage,
    BuilderExit (..),

    -- * Watching a builder
    Silence (..),
    releasedSilence,
    Watch (..),
    watchBuilder,
    nanosPerSecond,
  )
where

import Data.Int (Int64)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import System.Exit (ExitCode)

-- ---------------------------------------------------------------------------
-- The limits
-- ---------------------------------------------------------------------------

-- | The limits a builder runs under, in seconds, each 0 for none, as
-- upstream holds them in a @time_t@.
data BuildTimeouts = BuildTimeouts
  { -- | Upstream's @timeout@: how long the builder may run.
    btTimeout :: !Int64,
    -- | Upstream's @max-silent-time@: how long it may write nothing to its
    -- log.
    btMaxSilentTime :: !Int64
  }
  deriving (Eq, Show)

-- | No limit, upstream's default for both.
noTimeouts :: BuildTimeouts
noTimeouts = BuildTimeouts 0 0

-- ---------------------------------------------------------------------------
-- A builder past a limit
-- ---------------------------------------------------------------------------

-- | A builder stopped for running past a limit, with the limit's seconds,
-- which is all upstream's report of it says: not which limit it was.
newtype TimedOut = TimedOutAfter Int64
  deriving (Eq, Show)

-- | How upstream reports a builder a limit stopped.
timedOutMessage :: TimedOut -> Text
timedOutMessage (TimedOutAfter seconds) = "timed out after " <> T.pack (show seconds) <> " seconds"

-- | How a builder's process that started under its limits came to an end.
data BuilderExit
  = -- | It exited, as the code says.
    BuilderExited !ExitCode
  | -- | It ran past a limit and was killed.
    BuilderTimedOut !TimedOut
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Watching a builder
-- ---------------------------------------------------------------------------

-- | A builder's silence: the moment it last wrote to its log, or started,
-- in nanoseconds of the clock it is watched by, and whether its limit is
-- looked at.
data Silence
  = -- | Counted from this moment, and looked at.
    SilentSince !Word64
  | -- | Counted from this moment, the builder's last output, and not looked
    -- at: the copy of its log is handing on what it read then, or is to
    -- read what the builder wrote while it did.
    SilenceHeld !Word64
  deriving (Eq, Show)

-- | A builder's silence looked at once the copy of its log finds nothing
-- more to read, counted still from the builder's last output, so the time
-- the copy took to hand that on counts.
releasedSilence :: Silence -> Silence
releasedSilence = \case
  SilenceHeld since -> SilentSince since
  counting@(SilentSince _) -> counting

-- | What the limits make of a builder at a moment.
data Watch
  = -- | It has run past a limit, and is to be stopped.
    PastLimit !TimedOut
  | -- | It is within its limits until this moment, in nanoseconds of the
    -- clock it is watched by, when they are to be looked at again.
    WithinUntil !Integer
  | -- | No limit holds it.
    Unlimited
  deriving (Eq, Show)

-- | What the limits make of a builder, given when it started, its silence
-- and the moment, each in nanoseconds of a monotonic clock.  Its silence
-- is looked at before its run, as upstream looks at them, so of two limits
-- reached at once @max-silent-time@ is the one it ran past; a silence that
-- is held reaches no limit, and the run's limit holds all the while.  A
-- limit is reached at its last nanosecond, as upstream's is at the moment
-- its seconds have passed.  The arithmetic is unbounded, so a limit as
-- long as the type holds neither wraps nor passes early.
watchBuilder :: BuildTimeouts -> Word64 -> Silence -> Word64 -> Watch
watchBuilder limits started silence now =
  case [seconds | (seconds, at) <- deadlines, toInteger now >= at] of
    seconds : _ -> PastLimit (TimedOutAfter seconds)
    [] -> maybe Unlimited (WithinUntil . minimum) (nonEmpty (map snd deadlines))
  where
    silentFrom = case silence of
      SilentSince since -> [since]
      SilenceHeld _ -> []
    deadlines =
      [ (seconds, toInteger from + toInteger seconds * nanosPerSecond)
      | (seconds, froms) <- [(btMaxSilentTime limits, silentFrom), (btTimeout limits, [started])],
        seconds /= 0,
        from <- froms
      ]

-- | Nanoseconds in a second, the unit the clocks are read in.
nanosPerSecond :: Integer
nanosPerSecond = 1000000000
