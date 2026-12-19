{-# LANGUAGE LambdaCase #-}

-- | The two timeouts upstream's file transfer gives every download and
-- upload, as its curl applies them: the seconds a connection may take to
-- be made (@connect-timeout@), and the seconds a transfer may move less
-- than a byte a second (@stalled-download-timeout@).  A transfer that
-- runs out of either fails, and is not tried again.
--
-- The settings are kept as a source set them, in C's @unsigned long@, the
-- type upstream holds them in, and read here as curl reads the @long@
-- each is handed as ('connectLimitMicros', 'stallLimitSeconds').
--
-- The stall timeout is curl's low-speed check, a t'SpeedCheck': once a
-- second the bytes moved over the last five seconds are measured, and a
-- transfer whose speed stays under a byte a second for the stall timeout
-- fails.  Here the seconds are those a transfer spends waiting on its
-- connection, so a transfer whose consumer is slow is not failed for it,
-- as upstream, which buffers what its consumer has not taken and then
-- pauses the transfer, never fails one; and every byte the connection
-- moves counts, a request's and a response's head among them, where curl
-- counts only bodies, so an exchange that moves nothing past its heads
-- fails some seconds after upstream's would, once the heads have left
-- the five seconds the speed is taken over.
module Nix.Http.Timeout
  ( -- * Settings
    TransferTimeouts (..),
    defaultConnectTimeout,
    defaultStalledDownloadTimeout,
    defaultTransferTimeouts,
    connectLimitMicros,
    stallLimitSeconds,

    -- * Failures
    TransferTimeout (..),
    ConnectPhase (..),

    -- * The low-speed check
    SpeedCheck,
    newSpeedCheck,
    speedCheckAllowance,
    speedCheckWaited,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (Exception (..))
import Data.Bits (toIntegralSized)
import Data.Sequence (Seq, ViewL (..), ViewR (..), (|>))
import qualified Data.Sequence as Seq
import Data.Word (Word16)
import Foreign.C.Types (CLong, CULong)

-- ---------------------------------------------------------------------------
-- Settings
-- ---------------------------------------------------------------------------

-- | Upstream's @connect-timeout@ and @stalled-download-timeout@, in
-- seconds, as a source set them.
data TransferTimeouts = TransferTimeouts
  { -- | The seconds a connection may take to be made, its name's
    -- resolution, a proxy's exchange and TLS included.
    ttConnectTimeout :: !CULong,
    -- | The seconds a transfer may move less than a byte a second.
    ttStalledDownloadTimeout :: !CULong
  }
  deriving (Eq, Ord, Show)

-- | Upstream's default @connect-timeout@.
defaultConnectTimeout :: CULong
defaultConnectTimeout = 15

-- | Upstream's default @stalled-download-timeout@.
defaultStalledDownloadTimeout :: CULong
defaultStalledDownloadTimeout = 300

-- | Upstream's defaults for both.
defaultTransferTimeouts :: TransferTimeouts
defaultTransferTimeouts = TransferTimeouts defaultConnectTimeout defaultStalledDownloadTimeout

-- | The microseconds a connection may take to be made, as curl reads the
-- seconds it is handed: @0@, and a value that is no C @long@, which curl
-- refuses and so keeps its default, are curl's own 300 seconds.  A limit
-- longer than a wait can be timed to here is none, as curl's own is past
-- any wait.
connectLimitMicros :: TransferTimeouts -> Maybe Int
connectLimitMicros timeouts = toIntegralSized (seconds * microsPerSecond)
  where
    seconds = case toIntegralSized (ttConnectTimeout timeouts) :: Maybe CLong of
      Just given | given > 0 -> toInteger given
      _ -> builtinConnectSeconds

-- | curl's connection timeout when it is given none.
builtinConnectSeconds :: Integer
builtinConnectSeconds = 300

-- | The seconds a transfer may move less than a byte a second, as curl
-- reads them: none for @0@, and for a value that is no C @long@, which
-- curl refuses and so keeps its default of none; past the most curl
-- holds, that most.
stallLimitSeconds :: TransferTimeouts -> Maybe Word16
stallLimitSeconds timeouts = case toIntegralSized (ttStalledDownloadTimeout timeouts) :: Maybe CLong of
  Just given | given > 0 -> Just (fromInteger (min (toInteger given) (toInteger (maxBound :: Word16))))
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Failures
-- ---------------------------------------------------------------------------

-- | A transfer that ran out of time, which upstream reports as curl's
-- @CURLE_OPERATION_TIMEDOUT@ with these words for what ran out.
data TransferTimeout
  = -- | Its connection was not made within the connect timeout, which
    -- ran out so many milliseconds after the connection was begun.
    ConnectTimedOut !ConnectPhase !Integer
  | -- | It moved less than a byte a second for the stall timeout's
    -- seconds.
    TransferTooSlow !Word16
  deriving (Eq, Show)

instance Exception TransferTimeout where
  displayException = \case
    ConnectTimedOut phase elapsed -> phaseName phase <> " timed out after " <> show elapsed <> " milliseconds"
    TransferTooSlow seconds -> "Operation too slow. Less than 1 bytes/sec transferred the last " <> show seconds <> " seconds"
    where
      phaseName Resolving = "Resolving"
      phaseName Connecting = "Connection"

-- | How far a connection had come when its time ran out: whether its name
-- had resolved, as curl tells the two apart.
data ConnectPhase = Resolving | Connecting
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- The low-speed check
-- ---------------------------------------------------------------------------

-- | curl's low-speed check over one exchange of a connection, measured
-- at each whole second of waiting: the stall timeout's seconds, the
-- microseconds waited, the bytes moved, the next second it is measured
-- at, the bytes moved at each of the last measures, the oldest first,
-- and the second since which the speed has been under a byte a second.
data SpeedCheck = SpeedCheck
  { scLimit :: !Word16,
    scWaited :: !Integer,
    scMoved :: !Integer,
    scNext :: !Integer,
    scMeasures :: !(Seq Integer),
    scSlowSince :: !(Maybe Integer)
  }
  deriving (Eq, Show)

-- | The check at an exchange's start, which fails once the speed has
-- been under a byte a second for the seconds given.
newSpeedCheck :: Word16 -> SpeedCheck
newSpeedCheck limit = SpeedCheck limit 0 0 0 Seq.empty Nothing

-- | The check after a wait of so many microseconds that moved so many
-- bytes, which arrive as it ends: each whole second the wait went past is
-- measured with what had moved before it, and 'Nothing' is a measure that
-- failed.
speedCheckWaited :: Integer -> Int -> SpeedCheck -> Maybe SpeedCheck
speedCheckWaited elapsed bytes start = go start
  where
    ended = scWaited start + elapsed
    go check
      | scNext check * microsPerSecond < ended = let measured = measure check in if fails measured then Nothing else go measured
      | otherwise = Just check {scWaited = ended, scMoved = scMoved check + toInteger bytes}

-- | The microseconds a wait may last while nothing moves before the check
-- fails: until the first measure at which it would.  With nothing moving
-- the speed only falls, so once it is under a byte a second it stays
-- there, and within the six measures the speed is taken over it gets
-- there.
speedCheckAllowance :: SpeedCheck -> Integer
speedCheckAllowance check = failingSecond check * microsPerSecond - scWaited check
  where
    failingSecond current =
      let measured = measure current
       in case scSlowSince measured of
            Just since -> max (scNext current) (since + toInteger (scLimit current))
            Nothing -> failingSecond measured

-- | The measure at the next second: the bytes moved so far join the last
-- measures, of which six are kept, five seconds' worth, and the speed is
-- the bytes moved between the oldest and the newest over the seconds
-- between them, in whole bytes a second.  At the first measure there is
-- no earlier one, and the speed is what has moved since the start over
-- the time since, less than a second, which is under a byte a second
-- only when nothing has moved.
measure :: SpeedCheck -> SpeedCheck
measure check =
  check
    { scNext = second + 1,
      scMeasures = window,
      scSlowSince = if slow then scSlowSince check <|> Just second else Nothing
    }
  where
    second = scNext check
    grown = scMeasures check |> scMoved check
    window = Seq.drop (Seq.length grown - measuresKept) grown
    slow = case (Seq.viewl window, Seq.viewr window) of
      (oldest :< _, _ :> newest)
        | Seq.length window > 1 -> newest - oldest < toInteger (Seq.length window - 1)
      _ -> scMoved check == 0

-- | Whether a check just measured has been under a byte a second for its
-- limit.
fails :: SpeedCheck -> Bool
fails check = maybe False (\since -> scNext check - 1 - since >= toInteger (scLimit check)) (scSlowSince check)

-- | How many measures the speed is taken over: curl's six, five seconds.
measuresKept :: Int
measuresKept = 6

microsPerSecond :: Integer
microsPerSecond = 1000000
