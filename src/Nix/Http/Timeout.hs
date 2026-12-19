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
-- The stall timeout is curl's low-speed check, a t'SpeedCheck': the
-- speed is the bytes moved over the last five seconds or so, measured at
-- checks a second or more apart, and a transfer whose speed stays under a
-- byte a second for the stall timeout fails.  Here the seconds are those
-- a transfer spends waiting on its connection, so a transfer whose
-- consumer is slow is not failed for it, as upstream, which buffers what
-- its consumer has not taken and then pauses the transfer, never fails
-- one; and every byte the connection moves counts, a request's and a
-- response's head among them, where curl counts only bodies, so an
-- exchange that moves nothing past its heads fails some seconds after
-- upstream's would, once the heads have left the five seconds the speed
-- is taken over.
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
    TimedOutResponse (..),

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
import Data.ByteString (ByteString)
import Data.Sequence (Seq, ViewL (..), ViewR (..), (|>))
import qualified Data.Sequence as Seq
import Data.Word (Word16)
import Foreign.C.Types (CLong, CULong)
import Network.HTTP.Types.Status (Status)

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
  | -- | The system gave up on its connection for its time, before the
    -- connect timeout ran out, so many milliseconds after the connection
    -- was begun: to the host and port named, through the proxy named, if
    -- one.  curl words the failure to connect and gives the transfer its
    -- timeout's code.
    ConnectGaveUp !String !Int !(Maybe String) !Integer
  | -- | It moved less than a byte a second for the stall timeout's
    -- seconds.
    TransferTooSlow !Word16
  deriving (Eq, Show)

instance Exception TransferTimeout where
  displayException = \case
    ConnectTimedOut phase elapsed -> phaseName phase <> " timed out after " <> show elapsed <> " milliseconds"
    ConnectGaveUp host port proxy elapsed ->
      "Failed to connect to " <> host <> ":" <> show port <> maybe "" (" over proxy " <>) proxy <> " after " <> show elapsed <> " ms: Could not connect to server"
    TransferTooSlow seconds -> "Operation too slow. Less than 1 bytes/sec transferred the last " <> show seconds <> " seconds"
    where
      phaseName Resolving = "Resolving"
      phaseName Connecting = "Connection"

-- | How far a connection had come when its time ran out: whether its name
-- had resolved, as curl tells the two apart.
data ConnectPhase = Resolving | Connecting
  deriving (Eq, Show)

-- | A transfer that ran out of time once its response's status had
-- arrived: the status, what of the body of a response that is not a
-- success arrived, and what ran out.  Upstream words it by the status,
-- with curl's text for the failure after it, curl having the response's
-- code from its status line on, and shows that body as it shows a failed
-- response's; its timeout decides its class before the status does.  It
-- reaches a transfer inside an @InternalException@ of http-client's.
data TimedOutResponse = TimedOutResponse !Status !ByteString !TransferTimeout
  deriving (Show)

instance Exception TimedOutResponse

-- ---------------------------------------------------------------------------
-- The low-speed check
-- ---------------------------------------------------------------------------

-- | curl's low-speed check over one exchange of a connection, as curl
-- keeps it: the stall timeout's seconds; the microseconds waited and the
-- bytes moved; when it was last checked; the records of the bytes moved,
-- each taken at a check a second or more after the one before it, six
-- kept, the oldest first; the speed they last gave, in whole bytes a
-- second; and when the speed went under a byte a second.  A check comes
-- at the end of each wait, and, while a wait goes on, a second after the
-- check before it, as curl checks a transfer after each receive and send
-- and on a timer a second after its last check.
data SpeedCheck = SpeedCheck
  { scLimit :: !Word16,
    scWaited :: !Integer,
    scMoved :: !Integer,
    scChecked :: !Integer,
    scRecords :: !(Seq Record),
    scSpeed :: !Integer,
    scSlowSince :: !(Maybe Integer)
  }
  deriving (Eq, Show)

-- | The bytes moved by a time, in microseconds of waiting.
data Record = Record !Integer !Integer
  deriving (Eq, Show)

-- | The check at an exchange's start, which fails once the speed has
-- been under a byte a second for the seconds given.  curl checks a
-- transfer as it starts, nothing moved, the speed then the average since
-- the start, none: under a byte a second from the start.
newSpeedCheck :: Word16 -> SpeedCheck
newSpeedCheck limit = SpeedCheck limit 0 0 0 (Seq.singleton (Record 0 0)) 0 (Just 0)

-- | The check after a wait of so many microseconds that moved so many
-- bytes, which arrive as it ends: each check of the timer before the end
-- is made with what had moved before the wait, and the check at the end
-- with the wait's bytes.  'Nothing' is a check that failed.
speedCheckWaited :: Integer -> Int -> SpeedCheck -> Maybe SpeedCheck
speedCheckWaited elapsed bytes start = go start
  where
    ended = scWaited start + elapsed
    go current
      | scChecked current + microsPerSecond < ended = passing (checkAt (scChecked current + microsPerSecond) current) >>= go
      | otherwise = passing (checkAt ended current {scWaited = ended, scMoved = scMoved current + toInteger bytes})
    passing checked = if fails checked then Nothing else Just checked

-- | The microseconds a wait may last while nothing moves: until the
-- check of the timer that would fail.  With nothing moving, each check
-- of the timer takes a record, so within six the records all hold what
-- has moved, the speed is none and stays so, and the check fails the
-- limit's seconds after the speed went under a byte a second, at the
-- first check of the timer by then.
speedCheckAllowance :: SpeedCheck -> Integer
speedCheckAllowance check = failingAt check - scWaited check
  where
    limit = toInteger (scLimit check) * microsPerSecond
    failingAt current =
      let at = scChecked current + microsPerSecond
          checked = checkAt at current
       in case scSlowSince checked of
            _ | fails checked -> at
            Just since
              | all (\(Record _ moved) -> moved == scMoved checked) (scRecords checked) ->
                  at + microsPerSecond * max 0 (ceilingDiv (since + limit - at) microsPerSecond)
            _ -> failingAt checked
    ceilingDiv a b = negate (negate a `div` b)

-- | The check at a time, with what has moved by it: a record is taken
-- when a second or more has passed since the last one, and the speed
-- taken over the records, the bytes between the oldest and the newest
-- over the microseconds between them, in whole bytes a second; with no
-- new record the speed is the last one.
checkAt :: Integer -> SpeedCheck -> SpeedCheck
checkAt at check =
  check
    { scChecked = at,
      scRecords = records,
      scSpeed = speed,
      scSlowSince = if speed < 1 then scSlowSince check <|> Just at else Nothing
    }
  where
    (records, speed) = case Seq.viewr (scRecords check) of
      _ :> Record latest _
        | at - latest >= microsPerSecond ->
            let grown = scRecords check |> Record at (scMoved check)
                kept = Seq.drop (Seq.length grown - recordsKept) grown
             in (kept, speedOver kept)
      _ -> (scRecords check, scSpeed check)
    speedOver kept = case (Seq.viewl kept, Seq.viewr kept) of
      (Record first before :< _, _ :> Record lastAt after) -> (after - before) * microsPerSecond `div` max 1 (lastAt - first)
      _ -> 0

-- | Whether a check has been under a byte a second for its limit: by
-- the time of its last check, the limit's seconds or more since the speed
-- went under.
fails :: SpeedCheck -> Bool
fails check = maybe False (\since -> scChecked check - since >= toInteger (scLimit check) * microsPerSecond) (scSlowSince check)

-- | How many records the speed is taken over: curl's six, five seconds'
-- worth or more.
recordsKept :: Int
recordsKept = 6

microsPerSecond :: Integer
microsPerSecond = 1000000
