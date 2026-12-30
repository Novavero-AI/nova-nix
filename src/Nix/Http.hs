{-# LANGUAGE DeriveTraversable #-}

-- | The HTTP transfer layer nova-nix's own HTTP client goes through, for
-- every download it makes (@builtin:fetchurl@, the substituter, push, and
-- the evaluator's @builtins.fetchurl@ and @builtins.fetchTarball@): the
-- User-Agent each request carries, one request's download, and upstream's
-- retry policy with the classification that decides what a retry can
-- outlive.
--
-- Upstream serves every transfer, a fetcher's and a substituter's alike,
-- through one transfer layer, with one attempts setting, one backoff and
-- one table of the failures that are never retried.  Every caller shares
-- this module for the same reason: a source tarball, a narinfo and a NAR
-- fail and retry alike.
module Nix.Http
  ( -- * Identity
    userAgent,
    withUserAgent,

    -- * Attempt failures
    AttemptFailure (..),
    RetryHint (..),
    RateLimit (..),
    noRetryHint,
    RetryAfter (..),
    retryAfterHeader,
    retryAfterMs,
    attemptFailureMessage,
    catchSync,
    exceptionMessage,

    -- * Download
    downloadUrlWith,

    -- * Conditional download
    ETag,
    etagFromBytes,
    etagBytes,
    Provenance (..),
    immutableLink,
    Delivery (..),
    deliveredBody,
    downloadUrlConditional,

    -- * Transfer policy
    TransferPolicy (..),
    Jitter (..),
    defaultDownloadAttempts,
    defaultRetryDelayMs,
    defaultRateLimitedDelayMs,
    defaultMaxRetryDelayMs,
    defaultTransferPolicy,
    RetryEffects (..),
    ioRetryEffects,
    retryTransient,
    retryDelayBounds,

    -- * Classification
    TransferError (..),
    TimedOutResponse (..),
    responseError,
    s3ErrorCode,
    withTransfer,
    transferBodyReader,
    transferFailureHandlers,
    ErrorResponse (..),
    errorResponse,
    readErrorResponse,
    maxErrorBody,
    readBodyCapped,
    responseRetryHint,
    responseFailure,
    fetchExceptionFailure,
    exceptionFailure,
    fetchWriteFailure,
    fileUrlFailure,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (Handler (..), IOException, SomeAsyncException (..), SomeException, bracket, catch, catches, displayException, fromException, throwIO, toException)
import Control.Monad (guard, mfilter)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (toLower)
import Data.Foldable (asum)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Clock (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Data.Version (showVersion)
import Data.Void (Void, absurd)
import Data.Word (Word32)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Header (Header, hETag, hIfNoneMatch, hRetryAfter, hUserAgent)
import qualified Network.HTTP.Types.Status as HTTP
import Nix.Http.Credential (Credential, presenting)
import Nix.Http.Manager (UnmarkedSocket, transferManager)
import Nix.Http.Proxy (ProxyRefusal (..), proxyRefusalMessage)
import Nix.Http.Timeout (TimedOutResponse (..), TransferTimeout, TransferTimeouts, defaultTransferTimeouts)
import Nix.Logger (Logger, logWarning)
import Paths_nova_nix (version)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Random (randomRIO)

-- ---------------------------------------------------------------------------
-- Identity
-- ---------------------------------------------------------------------------

-- | @nova-nix\/VERSION (+repository)@: the product token upstream's shape
-- calls for, and a comment naming where the client comes from.
--
-- Upstream identifies itself on every request as @curl\/VERSION
-- Nix\/VERSION@.  A request with no User-Agent is what bot mitigation in
-- front of a server scores lowest: ftp.gnu.org answers one with 403
-- outright, and Cloudflare in front of cache.novavero.ai challenged every
-- request a GitHub runner made without one while passing the same requests
-- carrying this header.  The fetcher, the substituter and push each send
-- it through 'withUserAgent'.  The version comes from Cabal, so the header
-- names the build that made the request rather than a spelling that can
-- drift at release time.
userAgent :: BS8.ByteString
userAgent = BS8.pack ("nova-nix/" <> showVersion version <> " (+https://github.com/Novavero-AI/nova-nix)")

-- | The request with 'userAgent' as its only User-Agent, whatever it
-- carried before.
withUserAgent :: HTTP.Request -> HTTP.Request
withUserAgent request =
  request
    { HTTP.requestHeaders =
        (hUserAgent, userAgent) : filter ((/= hUserAgent) . fst) (HTTP.requestHeaders request)
    }

-- ---------------------------------------------------------------------------
-- Attempt failures
-- ---------------------------------------------------------------------------

-- | How one download attempt failed, deciding whether the retry budget
-- applies.  'TransientFailure' is a failure a fresh attempt could
-- plausibly complete, with what the response that failed told the retry
-- after it; 'FatalFailure' is deterministic - the same served object
-- fails the same way every time.
data AttemptFailure
  = TransientFailure !RetryHint !Text
  | FatalFailure !Text
  deriving (Eq, Show)

-- | What a failed response tells the retry after it, as upstream's
-- transfer reads it (@maybeRetry@ in filetransfer.cc at 2.36.0): whether
-- its status was 429 or 503, a server asking for a slower pace, which
-- waits from the rate-limited delay, and when its @Retry-After@ header
-- said to come back, the least the wait may be.
data RetryHint = RetryHint
  { rhRateLimit :: !RateLimit,
    rhRetryAfter :: !(Maybe RetryAfter)
  }
  deriving (Eq, Show)

-- | Whether a failed response asked for a slower pace: a 429 or a 503,
-- whose retry waits from the rate-limited delay.
data RateLimit = RateLimited | NotRateLimited
  deriving (Eq, Show)

-- | The hint of a failure no response gave: a transport failure, or a
-- body that went wrong.
noRetryHint :: RetryHint
noRetryHint = RetryHint {rhRateLimit = NotRateLimited, rhRetryAfter = Nothing}

-- | A @Retry-After@ header's value (RFC 7231 7.1.3): the seconds to wait,
-- or the time to come back at.
data RetryAfter = RetryAfterSeconds !Word32 | RetryAfterDate !UTCTime
  deriving (Eq, Show)

-- | A @Retry-After@ header's value: its trimmed text as a count of
-- seconds, as upstream's @string2Int@ reads one (digits after an optional
-- @+@, that fit in 32 bits), or else as an HTTP date in one of the three
-- forms RFC 7231 has a recipient accept, where upstream's @curl_getdate@
-- reads other forms too.  Anything else is no value.
retryAfterHeader :: ByteString -> Maybe RetryAfter
retryAfterHeader raw
  | not (BS.null digits), BS.all isDigitByte digits = RetryAfterSeconds <$> fitted (BS.foldl' (\acc digit -> acc * 10 + toInteger (digit - zeroByte)) 0 digits)
  | otherwise = RetryAfterDate <$> asum [parseTimeM False defaultTimeLocale form (BS8.unpack value) | form <- httpDateForms]
  where
    value = BS8.strip raw
    digits = fromMaybe value (BS.stripPrefix "+" value)
    isDigitByte byte = byte >= zeroByte && byte <= zeroByte + 9
    zeroByte = 0x30
    fitted n = if n <= toInteger (maxBound :: Word32) then Just (fromInteger n) else Nothing
    httpDateForms = ["%a, %d %b %Y %H:%M:%S GMT", "%A, %d-%b-%y %H:%M:%S GMT", "%a %b %e %H:%M:%S %Y"]

-- | The milliseconds a @Retry-After@ value asks for at the time given:
-- its seconds, or the seconds from the whole second it is now to its
-- date, none once that has passed, as upstream counts them in @time_t@,
-- as many as fit in 32 bits (@saturateMs@).
retryAfterMs :: UTCTime -> RetryAfter -> Word32
retryAfterMs now after = saturated (1000 * seconds)
  where
    seconds = case after of
      RetryAfterSeconds n -> toInteger n
      RetryAfterDate date -> max 0 (wholeSeconds date - wholeSeconds now)
    wholeSeconds :: UTCTime -> Integer
    wholeSeconds = floor . utcTimeToPOSIXSeconds
    saturated n = fromInteger (min n (toInteger (maxBound :: Word32)))

-- | The failure's message, independent of its retry class.
attemptFailureMessage :: AttemptFailure -> Text
attemptFailureMessage failure = case failure of
  TransientFailure _ msg -> msg
  FatalFailure msg -> msg

-- | Run an action, passing only synchronous exceptions to the handler.
-- Asynchronous exceptions (a Ctrl-C, a timeout) re-throw untouched: an
-- interrupt converted into a recoverable failure would be spent as
-- retry budget, as fallthrough to the next cache, as a local build, or
-- as a failed push instead of aborting.  Every catch-all on the
-- download, substitution, build and push paths goes through this one
-- split.
catchSync :: IO a -> (SomeException -> IO a) -> IO a
catchSync action handler = action `catch` classify
  where
    classify someErr
      | Just (SomeAsyncException _) <- fromException someErr = throwIO someErr
      | otherwise = handler someErr

-- | What a catch-all reports of the exception it caught.  A 'userError'
-- is a refusal raised in its own words (a row of the store's database
-- that does not read back, a path the store refuses to register, an entry
-- of a type a NAR cannot hold that the serialiser refuses), so it is its
-- message alone, which 'displayException' would wrap in
-- @user error (...)@.  Any other is its 'displayException', which an
-- exception with a message of its own gives in place of the record 'show'
-- prints.  nova-cache's walk error is one, naming the file and the access
-- that failed.
exceptionMessage :: SomeException -> Text
exceptionMessage err = T.pack (fromMaybe (displayException err) (userErrorWords err))

-- | The words a 'userError' was raised in, or 'Nothing' of any other
-- exception.
userErrorWords :: SomeException -> Maybe String
userErrorWords err = ioeGetErrorString <$> mfilter isUserError (fromException err)

-- ---------------------------------------------------------------------------
-- Download
-- ---------------------------------------------------------------------------

-- | Request a URL with nova-nix's own linked HTTP client, on the manager
-- for the proxy variables the environment holds and the timeouts given
-- ('transferManager'), which pools its connections, and hand the body of
-- a success to the consumer.  A status other than 200, or a failure of
-- the transfer or of the consumer's writes, becomes a 'Left' carrying its
-- retry class ('transferFailureHandlers'); an asynchronous exception
-- propagates.  One call is one attempt: 'retryTransient' makes the
-- retries.  A URL with no colon has no scheme, and is refused before any
-- request, in the words upstream's file transfer refuses it in as the
-- transfer is queued (@VerbatimURL::scheme@ in url.hh at 2.36.0, which
-- @enqueueFileTransfer@ in filetransfer.cc asks): no retry changes it.
downloadUrlWith :: TransferTimeouts -> Text -> (HTTP.BodyReader -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure a)
downloadUrlWith timeouts url consume = fmap deliveredBody <$> downloadUrlConditional timeouts Nothing (Nothing :: Maybe (ETag, Void)) url consume

-- | What a request that held no copy was delivered.  No 304 could answer
-- it, so the copy a 304 would hand back is a 'Void', and a delivery is a
-- body.
deliveredBody :: Delivery Void a -> a
deliveredBody (Delivered _ body) = body

-- ---------------------------------------------------------------------------
-- Conditional download
-- ---------------------------------------------------------------------------

-- | The validator a server gave a response in its @ETag@ header, kept as
-- sent, a weak mark and the quotes included, since a request returns it in
-- @If-None-Match@ unchanged.  A validator is a header value, so it is
-- never empty and holds no line break: the request that returns it could
-- not otherwise be sent as one header.
newtype ETag = ETag ByteString
  deriving (Eq, Show)

-- | The validator these bytes are, when they can be one.
etagFromBytes :: ByteString -> Maybe ETag
etagFromBytes bytes
  | BS.null bytes || BS8.any (\char -> char == '\r' || char == '\n') bytes = Nothing
  | otherwise = Just (ETag bytes)

-- | A validator's bytes, as sent.
etagBytes :: ETag -> ByteString
etagBytes (ETag bytes) = bytes

-- | Where a download's body came from.
data Provenance = Provenance
  { -- | The URL as it was requested, then each URL the transfer was
    -- redirected to, in the order it followed them, a URL that repeats
    -- the one before it left out.  Every one of them names the same body.
    pvUrls :: !(NonEmpty Text),
    -- | The @ETag@ of the last response, when it gave one.
    pvETag :: !(Maybe ETag),
    -- | The URL a response said the body stays at ('immutableLink').
    pvImmutable :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | How a download that may carry the validator of a copy held ended.
-- The copy is what the caller holds, of a type of its own, which a 304
-- hands back.  A download with no copy to ask about holds nothing
-- ('Void'), so it is never answered with a 304.
data Delivery held a
  = -- | The server sent a body, which the consumer made this of.
    Delivered !Provenance !a
  | -- | The request carried the validator of the copy held, and the server
    -- answered that the copy is still current (304 Not Modified): no body
    -- was read.
    NotModified !held !Provenance
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- | 'downloadUrlWith' for a request that may carry the validator of a copy
-- already held, as an @If-None-Match@ header, which a server that keeps
-- the copy current answers with a 304 and no body.  A response that is
-- neither a 200 nor, to a request that carried a validator, a 304 is a
-- failure of the class its status has.  The redirects the client follows
-- are part of the transfer, and the URLs they went through are the
-- t'Provenance' of the delivery, with the @ETag@ of the response that
-- ended them.  A credential, where one is given, goes to the URL's own
-- server alone, whatever the redirects ("Nix.Http.Credential"), and into no
-- failure.
downloadUrlConditional :: TransferTimeouts -> Maybe Credential -> Maybe (ETag, held) -> Text -> (HTTP.BodyReader -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure (Delivery held a))
downloadUrlConditional timeouts credential held url consume
  | T.any (== ':') url = fetch `catches` transferFailureHandlers url
  | otherwise = pure (Left (FatalFailure ("URL '" <> url <> "' doesn't have a scheme")))
  where
    fetch = do
      manager <- transferManager timeouts
      request <- withUserAgent . withValidator (fst <$> held) <$> HTTP.parseRequest (T.unpack url)
      withTransferHistory request (maybe id (`presenting` request) credential manager) $ \history -> do
        let response = HTTP.hrFinalResponse history
            headers = concatMap (HTTP.responseHeaders . snd) (HTTP.hrRedirects history) ++ HTTP.responseHeaders response
        answered response (Provenance (redirectChain url history) (responseETag response) (immutableLink headers))
    answered response provenance
      | status == HTTP.status200 = fmap (Delivered provenance) <$> consume (HTTP.responseBody response)
      | status == HTTP.status304, Just (_, stored) <- held = pure (Right (NotModified stored provenance))
      | otherwise = Left . responseFailure url <$> readErrorResponse response
      where
        status = HTTP.responseStatus response

-- | The request with the @If-None-Match@ header a held copy's validator
-- makes, and without one when there is none.
withValidator :: Maybe ETag -> HTTP.Request -> HTTP.Request
withValidator held request = case held of
  Nothing -> request
  Just validator -> request {HTTP.requestHeaders = (hIfNoneMatch, etagBytes validator) : HTTP.requestHeaders request}

-- | The @ETag@ a response carries: the first such header, trimmed, and
-- none when it is absent or empty.
responseETag :: HTTP.Response body -> Maybe ETag
responseETag response = lookup hETag (HTTP.responseHeaders response) >>= etagFromBytes . BS8.strip

-- | The URL that the responses of a transfer, given their headers in order,
-- say the body stays at whatever the URL asked for goes on to serve: that of
-- the last header @Link: \<URL\>; rel="immutable"@, spelled so but for the
-- case of its letters.  A store of files that lets its owner set no @Link@
-- header gives it as @x-amz-meta-link@.
immutableLink :: [Header] -> Maybe Text
immutableLink headers = listToMaybe (reverse (mapMaybe (linkOf . BS8.strip . snd) (filter ((`elem` ["Link", "x-amz-meta-link"]) . fst) headers)))
  where
    linkOf value = do
      (target, relation) <- BS8.break (== '>') <$> BS8.stripPrefix "<" value
      guard (BS8.map toLower relation == ">; rel=\"immutable\"")
      either (const Nothing) Just (TE.decodeUtf8' target)

-- | Every URL a transfer went through, the first as it was requested.
-- The client follows a redirect itself, so each one's request is in the
-- history, the last being the request that was answered.
redirectChain :: Text -> HTTP.HistoriedResponse body -> NonEmpty Text
redirectChain requested history = case map (requestUrl . fst) (HTTP.hrRedirects history) of
  [] -> requested :| []
  _ : followed -> requested :| dropRepeats requested (followed ++ [requestUrl (HTTP.hrFinalRequest history)])
  where
    dropRepeats previous urls = case urls of
      [] -> []
      next : rest
        | next == previous -> dropRepeats previous rest
        | otherwise -> next : dropRepeats next rest

-- | A request's URL as the client holds it: the scheme, the host, the
-- port unless it is the scheme's default, the path and the query.
requestUrl :: HTTP.Request -> Text
requestUrl request = scheme <> "://" <> TE.decodeUtf8Lenient (HTTP.host request) <> port <> TE.decodeUtf8Lenient (HTTP.path request <> HTTP.queryString request)
  where
    scheme = if HTTP.secure request then "https" else "http"
    port
      | HTTP.port request == defaultPort = ""
      | otherwise = ":" <> T.pack (show (HTTP.port request))
    defaultPort = if HTTP.secure request then 443 else 80

-- ---------------------------------------------------------------------------
-- Transfer policy
-- ---------------------------------------------------------------------------

-- | How many times one download is tried before it fails, unless
-- @filetransfer-retry-attempts@ says otherwise: upstream's default.
defaultDownloadAttempts :: Word32
defaultDownloadAttempts = 5

-- | Upstream's defaults for @filetransfer-retry-delay@,
-- @filetransfer-retry-delay-rate-limited@ and
-- @filetransfer-retry-max-delay@, in milliseconds (filetransfer.hh at
-- 2.36.0).
defaultRetryDelayMs, defaultRateLimitedDelayMs, defaultMaxRetryDelayMs :: Word32
defaultRetryDelayMs = 100
defaultRateLimitedDelayMs = 5000
defaultMaxRetryDelayMs = 60000

microsPerMilli :: Int
microsPerMilli = 1000

-- | How each download and upload is tried, upstream's file transfer
-- settings: how often, @filetransfer-retry-attempts@; how long it waits
-- before each retry, @filetransfer-retry-delay@ before the first,
-- @filetransfer-retry-delay-rate-limited@ before the first after a 429 or
-- 503, each doubled for every later retry up to
-- @filetransfer-retry-max-delay@, and drawn at random up to the delay
-- under @filetransfer-retry-jitter@; and when one attempt gives up
-- waiting, @connect-timeout@ and @stalled-download-timeout@ ('tpTimeouts'),
-- which the attempt's manager applies ('transferManager').
data TransferPolicy = TransferPolicy
  { tpAttempts :: !Word32,
    tpDelayMs :: !Word32,
    tpRateLimitedDelayMs :: !Word32,
    tpMaxDelayMs :: !Word32,
    tpJitter :: !Jitter,
    tpTimeouts :: !TransferTimeouts
  }
  deriving (Eq, Show)

-- | Whether the wait before a retry is drawn at random up to the delay,
-- @filetransfer-retry-jitter@ set, or is the delay itself.
data Jitter = Jittered | Unjittered
  deriving (Eq, Show)

-- | The default policy: upstream's defaults for each setting.
defaultTransferPolicy :: TransferPolicy
defaultTransferPolicy =
  TransferPolicy
    { tpAttempts = defaultDownloadAttempts,
      tpDelayMs = defaultRetryDelayMs,
      tpRateLimitedDelayMs = defaultRateLimitedDelayMs,
      tpMaxDelayMs = defaultMaxRetryDelayMs,
      tpJitter = Jittered,
      tpTimeouts = defaultTransferTimeouts
    }

-- | The least and the most the wait before retry number @retry@ (counting
-- from one) may be, in milliseconds, given whether the failure was
-- rate-limited and the milliseconds its @Retry-After@ asked for
-- (@computeRetryDelayMs@ in filetransfer.cc at 2.36.0).  The backoff is
-- the base delay doubled for each retry after the first, up to the
-- ceiling, and the @Retry-After@ is the floor, which the ceiling does not
-- cap.  With jitter the wait is drawn from the floor to the floor and the
-- backoff together, as many as fit in 32 bits, and without it is the
-- larger of the two.
retryDelayBounds :: TransferPolicy -> Word32 -> RateLimit -> Maybe Word32 -> (Word32, Word32)
retryDelayBounds policy retry rateLimit retryAfter = case tpJitter policy of
  Unjittered -> (max least backoff, max least backoff)
  Jittered -> (least, fromInteger (min (toInteger least + toInteger backoff) (toInteger (maxBound :: Word32))))
  where
    least = fromMaybe 0 retryAfter
    base = case rateLimit of
      RateLimited -> tpRateLimitedDelayMs policy
      NotRateLimited -> tpDelayMs policy
    -- clampedExponential in filetransfer-impl.hh.
    backoff = fromInteger (min (toInteger base * 2 ^ min (max 1 retry - 1) 31) (toInteger (tpMaxDelayMs policy)))

-- | What the retry loop needs from the outside world, injected so the
-- policy is testable with no clock, no entropy and no network: a sleep, a
-- draw from an inclusive range, the time, and a warning.
data RetryEffects m = RetryEffects
  { reSleepMs :: !(Int -> m ()),
    reDraw :: !((Word32, Word32) -> m Word32),
    reNow :: !(m UTCTime),
    reWarn :: !(Text -> m ())
  }

-- | The real effects: a sleep, a uniform draw, the system clock, and a
-- warning to the logger.
ioRetryEffects :: Logger -> RetryEffects IO
ioRetryEffects logger =
  RetryEffects
    { reSleepMs = threadDelay . (* microsPerMilli),
      reDraw = randomRIO,
      reNow = getCurrentTime,
      reWarn = logWarning logger
    }

-- | Run one download's attempt under the retry policy: a
-- 'TransientFailure' is tried again after the wait 'retryDelayBounds'
-- gives until the attempts are spent, with upstream's warning
-- (@maybeRetry@ in filetransfer.cc at 2.36.0), while a 'FatalFailure' or
-- a success ends the loop at once.  Exceptions propagate, so a
-- cancellation is never spent as retry budget.
retryTransient :: (Monad m) => TransferPolicy -> RetryEffects m -> m (Either AttemptFailure a) -> m (Either AttemptFailure a)
retryTransient policy effects action = go 1
  where
    go !attempt = do
      result <- action
      case result of
        Left (TransientFailure hint err)
          | attempt < tpAttempts policy -> do
              now <- reNow effects
              delay <- reDraw effects (retryDelayBounds policy attempt (rhRateLimit hint) (retryAfterMs now <$> rhRetryAfter hint))
              reWarn effects (err <> "; retrying in " <> T.pack (show delay) <> " ms (attempt " <> T.pack (show attempt) <> "/" <> T.pack (show (tpAttempts policy)) <> ")")
              reSleepMs effects (fromIntegral delay)
              go (attempt + 1)
        _ -> pure result

-- ---------------------------------------------------------------------------
-- Classification
-- ---------------------------------------------------------------------------

-- | 'HTTP.withResponse', with the body read through
-- 'transferBodyReader', so every failure of the connection is an
-- 'HTTP.HttpException', the body's included, and one that ran out of time
-- is the response's, a t'TimedOutResponse'.
withTransfer :: HTTP.Request -> HTTP.Manager -> (HTTP.Response HTTP.BodyReader -> IO a) -> IO a
withTransfer request manager consume =
  HTTP.withResponse request manager (consume . transferResponse request)

-- | 'withTransfer', handing the consumer the redirects the client
-- followed as well as the response that ended them.  The client opens
-- a response with a history without the manager's wrapping of what the
-- open throws (a refused connection, a failed TLS handshake, a reset
-- while the headers are read), so the open is wrapped here as the body's
-- reads are ('transportFailures'), and every failure of the connection is
-- an 'HTTP.HttpException', as 'withTransfer' raises it.
withTransferHistory :: HTTP.Request -> HTTP.Manager -> (HTTP.HistoriedResponse HTTP.BodyReader -> IO a) -> IO a
withTransferHistory request manager consume =
  bracket
    (transportFailures request (HTTP.responseOpenHistory request manager))
    (HTTP.responseClose . HTTP.hrFinalResponse)
    (\history -> consume history {HTTP.hrFinalResponse = transferResponse request (HTTP.hrFinalResponse history)})

-- | A response read as a transfer reads it: its body through
-- 'transferBodyReader', and a body whose time runs out failing as the
-- response's, by its status, as a t'TimedOutResponse'.
transferResponse :: HTTP.Request -> HTTP.Response HTTP.BodyReader -> HTTP.Response HTTP.BodyReader
transferResponse request response =
  response {HTTP.responseBody = transferBodyReader request (HTTP.responseBody response) `catch` afterStatus}
  where
    afterStatus err = case err of
      HTTP.HttpExceptionRequest failed (HTTP.InternalException inner)
        | Just timedOut <- fromException inner ->
            throwIO (HTTP.HttpExceptionRequest failed (HTTP.InternalException (toException (TimedOutResponse (HTTP.responseStatus response) BS.empty timedOut))))
      _ -> throwIO err

-- | A response body reader whose failures are all
-- 'HTTP.HttpException's.  The client's manager wraps what opening a
-- response throws (a reset, a TLS failure) into
-- 'HTTP.InternalException', but hands the body reader over unwrapped
-- (@responseOpen@ in http-client 0.7), so a connection reset or a torn
-- TLS record mid-body arrives as a bare 'IOException' or TLS exception,
-- the shape of a failure writing the output.  Wrapping the read the way
-- the manager wraps the open keeps the two apart: a transport failure is
-- transient wherever it happens, as curl's receive errors are upstream,
-- and a write failure is not.  The reader only ever reads the
-- connection, so every synchronous exception it raises is the
-- transport's; an asynchronous one passes through untouched.
transferBodyReader :: HTTP.Request -> HTTP.BodyReader -> HTTP.BodyReader
transferBodyReader = transportFailures

-- | An action that only reads or opens the connection, every synchronous
-- exception of which is a failure of the transport: an
-- 'HTTP.HttpException' as it is, anything else as the 'HTTP.InternalException'
-- of the request.  An asynchronous exception passes through untouched.
transportFailures :: HTTP.Request -> IO a -> IO a
transportFailures request action = action `catchSync` asTransportFailure
  where
    asTransportFailure err = case fromException err :: Maybe HTTP.HttpException of
      Just _ -> throwIO err
      Nothing -> throwIO (HTTP.HttpExceptionRequest request (HTTP.InternalException err))

-- | What a transfer attempt throws, turned into its failure: an
-- 'HTTP.HttpException' by 'fetchExceptionFailure', an 'IOException' by
-- 'fetchWriteFailure'.  Nothing else is caught, so an asynchronous
-- exception (an interrupt, a cancelled build) leaves the attempt as it
-- arrived and is never spent as retry budget, and anything unforeseen
-- reaches the caller's own boundary.
transferFailureHandlers :: Text -> [Handler (Either AttemptFailure a)]
transferFailureHandlers url =
  [ Handler (pure . Left . fetchExceptionFailure url),
    Handler (pure . Left . fetchWriteFailure url)
  ]

-- | The verdict on a response that is not a success.  An interrupted
-- transfer is an asynchronous exception here, never a value.  Only
-- 'Transient' is retried.  A binary cache store reads 'NotFound' and
-- 'Forbidden' alike as a narinfo, a NAR or any other file but
-- @nix-cache-info@ not being in that cache, since an S3 bucket that cannot
-- be listed answers a missing key with 403.  Its request for
-- @nix-cache-info@ reads only 'NotFound' so, and fails on 'Forbidden'.
-- Every request reads 'Unauthorized' as a failure.
data TransferError
  = -- | 404 or 410: the file is not there.
    NotFound
  | -- | 401 or 407: the request needs credentials it was not given.
    Unauthorized
  | -- | 403: the request was refused.
    Forbidden
  | -- | A failure no retry can change.
    Misc
  | -- | A failure a retry could outlive.
    Transient
  deriving (Eq, Show)

-- | Classify a failed response by its status and its body, as upstream's
-- @classifyError@ does (filetransfer.cc at 2.36.0): an S3 error code a
-- retry can outlive ('s3ErrorCode'), which is read on a 400, 403, 500 or
-- 503 alone, makes it 'Transient', whatever that status would otherwise
-- mean.  Otherwise, in this order: 404 and 410 are 'NotFound'; 401
-- and 407 are 'Unauthorized'; 403 is 'Forbidden'; every other 4xx except
-- 408 and 429 (the server timed out waiting for the request, or asked for
-- a slower pace) is 'Misc', as are 501, 505 and 511 (the server cannot
-- speak this protocol, or a captive portal is in the way).  Everything
-- else is 'Transient', the remaining 5xx included.
responseError :: HTTP.Status -> ByteString -> TransferError
responseError status body
  | Just code <- s3ErrorCode status body, code `elem` s3RetryableCodes = Transient
  | status `elem` [HTTP.status404, HTTP.status410] = NotFound
  | status `elem` [HTTP.status401, HTTP.status407] = Unauthorized
  | status == HTTP.status403 = Forbidden
  | HTTP.statusIsClientError status && status `notElem` [HTTP.status408, HTTP.status429] = Misc
  | status `elem` [HTTP.status501, HTTP.status505, HTTP.status511] = Misc
  | otherwise = Transient

-- | The error code of an S3 error document, which S3 answers with on a
-- 400, 403, 500 or 503: the text of the last @\<Code\>@ element with
-- some text after the first @\<Error\>@, as upstream's
-- @\<Error\>[^]*\<Code\>([^\<]+)\</Code\>@ matches it, and none on another
-- status or a body with no such element.
s3ErrorCode :: HTTP.Status -> ByteString -> Maybe ByteString
s3ErrorCode status body
  | status `notElem` [HTTP.status400, HTTP.status403, HTTP.status500, HTTP.status503] = Nothing
  | otherwise = do
      let (_, fromError) = BS.breakSubstring errorTag body
      guard (not (BS.null fromError))
      listToMaybe (reverse (mapMaybe codeAt (codeStarts (BS.drop (BS.length errorTag) fromError))))
  where
    errorTag = "<Error>"
    codeTag = "<Code>"
    -- A tag's opening angle bracket, which ends a code's text.
    tagStart = 0x3C
    codeStarts text = case BS.breakSubstring codeTag text of
      (_, rest) | BS.null rest -> []
      (_, rest) -> let after = BS.drop (BS.length codeTag) rest in after : codeStarts after
    codeAt after =
      let (code, rest) = BS.break (== tagStart) after
       in if not (BS.null code) && "</Code>" `BS.isPrefixOf` rest then Just code else Nothing

-- | The S3 error codes upstream retries (@s3RetryableErrors@ in
-- filetransfer.cc at 2.36.0).
s3RetryableCodes :: [ByteString]
s3RetryableCodes =
  [ "IncompleteBody",
    "InternalError",
    "InternalFailure",
    "InternalServerError",
    "RequestExpired",
    "RequestTimeout",
    "RequestTimeTooSkewed",
    "RequestThrottled",
    "SlowDown",
    "ServiceUnavailable",
    "Throttling",
    "ThrottledException"
  ]

-- | What upstream's transfer reads of a response that is not a success:
-- its status, its body, and its @Retry-After@.
data ErrorResponse = ErrorResponse
  { erStatus :: !HTTP.Status,
    erBody :: !ByteString,
    erRetryAfter :: !(Maybe RetryAfter)
  }
  deriving (Eq, Show)

-- | Read a response that is not a success: its status, its headers
-- ('errorResponse'), and what of its body arrives, which upstream's file
-- transfer keeps aside for its classification of the failure, up to
-- 'maxErrorBody' bytes ('readCappedUntil').  A longer body is not
-- read on, and classifies as none, its status alone deciding.  A read
-- that fails to receive, as for a body cut short of its @Content-Length@
-- or a connection reset, ends the body where it failed: upstream's sink
-- holds what arrived, and its classification reads that and the status,
-- a partial file or a receive error being no curl code it decides by.  A
-- failure 'exceptionFailure' makes fatal, as a body that cannot be decoded
-- is (upstream's @CURLE_BAD_CONTENT_ENCODING@, which it decides by before
-- the status), fails the transfer.  So does a body whose time runs out,
-- as a t'TimedOutResponse' that holds what of the body arrived, as
-- upstream's message shows it, its timeout deciding before the status.
-- Every failure of a transfer's body reader is an 'HTTP.HttpException'
-- ('transferBodyReader').
readErrorResponse :: HTTP.Response HTTP.BodyReader -> IO ErrorResponse
readErrorResponse response = do
  body <- readCappedUntil maxErrorBody next
  case body of
    Right capped -> pure (answered (fromMaybe BS.empty capped))
    Left (ReceiveFailed, arrived) -> pure (answered arrived)
    Left (TimedOutReading failed status timedOut, arrived) ->
      throwIO (HTTP.HttpExceptionRequest failed (HTTP.InternalException (toException (TimedOutResponse status arrived timedOut))))
  where
    answered = errorResponse (HTTP.responseStatus response) (HTTP.responseHeaders response)
    next = (Right <$> HTTP.brRead (HTTP.responseBody response)) `catch` stopped
    stopped err = case err of
      HTTP.HttpExceptionRequest failed (HTTP.InternalException inner)
        | Just (TimedOutResponse status _ timedOut) <- fromException inner -> pure (Left (TimedOutReading failed status timedOut))
      _ -> case exceptionFailure (const T.empty) err of
        FatalFailure _ -> throwIO err
        TransientFailure _ _ -> pure (Left ReceiveFailed)

-- | Why the reading of a failed response's body stopped short of its end:
-- a receive that failed, or its time running out.
data BodyStop
  = ReceiveFailed
  | TimedOutReading !HTTP.Request !HTTP.Status !TransferTimeout

-- | The most of a failed response's body 'readErrorResponse' reads, so a
-- cache or a proxy that answers with a vast body cannot make a transfer
-- hold it.  An S3 error document, the one body classification reads, is
-- under a kilobyte.
maxErrorBody :: Int
maxErrorBody = 64 * 1024

-- | Read a chunk source, an HTTP response body or a file, in bounded
-- chunks up to a byte cap - 'Nothing' once the cap is exceeded, so an
-- over-large body aborts mid-stream instead of buffering without limit.
-- The client-side mirror of nova-cache's @readBodyLimited@.
readBodyCapped :: Int -> IO ByteString -> IO (Maybe ByteString)
readBodyCapped cap reader = either (absurd . fst) id <$> readCappedUntil cap (Right <$> reader)

-- | 'readBodyCapped' over a source that may stop short of its end, with
-- why: a 'Left' from the source ends the reading, and comes back with
-- what arrived before it.
readCappedUntil :: Int -> IO (Either stop ByteString) -> IO (Either (stop, ByteString) (Maybe ByteString))
readCappedUntil cap reader = go [] 0
  where
    go chunks !total = do
      next <- reader
      case next of
        Left stop -> pure (Left (stop, BS.concat (reverse chunks)))
        Right chunk
          | BS.null chunk -> pure (Right (Just (BS.concat (reverse chunks))))
          | total + BS.length chunk > cap -> pure (Right Nothing)
          | otherwise -> go (chunk : chunks) (total + BS.length chunk)

-- | A response that is not a success, from its status, its headers and
-- its body: its @Retry-After@ is the last header that reads as one
-- ('retryAfterHeader'), as upstream's header callback keeps each that
-- reads over the one before.
errorResponse :: HTTP.Status -> [Header] -> ByteString -> ErrorResponse
errorResponse status headers body =
  ErrorResponse status body (listToMaybe (reverse [after | (name, value) <- headers, name == hRetryAfter, Just after <- [retryAfterHeader value]]))

-- | What a failed response tells the retry after it: whether it was a 429
-- or a 503, and its @Retry-After@.
responseRetryHint :: ErrorResponse -> RetryHint
responseRetryHint response = RetryHint rateLimit (erRetryAfter response)
  where
    rateLimit
      | erStatus response `elem` [HTTP.status429, HTTP.status503] = RateLimited
      | otherwise = NotRateLimited

-- | A failed response as an attempt's failure, by 'responseError': only a
-- 'Transient' one is retried, a 429 or a 503 at the rate-limited delay
-- and no sooner than its @Retry-After@.  The message is upstream's for a
-- response with an HTTP status, @unable to %s '%s': HTTP error %d@ in
-- filetransfer.cc, with the body after it as upstream shows one
-- ('shownResponseBody').
responseFailure :: Text -> ErrorResponse -> AttemptFailure
responseFailure url response = case responseError status (erBody response) of
  Transient -> TransientFailure (responseRetryHint response) message
  NotFound -> FatalFailure message
  Unauthorized -> FatalFailure message
  Forbidden -> FatalFailure message
  Misc -> FatalFailure message
  where
    status = erStatus response
    message = unableToDownload url ("HTTP error " <> T.pack (show (HTTP.statusCode status))) <> shownResponseBody (erBody response)

-- | The part of a failed response's message that shows its body, as
-- @FileTransferError@'s constructor in filetransfer.cc adds it at 2.24.9,
-- 2.34.9 and 2.36.0: a body of fewer than 'shownBodyLimit' bytes, or one
-- holding 'htmlMarker', under a heading, with the whitespace at its end
-- cut (upstream's @chomp@), and nothing for any other body.  An empty body
-- shows nothing, since upstream keeps a failed response's body only once
-- some of it arrives.  The body is what 'readErrorResponse' read, so one
-- longer than 'maxErrorBody' shows nothing, where upstream shows the
-- whole of one that holds @\<html\>@.
shownResponseBody :: ByteString -> Text
shownResponseBody body
  | BS.null body = T.empty
  | BS.length body < shownBodyLimit || htmlMarker `BS.isInfixOf` body =
      "\n\nresponse body:\n\n" <> TE.decodeUtf8With lenientDecode (BS8.dropWhileEnd (`elem` [' ', '\n', '\r', '\t']) body)
  | otherwise = T.empty

-- | The size below which a failed response's body is shown whatever it
-- holds, upstream's @response.size() < 1024@ in @FileTransferError@'s
-- constructor (filetransfer.cc).
shownBodyLimit :: Int
shownBodyLimit = 1024

-- | The text that has a failed response's body shown whatever its size,
-- upstream's @response.find("\<html\>")@ in the same constructor: an
-- HTML error page is shown whole.
htmlMarker :: ByteString
htmlMarker = "<html>"

-- | Classify a failure of the HTTP client: one no retry can change is
-- fatal, and every other is transient.  A URL the client cannot parse
-- (@CURLE_URL_MALFORMAT@) is an 'HTTP.InvalidUrlException' from the
-- parser, except for an empty host, which the parser accepts and the
-- connection lookup rejects as 'HTTP.InvalidDestinationHost' on every
-- attempt.  A scheme the client does not speak
-- (@CURLE_UNSUPPORTED_PROTOCOL@) is an 'HTTP.InvalidUrlException' too, or
-- 'HTTP.TlsNotSupported' when the manager has no TLS.  A redirect loop
-- (@CURLE_TOO_MANY_REDIRECTS@) and a body whose content encoding cannot
-- be decoded (@CURLE_BAD_CONTENT_ENCODING@) complete the set, beside a
-- refused proxy upstream does not retry ('proxyRefusalFailure') and a
-- socket that could not be marked close-on-exec, a t'UnmarkedSocket'.
-- So is a timeout (@CURLE_OPERATION_TIMEDOUT@): a connection not made
-- within @connect-timeout@ or a transfer that moved less than a byte a
-- second for @stalled-download-timeout@ ('TransferTimeout'), worded as
-- upstream words curl's failure, its text, its number and what ran out,
-- or, once the response's status has arrived, as an HTTP error of that
-- status with curl's text after it, a t'TimedOutResponse'; and
-- http-client's own timeouts, which no manager here sets.  Every other
-- transport failure is transient, name resolution and TLS included, and
-- one raised in words of its own, as a SOCKS proxy's refusal is, is those
-- words.  The message names the URL and the failure only: the client's own rendering
-- prints the whole request record over a dozen lines, and a retry would
-- repeat it.
fetchExceptionFailure :: Text -> HTTP.HttpException -> AttemptFailure
fetchExceptionFailure url = exceptionFailure (describeFailure url)

-- | The classification of 'fetchExceptionFailure', with the message made
-- from the failure's detail by the given function, for a request that is
-- not a download.
exceptionFailure :: (String -> Text) -> HTTP.HttpException -> AttemptFailure
exceptionFailure describe err = case err of
  HTTP.InvalidUrlException _ reason -> FatalFailure (describe reason)
  HTTP.HttpExceptionRequest _ content -> case content of
    HTTP.InvalidDestinationHost _ -> FatalFailure (describe "empty host")
    HTTP.TlsNotSupported -> FatalFailure (describe "TLS is not supported")
    HTTP.TooManyRedirects _ -> FatalFailure (describe "too many redirects")
    HTTP.HttpZlibException _ -> FatalFailure (describe (show content))
    HTTP.ConnectionTimeout -> FatalFailure (describe (show content))
    HTTP.ResponseTimeout -> FatalFailure (describe (show content))
    HTTP.InternalException inner
      | Just refusal <- fromException inner -> proxyRefusalFailure describe refusal
      | Just timedOut <- fromException inner -> FatalFailure (describe (timedOutDetail timedOut))
      | Just (TimedOutResponse status body _) <- fromException inner ->
          FatalFailure (describe ("HTTP error " <> show (HTTP.statusCode status) <> " (curl error: " <> curlTimedOut <> ")") <> shownResponseBody body)
      | Just refusal <- userErrorWords inner -> TransientFailure noRetryHint (describe refusal)
    HTTP.ConnectionFailure inner
      | Just unmarked <- fromException inner -> FatalFailure (describe (displayException (unmarked :: UnmarkedSocket)))
      | Just timedOut <- fromException inner -> FatalFailure (describe (timedOutDetail timedOut))
      | Just refusal <- userErrorWords inner -> TransientFailure noRetryHint (describe refusal)
    _ -> TransientFailure noRetryHint (describe (show content))

-- | A timeout as upstream words a failure with no HTTP status: curl's
-- text and number for the failure, then what ran out.
timedOutDetail :: TransferTimeout -> String
timedOutDetail timedOut = curlTimedOut <> " (" <> show curlTimedOutCode <> ") " <> displayException timedOut

-- | curl's text and number for a transfer that ran out of time
-- (@CURLE_OPERATION_TIMEDOUT@).
curlTimedOut :: String
curlTimedOut = "Timeout was reached"

curlTimedOutCode :: Int
curlTimedOutCode = 28

-- | A refused proxy as an attempt's failure, as upstream classifies the
-- curl code behind it ('ProxyRefusal'): a value curl's parser refuses
-- (@CURLE_COULDNT_RESOLVE_PROXY@) and a scheme it names no proxy by
-- (@CURLE_COULDNT_CONNECT@) are retried, as upstream's @classifyError@
-- retries every code it does not name, and so is a Unix socket's path
-- that does not decode (@CURLE_OUT_OF_MEMORY@); credentials that do not
-- decode (@CURLE_URL_MALFORMAT@) are not, and neither is an HTTPS proxy,
-- which no retry lets nova-nix reach.
proxyRefusalFailure :: (String -> Text) -> ProxyRefusal -> AttemptFailure
proxyRefusalFailure describe refusal = case refusal of
  UnparsableProxy {} -> TransientFailure noRetryHint message
  UnknownProxyScheme {} -> TransientFailure noRetryHint message
  UndecodableSocketPath -> TransientFailure noRetryHint message
  MalformedProxyUrl -> FatalFailure message
  HttpsProxyUnsupported {} -> FatalFailure message
  where
    message = describe (proxyRefusalMessage refusal)

-- | A failure writing what the transfer delivered: upstream's
-- @CURLE_WRITE_ERROR@, never retried, since the disk that refused one
-- write refuses the next.  An 'IOException' reaching the attempt boundary
-- is one, because 'withTransfer' has already raised every failure of the
-- connection as an 'HTTP.HttpException'.
fetchWriteFailure :: Text -> IOException -> AttemptFailure
fetchWriteFailure url err = FatalFailure (unableToDownload url (exceptionMessage (toException err)))

-- | A @file://@ URL whose file cannot be read, or that names no file here,
-- with the detail: never retried, since the same URL fails the same way
-- every time, as upstream's transfer reads a file it cannot open as not
-- being there.
fileUrlFailure :: Text -> String -> AttemptFailure
fileUrlFailure url detail = FatalFailure (describeFailure url detail)

-- | A transfer's failure with no HTTP status, by its detail, as upstream
-- words one: @unable to %s '%s': %s (%d) %s@ in filetransfer.cc, curl's
-- text, number and words for the failure after the URL, where the detail
-- here is the HTTP client's own, or for a @file:@ URL curl's
-- ("Nix.Fetch.FileUrl").
describeFailure :: Text -> String -> Text
describeFailure url detail = unableToDownload url (T.pack detail)

-- | Upstream's message for a failed download, the URL and then what
-- failed.
unableToDownload :: Text -> Text -> Text
unableToDownload url failure = "unable to download '" <> url <> "': " <> failure
