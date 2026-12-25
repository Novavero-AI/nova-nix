{-# LANGUAGE DeriveTraversable #-}

-- | Binary substituter - download pre-built paths from remote caches.
--
-- == How substitution works
--
-- Before building a derivation, Nix checks if the output already exists
-- in a binary cache.  The protocol:
--
-- 1. Compute the output store path hash from the derivation
-- 2. @GET https:\/\/cache.example.com\/\<hash\>.narinfo@
-- 3. If 200: parse the narinfo (NAR hash, size, references, signature)
-- 4. Validate the narinfo's fields, then verify the signature against a
--    trusted public key, unless its content address makes its path or
--    @require-sigs@ is off ('judgeNarInfo')
-- 5. @GET https:\/\/cache.example.com\/\<URL\>@, the file the narinfo's
--    @URL@ field names, and, in one bounded streaming pass, decompress,
--    hash, parse, and unpack into the store path
-- 6. Verify the declared NAR hash and size against the streamed bytes,
--    then re-verify the materialized tree from disk and hold it to the
--    content address the narinfo states, which must make the path
--    ('checkRegistrableAddress')
-- 7. Register in the store DB with references from narinfo
--
-- A build reads a path's narinfo before anything is downloaded, to realise
-- the references it declares first ('queryReferencesWith'), and then
-- fetches the path from the cache that served that narinfo, without asking
-- again ('fetchSubstituteWith').  Each cache that answers is asked about
-- each path once in a run, so a closure costs one narinfo request a path
-- from each cache it asks, and a query that failed is made again.  A path
-- that cache fails to deliver goes to the caches after it, their
-- references first ('queryNextOfferWith').
--
-- A cache that lacks the path (404, or another status upstream reads as
-- the file not being there) is passed over, and what no cache holds
-- builds locally.  A cache that fails is told apart from one that lacks
-- the path, as upstream tells them apart: a failed narinfo query is
-- reported and the caches after it asked, and stops the build when it is
-- the last cache's, and a substitute that fails to arrive stops it when no
-- cache after it delivers the path, unless 'Nix.Realise.BuildFromSource'
-- (upstream's @fallback@) says to build instead ("Nix.Realise").
--
-- The fetch runs under an exclusive per-path lock
-- ("Nix.Store.Lock"), upstream's pathlocks protocol: taken once the
-- narinfo is judged and before any deletion or NAR download, validity
-- re-checked under it (another process's
-- finished path is adopted without touching disk), and held until the
-- path's registration, which the caller makes under it, commits.
--
-- == Caches in a directory
--
-- A @file:\/\/@ URL names a cache in a directory on this machine, as
-- upstream's local binary cache store reads one: the layout a push writes
-- there ("Nix.Push.Directory"), read through the same steps, with each
-- request a file read instead.  A narinfo or NAR file that is not there is
-- the cache lacking it, as a 404 is; any other failure to read one fails
-- as a failed transfer does, though once, since upstream retries only
-- downloads.  A file a narinfo names must lie below the directory
-- ('cacheFilePath').
--
-- == Opening a cache
--
-- The first query opens every cache it is given, as upstream opens all its
-- substituters together the first time it needs one ('openCaches'), and
-- the caches are then asked in priority order.  A cache that cannot be
-- opened is passed over after a warning, as upstream drops a substituter it
-- cannot open, so a machine that cannot reach a cache builds what it
-- cannot substitute.  One whose @Priority@ does not read fails the query
-- whatever the fallback, as it fails upstream's command.
--
-- What opening a cache found lasts for a command, or for one daemon
-- connection (an 'OpeningScope' over a t'CacheOpenings'), as upstream opens
-- its substituters once in a process, and its forking daemon serves each
-- connection in a process of its own.  A command that makes many runs, one
-- for each fixed-output input it fetches, or a connection that is asked
-- many things, opens each cache, and warns of one it passes over, once.
-- What a cache said of each path lasts one run, in a t'CacheMemo'.
--
-- A @file:\/\/@ cache is opened by 'openCacheDirectory'.  An HTTP cache is
-- opened by fetching its @nix-cache-info@, through the client, and under
-- the retry policy, that its narinfos are fetched with
-- ('readHttpCacheInfo'): the attempts are the @download-attempts@ setting,
-- five by default.  It is passed over when the file cannot be fetched,
-- when the cache says it has none (a 404 or 410: upstream then tries to
-- upload one, which a substituter here never does, so a cache that would
-- accept the upload is passed over where upstream opens it), or when the
-- file names another store directory.  A refusal of the request (401, 403
-- or 407) fails the fetch, as it does upstream.  The URL of an HTTP cache
-- names the cache alone: a fragment is dropped, as upstream drops it, and a
-- query, which upstream reads as the store's settings, such as its
-- @priority@, is refused, so the cache states its priority in its
-- @nix-cache-info@ ('cacheSite').
--
-- The differences from upstream that remain:
--
-- * Upstream keeps what an HTTP cache's @nix-cache-info@ said in its
--   narinfo cache on disk, and opens the cache from an entry younger than
--   @narinfo-cache-meta-ttl@ (a week) without asking it.  nova-nix has no
--   narinfo cache on disk, so every command fetches the file, and a
--   command that cannot reach the cache drops it, where upstream with a
--   recent entry opens it and then fails its first query.
-- * Upstream opens its substituters in parallel and waits for the longest.
--   Here they are opened one after another, so a command that cannot reach
--   several waits for the attempts of each in turn.
-- * When a request to an HTTP cache fails, a @nix-cache-info@'s included,
--   upstream says @disabling binary cache \'URL\' for 60 seconds@ and fails
--   every request to the cache in that minute with the same error.  Here
--   nothing is said or disabled: a cache that cannot be opened is passed
--   over for the scope, and one that opened and then fails a request is
--   asked again by the next query.
-- * A failed fetch is told in upstream's words, as being unable to
--   download the URL, with the HTTP status and the body upstream shows
--   ('responseFailure'); a failure with no status names the
--   HTTP client's failure where upstream names curl's.
-- * Upstream uploads a @nix-cache-info@ a cache lacks, which a substituter
--   here never does, so a cache that would accept the upload is passed
--   over where upstream opens it.
-- * A query in an HTTP cache's URL is refused, where upstream reads it as
--   the store's settings.
-- * A narinfo is read by nova-cache's parser, and its fields then as
--   upstream's parser reads them, refused in its words
--   ('validateNarInfoFields').  The two parsers differ, in these ways
--   among others.  A narinfo nova-cache's parser refuses (a required
--   field missing, a @FileSize@ or @NarSize@ that is not a number of at
--   most 20 digits), and one whose hash is not spelled @sha256:@ and
--   nix-base32 (upstream reads each of its spellings), is refused as
--   upstream refuses a narinfo its parser cannot read, @NAR info file
--   \'FILE\' is corrupt: @, with nova-nix's reason where upstream gives
--   its parser's and the line it stopped at; one past 'maxNarInfoBody',
--   which upstream reads whatever its size, is refused as exceeding it,
--   named by its file too.  nova-cache's parser reads some narinfos
--   upstream's refuses: it skips a line with no colon, takes the last of
--   a repeated @References@ or @CA@ line, needs no line feed after the
--   last line, reads a @NarSize@ of 0, drops a carriage return that ends
--   a line (which upstream keeps in the value, so that a store path or a
--   hash ending in one is refused), splits @References@ at any white
--   space (upstream at spaces alone, so that it refuses a reference
--   holding a tab), and keeps the first character of a value that no
--   space follows the colon of (upstream drops the character after the
--   colon, whatever it is).  A @Compression@ or @CA@ that does not read
--   fails the path once it is fetched, where upstream's parser refuses
--   the narinfo.  Of several fields that would be refused, the one named
--   is the first nova-cache's parser refuses, if it refuses one, and
--   otherwise the first in the order upstream writes them, where upstream
--   names the first in the file.
-- * On Windows, the reason a cache's file could not be opened or read is
--   GHC's description of the failure ("Nix.FileRead"), where upstream
--   gives the system's message (@Access is denied.@); and a narinfo's
--   store path is read as upstream reads one on a POSIX host
--   ('storePathFromText'), where upstream's Windows build normalises the
--   path by the standard library's lexical rules, does not ask that it be
--   absolute, and names one that is not in the store with backslashes.
-- * A substitution says what upstream's says at its default verbosity
--   (as "Nix.Builder" reports one), and none of its @-v@ or @-vv@ lines:
--   nova-nix's logger has no level below info, so neither upstream's line
--   for each download (@downloading \'URL\'@) nor its line for a
--   substitution that succeeded is said, and a copy's activity reports no
--   progress.
-- * The daemon's @QuerySubstitutablePaths@ asks the caches through the
--   offer a build's query makes ('queryMassQueryWith'), so a path is
--   substitutable only when a cache's narinfo for it validates and is
--   signed by a trusted key or content-addressed, a narinfo no trusted key
--   signed is warned of as in a build, and a cache whose query fails is
--   passed over as in a build.  Upstream's @querySubstitutablePaths@ asks
--   each substituter that wants a mass query @queryValidPaths@, which only
--   checks that a narinfo exists.
--
-- == Cache priority
--
-- Multiple caches can be configured, checked in priority order:
--
-- @
-- substituters = https:\/\/cache.novavero.ai file:\/\/\/srv\/cache
-- trusted-public-keys = cache.novavero.ai-1:... cache.example.org-1:...
-- @
--
-- A cache is asked at the priority its @nix-cache-info@ states
-- (cache.nixos.org states 40), or at upstream's default of 0 when it states
-- none, as upstream reads that file for a cache's priority; caches of equal
-- priority are asked in the order configured.
--
-- Our nova-cache server implements this protocol.  The narinfo format,
-- NAR serialization, signature verification - all handled by the
-- @nova-cache@ library.  This module orchestrates the requests and
-- builds each path's registration, which "Nix.Builder" records.
module Nix.Substituter
  ( -- * Substituting a closure
    SubstResult (..),
    Substitute,
    substitutePath,
    substituteCache,
    substitutePriority,
    substituteSizes,
    CacheMemo (memoPlanned),
    runQueries,
    OpeningScope (..),
    CacheOpenings,
    newCacheOpenings,
    queryReferencesWith,
    queryMassQueryWith,
    queryNextOfferWith,
    queryEach,
    PathLocking (..),
    fetchSubstituteWith,
    goneWarning,

    -- * Cache configuration
    CacheConfig (..),
    RequireSigs (..),
    cacheRequirement,

    -- * Failure classification
    AttemptFailure (..),
    attemptFailureMessage,
    narStreamFailure,
    withXzAttempt,
    catchSync,
    compressedBodyCeiling,
    downloadCapFor,

    -- * Verified NAR bytes
    VerifiedNar,
    verifyNar,
    verifiedNarBytes,
    verifiedNarDigest,

    -- * Pure helpers (exported for testing)
    readHttpCacheInfo,
    maxNarInfoBody,
    readBodyCapped,
    validateNarInfoFields,
    NarInfoAnswer (..),
    judgeNarInfo,
    verifySigs,
    unsignedWarning,
    verifyNarHash,
    verifyNarSize,
    checkStatedAddress,
    checkContentAddress,
    narInfoMatchesPath,
    decompressorFor,
    decompressNar,
    streamingDecompressionSupported,
    withDecompressedSource,
    cappedBodySource,
    materializeNarFromSource,
    consumeNarStream,
    unpackAndVerify,
    clearStaleDestination,
    parseReferences,
    parseDeriver,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (Exception, IOException, SomeException, bracket, catch, catches, onException, throwIO, toException, try)
import Control.Monad (mfilter, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State.Strict (StateT, evalStateT, get, gets, modify')
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as BS
import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Database.SQLite.Simple (SQLError)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Types.Status as HTTP
import Nix.CacheDirectory (CacheInfo (..), CacheOpenFailure (..), MassQuery (..), cacheFilePath, cacheInfoFileName, fileUrlDirectory, openCacheDirectory, readCacheInfo)
import Nix.Compression (NarCompression (..), parseNarCompression)
import Nix.Daemon.Protocol (ContentAddress, ContentAddressMethod (..), Signature, caAlgo, caDigest, caMethod, parseContentAddress, parseSignature, renderContentAddress)
import Nix.Fetch.FileUrl (fragmentStart, queryStart)
import Nix.FileRead (openingFailure, readingFailure)
import Nix.Hash (FileIngestionMethod (..), ModuloHash, moduloHashFinalize, moduloHashInit, moduloHashUpdate)
import Nix.Host (currentHost)
import Nix.Http (AttemptFailure (..), ErrorResponse (..), RetryEffects, TransferError (..), TransferPolicy (..), attemptFailureMessage, catchSync, exceptionMessage, noRetryHint, readBodyCapped, readErrorResponse, responseError, responseFailure, retryTransient, transferFailureHandlers, withTransfer, withUserAgent)
import Nix.Http.Manager (connectionsPerHost, transferManager)
import Nix.Http.Timeout (TransferTimeouts)
import Nix.Key (refusedKeyReport, trustedKeys)
import Nix.Logger (Level (..), Logger (..), logError, logTextAt, logWarning)
import Nix.Realise (Fallback (..), Offer (..))
import Nix.Realise.Ahead (sideBySide)
import Nix.Store (AddressedPath (..), ArchiveEnd (..), CaseSensitivity, NarStreamFailure (..), PathLock, SignatureRequirement (..), Store (..), UpstreamHazard (..), abortNarUnpack, addressMakesPath, addressRegistrable, canonicalizeMetadata, checkNarClaim, finishNarUnpack, isValid, narHashMismatch, narParseRefusal, narSizeMismatch, newNarUnpackSink, notContentAddressed, sinkNarStream, unpackNarEntry, upstreamManagedRefusal, volumeCaseHack, withPathLock)
import Nix.Store.DB (PathRegistration (..), RegistrationTime (..), Ultimate (..))
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.Path (StoreDir, StorePath (spHash, spName), defaultStoreDir, storePathFromBaseName, storePathFromText, storePathHashLen, storePathToFilePath, storePathToText)
import Nix.Store.Tree (clearTree, removeTemporary, removeTree)
import qualified NovaCache.Base32 as Nix32
import qualified NovaCache.Bzip2 as Bzip2
import qualified NovaCache.Hash as Hash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.NarInfo as NarInfo
import qualified NovaCache.Signing as Signing
import qualified NovaCache.Xz as Xz
import qualified NovaCache.Zstd as Zstd
import qualified System.Directory as Dir
import System.IO (IOMode (ReadMode), hClose, openBinaryFile, withBinaryFile)
import System.IO.Error (isDoesNotExistError)

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | Configuration for a binary cache.
data CacheConfig = CacheConfig
  { -- | URL of the cache: the base URL of an HTTP cache (e.g.
    -- @https:\/\/cache.novavero.ai@), whose trailing slashes are dropped
    -- when the cache is opened, as upstream drops them, or the @file:\/\/@
    -- URL of a directory (e.g. @file:\/\/\/srv\/cache@, or
    -- @file:\/\/\/D:\/cache@ on Windows).
    ccUrl :: !Text,
    -- | Trusted public keys (@name:base64key@).  A narinfo is accepted
    -- when ANY of them verifies a signature, matching upstream's flat
    -- @trusted-public-keys@ set: the keys are not bound to a particular
    -- substituter, and one signed by any trusted key is enough.
    ccPublicKeys :: ![Text],
    -- | Files of secret keys whose public keys are trusted beside
    -- 'ccPublicKeys', as bytes, upstream's @secret-key-files@
    -- ('Nix.Key.trustedKeys').
    ccSecretKeyFiles :: ![BS.ByteString],
    -- | Whether a narinfo must be signed by a trusted key, upstream's
    -- @require-sigs@.
    ccRequireSigs :: !RequireSigs
  }
  deriving (Eq, Show)

-- | Where a cache's files are read.
data CacheTransport
  = -- | Over HTTP, below the cache's URL.
    HttpTransport
  | -- | From the directory the cache's @file:\/\/@ URL names.
    DirectoryTransport !FilePath
  deriving (Eq, Show)

-- | A cache as a run asks it: its configuration, the priority it is asked
-- at (lower first) and whether a mass query asks it, which its
-- @nix-cache-info@ states, and where its files are read.  Only opening a
-- cache makes one ('openCache').
data OpenedCache = OpenedCache
  { openedConfig :: !CacheConfig,
    openedPriority :: !Int,
    openedMassQuery :: !MassQuery,
    openedTransport :: !CacheTransport
  }
  deriving (Eq, Show)

-- | Whether a substituted path that is not content-addressed must be
-- signed by a trusted key, as upstream's @require-sigs@ says.
data RequireSigs
  = -- | It must, upstream's default.
    RequireSigs
  | -- | It is taken unsigned.
    AcceptUnsigned
  deriving (Eq, Show)

-- | Result of fetching a path from the cache that offered it
-- ('fetchSubstituteWith'), whose registration was handed to an action
-- that answers @a@ ('underPathLock').
data SubstResult a
  = -- | Verified and unpacked on disk, and the action given ran on the
    -- path's registration while its lock was still held, answering this.
    -- The action records the registration ('Nix.Store.DB.registerPaths')
    -- once what the path references is valid, under the lock, because
    -- the exclusion must last until the row commits: released earlier,
    -- it would let another process meet the unpacked but unregistered
    -- tree and delete it as the row is about to describe it.
    SubstArrived !a
  | -- | The path was already valid under its lock, as another process
    -- registered it while this one waited, so its work is adopted:
    -- nothing was downloaded, nothing touched disk, and no registration
    -- is needed.  The caller treats this as success.
    SubstAlreadyValid
  | -- | The cache no longer holds the path's NAR, which upstream passes
    -- over without failing the substitution (@SubstituteGone@).
    SubstNotFound
  | -- | The cache failed to deliver the path: the download or its
    -- verification.  Upstream's failed substitution.  Or the store is one
    -- upstream Nix's database may also manage, refused before the NAR is
    -- asked for ("Nix.Store.Upstream").
    SubstError !Text
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- ---------------------------------------------------------------------------
-- Main substitution logic
-- ---------------------------------------------------------------------------

-- | A path as one cache offers it: the path, that cache, the narinfo it
-- served for the path, and the caches after it in priority order.  The
-- narinfo validated, describes the path and is trusted ('judgeNarInfo'),
-- and the references realised before the path arrives are the ones it
-- declares.  The constructor is not exported: only the reference queries
-- make one ('queryReferencesWith', 'queryNextOfferWith'), so a fetch
-- is never handed a narinfo that skipped those checks or one checked for
-- another path, and the NAR and the references always come from the same
-- cache, as upstream's substitution goal copies a path from the substituter
-- whose path info it queried.
data Substitute = Substitute !StorePath !OpenedCache !NarInfo.NarInfo ![OpenedCache]
  deriving (Eq, Show)

-- | The path a t'Substitute' fetches.
substitutePath :: Substitute -> StorePath
substitutePath (Substitute sp _ _ _) = sp

-- | How many bytes a t'Substitute' downloads and unpacks, as its narinfo
-- states them: its @FileSize@, none when it states none, and its
-- @NarSize@.
substituteSizes :: Substitute -> (Word64, Word64)
substituteSizes (Substitute _ _ narInfo _) = (maybe 0 fromInteger (NarInfo.niFileSize narInfo), fromInteger (NarInfo.niNarSize narInfo))

-- | The cache a t'Substitute' comes from.
substituteCache :: Substitute -> CacheConfig
substituteCache (Substitute _ cache _ _) = openedConfig cache

-- | The priority the cache a t'Substitute' comes from was asked at, as its
-- @nix-cache-info@ states it.
substitutePriority :: Substitute -> Int
substitutePriority (Substitute _ cache _ _) = openedPriority cache

-- | What the caches have said in one run, and the t'CacheOpenings' where it
-- finds what opening them found.  Each cache that answers about a path is
-- asked once: the narinfo it served, which validated, or 'Nothing' when it
-- does not hold the path.  A query that failed is not remembered, so the
-- next one asks again, but for the one after a plan ('memoPlanned').
-- Upstream's per-store path-info cache keeps the same: the info a
-- substituter returned, a path it lacks included, and never a failure,
-- which is thrown before the cache is written.  Its entries expire after
-- @narinfo-cache-positive-ttl@ and @narinfo-cache-negative-ttl@ (a month
-- and an hour) and are also kept on disk across runs; these last one run,
-- as nothing here expires an entry and a daemon connection that kept them
-- would answer from a cache's old contents.
data CacheMemo = CacheMemo
  { -- | What opening each cache found, which the run shares with every
    -- other run given the same cell.
    memoOpenings :: !CacheOpenings,
    -- | What each cache said about each path, by narinfo URL: a cell, since
    -- the queries made side by side each add to it ('queryEach').
    memoNarInfos :: !(IORef (Map Text (Maybe NarInfo.NarInfo))),
    -- | What a plan made in the run was answered about each path, a failed
    -- query included, which the next 'queryReferencesWith' of the path takes
    -- as its answer.
    memoPlanned :: !(Map StorePath (Offer Substitute))
  }

-- | How long what opening a cache found lasts.
data OpeningScope
  = -- | One run: each run opens the caches it asks, as a caller that makes
    -- a single run needs no cell for.
    OpeningsPerRun
  | -- | Every run given the same cell: the first to ask a cache opens it,
    -- and warns of it if it is passed over, and the others find that
    -- opening.  Upstream opens its substituters once a process, so a
    -- command is one scope, and a daemon connection, which upstream's
    -- daemon serves in a process of its own, is another.
    OpeningsShared !CacheOpenings
  deriving (Eq, Show)

-- | What opening each cache found, by its URL (an HTTP cache's without
-- trailing slashes), for the runs of one scope ('OpeningScope').  Filled
-- by whichever run first asks a cache, and never emptied.  The cell is
-- mutable state at the one boundary where a process's runs meet: a
-- command, or a daemon connection, makes it once and hands it to every
-- run it makes, and everything decided from what it holds ('openingFrom',
-- 'cacheSite') is pure.  The runs that open a cache never overlap: the
-- CLI runs one command's runs in turn, and each daemon connection has a
-- cell of its own and serves one operation at a time.  Fetches made side
-- by side ("Nix.Realise.Ahead") open none.  An opening is made with the
-- cell held, which blocks no other run, and keeps the lookup and the
-- insertion one step.  Of a run's queries made side by side ('queryEach') one
-- opens a cache and the others, which need it open, wait for that.
newtype CacheOpenings = CacheOpenings (MVar (Map Text CacheOpening))
  deriving (Eq)

instance Show CacheOpenings where
  showsPrec _ _ = showString "CacheOpenings"

-- | An empty cell, for a scope that has opened no cache.
newCacheOpenings :: IO CacheOpenings
newCacheOpenings = CacheOpenings <$> newMVar Map.empty

-- | What opening a cache found.
data CacheOpening
  = -- | Where the cache's files are read, the priority it is asked at, and
    -- whether a mass query asks it.
    CacheOpened !CacheTransport !Int !MassQuery
  | -- | The cache is passed over, for the reason a warning gave when it
    -- was opened.
    CacheDropped !Text

-- | One run of queries, which has asked no cache anything and finds what
-- opening them found where the scope says.
runQueries :: OpeningScope -> StateT CacheMemo IO a -> IO a
runQueries scope queries = do
  openings <- case scope of
    OpeningsPerRun -> newCacheOpenings
    OpeningsShared shared -> pure shared
  narInfos <- newIORef Map.empty
  evalStateT queries CacheMemo {memoOpenings = openings, memoNarInfos = narInfos, memoPlanned = Map.empty}

-- | How a fetch comes by the lock of its path: it waits for the lock and lets
-- it go once it has ended, or its caller holds this one until then.
data PathLocking = WaitsForLock | LockHeld !PathLock

-- | Fetch a path from the cache that offered it, as that cache's narinfo
-- describes it, asking no cache anything more: the build's half of a
-- substitution whose reference query already read the narinfo
-- ('queryReferencesWith').  The path is the one the narinfo was checked
-- for, which the t'Substitute' carries, and the caller has made what it
-- references valid first, or the database refuses the registration it
-- makes.
--
-- Upstream's per-path substitution protocol: take the path's exclusive
-- lock FIRST, before any deletion or download, and re-check validity
-- under it, since another process may have registered the path while
-- this one waited, and its finished work must be adopted
-- ('SubstAlreadyValid') rather than deleted and redone.  The lock then
-- holds across the delete, the download, materialization, the on-disk
-- recheck and the action given, which is handed the path's
-- t'PathRegistration' once the path is unpacked and read-only on disk,
-- and records it ('underPathLock', 'SubstArrived').  The NAR request
-- runs under the given retry policy.
--
-- A store upstream Nix's database may also manage is refused
-- ('SubstError') before the lock is taken and before the NAR is asked for
-- ("Nix.Store.Upstream"): the destination is cleared before unpacking,
-- and a path upstream registered has no row here.  A NAR the cache no
-- longer holds is 'SubstNotFound', upstream's @SubstituteGone@, which
-- 'goneWarning' words.  A failure is its own message alone, as upstream's
-- goal reports the error its copy of the path threw, and a synchronous
-- exception is one ('catchSync'), while an asynchronous one propagates: an
-- interrupt mid-download must abort the substitution, never send the path
-- to the next cache and from there to a local build.
fetchSubstituteWith :: PathLocking -> TransferPolicy -> RetryEffects IO -> Store -> Substitute -> (PathRegistration -> IO a) -> IO (SubstResult a)
fetchSubstituteWith locking policy effects store (Substitute sp cache narInfo _) =
  underPathLock locking store sp $
    streamFromCache (Retrying policy effects) store cache sp narInfo
      `catchSync` (pure . SubstError . exceptionMessage)

-- | Upstream's warning of a substitute whose NAR the cache no longer holds
-- ('SubstNotFound'), which its goal passes over as though the cache had
-- never held the path: the file the narinfo names, and for an HTTP cache
-- the cache's URL.
goneWarning :: Substitute -> Text
goneWarning (Substitute _ cache narInfo _) = "file '" <> NarInfo.niUrl narInfo <> "' does not exist in binary cache" <> named
  where
    named = case openedTransport cache of
      HttpTransport -> " '" <> ccUrl (openedConfig cache) <> "'"
      DirectoryTransport _ -> ""

-- | Run a substitution of a path under its lock, and hand the
-- registration of a path that arrived to the action given while the lock
-- is still held, so that the row commits before another process can take
-- the lock.  A store upstream Nix's database may also manage is refused
-- before the lock is taken, and a path valid under the lock is adopted
-- ('SubstAlreadyValid').  A lock taken here is held within one bracket and
-- released on every exit, the action's included.  An exception, an
-- interrupt among them, that comes once the path is unpacked and before its
-- row has committed removes the tree, which no row describes, and goes up
-- even where that fails, which is reported.  Where the path's validity cannot
-- be read the tree stays, for a collection to remove if no row describes it.
underPathLock :: PathLocking -> Store -> StorePath -> IO (SubstResult PathRegistration) -> (PathRegistration -> IO a) -> IO (SubstResult a)
underPathLock locking store sp substituteLocked arrived = do
  refusal <- upstreamManagedRefusal ReplacesUpstreamPaths (stDir store)
  maybe underLock (pure . SubstError) refusal
  where
    underLock = case locking of
      WaitsForLock -> withPathLock (stLogger store) (stDir store) sp (const locked)
      LockHeld _ -> locked
    locked = do
      valid <- isValid store sp
      if valid
        then pure SubstAlreadyValid
        else (substituteLocked >>= traverse arrived) `onException` removeUnregistered
    removeUnregistered = do
      valid <- try (isValid store sp)
      unless (either (const True :: SQLError -> Bool) id valid) (removeTemporary (stLogger store) (storePathToFilePath (stDir store) sp))

-- | What the caches say about a path's references, from the first cache
-- whose narinfo may be used, with the t'Substitute' that fetches the path
-- from that cache.  References arrive before the path that names them
-- ("Nix.Realise"), so this runs ahead of any download, and a narinfo passes
-- the same checks as a substitution before its references are believed.
--
-- The caches are opened first ('openCaches'), and a cache whose
-- @Priority@ does not read fails the query with 'QueryFailed' whatever the
-- fallback.  They are asked in priority order, as upstream's substitution
-- goal asks them, each of those that opened.  One without the path is
-- passed over, and so is one whose narinfo names another path, which
-- upstream takes for one without it, neither with a word; one no trusted
-- key signed is passed over with upstream's warning ('unsignedWarning').
-- A query that fails, once its retries are spent or on a narinfo that
-- does not validate, is reported and the next cache asked, as upstream
-- logs it and asks its next substituter; when it is the last cache's, it
-- ends the scan with 'QueryFailed' under 'NoFallback', as upstream throws
-- it, and under 'BuildFromSource' the path is not offered ('offerFrom').
-- What the scan says, and the warning for a cache passed over, goes to
-- the logger.
--
-- A cache that answered about the path before in this run answers from
-- the run's t'CacheMemo' instead, so a closure requests each narinfo
-- once and a path no cache holds is looked for once; a query that failed
-- is made again.  What a plan of the run was answered about the path is given
-- first, and once ('memoPlanned').
queryReferencesWith :: Logger -> TransferPolicy -> RetryEffects IO -> Fallback -> [CacheConfig] -> StorePath -> StateT CacheMemo IO (Offer Substitute)
queryReferencesWith logger policy effects fallback caches sp = do
  planned <- gets (Map.lookup sp . memoPlanned)
  modify' (\memo -> memo {memoPlanned = Map.delete sp (memoPlanned memo)})
  maybe (queryWith EveryCache logger policy effects fallback caches sp) pure planned

-- | 'queryReferencesWith' as a mass query asks, which of many paths the
-- caches hold: only the caches that state @WantMassQuery: 1@ in their
-- @nix-cache-info@ are asked, as upstream's @querySubstitutablePaths@,
-- which the daemon's operation of that name makes, skips the others.  Every
-- cache is opened all the same, and warned of if it is passed over, as
-- upstream opens its substituters before it asks any.  A build's own
-- queries ask every cache whatever it states.
queryMassQueryWith :: Logger -> TransferPolicy -> RetryEffects IO -> Fallback -> [CacheConfig] -> StorePath -> StateT CacheMemo IO (Offer Substitute)
queryMassQueryWith = queryWith MassQueryCaches

-- | Which of the opened caches a query asks.
data CacheSelection
  = -- | All of them, as a build asks.
    EveryCache
  | -- | Those that want a mass query ('openedMassQuery').
    MassQueryCaches

-- | Whether a query asks an opened cache.
asks :: CacheSelection -> OpenedCache -> Bool
asks selection cache = case selection of
  EveryCache -> True
  MassQueryCaches -> openedMassQuery cache == WantsMassQuery

-- | A query over the caches the selection asks, in priority order.
queryWith :: CacheSelection -> Logger -> TransferPolicy -> RetryEffects IO -> Fallback -> [CacheConfig] -> StorePath -> StateT CacheMemo IO (Offer Substitute)
queryWith selection logger policy effects fallback caches sp = do
  opened <- openCaches logger retry caches
  case opened of
    Left failure -> pure (QueryFailed failure)
    Right usable -> offerFrom logger retry fallback (sortCaches (filter (asks selection) usable)) sp
  where
    retry = Retrying policy effects

-- | 'queryReferencesWith' over the caches after the one a t'Substitute'
-- came from, for a path that substitute did not deliver: upstream's goal
-- moving on to its next substituter.
queryNextOfferWith :: Logger -> TransferPolicy -> RetryEffects IO -> Fallback -> Substitute -> StateT CacheMemo IO (Offer Substitute)
queryNextOfferWith logger policy effects fallback (Substitute sp _ _ later) = offerFrom logger (Retrying policy effects) fallback later sp

-- | Make a query about each of these paths, 'connectionsPerHost' of them at
-- once, and give the answers in the order of the paths.  Once a query has
-- failed no other begins, so a cache that went away is not asked about every
-- path, and the answers leave out only paths after the first that failed.
-- Under 'BuildFromSource' a path whose last cache fails is 'NotOffered', which
-- is no failed query, so the rest are still asked about.  The queries share
-- what the caches said and what opening them found, and leave the answers a
-- plan was given ('memoPlanned') as they are.
queryEach :: (StorePath -> StateT CacheMemo IO (Offer s)) -> [StorePath] -> StateT CacheMemo IO [(StorePath, Offer s)]
queryEach query paths = do
  memo <- get
  liftIO (sideBySide connectionsPerHost (failed . snd) (\path -> (,) path <$> evalStateT (query path) memo) paths)
  where
    failed offer = case offer of
      QueryFailed _ -> True
      Offered _ _ -> False
      NotOffered -> False

-- | The first offer for a path among caches in the order given, as
-- upstream's substitution goal looks for one (@PathSubstitutionGoal::init@
-- in build\/substitution-goal.cc at 2.34.9 and 2.36.0).  A cache whose
-- query fails is passed over, and its failure kept until the next cache
-- is asked, which reports it first, so a later cache may still offer the
-- path.  The failure still kept when the caches run out, the last cache's,
-- ends the query under 'NoFallback', as upstream throws it, and under
-- 'BuildFromSource' is reported and the path not offered.  A failure is
-- reported as an error ('logError') and ends a query as its own message,
-- naming no cache or path its message does not name, as upstream logs and
-- throws the error its query threw.  A trust check that cannot be made
-- ends the query whatever the fallback.
offerFrom :: Logger -> Retrying -> Fallback -> [OpenedCache] -> StorePath -> StateT CacheMemo IO (Offer Substitute)
offerFrom logger retry fallback caches sp = go Nothing caches
  where
    go kept [] = case kept of
      Nothing -> pure NotOffered
      Just failure -> case fallback of
        NoFallback -> pure (QueryFailed failure)
        BuildFromSource -> NotOffered <$ liftIO (reportFailure failure)
    go kept (opened : rest) = do
      liftIO (traverse_ reportFailure kept)
      (errors, answer) <- askCache retry opened sp
      liftIO (traverse_ (logTextAt logger LevelError) errors)
      let next = go Nothing rest
          failed failure = go (Just failure) rest
      case answer of
        NarInfoUsable narInfo -> either failed (pure . Offered (Substitute sp opened narInfo rest)) (parseReferences (NarInfo.niReferences narInfo))
        NarInfoAbsent -> next
        NarInfoPassedOver -> next
        NarInfoUnsigned -> liftIO (logWarning logger (unsignedWarning (openedConfig opened) sp)) >> next
        NarInfoFailed failure -> failed failure
        NarInfoTrustFailed failure -> pure (QueryFailed failure)
    reportFailure = logError logger . TE.encodeUtf8

-- | Upstream's warning of a cache's narinfo that no trusted key signed,
-- the path spelled under the logical store directory.
unsignedWarning :: CacheConfig -> StorePath -> Text
unsignedWarning cache sp =
  "ignoring substitute for '" <> storePathToText defaultStoreDir sp <> "' from '" <> ccUrl cache <> "', as it's not signed by any of the keys in 'trusted-public-keys'"

-- ---------------------------------------------------------------------------
-- Opening caches
-- ---------------------------------------------------------------------------

-- | The caches a run asks, each opened once in the scope the run belongs to
-- ('openCache', 'OpeningScope'): an HTTP cache as upstream opens one, by
-- fetching its @nix-cache-info@ ('readHttpCacheInfo'), with its URL
-- without trailing slashes, and a @file:\/\/@ cache as upstream opens a
-- local binary cache store ('openCacheDirectory').  Each is asked at the
-- priority its @nix-cache-info@ states, or at upstream's default when it
-- states none.  One that cannot be opened is left out after a warning to
-- the logger, as upstream drops a substituter it cannot open.  One whose
-- @Priority@ does not read is the 'Left', as it fails upstream's command,
-- and is opened again by the next query.
openCaches :: Logger -> Retrying -> [CacheConfig] -> StateT CacheMemo IO (Either Text [OpenedCache])
openCaches logger retry caches = do
  openings <- gets memoOpenings
  liftIO (fmap catMaybes . sequenceA <$> traverse (openCache logger retry openings) caches)

-- | One cache, opened in the scope the cell belongs to ('openCaches'):
-- 'Nothing' when it is passed over.  A cache the cell holds is not opened
-- again, so a warning of one passed over is given once, by the run that
-- opened it.  The cell is held across the opening, and the runs that open
-- a cache follow one another, so no run waits for another's retries.  The
-- map put back is forced, as 'modifyMVar' stores it unevaluated, so the cell
-- holds the map and not a chain of insertions.
openCache :: Logger -> Retrying -> CacheOpenings -> CacheConfig -> IO (Either Text (Maybe OpenedCache))
openCache logger retry (CacheOpenings cell) cache = modifyMVar cell $ \found ->
  case Map.lookup key found of
    Just opening -> pure (found, Right (usable opening))
    Nothing -> do
      outcome <- open
      case outcome of
        Left unreadable -> pure (found, Left unreadable)
        Right opening -> do
          traverse_ (logWarning logger) (droppedFor opening)
          let !updated = Map.insert key opening found
          pure (updated, Right (usable opening))
  where
    site = cacheSite (ccUrl cache)
    key = siteKey (ccUrl cache) site
    usable opening = case opening of
      CacheOpened transport priority massQuery -> Just (OpenedCache cache {ccUrl = key} priority massQuery transport)
      CacheDropped _ -> Nothing
    droppedFor opening = case opening of
      CacheOpened {} -> Nothing
      CacheDropped reason -> Just reason
    open = case site of
      CacheUnreadable reason -> pure (Right (CacheDropped reason))
      CacheOverHttp base -> openingFrom HttpTransport . readHttpCacheInfo base <$> fetchCacheInfo retry base
      CacheInDirectory dir -> openingFrom (DirectoryTransport dir) <$> openCacheDirectory (ccUrl cache) dir

-- | What a cache is configured as, read from its URL.
data CacheSite
  = -- | An HTTP cache, by its URL without trailing slashes.
    CacheOverHttp !Text
  | -- | A cache in this directory.
    CacheInDirectory !FilePath
  | -- | A URL that names no cache, and why.
    CacheUnreadable !Text
  deriving (Eq, Show)

-- | The cache a URL names.  A URL of a directory is read, or refused, as
-- 'fileUrlDirectory' reads one.  An HTTP cache's URL has its fragment
-- dropped, as upstream's store reference drops it, so a request is for the
-- cache it names without one.  It is refused when it has a query, which
-- upstream reads as the store's settings (a @priority@ among them), where
-- appending @\/nix-cache-info@ would make it part of the query.  Trailing
-- slashes are dropped from the URL of one that is kept, as upstream drops
-- them.
cacheSite :: Text -> CacheSite
cacheSite url = case fileUrlDirectory "state its priority in its nix-cache-info" (T.unpack url) of
  Just (Left reason) -> CacheUnreadable reason
  Just (Right dir) -> CacheInDirectory dir
  Nothing
    | T.any (== queryStart) unfragmented ->
        CacheUnreadable ("an HTTP cache URL with a query is not read here; name the cache without it, and state its priority in its nix-cache-info: " <> url)
    | otherwise -> CacheOverHttp (T.dropWhileEnd (== '/') unfragmented)
  where
    unfragmented = T.takeWhile (/= fragmentStart) url

-- | The name a cache's opening is kept under: its URL, without the
-- trailing slashes an HTTP cache's has dropped.
siteKey :: Text -> CacheSite -> Text
siteKey url site = case site of
  CacheOverHttp base -> base
  CacheInDirectory _ -> url
  CacheUnreadable _ -> url

-- | What opening a cache found, from what reading its @nix-cache-info@
-- said ('readCacheInfo', 'readHttpCacheInfo'): a cache that cannot be
-- opened is dropped, with the reason a warning gives, and one whose
-- @Priority@ does not read is the 'Left', which fails the query.
openingFrom :: CacheTransport -> Either CacheOpenFailure CacheInfo -> Either Text CacheOpening
openingFrom transport info = case info of
  Left (CachePriorityInvalid message) -> Left message
  Left (CacheUnopenable message) -> Right (CacheDropped message)
  Right found -> Right (CacheOpened transport (fromMaybe defaultCachePriority (ciPriority found)) (ciMassQuery found))

-- | A @nix-cache-info@ request to an HTTP cache, under the substitution's
-- retry policy: the file's bytes, none when the cache does not hold it, or
-- why the request failed.
fetchCacheInfo :: Retrying -> Text -> IO (Either AttemptFailure (Maybe BS.ByteString))
fetchCacheInfo (Retrying policy effects) base =
  retryTransient policy effects (readHttpFile (tpTimeouts policy) OnlyNotFoundIsAbsence base (T.pack cacheInfoFileName) cappedBody)
  where
    cappedBody body = do
      capped <- readBodyCapped maxNarInfoBody body
      pure (maybe (Left (FatalFailure ("nix-cache-info body of '" <> base <> "' exceeds " <> T.pack (show maxNarInfoBody) <> " bytes"))) Right capped)

-- | What an HTTP cache's @nix-cache-info@ request ('fetchCacheInfo') says
-- of opening the cache, named by its URL: what the file states, read as
-- 'readCacheInfo' reads a directory's; for a cache that has none, that it
-- does not appear to be a binary cache, as upstream says of one it cannot
-- upload the file to; and for a request that failed, the failure's own
-- message.
readHttpCacheInfo :: Text -> Either AttemptFailure (Maybe BS.ByteString) -> Either CacheOpenFailure CacheInfo
readHttpCacheInfo url fetched = case fetched of
  Left failure -> Left (CacheUnopenable (attemptFailureMessage failure))
  Right Nothing -> Left (CacheUnopenable ("'" <> url <> "' does not appear to be a binary cache"))
  Right (Just contents) -> readCacheInfo url contents

-- | The priority a cache is asked at when its @nix-cache-info@ states none:
-- upstream's default for every store's @priority@ setting, which that
-- file's field replaces.
defaultCachePriority :: Int
defaultCachePriority = 0

-- | Sort caches by priority, lower first, and those of one priority in the
-- order given, as upstream sorts its substituters.
sortCaches :: [OpenedCache] -> [OpenedCache]
sortCaches = sortBy (comparing openedPriority)

-- | The retry policy and its effects, carried to every request one
-- substitution makes.
data Retrying = Retrying !TransferPolicy !(RetryEffects IO)

-- | The timeouts every request under the policy carried waits by.
retryTimeouts :: Retrying -> TransferTimeouts
retryTimeouts (Retrying policy _) = tpTimeouts policy

-- | Run one request's attempt under the carried policy when its cache is
-- served over HTTP.  A directory's file is read once, as upstream retries
-- downloads alone.
attemptOn :: Retrying -> OpenedCache -> IO (Either AttemptFailure a) -> IO (Either AttemptFailure a)
attemptOn (Retrying policy effects) cache attempt = case openedTransport cache of
  HttpTransport -> retryTransient policy effects attempt
  DirectoryTransport _ -> attempt

-- | Stream a path's NAR from the cache whose narinfo is given
-- ('streamWithRetry').  Unsupported compression rejects before the
-- download: the value is known from the narinfo, and a multi-hundred-MB
-- download that can only fail in decompression is pure waste.  It is
-- still a failed substitute, as upstream's decompressor fails one.  The
-- strict 'decompressorFor' encodes the same support set; the suite pins
-- their agreement.
streamFromCache :: Retrying -> Store -> OpenedCache -> StorePath -> NarInfo.NarInfo -> IO (SubstResult PathRegistration)
streamFromCache retry store cache sp narInfo =
  case streamingDecompressionSupported (NarInfo.niCompression narInfo) of
    Left err -> pure (SubstError err)
    Right () -> streamWithRetry retry store cache sp narInfo

-- | One cache's narinfo for a path, judged before anything is downloaded.
data NarInfoAnswer
  = -- | A narinfo for the path that validates and is trusted: signed by a
    -- trusted key, content-addressed, or under @require-sigs@ off.
    NarInfoUsable !NarInfo.NarInfo
  | -- | The cache does not hold the path.
    NarInfoAbsent
  | -- | A narinfo naming another path, which upstream reads as the path
    -- not being in that cache, and passes over without a word.
    NarInfoPassedOver
  | -- | A narinfo no trusted key signed, which upstream warns of and
    -- passes over ('unsignedWarning').
    NarInfoUnsigned
  | -- | The query failed: the transfer once its retries are spent, or a
    -- body that does not parse or validate.
    NarInfoFailed !Text
  | -- | The narinfo's trust cannot be decided: a trusted key or a secret
    -- key file that does not read, or a content address that makes no
    -- path.  Upstream decides trust outside the try that takes a failed
    -- query for the cache's, so this ends the substitution whatever
    -- @fallback@ says, in the words of the failure alone, which name no
    -- cache.
    NarInfoTrustFailed !Text
  deriving (Eq, Show)

-- | One cache's narinfo for a path, judged ('judgeNarInfo') under what
-- the cache's settings ask of it ('cacheRequirement'), with the lines
-- upstream prints at its error level as it judges one: from the
-- t'CacheMemo' when the run has had it from that cache, and otherwise
-- fetched under the substitution's retry policy and remembered unless the
-- query failed.  A narinfo whose fields do not validate is a failed query,
-- as upstream's parser throws on one.
askCache :: Retrying -> OpenedCache -> StorePath -> StateT CacheMemo IO ([Text], NarInfoAnswer)
askCache retry opened sp = do
  narInfos <- gets memoNarInfos
  liftIO $ do
    remembered <- Map.lookup url <$> readIORef narInfos
    case remembered of
      Just held -> heldAnswer held
      Nothing -> do
        fetched <- fetchNarInfo retry opened narInfoFile
        case fetched of
          Left failure -> pure ([], NarInfoFailed failure)
          Right held -> do
            when (isRight (traverse_ (validateNarInfoFields narInfoFile) held)) $
              atomicModifyIORef' narInfos (\others -> (Map.insert url held others, ()))
            heldAnswer held
  where
    cache = openedConfig opened
    narInfoFile = narInfoFileName sp
    url = ccUrl cache <> "/" <> narInfoFile
    heldAnswer = maybe (pure ([], NarInfoAbsent)) (\narInfo -> (\required -> judgeNarInfo required sp narInfo) <$> cacheRequirement cache)

-- | A narinfo request under the substitution's retry policy: what the cache
-- holds, or why the query failed.
fetchNarInfo :: Retrying -> OpenedCache -> Text -> IO (Either Text (Maybe NarInfo.NarInfo))
fetchNarInfo retry cache file =
  (first attemptFailureMessage <$> attemptOn retry cache (fetchNarInfoOnce (retryTimeouts retry) cache file))
    `catchSync` (pure . Left . exceptionMessage)

-- | Whether a served narinfo may be used, decided from the narinfo and
-- what the cache's settings ask of it ('cacheRequirement'), in upstream's
-- order, with the lines upstream prints at its error level as it decides.
-- The fields are read first, as upstream's narinfo parser reads them
-- ('validateNarInfoFields'), and what is judged is the narinfo they are
-- read into.  It must then describe the requested path: a misconfigured
-- or hostile cache could return a validly signed narinfo for a different
-- path under this hash's URL.  Last comes its trust, as
-- upstream's store decides whether a path it copies in is trusted: under
-- @require-sigs@ off every narinfo is; otherwise the trusted keys must
-- read, and then a narinfo whose content address and references make its
-- path is trusted unsigned, its tree held to that address once it is
-- fetched ('checkRegistrableAddress'); an address that makes another path
-- is warned of at the error level ('notContentAddressed') and the narinfo
-- needs a signature, as one with no address does, and is refused once it
-- is fetched however it is trusted; and an address that makes no path, or
-- keys that do not read, fail the trust check in upstream's words
-- ('NarInfoTrustFailed').  A narinfo needing a signature is used when one
-- of the keys verifies one of its signatures.
-- A @CA@ that does not parse is no address here, and fails the path once
-- it is fetched.
judgeNarInfo :: Either Text SignatureRequirement -> StorePath -> NarInfo.NarInfo -> ([Text], NarInfoAnswer)
judgeNarInfo required sp served = either (\err -> ([], NarInfoFailed err)) judged (validateNarInfoFields (narInfoFileName sp) served)
  where
    judged narInfo
      | not (narInfoMatchesPath sp narInfo) = ([], NarInfoPassedOver)
      | otherwise = case required of
          Left err -> ([], NarInfoTrustFailed err)
          Right SignaturesNotRequired -> ([], NarInfoUsable narInfo)
          Right (RequireSignature keys) -> case statedAddress of
            Just MakesItsPath -> ([], NarInfoUsable narInfo)
            Just (MakesNoPath refusal) -> ([], NarInfoTrustFailed refusal)
            Just MakesAnotherPath -> ([notContentAddressed sp], signedBy keys)
            Nothing -> ([], signedBy keys)
      where
        statedAddress = do
          spelled <- NarInfo.niCA narInfo
          address <- either (const Nothing) Just (parseContentAddress spelled)
          refs <- either (const Nothing) Just (parseReferences (NarInfo.niReferences narInfo))
          pure (addressMakesPath sp refs address)
        signedBy keys
          | verifySigs keys narInfo = NarInfoUsable narInfo
          | otherwise = NarInfoUnsigned

-- | What a cache's narinfos are held to, as its settings ask
-- ('judgeNarInfo'): nothing under @require-sigs@ off, and otherwise a
-- signature by one of the keys it trusts ('Nix.Key.trustedKeys'), read
-- each time it is asked, as a key file may change between two
-- substitutions.  A trusted key or a secret key file that does not read
-- is the failure the substitution ends with, upstream's report of it
-- ('refusedKeyReport') read as UTF-8, as its words and a trusted key's
-- spelling are.
cacheRequirement :: CacheConfig -> IO (Either Text SignatureRequirement)
cacheRequirement cache = case ccRequireSigs cache of
  AcceptUnsigned -> pure (Right SignaturesNotRequired)
  RequireSigs -> bimap (TE.decodeUtf8Lenient . refusedKeyReport) RequireSignature <$> trustedKeys (map TE.encodeUtf8 (ccPublicKeys cache)) (ccSecretKeyFiles cache)

-- | A narinfo's fields read as upstream's parser reads them, before
-- anything consumes them: above all before 'verifySigs' builds the signed
-- fingerprint from them, delimited text (semicolons between fields,
-- commas between references) that only well-formed fields may be spliced
-- into.  The fields are read in the order upstream writes them, so the
-- narinfo of a cache that lays one out as upstream does is refused for
-- the field upstream's parser stops at.  The store path is read as
-- upstream reads a full path ('storePathFromText'); each reference, and
-- the deriver unless it is @unknown-deriver@, as a store path's base name
-- ('storePathFromBaseName'); and each @Sig@ line as a signature
-- ('narInfoSignatures'): each is refused in upstream's words, which name
-- no file.  A store path that names a derivation is read as any other.
-- A hash must be spelled as nova-cache reads one (@sha256:@ and
-- nix-base32), and a size must not be negative, or the narinfo is refused
-- as its file, named as given, being corrupt ('narInfoCorrupt'), with
-- nova-nix's reason.  The narinfo given back spells its store path as
-- upstream prints the path it read.
validateNarInfoFields :: Text -> NarInfo.NarInfo -> Either Text NarInfo.NarInfo
validateNarInfoFields file narInfo = do
  path <- storePathFromText defaultStoreDir (NarInfo.niStorePath narInfo)
  traverse_ (hashField "FileHash") (NarInfo.niFileHash narInfo)
  traverse_ (sizeField "FileSize") (NarInfo.niFileSize narInfo)
  hashField "NarHash" (NarInfo.niNarHash narInfo)
  sizeField "NarSize" (NarInfo.niNarSize narInfo)
  traverse_ storePathFromBaseName (NarInfo.niReferences narInfo)
  traverse_ storePathFromBaseName (mfilter (/= unknownDeriverSentinel) (NarInfo.niDeriver narInfo))
  _ <- narInfoSignatures narInfo
  pure narInfo {NarInfo.niStorePath = storePathToText defaultStoreDir path}
  where
    hashField field declared = case Hash.parseNixHash declared of
      Left err -> Left (narInfoCorrupt file (field <> " '" <> declared <> "' does not parse: " <> T.pack err))
      Right _ -> Right ()
    sizeField field declared
      | declared < 0 = Left (narInfoCorrupt file ("negative " <> field <> " " <> T.pack (show declared)))
      | otherwise = Right ()

-- | The file a cache holds a path's narinfo in, which upstream names a
-- narinfo by: the path's hash and @.narinfo@.
narInfoFileName :: StorePath -> Text
narInfoFileName sp = spHash sp <> narInfoExtension

-- | What a narinfo's file name ends in.
narInfoExtension :: Text
narInfoExtension = ".narinfo"

-- | Upstream's refusal of a narinfo that does not read, named by its file:
-- @NAR info file \'FILE\' is corrupt: @ and the reason.  The reason is
-- nova-nix's, where upstream gives its parser's and the line it stopped
-- at.
narInfoCorrupt :: Text -> Text -> Text
narInfoCorrupt file reason = "NAR info file '" <> file <> "' is corrupt: " <> reason

-- | NAR bytes that passed 'verifyNar': they hash to the narinfo's
-- NarHash and count its NarSize, with the content address the narinfo
-- states, which the unpacked tree is held to ('checkRegistrableAddress').
-- The constructor is not exported, so 'verifyNar' is the only way to
-- obtain one and 'unpackVerifiedNar', the strict pipeline's unpack sink,
-- cannot be reached with bytes that skipped the check:
-- verify-then-unpack is a type, not a statement order.  The decoded
-- digest rides along because registration records its canonical spelling
-- and the on-disk recheck compares against it, so neither re-parses the
-- narinfo's NarHash.
-- Only the strict pipeline can carry this: the streaming pipeline
-- writes to disk before the hash can be known (upstream's ordering)
-- and relies on its cleanup contract instead
-- ('materializeNarFromSource').
data VerifiedNar = VerifiedNar !BS.ByteString !Hash.NixHash !(Maybe Text)
  deriving (Eq, Show)

-- | The verified bytes.
verifiedNarBytes :: VerifiedNar -> BS.ByteString
verifiedNarBytes (VerifiedNar bytes _ _) = bytes

-- | The digest the verified bytes hash to, decoded from the narinfo's
-- NarHash.
verifiedNarDigest :: VerifiedNar -> Hash.NixHash
verifiedNarDigest (VerifiedNar _ digest _) = digest

-- | The content address the narinfo states, if it states one.
verifiedNarAddress :: VerifiedNar -> Maybe Text
verifiedNarAddress (VerifiedNar _ _ address) = address

-- | The only constructor of a t'VerifiedNar': the hash check, then the
-- size check, with the decoded declared digest carried out.  The NAR
-- hash is the content-addressed integrity contract; a signature only
-- attests to the narinfo, not the body, and a narinfo taken unsigned
-- attests to nothing, so network corruption or a compromised cache is
-- caught here, before the bytes are trusted.
verifyNar :: NarInfo.NarInfo -> BS.ByteString -> Either Text VerifiedNar
verifyNar narInfo rawNar = do
  declared <- verifyNarHash narInfo rawNar
  verifyNarSize narInfo rawNar
  pure (VerifiedNar rawNar declared (NarInfo.niCA narInfo))

-- | Verify the NAR hash and size, deserialize, unpack to the store, and
-- set permissions: 'verifyNar', then 'unpackVerifiedNar'.  The path's
-- registration is handed to the action given, under the path's lock, to
-- record; no database write happens here (see 'SubstArrived').  The
-- strict counterpart of the streaming pipeline, kept as its differential
-- oracle: the suite materializes the same NAR through both and requires
-- identical trees.
unpackAndVerify :: Store -> StorePath -> NarInfo.NarInfo -> BS.ByteString -> (PathRegistration -> IO a) -> IO (SubstResult a)
unpackAndVerify store sp narInfo rawNar arrived =
  -- Narinfo metadata is parsed before any disk write: a malformed
  -- narinfo must not leave an unpacked-but-unregistered path behind.
  case verifiedInputs of
    Left err -> pure (SubstError err)
    Right (verified, refs, deriver, signatures) -> unpackVerifiedNar store sp verified refs deriver signatures arrived
  where
    verifiedInputs = do
      verified <- verifyNar narInfo rawNar
      refs <- parseReferences (NarInfo.niReferences narInfo)
      deriver <- parseDeriver (stDir store) (NarInfo.niDeriver narInfo)
      signatures <- narInfoSignatures narInfo
      pure (verified, refs, deriver, signatures)

-- | The strict pipeline's unpack sink: deserialize a t'VerifiedNar',
-- materialize it at the store path, seal it read-only, and recheck the
-- tree on disk against the carried digest before building its
-- registration from the references, deriver and signatures.  Follows
-- the same per-path lock protocol as the live pipeline
-- ('underPathLock'): the lock is taken before the stale destination is
-- cleared, validity re-checks under it, and the action given is handed
-- the registration before it is released.  A store upstream Nix's
-- database may also manage is refused before the lock, as the live
-- pipeline refuses it.
unpackVerifiedNar :: Store -> StorePath -> VerifiedNar -> [StorePath] -> Maybe Text -> Set Signature -> (PathRegistration -> IO a) -> IO (SubstResult a)
unpackVerifiedNar store sp verified refs deriver sigs arrived =
  case NAR.deserialise (verifiedNarBytes verified) of
    Left err -> pure (SubstError (narParseRefusal "NAR deserialisation failed: " err))
    Right narEntry -> underPathLock WaitsForLock store sp (unpackLocked narEntry) arrived
  where
    digest = verifiedNarDigest verified
    destPath = storePathToFilePath (stDir store) sp
    unpackLocked narEntry = do
      unpackResult <-
        fmap
          Right
          ( do
              clearStaleDestination (stLogger store) destPath
              unpackNarEntry (stCaseSensitivity store) destPath narEntry
          )
          `catchSync` (pure . Left)
      case (unpackResult :: Either SomeException (Either Text ())) of
        Left err -> pure (SubstError ("unpack failed: " <> exceptionMessage err))
        Right (Left err) -> pure (SubstError ("unpack failed: " <> err))
        Right (Right ()) -> do
          canonicalizeMetadata destPath
          -- A path registered valid must match its recorded hash ON
          -- DISK, not merely in the verified bytes: any divergence
          -- the filesystem introduced between the NAR and the
          -- materialized tree (name folding, link replication) must
          -- surface here, before the row exists.  A mismatching tree
          -- is removed: left in place it would be adopted by
          -- existence checks at this path.
          onDisk <- ExecBit.serialiseFromPath (volumeCaseHack (stCaseSensitivity store)) destPath
          addressed <-
            if Hash.hashBytes (NAR.serialise onDisk) /= digest
              then pure (Left ("unpacked tree does not reproduce the declared NAR hash at " <> T.pack destPath))
              else checkRegistrableAddress store sp refs destPath (verifiedNarAddress verified)
          case addressed of
            Left err -> do
              removeTree destPath
              pure (SubstError err)
            Right address ->
              pure $
                SubstArrived
                  PathRegistration
                    { prPath = sp,
                      -- The canonical spelling of the verified digest,
                      -- so the DB converges on one hash spelling
                      -- regardless of the cache's.
                      prNarHash = Hash.formatNixHash digest,
                      -- The verified actual byte count (equal to the
                      -- declared NarSize per 'verifyNarSize'), with no
                      -- Integer conversion that could wrap.
                      prNarSize = BS.length (verifiedNarBytes verified),
                      prDeriver = deriver,
                      prReferences = refs,
                      prUltimate = NotUltimate,
                      prSignatures = sigs,
                      prContentAddress = address,
                      prRegistrationTime = RegisteredNow
                    }

-- | Hold a substituted tree to the content address its narinfo states, as
-- upstream's store holds a path it adds once the NAR's hash and size are
-- checked: the tree is hashed as the address's method reads it, its NAR,
-- or for a flat or text address the bytes of the regular file it must
-- be, modulo the path's hash part, and refused in upstream's words when
-- that differs.  A narinfo that states no address holds the tree to its
-- NarHash alone, as upstream's does.  The address the tree was held to,
-- if any, is the one its registration records.
checkStatedAddress :: NAR.CaseHack -> StoreDir -> StorePath -> FilePath -> Maybe Text -> IO (Either Text (Maybe ContentAddress))
checkStatedAddress caseHack dir sp destPath stated = case stated of
  Nothing -> pure (Right Nothing)
  Just spelled -> case parseContentAddress spelled of
    Left err -> pure (Left ("narinfo CA '" <> spelled <> "' does not parse: " <> err))
    Right address -> (Just address <$) <$> checkContentAddress caseHack dir sp destPath address

-- | What a substituted tree must pass before its path is registered with
-- the content address its narinfo states: the tree is held to the address
-- ('checkStatedAddress'), and the address, stated with the references
-- given, must make the path, as upstream's store checks as it registers a
-- path ('addressRegistrable').  That holds whether or not a signature
-- vouched for the narinfo, so a narinfo taken unsigned, or signed for an
-- address that makes another path, is refused here and nothing is
-- registered.  The address the registration records, if any.
checkRegistrableAddress :: Store -> StorePath -> [StorePath] -> FilePath -> Maybe Text -> IO (Either Text (Maybe ContentAddress))
checkRegistrableAddress store sp refs destPath stated = do
  held <- checkStatedAddress (volumeCaseHack (stCaseSensitivity store)) (stDir store) sp destPath stated
  case held of
    Right (Just address) -> (Just address <$) <$> addressRegistrable (stLogger store) sp refs address
    other -> pure other

-- | Hold the tree at a path to a content address, as upstream's store
-- holds a path it adds once the NAR's hash and size are checked: the tree
-- is hashed as the address's method reads it, its NAR, or for a flat or
-- text address the bytes of the regular file it must be, modulo the
-- path's hash part, and refused in upstream's words when that differs,
-- the path spelled under the store directory given.
checkContentAddress :: NAR.CaseHack -> StoreDir -> StorePath -> FilePath -> ContentAddress -> IO (Either Text ())
checkContentAddress caseHack dir sp destPath address = case moduloHashInit (caAlgo address) (TE.encodeUtf8 (spHash sp)) of
  Nothing -> pure (Left ("content address '" <> renderContentAddress address <> "' names an algorithm nova-nix cannot hash with"))
  Just start -> (>>= compared) <$> treeDigest caseHack (caMethod address) start destPath
  where
    compared got
      | got == caDigest address = Right ()
      | otherwise =
          Left
            ( "ca hash mismatch importing path '"
                <> storePathToText dir sp
                <> "';\n  specified: "
                <> caAlgo address
                <> ":"
                <> Nix32.encode (caDigest address)
                <> "\n  got:       "
                <> caAlgo address
                <> ":"
                <> Nix32.encode got
            )

-- | A tree's digest modulo a hash part as a content address's method
-- reads the tree: its NAR, or the bytes of the regular file a flat or
-- text address names.
treeDigest :: NAR.CaseHack -> ContentAddressMethod -> ModuloHash -> FilePath -> IO (Either Text BS.ByteString)
treeDigest caseHack method start path = case method of
  FixedMethod NarIngestion -> Right <$> ExecBit.withNarSource caseHack path (absorb start)
  FixedMethod FlatIngestion -> fileDigest
  TextMethod -> fileDigest
  where
    absorb !state pull = do
      chunk <- pull
      if BS.null chunk then pure (moduloHashFinalize state) else absorb (moduloHashUpdate state chunk) pull
    fileDigest = do
      link <- Dir.pathIsSymbolicLink path
      regular <- if link then pure False else Dir.doesFileExist path
      if regular
        then Right <$> withBinaryFile path ReadMode (\handle -> absorb start (BS.hGetSome handle fileReadChunkBytes))
        else pure (Left ("'" <> T.pack path <> "' is not a regular file, which its flat content address names"))

-- | How many bytes of a file 'treeDigest' reads at a time.
fileReadChunkBytes :: Int
fileReadChunkBytes = 64 * 1024

-- | Verify that the downloaded NAR bytes hash to the narinfo's declared
-- NarHash, returning the decoded digest on success so registration can
-- record its canonical spelling.  Compares decoded hash bytes; the
-- declared NarHash parses only as @sha256:@ and nix-base32
-- (@parseNixHash@).
verifyNarHash :: NarInfo.NarInfo -> BS.ByteString -> Either Text Hash.NixHash
verifyNarHash narInfo rawNar =
  case Hash.parseNixHash (NarInfo.niNarHash narInfo) of
    Left err -> Left ("invalid narinfo NarHash: " <> T.pack err)
    Right declared
      | declared == actual -> Right declared
      | otherwise -> Left (narHashMismatch (NarInfo.niStorePath narInfo) declared actual)
  where
    actual = Hash.hashBytes rawNar

-- | Verify that the downloaded NAR's byte count equals the narinfo's
-- declared NarSize.  The hash check pins the content, but the size is a
-- separate claim that flows into the store DB (and from there into
-- re-pushed narinfos), so a wrong declaration must be rejected rather
-- than recorded.
verifyNarSize :: NarInfo.NarInfo -> BS.ByteString -> Either Text ()
verifyNarSize narInfo rawNar
  | toInteger (BS.length rawNar) == NarInfo.niNarSize narInfo = Right ()
  | otherwise = Left (narSizeMismatch (NarInfo.niStorePath narInfo) (NarInfo.niNarSize narInfo) (toInteger (BS.length rawNar)))

-- | Whether a served narinfo describes the requested path: the hash and
-- name components of its declared StorePath must equal the requested
-- path's, as upstream Nix holds one.  Only the base name is compared;
-- 'validateNarInfoFields', which 'judgeNarInfo' runs first, holds the
-- StorePath to the canonical store directory.
narInfoMatchesPath :: StorePath -> NarInfo.NarInfo -> Bool
narInfoMatchesPath sp narInfo =
  storePathBaseOf (NarInfo.niStorePath narInfo) == Just (spHash sp, spName sp)

-- | The hash and the name of a full store path's base name, if well-formed
-- (@\<hash\>-\<name\>@ with a hash of the expected length).
storePathBaseOf :: Text -> Maybe (Text, Text)
storePathBaseOf path =
  let base = T.takeWhileEnd (\c -> c /= '/' && c /= '\\') path
      (hashPart, rest) = T.splitAt storePathHashLen base
   in case T.stripPrefix "-" rest of
        Just name | T.length hashPart == storePathHashLen -> Just (hashPart, name)
        _ -> Nothing

-- ---------------------------------------------------------------------------
-- Reading a cache's files
-- ---------------------------------------------------------------------------

-- | Cap on a narinfo response body, and on a @nix-cache-info@ one,
-- mirroring nova-cache's server-side @maxNarInfoBodySize@ - the server
-- bounds what it reads, and the client bounds what any cache in its list
-- can make it buffer.  Both are small key-value text; 4 MB is far beyond
-- any real one.
maxNarInfoBody :: Int
maxNarInfoBody = 4 * 1024 * 1024

-- | Which answers to a request for a file of an HTTP cache say the cache
-- does not hold it.
data AbsenceRule
  = -- | A 404 or 410, and a 403 as well, as a narinfo or a NAR is read: an S3
    -- bucket that cannot be listed answers a missing key with 403, which
    -- upstream's HTTP store reads as the file not being there.  A 401 or
    -- 407, which need credentials the request lacked, fail it.
    ForbiddenIsAbsence
  | -- | A 404 or 410 alone, and a 403, 401 or 407 fails the request, as
    -- upstream's HTTP store reads a cache's @nix-cache-info@.
    OnlyNotFoundIsAbsence
  deriving (Eq, Show)

-- | Read one file of a cache, named relative to it, the consumer given
-- the file's bytes as a chunk source: @Right Nothing@ when the cache does
-- not hold the file.
--
-- Over HTTP, that is an answer that says so ('readHttpFile' under
-- 'ForbiddenIsAbsence').  From a directory, it is the file not existing, as
-- upstream's local binary cache store reads one.  A name the cache cannot
-- hold ('cacheFilePath'), and any other failure to read the file or to
-- write what it carries, fails, and is never retried ('attemptOn'): a
-- file that cannot be opened, or whose read fails, in upstream's words
-- ("Nix.FileRead"), and any other failure, a write's among them, as
-- 'exceptionMessage' words it.
readCacheFile :: TransferTimeouts -> OpenedCache -> Text -> (IO BS.ByteString -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure (Maybe a))
readCacheFile timeouts cache file consume = case openedTransport cache of
  HttpTransport -> readHttpFile timeouts ForbiddenIsAbsence (ccUrl (openedConfig cache)) file consume
  DirectoryTransport dir -> either (pure . Left . FatalFailure) fromFile (cacheFilePath dir file)
  where
    -- Only the open's does-not-exist is the cache lacking the file: one
    -- raised while the consumer writes is a failure like any other.  A
    -- read that fails ends the stream ('StreamAbort'), as a chunk source
    -- has no channel for a failure.
    fromFile path =
      tryAttempt (bracket (tryOpen (openBinaryFile path ReadMode)) (traverse_ hClose) (either (unopened path) (readOpened path)))
        `catch` otherFailure
    tryOpen :: IO a -> IO (Either IOException a)
    tryOpen = try
    unopened path err
      | isDoesNotExistError err = pure (Right Nothing)
      | otherwise = Left . FatalFailure . TE.decodeUtf8Lenient <$> openingFailure currentHost (spelled path) (Dir.doesDirectoryExist path) err
    readOpened path fileHandle = fmap Just <$> consume (BS.hGetSome fileHandle fileReadChunkBytes `catch` (throwIO . StreamAbort . TE.decodeUtf8Lenient . readingFailure currentHost (spelled path)))
    spelled = TE.encodeUtf8 . T.pack
    otherFailure :: IOException -> IO (Either AttemptFailure b)
    otherFailure err = pure (Left (FatalFailure (exceptionMessage (toException err))))

-- | Read one file of an HTTP cache, below its URL, the consumer given the
-- body as a chunk source.  A file the cache does not hold is
-- @Right Nothing@, which a 404 or 410 says (a 'NotFound'), the cache
-- saying so and not a failure to retry: upstream's transfer layer does not
-- retry it.  The rule given says whether a 403 ('Forbidden') says it too.
-- Any other status is a failure, retried when upstream retries it, and the
-- transfer layer classifies what the request throws
-- ('transferFailureHandlers').  The manager for the proxy variables the
-- environment holds and the timeouts given serves every request
-- ('transferManager'), for its routing, its connection pooling and
-- keep-alive, and its timeouts.
readHttpFile :: TransferTimeouts -> AbsenceRule -> Text -> Text -> (IO BS.ByteString -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure (Maybe a))
readHttpFile timeouts rule base file consume = overHttp `catches` transferFailureHandlers url
  where
    url = base <> "/" <> file
    overHttp = do
      manager <- transferManager timeouts
      request <- withUserAgent <$> HTTP.parseRequest (T.unpack url)
      withTransfer request manager $ \response ->
        if HTTP.responseStatus response == HTTP.status200
          then fmap Just <$> consume (HTTP.responseBody response)
          else unserved <$> readErrorResponse response
    unserved response = case (responseError (erStatus response) (erBody response), rule) of
      (NotFound, _) -> Right Nothing
      (Forbidden, ForbiddenIsAbsence) -> Right Nothing
      (Forbidden, OnlyNotFoundIsAbsence) -> Left (responseFailure url response)
      (Unauthorized, _) -> Left (responseFailure url response)
      (Misc, _) -> Left (responseFailure url response)
      (Transient, _) -> Left (responseFailure url response)

-- | One narinfo request, of the file given: @Right Nothing@ when the cache
-- does not hold it ('readCacheFile').  A narinfo that arrived whole and
-- does not parse is the cache's bytes and fails at once, as the file
-- being corrupt ('narInfoCorrupt'), and so does one that overruns
-- 'maxNarInfoBody', named by its file, which upstream reads whatever its
-- size.
fetchNarInfoOnce :: TransferTimeouts -> OpenedCache -> Text -> IO (Either AttemptFailure (Maybe NarInfo.NarInfo))
fetchNarInfoOnce timeouts cache file = readCacheFile timeouts cache file $ \body -> do
  capped <- readBodyCapped maxNarInfoBody body
  pure $ case capped of
    Nothing ->
      Left (FatalFailure ("NAR info file '" <> file <> "' exceeds " <> T.pack (show maxNarInfoBody) <> " bytes"))
    -- Lenient decode: the body is cache-controlled bytes, and a stray
    -- invalid UTF-8 sequence must surface as a narinfo parse error, not
    -- an impure UnicodeException (the push side decodes the same way).
    Just bytes -> first (FatalFailure . narInfoCorrupt file . T.pack) (NarInfo.parseNarInfo (TE.decodeUtf8Lenient bytes))

-- | Stream one substitution end to end, each attempt under the
-- substitution's retry policy where the cache is served over HTTP
-- ('fetchSubstituteWith', 'attemptOn').
--
-- By the time this runs the narinfo has already been fetched and judged
-- ('judgeNarInfo'), so the cache claims to hold this path.  Failures
-- carry their own retry class: a 'TransientFailure' - transport
-- errors, torn or truncated transfers, a status upstream retries,
-- anything a fresh attempt could plausibly complete - consumes retry
-- budget with upstream's backoff, while a 'FatalFailure' - a completed
-- transfer that verifies wrong, a body past its ceiling, a
-- status upstream never retries, a write the disk refused - ends the
-- attempt at once: retrying a deterministic failure only delays the
-- outcome.  Every attempt starts from a clean slate
-- ('streamNarIntoStore' clears the destination first, and every
-- failure path, exceptions included, removes what it wrote), so a retry
-- restarts the NAR from its first byte, where upstream resumes from the
-- written offset when the server accepts ranges and otherwise retries
-- only a transfer that wrote nothing yet.  A NAR the narinfo named and
-- the cache does not hold ('readCacheFile') is gone: one request, as
-- upstream's @SubstituteGone@, and then a miss the cache scan passes over
-- once it is warned of ('goneWarning'), because upstream's substitution
-- goal treats a gone substitute like one that never existed rather than as
-- a failure.  A narinfo the cache does not hold is a miss handled earlier
-- in 'askCache' and never reaches here.
streamWithRetry :: Retrying -> Store -> OpenedCache -> StorePath -> NarInfo.NarInfo -> IO (SubstResult PathRegistration)
streamWithRetry retry store cache sp narInfo = do
  outcome <- attemptOn retry cache (streamNarIntoStore (retryTimeouts retry) cache store sp narInfo)
  case outcome of
    Right (Just registration) -> pure (SubstArrived registration)
    Right Nothing -> pure SubstNotFound
    Left failure -> pure (SubstError (attemptFailureMessage failure))

-- | Thrown inside the streaming pipeline where a chunk convention has
-- no error channel (the capped body source); converted back to the
-- pipeline's 'Left' at the attempt boundary in 'streamNarIntoStore'.
newtype StreamAbort = StreamAbort Text
  deriving (Show)

instance Exception StreamAbort

-- | Convert a t'StreamAbort' one attempt throws into the pipeline's
-- failure channel, so the retry budget governs it and the caller's
-- cleanup contract holds on every exit.  A body past its ceiling is the
-- cache misdeclaring, not a hiccup, as the cap derives from the
-- NarSize.  What the transport throws, 'readCacheFile' classifies, and
-- nothing else is caught, so an interrupt is never spent as retry budget.
tryAttempt :: IO (Either AttemptFailure a) -> IO (Either AttemptFailure a)
tryAttempt action = action `catch` \(StreamAbort msg) -> pure (Left (FatalFailure msg))

-- | One streaming substitution attempt: download, decompress, hash,
-- parse, and materialize in a single bounded pass, then verify.
-- Memory is bounded by the decoder's buffers and the parser's
-- structural-string cap, never by archive or file size.
--
-- Disk writes begin before the NAR hash can be known - the price of
-- never holding the archive, and exactly upstream's ordering - so
-- every failure path, exceptions included, removes the tree it wrote
-- ('materializeNarFromSource' owns that contract; 'readCacheFile' and
-- 'tryAttempt' classify what escapes it).  The narinfo metadata
-- registration needs (declared hash, references, deriver, signatures)
-- still parses BEFORE the first byte downloads: a malformed narinfo must
-- not leave an unpacked-but-unregistered path behind.  'Nothing' when the
-- cache no longer holds the NAR ('streamWithRetry').
streamNarIntoStore :: TransferTimeouts -> OpenedCache -> Store -> StorePath -> NarInfo.NarInfo -> IO (Either AttemptFailure (Maybe PathRegistration))
streamNarIntoStore timeouts cache store sp narInfo = case preflight of
  Left err -> pure (Left (FatalFailure err))
  Right (declaredDigest, refs, deriver, signatures, downloadCap) -> do
    clearStaleDestination (stLogger store) (storePathToFilePath (stDir store) sp)
    tryAttempt $
      readCacheFile timeouts cache (NarInfo.niUrl narInfo) $ \body -> do
        source <- cappedBodySource downloadCap body
        materializeNarFromSource store sp narInfo declaredDigest refs deriver signatures source
  where
    preflight = do
      declaredDigest <- case Hash.parseNixHash (NarInfo.niNarHash narInfo) of
        Left err -> Left ("invalid narinfo NarHash: " <> T.pack err)
        Right digest -> Right digest
      refs <- parseReferences (NarInfo.niReferences narInfo)
      deriver <- parseDeriver (stDir store) (NarInfo.niDeriver narInfo)
      signatures <- narInfoSignatures narInfo
      downloadCap <- downloadCapFor narInfo
      pure (declaredDigest, refs, deriver, signatures, downloadCap)

-- | The byte cap on the compressed NAR body: the 'compressedBodyCeiling'
-- of the narinfo's NarSize.  The Ed25519 fingerprint covers StorePath,
-- NarHash, NarSize and references, so where a signature vouches for the
-- narinfo no field it does not cover moves the cap, and a cache cannot
-- buy a larger download than the signer vouched for.  A narinfo taken
-- unsigned, because its content address makes its path or
-- @require-sigs@ is off, states the size on the cache's word alone, so
-- the cache sets the cap there, and the NAR is held to the size it
-- states ('consumeNarStream').
--
-- FileSize takes no part.  Upstream reads it only for progress and
-- download statistics (@build\/substitution-goal.cc@ and @misc.cc@ at
-- 2.35.4, @build\/substitution-goal.cc@ and @store-api.cc@ at 2.24.9) and
-- checks a substituted NAR against NarHash and NarSize alone, as
-- 'consumeNarStream' does.  A cache that names a NAR by its NarHash, as
-- cache.nixos.org names its zstd NARs, serves one file for every store
-- path with the same NAR, and an upload that compresses that NAR again
-- replaces the file whose FileSize and FileHash an earlier narinfo
-- records.
downloadCapFor :: NarInfo.NarInfo -> Either Text Int
downloadCapFor narInfo
  | narSize < 0 || narSize > toInteger (maxBound :: Int) =
      Left ("narinfo declares an unusable NAR size: " <> T.pack (show narSize))
  | otherwise =
      Right (fromInteger (min (compressedBodyCeiling narSize) (toInteger (maxBound :: Int))))
  where
    narSize = NarInfo.niNarSize narInfo

-- | The most a compressed NAR body may legitimately exceed its NarSize
-- by: xz and zstd expand incompressible input by well under one
-- percent of framing overhead, so a 1/64 (~1.6%) margin plus a fixed
-- floor for small NARs is generous for any real codec, while a body
-- orders of magnitude larger is refused.
compressedBodyCeiling :: Integer -> Integer
compressedBodyCeiling narSize =
  narSize + max compressionOverheadFloorBytes (narSize `div` compressionOverheadDivisor)

-- | Fixed overhead floor for small NARs, where framing dominates.
compressionOverheadFloorBytes :: Integer
compressionOverheadFloorBytes = 64 * 1024

-- | Proportional overhead margin: 1/64 of the NarSize.
compressionOverheadDivisor :: Integer
compressionOverheadDivisor = 64

-- | Materialize a NAR from a compressed chunk source into the store
-- path: decompress, hash, parse, and unpack in one pass, then verify
-- the tree on disk and build its registration, with the declared hash,
-- references, deriver and signatures read from the narinfo before the
-- download.  The post-download half of 'streamNarIntoStore', taking a
-- plain chunk source so the failure contract is testable without HTTP.
--
-- The cleanup contract: every failing exit - the pipeline's 'Left',
-- a verification mismatch, or an exception (asynchronous included) -
-- removes the destination tree, so no partial or unverified tree ever
-- survives at the store path.
materializeNarFromSource :: Store -> StorePath -> NarInfo.NarInfo -> Hash.NixHash -> [StorePath] -> Maybe Text -> Set Signature -> IO BS.ByteString -> IO (Either AttemptFailure PathRegistration)
materializeNarFromSource store sp narInfo declaredDigest refs deriver signatures source =
  materialize `onException` removeTree destPath
  where
    destPath = storePathToFilePath (stDir store) sp
    materialize = do
      streamed <-
        withDecompressedSource (NarInfo.niNarSize narInfo) (NarInfo.niCompression narInfo) source $
          consumeNarStream (stCaseSensitivity store) destPath narInfo declaredDigest
      case streamed of
        Left err -> do
          removeTree destPath
          pure (Left err)
        Right narByteCount -> do
          canonicalizeMetadata destPath
          -- A path registered valid must match its recorded hash ON
          -- DISK, not merely in the streamed bytes: any divergence the
          -- filesystem introduced between the NAR and the materialized
          -- tree must surface here, before the row exists.  The recheck
          -- streams too, so its memory does not scale with the path.
          -- Through 'ExecBit', not nova-cache's walk directly: on Windows
          -- the sink writes the exec bit to a stream that walk cannot see,
          -- and a verifier reading the flag back out of the file extension
          -- would reject exactly the paths this representation exists for.
          -- On Unix it is still the streaming hash.
          onDiskDigest <- ExecBit.narHashOfPath (volumeCaseHack (stCaseSensitivity store)) destPath
          addressed <-
            if onDiskDigest /= declaredDigest
              then pure (Left ("unpacked tree does not reproduce the declared NAR hash at " <> T.pack destPath))
              else checkRegistrableAddress store sp refs destPath (NarInfo.niCA narInfo)
          case addressed of
            Left err -> do
              removeTree destPath
              pure (Left (FatalFailure err))
            Right address ->
              pure $
                Right
                  PathRegistration
                    { prPath = sp,
                      -- The canonical spelling of the verified digest,
                      -- so the DB converges on one hash spelling
                      -- regardless of the cache's.
                      prNarHash = Hash.formatNixHash declaredDigest,
                      prNarSize = narByteCount,
                      prDeriver = deriver,
                      prReferences = refs,
                      prUltimate = NotUltimate,
                      prSignatures = signatures,
                      prContentAddress = address,
                      prRegistrationTime = RegisteredNow
                    }

-- | Drive the decompressed chunk source through incremental hashing,
-- the streaming NAR parser, and the store's streaming unpack sink,
-- returning the verified NAR byte count.  The archive ends at its root
-- node's close and the source after it is left unread, as upstream's
-- import of a substituted NAR stops reading there.  The hash context
-- and the count fold over exactly the bytes the parser consumes, so
-- NarHash and NarSize are held to the archive the tree was built from,
-- as upstream holds them.  The sensitivity is the destination volume's,
-- 'stCaseSensitivity' when the destination is a store path.
consumeNarStream :: CaseSensitivity -> FilePath -> NarInfo.NarInfo -> Hash.NixHash -> IO BS.ByteString -> IO (Either AttemptFailure Int)
consumeNarStream sensitivity destPath narInfo declaredDigest narSource = do
  sink <- newNarUnpackSink sensitivity destPath
  streamed <- sinkNarStream AtRootClose sink narSource
  case streamed of
    Left failure -> pure (Left (narStreamFailure failure))
    Right (digest, narBytes) -> case checkNarClaim (NarInfo.niStorePath narInfo) declaredDigest (NarInfo.niNarSize narInfo) digest (toInteger narBytes) of
      -- The archive completed, so it arrived whole: a hash or a size
      -- that still disagrees is the narinfo misdeclaring or the bytes
      -- corrupt, neither of which a retry changes.
      Left refusal -> do
        abortNarUnpack sink
        pure (Left (FatalFailure refusal))
      Right () -> do
        finished <- finishNarUnpack sink
        pure (either (Left . FatalFailure) (const (Right narBytes)) finished)

-- | Why a streamed NAR stopped, as the attempt's failure.  A name or
-- shape the store refuses, and a symlink target the parser refuses, are
-- properties of the archive, not of this transfer, so no retry can change
-- them.  A truncated body and a torn transfer parse-fail the same way as
-- any other malformed archive, so such a parse failure spends the retry
-- budget.
narStreamFailure :: NarStreamFailure -> AttemptFailure
narStreamFailure failure = case failure of
  NarStreamRefused err -> FatalFailure err
  NarStreamMalformed err ->
    let refusal = narParseRefusal "NAR stream parse failed: " err
     in case err of
          NAR.NarInvalidSymlinkTarget _ -> FatalFailure refusal
          NAR.NarMalformed _ -> TransientFailure noRetryHint refusal

-- | Stream a chunk source, an HTTP response body or a file, bounded by
-- the download cap, which 'downloadCapFor' derives from the NarSize
-- alone - 'readBodyCapped'\'s discipline without the buffering.
-- Exceeding the cap throws t'StreamAbort'; the attempt boundary converts
-- it back to the pipeline's error channel.
cappedBodySource :: Int -> IO BS.ByteString -> IO (IO BS.ByteString)
cappedBodySource cap reader = do
  countRef <- newIORef 0
  pure $ do
    chunk <- reader
    consumed <- readIORef countRef
    let total = consumed + BS.length chunk
    if total > cap
      then throwIO (StreamAbort ("NAR body exceeds its download ceiling (" <> T.pack (show cap) <> " bytes)"))
      else do
        writeIORef countRef total
        pure chunk

-- | Whether the streaming pipeline can decompress a narinfo
-- @Compression@ value, decided from the value alone so unsupported
-- compression rejects before any download.  Both this and the strict
-- 'decompressorFor' dispatch through 'parseNarCompression', so the
-- support set exists exactly once.
streamingDecompressionSupported :: Text -> Either Text ()
streamingDecompressionSupported = void . parseNarCompression

-- | Run a consumer over the decompressed view of a chunk source:
-- identity for 'CompressionNone', nova-cache's bounded decoders for
-- 'CompressionXz', 'CompressionZstd', and 'CompressionBzip2' (output
-- capped at the declared NarSize; thrown codec errors convert to the
-- pipeline's error channel here, carrying their retry class from
-- 'xzFailure', 'zstdFailure', and 'bzip2Failure').
withDecompressedSource :: Integer -> Text -> IO BS.ByteString -> (IO BS.ByteString -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure a)
withDecompressedSource declaredNarSize compression source consume =
  case parseNarCompression compression of
    Left err -> pure (Left (FatalFailure err))
    Right CompressionNone -> consume source
    Right CompressionXz -> case xzLimitsFor declaredNarSize of
      Left err -> pure (Left (FatalFailure err))
      Right limits -> withXzAttempt limits source consume
    Right CompressionZstd -> case zstdLimitsFor declaredNarSize of
      Left err -> pure (Left (FatalFailure err))
      Right limits ->
        Zstd.withZstdSource limits source consume
          `catch` \zstdErr -> pure (Left (zstdFailure zstdErr))
    Right CompressionBzip2 -> case bzip2LimitsFor declaredNarSize of
      Left err -> pure (Left (FatalFailure err))
      Right limits ->
        Bzip2.withBzip2Source limits source consume
          `catch` \bzip2Err -> pure (Left (bzip2Failure bzip2Err))

-- | Run a consumer over the xz-decompressed view of a chunk source
-- ('Xz.withXzSource'), a decoder failure ending the attempt with its
-- class ('xzFailure') where the decoder throws it.  A failure of the
-- compressed source itself passes through as it was thrown.
withXzAttempt :: Xz.XzLimits -> IO BS.ByteString -> (IO BS.ByteString -> IO (Either AttemptFailure a)) -> IO (Either AttemptFailure a)
withXzAttempt limits source consume =
  Xz.withXzSource limits source consume `catch` (pure . Left . xzFailure)

-- | Classify a decoder failure: a stream error is how truncation and
-- torn transfers surface, so it retries; output or memory past the
-- declared bounds is the served object misdeclaring - deterministic.
xzFailure :: Xz.XzError -> AttemptFailure
xzFailure xzErr = case xzErr of
  Xz.XzStreamError _ -> TransientFailure noRetryHint rendered
  Xz.XzOutputOverBound _ -> FatalFailure rendered
  Xz.XzMemoryOverBound _ -> FatalFailure rendered
  where
    rendered = renderXzError xzErr

-- | 'xzFailure'\'s zstd counterpart, under the same taxonomy.
zstdFailure :: Zstd.ZstdError -> AttemptFailure
zstdFailure zstdErr = case zstdErr of
  Zstd.ZstdStreamError _ -> TransientFailure noRetryHint rendered
  Zstd.ZstdOutputOverBound _ -> FatalFailure rendered
  where
    rendered = renderZstdError zstdErr

-- | 'xzFailure'\'s bzip2 counterpart, under the same taxonomy.
bzip2Failure :: Bzip2.Bzip2Error -> AttemptFailure
bzip2Failure bzip2Err = case bzip2Err of
  Bzip2.Bzip2StreamError _ -> TransientFailure noRetryHint rendered
  Bzip2.Bzip2OutputOverBound _ -> FatalFailure rendered
  where
    rendered = renderBzip2Error bzip2Err

-- ---------------------------------------------------------------------------
-- Pure helpers
-- ---------------------------------------------------------------------------

-- | The signatures a narinfo carries, which a substituted path is
-- registered with, as upstream registers the path info it copied.  Each
-- @Sig@ line is read as a signature, as upstream's narinfo parser reads
-- it (@NarInfo::NarInfo@ in nar-info.cc at 2.36.0), and the first that
-- does not read refuses the narinfo in upstream's words
-- ('parseSignature').
narInfoSignatures :: NarInfo.NarInfo -> Either Text (Set Signature)
narInfoSignatures = fmap Set.fromList . traverse (parseSignature . TE.encodeUtf8) . NarInfo.niSigs

-- | Whether one of the keys given verifies one of a narinfo's
-- signatures, as upstream checks a signature with the trusted key its
-- name names.
verifySigs :: [Signing.PublicKey] -> NarInfo.NarInfo -> Bool
verifySigs keys narInfo = any (\key -> any (Signing.verify key narInfo) (NarInfo.niSigs narInfo)) keys

-- | The whole-buffer decompressor for a narinfo @Compression@ value,
-- decided from the narinfo's declared values alone so unsupported
-- compression rejects before any download.  'CompressionNone' is
-- identity; 'CompressionXz' (cache.nixos.org's format),
-- 'CompressionZstd' (the modern caches'), and 'CompressionBzip2' (the
-- historical caches', and what an absent field means) decompress
-- bounded by the declared NarSize, a claim the caller validates before
-- resolving the decompressor.  The resolved function runs in IO
-- because the zstd and bzip2 decoders are IO-native (see
-- 'NovaCache.Zstd' and 'NovaCache.Bzip2'); the strict shape follows its
-- codecs.  Dispatches through 'parseNarCompression' like the streaming
-- path, so the support set exists exactly once.
decompressorFor :: Integer -> Text -> Either Text (BS.ByteString -> IO (Either Text BS.ByteString))
decompressorFor declaredNarSize compression = do
  kind <- parseNarCompression compression
  case kind of
    CompressionNone -> Right (pure . Right)
    CompressionXz -> do
      limits <- xzLimitsFor declaredNarSize
      Right (pure . either (Left . renderXzError) Right . Xz.decompress limits)
    CompressionZstd -> do
      limits <- zstdLimitsFor declaredNarSize
      Right (fmap (either (Left . renderZstdError) Right) . Zstd.decompress limits)
    CompressionBzip2 -> do
      limits <- bzip2LimitsFor declaredNarSize
      Right (fmap (either (Left . renderBzip2Error) Right) . Bzip2.decompress limits)

-- | Decompress NAR data based on the compression type from narinfo,
-- bounded by the declared NarSize.  Support is decided by
-- 'decompressorFor'; this applies the result.
decompressNar :: Integer -> Text -> BS.ByteString -> IO (Either Text BS.ByteString)
decompressNar declaredNarSize compression narData =
  case decompressorFor declaredNarSize compression of
    Left err -> pure (Left err)
    Right decompress -> decompress narData

-- | The bounds for one xz decode: output capped at the narinfo's
-- declared NarSize, decoder memory at nova-cache's default, so a
-- hostile stream can expand to neither more output nor more decoder
-- state than the narinfo promised.  Narinfo validation upstream
-- already rejected a negative size; the guard keeps the function
-- total for direct callers, and a size past Word64 cannot name a
-- real NAR.
xzLimitsFor :: Integer -> Either Text Xz.XzLimits
xzLimitsFor declaredNarSize
  | declaredNarSize < 0 || declaredNarSize > toInteger (maxBound :: Word64) =
      Left ("xz decompression bound out of range: " <> T.pack (show declaredNarSize))
  | otherwise =
      Right
        Xz.XzLimits
          { Xz.xzMaxOutputBytes = fromInteger declaredNarSize,
            Xz.xzMaxDecoderMemoryBytes = Xz.defaultXzDecoderMemoryBytes
          }

-- | One 'Xz.XzError' in the register the other substitution errors use.
renderXzError :: Xz.XzError -> Text
renderXzError xzErr = case xzErr of
  Xz.XzStreamError msg -> "xz stream error: " <> T.pack msg
  Xz.XzOutputOverBound bound ->
    "xz output exceeds the declared NarSize (" <> T.pack (show bound) <> " bytes)"
  Xz.XzMemoryOverBound bound ->
    "xz decoder memory over its cap (" <> T.pack (show bound) <> " bytes)"

-- | The bounds for one zstd decode: output capped at the narinfo's
-- declared NarSize; decoder state rides libzstd's built-in window
-- limit (see 'NovaCache.Zstd').  The same totality guard as
-- 'xzLimitsFor'.
zstdLimitsFor :: Integer -> Either Text Zstd.ZstdLimits
zstdLimitsFor declaredNarSize
  | declaredNarSize < 0 || declaredNarSize > toInteger (maxBound :: Word64) =
      Left ("zstd decompression bound out of range: " <> T.pack (show declaredNarSize))
  | otherwise = Right Zstd.ZstdLimits {Zstd.zstdMaxOutputBytes = fromInteger declaredNarSize}

-- | One 'Zstd.ZstdError' in the register the other substitution
-- errors use.
renderZstdError :: Zstd.ZstdError -> Text
renderZstdError zstdErr = case zstdErr of
  Zstd.ZstdStreamError msg -> "zstd stream error: " <> T.pack msg
  Zstd.ZstdOutputOverBound bound ->
    "zstd output exceeds the declared NarSize (" <> T.pack (show bound) <> " bytes)"

-- | The bounds for one bzip2 decode: output capped at the narinfo's
-- declared NarSize.  There is no decoder-memory knob to set - bzip2
-- carries no attacker-chosen dictionary size, so decoder state is a
-- small constant of the format (see 'NovaCache.Bzip2').  The same
-- totality guard as 'xzLimitsFor'.
bzip2LimitsFor :: Integer -> Either Text Bzip2.Bzip2Limits
bzip2LimitsFor declaredNarSize
  | declaredNarSize < 0 || declaredNarSize > toInteger (maxBound :: Word64) =
      Left ("bzip2 decompression bound out of range: " <> T.pack (show declaredNarSize))
  | otherwise = Right Bzip2.Bzip2Limits {Bzip2.bzip2MaxOutputBytes = fromInteger declaredNarSize}

-- | One 'Bzip2.Bzip2Error' in the register the other substitution
-- errors use.
renderBzip2Error :: Bzip2.Bzip2Error -> Text
renderBzip2Error bzip2Err = case bzip2Err of
  Bzip2.Bzip2StreamError msg -> "bzip2 stream error: " <> T.pack msg
  Bzip2.Bzip2OutputOverBound bound ->
    "bzip2 output exceeds the declared NarSize (" <> T.pack (show bound) <> " bytes)"

-- | Parse narinfo references (store path basenames, e.g.
-- @abc...-glibc-2.40@) into StorePaths.  A malformed token is an error,
-- in upstream's words for a store path that does not read
-- ('storePathFromBaseName'), as its narinfo parser reads each reference,
-- not filtered: silently dropping a reference registers the path with a
-- hole in its closure, which re-push then publishes as a signed narinfo
-- missing runtime deps, and GC reads as permission to delete them.
parseReferences :: [Text] -> Either Text [StorePath]
parseReferences = traverse storePathFromBaseName

-- | The sentinel upstream caches emit for a path whose deriver is unknown.
unknownDeriverSentinel :: Text
unknownDeriverSentinel = "unknown-deriver"

-- | Parse a narinfo Deriver - a store path basename on the wire, or the
-- @unknown-deriver@ sentinel - into the full path text the store DB
-- records (the form "Nix.Push" parses back with 'Nix.Store.Path.parseStorePath').
-- One that does not read is refused in upstream's words for a store path
-- that does not read ('storePathFromBaseName'), as its narinfo parser
-- reads the deriver.
parseDeriver :: StoreDir -> Maybe Text -> Either Text (Maybe Text)
parseDeriver _ Nothing = Right Nothing
parseDeriver storeDir (Just txt)
  | txt == unknownDeriverSentinel = Right Nothing
  | otherwise = Just . T.pack . storePathToFilePath storeDir <$> storePathFromBaseName txt

-- ---------------------------------------------------------------------------
-- NAR unpacking
-- ---------------------------------------------------------------------------

-- | Remove a leftover destination tree before unpacking.  A crash (or a
-- failed registration) between 'canonicalizeMetadata' here and the
-- caller's 'Nix.Store.DB.registerPaths' leaves a read-only, unregistered
-- tree; unpacking over it would then fail with permission-denied on every
-- retry, permanently wedging substitution of that path.  'clearTree'
-- removes a read-only tree and accepts a missing path, and moves aside a
-- tree some node of which a build account made and the service cannot
-- delete, so the fresh unpack always starts from a clean slate.
-- Substitution callers reach this only holding the path's exclusive
-- lock ('underPathLock', 'unpackVerifiedNar'): unlocked, this deletion is
-- exactly the race that lets one process remove a tree another just
-- registered.
clearStaleDestination :: Logger -> FilePath -> IO ()
clearStaleDestination = clearTree
