{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A command's store reached through a daemon in upstream's worker
-- protocol: the operations of a t'Nix.Store.Ops.StoreOps' over a client
-- session ("Nix.Daemon.Client"), on a Unix socket or on Windows a named
-- pipe ("Nix.Daemon.Dial").  A command's connection is opened at the
-- first operation that needs one and closed when the command is done with
-- the store, and a command that asks nothing of the store never connects.
--
-- == Where paths live
--
-- Paths go on the wire under @\/nix\/store@, the directory every path is
-- computed under, while the files of the store are read from the
-- directory the command was given ('dscFileDir'): evaluation reads a
-- tree the daemon holds there, and a copy of a path evaluation named is
-- sent from there.  A command that evaluates over this store gives its
-- evaluation session the same directory.
--
-- == Adds
--
-- A daemon's client cannot write the store's directory, so evaluation
-- hands each tree it writes to the store as it makes it
-- ('Nix.Store.Ops.AddedAsMade'), sent as upstream's client sends it
-- ('evalWriteRequest').  What evaluation only named is sent when the
-- command adds what evaluation made ('soAddEvalObjects'): each copy of a
-- path, then each derivation after every derivation and source it refers
-- to ('derivationAddOrder'), a daemon needing each reference valid first.
-- A path the daemon answers is held to the path evaluation computed.  A
-- file system object a command adds ('soAddSource') is read by the client,
-- which asks the daemon whether it holds the path the object's content
-- address makes and, when it does not, sends its NAR with what its path
-- claims, as upstream's client adds one.  An add the daemon refuses, a
-- tree given as its NAR ('soAddSourceTree') and the derivation of an
-- input trust has the daemon fetch among them, is refused with the lines
-- of context its error carries as traces
-- ("Nix.Store.Refusal"), which upstream's client prints above the
-- message: the line that names a derivation the daemon's store checked
-- and refused is one.
--
-- == Temporary roots
--
-- A connection's temporary roots end with it.  The daemon roots each path
-- it adds for the connection.  The client roots a path before it asks the
-- daemon whether it holds the path where it then relies on the answer
-- without sending the path, so a collection between the question and the
-- use cannot remove it: each source and derivation an add considers
-- ('soAddEvalObjects'), each fetched path evaluation adopts ('moHold'),
-- and each path whose record or files a push or trust relies on (see
-- below).  The other queries ('sqValidPaths', 'sqReferences', 'sqValidDerivers') root
-- nothing, and the path a pinned fetch names is taken as held on an
-- unrooted answer of 'sqValidPaths', as upstream's early exit for a
-- pinned fetch takes it.  Nor does the question an add of a file system
-- object asks ('soAddSource'), as upstream's client's does not: the path
-- it is asked of is not used again when the daemon holds it.
--
-- == Builds
--
-- A build asks the daemon to build each derivation's named outputs, and a
-- check to build a derivation again under the check mode for the outputs
-- it names, as upstream's client asks.  What a build would take is asked
-- as @QueryMissing@, which the daemon works out from its own store and
-- caches, and which fails for a daemon too old to speak it
-- ('Nix.Daemon.Client.queryMissing').  What the daemon says while it
-- works reaches the command's logger as the calls the local store makes
-- for the same work ('Nix.Daemon.Client.relayMessage'), and any activity
-- a failed operation leaves open is stopped when it ends.  A build the
-- daemon fails stops with the daemon's message and status; from protocol
-- 1.26 on the status is not sent and reads as 1, as upstream's client
-- reads it.  A read-only evaluation's realisation substitutes in the
-- daemon, as upstream's does through its daemon.  A path is made valid
-- by asking the daemon to ensure it, as upstream's client asks
-- (@RemoteBuilder::ensurePath@ in remote-store.cc at 2.36.0), which
-- roots it for the connection, and one the daemon cannot make valid
-- stops as a failed build does.
--
-- == Push and trust
--
-- A push ('withDaemonPushSource') asks the daemon what it records of each
-- path, what a t'PushedPath' holds of it, and reads the path's files
-- from 'dscFileDir', as upstream's client of a daemon on the same machine
-- reads them: the daemon is asked what it records of the path, never for
-- its NAR.  Trust ('withDaemonFixedOutputs') has the daemon fetch each
-- input a builtin fetches, by adding its derivation and building it, and
-- substitute every other input, with what it references, by building its
-- path; the files of an input the daemon holds are read from
-- 'dscFileDir'.  Each path whose record or files a push or trust relies
-- on is rooted for the connection before the daemon is asked about it, so
-- a collection cannot remove it between the answer and the read of its
-- files.  The list a push of every path starts from is not rooted, so a
-- path collected between the listing and its read fails the push.
--
-- A daemon's result for a substitution does not tell a download that
-- failed from a path no substituter offers, nor a reference whose download
-- failed from one no substituter offers.  Through a daemon an input whose
-- download failed, or whose references' download failed, is therefore left
-- unread and the report names it as not read, where a store opened
-- directly stops the command; every other outcome matches.
--
-- == Collection
--
-- A command collects garbage ('withDaemonCollector') by asking the daemon
-- to delete every path no root keeps, or the paths it names, as upstream's
-- client asks, and is answered the paths the daemon deleted and the bytes
-- it freed.  A dry run asks for the paths no root keeps, and then for what
-- the daemon records of each, since the answer to the first has no sizes.
-- A daemon that would delete files to answer, as Lix's and an older one of
-- upstream's do, is not asked.  A command optimises the store by asking the
-- daemon to, as upstream's client asks.  The daemon's progress lines reach
-- the command's logger.
--
-- == Out-links
--
-- The client makes a build's result link itself, in the directory the
-- command runs in, and the daemon roots it: the path is rooted for the
-- connection before the link is looked at, and the link's absolute spelling
-- is recorded as an indirect root once it exists, as upstream's client
-- roots one.
--
-- == Settings
--
-- After the handshake the client sends the settings 'dscSettings' holds,
-- as upstream's client does, unless the daemon grants
-- 'Nix.Daemon.Protocol.featureDisableSetOptions'.  They carry the
-- configuration's keep-failed, fallback and cores, and as overrides the
-- store settings a source set that the configuration reads
-- ('clientSettings').
--
-- == Failures
--
-- An operation the daemon refuses fails with the daemon's message, as
-- upstream's client throws it, and the connection goes on.  A connection
-- that cannot be opened, in its connecting, its handshake or its
-- settings, fails the operation that tried with the reason, and every
-- operation after with upstream's words for it ('previouslyFailedText'),
-- without trying again.  A connection that breaks, or that an upload
-- breaks by failing to read a local file, fails the operation that found
-- it and is closed; the next operation opens a new one, which holds none
-- of the old one's temporary roots.
module Nix.Daemon.ClientStore
  ( -- * Where the daemon is
    DaemonAddress (..),
    daemonAddressPath,
    daemonStoreName,
    Connector,
    dialDaemon,

    -- * A connection's session
    DaemonSession,
    withDaemonSession,
    daemonOperation,
    DaemonOpFailure (..),
    opFailureRefusal,
    opFailureText,

    -- * The store
    DaemonStoreConfig (..),
    withDaemonStore,
    withDaemonPushSource,
    withDaemonFixedOutputs,
    Collector (..),
    withDaemonCollector,
    clientSettings,

    -- * What is sent
    evalWriteRequest,
    derivationAddOrder,
    textMethod,
    narMethod,
    flatMethod,

    -- * What is said of a failure
    openFailureText,
    previouslyFailedText,
  )
where

import Control.Concurrent.MVar (MVar, newMVar, putMVar, swapMVar, takeMVar)
import Control.Exception (Handler (..), IOException, bracket, catches, displayException, finally, mask, onException, try)
import Control.Monad (unless, when)
import Control.Monad.Except (ExceptT (..), liftEither, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (bimap, first)
import Data.Bool (bool)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit)
import Data.Either (lefts)
import Data.Foldable (for_, traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Config (AssignedSettings, NixConfig (..), storeSettingOverrides)
import Nix.Daemon.Client
  ( ClientFailure (..),
    ClientSession,
    ClientT,
    Relay,
    addIndirectRoot,
    addTempRoot,
    addToStore,
    addToStoreNar,
    agreedVersion,
    buildPaths,
    buildPathsWithResults,
    collectGarbage,
    continueSession,
    daemonInfo,
    ensurePath,
    findRoots,
    isValidPath,
    newRelay,
    offeredVersion,
    openSession,
    optimiseStore,
    queryAllValidPaths,
    queryMissing,
    queryPathInfo,
    queryValidDerivers,
    queryValidPaths,
    relayMessage,
    setOptions,
    stopOpenActivities,
  )
import Nix.Daemon.Connection (Transport)
import qualified Nix.Daemon.Dial as Dial
import Nix.Daemon.Ops (AddToStoreRequest (..), CheckSigs (..), ClientSettings (..), GCRequest (..), Repair (..), Substitute (..), unsetCores)
import Nix.Daemon.Protocol (BuildOutcome (..), BuildResult (..), DaemonError (..), DerivedPath (..), Failure (..), FailureStatus (DependencyFailed, NoSubstituters), GCAction (..), GCPaths (..), GCResult (gcResultPaths), HandshakeInfo (hiDaemonVersion), KeyedBuildResult (..), OutputName (..), OutputsSpec (..), StderrMessage, UnkeyedValidPathInfo (..), ValidPathInfo (..), Verbosity (..), Version (..), VersionNumber (..), featureDisableSetOptions, namedOutputs, narHashDigest, novaNixVersionPrefix, someOutputs)
import qualified Nix.Daemon.Protocol as Proto
import Nix.DependencyGraph (DepNode (..))
import Nix.Derivation (Derivation, toATerm)
import Nix.ErrorText (exceptionMessage, ioFailureMessage)
import Nix.Eval.Policy (hostPathRules)
import Nix.Fetch.Url (encodeUrlPath, pathToUrlPath)
import Nix.Http (catchSync)
import Nix.Logger (Logger, logWarning)
import Nix.Push.Source (PushSource (..), PushedPath (..))
import Nix.Realise (ClosureOutcome (..), MissingPaths (..), ordinaryFailureStatus)
import Nix.Store (drvReferences, readRecordedDerivations, sourceTreePath)
import Nix.Store.Access (letServiceReadLink)
import Nix.Store.CaseSensitive (CaseSensitivity, pathCaseHack, probeCaseSensitivity, volumeCaseHack)
import qualified Nix.Store.ExecBit as ExecBit
import Nix.Store.GC (DeadPath (..), LinkRooting (..), makeFileRoot, makeLinkRoots, makeOutLinkRoot)
import Nix.Store.Import (SourceAdd, sourceAddInfo, sourceAddPath, withSourceAddNar)
import Nix.Store.Ops (BuildStop (..), Derivers (..), EvalObjects (..), EvalWrite (..), EvalWrites (..), MadeOps (..), StoreOps (..), StoreQueries (..), evalWriteContents, madeAnotherPath, nothingToAdd)
import Nix.Store.Path (StoreDir (..), StorePath (spName), defaultStoreDir, parseStorePath, storePathToFilePath, storePathToText, storeTextToFilePath)
import Nix.Store.Refusal (StoreRefusal (..), untracedRefusal)
import Nix.Trust.Fetch (FixedOutputStore (..))
import Nix.Trust.Scan (scanFetched)
import Nix.Version (compareVersions)
import NovaCache.Hash (NixHash (..), formatNixHash)
import qualified NovaCache.NAR as NAR
import System.IO.Error (illegalOperationErrorType, ioeSetErrorString, mkIOError)

-- ---------------------------------------------------------------------------
-- Where the daemon is
-- ---------------------------------------------------------------------------

-- | The socket a daemon listens on, or on Windows the named pipe.
data DaemonAddress
  = -- | The address the daemon listens on unless it is told another
    -- ('Nix.Daemon.Listen.daemonSocketPath'), as the bytes of a socket's
    -- path or on Windows a named pipe's.
    DefaultSocket !ByteString
  | -- | The address a @unix:\/\/PATH@ store names, as the bytes of a
    -- socket's path or on Windows a named pipe's.  A path that is the
    -- default's is a 'DefaultSocket' instead, as upstream names a store
    -- at the default's path @daemon@.
    NamedSocket !ByteString
  deriving (Eq, Show)

-- | The bytes of the path of the socket.
daemonAddressPath :: DaemonAddress -> ByteString
daemonAddressPath = \case
  DefaultSocket path -> path
  NamedSocket path -> path

-- | What a store at the address is called in a message, as upstream's
-- store reference renders it: @daemon@ for the default address, and
-- @unix:\/\/@ and the path of any other, each segment of the path
-- percent-encoded keeping only the unreserved characters, @:@ and @\@@
-- (upstream's @encodeUrlPath@).
daemonStoreName :: DaemonAddress -> Text
daemonStoreName = \case
  DefaultSocket _ -> "daemon"
  NamedSocket path -> "unix://" <> shown (encodeUrlPath (pathToUrlPath hostPathRules path))

-- | How a connection to the daemon is made: a transport over it and the
-- action that closes it, or what is said of why none could be made.
type Connector = IO (Either Text (Transport IO, IO ()))

-- | Connect to the daemon at an address ("Nix.Daemon.Dial"); a connection
-- that cannot be made is said as upstream's client says it, with the
-- operating system's reason, or on Windows the pipe client's.
dialDaemon :: DaemonAddress -> Connector
dialDaemon address = fmap (\connection -> (Dial.connectionTransport connection, Dial.closeDaemonConnection connection)) <$> Dial.connectDaemon (daemonAddressPath address)

-- ---------------------------------------------------------------------------
-- A connection's session
-- ---------------------------------------------------------------------------

-- | An open connection: the transport it runs over, the session its
-- handshake made, and what closes it.
data Link = Link
  { linkTransport :: !(Transport IO),
    linkSession :: !ClientSession,
    linkClose :: !(IO ())
  }

-- | Where a session's connection stands.
data LinkState
  = -- | None is open: none was needed yet, or the one that was open broke
    -- and was closed.  The next operation opens one.
    Unopened
  | -- | One is open.
    Open !Link
  | -- | An attempt to open one failed.  Every operation after fails
    -- without trying again.
    OpenFailed
  | -- | The session has ended.
    Closed

-- | A command's connection to a daemon, opened at its first operation.
-- The state is taken for the length of an operation, so one runs at a
-- time.
data DaemonSession = DaemonSession
  { sessionConnector :: !Connector,
    sessionAddress :: !DaemonAddress,
    sessionSettings :: !ClientSettings,
    sessionReport :: !(StderrMessage -> IO ()),
    sessionState :: !(MVar LinkState)
  }

-- | Why an operation through a daemon did not answer.
data DaemonOpFailure
  = -- | The daemon refused the operation, with its error, and the
    -- connection goes on.
    DaemonRefused !DaemonError
  | -- | The connection could not be opened or broke, or the client will
    -- not send the operation, for this reason.
    LinkFailed !Text
  deriving (Eq, Show)

-- | A failed operation as a store's refusal: the daemon's message under
-- the lines of context its error carries as traces, as upstream's client
-- throws the error it reads, or the reason a connection failed.
opFailureRefusal :: DaemonOpFailure -> StoreRefusal
opFailureRefusal = \case
  DaemonRefused refusal -> StoreRefusal (map shown (errTraces refusal)) (daemonErrorText refusal)
  LinkFailed reason -> untracedRefusal reason

-- | The words a failure is reported in where its lines of context are
-- not: the message of its refusal ('opFailureRefusal').
opFailureText :: DaemonOpFailure -> Text
opFailureText = srMessage . opFailureRefusal

-- | A daemon's error as text: its message, with any byte that is not
-- UTF-8 replaced.  The traces it carries are not shown.
daemonErrorText :: DaemonError -> Text
daemonErrorText = shown . errMessage

-- | The verbosity the daemon's messages are reported at, and the client
-- tells the daemon to send them at: info, upstream's default.
reportVerbosity :: Verbosity
reportVerbosity = Verbosity 3

-- | Run an action with a session to the daemon at an address, which sends
-- the settings given after each handshake, over connections the
-- connector makes as operations need them, and closes the one that is
-- open when the action ends, by returning or by an exception.  The
-- daemon's messages go to the report.  A connection that cannot be
-- opened fails every operation after the one that tried
-- ('previouslyFailedText'), and a connection that breaks is replaced by
-- the next operation's.
withDaemonSession :: Connector -> DaemonAddress -> ClientSettings -> (StderrMessage -> IO ()) -> (DaemonSession -> IO a) -> IO a
withDaemonSession connector address settings report action =
  bracket (newMVar Unopened) end (action . DaemonSession connector address settings report)
  where
    end state =
      swapMVar state Closed >>= \case
        Open link -> linkClose link
        _ -> pure ()

-- | Run steps over the session's connection, one operation at a time,
-- opening the connection when the session has none and its opening has
-- not failed.  A daemon's refusal is the operation's failure and the
-- connection goes on.  A connection that breaks, in the middle of an
-- operation or before it, fails the operation with the reason, as does
-- an 'IOException' of the transport or of a chunk source the steps read
-- from, and a failed access of the walk of a local tree
-- (a t'NAR.NarWalkError', which a file that cannot be read raises): the
-- connection is closed, since a framed upload is cut short, and the next
-- operation opens another.  An exception of any other kind, and an
-- interrupt, closes the connection and goes on up.
--
-- The action given runs once the operation has ended, however it ended,
-- and before the next operation can start: the operation still holds the
-- session, so the action never meets another operation's work.
daemonOperation :: DaemonSession -> IO () -> ClientT IO a -> IO (Either DaemonOpFailure a)
daemonOperation session settle steps = mask $ \restore -> do
  state <- takeMVar var
  case state of
    Closed -> release state *> ioError sessionEnded
    OpenFailed -> Left (LinkFailed (previouslyFailedText (sessionAddress session))) <$ release state
    Open link -> runOn restore link
    Unopened -> do
      opened <- restore (openLink session) `onException` release Unopened
      case opened of
        Left reason -> Left (LinkFailed reason) <$ release OpenFailed
        Right link -> runOn restore link
  where
    var = sessionState session
    -- Hands the session on in a state, once the operation has settled.
    release next = settle `finally` putMVar var next
    sessionEnded = ioeSetErrorString (mkIOError illegalOperationErrorType "daemonOperation" Nothing Nothing) "used after the session ended"
    runOn restore link = do
      ran <-
        ( (Right <$> restore (continueSession defaultStoreDir (linkTransport link) (sessionReport session) (linkSession link) steps))
            `catches` [ Handler (\(err :: IOException) -> pure (Left (ioFailureMessage err))),
                        Handler (\(err :: NAR.NarWalkError) -> pure (Left (walkFailureText err)))
                      ]
        )
          `onException` dropLink link
      case ran of
        Left reason -> lose link reason
        Right (Left (ConnectionLost reason), _) -> lose link reason
        Right (Left (DaemonFailed refusal), next) -> continuing link next (Left (DaemonRefused refusal))
        Right (Left (NotSent reason), next) -> continuing link next (Left (LinkFailed reason))
        Right (Right answer, next) -> continuing link next (Right answer)
    continuing link next outcome = outcome <$ release (Open link {linkSession = next})
    lose link reason = Left (LinkFailed reason) <$ dropLink link
    dropLink link = linkClose link `finally` release Unopened

-- | Make a connection, its handshake and its settings, or say why they
-- cannot be made.  The connector runs with asynchronous exceptions
-- masked, so what it returns is closed whatever arrives next, and so is
-- a connection whose handshake or settings fail, the close masked too.  A
-- failure to connect is reported as the connector gives it, a failure of
-- the handshake in upstream's words for one ('openFailureText'), which
-- wrap only the handshake's errors, and a failure of the settings as the
-- daemon says it.  A synchronous exception counts as a failure of the
-- step it is thrown in; an asynchronous one goes up.
openLink :: DaemonSession -> IO (Either Text Link)
openLink session = mask $ \restore ->
  connecting >>= \case
    Left reason -> pure (Left reason)
    Right (transport, close) -> do
      made <- restore (greeting transport >>= either (pure . Left) (settling transport close)) `onException` close
      either (\reason -> Left reason <$ close) (pure . Right) made
  where
    address = sessionAddress session
    report = sessionReport session
    connecting = sessionConnector session `catchSync` (pure . Left . exceptionMessage)
    greeting transport = first (openFailureText address) <$> (openSession defaultStoreDir offeredVersion transport report `catchSync` (pure . Left . ConnectionLost . exceptionMessage))
    settling transport close fresh = settled `catchSync` (pure . Left . exceptionMessage)
      where
        settled = do
          (sent, next) <- continueSession defaultStoreDir transport report fresh (sendSettings (sessionSettings session))
          pure (either (Left . failureText) (\() -> Right (Link transport next close)) sent)

-- | Send the client's settings for the connection, as upstream's client
-- does once the handshake is made, unless the daemon grants
-- 'featureDisableSetOptions'.
sendSettings :: ClientSettings -> ClientT IO ()
sendSettings settings = do
  version <- agreedVersion
  unless (Set.member featureDisableSetOptions (versionFeatures version)) (setOptions settings)

-- ---------------------------------------------------------------------------
-- The store
-- ---------------------------------------------------------------------------

-- | Where a command's daemon store is, how it reads files, and what the
-- daemon is told.
data DaemonStoreConfig = DaemonStoreConfig
  { -- | The daemon.
    dscAddress :: !DaemonAddress,
    -- | The directory the command's store files are read from: the trees
    -- the daemon holds, which evaluation reads, and the copies of paths it
    -- named, which are sent from here.  Paths cross the wire under
    -- @\/nix\/store@ whatever it is.
    dscFileDir :: !StoreDir,
    -- | The settings sent after each handshake ('clientSettings').
    dscSettings :: !ClientSettings,
    -- | Where the daemon's messages are reported.
    dscLogger :: !Logger
  }

-- | The settings a client sends, from its configuration and the settings a
-- source set: keep-failed, fallback, @max-silent-time@ and cores as the
-- configuration has them, cores being 'unsetCores' where it sets none, as
-- upstream's client sends its own default for the daemon to read as its
-- machine's, the verbosity the daemon's messages are reported at, and as
-- overrides the store settings a source set that the configuration reads
-- ('storeSettingOverrides'), @timeout@ among them: a store setting it does
-- not read, such as @builders@ or @http-connections@, is not sent whatever
-- a source says.  Each setting the configuration does not model takes the
-- default upstream's client sends.
clientSettings :: AssignedSettings -> NixConfig -> ClientSettings
clientSettings assigned config =
  ClientSettings
    { csKeepFailed = ncKeepFailed config,
      csKeepGoing = False,
      csTryFallback = ncFallback config,
      csVerbosity = reportVerbosity,
      csMaxBuildJobs = defaultMaxBuildJobs,
      csMaxSilentTime = ncMaxSilentTime config,
      csVerboseBuild = True,
      csBuildCores = fromMaybe unsetCores (ncCores config),
      csUseSubstitutes = ncSubstitute config,
      csOverrides = storeSettingOverrides assigned config
    }

-- | Upstream's default for @max-jobs@: one build at a time.
defaultMaxBuildJobs :: Word32
defaultMaxBuildJobs = 1

-- | Run an action with a command's store operations through a daemon,
-- over a session ('withDaemonSession') that connects only when an
-- operation first asks the daemon something, so opening the store
-- ('soOpen') asks the daemon nothing, as upstream's client connects only
-- once an operation needs the daemon.
--
-- The queries ask the daemon: 'sqValidPaths' fails with an 'IOError' on a
-- failure, as a local store's database does, the type having no other
-- channel for one.  An add sends each source and derivation the
-- evaluation named that the daemon does not hold, holding the path the
-- daemon makes to the one evaluation computed.  A build or a check asks
-- the daemon to build, and stops with the daemon's message and status,
-- which from protocol 1.26 on reads as 1, as upstream's client reads it;
-- what the daemon says meanwhile reaches 'dscLogger' as the local store's
-- own calls do.  An out-link is made by the client and rooted by the
-- daemon.  A read-only evaluation's realisation substitutes in the daemon,
-- as upstream's does through its daemon.
withDaemonStore :: DaemonStoreConfig -> Connector -> (StoreOps IO -> IO a) -> IO a
withDaemonStore config connector action = withStoreSession config connector (action . daemonOps config)

-- | Run an action over a session to the daemon ('withDaemonSession') and
-- the relay its messages go to ('dscLogger'), which every operation of a
-- command's store runs over ('operate').
withStoreSession :: DaemonStoreConfig -> Connector -> (StoreSession -> IO a) -> IO a
withStoreSession config connector action = do
  relay <- newRelay defaultStoreDir (dscLogger config)
  withDaemonSession connector (dscAddress config) (dscSettings config) (relayMessage relay) (action . StoreSession relay)

-- | Run an action with what a push reads, a t'PushSource', through a
-- daemon, over a session that connects when it first asks the daemon
-- something.  What a t'PushedPath' holds of each path is asked of
-- the daemon, and the files of the path are read from 'dscFileDir', as
-- upstream's client of a daemon on the same machine reads them.  Each
-- path whose record is asked, which a push then reads the files of, is
-- rooted for the connection first, so a collection cannot remove it
-- between the answer and the read of its files.  The list of every path
-- ('psAllValid') is not rooted, so a path collected between the listing
-- and its read fails the push.  The volume's case sensitivity is probed
-- once, when the action starts.
withDaemonPushSource :: DaemonStoreConfig -> Connector -> (PushSource -> IO a) -> IO a
withDaemonPushSource config connector action = withStoreSession config connector $ \session -> do
  sensitivity <- probeCaseSensitivity (unStoreDir (dscFileDir config))
  action
    PushSource
      { psStoreDir = dscFileDir config,
        psCaseHack = volumeCaseHack sensitivity,
        psLogger = dscLogger config,
        psReferences = referencesOfRecord session,
        psPathInfo = pathInfoOf session,
        psAllValid = bimap opFailureText Set.toAscList <$> operate session queryAllValidPaths
      }

-- | What a command asks of a daemon's collector, and of its optimisation of
-- the store, which a collection undoes the unused links of.  Each call
-- answers what the daemon found or deleted, or why it did not, in the
-- daemon's words.
data Collector = Collector
  { -- | Delete every path no root keeps.
    colCollectDead :: !(IO (Either Text GCResult)),
    -- | Delete the paths given: each must be dead, and so must every path
    -- that references it, which must be among those given.
    colDeleteNamed :: !(Set StorePath -> IO (Either Text GCResult)),
    -- | Every path no root keeps, sorted, with nothing deleted.  It fails
    -- for a daemon that would delete to answer, which is not asked.
    colFindDead :: !(IO (Either Text [DeadPath])),
    -- | Every path a root keeps, with what roots it.
    colFindRoots :: !(IO (Either Text (Map StorePath (Set ByteString)))),
    -- | Hard-link the identical files of the store, which the daemon says
    -- what it freed of.
    colOptimise :: !(IO (Either Text ()))
  }

-- | Run an action with a daemon's collector, over a session that connects
-- when it first asks the daemon something.  A collection is sent with no
-- limit on the bytes it frees, as upstream's client sends one, and never
-- ignores liveness, which no daemon allows.  What the daemon says while it
-- works reaches 'dscLogger'.
withDaemonCollector :: DaemonStoreConfig -> Connector -> (Collector -> IO a) -> IO a
withDaemonCollector config connector action = withStoreSession config connector $ \session ->
  action
    Collector
      { colCollectDead = collected session (GCRequest DeleteDead WholeStore maxBound),
        colDeleteNamed = \paths -> collected session (GCRequest DeleteSpecific (SpecificPaths paths False) maxBound),
        colFindDead = findDead session,
        colFindRoots = first opFailureText <$> operate session findRoots,
        colOptimise = first opFailureText <$> operate session optimiseStore
      }
  where
    collected session request = first opFailureText <$> operate session (collectGarbage request)
    findDead session = fmap (first opFailureText) . operate session $ do
      refuseDeletingDaemon
      listed <- collectGarbage (GCRequest ReturnDead WholeStore maxBound)
      traverse sized (mapMaybe (parseStorePath defaultStoreDir . shown) (Set.toAscList (gcResultPaths listed)))
    sized path = DeadPath path . fmap (toInteger . upiNarSize) <$> queryPathInfo path

-- | Fail, with nothing sent, unless the daemon deletes nothing when it is
-- asked which paths are dead ('listsDeadPathsAlone').
refuseDeletingDaemon :: (Monad m) => ClientT m ()
refuseDeletingDaemon = do
  protocol <- versionNumber <$> agreedVersion
  stated <- (>>= hiDaemonVersion) <$> daemonInfo
  unless (maybe False (listsDeadPathsAlone protocol) stated) (throwError (NotSent (deletingDaemonText stated)))

-- | Whether a daemon that agreed a protocol and states a version only lists
-- the dead paths when it is asked for them.  Upstream's daemon does from
-- 'deadPathsListedSince' on.  An older one, and Lix's, delete every entry of
-- the store directory whose name is no store path's as they look for them.
-- Lix numbers its releases past upstream's, and is told from it by the
-- protocol, which it keeps below 'deadPathsListedOver'.  A version that does
-- not begin with a number says nothing of what the daemon does.
listsDeadPathsAlone :: VersionNumber -> ByteString -> Bool
listsDeadPathsAlone protocol stated
  | novaNixVersionPrefix `T.isPrefixOf` shown stated = True
  | Just (digit, _) <- BC.uncons stated, isDigit digit = protocol >= deadPathsListedOver && compareVersions stated deadPathsListedSince /= LT
  | otherwise = False

-- | The upstream release whose daemon is the first to delete nothing when it
-- is asked for the dead paths.  A pre-release of it orders before it.
deadPathsListedSince :: ByteString
deadPathsListedSince = "2.36.0"

-- | The protocol the daemon of 'deadPathsListedSince' speaks, which each
-- later upstream release speaks or passes.
deadPathsListedOver :: VersionNumber
deadPathsListedOver = VersionNumber 1 38

-- | Why a daemon is not asked for the dead paths, given the version it
-- states, and what the user can do.
deletingDaemonText :: Maybe ByteString -> Text
deletingDaemonText stated =
  "the daemon "
    <> maybe "states no version" (\version -> "states its version as '" <> shown version <> "'") stated
    <> ", so it is not asked for the dead paths: to answer, the daemon of a Nix older than "
    <> since
    <> ", or of Lix, deletes the files in the store directory that are no store paths. To list the dead paths, upgrade the daemon to Nix "
    <> since
    <> " or later."
  where
    since = shown deadPathsListedSince

-- | A path rooted for the connection, then its record: 'Nothing' for a
-- path the daemon does not hold.
pathInfoOf :: StoreSession -> StorePath -> IO (Either Text (Maybe PushedPath))
pathInfoOf session path = bimap opFailureText (fmap pushedPath) <$> operate session (addTempRoot path *> queryPathInfo path)

-- | The references of a path's record, as 'pathInfoOf' gives it: none for
-- a path the daemon does not hold.
referencesOfRecord :: StoreSession -> StorePath -> IO (Either Text [StorePath])
referencesOfRecord session path = fmap (maybe [] ppReferences) <$> pathInfoOf session path

-- | What a push reads of a daemon's record of a path, its NAR hash spelled
-- as a store's database spells it.
pushedPath :: UnkeyedValidPathInfo -> PushedPath
pushedPath info =
  PushedPath
    { ppNarHash = formatNixHash (NixHash (narHashDigest (upiNarHash info))),
      ppReferences = Set.toAscList (upiReferences info),
      ppDeriver = upiDeriver info,
      ppSignatures = upiSignatures info,
      ppContentAddress = upiContentAddress info
    }

-- | Run an action with what trust asks of a store, a t'FixedOutputStore',
-- through a daemon, over a session that connects when it first asks the
-- daemon something.  The function gives the ATerm evaluation recorded for a
-- derivation, none for one it did not make.
--
-- A fetch adds the input's derivation, which nothing else refers to, as
-- 'soAddEvalObjects' adds one, unless the daemon holds it, and has the
-- daemon build every output of it.  A substitution roots the path, asks
-- the daemon whether it holds it, and if not has the daemon realise it as
-- an opaque path, which substitutes it with what it references, under the
-- fallback setting the session sent.  A path the daemon holds asks no
-- substituter anything.  A realisation that succeeds is complete; one the
-- daemon fails because no substituter offers the path is unavailable, and
-- because a dependency failed, incomplete: a path left unread, the run
-- going on, as for a store opened directly.  Any other failure, or no
-- result for the path, is a failed substitution, which stops the run.  A
-- daemon's result does not tell a download that failed from a path no
-- substituter offers, so a path whose download failed, or whose
-- references' download failed, is unavailable or incomplete too, where a
-- store opened directly fails it.  A daemon older than protocol 1.34
-- cannot say how a realisation ended, so the substitution of a path it
-- does not hold fails with the client's reason.  Each path whose files
-- are read is rooted before the daemon is asked whether it holds it, and
-- the files are read from 'dscFileDir'.
withDaemonFixedOutputs :: DaemonStoreConfig -> Connector -> (StorePath -> Maybe ByteString) -> (FixedOutputStore IO -> IO a) -> IO a
withDaemonFixedOutputs config connector recordedAterm action = withStoreSession config connector $ \session ->
  action
    FixedOutputStore
      { fosFetch = fetchThrough config session recordedAterm,
        fosSubstitute = \path -> first opFailureText <$> operate session (substituteOpaque path),
        fosHeld = \path -> first opFailureText <$> operate session (rootedValid path),
        fosScan = scanFetched . storePathToFilePath (dscFileDir config)
      }

-- | Have the daemon fetch an input: its derivation added as a text with no
-- references, since a derivation a builtin fetches names no input, unless
-- the daemon holds it, then built for every output.  The derivation is sent
-- as the bytes evaluation recorded for it, which its path hashes, and for
-- one evaluation did not make, as nova-nix writes it, which the fetch stops
-- on if the daemon adds another path than the derivation's
-- ('madeAnotherPath'), and on an add the daemon refuses, with the
-- refusal and the lines of context the daemon's error carries
-- ('DerivationRefused').  A build the daemon fails stops it as it stops a
-- build ('buildStop').
fetchThrough :: DaemonStoreConfig -> StoreSession -> (StorePath -> Maybe ByteString) -> DepNode -> IO (Either BuildStop ())
fetchThrough config session recordedAterm node = runExceptT $ do
  withExceptT DerivationRefused (ExceptT (addEvalObjects config session EvalObjects {eoSources = Map.empty, eoStoreWrites = Map.empty, eoDerivations = Map.singleton (storePathToText defaultStoreDir path) aterm}))
  withExceptT buildStop (ExceptT (operate session (buildPaths [DerivedBuilt path AllOutputs] Proto.BuildNormal)))
  where
    path = dnDrvPath node
    aterm = fromMaybe (toATerm (dnDerivation node)) (recordedAterm path)

-- | A path rooted for the connection, then whether the daemon holds it,
-- without substituting it.
rootedValid :: StorePath -> ClientT IO Bool
rootedValid path = addTempRoot path *> (Set.member path <$> queryValidPaths (Set.singleton path) NoSubstitute)

-- | Make a path valid through the daemon, as a substitution in a store
-- opened directly does ('ClosureOutcome'): the path is rooted, and one the
-- daemon holds is complete.  Any other is realised as an opaque path,
-- which has the daemon's substituters offer it with what it references,
-- and ends as the daemon's result for it says ('substitutionOutcome').
-- The daemon's substituters are not asked first which of them offer the
-- path: a daemon asks only those that declare they take such a question,
-- and one that does not would be taken for not offering a path it holds.
substituteOpaque :: StorePath -> ClientT IO ClosureOutcome
substituteOpaque path = rootedValid path >>= bool (substitutionOutcome path <$> buildPathsWithResults [DerivedOpaque path] Proto.BuildNormal) (pure ClosureComplete)

-- | The outcome of a path's realisation from the result the daemon gave
-- it: success is complete; no substituter offering the path is
-- unavailable; a reference that could not be substituted, because no
-- substituter offers it or its download failed, is incomplete; any other
-- failure, or no result for the path, is a failed substitution.
substitutionOutcome :: StorePath -> [KeyedBuildResult] -> ClosureOutcome
substitutionOutcome path results = case lookup (DerivedOpaque path) [(kbrPath keyed, brOutcome (kbrResult keyed)) | keyed <- results] of
  Just (Succeeded _) -> ClosureComplete
  Just (Failed failure) -> case failureStatus failure of
    NoSubstituters -> ClosureUnavailable
    DependencyFailed -> ClosureIncomplete
    _ -> ClosureFailed
  Nothing -> ClosureFailed

-- | A command's session with the relay the daemon's messages go to, which
-- every operation of the store runs over ('operate').
data StoreSession = StoreSession
  { ssRelay :: !Relay,
    ssSession :: !DaemonSession
  }

-- | Run steps over the session as 'daemonOperation' does, then stop any
-- activity the daemon started and did not stop, however the operation
-- ended: a failed build's activity has no stop of its own.  The stop is
-- made while the operation holds the session, so it never stops an
-- activity of another operation on the same store.
operate :: StoreSession -> ClientT IO a -> IO (Either DaemonOpFailure a)
operate session = daemonOperation (ssSession session) (stopOpenActivities (ssRelay session))

-- | The operations of a store through a session.
daemonOps :: DaemonStoreConfig -> StoreSession -> StoreOps IO
daemonOps config session =
  StoreOps
    { soOpen = pure (),
      soQueries = StoreQueries {sqValidPaths = validAmong session, sqReferences = referencesOf session, sqValidDerivers = validDeriversOf session},
      soAddEvalObjects = addEvalObjects config session,
      soAddSourceTree = addSourceTree session,
      soAddSource = addFromSource session,
      soBuild = buildRequested session,
      soPlanMissing = \requests -> bimap buildStop plannedMissing <$> operate session (queryMissing (requestTargets requests)),
      soEnsurePath = \path -> first buildStop <$> operate session (ensurePath path),
      soCheck = \drv outputs -> buildThrough session [DerivedBuilt drv (someOutputs (NE.map OutputName outputs))] Proto.BuildCheck,
      soAddOutLinkRoot = makeOutLinkRoot (dscFileDir config) (outLinkRooting config session),
      soRootLinks = makeLinkRoots (outLinkRooting config session),
      soAddFileRoot = makeFileRoot (dscFileDir config) (outLinkRooting config session),
      soEvalWrites = AddedAsMade (MadeOps {moAdd = addEvalWrite session, moHold = holdPath session})
    }

-- | Build the outputs each request names, none being asked of the daemon
-- for a request that names none.
buildRequested :: StoreSession -> [(StorePath, Set Text)] -> IO (Either BuildStop ())
buildRequested session requests = case requestTargets requests of
  [] -> pure (Right ())
  targets -> buildThrough session targets Proto.BuildNormal

-- | What requests ask of a daemon: the outputs each names, and nothing for
-- one that names none.
requestTargets :: [(StorePath, Set Text)] -> [DerivedPath]
requestTargets requests = [DerivedBuilt drv spec | (drv, names) <- requests, Just spec <- [namedOutputs (Set.map OutputName names)]]

-- | A daemon's answer of what realising would take, as the planner gives
-- its own.
plannedMissing :: Proto.Missing -> MissingPaths
plannedMissing missing =
  MissingPaths
    { mpBuild = Proto.missingWillBuild missing,
      mpSubstitute = Proto.missingWillSubstitute missing,
      mpUnknown = Proto.missingUnknown missing,
      mpDownloadSize = Proto.missingDownloadSize missing,
      mpNarSize = Proto.missingNarSize missing
    }

-- | Ask the daemon to build, in a mode: the stop a failure is.
buildThrough :: StoreSession -> [DerivedPath] -> Proto.BuildMode -> IO (Either BuildStop ())
buildThrough session targets mode = first buildStop <$> operate session (buildPaths targets mode)

-- | A failed operation as the stop a build reports: the daemon's message,
-- as the bytes it sent since it may hold lines a builder wrote, and its
-- status, or the reason the connection failed with the status of every
-- other stop.
buildStop :: DaemonOpFailure -> BuildStop
buildStop = \case
  DaemonRefused refusal -> RealisationStopped (errMessage refusal) (fromIntegral (errExitStatus refusal))
  LinkFailed reason -> BuildStop reason ordinaryFailureStatus

-- | How an out-link, or a file, is rooted through the daemon: its path
-- rooted for the connection while the link is made, and the link's
-- absolute spelling recorded as an indirect root.
outLinkRooting :: DaemonStoreConfig -> StoreSession -> LinkRooting
outLinkRooting config session =
  LinkRooting
    { lrHold = holdPath session,
      lrReady = readyLinks config,
      lrRecord = \bytes -> first opFailureText <$> operate session (addIndirectRoot bytes)
    }

-- | Ready links for the daemon's collections, which read them: on Windows the
-- service is let read each ('letServiceReadLink').  It is the one daemon that
-- needs to be: any other that a client trusts
-- ('Nix.Daemon.Auth.trustsPipeOwner') runs as the client's own account, as
-- SYSTEM or as an administrator, which a user's folders let in.  A link the
-- service cannot be let read still leads to its path, so that is a warning,
-- one for all of them.
readyLinks :: DaemonStoreConfig -> [FilePath] -> IO ()
readyLinks config links = traverse letServiceReadLink links >>= traverse_ (logWarning (dscLogger config) . unreadLinksMessage) . NE.nonEmpty . lefts

-- | The warning for links the service cannot be let read, given why for each,
-- which names the link.  Whether the daemon is the service is not known here.
unreadLinksMessage :: NonEmpty String -> Text
unreadLinksMessage (reason :| others) =
  "where the daemon is the Windows service, its next collection deletes what " <> led <> T.pack reason <> "; keep such links in a folder on a local NTFS drive"
  where
    led
      | null others = "the link leads to, since the service cannot be let read the link: "
      | otherwise = T.pack (show (1 + length others)) <> " links lead to, since the service cannot be let read them, the first for this reason: "

-- | Which of the paths the daemon holds, asking it nothing when there are
-- none.
validAmong :: StoreSession -> Set StorePath -> IO (Set StorePath)
validAmong session paths
  | Set.null paths = pure Set.empty
  | otherwise = operate session (queryValidPaths paths NoSubstitute) >>= either (ioError . userError . T.unpack . opFailureText) pure

-- | The references the daemon records for a path, none for one it does
-- not hold.
referencesOf :: StoreSession -> StorePath -> IO (Either Text (Set StorePath))
referencesOf session path = either (Left . opFailureText) (Right . maybe Set.empty upiReferences) <$> operate session (queryPathInfo path)

-- | The valid derivations the daemon knows with an output at a path.
validDeriversOf :: StoreSession -> StorePath -> IO (Either Text Derivers)
validDeriversOf session path = bimap opFailureText Derivers <$> operate session (queryValidDerivers path)

-- | Keep a path from collection for the connection's life.
holdPath :: StoreSession -> StorePath -> IO (Either Text ())
holdPath session path = first opFailureText <$> operate session (addTempRoot path)

-- | An operation's answer, or the refusal its failure is
-- ('opFailureRefusal').
viaDaemon :: StoreSession -> ClientT IO a -> ExceptT StoreRefusal IO a
viaDaemon session = withExceptT opFailureRefusal . ExceptT . operate session

-- | Add what evaluation made and named, as 'soAddEvalObjects' says:
-- nothing at all asks nothing of the daemon, and neither do the trees
-- evaluation wrote, which the daemon took as they were made.  Each source
-- and derivation is held before the daemon is asked which it has, since
-- those it has are not sent.  The sources are sent, then the derivations
-- in 'derivationAddOrder', each one the daemon does not hold, until the
-- first fails.  What the daemon refuses is refused with the lines of
-- context its error carries.
addEvalObjects :: DaemonStoreConfig -> StoreSession -> EvalObjects -> IO (Either StoreRefusal ())
addEvalObjects config session objects
  | nothingToAdd objects = pure (Right ())
  | otherwise = runExceptT $ do
      derivations <- liftEither (first untracedRefusal (derivationAddOrder (eoDerivations objects)))
      let sources = Map.toAscList (eoSources objects)
          candidates = map fst sources <> [path | (path, _, _) <- derivations]
      unless (null candidates) $ do
        valid <- viaDaemon session (traverse_ addTempRoot candidates *> queryValidPaths (Set.fromList candidates) NoSubstitute)
        sensitivity <- liftIO (probeCaseSensitivity (unStoreDir (dscFileDir config)))
        for_ sources $ \(path, srcText) -> unless (Set.member path valid) (addSource config session sensitivity path srcText)
        for_ derivations $ \(path, drv, aterm) -> unless (Set.member path valid) (addDerivation session path drv aterm)

-- | Send the copy of a path evaluation named, as a NAR of the tree its
-- text names, under the case-hack evaluation read it with.  A tree that
-- cannot be read fails the add with the failed access's words, whether
-- it fails as the walk plans the archive or as the upload pulls a file.
addSource :: DaemonStoreConfig -> StoreSession -> CaseSensitivity -> StorePath -> Text -> ExceptT StoreRefusal IO ()
addSource config session sensitivity path srcText = do
  let request = AddToStoreRequest (TE.encodeUtf8 (spName path)) narMethod Set.empty NoRepair
      source = storeTextToFilePath (dscFileDir config) srcText
  added <- liftIO (try (ExecBit.withNarSource (pathCaseHack sensitivity srcText) source (operate session . addToStore request)))
  info <- liftEither (either (Left . untracedRefusal . walkFailureText) (first opFailureRefusal) added)
  when (vpiPath info /= path) $
    throwError (untracedRefusal ("refusing to register " <> storePathToText defaultStoreDir path <> ": " <> srcText <> " changed after evaluation hashed it, so it no longer reproduces its store path; re-evaluate"))

-- | Send a derivation's ATerm as a text that refers to what the
-- derivation refers to.
addDerivation :: StoreSession -> StorePath -> Derivation -> ByteString -> ExceptT StoreRefusal IO ()
addDerivation session path drv aterm = do
  let request = AddToStoreRequest (TE.encodeUtf8 (spName path)) textMethod (Set.fromList (drvReferences drv)) NoRepair
  source <- liftIO (chunkSource [aterm])
  info <- viaDaemon session (addToStore request source)
  when (vpiPath info /= path) $ throwError (untracedRefusal (madeAnotherPath (vpiPath info) path))

-- | Add a tree, given as its NAR, as the path its SHA-256, the name and
-- the references make ('Nix.Store.sourceTreePath'), or the daemon's
-- refusal with the lines of context its error carries.
addSourceTree :: StoreSession -> Text -> Set StorePath -> NAR.NarEntry -> IO (Either StoreRefusal StorePath)
addSourceTree session name refs entry = runExceptT $ do
  let nar = NAR.serialise entry
  expected <- liftEither (first untracedRefusal (sourceTreePath name refs nar))
  source <- liftIO (chunkSource [nar])
  info <- viaDaemon session (addToStore (AddToStoreRequest (TE.encodeUtf8 name) narMethod refs NoRepair) source)
  expected <$ when (vpiPath info /= expected) (throwError (untracedRefusal (madeAnotherPath (vpiPath info) expected)))

-- | Add a file system object as 'soAddSource' says, as upstream's client
-- adds an object it has read: the daemon is asked whether it holds the
-- path, and when it does not, is sent the object's NAR with what the read
-- made of it, its signatures checked, which the content address passes
-- since it makes the path.  An object that can no longer be read fails
-- the add with the failed access's words, whether it fails as the walk
-- plans the archive or as the upload pulls a file, and one that has come
-- to hold an entry the walk refuses, which the walk finds as it plans the
-- archive, fails it with the walk's words before anything is sent
-- ('withSourceAddNar').
addFromSource :: StoreSession -> SourceAdd -> IO (Either StoreRefusal ())
addFromSource session add = runExceptT $ do
  held <- viaDaemon session (isValidPath (sourceAddPath add))
  unless held $ do
    sent <- liftIO (withSourceAddNar add (operate session . addToStoreNar (sourceAddInfo add) NoRepair CheckSigs))
    liftEither (either (Left . untracedRefusal) (first opFailureRefusal) sent)

-- | Add a tree as evaluation makes it, answering the path the daemon
-- made, or its refusal with the lines of context its error carries.
addEvalWrite :: StoreSession -> EvalWrite -> IO (Either StoreRefusal StorePath)
addEvalWrite session write = do
  source <- chunkSource [evalWriteContents write]
  bimap opFailureRefusal vpiPath <$> operate session (addToStore (evalWriteRequest write) source)

-- | A chunk source over chunks, as an upload is given: each call answers
-- the next chunk, and then an empty one, for ever.
chunkSource :: [ByteString] -> IO (IO ByteString)
chunkSource chunks = do
  remaining <- newIORef chunks
  pure (atomicModifyIORef' remaining (\case [] -> ([], BS.empty); next : rest -> (rest, next)))

-- ---------------------------------------------------------------------------
-- What is sent
-- ---------------------------------------------------------------------------

-- | The spellings upstream's client sends an add's method in: a text
-- hashed with SHA-256, a NAR hashed with it, and a file's bytes hashed
-- with it.
textMethod, narMethod, flatMethod :: ByteString
textMethod = "text:sha256"
narMethod = "fixed:r:sha256"
flatMethod = "fixed:sha256"

-- | The add that sends a tree evaluation made: its name, the method its
-- kind names, and the references a text has.  Nothing is repaired.
evalWriteRequest :: EvalWrite -> AddToStoreRequest
evalWriteRequest = \case
  TextWrite name refs _ -> request name textMethod refs
  FlatWrite name _ -> request name flatMethod Set.empty
  NarWrite name _ -> request name narMethod Set.empty
  where
    request name method refs = AddToStoreRequest (TE.encodeUtf8 name) method refs NoRepair

-- | The derivations an evaluation recorded, parsed and in the order to
-- add them: each after every derivation of the map that it refers to, as
-- a daemon needs each reference valid first.  A derivation visits what
-- it refers to, sources and input derivations, before itself, the keys
-- and references in ascending order, and each is placed once, so a cycle,
-- which no evaluation makes, ends.  A key that names no store path, and
-- an ATerm that does not read, are the reason it is refused, in the words
-- the local store gives ('readRecordedDerivations').
derivationAddOrder :: Map Text ByteString -> Either Text [(StorePath, Derivation, ByteString)]
derivationAddOrder recorded = do
  parsed <- readRecordedDerivations recorded
  let known = Map.fromList [(path, (drv, aterm)) | (path, drv, aterm) <- parsed]
  pure (reverse (snd (foldl' (visit known) (Set.empty, []) (Map.keys known))))

-- | Place a derivation after what it refers to, given the derivations
-- known and the paths placed so far with the order they were placed in,
-- latest first.
visit :: Map StorePath (Derivation, ByteString) -> (Set StorePath, [(StorePath, Derivation, ByteString)]) -> StorePath -> (Set StorePath, [(StorePath, Derivation, ByteString)])
visit known (placed, order) path
  | Set.member path placed = (placed, order)
  | Just (drv, aterm) <- Map.lookup path known =
      let (placedAfter, orderAfter) = foldl' (visit known) (Set.insert path placed, order) (Set.toAscList (Set.fromList (drvReferences drv)))
       in (placedAfter, (path, drv, aterm) : orderAfter)
  | otherwise = (placed, order)

-- ---------------------------------------------------------------------------
-- What is said of a failure
-- ---------------------------------------------------------------------------

-- | A handshake that fails, as upstream words it: the store's name and
-- the daemon's message, or the reason the connection failed or the client
-- refused to go on.
openFailureText :: DaemonAddress -> ClientFailure -> Text
openFailureText address failure = "cannot open connection to remote store '" <> daemonStoreName address <> "': error: " <> failureText failure

-- | What every operation after a connection failed to open fails with, as
-- upstream words it.
previouslyFailedText :: DaemonAddress -> Text
previouslyFailedText address = "opening a connection to remote store '" <> daemonStoreName address <> "' previously failed"

-- | Why a step of the client failed: the daemon's message, or the reason
-- the connection failed or the client refused to go on.
failureText :: ClientFailure -> Text
failureText = \case
  DaemonFailed refusal -> daemonErrorText refusal
  NotSent why -> why
  ConnectionLost why -> why

-- | A failed access of the walk of a local tree as the words of the
-- access that failed: the entry, what was done to it and the operating
-- system's reason.
walkFailureText :: NAR.NarWalkError -> Text
walkFailureText = T.pack . displayException

-- | Bytes shown in a message, any that are not UTF-8 replaced.
shown :: ByteString -> Text
shown = TE.decodeUtf8Lenient
