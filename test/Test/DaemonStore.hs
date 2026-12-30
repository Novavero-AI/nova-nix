{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | Tests of a command's store through a daemon ("Nix.Daemon.ClientStore"):
-- the order derivations are added in, the spellings an add is sent in, the
-- settings a client sends and the words a failure is reported in; the
-- store's operations against a daemon in memory that records what it is
-- sent, and how its connection fails and is replaced; the connection a
-- socket makes, or on Windows a named pipe; and evaluation and adds
-- against a daemon serving a store of its own.
module Test.DaemonStore
  ( testDaemonStore,
    testDaemonStoreIO,
    plantPath,
    rootPath,
    withRefusingDaemon,
  )
where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, myThreadId, threadDelay, yield)
import Control.Concurrent.Async (Async, async, asyncThreadId, cancel, poll, wait, withAsync)
import Control.Concurrent.Chan (newChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception (AsyncException (UserInterrupt), ErrorCall (..), Exception, IOException, SomeException, bracket, catch, displayException, finally, onException, throwIO, try)
import Control.Monad (forM_, void, when)
import Control.Monad.Except (ExceptT (..), runExceptT, withExceptT)
import Control.Monad.IO.Class (liftIO)
import DaemonLink (daemonAddress)
import qualified DaemonLink as Link
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft, isRight)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, isSuffixOf, nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Foreign.C.Error (Errno (..), eAGAIN, eNOENT, eSRCH)
import Foreign.C.Types (CLong (..))
import GHC.Conc (BlockReason (..), ThreadStatus (..), threadStatus)
import GHC.IO.Exception (ioe_errno)
import HttpFixture (Reply (..), httpResponse, withBinaryCache, withHttpServer)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), SocketType (Stream), accept, bind, close, connect, defaultProtocol, listen, socket)
import Network.Socket.ByteString (recv, sendAll)
import Nix.Builder (BuildStop (..), defaultBuildConfig)
import Nix.Builder.BuildUser (ProcessPrivilege (..))
import Nix.Builder.Sandbox (SandboxMode (..))
import Nix.Builder.Settings (MachineDefaults (..), UserPool (..), settingsBuildConfig)
import Nix.CacheDirectory (cacheInfoFileName, cacheInfoText, directoryUrl)
import Nix.Config (AssignedSettings (..), DefaultUse (..), NixConfig (..), StringSetValue (..), defaultNixConfig)
import qualified Nix.Daemon.Client as Client
import Nix.Daemon.ClientStore
  ( Collector (..),
    Connector,
    DaemonAddress (..),
    DaemonOpFailure (..),
    DaemonStoreConfig (..),
    clientSettings,
    daemonAddressPath,
    daemonOperation,
    daemonStoreName,
    derivationAddOrder,
    dialDaemon,
    evalWriteRequest,
    flatMethod,
    narMethod,
    opFailureText,
    openFailureText,
    previouslyFailedText,
    textMethod,
    withDaemonCollector,
    withDaemonFixedOutputs,
    withDaemonPushSource,
    withDaemonSession,
    withDaemonStore,
  )
import qualified Nix.Daemon.Connection as Conn
import Nix.Daemon.Dial (closeDaemonConnection, connectDaemon, connectFailureText, connectionTransport, unservedText)
import Nix.Daemon.Gate (acquireShared, newGate, withExclusive, withShared)
import qualified Nix.Daemon.Listen as Listen
import Nix.Daemon.LocalStore (Collection (..), PollInterval (..), collectionOf, gatedStore, newServedStore, newUploadHold, pollingEvery, serveLocal)
import qualified Nix.Daemon.Ops as Ops
import Nix.Daemon.Pipe (PipeMissing (..))
import qualified Nix.Daemon.Protocol as Proto
import Nix.DependencyGraph (DepNode (..))
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..), currentPlatform, drvFile, drvFileATerm, drvFileDerivation, drvFilePath, inputAddressed, toATerm)
import Nix.Eval (NixValue (..), unrestrictedPolicy)
import Nix.Eval.IO (EvalState (..), SessionStore (..), newEvalStateWith, sourceCopies)
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, makeFixedOutputPath, makeSourcePath, makeTextPath, sha256Algo, sha256Digest)
import Nix.Host (currentHost)
import Nix.Key (SecretKey, ed25519SeedBytes)
import Nix.Logger (ActivityStart (..), Logger, plainLogger)
import qualified Nix.Profile.Generation as Gen
import qualified Nix.Profile.Manifest as Manifest
import Nix.Push (PushCompression (..), PushSummary (..))
import Nix.Push.Directory (DirectoryPush (..), pushToDirectory)
import Nix.Push.Source (PushSource (..), PushedPath (..), localPushSource)
import Nix.Realise (ClosureOutcome (..), MissingPaths (..))
import Nix.Refusal (Refusal (..))
import Nix.Store (DeadPath (..), GcRoot (..), LeaseLost (..), LockPlacement (..), PathRegistration (..), Store (..), UnusedLinks (..), addFileRoot, addToStore, autoRootsDir, canonicalizeMetadata, closeStore, deleteStorePaths, drvReferences, findRoots, gcLockFilePath, gcRootsDir, isValid, lockPlacement, openDaemonStore, openStore, pathLockFilePath, prepareLockDirectory, queryReferences, registerPath, registrationFor, specificStillAliveMessage, storeEntryName)
import Nix.Store.CaseSensitive (processCaseHack)
import Nix.Store.DB (RegistrationTime (..), Ultimate (..))
import Nix.Store.Import (SourceMethod (..), SourceRead (..), readSourceAdd, sourceAddPath)
import Nix.Store.Lock (LockMode (..), releasePathLock, tryAcquireLockFileWith)
import Nix.Store.Ops (Derivers (..), EvalObjects (..), EvalWrite (..), EvalWrites (..), MadeOps (..), StoreOps (..), StoreQueries (..), holdPaths, madeAnotherPath, withLocalStore)
import Nix.Store.Optimise (fileNames)
import Nix.Store.Path (StoreDir (..), StoreWriteMode (..), badStorePathText, defaultStoreDir, parseStorePath, storePathBasename, storePathToFilePath, storePathToText)
import Nix.Store.Path.Internal (StorePath (..))
import Nix.Store.Refusal (StoreRefusal (..), untracedRefusal)
import Nix.Substituter (OpeningScope (..))
import Nix.Trust.Fetch (FixedOutputStore (..), fetchAndScan)
import Nix.Trust.Scan (scanFetched)
import qualified NovaCache.Hash as CHash
import qualified NovaCache.NAR as NAR
import qualified NovaCache.Signing as Signing
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (ioeGetErrorString, ioeSetErrorString, mkIOError, resourceVanishedErrorType)
import qualified System.Info as SI
import qualified System.OsPath as OP
import qualified System.Process as Proc
import System.Timeout (timeout)
import Test.Daemon (holdValid, refusedBuildReport, socketTestMicros, withSocketDaemon)
import Test.DaemonClient (Logged (..), Standing (..), barPath, channelTransport, eventLogger, fooPath, missingPath, sampleInfo, serverConfigAt, standing, withNarHash)
import Test.Harness (TestResult (..), andThen, assertEqual, cannotCheckMessage, evalNixIOIn, forceRemoveIfExists, mkTestBuildDrv, narRequest, quickCheckPasses, runTest, runTestM, servedNar, servedPaths, symlinksAvailable, testWithShell, throwawaySecretKey)
import Test.Push (cacheListing)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Without a connection
-- ---------------------------------------------------------------------------

-- | The order derivations are added in, the spellings an add is sent in,
-- and the words a failure is reported in.
testDaemonStore :: IO [Bool]
testDaemonStore = do
  putStrLn "daemon/client-store"
  sequence
    [ runTestM "derivations are added with everything each one refers to before it" $
        quickCheckPasses (QC.forAll genDerivations inputsFirst),
      runTest "an input derivation and a source come before what names them, whatever the order of their keys" $
        let early = StorePath (T.replicate 32 "0") "early.drv"
            late = StorePath (T.replicate 32 "z") "late.drv"
            earlyByName = StorePath (T.replicate 32 "1") "early-by-name.drv"
            lateByName = StorePath (T.replicate 32 "y") "late-by-name.drv"
            recipes =
              [ (early, recipe "early" [late] []),
                (late, recipe "late" [] []),
                (earlyByName, recipe "early-by-name" [] [lateByName]),
                (lateByName, recipe "late-by-name" [] [])
              ]
         in assertEqual "order" (Right [late, early, lateByName, earlyByName]) (map (\(path, _, _) -> path) <$> derivationAddOrder (recorded recipes)),
      runTest "a recorded derivation that names no path, or does not parse, is refused in words that name it" $
        let key = storePathToText defaultStoreDir (StorePath (T.replicate 32 "0") "garbled.drv")
         in assertEqual "no path" (Left "no store path: not a path") (void <$> derivationAddOrder (Map.singleton "not a path" (toATerm (recipe "x" [] []))))
              `andThen` assertEqual "no parse" (Left ("error parsing derivation '" <> key <> "': ATerm parse error: expected 'D' but got 'n'")) (void <$> derivationAddOrder (Map.singleton key "not a derivation"))
              `andThen` assertEqual "nothing recorded" (Right []) (void <$> derivationAddOrder Map.empty),
      runTest "an evaluation's write is asked for in upstream's spellings, a text alone naming references" $
        assertEqual "text" (Ops.AddToStoreRequest "n" "text:sha256" (Set.singleton fooPath) Ops.NoRepair) (evalWriteRequest (TextWrite "n" (Set.singleton fooPath) "contents"))
          `andThen` assertEqual "recursive" (Ops.AddToStoreRequest "n" "fixed:r:sha256" Set.empty Ops.NoRepair) (evalWriteRequest (NarWrite "n" "contents"))
          `andThen` assertEqual "flat" (Ops.AddToStoreRequest "n" "fixed:sha256" Set.empty Ops.NoRepair) (evalWriteRequest (FlatWrite "n" "contents"))
          `andThen` assertEqual "spellings" ("text:sha256", "fixed:r:sha256", "fixed:sha256") (textMethod, narMethod, flatMethod),
      runTest "the settings a client sends come from its configuration, cores 0 where it sets none as upstream's client sends its own default, upstream's defaults for the rest, and as overrides the store settings a source set" $
        let configured = defaultNixConfig {ncKeepFailed = True, ncFallback = True, ncCores = Just 2}
            sent keepFailed tryFallback cores = Ops.ClientSettings keepFailed False tryFallback (Proto.Verbosity 3) 1 0 True cores True Map.empty
            overridden = configured {ncSandbox = Just SandboxDisabled, ncSubstituters = ["https://cache.example"], ncRestrictEval = True}
            assigned = assignedNames ["sandbox", "substituters", "restrict-eval", "keep-failed", "cores"]
         in assertEqual "configured" (sent True True 2) (clientSettings noneAssigned configured)
              `andThen` assertEqual "defaults" (sent False False 0) (clientSettings noneAssigned defaultNixConfig)
              `andThen` assertEqual "zero set" (sent False False 0) (clientSettings noneAssigned defaultNixConfig {ncCores = Just 0})
              `andThen` assertEqual "overrides" ((sent True True 2) {Ops.csOverrides = Map.fromList [("sandbox", "false"), ("substituters", "https://cache.example")]}) (clientSettings assigned overridden)
              `andThen` assertEqual "unset cores" 0 Ops.unsetCores
              `andThen` assertEqual "not substituting" False (Ops.csUseSubstitutes (clientSettings noneAssigned defaultNixConfig {ncSubstitute = False})),
      runTest "a connection that cannot be made or opened, and a refusal, are worded as upstream words them" $
        let socketAddress = DefaultSocket "/s"
            named = NamedSocket "/run/s"
         in assertEqual "connect" ("cannot connect to " <> connectEndpoint <> " at \"/s\": Connection refused") (connectFailureText "/s" "Connection refused")
              `andThen` assertEqual "previously failed" "opening a connection to remote store 'daemon' previously failed" (previouslyFailedText socketAddress)
              `andThen` assertEqual "previously failed, named" "opening a connection to remote store 'unix:///run/s' previously failed" (previouslyFailedText named)
              `andThen` assertEqual "open" "cannot open connection to remote store 'daemon': error: Nix daemon disconnected unexpectedly (maybe it crashed?)" (openFailureText socketAddress (Client.ConnectionLost Client.disconnectedMessage))
              `andThen` assertEqual "open, named" "cannot open connection to remote store 'unix:///run/s': error: no" (openFailureText named (Client.DaemonFailed (Ops.daemonError "no")))
              `andThen` assertEqual "refused" "the store refuses this" (opFailureText (DaemonRefused (Ops.daemonError "the store refuses this")))
              `andThen` assertEqual "link" "gone" (opFailureText (LinkFailed "gone"))
              `andThen` assertEqual "names" ("daemon", "unix:///run/s") (daemonStoreName socketAddress, daemonStoreName named)
              `andThen` assertEqual "encoded names" ("unix:///run/a%20b:c@d/100%25/~s_-.", "unix:///caf%C3%A9/s") (daemonStoreName (NamedSocket "/run/a b:c@d/100%/~s_-."), daemonStoreName (NamedSocket "/caf\xC3\xA9/s"))
              `andThen` assertEqual "path" "/run/s" (daemonAddressPath named),
      runTest "where the service's pipe is missing, the reason goes on with what that says of the service" $
        let because missing = unservedText missing "No pipe."
         in assertEqual "another failure" "No pipe." (because NotMissing)
              `andThen` assertEqual "missing at once" "No pipe. The service nova-nix, which listens there, is stopped, and Windows starts it for no command, as while an install, an upgrade or an uninstall changes it: wait for that command, or run it again if it was cut short; otherwise an administrator sets the service up again with nova-nix daemon install and the --store it was installed with" (because MissingAtOnce)
              `andThen` assertEqual "missing after a wait" "No pipe. The service nova-nix, which listens there, was asked to start and has not: it says why in the Application event log, under the source nova-nix; try again, and if it stays so, an administrator starts it with: Start-Service nova-nix" (because MissingAfterWait)
    ]

-- | What a connection to the daemon is to on this platform, in the
-- words of a failure to make one.
connectEndpoint :: Text
connectEndpoint = if onWindows then "named pipe" else "socket"

-- | What a connector to a daemon nobody listens for at an address says of
-- it, as a connection to the daemon says it.
refusedAt :: DaemonAddress -> Text
refusedAt address = connectFailureText (TE.decodeUtf8Lenient (daemonAddressPath address)) "Connection refused"

-- | Whether this is Windows, where the daemon listens on a named pipe and
-- not a Unix socket.
onWindows :: Bool
onWindows = SI.os == "mingw32"

-- | A derivation as evaluation records it, in the order to add it: its
-- path, the derivation, and its ATerm.
type Recorded = (StorePath, Derivation, BS.ByteString)

-- | Derivations as evaluation records them: each ATerm by the text of its
-- path.
recorded :: [(StorePath, Derivation)] -> Map.Map Text BS.ByteString
recorded recipes = Map.fromList [(storePathToText defaultStoreDir path, toATerm drv) | (path, drv) <- recipes]

-- | A derivation that names input derivations and sources, whose name
-- makes it differ from another.
recipe :: Text -> [StorePath] -> [StorePath] -> Derivation
recipe name inputs sources =
  Derivation
    { drvOutputs = [DerivationOutput "out" (StorePath (T.replicate 32 "c") (name <> "-out")) "" ""],
      drvInputDrvs = Map.fromList [(input, ["out"]) | input <- inputs],
      drvInputSrcs = sort sources,
      drvPlatform = X86_64_Linux,
      drvBuilder = "/bin/sh",
      drvArgs = [],
      drvEnv = Map.singleton "name" (TE.encodeUtf8 name)
    }

-- | Derivations, each naming some of those generated before it as inputs
-- and some as sources, and an input that is not among them.  The paths'
-- hashes are random, so the order of their keys is unrelated to which
-- names which.
genDerivations :: QC.Gen [(StorePath, Derivation)]
genDerivations = do
  count <- QC.choose (0, 8)
  hashes <- QC.vectorOf count (T.pack <$> QC.vectorOf 32 (QC.elements nix32Alphabet))
  let paths = [StorePath hash ("d" <> T.pack (show index) <> ".drv") | (index, hash) <- zip [0 :: Int ..] (nub hashes)]
      outside = StorePath (T.replicate 32 "a") "outside.drv"
  mapM
    ( \(position, path) -> do
        inputs <- QC.sublistOf (take position paths)
        sources <- QC.sublistOf (take position paths)
        pure (path, recipe (spName path) (outside : inputs) sources)
    )
    (zip [0 ..] paths)
  where
    nix32Alphabet = "0123456789abcdfghijklmnpqrsvwxyz"

-- | Whether the order derivations are added in places each once, each
-- after every derivation of the map that it names, and keeps what was
-- recorded.
inputsFirst :: [(StorePath, Derivation)] -> QC.Property
inputsFirst recipes = case derivationAddOrder (recorded recipes) of
  Left refusal -> QC.counterexample (T.unpack refusal) False
  Right order ->
    let paths = [path | (path, _, _) <- order]
        position = Map.fromList (zip paths [0 :: Int ..])
        before dependency dependent = case (Map.lookup dependency position, Map.lookup dependent position) of
          (Just earlier, Just later) -> earlier < later
          _ -> True
     in QC.conjoin
          [ QC.counterexample "each derivation once" (sort paths QC.=== sort (map fst recipes)),
            QC.counterexample "references first" (and [before reference path | (path, drv, _) <- order, reference <- drvReferences drv]),
            QC.counterexample "what was recorded" (Map.fromList [(path, (drv, aterm)) | (path, drv, aterm) <- order] QC.=== Map.fromList [(path, (drv, toATerm drv)) | (path, drv) <- recipes])
          ]

-- ---------------------------------------------------------------------------
-- A daemon in memory
-- ---------------------------------------------------------------------------

-- | What the daemon in memory holds, and every upload it was sent.
data Held = Held
  { heldValid :: !(Map.Map StorePath Proto.UnkeyedValidPathInfo),
    heldUploads :: ![Upload],
    -- | The temporary roots and the validity queries the daemon was asked,
    -- in order.
    heldCalls :: ![Called],
    -- | The settings the client had sent when each validity query came, in
    -- order: none before it has sent any.
    heldSettings :: ![Maybe Ops.ClientSettings],
    -- | The builds the daemon was asked for, in order: what to build and
    -- in which mode.
    heldBuilds :: ![([Proto.DerivedPath], Proto.BuildMode)],
    -- | The bytes of each link the daemon was asked to root, in order.
    heldIndirectRoots :: ![BS.ByteString],
    -- | What the daemon reports while it builds, and the error it ends a
    -- build with, if it fails the build.
    heldBuildReport :: ![Ops.LogEvent],
    heldBuildFailure :: !(Maybe Proto.DaemonError),
    -- | The result the daemon gives for each opaque path it is asked to
    -- realise, none for a path not here.
    heldResults :: !(Map.Map StorePath Proto.BuildResult),
    -- | The valid derivations the daemon knows with an output at a path,
    -- none for a path not here.
    heldDerivers :: !(Map.Map StorePath (Set StorePath))
  }

-- | What the daemon in memory was asked: to root a path, which paths it
-- holds, a path's record, which paths a substituter offers, and to make
-- a path valid.
data Called
  = TempRooted !StorePath
  | Queried !(Set StorePath)
  | InfoQueried !StorePath
  | OfferQueried !(Set StorePath)
  | Ensured !StorePath
  deriving (Eq, Show)

-- | An upload as the daemon in memory was sent it.
data Upload = Upload
  { upName :: !BS.ByteString,
    upMethod :: !Proto.ContentAddressMethod,
    upAlgo :: !Text,
    upReferences :: !(Set StorePath),
    upBytes :: !BS.ByteString
  }
  deriving (Eq, Show)

-- | The path the daemon in memory makes of an upload, or why it refuses.
type PathFor = Ops.DumpUpload -> BS.ByteString -> Either Proto.DaemonError StorePath

-- | How the daemon in memory refuses to make valid a path it does not
-- hold.
unensuredText :: StorePath -> Text
unensuredText path = "no substituter holds " <> spName path

-- | The path an upload's content makes, as the daemon makes it.
contentPath :: PathFor
contentPath upload bytes = first (Ops.daemonError . badStorePathText) $ case Ops.duMethod upload of
  Proto.TextMethod -> makeTextPath name digest (Set.toList (Ops.duReferences upload))
  Proto.FixedMethod NarIngestion -> makeSourcePath name digest (Ops.duReferences upload)
  Proto.FixedMethod FlatIngestion -> makeFixedOutputPath name "sha256" FlatIngestion digest
  where
    name = TE.decodeUtf8Lenient (Ops.duName upload)
    digest = sha256Digest bytes

-- | A store that refuses what a test does not ask of it.
unavailableStore :: Ops.DaemonStore IO
unavailableStore =
  Ops.DaemonStore
    { Ops.dsIsValidPath = \_ _ -> pure (Left notHere),
      Ops.dsQueryValidPaths = \_ _ _ -> pure (Left notHere),
      Ops.dsQuerySubstitutablePaths = \_ _ -> pure (Left notHere),
      Ops.dsQueryReferrers = \_ _ -> pure (Left notHere),
      Ops.dsQueryValidDerivers = \_ _ -> pure (Left notHere),
      Ops.dsQueryDerivationOutputMap = \_ _ -> pure (Left notHere),
      Ops.dsQueryAllValidPaths = \_ -> pure (Left notHere),
      Ops.dsQueryPathInfo = \_ _ -> pure (Left notHere),
      Ops.dsQueryMissing = \_ _ -> pure (Left notHere),
      Ops.dsAddToStore = \_ _ -> pure (Ops.Taken (Left notHere)),
      Ops.dsAddToStoreNar = \_ _ _ _ -> pure (Ops.Taken (Left notHere)),
      Ops.dsBuildPaths = \_ _ _ -> pure (Left notHere),
      Ops.dsBuildPathsWithResults = \_ _ _ -> pure (Left notHere),
      Ops.dsEnsurePath = \_ _ -> pure (Left notHere),
      Ops.dsAddTempRoot = \_ _ -> pure (Left notHere),
      Ops.dsAddIndirectRoot = \_ _ -> pure (Left notHere),
      Ops.dsFindRoots = \_ _ -> pure (Left notHere),
      Ops.dsCollectGarbage = \_ _ -> pure (Left notHere),
      Ops.dsOptimiseStore = \_ -> pure (Left notHere),
      Ops.dsVerifyStore = \_ _ _ -> pure (Left notHere),
      Ops.dsAddSignatures = \_ _ _ -> pure (Left notHere),
      Ops.dsNarFromPath = \_ _ -> pure (Left notHere)
    }
  where
    notHere = Ops.daemonError "not in these tests"

-- | The daemon in memory: it answers which paths are valid and a path's
-- info, takes temporary roots and indirect roots, records every dump it is
-- sent and every build it is asked for, makes the path 'PathFor' says,
-- and makes valid only a path it holds, refusing any other with
-- 'unensuredText'.
fakeDaemonStore :: Proto.NarHash -> PathFor -> IORef Held -> Ops.DaemonStore IO
fakeDaemonStore narHash pathFor state =
  unavailableStore
    { Ops.dsQueryValidPaths = \work _ paths -> do
        modifyIORef' state (\held -> held {heldCalls = heldCalls held ++ [Queried paths], heldSettings = heldSettings held ++ [Ops.connClient (Ops.workSettings work)]})
        Right . Set.intersection paths . Map.keysSet . heldValid <$> readIORef state,
      Ops.dsAddTempRoot = \_ path -> Right () <$ modifyIORef' state (\held -> held {heldCalls = heldCalls held ++ [TempRooted path]}),
      Ops.dsEnsurePath = \_ path -> do
        modifyIORef' state (\held -> held {heldCalls = heldCalls held ++ [Ensured path]})
        holds <- Map.member path . heldValid <$> readIORef state
        pure (if holds then Right () else Left (Ops.daemonError (unensuredText path))),
      Ops.dsAddIndirectRoot = \_ bytes -> Right () <$ modifyIORef' state (\held -> held {heldIndirectRoots = heldIndirectRoots held ++ [bytes]}),
      Ops.dsBuildPaths = \work targets mode -> do
        modifyIORef' state (\held -> held {heldBuilds = heldBuilds held ++ [(targets, mode)]})
        held <- readIORef state
        traverse_ (Ops.workReport work) (heldBuildReport held)
        pure (maybe (Right ()) Left (heldBuildFailure held)),
      Ops.dsQueryPathInfo = \_ path -> do
        modifyIORef' state (\held -> held {heldCalls = heldCalls held ++ [InfoQueried path]})
        Right . Map.lookup path . heldValid <$> readIORef state,
      Ops.dsIsValidPath = \_ path -> Right . Map.member path . heldValid <$> readIORef state,
      Ops.dsQueryAllValidPaths = \_ -> Right . Map.keysSet . heldValid <$> readIORef state,
      Ops.dsQueryValidDerivers = \_ path -> Right . Map.findWithDefault Set.empty path . heldDerivers <$> readIORef state,
      Ops.dsQuerySubstitutablePaths = \_ paths -> do
        modifyIORef' state (\held -> held {heldCalls = heldCalls held ++ [OfferQueried paths]})
        pure (Right Set.empty),
      Ops.dsBuildPathsWithResults = \_ targets mode -> do
        modifyIORef' state (\held -> held {heldBuilds = heldBuilds held ++ [(targets, mode)]})
        held <- readIORef state
        pure (Right [Proto.KeyedBuildResult target result | target@(Proto.DerivedOpaque path) <- targets, Just result <- [Map.lookup path (heldResults held)]]),
      Ops.dsAddToStore = \_ upload -> pure (collecting (finish upload))
    }
  where
    finish upload bytes = do
      let received = Upload (Ops.duName upload) (Ops.duMethod upload) (Ops.duAlgo upload) (Ops.duReferences upload) bytes
      modifyIORef' state (\held -> held {heldUploads = heldUploads held ++ [received]})
      case pathFor upload bytes of
        Left refusal -> pure (Left refusal)
        Right path -> do
          let info = sampleInfo narHash (Ops.duReferences upload)
          Right (Proto.ValidPathInfo path info) <$ modifyIORef' state (\held -> held {heldValid = Map.insert path info (heldValid held)})
    collecting finishWith = Ops.Taking (more BS.empty) (finishWith BS.empty) (pure ())
      where
        more held chunk = pure (Ops.Taking (more (held <> chunk)) (finishWith (held <> chunk)) (pure ()))

-- | How many connections a connector made, and how many it closed.
data Dials = Dials
  { dialsMade :: !(IORef Int),
    dialsClosed :: !(IORef Int)
  }

newDials :: IO Dials
newDials = Dials <$> newIORef 0 <*> newIORef 0

-- | How many connections a daemon in memory was given, and how many were
-- closed.
dialCounts :: Dials -> IO (Int, Int)
dialCounts dials = (,) <$> readIORef (dialsMade dials) <*> readIORef (dialsClosed dials)

-- | A connector to a daemon in memory: each connection is served, as the
-- function given serves it, on a thread of its own, and closing it ends
-- the daemon's input and waits for the thread.
memoryConnector :: Dials -> (Conn.Transport IO -> IO Conn.ConnectionEnd) -> Connector
memoryConnector dials = memoryConnectorWith dials (\_ -> pure ())

-- | 'memoryConnector' that gives the thread serving each connection to
-- the function given, as the connection is made, for a test to stop it,
-- and whose daemon end tells that the client has gone once the client has
-- closed the connection.
memoryConnectorWith :: Dials -> (Async Conn.ConnectionEnd -> IO ()) -> (Conn.Transport IO -> IO Conn.ConnectionEnd) -> Connector
memoryConnectorWith dials registered serve = do
  modifyIORef' (dialsMade dials) (+ 1)
  toDaemon <- newChan
  toClient <- newChan
  open <- newIORef True
  channels <- channelTransport toDaemon toClient
  clientTransport <- channelTransport toClient toDaemon
  running <- async (serve channels {Conn.transportConnected = readIORef open} `finally` writeChan toClient Nothing)
  registered running
  pure (Right (clientTransport, modifyIORef' (dialsClosed dials) (+ 1) *> writeIORef open False *> writeChan toDaemon Nothing *> void (wait running)))

-- | Run an action against a daemon in memory that holds nothing and
-- refuses every upload with the error given, served on a socket in the
-- directory, or on Windows a pipe of its own ("DaemonLink"), as a command
-- the suite runs reaches a daemon; the action is given its address.  The
-- daemon answers what comes before an upload as 'fakeDaemonStore' does,
-- trusts every client, and stops once the action is done.
withRefusingDaemon :: FilePath -> Proto.DaemonError -> (String -> IO a) -> IO (Either Text a)
withRefusingDaemon dir refusal action = case Proto.narHashFromDigest (sha256Digest "") of
  Nothing -> pure (Left "a SHA-256 digest made no NAR hash")
  Just narHash -> do
    Dir.createDirectoryIfMissing True dir
    state <- newIORef (Held Map.empty [] [] [] [] [] [] Nothing Map.empty Map.empty)
    auth <- Listen.authSettingsFor defaultNixConfig
    let serve trust = Conn.serveConnection (serverConfigAt daemonVersion) trust (fakeDaemonStore narHash (\_ _ -> Left refusal) state)
    daemonAddress dir >>= \case
      Nothing -> pure (Left "the daemon's address has no spelling as bytes")
      Just address ->
        Listen.openListener address >>= \case
          Left failure -> pure (Left (Listen.listenFailureText failure))
          Right listener -> do
            stopped <- newEmptyMVar
            thread <- forkFinally (Listen.serveListener quietLogger (Listen.DaemonOptions Listen.ForceTrusted auth serve) listener) (\_ -> putMVar stopped ())
            (Right <$> action (BS8.unpack address)) `finally` (killThread thread *> takeMVar stopped *> Listen.closeListener listener)

-- | Whether the transport a daemon is given over a real connection, a
-- socket or on Windows a named pipe, says its client is there: it does
-- while the client holds its end, and on a pipe it says the client has
-- gone once the client has closed its end.  A socket's transport cannot
-- tell, and says the client is there, as a client that hangs up is told to
-- the thread serving it by the exception the listener throws.
clientPresence :: FilePath -> IO TestResult
clientPresence dir = do
  Dir.createDirectoryIfMissing True dir
  auth <- Listen.authSettingsFor defaultNixConfig
  daemonAddress dir >>= \case
    Nothing -> pure (Fail "the daemon's address has no spelling as bytes")
    Just address ->
      Listen.openListener address >>= \case
        Left failure -> pure (Fail (Listen.listenFailureText failure))
        Right listener -> do
          served <- newEmptyMVar
          finished <- newEmptyMVar
          stopped <- newEmptyMVar
          let serve _ transport = putMVar served transport *> takeMVar finished $> Conn.ClientClosed
          thread <- forkFinally (Listen.serveListener quietLogger (Listen.DaemonOptions Listen.ForceTrusted auth serve) listener) (\_ -> putMVar stopped ())
          presence address served `finally` (killThread thread *> takeMVar stopped *> Listen.closeListener listener)
  where
    presence address served = do
      link <- Link.connectDaemon address
      timeout stateWaitMicros (takeMVar served) >>= \case
        Nothing -> Fail "the daemon did not serve the connection" <$ Link.linkClose link
        Just transport -> do
          whileOpen <- Conn.transportConnected transport
          Link.linkClose link
          gone <- if onWindows then timeout stateWaitMicros (untilGone transport) else pure (Just ())
          pure (assertEqual "while the client held its end" True whileOpen `andThen` assertEqual "once the client had closed it, where the transport can tell" (Just ()) gone)
    untilGone transport = Conn.transportConnected transport >>= \there -> when there (threadDelay statePollMicros *> untilGone transport)

-- | The daemon in memory, and a connector to it.
data FakeDaemon = FakeDaemon
  { fakeHeld :: !(IORef Held),
    fakeDials :: !Dials,
    fakeConnector :: !Connector
  }

-- | The version the daemon command serves: the newest, with the one
-- feature its codec carries and not the one that stops a client sending
-- settings.
daemonVersion :: Proto.Version
daemonVersion = Proto.Version Proto.latestVersionNumber (Set.singleton Proto.featureRealisationWithPath)

-- | A daemon in memory that holds the paths given, with their references,
-- and makes the paths 'PathFor' says.
newFakeDaemon :: Proto.NarHash -> PathFor -> [(StorePath, Set StorePath)] -> IO FakeDaemon
newFakeDaemon narHash = newFakeDaemonServing narHash daemonVersion

-- | 'newFakeDaemon' offering a version.
newFakeDaemonServing :: Proto.NarHash -> Proto.Version -> PathFor -> [(StorePath, Set StorePath)] -> IO FakeDaemon
newFakeDaemonServing narHash version pathFor valid = do
  state <- newIORef (Held (Map.fromList [(path, sampleInfo narHash references) | (path, references) <- valid]) [] [] [] [] [] [] Nothing Map.empty Map.empty)
  dials <- newDials
  let serve = Conn.serveConnection (serverConfigAt version) Proto.Trusted (fakeDaemonStore narHash pathFor state)
  pure (FakeDaemon state dials (memoryConnector dials serve))

-- | The store a command is given over a daemon, reading its files from a
-- directory.
storeConfig :: StoreDir -> DaemonStoreConfig
storeConfig dir =
  DaemonStoreConfig
    { dscAddress = DefaultSocket "/run/nix/daemon-socket/socket",
      dscFileDir = dir,
      dscSettings = clientSettings noneAssigned defaultNixConfig,
      dscLogger = quietLogger
    }

-- | No setting a source set.
noneAssigned :: AssignedSettings
noneAssigned = AssignedSettings Set.empty

-- | Settings a source set.
assignedNames :: [ByteString] -> AssignedSettings
assignedNames = AssignedSettings . Set.fromList

-- | The directory a test gives a store whose files it never reads.
unusedDir :: StoreDir
unusedDir = StoreDir "/nonexistent/nn-daemon-store"

-- | A logger that says nothing.
quietLogger :: Logger
quietLogger = plainLogger (\_ _ -> pure ()) (const (pure ()))

-- | Run an action with an empty scratch directory under the temporary
-- directory, removed after.
withScratch :: FilePath -> (FilePath -> IO a) -> IO a
withScratch name action = do
  tmp <- Dir.getTemporaryDirectory
  let dir = tmp </> name
  forceRemoveIfExists dir
  Dir.createDirectoryIfMissing True dir
  action dir `finally` forceRemoveIfExists dir

-- | A derivation as evaluation makes it, named and recorded with the path
-- its ATerm and references make.
recordedDerivation :: Text -> [StorePath] -> [StorePath] -> Either Text Recorded
recordedDerivation name inputs sources = do
  file <- first badStorePathText (drvFile name (recipe name inputs sources))
  pure (drvFilePath file, drvFileDerivation file, drvFileATerm file)

-- | An input derivation, and a derivation naming it whose path sorts
-- before the input's, so that adding in the order of the keys would add
-- the dependent first.
dependentSortingFirst :: Either Text (Recorded, Recorded)
dependentSortingFirst = do
  input@(inputPath, _, _) <- recordedDerivation "input" [] []
  candidates <- traverse (\index -> recordedDerivation ("dependent" <> T.pack (show index)) [inputPath] []) [1 .. dependentCount]
  dependent <- maybe (Left "no dependent derivation sorts before its input") Right (find (\(path, _, _) -> path < inputPath) candidates)
  pure (input, dependent)

-- | How many derivations name an input at once: each sorts before it with
-- probability one half, so that none does is vanishingly unlikely.
dependentCount :: Int
dependentCount = 64

-- | The derivations as the map evaluation records them is keyed.
derivationMap :: [Recorded] -> Map.Map Text BS.ByteString
derivationMap derivations = Map.fromList [(storePathToText defaultStoreDir path, aterm) | (path, _, aterm) <- derivations]

-- | The upload that adds a derivation: its name, as a text that refers to
-- what it refers to.
derivationUpload :: Recorded -> Upload
derivationUpload (path, drv, aterm) = Upload (TE.encodeUtf8 (spName path)) Proto.TextMethod "sha256" (Set.fromList (drvReferences drv)) aterm

-- | What an evaluation made, as a command adds it.
noObjects :: EvalObjects
noObjects = EvalObjects Map.empty Map.empty Map.empty

-- ---------------------------------------------------------------------------
-- With a connection
-- ---------------------------------------------------------------------------

-- | The store's operations against a daemon in memory, the connection a
-- socket makes, and evaluation and adds against a daemon serving a store
-- of its own.
testDaemonStoreIO :: IO [Bool]
testDaemonStoreIO = do
  putStrLn "daemon/client-store-sessions"
  sockets <- socketTests
  memory <- withNarHash "daemon/client-store-sessions" (\narHash -> concat <$> sequence [memoryTests narHash, unreadableTests narHash, walkRefusalTests narHash, pushTrustTests narHash])
  served <- servedTests
  collection <- collectionTests
  gating <- gatingTests
  pure (sockets <> memory <> served <> collection <> gating)

-- | A connection to the daemon at an address, made and closed.
socketTests :: IO [Bool]
socketTests = do
  raw <- rawSocketTests
  rest <-
    sequence
      [ runTestM "an address nobody listens at and one that cannot name a daemon fail to connect, in upstream's words and the platform's reason" $
          if onWindows
            then do
              let absentPipe = "\\\\.\\pipe\\nn-dial-absent"
                  notPipe = BS.replicate 300 97
              absent <- connectsTo absentPipe
              long <- connectsTo notPipe
              pure $
                assertEqual "absent" True (either (connectFailureText (TE.decodeUtf8Lenient absentPipe) "CreateFileW: " `T.isPrefixOf`) (const False) absent)
                  `andThen` assertEqual "not a pipe" (Left (connectFailureText (TE.decodeUtf8Lenient notPipe) "not a named pipe's path, which is \\\\.\\pipe\\ and a name")) long
            else withScratch "nn-dial" $ \dir -> do
              let stale = dir </> "stale"
                  absentPath = dir </> "absent"
              bound <- socket AF_UNIX Stream defaultProtocol
              bind bound (SockAddrUnix stale)
              close bound
              absent <- connectsTo (BS8.pack absentPath)
              refused <- connectsTo (BS8.pack stale)
              pure $
                assertEqual "absent" (Left ("cannot connect to socket at \"" <> T.pack absentPath <> "\": No such file or directory")) absent
                  `andThen` assertEqual "refused" (Left ("cannot connect to socket at \"" <> T.pack stale <> "\": Connection refused")) refused,
        runTestM "a daemon's transport over a socket, or on Windows a named pipe, says its client is connected while the client holds its end, and on a pipe says it is not once the client has closed it" $
          withScratch "nn-connected" clientPresence,
        runTestM "a store over a daemon listening on a socket, or on Windows a named pipe, reads what the daemon's store holds and adds to it" $
          withSocketDaemon Listen.ForceTrusted id $ \_ address _ -> do
            let daemonAt = NamedSocket address
                config = (storeConfig unusedDir) {dscAddress = daemonAt}
                entry = NAR.NarRegular False "added through the daemon"
            withDaemonStore config (dialDaemon daemonAt) $ \ops -> do
              valid <- sqValidPaths (soQueries ops) (Set.fromList [fooPath, missingPath])
              added <- soAddSourceTree ops "tree" Set.empty entry
              validAfter <- traverse (sqValidPaths (soQueries ops) . Set.singleton) (either (const []) pure added)
              pure $
                assertEqual "valid" (Set.singleton fooPath) valid
                  `andThen` assertEqual "added" (first (untracedRefusal . badStorePathText) (makeSourcePath "tree" (sha256Digest (NAR.serialise entry)) Set.empty)) added
                  `andThen` assertEqual "valid after" (either (const []) (pure . Set.singleton) added) validAfter
      ]
  pure (raw <> rest)

-- | Connect to the daemon at an address and close the connection made, or
-- say why none was.
connectsTo :: ByteString -> IO (Either Text ())
connectsTo address = connectDaemon address >>= either (pure . Left) (\connection -> Right () <$ closeDaemonConnection connection)

-- | A Unix socket's connection, which a test binds and listens on itself
-- or a daemon's listener makes.
rawSocketTests :: IO [Bool]
rawSocketTests
  | onWindows = [] <$ putStrLn "  SKIP  Windows connects to the daemon's named pipe, not a Unix socket a test binds"
  | otherwise = do
      shared <-
        sequence
          [ runTestM "a daemon's socket connects, its transport carries bytes both ways, and a read after the daemon closes is the end" $
              withScratch "nn-dial" $ \dir -> do
                let path = dir </> "socket"
                listener <- socket AF_UNIX Stream defaultProtocol
                ( do
                    bind listener (SockAddrUnix path)
                    listen listener 1
                    connected <- connectDaemon (BS8.pack path)
                    case connected of
                      Left reason -> pure (Fail reason)
                      Right connection -> do
                        (peer, _) <- accept listener
                        let transport = connectionTransport connection
                        sendAll peer "from the daemon"
                        heard <- Conn.transportReceive transport
                        Conn.transportSend transport (BB.byteString "from the client")
                        received <- recv peer 64
                        close peer
                        ended <- Conn.transportReceive transport
                        endedAgain <- Conn.transportReceive transport
                        closeDaemonConnection connection
                        pure $
                          assertEqual "heard" (Just "from the daemon") heard
                            `andThen` assertEqual "received" "from the client" received
                            `andThen` assertEqual "ended" (Nothing, Nothing) (ended, endedAgain)
                  )
                  `finally` close listener,
            runTestM "a daemon listens on, and a client connects to, a socket whose path is too long for a socket address, through its directory, as upstream's do" $
              withScratch "nn-dial" $ \dir -> do
                -- Past the room any system's socket address has: under a
                -- name that fits it, and under one that fits it alone but
                -- not after the link Linux reaches a directory by.
                let level = replicate 50 'd'
                    deep = dir </> level </> level </> level
                short <- servedAt (deep </> "socket")
                long <- servedAt (deep </> replicate 100 'n')
                pure (short `andThen` long),
            runTestM "a program started while a daemon listens, or while a client is connected, does not hold the socket, which is closed on exec as upstream's is" $
              withScratch "nn-dial" $ \dir -> testWithShell $ \shell -> do
                let listened = dir </> "listened"
                    connected = dir </> "connected"
                    -- A program that keeps every descriptor it is started
                    -- with, its standard input a pipe nothing is written
                    -- to, started before a socket is closed and running
                    -- until the action after has run.
                    holder = (Proc.proc (T.unpack shell) ["-c", "read held"]) {Proc.std_in = Proc.CreatePipe}
                    heldOver closeSocket after = bracket (Proc.createProcess holder `finally` closeSocket) Proc.cleanupProcess (const after)
                -- A listening socket some process still holds queues a
                -- client's connection; one that none holds refuses it.
                afterListening <-
                  Listen.openListener (BS8.pack listened) >>= \case
                    Left refusal -> pure (Left (Listen.listenFailureText refusal))
                    Right listener -> heldOver (Listen.closeListener listener) (connectsTo (BS8.pack listened))
                -- The daemon's end of a connection reads the end once no
                -- process holds the client's.
                afterConnecting <-
                  bracket (socket AF_UNIX Stream defaultProtocol) close $ \listener -> do
                    bind listener (SockAddrUnix connected)
                    listen listener 1
                    connectDaemon (BS8.pack connected) >>= \case
                      Left reason -> pure (Left reason)
                      Right connection ->
                        bracket (fst <$> accept listener `onException` closeDaemonConnection connection) close $ \peer ->
                          Right <$> heldOver (closeDaemonConnection connection) (timeout socketTestMicros (recv peer 1))
                pure $
                  assertEqual "a client, once the daemon has stopped listening" (Left ("cannot connect to socket at \"" <> T.pack listened <> "\": Connection refused")) afterListening
                    `andThen` assertEqual "the daemon's end, once the client has closed its own" (Right (Just "")) afterConnecting,
            runTestM "a socket whose file name alone is too long for a socket address is refused, to the daemon and to a client, as upstream refuses it on the system" $
              withScratch "nn-dial" $ \dir -> do
                let path = dir </> replicate 107 'n'
                    quoted = "\"" <> T.pack path <> "\""
                listened <- Listen.openListener (BS8.pack path) >>= either (pure . Left) (\listener -> Right () <$ Listen.closeListener listener)
                connected <- connectsTo (BS8.pack path)
                -- Linux finds the name too long before anything else; on
                -- macOS the child that changes into the directory finds it,
                -- and says no more.
                pure $
                  if SI.os == "linux"
                    then
                      assertEqual "listen" (Left (Listen.SocketFailure ("socket path " <> quoted <> " is too long"))) listened
                        `andThen` assertEqual "connect" (Left ("socket path " <> quoted <> " is too long")) connected
                    else
                      assertEqual "listen" (Left (Listen.SocketFailure ("cannot bind to socket at " <> quoted))) listened
                        `andThen` assertEqual "connect" (Left ("cannot connect to socket at " <> quoted)) connected,
            runTestM "a daemon whose socket's directory cannot be made fails in upstream's words, naming the directory" $
              withScratch "nn-dial" $ \dir -> do
                -- A regular file above the socket's directory, which no
                -- directory can be made under.
                let file = dir </> "file"
                    directory = file </> "sub"
                writeFile file "not a directory"
                listened <- Listen.openListener (BS8.pack (directory </> "socket")) >>= either (pure . Left) (\listener -> Right () <$ Listen.closeListener listener)
                pure (assertEqual "listen" (Left (Listen.SocketFailure ("creating directory \"" <> T.pack directory <> "\": Not a directory"))) listened),
            runTestM "a client connecting to a socket too long for a socket address under a directory that is not there fails with the system's reason, as upstream's does" $
              withScratch "nn-dial" $ \dir -> do
                -- On Linux the directory cannot be opened, so the child
                -- tries, and answers the errno its change of directory
                -- failed with; elsewhere the child is the only way.
                let level = replicate 50 'd'
                    path = dir </> "missing" </> level </> level </> "socket"
                connected <- connectsTo (BS8.pack path)
                pure (assertEqual "connect" (Left ("cannot connect to socket at \"" <> T.pack path <> "\": No such file or directory")) connected)
          ]
      queued <- fullQueueTests
      pure (shared <> queued)
  where
    -- A daemon at a path that greets each client and closes the
    -- connection, and what a client connecting to it hears.
    servedAt path = do
      auth <- Listen.authSettingsFor defaultNixConfig
      let greet _ transport = Conn.ClientClosed <$ Conn.transportSend transport (BB.byteString "served")
          quiet = plainLogger (\_ _ -> pure ()) (\_ -> pure ())
      Listen.openListener (BS8.pack path) >>= \case
        Left refusal -> pure (Fail (Listen.listenFailureText refusal))
        Right listener ->
          withAsync (Listen.serveListener quiet (Listen.DaemonOptions Listen.ForceTrusted auth greet) listener) (\_ -> heardAt path)
            `finally` Listen.closeListener listener
    heardAt path =
      connectDaemon (BS8.pack path) >>= \case
        Left reason -> pure (Fail reason)
        Right connection -> do
          heard <- Conn.transportReceive (connectionTransport connection) `finally` closeDaemonConnection connection
          pure (assertEqual (T.pack path) (Just "served") heard)

-- | A client connecting to a listener whose queue of connections is full,
-- which Linux makes wait for room and macOS refuses, upstream's client
-- alike.
fullQueueTests :: IO [Bool]
fullQueueTests
  | SI.os /= "linux" = [] <$ putStrLn "  SKIP  only Linux makes a connect wait for room in a listener's full queue; macOS refuses it, upstream's too"
  | otherwise =
      sequence
        [ runTestM "a client connecting while the daemon's queue of connections is full waits for room, as upstream's blocking connect does, and connects" $
            withScratch "nn-dial" $ \dir -> do
              let address = SockAddrUnix (dir </> "socket")
              listener <- socket AF_UNIX Stream defaultProtocol
              ( do
                  bind listener address
                  listen listener 1
                  fillQueue address >>= \case
                    Left reason -> pure (Fail reason)
                    Right queued ->
                      ( do
                          connecting <- async (connectDaemon (BS8.pack (dir </> "socket")))
                          waiting <- timeout socketTestMicros (asleepInConnect connecting)
                          (room, _) <- accept listener
                          connected <- timeout socketTestMicros (wait connecting) `finally` close room
                          traverse_ (traverse_ closeDaemonConnection) connected
                          pure $
                            assertEqual "asleep in the connect system call, not failed, while the queue is full" (Just (Right True)) waiting
                              `andThen` assertEqual "connected once the queue has room" (Just (Right ())) (void <$> connected)
                      )
                        `finally` mapM_ close queued
                )
                `finally` close listener
        ]
  where
    -- Connect without waiting until the queue has no room, which Linux
    -- answers with EAGAIN: the connections queued, which the listener does
    -- not accept.
    fillQueue address = go [] (0 :: Int)
      where
        go queued count
          | count >= queueAttempts = Left "the queue never filled" <$ mapM_ close queued
          | otherwise = do
              sock <- socket AF_UNIX Stream defaultProtocol
              try (connect sock address) >>= \case
                Right () -> go (sock : queued) (count + 1)
                Left (err :: IOException)
                  | fmap Errno (ioe_errno err) == Just eAGAIN -> Right queued <$ close sock
                  | otherwise -> Left (T.pack (displayException err)) <$ mapM_ close (sock : queued)
        queueAttempts = 64
    -- Until the connect has ended, False, or a thread of this process is
    -- asleep in the connect system call, True, which is the wait itself:
    -- the test accepts nothing before it, so the queue is still full.  The
    -- kernel says which call each thread is asleep in, by its number,
    -- "running" of a thread that is not asleep, and -1 of one asleep
    -- outside any call (proc(5), on /proc/PID/task/TID/syscall).  Where
    -- the headers name no connect call its number here is -1, which would
    -- be taken for such a thread, so that is a failure before any look,
    -- as a failure to ask the kernel is one when it is met.
    asleepInConnect connecting
      | c_connect_syscall < 0 = pure (Left "the system's headers name no connect system call")
      | otherwise = watch
      where
        watch =
          poll connecting >>= \case
            Just _ -> pure (Right False)
            Nothing ->
              try (Dir.listDirectory threads >>= traverse callOf) >>= \case
                Left (err :: IOException) -> pure (Left (T.pack (displayException err)))
                Right calls
                  | Just connectCall `elem` calls -> pure (Right True)
                  | otherwise -> yield >> watch
    -- The call a thread is asleep in, or none for a thread that ended as
    -- it was asked about, whose file is then not there to open (ENOENT) or
    -- has no process to read of (ESRCH).  Any other failure is raised.
    callOf thread =
      try (BS.readFile (threads </> thread </> "syscall")) >>= \case
        Right said -> pure (listToMaybe (BS8.words said))
        Left (err :: IOException)
          | fmap Errno (ioe_errno err) `elem` [Just eNOENT, Just eSRCH] -> pure Nothing
          | otherwise -> throwIO err
    threads = "/proc/self/task"
    connectCall = BS8.pack (show c_connect_syscall)

-- | The number Linux names the connect system call by, and -1 elsewhere
-- ("connect_syscall.c").
foreign import ccall unsafe "nova_test_connect_syscall" c_connect_syscall :: CLong

-- | The store's operations over a daemon in memory.
memoryTests :: Proto.NarHash -> IO [Bool]
memoryTests narHash =
  sequence
    [ runTestM "a store asked nothing, or asked only what the daemon took as it was made, never connects" $ do
        daemon <- newFakeDaemon narHash contentPath []
        let writesOnly = noObjects {eoStoreWrites = Map.singleton (storePathToText defaultStoreDir fooPath) ([], WriteText)}
        answers <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops ->
            (,,) <$> soAddEvalObjects ops noObjects <*> soAddEvalObjects ops writesOnly <*> sqValidPaths (soQueries ops) Set.empty
        dials <- dialCounts (fakeDials daemon)
        pure (assertEqual "answers" (Right (), Right (), Set.empty) answers `andThen` assertEqual "connections made and closed" (0, 0) dials),
      runTestM "the queries ask the daemon: the valid paths among those given, and a path's references, none for one it does not hold" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.singleton barPath), (barPath, Set.empty)]
        answers <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops ->
            let queries = soQueries ops
             in (,,,) <$> sqValidPaths queries (Set.fromList [fooPath, barPath, missingPath]) <*> sqReferences queries fooPath <*> sqReferences queries barPath <*> sqReferences queries missingPath
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "answers" (Set.fromList [fooPath, barPath], Right (Set.singleton barPath), Right Set.empty, Right Set.empty) answers
            `andThen` assertEqual "one connection, made and closed" (1, 1) dials,
      runTestM "the query for a path's valid derivers asks the daemon, which answers none for a path no derivation of its lists" $ do
        daemon <- newFakeDaemon narHash contentPath []
        modifyIORef' (fakeHeld daemon) (\held -> held {heldDerivers = Map.singleton fooPath (Set.singleton barPath)})
        answers <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops ->
            (,) <$> sqValidDerivers (soQueries ops) fooPath <*> sqValidDerivers (soQueries ops) missingPath
        pure (assertEqual "answers" (Right (Derivers (Set.singleton barPath)), Right (Derivers Set.empty)) answers),
      runTestM "a daemon that cannot be reached fails the operation that tried in upstream's words and every one after in its words for a failed connection, and is not tried again" $ do
        calls <- newIORef (0 :: Int)
        let config = storeConfig unusedDir
            unreachable = modifyIORef' calls (+ 1) $> Left (refusedAt (dscAddress config))
            expected = refusedAt (dscAddress config)
            entry = NAR.NarRegular False "x"
        (queried, added, addedAgain) <-
          withDaemonStore config unreachable $ \ops ->
            (,,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> soAddSourceTree ops "tree" Set.empty entry <*> soAddSourceTree ops "tree" Set.empty entry
        tried <- readIORef calls
        pure $ case queried of
          Left (err :: IOException) ->
            assertEqual "query" expected (T.pack (ioeGetErrorString err))
              `andThen` assertEqual "add" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) added
              `andThen` assertEqual "add again" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) addedAgain
              `andThen` assertEqual "connections tried" 1 tried
          Right found -> Fail ("expected the query to fail, got: " <> T.pack (show found)),
      runTestM "a daemon that fails the handshake fails the operation that tried in upstream's words and every one after in its words for a failed connection, is closed at once, and is not tried again" $ do
        made <- newIORef (0 :: Int)
        closed <- newIORef (0 :: Int)
        let config = storeConfig unusedDir
            gone = Conn.Transport (pure Nothing) (\_ -> pure ()) (pure True)
            connector = modifyIORef' made (+ 1) $> Right (gone, modifyIORef' closed (+ 1))
            expected = openFailureText (dscAddress config) (Client.ConnectionLost Client.disconnectedMessage)
        (queried, added) <-
          withDaemonStore config connector $ \ops ->
            (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
        counts <- (,) <$> readIORef made <*> readIORef closed
        pure $ case queried of
          Left (err :: IOException) ->
            assertEqual "query" expected (T.pack (ioeGetErrorString err))
              `andThen` assertEqual "add" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) added
              `andThen` assertEqual "connections made and closed" (1, 1) counts
          Right found -> Fail ("expected the query to fail, got: " <> T.pack (show found)),
      runTestM "a connection that is lost while the settings are sent fails the operation that opened it with the reason, closes it, and fails every one after as a failed connection" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        let config = storeConfig unusedDir
            connector = fakeConnector daemon >>= traverse (\(transport, closing) -> (,closing) <$> losingOnSetOptions transport)
        (queried, added) <-
          withDaemonStore config connector $ \ops ->
            (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
        dials <- dialCounts (fakeDials daemon)
        pure $ case queried of
          Left (err :: IOException) ->
            assertEqual "query" Client.disconnectedMessage (T.pack (ioeGetErrorString err))
              `andThen` assertEqual "add" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) added
              `andThen` assertEqual "connections made and closed" (1, 1) dials
          Right found -> Fail ("expected the query to fail, got: " <> T.pack (show found)),
      runTestM "an exception thrown while the settings are sent is reported as it is, not as a failed handshake, and closes the connection and fails every operation after as a failed connection" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        let config = storeConfig unusedDir
            connector = fakeConnector daemon >>= traverse (\(transport, closing) -> pure (throwingOnSetOptions (ErrorCall "the settings failed") transport, closing))
            reason = either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure")
        (queried, added) <-
          withDaemonStore config connector $ \ops ->
            (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "query" "the settings failed" (reason queried)
            `andThen` assertEqual "add" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) added
            `andThen` assertEqual "connections made and closed" (1, 1) dials,
      runTestM "an exception thrown while the handshake is made is worded as a failed handshake, closes the connection, and fails every operation after as a failed connection" $ do
        made <- newIORef (0 :: Int)
        closed <- newIORef (0 :: Int)
        let config = storeConfig unusedDir
            broken = Conn.Transport (throwIO (ErrorCall "the transport failed")) (\_ -> pure ()) (pure True)
            connector = modifyIORef' made (+ 1) $> Right (broken, modifyIORef' closed (+ 1))
            reason = either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure")
        (queried, added) <-
          withDaemonStore config connector $ \ops ->
            (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
        counts <- (,) <$> readIORef made <*> readIORef closed
        pure $
          assertEqual "query" (openFailureText (dscAddress config) (Client.ConnectionLost "the transport failed")) (reason queried)
            `andThen` assertEqual "add" (Left (untracedRefusal (previouslyFailedText (dscAddress config)))) added
            `andThen` assertEqual "connections made and closed" (1, 1) counts,
      runTestM "a connector that throws is a failed connection, reported as the exception reads and not as a failed handshake, while an interrupt goes up and leaves the next operation to connect" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        thrown <- newIORef (0 :: Int)
        let config = storeConfig unusedDir
            failing = modifyIORef' thrown (+ 1) *> throwIO (ErrorCall "the connector failed")
            interrupted = throwIO UserInterrupt
            reason = either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure")
        (ordinary, afterOrdinary) <- withDaemonStore config failing $ \ops ->
          (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> try (sqValidPaths (soQueries ops) (Set.singleton fooPath))
        attempts <- newIORef (0 :: Int)
        let interruptedOnce = do
              attempt <- atomicModifyIORef' attempts (\n -> (n + 1, n))
              if attempt == 0 then interrupted else fakeConnector daemon
        (interrupt, afterInterrupt) <- withDaemonStore config interruptedOnce $ \ops ->
          (,) <$> try (sqValidPaths (soQueries ops) (Set.singleton fooPath)) <*> sqValidPaths (soQueries ops) (Set.singleton fooPath)
        failures <- readIORef thrown
        pure $
          assertEqual "ordinary" "the connector failed" (reason ordinary)
            `andThen` assertEqual "after" (previouslyFailedText (dscAddress config)) (reason afterOrdinary)
            `andThen` assertEqual "tried" 1 failures
            `andThen` assertEqual "interrupt" (Left UserInterrupt) interrupt
            `andThen` assertEqual "after the interrupt" (Set.singleton fooPath) afterInterrupt,
      runTestM "a connector, a handshake, the settings and an operation that fail in their own words are reported in those words, without GHC's wrapping of a user error" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        broken <- newIORef False
        let config = storeConfig unusedDir
            refusal = ioError (userError "refused")
            refusingReceive = Conn.Transport refusal (\_ -> pure ()) (pure True)
            refusingSend transport = transport {Conn.transportSend = \builder -> readIORef broken >>= \gone -> if gone then refusal else Conn.transportSend transport builder}
            valid ops = sqValidPaths (soQueries ops) (Set.singleton fooPath)
            reasonOf connector before = withDaemonStore config connector $ \ops ->
              before ops *> (either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure") <$> try (valid ops))
        connecting <- reasonOf refusal (const (pure ()))
        greeting <- reasonOf (pure (Right (refusingReceive, pure ()))) (const (pure ()))
        settling <- reasonOf (fmap (first (throwingOnSetOptions (userError "refused"))) <$> fakeConnector daemon) (const (pure ()))
        operating <- reasonOf (fmap (first refusingSend) <$> fakeConnector daemon) (\ops -> valid ops *> writeIORef broken True)
        pure $
          assertEqual "connector" "refused" connecting
            `andThen` assertEqual "handshake" (openFailureText (dscAddress config) (Client.ConnectionLost "refused")) greeting
            `andThen` assertEqual "settings" "refused" settling
            `andThen` assertEqual "operation" "refused" operating,
      runTestM "a connection that breaks fails the operation that finds it with the reason and is closed, and the next operation connects again" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        broken <- newIORef False
        let lossy transport = transport {Conn.transportReceive = readIORef broken >>= \gone -> if gone then pure Nothing else Conn.transportReceive transport}
            connector = fmap (fmap (first lossy)) (fakeConnector daemon)
            reason = either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure")
        (before, second, third) <-
          withDaemonStore (storeConfig unusedDir) connector $ \ops -> do
            before <- sqValidPaths (soQueries ops) (Set.singleton fooPath)
            writeIORef broken True
            second <- try (sqValidPaths (soQueries ops) (Set.singleton fooPath))
            writeIORef broken False
            third <- sqValidPaths (soQueries ops) (Set.singleton fooPath)
            pure (before, second, third)
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "before" (Set.singleton fooPath) before
            `andThen` assertEqual "second" Client.disconnectedMessage (reason second)
            `andThen` assertEqual "third" (Set.singleton fooPath) third
            `andThen` assertEqual "connections made and closed" (2, 2) dials,
      runTestM "a transport that throws an IOException as an operation is sent fails the operation with its words and is closed, and the next operation connects again" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        broken <- newIORef False
        let reset = ioeSetErrorString (mkIOError resourceVanishedErrorType "send" Nothing Nothing) "Broken pipe"
            resetting transport = transport {Conn.transportSend = \builder -> readIORef broken >>= \gone -> if gone then ioError reset else Conn.transportSend transport builder}
            connector = fmap (fmap (first resetting)) (fakeConnector daemon)
            reason = either (\(err :: IOException) -> T.pack (ioeGetErrorString err)) (const "no failure")
        (second, third) <-
          withDaemonStore (storeConfig unusedDir) connector $ \ops -> do
            void (sqValidPaths (soQueries ops) (Set.singleton fooPath))
            writeIORef broken True
            second <- try (sqValidPaths (soQueries ops) (Set.singleton fooPath))
            writeIORef broken False
            third <- sqValidPaths (soQueries ops) (Set.singleton fooPath)
            pure (second, third)
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "second" (T.pack (displayException reset)) (reason second)
            `andThen` assertEqual "third" (Set.singleton fooPath) third
            `andThen` assertEqual "connections made and closed" (2, 2) dials,
      runTestM "an exception that is not a failure to read from the connection or a file, thrown while a file is read for an upload, goes up and closes the connection, and the next operation connects again" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        let request = Ops.AddToStoreRequest "tree" narMethod Set.empty Ops.NoRepair
            valid = Client.queryValidPaths (Set.singleton fooPath) Ops.NoSubstitute
        (upload, afterUpload) <-
          withDaemonSession (fakeConnector daemon) (dscAddress (storeConfig unusedDir)) (dscSettings (storeConfig unusedDir)) (\_ -> pure ()) $ \session ->
            (,) <$> try (daemonOperation session (pure ()) (Client.addToStore request (throwIO (ErrorCall "the source failed")))) <*> daemonOperation session (pure ()) valid
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "upload" (Left (ErrorCall "the source failed")) (void <$> upload)
            `andThen` assertEqual "next" (Right (Set.singleton fooPath)) afterUpload
            `andThen` assertEqual "connections made and closed" (2, 2) dials,
      runTestM "an operation settles while it holds the session, so the next operation starts after it and stops none of its activities" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        settling <- newEmptyMVar
        settled <- newEmptyMVar
        let valid = Client.queryValidPaths (Set.singleton fooPath) Ops.NoSubstitute
        (waiting, answers) <-
          withDaemonSession (fakeConnector daemon) (dscAddress (storeConfig unusedDir)) (dscSettings (storeConfig unusedDir)) (\_ -> pure ()) $ \session -> do
            earlier <- async (daemonOperation session (putMVar settling () *> takeMVar settled) valid)
            takeMVar settling
            -- Steps that ask the daemon nothing, so the one thing this
            -- operation can wait on is the session.
            later <- async (daemonOperation session (pure ()) (pure ()))
            waiting <- standing (asyncThreadId later)
            putMVar settled ()
            answers <- (,) <$> wait earlier <*> wait later
            pure (waiting, answers)
        pure $
          assertEqual "the next operation waits while the earlier settles" Waiting waiting
            `andThen` assertEqual "both answered" (Right (Set.singleton fooPath), Right ()) answers,
      runTestM "the settings go to the daemon once the handshake is made, from the command's configuration, and are not sent where the daemon grants the feature that stops them" $ do
        let configured = defaultNixConfig {ncKeepFailed = True, ncFallback = True, ncCores = Just 2}
            config = (storeConfig unusedDir) {dscSettings = clientSettings noneAssigned configured}
            queryOnce daemon = withDaemonStore config (fakeConnector daemon) (\ops -> sqValidPaths (soQueries ops) (Set.singleton fooPath))
            stoppable = Proto.Version Proto.latestVersionNumber (Set.fromList [Proto.featureRealisationWithPath, Proto.featureDisableSetOptions])
        sending <- newFakeDaemon narHash contentPath []
        granting <- newFakeDaemonServing narHash stoppable contentPath []
        unsetting <- newFakeDaemon narHash contentPath []
        void (queryOnce sending)
        void (queryOnce granting)
        void (withDaemonStore (storeConfig unusedDir) (fakeConnector unsetting) (\ops -> sqValidPaths (soQueries ops) (Set.singleton fooPath)))
        sentTo <- heldSettings <$> readIORef (fakeHeld sending)
        grantedTo <- heldSettings <$> readIORef (fakeHeld granting)
        unsetTo <- heldSettings <$> readIORef (fakeHeld unsetting)
        pure $
          assertEqual "sent" [Just (clientSettings noneAssigned configured)] sentTo
            `andThen` assertEqual "sent keep-failed, fallback and cores" [Just (Ops.ClientSettings True False True (Proto.Verbosity 3) 1 0 True 2 True Map.empty)] sentTo
            `andThen` assertEqual "cores where the configuration sets none" [Just (Ops.ClientSettings False False False (Proto.Verbosity 3) 1 0 True 0 True Map.empty)] unsetTo
            `andThen` assertEqual "granted" [Nothing] grantedTo,
      runTestM "a source tree is added as a NAR under its name and references, as the path its content makes" $ do
        daemon <- newFakeDaemon narHash contentPath []
        let entry = NAR.NarDirectory [("a", NAR.NarRegular False "x")]
            nar = NAR.serialise entry
            refs = Set.singleton fooPath
        added <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) (\ops -> soAddSourceTree ops "tree" refs entry)
        held <- readIORef (fakeHeld daemon)
        pure $
          assertEqual "path" (first (untracedRefusal . badStorePathText) (makeSourcePath "tree" (sha256Digest nar) refs)) added
            `andThen` assertEqual "uploads" [Upload "tree" (Proto.FixedMethod NarIngestion) "sha256" refs nar] (heldUploads held),
      runTestM "a daemon that makes another path than the one computed is refused, for a tree and for a derivation" $ do
        daemon <- newFakeDaemon narHash (\_ _ -> Right barPath) []
        let entry = NAR.NarRegular False "x"
            wrong = StorePath (T.replicate 32 "d") "wrong.drv"
            spelled = storePathToText defaultStoreDir
            refusal computed = "the store added '" <> spelled barPath <> "' where '" <> spelled computed <> "' was computed"
        (tree, derivation) <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops ->
            (,) <$> soAddSourceTree ops "tree" Set.empty entry <*> soAddEvalObjects ops noObjects {eoDerivations = recorded [(wrong, recipe "wrong" [] [])]}
        pure $ case makeSourcePath "tree" (sha256Digest (NAR.serialise entry)) Set.empty of
          Right computed -> assertEqual "tree" (Left (untracedRefusal (refusal computed))) tree `andThen` assertEqual "derivation" (Left (untracedRefusal (refusal wrong))) derivation
          Left bad -> Fail (badStorePathText bad),
      runTestM "an evaluation's copies, then its derivations inputs first, are added, a copy or derivation the daemon holds passed over and its writes not sent" $
        withScratch "nn-store-objects" $ \root -> do
          let sourceDir = root </> "src"
              keptDir = root </> "kept"
              nar = NAR.serialise (NAR.NarDirectory [("f", NAR.NarRegular False "contents")])
              keptNar = NAR.serialise (NAR.NarDirectory [("g", NAR.NarRegular False "kept")])
          Dir.createDirectoryIfMissing True sourceDir
          Dir.createDirectoryIfMissing True keptDir
          BS.writeFile (sourceDir </> "f") "contents"
          BS.writeFile (keptDir </> "g") "kept"
          case (makeSourcePath "src" (sha256Digest nar) Set.empty, makeSourcePath "kept" (sha256Digest keptNar) Set.empty, recordedDerivation "held" [] [], dependentSortingFirst) of
            (Right copyPath, Right keptPath, Right held@(heldPath, _, _), Right (input, dependent)) -> do
              daemon <- newFakeDaemon narHash contentPath [(heldPath, Set.empty), (keptPath, Set.empty)]
              let objects =
                    EvalObjects
                      { eoSources = Map.fromList [(copyPath, T.pack sourceDir), (keptPath, T.pack keptDir)],
                        eoStoreWrites = Map.singleton (storePathToText defaultStoreDir fooPath) ([], WriteText),
                        eoDerivations = derivationMap [held, input, dependent]
                      }
              added <- withDaemonStore (storeConfig (StoreDir root)) (fakeConnector daemon) (`soAddEvalObjects` objects)
              state <- readIORef (fakeHeld daemon)
              let candidates = Set.fromList [copyPath, keptPath, heldPath, derivationPath input, derivationPath dependent]
              pure $
                assertEqual "added" (Right ()) added
                  `andThen` assertEqual "uploads" [Upload "src" (Proto.FixedMethod NarIngestion) "sha256" Set.empty nar, derivationUpload input, derivationUpload dependent] (heldUploads state)
                  `andThen` assertEqual "every copy and derivation rooted before the daemon was asked which it holds" (Just (candidates, candidates)) (rootedBeforeAsked (heldCalls state))
            (copy, kept, heldDrv, pair) -> pure (Fail ("expected two copy paths and three derivations, got: " <> T.pack (show (copy, kept, fmap fst3 heldDrv, fmap (bimap fst3 fst3) pair)))),
      runTestM "the store roots the path moHold is given on the daemon, and answers a validity query put after it with the daemon's answer" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        held <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops -> case soEvalWrites ops of
          AddedAsMade made -> do
            rooted <- moHold made fooPath
            (,) rooted <$> sqValidPaths (soQueries ops) (Set.singleton fooPath)
          WrittenInDirectory -> pure (Left "the store did not take writes as they are made", Set.empty)
        state <- readIORef (fakeHeld daemon)
        pure $
          assertEqual "held" (Right (), Set.singleton fooPath) held
            `andThen` assertEqual "calls" [TempRooted fooPath, Queried (Set.singleton fooPath)] (heldCalls state),
      runTestM "a daemon is asked to hold each path that is to be held for the connection, and a local store is opened, which keeps a collection out" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty), (barPath, Set.empty)]
        let paths = Set.fromList [fooPath, barPath]
        held <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) (`holdPaths` paths)
        state <- readIORef (fakeHeld daemon)
        (locally, collector, afterwards) <- withScratch "nn-store-held" $ \root -> do
          let storeDir = StoreDir (root </> "store")
              collecting = tryAcquireLockFileWith LockExclusive (gcLockFilePath storeDir)
              given = traverse_ releasePathLock
          (heldLocally, refused) <- withLocalStore quietLogger (defaultBuildConfig storeDir) $ \ops -> (,) <$> holdPaths ops paths <*> bracket collecting given (pure . isNothing)
          (,,) heldLocally refused <$> bracket collecting given (pure . isNothing)
        pure $
          assertEqual "held" (Right ()) held
            `andThen` assertEqual "calls" (map TempRooted (Set.toAscList paths)) (heldCalls state)
            `andThen` assertEqual "locally" (Right (), True, False) (locally, collector, afterwards),
      runTestM "a copy that changed after evaluation hashed it is refused in the local words, and no derivation is sent after it" $
        withScratch "nn-store-changed" $ \root -> do
          let sourceDir = root </> "src"
              hashed = NAR.serialise (NAR.NarDirectory [("f", NAR.NarRegular False "contents")])
          Dir.createDirectoryIfMissing True sourceDir
          BS.writeFile (sourceDir </> "f") "changed"
          case (makeSourcePath "src" (sha256Digest hashed) Set.empty, recordedDerivation "later" [] []) of
            (Right copyPath, Right later) -> do
              daemon <- newFakeDaemon narHash contentPath []
              let objects = noObjects {eoSources = Map.singleton copyPath (T.pack sourceDir), eoDerivations = derivationMap [later]}
              added <- withDaemonStore (storeConfig (StoreDir root)) (fakeConnector daemon) (`soAddEvalObjects` objects)
              state <- readIORef (fakeHeld daemon)
              pure $
                assertEqual "refused" (Left (untracedRefusal ("refusing to register " <> storePathToText defaultStoreDir copyPath <> ": " <> T.pack sourceDir <> " changed after evaluation hashed it, so it no longer reproduces its store path; re-evaluate"))) added
                  `andThen` assertEqual "sent" 1 (length (heldUploads state))
            (copy, derivation) -> pure (Fail ("expected a copy path and a derivation, got: " <> T.pack (show (copy, fst3 <$> derivation)))),
      -- Upstream's client throws the error it reads with the traces the
      -- daemon sent, so what it prints has each above the message.
      runTestM "an add the daemon refuses fails with the daemon's message under the lines of context the daemon sent, a tree given as its NAR, a tree evaluation makes and a derivation it names alike, and the connection goes on" $ do
        let traces = ["while checking derivation 'the one refused'", "while reading its input"]
            refused = StoreRefusal traces "the daemon refuses this"
            named = StorePath (T.replicate 32 "d") "named.drv"
        daemon <- newFakeDaemon narHash (\_ _ -> Left ((Ops.daemonError "the daemon refuses this") {Proto.errTraces = map TE.encodeUtf8 traces})) [(fooPath, Set.empty)]
        (tree, written, derivation, valid) <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops -> do
            tree <- soAddSourceTree ops "tree" Set.empty (NAR.NarRegular False "x")
            written <- case soEvalWrites ops of
              AddedAsMade made -> moAdd made (TextWrite "note" Set.empty "text")
              WrittenInDirectory -> pure (Left (untracedRefusal "the store did not take writes as they are made"))
            derivation <- soAddEvalObjects ops noObjects {eoDerivations = recorded [(named, recipe "named" [] [])]}
            valid <- sqValidPaths (soQueries ops) (Set.singleton fooPath)
            pure (tree, written, derivation, valid)
        dials <- dialCounts (fakeDials daemon)
        pure $
          assertEqual "tree" (Left refused) tree
            `andThen` assertEqual "write" (Left refused) written
            `andThen` assertEqual "derivation" (Left refused) derivation
            `andThen` assertEqual "query" (Set.singleton fooPath) valid
            `andThen` assertEqual "connections made and closed" (1, 1) dials,
      -- A profile's generation is the tree a daemon is given as its NAR
      -- ('soAddSourceTree'), and a change of the profile the daemon
      -- refuses fails with the refusal the command reports.
      runTestM "a profile's next generation the daemon refuses fails the change under the lines of context the daemon sent" $
        withScratch "nn-store-profile" $ \root -> do
          let traces = ["while adding the profile's tree", "while reading its manifest"]
              storeDir = StoreDir (root </> "store")
          Dir.createDirectoryIfMissing True (root </> "store")
          daemon <- newFakeDaemon narHash (\_ _ -> Left ((Ops.daemonError "the daemon refuses this") {Proto.errTraces = map TE.encodeUtf8 traces})) []
          profile <- OP.encodeFS (root </> "profile")
          changed <- withDaemonStore (storeConfig storeDir) (fakeConnector daemon) $ \ops ->
            Gen.updateProfile quietLogger ops storeDir profile (\_ -> pure (Gen.Changed Manifest.emptyManifest))
          pure (assertEqual "refused" (Left (Gen.StoreRefused (StoreRefusal traces "the daemon refuses this"))) changed),
      runTestM "a tree evaluation makes is sent in its kind's spelling, and the path the daemon makes is the answer" $ do
        daemon <- newFakeDaemon narHash contentPath []
        let nar = NAR.serialise (NAR.NarRegular False "x")
            writes =
              [ TextWrite "note" (Set.singleton fooPath) "text",
                NarWrite "tree" nar,
                FlatWrite "file" "bytes"
              ]
        answered <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops -> case soEvalWrites ops of
            AddedAsMade made -> traverse (moAdd made) writes
            WrittenInDirectory -> pure [Left (untracedRefusal "the store did not take writes as they are made")]
        state <- readIORef (fakeHeld daemon)
        pure $
          assertEqual
            "paths"
            [ first (untracedRefusal . badStorePathText) (makeTextPath "note" (sha256Digest "text") [fooPath]),
              first (untracedRefusal . badStorePathText) (makeSourcePath "tree" (sha256Digest nar) Set.empty),
              first (untracedRefusal . badStorePathText) (makeFixedOutputPath "file" "sha256" FlatIngestion (sha256Digest "bytes"))
            ]
            answered
            `andThen` assertEqual
              "uploads"
              [ Upload "note" Proto.TextMethod "sha256" (Set.singleton fooPath) "text",
                Upload "tree" (Proto.FixedMethod NarIngestion) "sha256" Set.empty nar,
                Upload "file" (Proto.FixedMethod FlatIngestion) "sha256" Set.empty "bytes"
              ]
              (heldUploads state),
      runTestM "a build asks the daemon to build each derivation's named outputs, and one naming no output is not asked" $ do
        daemon <- newFakeDaemon narHash contentPath []
        idle <- newFakeDaemon narHash contentPath []
        built <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops ->
            soBuild ops [(fooPath, Set.singleton "out"), (barPath, Set.fromList ["out", "dev"]), (missingPath, Set.empty)]
        nothingAsked <-
          withDaemonStore (storeConfig unusedDir) (fakeConnector idle) $ \ops ->
            (,) <$> soBuild ops [] <*> soBuild ops [(fooPath, Set.empty)]
        state <- readIORef (fakeHeld daemon)
        dials <- dialCounts (fakeDials idle)
        pure $
          assertEqual "built" (Right ()) built
            `andThen` assertEqual
              "asked"
              [ ( [(fooPath, Just (Set.singleton (Proto.OutputName "out"))), (barPath, Just (Set.fromList [Proto.OutputName "dev", Proto.OutputName "out"]))],
                  Proto.BuildNormal
                )
              ]
              [([(path, Proto.outputsSpecNames spec) | Proto.DerivedBuilt path spec <- targets], mode) | (targets, mode) <- heldBuilds state]
            `andThen` assertEqual "nothing to build" (Right (), Right ()) nothingAsked
            `andThen` assertEqual "connections made" (0, 0) dials,
      -- Upstream's client sends the path to the daemon, which ensures it
      -- (RemoteBuilder::ensurePath in remote-store.cc at 2.36.0).
      runTestM "a path is made valid by asking the daemon to ensure it, and one the daemon cannot make valid stops with its refusal" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        ensured <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops -> (,) <$> soEnsurePath ops fooPath <*> soEnsurePath ops missingPath
        state <- readIORef (fakeHeld daemon)
        pure $
          assertEqual "ensured" (Right (), Left (RealisationStopped (TE.encodeUtf8 (unensuredText missingPath)) 1)) ensured
            `andThen` assertEqual "asked" [Ensured fooPath, Ensured missingPath] [call | call@(Ensured _) <- heldCalls state],
      -- nix-build asks a check of the output it selected alone
      -- (nix-build.cc at 2.36.0).
      runTestM "a check asks the daemon for the outputs it names under the check mode" $ do
        daemon <- newFakeDaemon narHash contentPath []
        checked <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) (\ops -> soCheck ops fooPath ("out" :| []))
        state <- readIORef (fakeHeld daemon)
        pure $
          assertEqual "checked" (Right ()) checked
            `andThen` assertEqual "asked" [([Proto.DerivedBuilt fooPath (Proto.someOutputs (Proto.OutputName "out" :| []))], Proto.BuildCheck)] (heldBuilds state),
      runTestM "a build the daemon fails stops with its message, and with status 1 from protocol 1.26 on, the activities it left open stopped, and one that cannot ask the daemon stops with the reason" $ do
        let building = Building fooPath Nothing
            report =
              [ Ops.ActivityStarted (Ops.storeActivity defaultStoreDir (Proto.ActivityId 1) Proto.noParentActivity building),
                Ops.ActivityResult (Proto.ActivityId 1) Proto.resBuildLogLine [Proto.FieldString "the builder says"]
              ]
            failure = (Ops.daemonError "builder for the derivation failed") {Proto.errExitStatus = 104}
            failing version = do
              daemon <- newFakeDaemonServing narHash version contentPath []
              modifyIORef' (fakeHeld daemon) (\held -> held {heldBuildReport = report, heldBuildFailure = Just failure})
              (logger, events) <- eventLogger
              built <- withDaemonStore (storeConfig unusedDir) {dscLogger = logger} (fakeConnector daemon) $ \ops -> (,) <$> soBuild ops [(fooPath, Set.singleton "out")] <*> soCheck ops fooPath ("out" :| [])
              logged <- events
              pure (built, logged)
            unreachable = pure (Left (refusedAt (dscAddress (storeConfig unusedDir))))
        (current, currentLogged) <- failing daemonVersion
        (older, _) <- failing (Proto.Version (Proto.VersionNumber 1 25) Set.empty)
        cannot <- withDaemonStore (storeConfig unusedDir) unreachable $ \ops -> soBuild ops [(fooPath, Set.singleton "out")]
        let stopped = [LoggedStart building, LoggedActivityLine building "the builder says", LoggedStop building]
        pure $
          assertEqual "current" (Left (RealisationStopped "builder for the derivation failed" 1), Left (RealisationStopped "builder for the derivation failed" 1)) current
            `andThen` assertEqual "older" (Left (RealisationStopped "builder for the derivation failed" 104), Left (RealisationStopped "builder for the derivation failed" 104)) older
            `andThen` assertEqual "each operation's activity started, given its line and stopped" (stopped <> stopped) currentLogged
            `andThen` assertEqual "cannot ask" (Left (BuildStop (refusedAt (dscAddress (storeConfig unusedDir))) 1)) cannot,
      -- A daemon's report of a failed builder holds the last lines of the
      -- builder's log, which are the builder's bytes, and the client reports
      -- them as they came: a build, a check and a fetch each stop with them.
      runTestM "a build the daemon fails with a message that is not UTF-8 stops with its bytes, as a build, a check and a fetch" $
        case recordedDerivation "fetched" [] [] of
          Left bad -> pure (Fail bad)
          Right (drvPath, drv, aterm) -> do
            let report = "builder for the derivation failed\nLast 1 log lines:\n> caf\xE9\n"
                node = DepNode drvPath drv Map.empty
            daemon <- newFakeDaemon narHash contentPath []
            modifyIORef' (fakeHeld daemon) (\held -> held {heldBuildFailure = Just (Ops.daemonErrorBytes report)})
            (built, checked) <- withDaemonStore (storeConfig unusedDir) (fakeConnector daemon) $ \ops -> (,) <$> soBuild ops [(fooPath, Set.singleton "out")] <*> soCheck ops fooPath ("out" :| [])
            fetched <- withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) (const (Just aterm)) (`fosFetch` node)
            pure $
              assertEqual "build" (Left (RealisationStopped report 1)) built
                `andThen` assertEqual "check" (Left (RealisationStopped report 1)) checked
                `andThen` assertEqual "fetch" (Left (RealisationStopped report 1)) fetched,
      runTestM "a session's settings carry the overrides a source set, and no override a source did not set" $ do
        let configured = defaultNixConfig {ncSandbox = Just SandboxRelaxed, ncSubstituters = ["https://cache.example"], ncRestrictEval = True, ncKeepFailed = True, ncSandboxPaths = StringSetValue KeepsDefault (Set.singleton "/bin/sh"), ncRequireSigs = False}
            assigned = assignedNames ["sandbox", "substituters", "restrict-eval", "keep-failed", "sandbox-paths"]
            config = (storeConfig unusedDir) {dscSettings = clientSettings assigned configured}
        daemon <- newFakeDaemon narHash contentPath []
        void (withDaemonStore config (fakeConnector daemon) (\ops -> sqValidPaths (soQueries ops) (Set.singleton fooPath)))
        sentTo <- heldSettings <$> readIORef (fakeHeld daemon)
        pure (assertEqual "sent" [Just (Ops.ClientSettings True False False (Proto.Verbosity 3) 1 0 True 0 True (Map.fromList [("extra-sandbox-paths", "/bin/sh"), ("sandbox", "relaxed"), ("substituters", "https://cache.example")]))] sentTo),
      runTestM "an out-link is made by the client and rooted by the daemon, and a link inside the store, or a file in its place, is refused as the local store refuses it" $ do
        linked <- symlinksAvailable
        if not linked
          then Pass <$ putStrLn "  SKIP  out-link roots need symlink privilege"
          else withScratch "nn-store-outlink" $ \root -> do
            let fileDir = StoreDir (root </> "store")
                linkPath = root </> "links" </> "result"
                insidePath = root </> "store" </> "result"
                plainFile = root </> "plain"
                config = storeConfig fileDir
            daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
            BS.writeFile plainFile "not a link"
            (made, inside, clobbered) <-
              withDaemonStore config (fakeConnector daemon) $ \ops ->
                (,,) <$> soAddOutLinkRoot ops linkPath fooPath <*> soAddOutLinkRoot ops insidePath fooPath <*> soAddOutLinkRoot ops plainFile fooPath
            target <- Dir.getSymbolicLinkTarget linkPath
            state <- readIORef (fakeHeld daemon)
            let quoted path = "\"" <> T.pack path <> "\""
            pure $
              assertEqual "made" (Right linkPath) made
                `andThen` assertEqual "points at the path in the directory the files are read from" (storePathToFilePath fileDir fooPath) target
                `andThen` assertEqual "inside the store" (Left ("creating a garbage collector root (" <> quoted insidePath <> ") in the Nix store is forbidden (are you running nova-nix build inside the store?)")) inside
                `andThen` assertEqual "a file in the way" (Left ("cannot create symlink " <> quoted plainFile <> "; already exists")) clobbered
                `andThen` assertEqual "rooted for the connection before the link was looked at, the link made and the one refused" [TempRooted fooPath, TempRooted fooPath] (heldCalls state)
                `andThen` assertEqual "the link's bytes recorded as an indirect root, for the link made alone" [BS8.pack linkPath] (heldIndirectRoots state),
      -- What is at each path is no link, so none can be readied on Windows,
      -- and a link elsewhere needs no readying.
      runTestM "links that are there are recorded by the daemon, with one warning that says how many cannot be readied, and a daemon that cannot be asked is the answer" $
        withScratch "nn-store-links" $ \root -> do
          said <- newIORef []
          daemon <- newFakeDaemon narHash contentPath []
          let config = (storeConfig unusedDir) {dscLogger = plainLogger (\_ line -> modifyIORef' said (line :)) (const (pure ()))}
              files = map (root </>) ["one", "two", "three"]
              unreachable = pure (Left (refusedAt (dscAddress config)))
          mapM_ (`BS.writeFile` "not a link") files
          none <- withDaemonStore config (fakeConnector daemon) (`soRootLinks` [])
          dialsForNone <- dialCounts (fakeDials daemon)
          rooted <- withDaemonStore config (fakeConnector daemon) (`soRootLinks` files)
          warnings <- readIORef said
          state <- readIORef (fakeHeld daemon)
          unasked <- withDaemonStore (storeConfig unusedDir) unreachable (`soRootLinks` files)
          pure $
            assertEqual "none" (Right (), (0, 0)) (none, dialsForNone)
              `andThen` assertEqual "rooted" (Right ()) rooted
              `andThen` assertEqual "recorded" (map BS8.pack files) (heldIndirectRoots state)
              `andThen` assertEqual "warned" [True | onWindows] (map ("deletes what 3 links lead to" `BS.isInfixOf`) warnings)
              `andThen` assertEqual "cannot ask" (Left (refusedAt (dscAddress config))) unasked,
      runTestM "a file that keeps a path is made by the client and recorded by the daemon" $
        withScratch "nn-store-file-root" $ \root -> do
          let directory = root </> "kept"
          daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
          made <- withDaemonStore (storeConfig (StoreDir (root </> "store"))) (fakeConnector daemon) $ \ops -> soAddFileRoot ops directory fooPath
          files <- Dir.listDirectory directory
          state <- readIORef (fakeHeld daemon)
          pure $
            assertEqual "made" (Right ()) made
              `andThen` assertEqual "named after the path" [T.unpack (storePathBasename fooPath)] files
              `andThen` assertEqual "rooted for the connection first" [TempRooted fooPath] (heldCalls state)
              `andThen` assertEqual "recorded" [BS8.pack (directory </> T.unpack (storePathBasename fooPath))] (heldIndirectRoots state)
    ]
  where
    fst3 (path, _, _) = path
    derivationPath (path, _, _) = path

-- ---------------------------------------------------------------------------
-- Push and trust
-- ---------------------------------------------------------------------------

-- | A build result that succeeded, as the daemon in memory is told to give
-- it for a path.
succeededResult :: Proto.BuildResult
succeededResult = builtResult (Proto.Succeeded (Proto.Success Proto.Substituted Map.empty))

-- | A build result that failed with a status.
failedResult :: Proto.FailureStatus -> Proto.BuildResult
failedResult status = builtResult (Proto.Failed (Proto.Failure status "failed" False))

-- | A build result of an outcome, with no time taken.
builtResult :: Proto.BuildOutcome -> Proto.BuildResult
builtResult outcome = Proto.BuildResult outcome 0 0 0 Nothing Nothing

-- | What a push reads of a path the daemon in memory holds with the NAR
-- hash given, as a store's database spells the hash, and with no deriver,
-- signature or content address.
pushedWith :: Proto.NarHash -> [StorePath] -> PushedPath
pushedWith narHash references = PushedPath (CHash.formatNixHash (CHash.NixHash (Proto.narHashDigest narHash))) references Nothing Set.empty Nothing

-- | A store path, by the letter its hash repeats and its name.
lettered :: Char -> Text -> StorePath
lettered letter = StorePath (T.replicate 32 (T.singleton letter))

-- | What a push reads and trust asks of a store through a daemon in
-- memory that records what it is asked.
pushTrustTests :: Proto.NarHash -> IO [Bool]
pushTrustTests narHash =
  sequence
    [ runTestM "a push through the daemon roots each path before it asks its info, and reads the references, NAR hash, deriver, signatures and content address the daemon gives" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.singleton barPath), (barPath, Set.empty)]
        let signatures = Set.fromList (mapMaybe (uncurry Proto.signatureFromParts) [("cache.example.org-1", "\x01\x02"), ("other-1", "\x03")])
            address = Proto.contentAddressFromParts (Proto.FixedMethod NarIngestion) "sha256" (Proto.narHashDigest narHash)
            carrying info = info {Proto.upiDeriver = Just barPath, Proto.upiSignatures = signatures, Proto.upiContentAddress = address}
        modifyIORef' (fakeHeld daemon) (\held -> held {heldValid = Map.adjust carrying fooPath (heldValid held)})
        (found, absent, listed, referenced, unreferenced) <-
          withDaemonPushSource (storeConfig unusedDir) (fakeConnector daemon) $ \source ->
            (,,,,) <$> psPathInfo source fooPath <*> psPathInfo source missingPath <*> psAllValid source <*> psReferences source fooPath <*> psReferences source missingPath
        state <- readIORef (fakeHeld daemon)
        dials <- dialCounts (fakeDials daemon)
        let rootedThenAsked path = [TempRooted path, InfoQueried path]
        pure $
          assertEqual "the record" (Right (Just (pushedWith narHash [barPath]) {ppDeriver = Just barPath, ppSignatures = signatures, ppContentAddress = address})) found
            `andThen` assertEqual "what the daemon was given to answer" (2, Just (Proto.FixedMethod NarIngestion)) (Set.size signatures, Proto.caMethod <$> address)
            `andThen` assertEqual "a path the daemon does not hold" (Right Nothing) absent
            `andThen` assertEqual "every valid path" (Right (sort [fooPath, barPath])) listed
            `andThen` assertEqual "the references of a held path" (Right [barPath]) referenced
            `andThen` assertEqual "the references of a path the daemon does not hold" (Right []) unreferenced
            `andThen` assertEqual "each path rooted, then asked, for its record and for its references" (concatMap rootedThenAsked [fooPath, missingPath, fooPath, missingPath]) (heldCalls state)
            `andThen` assertEqual "connections made and closed" (1, 1) dials,
      runTestM "a push through a daemon that cannot be reached fails each read with the reason, and is not tried again, and one that asks nothing never connects" $ do
        let config = storeConfig unusedDir
            unreachable = pure (Left (refusedAt (dscAddress config)))
        (info, listed) <- withDaemonPushSource config unreachable $ \source -> (,) <$> psPathInfo source fooPath <*> psAllValid source
        idle <- newFakeDaemon narHash contentPath []
        withDaemonPushSource config (fakeConnector idle) (\_ -> pure ())
        dials <- dialCounts (fakeDials idle)
        pure $
          assertEqual "info" (Left (refusedAt (dscAddress config))) info
            `andThen` assertEqual "listing" (Left (previouslyFailedText (dscAddress config))) listed
            `andThen` assertEqual "no connection for a source asked nothing" (0, 0) dials,
      runTestM "a fetch through the daemon adds the fetch's derivation as a text with no references, unless the daemon holds it, and builds all its outputs, an add it refuses stopping it under the lines of context the daemon sent and a build it fails as a build stops" $
        case recordedDerivation "fetched" [] [] of
          Left bad -> pure (Fail bad)
          Right (drvPath, drv, aterm) -> do
            let node = DepNode drvPath drv Map.empty
                recordedAterm path = if path == drvPath then Just aterm else Nothing
                fetchWith daemon = withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) recordedAterm (`fosFetch` node)
                buildsAll = [([Proto.DerivedBuilt drvPath Proto.AllOutputs], Proto.BuildNormal)]
                upload = Upload (TE.encodeUtf8 (spName drvPath)) Proto.TextMethod "sha256" Set.empty aterm
            empty <- newFakeDaemon narHash contentPath []
            holding <- newFakeDaemon narHash contentPath [(drvPath, Set.empty)]
            failing <- newFakeDaemon narHash contentPath []
            modifyIORef' (fakeHeld failing) (\held -> held {heldBuildFailure = Just (Ops.daemonError "the builder failed")})
            sendingStatus <- newFakeDaemonServing narHash (Proto.Version (Proto.VersionNumber 1 25) Set.empty) contentPath []
            modifyIORef' (fakeHeld sendingStatus) (\held -> held {heldBuildFailure = Just (Ops.daemonError "the builder failed") {Proto.errExitStatus = 102}})
            let traces = ["while checking derivation 'the one refused'", "while reading its input"]
            refusing <- newFakeDaemon narHash (\_ _ -> Left ((Ops.daemonError "the daemon refuses this") {Proto.errTraces = map TE.encodeUtf8 traces})) []
            added <- fetchWith empty
            skipped <- fetchWith holding
            refused <- fetchWith failing
            refusedWithStatus <- fetchWith sendingStatus
            refusedAdd <- fetchWith refusing
            [addedState, skippedState, refusingState] <- traverse (readIORef . fakeHeld) [empty, holding, refusing]
            pure $
              assertEqual "added" (Right ()) added
                `andThen` assertEqual "uploaded" [upload] (heldUploads addedState)
                `andThen` assertEqual "rooted before the daemon was asked which it holds" (Just (Set.singleton drvPath, Set.singleton drvPath)) (rootedBeforeAsked (heldCalls addedState))
                `andThen` assertEqual "built" buildsAll (heldBuilds addedState)
                `andThen` assertEqual "held" (Right ()) skipped
                `andThen` assertEqual "not uploaded again" [] (heldUploads skippedState)
                `andThen` assertEqual "built when held" buildsAll (heldBuilds skippedState)
                `andThen` assertEqual "a build the daemon fails" (Left (RealisationStopped "the builder failed" 1)) refused
                `andThen` assertEqual "a build a daemon older than protocol 1.26 fails, with the status it sends" (Left (RealisationStopped "the builder failed" 102)) refusedWithStatus
                `andThen` assertEqual "an add the daemon refuses" (Left (DerivationRefused (StoreRefusal traces "the daemon refuses this"))) refusedAdd
                `andThen` assertEqual "nothing built after a refused add" [] (heldBuilds refusingState),
      -- A derivation that evaluation did not make is one the store holds,
      -- whose recipe the evaluation read, so none was recorded.
      runTestM "a fetch through the daemon of a derivation evaluation did not make builds it where the daemon holds it, sends it as nova-nix writes it otherwise, and stops where the daemon adds another path than its own" $
        case recordedDerivation "fetched" [] [] of
          Left bad -> pure (Fail bad)
          Right (drvPath, drv, aterm) -> do
            let node = DepNode drvPath drv Map.empty
                -- A path the derivation as nova-nix writes it does not make,
                -- so the daemon, which makes a text's path from its bytes,
                -- answers another.
                wrong = StorePath (T.replicate 32 "1") (spName drvPath)
                fetchWith fetched daemon = withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) (const Nothing) (`fosFetch` fetched)
                buildsAll = [([Proto.DerivedBuilt drvPath Proto.AllOutputs], Proto.BuildNormal)]
            holding <- newFakeDaemon narHash contentPath [(drvPath, Set.empty)]
            empty <- newFakeDaemon narHash contentPath []
            another <- newFakeDaemon narHash contentPath []
            built <- fetchWith node holding
            sent <- fetchWith node empty
            refused <- fetchWith (DepNode wrong drv Map.empty) another
            [builtState, sentState, anotherState] <- traverse (readIORef . fakeHeld) [holding, empty, another]
            pure $
              assertEqual "held" (Right ()) built
                `andThen` assertEqual "not uploaded" [] (heldUploads builtState)
                `andThen` assertEqual "built when held" buildsAll (heldBuilds builtState)
                `andThen` assertEqual "sent" (Right ()) sent
                `andThen` assertEqual "uploaded as written" [Upload (TE.encodeUtf8 (spName drvPath)) Proto.TextMethod "sha256" Set.empty aterm] (heldUploads sentState)
                `andThen` assertEqual "built" buildsAll (heldBuilds sentState)
                `andThen` assertEqual "another path" (Left (DerivationRefused (untracedRefusal (madeAnotherPath drvPath wrong)))) refused
                `andThen` assertEqual "nothing built" [] (heldBuilds anotherState),
      runTestM "a substitution through the daemon roots the path first, asks nothing more for one the daemon holds, and ends as the daemon's result for any other says, never asking which substituters offer a path" $ do
        let succeeded = lettered '3' "succeeded"
            unoffered = lettered '4' "unoffered"
            incomplete = lettered '5' "incomplete"
            failed = lettered '6' "failed"
            silent = lettered '7' "silent"
            others = [succeeded, unoffered, incomplete, failed, silent]
            results =
              Map.fromList
                [ (succeeded, succeededResult),
                  (unoffered, failedResult Proto.NoSubstituters),
                  (incomplete, failedResult Proto.DependencyFailed),
                  (failed, failedResult Proto.MiscFailure)
                ]
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        modifyIORef' (fakeHeld daemon) (\held -> held {heldResults = results})
        outcomes <- withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) (const Nothing) (\fixed -> traverse (fosSubstitute fixed) (fooPath : others))
        state <- readIORef (fakeHeld daemon)
        let rootedThenAsked path = [TempRooted path, Queried (Set.singleton path)]
        pure $
          assertEqual "outcomes, a result of no status being a failure" (map Right [ClosureComplete, ClosureComplete, ClosureUnavailable, ClosureIncomplete, ClosureFailed, ClosureFailed]) outcomes
            `andThen` assertEqual "each path rooted, then asked whether the daemon holds it, and nothing else" (concatMap rootedThenAsked (fooPath : others)) (heldCalls state)
            `andThen` assertEqual "only a path the daemon does not hold is realised, as an opaque path" [([Proto.DerivedOpaque path], Proto.BuildNormal) | path <- others] (heldBuilds state)
            `andThen` assertEqual "no substituter was asked which paths it offers" [] [paths | OfferQueried paths <- heldCalls state],
      runTestM "a substitution through a daemon older than protocol 1.34 fails with the client's reason for a path the daemon does not hold, and a path it holds needs no such answer" $ do
        daemon <- newFakeDaemonServing narHash (Proto.Version (Proto.VersionNumber 1 33) Set.empty) contentPath [(fooPath, Set.empty)]
        outcomes <- withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) (const Nothing) (\fixed -> traverse (fosSubstitute fixed) [fooPath, barPath])
        state <- readIORef (fakeHeld daemon)
        pure $
          assertEqual "outcomes" [Right ClosureComplete, Left "BuildPathsWithResults needs protocol 1.34, which the daemon does not speak"] outcomes
            `andThen` assertEqual "nothing built" [] (heldBuilds state),
      runTestM "a path held is asked of the daemon after it is rooted, and a daemon that cannot be reached is the reason" $ do
        daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
        held <- withDaemonFixedOutputs (storeConfig unusedDir) (fakeConnector daemon) (const Nothing) (\fixed -> traverse (fosHeld fixed) [fooPath, barPath])
        state <- readIORef (fakeHeld daemon)
        unreachable <- withDaemonFixedOutputs (storeConfig unusedDir) (pure (Left (refusedAt (dscAddress (storeConfig unusedDir))))) (const Nothing) (\fixed -> (,) <$> fosHeld fixed fooPath <*> fosSubstitute fixed fooPath)
        pure $
          assertEqual "held" [Right True, Right False] held
            `andThen` assertEqual "each path rooted, then asked" [TempRooted fooPath, Queried (Set.singleton fooPath), TempRooted barPath, Queried (Set.singleton barPath)] (heldCalls state)
            `andThen` assertEqual "unreachable" (Left (refusedAt (dscAddress (storeConfig unusedDir))), Left (previouslyFailedText (dscAddress (storeConfig unusedDir)))) unreachable
    ]

-- ---------------------------------------------------------------------------
-- A source the process cannot read
-- ---------------------------------------------------------------------------

-- | Adds of a source the process cannot read, through the archive walk
-- itself ('NAR.withNarSource'), to a store reached through a daemon and to
-- the local store.  A file, or a directory, with every permission removed
-- is the unreadable source.  Windows has no mode that stops a file's owner
-- reading it, and a process with the superuser's privileges reads a file
-- whatever its mode, so these are skipped there, each with its reason.
unreadableTests :: Proto.NarHash -> IO [Bool]
unreadableTests narHash
  | onWindows = [] <$ putStrLn "  SKIP  Windows has no file mode that stops a file's owner reading it"
  | otherwise = withScratch "nn-store-unreadable" $ \root -> do
      Dir.createDirectoryIfMissing True (root </> "store")
      filed <- unreadableSource root "filed"
      directoried <- unreadableSource root "directoried"
      case (filed, directoried) of
        (Right (filePath, fileDir), Right (dirPath, dirDir)) -> do
          let file = fileDir </> unreadableName
              storeRoot = StoreDir (root </> "store")
              sourcesOf path dir = noObjects {eoSources = Map.singleton path (T.pack dir)}
              walkWords path access = Left (untracedRefusal (T.pack path <> ": " <> access <> ": permission denied (Permission denied)"))
          readable <- denied file (isRight <$> (try (BS.readFile file) :: IO (Either IOException BS.ByteString)))
          if readable
            then [] <$ putStrLn "  SKIP  this process reads a file whose permissions are all removed, as the superuser does"
            else
              sequence
                [ runTestM "an unreadable file in a source fails the add with the walk's words, closes the connection the upload was sent on, and leaves the next operation to connect again" $ do
                    daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
                    (added, valid) <-
                      denied file $
                        withDaemonStore (storeConfig (StoreDir root)) (fakeConnector daemon) $ \ops ->
                          (,) <$> soAddEvalObjects ops (sourcesOf filePath fileDir) <*> sqValidPaths (soQueries ops) (Set.singleton fooPath)
                    state <- readIORef (fakeHeld daemon)
                    dials <- dialCounts (fakeDials daemon)
                    pure $
                      assertEqual "added" (walkWords file "reading file") added
                        `andThen` assertEqual "valid" (Set.singleton fooPath) valid
                        `andThen` assertEqual "uploads" [] (heldUploads state)
                        `andThen` assertEqual "connections made and closed" (2, 2) dials,
                  runTestM "an unreadable directory in a source fails the add with the walk's words before anything is sent, and the connection goes on" $ do
                    daemon <- newFakeDaemon narHash contentPath [(fooPath, Set.empty)]
                    (added, valid) <-
                      denied dirDir $
                        withDaemonStore (storeConfig (StoreDir root)) (fakeConnector daemon) $ \ops ->
                          (,) <$> soAddEvalObjects ops (sourcesOf dirPath dirDir) <*> sqValidPaths (soQueries ops) (Set.singleton fooPath)
                    state <- readIORef (fakeHeld daemon)
                    dials <- dialCounts (fakeDials daemon)
                    pure $
                      assertEqual "added" (walkWords dirDir "listing directory") added
                        `andThen` assertEqual "valid" (Set.singleton fooPath) valid
                        `andThen` assertEqual "uploads" [] (heldUploads state)
                        `andThen` assertEqual "connections made and closed" (1, 1) dials,
                  runTestM "the local store answers an unreadable file in a source with the walk's words, and holds nothing of it" $ do
                    (added, valid) <-
                      denied file $
                        withLocalStore quietLogger (defaultBuildConfig storeRoot) $ \ops ->
                          (,) <$> soAddEvalObjects ops (sourcesOf filePath fileDir) <*> sqValidPaths (soQueries ops) (Set.singleton filePath)
                    left <- Dir.doesPathExist (storePathToFilePath storeRoot filePath)
                    pure $
                      assertEqual "added" (walkWords file "reading file") added
                        `andThen` assertEqual "valid" Set.empty valid
                        `andThen` assertEqual "left behind" False left
                ]
        (copy, other) -> sequence [runTest "an unreadable source can be set up" (Fail ("expected two source trees, got: " <> T.pack (show (copy, other))))]

-- | An object read for an add that holds an entry the walk of its archive
-- refuses in its own words, a FIFO, which upstream's dump refuses as of
-- an unsupported type: the read refuses it with the walk's words, read to
-- be added or for its path alone, and an object that comes to hold one
-- after it is read is refused with them by the local store, which holds
-- nothing of it, and by a store reached through a daemon, before anything
-- is sent.
walkRefusalTests :: Proto.NarHash -> IO [Bool]
walkRefusalTests narHash
  | onWindows = [] <$ putStrLn "  SKIP  Windows has no FIFO for an object read for an add to hold"
  | otherwise = withScratch "nn-store-walk-refusal" $ \root -> do
      let piped = root </> "piped"
          later = root </> "later"
          storeRoot = StoreDir (root </> "store")
          readFor purpose source = readSourceAdd processCaseHack purpose (T.pack (takeFileName source)) (AddressedBy (Proto.FixedMethod NarIngestion)) sha256Algo source
          unsupported path = "file '" <> T.pack path <> "' has an unsupported type"
      Dir.createDirectoryIfMissing True piped
      Proc.callProcess "mkfifo" [piped </> "pipe"]
      Dir.createDirectoryIfMissing True later
      BS.writeFile (later </> "file") "contents"
      readLater <- readFor ReadToAdd later
      case readLater of
        Left refusal -> sequence [runTest "an object with no entry the walk refuses is read for an add" (Fail (T.pack (show refusal)))]
        Right added -> do
          Proc.callProcess "mkfifo" [later </> "pipe"]
          sequence
            [ runTestM "an object holding a FIFO is refused with the walk's words, read to be added or for its path alone" $ do
                toAdd <- readFor ReadToAdd piped
                forPath <- readFor ReadForPath piped
                let refused = Left (Stated (unsupported (piped </> "pipe")))
                pure (assertEqual "read to be added" refused (sourceAddPath <$> toAdd) `andThen` assertEqual "read for its path" refused (sourceAddPath <$> forPath)),
              runTestM "the local store refuses an object that has come to hold a FIFO with the walk's words, and holds nothing of it" $ do
                (refused, valid) <-
                  withLocalStore quietLogger (defaultBuildConfig storeRoot) $ \ops ->
                    (,) <$> soAddSource ops added <*> sqValidPaths (soQueries ops) (Set.singleton (sourceAddPath added))
                pure (assertEqual "added" (Left (untracedRefusal (unsupported (later </> "pipe")))) refused `andThen` assertEqual "valid" Set.empty valid),
              runTestM "a store through a daemon refuses an object that has come to hold a FIFO with the walk's words, and sends nothing" $ do
                daemon <- newFakeDaemon narHash contentPath []
                refused <- withDaemonStore (storeConfig storeRoot) (fakeConnector daemon) (`soAddSource` added)
                pure (assertEqual "added" (Left (untracedRefusal (unsupported (later </> "pipe")))) refused)
            ]

-- | The name of the file in each source 'unreadableSource' makes.
unreadableName :: FilePath
unreadableName = "unreadable.txt"

-- | A directory holding one file, and the path evaluation computes for it
-- while it is readable.
unreadableSource :: FilePath -> FilePath -> IO (Either Text (StorePath, FilePath))
unreadableSource root name = do
  let dir = root </> name
      contents = "contents"
      entry = NAR.NarDirectory [(BS8.pack unreadableName, NAR.NarRegular False contents)]
  Dir.createDirectoryIfMissing True dir
  BS.writeFile (dir </> unreadableName) contents
  pure (bimap badStorePathText (,dir) (makeSourcePath (T.pack name) (sha256Digest (NAR.serialise entry)) Set.empty))

-- | Run an action with every permission removed from a path, restored
-- after so that the scratch directory can be removed.
denied :: FilePath -> IO a -> IO a
denied path = bracket (Dir.getPermissions path <* Dir.setPermissions path Dir.emptyPermissions) (Dir.setPermissions path) . const

-- | The paths rooted before the first validity query, and the paths that
-- query asked about, where the daemon was asked nothing else first and
-- rooted something.
rootedBeforeAsked :: [Called] -> Maybe (Set StorePath, Set StorePath)
rootedBeforeAsked calls = case span isRooted calls of
  (roots@(_ : _), Queried asked : _) -> Just (Set.fromList [path | TempRooted path <- roots], asked)
  _ -> Nothing
  where
    isRooted = \case
      TempRooted _ -> True
      _ -> False

-- | A transport whose reads end once the client has sent the operation
-- that sets its options, as a daemon that goes away while it reads them
-- looks to the client.
losingOnSetOptions :: Conn.Transport IO -> IO (Conn.Transport IO)
losingOnSetOptions transport = do
  lost <- newIORef False
  let send builder = do
        when (BS.take (BS.length setOptionsCode) (BL.toStrict (BB.toLazyByteString builder)) == setOptionsCode) (writeIORef lost True)
        Conn.transportSend transport builder
      receive = readIORef lost >>= \gone -> if gone then pure Nothing else Conn.transportReceive transport
  pure transport {Conn.transportReceive = receive, Conn.transportSend = send}

-- | A transport that throws once the client sends the operation that sets
-- its options.
throwingOnSetOptions :: (Exception failure) => failure -> Conn.Transport IO -> Conn.Transport IO
throwingOnSetOptions failure transport = transport {Conn.transportSend = send}
  where
    send builder
      | BS.take (BS.length setOptionsCode) (BL.toStrict (BB.toLazyByteString builder)) == setOptionsCode = throwIO failure
      | otherwise = Conn.transportSend transport builder

-- | What a request that sets the client's options begins with: its
-- operation code, 19 on the wire, as a 64-bit number.
setOptionsCode :: BS.ByteString
setOptionsCode = BL.toStrict (BB.toLazyByteString (BB.word64LE 19))

-- ---------------------------------------------------------------------------
-- A daemon serving a store of its own
-- ---------------------------------------------------------------------------

-- | Evaluation and adds against a daemon serving a store of its own, over
-- memory.
servedTests :: IO [Bool]
servedTests =
  sequence
    [ runTestM "an evaluation hands the daemon builtins.toFile's text as it makes it, after the copy it names, and the daemon then takes the derivation" $
        withServedDaemon $ \served -> do
          Dir.createDirectoryIfMissing True (servedRoot served </> "src")
          BS.writeFile (servedRoot served </> "src" </> "hello.txt") "hello"
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
            evaluated <- evaluateRecording served ops "(let src = ./src; note = builtins.toFile \"note\" \"see ${src}\"; in derivation { name = \"served\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; inherit src note; }).drvPath"
            case evaluated of
              Left failure -> pure (Fail failure)
              Right (_, objects) -> case (Map.keys (eoSources objects), mapMaybe (parseStorePath defaultStoreDir) (Map.keys (eoStoreWrites objects)), mapMaybe (parseStorePath defaultStoreDir) (Map.keys (eoDerivations objects))) of
                ([src], [note], [drv]) -> do
                  let store = servedStore served
                  during <- traverse (isValid store) [src, note, drv]
                  added <- soAddEvalObjects ops objects
                  after <- traverse (isValid store) [src, note, drv]
                  references <- traverse (referencesIn store) [src, note, drv]
                  pure $
                    assertEqual "valid as evaluation made them" [True, True, False] during
                      `andThen` assertEqual "added" (Right ()) added
                      `andThen` assertEqual "valid after" [True, True, True] after
                      `andThen` assertEqual "references" [Set.empty, Set.singleton src, Set.fromList [src, note]] references
                (sources, writes, derivations) -> pure (Fail ("expected one copy, one write and one derivation, got: " <> T.pack (show (sources, writes, derivations)))),
      runTestM "a tree added through the daemon is valid in its store with the references it was added with" $
        withServedDaemon $ \served ->
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
            let entry = NAR.NarDirectory [("link", NAR.NarSymlink "somewhere"), ("data", NAR.NarRegular False "data")]
                store = servedStore served
            dependency <- soAddSourceTree ops "dependency" Set.empty (NAR.NarRegular False "dependency")
            case dependency of
              Left refusal -> pure (Fail (srMessage refusal))
              Right dependencyPath -> do
                tree <- soAddSourceTree ops "tree" (Set.singleton dependencyPath) entry
                held <- traverse (isValid store) (either (const []) (\path -> [dependencyPath, path]) tree)
                references <- either (const (pure Set.empty)) (referencesIn store) tree
                pure $
                  assertEqual "path" (first (untracedRefusal . badStorePathText) (makeSourcePath "tree" (sha256Digest (NAR.serialise entry)) (Set.singleton dependencyPath))) tree
                    `andThen` assertEqual "valid" [True, True] held
                    `andThen` assertEqual "references" (Set.singleton dependencyPath) references,
      runTestM "derivations the daemon only takes with their inputs valid are all added, whichever order their keys give" $
        withServedDaemon $ \served ->
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
            evaluated <- evaluateRecording served ops manyDependents
            case evaluated of
              Left failure -> pure (Fail failure)
              Right (_, objects) -> do
                added <- soAddEvalObjects ops objects
                held <- traverse (isValid (servedStore served)) (mapMaybe (parseStorePath defaultStoreDir) (Map.keys (eoDerivations objects)))
                pure $
                  assertEqual "derivations" (dependentCount + 1) (Map.size (eoDerivations objects))
                    `andThen` assertEqual "added" (Right ()) added
                    `andThen` assertEqual "all valid" True (and held && not (null held)),
      runTestM "a derivation whose input the daemon does not hold is refused in the daemon's words under the line that names it, and is not added" $
        withServedDaemon $ \served ->
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
            evaluated <- evaluateRecording served ops "(let input = derivation { name = \"input\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; }; in derivation { name = \"dependent\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"${input}\" ]; }).drvPath"
            case evaluated of
              Left failure -> pure (Fail failure)
              Right (named, objects) -> case (parseStorePath defaultStoreDir named, Map.keys (Map.delete named (eoDerivations objects))) of
                (Just dependentPath, [inputKey]) -> do
                  added <- soAddEvalObjects ops objects {eoDerivations = Map.filterWithKey (\key _ -> key == named) (eoDerivations objects)}
                  held <- isValid (servedStore served) dependentPath
                  pure $ case added of
                    Left (StoreRefusal traces message) ->
                      assertEqual "the daemon's words" True (("cannot read derivation '" <> inputKey <> "': ") `T.isPrefixOf` message)
                        `andThen` assertEqual "the line" ["while checking derivation '" <> named <> "'"] traces
                        `andThen` assertEqual "valid" False held
                    Right () -> Fail "expected the add to be refused"
                other -> pure (Fail ("expected the named derivation and its input, got: " <> T.pack (show other))),
      -- The same recipes, and the same words, as the local store's test of
      -- an add with a derivation that does not read.
      runTestM "an add with a derivation that does not read is refused as an unreadable .drv is, and sends nothing" $
        withServedDaemon $ \served ->
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops ->
            case recordedDerivation "readable" [] [] of
              Left failure -> pure (Fail failure)
              Right readable@(readablePath, _, _) -> do
                let broken = StorePath (T.replicate 32 "z") "broken.drv"
                    recipes = noObjects {eoDerivations = Map.insert (storePathToText defaultStoreDir broken) "not a derivation" (derivationMap [readable])}
                added <- soAddEvalObjects ops recipes
                held <- isValid (servedStore served) readablePath
                pure $
                  assertEqual "added" (Left (untracedRefusal ("error parsing derivation '" <> storePathToText defaultStoreDir broken <> "': ATerm parse error: expected 'D' but got 'n'"))) added
                    `andThen` assertEqual "held" False held,
      -- The daemon's store checks the derivation as it registers it, and
      -- the client hands the line of context it sends to the evaluation
      -- (checkInvariants in derivations.cc, 2.33.0 and later).  A text
      -- that does not parse is refused outside the check, under no line.
      runTestM "a .drv builtins.toFile hands the daemon that its store refuses is refused under the line that names it, and one that does not parse under none" $
        withServedDaemon $ \served ->
          withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
            let noOutputs = "Derive([],[],[],\"x86_64-linux\",\"/bin/sh\",[],[])"
                handed name contents = case soEvalWrites ops of
                  AddedAsMade made -> moAdd made (TextWrite name Set.empty contents)
                  WrittenInDirectory -> pure (Left (untracedRefusal "the store did not take writes as they are made"))
            checked <- handed "none.drv" noOutputs
            unparsed <- handed "unparsed.drv" "hello"
            left <- filter (".drv" `isSuffixOf`) <$> Dir.listDirectory (servedRoot served </> "store")
            pure $ case (makeTextPath "none.drv" (sha256Digest noOutputs) [], makeTextPath "unparsed.drv" (sha256Digest "hello") []) of
              (Right nonePath, Right unparsedPath) ->
                assertEqual "checked" (Left (StoreRefusal ["while checking derivation '" <> storePathToText defaultStoreDir nonePath <> "'"] "must have at least one output")) checked
                  `andThen` assertEqual "unparsed" (Left (untracedRefusal ("error parsing derivation '" <> storePathToText defaultStoreDir unparsedPath <> "': ATerm parse error: expected 'D' but got 'h'"))) unparsed
                  `andThen` assertEqual "derivations left" [] left
              _ -> Fail "no path for a text",
      runTestM "a build through the daemon realises the output, gives its builder's lines to the logger and roots ./result" $ testWithShell $ \shell -> do
        linked <- symlinksAvailable
        withServedDaemonConfigured unsandboxed $ \served -> case builtRecipe shell of
          Left failure -> pure (Fail failure)
          Right (built@(drvPath, _, _), builtOutput) -> do
            (logger, events) <- eventLogger
            let store = servedStore served
                config = (servedConfig served) {dscLogger = logger}
            withDaemonStore config (servedConnector served) $ \ops -> do
              added <- soAddEvalObjects ops noObjects {eoDerivations = derivationMap [built]}
              realised <- soBuild ops [(drvPath, Set.singleton "out")]
              valid <- isValid store builtOutput
              contents <- try (BS.readFile (storePathToFilePath (stDir store) builtOutput))
              logged <- events
              rooted <-
                if linked
                  then outLinkRooted served ops builtOutput
                  else Pass <$ putStrLn "  SKIP  out-link roots need symlink privilege"
              let building = Building drvPath Nothing
                  activity = [event | event <- logged, not (isMessage event)]
                  isMessage = \case LoggedMessage _ _ -> True; _ -> False
              pure $
                assertEqual "added" (Right ()) added
                  `andThen` assertEqual "built" (Right ()) realised
                  `andThen` assertEqual "valid" True valid
                  `andThen` assertEqual "contents" (Right "built\n") (first (\(err :: IOException) -> displayException err) contents)
                  `andThen` assertEqual "the build an activity of the logger, its builder's line the activity's" [LoggedStart building, LoggedActivityLine building "hi", LoggedStop building] activity
                  `andThen` rooted,
      runTestM "what a build would take is the same asked through the daemon and of the store opened directly, and asking builds and downloads nothing" $
        case (,) <$> builtRecipe "/bin/sh" <*> pairRecipe "/bin/sh" of
          Left failure -> pure (Fail failure)
          Right ((built@(builtDrv, _, _), builtOutput), (pair@(pairDrv, _, _), pairDev)) -> case servedPaths [(builtOutput, [])] of
            Left failure -> pure (Fail (T.pack failure))
            Right (publicKey, answer) -> withBinaryCache (\target _ -> answer target) $ \base requests -> do
              let cached = unsandboxed {ncSubstituters = [base], ncTrustedPublicKeys = [publicKey]}
                  planned ops =
                    soAddEvalObjects ops noObjects {eoDerivations = derivationMap [built, pair]}
                      *> soPlanMissing ops [(builtDrv, Set.singleton "out"), (pairDrv, Set.singleton "dev")]
                  expected =
                    MissingPaths
                      { mpBuild = Set.singleton pairDrv,
                        mpSubstitute = Set.singleton builtOutput,
                        mpUnknown = Set.empty,
                        mpDownloadSize = 0,
                        mpNarSize = fromIntegral (BS.length (servedNar builtOutput))
                      }
              withServedDaemonConfigured cached $ \served -> withScratch "nn-daemon-store-plan" $ \root -> do
                let direct = StoreDir (root </> "store")
                Dir.createDirectoryIfMissing True (unStoreDir direct)
                throughDaemon <- withDaemonStore (servedConfig served) (servedConnector served) planned
                openedDirectly <- withLocalStore quietLogger (settingsBuildConfig servedDefaults OpeningsPerRun cached direct) planned
                made <- traverse Dir.doesPathExist [storePathToFilePath dir path | dir <- [servedFileDir served, direct], path <- [builtOutput, pairDev]]
                asked <- requests
                pure $
                  assertEqual "through the daemon" (Right expected) throughDaemon
                    `andThen` assertEqual "opened directly" (Right expected) openedDirectly
                    `andThen` assertEqual "an output made" False (or made)
                    `andThen` assertEqual "requests for a NAR" [] (filter (== narRequest builtOutput) asked),
      -- Where the daemon lets only a client it trusts have its builders run,
      -- a client it does not trust is refused where a build would run one,
      -- and not where the output is already valid.
      runTestM "a build through a daemon that lets only a client it trusts have its builders run is served to a client it does not trust where the output is valid, stops with the daemon's refusal where a program would run, and is made for one it trusts" $ testWithShell $ \shell -> do
        case builtRecipe shell of
          Left failure -> pure (Fail failure)
          Right (built@(drvPath, _, _), builtOutput) -> do
            let refusal = Left (RealisationStopped (TE.encodeUtf8 (refusedBuildReport drvPath)) 1)
                building trust validBefore expectedBuild expectedValid =
                  withServedDaemonFor trust Ops.OnlyTrustedRunBuilders unsandboxed $ \served ->
                    withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
                      added <- soAddEvalObjects ops noObjects {eoDerivations = derivationMap [built]}
                      when validBefore (holdValid (stDB (servedStore served)) builtOutput)
                      realised <- soBuild ops [(drvPath, Set.singleton "out")]
                      valid <- isValid (servedStore served) builtOutput
                      pure (assertEqual "added" (Right ()) added `andThen` assertEqual "built" expectedBuild realised `andThen` assertEqual "valid" expectedValid valid)
            refused <- building Proto.NotTrusted False refusal False
            served <- building Proto.NotTrusted True (Right ()) True
            made <- building Proto.Trusted False (Right ()) True
            pure (refused `andThen` served `andThen` made),
      runTestM "a check through a daemon that lets only a client it trusts have its builders run stops with the daemon's refusal for a client it does not trust, whose output is valid, as the check builds it again" $ testWithShell $ \shell -> do
        case builtRecipe shell of
          Left failure -> pure (Fail failure)
          Right (built@(drvPath, _, _), builtOutput) ->
            withServedDaemonFor Proto.NotTrusted Ops.OnlyTrustedRunBuilders unsandboxed $ \served ->
              withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
                added <- soAddEvalObjects ops noObjects {eoDerivations = derivationMap [built]}
                holdValid (stDB (servedStore served)) builtOutput
                checked <- soCheck ops drvPath ("out" :| [])
                pure (assertEqual "added" (Right ()) added `andThen` assertEqual "checked" (Left (RealisationStopped (TE.encodeUtf8 (refusedBuildReport drvPath)) 1)) checked),
      -- A builtin fetch without unpacking decodes nothing the client
      -- supplies, and makes an output held to the hash its derivation
      -- fixes, so a client the daemon does not let have its builders run is
      -- served it.
      runTestM "a fetch that unpacks nothing through a daemon that lets only a client it trusts have its builders run is made for a client it does not trust" $
        let contents = "fetched for a client the daemon does not trust\n"
         in withHttpServer (\_ _ -> Send (httpResponse "200 OK" contents)) $ \url _ _ -> withServedDaemonFor Proto.NotTrusted Ops.OnlyTrustedRunBuilders unsandboxed $ \served ->
              case fetchRecipe "fetched" (OtherPlatform "builtin") "builtin:fetchurl" url contents of
                Right ((fetchedPath, fetchedDrv, fetchedAterm), fetchedOutput) -> do
                  let store = servedStore served
                      inputs = [(DepNode fetchedPath fetchedDrv Map.empty, fetchedOutput)]
                      recordedAterm path = if path == fetchedPath then Just fetchedAterm else Nothing
                  scanned <- withDaemonFixedOutputs (servedConfig served) (servedConnector served) recordedAterm (`fetchAndScan` inputs)
                  held <- isValid store fetchedOutput
                  fetched <- try (BS.readFile (storePathToFilePath (stDir store) fetchedOutput))
                  expected <- scanFetched (storePathToFilePath (stDir store) fetchedOutput)
                  pure $
                    assertEqual "scanned" (Right (Map.singleton fetchedOutput expected)) scanned
                      `andThen` assertEqual "held in the daemon's store" True held
                      `andThen` assertEqual "contents" (Right contents) (first (\(err :: IOException) -> displayException err) fetched)
                other -> pure (Fail ("expected a fixed-output recipe, got: " <> T.pack (show (snd <$> other)))),
      -- Upstream's daemon checks the outputs a client names, each of
      -- which alone has to be valid (DerivationGoal::checkPathValidity at
      -- 2.36.0).  dev is deleted from the daemon's store once both are
      -- built.
      runTestM "a check through the daemon needs the outputs it names valid, and no other" $ testWithShell $ \shell -> do
        withServedDaemonConfigured unsandboxed $ \served -> case pairRecipe shell of
          Left failure -> pure (Fail failure)
          Right (pair@(drvPath, _, _), devPath) -> do
            built <- withDaemonStore (servedConfig served) (servedConnector served) $ \ops ->
              soAddEvalObjects ops noObjects {eoDerivations = derivationMap [pair]} *> soBuild ops [(drvPath, Set.singleton "out")]
            deleted <- deleteStorePaths (servedStore served) [storeEntryName (spHash devPath <> "-" <> spName devPath)] (\_ _ -> pure ()) (const (pure ()))
            (checkedOut, checkedDev) <- withDaemonStore (servedConfig served) (servedConnector served) $ \ops ->
              (,) <$> soCheck ops drvPath ("out" :| []) <*> soCheck ops drvPath ("dev" :| [])
            pure $
              assertEqual "built" (Right ()) built
                `andThen` assertEqual "deleted" (Right ()) deleted
                `andThen` assertEqual "out checked" (Right ()) checkedOut
                `andThen` assertEqual "dev refused" (Left (RealisationStopped (TE.encodeUtf8 (cannotCheckMessage drvPath)) 1)) checkedDev,
      -- Upstream's worker keeps one goal to build a derivation whichever
      -- of its outputs the targets ask, so the targets of one call that
      -- name outputs of one derivation are one check of it.  dev is
      -- deleted from the daemon's store once both have been checked.
      runTestM "targets for two outputs of one derivation are one check through the daemon, which rebuilds once for both and not at all when one of them is not valid" $ testWithShell $ \shell -> do
        withServedDaemonConfigured unsandboxed $ \served -> case pairRecipe shell of
          Left failure -> pure (Fail failure)
          Right (pair@(drvPath, _, _), devPath) -> do
            let config = servedConfig served
                targets = [Proto.DerivedBuilt drvPath (Proto.someOutputs (Proto.OutputName name :| [])) | name <- ["out", "dev"]]
                isMessage = \case LoggedMessage _ _ -> True; _ -> False
                -- One call for both targets: its answer, and the
                -- activities the daemon reported meanwhile.
                checkedBoth = do
                  (logger, events) <- eventLogger
                  relay <- Client.newRelay defaultStoreDir logger
                  answer <-
                    withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (Client.relayMessage relay) $ \session ->
                      daemonOperation session (pure ()) (Client.buildPaths targets Proto.BuildCheck)
                  activity <- filter (not . isMessage) <$> events
                  pure (first opFailureText answer, activity)
                checking = Checking drvPath
            built <- withDaemonStore config (servedConnector served) $ \ops ->
              soAddEvalObjects ops noObjects {eoDerivations = derivationMap [pair]} *> soBuild ops [(drvPath, Set.singleton "out")]
            bothValid <- checkedBoth
            deleted <- deleteStorePaths (servedStore served) [storeEntryName (spHash devPath <> "-" <> spName devPath)] (\_ _ -> pure ()) (const (pure ()))
            devNotValid <- checkedBoth
            pure $
              assertEqual "built" (Right ()) built
                `andThen` assertEqual "both valid" (Right (), [LoggedStart checking, LoggedStop checking]) bothValid
                `andThen` assertEqual "deleted" (Right ()) deleted
                `andThen` assertEqual "dev not valid" (Left (cannotCheckMessage drvPath), []) devNotValid,
      runTestM "a push through the daemon writes to a cache byte for byte what a push of the store opened directly writes, the signatures and the content address the daemon answers in its narinfos" $
        withServedDaemon $ \served -> case throwawaySecretKey (BS.replicate ed25519SeedBytes 5) of
          Left failure -> pure (Fail (T.pack failure))
          Right (secretKey, _) -> pushedBothWays served secretKey,
      runTestM "a fetch through the daemon makes a builtin fetch's output valid in the daemon's store, and the scan reads it, while an input no substituter offers is left unread" $
        let contents = "fetched through the daemon\n"
         in withHttpServer (\_ _ -> Send (httpResponse "200 OK" contents)) $ \url _ _ -> withServedDaemonConfigured unsandboxed $ \served ->
              case (fetchRecipe "fetched" (OtherPlatform "builtin") "builtin:fetchurl" url contents, fetchRecipe "offered-nowhere" currentPlatform "/bin/sh" "http://127.0.0.1:9/never" contents) of
                (Right ((fetchedPath, fetchedDrv, fetchedAterm), fetchedOutput), Right ((otherPath, otherDrv, otherAterm), otherOutput)) -> do
                  let store = servedStore served
                      inputs = [(DepNode fetchedPath fetchedDrv Map.empty, fetchedOutput), (DepNode otherPath otherDrv Map.empty, otherOutput)]
                      recordedAterm path = lookup path [(fetchedPath, fetchedAterm), (otherPath, otherAterm)]
                  scanned <- withDaemonFixedOutputs (servedConfig served) (servedConnector served) recordedAterm (`fetchAndScan` inputs)
                  held <- traverse (isValid store) [fetchedOutput, otherOutput]
                  fetched <- try (BS.readFile (storePathToFilePath (stDir store) fetchedOutput))
                  expected <- scanFetched (storePathToFilePath (stDir store) fetchedOutput)
                  pure $
                    assertEqual "scanned" (Right (Map.singleton fetchedOutput expected)) scanned
                      `andThen` assertEqual "held in the daemon's store" [True, False] held
                      `andThen` assertEqual "contents" (Right contents) (first (\(err :: IOException) -> displayException err) fetched)
                (fetch, other) -> pure (Fail ("expected two fixed-output recipes, got: " <> T.pack (show (snd <$> fetch, snd <$> other)))),
      runTestM "a substitution through the daemon takes a path from a file:// cache that does not declare mass queries, and a path the cache lacks is unavailable" $
        withScratch "nn-daemon-store-cache" $ \cacheRoot -> case throwawaySecretKey (BS.replicate ed25519SeedBytes 6) of
          Left failure -> pure (Fail (T.pack failure))
          Right (secretKey, publicKey) -> do
            let cache = cacheRoot </> "cache"
                cached = lettered 'p' "cached"
                lacking = lettered 'q' "lacking"
                daemonConfig = unsandboxed {ncSubstituters = [directoryUrl cache], ncTrustedPublicKeys = [Signing.renderPublicKey publicKey]}
            pushed <- pushedToCache (cacheRoot </> "source") cache secretKey cached
            cacheInfo <- BS.readFile (cache </> cacheInfoFileName)
            withServedDaemonConfigured daemonConfig $ \served -> do
              outcomes <- withDaemonFixedOutputs (servedConfig served) (servedConnector served) (const Nothing) (\fixed -> traverse (fosSubstitute fixed) [cached, lacking])
              held <- traverse (isValid (servedStore served)) [cached, lacking]
              contents <- try (BS.readFile (storePathToFilePath (stDir (servedStore served)) cached </> "data"))
              pure $
                assertEqual "pushed to the cache" (Right (PushSummary 1 0)) pushed
                  `andThen` assertEqual "the cache names its store directory and no mass query" cacheInfoText cacheInfo
                  `andThen` assertEqual "outcomes" (map Right [ClosureComplete, ClosureUnavailable]) outcomes
                  `andThen` assertEqual "held in the daemon's store" [True, False] held
                  `andThen` assertEqual "contents" (Right (treeContents cached)) (first (\(err :: IOException) -> displayException err) contents),
      -- Upstream's forking daemon opens its substituters once in the
      -- process that serves a connection.
      runTestM "a daemon connection opens a cache that cannot be reached once, however many substitutions it asks, and the next connection opens it again" $
        withHttpServer (\_ _ -> Send (httpResponse "503 Service Unavailable" "")) $ \url requests _ ->
          withServedDaemonConfigured unsandboxed {ncSubstituters = [url], ncDownloadAttempts = attempts} $ \served -> do
            let substituteAll paths = withDaemonFixedOutputs (servedConfig served) (servedConnector served) (const Nothing) (\fixed -> traverse (fosSubstitute fixed) paths)
            firstOutcomes <- substituteAll [lettered 'a' "one", lettered 'b' "two", lettered 'c' "three"]
            afterFirst <- length <$> requests
            secondOutcomes <- substituteAll [lettered 'd' "four", lettered 'f' "five"]
            afterSecond <- length <$> requests
            pure $
              assertEqual "the first connection's outcomes" (replicate 3 (Right ClosureUnavailable)) firstOutcomes
                `andThen` assertEqual "the second connection's outcomes" (replicate 2 (Right ClosureUnavailable)) secondOutcomes
                `andThen` assertEqual "nix-cache-info requests after each connection" (fromIntegral attempts, 2 * fromIntegral attempts) (afterFirst, afterSecond)
    ]
  where
    attempts = 2

-- | A fixed-output derivation named @name@ that fetches a URL with a
-- builder and for a platform, as evaluation records it, and the path of its
-- output, which the contents it is fixed to make.
fetchRecipe :: Text -> Platform -> BS.ByteString -> Text -> BS.ByteString -> Either Text (Recorded, StorePath)
fetchRecipe name platform builder url contents = do
  output <- first badStorePathText (makeFixedOutputPath name "sha256" FlatIngestion (sha256Digest contents))
  let drv =
        Derivation
          { drvOutputs = [DerivationOutput "out" output "sha256" (bytesToHexText (sha256Digest contents))],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [],
            drvPlatform = platform,
            drvBuilder = builder,
            drvArgs = [],
            drvEnv = Map.fromList [("url", TE.encodeUtf8 url), ("out", TE.encodeUtf8 (storePathToText defaultStoreDir output))]
          }
  file <- first badStorePathText (drvFile name drv)
  pure ((drvFilePath file, drvFileDerivation file, drvFileATerm file), output)

-- | Paths added through the daemon, and one the store's own writer
-- registers with a deriver and a signature, pushed to a cache directory
-- through the daemon and, signed by the same key, from the store opened
-- directly: the two caches hold the same files, and the narinfos pushed
-- through the daemon carry the signature and the content address the
-- daemon answers.
pushedBothWays :: Served -> SecretKey -> IO TestResult
pushedBothWays served secretKey = fmap (either Fail id) . runExceptT $ do
  let store = servedStore served
      derived = lettered 'd' "derived.drv"
      derivedOutput = lettered 'f' "derived"
      derivedSource = servedRoot served </> "derived-source"
      deriver = Just (T.pack (storePathToFilePath (stDir store) derived))
      daemonCache = servedRoot served </> "cache-daemon"
      directCache = servedRoot served </> "cache-direct"
      pushTo cache = pushToDirectory (DirectoryPush cache [secretKey] PushNone)
      entry = NAR.NarDirectory [("link", NAR.NarSymlink "somewhere"), ("data", NAR.NarRegular False "data")]
      address = Proto.contentAddressFromParts (Proto.FixedMethod NarIngestion) "sha256" (sha256Digest (NAR.serialise entry))
  tree <- ExceptT . withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> runExceptT . withExceptT srMessage $ do
    dependency <- ExceptT (soAddSourceTree ops "dependency" Set.empty (NAR.NarRegular False "dependency"))
    ExceptT (soAddSourceTree ops "tree" (Set.singleton dependency) entry)
  -- The writer records a deriver, which a tree added through the daemon
  -- has none of, so the narinfos carry that line too, and a signature
  -- another store gave the path.
  liftIO $ do
    Dir.createDirectoryIfMissing True derivedSource
    BS.writeFile (derivedSource </> "data") "built from a derivation"
    addToStore store derivedSource derivedOutput deriver [tree]
    registration <- registrationFor store derivedOutput deriver [tree]
    registerPath (stDB store) registration {prSignatures = maybe Set.empty Set.singleton (Proto.signatureFromParts "another-store-1" "\x01\x02")}
  let roots = [derivedOutput, tree]
  (throughDaemon, direct, daemonFiles, directFiles) <- liftIO $ do
    throughDaemon <- withDaemonPushSource (servedConfig served) (servedConnector served) (\source -> pushTo daemonCache source roots)
    direct <- pushTo directCache (localPushSource store) roots
    (,,,) throughDaemon direct <$> cacheListing daemonCache <*> cacheListing directCache
  let narInfoLines path = maybe [] BS8.lines (lookup (T.unpack (spHash path) <> ".narinfo") daemonFiles)
  pure $
    assertEqual "pushed through the daemon" (Right (PushSummary 3 0)) throughDaemon
      `andThen` assertEqual "pushed directly" (Right (PushSummary 3 0)) direct
      `andThen` assertEqual "the files of the two caches" directFiles daemonFiles
      `andThen` assertEqual "a narinfo and a NAR for each path, and the cache's own file" True (length daemonFiles > 6)
      `andThen` assertEqual "the signature the store records of a path, in its narinfo" True ("Sig: another-store-1:AQI=" `elem` narInfoLines derivedOutput)
      `andThen` assertEqual "the content address the daemon recorded of the tree added through it, in its narinfo" (maybe [] (\ca -> ["CA: " <> TE.encodeUtf8 (Proto.renderContentAddress ca)]) address) (filter (BS.isPrefixOf "CA: ") (narInfoLines tree))

-- | What the tree of a path holds in its file @data@.
treeContents :: StorePath -> BS.ByteString
treeContents path = TE.encodeUtf8 (spName path) <> "\n"

-- | A store of its own under a directory, holding a path with a tree, which
-- is pushed to a @file://@ cache directory as 'pushToDirectory' writes one.
pushedToCache :: FilePath -> FilePath -> SecretKey -> StorePath -> IO (Either Text PushSummary)
pushedToCache sourceDir cache secretKey path = do
  let tree = sourceDir </> "tree"
      storeDir = sourceDir </> "store"
  traverse_ (Dir.createDirectoryIfMissing True) [tree, storeDir]
  BS.writeFile (tree </> "data") (treeContents path)
  bracket (openStore quietLogger (StoreDir storeDir)) closeStore $ \store -> do
    addToStore store tree path Nothing []
    pushToDirectory (DirectoryPush cache [secretKey] PushNone) (localPushSource store) [path]

-- | The daemon's own settings for a build: unsandboxed, with no cache to
-- ask.
unsandboxed :: NixConfig
unsandboxed = defaultNixConfig {ncSandbox = Just SandboxDisabled, ncSubstituters = []}

-- | A derivation named @built@ whose builder, run by the shell given,
-- writes a line and its output, as evaluation records it, and the output's
-- path: input-addressed, as a daemon checks it is before it builds.
builtRecipe :: Text -> Either Text (Recorded, StorePath)
builtRecipe shell = do
  file <- first badStorePathText (inputAddressed "built" [] (mkTestBuildDrv shell (StorePath (T.replicate 32 "0") "built") "echo hi; echo built > $out"))
  case drvOutputs (drvFileDerivation file) of
    [output] -> Right ((drvFilePath file, drvFileDerivation file, drvFileATerm file), doPath output)
    other -> Left ("expected the one output, got " <> T.pack (show (length other)))

-- | A derivation named @pair@ whose builder, run by the shell given, writes
-- its two outputs, @out@ and @dev@, as evaluation records it, and the path
-- of @dev@: input-addressed, as a daemon checks it is before it builds.
pairRecipe :: Text -> Either Text (Recorded, StorePath)
pairRecipe shell = do
  let lone = mkTestBuildDrv shell (StorePath (T.replicate 32 "0") "pair") "echo out > $out && echo dev > $dev"
  file <- first badStorePathText (inputAddressed "pair" [] lone {drvOutputs = drvOutputs lone ++ [DerivationOutput "dev" (StorePath (T.replicate 32 "0") "pair-dev") "" ""]})
  case [doPath output | output <- drvOutputs (drvFileDerivation file), doName output == "dev"] of
    [dev] -> Right ((drvFilePath file, drvFileDerivation file, drvFileATerm file), dev)
    other -> Left ("expected the one dev output, got " <> T.pack (show (length other)))

-- | The link a build's output is given in the working directory, a
-- directory of its own, by name alone: made, pointing at the output, and
-- the output the daemon's store roots through it.
outLinkRooted :: Served -> StoreOps IO -> StorePath -> IO TestResult
outLinkRooted served ops builtOutput = do
  let store = servedStore served
  rooted <- Dir.withCurrentDirectory (servedRoot served) (soAddOutLinkRoot ops "result" builtOutput)
  case rooted of
    Left failure -> pure (Fail failure)
    Right link -> do
      target <- Dir.getSymbolicLinkTarget link
      roots <- findRoots store
      pure $
        assertEqual "named in the working directory" "result" (takeFileName link)
          `andThen` assertEqual "points at the output" (storePathToFilePath (stDir store) builtOutput) target
          `andThen` assertEqual "rooted by the daemon's store" [GcRoot link (T.pack (storePathToFilePath (stDir store) builtOutput))] roots

-- | An expression of one input derivation and the many that name it as an
-- input, so that some sort before it.
manyDependents :: Text
manyDependents =
  T.unlines
    [ "let",
      "  input = derivation { name = \"input\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; };",
      "  dependent = n: derivation { name = \"dependent-${toString n}\"; system = \"x86_64-linux\"; builder = \"/bin/sh\"; args = [ \"${input}\" ]; };",
      "in builtins.concatStringsSep \"\\n\" (map (n: (dependent n).drvPath) (builtins.genList (n: n) " <> T.pack (show dependentCount) <> "))"
    ]

-- | Evaluate an expression that is a string in a read-write session over
-- the daemon's store, and answer the string and what the session recorded
-- for the store to add, as a command reads it from the session.
evaluateRecording :: Served -> StoreOps IO -> Text -> IO (Either Text (Text, EvalObjects))
evaluateRecording served ops source = do
  st <- newEvalStateWith quietLogger unrestrictedPolicy [] (ReadWriteSession ops) (servedFileDir served) (servedRoot served)
  evaluated <- evalNixIOIn st (servedRoot served) source
  made <- EvalObjects . sourceCopies <$> readIORef (esSourcePathCache st) <*> readIORef (esStoreWriteCache st) <*> readIORef (esDrvClosure st)
  pure $ case evaluated of
    Right (VStr bytes _) -> either (\err -> Left ("the string is not UTF-8: " <> T.pack (show err))) (\text -> Right (text, made)) (TE.decodeUtf8' bytes)
    Right other -> Left ("expected a string, got: " <> T.pack (show other))
    Left failure -> Left failure

-- | The references a store records for a path.
referencesIn :: Store -> StorePath -> IO (Set StorePath)
referencesIn store path = Set.fromList . mapMaybe (parseStorePath (stDir store)) <$> queryReferences (stDB store) path

-- | Collecting garbage through a daemon serving a store of its own: the
-- collection a command asks for, what a client that only asks for a report
-- is told, the limit on what a collection frees, and the roots other
-- connections hold.
collectionTests :: IO [Bool]
collectionTests =
  sequence
    [ runTestM "a collection through the daemon deletes the dead paths, names them as the wire does with the bytes they held, and keeps a rooted path and what it references" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              kept = lettered 'a' "kept"
              dependency = lettered 'b' "dependency"
              dead = lettered 'c' "dead"
          plantPath store dependency []
          plantPath store kept [dependency]
          plantPath store dead []
          rootPath store kept
          collected <- collecting served colCollectDead
          valid <- traverse (isValid store) [kept, dependency, dead]
          treeKept <- Dir.doesPathExist (storePathToFilePath (stDir store) dead)
          pure $
            assertEqual "collected" (Right (Proto.GCResult (Set.singleton (wireName dead)) (treeBytes dead))) collected
              `andThen` assertEqual "valid" [True, True, False] valid
              `andThen` assertEqual "the dead path's tree is on disk" False treeKept,
      -- An upload holds its path's lock, whose file stays ("Nix.Store.Lock")
      -- where upstream's add deletes it, so the collection finds a lock file
      -- beside each path and must name and count the paths alone, as
      -- upstream's names and counts them.
      runTestM "a collection through the daemon of paths uploaded to it names each path once with the bytes it held, and so does a report of the dead paths" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              uploads = [(lettered 'm' "uploaded-large", BS.replicate 1024 0), (lettered 'n' "uploaded-small", BS.replicate 512 0)]
              paths = map fst uploads
          uploaded <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session ->
            traverse (uploadTo session) uploads
          locks <- traverse (Dir.doesPathExist . pathLockFilePath (stDir store)) paths
          reportedDead <- requesting served (Ops.GCRequest Proto.ReturnDead Proto.WholeStore maxBound)
          collected <- collecting served colCollectDead
          pure $
            assertEqual "the uploads" [Right (), Right ()] uploaded
              `andThen` assertEqual "each upload left its path's lock file" [True, True] locks
              `andThen` assertEqual "dead" (Right (Proto.GCResult (Set.fromList (map wireName paths)) 0)) reportedDead
              `andThen` assertEqual "collected" (Right (Proto.GCResult (Set.fromList (map wireName paths)) 1536)) collected,
      -- A build that fails before it makes its output leaves the output's
      -- lock file, as upstream's does, and upstream's collection takes that
      -- file for a store path, so the daemon's answer names and counts it,
      -- and so does its report of the dead paths.  Where lock files are
      -- kept in the state directory it is no entry of the store directory,
      -- and the collection removes it unnamed.
      runTestM "a collection through the daemon names the lock file a failed build left beside the output it did not make, and so does a report of the dead paths" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              failed = lettered 'q' "failed-output"
              lockFile = pathLockFilePath (stDir store) failed
              listed = [wireName (StorePath (spHash failed) (spName failed <> ".lock")) | takeDirectory lockFile == unStoreDir (stDir store)]
          prepareLockDirectory (stDir store)
          BS.writeFile lockFile ""
          reportedDead <- requesting served (Ops.GCRequest Proto.ReturnDead Proto.WholeStore maxBound)
          collected <- collecting served colCollectDead
          lockLeft <- Dir.doesPathExist lockFile
          pure $
            assertEqual "dead" (Right (Proto.GCResult (Set.fromList listed) 0)) reportedDead
              `andThen` assertEqual "collected" (Right (Proto.GCResult (Set.fromList listed) 0)) collected
              `andThen` assertEqual "the lock file left" False lockLeft,
      runTestM "a delete of named paths through the daemon deletes a dead path, and refuses a live one in upstream's words and leaves it" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              dead = lettered 'd' "named-dead"
              live = lettered 'k' "named-live"
          plantPath store dead []
          plantPath store live []
          rootPath store live
          deleted <- collecting served (`colDeleteNamed` Set.singleton dead)
          refused <- collecting served (`colDeleteNamed` Set.singleton live)
          valid <- traverse (isValid store) [dead, live]
          pure $
            assertEqual "deleted" (Right (Proto.GCResult (Set.singleton (wireName dead)) (treeBytes dead))) deleted
              `andThen` assertEqual "refused" (Left (specificStillAliveMessage (storePathToText defaultStoreDir live))) refused
              `andThen` assertEqual "valid" [False, True] valid,
      runTestM "a collection that only reports names the live paths or the dead ones, and a collection that may free no byte does nothing" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              kept = lettered 'f' "reported-kept"
              dependency = lettered 'g' "reported-dependency"
              dead = lettered 'h' "reported-dead"
              wholeStore action = requesting served . Ops.GCRequest action Proto.WholeStore
          plantPath store dependency []
          plantPath store kept [dependency]
          plantPath store dead []
          rootPath store kept
          live <- wholeStore Proto.ReturnLive maxBound
          reportedDead <- wholeStore Proto.ReturnDead maxBound
          nothing <- wholeStore Proto.DeleteDead 0
          valid <- traverse (isValid store) [kept, dependency, dead]
          pure $
            assertEqual "live" (Right (Proto.GCResult (Set.fromList (map wireName [kept, dependency])) 0)) live
              `andThen` assertEqual "dead" (Right (Proto.GCResult (Set.singleton (wireName dead)) 0)) reportedDead
              `andThen` assertEqual "no byte to free" (Right (Proto.GCResult Set.empty 0)) nothing
              `andThen` assertEqual "valid" [True, True, True] valid,
      runTestM "a listing of the live paths or the dead ones leaves the record of a root that is gone, whose path is dead, and a collection removes it" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              dead = lettered 'a' "unrooted-dead"
              rootsFolder = servedRoot served </> "kept"
              records = Dir.listDirectory (autoRootsDir (stDir store))
              wholeStore (action, limit) = requesting served (Ops.GCRequest action Proto.WholeStore limit)
          plantPath store dead []
          rooted <- addFileRoot store rootsFolder dead
          Dir.removeDirectoryRecursive rootsFolder
          planted <- records
          listed <- traverse wholeStore [(Proto.ReturnLive, maxBound), (Proto.ReturnDead, maxBound), (Proto.ReturnLive, 0), (Proto.ReturnDead, 0)]
          kept <- records
          collected <- wholeStore (Proto.DeleteDead, maxBound)
          left <- records
          let naming paths = Right (Proto.GCResult (Set.fromList (map wireName paths)) 0)
          pure $
            assertEqual "rooted" (Right ()) rooted
              `andThen` assertEqual "records" 1 (length planted)
              `andThen` assertEqual "listed" [naming [], naming [dead], naming [], naming []] listed
              `andThen` assertEqual "records after the listings" planted kept
              `andThen` assertEqual "collected" (Right (Set.singleton (wireName dead))) (Proto.gcResultPaths <$> collected)
              `andThen` assertEqual "records after the collection" [] left,
      -- Upstream's daemon before 2.36.0 and Lix's delete files to answer.
      -- Lix's versions order after 2.36.0 and its protocol is older, and a
      -- daemon states no version before protocol 1.33.
      runTestM "a client that looks for the dead paths asks no daemon that may delete to answer, and says why" $ do
        let latest = Proto.vnMinor Proto.latestVersionNumber
            refused =
              [ (latest, "2.34.9"),
                (latest, "2.35.2"),
                (latest, "2.36.0pre20260401_0123abc"),
                (latest, "2.36pre20260401_0123abc"),
                (latest, ""),
                (latest, "unknown"),
                (latest, "~2.36.0"),
                (32, "2.36.0"),
                (35, "2.93.3"),
                (35, "2.96.0 ssh-ng-extended-options")
              ]
            answering = "to answer, the daemon of a Nix older than 2.36.0, or of Lix, deletes the files in the store directory that are no store paths. To list the dead paths, upgrade the daemon to Nix 2.36.0 or later."
        outcomes <- traverse (uncurry (findingDead [])) refused
        older <- findingDead [] latest "2.34.9"
        unstated <- findingDead [] 32 "2.36.0"
        pure $
          assertEqual "asked, or not refused" [] [version | (version, (asked, found)) <- zip refused outcomes, not (null asked) || not (isLeft found)]
            `andThen` assertEqual "an older one's refusal" ([], Left ("the daemon states its version as '2.34.9', so it is not asked for the dead paths: " <> answering)) older
            `andThen` assertEqual "the refusal of one that states none" ([], Left ("the daemon states no version, so it is not asked for the dead paths: " <> answering)) unstated,
      runTestM "a client asks nova-nix's daemon and upstream's from 2.36.0 on for the dead paths, and passes over a name in the answer that is no store path" $ do
        let latest = Proto.vnMinor Proto.latestVersionNumber
            stated = ["2.36.0", "2.36.0+1", "2.36.1", "2.37.0pre20260601_0123abc", "3.0.0", "nova-nix 0.18.0.0"]
            answer = [wireName fooPath, "/nix/store/debris", "/nix/store/\xff", wireName barPath]
        outcomes <- traverse (findingDead answer latest) stated
        pure (assertEqual "asked and found" (map (const ([Ops.GCRequest Proto.ReturnDead Proto.WholeStore maxBound], Right [DeadPath fooPath Nothing, DeadPath barPath Nothing])) stated) outcomes),
      -- The answer that names the dead paths has no sizes, so each path's is
      -- the one its row records, which a tree with no row has none of.
      runTestM "a client finds through the daemon the dead paths, each with its recorded size, and a collection then deletes those" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              kept = lettered 'a' "found-kept"
              dead = lettered 'b' "found-dead"
              bare = lettered 'c' "found-bare"
          forM_ [kept, dead, bare] $ \path -> do
            let tree = storePathToFilePath (stDir store) path
            Dir.createDirectoryIfMissing True tree
            BS.writeFile (tree </> "data") "data"
          rows <- traverse (\path -> registrationFor store path Nothing []) [kept, dead]
          traverse_ (registerPath (stDB store)) rows
          rootPath store kept
          found <- collecting served colFindDead
          valid <- traverse (isValid store) [kept, dead]
          collected <- collecting served colCollectDead
          let deadSize = toInteger . prNarSize <$> find ((== dead) . prPath) rows
          pure $
            assertEqual "found" (Right [DeadPath dead deadSize, DeadPath bare Nothing]) found
              `andThen` assertEqual "valid after it" [True, True] valid
              `andThen` assertEqual "collected" (Right (Set.fromList (map wireName [dead, bare]))) (Proto.gcResultPaths <$> collected),
      -- Each planted tree holds as many bytes as its name has characters.
      runTestM "a collection through the daemon stops after the path that takes the bytes freed above the client's limit, leaving the paths past it valid and on disk, and the next collection deletes the rest" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              one = lettered 'a' "limit-one"
              two = lettered 'b' "limit-two"
              three = lettered 'c' "limit-three"
          traverse_ (\path -> plantPath store path []) [one, two, three]
          limited <- requesting served (Ops.GCRequest Proto.DeleteDead Proto.WholeStore 9)
          afterLimit <- (,) <$> isValid store three <*> Dir.doesPathExist (storePathToFilePath (stDir store) three)
          rest <- collecting served colCollectDead
          afterRest <- Dir.doesPathExist (storePathToFilePath (stDir store) three)
          pure $
            assertEqual "limited" (Right (Proto.GCResult (Set.fromList (map wireName [one, two])) 18)) limited
              `andThen` assertEqual "the path past the limit: valid, on disk" (True, True) afterLimit
              `andThen` assertEqual "the rest" (Right (Proto.GCResult (Set.singleton (wireName three)) (treeBytes three))) rest
              `andThen` assertEqual "the rest: on disk" False afterRest,
      -- A listing names the entries of the store directory that the roots
      -- and the temporary roots keep, whether or not a row bears them, and
      -- the lock file of a temporarily rooted path, as upstream's does:
      -- what is kept for nothing there is left out.
      runTestM "a listing of the live paths names a rooted tree, a temporarily rooted tree that has no row and its lock file, and leaves out a rooted path that has no tree and a temporary root that has neither" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              kept = lettered 'a' "listed-kept"
              treeless = lettered 'b' "listed-treeless"
              unregistered = lettered 'c' "listed-unregistered"
              lockOfUnregistered = StorePath (spHash unregistered) (spName unregistered <> ".lock")
              absent = lettered 'd' "listed-absent"
          plantPath store kept []
          plantPath store treeless []
          Dir.removeDirectoryRecursive (storePathToFilePath (stDir store) treeless)
          Dir.createDirectoryIfMissing True (storePathToFilePath (stDir store) unregistered)
          BS.writeFile (storePathToFilePath (stDir store) lockOfUnregistered) ""
          traverse_ (rootPath store) [kept, treeless]
          live <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
            traverse_ (daemonOperation session (pure ()) . Client.addTempRoot) [unregistered, absent]
            requesting served (Ops.GCRequest Proto.ReturnLive Proto.WholeStore maxBound)
          pure (assertEqual "live" (Right (Proto.GCResult (Set.fromList (map wireName [kept, unregistered, lockOfUnregistered])) 0)) live),
      -- An upload's path is a temporary root of its connection, and its
      -- lock file stays once the path is registered ("Nix.Store.Lock"),
      -- where upstream's add deletes it then, so a listing of the live
      -- paths names the path alone, as upstream's names it.
      runTestM "a listing of the live paths while an upload's connection holds its path names the path and not the lock file the upload left" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              uploaded = lettered 'p' "listed-uploaded"
          (uploadOutcome, live) <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
            outcome <- uploadTo session (uploaded, "listed")
            (,) outcome <$> requesting served (Ops.GCRequest Proto.ReturnLive Proto.WholeStore maxBound)
          lockLeft <- Dir.doesPathExist (pathLockFilePath (stDir store) uploaded)
          pure $
            assertEqual "the upload" (Right ()) uploadOutcome
              `andThen` assertEqual "its lock file stayed" True lockLeft
              `andThen` assertEqual "live" (Right (Proto.GCResult (Set.singleton (wireName uploaded)) 0)) live,
      -- Upstream's collector takes the lock and finds the roots before it
      -- sees there is no byte to free, then says the lines of its link
      -- cleanup.
      runTestM "a collection through the daemon that may free no byte says it finds the roots and cleans up its links, and deletes nothing" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              dead = lettered 'a' "left-alone"
          plantPath store dead []
          (outcome, said) <- requestingSaid served (Ops.GCRequest Proto.DeleteDead Proto.WholeStore 0)
          valid <- isValid store dead
          pure $
            assertEqual "outcome" (Right (Proto.GCResult Set.empty 0)) outcome
              `andThen` assertEqual "said" (Just ["finding garbage collector roots..."]) (beforeLinkLines said)
              `andThen` assertEqual "valid" True valid,
      runTestM "a delete of named paths through the daemon stops after the path that takes the bytes freed above the client's limit" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              one = lettered 'a' "named-one"
              two = lettered 'b' "named-two"
          traverse_ (\path -> plantPath store path []) [one, two]
          limited <- requesting served (Ops.GCRequest Proto.DeleteSpecific (Proto.SpecificPaths (Set.fromList [one, two]) False) 0)
          valid <- traverse (isValid store) [one, two]
          pure $
            assertEqual "limited" (Right (Proto.GCResult (Set.singleton (wireName one)) (treeBytes one))) limited
              `andThen` assertEqual "valid" [False, True] valid,
      -- Where lock files are beside the paths, the lock file of a
      -- registered path is refused, in the words a delete by name uses.
      -- Where they are kept in the state directory, an entry of the store
      -- directory so named is a path like any other.
      runTestM "a delete of named paths through the daemon refuses the lock file of a registered path where lock files are beside the paths, and leaves it, and deletes an entry so named elsewhere" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              guarded = lettered 'a' "locked"
              lockFile = lettered 'a' "locked.lock"
          plantPath store guarded []
          BS.writeFile (storePathToFilePath (stDir store) lockFile) ""
          outcome <- collecting served (`colDeleteNamed` Set.singleton lockFile)
          left <- (,) <$> isValid store guarded <*> Dir.doesPathExist (storePathToFilePath (stDir store) lockFile)
          pure $ case lockPlacement of
            BesidePath ->
              assertEqual "refused" (Left True) (first (\message -> ("names the lock file of " <> storePathBasename guarded) `T.isInfixOf` message) outcome)
                `andThen` assertEqual "left as it was" (True, True) left
            InStateDirectory ->
              assertEqual "deleted" (Right (Proto.GCResult (Set.singleton (wireName lockFile)) 0)) outcome
                `andThen` assertEqual "the path standing, the entry gone" (True, False) left,
      -- A client's limit counts from the first line the collection says:
      -- upstream's, then a line for each path, and its own for stopping.
      runTestM "a collection through the daemon says its progress to the client that asked, and that it stopped" $
        withServedDaemon $ \served -> do
          let store = servedStore served
          traverse_ (\path -> plantPath store path []) [lettered 'a' "said-one", lettered 'b' "said-two"]
          (outcome, said) <- requestingSaid served (Ops.GCRequest Proto.DeleteDead Proto.WholeStore 5)
          let quoted path = "deleting '/nix/store/" <> TE.encodeUtf8 (storePathBasename path) <> "'"
          pure $
            assertEqual "outcome" True (isRight outcome)
              `andThen` assertEqual "said" (Just ["finding garbage collector roots...", "deleting garbage...", quoted (lettered 'a' "said-one"), "deleted more than 5 bytes; stopping"]) (beforeLinkLines said),
      -- A name is the entry's own bytes: a backslash in it is no
      -- separator on a host whose separator is a slash.
      runTestM "a collection through the daemon names a deleted entry by its own bytes" $
        if onWindows
          then Pass <$ putStrLn "  SKIP  a backslash separates the names of entries on this host"
          else withServedDaemon $ \served -> do
            let store = servedStore served
                junk = "junk\\name"
            BS.writeFile (unStoreDir (stDir store) </> junk) "xyz"
            collected <- collecting served colCollectDead
            pure (assertEqual "collected" (Right (Proto.GCResult (Set.singleton ("/nix/store/" <> BS8.pack junk)) 3)) collected),
      runTestM "a collection through the daemon keeps a path another connection has rooted, and deletes it once that connection has ended" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              held = lettered 'i' "held"
              config = servedConfig served
          plantPath store held []
          (rooted, whileHeld, stillValid) <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
            rooted <- daemonOperation session (pure ()) (Client.addTempRoot held)
            whileHeld <- collecting served colCollectDead
            stillValid <- isValid store held
            pure (first opFailureText rooted, whileHeld, stillValid)
          afterwards <- collecting served colCollectDead
          pure $
            assertEqual "rooted" (Right ()) rooted
              `andThen` assertEqual "collected while held" (Right (Proto.GCResult Set.empty 0)) whileHeld
              `andThen` assertEqual "valid while held" True stillValid
              `andThen` assertEqual "collected once it ended" (Right (Proto.GCResult (Set.singleton (wireName held)) (treeBytes held))) afterwards,
      runTestM "a client has the daemon optimise its store, and is told what that freed" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              paths = [lettered 'n' "optimised-one", lettered 'p' "optimised-two"]
              fileOf path = storePathToFilePath (stDir store) path </> "f"
          forM_ paths $ \path -> do
            let tree = storePathToFilePath (stDir store) path
            Dir.createDirectoryIfMissing True tree
            BS.writeFile (fileOf path) "shared\n"
            canonicalizeMetadata tree
            registrationFor store path Nothing [] >>= registerPath (stDB store)
          said <- newIORef []
          let config = servedConfig served
              note = \case
                Proto.StderrNext line -> modifyIORef' said (BS8.strip line :)
                _ -> pure ()
          optimised <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) note $ \session ->
            first opFailureText <$> daemonOperation session (pure ()) Client.optimiseStore
          relayed <- reverse <$> readIORef said
          names <- traverse (fileNames . fileOf) paths
          pure $
            assertEqual "optimised" (Right ()) optimised
              `andThen` assertEqual "said" ["0.0 KiB freed by hard-linking 1 files"] relayed
              `andThen` assertEqual "one file" True (case names of [(one, _), (two, _)] -> one == two; _ -> False),
      runTestM "a daemon whose settings say auto-optimise-store optimises each tree a client adds" $
        withServedDaemonConfigured defaultNixConfig {ncAutoOptimiseStore = True} $ \served -> do
          let store = servedStore served
              entry = NAR.NarRegular False "shared\n"
          added <- withDaemonStore (servedConfig served) (servedConnector served) $ \ops ->
            traverse (\name -> soAddSourceTree ops name Set.empty entry) ["auto-one", "auto-two"]
          case sequence added of
            Left refusal -> pure (Fail (T.pack (show refusal)))
            Right paths -> do
              names <- traverse (fileNames . storePathToFilePath (stDir store)) paths
              pure (assertEqual "one file with three names" (True, [3, 3]) (case names of [(one, _), (two, _)] -> one == two; _ -> False, map snd names)),
      runTestM "a delete of no path through the daemon deletes nothing" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              dead = lettered 'j' "unnamed-dead"
          plantPath store dead []
          none <- collecting served (`colDeleteNamed` Set.empty)
          valid <- isValid store dead
          pure (assertEqual "none" (Right (Proto.GCResult Set.empty 0)) none `andThen` assertEqual "valid" True valid),
      -- What each request comes to, in every branch.  A request for specific
      -- paths other than a delete of them reaches the daemon only over a
      -- protocol that carries them, which the daemon does not negotiate.
      runTest "a request comes to what upstream's collector makes of it, and each refusal is made where the request is refused" $
        let named = Set.fromList [lettered 'a' "one", lettered 'b' "two"]
            request action considered = collectionOf . Ops.GCRequest action considered
            everyAction = [Proto.ReturnLive, Proto.ReturnDead, Proto.DeleteDead, Proto.DeleteSpecific]
            withinPaths = CollectionRefused "the nova-nix daemon does not collect garbage within specific paths yet"
         in assertEqual
              "collections"
              ( [FindRootsOnly KeepsUnusedLinks, FindRootsOnly KeepsUnusedLinks, FindRootsOnly DeletesUnusedLinks, FindRootsOnly DeletesUnusedLinks],
                [ListLive, ListDead, SweepDead 7, CollectionRefused "Cannot delete the entire store"],
                replicate 8 NothingToCollect,
                [DeleteNamed named 7, CollectionRefused "the nova-nix daemon does not delete the referrers of the paths it is given yet"],
                replicate 3 withinPaths
              )
              ( [request action Proto.WholeStore 0 | action <- everyAction],
                [request action Proto.WholeStore 7 | action <- everyAction],
                [request action (Proto.SpecificPaths Set.empty referrers) 7 | action <- everyAction, referrers <- [False, True]],
                [request Proto.DeleteSpecific (Proto.SpecificPaths named referrers) 7 | referrers <- [False, True]],
                [request action (Proto.SpecificPaths named False) 7 | action <- [Proto.ReturnLive, Proto.ReturnDead, Proto.DeleteDead]]
              )
    ]
  where
    wireName = TE.encodeUtf8 . storePathToText defaultStoreDir
    -- The bytes a planted tree holds.
    treeBytes = fromIntegral . T.length . spName
    -- Upload a file of the contents given as the path given, its NAR sent
    -- in one chunk.
    uploadTo session (path, contents) = do
      let nar = NAR.serialise (NAR.NarRegular False contents)
      sent <- newIORef False
      let source = atomicModifyIORef' sent (\done -> (True, if done then BS.empty else nar))
      case Proto.narHashFromDigest (sha256Digest nar) of
        Nothing -> pure (Left "a SHA-256 digest made no NAR hash")
        Just narHash ->
          let info = Proto.ValidPathInfo path ((sampleInfo narHash Set.empty) {Proto.upiNarSize = fromIntegral (BS.length nar)})
           in first opFailureText <$> daemonOperation session (pure ()) (Client.addToStoreNar info Ops.NoRepair Ops.NoCheckSigs source)
    collecting served = withDaemonCollector (servedConfig served) (servedConnector served)
    -- What a client that looks for the dead paths finds through a daemon in
    -- memory that answers with the names given and holds no path, speaks
    -- the protocol of the minor number given and states a version, with the
    -- collections the daemon was asked for.
    findingDead answer minor stated = do
      asked <- newIORef []
      dials <- newDials
      let store =
            unavailableStore
              { Ops.dsCollectGarbage = \_ request -> Right (Proto.GCResult (Set.fromList answer) 0) <$ modifyIORef' asked (request :),
                Ops.dsQueryPathInfo = \_ _ -> pure (Right Nothing)
              }
          server = (serverConfigAt daemonVersion {Proto.versionNumber = Proto.VersionNumber 1 minor}) {Conn.scNixVersion = stated}
      found <- withDaemonCollector (storeConfig defaultStoreDir) (memoryConnector dials (Conn.serveConnection server Proto.Trusted store)) colFindDead
      (,) <$> readIORef asked <*> pure found
    -- What a collection that deletes said before the two lines its cleanup
    -- of the store's links ends it with, which say what the links save in
    -- the blocks of a directory, which the volume decides.
    beforeLinkLines said = case reverse said of
      saving : "deleting unused links..." : before
        | "note: hard linking is currently saving " `BS.isPrefixOf` saving -> Just (reverse before)
      _ -> Nothing
    -- A request as 'requesting' makes it, with the lines the daemon said
    -- while it worked.
    requestingSaid served request = do
      said <- newIORef []
      let config = servedConfig served
          note = \case
            Proto.StderrNext line -> modifyIORef' said (BS8.strip line :)
            _ -> pure ()
      outcome <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) note $ \session ->
        first opFailureText <$> daemonOperation session (pure ()) (Client.collectGarbage request)
      (,) outcome . reverse <$> readIORef said
    -- A request over a session of its own, answered in the words the
    -- command reports it in.
    requesting served request =
      let config = servedConfig served
       in withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session ->
            first opFailureText <$> daemonOperation session (pure ()) (Client.collectGarbage request)

-- | How long a test waits for a state it is waiting for before it gives
-- up: well past what any wait takes, so only a daemon that never gets there
-- reaches it.
stateWaitMicros :: Int
stateWaitMicros = 60 * 1000 * 1000

-- | How long a test lets something that must not happen have to, a window
-- only a slow machine could pass wrongly, never fail.
quietWindowMicros :: Int
quietWindowMicros = 50 * 1000

-- | How long a test waits between two looks at a state it is waiting for.
statePollMicros :: Int
statePollMicros = 1000

-- | How long a daemon the tests serve waits for the other processes that
-- have its store open before it asks again, which is short so a test that
-- has it wait does not wait long.
testPollMicros :: Int
testPollMicros = 20 * 1000

-- | How long a test lets a collection that waits for another process ask
-- several times.
busyWaitMicros :: Int
busyWaitMicros = 5 * testPollMicros

-- | Wait until a thread is blocked on a transaction, as one waiting at the
-- gate is.
awaitBlocked :: Async a -> IO ()
awaitBlocked waiter =
  threadStatus (asyncThreadId waiter) >>= \case
    ThreadBlocked BlockedOnSTM -> pure ()
    _ -> threadDelay statePollMicros *> awaitBlocked waiter

-- | The gate the daemon's operations and collections hold, and the daemon
-- as it holds them to it: a collection waits for what is in flight, and
-- what an operation or an upload added is kept through it.
gatingTests :: IO [Bool]
gatingTests =
  sequence
    [ runTestM "a collection waits for the operations in flight and runs once the last has ended" $ do
        gate <- newGate
        releaseFirst <- acquireShared gate
        releaseSecond <- acquireShared gate
        waiting <- newEmptyMVar
        ran <- newEmptyMVar
        collection <- async (withExclusive gate (putMVar waiting ()) (putMVar ran ()))
        noticed <- timeout stateWaitMicros (takeMVar waiting)
        beforeEither <- tryTakeMVar ran
        releaseFirst
        afterFirst <- timeout quietWindowMicros (takeMVar ran)
        releaseSecond
        finished <- timeout stateWaitMicros (wait collection)
        afterBoth <- tryTakeMVar ran
        pure $
          assertEqual "told it waits" (Just ()) noticed
            `andThen` assertEqual "before either ended, and after the first" (Nothing, Nothing) (beforeEither, afterFirst)
            `andThen` assertEqual "after both" (Just (), Just ()) (finished, afterBoth),
      runTestM "an operation that arrives while a collection waits is admitted, and one that arrives while it runs waits for it" $ do
        gate <- newGate
        release <- acquireShared gate
        waiting <- newEmptyMVar
        running <- newEmptyMVar
        proceed <- newEmptyMVar
        collection <- async (withExclusive gate (putMVar waiting ()) (putMVar running () *> takeMVar proceed))
        noticed <- timeout stateWaitMicros (takeMVar waiting)
        admitted <- timeout stateWaitMicros (acquireShared gate)
        sequence_ admitted
        release
        started <- timeout stateWaitMicros (takeMVar running)
        arrived <- newEmptyMVar
        entering <- async (withShared gate (putMVar arrived ()))
        early <- timeout quietWindowMicros (takeMVar arrived)
        putMVar proceed ()
        _ <- timeout stateWaitMicros (wait collection)
        late <- timeout stateWaitMicros (takeMVar arrived)
        _ <- wait entering
        pure $
          assertEqual "told it waits, then admitted, then running" (Just (), True, Just ()) (noticed, isJust admitted, started)
            `andThen` assertEqual "the operation that arrived while it ran: not before it ended, after" (Nothing, Just ()) (early, late),
      runTestM "the release of a hold is safe to run twice, and ending one hold does not end another" $ do
        gate <- newGate
        releaseOne <- acquireShared gate
        releaseOther <- acquireShared gate
        releaseOne
        releaseOne
        waiting <- newEmptyMVar
        collection <- async (withExclusive gate (putMVar waiting ()) (pure ()))
        noticed <- timeout stateWaitMicros (takeMVar waiting)
        releaseOther
        finished <- timeout stateWaitMicros (wait collection)
        pure (assertEqual "waited for the other hold, then ran" (Just (), Just ()) (noticed, finished)),
      runTestM "a collection that fails, and an operation that is stopped while it waits, leave the gate free" $ do
        gate <- newGate
        failed <- try (withExclusive gate (pure ()) (throwIO (ErrorCall "the collection failed") :: IO ()))
        running <- newEmptyMVar
        proceed <- newEmptyMVar
        collection <- async (withExclusive gate (pure ()) (putMVar running () *> takeMVar proceed))
        _ <- timeout stateWaitMicros (takeMVar running)
        waiter <- async (withShared gate (pure ()))
        blocked <- timeout stateWaitMicros (awaitBlocked waiter)
        cancel waiter
        putMVar proceed ()
        _ <- timeout stateWaitMicros (wait collection)
        noticed <- newEmptyMVar
        free <- timeout stateWaitMicros (withExclusive gate (putMVar noticed ()) (pure ()))
        told <- tryTakeMVar noticed
        pure $
          assertEqual "the failure" (Left (ErrorCall "the collection failed")) failed
            `andThen` assertEqual "the waiter was blocked on the gate when it was stopped" (Just ()) blocked
            `andThen` assertEqual "a collection after both runs at once" (Just (), Nothing) (free, told),
      -- An upload is one request whose chunks arrive over time, and it holds
      -- the gate from its beginning to its end.  Its path is a temporary
      -- root of its connection from its beginning, which the roots the
      -- daemon lists show.
      runTestM "a collection through the daemon waits for an upload in progress, which lands whole, its path kept by the connection that added it" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              uploaded = lettered 'k' "uploaded"
              dead = lettered 'l' "swept-after"
              contents = "uploaded whole"
              nar = NAR.serialise (NAR.NarRegular False contents)
              (firstHalf, secondHalf) = BS.splitAt (BS.length nar `div` 2) nar
          plantPath store dead []
          case Proto.narHashFromDigest (sha256Digest nar) of
            Nothing -> pure (Fail "a SHA-256 digest made no NAR hash")
            Just narHash -> do
              let info = Proto.ValidPathInfo uploaded ((sampleInfo narHash Set.empty) {Proto.upiNarSize = fromIntegral (BS.length nar)})
              resume <- newEmptyMVar
              chunks <- newIORef (0 :: Int)
              noticed <- newEmptyMVar
              let source =
                    atomicModifyIORef' chunks (\taken -> (taken + 1, taken)) >>= \case
                      0 -> pure firstHalf
                      1 -> takeMVar resume $> secondHalf
                      _ -> pure BS.empty
                  says = plainLogger (\_ line -> when ("waiting for the store's other operations" `BS.isPrefixOf` line) (void (tryPutMVar noticed ()))) (\_ -> pure ())
              withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
                upload <- async (daemonOperation session (pure ()) (Client.addToStoreNar info Ops.NoRepair Ops.NoCheckSigs source))
                begun <- timeout stateWaitMicros (awaitRoot served uploaded)
                collection <- async (withDaemonCollector config {dscLogger = says} (servedConnector served) colCollectDead)
                waited <- timeout stateWaitMicros (takeMVar noticed)
                putMVar resume ()
                uploadOutcome <- wait upload
                collected <- wait collection
                valid <- isValid store uploaded
                onDisk <- try (BS.readFile (storePathToFilePath (stDir store) uploaded))
                pure $
                  assertEqual "the daemon had begun the upload, and told the collection's client it waited" (Just (), Just ()) (begun, waited)
                    `andThen` assertEqual "the upload" (Right ()) (first opFailureText uploadOutcome)
                    `andThen` assertEqual "the collection deleted what was dead and kept the path just added" (Right (Proto.GCResult (Set.singleton (wireName dead)) (fromIntegral (T.length (spName dead))))) collected
                    `andThen` assertEqual "the path just added, in the database and on disk" (True, Right contents) (valid, first (\(err :: IOException) -> displayException err) onDisk),
      -- A connection that ends mid-upload releases its hold, so a collection
      -- that is waiting for the upload goes ahead.
      runTestM "a collection through the daemon that waits for an upload goes ahead when the upload's connection ends mid-upload, and the path the upload began is not valid" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              broken = lettered 'k' "broken"
              dead = lettered 'l' "swept-after"
              nar = NAR.serialise (NAR.NarRegular False "broken off")
          plantPath store dead []
          case Proto.narHashFromDigest (sha256Digest nar) of
            Nothing -> pure (Fail "a SHA-256 digest made no NAR hash")
            Just narHash -> do
              let info = Proto.ValidPathInfo broken ((sampleInfo narHash Set.empty) {Proto.upiNarSize = fromIntegral (BS.length nar)})
              chunks <- newIORef (0 :: Int)
              noticed <- newEmptyMVar
              let source =
                    atomicModifyIORef' chunks (\taken -> (taken + 1, taken)) >>= \case
                      0 -> pure (BS.take 5 nar)
                      _ -> threadDelay stateWaitMicros $> BS.empty
                  says = plainLogger (\_ line -> when ("waiting for the store's other operations" `BS.isPrefixOf` line) (void (tryPutMVar noticed ()))) (\_ -> pure ())
              (collection, begun, waited) <- withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
                upload <- async (daemonOperation session (pure ()) (Client.addToStoreNar info Ops.NoRepair Ops.NoCheckSigs source))
                begun <- timeout stateWaitMicros (awaitRoot served broken)
                collection <- async (withDaemonCollector config {dscLogger = says} (servedConnector served) colCollectDead)
                waited <- timeout stateWaitMicros (takeMVar noticed)
                cancel upload
                pure (collection, begun, waited)
              collected <- timeout stateWaitMicros (wait collection)
              valid <- isValid store broken
              pure $
                assertEqual "the upload had begun and the collection waited" (Just (), Just ()) (begun, waited)
                  `andThen` assertEqual "the collection ran once the connection had ended, deleting what was dead" (Just (Right (Proto.GCResult (Set.singleton (wireName dead)) (fromIntegral (T.length (spName dead)))))) collected
                  `andThen` assertEqual "the path the upload began: not valid" False valid,
      -- The thread serving a connection can be stopped between the chunks
      -- of an upload, as a client that hangs up stops it, which no failure
      -- of the input reports, so only what the connection releases as it
      -- ends frees the gate for the collection waiting on the upload.
      runTestM "a collection through the daemon that waits for an upload goes ahead when the thread serving the upload's connection is stopped between two chunks" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              stopped = lettered 'k' "stopped"
              dead = lettered 'l' "swept-after"
              nar = NAR.serialise (NAR.NarRegular False "stopped between chunks")
          plantPath store dead []
          case Proto.narHashFromDigest (sha256Digest nar) of
            Nothing -> pure (Fail "a SHA-256 digest made no NAR hash")
            Just narHash -> do
              let info = Proto.ValidPathInfo stopped ((sampleInfo narHash Set.empty) {Proto.upiNarSize = fromIntegral (BS.length nar)})
              chunks <- newIORef (0 :: Int)
              noticed <- newEmptyMVar
              seen <- newIORef Nothing
              let source =
                    atomicModifyIORef' chunks (\taken -> (taken + 1, taken)) >>= \case
                      0 -> pure (BS.take 5 nar)
                      _ -> threadDelay stateWaitMicros $> BS.empty
                  says = plainLogger (\_ line -> when ("waiting for the store's other operations" `BS.isPrefixOf` line) (void (tryPutMVar noticed ()))) (\_ -> pure ())
              -- Closing the session waits for the server thread that was
              -- stopped, which rethrows how it was stopped.
              _ <-
                try
                  ( withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) $ \session -> do
                      -- The session connects on its first operation, in the
                      -- thread that runs it, and the connector registers the
                      -- connection's server before it returns.  The upload's
                      -- thread and awaitRoot would connect in either order,
                      -- so the session connects first, here, with a query,
                      -- which leaves its server the latest; the upload then
                      -- goes over the same connection.
                      queried <- first opFailureText <$> daemonOperation session (pure ()) (Client.isValidPath stopped)
                      uploadServer <- listToMaybe <$> readIORef (servedServers served)
                      upload <- async (daemonOperation session (pure ()) (Client.addToStoreNar info Ops.NoRepair Ops.NoCheckSigs source))
                      begun <- timeout stateWaitMicros (awaitRoot served stopped)
                      collection <- async (withDaemonCollector config {dscLogger = says} (servedConnector served) colCollectDead)
                      waited <- timeout stateWaitMicros (takeMVar noticed)
                      serving <- maybe (pure False) (fmap isNothing . poll) uploadServer
                      traverse_ cancel uploadServer
                      collected <- timeout stateWaitMicros (wait collection)
                      cancel upload
                      writeIORef seen (Just (queried, serving, begun, waited, collected))
                  ) ::
                  IO (Either SomeException ())
              valid <- isValid store stopped
              readIORef seen >>= \case
                Nothing -> pure (Fail "the test's session did not run")
                Just (queried, serving, begun, waited, collected) ->
                  pure $
                    assertEqual "the session's first query, the upload's connection still served when its thread was stopped, the upload begun and the collection waiting" (Right False, True, Just (), Just ()) (queried, serving, begun, waited)
                      `andThen` assertEqual "the collection ran once the connection's thread was stopped, deleting what was dead" (Just (Right (Proto.GCResult (Set.singleton (wireName dead)) (fromIntegral (T.length (spName dead)))))) collected
                      `andThen` assertEqual "the path the upload began: not valid" False valid,
      -- A client that has gone does not leave a collection waiting for
      -- other processes, which would run for nobody once they had closed
      -- the store.
      runTestM "a collection through the daemon that waits for another process ends when its client has gone, and does not run once the process has closed the store" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              dead = lettered 'l' "swept-for-nobody"
          plantPath store dead []
          noticed <- newEmptyMVar
          let says = plainLogger (\_ line -> when ("waiting for other processes" `BS.isPrefixOf` line) (void (tryPutMVar noticed ()))) (\_ -> pure ())
          (waited, ended) <- bracket (openStore quietLogger (stDir store)) closeStore $ \_ -> do
            collection <- async (withDaemonCollector config {dscLogger = says} (servedConnector served) colCollectDead)
            waited <- timeout stateWaitMicros (takeMVar noticed)
            ended <- timeout stateWaitMicros (cancel collection)
            pure (waited, ended)
          threadDelay busyWaitMicros
          (valid, onDisk) <- (,) <$> isValid store dead <*> Dir.doesPathExist (storePathToFilePath (stDir store) dead)
          pure $
            assertEqual "told it waits for other processes, and the client's end was done with" (Just (), Just ()) (waited, ended)
              `andThen` assertEqual "the dead path, valid and on disk: nothing ran for the client that had gone" (True, True) (valid, onDisk),
      -- The collection tries the collector lock without waiting, and does
      -- not hold the gate while another process has the store open.
      runTestM "a collection through the daemon that finds another process with the store open lets the gate go, says so once, serves requests meanwhile, and runs once the process has closed the store" $
        withServedDaemon $ \served -> do
          let store = servedStore served
              config = servedConfig served
              dead = lettered 'l' "swept-after-others"
              rooted = lettered 'm' "rooted-meanwhile"
          plantPath store dead []
          told <- newIORef (0 :: Int)
          noticed <- newEmptyMVar
          let says = plainLogger (\_ line -> when ("waiting for other processes" `BS.isPrefixOf` line) (modifyIORef' told (+ 1) *> void (tryPutMVar noticed ()))) (\_ -> pure ())
          (collection, waited, meanwhile) <- bracket (openStore quietLogger (stDir store)) closeStore $ \_ -> do
            collection <- async (withDaemonCollector config {dscLogger = says} (servedConnector served) colCollectDead)
            waited <- timeout stateWaitMicros (takeMVar noticed)
            meanwhile <- timeout stateWaitMicros (wait =<< request served (Client.addTempRoot rooted))
            threadDelay busyWaitMicros
            pure (collection, waited, meanwhile)
          collected <- timeout stateWaitMicros (wait collection) `finally` cancel collection
          count <- readIORef told
          pure $
            assertEqual "told it waits for other processes" (Just ()) waited
              `andThen` assertEqual "a write was served while it waited" (Just (Right ())) meanwhile
              `andThen` assertEqual "told once, however often it asked" 1 count
              `andThen` assertEqual "it ran once the other process had closed the store" (Just (Right (Proto.GCResult (Set.singleton (wireName dead)) (fromIntegral (T.length (spName dead)))))) collected,
      -- Every request that writes waits while a collection runs, and so
      -- does one that holds a store file open to read it, and no request
      -- that only queries does.  The store behind the gate answers none, so
      -- what is observed is whether the request got past the gate.
      runTestM "a request that writes or reads a store file waits for a collection that is running and one that only queries does not" $ do
        gate <- newGate
        hold <- newUploadHold
        let config = serverConfigAt daemonVersion
            work = Ops.Work (\_ -> pure ()) (Ops.ConnectionSettings (Conn.scVerbosity config) (Conn.scConfig config) Nothing) Proto.Trusted (Ops.builderAccountFor currentHost)
            store = gatedStore gate hold unavailableStore
            readers :: [(Text, IO ())]
            readers =
              [ ("IsValidPath", void (Ops.dsIsValidPath store work fooPath)),
                ("QueryValidPaths without substituting", void (Ops.dsQueryValidPaths store work Ops.NoSubstitute (Set.singleton fooPath))),
                ("QuerySubstitutablePaths", void (Ops.dsQuerySubstitutablePaths store work (Set.singleton fooPath))),
                ("QueryReferrers", void (Ops.dsQueryReferrers store work fooPath)),
                ("QueryValidDerivers", void (Ops.dsQueryValidDerivers store work fooPath)),
                ("QueryAllValidPaths", void (Ops.dsQueryAllValidPaths store work)),
                ("QueryPathInfo", void (Ops.dsQueryPathInfo store work fooPath)),
                ("FindRoots", void (Ops.dsFindRoots store work Ops.ShowRoots))
              ]
            writers :: [(Text, IO ())]
            writers =
              [ ("QueryValidPaths substituting", void (Ops.dsQueryValidPaths store work Ops.Substitute (Set.singleton fooPath))),
                ("QueryDerivationOutputMap, which holds the derivation's file open", void (Ops.dsQueryDerivationOutputMap store work fooPath)),
                ("NarFromPath, which holds the path's files open", void (Ops.dsNarFromPath store fooPath (\_ -> pure ()))),
                ("QueryMissing, which reads derivations' files", void (Ops.dsQueryMissing store work [])),
                ("BuildPaths", void (Ops.dsBuildPaths store work [] Proto.BuildNormal)),
                ("BuildPathsWithResults", void (Ops.dsBuildPathsWithResults store work [] Proto.BuildNormal)),
                ("EnsurePath", void (Ops.dsEnsurePath store work fooPath)),
                ("AddTempRoot", void (Ops.dsAddTempRoot store work fooPath)),
                ("AddIndirectRoot", void (Ops.dsAddIndirectRoot store work "/home/user/result")),
                ("OptimiseStore", void (Ops.dsOptimiseStore store work)),
                ("VerifyStore", void (Ops.dsVerifyStore store work Ops.SkipContents Ops.NoRepair)),
                ("AddSignatures", void (Ops.dsAddSignatures store work fooPath Set.empty))
              ]
        running <- newEmptyMVar
        proceed <- newEmptyMVar
        collection <- async (withExclusive gate (pure ()) (putMVar running () *> takeMVar proceed))
        started <- timeout stateWaitMicros (takeMVar running)
        served <- traverse (\(label, action) -> (,) label <$> timeout stateWaitMicros action) readers
        pending <- traverse (\(label, action) -> (,) label <$> async action) writers
        blocked <- traverse (\(label, action) -> (,) label <$> timeout stateWaitMicros (awaitBlocked action)) pending
        waiting <- traverse (\(label, action) -> (,) label . isJust <$> poll action) pending
        putMVar proceed ()
        _ <- timeout stateWaitMicros (wait collection)
        released <- traverse (\(label, action) -> (,) label <$> timeout stateWaitMicros (wait action)) pending
        pure $
          assertEqual "the collection held the gate" (Just ()) started
            `andThen` assertEqual "requests that only query, served while it held it" [(label, Just ()) | (label, _) <- readers] served
            `andThen` assertEqual "requests that write or read a file, blocked on it" [(label, Just ()) | (label, _) <- writers] blocked
            `andThen` assertEqual "requests that write or read a file, not served while it held it" [(label, False) | (label, _) <- writers] waiting
            `andThen` assertEqual "requests that write or read a file, served once it had ended" [(label, Just ()) | (label, _) <- writers] released,
      -- A build's derivation and the outputs it was asked for are temporary
      -- roots of the connection that asked, as upstream's worker roots what it
      -- builds, so a collection while the connection stands keeps them.
      runTestM "a build's output and its derivation are kept by the connection through a collection, and deleted by the next once it has ended" $ testWithShell $ \shell ->
        withServedDaemonConfigured unsandboxed $ \served -> case builtRecipe shell of
          Left failure -> pure (Fail failure)
          Right (built@(drvPath, _, _), builtOutput) -> do
            let store = servedStore served
            (realised, whileHeld, validWhileHeld) <- withDaemonStore (servedConfig served) (servedConnector served) $ \ops -> do
              _ <- soAddEvalObjects ops noObjects {eoDerivations = derivationMap [built]}
              realised <- soBuild ops [(drvPath, Set.singleton "out")]
              whileHeld <- collecting served colCollectDead
              validWhileHeld <- isValid store builtOutput
              pure (realised, whileHeld, validWhileHeld)
            afterwards <- collecting served colCollectDead
            validAfter <- isValid store builtOutput
            pure $
              assertEqual "built" (Right ()) realised
                `andThen` assertEqual "neither collected while the connection stood" (Right (False, False)) (named drvPath builtOutput . Proto.gcResultPaths <$> whileHeld)
                `andThen` assertEqual "the output while it stood" True validWhileHeld
                `andThen` assertEqual "both collected once it had ended" (Right (True, True)) (named drvPath builtOutput . Proto.gcResultPaths <$> afterwards)
                `andThen` assertEqual "the output afterwards" False validAfter,
      -- The serving thread is one of its own here, parked, so the error a
      -- lost lease throws to it is what it receives and nothing else
      -- stands for it: the client's connection ending is not the stop.
      runTestM "a collection that leaves the daemon without its lease throws the error to the thread that serves, and the client's collection does not succeed" $
        if onWindows
          then Pass <$ putStrLn "  SKIP  a lock file in use cannot be replaced"
          else do
            received <- newEmptyMVar
            let parked = threadDelay stateWaitMicros `catch` \lost -> putMVar received (lost :: LeaseLost)
            bracket (forkIO parked) killThread $ \serving ->
              withServedDaemonBy (pure serving) Proto.Trusted (Ops.builderAccountFor currentHost) defaultNixConfig $ \served -> do
                let lock = gcLockFilePath (stDir (servedStore served))
                Dir.removeFile lock
                Dir.createFileLink (lock <> ".gone" </> "target") lock
                outcome <- try (collecting served colCollectDead)
                thrown <- timeout stateWaitMicros (takeMVar received)
                pure $
                  assertEqual "the serving thread was thrown the lost lease" True (isJust thrown)
                    `andThen` assertEqual "the client was not given a collection" True (either (\(_ :: SomeException) -> True) (either (const True) (const False)) outcome)
    ]
  where
    wireName = TE.encodeUtf8 . storePathToText defaultStoreDir
    collecting served = withDaemonCollector (servedConfig served) (servedConnector served)
    -- A request over a session of its own, running in a thread of its own.
    request served op =
      let config = servedConfig served
       in async (withDaemonSession (servedConnector served) (dscAddress config) (dscSettings config) (\_ -> pure ()) (\session -> first opFailureText <$> daemonOperation session (pure ()) op))
    -- Whether a collection named the derivation and the output of the
    -- build, each as the wire names it, and not what else it deleted: a lock
    -- file, with each.
    named drv output names = (Set.member (wireName drv) names, Set.member (wireName output) names)
    -- Wait until the daemon lists a path among its roots, as an upload's
    -- path is from its beginning.
    awaitRoot served path = withDaemonCollector (servedConfig served) (servedConnector served) $ \collector ->
      let look =
            colFindRoots collector >>= \case
              Right roots | Map.member path roots -> pure ()
              _ -> threadDelay statePollMicros *> look
       in look

-- | Put a path in a store: a tree holding as many bytes as its name has
-- characters, and the registration of the path with the references given.
plantPath :: Store -> StorePath -> [StorePath] -> IO ()
plantPath store path references = do
  let tree = storePathToFilePath (stDir store) path
  Dir.createDirectoryIfMissing True tree
  BS.writeFile (tree </> "data") (TE.encodeUtf8 (spName path))
  registerPath (stDB store) (PathRegistration path "sha256:x" 1 Nothing references NotUltimate Set.empty Nothing RegisteredNow)

-- | Root a path in a store, as a file named for it in the directory of
-- the store's roots.
rootPath :: Store -> StorePath -> IO ()
rootPath store path = do
  Dir.createDirectoryIfMissing True (gcRootsDir (stDir store))
  BS.writeFile (gcRootsDir (stDir store) </> T.unpack (storePathBasename path)) ""

-- | A daemon serving a store of its own in a scratch directory, over
-- memory.
data Served = Served
  { servedRoot :: !FilePath,
    servedStore :: !Store,
    servedConnector :: !Connector,
    -- | The threads serving the connections made so far, the latest first.
    servedServers :: !(IORef [Async Conn.ConnectionEnd])
  }

-- | The directory the served store's files are in, which a command's
-- store configuration reads them from and an evaluation over it gives its
-- session as its store directory.  Paths cross the wire under the
-- canonical store directory whatever it is.
servedFileDir :: Served -> StoreDir
servedFileDir = stDir . servedStore

-- | The configuration of a command's store over the served daemon.
servedConfig :: Served -> DaemonStoreConfig
servedConfig = storeConfig . servedFileDir

-- | Run a test against a daemon serving a store of its own in a scratch
-- directory, over memory, which serves the version the daemon command
-- serves and names paths under the canonical store directory.
withServedDaemon :: (Served -> IO TestResult) -> IO TestResult
withServedDaemon = withServedDaemonConfigured defaultNixConfig

-- | 'withServedDaemon', the daemon's own settings given.
withServedDaemonConfigured :: NixConfig -> (Served -> IO TestResult) -> IO TestResult
withServedDaemonConfigured = withServedDaemonFor Proto.Trusted (Ops.builderAccountFor currentHost)

-- | 'withServedDaemonConfigured' for a client the daemon trusts or not,
-- served by a daemon whose builds run as the account given.
withServedDaemonFor :: Proto.Trust -> Ops.BuilderAccount -> NixConfig -> (Served -> IO TestResult) -> IO TestResult
withServedDaemonFor = withServedDaemonBy myThreadId

-- | 'withServedDaemonFor' served from the thread the action makes, which
-- is told, as an error thrown to it, if the daemon's lease is lost.
withServedDaemonBy :: IO ThreadId -> Proto.Trust -> Ops.BuilderAccount -> NixConfig -> (Served -> IO TestResult) -> IO TestResult
withServedDaemonBy servingThread trust account daemonConfig body = withScratch "nn-daemon-store" $ \root -> do
  Dir.createDirectoryIfMissing True (root </> "store")
  bracket (openDaemonStore quietLogger (StoreDir (root </> "store")) >>= either (ioError . userError . T.unpack) pure) closeStore $ \store -> do
    serving <- servingThread
    served <- pollingEvery (PollInterval testPollMicros) <$> newServedStore serving servedDefaults store
    dials <- newDials
    servers <- newIORef []
    let register running = modifyIORef' servers (running :)
    body (Served root store (memoryConnectorWith dials register (serveLocal served (serverConfigAt daemonVersion) {Conn.scConfig = daemonConfig, Conn.scBuilderAccount = account} trust)) servers)

-- | Machine defaults a served store's builds fall back on, the same on
-- every machine: one core, no extra platforms, no sandbox helper or
-- bundled shell, not root, so no build users, and no certificate bundle.
servedDefaults :: MachineDefaults
servedDefaults =
  MachineDefaults
    { mdCores = 1,
      mdExtraPlatforms = Set.empty,
      mdSandboxHelper = Nothing,
      mdSandboxShell = Set.empty,
      mdPasta = Nothing,
      mdPrivilege = RunsUnprivileged,
      mdUserPool = Just (InSystemState "/nix/var/nix/userpool"),
      mdCaFile = Nothing
    }
