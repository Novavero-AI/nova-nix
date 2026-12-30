{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- | The build sandbox's IO: whether this system can sandbox a build, the
-- run of the @nova-nix-sandbox@ helper that carries a build's plan out,
-- the chroot a sandboxed build runs in on Linux, the paths a macOS
-- build's profile names, and the one warning a process prints when its
-- builds fall back to running unsandboxed.  What is decided is
-- "Nix.Builder.Sandbox"; this module only carries it out.
--
-- == The helper
--
-- The helper's command line, plan and status record are its core's, the
-- same whichever backend it links, so probing it and running it are
-- written once here.  What a backend needs around the run is not: on
-- Linux, a socket for the helper's standard input, on which it hands over
-- the builder for nova-nix to end ('startHelper'), and a chroot made from
-- its skeleton before the run, sealed after it, and removed; on macOS, the
-- paths its profile names, each looked at ('profileFilters'), and the
-- store and build directories resolved ('resolvedPath').
--
-- == Where it runs
--
-- The helper is built for Linux, macOS and Windows, and nova-nix probes
-- and runs it where 'hostSandboxBackend' names a backend, on each of the
-- three.  The chroot code is POSIX, so it runs in the test suite on macOS
-- as well; Windows has no chroot, and there making or sealing one, or
-- looking at a profile's paths, refuses.
--
-- == Process state
--
-- Upstream probes whether the namespaces can be made once per process
-- and keeps the answer, whether it passed or failed.  The helpers whose
-- probe passed are kept here in one process-wide cell ('probeCache'),
-- with whether the fallback warning was printed: both describe this
-- process and this system, not a build, and asking again for every
-- derivation of a closure would run the probe and print the warning once
-- per derivation.  A probe that failed is not kept, though upstream keeps
-- its failure: a helper being replaced, or a limit the system hit for a
-- moment, would otherwise fail every later build of a daemon that runs
-- for weeks, so the next build that asks probes again.
module Nix.Builder.Sandbox.Spawn
  ( -- * Availability
    sandboxAvailability,
    warnFallback,
    processIsRoot,

    -- * Running the helper
    HelperRun (..),
    runHelper,
    runHelperWith,
    helperEndSeconds,

    -- * The chroot
    chrootDirFor,
    withChroot,
    mountPointsWithin,
    sealChroot,

    -- * The macOS profile's paths
    profileFilters,
    resolvedPath,

    -- * Paths as bytes
    filePathBytes,
    bytesFilePath,
  )
where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (IOException, bracket, try)
import qualified Control.Exception as E
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (for_)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Nix.Builder.Log (BuilderEnd (..), ClocksStart (..), openLogPipe, streamBuildLog)
import Nix.Builder.Timeout (BuildTimeouts, TimedOut)
import Nix.ErrorText (ioFailureMessage)
import Nix.Logger (Logger, logWarning)
import qualified Nix.Process as Process
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose, hFlush)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Process as Proc
#if defined(mingw32_HOST_OS)
import Control.Monad (unless)
import Data.Maybe (fromMaybe)
import Nix.Builder.Sandbox (DarwinPath, ProfileFilter, SandboxBackend, SandboxSetup (..), SkeletonEntry (..), Unavailability (..), fallbackWarning, hostSandboxBackend, parseStatus, probeStageName, unavailabilityCause)
import System.Directory (canonicalizePath)
import System.FilePath (takeDirectory)
import System.Process.Internals (ProcessHandle__ (..), withProcessHandle)
import System.Win32.Event (wAIT_OBJECT_0, waitForSingleObject)
#else
import Data.Maybe (catMaybes, fromMaybe)
import GHC.IO.Exception (IOException (ioe_errno))
import Nix.Builder.Sandbox (DarwinPath, PathFound (..), ProfileFilter, SandboxBackend, SandboxSetup (..), SkeletonEntry (..), Unavailability (..), darwinPathTarget, fallbackWarning, hostSandboxBackend, parseStatus, probeStageName, profileFilter)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Directory (canonicalizePath, createDirectoryIfMissing, listDirectory)
import System.FilePath (splitDirectories, (</>))
import System.Posix.Directory (createDirectory)
import System.Posix.Files (createSymbolicLink, fileOwner, getSymbolicLinkStatus, isDirectory, setFileMode, setOwnerAndGroup)
import Nix.Builder.BuildDir (clearLeftover)
import Nix.Store.Metadata (OutputOwner (OwnedByInvoker), writableByOthers)
import Nix.Store.Tree (removeTree)
import System.Posix.Types (FileMode)
import System.Posix.User (getEffectiveUserID, getRealUserID)
#endif
#if defined(linux_HOST_OS)
import Control.Concurrent (forkIO, threadWaitRead)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Monad (unless)
import Foreign.C.Error (Errno (..), eOK, eSRCH, errnoToIOError, throwErrnoIfMinus1RetryMayBlock, throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek, peekElemOff)
import GHC.IO.Device (IODeviceType (Stream))
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (mkHandleFromFD)
import System.IO (IOMode (WriteMode))
import System.Posix.IO (closeFd, fdToHandle)
import System.Posix.Types (Fd (..))
#endif

-- ---------------------------------------------------------------------------
-- Availability
-- ---------------------------------------------------------------------------

-- | The helpers whose probe passed, and whether the fallback warning has
-- been given.
data ProbeState = ProbeState
  { psPassed :: !(Set FilePath),
    psWarned :: !Bool
  }

-- | The process's passed probes and warning.  A NOINLINE top-level cell
-- made once, by 'unsafePerformIO': it holds only what this process
-- learned about the system it runs on, and every reader takes it through
-- 'modifyMVar', so the answer is the same however many threads build.
probeCache :: MVar ProbeState
probeCache = unsafePerformIO (newMVar (ProbeState Set.empty False))
{-# NOINLINE probeCache #-}

-- | Whether a sandboxed build can run here, with which backend, and which
-- helper runs it: on a platform with a backend ('hostSandboxBackend'),
-- with the helper found, its probe passing.  The probe runs for each
-- helper the first time a sandboxed build asks, and again for each build
-- that asks while it fails; a pass is kept for the life of the process.
sandboxAvailability :: Maybe FilePath -> IO (Either Unavailability (SandboxBackend, FilePath))
sandboxAvailability helper = case (hostSandboxBackend, helper) of
  (Nothing, _) -> pure (Left PlatformUnsupported)
  (Just _, Nothing) -> pure (Left HelperNotFound)
  (Just backend, Just path) -> fmap (backend,) <$> probeOnce path
  where
    probeOnce path = modifyMVar probeCache (checked path)
    checked path state
      | Set.member path (psPassed state) = pure (state, Right path)
      | otherwise = do
          answer <- probe path
          pure (either (const state) (\passed -> state {psPassed = Set.insert passed (psPassed state)}) answer, answer)

-- | Run the helper's probe, started as a run of it is ("Nix.Process"), and
-- with no console and in the helper's own folder, as a run of it has
-- ('runHelperWith', 'helperDirectory').
probe :: FilePath -> IO (Either Unavailability FilePath)
probe helper = do
  ran <- try (Process.readCreateProcessWithExitCode ((Proc.proc helper [helperProbeVerb]) {Proc.cwd = helperFolder helper, Proc.env = Just [], Proc.detach_console = True}) "")
  pure $ case ran of
    Left (failure :: IOException) -> Left (HelperUnrunnable (T.pack (show failure)))
    Right (ExitSuccess, "", _) -> Right helper
    Right (_, out, _) -> case parseStatus probeStageName (BS8.pack out) of
      Right (Just record) -> Left (ProbeFailed record)
      Right Nothing -> Left (ProbeUnreadable "the sandbox helper's probe failed and said nothing")
      Left reason -> Left (ProbeUnreadable reason)

-- | Give the logger the fallback warning ('fallbackWarning') for a
-- backend and the cause of the fallback, as a warning, the first time this
-- process falls back.
warnFallback :: Logger -> Maybe SandboxBackend -> Unavailability -> IO ()
warnFallback logger backend cause = do
  first <- modifyMVar probeCache $ \state -> pure (state {psWarned = True}, not (psWarned state))
  when first (logWarning logger (fallbackWarning backend cause))

-- | Upstream's @isRootUser@ (users.cc at 2.24.9): whether the process
-- runs as uid 0, which is where @require-drop-supplementary-groups@
-- defaults on.  Never on Windows, which has no uid.
processIsRoot :: IO Bool
#if defined(mingw32_HOST_OS)
processIsRoot = pure False
#else
processIsRoot = (== 0) <$> getRealUserID
#endif

-- ---------------------------------------------------------------------------
-- Running the helper
-- ---------------------------------------------------------------------------

-- | What a run of the helper came to: whether the plan reached it, how it
-- exited, what it wrote on its status output, the limit its builder ran
-- past, if one stopped it, and what the build log said of the builder's
-- sandbox, which is set up where a limit stopped the builder, since no
-- clock starts before.
data HelperRun = HelperRun
  { hrDelivered :: !(Either Text ()),
    hrExit :: !ExitCode,
    hrStatus :: !ByteString,
    hrTimedOut :: !(Maybe TimedOut),
    hrSetup :: !SandboxSetup
  }
  deriving (Eq, Show)

-- | Run the helper over a builder, given the logger, the limits the
-- builder runs under ("Nix.Builder.Timeout"), the helper, the plan, the
-- build directory, and the program and arguments it runs.  The helper
-- starts in the build directory, except on Windows, where it starts in its
-- own folder ('helperDirectory') and the plan alone says where the builder
-- starts.  It is spawned as a builder is ("Nix.Builder"), with its
-- protocol around it ("Nix.Builder.Sandbox"): an empty environment, so the
-- loader reads no variable a derivation set; the plan on its standard
-- input, which stays open after it as the lifeline the helper kills the
-- build on the end of; its standard output the status channel; and
-- standard error the log.  On Linux the builder writes its own output to
-- the log as well; on macOS it writes to a pipe of the helper's, which
-- the helper copies into the log, so the log ends when the helper does.
-- The status is read once the log ends and the helper is gone, since it
-- holds at most one short record, which the pipe buffers.  The builder's
-- clocks start once the helper says on the log that the sandbox is set up
-- ('StartWhenReady'), and what the helper writes there before is no line
-- of the build log ('hrSetup'), but for @pasta@'s own lines
-- ('Nix.Builder.Sandbox.pastaLine').  A builder that runs past a limit has its
-- helper ended as a run cut short does ('endHelper'), while the log is
-- still read, and the status is then read as after any run, so that what
-- the helper says of the build's processes, a Windows slot's that outlived
-- the build among it, is not lost.
--
-- The helper starts, for a run and for its probe, with no descriptor of
-- this process past its standard ones ("Nix.Process").  The builder it
-- runs closes them before its exec, as upstream's child does, but the
-- helper itself runs for the whole build, and a descriptor it held would
-- keep what it names open: a daemon client's socket, which its client
-- would then not see closed when the daemon closes its end, or another
-- build's log, which would not end when that build's builder does.  On
-- Windows the process library starts it as it is.
--
-- Whatever ends the run early, an interrupt included, the end of the log
-- this reads is closed first, so that a helper or builder writing to the
-- log fails rather than waits on a reader that has stopped; then the
-- helper is ended and waited for before this returns, with asynchronous
-- exceptions masked so a second one cannot cut the wait short
-- ('endHelper').  On POSIX it is terminated ('Proc.terminateProcess'), with
-- @SIGTERM@, which it answers by killing the builder.  On Windows
-- terminating it would end it without a sweep of the slot's processes, so
-- its lifeline, its standard input, is closed instead, which it answers by
-- ending the build, sweeping the slot's account of every process, and
-- exiting; it is given thirty seconds to do so and terminated past them.
--
-- On Windows the helper starts with no console: its standard streams are
-- pipes, and the console its builder is on is a pseudoconsole the helper
-- makes, so a console of its own would only start a console host as the
-- service beside it.
--
-- On Linux this returns only once the builder has ended, however the run
-- did: it is ended through a pidfd once the helper has gone, so a helper
-- killed by a signal no process can handle leaves none running, but where
-- there are no pidfds ('startHelper').  The builder is PID 1 of its
-- namespace, which the kernel empties before PID 1 ends, so no process of
-- the build is left.  On Windows the helper sweeps the slot's account of
-- every process before it exits, unless it is terminated.  On macOS the
-- helper ends the build's processes before it exits: it stops and kills
-- every process carrying the build's mark, which its profile alone allows,
-- including one that left the builder's group, and reports the build as it
-- ended only once a listing of the user's processes, taken after every one
-- of the build's it found had ended, finds none of the build's left.  Where
-- it cannot get there it fails the build, and a process of the build may
-- be left, as one may be where the helper is killed by a signal no process
-- can handle.
runHelper :: Logger -> BuildTimeouts -> FilePath -> ByteString -> FilePath -> [String] -> IO HelperRun
runHelper logger limits helper plan = runHelperWith logger limits helper (\_ -> pure (Right plan))

-- | 'runHelper' with the plan made once the helper has started, from its
-- process: a plan that names a handle the helper holds by duplication
-- ("Nix.Builder.BuildUser") can be written only then.  A plan that cannot
-- be made ends the helper as a run cut short does ('endHelper'), so on
-- Linux the lifeline stays open to the watch that reads it ('startHelper'),
-- and is the reason the plan never reached it ('hrDelivered').
runHelperWith :: Logger -> BuildTimeouts -> FilePath -> (Proc.ProcessHandle -> IO (Either Text ByteString)) -> FilePath -> [String] -> IO HelperRun
runHelperWith logger limits helper planFor workDir command =
  bracket openLogPipe closePipe $ \(fromBuilder, toLog) ->
    E.mask $ \restore -> do
      started <- startHelper (spawnWith toLog)
      let process = shProcess started
          release = for_ (shInput started) hCloseQuietly *> for_ (shStatus started) hCloseQuietly
          -- What cut the run short is what the caller is told, so a watch
          -- that failed as well is only waited for.
          stop = E.uninterruptibleMask_ (endHelper (shInput started) process *> void (shBuilderEnded started))
      outcome <-
        restore
          ( do
              delivered <- maybe (pure (Left "the sandbox helper has no standard input")) (deliver process) (shInput started)
              logged <- streamBuildLog limits StartWhenReady (endHelper (shInput started) process) (EndsWithLog ()) fromBuilder logger
              exitCode <- Proc.waitForProcess process
              shBuilderEnded started >>= either E.throwIO pure
              status <- maybe (pure BS.empty) BS.hGetContents (shStatus started)
              pure $ case logged of
                Left timedOut -> HelperRun delivered exitCode status (Just timedOut) SandboxReady
                Right ((), setup) -> HelperRun delivered exitCode status Nothing setup
          )
          `E.onException` (hCloseQuietly fromBuilder *> (stop `E.finally` release))
      release
      pure outcome
  where
    spawnWith toLog =
      (Proc.proc helper (helperRunVerb : command))
        { Proc.cwd = Just (helperDirectory helper workDir),
          Proc.env = Just [],
          Proc.std_out = Proc.CreatePipe,
          Proc.std_err = Proc.UseHandle toLog,
          Proc.detach_console = True
        }
    closePipe (fromBuilder, toLog) = hClose fromBuilder *> hClose toLog
    -- A helper that ends before it reads the plan closes its end under the
    -- write; what it reported, if anything, says why.  The handle
    -- stays open: it is the lifeline.
    deliver process planIn = do
      planned <- planFor process
      case planned of
        Left reason -> Left reason <$ endHelper (Just planIn) process
        Right plan -> do
          written <- try (BS.hPut planIn plan *> hFlush planIn)
          pure $ case written of
            Left (failure :: IOException) -> Left (ioFailureMessage failure)
            Right () -> Right ()

-- | The directory a helper starts in, given the helper and the build
-- directory.  On Windows it is the helper's own folder ('helperFolder').
-- The builder starts in the build directory the plan names.  Elsewhere it
-- is the build directory, which the builder inherits.
helperDirectory :: FilePath -> FilePath -> FilePath
helperDirectory helper workDir = fromMaybe workDir (helperFolder helper)

-- | The folder a helper starts in where that is not the build directory: on
-- Windows its own, which only administrators can change, and elsewhere none.
-- The helper holds the privileges that start a process as any account.  A
-- library that the system finds in none of the folders it looks in first is
-- looked for last in the current directory, since the helper's empty
-- environment leaves no @PATH@ to look in after it.  The build directory,
-- which the slot owns, as the current directory would therefore let the slot
-- plant a library the helper loads.
helperFolder :: FilePath -> Maybe FilePath
#if defined(mingw32_HOST_OS)
helperFolder = Just . takeDirectory
#else
helperFolder _ = Nothing
#endif

-- | Close a handle whose reader may be gone, which can fail on the flush;
-- the run is over either way.
hCloseQuietly :: Handle -> IO ()
hCloseQuietly handle = hClose handle `E.catch` \(_ :: IOException) -> pure ()

-- | How long, in seconds, a Windows helper that has lost its lifeline is
-- given to end the build, sweep the slot's processes and exit: more than the
-- two sweeps it makes of up to ten seconds each (@SWEEP_WAIT_SECONDS@ in
-- @sandbox\/windows.c@), so that a sweep that takes its time is not cut
-- short.  A POSIX helper is terminated, which ends it at once.
helperEndSeconds :: Word32
helperEndSeconds = 30

-- | End a helper that is still running, given its lifeline, and wait for
-- it, however many asynchronous exceptions come: on POSIX it is
-- terminated, which it answers by ending the build.  On Windows its
-- lifeline is closed, which it answers by ending the build, sweeping the
-- slot's processes and exiting, and it is terminated only if it has not
-- exited after @helperEndSeconds@, which ends the build's job with it but
-- sweeps nothing.
endHelper :: Maybe Handle -> Proc.ProcessHandle -> IO ()
#if defined(mingw32_HOST_OS)
endHelper lifeline process = E.uninterruptibleMask_ $ do
  for_ lifeline hCloseQuietly
  exited <- exitsWithin (helperEndSeconds * millisPerSecond) process
  unless exited (Proc.terminateProcess process)
  void (Proc.waitForProcess process)

-- | Milliseconds in a second, the unit a wait on a handle takes.
millisPerSecond :: Word32
millisPerSecond = 1000

-- | Whether a process exits within the milliseconds given, waiting on its
-- handle, which is signalled when it exits, so the wait ends as soon as it
-- does.  The handle is read out of the process handle's lock and waited
-- on outside it, so that no other use of the process handle waits as long.
-- A process whose handle is closed has been waited for, and has exited.
exitsWithin :: Word32 -> Proc.ProcessHandle -> IO Bool
exitsWithin millis process = do
  waitable <- withProcessHandle process $ \handle -> pure $ case handle of
    OpenHandle open -> Just open
    OpenExtHandle open _ -> Just open
    ClosedHandle _ -> Nothing
  maybe (pure True) (\open -> (== wAIT_OBJECT_0) <$> waitForSingleObject open millis) waitable
#else
endHelper _ process = E.uninterruptibleMask_ (Proc.terminateProcess process *> void (Proc.waitForProcess process))
#endif

-- | A helper that has started.
data StartedHelper = StartedHelper
  { -- | Its standard input, the lifeline.
    shInput :: !(Maybe Handle),
    -- | Its standard output, the status channel.
    shStatus :: !(Maybe Handle),
    shProcess :: !Proc.ProcessHandle,
    -- | Waits, once the helper has gone, until the builder has ended, and
    -- answers what kept nova-nix from ending it, if anything did.
    shBuilderEnded :: !(IO (Either E.SomeException ()))
  }

-- | Start the helper a process specification describes, given a pipe for
-- its standard output.
--
-- On Linux its standard input is one end of a Unix socket rather than a
-- pipe, on which the helper hands back a pidfd for the builder before it
-- lets the builder run.  A thread holds the pidfd until the helper has
-- gone, which closes the helper's end, and then ends the builder through
-- it: a builder can clear the parent-death signal it is started with, and
-- it holds the build log open, so one that outlived a helper that was
-- killed would hold the build too.  The pidfd names the builder and never
-- another process that was given its id since.  Where there are no pidfds,
-- on a kernel before Linux 5.3 or under a filter that refuses them, such a
-- builder is left.
--
-- Elsewhere the standard input is a pipe, and the helper alone ends the
-- builder.
startHelper :: Proc.CreateProcess -> IO StartedHelper
#if defined(linux_HOST_OS)
startHelper spec =
  E.bracketOnError makeLifeline closeLifeline $ \(lifeline, planIn, helperIn) -> do
    (_, stdoutEnd, _, process) <- Process.createProcess spec {Proc.std_in = Proc.UseHandle helperIn}
    ended <- newEmptyMVar
    -- A watch that fails while the helper runs has it end the build, so
    -- that the failure is not kept until the builder ends by itself.
    -- Every exception is caught, since the thread's has to reach the run
    -- that waits for it, which throws it again.
    _ <- forkIO (E.try (endWithHelper lifeline `E.onException` Proc.terminateProcess process) >>= putMVar ended)
    pure (StartedHelper (Just planIn) stdoutEnd process (readMVar ended))
  where
    closeLifeline (_, planIn, helperIn) = hClose planIn *> hClose helperIn

-- | Make a lifeline: nova-nix's end, which it reads the helper's message
-- from, the handle on that end it writes the plan to, and the helper's end.
makeLifeline :: IO (Fd, Handle, Handle)
makeLifeline = do
  (ours, theirs) <- allocaArray 2 $ \ends -> do
    throwErrnoIfMinus1_ "socketpair" (c_nn_lifeline_pair ends)
    (,) <$> (Fd <$> peek ends) <*> (Fd <$> peekElemOff ends 1)
  planIn <- planHandle ours `E.onException` (closeFd ours *> closeFd theirs)
  helperIn <- fdToHandle theirs `E.onException` (hClose planIn *> closeFd theirs)
  pure (ours, planIn, helperIn)
  where
    -- As the process library makes the handle of a pipe it creates: not
    -- blocking, so that an interrupt reaches a write the helper has no
    -- room for.
    planHandle (Fd end) = do
      (device, kind) <- FD.mkFD end WriteMode (Just (Stream, 0, 0)) isSocket False
      mkHandleFromFD device kind "lifeline" WriteMode setNonBlocking Nothing
    isSocket = True
    setNonBlocking = True

-- | Wait until the helper whose lifeline this is has gone, however it
-- ended, then end the builder it handed over, if it got so far, and wait
-- until that has ended.
endWithHelper :: Fd -> IO ()
endWithHelper lifeline = do
  message <- readLifeline lifeline
  case message of
    HandedOver (Just builder) -> (helperGone *> endBuilder builder) `E.finally` closeFd builder
    HandedOver Nothing -> helperGone
    HelperGone -> pure ()
  where
    -- The helper sends one message, so the next read finds its end.
    helperGone = void (readLifeline lifeline)

-- | What a read of the lifeline finds.
data LifelineRead
  = -- | The helper handed over its builder, with a pidfd for it where
    -- there are pidfds.
    HandedOver !(Maybe Fd)
  | -- | The helper has gone.
    HelperGone

-- | Wait for the helper's message, or its end.
readLifeline :: Fd -> IO LifelineRead
readLifeline lifeline@(Fd end) = alloca $ \builderPtr -> do
  got <- throwErrnoIfMinus1RetryMayBlock "recvmsg" (c_nn_lifeline_read end builderPtr) (threadWaitRead lifeline)
  if got == 0
    then pure HelperGone
    else HandedOver . carried <$> peek builderPtr
  where
    carried builder
      | builder < 0 = Nothing
      | otherwise = Just (Fd builder)

-- | Kill the builder a pidfd names, unless it has ended, and wait until it
-- has: a pidfd reads as ready from then on.
endBuilder :: Fd -> IO ()
endBuilder builder@(Fd pidfd) = do
  failure <- Errno <$> c_nn_builder_kill pidfd
  unless (failure == eOK || failure == eSRCH) $ ioError (errnoToIOError "pidfd_send_signal" failure Nothing Nothing)
  threadWaitRead builder

foreign import ccall unsafe "nn_lifeline.h nn_lifeline_pair"
  c_nn_lifeline_pair :: Ptr CInt -> IO CInt

foreign import ccall unsafe "nn_lifeline.h nn_lifeline_read"
  c_nn_lifeline_read :: CInt -> Ptr CInt -> IO CInt

foreign import ccall unsafe "nn_lifeline.h nn_builder_kill"
  c_nn_builder_kill :: CInt -> IO CInt
#else
startHelper spec = do
  (stdinEnd, stdoutEnd, _, process) <- Process.createProcess spec {Proc.std_in = Proc.CreatePipe}
  pure (StartedHelper stdinEnd stdoutEnd process (pure (Right ())))
#endif

-- | The helper's verbs: run a builder, and check that this system can
-- make the sandbox.
helperRunVerb, helperProbeVerb :: String
helperRunVerb = "run"
helperProbeVerb = "probe"

-- ---------------------------------------------------------------------------
-- The chroot
-- ---------------------------------------------------------------------------

-- | Where the chroot of a build whose directory is given lives: beside it,
-- in the store's state directory, so the outputs written inside move into
-- the store by a rename, as upstream's chroot sits in the store
-- (@startBuilder@ in local-derivation-goal.cc at 2.24.9).
chrootDirFor :: FilePath -> FilePath
chrootDirFor buildDir = buildDir <> ".chroot"

-- | The mount points at or beneath a directory, read from
-- @\/proc\/self\/mountinfo@'s text: the fifth field of each line, its
-- fields split at single spaces, as the kernel writes them, with the
-- kernel's octal escapes for a space, a tab, a newline and a backslash
-- undone.  The helper's walk of a bind's mounts reads the text the same
-- way (@sandbox\/mountinfo.c@).  A chroot's binds are mounts of the build's own namespace, gone
-- once the build is, so a mount point here means something was mounted
-- into the chroot from outside, and removing the chroot through it could
-- reach the store or the host.
mountPointsWithin :: ByteString -> ByteString -> [ByteString]
mountPointsWithin mountinfo dir =
  [point | line <- BS8.lines mountinfo, _ : _ : _ : _ : field : _ <- [BS8.split ' ' line], let point = unescape field, within point]
  where
    within point = point == dir || (dir <> "/") `BS.isPrefixOf` point
    unescape field = case BS8.break (== '\\') field of
      (plain, rest) -> case BS8.uncons rest of
        Nothing -> plain
        Just (_, afterSlash)
          | Just byte <- octal (BS.take 3 afterSlash) -> plain <> BS.singleton byte <> unescape (BS.drop 3 afterSlash)
          | otherwise -> plain <> "\\" <> unescape afterSlash
    octal digits
      | BS.length digits == 3, BS8.all (`elem` ['0' .. '7']) digits = Just (fromIntegral (BS.foldl' (\acc d -> acc * 8 + fromIntegral d - 48) (0 :: Int) digits))
      | otherwise = Nothing

-- | Close a sandboxed build's chroot to every other user, once its builder
-- has ended and no process is left in its PID namespace, and before
-- anything reads an output there.  A fixed-output build keeps the host's
-- network, so its builder can have opened a directory of the chroot to
-- everyone and passed another user a descriptor for it over an abstract
-- socket; with one, that user could rename entries while nova-nix walks,
-- copies and moves an output by path, and lead the walk out of the chroot.
--
-- From the root down to the store directory inside the chroot, each
-- directory has to be one of the invoking user's own, not a link, and is
-- made 0700.  Then every directory of the user's own in the store
-- directory's subtree, from the top down, is made 0700 too: no other
-- user can then write it, or reach through it a file the builder left
-- writable by everyone, and its owner can enter it, as the walk and what
-- reads the outputs after it need, if the builder closed it.  Nothing
-- needs another user to reach it before an output is made canonical and
-- moved into the store.  A directory is changed by its path, read without following a
-- link, and only once its parent is sealed, so no other user can point
-- that path elsewhere in between; the root's parent is no build's to
-- reach.  A directory another user owns is not entered: the build user's,
-- for a build that ran as one, whose processes are all killed before
-- anything reads an output, and any other's, which an output may not hold
-- ('Nix.Builder').  Nothing outside the store
-- directory's subtree is read, since registration reads nothing else and
-- the chroot's removal is descriptor-relative.
--
-- Answers the names of the store directory's entries the builder left
-- writable by others, read before the seal changes their modes, for the
-- refusal of an output others could have changed.
--
-- That closes the chroot to other users.  It does not close it to a
-- process of the same user, a concurrent build among them, which may
-- change anything there as the user may.
sealChroot :: FilePath -> FilePath -> IO (Either Text (Set FilePath))
#if defined(mingw32_HOST_OS)
sealChroot _ _ = pure (Left (unavailabilityCause PlatformUnsupported))
#else
sealChroot root storeDir = do
  user <- getEffectiveUserID
  let components = filter (`notElem` ["/", ""]) (splitDirectories storeDir)
      chain = scanl (</>) root components
      storeInChroot = foldl' (</>) root components
      ownDirectory status = isDirectory status && fileOwner status == user
      sealChain [] = pure (Right ())
      sealChain (path : rest) = do
        status <- E.try (getSymbolicLinkStatus path)
        case status of
          Right found | ownDirectory found -> setFileMode path privateMode *> sealChain rest
          Right _ -> pure (Left (replaced path))
          Left (_ :: IOException) -> pure (Left (replaced path))
      sealBelow path = do
        entries <- listDirectory path
        for_ entries $ \entry -> do
          let next = path </> entry
          status <- getSymbolicLinkStatus next
          when (ownDirectory status) $ do
            setFileMode next privateMode
            sealBelow next
      seal = do
        entries <- listDirectory storeInChroot
        marked <- traverse (\entry -> (,) entry <$> writableByOthers OwnedByInvoker (storeInChroot </> entry)) entries
        sealBelow storeInChroot
        pure (Set.fromList [entry | (entry, True) <- marked])
  sealed <- E.try (sealChain chain >>= either (pure . Left) (const (Right <$> seal)))
  pure $ case sealed of
    Left (failure :: IOException) -> Left ("cannot close the sandbox to other users: " <> ioFailureMessage failure)
    Right result -> result
  where
    privateMode = 0o700
    replaced path = "the build replaced '" <> T.pack path <> "' in its sandbox, which holds its outputs, with something other than a directory of its own"
#endif

-- | Run a sandboxed build's action in its chroot, made empty and filled
-- with the skeleton: what an earlier build left at the name is removed
-- first, or moved aside where it cannot be ('clearLeftover'), and the
-- chroot is removed when the action ends, however it ends.  For a build
-- that runs as a build user, the group given is the build users': the
-- root and the store directory inside it are given to it, as upstream
-- gives them, so the builder can enter the one and write its outputs in
-- the other, while the directory holding the root stays closed to every
-- user but the one nova-nix runs as.
-- The action is given the chroot's root.  'Left' is why the chroot could
-- not be made.
--
-- Removal goes through 'removeTree', which works relative to the
-- descriptor of the one directory it is in and never follows a link, so a
-- directory the build swapped for a link is unlinked, not entered, and a
-- tree the build made deeper than the limit on open descriptors goes too.
-- It is refused while anything is mounted in the chroot
-- ('mountPointsWithin').
withChroot :: Logger -> FilePath -> Maybe Word32 -> [SkeletonEntry] -> (FilePath -> IO a) -> IO (Either Text a)
#if defined(mingw32_HOST_OS)
withChroot _ _ _ _ _ = pure (Left (unavailabilityCause PlatformUnsupported))
#else
withChroot logger buildDir buildGroup skeleton action = do
  leftover <- removeChroot (clearLeftover logger) parent
  case leftover of
    Left reason -> pure (Left reason)
    Right () -> do
      made <- try makeChroot
      case made of
        Left (failure :: IOException) -> do
          _ <- removeChroot removeTree parent
          pure (Left ("cannot create the sandbox's root '" <> T.pack root <> "': " <> T.pack (show failure)))
        Right () -> Right <$> (action root `E.finally` removeQuietly)
  where
    parent = chrootDirFor buildDir
    root = parent </> "root"
    makeChroot = do
      createDirectory parent privateDir
      createDirectory root rootDir
      setFileMode root rootDir
      for_ buildGroup (toBuildGroup root)
      for_ skeleton (materialize root buildGroup)
    -- The removal runs as the build ends, where a chroot that will not
    -- go must not replace the build's own outcome; what it leaves is
    -- removed, or refused, by the next build of the derivation.
    removeQuietly = do
      outcome <- try (removeChroot removeTree parent)
      case outcome of
        Left (_ :: IOException) -> pure ()
        Right _ -> pure ()
    privateDir = 0o700
    rootDir = 0o750

-- | Remove a chroot, unless something is mounted in it, by a removal of
-- the caller's: a leftover at the start of a build may be moved aside
-- ('clearLeftover').
removeChroot :: (FilePath -> IO ()) -> FilePath -> IO (Either Text ())
removeChroot remove parent = do
  parentBytes <- filePathBytes parent
  mountinfo <- E.try (BS.readFile "/proc/self/mountinfo")
  case either (\(_ :: IOException) -> []) (`mountPointsWithin` parentBytes) mountinfo of
    [] -> Right <$> remove parent
    point : _ -> pure (Left ("refusing to remove '" <> T.pack parent <> "', since '" <> TE.decodeUtf8Lenient point <> "' is mounted in it"))

-- | Make one skeleton entry beneath the root, given the build users'
-- group for a build that runs as a build user.
materialize :: FilePath -> Maybe Word32 -> SkeletonEntry -> IO ()
materialize root buildGroup entry = case entry of
  SkeletonDir path mode -> do
    at <- inRoot path
    createDirectoryIfMissing True at
    setFileMode at (fromIntegral mode :: FileMode)
  SkeletonStoreDir path -> do
    at <- inRoot path
    createDirectoryIfMissing True at
    setFileMode at storeDirMode
    for_ buildGroup (toBuildGroup at)
  SkeletonFile path contents -> do
    at <- inRoot path
    BS.writeFile at contents
  SkeletonLink path target -> do
    at <- inRoot path
    targetPath <- bytesFilePath target
    createSymbolicLink targetPath at
  where
    inRoot path = (root <>) <$> bytesFilePath path
    storeDirMode = 0o1775

-- | Give a directory nova-nix made to the build users' group, keeping its
-- owner.
toBuildGroup :: FilePath -> Word32 -> IO ()
toBuildGroup path group = do
  owner <- getEffectiveUserID
  setOwnerAndGroup path owner (fromIntegral group)
#endif

-- ---------------------------------------------------------------------------
-- The macOS profile's paths
-- ---------------------------------------------------------------------------

-- | What each of a macOS build's paths adds to its profile
-- ('profileFilter'), in order, each looked at with @lstat@ once its
-- target is known to be its source ('darwinPathTarget'): the first
-- refusal is the build's.
profileFilters :: [DarwinPath] -> IO (Either Text [ProfileFilter])
#if defined(mingw32_HOST_OS)
profileFilters _ = pure (Left (unavailabilityCause PlatformUnsupported))
#else
profileFilters paths = fmap catMaybes . sequence <$> traverse filterFor paths
  where
    filterFor path = case darwinPathTarget path of
      Left refusal -> pure (Left refusal)
      Right target -> profileFilter path <$> found target
    found target = do
      at <- bytesFilePath target
      status <- E.try (getSymbolicLinkStatus at)
      pure $ case status of
        Right present
          | isDirectory present -> FoundDirectory
          | otherwise -> FoundOther
        Left (failure :: IOException) -> LstatFailed (maybe 0 fromIntegral (ioe_errno failure))
#endif

-- | A path with its links, and its @.@ and @..@ components, resolved, as
-- a profile has to name it: macOS's sandbox matches the path a file
-- resolves to, not the one it was reached by.
resolvedPath :: ByteString -> IO ByteString
resolvedPath path = bytesFilePath path >>= canonicalizePath >>= filePathBytes

-- ---------------------------------------------------------------------------
-- Paths as bytes
-- ---------------------------------------------------------------------------

-- | A path's bytes: on POSIX what the file system encoding gives, which
-- returns a name read from the system to the bytes it was read from; on
-- Windows its UTF-8.
filePathBytes :: FilePath -> IO ByteString
#if defined(mingw32_HOST_OS)
filePathBytes = pure . TE.encodeUtf8 . T.pack
#else
filePathBytes path = do
  encoding <- getFileSystemEncoding
  GHC.withCStringLen encoding path BS.packCStringLen
#endif

-- | The path bytes name, the inverse of 'filePathBytes'.
bytesFilePath :: ByteString -> IO FilePath
#if defined(mingw32_HOST_OS)
bytesFilePath = pure . T.unpack . TE.decodeUtf8Lenient
#else
bytesFilePath bytes = do
  encoding <- getFileSystemEncoding
  BS.useAsCStringLen bytes (GHC.peekCStringLen encoding)
#endif
