{-# LANGUAGE CPP #-}

-- | The Windows job an unsandboxed builder runs in, which the process
-- library makes for each builder ('System.Process.use_process_jobs') and
-- every process the builder starts joins.
--
-- A process that meets an unhandled exception, as a configure test that
-- divides by zero to see whether that raises SIGFPE does, has Windows
-- Error Reporting start WerFault.exe from inside it: a program from
-- outside the store, which can wait on a dialog no one answers.  Upstream
-- has a crashing builder dump no core.  The job's
-- @JOB_OBJECT_LIMIT_DIE_ON_UNHANDLED_EXCEPTION@ is the counterpart here:
-- Windows' unhandled-exception filter then returns to the process's own
-- handler, which ends it with the exception's code as its exit code,
-- without invoking the reporter.  An error mode would not hold: the one a
-- process passes to those it starts (@SEM_NOGPFAULTERRORBOX@) is one each
-- may replace, as busybox-w32 replaces it with @SEM_FAILCRITICALERRORS@
-- alone when it starts, while the limit is the job's.  The sandbox helper
-- gives its own job the same limit (sandbox\/windows.c).
--
-- The process library starts the builder before it hands back the job,
-- so the limit is set a moment after the builder starts.
--
-- A builder has ended once its own process has ('awaitBuilderExit'), and
-- its job is then ended, so every process the builder left ends with it,
-- as upstream ends a build's leftover processes once its builder has
-- ended; the build goes on once every process of the job has exited,
-- which the job's t'JobEnd' waits for.
module Nix.Builder.Job
  ( dieOnUnhandledException,
    awaitBuilderExit,
    JobEnd,
    withJobEnd,
    endJob,
    reapJob,
  )
where

import System.Exit (ExitCode)
import qualified System.Process as Proc

#if defined(mingw32_HOST_OS)

import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (allowInterrupt, bracket, finally, uninterruptibleMask_)
import Control.Monad (when)
import Data.Foldable (for_, traverse_)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import System.Process.Internals (ProcessHandle__ (..), withProcessHandle)
import System.Win32.Types (ErrCode, failWith)

#else

import Control.Monad (void)

#endif

-- | Have the job a builder was started in end each of its processes at
-- an unhandled exception, without Windows Error Reporting, keeping the
-- job's other limits.  A failure throws the 'IOError' naming the call
-- that failed, as a builder that could not be started does.  A process
-- in no job of the process library's, as one started without
-- 'Proc.use_process_jobs' is and every process off Windows is, is left
-- as it is.
dieOnUnhandledException :: Proc.ProcessHandle -> IO ()
#if defined(mingw32_HOST_OS)
dieOnUnhandledException process = withProcessHandle process $ \handle -> case handle of
  OpenExtHandle _ job -> alloca $ \failedOut -> do
    code <- c_nn_job_die_on_unhandled_exception job failedOut
    case code of
      0 -> pure ()
      _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
  OpenHandle _ -> pure ()
  ClosedHandle _ -> pure ()

foreign import ccall unsafe "nn_winfs.h nn_job_die_on_unhandled_exception"
  c_nn_job_die_on_unhandled_exception :: Ptr () -> Ptr CString -> IO ErrCode
#else
dieOnUnhandledException _ = pure ()
#endif

-- | Wait until a builder's own process has exited, leaving its job and
-- its handle as they are for 'reapJob': 'Proc.waitForProcess' would close
-- the job's handle as it answers, and with it end the job's processes
-- with none waiting for them to end, and its wait for the job can end
-- while processes of the job still run.  The wait is made of waits of a
-- tenth of a second at most, between which an exception reaches the
-- thread that waits.  A failure throws the 'IOError' naming the call that
-- failed.
awaitBuilderExit :: Proc.ProcessHandle -> IO ()
#if defined(mingw32_HOST_OS)
awaitBuilderExit process =
  bracket (withProcessHandle process watch) (traverse_ c_nn_process_unwatch) (traverse_ (inWaits . c_nn_process_await_exit))
  where
    watch handle = case handle of
      OpenHandle builder -> Just <$> watchProcess builder
      OpenExtHandle builder _ -> Just <$> watchProcess builder
      ClosedHandle _ -> pure Nothing
    watchProcess builder = alloca $ \watchedOut -> alloca $ \failedOut -> do
      code <- c_nn_process_watch builder watchedOut failedOut
      case code of
        0 -> peek watchedOut
        _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
#else
awaitBuilderExit = void . Proc.waitForProcess
#endif

-- | The end of the job a builder was started in.  A process leaves its
-- job's count of active processes, and the job's list of them, while its
-- exit is under way: before its handle is signalled, which Windows does
-- only once the process has closed every handle it held.  A job whose
-- count is 0 can so still have a process with a file of the build
-- directory open, and the end waits on each process's own handle as well.
-- It learns the processes from a completion port attached as the job is
-- young, whose messages name each process the job starts and each that
-- begins to exit, and which a thread of the end's drains while the build
-- runs, letting go of the processes that have exited; and from the job's
-- list as the end is made and as it ends the job, the backstop for the
-- messages Windows does not assure the delivery of.  A process in no job
-- of the process library's, as one started without 'Proc.use_process_jobs'
-- is and every process off Windows is, has an end that ends it and waits
-- for it alone.
#if defined(mingw32_HOST_OS)
data JobEnd = JobEnd
  { jeProcess :: !Proc.ProcessHandle,
    -- | The C side's end, for a builder in a job, and the stop of the
    -- thread that drains it.
    jeEnd :: !(Maybe (Ptr (), IO ()))
  }
#else
newtype JobEnd = JobEnd Proc.ProcessHandle
#endif

-- | Run an action with the end of the job a builder was started in.  A
-- failure throws the 'IOError' naming the call that failed.
withJobEnd :: Proc.ProcessHandle -> (JobEnd -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
withJobEnd process = bracket open close
  where
    open = do
      made <- withProcessHandle process opened
      JobEnd process <$> traverse (\ending -> (,) ending <$> draining ending) made
    opened handle = case handle of
      OpenExtHandle _ job -> alloca $ \endOut -> alloca $ \failedOut -> do
        code <- c_nn_job_end_open job endOut failedOut
        case code of
          0 -> Just <$> peek endOut
          _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
      OpenHandle _ -> pure Nothing
      ClosedHandle _ -> pure Nothing
    -- The thread is stopped with nothing to cut it short, since the end
    -- it drains is closed after it; the stop waits for one call on the
    -- port at most, which the wake ends at once ('draining').
    close end = for_ (jeEnd end) $ \(ending, stopDraining) -> uninterruptibleMask_ stopDraining *> c_nn_job_end_close ending

-- | Drain an end's port on a thread of its own until it is stopped, or
-- the port fails, which the end keeps; answers the stop, which may be made
-- more than once.  The stop posts the wake to the port, which the thread
-- takes at its next call, or ends the call it is in with, and stops at;
-- killing it is the backstop, landing at the latest as that call returns.
-- The stop so waits for one call on the port at most, and that one ends
-- at once.
draining :: Ptr () -> IO (IO ())
draining ending = do
  drained <- newEmptyMVar
  drainer <- forkIOWithUnmask $ \unmask ->
    unmask (alloca (\wokenOut -> alloca (\failedOut -> drain wokenOut failedOut))) `finally` putMVar drained ()
  pure (c_nn_job_end_wake ending *> killThread drainer *> readMVar drained)
  where
    drain wokenOut failedOut = do
      code <- c_nn_job_end_drain ending waitMillis wokenOut failedOut
      woken <- peek wokenOut
      when (code == 0 && woken == 0) (drain wokenOut failedOut)
#else
withJobEnd process action = action (JobEnd process)
#endif

-- | End a builder's job, and with it every process of the job, having
-- learned each in the job's list that the end waits for ('reapJob').
-- The job is ended whatever the learning came to, and this never throws
-- where the job can be ended: what the end could not learn is reported by
-- 'reapJob', once the job is over.
endJob :: JobEnd -> IO ()
#if defined(mingw32_HOST_OS)
endJob end = maybe (Proc.terminateProcess (jeProcess end)) (c_nn_job_end_terminate . fst) (jeEnd end)
#else
endJob (JobEnd process) = Proc.terminateProcess process
#endif

-- | End the job of a builder whose own process has exited, or that has
-- been ended, so every process the builder left ends too, as upstream ends
-- a build's leftover processes once its builder has ended; wait until
-- every process of the job has exited, since ending a job only starts its
-- processes' end; and answer the builder's exit code.  A build that went
-- on sooner would take its outputs and its build directory away from
-- processes still running in them, or holding them open.  The wait is
-- made of waits of a tenth of a second at most, between which an
-- exception reaches the thread that waits, a masked one included, so an
-- interrupt that comes while the processes end leaves them to end without
-- waiting for them.  A failure throws the 'IOError' naming the call that
-- failed, a failure to learn the job's processes, which the end went on
-- without, once the job is over.
reapJob :: JobEnd -> IO ExitCode
#if defined(mingw32_HOST_OS)
reapJob end = do
  endJob end
  -- The end's thread is stopped before the wait, so the wait alone takes
  -- the port's messages; the thread notes each message it takes before it
  -- can be stopped.
  for_ (jeEnd end) snd
  for_ (jeEnd end) $ \(ending, _) -> inWaits (c_nn_job_end_await ending)
  exitCode <- Proc.waitForProcess (jeProcess end)
  for_ (jeEnd end) $ \(ending, _) -> alloca $ \failedOut -> do
    code <- c_nn_job_end_failure ending failedOut
    when (code /= 0) (peek failedOut >>= peekCString >>= \call -> failWith call code)
  pure exitCode
#else
reapJob end@(JobEnd process) = endJob end *> Proc.waitForProcess process
#endif

#if defined(mingw32_HOST_OS)

-- | Repeat a wait of 'waitMillis' at most until it answers that what it
-- waits for has come, throwing the 'IOError' naming the call that failed
-- when one does; before each, an exception pending for the thread is
-- taken, as a blocking call would take it in a masked thread.
inWaits :: (CULong -> Ptr CInt -> Ptr CString -> IO ErrCode) -> IO ()
inWaits wait = alloca $ \cameOut -> alloca $ \failedOut ->
  let again = do
        allowInterrupt
        code <- wait waitMillis cameOut failedOut
        case code of
          0 -> peek cameOut >>= \came -> when (came == 0) again
          _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
   in again

-- | How long one wait for a builder's process to exit, or its job to be
-- over, lasts at most, in milliseconds: the exit, or a message of the
-- job's, ends it sooner, the one the job sends as it empties among them.
waitMillis :: CULong
waitMillis = 100

foreign import ccall unsafe "nn_winfs.h nn_process_watch"
  c_nn_process_watch :: Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_process_await_exit"
  c_nn_process_await_exit :: Ptr () -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_process_unwatch"
  c_nn_process_unwatch :: Ptr () -> IO ()

foreign import ccall unsafe "nn_winfs.h nn_job_end_open"
  c_nn_job_end_open :: Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_job_end_drain"
  c_nn_job_end_drain :: Ptr () -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_job_end_terminate"
  c_nn_job_end_terminate :: Ptr () -> IO ()

foreign import ccall unsafe "nn_winfs.h nn_job_end_wake"
  c_nn_job_end_wake :: Ptr () -> IO ()

foreign import ccall safe "nn_winfs.h nn_job_end_await"
  c_nn_job_end_await :: Ptr () -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_job_end_failure"
  c_nn_job_end_failure :: Ptr () -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_job_end_close"
  c_nn_job_end_close :: Ptr () -> IO ()
#endif
