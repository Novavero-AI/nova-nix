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
-- ended; the build goes on once the job holds no process ('reapJob').
module Nix.Builder.Job
  ( dieOnUnhandledException,
    awaitBuilderExit,
    reapJob,
  )
where

import System.Exit (ExitCode)
import qualified System.Process as Proc

#if defined(mingw32_HOST_OS)

import Control.Exception (bracket)
import Control.Monad (when)
import Data.Foldable (traverse_)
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

-- | End the job of a builder whose own process has exited, or that has
-- been ended, so every process the builder left ends too, as upstream ends
-- a build's leftover processes once its builder has ended; wait until the
-- job holds no process, since ending a job only starts its processes'
-- end; and answer the builder's exit code.  A build that went on sooner
-- would take its outputs and its build directory away from processes
-- still running in them.  The wait is made of waits of a tenth of a
-- second at most, between which an exception reaches the thread that
-- waits.  A process in no job of the process library's, as one started
-- without 'Proc.use_process_jobs' is and every process off Windows is, is
-- waited for alone.  A failure throws the 'IOError' naming the call that
-- failed.
reapJob :: Proc.ProcessHandle -> IO ExitCode
#if defined(mingw32_HOST_OS)
reapJob process = do
  bracket (withProcessHandle process watch) (traverse_ (uncurry c_nn_job_unwatch)) (traverse_ endJob)
  Proc.waitForProcess process
  where
    watch handle = case handle of
      OpenExtHandle _ job -> alloca $ \watchedOut -> alloca $ \portOut -> alloca $ \failedOut -> do
        code <- c_nn_job_watch job watchedOut portOut failedOut
        case code of
          0 -> Just <$> ((,) <$> peek watchedOut <*> peek portOut)
          _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
      OpenHandle _ -> pure Nothing
      ClosedHandle _ -> pure Nothing
    endJob (job, port) = Proc.terminateProcess process *> inWaits (c_nn_job_await_empty job port)

-- | Repeat a wait of 'waitMillis' at most until it answers that what it
-- waits for has come, throwing the 'IOError' naming the call that failed
-- when one does.
inWaits :: (CULong -> Ptr CInt -> Ptr CString -> IO ErrCode) -> IO ()
inWaits wait = alloca $ \cameOut -> alloca $ \failedOut ->
  let again = do
        code <- wait waitMillis cameOut failedOut
        case code of
          0 -> peek cameOut >>= \came -> when (came == 0) again
          _ -> peek failedOut >>= peekCString >>= \call -> failWith call code
   in again

-- | How long one wait for a builder's process to exit, or its job to
-- empty, lasts at most, in milliseconds: the exit, or a message of the
-- job's, ends it sooner, the one the job sends as it empties among them.
waitMillis :: CULong
waitMillis = 100

foreign import ccall unsafe "nn_winfs.h nn_process_watch"
  c_nn_process_watch :: Ptr () -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_process_await_exit"
  c_nn_process_await_exit :: Ptr () -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_process_unwatch"
  c_nn_process_unwatch :: Ptr () -> IO ()

foreign import ccall unsafe "nn_winfs.h nn_job_watch"
  c_nn_job_watch :: Ptr () -> Ptr (Ptr ()) -> Ptr (Ptr ()) -> Ptr CString -> IO ErrCode

foreign import ccall safe "nn_winfs.h nn_job_await_empty"
  c_nn_job_await_empty :: Ptr () -> Ptr () -> CULong -> Ptr CInt -> Ptr CString -> IO ErrCode

foreign import ccall unsafe "nn_winfs.h nn_job_unwatch"
  c_nn_job_unwatch :: Ptr () -> Ptr () -> IO ()
#else
reapJob = Proc.waitForProcess
#endif
