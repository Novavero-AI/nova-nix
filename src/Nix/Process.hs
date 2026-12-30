{-# LANGUAGE CPP #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

-- | The start of a program nova-nix runs that is not a builder, with none
-- of this process's descriptors past its standard ones: the sandbox
-- helper ("Nix.Builder.Sandbox.Spawn") and each program the evaluator runs
-- ("Nix.Eval.IO"), as upstream starts each program it runs.
--
-- The process library closes them when asked ('Proc.close_fds') in the
-- child it forks, by calling @close@ on every number below the soft limit
-- on open files, which the child reads.  A start then costs one call for
-- each number the limit allows, which may be in the millions, however few
-- descriptors are open, and a descriptor numbered past the limit, as one
-- opened before the limit was lowered is, is not closed at all.  Here the
-- child closes them as a builder's does ("Nix.Builder.BuildUser"): a
-- range at a time on Linux where the kernel can, and otherwise those the
-- system lists as open, so a start costs the same under any limit.
--
-- 'createProcess', 'withCreateProcess' and 'readCreateProcessWithExitCode'
-- take the process library's 'Proc.CreateProcess' and answer as its
-- functions of the same names do, with the same handles, so what they
-- start is waited for, ended and read through the process library.  The
-- child's arguments are spelled as the names of files are, since one may be
-- a path, where the process library spells them in the locale's encoding and
-- leaves out what that has no letter for.  The child is the process
-- library's fork and exec in all else: its standard streams, directory
-- and environment are made as that library makes them, it has the signal
-- mask of the thread that starts it and every signal this process catches
-- at its default, a program named without a slash is looked for on this
-- process's @PATH@ as the system's own search looks, a file the system
-- cannot execute is run as a script of @\/bin\/sh@'s, as that search
-- runs one and upstream's start does, and a start that fails raises the
-- t'IOError' that library's fork raises, naming the program and the call
-- that failed as the fork names it.  A new session or process group,
-- Ctrl-C handed to the program and another user or group to run it as
-- are refused, since no caller asks for them.
--
-- On Windows a start is the process library's, as given: upstream's start
-- there inherits every inheritable handle, and the library closes none
-- when the standard handles are redirected.
--
-- 'runOnConsole' runs a program that takes this one's place at the console
-- until it ends.
module Nix.Process
  ( createProcess,
    withCreateProcess,
    readCreateProcessWithExitCode,
    runOnConsole,
  )
where

import System.Exit (ExitCode)
import qualified System.Process as Proc
#if defined(mingw32_HOST_OS)
import Control.Exception (bracket_)
import System.IO (Handle, hFlush, stderr, stdout)
import System.Win32.Types (ErrCode, failUnlessSuccess)
#else
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import qualified Control.Exception as E
import Control.Monad (unless)
import Data.Foldable (for_, traverse_)
import Data.Maybe (isJust, listToMaybe)
import Data.Typeable (cast)
import Foreign.C.Error (Errno (..), errnoToIOError, throwErrnoIfMinus1_)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, withArray0)
import Foreign.Marshal.Utils (maybeWith, withMany)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, peekElemOff)
import GHC.IO.Device (IODeviceType (Stream))
import GHC.IO.Encoding (getLocaleEncoding)
import GHC.IO.Exception (IOErrorType (UnsupportedOperation), IOException (..))
import qualified GHC.IO.FD as FD
import GHC.IO.Handle.FD (mkHandleFromFD)
import GHC.IO.Handle.Internals (withHandle)
import GHC.IO.Handle.Types (Handle__ (..))
import System.Environment (lookupEnv)
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hFlush, hGetContents', hPutStr, stderr, stdin, stdout)
import System.IO.Error (illegalOperationErrorType, ioeSetErrorString, mkIOError)
import System.Posix.IO (closeFd)
import System.Posix.Internals (withFilePath)
import System.Posix.Types (Fd (..))
import System.Process.Internals (ignoreSigPipe, mkProcessHandle, withCEnvironment, withFilePathException, withForkWait)
#endif

-- | The standard handles flushed, then a program started as a child that
-- inherits the console and its standard handles, and waited for.  On Windows
-- Ctrl+C and Ctrl+Break are held from before the child exists until it has
-- ended: every process on the console receives them, the child answers them
-- as it chooses, and this process ignores them to outlive it and to give its
-- exit status.  The hold is a console handler, which a child does not
-- inherit, so the child answers both as it would without this process.  An
-- exception that ends the wait terminates the process started, and only it.
runOnConsole :: Proc.CreateProcess -> IO ExitCode
runOnConsole spec = do
  hFlush stdout
  hFlush stderr
  held $ withCreateProcess spec $ \_ _ _ process -> Proc.waitForProcess process
  where
#if defined(mingw32_HOST_OS)
    held = bracket_ holdInterrupts c_console_release_interrupts
#else
    held = id
#endif

#if defined(mingw32_HOST_OS)
-- | Hold Ctrl+C and Ctrl+Break ('c_console_hold_interrupts'), failing with
-- the system's message for the error when they cannot be held: this process
-- would otherwise end while the one it started went on.
holdInterrupts :: IO ()
holdInterrupts = failUnlessSuccess "nn_console_hold_interrupts" c_console_hold_interrupts

-- | Answer Ctrl+C and Ctrl+Break in this process, leaving it running, and
-- give 0 or the Win32 error that stopped it.  The handler is C, for it
-- runs on a thread of Windows' making.
foreign import ccall unsafe "nn_console.h nn_console_hold_interrupts"
  c_console_hold_interrupts :: IO ErrCode

-- | Undo 'c_console_hold_interrupts'.
foreign import ccall unsafe "nn_console.h nn_console_release_interrupts"
  c_console_release_interrupts :: IO ()
#endif

-- | The process library's 'Proc.createProcess', with every descriptor of
-- this process past its standard ones closed in the program whatever
-- 'Proc.close_fds' says, at a cost of the descriptors open.  A handle
-- given for a standard stream is closed once the program holds it, unless
-- it is one of this process's own, and a pipe asked for is given as this
-- process's end, as that function gives them.
createProcess :: Proc.CreateProcess -> IO (Maybe Handle, Maybe Handle, Maybe Handle, Proc.ProcessHandle)
#if defined(mingw32_HOST_OS)
createProcess = Proc.createProcess
#else
createProcess spec = E.mask_ $ do
  refuseUnsupported createName spec
  withStream createName ChildReads (Proc.std_in spec) $ \input inputEnd ->
    withStream createName ChildWrites (Proc.std_out spec) $ \output outputEnd ->
      withStream createName ChildWrites (Proc.std_err spec) $ \errors errorEnd -> do
        process <- start createName spec input output errors
        traverse_ closeGiven [Proc.std_in spec, Proc.std_out spec, Proc.std_err spec]
        pure (inputEnd, outputEnd, errorEnd, process)
#endif

-- | The process library's 'Proc.withCreateProcess', started as
-- 'createProcess' starts a program: the action is run with what the start
-- gave, and once it has ended, whether it returned or raised, the process
-- is cleaned up as that function cleans one up ('Proc.cleanupProcess'):
-- it is terminated, the pipes made for it are closed, and it is waited
-- for on a thread of its own.
withCreateProcess :: Proc.CreateProcess -> (Maybe Handle -> Maybe Handle -> Maybe Handle -> Proc.ProcessHandle -> IO a) -> IO a
#if defined(mingw32_HOST_OS)
withCreateProcess = Proc.withCreateProcess
#else
withCreateProcess spec action =
  E.bracket (createProcess spec) Proc.cleanupProcess (\(input, output, errors, process) -> action input output errors process)
#endif

-- | The process library's 'Proc.readCreateProcessWithExitCode', started
-- as 'createProcess' starts a program: the program's exit, and what it
-- wrote on its standard output and error, read to their ends, once the
-- text given has been written to its standard input, which is then
-- closed.  The streams the specification gives are replaced by pipes.
readCreateProcessWithExitCode :: Proc.CreateProcess -> String -> IO (ExitCode, String, String)
#if defined(mingw32_HOST_OS)
readCreateProcessWithExitCode = Proc.readCreateProcessWithExitCode
#else
readCreateProcessWithExitCode spec input = do
  refuseUnsupported readName spec
  E.bracketOnError (startPiped spec) cleanup $ \(inputEnd, outputEnd, errorEnd, process) -> do
    out <- newEmptyMVar
    err <- newEmptyMVar
    withForkWait (hGetContents' outputEnd >>= putMVar out) $ \waitOut ->
      withForkWait (hGetContents' errorEnd >>= putMVar err) $ \waitErr -> do
        unless (null input) (ignoreSigPipe (hPutStr inputEnd input))
        ignoreSigPipe (hClose inputEnd)
        waitOut
        waitErr
        hClose outputEnd
        hClose errorEnd
    code <- Proc.waitForProcess process
    (code,,) <$> takeMVar out <*> takeMVar err
  where
    cleanup (inputEnd, outputEnd, errorEnd, process) = Proc.cleanupProcess (Just inputEnd, Just outputEnd, Just errorEnd, process)

-- ---------------------------------------------------------------------------
-- The start
-- ---------------------------------------------------------------------------

-- | The names a failure is raised under, the process library's functions'.
createName, readName :: String
createName = "createProcess"
readName = "readCreateProcessWithExitCode"

-- | What stands for a standard stream the program has closed, and for
-- one it inherits as it is, which closes at the exec where this process
-- marks it to, as the process library leaves one
-- (@NN_PROCESS_STREAM_CLOSED@ and @NN_PROCESS_STREAM_KEPT@ in
-- @nn_process.h@).
closedStream, keptStream :: CInt
closedStream = -1
keptStream = -2

-- | Start the program a specification names, given the descriptors it
-- has as its standard input, output and error ('closedStream' for one it
-- has closed, 'keptStream' for one it inherits), and answer its handle.  A
-- start that failed raises an t'IOError' as the process library's fork
-- does, under the name given, with the call that failed and the program.
start :: String -> Proc.CreateProcess -> CInt -> CInt -> CInt -> IO Proc.ProcessHandle
start name spec input output errors = do
  search <- lookupEnv "PATH"
  withFilePathException program $
    withFilePath program $ \cProgram ->
      withMany withFilePath arguments $ \cArguments ->
        withArray0 nullPtr (cProgram : cArguments) $ \argv ->
          maybeWith withCEnvironment (Proc.env spec) $ \envp ->
            maybeWith withFilePath (Proc.cwd spec) $ \cWorkDir ->
              maybeWith withFilePath search $ \cSearch ->
                alloca $ \pidPtr ->
                  alloca $ \failedPtr -> do
                    failure <- c_nn_process_start cProgram argv envp cWorkDir cSearch input output errors pidPtr failedPtr
                    if failure == 0
                      then peek pidPtr >>= \pid -> mkProcessHandle (fromIntegral pid) False
                      else do
                        call <- peek failedPtr >>= peekCString
                        ioError (errnoToIOError (name <> ": " <> call) (Errno failure) Nothing Nothing)
  where
    (program, arguments) = case Proc.cmdspec spec of
      Proc.ShellCommand command -> ("/bin/sh", ["-c", command])
      Proc.RawCommand named given -> (named, given)

-- | Refuse a specification that asks for what this start does not do,
-- before anything is started: a session or process group of the
-- program's own, Ctrl-C handed to it, or another user or group to run it
-- as.  What only Windows reads is left to the process library, which
-- reads it nowhere else either.
refuseUnsupported :: String -> Proc.CreateProcess -> IO ()
refuseUnsupported name spec =
  for_ (listToMaybe (map fst (filter snd asked))) $ \field ->
    ioError (IOError Nothing UnsupportedOperation name (field <> " is not supported here") Nothing Nothing)
  where
    asked =
      [ ("new_session", Proc.new_session spec),
        ("create_group", Proc.create_group spec),
        ("delegate_ctlc", Proc.delegate_ctlc spec),
        ("child_group", isJust (Proc.child_group spec)),
        ("child_user", isJust (Proc.child_user spec))
      ]

-- | Start a program with a pipe for each of its standard streams, and
-- answer this process's ends with its handle.
startPiped :: Proc.CreateProcess -> IO (Handle, Handle, Handle, Proc.ProcessHandle)
startPiped spec = E.mask_ $
  withPipe ChildReads $ \input inputEnd ->
    withPipe ChildWrites $ \output outputEnd ->
      withPipe ChildWrites $ \errors errorEnd ->
        (inputEnd,outputEnd,errorEnd,) <$> start readName spec input output errors

-- ---------------------------------------------------------------------------
-- Standard streams
-- ---------------------------------------------------------------------------

-- | Which way a pipe for a standard stream runs.
data Direction = ChildReads | ChildWrites

-- | Set one of the program's standard streams up from what a
-- specification gives for it, and run the action with the descriptor the
-- program takes it from, 'closedStream' for one it has closed and
-- 'keptStream' for one it inherits, and this process's end of a pipe made
-- for it.
withStream :: String -> Direction -> Proc.StdStream -> (CInt -> Maybe Handle -> IO a) -> IO a
withStream name direction stream action = case stream of
  Proc.Inherit -> action keptStream Nothing
  Proc.NoStream -> action closedStream Nothing
  Proc.UseHandle handle -> handleDescriptor name handle >>= \fd -> action fd Nothing
  Proc.CreatePipe -> withPipe direction (\fd end -> action fd (Just end))

-- | Make a pipe for a standard stream and run the action with the
-- program's end, as a descriptor, and this process's, as a handle.  The
-- program's end is closed once the action has run, as the program holds
-- its own copy, and this process's too where the action failed.
withPipe :: Direction -> (CInt -> Handle -> IO a) -> IO a
withPipe direction action =
  E.bracket (openPipe direction) (closeFd . fst) $ \(Fd programEnd, ours) ->
    action programEnd ours `E.onException` hClose ours

-- | A pipe for a standard stream: the program's end and a handle on this
-- process's.  Both ends close at an exec, so a program another thread
-- starts meanwhile holds neither; the program's is copied onto its
-- stream, which stays open across its own.
openPipe :: Direction -> IO (Fd, Handle)
openPipe direction = do
  (readEnd, writeEnd) <- allocaArray 2 $ \ends -> do
    throwErrnoIfMinus1_ "pipe" (c_nn_cloexec_pipe ends)
    reading <- peek ends
    writing <- peekElemOff ends 1
    pure (Fd reading, Fd writing)
  let (programEnd, ours, mode) = case direction of
        ChildReads -> (readEnd, writeEnd, WriteMode)
        ChildWrites -> (writeEnd, readEnd, ReadMode)
  handle <- pipeHandle ours mode `E.onException` (closeFd readEnd *> closeFd writeEnd)
  pure (programEnd, handle)

-- | A handle on this process's end of a pipe, made as the process library
-- makes one: in the locale's encoding, and not blocking, so that an
-- interrupt reaches a read or write that waits.
pipeHandle :: Fd -> IOMode -> IO Handle
pipeHandle (Fd fd) mode = do
  (device, kind) <- FD.mkFD fd mode (Just (Stream, 0, 0)) isSocket isNonBlocking
  nonBlocking <- FD.setNonBlockingMode device True
  encoding <- getLocaleEncoding
  mkHandleFromFD nonBlocking kind ("fd:" <> show fd) mode isSocket (Just encoding)
  where
    isSocket = False
    isNonBlocking = False

-- | The descriptor a handle given for a standard stream holds, taken out
-- of non-blocking mode as the process library takes it, since the
-- program shares its open file and expects a stream that blocks.  The
-- handle's record is made again around the descriptor, so its own reads
-- and writes know the mode it is in now.
handleDescriptor :: String -> Handle -> IO CInt
handleDescriptor name handle = withHandle name handle $ \Handle__ {..} -> case cast haDevice of
  Just fd -> do
    blocking <- FD.setNonBlockingMode fd False
    pure (Handle__ {haDevice = blocking, ..}, FD.fdFD blocking)
  Nothing -> ioError (mkIOError illegalOperationErrorType name (Just handle) Nothing `ioeSetErrorString` "handle is not a file descriptor")

-- | Close a handle given for a standard stream once the program holds its
-- copy, as the process library's start does, unless it is one of this
-- process's own standard handles.
closeGiven :: Proc.StdStream -> IO ()
closeGiven (Proc.UseHandle handle)
  | handle `notElem` [stdin, stdout, stderr] = hClose handle
closeGiven _ = pure ()

foreign import ccall unsafe "nn_pipe.h nn_cloexec_pipe"
  c_nn_cloexec_pipe :: Ptr CInt -> IO CInt

foreign import ccall safe "nn_process.h nn_process_start"
  c_nn_process_start :: CString -> Ptr CString -> Ptr CString -> CString -> CString -> CInt -> CInt -> CInt -> Ptr CInt -> Ptr CString -> IO CInt
#endif
