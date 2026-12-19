{-# LANGUAGE CPP #-}

-- | Resources of the invoking user's that the macOS sandbox tests reach
-- for from a build: a session of its own, which takes a process out of
-- the builder's group; a pseudo-terminal, as a terminal the user types
-- in; a Unix socket listening where the user's live ones are;
-- @SIGHUP@ ignored, as a program started under @nohup@ has it;
-- @SIGCONT@, which continues a stopped process; and the signals upstream
-- takes as an interrupt, which the daemon's tests send it.  And what the tests of a
-- builder's start read: a process's session, a soft limit on core
-- dumps a builder would inherit, and descriptors numbered past the soft
-- limit on open files, which a builder must not.  And the limit on open
-- descriptors a removal of a deep tree runs under, and whether a process
-- was started holding a standard input, which the tests of a program's
-- start read.  Windows has no sessions, pseudo-terminals, signals or such
-- limits, nor a flag that closes a descriptor at an exec, so those answer
-- that there is none there, or run the action as it is.
module UserResources
  ( newSession,
    processSession,
    withCoreDumpsAllowed,
    limitOpenDescriptors,
    withDescriptorsPastFileLimit,
    startedWithInput,
    withInputClosedAtExec,
    withPseudoTerminal,
    withUnixListener,
    withHangupIgnored,
    continueProcess,
    InterruptSignal (..),
    interruptProcess,
  )
where

import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket, bracketOnError)
import Control.Monad (forever)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Network.Socket as Socket
import qualified System.Process as Proc

#if !defined(mingw32_HOST_OS)
import qualified Control.Exception as Exception
import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.Functor (void)
import Data.Maybe (mapMaybe)
import Foreign.C.Error (Errno (..), eBADF)
import GHC.IO.Exception (IOException (ioe_errno))
import qualified System.Directory as Dir
import System.IO.Error (tryIOError)
import System.Posix.IO (FdOption (CloseOnExec), OpenMode (ReadOnly), closeFd, defaultFileFlags, dupTo, openFd, queryFdOption, setFdOption, stdInput)
import System.Posix.Process (createSession, getProcessID)
import System.Posix.Resource (Resource (ResourceCoreFileSize, ResourceOpenFiles), ResourceLimit (..), ResourceLimits (..), getResourceLimit, setResourceLimit)
import System.Posix.Signals (Handler (Ignore), installHandler, sigCONT, sigHUP, sigINT, sigTERM, signalProcess)
import System.Posix.Terminal (getSlaveTerminalName, openPseudoTerminal)
import System.Posix.Types (CPid (..), Fd (..))
import Text.Read (readMaybe)
#endif

-- | Start a session of the calling process's own, which takes it out of
-- its process group, answering whether it did.
newSession :: IO Bool
#if defined(mingw32_HOST_OS)
newSession = pure False
#else
newSession = True <$ createSession
#endif

-- | This process's id and its session's, where there are sessions.
processSession :: IO (Maybe (Integer, Integer))
#if defined(mingw32_HOST_OS)
processSession = pure Nothing
#else
processSession = do
  pid <- getProcessID
  session <- c_getsid 0
  pure (Just (fromIntegral pid, fromIntegral session))

foreign import ccall unsafe "unistd.h getsid"
  c_getsid :: CPid -> IO CPid
#endif

-- | Run an action with this process's soft limit on core dumps raised to
-- its hard limit, which a process it starts would inherit, and put the
-- limit back afterwards, answering what the action did; or run nothing
-- and answer 'Nothing' where the hard limit is not unlimited.
withCoreDumpsAllowed :: IO a -> IO (Maybe a)
#if defined(mingw32_HOST_OS)
withCoreDumpsAllowed _ = pure Nothing
#else
withCoreDumpsAllowed action = do
  limits <- getResourceLimit ResourceCoreFileSize
  case hardLimit limits of
    ResourceLimitInfinity -> Just <$> Exception.bracket_ (setResourceLimit ResourceCoreFileSize limits {softLimit = ResourceLimitInfinity}) (setResourceLimit ResourceCoreFileSize limits) action
    _ -> pure Nothing
#endif

-- | Lower this process's soft limit on open descriptors so that the number
-- given may be opened beyond the highest it has open, answering the
-- limit; or change nothing and answer 'Nothing' where there is no such
-- limit.  The descriptors open are those @\/dev\/fd@ lists, which Linux
-- and macOS both have.
limitOpenDescriptors :: Int -> IO (Maybe Integer)
#if defined(mingw32_HOST_OS)
limitOpenDescriptors _ = pure Nothing
#else
limitOpenDescriptors spare = do
  open <- mapMaybe readMaybe <$> Dir.listDirectory "/dev/fd"
  let limit = toInteger (foldl' max (0 :: Int) open + 1 + spare)
  limits <- getResourceLimit ResourceOpenFiles
  setResourceLimit ResourceOpenFiles limits {softLimit = ResourceLimit limit}
  pure (Just limit)
#endif

-- | Run an action while this process holds descriptors on the null
-- device, kept across an exec and numbered past its soft limit on open
-- files, as ones opened before the limit was lowered are, given their
-- numbers.  They are more than a builder's start lists at once on macOS,
-- so a start that lists them once leaves some open.  While the action runs
-- the soft limit is what it was, or the first of the numbers where it was
-- higher; afterwards the descriptors are closed and the limit put back.
-- Answers 'Nothing', running nothing, where the hard limit leaves no room
-- for them or one of the numbers is already open, and on Windows, which
-- has no such limit.
withDescriptorsPastFileLimit :: ([Int] -> IO a) -> IO (Maybe a)
#if defined(mingw32_HOST_OS)
withDescriptorsPastFileLimit _ = pure Nothing
#else
withDescriptorsPastFileLimit action = do
  limits <- getResourceLimit ResourceOpenFiles
  taken <- or <$> mapM (fmap isRight . tryIOError . (`queryFdOption` CloseOnExec)) held
  if taken || not (roomFor (hardLimit limits))
    then pure Nothing
    else
      fmap Just . (`Exception.finally` setResourceLimit ResourceOpenFiles limits) . (`Exception.finally` mapM_ closeHeld held) $ do
        softTo limits past
        Exception.bracket (openFd "/dev/null" ReadOnly defaultFileFlags) closeFd (\opened -> mapM_ (dupTo opened) held)
        softTo limits (lowered (softLimit limits))
        action (map fromInteger numbers)
  where
    numbers = [first .. past - 1]
    held = map (Fd . fromInteger) numbers
    past = first + count
    softTo limits soft = setResourceLimit ResourceOpenFiles limits {softLimit = ResourceLimit soft}
    -- One the action closed, or a dup that never came, is no failure.
    closeHeld = void . tryIOError . closeFd
    roomFor (ResourceLimit hard) = hard >= past
    roomFor ResourceLimitInfinity = True
    roomFor ResourceLimitUnknown = False
    lowered (ResourceLimit soft) = min soft first
    lowered _ = first
    -- Past the soft limit of 256 a macOS process usually starts with, and
    -- far above the descriptors the suite holds.
    first :: Integer
    first = 1024
    -- More than the 256 one listing of a builder's start names.
    count :: Integer
    count = 300
#endif

-- | Whether this process was started holding a standard input, descriptor
-- 0, or 'Nothing' on Windows.  The threaded runtime opens descriptors of
-- its own before the program runs, each marked to close at an exec and
-- numbered the lowest free, so a process started with no input may hold
-- one of them as 0; one it was started with is unmarked, since the exec
-- closed every descriptor marked so.
startedWithInput :: IO (Maybe Bool)
#if defined(mingw32_HOST_OS)
startedWithInput = pure Nothing
#else
startedWithInput = do
  closedAtExec <- Exception.tryJust badDescriptor (queryFdOption stdInput CloseOnExec)
  pure (Just (closedAtExec == Right False))
#endif

-- | Run an action with this process's standard input marked to close at
-- an exec, as a descriptor the runtime opens is, and the mark put back
-- afterwards; or run nothing and answer 'Nothing' where this process has
-- no standard input, and on Windows.
withInputClosedAtExec :: IO a -> IO (Maybe a)
#if defined(mingw32_HOST_OS)
withInputClosedAtExec _ = pure Nothing
#else
withInputClosedAtExec action = do
  marked <- Exception.tryJust badDescriptor (queryFdOption stdInput CloseOnExec)
  case marked of
    Left () -> pure Nothing
    Right was -> Just <$> Exception.bracket_ (setFdOption stdInput CloseOnExec True) (setFdOption stdInput CloseOnExec was) action

-- | 'Just' for a failure that says the descriptor is not open.
badDescriptor :: IOException -> Maybe ()
badDescriptor failure
  | fmap Errno (ioe_errno failure) == Just eBADF = Just ()
  | otherwise = Nothing
#endif

-- | Run an action given the name of a pseudo-terminal's device, which is
-- open while it runs, or answer 'Nothing' where there is none.
withPseudoTerminal :: (FilePath -> IO a) -> IO (Maybe a)
#if defined(mingw32_HOST_OS)
withPseudoTerminal _ = pure Nothing
#else
withPseudoTerminal action =
  bracket openPseudoTerminal (\(controller, terminal) -> closeFd controller *> closeFd terminal) $ \(controller, _) ->
    getSlaveTerminalName controller >>= fmap Just . action
#endif

-- | Run an action while a Unix socket listens at the given path, given how
-- many connections it has accepted so far; each is closed once accepted.
withUnixListener :: FilePath -> (IO Int -> IO a) -> IO a
withUnixListener path action =
  bracket open Socket.close $ \listener -> do
    accepted <- newIORef (0 :: Int)
    let serve = forever $ do
          (connection, _) <- Socket.accept listener
          Socket.close connection
          atomicModifyIORef' accepted (\count -> (count + 1, ()))
    withAsync serve $ \_ -> action (readIORef accepted)
  where
    open =
      bracketOnError (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \listener ->
        listener <$ (Socket.bind listener (Socket.SockAddrUnix path) *> Socket.listen listener Socket.maxListenQueue)

-- | Run an action with this process ignoring @SIGHUP@, which a process it
-- starts then inherits, and restore what it did before afterwards.
withHangupIgnored :: IO a -> IO a
#if defined(mingw32_HOST_OS)
withHangupIgnored = id
#else
withHangupIgnored action =
  bracket (installHandler sigHUP Ignore Nothing) (\previous -> installHandler sigHUP previous Nothing) (const action)
#endif

-- | Send @SIGCONT@ to a process this one started, which continues it if it
-- is stopped.
continueProcess :: Proc.ProcessHandle -> IO ()
#if defined(mingw32_HOST_OS)
continueProcess _ = pure ()
#else
continueProcess handle = Proc.getPid handle >>= traverse_ (signalProcess sigCONT)
#endif

-- | A signal upstream takes as an interrupt.
data InterruptSignal
  = -- | @SIGTERM@.
    SigTerm
  | -- | @SIGINT@.
    SigInt
  | -- | @SIGHUP@.
    SigHup
  deriving (Eq, Show)

-- | Send a process one of the signals upstream takes as an interrupt.
-- Windows has no signals, so there it does nothing.
interruptProcess :: InterruptSignal -> Proc.ProcessHandle -> IO ()
#if defined(mingw32_HOST_OS)
interruptProcess _ _ = pure ()
#else
interruptProcess signal handle = Proc.getPid handle >>= traverse_ (signalProcess number)
  where
    number = case signal of
      SigTerm -> sigTERM
      SigInt -> sigINT
      SigHup -> sigHUP
#endif
