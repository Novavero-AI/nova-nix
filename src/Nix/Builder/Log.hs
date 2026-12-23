{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | A builder's output, on its way to the build log.
--
-- Upstream gives the builder one channel for its standard output and
-- standard error, so what it wrote arrives in the order it wrote it,
-- and hands its logger each line as the line completes.  The line
-- discipline is pure ('feedBuildLog', 'endBuildLog'); the pipe and the
-- copy loop are the IO around it, and the logger ("Nix.Logger") decides
-- where a line goes.  The copy keeps the clocks of a builder's limits,
-- and stops a builder that runs past one ("Nix.Builder.Timeout").  A
-- builtin runs in this process and writes no pipe: what upstream's
-- builder process would write when it throws is made here
-- ('errorOutput') and handed to the logger the same way ('logOutput'), as
-- is what a program's process writes when it cannot be executed
-- ('execFailureOutput').  A line that is a JSON log message
-- ("Nix.Builder.LogMessage") is not one of the build log: the logger is
-- given what it shows, and the line goes no further.  Nor is a line the
-- sandbox helper writes before the builder runs ('StartWhenReady'), but
-- for @pasta@'s own ('pastaLine').
module Nix.Builder.Log
  ( -- * Line discipline
    PendingLine,
    emptyPendingLine,
    feedBuildLog,
    endBuildLog,

    -- * Streaming
    openLogPipe,
    ClocksStart (..),
    BuilderEnd (..),
    streamBuildLog,
    logOutput,

    -- * The tail of a build log
    defaultLogLines,
    withLogTail,
    keepLast,

    -- * What a builder's process writes when it fails
    childErrorStatus,
    errorOutput,
    execFailureOutput,
    messageArgument,
  )
where

import Control.Concurrent (forkIOWithUnmask, killThread, throwTo)
import Control.Concurrent.STM (STM, TMVar, TVar, atomically, check, modifyTVar', newEmptyTMVarIO, newTVarIO, orElse, putTMVar, readTMVar, readTVar, retry, writeTVar)
import Control.Exception (AsyncException (ThreadKilled), Exception (..), SomeException, asyncExceptionFromException, asyncExceptionToException, catch, finally, mask, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (for_, toList, traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Nix.Builder.LogMessage (BuilderLine (..), classifyBuilderLine)
import Nix.Builder.Sandbox (SandboxSetup (..), errnoDescription, pastaLine, sandboxReadyLine)
import Nix.Builder.Timeout (BuildTimeouts, Silence (..), TimedOut, Watch (..), releasedSilence, watchBuilder)
import Nix.Logger (Logger (..), ansiMagenta, ansiNormal, ansiRed, indentedUnder)
import System.IO (Handle, hClose, hReady)
import System.IO.Error (isEOFError)
import qualified System.Process as Proc
import System.Timeout (timeout)

#if defined(mingw32_HOST_OS)

import System.Win32.Types (BOOL, DWORD, HANDLE, failIfFalse_, withHandleToHANDLE)

#else

import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import System.Posix.IO (FdOption (CloseOnExec), setFdOption)
import System.Posix.Types (Fd (..))

#endif

-- ---------------------------------------------------------------------------
-- Line discipline
-- ---------------------------------------------------------------------------

-- | The line a builder is writing: the bytes left of the cursor, the bytes
-- from the cursor on, which the next bytes written overwrite, and whether
-- a carriage return was the last byte, whose move of the cursor awaits the
-- byte after it.
data PendingLine
  = PendingLine
      -- | The bytes left of the cursor in chunks, latest first, each
      -- shorter than the one after it ('pushChunk').
      ![BS.ByteString]
      -- | The bytes from the cursor to the end of the line.
      !BS.ByteString
      -- | Whether the last byte was a carriage return.
      !CarriageReturn

-- | Whether a carriage return, the last byte, has moved the cursor yet.  It
-- moves it to the start of the line unless the byte after it is a line
-- feed, so it is settled by the next byte, which may arrive in a later
-- read.
data CarriageReturn
  = -- | The last byte was a carriage return, whose move awaits the next byte.
    ReturnAwaited
  | -- | The last byte was not one.
    NoReturnAwaited

-- | No line started yet.
emptyPendingLine :: PendingLine
emptyPendingLine = PendingLine [] BS.empty NoReturnAwaited

-- | Split builder output into the lines it completes, in order, and the
-- line it leaves pending, by upstream's rule: a line feed ends the line at
-- the cursor, so the bytes beyond the cursor, which a carriage return left
-- to be overwritten, are not in it; a carriage return moves the cursor
-- back to the start of the line, so what follows overwrites it, unless a
-- line feed follows it directly; and any other byte is written at the
-- cursor.  A CRLF therefore ends a line without leaving the CR in it, and
-- a progress counter redrawn after CRs leaves its last state.  The lines
-- do not depend on where the output was split into reads.
feedBuildLog :: PendingLine -> BS.ByteString -> ([BS.ByteString], PendingLine)
feedBuildLog = go []
  where
    go done !pending bytes =
      let (run, rest) = BS8.break isControl bytes
          !written
            | BS.null run = pending
            | otherwise = writeAtCursor run (settleReturn pending)
       in case BS8.uncons rest of
            Nothing -> (reverse done, written)
            Just ('\r', after) -> go done (awaitReturn (settleReturn written)) after
            -- The line feed, the only other byte the break stops at.
            Just (_, after) ->
              let !line = leftOfCursor written
               in go (line : done) emptyPendingLine after
    isControl c = c == '\n' || c == '\r'

-- | The line pending when the builder's output ends, which upstream
-- flushes when its buffer holds any bytes: the bytes left of the cursor,
-- which are none when a carriage return left the cursor at the start of a
-- line that is not empty.
endBuildLog :: PendingLine -> Maybe BS.ByteString
endBuildLog pending
  | BS.null (lineBytes pending) = Nothing
  | otherwise = Just (leftOfCursor pending)

-- | Write bytes at the cursor, overwriting as many as they replace.
writeAtCursor :: BS.ByteString -> PendingLine -> PendingLine
writeAtCursor !run pending@(PendingLine before fromCursor returned)
  | BS.null run = pending
  | otherwise = PendingLine (pushChunk run before) (BS.drop (BS.length run) fromCursor) returned

-- | Add the latest chunk left of the cursor, merging it into the chunks
-- before it while it is at least as long as they are.  A line that
-- arrives a few bytes per read is then held in a number of chunks
-- logarithmic in its length, rather than one per read.
pushChunk :: BS.ByteString -> [BS.ByteString] -> [BS.ByteString]
pushChunk !newer chunks = case chunks of
  older : rest
    | BS.length newer >= BS.length older -> pushChunk (older <> newer) rest
  _ -> newer : chunks

-- | Settle a carriage return the last byte was, as a byte other than a
-- line feed after it does: move the cursor to the start of the line,
-- keeping the line.
settleReturn :: PendingLine -> PendingLine
settleReturn pending = case pending of
  PendingLine _ _ ReturnAwaited -> PendingLine [] (lineBytes pending) NoReturnAwaited
  PendingLine _ _ NoReturnAwaited -> pending

-- | Note that the byte just read is a carriage return.
awaitReturn :: PendingLine -> PendingLine
awaitReturn (PendingLine before fromCursor _) = PendingLine before fromCursor ReturnAwaited

-- | The whole line, cursor or not.
lineBytes :: PendingLine -> BS.ByteString
lineBytes (PendingLine before fromCursor _) = BS.concat (reverse (fromCursor : before))

-- | The line as a line feed ends it: the bytes left of the cursor.
leftOfCursor :: PendingLine -> BS.ByteString
leftOfCursor (PendingLine before _ _) = BS.concat (reverse before)

-- ---------------------------------------------------------------------------
-- Streaming
-- ---------------------------------------------------------------------------

-- | A pipe to hand a builder as both its standard output and its
-- standard error, or the sandbox helper as its standard error, which the
-- helper makes the builder's output on Linux and copies a pipe of the
-- builder's to on macOS ('Nix.Builder.Sandbox.Spawn.runHelper'), as
-- @(read end, write end)@.
--
-- One channel keeps the order the builder wrote in.  Upstream's channel
-- is a pseudoterminal: the builder's standard error is its slave side,
-- and standard output is a copy of it (@openSlave@ in
-- local-derivation-goal.cc and @commonChildInit@ in child.cc at
-- 2.24.9).  A pipe is the channel "System.Process" offers on both
-- platforms, and what a builder can tell apart is @isatty@, which
-- upstream's terminal answers yes: a program that line-buffers or
-- colours its output only on a terminal block-buffers and stays plain
-- here.
--
-- Neither end is inherited by a program this process starts
-- ('closeOnExec'), so the builder holds the pipe only as its standard
-- output and standard error, as upstream's child holds it once it closes
-- every other descriptor: a daemon that closes those lets the build finish.  A
-- process another thread spawned between the pipe's creation and the
-- flags being set would still inherit it; nova-nix runs one build at a
-- time.
openLogPipe :: IO (Handle, Handle)
openLogPipe = do
  ends@(readEnd, writeEnd) <- Proc.createPipe
  (closeOnExec readEnd *> closeOnExec writeEnd)
    `onException` (hClose readEnd *> hClose writeEnd)
  pure ends

-- | Keep a handle from the programs this process starts; one given it as a
-- standard stream still gets a copy made for its start.
closeOnExec :: Handle -> IO ()

#if defined(mingw32_HOST_OS)

closeOnExec end = withHandleToHANDLE end $ \handle ->
  failIfFalse_ "SetHandleInformation" (c_SetHandleInformation handle handleFlagInherit 0)

-- | @HANDLE_FLAG_INHERIT@, the flag of a handle a program started with
-- its handles inherited has.
handleFlagInherit :: DWORD
handleFlagInherit = 1

-- | Set the flags of a handle that the mask names to the values given.
foreign import ccall unsafe "windows.h SetHandleInformation"
  c_SetHandleInformation :: HANDLE -> DWORD -> DWORD -> IO BOOL

#else

closeOnExec end = do
  fd <- handleToFd end
  setFdOption (Fd (fdFD fd)) CloseOnExec True

#endif

-- | When the clocks of a builder's limits start.
data ClocksStart
  = -- | As the copy of its log starts, once its process has.
    StartWithCopy
  | -- | As the copy reads the line that says its sandbox is set up
    -- ('sandboxReadyLine'), which the sandbox helper writes just before the
    -- builder runs, and which goes no further.  Until then no limit holds
    -- it, and the lines the log holds are the helper's of the setup, which
    -- go no further either ('SandboxSetup'), but for @pasta@'s own, which
    -- are handed on then ('pastaLine').
    StartWhenReady

-- | How the copy of a builder's log comes to the builder's end.
data BuilderEnd a
  = -- | The builder has ended once its log has, and the value given is
    -- answered; the caller reaps it, as upstream's worker reaps a builder
    -- once its log has ended.
    EndsWithLog !a
  | -- | The builder has ended once the action given returns, which it does
    -- once the builder has been ended.  It is waited for from the start,
    -- and held to the limits again once the line left pending at the
    -- log's end has been handed on.
    AwaitedBy !(IO a)

-- | Hand a builder's output to the logger a line at a time as each line
-- completes ('deliverLine'), until every holder of the pipe's write end
-- has closed it, then the line left pending, if it holds any bytes, and
-- answer the builder's end ('BuilderEnd') and what the log said of its
-- sandbox; or end the builder, by the action given, once it runs past one
-- of the limits given, and answer the limit it ran past.
--
-- The clocks start as the caller says ('ClocksStart'): as the copy does,
-- once the builder's process has started, when there is no sandbox to set
-- up, or, for a builder the sandbox helper runs, once the helper has set
-- the sandbox up, as upstream's worker starts them once its child has.
-- The logger is told that the builder runs then ('logBuilderRuns'), before
-- it is handed any line.
-- Until then what the log holds is no output of the builder's: its lines
-- are kept, those of @pasta@'s own to be handed on once the clocks start
-- ('pastaLine'), and a line left pending at the log's end is dropped, as
-- upstream's read of a line drops it, so a log that ends first answers the
-- lines ('SetupUnfinished').  A read that holds bytes is output at the
-- moment it returns, and the builder's silence is held from then until the
-- copy has handed on what it read and finds nothing more to read, when it
-- counts from that output ("Nix.Builder.Timeout"), as upstream's worker
-- counts it.  The limits are looked at once more at the moment the log
-- ends, as upstream's worker looks at them as it wakes to the end, and not
-- while the copy hands on the line left pending; a builder awaited by an
-- action is held to them again once that line has been handed on, until the
-- action returns.  Upstream reads no more of a builder's log once its limit
-- has passed, and what the copy reads from then on reaches no logger.
--
-- The output is read to its end, so the builder never blocks on a full
-- pipe.  The copy runs on a thread of its own, masked but where it reads,
-- and this one waits for it and watches the clocks.  A limit ends the
-- builder first, so a read that no exception reaches, as a pipe's on
-- Windows, ends with the builder's end of the pipe, and a builder, or a
-- helper, that writes as it ends is not held up by a full pipe, which the
-- copy drains meanwhile; then it lets the copy finish handing on the lines
-- it is handing on, so a daemon's client, whose connection goes on, is
-- never sent part of one, a wait an exception ends; then it ends the copy.
-- An exception to this thread, an interrupt or a daemon's shutdown among
-- them, first stops the copy handing lines on, even in the middle of one,
-- so that the copy drains the pipe while the builder is ended, and then
-- ends the copy.  A line is stopped where the logger blocks in Haskell, on
-- a lock or a connection; a write the system blocks in a foreign call, as
-- one too long to go at once to a pipe that blocks and is not read, is
-- waited for, as upstream's worker waits for it.  A failure of the copy
-- itself, or of the action that awaits the builder, ends the builder and
-- goes up.  Only once the copy has ended, and the action that awaits the
-- builder has returned, does this return or an exception go up.
streamBuildLog :: BuildTimeouts -> ClocksStart -> IO () -> BuilderEnd a -> Handle -> Logger -> IO (Either TimedOut (a, SandboxSetup))
streamBuildLog limits clocksStart endBuilder builderEnd fromBuilder logger = do
  now <- getMonotonicTimeNSec
  let clocks = case clocksStart of
        StartWithCopy -> StartedAt now
        StartWhenReady -> SettingUp Seq.empty
  copy <- Copy <$> newTVarIO False <*> newTVarIO False <*> newTVarIO clocks <*> newTVarIO (SilentSince now) <*> newEmptyTMVarIO <*> newEmptyTMVarIO
  mask $ \restore -> do
    builderEnded <- case builderEnd of
      EndsWithLog value -> pure (pure (Right value))
      AwaitedBy await -> awaitedApart await
    copier <- forkIOWithUnmask $ \unmask ->
      try (copyBuildLog (unmask (BS.hGetSome fromBuilder readSize)) (bytesWaiting fromBuilder) copy logger) >>= atomically . putTMVar (copyEnded copy)
    let endCopy = killThread copier *> atomically (readTMVar (copyEnded copy))
        joinBuilder = atomically builderEnded
        -- Stop at once: whatever line the copy is handing on is cut.
        stopNow = uninterruptibleMask_ $ do
          handing <- atomically (writeTVar (copyStopping copy) True *> readTVar (copyHanding copy))
          when handing (throwTo copier HandingStopped)
          endBuilder `finally` (void endCopy `finally` void joinBuilder)
        failed failure = stopNow *> throwIO failure
        pastLimit timedOut = do
          atomically (writeTVar (copyStopping copy) True)
          (uninterruptibleMask_ endBuilder *> restore (atomically (handedOn copy `orElse` void (readTMVar (copyEnded copy))))) `onException` stopNow
          uninterruptibleMask_ $ do
            copied <- endCopy
            ended <- joinBuilder
            copyFailure copied
            either throwIO (const (pure ())) ended
          pure (Left timedOut)
        watching awaited = restore (watchClocks limits (copyClocks copy) (copySilence copy) awaited) `onException` stopNow
    logEnd <- watching ((Right <$> ((,) <$> readTMVar (copyLogEnded copy) <*> readTVar (copyClocks copy))) `orElse` (Left <$> copyFailed copy))
    case logEnd of
      LimitPassed timedOut -> pastLimit timedOut
      Ended (Left failure) -> failed failure
      Ended (Right ((endedAt, silence), clocksAtEnd)) -> case watchStarted limits (clocksStarted clocksAtEnd) silence endedAt of
        PastLimit timedOut -> pastLimit timedOut
        _ ->
          restore (atomically (readTMVar (copyEnded copy))) `onException` stopNow >>= \case
            Left failure -> failed failure
            Right () -> case builderEnd of
              EndsWithLog value -> pure (Right (value, sandboxSetup clocksAtEnd))
              AwaitedBy _ ->
                watching builderEnded >>= \case
                  Ended (Right value) -> pure (Right (value, sandboxSetup clocksAtEnd))
                  Ended (Left failure) -> failed failure
                  LimitPassed timedOut -> pastLimit timedOut

-- | Run an action on a thread of its own, unmasked, and answer how it
-- ended once it has.
awaitedApart :: IO a -> IO (STM (Either SomeException a))
awaitedApart action = do
  awaited <- newEmptyTMVarIO
  _ <- forkIOWithUnmask $ \unmask -> try (unmask action) >>= atomically . putTMVar awaited
  pure (readTMVar awaited)

-- | What the copy of a builder's log shares with the thread that watches
-- it.
data Copy = Copy
  { -- | Set once the builder is being stopped, from when on the copy
    -- starts handing on no more lines, and drains what it reads.
    copyStopping :: !(TVar Bool),
    -- | Whether the copy is handing lines on.
    copyHanding :: !(TVar Bool),
    -- | Whether the clocks have started, and the setup's lines until then.
    copyClocks :: !(TVar Clocks),
    copySilence :: !(TVar Silence),
    -- | The moment the log ended, and the builder's silence then.
    copyLogEnded :: !(TMVar (Word64, Silence)),
    -- | How the copy ended.
    copyEnded :: !(TMVar (Either SomeException ()))
  }

-- | The clocks of a builder's limits: started at a moment, or not yet, its
-- sandbox being set up, with the lines its log has held meanwhile.
data Clocks
  = StartedAt !Word64
  | SettingUp !(Seq BS.ByteString)

-- | When the clocks started, once they have.
clocksStarted :: Clocks -> Maybe Word64
clocksStarted = \case
  StartedAt at -> Just at
  SettingUp _ -> Nothing

-- | What the clocks say of a builder's sandbox at the log's end: set up
-- once they have started.
sandboxSetup :: Clocks -> SandboxSetup
sandboxSetup = \case
  StartedAt _ -> SandboxReady
  SettingUp written -> SetupUnfinished (toList written)

-- | Thrown to the copy to cut the lines it is handing on, when a build is
-- stopped at once.
data HandingStopped = HandingStopped
  deriving (Show)

instance Exception HandingStopped where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

-- | How a wait for a builder ended: what it waited for came, or the
-- builder ran past a limit.
data Watched r
  = Ended !r
  | LimitPassed !TimedOut

-- | Wait for what the transaction given waits for, given the limits, when
-- the clocks started, once they have, and the builder's silence, looking
-- at the limits again each time one could have been reached
-- ('watchBuilder'), each time a held silence is let go and as the clocks
-- start.  What has come by the time the limits are looked at ends the
-- wait, as upstream's worker handles what it read before it looks at the
-- clocks.
watchClocks :: BuildTimeouts -> TVar Clocks -> TVar Silence -> STM r -> IO (Watched r)
watchClocks limits clocks silence awaited = go
  where
    go = do
      now <- getMonotonicTimeNSec
      (started, seen, done) <- atomically ((,,) . clocksStarted <$> readTVar clocks <*> readTVar silence <*> ((Just <$> awaited) `orElse` pure Nothing))
      let letGo = case seen of
            SilenceHeld _ ->
              readTVar silence >>= \case
                SilenceHeld _ -> retry
                SilentSince _ -> pure ()
            SilentSince _ -> retry
          starting = case started of
            Nothing -> readTVar clocks >>= check . isJust . clocksStarted
            Just _ -> retry
          waited = atomically ((Just <$> awaited) `orElse` (Nothing <$ (letGo `orElse` starting)))
      case (done, watchStarted limits started seen now) of
        (Just result, _) -> pure (Ended result)
        (Nothing, PastLimit timedOut) -> pure (LimitPassed timedOut)
        (Nothing, Unlimited) -> waited >>= maybe go (pure . Ended)
        (Nothing, WithinUntil deadline) -> timeout (microsUntil now deadline) waited >>= maybe go (maybe go (pure . Ended))

-- | What the limits make of a builder ('watchBuilder'), given when its
-- clocks started, if they have: none holds one whose clocks have not.
watchStarted :: BuildTimeouts -> Maybe Word64 -> Silence -> Word64 -> Watch
watchStarted limits started silence now = maybe Unlimited (\at -> watchBuilder limits at silence now) started

-- | Wait until the copy hands no lines on.
handedOn :: Copy -> STM ()
handedOn copy = readTVar (copyHanding copy) >>= check . not

-- | Wait for the copy to fail; a copy that ends without failing has
-- reached the log's end, which is waited for first.
copyFailed :: Copy -> STM SomeException
copyFailed copy = readTMVar (copyEnded copy) >>= either pure (const retry)

-- | The copy's own failure, raised again for its owner, unless it is the
-- kill that ended it.
copyFailure :: Either SomeException () -> IO ()
copyFailure = \case
  Left failure | fromException failure /= Just ThreadKilled -> throwIO failure
  _ -> pure ()

-- | Whether a builder has written bytes the copy has still to read: none
-- once its log has ended.  On Windows the answer is the one GHC's MIO
-- manager gives, the threaded runtime's default there, which nova-nix's
-- programs take no runtime option to change: the native manager's check
-- answers that nothing waits in a pipe whatever does, which would count
-- the silence again after every line handed on.
bytesWaiting :: Handle -> IO Bool
bytesWaiting fromBuilder = hReady fromBuilder `catch` \failure -> if isEOFError failure then pure False else throwIO failure

-- | The microseconds from a moment to a later one, each in nanoseconds,
-- rounded up, so a wait for them never ends before the later one, and
-- held to what a wait can take; a wait that ends short of the moment is
-- followed by another.
microsUntil :: Word64 -> Integer -> Int
microsUntil now later = fromInteger (min (toInteger (maxBound :: Int)) (negate (negate (later - toInteger now) `div` nanosPerMicro)))
  where
    nanosPerMicro = 1000

-- | Copy a builder's log, read through the first action given, to the
-- logger.  Each read that holds bytes is the builder's output, whose
-- silence is held while the copy hands on the lines it completes and let
-- go once the second action finds nothing more to read.  Until the clocks
-- have started the lines are kept rather than handed on, and the read that
-- completes 'sandboxReadyLine' starts them; that line goes no further, and
-- of those kept only @pasta@'s do ('pastaLine').  At the log's end the
-- moment and the silence are given to the watcher, before the line left
-- pending is handed on, if the clocks have started.  Once the builder is
-- being stopped, what is read is drained and goes no further, and no line
-- is started; a t'HandingStopped' thrown to the copy cuts the lines being
-- handed on.  As the clocks start, that the builder runs is handed on as a
-- line is, ahead of the first.
copyBuildLog :: IO BS.ByteString -> IO Bool -> Copy -> Logger -> IO ()
copyBuildLog readChunk moreWaiting copy logger = do
  begun <- atomically $ unlessStopping $ do
    started <- clocksStarted <$> readTVar (copyClocks copy)
    started <$ for_ started (writeTVar (copySilence copy) . SilenceHeld)
  for_ begun (handOver . traverse_ (const (logBuilderRuns logger)))
  go emptyPendingLine
  where
    go pending = do
      chunk <- readUncut
      now <- getMonotonicTimeNSec
      if BS.null chunk
        then do
          clocks <- atomically $ unlessStopping $ do
            modifyTVar' (copySilence copy) releasedSilence
            silence <- readTVar (copySilence copy)
            putTMVar (copyLogEnded copy) (now, silence)
            readTVar (copyClocks copy)
          case clocks of
            Just (StartedAt _) -> handing (handOn (toList (endBuildLog pending)))
            _ -> pure ()
        else do
          let (complete, rest) = feedBuildLog pending chunk
          handed <- atomically $ unlessStopping $ do
            writeTVar (copySilence copy) (SilenceHeld now)
            clocks <- readTVar (copyClocks copy)
            case clocks of
              StartedAt _ -> pure (handOn complete)
              SettingUp held -> case break (== sandboxReadyLine) complete of
                (setup, _ : after) -> (logBuilderRuns logger *> handOn (filter pastaLine (toList held <> setup) <> after)) <$ writeTVar (copyClocks copy) (StartedAt now)
                (setup, []) -> pure () <$ writeTVar (copyClocks copy) (SettingUp (held <> Seq.fromList setup))
          case handed of
            Nothing -> go pending
            Just reports -> handOver reports *> go rest
    -- Start handing on, after what is given, unless the builder is being
    -- stopped.
    unlessStopping start = do
      stopped <- readTVar (copyStopping copy)
      if stopped then pure Nothing else Just <$> (writeTVar (copyHanding copy) True *> start)
    readUncut = readChunk `catch` \HandingStopped -> readUncut
    handing reports = reports `catch` \HandingStopped -> pure ()
    -- Hand on, and then look at the builder's silence again, unless it
    -- wrote meanwhile.
    handOver reports = do
      handing reports
      waiting <- moreWaiting
      atomically $ do
        writeTVar (copyHanding copy) False
        unless waiting (modifyTVar' (copySilence copy) releasedSilence)
    handOn = traverse_ (deliverLine logger)

-- | How much builder output one read takes at most.  The lines written
-- do not depend on it.
readSize :: Int
readSize = 65536

-- | Hand bytes a builder wrote to the logger as 'streamBuildLog' hands
-- the output of one that ends where they do: that it ran, each line they
-- complete, by the line discipline, then the line left pending if it holds
-- any bytes.
logOutput :: Logger -> BS.ByteString -> IO ()
logOutput logger output = do
  logBuilderRuns logger
  let (complete, pending) = feedBuildLog emptyPendingLine output
  for_ complete (deliverLine logger)
  for_ (endBuildLog pending) (deliverLine logger)

-- | Hand the logger a line a builder wrote as upstream's build log takes
-- it: a line of the build log ('logBuildLine'), unless it is a JSON log
-- message upstream takes, which the logger is given the message of, if it
-- shows one.  A line that begins as a message and is not one upstream takes
-- is reported first and is then a line of the build log.
deliverLine :: Logger -> BS.ByteString -> IO ()
deliverLine logger line = case classifyBuilderLine line of
  OutputLine -> logBuildLine logger line
  RefusedMessage level report -> logAt logger level report *> logBuildLine logger line
  HandledMessage shown -> for_ shown (uncurry (logAt logger))

-- ---------------------------------------------------------------------------
-- The tail of a build log
-- ---------------------------------------------------------------------------

-- | How many of the last lines of a failed build's log its report shows
-- unless @log-lines@ says otherwise: upstream's default.
defaultLogLines :: Word64
defaultLogLines = 25

-- | A logger that also keeps the last lines a builder writes through it,
-- as many as the limit says, and an action that reads the lines kept so
-- far, oldest first.  Each line is kept as the logger is given it,
-- unfiltered, and goes on to the logger it wraps.
withLogTail :: Word64 -> Logger -> IO (Logger, IO [BS.ByteString])
withLogTail limit logger = do
  kept <- newIORef Seq.empty
  let keep line = atomicModifyIORef' kept (\earlier -> (keepLast limit line earlier, ()))
  pure (logger {logBuildLine = \line -> keep line *> logBuildLine logger line}, toList <$> readIORef kept)

-- | A sequence with an element added at its end and then cut at its front
-- to hold no more than the limit, which a sequence's length cannot pass:
-- a limit above what an @Int@ counts keeps every element.
keepLast :: Word64 -> a -> Seq a -> Seq a
keepLast limit line earlier = Seq.drop (Seq.length earlier + 1 - held) (earlier |> line)
  where
    held = fromIntegral (min limit (fromIntegral (maxBound :: Int)))

-- ---------------------------------------------------------------------------
-- What a builtin throws
-- ---------------------------------------------------------------------------

-- | The status upstream's builder process exits with after it writes an
-- error to the build log: a builtin that throws, or a program it cannot
-- execute.
childErrorStatus :: Int
childErrorStatus = 1

-- | What upstream's builder process writes to its standard error when a
-- builtin throws a plain error with this message: the error's text, which
-- begins with a red @error:@ and is indented under it where the message
-- has more lines ('indentedUnder'), then a line feed.  The text is a C
-- string, so it ends at its first NUL.
errorOutput :: BS.ByteString -> BS.ByteString
errorOutput message = BS.takeWhile (/= nul) (indentedUnder errorLead message) <> "\n"
  where
    nul = 0

-- | What upstream's builder process writes to the build log when the
-- program it is to execute, given by its path, cannot be: an error that
-- names the program and the system's text for why, given the @errno@, each
-- in magenta as an error shows its arguments.
execFailureOutput :: BS.ByteString -> Int -> BS.ByteString
execFailureOutput program errno =
  errorOutput ("executing '" <> messageArgument program <> "': " <> messageArgument (TE.encodeUtf8 (errnoDescription errno)))

-- | An argument of an upstream error message as the message formats it:
-- in magenta.
messageArgument :: BS.ByteString -> BS.ByteString
messageArgument argument = TE.encodeUtf8 ansiMagenta <> argument <> TE.encodeUtf8 ansiNormal

-- | What starts an error's first line: the word @error@, in red, and a
-- space.
errorLead :: BS.ByteString
errorLead = TE.encodeUtf8 (ansiRed <> "error:" <> ansiNormal <> " ")
