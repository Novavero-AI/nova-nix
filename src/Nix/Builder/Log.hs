{-# LANGUAGE CPP #-}

-- | A builder's output, on its way to the build log.
--
-- Upstream gives the builder one channel for its standard output and
-- standard error, so what it wrote arrives in the order it wrote it,
-- and hands its logger each line as the line completes.  The line
-- discipline is pure ('feedBuildLog', 'endBuildLog'); the pipe and the
-- copy loop are the IO around it, and the logger ("Nix.Logger") decides
-- where a line goes.  A builtin runs in this process and writes no pipe:
-- what upstream's builder process would write when it throws is made
-- here ('errorOutput') and handed to the logger the same way
-- ('logOutput'), as is what a program's process writes when it cannot be
-- executed ('execFailureOutput').  A line that is a JSON log message
-- ("Nix.Builder.LogMessage") is not one of the build log: the logger is
-- given what it shows, and the line goes no further.
module Nix.Builder.Log
  ( -- * Line discipline
    PendingLine,
    emptyPendingLine,
    feedBuildLog,
    endBuildLog,

    -- * Streaming
    openLogPipe,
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

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Foldable (for_, toList)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Nix.Builder.LogMessage (BuilderLine (..), classifyBuilderLine)
import Nix.Builder.Sandbox (errnoDescription)
import Nix.Logger (Logger (..), ansiMagenta, ansiNormal, ansiRed, indentedUnder)
import qualified System.Process as Proc

#if defined(mingw32_HOST_OS)

import System.IO (Handle)

#else

import Control.Exception (onException)
import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import System.IO (Handle, hClose)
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
-- On POSIX both ends are close-on-exec, so the builder holds the pipe
-- only as its standard output and standard error, as upstream's child
-- does after @closeMostFDs@: a daemon that closes those lets the build
-- finish.  A process another thread spawned between the pipe's creation
-- and the flags being set would still inherit it; nova-nix runs one
-- build at a time.  On Windows the ends stay inheritable, so a process
-- spawned while the pipe is open inherits them.  With one build at a
-- time that is the builder's own tree, which the job object the build
-- runs in already holds it open for until the tree exits.
openLogPipe :: IO (Handle, Handle)

#if defined(mingw32_HOST_OS)

openLogPipe = Proc.createPipe

#else

openLogPipe = do
  ends@(readEnd, writeEnd) <- Proc.createPipe
  (closeOnExec readEnd *> closeOnExec writeEnd)
    `onException` (hClose readEnd *> hClose writeEnd)
  pure ends
  where
    closeOnExec end = do
      fd <- handleToFd end
      setFdOption (Fd (fdFD fd)) CloseOnExec True

#endif

-- | Hand a builder's output to the logger a line at a time as each line
-- completes ('deliverLine'), until every holder of the pipe's write end
-- has closed it, then the line left pending, if it holds any bytes.
--
-- The output is read to its end, so the builder never blocks on a full
-- pipe.
streamBuildLog :: Handle -> Logger -> IO ()
streamBuildLog fromBuilder logger = go emptyPendingLine
  where
    go pending = do
      chunk <- BS.hGetSome fromBuilder readSize
      if BS.null chunk
        then for_ (endBuildLog pending) (deliverLine logger)
        else do
          let (complete, rest) = feedBuildLog pending chunk
          for_ complete (deliverLine logger)
          go rest

-- | How much builder output one read takes at most.  The lines written
-- do not depend on it.
readSize :: Int
readSize = 65536

-- | Hand bytes a builder wrote to the logger as 'streamBuildLog' hands
-- the output of one that ends where they do: each line they complete, by
-- the line discipline, then the line left pending if it holds any bytes.
logOutput :: Logger -> BS.ByteString -> IO ()
logOutput logger output = do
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
