{-# LANGUAGE ScopedTypeVariables #-}

-- | Two actions run at once, each on a thread of its own, for a caller
-- that must not wait on one before the other can go on: a daemon client
-- that reads replies while it sends its frames, and a program whose input
-- is written while its output and its errors are read.
module Nix.Concurrent
  ( overlapped,
  )
where

import Control.Concurrent (forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, mask, onException, throwIO, try)
import Control.Monad (void)

-- | Run an action on a thread of its own while another runs on this one,
-- and answer what both answered.  An exception of this thread's action,
-- or an interrupt of this thread, stops the other thread and waits for it
-- to end before it goes up.  An exception of the other thread's action is
-- handed to this thread, which raises it once its own action has ended.
overlapped :: IO a -> IO b -> IO (a, b)
overlapped background foreground = mask $ \restore -> do
  outcome <- newEmptyMVar
  thread <- forkIOWithUnmask (\unmask -> try (unmask background) >>= putMVar outcome)
  let stop = killThread thread *> void (readMVar outcome)
  written <- restore foreground `onException` stop
  heard <- restore (readMVar outcome) `onException` stop
  either (\(err :: SomeException) -> throwIO err) (\value -> pure (value, written)) heard
