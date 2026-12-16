{-# LANGUAGE LambdaCase #-}

-- | The daemon's gate on its store: the one place the requests of its
-- connections that write and a collection agree on who may touch the
-- store when.
--
-- A collection removes trees and rows that nothing it can see keeps
-- alive, which is only sound while no request is writing a path that
-- nothing roots yet: a build's output, a staging directory, a path an
-- upload is making.  The file lock a collector takes ("Nix.Store.GC")
-- excludes other processes but not the connections of the daemon doing
-- the collecting, which share its one handle, so the daemon holds each
-- request that writes, or that holds a store file open while it reads,
-- to this gate for as long as the request runs, an upload for as long as
-- it takes to arrive, and a collection holds the gate alone.  A request
-- that only queries does not take the gate ("Nix.Daemon.LocalStore").
--
-- The gate is a readers and writer lock with the readers preferred, as the
-- file lock is: a collection waits until no write holds the gate, and is
-- admitted in the same transaction that sees none; a write that arrives
-- while a collection waits is admitted, and is held back only while a
-- collection runs.  Every hold is released on every exit, asynchronous
-- exceptions included, and the hold of an upload, which is one request
-- whose chunks arrive over time, is an action that releases it once,
-- however often it is run.
module Nix.Daemon.Gate
  ( Gate,
    newGate,
    withShared,
    acquireShared,
    withExclusive,
  )
where

import Control.Concurrent.STM (TVar, atomically, check, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (bracket, bracket_, mask_)
import Control.Monad (unless)

-- | Who holds the gate: some number of writes, which may be none, or one
-- collection, alone.
data GateState
  = Writes !Int
  | Collecting

-- | A gate that nothing holds, made by 'newGate'.
newtype Gate = Gate (TVar GateState)

-- | A gate that nothing holds.
newGate :: IO Gate
newGate = Gate <$> newTVarIO (Writes 0)

-- | Run a write holding the gate, waiting while a collection runs.
withShared :: Gate -> IO a -> IO a
withShared gate act = bracket (acquireShared gate) id (const act)

-- | Hold the gate for a write, waiting while a collection runs, and
-- answer the action that releases the hold, which is safe to run more
-- than once and from another thread than the one that took it.  Whoever
-- takes the hold must arrange for the release to run on every exit.
acquireShared :: Gate -> IO (IO ())
acquireShared (Gate var) = mask_ $ do
  released <- newTVarIO False
  atomically $ do
    state <- readTVar var
    case state of
      Collecting -> retry
      Writes held -> writeTVar var (Writes (held + 1))
  pure $
    atomically $ do
      done <- readTVar released
      unless done $ do
        writeTVar released True
        modifyTVar' var leave
  where
    -- A hold is only ever released from a state some write holds, never
    -- while a collection does, so there is no write to give up then.
    leave = \case
      Writes held -> Writes (held - 1)
      Collecting -> Collecting

-- | Run a collection holding the gate alone: it waits until no write and
-- no other collection holds it.  The notice runs once, before the wait,
-- when the gate is not free.
withExclusive :: Gate -> IO () -> IO a -> IO a
withExclusive (Gate var) waiting = bracket_ acquire release
  where
    acquire = do
      free <- atomically claim
      unless free $ do
        waiting
        atomically (claim >>= check)
    release = atomically (writeTVar var (Writes 0))
    -- Take the gate if nothing holds it, and say whether it was taken.
    claim = do
      state <- readTVar var
      case state of
        Writes 0 -> True <$ writeTVar var Collecting
        _ -> pure False
