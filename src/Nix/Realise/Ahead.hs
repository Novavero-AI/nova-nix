-- | What is done side by side before a realisation starts: the questions its
-- plan asks the caches ('sideBySide'), and then the fetches.
--
-- "Nix.Realise" realises one step at a time.  'fetchAhead' first fetches the
-- paths it is planned to substitute, several at once, so that it finds them
-- valid.  A path that does not land is one the realisation asks for as
-- though nothing had tried it, and what became of it is its to say.
--
-- A fetch holds the lock of its own path alone, and begins once what the
-- path references has landed, so all it waits for while it holds one is the
-- database's write lock, whose holder waits for no path, and no two processes
-- wait for each other.
module Nix.Realise.Ahead
  ( Attempt (..),
    fetchesOf,
    fetchAhead,
    sideBySide,
  )
where

import Control.Concurrent (forkIO, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Concurrent.STM (STM, TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import Control.Exception (SomeException, mask_, onException, throwIO, try, uninterruptibleMask_)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', atomicWriteIORef, newIORef, readIORef)
import Data.List (genericTake)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32)
import Nix.Realise (MissingPaths (..), Offer (..))
import Nix.Store.Path (StorePath)

-- | How the one try of a path ended: the path is valid, or was left alone
-- before anything was fetched, or did not arrive.
data Attempt = Landed | Skipped | Failed
  deriving (Eq, Show)

-- | The fetches of a plan, given the outputs of a derivation and what the
-- caches offered: each path's substitute, and the references that are not
-- valid.  An output of a derivation the plan builds is not among the
-- fetches, whatever references it, since it would keep the derivation from
-- being built.
fetchesOf :: (StorePath -> [StorePath]) -> Map StorePath (Offer s) -> MissingPaths -> Map StorePath (s, Set StorePath)
fetchesOf outputsOf offers missing =
  Map.fromList
    [ (path, (substitute, Set.delete path (Set.intersection invalid (Set.fromList references))))
    | (path, Offered substitute references) <- Map.toList (Map.restrictKeys offers (Set.difference (mpSubstitute missing) built))
    ]
  where
    invalid = Set.union (mpSubstitute missing) (mpUnknown missing)
    built = Set.fromList (concatMap outputsOf (Set.toList (mpBuild missing)))

-- | How far the fetches are.
data Progress s = Progress
  { -- | Those that may begin.
    ready :: !(Map StorePath s),
    -- | Those that wait, each with the references that have not landed.
    waiting :: !(Map StorePath (s, Set StorePath)),
    -- | How many are running.
    running :: !Int,
    -- | The paths that have landed.
    landed :: !(Set StorePath)
  }

-- | Try each fetch once, up to this many at once, each once the references
-- given with it have landed, and not where one does not land, and say which
-- landed.  Once one has failed none begins, since the realisation may be
-- about to stop there.  A single fetch has none to run beside, and is left to
-- the realisation.
--
-- An exception of a fetch, or an interrupt of this thread, is raised here
-- once every other fetch has ended or has been stopped.
fetchAhead :: Word32 -> Map StorePath (s, Set StorePath) -> (s -> IO Attempt) -> IO (Set StorePath)
fetchAhead jobs fetches fetch
  | Map.size fetches < 2 = pure Set.empty
  | otherwise = do
      progress <- newTVarIO Progress {ready = Map.map fst free, waiting = held, running = 0, landed = Set.empty}
      onThreads (genericTake jobs (work progress <$ Map.keys fetches))
      landed <$> readTVarIO progress
  where
    (free, held) = Map.partition (Set.null . snd) fetches
    referrers = Map.fromListWith (++) [(reference, [path]) | (path, (_, references)) <- Map.toList fetches, reference <- Set.toList references]
    work progress = atomically (begin progress) >>= maybe (pure ()) (tried progress)
    tried progress (path, substitute) = do
      let end = atomically . modifyTVar' progress . ended (Map.findWithDefault [] path referrers) path
      fetch substitute `onException` end Failed >>= end
      work progress

-- | Run the action on each of these, up to this many at once, begun in the
-- order given.  Once a result is one to stop at none begins, and those begun
-- run to their end.  The results are in the order given and leave out only
-- what comes after the last one begun, so the first of them to stop at is the
-- same whichever action ends first.
--
-- An exception of an action, or an interrupt of this thread, is raised here
-- once every other action has ended or has been stopped.
sideBySide :: Int -> (b -> Bool) -> (a -> IO b) -> [a] -> IO [b]
sideBySide limit stopsAt act items = do
  left <- newIORef (zip [0 :: Int ..] items)
  results <- newIORef Map.empty
  let beginNone = atomicWriteIORef left []
      work = atomicModifyIORef' left next >>= traverse_ run
      run (place, item) = do
        result <- act item `onException` beginNone
        when (stopsAt result) beginNone
        atomicModifyIORef' results (\others -> (Map.insert place result others, ()))
        work
  onThreads (work <$ take limit items)
  Map.elems <$> readIORef results
  where
    next unbegun = case unbegun of
      [] -> ([], Nothing)
      item : rest -> (rest, Just item)

-- | Run each action on a thread of its own until all have ended, then raise
-- the first exception among theirs.  An interrupt of this thread stops them
-- all, and goes up once none runs.
--
-- Nothing cuts that wait short, since a thread left behind would write to a
-- store or a daemon's client that its operation has let go of.  It is for
-- what a stop does not end (a name's resolution, the database's write lock)
-- or sets off (the removal of what was unpacked, a message to the client),
-- and never for a path's lock.  Threads are stopped side by side, so one in
-- such a call holds up no other's stop.
onThreads :: [IO ()] -> IO ()
onThreads actions = mask_ $ do
  threads <- traverse started actions
  let outcomes = traverse snd threads
  heard <- outcomes `onException` uninterruptibleMask_ (mapM_ (forkIO . killThread . fst) threads *> outcomes)
  mapM_ (either (throwIO :: SomeException -> IO ()) pure) heard
  where
    started action = do
      outcome <- newEmptyMVar
      thread <- forkIOWithUnmask (\unmask -> try (unmask action) >>= putMVar outcome)
      pure (thread, readMVar outcome)

-- | Take the next fetch once one may begin, or nothing once none is left
-- that may and none runs that another waits for.
begin :: TVar (Progress s) -> STM (Maybe (StorePath, s))
begin progress = do
  current <- readTVar progress
  case Map.minViewWithKey (ready current) of
    Just (next, others) -> Just next <$ writeTVar progress current {ready = others, running = running current + 1}
    Nothing -> if running current == 0 then pure Nothing else retry

-- | The progress once the fetch of a path, which these paths reference, has
-- ended.
ended :: [StorePath] -> StorePath -> Attempt -> Progress s -> Progress s
ended referrers path attempt progress = case attempt of
  Landed -> foldl' release freed {landed = Set.insert path (landed freed)} referrers
  Skipped -> freed
  Failed -> freed {ready = Map.empty, waiting = Map.empty}
  where
    freed = progress {running = running progress - 1}
    release current referrer = case Map.lookup referrer (waiting current) of
      Just (substitute, references)
        | left <- Set.delete path references, not (Set.null left) -> current {waiting = Map.insert referrer (substitute, left) (waiting current)}
        | otherwise -> current {ready = Map.insert referrer substitute (ready current), waiting = Map.delete referrer (waiting current)}
      Nothing -> current
