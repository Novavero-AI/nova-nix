-- | Tests of the fetches made side by side before a realisation, over a fake
-- cache and store.
module Test.Ahead
  ( testAhead,
  )
where

import Control.Concurrent (ThreadId, throwTo, yield)
import Control.Concurrent.Async (async, asyncThreadId, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar, takeMVar)
import Control.Exception (AsyncException (UserInterrupt), bracket_, finally, throwIO, try)
import Control.Monad (unless, void, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Word (Word32)
import GHC.Conc (STM, TVar, ThreadStatus (ThreadRunning), atomically, newTVarIO, readTVar, readTVarIO, retry, threadStatus, writeTVar)
import qualified Nix.Realise as Realise
import Nix.Realise.Ahead (Attempt (..), fetchAhead, fetchesOf)
import Nix.Store.Path.Internal (StorePath (..))
import Test.Harness (TestResult (..), assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | What a fake cache answers about each path, and how a fetch of it ends.
type Cache = Map StorePath (Realise.Offer StorePath, Realise.FetchOutcome)

-- | Substitute paths from a fake cache once what is planned has been fetched
-- ahead on this many threads, none for 0, but for the paths whose locks are
-- held: the outcome, the paths valid after, those whose fetch ahead began
-- before a path it references was valid, and whether the fetches ahead said
-- which paths they brought.
substituted :: Cache -> Set StorePath -> [StorePath] -> Word32 -> IO (Realise.ClosureOutcome, Set StorePath, [StorePath], Bool)
substituted cache locked wanted jobs = do
  valid <- newIORef Set.empty
  early <- newIORef []
  let isValid path = Set.member path <$> readIORef valid
      offer path = maybe Realise.NotOffered fst (Map.lookup path cache)
      fetch path = do
        yield
        let outcome = maybe (Realise.NotFetched Realise.Gone) snd (Map.lookup path cache)
        when (outcome == Realise.Fetched) (atomicModifyIORef' valid (\paths -> (Set.insert path paths, ())))
        pure outcome
      attempt path
        | Set.member path locked = pure Skipped
        | otherwise = do
            held <- readIORef valid
            unless (all (`Set.member` held) (referenced path)) (atomicModifyIORef' early (\paths -> (path : paths, ())))
            (\outcome -> if outcome == Realise.Fetched then Landed else Failed) <$> fetch path
      referenced path = case offer path of
        Realise.Offered _ references -> filter (/= path) references
        _ -> []
      missing = Realise.MissingEffects {Realise.meValid = isValid, Realise.meDerivation = const (pure (Left "none")), Realise.meOffer = pure . offer, Realise.meSizes = const (0, 0)}
      effects = Realise.SubstEffects {Realise.seValid = isValid, Realise.seReferences = pure . offer, Realise.seNextOffer = \_ _ -> pure Realise.NotOffered, Realise.seFetch = const fetch}
  plan <- Realise.planMissing Realise.HeedAllowSubstitutes missing (map Realise.WantedPath wanted)
  landed <- either (const (pure Set.empty)) (\planned -> fetchAhead jobs (fetchesOf (const []) (fst <$> cache) planned) attempt) plan
  brought <- readIORef valid
  (,,,) <$> Realise.substituteClosure effects wanted <*> readIORef valid <*> readIORef early <*> pure (landed == brought)

-- | A store path named by a letter.
lettered :: Char -> StorePath
lettered letter = StorePath (T.replicate 32 (T.singleton letter)) (T.singleton letter)

-- | A cache of a few paths, each referencing any of those after it and
-- itself, some of which it does not hold, or fails to answer about or to
-- deliver.
genCache :: QC.Gen Cache
genCache = Map.fromList <$> traverse entry (zip [0 ..] "abcdefgh")
  where
    entry (index, letter) = (,) (lettered letter) <$> ((,) <$> offerOf letter (drop index "abcdefgh") <*> QC.frequency [(8, pure Realise.Fetched), (1, pure (Realise.NotFetched Realise.Gone)), (1, pure (Realise.NotFetched Realise.DeliveryFailed))])
    offerOf letter referable = QC.frequency [(20, Realise.Offered (lettered letter) . map lettered <$> QC.sublistOf referable), (1, pure Realise.NotOffered), (1, pure (Realise.QueryFailed (T.singleton letter)))]

testAhead :: IO [Bool]
testAhead = do
  putStrLn "realise/ahead"
  unchanged <-
    QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
      QC.forAll ((,,) <$> genCache <*> (Set.fromList <$> paths) <*> paths) $ \(cache, locked, wanted) -> QC.ioProperty $ do
        (outcome, valid, _, _) <- substituted cache locked wanted 0
        together <- traverse (substituted cache locked wanted) [1, 2, 16]
        let agrees (reached, held, early, told) = reached == outcome && null early && told && (if outcome == Realise.ClosureComplete then held == valid else valid `Set.isSubsetOf` held)
        pure (QC.counterexample (show ((outcome, valid), together)) (all agrees together))
  sequence
    [ runTest "a realisation after fetches side by side ends as it does alone, with the same paths valid where it succeeds and no fewer where it fails, and no fetch begins before what its path references is valid" $
        if QC.isSuccess unchanged then Pass else Fail (T.pack (QC.output unchanged)),
      runTest "an output of a derivation the plan builds is not fetched, and holds back what references it" $
        let offers = Map.fromList [(lettered path, Realise.Offered path (map lettered references)) | (path, references) <- [('b', ""), ('c', "bc"), ('d', "")]]
            plan = Realise.MissingPaths {Realise.mpBuild = Set.singleton (lettered 'a'), Realise.mpSubstitute = Map.keysSet offers, Realise.mpUnknown = Set.empty, Realise.mpDownloadSize = 0, Realise.mpNarSize = 0}
         in assertEqual "fetches" (Map.fromList [(lettered 'c', ('c', Set.singleton (lettered 'b'))), (lettered 'd', ('d', Set.empty))]) (fetchesOf (const [lettered 'b']) offers plan),
      -- Each fetch waits until three have run at once, so a run that stays
      -- under three never ends.
      runTestM "no more fetches run at once than the limit, and as many as it allows do" $ do
        running <- newTVarIO 0
        most <- newTVarIO 0
        let fetch _ = do
              atomically (moved running 1 >>= \now -> readTVar most >>= writeTVar most . max now)
              atomically (readTVar most >>= \reached -> when (reached < 3) retry)
              Landed <$ atomically (moved running (-1))
        void (fetchAhead 3 (free "abcdefgh") fetch)
        assertEqual "the most at once" 3 <$> readTVarIO most,
      -- A fetch that is stopped ends once it is let.
      runTestM "an exception of a fetch, and an interrupt followed by another, go up once no fetch runs" $ do
        running <- newTVarIO 0
        let begun = atomically (readTVar running >>= \now -> when (now < 2) retry)
            fetch hold path
              | path == lettered 'a' = begun *> putMVar hold Landed *> throwIO (userError "disk full")
              | otherwise = bracket_ (atomically (moved running 1)) (readMVar hold *> atomically (moved running (-1))) (readMVar hold)
        released <- newEmptyMVar
        failed <- try (fetchAhead 16 (free "abc") (fetch released))
        afterFailure <- readTVarIO running
        held <- newEmptyMVar
        after <- newEmptyMVar
        run <- async (fetchAhead 16 (free "bc") (fetch held) `finally` (readTVarIO running >>= putMVar after))
        let interrupt = throwTo (asyncThreadId run) UserInterrupt
        begun *> interrupt
        second <- async interrupt
        waitsOrEnded (asyncThreadId second) *> putMVar held Landed *> wait second
        afterInterrupts <- takeMVar after
        pure (assertEqual "the exception, and the fetches running after each" (Left (userError "disk full"), 0, 0) (failed, afterFailure, afterInterrupts))
    ]
  where
    paths = QC.sublistOf (map lettered "abcdefgh")
    free letters = Map.fromList [(lettered letter, (lettered letter, Set.empty)) | letter <- letters]
    waitsOrEnded :: ThreadId -> IO ()
    waitsOrEnded thread = threadStatus thread >>= \status -> when (status == ThreadRunning) (yield *> waitsOrEnded thread)
    moved :: TVar Int -> Int -> STM Int
    moved count by = readTVar count >>= \now -> (now + by) <$ writeTVar count (now + by)
