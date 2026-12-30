{-# LANGUAGE TupleSections #-}

-- | How the checks of a flake are built, over derivations made up for it
-- ("Nix.Flake.Check.Build").
module Test.FlakeBuild
  ( testFlakeBuild,
  )
where

import Control.Monad.State.Strict (State, modify', runState)
import Data.Bifunctor (first, second)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Flake.Check.Build (AfterFailure (..), Builder (..), buildEach, failedBuilds)
import Nix.Store.Path (StorePath, defaultStoreDir, parseStorePath)
import Test.Harness (assertEqual, quickly, runTest, runTestM)
import Test.QuickCheck ((.&&.), (===))
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Derivations
-- ---------------------------------------------------------------------------

-- | The path of a derivation of a name, its hash made of a number.
derivation :: Int -> Text -> Maybe StorePath
derivation number name =
  parseStorePath defaultStoreDir ("/nix/store/" <> T.justifyRight 32 '0' (T.pack (show number)) <> "-" <> name <> ".drv")

-- | Derivations with those each needs, and which of them do not build.
data Graph = Graph
  { needs :: !(Map StorePath (Set StorePath)),
    broken :: !(Set StorePath)
  }
  deriving (Show)

-- | A graph where a derivation needs only some that were made before it, so
-- that none needs itself.
genGraph :: QC.Gen Graph
genGraph = do
  size <- QC.chooseInt (0, 12)
  names <- QC.vectorOf size (QC.elements ["a", "b", "c"])
  let made = mapMaybe (uncurry derivation) (zip [0 ..] names)
  needed <- traverse (\(before, _) -> Set.fromList <$> QC.sublistOf (take before made)) (zip [0 ..] made)
  Graph (Map.fromList (zip made needed)) . Set.fromList <$> QC.sublistOf made

-- | A graph with the derivations asked for: every one that no other needs, so
-- that each is needed for one that is asked for, and some of the others.
genAsked :: QC.Gen (Set StorePath, Graph)
genAsked = do
  graph <- genGraph
  others <- QC.sublistOf (Map.keys (needs graph))
  pure (Map.keysSet (needs graph) `Set.difference` Set.unions (Map.elems (needs graph)) <> Set.fromList others, graph)

-- | What a derivation needs.
neededBy :: Graph -> StorePath -> Set StorePath
neededBy graph drvPath = Map.findWithDefault Set.empty drvPath (needs graph)

-- | What became of a graph: what failed of all it holds or of those asked
-- for, as nothing for a builder that failed and as how many inputs did for
-- one that was not run; the derivations whose builder ran, the first first;
-- and the failures that were said at once.
data Outcome = Outcome
  { failed :: !(Map StorePath (Maybe Int)),
    order :: ![StorePath],
    said :: ![Maybe Int]
  }
  deriving (Eq, Show)

-- | Build a graph for the derivations asked for.
builtFor :: AfterFailure -> Set StorePath -> Graph -> Outcome
builtFor after asked graph = Outcome failures (reverse ran) (reverse told)
  where
    (failures, (ran, told)) = runState (buildEach after builder asked (needs graph)) ([], [])
    builder :: Builder (State ([StorePath], [Maybe Int])) (Maybe Int)
    builder =
      Builder
        { buildOne = \drvPath -> (if drvPath `Set.member` broken graph then Left Nothing else Right ()) <$ modify' (first (drvPath :)),
          inputsFailed = \_ lost -> pure (Just lost),
          sayFailed = \failure -> modify' (second (failure :))
        }

-- | Build a graph for all it holds.
built :: AfterFailure -> Graph -> Outcome
built after graph = builtFor after (Map.keysSet (needs graph)) graph

-- ---------------------------------------------------------------------------
-- Tests
-- ---------------------------------------------------------------------------

testFlakeBuild :: IO [Bool]
testFlakeBuild = do
  putStrLn "flake-build"
  let holds label property = runTestM label (quickly (QC.forAll genGraph property))
  sequence
    [ holds "a derivation is built once, after all it needs, none of which failed" $ \graph ->
        let run = built BuildTheRest graph
            ready (drvPath, before) = neededBy graph drvPath `Set.isSubsetOf` Set.difference (Set.fromList (take before (order run))) (Map.keysSet (failed run))
         in QC.counterexample (show run) (all ready (zip (order run) [0 ..]) && Set.size (Set.fromList (order run)) == length (order run)),
      holds "a build that goes on builds all but what needs one that failed" $ \graph ->
        let run = built BuildTheRest graph
         in Map.keysSet (needs graph) === Set.fromList (order run) <> Map.keysSet (Map.filter (/= Nothing) (failed run)),
      holds "one that is not built says how many of what it needs failed" $ \graph ->
        let run = built BuildTheRest graph
            lost drvPath = Set.size (neededBy graph drvPath `Set.intersection` Map.keysSet (failed run))
            expected drvPath
              | lost drvPath > 0 = Just (Just (lost drvPath))
              | drvPath `Set.member` broken graph = Just Nothing
              | otherwise = Nothing
         in failed run === Map.mapMaybeWithKey (\drvPath _ -> expected drvPath) (needs graph),
      holds "a build that goes on says at once what failed of what others need" $ \graph ->
        let run = built BuildTheRest graph
         in length (said run) === Set.size (Set.unions (Map.elems (needs graph)) `Set.intersection` Map.keysSet (failed run)),
      holds "a build that stops builds nothing after the first that fails, and says nothing of it at once" $ \graph ->
        let run = built StopBuilding graph
            (before, after) = break (`Set.member` broken graph) (order run)
         in Map.keys (failed run) === after .&&. said run === [] .&&. length after <= 1 .&&. QC.property (not (null after) || length before == Map.size (needs graph)),
      runTestM "a build that goes on gives the failures of what was asked for alone" . quickly . QC.forAll genAsked $ \(asked, graph) ->
        failed (builtFor BuildTheRest asked graph) === Map.restrictKeys (failed (built BuildTheRest graph)) asked,
      runTestM "a build that stops gives one failure where there is any, of one that was asked for and fails" . quickly . QC.forAll genAsked $ \(asked, graph) ->
        let failing = Map.restrictKeys (failed (built BuildTheRest graph)) asked
            given = Map.keysSet (failed (builtFor StopBuilding asked graph))
         in QC.counterexample (show given) (given `Set.isSubsetOf` Map.keysSet failing) .&&. Set.size given === min 1 (Map.size failing),
      runTest "one that was asked for fails with an input that was not, each failure below it said at once" $
        assertEqual "outcomes" (Just True) $ do
          input <- derivation 0 "c"
          between <- derivation 1 "b"
          check <- derivation 2 "a"
          let graph = Graph (Map.fromList [(input, Set.empty), (between, Set.singleton input), (check, Set.singleton between)]) (Set.singleton input)
              expected = Outcome (Map.singleton check (Just 1)) [input] [Nothing, Just 1]
          pure (all (\after -> builtFor after (Set.singleton check) graph == expected) [StopBuilding, BuildTheRest]),
      runTest "of those that can be built, the first by name is" $
        assertEqual "order" (Just [1, 2, 0]) $ do
          made <- traverse (uncurry derivation) [(0, "c"), (1, "a"), (2, "b")]
          traverse (`lookup` zip made [0 :: Int ..]) (order (built BuildTheRest (Graph (Map.fromList (map (,Set.empty) made)) Set.empty))),
      runTest "a failure names each check the derivation is, or the derivation alone"
        $ assertEqual
          "reports"
          ( Just
              [ "failed to build attribute 'checks.s.a', build of '/nix/store/00000000000000000000000000000000-x.drv^*' failed: why",
                "failed to build attribute 'checks.s.b', build of '/nix/store/00000000000000000000000000000000-x.drv^*' failed: why",
                "build of '/nix/store/00000000000000000000000000000001-y.drv^*' failed: other"
              ]
          )
        $ do
          check <- derivation 0 "x"
          input <- derivation 1 "y"
          pure (failedBuilds (Map.singleton check ("checks.s.a" :| ["checks.s.b"])) (Map.fromList [(input, "other"), (check, "why")]))
    ]
