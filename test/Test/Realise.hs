{-# LANGUAGE LambdaCase #-}

-- | Tests of realisation and of the dependency graph that orders its
-- builds.
module Test.Realise
  ( testRealise,
    testDepGraph,
  )
where

import Control.Exception (evaluate)
import Control.Monad.State.Strict (State, evalState, get, gets, modify', runState)
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteString as BS
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (Identity (..))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Nix.DependencyGraph as DepGraph
import Nix.Derivation (Derivation (..), DerivationOutput (..), Platform (..))
import qualified Nix.Derivation.Options as Options
import Nix.Json (Json (..), jsonText, jsonTypeName)
import qualified Nix.Realise as Realise
import Nix.Store.Path (StoreDir (..), StorePath, defaultStoreDir, storePathToFilePath)
import Nix.Store.Path.Internal (StorePath (..))
import System.Exit (ExitCode (..))
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, cannotCheckMessage, genJson, pureDepGraph, runTest, runTestM, walkWatchdogMicros)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Tests: Realise
-- ---------------------------------------------------------------------------

-- | What the fake store and caches record, in order.
data RealiseEvent
  = EvQueried StorePath
  | EvQueriedNext StorePath
  | EvFetched StorePath
  | EvBuilt Text
  | EvChecked Text
  deriving (Eq, Show)

-- | A fake store and two caches, asked in order.  A cache entry maps a path
-- to its references, a fetch refuses a path whose references are not valid,
-- as the database's unregistered-referent guard does, and a build makes its
-- outputs valid.  The first cache fails to deliver the broken paths it
-- offers, no longer holds the gone ones, and cannot be asked about the
-- unreachable ones at all; the next cache is asked only about a path the
-- first did not deliver, and delivers what it offers.  Building a
-- derivation again gives its unstable outputs other contents, and changes
-- no path.
-- Each build is recorded with the outputs the request that led to it
-- asked.
data FakeWorld = FakeWorld
  { fwValid :: !(Set.Set StorePath),
    fwCache :: !(Map.Map StorePath [StorePath]),
    fwNextCache :: !(Map.Map StorePath [StorePath]),
    fwBroken :: !(Set.Set StorePath),
    fwGone :: !(Set.Set StorePath),
    fwUnreachable :: !(Set.Set StorePath),
    fwUnstable :: !(Set.Set StorePath),
    fwEvents :: ![RealiseEvent],
    -- | Each build's event name and the outputs its request asked,
    -- newest first.
    fwBuiltFor :: ![(Text, Set.Set Text)],
    -- | Each check's event name and the outputs asked of it, newest
    -- first.
    fwCheckedFor :: ![(Text, NonEmpty Text)]
  }

-- | Which of the fake's caches offered a path.
data FakeCache = FirstCache | NextCache
  deriving (Eq, Show)

-- | A world with the given entries in the first cache and valid paths, and
-- no faults.
fakeWorld :: [(Text, [Text])] -> [Text] -> FakeWorld
fakeWorld cache valid =
  FakeWorld
    { fwValid = Set.fromList (map fakePath valid),
      fwCache = fakeCache cache,
      fwNextCache = Map.empty,
      fwBroken = Set.empty,
      fwGone = Set.empty,
      fwUnreachable = Set.empty,
      fwUnstable = Set.empty,
      fwEvents = [],
      fwBuiltFor = [],
      fwCheckedFor = []
    }

-- | Cache entries by name.
fakeCache :: [(Text, [Text])] -> Map.Map StorePath [StorePath]
fakeCache cache = Map.fromList [(fakePath p, map fakePath refs) | (p, refs) <- cache]

fakeEvent :: RealiseEvent -> State FakeWorld ()
fakeEvent event = modify' (\world -> world {fwEvents = event : fwEvents world})

-- | What the fake cache says when it cannot be asked about a path.
fakeQueryFailure :: StorePath -> Text
fakeQueryFailure sp = "cannot ask about " <> spName sp

fakeSubst :: Realise.SubstEffects FakeCache (State FakeWorld)
fakeSubst =
  Realise.SubstEffects
    { Realise.seValid = \sp -> gets (Set.member sp . fwValid),
      Realise.seReferences = \sp -> do
        fakeEvent (EvQueried sp)
        unreachable <- gets (Set.member sp . fwUnreachable)
        offer <- gets (maybe Realise.NotOffered (Realise.Offered FirstCache) . Map.lookup sp . fwCache)
        pure (if unreachable then Realise.QueryFailed (fakeQueryFailure sp) else offer),
      Realise.seNextOffer = \sp offered -> case offered of
        FirstCache -> do
          fakeEvent (EvQueriedNext sp)
          gets (maybe Realise.NotOffered (Realise.Offered NextCache) . Map.lookup sp . fwNextCache)
        NextCache -> pure Realise.NotOffered,
      Realise.seFetch = \sp offered -> do
        world <- get
        let declared = Map.findWithDefault [] sp (case offered of FirstCache -> fwCache world; NextCache -> fwNextCache world)
            landed reference = reference == sp || Set.member reference (fwValid world)
            undelivered
              | offered == FirstCache && Set.member sp (fwBroken world) = Just Realise.DeliveryFailed
              | offered == FirstCache && Set.member sp (fwGone world) = Just Realise.Gone
              | not (all landed declared) = Just Realise.DeliveryFailed
              | otherwise = Nothing
        case undelivered of
          Just why -> pure (Realise.NotFetched why)
          Nothing -> do
            fakeEvent (EvFetched sp)
            modify' (\updated -> updated {fwValid = Set.insert sp (fwValid updated)})
            pure Realise.Fetched
    }

-- | What the first cache answers about each of some paths, as a plan asks.
fakeOffers :: [StorePath] -> State FakeWorld [(StorePath, Realise.Offer FakeCache)]
fakeOffers = traverse (\sp -> (,) sp <$> Realise.seReferences fakeSubst sp)

fakeRealiseEffects :: Set.Set Text -> Realise.RealiseEffects FakeCache (State FakeWorld)
fakeRealiseEffects failing =
  Realise.RealiseEffects
    { Realise.reSubst = fakeSubst,
      Realise.reBuild = \drv _ wanted -> do
        let name = fakeDrvName drv
        if Set.member name failing
          then pure (Left (Realise.BuilderStopped Realise.PermanentFault (TE.encodeUtf8 ("building " <> name <> " failed"))))
          else do
            fakeEvent (EvBuilt name)
            modify' (\world -> world {fwValid = fwValid world <> Set.fromList (map doPath (drvOutputs drv)), fwBuiltFor = (name, wanted) : fwBuiltFor world})
            pure (Right ()),
      Realise.reCheck = \drv _ asked -> do
        let name = fakeDrvName drv
        fakeEvent (EvChecked name)
        modify' (\world -> world {fwCheckedFor = (name, fmap doName asked) : fwCheckedFor world})
        world <- get
        -- Only a valid output is compared.
        let differs path = Set.member path (fwUnstable world) && Set.member path (fwValid world)
        pure $
          if Set.member name failing
            then Left (Realise.BuilderStopped Realise.PermanentFault (TE.encodeUtf8 ("building " <> name <> " failed")))
            else Right (maybe Realise.OutputsMatch (`Realise.OutputDiffers` Realise.RebuildDiscarded) (find differs (map doPath (drvOutputs drv))))
    }

fakeDrvName :: Derivation -> Text
fakeDrvName drv = case drvOutputs drv of
  (out : _) -> spName (doPath out)
  [] -> ""

-- | A failure's message, a call's, and what a call logs, as text, for the
-- messages these tests compare, which hold nothing outside ASCII.
failureText :: StoreDir -> Realise.RealiseFailure -> Text
failureText realDir = TE.decodeUtf8Lenient . Realise.realiseFailureMessage realDir

requestsFailureText :: StoreDir -> Realise.RequestsFailure -> Text
requestsFailureText realDir = TE.decodeUtf8Lenient . Realise.requestsFailureMessage realDir

requestsLogText :: StoreDir -> Realise.RequestsFailure -> [Text]
requestsLogText realDir = map TE.decodeUtf8Lenient . Realise.requestsFailureLog realDir

outcomeLogText :: StoreDir -> Realise.RequestOutcome -> [Text]
outcomeLogText realDir = map TE.decodeUtf8Lenient . Realise.requestOutcomeLog realDir

-- | A store path with a name-derived hash, so a failure reads as names.
fakePath :: Text -> StorePath
fakePath name = StorePath (T.take 32 (T.replicate 32 (T.take 1 name))) name

-- | A derivation with one output per name, depending on the named nodes
-- for the outputs named with each.
fakeNode :: Text -> [Text] -> [(Text, [Text])] -> (StorePath, DepGraph.DepNode)
fakeNode = fakeNodeWith Map.empty

-- | The derivation 'fakeNode' makes for a name that has one output named
-- after it.
derivationOf :: Text -> Derivation
derivationOf name = DepGraph.dnDerivation (snd (fakeNode name [name <> "-out"] []))

-- | A node whose derivation takes the paths of the names given as input
-- sources, in that order.
withSources :: [Text] -> (StorePath, DepGraph.DepNode) -> (StorePath, DepGraph.DepNode)
withSources sources = fmap (\node -> node {DepGraph.dnDerivation = (DepGraph.dnDerivation node) {drvInputSrcs = map fakePath sources}})

-- | 'derivationOf' a name with the input sources given ('withSources').
derivationWithSources :: [Text] -> Text -> Derivation
derivationWithSources sources name = DepGraph.dnDerivation (snd (withSources sources (fakeNode name [name <> "-out"] [])))

-- | 'fakeNode' with an environment.
fakeNodeWith :: Map.Map Text BS.ByteString -> Text -> [Text] -> [(Text, [Text])] -> (StorePath, DepGraph.DepNode)
fakeNodeWith env name outputs deps =
  ( drvPath,
    DepGraph.DepNode
      { DepGraph.dnDrvPath = drvPath,
        DepGraph.dnDerivation =
          Derivation
            { drvOutputs = [DerivationOutput out (fakePath out) "" "" | out <- outputs],
              drvInputDrvs = Map.empty,
              drvInputSrcs = [],
              drvPlatform = X86_64_Linux,
              drvBuilder = "/bin/sh",
              drvArgs = [],
              drvEnv = env
            },
        DepGraph.dnDeps = Map.fromList [(fakePath (dep <> ".drv"), Set.fromList wanted) | (dep, wanted) <- deps]
      }
  )
  where
    drvPath = fakePath (name <> ".drv")

-- | Run 'Realise.realise' from a root over a graph and a cache, returning the
-- result, the events in order, and the final valid set.
runRealise ::
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  [(Text, [Text])] ->
  [Text] ->
  Text ->
  (Either Realise.RealiseFailure (), [RealiseEvent], Set.Set StorePath)
runRealise failing nodes cache valid = runRealiseIn Realise.NoFallback (fakeWorld cache valid) failing nodes

-- | 'runRealise' in a given world, under a given fallback.
runRealiseIn ::
  Realise.Fallback ->
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  Text ->
  (Either Realise.RealiseFailure (), [RealiseEvent], Set.Set StorePath)
runRealiseIn fallback = runRealiseUnder (Realise.RealiseSettings fallback Realise.HeedAllowSubstitutes) Realise.BuildNormal

-- | 'runRealiseIn' checking the root: under 'Realise.BuildCheck'.
runCheckIn ::
  Realise.Fallback ->
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  Text ->
  (Either Realise.RealiseFailure (), [RealiseEvent], Set.Set StorePath)
runCheckIn fallback = runRealiseUnder (Realise.RealiseSettings fallback Realise.HeedAllowSubstitutes) Realise.BuildCheck

-- | 'runCheckIn' under 'Realise.NoFallback', in a world without faults.
runCheck ::
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  [(Text, [Text])] ->
  [Text] ->
  Text ->
  (Either Realise.RealiseFailure (), [RealiseEvent], Set.Set StorePath)
runCheck failing nodes cache valid = runCheckIn Realise.NoFallback (fakeWorld cache valid) failing nodes

-- | 'runRealise' in a given world, under given settings and build mode.
runRealiseUnder ::
  Realise.RealiseSettings ->
  Realise.BuildMode ->
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  Text ->
  (Either Realise.RealiseFailure (), [RealiseEvent], Set.Set StorePath)
runRealiseUnder settings mode world failing nodes root =
  let (result, final) = runRealiseWorld settings mode world failing nodes root
   in (result, reverse (fwEvents final), fwValid final)

-- | 'runRealiseUnder', answering the world it ends in.
runRealiseWorld ::
  Realise.RealiseSettings ->
  Realise.BuildMode ->
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  Text ->
  (Either Realise.RealiseFailure (), FakeWorld)
runRealiseWorld settings mode world failing nodes root =
  runState
    (Realise.realise settings mode (fakeRealiseEffects failing) (DepGraph.DepGraph (Map.fromList nodes)) (fakePath (root <> ".drv")))
    world

-- | Run 'Realise.realiseRequests' under 'Realise.NoFallback' over a graph,
-- each request a node's name and the outputs it asks of it, in a world,
-- returning the result, the events in order, and the world it ends in.
runRequests ::
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  [(Text, [Text])] ->
  (Either Realise.RequestsFailure (), [RealiseEvent], FakeWorld)
runRequests = runRequestsUnder (Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes)

-- | 'runRequests' under the settings given.
runRequestsUnder ::
  Realise.RealiseSettings ->
  FakeWorld ->
  Set.Set Text ->
  [(StorePath, DepGraph.DepNode)] ->
  [(Text, [Text])] ->
  (Either Realise.RequestsFailure (), [RealiseEvent], FakeWorld)
runRequestsUnder settings world failing nodes requests =
  let (result, final) =
        runState
          ( Realise.realiseRequests
              settings
              (fakeRealiseEffects failing)
              (DepGraph.DepGraph (Map.fromList nodes))
              [(fakePath (name <> ".drv"), Set.fromList outputs) | (name, outputs) <- requests]
          )
          world
   in (result, reverse (fwEvents final), final)

-- | Run 'Realise.realiseEach' under 'Realise.NoFallback' over a graph,
-- the builds of the derivations whose first outputs are named failing,
-- each request a node's name for its one output, in a world with nothing
-- valid and nothing cached.
runEach :: [Text] -> [(StorePath, DepGraph.DepNode)] -> [Text] -> (Either Realise.RealiseFailure (Map.Map StorePath Realise.RequestOutcome), FakeWorld)
runEach failing nodes requests =
  runState
    ( Realise.realiseEach
        (Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes)
        Realise.BuildNormal
        (fakeRealiseEffects (Set.fromList failing))
        (DepGraph.DepGraph (Map.fromList nodes))
        [(fakePath (name <> ".drv"), Set.singleton (name <> "-out")) | name <- requests]
    )
    (fakeWorld [] [])

-- | Only the fetches, builds and checks of a run, the part that costs
-- anything.
realiseWork :: [RealiseEvent] -> [RealiseEvent]
realiseWork = filter isWork
  where
    isWork (EvFetched _) = True
    isWork (EvBuilt _) = True
    isWork (EvChecked _) = True
    isWork _ = False

-- | A random derivation graph to check.  Each node has one output or two
-- and depends only on lower nodes, for some of each one's outputs, so the
-- graph is acyclic and the highest node is the root.  With it: the nodes
-- that forbid substitutes, the references a cache declares for each
-- output it offers, the outputs that are valid, the ones a cache fails to
-- deliver and the ones it cannot be asked about, the nodes whose builder
-- fails, the outputs of the root that building it again gives other
-- contents, and what a failed substitute leads to.
data CheckCase = CheckCase
  { -- | Each node's dependencies, with the outputs it wants of each.
    ccDeps :: !(Map.Map Int [(Int, [Text])]),
    ccTwoOutputs :: ![Int],
    ccForbidding :: ![Int],
    ccCache :: !(Map.Map Text [Text]),
    ccValid :: ![Text],
    ccBroken :: ![Text],
    ccUnreachable :: ![Text],
    ccFailing :: ![Int],
    ccUnstable :: ![Text],
    ccFallback :: !Realise.Fallback
  }
  deriving (Show)

-- | The names of a node's outputs, given the nodes that have a second.
-- The first names the node in an event, as 'fakeDrvName' reads it.
checkCaseOutputs :: [Int] -> Int -> [Text]
checkCaseOutputs twoOutputs node = (stem <> "-out") : [stem <> "-dev" | node `elem` twoOutputs]
  where
    stem = "n" <> T.pack (show node)

-- | A 'CheckCase'.  A fault is drawn for a third of the cases and absent
-- from the rest, so that the cases reaching a rebuild are not rare; a
-- cache's declared references are an output's siblings and the outputs
-- of lower nodes.
genCheckCase :: QC.Gen CheckCase
genCheckCase = do
  size <- QC.chooseInt (1, 5)
  let nodes = [0 .. size - 1]
      root = size - 1
  twoOutputs <- QC.sublistOf nodes
  let outputsOf = checkCaseOutputs twoOutputs
      allOutputs = concatMap outputsOf nodes
      wanting dep = (,) dep <$> (QC.sublistOf (outputsOf dep) `QC.suchThat` (not . null))
      offered node output =
        QC.frequency
          [ (1, pure Nothing),
            (2, Just . (,) output <$> QC.sublistOf (filter (/= output) (outputsOf node) ++ concatMap outputsOf [0 .. node - 1]))
          ]
      seldom items = QC.frequency [(2, pure []), (1, QC.sublistOf items)]
  deps <- traverse (\node -> (,) node <$> (QC.sublistOf [0 .. node - 1] >>= traverse wanting)) nodes
  cache <- catMaybes <$> sequence [offered node output | node <- nodes, output <- outputsOf node]
  forbidding <- seldom nodes
  valid <- QC.sublistOf allOutputs
  broken <- seldom allOutputs
  unreachable <- seldom allOutputs
  failing <- seldom nodes
  unstable <- QC.sublistOf (outputsOf root)
  fallback <- QC.elements [Realise.NoFallback, Realise.BuildFromSource]
  pure
    CheckCase
      { ccDeps = Map.fromList deps,
        ccTwoOutputs = twoOutputs,
        ccForbidding = forbidding,
        ccCache = Map.fromList cache,
        ccValid = valid,
        ccBroken = broken,
        ccUnreachable = unreachable,
        ccFailing = failing,
        ccUnstable = unstable,
        ccFallback = fallback
      }

-- | What a 'CheckCase' runs in: the world, the names of the outputs whose
-- derivations fail to build, the graph's nodes, and the root's name.
data CheckSetup = CheckSetup
  { csWorld :: !FakeWorld,
    csFailing :: !(Set.Set Text),
    csNodes :: ![(StorePath, DepGraph.DepNode)],
    csRoot :: !Text
  }

-- | The 'CheckSetup' of a 'CheckCase'.  A failing node is named by its
-- first output, as 'fakeDrvName' names it.
checkSetup :: CheckCase -> CheckSetup
checkSetup checkCase =
  CheckSetup
    { csWorld =
        (fakeWorld [] (ccValid checkCase))
          { fwCache = Map.fromList [(fakePath output, map fakePath refs) | (output, refs) <- Map.toList (ccCache checkCase)],
            fwBroken = paths (ccBroken checkCase),
            fwUnreachable = paths (ccUnreachable checkCase),
            fwUnstable = paths (ccUnstable checkCase)
          },
      csFailing = Set.fromList (concatMap (take 1 . outputsOf) (ccFailing checkCase)),
      csNodes = [fakeNodeWith (env node) (name node) (outputsOf node) [(name dep, wanted) | (dep, wanted) <- below] | (node, below) <- Map.toList (ccDeps checkCase)],
      csRoot = name (maximum (0 : Map.keys (ccDeps checkCase)))
    }
  where
    name node = "n" <> T.pack (show node)
    outputsOf = checkCaseOutputs (ccTwoOutputs checkCase)
    paths = Set.fromList . map fakePath
    env node
      | node `elem` ccForbidding checkCase = Map.singleton "allowSubstitutes" ""
      | otherwise = Map.empty

-- | Run a 'CheckCase' from its root under a build mode: the result, the
-- events with the outputs that were valid before each, those valid at the
-- end, and each build's event name with the outputs its request asked, in
-- the order of the builds.
runCheckCase ::
  Realise.BuildMode ->
  CheckCase ->
  (Either Realise.RealiseFailure (), [(Set.Set StorePath, RealiseEvent)], Set.Set StorePath, [(Text, Set.Set Text)])
runCheckCase mode checkCase = (result, steps, fwValid ended, reverse (fwBuiltFor ended))
  where
    setup = checkSetup checkCase
    events = reverse (fwEvents ended)
    steps = zip (scanl landed (fwValid (csWorld setup)) events) events
    nodes = Map.keys (ccDeps checkCase)
    outputsOf = checkCaseOutputs (ccTwoOutputs checkCase)
    paths = Set.fromList . map fakePath
    (result, ended) =
      runRealiseWorld
        (Realise.RealiseSettings (ccFallback checkCase) Realise.HeedAllowSubstitutes)
        mode
        (csWorld setup)
        (csFailing setup)
        (csNodes setup)
        (csRoot setup)
    -- A build makes every output of its derivation valid, and its event
    -- names the first.
    builtOutputs = Map.fromList [(first, paths outputs) | node <- nodes, outputs@(first : _) <- [outputsOf node]]
    landed valid event = case event of
      EvFetched fetched -> Set.insert fetched valid
      EvBuilt built -> valid <> Map.findWithDefault Set.empty built builtOutputs
      _ -> valid

-- | The law of a check, for one 'CheckCase'.  The root is never built in
-- the ordinary way.  It is built again at most once, and only when every
-- output of its own and every output it wants of each input is valid.  The
-- check's result is that rebuild's, and without a rebuild a failure.  A
-- root that cannot be checked builds nothing at all.  No output of the
-- root that was valid is fetched, and a root whose outputs were all valid
-- is not asked about.  A root that forbids substitutes and is short of an
-- output cannot be checked, and nothing at all is done for it.  A build
-- that is no check builds nothing again.
--
-- Each class the generator has to reach for those clauses to say anything
-- is covered: the property fails when one is rarer than its share.  The
-- shares are about a third of what 'genCheckCase' gives, measured over
-- 20000 cases (47%, 6%, 14% and 11% in this order).
checkLaw :: CheckCase -> QC.Property
checkLaw checkCase =
  QC.counterexample (show (result, events))
    . QC.cover 15 checked "the root was built again"
    . QC.cover 2 (checked && partlyValid) "a root with one output of two valid was built again"
    . QC.cover 5 (queryFailed result) "a cache could not be asked"
    . QC.cover 3 mustBuildShort "a root that forbids substitutes was short of an output"
    $ QC.conjoin
      [ QC.counterexample "the root was built" (EvBuilt rootName `notElem` events),
        QC.counterexample "another derivation was checked, or the root twice" ([name | EvChecked name <- events] `elem` [[], [rootName]]),
        QC.counterexample "checked before its outputs and inputs were valid" (all (needed `Set.isSubsetOf`) checks),
        QC.counterexample "the result is not the rebuild's" resultIsRebuilds,
        QC.counterexample "built something for a root it could not check" (not (unbuildable result) || null [() | EvBuilt _ <- events]),
        QC.counterexample "fetched an output of the root that was valid" (Set.null (Set.fromList [fetched | EvFetched fetched <- events] `Set.intersection` validAtStart)),
        QC.counterexample "asked a cache about a root whose outputs were valid" (not allValidAtStart || null [() | EvQueried asked <- events, asked `Set.member` rootOutputs]),
        QC.counterexample "did something for a root that forbids substitutes and lacks an output" (not mustBuildShort || (result, events) == (Left (Realise.OutputsNotValid rootDrv), [])),
        QC.counterexample "an ordinary build checked" (null [() | (_, EvChecked _) <- ordinary])
      ]
  where
    root = maximum (0 : Map.keys (ccDeps checkCase))
    outputsOf = checkCaseOutputs (ccTwoOutputs checkCase)
    rootDrv = fakePath ("n" <> T.pack (show root) <> ".drv")
    rootName = T.concat (take 1 (outputsOf root))
    rootOutputs = Set.fromList (map fakePath (outputsOf root))
    needed = Set.fromList (map fakePath (outputsOf root ++ concatMap snd (Map.findWithDefault [] root (ccDeps checkCase))))
    validAtStart = rootOutputs `Set.intersection` Set.fromList (map fakePath (ccValid checkCase))
    allValidAtStart = validAtStart == rootOutputs
    partlyValid = not (Set.null validAtStart) && not allValidAtStart
    mustBuildShort = root `elem` ccForbidding checkCase && not allValidAtStart
    (result, steps, _, _) = runCheckCase Realise.BuildCheck checkCase
    events = map snd steps
    checks = [valid | (valid, EvChecked _) <- steps]
    checked = not (null checks)
    rebuilt
      | root `elem` ccFailing checkCase = Left (Realise.BuildFailed Realise.PermanentFault (TE.encodeUtf8 ("building " <> rootName <> " failed")))
      | otherwise = maybe (Right ()) (\output -> Left (Realise.NotDeterministic rootDrv (fakePath output) Realise.RebuildDiscarded)) (find (`elem` ccUnstable checkCase) (outputsOf root))
    -- Without a rebuild the check can only have failed.
    resultIsRebuilds
      | checked = result == rebuilt
      | otherwise = either (const True) (const False) result
    unbuildable (Left (Realise.OutputsNotValid _)) = True
    unbuildable _ = False
    queryFailed (Left (Realise.CacheQueryFailed _)) = True
    queryFailed _ = False
    (_, ordinary, _, _) = runCheckCase Realise.BuildNormal checkCase

-- | The law of a build, for one 'CheckCase'.  A derivation builds only
-- while some output the request that led to the build asks of it is not
-- valid, and only once every output it wants of each of its inputs is
-- valid, so an input asked again for an output it has not realised is
-- realised again for it.  What is fetched is an output some request asks
-- for, or something such an output references, as the cache declares.  A
-- build that succeeds leaves every output of the root valid.
--
-- An input asked for one output of its two is what the first and third
-- clauses need to say anything.  An input that two dependents ask for
-- different outputs is what the second needs, and what the first needs to
-- tell the request that led to a build from the others made of the same
-- derivation.  Each is held to about a third of the share 'genCheckCase'
-- gives it, measured over 20000 cases (about 39% and 15% in this order).
realiseLaw :: CheckCase -> QC.Property
realiseLaw checkCase =
  QC.counterexample (show (result, steps, builtFor))
    . QC.cover 10 partlyWanted "an input was asked for one output of its two"
    . QC.cover 5 askedDifferently "an input was asked for different outputs by two dependents"
    $ QC.conjoin
      [ QC.counterexample "a build was not recorded with its request" (map fst builtFor == map snd buildSteps),
        QC.counterexample "built a derivation whose outputs the request asked were valid" (and [not (Set.map fakePath wanted `Set.isSubsetOf` valid) | ((valid, _), (_, wanted)) <- zip buildSteps builtFor]),
        QC.counterexample "built before the outputs it wants of its inputs were valid" (all inputsValid buildSteps),
        QC.counterexample "fetched what no request reaches" (all (`Set.member` reachable) [fetched | (_, EvFetched fetched) <- steps]),
        QC.counterexample "succeeded short of an output of the root" (either (const True) (const (paths (outputsOf root) `Set.isSubsetOf` final)) result)
      ]
  where
    nodes = Map.keys (ccDeps checkCase)
    root = maximum (0 : nodes)
    outputsOf = checkCaseOutputs (ccTwoOutputs checkCase)
    paths = Set.fromList . map fakePath
    (result, steps, final, builtFor) = runCheckCase Realise.BuildNormal checkCase
    -- Each build, with the outputs valid before it.
    buildSteps = [(valid, built) | (valid, EvBuilt built) <- steps]
    edges = [(dep, wanted) | below <- Map.elems (ccDeps checkCase), (dep, wanted) <- below]
    -- The root is asked for every output, an input for what each of its
    -- dependents names.
    asked node
      | node == root = outputsOf root
      | otherwise = concat [wanted | (dep, wanted) <- edges, dep == node]
    -- A build's event names the node's first output.
    nodeBuilt = Map.fromList [(first, node) | node <- nodes, first : _ <- [outputsOf node]]
    wantedOfInputs node = paths (concatMap snd (Map.findWithDefault [] node (ccDeps checkCase)))
    inputsValid (valid, built) = maybe False ((`Set.isSubsetOf` valid) . wantedOfInputs) (Map.lookup built nodeBuilt)
    reachable = Set.map fakePath (closeUnder Set.empty (concatMap asked nodes))
    closeUnder seen pending = case pending of
      [] -> seen
      output : rest
        | Set.member output seen -> closeUnder seen rest
        | otherwise -> closeUnder (Set.insert output seen) (Map.findWithDefault [] output (ccCache checkCase) ++ rest)
    partlyWanted = or [length wanted < length (outputsOf dep) | (dep, wanted) <- edges]
    askedDifferently = or [Set.size (Set.fromList [Set.fromList wanted | (dep, wanted) <- edges, dep == node]) > 1 | node <- nodes]

-- | The law of a lone request, for one 'CheckCase': a request for every
-- output of the root realises the graph as 'Realise.realise' does under
-- 'Realise.BuildNormal', to the same result, through the same events and
-- builds, and to the same valid paths.  A failure of an input is the same
-- failure, reported beneath the root ('Realise.FailedBeneath') with the
-- root's path and derivation, and a failure of the root itself is not.
-- Cases that fail and cases that succeed are each held to a share well
-- under what 'genCheckCase' gives them.
loneRequestLaw :: CheckCase -> QC.Property
loneRequestLaw checkCase =
  QC.cover 10 (isLeft requested) "the request failed"
    . QC.cover 10 (isRight requested) "the request was realised"
    . QC.cover 2 (isBeneath requested) "the failure arose in an input"
    . QC.cover 2 (isOwn requested) "the failure arose in the root"
    $ QC.conjoin
      [ withoutBeneath alone QC.=== observed (either (Left . Realise.FailedWith) Right <$> Realise.realise settings Realise.BuildNormal effects graph rootDrv),
        QC.counterexample "a failure was not reported beneath the root exactly when it arose in an input" (reportedWhereItArose requested)
      ]
  where
    -- Whether a failure arose in the root, for the failures the fake
    -- effects give that say where: a build names its node by its first
    -- output, and a failed substitute its derivation.
    arisesInRoot failure = case failure of
      Realise.BuildFailed _ report -> Just ((BS.stripPrefix "building " report >>= BS.stripSuffix " failed") == (TE.encodeUtf8 <$> listToMaybe (checkCaseOutputs (ccTwoOutputs checkCase) rootNode)))
      Realise.SubstitutesFailed drvPath -> Just (drvPath == rootDrv)
      _ -> Nothing
    rootNode = maximum (0 : Map.keys (ccDeps checkCase))
    rootDerivation = DepGraph.dnDerivation <$> Map.lookup rootDrv (DepGraph.unDepGraph graph)
    reportedWhereItArose = \case
      Right _ -> True
      Left (Realise.FailedBeneath request drv cause _) -> request == rootDrv && Just drv == rootDerivation && arisesInRoot cause /= Just True
      Left (Realise.FailedWith cause) -> arisesInRoot cause /= Just False
      Left (Realise.FailedLeaving {}) -> False
    isBeneath = \case
      Left (Realise.FailedBeneath {}) -> True
      _ -> False
    isOwn = \case
      Left (Realise.FailedWith cause) -> arisesInRoot cause == Just True
      _ -> False
    withoutBeneath (result, events, valid, built) = (either (Left . beneathAsWith) Right result, events, valid, built)
    beneathAsWith (Realise.FailedBeneath _ _ failure _) = Realise.FailedWith failure
    beneathAsWith other = other
    setup = checkSetup checkCase
    settings = Realise.RealiseSettings (ccFallback checkCase) Realise.HeedAllowSubstitutes
    effects = fakeRealiseEffects (csFailing setup)
    graph = DepGraph.DepGraph (Map.fromList (csNodes setup))
    rootDrv = fakePath (csRoot setup <> ".drv")
    everyOutput = Set.fromList (checkCaseOutputs (ccTwoOutputs checkCase) rootNode)
    alone@(requested, _, _, _) = observed (Realise.realiseRequests settings effects graph [(rootDrv, everyOutput)])
    observed action =
      let (result, final) = runState action (csWorld setup)
       in (result, reverse (fwEvents final), fwValid final, fwBuiltFor final)

-- | The law of a plan, for one 'CheckCase': what realising every output of
-- the root would take is what looking at one thing wanted after another
-- finds, and no path is asked about twice.  Where a path cannot be asked
-- about, the plan fails as the first such path asked about does.  Answers
-- that end with the first failed query give the same as all of them.
--
-- Both ends are held to about a third of the share 'genCheckCase' gives them
-- (about 42% and 13% in this order).
planLaw :: CheckCase -> QC.Property
planLaw checkCase =
  QC.counterexample (show queried)
    . QC.cover 14 (isRight planned && not (null queried)) "every path asked about was answered"
    . QC.cover 4 (isLeft planned) "a path could not be asked about"
    $ QC.conjoin
      [ planned QC.=== maybe (Right oneByOne) (Left . fakeQueryFailure) (find (`Set.member` fwUnreachable world) queried),
        fst (planOver untilFailure) QC.=== planned,
        QC.counterexample "a path was asked about twice" (length queried == Set.size (Set.fromList queried))
      ]
  where
    setup = checkSetup checkCase
    derivations = Map.fromList [(path, (DepGraph.dnDerivation node) {drvInputDrvs = Map.map Set.toList (DepGraph.dnDeps node)}) | (path, node) <- csNodes setup]
    world = (csWorld setup) {fwValid = fwValid (csWorld setup) <> Map.keysSet derivations}
    root = Realise.WantedOutputs (fakePath (csRoot setup <> ".drv")) Realise.EveryOutput
    planOver answering =
      let effects =
            Realise.MissingEffects
              { Realise.meValid = Realise.seValid fakeSubst,
                Realise.meDerivation = \path -> pure (maybe (Left ("no derivation at " <> spName path)) Right (Map.lookup path derivations)),
                Realise.meOffers = fmap answering . fakeOffers,
                Realise.meSizes = const (10, 20)
              }
       in runState (Realise.planMissing Realise.HeedAllowSubstitutes effects [root]) world
    (planned, final) = planOver id
    queried = [path | EvQueried path <- reverse (fwEvents final)]
    untilFailure answers = case break (failedQuery . snd) answers of
      (answered, rest) -> answered ++ take 1 rest
    failedQuery offer = case offer of
      Realise.QueryFailed _ -> True
      _ -> False
    oneByOne =
      let (built, substituted, unknown) = foldMap (fst . comesTo) (closure Set.empty [root])
          count = fromIntegral (Set.size substituted)
       in Realise.MissingPaths built substituted unknown (10 * count) (20 * count)
    closure seen pending = case pending of
      [] -> seen
      wanted : rest
        | Set.member wanted seen -> closure seen rest
        | otherwise -> closure (Set.insert wanted seen) (snd (comesTo wanted) ++ rest)
    -- What one thing wanted adds to the paths built, substituted and unknown,
    -- and what it needs.
    comesTo wanted = case wanted of
      Realise.WantedPath path
        | Set.member path (fwValid world) -> (mempty, [])
        | Just references <- Map.lookup path (fwCache world) -> ((Set.empty, Set.singleton path, Set.empty), map Realise.WantedPath references)
        | otherwise -> ((Set.empty, Set.empty, Set.singleton path), [])
      Realise.WantedOutputs drvPath selection -> maybe ((Set.empty, Set.empty, Set.singleton drvPath), []) (outputsComeTo drvPath selection) (Map.lookup drvPath derivations)
    outputsComeTo drvPath selection drv
      | null absent = (mempty, [])
      | Map.notMember "allowSubstitutes" (drvEnv drv) && all (`Map.member` fwCache world) absent = (mempty, map Realise.WantedPath absent)
      | otherwise = ((Set.singleton drvPath, Set.empty, Set.empty), [Realise.WantedOutputs input (Realise.TheseOutputs (Set.fromList outputs)) | (input, outputs) <- Map.toList (drvInputDrvs drv)])
      where
        absent = [doPath output | output <- drvOutputs drv, wantedOf selection (doName output), Set.notMember (doPath output) (fwValid world)]
    wantedOf selection name = case selection of
      Realise.EveryOutput -> True
      Realise.TheseOutputs names -> Set.member name names

-- | A random reference graph: each node references only lower nodes, so the
-- graph is acyclic, and some nodes are absent from the cache.
genClosureCase :: QC.Gen (Map.Map Int [Int], [Int])
genClosureCase = do
  size <- QC.chooseInt (1, 12)
  references <- traverse (\node -> (,) node <$> QC.sublistOf [0 .. node - 1]) [0 .. size - 1]
  absent <- QC.sublistOf [0 .. size - 1]
  pure (Map.fromList references, absent)

testRealise :: IO [Bool]
testRealise = do
  putStrLn "realise"
  sequence
    [ -- hello is on the cache, so nothing it was built from is touched, only
      -- what it references at runtime.
      runTest "a root on the cache fetches its runtime closure and nothing else" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                [("hello-out", ["glibc-out"]), ("glibc-out", []), ("gcc-out", [])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "glibc-out"), EvFetched (fakePath "hello-out")], False)
              (result, realiseWork events, EvQueried (fakePath "gcc-out") `elem` events),
      runTest "a root the cache lacks realises its inputs, then builds" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                [("gcc-out", [])]
                []
                "hello"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "gcc-out"), EvBuilt "hello-out"]) (result, realiseWork events),
      runTest "a reference the cache lacks fails the substitution and builds" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                [("hello-out", ["gone-out"])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "hello-out"], False)
              (result, realiseWork events, Set.member (fakePath "gone-out") valid),
      -- Upstream's goal for hello's output ends for want of a substitute
      -- for lib, and hello builds once lib is built, though the cache
      -- could now deliver it: no cache is asked about hello again.
      runTest "an output short of a reference an input makes is built after the input, and not substituted" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] [("lib", ["lib-out"])], fakeNode "lib" ["lib-out"] []]
                [("hello-out", ["lib-out"])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "lib-out", EvBuilt "hello-out"], 1 :: Int)
              (result, realiseWork events, length [() | EvQueried path <- events, path == fakePath "hello-out"]),
      runTest "a root no cache holds is asked about once" $
        let (_, events, _) =
              runRealise Set.empty [fakeNode "hello" ["hello-out"] []] [] [] "hello"
         in assertEqual "narinfo queries" (1 :: Int) (length [() | EvQueried _ <- events]),
      -- Upstream's goal for each output asks about its path before any
      -- fetches, and bin's goal waits on lib's, the one goal the worker
      -- keeps for lib (Worker::makePathSubstitutionGoal in worker.cc).
      runTest "each output arrives on its own, after one of them it references, which is asked about and fetched once" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                [("pkg-bin", ["pkg-lib"]), ("pkg-lib", [])]
                []
                "pkg"
         in assertEqual
              "realise"
              ( Right (),
                [ EvQueried (fakePath "pkg-bin"),
                  EvQueried (fakePath "pkg-lib"),
                  EvFetched (fakePath "pkg-lib"),
                  EvFetched (fakePath "pkg-bin")
                ]
              )
              (result, events),
      -- Upstream gives each wanted output a goal of its own
      -- (DerivationGoal::haveDerivation in derivation-goal.cc at 2.24.9,
      -- one DerivationGoal for each output at 2.36.0): bin's arrives and is
      -- registered, lib's finds no substitute, and the derivation builds,
      -- leaving bin as the store holds it.
      runTest "of two outputs the one a cache holds is substituted and registered, and the build makes the other beside it" $
        let settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            nodes = [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
            start = fakeWorld [("pkg-bin", [])] []
            (result, world) = runRealiseWorld settings Realise.BuildNormal start Set.empty nodes "pkg"
            events = reverse (fwEvents world)
            requested = evalState (Realise.realiseEach settings Realise.BuildNormal (fakeRealiseEffects Set.empty) (DepGraph.DepGraph (Map.fromList nodes)) [(pkgDrv, Set.fromList ["pkg-bin", "pkg-lib"])]) start
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "pkg-bin"), EvBuilt "pkg-bin"])
              (result, realiseWork events)
              `andThen` assertEqual "the build and the outputs it was asked" [("pkg-bin", Set.fromList ["pkg-bin", "pkg-lib"])] (fwBuiltFor world)
              `andThen` assertEqual "valid" (Set.fromList [fakePath "pkg-bin", fakePath "pkg-lib"]) (fwValid world)
              `andThen` assertEqual "the request's outcome, which a daemon reports" (Right (Map.singleton pkgDrv (Realise.RequestRealised Realise.Built))) requested,
      -- Lib's goal lands, and bin's ends for want of a substitute for
      -- dep, so the derivation builds once dep is built, beside lib, and
      -- bin is not asked about again.
      runTest "an output short of a reference an input makes is built after the input, though its sibling arrived" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] [("dep", ["dep-out"])], fakeNode "dep" ["dep-out"] []]
                [("pkg-bin", ["dep-out"]), ("pkg-lib", [])]
                []
                "pkg"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "pkg-lib"), EvBuilt "dep-out", EvBuilt "pkg-bin"], 1 :: Int)
              (result, realiseWork events, length [() | EvQueried path <- events, path == fakePath "pkg-bin"]),
      -- One goal for a path, which both outputs' goals wait on.
      runTest "a reference two outputs share whose substitute fails is tried once, and fails both" $
        let shared fallback =
              let (result, events, _) =
                    runRealiseIn
                      fallback
                      (fakeWorld [("pkg-bin", ["dep-out"]), ("pkg-lib", ["dep-out"]), ("dep-out", [])] []) {fwBroken = Set.singleton (fakePath "dep-out")}
                      Set.empty
                      [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
                      "pkg"
               in (result, realiseWork events, [path | EvQueriedNext path <- events], length [() | EvQueried path <- events, path == fakePath "dep-out"])
         in assertEqual "no fallback" (Left (Realise.SubstitutesFailed (fakePath "pkg.drv")), [], [fakePath "dep-out"], 1) (shared Realise.NoFallback)
              `andThen` assertEqual "fallback" (Right (), [EvBuilt "pkg-bin"], [fakePath "dep-out"], 1) (shared Realise.BuildFromSource),
      runTest "a self-reference is no hole" $
        let (result, events, _) =
              runRealise Set.empty [fakeNode "hello" ["hello-out"] []] [("hello-out", ["hello-out"])] [] "hello"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "hello-out")]) (result, realiseWork events),
      -- The cycle ends at the goal under way, and the registration it
      -- reaches refuses the unregistered referent: a failed substitute.
      runTest "a reference cycle a cache declares ends, and fails the substitution" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                [("hello-out", ["a-out"]), ("a-out", ["b-out"]), ("b-out", ["a-out"])]
                []
                "hello"
         in assertEqual "realise" (Left (Realise.SubstitutesFailed (fakePath "hello.drv")), []) (result, realiseWork events),
      runTest "under fallback a reference cycle a cache declares builds" $
        let (result, events, _) =
              runRealiseIn
                Realise.BuildFromSource
                (fakeWorld [("hello-out", ["a-out"]), ("a-out", ["b-out"]), ("b-out", ["a-out"])] [])
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                "hello"
         in assertEqual "realise" (Right (), [EvBuilt "hello-out"]) (result, realiseWork events),
      -- Upstream's DerivationGoal::outputsSubstitutionTried: a substitute
      -- that fails is not a substitute the cache lacks.
      runTest "a substitute that fails stops the build, naming the derivation" $
        let (result, events, valid) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("hello-out", [])] []) {fwBroken = Set.singleton (fakePath "hello-out")}
                Set.empty
                [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                "hello"
         in assertEqual
              "realise"
              (Left (Realise.SubstitutesFailed (fakePath "hello.drv")), [], False, False)
              (result, realiseWork events, EvQueried (fakePath "gcc-out") `elem` events, Set.member (fakePath "hello-out") valid),
      runTest "under fallback a substitute that fails builds instead, and is asked about once" $
        let (result, events, _) =
              runRealiseIn
                Realise.BuildFromSource
                (fakeWorld [("hello-out", []), ("gcc-out", [])] []) {fwBroken = Set.singleton (fakePath "hello-out")}
                Set.empty
                [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "gcc-out"), EvBuilt "hello-out"], 1 :: Int)
              (result, realiseWork events, length [() | EvQueried sp <- events, sp == fakePath "hello-out"]),
      runTest "a reference whose substitute fails stops the build of what names it" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("hello-out", ["lib-out"]), ("lib-out", [])] []) {fwBroken = Set.singleton (fakePath "lib-out")}
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                "hello"
         in assertEqual "realise" (Left (Realise.SubstitutesFailed (fakePath "hello.drv")), []) (result, realiseWork events),
      -- Upstream's goal moves on to its next substituter when a copy fails,
      -- and realises what that substituter's path info references first.
      runTest "a path the first cache fails to deliver comes from the next, after what that cache says it references" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("hello-out", []), ("lib-out", [])] [])
                  { fwBroken = Set.singleton (fakePath "hello-out"),
                    fwNextCache = fakeCache [("hello-out", ["lib-out"])]
                  }
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                "hello"
         in assertEqual
              "realise"
              ( Right (),
                [ EvQueried (fakePath "hello-out"),
                  EvQueriedNext (fakePath "hello-out"),
                  EvQueried (fakePath "lib-out"),
                  EvFetched (fakePath "lib-out"),
                  EvFetched (fakePath "hello-out")
                ]
              )
              (result, events),
      runTest "only the output a cache failed to deliver is asked of the next cache" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("pkg-bin", []), ("pkg-lib", [])] [])
                  { fwBroken = Set.singleton (fakePath "pkg-bin"),
                    fwNextCache = fakeCache [("pkg-bin", []), ("pkg-lib", [])]
                  }
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
                "pkg"
         in assertEqual
              "realise"
              (Right (), [fakePath "pkg-bin"], [EvFetched (fakePath "pkg-bin"), EvFetched (fakePath "pkg-lib")])
              (result, [sp | EvQueriedNext sp <- events], realiseWork events),
      -- Upstream's goal for each output runs its own course: dev's ends for
      -- want of a substitute and out's arrives from the next cache, so no
      -- goal failed and the derivation builds beside out
      -- (outputsSubstitutionTried in derivation-goal.cc at 2.24.9,
      -- haveDerivation at 2.36.0).
      runTest "an output whose cache failed and that the next cache delivers arrives and fails nothing, though its sibling has no cache left" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("pkg-out", []), ("pkg-dev", [])] [])
                  { fwBroken = Set.singleton (fakePath "pkg-out"),
                    fwGone = Set.singleton (fakePath "pkg-dev"),
                    fwNextCache = fakeCache [("pkg-out", [])]
                  }
                Set.empty
                [fakeNode "pkg" ["pkg-out", "pkg-dev"] []]
                "pkg"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "pkg-out"), EvBuilt "pkg-out"]) (result, realiseWork events),
      runTest "an output whose every cache failed to deliver it stops the build, though its sibling is gone" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("pkg-out", []), ("pkg-dev", [])] [])
                  { fwBroken = Set.singleton (fakePath "pkg-out"),
                    fwGone = Set.singleton (fakePath "pkg-dev")
                  }
                Set.empty
                [fakeNode "pkg" ["pkg-out", "pkg-dev"] []]
                "pkg"
         in assertEqual "realise" (Left (Realise.SubstitutesFailed (fakePath "pkg.drv")), []) (result, realiseWork events),
      -- Upstream rethrows a failed narinfo query, which ends the build
      -- before any other goal is asked anything.
      runTest "a cache that cannot be asked stops the build, and nothing after it is asked" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("pkg-lib", [])] []) {fwUnreachable = Set.singleton (fakePath "pkg-bin")}
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                "pkg"
         in assertEqual
              "realise"
              (Left (Realise.CacheQueryFailed (fakeQueryFailure (fakePath "pkg-bin"))), [EvQueried (fakePath "pkg-bin")])
              (result, events),
      runTest "a root a cache holds short of a reference is asked about once" $
        let (_, events, _) =
              runRealise Set.empty [fakeNode "hello" ["hello-out"] []] [("hello-out", ["gone-out"])] [] "hello"
         in assertEqual "narinfo queries" (1 :: Int) (length [() | EvQueried sp <- events, sp == fakePath "hello-out"]),
      runTest "a reference that landed before another failed stays valid" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                [("hello-out", ["a-out", "z-out"]), ("a-out", [])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "a-out"), EvBuilt "hello-out"], True)
              (result, realiseWork events, Set.member (fakePath "a-out") valid),
      -- Upstream's goal for a path waits on the goal for every reference,
      -- and is incomplete when one had no substitute, whichever failed
      -- (PathSubstitutionGoal::tryToRun at 2.24.9).
      runTest "every reference a cache holds lands though one sorting before it is a hole" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                [("hello-out", ["a-out", "b-out"]), ("b-out", [])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "b-out"), EvBuilt "hello-out"], True)
              (result, realiseWork events, Set.member (fakePath "b-out") valid),
      runTest "a reference whose substitute fails beside one that is a hole leaves the path incomplete, so it builds" $
        let (result, events, _) =
              runRealiseIn
                Realise.NoFallback
                (fakeWorld [("hello-out", ["a-out", "b-out"]), ("a-out", [])] []) {fwBroken = Set.singleton (fakePath "a-out")}
                Set.empty
                [fakeNode "hello" ["hello-out"] []]
                "hello"
         in assertEqual "realise" (Right (), [EvBuilt "hello-out"]) (result, realiseWork events),
      -- r-dep's failure reaches hello's goal and lib's in one pass, and
      -- hello's goal, still waiting on lib's, stops waiting there; lib's
      -- goal, which counted q-dep, ends after that unseen.  So hello's
      -- goal counts no reference that had no substitute, and its failure
      -- is a failed one, which stops the build.
      runTest "a reference that had no substitute only through one that failed is not counted, so the path's goal fails and stops the build" $
        let world = (fakeWorld [("hello-out", ["r-dep", "l-dep"]), ("l-dep", ["r-dep", "q-dep"]), ("r-dep", [])] []) {fwBroken = Set.singleton (fakePath "r-dep")}
            (stopped, events, _) = runRealiseIn Realise.NoFallback world Set.empty [fakeNode "hello" ["hello-out"] []] "hello"
            (fallenBack, fallbackEvents, _) = runRealiseIn Realise.BuildFromSource world Set.empty [fakeNode "hello" ["hello-out"] []] "hello"
         in assertEqual "closure" Realise.ClosureReferenceFailed (evalState (Realise.substituteClosure fakeSubst [helloOut]) world)
              `andThen` assertEqual "realise" (Left (Realise.SubstitutesFailed helloDrv), []) (stopped, realiseWork events)
              `andThen` assertEqual "under fallback" (Right (), [EvBuilt "hello-out"]) (fallenBack, realiseWork fallbackEvents),
      runTestM "a closure lands exactly when all of it is cached, and stays closed" $ do
        result <-
          QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} $
            QC.forAll genClosureCase $ \(references, absent) ->
              let paths = Map.keys references
                  root = maximum (0 : paths)
                  closure seen node
                    | Set.member node seen = seen
                    | otherwise = foldl closure (Set.insert node seen) (Map.findWithDefault [] node references)
                  path = fakePath . ("p" <>) . T.pack . show
                  cache = Map.fromList [(path node, map path refs) | (node, refs) <- Map.toList references, node `notElem` absent]
                  (outcome, final) =
                    runState (Realise.substituteClosure fakeSubst [path root]) (fakeWorld [] []) {fwCache = cache}
                  valid = fwValid final
                  closed = all (\sp -> all (`Set.member` valid) (Map.findWithDefault [] sp cache)) valid
                  wholeOnCache = all (`notElem` absent) (closure Set.empty root)
               in (outcome == Realise.ClosureComplete, closed) QC.=== (wholeOnCache, True)
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result))),
      runTest "valid outputs need no cache at all" $
        let (result, events, _) =
              runRealise Set.empty [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []] [] ["hello-out"] "hello"
         in assertEqual "realise" (Right (), []) (result, events),
      runTest "a dependency two others share is realised once" $
        let (result, events, _) =
              runRealise
                Set.empty
                [ fakeNode "top" ["top-out"] [("left", ["left-out"]), ("right", ["right-out"])],
                  fakeNode "left" ["left-out"] [("base", ["base-out"])],
                  fakeNode "right" ["right-out"] [("base", ["base-out"])],
                  fakeNode "base" ["base-out"] []
                ]
                []
                []
                "top"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "base-out", EvBuilt "left-out", EvBuilt "right-out", EvBuilt "top-out"])
              (result, realiseWork events),
      -- An input is realised for the outputs its dependent names, which
      -- alone are checked and substituted (checkPathValidity and
      -- haveDerivation, derivation-goal.cc at 2.24.9).
      runTest "a dependency on one output fetches that output and its closure only" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [fakeNode "app" ["app-out"] [("lib", ["lib-dev"])], threeOutputLib]
                [("lib-dev", ["lib-out"]), ("lib-out", []), ("lib-doc", [])]
                []
                "app"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "lib-out"), EvFetched (fakePath "lib-dev"), EvBuilt "app-out"], False)
              (result, realiseWork events, Set.member (fakePath "lib-doc") valid),
      runTest "an output nothing wants and no cache holds builds nothing" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "app" ["app-out"] [("lib", ["lib-dev"])], threeOutputLib]
                [("lib-dev", ["lib-out"]), ("lib-out", [])]
                []
                "app"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "lib-out"), EvFetched (fakePath "lib-dev"), EvBuilt "app-out"])
              (result, realiseWork events),
      -- lib.drv sorts before mid.drv, so app asks lib for lib-dev, and mid
      -- asks it for lib-out after that request is done.
      runTest "a later request for another output substitutes it" $
        let (result, events, _) = runRealise Set.empty laterRequest [("lib-dev", []), ("lib-out", [])] [] "app"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "lib-dev"), EvFetched (fakePath "lib-out"), EvBuilt "mid-out", EvBuilt "app-out"])
              (result, realiseWork events),
      runTest "a later request for another output no cache holds builds the derivation" $
        let (result, events, _) = runRealise Set.empty laterRequest [("lib-dev", [])] [] "app"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "lib-dev"), EvBuilt "lib-out", EvBuilt "mid-out", EvBuilt "app-out"])
              (result, realiseWork events),
      -- checkPathValidity refuses an output name the derivation does not
      -- have before anything is substituted for it, and upstream has a
      -- goal for each output asked, so the first of them is the one named
      -- (derivation-goal.cc at 2.36.0; 2.24.9 names them all).
      runTest "an output a derivation does not have fails the request, which names the first of them in the order of their names" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "app" ["app-out"] [("lib", ["lib-out", "lib-man", "lib-bin"])], fakeNode "lib" ["lib-out"] []]
                [("lib-out", [])]
                []
                "app"
         in assertEqual
              "realise"
              (Left ("derivation '/nix/store/" <> T.replicate 32 "l" <> "-lib.drv' does not have wanted outputs 'lib-bin'"), [])
              (messageOf result, realiseWork events),
      -- Upstream starts no goal for an input that names no output
      -- (DerivationGoal::gaveUpOnSubstitution in derivation-goal.cc at
      -- 2.24.9, DerivationResolutionGoal::realiseInputs in
      -- derivation-resolution-goal.cc at 2.36.0).
      runTest "an input asked for no output is not realised" $
        let (result, events, _) =
              runRealise Set.empty [fakeNode "app" ["app-out"] [("lib", [])], fakeNode "lib" ["lib-out"] []] [] [] "app"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "app-out"])
              (result, realiseWork events),
      runTest "a later request for outputs already realised realises nothing again" $
        let (result, events, _) =
              runRealise
                Set.empty
                [ fakeNode "app" ["app-out"] [("lib", ["lib-dev"]), ("mid", ["mid-out"])],
                  fakeNode "mid" ["mid-out"] [("lib", ["lib-dev"])],
                  fakeNode "lib" ["lib-out", "lib-dev"] []
                ]
                [("lib-dev", [])]
                []
                "app"
         in assertEqual
              "realise"
              (Right (), [EvFetched (fakePath "lib-dev"), EvBuilt "mid-out", EvBuilt "app-out"])
              (result, realiseWork events),
      runTest "a failed input stops the build of what depends on it" $
        let (result, events, _) =
              runRealise
                (Set.singleton "gcc-out")
                [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                []
                []
                "hello"
         in assertEqual "realise" (Left (Realise.BuildFailed Realise.PermanentFault "building gcc-out failed"), []) (result, realiseWork events),
      -- Upstream's goal for a build substitutes each input source the
      -- store does not hold once the goals for the inputs are done, and
      -- builds once every one has arrived.
      runTest "an input source the store does not hold is substituted with what it references, after the inputs are built and before the build" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [withSources ["src"] (fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])]), fakeNode "gcc" ["gcc-out"] []]
                [("src", ["dep"]), ("dep", [])]
                []
                "hello"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "gcc-out", EvFetched (fakePath "dep"), EvFetched (fakePath "src"), EvBuilt "hello-out"], True)
              (result, realiseWork events, Set.member (fakePath "src") valid),
      runTest "an input source the store holds is not asked about" $
        let (result, events, _) = runRealise Set.empty [withSources ["src"] (fakeNode "hello" ["hello-out"] [])] [("src", [])] ["src"] "hello"
         in assertEqual "realise" (Right (), [EvBuilt "hello-out"], False) (result, realiseWork events, EvQueried (fakePath "src") `elem` events),
      runTest "an input source is substituted though the derivation forbids substitutes of its own outputs" $
        let (result, events, _) = runRealise Set.empty [withSources ["src"] (fakeNodeWith forbidding "hello" ["hello-out"] [])] [("hello-out", []), ("src", [])] [] "hello"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "src"), EvBuilt "hello-out"]) (result, realiseWork events),
      -- A path's goal that finds no substitute ends with no substituters,
      -- which upstream's goal for the build counts as a failed dependency,
      -- and the derivation is not built.
      runTest "an input source no cache holds leaves the derivation unbuilt, a dependency that failed, with upstream's report and status" $
        let (result, events, _) = runRealise Set.empty [withSources ["src"] (fakeNode "hello" ["hello-out"] [])] [] [] "hello"
            failure = Realise.SourcesFailed helloDrv (derivationWithSources ["src"] "hello") (fakePath "src" :| [])
         in assertEqual "realise" (Left failure, []) (result, realiseWork events)
              `andThen` assertEqual
                "message"
                ("Cannot build '" <> helloDrvText <> "'.\nReason: 1 dependency failed.\nOutput paths:\n  /nix/store/" <> T.replicate 32 "h" <> "-hello-out")
                (failureText defaultStoreDir failure)
              `andThen` assertEqual "status" 1 (Realise.realiseFailureStatus failure),
      -- Every source no cache holds ends without ending the wait for the
      -- others, and the first whose substitute fails ends it.
      runTest "input sources no cache holds are each a dependency that failed, and of those whose substitutes fail only the first is" $
        let none = runRealise Set.empty [withSources ["b-src", "a-src"] (fakeNode "hello" ["hello-out"] [])] [] [] "hello"
            world = (fakeWorld [("b-src", []), ("c-src", [])] []) {fwBroken = Set.fromList [fakePath "b-src", fakePath "c-src"]}
            mixed = runRealiseIn Realise.NoFallback world Set.empty [withSources ["d-src", "c-src", "b-src", "a-src"] (fakeNode "hello" ["hello-out"] [])] "hello"
            failed (result, events, _) = (either (Left . failureText defaultStoreDir) Right result, realiseWork events)
            report count = "Cannot build '" <> helloDrvText <> "'.\nReason: " <> count <> " dependencies failed.\nOutput paths:\n  /nix/store/" <> T.replicate 32 "h" <> "-hello-out"
            sources (result, _, _) = case result of
              Left (Realise.SourcesFailed _ _ counted) -> Just counted
              _ -> Nothing
         in assertEqual "none held" (Left (report "2"), []) (failed none)
              `andThen` assertEqual "two failing beside two none holds" (Left (report "3"), []) (failed mixed)
              `andThen` assertEqual "counted" (Just (fakePath "a-src" :| [fakePath "d-src", fakePath "b-src"])) (sources mixed),
      -- r-src's failure reaches the goal for the build and a-src's in one
      -- pass, and the goal for the build, still waiting on a-src's, stops
      -- waiting there: a-src's goal, which q-ref left with no substitute,
      -- ends after that unseen, and is not counted.
      runTest "an input source that had no substitute only through another that failed is not counted" $
        let world = (fakeWorld [("a-src", ["r-src", "q-ref"]), ("r-src", [])] []) {fwBroken = Set.singleton (fakePath "r-src")}
            (result, events, _) = runRealiseIn Realise.NoFallback world Set.empty [withSources ["a-src", "r-src"] (fakeNode "hello" ["hello-out"] [])] "hello"
         in assertEqual
              "realise"
              (Left (Realise.SourcesFailed helloDrv (derivationWithSources ["a-src", "r-src"] "hello") (fakePath "r-src" :| [])), [])
              (result, realiseWork events)
              `andThen` assertEqual
                "message"
                (Left ("Cannot build '" <> helloDrvText <> "'.\nReason: 1 dependency failed.\nOutput paths:\n  /nix/store/" <> T.replicate 32 "h" <> "-hello-out"))
                (messageOf result),
      -- Under substitute = false upstream's goal for the build throws for
      -- the first input source, in the order of their paths, that the
      -- store does not hold, which ends the call.
      runTest "under substitute = false an input source the store does not hold stops the call, naming the first not held in path order, and no cache is asked" $
        let node = withSources ["c-src", "a-src", "b-src"] (fakeNode "hello" ["hello-out"] [])
            (result, events, _) = runRealiseUnder noSubstituting Realise.BuildNormal (fakeWorld [("b-src", []), ("c-src", [])] ["a-src"]) Set.empty [node] "hello"
            (requested, _, _) =
              runRequestsUnder noSubstituting (fakeWorld [] ["a-src"]) Set.empty [node, fakeNode "z" ["z-out"] []] [("hello", ["hello-out"]), ("z", ["z-out"])]
            missing = Realise.MissingSource (fakePath "b-src") helloDrv
         in assertEqual "realise" (Left missing, [], []) (result, realiseWork events, [path | EvQueried path <- events])
              `andThen` assertEqual
                "message"
                ("dependency '/nix/store/" <> T.replicate 32 "b" <> "-b-src' of '" <> helloDrvText <> "' does not exist, and substitution is disabled")
                (failureText defaultStoreDir missing)
              `andThen` assertEqual "status" 1 (Realise.realiseFailureStatus missing)
              `andThen` assertEqual "requests" (Left (Realise.FailedWith missing)) requested,
      runTest "a cache that cannot be asked about an input source stops the call" $
        let world = (fakeWorld [] []) {fwUnreachable = Set.singleton (fakePath "src")}
            (result, events, _) = runRealiseIn Realise.NoFallback world Set.empty [withSources ["src"] (fakeNode "hello" ["hello-out"] [])] "hello"
         in assertEqual "realise" (Left (Realise.CacheQueryFailed (fakeQueryFailure (fakePath "src"))), []) (result, realiseWork events),
      runTest "an input that fails stops the build before any cache is asked about an input source" $
        let (result, events, _) =
              runRealise
                (Set.singleton "gcc-out")
                [withSources ["src"] (fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])]), fakeNode "gcc" ["gcc-out"] []]
                [("src", [])]
                []
                "hello"
         in assertEqual
              "realise"
              (Left (Realise.BuildFailed Realise.PermanentFault "building gcc-out failed"), [], False)
              (result, realiseWork events, EvQueried (fakePath "src") `elem` events),
      -- The input's goal is waited on, so it logs its failure, and the
      -- request is not built for it.
      runTest "an input whose input source no cache holds fails beneath the request that needs it" $
        let nodes = [fakeNode "r" ["r-out"] [("a", ["a-out"])], withSources ["src"] (fakeNode "a" ["a-out"] [])]
            (result, events, _) = runRequests (fakeWorld [] []) Set.empty nodes [("r", ["r-out"])]
            failure = Realise.SourcesFailed (fakePath "a.drv") (derivationWithSources ["src"] "a") (fakePath "src" :| [])
            beneath = Realise.FailedBeneath (fakePath "r.drv") (derivationOf "r") failure [Realise.GoalFailed failure]
         in assertEqual "requests" (Left beneath, []) (result, realiseWork events)
              `andThen` assertEqual "log" [failureText defaultStoreDir failure] (requestsLogText defaultStoreDir beneath)
              `andThen` assertEqual "message" (Realise.dependencyFailedMessage (fakePath "r.drv") (Just (derivationOf "r"))) (requestsFailureText defaultStoreDir beneath),
      -- Upstream's daemon gives a request whose derivation was not built
      -- for its input sources the failure of a dependency.
      runTest "a request whose input source no cache holds ends failed with that, and another request after it is not there" $
        let (outcomes, _) = runEach [] [withSources ["src"] (fakeNode "a" ["a-out"] []), fakeNode "b" ["b-out"] []] ["a", "b"]
            failure = Realise.SourcesFailed (fakePath "a.drv") (derivationWithSources ["src"] "a") (fakePath "src" :| [])
         in assertEqual "outcomes" (Right (Map.singleton (fakePath "a.drv") (Realise.RequestFailed failure []))) outcomes,
      -- A check builds the root again through the same goal as a build.
      runTest "a check substitutes an input source before it builds the root again, and one no cache holds leaves nothing checked" $
        let node = withSources ["src"] (fakeNode "hello" ["hello-out"] [])
            (checked, events, _) = runCheck Set.empty [node] [("src", [])] ["hello-out"] "hello"
            (unchecked, uncheckedEvents, _) = runCheck Set.empty [node] [] ["hello-out"] "hello"
         in assertEqual "checked" (Right (), [EvFetched (fakePath "src"), EvChecked "hello-out"]) (checked, realiseWork events)
              `andThen` assertEqual
                "not checked"
                (Left (Realise.SourcesFailed helloDrv (derivationWithSources ["src"] "hello") (fakePath "src" :| [])), [])
                (unchecked, realiseWork uncheckedEvents),
      -- Upstream's ParsedDerivation::substitutesAllowed, read where
      -- DerivationGoal::haveDerivation reads it: before any cache is asked
      -- about the derivation's own outputs.
      runTest "a derivation that forbids substitutes builds though a cache holds its output, and no cache is asked" $
        let (result, events, _) =
              runRealise Set.empty [fakeNodeWith forbidding "hello" ["hello-out"] []] [("hello-out", [])] [] "hello"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "hello-out"], [])
              (result, realiseWork events, [path | EvQueried path <- events]),
      runTest "its inputs are substituted as any other derivation's are" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNodeWith forbidding "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
                [("hello-out", []), ("gcc-out", [])]
                []
                "hello"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "gcc-out"), EvBuilt "hello-out"]) (result, realiseWork events),
      -- Upstream's PathSubstitutionGoal knows paths, not the derivations
      -- that built them.
      runTest "its output is substituted as a path another substituted output references" $
        let (result, events, _) =
              runRealise
                Set.empty
                [fakeNode "app" ["app-out"] [("lib", ["lib-out"])], fakeNodeWith forbidding "lib" ["lib-out"] []]
                [("app-out", ["lib-out"]), ("lib-out", [])]
                []
                "app"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "lib-out"), EvFetched (fakePath "app-out")]) (result, realiseWork events),
      runTest "under always-allow-substitutes it is substituted" $
        let (result, events, _) =
              runRealiseUnder alwaysAllowing Realise.BuildNormal (fakeWorld [("hello-out", [])] []) Set.empty [fakeNodeWith forbidding "hello" ["hello-out"] []] "hello"
         in assertEqual "realise" (Right (), [EvFetched (fakePath "hello-out")]) (result, realiseWork events),
      -- Upstream asks its substitute setting before the attribute, and
      -- while it is false starts no substitution for a derivation's
      -- outputs (DerivationGoal::haveDerivation in derivation-goal.cc).
      runTest "under substitute = false every derivation builds though a cache holds its outputs, and no cache is asked" $
        let (result, events, _) =
              runRealiseUnder noSubstituting Realise.BuildNormal (fakeWorld [("hello-out", []), ("gcc-out", [])] []) Set.empty helloAndGcc "hello"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "gcc-out", EvBuilt "hello-out"], [])
              (result, realiseWork events, [path | EvQueried path <- events]),
      runTest "under substitute = false a check of an output that is not valid asks no cache, and cannot be made" $
        let (result, events, _) =
              runRealiseUnder noSubstituting Realise.BuildCheck (fakeWorld [("hello-out", [])] []) Set.empty [fakeNode "hello" ["hello-out"] []] "hello"
         in assertEqual "check" (Left notValid, []) (messageOf result, [path | EvQueried path <- events]),
      runTest "a structured allowSubstitutes that is no Boolean stops the build, naming the derivation and the attribute as upstream does" $
        let (result, events, _) =
              runRealise Set.empty [fakeNodeWith mistyped "hello" ["hello-out"] []] [("hello-out", [])] [] "hello"
         in assertEqual
              "realise"
              (Left mistypedRefusal, [])
              (either (Left . failureText defaultStoreDir) Right result, realiseWork events),
      runTest "with several outputs it builds them all and asks no cache about any" $
        let (result, events, valid) =
              runRealise
                Set.empty
                [fakeNodeWith forbidding "pkg" ["pkg-bin", "pkg-lib"] []]
                [("pkg-bin", ["pkg-lib"]), ("pkg-lib", [])]
                []
                "pkg"
         in assertEqual
              "realise"
              (Right (), [EvBuilt "pkg-bin"], [], True)
              (result, realiseWork events, [path | EvQueried path <- events], Set.member (fakePath "pkg-lib") valid),
      -- Upstream's goal reads every option of its derivation as it starts,
      -- before it looks at the outputs or asks the settings, and nothing
      -- catches the refusal, so the call ends with no cache asked.
      runTest "it stops the build as the goal starts under every setting, whether or not the outputs are valid" $
        let nodes = [fakeNodeWith mistyped "hello" ["hello-out"] []]
            under setting valid = endedWith (runRealiseUnder (Realise.RealiseSettings Realise.NoFallback setting) Realise.BuildNormal (fakeWorld [("hello-out", [])] valid) Set.empty nodes "hello")
         in foldr
              ( \(label, setting) rest ->
                  assertEqual (label <> ", not valid") (Left mistypedRefusal, []) (under setting [])
                    `andThen` assertEqual (label <> ", valid") (Left mistypedRefusal, []) (under setting ["hello-out"])
                    `andThen` rest
              )
              Pass
              [("default", Realise.HeedAllowSubstitutes), ("always-allow-substitutes", Realise.AlwaysAllowSubstitutes), ("substitute = false", Realise.NoSubstitutes)],
      -- An input's goal starts, and reads the input's options, only once
      -- its dependent has to be built.
      runTest "an input's allowSubstitutes is read once its dependent has to be built, though the input's outputs are valid" $
        let nodes = [fakeNode "app" ["app-out"] [("hello", ["hello-out"])], fakeNodeWith mistyped "hello" ["hello-out"] []]
         in assertEqual "of a valid derivation" (Right (), []) (endedWith (runRealise Set.empty nodes [] ["app-out", "hello-out"] "app"))
              `andThen` assertEqual "of one to build" (Left mistypedRefusal, [EvQueried (fakePath "app-out")]) (endedWith (runRealise Set.empty nodes [] ["hello-out"] "app")),
      runTest "a structured allowSubstitutes that is no Boolean is refused under a line naming it, as upstream refuses it" $
        let options env = Options.derivationAttrs helloDrv (drvWith env) >>= Bifunctor.first refusalLines . Options.derivationOptions
            refusalLines refusal = Options.attributeContext refusal <> ": " <> Options.valueRefusal refusal
            refused typeName shown = Left ("while parsing attribute \"allowSubstitutes\": Expected JSON value to be of type 'boolean' but it is of type '" <> typeName <> "': " <> shown)
         in assertEqual "string" (refused "string" "\"no\"") (options mistyped)
              `andThen` assertEqual "number" (refused "number" "0") (options (structured "{\"allowSubstitutes\":0}"))
              `andThen` assertEqual "null" (refused "null" "null") (options (structured "{\"allowSubstitutes\":null}"))
              `andThen` assertEqual "list" (refused "array" "[true]") (options (structured "{\"allowSubstitutes\":[true]}"))
              `andThen` assertEqual "set" (refused "object" "{}") (options (structured "{\"allowSubstitutes\":{}}"))
              `andThen` assertEqual "the environment's" (Right (Options.DerivationOptions False)) (options (Map.singleton "allowSubstitutes" "no")),
      runTest "allowSubstitutes is read as upstream's getBoolAttr reads it" $
        let cases =
              [ ("absent", Map.empty, Realise.MaySubstitute),
                ("true as evaluation writes it", Map.singleton "allowSubstitutes" "1", Realise.MaySubstitute),
                ("false as evaluation writes it", forbidding, Realise.MustBuild),
                ("another string", Map.singleton "allowSubstitutes" "true", Realise.MustBuild),
                ("structured, absent", structured "{}", Realise.MaySubstitute),
                ("structured true", structured "{\"allowSubstitutes\":true}", Realise.MaySubstitute),
                ("structured false", structured "{\"allowSubstitutes\":false}", Realise.MustBuild),
                ("structured null", structured "null", Realise.MaySubstitute),
                ("structured, no object", structured "[false]", Realise.MaySubstitute),
                -- Structured attributes are read from the JSON alone.
                ("structured beside an environment entry", Map.union forbidding (structured "{}"), Realise.MaySubstitute)
              ] ::
                [(Text, Map.Map Text BS.ByteString, Realise.Substitutes)]
         in assertEqual
              "substitutes"
              [(label, Right allowed) | (label, _, allowed) <- cases]
              [(label, heeding env) | (label, env, _) <- cases],
      runTest "structured attributes that are not JSON are an error naming the derivation" $
        assertEqual "not-json" (Left True) (either (Left . T.isPrefixOf unreadable) Right (heeding (structured "{")))
          `andThen` assertEqual "not-utf8" (Left notUtf8) (heeding (structured "\xff")),
      -- Upstream's ParsedDerivation constructor runs for every derivation
      -- it has a goal for, before the outputs are looked at and whatever
      -- always-allow-substitutes says.
      runTest "they stop the build though the outputs are valid, and under always-allow-substitutes" $
        let nodes = [fakeNodeWith (structured "\xff") "hello" ["hello-out"] []]
            refused = (Left notUtf8, [])
         in assertEqual "valid" refused (endedWith (runRealise Set.empty nodes [] ["hello-out"] "hello"))
              `andThen` assertEqual
                "always"
                refused
                (endedWith (runRealiseUnder alwaysAllowing Realise.BuildNormal (fakeWorld [("hello-out", [])] []) Set.empty nodes "hello")),
      -- Upstream's goal types its derivation once it has read the
      -- attributes, before it looks at an output (haveDerivation in
      -- derivation-goal.cc at 2.36.0), and nothing catches the error, so
      -- the call ends.  A derivation with no output has none asked of it in
      -- a realisation, which stops before the goal reads the derivation.
      runTest "outputs that make no kind of derivation stop the call as its goal starts, whatever shape they are, though they are valid" $
        foldr
          ( \(label, outputs, refusal) rest ->
              let nodes = [untypedHello Map.empty outputs]
                  valid = map doName outputs
                  refused = (Left refusal, [])
               in assertEqual (label <> ", valid") (if null outputs then (Right (), []) else refused) (endedWith (runRealise Set.empty nodes [] valid "hello"))
                    `andThen` assertEqual (label <> ", checked") refused (endedWith (runCheck Set.empty nodes [] valid "hello"))
                    `andThen` rest
          )
          Pass
          untypedShapes,
      -- 2.36.0 makes a goal for an input, and so types it, only once its
      -- dependent has to be built.  2.24.9 and 2.34.9 hash a goal's inputs
      -- as the goal starts, which types them (staticOutputHashes, in
      -- haveDerivation and in the DerivationGoal constructor), so they
      -- refuse a valid derivation with such an input too.  Only a store
      -- changed behind its back holds one.
      runTest "an input whose outputs make no kind of derivation is typed once its dependent has to be built" $
        foldr
          ( \(label, outputs, refusal) rest ->
              let nodes = [fakeNode "app" ["app-out"] [("hello", map doName outputs)], untypedHello Map.empty outputs]
               in assertEqual (label <> ", of a valid derivation") (Right (), []) (endedWith (runRealise Set.empty nodes [] ["app-out"] "app"))
                    `andThen` assertEqual (label <> ", of one to build") (Left refusal, [EvQueried (fakePath "app-out")]) (endedWith (runRealise Set.empty nodes [] [] "app"))
                    `andThen` rest
          )
          Pass
          [shape | shape@(_, outputs, _) <- untypedShapes, not (null outputs)],
      -- The goal reads the attributes, and then types the outputs, and
      -- only then looks at which outputs are asked of the derivation.
      runTest "a derivation whose attributes cannot be read is refused for them, though its outputs make no kind of derivation" $
        let nodes = [untypedHello (structured "\xff") [addressedOutput "hello-out", fixedOutput "hello-src"]]
            badAttributes = (Left notUtf8, [])
         in assertEqual "realise" badAttributes (endedWith (runRealise Set.empty nodes [] ["hello-out", "hello-src"] "hello"))
              `andThen` assertEqual "check" badAttributes (endedWith (runCheck Set.empty nodes [] ["hello-out", "hello-src"] "hello")),
      runTest "an output the derivation lacks is asked for after its outputs are typed, so a derivation that makes no kind is refused for that" $
        let nodes = [untypedHello Map.empty [addressedOutput "hello-out", fixedOutput "hello-src"]]
            refusal = Realise.InvalidDerivation "can't mix derivation output types"
            (requested, events, _) = runRequests (fakeWorld [] []) Set.empty nodes [("hello", ["hello-man"])]
            (checked, _) = checkingNodes nodes (fakeWorld [] []) [(helloDrv, Set.singleton "hello-man")]
         in assertEqual "requests" (Left (Realise.FailedWith refusal), []) (requested, realiseWork events)
              `andThen` assertEqual "check" (Left refusal) checked,
      runTestM "in the environment only 1 allows substitutes" $
        property $
          QC.forAll (QC.oneof [pure "1", BS.pack <$> QC.listOf QC.arbitrary]) $ \value ->
            heeding (Map.singleton "allowSubstitutes" value)
              QC.=== Right (if value == "1" then Realise.MaySubstitute else Realise.MustBuild),
      runTestM "always-allow-substitutes allows a derivation whatever the options its attributes give" $
        property $
          QC.forAll genAttributes $ \attrs ->
            all ((== Realise.MaySubstitute) . Realise.substitutesAllowed Realise.AlwaysAllowSubstitutes) (Options.derivationOptions attrs),
      runTestM "substitute = false forbids a derivation whatever the options its attributes give" $
        property $
          QC.forAll genAttributes $ \attrs ->
            all ((== Realise.MustBuild) . Realise.substitutesAllowed Realise.NoSubstitutes) (Options.derivationOptions attrs),
      runTestM "a structured allowSubstitutes is read when it is a Boolean and refused naming its type otherwise" $
        property $
          QC.forAll (genJson 2) $ \value ->
            Options.derivationOptions (Options.AttrsInJson (JsonObject (Map.singleton "allowSubstitutes" value)))
              QC.=== case value of
                JsonBool allowed -> Right (Options.DerivationOptions allowed)
                _ -> Left (Options.AttributeRefusal "allowSubstitutes" ("Expected JSON value to be of type 'boolean' but it is of type '" <> jsonTypeName value <> "': " <> jsonText value)),
      -- Upstream's bmCheck.  A valid output's substitution goal ends at
      -- once (PathSubstitutionGoal::init), so the cache that holds hello
      -- is never asked about it, and gaveUpOnSubstitution gives the input
      -- an ordinary goal.
      runTest "a check realises the inputs of a valid root, builds the root again and asks no cache about it" $
        let (result, events, _) = runCheck Set.empty helloAndGcc [("hello-out", []), ("gcc-out", [])] ["hello-out"] "hello"
         in assertEqual
              "check"
              (Right (), [EvFetched (fakePath "gcc-out"), EvChecked "hello-out"], False)
              (result, realiseWork events, EvQueried helloOut `elem` events),
      runTest "a check builds an input no cache holds, and never the root" $
        let (result, events, _) = runCheck Set.empty helloAndGcc [] ["hello-out"] "hello"
         in assertEqual "check" (Right (), [EvBuilt "gcc-out", EvChecked "hello-out"]) (result, realiseWork events),
      runTest "an input that is valid is not built again" $
        let (result, events, _) = runCheck Set.empty helloAndGcc [] ["hello-out", "gcc-out"] "hello"
         in assertEqual "check" (Right (), [EvChecked "hello-out"]) (result, realiseWork events),
      -- registerOutputs raises NotDeterministic, and failingExitStatus
      -- gives the build that ends in it its own status.
      runTest "a rebuilt output that differs stops the check with upstream's message and status" $
        let (result, events, _) =
              runCheckIn Realise.NoFallback (fakeWorld [] ["hello-out"]) {fwUnstable = Set.singleton helloOut} Set.empty [fakeNode "hello" ["hello-out"] []] "hello"
            differs = Realise.NotDeterministic helloDrv helloOut Realise.RebuildDiscarded
         in assertEqual "check" (Left differs, [EvChecked "hello-out"]) (result, realiseWork events)
              `andThen` assertEqual
                "message"
                ("derivation '" <> helloDrvText <> "' may not be deterministic: output \"" <> T.pack (storePathToFilePath defaultStoreDir helloOut) <> "\" differs")
                (failureText defaultStoreDir differs)
              `andThen` assertEqual "status" 104 (Realise.realiseFailureStatus differs),
      -- printStorePath for the derivation, toRealPath for the output.
      runTest "the output that differs is named where the store's files are, and the derivation under the store's own directory" $
        assertEqual
          "message"
          ("derivation '" <> helloDrvText <> "' may not be deterministic: output \"" <> T.pack (storePathToFilePath elsewhere helloOut) <> "\" differs")
          (failureText elsewhere (Realise.NotDeterministic helloDrv helloOut Realise.RebuildDiscarded)),
      -- Upstream under keep-failed moves the rebuild to the output's path
      -- with .check after it, which its message names, and the status is
      -- the same.
      runTest "a rebuild kept beside the output is named in the message as the output's path with .check after it" $
        let kept = Realise.NotDeterministic helloDrv helloOut Realise.RebuildKept
            outPath = T.pack (storePathToFilePath elsewhere helloOut)
         in assertEqual
              "message"
              ("derivation '" <> helloDrvText <> "' may not be deterministic: output \"" <> outPath <> "\" differs from \"" <> outPath <> ".check\"")
              (failureText elsewhere kept)
              `andThen` assertEqual "path" (T.unpack outPath <> ".check") (Realise.checkedOutputPath elsewhere helloOut)
              `andThen` assertEqual "status" 104 (Realise.realiseFailureStatus kept),
      -- Upstream adds the count of the lines, each after "> ", and the
      -- command that shows the whole log, which is nix-store -l unless the
      -- nix-command feature is on, and adds nothing for a log with no line.
      runTest "the tail of a build log is added as upstream words it, naming the command that shows all of it" $
        let drv = fakePath "b.drv"
            spelled = TE.encodeUtf8 ("/nix/store/" <> T.replicate 32 "b" <> "-b.drv")
         in assertEqual "no line" "" (Realise.buildLogTailMessage Realise.NixLog drv [])
              `andThen` assertEqual
                "one line"
                ("\nLast 1 log lines:\n> only\nFor full logs, run:\n  nix log " <> spelled)
                (Realise.buildLogTailMessage Realise.NixLog drv ["only"])
              `andThen` assertEqual
                "lines, without nix-command"
                ("\nLast 2 log lines:\n> first\n> second\nFor full logs, run:\n  nix-store -l " <> spelled)
                (Realise.buildLogTailMessage Realise.NixStoreLog drv ["first", "second"])
              `andThen` assertEqual
                "a line that is not UTF-8"
                ("\nLast 1 log lines:\n> caf\xE9\nFor full logs, run:\n  nix-store -l " <> spelled)
                (Realise.buildLogTailMessage Realise.NixStoreLog drv ["caf\xE9"]),
      -- Which output a rebuild finds different, and in what order it
      -- compares them, is the check effect's to say ("builder/check" pins
      -- the real one); the failure only passes its answer on.
      -- Upstream composes the status from what its worker recorded of the
      -- failure: a permanent failure 100, a builder a limit stopped 101, a
      -- hash mismatch 102, a build it refused to run 100 as a permanent
      -- failure, anything it records nothing of 1.
      runTest "a failed build exits with the status upstream composes from what its worker records" $
        assertEqual "permanent" 100 (Realise.realiseFailureStatus (Realise.BuildFailed Realise.PermanentFault ""))
          `andThen` assertEqual "timed out" 101 (Realise.realiseFailureStatus (Realise.BuildFailed Realise.TimedOutFault ""))
          `andThen` assertEqual "hash mismatch" 102 (Realise.realiseFailureStatus (Realise.FixedOutputRejected Realise.HashMismatchFault ""))
          `andThen` assertEqual "refused to run" 100 (Realise.realiseFailureStatus (Realise.BuildFailed Realise.InputRejectedFault ""))
          `andThen` assertEqual "transient" 1 (Realise.realiseFailureStatus (Realise.BuildFailed Realise.TransientFault ""))
          `andThen` assertEqual "rejected outputs" 1 (Realise.realiseFailureStatus (Realise.BuildFailed Realise.OutputRejectedFault ""))
          `andThen` assertEqual "another refusal of a fixed output" 1 (Realise.realiseFailureStatus (Realise.FixedOutputRejected Realise.OutputRejectedFault ""))
          `andThen` assertEqual "an error that ends the build" 1 (Realise.realiseFailureStatus (Realise.BuildErrored "")),
      runTest "the output the check effect finds different is the one the failure names" $
        let (result, _, _) =
              runCheckIn
                Realise.NoFallback
                (fakeWorld [] ["pkg-bin", "pkg-lib"]) {fwUnstable = Set.singleton (fakePath "pkg-lib")}
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
                "pkg"
         in assertEqual "check" (Left (Realise.NotDeterministic (fakePath "pkg.drv") (fakePath "pkg-lib") Realise.RebuildDiscarded)) result,
      -- Upstream's goal for a derivation it cannot load fails; a check
      -- that built nothing again and compared nothing has not passed.
      runTest "a check of a root the graph does not hold fails, where a build of one realises nothing and succeeds" $
        let (checked, events, _) = runCheck Set.empty [] [] [] "hello"
            (built, _, _) = runRealise Set.empty [] [] [] "hello"
         in assertEqual "check" (Left ("cannot build missing derivation '" <> helloDrvText <> "'"), []) (messageOf checked, events)
              `andThen` assertEqual "failure" (Left (Realise.MissingDerivation helloDrv)) checked
              `andThen` assertEqual "build" (Right ()) built,
      -- haveDerivation starts the substitution goals whatever the mode,
      -- and the check goes on once they have made the outputs valid.
      runTest "a check substitutes a root that is not valid, realises its inputs, then builds it again" $
        let (result, events, _) = runCheck Set.empty helloAndGcc [("hello-out", []), ("gcc-out", [])] [] "hello"
         in assertEqual
              "check"
              (Right (), [EvFetched helloOut, EvFetched (fakePath "gcc-out"), EvChecked "hello-out"])
              (result, realiseWork events),
      runTest "of two outputs only the one that is not valid is fetched before the check" $
        let (result, events, _) =
              runCheck Set.empty [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []] [("pkg-bin", []), ("pkg-lib", [])] ["pkg-bin"] "pkg"
         in assertEqual "check" (Right (), [EvFetched (fakePath "pkg-lib"), EvChecked "pkg-bin"]) (result, realiseWork events),
      -- outputsSubstitutionTried throws before gaveUpOnSubstitution, so no
      -- input is looked at.
      runTest "a root no cache holds cannot be checked, and nothing is asked about its inputs or built" $
        let (result, events, _) = runCheck Set.empty helloAndGcc [("gcc-out", [])] [] "hello"
         in assertEqual
              "check"
              (Left notValid, [], False)
              (messageOf result, realiseWork events, EvQueried (fakePath "gcc-out") `elem` events)
              `andThen` assertEqual "status" (Left 1) (either (Left . Realise.realiseFailureStatus) Right result),
      runTest "one output of two that no cache holds leaves nothing to check" $
        let (result, events, _) = runCheck Set.empty [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []] [] ["pkg-bin"] "pkg"
         in assertEqual "check" (Left (Realise.OutputsNotValid (fakePath "pkg.drv")), []) (result, realiseWork events),
      -- outputsSubstitutionTried throws once every goal has ended, lib's
      -- having registered it.
      runTest "of two outputs that are not valid, the one a cache holds is substituted, and the other leaves nothing to check" $
        let (result, events, valid) = runCheck Set.empty [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []] [("pkg-lib", [])] [] "pkg"
         in assertEqual
              "check"
              (Left (Realise.OutputsNotValid (fakePath "pkg.drv")), [EvFetched (fakePath "pkg-lib")], True)
              (result, realiseWork events, Set.member (fakePath "pkg-lib") valid),
      -- nix-build asks a check of the output it selected alone, and
      -- upstream's goal for an output looks at that output alone
      -- (DerivationGoal::checkPathValidity at 2.36.0, the wanted outputs'
      -- statuses at 2.24.9).
      runTest "a check of one output of two needs that one valid, asks no cache about the other, and is handed the output asked" $
        let (checked, ended) = checkingEach (fakeWorld [("pkg-lib", [])] ["pkg-bin"]) [(pkgDrv, Set.singleton "pkg-bin")]
         in assertEqual "checked" (Right (Map.singleton pkgDrv (Realise.RequestRealised Realise.Checked))) checked
              `andThen` assertEqual "work" [EvChecked "pkg-bin"] (realiseWork (reverse (fwEvents ended)))
              `andThen` assertEqual "asked about the other" False (EvQueried (fakePath "pkg-lib") `elem` fwEvents ended)
              `andThen` assertEqual "handed" [("pkg-bin", "pkg-bin" :| [])] (fwCheckedFor ended),
      -- Upstream's worker keeps one goal to build a derivation whichever
      -- of its outputs are asked, so requests for one derivation are one
      -- check of it.
      runTest "requests for two outputs of one derivation are one check of it, handed both" $
        let (checked, ended) = checkingEach (fakeWorld [] ["pkg-bin", "pkg-lib"]) [(pkgDrv, Set.singleton "pkg-lib"), (pkgDrv, Set.singleton "pkg-bin")]
         in assertEqual "checked" (Right (Map.singleton pkgDrv (Realise.RequestRealised Realise.Checked))) checked
              `andThen` assertEqual "handed" [("pkg-bin", "pkg-bin" :| ["pkg-lib"])] (fwCheckedFor ended),
      runTest "requests for two outputs of one derivation, one of them not valid, leave nothing to check" $
        let (checked, ended) = checkingEach (fakeWorld [] ["pkg-bin"]) [(pkgDrv, Set.singleton "pkg-bin"), (pkgDrv, Set.singleton "pkg-lib")]
         in assertEqual "checked" (Left (Realise.OutputsNotValid pkgDrv), []) (checked, realiseWork (fwEvents ended)),
      -- Upstream's goal for a derivation takes it that some output is
      -- asked of it (DerivationTrampolineGoal::haveDerivation in
      -- derivation-trampoline-goal.cc at 2.36.0), and a request names at
      -- least one there.  A caller of realiseEach can ask for none.
      runTest "a check request that asks for no output fails as a build that makes none does, before anything is done" $
        let (checked, ended) = checkingEach (fakeWorld [] ["pkg-bin", "pkg-lib"]) [(pkgDrv, Set.empty)]
         in assertEqual "checked" (Left (Realise.BuildErrored "no outputs defined"), []) (checked, fwEvents ended),
      runTest "a check of the one output of two that is not valid, and that no cache holds, leaves nothing to check" $
        let (checked, ended) = checkingEach (fakeWorld [] ["pkg-bin"]) [(pkgDrv, Set.singleton "pkg-lib")]
         in assertEqual "checked" (Left (Realise.OutputsNotValid pkgDrv), []) (checked, realiseWork (fwEvents ended)),
      runTest "a check of an output the derivation does not have fails as upstream's goal for it does, before anything is done" $
        let (checked, ended) = checkingEach (fakeWorld [] ["pkg-bin", "pkg-lib"]) [(pkgDrv, Set.fromList ["pkg-bin", "pkg-dev"])]
         in assertEqual "checked" (Left (Realise.MissingOutputs pkgDrv ("pkg-dev" :| [])), []) (checked, realiseWork (fwEvents ended))
              `andThen` assertEqual
                "message"
                (Left ("derivation '/nix/store/" <> T.replicate 32 "p" <> "-pkg.drv' does not have wanted outputs 'pkg-dev'"))
                (messageOf checked),
      -- Upstream has a goal for each output asked, and the first of
      -- them, in the order of the outputs' names, is the one whose
      -- failure ends the call (DerivationGoal::checkPathValidity at
      -- 2.36.0).
      runTest "a check of two outputs the derivation does not have names the first of them in the order of their names" $
        let (checked, _) = checkingEach (fakeWorld [] ["pkg-bin", "pkg-lib"]) [(pkgDrv, Set.fromList ["pkg-bin", "pkg-zed", "pkg-dev"])]
         in assertEqual
              "message"
              (Left ("derivation '/nix/store/" <> T.replicate 32 "p" <> "-pkg.drv' does not have wanted outputs 'pkg-dev'"))
              (messageOf checked),
      runTest "a root that forbids substitutes is not fetched to be checked" $
        let (result, events, _) =
              runCheck Set.empty [fakeNodeWith forbidding "hello" ["hello-out"] []] [("hello-out", [])] [] "hello"
         in assertEqual "check" (Left notValid, []) (messageOf result, events),
      runTest "a substitute that fails stops a check as it stops a build, and under fallback leaves nothing to check" $
        let broken = (fakeWorld [("hello-out", [])] []) {fwBroken = Set.singleton helloOut}
            stopped fallback =
              let (result, events, _) = runCheckIn fallback broken Set.empty helloAndGcc "hello"
               in (result, realiseWork events)
         in assertEqual "no fallback" (Left (Realise.SubstitutesFailed helloDrv), []) (stopped Realise.NoFallback)
              `andThen` assertEqual "fallback" (Left (Realise.OutputsNotValid helloDrv), []) (stopped Realise.BuildFromSource),
      runTest "a cache that cannot be asked stops a check" $
        let unreachable = (fakeWorld [] []) {fwUnreachable = Set.singleton helloOut}
            (result, events, _) = runCheckIn Realise.NoFallback unreachable Set.empty helloAndGcc "hello"
         in assertEqual "check" (Left (Realise.CacheQueryFailed (fakeQueryFailure helloOut)), []) (result, realiseWork events),
      -- The error for outputs that are not valid comes before the inputs:
      -- lib is not built to fill the hole, and hello is asked about once.
      runTest "a substitute with a hole in its closure stops a check before the inputs" $
        let (result, events, _) =
              runCheck Set.empty [fakeNode "hello" ["hello-out"] [("lib", ["lib-out"])], fakeNode "lib" ["lib-out"] []] [("hello-out", ["lib-out"])] [] "hello"
         in assertEqual
              "check"
              (Left (Realise.OutputsNotValid helloDrv), [], 1 :: Int)
              (result, realiseWork events, length [() | EvQueried path <- events, path == helloOut]),
      runTest "a failed input stops the check before the root is built again" $
        let (result, events, _) = runCheck (Set.singleton "gcc-out") helloAndGcc [] ["hello-out"] "hello"
         in assertEqual "check" (Left (Realise.BuildFailed Realise.PermanentFault "building gcc-out failed"), []) (result, realiseWork events),
      runTest "a rebuild that fails stops the check with the builder's report, and the status of a failed build" $
        let (result, events, _) = runCheck (Set.singleton "hello-out") helloAndGcc [] ["hello-out", "gcc-out"] "hello"
            failed = Realise.BuildFailed Realise.PermanentFault "building hello-out failed"
         in assertEqual "check" (Left failed, [EvChecked "hello-out"]) (result, realiseWork events)
              `andThen` assertEqual "status" 100 (Realise.realiseFailureStatus failed),
      runTest "a check reads allowSubstitutes though the outputs are valid, as a build does" $
        let nodes = [fakeNodeWith mistyped "hello" ["hello-out"] []]
            (checked, events, _) = runCheck Set.empty nodes [] ["hello-out"] "hello"
            (built, _, _) = runRealise Set.empty nodes [] ["hello-out"] "hello"
         in assertEqual "check" (Left mistypedRefusal, []) (messageOf checked, events)
              `andThen` assertEqual "build" (Left mistypedRefusal) (messageOf built),
      runTest "a rebuilt output that differs and a builder that fails have statuses of their own, and every other failure 1" $
        assertEqual
          "statuses"
          [104, 100, 1, 1, 1, 1, 1, 1, 1, 1]
          ( map
              Realise.realiseFailureStatus
              [ Realise.NotDeterministic helloDrv helloOut Realise.RebuildDiscarded,
                Realise.BuildFailed Realise.PermanentFault "",
                Realise.CacheQueryFailed "",
                Realise.SubstitutesFailed helloDrv,
                Realise.InvalidDerivation "",
                Realise.OutputsNotValid helloDrv,
                Realise.MissingDerivation helloDrv,
                Realise.MissingOutputs helloDrv ("dev" :| []),
                Realise.MissingSource helloOut helloDrv,
                Realise.SourcesFailed helloDrv (derivationOf "hello") (helloOut :| [])
              ]
          ),
      -- realiseContext asks for one output of a derivation (primops.cc),
      -- and the goal it gets substitutes the outputs it wants alone
      -- (DerivationGoal::haveDerivation).
      runTest "a request for one output of three substitutes it alone, asks about no other, and builds nothing" $
        let (result, events, final) =
              runRequests (fakeWorld [("lib-out", []), ("lib-dev", []), ("lib-doc", [])] []) Set.empty [threeOutputLib] [("lib", ["lib-dev"])]
         in assertEqual
              "requests"
              (Right (), [EvFetched (fakePath "lib-dev")], [fakePath "lib-dev"], Set.singleton (fakePath "lib-dev"))
              (result, realiseWork events, [path | EvQueried path <- events], fwValid final),
      -- One worker keeps one goal for a derivation, whichever request
      -- reaches it (Worker::makeDerivationGoalCommon in worker.cc at
      -- 2.24.9, Worker::initGoalIfNeeded at 2.36.0).
      runTest "an input two requests share is realised once" $
        let (result, events, _) =
              runRequests
                (fakeWorld [] [])
                Set.empty
                [ fakeNode "left" ["left-out"] [("base", ["base-out"])],
                  fakeNode "right" ["right-out"] [("base", ["base-out"])],
                  fakeNode "base" ["base-out"] []
                ]
                [("left", ["left-out"]), ("right", ["right-out"])]
         in assertEqual
              "requests"
              (Right (), [EvBuilt "base-out", EvBuilt "left-out", EvBuilt "right-out"])
              (result, realiseWork events),
      runTest "two requests for outputs of one derivation are realised as one request for both" $
        let (result, events, _) =
              runRequests
                (fakeWorld [("pkg-bin", []), ("pkg-lib", [])] [])
                Set.empty
                [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
                [("pkg", ["pkg-lib"]), ("pkg", ["pkg-bin"])]
         in assertEqual
              "requests"
              (Right (), [EvFetched (fakePath "pkg-bin"), EvFetched (fakePath "pkg-lib")])
              (result, realiseWork events),
      -- A failed goal ends every other unless keep-going is set
      -- (Worker::removeGoal in worker.cc), and buildPaths then names every
      -- request its worker did not finish (entry-points.cc).
      runTest "a request that fails leaves the ones after it unrealised, and the call names each" $
        let (result, events, _) =
              runRequests
                (fakeWorld [] [])
                (Set.singleton "a-out")
                [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] [], fakeNode "c" ["c-out"] []]
                [("c", ["c-out"]), ("a", ["a-out"]), ("b", ["b-out"])]
            leaving = Realise.FailedLeaving (Realise.BuildFailed Realise.PermanentFault "building a-out failed") Realise.InRequest (fakePath "a.drv") (fakePath "b.drv" :| [fakePath "c.drv"]) []
         in assertEqual "requests" (Left leaving, []) (result, realiseWork events)
              `andThen` assertEqual
                "message"
                ("build of " <> T.intercalate ", " ["'/nix/store/" <> T.replicate 32 name <> "-" <> name <> ".drv'" | name <- ["a", "b", "c"]] <> " failed")
                (requestsFailureText defaultStoreDir leaving)
              `andThen` assertEqual "status" 100 (Realise.requestsFailureStatus leaving),
      runTest "a request that fails once every other is realised is reported as its own failure" $
        let (result, events, _) =
              runRequests (fakeWorld [] []) (Set.singleton "b-out") [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] []] [("a", ["a-out"]), ("b", ["b-out"])]
         in assertEqual "requests" (Left (Realise.FailedWith (Realise.BuildFailed Realise.PermanentFault "building b-out failed")), [EvBuilt "a-out"]) (result, realiseWork events),
      -- The worker's first pass finishes a goal whose outputs are valid
      -- (Worker::run in worker.cc), before any build can fail.
      runTest "a request whose outputs are valid is realised before the others, and a failure does not name it" $
        let nodes = [fakeNode "a" ["a-out"] [], fakeNode "z" ["z-out"] []]
            failure = Realise.BuildFailed Realise.PermanentFault "building a-out failed"
            (result, events, _) = runRequests (fakeWorld [] ["z-out"]) (Set.singleton "a-out") nodes [("a", ["a-out"]), ("z", ["z-out"])]
            (each, _) =
              runState
                (Realise.realiseEach (Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes) Realise.BuildNormal (fakeRealiseEffects (Set.singleton "a-out")) (DepGraph.DepGraph (Map.fromList nodes)) [(fakePath (name <> ".drv"), Set.singleton (name <> "-out")) | name <- ["a", "z"]])
                (fakeWorld [] ["z-out"])
         in assertEqual
              "requests"
              (Left (Realise.FailedWith failure), [])
              (result, realiseWork events)
              `andThen` assertEqual
                "how each ended"
                (Right (Map.fromList [(fakePath "a.drv", Realise.RequestFailed failure []), (fakePath "z.drv", Realise.RequestRealised Realise.AlreadyValid)]))
                each,
      -- c's goal is b's input goal, so it is done when d's build fails.  d is
      -- an input no request asked for, so b's request is the one reported,
      -- as not built for it.
      runTest "a request realised as an input of one that fails is not named among those it leaves" $
        let (result, events, _) =
              runRequests
                (fakeWorld [] [])
                (Set.singleton "d-out")
                [fakeNode "b" ["b-out"] [("c", ["c-out"]), ("d", ["d-out"])], fakeNode "c" ["c-out"] [], fakeNode "d" ["d-out"] []]
                [("b", ["b-out"]), ("c", ["c-out"])]
            failed = Realise.BuildFailed Realise.PermanentFault "building d-out failed"
            beneath = Realise.FailedBeneath (fakePath "b.drv") (DepGraph.dnDerivation (snd (fakeNode "b" ["b-out"] []))) failed [Realise.GoalFailed failed]
         in assertEqual "requests" (Left beneath, [EvBuilt "c-out"]) (result, realiseWork events)
              `andThen` assertEqual
                "message"
                ("Cannot build '/nix/store/" <> T.replicate 32 "b" <> "-b.drv'.\nReason: 1 dependency failed.\nOutput paths:\n  /nix/store/" <> T.replicate 32 "b" <> "-b-out")
                (requestsFailureText defaultStoreDir beneath)
              `andThen` assertEqual "status" 100 (Realise.requestsFailureStatus beneath),
      -- Upstream's worker logs the failure that left requests unrealised
      -- before it fails naming them, and, for a request not built because
      -- an input failed, the report that a dependency failed after the
      -- input's own failure.
      runTest "a failure that leaves requests unrealised is logged, and one in an input also the report that the request was not built" $
        let cause = Realise.BuildFailed Realise.PermanentFault "building d-out failed"
            request = fakePath "b.drv"
            others = fakePath "z.drv" :| []
            drv = DepGraph.dnDerivation (snd (fakeNode "b" ["b-out"] []))
         in assertEqual "own" ["building d-out failed"] (requestsLogText defaultStoreDir (Realise.FailedLeaving cause Realise.InRequest request others []))
              `andThen` assertEqual
                "input"
                ["building d-out failed", Realise.dependencyFailedMessage request (Just drv)]
                (requestsLogText defaultStoreDir (Realise.FailedLeaving cause (Realise.InInput drv) request others [Realise.GoalFailed cause])),
      runTest "a request that fails in an input no request asked for, with another request unrealised, is reported as failing beneath it, naming both" $
        let nodes = [fakeNode "b" ["b-out"] [("d", ["d-out"])], fakeNode "d" ["d-out"] [], fakeNode "z" ["z-out"] []]
            (result, _, _) = runRequests (fakeWorld [] []) (Set.singleton "d-out") nodes [("b", ["b-out"]), ("z", ["z-out"])]
            drv = DepGraph.dnDerivation (snd (fakeNode "b" ["b-out"] []))
            failed = Realise.BuildFailed Realise.PermanentFault "building d-out failed"
         in assertEqual
              "requests"
              (Left (Realise.FailedLeaving failed (Realise.InInput drv) (fakePath "b.drv") (fakePath "z.drv" :| []) [Realise.GoalFailed failed]))
              result,
      runTest "a request whose own derivation fails is reported as that failure, not as one beneath it" $
        let (result, _, _) =
              runRequests (fakeWorld [] []) (Set.singleton "b-out") [fakeNode "b" ["b-out"] [("c", ["c-out"])], fakeNode "c" ["c-out"] []] [("b", ["b-out"])]
         in assertEqual "requests" (Left (Realise.FailedWith (Realise.BuildFailed Realise.PermanentFault "building b-out failed"))) result,
      -- An input's goal is waited on, so upstream's goal logs its failure
      -- whatever asked for the build; a request's own failure is the
      -- call's, which is not logged first.
      runTest "the failure of an input that left a request unrealised is what a call or a request logs, and no other failure is" $
        let cause = Realise.BuildFailed Realise.PermanentFault "building d-out failed"
            request = fakePath "b.drv"
            drv = DepGraph.dnDerivation (snd (fakeNode "b" ["b-out"] []))
         in assertEqual "beneath" ["building d-out failed"] (requestsLogText defaultStoreDir (Realise.FailedBeneath request drv cause [Realise.GoalFailed cause]))
              `andThen` assertEqual "its own" [] (requestsLogText defaultStoreDir (Realise.FailedWith cause))
              `andThen` assertEqual "outcome beneath" ["building d-out failed"] (outcomeLogText defaultStoreDir (Realise.RequestDependencyFailed (fakePath "d.drv") cause [Realise.GoalFailed cause]))
              `andThen` assertEqual "outcome failed" [] (outcomeLogText defaultStoreDir (Realise.RequestFailed cause []))
              `andThen` assertEqual "outcome realised" [] (outcomeLogText defaultStoreDir (Realise.RequestRealised Realise.Built)),
      -- A failure rises through each derivation that waited on it, and the
      -- goal of each logs the report that its derivation was not built,
      -- innermost first, before the call fails with the request's own.
      runTest "a failure that rises through derivations between its own and the request's logs a report for each, innermost first" $
        let nodes = [fakeNode "r" ["r-out"] [("a", ["a-out"])], fakeNode "a" ["a-out"] [("b", ["b-out"])], fakeNode "b" ["b-out"] []]
            (result, _, _) = runRequests (fakeWorld [] []) (Set.singleton "b-out") nodes [("r", ["r-out"])]
            failed = Realise.BuildFailed Realise.PermanentFault "building b-out failed"
            beneath = Realise.FailedBeneath (fakePath "r.drv") (derivationOf "r") failed [Realise.GoalFailed failed, Realise.GoalNotBuilt (fakePath "a.drv") (derivationOf "a")]
         in assertEqual "requests" (Left beneath) result
              `andThen` assertEqual "log" ["building b-out failed", Realise.dependencyFailedMessage (fakePath "a.drv") (Just (derivationOf "a"))] (requestsLogText defaultStoreDir beneath)
              `andThen` assertEqual "message" (Realise.dependencyFailedMessage (fakePath "r.drv") (Just (derivationOf "r"))) (requestsFailureText defaultStoreDir beneath),
      runTest "a request's outcome logs a report for each derivation its input's failure rose through" $
        let nodes = [fakeNode "r" ["r-out"] [("a", ["a-out"])], fakeNode "a" ["a-out"] [("b", ["b-out"])], fakeNode "b" ["b-out"] []]
            (outcomes, _) = runEach ["b-out"] nodes ["r"]
            failed = Realise.BuildFailed Realise.PermanentFault "building b-out failed"
            outcome = Realise.RequestDependencyFailed (fakePath "b.drv") failed [Realise.GoalFailed failed, Realise.GoalNotBuilt (fakePath "a.drv") (derivationOf "a")]
         in assertEqual "outcomes" (Right (Map.singleton (fakePath "r.drv") outcome)) outcomes
              `andThen` assertEqual "log" ["building b-out failed", Realise.dependencyFailedMessage (fakePath "a.drv") (Just (derivationOf "a"))] (outcomeLogText defaultStoreDir outcome),
      -- Another goal waits on a request's goal when that request's
      -- derivation is an input of another request, so the goal logs its
      -- failure as it fails, and the call logs it again naming the requests
      -- it left unfinished.  The failure recorded for a request that was
      -- never finished has no message, and is not logged.
      runTest "a failure of a request that another request waits on is logged by its goal and again by the call" $
        let failed = Realise.BuildFailed Realise.PermanentFault "building b-out failed"
            failedA = Realise.BuildFailed Realise.PermanentFault "building a-out failed"
            logged = either (requestsLogText defaultStoreDir) (const [])
            ownInput = [fakeNode "a" ["a-out"] [("b", ["b-out"])], fakeNode "b" ["b-out"] []]
            asInput = [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] [("a", ["a-out"])]]
            (waitsOn, _, _) = runRequests (fakeWorld [] []) (Set.singleton "b-out") ownInput [("a", ["a-out"]), ("b", ["b-out"])]
            (waitedOn, _, _) = runRequests (fakeWorld [] []) (Set.singleton "a-out") asInput [("a", ["a-out"]), ("b", ["b-out"])]
            (apart, _, _) = runRequests (fakeWorld [] []) (Set.singleton "a-out") [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] []] [("a", ["a-out"]), ("b", ["b-out"])]
         in assertEqual "the request needs the one that fails" (Left (Realise.FailedLeaving failed Realise.InRequest (fakePath "b.drv") (fakePath "a.drv" :| []) [Realise.GoalFailed failed])) waitsOn
              `andThen` assertEqual "its log" ["building b-out failed", "building b-out failed"] (logged waitsOn)
              `andThen` assertEqual "the one that fails is needed by the other" (Left (Realise.FailedLeaving failedA Realise.InRequest (fakePath "a.drv") (fakePath "b.drv" :| []) [Realise.GoalFailed failedA])) waitedOn
              `andThen` assertEqual "its log" ["building a-out failed", "building a-out failed"] (logged waitedOn)
              `andThen` assertEqual "nothing waits on the one that fails" ["building a-out failed"] (logged apart),
      -- The first requested goal to fail ends the worker, so a request
      -- between the request being realised and the failure is where it ends:
      -- its goal logs the report that it was not built, since the request
      -- being realised waits on it, and the call logs it again.
      runTest "a failure that rises to a request another request waits on ends the call there" $
        let nodes = [fakeNode "a" ["a-out"] [("b", ["b-out"])], fakeNode "b" ["b-out"] [("c", ["c-out"])], fakeNode "c" ["c-out"] []]
            (result, _, _) = runRequests (fakeWorld [] []) (Set.singleton "c-out") nodes [("a", ["a-out"]), ("b", ["b-out"])]
            failed = Realise.BuildFailed Realise.PermanentFault "building c-out failed"
            notBuilt = Realise.GoalNotBuilt (fakePath "b.drv") (derivationOf "b")
            leaving = Realise.FailedLeaving failed (Realise.InInput (derivationOf "b")) (fakePath "b.drv") (fakePath "a.drv" :| []) [Realise.GoalFailed failed, notBuilt]
            report = Realise.dependencyFailedMessage (fakePath "b.drv") (Just (derivationOf "b"))
         in assertEqual "requests" (Left leaving) result
              `andThen` assertEqual "log" ["building c-out failed", report, report] (requestsLogText defaultStoreDir leaving),
      -- An error a build is ended by that upstream's goals throw is not a
      -- goal's failure: it leaves the call as it is, though it arose in an
      -- input, and no request is reported not built for it.
      runTest "an error that ends an input's build ends the call as it is, and leaves no request unbuilt" $
        let nodes = [fakeNode "b" ["b-out"] [("d", ["d-out"])], fakeNode "d" ["d-out"] []]
            effects = (fakeRealiseEffects Set.empty) {Realise.reBuild = \_ _ _ -> pure (Left (Realise.BuildThrew "the sandbox could not be made"))}
            settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            graph = DepGraph.DepGraph (Map.fromList nodes)
            requests = [(fakePath "b.drv", Set.singleton "b-out")]
            thrown = Realise.BuildErrored "the sandbox could not be made"
            (required, _) = runState (Realise.realiseRequests settings effects graph requests) (fakeWorld [] [])
            (each, _) = runState (Realise.realiseEach settings Realise.BuildNormal effects graph requests) (fakeWorld [] [])
         in assertEqual "requests" (Left (Realise.FailedWith thrown)) required
              `andThen` assertEqual "each" (Left thrown) each
              `andThen` assertEqual "message" "the sandbox could not be made" (failureText defaultStoreDir thrown)
              `andThen` assertEqual "status" 1 (Realise.realiseFailureStatus thrown),
      -- A failed query is rethrown out of the worker
      -- (PathSubstitutionGoal::init in substitution-goal.cc at 2.24.9,
      -- PathSubstitutionGoal::substitute at 2.36.0), so buildPaths does
      -- not catch it.
      runTest "a cache that cannot be asked stops the call and is reported as it is, though requests are left" $
        let (result, events, _) =
              runRequests
                (fakeWorld [] []) {fwUnreachable = Set.singleton (fakePath "a-out")}
                Set.empty
                [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] []]
                [("a", ["a-out"]), ("b", ["b-out"])]
         in assertEqual
              "requests"
              (Left (Realise.FailedWith (Realise.CacheQueryFailed (fakeQueryFailure (fakePath "a-out")))), [])
              (result, realiseWork events),
      -- checkPathValidity throws in the worker's first pass
      -- (derivation-goal.cc), before any goal has built.
      runTest "a request for an output its derivation lacks stops the call before any request is realised" $
        let (result, events, _) =
              runRequests (fakeWorld [] []) Set.empty [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] []] [("a", ["a-out"]), ("b", ["b-man"])]
         in assertEqual "requests" (Left (Realise.FailedWith (Realise.MissingOutputs (fakePath "b.drv") ("b-man" :| []))), []) (result, realiseWork events)
              `andThen` assertEqual
                "message"
                (Left ("derivation '/nix/store/" <> T.replicate 32 "b" <> "-b.drv' does not have wanted outputs 'b-man'"))
                (either (Left . requestsFailureText defaultStoreDir) Right result),
      -- Upstream's worker takes its goals by key, the derivation's name
      -- and then its path (DerivationGoal::key in derivation-goal.cc):
      -- here the name and the path disagree.
      runTest "of two requests for outputs their derivations lack, the call reports the one named first, not the one whose path sorts first" $
        let first = StorePath (T.replicate 32 "z") "a.drv"
            second = StorePath (T.replicate 32 "b") "b.drv"
            at path (_, node) = (path, node)
            graph = DepGraph.DepGraph (Map.fromList [at first (fakeNode "a" ["a-out"] []), at second (fakeNode "b" ["b-out"] [])])
            settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            (result, _) = runState (Realise.realiseRequests settings (fakeRealiseEffects Set.empty) graph [(second, Set.singleton "b-man"), (first, Set.fromList ["a-man", "a-zed"])]) (fakeWorld [] [])
         in assertEqual "requests" (Left (Realise.FailedWith (Realise.MissingOutputs first ("a-man" :| ["a-zed"])))) result,
      -- A derivation's outputs are kept by output name, dev before out,
      -- where upstream's worker runs their substitution goals by key, the
      -- path's name and then the path (PathSubstitutionGoal::key in
      -- substitution-goal.hh).  An out path's name is the derivation's own,
      -- so it comes first, though its path sorts after dev's here.
      runTest "a derivation's missing outputs are asked of the caches in the order upstream's worker asks, by path name and then path" $
        let out = StorePath (T.replicate 32 "z") "two"
            dev = StorePath (T.replicate 32 "a") "two-dev"
            (drvPath, node) = fakeNode "two" [] []
            twoOutputs = node {DepGraph.dnDerivation = (DepGraph.dnDerivation node) {drvOutputs = [DerivationOutput "dev" dev "" "", DerivationOutput "out" out "" ""]}}
            settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            world = (fakeWorld [] []) {fwUnreachable = Set.fromList [out, dev]}
            (result, _) = runState (Realise.realiseRequests settings (fakeRealiseEffects Set.empty) (DepGraph.DepGraph (Map.singleton drvPath twoOutputs)) [(drvPath, Set.fromList ["dev", "out"])]) world
         in assertEqual "requests" (Left (Realise.FailedWith (Realise.CacheQueryFailed (fakeQueryFailure out)))) result,
      -- In name order: b builds z as its input, c is valid, e comes from
      -- the cache, x fails, and y is left; z, asked after x, was realised
      -- before x failed.
      runTest "each request says how it ended, one built as another's input built, and one left after a failure is not there" $
        let nodes = [fakeNode "b" ["b-out"] [("z", ["z-out"])], fakeNode "z" ["z-out"] [], fakeNode "c" ["c-out"] [], fakeNode "e" ["e-out"] [], fakeNode "x" ["x-out"] [], fakeNode "y" ["y-out"] []]
            settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            requests = [(fakePath (name <> ".drv"), Set.singleton (name <> "-out")) | name <- ["b", "z", "c", "e", "x", "y"]]
            (outcomes, _) = runState (Realise.realiseEach settings Realise.BuildNormal (fakeRealiseEffects (Set.singleton "x-out")) (DepGraph.DepGraph (Map.fromList nodes)) requests) (fakeWorld [("e-out", [])] ["c-out"])
         in assertEqual
              "outcomes"
              ( Right . Map.fromList $
                  [ (fakePath "b.drv", Realise.RequestRealised Realise.Built),
                    (fakePath "c.drv", Realise.RequestRealised Realise.AlreadyValid),
                    (fakePath "e.drv", Realise.RequestRealised Realise.Substituted),
                    (fakePath "x.drv", Realise.RequestFailed (Realise.BuildFailed Realise.PermanentFault "building x-out failed") []),
                    (fakePath "z.drv", Realise.RequestRealised Realise.Built)
                  ]
              )
              outcomes,
      runTest "a request built as the input of one that then failed is reported built" $
        let (outcomes, _) = runEach ["x-out"] [fakeNode "x" ["x-out"] [("z", ["z-out"])], fakeNode "z" ["z-out"] []] ["x", "z"]
         in assertEqual "outcomes" (Right (Map.fromList [(fakePath "x.drv", Realise.RequestFailed (Realise.BuildFailed Realise.PermanentFault "building x-out failed") []), (fakePath "z.drv", Realise.RequestRealised Realise.Built)])) outcomes,
      runTest "an input that fails is the failure of its own request, and the request that needed it is not reported" $
        let (outcomes, _) = runEach ["z-out"] [fakeNode "x" ["x-out"] [("z", ["z-out"])], fakeNode "z" ["z-out"] []] ["x", "z"]
            failed = Realise.BuildFailed Realise.PermanentFault "building z-out failed"
         in assertEqual "outcomes" (Right (Map.singleton (fakePath "z.drv") (Realise.RequestFailed failed [Realise.GoalFailed failed]))) outcomes,
      runTest "an input no request asked for that fails leaves the request that needed it not realised" $
        let (outcomes, _) = runEach ["z-out"] [fakeNode "x" ["x-out"] [("z", ["z-out"])], fakeNode "z" ["z-out"] []] ["x"]
            failed = Realise.BuildFailed Realise.PermanentFault "building z-out failed"
         in assertEqual "outcomes" (Right (Map.singleton (fakePath "x.drv") (Realise.RequestDependencyFailed (fakePath "z.drv") failed [Realise.GoalFailed failed]))) outcomes,
      runTest "a cache that cannot be asked ends the call, as upstream's goal throws then" $
        let settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            world = (fakeWorld [] []) {fwUnreachable = Set.singleton (fakePath "x-out")}
            (outcomes, _) = runState (Realise.realiseEach settings Realise.BuildNormal (fakeRealiseEffects Set.empty) (DepGraph.DepGraph (Map.fromList [fakeNode "x" ["x-out"] []])) [(fakePath "x.drv", Set.singleton "x-out")]) world
         in assertEqual "outcome" (Left (Realise.CacheQueryFailed (fakeQueryFailure (fakePath "x-out")))) outcomes,
      runTest "each request checked says it was checked, until one fails" $
        let nodes = [fakeNode "a" ["a-out"] [], fakeNode "b" ["b-out"] [], fakeNode "c" ["c-out"] []]
            settings = Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes
            requests = [(fakePath (name <> ".drv"), Set.singleton (name <> "-out")) | name <- ["c", "b", "a"]]
            (outcomes, _) = runState (Realise.realiseEach settings Realise.BuildCheck (fakeRealiseEffects (Set.singleton "b-out")) (DepGraph.DepGraph (Map.fromList nodes)) requests) (fakeWorld [] ["a-out", "b-out", "c-out"])
         in assertEqual
              "outcomes"
              (Right (Map.fromList [(fakePath "a.drv", Realise.RequestRealised Realise.Checked), (fakePath "b.drv", Realise.RequestFailed (Realise.BuildFailed Realise.PermanentFault "building b-out failed") [])]))
              outcomes,
      runTest "what realising would take: nothing for a valid path, a substitute with what it references, a build with its inputs, and the rest unknown" $
        let wanted = [Realise.WantedOutputs topDrv Realise.EveryOutput, Realise.WantedPath (fakePath "here"), Realise.WantedPath (fakePath "ghost"), Realise.WantedOutputs (fakePath "absent.drv") Realise.EveryOutput]
            world = fakeWorld [("lib-out", ["dep-out"]), ("dep-out", [])] ["top.drv", "lib.drv", "here"]
            (planned, _) = runState (Realise.planMissing Realise.HeedAllowSubstitutes topAndLib wanted) world
         in assertEqual
              "plan"
              (Right (Realise.MissingPaths (Set.singleton topDrv) (Set.fromList [fakePath "lib-out", fakePath "dep-out"]) (Set.fromList [fakePath "ghost", fakePath "absent.drv"]) 20 40))
              planned,
      runTest "what realising would take under substitute = false: a build of each derivation, with no cache asked about its outputs" $
        let world = fakeWorld [("top-out", []), ("lib-out", [])] ["top.drv", "lib.drv"]
            (planned, final) = runState (Realise.planMissing Realise.NoSubstitutes topAndLib [Realise.WantedOutputs topDrv Realise.EveryOutput]) world
         in assertEqual
              "plan"
              (Right (Realise.MissingPaths (Set.fromList [topDrv, fakePath "lib.drv"]) Set.empty Set.empty 0 0), [])
              (planned, [path | EvQueried path <- fwEvents final]),
      -- Upstream's query reads the options of a derivation it has to look
      -- further at, whatever the settings say.
      runTest "what realising would take reads the options of a derivation with an output that is not valid, under every setting" $
        let effects =
              Realise.MissingEffects
                { Realise.meValid = Realise.seValid fakeSubst,
                  Realise.meDerivation = \_ -> pure (Right (drvWith mistyped)),
                  Realise.meOffers = fakeOffers,
                  Realise.meSizes = const (0, 0)
                }
            plan setting valid = evalState (Realise.planMissing setting effects [Realise.WantedOutputs helloDrv Realise.EveryOutput]) (fakeWorld [("hello-out", [])] ("hello.drv" : valid))
         in foldr
              ( \(label, setting) rest ->
                  assertEqual label (Left mistypedRefusal) (plan setting [])
                    `andThen` assertEqual (label <> ", valid") (Right (Realise.MissingPaths Set.empty Set.empty Set.empty 0 0)) (plan setting ["hello-out"])
                    `andThen` rest
              )
              Pass
              [("default", Realise.HeedAllowSubstitutes), ("always-allow-substitutes", Realise.AlwaysAllowSubstitutes), ("substitute = false", Realise.NoSubstitutes)],
      runTest "what realising would take stops at a cache that cannot be asked" $
        let effects =
              Realise.MissingEffects
                { Realise.meValid = Realise.seValid fakeSubst,
                  Realise.meDerivation = \path -> pure (Left ("no derivation at " <> spName path)),
                  Realise.meOffers = fakeOffers,
                  Realise.meSizes = const (0, 0)
                }
            world = (fakeWorld [] []) {fwUnreachable = Set.singleton (fakePath "far")}
         in assertEqual "plan" (Left (fakeQueryFailure (fakePath "far"))) (evalState (Realise.planMissing Realise.HeedAllowSubstitutes effects [Realise.WantedPath (fakePath "far")]) world),
      runTest "a call exits with its one failure's status, however it is reported" $
        let differs = Realise.NotDeterministic helloDrv helloOut Realise.RebuildDiscarded
         in assertEqual
              "statuses"
              [104, 104]
              (map Realise.requestsFailureStatus [Realise.FailedWith differs, Realise.FailedLeaving differs Realise.InRequest helloDrv (fakePath "other.drv" :| []) []]),
      -- A daemon before protocol 1.26 sends the status of its own error,
      -- which may be zero, and upstream exits with it as it is.
      runTest "a status of zero exits as a success, and any other as a failure of that status" $
        assertEqual "exits" [ExitSuccess, ExitFailure 1, ExitFailure 100, ExitFailure 104] (map Realise.statusExitCode [0, 1, 100, 104]),
      -- 'checkLaw', over random graphs of one- and two-output derivations,
      -- caches, valid sets and faults, with each class of case it speaks
      -- about held to a share of the cases generated.
      runTestM "a check builds the root again only once it and its inputs are valid, and never otherwise" $
        property (QC.checkCoverage (QC.forAll genCheckCase checkLaw)),
      -- 'realiseLaw', over the same graphs, where an input is asked for
      -- some of its outputs.
      runTestM "a build waits for the outputs it wants of its inputs and leaves the root's outputs valid" $
        property (QC.checkCoverage (QC.forAll genCheckCase realiseLaw)),
      -- 'loneRequestLaw', over the same graphs.
      runTestM "a request for every output of the root realises it as a build of the root does" $
        property (QC.checkCoverage (QC.forAll genCheckCase loneRequestLaw)),
      runTest "the caches are asked once about all that a generation wants, a derivation's outputs among it, and never again about a path" $
        let cache = fakeCache [("lib-out", []), ("a-out", ["c-out", "d-out"]), ("c-out", []), ("d-out", ["c-out", "e-out"]), ("e-out", [])]
            top = (DepGraph.dnDerivation (snd (fakeNode "top" ["top-out", "top-dev"] []))) {drvInputDrvs = Map.singleton (fakePath "lib.drv") ["lib-out"]}
            effects =
              Realise.MissingEffects
                { Realise.meValid = \path -> pure (path `elem` [topDrv, fakePath "lib.drv"]),
                  Realise.meDerivation = \path -> pure (Right (if path == topDrv then top else derivationOf "lib")),
                  Realise.meOffers = \paths -> [(path, maybe Realise.NotOffered (Realise.Offered FirstCache) (Map.lookup path cache)) | path <- paths] <$ modify' (paths :),
                  Realise.meSizes = const (0, 0)
                }
            (planned, calls) = runState (Realise.planMissing Realise.HeedAllowSubstitutes effects [Realise.WantedOutputs topDrv Realise.EveryOutput, Realise.WantedPath (fakePath "a-out")]) []
         in assertEqual
              "whether there is a plan, and the paths of each call"
              (True, [["top-out", "top-dev", "a-out"], ["lib-out", "c-out", "d-out"], ["e-out"]])
              (isRight planned, map (map spName) (reverse calls)),
      -- 'planLaw', over the same graphs.
      runTestM "what realising would take is what looking at one path after another finds, or the first failure of the paths asked about" $
        property (QC.checkCoverage (QC.forAll genCheckCase planLaw))
    ]
  where
    forbidding = Map.singleton "allowSubstitutes" ""
    structured = Map.singleton "__json"
    mistyped = structured "{\"allowSubstitutes\":\"no\"}"
    alwaysAllowing = Realise.RealiseSettings Realise.NoFallback Realise.AlwaysAllowSubstitutes
    noSubstituting = Realise.RealiseSettings Realise.NoFallback Realise.NoSubstitutes
    -- What planning reads over the fake caches: top, which takes lib's
    -- output as an input, and lib.
    topDrv = fakePath "top.drv"
    topAndLib =
      let (_, topNode) = fakeNode "top" ["top-out"] []
          (_, libNode) = fakeNode "lib" ["lib-out"] []
          top = (DepGraph.dnDerivation topNode) {drvInputDrvs = Map.singleton (fakePath "lib.drv") ["lib-out"]}
          derivations = Map.fromList [(topDrv, top), (fakePath "lib.drv", DepGraph.dnDerivation libNode)]
       in Realise.MissingEffects
            { Realise.meValid = Realise.seValid fakeSubst,
              Realise.meDerivation = \path -> pure (maybe (Left ("no derivation at " <> spName path)) Right (Map.lookup path derivations)),
              Realise.meOffers = fakeOffers,
              Realise.meSizes = const (10, 20)
            }
    helloDrv = fakePath "hello.drv"
    helloOut = fakePath "hello-out"
    helloAndGcc = [fakeNode "hello" ["hello-out"] [("gcc", ["gcc-out"])], fakeNode "gcc" ["gcc-out"] []]
    -- hello with the outputs given and an environment, each at the path its
    -- name makes.
    untypedHello env outputs = fmap (\node -> node {DepGraph.dnDerivation = (DepGraph.dnDerivation node) {drvOutputs = outputs}}) (fakeNodeWith env "hello" [] [])
    addressedOutput name = DerivationOutput name (fakePath name) "" ""
    fixedOutput name = DerivationOutput name (fakePath name) "sha256" (T.replicate 64 "0")
    -- Outputs that make no kind of derivation, and upstream's refusal of
    -- each: a fixed output beside an input-addressed one, beside another
    -- fixed one, and named other than out, and none.
    untypedShapes =
      [ ("mixed", [addressedOutput "hello-out", fixedOutput "hello-src"], "can't mix derivation output types"),
        ("two fixed", [fixedOutput "out", fixedOutput "z"], "only one fixed output is allowed for now"),
        ("one fixed not named out", [fixedOutput "hello-out"], "single fixed output must be named \"out\""),
        ("none", [], "must have at least one output")
      ]
    -- A call's result, as the text of its failure, and the events it left.
    endedWith (result, events, _) = (either (Left . failureText defaultStoreDir) Right result, events)
    pkgDrv = fakePath "pkg.drv"
    -- Check requests of the derivations in a graph, in the world given.
    checkingNodes nodes world =
      (`runState` world)
        . Realise.realiseEach
          (Realise.RealiseSettings Realise.NoFallback Realise.HeedAllowSubstitutes)
          Realise.BuildCheck
          (fakeRealiseEffects Set.empty)
          (DepGraph.DepGraph (Map.fromList nodes))
    -- 'checkingNodes' of a derivation with two outputs.
    checkingEach = checkingNodes [fakeNode "pkg" ["pkg-bin", "pkg-lib"] []]
    threeOutputLib = fakeNode "lib" ["lib-out", "lib-dev", "lib-doc"] []
    -- app asks lib for lib-dev, and mid, which app also asks for, asks it
    -- for lib-out.
    laterRequest =
      [ fakeNode "app" ["app-out"] [("lib", ["lib-dev"]), ("mid", ["mid-out"])],
        fakeNode "mid" ["mid-out"] [("lib", ["lib-out"])],
        fakeNode "lib" ["lib-out", "lib-dev"] []
      ]
    helloDrvText = "/nix/store/" <> helloDrvName
    notValid = cannotCheckMessage helloDrv
    messageOf = either (Left . failureText defaultStoreDir) Right
    -- Where a store's files are when they are not under its logical
    -- directory.
    elsewhere = StoreDir "elsewhere"
    helloDrvName = T.replicate 32 "h" <> "-hello.drv"
    unreadable = "cannot process __json attribute of '" <> helloDrvName <> "': "
    -- What 'unreadable' says of an attribute that is no UTF-8.
    notUtf8 = unreadable <> "[json.exception.parse_error.101] parse error at line 1, column 1: syntax error while parsing value - invalid literal; last read: '\65533'"
    drvWith env = DepGraph.dnDerivation (snd (fakeNodeWith env "hello" ["hello-out"] []))
    heeding env =
      Realise.substitutesAllowed Realise.HeedAllowSubstitutes
        <$> (Options.derivationAttrs helloDrv (drvWith env) >>= Bifunctor.first Options.valueRefusal . Options.derivationOptions)
    -- The goal's refusal of 'mistyped'.
    mistypedRefusal = "while parsing derivation '" <> helloDrvText <> "': while parsing attribute \"allowSubstitutes\": Expected JSON value to be of type 'boolean' but it is of type 'string': \"no\""
    -- Attributes as either kind of derivation holds them: any JSON value,
    -- an object whose allowSubstitutes is any JSON value, or an environment
    -- whose allowSubstitutes, when it has one, is any bytes.
    genAttributes =
      QC.oneof
        [ Options.AttrsInJson <$> genJson 3,
          Options.AttrsInJson . JsonObject . Map.singleton "allowSubstitutes" <$> genJson 2,
          Options.AttrsInEnvironment . maybe Map.empty (Map.singleton "allowSubstitutes" . BS.pack) <$> QC.arbitrary
        ]
    property :: (QC.Testable prop) => prop -> IO TestResult
    property prop = do
      result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
      pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- ---------------------------------------------------------------------------
-- Tests: DependencyGraph (Phase 3, Batch 5)
-- ---------------------------------------------------------------------------

testDepGraph :: IO [Bool]
testDepGraph = do
  putStrLn "dep-graph"
  let mkSP = StorePath
      spA = mkSP "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "a.drv"
      spB = mkSP "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb" "b.drv"
      spC = mkSP "cccccccccccccccccccccccccccccccccc" "c.drv"
      spD = mkSP "dddddddddddddddddddddddddddddddd" "d.drv"
      baseDrv =
        Derivation
          { drvOutputs = [],
            drvInputDrvs = Map.empty,
            drvInputSrcs = [],
            drvPlatform = X86_64_Linux,
            drvBuilder = "/bin/sh",
            drvArgs = [],
            drvEnv = Map.empty
          }
      -- Single node: A has no deps
      drvA = baseDrv
      -- Linear chain: B depends on C
      drvB = baseDrv {drvInputDrvs = Map.singleton spC ["out"]}
      -- C has no deps
      drvC = baseDrv
      -- Diamond: D depends on B and C, B depends on C
      drvD = baseDrv {drvInputDrvs = Map.fromList [(spB, ["out"]), (spC, ["out"])]}
      -- Cycle: A depends on B, B depends on A
      drvACycle = baseDrv {drvInputDrvs = Map.singleton spB ["out"]}
      drvBCycle = baseDrv {drvInputDrvs = Map.singleton spA ["out"]}
      readSingle _ = Left "not found"
      readChain sp
        | sp == spC = Right drvC
        | otherwise = Left ("unknown drv: " <> spName sp)
      readDiamond sp
        | sp == spB = Right drvB
        | sp == spC = Right drvC
        | otherwise = Left ("unknown drv: " <> spName sp)
      readCycle sp
        | sp == spB = Right drvBCycle
        | sp == spA = Right drvACycle
        | otherwise = Left ("unknown drv: " <> spName sp)
      -- Self-loop: A depends on itself
      drvSelf = baseDrv {drvInputDrvs = Map.singleton spA ["out"]}
      readSelf sp
        | sp == spA = Right drvSelf
        | otherwise = Left ("unknown drv: " <> spName sp)
      -- D and B read from one lookup, as a store holds every .drv.
      readStored sp
        | sp == spD = Right drvD
        | otherwise = readDiamond sp
      rootsGraph roots = runIdentity (DepGraph.buildDepGraphFrom (Identity . readStored) roots)
  sequence
    [ runTest "a graph from several roots reads each root and holds every derivation one of them reaches" $
        assertEqual
          "graph"
          (Right (Map.fromList [(spB, drvB), (spC, drvC), (spD, drvD)]))
          (Map.map DepGraph.dnDerivation . DepGraph.unDepGraph <$> rootsGraph [spD, spB, spD]),
      runTest "a graph from several roots fails on a root that cannot be read" $
        assertEqual "graph" (Left "unknown drv: a.drv") (DepGraph.unDepGraph <$> rootsGraph [spB, spA]),
      runTest "a graph from one root is the graph from that root read" $
        assertEqual "graph" (pureDepGraph readStored drvD spD) (rootsGraph [spD]),
      -- Single node
      runTest "single node graph" $ case pureDepGraph readSingle drvA spA of
        Right (DepGraph.DepGraph g) -> assertEqual "single-size" 1 (Map.size g)
        Left err -> Fail ("unexpected error: " <> err),
      -- Linear chain A to C: topoSort should give [C, A]
      runTest "linear chain topo" $ case pureDepGraph readChain drvB spB of
        Right graph -> case DepGraph.topoSort graph of
          DepGraph.TopoSorted order ->
            case order of
              [first, _] | first == spC -> Pass
              _ -> Fail ("bad order: " <> T.pack (show order))
          DepGraph.TopoCycle cyc -> Fail ("unexpected cycle: " <> T.pack (show cyc))
        Left err -> Fail ("graph build failed: " <> err),
      -- Diamond D to B,C; B to C: topoSort should have C first, D last
      runTest "diamond topo" $ case pureDepGraph readDiamond drvD spD of
        Right graph -> case DepGraph.topoSort graph of
          DepGraph.TopoSorted order ->
            case order of
              [first, _, lastElem] | first == spC, lastElem == spD -> Pass
              _ -> Fail ("bad diamond order: " <> T.pack (show order))
          DepGraph.TopoCycle cyc -> Fail ("unexpected cycle: " <> T.pack (show cyc))
        Left err -> Fail ("graph build failed: " <> err),
      runTest "each edge carries the outputs the dependent's .drv names" $
        let drvWanting = baseDrv {drvInputDrvs = Map.fromList [(spB, ["out", "dev", "out"]), (spC, ["lib"])]}
         in case pureDepGraph readDiamond drvWanting spD of
              Right (DepGraph.DepGraph g) ->
                assertEqual
                  "edges"
                  (Just (Map.fromList [(spB, Set.fromList ["dev", "out"]), (spC, Set.singleton "lib")]), Just (Map.singleton spC (Set.singleton "out")))
                  (DepGraph.dnDeps <$> Map.lookup spD g, DepGraph.dnDeps <$> Map.lookup spB g)
              Left err -> Fail ("graph build failed: " <> err),
      -- transitiveDeps
      runTest "transitiveDeps diamond" $ case pureDepGraph readDiamond drvD spD of
        Right graph ->
          let deps = DepGraph.transitiveDeps graph spD
           in if Set.size deps == 2 && Set.member spB deps && Set.member spC deps
                then Pass
                else Fail ("bad transitive deps: " <> T.pack (show deps))
        Left err -> Fail ("graph build failed: " <> err),
      -- directDeps
      runTest "directDeps diamond" $ case pureDepGraph readDiamond drvD spD of
        Right graph ->
          let deps = DepGraph.directDeps graph spD
           in assertEqual "direct-count" 2 (length deps)
        Left err -> Fail ("graph build failed: " <> err),
      -- Missing .drv causes failure
      runTest "missing drv fails" $ case pureDepGraph readSingle drvB spB of
        Left _ -> Pass
        Right _ -> Fail "expected failure for missing drv",
      -- Single node topoSort
      runTest "single node topoSort" $ case pureDepGraph readSingle drvA spA of
        Right graph -> case DepGraph.topoSort graph of
          DepGraph.TopoSorted [x] -> assertEqual "single-topo" spA x
          other -> Fail ("unexpected topo result: " <> T.pack (show other))
        Left err -> Fail ("graph build failed: " <> err),
      -- buildDepGraph with mock for cycle detection
      -- (Cycle detection happens at topoSort level, not buildDepGraph)
      runTest "cycle detection" $ case pureDepGraph readCycle drvACycle spA of
        Right graph -> case DepGraph.topoSort graph of
          DepGraph.TopoCycle _ -> Pass
          -- A "sorted" cyclic graph means Kahn's silently dropped the
          -- cycle: buildWithDeps would then loop or build with unbuilt
          -- inputs.
          DepGraph.TopoSorted order ->
            Fail ("cyclic graph topo-sorted as " <> T.pack (show (length order)) <> " nodes")
        -- A loud rejection at graph-build time also counts as detection.
        Left _ -> Pass,
      -- A root that depends on itself: the walk marks the root visited
      -- on enqueue, so it terminates - and per contract the result
      -- excludes the root, leaving nothing.
      runTestM "transitiveDeps terminates on a self-loop" $ do
        outcome <-
          timeout walkWatchdogMicros $
            evaluate $ case pureDepGraph readSelf drvSelf spA of
              Left _ -> Nothing
              Right graph -> Just $! DepGraph.transitiveDeps graph spA
        pure $ case outcome of
          Nothing -> Fail "did not terminate on a self-loop"
          Just Nothing -> Fail "graph build failed"
          Just (Just deps) -> assertEqual "self-loop deps" Set.empty deps,
      -- A two-node cycle already terminated; pin that the root stays
      -- excluded from its own transitive closure.
      runTestM "transitiveDeps two-node cycle excludes the root" $ do
        outcome <-
          timeout walkWatchdogMicros $
            evaluate $ case pureDepGraph readCycle drvACycle spA of
              Left _ -> Nothing
              Right graph -> Just $! DepGraph.transitiveDeps graph spA
        pure $ case outcome of
          Nothing -> Fail "did not terminate on a cycle"
          Just Nothing -> Fail "graph build failed"
          Just (Just deps) -> assertEqual "cycle deps" (Set.singleton spB) deps
    ]
