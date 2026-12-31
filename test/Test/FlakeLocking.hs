-- | Tests of locking a flake over made-up flakes, with nothing fetched, and
-- of what becomes of the lock file it comes to, written to a Git work tree
-- included, and what a command's flags and settings say of either.
module Test.FlakeLocking
  ( testLockWalk,
    testLockPlan,
    testLockPlace,
    testLockWriting,
    testLockWritingIO,
    testLockFlags,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket_, finally, try)
import Control.Monad (filterM, (>=>))
import Control.Monad.Except (ExceptT (..), runExceptT, throwError, withExceptT)
import Control.Monad.Trans (lift)
import Control.Monad.Writer.Strict (Writer, runWriter, tell)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (toUpper)
import Data.Either (fromRight, isLeft)
import Data.Foldable (for_, toList)
import Data.Functor.Identity (Identity (..))
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Nix.Cli.Locking (LockFlag (..), Locker (..), lockFlag, lockUse, overriddenInput, updatedInputs, withLockSettings)
import Nix.Config (ConfigAssignment (..), NixConfig (..), defaultNixConfig, resolveConfigWarnings)
import Nix.Eval (repositoryVariables)
import Nix.Eval.IO (foldHostProgram)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.Eval.Types (ErrorStream (..), InputStream (..), ProgramResult (..), ProgramRun (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Attrs (AttrValue (..))
import Nix.Fetch.Input (Input (..), InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (bytesToTextLossy, runChecked)
import Nix.Flake.File (FlakeInput (..), InputSource (..))
import Nix.Flake.Lock (DirtyLocks (..), InputName, InputPath (..), LockFile, LockedNode (..), NodeInput (..), emptyLockFile, inputPathText, inputsByPath, lockInputs, lockNodes, nodeKeyText, renderLockFile, unfoldLockFile)
import Nix.Flake.Lock.Plan (LockChanges (..), LockCommit (..), LockPlace (..), LockPlan (..), LockPresence (..), LockTree (..), LockUse (..), LockWriting (..), LockedFlake (..), UnlockedLock (..), planLock, usedInMemory)
import Nix.Flake.Lock.Walk (InputFlake (..), LockRequest (..), Locking (..), SaidBy (..), Sources (..), UnlockedInputs (..), UpdatedInputs (..), lockFlake)
import Nix.Flake.Lock.Write (LockWriter (..), carryOut, hostLockWriter, inStoreDirectory, lockPlace)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString, parseInputFlakeRef)
import Nix.HostPath (asciiPath, hostPathFromBytes, hostPathText)
import Nix.Store.Path (StoreDir (..))
import NodeStatus (NodeStatus (..), nodeStatus)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), hClose, stdin, withFile)
import qualified System.Info as SI
import qualified System.OsPath as OsPath
import Test.FlakeLock (genLockFile, genPath)
import Test.Harness (TestResult (..), andThen, assertEqual, forceRemoveIfExists, makeGitFixture, quickCheckPasses, runTest, runTestM, symlinksAvailable, withEnvVar)
import qualified Test.QuickCheck as QC

-- | A context with flakes on, under POSIX paths.
flakesOn :: InputContext
flakesOn = InputContext (parseFeatures "flakes") PosixPaths TrustForgeArchives

-- ---------------------------------------------------------------------------
-- Made-up flakes
-- ---------------------------------------------------------------------------

-- | Flakes that are nowhere but here.  A place is a path, or a repository of
-- the GitHub owner @o@ and a digit that stands for one of its commits, as in
-- @leaf\@1@.
data World = World
  { -- | The commit each repository is at, which the registries know by its
    -- name too.
    wdHeads :: !(Map Text Int),
    wdFlakes :: !(Map Text MadeUp)
  }
  deriving (Show)

-- | What a flake says of its inputs, and its lock file.
data MadeUp = MadeUp !(Map InputName FlakeInput) !LockFile
  deriving (Show)

-- | What locking did, in order, by the place it was done at.
data Event
  = -- | A flake was fetched by the reference a flake gives.
    Fetched !Text
  | -- | A flake was fetched by the reference the command line gives.
    FetchedForUser !Text
  | -- | An input that is no flake was fetched.
    FetchedTree !Text
  | -- | A flake was read at the reference its entry is locked at.
    Reread !Text
  | -- | A flake was read at a relative path.
    ReadBeside !Text
  | Warned !Text
  deriving (Eq, Show)

-- | Whether what was done can come to something else at another time.
isFetch :: Event -> Bool
isFetch event = case event of
  Fetched _ -> True
  FetchedForUser _ -> True
  FetchedTree _ -> True
  Reread _ -> False
  ReadBeside _ -> False
  Warned _ -> False

-- | A step of locking that logs what it does, and fails with the lines of
-- what it was doing.
type Run = ExceptT ([Text], Text) (Writer [Event])

logged :: Event -> Run ()
logged event = lift (tell [event])

failing :: Text -> Run a
failing message = throwError ([], message)

-- | The flakes as locking takes them.
sourcesOf :: World -> Sources Run Text
sourcesOf world =
  Sources
    { srcContext = flakesOn,
      srcFlake = \by ref -> do
        place <- found ref
        (,) (lockedAt place) <$> readFlake (if by == SaidByCommandLine then FetchedForUser else Fetched) place,
      srcLocked = found >=> readFlake Reread,
      srcBeside = \place path _ -> readFlake ReadBeside (beside place (TE.decodeUtf8 path)),
      srcTreeBeside = \_ _ -> pure (),
      srcLockFile = \place -> pure (maybe emptyLockFile (\(MadeUp _ lock) -> lock) (Map.lookup place (wdFlakes world))),
      srcTree = found >=> \place -> (lockedAt place, place) <$ logged (FetchedTree place),
      srcWarn = logged . Warned,
      srcRefuse = failing,
      srcWithin = \given -> withExceptT (first (given ++))
    }
  where
    readFlake event place = case Map.lookup place (wdFlakes world) of
      Just (MadeUp inputs _) -> InputFlake place inputs <$ logged (event place)
      Nothing -> failing ("no flake at " <> place)
    -- The place a reference names now.
    found ref = case attr "type" ref of
      "path" -> pure (attr "path" ref)
      "indirect" -> atHead (attr "id" ref)
      _
        | Just (digit, _) <- T.uncons (attr "rev" ref) -> pure (attr "repo" ref <> "@" <> T.singleton digit)
        | otherwise -> atHead (attr "repo" ref)
    atHead name = case Map.lookup name (wdHeads world) of
      Just commit -> pure (name <> "@" <> T.pack (show commit))
      Nothing -> failing ("cannot find flake 'flake:" <> name <> "' in the flake registries")

-- | A string attribute of a reference, empty where it has none.
attr :: Text -> FlakeRef -> Text
attr name ref = case Map.lookup name (inputAttrs (flakeInput ref)) of
  Just (AttrString value) -> bytesToTextLossy value
  _ -> ""

-- | The path a relative one leads to from another.
beside :: Text -> Text -> Text
beside place relative = "/" <> T.intercalate "/" (reverse (foldl' step (reverse (names place)) (names relative)))
  where
    names = filter (`notElem` ["", "."]) . T.splitOn "/"
    step above name
      | name == ".." = drop 1 above
      | otherwise = name : above

-- | The reference a place is locked at.
lockedAt :: Text -> FlakeRef
lockedAt place = case T.splitOn "@" place of
  [repo, commit] ->
    let locked = reference ("github:o/" <> repo <> "/" <> T.replicate 40 commit)
     in locked {flakeInput = (flakeInput locked) {inputAttrs = Map.insert "lastModified" (AttrInt 1700000000) (Map.insert "narHash" (AttrString narHash) (inputAttrs (flakeInput locked)))}}
  _ -> reference ("path:" <> place <> "?narHash=" <> T.replace "=" "%3D" (TE.decodeUtf8 narHash))

narHash :: ByteString
narHash = "sha256-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA="

-- | A reference as a flake writes it.
reference :: Text -> FlakeRef
reference url = either (\refusal -> FlakeRef (Input Nothing (Map.singleton "refused" (AttrString (TE.encodeUtf8 refusal)))) BS.empty) id (fst (runChecked (parseInputFlakeRef flakesOn RequireTree (TE.encodeUtf8 url))))

-- | An input by its URL, or by the path it follows.
from, following :: Text -> FlakeInput
from url = FlakeInput (Just (FromReference (reference url))) True Map.empty
following path = FlakeInput (Just (FromInput (pathOf path))) True Map.empty

-- | An input of which nothing is said but what its inputs are to be.
unstated :: FlakeInput
unstated = FlakeInput Nothing True Map.empty

-- | An input with what is said of its own.
saying :: FlakeInput -> [(InputName, FlakeInput)] -> FlakeInput
saying input overrides = input {fiOverrides = Map.fromList overrides}

-- | A path of names separated by slashes.
pathOf :: Text -> InputPath
pathOf = InputPath . filter (not . T.null) . T.splitOn "/"

-- | Flakes by their places, each repository at its highest commit, and no
-- flake with a lock file.
worldOf :: [(Text, [(InputName, FlakeInput)])] -> World
worldOf flakes = World heads (Map.fromList [(place, MadeUp (Map.fromList inputs) emptyLockFile) | (place, inputs) <- flakes])
  where
    heads = Map.fromListWith max [(repo, digit commit) | (place, _) <- flakes, [repo, commit] <- [T.splitOn "@" place]]
    digit = T.foldl' (\_ c -> fromEnum c - fromEnum '0') 0

-- | A world in which the flake at a place has the lock file it comes to in
-- another.
lockedIn :: World -> Text -> World -> World
lockedIn before place world = world {wdFlakes = Map.adjust (\(MadeUp inputs _) -> MadeUp inputs (lockOrEmpty before place)) place (wdFlakes world)}

lockOrEmpty :: World -> Text -> LockFile
lockOrEmpty world place = fromRight emptyLockFile (fst (locking world place noRequest emptyLockFile))

-- | Nothing asked of any input.
noRequest :: LockRequest
noRequest = LockRequest Map.empty (TheseInputs Set.empty) LockUnlocked

-- | Lock the flake at a place, given the lock file it has: the one it comes
-- to, or its refusal under the lines of what was being done, and what was
-- done.
locking :: World -> Text -> LockRequest -> LockFile -> (Either ([Text], Text) LockFile, [Event])
locking world place request held = (lkLock <$> outcome, events)
  where
    (outcome, events) = runLocking world place request held

runLocking :: World -> Text -> LockRequest -> LockFile -> (Either ([Text], Text) (Locking Text), [Event])
runLocking world place request held = case Map.lookup place (wdFlakes world) of
  Just (MadeUp inputs _) -> runWriter (runExceptT (lockFlake (sourcesOf world) request place inputs held))
  Nothing -> (Left ([], "no flake at " <> place), [])

-- | A lock file in short: each input by its path, with the place it is locked
-- at or the path it follows.
outline :: LockFile -> [(Text, Text)]
outline lock = [(inputPathText path, shown input) | (path, input) <- inputsByPath lock]
  where
    shown input = case input of
      Follows target -> "-> " <> inputPathText target
      LeadsTo (_, node) -> shownPlace (nodeLocked node)
    shownPlace ref
      | attr "type" ref == "path" = attr "path" ref
      | otherwise = attr "repo" ref <> "@" <> T.take 1 (attr "rev" ref)

-- | The original reference and the parent of the node at a path.
madeFrom :: Text -> LockFile -> Maybe (Text, Maybe Text)
madeFrom path lock = lookup (pathOf path) [(at, (url (nodeOriginal node), inputPathText <$> nodeParent node)) | (at, LeadsTo (_, node)) <- inputsByPath lock]
  where
    url ref = either id bytesToTextLossy (fst (runChecked (flakeRefToString flakesOn ref)))

-- ---------------------------------------------------------------------------
-- The walk
-- ---------------------------------------------------------------------------

-- | A flake at @\/w@ whose input @mid@ has an input @leaf@ and a lock file
-- from when @leaf@ was at its first commit.
throughMid :: [(InputName, FlakeInput)] -> World
throughMid top = lockedIn (worldOf [mid, ("leaf@1", [])]) "mid@3" (worldOf [("/w", top), mid, ("leaf@1", []), ("leaf@2", []), ("other@1", [])])
  where
    mid = ("mid@3", [("leaf", from "github:o/leaf")])

midInput, leafInput :: FlakeInput
midInput = from "github:o/mid"
leafInput = from "github:o/leaf"

-- | What a flake's inputs are locked to.
testLockWalk :: IO [Bool]
testLockWalk = do
  putStrLn "flake/lock-walk"
  stays <- quickCheckPasses (QC.checkCoverage (QC.forAll genHeldWorld staysLocked))
  settles <- quickCheckPasses (QC.checkCoverage (QC.forAll genAnyHeldWorld settlesOrRefuses))
  current <- quickCheckPasses (QC.forAll genWorld ownLocksChangeNothing)
  updates <- quickCheckPasses (QC.forAll genLocked (uncurry updatesAlone))
  lasts <- quickCheckPasses (QC.forAll genLocked (uncurry overrideLasts))
  anew <- quickCheckPasses . QC.forAll genHeldWorld $ \(world, held) ->
    locking world "/w" noRequest {lrUpdates = EveryInput} held QC.=== locking world "/w" noRequest emptyLockFile
  let mid = throughMid [("mid", midInput)]
      midLock = lockOrEmpty mid "/w"
      followed = [("leaf", leafInput), ("mid", midInput `saying` [("leaf", following "leaf")])]
      updating paths = noRequest {lrUpdates = TheseInputs (Set.fromList paths)}
      overriding path url = noRequest {lrOverrides = Map.singleton path (reference url)}
      came (outcome, events) = (outline <$> outcome, events)
      at world request held = came (locking world "/w" request held)
  sequence
    [ runTest "an input is locked anew, and its own inputs as its own lock file has them" $
        assertEqual "locked" (Right [("mid", "mid@3"), ("mid/leaf", "leaf@1")], [Fetched "mid@3"]) (at mid noRequest emptyLockFile),
      runTest "an input keeps its entry while the flake gives the same reference, and nothing is fetched" $
        assertEqual "locked" (Right midLock, []) (locking mid "/w" noRequest midLock),
      runTest "an input that is updated is locked anew, and one below it with the flake above it read" $
        assertEqual
          "locked"
          [ (Right [("mid", "mid@3"), ("mid/leaf", "leaf@2")], [Reread "mid@3", Fetched "leaf@2"]),
            (Right [("mid", "mid@3"), ("mid/leaf", "leaf@1")], [Fetched "mid@3"])
          ]
          [at mid (updating ["mid" :| ["leaf"]]) midLock, at mid (updating ["mid" :| []]) (lockAfter mid (updating ["mid" :| ["leaf"]]) midLock)],
      runTest "an input whose reference changed is locked anew" $
        assertEqual
          "locked"
          (Right [("mid", "other@1")], [Fetched "other@1"])
          (at (throughMid [("mid", from "github:o/other")]) noRequest midLock),
      runTest "a flake makes an input's input follow another, and what it was before is found again once it does not" $
        let linked = throughMid followed
            linkedLock = lockAfter linked noRequest midLock
            unlinked = throughMid [("leaf", leafInput), ("mid", midInput)]
         in assertEqual
              "linked"
              (Right [("leaf", "leaf@2"), ("mid", "mid@3"), ("mid/leaf", "-> leaf")], [Fetched "leaf@2"])
              (at linked noRequest midLock)
              `andThen` assertEqual "kept" (Right linkedLock, []) (locking linked "/w" noRequest linkedLock)
              `andThen` assertEqual
                "unlinked"
                (Right [("leaf", "leaf@2"), ("mid", "mid@3"), ("mid/leaf", "leaf@2")], [Reread "mid@3", Fetched "leaf@2"])
                (at unlinked noRequest linkedLock),
      runTest "what a flake says of an input's input takes the place of what that input says, and stays until it is updated" $
        let said = throughMid [("mid", midInput `saying` [("leaf", from "github:o/other")])]
            saidLock = lockAfter said noRequest midLock
         in assertEqual "said" (Right [("mid", "mid@3"), ("mid/leaf", "other@1")], [Fetched "other@1"]) (at said noRequest midLock)
              `andThen` assertEqual "made from" (Just ("github:o/other", Nothing)) (madeFrom "mid/leaf" saidLock)
              `andThen` assertEqual "no longer said" (Right saidLock, []) (locking mid "/w" noRequest saidLock),
      runTest "of what two flakes say of an input, the word of the one nearer the root stands" $
        let deep = worldOf [("/w", [("a", from "github:o/a" `saying` [("b", unstated `saying` [("c", from "github:o/x")])])]), ("a@1", [("b", from "github:o/b" `saying` [("c", from "github:o/y"), ("d", from "github:o/y")])]), ("b@1", [("c", from "github:o/z"), ("d", from "github:o/z")]), ("x@1", []), ("y@1", []), ("z@1", [])]
         in assertEqual "locked" (Right [("a", "a@1"), ("a/b", "b@1"), ("a/b/c", "x@1"), ("a/b/d", "y@1")]) (fst (at deep noRequest emptyLockFile)),
      runTest "the command line gives an input another reference, which stays with the flake's own as its original" $
        let given = overriding ("mid" :| ["leaf"]) "github:o/other"
            givenLock = lockAfter mid given midLock
         in assertEqual "given" (Right [("mid", "mid@3"), ("mid/leaf", "other@1")], [FetchedForUser "other@1"]) (at mid given midLock)
              `andThen` assertEqual "made from" (Just ("github:o/leaf", Nothing)) (madeFrom "mid/leaf" givenLock)
              `andThen` assertEqual "afterwards" (Right givenLock, []) (locking mid "/w" noRequest givenLock),
      runTest "a path an input follows starts at the flake that says so" $
        let nested = worldOf [("/w", [("a", from "github:o/a")]), ("a@1", [("b", from "github:o/b" `saying` [("x", following "c")]), ("c", from "github:o/c")]), ("b@1", [("x", from "github:o/c")]), ("c@1", [])]
            nestedLock = lockOrEmpty nested "/w"
         in assertEqual "locked" [("a", "a@1"), ("a/b", "b@1"), ("a/b/x", "-> a/c"), ("a/c", "c@1")] (outline nestedLock)
              `andThen` assertEqual "kept" (Right nestedLock, []) (locking nested "/w" noRequest nestedLock)
              `andThen` assertEqual
                "from its own lock file"
                (Right (outline nestedLock), [Fetched "a@1"])
                (at (lockedIn nested "a@1" nested) noRequest emptyLockFile),
      runTest "a flake one of whose inputs follows another by its own word is read each time, and its entry stays" $
        let own = worldOf [("/w", [("a", from "github:o/a")]), ("a@1", [("b", from "github:o/b"), ("c", following "b")]), ("b@1", [])]
            ownLock = lockOrEmpty own "/w"
         in assertEqual "locked" [("a", "a@1"), ("a/b", "b@1"), ("a/c", "-> a/b")] (outline ownLock)
              `andThen` assertEqual "again" (Right ownLock, [Reread "a@1"]) (locking own "/w" noRequest ownLock),
      runTest "a path that an input's own lock file follows starts at that input" $
        let below = worldOf [("/w", [("a", from "github:o/a")]), ("a@1", [("b", from "github:o/b")]), ("b@1", [("c", from "github:o/c" `saying` [("x", following "d")]), ("d", from "github:o/d")]), ("c@1", [("x", from "github:o/d")]), ("d@1", [])]
         in assertEqual
              "locked"
              (Right [("a", "a@1"), ("a/b", "b@1"), ("a/b/c", "c@1"), ("a/b/c/x", "-> a/b/d"), ("a/b/d", "d@1")], [Fetched "a@1"])
              (at (lockedIn below "a@1" below) noRequest emptyLockFile),
      runTest "an entry the flake has no input for is dropped, and nothing is fetched" $
        assertEqual "locked" (Right emptyLockFile, []) (locking (throughMid []) "/w" noRequest midLock),
      runTest "an input of which only its name is said is what the registries know by it" $
        assertEqual
          "locked"
          (Right (Just ("flake:leaf", Nothing)), [Fetched "leaf@1"])
          ( let (lock, events) = locking (worldOf [("/w", [("leaf", unstated)]), ("leaf@1", [])]) "/w" noRequest emptyLockFile
             in (madeFrom "leaf" <$> lock, events)
          ),
      runTest "an input that is no flake is a tree, and one that was a flake keeps its entry" $
        let tree = throughMid [("mid", midInput {fiIsFlake = False})]
         in assertEqual "a tree" (Right [("mid", "mid@3")], [FetchedTree "mid@3"]) (at tree noRequest emptyLockFile)
              `andThen` assertEqual "kept" (Right midLock, []) (locking tree "/w" noRequest midLock),
      runTest "a relative path starts at the flake that says it, which its node names" $
        let near = worldOf [("/w", [("sub", from "path:./sub")]), ("/w/sub", [("x", from "path:./x"), ("up", from "path:../plain")]), ("/w/sub/x", []), ("/w/plain", [])]
            nearLock = lockOrEmpty near "/w"
         in assertEqual "locked" (Right [("sub", "./sub"), ("sub/up", "../plain"), ("sub/x", "./x")], [ReadBeside "/w/sub", ReadBeside "/w/plain", ReadBeside "/w/sub/x"]) (at near noRequest emptyLockFile)
              `andThen` assertEqual "parents" [Just ("path:./sub", Just ""), Just ("path:./x", Just "sub")] (map (`madeFrom` nearLock) ["sub", "sub/x"])
              `andThen` assertEqual "kept" (Right nearLock, []) (locking near "/w" noRequest nearLock)
              `andThen` assertEqual
                "locked anew where the entry starts at another flake"
                (Right nearLock, [ReadBeside "/w/sub", ReadBeside "/w/plain", ReadBeside "/w/sub/x"])
                (locking near "/w" noRequest (runIdentity (unfoldLockFile id (\() -> Identity (LockedNode (reference "path:./sub") (reference "path:./sub") True (Just (pathOf "a")) Map.empty)) (Map.singleton "sub" (LeadsTo ()))))),
      runTest "a relative input that the command line gives another reference is locked again the next time" $
        let near = worldOf [("/w", [("sub", from "path:./sub")]), ("/w/sub", []), ("other@1", [])]
            givenLock = lockAfter near (overriding ("sub" :| []) "github:o/other") emptyLockFile
         in assertEqual "given" (Just ("path:./sub", Nothing)) (madeFrom "sub" givenLock)
              `andThen` assertEqual "afterwards" (Right [("sub", "./sub")], [ReadBeside "/w/sub"]) (at near noRequest givenLock),
      runTest "a relative input is read again to update one below it" $
        let near = [("/w", [("sub", from "path:./sub")]), ("/w/sub", [("x", leafInput)]), ("leaf@1", [])]
         in assertEqual
              "locked"
              (Right [("sub", "./sub"), ("sub/x", "leaf@2")], [ReadBeside "/w/sub", Fetched "leaf@2"])
              (at (worldOf (("leaf@2", []) : near)) (updating ["sub" :| ["x"]]) (lockOrEmpty (worldOf near) "/w")),
      runTest "a relative path given for an input's input starts at the flake that gives it" $
        let near = worldOf [("/w", [("a", from "github:o/a" `saying` [("x", from "path:./near")])]), ("/w/near", []), ("a@1", [("x", leafInput)]), ("leaf@1", [])]
            nearLock = lockOrEmpty near "/w"
         in assertEqual "locked" (Right [("a", "a@1"), ("a/x", "./near")], [Fetched "a@1", ReadBeside "/w/near"]) (at near noRequest emptyLockFile)
              `andThen` assertEqual "made from" (Just ("path:./near", Just "")) (madeFrom "a/x" nearLock)
              `andThen` assertEqual "kept" (Right nearLock, []) (locking near "/w" noRequest nearLock),
      runTest "one that is given no more is found again in the input's own flake, however deep it is" $
        let top input = ("/w", [("a", input)])
            near = [("/w/near", []), ("a@1", [("x", leafInput)]), ("/a@1/near", []), ("leaf@1", [])]
            deep = [("/w/near", []), ("a@1", [("sub", from "path:./sub")]), ("/a@1/sub", [("x", leafInput)]), ("leaf@1", [])]
            given flakes said = lockOrEmpty (worldOf (top (from "github:o/a" `saying` said) : flakes)) "/w"
            now flakes said = at (worldOf (top (from "github:o/a") : flakes)) noRequest (given flakes said)
         in assertEqual
              "locked"
              (Right [("a", "a@1"), ("a/x", "leaf@1")], [Reread "a@1", Fetched "leaf@1"])
              (now near [("x", from "path:./near")])
              `andThen` assertEqual
                "below a relative input"
                (Right [("a", "a@1"), ("a/sub", "./sub"), ("a/sub/x", "leaf@1")], [Reread "a@1", ReadBeside "/a@1/sub", Fetched "leaf@1"])
                (now deep [("sub", unstated `saying` [("x", from "path:./near")])]),
      runTest "a relative input in an input's own lock file is locked again, as it starts elsewhere there" $
        let car = [("/w", [("c", from "github:o/car")]), ("car@1", [("sub", from "path:./sub")]), ("/car@1/sub", [("x", leafInput)]), ("leaf@1", [])]
            newer = lockedIn (worldOf car) "car@1" (worldOf (("leaf@2", []) : car))
            -- The input's own flake has a flake of the same name.
            below = [("/w", [("c", from "github:o/car")]), ("car@1", [("b", from "github:o/b")]), ("/car@1/sub", []), ("b@1", [("sub", from "path:./sub")]), ("/b@1/sub", [("x", leafInput)]), ("leaf@1", [])]
            belowWorld = lockedIn (worldOf below) "car@1" (worldOf below)
         in assertEqual "locked" (Right [("c", "car@1"), ("c/sub", "./sub"), ("c/sub/x", "leaf@2")], [Fetched "car@1", ReadBeside "/car@1/sub", Fetched "leaf@2"]) (at newer noRequest emptyLockFile)
              `andThen` assertEqual "made from" (Just ("path:./sub", Just "c")) (madeFrom "c/sub" (lockOrEmpty newer "/w"))
              `andThen` assertEqual
                "two levels down"
                (Right [("c", "car@1"), ("c/b", "b@1"), ("c/b/sub", "./sub"), ("c/b/sub/x", "leaf@1")], [Fetched "car@1", Reread "b@1", ReadBeside "/b@1/sub", Fetched "leaf@1"])
                (at belowWorld noRequest emptyLockFile)
              `andThen` assertEqual "made from" (Just ("path:./sub", Just "c/b")) (madeFrom "c/b/sub" (lockOrEmpty belowWorld "/w")),
      runTest "every flake on the way to such an input is read, for what it says of the inputs below it" $
        let flakes =
              [ ("/w", [("c", from "github:o/car")]),
                ("car@1", [("m", midInput)]),
                ("mid@1", [("b", from "github:o/b" `saying` [("x", following "y")]), ("y", leafInput)]),
                ("b@1", [("sub", from "path:./sub"), ("x", leafInput)]),
                ("/b@1/sub", []),
                ("leaf@1", [])
              ]
         in assertEqual
              "locked"
              ( Right [("c", "car@1"), ("c/m", "mid@1"), ("c/m/b", "b@1"), ("c/m/b/sub", "./sub"), ("c/m/b/x", "-> c/m/y"), ("c/m/y", "leaf@1")],
                [Fetched "car@1", Reread "mid@1", Reread "b@1", ReadBeside "/b@1/sub"]
              )
              (at (lockedIn (worldOf flakes) "car@1" (worldOf flakes)) noRequest emptyLockFile),
      runTest "so is one whose input is given another reference from above, and locking again then changes nothing" $
        let world =
              worldOf
                [ ("/w", [("a", from "github:o/a" `saying` [("b", from "github:o/b")])]),
                  ("a@1", [("b", from "github:o/older" `saying` [("r", from "path:./local")])]),
                  ("/a@1/local", []),
                  ("b@1", [("r", from "path:./sub")]),
                  ("/b@1/sub", [])
                ]
            held = lockOrEmpty world "/w"
         in assertEqual "locked" ([("a", "a@1"), ("a/b", "b@1"), ("a/b/r", "./local")], Just ("path:./local", Just "a")) (outline held, madeFrom "a/b/r" held)
              `andThen` assertEqual "again" (Right held, [Reread "a@1"]) (locking world "/w" noRequest held),
      runTest "so is one that says what an input follows below an input given another reference, in an own lock file" $
        let flakes =
              [ ("/w", [("c", from "github:o/c")]),
                ("c@1", [("a", from "github:o/a" `saying` [("b", from "github:o/b")])]),
                ("a@1", [("b", from "github:o/older" `saying` [("x", following "y")]), ("y", leafInput)]),
                ("b@1", [("sub", from "path:./sub"), ("x", from "github:o/x")]),
                ("/b@1/sub", []),
                ("leaf@1", []),
                ("x@1", [])
              ]
         in assertEqual
              "locked"
              ( Right [("c", "c@1"), ("c/a", "a@1"), ("c/a/b", "b@1"), ("c/a/b/sub", "./sub"), ("c/a/b/x", "-> c/a/y"), ("c/a/y", "leaf@1")],
                [Fetched "c@1", Reread "a@1", Reread "b@1", ReadBeside "/b@1/sub"]
              )
              (at (lockedIn (worldOf flakes) "c@1" (worldOf flakes)) noRequest emptyLockFile),
      runTest "a relative input in an own lock file is not the one of the same path that a flake above gives" $
        let flakes =
              [ ("/w", [("d", from "github:o/d" `saying` [("s", from "path:./sub")])]),
                ("/w/sub", [("q", leafInput)]),
                ("d@1", [("s", from "path:./sub")]),
                ("/d@1/sub", [("z", leafInput)]),
                ("leaf@1", [])
              ]
         in assertEqual
              "locked"
              (Right [("d", "d@1"), ("d/s", "./sub"), ("d/s/q", "leaf@1")], [Fetched "d@1", ReadBeside "/w/sub", Fetched "leaf@1"])
              (at (lockedIn (worldOf flakes) "d@1" (worldOf flakes)) noRequest emptyLockFile),
      runTest "a flake between one that gives a relative path and the input it is for is read, in an own lock file" $
        let flakes =
              [ ("/w", [("d", from "github:o/d")]),
                ("d@1", [("b", from "github:o/b" `saying` [("s", from "path:./sub")])]),
                ("/d@1/sub", [("x", from "github:o/x")]),
                ("b@1", [("s", from "github:o/older" `saying` [("x", following "y")]), ("y", leafInput)]),
                ("leaf@1", []),
                ("x@1", [])
              ]
         in assertEqual
              "locked"
              (Right [("d", "d@1"), ("d/b", "b@1"), ("d/b/s", "./sub"), ("d/b/s/x", "-> d/b/y"), ("d/b/y", "leaf@1")], [Fetched "d@1", Reread "b@1", ReadBeside "/d@1/sub"])
              (at (lockedIn (worldOf flakes) "d@1" (worldOf flakes)) noRequest emptyLockFile),
      runTest "an input two levels down goes on following another when that is said no more, until it is updated" $
        let flakes top = worldOf [("/w", top), ("deep@1", [("b", midInput)]), ("mid@1", [("x", leafInput)]), ("leaf@1", [])]
            linkedLock = lockOrEmpty (flakes [("deep", from "github:o/deep" `saying` [("b", unstated `saying` [("x", following "leaf")])]), ("leaf", leafInput)]) "/w"
            alone = flakes [("deep", from "github:o/deep")]
         in assertEqual "linked" [("deep", "deep@1"), ("deep/b", "mid@1"), ("deep/b/x", "-> leaf"), ("leaf", "leaf@1")] (outline linkedLock)
              `andThen` assertEqual "kept" (Right linkedLock, []) (locking (flakes [("deep", from "github:o/deep"), ("leaf", leafInput)]) "/w" noRequest linkedLock)
              `andThen` assertEqual "without the other" (Left ([], "input 'deep/b/x' follows a non-existent input 'leaf'"), []) (at alone noRequest linkedLock)
              `andThen` assertEqual
                "updated"
                (Right [("deep", "deep@1"), ("deep/b", "mid@1"), ("deep/b/x", "leaf@1")], [Fetched "deep@1", Fetched "mid@1", Fetched "leaf@1"])
                (at alone (updating ["deep" :| []]) linkedLock),
      runTest "an input of which nothing is said does not keep the reference the command line gave it" $
        let named = worldOf [("/w", [("leaf", unstated)]), ("leaf@1", []), ("other@1", [])]
            givenLock = lockAfter named (overriding ("leaf" :| []) "github:o/other") emptyLockFile
         in assertEqual "given" (Just ("github:o/other", Nothing)) (madeFrom "leaf" givenLock)
              `andThen` assertEqual "afterwards" (Right [("leaf", "leaf@1")], [Fetched "leaf@1"]) (at named noRequest givenLock),
      runTest "an entry whose URL holds the directory it is locked in is kept" $
        let url = "git+https://example.org/r?dir=s"
            old = reference url
            spelled = old {flakeInput = (flakeInput old) {inputAttrs = Map.insert "url" (AttrString "https://example.org/r?dir=s") (inputAttrs (flakeInput old))}}
            held = runIdentity (unfoldLockFile id (\() -> Identity (LockedNode spelled spelled True Nothing Map.empty)) (Map.singleton "a" (LeadsTo ())))
         in assertEqual "kept" (Right held, []) (locking (worldOf [("/w", [("a", from url)])]) "/w" noRequest held),
      runTest "on Windows a path that starts at a root and names no drive is no relative one, so its entry is kept" $
        let input = from "path:/src/dep"
            node = LockedNode (lockedAt "/nix/store/00000000000000000000000000000000-source") (reference "path:/src/dep") True Nothing Map.empty
            held = runIdentity (unfoldLockFile id (\() -> Identity node) (Map.singleton "a" (LeadsTo ())))
            windows = (sourcesOf (worldOf [])) {srcContext = flakesOn {icPathRules = WindowsPaths}}
         in assertEqual "kept" (Right held, []) (first (fmap lkLock) (runWriter (runExceptT (lockFlake windows noRequest "/w" (Map.singleton "a" input) held)))),
      runTest "an entry with a parent, though its reference is no relative path, is locked anew and has none then" $
        let entry place url = LockedNode (lockedAt place) (reference url) True
            meaningless = Just (pathOf "x")
            leaf = worldOf [("/w", [("leaf", leafInput)]), ("leaf@1", []), ("leaf@2", [])]
            leafHeld = runIdentity (unfoldLockFile id (\() -> Identity (entry "leaf@1" "github:o/leaf" meaningless Map.empty)) (Map.singleton "leaf" (LeadsTo ())))
            -- The entry of d has not the input that d has, but another, which
            -- has such a parent and gives an input of its input a path.
            below = worldOf [("/w", [("d", from "github:o/d")]), ("d@1", [("own", leafInput)]), ("mid@1", [("b", from "github:o/b" `saying` [("s", from "path:./sub")])]), ("/mid@1/sub", []), ("b@1", [("s", leafInput)]), ("leaf@1", [])]
            belowHeld = runIdentity (unfoldLockFile id (\name -> Identity (if name == "d" then entry "d@1" "github:o/d" Nothing (Map.singleton "a" (LeadsTo "a")) else entry "mid@1" "github:o/mid" meaningless Map.empty)) (Map.singleton "d" (LeadsTo ("d" :: Text))))
            once = lockAfter below noRequest belowHeld
            twice = lockAfter below noRequest once
         in assertEqual "locked" (Right [("leaf", "leaf@2")], [Fetched "leaf@2"]) (at leaf noRequest leafHeld)
              `andThen` assertEqual "made from" (Just ("github:o/leaf", Nothing)) (madeFrom "leaf" (lockAfter leaf noRequest leafHeld))
              `andThen` assertEqual
                "below a flake that is not read"
                (Right [("d", "d@1"), ("d/a", "mid@1"), ("d/a/b", "b@1"), ("d/a/b/s", "./sub")], [Fetched "mid@1", Fetched "b@1", ReadBeside "/mid@1/sub"])
                (at below noRequest belowHeld)
              `andThen` assertEqual
                "the next time, when it is read for the path given below it"
                (Right [("d", "d@1"), ("d/own", "leaf@1")], [Reread "d@1", Fetched "leaf@1"])
                (at below noRequest once)
              `andThen` assertEqual "from then on" (Right twice, []) (locking below "/w" noRequest twice),
      runTest "an input goes on with what a flake gives it no more, until its own flake is read for a path given below it" $
        let flakes said = worldOf [("/w", [("d", from "github:o/d" `saying` said)]), ("d@1", [("f", leafInput), ("g", leafInput)]), ("mid@1", [("b", from "github:o/b" `saying` [("s", from "path:./sub")])]), ("/mid@1/sub", []), ("b@1", [("s", leafInput)]), ("leaf@1", []), ("other@1", [])]
            edited = flakes [("f", midInput)]
            before = lockOrEmpty (flakes [("g", from "github:o/other")]) "/w"
            once = lockAfter edited noRequest before
            twice = lockAfter edited noRequest once
            below g = [("d", "d@1"), ("d/f", "mid@1"), ("d/f/b", "b@1"), ("d/f/b/s", "./sub"), ("d/g", g)]
         in assertEqual "before" [("d", "d@1"), ("d/f", "leaf@1"), ("d/g", "other@1")] (outline before)
              `andThen` assertEqual "once" (Right (below "other@1"), [Fetched "mid@1", Fetched "b@1", ReadBeside "/mid@1/sub"]) (at edited noRequest before)
              `andThen` assertEqual "twice" (Right (below "leaf@1")) (fst (at edited noRequest once))
              `andThen` assertEqual "from then on" (Right twice) (fst (locking edited "/w" noRequest twice)),
      runTest "an entry with a relative input that leads back to it is not what that input is, and the flake is read" $
        let world = worldOf [("/w", [("a", from "path:./sub")]), ("/w/sub", [("own", leafInput)]), ("leaf@1", [])]
            sub = reference "path:./sub"
            held = runIdentity (unfoldLockFile id (\() -> Identity (LockedNode sub sub True (Just (InputPath [])) (Map.singleton "b" (LeadsTo ())))) (Map.singleton "a" (LeadsTo ())))
         in assertEqual "locked" (Right [("a", "./sub"), ("a/own", "leaf@1")], [ReadBeside "/w/sub", Fetched "leaf@1"]) (at world noRequest held),
      runTest "inputs that share an entry have one each" $
        let shared = worldOf [("/w", [("a", leafInput), ("b", leafInput)]), ("leaf@1", [])]
            node = LockedNode (lockedAt "leaf@1") (reference "github:o/leaf") True Nothing Map.empty
            held = runIdentity (unfoldLockFile id (\() -> Identity node) (Map.fromList [("a", LeadsTo ()), ("b", LeadsTo ())]))
         in assertEqual "keys" (Right ["a", "b"], []) (let (lock, events) = locking shared "/w" noRequest held in (map nodeKeyText . Map.keys . lockNodes <$> lock, events)),
      runTest "what is asked of an input there is none of is warned of" $
        let stray = throughMid [("mid", midInput `saying` [("zzz", leafInput), ("yyy", unstated)])]
         in assertEqual
              "of a flake"
              (Right midLock, [Warned "input 'mid' has an override for a non-existent input 'zzz'"])
              (locking stray "/w" noRequest midLock)
              `andThen` assertEqual
                "of the command line"
                ( Right midLock,
                  [ Warned "input '' has an override for a non-existent input 'nope'",
                    Reread "mid@3",
                    Warned "the flag '--override-input nope github:o/x' does not match any input",
                    Warned "'mid/nope' does not match any input of this flake"
                  ]
                )
                (locking mid "/w" (overriding ("nope" :| []) "github:o/x") {lrUpdates = TheseInputs (Set.singleton ("mid" :| ["nope"]))} midLock)
              `andThen` assertEqual
                "of one that follows another"
                [Reread "mid@3", Warned "'mid/leaf' does not match any input of this flake"]
                (let linked = throughMid followed in snd (locking linked "/w" (updating ["mid" :| ["leaf"]]) (lockAfter linked noRequest midLock))),
      runTest "a path to nowhere, and one that comes back, are refused" $
        assertEqual
          "refusals"
          [Left ([], "input 'a' follows a non-existent input 'nope'"), Left ([], "follow cycle detected: [b -> c -> a -> b]")]
          (map (\inputs -> fst (at (worldOf [("/w", inputs)]) noRequest emptyLockFile)) [[("a", following "nope")], [("a", following "b"), ("b", following "c"), ("c", following "a")]]),
      runTest "flakes that take each other are refused, unless one takes the flake itself" $
        let circular = worldOf [("/w", [("p", from "github:o/p")]), ("p@1", [("q", from "github:o/q")]), ("q@1", [("p", from "github:o/p")])]
            closed = worldOf [("/w", [("p", from "github:o/p" `saying` [("q", from "github:o/q" `saying` [("p", following "")])])]), ("p@1", [("q", from "github:o/q")]), ("q@1", [("p", from "github:o/p")])]
         in assertEqual "refused" (Left (updatingLines ["p", "p/q", "p/q/p"], "found circular import of flake 'github:o/p'")) (fst (at circular noRequest emptyLockFile))
              `andThen` assertEqual "closed" (Right [("p", "p@1"), ("p/q", "q@1"), ("p/q/p", "-> ")]) (fst (at closed noRequest emptyLockFile)),
      runTest "what fails is named by the inputs it is for" $
        assertEqual
          "refused"
          (Left (updatingLines ["mid", "mid/leaf"], "cannot find flake 'flake:gone' in the flake registries"))
          (fst (at (worldOf [("/w", [("mid", midInput)]), ("mid@1", [("leaf", from "gone")])]) noRequest emptyLockFile)),
      runTest "an unlocked reference is refused where it is asked to be, unless it is relative or has an entry" $
        let refusing = noRequest {lrUnlocked = RefuseUnlocked}
            near = worldOf [("/w", [("sub", from "path:./sub"), ("leaf", from ("github:o/leaf/" <> T.replicate 40 "1"))]), ("/w/sub", []), ("leaf@1", [])]
         in assertEqual "refused" (Left (updatingLines ["mid"], "cannot update unlocked flake input 'mid' in pure mode"), []) (at mid refusing emptyLockFile)
              `andThen` assertEqual "with an entry" (Right midLock, []) (locking mid "/w" refusing midLock)
              `andThen` assertEqual "locked or relative" (Right [("leaf", "leaf@1"), ("sub", "./sub")]) (fst (at near refusing emptyLockFile)),
      runTest "an entry that leads back to itself is refused" $
        let node name = LockedNode (lockedAt (name <> "@1")) (reference ("github:o/" <> name)) True Nothing
            held = runIdentity (unfoldLockFile id (\name -> Identity (if name == "a" then node "a" (Map.singleton "b" (LeadsTo "b")) else node "b" (Map.singleton "a" (LeadsTo "a")))) (Map.singleton "a" (LeadsTo ("a" :: Text))))
         in assertEqual
              "refused"
              (Left (updatingLines ["a", "a/b", "a/b/a"], "the lock file's entry for the input 'a/b/a' leads back to itself"))
              (fst (at (worldOf [("/w", [("a", from "github:o/a")])]) noRequest held)),
      runTest "the places of the flakes and trees that were fetched are known by their nodes" $
        assertEqual
          "places"
          (Right (Map.fromList [("leaf", "leaf@2"), ("mid", "mid@3")]))
          (Map.mapKeys nodeKeyText . lkPlaces <$> fst (runLocking mid "/w" (updating ["mid" :| ["leaf"]]) midLock)),
      runTest "what is locked stays, though every repository has moved on, and is read again where it is locked if at all" stays,
      runTest "a lock file that nothing here wrote is refused, or comes to one that stays" settles,
      runTest "the lock file of an input changes nothing where it is up to date" current,
      runTest "an update brings an input to what its reference names now, and leaves every other as it was" updates,
      runTest "what the command line gave an input in place of its flake's reference stays without it" lasts,
      runTest "every input is updated as if there were no lock file" anew
    ]
  where
    lockAfter world request held = fromRight emptyLockFile (fst (locking world "/w" request held))
    updatingLines = map (\path -> "while updating the flake input '" <> path <> "'")

-- ---------------------------------------------------------------------------
-- Generated flakes
-- ---------------------------------------------------------------------------

-- | Flakes at @\/w@ and in five repositories, each with inputs from those
-- after it, some with a flake in a directory of theirs, and some with the lock
-- file they come to by themselves.  What an input follows, and most of what is
-- said of an input's inputs, is there.
genWorld :: QC.Gen World
genWorld = foldr (\repo world -> world >>= addFlake repo) (pure (worldOf [("other@1", [])])) [0 .. lastRepo]
  where
    addFlake repo world = do
      hasSub <- if repo < lastRepo then QC.arbitrary else pure False
      subInputs <- genInputs world repo False
      let place = if repo == 0 then "/w" else repoName repo <> "@1"
          known = world {wdHeads = Map.insert (repoName repo) 1 (wdHeads world)}
          withSub = if hasSub then holding (beside place "./sub") subInputs known else known
      inputs <- genInputs withSub repo hasSub
      let unlocked = holding place inputs withSub
      QC.elements [unlocked, lockedIn unlocked place unlocked]

-- | A world with a flake at a place, which has no lock file.
holding :: Text -> Map InputName FlakeInput -> World -> World
holding place inputs world = world {wdFlakes = Map.insert place (MadeUp inputs emptyLockFile) (wdFlakes world)}

lastRepo :: Int
lastRepo = 5

repoName :: Int -> Text
repoName repo = "r" <> T.pack (show repo)

-- | The inputs of a flake in the repository of a number, given whether it has
-- a flake in a directory of its own.
genInputs :: World -> Int -> Bool -> QC.Gen (Map InputName FlakeInput)
genInputs world repo hasSub
  | repo == lastRepo = pure Map.empty
  | otherwise = do
      count <- QC.chooseInt (if repo == 0 then 1 else 0, 3)
      referring <- QC.shuffle ["a", "b", "c", "d"] >>= traverse (\name -> (,) name <$> genReferring) . take count
      named <- QC.frequency [(4, pure []), (1, (\later -> [(repoName later, unstated)]) <$> genLater repo)]
      let inputs = referring ++ named
      told <- traverse (\(name, input) -> (,) name . saying input <$> genSaid 1 (filter (/= name) (map fst inputs)) (inputsOf (name, input))) inputs
      links <- if null inputs then pure [] else QC.sublistOf ["e", "f"] >>= traverse (\name -> (,) name <$> genLink inputs)
      pure (Map.fromList (told ++ links))
  where
    genReferring = do
      source <- QC.frequency ((6, ("github:o/" <>) . repoName <$> genLater repo) : [(2, pure "path:./sub") | hasSub])
      isFlake <- QC.frequency [(7, pure True), (1, pure False)]
      pure (from source) {fiIsFlake = isFlake}
    -- An input that follows another, or an input of it.
    genLink inputs = do
      (name, input) <- QC.elements inputs
      following . T.intercalate "/" . (name :) <$> QC.elements ([] : map pure (Map.keys (inputsOf (name, input))))
    -- What is said of some of an input's inputs.
    genSaid :: Int -> [InputName] -> Map InputName FlakeInput -> QC.Gen [(InputName, FlakeInput)]
    genSaid depth siblings inputs = do
      chosen <- filterM (const (QC.frequency [(1, pure True), (2, pure False)])) (Map.toList inputs)
      traverse (\(name, input) -> (,) name <$> genSaidOf depth siblings (name, input)) chosen
    genSaidOf depth siblings input =
      QC.frequency $
        [(3, following <$> QC.elements siblings) | not (null siblings)]
          ++ [(3, from . ("github:o/" <>) . repoName <$> genLater repo)]
          ++ [(1, pure (from "path:./sub")) | hasSub]
          ++ [(1, saying unstated <$> if depth == 0 then pure [] else genSaid (depth - 1) siblings (inputsOf input))]
    inputsOf (name, input) = case fiSource input of
      _ | not (fiIsFlake input) -> Map.empty
      Just (FromReference ref) -> declaredAt (attr "repo" ref)
      Just (FromInput _) -> Map.empty
      Nothing -> declaredAt name
    declaredAt name = maybe Map.empty (\(MadeUp inputs _) -> inputs) (Map.lookup (name <> "@1") (wdFlakes world))

-- | A repository after the one of a number.
genLater :: Int -> QC.Gen Int
genLater repo = QC.chooseInt (repo + 1, lastRepo)

-- | A world, and the lock file the flake at @\/w@ has in it: none, or the one
-- of what the flake was before it was edited.
genHeldWorld :: QC.Gen (World, LockFile)
genHeldWorld = do
  world <- genWorld
  earlier <- genInputs world 0 (Map.member "/w/sub" (wdFlakes world))
  (,) world <$> QC.elements [emptyLockFile, lockOrEmpty (holding "/w" earlier world) "/w"]

-- | A lock file of whoever's making.  Its nodes are locked at the repositories
-- of a world, whatever they were made from, and at relative paths, whatever
-- they start at, and each has any inputs.  An input has a node for each path
-- that leads to its entry, so there are few of those.
--
-- Only a relative path has a parent, since another entry with one is locked
-- anew, where it may be below a flake that is read only the next time.
genAnyLock :: QC.Gen LockFile
genAnyLock = genLockFile 3 genName (QC.frequency [(3, atRepository), (2, atPath)])
  where
    genName = QC.elements ["a", "b", "c", "d", "e"]
    atRepository = (\locked original isFlake -> LockedNode (lockedAt (locked <> "@1")) (reference ("github:o/" <> original)) isFlake Nothing Map.empty) <$> genRepo <*> genRepo <*> QC.arbitrary
    genRepo = repoName <$> genLater 0
    atPath = (\isFlake parent -> LockedNode sub sub isFlake parent Map.empty) <$> QC.arbitrary <*> QC.oneof [pure Nothing, Just <$> genPath genName]
    sub = reference "path:./sub"

-- | A world, and such a lock file for the flake at @\/w@ in it, which has
-- inputs from the references the entries were made from.
genAnyHeldWorld :: QC.Gen (World, LockFile)
genAnyHeldWorld = do
  world <- genWorld
  held <- genAnyLock
  let ofEntry input = case input of
        Follows path -> Just (FlakeInput (Just (FromInput path)) True Map.empty)
        LeadsTo key -> (\node -> FlakeInput (Just (FromReference (nodeOriginal node))) (nodeIsFlake node) Map.empty) <$> Map.lookup key (lockNodes held)
  pure (holding "/w" (Map.mapMaybe ofEntry (lockInputs held)) world, held)

-- | A world, and an input of the flake at @\/w@ in it, if there is one that
-- can be locked.
genLocked :: QC.Gen (World, Maybe (NonEmpty InputName))
genLocked = do
  world <- genWorld
  let paths = [name :| names | (InputPath (name : names), LeadsTo _) <- inputsByPath (lockOrEmpty world "/w")]
  (,) world <$> if null paths then pure Nothing else Just <$> QC.elements paths

-- | A world in which every repository has a second commit, a flake with no
-- inputs, that its name and its reference now lead to.
movedOn :: World -> World
movedOn world = foldr (\repo -> holding (repo <> "@2") Map.empty) world {wdHeads = Map.map (const 2) (wdHeads world)} (Map.keys (wdHeads world))

-- | Each input of a lock file by its path, a node without its inputs.
entriesOf :: LockFile -> Map InputPath (NodeInput (LockedNode ()))
entriesOf lock = Map.fromList [(path, (\(_, node) -> node {nodeInputs = Map.empty}) <$> input) | (path, input) <- inputsByPath lock]

-- | Whether no flake gives an input's input a relative path.  Where one does,
-- each flake on the way to that input is read the next time, and one whose entry
-- was taken at its word before may have other inputs than that says.  Nothing is
-- claimed of such a world: the next run may fetch what those inputs name, or
-- refuse them.
givesNoPath :: World -> Bool
givesNoPath = all (\(MadeUp inputs _) -> not (any (any gives . fiOverrides) inputs)) . wdFlakes
  where
    gives input = any isPath (fiSource input) || any gives (fiOverrides input)
    isPath source = case source of
      FromReference ref -> attr "type" ref == "path"
      FromInput _ -> False

-- | Whether what a flake is locked to is what it is locked to again, with
-- nothing fetched, once every reference names something else.
staysLocked :: (World, LockFile) -> QC.Property
staysLocked (world, held) = case fst (locking world "/w" noRequest held) of
  Right lock
    | givesNoPath world ->
        let (outcome, events) = locking (movedOn world) "/w" noRequest lock
            shown = outline lock
         in QC.counterexample (show (shown, outline <$> outcome, events))
              . QC.cover 50 (Map.size (lockNodes lock) >= 3) "three inputs that are locked"
              . QC.cover 40 (any (T.isPrefixOf "-> " . snd) shown) "an input that follows another"
              . QC.cover 10 (any (T.isPrefixOf "./" . snd) shown) "a relative input"
              . QC.cover 20 (held /= emptyLockFile) "an edited flake"
              . QC.cover 10 (not (null events)) "a flake that is read again"
              $ outcome == Right lock && not (any isFetch events)
  _ -> QC.property QC.Discard

-- | Whether a flake with any lock file is refused, or is locked to what it is
-- locked to again with nothing fetched.
settlesOrRefuses :: (World, LockFile) -> QC.Property
settlesOrRefuses (world, held) = case fst (locking world "/w" noRequest held) of
  _ | not (givesNoPath world) -> QC.property QC.Discard
  Left _ -> QC.cover 0 False "locked" True
  Right lock ->
    let (outcome, events) = locking (movedOn world) "/w" noRequest lock
        kept = [() | (path, LeadsTo node) <- Map.toList (entriesOf lock), Just (LeadsTo old) <- [Map.lookup path (entriesOf held)], node == old]
     in QC.counterexample (show (outline held, outline lock, outline <$> outcome, events))
          . QC.cover 30 True "locked"
          . QC.cover 3 (length kept >= 2) "two entries that are kept"
          . QC.cover 5 (any (T.isPrefixOf "./" . snd) (outline lock)) "a relative input"
          $ outcome == Right lock && not (any isFetch events)

-- | Whether no flake speaks of an input further down than an input's input.
-- Where one does, the entry of a flake in between may be kept, and what that
-- one says of the same input is not known then, for us as for upstream.
saysNoFurther :: World -> Bool
saysNoFurther = all (\(MadeUp inputs _) -> all (all (Map.null . fiOverrides) . fiOverrides) inputs) . wdFlakes

-- | Whether a flake is locked as if none of the others had a lock file, where
-- each has the one it comes to by itself.
ownLocksChangeNothing :: World -> QC.Property
ownLocksChangeNothing world = case fst (locking bare "/w" noRequest emptyLockFile) of
  Right lock | saysNoFurther world -> fst (locking world "/w" noRequest emptyLockFile) QC.=== Right lock
  _ -> QC.property QC.Discard
  where
    bare = world {wdFlakes = Map.map (\(MadeUp inputs _) -> MadeUp inputs emptyLockFile) (wdFlakes world)}

-- | Whether an update of one input changes nothing outside it.
updatesAlone :: World -> Maybe (NonEmpty InputName) -> QC.Property
updatesAlone world updated = case (updated, fst (locking world "/w" noRequest emptyLockFile)) of
  (Just path, Right lock)
    | saysNoFurther world,
      (Right after, _) <- locking (movedOn world) "/w" noRequest {lrUpdates = TheseInputs (Set.singleton path)} lock ->
        let outside = Map.filterWithKey (\(InputPath names) _ -> not (toList path `isPrefixOf` names)) . entriesOf
            isNew place = "@2" `T.isSuffixOf` place || "./" `T.isPrefixOf` place
         in QC.counterexample (show (outline lock, outline after)) $
              outside after == outside lock && maybe False isNew (lookup (inputPathText (InputPath (toList path))) (outline after))
  _ -> QC.property QC.Discard

-- | Whether a reference the command line gives an input stays, where the
-- entry's original is the one it had, and no path.
overrideLasts :: World -> Maybe (NonEmpty InputName) -> QC.Property
overrideLasts world given = case (given, fst (locking world "/w" noRequest emptyLockFile)) of
  (Just path, Right lock)
    | (Right overridden, _) <- locking (movedOn world) "/w" noRequest {lrOverrides = Map.singleton path (reference "github:o/other")} lock,
      Just had <- original path lock,
      attr "type" had == "github",
      original path overridden == Just had ->
        let (outcome, events) = locking (movedOn world) "/w" noRequest overridden
         in QC.counterexample (show (outline overridden, outline <$> outcome, events)) (outcome == Right overridden && not (any isFetch events))
  _ -> QC.property QC.Discard
  where
    original path lock = case Map.lookup (InputPath (toList path)) (entriesOf lock) of
      Just (LeadsTo node) -> Just (nodeOriginal node)
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- The plan
-- ---------------------------------------------------------------------------

-- | A command that writes a changed lock file to the flake's directory, and
-- only warns of an input that is not locked.
writing :: LockUse
writing = LockUse WritesLock Nothing AllowsChanges WarnsOfUnlocked RefuseDirtyLocks LeavesUncommitted

-- | The lock file of a flake whose one input, @leaf@, has the node given.
lockOf :: LockedNode () -> LockFile
lockOf node = runIdentity (unfoldLockFile id (\() -> Identity node) (Map.singleton "leaf" (LeadsTo ())))

-- | One input, and the lock file of it.
leafNode :: LockedNode ()
leafNode = LockedNode (lockedAt "leaf@1") (reference "github:o/leaf") True Nothing Map.empty

one :: LockFile
one = lockOf leafNode

-- | What becomes of a lock file.
testLockPlan :: IO [Bool]
testLockPlan = do
  putStrLn "flake/lock-plan"
  lockPath <- OsPath.encodeUtf "/w/sub/flake.lock"
  otherPath <- OsPath.encodeUtf "/other.lock"
  let placeAt = LockPlace lockPath PlainTree "sub/flake.lock"
      flakeAt presence = LockedFlake "path:/w?dir=sub" (Just (placeAt presence))
      nowhere = LockedFlake "github:o/r" Nothing
      planned use flake held lock = fst (runChecked (planLock flakesOn use flake held lock))
      output = writing {luOutput = Just otherPath}
      inMemory = writing {luWriting = KeepsInMemory}
      committed summary = writing {luCommit = CommitsLock summary}
      everyUse = [LockUse w o c u d k | w <- [WritesLock, KeepsInMemory], o <- [Nothing, Just otherPath], c <- [AllowsChanges, RefusesChanges], u <- [RefusesUnlocked, WarnsOfUnlocked, SilentOfUnlocked], d <- [RefuseDirtyLocks, AllowDirtyLocks], k <- [LeavesUncommitted, CommitsLock ""]]
      everyFlake = [nowhere, flakeAt LockIsThere, flakeAt LockIsMissing]
  sequence
    [ runTest "a lock file that is the one the flake has is left, whatever is asked, unless it is to go to another file" $
        assertEqual
          "plans"
          ([], Right (WriteOutput otherPath))
          ([planned use flake one one | use <- everyUse, isNothing (luOutput use), flake <- everyFlake, planned use flake one one /= Right LeaveLock], planned output (flakeAt LockIsThere) one one),
      runTest "a lock file is written once what changed is told, and in other words where there was none" $
        assertEqual
          "plans"
          [ Right (WriteLock (placeAt LockIsMissing) ("creating lock file \"/w/sub/flake.lock\": \n" <> addedLeaf "\ESC[32;1m" "\ESC[0m") Nothing),
            Right (WriteLock (placeAt LockIsThere) ("updating lock file \"/w/sub/flake.lock\":\n" <> addedLeaf "\ESC[32;1m" "\ESC[0m") Nothing),
            Right (WriteLock (placeAt LockIsThere) "updating lock file \"/w/sub/flake.lock\"" Nothing)
          ]
          [ planned writing (flakeAt LockIsMissing) emptyLockFile one,
            planned writing (flakeAt LockIsThere) emptyLockFile one,
            planned writing (flakeAt LockIsThere) one (lockOf (leafNode {nodeIsFlake = False}))
          ],
      runTest "a commit says what was done and what changed, without colours" $
        assertEqual
          "messages"
          [ Just ("sub/flake.lock: Add\n\nFlake lock file updates:\n\n" <> TE.encodeUtf8 (addedLeaf "" "") <> "\n"),
            Just ("sub/flake.lock: Update\n\nFlake lock file updates:\n\n" <> TE.encodeUtf8 (addedLeaf "" "") <> "\n"),
            Just ("lock: caf\xE9\n\nFlake lock file updates:\n\n" <> TE.encodeUtf8 (addedLeaf "" "") <> "\n")
          ]
          [ either (const Nothing) messageOf (planned (committed summary) (flakeAt presence) emptyLockFile one)
          | (summary, presence) <- [("", LockIsMissing), ("", LockIsThere), ("lock: caf\xE9", LockIsThere)]
          ],
      runTest "a lock file that is not to be written is used, with what changed" $
        assertEqual
          "plans"
          (replicate 2 (Right (UseChanged ("not writing modified lock file of flake 'github:o/r':\n" <> addedLeaf "\ESC[32;1m" "\ESC[0m"))))
          [planned use nowhere emptyLockFile one | use <- [inMemory, inMemory {luChanges = RefusesChanges, luOutput = Just otherPath}]]
          `andThen` assertEqual
            "by itself"
            [Right Nothing, Right (Just ("not writing modified lock file of flake 'f':\n" <> addedLeaf "\ESC[32;1m" "\ESC[0m"))]
            [fst (runChecked (usedInMemory flakesOn "f" held one)) | held <- [one, emptyLockFile]],
      runTest "a flake that is nowhere to be written to is refused, but for another file" $
        assertEqual
          "plans"
          [Left "cannot write modified lock file of flake 'github:o/r' (use '--no-write-lock-file' to ignore)", Right (WriteOutput otherPath)]
          [planned writing nowhere emptyLockFile one, planned output nowhere emptyLockFile one],
      runTest "a lock file with an input that is not locked is refused, or used, unless a hash checks it and that is allowed" $
        assertEqual
          "plans"
          [ Left "Not writing lock file of flake 'path:/w?dir=sub' because it has an unlocked input ('git+file:///d'). Use '--allow-dirty-locks' to allow this anyway.",
            Right (UseUnlocked (Just "not writing lock file of flake 'path:/w?dir=sub' because it has an unlocked input ('git+file:///d')")),
            Right (UseUnlocked Nothing),
            Right (WriteLock (placeAt LockIsThere) "updating lock file \"/w/sub/flake.lock\":\n\8226 \ESC[32;1mAdded input 'leaf':\ESC[0m\n    'git+file:///d'" Nothing)
          ]
          [ planned use (flakeAt LockIsThere) emptyLockFile (lockOf dirtyNode)
          | use <- [writing {luUnlocked = RefusesUnlocked}, writing, writing {luUnlocked = SilentOfUnlocked}, writing {luDirtyLocks = AllowDirtyLocks}]
          ],
      runTest "a lock file that may not change is refused, once every other reason not to write it is looked at" $
        let refusing = writing {luChanges = RefusesChanges}
         in assertEqual
              "plans"
              [ Left "flake 'path:/w?dir=sub' requires lock file changes but they're not allowed due to '--no-update-lock-file'",
                Left "cannot write modified lock file of flake 'github:o/r' (use '--no-write-lock-file' to ignore)",
                Right (UseUnlocked Nothing)
              ]
              [ planned refusing (flakeAt LockIsThere) emptyLockFile one,
                planned refusing nowhere emptyLockFile one,
                planned refusing {luUnlocked = SilentOfUnlocked} (flakeAt LockIsThere) emptyLockFile (lockOf dirtyNode)
              ],
      runTest "another file is not committed" $
        assertEqual
          "plan"
          (Left "'--commit-lock-file' and '--output-lock-file' are incompatible")
          (planned output {luCommit = CommitsLock ""} (flakeAt LockIsThere) emptyLockFile one)
    ]
  where
    dirtyNode = leafNode {nodeLocked = withHash (reference "git+file:///d")}
    withHash ref = ref {flakeInput = (flakeInput ref) {inputAttrs = Map.insert "narHash" (AttrString narHash) (inputAttrs (flakeInput ref))}}
    addedLeaf colour plain = "\8226 " <> colour <> "Added input 'leaf':" <> plain <> "\n    'github:o/leaf/" <> T.replicate 40 "1" <> "?narHash=" <> T.replace "=" "%3D" (TE.decodeUtf8 narHash) <> "' (2023-11-14)"
    messageOf plan = case plan of
      WriteLock _ _ message -> message
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Writing
-- ---------------------------------------------------------------------------

-- | Where a flake's lock file goes.
testLockPlace :: IO [Bool]
testLockPlace = do
  putStrLn "flake/lock-place"
  let there = ["/w", "/w/flake.lock", "/r", "/r/.git", "/bare", "/store/x", "/store/r/.git"] :: [Text]
      placeOf url = runIdentity (lockPlace (Identity . (`elem` there) . named) (Identity . T.isPrefixOf "/store/" . named) flakesOn (reference url))
      -- Windows joins a path with a backslash.
      named = T.replace "\\" "/" . hostPathText
      shown place = (named (lpPath place), lpInTree place, lpPresence place, treeOf (lpTree place))
      treeOf tree = case tree of
        PlainTree -> Nothing
        GitWorkTree path -> Just (named path)
  sequence
    [ runTest "a flake at a path has its lock file beside its flake.nix, in the tree whatever directory is named" $
        assertEqual
          "places"
          [ Just ("/w/flake.lock", "flake.lock", LockIsThere, Nothing),
            Just ("/w/sub/flake.lock", "sub/flake.lock", LockIsMissing, Nothing),
            Just ("/w/x/flake.lock", "x/flake.lock", LockIsMissing, Nothing)
          ]
          (map (fmap shown . placeOf) ["path:/w", "path:/w?dir=sub", "path:/w?dir=../../x"]),
      runTest "a flake in a Git work tree has it in the files that are checked out, whatever is named" $
        assertEqual
          "places"
          (replicate 2 (Just ("/r/sub/flake.lock", "sub/flake.lock", LockIsMissing, Just "/r")))
          (map (fmap shown . placeOf) ["git+file:///r?dir=sub", "git+file:///r?dir=sub&ref=other&rev=" <> T.replicate 40 "1"]),
      runTest "no other flake has a place for one" $
        assertEqual
          "places"
          []
          (mapMaybe (fmap shown . placeOf) ["git+file:///bare", "path:/store/x", "path:/store/x?dir=sub", "git+file:///store/r", "git+https://example.org/r", "github:o/r", "https://example.org/r.tar.gz", "leaf", "path:./w"])
    ]

-- | What carrying out a plan did, in order.
data Deed
  = Said !Text
  | -- | Git was asked about the work tree at a path.
    Entered !Text
  | -- | The lock file at a path was replaced, by the bytes of the one that
    -- was planned or not.
    Replaced !Text !Bool
  | Wrote !Text !Bool
  | RanGit ![Text] !InputStream
  | -- | A file held the message of a commit from here on.
    Held !ByteString
  | -- | And it was removed.
    Dropped
  deriving (Eq, Show)

-- | A writer that only records, given what each Git command exits with that
-- does not succeed.
recorder :: [(Text, (Int, ByteString))] -> LockWriter (Writer [Deed])
recorder answers =
  LockWriter
    { lwWarn = \message -> tell [Said message],
      lwReplace = \place bytes -> Right () <$ tell [Replaced (hostPathText (lpPath place)) (Right bytes == renderLockFile one)],
      lwFile = \file bytes -> Right () <$ tell [Wrote (hostPathText file) (Right bytes == renderLockFile one)],
      lwGit = \directory -> Right (\arguments input -> Right (answered arguments) <$ tell [RanGit arguments input]) <$ tell [Entered (hostPathText directory)],
      lwMessage = \bytes use -> tell [Held bytes] >> use "/tmp/message" <* tell [Dropped]
    }
  where
    answered arguments =
      (\(status, out) -> ProgramResult status out "") . fromMaybe (0, "") $
        lookup (T.unwords (take 2 arguments)) answers <|> lookup (T.concat (take 1 arguments)) answers

testLockWriting :: IO [Bool]
testLockWriting = do
  putStrLn "flake/lock-writing"
  tree <- OsPath.encodeUtf "/r"
  path <- OsPath.encodeUtf "/r/flake.lock"
  let carried answers lock plan = runWriter (carryOut (recorder answers) lock plan)
      planned = WriteLock (LockPlace path (GitWorkTree tree) "flake.lock" LockIsMissing) "creating"
      notIgnored = ("check-ignore", (1, ""))
      tracked = ("ls-files", (0, "100644 0000000 0\tflake.lock\n"))
      listed = RanGit ["ls-files", "--stage", "--", ":(literal)flake.lock"] nothing
      asked = RanGit ["check-ignore", "--no-index", "--quiet", "--", "./flake.lock"] nothing
      written = [Said "creating", Replaced "/r/flake.lock" True]
      added = RanGit ["add", "--intent-to-add", "--", ":(literal)flake.lock"] nothing
      -- Git keeps the terminal, for a program that signs.
      committed = [Held "why \xE9", RanGit ["commit", "--file=/tmp/message", "--", ":(literal)flake.lock"] InheritedInput, Dropped]
      nothing = WrittenInput ""
      tried = RanGit ["add", "--dry-run", "--intent-to-add", "--ignore-missing", "--", ":(literal)flake.lock"] nothing
      untrackedFirst = [Entered "/r", listed, asked, tried]
      failed status = Left ("program \"git\" failed with exit code " <> status)
  sequence
    [ runTest "a lock file in a work tree is told of, written, and made known to Git" $
        assertEqual "done" (Right (), untrackedFirst ++ written ++ [added]) (carried [notIgnored] one (planned Nothing)),
      runTest "one to be committed is committed alone, with its message" $
        assertEqual "done" (Right (), untrackedFirst ++ written ++ [added] ++ committed) (carried [notIgnored] one (planned (Just "why \xE9"))),
      runTest "one that Git tracks is known to it" $
        assertEqual
          "done"
          [(Right (), [Entered "/r", listed] ++ written), (Right (), [Entered "/r", listed] ++ written ++ committed)]
          [carried [tracked] one (planned message) | message <- [Nothing, Just "why \xE9"]],
      runTest "one that Git ignores is only written" $
        assertEqual "done" (Right (), take 3 untrackedFirst ++ written) (carried [] one (planned (Just "why"))),
      runTest "what Git fails at ends it, before anything is written where it can be known then" $
        assertEqual
          "done"
          [ (failed "128", take 2 untrackedFirst),
            (failed "128", take 3 untrackedFirst),
            (failed "128", untrackedFirst),
            (failed "128", untrackedFirst ++ written ++ [added]),
            (failed "1", untrackedFirst ++ written ++ [added] ++ committed)
          ]
          [carried (failing_ : [notIgnored]) one (planned (Just "why \xE9")) | failing_ <- [("ls-files", (128, "")), ("check-ignore", (128, "")), ("add --dry-run", (128, "")), ("add --intent-to-add", (128, "")), ("commit", (1, ""))]],
      runTest "nothing is written where Git cannot work in the tree, and nothing is made known that is not in its place" $
        assertEqual
          "done"
          [(Left "no work tree", []), (Left "not replaced", untrackedFirst ++ take 1 written)]
          [ runWriter (carryOut writer one (planned (Just "why")))
          | writer <- [(recorder [notIgnored]) {lwGit = const (pure (Left "no work tree"))}, (recorder [notIgnored]) {lwReplace = \_ _ -> pure (Left "not replaced")}]
          ],
      runTest "in a plain directory Git has no part, though a commit was asked for" $
        assertEqual
          "done"
          (Right (), [Said "updating", Replaced "/r/flake.lock" True])
          (carried [] one (WriteLock (LockPlace path PlainTree "flake.lock" LockIsThere) "updating" (Just "why"))),
      runTest "a plan that writes elsewhere, or nothing, does no more" $
        assertEqual
          "done"
          [(Right (), [Wrote "/r/flake.lock" True]), (Right (), []), (Right (), [Said "changed"]), (Right (), [Said "unlocked"]), (Right (), [])]
          (map (carried [] one) [WriteOutput path, LeaveLock, UseChanged "changed", UseUnlocked (Just "unlocked"), UseUnlocked Nothing]),
      runTest "a lock file that cannot be written as JSON is refused before anything is said" $
        assertEqual
          "done"
          (Left "[json.exception.type_error.316] invalid UTF-8 byte at index 0: 0xFF", [])
          (carried [] (lockOf leafNode {nodeOriginal = notText (nodeOriginal leafNode)}) (planned Nothing))
    ]
  where
    notText ref = ref {flakeInput = (flakeInput ref) {inputAttrs = Map.insert "owner" (AttrString "\255") (inputAttrs (flakeInput ref))}}

-- | Run an action with this process's standard input, which a program it
-- starts may be handed, read from the file given, and put back after.
withStandardInputFrom :: FilePath -> IO a -> IO a
withStandardInputFrom file action = do
  saved <- hDuplicate stdin
  withFile file ReadMode $ \given ->
    (hDuplicateTo given stdin *> action) `finally` (hDuplicateTo saved stdin *> hClose saved)

-- | A lock file written into real repositories, with the Git there is.
testLockWritingIO :: IO [Bool]
testLockWritingIO = do
  putStrLn "flake/lock-writing-io"
  canLink <- symlinksAvailable
  let ifLinked name test = runTestM name (if canLink then test else Pass <$ putStrLn "  SKIP  this account cannot create symlinks")
  sequence
    [ runTestM "a directory is in the store that lies below it, and not one that is beside it or is only called like it" . within $ \root -> do
        for_ ["store/x/sub", "store-x", "beside"] $ \name -> Dir.createDirectoryIfMissing True (root </> name)
        stored <- traverse (inStoreOf (root </> "store") . (root </>)) ["store/x/sub", "store/x", "store", "store-x", "beside", "nowhere"]
        -- Where the file system reads a name in any case, so is one in the store.
        let capitals = map toUpper (root </> "store" </> "x")
        anyCase <- Dir.doesDirectoryExist capitals
        inCapitals <- inStoreOf (root </> "store") capitals
        byDefault <- inStoreOf (root </> "store") "/nix/store/x"
        pure (assertEqual "stored" ([True, True, True, False, False, False], anyCase, True) (stored, inCapitals, byDefault)),
      ifLinked "a directory is in the store too that a link leads there, or whose store is named by a link" . within $ \root -> do
        Dir.createDirectoryIfMissing True (root </> "store" </> "x")
        Dir.createDirectoryLink (root </> "store" </> "x") (root </> "to-x")
        Dir.createDirectoryLink (root </> "store") (root </> "to-store")
        stored <- sequence [inStoreOf (root </> "store") (root </> "to-x"), inStoreOf (root </> "to-store") (root </> "store" </> "x")]
        pure (assertEqual "stored" [True, True] stored),
      runTestM "whatever the flake's directory is called, its lock file alone is made known and committed" . within $ \root -> do
        tree <- repository (root </> "tree") (["ab/flake.lock", "app/i/flake.lock", "foo/flake.lock", "other"] ++ [name <> "/flake.nix" | name <- directoryNames])
        for_ ["ab/flake.lock", "ac/flake.lock", "app/i/flake.lock", "foo/flake.lock", "other", "staged"] $ \file -> put tree file "the user's"
        _ <- git tree ["add", "--", "staged", "other"]
        put tree "other" "changed again"
        outcomes <- for directoryNames $ \name -> do
          place <- placeIn tree name
          before <- stateOf tree
          known <- write place LeavesUncommitted
          (entries, _) <- stateOf tree
          committed <- write place (CommitsLock "")
          files <- git tree ["show", "--format=", "--name-only", "-z", "HEAD"]
          after <- stateOf tree
          let file = name <> "/flake.lock"
          pure $
            assertEqual ("outcome in " <> name) (Right (), Right ()) (known, committed)
              `andThen` assertEqual ("known in " <> name) (Set.insert (" A " <> file) (fst before)) entries
              `andThen` assertEqual ("committed in " <> name) [file] (fields files)
              `andThen` assertEqual ("entries in " <> name) (fst before) (fst after)
              `andThen` assertEqual ("index in " <> name) (snd before) (Map.delete file (snd after))
        pure (foldr andThen Pass outcomes),
      runTestM "a commit has the summary and what changed, and a lock file that was staged is committed as it is written" . within $ \root -> do
        tree <- repository (root </> "tree") ["sub/flake.nix"]
        put tree "sub/flake.lock" "the user's"
        _ <- git tree ["add", "--", "sub/flake.lock"]
        place <- placeIn tree "sub"
        staged <- stateOf tree
        known <- write place LeavesUncommitted
        kept <- stateOf tree
        committed <- write place (CommitsLock "")
        message <- git tree ["log", "-1", "--format=%B"]
        held <- git tree ["show", "HEAD:sub/flake.lock"]
        pure $
          assertEqual "outcome" (Right (), Right ()) (known, committed)
            `andThen` assertEqual "staged" (snd staged, Set.singleton "AM sub/flake.lock") (snd kept, fst kept)
            `andThen` assertEqual "message" (True, True) ("sub/flake.lock: Update\n\nFlake lock file updates:\n\n" `BS.isPrefixOf` message, "Added input 'leaf':" `BS.isInfixOf` message)
            `andThen` assertEqual "bytes" (renderLockFile one) (Right held),
      runTestM "a lock file that Git ignores is written and left at that" . within $ \root -> do
        tree <- repository (root </> "tree") ["sub/flake.nix"]
        put tree ".git/info/exclude" "flake.lock\n"
        place <- placeIn tree "sub"
        before <- git tree ["rev-parse", "HEAD"]
        outcome <- write place (CommitsLock "")
        after <- git tree ["rev-parse", "HEAD"]
        entries <- stateOf tree
        there <- isWritten place
        pure (assertEqual "left" (Right (), before, (Set.empty, True)) (outcome, after, (fst entries, there))),
      runTestM "a linked work tree and a submodule have their own commits" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        module_ <- repository (root </> "module") ["flake.nix"]
        _ <- git tree ["worktree", "add", "--quiet", "-b", "side", root </> "linked"]
        _ <- git tree ["-c", "protocol.file.allow=always", "submodule", "--quiet", "add", "--", module_, "inner"]
        _ <- git tree ["commit", "--quiet", "-m", "inner"]
        identified (tree </> "inner")
        before <- git tree ["rev-parse", "HEAD"]
        outcomes <- for [root </> "linked", tree </> "inner"] $ \worktree -> do
          outcome <- placeIn worktree "" >>= \place -> write place (CommitsLock "in its own")
          subject <- git worktree ["log", "-1", "--format=%s"]
          entries <- stateOf worktree
          pure (outcome, subject, fst entries)
        after <- git tree ["rev-parse", "HEAD"]
        pure (assertEqual "own" (replicate 2 (Right (), "in its own\n", Set.empty)) outcomes `andThen` assertEqual "outer" before after),
      runTestM "Git's variables for another repository do not reach this one, and the index of its own hook is the one that is used" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        other <- repository (root </> "other") ["flake.nix"]
        put other "flake.lock" "the other's"
        untouched <- stateOf other
        place <- placeIn tree ""
        redirected <-
          withEnvVar "GIT_WORK_TREE" other . withEnvVar "GIT_INDEX_FILE" (other </> ".git" </> "index") . withEnvVar "GIT_LITERAL_PATHSPECS" "1" . withEnvVar "GIT_REFERENCE_BACKEND" ("files://" <> other </> ".git") $
            write place (CommitsLock "own")
        files <- git tree ["show", "--format=", "HEAD:flake.lock"]
        after <- stateOf other
        -- As Git runs a hook of a commit of some files.
        let index = tree </> ".git" </> "next-index-1.lock"
        Dir.copyFile (tree </> ".git" </> "index") index
        put tree "sub/flake.nix" ""
        sub <- placeIn tree "sub"
        hooked <- withEnvVar "GIT_INDEX_FILE" index (write sub LeavesUncommitted)
        (_, main_) <- stateOf tree
        own <- withEnvVar "GIT_INDEX_FILE" index (indexUnder [] tree)
        pure $
          assertEqual "outcome" (Right (), Right ()) (redirected, hooked)
            `andThen` assertEqual "committed" (renderLockFile one) (Right files)
            `andThen` assertEqual "other" untouched after
            `andThen` assertEqual "hook's index" (False, True) (Map.member "sub/flake.lock" main_, Map.member "sub/flake.lock" own),
      runTestM "nothing is written where Git cannot work, and a commit that fails leaves the lock file written" . within $ \root -> do
        bare <- repository (root </> "bare") ["flake.nix"]
        _ <- git bare ["config", "core.bare", "true"]
        tree <- repository (root </> "tree") ["flake.nix"]
        put tree ".git/hooks/pre-commit" "#!/bin/sh\nexit 1\n"
        executable (tree </> ".git" </> "hooks" </> "pre-commit")
        ofBare <- placeIn bare ""
        ofTree <- placeIn tree ""
        noTree <- write ofBare LeavesUncommitted
        noGit <- withEnvVar "PATH" (root </> "nowhere") (write ofTree LeavesUncommitted)
        before <- traverse isWritten [ofBare, ofTree]
        refused <- write ofTree (CommitsLock "")
        after <- isWritten ofTree
        pure $
          assertEqual "no work tree" (Left True) (isLike "the Git repository '" "' has no work tree" noTree)
            `andThen` assertEqual "no Git" (Left True) (isLike "executing \"git\": " "" noGit)
            `andThen` assertEqual "written" ([False, False], True) (before, after)
            `andThen` assertEqual "refused" (Left "program \"git\" failed with exit code 1") refused,
      runTestM "a lock file that a merge leaves in conflict stays in conflict, and Git refuses to commit it before the merge is" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix", "flake.lock"]
        _ <- git tree ["checkout", "--quiet", "-b", "side"]
        put tree "flake.lock" "the side's"
        _ <- git tree ["commit", "--quiet", "--all", "-m", "side"]
        _ <- git tree ["checkout", "--quiet", "-"]
        put tree "flake.lock" "this one's"
        _ <- git tree ["commit", "--quiet", "--all", "-m", "this"]
        merged <- try (git tree ["merge", "--quiet", "side"]) :: IO (Either IOException ByteString)
        stages <- git tree ["ls-files", "--stage", "-z"]
        place <- placeIn tree ""
        known <- write place LeavesUncommitted
        refused <- write place (CommitsLock "")
        after <- git tree ["ls-files", "--stage", "-z"]
        pure $
          assertEqual "merged" (True, 4) (isLeft merged, length (fields stages))
            `andThen` assertEqual "outcome" (Right (), Left "program \"git\" failed with exit code 128") (known, refused)
            `andThen` assertEqual "stages" stages after,
      runTestM "a lock file is the first commit there is, or one of no branch" . within $ \root -> do
        let unborn = root </> "unborn"
        _ <- makeGitFixture unborn []
        identified unborn
        put unborn "flake.nix" ""
        _ <- git unborn ["add", "--", "flake.nix"]
        detached <- repository (root </> "detached") ["flake.nix"]
        _ <- git detached ["checkout", "--quiet", "--detach"]
        outcomes <- for [unborn, detached] $ \tree -> do
          outcome <- placeIn tree "" >>= \place -> write place (CommitsLock "")
          files <- git tree ["show", "--format=", "--name-only", "-z", "HEAD"]
          (entries, _) <- stateOf tree
          pure (outcome, fields files, entries)
        pure (assertEqual "committed" [(Right (), ["flake.lock"], Set.singleton "A  flake.nix"), (Right (), ["flake.lock"], Set.empty)] outcomes),
      runTestM "a hook of the repository reads patterns as it does without nova-nix" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        put tree ".git/hooks/pre-commit" "#!/bin/sh\ngit diff --cached --name-only -- '*.lock' >seen\n"
        executable (tree </> ".git" </> "hooks" </> "pre-commit")
        outcome <- placeIn tree "" >>= \place -> write place (CommitsLock "")
        seen <- BS.readFile (tree </> "seen")
        pure (assertEqual "seen" (Right (), "flake.lock\n") (outcome, seen)),
      runTestM "a flake in a submodule, or beside an empty .git, is not written to through the repository around it" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        module_ <- repository (root </> "module") ["flake.nix"]
        _ <- git tree ["-c", "protocol.file.allow=always", "submodule", "--quiet", "add", "--", module_, "inner"]
        Dir.createDirectoryIfMissing True (tree </> "empty" </> ".git")
        before <- git tree ["ls-files", "--stage", "-z"]
        inModule <- placeIn tree "inner"
        inEmpty <- placeIn (tree </> "empty") ""
        refused <- traverse (`write` LeavesUncommitted) [inModule, inEmpty]
        there <- traverse isWritten [inModule, inEmpty]
        after <- git tree ["ls-files", "--stage", "-z"]
        pure (assertEqual "refused" (replicate 2 (Left "program \"git\" failed with exit code 128"), [False, False], before) (refused, there, after)),
      runTestM "a Git that a signal ends is said to be" . within $ \root ->
        if SI.os == "mingw32"
          then Pass <$ putStrLn "  SKIP  Windows has no signals"
          else do
            tree <- repository (root </> "tree") ["flake.nix"]
            put root "bin/git" "#!/bin/sh\nkill -9 $$\n"
            executable (root </> "bin" </> "git")
            place <- placeIn tree ""
            outcome <- withEnvVar "PATH" (root </> "bin" <> ":/usr/bin:/bin") (write place LeavesUncommitted)
            there <- isWritten place
            pure (assertEqual "ended" (Left True, False) (isLike "program \"git\" failed due to signal 9 (" ")" outcome, there)),
      runTestM "a lock file that is there and not tracked is replaced and made known, whatever filter its repository has for it" . within $ \root -> do
        plain <- repository (root </> "plain") ["flake.nix"]
        filtered <- repository (root </> "filtered") ["flake.nix"]
        put filtered ".gitattributes" "flake.lock filter=gone\n"
        for_ [("filter.gone.clean", "nova-nix-no-such-program"), ("filter.gone.required", "true")] $ \(name, value) -> git filtered ["config", name, value]
        outcomes <- for [plain, filtered] $ \tree -> do
          put tree "flake.lock" "the user's"
          place <- placeIn tree ""
          outcome <- write place LeavesUncommitted
          held <- BS.readFile (tree </> "flake.lock")
          index <- indexUnder repositoryVariables tree
          pure (outcome, renderLockFile one == Right held, Map.member "flake.lock" index)
        pure (assertEqual "outcomes" (replicate 2 (Right (), True, True)) outcomes),
      runTestM "a program that signs the commit can ask at this process's standard input" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        put root "signer" "#!/bin/sh\nfor buffer; do :; done\nread -r answer\necho \"$answer\" >\"$(dirname \"$0\")/answered\"\necho signature >\"$buffer.sig\"\n"
        executable (root </> "signer")
        put root "key" ""
        put root "input" "the passphrase\n"
        for_ [("gpg.format", "ssh"), ("gpg.ssh.program", root </> "signer"), ("user.signingKey", root </> "key"), ("commit.gpgsign", "true")] $ \(name, value) -> git tree ["config", name, value]
        place <- placeIn tree ""
        outcome <- withStandardInputFrom (root </> "input") (write place (CommitsLock "signed"))
        answered <- BS.readFile (root </> "answered")
        commit <- git tree ["cat-file", "commit", "HEAD"]
        pure (assertEqual "signed" (Right (), "the passphrase\n", True) (outcome, answered, "gpgsig signature" `BS.isInfixOf` commit && "signed\n" `BS.isInfixOf` commit)),
      runTestM "the file system monitor that a repository names is not run" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        _ <- git tree ["config", "core.fsmonitor", "touch ran; false"]
        outcome <- placeIn tree "" >>= \place -> write place (CommitsLock "")
        ran <- Dir.doesPathExist (tree </> "ran")
        pure (assertEqual "ran" (Right (), False) (outcome, ran)),
      runTestM "a commit starts no maintenance under the suite's Git configuration" . within $ \root -> do
        tree <- repository (root </> "tree") ["flake.nix"]
        let trace = root </> "trace"
        outcome <- withEnvVar "GIT_TRACE" trace (placeIn tree "" >>= \place -> write place (CommitsLock ""))
        started <- BS.readFile trace
        pure (assertEqual "started" (Right (), True, False) (outcome, "commit" `BS.isInfixOf` started, "git maintenance run" `BS.isInfixOf` started)),
      runTestM "a new lock file is as any new file is, one that is there stays as it was, and nothing is left beside either" . within $ \root -> do
        tree <- repository (root </> "tree") ["sub/flake.nix"]
        place <- placeIn tree "sub"
        let file = tree </> "sub" </> "flake.lock"
            modeOf path = fmap nsPermissions <$> nodeStatus path
        made <- write place LeavesUncommitted
        modes <- traverse modeOf [tree </> "sub" </> "flake.nix", file]
        -- No file mask gives a new file this one.
        executable file
        before <- modeOf file
        changed <- write place LeavesUncommitted
        after <- modeOf file
        names <- Dir.listDirectory (tree </> "sub")
        pure $
          assertEqual "written" (Right (), Right ()) (made, changed)
            `andThen` assertEqual "new" (take 1 modes) (drop 1 modes)
            `andThen` assertEqual "kept" before after
            `andThen` assertEqual "beside" (Set.fromList ["flake.lock", "flake.nix"]) (Set.fromList names),
      ifLinked "a lock file that is a link is refused, or that is reached by one of the tree, and what it leads to stays" . within $ \root -> do
        tree <- repository (root </> "tree") ["elsewhere", "sub/flake.nix"]
        Dir.createFileLink (".." </> "elsewhere") (tree </> "sub" </> "flake.lock")
        Dir.createDirectoryLink "sub" (tree </> "door")
        ofFile <- placeIn tree "sub" >>= \place -> write place LeavesUncommitted
        door <- placeIn tree "door"
        throughDoor <- write door LeavesUncommitted
        inPlain <- write door {lpTree = PlainTree} LeavesUncommitted
        kept <- BS.readFile (tree </> "elsewhere")
        pure $
          assertEqual "file" (Left True) (isLike "path '" "/sub/flake.lock' is a symlink" ofFile)
            `andThen` assertEqual "directory" (Left "program \"git\" failed with exit code 128") throughDoor
            `andThen` assertEqual "in no repository" (Left True) (isLike "path '" "/door' (or its ancestor) is a symlink" inPlain)
            `andThen` assertEqual "kept" "elsewhere" kept,
      ifLinked "a file the user names is written through a link, and one in no folder is refused" . within $ \root -> do
        BS.writeFile (root </> "there") ""
        Dir.createFileLink "there" (root </> "link")
        through <- writeTo (root </> "link")
        still <- Dir.pathIsSymbolicLink (root </> "link")
        bytes <- BS.readFile (root </> "there")
        missing <- writeTo (root </> "nowhere" </> "file")
        pure $
          assertEqual "through" (Right (), True, renderLockFile one) (through, still, Right bytes)
            `andThen` assertEqual "missing" (Left True) (isLike "opening file \"" "" missing)
    ]
  where
    -- Every name a directory can have here that Git reads something in.
    directoryNames =
      ["-t", "-x", "--file=x", "with space", "it's", "app/[id]", "caf\233"] ++ (if SI.os == "mingw32" then [] else ["a*", "a?", ":!foo", ":x", ":(top)", "quo\"te", "back\\slash"])
    within use = do
      root <- (</> "nova-nix-test-lock-writing") <$> (Dir.getTemporaryDirectory >>= Dir.canonicalizePath)
      bracket_ (forceRemoveIfExists root *> Dir.createDirectory root) (forceRemoveIfExists root) $ do
        -- The user's Git patterns and the system's configuration have no part
        -- in these tests, as the user's configuration has none in the suite.
        withEnvVar "XDG_CONFIG_HOME" (root </> "xdg") . withEnvVar "GIT_CONFIG_NOSYSTEM" "1" $ use root
    -- A repository with these files committed, each holding its own path.
    repository dir files = do
      _ <- makeGitFixture dir []
      identified dir
      for_ files $ \file -> put dir file (TE.encodeUtf8 file)
      dir <$ git dir ["add", "-A"] <* git dir ["commit", "--quiet", "-m", "files"]
    identified dir =
      for_ [("user.name", "nova-nix-test"), ("user.email", "test@nova-nix.invalid"), ("commit.gpgsign", "false"), ("core.autocrlf", "false")] $ \(name, value) ->
        git dir ["config", name, value]
    executable file = Dir.getPermissions file >>= Dir.setPermissions file . Dir.setOwnerExecutable True
    -- A path is spelled as this system's files are, whatever the locale.
    spelled path = maybe (fail "a path of the test has no host form") OsPath.decodeFS (hostPathFromBytes (TE.encodeUtf8 path))
    put dir file bytes = do
      path <- (dir </>) <$> spelled file
      Dir.createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path bytes
    git :: FilePath -> [String] -> IO ByteString
    git = gitUnder repositoryVariables
    gitUnder without dir arguments = do
      result <- foldHostProgram (ProgramRun "git" (map T.pack (["-C", dir] ++ arguments)) without [] (WrittenInput "") InheritedErrors) BS.empty (<>)
      if resultStatus result == 0 then pure (resultOutput result) else fail ("git " <> unwords arguments <> " exited " <> show (resultStatus result))
    fields = filter (not . T.null) . T.splitOn "\0" . TE.decodeUtf8Lenient
    -- What Git says differs, and what its index holds, by path.
    stateOf dir = (,) . Set.fromList . fields <$> git dir ["status", "--porcelain", "--untracked-files=all", "-z"] <*> indexUnder repositoryVariables dir
    indexUnder without dir = Map.fromList . map (swapped . T.breakOn "\t") . fields <$> gitUnder without dir ["ls-files", "--stage", "-z"]
    swapped (entry, path) = (T.drop 1 path, entry)
    placeIn tree name = do
      directory <- spelled name
      let inTree = if T.null name then "flake.lock" else name <> "/flake.lock"
      path <- OsPath.encodeFS (if T.null name then tree </> "flake.lock" else tree </> directory </> "flake.lock")
      (\at -> LockPlace path (GitWorkTree at) inTree LockIsThere) <$> OsPath.encodeFS tree
    isWritten place = OsPath.decodeFS (lpPath place) >>= Dir.doesFileExist
    inStoreOf storeDir directory = OsPath.encodeFS directory >>= inStoreDirectory (StoreDir storeDir)
    write place commit = carriedOut (planLock flakesOn writing {luCommit = commit} (LockedFlake "f" (Just place)) emptyLockFile one)
    writeTo file = do
      path <- OsPath.encodeFS file
      carriedOut (planLock flakesOn writing {luOutput = Just path} (LockedFlake "f" Nothing) emptyLockFile one)
    carriedOut = either (pure . Left) (carryOut (hostLockWriter (const (pure ()))) one) . fst . runChecked
    -- A refusal, by how it begins and ends.
    isLike start end = first (\why -> start `T.isPrefixOf` why && end `T.isSuffixOf` T.replace "\\" "/" why)

-- ---------------------------------------------------------------------------
-- What the command line and the settings say
-- ---------------------------------------------------------------------------

testLockFlags :: IO [Bool]
testLockFlags = do
  putStrLn "flake/lock-flags"
  sequence
    [ runTest "each flag is read with its values, and what follows it is left" $
        assertEqual
          "flags"
          [Just (Right (flag, ["rest"])) | (flag, _) <- spelled]
          [lockFlag UsesFlake (given ++ ["rest"]) | (_, given) <- spelled]
          `andThen` assertEqual
            "short of a value"
            [Just (Left "--override-input requires an input path and a flake reference"), Just (Left "--reference-lock-file requires a value"), Just (Left "--output-lock-file requires a value")]
            (map (lockFlag UsesFlake) [["--override-input", "a"], ["--reference-lock-file"], ["--output-lock-file"]])
          `andThen` assertEqual "no flag of these" Nothing (lockFlag UsesFlake ["--impure"]),
      runTest "a command that writes the lock file takes no flag that keeps it from that" $
        assertEqual
          "refused"
          [(LocksInputs, NoWriteLockFile), (UpdatesInputs, NoUpdateLockFile), (UpdatesInputs, NoWriteLockFile)]
          [(locker, flag) | locker <- [minBound .. maxBound], (flag, given) <- spelled, isNothing (lockFlag locker given)],
      runTest "a command writes the lock file, and refuses one that is not locked where that is all it is for" $
        assertEqual
          "uses"
          [LockUse WritesLock Nothing AllowsChanges unlocked RefuseDirtyLocks LeavesUncommitted | unlocked <- [RefusesUnlocked, WarnsOfUnlocked, WarnsOfUnlocked]]
          [lockUse defaultNixConfig locker [] Nothing | locker <- [LocksInputs, UpdatesInputs, UsesFlake]],
      runTest "an override is written by the commands that lock, and by no other" $
        assertEqual
          "writing"
          [WritesLock, WritesLock, KeepsInMemory]
          [luWriting (lockUse defaultNixConfig locker [OverrideInput "a" "b"] Nothing) | locker <- [LocksInputs, UpdatesInputs, UsesFlake]]
          `andThen` assertEqual "said so" KeepsInMemory (luWriting (lockUse defaultNixConfig UsesFlake [NoWriteLockFile] Nothing)),
      runTest "the other flags and the settings each say one thing" $
        let plain = lockUse defaultNixConfig UsesFlake [] Nothing
            under config = lockUse config UsesFlake [] Nothing
            quiet = defaultNixConfig {ncWarnDirty = False}
         in assertEqual "output" plain {luOutput = Just output} (lockUse defaultNixConfig UsesFlake [OutputLockFile "out"] (Just output))
              `andThen` assertEqual "no changes" plain {luChanges = RefusesChanges} (lockUse defaultNixConfig UsesFlake [NoUpdateLockFile] Nothing)
              `andThen` assertEqual "commit" plain {luCommit = CommitsLock "why"} (lockUse defaultNixConfig {ncCommitLockFileSummary = "why"} UsesFlake [CommitLockFile] Nothing)
              `andThen` assertEqual "a summary alone" plain (under defaultNixConfig {ncCommitLockFileSummary = "why"})
              `andThen` assertEqual "allow-dirty-locks" plain {luDirtyLocks = AllowDirtyLocks} (under defaultNixConfig {ncAllowDirtyLocks = True})
              `andThen` assertEqual
                "the flags of that name set it, the last one over the others, and are read nowhere else"
                ([False, True, True, False], plain)
                ( [ ncAllowDirtyLocks (withLockSettings flags defaultNixConfig {ncAllowDirtyLocks = configured})
                  | (configured, flags) <- [(False, []), (True, [CommitLockFile]), (False, map SetDirtyLocks [RefuseDirtyLocks, AllowDirtyLocks]), (True, [SetDirtyLocks RefuseDirtyLocks])]
                  ],
                  lockUse defaultNixConfig UsesFlake [SetDirtyLocks AllowDirtyLocks] Nothing
                )
              `andThen` assertEqual "warn-dirty" plain {luUnlocked = SilentOfUnlocked} (under quiet)
              `andThen` assertEqual "warn-dirty of flake lock" RefusesUnlocked (luUnlocked (lockUse quiet LocksInputs [] Nothing)),
      runTest "an override names an input" $
        assertEqual
          "inputs"
          [ Right ("a" :| ["b"]),
            Left "--override-input was passed a zero-length input path, which would refer to the flake itself, not an input",
            Left "invalid flake input attribute path element '.'"
          ]
          (map overriddenInput ["a//b", "/", "./a"]),
      runTest "an update names inputs, or means every one" $
        assertEqual
          "inputs"
          [ ([], Right EveryInput),
            ([], Right (TheseInputs (Set.fromList ["a" :| [], "a" :| ["b"]]))),
            (["Input 'a/b' was specified multiple times. You may have done this by accident."], Right (TheseInputs (Set.singleton ("a" :| ["b"])))),
            (["Invalid flake input './a'. To update a specific flake, use 'nova-nix flake update --flake ./a' instead."], Left "invalid flake input attribute path element '.'"),
            ( ["Input 'a' was specified multiple times. You may have done this by accident.", "Invalid flake input ''. To update a specific flake, use 'nova-nix flake update --flake ' instead."],
              Left "input path to be updated cannot be zero-length; it would refer to the flake itself, not an input"
            )
          ]
          (map updatedInputs [[], ["a", "a/b"], ["a/b", "a//b"], ["./a", "b"], ["a", "a", ""]]),
      runTest "the settings of a lock file need the flakes feature, and an alias is named as its setting" $
        let set = [ConfigAssignment "allow-dirty-locks" "true", ConfigAssignment "commit-lockfile-summary" "why"]
            ignored name = "Ignoring setting '" <> name <> "' because experimental feature 'flakes' is not enabled"
         in assertEqual "off" ([ignored "allow-dirty-locks", ignored "commit-lock-file-summary"], Right defaultNixConfig) (resolveConfigWarnings set)
              `andThen` assertEqual
                "on"
                ([], Right (True, "why"))
                (fmap (\config -> (ncAllowDirtyLocks config, ncCommitLockFileSummary config)) <$> resolveConfigWarnings (ConfigAssignment "experimental-features" "flakes" : set))
    ]
  where
    output = asciiPath "out"
    spelled =
      [ (OverrideInput "a/b" "github:o/r", ["--override-input", "a/b", "github:o/r"]),
        (ReferenceLockFile "f", ["--reference-lock-file", "f"]),
        (OutputLockFile "f", ["--output-lock-file", "f"]),
        (NoUpdateLockFile, ["--no-update-lock-file"]),
        (NoWriteLockFile, ["--no-write-lock-file"]),
        (CommitLockFile, ["--commit-lock-file"]),
        (SetDirtyLocks AllowDirtyLocks, ["--allow-dirty-locks"]),
        (SetDirtyLocks RefuseDirtyLocks, ["--no-allow-dirty-locks"])
      ]
