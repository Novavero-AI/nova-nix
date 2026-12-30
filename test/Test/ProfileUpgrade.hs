-- | Tests of what there is to upgrade in a profile, over flakes that are made
-- up: which packages can be upgraded and are looked at, what is said of the
-- others, and the manifest and the report that come of it.
module Test.ProfileUpgrade
  ( testProfileUpgrades,
  )
where

import Control.Monad.Except (ExceptT, mapExceptT, runExceptT, throwError)
import Control.Monad.Trans (lift)
import Control.Monad.Writer.Strict (Writer, mapWriter, runWriter, tell)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Builder.Buildenv (Activity (..))
import Nix.Daemon.Protocol (OutputName (..), OutputsSpec, namedOutputs)
import Nix.Eval.Policy (ForgeArchives (..), PathRules (..))
import Nix.ExperimentalFeature (parseFeatures)
import Nix.Fetch.Input (InputContext (..), TreeRequirement (..))
import Nix.Fetch.Url (Checked, bytesToTextLossy)
import Nix.Flake.Ref (FlakeRef, flakeRefToString, parseFlakeRef)
import Nix.Json (Json (..))
import Nix.Profile.Manifest (Element (..), FlakeSource (..), Manifest (..))
import Nix.Profile.Upgrade (FlakePackages (..), Latest (..), Upgrade (..), changedPackages, flakePackages, upgradeLine, upgradeManifest, upgradeReport, upgradedElement)
import Nix.Store.Path (StorePath (..))
import Test.Harness (andThen, assertEqual, profileFixture, quickly, runTest)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Flakes that are made up
-- ---------------------------------------------------------------------------

-- | What a run said and what it looked at, in order, with why it stopped if
-- it did.
type Run = ExceptT Text (Writer [Text])

ran :: Run a -> (Either Text a, [Text])
ran = runWriter . runExceptT

say :: Text -> Run ()
say = lift . tell . (: [])

-- | A step of the module's, each warning of which is said as one.
step :: Checked a -> Run a
step = mapExceptT (mapWriter (fmap (map ("warning " <>))))

-- | What each flake has now, by the reference it is asked for by: the
-- reference it is fetched as, and the outputs of each of its packages by their
-- names.
type Flakes = Map Text (Text, [(Text, StorePath)])

context :: ForgeArchives -> InputContext
context = InputContext (parseFeatures "flakes") PosixPaths

shownIn :: InputContext -> FlakeRef -> Run Text
shownIn ctx = step . fmap bytesToTextLossy . flakeRefToString ctx

-- | Look for the upgrades of a manifest's elements among these flakes.  Each
-- flake that is asked for is told of, and each package that is evaluated.
upgradesAmong :: InputContext -> Flakes -> [(Text, Element)] -> (Either Text (Map Text Upgrade), [Text])
upgradesAmong ctx flakes elements = ran (step (flakePackages ctx (Map.fromList elements)) >>= fmap Map.unions . traverse lookedAt)
  where
    lookedAt (FlakePackages given packages) = do
      asked <- shownIn ctx given
      say ("asked " <> asked)
      (found, outputs) <- maybe (throwError ("no flake " <> asked)) pure (Map.lookup asked flakes)
      fetched <- step (parseFlakeRef ctx RequireTree (TE.encodeUtf8 found))
      changed <- step (changedPackages ctx fetched packages)
      url <- shownIn ctx fetched
      let latest = Latest (profileFixture 'z' "it.drv") (Map.fromList outputs) (Set.fromList (map fst outputs))
          upgrades = Map.map (\recorded -> Upgrade recorded url latest) changed
      traverse_ (say . ("evaluated " <>)) (Map.keys changed)
      upgrades <$ traverse_ (say . upgradeLine) upgrades

revision :: Char -> Text
revision digit = T.replicate 40 (T.singleton digit)

-- | An element from no flake, that holds these paths.
unsourced :: [StorePath] -> Element
unsourced paths = Element (Set.fromList paths) Active 5 Nothing

-- | An element of a flake's package.
sourced :: Text -> Text -> Text -> [StorePath] -> Element
sourced original locked attribute paths = (unsourced paths) {elementSource = Just (FlakeSource original locked attribute Nothing)}

-- | The same, asked for these outputs.
asking :: Maybe OutputsSpec -> Element -> Element
asking outputs element = element {elementSource = (\source -> source {sourceOutputs = outputs}) <$> elementSource element}

oldHello, newHello, newMan :: StorePath
oldHello = profileFixture 'a' "hello-1.0"
newHello = profileFixture 'b' "hello-1.1"
newMan = profileFixture 'c' "hello-1.1-man"

-- | A package of a flake, at the first revision, and that flake at the second.
hello :: Element
hello = sourced "github:o/r" ("github:o/r/" <> revision '1') "packages.x86_64-linux.hello" [oldHello]

moved :: Flakes
moved = Map.singleton "github:o/r" ("github:o/r/" <> revision '2', [("out", newHello)])

upgradingHello :: Text
upgradingHello = "upgrading 'packages.x86_64-linux.hello' from flake 'github:o/r/" <> revision '1' <> "' to 'github:o/r/" <> revision '2' <> "'"

-- ---------------------------------------------------------------------------
-- Tests
-- ---------------------------------------------------------------------------

testProfileUpgrades :: IO [Bool]
testProfileUpgrades = do
  putStrLn "profile/upgrade"
  keeps <- quickly (QC.forAll ((,) <$> genManifest <*> genManifest) upgradesKeep)
  let among = upgradesAmong (context TrustForgeArchives)
      names = fmap Map.keys . fst
      said = snd
      after elements (result, _) = either (const Map.empty) (\upgrades -> manifestElements (fst (upgradeManifest upgrades (Manifest (Map.fromList elements))))) result
      noneUpgraded = "warning Found some packages but none of them could be upgraded."
      still = Map.map (\(_, outputs) -> ("github:o/r/" <> revision '1', outputs)) moved
  sequence
    [ runTest "a package is asked of its flake by the reference it was added by, and told of when the flake has changed" $
        assertEqual "said" ["asked github:o/r", "evaluated hello", upgradingHello] (said (among moved [("hello", hello)])),
      runTest "the packages of one flake are looked at together, and the flakes in the order of their first names" $
        let tool = sourced "github:o/tool" ("github:o/tool/" <> revision '1') "tool" [oldHello]
            flakes = Map.insert "github:o/tool" ("github:o/tool/" <> revision '2', [("out", newHello)]) moved
         in assertEqual
              "looked at"
              ["asked github:o/tool", "evaluated a", "evaluated d", "asked github:o/r", "evaluated b", "evaluated c"]
              (filter (not . ("upgrading" `T.isPrefixOf`)) (said (among flakes [("b", hello), ("a", tool), ("d", tool), ("c", hello)]))),
      runTest "an upgraded package has new paths and a new locked reference, and keeps its name, its priority and whether it is active" $
        let held = [("greeter", hello {elementPriority = 3, elementActivity = Inactive}), ("world", unsourced [newMan])]
            upgraded = (sourced "github:o/r" ("github:o/r/" <> revision '2') "packages.x86_64-linux.hello" [newHello]) {elementPriority = 3, elementActivity = Inactive}
         in assertEqual "manifest" (Map.fromList [("greeter", upgraded), ("world", unsourced [newMan])]) (after held (among moved held)),
      runTest "a package made from the very tree that is fetched is not evaluated, and nothing is said of it" $
        assertEqual "none" (Right [], ["asked github:o/r"]) (let run = among still [("hello", hello)] in (names run, said run)),
      runTest "one made from another tree of the flake is, beside it" $
        let older = sourced "github:o/r" ("github:o/r/" <> revision '0') "older" [oldHello]
         in assertEqual "older" (Right ["older"]) (names (among still [("hello", hello), ("older", older)])),
      runTest "recorded references that an older release spelled in another way are the same ones" $
        let git ref = "git+https://h.invalid/r?ref=" <> ref
            locked ref = git ref <> "&rev=" <> revision '1'
            flakes = Map.singleton (git "refs/heads/main") (locked "refs/heads/main", [("out", newHello)])
            spelled ref = sourced (git ref) (locked ref) "a" [oldHello]
         in assertEqual
              "none"
              (Right [], ["asked " <> git "refs/heads/main"])
              (let run = among flakes [("now", spelled "refs/heads/main"), ("then", spelled "refs%2fheads%2fmain")] in (names run, said run)),
      runTest "a flake that names no one tree is evaluated each time, and one with the same package in it leaves the manifest as it was" $
        let dirty = [("tool", sourced "git+file:///w" "git+file:///w" "a" [oldHello])]
            run = among (Map.singleton "git+file:///w" ("git+file:///w", [("out", oldHello)])) dirty
         in assertEqual "said" ["asked git+file:///w", "evaluated tool", "upgrading 'a' from flake 'git+file:///w' to 'git+file:///w'"] (said run)
              `andThen` assertEqual "manifest" (Map.fromList dirty) (after dirty run),
      runTest "a package no flake made, or one added by a locked reference, is warned of by what identifies it, and not looked at" $
        let locked = "github:o/r/" <> revision '1'
            run = among moved [("a", unsourced [oldHello]), ("b", hello), ("c", sourced locked locked "x" [oldHello])]
         in assertEqual
              "said"
              [ "warning Found package 'hello', but it was not added from a flake, so it can't be checked for upgrades!",
                "warning Found package '" <> locked <> "#x', but it was added from a locked flake reference so it can't be upgraded!",
                "asked github:o/r",
                "evaluated b",
                upgradingHello
              ]
              (said run)
              `andThen` assertEqual "upgrades" (Right ["b"]) (names run),
      runTest "that none of the packages can be upgraded is told of, and not where there are none or one is up to date" $
        assertEqual "passed over" [noneUpgraded] (drop 1 (said (among moved [("a", unsourced [oldHello])])))
          `andThen` assertEqual "none" (Right [], []) (let run = among moved [] in (names run, said run))
          `andThen` assertEqual "up to date" False (noneUpgraded `elem` said (among still [("a", unsourced [oldHello]), ("b", hello)])),
      runTest "a forge's revision is a locked reference only where the forge's archives are trusted" $
        let locked = "github:o/r/" <> revision '1'
            flakes = Map.singleton locked (locked, [("out", newHello)])
            looked archives = ("asked " <> locked) `elem` said (upgradesAmong (context archives) flakes [("a", sourced locked locked "x" [oldHello])])
         in assertEqual "looked at" [False, True] (map looked [TrustForgeArchives, CheckForgeArchives]),
      runTest "a recorded reference that does not read is refused by the package's name, before any flake is asked for" $
        assertEqual
          "refused"
          (Left "the flake reference 'relative/./path' of the package 'b' cannot be read: flake reference 'relative/./path' is not an absolute path", [])
          (let run = among moved [("a", hello), ("b", sourced "github:o/r" "relative/./path" "x" [])] in (names run, said run)),
      runTest "the report has the packages that would change, with the versions they have and would have" $
        let elements = [("hello", hello), ("same", sourced "path:/w" "path:/w" "a" [oldHello])]
            flakes = Map.insert "path:/w" ("path:/w", [("out", oldHello)]) (Map.map (fmap (++ [("man", newMan)])) moved)
            report = either (const JsonNull) upgradeReport . fst
         in assertEqual
              "report"
              ( JsonObject
                  ( Map.singleton
                      "hello"
                      ( JsonObject
                          ( Map.map
                              JsonString
                              ( Map.fromList
                                  [ ("attrPath", "packages.x86_64-linux.hello"),
                                    ("originalUrl", "github:o/r"),
                                    ("url", "github:o/r/" <> revision '1'),
                                    ("newUrl", "github:o/r/" <> revision '2'),
                                    ("version", "1.0"),
                                    ("newVersion", "1.1")
                                  ]
                              )
                          )
                      )
                  )
              )
              (report (among flakes elements))
              `andThen` assertEqual "up to date" (JsonObject Map.empty) (report (among Map.empty [])),
      runTest "the name of an output is no part of a version, also of one the package has no more" $
        let paths = zipWith profileFixture ['1' ..]
            versionOf element = case upgradeReport <$> fst (among moved [("hello", element)]) of
              Right (JsonObject report) | Just (JsonObject members) <- Map.lookup "hello" report -> Map.lookup "version" members
              _ -> Nothing
         in assertEqual
              "versions"
              (replicate 4 (Just (JsonString "1.0")))
              ( map
                  versionOf
                  [ hello {elementPaths = Set.fromList (paths ["hello-1.0", "hello-1.0-lib"])},
                    hello {elementPaths = Set.fromList (paths ["hello-1.0-bin", "hello-1.0-man"])},
                    asking (namedOutputs (Set.singleton (OutputName "dev"))) hello {elementPaths = Set.fromList (paths ["hello-1.0-dev"])},
                    hello {elementPaths = Set.fromList (paths ["hello-1.0-man", "hello-1.0"])}
                  ]
              ),
      runTest "an upgrade changes the elements it was worked out for, and names those that were changed since" keeps,
      runTest "one that somebody else upgraded to the same is not named" $
        let upgraded upgrades = Manifest (Map.map upgradedElement upgrades)
         in assertEqual "left" (Right []) ((\upgrades -> snd (upgradeManifest upgrades (upgraded upgrades))) <$> fst (among moved [("hello", hello)]))
    ]

-- | A manifest of elements from flakes, all of one revision.
genManifest :: QC.Gen Manifest
genManifest = Manifest . Map.fromList <$> QC.resize 5 (QC.listOf ((,) <$> QC.elements ["a", "b", "c"] <*> genElement))
  where
    genElement =
      (\path priority activity -> hello {elementPaths = Set.singleton path, elementPriority = priority, elementActivity = activity})
        <$> QC.elements [oldHello, newMan]
        <*> QC.chooseInt (1, 3)
        <*> QC.elements [Active, Inactive]

-- | The upgrades worked out for one manifest, made in another: the names stay,
-- an element the two share is upgraded, and any other is as it was, and named
-- where there was an upgrade for it.
upgradesKeep :: (Manifest, Manifest) -> QC.Property
upgradesKeep (planned, held) = case fst (upgradesAmong (context TrustForgeArchives) moved (Map.toList (manifestElements planned))) of
  Left err -> QC.counterexample (T.unpack err) False
  Right upgrades ->
    let (Manifest made, left) = upgradeManifest upgrades held
        shared name element = Map.lookup name (manifestElements planned) == Just element
     in made QC.=== Map.mapWithKey (\name element -> if shared name element then maybe element upgradedElement (Map.lookup name upgrades) else element) (manifestElements held)
          QC..&&. left QC.=== [name | name <- Map.keys upgrades, not (maybe False (shared name) (Map.lookup name (manifestElements held)))]
