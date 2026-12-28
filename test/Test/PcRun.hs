{-# LANGUAGE TupleSections #-}

-- | @nova-nix pc@ on a PC that is a value: a change is stopped before each of
-- its writes, fails at each of its effects, or meets somebody else's change,
-- and what the next run leaves is held to what was there.
module Test.PcRun
  ( testPcRun,
    testPcCommands,
  )
where

import Control.Monad (unless, void, when, (>=>))
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.State.Strict (State, get, gets, modify', put, runState)
import Control.Monad.Trans (lift)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (fromRight, isLeft)
import Data.Foldable (for_)
import Data.List (partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Hash (sha256Hex)
import Nix.Json (Json)
import Nix.Pc (Session (..))
import qualified Nix.Pc as Command
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Compare (Comparison (..), HandChanges (..), LeftBecause (..), editedPath)
import Nix.Pc.Packages (Supply (..))
import Nix.Pc.PathList (PathEdit (..), PathEntry, Variables, addEntry, entryText, hasEntry, recordedEntry, removeEntry, withVariables)
import Nix.Pc.Plan (About (..), Item (..), Package (..), Plan (..), Setting (..), entryPackage, itemText, noAbout)
import Nix.Pc.ProfilePath (ProfilePath, foldersAbove, recordedPath)
import Nix.Pc.Record (planJson, readRecordedPlan)
import Nix.Pc.Registry (RegistryKey, RegistryPlace, RegistryValue (..), dwordValue, enclosingKeys, expandingValue, pathPlace, placeKey, recordedPlace, textValue, valueText, withText)
import Nix.Pc.Run (KeptAs (..), Machine (..), Next (..), Outcome (..), applyChange, compareNow, leftBehind, undoChange)
import Nix.Pc.State (Container (..), ContentHash (..), GenerationMade (..), Held (..), HeldFile (..), KeptName (..), OriginalFile (..), emptyState, itemContainers, nothingHeld)
import qualified Nix.Pc.State as Pc
import Nix.Profile.Generation (Changes (..), EpochSeconds (..), GenerationNumber (..))
import Nix.Store.Path (StoreDir (..), storePathBasename, windowsStoreDir)
import Nix.Store.Path.Internal (StorePath (..))
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

testPcRun :: IO [Bool]
testPcRun = do
  putStrLn "pc run:"
  sequence
    [ runTestM "a change stopped before any write is taken back whole" (holds stoppedAnywhere),
      runTestM "a change in which any effect fails is taken back whole" (holds failingAnywhere),
      runTestM "removing gives back all that was there, after any plans" (holds removedWhole),
      runTestM "what somebody else changed after a stop is left to them" (holds meddledAnywhere),
      runTest "a file changed by hand is left and named, and is kept when it is replaced" $
        let asked = switchTo LeaveHandChanges (filePlan "3")
            forced = afterRun changedByHand (switchTo ReplaceHandChanges (filePlan "3"))
            removed = afterRun forced (removeAll LeaveHandChanges)
         in assertEqual "refused" (Just (Left [(FileItem file, ChangedByHand)])) (fst (runOn NoTrouble changedByHand asked))
              `andThen` assertEqual "left" (viewOf changedByHand) (viewOf (afterRun changedByHand asked))
              `andThen` assertEqual "replaced" (Just (ContentHash "3")) (contentsAt file forced)
              `andThen` assertEqual "given back" (Just (UsersOwn 0)) (Map.lookup file (worldFiles removed))
              `andThen` assertEqual "kept" [SomebodyElses 2] (Map.elems (worldKept removed)),
      runTest "removing leaves a file changed by hand and still holds it" $
        let removed = afterRun changedByHand (removeAll LeaveHandChanges)
         in assertEqual "contents" (Just (ContentHash "9")) (contentsAt file removed)
              `andThen` assertEqual "held" (heldFiles (heldOn changedByHand)) (heldFiles (heldOn removed)),
      runTest "a kept file goes once its contents are back at its path" $
        let removed = afterRun (meddled (ReplacesFile file (ContentHash "1")) underPlan) (removeAll LeaveHandChanges)
         in assertEqual "kept" Map.empty (worldKept removed)
              `andThen` assertEqual "held" nothingHeld (heldOn removed),
      runTest "a file edited into the new contents before it was kept stays the user's" $
        let begun = snd (runOn (StopAfter 1) mine (switchTo LeaveHandChanges (filePlan "2")))
            recovered = afterRun (meddled (EditsFile file (ContentHash "2")) begun) recover
         in assertEqual "file" (Just (UsersOwn 0)) (Map.lookup file (worldFiles recovered))
              `andThen` assertEqual "kept" Map.empty (worldKept recovered)
              `andThen` assertEqual "under way" Nothing (Pc.statePending (worldRecord recovered)),
      runTest "a file given back and then written over by somebody else is held no longer" $
        let returned = lastStop underPlan (removeAll LeaveHandChanges)
            recovered = afterRun (meddled (ReplacesFile file (ContentHash "2")) returned) recover
         in assertEqual "returned" (Just (UsersOwn 0)) (Map.lookup file (worldFiles returned))
              `andThen` assertEqual "file" (Just (SomebodyElses 2)) (Map.lookup file (worldFiles recovered))
              `andThen` assertEqual "held" nothingHeld (heldOn recovered),
      runTest "a file that was left in place is still given back after a stopped change" $
        let inPlace = afterRun mine (switchTo LeaveHandChanges (filePlan "1"))
            replaced = lastStop inPlace (switchTo LeaveHandChanges (filePlan "2"))
            recovered = afterRun (meddled (ReplacesFile file (ContentHash "9")) replaced) recover
            removed = afterRun recovered (removeAll ReplaceHandChanges)
         in assertEqual "in place" (Just (UsersOwn 0)) (Map.lookup file (worldFiles inPlace))
              `andThen` assertEqual "left" (Just (ContentHash "9")) (contentsAt file recovered)
              `andThen` assertEqual "given back" (Just (UsersOwn 0)) (Map.lookup file (worldFiles removed)),
      runTest "a kept file that was changed since stays kept, though its first contents are back at its path" $
        let changed = underPlan {worldContents = Map.insert (UsersOwn 0) (ContentHash "7") (worldContents underPlan)}
            (ended, removed) = runOn NoTrouble (meddled (ReplacesFile file (ContentHash "1")) changed) (removeAll LeaveHandChanges)
         in assertEqual "kept" [UsersOwn 0] (Map.elems (worldKept removed))
              `andThen` assertEqual "named" (Just (Right (Changed (worldRecord removed) (Map.keys (worldKept removed))))) ended,
      runTest "a value or a file made after a stop is the user's alone, unless a later step was made"
        $ allFailures
        $ [ assertEqual "value" (if valueIn second stopped == Just (dwordValue 1) then Nothing else Just theirs) (valueIn first (removedAfter (SetsValue first theirs) stopped))
          | first : second : _ <- [places],
            stopped <- stoppedRuns (worldOf [] [] allKeys) (switchTo LeaveHandChanges twoValues)
          ]
          <> [ assertEqual "file" (if contentsAt other stopped == Just (ContentHash "2") then Nothing else Just (ContentHash "9")) (contentsAt file (removedAfter (ReplacesFile file (ContentHash "9")) stopped))
             | stopped <- stoppedRuns bare (switchTo LeaveHandChanges twoFiles)
             ],
      runTest "a step that cannot be taken back stops none of the others, and the next run takes it back" $
        let before = worldOf [(file, ContentHash "1")] [] allKeys
            begun = lastStop before (switchTo LeaveHandChanges (Plan (planSettings twoFiles <> planSettings twoValues)))
            blocked = begun {worldFiles = Map.delete other (worldFiles begun), worldFolders = Set.insert other (worldFolders begun)}
            recovered = afterRun (foldl' (flip meddled) blocked [SetsValue place theirs | place <- take 1 places]) recover
         in assertEqual "the others" (Just (UsersOwn 0)) (Map.lookup file (worldFiles recovered))
              `andThen` assertEqual "values" (Map.fromList [(place, theirs) | place <- take 1 places]) (registryValues (worldRegistry recovered))
              `andThen` assertEqual "under way" True (isJust (Pc.statePending (worldRecord recovered)))
              `andThen` assertEqual "given back" (viewOf before) (viewOf (afterRun recovered {worldFolders = Set.delete other (worldFolders recovered)} (removeAll ReplaceHandChanges))),
      runTest "an empty folder that a program works in stays, for a later run to remove" $
        let nested = afterRun bare (switchTo LeaveHandChanges (Plan [FileSetting (recordedPath "d\\e\\a") (ContentHash "1")]))
            (ended, removed) = runOn NoTrouble nested {worldInUse = Set.singleton (FolderContainer (recordedPath "d\\e"))} (removeAll LeaveHandChanges)
         in assertEqual "removed" (Just (Right (Changed (worldRecord removed) []))) ended
              `andThen` assertEqual "held" nothingHeld (heldOn removed)
              `andThen` assertEqual "folders" (Set.fromList (map recordedPath ["d", "d\\e"])) (worldFolders removed)
              `andThen` assertEqual "then none" Set.empty (worldFolders (afterRun removed {worldInUse = Set.empty} (removeAll LeaveHandChanges))),
      runTest "an entry has its variables put in where the PATH is of the type in which Windows does not" $
        let plain = withPath (textValue "C:\\a;")
            set = afterRun plain (entriesOf ["%X%\\c"])
         in assertEqual "written" (Just (textValue "C:\\a;C:\\x\\c;")) (valueIn pathPlace set)
              `andThen` assertEqual "again" (viewRegistry (viewOf set)) (viewRegistry (viewOf (afterRun set (entriesOf ["%X%\\c"]))))
              `andThen` assertEqual "given back" (viewOf plain) (viewOf (afterRun set (removeAll LeaveHandChanges)))
              `andThen` ( case fst (runOn NoTrouble plain (entriesOf ["%Z%\\c"])) of
                            Just (Left [(EntryItem _, CannotChange why)]) | "REG_SZ" `T.isInfixOf` why -> Pass
                            ended -> Fail ("not known: " <> T.pack (show ended))
                        ),
      runTest "an entry stays nova-nix's when the PATH is written again, and when the plan names its folder otherwise" $
        let set = afterRun (withPath (expandingValue "C:\\a")) (entriesOf ["%X%\\c"])
            removed world = valueText =<< valueIn pathPlace (afterRun world (removeAll LeaveHandChanges))
         in assertEqual "written again" (Just "C:\\a") (removed (meddled WritesPathAgain set))
              `andThen` assertEqual "in full" (Just "C:\\a;%X%\\c") (valueText =<< valueIn pathPlace (afterRun set (entriesOf ["C:\\x\\c"])))
              `andThen` assertEqual "then removed" (Just "C:\\a") (removed (afterRun set (entriesOf ["C:\\x\\c"]))),
      runTest "a folder that a plan names twice, by a variable and in full, is one entry" $
        let set = afterRun (withPath (expandingValue "C:\\a")) (entriesOf ["%X%\\c", "C:\\x\\c"])
         in assertEqual "set" (Just "C:\\a;%X%\\c") (valueText =<< valueIn pathPlace set)
              `andThen` assertEqual "given back" (Just "C:\\a") (valueText =<< valueIn pathPlace (afterRun set (removeAll LeaveHandChanges))),
      runTest "a PATH in which nothing changes keeps its very bytes" $
        let unterminated = Just (RegistryValue 1 "a\0")
            edit = PathEdit [recordedEntry "A"] [recordedEntry "b"]
         in assertEqual "value" (Just unterminated) (editedPath worldVariables Nothing edit unterminated),
      runTest "programs are told of the areas that changed, and of no others" $
        let value place area = ValueSetting place (dwordValue 1) (About Nothing area)
            told settings = worldTold (afterRun bare (switchTo LeaveHandChanges (Plan settings)))
         in assertEqual "a file" [] (worldTold underPlan)
              `andThen` assertEqual "a PATH entry" ["Environment"] (told [EntrySetting (recordedEntry "C:\\a")])
              `andThen` assertEqual "values" [["Area"], ["Area"], ["Area", "Environment"]] [told [value place (Just "Area")] | place <- places]
              `andThen` assertEqual "no area" [[], [], ["Environment"]] [told [value place Nothing] | place <- places],
      runTest "programs are told of the user's variables after every other area, when they are set and when they are given back" $
        let set = afterRun bare (switchTo LeaveHandChanges (Plan [ValueSetting place (dwordValue 1) (About Nothing (Just "ImmersiveColorSet")) | place <- places]))
            told = ["ImmersiveColorSet", "Environment"]
         in assertEqual "told" (told, told) (worldTold set, worldTold (afterRun set {worldTold = []} (removeAll LeaveHandChanges))),
      runTest "the mouse's numbers are put in force when they are set and when they are given back" $
        allFailures
          [ assertEqual name (told, told) (worldTold set, worldTold (afterRun set {worldTold = []} (removeAll LeaveHandChanges)))
          | (name, told) <- [("MouseThreshold1", ["Mouse"]), ("mousespeed", ["Mouse"]), ("SwapMouseButtons", [])],
            Just place <- [recordedPlace "HKCU\\Control Panel\\Mouse" name],
            let set = afterRun bare (switchTo LeaveHandChanges (Plan [ValueSetting place (textValue "0") noAbout]))
          ],
      runTest "a file where a folder has to be is refused before any change" $
        assertEqual
          "refused"
          (Just (Left [(FileItem inside, CannotChange "a file is where the folder would be")]))
          (fst (runOn NoTrouble mine (switchTo LeaveHandChanges insidePlan))),
      runTest "a file and a folder of one name take each other's place in two switches" $
        let ours = afterRun bare (switchTo LeaveHandChanges (filePlan "1"))
            nested = afterRun bare (switchTo LeaveHandChanges insidePlan)
            twoSwitches world plan = afterRun (afterRun world (switchTo LeaveHandChanges (Plan []))) (switchTo LeaveHandChanges plan)
            refused held = "it cannot be there together with " <> held <> ", which nova-nix holds; it takes two switches, the first to a plan with neither"
         in assertEqual "inside" (Just (Left [(FileItem inside, CannotChange (refused ".gitconfig"))])) (fst (runOn NoTrouble ours (switchTo LeaveHandChanges insidePlan)))
              `andThen` assertEqual "outside" (Just (Left [(FileItem file, CannotChange (refused ".gitconfig\\a"))])) (fst (runOn NoTrouble nested (switchTo LeaveHandChanges (filePlan "1"))))
              `andThen` assertEqual "then inside" (Just (ContentHash "1")) (contentsAt inside (twoSwitches ours insidePlan))
              `andThen` assertEqual "then outside" (Just (ContentHash "1")) (contentsAt file (twoSwitches nested (filePlan "1")))
    ]
  where
    file = recordedPath ".gitconfig"
    other = recordedPath "other"
    twoFiles = Plan [FileSetting path (ContentHash "2") | path <- [file, other]]
    twoValues = Plan [ValueSetting place (dwordValue 1) noAbout | place <- take 2 places]
    theirs = textValue "theirs"
    removedAfter meddling stopped = afterRun (meddled meddling stopped) (removeAll ReplaceHandChanges)
    allKeys = Registry (Set.fromList (concatMap (enclosingKeys . placeKey) (pathPlace : places))) Map.empty
    withPath value = worldOf [] [] allKeys {registryValues = Map.singleton pathPlace value}
    entriesOf entries = switchTo LeaveHandChanges (Plan (map (EntrySetting . recordedEntry) entries))
    inside = recordedPath ".gitconfig\\a"
    insidePlan = Plan [FileSetting inside (ContentHash "1")]
    filePlan contents = Plan [FileSetting file (ContentHash contents)]
    noRegistry = Registry Set.empty Map.empty
    bare = worldOf [] [] noRegistry
    mine = worldOf [(file, ContentHash "1")] [] noRegistry
    underPlan = afterRun mine (switchTo LeaveHandChanges (filePlan "2"))
    changedByHand = meddled (ReplacesFile file (ContentHash "9")) underPlan
    heldOn = Pc.stateHeld . worldRecord

-- | The commands on such a PC: what each says, and what the PC then is.
testPcCommands :: IO [Bool]
testPcCommands = do
  putStrLn "pc commands:"
  sequence
    [ runTestM "a dry run changes nothing and says what the command then does" (holds foretold),
      runTest "a switch says what it changes and makes a generation, and a second one makes none" $
        assertEqual
          "first"
          ( Right (),
            [ "settings of me",
              "file      .gitconfig   new contents, and the present one is kept",
              "variable  EDITOR       not there -> \"code --wait\"",
              "registry  area.option  Setting: not there -> 1",
              "path      C:\\a         added at the end",
              telling,
              "programs started from now on see the variables; those that run, this window among them, do not",
              "generation 1 is current"
            ]
          )
          (fst (commanded mine (switched settings)))
          `andThen` assertEqual
            "second"
            (Right (), ["settings of me", "nothing to change; generation 1 is current"])
            (fst (commanded underSettings (switched settings))),
      runTest "a key's default value is shown by the name the registry editor gives it" $
        assertEqual
          "planned"
          (Right (), ["settings of me", "registry  area.option  (Default): not there -> \"\"", "1 change; nothing was changed"])
          (fst (commanded mine (planned (Plan [ValueSetting place (textValue "") (About (Just "area.option") Nothing) | Just place <- [recordedPlace "HKCU\\Software\\X" ""]])))),
      runTest "a rollback goes to an earlier generation, and the next switch makes the newest" $
        let atThird = after (after mine (switched (fileOf "2"))) (switched (fileOf "3"))
            atFirst = after atThird (rolledBack Nothing)
            atSecond = after atFirst (rolledBack (Just 2))
            newest = after atSecond (switched (fileOf "4"))
         in assertEqual "back" (Right (), ["settings of me", "file  .gitconfig  new contents", "generation 1 is current"]) (fst (commanded atThird (rolledBack Nothing)))
              `andThen` assertEqual "contents" (map (Just . contentHash) ["2", "3", "4"]) (map (contentsAt file) [atFirst, atSecond, newest])
              `andThen` assertEqual "none before" (Left "there is no generation before 1") (fst (fst (commanded atFirst (rolledBack Nothing))))
              `andThen` assertEqual "unknown" (Left "there is no generation 9") (fst (fst (commanded newest (rolledBack (Just 9)))))
              `andThen` assertEqual "history" (Right (), ["1  1970-01-01", "2  1970-01-01", "3  1970-01-01  current"]) (fst (commanded newest Command.showGenerations)),
      runTest "what was changed by hand stops a switch, and is kept aside when it is replaced" $
        let changed = byHand (after mine (switched (fileOf "2")))
            forced = asks (Switches (fileOf "3")) ReplaceHandChanges
         in assertEqual
              "refused"
              (Left (T.intercalate "\n" ["nothing was changed, because of:", namedByHand, "put the change into your file of settings, or give --force, which replaces it and keeps a file that is replaced"]))
              (fst (fst (commanded changed (switched (fileOf "3")))))
              `andThen` assertEqual "left" (viewOf changed) (viewOf (after changed (switched (fileOf "3"))))
              `andThen` assertEqual "planned" (Right (), ["settings of me", "a switch is refused because of:", namedByHand, "0 changes; nothing was changed"]) (fst (commanded changed (planned (fileOf "3"))))
              `andThen` assertEqual "planned with force" (Right (), ["settings of me", "file  .gitconfig  new contents, and the present one is kept", "1 change; nothing was changed"]) (fst (commanded changed (forced DryRun)))
              `andThen` assertEqual
                "forced"
                (Right (), ["settings of me", "file  .gitconfig  new contents, and the present one is kept", "kept aside: the file .gitconfig as it was, in kept/2-1", "generation 2 is current"])
                (fst (commanded changed (forced MakeChanges)))
              `andThen` assertEqual "aside" [UsersOwn 0, SomebodyElses 2] (Map.elems (worldKept (after changed (forced MakeChanges)))),
      runTest "a removal gives back what there was, and names what was changed by hand" $
        let partly = after (byHand underSettings) (removed LeaveHandChanges)
            whole = after underSettings (removed LeaveHandChanges)
         in assertEqual "whole" (Right (), ["given back: 4 of 4 settings"]) (closing (commanded underSettings (removed LeaveHandChanges)))
              `andThen` assertEqual "as before" (foundOn mine) (foundOn whole)
              `andThen` assertEqual "again" (Right (), ["settings of me", "nothing to give back; nova-nix holds no setting of yours"]) (fst (commanded whole (removed LeaveHandChanges)))
              `andThen` assertEqual
                "partly"
                ( Left . T.intercalate "\n" $
                    [ "these stay as they are:",
                      namedByHand,
                      "nova-nix pc remove --force gives back what was there before nova-nix"
                    ],
                  ["given back: 3 of 4 settings"]
                )
                (closing (commanded (byHand underSettings) (removed LeaveHandChanges)))
              `andThen` assertEqual "the rest" (Right (), ["given back: 1 of 1 settings"]) (closing (commanded partly (removed ReplaceHandChanges)))
              `andThen` assertEqual "as before, then" (foundOn mine) (foundOn (after partly (removed ReplaceHandChanges))),
      runTest "a removal that lets hand changes stay names them, and fails on anything else that stays" $
        let answered changes world = runOn NoTrouble world (Command.giveBackLeavingHandChanges worldSession changes)
            blocked world = world {worldFiles = Map.delete file (worldFiles world), worldFolders = Set.insert file (worldFolders world)}
            valuesChanged world =
              let registry = worldRegistry world
               in world {worldRegistry = registry {registryValues = textValue "theirs" <$ registryValues registry}}
            failed = maybe False isLeft
         in allFailures
              [ assertEqual "none" (Just (Right [])) (fst (answered changes underSettings))
                  `andThen` assertEqual "by hand" (Just (Right [namedByHand])) (fst (answered changes (byHand underSettings)))
                  `andThen` assertEqual "cannot" True (failed (fst (answered changes (blocked underSettings))))
                  `andThen` assertEqual "both" True (failed (fst (answered changes (blocked (valuesChanged underSettings)))))
              | changes <- [MakeChanges, DryRun]
              ]
              `andThen` assertEqual "a dry run changes nothing" (viewOf underSettings) (viewOf (snd (answered DryRun underSettings)))
              `andThen` assertEqual "a change under way" (Just (Right [])) (fst (answered DryRun (lastStop mine (switched settings worldSession)))),
      runTest "a folder that a program works in is named, and a later removal takes it" $
        let made = after mine (switched (Plan [FileSetting (recordedPath "d\\a") "2"]))
            inUse = made {worldInUse = Set.singleton (FolderContainer (recordedPath "d"))}
            left = after inUse (removed LeaveHandChanges)
         in assertEqual "named" (Right (), ["settings of me", "file  d\\a  removed", "still there, since it cannot be removed now: the folder d; a later change tries again", "given back: 1 of 1 settings"]) (fst (commanded inUse (removed LeaveHandChanges)))
              `andThen` assertEqual "still in use" (Right (), ["settings of me", "still there, since it cannot be removed now: the folder d; a later change tries again", "nova-nix holds no setting of yours"]) (fst (commanded left (removed LeaveHandChanges)))
              `andThen` assertEqual "free" (Right (), ["settings of me", "nova-nix holds no setting of yours"]) (fst (commanded left {worldInUse = Set.empty} (removed LeaveHandChanges)))
              `andThen` assertEqual "as before" (foundOn mine) (foundOn (after left {worldInUse = Set.empty} (removed LeaveHandChanges))),
      runTest "a kept file that is not given back is named" $
        let changed = underFile {worldContents = Map.insert (UsersOwn 0) (contentHash "7") (worldContents underFile)}
            underFile = after mine (switched (fileOf "2"))
         in assertEqual
              "named"
              (Right (), ["still kept, though nothing gives it back: kept/1-1, which was changed or could not be removed", "given back: 1 of 1 settings"])
              (drop 1 <$> fst (commanded (meddled (ReplacesFile file (contentHash "1")) changed) (removed LeaveHandChanges))),
      runTest "a run that was stopped is told of by every dry run, and taken back before anything else" $
        let stopped = lastStop mine (switched settings worldSession)
            ((_, said), done) = commanded stopped (switched settings)
            underWay =
              [ "  the file .gitconfig",
                "  the variable EDITOR",
                "  the registry value HKCU\\Software\\X [Setting]",
                "  the PATH entry C:\\a",
                "what it changes after that shows only then; nothing was changed"
              ]
         in allFailures
              [ assertEqual
                  name
                  (Right (), ("a run was stopped before it was done; nova-nix pc " <> name <> " first takes back what it changed of these:") : underWay)
                  (fst (commanded stopped (asks asked hand DryRun)))
              | (name, asked) <- [("switch", Switches settings), ("rollback", RollsBack Nothing), ("remove", Removes)],
                hand <- [LeaveHandChanges, ReplaceHandChanges]
              ]
              `andThen` assertEqual
                "taken back"
                ["a run was stopped before it was done, and is taken back first", telling, "taken back: 4 changes; everything is as it was before", "settings of me"]
                (take 4 said)
              `andThen` assertEqual "then made" (foundOn underSettings) (foundOn done),
      runTest "a command in which an effect fails says why and leaves the PC as it was" $
        allFailures
          [ case ended of
              Just (Right ()) -> assertEqual "made" (viewOf underSettings) (viewOf left)
              Just (Left _) -> assertEqual "as it was" (viewOf mine) (viewOf left)
              Nothing -> Fail "it was stopped"
          | n <- [0 .. mostEffects],
            let (ended, left) = runOn (FailOnceAfter n) mine (switched settings worldSession)
          ],
      runTest "a dry run of a rollback names its generation and the packages it first has to fetch" $
        assertEqual
          "said"
          ( Right (),
            [ "settings of me",
              "a rollback goes to generation 1",
              "package  cmake  added",
              "package  ninja  taken out",
              "the store lacks cmake; a rollback first fetches or builds what it lacks, and is refused where it cannot",
              "2 changes; nothing was changed"
            ]
          )
          (fst (commanded underNinja {worldStore = Set.empty} (asks (RollsBack Nothing) LeaveHandChanges DryRun))),
      runTest "a dry run of a removal names what it gives back and what stays" $
        assertEqual
          "said"
          ( Right (),
            [ "settings of me",
              "variable  EDITOR       \"code --wait\" -> not there",
              "registry  area.option  Setting: 1 -> not there",
              "path      C:\\a         taken out",
              "package   cmake        taken out",
              "these stay as they are:",
              namedByHand,
              "nova-nix pc remove --force gives back what was there before nova-nix",
              "the packages of every generation stay kept from collection until a remove leaves nothing",
              "4 changes; nothing was changed"
            ]
          )
          (fst (commanded (byHand underBoth) (asks Removes LeaveHandChanges DryRun))),
      runTest "a dry run names the packages that come and those a switch first has to build, and changes nothing" $
        let ((ended, said), left) = commanded mine (planned (programs [cmake, ninja]))
         in assertEqual
              "said"
              [ "settings of me",
                "package  cmake  added",
                "package  ninja  added",
                "the store lacks cmake; a switch first fetches or builds what it lacks, and is refused where it cannot",
                "2 changes; nothing was changed"
              ]
              said
              `andThen` assertEqual "ended" (Right ()) ended
              `andThen` assertEqual "left" (viewOf mine, worldStore mine, Map.empty) (viewOf left, worldStore left, worldKeeps left),
      runTest "a dry run names what a switch refuses in the packages that the store has" $
        let holding packages = mine {worldStore = Set.fromList (map packagePath packages)}
            said world = snd (fst (commanded world (planned (programs [cmake, another]))))
         in assertEqual
              "both held"
              [ "settings of me",
                "package  cmake    added",
                "package  another  added",
                "a switch is refused because of:",
                "  " <> bothHaveCMake,
                "2 changes; nothing was changed"
              ]
              (said (holding [cmake, another]))
              `andThen` assertEqual
                "one held"
                ["the store lacks another; a switch first fetches or builds what it lacks, and is refused where it cannot", "2 changes; nothing was changed"]
                (drop 3 (said (holding [cmake]))),
      runTest "a switch builds a package, keeps it and has its programs on the PATH, and a second one changes nothing" $
        assertEqual
          "said"
          ( Right (),
            [ "settings of me",
              "fetching or building what the store lacks: cmake",
              "package  cmake  added",
              telling,
              "programs started from now on see the variables; those that run, this window among them, do not",
              "generation 1 is current"
            ]
          )
          (fst (commanded mine (switched (programs [cmake]))))
          `andThen` assertEqual "path" "C:\\nix\\store\\aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-cmake\\bin" (pathTextOf underCmake)
          `andThen` assertEqual "kept" (keeps [(1, [cmake])]) (worldKeeps underCmake)
          `andThen` assertEqual "again" (Right (), ["settings of me", "nothing to change; generation 1 is current"]) (fst (commanded underCmake (switched (programs [cmake])))),
      runTest "a package taken out of the file is gone after the next switch, and a rollback has it again" $
        let ((_, said), swapped) = commanded underCmake (switched (programs [ninja]))
            collected = swapped {worldStore = Set.empty}
            ((_, saidBack), back) = commanded collected (rolledBack Nothing)
         in assertEqual "said" ["package  ninja  added", "package  cmake  taken out"] (take 2 (drop 1 said))
              `andThen` assertEqual "programs" [packagePath ninja] (onPath swapped)
              `andThen` assertEqual "kept for each generation" (keeps [(1, [cmake]), (2, [ninja])]) (worldKeeps swapped)
              `andThen` assertEqual "said back" ["fetching or building what the store lacks: cmake", "package  cmake  added", "package  ninja  taken out"] (take 3 (drop 1 saidBack))
              `andThen` assertEqual "programs back" [packagePath cmake] (onPath back),
      runTest "a removal gives back the PATH and lets go of the packages of every generation" $
        let twice = after underBoth (switched (programs [ninja]))
            done = after twice (removed LeaveHandChanges)
         in assertEqual "as before" (foundOn mine) (foundOn done)
              `andThen` assertEqual "kept" Map.empty (worldKeeps done),
      runTest "a rollback after a removal has the packages of its generation again, and keeps them" $
        let given = after underNinja (removed LeaveHandChanges)
            ((ended, _), back) = commanded given {worldStore = Set.empty} (rolledBack (Just 1))
         in assertEqual "let go" Map.empty (worldKeeps given)
              `andThen` assertEqual "ended" (Right ()) ended
              `andThen` assertEqual "programs" [packagePath cmake] (onPath back)
              `andThen` assertEqual "kept" (keeps [(1, [cmake])]) (worldKeeps back),
      runTest "a removal that was stopped anywhere is finished by the next one" $
        allFailures
          [ assertEqual "ended" (Right ()) ended
              `andThen` assertEqual "as before" (foundOn mine) (foundOn done)
              `andThen` assertEqual "kept" Map.empty (worldKeeps done)
          | stopped <- stoppedRuns underNinja (removed LeaveHandChanges worldSession),
            let ((ended, _), done) = commanded stopped (removed LeaveHandChanges)
          ],
      runTest "a removal that leaves something keeps the packages" $
        let ((ended, _), left) = commanded (byHand underBoth) (removed LeaveHandChanges)
         in assertEqual "said" ["the packages of every generation stay kept from collection until a remove leaves nothing"] (either (take 1 . reverse . T.lines) (const []) ended)
              `andThen` assertEqual "programs" [] (onPath left)
              `andThen` assertEqual "kept" (keeps [(1, [cmake])]) (worldKeeps left),
      runTest "a switch and a rollback that change nothing keep a package that was kept no more" $
        allFailures
          [ assertEqual "said" (Right (), ["settings of me", "nothing to change; generation 1 is current"]) said
              `andThen` assertEqual "kept" (keeps [(1, [cmake])]) (worldKeeps kept)
          | command <- [switched (programs [cmake]), rolledBack (Just 1)],
            let (said, kept) = commanded underCmake {worldKeeps = Map.empty} command
          ],
      runTest "what somebody changes while the packages are built is left to them" $
        let meanwhile = worldSupply {supplyObtain = \packages -> supplyObtain worldSupply packages <* modify' byHand}
            ((ended, _), left) = commanded underSettings (\session -> Command.switchTo session meanwhile LeaveHandChanges both MakeChanges)
         in assertEqual "refused" ["nothing was changed, because of:", namedByHand] (either (take 2 . T.lines) (const []) ended)
              `andThen` assertEqual "left" (viewOf (byHand underSettings), Map.empty) (viewOf left, worldKeeps left),
      runTest "a rollback under another store has the places of its packages there on the PATH" $
        let elsewhere = worldSupply {supplyStoreDir = StoreDir "D:\\store"}
            back = after underNinja (\session -> Command.rollBack session elsewhere LeaveHandChanges Nothing MakeChanges)
         in assertEqual "path" ("D:\\store\\" <> storePathBasename (packagePath cmake) <> "\\bin") (pathTextOf back),
      runTest "packages that cannot be had, or cannot stand together, leave the PC as it was and are not kept" $
        allFailures
          [ assertEqual "refused" (Left why) ended
              `andThen` assertEqual "left" (viewOf underCmake, worldKeeps underCmake) (viewOf left, worldKeeps left)
          | (packages, why) <-
              [ ([ninja, broken], "nothing was changed: it does not build"),
                ([ninja, bare], "nothing was changed, because of:\n  bare has no program in its folder bin; leave it out of packages, or name the output of it that has one"),
                ([cmake, ninja, another], "nothing was changed, because of:\n  " <> bothHaveCMake)
              ],
            let ((ended, _), left) = commanded underCmake (switched (Plan (planSettings settings <> planSettings (programs packages))))
          ],
      runTest "packages in the store that cannot stand together are refused before another is fetched or built" $
        let holding = underCmake {worldStore = Set.fromList (map packagePath [cmake, another])}
            ((ended, _), left) = commanded holding (switched (programs [cmake, another, broken]))
         in assertEqual "refused" (Left ("nothing was changed, because of:\n  " <> bothHaveCMake)) ended
              `andThen` assertEqual "left" (worldStore holding) (worldStore left),
      runTest "a package that the store still lacks after a build is refused, and is not put on the PATH" $
        let idle = worldSupply {supplyObtain = const (pure (Right ()))}
            lacking = underCmake {worldStore = Set.singleton (packagePath cmake)}
            ((ended, _), left) = commanded lacking (\session -> Command.switchTo session idle LeaveHandChanges (programs [ninja]) MakeChanges)
         in assertEqual "refused" (Left "nothing was changed: the store still lacks ninja after fetching and building") ended
              `andThen` assertEqual "left" (viewOf lacking, worldKeeps lacking) (viewOf left, worldKeeps left),
      runTest "a command that fails or is stopped anywhere leaves no package on the PATH that is not kept" $
        allFailures
          [ assertEqual (name <> ", not kept") [] (filter (`Set.notMember` Set.unions (Map.elems (worldKeeps left))) (onPath left))
              `andThen` if fails && asked /= Removes then assertEqual (name <> ", as it was") (viewOf world) (viewOf left) else Pass
          | (name, world, asked) <- [("switch", underCmake, Switches (programs [ninja])), ("rollback", underNinja, RollsBack Nothing), ("remove", underNinja, Removes)],
            trouble <- [FailOnceAfter, StopAfter],
            n <- [0 .. mostEffects],
            let (ended, left) = runOn (trouble n) world (asks asked LeaveHandChanges MakeChanges worldSession)
                fails = maybe False isLeft ended
          ]
    ]
  where
    file = recordedPath ".gitconfig"
    mine = worldOf [(file, contentHash "1")] [] (Registry Set.empty Map.empty)
    byHand = meddled (ReplacesFile file (contentHash "9"))
    namedByHand = "  the file .gitconfig: somebody changed it after nova-nix set it"
    telling = "telling the programs that run; each window that is slow to answer can hold this up for a second"
    fileOf contents = Plan [FileSetting file contents]
    settings =
      Plan $
        planSettings (fileOf "2")
          <> [ValueSetting place (textValue "code --wait") noAbout | Just place <- [recordedPlace "HKCU\\Environment" "EDITOR"]]
          <> [ValueSetting place (dwordValue 1) (About (Just "area.option") Nothing) | Just place <- [recordedPlace "HKCU\\Software\\X" "Setting"]]
          <> [EntrySetting (recordedEntry "C:\\a")]
    underSettings = after mine (switched settings)
    programs = Plan . map PackageSetting
    cmake = package "a" "cmake"
    ninja = package "b" "ninja"
    another = package "c" "another"
    bare = package "d" "bare"
    broken = package "f" "broken"
    bothHaveCMake = "cmake and another both have the program CMake.cmd, and only one of them would be found; leave one out"
    both = Plan (planSettings settings <> planSettings (programs [cmake]))
    underBoth = after mine (switched both)
    underCmake = after mine (switched (programs [cmake]))
    underNinja = after underCmake (switched (programs [ninja]))
    onPath world = mapMaybe (entryPackage . recordedEntry) (T.splitOn ";" (pathTextOf world))
    keeps kept = Map.fromList [("packages/" <> show (number :: Int), Set.fromList (map packagePath packages)) | (number, packages) <- kept]
    planned plan = asks (Switches plan) LeaveHandChanges DryRun
    switched plan = asks (Switches plan) LeaveHandChanges MakeChanges
    rolledBack given = asks (RollsBack (GenerationNumber <$> given)) LeaveHandChanges MakeChanges
    removed hand = asks Removes hand MakeChanges
    after world command = snd (commanded world command)
    foundOn world = (viewFiles (viewOf world), viewFolders (viewOf world), viewRegistry (viewOf world))
    closing ((ended, said), _) = (ended, take 1 (reverse said))

-- | The commands that change such a PC.
data Asked
  = Switches !(Plan ByteString)
  | RollsBack !(Maybe GenerationNumber)
  | Removes
  deriving (Eq, Show)

-- | Run a command on such a PC, or make a dry run of it.
asks :: Asked -> HandChanges -> Changes -> Session OnWorld -> OnWorld (Either Text ())
asks asked hand changes session = case asked of
  Switches plan -> Command.switchTo session worldSupply hand plan changes
  RollsBack given -> Command.rollBack session worldSupply hand given changes
  Removes -> Command.giveBack session hand changes

-- | What a command answered and said, and the PC after it.
commanded :: World -> (Session OnWorld -> OnWorld (Either Text ())) -> ((Either Text (), [Text]), World)
commanded world command = ((fromMaybe (Left "it was stopped") ended, worldSaid after), after)
  where
    (ended, after) = runOn NoTrouble world {worldSaid = []} (command worldSession)

-- | What a command works on, on such a PC.
worldSession :: Session OnWorld
worldSession =
  Session
    { sessionMachine = worldMachine,
      sessionAccount = "me",
      sessionState = gets (Right . worldRecord),
      sessionKeep = pure . contentHash,
      sessionSavePlan = \number plan -> modify' (\world -> world {worldPlans = Map.insert number (planJson plan) (worldPlans world)}),
      sessionPlanOf = \storeDir number -> gets (Right . (Map.lookup number . worldPlans >=> readRecordedPlan storeDir)),
      sessionKeptAt = \(KeptName name) -> "kept/" <> name,
      sessionPackagesAt = \(GenerationNumber number) -> "packages/" <> show number,
      sessionFreePackages = runExceptT (writing (\world -> Right world {worldKeeps = Map.empty})),
      sessionKeepsPackages = gets (not . Map.null . worldKeeps),
      sessionTime = pure (EpochSeconds 0),
      sessionSay = \said -> modify' (\world -> world {worldSaid = worldSaid world <> said})
    }

-- | The store of such a PC, in which everything builds but for one package.
worldSupply :: Supply OnWorld
worldSupply =
  Supply
    { supplyStoreDir = windowsStoreDir,
      supplyHas = \packages -> gets (\world -> partition ((`Set.member` worldStore world) . packagePath) packages),
      supplyObtain = \packages -> runExceptT . writing $ \world -> do
        when ("broken" `elem` map nameOf packages) (Left "it does not build")
        Right world {worldStore = worldStore world <> Set.fromList (map packagePath packages)},
      supplyPrograms = \asked -> runExceptT . reading $ \world -> do
        unless (packagePath asked `Set.member` worldStore world) (Left "no such package in the store")
        Right $ case nameOf asked of
          "bare" -> []
          "another" -> ["CMake.cmd"]
          name -> [name <> ".exe"],
      supplyKeep = \folder paths -> runExceptT . writing $ \world -> do
        unless (all (`Set.member` worldStore world) paths) (Left "no such path to keep")
        Right world {worldKeeps = Map.alter (const (if null paths then Nothing else Just (Set.fromList paths))) folder (worldKeeps world)}
    }
  where
    nameOf = spName . packagePath

-- | A package of that store, given the character its hash is made of.
package :: Text -> Text -> Package
package character name = Package (at (name <> ".drv")) "out" (at name) (recordedEntry (T.intercalate "\\" ["C:\\nix\\store", storePathBasename (at name), "bin"]))
  where
    at = StorePath (T.replicate 32 character)

contentHash :: ByteString -> ContentHash
contentHash = ContentHash . sha256Hex

-- | A property as a test's result, over enough cases for the rarer meetings
-- of two changes.
holds :: QC.Property -> IO TestResult
holds property = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False, QC.maxSuccess = cases} property
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
  where
    cases = 400

-- ---------------------------------------------------------------------------
-- A PC that is a value
-- ---------------------------------------------------------------------------

-- | A PC.  A file is told from another one with the same contents by who made
-- it, and has one or two names: its path and the name that keeps it.
data World = World
  { worldFiles :: !(Map ProfilePath FileId),
    worldKept :: !(Map KeptName FileId),
    worldContents :: !(Map FileId ContentHash),
    worldFolders :: !(Set ProfilePath),
    worldRegistry :: !Registry,
    -- | The registry as it is on the disk.
    worldFlushed :: !Registry,
    worldRecord :: !Pc.State,
    -- | The keys and folders that a program works in.
    worldInUse :: !(Set Container),
    -- | The areas that programs were told of.
    worldTold :: ![Text],
    worldPlans :: !(Map GenerationNumber Json),
    -- | What the store holds.
    worldStore :: !(Set StorePath),
    -- | What the files of a folder keep from collection.
    worldKeeps :: !(Map FilePath (Set StorePath)),
    -- | What the commands said to the user, line by line.
    worldSaid :: ![Text],
    worldTrouble :: !Trouble
  }
  deriving (Eq, Show)

-- | A file, by who made it and a number.
data FileId = UsersOwn !Int | NovaNix !Int | SomebodyElses !Int
  deriving (Eq, Ord, Show)

data Registry = Registry
  { registryKeys :: !(Set RegistryKey),
    registryValues :: !(Map RegistryPlace RegistryValue)
  }
  deriving (Eq, Show)

-- | What goes wrong in a run.
data Trouble
  = NoTrouble
  | -- | It is stopped after this many writes.
    StopAfter !Int
  | -- | After this many effects, one fails.
    FailOnceAfter !Int
  | -- | After this many effects, every one fails.
    FailAllAfter !Int
  deriving (Eq, Show)

data Stopped = Stopped

-- | A run on such a PC, which leaves it as it is where it is stopped.
type OnWorld = ExceptT Stopped (State World)

data Access = Reads | Writes
  deriving (Eq)

-- | One effect, unless the trouble comes first.
effect :: Access -> (World -> Either Text (a, World)) -> ExceptT Text OnWorld a
effect access change = do
  world <- get
  case worldTrouble world of
    StopAfter 0 | access == Writes -> lift (throwError Stopped)
    StopAfter n | access == Writes -> put world {worldTrouble = StopAfter (n - 1)}
    FailOnceAfter 0 -> put world {worldTrouble = NoTrouble} *> throwError "it fails"
    FailOnceAfter n -> put world {worldTrouble = FailOnceAfter (n - 1)}
    FailAllAfter 0 -> throwError "it fails"
    FailAllAfter n -> put world {worldTrouble = FailAllAfter (n - 1)}
    _ -> pure ()
  (result, changed) <- either throwError pure . change =<< get
  result <$ put changed

reading :: (World -> Either Text a) -> ExceptT Text OnWorld a
reading look = effect Reads (\world -> (,world) <$> look world)

writing :: (World -> Either Text World) -> ExceptT Text OnWorld ()
writing change = effect Writes (fmap ((),) . change)

-- | The effects, each refusing what a right run never asks for.
worldMachine :: Machine OnWorld
worldMachine =
  Machine
    { fileAt = \path -> reading $ \world -> do
        when (path `Set.member` worldFolders world) (Left "it is a folder")
        Right (contentsAt path world),
      placeFile = \contents path -> writing (newFile NovaNix path contents),
      deleteFile = \path -> writing $ \world ->
        world {worldFiles = Map.delete path (worldFiles world)} <$ known "no file to delete" path (worldFiles world),
      keepFile = \path name -> writing $ \world -> do
        file <- known "no file to keep" path (worldFiles world)
        when (name `Map.member` worldKept world) (Left "the name keeps a file")
        Right world {worldKept = Map.insert name file (worldKept world)},
      contentsUnder = \name -> reading $ \world -> Right ((`Map.lookup` worldContents world) =<< Map.lookup name (worldKept world)),
      keptFile = \name path -> reading $ \world -> Right $ case Map.lookup name (worldKept world) of
        Nothing -> KeepsNothing
        kept
          | kept == Map.lookup path (worldFiles world) -> KeepsSameFile
          | otherwise -> KeepsAnother,
      returnFile = \name path -> writing $ \world -> do
        file <- known "no file to return" name (worldKept world)
        when (Map.lookup path (worldFiles world) == Just file) (Left "the file is at its path")
        inFolders path world
        Right world {worldFiles = Map.insert path file (worldFiles world), worldKept = Map.delete name (worldKept world)},
      dropKept = \name -> writing $ \world ->
        world {worldKept = Map.delete name (worldKept world)} <$ known "no name to drop" name (worldKept world),
      valueAt = \place -> reading (Right . Map.lookup place . registryValues . worldRegistry),
      setValue = \place value -> writing $ \world -> do
        let registry = worldRegistry world
        unless (placeKey place `Set.member` registryKeys registry) (Left "no key to set a value in")
        when (isNothing value) (void (known "no value to remove" place (registryValues registry)))
        Right world {worldRegistry = registry {registryValues = Map.alter (const value) place (registryValues registry)}},
      variablesNow = pure worldVariables,
      flushRegistry = writing $ \world -> Right world {worldFlushed = worldRegistry world},
      containerThere = \container -> reading $ \world -> case container of
        FolderContainer path | path `Map.member` worldFiles world -> Left "a file is where the folder would be"
        _ -> Right (isThere container world),
      makeContainer = \container -> writing $ \world -> do
        when (isThere container world) (Left "it is there already")
        unless (all (`isThere` world) (outside container)) (Left "nothing to make it in")
        Right (withContainers (Set.insert container) world),
      removeIfEmpty = \container -> writing $ \world -> do
        let full = container `Set.member` occupied world
        when (not full && container `Set.member` worldInUse world) (Left "a program works in it")
        Right (if full then world else withContainers (Set.delete container) world),
      writeState = \state -> writing $ \world -> Right world {worldRecord = state},
      announce = \areas -> void . runExceptT . writing $ \world -> Right world {worldTold = worldTold world <> areas}
    }

-- | The variables that are set on such a PC.
worldVariables :: Variables
worldVariables = Map.singleton (AnyCase "X") "C:\\x"

known :: (Ord key) => Text -> key -> Map key value -> Either Text value
known refusal key = maybe (Left refusal) Right . Map.lookup key

contentsAt :: ProfilePath -> World -> Maybe ContentHash
contentsAt path world = (`Map.lookup` worldContents world) =<< Map.lookup path (worldFiles world)

inFolders :: ProfilePath -> World -> Either Text ()
inFolders path world = do
  when (path `Set.member` worldFolders world) (Left "a folder is where the file would be")
  unless (all (`Set.member` worldFolders world) (foldersAbove path)) (Left "no folder to put a file in")

-- | Put a new file at a path.
newFile :: (Int -> FileId) -> ProfilePath -> ContentHash -> World -> Either Text World
newFile maker path contents world = do
  inFolders path world
  let file = maker (Map.size (worldContents world))
  Right world {worldFiles = Map.insert path file (worldFiles world), worldContents = Map.insert file contents (worldContents world)}

containers :: World -> Set Container
containers world = Set.map FolderContainer (worldFolders world) <> Set.map KeyContainer (registryKeys (worldRegistry world))

isThere :: Container -> World -> Bool
isThere container = Set.member container . containers

-- | What a key or folder is in, the outermost first.
outside :: Container -> [Container]
outside container = case container of
  FolderContainer path -> map FolderContainer (foldersAbove path)
  KeyContainer key -> map KeyContainer (filter (/= key) (enclosingKeys key))

-- | The keys and folders that have something in them.
occupied :: World -> Set Container
occupied world = foldMap (Set.fromList . outside) (containers world) <> foldMap (Set.fromList . itemContainers) items
  where
    items = map FileItem (Map.keys (worldFiles world)) <> map ValueItem (Map.keys (registryValues (worldRegistry world)))

withContainers :: (Set Container -> Set Container) -> World -> World
withContainers change world =
  world
    { worldFolders = Set.fromList [path | FolderContainer path <- after],
      worldRegistry = (worldRegistry world) {registryKeys = Set.fromList [key | KeyContainer key <- after]}
    }
  where
    after = Set.toList (change (containers world))

-- ---------------------------------------------------------------------------
-- Runs
-- ---------------------------------------------------------------------------

-- | What a run came to: 'Nothing' where it was stopped.
runOn :: Trouble -> World -> OnWorld a -> (Maybe a, World)
runOn trouble world action = case runState (runExceptT action) world {worldTrouble = trouble} of
  (result, after) -> (either (\Stopped -> Nothing) Just result, after {worldTrouble = NoTrouble})

afterRun :: World -> OnWorld a -> World
afterRun world = snd . runOn NoTrouble world

-- | What a run leaves where it is stopped before each of its writes.
stoppedRuns :: World -> OnWorld a -> [World]
stoppedRuns world action = map snd (takeWhile (isNothing . fst) [runOn (StopAfter n) world action | n <- [0 ..]])

-- | What a run leaves where it is stopped before the write that says its change
-- is made.
lastStop :: World -> OnWorld a -> World
lastStop world = foldl' (\_ stopped -> stopped) world . filter (isJust . Pc.statePending . worldRecord) . stoppedRuns world

-- | Take back what a stopped run left, as every run does first.
recover :: OnWorld ()
recover = do
  state <- gets worldRecord
  for_ (Pc.statePending state) (undoChange worldMachine state)

-- | Why a run changed nothing, or what became of the change.
type Ended = Either [(Item, LeftBecause)] Outcome

switchTo :: HandChanges -> Plan ContentHash -> OnWorld Ended
switchTo hand plan = do
  recover
  state <- gets worldRecord
  comparison <- compareNow worldMachine hand state plan
  let number = GenerationNumber (Pc.stateRun state + 1)
      made = Pc.stateGenerations state <> [GenerationMade number (EpochSeconds 0)]
  if null (comparedLeft comparison)
    then Right <$> applyChange worldMachine state (Next comparison (Just number) made)
    else pure (Left (comparedLeft comparison))

-- | Give back all that is held, but for what somebody else changed.
removeAll :: HandChanges -> OnWorld Ended
removeAll hand = do
  recover
  state <- gets worldRecord
  comparison <- compareNow worldMachine hand state (Plan [])
  Right <$> applyChange worldMachine state (Next comparison Nothing [])

-- ---------------------------------------------------------------------------
-- What a run is held to
-- ---------------------------------------------------------------------------

-- | A PC as its user finds it, and what nova-nix records of it.  A file that
-- nova-nix wrote again is the same one.
data View = View
  { viewFiles :: !(Map ProfilePath (Maybe FileId, ContentHash)),
    viewKept :: !(Map KeptName FileId),
    viewFolders :: !(Set ProfilePath),
    viewRegistry :: !Registry,
    viewRecord :: !Pc.State
  }
  deriving (Eq, Show)

viewOf :: World -> View
viewOf world =
  View
    { viewFiles = Map.mapMaybe (\file -> (,) (usersOwn file) <$> Map.lookup file (worldContents world)) (worldFiles world),
      viewKept = worldKept world,
      viewFolders = worldFolders world,
      viewRegistry = worldRegistry world,
      viewRecord = (worldRecord world) {Pc.stateRun = 0}
    }
  where
    usersOwn file = case file of
      NovaNix _ -> Nothing
      _ -> Just file

-- | All of a view but an item, the keys and folders it is in, and the record.
besides :: Item -> View -> (Map ProfilePath (Maybe FileId, ContentHash), Set ProfilePath, Registry)
besides item view = case item of
  FileItem path -> (Map.delete path (viewFiles view), viewFolders view `Set.difference` Set.fromList (foldersAbove path), registry)
  ValueItem place -> (viewFiles view, viewFolders view, without place)
  EntryItem _ -> (viewFiles view, viewFolders view, without pathPlace)
  where
    registry = viewRegistry view
    without place =
      Registry
        (registryKeys registry `Set.difference` Set.fromList (enclosingKeys (placeKey place)))
        (Map.delete place (registryValues registry))

valueIn :: RegistryPlace -> World -> Maybe RegistryValue
valueIn place = Map.lookup place . registryValues . worldRegistry

pathTextOf :: World -> Text
pathTextOf world = fromMaybe "" (valueText =<< valueIn pathPlace world)

-- | Whether a PC has what a plan asks for.
follows :: Plan ContentHash -> World -> Bool
follows plan world = all has (planSettings plan)
  where
    has setting = case setting of
      FileSetting path contents -> contentsAt path world == Just contents
      ValueSetting place value _ -> valueIn place world == Just value
      EntrySetting entry -> hasEntry worldVariables entry (pathTextOf world)
      PackageSetting wanted -> hasEntry worldVariables (packageEntry wanted) (pathTextOf world)

-- | A PC without the empty keys and folders that its record still has for a
-- later run to remove.
tidied :: World -> World
tidied world = foldl' without world {worldRecord = state {Pc.stateMade = Pc.stateMade state `Set.difference` waiting}} (Set.toDescList waiting)
  where
    state = worldRecord world
    waiting = leftBehind state
    without left container
      | container `Set.member` occupied left = left
      | otherwise = withContainers (Set.delete container) left

-- | The names that keep a file nothing records.
unrecorded :: World -> Set KeptName
unrecorded world = Map.keysSet (worldKept world) `Set.difference` Set.fromList recorded
  where
    recorded = [name | HeldFile (OriginalKept name _) _ <- Map.elems (heldFiles (Pc.stateHeld (worldRecord world)))]

-- ---------------------------------------------------------------------------
-- Properties
-- ---------------------------------------------------------------------------

-- | A PC that a plan is in force on, and the next plan.
genUnderPlan :: QC.Gen (World, Plan ContentHash)
genUnderPlan = do
  world <- genWorld
  first <- genPlan
  (,) (afterRun world (switchTo LeaveHandChanges first)) <$> genPlan

-- | A change that is stopped before one of its writes is taken back whole by
-- the next run, whether or not the registry lost what was not flushed, and
-- also where that run is itself stopped before one of its writes, or one of
-- its effects fails.  The last stop is as programs are told, and by then the
-- change is made.
stoppedAnywhere :: QC.Property
stoppedAnywhere = QC.forAll genUnderPlan $ \(old, plan) -> QC.forAll (QC.chooseInt (0, mostEffects)) $ \n ->
  let done = afterRun old (switchTo LeaveHandChanges plan)
      leads world stopped =
        (viewOf (tidied (afterRun (snd (runOn (FailOnceAfter n) stopped recover)) recover)) QC.=== viewOf world)
          : [ viewOf (afterRun left recover) QC.=== viewOf world
            | begun <- [stopped, poweredOff stopped],
              left <- begun : stoppedRuns begun recover
            ]
   in QC.conjoin $ case reverse (stoppedRuns old (switchTo LeaveHandChanges plan)) of
        [] -> [viewOf done QC.=== viewOf old]
        telling : earlier -> leads done telling <> concatMap (leads old) earlier

-- | A PC that lost what the registry had not flushed.
poweredOff :: World -> World
poweredOff world = world {worldRegistry = worldFlushed world}

-- | Where an effect fails, the PC is as it was, or the change was done.  Where
-- every later effect fails too, the next run takes the change back.
failingAnywhere :: QC.Property
failingAnywhere = QC.forAll genUnderPlan $ \(old, plan) -> QC.forAll (QC.chooseInt (0, mostEffects)) $ \n ->
  let new = afterRun old (switchTo LeaveHandChanges plan)
      switched ended = case ended of
        Just (Right Changed {}) -> new
        _ -> old
      (once, afterOnce) = runOn (FailOnceAfter n) old (switchTo LeaveHandChanges plan)
      (always, afterAll) = runOn (FailAllAfter n) old (switchTo LeaveHandChanges plan)
   in viewOf (tidied afterOnce)
        QC.=== viewOf (switched once)
        QC..&&. viewOf (tidied (afterRun afterAll recover))
          QC.=== viewOf (switched always)

-- | As many effects as a run on the largest of these plans has, and a few
-- more.
mostEffects :: Int
mostEffects = 70

-- | Whatever plans were in force, one after another, removing gives back every
-- file, value, type and byte that was there, and a plan in force has nothing
-- left to change.
removedWhole :: QC.Property
removedWhole = QC.forAll genWorld $ \world -> QC.forAll (QC.resize 4 (QC.listOf genPlan)) $ \plans ->
  let steps = scanl switched (world, QC.property True) plans
      switched (before, _) plan = case runOn NoTrouble before (switchTo LeaveHandChanges plan) of
        (Just (Right Changed {}), after) -> (after, inForce plan after)
        (ended, after) -> (after, QC.counterexample (show ended) (viewOf after QC.=== viewOf before))
      inForce plan after =
        QC.counterexample (show (viewOf after)) (follows plan after)
          QC..&&. fmap comparedSteps (fst (runOn NoTrouble after (compared plan)))
            QC.=== Just []
      compared plan = do
        state <- gets worldRecord
        compareNow worldMachine LeaveHandChanges state plan
   in QC.conjoin (map snd steps)
        QC..&&. viewOf (afterRun (foldl' (\_ (after, _) -> after) world steps) (removeAll LeaveHandChanges))
          QC.=== viewOf world

-- | What somebody else does to one item.
data Meddling
  = EditsFile !ProfilePath !ContentHash
  | ReplacesFile !ProfilePath !ContentHash
  | DeletesFile !ProfilePath
  | SetsValue !RegistryPlace !RegistryValue
  | DeletesValue !RegistryPlace
  | AddsEntry !PathEntry
  | TakesOutEntry !PathEntry
  | -- | As .NET does it: as a @REG_SZ@, with the values of its variables.
    WritesPathAgain
  deriving (Show)

meddledItem :: Meddling -> Item
meddledItem meddling = case meddling of
  EditsFile path _ -> FileItem path
  ReplacesFile path _ -> FileItem path
  DeletesFile path -> FileItem path
  SetsValue place _ -> ValueItem place
  DeletesValue place -> ValueItem place
  AddsEntry entry -> EntryItem entry
  TakesOutEntry entry -> EntryItem entry
  WritesPathAgain -> ValueItem pathPlace

-- | A PC after somebody else's change, where there is something to change.
-- They write a @PATH@ with no NUL at its end, as nova-nix never does, so that
-- the bytes say who wrote it last.
meddled :: Meddling -> World -> World
meddled meddling world = case meddling of
  EditsFile path contents -> case Map.lookup path (worldFiles world) of
    Just file -> world {worldContents = Map.insert file contents (worldContents world)}
    Nothing -> world
  ReplacesFile path contents -> fromRight world (newFile SomebodyElses path contents world)
  DeletesFile path -> world {worldFiles = Map.delete path (worldFiles world)}
  SetsValue place value -> withValue place value
  DeletesValue place -> world {worldRegistry = registry {registryValues = Map.delete place (registryValues registry)}}
  AddsEntry entry -> withPath id (addEntry entry)
  TakesOutEntry entry -> withPath id (removeEntry worldVariables entry)
  WritesPathAgain -> withPath (const (textValue "")) (entryText . withVariables worldVariables . recordedEntry)
  where
    withPath typed change = case valueIn pathPlace world of
      Just now | Just text <- valueText now -> withValue pathPlace (unterminated (withText (change text) (typed now)))
      _ -> world
    withValue place value
      | placeKey place `Set.member` registryKeys registry = world {worldRegistry = registry {registryValues = Map.insert place value (registryValues registry)}}
      | otherwise = world
    registry = worldRegistry world
    unterminated value = value {valueBytes = BS.dropEnd nulBytes (valueBytes value)}
    nulBytes = 2

-- | What somebody else changes after a run was stopped stays as they left it.
-- The rest is taken back, or stays where no change is under way: before the
-- record of one, and after the record that says it is made.  No file of the
-- user's is lost or kept under a name that nothing records, and what was there
-- first is still given back.
meddledAnywhere :: QC.Property
meddledAnywhere = QC.forAll genUnderPlan $ \(old, plan) -> QC.forAll genMeddling $ \meddling ->
  let new = afterRun old (switchTo LeaveHandChanges plan)
      rest = besides (meddledItem meddling) . viewOf
      removed world = afterRun world (removeAll ReplaceHandChanges)
      current = Pc.stateCurrent . worldRecord
      check stopped =
        let world = meddled meddling stopped
            recovered = afterRun world recover
            (before, after)
              | isJust (Pc.statePending (worldRecord stopped)) = (old, new)
              | current stopped == current new = (new, new)
              | otherwise = (old, old)
         in QC.counterexample (show (viewOf world) <> "\n" <> show (viewOf recovered)) $
              QC.conjoin
                [ QC.counterexample "the rest" (rest recovered QC.=== rest before),
                  QC.counterexample "what was there first" (rest (removed recovered) QC.=== rest (removed old)),
                  QC.counterexample "the item" (staysChanged meddling (before, after) world recovered),
                  QC.counterexample "a name nothing records" (unrecorded recovered QC.=== Set.empty),
                  QC.counterexample "a file is lost" (usersFiles world QC.=== usersFiles recovered),
                  QC.counterexample "a change is under way" (isNothing (Pc.statePending (worldRecord recovered)))
                ]
   in QC.conjoin (map check (stoppedRuns old (switchTo LeaveHandChanges plan)))

-- | The user's first files that a name still leads to.
usersFiles :: World -> Set FileId
usersFiles world = Set.fromList [file | file@(UsersOwn _) <- Map.elems (worldFiles world) <> Map.elems (worldKept world)]

-- | Whether an item is as somebody else left it, unless that is also a state
-- of it before or after the change, given the PC in both, as they left it and
-- as it is.
staysChanged :: Meddling -> (World, World) -> World -> World -> Bool
staysChanged meddling (old, new) left now = case meddledItem meddling of
  FileItem path -> stays (contentsAt path)
  ValueItem place | place /= pathPlace -> stays (valueIn place)
  -- A PATH that already has the entries it is to have keeps its very bytes,
  -- and every other one keeps its type.
  _ ->
    foldersOf now == wanted
      && (foldersOf left /= wanted || valueIn pathPlace now == valueIn pathPlace left)
      && and ((==) <$> typeIn now <*> typeIn left)
  where
    -- An entry that somebody took out stays out, unless the change took it out
    -- as well.
    wanted = case meddling of
      AddsEntry entry | folder entry `Set.member` foldersOf left -> Set.insert (folder entry) (foldersOf old)
      TakesOutEntry entry | folder entry `Set.notMember` foldersOf left, folder entry `Set.member` foldersOf new -> Set.delete (folder entry) (foldersOf old)
      _ -> foldersOf old
    stays :: (Eq a) => (World -> a) -> Bool
    stays look = look now == look left || look left `elem` [look old, look new]
    typeIn = fmap valueType . valueIn pathPlace
    folder = withVariables worldVariables
    foldersOf = Set.fromList . map (folder . recordedEntry) . filter (not . T.null) . T.splitOn ";" . pathTextOf

-- | A dry run writes nothing, and what it says is what the command then does,
-- with and without @--force@.
foretold :: QC.Property
foretold = QC.forAll genAsked $ \(world, asked) ->
  QC.conjoin [foretells world asked hand | hand <- [LeaveHandChanges, ReplaceHandChanges]]

foretells :: World -> Asked -> HandChanges -> QC.Property
foretells world asked hand =
  QC.counterexample (show (hand, dryRun, command)) . QC.conjoin $
    QC.counterexample "the dry run changes something" (unsaid looked QC.=== unsaid world)
      : QC.counterexample "the dry run writes" (isJust (fst (runOn (StopAfter 0) world (asks asked hand DryRun worldSession))))
      : foreseen
  where
    (dryRun@(foretoldEnd, told), looked) = commanded world (asks asked hand DryRun)
    (command@(ended, said), left) = commanded world (asks asked hand MakeChanges)
    failure = either T.lines (const []) ended
    foreseen
      | isJust (Pc.statePending (worldRecord world)) =
          [ take 1 said QC.=== ["a run was stopped before it was done, and is taken back first"],
            map (T.isPrefixOf "a run was stopped before it was done; ") (take 1 told) QC.=== [True],
            QC.counterexample "taken back and not named" (filter ((`notElem` told) . ("  " <>) . itemText) (changedItems world (afterRun world recover)) QC.=== [])
          ]
      -- There is no such generation.
      | isLeft foretoldEnd = [ended QC.=== foretoldEnd]
      | Removes <- asked = [reasons told QC.=== reasons failure, isLeft ended QC.=== not (null (reasons told)), made]
      | not (null (reasons told)) = [reasons told QC.=== reasons failure, QC.counterexample "refused" (unsaid left QC.=== unsaid world)]
      -- A package that is not there yet can still be refused.
      | isLeft ended = [QC.counterexample "refused, and not foretold" (not (null (lacked "the store lacks " told))), stepsIn said QC.=== []]
      | otherwise = [lacked "the store lacks " told QC.=== lacked "fetching or building what the store lacks: " said, made]
    made =
      QC.conjoin
        [ stepsIn told QC.=== stepsIn said,
          length (ofKinds ["file"] told) QC.=== length [() | FileItem _ <- changedItems world left],
          length (ofKinds ["variable", "registry"] told) QC.=== length [() | ValueItem _ <- changedItems world left],
          null (ofKinds ["path", "package"] told) QC.=== (valueIn pathPlace world == valueIn pathPlace left)
        ]
    unsaid pc = pc {worldSaid = []}
    reasons = filter ("  " `T.isPrefixOf`)
    stepsIn = ofKinds ["file", "variable", "registry", "path", "package"]
    ofKinds kinds = filter (\line -> any (\kind -> (kind <> " ") `T.isPrefixOf` line) kinds)
    lacked before = map (T.takeWhile (/= ';')) . mapMaybe (T.stripPrefix before)

-- | The files and the values beside the @PATH@ that differ between two PCs.
changedItems :: World -> World -> [Item]
changedItems before after =
  [FileItem path | path <- Map.keys (worldFiles before <> worldFiles after), contentsAt path before /= contentsAt path after]
    <> [ValueItem place | place <- Map.keys (valuesOf before <> valuesOf after), place /= pathPlace, valueIn place before /= valueIn place after]
  where
    valuesOf = registryValues . worldRegistry

-- ---------------------------------------------------------------------------
-- PCs, plans and changes
-- ---------------------------------------------------------------------------

-- | A PC on which up to three switches were made, and a command for it.  At
-- times somebody else has changed something since, the store has lost its
-- packages, or the last command was stopped in its change.
genAsked :: QC.Gen (World, Asked)
genAsked = do
  plans <- QC.chooseInt (0, 3) >>= (`QC.vectorOf` genSettings)
  set <- foldl' (\pc plan -> snd (commanded pc (asks (Switches plan) LeaveHandChanges MakeChanges))) <$> genWorld <*> pure plans
  meddling <- QC.oneof [pure id, meddled <$> genMeddling]
  store <- QC.elements [worldStore set, Set.empty]
  interrupted <- genCommand
  let whole = meddling set {worldStore = store}
      stops = filter (isJust . Pc.statePending . worldRecord) (stoppedRuns whole (asks interrupted LeaveHandChanges MakeChanges worldSession))
  (,) <$> QC.frequency ((3, pure whole) : [(1, QC.elements stops) | not (null stops)]) <*> genCommand

genCommand :: QC.Gen Asked
genCommand = QC.oneof [Switches <$> genSettings, RollsBack <$> QC.elements (Nothing : map (Just . GenerationNumber) [1 .. 3]), pure Removes]

-- | Settings with packages, at times some that do not build or cannot stand
-- together.
genSettings :: QC.Gen (Plan ByteString)
genSettings = do
  plan <- genPlanOf genBytes
  packages <- QC.frequency [(4, QC.sublistOf [package "a" "cmake", package "b" "ninja"]), (1, QC.sublistOf [package "a" "cmake", package "c" "another", package "d" "bare", package "f" "broken"])]
  pure (Plan (planSettings plan <> map PackageSetting packages))

genWorld :: QC.Gen World
genWorld = do
  paths <- genPaths
  contents <- traverse (const genContents) paths
  folders <- if recordedPath "d" `elem` paths then pure [] else QC.sublistOf (map recordedPath ["d", "d\\e", "f"])
  values <- QC.sublistOf places >>= traverse (\place -> (,) place <$> genValue)
  path <- QC.oneof [pure Nothing, Just <$> genPathValue]
  keys <- QC.sublistOf (map placeKey (pathPlace : places))
  let set = Map.fromList (values <> [(pathPlace, value) | Just value <- [path]])
      registry = Registry (Set.fromList (concatMap enclosingKeys (keys <> map placeKey (Map.keys set)))) set
  pure (worldOf (zip paths contents) folders registry)

-- | A PC with these files, folders and values, on which nova-nix holds
-- nothing.
worldOf :: [(ProfilePath, ContentHash)] -> [ProfilePath] -> Registry -> World
worldOf files folders registry =
  World
    { worldFiles = Map.fromList [(path, file) | (file, (path, _)) <- numbered],
      worldKept = Map.empty,
      worldContents = Map.fromList [(file, contents) | (file, (_, contents)) <- numbered],
      worldFolders = Set.fromList (concatMap (foldersAbove . fst) files <> concatMap (\folder -> folder : foldersAbove folder) folders),
      worldRegistry = registry,
      worldFlushed = registry,
      worldRecord = emptyState,
      worldInUse = Set.empty,
      worldTold = [],
      worldPlans = Map.empty,
      worldStore = Set.fromList [StorePath (T.replicate 32 "b") "ninja"],
      worldKeeps = Map.empty,
      worldSaid = [],
      worldTrouble = NoTrouble
    }
  where
    numbered = zip (map UsersOwn [0 ..]) files

genPlan :: QC.Gen (Plan ContentHash)
genPlan = genPlanOf genContents

-- | A plan without packages, given what its files' contents are.
genPlanOf :: QC.Gen file -> QC.Gen (Plan file)
genPlanOf genFile = do
  files <- genPaths >>= traverse (\path -> FileSetting path <$> genFile)
  values <- QC.sublistOf places >>= traverse (\place -> (\value -> ValueSetting place value noAbout) <$> genValue)
  entries <- QC.sublistOf (map recordedEntry ["C:\\a", "%X%\\c", "C:\\x\\c", "E:\\e"]) >>= QC.shuffle
  Plan <$> QC.shuffle (files <> values <> map EntrySetting entries)

genMeddling :: QC.Gen Meddling
genMeddling =
  QC.oneof
    [ EditsFile <$> genPath <*> genOthers,
      ReplacesFile <$> genPath <*> genOthers,
      DeletesFile <$> genPath,
      SetsValue <$> QC.elements places <*> QC.oneof [genValue, pure (textValue "somebody else's")],
      DeletesValue <$> QC.elements places,
      pure (AddsEntry (recordedEntry "Z:\\z")),
      TakesOutEntry . recordedEntry <$> QC.elements ["C:\\a", "%X%\\c", "D:\\d", "E:\\e"],
      pure WritesPathAgain
    ]
  where
    genPath = QC.elements manyPaths
    genOthers = QC.oneof [genContents, pure (ContentHash "somebody else's")]

-- | Paths of files none of which is inside another: at times one is where the
-- others have a folder.
genPaths :: QC.Gen [ProfilePath]
genPaths = QC.frequency [(8, QC.sublistOf manyPaths), (1, pure [recordedPath "d"])]

manyPaths :: [ProfilePath]
manyPaths = map recordedPath ["a", "d\\b", "d\\e\\c"]

places :: [RegistryPlace]
places = mapMaybe (uncurry recordedPlace) [("HKCU\\Software\\A", "x"), ("HKCU\\Software\\A\\B", ""), ("HKCU\\Environment", "EDITOR")]

genContents :: QC.Gen ContentHash
genContents = contentHash <$> genBytes

genBytes :: QC.Gen ByteString
genBytes = QC.elements ["1", "2", "3"]

genValue :: QC.Gen RegistryValue
genValue = QC.elements [textValue "1", expandingValue "1", dwordValue 1, RegistryValue 1 "odd"]

-- | A @PATH@ of either type, with or without a NUL at its end, and at times a
-- value that is none.
genPathValue :: QC.Gen RegistryValue
genPathValue = do
  text <- T.intercalate ";" <$> QC.resize 4 (QC.listOf (QC.elements ["", "C:\\a", "c:\\A\\", "%X%\\c", "C:\\x\\c", "D:\\d"]))
  QC.frequency
    [ (4, pure (expandingValue text)),
      (4, pure (textValue text)),
      (1, pure (RegistryValue 2 "D\0:\0\\\0d\0")),
      (1, pure (dwordValue 1))
    ]
