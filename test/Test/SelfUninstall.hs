{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self uninstall@: the plans and their words
-- ("Nix.Cli.Self.Windows.Plan"), the order they are carried out in
-- ("Nix.Cli.Self.Run") and the way to administrator rights over a model of a
-- machine, and on Windows the steps
-- themselves ("Nix.Cli.Self.Windows") on a folder and a registry key of the
-- test's own.
module Test.SelfUninstall
  ( testSelfUninstall,
    testSelfUninstallIO,
    selfRemovingChildFlag,
    selfRemovingChild,
    selfDeletedSlowly,
  )
where

import Data.Either (fromRight)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (makeVersion)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Self.Elevate (Again (..), RelayRefusal (..), againArguments, readRelay, relayLine, relayRefusal)
import Nix.Cli.Self.Plan (Confirmation (..), Consent (..), Console (..), EveryUser (..), Input (..), agreed, everyUserOf, givenBackText, noRightsText, stoppedWith, waitsForEnter)
import Nix.Cli.Self.Run (Course (..), Elevation (..), Ended (..), Machine (..), Prompted (..), Rights (..), courseOf, elevate, holdUnchanged, runSteps)
import Nix.Cli.Self.Windows.InstallPlan (Scope (..))
import Nix.Cli.Self.Windows.Plan
  ( Audience (..),
    Folder (..),
    Found (..),
    Kept (..),
    PathFound (..),
    Place (..),
    Plan,
    ProgramAt (..),
    Refusal (..),
    SettingsFound (..),
    Step (..),
    StoreFate (..),
    StoreFound (..),
    UserFolders (..),
    binPathEntry,
    describeStep,
    emptiedFolders,
    finishedLines,
    insideFolder,
    linkHop,
    offDriveFolders,
    otherAccountText,
    pathEntriesIn,
    pathWithout,
    planChanges,
    planNotes,
    planPreviewNotes,
    planSteps,
    profilePathEntry,
    questionLines,
    refusalText,
    refusedLines,
    uninstallPlan,
    unreadChanges,
    userFolders,
  )
import Nix.Daemon.BuildAccounts (Described (..))
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (Variables)
import Nix.Profile.Generation (Changes (..))
import System.Exit (ExitCode (..), exitWith)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC
#if defined(mingw32_HOST_OS)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay, throwTo, tryPutMVar)
import Control.Exception (AsyncException (..), IOException, bracket, bracket_, finally, try)
import Control.Monad (mfilter, unless, void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust, mapMaybe)
import Nix.Cli.Exchange (everyUserFolder, oneUserFolder)
import Nix.Cli.Self.Windows (DaemonService (..), Places (..), accountOf, installAt, listedProfiles, machineAt, userPathVariables)
import Nix.Daemon.ServiceInstall (serviceCommandLine)
import Nix.Pc (Session (..), giveBack, switchTo)
import Nix.Pc.Compare (HandChanges (..))
import Nix.Pc.Packages (Supply (..))
import qualified Nix.Pc.Plan as Pc
import Nix.Pc.ProfilePath (recordedPath)
import Nix.Pc.Registry (dwordValue, expandingValue, recordedPlace, textValue)
import qualified Nix.Pc.Run as PcRun
import Nix.Pc.Windows (PcPlaces (..), recordFileLimit, withPcSession)
import Nix.Store.Access (sidFromText, sidText)
import Nix.Store.Path (windowsStoreDir)
import Nix.Pc.Win32 (Hive (..), keyThere, makeKey, readValue, removeKeyTree, writeValue)
import qualified System.Directory as Dir
import System.Environment (getEnv, getExecutablePath, lookupEnv, setEnv, unsetEnv)
import System.FileLock (SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import qualified System.Process as Proc
import System.Win32.File (closeHandle, createFile, fILE_FLAG_BACKUP_SEMANTICS, fILE_SHARE_NONE, fILE_SHARE_READ, gENERIC_READ, oPEN_EXISTING)
import System.Win32.Types (HANDLE)
import Test.Harness (forceRemoveIfExists)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

root, store, profileEntry, binEntry :: Text
root = "C:\\Users\\u\\AppData\\Local\\Programs\\nova-nix"
store = "C:\\nix\\store"
profileEntry = profilePathEntry
binEntry = binPathEntry (T.unpack root)

-- | An install as the script leaves it.
installed :: Found
installed =
  Found
    { foundRoot = T.unpack root,
      foundOwn = HoldsInstall,
      foundOtherInstall = False,
      foundRights = RightsHeld,
      foundService = Right (Described [] []),
      foundStoreDir = T.unpack store,
      foundStore = StoreThere,
      foundPath = PathEntries [profileEntry, binEntry],
      foundListed = Just (T.unpack root),
      foundSettings = NoSettings,
      foundProgram = FromElsewhere,
      foundOthers = []
    }

-- | A machine with nothing of nova-nix.
bare :: Found
bare = installed {foundOwn = NoFolder, foundStore = NoStoreRoot, foundPath = PathEntries [], foundListed = Nothing}

-- | An install for every user as the script leaves it.
shared :: Found
shared = installed {foundService = Right (Described ["stopping the service nova-nix", "deleting the service nova-nix"] [])}

takeDown :: Step
takeDown = TakeDownService

stepsOf :: Audience -> StoreFate -> Found -> Either [Refusal] [Step]
stepsOf audience fate found = either (Left . NE.toList) (Right . planSteps) (uninstallPlan audience fate found)

programSteps :: [Step]
programSteps = programStepsFor OneUser

programStepsFor :: Audience -> [Step]
programStepsFor audience =
  [ EditPath audience (profileEntry :| [binEntry]),
    RemoveFiles (T.unpack root),
    UnlistApp,
    RemoveProgram (T.unpack root)
  ]

storeSteps :: [Step]
storeSteps = [RemoveStoreTree (T.unpack store), RemoveUserState]

plans :: [(Text, StoreFate, Found, Either [Refusal] [Step])]
plans =
  [ ("an install", KeepStore, installed, Right programSteps),
    ("an install and its store", RemoveStore, installed, Right (storeSteps <> programSteps)),
    ("nothing", KeepStore, bare, Right []),
    ("a store with nothing else", RemoveStore, bare {foundStore = StoreThere}, Right storeSteps),
    ("a root with no store", RemoveStore, bare {foundStore = RootWithoutStore}, Right storeSteps),
    ("what an uninstall cut short at its end leaves", KeepStore, bare {foundOwn = EmptyFolder}, Right [RemoveProgram (T.unpack root)]),
    ("an entry for another folder stays", KeepStore, installed {foundListed = Just "D:\\nova-nix"}, Right [EditPath OneUser (profileEntry :| [binEntry]), RemoveFiles (T.unpack root), RemoveProgram (T.unpack root)]),
    ("an entry spelt another way is this one", KeepStore, installed {foundListed = Just "c:/users/U/appdata/local/programs/NOVA-NIX/"}, Right programSteps),
    ("a folder of something else", KeepStore, installed {foundOwn = HoldsSomethingElse}, Left [NotAnInstall (T.unpack root)]),
    ("settings held", KeepStore, installed {foundSettings = HoldsSettings []}, Right (GiveSettingsBack : programSteps)),
    ("settings held, and the store to go", RemoveStore, installed {foundSettings = HoldsSettings []}, Right (GiveSettingsBack : storeSteps <> programSteps)),
    ("settings held and nothing installed", KeepStore, bare {foundSettings = HoldsSettings []}, Right [GiveSettingsBack]),
    ("settings that cannot be given back", KeepStore, installed {foundSettings = SettingsRefused "why"}, Left [SettingsNotGivenBack "why"]),
    ("the same with nothing installed", KeepStore, bare {foundSettings = SettingsRefused "why"}, Left [SettingsNotGivenBack "why"]),
    ("settings unread", KeepStore, installed {foundSettings = SettingsUnread "why"}, Left [SettingsUnknown "why"]),
    ("settings unread and nothing installed", KeepStore, bare {foundSettings = SettingsUnread "why"}, Right []),
    ("a store of another's", RemoveStore, installed {foundStore = StoreNotOurs "why"}, Left [StoreUntrusted "why"]),
    ("a store of another's that is kept", KeepStore, installed {foundStore = StoreNotOurs "why"}, Right programSteps),
    ("an install for every user alone", KeepStore, bare {foundOtherInstall = True}, Left [InstalledForEveryUser]),
    ("an install for every user beside one for this user", KeepStore, installed {foundOtherInstall = True}, Right programSteps),
    ("the store of an install for every user", RemoveStore, installed {foundOtherInstall = True}, Left [InstalledForEveryUser]),
    ("a program in the store that is to go", RemoveStore, installed {foundProgram = FromStore (Just "C:\\p.exe")}, Left [RunsFromStore OneUser (Just "C:\\p.exe")]),
    ("a program in the store that stays", KeepStore, installed {foundProgram = FromStore Nothing}, Right programSteps),
    ("a drive's root", KeepStore, installed {foundRoot = "D:\\", foundListed = Nothing, foundPath = PathEntries []}, Left [NotAnInstall "D:\\"]),
    ("a Path that is no text", KeepStore, installed {foundPath = PathNoText}, Right [RemoveFiles (T.unpack root), UnlistApp, RemoveProgram (T.unpack root)]),
    ( "every reason at once",
      RemoveStore,
      installed {foundOwn = HoldsSomethingElse, foundSettings = SettingsRefused "why", foundStore = StoreNotOurs "why", foundOtherInstall = True},
      Left [InstalledForEveryUser, NotAnInstall (T.unpack root), SettingsNotGivenBack "why", StoreUntrusted "why"]
    )
  ]

everyUserPlans :: [(Text, StoreFate, Found, Either [Refusal] [Step])]
everyUserPlans =
  [ ("an install", KeepStore, shared, Right (takeDown : programStepsFor EveryUser)),
    ("an install and its store", RemoveStore, shared, Right (takeDown : storeSteps <> programStepsFor EveryUser)),
    ("settings held", KeepStore, shared {foundSettings = HoldsSettings []}, Right (GiveSettingsBack : takeDown : programStepsFor EveryUser)),
    ("a service whose program is gone", KeepStore, bare {foundService = foundService shared}, Right [takeDown]),
    ("what is left once the service is gone", KeepStore, installed, Right (programStepsFor EveryUser)),
    ("nothing", KeepStore, bare, Right []),
    ("a service that is not the install's", RemoveStore, installed {foundService = Left "why"}, Left [ServiceStays "why"]),
    ("an install for one user alone", KeepStore, bare {foundOtherInstall = True, foundStore = StoreThere}, Left [NoInstallForEveryUser]),
    ("the store of an install for one user alone", RemoveStore, bare {foundOtherInstall = True, foundStore = StoreThere}, Left [NoInstallForEveryUser]),
    ("one for this user beside it", RemoveStore, shared {foundOtherInstall = True}, Right (takeDown : storeSteps <> programStepsFor EveryUser)),
    ("a program in the store that is to go", RemoveStore, shared {foundProgram = FromStore Nothing}, Left [RunsFromStore EveryUser Nothing]),
    ("rights that Windows is still to give", KeepStore, shared {foundRights = RightsOfOwnAccount}, Right (takeDown : programStepsFor EveryUser)),
    ("an account that is no administrator", KeepStore, shared {foundRights = RightsOfOtherAccount}, Left [NoAdministratorRights]),
    ("settings that stay as they were changed", KeepStore, shared {foundSettings = SettingsKeptByHand ["  the file x"]}, Right (takeDown : programStepsFor EveryUser)),
    ("a service that is read by its registration", KeepStore, shared {foundService = Right (unreadChanges (Just ()))}, Right (takeDown : programStepsFor EveryUser)),
    ("no service registered", KeepStore, shared {foundService = Right (unreadChanges (Nothing :: Maybe ()))}, Right (programStepsFor EveryUser))
  ]

-- ---------------------------------------------------------------------------
-- A model of a machine
-- ---------------------------------------------------------------------------

-- | A machine as far as an uninstall changes it.
data World = World
  { worldFound :: Found,
    worldFiles :: Bool,
    worldUserState :: Bool
  }
  deriving (Eq, Show)

applied :: World -> Step -> World
applied world step = case step of
  GiveSettingsBack -> found $ \f -> f {foundSettings = NoSettings}
  TakeDownService -> found $ \f -> f {foundService = Right (Described [] [])}
  RemoveStoreTree _ -> found $ \f -> f {foundStore = NoStoreRoot}
  RemoveUserState -> world {worldUserState = False}
  EditPath _ entries -> found $ \f -> f {foundPath = without entries (foundPath f)}
  RemoveFiles _ -> world {worldFiles = False}
  UnlistApp -> found $ \f -> f {foundListed = Nothing}
  RemoveProgram _ -> found $ \f -> f {foundOwn = NoFolder}
  where
    found change = world {worldFound = change (worldFound world)}
    without entries = \case
      PathEntries had -> PathEntries (filter (`notElem` entries) had)
      PathNoText -> PathNoText

-- | What a step leaves that is cut short part of the way.
cutShort :: World -> Step -> World
cutShort world step = case step of
  RemoveStoreTree _ -> found $ \f -> f {foundStore = RootWithoutStore}
  RemoveProgram _ -> found $ \f -> f {foundOwn = EmptyFolder}
  _ -> world
  where
    found change = world {worldFound = change (worldFound world)}

-- | A whole run: a look, a plan and its steps.
uninstalled :: Audience -> StoreFate -> World -> World
uninstalled audience fate world = either (const world) (foldl' applied world . planSteps) (uninstallPlan audience fate (worldFound world))

genWorld :: QC.Gen World
genWorld = do
  own <- QC.elements [NoFolder, EmptyFolder, HoldsInstall]
  -- Without a folder of its own, what is left of an install for every user
  -- can be a store alone, which the one for one user then answers for.
  other <- if own == HoldsInstall then QC.arbitrary else pure False
  service <- QC.elements [Right (Described [] []), foundService shared]
  storeFound <- QC.elements [NoStoreRoot, RootWithoutStore, StoreThere]
  path <- QC.oneof [PathEntries <$> QC.sublistOf [profileEntry, binEntry], pure PathNoText]
  listed <- QC.elements [Nothing, Just (T.unpack root), Just "D:\\nova-nix"]
  program <- QC.elements [FromElsewhere, FromStore Nothing]
  files <- QC.arbitrary
  settings <- QC.elements [NoSettings, HoldsSettings []]
  World
    installed {foundOwn = own, foundOtherInstall = other, foundService = service, foundStore = storeFound, foundPath = path, foundListed = listed, foundSettings = settings, foundProgram = program}
    (files && own == HoldsInstall)
    <$> QC.arbitrary

-- | A run that is cut short at any step, and run again, ends where one that
-- was not does.
prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame =
  QC.forAll ((,,) <$> genWorld <*> QC.elements [OneUser, EveryUser] <*> QC.elements [KeepStore, RemoveStore]) $ \(generated, audience, fate) ->
    -- An install for one user has no service.
    let world = case audience of
          OneUser -> generated {worldFound = (worldFound generated) {foundService = Right (Described [] [])}}
          EveryUser -> generated
     in case uninstallPlan audience fate (worldFound world) of
          Left _ -> QC.property QC.Discard
          Right plan ->
            QC.conjoin
              [ QC.counterexample (show (done, partly)) (uninstalled audience fate partly QC.=== uninstalled audience fate world)
              | (done, rest) <- [splitAt at (planSteps plan) | at <- [0 .. length (planSteps plan)]],
                let before = foldl' applied world done,
                partly <- before : [cutShort before next | next <- take 1 rest]
              ]

-- ---------------------------------------------------------------------------
-- The user's Path
-- ---------------------------------------------------------------------------

variables :: Variables
variables = Map.fromList [(AnyCase "USERPROFILE", "C:\\Users\\u")]

genEntry :: QC.Gen Text
genEntry = QC.elements ["", "C:\\tools", "%JAVA_HOME%\\bin", "C:\\Program Files\\Git\\cmd", "c:\\x y", "\233\8364"]

-- | Taking the installer's entries out takes every occurrence of them, however
-- they are spelled, and leaves every other entry, the empty ones among them,
-- in order.
prop_pathKeepsOthers :: QC.Property
prop_pathKeepsOthers =
  QC.forAll ((,,) <$> QC.listOf genEntry <*> QC.listOf genEntry <*> QC.listOf genEntry) $ \(before, between, after) ->
    let value = T.intercalate ";" (before <> [T.toUpper binEntry] <> between <> ["c:\\users\\u\\.nix-profile\\bin\\", binEntry] <> after)
     in pathWithout variables [profileEntry, binEntry] value QC.=== T.intercalate ";" (before <> between <> after)

planOf :: StoreFate -> Found -> (Plan -> [Text]) -> [Text]
planOf = planFor OneUser

planFor :: Audience -> StoreFate -> Found -> (Plan -> [Text]) -> [Text]
planFor audience fate found view = either (const []) view (uninstallPlan audience fate found)

testSelfUninstall :: IO [Bool]
testSelfUninstall = do
  putStrLn "self uninstall:"
  sequence
    [ runTest "the command takes its flags in any order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("self" : "uninstall" : args))
          | (args, expected) <-
              [ ([], Right (Cli.CmdSelfUninstall OneUser KeepStore AskFirst MakeChanges)),
                (["--remove-store"], Right (Cli.CmdSelfUninstall OneUser RemoveStore AskFirst MakeChanges)),
                (["--yes", "--remove-store"], Right (Cli.CmdSelfUninstall OneUser RemoveStore AssumeYes MakeChanges)),
                (["--dry-run"], Right (Cli.CmdSelfUninstall OneUser KeepStore AskFirst DryRun)),
                (["--remove-store", "--daemon"], Right (Cli.CmdSelfUninstall EveryUser RemoveStore AskFirst MakeChanges)),
                (["--store-only"], Left "unknown self uninstall argument: --store-only")
              ]
          ],
      runTest "what is planned for what is found" $
        allFailures [assertEqual label expected (stepsOf OneUser fate found) | (label, fate, found, expected) <- plans],
      runTest "what is planned for an install for every user" $
        allFailures [assertEqual label expected (stepsOf EveryUser fate found) | (label, fate, found, expected) <- everyUserPlans],
      runTest "the service's changes are shown, and when the store is judged" $
        let asked fate = planFor EveryUser fate shared questionLines
            judged = any ("once the service has handed it back" `T.isInfixOf`)
         in assertEqual "the step" True ("  take down the service nova-nix, with its build accounts and their groups, and hand its store back to you" `elem` asked KeepStore)
              `andThen` assertEqual "no line for a change" False (any ("stopping the service" `T.isInfixOf`) (asked KeepStore))
              `andThen` assertEqual "lines" (Right ["stopping the service nova-nix", "deleting the service nova-nix"]) ((`planChanges` takeDown) <$> uninstallPlan EveryUser KeepStore shared)
              `andThen` assertEqual "judged" [True, False] (map (judged . asked) [RemoveStore, KeepStore])
              `andThen` assertEqual "the machine's Path" True ("the machine's Path" `T.isInfixOf` T.unlines (asked KeepStore))
              `andThen` assertEqual "a kept store" [True, False] (map (any ("this account's" `T.isInfixOf`) . \found -> planFor EveryUser KeepStore found planNotes) [shared, installed])
              `andThen` assertEqual "a kept store of no service's" True (any ("self uninstall --daemon --remove-store" `T.isInfixOf`) (planFor EveryUser KeepStore installed planNotes))
              `andThen` assertEqual "the store of the one for one user" [True, False, False] (map (any ("stays, and its store is this one" `T.isInfixOf`)) [planFor EveryUser RemoveStore shared {foundOtherInstall = True} questionLines, asked RemoveStore, planFor EveryUser KeepStore shared {foundOtherInstall = True} questionLines]),
      runTest "what is said of other accounts, in a dry run, before the question and at the end" $
        let found names = shared {foundOthers = names}
            said audience view names = filter ("nova-nix pc changed" `T.isInfixOf`) (planFor audience KeepStore (found names) view)
            one = "This account keeps the settings that nova-nix pc changed: anna. To put them back, run nova-nix pc remove as that account, for which the nova-nix.exe of an unpacked release is enough."
            several = "These accounts keep the settings that nova-nix pc changed: anna, Ben, cy. To put them back, run nova-nix pc remove as each of them, for which the nova-nix.exe of an unpacked release is enough."
         in allFailures
              [ assertEqual label expected (map (\view -> said EveryUser view names) [finishedLines, planPreviewNotes, questionLines])
              | (label, names, expected) <-
                  [ ("none", [], [[], [], []]),
                    ("one", ["anna"], [[one], [one], [one]]),
                    ("several, in the order of the names", ["cy", "Ben", "anna"], [[several], [several], [several]])
                  ]
              ]
              `andThen` assertEqual "the last line" [several] (take 1 (reverse (planFor EveryUser KeepStore (found ["cy", "Ben", "anna"]) finishedLines)))
              `andThen` assertEqual "not for one user" [] (said OneUser finishedLines ["anna"])
              `andThen` assertEqual "not where there was no install" [] (planFor EveryUser RemoveStore bare {foundStore = StoreThere, foundOthers = ["anna"]} planPreviewNotes),
      runTest "other accounts change no step and refuse nothing" $
        allFailures
          [ assertEqual label (stepsOf EveryUser fate found) (stepsOf EveryUser fate found {foundOthers = ["anna", "ben"]})
          | (label, fate, found, _) <- everyUserPlans
          ],
      runTestM "what changes by itself between two looks does not stop the run, and another step or a refusal does" $ do
        let lined changes = shared {foundService = Right (Described changes [])}
            shown = lined ["stopping the service nova-nix", "handing back 3 entries", "deleting the service nova-nix"]
            planned = fmap planSteps . uninstallPlan EveryUser RemoveStore
            seenAgain found =
              holdUnchanged (Machine (\() -> pure found) (pure (Right ())) (\_ -> pure (Right ())) (pure ())) () planned (fromRight [] (planned shown))
        held <-
          mapM
            seenAgain
            [ lined ["handing back 5 entries", "deleting the service nova-nix"],
              shown {foundSettings = HoldsSettings []},
              shown {foundService = Right (Described [] [])},
              shown {foundService = Left "why"}
            ]
        pure $ assertEqual "held" [True, False, False, False] (map (either (const False) (const True)) held),
      runTest "each kind of install is told the command for the other" $
        allFailures
          [ assertEqual "every user" True ("nova-nix self uninstall --daemon" `T.isInfixOf` refusalText InstalledForEveryUser),
            assertEqual "one user" True ("nova-nix self uninstall removes" `T.isInfixOf` refusalText NoInstallForEveryUser)
          ],
      runTest "a kept store is said how to remove, and another install's entry that it stays" $
        allFailures
          [ assertEqual "kept" True (any ("--remove-store" `T.isInfixOf`) (notesOf installed)),
            assertEqual "removed" [] (planOf RemoveStore installed planNotes),
            assertEqual "entry" True (any ("D:\\other" `T.isInfixOf`) (notesOf installed {foundListed = Just "D:\\other"})),
            assertEqual "a Path left" True (any (binEntry `T.isInfixOf`) (notesOf installed {foundPath = PathNoText}))
          ],
      runTest "nova-nix is said to be uninstalled only where there was an install" $
        allFailures
          [ assertEqual "install" ["nova-nix is uninstalled."] (planOf RemoveStore installed finishedLines),
            assertEqual "a store alone" ("Done:" : map (("  " <>) . describeStep) storeSteps) (planOf RemoveStore bare {foundStore = StoreThere} finishedLines)
          ],
      runTest "a program in the store is told the installed program, or else an unpacked release" $
        allFailures
          [ assertEqual "program" True ("C:\\p.exe self uninstall" `T.isInfixOf` refusalText (RunsFromStore OneUser (Just "C:\\p.exe"))),
            assertEqual "unpacked" True ("run bin\\nova-nix.exe self uninstall --remove-store from an unpacked release" `T.isSuffixOf` refusalText (RunsFromStore OneUser Nothing)),
            assertEqual "unpacked for every user" True ("bin\\nova-nix.exe self uninstall --daemon --remove-store" `T.isInfixOf` refusalText (RunsFromStore EveryUser Nothing)),
            assertEqual "every user" True ("C:\\p.exe self uninstall --daemon" `T.isInfixOf` refusalText (RunsFromStore EveryUser (Just "C:\\p.exe")))
          ],
      runTest "the marks of an install for every user are looked for up to the first" $
        allFailures
          [ assertEqual "found" (Right HasEveryUser) (everyUserOf [Right False, Right True, Left ("looked on" :: Text)]),
            assertEqual "none" (Right NoEveryUser :: Either Text EveryUser) (everyUserOf [Right False, Right False])
          ],
      runTest "the question shows every step, and takes only a yes" $
        allFailures
          [ assertEqual "lines" True (all (\step -> ("  " <> describeStep step) `elem` questionsOf installed) programSteps),
            assertEqual "yes" [True, True, True] (map (agreed OnlyOnYes) ["y", "YES", " y\r"]),
            assertEqual "no" [False, False, False, False] (map (agreed OnlyOnYes) ["", "n", "yess", "sure"])
          ],
      runTest "what stays by hand is read before the answer, with how to have the old back" $
        let held named = installed {foundSettings = HoldsSettings named}
            offered = any ("nova-nix pc remove --force" `T.isInfixOf`)
         in assertEqual "named" True ("  the file x" `elem` questionsOf (held ["  the file x"]))
              `andThen` assertEqual "in a dry run" True ("  the file x" `elem` planOf KeepStore (held ["  the file x"]) planPreviewNotes)
              `andThen` assertEqual "the old" [True, False] (map (offered . questionsOf . held) [["  the file x"], []])
              `andThen` assertEqual "not after" False (offered (planOf KeepStore (held ["  the file x"]) finishedLines)),
      runTest "a store of another's is refused with what keeps it" $
        assertEqual "kept" True ("why; leave out --remove-store to keep the store" == refusalText (StoreUntrusted "why")),
      runTest "a refusal names every reason" $
        assertEqual
          "lines"
          "nothing was changed:\n  why; leave out --remove-store to keep the store\n  C:\\x does not hold a nova-nix install; leaving it in place"
          (refusedLines (StoreUntrusted "why" :| [NotAnInstall "C:\\x"])),
      runTest "a run that stopped says what was done, what was not and how to carry on" $
        assertEqual
          "lines"
          [ "could not remove nova-nix from Installed apps: why",
            "Done:",
            "  remove the profiles, fetches and downloads nova-nix keeps for you, and the record of nova-nix pc where nothing of yours depends on it",
            "Not done:",
            "  remove nova-nix from Installed apps",
            "  remove the program and the folder C:\\x"
          ]
          (stoppedWith describeStep (Stopped [RemoveUserState] UnlistApp "why" [RemoveProgram "C:\\x"])),
      runTest "Windows is asked for rights only where steps are left to do with them" $
        let rights = [RightsHeld, RightsOfOwnAccount, RightsOfOtherAccount]
            courses changes steps = map (\held -> courseOf changes held steps) rights
         in assertEqual "nothing to do" (replicate 3 NothingToDo) (courses MakeChanges ([] :: [Step]))
              `andThen` assertEqual "a dry run" (replicate 3 SayOnly) (courses DryRun programSteps)
              `andThen` assertEqual "a run" [DoHere, DoElevated, DoElevated] (courses MakeChanges programSteps),
      runTest "the user's own steps come before the prompt, and each answer to it is told apart" $
        let done step = ([step], Right ())
            run before answer = elevate done before (["asked"], answer) :: ([Text], Elevation Text)
            own = ["settings"]
         in allFailures
              [ assertEqual "yes" (["settings", "asked"], WithRights own ExitSuccess) (run own (PromptRan ExitSuccess)),
                assertEqual "yes, and it failed" (["asked"], WithRights [] (ExitFailure 7)) (run [] (PromptRan (ExitFailure 7))),
                assertEqual "no" (["asked"], NoRights [] Nothing) (run [] PromptDeclined),
                assertEqual "no, once the settings are back" (["settings", "asked"], NoRights own Nothing) (run own PromptDeclined),
                assertEqual "another account's password" (["settings", "asked"], OtherAccount own) (run own PromptOtherAccount),
                assertEqual "no prompt" (["asked"], NoRights [] (Just "why")) (run [] (PromptFailed "why")),
                assertEqual "a step that fails asks nothing" (["settings"], Unfinished (Stopped [] "settings" "why" [])) (elevate (\step -> ([step], Left "why")) own (["asked"], PromptDeclined))
              ],
      runTest "without rights it says what is true of the machine" $
        allFailures
          [ assertEqual "no" "nothing was changed" (noRightsText ([] :: [Step]) Nothing),
            assertEqual "no, after the settings" "your settings are given back, and nova-nix is still installed" (noRightsText [GiveSettingsBack] Nothing),
            assertEqual "no prompt" "error: Windows did not give administrator rights: why\nnothing was changed; run this from a terminal started as an administrator" (noRightsText ([] :: [Step]) (Just "why"))
          ],
      runTest "what Windows is asked to start is a relay of the same command, which asks nothing" $
        allFailures
          [ assertEqual (T.pack (unwords (againArguments again))) (Just (asked, againArguments again)) (readRelay (relayLine "S-1-5-21-1" again))
              `andThen` assertEqual "the command" (Right command) (Cli.optCommand <$> Cli.parseArgs (againArguments again))
          | (again, asked, command) <-
              [ (InstallEveryUser, Nothing, Cli.CmdSelfInstall (WholeInstall EveryUser) AssumeYes MakeChanges),
                (UninstallEveryUser KeepStore, Just "S-1-5-21-1", Cli.CmdSelfUninstall EveryUser KeepStore AssumeYes MakeChanges),
                (UninstallEveryUser RemoveStore, Just "S-1-5-21-1", Cli.CmdSelfUninstall EveryUser RemoveStore AssumeYes MakeChanges),
                (UpgradeEveryUser (makeVersion [0, 26, 0, 0]), Nothing, Cli.CmdSelfUpgrade (Just "0.26.0.0") MakeChanges)
              ]
          ],
      runTest "a command line of another shape is no relay" $
        assertEqual "none" [Nothing, Nothing] (map readRelay [[], ["self", "uninstall", "--daemon"]]),
      runTest "a relay runs nothing without rights, or as another account than the one that has to" $
        assertEqual
          "refusals"
          [Nothing, Nothing, Just AsAnotherAccount, Just WithoutRights, Just WithoutRights]
          [ relayRefusal RightsHeld Nothing "S-1-5-21-2",
            relayRefusal RightsHeld (Just "S-1-5-21-2") "S-1-5-21-2",
            relayRefusal RightsHeld (Just "S-1-5-21-1") "S-1-5-21-2",
            relayRefusal RightsOfOwnAccount Nothing "S-1-5-21-2",
            relayRefusal RightsOfOtherAccount (Just "S-1-5-21-2") "S-1-5-21-2"
          ],
      runTest "rights of another account are refused with what is true of the machine" $
        let why = "the store goes to the account that removes the install, and Windows gave the rights to another account; run this again with your own account's password, or signed in as the account that is to have the store"
         in allFailures
              [ assertEqual "nothing done" ("nothing was changed:\n  " <> why) (otherAccountText ([] :: [Step])),
                assertEqual "settings given back" (why <> "\nyour settings are given back, and nova-nix is still installed") (otherAccountText [GiveSettingsBack])
              ],
      runTest "a run with rights that fails is followed by what was done before it" $
        assertEqual
          "added"
          [Just "Before that, your settings were given back.", Nothing, Nothing]
          [ givenBackText [GiveSettingsBack] (ExitFailure 1),
            givenBackText [GiveSettingsBack] ExitSuccess,
            givenBackText ([] :: [Step]) (ExitFailure 1)
          ],
      runTest "only self install and self uninstall ask, so only they can wait for Enter" $
        assertEqual
          "questions"
          [Right (Just AskFirst), Right (Just AssumeYes), Right (Just AskFirst), Right Nothing, Right Nothing, Right Nothing]
          (map (fmap (Cli.commandQuestion . Cli.optCommand) . Cli.parseArgs) [["self", "install"], ["self", "install", "--yes"], ["self", "uninstall", "--daemon"], ["self", "install", "--dry-run"], ["self", "uninstall", "--dry-run"], ["self", "upgrade"]]),
      runTest "only a run that asks, alone in its console, waits for Enter" $
        assertEqual
          "waits"
          [True, False, False, False]
          [ waitsForEnter AskFirst TerminalInput OwnConsole,
            waitsForEnter AssumeYes TerminalInput OwnConsole,
            waitsForEnter AskFirst OtherInput OwnConsole,
            waitsForEnter AskFirst TerminalInput SharedConsole
          ],
      runTestM "a step that fails ends the run" $ do
        let step number = Right (if number == (2 :: Int) then Left "no" else Right ())
        pure $ case (runSteps step [1, 2, 3], runSteps step [1, 3]) of
          (Right stopped, Right finished) ->
            assertEqual "stopped" (Stopped [1] 2 "no" [3]) stopped
              `andThen` assertEqual "finished" Finished finished
          (Left why, _) -> Fail why
          (_, Left why) -> Fail why,
      runTestM "a run cut short at any step and run again ends where a whole one does" (quickly prop_runAgainEndsTheSame),
      runTestM "the other entries of the user's Path stay as they are" (quickly prop_pathKeepsOthers),
      runTest "the installer's entries are found in any case, and only whole ones" $
        assertEqual
          "found"
          [binEntry]
          (pathEntriesIn variables [profileEntry, binEntry] (T.toLower binEntry <> ";" <> profileEntry <> "x")),
      runTest "where a user's files are" $
        assertEqual
          "folders"
          ( UserFolders
              (OnDrive "C:\\L\\nova-nix")
              (OnDrive "C:\\L\\nix\\cache" :| [OnDrive "C:\\L\\nix"])
              (OnDrive "C:\\Users\\u")
              (OnDrive "D:\\state" :| [])
          )
          (userFolders "C:\\L\\nova-nix\\fetch" (MadeInNix "C:\\L\\nix\\cache") "C:\\Users\\u" (NamedByVariable "D:\\state\\")),
      runTest "a folder on no drive is named and not looked into, and a drive's root is not removed" $
        let folders = userFolders "\\\\s\\c\\nova-nix\\fetch" (NamedByVariable "\\\\s\\cache") "C:\\h" (NamedByVariable "D:\\")
         in assertEqual "off a drive" ["\\\\s\\c\\nova-nix", "\\\\s\\cache"] (offDriveFolders folders)
              `andThen` assertEqual "removed when empty" ["D:\\profiles"] (emptiedFolders folders),
      runTest "a link is followed by its text, and only where the text says where it leads" $
        allFailures
          [ assertEqual "absolute" (Just "C:\\nix\\store\\a") (linkHop "C:\\s\\profile" "\\??\\C:\\nix\\store\\a"),
            assertEqual "beside" (Just "C:\\s\\profile-1-link") (linkHop "C:\\s\\profile" "profile-1-link"),
            assertEqual "up" Nothing (linkHop "C:\\s\\profile" "..\\x"),
            assertEqual "rooted" Nothing (linkHop "C:\\s\\profile" "\\x"),
            assertEqual "inside" True (insideFolder "C:\\nix\\store" "c:/NIX/store/a"),
            assertEqual "beside the folder" False (insideFolder "C:\\nix\\store" "C:\\nix\\store-other\\a"),
            assertEqual "the folder itself" False (insideFolder "C:\\nix\\store" "C:\\nix\\store"),
            assertEqual "leading out" False (insideFolder "C:\\nix\\store" "C:\\nix\\store\\..\\a")
          ]
    ]
  where
    notesOf found = planOf KeepStore found planNotes
    questionsOf found = planOf KeepStore found questionLines

-- ---------------------------------------------------------------------------
-- A real folder
-- ---------------------------------------------------------------------------

-- | The argument that makes the test program remove itself from an install.
selfRemovingChildFlag :: String
selfRemovingChildFlag = "--self-removing-child"

#if defined(mingw32_HOST_OS)

-- | Remove the install at the folder, of which this program is the program.
selfRemovingChild :: FilePath -> IO ()
selfRemovingChild folder = do
  program <- getExecutablePath >>= Dir.canonicalizePath
  machine <- machineAt (const (pure ())) (placesIn folder program) {placeRoot = folder}
  removed <- machinePerform machine (RemoveProgram folder)
  case removed of
    Right () -> exitWith ExitSuccess
    Left why -> putStrLn (T.unpack why) >> exitWith (ExitFailure 1)

-- | End the copy that deleted the program with its exit code, and slowly:
-- Windows deletes no file of a program that still runs, so the handle that
-- deletes the copy has to outlive the copy however long its end takes.
selfDeletedSlowly :: ExitCode -> IO ()
selfDeletedSlowly code = threadDelay slowEnd >> exitWith code
  where
    slowEnd = 500000

testKey :: String
testKey = "Software\\nova-nix-test-uninstall"

-- | The user's folders below a folder of the test's own.
foldersIn :: FilePath -> UserFolders
foldersIn base =
  userFolders
    (base </> "local\\nova-nix\\fetch")
    (MadeInNix (base </> "local\\nix\\cache"))
    (base </> "home")
    (MadeInNix (base </> "local\\nix\\state"))

-- | Whether a folder has an entry at this path, whatever it leads to.
entryThere :: FilePath -> IO Bool
entryThere path = do
  parent <- Dir.doesDirectoryExist (takeDirectory path)
  if parent then elem (takeFileName path) <$> Dir.listDirectory (takeDirectory path) else pure False

-- | Open a folder so that no one else can list it, until the handle is
-- closed.  A permission would not do: an administrator's listing passes it.
holdAlone :: FilePath -> IO HANDLE
holdAlone folder = createFile folder gENERIC_READ fILE_SHARE_NONE Nothing oPEN_EXISTING fILE_FLAG_BACKUP_SEMANTICS Nothing

-- | A program that is no part of any test's install.
elsewhere :: FilePath
elsewhere = "C:\\elsewhere\\nova-nix.exe"

-- | Places below a folder of the test's own.
placesIn :: FilePath -> FilePath -> Places
placesIn base program =
  Places
    { placeRoot = base </> "install",
      placeStoreDir = base </> "nix" </> "store",
      placeHive = UserHive,
      placeUninstallKey = testKey <> "\\listed",
      placeEnvironmentKey = testKey,
      placeVariables = Map.fromList [(AnyCase "USERPROFILE", T.pack (base </> "home"))],
      placeFolders = pure (Right (foldersIn base)),
      placeProgram = program,
      placeOtherInstall = pure False,
      placeService = Nothing,
      placePc = pure (Right (pcIn base)),
      placePcRefusal = pure Nothing,
      placeRights = RightsHeld,
      placeProfiles = pure [],
      placeAccountName = \_ -> pure Nothing,
      placeTellPath = pure ()
    }

-- | The profile folder of the test's settings, beside its folder.
profileIn :: FilePath -> FilePath
profileIn base = base <> "-profile"

-- | The settings of a PC of the test's own, with the record where an uninstall
-- removes the user's files.
pcIn :: FilePath -> PcPlaces
pcIn base = PcPlaces (profileIn base) (recordIn base) (T.pack testKey <> "\\pc\\")

recordIn :: FilePath -> FilePath
recordIn base = base </> "local\\nova-nix\\pc"

-- | The file that the test's settings replace.
replacedIn :: FilePath -> FilePath
replacedIn base = profileIn base </> ".gitconfig"

-- | Run a command of @nova-nix pc@ on those settings.
onSettings :: PcRun.Purpose -> FilePath -> (Session IO -> IO (Either Text a)) -> IO (Either Text a)
onSettings purpose base = withPcSession purpose (pcIn base) (const (pure ()))

-- | Switch those settings to a file and a registry value, as @pc switch@
-- does, in a session that is changed first.
switchPc :: (Session IO -> Session IO) -> HandChanges -> FilePath -> IO (Either Text ())
switchPc changed hand = switchAt changed hand . pcIn

-- | 'switchPc' of the settings at these places.
switchAt :: (Session IO -> Session IO) -> HandChanges -> PcPlaces -> IO (Either Text ())
switchAt changed hand places =
  withPcSession PcRun.ToChange places (const (pure ())) (\session -> switchTo (changed session) noPackages hand plan MakeChanges)
  where
    plan =
      Pc.Plan $
        Pc.FileSetting (recordedPath ".gitconfig") "ours"
          : [Pc.ValueSetting place (dwordValue 1) Pc.noAbout | Just place <- [recordedPlace "HKCU\\Software\\Example" "Setting"]]
    noPackages =
      Supply
        { supplyStoreDir = windowsStoreDir,
          supplyHas = \packages -> pure (packages, []),
          supplyObtain = const (pure (Right ())),
          supplyPrograms = const (pure (Right [])),
          supplyKeep = \_ _ -> pure (Right ())
        }

-- | @pc remove@ on those settings.
removePc :: FilePath -> IO (Either Text ())
removePc base = onSettings PcRun.ToGoBack base (\session -> giveBack session LeaveHandChanges MakeChanges)

-- | An install, with a file of the user's that is there to be replaced.
installWithFile :: FilePath -> IO ()
installWithFile base = do
  install base
  BS.writeFile (replacedIn base) "theirs"

-- | An install, with a file of the user's that @pc switch@ replaced.
installWithSettings :: FilePath -> IO (Either Text ())
installWithSettings base = do
  installWithFile base
  switchPc id LeaveHandChanges base

valueThere :: IO Bool
valueThere = isJust <$> readValue (testKey <> "\\pc\\Software\\Example") "Setting"

-- | The file that the settings replace, and whether their registry value is
-- there.
settingsAt :: FilePath -> IO (BS.ByteString, Bool)
settingsAt base = (,) <$> BS.readFile (replacedIn base) <*> valueThere

-- | What an uninstall shows before it asks.
shownAt :: StoreFate -> Places -> IO Text
shownAt fate places = do
  machine <- machineAt (const (pure ())) places
  either refusedLines (T.unlines . questionLines) . uninstallPlan OneUser fate <$> machineLook machine fate

-- | Run a test on a new folder and a new key, both removed afterwards.
onFolder :: String -> (FilePath -> IO a) -> IO a
onFolder name action = do
  temporary <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  let base = temporary </> ("nova-nix-uninstall-" <> name)
  here <- Dir.getCurrentDirectory
  let fresh = do
        clear
        Dir.createDirectory base
        -- A look at the settings opens it, and every account has one.
        Dir.createDirectory (profileIn base)
        makeKey testKey
      gone = do
        Dir.setCurrentDirectory here
        clear
      clear = do
        forceRemoveIfExists base
        forceRemoveIfExists (profileIn base)
        removeKeyTree testKey
  bracket_ fresh gone (action base)

junction :: FilePath -> FilePath -> IO ()
junction link target = Proc.callCommand ("mklink /J \"" <> link <> "\" \"" <> target <> "\" >nul")

file :: FilePath -> IO ()
file path = BS.writeFile path "ours"

-- | An install, a store, a user's files and the registry as the script and
-- the use of an install leave them, with links that lead out of them.
install :: FilePath -> IO ()
install base = do
  let at = (base </>)
  mapM_
    (Dir.createDirectoryIfMissing True . at)
    [ "install\\bin",
      "install\\share",
      "install\\previous\\1\\bin",
      "nix\\store\\abc-hello",
      "nix\\store\\def-profile",
      "home",
      "local\\nova-nix\\fetch",
      "local\\nix\\cache\\nova-nix-fetcher-v1",
      "local\\nix\\state\\profiles",
      "outside"
    ]
  mapM_
    (file . at)
    [ "install\\bin\\nova-nix.exe",
      "install\\bin\\nova-nix-build.exe",
      "install\\share\\data",
      "install\\previous\\1\\bin\\nova-nix.exe",
      "nix\\store\\abc-hello\\read-only",
      "local\\nova-nix\\fetch\\data",
      "local\\nix\\cache\\nova-nix-fetcher-v1\\data",
      "outside\\kept"
    ]
  BS.writeFile (at "install\\uninstall.ps1") "function Invoke-InstallerAction"
  Dir.getPermissions (at "nix\\store\\abc-hello\\read-only") >>= Dir.setPermissions (at "nix\\store\\abc-hello\\read-only") . Dir.setOwnerWritable False
  junction (at "install\\share\\out") (at "outside")
  junction (at "nix\\store\\abc-hello\\out") (at "outside")
  junction (at "home\\.nix-profile") (at "nix\\store\\def-profile")
  junction (at "local\\nix\\state\\profiles\\profile-1-link") (at "nix\\store\\def-profile")
  junction (at "local\\nix\\state\\profiles\\theirs") (at "outside")
  writeValue testKey "Path" (expandingValue (T.intercalate ";" [profileEntry, "C:\\mine", binPathEntry (at "install"), "%X%"]))
  makeKey (testKey <> "\\listed")
  writeValue (testKey <> "\\listed") "InstallLocation" (textValue (T.pack (at "install")))

-- | A service of the test's own, registered with the command line in the
-- cell, and what taking it down does.
serviceIn :: IORef (Maybe String) -> IO () -> DaemonService
serviceIn registered takeDownWith =
  DaemonService
    { serviceRegistered = readIORef registered,
      serviceChanges = \_ -> do
        there <- readIORef registered
        pure (Right (Described ["deleting the service nova-nix" | isJust there] [])),
      serviceTakeDown = \served -> do
        takeDownWith
        writeIORef registered Nothing
        pure (Right ["handed back " <> T.pack (takeFileName served)])
    }

-- | The command line of the service of the install below a folder.
registeredIn :: FilePath -> String
registeredIn base = serviceCommandLine (base </> "install\\bin\\nova-nix.exe") (base </> "nix\\store")

-- | Let every account write a path of the store, as a store that is not yet
-- handed back lets the service, and take that away.
grantEveryone, ungrantEveryone :: FilePath -> IO ()
grantEveryone base = Proc.callProcess "icacls" [base </> "nix\\store\\abc-hello", "/grant", "*S-1-1-0:(W)", "/q"]
ungrantEveryone base = Proc.callProcess "icacls" [base </> "nix\\store\\abc-hello", "/remove:g", "*S-1-1-0", "/q"]

-- | Whether a run said a line with this text.
saidIn :: Text -> Either Text ([Text], Ended Step) -> Bool
saidIn text = either (const False) (any (text `T.isInfixOf`) . fst)

-- | Look, plan and carry out, as the command does.
uninstallAt :: StoreFate -> Places -> IO (Either Text ([Text], Ended Step))
uninstallAt = uninstallAs OneUser

uninstallAs :: Audience -> StoreFate -> Places -> IO (Either Text ([Text], Ended Step))
uninstallAs audience fate places = do
  said <- newIORef []
  machine <- machineAt (\line -> modifyIORef' said (<> [line])) places
  found <- machineLook machine fate
  let planned = uninstallPlan audience fate
  case planned found of
    Left refusals -> pure (Left (refusedLines refusals))
    Right plan -> do
      held <- holdUnchanged machine fate (fmap planSteps . planned) (planSteps plan)
      case held of
        Left why -> pure (Left why)
        Right () -> do
          ended <- runSteps (machinePerform machine) (planSteps plan)
          machineLetGo machine
          notes <- readIORef said
          pure (Right (notes, ended))

testSelfUninstallIO :: IO [Bool]
testSelfUninstallIO = do
  putStrLn "self uninstall on Windows:"
  sequence
    [ runTestM "the accounts that keep settings are those whose records say so, and only they are named" . onFolder "others" $ \base -> do
        install base
        let profile name = base </> "others" </> name
            record name = profile name </> "AppData\\Local\\nova-nix\\pc"
            theirPlaces name = PcPlaces (profile name) (record name) (T.pack testKey <> "\\" <> T.pack name <> "\\")
            switchTheirs = switchAt id LeaveHandChanges . theirPlaces
            giveTheirsBack name = withPcSession PcRun.ToGoBack (theirPlaces name) (const (pure ())) (\session -> giveBack session LeaveHandChanges MakeChanges)
            holding = ["holds", "denied", "linked-target", "nameless"]
            emptied = ["emptied", "large"]
            names = ["holds", "emptied", "broken", "lost", "originals-file", "none", "large", "brackets", "linked", "linked-pc", "linked-record", "linked-profile", "nameless", "denied"]
            accounts = [(account, name) | (number, name) <- zip [1001 :: Int ..] names, Just account <- [sidFromText ("S-1-5-21-1-2-3-" <> T.pack (show number))]]
        mapM_ (Dir.createDirectoryIfMissing True . profile) (names <> holding)
        switched <- traverse switchTheirs (holding <> emptied)
        givenBack <- traverse giveTheirsBack emptied
        own <- switchPc id LeaveHandChanges base
        mapM_ (Dir.createDirectoryIfMissing True . record) ["broken", "lost", "originals-file", "brackets", "linked-record"]
        BS.writeFile (record "broken" </> "state.json") "not a record"
        -- A plan with no record means that the record was lost.
        Dir.createDirectory (record "lost" </> "generations")
        file (record "lost" </> "generations\\1.json")
        file (record "originals-file" </> "originals")
        -- A record that reads, and holds nothing, but for its size.
        BS.appendFile (record "large" </> "state.json") (BS.replicate (fromIntegral recordFileLimit) 0x20)
        -- As deep as a record that is read can go.
        BS.writeFile (record "brackets" </> "state.json") (BS.replicate (fromIntegral recordFileLimit) 0x5B)
        Dir.createDirectoryIfMissing True (profile "linked" </> "AppData\\Local")
        junction (profile "linked" </> "AppData\\Local\\nova-nix") (profile "linked-target" </> "AppData\\Local\\nova-nix")
        Dir.createDirectoryIfMissing True (profile "linked-pc" </> "AppData\\Local\\nova-nix")
        junction (record "linked-pc") (record "linked-target")
        -- A junction takes no rights to make, and a link to a file may.
        junction (record "linked-record" </> "state.json") (record "linked-target")
        Dir.removeDirectory (profile "linked-profile")
        junction (profile "linked-profile") (profile "linked-target")
        -- The user's own record is read whatever its size.
        BS.appendFile (recordIn base </> "state.json") (BS.replicate (fromIntegral recordFileLimit) 0x20)
        asked <- newIORef []
        let places =
              (placesIn base elsewhere)
                { placeProfiles = pure [(account, profile name) | (account, name) <- accounts],
                  placeAccountName = \account -> do
                    modifyIORef' asked (<> [account])
                    pure (T.pack <$> mfilter (/= "nameless") (lookup account accounts))
                }
        machine <- machineAt (const (pure ())) places
        found <- bracket (holdAlone (profile "denied")) closeHandle (\_ -> machineLook machine KeepStore)
        named <- readIORef asked
        let expected = ["holds", "broken", "lost", "originals-file", "large", "brackets", "linked-record"]
        pure $
          assertEqual "switched" (replicate 9 (Right ())) (switched <> givenBack <> [own])
            `andThen` assertEqual "found" (map T.pack expected) (foundOthers found)
            `andThen` assertEqual "the names asked for" (expected <> ["nameless"]) (mapMaybe (`lookup` accounts) named)
            `andThen` assertEqual "the user's own record" (HoldsSettings []) (foundSettings found),
      runTestM "the profiles of the other accounts are listed" . onFolder "profiles" $ \_ -> do
        let list = testKey <> "\\profiles"
            sid number = "S-1-5-21-1-2-3-" <> number
            listing number folder = do
              makeKey (list <> "\\" <> sid number)
              traverse_ (writeValue (list <> "\\" <> sid number) "ProfileImagePath" . expandingValue) folder
        drive <- getEnv "SystemDrive"
        let spelled (account, folder) = (sidText account, folder)
        makeKey list
        listing "1001" (Just "%SystemDrive%\\Users\\anna")
        listing "1002" (Just "C:\\Users\\ben")
        listing "1003.bak" (Just "C:\\Users\\old")
        listing "1004" Nothing
        listing "1005" (Just "C:\\Users\\me")
        -- The longest name a key can have, which is no SID.
        makeKey (list <> "\\" <> replicate 255 'a')
        listed <- traverse (listedProfiles UserHive list) (sidFromText (T.pack (sid "1005")))
        missing <- traverse (listedProfiles UserHive (testKey <> "\\no-list")) (sidFromText "S-1-5-18")
        system <- traverse accountOf (sidFromText "S-1-5-18")
        nobody <- traverse accountOf (sidFromText (T.pack (sid "1001")))
        pure $
          assertEqual "listed" (Just [(T.pack (sid "1001"), drive <> "\\Users\\anna"), (T.pack (sid "1002"), "C:\\Users\\ben")]) (map spelled <$> listed)
            `andThen` assertEqual "no list" (Just []) (map spelled <$> missing)
            `andThen` assertEqual "the name of an account, without its domain" (Just (Just "SYSTEM")) system
            `andThen` assertEqual "a SID no account has" (Just Nothing) nobody,
      runTestM "an entry of the Path spelled with %LOCALAPPDATA% goes too" . onFolder "spelled" $ \base -> do
        install base
        named <- Map.member (AnyCase "LOCALAPPDATA") <$> userPathVariables
        writeValue testKey "Path" (expandingValue "C:\\mine;%LOCALAPPDATA%\\install\\bin")
        let places = placesIn base elsewhere
        ran <- uninstallAt KeepStore places {placeVariables = Map.insert (AnyCase "LOCALAPPDATA") (T.pack base) (placeVariables places)}
        path <- readValue testKey "Path"
        pure $
          assertEqual "read for this user" True named
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "Path" (Just (expandingValue "C:\\mine")) path,
      runTestM "a file held in a first install that was cut short leaves a folder the next run removes" . onFolder "half" $ \base -> do
        let folder = base </> "install"
        mapM_ (Dir.createDirectoryIfMissing True . (folder </>)) ["bin", "next\\release", "share"]
        mapM_ (file . (folder </>)) ["upgrade.lock", "next\\release\\half", "share\\half"]
        held <- createFile (folder </> "share\\half") gENERIC_READ fILE_SHARE_READ Nothing oPEN_EXISTING 0 Nothing
        stopped <- uninstallAt KeepStore (placesIn base elsewhere) `finally` closeHandle held
        again <- uninstallAt KeepStore (placesIn base elsewhere)
        left <- Dir.doesPathExist folder
        pure $
          assertEqual "stopped" True (either (const False) ((/= Finished) . snd) stopped)
            `andThen` assertEqual "then removed" (Right Finished) (snd <$> again)
            `andThen` assertEqual "left" False left,
      runTestM "an install goes, and the store, the user's files and the other Path entries stay" . onFolder "keep" $ \base -> do
        install base
        ran <- uninstallAt KeepStore (placesIn base elsewhere)
        gone <- mapM (Dir.doesPathExist . (base </>)) ["install"]
        stays <- mapM (Dir.doesPathExist . (base </>)) ["nix\\store\\abc-hello\\read-only", "home\\.nix-profile", "local\\nova-nix\\fetch\\data", "outside\\kept"]
        path <- readValue testKey "Path"
        listed <- keyThere (testKey <> "\\listed")
        pure $
          assertEqual "ran" (Right ([], Finished)) ran
            `andThen` assertEqual "gone" [False] gone
            `andThen` assertEqual "stays" [True, True, True, True] stays
            `andThen` assertEqual "Path" (Just (expandingValue "C:\\mine;%X%")) path
            `andThen` assertEqual "listed" False listed,
      runTestM "with the store, all that is nova-nix's goes and nothing a link leads to" . onFolder "store" $ \base -> do
        install base
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        gone <- mapM (entryThere . (base </>)) ["install", "nix", "home\\.nix-profile", "local\\nova-nix\\fetch", "local\\nix\\cache", "local\\nix\\state\\profiles\\profile-1-link"]
        stays <- mapM (Dir.doesPathExist . (base </>)) ["outside\\kept", "local\\nix\\state\\profiles\\theirs"]
        again <- uninstallAt RemoveStore (placesIn base elsewhere)
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "said of the link of another's" True (either (const False) (any ("profiles\\theirs" `T.isInfixOf`) . fst) ran)
            `andThen` assertEqual "gone" (replicate 6 False) gone
            `andThen` assertEqual "stays" [True, True] stays
            `andThen` assertEqual "again" (Right Finished) (snd <$> again),
      runTestM "settings are given back first, and with the store their record goes" . onFolder "settings" $ \base -> do
        switched <- installWithSettings base
        set <- settingsAt base
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        given <- settingsAt base
        left <- entryThere (base </> "local\\nova-nix")
        pure $
          assertEqual "switched" (Right (), ("ours", True)) (switched, set)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "said" True (saidIn "given back: 2 of 2 settings" ran)
            `andThen` assertEqual "given back" ("theirs", False) given
            `andThen` assertEqual "nova-nix's folder" False left,
      runTestM "what was changed by hand is named before the answer, stays and keeps the record" . onFolder "by-hand" $ \base -> do
        switched <- installWithSettings base
        BS.writeFile (replacedIn base) "mine now"
        shown <- shownAt RemoveStore (placesIn base elsewhere)
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        given <- settingsAt base
        stays <- entryThere (recordIn base </> "state.json")
        gone <- mapM (entryThere . (base </>)) ["install", "nix", "local\\nova-nix\\fetch"]
        again <- uninstallAt RemoveStore (placesIn base elsewhere)
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "shown" [True, True] (map (`T.isInfixOf` shown) [".gitconfig: somebody changed it", "nova-nix pc remove --force"])
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "named" True (saidIn ".gitconfig: somebody changed it" ran)
            `andThen` assertEqual "where the old is" True (saidIn ("kept in " <> T.pack (recordIn base)) ran)
            `andThen` assertEqual "why the record stays" True (saidIn "records settings" ran)
            `andThen` assertEqual "left" ("mine now", False) given
            `andThen` assertEqual "record" True stays
            `andThen` assertEqual "gone" [False, False, False] gone
            `andThen` assertEqual "again" (Right Finished) (snd <$> again),
      runTestM "a file that a switch replaced by force is kept, with the record" . onFolder "kept-file" $ \base -> do
        switched <- installWithSettings base
        BS.writeFile (replacedIn base) "mine now"
        forced <- switchPc id ReplaceHandChanges base
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        given <- settingsAt base
        let originals = recordIn base </> "originals"
        kept <- Dir.listDirectory originals >>= mapM (BS.readFile . (originals </>))
        pure $
          assertEqual "switched" [Right (), Right ()] [switched, forced]
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "said" True (saidIn "originals holds files of yours" ran)
            `andThen` assertEqual "given back" ("theirs", False) given
            `andThen` assertEqual "kept" ["mine now"] kept,
      runTestM "a setting that cannot be given back is refused, and stops a run that meets it" . onFolder "stuck" $ \base -> do
        switched <- installWithSettings base
        Dir.removeFile (replacedIn base)
        Dir.createDirectory (replacedIn base)
        path <- readValue testKey "Path"
        refused <- uninstallAt RemoveStore (placesIn base elsewhere)
        untouched <- valueThere
        stays <- mapM (entryThere . (base </>)) ["install\\share\\data", "nix\\store\\abc-hello", "home\\.nix-profile"]
        pathAfter <- readValue testKey "Path"
        machine <- machineAt (const (pure ())) (placesIn base elsewhere)
        stopped <- machinePerform machine GiveSettingsBack
        Dir.removeDirectory (replacedIn base)
        BS.writeFile (replacedIn base) "ours"
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        given <- settingsAt base
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "refused" True (either (".gitconfig: a folder is there" `T.isInfixOf`) (const False) refused)
            `andThen` assertEqual "nothing changed" (True, [True, True, True], path) (untouched, stays, pathAfter)
            `andThen` assertEqual "stops" True (either (".gitconfig" `T.isInfixOf`) (const False) stopped)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "given back" ("theirs", False) given,
      runTestM "a change that a stopped run left is taken back" . onFolder "pending" $ \base -> do
        installWithFile base
        let stopping session =
              session {sessionMachine = (sessionMachine session) {PcRun.flushRegistry = liftIO (ioError (userError "stopped"))}}
        stopped <- try (switchPc stopping LeaveHandChanges base) :: IO (Either IOException (Either Text ()))
        left <- settingsAt base
        ran <- uninstallAt KeepStore (placesIn base elsewhere)
        given <- settingsAt base
        pure $
          assertEqual "stopped" True (either (const True) (const False) stopped)
            `andThen` assertEqual "left" ("ours", True) left
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "taken back" True (saidIn "is taken back first" ran)
            `andThen` assertEqual "given back" ("theirs", False) given,
      runTestM "what pc remove left as changed by hand does not hold up a window that takes no change" . onFolder "window-by-hand" $ \base -> do
        let places = (placesIn base elsewhere) {placePcRefusal = pure (Just "not from this window")}
        switched <- installWithSettings base
        BS.writeFile (replacedIn base) "mine now"
        refused <- uninstallAt KeepStore places
        -- It gives the registry value back and answers that the file stays.
        _ <- removePc base
        ran <- uninstallAt KeepStore places
        given <- settingsAt base
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "refused while there is something to give back" True (either ("not from this window" `T.isInfixOf`) (const False) refused)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "left" ("mine now", False) given,
      runTestM "a window that takes no change of settings is refused only where there are some" . onFolder "window" $ \base -> do
        let places = (placesIn base elsewhere) {placePcRefusal = pure (Just "not from this window")}
        switched <- installWithSettings base
        refused <- uninstallAt KeepStore places
        -- A service is taken down from an elevated window alone, so there
        -- the settings have to be given back before this command.
        registered <- newIORef Nothing
        elevated <- uninstallAs EveryUser KeepStore places {placeService = Just (serviceIn registered (pure ()))}
        stays <- entryThere (base </> "install\\share\\data")
        removed <- removePc base
        ran <- uninstallAt KeepStore places
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "refused" True (either ("not from this window; run this command again in a window that does not run as administrator" `T.isInfixOf`) (const False) refused)
            `andThen` assertEqual "for every user" True (either ("run nova-nix pc remove in a window that does not, then run this again" `T.isInfixOf`) (const False) elevated)
            `andThen` assertEqual "stays" True stays
            `andThen` assertEqual "removed" (Right ()) removed
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran),
      runTestM "a record that cannot be read is refused" . onFolder "unread" $ \base -> do
        switched <- installWithSettings base
        BS.writeFile (recordIn base </> "state.json") "{"
        damaged <- uninstallAt KeepStore (placesIn base elsewhere)
        -- Something is there, and it is no folder that can be looked into.
        Dir.removeDirectoryRecursive (recordIn base)
        file (recordIn base)
        unopened <- uninstallAt KeepStore (placesIn base elsewhere)
        stays <- entryThere (base </> "install\\share\\data")
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "refused" [True, True] (map (either ("cannot be told" `T.isInfixOf`) (const False)) [damaged, unopened])
            `andThen` assertEqual "stays" True stays,
      runTestM "a record whose removal was cut short goes" . onFolder "cut-record" $ \base -> do
        switched <- installWithSettings base
        removed <- removePc base
        Dir.removeDirectoryRecursive (recordIn base </> "contents")
        first <- uninstallAt RemoveStore (placesIn base elsewhere)
        gone <- entryThere (base </> "local\\nova-nix")
        Dir.createDirectoryIfMissing True (recordIn base)
        file (recordIn base </> "lock")
        second <- uninstallAt RemoveStore (placesIn base elsewhere)
        goneToo <- entryThere (base </> "local\\nova-nix")
        pure $
          assertEqual "set and removed" (Right (), Right ()) (switched, removed)
            `andThen` assertEqual "ran" [Right Finished, Right Finished] (map (fmap snd) [first, second])
            `andThen` assertEqual "gone" [False, False] [gone, goneToo],
      runTestM "another run at work on the record stops the run, which the next one finishes" . onFolder "busy" $ \base -> do
        switched <- installWithSettings base
        removed <- removePc base
        machine <- machineAt (const (pure ())) (placesIn base elsewhere)
        (refused, stopped) <-
          bracket (tryLockFile (recordIn base </> "lock") Exclusive) (traverse_ unlockFile) . const $
            (,) <$> uninstallAt RemoveStore (placesIn base elsewhere) <*> machinePerform machine RemoveUserState
        stays <- entryThere (base </> "local\\nova-nix\\fetch\\data")
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        pure $
          assertEqual "set and removed" (Right (), Right ()) (switched, removed)
            `andThen` assertEqual "refused" True (either ("is at work" `T.isInfixOf`) (const False) refused)
            `andThen` assertEqual "stopped" (Left "another run of nova-nix pc is at work") stopped
            `andThen` assertEqual "stays" True stays
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran),
      runTestM "a record that cannot be removed is waited for and named" . onFolder "held-record" $ \base -> do
        switched <- installWithSettings base
        removed <- removePc base
        ran <-
          bracket (holdAlone (recordIn base </> "generations")) closeHandle . const $
            uninstallAt RemoveStore (placesIn base elsewhere)
        stays <- entryThere (recordIn base </> "state.json")
        pure $
          assertEqual "set and removed" (Right (), Right ()) (switched, removed)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "said" [True, True] [saidIn "Waiting for another program" ran, saidIn "it cannot be removed" ran]
            `andThen` assertEqual "record" True stays,
      runTestM "a link to nova-nix's folder stays while the record is there through it" . onFolder "linked-record" $ \base -> do
        let folder = base </> "local\\nova-nix"
        installWithFile base
        Dir.renameDirectory folder (base </> "moved")
        junction folder (base </> "moved")
        switched <- switchPc id LeaveHandChanges base
        BS.writeFile (replacedIn base) "mine now"
        kept <- uninstallAt RemoveStore (placesIn base elsewhere)
        stays <- mapM entryThere [folder, recordIn base </> "state.json"]
        -- The user takes the change back, so nothing keeps the record.
        BS.writeFile (replacedIn base) "ours"
        removed <- removePc base
        gone <- uninstallAt RemoveStore (placesIn base elsewhere)
        linked <- entryThere folder
        pure $
          assertEqual "set and removed" (Right (), Right ()) (switched, removed)
            `andThen` assertEqual "ran" [Right Finished, Right Finished] (map (fmap snd) [kept, gone])
            `andThen` assertEqual "said" True (saidIn "still there through it" kept)
            `andThen` assertEqual "stays" [True, True] stays
            `andThen` assertEqual "linked with no record" False linked,
      runTestM "nova-nix's folder goes where the fetches are elsewhere" . onFolder "fetches-elsewhere" $ \base -> do
        switched <- installWithSettings base
        Dir.removeDirectoryRecursive (base </> "local\\nova-nix\\fetch")
        let folders =
              userFolders
                (base </> "other\\nova-nix\\fetch")
                (MadeInNix (base </> "local\\nix\\cache"))
                (base </> "home")
                (MadeInNix (base </> "local\\nix\\state"))
        ran <- uninstallAt RemoveStore (placesIn base elsewhere) {placeFolders = pure (Right folders)}
        left <- entryThere (base </> "local\\nova-nix")
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "gone" False left,
      runTestM "a store that another account may change is refused before anything goes" . onFolder "refused" $ \base -> do
        install base
        Proc.callProcess "icacls" [base </> "nix\\store\\abc-hello", "/grant", "*S-1-1-0:(W)", "/q"]
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        stays <- mapM (Dir.doesPathExist . (base </>)) ["install\\share\\data", "nix\\store\\abc-hello\\read-only"]
        pure $
          assertEqual "refused" True (either (\why -> all (`T.isInfixOf` why) ["abc-hello", "leave out --remove-store"]) (const False) ran)
            `andThen` assertEqual "stays" [True, True] stays,
      runTestM "for every user, the service goes first and the store is judged after it" . onFolder "daemon" $ \base -> do
        install base
        grantEveryone base
        registered <- newIORef (Just (registeredIn base))
        let places = (placesIn base elsewhere) {placeService = Just (serviceIn registered (ungrantEveryone base))}
        ran <- uninstallAs EveryUser RemoveStore places
        left <- readIORef registered
        gone <- mapM (entryThere . (base </>)) ["install", "nix"]
        path <- readValue testKey "Path"
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "said" True (saidIn "handed back store" ran)
            `andThen` assertEqual "service" Nothing left
            `andThen` assertEqual "gone" [False, False] gone
            `andThen` assertEqual "Path" (Just (expandingValue "C:\\mine;%X%")) path,
      runTestM "a store that the service leaves another's stops the run before it is removed" . onFolder "judged" $ \base -> do
        install base
        grantEveryone base
        registered <- newIORef (Just (registeredIn base))
        ran <- uninstallAs EveryUser RemoveStore (placesIn base elsewhere) {placeService = Just (serviceIn registered (pure ()))}
        stays <- mapM (entryThere . (base </>)) ["install\\share\\data", "nix\\store\\abc-hello\\read-only", "home\\.nix-profile"]
        let stoppedAtStore = \case
              Stopped [TakeDownService] (RemoveStoreTree _) why _ -> all (`T.isInfixOf` why) ["abc-hello", "leave out --remove-store"]
              _ -> False
        pure $
          assertEqual "stopped" True (either (const False) (stoppedAtStore . snd) ran)
            `andThen` assertEqual "stays" [True, True, True] stays,
      runTestM "a service that runs another program is refused, and nothing changes" . onFolder "foreign" $ \base -> do
        install base
        let other = serviceCommandLine (base </> "other\\bin\\nova-nix.exe") (base </> "nix\\store")
        registered <- newIORef (Just other)
        ran <- uninstallAs EveryUser KeepStore (placesIn base elsewhere) {placeService = Just (serviceIn registered (pure ()))}
        stays <- entryThere (base </> "install\\share\\data")
        left <- readIORef registered
        pure $
          assertEqual "refused" True (either ((T.pack other `T.isInfixOf`)) (const False) ran)
            `andThen` assertEqual "stays" True stays
            `andThen` assertEqual "service" (Just other) left,
      runTestM "no variable moves where an install goes" $ do
        let folders = (,) <$> oneUserFolder <*> everyUserFolder
            redirected = ["LOCALAPPDATA", "ProgramW6432", "ProgramFiles"]
        before <- folders
        after <-
          bracket
            (mapM (\name -> (,) name <$> lookupEnv name) redirected)
            (mapM_ (\(name, value) -> maybe (unsetEnv name) (setEnv name) value))
            (\_ -> mapM_ (`setEnv` "C:\\elsewhere") redirected >> folders)
        pure $
          assertEqual "found" True (either (const False) (const True) (snd before))
            `andThen` assertEqual "unmoved" before after,
      runTestM "a folder of something else is left" . onFolder "other" $ \base -> do
        Dir.createDirectory (base </> "install")
        file (base </> "install" </> "theirs")
        ran <- uninstallAt KeepStore (placesIn base elsewhere)
        stays <- Dir.doesPathExist (base </> "install" </> "theirs")
        pure $
          assertEqual "refused" True (either ("does not hold" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "stays" True stays,
      runTestM "a program whose copy does not run says what it leaves" . onFolder "blocked" $ \base -> do
        let program = base </> "install\\bin\\nova-nix.exe"
        Dir.createDirectoryIfMissing True (base </> "install\\bin")
        -- A program that ends at once, whatever its arguments are.
        windows <- getEnv "SystemRoot"
        Dir.copyFile (windows </> "System32\\hostname.exe") program
        said <- newIORef []
        machine <- machineAt (\line -> modifyIORef' said (<> [line])) (placesIn base program)
        removed <- machinePerform machine (RemoveProgram (base </> "install"))
        spoken <- readIORef said
        left <- Dir.listDirectory base
        pure $
          assertEqual "removed" (Right ()) removed
            `andThen` assertEqual "left" 1 (length left)
            `andThen` assertEqual "said" [True] [all (`T.isInfixOf` line) ("Delete " : map T.pack left) | line <- spoken],
      runTestM "an install folder that is a junction is refused, and its target stays whole" . onFolder "linked-root" $ \base -> do
        install base
        Dir.createDirectoryIfMissing True (base </> "local\\Programs")
        let standard = base </> "local\\Programs\\nova-nix"
        junction standard (base </> "install")
        (found, _) <- installAt standard Nothing elsewhere
        ran <- uninstallAt KeepStore (placesIn base elsewhere) {placeRoot = found}
        stays <- mapM (entryThere . (base </>)) ["install\\share\\data", "install\\bin\\nova-nix.exe", "local\\Programs\\nova-nix"]
        pure $
          assertEqual "root" standard found
            `andThen` assertEqual "refused" True (either ("does not hold" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "stays" [True, True, True] stays,
      runTestM "an install below a junction goes with its Path entry, as it is listed" . onFolder "below-link" $ \base -> do
        Dir.createDirectoryIfMissing True (base </> "real\\Programs\\nova-nix\\bin")
        file (base </> "real\\Programs\\nova-nix\\bin\\nova-nix.exe")
        junction (base </> "via") (base </> "real")
        let spelled = base </> "via\\Programs\\nova-nix"
        program <- Dir.canonicalizePath (spelled </> "bin\\nova-nix.exe")
        writeValue testKey "Path" (expandingValue (T.intercalate ";" ["C:\\mine", binPathEntry spelled]))
        makeKey (testKey <> "\\listed")
        writeValue (testKey <> "\\listed") "InstallLocation" (textValue (T.pack spelled))
        (found, running) <- installAt spelled (Just (spelled <> "\\")) program
        ran <- uninstallAt KeepStore (placesIn base elsewhere) {placeRoot = found}
        path <- readValue testKey "Path"
        there <- entryThere (base </> "real\\Programs\\nova-nix")
        pure $
          assertEqual "root" (spelled, spelled </> "bin\\nova-nix.exe") (found, running)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "Path" (Just (expandingValue "C:\\mine")) path
            `andThen` assertEqual "gone" False there,
      runTestM "a store whose root is a junction to nothing is refused" . onFolder "dangling" $ \base -> do
        install base
        Dir.renameDirectory (base </> "nix") (base </> "moved")
        Dir.createDirectory (base </> "gone")
        junction (base </> "nix") (base </> "gone")
        Dir.removeDirectory (base </> "gone")
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        stays <- mapM (entryThere . (base </>)) ["install\\share\\data", "nix"]
        pure $
          assertEqual "refused" True (either ("not a directory of its own" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "stays" [True, True] stays,
      runTestM "a profile that leads into the store through other links goes with them" . onFolder "chain" $ \base -> do
        install base
        let state = base </> "local\\nix\\state"
            home = base </> "home\\.nix-profile"
            links = [state </> "profiles\\profile", state </> "profile", home]
        Dir.removeDirectoryLink home
        sequence_ (zipWith junction links ((state </> "profiles\\profile-1-link") : links))
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        left <- mapM entryThere ((state </> "profiles\\profile-1-link") : links)
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "left" (replicate 4 False) left,
      runTestM "a folder that cannot be opened or is on no drive is named, and the rest goes" . onFolder "unopened" $ \base -> do
        install base
        let profiles = base </> "local\\nix\\state\\profiles"
            share = "\\\\nova-nix.invalid\\share"
            folders = userFolders (base </> "local\\nova-nix\\fetch") (NamedByVariable share) (base </> "home") (MadeInNix (base </> "local\\nix\\state"))
        ran <-
          bracket (holdAlone profiles) closeHandle . const $
            uninstallAt RemoveStore (placesIn base elsewhere) {placeFolders = pure (Right folders)}
        gone <- mapM (entryThere . (base </>)) ["install", "nix", "local\\nova-nix"]
        let said text = either (const False) (any (text `T.isInfixOf`) . fst) ran
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "unopened" True (said "profiles in place: it cannot be opened")
            `andThen` assertEqual "share" True (said (T.pack share <> " in place: it is not on a drive"))
            `andThen` assertEqual "gone" [False, False, False] gone,
      runTestM "a plan that no longer holds once the install is held changes nothing" . onFolder "changed" $ \base -> do
        install base
        machine <- machineAt (const (pure ())) (placesIn base elsewhere)
        let planned = fmap planSteps . uninstallPlan OneUser KeepStore
        shown <- fromRight [] . planned <$> machineLook machine KeepStore
        writeValue testKey "Path" (expandingValue "C:\\mine")
        held <- holdUnchanged machine KeepStore planned shown
        machineLetGo machine
        pure $
          assertEqual "planned" 1 (length [() | EditPath _ _ <- shown])
            `andThen` assertEqual "held" True (either ("changed meanwhile" `T.isInfixOf`) (const False) held),
      runTestM "an entry in Installed apps that names another folder by now stays" . onFolder "relisted" $ \base -> do
        install base
        writeValue (testKey <> "\\listed") "InstallLocation" (textValue (T.pack (base </> "other")))
        machine <- machineAt (const (pure ())) (placesIn base elsewhere)
        removed <- machinePerform machine UnlistApp
        listed <- keyThere (testKey <> "\\listed")
        pure $
          assertEqual "removed" (Right ()) removed
            `andThen` assertEqual "listed" True listed,
      runTestM "a run started in the store's folder removes it" . onFolder "inside" $ \base -> do
        Dir.createDirectoryIfMissing True (base </> "nix\\store")
        Dir.setCurrentDirectory (base </> "nix")
        ran <- uninstallAt RemoveStore (placesIn base elsewhere)
        there <- entryThere (base </> "nix")
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "gone" False there,
      runTestM "an interrupt while the folder is held puts the program back, and the next run removes it" . onFolder "interrupted" $ \base -> do
        let folder = base </> "install"
            program = folder </> "bin\\nova-nix.exe"
        Dir.createDirectoryIfMissing True (folder </> "bin")
        file program
        waiting <- newEmptyMVar
        ended <- newEmptyMVar
        machine <- machineAt (putMVar waiting) (placesIn base program)
        interrupted <- bracket (holdAlone folder) closeHandle . const $ do
          remover <- forkIO $ do
            try (machinePerform machine (RemoveProgram folder)) >>= putMVar ended
            void (tryPutMVar waiting "ended")
          _ <- takeMVar waiting
          throwTo remover UserInterrupt
          takeMVar ended
        back <- entryThere program
        ran <- uninstallAt KeepStore (placesIn base elsewhere)
        left <- Dir.listDirectory base
        pure $
          assertEqual "interrupted" (Left UserInterrupt) interrupted
            `andThen` assertEqual "back" True back
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "left" [] left,
      runTestM "a program removes itself and its folder, and leaves no file" . onFolder "self" $ \base -> do
        let folder = base </> "install"
            program = folder </> "bin" </> "nova-nix.exe"
        Dir.createDirectoryIfMissing True (folder </> "bin")
        getExecutablePath >>= \own -> Dir.copyFile own program
        code <- Proc.withCreateProcess (Proc.proc program [selfRemovingChildFlag, folder]) (\_ _ _ child -> Proc.waitForProcess child)
        left <- awaitNoLeftovers base
        pure $
          assertEqual "exit" ExitSuccess code
            `andThen` assertEqual "left" [] left
    ]

-- | The names left in a folder, once the leftovers of a removal are gone or
-- the time for that is over.
awaitNoLeftovers :: FilePath -> IO [FilePath]
awaitNoLeftovers base = go leftoverTries
  where
    go tries = do
      names <- Dir.listDirectory base
      unless (null names || tries == 0) (threadDelay leftoverPause)
      if null names || tries == 0 then pure names else go (tries - 1)
    leftoverTries = 300 :: Int
    leftoverPause = 100000

#else

selfRemovingChild :: FilePath -> IO ()
selfRemovingChild _ = pure ()

selfDeletedSlowly :: ExitCode -> IO ()
selfDeletedSlowly = exitWith

testSelfUninstallIO :: IO [Bool]
testSelfUninstallIO = pure []

#endif
