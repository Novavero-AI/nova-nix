{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self install@: the plans and their words
-- ("Nix.Cli.Self.Windows.InstallPlan") over a table and over a model of a
-- machine, the command line, and on Windows the steps themselves
-- ("Nix.Cli.Self.Windows.Install") on a folder and a registry key of the
-- test's own.
module Test.SelfInstall
  ( testSelfInstall,
    testSelfInstallIO,
  )
where

import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version, makeVersion)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Exchange (InstallState (..), ProgramFound (..))
import Nix.Cli.Self.Plan (Audience (..), Confirmation (..), Consent (..), EncryptAsked (..), EveryUser (..), Place (..), Scope (..), StoreFate (..), agreed, questionPrompt)
import Nix.Cli.Self.Run (Rights (..))
import Nix.Cli.Self.Windows.InstallPlan
  ( DaemonFound (..),
    Found (..),
    InstallFolder (..),
    Keeper (..),
    Links (..),
    Listing (..),
    Plan,
    Refusal (..),
    RootFound (..),
    Served (..),
    ServiceFound (..),
    Step (..),
    appEntry,
    daemonSymlinkWarning,
    describeStep,
    finishedLines,
    hostWarningTexts,
    installPlan,
    longPathWarning,
    nothingLines,
    ownStoreText,
    planNotes,
    planSteps,
    questionLines,
    refusalText,
    symlinkWarning,
  )
import qualified Nix.Cli.Self.Windows.Plan as Uninstall
import Nix.Daemon.BuildAccounts (Described (..))
import Nix.Pc.Registry (dwordValue, textValue)
import Nix.Profile.Generation (Changes (..))
import Nix.Store.Access (OwnStorePart (..), OwnStoreRefusal (..))
import Test.Harness (allFailures, assertEqual, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket, bracket_, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Nix.Cli.Self.Run (Ended (..), Machine (..), holdUnchanged, runSteps)
import Nix.Cli.Exchange (FoundService (..), Service (..), WhenFound (..))
import Nix.Cli.Self.Windows.Install (DaemonPlaces (..), Places (..), machineAt)
import Nix.Daemon.BuildAccounts (defaultPoolSizes)
import Nix.Daemon.ServiceInstall (ServiceState (..), installedStore, serviceCommandLine)
import Nix.Cli.Self.Windows.InstallPlan (absentRootText)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Registry (expandingValue)
import Nix.Pc.Win32 (Hive (..), makeKey, readValue, removeKeyTree, writeValue)
import Nix.Store.Access (AclEntry (..), DirAccess (..), DirSecurity (..), createDirectoryWith, ownStoreRootProtected, protectOwnStoreRoot, readStoreDirectory, sidFromText)
import qualified System.Directory as Dir
import System.FileLock (SharedExclusive (Exclusive), withFileLock)
import System.FilePath (takeDirectory, (</>))
import qualified System.Process as Proc
import System.Win32.File (ShareMode, closeHandle, createFile, fILE_SHARE_NONE, fILE_SHARE_READ, gENERIC_READ, oPEN_EXISTING)
import Test.Harness (andThen, forceRemoveIfExists)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

store, volume :: FilePath
store = "C:\\nix\\store"
volume = "\\\\?\\Volume{01234567-89ab-cdef-0123-456789abcdef}\\"

foundWith :: EveryUser -> RootFound -> Found
foundWith everyUser root = Found store (KeptByUser everyUser root) Nothing

release :: Version
release = makeVersion [1, 2, 0, 0]

installFolder, releaseFolder :: FilePath
installFolder = "C:\\Users\\u\\AppData\\Local\\Programs\\nova-nix"
releaseFolder = "C:\\Users\\u\\Downloads\\nova-nix-windows-x64"

profileEntry, binEntry :: Text
profileEntry = Uninstall.profilePathEntry
binEntry = Uninstall.binPathEntry installFolder

-- | A machine with nothing of an install, and a release unpacked elsewhere.
absent :: InstallFolder
absent =
  InstallFolder
    { installRoot = installFolder,
      installPlace = NoFolder,
      installProgram = ReleaseProgram releaseFolder [],
      installVersion = release,
      installListing = ListedOtherwise,
      installPathLacks = Just [profileEntry, binEntry],
      installElsewhere = Nothing
    }

-- | An install that is as it should be.
whole :: InstallFolder
whole =
  absent
    { installPlace = HoldsInstall,
      installListing = ListedRight,
      installPathLacks = Just []
    }

-- | The same, looked at by its own program.
inside :: InstallFolder
inside = whole {installProgram = InstalledProgram Whole}

installing :: InstallFolder -> Found
installing folder = Found store (KeptByUser NoEveryUser RootProtected) (Just folder)

keptBy :: Keeper -> Found -> Found
keptBy keeper found = found {foundKeeper = keeper}

placedOver :: Served -> Step
placedOver = PlaceRelease release releaseFolder installFolder

placed, listedApp, listedForAll, serviceSetUp :: Step
placed = placedOver Unserved
listedApp = ListApp release installFolder
listedForAll = ListApp release installFolder
serviceSetUp = SetUpService release installFolder store

pathAdded, pathAddedForAll :: Step
pathAdded = AddToPath (profileEntry NE.:| [binEntry])
pathAddedForAll = AddToPath (profileEntry NE.:| [binEntry])

older :: Version
older = makeVersion [1, 1, 0, 0]

-- | A machine with nothing of the service, and a long path setting that is
-- off.
unserved :: DaemonFound
unserved = DaemonFound {daemonService = NoService, daemonRun = CutShort, daemonLongPaths = False, daemonOneUser = False}

-- | An install for every user that is as it should be.
served :: DaemonFound
served = DaemonFound {daemonService = RunningService (Just release), daemonRun = Whole, daemonLongPaths = True, daemonOneUser = False}

stopped :: DaemonFound
stopped = served {daemonService = StoppedService}

everyUserFound :: DaemonFound -> InstallFolder -> Found
everyUserFound daemon folder = keptBy (KeptByService daemon) (installing folder)

daemonInstalls :: [(Text, Found, Either [Refusal] [Step])]
daemonInstalls =
  [ ("nothing installed", everyUserFound unserved absent, Right [placed, TurnOnLongPaths, serviceSetUp, listedForAll, pathAddedForAll]),
    ("a release over a service that runs", everyUserFound served {daemonService = RunningService (Just older)} whole {installListing = ListedOtherwise}, Right [placedOver ServedRunning, listedForAll]),
    ("a release over a service stopped on purpose", everyUserFound stopped whole {installListing = ListedOtherwise}, Right [placedOver ServedStopped, listedForAll]),
    ("a release over a first install that stopped", everyUserFound stopped {daemonRun = CutShort} whole {installListing = ListedOtherwise}, Right [placedOver ServedUnfinished, serviceSetUp, listedForAll]),
    ("in place with no service", everyUserFound served {daemonService = NoService} inside, Right [serviceSetUp, listedForAll]),
    ("a service stopped on purpose", everyUserFound stopped inside, Right []),
    ("a service stopped by a run that was cut short", everyUserFound stopped {daemonRun = CutShort} inside, Right [serviceSetUp, listedForAll]),
    ("a stopped service and a Path that lacks an entry", everyUserFound stopped inside {installPathLacks = Just [binEntry]}, Right [AddToPath (pure binEntry)]),
    ("a service that runs another release", everyUserFound served {daemonService = RunningService (Just older)} inside, Right [serviceSetUp, listedForAll]),
    ("a service that runs and says nothing", everyUserFound served {daemonService = RunningService Nothing} inside, Right []),
    ("all as it should be", everyUserFound served inside, Right []),
    ("long paths off alone", everyUserFound served {daemonLongPaths = False} inside, Right [TurnOnLongPaths]),
    ( "every reason at once",
      everyUserFound served {daemonService = ServiceOfAnother "why", daemonOneUser = True} absent {installPlace = HoldsSomethingElse, installProgram = LooseProgram "p"},
      Left [InstalledForThisUser, ServiceStays "why", NotAnInstall installFolder, NoRelease "p"]
    )
  ]

installs :: [(Text, Found, Either [Refusal] [Step])]
installs =
  [ ("nothing installed", keptBy (KeptByUser NoEveryUser NoRoot) (installing absent), Right [placed, MakeStoreRoot store, listedApp, pathAdded]),
    ("all in place, from the release", installing whole, Right [placed]),
    ("all in place, from inside", installing inside, Right []),
    ("an entry that is not this install's", installing whole {installListing = ListedOtherwise}, Right [placed, listedApp]),
    ("the installed program", installing inside {installPathLacks = Just [binEntry]}, Right [AddToPath (pure binEntry)]),
    ("a Path that is no text", installing inside {installPathLacks = Nothing}, Right []),
    ("something else in the place", installing absent {installPlace = HoldsSomethingElse}, Left [NotAnInstall installFolder]),
    ("no release", installing absent {installProgram = LooseProgram "C:\\x\\nova-nix.exe"}, Left [NoRelease "C:\\x\\nova-nix.exe"]),
    ("a release that lacks a file", installing absent {installProgram = ReleaseProgram releaseFolder ["NOTICE"]}, Left [IncompleteRelease releaseFolder (pure "NOTICE")]),
    ( "every reason at once",
      keptBy (KeptByUser HasEveryUser (RootRefused grants)) (installing absent {installPlace = HoldsSomethingElse, installProgram = LooseProgram "p"}),
      Left [InstalledForEveryUser, StoreUntrusted "C:\\nix lets S-1-1-0 change it", NotAnInstall installFolder, NoRelease "p"]
    )
  ]

-- ---------------------------------------------------------------------------
-- A model of a machine
-- ---------------------------------------------------------------------------

-- | A machine as far as an install and an uninstall change it.  The files are
-- those of the install's folder, if it is there, 'CutShort' where a release
-- arrived in part.  The service, where there is one, is stopped or runs a
-- release.
data World = World
  { worldStore :: RootFound,
    worldFiles :: Maybe InstallState,
    worldScript :: Bool,
    worldListing :: Maybe Listing,
    worldPath :: [Text],
    worldService :: Maybe (Maybe Version),
    worldLongPaths :: Bool
  }
  deriving (Eq, Show)

-- | Which program a run is of.
data From = Unpacked | Inside
  deriving (Eq, Show)

foundBy :: Audience -> From -> World -> Found
foundBy audience from world = Found store keeper (Just folder)
  where
    keeper = case audience of
      OneUser -> KeptByUser NoEveryUser (worldStore world)
      EveryUser ->
        KeptByService
          DaemonFound
            { daemonService = maybe NoService (maybe StoppedService (RunningService . Just)) (worldService world),
              daemonRun = if worldFiles world == Just CutShort || isNothing (worldListing world) then CutShort else Whole,
              daemonLongPaths = worldLongPaths world,
              daemonOneUser = False
            }
    folder =
      absent
        { installPlace = maybe NoFolder (const HoldsInstall) (worldFiles world),
          installProgram = case (from, worldFiles world) of
            (Inside, Just state) -> InstalledProgram state
            _ -> ReleaseProgram releaseFolder [],
          installListing = if worldScript world then ListedOtherwise else fromMaybe ListedOtherwise (worldListing world),
          installPathLacks = Just (filter (`notElem` worldPath world) [profileEntry, binEntry])
        }

applied :: World -> Step -> World
applied world = \case
  MakeStoreRoot _ -> world {worldStore = RootProtected}
  ProtectStoreRoot _ _ -> world {worldStore = RootProtected}
  PlaceRelease _ _ _ over ->
    world
      { worldFiles = Just Whole,
        worldListing = if over == ServedUnfinished then Nothing else worldListing world,
        worldService = case over of
          Unserved -> worldService world
          ServedRunning -> Just (Just release)
          ServedStopped -> Just Nothing
          ServedUnfinished -> Just Nothing
      }
  TurnOnLongPaths -> world {worldLongPaths = True}
  SetUpService {} -> world {worldStore = RootProtected, worldListing = Nothing, worldService = Just (Just release)}
  ListApp {} -> world {worldListing = Just ListedRight, worldScript = False}
  AddToPath entries -> world {worldPath = NE.toList entries <> worldPath world}

-- | What a step leaves that is cut short part of the way.
cutShortAt :: World -> Step -> World
cutShortAt world = \case
  MakeStoreRoot _ -> world {worldStore = RootOpen Nothing}
  PlaceRelease _ _ _ over -> world {worldFiles = Just CutShort, worldService = if over == Unserved then worldService world else Just Nothing}
  SetUpService {} -> world {worldListing = Nothing, worldService = Just Nothing}
  ListApp {} -> world {worldListing = Just ListedOtherwise}
  _ -> world

planFor :: Audience -> From -> World -> Either (NE.NonEmpty Refusal) Plan
planFor audience from = installPlan . foundBy audience from

installedIn :: Audience -> From -> World -> World
installedIn audience from world = either (const world) (foldl' applied world . planSteps) (planFor audience from world)

-- | An uninstall with the store, over the same machine.
uninstalledIn :: Audience -> World -> World
uninstalledIn audience world = either (const world) (foldl' removed world . Uninstall.planSteps) (Uninstall.uninstallPlan audience RemoveStore found)
  where
    found =
      Uninstall.Found
        { Uninstall.foundRoot = installFolder,
          Uninstall.foundOwn = maybe NoFolder (const HoldsInstall) (worldFiles world),
          Uninstall.foundOtherInstall = False,
          Uninstall.foundRights = RightsHeld,
          Uninstall.foundService = Right (Described ["deleting the service" | isJust (worldService world)] []),
          Uninstall.foundStoreDir = store,
          Uninstall.foundStore = if worldStore world == NoRoot then Uninstall.NoStoreRoot else Uninstall.RootWithoutStore,
          Uninstall.foundPath = Uninstall.PathEntries (filter (`elem` worldPath world) [profileEntry, binEntry]),
          Uninstall.foundListed = installFolder <$ worldListing world,
          Uninstall.foundSettings = Uninstall.NoSettings,
          Uninstall.foundProgram = Uninstall.FromElsewhere,
          Uninstall.foundOthers = []
        }
    removed now = \case
      Uninstall.GiveSettingsBack -> now
      Uninstall.TakeDownService -> now {worldService = Nothing}
      Uninstall.RemoveStoreTree _ -> now {worldStore = NoRoot}
      Uninstall.RemoveUserState -> now
      Uninstall.EditPath _ entries -> now {worldPath = filter (`notElem` NE.toList entries) (worldPath now)}
      Uninstall.RemoveFiles _ -> now
      Uninstall.UnlistApp -> now {worldListing = Nothing}
      Uninstall.RemoveProgram _ -> now {worldFiles = Nothing, worldScript = False}

genOthers :: QC.Gen [Text]
genOthers = QC.listOf (QC.elements ["", "C:\\mine", "%X%\\bin"])

-- | A machine and a program to run on it, the installed one only where there
-- are files, and a service only for every user, which has made the store.
genWorld :: Audience -> QC.Gen (From, World)
genWorld audience = do
  files <- QC.elements [Nothing, Just Whole, Just CutShort]
  service <- case audience of
    OneUser -> pure Nothing
    EveryUser -> QC.elements [Nothing, Just Nothing, Just (Just older), Just (Just release)]
  world <-
    World
      <$> maybe (QC.elements [NoRoot, RootOpen Nothing, RootProtected]) (const (pure RootProtected)) service
      <*> pure files
      <*> QC.elements (False : [True | isJust files])
      <*> QC.elements [Nothing, Just ListedRight, Just ListedOtherwise]
      <*> ((<>) <$> QC.sublistOf [profileEntry, binEntry] <*> genOthers)
      <*> pure service
      <*> QC.arbitrary
  from <- QC.elements (Unpacked : [Inside | isJust files])
  pure (from, world)

forBoth :: (Audience -> QC.Property) -> QC.Property
forBoth property = QC.conjoin [QC.counterexample (show audience) (property audience) | audience <- [OneUser, EveryUser]]

-- | A second run changes nothing: it has no step from inside, and from the
-- release it only places the files again.
prop_twiceIsOnce :: QC.Property
prop_twiceIsOnce = forBoth $ \audience -> QC.forAll (genWorld audience) $ \(from, world) ->
  let once = installedIn audience from world
      again = case from of
        Unpacked -> [placedOver (maybe Unserved (maybe ServedStopped (const ServedRunning)) (worldService once))]
        Inside -> []
   in QC.conjoin [installedIn audience from once QC.=== once, fmap planSteps (planFor audience from once) QC.=== Right again]

-- | A service that a whole run leaves stopped, as one stopped on purpose, may
-- be started by the run after one that was cut short, which cannot tell.
prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame = forBoth $ \audience -> QC.forAll (genWorld audience) $ \(from, world) ->
  case planFor audience from world of
    Left refusals -> QC.counterexample (show refusals) False
    Right plan ->
      let wholly = installedIn audience from world
          ends partly =
            let again = installedIn audience from partly
             in if worldService wholly == Just Nothing && worldService again == Just (Just release)
                  then again {worldService = Just Nothing}
                  else again
       in QC.conjoin
            [ QC.counterexample (show (done, partly)) (ends partly QC.=== wholly)
            | (done, rest) <- [splitAt at (planSteps plan) | at <- [0 .. length (planSteps plan)]],
              let before = foldl' applied world done,
              partly <- before : [cutShortAt before next | next <- take 1 rest]
            ]

-- | An uninstall of a whole install, and of a first one that was cut short,
-- gives back the machine that had nothing, but for the long path setting,
-- which stays on.
prop_uninstallGivesBack :: QC.Property
prop_uninstallGivesBack = forBoth $ \audience -> QC.forAll genOthers $ \others ->
  let bare = World NoRoot Nothing False Nothing others Nothing False
      settingAside world = world {worldLongPaths = False}
   in QC.conjoin
        [ settingAside (uninstalledIn audience left) QC.=== bare
        | left <- installedIn audience Unpacked bare : [cutShortAt bare placed]
        ]

grants :: OwnStoreRefusal
grants = OwnStoreRefusal OwnRoot "C:\\nix lets S-1-1-0 change it"

plans :: [(Text, Found, Either [Refusal] [Step])]
plans =
  [ ("no root", foundWith NoEveryUser NoRoot, Right [MakeStoreRoot store]),
    ("a root with another list", foundWith NoEveryUser (RootOpen Nothing), Right [ProtectStoreRoot store Nothing]),
    ("a volume with another list", foundWith NoEveryUser (RootOpen (Just volume)), Right [ProtectStoreRoot store (Just volume)]),
    ("a root that is right", foundWith NoEveryUser RootProtected, Right []),
    ("a root that is not this user's", foundWith NoEveryUser (RootRefused grants), Left [StoreUntrusted (ownStoreText store grants)]),
    ("an install for every user", foundWith HasEveryUser NoRoot, Left [InstalledForEveryUser]),
    ("an install for every user with a right root", foundWith HasEveryUser RootProtected, Left [InstalledForEveryUser]),
    ("the store of an install for every user is not to be moved", foundWith HasEveryUser (RootRefused grants), Left [InstalledForEveryUser, StoreUntrusted "C:\\nix lets S-1-1-0 change it"])
  ]

advice :: [(OwnStorePart, Text)]
advice =
  [ (OwnRoot, "why, so the store in C:\\nix cannot be trusted; move C:\\nix aside, then run this again"),
    (MountFolder, "why, so the store in C:\\nix cannot be trusted; unmount the volume from C:\\nix, move C:\\nix aside, make it again with nova-nix self install --store-only and mount the volume in it, then run this again"),
    (OnVolume, "why, so the store in C:\\nix cannot be trusted; correct that on the volume, or mount another volume at C:\\nix, then run this again"),
    (VolumeElsewhere, "why, so the store would have more than one path; take those away (Remove-PartitionAccessPath), then run this again"),
    (Unchecked, "why")
  ]

testSelfInstall :: IO [Bool]
testSelfInstall = do
  putStrLn "self install:"
  sequence
    [ runTest "the plan of each install" $
        allFailures
          [ assertEqual name expected (either (Left . NE.toList) (Right . planSteps) (installPlan found))
          | (name, found, expected) <- installs
          ],
      runTestM "two installs equal one" (quickly prop_twiceIsOnce),
      runTestM "a run cut short at any step and run again ends where a whole one does" (quickly prop_runAgainEndsTheSame),
      runTestM "an install and then an uninstall with the store gives back the first machine" (quickly prop_uninstallGivesBack),
      runTest "what is warned of after an install" $
        let on = Just (dwordValue 1)
         in allFailures
              [ assertEqual label expected (hostWarningTexts links long)
              | (label, links, long, expected) <-
                  [ ("nothing lacks", LinkMade True, on, []),
                    ("no link can be made", LinkMade False, on, [symlinkWarning]),
                    ("long paths off", LinkMade True, Just (dwordValue 0), [longPathWarning]),
                    ("long paths not set", LinkMade True, Nothing, [longPathWarning]),
                    ("long paths set to a text", LinkMade True, Just (textValue "1"), [longPathWarning]),
                    ("both", LinkMade False, Nothing, [symlinkWarning, longPathWarning]),
                    ("Developer Mode on", DeveloperMode on, on, []),
                    ("Developer Mode off", DeveloperMode (Just (dwordValue 0)), on, [daemonSymlinkWarning]),
                    ("Developer Mode not set, long paths off", DeveloperMode Nothing, Nothing, [daemonSymlinkWarning, longPathWarning])
                  ]
              ],
      runTest "the words of an install" $
        allFailures
          [ assertEqual
              "steps"
              [ "put nova-nix 1.2.0.0 in " <> T.pack installFolder,
                "add nova-nix to Installed apps",
                "add %USERPROFILE%\\.nix-profile\\bin and " <> binEntry <> " to your Path"
              ]
              (map (describeStep OneUser) [placed, listedApp, pathAdded]),
            assertEqual "heading" (Right ["This installs nova-nix 1.2.0.0 for you:", "  add nova-nix to Installed apps"]) (worded questionLines inside {installListing = ListedOtherwise}),
            assertEqual "finished" (Right ["nova-nix 1.2.0.0 is installed. Open a new terminal to use it."]) (worded finishedLines absent),
            assertEqual "nothing" (Right ["nova-nix 1.2.0.0 is installed already, and nothing is missing; nothing was changed."]) (worded nothingLines inside),
            assertEqual
              "files that may be missing, from inside"
              (Right ["Nothing was changed.", "Files of the release may be missing in " <> T.pack installFolder <> "; nova-nix self install of a release unpacked elsewhere puts a whole one there."])
              (worded nothingLines inside {installProgram = InstalledProgram CutShort}),
            assertEqual
              "a Path that is no text"
              (Right ["Your Path is not a text that can be edited, and it is left as it is; add " <> profileEntry <> " and " <> binEntry <> " to it yourself."])
              (worded planNotes inside {installPathLacks = Nothing}),
            assertEqual
              "an install elsewhere"
              (Right ["The install in D:\\old stays there; the entry in Installed apps is for the one in " <> T.pack installFolder <> "."])
              (worded planNotes whole {installElsewhere = Just "D:\\old"})
          ],
      runTest "the entry in Installed apps, to the letter" $
        assertEqual
          "values"
          ( [ (name, textValue value)
            | (name, value) <-
                [ ("DisplayName", "nova-nix"),
                  ("DisplayVersion", "1.2.0.0"),
                  ("Publisher", "Novavero AI Inc."),
                  ("InstallLocation", "C:\\a b"),
                  ("DisplayIcon", "C:\\a b\\bin\\nova-nix.exe"),
                  ("URLInfoAbout", "https://github.com/Novavero-AI/nova-nix"),
                  ("UninstallString", "\"C:\\a b\\bin\\nova-nix.exe\" self uninstall"),
                  ("QuietUninstallString", "\"C:\\a b\\bin\\nova-nix.exe\" self uninstall --yes")
                ]
            ]
              <> [("EstimatedSize", dwordValue 7), ("NoModify", dwordValue 1), ("NoRepair", dwordValue 1)]
          )
          (appEntry OneUser release "C:\\a b" 7),
      runTest "the entry of an install for every user says so and uninstalls it" $
        assertEqual
          "values"
          [ Just (textValue "nova-nix (all users)"),
            Just (textValue "\"C:\\a b\\bin\\nova-nix.exe\" self uninstall --daemon"),
            Just (textValue "\"C:\\a b\\bin\\nova-nix.exe\" self uninstall --daemon --yes")
          ]
          (map (`lookup` appEntry EveryUser release "C:\\a b" 7) ["DisplayName", "UninstallString", "QuietUninstallString"]),
      runTest "the plan of each install for every user" $
        allFailures
          [ assertEqual name expected (either (Left . NE.toList) (Right . planSteps) (installPlan found))
          | (name, found, expected) <- daemonInstalls
          ],
      runTest "the words of an install for every user" $
        allFailures
          [ assertEqual
              "steps"
              [ "put nova-nix 1.2.0.0 in " <> T.pack installFolder,
                "stop the service nova-nix, which ends any build it runs, put nova-nix 1.2.0.0 in " <> T.pack installFolder <> ", and set the service up and start it again",
                "put nova-nix 1.2.0.0 in " <> T.pack installFolder <> " and set up the service nova-nix again, without starting it",
                "turn on Windows' long path setting, which stays on when nova-nix is removed",
                "set up the service nova-nix for the store in C:\\nix\\store, and start it",
                "add %USERPROFILE%\\.nix-profile\\bin and " <> binEntry <> " to the machine's Path"
              ]
              (map (describeStep EveryUser) [placed, placedOver ServedRunning, placedOver ServedStopped, TurnOnLongPaths, serviceSetUp, pathAddedForAll]),
            assertEqual
              "heading"
              (Right "This installs nova-nix 1.2.0.0 for every user of this machine:")
              (either (const (Left ())) (Right . T.concat . take 1 . questionLines) (installPlan (everyUserFound unserved absent))),
            assertEqual
              "a service that stays stopped"
              (Right ["Nothing was changed.", "The service nova-nix is stopped, and is not started. To start it, run: Start-Service nova-nix. A disabled one needs Set-Service nova-nix -StartupType Automatic first."])
              (either (const (Left ())) (Right . nothingLines) (installPlan (everyUserFound stopped inside))),
            assertEqual
              "a service that says nothing"
              (Right ["Nothing was changed.", "The service nova-nix runs and does not answer with its release. To start it again, run Restart-Service nova-nix, which ends any build it runs."])
              (either (const (Left ())) (Right . nothingLines) (installPlan (everyUserFound served {daemonService = RunningService Nothing} inside))),
            assertEqual
              "an install for one user"
              "nova-nix is installed for one user, the account that runs this; remove that install with nova-nix self uninstall, which keeps the store, then run this again, and --daemon takes the store over"
              (refusalText EveryUser InstalledForThisUser),
            assertEqual
              "no release"
              "p is not the installed program, nor the program of a release unpacked elsewhere; unpack a release and run its bin\\nova-nix.exe self install --daemon"
              (refusalText EveryUser (NoRelease "p"))
          ],
      runTest "the plan of each machine" $
        allFailures
          [ assertEqual name expected (either (Left . NE.toList) (Right . planSteps) (installPlan found))
          | (name, found, expected) <- plans
          ],
      runTest "each refusal of a store says what puts it right" $
        allFailures
          [ assertEqual (T.pack (show part)) expected (ownStoreText store (OwnStoreRefusal part "why"))
          | (part, expected) <- advice
          ],
      runTest "the words of each step and of a plan" $
        allFailures
          [ assertEqual
              "steps"
              [ "make C:\\nix for the store, which only you, SYSTEM and Administrators can change",
                "make C:\\nix writable only by you, SYSTEM and Administrators",
                "make C:\\nix and the root of the volume mounted there writable only by you, SYSTEM and Administrators"
              ]
              (map (describeStep OneUser) [MakeStoreRoot store, ProtectStoreRoot store Nothing, ProtectStoreRoot store (Just volume)]),
            said questionLines NoRoot ["This sets up the store:", "  make C:\\nix for the store, which only you, SYSTEM and Administrators can change"],
            said finishedLines NoRoot ["C:\\nix is ready for your store."],
            said nothingLines RootProtected ["C:\\nix already has the access list of your store; nothing was changed."],
            assertEqual
              "every user"
              "nova-nix is installed for every user of this machine, and its store belongs to its service. nova-nix self install --daemon puts this release there, and nova-nix self uninstall --daemon removes that install, after which you can set up a store of your own"
              (refusalText OneUser InstalledForEveryUser)
          ],
      runTest "a question that takes nothing away takes Enter for yes" $
        allFailures
          [ assertEqual "prompts" ["Continue? [Y/n] ", "Continue? [y/N] "] (map questionPrompt [UnlessNo, OnlyOnYes]),
            assertEqual "yes" [True, True, True] (map (agreed UnlessNo) ["", "y", " YES\r"]),
            assertEqual "no" [False, False, False] (map (agreed UnlessNo) ["n", "no", "sure"]),
            assertEqual "Enter is no where something goes" False (agreed OnlyOnYes "")
          ],
      runTest "the command line takes the flags in any order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("self" : "install" : args))
          | (args, expected) <-
              [ ([], Right (Cli.CmdSelfInstall (WholeInstall OneUser) WhereFileVault AskFirst MakeChanges)),
                (["--yes"], Right (Cli.CmdSelfInstall (WholeInstall OneUser) WhereFileVault AssumeYes MakeChanges)),
                (["--daemon"], Right (Cli.CmdSelfInstall (WholeInstall EveryUser) WhereFileVault AskFirst MakeChanges)),
                (["--dry-run", "--daemon", "--yes"], Right (Cli.CmdSelfInstall (WholeInstall EveryUser) WhereFileVault AssumeYes DryRun)),
                (["--store-only"], Right (Cli.CmdSelfInstall StoreOnly WhereFileVault AskFirst MakeChanges)),
                (["--yes", "--store-only"], Right (Cli.CmdSelfInstall StoreOnly WhereFileVault AssumeYes MakeChanges)),
                (["--store-only", "--dry-run"], Right (Cli.CmdSelfInstall StoreOnly WhereFileVault AskFirst DryRun)),
                (["--store-only", "--daemon"], Left storeOfOneUser),
                (["--daemon", "--store-only"], Left storeOfOneUser)
              ]
          ]
    ]
  where
    storeOfOneUser = "self install: --store-only sets up the store of one user, so it does not go with --daemon"
    said wording found expected =
      assertEqual (T.unwords expected) (Right expected) (either (const (Left ())) (Right . wording) (installPlan (foundWith NoEveryUser found)))
    worded wording folder = either (const (Left ())) (Right . wording) (installPlan (installing folder))

-- ---------------------------------------------------------------------------
-- A real folder
-- ---------------------------------------------------------------------------

#if defined(mingw32_HOST_OS)

-- | Run a test on a new folder, removed afterwards, given the store directory
-- of a store below it.
onFolder :: String -> (FilePath -> FilePath -> IO a) -> IO a
onFolder name action = do
  temporary <- Dir.getTemporaryDirectory >>= Dir.canonicalizePath
  let base = temporary </> ("nova-nix-install-" <> name)
  bracket_
    (forceRemoveIfExists base >> Dir.createDirectory base)
    (forceRemoveIfExists base)
    (action base (base </> "nix" </> "store"))

testKey :: String
testKey = "Software\\nova-nix-test-install"

-- | Places of a store alone.
placesAt :: FilePath -> Places
placesAt storeDir =
  Places
    { placeStoreDir = storeDir,
      placeEveryUser = pure NoEveryUser,
      placeInstall = Nothing,
      placeVersion = release,
      placeRuns = \_ _ -> pure (Right ()),
      placeHive = UserHive,
      placeUninstallKey = testKey <> "\\listed",
      placeEnvironmentKey = testKey,
      placeVariables = Map.empty,
      placeTellPath = pure (),
      placeDaemon = Nothing
    }

storeMachine :: FilePath -> IO (Machine () Found Step)
storeMachine = machineAt (const (pure ())) . placesAt

-- | Look, plan and carry out, as the command does.
runAt :: FilePath -> IO (Either Text ([Step], Ended Step))
runAt = run . placesAt

run :: Places -> IO (Either Text ([Step], Ended Step))
run places = do
  machine <- machineAt (const (pure ())) places
  let planned = installPlan
  found <- machineLook machine ()
  case planned found of
    Left refusals -> pure (Left (T.intercalate "\n" (map (refusalText (maybe OneUser (const EveryUser) (placeDaemon places))) (NE.toList refusals))))
    Right plan -> do
      held <- holdUnchanged machine () (fmap planSteps . planned) (planSteps plan)
      case held of
        Left why -> pure (Left why)
        Right () -> do
          ended <- runSteps (machinePerform machine) (planSteps plan)
          machineLetGo machine
          pure (Right (planSteps plan, ended))

-- | The owner and DACL of an entry, a link's its own.
security :: FilePath -> IO (Maybe DirSecurity)
security path = fmap fst <$> readStoreDirectory path

-- | The entries a store's root is given, with the flags an entry of the root
-- or of a file below it has.
storeEntries :: Int -> IO (Maybe [AclEntry])
storeEntries flags = do
  whoami <- Proc.readProcess "whoami" ["/user", "/fo", "csv", "/nh"] ""
  let user = T.filter (`notElem` ("\"\r\n" :: String)) (T.takeWhileEnd (/= ',') (T.strip (T.pack whoami)))
      entry rights sid = AllowEntry (fromIntegral flags) rights <$> sidFromText sid
  pure (traverse (uncurry entry) [(0x1f01ff, user), (0x1f01ff, "S-1-5-18"), (0x1f01ff, "S-1-5-32-544"), (0x1200a9, "S-1-5-32-545")])

-- | @OBJECT_INHERIT_ACE@ and @CONTAINER_INHERIT_ACE@, and the flag of an
-- inherited entry (winnt.h).
passedDown, inherited :: Int
passedDown = 0x3
inherited = 0x10

icacls :: [String] -> IO ()
icacls args = () <$ Proc.readProcess "icacls" args ""

-- | A run over what is at the root is refused for the reason given, and the
-- security of each of the paths is what it was.
refusedUnchanged :: FilePath -> [FilePath] -> Text -> IO Bool
refusedUnchanged storeDir paths reason = runTestM ("refused, changing nothing: " <> reason) $ do
  before <- mapM security paths
  ran <- runAt storeDir
  after <- mapM security paths
  pure $
    assertEqual "refused" True (either (reason `T.isInfixOf`) (const False) ran)
      `andThen` assertEqual "read" True (all (/= Nothing) before)
      `andThen` assertEqual "security" before after

testSelfInstallIO :: IO [Bool]
testSelfInstallIO = do
  putStrLn "self install on Windows:"
  made <-
    runTestM "a root that is not there is made with its list, and a second run writes nothing" . onFolder "new" $ \base storeDir -> do
      let root = base </> "nix"
      ran <- runAt storeDir
      first <- security root
      wanted <- storeEntries passedDown
      protected <- ownStoreRootProtected storeDir
      again <- runAt storeDir
      second <- security root
      pure $
        assertEqual "ran" (Right ([MakeStoreRoot storeDir], Finished)) ran
          `andThen` assertEqual "list" wanted (dsDacl =<< first)
          `andThen` assertEqual "protected" True protected
          `andThen` assertEqual "owned" True (maybe False ((/= Nothing) . dsOwner) first)
          `andThen` assertEqual "again" (Right ([], Finished)) again
          `andThen` assertEqual "unchanged" first second
  putRightTest <-
    runTestM "a root with its parent's list is put right, and what is in it takes the list" . onFolder "open" $ \base storeDir -> do
      let root = base </> "nix"
          file = storeDir </> "kept"
      Dir.createDirectoryIfMissing True storeDir
      BS.writeFile file "kept"
      owner <- fmap (dsOwner =<<) (security root)
      ran <- runAt storeDir
      after <- security root
      wanted <- storeEntries passedDown
      below <- security file
      wantedBelow <- storeEntries inherited
      contents <- BS.readFile file
      pure $
        assertEqual "ran" (Right ([ProtectStoreRoot storeDir Nothing], Finished)) ran
          `andThen` assertEqual "list" wanted (dsDacl =<< after)
          `andThen` assertEqual "owner" owner (dsOwner =<< after)
          `andThen` assertEqual "below" wantedBelow (dsDacl =<< below)
          `andThen` assertEqual "contents" "kept" contents
  madeFirst <-
    runTestM "a root that something else makes first is judged, and put right where it is this user's" . onFolder "raced" $ \base storeDir -> do
      let root = base </> "nix"
      machine <- storeMachine storeDir
      Dir.createDirectory root
      done <- machinePerform machine (MakeStoreRoot storeDir)
      protected <- ownStoreRootProtected storeDir
      icacls [root, "/grant", "*S-1-1-0:(OI)(CI)(M)", "/q"]
      before <- security root
      refused <- machinePerform machine (MakeStoreRoot storeDir)
      after <- security root
      pure $
        assertEqual "done" (Right ()) done
          `andThen` assertEqual "protected" True protected
          `andThen` assertEqual "refused" True (either ("S-1-1-0 change it" `T.isInfixOf`) (const False) refused)
          `andThen` assertEqual "unchanged" before after
  cutShort <-
    runTestM "a run cut short once the root is made leaves nothing to do" . onFolder "cut" $ \base storeDir -> do
      createDirectoryWith StateAccess (base </> "nix")
      ran <- runAt storeDir
      pure $ assertEqual "ran" (Right ([], Finished)) ran
  link <- onFolder "link" $ \base storeDir -> do
    let root = base </> "nix"
        target = base </> "target"
    Dir.createDirectory target
    Proc.callCommand ("mklink /J \"" <> root <> "\" \"" <> target <> "\" >nul")
    refusedUnchanged storeDir [root, target] "is not a directory of its own"
  notFolder <- onFolder "file" $ \base storeDir -> do
    BS.writeFile (base </> "nix") "no folder"
    refusedUnchanged storeDir [base </> "nix"] "is not a directory of its own"
  owned <- onFolder "owned" $ \base storeDir -> do
    let other = storeDir </> "other"
    Dir.createDirectoryIfMissing True other
    icacls [other, "/setowner", "*S-1-5-19", "/q"]
    refusedUnchanged storeDir [base </> "nix", storeDir, other] "belongs to S-1-5-19"
  granted <- onFolder "granted" $ \base storeDir -> do
    let other = storeDir </> "other"
    Dir.createDirectoryIfMissing True other
    icacls [other, "/grant", "*S-1-1-0:(W)", "/q"]
    refusedUnchanged storeDir [base </> "nix", storeDir, other] "lets S-1-1-0 change it"
  unmounted <-
    runTestM "a folder where no volume is mounted is not written as one that has it" . onFolder "unmounted" $ \base storeDir -> do
      Dir.createDirectory (base </> "nix")
      before <- security (base </> "nix")
      written <- try (protectOwnStoreRoot (Just volume) storeDir)
      after <- security (base </> "nix")
      pure $
        assertEqual "refused" True (either (\failure -> "no longer mounted" `T.isInfixOf` T.pack (show (failure :: IOException))) (const False) written)
          `andThen` assertEqual "unchanged" before after
  noRoot <-
    runTestM "a step on a root that is not there fails and makes nothing" . onFolder "absent" $ \base storeDir -> do
      machine <- storeMachine storeDir
      -- The step judges as the one that makes the root does once it is made.
      done <- machinePerform machine (ProtectStoreRoot storeDir Nothing)
      volumeDone <- machinePerform machine (ProtectStoreRoot storeDir (Just volume))
      there <- Dir.doesPathExist (base </> "nix")
      pure $
        assertEqual "folder" (Left (absentRootText storeDir)) done
          `andThen` assertEqual "volume" (Left (absentRootText storeDir)) volumeDone
          `andThen` assertEqual "made" False there
  junction <-
    runTestM "a link at the root is not written through or to" . onFolder "junction" $ \base storeDir -> do
      let root = base </> "nix"
          target = base </> "target"
      Dir.createDirectory target
      Proc.callCommand ("mklink /J \"" <> root <> "\" \"" <> target <> "\" >nul")
      before <- mapM security [root, target]
      written <- try (protectOwnStoreRoot Nothing storeDir)
      after <- mapM security [root, target]
      pure $
        assertEqual "refused" True (either (\failure -> "is not a directory of its own" `T.isInfixOf` T.pack (show (failure :: IOException))) (const False) written)
          `andThen` assertEqual "read" True (all (/= Nothing) before)
          `andThen` assertEqual "unchanged" before after
  installed <- testInstall
  forEveryUser <- testDaemonInstall
  pure ([made, putRightTest, madeFirst, cutShort, link, notFolder, owned, granted, unmounted, noRoot, junction] <> installed <> forEveryUser)

-- ---------------------------------------------------------------------------
-- A release and an install
-- ---------------------------------------------------------------------------

-- | A release's files, each with what it holds.
releaseFiles :: [(FilePath, ByteString)]
releaseFiles =
  sort
    [ ("LICENSE", "licence"),
      ("NOTICE", "notice"),
      ("README.md", "readme"),
      ("THIRD-PARTY-NOTICES.txt", "third party"),
      ("bin\\nova-nix.exe", "this release"),
      ("bin\\nova-nix-sandbox.exe", "this helper"),
      ("share\\nova-nix\\nix\\fetchurl.nix", "fetchurl")
    ]

-- | What a folder may have beside a release it was unpacked in.
besideFiles :: [(FilePath, ByteString)]
besideFiles =
  [ ("theirs.txt", "theirs"),
    ("bin\\theirs.exe", "theirs"),
    ("share\\theirs", "theirs"),
    ("photos\\theirs", "theirs")
  ]

-- | An older release as the install script leaves it.
olderFiles :: [(FilePath, ByteString)]
olderFiles =
  [ ("bin\\nova-nix.exe", "older"),
    ("bin\\old-helper.exe", "older"),
    ("share\\nova-nix\\nix\\fetchurl.nix", "older"),
    ("uninstall.ps1", "function Invoke-InstallerAction")
  ]

writeFiles :: FilePath -> [(FilePath, ByteString)] -> IO ()
writeFiles folder = mapM_ $ \(path, contents) -> do
  Dir.createDirectoryIfMissing True (takeDirectory (folder </> path))
  BS.writeFile (folder </> path) contents

-- | Every file of a folder but the lock, with what it holds.
filesIn :: FilePath -> IO [(FilePath, ByteString)]
filesIn folder = sort <$> below ""
  where
    below path = do
      names <- Dir.listDirectory (folder </> path)
      fmap concat . mapM (entry . (if null path then id else (path </>))) $ filter (/= "upgrade.lock") names
    entry path = do
      isFolder <- Dir.doesDirectoryExist (folder </> path)
      if isFolder then below path else (\contents -> [(path, contents)]) <$> BS.readFile (folder </> path)

-- | Run a test on a new folder that holds a release, and on a new key, both
-- removed afterwards.  The test is given the folder and the places of an
-- install run from the release.
onRelease :: String -> (FilePath -> Places -> IO a) -> IO a
onRelease name action = do
  here <- Dir.getCurrentDirectory
  onFolder name $ \base storeDir -> do
    let places =
          (placesAt storeDir)
            { placeInstall = Just (base </> "install", base </> "release\\bin\\nova-nix.exe"),
              placeRuns = \_ program ->
                (\held -> if held == "this release" then Right () else Left "another release") <$> BS.readFile program,
              placeVariables = Map.fromList [(AnyCase "USERPROFILE", T.pack (base </> "home"))]
            }
    bracket_
      (removeKeyTree testKey >> makeKey testKey >> writeFiles (base </> "release") releaseFiles)
      (Dir.setCurrentDirectory here >> removeKeyTree testKey)
      (action base places)

-- | The places of an install run from the installed program.
fromInside :: FilePath -> Places -> Places
fromInside base places = places {placeInstall = Just (base </> "install", base </> "install\\bin\\nova-nix.exe")}

binOf :: FilePath -> Text
binOf base = T.pack (base </> "install\\bin")

listedValues :: Places -> IO Bool
listedValues places = do
  let bytes = sum (map (BS.length . snd) releaseFiles)
      wanted = appEntry (maybe OneUser (const EveryUser) (placeDaemon places)) release (maybe "" fst (placeInstall places)) (fromIntegral ((bytes + 1023) `div` 1024))
  there <- mapM (readValue (placeUninstallKey places) . fst) wanted
  pure (there == map (Just . snd) wanted)

-- | Hold a file open while an action runs, sharing it as given.
holding :: FilePath -> ShareMode -> IO a -> IO a
holding path sharing action =
  bracket (createFile path gENERIC_READ sharing Nothing oPEN_EXISTING 0 Nothing) closeHandle (const action)

testInstall :: IO [Bool]
testInstall =
  sequence
    [ runTestM "a first install puts the release, the entry and the Path in place, and a second run has no step" . onRelease "first" $ \base places -> do
        let root = base </> "install"
        writeValue testKey "Path" (expandingValue "C:\\mine;%X%")
        writeFiles (base </> "release") besideFiles
        let readOnly = base </> "release\\LICENSE"
        Dir.getPermissions readOnly >>= Dir.setPermissions readOnly . Dir.setOwnerWritable False
        told <- newIORef (0 :: Int)
        let telling = places {placeTellPath = modifyIORef' told (+ 1)}
        ran <- run telling
        files <- filesIn root
        folders <- sort <$> Dir.listDirectory root
        path <- readValue testKey "Path"
        listed <- listedValues places
        broadcasts <- readIORef told
        again <- run telling
        pure $
          assertEqual "ran" (Right (Finished, 4)) (fmap (\(steps, ended) -> (ended, length steps)) ran)
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "folders" ["LICENSE", "NOTICE", "README.md", "THIRD-PARTY-NOTICES.txt", "bin", "share", "upgrade.lock"] folders
            `andThen` assertEqual "Path" (Just (expandingValue (T.intercalate ";" ["%USERPROFILE%\\.nix-profile\\bin", binOf base, "C:\\mine", "%X%"]))) path
            `andThen` assertEqual "listed" True listed
            `andThen` assertEqual "broadcasts" 1 broadcasts
            `andThen` assertEqual "again" (Right ([PlaceRelease release (base </> "release") root Unserved], Finished)) again,
      runTestM "an install over one of the script's puts its release there and removes uninstall.ps1" . onRelease "over" $ \base places -> do
        let root = base </> "install"
        writeFiles root olderFiles
        writeValue testKey "Path" (textValue "C:\\mine")
        ran <- run places
        files <- filesIn root
        listed <- listedValues places
        path <- readValue testKey "Path"
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "listed" True listed
            `andThen` assertEqual "Path" (Just (expandingValue (T.intercalate ";" ["%USERPROFILE%\\.nix-profile\\bin", binOf base, "C:\\mine"]))) path,
      runTestM "a run from the installed program places no file and repairs the rest" . onRelease "repair" $ \base places -> do
        writeFiles (base </> "install") releaseFiles
        ran <- run (fromInside base places)
        files <- filesIn (base </> "install")
        listed <- listedValues places
        pure $
          assertEqual "ran" (Right ([MakeStoreRoot (placeStoreDir places), ListApp release (base </> "install"), AddToPath ("%USERPROFILE%\\.nix-profile\\bin" NE.:| [binOf base])], Finished)) ran
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "listed" True listed,
      runTestM "a look from inside notes a file that is missing, and an install listed elsewhere" . onRelease "partly" $ \base places -> do
        writeFiles (base </> "install") (filter ((/= "NOTICE") . fst) releaseFiles)
        writeFiles (base </> "old") releaseFiles
        makeKey (placeUninstallKey places)
        writeValue (placeUninstallKey places) "InstallLocation" (textValue (T.pack (base </> "old")))
        machine <- machineAt (const (pure ())) (fromInside base places)
        found <- machineLook machine ()
        let notes = either (const []) planNotes (installPlan found)
        pure $
          assertEqual "missing" True (any ("may be missing" `T.isInfixOf`) notes)
            `andThen` assertEqual "elsewhere" True (any (T.pack (base </> "old") `T.isInfixOf`) notes),
      runTestM "a file held open during the exchange leaves the old release whole" . onRelease "held" $ \base places -> do
        let root = base </> "install"
        writeFiles root olderFiles
        ran <- holding (root </> "share\\nova-nix\\nix\\fetchurl.nix") fILE_SHARE_READ (run places)
        files <- filesIn root
        arriving <- Dir.doesPathExist (root </> "next")
        pure $
          assertEqual "stopped" True (either (const False) (stoppedAtPlacing . snd) ran)
            `andThen` assertEqual "files" olderFiles files
            `andThen` assertEqual "nothing arriving" False arriving,
      runTestM "a release that cannot be copied whole is not exchanged in" . onRelease "partial" $ \base places -> do
        let root = base </> "install"
        writeFiles root olderFiles
        machine <- machineAt (const (pure ())) places
        done <-
          holding (base </> "release\\share\\nova-nix\\nix\\fetchurl.nix") fILE_SHARE_NONE $
            machinePerform machine (PlaceRelease release (base </> "release") root Unserved)
        files <- filesIn root
        arriving <- Dir.doesPathExist (root </> "next")
        pure $
          assertEqual "refused" True (either (const True) (const False) done)
            `andThen` assertEqual "files" olderFiles files
            `andThen` assertEqual "nothing arriving" False arriving,
      runTestM "an entry of the Path that is listed in another spelling stays where it is" . onRelease "spelled" $ \base places -> do
        let spelled = T.toUpper (T.pack (base </> "home\\.nix-profile\\bin")) <> "\\"
        writeValue testKey "Path" (expandingValue ("C:\\mine;" <> spelled))
        void (run places)
        path <- readValue testKey "Path"
        pure $ assertEqual "Path" (Just (expandingValue (T.intercalate ";" [binOf base, "C:\\mine", spelled]))) path,
      runTestM "a Path that is no text is noted and not written over" . onRelease "no-text" $ \_ places -> do
        writeValue testKey "Path" (dwordValue 5)
        ran <- run places
        path <- readValue testKey "Path"
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "no Path step" (Right False) (any addsToPath . fst <$> ran)
            `andThen` assertEqual "Path" (Just (dwordValue 5)) path,
      runTestM "a release that lacks a file is refused, naming it, before anything changes" . onRelease "lacking" $ \base places -> do
        Dir.removeFile (base </> "release\\NOTICE")
        Dir.removeFile (base </> "release\\share\\nova-nix\\nix\\fetchurl.nix")
        ran <- run places
        made <- mapM (Dir.doesPathExist . (base </>)) ["nix", "install\\bin\\nova-nix.exe"]
        pure $
          assertEqual "named" True (either (\why -> all (`T.isInfixOf` why) ["NOTICE", "share\\nova-nix\\nix\\fetchurl.nix", "unpack the release again"]) (const False) ran)
            `andThen` assertEqual "made" [False, False] made,
      runTestM "a release with a folder that is a link is copied whole, as files" . onRelease "linked" $ \base places -> do
        let folder = base </> "release\\share\\nova-nix"
            target = base </> "kept"
        Dir.renameDirectory folder target
        Proc.callCommand ("mklink /J \"" <> folder <> "\" \"" <> target <> "\" >nul")
        ran <- run places
        files <- filesIn (base </> "install")
        link <- Dir.pathIsSymbolicLink (base </> "install\\share\\nova-nix")
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "link" False link,
      runTestM "a file that goes before it is copied stops the step" . onRelease "gone" $ \base places -> do
        let root = base </> "install"
        writeFiles root olderFiles
        machine <- machineAt (const (pure ())) places
        Dir.removeFile (base </> "release\\NOTICE")
        done <- machinePerform machine (PlaceRelease release (base </> "release") root Unserved)
        files <- filesIn root
        pure $
          assertEqual "refused" True (either ("no longer has NOTICE" `T.isInfixOf`) (const False) done)
            `andThen` assertEqual "files" olderFiles files,
      runTestM "a first install that was cut short before its program arrived is gone on with" . onRelease "arriving" $ \base places -> do
        let root = base </> "install"
        writeFiles root [("next\\release\\LICENSE", "half"), ("upgrade.lock", ""), ("share\\half", "half")]
        Dir.createDirectory (root </> "bin")
        ran <- run places
        files <- filesIn root
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "files" releaseFiles files,
      runTestM "a folder of something else, and a program of no release, are refused and nothing is made" . onRelease "refused" $ \base places -> do
        writeFiles (base </> "install") [("theirs", "theirs")]
        other <- run places
        loose <- run places {placeInstall = Just (base </> "install", base </> "release\\nova-nix.exe")}
        files <- filesIn (base </> "install")
        storeMade <- Dir.doesPathExist (base </> "nix")
        pure $
          assertEqual "not an install" True (either ("does not hold" `T.isInfixOf`) (const False) other)
            `andThen` assertEqual "no release" True (either ("nor the program of a release" `T.isInfixOf`) (const False) loose)
            `andThen` assertEqual "files" [("theirs", "theirs")] files
            `andThen` assertEqual "store" False storeMade,
      runTestM "a run waits for no other that holds the lock of the install, and changes nothing" . onRelease "locked" $ \base places -> do
        let root = base </> "install"
        writeFiles root olderFiles
        ran <- withFileLock (root </> "upgrade.lock") Exclusive (const (run places))
        files <- filesIn root
        pure $
          assertEqual "refused" True (either ("another run" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "files" olderFiles files
    ]
  where
    stoppedAtPlacing = \case
      Stopped _ PlaceRelease {} _ _ -> True
      _ -> False
    addsToPath = \case
      AddToPath _ -> True
      _ -> False

-- ---------------------------------------------------------------------------
-- An install for every user
-- ---------------------------------------------------------------------------

-- | A service of the test's own: the command line it is registered with, where
-- it is, the release it runs, where it runs, and whether it starts.
data TestService = TestService
  { registeredAs :: IORef (Maybe String),
    runningAs :: IORef (Maybe Text),
    starts :: IORef Bool
  }

-- | The release that a program of the test's is.
releaseIn :: FilePath -> IO Text
releaseIn program =
  (\held -> if held == "this release" then "nova-nix 1.2.0.0" else "nova-nix 1.1.0.0") <$> BS.readFile program

-- | The places of an install for every user run from the release, with a
-- service of the test's own.
forEveryUserAt :: FilePath -> Places -> TestService -> Places
forEveryUserAt base places service =
  places
    { placeDaemon =
        Just
          DaemonPlaces
            { daemonOwnInstall = pure False,
              daemonRegistered = readIORef (registeredAs service),
              daemonServes = const $ do
                named <- (>>= installedStore) <$> readIORef (registeredAs service)
                Right . found named <$> readIORef (runningAs service),
              daemonSteps = \root _ _ -> stepsIn root,
              daemonLongPathKey = testKey <> "\\long"
            }
    }
  where
    found named running = FoundService (maybe NotRunning Answering running) (fromMaybe (placeStoreDir places) named) defaultPoolSizes
    stepsIn root =
      Service
        { called = "",
          leftDown = "",
          disableIt = pure (Right (pure (Right ()))),
          stopIt = do
            ran <- readIORef (runningAs service)
            writeIORef (runningAs service) Nothing
            pure (Right (maybe ServiceNotRunning (const ServiceRunning) ran)),
          setItUp = do
            writeIORef (runningAs service) Nothing
            writeIORef (registeredAs service) (Just (serviceCommandLine (root </> "bin\\nova-nix.exe") (base </> "nix\\store")))
            pure (Right ()),
          setOldUp = do
            writeIORef (runningAs service) Nothing
            writeIORef (registeredAs service) (Just (serviceCommandLine (root </> "bin\\nova-nix.exe") (base </> "nix\\store")))
            pure (Right ()),
          startOld = start root,
          startNew = start root,
          byHand = pure "",
          wholeAgain = ""
        }
    start root = do
      does <- readIORef (starts service)
      if does
        then do
          releaseIn (root </> "bin\\nova-nix.exe") >>= writeIORef (runningAs service) . Just
          pure (Right ())
        else pure (Left "it does not start")

-- | Run a test on a release, with an install for every user run from it and a
-- service that is not registered.
onService :: String -> (FilePath -> Places -> TestService -> IO a) -> IO a
onService name action = onRelease name $ \base places -> do
  service <- TestService <$> newIORef Nothing <*> newIORef Nothing <*> newIORef True
  makeKey (testKey <> "\\long")
  writeValue testKey "Path" (expandingValue "C:\\mine")
  action base (forEveryUserAt base places service) service

-- | An older install for every user, listed and on the Path, with a service
-- that runs it or is stopped.
olderServed :: FilePath -> Places -> TestService -> Bool -> IO ()
olderServed base places service running = do
  let root = base </> "install"
  writeFiles root olderFiles
  writeIORef (registeredAs service) (Just (serviceCommandLine (root </> "bin\\nova-nix.exe") (base </> "nix\\store")))
  writeIORef (runningAs service) (if running then Just "nova-nix 1.1.0.0" else Nothing)
  makeKey (placeUninstallKey places)
  writeValue (placeUninstallKey places) "InstallLocation" (textValue (T.pack root))
  writeValue testKey "Path" (expandingValue (T.intercalate ";" ["C:\\mine", "%USERPROFILE%\\.nix-profile\\bin", binOf base]))

testDaemonInstall :: IO [Bool]
testDaemonInstall =
  sequence
    [ runTestM "a first install for every user sets the service up, turns long paths on and adds to the end of the Path" . onService "daemon-first" $ \base places service -> do
        let root = base </> "install"
        checks <- newIORef (0 :: Int)
        ran <- run places {placeRuns = \found program -> modifyIORef' checks (+ 1) *> placeRuns places found program}
        checked <- readIORef checks
        files <- filesIn root
        listed <- listedValues places
        path <- readValue testKey "Path"
        long <- readValue (testKey <> "\\long") "LongPathsEnabled"
        running <- readIORef (runningAs service)
        again <- run places {placeInstall = Just (root, root </> "bin\\nova-nix.exe")}
        pure $
          assertEqual "ran" (Right (Finished, 5)) (fmap (\(steps, ended) -> (ended, length steps)) ran)
            `andThen` assertEqual "checks of the release" 1 checked
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "listed" True listed
            `andThen` assertEqual "Path" (Just (expandingValue (T.intercalate ";" ["C:\\mine", "%USERPROFILE%\\.nix-profile\\bin", binOf base]))) path
            `andThen` assertEqual "long paths" (Just (dwordValue 1)) long
            `andThen` assertEqual "running" (Just "nova-nix 1.2.0.0") running
            `andThen` assertEqual "again" (Right ([], Finished)) again,
      runTestM "a release over a service that runs is exchanged in with the service started again" . onService "daemon-over" $ \base places service -> do
        olderServed base places service True
        ran <- run places
        files <- filesIn (base </> "install")
        running <- readIORef (runningAs service)
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "running" (Just "nova-nix 1.2.0.0") running,
      runTestM "a release over a service stopped on purpose leaves it stopped" . onService "daemon-stopped" $ \base places service -> do
        olderServed base places service False
        ran <- run places
        files <- filesIn (base </> "install")
        running <- readIORef (runningAs service)
        pure $
          assertEqual "ran" (Right Finished) (snd <$> ran)
            `andThen` assertEqual "files" releaseFiles files
            `andThen` assertEqual "running" Nothing running,
      runTestM "a release over a service that a stopped run left takes the entry out with the exchange" . onService "daemon-unfinished" $ \base places service -> do
        let root = base </> "install"
        olderServed base places service False
        Dir.createDirectory (root </> "next")
        machine <- machineAt (const (pure ())) places
        done <- machinePerform machine (PlaceRelease release (base </> "release") root ServedUnfinished)
        files <- filesIn root
        listed <- readValue (placeUninstallKey places) "InstallLocation"
        pure $
          assertEqual "done" (Right ()) done
            -- The script goes with the entry that is written after.
            `andThen` assertEqual "files" releaseFiles (filter ((/= "uninstall.ps1") . fst) files)
            `andThen` assertEqual "not listed" Nothing listed,
      runTestM "a release that cannot set the service up changes nothing, and leaves no folder of a first install" . onService "daemon-refused" $ \base places service -> do
        let cannot = places {placeRuns = \_ _ -> pure (Left "it cannot")}
        first <- run cannot
        made <- Dir.doesPathExist (base </> "install")
        olderServed base places service True
        over <- run cannot
        files <- filesIn (base </> "install")
        -- The release is in place and its service runs an older one.
        writeFiles (base </> "install") releaseFiles
        setUp <- run cannot {placeInstall = Just (base </> "install", base </> "install" </> "bin\\nova-nix.exe")}
        listed <- readValue (placeUninstallKey places) "InstallLocation"
        running <- readIORef (runningAs service)
        pure $
          assertEqual "stopped" [True, True, True] (map (either (const False) (stoppedSaying "it cannot" . snd)) [first, over, setUp])
            `andThen` assertEqual "still listed" (Just (textValue (T.pack (base </> "install")))) listed
            `andThen` assertEqual "made" False made
            `andThen` assertEqual "files" olderFiles files
            `andThen` assertEqual "running" (Just "nova-nix 1.1.0.0") running,
      runTestM "a service that does not start leaves no entry, and the next run sets it up again" . onService "daemon-start" $ \base places service -> do
        let root = base </> "install"
            installed = places {placeInstall = Just (root, root </> "bin\\nova-nix.exe")}
        writeIORef (starts service) False
        failed <- run places
        listed <- readValue (placeUninstallKey places) "InstallLocation"
        writeIORef (starts service) True
        again <- run installed
        running <- readIORef (runningAs service)
        relisted <- listedValues places
        pure $
          assertEqual "stopped" True (either (const False) (stoppedSaying "it does not start" . snd) failed)
            `andThen` assertEqual "not listed" Nothing listed
            `andThen` assertEqual "ran" (Right Finished) (snd <$> again)
            `andThen` assertEqual "running" (Just "nova-nix 1.2.0.0") running
            `andThen` assertEqual "listed" True relisted,
      runTestM "a listed install whose service is another release loses its entry until the service starts" . onService "daemon-behind" $ \base places service -> do
        let root = base </> "install"
            installed = places {placeInstall = Just (root, root </> "bin\\nova-nix.exe")}
        olderServed base places service True
        writeFiles root releaseFiles
        writeIORef (starts service) False
        failed <- run installed
        listed <- readValue (placeUninstallKey places) "InstallLocation"
        writeIORef (starts service) True
        again <- run installed
        running <- readIORef (runningAs service)
        relisted <- listedValues places
        pure $
          assertEqual "stopped" True (either (const False) (stoppedSaying "it does not start" . snd) failed)
            `andThen` assertEqual "not listed" Nothing listed
            `andThen` assertEqual "ran" (Right Finished) (snd <$> again)
            `andThen` assertEqual "running" (Just "nova-nix 1.2.0.0") running
            `andThen` assertEqual "listed" True relisted,
      runTestM "a long path setting that cannot be written is said, and the step is done" . onService "daemon-long" $ \_ places _ -> do
        said <- newIORef []
        let unwritable = places {placeDaemon = (\daemon -> daemon {daemonLongPathKey = testKey <> "\\absent"}) <$> placeDaemon places}
        machine <- machineAt (\line -> modifyIORef' said (line :)) unwritable
        done <- machinePerform machine TurnOnLongPaths
        heard <- readIORef said
        pure $
          assertEqual "done" (Right ()) done
            `andThen` assertEqual "said" True (any ("could not be turned on" `T.isInfixOf`) heard),
      runTestM "a service that runs another program is refused" . onService "daemon-another" $ \base places service -> do
        writeIORef (registeredAs service) (Just (serviceCommandLine "C:\\elsewhere\\nova-nix.exe" (base </> "nix\\store")))
        ran <- run places
        made <- Dir.doesPathExist (base </> "install")
        pure $
          assertEqual "refused" True (either ("does not serve a store with" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "made" False made,
      runTestM "a service that serves a store elsewhere is installed over, and set up for that store" . onService "daemon-elsewhere" $ \base places service -> do
        let root = base </> "install"
            elsewhere = base </> "elsewhere\\store"
        olderServed base places service False
        writeIORef (registeredAs service) (Just (serviceCommandLine (root </> "bin\\nova-nix.exe") elsewhere))
        Dir.createDirectory (root </> "next")
        ran <- run places
        pure $
          assertEqual "set up for" (Right [elsewhere]) (fmap (\(steps, _) -> [dir | SetUpService _ _ dir <- steps]) ran)
            `andThen` assertEqual "ran" (Right Finished) (snd <$> ran)
    ]
  where
    stoppedSaying text = \case
      Stopped _ _ why _ -> text `T.isInfixOf` why
      Finished -> False

#else

testSelfInstallIO :: IO [Bool]
testSelfInstallIO = pure []

#endif
