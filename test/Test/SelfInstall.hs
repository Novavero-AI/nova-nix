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
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (Version, makeVersion)
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Exchange (InstallState (..))
import Nix.Cli.Self.Plan (Confirmation (..), Consent (..), EveryUser (..), agreed, questionPrompt)
import Nix.Cli.Self.Windows.InstallPlan
  ( Found (..),
    InstallFolder (..),
    Listing (..),
    Plan,
    ProgramFound (..),
    Refusal (..),
    RootFound (..),
    Scope (..),
    Step (..),
    appEntry,
    describeStep,
    finishedLines,
    installPlan,
    nothingLines,
    ownStoreText,
    planNotes,
    planSteps,
    questionLines,
    refusalText,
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
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Nix.Cli.Self.Run (Ended (..), Machine (..), holdUnchanged, runSteps)
import Nix.Cli.Self.Windows.Install (Places (..), machineAt)
import Nix.Cli.Self.Windows.InstallPlan (absentRootText)
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.Registry (expandingValue)
import Nix.Pc.Win32 (makeKey, readValue, removeKeyTree, writeValue)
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
foundWith everyUser root = Found store everyUser root Nothing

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
      installPlace = Uninstall.NoFolder,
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
    { installPlace = Uninstall.HoldsInstall,
      installListing = ListedRight,
      installPathLacks = Just []
    }

-- | The same, looked at by its own program.
inside :: InstallFolder
inside = whole {installProgram = InstalledProgram Whole}

installing :: InstallFolder -> Found
installing folder = Found store NoEveryUser RootProtected (Just folder)

placed, listedApp :: Step
placed = PlaceRelease release releaseFolder installFolder
listedApp = ListApp release installFolder

pathAdded :: Step
pathAdded = AddToPath (profileEntry NE.:| [binEntry])

installs :: [(Text, Found, Either [Refusal] [Step])]
installs =
  [ ("nothing installed", (installing absent) {foundRoot = NoRoot}, Right [placed, MakeStoreRoot store, listedApp, pathAdded]),
    ("all in place, from the release", installing whole, Right [placed]),
    ("all in place, from inside", installing inside, Right []),
    ("an entry that is not this install's", installing whole {installListing = ListedOtherwise}, Right [placed, listedApp]),
    ("the installed program", installing inside {installPathLacks = Just [binEntry]}, Right [AddToPath (pure binEntry)]),
    ("a Path that is no text", installing inside {installPathLacks = Nothing}, Right []),
    ("something else in the place", installing absent {installPlace = Uninstall.HoldsSomethingElse}, Left [NotAnInstall installFolder]),
    ("no release", installing absent {installProgram = LooseProgram "C:\\x\\nova-nix.exe"}, Left [NoRelease "C:\\x\\nova-nix.exe"]),
    ("a release that lacks a file", installing absent {installProgram = ReleaseProgram releaseFolder ["NOTICE"]}, Left [IncompleteRelease releaseFolder (pure "NOTICE")]),
    ( "every reason at once",
      (installing absent {installPlace = Uninstall.HoldsSomethingElse, installProgram = LooseProgram "p"}) {foundEveryUser = HasEveryUser, foundRoot = RootRefused grants},
      Left [InstalledForEveryUser, StoreUntrusted "C:\\nix lets S-1-1-0 change it", NotAnInstall installFolder, NoRelease "p"]
    )
  ]

-- ---------------------------------------------------------------------------
-- A model of a machine
-- ---------------------------------------------------------------------------

-- | A machine as far as an install and an uninstall change it.  The files are
-- those of the install's folder, if it is there, 'CutShort' where a release
-- arrived in part.
data World = World
  { worldStore :: RootFound,
    worldFiles :: Maybe InstallState,
    worldScript :: Bool,
    worldListing :: Maybe Listing,
    worldPath :: [Text]
  }
  deriving (Eq, Show)

-- | Which program a run is of.
data From = Unpacked | Inside
  deriving (Eq, Show)

foundBy :: From -> World -> Found
foundBy from world =
  (installing folder) {foundRoot = worldStore world}
  where
    folder =
      absent
        { installPlace = maybe Uninstall.NoFolder (const Uninstall.HoldsInstall) (worldFiles world),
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
  PlaceRelease {} -> world {worldFiles = Just Whole}
  ListApp _ _ -> world {worldListing = Just ListedRight, worldScript = False}
  AddToPath entries -> world {worldPath = NE.toList entries <> worldPath world}

-- | What a step leaves that is cut short part of the way.
cutShortAt :: World -> Step -> World
cutShortAt world = \case
  MakeStoreRoot _ -> world {worldStore = RootOpen Nothing}
  PlaceRelease {} -> world {worldFiles = Just CutShort}
  ListApp _ _ -> world {worldListing = Just ListedOtherwise}
  _ -> world

planFor :: From -> World -> Either (NE.NonEmpty Refusal) Plan
planFor from = installPlan . foundBy from

installedIn :: From -> World -> World
installedIn from world = either (const world) (foldl' applied world . planSteps) (planFor from world)

-- | An uninstall with the store, over the same machine.
uninstalledIn :: World -> World
uninstalledIn world = either (const world) (foldl' removed world . Uninstall.planSteps) (Uninstall.uninstallPlan Uninstall.OneUser Uninstall.RemoveStore found)
  where
    found =
      Uninstall.Found
        { Uninstall.foundRoot = installFolder,
          Uninstall.foundOwn = maybe Uninstall.NoFolder (const Uninstall.HoldsInstall) (worldFiles world),
          Uninstall.foundOtherInstall = False,
          Uninstall.foundService = Right (Described [] []),
          Uninstall.foundStoreDir = store,
          Uninstall.foundStore = if worldStore world == NoRoot then Uninstall.NoStoreRoot else Uninstall.RootWithoutStore,
          Uninstall.foundPath = Uninstall.PathEntries (filter (`elem` worldPath world) [profileEntry, binEntry]),
          Uninstall.foundListed = installFolder <$ worldListing world,
          Uninstall.foundSettings = Uninstall.NoSettings,
          Uninstall.foundProgram = Uninstall.FromElsewhere
        }
    removed now = \case
      Uninstall.GiveSettingsBack -> now
      Uninstall.TakeDownService -> now
      Uninstall.RemoveStoreTree _ -> now {worldStore = NoRoot}
      Uninstall.RemoveUserState -> now
      Uninstall.EditPath _ entries -> now {worldPath = filter (`notElem` NE.toList entries) (worldPath now)}
      Uninstall.RemoveFiles _ -> now
      Uninstall.UnlistApp -> now {worldListing = Nothing}
      Uninstall.RemoveProgram _ -> now {worldFiles = Nothing, worldScript = False}

genOthers :: QC.Gen [Text]
genOthers = QC.listOf (QC.elements ["", "C:\\mine", "%X%\\bin"])

-- | A machine and a program to run on it, the installed one only where there
-- are files.
genWorld :: QC.Gen (From, World)
genWorld = do
  files <- QC.elements [Nothing, Just Whole, Just CutShort]
  world <-
    World
      <$> QC.elements [NoRoot, RootOpen Nothing, RootProtected]
      <*> pure files
      <*> QC.elements (False : [True | isJust files])
      <*> QC.elements [Nothing, Just ListedRight, Just ListedOtherwise]
      <*> ((<>) <$> QC.sublistOf [profileEntry, binEntry] <*> genOthers)
  from <- QC.elements (Unpacked : [Inside | isJust files])
  pure (from, world)

-- | A second run changes nothing: it has no step from inside, and from the
-- release it only places the files again.
prop_twiceIsOnce :: QC.Property
prop_twiceIsOnce = QC.forAll genWorld $ \(from, world) ->
  let once = installedIn from world
      again = case from of
        Unpacked -> [placed]
        Inside -> []
   in QC.conjoin [installedIn from once QC.=== once, fmap planSteps (planFor from once) QC.=== Right again]

prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame = QC.forAll genWorld $ \(from, world) ->
  case planFor from world of
    Left refusals -> QC.counterexample (show refusals) False
    Right plan ->
      QC.conjoin
        [ QC.counterexample (show (done, partly)) (installedIn from partly QC.=== installedIn from world)
        | (done, rest) <- [splitAt at (planSteps plan) | at <- [0 .. length (planSteps plan)]],
          let before = foldl' applied world done,
          partly <- before : [cutShortAt before next | next <- take 1 rest]
        ]

-- | An uninstall of a whole install, and of a first one that was cut short,
-- gives back the machine that had nothing.
prop_uninstallGivesBack :: QC.Property
prop_uninstallGivesBack = QC.forAll genOthers $ \others ->
  let bare = World NoRoot Nothing False Nothing others
   in QC.conjoin (map (\left -> uninstalledIn left QC.=== bare) [installedIn Unpacked bare, cutShortAt bare placed])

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
      runTest "the words of an install" $
        allFailures
          [ assertEqual
              "steps"
              [ "put nova-nix 1.2.0.0 in " <> T.pack installFolder,
                "add nova-nix to Installed apps",
                "add %USERPROFILE%\\.nix-profile\\bin and " <> binEntry <> " to your Path"
              ]
              (map describeStep [placed, listedApp, pathAdded]),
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
          (appEntry release "C:\\a b" 7),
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
              (map describeStep [MakeStoreRoot store, ProtectStoreRoot store Nothing, ProtectStoreRoot store (Just volume)]),
            said questionLines NoRoot ["This sets up the store:", "  make C:\\nix for the store, which only you, SYSTEM and Administrators can change"],
            said finishedLines NoRoot ["C:\\nix is ready for your store."],
            said nothingLines RootProtected ["C:\\nix already has the access list of your store; nothing was changed."],
            assertEqual
              "every user"
              "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with nova-nix self uninstall --daemon, from a terminal started as an administrator, before setting up a store of your own"
              (refusalText InstalledForEveryUser)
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
              [ ([], Right (Cli.CmdSelfInstall WholeInstall AskFirst MakeChanges)),
                (["--yes"], Right (Cli.CmdSelfInstall WholeInstall AssumeYes MakeChanges)),
                (["--store-only"], Right (Cli.CmdSelfInstall StoreOnly AskFirst MakeChanges)),
                (["--yes", "--store-only"], Right (Cli.CmdSelfInstall StoreOnly AssumeYes MakeChanges)),
                (["--store-only", "--dry-run"], Right (Cli.CmdSelfInstall StoreOnly AskFirst DryRun)),
                (["--store-only", "--daemon"], Left "unknown self install argument: --daemon")
              ]
          ]
    ]
  where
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
      placeRuns = const (pure (Right ())),
      placeUninstallKey = testKey <> "\\listed",
      placeEnvironmentKey = testKey,
      placeVariables = Map.empty,
      placeTellPath = pure ()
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
    Left refusals -> pure (Left (T.intercalate "\n" (map refusalText (NE.toList refusals))))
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
  pure ([made, putRightTest, madeFirst, cutShort, link, notFolder, owned, granted, unmounted, noRoot, junction] <> installed)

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
              placeRuns = \program ->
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
      wanted = appEntry release (maybe "" fst (placeInstall places)) (fromIntegral ((bytes + 1023) `div` 1024))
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
            `andThen` assertEqual "again" (Right ([PlaceRelease release (base </> "release") root], Finished)) again,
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
            machinePerform machine (PlaceRelease release (base </> "release") root)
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
        done <- machinePerform machine (PlaceRelease release (base </> "release") root)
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

#else

testSelfInstallIO :: IO [Bool]
testSelfInstallIO = pure []

#endif
