{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self uninstall@: the plans and their words
-- ("Nix.Cli.Self.Windows.Plan"), the order they are carried out in
-- ("Nix.Cli.Self.Run") over a model of a machine, and on Windows the steps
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

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Self.Plan (Confirmation (..), Consent (..), EveryUser (..), agreed, everyUserOf, stoppedWith)
import Nix.Cli.Self.Run (Ended (..), runSteps)
import Nix.Cli.Self.Windows.Plan
  ( Folder (..),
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
    pathEntriesIn,
    pathWithout,
    planNotes,
    planPreviewNotes,
    planSteps,
    profilePathEntry,
    questionLines,
    refusalText,
    refusedLines,
    uninstallPlan,
    userFolders,
  )
import Nix.Pc.AnyCase (AnyCase (..))
import Nix.Pc.PathList (Variables)
import Nix.Profile.Generation (Changes (..))
import System.Exit (ExitCode (..), exitWith)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC
#if defined(mingw32_HOST_OS)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay, throwTo, tryPutMVar)
import Control.Exception (AsyncException (..), IOException, bracket, bracket_, finally, try)
import Control.Monad (unless, void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Nix.Cli.Self.Run (Machine (..), holdUnchanged)
import Nix.Cli.Self.Windows (Places (..), installAt, machineAt, userPathVariables)
import Nix.Pc (Session (..), giveBack, switchTo)
import Nix.Pc.Compare (HandChanges (..))
import Nix.Pc.Packages (Supply (..))
import qualified Nix.Pc.Plan as Pc
import Nix.Pc.ProfilePath (recordedPath)
import Nix.Pc.Registry (dwordValue, expandingValue, recordedPlace, textValue)
import qualified Nix.Pc.Run as PcRun
import Nix.Pc.Windows (PcPlaces (..), withPcSession)
import Nix.Store.Path (windowsStoreDir)
import Nix.Pc.Win32 (keyThere, makeKey, readValue, removeKeyTree, writeValue)
import qualified System.Directory as Dir
import System.Environment (getEnv, getExecutablePath)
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
      foundEveryUser = NoEveryUser,
      foundStoreDir = T.unpack store,
      foundStore = StoreThere,
      foundPath = PathEntries [profileEntry, binEntry],
      foundListed = Just (T.unpack root),
      foundSettings = NoSettings,
      foundProgram = FromElsewhere
    }

-- | A machine with nothing of nova-nix.
bare :: Found
bare = installed {foundOwn = NoFolder, foundStore = NoStoreRoot, foundPath = PathEntries [], foundListed = Nothing}

stepsOf :: StoreFate -> Found -> Either [Refusal] [Step]
stepsOf fate found = either (Left . NE.toList) (Right . planSteps) (uninstallPlan fate found)

programSteps :: [Step]
programSteps =
  [ EditPath (profileEntry :| [binEntry]),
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
    ("an entry for another folder stays", KeepStore, installed {foundListed = Just "D:\\nova-nix"}, Right [EditPath (profileEntry :| [binEntry]), RemoveFiles (T.unpack root), RemoveProgram (T.unpack root)]),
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
    ("an install for every user alone", KeepStore, bare {foundEveryUser = HasEveryUser}, Left [InstalledForEveryUser]),
    ("an install for every user beside one for this user", KeepStore, installed {foundEveryUser = HasEveryUser}, Right programSteps),
    ("the store of an install for every user", RemoveStore, installed {foundEveryUser = HasEveryUser}, Left [InstalledForEveryUser]),
    ("a program in the store that is to go", RemoveStore, installed {foundProgram = FromStore (Just "C:\\p.exe")}, Left [RunsFromStore (Just "C:\\p.exe")]),
    ("a program in the store that stays", KeepStore, installed {foundProgram = FromStore Nothing}, Right programSteps),
    ("a drive's root", KeepStore, installed {foundRoot = "D:\\", foundListed = Nothing, foundPath = PathEntries []}, Left [NotAnInstall "D:\\"]),
    ("a Path that is no text", KeepStore, installed {foundPath = PathNoText}, Right [RemoveFiles (T.unpack root), UnlistApp, RemoveProgram (T.unpack root)]),
    ( "every reason at once",
      RemoveStore,
      installed {foundOwn = HoldsSomethingElse, foundSettings = SettingsRefused "why", foundStore = StoreNotOurs "why", foundEveryUser = HasEveryUser},
      Left [InstalledForEveryUser, NotAnInstall (T.unpack root), SettingsNotGivenBack "why", StoreUntrusted "why"]
    )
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
  RemoveStoreTree _ -> found $ \f -> f {foundStore = NoStoreRoot}
  RemoveUserState -> world {worldUserState = False}
  EditPath entries -> found $ \f -> f {foundPath = without entries (foundPath f)}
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
uninstalled :: StoreFate -> World -> World
uninstalled fate world = either (const world) (foldl' applied world . planSteps) (uninstallPlan fate (worldFound world))

genWorld :: QC.Gen World
genWorld = do
  own <- QC.elements [NoFolder, EmptyFolder, HoldsInstall]
  everyUser <- QC.elements [NoEveryUser, HasEveryUser]
  storeFound <- QC.elements [NoStoreRoot, RootWithoutStore, StoreThere]
  path <- QC.oneof [PathEntries <$> QC.sublistOf [profileEntry, binEntry], pure PathNoText]
  listed <- QC.elements [Nothing, Just (T.unpack root), Just "D:\\nova-nix"]
  program <- QC.elements [FromElsewhere, FromStore Nothing]
  files <- QC.arbitrary
  settings <- QC.elements [NoSettings, HoldsSettings []]
  World
    installed {foundOwn = own, foundEveryUser = everyUser, foundStore = storeFound, foundPath = path, foundListed = listed, foundSettings = settings, foundProgram = program}
    (files && own == HoldsInstall)
    <$> QC.arbitrary

-- | A run that is cut short at any step, and run again, ends where one that
-- was not does.
prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame =
  QC.forAll ((,) <$> genWorld <*> QC.elements [KeepStore, RemoveStore]) $ \(world, fate) ->
    case uninstallPlan fate (worldFound world) of
      Left _ -> QC.property QC.Discard
      Right plan ->
        QC.conjoin
          [ QC.counterexample (show (done, partly)) (uninstalled fate partly QC.=== uninstalled fate world)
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
planOf fate found view = either (const []) view (uninstallPlan fate found)

testSelfUninstall :: IO [Bool]
testSelfUninstall = do
  putStrLn "self uninstall:"
  sequence
    [ runTest "the command takes its flags in any order" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("self" : "uninstall" : args))
          | (args, expected) <-
              [ ([], Right (Cli.CmdSelfUninstall KeepStore AskFirst MakeChanges)),
                (["--remove-store"], Right (Cli.CmdSelfUninstall RemoveStore AskFirst MakeChanges)),
                (["--yes", "--remove-store"], Right (Cli.CmdSelfUninstall RemoveStore AssumeYes MakeChanges)),
                (["--dry-run"], Right (Cli.CmdSelfUninstall KeepStore AskFirst DryRun)),
                (["--daemon"], Left "unknown self uninstall argument: --daemon")
              ]
          ],
      runTest "what is planned for what is found" $
        allFailures [assertEqual label expected (stepsOf fate found) | (label, fate, found, expected) <- plans],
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
      runTest "a program in the store is told the installed program, or else the script" $
        allFailures
          [ assertEqual "program" True ("C:\\p.exe self uninstall" `T.isInfixOf` refusalText (RunsFromStore (Just "C:\\p.exe"))),
            assertEqual "script" True ("install.ps1" `T.isInfixOf` refusalText (RunsFromStore Nothing))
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
      runTest "a refusal names every reason" $
        assertEqual
          "lines"
          "nothing was changed:\n  why\n  C:\\x does not hold a nova-nix install; leaving it in place"
          (refusedLines (StoreUntrusted "why" :| [NotAnInstall "C:\\x"])),
      runTest "a run that stopped says what was done, what was not and how to carry on" $
        assertEqual
          "lines"
          [ "could not remove nova-nix from Installed apps: why",
            "Done:",
            "  remove the profiles, fetches and downloads nova-nix keeps for you, and the record of nova-nix pc where nothing of yours depends on it",
            "Not done:",
            "  remove nova-nix from Installed apps",
            "  remove the program and the folder C:\\x",
            "To carry on, run: again"
          ]
          (stoppedWith describeStep (Just "again") (Stopped [RemoveUserState] UnlistApp "why" [RemoveProgram "C:\\x"])),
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
      placeUninstallKey = testKey <> "\\listed",
      placeEnvironmentKey = testKey,
      placeVariables = Map.fromList [(AnyCase "USERPROFILE", T.pack (base </> "home"))],
      placeFolders = pure (Right (foldersIn base)),
      placeProgram = program,
      placeEveryUser = pure NoEveryUser,
      placePc = pure (Right (pcIn base)),
      placePcRefusal = pure Nothing,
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
switchPc changed hand base =
  onSettings PcRun.ToChange base (\session -> switchTo (changed session) noPackages hand plan MakeChanges)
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
  either refusedLines (T.unlines . questionLines) . uninstallPlan fate <$> machineLook machine fate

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

-- | Whether a run said a line with this text.
saidIn :: Text -> Either Text ([Text], Ended Step) -> Bool
saidIn text = either (const False) (any (text `T.isInfixOf`) . fst)

-- | Look, plan and carry out, as the command does.
uninstallAt :: StoreFate -> Places -> IO (Either Text ([Text], Ended Step))
uninstallAt fate places = do
  said <- newIORef []
  machine <- machineAt (\line -> modifyIORef' said (<> [line])) places
  found <- machineLook machine fate
  let planned = uninstallPlan fate
  case planned found of
    Left refusals -> pure (Left (refusedLines refusals))
    Right plan -> do
      held <- holdUnchanged machine fate planned (Right plan)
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
    [ runTestM "an entry of the Path spelled with %LOCALAPPDATA% goes too" . onFolder "spelled" $ \base -> do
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
      runTestM "a window that takes no change of settings is refused only where there are some" . onFolder "window" $ \base -> do
        let places = (placesIn base elsewhere) {placePcRefusal = pure (Just "not from this window")}
        switched <- installWithSettings base
        refused <- uninstallAt KeepStore places
        stays <- entryThere (base </> "install\\share\\data")
        removed <- removePc base
        ran <- uninstallAt KeepStore places
        pure $
          assertEqual "switched" (Right ()) switched
            `andThen` assertEqual "refused" True (either ("not from this window; run this command again in a window that does not run as administrator" `T.isInfixOf`) (const False) refused)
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
          assertEqual "refused" True (either ("abc-hello" `T.isInfixOf`) (const False) ran)
            `andThen` assertEqual "stays" [True, True] stays,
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
        (found, _) <- installAt (base </> "local") Nothing elsewhere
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
        (found, running) <- installAt (base </> "via") (Just (spelled <> "\\")) program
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
        let planned = uninstallPlan KeepStore
        shown <- planned <$> machineLook machine KeepStore
        writeValue testKey "Path" (expandingValue "C:\\mine")
        held <- holdUnchanged machine KeepStore planned shown
        machineLetGo machine
        pure $ assertEqual "held" True (either ("changed meanwhile" `T.isInfixOf`) (const False) held),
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
