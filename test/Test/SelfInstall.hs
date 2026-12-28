{-# LANGUAGE CPP #-}

-- | @nova-nix self install --store-only@: the plans and their words
-- ("Nix.Cli.Self.Windows.InstallPlan"), the command line, and on Windows the
-- steps themselves ("Nix.Cli.Self.Windows.Install") on a folder of the test's
-- own.
module Test.SelfInstall
  ( testSelfInstall,
    testSelfInstallIO,
  )
where

import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Self.Plan (Confirmation (..), Consent (..), EveryUser (..), agreed, questionPrompt)
import Nix.Cli.Self.Windows.InstallPlan
  ( Found (..),
    Refusal (..),
    RootFound (..),
    Step (..),
    describeStep,
    finishedLines,
    installPlan,
    nothingLines,
    ownStoreText,
    planSteps,
    questionLines,
    refusalText,
  )
import Nix.Profile.Generation (Changes (..))
import Nix.Store.Access (OwnStorePart (..), OwnStoreRefusal (..))
import Test.Harness (allFailures, assertEqual, runTest)
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, bracket_, try)
import qualified Data.ByteString as BS
import Nix.Cli.Self.Run (Ended (..), Machine (..), holdUnchanged, runSteps)
import Nix.Cli.Self.Windows.Install (Places (..), machineAt)
import Nix.Cli.Self.Windows.InstallPlan (absentRootText)
import Nix.Store.Access (AclEntry (..), DirAccess (..), DirSecurity (..), createDirectoryWith, ownStoreRootProtected, protectOwnStoreRoot, readStoreDirectory, sidFromText)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Process as Proc
import Test.Harness (andThen, forceRemoveIfExists, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

store, volume :: FilePath
store = "C:\\nix\\store"
volume = "\\\\?\\Volume{01234567-89ab-cdef-0123-456789abcdef}\\"

foundWith :: EveryUser -> RootFound -> Found
foundWith = Found store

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
  putStrLn "self install --store-only:"
  sequence
    [ runTest "the plan of each machine" $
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
              "nova-nix is installed for every user of this machine, and its store belongs to its service; remove that install with install.ps1 of https://github.com/Novavero-AI/install-nova-nix with -Uninstall -Daemon, from an elevated PowerShell, before setting up a store of your own"
              (refusalText InstalledForEveryUser)
          ],
      runTest "a question that takes nothing away takes Enter for yes" $
        allFailures
          [ assertEqual "prompts" ["Continue? [Y/n] ", "Continue? [y/N] "] (map questionPrompt [UnlessNo, OnlyOnYes]),
            assertEqual "yes" [True, True, True] (map (agreed UnlessNo) ["", "y", " YES\r"]),
            assertEqual "no" [False, False, False] (map (agreed UnlessNo) ["n", "no", "sure"]),
            assertEqual "Enter is no where something goes" False (agreed OnlyOnYes "")
          ],
      runTest "the command line takes the flags, and names the one it needs" $
        allFailures
          [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs ("self" : "install" : args))
          | (args, expected) <-
              [ (["--store-only"], Right (Cli.CmdSelfInstall AskFirst MakeChanges)),
                (["--yes", "--store-only"], Right (Cli.CmdSelfInstall AssumeYes MakeChanges)),
                (["--store-only", "--dry-run"], Right (Cli.CmdSelfInstall AskFirst DryRun)),
                ([], Left needsFlag),
                (["--yes"], Left needsFlag),
                (["--store-only", "--daemon"], Left "unknown self install argument: --daemon")
              ]
          ]
    ]
  where
    needsFlag = "self install: give --store-only, which sets up the store and installs nothing; the installer's script installs nova-nix"
    said wording found expected =
      assertEqual (T.unwords expected) (Right expected) (either (const (Left ())) (Right . wording) (installPlan (foundWith NoEveryUser found)))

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

placesAt :: FilePath -> Places
placesAt storeDir = Places {placeStoreDir = storeDir, placeEveryUser = pure NoEveryUser}

-- | Look, plan and carry out, as the command does.
runAt :: FilePath -> IO (Either Text ([Step], Ended Step))
runAt storeDir = do
  let machine = machineAt (placesAt storeDir)
      planned = installPlan
  found <- machineLook machine ()
  case planned found of
    Left refusals -> pure (Left (T.intercalate "\n" (map refusalText (NE.toList refusals))))
    Right plan -> do
      held <- holdUnchanged machine () planned (Right plan)
      case held of
        Left why -> pure (Left why)
        Right () -> Right . (,) (planSteps plan) <$> runSteps (machinePerform machine) (planSteps plan)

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
  putStrLn "self install --store-only on Windows:"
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
          machine = machineAt (placesAt storeDir)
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
  absent <-
    runTestM "a step on a root that is not there fails and makes nothing" . onFolder "absent" $ \base storeDir -> do
      let machine = machineAt (placesAt storeDir)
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
  pure [made, putRightTest, madeFirst, cutShort, link, notFolder, owned, granted, unmounted, absent, junction]

#else

testSelfInstallIO :: IO [Bool]
testSelfInstallIO = pure []

#endif
