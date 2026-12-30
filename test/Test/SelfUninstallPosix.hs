{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix self uninstall@ on Linux and macOS: the plans and their words
-- ("Nix.Cli.Self.Posix.Plan"), the startup files' lines
-- ("Nix.Cli.Self.StartupFile"), and on POSIX the steps themselves
-- ("Nix.Cli.Self.Posix") on folders of the test's own.
module Test.SelfUninstallPosix
  ( testSelfUninstallPosix,
    testSelfUninstallPosixIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import Nix.Cli.Self.Plan (Asked (..), Audience (..), Place (..), SelfPlan (..), StoreFate (..), systemRefusal)
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..), Written (..), ZshReads (..), installerLine, installerLines, startupFiles, strayLines, withoutInstallerLines)
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Nix.Cli.Self.Posix.Plan (Found (..), NixRoot (..), Refusal (..), Step (..), VolumeRemoval (..), VolumeUse (..), describeStep, insideStore, placeOf, planNotes, planSteps, refusalText, selfPlan, takesStore, uninstallPlan)
import Control.Exception (IOException, bracket, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Traversable (for)
import qualified Data.Text as T
import Nix.Cli.Exchange (lockName)
import Nix.Cli.Self.Posix (CommonPlaces (..), Places (..), machineAt)
import Nix.Cli.Self.Run (Ended (..), Machine (..), runSteps)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.Temp as Temp
import qualified System.Posix.User as User
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
#else
import Nix.Cli.Self.Posix.Plan (Found (..), NixRoot (..), Refusal (..), Step (..), VolumeRemoval (..), VolumeUse (..), describeStep, insideStore, placeOf, planSteps, selfPlan, takesStore, uninstallPlan)
import Test.Harness (allFailures, assertEqual, quickly, runTest, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

profile, fishFile :: StartupFile
profile = StartupFile "/home/u/.profile" PosixShell Always
fishFile = StartupFile "/home/u/.config/fish/conf.d/nova-nix.fish" Fish (WithShell "fish")

-- | An install as the script leaves it.
installed :: Found
installed =
  Found
    { foundHome = "/home/u",
      foundOwnHome = True,
      foundRoot = "/home/u/.nova-nix",
      foundOwn = HoldsInstall,
      foundEveryUser = False,
      foundStoreDir = "/nix/store",
      foundStore = True,
      foundNixRoot = NixRootGoes,
      foundStoreRefusals = [],
      foundVolume = NoVolumeRemoval,
      foundStartup = [profile, fishFile],
      foundStartupNotes = [],
      foundRunsFromStore = False
    }

bare :: Found
bare = installed {foundOwn = NoFolder, foundStore = False, foundNixRoot = NoNixRoot, foundStartup = []}

stepsOf :: StoreFate -> Found -> Either [Refusal] [Step]
stepsOf fate = either (Left . NE.toList) (Right . planSteps) . uninstallPlan fate

lineSteps, programSteps :: [Step]
lineSteps = [RemoveStartupLines profile, RemoveStartupLines fishFile]
programSteps = [RemoveFiles "/home/u/.nova-nix", RemoveProgram "/home/u/.nova-nix"]

plans :: [(Text, StoreFate, Found, Either [Refusal] [Step])]
plans =
  [ ("the store stays", KeepStore, installed, Right (lineSteps <> programSteps)),
    ("all of it, in order", RemoveStore, installed, Right ([RemoveStoreTree "/nix/store", RemoveNixRoot "/nix", RemoveUserState] <> lineSteps <> programSteps)),
    ("nothing", KeepStore, bare, Right []),
    ("nothing but what may be kept", RemoveStore, bare {foundNixRoot = NixRootStays "why"}, Right [RemoveUserState]),
    ("an end of an uninstall", KeepStore, bare {foundOwn = EmptyFolder}, Right [RemoveProgram "/home/u/.nova-nix"]),
    ("lines that are not the installer's", KeepStore, bare {foundStartupNotes = ["x"]}, Right []),
    ("every user beside one user", KeepStore, installed {foundEveryUser = True}, Right (lineSteps <> programSteps)),
    ("every user alone", KeepStore, bare {foundEveryUser = True, foundStore = True}, Left [InstalledForEveryUser]),
    ("the store of an install for every user", RemoveStore, installed {foundEveryUser = True}, Left [InstalledForEveryUser]),
    ( "every reason at once",
      RemoveStore,
      installed {foundOwnHome = False, foundOwn = HoldsSomethingElse, foundStoreRefusals = ["a", "b"], foundRunsFromStore = True},
      Left [HomeOfAnother "/home/u", NotAnInstall "/home/u/.nova-nix", StoreRefused "a", StoreRefused "b", RunsFromStore]
    ),
    ( "on macOS root goes first, and the volume takes the store",
      RemoveStore,
      installed {foundVolume = RemoveVolume "V" AtNix, foundNixRoot = NoNixRoot},
      Right ([RemoveStoreVolume (Just ("V", AtNix)), RemoveUserState] <> lineSteps <> programSteps)
    ),
    ( "on macOS a store that is not on the volume is removed by the user",
      RemoveStore,
      bare {foundVolume = RemoveVolume "V" NotAtNix, foundStore = True},
      Right [RemoveStoreVolume (Just ("V", NotAtNix)), RemoveStoreTree "/nix/store", RemoveUserState]
    ),
    ( "on macOS a store beside the records is removed by the user",
      RemoveStore,
      bare {foundVolume = RemoveRecords, foundStore = True},
      Right [RemoveStoreVolume Nothing, RemoveStoreTree "/nix/store", RemoveUserState]
    ),
    ("a store that stays is not judged", KeepStore, installed {foundStoreRefusals = ["a"], foundRunsFromStore = True}, Right (lineSteps <> programSteps))
  ]

-- ---------------------------------------------------------------------------
-- A model of a machine
-- ---------------------------------------------------------------------------

applied :: Found -> Step -> Found
applied found = \case
  RemoveStoreVolume _ -> found {foundVolume = NoVolumeRemoval, foundStore = foundStore found && not (takesStore (foundVolume found))}
  RemoveStoreTree _ -> found {foundStore = False}
  RemoveNixRoot _ -> found {foundNixRoot = NoNixRoot}
  RemoveUserState -> found
  RemoveStartupLines gone -> found {foundStartup = filter (/= gone) (foundStartup found)}
  RemoveFiles _ -> found
  RemoveProgram _ -> found {foundOwn = NoFolder}

genFound :: QC.Gen Found
genFound = do
  own <- QC.elements [NoFolder, EmptyFolder, HoldsInstall]
  store <- QC.arbitrary
  nixRoot <- QC.elements [NoNixRoot, NixRootGoes, NixRootStays "why"]
  startup <- QC.sublistOf [profile, fishFile]
  volume <- QC.elements ([NoVolumeRemoval, RemoveRecords] <> map (RemoveVolume "V") [AtNix, NotAtNix])
  pure installed {foundOwn = own, foundStore = store, foundNixRoot = nixRoot, foundStartup = startup, foundVolume = volume}

-- | Cut a run off after any step, or within the last, and run it again.
prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame =
  QC.forAll ((,) <$> QC.elements [KeepStore, RemoveStore] <*> genFound) $ \(fate, found) ->
    case stepsOf fate found of
      Left refusals -> QC.counterexample (show refusals) False
      Right steps ->
        let whole = foldl' applied found steps
            again world = foldl' applied world <$> stepsOf fate world
            cuts = [foldl' applied found (take count steps) | count <- [0 .. length steps]]
            halfway = [(foldl' applied found (init steps)) {foundOwn = EmptyFolder} | not (null steps), RemoveProgram _ <- [last steps]]
         in QC.conjoin ([again world QC.=== Right whole | world <- cuts <> halfway] <> [stepsOf fate whole QC.=== Right [RemoveUserState | fate == RemoveStore]])

-- ---------------------------------------------------------------------------
-- Startup files
-- ---------------------------------------------------------------------------

shLines, fishLines :: [BS.ByteString]
shLines =
  [ "case \":${PATH}:\" in *\":${HOME}/.nova-nix/bin:\"*) ;; *) export PATH=\"${HOME}/.nova-nix/bin:${PATH}\" ;; esac # added by the nova-nix installer",
    "case \":${PATH}:\" in *\":${HOME}/.nix-profile/bin:\"*) ;; *) export PATH=\"${HOME}/.nix-profile/bin:${PATH}\" ;; esac # added by the nova-nix installer"
  ]
fishLines =
  [ "if not contains -- \"$HOME/.nova-nix/bin\" $PATH; set -gx PATH \"$HOME/.nova-nix/bin\" $PATH; end # added by the nova-nix installer",
    "if not contains -- \"$HOME/.nix-profile/bin\" $PATH; set -gx PATH \"$HOME/.nix-profile/bin\" $PATH; end # added by the nova-nix installer"
  ]

-- | A line that is not the installer's, though it may look much like one.
genOtherLine :: QC.Gen BS.ByteString
genOtherLine =
  QC.oneof
    [ QC.elements ["", "export A=1", "# added by the nova-nix installer", "\xff\xfe", head1 <> "\r", " " <> head1, head1 <> " "],
      BS.pack . filter (/= 10) <$> QC.listOf QC.arbitrary
    ]
  where
    head1 = mconcat (take 1 shLines)

-- | A file as its lines, each the installer's or not, and whether the last
-- has a newline.
genFile :: QC.Gen ([(Bool, BS.ByteString)], Bool)
genFile = (,) <$> QC.listOf (QC.oneof [(,) True <$> QC.elements shLines, (,) False <$> genOtherLine]) <*> QC.arbitrary

written :: Bool -> [(Bool, BS.ByteString)] -> BS.ByteString
written ends entries = mconcat [line <> (if ends || rest then "\n" else "") | (position, (_, line)) <- zip [1 :: Int ..] entries, let rest = position < length entries]

prop_onlyOursGoes :: QC.Property
prop_onlyOursGoes = QC.forAll genFile $ \(entries, ends) ->
  -- An empty last line with no newline is no line.
  (ends || map snd (drop (length entries - 1) entries) /= [""]) QC.==>
    let lastIsOurs = map fst (drop (length entries - 1) entries) == [True]
        kept = filter (not . fst) entries
        removed = withoutInstallerLines PosixShell (written ends entries)
     in (removed QC.=== written (ends || lastIsOurs) kept)
          QC..&&. (withoutInstallerLines PosixShell removed QC.=== removed)

testSelfUninstallPosix :: IO [Bool]
testSelfUninstallPosix = do
  putStrLn "self uninstall on Linux:"
  sequence
    [ runTest "plans" $ allFailures [assertEqual label expected (stepsOf fate found) | (label, fate, found, expected) <- plans],
      runTest "the words for each volume that root removes" $
        let removing = "delete nova-nix's volume V, with the store and everything else on it, and what mounts it, which takes root"
         in assertEqual
              "words"
              [removing, removing <> "; it is not mounted at /nix now, and may be another macOS system's on this disk", "remove what nova-nix keeps to mount its volume at /nix, which takes root"]
              (map (describeStep . RemoveStoreVolume) [Just ("V", AtNix), Just ("V", NotAtNix), Nothing]),
      runTest "the notes are said in the question, in a dry run, at the end and where there is nothing to do" $
        let said found = either (const []) (lists . selfPlan) (uninstallPlan KeepStore found)
            lists :: SelfPlan Step () -> [[Text]]
            lists wording = [selfQuestion wording, selfNotes wording, selfFinished wording, selfNothing wording]
         in assertEqual "said" (replicate 4 True) (map (elem "x") (said installed {foundStartupNotes = ["x"]})),
      runTestM "a run cut short and run again ends where a whole one does" (quickly prop_runAgainEndsTheSame),
      runTest "Linux and macOS, for one user" $
        assertEqual
          "refused"
          [False, False, False, True, True]
          (map (/= Nothing) [systemRefusal system (ToUninstall audience) | (system, audience) <- [("linux", OneUser), ("linux", EveryUser), ("darwin", OneUser), ("freebsd", OneUser), ("freebsd", EveryUser)]]),
      runTest "what an install's folder is" $
        assertEqual
          "places"
          [HoldsInstall, HoldsInstall, EmptyFolder, EmptyFolder, HoldsSomethingElse, HoldsSomethingElse]
          [ placeOf ["bin"] True False,
            placeOf ["next", "upgrade.lock"] False True,
            placeOf ["upgrade.lock", "bin"] False True,
            placeOf [] False True,
            placeOf ["bin"] False False,
            placeOf ["notes"] False True
          ],
      runTest "a path inside the store, by its text" $
        assertEqual
          "inside"
          [True, True, False, False, False]
          (map (insideStore "/nix/store") ["/nix/store/a", "/nix//store/a/bin", "/nix/store", "/nix/store-x/a", "/nix/store/a/../.."]),
      runTest "the script's lines, to the letter, and that of self install" $
        assertEqual "lines" (installerLine PosixShell : shLines, installerLine Fish : fishLines) (installerLines PosixShell, installerLines Fish),
      runTestM "exactly the installer's lines go, and the rest is the same bytes" (quickly prop_onlyOursGoes),
      runTest "a line with the mark that the installer does not write is named" $
        assertEqual "strays" ["x # added by the nova-nix installer"] (strayLines (installerLines Fish) (BS.intercalate "\n" (fishLines <> ["x # added by the nova-nix installer", "y"]))),
      runTest "the startup files" $
        let paths zdotdir configHome = map startupPath (startupFiles BothZshFiles "/h" zdotdir configHome)
            inHome = ["/h/.profile", "/h/.bash_profile", "/h/.bash_login", "/h/.bashrc", "/h/.zshenv", "/h/.zprofile"]
         in allFailures
              [ assertEqual "unset" (inHome <> ["/h/.config/fish/conf.d/nova-nix.fish"]) (paths Nothing (Just "")),
                assertEqual "set" (inHome <> ["/z/.zshenv", "/z/.zprofile", "/c/fish/conf.d/nova-nix.fish"]) (paths (Just "/z") (Just "/c")),
                assertEqual "the home again" (inHome <> ["/h/.config/fish/conf.d/nova-nix.fish"]) (paths (Just "/h") Nothing)
              ]
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- Real folders
-- ---------------------------------------------------------------------------

onFolder :: (FilePath -> IO a) -> IO a
onFolder = bracket (Temp.mkdtemp "/tmp/nova-uninstall-" >>= Dir.canonicalizePath) removeTree

writeNode :: FilePath -> BS.ByteString -> IO ()
writeNode path bytes = do
  Dir.createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path bytes
  Posix.setFileMode path 0o644

symlink :: FilePath -> FilePath -> IO ()
symlink target link = do
  Dir.createDirectoryIfMissing True (takeDirectory link)
  Posix.createSymbolicLink target link

before :: BS.ByteString
before = "export A=1\n"

withLines :: [BS.ByteString] -> BS.ByteString
withLines added = before <> mconcat (map (<> "\n") added)

-- | An install as the script leaves it, with a build in the store and in a
-- profile, below a folder of the test's own.
install :: FilePath -> IO ()
install base = do
  let home = base </> "home"
      store = base </> "nix" </> "store"
      profiles = home </> ".local/state/nix/profiles"
  writeNode (home </> ".nova-nix/bin/nova-nix") "program"
  writeNode (home </> ".nova-nix/share/data") "data"
  writeNode (store </> "a-x/bin/x") "x"
  symlink "x" (store </> "a-x/bin/y")
  -- A store path is read-only.
  mapM_ (`Posix.setFileMode` 0o555) [store </> "a-x/bin", store </> "a-x"]
  symlink (store </> "a-x") (profiles </> "profile-1-link")
  symlink "profile-1-link" (profiles </> "profile")
  writeNode (profiles </> "profile.lock") ""
  symlink (profiles </> "profile") (home </> ".nix-profile")
  writeNode (home </> ".cache/nova-nix/fetch/record") "r"
  writeNode (home </> ".cache/nix/nova-nix-fetcher-v1/entry") "e"
  writeNode (home </> ".profile") (withLines shLines)
  writeNode (home </> "z/.zshenv") (withLines shLines)
  writeNode (home </> ".config/fish/conf.d/nova-nix.fish") (mconcat (map (<> "\n") fishLines))

placesIn :: FilePath -> (FilePath -> [String] -> IO ExitCode) -> IO Places
placesIn base runs = do
  user <- User.getEffectiveUserID
  let home = base </> "home"
  pure
    Places
      { placeCommon =
          CommonPlaces
            { placeHome = home,
              placeStartup = startupFiles BothZshFiles home (Just (home </> "z")) Nothing,
              placeStoreDir = base </> "nix" </> "store",
              placeEveryUser = [base </> "unit", base </> "nix/var/nova-nix", base </> "nix/.nova-nix-daemon"],
              placeProgram = home </> ".nova-nix/bin/nova-nix",
              placeUser = user,
              -- Not the test's user, so what takes root goes through sudo.
              placeRootUser = user + 1,
              placeRun = runs,
              placeVolume = Nothing
            },
        placeFetches = home </> ".cache/nova-nix",
        placeDownloads = home </> ".cache/nix",
        placeProfileHome = home,
        placeState = home </> ".local/state/nix"
      }

inCommon :: (CommonPlaces -> CommonPlaces) -> Places -> Places
inCommon change places = places {placeCommon = change (placeCommon places)}

data Outcome = Outcome
  { outSaid :: ![Text],
    outResult :: !(Either [Text] (Ended Step)),
    outRan :: ![(FilePath, [String])],
    outNotes :: ![Text]
  }

-- | Uninstall at the places of a folder, root's command being answered as
-- given and, where it succeeds, done.
uninstallIn :: Bool -> (Places -> Places) -> StoreFate -> FilePath -> IO Outcome
uninstallIn rootGiven changed fate base = do
  said <- newIORef []
  ran <- newIORef []
  places <- placesIn base $ \program arguments -> do
    modifyIORef' ran (<> [(program, arguments)])
    if rootGiven then Dir.removeDirectory (base </> "nix") >> pure ExitSuccess else pure (ExitFailure 1)
  machine <- machineAt (\line -> modifyIORef' said (<> [line])) (changed places)
  found <- machineLook machine fate
  (result, notes) <- case uninstallPlan fate found of
    Left refusals -> pure (Left (map refusalText (NE.toList refusals)), [])
    Right plan ->
      machineHold machine >>= \case
        Left why -> pure (Left [why], [])
        Right () -> do
          ended <- runSteps (machinePerform machine) (planSteps plan)
          machineLetGo machine
          pure (Right ended, planNotes plan)
  Outcome <$> readIORef said <*> pure result <*> readIORef ran <*> pure notes

-- | Every node below a folder, with a file's bytes and a link's target.
snapshot :: FilePath -> IO [(FilePath, BS.ByteString)]
snapshot path = do
  status <- Posix.getSymbolicLinkStatus path
  if Posix.isSymbolicLink status
    then (\target -> [(path, "link " <> BS.pack (map (fromIntegral . fromEnum) target))]) <$> Posix.readSymbolicLink path
    else
      if Posix.isDirectory status
        then do
          names <- Dir.listDirectory path
          ((path, "folder") :) . concat <$> traverse (snapshot . (path </>)) (foldr insert [] names)
        else (\bytes -> [(path, bytes)]) <$> BS.readFile path
  where
    insert name sorted = let (below, above) = span (< name) sorted in below <> (name : above)

-- | Do the first steps of an uninstall of a new install, as many as given,
-- then the check, which is given the machine and the steps left.
cutShort :: Int -> (FilePath -> (Text -> IO ()) -> Places -> [Step] -> IO a) -> IO a
cutShort count check = onFolder $ \base -> do
  install base
  places <- placesIn base (\_ _ -> Dir.removeDirectory (base </> "nix") >> pure ExitSuccess)
  let quiet _ = pure ()
  machine <- machineAt quiet places
  found <- machineLook machine RemoveStore
  steps <- either (ioError . userError . show) (pure . planSteps) (uninstallPlan RemoveStore found)
  _ <- runSteps (machinePerform machine) (take count steps)
  check base quiet places (drop count steps)

there :: FilePath -> IO Bool
there path = either (\(_ :: IOException) -> False) (const True) <$> try (Posix.getSymbolicLinkStatus path)

testSelfUninstallPosixIO :: IO [Bool]
testSelfUninstallPosixIO = do
  putStrLn "self uninstall on folders of the test's own:"
  sequence
    [ runTestM "all of an install goes, and a second run has nothing to do" . onFolder $ \base -> do
        install base
        first <- uninstallIn True id RemoveStore base
        left <- traverse (there . (base </>)) ["nix", "home/.nova-nix", "home/.nix-profile", "home/.local/state/nix", "home/.cache/nova-nix", "home/.cache/nix", "home/.config/fish/conf.d/nova-nix.fish"]
        startup <- traverse (BS.readFile . (base </>)) ["home/.profile", "home/z/.zshenv"]
        second <- uninstallIn True id RemoveStore base
        pure $
          assertEqual "ended" (Right Finished) (outResult first)
            `andThen` assertEqual "root's command" [("/usr/bin/sudo", ["--", "/bin/rmdir", base </> "nix"])] (outRan first)
            `andThen` assertEqual "left" (replicate 7 False) left
            `andThen` assertEqual "startup files" [before, before] startup
            `andThen` assertEqual "again" (Right Finished, []) (outResult second, outRan second)
            `andThen` assertEqual "nothing said" [] (outSaid second),
      runTestM "a run cut short after any step has the program until the last, and run again ends the same" $ do
        let stepCount = 8
        outcomes <- for [0 .. stepCount] $ \count ->
          cutShort count $ \base _ _ left -> do
            program <- there (base </> "home/.nova-nix/bin/nova-nix")
            again <- uninstallIn True id RemoveStore base
            stays <- traverse (there . (base </>)) ["nix", "home/.nova-nix", "home/.nix-profile"]
            pure (length left, program, outResult again, stays)
        pure $
          assertEqual
            "each cut"
            [(stepCount - count, count < stepCount, Right Finished, replicate 3 False) | count <- [0 .. stepCount]]
            outcomes,
      runTestM "a folder that will not go once the program has is named, and fails no step" . cutShort 7 $ \base _ places left -> do
        let root = base </> "home/.nova-nix"
        writeNode (root </> "bin/.nfs1") ""
        said <- newIORef []
        machine <- machineAt (\line -> modifyIORef' said (<> [line])) places
        ended <- runSteps (machinePerform machine) left
        program <- there (root </> "bin/nova-nix")
        heard <- readIORef said
        pure $
          assertEqual "ended" (Finished, False) (ended, program)
            `andThen` assertEqual "said" True (any (("rm -r " <> T.pack root) `T.isSuffixOf`) heard),
      runTestM "a lock another run holds stops the run before anything changes" . onFolder $ \base -> do
        install base
        let lockFile = base </> "home/.nova-nix" </> lockName
        held <- tryLockFile lockFile Exclusive >>= maybe (ioError (userError "the lock was not to be had")) pure
        kept <- snapshot base
        outcome <- uninstallIn True id RemoveStore base
        after <- snapshot base
        unlockFile held
        pure $
          assertEqual "refused" True (either (any ("another run" `T.isPrefixOf`)) (const False) (outResult outcome))
            `andThen` assertEqual "unchanged" kept after,
      runTestM "root removes /nix itself" . onFolder $ \base -> do
        install base
        user <- User.getEffectiveUserID
        outcome <- uninstallIn True (inCommon (\common -> common {placeRootUser = user})) RemoveStore base
        pure (assertEqual "command" [("/bin/rmdir", [base </> "nix"])] (outRan outcome)),
      runTestM "where root is not to be had, /nix is left, with the command, and the run goes on" . onFolder $ \base -> do
        install base
        outcome <- uninstallIn False id RemoveStore base
        left <- traverse (there . (base </>)) ["nix", "nix/store", "home/.nova-nix"]
        pure $
          assertEqual "ended" (Right Finished) (outResult outcome)
            `andThen` assertEqual "left" [True, False, False] left
            `andThen` assertEqual "said" True (any (("sudo rmdir " <> T.pack (base </> "nix")) `T.isSuffixOf`) (outSaid outcome)),
      runTestM "an empty /nix of root's is left and not refused, with the command where rmdir would do" . onFolder $ \base -> do
        -- With no home folder, since a user moved off the test's own would
        -- find one here to be another account's.
        Dir.createDirectoryIfMissing True (base </> "nix")
        user <- User.getEffectiveUserID
        let another = inCommon (\common -> common {placeRootUser = user, placeUser = user + 1})
            offered = any (("sudo rmdir " <> T.pack (base </> "nix")) `T.isSuffixOf`) . outNotes
        empty <- uninstallIn True another RemoveStore base
        Dir.createDirectory (base </> "nix/lost+found")
        partition <- uninstallIn True another RemoveStore base
        install base
        holding <- uninstallIn True another RemoveStore base
        pure $
          assertEqual "ended" [(Right Finished, []), (Right Finished, [])] (map (\outcome -> (outResult outcome, outRan outcome)) [empty, partition])
            `andThen` assertEqual "the command" [True, False] (map offered [empty, partition])
            `andThen` assertEqual "holding something" True (either (any ((T.pack (base </> "nix") <> " belongs to another account") `T.isPrefixOf`)) (const False) (outResult holding)),
      runTestM "without --remove-store the store and the profile stay" . onFolder $ \base -> do
        install base
        kept <- snapshot (base </> "nix")
        outcome <- uninstallIn True id KeepStore base
        after <- snapshot (base </> "nix")
        left <- traverse (there . (base </>)) ["home/.nova-nix", "home/.nix-profile"]
        pure $
          assertEqual "ended" (Right Finished) (outResult outcome)
            `andThen` assertEqual "the store" kept after
            `andThen` assertEqual "left" [False, True] left,
      runTestM "a linked, a read-only and an edited startup file" . onFolder $ \base -> do
        install base
        let home = base </> "home"
            edited = "true # added by the nova-nix installer"
        writeNode (home </> "dotfiles/bashrc") (withLines (shLines <> [edited]))
        Posix.setFileMode (home </> "dotfiles/bashrc") 0o600
        symlink "dotfiles/bashrc" (home </> ".bashrc")
        writeNode (home </> ".bash_login") (withLines shLines)
        Posix.setFileMode (home </> ".bash_login") 0o444
        let fish = home </> ".config/fish/conf.d/nova-nix.fish"
        Dir.renameFile fish (home </> "dotfiles/fish")
        symlink (home </> "dotfiles/fish") fish
        outcome <- uninstallIn True id KeepStore base
        link <- Posix.getSymbolicLinkStatus (home </> ".bashrc")
        target <- BS.readFile (home </> "dotfiles/bashrc")
        mode <- Posix.fileMode <$> Posix.getFileStatus (home </> "dotfiles/bashrc")
        locked <- BS.readFile (home </> ".bash_login")
        root <- (== 0) <$> User.getEffectiveUserID
        fishLink <- Posix.getSymbolicLinkStatus fish
        fishTarget <- BS.readFile (home </> "dotfiles/fish")
        leftovers <- filter ("nova-nix" `isInfixOf`) . concat <$> traverse Dir.listDirectory [home, home </> "dotfiles", home </> "z"]
        let names path = any (T.pack (home </> path) `T.isInfixOf`) (outNotes outcome)
        pure $
          assertEqual "a link still" True (Posix.isSymbolicLink link)
            `andThen` assertEqual "its file" (withLines [edited]) target
            `andThen` assertEqual "its mode" 0o600 (mode `mod` 0o1000)
            -- Root may write any file.
            `andThen` (if root then Pass else assertEqual "read only" (withLines shLines, True) (locked, any (T.pack (home </> ".bash_login") `T.isInfixOf`) (outSaid outcome)))
            `andThen` assertEqual "the edited line" True (names ".bashrc")
            `andThen` assertEqual "the fish file" (True, "") (Posix.isSymbolicLink fishLink, fishTarget)
            `andThen` assertEqual "no file beside one" [] leftovers,
      runTestM "a store that is another account's is refused, and nothing changes" . onFolder $ \base -> do
        install base
        kept <- snapshot base
        outcome <- uninstallIn True (inCommon (\common -> common {placeUser = placeUser common + 1})) RemoveStore base
        after <- snapshot base
        let refused path = T.pack (base </> path) <> " belongs to another account; leave out --remove-store to keep the store"
        pure $
          assertEqual "refused" True (either (\why -> all ((`elem` why) . refused) ["nix", "nix/store"]) (const False) (outResult outcome))
            `andThen` assertEqual "unchanged" kept after,
      runTestM "a linked store, upstream's database and an install for every user are refused" . onFolder $ \base -> do
        install base
        writeNode (base </> "nix/var/nix/db/db.sqlite") ""
        upstream <- uninstallIn True id RemoveStore base
        writeNode (base </> "unit") ""
        both <- uninstallIn True id RemoveStore base
        Dir.renameDirectory (base </> "nix") (base </> "elsewhere")
        symlink (base </> "elsewhere") (base </> "nix")
        linked <- uninstallIn True id RemoveStore base
        let count = either length (const 0) . outResult
        pure $
          assertEqual "reasons" [1, 2, 2] (map count [upstream, both, linked])
            `andThen` assertEqual "the link" True (either (any (" is a symbolic link" `T.isInfixOf`)) (const False) (outResult linked)),
      runTestM "a profile that leads out of the store stays, and so does a folder that holds more" . onFolder $ \base -> do
        install base
        let profiles = base </> "home/.local/state/nix/profiles"
        symlink (base </> "home") (profiles </> "mine")
        outcome <- uninstallIn True id RemoveStore base
        left <- traverse (there . (profiles </>)) ["mine", "profile", "profile-1-link", "profile.lock"]
        pure $
          assertEqual "left" [True, False, False, False] left
            `andThen` assertEqual "said" True (any (T.pack (profiles </> "mine") `T.isInfixOf`) (outSaid outcome))
    ]

#else

testSelfUninstallPosixIO :: IO [Bool]
testSelfUninstallPosixIO = pure []

#endif
