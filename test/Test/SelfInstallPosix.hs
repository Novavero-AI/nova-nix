{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self install@ on Linux and macOS: the plans and their words
-- ("Nix.Cli.Self.Posix.InstallPlan"), the line in the startup files
-- ("Nix.Cli.Self.StartupFile"), and on POSIX the steps themselves
-- ("Nix.Cli.Self.Posix.Install") and the release's scripts, on folders of the
-- test's own.
module Test.SelfInstallPosix
  ( testSelfInstallPosix,
    testSelfInstallPosixIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Version (makeVersion)
import Nix.Cli.Exchange (InstallState (..), ProgramFound (..))
import Nix.Cli.Self.Posix.InstallPlan (Flaw (..), Found (..), InstallFound (..), Node (..), Position (..), Refusal (..), Step (..), StoreFound (..), flawOf, groupIsPrivate, installPlan, planNotes, planSteps, selfPlan)
import Nix.Cli.Self.Posix.VolumePlan (VolumeWork (..))
import Nix.Cli.Self.StartupFile (Dialect (..), StartupFile (..), Written (..), ZshReads (..), installerLine, installerLines, startupFiles, withInstallerLine, withoutInstallerLines)
import Nix.Store.TreeWalk (TreeKind (..))
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Control.Monad (filterM, when)
import Data.Foldable (for_, traverse_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sort)
import qualified Data.Text as T
import Data.Traversable (for)
import Nix.Cli.Release (releaseContents, releaseRequired)
import Nix.Cli.Self.Plan (Audience (..), Place (..), Scope (..), SelfPlan (..), systemRefusal)
import qualified Nix.Cli.Self.Plan as Shared
import qualified Nix.Cli.Self.Posix as Uninstall
import Nix.Cli.Self.Posix.Files (attempt)
import qualified Nix.Cli.Self.Posix.Install as Install
import qualified Nix.Cli.Self.Posix.Plan as Uninstalling
import Nix.Cli.Self.Run (Ended (..), Machine (..), runSteps)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.Temp as Temp
import qualified System.Posix.User as User
import System.Process (CreateProcess (env), proc, readCreateProcess)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
#else
import Nix.Cli.Self.Plan (Place (..), SelfPlan (..), systemRefusal)
import Test.Harness (allFailures, assertEqual, quickly, runTest, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

profile, fishFile :: StartupFile
profile = StartupFile "/home/u/.profile" PosixShell Always
fishFile = StartupFile "/home/u/.config/fish/conf.d/nova-nix.fish" Fish (WithShell "fish")

-- | A machine with nothing of an install, and a release unpacked elsewhere.
fresh :: Found
fresh =
  Found
    { foundHome = "/home/u",
      foundOwnHome = True,
      foundEveryUser = False,
      foundStoreDir = "/nix/store",
      foundStore = ToMake,
      foundInstall =
        Just
          InstallFound
            { installRoot = "/home/u/.nova-nix",
              installPlace = NoFolder,
              installProgram = ReleaseProgram "/tmp/release" [],
              installVersion = makeVersion [1, 2],
              installStartup = [profile, fishFile],
              installStartupNotes = [],
              installUnservedShell = Nothing
            }
    }

withInstall :: (InstallFound -> InstallFound) -> Found -> Found
withInstall change found = found {foundInstall = change <$> foundInstall found}

-- | The machine once an install is done, looked at by the installed program.
done :: Found
done =
  withInstall
    (\there -> there {installPlace = HoldsInstall, installProgram = InstalledProgram Whole, installStartup = []})
    fresh {foundStore = Standing []}

stepsOf :: Found -> Either [Refusal] [Step]
stepsOf = either (Left . NE.toList) (Right . planSteps) . installPlan

makeRoot, place :: Step
makeRoot = MakeNixRoot "/nix"
place = PlaceRelease (makeVersion [1, 2]) "/tmp/release" "/home/u/.nova-nix"

lineSteps :: [Step]
lineSteps = [WriteStartupLine profile, WriteStartupLine fishFile]

plans :: [(Text, Found, Either [Refusal] [Step])]
plans =
  [ ("nothing is there, in order", fresh, Right ([makeRoot, place] <> lineSteps)),
    ("all in place", done, Right []),
    ("the release again over the install", withInstall (\there -> there {installProgram = ReleaseProgram "/tmp/release" [], installStartup = []}) done, Right [place]),
    ("the store alone", fresh {foundInstall = Nothing}, Right [makeRoot]),
    ("upstream Nix keeps the store", fresh {foundStore = UpstreamManaged "why"}, Right (place : lineSteps)),
    ( "an installed program that lacks files of its release has no line written",
      withInstall (\there -> there {installPlace = HoldsInstall, installProgram = InstalledProgram CutShort}) fresh,
      Right [makeRoot]
    ),
    ( "every reason at once",
      withInstall (\there -> there {installPlace = HoldsSomethingElse, installProgram = ReleaseProgram "/r" ["NOTICE"]}) fresh {foundOwnHome = False, foundEveryUser = True, foundStore = Standing [(AnotherAccounts, "/nix"), (Unreadable, "/nix/store/x")]},
      Left [HomeOfAnother "/home/u", InstalledForEveryUser, StoreRefused AnotherAccounts "/nix", StoreRefused Unreadable "/nix/store/x", NotAnInstall "/home/u/.nova-nix", IncompleteRelease "/r" (pure "NOTICE")]
    ),
    ("no release", withInstall (\there -> there {installProgram = LooseProgram "/p"}) fresh, Left [NoRelease "/p"])
  ]

applied :: Found -> Step -> Found
applied found = \case
  MakeNixRoot _ -> found {foundStore = Standing []}
  SetUpVolume _ -> found {foundStore = Standing []}
  PlaceRelease {} -> withInstall (\there -> there {installPlace = HoldsInstall}) found
  WriteStartupLine written -> withInstall (\there -> there {installStartup = filter (/= written) (installStartup there)}) found

genFound :: QC.Gen Found
genFound = do
  store <- QC.elements [ToMake, VolumeToSetUp PlainVolume, Standing [], UpstreamManaged "why"]
  startup <- QC.sublistOf [profile, fishFile]
  there <- QC.elements [NoFolder, EmptyFolder, HoldsInstall]
  pure (withInstall (\install -> install {installStartup = startup, installPlace = there}) fresh {foundStore = store})

-- | Cut a run off after any step and run it again: it ends where a whole one
-- does, and the installed program then has nothing to do.
prop_runAgainEndsTheSame :: QC.Property
prop_runAgainEndsTheSame =
  QC.forAll genFound $ \found ->
    case stepsOf found of
      Left refusals -> QC.counterexample (show refusals) False
      Right steps ->
        let whole = foldl' applied found steps
            installed = withInstall (\there -> there {installProgram = InstalledProgram Whole}) whole
            again count = let cut = foldl' applied found (take count steps) in foldl' applied cut <$> stepsOf cut
         in QC.conjoin ([again count QC.=== Right whole | count <- [0 .. length steps]] <> [stepsOf installed QC.=== Right []])

-- ---------------------------------------------------------------------------
-- The line
-- ---------------------------------------------------------------------------

-- | A file that holds no line of the installer's.
genOtherFile :: QC.Gen BS.ByteString
genOtherFile = do
  body <- QC.listOf (QC.elements ["", "export A=1", "# added by the nova-nix installer", "\xff", " x "])
  ends <- QC.arbitrary
  let joined = BS.intercalate "\n" body
  pure (if ends && not (BS.null joined) then joined <> "\n" else joined)

ended :: BS.ByteString -> BS.ByteString
ended bytes
  | BS.null bytes || "\n" `BS.isSuffixOf` bytes = bytes
  | otherwise = bytes <> "\n"

prop_lineComesAndGoes :: QC.Property
prop_lineComesAndGoes =
  QC.forAll ((,) <$> QC.elements [PosixShell, Fish] <*> genOtherFile) $ \(dialect, bytes) ->
    let written = withInstallerLine dialect bytes
     in (written QC.=== ended bytes <> installerLine dialect <> "\n")
          QC..&&. (withInstallerLine dialect written QC.=== written)
          QC..&&. (withoutInstallerLines dialect written QC.=== ended bytes)

testSelfInstallPosix :: IO [Bool]
testSelfInstallPosix = do
  putStrLn "self install on Linux:"
  sequence
    [ runTest "plans" $ allFailures [assertEqual label expected (stepsOf found) | (label, found, expected) <- plans],
      runTestM "a run cut short and run again ends where a whole one does" (quickly prop_runAgainEndsTheSame),
      runTest "the notes are said in the question, in a dry run, at the end and where there is nothing to do" $
        let noted = withInstall (\there -> there {installStartupNotes = ["x"]})
            said found = either (const []) (lists . selfPlan) (installPlan found)
            lists :: SelfPlan Step () -> [[Text]]
            lists wording = [selfQuestion wording, selfNotes wording, selfFinished wording, selfNothing wording]
         in assertEqual "said" (replicate 8 True) (map (elem "x") (said (noted fresh) <> said (noted done))),
      runTest "what is noted of upstream's store and of a shell that reads none of the files" $
        let notes = either (const []) planNotes . installPlan
         in allFailures
              [ assertEqual "upstream" ["Left /nix/store as it is: why. Give nova-nix a store of its own with --store DIR."] (notes fresh {foundStore = UpstreamManaged "why"}),
                assertEqual
                  "unserved"
                  ["Your shell, tcsh, reads none of the startup files: add /home/u/.nix-profile/bin and then /home/u/.nova-nix/bin to the front of its PATH."]
                  (notes (withInstall (\there -> there {installUnservedShell = Just "tcsh"}) fresh))
              ],
      runTest "when a group is the user's alone" $
        let alone = groupIsPrivate "u" 5
            accounts = [("u", 5), ("v", 6)]
         in assertEqual
              "private"
              [True, True, False, False, False]
              [ alone "u" [] accounts,
                alone "u" [] [],
                alone "users" [] accounts,
                alone "u" ["v"] accounts,
                alone "u" [] (("w", 5) : accounts)
              ],
      runTest "Linux and macOS are served, and no other POSIX system" $
        assertEqual "refused" [False, False, True] (map (isJust . systemRefusal) ["linux", "darwin", "freebsd"]),
      runTest "whose a node is" $
        let node = Node
            judged = flawOf 1
         in assertEqual
              "flaws"
              [Nothing, Just AnotherAccounts, Just OpenToOthers, Just OpenToOthers, Nothing, Nothing, Just Linked, Just NotAFolder, Just Unwritable, Nothing, Just AnotherAccounts]
              [ judged Nothing Top (node TreeDirectory 1 5 0o755),
                judged Nothing Top (node TreeDirectory 0 5 0o755),
                judged (Just 5) Below (node TreeFile 1 5 0o646),
                judged (Just 5) Below (node TreeFile 1 6 0o664),
                judged (Just 5) Below (node TreeFile 1 5 0o664),
                judged Nothing Below (node TreeLink 1 6 0o777),
                judged Nothing Top (node TreeLink 1 5 0o777),
                judged Nothing Top (node TreeFile 1 5 0o644),
                judged Nothing Top (node TreeDirectory 1 5 0o555),
                judged Nothing Below (node TreeDirectory 1 5 0o555),
                judged Nothing Below (node TreeLink 0 5 0o777)
              ],
      runTest "the line, to the letter" $
        assertEqual
          "lines"
          [ "if [ -e \"$HOME/.nova-nix/etc/profile.d/nova-nix.sh\" ]; then . \"$HOME/.nova-nix/etc/profile.d/nova-nix.sh\"; fi # added by the nova-nix installer",
            "if test -e \"$HOME/.nova-nix/etc/profile.d/nova-nix.fish\"; source \"$HOME/.nova-nix/etc/profile.d/nova-nix.fish\"; end # added by the nova-nix installer"
          ]
          (map installerLine [PosixShell, Fish]),
      runTestM "the line is added once, and an uninstall leaves the file as it was, but for a last newline" (quickly prop_lineComesAndGoes),
      runTest "the script's lines go, and the line stays where it is" $
        let script = BS.concat (map (<> "\n") (drop 1 (installerLines PosixShell)))
            ours = installerLine PosixShell <> "\n"
         in allFailures
              [ assertEqual "taken over" ("a\nb\n" <> ours) (withInstallerLine PosixShell ("a\n" <> script <> "b")),
                assertEqual "in place" (ours <> "b\n") (withInstallerLine PosixShell (ours <> script <> "b\n"))
              ],
      runTest "when each startup file is written" $
        assertEqual
          "written"
          [Always, WhereThere, WhereThere, WhereThere, WithShell "zsh", WithShell "zsh", WithShell "fish"]
          (map startupWritten (startupFiles BothZshFiles "/h" Nothing Nothing)),
      runTest "on macOS zsh's .zshenv is only looked in" $
        assertEqual
          "written"
          [Always, WhereThere, WhereThere, WhereThere, Never, WithShell "zsh", WithShell "fish"]
          (map startupWritten (startupFiles ZprofileAlone "/h" Nothing Nothing))
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- Real folders
-- ---------------------------------------------------------------------------

onFolder :: (FilePath -> IO a) -> IO a
onFolder = bracket (Temp.mkdtemp "/tmp/nova-install-" >>= Dir.canonicalizePath) (\base -> openAll base >> removeTree base)
  where
    openAll path = do
      status <- Posix.getSymbolicLinkStatus path
      when (Posix.isDirectory status) $
        Posix.setFileMode path 0o755 >> Dir.listDirectory path >>= traverse_ (openAll . (path </>))

writeNode :: FilePath -> BS.ByteString -> IO ()
writeNode path bytes = do
  Dir.createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path bytes
  Posix.setFileMode path 0o644

folder :: FilePath -> IO ()
folder path = Dir.createDirectoryIfMissing True path >> Posix.setFileMode path 0o755

program :: BS.ByteString
program = "#!/bin/sh\n"

-- | A release unpacked below a folder of the test's own, with the release's
-- own scripts, and a home with a startup file of the script's install.
unpacked :: FilePath -> IO ()
unpacked base = do
  let release = base </> "release"
  for_ (releaseContents <> drop (length releaseContents) releaseRequired) $ \entry -> case entry of
    "share/nova-nix" -> pure ()
    "libexec/nova-nix" -> writeNode (release </> entry </> "sh") "shell"
    "bin/nova-nix" -> writeNode (release </> entry) program >> Posix.setFileMode (release </> entry) 0o755
    "etc/profile.d/nova-nix.sh" -> BS.readFile "data/profile.d/nova-nix.sh" >>= writeNode (release </> entry)
    "etc/profile.d/nova-nix.fish" -> BS.readFile "data/profile.d/nova-nix.fish" >>= writeNode (release </> entry)
    _ -> writeNode (release </> entry) "release"
  writeNode (base </> "home/.bashrc") ("export A=1\n" <> BS.concat (map (<> "\n") (drop 1 (installerLines PosixShell))))
  writeNode (base </> "home/.bash_login") "no newline"

placesIn :: Scope -> FilePath -> FilePath -> (FilePath -> [String] -> IO ExitCode) -> IO Install.Places
placesIn scope base running runs = do
  user <- User.getEffectiveUserID
  let home = base </> "home"
  pure
    Install.Places
      { Install.placeCommon =
          Uninstall.CommonPlaces
            { Uninstall.placeHome = home,
              Uninstall.placeStartup = startupFiles BothZshFiles home (Just (home </> "z")) Nothing,
              Uninstall.placeStoreDir = base </> "nix" </> "store",
              Uninstall.placeEveryUser = [base </> "unit"],
              Uninstall.placeProgram = running,
              Uninstall.placeUser = user,
              Uninstall.placeRootUser = user + 1,
              Uninstall.placeRun = runs,
              Uninstall.placeVolume = Nothing
            },
        Install.placeScope = scope,
        Install.placeEncrypt = Shared.WhereFileVault,
        Install.placeShells = ["zsh", "fish"],
        Install.placeShell = Just "tcsh",
        Install.placeVersion = makeVersion [1, 2],
        Install.placePrivateGroup = Nothing,
        Install.placeRuns = \_ -> pure (Right ())
      }

inCommon :: (Uninstall.CommonPlaces -> Uninstall.CommonPlaces) -> Install.Places -> Install.Places
inCommon change places = places {Install.placeCommon = change (Install.placeCommon places)}

released, installedProgram :: FilePath -> FilePath
released base = base </> "release/bin/nova-nix"
installedProgram base = base </> "home/.nova-nix/bin/nova-nix"

data Outcome = Outcome
  { outPlan :: !(Either [Refusal] [Step]),
    outNotes :: ![Text],
    outEnded :: !(Maybe (Ended Step)),
    outRan :: ![(FilePath, [String])],
    outSaid :: ![Text]
  }

-- | Install at the places of a folder, given whether root is to be had, how
-- many steps to do, and the program that runs.
installIn :: Bool -> Int -> Scope -> (Install.Places -> Install.Places) -> FilePath -> FilePath -> IO Outcome
installIn rootGiven count scope changed running base = do
  ran <- newIORef []
  said <- newIORef []
  places <- placesIn scope base running $ \command arguments -> do
    modifyIORef' ran (<> [(command, arguments)])
    if rootGiven then folder (base </> "nix") >> pure ExitSuccess else pure (ExitFailure 1)
  machine <- Install.machineAt (\line -> modifyIORef' said (<> [line])) (changed places)
  found <- machineLook machine ()
  (planned, notes, finished) <- case installPlan found of
    Left refusals -> pure (Left (NE.toList refusals), [], Nothing)
    Right plan ->
      machineHold machine >>= \case
        Left why -> ioError (userError (T.unpack why))
        Right () -> do
          result <- runSteps (machinePerform machine) (take count (planSteps plan))
          machineLetGo machine
          pure (Right (planSteps plan), planNotes plan, Just result)
  Outcome planned notes finished <$> readIORef ran <*> readIORef said

wholly :: Scope -> FilePath -> FilePath -> IO Outcome
wholly scope = installIn True maxBound scope id

exists :: FilePath -> IO Bool
exists = Dir.doesPathExist

-- | Every file below the home folder, but for what only a run leaves behind,
-- with its bytes.
homeFiles :: FilePath -> IO [(FilePath, BS.ByteString)]
homeFiles base = below "home"
  where
    below path = do
      status <- Posix.getSymbolicLinkStatus (base </> path)
      if Posix.isDirectory status
        then do
          names <- sort <$> Dir.listDirectory (base </> path)
          concat <$> traverse (below . (path </>)) (filter (/= "upgrade.lock") names)
        else (\bytes -> [(path, bytes)]) <$> BS.readFile (base </> path)

startupPaths :: [FilePath]
startupPaths = ["home/.profile", "home/.bashrc", "home/.bash_login", "home/.zshenv", "home/.zprofile", "home/z/.zshenv", "home/z/.zprofile", "home/.config/fish/conf.d/nova-nix.fish"]

-- | What a shell prints, run with the home folder given and nothing else of
-- this process's environment.
inShell :: FilePath -> [String] -> FilePath -> IO String
inShell shell arguments home =
  readCreateProcess (proc shell arguments) {env = Just [("HOME", home), ("ZDOTDIR", home), ("XDG_CONFIG_HOME", home </> ".config"), ("PATH", "/usr/bin:/bin")]} ""

testSelfInstallPosixIO :: IO [Bool]
testSelfInstallPosixIO = do
  putStrLn "self install on folders of the test's own:"
  shells <- filterM (fmap (/= Nothing) . Dir.findExecutable) ["sh", "bash", "zsh"]
  fish <- Dir.findExecutable "fish"
  sequence
    [ runTestM "a step that fails in words of nova-nix's own is told in those words alone" $
        assertEqual "the words" (Left "systemctl start failed: no such unit") <$> (attempt (ioError (userError "systemctl start failed: no such unit")) :: IO (Either Text ())),
      runTestM "an install over nothing, and a second run of it has nothing to do" . onFolder $ \base -> do
        unpacked base
        first <- wholly (WholeInstall OneUser) (released base) base
        startup <- traverse (BS.readFile . (base </>)) startupPaths
        kept <- homeFiles base
        second <- wholly (WholeInstall OneUser) (installedProgram base) base
        after <- homeFiles base
        user <- User.getEffectiveUserID
        let sh = installerLine PosixShell <> "\n"
        pure $
          assertEqual "ended" (Just Finished) (outEnded first)
            `andThen` assertEqual "root's command" [("/usr/bin/sudo", ["--", "/usr/bin/install", "-d", "-m", "0755", "-o", show user, base </> "nix"])] (outRan first)
            `andThen` assertEqual "startup files" [sh, "export A=1\n" <> sh, "no newline\n" <> sh, sh, sh, sh, sh, installerLine Fish <> "\n"] startup
            `andThen` assertEqual "again" (Right [], [], []) (outPlan second, outRan second, outSaid second)
            `andThen` assertEqual "unchanged" kept after
            `andThen` assertEqual
              "the user's shell"
              ["Your shell, tcsh, reads none of the startup files: add " <> T.pack (base </> "home/.nix-profile/bin") <> " and then " <> T.pack (base </> "home/.nova-nix/bin") <> " to the front of its PATH."]
              (outNotes first),
      runTestM "without zsh and fish none of their files is written" . onFolder $ \base -> do
        unpacked base
        _ <- installIn True maxBound (WholeInstall OneUser) (\places -> places {Install.placeShells = []}) (released base) base
        written <- filterM (exists . (base </>)) startupPaths
        pure (assertEqual "written" ["home/.profile", "home/.bashrc", "home/.bash_login"] written),
      runTestM "a folder of the store that the user may not enter is refused, whatever is in it" . onFolder $ \base -> do
        folder (base </> "nix/var/nix/db")
        let nix = base </> "nix"
        Posix.setFileMode nix 0
        outcome <- installIn True 0 StoreOnly (inCommon (\common -> common {Uninstall.placeEveryUser = [nix </> "var/nova-nix"]})) (released base) base
        Posix.setFileMode nix 0o755
        root <- (== 0) <$> User.getEffectiveUserID
        -- Root may enter any folder.
        pure (if root then Pass else assertEqual "refused" (Left [StoreRefused Unreadable nix]) (outPlan outcome)),
      runTestM "a run cut short after any step and run again ends where a whole one does" $ do
        let run count = onFolder $ \base -> do
              unpacked base
              cut <- installIn True count (WholeInstall OneUser) id (released base) base
              again <- wholly (WholeInstall OneUser) (released base) base
              third <- wholly (WholeInstall OneUser) (installedProgram base) base
              files <- homeFiles base
              pure (either (const 0) length (outPlan cut), outEnded again, outPlan third, files)
        (steps, _, _, whole) <- run maxBound
        outcomes <- for [0 .. steps] run
        pure $
          assertEqual "steps" 10 steps
            `andThen` assertEqual "each cut" (replicate (steps + 1) (Just Finished, Right [], whole)) [(ending, left, files) | (_, ending, left, files) <- outcomes],
      runTestM "an uninstall after an install leaves each startup file as it was" . onFolder $ \base -> do
        unpacked base
        writeNode (base </> "home/.bashrc") "export A=1\n"
        _ <- wholly (WholeInstall OneUser) (released base) base
        let home = base </> "home"
        places <- placesIn (WholeInstall OneUser) base (installedProgram base) (\_ _ -> pure (ExitFailure 1))
        machine <-
          Uninstall.machineAt
            (\_ -> pure ())
            Uninstall.Places
              { Uninstall.placeCommon = Install.placeCommon places,
                Uninstall.placeFetches = home </> ".cache/nova-nix",
                Uninstall.placeDownloads = home </> ".cache/nix",
                Uninstall.placeProfileHome = home,
                Uninstall.placeState = home </> ".local/state/nix"
              }
        found <- machineLook machine Shared.KeepStore
        steps <- either (ioError . userError . show) (pure . Uninstalling.planSteps) (Uninstalling.uninstallPlan Shared.KeepStore found)
        ending <- runSteps (machinePerform machine) steps
        left <- homeFiles base
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual
              "left"
              (sort [("home/.bash_login", "no newline\n"), ("home/.bashrc", "export A=1\n"), ("home/.profile", ""), ("home/.zprofile", ""), ("home/.zshenv", ""), ("home/z/.zprofile", ""), ("home/z/.zshenv", "")])
              (sort left),
      runTestM "where root is not to be had, nothing is left, and the command is named" . onFolder $ \base -> do
        unpacked base
        kept <- homeFiles base
        outcome <- installIn False maxBound (WholeInstall OneUser) id (released base) base
        after <- homeFiles base
        made <- traverse (exists . (base </>)) ["nix", "home/.nova-nix"]
        pure $
          assertEqual "stopped" True (case outEnded outcome of Just (Stopped [] (MakeNixRoot _) why _) -> "run as root: /usr/bin/install -d" `T.isInfixOf` why; _ -> False)
            `andThen` assertEqual "nothing made" [False, False] made
            `andThen` assertEqual "unchanged" kept after,
      runTestM "the store alone, and root's empty folder is taken" . onFolder $ \base -> do
        -- With no home folder, since a user moved off the test's own would
        -- find one here to be another account's.
        folder (base </> "nix/lost+found")
        user <- User.getEffectiveUserID
        outcome <- installIn False maxBound StoreOnly (inCommon (\common -> common {Uninstall.placeRootUser = user, Uninstall.placeUser = user + 1})) (released base) base
        made <- exists (base </> "home/.nova-nix")
        pure $
          assertEqual "planned" (Right [MakeNixRoot (base </> "nix")]) (outPlan outcome)
            `andThen` assertEqual "no install folder" False made,
      runTestM "a root's command that does the work goes through no sudo as root" . onFolder $ \base -> do
        folder (base </> "home")
        user <- User.getEffectiveUserID
        outcome <- installIn True maxBound StoreOnly (inCommon (\common -> common {Uninstall.placeRootUser = user})) (released base) base
        pure (assertEqual "command" ["/usr/bin/install"] (map fst (outRan outcome))),
      runTestM "root's folder that holds something, or that others can write, is refused, and a plain file is not a folder" . onFolder $ \base -> do
        user <- User.getEffectiveUserID
        let nix = base </> "nix"
            judged = outPlan <$> installIn True 0 StoreOnly (inCommon (\common -> common {Uninstall.placeRootUser = user, Uninstall.placeUser = user + 1})) (released base) base
            refused reason = either (reason `elem`) (const False)
        folder (base </> "nix/store")
        holding <- judged
        removeTree (base </> "nix/store")
        Posix.setFileMode nix 0o775
        group <- judged
        Posix.setFileMode nix 0o777
        open <- judged
        removeTree nix
        writeNode nix ""
        file <- judged
        pure $
          assertEqual "holding something" True (refused (StoreRefused AnotherAccounts nix) holding)
            `andThen` assertEqual "open to the group and to others" [True, True] (map (refused (StoreRefused OpenToOthers nix)) [group, open])
            `andThen` assertEqual "a plain file" True (refused (StoreRefused NotAFolder nix) file),
      runTestM "a root's command that says yes and does nothing fails the step" . onFolder $ \base -> do
        folder (base </> "home")
        outcome <- installIn True maxBound StoreOnly (inCommon (\common -> common {Uninstall.placeRun = \_ _ -> pure ExitSuccess})) (released base) base
        pure (assertEqual "ended" (Just (Stopped [] (MakeNixRoot (base </> "nix")) (T.pack (base </> "nix") <> " is still not yours") [])) (outEnded outcome)),
      runTestM "a read-only and a dangling startup file are left, with what to add to PATH" . onFolder $ \base -> do
        unpacked base
        let home = base </> "home"
            target = base </> "nix/store/made"
        writeNode (home </> ".bashrc") "export A=1\n"
        Posix.setFileMode (home </> ".bashrc") 0o444
        Posix.createSymbolicLink target (home </> ".profile")
        outcome <- wholly (WholeInstall OneUser) (released base) base
        kept <- BS.readFile (home </> ".bashrc")
        made <- exists target
        root <- (== 0) <$> User.getEffectiveUserID
        let advice = "; add " <> T.pack (home </> ".nix-profile/bin") <> " and then " <> T.pack (home </> ".nova-nix/bin") <> " to the front of PATH there yourself"
            left name = any (\line -> ("Left " <> T.pack (home </> name) <> " as it was: ") `T.isPrefixOf` line && advice `T.isSuffixOf` line) (outSaid outcome)
        pure $
          assertEqual "ended" (Just Finished) (outEnded outcome)
            `andThen` assertEqual "nothing made where the link leads" False made
            `andThen` assertEqual "dangling" True (left ".profile")
            -- Root may write any file.
            `andThen` (if root then Pass else assertEqual "read only" ("export A=1\n", True) (kept, left ".bashrc")),
      runTestM "a node others can change, one of a shared group, a folder that cannot be read and a link out" . onFolder $ \base -> do
        folder (base </> "home")
        let store = base </> "nix/store"
        traverse_ folder [base </> "nix", store, store </> "a", store </> "b", store </> "c"]
        writeNode (base </> "outside") ""
        Posix.setFileMode (base </> "outside") 0o666
        Posix.createSymbolicLink (base </> "outside") (store </> "a/out")
        let judged changed = outPlan <$> installIn True 0 StoreOnly changed (released base) base
        fine <- judged id
        writeNode (store </> "b/open") ""
        Posix.setFileMode (store </> "b/open") 0o646
        writeNode (store </> "b/shared") ""
        Posix.setFileMode (store </> "b/shared") 0o664
        writeNode (store </> "c/also") ""
        Posix.setFileMode (store </> "c/also") 0o666
        open <- judged id
        group <- Posix.fileGroup <$> Posix.getFileStatus (store </> "b/shared")
        Posix.setFileMode (store </> "b/open") 0o644
        Posix.setFileMode (store </> "c/also") 0o644
        private <- judged (\places -> places {Install.placePrivateGroup = Just group})
        Posix.setFileMode (store </> "c") 0
        unreadable <- judged (\places -> places {Install.placePrivateGroup = Just group})
        root <- (== 0) <$> User.getEffectiveUserID
        theirs <- judged (inCommon (\common -> common {Uninstall.placeUser = Uninstall.placeUser common + 1}))
        pure $
          assertEqual "a link out" (Right []) fine
            `andThen` assertEqual "the first of the kind" (Left [StoreRefused OpenToOthers (store </> "b/open")]) open
            `andThen` assertEqual "the private group" (Right []) private
            -- Root may read any folder.
            `andThen` (if root then Pass else assertEqual "unreadable" (Left [StoreRefused Unreadable (store </> "c")]) unreadable)
            `andThen` assertEqual "another account's" True (either (StoreRefused AnotherAccounts (base </> "nix") `elem`) (const False) theirs),
      runTestM "a linked store and another's install folder are refused, and nothing changes" . onFolder $ \base -> do
        unpacked base
        folder (base </> "nix")
        folder (base </> "elsewhere")
        Posix.createSymbolicLink (base </> "elsewhere") (base </> "nix/store")
        Posix.createSymbolicLink (base </> "elsewhere") (base </> "home/.nova-nix")
        outcome <- wholly (WholeInstall OneUser) (released base) base
        left <- Dir.listDirectory (base </> "elsewhere")
        pure $
          assertEqual "refused" (Left [StoreRefused Linked (base </> "nix/store"), NotAnInstall (base </> "home/.nova-nix")]) (outPlan outcome)
            `andThen` assertEqual "unchanged" [] left,
      runTestM "upstream's store is left, and the program is installed" . onFolder $ \base -> do
        unpacked base
        writeNode (base </> "nix/var/nix/db/db.sqlite") ""
        outcome <- wholly (WholeInstall OneUser) (released base) base
        installed <- exists (installedProgram base)
        store <- exists (base </> "nix/store")
        pure $
          assertEqual "ended" (Just Finished, [], True, False) (outEnded outcome, outRan outcome, installed, store),
      runTestM "a shell reads the line, finds the profile's programs first and keeps PATH as it was read twice" . onFolder $ \base -> do
        unpacked base
        _ <- wholly (WholeInstall OneUser) (released base) base
        let home = base </> "home"
            expected = home </> ".nix-profile/bin:" <> home </> ".nova-nix/bin:/usr/bin:/bin"
            -- The names of what a shell has set, but for those it sets by
            -- itself as it runs.
            script = "set -eu; . \"$HOME/.profile\"; set | sed -n 's/^\\([A-Za-z_][A-Za-z0-9_]*\\)=.*/\\1/p' >\"$HOME/first\"; . \"$HOME/.profile\"; printf %s \"$PATH\""
            clean = "set -eu; set >/dev/null; set | sed -n 's/^\\([A-Za-z_][A-Za-z0-9_]*\\)=.*/\\1/p' >\"$HOME/without\""
            names file = filter (`notElem` ["_", "PIPESTATUS", "pipestatus"]) . lines <$> readFile file
            options shell = ["-f" | shell == "zsh"]
        results <- for shells $ \shell -> do
          path <- inShell shell (options shell <> ["-c", script]) home
          _ <- inShell shell (options shell <> ["-c", clean]) home
          first <- names (home </> "first")
          without <- names (home </> "without")
          pure (assertEqual (T.pack shell) (expected, []) (path, filter (`notElem` without) first))
        fished <- for fish $ \found -> do
          let line = "source $HOME/.config/fish/conf.d/nova-nix.fish"
          path <- inShell found ["--no-config", "-c", line <> "; " <> line <> "; string join : $PATH"] home
          pure (assertEqual "fish" (expected <> "\n") path)
        removeTree (home </> ".nova-nix")
        gone <- inShell "sh" ["-c", "set -eu; . \"$HOME/.profile\"; printf %s \"$PATH\""] home
        pure (allFailures (results <> maybe [] pure fished <> [assertEqual "with the install gone" "/usr/bin:/bin" gone]))
    ]

#else

testSelfInstallPosixIO :: IO [Bool]
testSelfInstallPosixIO = pure []

#endif
