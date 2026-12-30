{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | @nova-nix self uninstall --daemon@ on Linux and macOS: the plans and their
-- words ("Nix.Cli.Self.Posix.DaemonPlan"), and on POSIX the look and the steps
-- ("Nix.Cli.Self.Posix.Daemon") on a tree of the test's own, with the test
-- user's ids in root's place and the programs recorded and not run.
module Test.SelfUninstallDaemon
  ( testSelfUninstallDaemon,
    testSelfUninstallDaemonIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Nix.Cli.Daemon.Posix.Plan as Daemon
import Nix.Cli.Self.Plan (StoreFate (..))
import Nix.Cli.Self.Posix.DaemonPlan (FileFound (..), Found (..), RootPlan (..), StateBy (..), Step (..), SystemFile (..), VolumeFound (..), fileFound, rootPlan, systemFile, systemLines)
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import qualified Test.DaemonUninstallPosix as Model
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Data.Either (lefts)
import qualified Data.Text.Encoding as TE
import qualified Nix.Cli.Daemon.Posix.Host as Host
import Nix.Cli.Self.Posix.Daemon (Places (..), look, perform)
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as User
import Test.DaemonTree (noAccounts, onFolder, otherGroup, placesIn, writeNode)
import Test.Harness (TestResult (..), allFailures, andThen, assertEqual, quickly, runTest, runTestM)
#else
import Test.Harness (allFailures, assertEqual, quickly, runTest, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

program :: FilePath
program = "/nix/var/nova-nix"

bashrc, pathsFile :: SystemFile
bashrc = systemFile "/etc/bashrc"
pathsFile = systemFile "/etc/paths.d/nova-nix"

-- | An install as the script leaves it.
installed :: Found
installed =
  Found
    { foundDaemon = Model.installed {Daemon.foundHolds = [program, "/etc/bashrc"], Daemon.foundVar = Just ["nix", "nova-nix"]},
      foundStartup = [(bashrc, FileFound True False [])],
      foundStore = True,
      foundStoreMounted = False,
      foundEmptyNix = False,
      foundRunsFromStore = False,
      foundRunsFromVolume = False,
      foundVolume = Nothing
    }

-- | The same on macOS, with its volume.
installedMac :: Found
installedMac =
  installed
    { foundDaemon =
        (foundDaemon installed)
          { Daemon.foundConvention = Daemon.macConvention,
            Daemon.foundUsers = [(1, Daemon.Account 351 350 "nova-nix build user 1")],
            Daemon.foundGroup = Just (Daemon.Group 350 ["_nixbld1"] ["_nixbld1"])
          },
      foundStartup = [(pathsFile, FileFound True False []), (bashrc, FileFound True False [])],
      foundVolume = Just (VolumeFound 0 False (Right volumeRemoval) True),
      foundRunsFromVolume = True
    }

volumeRemoval :: [Volumes.Step]
volumeRemoval = [Volumes.StopBootJob, Volumes.DeleteVolume "V", Volumes.RemoveSupport]

nothing :: Found
nothing = installed {foundDaemon = Model.bare {Daemon.foundNix = Nothing}, foundStartup = [], foundStore = False}

-- | A store and its volume of one user, on a machine with no install for every
-- user but a line of one that went.
oneUsers :: Found
oneUsers =
  installedMac
    { foundDaemon = Model.bare {Daemon.foundConvention = Daemon.macConvention},
      foundStartup = [(bashrc, FileFound True False [])],
      foundVolume = Just (VolumeFound 1000 False (Right volumeRemoval) True)
    }

stepsOf :: StoreFate -> Found -> Either [Text] [Step]
stepsOf fate = either (Left . NE.toList) (Right . rootSteps) . rootPlan fate ByThisRun

record :: FilePath
record = "/nix/.nova-nix-daemon"

kept, removed :: [Step]
kept =
  [Daemon (Daemon.MarkRemoving record), Daemon Daemon.RemoveService, TakeOutLines bashrc]
    <> map
      Daemon
      [ Daemon.GiveStore "/nix/store" (Daemon.Owner 1000 1000),
        Daemon.RemoveUsers (1 NE.:| [2]),
        Daemon.RemoveGroup,
        Daemon.RemoveDaemonDir "/nix/var/nix/daemon-socket",
        Daemon.RemoveDaemonDir "/nix/var/nix/userpool",
        Daemon.RemoveEmptyDir "/nix/var/nix"
      ]
    <> [RemoveProgram program]
    <> map Daemon [Daemon.RemoveEmptyDir "/nix/var", Daemon.GiveNixDir "/nix" (Daemon.Owner 1000 1000), Daemon.RemoveRecord record]
removed =
  concatMap
    ( \case
        Daemon (Daemon.GiveStore _ _) -> []
        Daemon (Daemon.GiveNixDir _ _) -> []
        step@(TakeOutLines _) -> [step, RemoveStoreFiles "/nix/store"]
        step@(Daemon (Daemon.RemoveRecord _)) -> [step, RemoveNix "/nix", RemoveOwnState ByThisRun]
        step -> [step]
    )
    kept

-- | The volume takes what is in the folder of the store with it, and the
-- accounts go after it.
removedMac :: [Step]
removedMac =
  [LeaveVolume, Daemon (Daemon.MarkRemoving record), Daemon Daemon.RemoveService, TakeOutLines pathsFile, TakeOutLines bashrc]
    <> map (OnVolume 0) volumeRemoval
    <> [Daemon (Daemon.RemoveUsers (NE.singleton 1)), Daemon Daemon.RemoveGroup, RemoveOwnState ByThisRun]

-- | What the machine is like once a step is done.
applied :: Found -> Step -> Found
applied found = \case
  LeaveVolume -> found {foundRunsFromVolume = False}
  RemoveOwnState _ -> found
  -- With its record gone, the folder of a store that is removed is empty.
  Daemon step@(Daemon.RemoveRecord _) -> found {foundDaemon = Model.applied (foundDaemon found) step, foundEmptyNix = not (foundStore found) && isNothing (foundVolume found)}
  Daemon step -> found {foundDaemon = Model.applied (foundDaemon found) step}
  TakeOutLines file ->
    let left = filter ((/= file) . fst) (foundStartup found)
     in onDaemon (\daemon -> daemon {Daemon.foundHolds = filter (/= systemPath file) (Daemon.foundHolds daemon)}) found {foundStartup = left}
  RemoveProgram gone ->
    onDaemon
      ( \daemon ->
          daemon
            { Daemon.foundHolds = filter (/= gone) (Daemon.foundHolds daemon),
              Daemon.foundVar = fmap (filter (/= "nova-nix")) (Daemon.foundVar daemon)
            }
      )
      found
  RemoveStoreFiles _ -> found {foundStore = False}
  RemoveNix _ -> onDaemon (\daemon -> daemon {Daemon.foundNix = Nothing}) found {foundEmptyNix = False}
  OnVolume _ step -> (if step == Volumes.DeleteVolume "V" then emptied else id) found {foundVolume = fmap (\volume -> volume {volumeSteps = fmap (filter (/= step)) (volumeSteps volume)}) (foundVolume found)}
  where
    onDaemon change machine = machine {foundDaemon = change (foundDaemon machine)}
    emptied machine =
      onDaemon
        ( \daemon ->
            daemon
              { Daemon.foundNix = Nothing,
                Daemon.foundRecord = Daemon.NoRecord,
                Daemon.foundVar = Nothing,
                Daemon.foundState = Nothing,
                Daemon.foundDaemonDirs = [],
                Daemon.foundHolds = []
              }
        )
        machine {foundStore = False, foundRunsFromVolume = False, foundVolume = fmap (\volume -> volume {volumeTakesStore = False}) (foundVolume machine)}

-- | Cut a run off after any step and run it again, on both systems and with
-- the store kept and removed.
prop_runAgainDoesTheRest :: QC.Property
prop_runAgainDoesTheRest =
  QC.forAll ((,) <$> QC.elements [KeepStore, RemoveStore] <*> QC.elements [installed, installedMac]) $ \(fate, found) ->
    case stepsOf fate found of
      Left refusals -> QC.counterexample (show refusals) False
      Right steps ->
        QC.conjoin
          [ QC.counterexample (show count) (stepsOf fate (again fate found (take count steps)) QC.=== Right (expected found count steps))
          | count <- [0 .. length steps]
          ]
  where
    -- The run after one that was cut short starts from the volume again, where
    -- it is there.
    again _ found done = let left = foldl' applied found done in left {foundRunsFromVolume = foundRunsFromVolume found && volumeThere done}
    volumeThere done = not (any (\case OnVolume _ (Volumes.DeleteVolume _) -> True; _ -> False) done)
    -- What a run starts with and ends with is done each time.
    expected found count steps =
      [LeaveVolume | foundRunsFromVolume found, LeaveVolume `elem` steps, volumeThere (take count steps)]
        <> filter (`notElem` [LeaveVolume, RemoveOwnState ByThisRun]) (drop count steps)
        <> [RemoveOwnState ByThisRun | RemoveOwnState ByThisRun `elem` steps]

testSelfUninstallDaemon :: IO [Bool]
testSelfUninstallDaemon = do
  putStrLn "self uninstall --daemon:"
  sequence
    [ runTest "plans" $
        allFailures
          [ assertEqual "kept" (Right kept) (stepsOf KeepStore installed),
            assertEqual "removed" (Right removed) (stepsOf RemoveStore installed),
            assertEqual "removed with its volume" (Right removedMac) (stepsOf RemoveStore installedMac),
            assertEqual "one user's store and volume stay" (Right [TakeOutLines bashrc]) (stepsOf RemoveStore oneUsers),
            assertEqual "and a volume that is not mounted" (Right [TakeOutLines bashrc]) (stepsOf RemoveStore oneUsers {foundStore = False}),
            assertEqual "and what cannot be read of it refuses nothing" (Right [TakeOutLines bashrc]) (stepsOf RemoveStore oneUsers {foundVolume = Just (VolumeFound 1000 False (Left ["no"]) False)}),
            assertEqual "a volume that cannot go" (Left ["no"]) (stepsOf RemoveStore installedMac {foundVolume = Just (VolumeFound 0 False (Left ["no"]) False)}),
            assertEqual "nothing" (Right []) (stepsOf KeepStore nothing),
            assertEqual "nothing but what is the user's" (Right [RemoveOwnState ByThisRun]) (stepsOf RemoveStore nothing),
            assertEqual
              "an empty folder of the store"
              (Right [RemoveNix "/nix", RemoveOwnState ByThisRun])
              (stepsOf RemoveStore nothing {foundDaemon = Model.bare, foundEmptyNix = True}),
            assertEqual
              "a line that stays keeps /nix root's"
              (Right (filter (`notElem` (TakeOutLines bashrc : drop (length kept - 2) kept)) kept))
              (stepsOf KeepStore installed {foundStartup = [(bashrc, FileFound False True [])]}),
            assertEqual
              "a volume on the store"
              (Left ["/nix/store has a volume mounted on it, which has to be unmounted first"])
              (stepsOf RemoveStore installed {foundStoreMounted = True}),
            assertEqual
              "a program in the store"
              (Left True)
              (either (Left . any ("runs from the store" `T.isInfixOf`)) Right (stepsOf RemoveStore installed {foundRunsFromStore = True})),
            assertEqual
              "the daemon's refusals"
              (Left [Daemon.refusalText (Daemon.Mounted "/nix/store/x")])
              (stepsOf KeepStore installed {foundDaemon = (foundDaemon installed) {Daemon.foundMounts = ["/nix/store/x"]}})
          ],
      runTestM "a run cut short and run again does the rest" (quickly prop_runAgainDoesTheRest),
      runTest "whose the store is now is said" $
        assertEqual
          "note"
          (Right True)
          (any ("is kept, and is the user with id 1000's from now on" `T.isInfixOf`) . rootNotes <$> either (Left . NE.toList) Right (rootPlan KeepStore ByThisRun installed)),
      runTest "the user's own state is left to the user's run, which asks, and goes only with the store" $
        let planned found = either (Left . NE.toList) (Right . rootSteps) (rootPlan RemoveStore ByTheUsersRun found)
         in allFailures
              [ assertEqual "it goes" (Right [RemoveOwnState ByTheUsersRun]) (drop (length removed - 1) <$> planned installed),
                assertEqual "with nothing else to do" (Right [RemoveOwnState ByTheUsersRun]) (planned nothing),
                assertEqual "it stays" (Right [TakeOutLines bashrc]) (planned oneUsers)
              ],
      runTest "a volume that is not mounted says that it is the daemon's" $
        assertEqual
          "steps"
          (Right (map (OnVolume 0) volumeRemoval <> [RemoveOwnState ByThisRun]))
          (stepsOf RemoveStore nothing {foundVolume = Just (VolumeFound 0 True (Right volumeRemoval) False)}),
      runTest "what is a startup file of the system's" $
        assertEqual
          "files"
          [(True, False), (True, False), (True, False), (False, False)]
          [ (systemOwn file, systemPath file == "")
          | file <- map systemFile ["/etc/profile.d/nova-nix.sh", "/etc/fish/conf.d/nova-nix.fish", "/etc/paths.d/nova-nix", "/etc/bashrc"]
          ],
      runTest "only the script's own lines are taken out" $
        let judged = fileFound program
            line = BS.concat (take 1 (systemLines program bashrc))
            mine = "export PATH=/nix/var/nova-nix/bin\n"
            changes found = (fileChanges found, fileNames found, length (fileNotes found))
         in allFailures
              [ assertEqual "ours" (True, False, 0) (changes (judged bashrc True ("a\n" <> line <> "\n"))),
                assertEqual "another's line stays and names it" (True, True, 0) (changes (judged bashrc True (line <> "\n" <> mine))),
                assertEqual "others can change it" (False, True, 1) (changes (judged bashrc False (line <> "\n"))),
                assertEqual "not ours" (False, False, 0) (changes (judged bashrc False "a\n")),
                assertEqual "the file of paths.d" (True, False, 0) (changes (judged pathsFile True "/nix/var/nova-nix/bin\n")),
                assertEqual "one that holds more" (False, True, 1) (changes (judged pathsFile True "/nix/var/nova-nix/bin\n/x\n")),
                assertEqual "an empty file of its own" (True, False, 0) (changes (judged pathsFile True ""))
              ]
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- A tree of the test's own
-- ---------------------------------------------------------------------------

testSelfUninstallDaemonIO :: IO [Bool]
testSelfUninstallDaemonIO = do
  putStrLn "self uninstall --daemon on a tree:"
  sequence
    [ runTestM "keeps the store and every other byte, and a second run does nothing" $ run KeepStore $ \base -> do
        store <- Dir.doesFileExist (base </> "nix/store/a-x/file")
        left <- Dir.listDirectory (base </> "nix")
        pure (assertEqual "kept" (True, ["store"]) (store, left)),
      runTestM "removes the store and the folder of the store" $ run RemoveStore $ \base -> do
        there <- Dir.doesDirectoryExist (base </> "nix")
        pure (assertEqual "/nix" False there),
      runTestM "the program alone is an install, whose store is walked and given back" . onFolder $ \base -> do
        writeNode (base </> "nix/store/a-x/file") 0o644
        writeNode (base </> "nix/var/nova-nix/bin/nova-nix") 0o755
        (daemon, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        given <- otherGroup
        found <- look (Places (noAccounts daemon) Nothing (\_ -> pure True)) KeepStore user
        pure $
          assertEqual "no other trace" False (Daemon.installTraces (foundDaemon found))
            `andThen` assertEqual
              "given"
              (Right True)
              (elem (Daemon (Daemon.GiveStore (base </> "nix/store") (Daemon.Owner user given))) <$> stepsOf KeepStore found)
    ]
  where
    run fate check = onFolder $ \base -> do
      let programs = base </> "nix/var/nova-nix"
          rc = base </> "bashrc"
          own = base </> "nova-nix.sh"
          scripted file = BS.concat [line <> "\n" | line <- systemLines programs (systemFile file)]
          mine = "# mine\r\nalias a=b\n"
      writeNode (base </> "nix/store/a-x/file") 0o644
      writeNode (programs </> "bin/nova-nix") 0o755
      writeNode (base </> "nix/var/nova-nix.previous.1/bin/nova-nix") 0o755
      writeNode (base </> "unit") 0o644
      Posix.setFileMode (base </> "nix") 0o755
      BS.writeFile rc (mine <> scripted rc)
      BS.writeFile own (scripted own)
      (daemon, _) <- placesIn base
      user <- fromIntegral <$> User.getEffectiveUserID
      -- The programs are no part of the test's own process.
      let places = Places daemon {Host.placeStartup = [rc, own]} Nothing (\_ -> pure True)
          planned = rootPlan fate ByThisRun <$> look places fate user
      planned >>= \case
        Left refusals -> pure (Fail (T.pack (show refusals)))
        Right plan -> do
          done <- traverse (perform (\_ -> pure ()) places) (rootSteps plan)
          bytes <- BS.readFile rc
          gone <- traverse (Dir.doesPathExist . (base </>)) ["nova-nix.sh", "unit", "nix/var/nova-nix"]
          again <- planned
          checked <- check base
          pure $
            assertEqual "steps" [] (lefts done)
              `andThen` assertEqual ("bytes of " <> TE.decodeUtf8Lenient mine) mine bytes
              `andThen` assertEqual "gone" [False, False, False] gone
              `andThen` assertEqual "again" (Right [RemoveOwnState ByThisRun | fate == RemoveStore]) (either (Left . NE.toList) (Right . rootSteps) again)
              `andThen` checked

#else

testSelfUninstallDaemonIO :: IO [Bool]
testSelfUninstallDaemonIO = pure []

#endif
