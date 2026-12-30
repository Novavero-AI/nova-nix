{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | @nova-nix self install --daemon@ on Linux and macOS: the plans
-- ("Nix.Cli.Self.Posix.DaemonInstallPlan"), and on POSIX the look and the steps
-- ("Nix.Cli.Self.Posix.DaemonInstall") on a tree of the test's own, with the
-- test user's ids in root's place, the programs recorded and not run, and a
-- daemon that answers as the test says.
module Test.SelfInstallDaemon
  ( testSelfInstallDaemon,
    testSelfInstallDaemonIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (makeVersion)
import Nix.Cli.Args (CliOpts (..), Command (..), parseArgs)
import qualified Nix.Cli.Daemon.Posix.InstallPlan as Daemon
import qualified Nix.Cli.Daemon.Posix.Plan as Daemon
import Nix.Cli.Exchange (InstallState (..), ProgramFound (..))
import Nix.Cli.Self.Plan (Confirmation (..), DaemonPart (..), EncryptAsked (..), Place (..), sudoRefusal)
import Nix.Cli.Self.Posix.DaemonInstallPlan (Found (..), RootPlan (..), StartupFound (..), Step (..), rootPlan, startupChange, startupWritten)
import Nix.Cli.Self.Posix.DaemonPlan (systemFile, systemLines)
import Nix.Cli.Self.StartupFile (withoutLines)
import Nix.Profile.Generation (Changes (..))
import qualified Test.DaemonInstallPosix as Model
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Traversable (for)
import Nix.Cli.Daemon.Posix.Host (Host (..))
import qualified Nix.Cli.Daemon.Posix as Daemon
import qualified Nix.Cli.Daemon.Posix.Host as Host
import Nix.Cli.Release (releaseContents, releaseRequired)
import Nix.Cli.Self.Posix.DaemonInstall (Places (..), machineAt)
import Nix.Cli.Self.Run (Machine (..))
import qualified System.Directory as Dir
import System.FilePath ((</>))
import qualified System.Posix.User as User
import Test.DaemonTree (nodeAt, onFolder, placesIn, writeNode)
import Test.Harness (TestResult (Fail), andThen, assertEqual, quickly, runTest, runTestM)
#else
import Test.Harness (assertEqual, quickly, runTest, runTestM)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

unpackedAt, installed :: ProgramFound
unpackedAt = ReleaseProgram "/tmp/release" []
installed = InstalledProgram Whole

-- | A machine with nothing, and a release unpacked on it.
nothing :: Found
nothing =
  Found
    { foundDaemon = Model.fresh,
      foundMaking = Right [],
      foundPlace = NoFolder,
      foundProgram = unpackedAt,
      foundVersion = makeVersion [1, 0],
      foundInstalled = False,
      foundStartup = [StartupFound (systemFile "/etc/bashrc") True "A=1\n"],
      foundAnswers = False,
      foundOwnInstall = Nothing
    }

-- | A finished install, looked at by its own program.
finished :: Found
finished =
  nothing
    { foundDaemon = Model.made,
      foundPlace = HoldsInstall,
      foundProgram = installed,
      foundInstalled = True,
      foundStartup = [written (StartupFound (systemFile "/etc/bashrc") True "A=1\n")],
      foundAnswers = True
    }

written :: StartupFound -> StartupFound
written found = found {startupBytes = startupChange "/nix/var/nova-nix" (startupFile found) (startupBytes found)}

-- | The finished install with another unit than this release writes.
oldUnit :: Found -> Found
oldUnit found = found {foundDaemon = (foundDaemon found) {Daemon.installService = [(file, Just (mode, "old")) | (file, _) <- Daemon.installService (foundDaemon found), let mode = Daemon.serviceFileMode file]}}

stepsOf :: Found -> Either [Text] [Step]
stepsOf = either (Left . NE.toList) (Right . rootSteps) . rootPlan

units :: [Daemon.ServiceFile]
units = map fst (Daemon.installService Model.made)

old :: [Daemon.ServiceFile]
old = [file {Daemon.serviceFileText = "old"} | file <- units]

writes :: [Daemon.Step]
writes = map Daemon.WriteUnit units <> [Daemon.EnableUnit]

-- | What a machine is once a step is done on it.
applied :: Found -> Step -> Found
applied found = \case
  MakeStore _ _ -> found {foundMaking = Right []}
  Daemon step -> found {foundDaemon = Model.applied (foundDaemon found) step}
  StopDaemon -> found {foundAnswers = False}
  PlaceRelease _ -> found {foundPlace = HoldsInstall, foundInstalled = True}
  Exchange _ steps _ -> (foldl applied found (map Daemon steps)) {foundAnswers = True}
  WriteStartup file -> found {foundStartup = [if startupFile there == file then written there else there | there <- foundStartup found]}
  StartDaemon -> found {foundAnswers = True}

-- | A run cut short after any number of steps is finished by another from the
-- release, after which the installed program has nothing to do.
finishes :: Found -> QC.Property
finishes found = case stepsOf found of
  Left why -> QC.counterexample (show why) False
  Right steps -> QC.forAll (QC.choose (0, length steps)) $ \cut ->
    let stopped = foldl applied found (take cut steps)
     in case stepsOf stopped of
          Left why -> QC.counterexample (show why) False
          Right rest ->
            QC.counterexample (show (take cut steps, rest)) $
              stepsOf (foldl applied stopped rest) {foundProgram = installed} QC.=== Right []

testSelfInstallDaemon :: IO [Bool]
testSelfInstallDaemon = do
  putStrLn "self install --daemon:"
  sequence
    [ runTest "over nothing the release is put there before the service, then the startup files and the start" $
        assertEqual
          "the order"
          (Right ["PlaceRelease", "WriteUnit", "EnableUnit", "MarkInstalled", "WriteStartup", "StartDaemon"])
          (filter (`elem` ["PlaceRelease", "WriteUnit", "EnableUnit", "MarkInstalled", "WriteStartup", "StartDaemon"]) . map named <$> stepsOf nothing),
      runTest "a finished install has nothing to do" $
        assertEqual "steps" (Right []) (stepsOf finished),
      runTest "a daemon that does not answer with this release is started again, and nothing else" $
        assertEqual "steps" (Right [StopDaemon, StartDaemon]) (stepsOf finished {foundAnswers = False}),
      runTest "the daemon is stopped before its unit changes" $
        assertEqual "steps" (Right (StopDaemon : map Daemon writes <> [StartDaemon])) (stepsOf (oldUnit finished)),
      runTest "another release is exchanged with the daemon there, its old unit kept for the way back" $
        assertEqual
          "steps"
          (Right [Exchange "/tmp/release" [] units, Exchange "/tmp/release" writes old])
          (concat <$> traverse stepsOf [finished {foundProgram = unpackedAt}, (oldUnit finished) {foundProgram = unpackedAt}]),
      runTest "so is one of the installer's script, which writes one of the two files that macOS has" $
        let script = Daemon.ServiceFile "/support/nova-nix-daemon" 0o755 "new"
            plist = Daemon.ServiceFile "/plist" 0o644
            found = finished {foundProgram = unpackedAt, foundDaemon = (foundDaemon finished) {Daemon.installService = [(script, Nothing), (plist "new", Just (0o644, "old"))]}}
         in assertEqual
              "steps"
              (Right [Exchange "/tmp/release" [Daemon.WriteUnit script, Daemon.WriteUnit (plist "new"), Daemon.EnableUnit] [plist "old"]])
              (stepsOf found),
      runTest "a release that lacks files, another program, or a folder of something else is refused" $
        assertEqual
          "refused"
          [True, True, True]
          [ either (any (T.isInfixOf word)) (const False) (stepsOf found)
          | (word, found) <-
              [ ("lacks bin/x", nothing {foundProgram = ReleaseProgram "/tmp/release" ["bin/x"]}),
                ("is not the installed program", nothing {foundProgram = LooseProgram "/tmp/nova-nix"}),
                ("does not hold a nova-nix install", nothing {foundPlace = HoldsSomethingElse})
              ]
          ],
      runTest "a startup file root does not have alone is left and named, and the owner's own install is told of" $
        let found = finished {foundStartup = [StartupFound (systemFile "/etc/bashrc") False ""], foundOwnInstall = Just "/home/a/.nova-nix"}
         in assertEqual
              "steps and notes"
              (Right ([], True, True))
              ( either
                  (Left . NE.toList)
                  (\plan -> Right (rootSteps plan, any (T.isInfixOf "/etc/bashrc is a symbolic link") (rootNotes plan), any (T.isInfixOf "/home/a/.nova-nix") (rootNotes plan)))
                  (rootPlan found)
              ),
      runTest "which startup files an install writes" $
        let there = (`elem` ["/etc/bashrc", "/etc/bash.bashrc", "/etc/profile.d", "/etc/fish"])
            picked local = [path | path <- candidates, startupWritten there local (systemFile path)]
            candidates = ["/etc/bashrc", "/etc/zshrc", "/etc/bash.bashrc", "/etc/bash.bashrc.local", "/etc/profile.d/nova-nix.sh", "/etc/fish/conf.d/nova-nix.fish", "/etc/paths.d/nova-nix"]
         in assertEqual
              "files"
              ( ["/etc/bashrc", "/etc/bash.bashrc", "/etc/profile.d/nova-nix.sh", "/etc/fish/conf.d/nova-nix.fish"],
                ["/etc/bashrc", "/etc/bash.bashrc.local", "/etc/profile.d/nova-nix.sh", "/etc/fish/conf.d/nova-nix.fish"]
              )
              (picked False, picked True),
      runTestM "a line goes at the start of a shell's file, once, in the place of the script's, and comes out again" $
        quickly $
          QC.forAll (BS.concat <$> QC.listOf (QC.elements ["a", "b", "\n"])) $ \bytes ->
            let file = systemFile "/etc/bashrc"
                ours = systemLines "/nix/var/nova-nix" file
                after = startupChange "/nix/var/nova-nix" file (bytes <> BS.concat (map (<> "\n") (drop 1 ours)))
                kept = withoutLines (drop 1 ours) after
             in kept
                  QC.=== after
                  QC..&&. take 1 ours QC.=== take 1 (lines8 after)
                  QC..&&. startupChange "/nix/var/nova-nix" file after QC.=== after,
      runTest "the file of paths.d holds the folder, and one that holds more is left" $
        assertEqual
          "bytes"
          ["/nix/var/nova-nix/bin\n", "/x\n"]
          (map (startupChange "/nix/var/nova-nix" (systemFile "/etc/paths.d/nova-nix")) ["", "/x\n"]),
      runTestM "a run cut short after any step is finished by another, over nothing, over a store and over an old release"
        $ quickly
        $ QC.conjoin
          [ finishes nothing,
            finishes nothing {foundDaemon = Model.oneUser},
            finishes (oldUnit finished) {foundProgram = unpackedAt, foundAnswers = True},
            -- An exchange that was cut with the old program moved away.
            finishes (oldUnit finished) {foundProgram = unpackedAt, foundInstalled = False, foundAnswers = False}
          ],
      runTest "root's own run is refused where sudo started it for someone else" $
        assertEqual "refused" [False, False, True] (map (isJust . sudoRefusal) [Nothing, Just "0", Just "501"]),
      runTest "what root's part is asked by" $
        assertEqual
          "commands"
          [ Right (CmdSelfDaemonPart (InstallDaemon WhereFileVault) 501 AskFirst MakeChanges),
            Right (CmdSelfDaemonPart (InstallDaemon EncryptAnyway) 501 AssumeYes DryRun)
          ]
          (map (fmap optCommand . parseArgs . words) ["self install --daemon --owner 501", "self install --daemon --encrypt --yes --dry-run --owner 501"])
    ]
  where
    named = \case
      PlaceRelease _ -> "PlaceRelease" :: String
      WriteStartup _ -> "WriteStartup"
      StartDaemon -> "StartDaemon"
      Daemon (Daemon.WriteUnit _) -> "WriteUnit"
      Daemon Daemon.EnableUnit -> "EnableUnit"
      Daemon (Daemon.MarkInstalled _) -> "MarkInstalled"
      _ -> "other"
    lines8 = BS.split 10

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- A tree of the test's own
-- ---------------------------------------------------------------------------

-- | A release in a folder, whose program holds the text given, with modes an
-- unpacking under another file mask leaves.
release :: FilePath -> BS.ByteString -> IO ()
release folder text =
  for_ (releaseContents <> drop (length releaseContents) releaseRequired) $ \entry -> case entry of
    "share/nova-nix" -> pure ()
    "libexec/nova-nix" -> writeNode (folder </> entry </> "sh") 0o700
    "bin/nova-nix" -> writeNode (folder </> entry) 0o700 >> BS.writeFile (folder </> entry) text
    _ -> writeNode (folder </> entry) 0o600

-- | The places of a tree, with a daemon that answers as release 1.0 where the
-- program that is installed holds the text given.
installPlaces :: FilePath -> BS.ByteString -> IO (Places, IO [(String, [String])])
installPlaces base answering = do
  (daemon, ran) <- placesIn base
  writeNode (base </> "programs/useradd") 0o755
  writeNode (base </> "programs/groupadd") 0o755
  Dir.createDirectoryIfMissing True (base </> "etc")
  pure
    ( Places
        { placeDaemon = daemon,
          placeRootAlone = \_ -> pure True,
          placeProgram = base </> "release/bin/nova-nix",
          placeVersion = makeVersion [1, 0],
          placeEncrypt = WhereFileVault,
          placeSettings = pure (Right (Nothing, [])),
          placeRuns = \_ -> pure (Right ()),
          placeAsk = \_ -> do
            there <- Dir.doesFileExist (base </> "nix/var/nova-nix/bin/nova-nix")
            running <- if there then BS.readFile (base </> "nix/var/nova-nix/bin/nova-nix") else pure ""
            pure (if running == answering then Right "nova-nix 1.0" else Left "it does not answer"),
          placeHomeOf = \_ -> pure Nothing,
          placeWait = 0
        },
      ran
    )

perform :: Places -> Step -> IO (Either Text ())
perform places step = do
  user <- fromIntegral <$> User.getEffectiveUserID
  machine <- machineAt (\_ -> pure ()) places user
  machinePerform machine step

-- | An install of the text @old@ with a unit that holds it too, the release
-- @new@ unpacked beside it, and the exchange of the one for the other.
exchanged :: BS.ByteString -> FilePath -> IO (Either Text (), [BS.ByteString], [(String, [String])])
exchanged answering base = do
  (places, ran) <- installPlaces base answering
  let root = base </> "nix/var/nova-nix"
      unit = base </> "unit"
      file = Daemon.ServiceFile unit 0o644
  release root "old"
  release (base </> "release") "new"
  writeNode unit 0o644
  BS.writeFile unit "old"
  ended <- perform places (Exchange (base </> "release") [Daemon.WriteUnit (file "new")] [file "old"])
  now <- traverse BS.readFile [root </> "bin/nova-nix", unit]
  (ended,now,) <$> ran

testSelfInstallDaemonIO :: IO [Bool]
testSelfInstallDaemonIO = do
  putStrLn "self install --daemon on a tree:"
  sequence
    [ runTestM "a release is put there with the modes of a release, whatever those it came with" $ onFolder $ \base -> do
        (places, _) <- installPlaces base "new"
        release (base </> "release") "new"
        ended <- perform places (PlaceRelease (base </> "release"))
        modes <- traverse (fmap fst . nodeAt . (base </>)) ["nix/var/nova-nix/bin", "nix/var/nova-nix/bin/nova-nix", "nix/var/nova-nix/LICENSE"]
        pure (assertEqual "ended" (Right ()) ended `andThen` assertEqual "modes" [0o755, 0o755, 0o644] modes),
      runTestM "a new release that answers stays, with its unit, the daemon stopped before and started after" $ onFolder $ \base -> do
        (ended, now, ran) <- exchanged "new" base
        pure $
          assertEqual "ended" (Right ()) ended
            `andThen` assertEqual "program and unit" ["new", "new"] now
            `andThen` assertEqual "stops and starts" ["stop", "restart"] [verb | ("systemctl", verb : _) <- ran, verb `elem` ["stop", "restart"]],
      runTestM "a new release whose daemon does not answer goes back with the old unit, and the old daemon is started" $ onFolder $ \base -> do
        (ended, now, ran) <- exchanged "old" base
        pure $
          assertEqual "says where the log is" True (either (T.isInfixOf "journalctl -u unit") (const False) ended)
            `andThen` assertEqual "program and unit" ["old", "old"] now
            `andThen` assertEqual "stops and starts" ["stop", "restart", "stop", "restart"] [verb | ("systemctl", verb : _) <- ran, verb `elem` ["stop", "restart"]],
      runTestM "a daemon that does not answer is asked until its time is over, and one of another release once" $ onFolder $ \base -> do
        (places, _) <- installPlaces base "new"
        outcomes <- for [(300000, Left "it does not answer"), (60000000, Right "nova-nix 0.9")] $ \(time, answer) -> do
          asked <- newIORef []
          ended <- perform places {placeWait = time, placeAsk = \left -> answer <$ modifyIORef' asked (left :)} StartDaemon
          (ended,) <$> readIORef asked
        pure $ case outcomes of
          [(Left silent, limits), (Left other, once)] ->
            assertEqual "what each says" (True, True) ("it does not answer" `T.isInfixOf` silent, "nova-nix 0.9" `T.isInfixOf` other)
              `andThen` assertEqual "less time is left at each ask" (True, True) (length limits > 1, and (zipWith (<) limits (drop 1 limits)))
              `andThen` assertEqual "asks" 1 (length once)
          _ -> Fail (T.pack ("a start that did not fail: " <> show outcomes)),
      runTestM "the line goes in the file beside /etc/bash.bashrc where that one reads it" $ onFolder $ \base -> do
        (places, _) <- installPlaces base "new"
        user <- fromIntegral <$> User.getEffectiveUserID
        release (base </> "release") "new"
        let paths = map (base </>) ["bash.bashrc", "bash.bashrc.local"]
            daemon = (placeDaemon places) {Host.placeStartup = paths}
        chosen <- for ["alias a=b\n", "test -s /etc/bash.bashrc.local && . /etc/bash.bashrc.local\n"] $ \text -> do
          BS.writeFile (base </> "bash.bashrc") text
          machine <- machineAt (\_ -> pure ()) places {placeDaemon = daemon} user
          map startupFile . foundStartup <$> machineLook machine ()
        pure (assertEqual "files" (map (pure . systemFile) paths) chosen),
      runTestM "startup files take the line, and lose it again, every other byte as it was" $ onFolder $ \base -> do
        (places, _) <- installPlaces base "new"
        let path = base </> "bashrc"
            file = systemFile path
            mine = "# mine\r\nalias a=b\n"
        BS.writeFile path mine
        ended <- perform places (WriteStartup file)
        with <- BS.readFile path
        let without = withoutLines (systemLines (base </> "nix/var/nova-nix") file) with
        pure (assertEqual "ended" (Right ()) ended `andThen` assertEqual "with and without" (False, mine) (with == mine, without)),
      runTestM "what turns out after the store's folder is made goes on where it is less, and stops where it is more" $ onFolder $ \base -> do
        outcomes <- for [(False, True), (True, False)] $ \(before, after) -> do
          (places, _) <- installPlaces base "new"
          user <- fromIntegral <$> User.getEffectiveUserID
          release (base </> "release") "new"
          -- One of the daemon's folders, there or not, as a volume that is
          -- mounted may show it.
          let daemon = placeDaemon places
              pool = base </> "nix/var/nix/userpool"
              make = Daemon.perform daemon . Daemon.MakeDaemonDir
              set there = if there then make pool else Dir.removePathForcibly pool
              host = (Host.placeHost daemon) {hostMakeNix = \_ _ -> pure (Right [("make it", Right <$> set after)])}
          for_ ["nix", "nix/var", "nix/var/nix"] $ make . (base </>)
          set before
          machine <- machineAt (\_ -> pure ()) places {placeDaemon = daemon {Host.placeHost = host}} user
          _ <- machineLook machine ()
          machinePerform machine (MakeStore 0 "make it")
        pure (assertEqual "outcomes" [True, False] (map (either (const False) (const True)) outcomes))
    ]

#else

testSelfInstallDaemonIO :: IO [Bool]
testSelfInstallDaemonIO = pure []

#endif
