{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | What @daemon install@ and @daemon uninstall@ do macOS's way
-- ("Nix.Cli.Daemon.Posix.Darwin"): the plans where they differ from Linux's,
-- the files of the service, and the accounts and launchd on a model that
-- answers the programs.  On macOS the ACLs and the mounts are tried too.
-- Windows has none of it.  How the volume comes to be is tried with the
-- volume's own tests ("Test.SelfVolume").
module Test.DaemonDarwin
  ( testDaemonDarwin,
    testDaemonDarwinIO,
  )
where

#if !defined(mingw32_HOST_OS)

import Control.Exception (IOException, finally, try)
import qualified Data.ByteString as BS
import Data.Foldable (for_)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Data.Word (Word32)
import Nix.Cli.Daemon.Posix (Places (..), lookAt, lookToInstall, perform)
import Nix.Cli.Daemon.Posix.Darwin (darwinHost, darwinPlaces, readBuildUsers)
import Nix.Cli.Daemon.Posix.Host (Host (..))
import Nix.Cli.Daemon.Posix.InstallPlan (InstallFound (..), darwinPlist, darwinScript, installPlan)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Found (..), Owner (..), ServiceFile (..), Step (..), Survey (..), covers, describeStep, isOurAccount, macConvention, planNotes, planSteps, uninstallPlan)
import Nix.Cli.Self.Posix.Volume (System (..), systemAt)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Info (os)
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as User
import System.Process (callProcess, readProcess)
import Test.DaemonInstallPosix (cleanPlatform, fresh, oneUser)
import Test.DaemonTree (onFolder, placesIn, writeNode)
import Test.DaemonUninstallPosix (bare)
import Test.Harness (andThen, assertEqual, runTest, runTestM)

-- | A Mac's host for a test that no access control list is a part of, which
-- runs on Linux too, where the calls that read one fail.
noLists :: Host -> Host
noLists host
  | os == "darwin" = host
  | otherwise = host {hostAclAllows = \_ -> pure False}

macUser :: Word32 -> Account
macUser number = Account (350 + number) 350 ("nova-nix build user " <> T.pack (show number))

onMacOs :: InstallFound -> InstallFound
onMacOs found = found {installSeen = (installSeen found) {foundConvention = macConvention}}

-- | A record of @dscl -readall@, as it prints one.
record :: Text -> Maybe Text -> Maybe Text -> Text -> [Text]
record name user group note =
  ["PrimaryGroupID: " <> gid | Just gid <- [group]]
    <> ["RealName:", " " <> note, "RecordName: " <> name]
    <> ["UniqueID: " <> uid | Just uid <- [user]]

listing :: [[Text]] -> Text
listing = T.unlines . concatMap (<> ["-"])

printedUsers :: Text
printedUsers =
  listing
    [ record "_nixbld1" (Just "351") (Just "350") "nova-nix build user 1",
      record "_nixbld2" Nothing Nothing "nova-nix build user 2",
      record "_nixbld3" Nothing (Just "350") "nova-nix build user 3",
      record "_nixbld4" Nothing Nothing "somebody",
      record "_nixbld5" (Just "900") Nothing "nova-nix build user 5",
      ["PrimaryGroupID: 70", "RealName:", " World Wide Web Server", "RecordName: _www www", "UniqueID: 70"]
    ]

-- | A Mac's programs, given what each command answers, with what was run.
fakeSystem :: FilePath -> ([String] -> (ExitCode, Text)) -> IO (System, IO [[String]], IO [Text])
fakeSystem base answers = do
  ran <- newIORef []
  said <- newIORef []
  let system =
        (systemAt base (\line -> modifyIORef' said (<> [line])))
          { systemRun = \program arguments _ -> do
              let command = takeFileName program : arguments
              modifyIORef' ran (<> [command])
              before <- readIORef ran
              let (status, printed) = case command of
                    -- A job that was booted out is gone at the second look.
                    "launchctl" : "print" : _
                      | ["launchctl", "bootout"] `elem` map (take 2) before,
                        length (filter ((== ["launchctl", "print"]) . take 2) before) > 2 ->
                          (ExitFailure 113, "")
                    _ -> answers command
              pure (status, TE.encodeUtf8 printed),
            systemPause = \_ -> pure ()
          }
  pure (system, readIORef ran, readIORef said)

testDaemonDarwin :: IO [Bool]
testDaemonDarwin = do
  putStrLn "daemon install on macOS:"
  let failed = either (Left . NE.toList) Right . installPlan
  sequence
    [ runTest "the build users are made before the store is taken, with macOS's names and ids" $
        assertEqual
          "plan"
          (Right [MakeGroup, MakeUsers (1 :| [2 .. 32]), MarkConverting "/nix/.nova-nix-daemon", TakeNix "/nix" (Owner 1000 1000)])
          (take 4 <$> failed (onMacOs oneUser))
          `andThen` assertEqual
            "words"
            "make the build users _nixbld1 to _nixbld32"
            (describeStep macConvention (MakeUsers (1 :| [2 .. 32])))
          `andThen` assertEqual "launchd" "have launchd start the daemon when the machine starts" (describeStep macConvention EnableUnit),
      runTest "an account left unfinished is finished, and an uninstall removes it" $
        let unfinished seen = seen {foundConvention = macConvention, foundUsers = [(1, macUser 1)], foundUnfinished = [2]}
            found = fresh {installSeen = unfinished (installSeen fresh)}
         in assertEqual
              "made"
              (Right [MakeUsers (2 :| [3 .. 32])])
              (filter isMake <$> failed found)
              `andThen` assertEqual
                "removed"
                (Right [RemoveUsers (1 :| [2])])
                (either (Left . NE.toList) (Right . filter isRemoval . planSteps) (uninstallPlan (unfinished bare))),
      runTest "what dscl prints: ours, the unfinished and another's" $
        let (users, unfinished) = readBuildUsers macConvention printedUsers
         in assertEqual "unfinished" [2, 3] unfinished
              `andThen` assertEqual "there" [1, 4, 5] (map fst users)
              `andThen` assertEqual "whose" [True, False, False] (map (uncurry (isOurAccount macConvention)) users),
      runTest "a volume that is not mounted keeps its store, and the rest is removed" $
        let unmounted = bare {foundConvention = macConvention, foundService = True, foundNix = Nothing, foundUnmounted = True}
         in either
              (assertEqual "planned" [] . NE.toList)
              (\plan -> assertEqual "steps" [RemoveService] (planSteps plan) `andThen` assertEqual "said" True (any ("until the volume is mounted" `T.isInfixOf`) (planNotes plan)))
              (uninstallPlan unmounted),
      runTest "the PATH lines of macOS's own places are looked for" $
        assertEqual
          "startup"
          [True, True, True]
          [ file `elem` placeStartup (darwinPlaces (\_ -> pure ()))
          | file <- ["/etc/paths.d/nova-nix", "/opt/homebrew/etc/fish/conf.d/nova-nix.fish", "/opt/local/etc/fish/conf.d/nova-nix.fish"]
          ],
      runTest "the script waits for the program, which the property list starts by the script" $
        assertEqual
          "script"
          "#!/bin/sh\n# Runs the nova-nix daemon.\n/bin/wait4path '/nix/var/nova-nix/bin/nova-nix' && exec '/nix/var/nova-nix/bin/nova-nix' daemon\n"
          (darwinScript "/nix/var/nova-nix/bin/nova-nix")
          `andThen` assertEqual
            "plist"
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
              "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">",
              "<plist version=\"1.0\">",
              "<dict>",
              "  <key>Label</key>",
              "  <string>label</string>",
              "  <key>RunAtLoad</key>",
              "  <true/>",
              "  <key>KeepAlive</key>",
              "  <true/>",
              "  <key>ProgramArguments</key>",
              "  <array>",
              "    <string>/s</string>",
              "  </array>",
              "  <key>StandardErrorPath</key>",
              "  <string>/l</string>",
              "  <key>SoftResourceLimits</key>",
              "  <dict>",
              "    <key>NumberOfFiles</key>",
              "    <integer>1048576</integer>",
              "  </dict>",
              "</dict>",
              "</plist>"
            ]
            (T.lines (darwinPlist "label" "/s" "/l"))
    ]
  where
    isMake = \case
      MakeUsers _ -> True
      _ -> False
    isRemoval = \case
      RemoveUsers _ -> True
      _ -> False

-- | A Mac whose launchd has no job loaded.
noJob :: [String] -> (ExitCode, Text)
noJob command = (if "launchctl" `elem` command then ExitFailure 113 else ExitSuccess, "")

-- | The places given, where the folder of the store is on a volume of its
-- own: @\/dev@ is on another device than a test's folder.
onVolume :: Places -> Places
onVolume places = places {placeRoot = "/dev"}

testDaemonDarwinIO :: IO [Bool]
testDaemonDarwinIO = do
  putStrLn "daemon install on a model of a Mac:"
  sequence $
    [ runTestM "a build user is made a key at a time, the note first and the id last, and listed" $ onFolder $ \base -> do
        (system, ran, _) <- fakeSystem base (const (ExitSuccess, ""))
        (places, _) <- placesIn base
        let host = darwinHost system
        hostMakeGroup host places
        hostMakeUser host places 7
        commands <- ran
        let create key value = ["dscl", ".", "-create", "/Users/_nixbld7", key, value]
        pure $
          assertEqual
            "ran"
            [ ["dseditgroup", "-o", "create", "-r", "nova-nix build users", "-i", "350", "nixbld"],
              create "RealName" "nova-nix build user 7",
              create "IsHidden" "1",
              create "NFSHomeDirectory" "/var/empty",
              create "UserShell" "/sbin/nologin",
              create "PrimaryGroupID" "350",
              create "UniqueID" "357",
              ["dseditgroup", "-o", "edit", "-t", "user", "-a", "_nixbld7", "nixbld"]
            ]
            commands,
      runTestM "where privacy settings refuse dscl, an install says so and a removal leaves the user" $ onFolder $ \base -> do
        let refused = "<main> delete status: eDSPermissionError\nDS Error: -14120 (eDSPermissionError)"
        (system, _, said) <- fakeSystem base (const (ExitFailure 40, refused))
        (places, _) <- placesIn base
        let host = darwinHost system
        made <- tried (hostMakeUser host places 1)
        hostRemoveUser host places 2
        leftover <- said
        pure $
          assertEqual "explained" True (either ("run this in Terminal" `T.isInfixOf`) (const False) made)
            `andThen` assertEqual "left" [True] (map ("Left the user _nixbld2 in place" `T.isPrefixOf`) leftover),
      runTestM "a removal waits for launchd to have unloaded the job, whatever bootout answers" $ onFolder $ \base -> do
        (system, ran, _) <- fakeSystem base (\command -> (if "bootout" `elem` command then ExitFailure 36 else ExitSuccess, ""))
        (places, _) <- placesIn base
        let host = darwinHost system
            files = hostServicePaths host places
        for_ files $ \file -> writeNode file 0o644
        hostRemoveService host places
        commands <- ran
        left <- traverse Dir.doesFileExist files
        pure $
          assertEqual "ran" ["print", "bootout", "print", "print"] [verb | "launchctl" : verb : _ <- commands]
            `andThen` assertEqual "files" [False, False, False] left,
      runTestM "a job that stays loaded keeps its files" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (places, _) <- placesIn base
        let host = darwinHost system {systemRun = \_ _ _ -> pure (ExitSuccess, "")}
            files = hostServicePaths host places
        for_ files $ \file -> writeNode file 0o644
        ended <- tried (hostRemoveService host places)
        left <- traverse Dir.doesFileExist files
        pure $
          assertEqual "failed" True (either ("is still loaded" `T.isInfixOf`) (const False) ended)
            `andThen` assertEqual "files" [True, True, True] left,
      runTestM "a removal cut short after any file is seen and finished" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base noJob
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        let host = darwinHost system
            places = plain {placeHost = host}
            files = hostServicePaths host places
        outcomes <- for [files, drop 1 files, drop 2 files] $ \present -> do
          for_ present $ \file -> writeNode file 0o644
          seen <- foundService <$> lookAt places user
          hostRemoveService host places
          left <- traverse Dir.doesFileExist files
          pure (seen, or left)
        none <- foundService <$> lookAt places user
        pure $
          assertEqual "seen and gone" (replicate 3 (True, False)) outcomes
            `andThen` assertEqual "nothing" False none,
      runTestM "a job that is loaded is unloaded before it is started again" $ onFolder $ \base -> do
        (places, _) <- placesIn base
        texts <- for [ExitSuccess, ExitFailure 113] $ \status -> do
          (system, _, _) <- fakeSystem base (const (status, ""))
          hostStartText (darwinHost system) places
        pure (assertEqual "bootout" [True, False] (map ("launchctl bootout" `T.isInfixOf`) texts)),
      runTestM "a folder of the store on the device of / holds no store" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base noJob
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        let places = plain {placeHost = darwinHost system}
            looked at = do
              found <- lookAt at user
              pure (isJust (foundNix found), foundUnmounted found)
        none <- looked places
        Dir.createDirectory (placeNix places)
        unmounted <- looked places
        mounted <- looked (onVolume places)
        pure $
          assertEqual "no folder" (False, False) none
            `andThen` assertEqual "not mounted" (False, True) unmounted
            `andThen` assertEqual "mounted" (True, False) mounted,
      runTestM "what lets others change the job's files is found, there or not" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        let places = plain {placeHost = noLists (darwinHost system)}
            script = systemSupport system </> "nova-nix-daemon"
            open = filter (base `covers`) . installProgramOpen <$> lookToInstall places user (base </> "bin/nova-nix") (Right (Nothing, []))
        Dir.createDirectoryIfMissing True (takeDirectory script)
        Posix.setFileMode (takeDirectory script) 0o777
        missing <- open
        Posix.setFileMode (takeDirectory script) 0o755
        writeNode script 0o777
        there <- open
        pure $
          assertEqual "the folder" [takeDirectory script] missing
            `andThen` assertEqual "the file" [script] there,
      runTestM "a disabled service is told from an enabled one" $ onFolder $ \base -> do
        (places, _) <- placesIn base
        states <- for ["disabled", "true", "enabled", "false"] $ \value -> do
          (system, _, _) <- fakeSystem base (const (ExitSuccess, "\t\"ai.novavero.nova-nix.daemon\" => " <> value <> "\n"))
          hostServiceEnabled (darwinHost system) places
        pure (assertEqual "enabled" [False, False, True, True] states),
      runTestM "an install writes the script and the property list, and then has nothing to write" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (plain, _) <- placesIn base
        let places = plain {placeHost = noLists (darwinHost system)}
            program = base </> "nix/var/nova-nix/bin/nova-nix"
            look = lookToInstall places 0 program (Right (Nothing, []))
        -- A Mac has both folders that hold the files' own.
        Dir.createDirectoryIfMissing True (takeDirectory (systemSupport system))
        first <- look
        for_ [step | step@(WriteUnit _) <- [WriteUnit file | (file, _) <- installService first]] (perform places)
        again <- look
        modes <- for (installService again) (\(file, _) -> Posix.fileMode <$> Posix.getFileStatus (serviceFilePath file))
        pure $
          assertEqual "platform" cleanPlatform (installPlatform first)
            `andThen` assertEqual "no helper is asked for" Nothing (installNoHelper first)
            `andThen` assertEqual "written" [True, True] [there == Just (serviceFileMode file, serviceFileText file) | (file, there) <- installService again]
            `andThen` assertEqual "modes" [0o755, 0o644] (map (`mod` 0o1000) modes)
    ]
      <> [test | os == "darwin", test <- [aclsGo, aclsJudged, flagsGo, mountsRead, plistReads]]
  where
    aclsGo =
      runTestM "a take clears the access control list of a file, a folder and a link, and finds one that is back" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        own <- fromIntegral <$> User.getEffectiveGroupID
        let nix = base </> "nix"
            folder = nix </> "store/a-x"
            file = folder </> "data"
            link = folder </> "out"
            places = onVolume plain {placeHost = darwinHost system, placeRootGroup = own}
        writeNode file 0o644
        writeNode (base </> "outside") 0o644
        Posix.createSymbolicLink (base </> "outside") link
        for_ [nix, nix </> "store", folder, file] $ \path -> Posix.setOwnerAndGroup path (-1) (fromIntegral own)
        Posix.setSymbolicLinkOwnerAndGroup link (-1) (fromIntegral own)
        let allow = "everyone allow readattr"
            mark = do
              for_ [folder, file] $ \path -> callProcess "/bin/chmod" ["+a", allow, path]
              callProcess "/bin/chmod" ["-h", "+a", allow, link]
            marked = for [folder, file, link] $ \path -> length . filter ("allow" `T.isInfixOf`) . T.lines . T.pack <$> readProcess "/bin/ls" ["-lde", path] ""
            toGive = surveyToGive . foundSurvey . installSeen <$> lookToInstall places user (nix </> "bin/nova-nix") (Right (Nothing, []))
        mark
        before <- marked
        perform places (TakeNix nix (Owner user own))
        taken <- marked
        settled <- toGive
        callProcess "/bin/chmod" ["+a", allow, file]
        back <- toGive
        pure $
          assertEqual "marked" [1, 1, 1] before
            `andThen` assertEqual "taken" [0, 0, 0] taken
            `andThen` assertEqual "settled" False settled
            `andThen` assertEqual "one is back" True back
    aclsJudged =
      runTestM "an access control list that allows something opens a path, and one that denies does not" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        let places = plain {placeHost = darwinHost system}
            folder = base </> "bin"
            running = folder </> "nova-nix"
            open = filter (base `covers`) . installProgramOpen <$> lookToInstall places user running (Right (Nothing, []))
            acl arguments path = callProcess "/bin/chmod" (arguments <> [path])
        writeNode running 0o755
        Posix.setFileMode folder 0o755
        none <- open
        acl ["+a", "everyone deny writeattr"] running
        denied <- open
        acl ["+a", "everyone allow readattr"] running
        file <- open
        acl ["-N"] running
        acl ["+a", "everyone allow readattr"] folder
        above <- open
        pure $
          assertEqual "none" [] none
            `andThen` assertEqual "deny" [] denied
            `andThen` assertEqual "allow" [running] file
            `andThen` assertEqual "above" [folder] above
    flagsGo =
      runTestM "a take clears the flags that would stop it" $ onFolder $ \base -> do
        (system, _, _) <- fakeSystem base (const (ExitSuccess, ""))
        (plain, _) <- placesIn base
        user <- fromIntegral <$> User.getEffectiveUserID
        own <- fromIntegral <$> User.getEffectiveGroupID
        let nix = base </> "nix"
            folder = nix </> "store/a-x"
            file = folder </> "data"
            places = plain {placeHost = darwinHost system, placeRootGroup = own}
            flags path = readProcess "/bin/ls" ["-ldO", path] ""
        writeNode file 0o664
        for_ [nix, nix </> "store", folder, file] $ \path -> Posix.setOwnerAndGroup path (-1) (fromIntegral own)
        Posix.setFileMode folder 0o775
        callProcess "/usr/bin/chflags" ["uchg", file]
        callProcess "/usr/bin/chflags" ["uappnd", folder]
        ( do
            perform places (TakeNix nix (Owner user own))
            left <- traverse flags [folder, file]
            pure (assertEqual "cleared" [False, False] [any (`isInfixOf` line) ["uchg", "uappnd"] | line <- left])
          )
          `finally` callProcess "/usr/bin/chflags" ["-R", "nouchg,nouappnd", nix]
    mountsRead =
      runTestM "the mount table has the root, which root made" $ do
        table <- placeMounts (darwinPlaces (\_ -> pure ()))
        pure (assertEqual "root" [False] [kind == "fuse" | ("/", kind) <- table])
    plistReads =
      runTestM "plutil reads the property list" $ onFolder $ \base -> do
        let path = base </> "job.plist"
        BS.writeFile path (TE.encodeUtf8 (darwinPlist "label" "/s" "/l"))
        said <- readProcess "/usr/bin/plutil" ["-lint", path] ""
        pure (assertEqual "lint" True ("OK\n" `isSuffixOf` said))
    tried action =
      try action >>= \case
        Left (failure :: IOException) -> pure (Left (T.pack (show failure)))
        Right done -> pure (Right done)

#else

testDaemonDarwin, testDaemonDarwinIO :: IO [Bool]
testDaemonDarwin = pure []
testDaemonDarwinIO = pure []

#endif
