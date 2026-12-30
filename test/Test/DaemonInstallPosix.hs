{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | @nova-nix daemon install@ on Linux: the plans
-- ("Nix.Cli.Daemon.Posix.InstallPlan"), and on POSIX the look and the steps
-- ("Nix.Cli.Daemon.Posix") on a tree of the test's own, with the test user's
-- ids in root's place and the programs recorded and not run.
module Test.DaemonInstallPosix
  ( testDaemonInstallPosix,
    testDaemonInstallPosixIO,

    -- * What the tests of macOS use too
    cleanPlatform,
    fresh,
    oneUser,

    -- * What the tests of @self install --daemon@ use too
    made,
    applied,
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.Cli.Args (CliOpts (..), Command (..), parseArgs)
import Nix.Cli.Daemon.Command (windowsOnly)
import Nix.Cli.Daemon.Posix.InstallPlan (InstallFound (..), Platform (..), installPlan, stepsAfterMaking, unitText)
import Nix.Profile.Generation (Changes (..))
import Test.DaemonUninstallPosix (bare, ourAccount)
import Test.Harness (allFailures, andThen, assertEqual, quickly, runTest, runTestM)
import qualified Test.QuickCheck as QC
#if !defined(mingw32_HOST_OS)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Fault (..), Found (..), Group (..), NixDir (..), Owner (..), Record (..), Refusal (..), ServiceFile (..), Step (..), Survey (..), buildUserId, buildUserName, buildsIn, cleanSurvey, linuxConvention)
import Control.Exception (IOException, bracket, try)
import Control.Monad (when)
import qualified Data.ByteString as BS
import Data.Foldable (for_, traverse_)
import Data.List (isInfixOf, isPrefixOf, sortOn)
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import System.Info (os)
import System.Process (readProcess)
import Nix.Cli.Daemon.Posix (Accounts (..), Places (..), lookToInstall, perform)
import Nix.Cli.Daemon.Posix.Host (Host (..))
import qualified Network.Socket as Socket
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as User
import Test.DaemonTree (nodeAt, onFolder, otherGroup, placesIn, writeNode)
#else
import Nix.Cli.Daemon.Posix.Plan (Account (..), Fault (..), Found (..), Group (..), NixDir (..), Owner (..), Record (..), Refusal (..), ServiceFile (..), Step (..), Survey (..), buildUserName, cleanSurvey, linuxConvention)
#endif

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

program :: FilePath
program = "/nix/var/nova-nix/bin/nova-nix"

unitPath :: FilePath
unitPath = "/etc/systemd/system/nova-nix-daemon.service"

unitFile :: ServiceFile
unitFile = ServiceFile unitPath 0o644 (unitText "/nix" program)

holding :: Text -> InstallFound -> InstallFound
holding text found = found {installService = [(unitFile, Just (serviceFileMode unitFile, text))]}

-- | A machine with no @\/nix@.
fresh :: InstallFound
fresh =
  InstallFound
    { installSeen = bare {foundOwnerId = 0, foundOwner = Just (Owner 0 0), foundNix = Nothing},
      installPlatform = cleanPlatform,
      installNixNames = [],
      installFolders = [],
      installGroupIdHolder = Nothing,
      installPrivateGroup = Nothing,
      installUserIdHolders = [],
      installConfigGroup = Right Nothing,
      installConfigOpen = [],
      installProgram = program,
      installProgramOpen = [],
      installNoHelper = Nothing,
      installService = [(unitFile, Nothing)],
      installServiceEnabled = False,
      installRootGroup = 0
    }

-- | A store as an install for one user leaves it, to be taken from them.
oneUser :: InstallFound
oneUser =
  fresh
    { installSeen =
        bare
          { foundNix = Just (NixDir 1000 1000 0o755),
            foundSurvey = cleanSurvey {surveyToGive = True}
          },
      installNixNames = ["store"],
      installFolders = [("/nix", NixDir 1000 1000 0o755), ("/nix/store", NixDir 1000 1000 0o755)]
    }

allUsers :: NonEmpty Word32
allUsers = 1 :| [2 .. 32]

daemonFolders :: [FilePath]
daemonFolders = ["/nix/var", "/nix/var/nix", "/nix/var/nix/daemon-socket", "/nix/var/nix/userpool"]

stepsOf :: InstallFound -> Either [Refusal] [Step]
stepsOf = either (Left . NE.toList) Right . installPlan

fromAccounts :: [Step]
fromAccounts =
  [MakeGroup, MakeUsers allUsers, ShareStore "/nix/store"]
    <> map MakeDaemonDir daemonFolders
    <> [WriteUnit unitFile, EnableUnit, MarkInstalled "/nix/.nova-nix-daemon"]

-- | An install that is made.
made :: InstallFound
made = foldl' applied fresh (MakeNixDir "/nix" : MarkConverting "/nix/.nova-nix-daemon" : fromAccounts)

seeing :: (Found -> Found) -> InstallFound -> InstallFound
seeing change found = found {installSeen = change (installSeen found)}

folderNow :: FilePath -> NixDir -> InstallFound -> InstallFound
folderNow path dir found =
  found {installFolders = (path, dir) : filter ((/= path) . fst) (installFolders found)}

applied :: InstallFound -> Step -> InstallFound
applied found = \case
  MakeNixDir nix -> seeing (\seen -> seen {foundNix = Just rootFolder}) (folderNow nix rootFolder found)
  MarkConverting _ -> seeing (\seen -> seen {foundRecord = RecordedConverting}) found
  TakeNix nix _ ->
    seeing
      (\seen -> seen {foundNix = Just rootFolder, foundSurvey = cleanSurvey})
      (folderNow nix rootFolder (folderNow "/nix/store" rootFolder found))
  MakeGroup -> seeing (\seen -> seen {foundGroup = Just (Group 30000 [] [])}) found
  MakeUsers numbers ->
    seeing
      ( \seen ->
          seen
            { foundUsers = foundUsers seen <> [(number, ourAccount number) | number <- NE.toList numbers],
              foundGroup = fmap (listing (NE.toList numbers)) (foundGroup seen)
            }
      )
      found
  JoinGroup numbers -> seeing (\seen -> seen {foundGroup = fmap (listing (NE.toList numbers)) (foundGroup seen)}) found
  ShareStore store -> folderNow store (NixDir 0 30000 0o1775) found
  MakeDaemonDir folder -> folderNow folder rootFolder found
  WriteUnit file -> (holding (serviceFileText file) found) {installServiceEnabled = False}
  EnableUnit -> found {installServiceEnabled = True}
  MarkInstalled _ -> seeing (\seen -> seen {foundRecord = RecordedInstalled}) found
  _ -> found
  where
    rootFolder = NixDir 0 0 0o755
    listing numbers group =
      let names = map (buildUserName linuxConvention) numbers
       in group {groupMembers = groupMembers group <> names, groupListed = groupListed group <> names}

plans :: [(Text, InstallFound, Either [Refusal] [Step])]
plans =
  [ ("no /nix", fresh, Right (MakeNixDir "/nix" : MarkConverting "/nix/.nova-nix-daemon" : fromAccounts)),
    ( "a store of one user's",
      oneUser,
      Right (MarkConverting "/nix/.nova-nix-daemon" : TakeNix "/nix" (Owner 1000 1000) : fromAccounts)
    ),
    ("an install that is made", made, Right []),
    ( "a take cut short between an owner and a mode is finished",
      folderNow "/nix/var" (NixDir 0 0 0o775) oneUser,
      stepsOf oneUser
    ),
    ( "what the owner's own group can write is theirs, as a umask of 002 leaves it",
      folderNow "/nix/store" (NixDir 1000 1000 0o775) (folderNow "/nix/var" (NixDir 1000 1000 0o775) oneUser {installPrivateGroup = Just 1000}),
      stepsOf oneUser
    ),
    ( "root's own store with no record is root's to install over",
      oneUser {installSeen = (installSeen oneUser) {foundOwnerId = 0, foundOwner = Just (Owner 0 0), foundNix = Just (NixDir 0 0 0o755)}},
      Right (MarkConverting "/nix/.nova-nix-daemon" : TakeNix "/nix" (Owner 0 0) : fromAccounts)
    ),
    ( "an install the script made has its unit written alone",
      holding "another" made,
      Right [WriteUnit unitFile, EnableUnit]
    ),
    ( "a file of the service with another mode is written again",
      made {installService = [(unitFile, Just (0o600, serviceFileText unitFile))]},
      Right [WriteUnit unitFile, EnableUnit]
    ),
    ( "a daemon folder that not every user reaches is made so",
      folderNow "/nix/var" (NixDir 0 0 0o700) made,
      Right [MakeDaemonDir "/nix/var"]
    ),
    ( "a record a run cut short did not finish is no one's",
      fresh {installSeen = bare {foundOwnerId = 1000, foundOwner = Just (Owner 1000 1000)}, installNixNames = [".nova-nix-daemon.new", "lost+found"]},
      stepsOf fresh {installSeen = bare {foundOwnerId = 1000, foundOwner = Just (Owner 1000 1000)}}
    ),
    ("a unit systemd has not read, or does not start at boot", made {installServiceEnabled = False}, Right [EnableUnit]),
    ( "a store that is to be taken again is recorded as such first",
      seeing (\seen -> seen {foundSurvey = cleanSurvey {surveyToGive = True}}) made,
      Right [MarkConverting "/nix/.nova-nix-daemon", TakeNix "/nix" (Owner 0 0), MarkInstalled "/nix/.nova-nix-daemon"]
    ),
    ( "a build user in the group by its account alone is listed",
      seeing (\seen -> seen {foundGroup = fmap (\group -> group {groupListed = drop 1 (groupListed group)}) (foundGroup seen)}) made,
      Right [JoinGroup (1 :| [])]
    )
  ]

refusals :: [(Text, InstallFound, [Refusal])]
refusals =
  [ ("NixOS", platform cleanPlatform {platformNixOS = True}, [NixOSMachine]),
    ("no systemd", seeing (\seen -> seen {foundSystemd = False}) (platform cleanPlatform {platformWsl = True}), [SystemdOff True]),
    ("SELinux", platform cleanPlatform {platformSelinux = True}, [SelinuxEnforcing]),
    ("no useradd", platform cleanPlatform {platformMissing = ["useradd"]}, [NoProgram "useradd"]),
    ("a read-only /etc", platform cleanPlatform {platformUnwritable = ["/etc"]}, [CannotWrite "/etc"]),
    ("a link", seen' (\seen -> seen {foundLinks = ["/nix/store"]}), [NotAFolder "/nix/store"]),
    ("upstream's database", seen' (\seen -> seen {foundUpstream = Just "db"}), [UpstreamStore "db"]),
    ("a /nix of another's", seen' (\seen -> seen {foundNix = Just (NixDir 5 5 0o755)}), [NixOfAnother "/nix"]),
    ("no account for the owner", seen' (\seen -> seen {foundOwner = Nothing, foundOwnerId = 7}), [NixOfAnother "/nix", NoSuchOwner 7]),
    ("a node at fault", seen' (\seen -> seen {foundSurvey = Survey True [Unfit WorldWritable "f"]}), [Unfit WorldWritable "f"]),
    ("a mount", seen' (\seen -> seen {foundMounts = ["m"]}), [Mounted "m"]),
    ("a folder others can write", folderNow "/nix/var" (NixDir 0 0 0o775) made, [OthersWrite "/nix/var"]),
    ("a store everyone can write", folderNow "/nix/store" (NixDir 0 30000 0o1777) made, [OthersWrite "/nix/store"]),
    ("a store another group can write", folderNow "/nix/store" (NixDir 0 100 0o775) made, [OthersWrite "/nix/store"]),
    ("a shared group on a one-user store", withGroup (Just 1000) 100, [OthersWrite "/nix/var"]),
    ("the owner's group on a finished install", folderNow "/nix/var" (NixDir 0 1000 0o775) made {installPrivateGroup = Just 1000}, [OthersWrite "/nix/var"]),
    ("root's group on a finished install", folderNow "/nix/var" (NixDir 0 0 0o775) made, [OthersWrite "/nix/var"]),
    ("a program in the store", oneUser {installProgram = "/nix/store/a-x/bin/nova-nix"}, [ProgramInStore "/nix/store/a-x/bin/nova-nix"]),
    ( "another tool's /nix",
      fresh {installSeen = bare, installNixNames = ["other"]},
      [AnotherTool "/nix"]
    ),
    ( "a user that is not ours",
      seen' (\seen -> seen {foundUsers = [(1, Account 30001 30000 "Nix build user 1")]}),
      [ForeignUser "nixbld1"]
    ),
    ("a build user's id taken", oneUser {installUserIdHolders = [(3, "ada")]}, [UserIdTaken 30003 "nixbld3" "ada"]),
    ("the group's id taken", oneUser {installGroupIdHolder = Just "docker"}, [ForeignGroup "its id 30000 belongs to docker"]),
    ("a group of another id", seen' (\seen -> seen {foundGroup = Just (Group 999 [] [])}), [ForeignGroup "its id is 999, not 30000"]),
    ("a group with a stranger", seen' (\seen -> seen {foundGroup = Just (Group 30000 ["ada"] ["ada"])}), [ForeignGroup "it holds ada"]),
    ("another build-users-group", oneUser {installConfigGroup = Right (Just "staff")}, [ConfigGroup "staff"]),
    ("a configuration that does not read", oneUser {installConfigGroup = Left "why"}, [ConfigUnread "why"]),
    ("programs others can change", oneUser {installProgramOpen = ["/opt/a", "/opt/b"]}, [ProgramOpen ("/opt/a" :| ["/opt/b"])]),
    ("no sandbox helper", oneUser {installNoHelper = Just "h"}, [NoHelper "h"]),
    ("a path the unit cannot name", oneUser {installProgram = "/opt/a b/nova-nix"}, [ProgramName "/opt/a b/nova-nix"]),
    ("a configuration others can change", oneUser {installConfigOpen = [("f", "d" :| [])]}, [ConfigOpen "f" ("d" :| [])])
  ]
  where
    platform facts = oneUser {installPlatform = facts}
    seen' change = seeing change oneUser
    withGroup private group = folderNow "/nix/var" (NixDir 1000 group 0o775) oneUser {installPrivateGroup = private}

-- | Cut a run off after any step and run it again.
prop_runAgainDoesTheRest :: QC.Property
prop_runAgainDoesTheRest =
  QC.forAll (QC.elements [fresh, oneUser, made {installService = [(unitFile, Nothing)]}]) $ \found ->
    case stepsOf found of
      Left why -> QC.counterexample (show why) False
      Right steps ->
        QC.conjoin
          [ stepsOf (foldl' applied found (take count steps)) QC.=== Right (drop count steps)
          | count <- [0 .. length steps]
          ]

cleanPlatform :: Platform
cleanPlatform = Platform False False False [] []

none :: Maybe ()
none = Nothing

testDaemonInstallPosix :: IO [Bool]
testDaemonInstallPosix = do
  putStrLn "daemon install on Linux:"
  sequence
    [ runTest "--owner is read, and the flags that are Windows's are refused" $
        assertEqual "--owner" (Right (CmdDaemonInstall Nothing Nothing (Just 5) DryRun)) (optCommand <$> parseArgs ["daemon", "install", "--owner", "5", "--dry-run"])
          `andThen` assertEqual "root may be named, as whose store it is" (Right (CmdDaemonInstall Nothing Nothing (Just 0) MakeChanges)) (optCommand <$> parseArgs ["daemon", "install", "--owner", "0"])
          `andThen` assertEqual
            "refused"
            [True, True, True, False]
            (map isJust [windowsOnly (Just ()) Nothing Nothing, windowsOnly none (Just ()) Nothing, windowsOnly none Nothing (Just ()), windowsOnly none none Nothing]),
      runTest "plans" $ allFailures [assertEqual label expected (stepsOf found) | (label, found, expected) <- plans],
      runTest "what is refused" $ allFailures [assertEqual label (Left expected) (stepsOf found) | (label, found, expected) <- refusals],
      runTestM "a run cut short and run again does the rest" (quickly prop_runAgainDoesTheRest),
      runTest "the folder of the store is not made again once what comes before has made it" $
        assertEqual "after making" [MakeGroup] (stepsAfterMaking [()] [MakeNixDir "/nix", MakeGroup])
          `andThen` assertEqual "with nothing to make" [MakeNixDir "/nix"] (stepsAfterMaking ([] :: [()]) [MakeNixDir "/nix"]),
      runTest "the unit" $
        assertEqual
          "unit"
          ( T.unlines
              [ "[Unit]",
                "Description=nova-nix daemon",
                "RequiresMountsFor=/nix/store /nix/var/nix /nix/var/nova-nix/bin",
                "StartLimitIntervalSec=60",
                "StartLimitBurst=5",
                "",
                "[Service]",
                "Type=notify",
                "ExecStart=/nix/var/nova-nix/bin/nova-nix daemon",
                "Restart=on-failure",
                "RestartSec=5",
                "LimitNOFILE=1048576",
                "TasksMax=1048576",
                "OOMPolicy=continue",
                "",
                "[Install]",
                "WantedBy=multi-user.target"
              ]
          )
          (unitText "/nix" program)
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- A tree of the test's own
-- ---------------------------------------------------------------------------

-- | A store as one user keeps it, with links that lead out of it.
oneUserTree :: FilePath -> IO ()
oneUserTree base = do
  let store = base </> "nix/store"
  writeNode (base </> "outside/file") 0o666
  writeNode (store </> "a-x/bin/run") 0o555
  writeNode (store </> "a-x/data") 0o444
  Posix.createSymbolicLink (base </> "outside") (store </> "a-x/out")
  Posix.createSymbolicLink (base </> "outside/file") (store </> "a-x/file")
  Posix.setFileMode (store </> "a-x/bin") 0o555
  Posix.setFileMode (store </> "a-x") 0o555
  Posix.setFileMode store 0o755
  Posix.setFileMode (base </> "nix") 0o755
  own <- User.getEffectiveGroupID
  for_ (map (base </>) ["nix", "nix/store", "nix/store/a-x", "nix/store/a-x/bin", "nix/store/a-x/bin/run", "nix/store/a-x/data"]) $ \path ->
    Posix.setOwnerAndGroup path (-1) own
  for_ (map (store </>) ["a-x/out", "a-x/file"]) $ \path -> Posix.setSymbolicLinkOwnerAndGroup path (-1) own

treeNodes :: [FilePath]
treeNodes = ["", "store", "store/a-x", "store/a-x/bin", "store/a-x/bin/run", "store/a-x/data", "store/a-x/out", "store/a-x/file"]

-- | The places of a folder for an install, where the test user is root and a
-- supplementary group of theirs is root's.
installPlaces :: FilePath -> IO (Places, Word32, Word32)
installPlaces base = do
  (places, _) <- placesIn base
  user <- fromIntegral <$> User.getEffectiveUserID
  given <- otherGroup
  Dir.createDirectoryIfMissing True (base </> "etc")
  for_ ["useradd", "groupadd"] $ \name -> writeNode (base </> "programs" </> name) 0o755
  pure (places {placeRootGroup = given}, user, given)

-- | The places given, where the action runs once the walk has come to remove
-- what the node at the path carries.
whileStripped :: FilePath -> IO () -> Places -> IO Places
whileStripped path action places = do
  node <- Posix.fileID <$> Posix.getSymbolicLinkStatus path
  let strip _ fd _ = do
        status <- Posix.getFdStatus fd
        when (Posix.fileID status == node) action
  pure places {placeHost = (placeHost places) {hostStripAttributes = strip}}

testDaemonInstallPosixIO :: IO [Bool]
testDaemonInstallPosixIO = do
  putStrLn "daemon install on a tree:"
  sequence $
    [ runTestM "takes a store and gives it back as it was, following no link" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
        (places, user, given) <- installPlaces base
        own <- fromIntegral <$> User.getEffectiveGroupID
        before <- traverse (nodeAt . (nix </>)) treeNodes
        outside <- traverse (nodeAt . (base </>)) ["outside", "outside/file"]
        perform places (TakeNix nix (Owner user own))
        taken <- traverse (nodeAt . (nix </>)) treeNodes
        perform places (GiveStore (nix </> "store") (Owner user own))
        perform places (GiveNixDir nix (Owner user own))
        back <- traverse (nodeAt . (nix </>)) treeNodes
        outsideAfter <- traverse (nodeAt . (base </>)) ["outside", "outside/file"]
        pure $
          assertEqual "taken" (replicate (length treeNodes) given) (map snd taken)
            `andThen` assertEqual "back" before back
            `andThen` assertEqual "outside" outside outsideAfter,
      runTestM "what build users left in the builds folder stays theirs, and a take cut short finishes" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            left = buildsIn nix </> "x/tmp"
        writeNode left 0o666
        (places, user, given) <- installPlaces base
        own <- fromIntegral <$> User.getEffectiveGroupID
        leftNode <- Posix.fileID <$> Posix.getSymbolicLinkStatus left
        -- Part of the tree is root's already.
        Posix.setOwnerAndGroup (nix </> "store/a-x/data") (-1) (fromIntegral given)
        let built = places {placeUserOf = \status -> if Posix.fileID status == leftNode then buildUserId linuxConvention 1 else user}
        before <- nodeAt left
        perform built (TakeNix nix (Owner user own))
        after <- nodeAt left
        groups <- traverse (fmap snd . nodeAt . (nix </>)) treeNodes
        pure $
          assertEqual "the build user's" before after
            `andThen` assertEqual "the rest" (replicate (length treeNodes) given) groups,
      runTestM "a finished install is not walked, whatever a build that runs has in its store" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            chroot = buildsIn nix </> "x/root"
        Dir.createDirectoryIfMissing True (chroot </> "tmp")
        Posix.setFileMode (chroot </> "tmp") 0o1777
        writeNode (nix </> "store/b-y") 0o666
        (places, user, _) <- installPlaces base
        BS.writeFile (nix </> ".nova-nix-daemon") "state=installed\n"
        Posix.setFileMode (nix </> ".nova-nix-daemon") 0o644
        before <- traverse nodeAt [chroot </> "tmp", nix </> "store/b-y"]
        found <- lookToInstall places user (nix </> "bin/nova-nix") (Right (Nothing, []))
        after <- traverse nodeAt [chroot </> "tmp", nix </> "store/b-y"]
        pure $
          assertEqual "survey" cleanSurvey (foundSurvey (installSeen found))
            `andThen` assertEqual "unchanged" before after,
      runTestM "a node that changes hands before its attributes are gone is a failure that names it" $ onFolder $ \base -> do
        let nix = base </> "nix"
            -- A time of change that stands for another owner.
            stolen = 1
        outcomes <- for ["store/a-x", "store/a-x/data"] $ \name -> do
          removeTree nix
          oneUserTree base
          (places, user, _) <- installPlaces base
          own <- fromIntegral <$> User.getEffectiveGroupID
          changed <- whileStripped (nix </> name) (Posix.setFileTimes (nix </> name) stolen stolen) places
          let taking = changed {placeUserOf = \status -> if Posix.modificationTime status == stolen then user + 1 else user}
          ended <- try (perform taking (TakeNix nix (Owner user own)))
          pure (either (\(failure :: IOException) -> (nix </> name) `isInfixOf` show failure) (const False) ended)
        pure (assertEqual "failed" [True, True] outcomes),
      runTestM "the mode a take sets is told from what the node is once its attributes are gone" $ onFolder $ \base -> do
        let nix = base </> "nix"
        modes <- for ["store/a-x", "store/a-x/data"] $ \name -> do
          removeTree nix
          oneUserTree base
          (places, user, _) <- installPlaces base
          own <- fromIntegral <$> User.getEffectiveGroupID
          changed <- whileStripped (nix </> name) (Posix.setFileMode (nix </> name) 0o4775) places
          perform changed (TakeNix nix (Owner user own))
          fst <$> nodeAt (nix </> name)
        pure (assertEqual "modes" [0o755, 0o755] modes),
      runTestM "a socket in the store is taken on Linux, and is a fault that names it on macOS, which cannot hold one open" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            path = nix </> "store/s"
        (places, user, _) <- installPlaces base
        own <- fromIntegral <$> User.getEffectiveGroupID
        bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \socket -> do
          Socket.bind socket (Socket.SockAddrUnix path)
          Posix.setFileMode path 0o755
          found <- lookToInstall places user (nix </> "bin/nova-nix") (Right (Nothing, []))
          ended <- try (perform places (TakeNix nix (Owner user own)))
          let held = os == "linux"
          pure $
            assertEqual "refused" [Unfit SocketNode path | not held] (surveyRefusals (foundSurvey (installSeen found)))
              `andThen` assertEqual "taken" (if held then Right () else Left True) (either (\(failure :: IOException) -> Left (path `isInfixOf` show failure)) Right ended),
      runTestM "a take closes a set-user-id file and a folder the owner's group can write" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            setid = nix </> "store/c-z/setid"
            open = nix </> "store/c-z"
        writeNode setid 0o755
        Posix.setFileMode open 0o775
        (places, user, given) <- installPlaces base
        own <- fromIntegral <$> User.getEffectiveGroupID
        for_ [open, setid] $ \path -> Posix.setOwnerAndGroup path (-1) (fromIntegral own)
        Posix.setFileMode setid 0o4775
        perform places (TakeNix nix (Owner user own))
        nodes <- traverse nodeAt [open, setid]
        pure (assertEqual "taken" [(0o755, given), (0o755, given)] nodes),
      runTestM "a store that holds what cannot be trusted is refused, and nothing is changed" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            store = nix </> "store"
        Dir.createDirectory (nix </> "var")
        Posix.createSymbolicLink (base </> "outside") (nix </> "var/led")
        writeNode (store </> "b-y") 0o666
        Posix.createLink (base </> "outside/file") (store </> "c-z")
        Posix.setFileMode (base </> "outside/file") 0o444
        (places, user, _) <- installPlaces base
        let -- The test user is the owner, and root is another account.
            another = places {placeRootUser = user + 1}
        found <- lookToInstall another user (nix </> "var/nova-nix") (Right (Nothing, []))
        before <- nodeAt store
        let faults = [(fault, path) | Unfit fault path <- surveyRefusals (foundSurvey (installSeen found))]
        after <- nodeAt store
        pure $
          assertEqual "faults" [(LinkedOutside, store </> "c-z"), (WorldWritable, store </> "b-y"), (NotPlain, nix </> "var/led")] (inOrder faults)
            `andThen` assertEqual "unchanged" before after,
      runTestM "a machine with no /nix gets the folders, the unit and the record" $ onFolder $ \base -> do
        (places, user, given) <- installPlaces base
        let nix = base </> "nix"
            empty = places {placeAccounts = noAccounts places}
            running = nix </> "var/nova-nix/bin/nova-nix"
            look = lookToInstall empty user running (Right (Nothing, []))
        first <- look
        -- There is no program here to judge: other tests are of that.
        steps <- case stepsOf first {installProgramOpen = [], installNoHelper = Nothing} of
          Left why -> fail (show why)
          Right steps -> pure steps
        -- Only root can give a folder to the build users' group.
        for_ [step | step <- steps, step /= ShareStore (nix </> "store")] (perform empty)
        written <- BS.readFile (placeUnit places)
        again <- look
        groups <- for ([nix] <> map (nix </>) ["var", "var/nix", "var/nix/daemon-socket", "var/nix/userpool"]) (fmap snd . nodeAt)
        pure $
          assertEqual "unit" (unitText nix running) (TE.decodeUtf8Lenient written)
            `andThen` assertEqual "record" RecordedInstalled (foundRecord (installSeen again))
            `andThen` assertEqual "folders" (replicate 5 given) groups
    , runTestM "the group and the build users are made as the installer's script makes them" $ onFolder $ \base -> do
        (places, programs) <- placesIn base
        perform places MakeGroup
        perform places (MakeUsers (7 :| []))
        assertEqual
            "ran"
            [ ("groupadd", ["--system", "--gid", "30000", "nixbld"]),
              ("useradd", ["--system", "--no-user-group", "--uid", "30007", "--gid", "nixbld", "--groups", "nixbld", "--home-dir", "/var/empty", "--shell", "/sbin/nologin", "--comment", "nova-nix build user 7", "--password", "!", "nixbld7"])
            ]
            <$> programs,
      runTestM "the look finds what the machine is, who has the ids, and the owner's own group" $ onFolder $ \base -> do
        (places, programs) <- placesIn base
        (plain, user, _) <- installPlaces base
        let look at = lookToInstall at user (base </> "nix/bin/nova-nix") (Right (Nothing, []))
        before <- look plain
        writeNode (base </> "etc/NIXOS") 0o644
        for_ [("proc/sys/kernel/osrelease", "6.1-Microsoft-WSL2\n"), ("sys/fs/selinux/enforce", "1")] $ \(path, text) -> do
          Dir.createDirectoryIfMissing True (takeDirectory (base </> path))
          BS.writeFile (base </> path) text
        Dir.removeFile (base </> "programs/useradd")
        let accounts = placeAccounts places
            held =
              places
                { placeAccounts =
                    accounts
                      { nameOfId = \number -> pure (if number == 30003 then Just "ada" else Nothing),
                        groupNameOfId = \_ -> pure (Just "docker"),
                        privateGroupOf = \_ -> pure (Just 7)
                      }
                }
        after <- look held
        ran <- programs
        pure $
          assertEqual "before" cleanPlatform (installPlatform before)
            `andThen` assertEqual "platform" (Platform True True True ["useradd"] []) (installPlatform after)
            `andThen` assertEqual "user's id" [(3, "ada")] (installUserIdHolders after)
            `andThen` assertEqual "group's id" (Just "docker") (installGroupIdHolder after)
            `andThen` assertEqual "owner's group" (Just 7) (installPrivateGroup after)
            `andThen` assertEqual "no unit is asked about" [] [arguments | ("systemctl", arguments@("is-enabled" : _)) <- ran],
      runTestM "what everyone can write outside the store is refused" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
        writeNode (nix </> "var/x") 0o666
        (places, user, _) <- installPlaces base
        found <- lookToInstall places user (nix </> "bin/nova-nix") (Right (Nothing, []))
        pure (assertEqual "refused" [Unfit WorldWritable (nix </> "var/x")] (surveyRefusals (foundSurvey (installSeen found)))),
      runTestM "systemd has the unit where it starts it at boot and needs no reload" $ onFolder $ \base -> do
        (places, user, _) <- installPlaces base
        writeNode (placeUnit places) 0o644
        let answering reload = places {placeRun = \_ arguments -> pure (Right (if "show" `elem` arguments then reload else ""))}
            look reload = installServiceEnabled <$> lookToInstall (answering reload) user (base </> "nix/bin/nova-nix") (Right (Nothing, []))
        answers <- traverse look ["no\n", "yes\n"]
        pure (assertEqual "has it" [True, False] answers),
      runTestM "a path is judged through its links, and as far as it is there" $ onFolder $ \base -> do
        let others = base </> "others"
            kept = base </> "kept"
        writeNode (kept </> "file") 0o644
        Dir.createDirectory others
        for_ [kept, others] $ \folder -> Posix.setFileMode folder 0o755
        Posix.createSymbolicLink "others/../kept" (base </> "to-kept")
        Posix.createSymbolicLink "loop" (base </> "loop")
        Posix.createSymbolicLink (kept </> "file") (others </> "link")
        Posix.createSymbolicLink (others </> "link") (base </> "through")
        (places, user, _) <- installPlaces base
        marked <- traverse (fmap Posix.fileID . Posix.getSymbolicLinkStatus) [others, others </> "link"]
        let another = places {placeUserOf = \status -> if Posix.fileID status `elem` marked then user + 1 else user}
            named path = do
              found <- lookToInstall another user (base </> "nix/bin/nova-nix") (Right (Nothing, [path]))
              -- The folders above the tree are the machine's.
              pure [at | (_, through) <- installConfigOpen found, at <- NE.toList through, base `isPrefixOf` at]
        missing <- named (others </> "none/nix.conf")
        followed <- named (base </> "to-kept/file")
        passed <- named (base </> "through")
        endless <- named (base </> "loop")
        pure $
          assertEqual "a missing file in another's folder" [others] missing
            `andThen` assertEqual "root's link, by way of another's folder, to root's" [others] followed
            `andThen` assertEqual "a link to itself" [base </> "loop"] endless
            `andThen` assertEqual "another's link on the way" [others, others </> "link"] passed,
      runTestM "the folder of what a release carries is judged, empty or missing" $ onFolder $ \base -> do
        let release = base </> "release"
            carried = release </> "libexec/nova-nix"
        writeNode (release </> "bin/nova-nix") 0o755
        Dir.createDirectoryIfMissing True carried
        for_ [release, release </> "bin", takeDirectory carried] $ \folder -> Posix.setFileMode folder 0o755
        (places, user, _) <- installPlaces base
        let opened at = do
              Posix.setFileMode at 0o777
              found <- lookToInstall places user (release </> "bin/nova-nix") (Right (Nothing, []))
              pure (filter (base `isPrefixOf`) (installProgramOpen found))
        empty <- opened carried
        Dir.removeDirectory carried
        missing <- opened (takeDirectory carried)
        pure $
          assertEqual "empty" [carried] empty
            `andThen` assertEqual "missing" [takeDirectory carried] missing,
      runTestM "a program in a folder that others can write is not the daemon's to run" $ onFolder $ \base -> do
        (places, user, _) <- installPlaces base
        writeNode (base </> "open/nova-nix") 0o755
        Posix.setFileMode (base </> "open") 0o777
        writeNode (base </> "libexec/nova-nix/sh") 0o755
        Posix.setFileMode (base </> "libexec/nova-nix/sh") 0o777
        found <- lookToInstall places user (base </> "open/nova-nix") (Right (Nothing, [base </> "open/nova-nix"]))
        let open = installProgramOpen found
        pure $
          assertEqual "programs" [True, True] (map (`elem` open) [base </> "open", base </> "libexec/nova-nix/sh"])
            `andThen` assertEqual "helper" (Just (base </> "open/nova-nix-sandbox")) (installNoHelper found)
            `andThen` assertEqual "configuration" [base </> "open/nova-nix"] (map fst (installConfigOpen found)),
      runTestM "a link or a file where a folder of the daemon's goes is refused before anything is made" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
        Dir.createDirectory (nix </> "var")
        Dir.createDirectory (base </> "outside/daemon-socket")
        Posix.createSymbolicLink (base </> "outside") (nix </> "var/nix")
        (places, user, _) <- installPlaces base
        found <- lookToInstall places user (nix </> "bin/nova-nix") (Right (Nothing, []))
        pure $
          assertEqual "refused" [nix </> "var/nix"] (foundLinks (installSeen found))
            `andThen` assertEqual "not looked through" Nothing (lookup (nix </> "var/nix/daemon-socket") (installFolders found))
    ]
      -- Only Linux has the attributes the take removes.
      <> [attributesGo | os == "linux"]
  where
    attributesGo =
      runTestM "a take removes attributes from the files, the folders and both tops, and one that is back is found" $ onFolder $ \base -> do
        oneUserTree base
        let nix = base </> "nix"
            left = buildsIn nix </> "x/tmp"
            paths = [nix, nix </> "store", nix </> "store/a-x", nix </> "store/a-x/data"]
            mark = traverse_ (python set) paths
            set = "os.setxattr(sys.argv[1], 'user.checked', b'x')"
            marked = traverse (python "print(len(os.listxattr(sys.argv[1])))") paths
        writeNode left 0o644
        -- Only a node its owner can write gives up an attribute to a test that
        -- is not root.  A take leaves these modes as they are.
        Posix.setFileMode (nix </> "store/a-x") 0o755
        Posix.setFileMode (nix </> "store/a-x/data") 0o644
        _ <- python set left
        (places, user, _) <- installPlaces base
        own <- fromIntegral <$> User.getEffectiveGroupID
        leftNode <- Posix.fileID <$> Posix.getSymbolicLinkStatus left
        let built = places {placeUserOf = \status -> if Posix.fileID status == leftNode then buildUserId linuxConvention 1 else user}
            toGive = surveyToGive . foundSurvey . installSeen <$> lookToInstall built user (nix </> "bin/nova-nix") (Right (Nothing, []))
        mark
        perform built (TakeNix nix (Owner user own))
        taken <- marked
        settled <- toGive
        _ <- python set (nix </> "store/a-x/data")
        back <- toGive
        perform built (TakeNix nix (Owner user own))
        again <- marked
        kept <- python "print(len(os.listxattr(sys.argv[1])))" left
        pure $
          assertEqual "taken" (replicate 4 "0\n") taken
            `andThen` assertEqual "nothing to take, the build user's included" False settled
            `andThen` assertEqual "one is back" True back
            `andThen` assertEqual "taken again" (replicate 4 "0\n") again
            `andThen` assertEqual "the build user's" "1\n" kept
    python script path = readProcess "/usr/bin/python3" ["-c", "import os, sys; " <> script, path] ""
    inOrder = sortOn fst
    noAccounts places =
      (placeAccounts places)
        { accountNamed = \_ -> pure Nothing,
          groupNamed = \_ -> pure Nothing
        }

#else

testDaemonInstallPosixIO :: IO [Bool]
testDaemonInstallPosixIO = pure []

#endif
