{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

-- | The store's volume on macOS: what is read of it, whose it is and the
-- plans ("Nix.Cli.Self.Posix.VolumePlan"), and on POSIX the look and the
-- steps themselves ("Nix.Cli.Self.Posix.Volume") on folders of the test's own,
-- with a model of a Mac in the place of its programs.
module Test.SelfVolume
  ( testSelfVolume,
    testSelfVolumeIO,
  )
where

import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Nix.Cli.Args as Cli
import Nix.Cli.Self.Posix.VolumePlan
  ( Boot (..),
    DiskInfo (..),
    Facts (..),
    Held (..),
    NixFolder (..),
    Refusal (..),
    Step (..),
    Volume (..),
    Whose (..),
    bootPlist,
    bootScript,
    fstabLine,
    fstabLines,
    holders,
    isVolumeUuid,
    lineUuid,
    readDiskInfo,
    readVolumes,
    removeSteps,
    selfPlan,
    setUpSteps,
    whoseRoot,
  )
import Nix.Profile.Generation (Changes (..))
#if !defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Control.Monad (void, when)
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (elemIndex, find, isPrefixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Traversable (for)
import Data.Version (makeVersion)
import Nix.Cli.Self.Plan (Confirmation (..), Scope (..), SelfPlan (..), StoreFate (..), StorePart (..), storePartArguments)
import qualified Nix.Cli.Self.Posix as Uninstall
import qualified Nix.Cli.Self.Posix.Install as Install
import qualified Nix.Cli.Self.Posix.InstallPlan as Installing
import qualified Nix.Cli.Self.Posix.Plan as Uninstalling
import Nix.Cli.Self.Posix.Volume (Looker (..), System (..), lookVolume, macSystem, systemAt, volumeMachine)
import Nix.Cli.Self.Run (Ended (..), Machine (..), runSteps)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (mkIOError, permissionErrorType)
import qualified System.Posix.Temp as Temp
import System.Posix.Types (UserID)
import qualified System.Posix.User as User
import Test.Harness (allFailures, andThen, assertEqual, runTest, runTestM)
import Text.Read (readMaybe)
#else
import Nix.Cli.Self.Plan (Confirmation (..), SelfPlan (..), StorePart (..), storePartArguments)
import Test.Harness (allFailures, assertEqual, runTest)
#endif

-- ---------------------------------------------------------------------------
-- What the programs print, as a Mac of CI's printed it
-- ---------------------------------------------------------------------------

storeUuid, secondUuid :: Text
storeUuid = "68A027F7-ABEC-4621-AB52-391E6311B96C"
secondUuid = "0D3E416B-CD98-4EE9-B1DA-6D9315C14EF1"

-- | Of @diskutil info -plist@ of a volume just made, as JSON.
newVolumeInfo :: BS.ByteString
newVolumeInfo = "{\"APFSContainerReference\":\"disk2\",\"DeviceIdentifier\":\"disk2s7\",\"GlobalPermissionsEnabled\":false,\"Locked\":false,\"MountPoint\":\"\",\"SMARTDeviceSpecificKeysMayVaryNotGuaranteed\":{},\"Size\":343073095680,\"VolumeName\":\"Nova Probe\",\"VolumeUUID\":\"68A027F7-ABEC-4621-AB52-391E6311B96C\"}"

listedByLsof :: BS.ByteString
listedByLsof = "p1171\nctail\nf3\nn/nix/held\n"

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

line, scriptLine :: BS.ByteString
line = fstabLine "/nix" storeUuid
scriptLine = "UUID=68A027F7-ABEC-4621-AB52-391E6311B96C /nix apfs rw,noauto,nobrowse,suid,owners"

held :: Whose -> Held
held whose = Held True whose False

theirs :: Volume
theirs = Volume storeUuid (Just "/nix") (Just (held Theirs))

nothing, ready :: Facts
nothing = Facts NoNix False False [] Nothing [] [] (Boot False Nothing) False
ready = Facts NixIsFolder False True [theirs] Nothing [line] [] (Boot True (Just storeUuid)) False

setUps :: [(Text, Facts, Either [Refusal] [Step])]
setUps =
  [ ("nothing is there", nothing, Right whole),
    ("all in place", ready, Right []),
    ("the script's install", ready {factSyntheticFile = False, factSyntheticLine = True, factFstab = [scriptLine], factBoot = Boot True Nothing}, Right [RecordVolume, StartAtBoot]),
    ("an update removed every record", ready {factSyntheticFile = False, factFstab = [], factBoot = Boot False Nothing}, Right [MakeNixFolder, RecordVolume, StartAtBoot]),
    ("an unmounted volume a user sees", ready {factVolumes = [Volume storeUuid Nothing Nothing]}, Right [MountVolume]),
    ("root's and empty", ready {factVolumes = [theirs {volumeHeld = Just (held Unclaimed)}]}, Right [MountVolume]),
    ("upstream's store on the volume", ready {factVolumes = [theirs {volumeHeld = Just (Held True Theirs True)}]}, Right []),
    ("a line of ours whose volume is gone", nothing {factFstab = [line], factGone = [storeUuid]}, Right whole),
    ("a line of that form whose volume is there", nothing {factFstab = [line]}, Left [FstabMounts (TE.decodeUtf8Lenient line)]),
    ("a line of another form whose volume is gone", nothing {factFstab = [scriptLine], factGone = [storeUuid]}, Left [FstabMounts (TE.decodeUtf8Lenient scriptLine)]),
    ("a volume of the user's own at /nix", nothing {factNix = NixIsFolder, factOther = Just (held Theirs)}, Right []),
    ( "every reason at once",
      nothing
        { factNix = NixIsLink,
          factFstab = ["LABEL=Nix\\040Store /nix apfs rw"],
          factOther = Just (Held False Anothers False),
          factVolumes = [theirs {volumeHeld = Just (held Anothers)}, Volume secondUuid Nothing (Just (held RootsOwn))],
          factEveryUser = True
        },
      Left [NixLinked, FstabMounts "LABEL=Nix\\040Store /nix apfs rw", AnotherAtNix, OwnershipOff "/nix", EveryUserStore, TwoVolumes [storeUuid, secondUuid], VolumeAnothers storeUuid, VolumeRootsOwn secondUuid]
    ),
    ("ownership off", ready {factVolumes = [theirs {volumeHeld = Just (Held False Theirs False)}]}, Left [OwnershipOff storeUuid])
  ]
  where
    whole = [MakeNixFolder, CreateVolume, RecordVolume, MountVolume, StartAtBoot]

removals :: [(Text, Facts, Either [Refusal] [Step])]
removals =
  [ ("nothing is there", nothing, Right []),
    ("all of it, the volume last", ready, Right [StopBootJob, ForgetNixFolder, ForgetVolume [line], DeleteVolume storeUuid]),
    ("a volume nothing records", nothing {factVolumes = [theirs]}, Right [DeleteVolume storeUuid]),
    ("the script's line in synthetic.conf alone", nothing {factSyntheticLine = True}, Right []),
    ("a line that stayed after its volume went", nothing {factSyntheticLine = True, factFstab = [line], factGone = [storeUuid]}, Right [ForgetNixFolder, ForgetVolume [line]]),
    ("another volume keeps the folder", ready {factOther = Just (held Theirs)}, Right [StopBootJob, ForgetVolume [line], DeleteVolume storeUuid]),
    ("another's line in fstab stays", nothing {factSyntheticFile = True, factFstab = [line]}, Right []),
    ("another account's volume", ready {factVolumes = [theirs {volumeHeld = Just (held Anothers)}]}, Left [VolumeAnothers storeUuid]),
    ("root's volume that holds something", ready {factVolumes = [theirs {volumeHeld = Just (held RootsOwn)}]}, Left [VolumeRootsOwn storeUuid]),
    ("upstream's store on the volume", ready {factVolumes = [theirs {volumeHeld = Just (Held True Theirs True)}]}, Left [UpstreamStore storeUuid])
  ]

testSelfVolume :: IO [Bool]
testSelfVolume = do
  putStrLn "the store's volume on macOS:"
  let listed = either (Left . NE.toList) Right
      tables plan = allFailures . map (\(label, facts, expected) -> assertEqual label expected (listed (plan facts)))
  sequence
    [ runTest "the plans that set it up" $ tables (setUpSteps "/nix") setUps,
      runTest "the plans that remove it" $ tables (removeSteps "/nix") removals,
      runTest "what diskutil and lsof print" $
        allFailures
          [ assertEqual "info" (Just (DiskInfo storeUuid "Nova Probe" (Just "disk2") Nothing False)) (readDiskInfo newVolumeInfo),
            assertEqual "holders" ["tail (process 1171)"] (holders listedByLsof),
            assertEqual "volumes" (Just [("A", storeUuid)]) (readVolumes "{\"Containers\":[{\"Volumes\":[{\"Name\":\"A\",\"APFSVolumeUUID\":\"68A027F7-ABEC-4621-AB52-391E6311B96C\"}]}]}"),
            assertEqual "another shape" (Nothing, Nothing) (readVolumes "{}", readVolumes "{\"Containers\":[{}]}"),
            assertEqual "UUIDs" [True, False, False] (map isVolumeUuid [storeUuid, "disk2s7", "68A027F7"])
          ],
      runTest "whose a volume's root is" $
        assertEqual
          "whose"
          [Theirs, Anothers, Unclaimed, Unclaimed, RootsOwn, RootsOwn]
          [ whoseRoot 501 501 [("store", 501)],
            whoseRoot 501 502 [],
            whoseRoot 501 0 [],
            whoseRoot 501 0 [(".Trashes", 0), (".fseventsd", 0), (".Spotlight-V100", 0), (".TemporaryItems", 0)],
            whoseRoot 501 0 [(".Trashes", 501)],
            whoseRoot 501 0 [(".Trashes", 0), ("store", 0)]
          ],
      runTest "the files, to the letter" $
        allFailures
          [ assertEqual "fstab" "UUID=68A027F7-ABEC-4621-AB52-391E6311B96C /nix apfs rw,noatime,noauto,nobrowse,nosuid,owners" line,
            assertEqual "script" "#!/bin/sh\n# Mounts the nova-nix store when macOS starts.\nexec /usr/sbin/diskutil mount -mountPoint /nix 68A027F7-ABEC-4621-AB52-391E6311B96C\n" (bootScript "/nix" storeUuid),
            assertEqual "the job runs the script" True ("<string>/s/nova-nix-mount</string>" `BS.isInfixOf` bootPlist "/s/nova-nix-mount"),
            assertEqual "the volume of a line" [Just storeUuid, Nothing] (map lineUuid [line, "LABEL=Nix /nix apfs rw"]),
            assertEqual "comments and other folders" [] (fstabLines "/nix" "# UUID=x /nix apfs rw\nUUID=x /nixos apfs rw\n")
          ],
      runTest "the closing lines of root's part say what was done" $
        let closing part = fmap selfFinished . selfPlan part . Right
            volumeGone = "The volume of the store is removed."
            folderGoes = "macOS removes the empty /nix at the next restart."
         in assertEqual
              "closing"
              (map Right [[], [], [volumeGone], [folderGoes], [volumeGone, folderGoes]])
              ( closing SetUpStore [CreateVolume]
                  : map (closing TakeDownStore) [[StopBootJob], [DeleteVolume storeUuid], [ForgetNixFolder], [ForgetNixFolder, DeleteVolume storeUuid]]
              ),
      runTest "the command line of root's part" $
        allFailures
          ( [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs args)
            | part <- [SetUpStore, TakeDownStore],
              let args = storePartArguments part 501
                  expected = Right (Cli.CmdSelfStorePart part 501 AssumeYes MakeChanges)
            ]
              <> [ assertEqual (T.pack (unwords args)) True (either (const True) (const False) (Cli.parseArgs args))
                 | args <-
                     [ ["self", "install", "--store-only", "--owner", "0"],
                       ["self", "install", "--store-only", "--owner", "-1"],
                       ["self", "install", "--store-only", "--owner"],
                       ["self", "install", "--owner", "501"],
                       ["self", "uninstall", "--owner", "501"],
                       ["self", "uninstall", "--daemon", "--remove-store", "--owner", "501"]
                     ]
                 ]
          )
    ]

#if !defined(mingw32_HOST_OS)

-- ---------------------------------------------------------------------------
-- A model of a Mac
-- ---------------------------------------------------------------------------

data Fake = Fake
  { fakeUuid :: !Text,
    fakeLabel :: !BS.ByteString,
    fakeContainer :: !BS.ByteString,
    fakeMount :: !(Maybe FilePath),
    fakeOwner :: !UserID,
    fakeOwnership :: !Bool,
    fakeHeld :: ![(FilePath, UserID)]
  }
  deriving (Eq, Show)

data World = World
  { -- | Of two mounted at one folder, the later is over the earlier.
    worldVolumes :: ![Fake],
    worldLoaded :: !Bool,
    -- | Whether a plain unmount is refused, and how often a deletion fails.
    worldBusy :: !Bool,
    worldKept :: !Int,
    worldOwnerFails :: !Bool,
    -- | A folder the one looking may not read.
    worldUnreadable :: !(Maybe FilePath),
    -- | The programs run that change something.
    worldRan :: ![(FilePath, [String])],
    worldPauses :: ![Int],
    worldSaid :: ![Text]
  }

emptyWorld :: World
emptyWorld = World [] False False 0 False Nothing [] [] []

user, root :: UserID
user = 501
root = 0

store :: UserID -> [(FilePath, UserID)] -> Maybe FilePath -> Fake
store owner holds at = Fake storeUuid "nova-nix Store" "disk3" at owner True holds

-- | What is mounted at a folder, on top.
topAt :: FilePath -> [Fake] -> Maybe Fake
topAt folder = find ((== Just folder) . fakeMount) . reverse

-- | What a Mac does when a program is run.
answer :: IORef World -> System -> FilePath -> [String] -> BS.ByteString -> IO (ExitCode, BS.ByteString)
answer world system program arguments input = case (takeFileName program, arguments) of
  ("plutil", _) -> ok input
  ("diskutil", ["info", "-plist", "/"]) -> ok (info (Fake "B0000000-0000-0000-0000-000000000000" "Macintosh HD" "disk3" (Just "/") root True []))
  ("diskutil", ["info", "-plist", named]) -> do
    volumes <- worldVolumes <$> readIORef world
    let found = case find ((== T.pack named) . fakeUuid) volumes of
          Nothing -> topAt named volumes
          byUuid -> byUuid
    pure (maybe (ExitFailure 1, "") (\volume -> (ExitSuccess, info volume)) found)
  ("diskutil", ["apfs", "list", "-plist", _]) -> do
    volumes <- worldVolumes <$> readIORef world
    ok ("{\"Containers\":[{\"Volumes\":[" <> BS.intercalate "," ["{\"Name\":\"" <> fakeLabel volume <> "\",\"APFSVolumeUUID\":\"" <> TE.encodeUtf8 (fakeUuid volume) <> "\"}" | volume <- volumes] <> "]}]}")
  ("launchctl", ["print", _]) -> do
    loaded <- worldLoaded <$> readIORef world
    pure (if loaded then ExitSuccess else ExitFailure 113, "")
  _ -> do
    modifyIORef' world (\now -> now {worldRan = worldRan now <> [(program, arguments)]})
    change
  where
    ok printed = pure (ExitSuccess, printed)
    refused = pure (ExitFailure 1, "refused")
    info volume =
      "{\"APFSContainerReference\":\""
        <> fakeContainer volume
        <> "\",\"GlobalPermissionsEnabled\":"
        <> (if fakeOwnership volume then "true" else "false")
        <> ",\"MountPoint\":\""
        <> maybe "" BC.pack (fakeMount volume)
        <> "\",\"VolumeName\":\""
        <> fakeLabel volume
        <> "\",\"VolumeUUID\":\""
        <> TE.encodeUtf8 (fakeUuid volume)
        <> "\"}"
    each uuid with now = now {worldVolumes = [if fakeUuid volume == uuid then with volume else volume | volume <- worldVolumes now]}
    holding uuid = filter ((== uuid) . fakeUuid) . worldVolumes <$> readIORef world
    mount named at = do
      let uuid = T.pack named
      volumes <- holding uuid
      for_ volumes $ \volume -> traverse_ (Dir.createDirectoryIfMissing True . (at </>) . fst) (fakeHeld volume)
      modifyIORef' world (each uuid (\volume -> volume {fakeMount = Just at}))
      ok ""
    unmount named = do
      let uuid = T.pack named
      volumes <- holding uuid
      for_ volumes $ \volume ->
        for_ (fakeMount volume) $ \at -> traverse_ (removeTree . (at </>) . takeWhile (/= '/') . fst) (fakeHeld volume)
      modifyIORef' world (each uuid (\volume -> volume {fakeMount = Nothing}))
      ok ""
    change = case (takeFileName program, arguments) of
      ("apfs.util", _) -> do
        declared <- Dir.doesFileExist (systemSyntheticFile system)
        when declared $ Dir.createDirectoryIfMissing False (systemNix system)
        pure (ExitFailure 253, "")
      ("diskutil", "apfs" : "addVolume" : _) -> do
        modifyIORef' world (\now -> now {worldVolumes = worldVolumes now <> [store root [(".Trashes", root)] Nothing]})
        ok ""
      ("diskutil", ["mount", "-mountPoint", at, uuid]) -> mount uuid at
      ("diskutil", ["mount", "readOnly", "nobrowse", "-mountOptions", "owners", "-mountPoint", at, uuid]) -> do
        modifyIORef' world (each (T.pack uuid) (\volume -> volume {fakeOwnership = True}))
        mount uuid at
      ("diskutil", ["unmount", "force", uuid]) -> unmount uuid
      ("diskutil", ["unmount", uuid]) -> do
        busy <- worldBusy <$> readIORef world
        if busy then refused else unmount uuid
      ("diskutil", ["apfs", "deleteVolume", uuid]) -> do
        now <- readIORef world
        if worldKept now > 0
          then atomicModifyIORef' world (\kept -> (kept {worldKept = worldKept kept - 1}, ())) >> refused
          else do
            modifyIORef' world (\kept -> kept {worldVolumes = filter ((/= T.pack uuid) . fakeUuid) (worldVolumes kept)})
            ok ""
      ("lsof", _) -> ok listedByLsof
      ("chown", [owner, at]) | Just new <- readMaybe owner -> do
        modifyIORef' world (\now -> now {worldVolumes = [if fakeMount volume == Just at then volume {fakeOwner = fromIntegral (new :: Int)} else volume | volume <- worldVolumes now]})
        ok ""
      ("launchctl", "bootstrap" : _) -> modifyIORef' world (\now -> now {worldLoaded = True}) >> ok ""
      ("launchctl", "bootout" : _) -> modifyIORef' world (\now -> now {worldLoaded = False}) >> ok ""
      ("env", ["EDITOR=/bin/ed", "/usr/sbin/vifs"]) -> do
        there <- BS.readFile (systemFstab system)
        BS.writeFile (systemFstab system) (BC.unlines (edited (BC.lines input) (BC.lines there)))
        ok ""
      _ -> refused

-- | What ed makes of a file's lines, for the commands fstab is edited with.
edited :: [BS.ByteString] -> [BS.ByteString] -> [BS.ByteString]
edited commands lined = case commands of
  command : rest
    | Just dropping <- BS.stripPrefix "g|^" command >>= BS.stripSuffix "$|d" ->
        edited rest (filter (/= BC.filter (/= '\\') dropping) lined)
    | command == "$a" -> let (new, after) = break (== ".") rest in edited (drop 1 after) (lined <> new)
    | otherwise -> edited rest lined
  [] -> lined

-- | A model of a Mac below a folder of the test's own.
onMac :: World -> (FilePath -> IORef World -> System -> IO a) -> IO a
onMac start action = bracket (Temp.mkdtemp "/tmp/nova-volume-" >>= Dir.canonicalizePath) removeTree $ \base -> do
  traverse_ (Dir.createDirectoryIfMissing True . (base </>)) ["etc", "Library/LaunchDaemons", "Library/Application Support", "private/var/root"]
  world <- newIORef start
  let bare = systemAt base (\said -> modifyIORef' world (\now -> now {worldSaid = worldSaid now <> [said]}))
      system =
        bare
          { systemRun = answer world system,
            systemStat = \path -> do
              now <- readIORef world
              when (worldOwnerFails now && "nova-nix-look." `isPrefixOf` takeFileName path) $ ioError (userError "unreadable")
              when (worldUnreadable now == Just path) $ ioError (mkIOError permissionErrorType "stat" Nothing (Just path))
              let volumes = worldVolumes now
                  device volume = maybe 0 (fromIntegral . succ) (elemIndex volume volumes)
              pure $ case (topAt path volumes, topAt (takeDirectory path) volumes) of
                (Just volume, _) -> (fakeOwner volume, device volume)
                (_, Just volume) -> (fromMaybe root (lookup (takeFileName path) (fakeHeld volume)), device volume)
                _ -> (root, 0),
            systemPause = \wait -> modifyIORef' world (\now -> now {worldPauses = worldPauses now <> [wait]}),
            systemEveryUser = [base </> "daemon"]
          }
  action base world system

-- | Root's plan for a part, from a look just taken.
planned :: System -> StorePart -> IO (Either Text [Step])
planned system part =
  lookVolume system AsRoot user >>= \case
    Left why -> pure (Left why)
    Right facts -> pure $ either (Left . T.pack . show . NE.toList) Right $ case part of
      SetUpStore -> setUpSteps (systemNix system) facts
      TakeDownStore -> removeSteps (systemNix system) facts

-- | Do so many steps of a part, and answer how that ended.
doing :: System -> StorePart -> Int -> IO (Ended Step)
doing system part count =
  planned system part >>= \case
    Left why -> ioError (userError (T.unpack why))
    Right steps -> runSteps (machinePerform (volumeMachine system user)) (take count steps)

-- | Everything a run leaves behind.
state :: IORef World -> System -> IO ([Fake], Bool, [Maybe BS.ByteString])
state world system = do
  now <- readIORef world
  files <- for [systemFstab system, systemPlist system, systemSupport system </> "nova-nix-mount", systemSyntheticFile system, systemSyntheticConf system] $ \path -> do
    there <- Dir.doesFileExist path
    if there then Just <$> BS.readFile path else pure Nothing
  pure (worldVolumes now, worldLoaded now, files)

-- | What was run, but for the looks into a volume that is not mounted.
changes :: World -> [(String, [String])]
changes world = unlooked [(takeFileName program, arguments) | (program, arguments) <- worldRan world]
  where
    unlooked (("diskutil", "mount" : "readOnly" : _) : ("diskutil", ["unmount", _]) : rest) = unlooked rest
    unlooked (ran : rest) = ran : unlooked rest
    unlooked [] = []

-- | The user's run over a model of a Mac, with what it starts through sudo
-- recorded and answered so.
userPlaces :: FilePath -> System -> IORef [(FilePath, [String])] -> IO ExitCode -> IO Uninstall.CommonPlaces
userPlaces base system ran sudo = do
  me <- User.getEffectiveUserID
  pure
    Uninstall.CommonPlaces
      { Uninstall.placeHome = base,
        Uninstall.placeStartup = [],
        Uninstall.placeStoreDir = systemNix system </> "store",
        Uninstall.placeEveryUser = [],
        Uninstall.placeProgram = base </> "release/bin/nova-nix",
        Uninstall.placeUser = me,
        Uninstall.placeRootUser = me + 1,
        Uninstall.placeRun = \command arguments -> modifyIORef' ran (<> [(command, arguments)]) >> sudo,
        Uninstall.placeVolume = Just system
      }

testSelfVolumeIO :: IO [Bool]
testSelfVolumeIO = do
  putStrLn "the store's volume on a model of a Mac:"
  sequence
    [ runTestM "set up over nothing, in order, and nothing to do again" . onMac emptyWorld $ \_ world system -> do
        ending <- doing system SetUpStore maxBound
        now <- readIORef world
        (volumes, loaded, files) <- state world system
        again <- planned system SetUpStore
        let nix = systemNix system
            uuid = T.unpack storeUuid
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual
              "run"
              [ ("apfs.util", ["-t"]),
                ("diskutil", ["apfs", "addVolume", "disk3", "Case-sensitive APFS", "nova-nix Store", "-nomount"]),
                ("env", ["EDITOR=/bin/ed", "/usr/sbin/vifs"]),
                ("diskutil", ["mount", "-mountPoint", nix, uuid]),
                ("chown", ["501", nix]),
                ("launchctl", ["bootstrap", "system", systemPlist system])
              ]
              (changes now)
            `andThen` assertEqual "volume" ([store user [(".Trashes", root)] (Just nix)], True) (volumes, loaded)
            `andThen` assertEqual "files" [Just (fstabLine nix storeUuid <> "\n"), Just (bootPlist (systemSupport system </> "nova-nix-mount")), Just (bootScript nix storeUuid), Just "nix\n", Nothing] files
            `andThen` assertEqual "again" (Right []) again,
      runTestM "removed, past a volume in use and a kernel that holds it" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system SetUpStore maxBound
        modifyIORef' world (\now -> now {worldRan = [], worldBusy = True, worldKept = 2})
        ending <- doing system TakeDownStore maxBound
        now <- readIORef world
        left <- state world system
        folder <- Dir.doesDirectoryExist (systemNix system)
        again <- planned system TakeDownStore
        let nix = systemNix system
            uuid = T.unpack storeUuid
            deletion = ("diskutil", ["apfs", "deleteVolume", uuid])
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual
              "run"
              [ ("launchctl", ["bootout", "system/ai.novavero.nova-nix.store"]),
                ("env", ["EDITOR=/bin/ed", "/usr/sbin/vifs"]),
                ("diskutil", ["unmount", uuid]),
                ("lsof", ["-Fpcn", "+f", "--", nix]),
                ("diskutil", ["unmount", "force", uuid]),
                deletion,
                deletion,
                deletion
              ]
              (changes now)
            `andThen` assertEqual "holders" True (any ("tail (process 1171)" `T.isInfixOf`) (worldSaid now))
            `andThen` assertEqual "waits" [1000000, 2000000] (worldPauses now)
            `andThen` assertEqual "left" ([], False, replicate 5 Nothing) left
            `andThen` assertEqual "the folder stays" True folder
            `andThen` assertEqual "again" (Right []) again,
      runTestM "either part cut short after any step and run again ends where a whole one does" $ do
        let run part count = onMac emptyWorld $ \base world system -> do
              when (part == TakeDownStore) $ void (doing system SetUpStore maxBound)
              _ <- doing system part count
              _ <- doing system part maxBound
              left <- planned system part
              (volumes, loaded, files) <- state world system
              -- Each run has a folder of its own.
              let inBase = T.replace (T.pack base) "" . TE.decodeUtf8Lenient
              pure (left, map (\volume -> (fakeOwner volume, fmap (drop (length base)) (fakeMount volume))) volumes, loaded, map (fmap inBase) files)
        results <- for [(SetUpStore, 5), (TakeDownStore, 4)] $ \(part, steps) -> do
          end <- run part maxBound
          cut <- traverse (run part) [0 .. steps]
          pure (assertEqual (T.pack (show part)) (replicate (steps + 1) end) cut)
        pure (allFailures results),
      runTestM "the installer's script's volume keeps its store" $
        let holds = [("store", user)]
         in onMac emptyWorld {worldVolumes = [store user holds Nothing], worldLoaded = True} $ \_ world system -> do
              let nix = systemNix system
              Dir.createDirectoryIfMissing True (nix </> "store")
              modifyIORef' world (\now -> now {worldVolumes = [store user holds (Just nix)]})
              BS.writeFile (systemSyntheticConf system) "nix\n"
              BS.writeFile (systemFstab system) ("# mine\nUUID=" <> TE.encodeUtf8 storeUuid <> " " <> BC.pack nix <> " apfs rw,noauto,nobrowse,suid,owners\n")
              BS.writeFile (systemPlist system) "the script's"
              steps <- planned system SetUpStore
              ending <- doing system SetUpStore maxBound
              (volumes, _, files) <- state world system
              pure $
                assertEqual "steps" (Right [RecordVolume, StartAtBoot]) steps
                  `andThen` assertEqual "ended" Finished ending
                  `andThen` assertEqual "kept" [store user holds (Just nix)] volumes
                  `andThen` assertEqual "files" [Just ("# mine\n" <> fstabLine nix storeUuid <> "\n"), Just (bootPlist (systemSupport system </> "nova-nix-mount"))] (take 2 files),
      runTestM "a volume in use elsewhere is not moved, and its holder is named" . onMac emptyWorld $ \base world system -> do
        modifyIORef' world (\now -> now {worldVolumes = [store user [] (Just (base </> "elsewhere"))], worldBusy = True})
        Dir.createDirectoryIfMissing True (base </> "elsewhere")
        ending <- doing system SetUpStore maxBound
        now <- readIORef world
        pure $
          assertEqual "stopped" True (case ending of Stopped _ MountVolume why _ -> "in use by tail (process 1171)" `T.isInfixOf` why; _ -> False)
            `andThen` assertEqual "not moved" [Just (base </> "elsewhere")] (map fakeMount (worldVolumes now)),
      runTestM "a volume that is not the user's, two of them, or ownership off are refused and nothing is run" $ do
        let refusedIn volumes = onMac emptyWorld {worldVolumes = volumes} $ \_ world system -> do
              answers <- traverse (planned system) [SetUpStore, TakeDownStore]
              now <- readIORef world
              pure (all (either (const True) (const False)) answers, changes now)
        results <-
          traverse
            refusedIn
            [ [store 502 [] Nothing],
              [store root [("data", root)] Nothing],
              [store user [] Nothing, (store user [] Nothing) {fakeUuid = secondUuid}],
              [(store user [] (Just "/elsewhere")) {fakeOwnership = False}]
            ]
        pure (assertEqual "refused" (replicate 4 (True, [])) results),
      runTestM "a deletion looks again at whose the volume is, and deletes another's never" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system SetUpStore maxBound
        modifyIORef' world (\now -> now {worldRan = [], worldVolumes = [volume {fakeOwner = 502} | volume <- worldVolumes now]})
        ended <- machinePerform (volumeMachine system user) (DeleteVolume storeUuid)
        now <- readIORef world
        pure $
          assertEqual "refused" True (either (const True) (const False) ended)
            `andThen` assertEqual "nothing run" ([], 1) (changes now, length (worldVolumes now)),
      runTestM "a look that fails still unmounts, and removes its folder" . onMac emptyWorld {worldVolumes = [store root [] Nothing], worldOwnerFails = True} $ \_ world system -> do
        looked <- lookVolume system AsRoot user
        now <- readIORef world
        folders <- Dir.listDirectory (systemLookParent system)
        pure $
          assertEqual "failed" True (either (const True) (const False) looked)
            `andThen` assertEqual "mounted with owners, then unmounted" [["mount", "readOnly", "nobrowse", "-mountOptions", "owners"], ["unmount", T.unpack storeUuid]] (map (take 5 . snd) (worldRan now))
            `andThen` assertEqual "unmounted" [Nothing] (map fakeMount (worldVolumes now))
            `andThen` assertEqual "no folder" [] folders,
      runTestM "a user's look mounts nothing, and leaves an install for every user to the run" . onMac emptyWorld {worldVolumes = [store user [] Nothing]} $ \base world system -> do
        BS.writeFile (base </> "daemon") ""
        looked <- lookVolume system AsUser user
        asRoot <- lookVolume system AsRoot user
        now <- readIORef world
        pure $
          assertEqual "looked" (Right ([Nothing], False)) ((\facts -> (map volumeHeld (factVolumes facts), factEveryUser facts)) <$> looked)
            `andThen` assertEqual "root sees it" (Right True) (factEveryUser <$> asRoot)
            `andThen` assertEqual "one mount, root's" 1 (length [() | (_, "mount" : _) <- worldRan now]),
      runTestM "a user's look leaves a mount point it may not read to root" . onMac emptyWorld $ \_ world system -> do
        let nix = systemNix system
        Dir.createDirectoryIfMissing True nix
        Dir.createDirectoryIfMissing True (nix </> "data")
        modifyIORef' world (\now -> now {worldVolumes = [store root [("data", root)] (Just nix)], worldUnreadable = Just (nix </> "data")})
        looked <- lookVolume system AsUser user
        pure (assertEqual "looked" (Right [Nothing]) (map volumeHeld . factVolumes <$> looked)),
      runTestM "a volume that is not nova-nix's to take or delete is not touched" $ do
        -- The user's own, so that nothing but what is said of it keeps it from
        -- being taken.
        let other = (store user [] Nothing) {fakeUuid = secondUuid}
            -- Whether an install and an uninstall are refused, over a volume
            -- mounted as said below the folder of the test.
            over volumes = for [SetUpStore, TakeDownStore] $ \part -> onMac emptyWorld $ \_ world system -> do
              let placed = [volume {fakeMount = systemNix system <$ fakeMount volume} | volume <- volumes]
              Dir.createDirectoryIfMissing True (systemNix system)
              for_ placed $ \volume -> for_ (fakeMount volume) $ \at -> traverse_ (Dir.createDirectoryIfMissing True . (at </>) . fst) (fakeHeld volume)
              modifyIORef' world (\now -> now {worldVolumes = placed})
              found <- planned system part
              for_ found $ \steps -> runSteps (machinePerform (volumeMachine system user)) steps
              now <- readIORef world
              let others = [volume | volume <- worldVolumes now, fakeUuid volume /= storeUuid || part == TakeDownStore]
                  -- What names the other volume, by itself or by where it is.
                  named = T.unpack secondUuid : [systemNix system | any (isJust . fakeMount) volumes]
                  touched = [ran | ran@(_, arguments) <- changes now, any (`elem` arguments) named && take 1 arguments /= ["mount"]]
              pure (either (const True) (const False) found, others == filter (`elem` others) placed && length others >= length (filter ((== secondUuid) . fakeUuid) placed), touched)
            mounted = Just "/nix"
        label <- over [other {fakeLabel = "Nix Store"}]
        container <- over [other {fakeLabel = "nova-nix Store", fakeContainer = "disk5"}]
        atNix <- over [other {fakeLabel = "Nix Store", fakeOwner = 502, fakeMount = mounted}]
        ownerless <- over [other {fakeLabel = "Nix Store", fakeOwnership = False, fakeMount = mounted}]
        mountedOver <- over [store user [] mounted, other {fakeLabel = "Data", fakeMount = mounted}]
        upstream <- over [store user [("var/nix/db/db.sqlite", user)] mounted]
        pure $
          assertEqual "another label" [(False, True, []), (False, True, [])] label
            `andThen` assertEqual "another container" [(True, True, []), (True, True, [])] container
            `andThen` assertEqual "at /nix with no label of ours" [(True, True, []), (False, True, [])] atNix
            `andThen` assertEqual "at /nix with ownership off" [(True, True, []), (False, True, [])] ownerless
            `andThen` assertEqual "mounted over ours" [(True, True, []), (True, True, [])] mountedOver
            `andThen` assertEqual "upstream's database" [False, True] [refused | (refused, _, _) <- upstream],
      runTestM "a volume that has come to hold upstream's database is not deleted" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system SetUpStore maxBound
        modifyIORef' world (\now -> now {worldRan = [], worldVolumes = map (\volume -> volume {fakeHeld = ("var/nix/db/db.sqlite", user) : fakeHeld volume}) (worldVolumes now)})
        Dir.createDirectoryIfMissing True (systemNix system </> "var/nix/db/db.sqlite")
        ended <- machinePerform (volumeMachine system user) (DeleteVolume storeUuid)
        now <- readIORef world
        pure $
          assertEqual "refused" True (either ("upstream Nix keeps a store" `T.isInfixOf`) (const False) ended)
            `andThen` assertEqual "kept" ([], 1) (changes now, length (worldVolumes now)),
      runTestM "a line of fstab that another installer wrote is left, and refuses an install" $ do
        let nixStore = (store user [] Nothing) {fakeUuid = secondUuid, fakeLabel = "Nix Store"}
            upstream = "UUID=" <> TE.encodeUtf8 secondUuid <> " /nix apfs rw,noauto,nobrowse,suid,owners\n"
            comment = "# nix-installer created volume labelled `Nix Store`\n"
            with volumes before = onMac emptyWorld {worldVolumes = volumes} $ \_ world system -> do
              let fstab = before (systemNix system)
              BS.writeFile (systemFstab system) fstab
              install <- planned system SetUpStore
              _ <- doing system TakeDownStore maxBound
              kept <- BS.readFile (systemFstab system)
              now <- readIORef world
              pure (either (const True) (const False) install, kept == fstab, changes now)
            nixInstallerLine nix = BC.unwords ["UUID=" <> TE.encodeUtf8 secondUuid, BC.pack nix, "apfs", "rw,noatime,noauto,nobrowse,nosuid,owners\n"]
            inNix nix = BC.unwords (map (\word -> if word == "/nix" then BC.pack nix else word) (BC.words upstream)) <> "\n"
        results <- sequence [with [nixStore] inNix, with [] inNix, with [nixStore] (\nix -> comment <> nixInstallerLine nix)]
        pure (assertEqual "left" (replicate 3 (True, True, [])) results),
      runTestM "the user's run starts root's part through sudo, and says why it was not done" . onMac emptyWorld $ \base _ system -> do
        ran <- newIORef []
        let install sudo = do
              common <- userPlaces base system ran sudo
              machine <-
                Install.machineAt
                  (\_ -> pure ())
                  (Install.Places common StoreOnly [] Nothing (makeVersion [1, 2]) Nothing (\_ -> pure (Right ())))
              found <- machineLook machine ()
              steps <- either (ioError . userError . show) (pure . Installing.planSteps) (Installing.installPlan found)
              (,) steps <$> runSteps (machinePerform machine) steps
            why = \case
              (_, Stopped _ _ said _) -> said
              _ -> ""
        rootRefused <- install (pure (ExitFailure 3))
        sudoRefused <- install (pure (ExitFailure 1))
        noSudo <- install (ioError (userError "no such program"))
        calls <- readIORef ran
        me <- User.getEffectiveUserID
        let program = base </> "release/bin/nova-nix"
            arguments = ["self", "install", "--store-only", "--owner", show me, "--yes"]
        pure $
          assertEqual "steps" [Installing.SetUpVolume] (fst rootRefused)
            `andThen` assertEqual "no sudo" (why sudoRefused) (why noSudo)
            `andThen` assertEqual "sudo" (replicate 3 ("/usr/bin/sudo", ["--set-home", "--", program] <> arguments)) calls
            `andThen` assertEqual "root's" "the part that takes root did not finish, for the reason above" (why rootRefused)
            `andThen` assertEqual "sudo's" ("sudo did not run it; to do it another way, run as root: " <> T.pack (unwords (program : arguments))) (why sudoRefused),
      runTestM "an uninstall has root remove the volume, and not the tree in it" . onMac emptyWorld $ \base world system -> do
        me <- User.getEffectiveUserID
        _ <- doing system SetUpStore maxBound
        modifyIORef' world (\now -> now {worldVolumes = [volume {fakeOwner = me} | volume <- worldVolumes now]})
        Dir.createDirectoryIfMissing True (systemNix system </> "store")
        ran <- newIORef []
        common <- userPlaces base system ran (pure (ExitFailure 1))
        machine <-
          Uninstall.machineAt
            (\_ -> pure ())
            (Uninstall.Places common (base </> "fetches") (base </> "downloads") base (base </> "state"))
        found <- machineLook machine RemoveStore
        steps <- either (ioError . userError . show) (pure . Uninstalling.planSteps) (Uninstalling.uninstallPlan RemoveStore found)
        ended <- runSteps (machinePerform machine) (take 1 steps)
        calls <- readIORef ran
        kept <- Dir.doesDirectoryExist (systemNix system </> "store")
        pure $
          assertEqual "steps" [Uninstalling.RemoveStoreVolume (Just (storeUuid, Uninstalling.AtNix)), Uninstalling.RemoveUserState] steps
            `andThen` assertEqual "said as it is" True (case ended of Stopped _ _ why _ -> "sudo did not run it" `T.isPrefixOf` why; _ -> False)
            `andThen` assertEqual "sudo" [["--set-home", "--", base </> "release/bin/nova-nix", "self", "uninstall", "--remove-store", "--owner", show me, "--yes"]] (map snd calls)
            `andThen` assertEqual "left to root" True kept,
      runTestM "a volume beside another at /nix is named to the user, and goes alone" . onMac emptyWorld $ \base world system -> do
        me <- User.getEffectiveUserID
        let nix = systemNix system
            other = (store me [] (Just nix)) {fakeUuid = secondUuid, fakeLabel = "Data"}
        Dir.createDirectoryIfMissing True nix
        modifyIORef' world (\now -> now {worldVolumes = [store me [] Nothing, other]})
        ran <- newIORef []
        common <- userPlaces base system ran (pure ExitSuccess)
        machine <-
          Uninstall.machineAt
            (\_ -> pure ())
            (Uninstall.Places common (base </> "fetches") (base </> "downloads") base (base </> "state"))
        found <- machineLook machine RemoveStore
        steps <- either (ioError . userError . show) (pure . Uninstalling.planSteps) (Uninstalling.uninstallPlan RemoveStore found)
        modifyIORef' world (\now -> now {worldVolumes = [store user [] Nothing, other]})
        ending <- doing system TakeDownStore maxBound
        now <- readIORef world
        pure $
          assertEqual "told" [Uninstalling.RemoveStoreVolume (Just (storeUuid, Uninstalling.NotAtNix)), Uninstalling.RemoveUserState] steps
            `andThen` assertEqual "ended" Finished ending
            `andThen` assertEqual "the other stays" [other] (worldVolumes now),
      runTestM "a program's errors are part of its answer where it failed, however long" $ do
        let sh script = systemRun (macSystem (\_ -> pure ())) "/bin/sh" ["-c", script] ""
            long = "i=0; while [ $i -lt 4000 ]; do echo 0123456789012345678901234567890123456789; echo 0123456789012345678901234567890123456789 >&2; i=$((i+1)); done"
        failed <- sh "echo out; echo err >&2; exit 1"
        passed <- sh "echo out; echo err >&2"
        (_, much) <- sh long
        pure $
          assertEqual "failed" (ExitFailure 1, "out\nerr\n") failed
            `andThen` assertEqual "passed" (ExitSuccess, "out\n") passed
            `andThen` assertEqual "long" (4000 * 41) (BS.length much)
    ]

#else

testSelfVolumeIO :: IO [Bool]
testSelfVolumeIO = pure []

#endif
