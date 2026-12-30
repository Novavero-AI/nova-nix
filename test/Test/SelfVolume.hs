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
    Encryption (..),
    Facts (..),
    Held (..),
    NixFolder (..),
    Refusal (..),
    Step (..),
    Volume (..),
    VolumeWork (..),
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
    setUpWork,
    whoseRoot,
  )
import Nix.Profile.Generation (Changes (..))
#if !defined(mingw32_HOST_OS)
import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.Bits ((.&.))
import qualified Data.ByteString.Char8 as BC
import Data.Char (isHexDigit)
import Data.Either (isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (elemIndex, find, isPrefixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Traversable (for)
import Data.Version (makeVersion)
import Nix.Cli.Self.Plan (Audience (..), Confirmation (..), EncryptAsked (..), Scope (..), SelfPlan (..), StoreFate (..), StorePart (..), storePartArguments)
import qualified Nix.Cli.Self.Posix as Uninstall
import qualified Nix.Cli.Self.Posix.Install as Install
import qualified Nix.Cli.Self.Posix.InstallPlan as Installing
import qualified Nix.Cli.Self.Posix.Plan as Uninstalling
import Nix.Cli.Daemon.Posix.Darwin (darwinHost)
import Nix.Cli.Daemon.Posix.Host (Host (..))
import qualified Nix.Cli.Daemon.Posix.Host as Host
import qualified Nix.Cli.Self.Posix.Daemon as EveryUser
import qualified Nix.Cli.Self.Posix.DaemonPlan as EveryUser
import Nix.Cli.Self.Posix.Volume (Looker (..), System (..), lookVolume, macSystem, systemAt, volumeMachine)
import Nix.Cli.Self.Run (Ended (..), Machine (..), runSteps)
import Nix.Store.Tree (removeTree)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (..), tryLockFile, unlockFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Error (mkIOError, permissionErrorType)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Temp as Temp
import System.Posix.Types (UserID)
import qualified System.Posix.User as User
import Test.DaemonTree (noAccounts, placesIn, writeNode)
import Test.Harness (allFailures, andThen, assertEqual, runTest, runTestM)
import Text.Read (readMaybe)
#else
import Nix.Cli.Self.Plan (Audience (..), Confirmation (..), EncryptAsked (..), Scope (..), SelfPlan (..), StorePart (..), storePartArguments)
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
newVolumeInfo = "{\"APFSContainerReference\":\"disk2\",\"DeviceIdentifier\":\"disk2s7\",\"Encryption\":false,\"GlobalPermissionsEnabled\":false,\"Locked\":false,\"MountPoint\":\"\",\"SMARTDeviceSpecificKeysMayVaryNotGuaranteed\":{},\"Size\":343073095680,\"VolumeName\":\"Nova Probe\",\"VolumeUUID\":\"68A027F7-ABEC-4621-AB52-391E6311B96C\"}"

listedByLsof :: BS.ByteString
listedByLsof = "p1171\nctail\nf3\nn/nix/held\n"

-- ---------------------------------------------------------------------------
-- Plans
-- ---------------------------------------------------------------------------

setUp, encryptAnyway :: StorePart
setUp = SetUpStore WhereFileVault
encryptAnyway = SetUpStore EncryptAnyway

line, scriptLine :: BS.ByteString
line = fstabLine "/nix" storeUuid
scriptLine = "UUID=68A027F7-ABEC-4621-AB52-391E6311B96C /nix apfs rw,noauto,nobrowse,suid,owners"

held :: Whose -> Held
held whose = Held True whose False False

theirs :: Volume
theirs = Volume storeUuid (Just "/nix") Plain (Just (held Theirs))

nothing, ready :: Facts
nothing = Facts NoNix False False [] Nothing [] [] (Boot False Nothing) False False False False
ready = Facts NixIsFolder False True [theirs] Nothing [line] [] (Boot True (Just storeUuid)) False True False False

setUps :: [(Text, Facts, Either [Refusal] [Step])]
setUps =
  [ ("nothing is there", nothing, Right whole),
    ("all in place", ready, Right []),
    ("the script's install", ready {factSyntheticFile = False, factSyntheticLine = True, factFstab = [scriptLine], factBoot = Boot True Nothing}, Right [RecordVolume, StartAtBoot]),
    ("an update removed every record", ready {factSyntheticFile = False, factFstab = [], factBoot = Boot False Nothing}, Right [MakeNixFolder, RecordVolume, StartAtBoot]),
    ("an unmounted volume a user sees", ready {factVolumes = [Volume storeUuid Nothing Plain Nothing]}, Right [MountVolume]),
    ("root's and empty", ready {factVolumes = [theirs {volumeHeld = Just (held Unclaimed)}]}, Right [MountVolume]),
    ("upstream's store on the volume", ready {factVolumes = [theirs {volumeHeld = Just (Held True Theirs True False)}]}, Right []),
    ("FileVault on, and nothing there", nothing {factFileVault = True}, Right [MakeNixFolder, CreateVolume, RecordVolume, MountVolume, EncryptVolume, StartAtBoot]),
    ("FileVault on, and a plain volume that is there", ready {factFileVault = True, factVolumes = [theirs {volumeHeld = Just (Held True Theirs False False)}]}, Right [EncryptVolume, StartAtBoot]),
    ("encrypted, with its password", ready {factFileVault = True, factPassword = True, factVolumes = [theirs {volumeEncryption = Unlocked}]}, Right []),
    ("encrypted, with no password", ready {factVolumes = [theirs {volumeEncryption = Unlocked}]}, Left [PasswordMissing storeUuid]),
    ("locked, with no password", ready {factVolumes = [Volume storeUuid Nothing Locked Nothing]}, Left [PasswordMissing storeUuid]),
    ("a line of ours whose volume is gone", nothing {factFstab = [line], factGone = [storeUuid]}, Right whole),
    ("a line of that form whose volume is there", nothing {factFstab = [line]}, Left [FstabMounts (TE.decodeUtf8Lenient line)]),
    ("a line of another form whose volume is gone", nothing {factFstab = [scriptLine], factGone = [storeUuid]}, Left [FstabMounts (TE.decodeUtf8Lenient scriptLine)]),
    ("a volume of the user's own at /nix", nothing {factNix = NixIsFolder, factOther = Just (held Theirs)}, Right []),
    ( "every reason at once",
      nothing
        { factNix = NixIsLink,
          factFstab = ["LABEL=Nix\\040Store /nix apfs rw"],
          factOther = Just (Held False Anothers False False),
          factVolumes = [theirs {volumeHeld = Just (held Anothers)}, Volume secondUuid Nothing Plain (Just (held RootsOwn))],
          factEveryUser = True
        },
      Left [NixLinked, FstabMounts "LABEL=Nix\\040Store /nix apfs rw", AnotherAtNix, OwnershipOff "/nix", EveryUserStore, TwoVolumes [storeUuid, secondUuid], VolumeAnothers storeUuid, VolumeRootsOwn secondUuid]
    ),
    ("ownership off", ready {factVolumes = [theirs {volumeHeld = Just (Held False Theirs False False)}]}, Left [OwnershipOff storeUuid])
  ]
  where
    whole = [MakeNixFolder, CreateVolume, RecordVolume, MountVolume, StartAtBoot]

removals :: [(Text, Facts, Either [Refusal] [Step])]
removals =
  [ ("nothing is there", nothing, Right []),
    ("all of it, the volume last", ready, Right [StopBootJob, ForgetNixFolder, ForgetVolume [line], DeleteVolume storeUuid, RemoveSupport]),
    ("a volume nothing records", nothing {factVolumes = [theirs]}, Right [DeleteVolume storeUuid]),
    ("the script's line in synthetic.conf alone", nothing {factSyntheticLine = True}, Right []),
    ("a line that stayed after its volume went", nothing {factSyntheticLine = True, factFstab = [line], factGone = [storeUuid]}, Right [ForgetNixFolder, ForgetVolume [line]]),
    ("another volume keeps the folder", ready {factOther = Just (held Theirs)}, Right [StopBootJob, ForgetVolume [line], DeleteVolume storeUuid, RemoveSupport]),
    ("another's line in fstab stays", nothing {factSyntheticFile = True, factFstab = [line]}, Right []),
    ("another account's volume", ready {factVolumes = [theirs {volumeHeld = Just (held Anothers)}]}, Left [VolumeAnothers storeUuid]),
    ("root's volume that holds something", ready {factVolumes = [theirs {volumeHeld = Just (held RootsOwn)}]}, Left [VolumeRootsOwn storeUuid]),
    ("upstream's store on the volume", ready {factVolumes = [theirs {volumeHeld = Just (Held True Theirs True False)}]}, Left [UpstreamStore storeUuid]),
    ("the password goes after its volume", ready {factPassword = True}, Right [StopBootJob, ForgetNixFolder, ForgetVolume [line], DeleteVolume storeUuid, RemoveSupport]),
    ("a password that was left", nothing {factSupport = True, factPassword = True}, Right [RemoveSupport]),
    ("a folder that was left", nothing {factSupport = True}, Right [RemoveSupport]),
    ("a password, and another volume at the folder", nothing {factSupport = True, factPassword = True, factOther = Just (held Theirs)}, Right []),
    ("a password, and a line of fstab that is not ours", nothing {factSupport = True, factPassword = True, factFstab = [line]}, Right []),
    ("a folder with no password, beside another volume", nothing {factSupport = True, factOther = Just (held Theirs)}, Right [RemoveSupport]),
    ("a mounted volume with no password", nothing {factVolumes = [theirs {volumeEncryption = Unlocked}]}, Right [DeleteVolume storeUuid]),
    ("an unmounted encrypted volume with no password", nothing {factVolumes = [Volume storeUuid Nothing Unlocked Nothing]}, Left [PasswordMissing storeUuid]),
    ("a locked one with no password", nothing {factVolumes = [Volume storeUuid Nothing Locked Nothing]}, Left [PasswordMissing storeUuid])
  ]

testSelfVolume :: IO [Bool]
testSelfVolume = do
  putStrLn "the store's volume on macOS:"
  let listed = either (Left . NE.toList) Right
      tables plan = allFailures . map (\(label, facts, expected) -> assertEqual label expected (listed (plan facts)))
  sequence
    [ runTest "the plans that set it up" $ tables (setUpSteps "/nix" WhereFileVault) setUps,
      runTest "--encrypt encrypts with FileVault off" $
        assertEqual "steps" (Right [EncryptVolume, StartAtBoot]) (listed (setUpSteps "/nix" EncryptAnyway ready)),
      runTest "--encrypt is refused where a volume of the user's own is at /nix" $
        assertEqual "steps" (Left [EncryptsOwnAlone]) (listed (setUpSteps "/nix" EncryptAnyway nothing {factNix = NixIsFolder, factOther = Just (held Theirs)})),
      runTest "what the user's plan calls the work" $
        assertEqual
          "work"
          [PlainVolume, EncryptedVolume, EncryptionAlone, EncryptedVolume]
          [ setUpWork nothing [CreateVolume, MountVolume],
            setUpWork nothing [CreateVolume, MountVolume, EncryptVolume, StartAtBoot],
            setUpWork ready [EncryptVolume, StartAtBoot],
            setUpWork ready {factVolumes = [Volume storeUuid Nothing Locked Nothing]} [MountVolume]
          ],
      runTest "the plans that remove it" $ tables (removeSteps "/nix") removals,
      runTest "what diskutil and lsof print" $
        allFailures
          [ assertEqual "info" (Just (DiskInfo storeUuid "Nova Probe" (Just "disk2") Nothing False (Just Plain))) (readDiskInfo newVolumeInfo),
            assertEqual
              "encryption"
              [Just Locked, Just Unlocked, Nothing, Nothing]
              (map ((>>= diskEncryption) . readDiskInfo . ("{\"VolumeUUID\":\"u\",\"VolumeName\":\"n\"" <>)) [",\"Encryption\":true,\"Locked\":true}", ",\"Encryption\":true,\"Locked\":false}", ",\"Encryption\":true}", "}"]),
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
            assertEqual "script" "#!/bin/sh\n# Mounts the nova-nix store when macOS starts.\nexec /usr/sbin/diskutil mount -mountPoint /nix 68A027F7-ABEC-4621-AB52-391E6311B96C\n" (bootScript "/nix" Nothing storeUuid),
            assertEqual "an encrypted volume's script" "#!/bin/sh\n# Mounts the nova-nix store when macOS starts.\n/usr/sbin/diskutil apfs unlockVolume 68A027F7-ABEC-4621-AB52-391E6311B96C -nomount -stdinpassphrase <'/a b/volume-password'\nexec /usr/sbin/diskutil mount -mountPoint /nix 68A027F7-ABEC-4621-AB52-391E6311B96C\n" (bootScript "/nix" (Just "/a b/volume-password") storeUuid),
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
              (map Right [[], ["macOS goes on encrypting the volume in the background."], [], [volumeGone], [folderGoes], [volumeGone, folderGoes]])
              ( closing setUp [CreateVolume]
                  : closing setUp [EncryptVolume]
                  : map (closing TakeDownStore) [[StopBootJob], [DeleteVolume storeUuid], [ForgetNixFolder], [ForgetNixFolder, DeleteVolume storeUuid]]
              ),
      runTest "the command line of root's part" $
        allFailures
          ( [ assertEqual (T.pack (unwords args)) expected (Cli.optCommand <$> Cli.parseArgs args)
            | part <- [setUp, encryptAnyway, TakeDownStore],
              let args = storePartArguments part 501
                  expected = Right (Cli.CmdSelfStorePart part 501 AssumeYes MakeChanges)
            ]
              <> [ assertEqual (T.pack (unwords args)) (Right (Cli.CmdSelfInstall (WholeInstall audience) EncryptAnyway AskFirst MakeChanges)) (Cli.optCommand <$> Cli.parseArgs args)
                 | (args, audience) <- [(["self", "install", "--encrypt"], OneUser), (["self", "install", "--encrypt", "--daemon"], EveryUser)]
                 ]
              <> [ assertEqual (T.pack (unwords args)) True (either (const True) (const False) (Cli.parseArgs args))
                 | args <-
                     [ ["self", "uninstall", "--encrypt"],
                       ["self", "install", "--store-only", "--owner", "0"],
                       ["self", "install", "--store-only", "--owner", "-1"],
                       ["self", "install", "--store-only", "--owner"],
                       ["self", "install", "--owner", "501"],
                       ["self", "uninstall", "--owner", "501"],
                       ["self", "uninstall", "--remove-store", "--owner", "0"]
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
    fakeHeld :: ![(FilePath, UserID)],
    -- | The password of an encrypted volume, and whether it is locked.
    fakePassword :: !(Maybe BS.ByteString),
    fakeLocked :: !Bool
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
    worldSaid :: ![Text],
    -- | How @fdesetup isactive@ ends.
    worldFileVault :: !ExitCode,
    -- | Whether an encryption fails, and whether diskutil leaves it unsaid.
    worldEncryptFails, worldSilent :: !Bool
  }

emptyWorld :: World
emptyWorld = World [] False False 0 False Nothing [] [] [] (ExitFailure 1) False False

user, root :: UserID
user = 501
root = 0

store :: UserID -> [(FilePath, UserID)] -> Maybe FilePath -> Fake
store owner holds at = Fake storeUuid "nova-nix Store" "disk3" at owner True holds Nothing False

password :: BS.ByteString
password = BC.replicate 64 'a'

-- | The store's volume, encrypted under 'password', locked where it is not
-- mounted.
encrypted :: Maybe FilePath -> Fake
encrypted at = (store user [] at) {fakePassword = Just password, fakeLocked = null at}

passwordFile :: System -> FilePath
passwordFile system = systemSupport system </> "volume-password"

keepPassword :: System -> BS.ByteString -> IO ()
keepPassword system bytes = do
  Dir.createDirectoryIfMissing True (systemSupport system)
  BS.writeFile (passwordFile system) bytes
  Posix.setFileMode (passwordFile system) 0o600

modeOf :: FilePath -> IO Int
modeOf path = fromIntegral . (.&. 0o777) . Posix.fileMode <$> Posix.getFileStatus path

-- | What is mounted at a folder, on top.
topAt :: FilePath -> [Fake] -> Maybe Fake
topAt folder = find ((== Just folder) . fakeMount) . reverse

-- | What a Mac does when a program is run.
answer :: IORef World -> System -> FilePath -> [String] -> BS.ByteString -> IO (ExitCode, BS.ByteString)
answer world system program arguments input = case (takeFileName program, arguments) of
  ("plutil", _) -> ok input
  ("fdesetup", ["isactive"]) -> (\now -> (worldFileVault now, "")) <$> readIORef world
  ("diskutil", ["info", "-plist", "/"]) -> info (Fake "B0000000-0000-0000-0000-000000000000" "Macintosh HD" "disk3" (Just "/") root True [] Nothing False)
  ("diskutil", ["info", "-plist", named]) -> do
    volumes <- worldVolumes <$> readIORef world
    let found = case find ((== T.pack named) . fakeUuid) volumes of
          Nothing -> topAt named volumes
          byUuid -> byUuid
    maybe (pure (ExitFailure 1, "")) info found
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
    info volume = do
      silent <- worldSilent <$> readIORef world
      ok (described silent volume)
    described silent volume =
      "{\"APFSContainerReference\":\""
        <> fakeContainer volume
        <> "\""
        <> (if silent then "" else ",\"Encryption\":" <> flag (isJust (fakePassword volume)) <> ",\"Locked\":" <> flag (fakeLocked volume))
        <> ",\"GlobalPermissionsEnabled\":"
        <> flag (fakeOwnership volume)
        <> ",\"MountPoint\":\""
        <> maybe "" BC.pack (fakeMount volume)
        <> "\",\"VolumeName\":\""
        <> fakeLabel volume
        <> "\",\"VolumeUUID\":\""
        <> TE.encodeUtf8 (fakeUuid volume)
        <> "\"}"
    flag set = if set then "true" else "false"
    each uuid with now = now {worldVolumes = [if fakeUuid volume == uuid then with volume else volume | volume <- worldVolumes now]}
    holding uuid = filter ((== uuid) . fakeUuid) . worldVolumes <$> readIORef world
    mount named at = do
      let uuid = T.pack named
      volumes <- holding uuid
      if any fakeLocked volumes
        then refused
        else do
          for_ volumes $ \volume -> traverse_ (Dir.createDirectoryIfMissing True . (at </>) . fst) (fakeHeld volume)
          modifyIORef' world (each uuid (\volume -> volume {fakeMount = Just at}))
          ok ""
    unmount named = do
      let uuid = T.pack named
      volumes <- holding uuid
      for_ volumes $ \volume ->
        for_ (fakeMount volume) $ \at -> traverse_ (removeTree . (at </>) . takeWhile (/= '/') . fst) (fakeHeld volume)
      modifyIORef' world (each uuid (\volume -> volume {fakeMount = Nothing, fakeLocked = isJust (fakePassword volume)}))
      ok ""
    change = case (takeFileName program, arguments) of
      ("apfs.util", _) -> do
        declared <- Dir.doesFileExist (systemSyntheticFile system)
        when declared $ Dir.createDirectoryIfMissing False (systemNix system)
        pure (ExitFailure 253, "")
      ("diskutil", "apfs" : "addVolume" : _) -> do
        modifyIORef' world (\now -> now {worldVolumes = worldVolumes now <> [store root [(".Trashes", root)] Nothing]})
        ok ""
      ("diskutil", ["apfs", "unlockVolume", uuid, "-nomount", "-stdinpassphrase"]) -> do
        volumes <- holding (T.pack uuid)
        if all (\volume -> fakeLocked volume && fakePassword volume == Just input) volumes
          then modifyIORef' world (each (T.pack uuid) (\volume -> volume {fakeLocked = False})) >> ok ""
          else refused
      -- Encrypted only where mounted and plain, and here only where the
      -- password is on the disk for root alone, under the lock.
      ("diskutil", ["apfs", "encryptVolume", uuid, "-user", "disk", "-stdinpassphrase"]) -> do
        volumes <- holding (T.pack uuid)
        fails <- worldEncryptFails <$> readIORef world
        kept <- Dir.doesFileExist (passwordFile system)
        onDisk <- if kept then (,) <$> BS.readFile (passwordFile system) <*> modeOf (passwordFile system) else pure ("", 0)
        free <- tryLockFile (systemLock system) Exclusive
        traverse_ unlockFile free
        if not fails && null free && onDisk == (input, 0o600) && all (\volume -> isJust (fakeMount volume) && null (fakePassword volume)) volumes
          then modifyIORef' world (each (T.pack uuid) (\volume -> volume {fakePassword = Just input})) >> ok ""
          else refused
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
  traverse_ (Dir.createDirectoryIfMissing True . (base </>)) ["etc", "Library/LaunchDaemons", "Library/Application Support", "private/var/root", "private/var/run"]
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
      SetUpStore asked -> setUpSteps (systemNix system) asked facts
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
    unlooked (("diskutil", "apfs" : "unlockVolume" : _) : rest@(("diskutil", "mount" : "readOnly" : _) : _)) = unlooked rest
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
    [ runTestM "the volume of an install for every user is looked at as root's, and one user's as theirs" $ do
        let program = "var/nova-nix/bin/nova-nix"
        answers <- for [("nix", root, Just program), ("nix", root, Nothing), ("nix", user, Just program), ("elsewhere", root, Just ".nova-nix-daemon")] $ \(at, owner, there) ->
          onMac emptyWorld $ \base world system -> do
            let nix = systemNix system
            Dir.createDirectoryIfMissing True (base </> at </> "store")
            modifyIORef' world (\now -> now {worldVolumes = [store owner [("store", owner)] (Just (base </> at))]})
            for_ there $ \file -> writeNode (base </> at </> file) 0o755
            (daemon, _) <- placesIn base
            let places = EveryUser.Places (noAccounts daemon) {Host.placeNix = nix, Host.placeMounts = pure [(base </> at, "apfs")]} (Just system) (\_ -> pure True)
            found <- EveryUser.look places RemoveStore (fromIntegral user)
            pure ((\volume -> (EveryUser.volumeUser volume, isRight (EveryUser.volumeSteps volume), EveryUser.volumeTakesStore volume)) <$> EveryUser.foundVolume found)
        pure (assertEqual "looked" [Just (0, True, True), Just (501, False, False), Just (501, True, True), Just (0, True, False)] answers),
      runTestM "a volume that holds the daemon's record or program says so, wherever it is mounted" $ do
        answers <- for [Nothing, Just ".nova-nix-daemon", Just "var/nova-nix/bin/nova-nix"] $ \there ->
          onMac emptyWorld $ \base world system -> do
            let at = base </> "elsewhere"
            Dir.createDirectoryIfMissing True at
            for_ there $ \file -> writeNode (at </> file) 0o644
            modifyIORef' world (\now -> now {worldVolumes = [store root [] (Just at)]})
            fmap (map (fmap heldEveryUser . volumeHeld) . factVolumes) <$> lookVolume system AsRoot user
        pure (assertEqual "held" [Right [Just False], Right [Just True], Right [Just True]] answers),
      runTestM "the volume is set up for root where the user has none" . onMac emptyWorld $ \_ world system -> do
        let make = hostMakeNix (darwinHost system) WhereFileVault
        first <- make 501
        ended <- either (pure . Left) (performAll . map snd) first
        now <- readIORef world
        again <- make 501
        pure $
          assertEqual "words" (Right True) (elem "mount the volume at /nix and give it to root" . map fst <$> first)
            `andThen` assertEqual "ended" (Right ()) ended
            `andThen` assertEqual "root's" [0] (map fakeOwner (worldVolumes now))
            `andThen` assertEqual "nothing more" (Right []) (map fst <$> again),
      runTestM "root's volume with a store on it is taken as it is, and another account's is refused" . onMac emptyWorld $ \_ world system -> do
        let make = hostMakeNix (darwinHost system) WhereFileVault
            nix = systemNix system
        first <- make 0
        _ <- either (pure . Left) (performAll . map snd) first
        Dir.createDirectoryIfMissing True (nix </> "store")
        modifyIORef' world (\now -> now {worldVolumes = [(store 0 [("store", 0)] (Just nix)) {fakeUuid = fakeUuid volume} | volume <- worldVolumes now]})
        taken <- make 501
        modifyIORef' world (\now -> now {worldVolumes = [volume {fakeOwner = 502} | volume <- worldVolumes now]})
        another <- make 501
        pure $
          assertEqual "as it is" (Right []) (map fst <$> taken)
            `andThen` assertEqual "another's" True (either ("belongs to another account" `T.isInfixOf`) (const False) another),
      runTestM "set up over nothing, in order, and nothing to do again" . onMac emptyWorld $ \_ world system -> do
        ending <- doing system setUp maxBound
        now <- readIORef world
        (volumes, loaded, files) <- state world system
        again <- planned system setUp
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
            `andThen` assertEqual "files" [Just (fstabLine nix storeUuid <> "\n"), Just (bootPlist (systemSupport system </> "nova-nix-mount")), Just (bootScript nix Nothing storeUuid), Just "nix\n", Nothing] files
            `andThen` assertEqual "again" (Right []) again,
      runTestM "removed, past a volume in use and a kernel that holds it" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system setUp maxBound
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
        let run fileVault part count = onMac emptyWorld {worldFileVault = fileVault} $ \base world system -> do
              when (part == TakeDownStore) $ void (doing system setUp maxBound)
              _ <- doing system part count
              _ <- doing system part maxBound
              left <- planned system part
              (volumes, loaded, files) <- state world system
              -- Each run has a folder of its own.
              let inBase = T.replace (T.pack base) "" . TE.decodeUtf8Lenient
              kept <- Dir.doesFileExist (passwordFile system)
              pure (left, map (\volume -> (fakeOwner volume, fmap (drop (length base)) (fakeMount volume), isJust (fakePassword volume))) volumes, loaded, map (fmap inBase) files, kept)
            off = ExitFailure 1
        results <- for [(off, setUp, 5), (off, TakeDownStore, 5), (ExitSuccess, setUp, 6), (ExitSuccess, TakeDownStore, 5)] $ \(fileVault, part, steps) -> do
          end <- run fileVault part maxBound
          cut <- traverse (run fileVault part) [0 .. steps]
          pure (assertEqual (T.pack (show (fileVault, part))) (replicate (steps + 1) end) cut)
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
              steps <- planned system setUp
              ending <- doing system setUp maxBound
              (volumes, _, files) <- state world system
              pure $
                assertEqual "steps" (Right [RecordVolume, StartAtBoot]) steps
                  `andThen` assertEqual "ended" Finished ending
                  `andThen` assertEqual "kept" [store user holds (Just nix)] volumes
                  `andThen` assertEqual "files" [Just ("# mine\n" <> fstabLine nix storeUuid <> "\n"), Just (bootPlist (systemSupport system </> "nova-nix-mount"))] (take 2 files),
      runTestM "a volume in use elsewhere is not moved, and its holder is named" . onMac emptyWorld $ \base world system -> do
        modifyIORef' world (\now -> now {worldVolumes = [store user [] (Just (base </> "elsewhere"))], worldBusy = True})
        Dir.createDirectoryIfMissing True (base </> "elsewhere")
        ending <- doing system setUp maxBound
        now <- readIORef world
        pure $
          assertEqual "stopped" True (case ending of Stopped _ MountVolume why _ -> "in use by tail (process 1171)" `T.isInfixOf` why; _ -> False)
            `andThen` assertEqual "not moved" [Just (base </> "elsewhere")] (map fakeMount (worldVolumes now)),
      runTestM "a volume that is not the user's, two of them, or ownership off are refused and nothing is run" $ do
        let refusedIn volumes = onMac emptyWorld {worldVolumes = volumes} $ \_ world system -> do
              answers <- traverse (planned system) [setUp, TakeDownStore]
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
        _ <- doing system setUp maxBound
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
            over volumes = for [setUp, TakeDownStore] $ \part -> onMac emptyWorld $ \_ world system -> do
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
        _ <- doing system setUp maxBound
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
              install <- planned system setUp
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
                  (Install.Places common StoreOnly WhereFileVault [] Nothing (makeVersion [1, 2]) Nothing (\_ -> pure (Right ())))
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
          assertEqual "steps" [Installing.SetUpVolume PlainVolume] (fst rootRefused)
            `andThen` assertEqual "no sudo" (why sudoRefused) (why noSudo)
            `andThen` assertEqual "sudo" (replicate 3 ("/usr/bin/sudo", ["--set-home", "--", program] <> arguments)) calls
            `andThen` assertEqual "root's" "the part that takes root did not finish, for the reason above" (why rootRefused)
            `andThen` assertEqual "sudo's" ("sudo did not run it; to do it another way, run as root: " <> T.pack (unwords ("nova-nix" : arguments))) (why sudoRefused),
      runTestM "an uninstall has root remove the volume, and not the tree in it" . onMac emptyWorld $ \base world system -> do
        me <- User.getEffectiveUserID
        _ <- doing system setUp maxBound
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
      runTestM "with FileVault on a new volume is encrypted, under a password root alone reads" . onMac emptyWorld {worldFileVault = ExitSuccess} $ \_ world system -> do
        ending <- doing system setUp maxBound
        now <- readIORef world
        kept <- BS.readFile (passwordFile system)
        mode <- modeOf (passwordFile system)
        script <- BS.readFile (systemSupport system </> "nova-nix-mount")
        again <- planned system setUp
        let uuid = T.unpack storeUuid
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual "encrypted" [(Just kept, False)] [(fakePassword volume, fakeLocked volume) | volume <- worldVolumes now]
            `andThen` assertEqual "the password" (64, True, 0o600) (BS.length kept, BC.all isHexDigit kept, mode)
            `andThen` assertEqual "after the mount, before the job" ["mount", "chown", "apfs", "bootstrap"] (drop 3 [if program == "diskutil" || program == "launchctl" then unwords (take 1 arguments) else program | (program, arguments) <- changes now])
            `andThen` assertEqual "run" True (("diskutil", ["apfs", "encryptVolume", uuid, "-user", "disk", "-stdinpassphrase"]) `elem` changes now)
            `andThen` assertEqual "the script" (bootScript (systemNix system) (Just (passwordFile system)) storeUuid) script
            `andThen` assertEqual "in no argument and nothing said" False (kept `BS.isInfixOf` BC.pack (show (worldRan now, worldSaid now, ending, again)))
            `andThen` assertEqual "again" (Right []) again,
      runTestM "a plain volume with a store is encrypted in place, and its job rewritten" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system setUp maxBound
        modifyIORef' world (\now -> now {worldVolumes = [volume {fakeHeld = [("store", user)]} | volume <- worldVolumes now]})
        Dir.createDirectoryIfMissing True (systemNix system </> "store")
        steps <- planned system encryptAnyway
        ending <- doing system encryptAnyway maxBound
        now <- readIORef world
        script <- BS.readFile (systemSupport system </> "nova-nix-mount")
        again <- planned system encryptAnyway
        pure $
          assertEqual "steps" (Right [EncryptVolume, StartAtBoot]) steps
            `andThen` assertEqual "ended" Finished ending
            `andThen` assertEqual "encrypted" [True] (map (isJust . fakePassword) (worldVolumes now))
            `andThen` assertEqual "unlocks" True ("unlockVolume" `BS.isInfixOf` script)
            `andThen` assertEqual "again" (Right []) again,
      runTestM "a locked volume is unlocked to be looked at, and again to be mounted" . onMac emptyWorld {worldVolumes = [encrypted Nothing]} $ \_ world system -> do
        keepPassword system password
        ending <- doing system setUp maxBound
        now <- readIORef world
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual "mounted" [(Just (systemNix system), False)] [(fakeMount volume, fakeLocked volume) | volume <- worldVolumes now]
            -- The look that is planned by, the step's own, and its mount.
            `andThen` assertEqual "unlocks" True (length [() | (_, "apfs" : "unlockVolume" : _) <- worldRan now] >= 3),
      runTestM "an encrypted volume mounted elsewhere is unlocked where it moves to" . onMac emptyWorld $ \base world system -> do
        let elsewhere = base </> "elsewhere"
        Dir.createDirectoryIfMissing True elsewhere
        keepPassword system password
        modifyIORef' world (\now -> now {worldVolumes = [encrypted (Just elsewhere)]})
        ending <- doing system setUp maxBound
        now <- readIORef world
        pure $
          assertEqual "ended" Finished ending
            `andThen` assertEqual "moved" [(Just (systemNix system), False)] [(fakeMount volume, fakeLocked volume) | volume <- worldVolumes now],
      runTestM "a locked volume with no password is left, by an install and an uninstall" . onMac emptyWorld {worldVolumes = [encrypted Nothing]} $ \_ world system -> do
        answers <- traverse (planned system) [setUp, TakeDownStore]
        asUser <- lookVolume system AsUser user
        now <- readIORef world
        pure $
          assertEqual "refused" [True, True] [either (T.isInfixOf "PasswordMissing") (const False) answered | answered <- answers]
            `andThen` assertEqual "the user's look agrees" (Right False) (factPassword <$> asUser)
            `andThen` assertEqual "nothing run" [] (worldRan now),
      runTestM "a password that does not open the volume fails with what diskutil said" . onMac emptyWorld {worldVolumes = [encrypted Nothing]} $ \_ _ system -> do
        keepPassword system (BC.replicate 64 'b')
        answered <- planned system TakeDownStore
        let said why = all (`T.isInfixOf` why) ["unlockVolume", "failed: refused", "its password is read from " <> T.pack (passwordFile system)]
        pure (assertEqual "failed" True (either said (const False) answered)),
      runTestM "a password is on the disk before diskutil has it, and the next run uses it" . onMac emptyWorld {worldEncryptFails = True} $ \_ world system -> do
        first <- doing system encryptAnyway maxBound
        kept <- BS.readFile (passwordFile system)
        plain <- map fakePassword . worldVolumes <$> readIORef world
        modifyIORef' world (\now -> now {worldEncryptFails = False})
        ending <- doing system encryptAnyway maxBound
        now <- readIORef world
        pure $
          assertEqual "stopped" True (case first of Stopped _ EncryptVolume why _ -> not (TE.decodeUtf8Lenient kept `T.isInfixOf` why); _ -> False)
            `andThen` assertEqual "plain" [Nothing] plain
            `andThen` assertEqual "ended" Finished ending
            `andThen` assertEqual "the same password" [Just kept] (map fakePassword (worldVolumes now)),
      runTestM "a password that is there is kept, of any form, and an empty file is not one" $ do
        let encryptedOver there = onMac emptyWorld $ \_ world system -> do
              keepPassword system there
              _ <- doing system encryptAnyway maxBound
              map fakePassword . worldVolumes <$> readIORef world
        typed <- encryptedOver "typed by hand"
        empty <- encryptedOver ""
        pure $
          assertEqual "kept" [Just "typed by hand"] typed
            `andThen` assertEqual "made" [Just 64] (map (fmap BS.length) empty),
      runTestM "no password is written for a volume that is encrypted" . onMac emptyWorld $ \_ world system -> do
        _ <- doing system encryptAnyway maxBound
        BS.writeFile (passwordFile system) "the user's"
        modifyIORef' world (\now -> now {worldRan = []})
        ended <- machinePerform (volumeMachine system user) EncryptVolume
        kept <- BS.readFile (passwordFile system)
        now <- readIORef world
        pure $
          assertEqual "ended" (Right ()) ended
            `andThen` assertEqual "kept" "the user's" kept
            `andThen` assertEqual "nothing run" [] (changes now),
      runTestM "nova-nix's folder stays while a volume does, and goes whole after it" . onMac emptyWorld $ \_ _ system -> do
        _ <- doing system encryptAnyway maxBound
        -- What a run that was killed leaves.
        BS.writeFile (passwordFile system <> ".new1") "half"
        early <- machinePerform (volumeMachine system user) RemoveSupport
        stayed <- Dir.doesFileExist (passwordFile system)
        _ <- doing system TakeDownStore 4
        left <- planned system TakeDownStore
        _ <- doing system TakeDownStore maxBound
        support <- Dir.doesDirectoryExist (systemSupport system)
        pure $
          assertEqual "refused" True (either (const True) (const False) early)
            `andThen` assertEqual "stayed" True stayed
            `andThen` assertEqual "left" (Right [RemoveSupport]) left
            `andThen` assertEqual "no folder" False support,
      runTestM "the look fails where FileVault or the encryption cannot be told" $ do
        let failed start = onMac start $ \_ world system -> do
              looked <- lookVolume system AsRoot user
              now <- readIORef world
              pure (either (const True) (const False) looked, changes now)
        results <- traverse failed [emptyWorld {worldFileVault = ExitFailure 2}, emptyWorld {worldSilent = True, worldVolumes = [store user [] Nothing]}]
        pure (assertEqual "failed" (replicate 2 (True, [])) results),
      runTestM "the user's plan says the volume will be encrypted, and passes --encrypt on" . onMac emptyWorld $ \base world system -> do
        ran <- newIORef []
        common <- userPlaces base system ran (pure (ExitFailure 1))
        let stepsFor asked = do
              machine <- Install.machineAt (\_ -> pure ()) (Install.Places common StoreOnly asked [] Nothing (makeVersion [1, 2]) Nothing (\_ -> pure (Right ())))
              found <- machineLook machine ()
              steps <- either (ioError . userError . show) (pure . Installing.planSteps) (Installing.installPlan found)
              void (runSteps (machinePerform machine) steps)
              pure steps
        new <- stepsFor EncryptAnyway
        modifyIORef' world (\now -> now {worldFileVault = ExitSuccess})
        fileVault <- stepsFor WhereFileVault
        calls <- readIORef ran
        pure $
          assertEqual "steps" (replicate 2 [Installing.SetUpVolume EncryptedVolume]) [new, fileVault]
            `andThen` assertEqual
              "words"
              [ "set up an APFS volume of its own for your store at /nix, which takes root",
                "set up an encrypted APFS volume of its own for your store at /nix, which takes root",
                "encrypt nova-nix's volume, which takes root"
              ]
              (map (Installing.describeStep . Installing.SetUpVolume) [PlainVolume, EncryptedVolume, EncryptionAlone])
            `andThen` assertEqual "--encrypt" [True, False] ["--encrypt" `elem` arguments | (_, arguments) <- calls],
      runTestM "a program's errors are part of its answer where it failed, however long" $ do
        let sh script = systemRun (macSystem (\_ -> pure ())) "/bin/sh" ["-c", script] ""
            long = "i=0; while [ $i -lt 4000 ]; do echo 0123456789012345678901234567890123456789; echo 0123456789012345678901234567890123456789 >&2; i=$((i+1)); done"
        failed <- sh "echo out; echo err >&2; exit 1"
        passed <- sh "echo out; echo err >&2"
        (_, much) <- sh long
        pure $
          assertEqual "failed" (ExitFailure 1, "out\nerr\n") failed
            `andThen` assertEqual "passed" (ExitSuccess, "out\n") passed
            `andThen` assertEqual "long" (4000 * 41) (BS.length much),
      -- The input is more than a pipe holds, so its write is under way as
      -- the program ends.
      runTestM "a program that ends before it has read its input is answered with why it ended" $ do
        ended <- systemRun (macSystem (\_ -> pure ())) "/bin/sh" ["-c", "echo the volume is busy >&2; exit 3"] (BS.replicate (1024 * 1024) 0x78)
        pure (assertEqual "answer" (ExitFailure 3, "the volume is busy\n") ended)
    ]
  where
    performAll = \case
      [] -> pure (Right ())
      step : rest -> step >>= either (pure . Left) (const (performAll rest))

#else

testSelfVolumeIO :: IO [Bool]
testSelfVolumeIO = pure []

#endif
