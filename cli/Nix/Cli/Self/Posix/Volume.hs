{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The store's APFS volume on a macOS machine: the look at it, which answers
-- what "Nix.Cli.Self.Posix.VolumePlan" plans by, and the doing of each of
-- root's steps.
--
-- A volume is named by its UUID, which names one volume for good, and each
-- step that changes one looks again at whose it is just before.
module Nix.Cli.Self.Posix.Volume
  ( System (..),
    systemAt,
    macSystem,
    Looker (..),
    lookVolume,
    volumeMachine,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, catch, finally, throwIO, tryJust)
import Control.Monad (filterM, guard, join, mfilter, unless, when)
import Control.Monad.Except (ExceptT (..), catchError, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (for_)
import Data.List (find)
import Data.List.NonEmpty (toList)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Traversable (for)
import Nix.Cli.Exchange (posixDaemonFolder, posixDaemonRecord)
import Nix.Cli.Self.Plan (EncryptAsked (..), StorePart)
import Nix.Cli.Self.Posix.Files (attempt, kindOf, renameOver, statusAt)
import Nix.Cli.Self.Posix.Plan (everyUserMarks)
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
    Whose (..),
    bootLabel,
    bootPlist,
    bootScript,
    fstabLine,
    fstabLines,
    holders,
    isVolumeUuid,
    lineUuid,
    passwordName,
    readDiskInfo,
    readVolumes,
    refusalText,
    removeSteps,
    setUpSteps,
    supportFolder,
    volumeFilesystem,
    volumeLabel,
    whoseRoot,
  )
import Nix.Cli.Self.Run (Machine (..))
import Nix.Concurrent (overlapped)
import Nix.Hash (bytesToHexText)
import Nix.Process (withCreateProcess)
import Nix.Store.Tree (removeTree)
import Nix.Store.TreeWalk (TreeKind (..))
import Nix.Store.Upstream (upstreamDatabasePath)
import qualified System.Directory as Dir
import System.Exit (ExitCode (..))
import System.FileLock (SharedExclusive (..), withFileLock)
import System.FilePath (makeRelative, takeDirectory, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isPermissionError, isResourceVanishedError)
import qualified System.Posix.Files as Posix
import System.Posix.IO (OpenMode (..), closeFd, defaultFileFlags, openFd)
import qualified System.Posix.Temp as Temp
import System.Posix.Types (DeviceID, FileMode, UserID)
import System.Posix.Unistd (fileSynchronise)
import qualified System.Process as Process

-- | Where the parts of a volume's setup are, and how a program is run.
data System = System
  { -- | The folder of the store, where the volume is mounted.
    systemNix :: !FilePath,
    systemSyntheticConf, systemSyntheticFile, systemFstab :: !FilePath,
    -- | nova-nix's folder below @/Library@, and the boot job's property list.
    systemSupport, systemPlist :: !FilePath,
    -- | The folder of root's in which a mount point to look from is made, and
    -- the lock held while the volume's password is written or removed.
    systemLookParent, systemLock :: !FilePath,
    systemEveryUser :: ![FilePath],
    -- | Run a program with these arguments and this input, and answer how it
    -- ended and what it printed, with what it wrote of errors after that
    -- where it did not succeed.
    systemRun :: !(FilePath -> [String] -> ByteString -> IO (ExitCode, ByteString)),
    -- | Who owns what is at a path, a link as itself, and on which device it
    -- is.
    systemStat :: !(FilePath -> IO (UserID, DeviceID)),
    -- | Wait for this many microseconds.
    systemPause :: !(Int -> IO ()),
    -- | Where to say what a step passes over.
    systemSay :: !(Text -> IO ())
  }

-- | The parts below a folder, which is @/@ on a Mac.
systemAt :: FilePath -> (Text -> IO ()) -> System
systemAt base say =
  System
    { systemNix = base </> "nix",
      systemSyntheticConf = base </> "etc/synthetic.conf",
      systemSyntheticFile = base </> "etc/synthetic.d/nova-nix",
      systemFstab = base </> "etc/fstab",
      systemSupport = base </> supportFolder,
      systemPlist = base </> "Library/LaunchDaemons" </> bootLabel <> ".plist",
      systemLookParent = base </> "private/var/root",
      systemLock = base </> "private/var/run" </> bootLabel <> ".lock",
      systemEveryUser = everyUserMarks,
      systemRun = runProgram,
      systemStat = fmap (\status -> (Posix.fileOwner status, Posix.deviceID status)) . Posix.getSymbolicLinkStatus,
      systemPause = threadDelay,
      systemSay = say
    }

macSystem :: (Text -> IO ()) -> System
macSystem = systemAt "/"

-- | Run a program with an environment that holds nothing of the caller's.
-- Each program that is given input reads all of it before it prints, so
-- writing first cannot block.  One that ends before it has read its input
-- says why in its exit code and its errors, so the write's own failure is
-- dropped.
runProgram :: FilePath -> [String] -> ByteString -> IO (ExitCode, ByteString)
runProgram program arguments input =
  withCreateProcess spec $ \inward outward errors process -> do
    for_ inward $ \handle -> (BS.hPut handle input >> hClose handle) `catch` endedEarly
    -- Both are read at once, since a program may fill either.
    (complaint, printed) <- overlapped (written errors) (written outward)
    status <- Process.waitForProcess process
    pure (status, if status == ExitSuccess then printed else printed <> complaint)
  where
    endedEarly failure = unless (isResourceVanishedError failure) (throwIO failure)
    written = maybe (pure BS.empty) BS.hGetContents
    spec =
      (Process.proc program arguments)
        { Process.env = Just [("PATH", "/usr/bin:/bin:/usr/sbin:/sbin")],
          Process.cwd = Just "/",
          Process.std_in = Process.CreatePipe,
          Process.std_out = Process.CreatePipe,
          Process.std_err = Process.CreatePipe
        }

diskutil, launchctl, plutil, lsof, apfsUtil, chown, env, vifs, ed, fdesetup :: FilePath
diskutil = "/usr/sbin/diskutil"
launchctl = "/bin/launchctl"
plutil = "/usr/bin/plutil"
lsof = "/usr/sbin/lsof"
apfsUtil = "/System/Library/Filesystems/apfs.fs/Contents/Resources/apfs.util"
chown = "/usr/sbin/chown"
env = "/usr/bin/env"
vifs = "/usr/sbin/vifs"
ed = "/bin/ed"
fdesetup = "/usr/bin/fdesetup"

-- | How long each further try to delete a volume waits, while the kernel
-- still holds it after its unmount.
deleteWaits :: [Int]
deleteWaits = [1000000, 2000000, 4000000]

-- | The line of synthetic.conf, and of a file of @synthetic.d@, that has
-- macOS make the folder of the store.
syntheticLine :: ByteString
syntheticLine = "nix"

folderMode, programMode, fileMode, secretMode :: FileMode
folderMode = 0o755
programMode = 0o755
fileMode = 0o644
secretMode = 0o600

-- | The random bytes of a volume's password, which is them in hex.
passwordBytes :: Int
passwordBytes = 32

bootScriptPath :: System -> FilePath
bootScriptPath system = systemSupport system </> "nova-nix-mount"

passwordPath :: System -> FilePath
passwordPath system = systemSupport system </> passwordName

-- | The boot job's script for a volume as it is.
scriptFor :: System -> Encryption -> Text -> ByteString
scriptFor system encryption = bootScript (systemNix system) password
  where
    password = if encryption == Plain then Nothing else Just (passwordPath system)

-- | Run a program, and fail with what it printed where it fails.
run :: System -> FilePath -> [String] -> ByteString -> ExceptT Text IO ByteString
run system program arguments input = do
  (status, printed) <- liftIO (systemRun system program arguments input)
  unless (status == ExitSuccess) $
    throwError (T.pack (unwords (program : arguments)) <> " failed: " <> T.strip (TE.decodeUtf8Lenient printed))
  pure printed

succeeds :: System -> FilePath -> [String] -> ExceptT Text IO Bool
succeeds system program arguments = (== ExitSuccess) . fst <$> liftIO (systemRun system program arguments BS.empty)

-- | A property list as JSON.
asJson :: System -> ByteString -> ExceptT Text IO ByteString
asJson system = run system plutil ["-convert", "json", "-o", "-", "-"]

-- | What diskutil says of a device, a UUID or a mount point, where it knows
-- one.
diskInfo :: System -> String -> ExceptT Text IO (Maybe DiskInfo)
diskInfo system named = do
  (status, printed) <- liftIO (systemRun system diskutil ["info", "-plist", named] BS.empty)
  if status /= ExitSuccess
    then pure Nothing
    else asJson system printed >>= maybe (throwError ("could not read what diskutil says of " <> T.pack named)) (pure . Just) . readDiskInfo

containerOfRoot :: System -> ExceptT Text IO Text
containerOfRoot system =
  diskInfo system "/" >>= maybe (throwError "could not find the APFS container of /") pure . (>>= diskContainer)

-- ---------------------------------------------------------------------------
-- Looking
-- ---------------------------------------------------------------------------

-- | Who looks.  Root alone mounts a volume to see whose it is.
data Looker = AsUser | AsRoot
  deriving (Eq, Show)

lookVolume :: System -> Looker -> UserID -> IO (Either Text Facts)
lookVolume system looker owner = join <$> attempt (runExceptT (lookFacts system looker owner))

lookFacts :: System -> Looker -> UserID -> ExceptT Text IO Facts
lookFacts system looker owner = do
  let nix = systemNix system
  (fileVault, _) <- liftIO (systemRun system fdesetup ["isactive"] BS.empty)
  unless (fileVault `elem` [ExitSuccess, ExitFailure 1]) $
    throwError ("could not tell whether FileVault is on: " <> T.pack fdesetup <> " isactive failed")
  support <- isJust <$> liftIO (statusAt (systemSupport system))
  password <- isJust <$> liftIO (statusAt (passwordPath system))
  container <- containerOfRoot system
  listed <- run system diskutil ["apfs", "list", "-plist", T.unpack container] BS.empty >>= asJson system
  named <- maybe (throwError "could not read the volumes diskutil lists") (pure . mapMaybe labelled) (readVolumes listed)
  volumes <- for named $ \uuid -> do
    unless (isVolumeUuid uuid) $ throwError ("diskutil lists a volume with no UUID: " <> uuid)
    info <- diskInfo system (T.unpack uuid) >>= maybe (throwError ("the volume " <> uuid <> " went away")) pure
    unless (diskUuid info == uuid && diskName info == T.pack volumeLabel && diskContainer info == Just container) $
      throwError ("diskutil says two things of the volume " <> uuid)
    encryption <- maybe (throwError ("diskutil does not say whether the volume " <> uuid <> " is encrypted")) pure (diskEncryption info)
    held <- case (diskMountPoint info, looker) of
      (Just at, AsRoot) -> Just <$> heldAt system owner uuid at
      -- Where the user may not read the volume, root's look decides.
      (Just at, AsUser) ->
        ExceptT $
          tryJust (guard . isPermissionError) (runExceptT (heldAt system owner uuid at))
            >>= either (const (pure (Right Nothing))) (pure . fmap Just)
      -- An encrypted volume cannot be mounted without its password.
      (Nothing, AsRoot) | encryption == Plain || password -> Just <$> lookUnmounted system owner uuid
      (Nothing, _) -> pure Nothing
    pure (Volume uuid (diskMountPoint info) encryption held)
  status <- liftIO (statusAt nix)
  apart <- case fmap kindOf status of
    Just TreeDirectory -> liftIO $ do
      (_, device) <- systemStat system nix
      (_, above) <- systemStat system (takeDirectory nix)
      pure (device /= above)
    _ -> pure False
  other <-
    if not apart
      then pure Nothing
      else do
        mounted <- diskInfo system nix
        if any ((`elem` named) . diskUuid) mounted
          then pure Nothing
          else do
            whose <- liftIO (whoseAt system owner nix)
            -- A filesystem that diskutil does not know has no ownership to turn
            -- on.
            pure (Just (Held (maybe True diskOwnership mounted) whose False False))
  fstab <- maybe [] (fstabLines nix) <$> liftIO (contents (systemFstab system))
  gone <- filterM (fmap isNothing . diskInfo system . T.unpack) [uuid | Just uuid <- map lineUuid fstab, uuid `notElem` named]
  boot <- lookBoot system [(volumeUuid volume, volumeEncryption volume) | volume <- volumes]
  conf <- maybe [] BC.lines <$> liftIO (contents (systemSyntheticConf system))
  file <- liftIO (statusAt (systemSyntheticFile system))
  everyUser <- case looker of
    AsRoot -> liftIO (traverse statusAt (systemEveryUser system))
    AsUser -> pure []
  pure
    Facts
      { factNix = case fmap kindOf status of
          _ | any (BS.isPrefixOf (syntheticLine <> "\t")) conf -> NixIsLink
          Nothing -> NoNix
          Just TreeDirectory -> NixIsFolder
          Just _ -> NixIsLink,
        factSyntheticLine = syntheticLine `elem` conf,
        factSyntheticFile = isJust file,
        factVolumes = volumes,
        factOther = other,
        factFstab = fstab,
        factGone = gone,
        factBoot = boot,
        factFileVault = fileVault == ExitSuccess,
        factSupport = support,
        factPassword = password,
        factEveryUser = any isJust everyUser
      }
  where
    labelled (name, uuid) = if name == T.pack volumeLabel then Just uuid else Nothing

contents :: FilePath -> IO (Maybe ByteString)
contents path = do
  there <- Dir.doesFileExist path
  if there then Just <$> BS.readFile path else pure Nothing

-- | Whose the root of the filesystem mounted at a folder says it is.  Its
-- names are read where it is root's, which anyone may list.
whoseAt :: System -> UserID -> FilePath -> IO Whose
whoseAt system owner at = do
  folder <- ownerOf at
  held <-
    if folder == 0
      then do
        names <- Dir.listDirectory at
        for names $ \name -> (,) name . fromIntegral <$> ownerOf (at </> name)
      else pure []
  pure (whoseRoot (fromIntegral owner) (fromIntegral folder) held)
  where
    ownerOf = fmap fst . systemStat system

-- | Whether the volume mounted at a folder has upstream Nix's database, where
-- upstream keeps it below the folder of the store.
keepsUpstream :: System -> FilePath -> IO Bool
keepsUpstream system at = case upstreamDatabasePath (nix </> "store") of
  Nothing -> pure False
  Just database -> isJust <$> statusAt (at </> makeRelative nix database)
  where
    nix = systemNix system

-- | What the volume with this UUID, mounted at a folder, says of whose it is.
-- diskutil is asked what is at the folder once that is read, so that a volume
-- mounted over this one fails the look instead of answering for it.
heldAt :: System -> UserID -> Text -> FilePath -> ExceptT Text IO Held
heldAt system owner uuid at = do
  whose <- liftIO (whoseAt system owner at)
  upstream <- liftIO (keepsUpstream system at)
  everyUser <- liftIO (or <$> traverse (fmap isJust . statusAt . (at </>) . makeRelative "/nix") [posixDaemonRecord, posixDaemonFolder])
  diskInfo system at >>= \case
    -- Ownership is said of a mounted volume alone.
    Just mounted | diskUuid mounted == uuid -> pure (Held (diskOwnership mounted) whose upstream everyUser)
    _ -> throwError ("the volume " <> uuid <> " is not what is mounted at " <> T.pack at <> "; unmount what is there, then run this again")

-- | Mount a volume read-only on a private folder of root's to see whose it
-- is, and take both away again.  The folder is removed only as an empty one,
-- so that nothing in a volume still mounted there can go with it.
lookUnmounted :: System -> UserID -> Text -> ExceptT Text IO Held
lookUnmounted system owner uuid =
  ExceptT
    $ bracket
      (Temp.mkdtemp (systemLookParent system </> "nova-nix-look."))
      (\at -> Dir.removeDirectory at `catch` \(_ :: IOException) -> systemSay system ("Left " <> T.pack at <> " in place."))
    $ \at -> runExceptT $ do
      mountVolume system uuid ["readOnly", "nobrowse", "-mountOptions", "owners"] at
      ExceptT $
        runExceptT (heldAt system owner uuid at)
          `finally` (unmount system uuid at >>= either (systemSay system) pure)

-- | Mount a volume at a folder with these options, unlocked first where it is
-- locked.
mountVolume :: System -> Text -> [String] -> FilePath -> ExceptT Text IO ()
mountVolume system uuid options at = do
  info <- diskInfo system (T.unpack uuid)
  when (any ((== Just Locked) . diskEncryption) info) $ do
    password <- liftIO (contents (passwordPath system)) >>= maybe (throwError (refusalText (PasswordMissing uuid))) pure
    let unlock = run system diskutil ["apfs", "unlockVolume", T.unpack uuid, "-nomount", "-stdinpassphrase"] password
    _ <- unlock `catchError` (throwError . (<> ("; its password is read from " <> T.pack (passwordPath system))))
    pure ()
  _ <- run system diskutil (["mount"] <> options <> ["-mountPoint", at, T.unpack uuid]) BS.empty
  pure ()

-- | A plain unmount.  One that is refused answers who holds the volume.
unmount :: System -> Text -> FilePath -> IO (Either Text ())
unmount system uuid at = do
  (status, printed) <- systemRun system diskutil ["unmount", T.unpack uuid] BS.empty
  if status == ExitSuccess
    then pure (Right ())
    else do
      (_, listed) <- systemRun system lsof ["-Fpcn", "+f", "--", at] BS.empty
      pure . Left $
        "could not unmount " <> T.pack at <> case holders listed of
          [] -> ": " <> T.strip (TE.decodeUtf8Lenient printed)
          names -> ", which is in use by " <> T.intercalate ", " names

-- | The boot job, given the volumes of the store.
lookBoot :: System -> [(Text, Encryption)] -> ExceptT Text IO Boot
lookBoot system volumes = do
  plist <- liftIO (contents (systemPlist system))
  script <- liftIO (contents (bootScriptPath system))
  loaded <- succeeds system launchctl ["print", "system/" <> bootLabel]
  let written = loaded && plist == Just (bootPlist (bootScriptPath system))
      current = find (\(uuid, encryption) -> written && script == Just (scriptFor system encryption uuid)) volumes
  pure (Boot (loaded || isJust plist || isJust script) (fst <$> current))

-- ---------------------------------------------------------------------------
-- Performing
-- ---------------------------------------------------------------------------

-- | Root's machine, for the user with this id.
volumeMachine :: System -> UserID -> Machine StorePart (Either Text Facts) Step
volumeMachine system owner =
  Machine
    { machineLook = \_ -> lookVolume system AsRoot owner,
      machineHold = pure (Right ()),
      machinePerform = \step -> join <$> attempt (runExceptT (perform system owner step)),
      machineLetGo = pure ()
    }

perform :: System -> UserID -> Step -> ExceptT Text IO ()
perform system owner = \case
  MakeNixFolder -> do
    conf <- liftIO (contents (systemSyntheticConf system))
    file <- liftIO (statusAt (systemSyntheticFile system))
    unless (any (elem syntheticLine . BC.lines) conf || isJust file) . liftIO $ do
      let folder = takeDirectory (systemSyntheticFile system)
      makeFolder folder
      -- Written beside the folder, so that macOS never reads a part of it.
      writeRootFile (takeDirectory folder) (systemSyntheticFile system) fileMode (syntheticLine <> "\n")
    -- Its exit status does not say whether it made the folder.
    _ <- succeeds system apfsUtil ["-t"]
    there <- liftIO (statusAt nix)
    unless (fmap kindOf there == Just TreeDirectory) $
      throwError ("macOS did not make " <> T.pack nix <> "; restart, then run this again")
  CreateVolume -> do
    facts <- looked
    unless (null (factVolumes facts)) $ throwError "a volume of the store is there already"
    container <- containerOfRoot system
    _ <- run system diskutil ["apfs", "addVolume", T.unpack container, volumeFilesystem, volumeLabel, "-nomount"] BS.empty
    pure ()
  RecordVolume -> do
    (facts, volume) <- theVolume
    editFstab system (factFstab facts) (Just (fstabLine nix (volumeUuid volume)))
  MountVolume -> do
    (facts, volume) <- theVolume
    unless (isNothing (factOther facts)) $ throwError (refusalText AnotherAtNix)
    unless (volumeMount volume == Just nix) $ do
      for_ (volumeMount volume) $ ExceptT . unmount system (volumeUuid volume)
      mountVolume system (volumeUuid volume) [] nix
    (_, whose) <- mounted
    when (whose == Unclaimed) $ do
      _ <- run system chown [show owner, nix] BS.empty
      (_, after) <- mounted
      unless (after == Theirs) $ throwError (T.pack nix <> " is still not yours")
  -- Under the lock, so that no other run puts another password in the file
  -- between this one's and the encryption that takes it.
  EncryptVolume -> locked $ do
    (volume, whose) <- mounted
    unless (whose == Theirs) $ throwError (T.pack nix <> " is not yours")
    when (volumeEncryption volume == Plain) $ do
      password <- liftIO (writePassword system)
      _ <- run system diskutil ["apfs", "encryptVolume", T.unpack (volumeUuid volume), "-user", "disk", "-stdinpassphrase"] password
      pure ()
  RemoveSupport -> locked $ do
    facts <- looked
    unless (null (factVolumes facts)) $ throwError "a volume of the store is there, so its password is kept"
    liftIO (removeTree (systemSupport system))
  StartAtBoot -> do
    (volume, whose) <- mounted
    unless (whose == Theirs) $ throwError (T.pack nix <> " is not yours")
    liftIO $ do
      makeFolder (systemSupport system)
      writeRootFile (systemSupport system) (bootScriptPath system) programMode (scriptFor system (volumeEncryption volume) (volumeUuid volume))
      writeRootFile (takeDirectory (systemPlist system)) (systemPlist system) fileMode (bootPlist (bootScriptPath system))
    stopJob
    _ <- run system launchctl ["bootstrap", "system", systemPlist system] BS.empty
    pure ()
  StopBootJob -> do
    stopJob
    liftIO $ do
      removeIfThere (systemPlist system)
      removeIfThere (bootScriptPath system)
  DeleteVolume uuid -> do
    facts <- looked
    either (throwError . refused) (const (pure ())) (removeSteps nix facts)
    volume <- case [volume | volume <- factVolumes facts, volumeUuid volume == uuid] of
      [volume] -> pure volume
      _ -> throwError ("the volume " <> uuid <> " is not there to delete")
    for_ (volumeMount volume) $ \at ->
      liftIO (unmount system uuid at) >>= \case
        Right () -> pure ()
        Left why -> do
          liftIO (systemSay system (why <> "; unmounting it by force."))
          _ <- run system diskutil ["unmount", "force", T.unpack uuid] BS.empty
          pure ()
    deleteVolume system deleteWaits uuid
  ForgetNixFolder -> liftIO $ do
    removeIfThere (systemSyntheticFile system)
    removeIfEmpty (takeDirectory (systemSyntheticFile system))
    let conf = systemSyntheticConf system
    found <- contents conf
    for_ found $ \bytes -> do
      let kept = BS.intercalate "\n" (filter (/= syntheticLine) (BC.split '\n' bytes))
      if BS.null kept
        then Dir.removeFile conf
        else unless (kept == bytes) $ writeRootFile (takeDirectory conf) conf fileMode kept
  ForgetVolume recorded -> do
    editFstab system recorded Nothing
    left <- liftIO (contents (systemFstab system))
    when (left == Just BS.empty) $ liftIO (Dir.removeFile (systemFstab system))
  where
    nix = systemNix system
    looked = lookFacts system AsRoot owner
    locked action = ExceptT (withFileLock (systemLock system) Exclusive (\_ -> runExceptT action))
    refused = T.intercalate "; " . map refusalText . toList
    -- The store's volume as a look just now has it, where nothing refuses it.
    theVolume = do
      facts <- looked
      -- What refuses a set up refuses it whether or not it encrypts.
      either (throwError . refused) (const (pure ())) (setUpSteps nix WhereFileVault facts)
      case factVolumes facts of
        [volume] -> pure (facts, volume)
        _ -> throwError "the volume of the store is not there"
    mounted =
      theVolume >>= \case
        (_, volume@(Volume _ (Just at) _ (Just held))) | at == nix -> pure (volume, heldWhose held)
        _ -> throwError ("the volume of the store is not mounted at " <> T.pack nix)
    stopJob = do
      loaded <- succeeds system launchctl ["print", "system/" <> bootLabel]
      when loaded $ do
        _ <- run system launchctl ["bootout", "system/" <> bootLabel] BS.empty
        pure ()

-- | Delete a volume, trying again while the kernel holds it.
deleteVolume :: System -> [Int] -> Text -> ExceptT Text IO ()
deleteVolume system waits uuid = do
  (status, printed) <- liftIO (systemRun system diskutil ["apfs", "deleteVolume", T.unpack uuid] BS.empty)
  unless (status == ExitSuccess) $ case waits of
    [] -> throwError ("could not delete the volume " <> uuid <> ": " <> T.strip (TE.decodeUtf8Lenient printed))
    wait : rest -> liftIO (systemPause system wait) >> deleteVolume system rest uuid

-- | Take lines out of fstab and add one, through vifs, which holds the file's
-- lock while its editor runs.  The editor is ed, which reads its commands
-- from its input and no startup file.  It opens no file that is not there.
editFstab :: System -> [ByteString] -> Maybe ByteString -> ExceptT Text IO ()
editFstab system dropped added = do
  let fstab = systemFstab system
  there <- liftIO (statusAt fstab)
  when (isNothing there) . liftIO $ writeRootFile (takeDirectory fstab) fstab fileMode BS.empty
  let dropping line = "g|^" <> BC.concatMap escaped line <> "$|d"
      adding line = ["$a", line, "."]
      escaped c = if c `elem` ("][\\.*^$|" :: String) then BC.pack ['\\', c] else BC.singleton c
  _ <- run system env ["EDITOR=" <> ed, vifs] (BC.unlines (map dropping dropped <> foldMap adding added <> ["w", "q"]))
  after <- maybe [] BC.lines <$> liftIO (contents fstab)
  unless (all (`elem` after) added && all (\line -> line `notElem` after || Just line == added) dropped) $
    throwError ("editing " <> T.pack fstab <> " did not change it as asked")

-- | Put the password of the volume that is to be encrypted on the disk, and
-- answer it.  One that is there and not empty is kept, since a run that was
-- cut short may have given it to diskutil.
writePassword :: System -> IO ByteString
writePassword system = do
  let support = systemSupport system
  makeFolder support
  there <- mfilter (not . BS.null) <$> contents (passwordPath system)
  password <- maybe (TE.encodeUtf8 . bytesToHexText <$> getRandomBytes passwordBytes) pure there
  writeRootFile support (passwordPath system) secretMode password
  -- The file's name, and the folder's where it is new, are to be on the disk
  -- before the volume needs them.
  for_ [support, takeDirectory support] flushFolder
  pure password

flushFolder :: FilePath -> IO ()
flushFolder folder = bracket (openFd folder ReadOnly defaultFileFlags) closeFd fileSynchronise

makeFolder :: FilePath -> IO ()
makeFolder folder = do
  Dir.createDirectoryIfMissing True folder
  Posix.setFileMode folder folderMode

removeIfThere :: FilePath -> IO ()
removeIfThere path = statusAt path >>= maybe (pure ()) (const (Dir.removeFile path))

removeIfEmpty :: FilePath -> IO ()
removeIfEmpty folder = do
  there <- Dir.doesDirectoryExist folder
  names <- if there then Dir.listDirectory folder else pure ["none"]
  when (null names) $ Dir.removeDirectory folder

-- | Put a file of root's in place whole, by a new one in a folder of the same
-- filesystem renamed over it.
writeRootFile :: FilePath -> FilePath -> FileMode -> ByteString -> IO ()
writeRootFile beside path mode bytes =
  renameOver (openBinaryTempFile beside (takeFileName path <> ".new")) (`Posix.setFileMode` mode) bytes path
