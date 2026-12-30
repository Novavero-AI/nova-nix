{-# LANGUAGE LambdaCase #-}

-- | What @daemon install@ and @daemon uninstall@ do macOS's way: the build
-- users through the directory's programs, the service through launchd, the
-- store's volume ("Nix.Cli.Self.Posix.Volume"), and access control lists and
-- flags through a node's descriptor.
--
-- Every program runs as the volume's steps run theirs ('systemRun').
module Nix.Cli.Daemon.Posix.Darwin
  ( darwinPlaces,
    darwinHost,
    readBuildUsers,
  )
where

import Control.Monad (unless, void, when)
import qualified Data.ByteString as BS
import Data.ByteString.Unsafe (unsafePackMallocCStringLen)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word32)
import Foreign.C.Error (throwErrnoIfMinus1, throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Nix.Cli.Daemon.Posix.Host (Host (..), Places (..), runProgram, systemAccounts, systemStartup)
import Nix.Cli.Daemon.Posix.InstallPlan (Platform (..), darwinPlist, darwinScript)
import Nix.Cli.Daemon.Posix.Plan (Account (..), Convention (..), ServiceFile (..), buildGroupName, buildUserId, buildUserName, buildUserNote, buildUserNumbers, macConvention)
import Nix.Cli.Exchange (darwinDaemonLabel, darwinDaemonPlist)
import Nix.Cli.Self.Plan (EncryptAsked (..), refusedWith)
import Nix.Cli.Self.Posix.Files (statusAt)
import qualified Nix.Cli.Self.Posix.Volume as Volume
import qualified Nix.Cli.Self.Posix.VolumePlan as Volumes
import Nix.Cli.Self.Run (Machine (..))
import Nix.Store.Path (StoreDir (..), defaultStoreDir)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import System.Posix.Internals (withFilePath)
import System.Posix.Types (Fd (..))
import Text.Read (readMaybe)

dscl, dseditgroup, launchctl :: FilePath
dscl = "/usr/bin/dscl"
dseditgroup = "/usr/sbin/dseditgroup"
launchctl = "/bin/launchctl"

-- | How long a removal waits between looks for a job launchd is unloading,
-- in microseconds, and how many looks it takes.
unloadPause, unloadLooks :: Int
unloadPause = 500000
unloadLooks = 120

-- | This machine, where it runs macOS.
darwinPlaces :: (Text -> IO ()) -> Places
darwinPlaces say =
  Places
    { placeNix = takeDirectory (unStoreDir defaultStoreDir),
      placeUnit = darwinDaemonPlist,
      placeSystemd = "/sbin/launchd",
      -- path_helper reads paths.d for every login shell, and the fish of
      -- Homebrew and of MacPorts read their own folders.
      placeStartup =
        systemStartup
          <> [ "/etc/paths.d/nova-nix",
               "/opt/homebrew/etc/fish/conf.d/nova-nix.fish",
               "/opt/local/etc/fish/conf.d/nova-nix.fish"
             ],
      placeRootUser = 0,
      placeRootGroup = 0,
      placeAccounts = systemAccounts,
      placeRoot = "/",
      placePrograms = folders,
      placeMounts = mountTable,
      placeUserOf = fromIntegral . Posix.fileOwner,
      placeRun = runProgram folders,
      placeHost = darwinHost (Volume.macSystem say)
    }
  where
    folders = ["/usr/bin", "/bin", "/usr/sbin", "/sbin"]

darwinHost :: Volume.System -> Host
darwinHost system =
  Host
    { hostConvention = macConvention,
      hostPlatform = \_ _ -> pure (Platform False False False [] []),
      -- A build runs through the helper only where it is sandboxed, which is
      -- off unless asked for.
      hostNeedsHelper = False,
      hostSystemNames = Volumes.systemFolders,
      hostStoreVolume = True,
      hostMakeNix = makeNix system,
      hostServiceFiles = \places program ->
        ServiceFile script programMode (darwinScript program)
          :| [ServiceFile (placeUnit places) fileMode (darwinPlist (T.pack darwinDaemonLabel) script (logFile places))],
      hostServicePaths = \places -> [script, placeUnit places, logFile places],
      hostServiceJudged = \places -> [script, placeUnit places],
      hostServiceRuns = const loaded,
      -- launchd reads the file each time it loads the job.
      hostServiceEnabled = \_ -> do
        disabled <- run [launchctl, "print-disabled", "system"]
        let off value = T.pack ("\"" <> darwinDaemonLabel <> "\" => " <> value)
        pure (not (any (\value -> off value `T.isInfixOf` disabled) ["disabled", "true"])),
      hostEnableService = \_ -> run_ [launchctl, "enable", job],
      hostStopService = const unload,
      hostStartService = \places -> unload >> run_ [launchctl, "bootstrap", "system", placeUnit places],
      hostLogText = T.pack . logFile,
      hostRemoveService = \places -> do
        unload
        for_ (hostServicePaths (darwinHost system) places) $ \file ->
          statusAt file >>= \there -> when (isJust there) $ Posix.removeLink file,
      -- launchd starts a job again as it loaded it, so one that is loaded is
      -- unloaded first to take up what was written.
      hostStartText = \_ -> do
        running <- loaded
        let start = "launchctl bootstrap system " <> darwinDaemonPlist
        pure . T.pack $
          if running
            then "The daemon is loaded already; restart it with: launchctl bootout " <> job <> " and then: " <> start
            else "Start the daemon with: " <> start,
      hostBuildUsers = \_ -> readBuildUsers macConvention <$> run [dscl, ".", "-readall", "/Users", "UniqueID", "PrimaryGroupID", "RealName"],
      hostMakeGroup = \_ -> privately [dseditgroup, "-o", "create", "-r", "nova-nix build users", "-i", show (conventionGroupId macConvention), group],
      hostRemoveGroup = \_ -> privately [dseditgroup, "-o", "delete", group],
      -- The note goes first, by which an unfinished account is known, and the
      -- id last, so that an account that has one is whole.
      hostMakeUser = \places number -> do
        for_
          [ ("RealName", T.unpack (buildUserNote number)),
            ("IsHidden", "1"),
            ("NFSHomeDirectory", "/var/empty"),
            ("UserShell", "/sbin/nologin"),
            ("PrimaryGroupID", show (conventionGroupId macConvention)),
            ("UniqueID", show (buildUserId macConvention number))
          ]
          $ \(key, value) -> privately [dscl, ".", "-create", record number, key, value]
        hostJoinGroup (darwinHost system) places number,
      hostJoinGroup = \_ number -> privately [dseditgroup, "-o", "edit", "-t", "user", "-a", userName number, group],
      -- A user that macOS will not let go is left, and said, so that the rest
      -- is still removed.
      hostRemoveUser = \_ number ->
        attempted [dscl, ".", "-delete", record number] >>= \case
          Right () -> pure ()
          Left why
            | refusedForPrivacy why -> Volume.systemSay system ("Left the user " <> buildUserName macConvention number <> " in place: " <> privacyText)
            | otherwise -> failed why,
      hostHasAttributes = \_ fd _ -> aclOn fd,
      -- An access control list goes whatever else a node keeps, and its
      -- extended attributes stay.
      hostStripAttributes = \_ fd _ -> clearAcl fd,
      hostAclAllows = aclAllows,
      hostClearFlags = clearFlags
    }
  where
    group = T.unpack buildGroupName
    userName = T.unpack . buildUserName macConvention
    record number = "/Users/" <> userName number
    script = Volume.systemSupport system </> "nova-nix-daemon"
    logFile places = placeRoot places </> "var/log/nova-nix-daemon.log"
    job = "system/" <> darwinDaemonLabel
    programMode = 0o755
    fileMode = 0o644

    answered = \case
      [] -> pure (ExitFailure 1, BS.empty)
      program : arguments -> Volume.systemRun system program arguments BS.empty
    said command printed = T.unwords (map T.pack command) <> " failed: " <> T.strip (TE.decodeUtf8Lenient printed)
    failed = ioError . userError . T.unpack
    run command =
      answered command >>= \case
        (ExitSuccess, printed) -> pure (TE.decodeUtf8Lenient printed)
        (_, printed) -> failed (said command printed)
    run_ = void . run
    attempted command =
      answered command >>= \(status, printed) ->
        pure (if status == ExitSuccess then Right () else Left (said command printed))
    privately command =
      attempted command >>= \case
        Right () -> pure ()
        Left why -> failed (if refusedForPrivacy why then why <> "; " <> privacyText else why)
    -- eDSPermissionError, which macOS's privacy settings answer.
    refusedForPrivacy = T.isInfixOf "-14120"
    privacyText = "macOS's privacy settings refused the change, as they do over SSH; run this in Terminal on the machine itself"
    loaded = (== ExitSuccess) . fst <$> answered [launchctl, "print", job]
    unload = do
      running <- loaded
      when running $ do
        -- bootout answers before launchd has unloaded the job, and may answer
        -- a failure while the job goes, so the wait decides.
        _ <- answered [launchctl, "bootout", job]
        waitUnloaded unloadLooks
    waitUnloaded looks = do
      still <- loaded
      when still $ do
        unless (looks > 0) $ failed (T.pack darwinDaemonLabel <> " is still loaded")
        Volume.systemPause system unloadPause
        waitUnloaded (looks - 1)

-- | The steps that set the store's volume up, for the user with this id where
-- a volume of theirs is there, and for root otherwise: a volume that holds
-- root's store is root's, and one with nothing of anyone's is made root's.
makeNix :: Volume.System -> EncryptAsked -> Word32 -> IO (Either Text [(Text, IO (Either Text ()))])
makeNix given asked owner =
  look (fromIntegral owner) >>= \case
    Right facts
      | not (any theirs (map Volumes.volumeHeld (Volumes.factVolumes facts) <> [Volumes.factOther facts])) ->
          look 0 >>= planned 0
    looked -> planned (fromIntegral owner) looked
  where
    -- An install for every user is what this makes, so its marks refuse
    -- nothing.
    system = given {Volume.systemEveryUser = []}
    look = Volume.lookVolume system Volume.AsRoot
    theirs = (== Just Volumes.Theirs) . fmap Volumes.heldWhose
    planned user looked = pure $ do
      facts <- looked
      steps <- either (Left . refusedWith Volumes.refusalText) Right (Volumes.setUpSteps (Volume.systemNix system) asked facts)
      pure [(described user step, machinePerform (Volume.volumeMachine system user) step) | step <- steps]
    -- The volume becomes the account's that the steps are done for.
    described user = \case
      Volumes.MountVolume -> "mount the volume at /nix and give it to " <> if user == 0 then "root" else "the user with id " <> T.pack (show user)
      step -> Volumes.describeStep step

-- | The build users in what @dscl -readall@ prints of the users' ids, groups
-- and real names, and the numbers of those left unfinished: with the note, no
-- id or group that is another's, and one of the two missing.  An account that
-- lacks one and is not so is given an id no account has, so that it is
-- another's.
readBuildUsers :: Convention -> Text -> ([(Word32, Account)], [Word32])
readBuildUsers convention printed =
  ( [(number, account) | (number, Right account) <- found],
    [number | (number, Left ()) <- found]
  )
  where
    found = mapMaybe held buildUserNumbers
    held number = (,) number . judged number <$> Map.lookup (buildUserName convention number) records
    judged number fields
      | note == buildUserNote number,
        maybe True (== buildUserId convention number) user,
        maybe True (== conventionGroupId convention) group,
        isNothing user || isNothing group =
          Left ()
      | otherwise = Right (Account (fromMaybe noId user) (fromMaybe noId group) note)
      where
        note = fromMaybe "" (Map.lookup "RealName" fields)
        user = Map.lookup "UniqueID" fields >>= readMaybe . T.unpack
        group = Map.lookup "PrimaryGroupID" fields >>= readMaybe . T.unpack
    noId = maxBound
    records = Map.fromList (mapMaybe (named . attributes) (blocks (T.lines printed)))
    -- A record is named by the first of its names.
    named fields = case T.words <$> Map.lookup "RecordName" fields of
      Just (name : _) -> Just (name, fields)
      _ -> Nothing
    blocks text = case break (== "-") text of
      (block, []) -> [block]
      (block, _ : rest) -> block : blocks rest
    -- A value with a space is on the line after its key, indented.
    attributes = \case
      line : rest
        | (key, value) <- T.breakOn ":" line,
          not (T.null value) ->
            let (more, after) = span (" " `T.isPrefixOf`) rest
             in Map.insert key (T.strip (T.unwords (T.drop 1 value : more))) (attributes after)
        | otherwise -> attributes rest
      [] -> Map.empty

-- | The mount points, each with its file system.  One of macFUSE's, or one an
-- account other than root made, is a @fuse@.
mountTable :: IO [(FilePath, Text)]
mountTable =
  alloca $ \out -> alloca $ \size -> do
    throwErrnoIfMinus1_ "getfsstat" (c_nn_mounts out size)
    buffer <- peek out
    filled <- peek size
    -- The bytes are freed with the string.
    bytes <- unsafePackMallocCStringLen (buffer, fromIntegral filled)
    pure (entries (map TE.decodeUtf8Lenient (BS.split 0 bytes)))
  where
    entries = \case
      point : filesystem : user : rest ->
        (T.unpack point, if user /= "0" || filesystem `elem` ["macfuse", "osxfuse"] then "fuse" else filesystem) : entries rest
      _ -> []

aclOn :: Fd -> IO Bool
aclOn (Fd fd) = (== 1) <$> throwErrnoIfMinus1 "acl_get_fd_np" (c_nn_acl_has fd)

aclAllows :: FilePath -> IO Bool
aclAllows path = (== 1) <$> throwErrnoIfMinus1 "acl_get_link_np" (withFilePath path c_nn_acl_allows)

clearFlags :: Fd -> IO ()
clearFlags (Fd fd) = throwErrnoIfMinus1_ "fchflags" (c_nn_flags_clear fd)

clearAcl :: Fd -> IO ()
clearAcl (Fd fd) = throwErrnoIfMinus1_ "acl_set_fd_np" (c_nn_acl_clear fd)

foreign import ccall unsafe "nn_darwinhost.h nn_acl_has"
  c_nn_acl_has :: CInt -> IO CInt

foreign import ccall unsafe "nn_darwinhost.h nn_acl_clear"
  c_nn_acl_clear :: CInt -> IO CInt

foreign import ccall unsafe "nn_darwinhost.h nn_acl_allows"
  c_nn_acl_allows :: CString -> IO CInt

foreign import ccall unsafe "nn_darwinhost.h nn_flags_clear"
  c_nn_flags_clear :: CInt -> IO CInt

foreign import ccall unsafe "nn_darwinhost.h nn_mounts"
  c_nn_mounts :: Ptr CString -> Ptr CSize -> IO CInt
