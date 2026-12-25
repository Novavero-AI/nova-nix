{-# LANGUAGE CPP #-}
{-# LANGUAGE TupleSections #-}

-- | The devices a build in a container opens, and the access it needs to
-- them.  A program a build runs opens the null device by the name @NUL@
-- (nova-pkgs' bash does for @\/dev\/null@, and so do git and a configure
-- script), and asks the mount point manager for a path's drive letter
-- with @GetFinalPathNameByHandleW@ (a GHC program's @getExecutablePath@,
-- git's working-directory lookup, Rust's @canonicalize@ and the C++
-- library's @weakly_canonical@ do).  The container of a build is less
-- privileged, so it holds the group ALL RESTRICTED APPLICATION PACKAGES
-- (@S-1-15-2-2@) and the capability 'storeCapability' and no other
-- application package group, and it opens a device only where the device's
-- access list grants the group or the capability.
--
-- The lists of Windows 11 build 26300 grant the group that access, which
-- Windows sets up as it starts; those of Windows Server 2025, build 26100,
-- grant it none, and a container on it can open neither device.  Each
-- device's access list is rebuilt at every boot, and only SYSTEM and
-- administrators may change it.  The service @nova-nix-devices@, which
-- @nova-nix daemon install@ registers and which runs as SYSTEM, gives the
-- capability the access, as one entry more in each list, which the list
-- keeps until the machine restarts: the daemon starts it as it starts, and
-- before a build in a container that finds a device lacking the access
-- ('ensureDevices').  Where the lists already grant it, which those of
-- Windows 11 build 26300 do, the service changes nothing, and the build
-- starts without it.
--
-- A build in a container is refused, as a value with a message that names
-- the service, where the access is still missing once the service has run:
-- a container that cannot open @NUL@ fails a build in ways that do not name
-- it.
module Nix.Builder.Devices
  ( -- * The devices
    Device (..),
    allDevices,
    deviceNtName,
    deviceMask,

    -- * What an access list grants
    grantsAccess,
    holdsCapabilityEntry,
    readDeviceAccess,

    -- * Giving and taking the access
    DeviceFailure (..),
    grantDevices,
    revokeDevices,
    deviceStepText,

    -- * The service
    devicesServiceName,
    DevicesRun (..),
    runDevicesService,
    devicesRunSeconds,
    exitText,

    -- * Before a build in a container
    Ports (..),
    systemPorts,
    ensureDevicesWith,
    ensureDevices,
    refusalMessage,
  )
where

import Data.Bits (shiftR, (.&.), (.|.))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Nix.Store.Access (AclEntry (..), DirSecurity (..), allRestrictedPackages, entryMayName, storeCapability)
#if defined(mingw32_HOST_OS)
import qualified Data.ByteString as BS
import Foreign.C.String (CString, CWString, peekCString, withCWString)
import Foreign.C.Types (CUInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (maybePeek)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Nix.Store.Access (parseSecurityDescriptor)
#endif

-- ---------------------------------------------------------------------------
-- The devices
-- ---------------------------------------------------------------------------

-- | A device a build in a container opens, in the order of the table of
-- @cbits\/nn_devices.c@, which gives each its number.
data Device
  = -- | The null device, which a program opens as @NUL@.
    NullDevice
  | -- | The mount point manager, which turns a handle into the path with
    -- its drive letter.
    MountPointManager
  deriving (Eq, Show, Enum, Bounded)

-- | The devices, in the order of the table.
allDevices :: [Device]
allDevices = [minBound .. maxBound]

-- | The name a device is opened by, its NT name, which no DOS device link
-- stands in for.
deviceNtName :: Device -> Text
deviceNtName NullDevice = "\\Device\\Null"
deviceNtName MountPointManager = "\\Device\\MountPointManager"

-- | The access a container needs to the device, as the mask its entry holds:
-- the access the lists of Windows 11 build 26300 grant ALL RESTRICTED
-- APPLICATION PACKAGES there.
-- The null device is opened to read and to write
-- (@FILE_GENERIC_READ | FILE_GENERIC_WRITE | FILE_GENERIC_EXECUTE@), and
-- the mount point manager to execute a device control
-- (@FILE_GENERIC_EXECUTE@).
deviceMask :: Device -> Word32
deviceMask NullDevice = 0x001201bf
deviceMask MountPointManager = 0x001200a0

-- ---------------------------------------------------------------------------
-- What an access list grants
-- ---------------------------------------------------------------------------

-- | Whether a device's access list grants a container of a build every right
-- of the mask.  A null list grants every account everything.  Otherwise the
-- rights are the union of the plain allow entries that name ALL RESTRICTED
-- APPLICATION PACKAGES or 'storeCapability', and none is granted where an
-- entry that is not a plain allow entry may name either, as a deny entry
-- does, since the rights it takes depend on the order of the entries.  An
-- inherit-only entry applies to no device and is passed over.  The C of
-- @cbits\/nn_devices.c@ makes the same decision over the list the system
-- holds, and differs only for an entry of a type whose layout it does not
-- read, which it counts as naming either, as here an entry of an unknown
-- type is.
grantsAccess :: Word32 -> DirSecurity -> Bool
grantsAccess mask security = case dsDacl security of
  Nothing -> True
  Just entries -> covers 0 entries
  where
    covers granted [] = granted .&. mask == mask
    covers granted (entry : rest)
      | inheritOnly entry = covers granted rest
      | otherwise = case entry of
          AllowEntry _ rights sid
            | sid `elem` counted -> covers (granted .|. rights) rest
            | otherwise -> covers granted rest
          _
            | any (`entryMayName` entry) counted -> False
            | otherwise -> covers granted rest
    counted = [allRestrictedPackages, storeCapability]

-- | Whether the entry applies to the children of the object alone.
inheritOnly :: AclEntry -> Bool
inheritOnly entry = flagsOf entry .&. inheritOnlyFlag /= 0
  where
    flagsOf (AllowEntry flags _ _) = flags
    flagsOf (SpecialAllowEntry _ flags _ _ _) = flags
    flagsOf (OtherEntry flags _) = flags
    flagsOf (UnknownEntry _ flags) = flags

-- | @INHERIT_ONLY_ACE@ (winnt.h).
inheritOnlyFlag :: Word8
inheritOnlyFlag = 0x8

-- | Whether the access list holds an entry that names 'storeCapability',
-- which 'revokeDevices' takes off.  An entry of a type whose layout is not
-- read names no one.
holdsCapabilityEntry :: DirSecurity -> Bool
holdsCapabilityEntry security = maybe False (any names) (dsDacl security)
  where
    names entry = case entry of
      AllowEntry _ _ sid -> sid == storeCapability
      SpecialAllowEntry _ _ _ sid client -> storeCapability `elem` (sid : maybe [] pure client)
      OtherEntry _ sid -> sid == storeCapability
      UnknownEntry _ _ -> False

-- | The access list of a device, as the system holds it now, or why it could
-- not be read.  The right it is read with is the right to read the list,
-- which every account that may open the device holds.
readDeviceAccess :: Device -> IO (Either Text DirSecurity)

-- ---------------------------------------------------------------------------
-- Giving and taking the access
-- ---------------------------------------------------------------------------

-- | A change of the devices' access lists that failed: the Win32 error of the
-- step that failed, which is @ERROR_SERVICE_SPECIFIC_ERROR@ where the step
-- has none, and the step ('deviceStepText' says what it was).
data DeviceFailure = DeviceFailure
  { -- | The Win32 error.
    failureError :: !Word32,
    -- | The step and the device it was made for.
    failureStep :: !Word32
  }
  deriving (Eq, Show)

-- | Give 'storeCapability' the access to each device that its list does not
-- already grant a container: what the service @nova-nix-devices@ does.  The
-- process needs the right to change the devices' lists, which SYSTEM and
-- administrators hold.
grantDevices :: IO (Either DeviceFailure ())

-- | Take every entry for 'storeCapability' off each device's list, and
-- change no other entry.
revokeDevices :: IO (Either DeviceFailure ())

-- | What a step of 'grantDevices' and 'revokeDevices' was, as the step
-- number of a t'DeviceFailure' says it: the kind of step in its low byte,
-- and the device it was made for in the next, counted from 1, where it was
-- made for one.
deviceStepText :: Word32 -> Text
deviceStepText step = kind <> maybe "" (" of " <>) device
  where
    kind = fromMaybe "an unknown step" (lookup (step .&. byteMask) stepKinds)
    device = deviceNtName <$> lookup ((step `shiftR` byteBits) .&. byteMask) (zip [1 ..] allDevices)

-- | The kinds of step, which the low byte of a step number holds
-- (@cbits\/nn_devices.h@).
stepKinds :: [(Word32, Text)]
stepKinds =
  [ (1, "deriving the capability's SID"),
    (2, "looking up the native calls"),
    (3, "opening the device"),
    (4, "reading the access list"),
    (5, "rewriting the access list"),
    (6, "writing the access list")
  ]

-- | The bits a byte of a step number holds, and its mask.
byteBits :: Int
byteBits = 8

byteMask :: Word32
byteMask = 0xff

-- ---------------------------------------------------------------------------
-- The service
-- ---------------------------------------------------------------------------

-- | The name of the service that gives the access, which is also the name
-- of the command it runs (@nova-nix daemon grant-devices@).
devicesServiceName :: Text
devicesServiceName = "nova-nix-devices"

-- | What a start of the service came to.
data DevicesRun
  = -- | It started and stopped, with its exit code, and its service-specific
    -- exit code, which Windows reads only where the exit code is
    -- @ERROR_SERVICE_SPECIFIC_ERROR@.
    DevicesRan !Word32 !Word32
  | -- | It could not be started or waited for, and why.
    DevicesNotRun !Text
  deriving (Eq, Show)

-- | Start the service and wait for it to stop, which takes the time of
-- opening two devices.  The process needs the right to start the service and
-- read its status, which the daemon's account holds.
runDevicesService :: IO DevicesRun

-- | An exit code of the service in words: its Win32 error, and the step it
-- came from where the service names one.
exitText :: Word32 -> Word32 -> Text
exitText win32 specific
  | win32 == 0 = "0"
  | specific == 0 = T.pack (show win32)
  | otherwise = T.pack (show win32) <> ", " <> deviceStepText specific

-- ---------------------------------------------------------------------------
-- Before a build in a container
-- ---------------------------------------------------------------------------

-- | What ensuring the access reads and does, as functions, so that the
-- decision runs without a machine.
data Ports = Ports
  { -- | The devices whose list does not grant a container their access, or
    -- why a list could not be read.
    portLacking :: IO (Either Text [Device]),
    -- | A start of the service.
    portRunService :: IO DevicesRun
  }

-- | The machine's lists and the machine's service.
systemPorts :: Ports
systemPorts = Ports lackingDevices runDevicesService

-- | The devices whose lists the system holds do not grant a container their
-- access.
lackingDevices :: IO (Either Text [Device])
lackingDevices = do
  found <- traverse (\device -> fmap (device,) <$> readDeviceAccess device) allDevices
  pure (fmap (\lists -> [device | (device, security) <- lists, not (grantsAccess (deviceMask device) security)]) (sequence found))

-- | Make sure a container of a build can open the devices, or say why not:
-- where every list grants it the service is never started, and where one
-- does not it is started once and the lists are read again.  The refusal
-- names the service, its last exit code and @nova-nix daemon install@.
ensureDevicesWith :: Ports -> IO (Either Text ())
ensureDevicesWith ports = do
  before <- portLacking ports
  case before of
    Right [] -> pure (Right ())
    _ -> do
      ran <- portRunService ports
      after <- portLacking ports
      pure
        ( case after of
            Right [] -> Right ()
            _ -> Left (refusalMessage after ran)
        )

-- | 'ensureDevicesWith' for the machine.
ensureDevices :: IO (Either Text ())
ensureDevices = ensureDevicesWith systemPorts

-- | Why a build in a container is refused: what the lists lack, or why they
-- could not be read, and what the service came to.
refusalMessage :: Either Text [Device] -> DevicesRun -> Text
refusalMessage lacking ran = "the container of a build cannot open " <> missing <> ", which the service " <> devicesServiceName <> " gives it: " <> service <> "; nova-nix daemon install registers the service"
  where
    missing = case lacking of
      Right devices -> T.intercalate " and " (map deviceNtName devices)
      Left unread -> "the devices, whose access lists could not be read (" <> unread <> ")"
    service = case ran of
      DevicesRan 0 _ -> "it ran and exited with code 0, and the access is still not there"
      DevicesRan win32 specific -> "it last exited with code " <> exitText win32 specific
      DevicesNotRun cause -> "it could not be run: " <> cause

-- | How long, in seconds, 'runDevicesService' waits for the service to stop:
-- the time the Service Control Manager allows a service to start.  The daemon
-- answers no client before that wait has ended.
devicesRunSeconds :: Int
devicesRunSeconds = 30

#if defined(mingw32_HOST_OS)
-- | The number the table of @cbits\/nn_devices.c@ gives a device.
deviceNumber :: Device -> CUInt
deviceNumber NullDevice = 0
deviceNumber MountPointManager = 1

readDeviceAccess device = attempt startingBytes
  where
    attempt size = allocaBytes size $ \buffer -> alloca $ \neededOut -> alloca $ \stepOut -> do
      code <- c_read (deviceNumber device) buffer (fromIntegral size) neededOut stepOut
      needed <- fromIntegral <$> peek neededOut
      step <- peek stepOut
      let outcome
            | code == 0 = parsed <$> BS.packCStringLen (castPtr buffer, min needed size)
            | code == errorInsufficientBuffer && needed > size && needed <= descriptorLimitBytes = attempt needed
            | otherwise = pure (Left (unreadText device (fromIntegral code) (fromIntegral step)))
      outcome
    parsed bytes = maybe (Left (deviceNtName device <> "'s access list is not a security descriptor")) Right (parseSecurityDescriptor bytes)

-- | How many bytes the first read of a list has room for, which holds the
-- lists of the devices Windows ships, and the most it makes room for: an
-- access list is at most 65535 bytes.
startingBytes, descriptorLimitBytes :: Int
startingBytes = 1024
descriptorLimitBytes = 65536 + 64

-- | @ERROR_INSUFFICIENT_BUFFER@ (winerror.h).
errorInsufficientBuffer :: CULong
errorInsufficientBuffer = 122

-- | Why a list could not be read, given the device, the Win32 error and the
-- step.
unreadText :: Device -> Word32 -> Word32 -> Text
unreadText device win32 step = "error " <> T.pack (show win32) <> " " <> deviceStepText step <> " " <> deviceNtName device

grantDevices = changeDevices c_grant

revokeDevices = changeDevices c_revoke

-- | A change of every device's list, made by the call given.
changeDevices :: (Ptr CULong -> IO CULong) -> IO (Either DeviceFailure ())
changeDevices call = alloca $ \stepOut -> do
  code <- call stepOut
  step <- peek stepOut
  pure (if code == 0 then Right () else Left (DeviceFailure (fromIntegral code) (fromIntegral step)))

runDevicesService = withCWString (T.unpack devicesServiceName) $ \name -> alloca $ \win32Out -> alloca $ \specificOut -> alloca $ \failedOut -> do
  code <- c_run name (fromIntegral (devicesRunSeconds * millisecondsPerSecond)) win32Out specificOut failedOut
  if code == 0
    then DevicesRan <$> (fromIntegral <$> peek win32Out) <*> (fromIntegral <$> peek specificOut)
    else do
      call <- maybePeek peekCString =<< peek failedOut
      pure (DevicesNotRun (notRunText (fromIntegral code) (T.pack <$> call)))

-- | Milliseconds in a second, which the wait is given in.
millisecondsPerSecond :: Int
millisecondsPerSecond = 1000

-- | Why the service could not be run, given the Win32 error and the call
-- that failed.
notRunText :: Word32 -> Maybe Text -> Text
notRunText code call
  | code == errorServiceDoesNotExist = "it is not registered"
  | code == errorTimeout = "it did not stop within " <> T.pack (show devicesRunSeconds) <> " seconds"
  | otherwise = fromMaybe "a call" call <> " failed with error " <> T.pack (show code)

-- | The Win32 errors a start of the service answers that have a message of
-- their own: @ERROR_SERVICE_DOES_NOT_EXIST@ and @ERROR_TIMEOUT@
-- (winerror.h).
errorServiceDoesNotExist, errorTimeout :: Word32
errorServiceDoesNotExist = 1060
errorTimeout = 1460

foreign import ccall unsafe "nn_devices.h nn_devices_read"
  c_read :: CUInt -> Ptr a -> CULong -> Ptr CULong -> Ptr CULong -> IO CULong

foreign import ccall safe "nn_devices.h nn_devices_grant"
  c_grant :: Ptr CULong -> IO CULong

foreign import ccall safe "nn_devices.h nn_devices_revoke"
  c_revoke :: Ptr CULong -> IO CULong

foreign import ccall safe "nn_service_admin.h nn_service_run"
  c_run :: CWString -> CULong -> Ptr CULong -> Ptr CULong -> Ptr CString -> IO CULong
#else
readDeviceAccess _ = pure (Left noDevices)

grantDevices = pure (Left (DeviceFailure errorCallNotImplemented 0))

revokeDevices = pure (Left (DeviceFailure errorCallNotImplemented 0))

runDevicesService = pure (DevicesNotRun noDevices)

-- | Why a system with no Windows devices cannot read or change them.
noDevices :: Text
noDevices = "there are no Windows services on this system"

-- | @ERROR_CALL_NOT_IMPLEMENTED@ (winerror.h).
errorCallNotImplemented :: Word32
errorCallNotImplemented = 120
#endif
