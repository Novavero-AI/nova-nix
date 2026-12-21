-- | Tests of the access a build in a container has to the null device and
-- the mount point manager ("Nix.Builder.Devices"): what a device's access
-- list grants a container, which runs on every system over lists as Windows
-- 11 build 26300 and Windows Server 2025 hold them; the decision to start the service that
-- gives the access, over lists and a service that are stand-ins; and, on
-- Windows, that the C that reads and changes the lists agrees with that
-- Haskell, and that it changes a list as it says, which an administrator's
-- run of the suite checks over lists it sets and puts back as it found
-- them.
module Test.Devices
  ( testDevices,
    testDevicesIO,
    testDevicesElevatedIO,
    failureText,
    withDeviceAccess,
  )
where

import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Either (fromLeft, fromRight, isLeft)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word8)
import Foreign.C.String (CWString, peekCWString, withCWString)
import Foreign.C.Types (CInt (..), CUInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import Nix.Builder.Devices
  ( Device (..),
    DeviceFailure (..),
    DevicesRun (..),
    Ports (..),
    allDevices,
    deviceMask,
    deviceNtName,
    deviceStepText,
    devicesServiceName,
    ensureDevicesWith,
    exitText,
    grantDevices,
    grantsAccess,
    holdsCapabilityEntry,
    readDeviceAccess,
    refusalMessage,
    revokeDevices,
    systemPorts,
  )
import Nix.Store.Access
  ( AclEntry (..),
    DirSecurity (..),
    Sid,
    allRestrictedPackages,
    capabilitySid,
    parseSecurityDescriptor,
    sidBytes,
    sidFromText,
    sidText,
    storeCapability,
    storeCapabilityName,
  )
import Numeric (showHex)
import qualified System.Info as SI
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

-- | The accounts the lists of the devices name besides the two a container
-- holds: Everyone, restricted code, SYSTEM and Administrators, and an
-- account that is none of them.
data Bystanders = Bystanders
  { everyone :: !Sid,
    restrictedCode :: !Sid,
    system :: !Sid,
    administrators :: !Sid,
    stranger :: !Sid
  }

-- | The accounts of 'Bystanders', or 'Nothing' where one of their texts does
-- not read as a SID.
bystanders :: Maybe Bystanders
bystanders =
  Bystanders
    <$> sidFromText "S-1-1-0"
    <*> sidFromText "S-1-5-12"
    <*> sidFromText "S-1-5-18"
    <*> sidFromText "S-1-5-32-544"
    <*> sidFromText "S-1-5-21-1-2-3-1001"

-- | The accounts of 'Bystanders'.
bystanderSids :: Bystanders -> [Sid]
bystanderSids accounts = [everyone accounts, restrictedCode accounts, system accounts, administrators accounts, stranger accounts]

-- | A result built from the accounts, which fails where they cannot be had.
withBystanders :: (Bystanders -> TestResult) -> TestResult
withBystanders = maybe (Fail "a SID of the fixtures does not read") `flip` bystanders

-- | The rights an entry that grants everything holds.
fullControl :: Word32
fullControl = 0x001f01ff

-- | The access list of a device as Windows Server 2025 holds it, which has
-- no entry for a container: Everyone and restricted code, which a
-- container's token does not hold, SYSTEM and Administrators.
serverEntries :: Bystanders -> Device -> [AclEntry]
serverEntries accounts device =
  [ AllowEntry 0 (deviceMask device) (everyone accounts),
    AllowEntry 0 (restrictedRights device) (restrictedCode accounts),
    AllowEntry 0 fullControl (system accounts),
    AllowEntry 0 fullControl (administrators accounts)
  ]

-- | The rights Windows gives restricted code on a device: what the device
-- grants Everyone, less the right to write.
restrictedRights :: Device -> Word32
restrictedRights NullDevice = 0x001200a9
restrictedRights MountPointManager = 0x001200a0

-- | The same list as Windows 11 build 26300 holds it, with the entry that
-- grants ALL RESTRICTED APPLICATION PACKAGES the device's access.
windowsElevenEntries :: Bystanders -> Device -> [AclEntry]
windowsElevenEntries accounts device = serverEntries accounts device <> [AllowEntry 0 (deviceMask device) allRestrictedPackages]

-- | A list as the descriptor of a device holds it.
listed :: [AclEntry] -> DirSecurity
listed = DirSecurity Nothing . Just

-- ---------------------------------------------------------------------------
-- What a list grants, and the decision to start the service
-- ---------------------------------------------------------------------------

-- | Whether a list grants a container the access, which runs everywhere, and
-- the decision that starts the service the lists lack the access for.
testDevices :: IO [Bool]
testDevices = do
  putStrLn "builder/devices"
  sequence
    [ runTest "the table gives the null device the access to read and to write, and the mount point manager the access to execute, by their NT names" $
        assertEqual "names" ["\\Device\\Null", "\\Device\\MountPointManager"] (map deviceNtName allDevices)
          `andThen` assertEqual "masks" [0x001201bf, 0x001200a0] (map deviceMask allDevices),
      runTest "the capability the grant is for is nova-nix's store capability, which every build's container holds, and the group is ALL RESTRICTED APPLICATION PACKAGES" $
        assertEqual "the name" "novaNixStore" storeCapabilityName
          `andThen` assertEqual "the capability" (capabilitySid storeCapabilityName) storeCapability
          `andThen` assertEqual "the group" "S-1-15-2-2" (sidText allRestrictedPackages),
      runTest "the lists of Windows Server, which have no entry for ALL RESTRICTED APPLICATION PACKAGES, grant a container nothing, and the lists of Windows 11 build 26300 grant each device's access" $
        withBystanders $ \accounts ->
          assertEqual "Server" [False, False] [grantsAccess (deviceMask device) (listed (serverEntries accounts device)) | device <- allDevices]
            `andThen` assertEqual "Windows 11" [True, True] [grantsAccess (deviceMask device) (listed (windowsElevenEntries accounts device)) | device <- allDevices],
      runTest "an entry for nova-nix's store capability grants the access as one for ALL RESTRICTED APPLICATION PACKAGES does, and two that each hold part of it grant it together" $
        withBystanders $ \accounts ->
          let mask = deviceMask NullDevice
              lowBits = mask .&. 0x0000ffff
              highBits = mask .&. 0xffff0000
           in assertEqual "the capability" True (grantsAccess mask (listed (serverEntries accounts NullDevice <> [AllowEntry 0 mask storeCapability])))
                `andThen` assertEqual "half of it" False (grantsAccess mask (listed (serverEntries accounts NullDevice <> [AllowEntry 0 lowBits storeCapability])))
                `andThen` assertEqual "both halves, from the two accounts" True (grantsAccess mask (listed [AllowEntry 0 lowBits storeCapability, AllowEntry 0 highBits allRestrictedPackages]))
                `andThen` assertEqual "a right missing from both" False (grantsAccess mask (listed [AllowEntry 0 (lowBits .&. 0xfffffff0) storeCapability, AllowEntry 0 highBits allRestrictedPackages])),
      runTest "an entry for an account a container's token does not hold grants it nothing, whatever the rights" $
        withBystanders $ \accounts ->
          assertEqual "Everyone with full control" False (grantsAccess (deviceMask NullDevice) (listed [AllowEntry 0 fullControl (everyone accounts), AllowEntry 0 fullControl (stranger accounts)])),
      runTest "an entry that is not a plain allow and may name either account refuses the grant, a deny entry among them, wherever it stands, and one that names another account does not" $
        withBystanders $ \accounts ->
          let granting = [AllowEntry 0 (deviceMask NullDevice) allRestrictedPackages]
              refused entries = grantsAccess (deviceMask NullDevice) (listed entries)
           in assertEqual "a deny entry for the capability before" False (refused (OtherEntry 0 storeCapability : granting))
                `andThen` assertEqual "a deny entry for the group after" False (refused (granting <> [OtherEntry 0 allRestrictedPackages]))
                `andThen` assertEqual "a callback entry for the group" False (refused (SpecialAllowEntry 9 0 fullControl allRestrictedPackages Nothing : granting))
                `andThen` assertEqual "an entry of a type nova-nix cannot read" False (refused (UnknownEntry 0x11 0 : granting))
                `andThen` assertEqual "a deny entry for another account" True (refused (OtherEntry 0 (stranger accounts) : granting))
                `andThen` assertEqual "a callback entry for another account" True (refused (SpecialAllowEntry 9 0 fullControl (stranger accounts) Nothing : granting)),
      runTest "an inherit-only entry applies to no device: it grants nothing and refuses nothing" $
        let mask = deviceMask NullDevice
            inheritOnly = 0x08
         in assertEqual "an inherit-only grant" False (grantsAccess mask (listed [AllowEntry inheritOnly mask allRestrictedPackages]))
              `andThen` assertEqual "an inherit-only deny" True (grantsAccess mask (listed [OtherEntry inheritOnly allRestrictedPackages, AllowEntry 0 mask allRestrictedPackages])),
      runTest "a null list grants every account everything, and an empty list grants none" $
        assertEqual "null" True (grantsAccess (deviceMask NullDevice) (DirSecurity Nothing Nothing))
          `andThen` assertEqual "empty" False (grantsAccess (deviceMask NullDevice) (listed [])),
      runTest "a list holds an entry for the capability where an entry of any layout names it, and an entry of a type nova-nix cannot read names no one" $
        withBystanders $ \accounts ->
          assertEqual "none" False (holdsCapabilityEntry (listed (windowsElevenEntries accounts NullDevice)))
            `andThen` assertEqual "an allow entry" True (holdsCapabilityEntry (listed [AllowEntry 0 1 storeCapability]))
            `andThen` assertEqual "a deny entry" True (holdsCapabilityEntry (listed [OtherEntry 0 storeCapability]))
            `andThen` assertEqual "a callback entry" True (holdsCapabilityEntry (listed [SpecialAllowEntry 9 0 1 storeCapability Nothing]))
            `andThen` assertEqual "a compound entry's client" True (holdsCapabilityEntry (listed [SpecialAllowEntry 4 0 1 (stranger accounts) (Just storeCapability)]))
            `andThen` assertEqual "an unreadable entry" False (holdsCapabilityEntry (listed [UnknownEntry 0x11 0]))
            `andThen` assertEqual "a null list" False (holdsCapabilityEntry (DirSecurity Nothing Nothing)),
      runTestM "an entry for the capability with the device's mask, after entries for accounts that are not the two, grants the access that list lacked, whatever the entries are" $
        property $
          QC.forAll (QC.elements allDevices) $ \device -> QC.forAll (QC.listOf genBystander) $ \entries ->
            let mask = deviceMask device
             in not (grantsAccess mask (listed entries)) QC..&&. grantsAccess mask (listed (entries <> [AllowEntry 0 mask storeCapability])),
      runTestM "the rights of the two accounts are a union: the access is granted where the rights the capability and the group hold together cover it, and not where one right is missing from both" $
        property $
          QC.forAll (QC.elements allDevices) $ \device -> QC.forAll (QC.choose (0, maxBound)) $ \portion ->
            let mask = deviceMask device
                capabilityPart = mask .&. portion
                groupPart = mask .&. complement portion
                lowestRight = mask .&. negate mask
                without = complement lowestRight
             in grantsAccess mask (listed [AllowEntry 0 capabilityPart storeCapability, AllowEntry 0 groupPart allRestrictedPackages])
                  QC..&&. not (grantsAccess mask (listed [AllowEntry 0 (capabilityPart .&. without) storeCapability, AllowEntry 0 (groupPart .&. without) allRestrictedPackages])),
      runTestM "where every list grants the access the service is never started, and where one lacks it the service is started once and the lists are read again" ensuring,
      runTest "a refusal names the devices still lacking the access, the service, what it last exited with, and the command that registers it" $
        let message = refusalMessage (Right [MountPointManager]) (DevicesRan 5 0)
         in assertEqual "the device" True ("\\Device\\MountPointManager" `T.isInfixOf` message)
              `andThen` assertEqual "not the other" False ("\\Device\\Null" `T.isInfixOf` message)
              `andThen` assertEqual "the service" True (devicesServiceName `T.isInfixOf` message)
              `andThen` assertEqual "its exit code" True ("exited with code 5" `T.isInfixOf` message)
              `andThen` assertEqual "the command" True ("nova-nix daemon install" `T.isInfixOf` message),
      runTest "an exit code is said as the Win32 error, with the step of the service that failed where it names one" $
        assertEqual "success" "0" (exitText 0 0)
          `andThen` assertEqual "an error" "5" (exitText 5 0)
          `andThen` assertEqual "an error and the step" "1066, opening the device of \\Device\\MountPointManager" (exitText 1066 (stepOf 3 MountPointManager))
          `andThen` assertEqual "a step that is made for no device" "looking up the native calls" (deviceStepText 2)
          `andThen` assertEqual "a step that is not one" "an unknown step" (deviceStepText 0)
    ]

-- | An entry for an account that is neither of the two a container holds,
-- with any flags and rights, an allow entry or a deny entry.
genBystander :: QC.Gen AclEntry
genBystander = case bystanders of
  Nothing -> pure (UnknownEntry 0x11 0)
  Just accounts -> do
    account <- QC.elements (bystanderSids accounts)
    flags <- QC.elements [0, 0x02, 0x08, 0x0a]
    rights <- QC.choose (0, maxBound)
    QC.oneof [pure (AllowEntry flags rights account), pure (OtherEntry flags account)]

-- | The step number a failure of the kind given, made for the device given,
-- carries (@NN_DEVICES_STEP@ in @cbits\/nn_devices.h@).
stepOf :: Word32 -> Device -> Word32
stepOf kind device = kind .|. ((fromIntegral (fromEnum device) + 1) `shiftL` byteBits)

-- | The bits of a byte.
byteBits :: Int
byteBits = 8

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | What ensuring the access reads and starts, from a script: the answers
-- each read of the lists gives in turn, and what a start of the service
-- comes to, with how many times it was started.
ensuring :: IO TestResult
ensuring = do
  granted <- scripted [Right []] (DevicesRan 0 0)
  fixed <- scripted [Right [NullDevice], Right []] (DevicesRan 0 0)
  lacking <- scripted [Right [NullDevice, MountPointManager], Right [MountPointManager]] (DevicesRan 5 0)
  absent <- scripted [Right [NullDevice], Right [NullDevice]] (DevicesNotRun "it is not registered")
  unread <- scripted [Left "denied", Left "denied"] (DevicesRan 0 0)
  silent <- scripted [Right [NullDevice], Right [NullDevice]] (DevicesRan 0 0)
  let said (answer, _) = fromLeft "" answer
      starts (_, count) = count
  pure $
    assertEqual "granted: the answer" (Right ()) (fst granted)
      `andThen` assertEqual "granted: the service is not started" 0 (starts granted)
      `andThen` assertEqual "fixed by the service: the answer" (Right ()) (fst fixed)
      `andThen` assertEqual "fixed by the service: started once" 1 (starts fixed)
      `andThen` assertEqual "still lacking: refused" True (isLeft (fst lacking))
      `andThen` assertEqual "still lacking: started once" 1 (starts lacking)
      `andThen` assertEqual "still lacking: the device that is, the exit code and the service" True (all (`T.isInfixOf` said lacking) ["\\Device\\MountPointManager", "exited with code 5", devicesServiceName, "nova-nix daemon install"])
      `andThen` assertEqual "still lacking: not the device that was fixed" False ("\\Device\\Null" `T.isInfixOf` said lacking)
      `andThen` assertEqual "not registered: said" True ("it could not be run: it is not registered" `T.isInfixOf` said absent)
      `andThen` assertEqual "not registered: started once" 1 (starts absent)
      `andThen` assertEqual "unread lists: said" True ("could not be read (denied)" `T.isInfixOf` said unread)
      `andThen` assertEqual "unread lists: started once" 1 (starts unread)
      `andThen` assertEqual "a service that exited 0 and gave nothing: said" True ("ran and exited with code 0" `T.isInfixOf` said silent)

-- | The lists and the service of a script: each read of the lists answers
-- the next of the answers, and a read after the last is an unread list; the
-- start of the service answers what it is given.  What the decision answered
-- and how many times it started the service.
scripted :: [Either Text [Device]] -> DevicesRun -> IO (Either Text (), Int)
scripted answers ran = do
  remaining <- newIORef answers
  started <- newIORef (0 :: Int)
  let next = atomicModifyIORef' remaining popped
      popped [] = ([], Left "no answer is left")
      popped (answer : rest) = (rest, answer)
      ports =
        Ports
          { portLacking = next,
            portRunService = atomicModifyIORef' started (\count -> (count + 1, ran))
          }
  outcome <- ensureDevicesWith ports
  (,) outcome <$> readIORef started

-- ---------------------------------------------------------------------------
-- The C and the Haskell agree
-- ---------------------------------------------------------------------------

-- | An entry of a list the C reads: its type, flags, rights and account.
data Spec = Spec !Word8 !Word8 !Word32 !Sid
  deriving (Show)

-- | The types of entry both the Haskell and the C read the account of: the
-- allow, deny, audit and alarm entries, and the callback entries of the
-- same four.
readableTypes :: [Word8]
readableTypes = [0, 1, 2, 3, 9, 0x0a, 0x0d, 0x0e]

-- | The types of entry that have a callback's data after the account.
callbackTypes :: [Word8]
callbackTypes = [9, 0x0a, 0x0d, 0x0e]

-- | An entry of a list: any readable type, flags that pass inheritance or
-- not or apply to the children alone, rights that grant a device's access
-- or part of it or none, and any of the accounts a list holds or the two a
-- container holds.
genSpec :: QC.Gen Spec
genSpec = do
  kind <- QC.elements readableTypes
  flags <- QC.elements [0, 0x02, 0x08, 0x0a]
  rights <- QC.elements [0, 0x00100000, 0x00120089, 0x001200a0, 0x001201bf, 0x001f01ff]
  account <- QC.elements (maybe [] bystanderSids bystanders <> [storeCapability, allRestrictedPackages])
  pure (Spec kind flags rights account)

-- | Little-endian bytes of a 16-bit and a 32-bit number.
le16 :: Int -> ByteString
le16 number = BS.pack [fromIntegral number, fromIntegral (number `shiftR` byteBits)]

le32 :: Word32 -> ByteString
le32 number = BS.pack [fromIntegral (number `shiftR` shiftBits) | shiftBits <- [0, 8, 16, 24]]

-- | The bytes of an entry as the system lays it out: its header, the
-- rights, the account and, for a callback type, four bytes of the callback's
-- data.
specBytes :: Spec -> ByteString
specBytes (Spec kind flags rights account) = BS.pack [kind, flags] <> le16 (BS.length body + entryHeaderBytes) <> body
  where
    body = le32 rights <> sidBytes account <> (if kind `elem` callbackTypes then BS.replicate callbackDataBytes 0 else BS.empty)

-- | The size of an entry's header, and of the callback data a callback entry
-- here carries.
entryHeaderBytes, callbackDataBytes :: Int
entryHeaderBytes = 4
callbackDataBytes = 4

-- | The bytes of an access list of the entries, whose revision allows every
-- type of entry.
aclBytes :: [ByteString] -> ByteString
aclBytes entries = BS.pack [aclRevisionDs, 0] <> le16 (aclHeaderBytes + BS.length body) <> le16 (length entries) <> le16 0 <> body
  where
    body = BS.concat entries

-- | The revision of an access list that allows every type of entry, and the
-- size of the header of an access list.
aclRevisionDs :: Word8
aclRevisionDs = 4

aclHeaderBytes :: Int
aclHeaderBytes = 8

-- | A self-relative security descriptor that holds the list alone, as a
-- device's does: its header, whose control says a list is present and the
-- descriptor is self-relative, and the list at the end of the header.
descriptorOf :: ByteString -> ByteString
descriptorOf acl = BS.pack [descriptorRevision, 0] <> le16 selfRelativeWithDacl <> le32 0 <> le32 0 <> le32 0 <> le32 (fromIntegral descriptorHeaderBytes) <> acl

-- | The revision of a security descriptor, its control bits for a present
-- list in a self-relative descriptor (@SE_DACL_PRESENT@ and
-- @SE_SELF_RELATIVE@), and the size of its header.
descriptorRevision :: Word8
descriptorRevision = 1

selfRelativeWithDacl :: Int
selfRelativeWithDacl = 0x8004

descriptorHeaderBytes :: Int
descriptorHeaderBytes = 20

-- | What the C decides of a list: the Win32 error it answers, or whether it
-- grants a container the rights of the mask.  A list of no bytes is a null
-- one.
decisionOf :: ByteString -> Word32 -> IO (Either CULong Bool)
decisionOf acl mask = BSU.unsafeUseAsCStringLen acl $ \(pointer, size) -> alloca $ \grantsOut -> do
  code <- c_decision (castPtr pointer) (fromIntegral size) (fromIntegral mask) grantsOut
  grants <- peek grantsOut
  pure (if code == 0 then Right (grants /= 0) else Left code)

-- | Whether the C and the Haskell decide alike over a list of entries, for
-- the mask of each device.
agree :: [Spec] -> IO QC.Property
agree specs = do
  let acl = aclBytes (map specBytes specs)
  decisions <- traverse (decisionOf acl . deviceMask) allDevices
  pure $ case parseSecurityDescriptor (descriptorOf acl) of
    Nothing -> QC.counterexample "the descriptor does not parse" False
    Just security -> QC.counterexample (show (specs, decisions)) (decisions == [Right (grantsAccess (deviceMask device) security) | device <- allDevices])

-- | The C's decision, the table and the capability agree with the Haskell,
-- over generated lists, the lists the machine holds, and lists of
-- layouts the C counts as naming either account.  Windows only.
testDevicesIO :: IO [Bool]
testDevicesIO = do
  putStrLn "builder/devices-windows"
  if SI.os /= "mingw32"
    then [] <$ putStrLn "  SKIP  Windows only"
    else
      sequence
        [ runTestM "the table the C holds gives each device the Haskell's NT name and mask, and the NT names are what the DOS names NUL and MountPointManager are links to" $ do
            table <- traverse tableOf allDevices
            targets <- traverse targetOf ["NUL", "MountPointManager"]
            pure $
              assertEqual "the table" [Right (deviceMask device, deviceNtName device) | device <- allDevices] table
                `andThen` assertEqual "the links" [Right (deviceNtName device) | device <- allDevices] targets,
          runTestM "the SID the C derives from the capability's name is nova-nix's store capability" $
            assertEqual "the bytes" (Right (sidBytes storeCapability)) <$> capabilityBytes,
          runTestM "the C and the Haskell decide alike whether a list grants a container each device's access, over generated lists" $
            property (QC.forAll (QC.resize 7 (QC.listOf genSpec)) (QC.ioProperty . agree)),
          runTestM "a null list grants, and a list of entries of a layout the C does not read counts as one that names either account, where the Haskell reads their accounts" $ do
            nulled <- decisionOf BS.empty (deviceMask NullDevice)
            let grantEntry = specBytes (Spec 0 0 (deviceMask NullDevice) allRestrictedPackages)
                other = fromMaybe allRestrictedPackages (sidFromText "S-1-5-21-1-2-3-1001")
                objectEntry = BS.pack [5, 0] <> le16 (entryHeaderBytes + 4 + 4 + BS.length (sidBytes other)) <> le32 (deviceMask NullDevice) <> le32 0 <> sidBytes other
                labelEntry = specBytes (Spec 0x11 0 0 other)
                decide entries = decisionOf (aclBytes entries) (deviceMask NullDevice)
            plain <- decide [grantEntry]
            withObject <- decide [objectEntry, grantEntry]
            withLabel <- decide [labelEntry, grantEntry]
            pure $
              assertEqual "a null list" (Right True) nulled
                `andThen` assertEqual "the grant alone" (Right True) plain
                `andThen` assertEqual "an object entry" (Right False) withObject
                `andThen` assertEqual "an entry of a type after the callback types" (Right False) withLabel,
          runTestM "an entry whose account does not lie inside its size never grants: the list is refused as invalid or the entry counts as one that names either account, and bytes that are not a list are refused" $ do
            let grantEntry = specBytes (Spec 0 0 (deviceMask NullDevice) allRestrictedPackages)
                overrun = BS.pack [0, 0] <> le16 (entryHeaderBytes + 4 + 8) <> le32 0 <> BS.pack [1, 5, 0, 0, 0, 0, 0, 5]
                list = aclBytes [overrun, grantEntry]
                oldRevision = BS.pack [1] <> BS.drop 1 list
            overrunDecision <- decisionOf list (deviceMask NullDevice)
            oldDecision <- decisionOf oldRevision (deviceMask NullDevice)
            pure $
              assertEqual "an account that overruns its entry never grants" True (overrunDecision `elem` [Left errorInvalidAcl, Right False])
                `andThen` assertEqual "an access list of a revision there is none of" (Left errorInvalidAcl) oldDecision,
          runTestM "the C reads each device's list as the machine holds it, and decides over it as the Haskell does over the same bytes the library reads" $ do
            saved <- traverse savedBytes allDevices
            readLists <- traverse readDeviceAccess allDevices
            decisions <- traverse (\(device, bytes) -> decisionOf (listOf bytes) (deviceMask device)) (zip allDevices saved)
            putStrLn ("  NOTE  the lists of the devices grant a container the access: " <> show (zip (map deviceNtName allDevices) (map (fromRight False) decisions)))
            pure $
              assertEqual "the library reads the bytes" [maybe (Left "not a descriptor") Right (parseOf bytes) | bytes <- saved] readLists
                `andThen` assertEqual "the decisions" [Right (maybe False (grantsAccess (deviceMask device)) (parseOf bytes)) | (device, bytes) <- zip allDevices saved] decisions
        ]
  where
    parseOf = parseSecurityDescriptor
    listOf bytes = case parseSecurityDescriptor bytes of
      Just (DirSecurity _ Nothing) -> BS.empty
      _ -> BS.drop (fromIntegral (daclOffset bytes)) bytes

-- | Where the list of a self-relative descriptor starts, which its header
-- holds as the fourth of the offsets after the control bits.
daclOffset :: ByteString -> Word32
daclOffset bytes = foldr (\byte total -> total `shiftL` byteBits .|. fromIntegral byte) 0 (BS.unpack (BS.take 4 (BS.drop daclOffsetPosition bytes)))

-- | The position of the offset of the list in a descriptor's header.
daclOffsetPosition :: Int
daclOffsetPosition = 16

-- | @ERROR_INVALID_ACL@ (winerror.h).
errorInvalidAcl :: CULong
errorInvalidAcl = 1336

-- | The mask and the NT name the C's table holds for a device, or the error
-- that kept them from being read.
tableOf :: Device -> IO (Either CULong (Word32, Text))
tableOf device = alloca $ \maskOut -> allocaBytes (tableNameChars * wideCharBytes) $ \name -> do
  code <- c_table (fromIntegral (fromEnum device)) maskOut name (fromIntegral tableNameChars)
  mask <- peek maskOut
  text <- peekCWString name
  pure (if code == 0 then Right (fromIntegral mask, T.pack text) else Left code)

-- | The room for the name of a device, in characters, and the bytes of one.
tableNameChars, wideCharBytes :: Int
tableNameChars = 64
wideCharBytes = 2

-- | The NT name a DOS device is a link to.
targetOf :: String -> IO (Either CULong Text)
targetOf dosName = withCWString dosName $ \name -> allocaBytes (tableNameChars * wideCharBytes) $ \target -> do
  code <- c_dos_target name target (fromIntegral tableNameChars)
  text <- peekCWString target
  pure (if code == 0 then Right (T.pack text) else Left code)

-- | The bytes of the SID the C derives the capability to.
capabilityBytes :: IO (Either CULong ByteString)
capabilityBytes = allocaBytes sidRoomBytes $ \bytes -> alloca $ \lengthOut -> do
  code <- c_capability bytes (fromIntegral sidRoomBytes) lengthOut
  size <- peek lengthOut
  packed <- BS.packCStringLen (castPtr bytes, fromIntegral size)
  pure (if code == 0 then Right packed else Left code)

-- | The room for a SID, which has at most fifteen sub-authorities.
sidRoomBytes :: Int
sidRoomBytes = 68

-- | The access list of a device as a self-relative descriptor that holds it
-- alone, as the machine holds it.
savedBytes :: Device -> IO ByteString
savedBytes device = allocaBytes savedLimitBytes $ \buffer -> alloca $ \neededOut -> do
  code <- c_save (fromIntegral (fromEnum device)) buffer (fromIntegral savedLimitBytes) neededOut
  needed <- fromIntegral <$> peek neededOut
  when (code /= 0 || needed > savedLimitBytes) (ioError (userError ("reading the access list of " <> T.unpack (deviceNtName device) <> ": error " <> show code <> ", needing " <> show needed <> " bytes")))
  BS.packCStringLen (castPtr buffer, needed)

-- | The room a saved list has, which holds the lists the devices ship with
-- many times over.
savedLimitBytes :: Int
savedLimitBytes = 8192

-- ---------------------------------------------------------------------------
-- Changing the lists
-- ---------------------------------------------------------------------------

-- | Run an action with the devices' lists granting a container their
-- access, as the service @nova-nix-devices@ makes them, and put them back
-- exactly as they were however the action ends.  An administrator's process
-- does it, as the service does; it is what a check that runs a build in a
-- container needs where nothing registers that service.
withDeviceAccess :: IO a -> IO a
withDeviceAccess action = withSavedLists $ do
  granted <- grantDevices
  either (ioError . userError . failureText) pure granted
  action

-- | What a failed change of the lists says.
failureText :: DeviceFailure -> String
failureText (DeviceFailure code step) = "giving a container the access to the devices failed with error " <> show code <> ", " <> T.unpack (deviceStepText step)

-- | Run an action given the lists the devices hold, and put the lists back
-- as they were saved, byte for byte, however it ends; a list that is not as
-- it was saved once put back is an error.
withSavedLists :: IO a -> IO a
withSavedLists action = bracket (traverse (\device -> (,) device <$> savedBytes device) allDevices) (traverse_ putBack) (const action)
  where
    putBack (device, bytes) = do
      code <- BS.useAsCString bytes (c_restore (fromIntegral (fromEnum device)) . castPtr)
      unless (code == 0) (ioError (userError ("putting back the access list of " <> T.unpack (deviceNtName device) <> ": error " <> show code)))
      now <- savedBytes device
      unless (now == bytes) (ioError (userError ("the access list of " <> T.unpack (deviceNtName device) <> " is not as it was saved once put back")))

-- | Give a device the access list an SDDL string describes.
applyList :: Device -> Text -> IO ()
applyList device sddl = do
  code <- withCWString (T.unpack sddl) (c_apply (fromIntegral (fromEnum device)))
  unless (code == 0) (ioError (userError ("setting the access list of " <> T.unpack (deviceNtName device) <> ": error " <> show code)))

-- | The entries of a device's list, as the library reads it.
entriesOf :: Device -> IO [AclEntry]
entriesOf device = readDeviceAccess device >>= either (ioError . userError . T.unpack) (pure . fromMaybe [] . dsDacl)

-- | The access list of a device as Windows Server 2025 holds it, as SDDL.
serverSddl :: Device -> Text
serverSddl device = "D:" <> T.concat (map allowSddl (serverSddlEntries device))

-- | The entries of 'serverSddl': the rights and the account's SDDL name or
-- SID of each.
serverSddlEntries :: Device -> [(Word32, Text)]
serverSddlEntries device = [(deviceMask device, "WD"), (restrictedRights device, "RC"), (fullControl, "SY"), (fullControl, "BA")]

-- | An allow entry of no flags, as SDDL.
allowSddl :: (Word32, Text) -> Text
allowSddl (rights, account) = entrySddl "A" "" rights account

-- | An entry of the type and the flags given, as SDDL.
entrySddl :: Text -> Text -> Word32 -> Text -> Text
entrySddl kind flags rights account = "(" <> kind <> ";" <> flags <> ";0x" <> hexOf rights <> ";;;" <> account <> ")"

-- | A number in hexadecimal.
hexOf :: Word32 -> Text
hexOf number = T.pack (showHex number "")

-- | What the administrator's run checks of the change of the lists, over
-- lists it sets itself and puts back as found: that the grant gives the
-- capability one entry with the device's access at the end of a list that
-- lacks it and changes no other entry, and nothing a second time; that it
-- takes every entry the capability already holds out before it puts its own,
-- and leaves the order of the others; that it changes nothing where the list
-- grants a container the access already, as Windows 11 build 26300's does;
-- that taking the capability's entries off changes no other entry, and
-- nothing where there are none; that giving the access and taking it off
-- leave a list protected from inheritance as it was; and that a container
-- is refused, naming the service,
-- where the lists lack the access and starting the service does not give it,
-- and is not where they grant it.  Windows only, from an administrator.
testDevicesElevatedIO :: IO [Bool]
testDevicesElevatedIO = do
  putStrLn "builder/devices-elevated"
  if SI.os /= "mingw32"
    then [] <$ putStrLn "  SKIP  Windows only"
    else withSavedLists $ do
      let forEach action = traverse action allDevices
          setAll listFor = traverse_ (\device -> applyList device (listFor device)) allDevices
          changed change = change >>= either (ioError . userError . failureText) pure
      setAll serverSddl
      lacking <- forEach entriesOf
      changed grantDevices
      granted <- forEach entriesOf
      changed grantDevices
      grantedAgain <- forEach entriesOf
      setAll staleSddl
      stale <- forEach entriesOf
      changed grantDevices
      replaced <- forEach entriesOf
      changed revokeDevices
      revoked <- forEach entriesOf
      changed revokeDevices
      revokedAgain <- forEach entriesOf
      setAll groupSddl
      groupGranted <- forEach entriesOf
      changed grantDevices
      groupGrantedAfter <- forEach entriesOf
      setAll serverSddl
      starts <- newIORef (0 :: Int)
      let silentPorts = systemPorts {portRunService = atomicModifyIORef' starts (\count -> (count + 1, DevicesNotRun "the test's service is not run"))}
      refused <- ensureDevicesWith silentPorts
      startsRefused <- readIORef starts
      changed grantDevices
      allowed <- ensureDevicesWith silentPorts
      startsAllowed <- readIORef starts
      setAll protectedSddl
      controlsSet <- forEach keptControl
      changed grantDevices
      controlsGranted <- forEach keptControl
      changed revokeDevices
      controlsRevoked <- forEach keptControl
      let capabilityEntry device = AllowEntry 0 (deviceMask device) storeCapability
          withoutCapability = filter (not . namesCapability)
          namesCapability entry = case entry of
            AllowEntry _ _ account -> account == storeCapability
            OtherEntry _ account -> account == storeCapability
            _ -> False
      sequence
        [ runTest "giving the devices' access to a container puts one entry for the capability with the device's access at the end of a list that lacks it, and changes no other entry, and a second time changes nothing" $
            assertEqual "the entries" [entries <> [capabilityEntry device] | (device, entries) <- zip allDevices lacking] granted
              `andThen` assertEqual "again" granted grantedAgain,
          runTest "giving the access takes out every entry for the capability, an allow entry of fewer rights and a deny entry, and puts one with the device's access at the end, and changes no other entry or the order of them" $
            assertEqual "what the lists held" True (all (any namesCapability) stale)
              `andThen` assertEqual "the entries" [withoutCapability entries <> [capabilityEntry device] | (device, entries) <- zip allDevices stale] replaced,
          runTest "taking the capability's entries off changes no other entry, and changes nothing where there are none" $
            assertEqual "the entries" [withoutCapability entries | entries <- replaced] revoked
              `andThen` assertEqual "again" revoked revokedAgain,
          runTest "a list that grants ALL RESTRICTED APPLICATION PACKAGES the access, as Windows 11 build 26300's does, is left as it is by the grant" $
            assertEqual "the entries" groupGranted groupGrantedAfter,
          runTest "giving the access and taking it off keep a list protected from inheritance, so that the descriptor is as it was" $
            assertEqual "the lists read as they were set" (map (const keptControlFlag) allDevices) controlsSet
              `andThen` assertEqual "after giving the access" controlsSet controlsGranted
              `andThen` assertEqual "after taking it off" controlsSet controlsRevoked,
          runTest "a container is refused naming the service, with the service started once, where the lists lack the access and starting it does not give it, and is not where they grant it, with the service not started again" $
            assertEqual "refused" True (either (\message -> all (`T.isInfixOf` message) [devicesServiceName, "nova-nix daemon install", "the test's service is not run"]) (const False) refused)
              `andThen` assertEqual "the service was started once" 1 startsRefused
              `andThen` assertEqual "allowed" (Right ()) allowed
              `andThen` assertEqual "the service was not started again" 1 startsAllowed
        ]

-- | A list that holds entries for the capability, an allow entry of fewer
-- rights in the middle and a deny entry at the start, and a deny entry for
-- another account and an entry that passes down to children, which stay as
-- they are.
staleSddl :: Device -> Text
staleSddl device = "D:" <> T.concat (denyOther : denyCapability : take 2 allows <> [capabilityAllow] <> drop 2 allows <> [inherited])
  where
    allows = map allowSddl (serverSddlEntries device)
    denyOther = entrySddl "D" "" 0x1 strangerText
    denyCapability = entrySddl "D" "" 0x1 (sidText storeCapability)
    capabilityAllow = allowSddl (0x1, sidText storeCapability)
    inherited = entrySddl "A" "CI" 0x001200a9 strangerText
    strangerText = "S-1-5-21-1-2-3-1001"

-- | The list of 'serverSddl', protected from inheritance, which a change of
-- its entries is to leave so.
protectedSddl :: Device -> Text
protectedSddl device = "D:P" <> T.drop (T.length "D:") (serverSddl device)

-- | The control flag of a device's list that a change of its entries keeps,
-- that the list is protected from inheritance, as the descriptor's control
-- word holds it, or 0 where it does not.
keptControl :: Device -> IO Word16
keptControl device = do
  bytes <- savedBytes device
  let byteAt index = maybe 0 fromIntegral (BS.indexMaybe bytes index) :: Word16
  pure ((byteAt controlOffset .|. (byteAt (controlOffset + 1) `shiftL` byteBits)) .&. keptControlFlag)

-- | Where a self-relative security descriptor holds its control word.
controlOffset :: Int
controlOffset = 2

-- | @SE_DACL_PROTECTED@.
keptControlFlag :: Word16
keptControlFlag = 0x1000

-- | The list of 'serverSddl' with the entry Windows 11 build 26300 adds for
-- ALL RESTRICTED APPLICATION PACKAGES.
groupSddl :: Device -> Text
groupSddl device = serverSddl device <> allowSddl (deviceMask device, sidText allRestrictedPackages)

-- ---------------------------------------------------------------------------
-- The C
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "nova_test_devices_table"
  c_table :: CUInt -> Ptr CULong -> CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_dos_target"
  c_dos_target :: CWString -> CWString -> CULong -> IO CULong

foreign import ccall unsafe "nova_test_devices_capability"
  c_capability :: Ptr () -> CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_devices_decision"
  c_decision :: Ptr () -> CULong -> CULong -> Ptr CInt -> IO CULong

foreign import ccall unsafe "nova_test_devices_save"
  c_save :: CUInt -> Ptr () -> CULong -> Ptr CULong -> IO CULong

foreign import ccall unsafe "nova_test_devices_restore"
  c_restore :: CUInt -> Ptr () -> IO CULong

foreign import ccall unsafe "nova_test_devices_apply"
  c_apply :: CUInt -> CWString -> IO CULong
