-- | The machine-wide COM limits that a daemon install denies the build
-- accounts' groups.
--
-- COM checks every launch, activation and call against two limits before
-- it looks at the server's own access list: the launch limit, the
-- registry value @MachineLaunchRestriction@, and the access limit,
-- @MachineAccessRestriction@, both in @HKLM\\SOFTWARE\\Microsoft\\Ole@.
-- Each is a binary self-relative security descriptor, and an account that
-- an entry of its list denies holds none of the rights the entry names.  An
-- install puts one entry in each list for each build accounts' group, which
-- denies the group every COM right the limit knows ('limitDenyMask'), ahead
-- of every entry that allows, and keeps every other byte of the value; an
-- uninstall takes each entry away and leaves the value as it found it.  An
-- entry has effect behind entries that deny, since those take nothing from
-- it, so the entries of the groups sit one behind another.  What the entry
-- refuses a build account is WMI's @Win32_Process.Create@, whatever the
-- integrity level of its token; a slot's own token, at the Low integrity
-- level, is refused it by WMI itself, so the entry is a second layer.
--
-- Everything here is a function of bytes, so that the plan of an install
-- is checked without a machine.  A value is edited in place, by inserting
-- or removing one entry at the start of its list and moving what comes
-- after, so that the descriptor Windows wrote is kept as written and what
-- an uninstall leaves is the value the install found, byte for byte.
--
-- A value that is absent is refused ('limitPlace') and never written: what
-- COM reads in its place is not known here, and a descriptor written for it
-- would be a guess that replaced it.  So is a value whose list COM cannot
-- use or that cannot take the entry, which is never changed either: COM
-- refuses a descriptor that holds an entry that does not grant
-- @COM_RIGHTS_EXECUTE@ and one that mixes entries of the old format, which
-- grant that right alone, with entries of the new, which grant others with
-- it.
module Nix.Daemon.ComLimit
  ( ComLimit (..),
    allComLimits,
    limitValueName,
    limitDenyMask,
    MachineKey (..),
    oleKey,
    policyKey,
    oleKeyName,
    policyKeyName,
    LimitValue (..),
    EntryPlace (..),
    limitPlace,
    limitsRefusal,
    denyEntry,
    denyEffective,
    Removal (..),
    undeny,
  )
where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import Data.List (elemIndex)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word32, Word8)
import Nix.Store.Access (Sid, sidBytes)

-- | One of the two limits.
data ComLimit
  = -- | Who may start and activate a COM server (@MachineLaunchRestriction@).
    LaunchLimit
  | -- | Who may call one (@MachineAccessRestriction@).
    AccessLimit
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Both limits, in the order an install changes them.
allComLimits :: [ComLimit]
allComLimits = [minBound .. maxBound]

-- | The name of the registry value that holds a limit.
limitValueName :: ComLimit -> Text
limitValueName LaunchLimit = "MachineLaunchRestriction"
limitValueName AccessLimit = "MachineAccessRestriction"

-- | A registry key of the local machine, by its path below
-- @HKEY_LOCAL_MACHINE@.
newtype MachineKey = MachineKey Text
  deriving (Eq, Show)

-- | The name of the root every t'MachineKey' is below, as a message names
-- it.
machineRootName :: Text
machineRootName = "HKEY_LOCAL_MACHINE"

-- | The full name of a key, as a message names it.
machineKeyName :: MachineKey -> Text
machineKeyName (MachineKey path) = machineRootName <> "\\" <> path

-- | The key that holds the limits' values.
oleKey :: MachineKey
oleKey = MachineKey "SOFTWARE\\Microsoft\\Ole"

-- | The key where Group Policy's @DCOM: Machine Launch Restrictions in
-- Security Descriptor Definition Language (SDDL) syntax@ and its
-- @Access@ counterpart write the same two names.  A value there, of any
-- type, is what COM reads in place of the one in 'oleKey'.
policyKey :: MachineKey
policyKey = MachineKey "SOFTWARE\\Policies\\Microsoft\\Windows NT\\DCOM"

-- | The name of 'oleKey', as a message names it.
oleKeyName :: Text
oleKeyName = machineKeyName oleKey

-- | The name of 'policyKey', as a message names it.
policyKeyName :: Text
policyKeyName = machineKeyName policyKey

-- | The COM rights a limit's entries hold (@COM_RIGHTS_*@, comsvcs.h and
-- winnt.h): to call or start at all, to do so locally and remotely, and
-- to activate locally and remotely.
comRightsExecute, comRightsExecuteLocal, comRightsExecuteRemote, comRightsActivateLocal, comRightsActivateRemote :: Word32
comRightsExecute = 0x1
comRightsExecuteLocal = 0x2
comRightsExecuteRemote = 0x4
comRightsActivateLocal = 0x8
comRightsActivateRemote = 0x10

-- | The rights the entry that denies the group holds in a limit: every
-- right a launch limit knows, and every right an access limit does.
limitDenyMask :: ComLimit -> Word32
limitDenyMask LaunchLimit = comRightsExecute .|. comRightsExecuteLocal .|. comRightsExecuteRemote .|. comRightsActivateLocal .|. comRightsActivateRemote
limitDenyMask AccessLimit = comRightsExecute .|. comRightsExecuteLocal .|. comRightsExecuteRemote

-- | What the registry holds for a limit.
data LimitValue
  = -- | No value.
    LimitAbsent
  | -- | A binary value, with these bytes.
    LimitBytes !ByteString
  | -- | A value of another registry type, which is not a descriptor.
    LimitOtherType !Word32
  deriving (Eq, Show)

-- | Where the entry that denies the group is in a limit.
data EntryPlace
  = -- | The value has no such entry.
    EntryMissing
  | -- | The value has it with no entry that allows before it, where it has
    -- effect: the entries before it, if any, deny.
    EntryEffective
  | -- | The value has it after an entry that allows, which may allow the
    -- group what it denies and so leave it without effect.
    EntryShadowed
  deriving (Eq, Show)

-- | Where the entry that denies the group is in a limit, given the group's
-- SID where there is a group, or why the limit cannot be changed: a value
-- that is not binary, or whose bytes are no descriptor COM can use, or that
-- cannot take the entry.  The entry is one that has the group's SID, denies
-- it exactly the rights 'limitDenyMask' names and has no flags: another
-- entry for the group is not the install's.
limitPlace :: ComLimit -> Maybe Sid -> LimitValue -> Either Text EntryPlace
limitPlace limit group value = case value of
  LimitAbsent -> Left (absentRefusal limit)
  LimitOtherType kind -> Left (limitValueName limit <> " in " <> oleKeyName <> " is not a binary value (its registry type is " <> T.pack (show kind) <> ")")
  LimitBytes bytes -> do
    descriptor <- parseLimit limit bytes
    pure (maybe EntryMissing (placeIn (descriptorEntries descriptor)) group)
  where
    placeIn entries sid = case break (== denyEntry limit sid) entries of
      (_, []) -> EntryMissing
      (before, _) | all isDenial before -> EntryEffective
      _ -> EntryShadowed

-- | Why the machine's COM limits do not keep the group with the SID given
-- from asking COM to start a server for a build account, or 'Nothing' where
-- they do, given the value each limit holds and whether Group Policy sets
-- it.  They do when the entry that denies the group every right of a limit
-- is in each value with no entry that allows before it, and no policy value
-- takes the place of the one under 'oleKeyName'; a value the entry cannot
-- be read from fails them with the reason 'limitPlace' gives.  Each way
-- they fail is named.
limitsRefusal :: Sid -> (ComLimit -> LimitValue) -> (ComLimit -> Bool) -> Maybe Text
limitsRefusal group valueOf policySet = case concatMap faults allComLimits of
  [] -> Nothing
  found -> Just ("the machine's COM limits do not keep the build accounts' group from asking COM to start a server: " <> T.intercalate "; " found <> "; 'nova-nix daemon install' puts the entry ahead of every entry that allows, and refuses where Group Policy sets a limit")
  where
    faults limit = [policyFault limit | policySet limit] <> placeFault limit
    policyFault limit = "Group Policy sets " <> limitValueName limit <> " in " <> policyKeyName <> ", which COM reads in place of the value in " <> oleKeyName
    -- A value that cannot be read refuses the build, though the entry may
    -- be in it: the limits are shown to deny the group only where they are
    -- read, so a build is never admitted on a value that was not.
    placeFault limit = case limitPlace limit (Just group) (valueOf limit) of
      Left reason -> [reason]
      Right EntryEffective -> []
      Right EntryMissing -> [limitValueName limit <> " in " <> oleKeyName <> " holds no entry that denies the group"]
      Right EntryShadowed -> [limitValueName limit <> " in " <> oleKeyName <> " holds the entry that denies the group, but after an entry that allows, so that entry may allow the group"]

-- | Why a limit whose value is absent is refused.
absentRefusal :: ComLimit -> Text
absentRefusal limit = limitValueName limit <> " in " <> oleKeyName <> " is absent, so there is no list to put the entry in, and nova-nix writes no limit of its own in its place; set the machine-wide launch and access limits in Component Services (My Computer, COM Security, Edit Limits writes the values), then run 'nova-nix daemon install' again"

-- | The entry that denies the group with the SID the limit's rights.
denyEntry :: ComLimit -> Sid -> ByteString
denyEntry limit = entryOf deniedType (limitDenyMask limit)

-- | Whether an entry denies, as one before the entry that denies a group
-- takes nothing from it.
isDenial :: ByteString -> Bool
isDenial entry = BS.indexMaybe entry 0 == Just deniedType

-- | Put the entry that denies the group in front of every entry that
-- allows in the limit, given the limit, the group's SID and what the
-- registry holds: the bytes to write.  The entry goes first.  Every other
-- entry stays, in its place and its bytes, behind it; where the group's
-- entry is already there behind an entry that allows it is moved, and where
-- nothing that allows is before it the value is as it was, so that the
-- entry of another group that is before it stays there.  An absent value is
-- refused.
denyEffective :: ComLimit -> Sid -> LimitValue -> Either Text ByteString
denyEffective limit sid value = do
  start <- case value of
    LimitAbsent -> Left (absentRefusal limit)
    LimitBytes bytes -> Right bytes
    LimitOtherType _ -> Left (limitValueName limit <> " in " <> oleKeyName <> " is not a binary value")
  descriptor <- parseLimit limit start
  placed <- case break (== entry) (descriptorEntries descriptor) of
    (before, _ : _)
      | all isDenial before -> Right start
      | otherwise -> removeEntry descriptor (length before) start >>= insertFirst
    (_, []) -> insertFirst start
  placed <$ parseLimit limit placed
  where
    entry = denyEntry limit sid
    insertFirst bytes = do
      descriptor <- parseLimit limit bytes
      insertEntry limit descriptor 0 entry bytes

-- | What an uninstall does to a limit.
data Removal
  = -- | Nothing: the group has no such entry.
    NothingToRemove
  | -- | Write these bytes, the value without the entry.
    ReplaceValue !ByteString
  deriving (Eq, Show)

-- | What takes the group's entry out of a limit, and nothing else.  Every
-- exact copy of the entry goes, from wherever it is, and the other
-- entries and the descriptor's bytes are kept as they are.  A value that
-- is absent has nothing to take away.
undeny :: ComLimit -> Sid -> LimitValue -> Either Text Removal
undeny limit sid value = case value of
  LimitAbsent -> Right NothingToRemove
  LimitOtherType _ -> Left (limitValueName limit <> " in " <> oleKeyName <> " is not a binary value")
  LimitBytes bytes -> do
    removed <- withoutEntry bytes
    pure (if removed == bytes then NothingToRemove else ReplaceValue removed)
  where
    entry = denyEntry limit sid
    withoutEntry bytes = do
      descriptor <- parseLimit limit bytes
      case elemIndex entry (descriptorEntries descriptor) of
        Nothing -> Right bytes
        Just index -> removeEntry descriptor index bytes >>= withoutEntry

-- ---------------------------------------------------------------------------
-- The descriptor's bytes
-- ---------------------------------------------------------------------------

-- | The access control list of a limit's descriptor, as found in its
-- bytes: where it starts, how many bytes its header says it takes, and the
-- bytes of each entry.
data Descriptor = Descriptor
  { descriptorAclOffset :: !Int,
    descriptorAclSize :: !Int,
    descriptorEntries :: ![ByteString]
  }

-- | The access control list of a limit's bytes, or why they are not a
-- self-relative descriptor COM can use and take an entry in.
parseLimit :: ComLimit -> ByteString -> Either Text Descriptor
parseLimit limit bytes = first invalid $ do
  check (BS.length bytes >= descriptorHeaderSize) "is shorter than a security descriptor's header"
  revision <- need (BS.indexMaybe bytes 0)
  control <- need (word16At controlField bytes)
  check (revision == descriptorRevision) "is not a security descriptor of revision 1"
  check (control .&. selfRelativeFlag /= 0) "is not a self-relative security descriptor"
  check (control .&. daclPresentFlag /= 0) "has no access list"
  aclOffset <- fromIntegral <$> need (word32At daclField bytes)
  check (aclOffset >= descriptorHeaderSize) "has a null access list, which grants every right to everyone"
  aclRevision <- need (BS.indexMaybe bytes aclOffset)
  size <- fromIntegral <$> need (word16At (aclOffset + aclSizeField) bytes)
  count <- fromIntegral <$> need (word16At (aclOffset + aclCountField) bytes)
  check (aclRevision `elem` aclRevisions) "has an access list of a revision that holds no entry of this kind"
  check (size >= aclHeaderSize && aclOffset + size <= BS.length bytes) "has an access list that runs past its bytes"
  entries <- entriesIn count (BS.take (size - aclHeaderSize) (BS.drop (aclOffset + aclHeaderSize) bytes))
  traverse_ checkEntry entries
  traverse_ (checkPart aclOffset size) partOffsets
  traverse_ (checkSid "an owner") (partOffset ownerField)
  traverse_ (checkSid "a group") (partOffset groupField)
  traverse_ checkSacl (partOffset saclField)
  pure (Descriptor aclOffset size entries)
  where
    invalid reason = limitValueName limit <> " in " <> oleKeyName <> " " <> reason <> ", which COM needs to be able to use it, so it is left as it is"
    check ok reason = unless ok (Left reason)
    -- Every field read is inside the bytes once the header's size is
    -- checked; a read that is not is the same fault as a short header.
    need :: Maybe a -> Either Text a
    need = maybe (Left "is cut short") Right
    partOffset field = case fromIntegral <$> word32At field bytes of
      Just offset | offset /= 0 -> Just offset
      _ -> Nothing
    partOffsets = mapMaybe partOffset [ownerField, groupField, saclField]
    checkPart aclOffset size offset = do
      check (offset < BS.length bytes) "has a part that starts past its bytes"
      check (offset < aclOffset || offset >= aclOffset + size) "has a part inside its access list"
    -- An edit moves the owner, the group and the system access list along
    -- with the entries it shifts, and reads a SID by its own length and a
    -- list by its header's, so each must lie within the bytes as what it is.
    checkSid label offset = check (sidFits (BS.drop offset bytes)) ("has " <> label <> " that is not a SID that fits its bytes")
    checkSacl offset = do
      check (offset + aclHeaderSize <= BS.length bytes) "has a system access list whose header runs past its bytes"
      saclSize <- fromIntegral <$> need (word16At (offset + aclSizeField) bytes)
      check (saclSize >= aclHeaderSize && offset + saclSize <= BS.length bytes) "has a system access list that runs past its bytes"
    checkEntry entry = do
      kind <- need (BS.indexMaybe entry 0)
      mask <- need (word32At aceMaskField entry)
      check (kind == allowedType || kind == deniedType) "has an entry that neither allows nor denies, which a COM limit does not hold"
      check (mask .&. comRightsExecute /= 0) "has an entry that does not hold the right COM_RIGHTS_EXECUTE, which COM requires of every entry"
      check (mask /= comRightsExecute) "has entries of the old format, which grant COM_RIGHTS_EXECUTE alone, and an entry of the new format cannot be put among them"
      check (sidFits (BS.drop aceSidField entry)) "has an entry whose SID is not one"
    sidFits sid = case (BS.indexMaybe sid 0, BS.indexMaybe sid 1) of
      (Just revision, Just subauthorities) -> revision == sidRevisionByte && subauthorities <= maxSubauthorities && BS.length sid >= sidHeaderBytes + subauthorityBytes * fromIntegral subauthorities
      _ -> False

-- | The entries an access control list's bytes hold, given how many its
-- header counts: each leads with its own size.
entriesIn :: Int -> ByteString -> Either Text [ByteString]
entriesIn count bytes
  | count <= 0 = Right []
  | otherwise = case word16At aceSizeField bytes of
      Just size
        | fromIntegral size >= minimumEntryBytes && fromIntegral size <= BS.length bytes ->
            (BS.take (fromIntegral size) bytes :) <$> entriesIn (count - 1) (BS.drop (fromIntegral size) bytes)
      _ -> Left "has an entry that runs past its access list"

-- | An entry of the type given, with these rights, for this SID.
entryOf :: Word8 -> Word32 -> Sid -> ByteString
entryOf kind mask sid = BS.concat [BS.pack [kind, 0], word16Bytes (fromIntegral (aceSidField + BS.length account)), word32Bytes mask, account]
  where
    account = sidBytes sid

-- | Put an entry in a descriptor's list before the entry at an index, or at
-- the end where the index is the count, and make the list's header and
-- every part that follows it say so.
insertEntry :: ComLimit -> Descriptor -> Int -> ByteString -> ByteString -> Either Text ByteString
insertEntry limit descriptor index entry bytes = do
  size <- narrow (descriptorAclSize descriptor + added)
  count <- narrow (length (descriptorEntries descriptor) + 1)
  pure
    ( patchWord16 (descriptorAclOffset descriptor + aclSizeField) size
        . patchWord16 (descriptorAclOffset descriptor + aclCountField) count
        . shiftParts point added
        $ BS.take point bytes <> entry <> BS.drop point bytes
    )
  where
    point = entryOffset descriptor index
    added = BS.length entry
    narrow = maybe (Left (limitValueName limit <> " in " <> oleKeyName <> " has an access list too large to take another entry")) Right . toWord16

-- | Take the entry at an index out of a descriptor's list, and make the
-- list's header and every part that follows it say so.
removeEntry :: Descriptor -> Int -> ByteString -> Either Text ByteString
removeEntry descriptor index bytes = case drop index (descriptorEntries descriptor) of
  entry : _ ->
    let point = entryOffset descriptor index
        removed = BS.length entry
     in Right
          ( patchWord16 (descriptorAclOffset descriptor + aclSizeField) (fromIntegral (descriptorAclSize descriptor - removed))
              . patchWord16 (descriptorAclOffset descriptor + aclCountField) (fromIntegral (length (descriptorEntries descriptor) - 1))
              . shiftParts (point + removed) (negate removed)
              $ BS.take point bytes <> BS.drop (point + removed) bytes
          )
  [] -> Left "an entry to remove is not in the access list"

-- | Where the entry at an index starts, or where the list's entries end for
-- the count.
entryOffset :: Descriptor -> Int -> Int
entryOffset descriptor index = descriptorAclOffset descriptor + aclHeaderSize + sum (map BS.length (take index (descriptorEntries descriptor)))

-- | Move each part the header locates, the owner, the group and the system
-- access list, that starts at or after a place in the bytes, by the number
-- of bytes the list grew by.  The access list is in front of the place.
shiftParts :: Int -> Int -> ByteString -> ByteString
shiftParts threshold delta bytes = foldl' shift bytes [ownerField, groupField, saclField]
  where
    shift acc field = case word32At field acc of
      Just offset
        | offset /= 0 && fromIntegral offset >= threshold -> patchWord32 field (fromIntegral (fromIntegral offset + delta)) acc
      _ -> acc

-- | The bytes with the 16-bit or 32-bit little-endian word at an offset
-- replaced.
patchWord16 :: Int -> Word16 -> ByteString -> ByteString
patchWord16 offset value bytes = BS.take offset bytes <> word16Bytes value <> BS.drop (offset + word16Width) bytes

patchWord32 :: Int -> Word32 -> ByteString -> ByteString
patchWord32 offset value bytes = BS.take offset bytes <> word32Bytes value <> BS.drop (offset + word32Width) bytes

-- | A number as 16-bit, where it fits.
toWord16 :: Int -> Maybe Word16
toWord16 number
  | number >= 0 && number <= fromIntegral (maxBound :: Word16) = Just (fromIntegral number)
  | otherwise = Nothing

-- | The 16-bit and 32-bit little-endian words at an offset, or 'Nothing'
-- past the end of the bytes.
word16At :: Int -> ByteString -> Maybe Word16
word16At offset bytes = do
  low <- BS.indexMaybe bytes offset
  high <- BS.indexMaybe bytes (offset + 1)
  Just (fromIntegral low .|. fromIntegral high `shiftL` bitsPerByte)

word32At :: Int -> ByteString -> Maybe Word32
word32At offset bytes = do
  low <- word16At offset bytes
  high <- word16At (offset + word16Width) bytes
  Just (fromIntegral low .|. fromIntegral high `shiftL` (bitsPerByte * word16Width))

-- | A number as the bytes of a 16-bit or a 32-bit little-endian word.
word16Bytes :: Word16 -> ByteString
word16Bytes value = BS.pack [fromIntegral (value `shiftR` (bitsPerByte * index)) | index <- [0 .. word16Width - 1]]

word32Bytes :: Word32 -> ByteString
word32Bytes value = BS.pack [fromIntegral (value `shiftR` (bitsPerByte * index)) | index <- [0 .. word32Width - 1]]

bitsPerByte, word16Width, word32Width :: Int
bitsPerByte = 8
word16Width = 2
word32Width = 4

-- ---------------------------------------------------------------------------
-- Layouts
-- ---------------------------------------------------------------------------

-- | The fields of a self-relative security descriptor's header
-- (@SECURITY_DESCRIPTOR_RELATIVE@, winnt.h): the control flags, and the
-- offsets of the owner, the group, the system access list and the
-- discretionary one.
controlField, ownerField, groupField, saclField, daclField :: Int
controlField = 2
ownerField = 4
groupField = 8
saclField = 12
daclField = 16

-- | The size of the header, and its revision
-- (@SECURITY_DESCRIPTOR_REVISION@).
descriptorHeaderSize :: Int
descriptorHeaderSize = 20

descriptorRevision :: Word8
descriptorRevision = 1

-- | @SE_SELF_RELATIVE@ and @SE_DACL_PRESENT@ (winnt.h): the descriptor's
-- parts are at offsets from its start, and it has an access list.
selfRelativeFlag, daclPresentFlag :: Word16
selfRelativeFlag = 0x8000
daclPresentFlag = 0x4

-- | The fields of an access control list's header (@ACL@, winnt.h): its
-- size in bytes and its count of entries, and the header's own size.
aclSizeField, aclCountField, aclHeaderSize :: Int
aclSizeField = 2
aclCountField = 4
aclHeaderSize = 8

-- | The revisions of an access control list that holds the entries of a
-- COM limit: @ACL_REVISION@ and @ACL_REVISION_DS@ (winnt.h), and the
-- revision a list this module writes has.
aclRevisions :: [Word8]
aclRevisions = [aclRevisionValue, 4]

aclRevisionValue :: Word8
aclRevisionValue = 2

-- | The fields of an entry (@ACCESS_ALLOWED_ACE@, winnt.h): its size, its
-- rights and its SID; and the smallest entry there is, with a SID of one
-- subauthority.
aceSizeField, aceMaskField, aceSidField, minimumEntryBytes :: Int
aceSizeField = 2
aceMaskField = 4
aceSidField = 8
minimumEntryBytes = aceSidField + sidHeaderBytes + subauthorityBytes

-- | The types of the two entries a COM limit holds
-- (@ACCESS_ALLOWED_ACE_TYPE@ and @ACCESS_DENIED_ACE_TYPE@).
allowedType, deniedType :: Word8
allowedType = 0
deniedType = 1

-- | A SID's revision, the bytes before its subauthorities, the size of
-- each subauthority and the most there are.
sidRevisionByte, maxSubauthorities :: Word8
sidRevisionByte = 1
maxSubauthorities = 15

sidHeaderBytes, subauthorityBytes :: Int
sidHeaderBytes = 8
subauthorityBytes = 4
