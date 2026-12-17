-- | Tests of the machine-wide COM limits an install denies the build
-- accounts' groups ("Nix.Daemon.ComLimit"): the descriptor bytes they edit,
-- the entries they put ahead of those that allow and take away again, and
-- the values they refuse.  The bytes are laid out here by a writer of the tests' own, with
-- the owner, the group and the system access list in any order and
-- padding between them, as a descriptor may be laid out, so that an edit
-- that moved a part wrongly leaves a descriptor that no longer reads back.
-- All of it is pure and runs on every system.
module Test.ComLimit
  ( testComLimit,
    limitBytesGen,
    bareLimit,
    overreachingLimit,
    shadowedLimit,
    descriptorHeaderBytes,
    groupSidForLimits,
  )
where

import Control.Monad (foldM)
import Data.Bits (shiftR, (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Either (fromLeft, fromRight, isLeft)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Nix.Daemon.ComLimit
  ( ComLimit (..),
    EntryPlace (..),
    LimitValue (..),
    Removal (..),
    allComLimits,
    denyEffective,
    denyEntry,
    limitDenyMask,
    limitPlace,
    limitValueName,
    limitsRefusal,
    undeny,
  )
import Nix.Store.Access
  ( DirSecurity (..),
    Sid,
    administratorsSid,
    anonymousSid,
    everyoneSid,
    localSystemSid,
    parseSecurityDescriptor,
    sidBytes,
    sidFromText,
  )
import Test.Harness (TestResult (..), andThen, assertEqual, runTest, runTestM)
import qualified Test.QuickCheck as QC

-- | A QuickCheck property as a test result.
property :: (QC.Testable prop) => prop -> IO TestResult
property prop = do
  result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} prop
  pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))

-- | The tests.
testComLimit :: IO [Bool]
testComLimit = do
  putStrLn "daemon/com-limit"
  sequence limitTests

-- ---------------------------------------------------------------------------
-- Descriptors the tests write
-- ---------------------------------------------------------------------------

-- | The SID of the group in these tests, which no entry the generators
-- write names.
groupSidForLimits :: Sid
groupSidForLimits = fromMaybe localSystemSid (sidFromText "S-1-5-21-11-22-33-999")

-- | The SID of a second group in these tests, which no entry the
-- generators write names.
otherGroupSidForLimits :: Sid
otherGroupSidForLimits = fromMaybe localSystemSid (sidFromText "S-1-5-21-11-22-33-998")

-- | A SID: an account's, a well-known one, or one whose authority takes
-- more than 32 bits, which Windows writes in hexadecimal.
sidGen :: QC.Gen Sid
sidGen =
  QC.suchThat
    ( QC.frequency
        [ (8, accountSid),
          (1, QC.elements [localSystemSid, administratorsSid, everyoneSid, anonymousSid]),
          (1, wideSid)
        ]
    )
    (/= groupSidForLimits)
  where
    accountSid = do
      count <- QC.choose (1, 5)
      parts <- QC.vectorOf count (QC.choose (0, fieldMax))
      pure (sidOf ("S-1-5-21-" <> joined parts))
    wideSid = do
      high <- QC.elements ["0001", "00ab", "ffff"]
      low <- QC.vectorOf 8 (QC.elements (['0' .. '9'] <> ['a' .. 'f']))
      count <- QC.choose (1, 3)
      parts <- QC.vectorOf count (QC.choose (0, fieldMax))
      pure (sidOf ("S-1-0x" <> T.pack high <> T.pack low <> "-" <> joined parts))
    joined = T.intercalate "-" . map (T.pack . show)
    fieldMax = 4294967295 :: Integer
    sidOf text = fromMaybe localSystemSid (sidFromText text)

-- | The bytes of an entry of the kind, flags and rights, for the SID.
aceOf :: Word8 -> Word8 -> Word32 -> Sid -> ByteString
aceOf kind flags mask sid = BS.pack [kind, flags] <> littleEndian 2 (fromIntegral (aceHeaderBytes + BS.length account)) <> littleEndian 4 mask <> account
  where
    account = sidBytes sid

-- | A number as this many little-endian bytes.
littleEndian :: Int -> Word32 -> ByteString
littleEndian width value = BS.pack [fromIntegral (value `shiftR` (8 * index)) | index <- [0 .. width - 1]]

-- | The size of an entry's header and mask, which its SID follows.
aceHeaderBytes :: Int
aceHeaderBytes = 8

-- | An entry of a COM limit: allow or deny, with the rights of the new
-- format, which hold the right to execute and another, and flags that
-- are none, or those an entry passes down.
entryGen :: QC.Gen ByteString
entryGen = do
  kind <- QC.elements [0, 1]
  flags <- QC.elements [0, 0, 0, 0x3, 0x10]
  others <- QC.choose (1, 15)
  aceOf kind flags (1 + 2 * others) <$> sidGen

-- | Whether an entry of a COM limit denies.
isDenial :: ByteString -> Bool
isDenial entry = BS.indexMaybe entry 0 == Just 1

-- | The entries of a limit.
entriesGen :: QC.Gen [ByteString]
entriesGen = QC.listOf entryGen

-- | A part of a descriptor the header locates.
data Part = OwnerPart | GroupPart | SaclPart | DaclPart
  deriving (Eq, Show)

-- | A self-relative descriptor with these control flags and parts, which
-- the bytes hold in the order given, each after so many bytes of padding,
-- the list last in the header's offsets whatever its place.  A part that is
-- 'Nothing' has the offset 0.
descriptorOf :: Word32 -> [(Part, Maybe ByteString, Int)] -> ByteString
descriptorOf control parts = header <> body
  where
    (offsets, body) = foldl lay ([], BS.empty) parts
    lay (found, bytes) (part, held, padding) =
      let start = descriptorHeaderBytes + BS.length bytes + padding
       in ( [(part, fromIntegral start) | Just _ <- [held]] <> found,
            bytes <> BS.replicate padding padByte <> fromMaybe BS.empty held
          )
    offsetOf part = fromMaybe 0 (lookup part offsets)
    header =
      BS.pack [1, 0]
        <> littleEndian 2 control
        <> littleEndian 4 (offsetOf OwnerPart)
        <> littleEndian 4 (offsetOf GroupPart)
        <> littleEndian 4 (offsetOf SaclPart)
        <> littleEndian 4 (offsetOf DaclPart)
    padByte = 0xEE

-- | A descriptor of these entries in its list with an owner, a group and a
-- system access list, in the order Windows writes them.
plainDescriptor :: [ByteString] -> ByteString
plainDescriptor entries = descriptorOf plainControl [(DaclPart, Just (aclBytes entries 0), 0), (OwnerPart, Just (sidBytes administratorsSid), 0), (GroupPart, Just (sidBytes administratorsSid), 0)]

-- | A limit as a machine that has set one holds it: Administrators, and
-- Everyone or anonymous callers, may use it, with no entry for the group.
bareLimit :: ComLimit -> ByteString
bareLimit = plainDescriptor . bareEntries

-- | The entries of 'bareLimit''s list.
bareEntries :: ComLimit -> [ByteString]
bareEntries limit = case limit of
  LaunchLimit -> [aceOf 0 0 0x1F administratorsSid, aceOf 0 0 0x0B everyoneSid]
  AccessLimit -> [aceOf 0 0 0x07 everyoneSid, aceOf 0 0 0x03 anonymousSid]

-- | 'bareLimit' laid out with padding before its group, and cut by as many
-- bytes at its end: the sizes of its parts add up to the bytes it keeps, so
-- the descriptor's own length fits them, and only a check of where each
-- part lies finds the group running past the end.
overreachingLimit :: ComLimit -> ByteString
overreachingLimit limit = BS.take (BS.length laid - groupPadding) laid
  where
    laid = descriptorOf plainControl [(DaclPart, Just (aclBytes (bareEntries limit) 0), 0), (OwnerPart, Just (sidBytes administratorsSid), 0), (GroupPart, Just (sidBytes administratorsSid), groupPadding)]
    -- A multiple of four, so that the group starts aligned as Windows lays
    -- out every part.
    groupPadding = 4

-- | A limit as 'bareLimit' holds it, with the entry that denies the group
-- with the SID after its entries that allow, where it has no effect.
shadowedLimit :: ComLimit -> Sid -> ByteString
shadowedLimit limit sid = plainDescriptor (bareEntries limit <> [denyEntry limit sid])

-- | A self-relative descriptor that has an access list.
plainControl :: Word32
plainControl = selfRelativeFlag .|. daclPresentFlag

-- | A descriptor of these entries in its list, with an owner, a group and
-- a system access list or none of each, the parts in any order with
-- padding between them and after the last, and slack at the end of the
-- list.
descriptorWith :: [ByteString] -> QC.Gen ByteString
descriptorWith entries = do
  owner <- QC.oneof [pure Nothing, Just . sidBytes <$> sidGen]
  group <- QC.oneof [pure Nothing, Just . sidBytes <$> sidGen]
  sacl <- QC.elements [Nothing, Just saclBytes]
  slack <- QC.choose (0, 6)
  let held = [(OwnerPart, owner), (GroupPart, group), (SaclPart, sacl), (DaclPart, Just (aclBytes entries slack))]
  order <- QC.shuffle held
  paddings <- QC.vectorOf (length order) (QC.choose (0, 5))
  trailing <- QC.choose (0, 5)
  let control = plainControl .|. maybe 0 (const saclPresentFlag) sacl
  pure (descriptorOf control [(part, bytes, padding) | ((part, bytes), padding) <- zip order paddings] <> BS.replicate trailing 0xEE)
  where
    saclBytes = BS.pack [2, 0, 8, 0, 0, 0, 0, 0]

-- | The bytes of an access control list of these entries, and so many
-- bytes of slack after them.
aclBytes :: [ByteString] -> Int -> ByteString
aclBytes entries slack =
  BS.pack [2, 0]
    <> littleEndian 2 (fromIntegral (aclHeaderBytes + sum (map BS.length entries) + slack))
    <> littleEndian 2 (fromIntegral (length entries))
    <> littleEndian 2 0
    <> BS.concat entries
    <> BS.replicate slack 0

-- | The size of a descriptor's header, of an access control list's, and
-- the control flags of a descriptor (winnt.h).
descriptorHeaderBytes, aclHeaderBytes :: Int
descriptorHeaderBytes = 20
aclHeaderBytes = 8

selfRelativeFlag, daclPresentFlag, saclPresentFlag :: Word32
selfRelativeFlag = 0x8000
daclPresentFlag = 0x4
saclPresentFlag = 0x10

-- | The bytes of a limit: a descriptor of any entries.
limitBytesGen :: QC.Gen ByteString
limitBytesGen = entriesGen >>= descriptorWith

-- | The number at an offset of the bytes, of this many bytes, as the
-- header holds one.
numberAt :: Int -> Int -> ByteString -> Int
numberAt width offset bytes = sum [maybe 0 fromIntegral (BS.indexMaybe bytes (offset + index)) * 256 ^ index | index <- [0 .. width - 1]]

-- | The owner, the group and the system access list of a descriptor as
-- its header locates them, and so as an edit must leave them: the SIDs
-- by their own length, the list by its.
partsOf :: ByteString -> (Maybe ByteString, Maybe ByteString, Maybe ByteString)
partsOf bytes = (sidAt 4, sidAt 8, aclAt 12)
  where
    from field = BS.drop (numberAt 4 field bytes) bytes
    sidAt field
      | numberAt 4 field bytes == 0 = Nothing
      | otherwise = Just (BS.take (8 + 4 * numberAt 1 1 (from field)) (from field))
    aclAt field
      | numberAt 4 field bytes == 0 = Nothing
      | otherwise = Just (BS.take (numberAt 2 2 (from field)) (from field))

-- | The bytes of each entry of a descriptor's access control list, in
-- order, which its header counts and each entry sizes.
entriesOf :: ByteString -> [ByteString]
entriesOf bytes = split (numberAt 2 4 acl) (BS.drop aclHeaderBytes acl)
  where
    acl = BS.drop (numberAt 4 16 bytes) bytes
    split count rest
      | count <= 0 = []
      | otherwise = let size = numberAt 2 2 rest in BS.take size rest : split (count - 1 :: Int) (BS.drop size rest)

-- | The owner of a descriptor as Windows' own reading of descriptors
-- gives it.
ownerOf :: ByteString -> Maybe (Maybe Sid)
ownerOf bytes = (\(DirSecurity owner _) -> owner) <$> parseSecurityDescriptor bytes

-- ---------------------------------------------------------------------------
-- The tests
-- ---------------------------------------------------------------------------

limitTests :: [IO Bool]
limitTests =
  [ runTestM "the entry that denies the group is put first and every other entry, part and byte is kept" $
      property $
        QC.forAll (QC.elements allComLimits) $ \limit ->
          QC.forAll limitBytesGen $ \bytes ->
            case denyEffective limit groupSidForLimits (LimitBytes bytes) of
              Left refusal -> QC.counterexample (T.unpack refusal) False
              Right edited ->
                (entriesOf edited QC.=== denyEntry limit groupSidForLimits : entriesOf bytes)
                  QC..&&. (partsOf edited QC.=== partsOf bytes)
                  QC..&&. (ownerOf edited QC.=== ownerOf bytes)
                  QC..&&. (limitPlace limit (Just groupSidForLimits) (LimitBytes edited) QC.=== Right EntryEffective)
                  QC..&&. (BS.length edited QC.=== BS.length bytes + BS.length (denyEntry limit groupSidForLimits)),
    runTestM "an entry put first and taken away again leaves the value byte for byte as it was" $
      property $
        QC.forAll (QC.elements allComLimits) $ \limit ->
          QC.forAll limitBytesGen $ \bytes ->
            (denyEffective limit groupSidForLimits (LimitBytes bytes) >>= undeny limit groupSidForLimits . LimitBytes)
              QC.=== Right (ReplaceValue bytes),
    runTestM "an entry the value has behind one that allows is moved first, the others keep their order, and a value that has it with only entries that deny before it is not changed" $
      property $
        QC.forAll (QC.elements allComLimits) $ \limit ->
          QC.forAll entriesGen $ \before ->
            QC.forAll entriesGen $ \after ->
              let entry = denyEntry limit groupSidForLimits
                  effective = all isDenial before
               in QC.forAll (descriptorWith (before <> [entry] <> after)) $ \bytes ->
                    case denyEffective limit groupSidForLimits (LimitBytes bytes) of
                      Left refusal -> QC.counterexample (T.unpack refusal) False
                      Right moved ->
                        (limitPlace limit (Just groupSidForLimits) (LimitBytes bytes) QC.=== Right (if effective then EntryEffective else EntryShadowed))
                          QC..&&. (limitPlace limit (Just groupSidForLimits) (LimitBytes moved) QC.=== Right EntryEffective)
                          QC..&&. (entriesOf moved QC.=== (if effective then before <> [entry] <> after else entry : (before <> after)))
                          QC..&&. (partsOf moved QC.=== partsOf bytes)
                          QC..&&. (if effective then moved QC.=== bytes else QC.property True),
    runTestM "the entries of two groups are both in effect, whichever goes first, and taking them away in either order leaves the value as it was" $
      property $
        QC.forAll (QC.elements allComLimits) $ \limit ->
          QC.forAll limitBytesGen $ \bytes ->
            let put value sid = denyEffective limit sid (LimitBytes value)
                placeOf value sid = limitPlace limit (Just sid) (LimitBytes value)
                takeAway value sid = editedOr value <$> undeny limit sid (LimitBytes value)
                editedOr value removal = case removal of
                  ReplaceValue edited -> edited
                  NothingToRemove -> value
                groups = [groupSidForLimits, otherGroupSidForLimits]
                placed = foldM put bytes
                effectiveIn value = traverse (placeOf value) groups
             in QC.conjoin
                  [ QC.counterexample ("put in the order " <> show order) (fmap effectiveIn (placed order) QC.=== Right (Right [EntryEffective, EntryEffective]))
                      QC..&&. QC.counterexample ("put again, in the order " <> show order) ((placed order >>= \value -> foldM put value order) QC.=== placed order)
                      QC..&&. QC.counterexample ("taken away in the order " <> show order) ((placed order >>= \value -> foldM takeAway value order) QC.=== Right bytes)
                  | order <- [groups, reverse groups]
                  ],
    runTestM "a value that is absent is refused, naming it and the way to make it, by an install, and has nothing to take away" $
      property $
        QC.forAll (QC.elements allComLimits) $ \limit ->
          let refusals = [fromLeft "" (limitPlace limit (Just groupSidForLimits) LimitAbsent), fromLeft "" (denyEffective limit groupSidForLimits LimitAbsent)]
           in QC.conjoin [QC.counterexample (T.unpack refusal) (all (`T.isInfixOf` refusal) [limitValueName limit, "is absent", "Component Services", "Edit Limits", "'nova-nix daemon install' again"]) | refusal <- refusals]
                QC..&&. (undeny limit groupSidForLimits LimitAbsent QC.=== Right NothingToRemove),
    runTest "the limits keep the group out only where its entry has effect in both and no policy sets either, and each way they fail is named" $
      let installed limit = fromRight BS.empty (denyEffective limit groupSidForLimits (LimitBytes (bareLimit limit)))
          later limit = plainDescriptor [aceOf 0 0 0x1F administratorsSid, denyEntry limit groupSidForLimits]
          held values limit = maybe LimitAbsent LimitBytes (lookup limit values)
          refusal values policy = limitsRefusal groupSidForLimits (held values) (`elem` policy)
          both = [(limit, installed limit) | limit <- allComLimits]
          named limit text = maybe False (\reason -> all (`T.isInfixOf` reason) [limitValueName limit, text])
       in assertEqual "an install's own entries" Nothing (refusal both [])
            `andThen` assertEqual "no entry in a value" True (named LaunchLimit "holds no entry" (refusal [(LaunchLimit, bareLimit LaunchLimit), (AccessLimit, installed AccessLimit)] []))
            `andThen` assertEqual "the entry after another" True (named AccessLimit "after an entry that allows" (refusal [(LaunchLimit, installed LaunchLimit), (AccessLimit, later AccessLimit)] []))
            `andThen` assertEqual "a value that is absent" True (named LaunchLimit "is absent" (refusal [(AccessLimit, installed AccessLimit)] []))
            `andThen` assertEqual "a value that is no descriptor" True (named AccessLimit "MachineAccessRestriction" (refusal [(LaunchLimit, installed LaunchLimit), (AccessLimit, BS.empty)] []))
            `andThen` assertEqual "a policy value" True (named LaunchLimit "Group Policy sets" (refusal both [LaunchLimit]))
            `andThen` assertEqual "a failure of each limit, both named" [True, True] [named limit "holds no entry" (refusal [(LaunchLimit, bareLimit LaunchLimit), (AccessLimit, bareLimit AccessLimit)] []) | limit <- allComLimits]
            `andThen` assertEqual "the way out is named" True (maybe False (T.isInfixOf "nova-nix daemon install") (refusal [] [])),
    runTest "only the entry goes out of a value that holds others, and the value is replaced" $
      let limit = LaunchLimit
          extra = aceOf 0 0 0x1F localSystemSid
          withExtra = plainDescriptor [denyEntry limit groupSidForLimits, aceOf 0 0 0x1F administratorsSid, aceOf 0 0 0x0B everyoneSid, extra]
       in assertEqual "another entry besides" (Right (ReplaceValue (plainDescriptor [aceOf 0 0 0x1F administratorsSid, aceOf 0 0 0x0B everyoneSid, extra]))) (undeny limit groupSidForLimits (LimitBytes withExtra)),
    runTest "an entry that is not the install's exact entry is not taken away, and not mistaken for it" $
      let limit = LaunchLimit
          another = aceOf 1 0 0x07 groupSidForLimits
          flagged = aceOf 1 0x3 (limitDenyMask limit) groupSidForLimits
          allowed = aceOf 0 0 (limitDenyMask limit) groupSidForLimits
          values = [LimitBytes (plainDescriptor [entry]) | entry <- [another, flagged, allowed]]
       in assertEqual "none of them is the entry" (replicate 3 (Right EntryMissing)) [limitPlace limit (Just groupSidForLimits) value | value <- values]
            `andThen` assertEqual "none is taken away" (replicate 3 (Right NothingToRemove)) [undeny limit groupSidForLimits value | value <- values],
    runTest "a value that is not a descriptor COM can use is refused, each for its reason, and never changed" $
      let limit = LaunchLimit
          good = plainDescriptor [aceOf 0 0 0x1F administratorsSid]
          refusalOf bytes = fromLeft "" (limitPlace limit (Just groupSidForLimits) (LimitBytes bytes))
          mentions needle bytes = T.isInfixOf needle (refusalOf bytes)
          unchanged bytes = isLeft (denyEffective limit groupSidForLimits (LimitBytes bytes)) && isLeft (undeny limit groupSidForLimits (LimitBytes bytes))
          withControl flags = descriptorOf flags [(DaclPart, Just (aclBytes [] 0), 0)]
          withEntries = plainDescriptor
          nullDacl = BS.take 16 good <> littleEndian 4 0 <> BS.drop 20 good
          pastEnd = BS.take 22 good <> littleEndian 2 60000 <> BS.drop 24 good
          partInside = BS.take 4 good <> littleEndian 4 (fromIntegral (descriptorHeaderBytes + aclHeaderBytes)) <> BS.drop 8 good
          badSid = BS.pack [0, 0] <> littleEndian 2 (fromIntegral (aceHeaderBytes + 12)) <> littleEndian 4 0x1F <> BS.pack [9, 1, 0, 0, 0, 0, 0, 5, 32, 0, 0, 0]
          short = BS.take 12 good
          -- A part whose offset leaves it too few bytes: an owner, a group, a
          -- system access list whose header is cut off, and one whose size
          -- reaches past the end.
          withField field offset bytes = BS.take field bytes <> littleEndian 4 (fromIntegral offset) <> BS.drop (field + 4) bytes
          badOwner = withField 4 (BS.length good - 2) good
          badGroup = withField 8 (BS.length good - 2) good
          cutSacl = withField 12 (BS.length good - 4) good
          oversized = good <> BS.pack [2, 0, 0xFF, 0xFF, 0, 0, 0, 0]
          longSacl = withField 12 (BS.length good) oversized
          cases =
            [ ("is shorter than a security descriptor's header", short),
              ("not a self-relative", withControl daclPresentFlag),
              ("has no access list", withControl selfRelativeFlag),
              ("null access list", nullDacl),
              ("runs past", pastEnd),
              ("inside its access list", partInside),
              ("old format", withEntries [aceOf 0 0 0x1 administratorsSid]),
              ("COM_RIGHTS_EXECUTE", withEntries [aceOf 0 0 0x2 administratorsSid]),
              ("neither allows nor denies", withEntries [aceOf 2 0 0x1F administratorsSid]),
              ("not one", withEntries [badSid]),
              ("an owner that is not a SID", badOwner),
              ("a group that is not a SID", badGroup),
              ("system access list whose header", cutSacl),
              ("system access list that runs past", longSacl)
            ]
       in assertEqual "each is named and says why" (map (const True) cases) [mentions reason bytes | (reason, bytes) <- cases]
            `andThen` assertEqual "each names the value" (map (const True) cases) [T.isInfixOf (limitValueName limit) (refusalOf bytes) | (_, bytes) <- cases]
            `andThen` assertEqual "none is changed, by an install or an uninstall" (map (const True) cases) [unchanged bytes | (_, bytes) <- cases],
    runTest "a value of another registry type is refused, and one with no room for another entry is" $
      let limit = AccessLimit
          crowded = plainDescriptor (replicate 3276 (aceOf 0 0 0x7 localSystemSid))
       in assertEqual "another type" True (either (T.isInfixOf "not a binary value") (const False) (limitPlace limit Nothing (LimitOtherType 1)))
            `andThen` assertEqual "refused to change" True (isLeft (denyEffective limit groupSidForLimits (LimitOtherType 4)))
            `andThen` assertEqual "a list too large for another entry" True (either (T.isInfixOf "too large") (const False) (denyEffective limit groupSidForLimits (LimitBytes crowded)))
            `andThen` assertEqual "an absent value is refused whether or not there is a group" True (isLeft (limitPlace limit Nothing LimitAbsent)),
    runTest "the entry denies every right of its limit, and the limits are the values COM reads" $
      assertEqual "launch" 0x1F (limitDenyMask LaunchLimit)
        `andThen` assertEqual "access" 0x07 (limitDenyMask AccessLimit)
        `andThen` assertEqual "names" ["MachineLaunchRestriction", "MachineAccessRestriction"] (map limitValueName allComLimits)
        `andThen` assertEqual "an entry is a denial with no flags, of the size its SID makes it" (BS.pack [1, 0, fromIntegral (aceHeaderBytes + BS.length (sidBytes groupSidForLimits)), 0, 0x1F, 0, 0, 0]) (BS.take 8 (denyEntry LaunchLimit groupSidForLimits)),
    runTestM "a SID's bytes read back as the SID in a descriptor's owner, whatever its authority" $
      property $
        QC.forAll sidGen $ \sid ->
          ownerOf (descriptorOf plainControl [(OwnerPart, Just (sidBytes sid), 0), (DaclPart, Just (aclBytes [] 0), 0)]) QC.=== Just (Just sid)
  ]
