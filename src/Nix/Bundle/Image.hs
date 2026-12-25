-- | The DLLs that a Windows program or DLL asks for, and the names that they
-- were linked by.
--
-- A program that was linked with a slot for each DLL can ask for the DLL by
-- its path in the store.  The @.dllpath@ section, format version 3, says where
-- each slot is and which name the linker put there.  'revert' puts that name
-- back, after which Windows looks for the DLL in the folder of the program
-- that runs.
--
-- Everything here is a function of a file's bytes, which are not trusted: a
-- size or a place that the file gives is held against what the file has.
module Nix.Bundle.Image
  ( -- * Reading
    Image,
    imageKind,
    imageImports,
    imageStartImports,
    imageFirstUseImports,
    ImageKind (..),
    readImage,

    -- * Putting the names back
    revert,
  )
where

import Control.Monad (guard, unless, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAsciiUpper, toLower)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)

-- ---------------------------------------------------------------------------
-- What an image holds
-- ---------------------------------------------------------------------------

-- | A file in the format of Windows' programs and DLLs.
data Image = Image
  { -- | Whether Windows starts the file or loads it into a program.
    imageKind :: !ImageKind,
    imageSignature :: !Signature,
    -- | Where the checksum is in the file.
    imageChecksum :: !Int,
    -- | Each DLL the file names, in the order of the table it is in.
    importsOfImage :: !(PerTable [Import])
  }

-- | What Windows does with an image.
data ImageKind
  = -- | Windows starts it, and its folder is where DLLs are looked for.
    Program
  | -- | A program loads it.
    Library
  deriving (Eq, Show)

-- | Whether a file carries a signature, which a change of its bytes breaks.
data Signature = Signed | Unsigned
  deriving (Eq)

-- | A DLL that an image names, with the slot the name is in if it has one.
data Import = Import !ByteString !(Maybe Slot)

-- | Room in the file for the name of a DLL.
data Slot = Slot
  { slotOffset :: !Int,
    slotSize :: !Int,
    -- | The name the linker put here.
    slotLinked :: !ByteString
  }

-- | The name or path of each DLL the image asks for, the ones that load with
-- it before the ones that load at their first use.
imageImports :: Image -> [ByteString]
imageImports = map importName . allImports

-- | The 'imageImports' that load with the image.
imageStartImports :: Image -> [ByteString]
imageStartImports = map importName . loadedAtStart . importsOfImage

-- | The 'imageImports' that load when the image first uses them.
imageFirstUseImports :: Image -> [ByteString]
imageFirstUseImports = map importName . loadedAtFirstUse . importsOfImage

importName :: Import -> ByteString
importName (Import name _) = name

allImports :: Image -> [Import]
allImports image = loadedAtStart (importsOfImage image) <> loadedAtFirstUse (importsOfImage image)

-- ---------------------------------------------------------------------------
-- Reading
-- ---------------------------------------------------------------------------

-- | What the headers of an image say.
data Headers = Headers
  { headersKind :: !ImageKind,
    headersSignature :: !Signature,
    headersChecksum :: !Int,
    headersSections :: ![Section],
    -- | The addresses of the two import tables, zero for one that is not
    -- there.
    headersTables :: !(PerTable Int),
    -- | The address that a 32-bit image is linked for.
    headersBase :: !(Maybe Int)
  }

-- | One value for each of the two import tables.
data PerTable a = PerTable
  { loadedAtStart :: !a,
    loadedAtFirstUse :: !a
  }

-- | A part of an image: its name, its address, and what the file holds of it.
data Section = Section
  { sectionName :: !ByteString,
    sectionAddress :: !Int,
    sectionOffset :: !Int,
    sectionBytes :: !ByteString
  }

-- | A DLL in an import table: the address of the entry, the address of the
-- name, and the name.
data Descriptor = Descriptor !Int !Int !ByteString

-- | An image, or nothing for a file that is not one.  A refusal says what is
-- wrong with the file and leaves its name to the caller.
readImage :: ByteString -> Either Text (Maybe Image)
readImage bytes = traverse (readFrom bytes) (signaturePlace bytes)

-- | Where the image's signature is, in a file that has one.
signaturePlace :: ByteString -> Maybe Int
signaturePlace bytes = do
  guard ("MZ" `BS.isPrefixOf` bytes)
  place <- u32 signaturePointer bytes
  guard ("PE\0\0" `BS.isPrefixOf` BS.drop place bytes)
  pure place
  where
    signaturePointer = 0x3c

readFrom :: ByteString -> Int -> Either Text Image
readFrom bytes place = do
  headers <- orRefuse "has headers that are cut short or of an unknown kind" (readHeaders bytes place)
  atStart <- startDescriptors headers
  atFirstUse <- firstUseDescriptors headers
  slots <- readSlots headers (PerTable atStart atFirstUse)
  let imports table = [Import name (Map.lookup address slots) | Descriptor address _ name <- table]
  pure
    Image
      { imageKind = headersKind headers,
        imageSignature = headersSignature headers,
        imageChecksum = headersChecksum headers,
        importsOfImage = PerTable (imports atStart) (imports atFirstUse)
      }

-- | The headers after the signature at this place: the file header, the
-- optional header, which every image has, and the table of sections.
readHeaders :: ByteString -> Int -> Maybe Headers
readHeaders bytes place = do
  sectionCount <- u16 (place + 6) bytes
  optionalSize <- u16 (place + 20) bytes
  characteristics <- u16 (place + 22) bytes
  let optional = BS.take optionalSize (BS.drop optionalPlace bytes)
  guard (BS.length optional == optionalSize)
  magic <- u16 0 optional
  (base, directories) <- case magic of
    0x10b -> (\linkedFor -> (Just linkedFor, 96)) <$> u32 28 optional
    0x20b -> Just (Nothing, 112)
    _ -> Nothing
  directoryCount <- u32 (directories - 4) optional
  sections <- traverse (section . (optionalPlace + optionalSize +) . (sectionHeaderSize *)) [0 .. sectionCount - 1]
  let -- A field of a directory, zero for a directory the image leaves out.
      directory index field
        | index < directoryCount = fromMaybe 0 (u32 (directories + 8 * index + field) optional)
        | otherwise = 0
      addressOf index = directory index 0
      sizeOf index = directory index 4
  pure
    Headers
      { headersKind = if characteristics .&. libraryFlag == 0 then Program else Library,
        headersSignature = if sizeOf certificates == 0 then Unsigned else Signed,
        headersChecksum = optionalPlace + 64,
        headersSections = sections,
        headersTables = PerTable (addressOf startImports) (addressOf firstUseImports),
        headersBase = base
      }
  where
    optionalPlace = place + 24
    libraryFlag = 0x2000
    -- The directories read here, by their number in every image.
    startImports = 1
    certificates = 4
    firstUseImports = 13
    sectionHeaderSize = 40
    section offset = do
      let header = BS.take sectionHeaderSize (BS.drop offset bytes)
      size <- u32 8 header
      address <- u32 12 header
      fileSize <- u32 16 header
      fileOffset <- u32 20 header
      let held = if size == 0 then fileSize else min size fileSize
      pure (Section (BS.take 8 header) address fileOffset (BS.take held (BS.drop fileOffset bytes)))

-- | The most DLLs that are read from one table, so that a file made to be
-- slow to read is refused.
maxDescriptors :: Int
maxDescriptors = 4096

-- | The most bytes that a slot can have, and so a name with the NUL after it.
maxSlotSize :: Int
maxSlotSize = 65536

-- | Where an address is in the file, with what the file holds from there to
-- the end of the section.
atAddress :: Headers -> Int -> Maybe (Int, ByteString)
atAddress headers address =
  listToMaybe
    [ (sectionOffset section + within, BS.drop within (sectionBytes section))
    | section <- headersSections headers,
      let within = address - sectionAddress section,
      within >= 0,
      within < BS.length (sectionBytes section)
    ]

-- | The DLLs that load with the image.  As Windows reads the table, it ends
-- at an entry with no name or no addresses to fill in.
startDescriptors :: Headers -> Either Text [Descriptor]
startDescriptors headers = descriptors headers 20 nameOf (loadedAtStart (headersTables headers))
  where
    nameOf entry = do
      name <- u32 12 entry
      addresses <- u32 16 entry
      pure (if addresses == 0 then 0 else name)

-- | The DLLs that load at their first use.  An entry of a 32-bit image can
-- give its name's address in memory rather than from the image's start.
firstUseDescriptors :: Headers -> Either Text [Descriptor]
firstUseDescriptors headers = descriptors headers 32 nameOf (loadedAtFirstUse (headersTables headers))
  where
    nameOf entry = do
      attributes <- u32 0 entry
      name <- u32 4 entry
      pure $ case headersBase headers of
        Just base | name /= 0, attributes .&. 1 == 0 -> name - base
        _ -> name

-- | The entries of the import table at this address, each of this size, up to
-- the first whose name's address is zero.
descriptors :: Headers -> Int -> (ByteString -> Maybe Int) -> Int -> Either Text [Descriptor]
descriptors _ _ _ 0 = Right []
descriptors headers size nameOf table = do
  (_, bytes) <- orRefuse "has an import table outside its sections" (atAddress headers table)
  entries maxDescriptors table bytes
  where
    entries :: Int -> Int -> ByteString -> Either Text [Descriptor]
    entries left address bytes = do
      nameAddress <- orRefuse "has an import table without an end" (guard (left > 0 && BS.length bytes >= size) *> nameOf bytes)
      if nameAddress == 0
        then Right []
        else do
          name <- orRefuse "imports a DLL whose name cannot be read" (atAddress headers nameAddress >>= terminated . snd)
          let !found = Descriptor address nameAddress (BS.copy name)
          (found :) <$> entries (left - 1) (address + size) (BS.drop size bytes)

-- | The slots that the image's @.dllpath@ section tells of, by the address of
-- the entry that each belongs to.
readSlots :: Headers -> PerTable [Descriptor] -> Either Text (Map Int Slot)
readSlots headers tables = case filter ((== ".dllpath") . sectionName) (headersSections headers) of
  [] -> Right Map.empty
  [section] -> do
    let body = sectionBytes section
    (version, size, startCount, firstUseCount) <- orRefuse cutShort ((,,,) <$> u32 0 body <*> u32 4 body <*> u32 8 body <*> u32 12 body)
    unless (version == readVersion) (Left ("has a .dllpath section of version " <> shown version <> ", and this nova-nix reads version " <> shown readVersion))
    unless (size >= 2 && size <= maxSlotSize) (Left ("has a .dllpath section with slots of " <> shown size <> " bytes"))
    let count = startCount + firstUseCount
        (places, names) = BS.splitAt (entrySize * count) (BS.drop headerSize body)
    unless (BS.length places == entrySize * count && BS.count 0 names >= count) (Left cutShort)
    let entries = zip (chunks count places) (BS.split 0 names)
        (start, firstUse) = splitAt startCount entries
    Map.fromList <$> ((<>) <$> traverse (slot size (loadedAtStart tables)) start <*> traverse (slot size (loadedAtFirstUse tables)) firstUse)
  _ -> Left "has more than one .dllpath section"
  where
    cutShort = "has a .dllpath section that is cut short"
    readVersion = 3
    headerSize = 16
    entrySize = 8
    chunks count places = [BS.take entrySize (BS.drop (entrySize * index) places) | index <- [0 .. count - 1]]
    slot size table = readSlot headers size (Map.fromList [(address, named) | named@(Descriptor address _ _) <- table])
    shown = T.pack . show

-- | The slot of one entry of the @.dllpath@ section, held against the import
-- table: the slot is where the table's own entry has its name, and what it
-- holds is the linked name or a path that ends in it, with zeros after it.
readSlot :: Headers -> Int -> Map Int Descriptor -> (ByteString, ByteString) -> Either Text (Int, Slot)
readSlot headers size table (entry, linked) = orRefuse ("has a .dllpath section that does not match its imports at " <> shownName linked) $ do
  slotAddress <- u32 0 entry
  address <- u32 4 entry
  Descriptor _ nameAddress name <- Map.lookup address table
  guard (nameAddress == slotAddress)
  (offset, bytes) <- atAddress headers slotAddress
  let held = BS.take size bytes
  guard (BS.length held == size && BS.length name < size)
  guard (BS.all (== 0) (BS.drop (BS.length name) held))
  guard (not (BS.null linked) && lowerCase (fileName name) == lowerCase linked)
  pure (address, Slot offset size (BS.copy linked))
  where
    fileName = BC.takeWhileEnd (`notElem` ['\\', '/'])
    lowerCase = BC.map (\c -> if isAsciiUpper c then toLower c else c)

-- ---------------------------------------------------------------------------
-- Putting the names back
-- ---------------------------------------------------------------------------

-- | The file with the name the linker put in each slot whose path the
-- predicate picks, and with a checksum that is right again if the file has
-- one.  A file that is no image, or in which the predicate picks nothing, is
-- as it was.  A refusal says what is wrong with the file and leaves its name to
-- the caller.
revert :: (ByteString -> Bool) -> ByteString -> Either Text ByteString
revert picks bytes = maybe (Right bytes) revertImage =<< readImage bytes
  where
    revertImage image = do
      changes <- traverse slotOf [found | found@(Import name _) <- allImports image, picks name]
      if null changes then Right bytes else changed image changes
    slotOf (Import name slot) = orRefuse ("imports " <> shownName name <> " and has no slot to put the DLL's own name back in") slot
    changed image slots = do
      when (imageSignature image == Signed) (Left "is signed, and to put the names of its DLLs back would break the signature")
      let named = withParts [(slotOffset slot, filled slot) | slot <- slots] bytes
          reverted = withChecksum (imageChecksum image) named
          expected = [maybe name slotLinked (guard (picks name) *> slot) | Import name slot <- allImports image]
      -- Slots that share a byte, or that lie over the tables, give an image
      -- that does not read back as the one that was meant, or not at all.
      unless (BS.length reverted == BS.length bytes && (fmap imageImports <$> readImage reverted) == Right (Just expected)) (Left "has slots that overlap")
      pure reverted
    filled slot = slotLinked slot <> BS.replicate (slotSize slot - BS.length (slotLinked slot)) 0

-- | The bytes with each of these parts in place of what is at its offset.
withParts :: [(Int, ByteString)] -> ByteString -> ByteString
withParts parts bytes = BS.concat (go 0 (Map.toAscList (Map.fromList parts)))
  where
    go place [] = [BS.drop place bytes]
    go place ((offset, part) : rest) = BS.take (offset - place) (BS.drop place bytes) : part : go (offset + BS.length part) rest

-- | The image with the checksum at this place computed again, or as it is
-- where the linker wrote none, which is a zero.
withChecksum :: Int -> ByteString -> ByteString
withChecksum place bytes = case u32 place bytes of
  Just written | written /= 0 -> withParts [(place, littleEndian (imageSum without))] bytes
  _ -> bytes
  where
    without = withParts [(place, littleEndian 0)] bytes
    littleEndian :: Int -> ByteString
    littleEndian value = BS.pack [fromIntegral ((value `shiftR` shift) .&. 0xff) | shift <- [0, 8, 16, 24]]

-- | The checksum of an image whose checksum field is zero: its 16-bit words
-- added up, with each carry added back, and then its size.
imageSum :: ByteString -> Int
imageSum bytes = folded (BS.foldr' (\byte total -> folded (fromIntegral byte + total `shiftL` 8)) 0 bytes) + BS.length bytes
  where
    folded total = (total .&. 0xffff) + (total `shiftR` 16)

-- ---------------------------------------------------------------------------
-- Bytes
-- ---------------------------------------------------------------------------

-- | The little-endian number of two bytes at an offset.
u16 :: Int -> ByteString -> Maybe Int
u16 = unsigned 2

-- | The little-endian number of four bytes at an offset.
u32 :: Int -> ByteString -> Maybe Int
u32 = unsigned 4

-- | The little-endian number of this many bytes, four at most, at an offset,
-- if the bytes are there.
unsigned :: Int -> Int -> ByteString -> Maybe Int
unsigned width offset bytes
  | offset < 0 || BS.length field < width = Nothing
  | otherwise = Just (BS.foldr' (\byte value -> value `shiftL` 8 .|. fromIntegral byte) 0 field)
  where
    field = BS.take width (BS.drop offset bytes)

-- | A name up to the NUL that ends it, if there is a name and a NUL.
terminated :: ByteString -> Maybe ByteString
terminated bytes = do
  size <- BS.elemIndex 0 (BS.take maxSlotSize bytes)
  guard (size > 0)
  pure (BS.take size bytes)

-- | A name as a message shows it.
shownName :: ByteString -> Text
shownName = TE.decodeUtf8With lenientDecode

orRefuse :: Text -> Maybe a -> Either Text a
orRefuse refusal = maybe (Left refusal) Right
