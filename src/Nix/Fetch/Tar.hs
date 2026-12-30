-- | The entries of a tar archive, read as libarchive's tar reader reads
-- them, the reader upstream's tarball fetcher unpacks with.
--
-- The reader is a pure machine fed chunks, so an archive is read as it
-- arrives: only a header, or the body of a header that names the next
-- entry, is ever held whole, a pax body is read a record at a time, and a
-- file's contents pass through as slices of the chunks fed.  It reads the
-- formats libarchive reads for source archives: v7, ustar with its prefix,
-- GNU with its long names, and pax extended headers.  A pax global header
-- is read for the attributes libarchive refuses in one and applies to
-- nothing, a GNU volume label is passed over, and a Solaris ACL header's
-- body is skipped unparsed.  A sparse member is refused, since nothing
-- here rebuilds its holes.  A caller that reports what it may not have seen
-- is told of a member whose headers are not written plainly, which another
-- program may read differently ('TarDisputed'), and of what follows the end
-- ('TarDone').
--
-- Names and link targets are bytes, as the archive carries them, and are
-- copies, so an entry does not keep alive the chunk it was read from.
module Nix.Fetch.Tar
  ( TarEntry (..),
    TarNode (..),
    TarFailure (..),
    TarStep (..),
    FileStep (..),
    tarReader,
    bidsAsTar,
    meantAsTar,

    -- * Shared with the zip reader
    cString,
    truncatedInput,
  )
where

import Control.Applicative ((<|>))
import Data.Bits (bit, complement, shiftL, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Int (Int64, Int8)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64, Word8)
import Nix.Fetch.Url (bytesToTextLossy)
import Nix.Store.ExecBit (ownerExecuteBit)

-- ---------------------------------------------------------------------------
-- Entries and events
-- ---------------------------------------------------------------------------

-- | One entry, once every header naming it is read.
data TarEntry = TarEntry
  { -- | The path, as the archive names it.
    tarPath :: !ByteString,
    -- | The owner's execute bit of the entry's mode.
    tarExecutable :: !Bool,
    -- | When the entry was last modified, in seconds since the epoch.
    tarModified :: !Int64,
    -- | What libarchive warns of while reading the entry's headers: the
    -- last warning, as its error string holds only the last.
    tarWarning :: !(Maybe Text)
  }
  deriving (Eq, Show)

-- | An entry that is not a regular file.
data TarNode
  = TarDirectory
  | TarSymlink !ByteString
  | -- | A hard link to the entry the path names.
    TarHardLink !ByteString
  | -- | A device, a FIFO or an entry of no type a tree holds, by the file type
    -- libarchive gives it, 0 where it gives none.
    TarSpecial !Int
  deriving (Eq, Show)

-- | Why an archive stopped reading, in libarchive's words.
data TarFailure
  = -- | No format reader takes the input, so libarchive refuses to open it.
    TarUnrecognized
  | -- | A header, with the name the entry has so far, if it has one.
    TarHeaderFailure !(Maybe ByteString) !Text
  | -- | A regular file's contents.
    TarDataFailure !Text
  deriving (Eq, Show)

-- | The reader between entries.  Hand 'TarAwait' the next chunk, the
-- empty chunk meaning the end of input.  The continuations of 'TarFile',
-- 'TarOther' and 'TarDisputed' are lazy, so an entry is handed over before
-- the next is worked out.
data TarStep
  = TarAwait !(ByteString -> TarStep)
  | -- | A regular file of the given size, whose contents follow.
    TarFile !TarEntry !Word64 FileStep
  | TarOther !TarEntry !TarNode TarStep
  | -- | The headers of the member of this name, which has been read as
    -- libarchive reads it, are not written plainly, so another tar program may
    -- read it differently and find other files in it or after it.  Plain
    -- headers are such as tar programs write: only a file has bytes, none of
    -- its names is a directory's, its size is the same wherever it is given,
    -- and no field or record is malformed.  Headers that no member follows
    -- are named by the last of them.
    TarDisputed !ByteString TarStep
  | -- | The end of the archive, with what the last chunk fed holds after the
    -- first block of the end-of-archive mark.  The input after it is not read,
    -- as libarchive reads nothing past the mark.
    TarDone !ByteString
  | TarFail !TarFailure

-- | The reader inside a regular file's contents, which pass through as
-- slices of the chunks fed.
data FileStep
  = FileAwait !(ByteString -> FileStep)
  | FileChunk !ByteString FileStep
  | -- | The contents are complete, and the archive goes on.
    FileEnd TarStep
  | FileFail !TarFailure

-- | The reader at the start of an archive.
tarReader :: TarStep
tarReader = headers FirstHeader FormatOld noPending BS.empty

-- ---------------------------------------------------------------------------
-- Layout
-- ---------------------------------------------------------------------------

-- | Every header is one block, and every body is padded to whole blocks.
blockBytes :: Int
blockBytes = 512

-- | The bytes that pad a body of the given size to whole blocks.
paddingOf :: Int64 -> Int64
paddingOf size = negate size .&. fromIntegral (blockBytes - 1)

-- | A header field, by its offset and width in the ustar layout.
data Field = Field !Int !Int

nameField, modeField, uidField, gidField, sizeField, mtimeField, checksumField, linkNameField, magicField, versionField, devMajorField, devMinorField, prefixField, unusedField :: Field
nameField = Field 0 100
modeField = Field 100 8
uidField = Field 108 8
gidField = Field 116 8
sizeField = Field 124 12
mtimeField = Field 136 12
checksumField = Field 148 8
linkNameField = Field 157 100
magicField = Field 257 6
versionField = Field 263 2
devMajorField = Field 329 8
devMinorField = Field 337 8
prefixField = Field 345 155
unusedField = Field 500 12

-- | The fields that hold a number, apart from the checksum.
numberFields :: [Field]
numberFields = [modeField, uidField, gidField, sizeField, mtimeField, devMajorField, devMinorField]

-- | Where the type flag is.
typeFlagOffset :: Int
typeFlagOffset = 156

-- | The bytes of a field.
fieldBytes :: Field -> ByteString -> ByteString
fieldBytes (Field offset width) = BS.take width . BS.drop offset

-- | A string field, to its first NUL.
fieldString :: Field -> ByteString -> ByteString
fieldString field = cString . fieldBytes field

-- | A numeric field, as libarchive reads one.
fieldNumber :: Field -> ByteString -> Int64
fieldNumber field = tarNumber . fieldBytes field

-- | The type flag of a header.
typeFlag :: ByteString -> Word8
typeFlag block = fromMaybe 0 (BS.indexMaybe block typeFlagOffset)

-- | The magic and version a POSIX ustar header carries.
ustarMagic, ustarVersion :: ByteString
ustarMagic = "ustar\0"
ustarVersion = "00"

-- | The magic and version GNU tar writes, eight bytes together.
gnuMagic, gnuVersion :: ByteString
gnuMagic = "ustar "
gnuVersion = " \0"

-- | Which writer a header's magic names, as libarchive tells them apart:
-- GNU's whole eight bytes, then the five that POSIX's begins with.
data Variant = VariantGnu | VariantUstar | VariantOld

variantOf :: ByteString -> Variant
variantOf block
  | hasGnuMagic block = VariantGnu
  | BS.take ustarStemBytes (fieldBytes magicField block) == BS.take ustarStemBytes ustarMagic = VariantUstar
  | otherwise = VariantOld
  where
    ustarStemBytes = 5

hasGnuMagic, hasUstarMagic :: ByteString -> Bool
hasGnuMagic block = fieldBytes magicField block == gnuMagic && fieldBytes versionField block == gnuVersion
hasUstarMagic block = fieldBytes magicField block == ustarMagic && fieldBytes versionField block == ustarVersion

-- | The path a header names: a ustar header's prefix and name joined by a
-- slash unless the prefix ends in one, and otherwise the name.  A GNU
-- header holds times where ustar's prefix is, so it has none.
headerPath :: ByteString -> ByteString
headerPath block = case (variantOf block, BS.unsnoc prefix) of
  (VariantUstar, Just (_, lastByte))
    | lastByte == slash -> prefix <> name
    | otherwise -> BS.snoc prefix slash <> name
  _ -> name
  where
    prefix = fieldString prefixField block
    name = fieldString nameField block

-- | Whether a name ends in a slash, as a directory's does.
endsInSlash :: ByteString -> Bool
endsInSlash = maybe False ((== slash) . snd) . BS.unsnoc

-- | Whether a header's own name is a directory's, and not a longer name cut
-- off at a slash, as one that fills the field may be.
namesDirectory :: ByteString -> Bool
namesDirectory block = endsInSlash (headerPath block) && BS.length (fieldString nameField block) < width
  where
    Field _ width = nameField

-- ---------------------------------------------------------------------------
-- Numbers
-- ---------------------------------------------------------------------------

-- | Whether a byte is an octal digit, or one that fills up a number's field.
isOctal, isPadding :: Word8 -> Bool
isOctal c = c >= zero && c <= seven
isPadding c = c == space || c == 0

-- | A numeric field as libarchive reads it: base 256 when its first byte
-- has the high bit set, as GNU tar writes a value octal cannot hold, and
-- otherwise octal.
tarNumber :: ByteString -> Int64
tarNumber bytes = case BS.uncons bytes of
  Just (lead, _) | testBit lead 7 -> base256 bytes
  _ -> baseN 8 bytes

-- | A number in a base: leading spaces and tabs, an optional minus sign,
-- then digits to the first byte that is not one, saturating on overflow.
baseN :: Integer -> ByteString -> Int64
baseN base bytes = go 0 digits
  where
    trimmed = BS.dropWhile (\b -> b == space || b == tab) bytes
    (sign, digits) = case BS.uncons trimmed of
      Just (b, rest) | b == minus -> (-1, rest)
      _ -> (1, trimmed)
    go :: Integer -> ByteString -> Int64
    go !acc rest = case BS.uncons rest of
      Just (b, more) | b >= zero && toInteger (b - zero) < base -> step (acc * base + sign * toInteger (b - zero)) more
      _ -> fromInteger acc
    step next more
      | next > toInteger (maxBound :: Int64) = maxBound
      | next < toInteger (minBound :: Int64) = minBound
      | otherwise = go next more

-- | A base-256 number: a big-endian two's complement value whose first byte's
-- high bit is the base-256 marker, saturating where it overflows 64 bits.
base256 :: ByteString -> Int64
base256 bytes = case BS.uncons bytes of
  Nothing -> 0
  Just (lead, rest)
    | testBit lead 6 -> fit 0xff (complement 0) (lead .|. 0x80) rest (BS.length bytes)
    | otherwise -> fit 0 0 (lead .&. 0x7f) rest (BS.length bytes)
  where
    fit :: Word8 -> Word64 -> Word8 -> ByteString -> Int -> Int64
    fit signByte start c rest count
      | count > int64Bytes = case BS.uncons rest of
          Just (next, more) | c == signByte -> fit signByte start next more (count - 1)
          _ -> saturated signByte
      | (c `xor` signByte) .&. 0x80 /= 0 = saturated signByte
      | otherwise = fromIntegral (BS.foldl' shiftIn (shiftIn start c) rest)
    saturated signByte = if signByte == 0 then maxBound else minBound
    shiftIn acc b = shiftL acc 8 .|. fromIntegral b
    int64Bytes = 8

-- ---------------------------------------------------------------------------
-- Header checks
-- ---------------------------------------------------------------------------

-- | Whether bytes are all zeros, as the end-of-archive mark is and what
-- follows a string in its field.
allZeros :: ByteString -> Bool
allZeros = BS.all (== 0)

-- | libarchive's checksum test: the field holds octal, and equals the sum
-- of the header's bytes with the field read as spaces, the bytes unsigned
-- as POSIX says or signed as some old writers summed them.
checksumValid :: ByteString -> Bool
checksumValid block = BS.all octalOrPadding stored && baseN 8 stored `elem` [unsignedSum block, signedSum block]
  where
    stored = fieldBytes checksumField block
    octalOrPadding c = isPadding c || isOctal c

-- | The sums of a header's bytes that 'checksumValid' compares with.
unsignedSum, signedSum :: ByteString -> Int64
unsignedSum = headerSum fromIntegral
signedSum = headerSum (\b -> fromIntegral (fromIntegral b :: Int8))

-- | The sum of what each byte of a header counts for, the checksum field
-- read as spaces.
headerSum :: (Word8 -> Int64) -> ByteString -> Int64
headerSum counted block = BS.foldl' (\acc b -> acc + counted b) fieldAsSpaces outside
  where
    Field offset width = checksumField
    outside = BS.take offset block <> BS.drop (offset + width) block
    fieldAsSpaces = fromIntegral width * fromIntegral space

-- | Whether bytes start with a block meant as a tar header, though libarchive
-- may not take it as an archive's first: one with the magic of POSIX's ustar
-- format or of GNU's, or with the right checksum, however that is written.
-- Tar programs read the field as base 256, from its first octal digit, or as
-- all the digits before a NUL, whatever is between them.
meantAsTar :: ByteString -> Bool
meantAsTar bytes = hasMagic || (BS.length block == blockBytes && any (`elem` [unsignedSum block, signedSum block]) readings)
  where
    block = BS.take blockBytes bytes
    hasMagic = case variantOf block of
      VariantOld -> False
      VariantGnu -> True
      VariantUstar -> True
    stored = fieldBytes checksumField block
    readings = [tarNumber stored, baseN 8 (BS.dropWhile (not . isOctal) stored), baseN 8 (BS.filter isOctal (cString stored))]

-- | Whether libarchive's tar bidder takes a header: a valid checksum, a
-- type flag that is NUL or alphanumeric, and number fields that are base
-- 256 or octal with only padding after.
bidsAsTar :: ByteString -> Bool
bidsAsTar block =
  checksumValid block
    && (flag == 0 || isAlphaNumeric flag)
    && all (validNumber . (`fieldBytes` block)) numberFields
  where
    flag = typeFlag block
    isAlphaNumeric c = (c >= zero && c <= nine) || (c >= upperA && c <= upperZ) || (c >= lowerA && c <= lowerZ)
    validNumber bytes = case BS.uncons bytes of
      Just (marker, _) | marker == 0x80 || marker == 0xff || marker == 0 -> True
      _ -> plainOctal bytes

-- | Whether a field is octal digits with only spaces before them and only
-- spaces and NULs after.
plainOctal :: ByteString -> Bool
plainOctal = BS.all isPadding . BS.dropWhile isOctal . BS.dropWhile (== space)

-- | Whether a field holds plain octal, or base 256 that a double holds
-- exactly, as some programs keep a number.  From other bytes one program takes
-- the octal digits they start with, and another takes 8 and 9 too, reads on
-- past a leading NUL or refuses the header.
plainNumber :: ByteString -> Bool
plainNumber bytes = case BS.uncons bytes of
  Just (marker, _) | marker == 0x80 || marker == 0xff -> number >= negate doubleLimit && number <= doubleLimit
  _ -> plainOctal bytes
  where
    number = tarNumber bytes
    doubleLimit = bit 53

-- | Whether a header is written plainly, as tar programs write one: with
-- POSIX's magic, GNU's or none, plain numbers, the unsigned checksum, a name,
-- and a link target if it is a link's and only then.  A program that refuses
-- a header libarchive takes, and looks for the next in the block after it,
-- finds headers in what is a file's contents to libarchive.  The checksum
-- ends inside its field, since a program may read on into the type flag.
plainHeader :: ByteString -> Bool
plainHeader block =
  (hasUstarMagic block || hasGnuMagic block || allZeros (fieldBytes magicField block <> fieldBytes versionField block))
    && allZeros (fieldBytes unusedField block)
    && plainOctal checksum
    && maybe False (isPadding . snd) (BS.unsnoc checksum)
    && baseN 8 checksum == unsignedSum block
    && all (plainNumber . (`fieldBytes` block)) numberFields
    && not (BS.null (fieldString nameField block))
    && BS.null (fieldString linkNameField block) == (typeFlag block `notElem` [hardLinkFlag, symlinkFlag])
  where
    checksum = fieldBytes checksumField block

-- | Whether the bidder scores a header past 50, the threshold above which
-- it takes a ustar header as the start of a tar archive and a hard link
-- keeps no body: the header is taken, and carries POSIX's or GNU's magic.
bidsAsHeader :: ByteString -> Bool
bidsAsHeader block = bidsAsTar block && (hasUstarMagic block || hasGnuMagic block)

-- ---------------------------------------------------------------------------
-- The header sequence
-- ---------------------------------------------------------------------------

-- | Whether a header is the archive's first, where libarchive decides the
-- input is a tar archive at all.
data Position = FirstHeader | LaterHeader

-- | The format libarchive records the archive as, as the last header
-- sets it: it decides whether a hard link's size counts.
data Format = FormatOld | FormatUstar | FormatGnu | FormatPax

-- | What the headers before an entry's own have said about it.
data Pending = Pending
  { pendingPath :: !(Maybe ByteString),
    pendingLink :: !(Maybe ByteString),
    pendingSize :: !(Maybe Int64),
    -- | When the entry was last modified, by a pax record.
    pendingModified :: !(Maybe Int64),
    pendingSparse :: !Bool,
    pendingWarning :: !(Maybe Text),
    -- | Whether the headers seen are written plainly, apart from what
    -- 'pendingWarning' says of them.
    pendingPlain :: !Bool,
    -- | Whether one gave a name that ends in a slash.
    pendingSlash :: !Bool,
    -- | The name of the last of them.
    pendingHeader :: !ByteString,
    -- | The type flags of the headers seen.
    pendingSeen :: ![Word8],
    -- | Whether a header was seen after which the end of input is a
    -- damaged archive rather than its end: any but a volume label or a
    -- global header.
    pendingStarted :: !Bool
  }

noPending :: Pending
noPending = Pending Nothing Nothing Nothing Nothing False Nothing True False BS.empty [] False

-- | Whether the headers before an entry's own leave no doubt about it.
undisputed :: Pending -> Bool
undisputed pending = pendingPlain pending && isNothing (pendingWarning pending)

-- | The headers' state with one more condition for them to be plain.
plainIf :: Bool -> Pending -> Pending
plainIf condition pending = pending {pendingPlain = pendingPlain pending && condition}

-- | The headers' state once one of them gives a name or a link target.  A
-- program may take an empty one for a missing one, and read on past a NUL.
givenString :: ByteString -> Pending -> Pending
givenString given = plainIf (not (BS.null given) && BS.notElem 0 given)

-- | The headers' state once one of them gives the entry's name.
givenPath :: ByteString -> Pending -> Pending
givenPath given pending = givenString given pending {pendingSlash = pendingSlash pending || endsInSlash given}

-- | Fail while reading an entry's headers, naming the entry as far as
-- they have.
failFor :: Pending -> Text -> TarStep
failFor pending = TarFail . TarHeaderFailure (pendingPath pending)

-- | Read the headers of the next entry, from what is left of the last
-- chunk.
headers :: Position -> Format -> Pending -> ByteString -> TarStep
headers position format pending leftover = collect blockBytes leftover header short
  where
    short partial
      | BS.null partial && pendingStarted pending = failHeader "Damaged tar archive (end-of-archive within a sequence of headers)"
      | BS.null partial = end BS.empty
      | FirstHeader <- position = TarFail TarUnrecognized
      | otherwise = failHeader "Truncated tar archive detected while reading next header"
    header block rest
      | allZeros block = end rest
      | FirstHeader <- position, not (bidsAsTar block) = TarFail TarUnrecognized
      | not (checksumValid block) = failHeader "Damaged tar archive (bad header checksum)"
      | otherwise = special block rest
    end rest
      | undisputed pending = TarDone rest
      | otherwise = TarDisputed (BS.copy (pendingHeader pending)) (TarDone rest)
    failHeader = failFor pending
    later = headers LaterHeader
    seen flag = flag `elem` pendingSeen pending
    -- A program may give this header the size or the name that one before it
    -- gave the entry, and may take it for a directory, with no body, by its
    -- name.
    marked block =
      plainIf
        (plainHeader block && isNothing (pendingSize pending) && not (pendingSlash pending || namesDirectory block))
        pending
          { pendingSeen = flag : pendingSeen pending,
            pendingStarted = pendingStarted pending || (flag /= volumeFlag && flag /= globalFlag),
            pendingHeader = headerPath block
          }
      where
        flag = typeFlag block
    warned block message
      | seen (typeFlag block) = (marked block) {pendingWarning = Just message}
      | otherwise = marked block
    metadataShort = failHeader "Truncated archive detected while reading metadata"
    special block rest = case typeFlag block of
      flag
        | flag == aclFlag, seen flag -> failHeader "Redundant 'A' header"
        | flag == aclFlag -> specialBody block rest (marked block) {pendingPlain = False} (const id) (later FormatPax)
        | flag == globalFlag, seen flag -> failHeader "Redundant 'g' header"
        | flag == globalFlag -> paxHeader PaxGlobal block rest (marked block)
        | flag == longLinkFlag ->
            specialBody block rest (warned block "Damaged archive: Redundant 'K' headers may cause linknames to be incorrect") (\target updated -> givenString target updated {pendingLink = Just (cString target)}) (later FormatGnu)
        | flag == longNameFlag ->
            specialBody block rest (warned block "Damaged archive: Redundant 'L' headers may cause filenames to be incorrect") (\name updated -> givenPath name updated {pendingPath = Just (cString name)}) (later FormatGnu)
        | flag == volumeFlag, bodySize block < 0 || bodySize block > pathnameLimit -> failHeader "Damaged tar archive (invalid GNU volume header)"
        | flag == volumeFlag ->
            -- The label's block is consumed with its body, so a short input
            -- is reported against both.  To a program that takes a label for
            -- a member, a body is that member's, and so are the headers
            -- before it.
            skipping (fromIntegral blockBytes + padded (bodySize block)) (fromIntegral blockBytes) rest (later FormatGnu (plainIf (bodySize block == 0 && null (pendingSeen pending)) (warned block "Redundant 'V' header"))) failHeader
        | flag == sunPaxFlag || flag == paxFlag,
          seen sunPaxFlag || seen paxFlag ->
            failHeader (if flag == paxFlag then "Redundant 'x' header" else "Redundant 'X'/'x' header")
        | flag == sunPaxFlag || flag == paxFlag -> paxHeader PaxExtended block rest (marked block)
        | otherwise -> entryHeader format pending block rest
    -- The body of a long name, a long link or an ACL, held whole, with
    -- the headers' state once the header is marked and how the body, but
    -- for the NULs at its end, changes it.  The body's padding is consumed
    -- with it, so a short input is reported against both.
    specialBody block rest marking update next
      | size < 0 || size > entryLimit = failHeader ("Special header has invalid size: " <> T.pack (show size))
      | size > pathnameLimit =
          skipping (padded size) 0 rest (next marking {pendingWarning = Just ("Special header too large: " <> T.pack (show size) <> " > 1MiB")}) failHeader
      | otherwise =
          collect
            (fromIntegral size)
            rest
            (\body afterBody -> pastPadding size (paddingOf size) (update (BS.dropWhileEnd (== 0) body) marking) afterBody next)
            (const metadataShort)
      where
        size = bodySize block
    paxHeader scope block rest marking
      | size < 0 = failHeader ("pax extension header has invalid size: " <> T.pack (show size))
      | size == 0 = failHeader (case scope of PaxGlobal -> "Invalid empty pax global extended header"; PaxExtended -> "Invalid empty pax extended header")
      | size > paxBodyLimit =
          skipping (padded size) 0 rest (later FormatPax marking {pendingWarning = Just ("Ignoring oversized pax extensions: " <> T.pack (show size) <> " > " <> T.pack (show paxBodyLimit))}) failHeader
      | otherwise = paxBody scope (later FormatPax) marking size rest
      where
        size = bodySize block

-- | Read the padding after a special header's body, @held@ bytes of which
-- are asked for together with the padding, and go on with the headers' state.
-- A program may read a name or a record on into the padding, so only zeros
-- are plain there.
pastPadding :: Int64 -> Int64 -> Pending -> ByteString -> (Pending -> ByteString -> TarStep) -> TarStep
pastPadding held padding pending bytes next =
  collect
    (fromIntegral padding)
    bytes
    (\filling -> next (plainIf (allZeros filling) pending))
    (\partial -> failFor pending (truncatedInput (held + padding) (held + fromIntegral (BS.length partial))))

-- | The size a special header's body declares.
bodySize :: ByteString -> Int64
bodySize = fieldNumber sizeField

-- | A body's size with its padding.
padded :: Int64 -> Int64
padded size = size + paddingOf size

-- | A string to its first NUL, as libarchive copies the bytes it keeps as
-- a string: a tar header's body, a zip entry's name.
cString :: ByteString -> ByteString
cString = BS.takeWhile (/= 0)

-- | The longest body libarchive reads for a long name, a long link or a
-- volume label: 1 MiB.
pathnameLimit :: Int64
pathnameLimit = 1048576

-- | The largest pax body libarchive reads, 1 GiB, past which it passes
-- over the body with a warning.
paxBodyLimit :: Int64
paxBodyLimit = 1073741824

-- | The largest entry size libarchive accepts, 2^60 bytes.
entryLimit :: Int64
entryLimit = 0xfffffffffffffff

-- ---------------------------------------------------------------------------
-- pax records
-- ---------------------------------------------------------------------------

-- | What a pax header applies to: the entry after it, or, as a global
-- header says, every entry after it, which libarchive does not do and so
-- refuses the attributes that would need it.
data PaxScope = PaxExtended | PaxGlobal

-- | The names a pax body gives, which libarchive sets on the entry only
-- once it has read the whole body.
data PaxNames = PaxNames
  { paxPath :: !(Maybe ByteString),
    paxLink :: !(Maybe ByteString)
  }

-- | The names set on the entry the body is for, a path or a link target
-- of no bytes at all given having been ignored.
applyNames :: PaxNames -> Pending -> Pending
applyNames names pending =
  pending
    { pendingPath = (cString <$> paxPath names) <|> pendingPath pending,
      pendingLink = (cString <$> paxLink names) <|> pendingLink pending
    }

-- | What a pax key is for.
data PaxKey = PathKey | LinkKey | SizeKey | ModifiedKey | SparseKey | OtherKey

paxKeyOf :: ByteString -> PaxKey
paxKeyOf key
  | key == "path" = PathKey
  | key == "linkpath" = LinkKey
  | key == "size" = SizeKey
  | key == "mtime" = ModifiedKey
  | "GNU.sparse." `BS.isPrefixOf` key = SparseKey
  | otherwise = OtherKey

-- | One record of a pax body, read up to its value.
data PaxRecord = PaxRecord
  { recordKey :: !ByteString,
    -- | The bytes of the record's length, key and equals sign.
    recordPrologue :: !Int,
    -- | The bytes of the record's value, its newline not counted.
    recordValue :: !Int64
  }

-- | Read a pax body a record at a time, as libarchive does, and keep only
-- what it applies: the size, the time of the last modification, a sparse
-- marker and the names, which are set once the body is read through.  A
-- malformed record warns and ends the reading, the rest of the body passed
-- over, and the names before it are not set; a value is applied before its
-- record's newline is checked.  A global body applies nothing and refuses
-- the attributes that libarchive would have to apply to every entry.
--
-- @finish@ goes on from the headers once the body, with its padding, is
-- read.
paxBody :: PaxScope -> (Pending -> ByteString -> TarStep) -> Pending -> Int64 -> ByteString -> TarStep
paxBody scope finish marking size = records marking (PaxNames Nothing Nothing) size
  where
    padding = paddingOf size
    records pending names remaining bytes
      | remaining == 0 = pastPadding 0 padding (applyNames names pending) bytes finish
      | otherwise =
          peeking
            (fromIntegral (windowOf remaining))
            bytes
            (record pending names remaining)
            (failFor pending "Truncated tar archive detected while reading pax attribute name")
    record pending names remaining ahead = case paxRecord (BS.take (fromIntegral (windowOf remaining)) ahead) remaining of
      Left message -> abandon pending message remaining ahead
      Right found
        | PaxGlobal <- scope,
          refusedGlobally (recordKey found) ->
            failFor pending ("Unsupported pax global extended header attribute '" <> bytesToTextLossy (recordKey found) <> "'")
        | otherwise -> value (plainIf (plainRecord ahead (recordKey found)) pending) names (remaining - fromIntegral (recordPrologue found)) found (BS.drop (recordPrologue found) ahead)
    -- A record's value, from the bytes after its equals sign.
    value pending names remaining found bytes = case scope of
      PaxGlobal -> ignored pending
      PaxExtended -> case paxKeyOf (recordKey found) of
        PathKey -> keepName givenPath (\v -> names {paxPath = nonEmpty v})
        LinkKey -> keepName givenString (\v -> names {paxLink = nonEmpty v})
        SizeKey
          -- A size too long to be a number fails without a message.
          | len > paxNumberLimit -> failFor pending ""
          | otherwise ->
              collect (fromIntegral len) bytes sized (const metadataShort)
        ModifiedKey
          | len > paxTimeLimit -> failFor pending malformedModified
          | otherwise -> collect (fromIntegral len) bytes modified (const (failFor pending malformedModified))
        SparseKey -> ignored pending {pendingSparse = True}
        OtherKey -> ignored pending
      where
        len = recordValue found
        left = remaining - len
        nonEmpty v = if BS.null v then Nothing else Just v
        metadataShort = failFor pending "Truncated archive detected while reading metadata"
        -- A value of no use here is only looked at for a newline, which a
        -- program that reads a body by its lines takes for a record's end,
        -- and one too long to hold is not taken for plain.
        ignored kept
          | len > pathnameLimit = skipping len 0 bytes (terminated kept {pendingPlain = False} names left) (const attributeShort)
          | otherwise = collect (fromIntegral len) bytes (\v -> terminated (plainIf (onOneLine v) kept) names left) (const attributeShort)
        attributeShort = failFor pending "Truncated tar archive detected while completing pax attribute"
        -- A name too long to keep is passed over with a warning, and one
        -- of no bytes is not a name.
        keepName given store
          | len > pathnameLimit =
              skipping len 0 bytes (terminated pending {pendingWarning = Just ""} names left) (failFor pending)
          | otherwise =
              collect (fromIntegral len) bytes (\v -> terminated (plainIf (onOneLine v) (given v pending)) (store v) left) (const metadataShort)
        sized v
          | number < 0 || number == maxBound = const (failFor pending "Tar size attribute overflow")
          | otherwise = terminated (plainIf (isDecimal v && isNothing (pendingSize pending)) pending {pendingSize = Just number}) names left
          where
            number = baseN 10 v
        -- A malformed time leaves the entry the one it has.
        modified v = terminated (plainIf (onOneLine v) dated) names left
          where
            dated = case paxTime v of
              Just time -> pending {pendingModified = Just time}
              Nothing -> pending {pendingWarning = Just malformedModified}
        malformedModified = "Ignoring malformed pax mtime"
    -- A record ends in a newline, checked once its value is applied.
    terminated pending names remaining bytes =
      peeking 1 bytes check (failFor pending "Truncated tar archive detected while completing pax attribute")
      where
        check available = case BS.uncons available of
          Just (c, after) | c == lineFeed -> records pending names (remaining - 1) after
          _ -> abandon pending "Malformed pax attributes" remaining available
    -- A body that cannot be read on is passed over, with a warning.
    abandon pending message remaining bytes =
      skipping (remaining + padding) 0 bytes (finish pending {pendingWarning = Just message}) (failFor pending)

-- | The most of a record libarchive looks at to find its length and key.
paxPrologueBytes :: Int64
paxPrologueBytes = 512

-- | The bytes of what is left of a body that libarchive looks at to find
-- the next record's length and key.
windowOf :: Int64 -> Int64
windowOf = min paxPrologueBytes

-- | The longest record libarchive reads, as its length says.
paxLineLimit :: Int64
paxLineLimit = 99999999

-- | The longest number a pax record may hold, as libarchive reads one.
paxNumberLimit :: Int64
paxNumberLimit = 64

-- | The longest time a pax record may hold, as libarchive reads one.
paxTimeLimit :: Int64
paxTimeLimit = 128

-- | The whole seconds of a time a pax record gives: decimal digits after an
-- optional minus sign, then nothing, or a point and the digits of a
-- fraction.  libarchive takes a time with no digits for 0, and refuses
-- seconds that 64 bits do not hold.
paxTime :: ByteString -> Maybe Int64
paxTime value
  | seconds > toInteger (maxBound :: Int64) || not wellEnded = Nothing
  | otherwise = Just (fromInteger (if negative then negate seconds else seconds))
  where
    negative = BS.take 1 value == BS.singleton minus
    (whole, rest) = BS.span isDigit (if negative then BS.drop 1 value else value)
    seconds = BS.foldl' (\acc c -> acc * 10 + toInteger (c - zero)) 0 whole
    wellEnded = case BS.uncons rest of
      Nothing -> True
      Just (c, fraction) -> c == point && BS.all isDigit fraction

-- | The first record of what is left of a pax body, from the window
-- libarchive looks at, or why it is malformed.
paxRecord :: ByteString -> Int64 -> Either Text PaxRecord
paxRecord window remaining = do
  (lineLength, lengthBytes) <- paxLength window
  if lineLength > remaining
    then Left ("Ignoring malformed pax attribute:  " <> T.pack (show lineLength) <> " > " <> T.pack (show remaining))
    else Right ()
  let keyArea = BS.take (fromIntegral lineLength - lengthBytes) (BS.drop lengthBytes window)
  case BS.uncons keyArea of
    Just (c, _) | c /= equals -> Right ()
    _ -> Left "Ignoring malformed pax attributes: empty name found"
  keyLength <- maybe (Left "Ignoring malformed pax attributes: overlarge attribute name") Right (BS.elemIndex equals keyArea)
  let prologue = lengthBytes + keyLength + 1
      valueBytes = fromIntegral lineLength - prologue
  if valueBytes == 0
    then Left "Malformed pax attributes"
    else Right (PaxRecord (BS.take keyLength keyArea) prologue (fromIntegral valueBytes - 1))

-- | Whether a record's length and key are written plainly: programs differ on
-- a length with zeros before it, and on where a key starts and ends that has
-- a blank or a NUL in it.
plainRecord :: ByteString -> ByteString -> Bool
plainRecord bytes key = BS.take 1 bytes /= "0" && BS.all (> space) key

-- | Whether a value holds no newline.
onOneLine :: ByteString -> Bool
onOneLine = BS.notElem lineFeed

-- | Whether a value is decimal digits alone.
isDecimal :: ByteString -> Bool
isDecimal digits = not (BS.null digits) && BS.all isDigit digits

-- | Whether a byte is a decimal digit.
isDigit :: Word8 -> Bool
isDigit c = c >= zero && c <= nine

-- | The length a record opens with, and the bytes it and the space after
-- it take.
paxLength :: ByteString -> Either Text (Int64, Int)
paxLength = go 0 0
  where
    go :: Int64 -> Int -> ByteString -> Either Text (Int64, Int)
    go !acc !used bytes = case BS.uncons bytes of
      Nothing -> Left "Ignoring malformed pax attributes: overlarge attribute size field"
      Just (c, rest)
        | c == space -> Right (acc, used + 1)
        | c < zero || c > nine -> Left "Ignoring malformed pax attributes: malformed attribute size field"
        | next > paxLineLimit -> Left ("Ignoring malformed pax attribute: size > " <> T.pack (show paxLineLimit))
        | otherwise -> go next (used + 1) rest
        where
          next = acc * 10 + fromIntegral (c - zero)

-- | Whether libarchive refuses an attribute in a pax global header, whose
-- attributes it would have to apply to every entry after it and does not:
-- the ones it acts on in an extended header, exactly or by prefix.
refusedGlobally :: ByteString -> Bool
refusedGlobally key = key `elem` exact || any prefixed prefixes
  where
    exact =
      [ "atime",
        "ctime",
        "gid",
        "gname",
        "hdrcharset",
        "linkpath",
        "mtime",
        "path",
        "size",
        "uid",
        "uname",
        "GNU.sparse",
        "LIBARCHIVE.creationtime",
        "LIBARCHIVE.symlinktype",
        "RHT.security.selinux",
        "SCHILY.acl.access",
        "SCHILY.acl.ace",
        "SCHILY.acl.default",
        "SCHILY.dev",
        "SCHILY.devmajor",
        "SCHILY.devminor",
        "SCHILY.fflags",
        "SCHILY.ino",
        "SCHILY.nlink",
        "SCHILY.realsize",
        "SUN.holesdata"
      ]
    prefixes = ["GNU.sparse.", "LIBARCHIVE.xattr.", "SCHILY.xattr."]
    prefixed prefix = BS.length key > BS.length prefix && prefix `BS.isPrefixOf` key

-- ---------------------------------------------------------------------------
-- An entry's own header
-- ---------------------------------------------------------------------------

-- | Read an entry's own header, with what the headers before it said, and
-- go on past its body.
entryHeader :: Format -> Pending -> ByteString -> ByteString -> TarStep
entryHeader format pending block rest
  | pendingSparse pending || flag == sparseFlag = failWith "sparse archive members are not supported"
  | size < 0 = failWith "Tar entry has negative file size"
  | size > entryLimit = failWith "Tar entry size overflow"
  | otherwise = case node of
      Nothing -> TarFile entry (fromIntegral size) (fileContents size rest (\after -> skipping (paddingOf size) 0 after next (TarFail . TarDataFailure)))
      Just other -> TarOther entry other afterOther
  where
    flag = typeFlag block
    headerFormat = case (variantOf block, format) of
      (VariantGnu, _) -> FormatGnu
      (VariantUstar, FormatPax) -> FormatPax
      (VariantUstar, _) -> FormatUstar
      (VariantOld, _) -> FormatOld
    -- Names are copied, so no entry holds the chunk its header came in.
    path = BS.copy $ case pendingPath pending of
      Just named | not (BS.null named) -> named
      _ -> headerPath block
    link = BS.copy $ case pendingLink pending of
      Just named | not (BS.null named) -> named
      _ -> fieldString linkNameField block
    headerSize = fieldNumber sizeField block
    size = fromMaybe headerSize (pendingSize pending)
    -- A link a GNU long-link header or a pax linkpath gave is set as a hard
    -- link on any entry that is not a symlink, a regular file or a
    -- directory among them.
    givenLink = case pendingLink pending of
      Just target | flag /= symlinkFlag && flag /= hardLinkFlag -> Just (BS.copy target)
      _ -> Nothing
    -- libarchive reads a regular entry whose name ends in a slash as a
    -- directory, with no body, when its headers gave no warning.
    asDirectory = regular && endsInSlash path && isNothing (pendingWarning pending)
    -- Whether libarchive reads the entry as a regular file, by its type flag.
    regular
      | flag == continuedFlag = continuedType == regularFileType
      | otherwise = flag `notElem` [hardLinkFlag, symlinkFlag, charDeviceFlag, blockDeviceFlag, directoryFlag, fifoFlag, dumpDirFlag]
    -- The type of an entry that continues a file of an earlier volume, which
    -- libarchive takes from the header's mode.  GNU tar keeps only the
    -- permissions there, which leaves the entry with no type.
    continuedType = fromIntegral (fieldNumber modeField block .&. fileTypeMask) :: Int
    -- What the entry is, when it is not a regular file.
    node
      | Just target <- givenLink = Just (TarHardLink target)
      | flag == hardLinkFlag = Just (TarHardLink link)
      | flag == symlinkFlag = Just (TarSymlink link)
      | flag == charDeviceFlag = Just (TarSpecial characterDeviceType)
      | flag == blockDeviceFlag = Just (TarSpecial blockDeviceType)
      | flag == directoryFlag || flag == dumpDirFlag = Just TarDirectory
      | flag == fifoFlag = Just (TarSpecial fifoType)
      | asDirectory = Just TarDirectory
      | regular = Nothing
      | continuedType == directoryType = Just TarDirectory
      | otherwise = Just (TarSpecial continuedType)
    entry =
      TarEntry
        { tarPath = path,
          tarExecutable = testBit (fieldNumber modeField block) ownerExecuteBit,
          tarModified = fromMaybe (fieldNumber mtimeField block) (pendingModified pending),
          tarWarning = pendingWarning pending
        }
    next after
      | plain = following after
      | otherwise = TarDisputed path (following after)
    -- Whether the entry's headers are written plainly, those before its own
    -- among them.  Only a file has bytes, and one with bytes is a directory by
    -- none of its names: a program may go by another than libarchive does, or
    -- take a header of the old type for a directory by its own name alone.
    plain = undisputed pending && plainHeader block && size == headerSize && plainBody
    plainBody
      | size == 0 = flag `elem` (oldFileFlag : [fileFlag .. fifoFlag])
      | isJust node || pendingSlash pending || namesDirectory block = False
      | flag == oldFileFlag = not (endsInSlash (headerPath block))
      | otherwise = flag == fileFlag
    following = headers LaterHeader headerFormat noPending
    -- What follows an entry that is not a regular file.  A hard link by its
    -- flag keeps its size by the rules below, and the body another entry has
    -- is passed over.
    afterOther
      | flag == hardLinkFlag = hardLinkBody
      | hasBody = skipBody rest
      | otherwise = next rest
    hasBody = not asDirectory && (regular || flag == dumpDirFlag || flag == continuedFlag)
    -- A hard link's size counts in a pax archive and not in a GNU or old
    -- one.  In a ustar archive it counts unless libarchive's bidder takes
    -- the link's own header, which a standard ustar header always is.
    hardLinkBody
      | size == 0 = next rest
      | otherwise = case headerFormat of
          FormatPax -> skipBody rest
          FormatGnu -> next rest
          FormatOld -> next rest
          FormatUstar
            | bidsAsHeader block -> next rest
            | otherwise -> skipBody rest
    -- A body no reader asks for is passed over when the next header is
    -- read, which a short input fails without naming an entry.
    skipBody bytes = skipping (padded size) 0 bytes next (TarFail . TarHeaderFailure Nothing)
    failWith = TarFail . TarHeaderFailure (Just path)

-- | libarchive's file types, which are POSIX's.  Upstream's refusal of an
-- entry prints its type.
regularFileType, directoryType, characterDeviceType, blockDeviceType, fifoType :: Int
regularFileType = 0o100000
directoryType = 0o040000
characterDeviceType = 0o020000
blockDeviceType = 0o060000
fifoType = 0o010000

-- | The bits of a mode that hold the file type.
fileTypeMask :: Int64
fileTypeMask = 0o170000

-- ---------------------------------------------------------------------------
-- Reading bytes
-- ---------------------------------------------------------------------------

-- | Collect exactly @n@ bytes from what is left of the last chunk and then
-- from chunks fed, handing them on with what follows them, or handing on
-- what was collected when the input ends first.
collect :: Int -> ByteString -> (ByteString -> ByteString -> TarStep) -> (ByteString -> TarStep) -> TarStep
collect n leftover got short
  | BS.length leftover >= n = uncurry got (BS.splitAt n leftover)
  | otherwise = go [leftover] (BS.length leftover)
  where
    go held have = TarAwait (fed held have)
    fed held have chunk
      | BS.null chunk = short (BS.concat (reverse held))
      | have + BS.length chunk >= n = uncurry got (BS.splitAt n (BS.concat (reverse (chunk : held))))
      | otherwise = go (chunk : held) (have + BS.length chunk)

-- | Hand on at least @n@ bytes of what is left of the last chunk and then
-- of chunks fed, none of them passed over, or go on with @short@ when the
-- input ends first.  What is left of the chunk is handed on as it is, not
-- copied, when it holds @n@ bytes already.
peeking :: Int -> ByteString -> (ByteString -> TarStep) -> TarStep -> TarStep
peeking n leftover got short
  | BS.length leftover >= n = got leftover
  | otherwise = TarAwait $ \chunk ->
      if BS.null chunk then short else peeking n (leftover <> chunk) got short

-- | Pass over the rest of a request for @needed@ bytes, @held@ of which
-- are already in hand, then go on with what follows them.  When the input
-- ends first the request fails in libarchive's words, which count the
-- bytes the request asked for and the bytes there were.
skipping :: Int64 -> Int64 -> ByteString -> (ByteString -> TarStep) -> (Text -> TarStep) -> TarStep
skipping needed held leftover next failed = go (needed - held) leftover
  where
    go owed bytes
      | owed <= fromIntegral (BS.length bytes) = next (BS.drop (fromIntegral owed) bytes)
      | otherwise = TarAwait $ \chunk ->
          let remaining = owed - fromIntegral (BS.length bytes)
           in if BS.null chunk then failed (truncatedInput needed (needed - remaining)) else go remaining chunk

-- | libarchive's words for a request to pass over bytes that the input
-- ends before, from the bytes the request asked for and the bytes there
-- were.
truncatedInput :: Int64 -> Int64 -> Text
truncatedInput needed available =
  "Truncated input file (needed " <> T.pack (show needed) <> " bytes, only " <> T.pack (show available) <> " available)"

-- | A file's @n@ bytes of contents as they arrive, then the archive
-- after them, or a failure when the input ends first.
fileContents :: Int64 -> ByteString -> (ByteString -> TarStep) -> FileStep
fileContents n leftover next = go n leftover
  where
    go owed bytes
      | owed <= fromIntegral (BS.length bytes) =
          let (slice, rest) = BS.splitAt (fromIntegral owed) bytes
           in chunk slice (FileEnd (next rest))
      | otherwise = chunk bytes (FileAwait (fed (owed - fromIntegral (BS.length bytes))))
    fed owed bytes
      | BS.null bytes = FileFail (TarDataFailure truncatedDataMessage)
      | otherwise = go owed bytes
    chunk slice after
      | BS.null slice = after
      | otherwise = FileChunk slice after

-- | libarchive's words for an archive that ends inside an entry's body.
truncatedDataMessage :: Text
truncatedDataMessage = "Truncated tar archive detected while reading data"

-- ---------------------------------------------------------------------------
-- Bytes
-- ---------------------------------------------------------------------------

space, tab, minus, point, zero, seven, nine, equals, lineFeed, slash, upperA, upperZ, lowerA, lowerZ :: Word8
space = 0x20
tab = 0x09
minus = 0x2d
point = 0x2e
zero = 0x30
seven = 0x37
nine = 0x39
equals = 0x3d
lineFeed = 0x0a
slash = 0x2f
upperA = 0x41
upperZ = 0x5a
lowerA = 0x61
lowerZ = 0x7a

-- | The type flags the reader acts on.
oldFileFlag, fileFlag, hardLinkFlag, symlinkFlag, charDeviceFlag, blockDeviceFlag, directoryFlag, fifoFlag, dumpDirFlag, continuedFlag, sparseFlag, aclFlag, globalFlag, longLinkFlag, longNameFlag, volumeFlag, sunPaxFlag, paxFlag :: Word8
oldFileFlag = 0
fileFlag = 0x30
hardLinkFlag = 0x31
symlinkFlag = 0x32
charDeviceFlag = 0x33
blockDeviceFlag = 0x34
directoryFlag = 0x35
fifoFlag = 0x36
dumpDirFlag = 0x44
continuedFlag = 0x4d
sparseFlag = 0x53
aclFlag = 0x41
globalFlag = 0x67
longLinkFlag = 0x4b
longNameFlag = 0x4c
volumeFlag = 0x56
sunPaxFlag = 0x58
paxFlag = 0x78
