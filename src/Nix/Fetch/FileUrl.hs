-- | A @file:@ URL as the transfer under upstream's fetchers reads one.
--
-- Upstream hands a download's URL to curl, and curl alone decides which
-- file a @file:@ URL names: its URL parser cuts the path out of the URL
-- and removes its dot segments (@parse_file@, @handle_path@ and
-- @dedotdotify@ in lib\/urlapi.c), and its file reader decodes what is
-- left and opens it (@file_connect@ in lib\/file.c).  This module is those
-- rules as they stand at curl 8.23.0, the curl Nix 2.36.0 links.
--
-- Nix's own reading of the URL, the path restricted evaluation makes
-- canonical and checks, is another ('Nix.Eval.Policy.fileUrlPath'): it
-- decodes the whole path and keeps its dot segments for the file system
-- or the check, so the two name different files when an escape decodes
-- to a @\/@ or an empty segment stands before a @..@.
module Nix.Fetch.FileUrl
  ( FileRead (..),
    FileUrlRefusal (..),
    fileUrlRead,
    fileUrlRefusalDetail,
    fileOpenDetail,
    isNetworkPath,
    percentDecodedBytes,
    encodedByte,
    queryStart,
    fragmentStart,
  )
where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (digitToInt, isHexDigit, toLower, toUpper)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word8)
import Nix.Store.Path (StoreDir, isAsciiLetter, qualifyPathText, storeDirDrive)

-- | The file a @file:@ URL names to the transfer.
data FileRead = FileRead
  { -- | The path the transfer opens: the bytes the URL's path decodes to,
    -- handed to the file system as they are, so the file system and not
    -- this code resolves a @..@ an escape decodes to, and a path that
    -- ends in a slash names no regular file.
    frPath :: !ByteString,
    -- | The path as the transfer holds it spelled, with its escapes still
    -- in it, which is how a failure to open the file names it.
    frSpelling :: !ByteString
  }
  deriving (Eq, Show)

-- | Why the transfer takes no file from a @file:@ URL.
data FileUrlRefusal
  = -- | curl's @CURLUE_BAD_FILE_URL@: no path after the scheme, a host
    -- that is not this machine, or a drive where the host has none.
    BadFileUrl
  | -- | @CURLUE_BAD_FRAGMENT@: a space or a control byte in the fragment.
    BadFragment
  | -- | @CURLUE_BAD_QUERY@: the same in the query.
    BadQuery
  | -- | @CURLUE_BAD_PATH@: the same in the path.
    BadPath
  | -- | The path decodes to a NUL byte, which the file reader refuses
    -- (@REJECT_ZERO@ in @file_connect@).
    NulInPath
  deriving (Eq, Show)

-- | What upstream's transfer says after the URL of a @file:@ URL curl
-- takes no file from: curl's text for the error, its number, and what
-- curl wrote of it, as @unable to %s '%s': %s (%d) %s@ in filetransfer.cc
-- puts them.  Every refusal is @CURLE_URL_MALFORMAT@; the URL parser
-- writes why, and the file reader, which refuses a NUL, writes nothing.
fileUrlRefusalDetail :: FileUrlRefusal -> Text
fileUrlRefusalDetail refusal = curlFailure malformedUrl $ case refusal of
  BadFileUrl -> rejected "Bad file:// URL"
  BadFragment -> rejected "Bad fragment"
  BadQuery -> rejected "Bad query"
  BadPath -> rejected "Bad path"
  NulInPath -> ""
  where
    rejected reason = "URL rejected: " <> reason

-- | The same for a file the file reader cannot open, for whatever reason
-- (@CURLE_FILE_COULDNT_READ_FILE@), naming the path as curl holds it
-- spelled.
fileOpenDetail :: FileRead -> Text
fileOpenDetail file = curlFailure unreadableFile ("Could not open file " <> TE.decodeUtf8With lenientDecode (frSpelling file))

-- | An error of curl's: its text and its number.
data CurlError = CurlError !Text !Int

malformedUrl, unreadableFile :: CurlError
malformedUrl = CurlError "URL using bad/illegal format or missing URL" 3
unreadableFile = CurlError "Could not read a file:// file" 37

-- | A curl error and what curl wrote of it, as upstream's transfer words
-- the two.
curlFailure :: CurlError -> Text -> Text
curlFailure (CurlError text number) written = text <> " (" <> T.pack (show number) <> ") " <> written

-- | The file the transfer reads for a URL: 'Nothing' for a URL curl does
-- not read as a @file:@ one, and the refusal for one it reads as such
-- and takes no file from.
--
-- The scheme is @file@ in any case with @:\/@ after it.  The path
-- follows the scheme, or follows an authority that is empty or names
-- this machine ('localPath').  The fragment and the query are cut off,
-- and a space or a control byte in any of the three refuses the URL.
-- The path then loses its dot segments as it is spelled
-- ('withoutDotSegments'), before any escape is decoded, so a @..@ takes
-- with it a segment whose escape decodes to a @\/@; and what is left is
-- decoded and opened.
--
-- On a store with a drive, which is a Windows one, the path may lead
-- with a drive ('localPath', 'openedOnDrives'), and a path with none is
-- named on the store's drive ('qualifyPathText'), the drive the access
-- check judges it on.
fileUrlRead :: StoreDir -> Text -> Maybe (Either FileUrlRefusal FileRead)
fileUrlRead storeDir url = located <$> afterFileScheme (TE.encodeUtf8 url)
  where
    onDrives = isJust (storeDirDrive storeDir)
    located afterScheme = do
      beyondAuthority <- localPath onDrives afterScheme
      spelled <- withoutDotSegments <$> pathPart beyondAuthority
      decoded <- nulFree (percentDecodedBytes spelled)
      Right (FileRead (opened decoded) (heldSpelling spelled))
    opened decoded
      | onDrives, isNetworkPath onDrive = onDrive
      | onDrives = onStoreDrive storeDir onDrive
      | otherwise = decoded
      where
        onDrive = openedOnDrives decoded

-- | Whether a path the transfer opens on a host with drives names a
-- network share or a device: it leads with two separators, either a
-- slash or a backslash, as Windows reads one.  No drive is put on it.
isNetworkPath :: ByteString -> Bool
isNetworkPath path = case BS8.unpack (BS.take 2 path) of
  [first, second] -> all (`elem` windowsSeparators) [first, second]
  _ -> False

windowsSeparators :: [Char]
windowsSeparators = "/\\"

-- | What follows the scheme of a URL curl reads as a @file:@ one, from
-- the slash on: the scheme is matched in any case, and a slash must
-- follow its colon, since curl guesses a scheme for a URL that has none
-- and reads @file:x@ as a host named @file@ (@Curl_is_absolute_url@).
afterFileScheme :: ByteString -> Maybe ByteString
afterFileScheme url
  | BS8.map toLower scheme == fileScheme, schemeEnd `BS.isPrefixOf` rest = Just (BS.drop 1 rest)
  | otherwise = Nothing
  where
    (scheme, rest) = BS.splitAt (BS.length fileScheme) url

-- | The scheme of a local file URL, and what must follow it.
fileScheme, schemeEnd :: ByteString
fileScheme = "file"
schemeEnd = ":/"

-- | The path of a @file:@ URL with its query and fragment, from what
-- follows the scheme's colon (@parse_file@).  Two slashes open an
-- authority: it is empty, so a third slash follows; or it is
-- @localhost@ in any case or @127.0.0.1@, with the path's slash after
-- it; or, on a host with drives, a drive stands in its place
-- (@file:\/\/C:\/...@).  Anything else there is a host that is not this
-- machine.  Where the host has drives a path that leads with a slash
-- and a drive loses the slash; where it has none a drive in either
-- place is refused.  A URL that is the scheme and one slash names no
-- file.
localPath :: Bool -> ByteString -> Either FileUrlRefusal ByteString
localPath onDrives afterScheme
  | afterScheme == rootSlash = Left BadFileUrl
  | otherwise = beyondAuthority >>= fromDrive
  where
    beyondAuthority = case BS.stripPrefix authorityStart afterScheme of
      Nothing -> Right afterScheme
      Just authority
        | rootSlash `BS.isPrefixOf` authority || leadsWithUrlDrive authority -> Right authority
        | any (`BS.isPrefixOf` BS8.map toLower authority) localAuthorities -> Right (BS.drop localAuthorityLength authority)
        | otherwise -> Left BadFileUrl
    fromDrive path = case BS.stripPrefix rootSlash path of
      Just afterRoot
        | leadsWithUrlDrive afterRoot -> if onDrives then Right afterRoot else Left BadFileUrl
      _
        | leadsWithUrlDrive path && not onDrives -> Left BadFileUrl
        | otherwise -> Right path

-- | The slash a path starts with, and the two an authority follows.
rootSlash, authorityStart :: ByteString
rootSlash = "/"
authorityStart = "//"

-- | The authorities that name this machine, each with the slash of the
-- path after it, as curl matches them, and their length without the
-- slash, which is the same for both.
localAuthorities :: [ByteString]
localAuthorities = ["localhost/", "127.0.0.1/"]

localAuthorityLength :: Int
localAuthorityLength = 9

-- | Whether bytes lead with a drive as curl reads one in a URL
-- (@STARTS_WITH_URL_DRIVE_PREFIX@): an ASCII letter, a @:@ or a @|@, and
-- then a slash, a backslash or the end.
leadsWithUrlDrive :: ByteString -> Bool
leadsWithUrlDrive bytes = case BS8.unpack (BS.take driveLeadLength bytes) of
  letter : mark : rest -> isAsciiLetter letter && mark `elem` driveMarks && all (`elem` driveEnds) rest
  _ -> False

-- | A drive's letter and mark, and one byte after them.
driveLeadLength :: Int
driveLeadLength = 3

-- | What marks a drive after its letter: a colon, or the bar some
-- browsers write for one.
driveMarks :: [Char]
driveMarks = ":|"

-- | What may follow a drive in a URL when anything does.
driveEnds :: [Char]
driveEnds = "/\\"

-- | Where a URL's query starts, and where its fragment does.
queryStart, fragmentStart :: Char
queryStart = '?'
fragmentStart = '#'

-- | A URL's path without its fragment and its query, each of which
-- starts at its first mark, the fragment's first (@parseurl@).  A space,
-- a control byte or a DEL in any of the three refuses the URL
-- (@badoctets@), the fragment's first, then the query's, then the
-- path's.  A fragment or a query that is its mark alone holds nothing to
-- refuse.
pathPart :: ByteString -> Either FileUrlRefusal ByteString
pathPart beyondAuthority
  | hasBadOctet (BS.drop 1 fragment) = Left BadFragment
  | hasBadOctet (BS.drop 1 query) = Left BadQuery
  | hasBadOctet path = Left BadPath
  | otherwise = Right path
  where
    (beforeFragment, fragment) = BS8.break (== fragmentStart) beyondAuthority
    (path, query) = BS8.break (== queryStart) beforeFragment

-- | Whether a URL part holds a byte curl takes in none: a space or a
-- control byte, or a DEL.
hasBadOctet :: ByteString -> Bool
hasBadOctet = BS.any (\byte -> byte <= spaceByte || byte == delByte)

spaceByte, delByte :: Word8
spaceByte = 0x20
delByte = 0x7f

-- | A URL path without its dot segments, as curl removes them from a
-- path before anything decodes it (RFC 3986 section 5.2.4,
-- @dedotdotify@): a segment that is one dot is dropped, one that is two
-- is dropped with the segment kept before it, and a path that ends in
-- either ends in the slash before it.  A dot is itself or its escape
-- ('dotSpellings').  An empty segment is a segment, so the @..@ after
-- one takes the empty segment and nothing else.  What stands before the
-- first slash, which is a drive, is no segment: it is kept, and a @..@
-- does not take it.
withoutDotSegments :: ByteString -> ByteString
withoutDotSegments path = lead <> foldMap (segmentSeparator <>) (reverse (kept [] segments))
  where
    (lead, rooted) = BS.breakSubstring segmentSeparator path
    segments = drop 1 (BS8.split segmentSlash rooted)
    kept above remaining = case remaining of
      segment : rest
        | segment `elem` dotSpellings -> kept above (endingInSlash rest)
        | segment `elem` twoDotSpellings -> kept (drop 1 above) (endingInSlash rest)
        | otherwise -> kept (segment : above) rest
      [] -> above
    -- A dot segment that ends the path leaves an empty segment in its
    -- place, which is the slash the path then ends in.
    endingInSlash rest = if null rest then [BS.empty] else rest

-- | What separates a URL path's segments.
segmentSlash :: Char
segmentSlash = '/'

segmentSeparator :: ByteString
segmentSeparator = BS8.singleton segmentSlash

-- | The spellings of a dot that curl reads as one in a dot segment: the
-- dot, and its escape in either case.
dotSpellings :: [ByteString]
dotSpellings = [".", "%2e", "%2E"]

-- | The spellings of a segment of two dots.
twoDotSpellings :: [ByteString]
twoDotSpellings = (<>) <$> dotSpellings <*> dotSpellings

-- | A URL path with each @%XX@ escape decoded to its byte
-- (@Curl_urldecode@).  A @%@ not followed by two hex digits stands for
-- itself, where upstream's own parser refuses one
-- ('Nix.Fetch.Url.percentDecode').
percentDecodedBytes :: ByteString -> ByteString
percentDecodedBytes = BS.pack . decoded . BS8.unpack
  where
    decoded chars = case chars of
      escape : high : low : rest
        | escape == escapeMark, isHexDigit high, isHexDigit low -> hexByte high low : decoded rest
      char : rest -> fromIntegral (fromEnum char) : decoded rest
      [] -> []
    hexByte high low = fromIntegral ((digitToInt high `shiftL` hexDigitBits) .|. digitToInt low)

escapeMark :: Char
escapeMark = '%'

-- | The bits one hex digit holds.
hexDigitBits :: Int
hexDigitBits = 4

-- | A byte as @%XX@, the hex digits upper case, as Boost.URL and curl
-- write an escape.
encodedByte :: Word8 -> ByteString
encodedByte byte = BS.pack [escapeByte, hexDigit (byte `shiftR` hexDigitBits), hexDigit (byte .&. lowNibble)]
  where
    escapeByte = fromIntegral (fromEnum escapeMark)
    hexDigit nibble
      | nibble < 10 = fromIntegral (fromEnum '0') + nibble
      | otherwise = fromIntegral (fromEnum 'A') + nibble - 10
    lowNibble = 0xf

-- | A decoded path, unless it holds a NUL byte.
nulFree :: ByteString -> Either FileUrlRefusal ByteString
nulFree decoded
  | BS.elem nulByte decoded = Left NulInPath
  | otherwise = Right decoded

nulByte :: Word8
nulByte = 0

-- | The spelling curl holds a URL's path in once it has parsed the URL
-- (@urlencode_str@, which its getter applies to the path): a byte past
-- ASCII is written as its escape, and an escape's hex digits are upper
-- case.  Decoding it gives the bytes decoding the path gives.
heldSpelling :: ByteString -> ByteString
heldSpelling = BS8.pack . held . BS8.unpack
  where
    held chars = case chars of
      escape : high : low : rest
        | escape == escapeMark, isHexDigit high, isHexDigit low -> escape : toUpper high : toUpper low : held rest
      char : rest
        | fromEnum char >= fromIntegral delByte -> BS8.unpack (encodedByte (fromIntegral (fromEnum char))) <> held rest
        | otherwise -> char : held rest
      [] -> []

-- | The path curl's file reader opens on a host with drives, from the
-- path it has decoded (@DOS_FILESYSTEM@ in @file_connect@): a slash, one
-- byte and then a @:@ or a @|@ is that byte's drive, so the slash goes
-- and the mark is a colon.  The byte need not be a letter.
openedOnDrives :: ByteString -> ByteString
openedOnDrives decoded = case BS8.unpack (BS.take decodedDriveLeadLength decoded) of
  [slash, drive, mark]
    | slash == segmentSlash, mark `elem` driveMarks -> BS8.pack [drive, driveColon] <> BS.drop decodedDriveLeadLength decoded
  _ -> decoded

-- | A decoded path's slash, drive byte and mark.
decodedDriveLeadLength :: Int
decodedDriveLeadLength = 3

driveColon :: Char
driveColon = ':'

-- | A path on the store's drive when it names none of its own, as
-- 'qualifyPathText' puts one there.  A path with no UTF-8 reading names
-- no file on a host with drives, and stays as it is.
onStoreDrive :: StoreDir -> ByteString -> ByteString
onStoreDrive storeDir path = either (const path) (TE.encodeUtf8 . qualifyPathText storeDir) (TE.decodeUtf8' path)
