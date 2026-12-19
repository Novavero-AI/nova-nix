-- | What upstream's git library does to a file's content before it stores
-- the content as a blob, which a work tree's status holds against the
-- index: its built-in conversions alone, the ident and then the end of
-- line, as a path's attributes and the repository's settings name them.
-- A filter program a configuration names is never run, as the library,
-- which registers none, runs none.  The blob a content makes is named as
-- the repository names its objects ('blobObjectId').
module Nix.Fetch.GitConvert
  ( -- * Settings and attributes
    AutoCrlf (..),
    LineSettings (..),
    AttributeValue (..),
    PathAttributes (..),
    unspecifiedAttributes,

    -- * Cleaning
    Cleaning,
    cleaning,
    withoutIdent,
    asksIndexCarriageReturn,
    convertLineEndings,
    refusesContent,

    -- * Blobs
    ObjectFormat (..),
    objectFormat,
    blobObjectId,
  )
where

import qualified Crypto.Hash as CH
import Data.Bits (shiftR)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Nix.Hash (bytesToHexText)

-- ---------------------------------------------------------------------------
-- Settings and attributes
-- ---------------------------------------------------------------------------

-- | The repository's @core.autocrlf@.
data AutoCrlf
  = AutoCrlfFalse
  | AutoCrlfTrue
  | AutoCrlfInput
  deriving (Eq, Show)

-- | The repository's settings the end-of-line conversion reads, as
-- upstream's git library reads them.
data LineSettings = LineSettings
  { lsAutoCrlf :: !AutoCrlf,
    -- | Whether the library can read @core.eol@: it reads @lf@, @crlf@,
    -- @native@ and a false value, where git takes any value.  A value it
    -- reads only decides the ending text is checked out with, which
    -- stored content never shows.  One it cannot read fails its reading
    -- of the settings before it reads a path's attributes, which leaves
    -- every path's conversion undecided: every CRLF is converted,
    -- whatever the attributes say.
    lsEolReadable :: !Bool,
    -- | Whether @core.safecrlf@ is true, which refuses a conversion a
    -- checkout would not undo.  The library takes it for a warning as it
    -- reads a status, but where it cannot read @core.eol@ it fails before
    -- it does so, and so refuses an undecided conversion of content that
    -- holds an LF no CR comes before in each file it hashes.  Every file
    -- whose content decides is hashed here; the library hashes only one
    -- whose stat it cannot trust.
    lsSafeCrlf :: !Bool
  }
  deriving (Eq, Show)

-- | A path's value of one attribute, as git reports it.
data AttributeValue
  = AttributeUnspecified
  | AttributeSet
  | AttributeUnset
  | AttributeString !ByteString
  deriving (Eq, Show)

-- | The attributes of a path the conversions read: @text@, @crlf@,
-- @eol@ and @ident@.
data PathAttributes = PathAttributes
  { paText :: !AttributeValue,
    paCrlf :: !AttributeValue,
    paEol :: !AttributeValue,
    paIdent :: !AttributeValue
  }
  deriving (Eq, Show)

-- | A path no attribute names.
unspecifiedAttributes :: PathAttributes
unspecifiedAttributes = PathAttributes AttributeUnspecified AttributeUnspecified AttributeUnspecified AttributeUnspecified

-- ---------------------------------------------------------------------------
-- Cleaning
-- ---------------------------------------------------------------------------

-- | What is done to a path's content before it is stored ('cleaning').
data Cleaning = Cleaning
  { cleanIdent :: !Bool,
    cleanLineEndings :: !LineAction,
    -- | Whether content that holds an LF no CR comes before is refused
    -- ('refusesContent').
    cleanRefusesBareLf :: !Bool
  }
  deriving (Eq, Show)

-- | The end-of-line conversion a path's content takes, once its
-- attributes and the settings are read.
data LineAction
  = -- | None.
    LeaveLines
  | -- | Text, its CRLFs stored as LFs.
    TextLines
  | -- | Text where the content looks like text and the index's blob holds
    -- no carriage return.
    AutoLines
  deriving (Eq, Show)

-- | The end-of-line conversion the attributes alone name, before the
-- settings decide what an unnamed one and plain text are.
data NamedAction
  = NamedNothing
  | NamedBinary
  | NamedText
  | NamedTextLf
  | NamedTextCrlf
  | NamedAuto
  | NamedAutoLf
  | NamedAutoCrlf
  deriving (Eq, Show)

-- | What is done to the content of a path with the attributes given
-- under the repository's settings, as upstream's git library decides it:
-- the ident filter where @ident@ is set, and the end-of-line conversion
-- that @text@, else @crlf@, refined by @eol@, names, or @core.autocrlf@
-- where they name none.  Where the library cannot read @core.eol@, the
-- conversion is left undecided, whatever the attributes say: every CRLF
-- is converted, and content is refused as @core.safecrlf@ has it.
cleaning :: LineSettings -> PathAttributes -> Cleaning
cleaning settings attrs
  | lsEolReadable settings =
      Cleaning
        { cleanIdent = ident,
          cleanLineEndings = lineAction (refined (named (paText attrs) `orElse` named (paCrlf attrs))),
          cleanRefusesBareLf = False
        }
  | otherwise = Cleaning {cleanIdent = ident, cleanLineEndings = TextLines, cleanRefusesBareLf = lsSafeCrlf settings}
  where
    ident = paIdent attrs == AttributeSet
    named value = case value of
      AttributeSet -> NamedText
      AttributeUnset -> NamedBinary
      AttributeString "input" -> NamedTextLf
      AttributeString "auto" -> NamedAuto
      _ -> NamedNothing
    orElse NamedNothing other = other
    orElse action _ = action
    refined action = case (action, paEol attrs) of
      (NamedBinary, _) -> NamedBinary
      (NamedAuto, AttributeString "lf") -> NamedAutoLf
      (NamedAuto, AttributeString "crlf") -> NamedAutoCrlf
      (_, AttributeString "lf") -> NamedTextLf
      (_, AttributeString "crlf") -> NamedTextCrlf
      _ -> action
    -- Stored content has LF endings whichever ending text is checked out
    -- with, so text named either way is converted alike.
    lineAction action = case action of
      NamedBinary -> LeaveLines
      NamedText -> TextLines
      NamedTextLf -> TextLines
      NamedTextCrlf -> TextLines
      NamedAuto -> AutoLines
      NamedAutoLf -> AutoLines
      NamedAutoCrlf -> AutoLines
      NamedNothing -> case lsAutoCrlf settings of
        AutoCrlfFalse -> LeaveLines
        AutoCrlfTrue -> AutoLines
        AutoCrlfInput -> AutoLines

-- | The content once the ident filter, which runs first, has replaced its
-- first @$Id...$@ with @$Id$@, unless the content looks binary to the
-- filter: a byte order mark of UTF-16 or UTF-32, a NUL, or more than one
-- non-printable byte, white space aside, for each 128 printable ones.
withoutIdent :: Cleaning -> ByteString -> ByteString
withoutIdent rules content
  | cleanIdent rules && not (looksBinary content) = maybe content replaced (identSpan content)
  | otherwise = content
  where
    replaced (start, end) = BS.concat [BS.take start content, "$Id$", BS.drop end content]

-- | Whether converting the content's ends of lines asks whether the
-- index's blob for the path holds a carriage return: only an automatic
-- conversion of text that holds a CRLF does.
asksIndexCarriageReturn :: Cleaning -> ByteString -> Bool
asksIndexCarriageReturn rules content =
  cleanLineEndings rules == AutoLines
    && not (BS.null content)
    && not (statsBinary stats)
    && statCrlf stats > 0
  where
    stats = textStats content

-- | The content with its ends of lines converted as the rules say, given
-- whether the index's blob for the path holds a carriage return
-- ('asksIndexCarriageReturn'): each CR before an LF dropped, unless the
-- conversion is none, the content is empty or has no CRLF, or the
-- conversion is automatic and the content looks binary or the index's
-- blob holds a CR already.
convertLineEndings :: Cleaning -> Bool -> ByteString -> ByteString
convertLineEndings rules indexHasCr content = case cleanLineEndings rules of
  LeaveLines -> content
  action
    | BS.null content -> content
    | action == AutoLines && (statsBinary stats || indexHasCr) -> content
    | statCrlf stats == 0 -> content
    | otherwise -> dropCrBeforeLf content
  where
    stats = textStats content

-- | Whether the conversion refuses the content, as upstream's git library
-- fails a status over it: where the rules refuse an LF no CR comes before
-- ('cleaning'), content that is not empty and holds one, which a
-- checkout would give a CR.
refusesContent :: Cleaning -> ByteString -> Bool
refusesContent rules content =
  cleanRefusesBareLf rules
    && not (BS.null content)
    && statLf stats /= statCrlf stats
  where
    stats = textStats content

-- | The content with each CR that comes right before an LF dropped.
dropCrBeforeLf :: ByteString -> ByteString
dropCrBeforeLf content = BS.intercalate "\n" (zipWith ($) strips pieces)
  where
    pieces = BS.split newline content
    -- Every piece but the last ended at an LF.
    strips = replicate (length pieces - 1) dropFinalCr ++ [id]
    dropFinalCr piece = case BS.unsnoc piece of
      Just (rest, byte) | byte == carriageReturn -> rest
      _ -> piece

-- ---------------------------------------------------------------------------
-- What content looks like
-- ---------------------------------------------------------------------------

-- | The counts the end-of-line conversion decides by, over the content
-- but a final end-of-file character.
data TextStats = TextStats
  { statNul :: !Int,
    statCr :: !Int,
    statLf :: !Int,
    statCrlf :: !Int,
    statPrintable :: !Int,
    statNonPrintable :: !Int
  }

-- A CRLF is counted at its LF, which follows the CR it is counted with.
textStats :: ByteString -> TextStats
textStats content = fst (BS.foldl' step (TextStats 0 0 0 0 0 0, 0) counted)
  where
    counted = case BS.unsnoc content of
      Just (rest, byte) | byte == endOfFile -> rest
      _ -> content
    step (!stats, previous) byte = (tally stats previous byte, byte)
    tally stats previous byte
      | byte > 0x1F && byte /= 0x7F = stats {statPrintable = statPrintable stats + 1}
      | byte == 0 = stats {statNul = statNul stats + 1, statNonPrintable = statNonPrintable stats + 1}
      | byte == newline = stats {statLf = statLf stats + 1, statCrlf = statCrlf stats + fromEnum (previous == carriageReturn)}
      | byte == carriageReturn = stats {statCr = statCr stats + 1}
      | byte `elem` [0x09, 0x0C, 0x0B, 0x08, 0x1B] = stats {statPrintable = statPrintable stats + 1}
      | otherwise = stats {statNonPrintable = statNonPrintable stats + 1}

-- | Whether the end-of-line conversion takes the content for binary: a
-- lone CR, a NUL, or more than one non-printable byte for each 128
-- printable ones.
statsBinary :: TextStats -> Bool
statsBinary stats =
  statCr stats /= statCrlf stats
    || statNul stats > 0
    || (statPrintable stats `shiftR` 7) < statNonPrintable stats

-- | Whether the ident filter takes the content for binary: a byte order
-- mark of UTF-16 or UTF-32, a NUL, or more than one non-printable byte,
-- white space aside, for each 128 printable ones.
looksBinary :: ByteString -> Bool
looksBinary content = wideBom || BS.elem 0 body || (printable `shiftR` 7) < nonPrintable
  where
    (wideBom, body) = case byteOrderMark content of
      Just (wide, skipped) -> (wide, BS.drop skipped content)
      Nothing -> (False, content)
    printable = BS.length (BS.filter printableByte body)
    nonPrintable = BS.length (BS.filter (\byte -> not (printableByte byte) && byte /= 0 && not (spaceByte byte)) body)
    printableByte byte = (byte > 0x1F && byte /= 0x7F) || byte `elem` [0x08, 0x1B, 0x0C]
    spaceByte byte = byte `elem` [0x20, 0x09, 0x0A, 0x0B, 0x0C, 0x0D]

-- | The byte order mark the content starts with, if any: whether it is
-- one of UTF-16 or UTF-32, and how many bytes it takes.
byteOrderMark :: ByteString -> Maybe (Bool, Int)
byteOrderMark content = case BS.unpack (BS.take 4 content) of
  0x00 : 0x00 : 0xFE : 0xFF : _ -> Just (True, 4)
  0xEF : 0xBB : 0xBF : _ -> Just (False, 3)
  0xFE : 0xFF : _ -> Just (True, 2)
  0xFF : 0xFE : 0x00 : 0x00 : _ -> Just (True, 4)
  0xFF : 0xFE : _ -> Just (True, 2)
  _ -> Nothing

-- | Where the ident filter finds the @$Id...$@ it replaces: from the
-- first @$@ before @Id@ to the next @$@, as upstream's library looks
-- for it.  Where the content runs out three bytes after a @$@ that is
-- not before @Id@, that @$@ starts the span, as the library's search
-- leaves it.
identSpan :: ByteString -> Maybe (Int, Int)
identSpan content = search 0 size Nothing
  where
    size = BS.length content
    search from remaining found
      | remaining > 3 = case BS.elemIndex dollar (BS.drop from content) of
          Nothing -> Nothing
          Just offset ->
            let at = from + offset
                after = size - at - 1
                next = at + 1
             in if after < 3
                  then Nothing
                  else
                    if "Id" `BS.isPrefixOf` BS.drop next content
                      then close next after at
                      else search next after (Just at)
      | otherwise = found >>= \at -> if remaining < 3 then Nothing else close from remaining at
    close from remaining at =
      (\offset -> (at, from + 2 + offset + 1)) <$> BS.elemIndex dollar (BS.take (remaining - 2) (BS.drop (from + 2) content))

dollar, newline, carriageReturn, endOfFile :: Word8
dollar = 0x24
newline = 0x0A
carriageReturn = 0x0D
endOfFile = 0x1A

-- ---------------------------------------------------------------------------
-- Blobs
-- ---------------------------------------------------------------------------

-- | The hash a repository names its objects by.
data ObjectFormat = Sha1Objects | Sha256Objects
  deriving (Eq, Show)

-- | The hash an object id is written in, told by its length: SHA-256's
-- 64 hex digits, or SHA-1's 40.
objectFormat :: ByteString -> ObjectFormat
objectFormat objectId = if BS.length objectId == 64 then Sha256Objects else Sha1Objects

-- | The name git gives the blob of the content, as the hex its object ids
-- are written in: the hash of @blob@, the content's length and a NUL,
-- then the content.
blobObjectId :: ObjectFormat -> ByteString -> ByteString
blobObjectId format content = TE.encodeUtf8 (bytesToHexText digest)
  where
    header = BS8.pack ("blob " ++ show (BS.length content)) <> BS.singleton 0
    digest = case format of
      Sha1Objects -> BA.convert (CH.hashFinalize (CH.hashUpdates (CH.hashInit :: CH.Context CH.SHA1) [header, content]))
      Sha256Objects -> BA.convert (CH.hashFinalize (CH.hashUpdates (CH.hashInit :: CH.Context CH.SHA256) [header, content]))
