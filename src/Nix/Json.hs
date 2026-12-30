{-# LANGUAGE LambdaCase #-}

-- | JSON as upstream Nix writes and reads it.
--
-- Upstream serializes through nlohmann::json, so @builtins.toJSON@, the
-- @__json@ environment entry of a structured-attributes derivation and the
-- @.attrs.json@ file its builder reads are all nlohmann's @dump()@ with no
-- indentation.  A derivation's @__json@ is hashed into its store path, so
-- 'renderJson' is identity, not presentation: every byte of it is
-- nlohmann's.  'parseJsonBytes' is the way back, for the builder, which
-- reads @__json@ out of a @.drv@ the way upstream's @nlohmann::json::parse@
-- does.  'parseJsonBytesInto' hands each value to a t'JsonBuilder' as it
-- reads it, an object's members in document order, for
-- @builtins.fromJSON@, which upstream reads through nlohmann's SAX
-- interface.  'parseJson' and 'parseJsonInto' read text the same way.
module Nix.Json
  ( -- * Values
    Json (..),

    -- * Rendering
    renderJson,
    renderJsonWith,
    renderIndentedJson,
    formatJsonFloat,
    jsonText,
    utf8Text,

    -- * Refusals
    expectJson,
    jsonTypeName,

    -- * Conversions
    jsonAsBool,
    jsonAsText,
    jsonAsArray,
    jsonMembers,
    jsonItems,
    versionMember,
    documentVersion,

    -- * Parsing
    IntegerRange (..),
    JsonBuilder (..),
    parseJson,
    parseJsonWith,
    parseJsonInto,
    parseJsonBytes,
    parseJsonBytesInto,
    JsonRefusal (..),
    refusalText,
  )
where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, ord)
import Data.Int (Int32, Int64)
import Data.List (intersperse)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word64, Word8)
import Numeric (floatToDigits, showHex)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- Values
-- ---------------------------------------------------------------------------

-- | A JSON value.  Strings are 'Text' because nlohmann refuses a string
-- that is not UTF-8 in both directions, so bytes reach JSON decoded once,
-- at the boundary that produced them.  Integers and floats stay apart, as
-- nlohmann keeps them: @1@ and @1.0@ render differently, and a builder's
-- @.attrs.sh@ treats them differently.
data Json
  = JsonNull
  | JsonBool !Bool
  | -- | Rendered in decimal.  A parse produces one only in its
    -- 'IntegerRange', signed 64-bit below zero in both.
    JsonInt !Integer
  | -- | A non-finite float renders as @null@, as nlohmann writes one.
    JsonFloat !Double
  | JsonString !Text
  | JsonArray ![Json]
  | -- | Members render in byte order of their names, the order of the
    -- @std::map@ nlohmann keeps them in.  'Text' compares by code point,
    -- which on UTF-8 is the same order.
    JsonObject !(Map Text Json)
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Rendering
-- ---------------------------------------------------------------------------

-- | A JSON value as nlohmann's @dump@ writes it ('renderJson'), for a
-- message.  'renderJson' writes UTF-8, so the decoding is exact.
jsonText :: Json -> Text
jsonText = TE.decodeUtf8Lenient . renderJson

-- | A JSON value of the type upstream's @ensureType@ expects, or its
-- refusal (json-utils.cc at 2.36.0), given the name nlohmann gives that
-- type and the match that takes the value when it has it.
expectJson :: Text -> (Json -> Maybe a) -> Json -> Either Text a
expectJson expected match value =
  maybe (Left ("Expected JSON value to be of type '" <> expected <> "' but it is of type '" <> jsonTypeName value <> "': " <> jsonText value)) Right (match value)

-- | The name nlohmann gives a JSON value's type.
jsonTypeName :: Json -> Text
jsonTypeName value = case value of
  JsonNull -> "null"
  JsonBool _ -> "boolean"
  JsonInt _ -> "number"
  JsonFloat _ -> "number"
  JsonString _ -> "string"
  JsonArray _ -> "array"
  JsonObject _ -> "object"

-- | nlohmann's @dump()@: no whitespace, members in name order, strings
-- escaped as 'escapeJsonString' describes, floats as 'formatJsonFloat'.
renderJson :: Json -> ByteString
renderJson = renderJsonWith id

-- | 'renderJson' with every string, member names included, passed through
-- a rewrite before it is escaped.  Upstream's builder rewrites the rendered
-- text instead (@rewriteStrings@ over @json.dump()@).  The two agree while
-- neither side of a rewrite holds a character JSON escapes; rewriting
-- first is what keeps the result JSON when a replacement does hold one,
-- as a Windows store directory holds backslashes.
renderJsonWith :: (Text -> Text) -> Json -> ByteString
renderJsonWith rewrite = BL.toStrict . BB.toLazyByteString . render
  where
    render JsonNull = "null"
    render (JsonBool True) = "true"
    render (JsonBool False) = "false"
    render (JsonInt n) = BB.integerDec n
    render (JsonFloat d)
      | isNaN d || isInfinite d = "null"
      | otherwise = TE.encodeUtf8Builder (formatJsonFloat d)
    render (JsonString s) = quoted s
    render (JsonArray items) = BB.char7 '[' <> commaSeparated (map render items) <> BB.char7 ']'
    render (JsonObject members) =
      BB.char7 '{' <> commaSeparated (map member (Map.toAscList members)) <> BB.char7 '}'
    member (name, value) = quoted name <> BB.char7 ':' <> render value
    quoted s = BB.char7 '"' <> escapeJsonString (rewrite s) <> BB.char7 '"'
    commaSeparated = mconcat . intersperse (BB.char7 ',')

-- | JSON as nlohmann's @dump(2)@ writes it, with a final newline: one
-- member or element per line, indented two spaces a level, so a change to one
-- entry is a change to its lines alone, and an object or array with nothing
-- in it as @{}@ or @[]@.  Any other value is written as 'renderJson' writes
-- it.
renderIndentedJson :: Json -> ByteString
renderIndentedJson value = BL.toStrict (BB.toLazyByteString (layout 0 value <> BB.char7 '\n'))
  where
    layout :: Int -> Json -> BB.Builder
    layout depth json = case json of
      JsonArray items@(_ : _) -> nested depth '[' ']' (map (layout (depth + 1)) items)
      JsonObject members
        | not (Map.null members) ->
            nested depth '{' '}' [BB.byteString (renderJson (JsonString key)) <> ": " <> layout (depth + 1) member | (key, member) <- Map.toAscList members]
      leaf -> BB.byteString (renderJson leaf)
    nested depth open close items =
      BB.char7 open
        <> mconcat (intersperse (BB.char7 ',') (map (\item -> newline (depth + 1) <> item) items))
        <> newline depth
        <> BB.char7 close
    newline depth = BB.char7 '\n' <> BB.byteString (BS8.replicate (2 * depth) ' ')

-- | The text a string of bytes is, or nlohmann's refusal to write one that
-- is not UTF-8, which names the first byte that no well-formed sequence has
-- there, or the last byte of one the string ends inside.
utf8Text :: ByteString -> Either Text Text
utf8Text bytes = lead 0
  where
    -- Every byte has been found well-formed at the end, so the decoding
    -- substitutes nothing.
    lead index = case BS.indexMaybe bytes index of
      Nothing -> Right (TE.decodeUtf8With lenientDecode bytes)
      Just byte
        | byte < firstNonAscii -> lead (index + 1)
        | otherwise -> maybe (badByte index byte) (trailing byte (index + 1)) (continuationRanges byte)
    trailing _ index [] = lead index
    trailing before index ((low, high) : more) = case BS.indexMaybe bytes index of
      Nothing -> refused ("incomplete UTF-8 string; last byte: 0x" <> upperHex 2 (fromIntegral before))
      Just byte
        | byte >= low && byte <= high -> trailing byte (index + 1) more
        | otherwise -> badByte index byte
    badByte index byte = refused ("invalid UTF-8 byte at index " <> T.pack (show index) <> ": 0x" <> upperHex 2 (fromIntegral byte))
    refused problem = Left ("[json.exception.type_error.316] " <> problem)

-- | nlohmann's @dump_escaped@ without @ensure_ascii@: two-character escapes
-- for the quote, the backslash, backspace, form feed, newline, carriage
-- return and tab; @\\u00xx@ in lowercase hex for the other control
-- characters; every other character as its UTF-8 bytes, DEL and @/@
-- included.
escapeJsonString :: Text -> BB.Builder
escapeJsonString s = case T.break needsEscape s of
  (plain, rest) ->
    TE.encodeUtf8Builder plain <> case T.uncons rest of
      Nothing -> mempty
      Just (c, more) -> escapeChar c <> escapeJsonString more
  where
    needsEscape c = c == '"' || c == '\\' || c < ' '
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c = "\\u00" <> BB.word8HexFixed (fromIntegral (ord c))

-- | Format a finite float exactly as nlohmann's @to_chars@ does: shortest
-- round-trip digits, laid out as plain decimal only while the decimal
-- point lands within positions 'jsonMinPointPos'..'jsonMaxPointPos', a
-- @.0@ suffix on integral values, and otherwise @d.ddde+XX@ with a signed
-- exponent of at least two digits.  Zero is @0.0@ (sign preserved).
-- Digits come from 'floatToDigits', which is always shortest; nlohmann's
-- grisu2 can emit a longer-than-shortest form for rare values, an accepted
-- divergence.  Non-finite input is the caller's concern (JSON spells it
-- @null@).
formatJsonFloat :: Double -> Text
formatJsonFloat d
  | isNegativeZero d = "-0.0"
  | d == 0 = "0.0"
  | d < 0 = "-" <> formatJsonFloat (negate d)
  | otherwise =
      let (digitList, pointPos) = floatToDigits 10 d
          digits = concatMap show digitList
       in T.pack (jsonFloatLayout digits (length digits) pointPos)

-- | Positional layout of shortest digits with the decimal point at
-- @pointPos@, replicating nlohmann's @format_buffer@ branch by branch.
jsonFloatLayout :: String -> Int -> Int -> String
jsonFloatLayout digits digitCount pointPos
  -- Integral value with the point in plain range: digits, zeros, ".0".
  | digitCount <= pointPos && pointPos <= jsonMaxPointPos =
      digits <> replicate (pointPos - digitCount) '0' <> ".0"
  -- Point falls inside the digit run.
  | 0 < pointPos && pointPos <= jsonMaxPointPos =
      take pointPos digits <> "." <> drop pointPos digits
  -- Small magnitude: leading "0." and padding zeros.
  | jsonMinPointPos < pointPos && pointPos <= 0 =
      "0." <> replicate (negate pointPos) '0' <> digits
  -- Scientific notation.
  | otherwise = mantissa <> "e" <> exponentDigits (pointPos - 1)
  where
    mantissa = case digits of
      [single] -> [single]
      lead : rest -> lead : '.' : rest
      [] -> "0" -- unreachable: a positive double yields at least one digit

-- | nlohmann @format_buffer@ bounds (@kMaxExp@ = double's @digits10@,
-- @kMinExp@): plain decimal only while the decimal point position is in
-- (-4, 15]; everything else is scientific.
jsonMaxPointPos :: Int
jsonMaxPointPos = 15

-- | Lower point-position bound, exclusive.  See 'jsonMaxPointPos'.
jsonMinPointPos :: Int
jsonMinPointPos = -4

-- | nlohmann's @append_exponent@: the sign always, then the magnitude
-- zero-padded to at least two digits (@+05@, @-21@, @+308@).
exponentDigits :: Int -> String
exponentDigits e
  | e < 0 = '-' : padded (negate e)
  | otherwise = '+' : padded e
  where
    padded n
      | n < 10 = '0' : show n
      | otherwise = show n

-- ---------------------------------------------------------------------------
-- Conversions
-- ---------------------------------------------------------------------------

-- | A value of the type nlohmann converts it to, or its refusal of a value
-- of another type, given the name it gives the type and the match that
-- takes the value when it has it.
convertJson :: Text -> (Json -> Maybe a) -> Json -> Either Text a
convertJson expected match value =
  maybe (Left ("[json.exception.type_error.302] type must be " <> expected <> ", but is " <> jsonTypeName value)) Right (match value)

-- | A value converted to a Boolean, which only a Boolean is.
jsonAsBool :: Json -> Either Text Bool
jsonAsBool = convertJson "boolean" $ \case
  JsonBool b -> Just b
  _ -> Nothing

-- | A value converted to a string, which only a string is.
jsonAsText :: Json -> Either Text Text
jsonAsText = convertJson "string" $ \case
  JsonString s -> Just s
  _ -> Nothing

-- | A value converted to a list, which only an array is.
jsonAsArray :: Json -> Either Text [Json]
jsonAsArray = convertJson "array" $ \case
  JsonArray elements -> Just elements
  _ -> Nothing

-- | The members nlohmann's index by a name finds a value among: an
-- object's, none for null, which the index makes an object, and any other
-- value refused.
jsonMembers :: Json -> Either Text (Map Text Json)
jsonMembers value = case value of
  JsonObject members -> Right members
  JsonNull -> Right Map.empty
  other -> Left ("[json.exception.type_error.305] cannot use operator[] with a string argument with " <> jsonTypeName other)

-- | What nlohmann's iteration over a value's items visits: an object's
-- members, an array's elements under their indices, none for null, and any
-- other value once under an empty name.
jsonItems :: Json -> [(Text, Json)]
jsonItems value = case value of
  JsonNull -> []
  JsonObject members -> Map.toList members
  JsonArray elements -> zip (map (T.pack . show) [0 :: Int ..]) elements
  other -> [("", other)]

-- | The member that says which version of its format a document is in.
versionMember :: Text
versionMember = "version"

-- | A document's @version@ as a C @int@, 0 when it has none, as nlohmann
-- converts a value to one: an integer wrapped to 32 bits, two's complement,
-- so 4294967298 is 2; a fraction truncated toward zero, then wrapped the
-- same way, where C++ leaves one past an @int@'s range undefined; and a
-- Boolean 0 or 1.  Any other value, or a document that is no object, is
-- refused.
documentVersion :: Json -> Either Text Int32
documentVersion document = case document of
  JsonObject members -> maybe (Right 0) (convertJson "number" cInt) (Map.lookup versionMember members)
  other -> Left ("[json.exception.type_error.306] cannot use value() with " <> jsonTypeName other)
  where
    cInt value = case value of
      JsonInt n -> Just (fromInteger n)
      JsonFloat d -> Just (fromInteger (truncate d))
      JsonBool b -> Just (if b then 1 else 0)
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Parsing
-- ---------------------------------------------------------------------------

-- | Which integers a parse keeps past the signed 64-bit range.
data IntegerRange
  = -- | nlohmann's own, unsigned 64-bit above zero: what upstream's DOM
    -- parser reads a builder's @__json@ into.
    NlohmannRange
  | -- | The Nix integer range, as @builtins.fromJSON@ reads a document
    -- (json-to-value.cc at 2.25 and after).  Upstream's SAX consumer throws
    -- on reaching a number that fits only unsigned 64 bits, so the error is
    -- the first such number in the document, ahead of any later syntax
    -- error.
    NixRange
  deriving (Eq, Show)

-- | What a parse makes of each value it reads, as nlohmann's SAX interface
-- hands each to its consumer: an object's members arrive in the order the
-- document gives them, a name given twice each time it appears, each with
-- what its value was made into.
data JsonBuilder a = JsonBuilder
  { -- | @null@.
    buildNull :: !a,
    -- | @true@ or @false@.
    buildBool :: !(Bool -> a),
    -- | A number the parse reads as an integer.
    buildInt :: !(Integer -> a),
    -- | A number the parse reads as a float.
    buildFloat :: !(Double -> a),
    -- | A string, its escapes decoded.
    buildString :: !(Text -> a),
    -- | An array's elements, first to last.
    buildArray :: !([a] -> a),
    -- | An object's members, in document order.
    buildObject :: !([(Text, a)] -> a)
  }

-- | Makes the 'Json' nlohmann's DOM parser makes: a name given twice
-- keeps its last value, as the parser assigns each member in turn.
jsonBuilder :: JsonBuilder Json
jsonBuilder =
  JsonBuilder
    { buildNull = JsonNull,
      buildBool = JsonBool,
      buildInt = JsonInt,
      buildFloat = JsonFloat,
      buildString = JsonString,
      buildArray = JsonArray,
      buildObject = JsonObject . Map.fromList
    }

-- | Read one JSON document as nlohmann's @parse@ does: a single value with
-- optional whitespace around it, a leading byte order mark skipped, and
-- nothing after it.  A member name given twice keeps its last value, as
-- nlohmann's DOM parser assigns it.
parseJson :: Text -> Either Text Json
parseJson = parseJsonWith NlohmannRange

-- | 'parseJson' over a chosen 'IntegerRange'.
parseJsonWith :: IntegerRange -> Text -> Either Text Json
parseJsonWith range = parseJsonInto range jsonBuilder

-- | 'parseJsonWith' handing each value it reads to a builder, as
-- nlohmann's SAX interface does, rather than making a 'Json'.
parseJsonInto :: IntegerRange -> JsonBuilder a -> Text -> Either Text a
parseJsonInto range builder = either (Left . refusalText) Right . parseJsonBytesInto range builder . TE.encodeUtf8

-- | Why a document was refused.
data JsonRefusal
  = -- | nlohmann's parser refused it, with the text of its exception: a
    -- @parse_error@, or an @out_of_range@ for a float past the double
    -- range.
    MalformedJson !Text
  | -- | Under 'NixRange', it holds an integer past the Nix integer range,
    -- which upstream's SAX consumer refuses in its own words.
    IntegerOutOfRange !Text
  deriving (Eq, Show)

-- | A refusal's message.
refusalText :: JsonRefusal -> Text
refusalText refusal = case refusal of
  MalformedJson message -> message
  IntegerOutOfRange message -> message

-- | 'parseJson' over the document's bytes ('parseJsonBytesInto').
parseJsonBytes :: ByteString -> Either JsonRefusal Json
parseJsonBytes = parseJsonBytesInto NlohmannRange jsonBuilder

-- | 'parseJsonInto' over the document's bytes, read as nlohmann's lexer
-- and parser read them (lexer.hpp and parser.hpp, the same at 3.11.3 and
-- 3.12.0): a string's bytes must be UTF-8, and a malformed document is
-- refused with the text of nlohmann's exception, which upstream's
-- @builtins.fromJSON@ and its builder report as it is.
parseJsonBytesInto :: IntegerRange -> JsonBuilder a -> ByteString -> Either JsonRefusal a
parseJsonBytesInto range builder input = do
  let (firstToken, afterFirst) = scanFirst input
  (value, afterValue) <- parseValue range builder input firstToken afterFirst
  case scan input afterValue of
    (EndOfInput, _) -> Right value
    (other, afterOther) -> Left (MalformedJson (syntaxError input afterOther other (Just "end of input") "value"))

-- | A value a parse made and where the lexer stands after it, the value
-- forced, so a parse leaves no thunk of a builder's behind it.
built :: a -> Cursor -> Either JsonRefusal (a, Cursor)
built !value cursor = Right (value, cursor)

-- | One value, from its first token, as nlohmann's @sax_parse_internal@
-- reads it, and where the lexer stands after it.
parseValue :: IntegerRange -> JsonBuilder a -> ByteString -> Token -> Cursor -> Either JsonRefusal (a, Cursor)
parseValue range builder input = value
  where
    value token cursor = case token of
      BeginObject -> object cursor
      BeginArray -> array cursor
      StringToken s -> built (buildString builder s) cursor
      NumberToken n -> number n cursor
      LiteralTrue -> built (buildBool builder True) cursor
      LiteralFalse -> built (buildBool builder False) cursor
      LiteralNull -> built (buildNull builder) cursor
      LexError _ -> Left (MalformedJson (syntaxError input cursor token Nothing "value"))
      EndOfInput
        | charactersRead cursor == 1 -> Left (MalformedJson (parseErrorAt input cursor emptyInputMessage))
      _ -> Left (MalformedJson (syntaxError input cursor token (Just "'[', '{', or a literal") "value"))
    array cursor = case scan input cursor of
      (EndArray, afterEnd) -> built (buildArray builder []) afterEnd
      (token, afterToken) -> elements [] token afterToken
    elements acc token cursor = do
      (element, afterElement) <- value token cursor
      case scan input afterElement of
        (ValueSeparator, afterSeparator) -> uncurry (elements (element : acc)) (scan input afterSeparator)
        (EndArray, afterEnd) -> built (buildArray builder (reverse (element : acc))) afterEnd
        (other, afterOther) -> Left (MalformedJson (syntaxError input afterOther other (Just "']'") "array"))
    object cursor = case scan input cursor of
      (EndObject, afterEnd) -> built (buildObject builder []) afterEnd
      (token, afterToken) -> members [] token afterToken
    members acc keyToken cursor = case keyToken of
      StringToken name -> case scan input cursor of
        (NameSeparator, afterSeparator) -> do
          (member, afterMember) <- uncurry value (scan input afterSeparator)
          let gathered = (name, member) : acc
          case scan input afterMember of
            (ValueSeparator, afterComma) -> uncurry (members gathered) (scan input afterComma)
            (EndObject, afterEnd) -> built (buildObject builder (reverse gathered)) afterEnd
            (other, afterOther) -> Left (MalformedJson (syntaxError input afterOther other (Just "'}'") "object"))
        (other, afterOther) -> Left (MalformedJson (syntaxError input afterOther other (Just "':'") "object separator"))
      other -> Left (MalformedJson (syntaxError input cursor other (Just "string literal") "object key"))
    -- An integer past the signed 64-bit range is upstream's own refusal
    -- under 'NixRange', and a float past the double range nlohmann's
    -- out_of_range 406, naming the number as written.
    number n cursor = case n of
      UnsignedNumber u
        | range == NixRange && u > toInteger (maxBound :: Int64) ->
            Left (IntegerOutOfRange ("unsigned json number " <> T.pack (show u) <> " outside of Nix integer range"))
        | otherwise -> built (buildInt builder u) cursor
      SignedNumber s -> built (buildInt builder s) cursor
      FloatNumber d
        | isInfinite d -> Left (MalformedJson ("[json.exception.out_of_range.406] number overflow parsing '" <> tokenString input cursor <> "'"))
        | otherwise -> built (buildFloat builder d) cursor

-- | Where nlohmann's lexer stands, which its errors report: how many bytes
-- it has read, whether its last read found the end of the input, which it
-- counts as one character more, and where the token string it quotes
-- begins.  That string is every byte read since the last string or number
-- began, or since the start, as the lexer clears it only there.  The lexer
-- puts back the byte after a number, and putting back a newline leaves the
-- column it counts at 0 until it reads the newline again (@unget@ in
-- lexer.hpp), which an error at that number shows.
data Cursor = Cursor
  { cuRead :: !Int,
    cuAtEnd :: !Bool,
    cuQuoted :: !Int,
    cuPutBackNewline :: !Bool
  }

-- | A token of nlohmann's lexer, or its error.
data Token
  = BeginArray
  | EndArray
  | BeginObject
  | EndObject
  | NameSeparator
  | ValueSeparator
  | LiteralTrue
  | LiteralFalse
  | LiteralNull
  | StringToken !Text
  | NumberToken !NumberValue
  | EndOfInput
  | -- | What the lexer could not read, in its words.
    LexError !Text

-- | A number as nlohmann's lexer types it: unsigned 64-bit without a sign,
-- signed 64-bit with one, and a float with a fraction or an exponent or
-- past either range (strtoull, strtoll and strtod, which 'readMaybe'
-- matches: correctly rounded, infinite past the double range).
data NumberValue
  = UnsignedNumber !Integer
  | SignedNumber !Integer
  | FloatNumber !Double

-- | A token as nlohmann's @token_type_name@ names it.
tokenName :: Token -> Text
tokenName token = case token of
  BeginArray -> "'['"
  EndArray -> "']'"
  BeginObject -> "'{'"
  EndObject -> "'}'"
  NameSeparator -> "':'"
  ValueSeparator -> "','"
  LiteralTrue -> "true literal"
  LiteralFalse -> "false literal"
  LiteralNull -> "null literal"
  StringToken _ -> "string literal"
  NumberToken _ -> "number literal"
  EndOfInput -> "end of input"
  LexError _ -> "<parse error>"

-- | The characters the lexer counts as read, the end of the input one.
charactersRead :: Cursor -> Int
charactersRead cursor = cuRead cursor + fromEnum (cuAtEnd cursor)

-- | Where the lexer stands after reading the byte at an index, which past
-- the input finds its end.
readAt :: ByteString -> Int -> Int -> Cursor
readAt input index quoted
  | index < BS.length input = Cursor (index + 1) False quoted False
  | otherwise = Cursor (BS.length input) True quoted False

-- | The first token, after nlohmann's check of a byte order mark: a
-- document whose first byte is 0xEF must start with the whole mark, which
-- is passed over.
scanFirst :: ByteString -> (Token, Cursor)
scanFirst input = case BS.indexMaybe input 0 of
  Just 0xEF -> mark 1 [0xBB, 0xBF]
  _ -> scan input (Cursor 0 False 0 False)
  where
    mark index [] = scan input (Cursor index False 0 False)
    mark index (expected : rest)
      | BS.indexMaybe input index == Just expected = mark (index + 1) rest
      | otherwise = (LexError "invalid BOM; must be 0xEF 0xBB 0xBF if given", readAt input index 0)

-- | The token after the one that ended at a cursor, past JSON's
-- whitespace, as nlohmann's @scan@ reads it.  A NUL byte ends the input,
-- as nlohmann has it.
scan :: ByteString -> Cursor -> (Token, Cursor)
scan input (Cursor start _ quoted _) = case BS.indexMaybe input at of
  Nothing -> (EndOfInput, here)
  Just byte -> case byte of
    0x5B -> (BeginArray, here)
    0x5D -> (EndArray, here)
    0x7B -> (BeginObject, here)
    0x7D -> (EndObject, here)
    0x3A -> (NameSeparator, here)
    0x2C -> (ValueSeparator, here)
    0x74 -> literal "true" LiteralTrue
    0x66 -> literal "false" LiteralFalse
    0x6E -> literal "null" LiteralNull
    0x22 -> scanString input at
    0x2D -> scanNumber input at
    0x00 -> (EndOfInput, here)
    _
      | isDigitByte byte -> scanNumber input at
      | otherwise -> (LexError "invalid literal", here)
  where
    at = start + BS.length (BS.takeWhile isJsonSpace (BS.drop start input))
    here = readAt input at quoted
    literal word token =
      case [index | (index, expected) <- zip [at + 1 ..] (BS.unpack (BS.drop 1 word)), BS.indexMaybe input index /= Just expected] of
        [] -> (token, Cursor (at + BS.length word) False quoted False)
        index : _ -> (LexError "invalid literal", readAt input index quoted)

-- | JSON's insignificant whitespace: space, tab, newline, carriage return.
isJsonSpace :: Word8 -> Bool
isJsonSpace byte = byte == 0x20 || byte == 0x09 || byte == 0x0A || byte == 0x0D

-- | An ASCII digit.
isDigitByte :: Word8 -> Bool
isDigitByte byte = byte >= 0x30 && byte <= 0x39

-- | A string from its opening quote at an index, as nlohmann's
-- @scan_string@ reads it, the token string starting at the quote: a
-- control character must arrive escaped, an escape must be one JSON
-- defines, a @\\u@ escape naming a UTF-16 high surrogate must be followed
-- by one naming a low surrogate, and every other byte must be UTF-8.
scanString :: ByteString -> Int -> (Token, Cursor)
scanString input open = go [] (open + 1) (open + 1)
  where
    failAt index message = (LexError ("invalid string: " <> message), readAt input index open)
    -- The bytes from the run's start to the index are held as they are,
    -- and taken as one slice where an escape or the closing quote ends
    -- the run.
    go chunks runStart index =
      let next = index + BS.length (BS.takeWhile isPlainStringByte (BS.drop index input))
          run = BS.take (next - runStart) (BS.drop runStart input)
          gathered = if BS.null run then chunks else run : chunks
       in case BS.indexMaybe input next of
            Nothing -> failAt next "missing closing quote"
            Just 0x22 -> (StringToken (TE.decodeUtf8With lenientDecode (BS.concat (reverse gathered))), Cursor (next + 1) False open False)
            Just 0x5C -> escape gathered (next + 1)
            Just byte
              | byte < 0x20 -> failAt next (controlCharacterMessage byte)
              | otherwise -> utf8Sequence chunks runStart next byte
    escape chunks index = case BS.indexMaybe input index >>= escapedByte of
      Just decoded -> go (BS.singleton decoded : chunks) (index + 1) (index + 1)
      Nothing
        | BS.indexMaybe input index == Just 0x75 -> unicode chunks index
        | otherwise -> failAt index "forbidden character after backslash"
    -- The escape's @u@ is at the index; its four hex digits follow.
    unicode chunks u = case codeUnitAt input (u + 1) of
      Left bad -> failAt bad hexDigitsMessage
      Right unit
        | isHighSurrogate unit -> lowHalf chunks unit (u + 5)
        | isLowSurrogate unit -> failAt (u + 4) "surrogate U+DC00..U+DFFF must follow U+D800..U+DBFF"
        | otherwise -> go (codePointBytes unit : chunks) (u + 5) (u + 5)
    lowHalf chunks high index
      | BS.indexMaybe input index /= Just 0x5C = failAt index surrogatePairMessage
      | BS.indexMaybe input (index + 1) /= Just 0x75 = failAt (index + 1) surrogatePairMessage
      | otherwise = case codeUnitAt input (index + 2) of
          Left bad -> failAt bad hexDigitsMessage
          Right low
            | isLowSurrogate low -> go (codePointBytes (surrogateBase + (high - highSurrogateMin) * surrogateSpan + (low - lowSurrogateMin)) : chunks) (index + 6) (index + 6)
            | otherwise -> failAt (index + 5) surrogatePairMessage
    utf8Sequence chunks runStart lead leadByte = case continuationRanges leadByte of
      Nothing -> failAt lead "ill-formed UTF-8 byte"
      Just ranges ->
        case [index | (index, (low, high)) <- zip [lead + 1 ..] ranges, not (maybe False (\byte -> byte >= low && byte <= high) (BS.indexMaybe input index))] of
          bad : _ -> failAt bad "ill-formed UTF-8 byte"
          [] -> go chunks runStart (lead + 1 + length ranges)
    hexDigitsMessage = "'\\u' must be followed by 4 hex digits"
    surrogatePairMessage = "surrogate U+D800..U+DBFF must be followed by U+DC00..U+DFFF"
    isHighSurrogate unit = unit >= highSurrogateMin && unit < lowSurrogateMin
    isLowSurrogate unit = unit >= lowSurrogateMin && unit < lowSurrogateMin + surrogateSpan

-- | A byte a string holds as it is: printable ASCII but the quote and the
-- backslash.
isPlainStringByte :: Word8 -> Bool
isPlainStringByte byte = byte >= 0x20 && byte < firstNonAscii && byte /= 0x22 && byte /= 0x5C

-- | The lowest byte that is not ASCII.
firstNonAscii :: Word8
firstNonAscii = 0x80

-- | The byte a one-character escape stands for.
escapedByte :: Word8 -> Maybe Word8
escapedByte byte = case byte of
  0x22 -> Just 0x22
  0x5C -> Just 0x5C
  0x2F -> Just 0x2F
  0x62 -> Just 0x08
  0x66 -> Just 0x0C
  0x6E -> Just 0x0A
  0x72 -> Just 0x0D
  0x74 -> Just 0x09
  _ -> Nothing

-- | The bytes that may follow a UTF-8 lead byte, one range for each, as
-- nlohmann's lexer checks them, which admits no overlong form and no
-- surrogate; 'Nothing' for a byte that leads no sequence.
continuationRanges :: Word8 -> Maybe [(Word8, Word8)]
continuationRanges lead
  | lead >= 0xC2 && lead <= 0xDF = Just [continuation]
  | lead == 0xE0 = Just [(0xA0, 0xBF), continuation]
  | (lead >= 0xE1 && lead <= 0xEC) || lead == 0xEE || lead == 0xEF = Just [continuation, continuation]
  | lead == 0xED = Just [(0x80, 0x9F), continuation]
  | lead == 0xF0 = Just [(0x90, 0xBF), continuation, continuation]
  | lead >= 0xF1 && lead <= 0xF3 = Just [continuation, continuation, continuation]
  | lead == 0xF4 = Just [(0x80, 0x8F), continuation, continuation]
  | otherwise = Nothing
  where
    continuation = (0x80, 0xBF)

-- | nlohmann's refusal of a control character written raw in a string,
-- naming it and its escapes.
controlCharacterMessage :: Word8 -> Text
controlCharacterMessage byte =
  "control character U+" <> code <> " (" <> name <> ") must be escaped to \\u" <> code <> maybe "" (" or " <>) (lookup byte shortEscapes)
  where
    code = hex4 (fromIntegral byte)
    name = case drop (fromIntegral byte) controlCharacterNames of
      known : _ -> known
      [] -> code
    shortEscapes = [(0x08, "\\b"), (0x09, "\\t"), (0x0A, "\\n"), (0x0C, "\\f"), (0x0D, "\\r")]

-- | The ASCII names of the control characters U+0000 to U+001F.
controlCharacterNames :: [Text]
controlCharacterNames =
  ["NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL", "BS", "HT", "LF", "VT", "FF", "CR", "SO", "SI", "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB", "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US"]

-- | A number four upper-case hex digits wide.
hex4 :: Int -> Text
hex4 = upperHex 4

-- | A number in upper-case hex, with zeros before it up to a width.
upperHex :: Int -> Int -> Text
upperHex width n = T.justifyRight width '0' (T.toUpper (T.pack (showHex n "")))

-- | UTF-16 surrogate ranges: high surrogates from U+D800, low from U+DC00,
-- each 0x400 wide, a pair naming a code point from U+10000.
highSurrogateMin, lowSurrogateMin, surrogateSpan, surrogateBase :: Int
highSurrogateMin = 0xD800
lowSurrogateMin = 0xDC00
surrogateSpan = 0x400
surrogateBase = 0x10000

-- | The four hex digits of a @\\u@ escape from an index, either case, or
-- the index of the first byte that is not one.
codeUnitAt :: ByteString -> Int -> Either Int Int
codeUnitAt input start = foldM step 0 [start .. start + 3]
  where
    step acc index = maybe (Left index) (\digit -> Right (acc * 16 + digit)) (BS.indexMaybe input index >>= hexDigitValue)
    hexDigitValue byte
      | isDigitByte byte = Just (fromIntegral byte - 0x30)
      | byte >= 0x61 && byte <= 0x66 = Just (fromIntegral byte - 0x57)
      | byte >= 0x41 && byte <= 0x46 = Just (fromIntegral byte - 0x37)
      | otherwise = Nothing

-- | A code point's UTF-8 bytes.  Every code point a @\\u@ escape or a
-- surrogate pair names is a scalar value.
codePointBytes :: Int -> ByteString
codePointBytes = TE.encodeUtf8 . T.singleton . chr

-- | A number from its first byte at an index, as nlohmann's @scan_number@
-- reads it, the token string starting there: an optional minus, an
-- integer part with no leading zero, an optional fraction and exponent.
-- The byte after it is read and put back, so the number ends the cursor.
scanNumber :: ByteString -> Int -> (Token, Cursor)
scanNumber input start = case BS.indexMaybe input start of
  Just 0x2D
    | BS.indexMaybe input (start + 1) == Just 0x30 -> fractionOrExponent (start + 2)
    | digitAt (start + 1) -> fractionOrExponent (digitsFrom (start + 1))
    | otherwise -> failAt (start + 1) "expected digit after '-'"
  Just 0x30 -> fractionOrExponent (start + 1)
  _ -> fractionOrExponent (digitsFrom start)
  where
    failAt index message = (LexError ("invalid number; " <> message), readAt input index start)
    digitAt index = maybe False isDigitByte (BS.indexMaybe input index)
    digitsFrom index = index + BS.length (BS.takeWhile isDigitByte (BS.drop index input))
    isExponentMark byte = byte == 0x65 || byte == 0x45
    fractionOrExponent index = case BS.indexMaybe input index of
      Just 0x2E
        | digitAt (index + 1) -> exponentOrEnd (digitsFrom (index + 1))
        | otherwise -> failAt (index + 1) "expected digit after '.'"
      _ -> exponentOrEnd index
    exponentOrEnd index = case BS.indexMaybe input index of
      Just mark | isExponentMark mark -> exponentPart (index + 1)
      _ -> done index
    exponentPart index = case BS.indexMaybe input index of
      Just sign
        | sign == 0x2B || sign == 0x2D ->
            if digitAt (index + 1)
              then done (digitsFrom (index + 1))
              else failAt (index + 1) "expected digit after exponent sign"
      _
        | digitAt index -> done (digitsFrom index)
        | otherwise -> failAt index "expected '+', '-', or digit after exponent"
    done end = (NumberToken (numberValue (BS.take (end - start) (BS.drop start input))), Cursor end False start (BS.indexMaybe input end == Just 0x0A))

-- | The value of a number nlohmann's lexer has read.  One with neither a
-- fraction nor an exponent is an integer while it fits nlohmann's integer
-- types (strtoll below zero, strtoull above) and a float past them, as
-- nlohmann falls back.
numberValue :: ByteString -> NumberValue
numberValue lexeme
  | BS.any (\byte -> byte == 0x2E || byte == 0x65 || byte == 0x45) lexeme = asFloat
  | otherwise = case readMaybe written :: Maybe Integer of
      Just n
        | BS.isPrefixOf "-" lexeme && n >= toInteger (minBound :: Int64) -> SignedNumber n
        | not (BS.isPrefixOf "-" lexeme) && n <= toInteger (maxBound :: Word64) -> UnsignedNumber n
      _ -> asFloat
  where
    written = BS8.unpack lexeme
    asFloat = FloatNumber (fromMaybe (0 / 0) (readMaybe written))

-- | nlohmann's @parse_error@ 101 where the lexer stands: the line,
-- counted from 1, and the characters read on it.
parseErrorAt :: ByteString -> Cursor -> Text -> Text
parseErrorAt input cursor message =
  "[json.exception.parse_error.101] parse error at line " <> T.pack (show (BS.count 0x0A readBytes + 1)) <> ", column " <> T.pack (show column) <> ": " <> message
  where
    readBytes = BS.take (cuRead cursor) input
    column
      | cuPutBackNewline cursor = 0
      | otherwise = BS.length (BS.takeWhileEnd (/= 0x0A) readBytes) + fromEnum (cuAtEnd cursor)

-- | nlohmann's @exception_message@: the context the parser was in, the
-- token it found, or the lexer's error and the token string, and the
-- token it expected, if it names one.
syntaxError :: ByteString -> Cursor -> Token -> Maybe Text -> Text -> Text
syntaxError input cursor found expected context =
  parseErrorAt input cursor ("syntax error while parsing " <> context <> " - " <> foundText <> maybe "" ("; expected " <>) expected)
  where
    foundText = case found of
      LexError message -> message <> "; last read: '" <> tokenString input cursor <> "'"
      other -> "unexpected " <> tokenName other

-- | nlohmann's refusal of a document with nothing in it.
emptyInputMessage :: Text
emptyInputMessage = "attempting to parse an empty input; check that your input string or stream contains the expected JSON"

-- | The token string an error quotes, each control character written as
-- @\<U+XXXX\>@ (nlohmann's @get_token_string@).
tokenString :: ByteString -> Cursor -> Text
tokenString input cursor =
  TE.decodeUtf8With lenientDecode (BS.concatMap escaped (BS.take (cuRead cursor - cuQuoted cursor) (BS.drop (cuQuoted cursor) input)))
  where
    escaped byte
      | byte <= 0x1F = TE.encodeUtf8 ("<U+" <> hex4 (fromIntegral byte) <> ">")
      | otherwise = BS.singleton byte
