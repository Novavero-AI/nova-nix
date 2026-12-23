-- | Reading a TOML 1.0.0 document, as upstream Nix's parser reads one for
-- @builtins.fromTOML@.  Keys, values and headers are read from the left, so
-- what a character means is settled by the construct it stands in: a @#@,
-- a comma or a quote inside a string is that string's.
--
-- A thing cannot be both a value, a table and an array of tables, as under
-- upstream.  A key assigned twice, or a table opened twice, is not refused:
-- the later assignment is taken and the openings share one table.
module Nix.Toml
  ( TOMLValue (..),
    parseTOML,
  )
where

import Data.Bifunctor (first)
import Data.Char (chr, digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, isOctDigit)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Read (readMaybe)

-- | A value of a TOML document.
data TOMLValue
  = TOMLStr !Text
  | TOMLInt !Int64
  | TOMLFloat !Double
  | TOMLBool !Bool
  | TOMLArray ![TOMLValue]
  | TOMLTable !(Map Text TOMLValue)
  | -- | A date, a time, or both, which no Nix value holds.
    TOMLDatetime
  deriving (Eq, Show)

-- | Why a document is refused, and the input from where it is.
data Refused = Refused !Text !Text

-- | A construct read from the start of the input, and the input after it.
type Reader a = Text -> Either Refused (a, Text)

-- | Parse a TOML document into its top-level table, or say at which line
-- it is not TOML.
parseTOML :: Text -> Either Text TOMLValue
parseTOML input = case document document0 of
  Right table -> Right (TOMLTable (Map.map frozen table))
  Left (Refused message rest) -> Left ("line " <> T.pack (show (lineOf rest)) <> ": " <> message)
  where
    -- Upstream's parser reads past one.
    document0 = fromMaybe input (T.stripPrefix byteOrderMark input)
    byteOrderMark = "\xFEFF"
    lineOf rest = 1 + T.count "\n" (T.dropEnd (T.length rest) document0)

refuse :: Text -> Text -> Either Refused a
refuse message rest = Left (Refused message rest)

-- ---------------------------------------------------------------------------
-- The document
-- ---------------------------------------------------------------------------

document :: Text -> Either Refused Table
document = go [] Map.empty
  where
    go section !root input
      | T.null line = Right root
      | Just rest <- T.stripPrefix "[[" line = do
          (path, after) <- header "]]" rest
          updated <- placed line (appendTable path root)
          go (NE.toList path) updated after
      | Just rest <- T.stripPrefix "[" line = do
          (path, after) <- header "]" rest
          updated <- placed line (openTable path root)
          go (NE.toList path) updated after
      | startsLineEnd line = lineEnd line >>= go section root
      | otherwise = do
          ((keys, value), after) <- keyValue line
          -- Upstream's parser looks for a header before it looks for the
          -- newline, so one may follow a value on its line.
          let next = skipSpace after
          rest <- if "[" `T.isPrefixOf` next then Right next else lineEnd next
          updated <- placed line (along section (assign keys value) root)
          go section updated rest
      where
        line = skipSpace input
    header close rest = do
      (path, after) <- dottedKey (skipSpace rest)
      closed <- expect close after
      (,) path <$> lineEnd closed
    startsLineEnd line = any (`T.isPrefixOf` line) ["#", "\n", "\r"]

-- | A change to the tables, refused where it starts.
placed :: Text -> Either Text a -> Either Refused a
placed at = either (`refuse` at) Right

isSpace :: Char -> Bool
isSpace c = c == ' ' || c == '\t'

-- | A character no string and no comment holds as it is.
isControl :: Char -> Bool
isControl c = (c < ' ' && c /= '\t') || c == '\DEL'

skipSpace :: Text -> Text
skipSpace = T.dropWhile isSpace

expect :: Text -> Text -> Either Refused Text
expect token input = maybe (refuse ("expected '" <> token <> "'") input) Right (T.stripPrefix token input)

-- | A newline at the start of the input, a line feed with or without a
-- carriage return before it, and the input after it.
newline :: Text -> Maybe (Text, Text)
newline input
  | Just rest <- T.stripPrefix "\n" input = Just ("\n", rest)
  | Just rest <- T.stripPrefix "\r\n" input = Just ("\r\n", rest)
  | otherwise = Nothing

-- | The input after a comment, if one is next: it runs to its newline.
skipComment :: Text -> Either Refused Text
skipComment input = case T.stripPrefix "#" input of
  Nothing -> Right input
  Just comment ->
    let rest = T.dropWhile (not . isControl) comment
     in if T.null rest || isJust (newline rest)
          then Right rest
          else refuse "a control character in a comment" rest

-- | What may follow a header or a value on its line.
lineEnd :: Text -> Either Refused Text
lineEnd input = do
  rest <- skipComment (skipSpace input)
  if T.null rest
    then Right rest
    else maybe (refuse "expected the end of the line" rest) (Right . snd) (newline rest)

-- | The input after any space, newlines and comments, as may stand between
-- the elements of an array.
skipBlank :: Text -> Either Refused Text
skipBlank input = do
  rest <- skipComment (skipSpace input)
  maybe (Right rest) (skipBlank . snd) (newline rest)

-- ---------------------------------------------------------------------------
-- Keys
-- ---------------------------------------------------------------------------

keyValue :: Reader (NonEmpty Text, TOMLValue)
keyValue input = do
  (keys, afterKeys) <- dottedKey input
  afterEquals <- expect "=" afterKeys
  (value, rest) <- valueAt (skipSpace afterEquals)
  pure ((keys, value), rest)

-- | A key and the keys dotted to it, with the space after the last.
dottedKey :: Reader (NonEmpty Text)
dottedKey input = do
  (key, afterKey) <- simpleKey input
  let rest = skipSpace afterKey
  case T.stripPrefix "." rest of
    Nothing -> pure (key :| [], rest)
    Just more -> do
      (keys, after) <- dottedKey (skipSpace more)
      pure (NE.cons key keys, after)

-- | A bare or a quoted key.  A multi-line string is not one.
simpleKey :: Reader Text
simpleKey input
  | any (`T.isPrefixOf` input) [basicQuotes, literalQuotes] = refuse "a multi-line string is not a key" input
  | Just rest <- T.stripPrefix "\"" input = basicString rest
  | Just rest <- T.stripPrefix "'" input = literalString rest
  | otherwise =
      let (key, rest) = T.span isBare input
       in if T.null key then refuse "expected a key" input else Right (key, rest)
  where
    isBare c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

-- ---------------------------------------------------------------------------
-- Values
-- ---------------------------------------------------------------------------

basicQuotes, literalQuotes :: Text
basicQuotes = "\"\"\""
literalQuotes = "'''"

valueAt :: Reader TOMLValue
valueAt input
  | Just rest <- T.stripPrefix basicQuotes input = string (multilineString '"' basicEscape (afterOpening rest))
  | Just rest <- T.stripPrefix literalQuotes input = string (multilineString '\'' noEscape (afterOpening rest))
  | Just rest <- T.stripPrefix "\"" input = string (basicString rest)
  | Just rest <- T.stripPrefix "'" input = string (literalString rest)
  | Just rest <- T.stripPrefix "[" input = array rest
  | Just rest <- T.stripPrefix "{" input = inlineTable rest
  | otherwise = scalar input
  where
    string = fmap (first TOMLStr)
    -- A newline right after the opening quotes is not of the string.
    afterOpening rest = maybe rest snd (newline rest)

-- | The elements of an array after its @[@.  A comma may follow the last.
array :: Reader TOMLValue
array = elements []
  where
    elements found input = do
      start <- skipBlank input
      case T.stripPrefix "]" start of
        Just rest -> close found rest
        Nothing -> do
          (value, afterValue) <- valueAt start
          after <- skipBlank afterValue
          case T.stripPrefix "," after of
            Just rest -> elements (value : found) rest
            Nothing -> expect "]" after >>= close (value : found)
    close found rest = Right (TOMLArray (reverse found), rest)

-- | The pairs of an inline table after its @{@, which stand on one line
-- with no comma after the last.
inlineTable :: Reader TOMLValue
inlineTable input = case T.stripPrefix "}" (skipSpace input) of
  Just rest -> Right (TOMLTable Map.empty, rest)
  Nothing -> pairs Map.empty input
  where
    pairs !table start = do
      let pair = skipSpace start
      ((keys, value), afterValue) <- keyValue pair
      updated <- placed pair (assign keys value table)
      let after = skipSpace afterValue
      case T.stripPrefix "," after of
        Just rest -> pairs updated rest
        Nothing -> (,) (TOMLTable (Map.map frozen updated)) <$> expect "}" after

-- ---------------------------------------------------------------------------
-- Strings
-- ---------------------------------------------------------------------------

-- | What a backslash and the input after it stand for, in a form of string
-- that has escapes.
type Escape = Maybe (Reader Text)

noEscape :: Escape
noEscape = Nothing

basicEscape :: Escape
basicEscape = Just escaped
  where
    escaped input = case T.uncons input of
      Just ('b', rest) -> Right ("\b", rest)
      Just ('t', rest) -> Right ("\t", rest)
      Just ('n', rest) -> Right ("\n", rest)
      Just ('f', rest) -> Right ("\f", rest)
      Just ('r', rest) -> Right ("\r", rest)
      Just ('"', rest) -> Right ("\"", rest)
      Just ('\\', rest) -> Right ("\\", rest)
      Just ('u', rest) -> codePoint shortEscapeDigits rest
      Just ('U', rest) -> codePoint longEscapeDigits rest
      _ -> refuse "an escape TOML does not define" input
    shortEscapeDigits = 4
    longEscapeDigits = 8

-- | The character a @\\u@ or @\\U@ escape names by its hex digits: a
-- Unicode scalar value, which a surrogate is not.
codePoint :: Int -> Reader Text
codePoint count input
  | T.length digits == count && T.all isHexDigit digits && named = Right (T.singleton (chr (fromInteger number)), rest)
  | otherwise = refuse "an escape that names no character" input
  where
    (digits, rest) = T.splitAt count input
    number = numberIn 16 digits
    named = number <= 0x10FFFF && (number < 0xD800 || number > 0xDFFF)

basicString :: Reader Text
basicString = singleLineString '"' basicEscape

literalString :: Reader Text
literalString = singleLineString '\'' noEscape

-- | A string after its opening quote, closed by the same on the same line.
singleLineString :: Char -> Escape -> Reader Text
singleLineString quote escape = go []
  where
    go !chunks input = do
      let (plain, rest) = T.break special input
          found = plain : chunks
      case T.uncons rest of
        Just (c, after)
          | c == quote -> Right (T.concat (reverse found), after)
          | c == '\\',
            Just escaped <- escape -> do
              (text, more) <- escaped after
              go (text : found) more
        _ -> refuse "a string that is not closed, or holds a control character" rest
    special c = c == quote || isControl c || (c == '\\' && isJust escape)

-- | A string after its three opening quotes.  It keeps its newlines, one
-- or two quotes are of it, and where it has escapes a backslash that ends
-- a line takes the newline and the blank space after it.
multilineString :: Char -> Escape -> Reader Text
multilineString quote escape = go []
  where
    go !chunks input = do
      let (plain, rest) = T.break special input
          found = plain : chunks
      case T.uncons rest of
        Just (c, after)
          | c == quote -> quotes found rest
          | c == '\\',
            Just escaped <- escape -> case continued after of
              Just more -> go found more
              Nothing -> do
                (text, more) <- escaped after
                go (text : found) more
        _
          | Just (ending, more) <- newline rest -> go (ending : found) more
          | otherwise -> refuse "a string that is not closed, or holds a control character" rest
    -- Up to two quotes may stand before the three that close.
    quotes found input
      | count < closingCount = go (run : found) rest
      | count < 2 * closingCount = Right (T.concat (reverse (T.drop closingCount run : found)), rest)
      | otherwise = refuse "too many quotes at the end of a string" input
      where
        (run, rest) = T.span (== quote) input
        count = T.length run
    closingCount = 3
    continued after = dropBlank . snd <$> newline (skipSpace after)
    dropBlank input =
      let rest = skipSpace input
       in maybe rest (dropBlank . snd) (newline rest)
    special c = c == quote || isControl c || (c == '\\' && isJust escape)

-- ---------------------------------------------------------------------------
-- Booleans, numbers, dates and times
-- ---------------------------------------------------------------------------

scalar :: Reader TOMLValue
scalar input
  | T.null token = refuse "expected a value" input
  | isDate token,
    Just time <- T.stripPrefix " " afterToken,
    startsTime time =
      let (second, rest) = T.span inScalar time
       in classified (token <> "T" <> second) rest
  | otherwise = classified token afterToken
  where
    (token, afterToken) = T.span inScalar input
    inScalar c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ['+', '-', '.', '_', ':']
    startsTime = (== "dd:") . shape . T.take 3
    classified word rest = either (`refuse` input) (\value -> Right (value, rest)) (scalarValue word)

scalarValue :: Text -> Either Text TOMLValue
scalarValue word = case word of
  "true" -> Right (TOMLBool True)
  "false" -> Right (TOMLBool False)
  "inf" -> float (1 / 0)
  "+inf" -> float (1 / 0)
  "-inf" -> float (negate (1 / 0))
  "nan" -> float (0 / 0)
  "+nan" -> float (0 / 0)
  "-nan" -> float (0 / 0)
  _
    | Just digits <- T.stripPrefix "0x" word -> based 16 isHexDigit digits
    | Just digits <- T.stripPrefix "0o" word -> based 8 isOctDigit digits
    | Just digits <- T.stripPrefix "0b" word -> based 2 (\c -> c == '0' || c == '1') digits
    | isDate word || isTime word || isDateTime word -> Right TOMLDatetime
    | otherwise -> decimalNumber word
  where
    float = Right . TOMLFloat
    based base isBaseDigit digits =
      maybe (notAValue word) (integer word . numberIn base) (digitGroups isBaseDigit digits)

notAValue :: Text -> Either Text a
notAValue word = Left ("not a value: " <> word)

-- | A decimal integer, or a float: an integer with a fraction, an
-- exponent, or both.
decimalNumber :: Text -> Either Text TOMLValue
decimalNumber word = do
  let (sign, unsigned) = case T.uncons word of
        Just ('+', rest) -> ("", rest)
        Just ('-', rest) -> ("-", rest)
        _ -> ("", word)
      (mantissa, exponentPart) = T.break (\c -> c == 'e' || c == 'E') unsigned
      (whole, fraction) = T.break (== '.') mantissa
  wholeDigits <- require (digitGroups isDigit whole >>= unpadded)
  fractionDigits <- traverse (require . digitGroups isDigit) (T.stripPrefix "." fraction)
  exponentDigits <- traverse (require . signedDigits . T.drop 1) (nonEmpty exponentPart)
  case (fractionDigits, exponentDigits) of
    (Nothing, Nothing) -> integer word (read10 (sign <> wholeDigits))
    _ -> do
      let spelled = sign <> wholeDigits <> maybe "" ("." <>) fractionDigits <> maybe "" ("e" <>) exponentDigits
      number <- require (readMaybe (T.unpack spelled))
      -- Upstream refuses a float a double holds only as an infinity, or
      -- with less than its full precision.
      let lost = isInfinite number || isDenormalized number || (number == 0 && T.any (`elem` ['1' .. '9']) mantissa)
      if lost then Left ("float out of range: " <> word) else Right (TOMLFloat number)
  where
    require = maybe (notAValue word) Right
    nonEmpty text = if T.null text then Nothing else Just text
    unpadded digits
      | digits /= "0" && "0" `T.isPrefixOf` digits = Nothing
      | otherwise = Just digits
    signedDigits text = case T.uncons text of
      Just (c, rest) | c == '+' || c == '-' -> (T.singleton c <>) <$> digitGroups isDigit rest
      _ -> digitGroups isDigit text
    read10 text = case T.stripPrefix "-" text of
      Just digits -> negate (numberIn 10 digits)
      Nothing -> numberIn 10 text

-- | The digits of a number, in which single underscores may stand between
-- two of them.
digitGroups :: (Char -> Bool) -> Text -> Maybe Text
digitGroups isBaseDigit text
  | all (\group -> not (T.null group) && T.all isBaseDigit group) groups = Just (T.concat groups)
  | otherwise = Nothing
  where
    groups = T.splitOn "_" text

-- | The number that digits of a base spell.  No more digits are read than
-- show a number to be past 64 bits, since each one costs the number so far.
numberIn :: Integer -> Text -> Integer
numberIn base = T.foldl' (\total c -> total * base + toInteger (digitToInt c)) 0 . T.take pastRange . T.dropWhile (== '0')
  where
    -- One digit more than the longest of a 64-bit number, in binary.
    pastRange = 65

-- | A value outside the 64-bit signed range is refused, as upstream's
-- parser refuses it: wrapping it would hand the evaluator another number.
integer :: Text -> Integer -> Either Text TOMLValue
integer word number
  | number < toInteger (minBound :: Int64) || number > toInteger (maxBound :: Int64) =
      Left ("integer out of 64-bit range: " <> word)
  | otherwise = Right (TOMLInt (fromInteger number))

-- | A text with each digit written @d@.
shape :: Text -> Text
shape = T.map (\c -> if isDigit c then 'd' else c)

isDate :: Text -> Bool
isDate = (== "dddd-dd-dd") . shape

-- | A time of day, with or without a fraction of its second.
isTime :: Text -> Bool
isTime text =
  shape clock == "dd:dd:dd"
    && maybe (T.null fraction) (\digits -> not (T.null digits) && T.all isDigit digits) (T.stripPrefix "." fraction)
  where
    (clock, fraction) = T.splitAt 8 text

-- | A date and a time, with or without the offset from UTC.
isDateTime :: Text -> Bool
isDateTime text =
  isDate date && case T.uncons rest of
    Just (separator, time) -> separator `elem` ['T', 't'] && isTime (withoutOffset time)
    Nothing -> False
  where
    (date, rest) = T.splitAt 10 text
    withoutOffset time
      | Just utc <- T.stripSuffix "Z" time = utc
      | Just utc <- T.stripSuffix "z" time = utc
      | (local, offset) <- T.splitAt (T.length time - 6) time,
        shape offset `elem` ["+dd:dd", "-dd:dd"] =
          local
      | otherwise = time

-- ---------------------------------------------------------------------------
-- Tables
-- ---------------------------------------------------------------------------

-- | What a key names while the document is read.
data Node
  = -- | A value written as one, which no header or dotted key adds to.
    Value !TOMLValue
  | Open !Table
  | -- | The tables of @[[headers]]@, the newest first, so that adding one and
    -- reaching the last cost the same however many there are.
    TableArray !(NonEmpty Table)

type Table = Map Text Node

frozen :: Node -> TOMLValue
frozen node = case node of
  Value value -> value
  Open table -> TOMLTable (Map.map frozen table)
  TableArray newestFirst -> TOMLArray (map (TOMLTable . Map.map frozen) (reverse (NE.toList newestFirst)))

-- | Change the table a header's path leads to, making the tables it lacks.
-- A path through an array of tables is one through its last.
along :: [Text] -> (Table -> Either Text Table) -> Table -> Either Text Table
along path change table = case path of
  [] -> change table
  key : keys -> do
    node <- case Map.lookup key table of
      Nothing -> Open <$> along keys change Map.empty
      Just (Open inner) -> Open <$> along keys change inner
      Just (TableArray (newest :| earlier)) -> do
        updated <- along keys change newest
        pure (TableArray (updated :| earlier))
      Just (Value _) -> Left (writtenValue key)
    pure $! Map.insert key node table

writtenValue :: Text -> Text
writtenValue key = "'" <> key <> "' is a value, which nothing adds to"

-- | Change what the last key of a header's path names.
atEnd :: NonEmpty Text -> (Text -> Maybe Node -> Either Text Node) -> Table -> Either Text Table
atEnd path change = along (NE.init path) $ \table -> do
  let key = NE.last path
  node <- change key (Map.lookup key table)
  pure $! Map.insert key node table

-- | Make the table a @[table]@ header names, keeping what it holds.
openTable :: NonEmpty Text -> Table -> Either Text Table
openTable path = atEnd path $ \key found -> case found of
  Nothing -> Right (Open Map.empty)
  Just (Open inner) -> Right (Open inner)
  Just (TableArray _) -> Left ("'" <> key <> "' is an array of tables, not a table")
  Just (Value _) -> Left (writtenValue key)

-- | Add a table to the array a @[[table]]@ header names.
appendTable :: NonEmpty Text -> Table -> Either Text Table
appendTable path = atEnd path $ \key found -> case found of
  Nothing -> Right (TableArray (Map.empty :| []))
  Just (TableArray tables) -> Right (TableArray (NE.cons Map.empty tables))
  Just (Open _) -> Left ("'" <> key <> "' is a table, not an array of tables")
  Just (Value _) -> Left (writtenValue key)

-- | Give a value to a key and the keys dotted to it, which reach into
-- tables alone.  It replaces no table and no array of tables.
assign :: NonEmpty Text -> TOMLValue -> Table -> Either Text Table
assign (key :| dotted) value table = do
  let found = Map.lookup key table
  node <- case dotted of
    [] -> case found of
      Just (Open _) -> Left ("'" <> key <> "' is a table, which a value does not replace")
      Just (TableArray _) -> Left ("'" <> key <> "' is an array of tables, which a value does not replace")
      _ -> Right (Value value)
    next : rest ->
      Open <$> case found of
        Nothing -> assign (next :| rest) value Map.empty
        Just (Open inner) -> assign (next :| rest) value inner
        Just (TableArray _) -> Left ("'" <> key <> "' is an array of tables, which a dotted key does not reach into")
        Just (Value _) -> Left (writtenValue key)
  pure $! Map.insert key node table
