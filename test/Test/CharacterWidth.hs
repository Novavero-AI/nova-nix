{-# LANGUAGE ScopedTypeVariables #-}

-- | The columns of a character as upstream's terminal filter counts them,
-- read from widecharwidth's header as Nix keeps it: the generator of
-- "Nix.Logger.CharacterWidth", the argument that runs it, and the tests
-- that hold the module to the header.
module Test.CharacterWidth
  ( -- * The header
    WidthTables,
    readWidthTables,
    headerColumns,

    -- * The generated module
    writeCharacterWidthsFlag,
    writeCharacterWidths,
    testCharacterWidths,
  )
where

import Control.Exception (IOException, displayException, try)
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Data.Char (toUpper)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Nix.Logger.CharacterWidth (codePointColumns)
import Numeric (showHex)
import System.Exit (die)
import System.FilePath ((</>))
import Test.Harness (TestResult (..), runTest)

-- | Where widecharwidth's header is kept, from the repository root: a
-- copy of the one Nix holds under src\/libutil\/widecharwidth at
-- 'headerTag', beside its licence.
headerPath :: FilePath
headerPath = "test" </> "data" </> "widecharwidth" </> "widechar_width.h"

-- | The tag of Nix the header is copied from.
headerTag :: Text
headerTag = "2.36.0"

-- | Where the generated module is committed, from the repository root.
modulePath :: FilePath
modulePath = "src" </> "Nix" </> "Logger" </> "CharacterWidth.hs"

-- | The argument that writes the module the header generates to
-- 'modulePath' in place of running the suite.
writeCharacterWidthsFlag :: String
writeCharacterWidthsFlag = "--write-character-widths"

-- | The command that runs the generator, from the repository root.
regenerateCommand :: Text
regenerateCommand = "cabal run --enable-tests -v0 nova-nix-test -- " <> T.pack writeCharacterWidthsFlag

-- | What the header answers for a code point (@widechar_wcwidth@), as the
-- columns upstream makes of each answer.
data WidthTables = WidthTables
  { -- | The tables @widechar_wcwidth@ consults, in its order, each as its
    -- ranges by their first code point and the columns its answer comes
    -- to.
    consultedTables :: ![(IntMap Int, Int)],
    -- | The columns its answer for a code point no table holds comes to.
    unlistedColumns :: !Int,
    -- | The version of Unicode the header is generated for.
    unicodeVersion :: !Text
  }

-- | The columns a code point takes by the header: those of the answer
-- @widechar_wcwidth@ gives from the first table it consults that holds
-- the code point, or where none does.
headerColumns :: WidthTables -> Int -> Int
headerColumns tables codePoint =
  fromMaybe (unlistedColumns tables) (listToMaybe [columns | (ranges, columns) <- consultedTables tables, holds ranges])
  where
    holds ranges = any ((codePoint <=) . snd) (IntMap.lookupLE codePoint ranges)

-- | Read the header at 'headerPath'.
readWidthTables :: IO (Either Text WidthTables)
readWidthTables = do
  read_ <- try (BS.readFile headerPath)
  pure $ first ((T.pack headerPath <> ": ") <>) $ case read_ of
    Left (err :: IOException) -> Left (T.pack (displayException err))
    Right bytes -> first (T.pack . displayException) (TE.decodeUtf8' bytes) >>= parseHeader

-- | The answers a header gives, read from it: the version of Unicode its
-- first comment names, the values of its special widths (its @enum@), its
-- tables of ranges, and the order in which @widechar_wcwidth@ consults
-- them and what it answers from each.  Each answer comes to the columns
-- @charWidthUTF8Helper@ (terminal.cc at 2.36.0) makes of it: one for an
-- ambiguous width, two for one widened in Unicode 9, none for any other
-- negative answer, and a width as it is.  Every table must be consulted,
-- and its ranges ascending, none overlapping the next, as the binary
-- search of @widechar_in_table@ needs them, and none past U+10FFFF.
parseHeader :: Text -> Either Text WidthTables
parseHeader header = do
  version <- case T.breakOn versionLead header of
    (_, found) | not (T.null found) -> Right (T.takeWhile (`notElem` ['\n', '\r']) (T.drop (T.length versionLead) found))
    _ -> Left "no line names the version of Unicode"
  specials <- Map.fromList <$> traverse special (filter (not . T.null) (map enumerator (T.lines (between "enum {" "};"))))
  ambiguous <- specialValue specials "widechar_ambiguous"
  widened <- specialValue specials "widechar_widened_in_9"
  declared <- Map.fromList <$> traverse table (drop 1 (T.splitOn declaration header))
  let body = between "int widechar_wcwidth(uint32_t c)" "}"
      consulted = map (fst . T.breakOn "_table, c)") (drop 1 (T.splitOn "widechar_in_table(widechar_" body))
      returned = map (T.strip . T.takeWhile (/= ';')) (drop 1 (T.splitOn "return " body))
      columnsOf value
        | value == ambiguous = 1
        | value == widened = 2
        | otherwise = max 0 value
  answers <- traverse (answer specials) returned
  unless (Set.fromList consulted == Map.keysSet declared) $
    Left ("widechar_wcwidth consults " <> T.intercalate ", " consulted <> ", where the tables are " <> T.intercalate ", " (Map.keys declared))
  case splitAt (length consulted) (map columnsOf answers) of
    (fromTables, [unlisted]) ->
      Right
        WidthTables
          { consultedTables = zip [IntMap.fromList (Map.findWithDefault [] name declared) | name <- consulted] fromTables,
            unlistedColumns = unlisted,
            unicodeVersion = version
          }
    _ -> Left "widechar_wcwidth does not answer once for each table it consults and once where none holds the character"
  where
    versionLead = "widechar_width.h for Unicode "
    declaration = "static const struct widechar_range widechar_"
    opening = "_table[] = {"
    between start end = fst (T.breakOn end (T.drop (T.length start) (snd (T.breakOn start header))))
    enumerator = T.dropWhileEnd (== ',') . T.strip . fst . T.breakOn "//"
    special text = case T.splitOn " = " text of
      [name, value] | Right (number, "") <- TR.signed TR.decimal value -> Right (name, number)
      _ -> Left ("a special width does not read: " <> text)
    specialValue specials name = maybe (Left ("no special width is named " <> name)) Right (Map.lookup name specials)
    answer specials text = case TR.decimal text of
      Right (number, "") -> Right number
      _ -> maybe (Left ("widechar_wcwidth answers what is no width: " <> text)) Right (Map.lookup text specials)
    table text = do
      let (name, afterName) = T.breakOn opening text
          body = T.takeWhile (/= ';') (T.drop (T.length opening) afterName)
      ranges <- traverse (range name) (drop 1 (T.splitOn "{0x" body))
      unless (and (zipWith (\(_, upper) (lower, _) -> upper < lower) ranges (drop 1 ranges))) $
        Left ("the ranges of table " <> name <> " are not in ascending order")
      pure (name, ranges)
    range name text = case TR.hexadecimal text of
      Right (lower, afterLower)
        | Just upperText <- T.stripPrefix ", 0x" afterLower,
          Right (upper, afterUpper) <- TR.hexadecimal upperText,
          "}" `T.isPrefixOf` afterUpper -> do
            when (lower > upper || upper > lastCodePoint) $
              Left ("table " <> name <> " has a range that is no range of code points: {0x" <> T.take 24 text)
            Right (lower, upper)
      _ -> Left ("table " <> name <> " has a range that does not read: {0x" <> T.take 24 text)

-- | The last code point there is.
lastCodePoint :: Int
lastCodePoint = 0x10FFFF

-- | The runs of code points that take the same columns by the header,
-- each by its first and last code point and its columns, in ascending
-- order.  Between two edges of the header's ranges every code point takes
-- the same columns, so each stretch between edges is asked once and
-- joined to the stretch before it where the two take the same.
columnRuns :: WidthTables -> [(Int, Int, Int)]
columnRuns tables = joined [(lower, next - 1, headerColumns tables lower) | (lower, next) <- zip edges (drop 1 edges)]
  where
    edges = Set.toAscList (Set.fromList (0 : (lastCodePoint + 1) : concat [[lower, upper + 1] | (ranges, _) <- consultedTables tables, (lower, upper) <- IntMap.toList ranges]))
    joined ((lower, _, columns) : (_, upper, following) : rest)
      | columns == following = joined ((lower, upper, columns) : rest)
    joined (run : rest) = run : joined rest
    joined [] = []

-- | The text of "Nix.Logger.CharacterWidth" a header generates.
characterWidthModule :: WidthTables -> Text
characterWidthModule tables =
  T.unlines $
    [ "-- | How many columns of a terminal a character takes, as upstream's",
      "-- terminal filter counts them.",
      "--",
      "-- This module is generated, and is not edited by hand: its ranges are",
      "-- those of test\\/data\\/widecharwidth\\/widechar_width.h, the header of",
      "-- widecharwidth for Unicode " <> unicodeVersion tables <> " that Nix " <> headerTag <> " keeps under",
      "-- src\\/libutil\\/widecharwidth, and it is written, from the repository",
      "-- root, by",
      "--",
      "-- > " <> regenerateCommand,
      "--",
      "-- The test suite fails where the module is not what that writes.",
      "--",
      "-- Upstream asks the header's tables (@widechar_wcwidth@) and reads the",
      "-- answer as @charWidthUTF8Helper@ in terminal.cc does: a character",
      "-- those tables call wide, or widened in Unicode 9, takes two columns;",
      "-- one they call non-printing, combining, private use, unassigned or a",
      "-- noncharacter takes none; and any other takes one, a character of",
      "-- ambiguous East Asian width among them.  The ranges here are those",
      "-- tables, consulted in the order @widechar_wcwidth@ consults them and",
      "-- joined by the columns the answer comes to.",
      "module Nix.Logger.CharacterWidth",
      "  ( codePointColumns,",
      "  )",
      "where",
      "",
      "import Data.IntMap.Strict (IntMap)",
      "import qualified Data.IntMap.Strict as IntMap",
      "",
      "-- | The columns a code point takes: none for a control character, a",
      "-- combining mark, a code point in private use, an unassigned one or a",
      "-- noncharacter, two for a wide character, and one for any other.",
      "codePointColumns :: Int -> Int",
      "codePointColumns codePoint = case IntMap.lookupLE codePoint columnRanges of",
      "  Just (_, (lastCodePoint, columns)) | codePoint <= lastCodePoint -> columns",
      "  _ -> 1",
      "",
      "-- | Each range of code points that take other than one column, under its",
      "-- first code point: its last, and the columns each of its code points",
      "-- takes.",
      "columnRanges :: IntMap (Int, Int)",
      "columnRanges = IntMap.fromList (ranged 0 zeroColumnRanges <> ranged 2 twoColumnRanges)",
      "  where",
      "    ranged columns ranges = [(firstCodePoint, (lastCodePoint, columns)) | (firstCodePoint, lastCodePoint) <- ranges]",
      "",
      "-- | The ranges of code points that take no column, each by its first and",
      "-- last, in ascending order."
    ]
      <> rangeList "zeroColumnRanges" 0
      <> [ "",
           "-- | The ranges of code points that take two columns, each by its first",
           "-- and last, in ascending order."
         ]
      <> rangeList "twoColumnRanges" 2
  where
    rangeList name columns =
      [name <> " :: [(Int, Int)]", name <> " ="]
        <> zipWith (<>) ("  [ " : repeat "    ") (T.lines (T.intercalate ",\n" ranges))
        <> ["  ]"]
      where
        ranges = [pair lower upper | (lower, upper, taken) <- columnRuns tables, taken == columns]
    pair lower upper = "(" <> hex lower <> ", " <> hex upper <> ")"
    hex codePoint = "0x" <> T.justifyRight 4 '0' (T.pack (map toUpper (showHex codePoint "")))

-- | Write the module the header generates to 'modulePath', or fail with
-- why the header does not read.
writeCharacterWidths :: IO ()
writeCharacterWidths =
  readWidthTables >>= either (die . T.unpack) (BS.writeFile modulePath . TE.encodeUtf8 . characterWidthModule)

-- | The committed module against the header: its text is what the header
-- generates, and every code point takes the columns the header gives it.
testCharacterWidths :: IO [Bool]
testCharacterWidths = do
  putStrLn "logger/character-widths"
  tables <- readWidthTables
  committed <- try (BS.readFile modulePath)
  sequence
    [ runTest "the module of character widths is the one widecharwidth's header generates" $ case (tables, committed) of
        (Left unread, _) -> Fail unread
        (_, Left (err :: IOException)) -> Fail (T.pack (modulePath <> ": " <> displayException err <> "; ") <> regenerate)
        (Right read_, Right bytes)
          | bytes == TE.encodeUtf8 (characterWidthModule read_) -> Pass
          | otherwise -> Fail (T.pack (modulePath <> " differs from what " <> headerPath <> " generates; ") <> regenerate),
      runTest "every code point takes the columns widecharwidth's header gives it" $ case tables of
        Left unread -> Fail unread
        Right read_ -> case [codePoint | codePoint <- [0 .. lastCodePoint], codePointColumns codePoint /= headerColumns read_ codePoint] of
          [] -> Pass
          differing -> Fail (T.pack ("code points whose columns differ: " <> show (length differing) <> ", the first of them " <> show (take 8 differing)))
    ]
  where
    regenerate = "from the repository root, regenerate it with: " <> regenerateCommand
