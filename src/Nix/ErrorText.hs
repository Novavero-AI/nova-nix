-- | Pieces of the text upstream prints around an error's message.
--
-- An error prints after an @error: @ prefix.  A failure that carries lines
-- of context prints each of them after an ellipsis and a space, above its
-- message ('errorReport').  A position prints under the message it is the
-- position of, with the lines of source around it, and a message that
-- quotes an expression quotes the source between two positions.
--
-- A failure that Haskell raises has a message too: 'exceptionMessage' and
-- 'ioFailureMessage' give it as an error prints it.
module Nix.ErrorText
  ( -- * The error line
    errorPrefix,

    -- * Lines of context
    traceMarker,
    errorReport,
    reportUnder,

    -- * Positions
    codeLines,
    lineNumberWidth,
    sourceBetweenPositions,

    -- * Exceptions
    exceptionMessage,
    ioFailureMessage,
    ownWords,

    -- * Text of someone else's
    escapedControls,
  )
where

import Control.Exception (IOException, SomeException, displayException, fromException)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (isControl, ord)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Expr.Types (SrcPos (..))
import Numeric (showHex)
import System.IO.Error (ioeGetErrorString, isUserError)

-- | What upstream prints before an error's message.
errorPrefix :: Text
errorPrefix = "error: "

-- | What starts a line of an error's context: the horizontal ellipsis and
-- the space upstream follows it with.
traceMarker :: Text
traceMarker = "\x2026 "

-- | A failure as upstream's @showErrorInfo@ prints it (error.cc at
-- 2.24.9) when no line has a position, given its lines of context,
-- outermost first, and its message: each line of context after an
-- ellipsis and a blank line, then the message after an @error:@ of its
-- own.  An empty line of context prints nothing, as upstream passes over a
-- trace whose text is empty, and the message still follows an @error:@ of
-- its own, as upstream's follows one whenever the failure has a trace.  The
-- report is upstream's @indent@: the first line follows @error: @, every
-- later line is indented to align with it, and each line loses its trailing
-- whitespace.
errorReport :: [Text] -> Text -> Text
errorReport trace msg = TE.decodeUtf8Lenient (reportUnder (TE.encodeUtf8 errorPrefix) (map TE.encodeUtf8 trace) (TE.encodeUtf8 msg))

-- | 'errorReport' under a prefix given, in bytes, as upstream lays out an
-- error under the prefix of its level (@showErrorInfo@), which starts the
-- report and the message after its lines of context alike.  A report of a
-- build is bytes, as it may hold lines a builder wrote.
reportUnder :: ByteString -> [ByteString] -> ByteString -> ByteString
reportUnder prefix trace msg =
  BS.intercalate "\n" (zipWith indentLine (prefix : repeat continuation) (linesOf (chomp report)))
  where
    shown = filter (not . BS.null) trace
    report = foldMap traceLine shown <> (if null trace then "" else "\n" <> prefix) <> msg
    traceLine line = "\n" <> TE.encodeUtf8 traceMarker <> line <> "\n"
    indentLine start line = chomp (start <> line)
    continuation = BS.replicate (BS.length prefix) space
    chomp = BS.dropWhileEnd (`elem` [space, 0x0A, 0x0D, 0x09])
    -- A report of no byte is one empty line, which the prefix starts.
    linesOf bytes = if BS.null bytes then [bytes] else BS.split 0x0A bytes
    space = 0x20

-- | The lines of source upstream prints under a position in the source
-- given (@printCodeLines@ in error.cc at 2.36.0): the line before the
-- position's, the position's own with a caret under its column, and the
-- line after, of those the source has, each after its number
-- right-aligned in 'lineNumberWidth' columns.  A line ends at a line
-- feed, a carriage return and line feed, or a carriage return alone, as
-- the lexer counts lines (@Pos::LinesIterator@ in position.cc), so a
-- source ending in one has an empty line after it, and an empty source
-- has no line.  A byte with no UTF-8 reading prints as U+FFFD, where
-- upstream writes the byte.
codeLines :: SrcPos -> ByteString -> [Text]
codeLines (SrcPos _ line column) source =
  concat
    [ [numbered (line - 1) code | Just code <- [lineAt (line - 1)]],
      concat [[numbered line code, caret] | Just code <- [lineAt line]],
      [numbered (line + 1) code | Just code <- [lineAt (line + 1)]]
    ]
  where
    lines_ = sourceLines source
    lineAt n
      | n >= 1, code : _ <- drop (n - 1) lines_ = Just code
      | otherwise = Nothing
    numbered n code = " " <> T.justifyRight lineNumberWidth ' ' (T.pack (show n)) <> "| " <> TE.decodeUtf8Lenient code
    -- A space and 'lineNumberWidth' columns, as upstream's gutter is,
    -- however wide the number.
    caret = " " <> T.replicate lineNumberWidth " " <> "|" <> T.replicate column " " <> "^"

-- | How many columns a line's number is right-aligned in, under a
-- position ('codeLines'): upstream's @%5d@ (@printCodeLines@).
lineNumberWidth :: Int
lineNumberWidth = 5

-- | The source from one position up to another, as upstream quotes an
-- expression in a message (@Pos::getSnippetUpTo@ in position.cc at
-- 2.36.0): the first position's line from its column on, each line
-- between them whole, and the last position's line before its column,
-- with a line feed between two lines, whichever line break the source
-- has there ('codeLines').
sourceBetweenPositions :: SrcPos -> SrcPos -> ByteString -> ByteString
sourceBetweenPositions (SrcPos _ line column) (SrcPos _ lastLine lastColumn) source =
  BS.intercalate "\n" (zipWith part [line .. lastLine] (drop (line - 1) (sourceLines source)))
  where
    part n = fromColumn n . beforeLastColumn n
    fromColumn n
      | n == line = BS.drop (column - 1)
      | otherwise = id
    beforeLastColumn n
      | n == lastLine = BS.take (lastColumn - 1)
      | otherwise = id

-- | The lines of a source, each without the line break that ends it
-- ('codeLines').
sourceLines :: ByteString -> [ByteString]
sourceLines source
  | BS.null source = []
  | otherwise = go source
  where
    go rest = case BS.break isBreak rest of
      (code, after)
        | BS.null after -> [code]
        | otherwise -> code : go (dropBreak after)
    isBreak byte = byte == 0x0A || byte == 0x0D
    dropBreak after = case BS.uncons after of
      Just (0x0D, next) | Just (0x0A, afterFeed) <- BS.uncons next -> afterFeed
      Just (_, next) -> next
      Nothing -> after

-- | What a catch-all reports of the exception it caught: an 'IOException' as
-- 'ioFailureMessage' words it, and any other as its 'displayException', which
-- an exception with a message of its own gives in place of the record 'show'
-- prints.  nova-cache's walk error is one, naming the file and the access
-- that failed.
exceptionMessage :: SomeException -> Text
exceptionMessage err = maybe (T.pack (displayException err)) ioFailureMessage (fromException err)

-- | The message of an 'IOException': its own words where it has them
-- ('ownWords'), and otherwise its 'displayException', which names the call
-- and the file that failed.
ioFailureMessage :: IOException -> Text
ioFailureMessage failure = fromMaybe (T.pack (displayException failure)) (ownWords failure)

-- | The words a refusal was raised in with 'userError' (a row of the store's
-- database that does not read back, a path the store refuses to register, an
-- entry of a type a NAR cannot hold), which 'displayException' would wrap in
-- @user error (...)@, or nothing of a call that failed.
ownWords :: IOException -> Maybe Text
ownWords failure
  | isUserError failure = Just (T.pack (ioeGetErrorString failure))
  | otherwise = Nothing

-- | Text as a message shows it, each control character as JSON escapes one,
-- for a name that comes from a file of someone else's: one that moves the
-- cursor or ends a line could pass for a message of its own.  So are the
-- characters that end a line without being control characters, and those that
-- set the direction text is shown in, which can show a name in another order
-- than it has.
escapedControls :: Text -> Text
escapedControls = T.concatMap $ \c ->
  if isControl c || c `elem` lineEnds || isDirection c then "\\u" <> T.justifyRight 4 '0' (T.pack (showHex (ord c) "")) else T.singleton c
  where
    lineEnds = "\x2028\x2029" :: String
    -- Unicode's Bidi_Control characters.
    isDirection c = c `elem` ("\x061C\x200E\x200F" :: String) || c >= '\x202A' && c <= '\x202E' || c >= '\x2066' && c <= '\x2069'
