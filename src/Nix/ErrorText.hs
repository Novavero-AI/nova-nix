-- | Pieces of the text upstream prints around an error's message.
--
-- An error prints after an @error: @ prefix.  A failure that carries lines
-- of context prints each of them after an ellipsis and a space, above its
-- message.  A position prints under the message it is the position of,
-- with the lines of source around it, and a message that quotes an
-- expression quotes the source between two positions.
module Nix.ErrorText
  ( -- * The error line
    errorPrefix,

    -- * Lines of context
    traceMarker,

    -- * Positions
    codeLines,
    lineNumberWidth,
    sourceBetweenPositions,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Expr.Types (SrcPos (..))

-- | What upstream prints before an error's message.
errorPrefix :: Text
errorPrefix = "error: "

-- | What starts a line of an error's context: the horizontal ellipsis and
-- the space upstream follows it with.
traceMarker :: Text
traceMarker = "\x2026 "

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
