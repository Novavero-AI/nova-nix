-- | The indentation an indented string loses, as upstream's
-- @ParserState::stripIndentation@ (parser-state.hh, the same from 2.24.9
-- to 2.36.0) takes it from the pieces its lexer makes of the string.
--
-- Upstream strips a string once, as it parses it.  Here the pieces are
-- stripped where what is left of them is asked for
-- ("Nix.Expr.ParsedString"): as the compiler compiles the string, and as
-- the parser reads one written as an attribute name, to see whether it
-- names a static attribute.
module Nix.Expr.IndentedString
  ( Piece (..),
    stripIndentation,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

-- | A piece of an indented string, as upstream's lexer hands its parser
-- one (the @IND_STRING@ rules of lexer.l), with the three-way distinction
-- @stripIndentation@ sees.
data Piece splice
  = -- | Text the lexer marks as having indentation: a run of the string
    -- as written.  The indentation scan measures it, and the strip runs
    -- over it.
    Indented !ByteString
  | -- | Text without the mark: an escape (@'''@, @''$@, @''\\n@), or a
    -- @$@ or @'@ the lexer reads as a token of its own.  The scan skips
    -- it, so it only ends a line's leading whitespace, while the strip
    -- runs over it as over any text.
    Unindented !ByteString
  | -- | An interpolation, opaque to both passes.
    Spliced splice
  deriving (Eq, Show)

-- | The pieces with their common indentation stripped, each in its place.
-- Three of upstream's rules are not the obvious ones:
--
-- * The minimum indent starts at 'indentSentinel', and only a character
--   that is neither a space nor a newline lowers it, an unindented piece
--   or an interpolation at line start counting as one.  A string with no
--   such line loses every leading space on every line.
--
-- * Only a space is indentation.  A tab fixes the minimum at its column
--   and stays in the output.
--
-- * Once the last piece is stripped, a final line holding only spaces is
--   removed from it, so the closing @''@'s own indentation never reaches
--   the value.  The rule runs on that piece's text alone: a string ending
--   in an interpolation keeps whatever follows it.
--
-- Unindented pieces are stripped like indented ones and skipped by the
-- scan, so an escaped newline starts a line whose spaces are stripped but
-- were never measured; interpolations are opaque to both passes and leave
-- the line mid-way.  The scan is byte-level via the Char8 view: it only
-- ever compares against space and newline, single bytes in UTF-8 that
-- never occur inside a multi-byte sequence, so multi-byte content passes
-- through untouched.
stripIndentation :: [Piece splice] -> [Piece splice]
stripIndentation pieces = stripPieces (minIndentation pieces) pieces

-- | Upstream's starting minimum (@size_t minIndent = 1000000@): until a
-- line is measured, every leading space is indentation.
indentSentinel :: Int
indentSentinel = 1000000

-- | Scan state: whether the current line has held only spaces so far,
-- how many, and the minimum measured.
data ScanState = ScanState !Bool !Int !Int

-- | The common indentation of the indented pieces.
minIndentation :: [Piece splice] -> Int
minIndentation pieces =
  let ScanState _ _ measured = foldl' scanPiece (ScanState True 0 indentSentinel) pieces
   in measured
  where
    scanPiece st (Indented t) = BC.foldl' scanChar st t
    scanPiece st _ = endLeadingSpace st
    scanChar (ScanState True cur minIndent) ' ' = ScanState True (cur + 1) minIndent
    scanChar (ScanState _ _ minIndent) '\n' = ScanState True 0 minIndent
    scanChar st@(ScanState True _ _) _ = endLeadingSpace st
    scanChar st _ = st
    endLeadingSpace (ScanState True cur minIndent) = ScanState False cur (min minIndent cur)
    endLeadingSpace st = st

-- | Strip state carried across pieces: whether the current line has held
-- only spaces so far, and how many of them have been seen.
data StripState = StripState !Bool !Int

-- | Strip @minIndent@ leading spaces from every line of the indented and
-- unindented pieces; an interpolation stays as it is.
stripPieces :: Int -> [Piece splice] -> [Piece splice]
stripPieces minIndent = go (StripState True 0)
  where
    go _ [] = []
    go _ (piece@(Spliced _) : rest) = piece : go (StripState False 0) rest
    go st (Indented t : rest) = stripText Indented st t rest
    go st (Unindented t : rest) = stripText Unindented st t rest
    stripText kind st t rest =
      let (stripped, next) = stripLines minIndent st t
       in kind (finishPiece rest stripped) : go next rest
    -- Upstream's @n == 1@: only the last piece sheds a final line of spaces.
    finishPiece [] = dropSpaceOnlyLastLine
    finishPiece _ = id

-- | Strip one piece line by line.  At line start a space is dropped while
-- fewer than @minIndent@ of the line's spaces have been seen (upstream's
-- @curDropped++ >= minIndent@ keeps the rest); a line that is still only
-- spaces at the end of the piece hands its count to the next piece.
stripLines :: Int -> StripState -> ByteString -> (ByteString, StripState)
stripLines minIndent = go []
  where
    go acc st t
      | BS.null t = (BS.concat (reverse acc), st)
      | otherwise =
          let (line, afterLine) = BC.break (== '\n') t
              (kept, lineEnd) = stripLine st line
           in case BC.uncons afterLine of
                Just (_, remaining) -> go ("\n" : kept : acc) (StripState True 0) remaining
                Nothing -> (BS.concat (reverse (kept : acc)), lineEnd)
    stripLine st@(StripState False _) line = (line, st)
    stripLine (StripState True seen) line
      | BS.null content = (BS.drop dropped spaces, StripState True (seen + spaceCount))
      | otherwise = (BS.drop dropped line, StripState False 0)
      where
        (spaces, content) = BC.span (== ' ') line
        spaceCount = BS.length spaces
        dropped = max 0 (min spaceCount (minIndent - seen))

-- | Remove a final line that holds only spaces, keeping the newline before
-- it (upstream: @find_last_of('\n')@, then nothing but spaces past it).
-- A piece with no newline is left alone.
dropSpaceOnlyLastLine :: ByteString -> ByteString
dropSpaceOnlyLastLine s = case BC.elemIndexEnd '\n' s of
  Just p | BC.all (== ' ') (BS.drop (p + 1) s) -> BS.take (p + 1) s
  _ -> s
