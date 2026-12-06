{-# LANGUAGE LambdaCase #-}

-- | A string as upstream's parser builds it: the @string_parts@ rules of
-- parser.y and @ParserState::stripIndentation@ in parser-state.hh, at
-- 2.36.0.
--
-- Upstream's parser makes one of two things of a string.  An
-- @ExprString@ is one string, a value ready made: a double-quoted string
-- with no interpolation, and an indented one left with a single piece
-- once it is stripped, text or an interpolation of what is itself one
-- string.  Any other is an @ExprConcatStrings@, whose pieces are
-- evaluated and coerced one after another, pieces of text alone too.
-- Which of the two a string is shows in what it costs to evaluate, a
-- coercion taking a level of call depth, in whether a cell that holds it
-- is a value before it is forced, and in whether an attribute it names
-- is static.  'Expr' keeps a string's parts as the lexer read them, so
-- the two are told apart here.
module Nix.Expr.ParsedString
  ( ParsedString (..),
    quotedString,
    indentedString,
    textRuns,
    partPiece,
    plainStringBytes,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Nix.Expr.IndentedString (Piece (..), stripIndentation)
import Nix.Expr.Types

-- | What upstream's parser builds of a string.
data ParsedString
  = -- | One string, an @ExprString@.
    PlainString !ByteString
  | -- | A concatenation, an @ExprConcatStrings@: its pieces in order,
    -- each a string or an interpolated expression.
    ConcatenatedString ![Either ByteString Expr]

-- | What upstream's parser builds of a double-quoted string.  With no
-- interpolation it is one string, the empty one too.  With one, each run
-- of text between interpolations is a piece ('textRuns').
quotedString :: [StringPart] -> ParsedString
quotedString parts = case textRuns parts of
  [] -> PlainString BS.empty
  [Left bytes] -> PlainString bytes
  pieces -> ConcatenatedString pieces

-- | What upstream's parser builds of an indented string.  It is stripped
-- piece by piece as the lexer made them, and the pieces left empty are
-- dropped: none left is the empty string, and a single piece left is that
-- piece, one string when it is text, or when it is an interpolation of an
-- expression that is one string.  Any more are a concatenation, text
-- alone too: @\'\'a\'\'$b\'\'@ is three pieces.
indentedString :: [StringPart] -> ParsedString
indentedString parts = case filter (not . emptyText) (stripIndentation (map piece parts)) of
  [] -> PlainString BS.empty
  [Indented bytes] -> PlainString bytes
  [Unindented bytes] -> PlainString bytes
  [Spliced inner] | Just plain <- plainStringBytes inner -> PlainString plain
  pieces -> ConcatenatedString (map concatenated pieces)
  where
    piece (StrLit bytes) = Indented bytes
    piece (StrEsc bytes) = Unindented bytes
    piece (StrInterp inner) = Spliced inner
    emptyText (Indented bytes) = BS.null bytes
    emptyText (Unindented bytes) = BS.null bytes
    emptyText (Spliced _) = False
    concatenated (Indented bytes) = Left bytes
    concatenated (Unindented bytes) = Left bytes
    concatenated (Spliced inner) = Right inner

-- | The parts of a double-quoted string or of a path as the pieces of a
-- concatenation: each run of literal parts one piece, and a run that is
-- empty none.  A run in a double-quoted string the parser gives as one
-- part that is not empty, as upstream's lexer reads it as one token.  A
-- run in a path it gives as the tokens upstream's lexer reads of it, a
-- part each (@\/\/c@ is two), which upstream coerces one after another
-- with nothing evaluated between them, so joined into one piece they
-- evaluate as the tokens do.  A tree built by hand may hold any run in
-- several parts, or an empty one, and means the string the parser would
-- have read.
textRuns :: [StringPart] -> [Either ByteString Expr]
textRuns = filter (not . emptyText) . foldr joined []
  where
    joined part rest = case (partPiece part, rest) of
      (Left bytes, Left more : others) -> Left (bytes <> more) : others
      (piece, _) -> piece : rest
    emptyText = either BS.null (const False)

-- | A part of a double-quoted string or of a path as a piece of a
-- concatenation: its text, an escape's text as any other, or the
-- expression it interpolates.
partPiece :: StringPart -> Either ByteString Expr
partPiece = \case
  StrLit bytes -> Left bytes
  StrEsc bytes -> Left bytes
  StrInterp inner -> Right inner

-- | The bytes of an expression upstream's parser builds as one string
-- (an @ExprString@): a double-quoted or an indented string that comes to
-- one ('quotedString', 'indentedString'), or a URI (@expr_simple@ in
-- parser.y).
plainStringBytes :: Expr -> Maybe ByteString
plainStringBytes = \case
  EStr parts -> plain (quotedString parts)
  EIndStr parts -> plain (indentedString parts)
  ELit (NixUri uri) -> Just (TE.encodeUtf8 uri)
  _ -> Nothing
  where
    plain (PlainString bytes) = Just bytes
    plain (ConcatenatedString _) = Nothing
