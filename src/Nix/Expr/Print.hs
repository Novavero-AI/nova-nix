-- | How upstream's messages write an attribute name, a string literal and
-- a source position, for the parser and the evaluator alike: neither needs
-- the other's types to name a thing as upstream names it.
module Nix.Expr.Print
  ( -- * Names and string literals
    printSymbol,
    printIdentifier,
    quotedBytes,
    builderText,

    -- * Positions
    printSrcPos,
    positionText,
    stringOrigin,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Nix.Expr.Types (SourceOrigin (..), SrcPos (..))

-- ---------------------------------------------------------------------------
-- Names and string literals
-- ---------------------------------------------------------------------------

-- | An attribute name as upstream writes a symbol in a message: a
-- @SymbolStr@ writes it through @printIdentifier@ (nixexpr.cc), so a name
-- that is not an identifier prints as a string literal.
printSymbol :: Text -> Text
printSymbol = builderText . printIdentifier . TE.encodeUtf8

-- | Upstream's @printIdentifier@ (print.cc), which @printAmbiguous@ writes
-- an attribute name through (nixexpr.cc's @operator<<@ on a symbol): a
-- name the lexer reads back as an identifier prints bare, and any other
-- prints as a string literal.  The test is on bytes, so a byte past ASCII
-- always quotes.
printIdentifier :: ByteString -> BB.Builder
printIdentifier name
  | isBareIdentifier name = BB.byteString name
  | otherwise = quotedBytes (BS.length name) name

isBareIdentifier :: ByteString -> Bool
isBareIdentifier name = case BC.uncons name of
  Just (first, rest) ->
    identifierStart first
      && BC.all identifierChar rest
      && name `notElem` reservedKeywords
  Nothing -> False
  where
    identifierStart c = isAsciiLower c || isAsciiUpper c || c == '_'
    identifierChar c = identifierStart c || isDigit c || c == '\'' || c == '-'

-- | Upstream's @isReservedKeyword@ set (print.cc).  @or@ is not in it: the
-- lexer accepts @or@ as an attribute name.
reservedKeywords :: [ByteString]
reservedKeywords = ["if", "then", "else", "assert", "with", "let", "in", "rec", "inherit"]

-- | The first @count@ bytes as a string literal.
quotedBytes :: Int -> ByteString -> BB.Builder
quotedBytes count bytes = "\"" <> escapeBytes count bytes <> "\""

-- | The first @count@ bytes, escaped.  The test for @${@ looks one byte
-- past the cut, as upstream's does, so a @$@ shown last is escaped when
-- the @{@ after it was cut.
escapeBytes :: Int -> ByteString -> BB.Builder
escapeBytes count bytes = case BC.uncons bytes of
  Just (c, rest) | count > 0 -> escapeChar c rest <> escapeBytes (count - 1) rest
  _ -> mempty

escapeChar :: Char -> ByteString -> BB.Builder
escapeChar c rest = case c of
  '"' -> "\\\""
  '\\' -> "\\\\"
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  '$' | "{" `BS.isPrefixOf` rest -> "\\$"
  _ -> BB.char8 c

-- | Rendered bytes as message text.
builderText :: BB.Builder -> Text
builderText = TE.decodeUtf8With lenientDecode . BL.toStrict . BB.toLazyByteString

-- ---------------------------------------------------------------------------
-- Positions
-- ---------------------------------------------------------------------------

-- | A parsed position as upstream's messages write one: a file by its
-- path, and text with no file behind it by 'stringOrigin'.
printSrcPos :: SrcPos -> Text
printSrcPos (SrcPos origin line column) = positionText (originText origin) line column
  where
    originText (SourceFile path) = path
    originText (SourceText _) = stringOrigin

-- | A position as upstream's messages write one, @Pos::print@ with its
-- origin (position.cc): its origin, then a colon and its line, then a
-- colon and its column unless that is 0.
positionText :: Text -> Int -> Int -> Text
positionText origin line column = origin <> ":" <> T.pack (show line) <> columnPart
  where
    columnPart
      | column == 0 = ""
      | otherwise = ":" <> T.pack (show column)

-- | The origin upstream writes for a position in text with no file behind
-- it, such as an @--expr@ string (@Pos::String@ in @Pos::print@,
-- position.cc), in guillemets (U+00AB, U+00BB) written as escapes to keep
-- the source ASCII.
stringOrigin :: Text
stringOrigin = "\x00ABstring\x00BB"
