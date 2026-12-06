{-# LANGUAGE LambdaCase #-}

-- | String coercion and the joining of a string's evaluated parts.
--
-- Provides 'coerceToString' (string interpolation and @builtins.toString@),
-- 'concatChunks' (a double-quoted string's parts joined) and
-- 'stripIndentedChunks' (an indented string's parts joined, their common
-- indentation stripped, for the bytecode evaluator).  Force/apply are
-- passed in as parameters to break the import cycle with @Nix.Eval@.
module Nix.Eval.StringInterp
  ( StringChunk (..),
    concatChunks,
    stripIndentedChunks,
    CoercePath,
    coerceToString,
    joinCoercedList,
    formatNixFloat,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Eval.CList (clistLen, clistThunks)
import Nix.Eval.Print (PrintOptions (..), printValue)
import Nix.Eval.Types (MonadEval (..), NixValue (..), StringContext, Thunk (..), attrSetLookup, emptyContext, typeName)
import Nix.Expr.IndentedString (Piece (..), stripIndentation)
import Numeric (showFFloat)

-- | Force a thunk to a value.
type Force m = Thunk -> m NixValue

-- | Apply a function value to an argument value.
type Apply m = NixValue -> NixValue -> m NixValue

-- | What the caller does with a coerced path: the verbatim text for
-- non-copying coercions (@builtins.toString@), the source store path
-- with context for copy-to-store coercions (interpolation, derivation
-- fields, @builtins.toJSON@).  A parameter for the same reason
-- 'Force' and 'Apply' are: the store copy lives above this module,
-- and the attrset case's recursion must carry the caller's choice -
-- an @outPath@ reached through an attrset coerces exactly as the same
-- path written directly would.
type CoercePath m = Text -> m (ByteString, StringContext)

-- | One evaluated part of a string, with the three-way distinction
-- upstream's @stripIndentation@ sees: a literal is measured by the
-- indentation scan and stripped; an escape (@'''@, @''\n@, ...) is
-- stripped but never measured, since upstream's lexer emits it without
-- the hasIndentation mark; an interpolated value is opaque to both and
-- carries the context it was coerced with.
data StringChunk
  = ChunkLit !ByteString
  | ChunkEsc !ByteString
  | ChunkInterp !ByteString !StringContext
  deriving (Eq, Show)

-- | The bytes a chunk contributes, whatever its kind.
chunkBytes :: StringChunk -> ByteString
chunkBytes (ChunkLit t) = t
chunkBytes (ChunkEsc t) = t
chunkBytes (ChunkInterp t _) = t

-- | The combined context of the interpolated chunks.
chunksContext :: [StringChunk] -> StringContext
chunksContext chunks = mconcat [c | ChunkInterp _ c <- chunks]

-- | Join evaluated chunks as a double-quoted string does: bytes in order,
-- nothing stripped.
concatChunks :: [StringChunk] -> (ByteString, StringContext)
concatChunks chunks = (BS.concat (map chunkBytes chunks), chunksContext chunks)

-- | Strip the common indentation from the evaluated parts of an indented
-- string, as upstream's parser strips it from the string as written
-- ('stripIndentation'): a literal is a piece its lexer marks as indented,
-- an escape one it does not, and an interpolated value is opaque.
stripIndentedChunks :: [StringChunk] -> (ByteString, StringContext)
stripIndentedChunks chunks =
  (BS.concat (map pieceBytes (stripIndentation (map piece chunks))), chunksContext chunks)
  where
    piece (ChunkLit t) = Indented t
    piece (ChunkEsc t) = Unindented t
    piece (ChunkInterp t _) = Spliced t
    pieceBytes (Indented t) = t
    pieceBytes (Unindented t) = t
    pieceBytes (Spliced t) = t

-- | Coerce a Nix value to a (byte) string.
--
-- The @coerceMore@ flag mirrors C++ Nix's @coerceToString@ argument: when
-- 'True' (e.g. @builtins.toString@, derivation-env values) ints, floats, bools
-- and null coerce permissively; when 'False' (string interpolation,
-- @builtins.concatStringsSep@) those are type errors, matching C++ Nix.
-- Strings, paths, and attribute sets with @__toString@/@outPath@ coerce in
-- both modes, a list in the permissive one ('joinCoercedList'), and a
-- function never.
coerceToString :: (MonadEval m) => Bool -> Force m -> Apply m -> CoercePath m -> NixValue -> m (ByteString, StringContext)
coerceToString _ _ _ _ (VStr s ctx) = pure (s, ctx)
coerceToString _ _ _ coercePathFn (VPath p) = coercePathFn p
coerceToString True _ _ _ (VInt n) = pure (BC.pack (show n), emptyContext)
coerceToString True _ _ _ (VFloat n) = pure (TE.encodeUtf8 (formatNixFloatFixed n), emptyContext)
coerceToString True _ _ _ VNull = pure ("", emptyContext)
coerceToString True _ _ _ (VBool True) = pure ("1", emptyContext)
coerceToString True _ _ _ (VBool False) = pure ("", emptyContext)
coerceToString True forceFn applyFn coercePathFn (VList cl) = do
  parts <- clistThunks cl >>= mapM element
  pure (joinCoercedList [(bytes, isEmptyList) | (bytes, _, isEmptyList) <- parts], mconcat [ctx | (_, ctx, _) <- parts])
  where
    element thunk = do
      val <- forceFn (Thunk thunk)
      (bytes, ctx) <- coerceToString True forceFn applyFn coercePathFn val
      isEmptyList <- emptyList val
      pure (bytes, ctx, isEmptyList)
    emptyList (VList inner) = (== 0) <$> clistLen inner
    emptyList _ = pure False
-- Attribute sets: try __toString first, then outPath (both modes).
-- The recursion carries the caller's path coercion, so a path-valued
-- @outPath@ lands on the caller's path case, not a fixed one.
coerceToString coerceMore forceFn applyFn coercePathFn (VAttrs attrs) =
  attrSetLookup "__toString" attrs >>= \case
    Just toStrThunk -> do
      toStrFn <- forceFn toStrThunk
      result <- applyFn toStrFn (VAttrs attrs)
      coerceToString coerceMore forceFn applyFn coercePathFn result
    Nothing ->
      attrSetLookup "outPath" attrs >>= \case
        Just outPathThunk -> do
          outPathVal <- forceFn outPathThunk
          coerceToString coerceMore forceFn applyFn coercePathFn outPathVal
        Nothing -> uncoercible (VAttrs attrs)
coerceToString _ _ _ _ other = uncoercible other

-- | The coerced elements of a list joined as upstream's @coerceToString@
-- joins them (eval.cc at 2.24.9): a space after each but the last, except
-- after one that is itself an empty list, which upstream's own comment
-- calls "not quite correct".  Each element comes with whether it was one.
joinCoercedList :: [(ByteString, Bool)] -> ByteString
joinCoercedList = BS.concat . pieces
  where
    pieces ((bytes, isEmptyList) : rest@(_ : _))
      | isEmptyList = bytes : pieces rest
      | otherwise = bytes : " " : pieces rest
    pieces [(bytes, _)] = [bytes]
    pieces [] = []

-- | Upstream's refusal of a value no coercion takes (@coerceToString@,
-- eval.cc at 2.24.9): its type, then the value as an error prints it.
-- The value is printed before the error is thrown, so a thunk it shows
-- reads as it is at the failure, not as it is once the force around the
-- failure has been unwound.
uncoercible :: (MonadEval m) => NixValue -> m a
uncoercible val = do
  shown <- printValue PrintForError val
  throwEvalError ("cannot coerce " <> typeName val <> " to a string: " <> shown)

-- | Format a float the way C++ Nix's coerceToString does -
-- @std::to_string@, i.e. FIXED 6 decimal places with no trimming:
-- @toString 1.5@ is @"1.500000"@.  Derivation env values and
-- @builtins.toString@ both see this form, so it is hash-relevant.
formatNixFloatFixed :: Double -> Text
formatNixFloatFixed n
  | isNaN n = "nan"
  | isInfinite n = if n > 0 then "inf" else "-inf"
  | otherwise = T.pack (showFFloat (Just 6) n "")

-- | Format a float for a message, as @builtins.ceil@ and @builtins.floor@
-- report one out of integer range: 6 fixed decimal places, then strip
-- trailing zeros and an unnecessary decimal point.  E.g. @1.0@ becomes
-- @"1"@, @3.14@ becomes @"3.14"@.
formatNixFloat :: Double -> Text
formatNixFloat n
  | isNaN n = "nan"
  | isInfinite n = if n > 0 then "inf" else "-inf"
  | otherwise =
      let fixed = showFFloat (Just 6) n ""
       in T.pack (stripZeros fixed)
  where
    stripZeros s
      | '.' `elem` s = reverse (dropDot (dropWhile (== '0') (reverse s)))
      | otherwise = s
    dropDot ('.' : rest) = rest
    dropDot xs = xs
