{-# LANGUAGE LambdaCase #-}

-- | String coercion.
--
-- Provides 'coerceToString' (string interpolation and @builtins.toString@)
-- and 'peelToStringOutPath', which it shares with the coercion to a path
-- and the JSON writer.  Force/apply are passed in as parameters to break
-- the import cycle with @Nix.Eval@.
module Nix.Eval.StringInterp
  ( CoercePath,
    coerceToString,
    ToStringResult (..),
    PeelRoute (..),
    peelToStringOutPath,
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
import Numeric (showFFloat)

-- | Force a thunk to a value.
type Force m = Thunk -> m NixValue

-- | Apply the function a cell holds to an argument value, in a call
-- frame that opens before the function is forced, as upstream's
-- @callFunction@ forces the function it is given.
type Apply m = Thunk -> NixValue -> m NixValue

-- | What the caller does with a coerced path: the verbatim text for
-- non-copying coercions (@builtins.toString@), the source store path
-- with context for copy-to-store coercions (interpolation, derivation
-- fields, @builtins.toJSON@).  A parameter for the same reason
-- 'Force' and 'Apply' are: the store copy lives above this module,
-- and the attrset case's recursion must carry the caller's choice -
-- an @outPath@ reached through an attrset coerces exactly as the same
-- path written directly would.
type CoercePath m = Text -> m (ByteString, StringContext)

-- | Coerce a Nix value to a (byte) string.
--
-- The @coerceMore@ flag mirrors C++ Nix's @coerceToString@ argument: when
-- 'True' (e.g. @builtins.toString@, derivation-env values) ints, floats, bools
-- and null coerce permissively; when 'False' (string interpolation,
-- @builtins.concatStringsSep@) those are type errors, matching C++ Nix.
-- Strings, paths, and attribute sets with @__toString@/@outPath@ coerce in
-- both modes, a list in the permissive one ('joinCoercedList'), and a
-- function never.
--
-- The value comes as the action that gives it forced, which runs inside
-- the call frame the coercion takes: upstream's @coerceToString@ adds a
-- level of call depth and then forces its @Value@ (eval.cc at 2.36.0).
-- So a value the coercion is the first to force is evaluated a frame
-- below the caller, each element of a list a frame below the list, and a
-- value that holds itself runs out of frames.  A caller that has the
-- value already, as an interpolation has evaluated its part, gives it
-- with 'pure'.
coerceToString :: (MonadEval m) => Bool -> Force m -> Apply m -> CoercePath m -> m NixValue -> m (ByteString, StringContext)
coerceToString coerceMore forceFn applyFn coercePathFn forced =
  withCallFrame (forced >>= coerceForced coerceMore forceFn applyFn coercePathFn)

-- | 'coerceToString' inside the frame it has taken, of the value it has
-- forced.
coerceForced :: (MonadEval m) => Bool -> Force m -> Apply m -> CoercePath m -> NixValue -> m (ByteString, StringContext)
coerceForced _ _ _ _ (VStr s ctx) = pure (s, ctx)
coerceForced _ _ _ coercePathFn (VPath p) = coercePathFn p
coerceForced True _ _ _ (VInt n) = pure (BC.pack (show n), emptyContext)
coerceForced True _ _ _ (VFloat n) = pure (TE.encodeUtf8 (formatNixFloatFixed n), emptyContext)
coerceForced True _ _ _ VNull = pure ("", emptyContext)
coerceForced True _ _ _ (VBool True) = pure ("1", emptyContext)
coerceForced True _ _ _ (VBool False) = pure ("", emptyContext)
coerceForced True forceFn applyFn coercePathFn (VList cl) = do
  parts <- clistThunks cl >>= mapM element
  pure (joinCoercedList [(bytes, isEmptyList) | (bytes, _, isEmptyList) <- parts], mconcat [ctx | (_, ctx, _) <- parts])
  where
    element thunk = withCallFrame $ do
      val <- forceFn (Thunk thunk)
      (bytes, ctx) <- coerceForced True forceFn applyFn coercePathFn val
      isEmptyList <- emptyList val
      pure (bytes, ctx, isEmptyList)
    emptyList (VList inner) = (== 0) <$> clistLen inner
    emptyList _ = pure False
-- A set is peeled ('peelToStringOutPath'), and what is left is coerced as
-- a value of its own, a frame below the last one peeled.  The coercion
-- carries the caller's path case, so a path-valued @outPath@ lands on
-- it, not on a fixed one.  A set left over has neither attribute.
coerceForced coerceMore forceFn applyFn coercePathFn value@(VAttrs _) =
  peelToStringOutPath AnyResult forceFn applyFn value $ \_ -> \case
    peeled@(VAttrs _) -> uncoercible peeled
    peeled -> coerceToString coerceMore forceFn applyFn coercePathFn (pure peeled)
coerceForced _ _ _ _ other = uncoercible other

-- | What the @__toString@ of a set being peeled may give
-- ('peelToStringOutPath'): upstream's @checkToStringReturn@.
data ToStringResult
  = -- | Whatever it gives is handed on, as the coercions to a string and
    -- to a path take it.
    AnyResult
  | -- | What it gives must peel down to a string or a path, as the JSON
    -- writer requires.
    StringResult
  deriving (Eq, Show)

-- | Whether peeling a value called a @__toString@ at any level
-- ('peelToStringOutPath'): upstream's @cameThroughToString@.
data PeelRoute
  = WithoutToString
  | ThroughToString
  deriving (Eq, Show)

-- | Upstream's @peelToStringOutPath@ (eval-inline.hh at 2.36.0), which its
-- coercions to a string and to a path and its JSON writer share: a set
-- with @__toString@ is replaced by what that function gives of it, one
-- with @outPath@ by that attribute, forced, and so on until neither is
-- there, and the continuation takes what is left with the route to it.
-- Each replacement is looked at a level of call depth below the one
-- before, and the continuation runs below the last, so a set that is its
-- own @outPath@, or whose @__toString@ gives it back, runs out of frames.
-- The @__toString@ call is a call like any other, its frame ended before
-- the result is looked at.  Under 'StringResult' a route through
-- @__toString@ must end in a string or a path.
peelToStringOutPath :: (MonadEval m) => ToStringResult -> Force m -> Apply m -> NixValue -> (PeelRoute -> NixValue -> m a) -> m a
peelToStringOutPath result forceFn applyFn start done = peel WithoutToString start
  where
    peel route value = case value of
      VAttrs attrs ->
        attrSetLookup "__toString" attrs >>= \case
          Just toStringThunk -> do
            given <- applyFn toStringThunk value
            withCallFrame (peel ThroughToString given)
          Nothing ->
            attrSetLookup "outPath" attrs >>= \case
              Just outPathThunk -> do
                outPath <- forceFn outPathThunk
                withCallFrame (peel route outPath)
              Nothing
                | mustBeString route -> notAString "must" value
                | otherwise -> done route value
      VStr {} -> done route value
      VPath {} -> done route value
      _
        | mustBeString route -> notAString "should" value
        | otherwise -> done route value
    mustBeString route = result == StringResult && route == ThroughToString
    notAString verb value = do
      shown <- printValue PrintForError value
      throwEvalError ("`__toString` " <> verb <> " return a string, but got " <> typeName value <> ": " <> shown)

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
