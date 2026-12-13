{-# LANGUAGE LambdaCase #-}

-- | String coercion.
--
-- Provides 'coerceToString' (string interpolation and @builtins.toString@)
-- and 'peelToStringOutPath', which it shares with the coercion to a path
-- and the JSON writer.  Force/apply are passed in as parameters to break
-- the import cycle with @Nix.Eval@.
module Nix.Eval.StringInterp
  ( CoercePath,
    Coercion (..),
    coerceToString,
    coerceToStringIn,
    ToStringResult (..),
    PeelRoute (..),
    peelToStringOutPath,
    joinCoercedList,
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

-- | What a coercion to a string takes: upstream's @coerceMore@ argument.
data Coercion
  = -- | What string interpolation and @builtins.concatStringsSep@ take:
    -- a string, a path, and a set with @__toString@ or @outPath@.  Ints,
    -- floats, bools, null and lists are type errors, matching C++ Nix.
    CoerceBasic
  | -- | What @builtins.toString@ and derivation-env values take: also ints,
    -- floats, bools and null, and a list ('joinCoercedList').
    CoerceMore
  deriving (Eq, Show)

-- | Coerce a Nix value to a (byte) string, taking what the 'Coercion'
-- says.  A function is never coerced.
--
-- The value comes as the action that gives it forced, which runs inside
-- the call frame the coercion takes: upstream's @coerceToString@ adds a
-- level of call depth and then forces its @Value@ (eval.cc at 2.36.0).
-- So a value the coercion is the first to force is evaluated a frame
-- below the caller, each element of a list a frame below the list, and a
-- value that holds itself runs out of frames.  A caller that has the
-- value already, as an interpolation has evaluated its part, gives it
-- with 'pure'.
coerceToString :: (MonadEval m) => Coercion -> Force m -> Apply m -> CoercePath m -> m NixValue -> m (ByteString, StringContext)
coerceToString = coerceToStringIn Nothing

-- | 'coerceToString' where a refusal of the coercion carries a line of
-- context, as a caller gives it to say what the string was for.  Only the
-- coercion's own refusal carries it: a failure to evaluate what it
-- coerces does not, except in a list: Nix coerces each element with the
-- context "while evaluating one element of the list", and adds the list's
-- own context to any failure of an element, forcing it included.
coerceToStringIn :: (MonadEval m) => Maybe Text -> Coercion -> Force m -> Apply m -> CoercePath m -> m NixValue -> m (ByteString, StringContext)
coerceToStringIn context coercion forceFn applyFn coercePathFn forced =
  withCallFrame (forced >>= coerceForced context coercion forceFn applyFn coercePathFn)

-- | 'coerceToStringIn' inside the frame it has taken, of the value it has
-- forced.
coerceForced :: (MonadEval m) => Maybe Text -> Coercion -> Force m -> Apply m -> CoercePath m -> NixValue -> m (ByteString, StringContext)
coerceForced _ _ _ _ _ (VStr s ctx) = pure (s, ctx)
coerceForced _ _ _ _ coercePathFn (VPath p) = coercePathFn p
coerceForced _ CoerceMore _ _ _ (VInt n) = pure (BC.pack (show n), emptyContext)
coerceForced _ CoerceMore _ _ _ (VFloat n) = pure (TE.encodeUtf8 (formatNixFloatFixed n), emptyContext)
coerceForced _ CoerceMore _ _ _ VNull = pure ("", emptyContext)
coerceForced _ CoerceMore _ _ _ (VBool True) = pure ("1", emptyContext)
coerceForced _ CoerceMore _ _ _ (VBool False) = pure ("", emptyContext)
coerceForced context CoerceMore forceFn applyFn coercePathFn (VList cl) = do
  parts <- clistThunks cl >>= mapM element
  pure (joinCoercedList [(bytes, isEmptyList) | (bytes, _, isEmptyList) <- parts], mconcat [ctx | (_, ctx, _) <- parts])
  where
    -- A frame, a force and a coercion of its own, which refuses with the
    -- element's context, and whatever fails in them gains the list's.
    element thunk = maybe id addErrorTrace context $ withCallFrame $ do
      val <- forceFn (Thunk thunk)
      (bytes, ctx) <- coerceForced (Just "while evaluating one element of the list") CoerceMore forceFn applyFn coercePathFn val
      isEmptyList <- emptyList val
      pure (bytes, ctx, isEmptyList)
    emptyList (VList inner) = (== 0) <$> clistLen inner
    emptyList _ = pure False
-- A set is peeled ('peelToStringOutPath'), and what is left is coerced as
-- a value of its own, a frame below the last one peeled.  The coercion
-- carries the caller's path case, so a path-valued @outPath@ lands on
-- it, not on a fixed one.  A set left over has neither attribute.
coerceForced context coercion forceFn applyFn coercePathFn value@(VAttrs _) =
  peelToStringOutPath AnyResult forceFn applyFn value $ \_ -> \case
    peeled@(VAttrs _) -> uncoercible context peeled
    peeled -> coerceToStringIn context coercion forceFn applyFn coercePathFn (pure peeled)
coerceForced context _ _ _ _ other = uncoercible context other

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
--
-- A failure gains a line of context for each set peeled, the outermost
-- set's first, naming the attribute it was at, as upstream adds one where
-- it catches an error there.  A failure of the @__toString@ call, the
-- function's own evaluation included, gains
-- @while calling the \`__toString\` attribute@, and a failure of anything
-- after it @while using the result of the \`__toString\` attribute@.  A
-- failure to force the @outPath@ gains
-- @while evaluating the \`outPath\` attribute@, and a failure of anything
-- after it @while using the \`outPath\` attribute@: upstream words that
-- line by whether the attribute had evaluated when the error reached it
-- (@WhileTryingToUse@ in eval.cc).  What comes after is the level of call
-- depth, the rest of the peel and the continuation, so a line is outside
-- any the continuation adds.  The releases before 2.36.0 add none of the
-- four.  A set with neither attribute, and a value that is no set, pass
-- under no line.
peelToStringOutPath :: (MonadEval m) => ToStringResult -> Force m -> Apply m -> NixValue -> (PeelRoute -> NixValue -> m a) -> m a
peelToStringOutPath result forceFn applyFn start done = peel WithoutToString start
  where
    peel route value = case value of
      VAttrs attrs ->
        attrSetLookup "__toString" attrs >>= \case
          Just toStringThunk -> do
            given <- addErrorTrace "while calling the `__toString` attribute" (applyFn toStringThunk value)
            addErrorTrace "while using the result of the `__toString` attribute" (withCallFrame (peel ThroughToString given))
          Nothing ->
            attrSetLookup "outPath" attrs >>= \case
              Just outPathThunk -> do
                outPath <- addErrorTrace "while evaluating the `outPath` attribute" (forceFn outPathThunk)
                addErrorTrace "while using the `outPath` attribute" (withCallFrame (peel route outPath))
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
-- failure has been unwound.  The caller's line of context, when it gave
-- one, is the refusal's first line of trace.
uncoercible :: (MonadEval m) => Maybe Text -> NixValue -> m a
uncoercible context val = do
  shown <- printValue PrintForError val
  maybe id addErrorTrace context (throwEvalError ("cannot coerce " <> typeName val <> " to a string: " <> shown))

-- | Format a float the way C++ Nix's coerceToString does -
-- @std::to_string@, i.e. FIXED 6 decimal places with no trimming:
-- @toString 1.5@ is @"1.500000"@.  Derivation env values and
-- @builtins.toString@ both see this form, so it is hash-relevant.
formatNixFloatFixed :: Double -> Text
formatNixFloatFixed n
  | isNaN n = "nan"
  | isInfinite n = if n > 0 then "inf" else "-inf"
  | otherwise = T.pack (showFFloat (Just 6) n "")
