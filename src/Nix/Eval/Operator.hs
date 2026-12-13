{-# LANGUAGE LambdaCase #-}

-- | Binary operator evaluation for Nix.
--
-- 'evalBinary' evaluates @-@, @*@, @\/@, @==@, @!=@ and @++@ ('ValueOp'),
-- each on the values of its two operands, which "Nix.Eval" evaluates, the
-- left first.
--
-- The others are evaluated in "Nix.Eval": the short-circuit operators
-- (@&&@, @||@, @->@), which must not evaluate both operands, and @!@,
-- whose operand must be a Boolean, wholly, and the rest with a part from
-- here:
--
-- * @+@ coerces strings and paths through the evaluator, and comes here
--   for its numeric cases ('addToInteger', 'addToFloat').
-- * The comparisons (@\<@, @\<=@, @\>@, @\>=@) are each a call of
--   upstream's @__lessThan@, three of the four with its operands swapped
--   or its answer negated, so the four are evaluated in one place: their
--   operands in the order the call takes them, and the two values compared
--   here ('nixCompare').
-- * @//@ gathers the operands of the chain of updates it is part of, which
--   are evaluated to sets and merged here ('updateOperand',
--   'evalUpdateChain').
-- * Negation is a subtraction from 0 ('primSub').
module Nix.Eval.Operator
  ( ValueOp (..),
    evalBinary,
    evalUpdate,
    evalUpdateChain,
    updateOperand,
    updateLeftLine,
    updateRightLine,
    addToInteger,
    addToFloat,
    nixCompare,
    thunkPairEqual,
    assertEqual,
    primAdd,
    primSub,
    primMul,
    primDiv,
    expectInt,
    expectedFailure,
  )
where

import Control.Monad (foldM, unless)
import Data.Foldable (for_)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Eval.AllocSite (SetSite (SetUpdate))
import Nix.Eval.CAttrSet (cattrsetUpdate)
import Nix.Eval.CData (MonadCData)
import Nix.Eval.CList (clistFromThunks, clistLen, clistThunks)
import Nix.Eval.Print (PrintOptions (..), printSymbol, printValue)
import Nix.Eval.SourcePos (noPos)
import Nix.Eval.Symbol (symbolText)
import Nix.Eval.Types
  ( AttrEntry (..),
    AttrSet (..),
    MonadEval (..),
    NixValue (..),
    Thunk (..),
    attrSetAllPairs,
    attrSetEntries,
    attrSetLookup,
    attrSetMemberSymbol,
    attrSetSize,
    typeName,
    typeOfValue,
  )

-- | Force function passed by the caller to break the import cycle.
-- Needed for deep equality on lists and attribute sets.
type Force m = Thunk -> m NixValue

-- | The operators 'evalBinary' evaluates, each on its two operands' values
-- in the order written.  @\<@ has that shape too and is not one of them:
-- "Nix.Eval" evaluates it with the other comparisons, each the same call
-- of @__lessThan@ with its operands swapped, its answer negated or both.
data ValueOp
  = -- | Subtraction, @-@.
    ValueSub
  | -- | Multiplication, @*@.
    ValueMul
  | -- | Division, @\/@.
    ValueDiv
  | -- | Equality, @==@.
    ValueEq
  | -- | Inequality, @!=@.
    ValueNeq
  | -- | List concatenation, @++@.
    ValueConcat
  deriving (Bounded, Enum, Eq, Show)

-- | Evaluate an operator on its two operands' values, which the caller has
-- evaluated.  The @Force@ function is used only to force the elements of
-- compound values: for deep structural equality.
evalBinary :: (MonadEval m) => Force m -> ValueOp -> NixValue -> NixValue -> m NixValue
evalBinary forceFn op left right = case op of
  ValueSub -> primSub left right
  ValueMul -> primMul left right
  ValueDiv -> primDiv left right
  ValueEq -> VBool <$> nixEqual forceFn left right
  ValueNeq -> VBool . not <$> nixEqual forceFn left right
  ValueConcat -> evalConcat left right

-- | @+@ once its left operand is an integer, given the right: upstream's
-- @ExprConcatStrings::eval@ (eval.cc at 2.24.9) adds a number and refuses
-- anything else, naming the right operand's type.  A float on the right
-- makes the sum a float.
addToInteger :: (MonadEval m) => Int64 -> NixValue -> m NixValue
addToInteger a right = case right of
  VInt b -> either throwEvalError (pure . VInt) (checkedAdd a b)
  VFloat b -> pure (VFloat (fromIntegral a + b))
  other -> throwEvalError ("cannot add " <> typeName other <> " to an integer")

-- | @+@ once its left operand is a float, as 'addToInteger'.
addToFloat :: (MonadEval m) => Double -> NixValue -> m NixValue
addToFloat a right = case right of
  VInt b -> pure (VFloat (a + fromIntegral b))
  VFloat b -> pure (VFloat (a + b))
  other -> throwEvalError ("cannot add " <> typeName other <> " to a float")

-- | Checked Int64 arithmetic: integer overflow is an eval error, never a
-- two's-complement wrap.  Computed in Integer and bounds-checked.  2.24.9
-- leaves overflow to C++ signed arithmetic, which is undefined; upstream
-- checks it from 2.25, and its message is followed, as it is for the one
-- overflowing division ('checkedDiv').
checkedIntOp :: Text -> Text -> (Integer -> Integer -> Integer) -> Int64 -> Int64 -> Either Text Int64
checkedIntOp verb symbol op a b
  | wide < toInteger (minBound :: Int64) || wide > toInteger (maxBound :: Int64) =
      Left (overflowMessage verb symbol a b)
  | otherwise = Right (fromInteger wide)
  where
    wide = op (toInteger a) (toInteger b)

-- | Upstream's overflow message: @integer overflow in adding a + b@.
overflowMessage :: Text -> Text -> Int64 -> Int64 -> Text
overflowMessage verb symbol a b =
  "integer overflow in " <> verb <> " " <> T.pack (show a) <> " " <> symbol <> " " <> T.pack (show b)

checkedAdd :: Int64 -> Int64 -> Either Text Int64
checkedAdd = checkedIntOp "adding" "+" (+)

checkedSub :: Int64 -> Int64 -> Either Text Int64
checkedSub = checkedIntOp "subtracting" "-" (-)

checkedMul :: Int64 -> Int64 -> Either Text Int64
checkedMul = checkedIntOp "multiplying" "*" (*)

-- | Upstream's @forceInt@ on a forced value (eval.cc at 2.24.9).
expectInt :: (MonadEval m) => NixValue -> m Int64
expectInt (VInt n) = pure n
expectInt other = expectedFailure "an integer" other

-- | Upstream's @forceFloat@ on a forced value: an integer widens.
expectFloat :: (MonadEval m) => NixValue -> m Double
expectFloat (VInt n) = pure (fromIntegral n)
expectFloat (VFloat x) = pure x
expectFloat other = expectedFailure "a float" other

-- | Upstream's refusal of a value of the wrong type: the type wanted, the
-- type found, and the value as an error prints it.
expectedFailure :: (MonadEval m) => Text -> NixValue -> m a
expectedFailure wanted other = do
  shown <- printValue PrintForError other
  throwEvalError ("expected " <> wanted <> " but found " <> typeName other <> ": " <> shown)

isFloat :: NixValue -> Bool
isFloat (VFloat _) = True
isFloat _ = False

-- | @-@, @*@, @builtins.add@, @builtins.sub@ and @builtins.mul@: upstream's
-- @prim_add@, @prim_sub@ and @prim_mul@ (primops.cc at 2.24.9).  A float on
-- either side sends both operands through @forceFloat@, and otherwise both
-- go through @forceInt@, the left first.  @+@ is not among them: upstream
-- evaluates it as @ExprConcatStrings@ ('addToInteger', 'addToFloat').
primArith ::
  (MonadEval m) =>
  (Int64 -> Int64 -> Either Text Int64) ->
  (Double -> Double -> Double) ->
  NixValue ->
  NixValue ->
  m NixValue
primArith checkedOp floatOp left right
  | isFloat left || isFloat right = VFloat <$> (floatOp <$> expectFloat left <*> expectFloat right)
  | otherwise = either throwEvalError (pure . VInt) =<< (checkedOp <$> expectInt left <*> expectInt right)

-- | 'primArith' with 64-bit integer overflow an evaluation error:
-- @builtins.add@; @-@ and @builtins.sub@; @*@ and @builtins.mul@.
primAdd, primSub, primMul :: (MonadEval m) => NixValue -> NixValue -> m NixValue
primAdd = primArith checkedAdd (+)
primSub = primArith checkedSub (-)
primMul = primArith checkedMul (*)

-- | @/@ and @builtins.div@, upstream's @prim_div@: the divisor goes through
-- @forceFloat@ and is checked for zero before the dividend is looked at,
-- so @{ } / 0@ is a division by zero.  Integer division truncates toward
-- zero, as C++ does.
primDiv :: (MonadEval m) => NixValue -> NixValue -> m NixValue
primDiv left right = expectFloat right >>= divideBy
  where
    divideBy divisor
      | divisor == 0 = throwEvalError divisionByZeroMessage
      | isFloat left || isFloat right = VFloat . (/ divisor) <$> expectFloat left
      | otherwise = either throwEvalError (pure . VInt) =<< (checkedDiv <$> expectInt left <*> expectInt right)

-- | Integer division truncating toward zero.  @minBound / -1@ is the one
-- division that overflows; 2.24.9 refuses it as
-- @overflow in integer division@, and from 2.25.0 upstream names the
-- operands as it does for any overflow (prim_div in primops.cc).
checkedDiv :: Int64 -> Int64 -> Either Text Int64
checkedDiv a b
  | b == 0 = Left divisionByZeroMessage
  | a == minBound && b == -1 = Left (overflowMessage "dividing" "/" a b)
  | otherwise = Right (quot a b)

divisionByZeroMessage :: Text
divisionByZeroMessage = "division by zero"

-- ---------------------------------------------------------------------------
-- Comparison and equality
-- ---------------------------------------------------------------------------

-- | Ordering comparison for @\<@ (reused for @\>@, @\<=@ and @\>=@ via
-- argument swap).
nixCompare :: (MonadEval m) => Force m -> NixValue -> NixValue -> m Bool
nixCompare _ (VInt a) (VInt b) = pure (a < b)
nixCompare _ (VInt a) (VFloat b) = pure (fromIntegral a < b)
nixCompare _ (VFloat a) (VInt b) = pure (a < fromIntegral b)
nixCompare _ (VFloat a) (VFloat b) = pure (a < b)
-- String comparison ignores context (matching real Nix).
nixCompare _ (VStr a _) (VStr b _) = pure (a < b)
-- Paths compare as their string representation (Nix semantics).
nixCompare _ (VPath a) (VPath b) = pure (a < b)
-- Lists compare lexicographically, element by element (Nix semantics).
nixCompare forceFn (VList clA) (VList clB) = do
  as <- map Thunk <$> clistThunks clA
  bs <- map Thunk <$> clistThunks clB
  listCompare forceFn as bs
-- Upstream's @CompareValues@ (primops.cc), with the two values as an
-- error prints them, as 2.33.0 and later append them.
nixCompare _ left right = do
  shownLeft <- printValue PrintForError left
  shownRight <- printValue PrintForError right
  let values = "values are " <> shownLeft <> " and " <> shownRight
  throwEvalError $
    if typeOfValue left == typeOfValue right
      then incomparable <> "; values of that type are incomparable (" <> values <> ")"
      else incomparable <> "; " <> values
  where
    incomparable = "cannot compare " <> typeName left <> " with " <> typeName right

-- | Lexicographic comparison of two thunk lists for the @<@ operator:
-- the first NON-EQUAL element pair decides via @<@ on that pair, as
-- upstream does (eqValues, then CompareValues on the first difference,
-- in primops.cc).  An unequal pair where @<@ holds in neither
-- direction (NaN) therefore decides False rather than being skipped as
-- equal.  A proper prefix is less than the longer list.  Mirrors
-- 'listEqual'.
listCompare :: (MonadEval m) => Force m -> [Thunk] -> [Thunk] -> m Bool
listCompare _ [] [] = pure False
listCompare _ [] (_ : _) = pure True
listCompare _ (_ : _) [] = pure False
listCompare forceFn (a : as) (b : bs) = do
  equal <- thunkPairEqual forceFn (a, b)
  if equal
    then listCompare forceFn as bs
    else do
      va <- forceFn a
      vb <- forceFn b
      nixCompare forceFn va vb

-- | Deep structural equality of two values already evaluated, as @==@ and
-- @!=@ have evaluated their operands: upstream's @eqValues@ (eval.cc at
-- 2.36.0), which adds a level of call depth for each pair it compares.
-- So do the pairs inside ('thunkPairEqual'), each a frame below the pair
-- holding it, and two values that each hold themselves run out of frames.
nixEqual :: (MonadEval m) => Force m -> NixValue -> NixValue -> m Bool
nixEqual forceFn left right = withCallFrame (forcedEqual forceFn left right)

-- | 'nixEqual' inside the frame taken for the pair: the comparison by
-- type.  Forces thunks inside lists and attribute sets as needed.
forcedEqual :: (MonadEval m) => Force m -> NixValue -> NixValue -> m Bool
forcedEqual _ (VInt a) (VInt b) = pure (a == b)
forcedEqual _ (VInt a) (VFloat b) = pure (fromIntegral a == b)
forcedEqual _ (VFloat a) (VInt b) = pure (a == fromIntegral b)
forcedEqual _ (VFloat a) (VFloat b) = pure (a == b)
forcedEqual _ (VBool a) (VBool b) = pure (a == b)
forcedEqual _ VNull VNull = pure True
-- String equality ignores context (matching real Nix).
forcedEqual _ (VStr a _) (VStr b _) = pure (a == b)
forcedEqual _ (VPath a) (VPath b) = pure (a == b)
forcedEqual forceFn (VList clA) (VList clB) = do
  lenA <- clistLen clA
  lenB <- clistLen clB
  if lenA /= lenB
    then pure False
    else do
      as <- map Thunk <$> clistThunks clA
      bs <- map Thunk <$> clistThunks clB
      listEqual forceFn as bs
-- Upstream's @eqValues@ on two sets (eval.cc): two derivations by their
-- outPaths, then sets of different sizes unequal with no value forced, then
-- 'attrsEqual'.
forcedEqual forceFn (VAttrs as) (VAttrs bs) = do
  drvOutPaths <- derivationOutPathPair forceFn as bs
  case drvOutPaths of
    Just outPathPair -> thunkPairEqual forceFn outPathPair
    Nothing -> do
      sizeA <- attrSetSize as
      sizeB <- attrSetSize bs
      if sizeA /= sizeB then pure False else attrsEqual forceFn as bs
forcedEqual _ _ _ = pure False

-- | Upstream's walk over two sets of one size (@eqValues@ in eval.cc):
-- both in symbol order, each pair's names compared and then its
-- values, stopping at the first difference, so no value past it is forced
-- ('attrSetAllPairs').  Upstream's @Bindings@ are sorted by @Symbol@,
-- whose id is the order its table interned the name in (attr-set.hh and
-- symbol-table.hh), and a set here walks in symbol id order the same way.
-- Two sets therefore compare in upstream's order wherever the two tables
-- interned the sets' names in one order: the startup names first
-- ('Nix.Eval.StartupSymbols'), each name in source where upstream's
-- parser interns it, and each name @listToAttrs@, @groupBy@ and
-- @fromJSON@ make where those builtins intern it upstream.  No string
-- value takes a symbol in either.
attrsEqual :: (MonadEval m) => Force m -> AttrSet -> AttrSet -> m Bool
attrsEqual forceFn = attrSetAllPairs samePair
  where
    samePair (nameA, a) (nameB, b)
      | nameA /= nameB = pure False
      | otherwise = thunkPairEqual forceFn (a, b)

-- | When both attr sets are derivations (a @type@ attr forcing to the string
-- @"derivation"@) and both carry an @outPath@, the pair of outPath thunks.
--
-- C++ Nix's eqValues compares derivations by outPath ALONE, before any
-- key-set comparison: two mkDerivation results with the same outPath are
-- equal even though their lambda attrs (override, overrideAttrs) never are,
-- and distinct self-referential finalAttrs packages would otherwise recurse
-- forever.  If either set lacks an outPath, fall through to deep comparison,
-- exactly as upstream does.
derivationOutPathPair :: (MonadEval m) => Force m -> AttrSet -> AttrSet -> m (Maybe (Thunk, Thunk))
derivationOutPathPair forceFn as bs = do
  leftIsDrv <- isDerivationSet forceFn as
  if not leftIsDrv
    then pure Nothing
    else do
      rightIsDrv <- isDerivationSet forceFn bs
      if rightIsDrv
        then do
          outPathA <- attrSetLookup "outPath" as
          outPathB <- attrSetLookup "outPath" bs
          pure ((,) <$> outPathA <*> outPathB)
        else pure Nothing

-- | Does the set carry @type = "derivation"@?  Forces only the @type@ attr
-- (as upstream's isDerivation does); a non-string type is simply not a
-- derivation, not an error.
isDerivationSet :: (MonadEval m) => Force m -> AttrSet -> m Bool
isDerivationSet forceFn attrs =
  attrSetLookup "type" attrs >>= \case
    Nothing -> pure False
    Just typeThunk -> do
      typeVal <- forceFn typeThunk
      case typeVal of
        VStr tag _ -> pure (tag == "derivation")
        _ -> pure False

-- | Pairwise equality of two thunk lists (for list comparison).
listEqual :: (MonadEval m) => Force m -> [Thunk] -> [Thunk] -> m Bool
listEqual _ [] [] = pure True
listEqual forceFn (a : as) (b : bs) = do
  eq <- thunkPairEqual forceFn (a, b)
  if eq then listEqual forceFn as bs else pure False
listEqual _ _ _ = pure False

-- | Upstream's @eqValues@ on two thunks (eval.cc at 2.36.0): a level of
-- call depth is added, then both are forced, the left first, so a value
-- the comparison is the first to force is evaluated a frame below the
-- pair holding it.  Both are forced before one is taken as equal to
-- itself, so an error in a value both sides share surfaces.  One thunk is
-- equal to itself whatever its value, as upstream's @&v1 == &v2@ makes a
-- function or NaN that both sides share equal; two thunks compare their
-- values.
thunkPairEqual :: (MonadEval m) => Force m -> (Thunk, Thunk) -> m Bool
thunkPairEqual forceFn (a, b) = withCallFrame $ do
  va <- forceFn a
  vb <- forceFn b
  if a == b then pure True else forcedEqual forceFn va vb

-- | Upstream's @assertEqValues@ (eval.cc at 2.36.0), which a failed
-- @assert a == b@ runs over the two operands to say why they differ: the
-- walk 'nixEqual' makes, pair for pair and frame for frame, refused at
-- the first difference with what differs there, under a line of context
-- for each list element and attribute on the way to it.  The refusal is
-- one @builtins.tryEval@ catches, as the failed assert is.  Two values
-- with no difference are left alone.
assertEqual :: (MonadEval m) => Force m -> NixValue -> NixValue -> m ()
assertEqual forceFn left right = withCallFrame (assertForcedEqual forceFn left right)

-- | 'assertEqual' on two thunks, as 'thunkPairEqual' compares two: both
-- forced in a frame of their own, and one thunk no different from
-- itself.
assertPairEqual :: (MonadEval m) => Force m -> (Thunk, Thunk) -> m ()
assertPairEqual forceFn (a, b) = withCallFrame $ do
  va <- forceFn a
  vb <- forceFn b
  unless (a == b) (assertForcedEqual forceFn va vb)

-- | 'assertEqual' inside the frame taken for the pair: upstream's cases
-- in its order, two numbers first, then two values of different types,
-- then the two of one type.  One refusal of upstream's has no
-- counterpart, that of two paths whose accessors differ: a path value
-- here is its text alone, read through the one filesystem.
assertForcedEqual :: (MonadEval m) => Force m -> NixValue -> NixValue -> m ()
assertForcedEqual forceFn left right = case (left, right) of
  _
    | isNumber left,
      isNumber right -> do
        equal <- nixEqual forceFn left right
        unless equal (described " with value '")
  (VBool a, VBool b) -> unless (a == b) (valued "boolean")
  (VStr a _, VStr b _) -> unless (a == b) (valued "string")
  (VPath a, VPath b) -> unless (a == b) (valued "path")
  (VNull, VNull) -> pure ()
  (VList clA, VList clB) -> do
    lenA <- clistLen clA
    lenB <- clistLen clB
    if lenA /= lenB
      then do
        (shownLeft, shownRight) <- shownPair
        differ ("list of size '" <> decimal lenA <> "' is not equal to list of size '" <> decimal lenB <> "', left hand side is '" <> shownLeft <> "', right hand side is '" <> shownRight <> "'")
      else do
        as <- map Thunk <$> clistThunks clA
        bs <- map Thunk <$> clistThunks clB
        for_ (zip3 [0 :: Int ..] as bs) $ \(index, a, b) ->
          addErrorTrace ("while comparing list element " <> decimal index) (assertPairEqual forceFn (a, b))
  (VAttrs as, VAttrs bs) ->
    derivationOutPathPair forceFn as bs >>= \case
      Just outPathPair ->
        addErrorTrace "while comparing a derivation by its 'outPath' attribute" (assertPairEqual forceFn outPathPair)
      Nothing -> do
        sizeA <- attrSetSize as
        sizeB <- attrSetSize bs
        if sizeA /= sizeB
          then do
            (shownLeft, shownRight) <- shownPair
            differ ("attribute names of attribute set '" <> shownLeft <> "' differs from attribute set '" <> shownRight <> "'")
          else do
            entriesA <- attrSetEntries as
            entriesB <- attrSetEntries bs
            for_ (zip entriesA entriesB) (uncurry (assertAttrEqual bs))
  _
    | isFunction left,
      isFunction right ->
        differ "distinct functions and immediate comparisons of identical functions compare as unequal"
    | otherwise -> described " of value '"
  where
    differ = throwCatchableError
    shownPair = (,) <$> printValue PrintForError left <*> printValue PrintForError right
    -- Each value after its type, as upstream's @showType@ names it.
    described valueLead = do
      (shownLeft, shownRight) <- shownPair
      differ (typeName left <> valueLead <> shownLeft <> "' is not equal to " <> typeName right <> valueLead <> shownRight <> "'")
    -- Each value after the name of the type the two share.
    valued kind = do
      (shownLeft, shownRight) <- shownPair
      differ (kind <> " '" <> shownLeft <> "' is not equal to " <> kind <> " '" <> shownRight <> "'")
    decimal = T.pack . show
    isNumber = \case
      VInt _ -> True
      VFloat _ -> True
      _ -> False
    isFunction = \case
      VLambda {} -> True
      VBuiltin {} -> True
      _ -> False
    -- The attributes two sets of one size hold at one place in symbol
    -- order.  Where the names differ, one of the two is missing from the
    -- other set: the left's from the right, or else, the walk being in
    -- order, the right's from the left.
    assertAttrEqual rightSet (nameA, entryA) (nameB, entryB)
      | nameA /= nameB = do
          (shownLeft, shownRight) <- shownPair
          rightHoldsLeft <- attrSetMemberSymbol nameA rightSet
          if rightHoldsLeft
            then differ ("attribute name '" <> shownName nameB <> "' is missing in '" <> shownLeft <> "', but is contained in '" <> shownRight <> "'")
            else differ ("attribute name '" <> shownName nameA <> "' is contained in '" <> shownLeft <> "', but not in '" <> shownRight <> "'")
      | otherwise =
          addErrorTrace ("while comparing attribute '" <> shownName nameA <> "'")
            . sideLine "where left hand side is" entryA
            . sideLine "where right hand side is" entryB
            $ assertPairEqual forceFn (entryThunk entryA, entryThunk entryB)
    shownName = printSymbol . symbolText
    -- Upstream adds a side's line only where the attribute has a
    -- position to show under it.
    sideLine line entry
      | entryPos entry == noPos = id
      | otherwise = addErrorTrace line

-- ---------------------------------------------------------------------------
-- List / attrset operators
-- ---------------------------------------------------------------------------

-- | List concatenation (++).  An operand that is not a list is refused as
-- upstream's @concatLists@ refuses it, the left one first, through
-- @forceList@ under its line (eval.cc).
evalConcat :: (MonadEval m) => NixValue -> NixValue -> m NixValue
evalConcat (VList clA) (VList clB) = do
  as <- clistThunks clA
  bs <- clistThunks clB
  VList <$> clistFromThunks (as ++ bs)
evalConcat left right =
  addErrorTrace "while evaluating one of the elements to concatenate" $
    expectedFailure "a list" (case left of VList _ -> right; _ -> left)

-- | Attribute set merge (//).  Right-biased: keys in the right
-- operand shadow keys in the left.  The chain of the two
-- ('evalUpdateChain'), each operand under the line naming it.
evalUpdate :: (MonadEval m) => m NixValue -> m NixValue -> m NixValue
evalUpdate evalLeft evalRight =
  evalUpdateChain (updateOperand updateLeftLine evalLeft :| [updateOperand updateRightLine evalRight])

-- | The lines upstream puts a failure in an update's left and right
-- operand under (@ExprOpUpdate::evalForUpdate@, eval.cc at 2.36.0).
updateLeftLine, updateRightLine :: Text
updateLeftLine = "in the left operand of '//'"
updateRightLine = "in the right operand of '//'"

-- | An operand of @//@, as upstream's @evalAttrs@ evaluates one (eval.cc
-- at 2.36.0): the set it evaluates to, a failure while it is evaluated,
-- and its refusal of a value that is not a set, gaining the line given,
-- the one naming the operand.
updateOperand :: (MonadEval m) => Text -> m NixValue -> m AttrSet
updateOperand line evalOperand =
  addErrorTrace line $
    evalOperand >>= \case
      VAttrs set -> pure set
      other -> expectedFailure "a set" other

-- | A chain of @//@, given its operands first to last, each as the action
-- that evaluates it to a set ('updateOperand').
--
-- Each operand is evaluated and checked for a set in turn, last to
-- first, as upstream Nix gathers a chain: each update evaluates its right
-- operand and then its left.  A non-set fails before an operand before it
-- is evaluated at all, and the refusal is upstream's message for a value
-- that is not a set.  Older upstream releases evaluate and check the left
-- operand first; the newest pinned release is followed.
--
-- Once every operand is a set, the sets are merged from the first, each
-- into the result of those before it, as the update queue folds a chain
-- from its leftmost operand once it has evaluated them all
-- (@ExprOpUpdate::eval@ in eval.cc): each small operand layers on the sets
-- before it ('mergeAttrSets'), and a chain one of whose operands fails
-- merges none.
evalUpdateChain :: (MonadEval m) => NonEmpty (m AttrSet) -> m NixValue
evalUpdateChain operands = do
  lastFirst <- sequence (NE.reverse operands)
  case NE.reverse lastFirst of
    start :| rest -> VAttrs <$> foldM mergeAttrSets start rest

-- | Merge two t'AttrSet's, right-biased (@//@).  An empty operand gives
-- the other operand's set itself, the left checked first, as upstream's
-- @ExprOpUpdate::eval@ copies the other operand's @Value@ (eval.cc): no set
-- is made, and a printer, which enters a set by its bindings, finds the
-- operand's.  Otherwise C-side @nn_attrset_update@ makes the set as
-- upstream 2.34 does: a layer on the left holding the right's entries alone
-- when the right is small and the left's chain of layers short, else a
-- merge of the two into a new set, O(n+m)
-- ('Nix.Eval.CAttrSet.cattrsetUpdate').  The census counts the entries
-- either copies, as upstream adds them to @nrOpUpdateValuesCopied@
-- (@ExprOpUpdate::eval@ in eval.cc at 2.34.9).  An empty operand copies and
-- counts nothing in either.
mergeAttrSets :: (MonadCData m) => AttrSet -> AttrSet -> m AttrSet
mergeAttrSets left@(AttrSet a) right@(AttrSet b) = do
  leftSize <- attrSetSize left
  rightSize <- attrSetSize right
  case (leftSize, rightSize) of
    (0, _) -> pure right
    (_, 0) -> pure left
    _ -> AttrSet <$> cattrsetUpdate SetUpdate a b
