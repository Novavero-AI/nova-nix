{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}

-- | Shared types for the Nix evaluator, in a module of their own so that
-- "Nix.Eval.Operator", "Nix.Eval.StringInterp", and "Nix.Builtins" can
-- reference 'NixValue', t'Thunk', and t'Env' without an import cycle.
module Nix.Eval.Types
  ( -- * Values
    NixValue (.., VStr, VPath),
    HeldBytes (..),
    BuiltinArg (..),
    Thunk (..),
    readThunkValue,
    readThunkValueOrKind,
    readComputed,
    thunkUnderEvaluation,
    raiseKeptFailure,

    -- * Attribute sets (C-backed sorted arrays)
    AttrSet (..),
    CAttrSet,
    AttrEntry (..),
    attrSetLookup,
    attrSetLookupSymbol,
    attrSetLookupEntry,
    attrSetLookupSymbolEntry,
    attrSetKeys,
    attrSetEntries,
    attrSetFoldM,
    attrSetFindName,
    attrSetAllPairs,
    attrSetToMap,
    emptyAttrSet,
    attrSetFromMap,
    attrSetFromSymbols,
    attrSetFromSymbolEntries,
    attrSetFromSymbolEntriesSizedFor,
    attrSetMember,
    attrSetMemberSymbol,
    attrSetNull,
    attrSetSize,
    attrSetElems,
    attrSetToAscList,
    attrSetToAscEntries,
    attrSetMapWithKey,
    attrSetRemoveKeys,
    FlatCAttrSet,
    flatCAttrSet,
    buildCAttrSetKeys,
    fillCAttrSetValues,

    -- * Lists (C-backed)
    CList (..),
    emptyCList,
    clistFromThunks,
    clistThunks,
    clistLen,

    -- * String context
    StringContextElement (..),
    StringContext (..),
    emptyContext,
    mkStr,
    mkStrBytes,
    bytesToTextLossy,

    -- * Environment
    Env (..),
    NnEnv,
    emptyEnv,
    envLookup,
    envLookupResolved,
    newEnv,
    newScopeEnv,
    pushLazyWithScope,
    buildCaptureEnv,
    buildBcCaptureEnv,
    withScopeAt,
    resolveWithScopeAt,
    envWithScopesRaw,

    -- * Eval-time formals (re-exported from EvalFormals)
    EvalFormals (..),
    EvalFormal (..),

    -- * Thunk operations
    compile,
    compileSource,
    cheapThunk,
    cheapThunkBc,
    mkThunkBc,
    mkApplyThunk,
    mkApply2Thunk,
    Pending (..),
    readPending,
    evaluated,
    tieFrame,
    frameThunkBc,
    shareSlot,
    envSlotCells,

    -- * Lambda marshalling
    marshalLambda,

    -- * Display
    typeName,
    typeOfValue,

    -- * C thunk-state and value tags (mirror cbits/nn_thunk.h)
    pattern ThunkPending,
    pattern ThunkComputed,
    pattern ThunkBlackhole,
    pattern ThunkFailed,
    pattern PendingApply1Form,
    pattern PendingNoneForm,
    pattern ValueInt,
    pattern ValueFloat,
    pattern ValueBool,
    pattern ValueNull,
    pattern ValueStr,
    pattern ValuePath,
    pattern ValueList,
    pattern ValueAttrs,
    pattern ValueCtxStr,
    pattern ValueLambda,

    -- * Cells holding strings
    heldString,
    StringCell (..),
    stringCell,
    pathCell,
    PrimopCell (..),
    primopCell,

    -- * Evaluation monad
    MonadEval (..),
    FailureOrigin (..),
    throwOutside,
    evalFails,
    warnMessage,
    warnMessageBytes,
    PathExistence (..),
    FoundFile (..),
    ProgramRun (..),
    InputStream (..),
    ErrorStream (..),
    programEnvironment,
    ProgramResult (..),
    runProgram,
    EvalPolicy (..),
    unrestrictedPolicy,
    PureEval,
    runPureEval,
    storePathOrThrow,
  )
where

import Control.Monad (forM_, void, zipWithM_)
import Data.Bits (bit, complement, shiftL, testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (toUpper)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Void (Void)
import Data.Word (Word32, Word64, Word8)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, WordPtr, castPtr, nullPtr, ptrToWordPtr, wordPtrToPtr)
import Foreign.Storable (peekElemOff, pokeElemOff)
import GHC.Float (castWord64ToDouble)
import Nix.Derivation (Derivation)
import Nix.Eval.AllocSite (EnvSite (..), SetSite (..))
import Nix.Eval.Builtin (Builtin, builtinAtIndex, builtinIndex, builtinName)
import Nix.Eval.CAttrSet (CAttrSet, CAttrSetStep (..), FlatCAttrSet, cattrsetEmpty, cattrsetFind, cattrsetFreeze, cattrsetFromNames, cattrsetIndex, cattrsetInsert, cattrsetLookup, cattrsetMember, cattrsetNew, cattrsetRemoveKeys, cattrsetSetValue, cattrsetSize, cattrsetWalk, cattrsetWalkNext, flatCAttrSet)
import Nix.Eval.CBytecode (cbcArg1, cbcArg2, cbcCountedPayload, cbcFlags, cbcOpcode, cbcShortArg, cbcString, pattern OpList, pattern OpLitBool, pattern OpLitFloat, pattern OpLitInt, pattern OpLitNull, pattern OpLitPath, pattern OpLitStr, pattern OpResolvedVar, pattern OpVar)
import Nix.Eval.CCtxStr (CCtxStrPtr, cctxstrCtxCount, cctxstrElemHash, cctxstrElemName, cctxstrElemOutput, cctxstrElemTag, cctxstrNew, cctxstrSetAllOutputs, cctxstrSetDrvOutput, cctxstrSetPlain, cctxstrText, pattern SceAllOutputs, pattern SceDrvOutput, pattern ScePlain)
import Nix.Eval.CData (CData, MonadCData (..), cdataIO, runCDataPure)
import Nix.Eval.CEnv (NnEnv, cenvEmpty, cenvLookupResolved, cenvNameTable, cenvNew, cenvNewScoped, cenvParent, cenvPushWith, cenvResolveWith, cenvSlotCount, cenvSlots, cenvWithCount, cenvWithOwner, cenvWithScopes)
import Nix.Eval.CFailure (FailureKind (..), cfailureKind, cfailureLines, cfailureMessage, cfailureStatus)
import Nix.Eval.CLambda (LambdaCode (..), clambdaAllowExtra, clambdaCode, clambdaEntryDefault, clambdaEntryHasDefault, clambdaEntryName, clambdaEnv, clambdaFormalCount, clambdaFormalsType, clambdaNameSym, clambdaNew, clambdaSetEntry, pattern FormalsName, pattern FormalsNamedSet, pattern FormalsSet)
import Nix.Eval.CList (CList (..), clistFromThunks, clistLen, clistThunks, emptyCList)
import Nix.Eval.CPrimop (CPrimopAppPtr, cprimopAppArg, cprimopAppForced, cprimopAppNew, cprimopAppPrimop, cprimopAppTaken)
import Nix.Eval.CStatus (cInvariantViolated)
import Nix.Eval.CStr (CStrPtr, cstrBytes, cstrFromText, cstrNew, cstrText)
import Nix.Eval.CThunk (CThunkPtr, cthunkApplyCell, cthunkBool, cthunkEmptyList, cthunkGetBcIdx, cthunkGetBool, cthunkGetFloat, cthunkGetInt, cthunkGetPrimop, cthunkNewApply1, cthunkNewApply2, cthunkNewBc, cthunkNewComputedAttrs, cthunkNewComputedCtxStr, cthunkNewComputedFloat, cthunkNewComputedInt, cthunkNewComputedLambda, cthunkNewComputedList, cthunkNewComputedPath, cthunkNewComputedPrimop, cthunkNewComputedPrimopApp, cthunkNewComputedStr, cthunkNull, cthunkPayload, cthunkPendingForm, cthunkReentered, cthunkState, cthunkValueTag, noCode)
import Nix.Eval.CallDepth (CallDepth, defaultMaxCallDepth, enterCallFrame, topLevelCallDepth)
import Nix.Eval.CanonPath (canonPathValue)
import Nix.Eval.Compile (BcCaptureInfo (..), BcCapturedSlots (..), compileExpr, compileParsed, decodeBcFormals, foldBcCapturedSlots, formalDefaultFromWords, formalDefaultWords)
import Nix.Eval.EvalFormals (EvalFormal (..), EvalFormals (..))
import Nix.Eval.Policy (EvalPolicy (..), LinkRead (..), unrestrictedPolicy)
import Nix.Eval.RealiseContext (ContextRefusal, PendingOrigin)
import Nix.Eval.SourcePos (PosIdx, noPos)
import Nix.Eval.Symbol (Symbol (..), invalidSymbolId, symbolIntern, symbolText)
import Nix.Expr.Types (CaptureInfo (..), Expr (..), NixAtom (..))
import Nix.Fetch.Archive (FetchFailure)
import Nix.Fetch.Input (FetchedInput, Input, TarballUrl)
import Nix.Fetch.WorkTree (WorkTreeFiles, WorkTreeNode)
import Nix.Flake.Ref (FlakeRef)
import Nix.Flake.Registry (RegistryUse)
import Nix.Host (Host (..))
import Nix.Logger (Level (..))
import Nix.Parser (ParsedSource)
import Nix.Realise (ordinaryFailureStatus)
import Nix.Store.Path (BadStorePath, StorePath, badStorePathText, defaultStoreDir, storePathToText)
import Nix.Store.Path.Internal (StorePath (StorePath))

-- ---------------------------------------------------------------------------
-- String context
-- ---------------------------------------------------------------------------

-- | A single element of string context, tracking where a string
-- references store paths.
data StringContextElement
  = -- | Plain store path reference (inputSrcs).
    SCPlain !StorePath
  | -- | Derivation output reference (inputDrvs): .drv path + output name.
    SCDrvOutput !StorePath !Text
  | -- | All outputs of a derivation (for drvPath itself).
    SCAllOutputs !StorePath
  deriving (Eq, Ord, Show)

-- | Context carried by Nix strings, tracking store path dependencies.
newtype StringContext = StringContext {unStringContext :: Set StringContextElement}
  deriving (Eq, Ord, Show, Semigroup, Monoid)

-- | Empty string context (alias for 'mempty').
emptyContext :: StringContext
emptyContext = mempty

-- | Smart constructor for context-free strings from 'Text'.
-- Encodes to the UTF-8 bytes that ARE the string's value: a Nix string
-- is a byte string, and Text-producing sites go through here.
mkStr :: Text -> NixValue
mkStr t = VStr (TE.encodeUtf8 t) emptyContext

-- | Smart constructor for context-free strings from raw bytes
-- (@builtins.readFile@, substring slices - anything already byte-shaped).
mkStrBytes :: ByteString -> NixValue
mkStrBytes b = VStr b emptyContext

-- | Decode string-value bytes for DISPLAY ONLY (trace output, error
-- messages, value pretty-printing): invalid UTF-8 becomes U+FFFD.
-- Never feed the result back into a value, a hash, or an attr name -
-- identity-bearing boundaries decode strictly and error instead.
bytesToTextLossy :: ByteString -> Text
bytesToTextLossy = TE.decodeUtf8With lenientDecode

-- ---------------------------------------------------------------------------
-- Thunks
-- ---------------------------------------------------------------------------

-- | A thunk: a C arena-allocated memoization cell.
--
-- Each thunk points to an @nn_thunk_t@ in the C arena.
-- On first force, the cell transitions PENDING to BLACKHOLE to COMPUTED,
-- which detects infinite recursion (BLACKHOLE) and overwrites the
-- pending work ('Pending') with the value, as upstream mutates a thunk in
-- place.  A deferred application ('mkApplyThunk') goes from PENDING to
-- COMPUTED, never BLACKHOLE, as upstream's app value is never marked.  A
-- force that fails leaves the cell FAILED, the failure in place of the
-- work, and a later force raises it again ('raiseKeptFailure'), as
-- upstream from 2.34.0 makes a value whose force threw a failed one.
--
-- A pending cell holds its env as the C pointer, so the env exists before
-- the cell does: 'mkThunkBc' takes a built t'Env', and 'tieFrame' builds a
-- frame whose bindings point back at it before filling its slots.  A
-- deferred application's cell ('mkApplyThunk') holds the cells it applies
-- and no env.  A cell lives until the outermost evaluation session ends
-- ('Nix.Eval.IO.withEvalSession') unless, under
-- 'Nix.Eval.CRegion.RegionsCollect', the close of the force that allocated
-- it finds nothing reaching it and frees its line; the static cells
-- ('Nix.Eval.CThunk.cthunkNull' and its kin) live for the life of the
-- process.
--
-- Two thunks are equal when they are one cell, and 'show' gives the
-- cell's address.  Neither reads the cell, whose state changes as it is
-- forced; 'readThunkValue' reads it, in order with the evaluation.
newtype Thunk = Thunk {unThunk :: CThunkPtr}
  deriving (Eq, Show)

-- | Named constants for the C thunk-state byte and value-tag byte, mirroring
-- the @NN_THUNK_*@ / @NN_VALUE_*@ macros in @cbits\/nn_thunk.h@.  Bidirectional
-- pattern synonyms over literals, so a @case@ on a tag keeps the jump-table
-- compilation a bare-literal @case@ gets, while the state dispatches (the
-- 'forceThunk' of each evaluator) and the value dispatch ('readComputed')
-- share one source of truth instead of repeating literals.  These MUST stay
-- in lockstep with @cbits\/nn_thunk.h@.
pattern ThunkPending, ThunkComputed, ThunkBlackhole, ThunkFailed :: Word8
pattern ThunkPending = 0
pattern ThunkComputed = 1
pattern ThunkBlackhole = 2
pattern ThunkFailed = 3

-- | The forms of a pending application, mirroring the
-- @NN_PENDING_APPLY*@ macros in @cbits\/nn_thunk.h@: a function applied
-- to one argument or to two in turn.  A code thunk is told apart by its
-- instruction ('noCode').
pattern PendingApply1Form, PendingApply2Form :: Word8
pattern PendingApply1Form = 1
pattern PendingApply2Form = 2

-- | The form of a cell with nothing to run, made BLACKHOLE to be filled
-- once its value exists, mirroring @NN_PENDING_NONE@ in
-- @cbits\/nn_thunk.h@: no force runs it.
pattern PendingNoneForm :: Word8
pattern PendingNoneForm = 3

-- | Value-kind tags for the C value layout, mirroring @cbits\/nn_thunk.h@.
-- The tag selects which payload a COMPUTED thunk carries.
pattern ValueInt, ValueFloat, ValueBool, ValueNull, ValueStr, ValuePath, ValueList, ValueAttrs, ValueCtxStr, ValueLambda, ValuePrimop, ValuePrimopApp :: Word8
pattern ValueInt = 0
pattern ValueFloat = 1
pattern ValueBool = 2
pattern ValueNull = 3
pattern ValueStr = 4
pattern ValuePath = 5
pattern ValueList = 6
pattern ValueAttrs = 7
pattern ValueCtxStr = 8
pattern ValueLambda = 9
pattern ValuePrimop = 10
pattern ValuePrimopApp = 11

-- | Whether a thunk is being forced right now, so it holds no value yet:
-- the cell's BLACKHOLE state.  An answer about this moment: the state
-- changes when the force finishes or is unwound.  A deferred application
-- is never marked ('mkApplyThunk'), so its answer is 'False' while its
-- force runs, as upstream's printer shows an app value as a thunk then.
thunkUnderEvaluation :: (MonadCData m) => Thunk -> m Bool
thunkUnderEvaluation (Thunk ptr) = (== ThunkBlackhole) <$> cthunkState ptr

-- | Read a COMPUTED thunk's value without forcing.
-- Returns 'Nothing' for PENDING, BLACKHOLE or FAILED thunks.
readThunkValue :: (MonadCData m) => Thunk -> m (Maybe NixValue)
readThunkValue (Thunk ptr) = do
  state <- cthunkState ptr
  if state == ThunkComputed
    then Just <$> readComputed ptr
    else pure Nothing

-- | 'readThunkValue' for a caller that must say what a cell without a value
-- is: the value a COMPUTED cell holds, and otherwise the words upstream's
-- @showType@ gives a value in the same state: "a black hole" for a cell
-- whose force is running, "an error" for one whose force failed (from
-- 2.34.0), "a function application" for a pending application, whose
-- force may be running ('mkApplyThunk'), and "a thunk" for any other
-- pending code.
readThunkValueOrKind :: (MonadCData m) => Thunk -> m (Either Text NixValue)
readThunkValueOrKind (Thunk ptr) =
  cthunkState ptr >>= \case
    ThunkComputed -> Right <$> readComputed ptr
    ThunkBlackhole -> pure (Left "a black hole")
    ThunkFailed -> pure (Left "an error")
    _ {- PENDING -} -> Left . pendingKind <$> readPending ptr
  where
    pendingKind = \case
      PendingCode {} -> "a thunk"
      PendingApply {} -> "a function application"
      PendingApply2 {} -> "a function application"

-- | The value a COMPUTED cell holds, by its value tag: a scalar or a
-- builtin's index read in place, any other value from the C object the
-- cell points to.  Every value lives in C, so a tag outside the
-- @NN_VALUE_*@ constants is corrupt memory.
readComputed :: (MonadCData m) => CThunkPtr -> m NixValue
readComputed ptr = do
  tag <- cthunkValueTag ptr
  case tag of
    ValueInt -> VInt <$> cthunkGetInt ptr
    ValueFloat -> VFloat <$> cthunkGetFloat ptr
    ValueBool -> (\b -> VBool (b /= 0)) <$> cthunkGetBool ptr
    ValueNull -> pure VNull
    ValueStr -> cthunkPayload ptr >>= heldString . castPtr
    ValuePath -> do
      str <- castPtr <$> cthunkPayload ptr
      (`VPathHeld` HeldStr str) <$> cstrText str
    ValueList -> VList . CList . castPtr <$> cthunkPayload ptr
    ValueAttrs -> VAttrs . AttrSet . castPtr <$> cthunkPayload ptr
    ValueCtxStr -> do
      csptr <- castPtr <$> cthunkPayload ptr
      (\(bytes, ctx) -> VStrHeld bytes ctx (HeldCtxStr csptr)) <$> unmarshalStringContext csptr
    ValueLambda -> cthunkPayload ptr >>= unmarshalLambdaValue
    ValuePrimop -> (`VBuiltin` []) <$> (cthunkGetPrimop ptr >>= knownBuiltin)
    ValuePrimopApp -> cthunkPayload ptr >>= readPrimopApp . castPtr
    other -> cdataIO (cInvariantViolated "nn_thunk_value_tag" ("no value has tag " ++ show other))

-- | The builtin at an index a cell holds.
knownBuiltin :: (MonadCData m) => Word32 -> m Builtin
knownBuiltin index = maybe unknown pure (builtinAtIndex index)
  where
    unknown = cdataIO (cInvariantViolated "nn_thunk_get_primop" ("no builtin has index " ++ show index))

-- | A builtin's partial application, read from its C object: an argument
-- taken forced as the value its cell holds, any other as the cell.
readPrimopApp :: (MonadCData m) => CPrimopAppPtr -> m NixValue
readPrimopApp app = do
  builtin <- cprimopAppPrimop app >>= knownBuiltin
  taken <- cprimopAppTaken app
  forced <- cprimopAppForced app
  VBuiltin builtin <$> traverse (argumentAt forced) (take (fromIntegral taken) [0 ..])
  where
    argumentAt forced i = do
      cell <- cprimopAppArg app i
      if testBit forced (fromIntegral i)
        then ArgForced <$> (readThunkValue (Thunk cell) >>= maybe notComputed pure)
        else pure (ArgDeferred (Thunk cell))
    notComputed = cdataIO (cInvariantViolated "nn_primop_app_arg" "an argument taken forced is not COMPUTED")

-- | A Nix value - the result of evaluating an expression.
data NixValue
  = -- | 64-bit signed integer (matching Nix semantics).
    VInt !Int64
  | -- | Floating-point.
    VFloat !Double
  | -- | Boolean.
    VBool !Bool
  | -- | The null value.
    VNull
  | -- | String with dependency context, and where its bytes already are
    -- in C ('VStr' builds and matches one without).  The payload is a
    -- BYTE string, as upstream: @stringLength@/@substring@ index bytes,
    -- regexes match bytes, and @readFile@ carries raw file bytes (so
    -- invalid UTF-8 is representable).  Text enters via 'mkStr' (UTF-8
    -- encode) and leaves through explicit decode at boundaries (attr
    -- names strictly, display lossily via 'bytesToTextLossy').
    VStrHeld !ByteString !StringContext !HeldBytes
  | -- | Path, and where its bytes already are in C ('VPath' builds and
    -- matches one without).
    VPathHeld !Text !HeldBytes
  | -- | List of thunks (lazy elements), backed by C array.
    VList !CList
  | -- | Attribute set: unified lazy/eager representation.
    VAttrs !AttrSet
  | -- | Lambda closure: captures environment, formals, and the code of
    -- the function, the 'Nix.Eval.CBytecode.OpLambda' that made it, which
    -- holds the body, the position the function is written at and its
    -- name.
    VLambda !Env !EvalFormals !LambdaCode
  | -- | Built-in function, with the arguments a partial application has
    -- taken so far, first to last.
    VBuiltin !Builtin ![BuiltinArg]
  deriving (Eq, Show)

-- | A string with dependency context: its bytes and their context.  Built
-- with it, a value's bytes are held in Haskell only, and a cell that
-- stores it takes a copy.
pattern VStr :: ByteString -> StringContext -> NixValue
pattern VStr bytes ctx <- VStrHeld bytes ctx _
  where
    VStr bytes ctx = VStrHeld bytes ctx NotHeld

-- | A path.  Built with it, a path's bytes are held in Haskell only, and
-- a cell that stores it takes a copy.
pattern VPath :: Text -> NixValue
pattern VPath path <- VPathHeld path _
  where
    VPath path = VPathHeld path NotHeld

{-# COMPLETE VInt, VFloat, VBool, VNull, VStr, VPath, VList, VAttrs, VLambda, VBuiltin #-}

-- | Where a string or path value's bytes already are in the C data
-- layer.  A value read from a cell, and a literal's value, carry the C
-- object their bytes are in, and a cell that stores the value points at
-- that object rather than at a copy, as upstream copies a @Value@ with
-- the pointer to its bytes (value.hh at 2.24.9): a string passed from
-- cell to cell takes its bytes once.  A value is built held only where
-- its bytes are read from the object it holds, and the objects never
-- change once made, so a value's bytes stay its object's.
data HeldBytes
  = -- | In Haskell only.
    NotHeld
  | -- | A context-free string's or a path's bytes.
    HeldStr !CStrPtr
  | -- | A string with context, whole.
    HeldCtxStr !CCtxStrPtr

-- | Every two are equal.  The held object is where a value's bytes live,
-- not part of the value, so two values with equal bytes and context are
-- equal wherever their bytes are.
instance Eq HeldBytes where
  _ == _ = True

instance Show HeldBytes where
  showsPrec _ held = showString $ case held of
    NotHeld -> "NotHeld"
    HeldStr _ -> "HeldStr"
    HeldCtxStr _ -> "HeldCtxStr"

-- | The value of a context-free string whose bytes are a C string: a
-- cell's, or a literal's in the code.
heldString :: (MonadCData m) => CStrPtr -> m NixValue
heldString str = (\bytes -> VStrHeld bytes emptyContext (HeldStr str)) <$> cstrBytes str

-- | An argument a builtin has taken: forced, or held as the thunk it
-- arrived as.  A partial application forces none of the arguments it
-- holds.  A primop that forces an argument before anything it does can
-- be observed has it forced once it has every argument, before it runs.
-- One that forces it later, after another argument or only on some
-- paths, has it held, and forces it where upstream does.  An argument
-- that arrives already forced is held forced either way.
data BuiltinArg
  = ArgForced !NixValue
  | ArgDeferred !Thunk
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Attribute sets (C-backed sorted arrays)
-- ---------------------------------------------------------------------------

-- | An attribute set: a C set (@cbits/nn_attrset.h@) whose entries are
-- sorted by symbol id, each an interned name, the position it was
-- defined at and its value's cell, so a lookup is a binary search of
-- each of its layers, top first.
--
-- Two sets are equal when they are one C set, and 'show' gives its
-- address.  Neither reads the set; 'attrSetToMap' reads its entries.
newtype AttrSet = AttrSet {unAttrSet :: CAttrSet}
  deriving (Eq, Show)

-- | An attribute's value and the position it was defined at, as a set
-- holds them.
data AttrEntry = AttrEntry
  { entryPos :: {-# UNPACK #-} !PosIdx,
    entryThunk :: {-# UNPACK #-} !Thunk
  }

-- | The value a set binds to an interned name, found by a binary search
-- of each of its layers, top first, each sorted by symbol.
attrSetLookupSymbol :: (MonadCData m) => Symbol -> AttrSet -> m (Maybe Thunk)
attrSetLookupSymbol sym (AttrSet cset) = fmap Thunk <$> cattrsetLookup cset sym

-- | Whether a set binds an interned name, a name table whose entry is not
-- filled yet among them.
attrSetMemberSymbol :: (MonadCData m) => Symbol -> AttrSet -> m Bool
attrSetMemberSymbol sym (AttrSet cset) = cattrsetMember cset sym

-- | 'attrSetLookupSymbol' for a name given as text, which is interned
-- first, so a name no symbol holds yet takes its place in symbol order.
attrSetLookup :: (MonadCData m) => Text -> AttrSet -> m (Maybe Thunk)
attrSetLookup key attrs = do
  sym <- symbolIntern key
  attrSetLookupSymbol sym attrs

-- | 'attrSetLookupSymbol' with the attribute's position.
attrSetLookupSymbolEntry :: (MonadCData m) => Symbol -> AttrSet -> m (Maybe AttrEntry)
attrSetLookupSymbolEntry sym (AttrSet cset) = fmap (\(pos, ptr) -> AttrEntry pos (Thunk ptr)) <$> cattrsetFind cset sym

-- | 'attrSetLookup' with the attribute's position.
attrSetLookupEntry :: (MonadCData m) => Text -> AttrSet -> m (Maybe AttrEntry)
attrSetLookupEntry key attrs = do
  sym <- symbolIntern key
  attrSetLookupSymbolEntry sym attrs

-- | All keys, as symbol text from C, in the set's order: by interned
-- symbol, not by name ('attrSetFoldM').
attrSetKeys :: (MonadCData m) => AttrSet -> m [Text]
attrSetKeys attrs = reverse <$> attrSetFoldM (\names name _ -> pure (symbolText name : names)) [] attrs

-- | A set's attributes, each its name and its entry, in the set's order
-- ('attrSetFoldM').
attrSetEntries :: (MonadCData m) => AttrSet -> m [(Symbol, AttrEntry)]
attrSetEntries attrs = reverse <$> attrSetFoldM (\entries name entry -> pure ((name, entry) : entries)) [] attrs

-- | Fold an action over a set's attributes, each its name and its entry,
-- first to last by interned symbol, as upstream walks the @Attr@s of a
-- set's @Bindings@, which are sorted by @Symbol@ (@Attr@'s comparison and
-- the @Bindings@ iterators in attr-set.hh), merging its layers' at 2.34.9.
-- It reads a flat set one entry at a time, and a layered one from the
-- entries 'cattrsetWalk' copies out of its layers first, and forces the
-- accumulator at each.
{-# INLINE attrSetFoldM #-}
attrSetFoldM :: (MonadCData m) => (a -> Symbol -> AttrEntry -> m a) -> a -> AttrSet -> m a
attrSetFoldM step initial (AttrSet cset) = cattrsetWalk cset >>= go initial
  where
    go !acc walk =
      cattrsetWalkNext walk >>= \case
        CAttrSetDone -> pure acc
        CAttrSetEntry name pos ptr rest -> step acc name (AttrEntry pos (Thunk ptr)) >>= \next -> go next rest

-- | The first name of a set, in the order 'attrSetFoldM' walks it, that a
-- test holds for, or 'Nothing' if it holds for none.  The walk stops at
-- that name and forces no value.
attrSetFindName :: (MonadCData m) => (Symbol -> Bool) -> AttrSet -> m (Maybe Symbol)
attrSetFindName holds (AttrSet cset) = cattrsetWalk cset >>= go
  where
    go walk =
      cattrsetWalkNext walk >>= \case
        CAttrSetDone -> pure Nothing
        CAttrSetEntry name _ _ rest
          | holds name -> pure (Just name)
          | otherwise -> go rest

-- | Whether an action answers 'True' for every pair of attributes, each a
-- name and its value, that two sets hold at one place in the order
-- 'attrSetFoldM' walks them, asked first to last.  The walk stops at the
-- first pair the action answers 'False' for, so it asks of no pair past
-- it, and answers 'False' where one set ends before the other.
attrSetAllPairs :: (MonadCData m) => ((Symbol, Thunk) -> (Symbol, Thunk) -> m Bool) -> AttrSet -> AttrSet -> m Bool
attrSetAllPairs holds (AttrSet left) (AttrSet right) = do
  leftWalk <- cattrsetWalk left
  rightWalk <- cattrsetWalk right
  go leftWalk rightWalk
  where
    go leftWalk rightWalk = do
      leftStep <- cattrsetWalkNext leftWalk
      rightStep <- cattrsetWalkNext rightWalk
      case (leftStep, rightStep) of
        (CAttrSetEntry leftName _ leftPtr leftRest, CAttrSetEntry rightName _ rightPtr rightRest) -> do
          held <- holds (leftName, Thunk leftPtr) (rightName, Thunk rightPtr)
          if held then go leftRest rightRest else pure False
        (CAttrSetDone, CAttrSetDone) -> pure True
        _ -> pure False

-- | Check key membership without materializing thunks.
attrSetMember :: (MonadCData m) => Text -> AttrSet -> m Bool
attrSetMember key attrs = do
  sym <- symbolIntern key
  attrSetMemberSymbol sym attrs

-- | Check if the attribute set is empty.
attrSetNull :: (MonadCData m) => AttrSet -> m Bool
attrSetNull (AttrSet cset) = (== 0) <$> cattrsetSize cset

-- | Number of attributes.
attrSetSize :: (MonadCData m) => AttrSet -> m Int
attrSetSize (AttrSet cset) = fromIntegral <$> cattrsetSize cset

-- | Full materialization: build a 'Map Text Thunk' from all entries.
-- Walks the set ('attrSetFoldM') and builds a Haskell Map.  Expensive
-- on large sets - avoid on the hot path.
attrSetToMap :: (MonadCData m) => AttrSet -> m (Map Text Thunk)
attrSetToMap = attrSetFoldM (\acc name entry -> pure (Map.insert (symbolText name) (entryThunk entry) acc)) Map.empty

-- | All thunk values (materialized).
attrSetElems :: (MonadCData m) => AttrSet -> m [Thunk]
attrSetElems attrs = Map.elems <$> attrSetToMap attrs

-- | Sorted key-value pairs (materialized).
attrSetToAscList :: (MonadCData m) => AttrSet -> m [(Text, Thunk)]
attrSetToAscList attrs = Map.toAscList <$> attrSetToMap attrs

-- | Sorted names with the entries they are bound to, positions included
-- (materialized).
attrSetToAscEntries :: (MonadCData m) => AttrSet -> m [(Text, AttrEntry)]
attrSetToAscEntries = fmap Map.toAscList . attrSetFoldM (\acc name entry -> pure (Map.insert (symbolText name) entry acc)) Map.empty

-- | A set at a site binding each name of a set to what an action makes
-- of the name and its value, as upstream's @mapAttrs@ builds its result
-- (@prim_mapAttrs@ in primops.cc): the action runs on each attribute in
-- the order the set holds them ('attrSetFoldM'), and the result is sized
-- for the set and binds its names, each defined nowhere in source.  An
-- empty set gives 'emptyAttrSet', as upstream's @allocBindings@ answers
-- a size of 0 with its shared bindings (attr-set.cc).
attrSetMapWithKey :: (MonadCData m) => SetSite -> (Symbol -> Thunk -> m Thunk) -> AttrSet -> m AttrSet
attrSetMapWithKey site f attrs =
  attrSetSize attrs >>= \case
    0 -> pure emptyAttrSet
    size -> do
      mapped <- cattrsetNew site size
      attrSetFoldM (\() name entry -> f name (entryThunk entry) >>= cattrsetInsert mapped name noPos . unThunk) () attrs
      cattrsetFreeze mapped
      pure (AttrSet mapped)

-- | Remove a list of keys, returning a new CAttrSet made at a site.
-- Uses the C-side @nn_attrset_remove_keys@, which scans the keys for
-- each attribute.  Upstream
-- sizes the result for the set it removes from (@prim_removeAttrs@ in
-- primops.cc), so removing from an empty set gives 'emptyAttrSet' and
-- removing every attribute of another gives an empty set of its own.
-- Every key is interned either way, as upstream interns each name
-- whatever the set holds.
attrSetRemoveKeys :: (MonadCData m) => SetSite -> [Text] -> AttrSet -> m AttrSet
attrSetRemoveKeys site keys (AttrSet cset) = do
  syms <- mapM symbolIntern keys
  size <- cattrsetSize cset
  case size of
    0 -> pure emptyAttrSet
    _ -> AttrSet <$> cattrsetRemoveKeys site cset syms

-- | The set with no attributes: a C static ('cattrsetEmpty'), one address
-- for the life of the process, as upstream's @emptyBindings@ is one for
-- its evaluator (@EvalState@'s member in eval.hh at 2.24.9, a static of
-- @Bindings@ in attr-set.hh at 2.36.0).  Every set built with no attributes
-- is this one and is allocated nowhere, as upstream's @allocBindings@
-- answers a size of 0 with @emptyBindings@ (attr-set.cc), except a set
-- upstream sizes before it knows it holds nothing
-- ('attrSetFromSymbolEntriesSizedFor', 'attrSetRemoveKeys').  Upstream's
-- printers enter a set by its bindings, so which empty sets are this one
-- shows where a value is printed.
emptyAttrSet :: AttrSet
emptyAttrSet = AttrSet cattrsetEmpty

-- | Build a CAttrSet at a site from a Haskell 'Map' of attributes defined
-- nowhere in source, as those of a set a builtin makes from scratch are;
-- a builtin that copies attributes keeps their positions with
-- 'attrSetFromSymbolEntries'.  The keys are interned in name order, so a name
-- no symbol holds yet takes its place in every set by name; a builtin
-- that meets new names in an order of its own interns each where
-- upstream's does and builds with 'attrSetFromSymbols'.  An empty map
-- gives 'emptyAttrSet'.
attrSetFromMap :: (MonadCData m) => SetSite -> Map Text Thunk -> m AttrSet
attrSetFromMap site m = AttrSet <$> newFrozenAttrSet site symbolIntern (const noPos) id m

-- | 'attrSetFromMap' over names already interned.
attrSetFromSymbols :: (MonadCData m) => SetSite -> Map Symbol Thunk -> m AttrSet
attrSetFromSymbols site m = AttrSet <$> newFrozenAttrSet site pure (const noPos) id m

-- | 'attrSetFromSymbols' for attributes that keep the positions they were
-- defined at, as an attribute set literal's and a copied attribute's do.
attrSetFromSymbolEntries :: (MonadCData m) => SetSite -> Map Symbol AttrEntry -> m AttrSet
attrSetFromSymbolEntries site m = AttrSet <$> newFrozenAttrSet site pure entryPos entryThunk m

-- | 'attrSetFromSymbolEntries' for a set upstream sizes, before it knows
-- what the set holds, for the given number of attributes, as it sizes a
-- literal for its names (@ExprAttrs::eval@ in eval.cc) and
-- @intersectAttrs@'s result for the smaller of its arguments
-- (@prim_intersectAttrs@ in primops.cc).  Upstream's @allocBindings@ shares
-- its empty set only for a size of 0 (attr-set.cc), so such a set holding
-- nothing is 'emptyAttrSet' when sized for none and an empty set of its own
-- otherwise.  A set holding attributes is made with room for those alone,
-- whatever the size.
attrSetFromSymbolEntriesSizedFor :: (MonadCData m) => SetSite -> Int -> Map Symbol AttrEntry -> m AttrSet
attrSetFromSymbolEntriesSizedFor site size m
  | Map.null m && size > 0 = ownEmptyAttrSet site
  | otherwise = attrSetFromSymbolEntries site m

-- | An empty set at a site that is not 'emptyAttrSet', made with room for
-- one entry: room for none asks @nn_attrset_new@ for its default room,
-- and is what the census counts as a set upstream would share.
ownEmptyAttrSet :: (MonadCData m) => SetSite -> m AttrSet
ownEmptyAttrSet site = do
  cset <- cattrsetNew site 1
  cattrsetFreeze cset
  pure (AttrSet cset)

-- | Insert every entry of a map into a new set at a site, under the
-- symbol, at the position and with the thunk the projections give it,
-- and freeze it; the shared empty set for an empty map.
{-# INLINE newFrozenAttrSet #-}
newFrozenAttrSet :: (MonadCData m) => SetSite -> (k -> m Symbol) -> (a -> PosIdx) -> (a -> Thunk) -> Map k a -> m CAttrSet
newFrozenAttrSet site symbolOf posOf thunkOf m
  | Map.null m = pure cattrsetEmpty
  | otherwise = do
      cset <- cattrsetNew site (Map.size m)
      forM_ (Map.toList m) $ \(key, entry) -> do
        sym <- symbolOf key
        cattrsetInsert cset sym (posOf entry) (unThunk (thunkOf entry))
      cattrsetFreeze cset
      pure cset

-- | Allocate a CAttrSet skeleton with keys only (NULL values), for an
-- environment's name table ('cattrsetFromNames').
-- Used for two-phase construction in @rec {}@ and @let@ (knot-tying):
-- keys are known before thunks, so the CAttrSet is built first, then
-- values are filled via 'fillCAttrSetValues'.  The table is never a
-- value, so its entries carry no position.  A table of no keys is the
-- shared empty set, which 'fillCAttrSetValues' finds no key in.
buildCAttrSetKeys :: (MonadCData m) => [Symbol] -> m FlatCAttrSet
buildCAttrSetKeys = cattrsetFromNames SetScope

-- | Fill values into a pre-allocated CAttrSet (two-phase construction).
-- Looks up each key's index and writes the CThunkPtr at that position.
-- A key the set does not hold has no entry to fill and is skipped.
fillCAttrSetValues :: (MonadCData m) => FlatCAttrSet -> Map Symbol Thunk -> m ()
fillCAttrSetValues cset thunkMap =
  forM_ (Map.toList thunkMap) $ \(sym, Thunk ptr) -> do
    midx <- cattrsetIndex cset sym
    case midx of
      Just idx -> cattrsetSetValue cset idx ptr
      Nothing -> pure ()

-- | Evaluation environment - C-backed scope chain.
--
-- An arena-allocated @nn_env_t@: a word holding its parent and slot
-- count or a header, its slots inline, then, after a header, its parent
-- when it has one and its name table and with-scopes when it has them
-- (@cbits/nn_env.h@).  Haskell holds only the pointer.  Each kind of
-- variable the resolver makes has one lookup:
--
-- * 'envLookupResolved': a single C call, for 'EResolvedVar'
-- * 'envLookup': a walk of the name tables on the parent chain, for 'EVar'
-- * 'envWithScopesRaw': the with-scopes an 'EWithVar' is looked up in,
--   innermost first
--
-- Two envs are equal when they are one C env, and 'show' gives its
-- address.  Neither reads the env.
newtype Env = Env (Ptr NnEnv)
  deriving (Eq, Show)

-- | Empty environment (no variables in scope): a C static, one address
-- for the life of the process.
emptyEnv :: Env
emptyEnv = Env cenvEmpty

-- | An env at a site holding the thunks in its slots, in order, under a
-- parent or none.  It sees its parent's with-scopes.
newEnv :: (MonadCData m) => EnvSite -> Maybe Env -> [Thunk] -> m Env
newEnv site parent thunks = do
  env <- newBlankEnv site parent (length thunks)
  fillSlots env thunks
  pure env

-- | An env at a site of empty slots under a parent or none, for
-- 'tieFrame' to fill.
newBlankEnv :: (MonadCData m) => EnvSite -> Maybe Env -> Int -> m Env
newBlankEnv site parent slotCount =
  Env <$> cenvNew site (fromIntegral slotCount) (parentPtr parent)

-- | An env at a site with no slots whose name table is a set, binding its
-- names, under a parent or none: the root env's builtins, scopedImport's
-- names over them, or the static names of a frame that also has dynamic
-- ones.
newScopeEnv :: (MonadCData m) => EnvSite -> Maybe Env -> AttrSet -> m Env
newScopeEnv site parent (AttrSet cset) =
  Env <$> cenvNewScoped site 0 (parentPtr parent) (castPtr cset) nullPtr 0

-- | The C pointer of a parent, NULL for none.
parentPtr :: Maybe Env -> Ptr NnEnv
parentPtr = maybe nullPtr (\(Env p) -> p)

-- | Look up a resolved variable by level and index: O(level) parent hops
-- in C, then a slot read, in one call.  A level or index outside the env,
-- or a slot a frame has not filled yet, raises
-- 'Nix.Eval.CStatus.CInvariantViolated' ('cenvLookupResolved').
envLookupResolved :: (MonadCData m) => Word32 -> Word32 -> Env -> m Thunk
envLookupResolved level idx (Env envPtr) = Thunk <$> cenvLookupResolved envPtr level idx

-- | Name-based variable lookup for 'EVar': the name's thunk in the first
-- name table on the parent chain, the env's own included, that binds it
-- to a filled entry; an entry not filled yet is passed over as if the
-- table did not bind the name.
-- Positional slots are not searched.  The resolver makes an 'EVar' only
-- of a name a frame's name table or the root env binds, and closure
-- trimming keeps the parent chain of every env an 'EVar' is evaluated in,
-- so the name is found unless the expression was built without the
-- resolver.
envLookup :: (MonadCData m) => Symbol -> Env -> m (Maybe Thunk)
envLookup name (Env envPtr) = walk envPtr
  where
    walk ep = do
      table <- cenvNameTable ep
      found <-
        if table == nullPtr
          then pure Nothing
          else attrSetLookupSymbol name (AttrSet (castPtr table))
      case found of
        Just thunk -> pure (Just thunk)
        Nothing -> cenvParent ep >>= up
    up parent
      | parent == nullPtr = pure Nothing
      | otherwise = walk parent

-- | Push a with-scope whose set is not evaluated yet onto the scope chain
-- (innermost position): the thunk that evaluates to it, tagged lazy
-- (bit 0 set) so that a lookup forces it on first use
-- ('resolveWithScopeAt').  Allocates a copy of the env, with a with-scopes
-- array one longer than the one it sees.
pushLazyWithScope :: (MonadCData m) => Thunk -> Env -> m Env
pushLazyWithScope (Thunk thunkPtr) (Env envPtr) =
  Env <$> cenvPushWith EnvWith envPtr (wordPtrToPtr (ptrToWordPtr (castPtr thunkPtr) .|. lazyWithScopeTag))

-- | @NN_ENV_LAZY_WITH@ of @cbits/nn_env.h@, and must stay in lockstep
-- with it: the bit that marks a with-scope entry as the thunk of a set
-- not yet evaluated, rather than the set.  A thunk cell is word-aligned,
-- so the bit is otherwise zero.
lazyWithScopeTag :: WordPtr
lazyWithScopeTag = 1

-- | The entry at an index of a with-scopes array ('envWithScopesRaw'):
-- 'Left' the thunk of a set not yet evaluated ('pushLazyWithScope'), or
-- 'Right' the set.
withScopeAt :: (MonadCData m) => Ptr (Ptr ()) -> Int -> m (Either Thunk AttrSet)
withScopeAt withArr idx = classify . ptrToWordPtr <$> cdataIO (peekElemOff withArr idx)
  where
    classify word
      | word .&. lazyWithScopeTag /= 0 = Left (Thunk (wordPtrToPtr (word .&. complement lazyWithScopeTag)))
      | otherwise = Right (AttrSet (wordPtrToPtr word))

-- | Replace a lazy with-scope entry with the set its thunk evaluated to,
-- so later lookups read the set directly.  Every env sharing the array
-- would evaluate the thunk to the same set.
resolveWithScopeAt :: (MonadCData m) => Ptr (Ptr ()) -> Int -> AttrSet -> m ()
resolveWithScopeAt withArr idx (AttrSet cset) = cenvResolveWith withArr (fromIntegral idx) (castPtr cset)

-- | The with-scopes an env sees, innermost first, and their count: those
-- of the first env on its parent chain, itself included, that has
-- with-scopes of its own (a with's env, or a trimmed closure's), or none.
envWithScopesRaw :: (MonadCData m) => Env -> m (Ptr (Ptr ()), Word32)
envWithScopesRaw (Env envPtr) = do
  owner <- cenvWithOwner envPtr
  if owner == nullPtr
    then pure (nullPtr, 0)
    else (,) <$> cenvWithScopes owner <*> cenvWithCount owner

-- | Compile an expression to bytecode, answering the index of its code.
-- Appends to the bytecode store; the same expression compiled twice
-- answers two indices running the same code.
compile :: (MonadCData m) => Expr -> m Word32
compile expr = cdataIO (compileExpr expr)

-- | 'compile' for parsed source, whose names are interned first, in the
-- order upstream's parser interns them ('compileParsed').
compileSource :: (MonadCData m) => ParsedSource -> m Word32
compileSource parsed = cdataIO (compileParsed parsed)

-- | Create an unevaluated thunk with a fresh C arena-allocated cell,
-- compiling the Expr to bytecode first.
mkThunk :: (MonadCData m) => Env -> Expr -> m Thunk
mkThunk env thunkExpr = compile thunkExpr >>= mkThunkBc env

-- | Like 'mkThunk' but makes no pending thunk for trivial expressions.
-- Resolved variables reuse the existing thunk from the env (no wrapper).
-- Literals use inline C scalars.
-- Lambdas compile whole to bytecode and produce VLambda directly, with the
-- formals the code holds.
-- Everything else falls back to 'mkThunk'.
cheapThunk :: (MonadCData m) => Env -> Expr -> m Thunk
cheapThunk env (EResolvedVar level idx) = envLookupResolved (fromIntegral level) (fromIntegral idx) env
cheapThunk _ (ELit (NixInt n)) = Thunk <$> cthunkNewComputedInt n
cheapThunk _ (ELit (NixFloat n)) = Thunk <$> cthunkNewComputedFloat n
cheapThunk _ (ELit (NixBool b)) = pure (Thunk (cthunkBool b))
cheapThunk _ (ELit NixNull) = pure (Thunk cthunkNull)
cheapThunk env lambda@(ELambda _ _ _ captureInfo) = do
  closureEnv <- buildCaptureEnv EnvClosure env captureInfo
  code <- compile lambda
  flags <- cbcFlags code
  formalsOff <- cbcArg1 code
  decodeBcFormals (cdataIO . unknownDefaultKind) flags formalsOff >>= \case
    Just formals -> evaluated (VLambda closureEnv formals (LambdaCode code))
    Nothing -> cdataIO (cInvariantViolated "cheapThunk" ("compiling a lambda wrote formals type " ++ show flags))
  where
    unknownDefaultKind kind = cInvariantViolated "cheapThunk" ("compiling a lambda wrote default kind " ++ show kind)
cheapThunk env expr = mkThunk env expr

-- | The env, at a site, that a closure made in an env runs in, by its
-- capture info: 'NoCaptureInfo' keeps the env as it is, 'Captures' makes
-- an env of the captured slots with no parent, and 'CapturesWithScopes'
-- gives that env the with-scopes the env it is made in sees as its own,
-- the same array ('cenvNewScoped').  When that env sees none, the
-- closure's with-variables are all under withs inside it, and its env is
-- the one 'Captures' makes.
buildCaptureEnv :: (MonadCData m) => EnvSite -> Env -> CaptureInfo -> m Env
buildCaptureEnv _ env NoCaptureInfo = pure env
buildCaptureEnv site env (Captures captureList) = captureListEnv site env NoWithScopes captureList
buildCaptureEnv site env (CapturesWithScopes captureList) = captureListEnv site env EnclosingWithScopes captureList

-- | 'buildCaptureEnv' for capture info the bytecode holds: each captured
-- slot is filled as its pair is read from the data buffer.
buildBcCaptureEnv :: (MonadCData m) => EnvSite -> Env -> BcCaptureInfo -> m Env
buildBcCaptureEnv _ env BcNoCaptureInfo = pure env
buildBcCaptureEnv site env (BcCaptures slots) = capturedSlotsEnv site env NoWithScopes slots
buildBcCaptureEnv site env (BcCapturesWithScopes slots) = capturedSlotsEnv site env EnclosingWithScopes slots

-- | The with-scopes the env of a closure's captured slots sees.
data CapturedScopes
  = -- | None ('Captures').
    NoWithScopes
  | -- | Those the env the closure is made in sees ('CapturesWithScopes').
    EnclosingWithScopes

-- | The env of a closure's captured slots, from a list of their pairs.
captureListEnv :: (MonadCData m) => EnvSite -> Env -> CapturedScopes -> [(Int, Int)] -> m Env
captureListEnv site env scopes captureList = do
  thunks <- capturedThunks env captureList
  captured <- newCaptureEnv site env scopes (length thunks)
  fillSlots captured thunks
  pure captured

-- | The env of a closure's captured slots, from their pairs in the data
-- buffer.
capturedSlotsEnv :: (MonadCData m) => EnvSite -> Env -> CapturedScopes -> BcCapturedSlots -> m Env
capturedSlotsEnv site env scopes slots@(BcCapturedSlots count _) = do
  captured@(Env capturedPtr) <- newCaptureEnv site env scopes count
  dest <- cenvSlots capturedPtr
  let fillSlot i level idx = do
        Thunk cell <- envLookupResolved level idx env
        cdataIO (pokeElemOff dest i cell)
        pure (i + 1)
  void (foldBcCapturedSlots fillSlot 0 slots)
  pure captured

-- | An env at a site of empty slots and no parent, for the slots a
-- closure made in an env captures from it, seeing the with-scopes
-- 'buildCaptureEnv' describes.
newCaptureEnv :: (MonadCData m) => EnvSite -> Env -> CapturedScopes -> Int -> m Env
newCaptureEnv site _ NoWithScopes slotCount = newBlankEnv site Nothing slotCount
newCaptureEnv site env EnclosingWithScopes slotCount = do
  (withArr, withCount) <- envWithScopesRaw env
  if withCount == 0
    then newBlankEnv site Nothing slotCount
    else Env <$> cenvNewScoped site (fromIntegral slotCount) nullPtr nullPtr withArr withCount

-- | The thunks a closure captures, read from the env it is made in by
-- their resolved level and index.
capturedThunks :: (MonadCData m) => Env -> [(Int, Int)] -> m [Thunk]
capturedThunks env = mapM (\(lvl, idx) -> envLookupResolved (fromIntegral lvl) (fromIntegral idx) env)

-- | A pending thunk running the code at a bytecode index in an env: a
-- fresh PENDING cell holding the index and the env's C pointer, neither
-- of them on the GHC heap.  Forcing the t'Thunk' runs the code in that
-- env.  The env's slots need not be filled yet: 'tieFrame' builds a
-- recursive frame's env before the thunks that point at it and fills its
-- slots after.
mkThunkBc :: (MonadCData m) => Env -> Word32 -> m Thunk
mkThunkBc (Env envPtr) bcIdx = Thunk <$> cthunkNewBc bcIdx (castPtr envPtr)

-- | A pending thunk applying the function in one cell to the argument in
-- another when it is forced, as upstream's app value does (@mkApp@,
-- value.hh at 2.24.9): a fresh PENDING cell holding the two cells, which
-- live in the env pages, and no env.  Like an app value, which upstream's
-- @forceValue@ never marks (eval-inline.hh at 2.24.9 and 2.36.0), the
-- cell is not blackholed while it is forced: a force that re-enters it
-- applies the function again, and the outer force's value replaces one
-- the re-entry stored.
mkApplyThunk :: (MonadCData m) => Thunk -> Thunk -> m Thunk
mkApplyThunk (Thunk fn) (Thunk arg) = Thunk <$> cthunkNewApply1 fn arg

-- | 'mkApplyThunk' applying the function to a first argument and the
-- result to a second, as upstream's @mapAttrs@ and @zipAttrsWith@ nest
-- two app values.  Its force keeps the function's value for the first
-- argument as soon as the function gives it, before applying it to the
-- second ('keepInnerApplication'), as upstream's inner app value holds
-- its value once forced.
mkApply2Thunk :: (MonadCData m) => Thunk -> Thunk -> Thunk -> m Thunk
mkApply2Thunk (Thunk fn) (Thunk first) (Thunk second) = Thunk <$> cthunkNewApply2 fn first second

-- | What a pending thunk does when it is forced.
data Pending
  = -- | Run the code at a bytecode index in an env ('mkThunkBc').
    PendingCode !Env !Word32
  | -- | Apply the function in a cell to the argument in another
    -- ('mkApplyThunk').
    PendingApply !Thunk !Thunk
  | -- | Apply the function to the first argument and the result to the
    -- second ('mkApply2Thunk').
    PendingApply2 !Thunk !Thunk !Thunk

-- | What a PENDING or BLACKHOLE thunk does, as 'mkThunkBc' or
-- 'mkApplyThunk' and 'mkApply2Thunk' stored it.  Its instruction is read
-- first, so a code thunk, nearly every thunk forced, takes two reads:
-- its instruction and its env.
readPending :: (MonadCData m) => CThunkPtr -> m Pending
readPending ptr =
  cthunkGetBcIdx ptr >>= \case
    bcIdx
      | bcIdx /= noCode -> (\env -> PendingCode (Env (castPtr env)) bcIdx) <$> cthunkPayload ptr
      | otherwise ->
          cthunkPendingForm ptr >>= \case
            PendingApply1Form -> PendingApply <$> cell 0 <*> cell 1
            PendingApply2Form -> PendingApply2 <$> cell 0 <*> cell 1 <*> cell 2
            other -> cdataIO (cInvariantViolated "nn_thunk_pending_form" ("no pending application has form " ++ show other))
  where
    cell i = Thunk <$> cthunkApplyCell ptr i

-- | The cell a binding, a list element, a call's argument or a with's
-- scope holds for the code at a bytecode index in an env, as upstream's
-- @maybeThunk@ makes it (eval.cc).  A variable is its own cell, found by its
-- slot or, when the resolver left it to a name table, by its name
-- ('envLookup'), so the binding and the variable are one value, as @==@
-- shows of a function.  A constant is a cell of its value.  Anything else is
-- a pending thunk ('mkThunkBc'): a variable only a with supplies among them,
-- since upstream looks in no with until the variable is forced
-- (@EvalState::lookupVar@ in eval.cc), and a name no table binds, which
-- fails when the thunk is forced.
--
-- Every slot and name table the variable is read from must be filled: a
-- frame that is being tied makes its values with 'frameThunkBc'.
cheapThunkBc :: (MonadCData m) => Env -> Word32 -> m Thunk
cheapThunkBc = maybeThunkBc OwnSlotsFilled

-- | 'cheapThunkBc' for a value made in a frame that is being tied
-- ('tieFrame'), whose own slots are not filled yet: a variable naming one
-- of them is a thunk of its own, as upstream's @maybeThunk@ makes it for
-- a slot it has not filled (@ExprVar::maybeThunk@ in eval.cc).  The frame's
-- shares then give it the slot's cell where upstream's would have it
-- ('Nix.Eval.Compile.siblingShares').
frameThunkBc :: (MonadCData m) => Env -> Word32 -> m Thunk
frameThunkBc = maybeThunkBc OwnSlotsEmpty

-- | Whether the env a value is made in has filled its own slots: every
-- env has once it is built, but a frame that is being tied has not.
data OwnSlots = OwnSlotsFilled | OwnSlotsEmpty

-- | 'cheapThunkBc' and 'frameThunkBc', by whether the env's own slots
-- are filled.
maybeThunkBc :: (MonadCData m) => OwnSlots -> Env -> Word32 -> m Thunk
maybeThunkBc ownSlots env bcIdx =
  cbcOpcode bcIdx >>= \case
    OpResolvedVar ->
      cbcArg1 bcIdx >>= \case
        0 | OwnSlotsEmpty <- ownSlots -> mkThunkBc env bcIdx
        level -> cbcArg2 bcIdx >>= \idx -> envLookupResolved level idx env
    OpVar -> cbcArg1 bcIdx >>= \sym -> envLookup (Symbol sym) env >>= maybe (mkThunkBc env bcIdx) pure
    OpLitInt -> do
      w64 <- literalWord64 bcIdx
      Thunk <$> cthunkNewComputedInt (fromIntegral w64)
    OpLitFloat -> do
      w64 <- literalWord64 bcIdx
      Thunk <$> cthunkNewComputedFloat (castWord64ToDouble w64)
    OpLitBool -> do
      flag <- cbcShortArg bcIdx
      pure (Thunk (cthunkBool (flag /= 0)))
    OpLitNull -> pure (Thunk cthunkNull)
    OpLitStr -> Thunk <$> (cbcArg1 bcIdx >>= cbcString >>= cthunkNewComputedStr)
    OpLitPath ->
      constantPathValue bcIdx >>= \case
        Just resolved -> Thunk <$> cthunkNewComputedPath resolved
        Nothing -> mkThunkBc env bcIdx
    OpList -> do
      empty <- emptyBcList bcIdx
      if empty
        then pure emptyListThunk
        else mkThunkBc env bcIdx
    _ -> mkThunkBc env bcIdx

-- | The one cell every empty list literal evaluates to, as upstream's
-- @vEmptyList@ is one value: a C static, like the @null@ cell, so it is
-- the same in every arena window.
emptyListThunk :: Thunk
emptyListThunk = Thunk cthunkEmptyList

-- | The 64 bits of an integer or float literal, split across the
-- instruction's two 32-bit arguments, low word first.
literalWord64 :: (MonadCData m) => Word32 -> m Word64
literalWord64 bcIdx = do
  lo <- cbcArg1 bcIdx
  hi <- cbcArg2 bcIdx
  pure (fromIntegral lo .|. (fromIntegral hi `shiftL` 32))

-- | The bytes of a path literal's value, when producing it is not work:
-- the literal's own in the code when they are already canonical, as they
-- are for any path written canonically, and a copy of the canonical form
-- otherwise.
--
-- Parsing resolves every relative path literal against the file's directory
-- ('Nix.Expr.Resolve.resolveRelativePaths'), so what reaches here is already
-- absolute and only wants the lexical canonicalisation every path value
-- carries.  The exception is a home-relative literal, which parsing leaves
-- alone: expanding it reads @HOME@, and that is an effect this cannot run.
constantPathValue :: (MonadCData m) => Word32 -> m (Maybe CStrPtr)
constantPathValue bcIdx = do
  code <- cbcArg1 bcIdx >>= cbcString
  text <- cstrText code
  let canonical = canonPathValue text
      held = if canonical == text then HeldStr code else NotHeld
  if T.isPrefixOf "~/" text
    then pure Nothing
    else Just <$> pathCell canonical held

-- | Whether a list expression has no elements, and so is the same empty list
-- however many times it is written.  Upstream hands back one shared
-- @vEmptyList@ for this rather than a thunk; here it is 'emptyListThunk'.
emptyBcList :: (MonadCData m) => Word32 -> m Bool
emptyBcList bcIdx = do
  (count, _) <- cbcCountedPayload bcIdx =<< cbcArg1 bcIdx
  pure (count == 0)

-- | Wrap an already-computed value as a thunk.
-- Ints, floats and a builtin with no argument taken are inline in a new
-- cell; booleans and null are the shared static cells, as upstream hands
-- out one @vTrue@, @vFalse@ and @vNull@ (eval.cc at 2.24.9,
-- @EvalState::getBool@).  Every other value is a new cell pointing at its
-- C object, a string or a path over the bytes it holds or a copy of
-- them, and a partial application over a new object holding the cells
-- of its arguments.
evaluated :: (MonadCData m) => NixValue -> m Thunk
evaluated val =
  Thunk <$> case val of
    VInt n -> cthunkNewComputedInt n
    VFloat d -> cthunkNewComputedFloat d
    VBool b -> pure (cthunkBool b)
    VNull -> pure cthunkNull
    VAttrs (AttrSet cset) -> cthunkNewComputedAttrs (castPtr cset)
    VPathHeld p held -> pathCell p held >>= cthunkNewComputedPath
    VStrHeld t ctx held ->
      stringCell t ctx held >>= \case
        StrCell str -> cthunkNewComputedStr str
        CtxStrCell csptr -> cthunkNewComputedCtxStr (castPtr csptr)
    VList (CList clistPtr) -> cthunkNewComputedList (castPtr clistPtr)
    VLambda (Env envPtr) formals code -> marshalLambda envPtr formals code >>= cthunkNewComputedLambda
    VBuiltin builtin args ->
      primopCell builtin args >>= \case
        PrimopCell primop -> cthunkNewComputedPrimop primop
        PrimopAppCell app -> cthunkNewComputedPrimopApp (castPtr app)

-- | What a cell holding a builtin value holds.
data PrimopCell
  = -- | A builtin with no argument taken: its index, inline.
    PrimopCell !Word32
  | -- | A partial application.
    PrimopAppCell !CPrimopAppPtr

-- | The C form of a builtin value: its index, or a partial application
-- holding the cells of the arguments it has taken, an argument taken
-- forced in a new cell for its value and any other as the cell it is.
primopCell :: (MonadCData m) => Builtin -> [BuiltinArg] -> m PrimopCell
primopCell builtin [] = pure (PrimopCell (builtinIndex builtin))
primopCell builtin args = do
  cells <- traverse argumentCell args
  PrimopAppCell <$> cprimopAppNew (builtinIndex builtin) forced cells
  where
    argumentCell (ArgForced val) = unThunk <$> evaluated val
    argumentCell (ArgDeferred (Thunk cell)) = pure cell
    forced = foldl' (.|.) 0 [bit i | (i, ArgForced _) <- zip [0 ..] args]

-- | The C object a cell holding a string value points at.
data StringCell
  = -- | A context-free string's bytes.
    StrCell !CStrPtr
  | -- | A string with context.
    CtxStrCell !CCtxStrPtr

-- | The C object for a cell holding a string: the one its bytes are held
-- in, or a new one made from them.  A string with context held whole is
-- reused only while it still has context, and a context-free one only
-- while it is context-free, which is how a cell read gives them.
stringCell :: (MonadCData m) => ByteString -> StringContext -> HeldBytes -> m StringCell
stringCell bytes ctx held
  | ctx == emptyContext = StrCell <$> heldOr (cstrNew bytes) held
  | otherwise = case held of
      HeldCtxStr csptr -> pure (CtxStrCell csptr)
      _ -> CtxStrCell <$> marshalStringContext bytes ctx
  where
    heldOr _ (HeldStr str) = pure str
    heldOr make _ = make

-- | The C string for a cell holding a path: the one its bytes are held
-- in, or a copy of its text's bytes.
pathCell :: (MonadCData m) => Text -> HeldBytes -> m CStrPtr
pathCell _ (HeldStr str) = pure str
pathCell path _ = cstrFromText path

-- | Marshal Env + EvalFormals + the function's code to a C nn_lambda_t,
-- which holds each name as the symbol the formals hold.
marshalLambda :: (MonadCData m) => Ptr NnEnv -> EvalFormals -> LambdaCode -> m (Ptr ())
marshalLambda envPtr formals code = case formals of
  EFName (Symbol nameSym) -> do
    lam <- clambdaNew envPtr code FormalsName nameSym 0 0
    pure (castPtr lam)
  EFSet entries allowExtra -> do
    let count = fromIntegral (length entries) :: Word32
        extraFlag = if allowExtra then 1 else 0 :: Word8
    lam <- clambdaNew envPtr code FormalsSet invalidSymbolId extraFlag count
    fillEntries lam 0 entries
    pure (castPtr lam)
  EFNamedSet (Symbol nameSym) entries allowExtra -> do
    let count = fromIntegral (length entries) :: Word32
        extraFlag = if allowExtra then 1 else 0 :: Word8
    lam <- clambdaNew envPtr code FormalsNamedSet nameSym extraFlag count
    fillEntries lam 0 entries
    pure (castPtr lam)
  where
    fillEntries _ _ [] = pure ()
    fillEntries lam !idx (EvalFormal (Symbol nameSym) def : rest) = do
      let (kind, defaultCode) = formalDefaultWords def
      clambdaSetEntry lam idx nameSym kind defaultCode
      fillEntries lam (idx + 1) rest

-- | Read a C nn_lambda_t back into VLambda.
-- Reconstructs Env (newtype wrap), EvalFormals (each name the symbol the
-- closure holds), the function's code.
unmarshalLambdaValue :: (MonadCData m) => Ptr () -> m NixValue
unmarshalLambdaValue rawPtr = do
  let lamPtr = castPtr rawPtr
  envPtr <- clambdaEnv lamPtr
  code <- clambdaCode lamPtr
  formalsType <- clambdaFormalsType lamPtr
  formals <- case formalsType of
    FormalsName -> EFName . Symbol <$> clambdaNameSym lamPtr
    FormalsSet -> do
      count <- clambdaFormalCount lamPtr
      extra <- clambdaAllowExtra lamPtr
      entries <- readLambdaEntries lamPtr count
      pure (EFSet entries (extra /= 0))
    FormalsNamedSet -> do
      nameSym <- clambdaNameSym lamPtr
      count <- clambdaFormalCount lamPtr
      extra <- clambdaAllowExtra lamPtr
      entries <- readLambdaEntries lamPtr count
      pure (EFNamedSet (Symbol nameSym) entries (extra /= 0))
    other -> cdataIO (cInvariantViolated "nn_lambda_formals_type" ("no lambda has formals type " ++ show other))
  pure (VLambda (Env envPtr) formals code)
  where
    -- Zero-formal set patterns ({}:, { ... }:) store count 0 and a NULL
    -- entries array; count - 1 would underflow Word32.
    readLambdaEntries lamPtr count
      | count == 0 = pure []
      | otherwise = mapM (readOneEntry lamPtr) [0 .. count - 1]
    readOneEntry lamPtr idx = do
      nameSym <- clambdaEntryName lamPtr idx
      kind <- clambdaEntryHasDefault lamPtr idx
      code <- clambdaEntryDefault lamPtr idx
      case formalDefaultFromWords kind code of
        Just def -> pure (EvalFormal (Symbol nameSym) def)
        Nothing -> cdataIO (cInvariantViolated "nn_lambda_entry_kind" ("no formal has default kind " ++ show kind))

-- | Marshal payload bytes + StringContext to a C nn_ctxstr_t, each a
-- string's bytes: the payload as it is, and the StorePath and output-name
-- fields as their text's UTF-8.
marshalStringContext :: (MonadCData m) => ByteString -> StringContext -> m CCtxStrPtr
marshalStringContext textVal (StringContext ctxSet) = do
  text <- cstrNew textVal
  let elems = Set.toAscList ctxSet
      count = fromIntegral (length elems) :: Word32
  ptr <- cctxstrNew text count
  fillElems ptr 0 elems
  pure ptr
  where
    fillElems _ _ [] = pure ()
    fillElems ptr !idx (e : es) = do
      marshalElem ptr idx e
      fillElems ptr (idx + 1) es
    marshalElem eptr eidx (SCPlain (StorePath h n)) = do
      hash <- cstrFromText h
      name <- cstrFromText n
      cctxstrSetPlain eptr eidx hash name
    marshalElem eptr eidx (SCDrvOutput (StorePath h n) out) = do
      hash <- cstrFromText h
      name <- cstrFromText n
      output <- cstrFromText out
      cctxstrSetDrvOutput eptr eidx hash name output
    marshalElem eptr eidx (SCAllOutputs (StorePath h n)) = do
      hash <- cstrFromText h
      name <- cstrFromText n
      cctxstrSetAllOutputs eptr eidx hash name

-- | Unmarshal a C nn_ctxstr_t back to (payload bytes, StringContext).
unmarshalStringContext :: (MonadCData m) => CCtxStrPtr -> m (ByteString, StringContext)
unmarshalStringContext ptr = do
  textVal <- cctxstrText ptr >>= cstrBytes
  count <- cctxstrCtxCount ptr
  -- count - 1 underflows Word32 at 0 (defensive: marshal sites store
  -- only non-empty contexts).
  elems <-
    if count == 0
      then pure []
      else mapM (readElem ptr) [0 .. count - 1]
  pure (textVal, StringContext (Set.fromList elems))
  where
    readElem cptr idx =
      cctxstrElemTag cptr idx >>= \case
        ScePlain -> SCPlain <$> storePathAt cptr idx
        SceDrvOutput -> SCDrvOutput <$> storePathAt cptr idx <*> (cctxstrElemOutput cptr idx >>= cstrText)
        SceAllOutputs -> SCAllOutputs <$> storePathAt cptr idx
        other -> cdataIO (cInvariantViolated "nn_ctxstr_elem_tag" ("no string context element has tag " ++ show other))
    -- Raw construction (Nix.Store.Path.Internal): provenance-safe -
    -- these strings were made from a validated StorePath's own fields
    -- by marshalStringContext, so this is a round-trip, not a parse
    -- boundary.
    storePathAt cptr idx =
      StorePath
        <$> (cctxstrElemHash cptr idx >>= cstrText)
        <*> (cctxstrElemName cptr idx >>= cstrText)

-- | Tie a frame whose slots hold thunks that may point back at it: the
-- env of @slotCount@ empty slots under the parent, at the site given, is
-- allocated first, the thunks are made against it, and the slots are
-- filled last, as upstream allocates @env2@ before it fills the values
-- (@ExprLet::eval@, @ExprAttrs::eval@ and @EvalState::callFunction@,
-- eval.cc at 2.24.9).
-- @mkThunks@ answers one thunk per slot, in slot order, and must not
-- read the frame's own slots, which are not all filled until this
-- returns ('mkThunkBc' does not; 'envLookupResolved' refuses an unfilled
-- one).  Nothing is evaluated in the frame before then, which a with's
-- env relies on when it copies the slots of the env it is made in
-- ('pushLazyWithScope').  Answers the env and those thunks.
tieFrame :: (MonadCData m) => EnvSite -> Maybe Env -> Int -> (Env -> m [Thunk]) -> m (Env, [Thunk])
tieFrame site parent slotCount mkThunks = do
  env <- newBlankEnv site parent slotCount
  thunks <- mkThunks env
  fillSlots env (take slotCount thunks)
  pure (env, thunks)

-- | Give a slot of a frame 'tieFrame' has filled, and nothing has been
-- evaluated in, the cell another slot holds: the first slot's binding is
-- a variable naming the second, whose cell it shares.  Both slots are read
-- from bytecode, so one past the frame's slots, which only corrupt
-- bytecode holds, is handed to @pastFrame@ and nothing is written.
shareSlot :: (MonadCData m) => (Word32 -> m ()) -> Env -> Word32 -> Word32 -> m ()
shareSlot pastFrame (Env envPtr) slot target = cenvSlotCount envPtr >>= share
  where
    share slotCount
      | slot >= slotCount = pastFrame slot
      | target >= slotCount = pastFrame target
      | otherwise = do
          slots <- cenvSlots envPtr
          cdataIO (peekElemOff slots (fromIntegral target) >>= pokeElemOff slots (fromIntegral slot))

-- | The cells in an env's slots, the count given from slot 0.
envSlotCells :: (MonadCData m) => Env -> Int -> m [Thunk]
envSlotCells (Env envPtr) count = do
  slots <- cenvSlots envPtr
  cdataIO (map Thunk <$> peekArray count slots)

-- | Write thunks into an env's slots, first to last from slot 0.  There
-- are no more thunks than slots.
fillSlots :: (MonadCData m) => Env -> [Thunk] -> m ()
fillSlots (Env envPtr) thunks = do
  slots <- cenvSlots envPtr
  cdataIO (zipWithM_ (\i thunk -> pokeElemOff slots i (unThunk thunk)) [0 ..] thunks)

-- | A value's type as an error message names it: upstream's @showType@ on
-- a value (eval.cc at 2.24.9, the same in 2.33.2), which every type error
-- there uses.  It names a primop and the string context the type alone
-- does not show.  Upstream's other cases (a thunk, a black hole, a
-- function application, an external value) have no 'NixValue': a value
-- here is always forced, and there are no plugins.  A cell that holds no
-- value is named by 'readThunkValueOrKind'.
typeName :: NixValue -> Text
typeName val = case val of
  VInt _ -> "an integer"
  VFloat _ -> "a float"
  VBool _ -> "a Boolean"
  VNull -> "null"
  VStr _ ctx
    | ctx == emptyContext -> "a string"
    | otherwise -> "a string with context"
  VPath _ -> "a path"
  VList _ -> "a list"
  VAttrs _ -> "a set"
  VLambda {} -> "a function"
  VBuiltin builtin [] -> "the built-in function '" <> builtinName builtin <> "'"
  VBuiltin builtin _ -> "the partially applied built-in function '" <> builtinName builtin <> "'"

-- | @builtins.typeOf@: the name of upstream's @ValueType@, the
-- classification its type checks compare (a lambda and a primop are both
-- @nFunction@).
typeOfValue :: NixValue -> Text
typeOfValue val = case val of
  VInt _ -> "int"
  VFloat _ -> "float"
  VBool _ -> "bool"
  VNull -> "null"
  VStr _ _ -> "string"
  VPath _ -> "path"
  VList _ -> "list"
  VAttrs _ -> "set"
  VLambda {} -> "lambda"
  VBuiltin _ _ -> "lambda"

-- ---------------------------------------------------------------------------
-- Evaluation monad
-- ---------------------------------------------------------------------------

-- | Upstream's @warn@ from its own code rather than an expression, which
-- its logger prefixes @warning:@ and logs at its warning level
-- (@Logger::warn@ in logging.cc).
warnMessage :: (MonadEval m) => Text -> m ()
warnMessage = warnMessageBytes . TE.encodeUtf8

-- | Run a program as 'foldProgramOutput' does, its output held whole.
runProgram :: (MonadEval m) => ProgramRun -> m (ProgramResult ByteString)
runProgram run = do
  result <- foldProgramOutput run [] (flip (:))
  pure result {resultOutput = BS.concat (reverse (resultOutput result))}

-- | 'warnMessage' of a message that is bytes, as one quoting source is.
warnMessageBytes :: (MonadEval m) => ByteString -> m ()
warnMessageBytes = logMessageAt LevelWarn . ("warning: " <>)

-- | A file to import that has been found, its paths as path values.
data FoundFile = FoundFile
  { -- | What the import calls it: its positions have this name, and its
    -- relative paths start at this one's directory.
    foundNamed :: !Text,
    -- | The path it is read at.
    foundAt :: !Text
  }
  deriving (Eq, Show)

-- | What is asked of a path that may not be there.  @builtins.pathExists@
-- asks one of the first two, by its argument's spelling.
data PathExistence
  = -- | Whether an entry is there: the ancestors are resolved and the
    -- final component is checked in place, so a symlink exists whatever
    -- it points at (upstream's @SymlinkResolution::Ancestors@).
    ExistsAsEntry
  | -- | Whether a directory is there, asked by a string ending in @/@ or
    -- @/.@: every symlink is followed, the final one included
    -- (@SymlinkResolution::Full@), and a file answers false.
    ExistsAsDirectory
  | -- | Whether an entry is there, asked of the path as it is: a symlink
    -- above it is refused, as 'getFileType' refuses it.  So, in pure
    -- evaluation, is a path below an object the store does not hold,
    -- which is asked only where nothing is at the path.
    ExistsInPlace
  deriving (Eq, Show)

-- | A program a builtin runs ('foldProgramOutput').
data ProgramRun = ProgramRun
  { -- | The program, found on the search path as a shell finds one.
    runName :: !Text,
    runArguments :: ![Text],
    -- | The variables of this process's environment the program does not
    -- inherit.
    runWithout :: ![Text],
    -- | The variables the program is given, each with its value, in place
    -- of any this process's environment holds.
    runWith :: ![(Text, Text)],
    -- | What the program reads on its standard input.
    runInput :: !InputStream,
    -- | Where the program writes its standard error.
    runErrors :: !ErrorStream
  }
  deriving (Eq, Show)

-- | What a program a builtin runs reads on its standard input, as a
-- t'ProgramRun' says.
data InputStream
  = -- | The bytes given, written as the program reads them.
    WrittenInput !ByteString
  | -- | This process's own standard input, as upstream leaves a program
    -- it runs.
    InheritedInput
  deriving (Eq, Show)

-- | The environment a program a builtin runs is given, from this
-- process's: without the variables the run leaves out, and with those it
-- sets in place of any of the same name.  Where the host takes a
-- variable's name without regard to case, as Windows does, so are the
-- names compared, so no spelling of a name the run leaves out reaches
-- the program.
programEnvironment :: Host -> [(String, String)] -> ProgramRun -> [(String, String)]
programEnvironment host inherited run =
  [binding | binding@(name, _) <- inherited, key name `notElem` without] ++ given
  where
    given = [(T.unpack name, T.unpack value) | (name, value) <- runWith run]
    without = map (key . T.unpack) (runWithout run) ++ map (key . fst) given
    key = case host of
      WindowsHost -> map toUpper
      PosixHost -> id

-- | Where a program a builtin runs writes its standard error, as a
-- t'ProgramRun' says.
data ErrorStream
  = -- | Into what the run answers ('resultErrors').
    CapturedErrors
  | -- | To this process's own standard error, as upstream leaves a
    -- program it runs, so what the program reports reaches whoever runs
    -- the evaluation; what the run answers holds none of it.
    InheritedErrors
  deriving (Eq, Show)

-- | How a program a builtin ran ended ('foldProgramOutput'), with what
-- its standard output was taken in as.
data ProgramResult output = ProgramResult
  { -- | Its exit status, 0 for success.
    resultStatus :: !Int,
    -- | What it wrote on its standard output, as it was taken in.
    resultOutput :: !output,
    -- | What it wrote on its standard error.
    resultErrors :: !ByteString
  }
  deriving (Eq, Show)

-- | Effect class for Nix evaluation.  Core logic is polymorphic in @m@
-- so the same evaluator composes into t'PureEval' for tests or @IO@ for
-- real file-system access (e.g. @import@, @readFile@).  Every evaluator
-- runs the C data layer's actions in sequence with its own
-- ('MonadCData').
class (MonadCData m) => MonadEval m where
  -- | Raise an evaluation error (type error, missing attribute, IO
  -- failure).  NOT caught by @builtins.tryEval@: upstream Nix catches only
  -- ThrownError\/AssertionError there, and every other EvalError escapes.
  throwEvalError :: Text -> m a

  -- | Raise an error that is not the expression's own, which
  -- @builtins.tryEval@ does not catch, that ends the command with this exit
  -- status: a file that is not there, source that does not parse, a path
  -- the policy forbids, or a build the evaluation started and that failed,
  -- whose status it is.
  throwOutsideError :: Int -> Text -> m a

  -- | Raise the refusal of a build that evaluation needs, which
  -- @builtins.tryEval@ does not catch.  The default is for an evaluator
  -- with no store, which never needs a build.
  throwImportRefusal :: Text -> m a
  throwImportRefusal = throwEvalError

  -- | Where the failure an action raises comes from.  The default is for an
  -- evaluator that reaches nothing outside the expression.
  failureOrigin :: m Void -> m FailureOrigin
  failureOrigin _ = pure FromExpression

  -- | Raise a catchable error - @builtins.throw@, a failed @assert@, and a
  -- search path lookup that matches no entry.  These are the only errors
  -- 'catchEvalError' (tryEval) recovers from.
  throwCatchableError :: Text -> m a

  -- | Abort evaluation (uncatchable by tryEval, matching real Nix).
  abortEvaluation :: Text -> m a

  -- | 'abortEvaluation' of infinite recursion that names the cell it was
  -- found forcing again while the cell's own force ran, as a failure kept
  -- of it is raised again ('raiseKeptFailure'), so an evaluator whose
  -- force marks where such a recursion starts marks it at that cell's
  -- force.  The default raises it as 'abortEvaluation' does, for an
  -- evaluator whose forces mark nothing.
  abortReentered :: CThunkPtr -> Text -> m a
  abortReentered _ = abortEvaluation

  -- | tryEval semantics: recover from a 'throwCatchableError'
  -- (throw, assert, a search path miss); eval errors and aborts propagate.
  catchEvalError :: m a -> m (Either Text a)

  -- | Run the action; when it fails with ANY evaluation failure
  -- (catchable throw, eval error, or abort), run the cleanup and let
  -- the failure propagate unchanged.  The error half of a bracket -
  -- success runs no cleanup - for builtins that hold external state
  -- (a scratch directory) across throwing calls.  'catchEvalError'
  -- cannot express this: it recovers only catchable throws, and a
  -- failed fetch is an eval error.
  onEvalError :: m a -> m () -> m a

  -- | @addEvaluatedTrace onFailedLine line action@ runs the action; a
  -- failure escaping it (a throw, an eval error or an abort) runs @line@
  -- for a line of context and gains that line outside the lines it
  -- already carries, as upstream's @Error::addTrace@ adds one where a
  -- @catch@ rethrows.  Nothing else about the failure changes: its message
  -- stays the same, and a throw stays catchable by @builtins.tryEval@.  The
  -- line is made only on failure.  When making it fails, the action's
  -- failure still escapes, and gains @onFailedLine@ of that failure's
  -- message as its line instead, as upstream rethrows the error it caught
  -- whatever evaluating its context does (@prim_addErrorContext@ in
  -- primops.cc at 2.36.0).
  addEvaluatedTrace :: (Text -> Text) -> m Text -> m a -> m a

  -- | 'addEvaluatedTrace' with a line that is already made, which cannot
  -- fail.  An evaluator may add it at less cost, since nothing is run to
  -- make it.
  addErrorTrace :: Text -> m a -> m a
  addErrorTrace line = addEvaluatedTrace (const line) (pure line)

  -- | @handleEvalFailure handler action@ runs the action; a failure
  -- escaping it (a throw, an eval error or an abort) runs the handler in
  -- the action's place, given the action that raises that failure again
  -- as it was, as a C++ @catch (Error &)@ holds the error it may rethrow.
  -- That action never returns, so its result has any type the handler
  -- needs, @m 'Data.Void.Void'@ for one that keeps it to raise later.
  -- For a builtin whose upstream primop catches an error to look at what
  -- failed before it rethrows, or to go on without it.
  handleEvalFailure :: ((forall b. m b) -> m a) -> m a -> m a

  -- | @addThrownTrace line action@ runs the action; a failure of the kind
  -- 'catchEvalError' recovers from gains the line outside the lines it
  -- carries, and a failure of any other kind escapes as it was.  It is a
  -- C++ @catch (AssertionError &)@ that adds a trace and rethrows:
  -- upstream's @ThrownError@ derives from @AssertionError@
  -- (eval-error.hh), and @builtins.tryEval@ catches that class.
  addThrownTrace :: Text -> m a -> m a

  -- | Run an action one frame of call depth deeper, an application or a
  -- step of a walk over a value ("Nix.Eval.CallDepth" lists what takes
  -- one), or refuse it with upstream's "stack overflow; max-call-depth
  -- exceeded" when the frames already active exceed the ceiling
  -- ('Nix.Eval.CallDepth.enterCallFrame' is the rule).  The refusal is no
  -- throw, so @builtins.tryEval@ does not catch it, and the ceiling is the
  -- session's, so it is raised as 'throwOutsideError' raises an error.
  -- The frame ends with the action, on failure too, so an error
  -- unwinding through a tryEval leaves the count that tryEval was entered
  -- at.
  withCallFrame :: m a -> m a

  -- | Whether something is at the path; the query says which links are
  -- followed.  A path the policy refuses is absent.
  doesPathExist :: PathExistence -> Text -> m Bool

  -- | The path a search path entry's path names, as upstream's
  -- @resolveLookupPathPath@ resolves it before it looks below the entry
  -- (eval.cc), or 'Nothing' when it names nothing.  A path is made
  -- absolute against the working directory and looked for with every
  -- symlink followed; one that is not there is warned of as
  -- @Nix search path entry '\<path\>' does not exist, ignoring@.  An
  -- entry upstream downloads, a @channel:@ name or a URL, is downloaded
  -- and unpacked into the store first, and one whose download fails is
  -- warned of as
  -- @Nix search path entry '\<path\>' cannot be downloaded, ignoring@
  -- before it is looked for as a path.  A @flake:@ entry is the flake its
  -- reference names in the flake registries, fetched into the store, or a
  -- refusal ("Nix.Flake.Registry").  The answer is kept by the entry's
  -- bytes, so an evaluation resolves each entry, and warns of it, once, as
  -- upstream 2.24.14, 2.34.9, 2.35.6 and 2.36.0 do, where 2.24.9 keeps no
  -- answer for one that is not there.  An entry the policy refuses is
  -- refused, there or not, as upstream's @checkAccess@ refuses it.  Pure
  -- evaluators take every entry as it is.
  resolveSearchPathEntry :: ByteString -> m (Maybe ByteString)

  -- | What a search path lookup finds at a candidate below an entry's
  -- root: the candidate with every symlink followed, as upstream's
  -- @findFile@ resolves it (eval.cc from 2.34.9), or 'Nothing' when
  -- nothing is there.  A candidate the policy refuses is refused, there or
  -- not, naming the path it resolves to, as upstream's @checkAccess@
  -- refuses it there, so the refusal tells nothing of what is there.  Pure
  -- evaluators find nothing.
  searchPathCandidate :: Text -> m (Maybe Text)

  -- | List a directory for a tree walk, returning @(name, fileType)@
  -- pairs, each typed by an lstat of the entry as upstream's walks type
  -- an entry they visit (@callPathFilter@ in primops.cc, @dumpPath@ in
  -- archive.cc).  @fileType@ is one of @"regular"@, @"directory"@,
  -- @"symlink"@ or @"unknown"@, and 'Nothing' for an entry whose lstat is
  -- refused with @EACCES@ or @EPERM@, which fails where the walk reads its
  -- type.
  listDirectory :: Text -> m [(Text, Maybe Text)]

  -- | List a directory as @builtins.readDir@ lists it, each entry with the
  -- type the listing gives it (@d_type@, as
  -- @PosixDirectorySourceAccessor::readDirectory@ in
  -- posix-source-accessor.cc at 2.36.0 reads it), so even an entry of a
  -- directory that cannot be searched is typed, and 'Nothing' where the
  -- listing gives none, which readDir reads later as @readFileType@ does.
  readDirEntries :: Text -> m [(Text, Maybe Text)]

  importFile :: Text -> m NixValue

  -- | 'importFile' for a file that has been found, as one of a source tree is
  -- ('Nix.Eval.TreeFile.treeImport'), so that no link is followed to it.
  importFound :: FoundFile -> m NixValue

  -- | The set a source file writes out, given what messages call the file.  It
  -- is what 'importFound' gives, but a file that has not been evaluated is
  -- refused, and not evaluated, when it is anything but a set written out.
  importWrittenSet :: Text -> FoundFile -> m AttrSet

  -- | Run a step of an evaluation that only looks at the source tree at the
  -- path given, for what a file of it may compute by being looked at.  The
  -- step can read the tree, what it fetches by a hash or a revision, and what
  -- it copies to the store itself.  Nothing is fetched otherwise and nothing
  -- is built.  @builtins.currentSystem@ and @builtins.currentTime@ have the
  -- values they have in the session.
  --
  -- What the step imports is forgotten when it ends, so that a file that is
  -- imported again is evaluated under the session's policy.
  readingTree :: Text -> m a -> m a

  -- | The link at a path of a source tree, as a path value, where no
  -- directory on the way is a link ('Nix.Eval.TreePath.readTreeTarget').
  -- Where nothing is, there is no link.
  treeLinkAt :: Text -> m LinkRead

  -- | Look up an environment variable by the bytes of its name, answering
  -- the bytes of its value, or @""@ if unset.
  getEnvVar :: ByteString -> m ByteString

  -- | Get the current epoch time (seconds since 1970-01-01).
  getCurrentTime :: m Int64

  -- | The directory the evaluator runs in, against which upstream's
  -- @std::filesystem::absolute@ makes a relative path absolute.
  currentDirectory :: m Text

  -- | Write a named file to the store at upstream's text-path
  -- (@text:\<refs\>@ scheme, flat sha256 of the contents), returning the
  -- canonical store path.  The contents are raw bytes (a Nix string's
  -- payload) - hashed and stored exactly as given.  The refs are the
  -- contents' plain store-path references; they participate in the path
  -- computation exactly as upstream's addTextToStore.
  writeToStore :: Text -> ByteString -> [StorePath] -> m Text

  -- | Import a file with a set's names bound over the builtins, each to
  -- its value in the set.  The set is read only once the path is known to
  -- be no store derivation, which upstream's @import@ gives without it.
  scopedImportFile :: m AttrSet -> Text -> m NixValue

  -- | Read raw bytes from a file.  Used by @builtins.hashFile@.
  readFileBytes :: Text -> m ByteString

  -- | Classify a single filesystem path as @"regular"@, @"directory"@,
  -- @"symlink"@, or @"unknown"@: an lstat of the path itself, refused
  -- when a symlink sits above it beneath the accessor's root (for a path
  -- in the store, beneath the store directory), as upstream's accessor
  -- refuses one.  Used by @builtins.readFileType@ and, on a resolved
  -- root, by the source tree walk.
  getFileType :: Text -> m Text

  -- | Follow every symlink in a path, as upstream's
  -- @SourcePath::resolveSymlinks@ does before a tree is read
  -- (@addPath@, @prim_filterSource@): no component of the result is a
  -- symlink, so the lstats of the walk that follows never meet one
  -- above the entry they classify.
  resolveSymlinks :: Text -> m Text

  -- | Run a program with its standard streams as bytes, which no locale
  -- decodes, so a file name a program writes keeps its bytes.  It
  -- inherits this process's environment but for the variables the run
  -- names and with those it sets, and its streams are read and written
  -- at once, so a program that writes before it has read all its input
  -- does not wait on this process.  Its output is taken in piece by piece
  -- as it comes, each piece folded into the state given, which is forced
  -- at each, so output need not be held whole ('runProgram' holds it).
  foldProgramOutput :: ProgramRun -> state -> (state -> ByteString -> state) -> m (ProgramResult state)

  -- | Create a fetcher scratch directory under the system temp dir: the
  -- given name prefix plus an unpredictable suffix, exclusively created.
  -- A fixed scratch name in the shared temp dir gives any other local
  -- process a pre-place\/swap window between creation and the store
  -- copy, so the name must be unguessable and creation must fail rather
  -- than adopt an existing directory.
  createScratchDir :: Text -> m Text

  -- | Recursively remove a directory 'createScratchDir' created.
  removeScratchDir :: Text -> m ()

  -- | Remove a directory 'createScratchDir' created once the fetch is done
  -- with it, as 'removeScratchDir' does, but report a failure to remove it
  -- as an error that is ignored, so the fetch's outcome stands.
  discardScratchDir :: Text -> m ()

  -- | Write a file below a directory 'createScratchDir' created, at the
  -- path given by its components as the bytes that name them, with the
  -- directories above it that are not there.  A path that names no file
  -- below the directory is refused: one with no component, or with one
  -- no host path spells, that is empty, @.@ or @..@, or that holds a
  -- separator or a drive.
  writeScratchFile :: Text -> [ByteString] -> ByteString -> m ()

  -- | Resolve a path literal to a canonical path.
  -- In IO evaluation, @~/@ resolves against the home directory and other
  -- relative paths resolve against the current file's directory
  -- (@esBaseDir@); this ensures that path values captured in closures
  -- remain valid after the import scope ends.  In pure evaluation the
  -- text is not absolutized.  Every implementation ends with lexical
  -- canonicalization ('Nix.Eval.CanonPath.canonPath'), as upstream: no
  -- dot segment or repeated separator survives into a path value.
  resolvePathLiteral :: Text -> m Text

  -- | Copy a path (file or directory) to the store, returning the store
  -- path.  Content-addressed like upstream addToStore: recursive NAR
  -- sha256 under the given name.  Arguments: how the copy came to be (a
  -- fetcher's, or @builtins.path@'s), source path, store name, the
  -- references of the store path the source lies in, and an optional
  -- sha256 pin as (expected digest, refusal), the refusal given the
  -- digest the copy has.  @builtins.path@ and @builtins.fetchTarball@
  -- share this pin.  A copy with no references is at the path its NAR's
  -- SHA-256 makes under the name, and one whose digest is not the pinned
  -- one fails before anything is written.  A copy with references is at
  -- the @source@ path the NAR's SHA-256 and the references make
  -- ('Nix.Hash.makeFixedOutputPathWithReferences'), and is added to the
  -- store with them at once, whatever the session's mode, and only then
  -- held to the pin, so one whose digest is not the pinned one fails once
  -- it is added and stays in the store, as upstream's @addPath@ leaves it
  -- (primops.cc).
  copyPathToStore :: PendingOrigin -> Text -> Text -> Set StorePath -> Maybe (ByteString, ByteString -> Text) -> m Text

  -- | Recursive NAR sha256 digest of a path, without copying it anywhere.
  -- Used by @builtins.fetchGit@ to report @narHash@.
  narHashOfPath :: Text -> m ByteString

  -- | Whether a path on this machine names a bare Git repository, as
  -- upstream's git fetcher tells one from a repository with a work tree:
  -- something is there and holds no @.git@ entry.  The file system is
  -- asked as the fetcher asks it, outside the evaluation's path policy,
  -- since the fetch reads the repository whatever that policy allows.
  isBareGitRepository :: Text -> m Bool

  -- | Add the tree of a Git work tree to the store under the name, as
  -- upstream's git fetcher reads one: the directory at the path as the
  -- host's file system holds it, past the evaluation's path policy as
  -- 'isBareGitRepository' reads it, with the paths below it the listing
  -- takes ('Nix.Fetch.WorkTree.admission'), each as it is on disk.  The
  -- store path is allowed, as every fetcher's result is, and returned
  -- with the SHA-256 digest of the tree's NAR.
  copyWorkTreeToStore :: Text -> WorkTreeFiles -> Text -> m (Text, ByteString)

  -- | What a Git work tree at the path holds at the path below its root
  -- given by its components, as upstream's git library finds it when it
  -- holds the tree against the index ('Nix.Fetch.WorkTree.WorkTreeNode'),
  -- read past the evaluation's path policy as 'copyWorkTreeToStore' reads
  -- the tree.
  workTreeNode :: Text -> [ByteString] -> m WorkTreeNode

  -- | The content of the regular file a Git work tree at the path holds
  -- at the path below its root given by its components, read as
  -- 'workTreeNode' reads the tree.
  workTreeFile :: Text -> [ByteString] -> m ByteString

  -- | Whether a regular file carries the executable bit (NAR encodes it).
  isExecutableFile :: Text -> m Bool

  -- | Mark the regular file at the path below a directory, given by its
  -- components as the bytes that name them, executable (mode bit on Unix,
  -- an alternate data stream on Windows); a name no host path spells
  -- names no file, and nothing is marked. Run before the tree is copied
  -- to the store.
  setExecutableFile :: Text -> [ByteString] -> m ()

  -- | Look up a previously recorded fetch by a key naming exactly what was
  -- fetched. 'Nothing' when nothing readable was recorded.  A record is
  -- answered whether or not what it names is still on disk, which the
  -- caller asks with 'adoptStorePath'.
  lookupFetchCache :: Text -> m (Maybe Text)

  -- | Take over a store path an earlier evaluation wrote: 'True' when all of
  -- it is still there, on disk or in a store that takes writes as they are
  -- made, and recorded as this evaluation's own store write in that case.
  -- Reusing a path instead of rewriting it must still leave the
  -- registration behind, or the build driver never registers it and a
  -- derivation naming it fails with \"path \'...\' is not valid\".
  adoptStorePath :: Text -> m Bool

  -- | Whether the session's store already holds the path a pinned fetch
  -- or @builtins.path@ names, admitting it as a fetch result is admitted
  -- when it does: upstream's early exit, which then neither reads,
  -- downloads nor writes (@fetch@ in fetchTree.cc at 2.24.9, @addPath@ in
  -- primops.cc).
  pinnedFetchHeld :: StorePath -> m Bool

  -- | Record a fetch under that key. Failing to record is not an error -
  -- the cache is an optimisation.
  writeFetchCache :: Text -> Text -> m ()

  -- | Read a symlink's target WITHOUT following it, as the bytes the host
  -- holds for it: a POSIX target's own bytes, a Windows target's UTF-8.
  -- A NAR writes them through @narLinkTarget@.
  readSymlinkTarget :: Text -> m ByteString

  -- | Add a tree given as a serialised NAR to the store under the given
  -- name, returning the store path text, as 'copyPathToStore' adds a tree
  -- it reads: with no references at the path the NAR's SHA-256 makes
  -- under the name, and with the references of the store path the source
  -- lies in at the @source@ path the NAR's SHA-256 and those references
  -- make, held to the pin as 'copyPathToStore' holds it in each case.
  -- Used by @builtins.path@ and @builtins.filterSource@ with a filter,
  -- whose filtered tree exists only as a NAR value and never on the
  -- source filesystem.
  addSourceNar :: Text -> Set StorePath -> Maybe (ByteString, ByteString -> Text) -> ByteString -> m Text

  -- | Write raw bytes to the store at a canonical flat fixed-output path
  -- (@makeFixedOutputPath name "sha256" FlatIngestion@), so a hash-pinned
  -- fetch lands at the same store path C++ Nix computes - reproducible and
  -- cacheable.  The origin says whether a fetcher or @builtins.path@
  -- wrote them.
  addFixedOutputFile :: PendingOrigin -> Text -> ByteString -> m Text

  -- | Fetch an input into the store, as the fetcher upstream has for its
  -- scheme does, under the line naming the input: its tree, and what the
  -- fetch found out about it.  An input asked for again in an evaluation is
  -- not fetched again.  A final input is held to every attribute it gives.  A
  -- path's, a tarball's, a file's or a forge's tree is held to the NAR hash
  -- the input gives before any of it is stored.  A Git repository's is stored
  -- first, and held to it by 'Nix.Eval.fetchInput', which is what fetches an
  -- input for an evaluation.
  inputTree :: Input -> m FetchedInput

  -- | Whether 'inputTree' gave the store path as an input's tree in this
  -- evaluation.
  isInputTree :: StorePath -> m Bool

  -- | The flake a reference names once the flake registries that may be
  -- used have been consulted ('Nix.Flake.Registry.lookupInRegistries'), and
  -- a refusal where the reference is a flake ID that none of them maps.
  registryFlake :: RegistryUse -> FlakeRef -> m FlakeRef

  -- | @builtins.getFlake@: the value of the flake that its argument, forced,
  -- names ('Nix.Flake.Get.getFlake').
  flakeValue :: NixValue -> m NixValue

  -- | A URL's body, whole: a @file:@ URL's file as curl reads it under
  -- upstream's fetchers ('Nix.Fetch.FileUrl.fileUrlRead'), any other URL through the transfer
  -- layer every download goes through ("Nix.Http"), a transient failure
  -- retried as the session's policy says, or why it could not be read.
  fetchUrlBytes :: Text -> m (Either Text ByteString)

  -- | The archive a tarball's URL serves, unpacked as upstream's tarball
  -- fetcher unpacks one and added to the store under the name, as its
  -- store path.  The URL is one the fetcher's URL parser has taken
  -- ('Nix.Fetch.Input.tarballUrl'), whose refusal is the caller's to
  -- report, under no line of context, as upstream reports it; a failure
  -- given back is one upstream reports under the line naming the input.
  -- The tree's NAR is held to the pin, when there is one, before
  -- anything is written; one that differs fails the evaluation, with the
  -- status of a hash mismatch and the message the given function makes of
  -- the digest it has.
  fetchArchiveToStore :: TarballUrl -> Text -> Maybe (ByteString, ByteString -> Text) -> m (Either FetchFailure Text)

  -- | The file a URL serves, added to the store under the name as its
  -- store path, as upstream's @fetchurl@ adds one.  The file's hash is
  -- held to the pin, when there is one, before anything is written; one
  -- that differs fails the evaluation, as an archive's does.  The
  -- session's download cache, when it has one, answers for a download it
  -- holds a result of.
  fetchFileToStore :: Text -> Text -> Maybe (ByteString, ByteString -> Text) -> m (Either Text Text)

  -- | Report a message at a level, as upstream's evaluator logs one: a
  -- trace at its error level (@printError@ in @prim_trace@), a warning at
  -- its warning level ('warnMessage').  IO evaluators tell their
  -- session's logger; pure evaluators silently discard.
  logMessageAt :: Level -> ByteString -> m ()

  -- | Force a thunk to a value, with memoization.
  -- IO evaluators store the value in the thunk's C cell, or the failure
  -- its force ended in, which a later force raises again
  -- ('raiseKeptFailure'); pure evaluators re-evaluate each time.
  -- The first argument runs what a pending thunk holds ('readPending'),
  -- given the thunk too, passed in to break the Eval.Types to Eval
  -- circular dependency.
  forceThunk :: (Thunk -> Pending -> m NixValue) -> Thunk -> m NixValue

  -- | Keep in a pending application of a function to two arguments
  -- ('mkApply2Thunk') the value the function gave for the first, once it
  -- has given it and before the value is applied to the second, as
  -- upstream's inner app value holds its value once forced (@prim_mapAttrs@
  -- and @prim_zipAttrsWith@ at 2.24.9 and 2.36.0): the thunk becomes the
  -- application of a cell holding the value to the second argument.  So a
  -- force that re-enters the thunk while it runs, and one after the force
  -- is interrupted, apply the value and not the function again.  IO
  -- evaluators write the thunk's C cell, unless a force that re-entered it
  -- has left it computed or failed, and keep the application of the value
  -- as what the force puts back if it is interrupted; pure evaluators keep
  -- nothing a force computes.
  keepInnerApplication :: Thunk -> NixValue -> m ()

  -- | Look up a cached derivation modulo-hash (hex) by its @.drv@ store
  -- path.  Populated bottom-up as each derivation is computed; used by the
  -- derivation-hash algorithm to substitute input derivations.  Pure
  -- evaluators have no cache and always return 'Nothing'.
  lookupDrvHash :: Text -> m (Maybe Text)

  -- | Cache a derivation's modulo hash (hex) under its @.drv@ store path.
  -- A no-op in pure evaluators (no memoization).
  cacheDrvHash :: Text -> Text -> m ()

  -- | Record a derivation's serialized @.drv@ ATerm (the exact bytes whose
  -- hash is its store path) under its @.drv@ store path, as each derivation
  -- is computed (bottom-up).  Unlike 'cacheDrvHash' (which stores only the
  -- modulo hash), this retains the full ATerm so the build driver can
  -- materialize the entire input-@.drv@ closure to the store before a
  -- dependency-aware build.  A no-op in pure evaluators.
  recordDrvAterm :: Text -> ByteString -> m ()

  -- | Read and parse a derivation from its @.drv@ in the store: 'Nothing'
  -- if the file is absent or unreadable, and 'Left' with the parser's
  -- refusal if it holds what is not a derivation nova-nix reads.  Used to
  -- resolve an input derivation's modulo hash on a cache miss - a
  -- cross-session reference, or a path fabricated by @builtins.appendContext@
  -- - where the referenced derivation was not evaluated this session.
  -- Reading the store is an effect, so this is an IO-evaluator capability:
  -- pure evaluators return 'Nothing', which makes hashing a dependent
  -- derivation something only the IO evaluator can do.
  readStoreDerivation :: StorePath -> m (Maybe (Either Text Derivation))

  -- | Look up a derivation evaluated earlier THIS session by its @.drv@ store
  -- path, or 'Nothing' if it was not, with the failure of reading the ATerm
  -- recorded for it, as a store's file of the path is read
  -- ('Nix.Derivation.readStoredDerivation').  The IO evaluator reads the
  -- ATerm it recorded bottom-up ('recordDrvAterm'); pure evaluators return
  -- 'Nothing'.  Used to recover a referenced derivation's output names for
  -- an all-outputs (DrvDeep) context reference without a disk read - the
  -- in-session @.drv@ is not on disk during evaluation.
  lookupSessionDrv :: StorePath -> m (Maybe (Either Text Derivation))

  -- | The references recorded for a store path: those this session
  -- recorded when it wrote the path (a @builtins.toFile@'s text with
  -- context, a copied source's none), or else those the store records,
  -- none for a path the store does not hold, and the store's failure when
  -- it cannot answer.  Pure evaluators know none.
  storeReferences :: StorePath -> m (Either Text (Set StorePath))

  -- | Whether a @.drv@ path is valid, as upstream's closure of it takes
  -- validity: this evaluation recorded the derivation, as upstream's has
  -- added it to the store by the time anything asks, or the store holds
  -- it.  Pure evaluators hold no store and record no derivation, so they
  -- cannot say, and refuse.
  drvPathValid :: StorePath -> m Bool

  -- | Realise a string's context before a path reader reads the path it
  -- spells, as upstream's @EvalState::realiseContext@ does: every path it
  -- names found valid or made so, and every output it names built or
  -- substituted, or why that cannot be ("Nix.Eval.RealiseContext").  Pure
  -- evaluators have no store and realise nothing.
  realiseContext :: StringContext -> m (Either ContextRefusal ())

  -- | Make a store path valid unless the session's store is read-only, as
  -- upstream's @builtins.storePath@ and @builtins.appendContext@ do
  -- (@ensurePath@ unless @settings.readOnlyMode@, in primops.cc and
  -- context.cc): a path the store holds, or evaluation made, is valid,
  -- and another is substituted with what it references, or evaluation
  -- fails with the store's message and status.  Pure evaluators have no
  -- store and ensure nothing.
  ensureStorePath :: StorePath -> m ()

  -- | Compute the store path a source file/directory gets when copied into
  -- the store (recursive NAR sha256 to a fixed-output path), WITHOUT
  -- performing the copy.  The copy is named as given, or by the path's base
  -- name when none is.  Used when a path literal is coerced in a derivation
  -- argument or environment value, and when a path is a command's target.
  -- Pure evaluation has no store, so a path there answers itself.
  storeSourcePath :: Maybe Text -> Text -> m Text

  -- | The policy this evaluation runs under.  The builtins whose behaviour
  -- upstream changes by setting consult it: @storePath@ is refused and the
  -- fetchers demand a hash or revision under @pure-eval@, a search path
  -- miss is worded for the mode, and @traceVerbose@ traces only under
  -- @trace-verbose@.  The filesystem and URI gates are not decided here;
  -- they live in the instance, where the allowed set is.
  evalPolicy :: m EvalPolicy

  -- | The directory of the bundled @\<nix/*\>@ expressions, by the bytes
  -- of its name, or 'Nothing' when the evaluator has none.  They stand in
  -- for upstream's built-in corepkgs: a lookup no search path entry
  -- answers gives a name below @nix/@ the file below this directory.
  -- Pure evaluators have none.
  corepkgsDir :: m (Maybe ByteString)

  -- | Upstream @checkURI@: refuse a fetch of this URI under @restrict-eval@
  -- unless @allowed-uris@ admits it (a path or @file://@ URI is checked
  -- against the allowed paths instead).  A no-op under any other policy.
  -- Every fetcher calls it before anything is spawned or downloaded.
  checkUri :: Text -> m ()

  -- | A path named on the drive this evaluation reads it on
  -- ('Nix.Store.Path.qualifyPathText' against its store directory): on
  -- Windows a rooted path with no drive gains the store's.  For a
  -- fetcher handing a local path to another program, which would
  -- otherwise read it on whatever drive that program has current.
  qualifyPath :: Text -> m Text

-- | Unwrap the result of a construction that makes a store path (the
-- @makeStorePath@ family in "Nix.Hash", and the @.drv@ files of
-- "Nix.Derivation"), raising a refused name as upstream's @BadStorePath@
-- text.  The message names the path and not the builtin, as upstream's
-- does: upstream names the builtin in its trace.  Every eval-side path
-- construction goes through this, so a refused name ends the evaluation
-- before anything is written.
storePathOrThrow :: (MonadEval m) => Either BadStorePath a -> m a
storePathOrThrow = either (throwOutside . badStorePathText) pure

-- | Raise again the failure a FAILED cell keeps, as upstream's
-- @handleEvalFailed@ (eval.cc from 2.34.0) throws a copy of a failed
-- value's exception: the kept failure is read, and raised afresh through
-- the evaluator's own methods, by its kind, under the lines of context it
-- holds.  Lines a frame adds to what is raised go to it, and the kept
-- failure is left as it is.  Infinite recursion naming the cell it was
-- found forcing again names it again ('abortReentered'), as upstream's
-- copy of the error names the value the error named.
raiseKeptFailure :: (MonadEval m) => CThunkPtr -> m a
raiseKeptFailure ptr = do
  failure <- castPtr <$> cthunkPayload ptr
  message <- cfailureMessage failure
  raise <-
    cfailureKind failure >>= \case
      FailureThrown -> pure (throwCatchableError message)
      FailureError -> pure (throwEvalError message)
      FailureOutside -> (`throwOutsideError` message) <$> cfailureStatus failure
      FailureImport -> pure (throwImportRefusal message)
      FailureAbort -> (\named -> maybe abortEvaluation abortReentered named message) <$> cthunkReentered failure
  trace <- cfailureLines failure
  foldr addErrorTrace raise trace

-- | Where a failure comes from, for a command that shows what evaluates and
-- leaves out what does not.
data FailureOrigin
  = -- | The expression: what it throws, aborts with or gets wrong.
    FromExpression
  | -- | What evaluation reaches for or runs under ('throwOutsideError').
    FromOutside
  | -- | The refusal of an import from derivation ('throwImportRefusal').
    FromImportRefusal
  deriving (Eq, Show)

-- | Fail with an error that is not the expression's own, with the status of
-- any ordinary failure.
throwOutside :: (MonadEval m) => Text -> m a
throwOutside = throwOutsideError ordinaryFailureStatus

-- | Whether the action fails, its failure dropped, as a C++
-- @catch (Error &)@ that does not rethrow drops one.
evalFails :: (MonadEval m) => m a -> m Bool
evalFails action = handleEvalFailure (\_ -> pure True) (False <$ action)

-- | Error raised during pure evaluation.  'PThrow' (@builtins.throw@, a
-- failed @assert@) is the only kind @tryEval@ catches; 'PError' (type
-- errors, missing attributes) and 'PAbort' (@abort@, infinite recursion)
-- escape it, exactly as in C++ Nix.
data PureError = PThrow !Text | PError !Text | PAbort !Text

-- | Pure evaluation monad: given the call depth, a t'CData' action
-- answering @Either PureError@, so its only effect is the C data layer.
-- IO builtins (@builtins.readFile@, @import@) are unavailable.  It
-- carries no filesystem policy: there is no filesystem, environment or
-- network behind it to gate, so it reports 'unrestrictedPolicy' and every
-- URI check passes.
--
-- A force reads a thunk and evaluates it without memoizing or marking
-- it, and where that shows it differs from the IO version and from
-- upstream: a thunk forced while it is being forced is evaluated again,
-- not refused as infinite recursion; a cell forced before still prints
-- as the thunk marker; and a set forced again is evaluated again, its
-- dynamic attributes naming the functions they bind again
-- ('Nix.Eval.Compile.nameLambdaCode'), so a function prints, and fails a
-- call, under the name of the set forced last, where upstream, which
-- evaluates a set once, names it after the set evaluated last.
-- Otherwise it evaluates as the IO version does, the @max-call-depth@
-- ceiling included, at its upstream default.
--
-- It writes no cell it did not allocate but a builtin's static cell,
-- which it fills with the one value that cell ever holds
-- ('Nix.Eval.CThunk.cthunkPrimop'), and it writes the word of a
-- function's code that holds the function's name, which a dynamic
-- attribute names.
newtype PureEval a = PureEval (CallDepth -> CData (Either PureError a))

instance Functor PureEval where
  fmap f (PureEval run) = PureEval (fmap (fmap f) . run)

instance Applicative PureEval where
  pure a = PureEval (\_ -> pure (Right a))
  PureEval runF <*> PureEval runA = PureEval $ \depth ->
    runF depth >>= either (pure . Left) (\f -> fmap f <$> runA depth)

instance Monad PureEval where
  PureEval run >>= k = PureEval $ \depth ->
    run depth >>= either (pure . Left) (\a -> runPure (k a) depth)

instance MonadCData PureEval where
  liftCData act = PureEval (\_ -> Right <$> act)

-- | A pure evaluation run at a call depth.
runPure :: PureEval a -> CallDepth -> CData (Either PureError a)
runPure (PureEval run) = run

-- | Fail a pure evaluation.
pureFailure :: PureError -> PureEval a
pureFailure failure = PureEval (\_ -> pure (Left failure))

-- | Run a pure evaluation, flattening the internal error into 'Text': a
-- failure's message, as t'Nix.Eval.IO.EvalIO' reports it.  The run is a
-- value ('runCDataPure'): the evaluation writes only cells it allocates,
-- the with-scope entries it resolves and the names dynamic attributes
-- give the functions they bind ("Nix.Eval.CData" says what two runs
-- resolving one entry, or running one code, can show), and the builtins'
-- static cells it binds.
runPureEval :: PureEval a -> Either Text a
runPureEval action =
  case runCDataPure (runPure action (topLevelCallDepth defaultMaxCallDepth)) of
    Right a -> Right a
    Left (PThrow t) -> Left t
    Left (PError t) -> Left t
    Left (PAbort t) -> Left t

instance MonadEval PureEval where
  throwEvalError = pureFailure . PError
  throwOutsideError _ = throwEvalError
  throwCatchableError = pureFailure . PThrow
  abortEvaluation = pureFailure . PAbort

  -- Catch only a throw/assert (tryEval sees the error); eval errors,
  -- aborts, and infinite recursion propagate, matching EvalIO and C++ Nix.
  catchEvalError (PureEval action) = PureEval (fmap caught . action)
    where
      caught (Left (PThrow t)) = Right (Left t)
      caught (Left other) = Left other
      caught (Right a) = Right (Right a)

  -- Pure evaluation has no external state, so there is nothing to
  -- clean up; the failure passes through unchanged.
  onEvalError (PureEval action) _ = PureEval action

  -- 'runPureEval' reports a failure's message alone, so a line of context
  -- has nowhere to go.  The line is still made, since a failure making it
  -- replaces the action's.
  -- A pure failure carries no trace: the line is made, as upstream makes
  -- it, and the action's failure escapes whatever making it does.
  addEvaluatedTrace _ (PureEval line) (PureEval action) =
    PureEval $ \depth ->
      action depth >>= \case
        Left failure -> Left failure <$ line depth
        Right a -> pure (Right a)

  handleEvalFailure handler (PureEval action) =
    PureEval $ \depth ->
      action depth >>= \case
        Left failure -> let PureEval handled = handler (pureFailure failure) in handled depth
        Right a -> pure (Right a)

  -- A pure failure carries no trace, so the line has nowhere to go.
  addThrownTrace _ action = action

  -- The reader scopes the frame: the action runs one deeper, and whatever
  -- follows it sees the depth it started from, failure or not.
  withCallFrame (PureEval action) =
    PureEval $ \depth -> either (pure . Left . PError) action (enterCallFrame depth)
  doesPathExist _ _ = pure False
  resolveSearchPathEntry = pure . Just
  searchPathCandidate _ = pure Nothing
  listDirectory _ = throwEvalError "builtins.path: a filtered copy is not available in pure evaluation"
  readDirEntries _ = throwEvalError "builtins.readDir: not available in pure evaluation"
  importFile _ = throwEvalError "import: not available in pure evaluation"
  importFound _ = throwEvalError "import: not available in pure evaluation"
  importWrittenSet _ _ = throwEvalError "import: not available in pure evaluation"
  readingTree _ = id
  treeLinkAt _ = pure NoLink
  getEnvVar _ = pure ""
  getCurrentTime = pure 0
  currentDirectory = throwEvalError "currentDirectory: not available in pure evaluation"
  writeToStore _ _ _ = throwEvalError "toFile: not available in pure evaluation"
  scopedImportFile _ _ = throwEvalError "scopedImport: not available in pure evaluation"
  readFileBytes _ = throwEvalError "readFile: not available in pure evaluation"
  getFileType _ = throwEvalError "readFileType: not available in pure evaluation"

  -- No filesystem, so no symlinks: a path resolves to itself.
  resolveSymlinks = pure
  foldProgramOutput _ _ _ = throwEvalError "foldProgramOutput: not available in pure evaluation"
  createScratchDir _ = throwEvalError "createScratchDir: not available in pure evaluation"
  removeScratchDir _ = pure ()
  discardScratchDir _ = pure ()
  copyPathToStore _ _ _ _ _ = throwEvalError "builtins.path: not available in pure evaluation"
  narHashOfPath _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  isBareGitRepository _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  copyWorkTreeToStore _ _ _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  workTreeNode _ _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  workTreeFile _ _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  isExecutableFile _ = throwEvalError "builtins.path: not available in pure evaluation"
  setExecutableFile _ _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  writeScratchFile _ _ _ = throwEvalError "builtins.fetchGit: not available in pure evaluation"
  lookupFetchCache _ = pure Nothing
  adoptStorePath _ = pure False
  pinnedFetchHeld _ = pure False
  writeFetchCache _ _ = pure ()
  readSymlinkTarget _ = throwEvalError "builtins.path: not available in pure evaluation"
  addSourceNar _ _ _ _ = throwEvalError "builtins.path: not available in pure evaluation"
  addFixedOutputFile _ _ _ = throwEvalError "builtins.fetchurl: not available in pure evaluation"
  inputTree _ = throwEvalError "fetching an input: not available in pure evaluation"
  isInputTree _ = pure False
  registryFlake _ _ = throwEvalError "flake registries: not available in pure evaluation"
  flakeValue _ = throwEvalError "builtins.getFlake: not available in pure evaluation"
  fetchUrlBytes _ = throwEvalError "builtins.fetchurl: not available in pure evaluation"
  fetchArchiveToStore _ _ _ = throwEvalError "builtins.fetchTarball: not available in pure evaluation"
  fetchFileToStore _ _ _ = throwEvalError "builtins.fetchurl: not available in pure evaluation"
  logMessageAt _ _ = pure ()
  lookupDrvHash _ = pure Nothing
  cacheDrvHash _ _ = pure ()
  recordDrvAterm _ _ = pure ()

  -- Pure eval cannot read the store, so a dependent derivation's input hash
  -- is never recoverable here; the caller turns this into a loud error rather
  -- than a guessed hash.
  readStoreDerivation _ = pure Nothing

  -- Pure eval keeps no session drv closure, so an all-outputs reference's
  -- output names are never recoverable here either.
  lookupSessionDrv _ = pure Nothing
  storeReferences _ = pure (Right Set.empty)
  drvPathValid sp =
    throwEvalError
      ( "derivation: cannot check "
          <> storePathToText defaultStoreDir sp
          <> " - pure evaluation has no store to say whether it is valid (all-outputs references need the IO evaluator)"
      )
  realiseContext _ = pure (Right ())
  ensureStorePath _ = pure ()

  -- Pure eval cannot read files: a path coerces to itself (no store copy);
  -- the real copy-to-store happens only under 'EvalIO'.
  storeSourcePath _ = pure
  evalPolicy = pure unrestrictedPolicy
  corepkgsDir = pure Nothing
  checkUri _ = pure ()

  -- No filesystem, so no drive to read on: a path names itself.
  qualifyPath = pure
  resolvePathLiteral = pure . canonPathValue

  -- Reads the cell and never writes it: no memoization, and no
  -- blackhole, so PureEval may force the same thunk again.  A cell an IO
  -- evaluation left FAILED raises its failure again.
  forceThunk evalFn (Thunk ptr) =
    cthunkState ptr >>= \case
      ThunkComputed -> readComputed ptr
      -- Non-catchable: must escape tryEval like in C++ Nix
      ThunkBlackhole -> abortEvaluation "infinite recursion encountered"
      ThunkFailed -> raiseKeptFailure ptr
      _ {- PENDING -} -> readPending ptr >>= evalFn (Thunk ptr)

  -- A pure evaluator keeps nothing a force computes.
  keepInnerApplication _ _ = pure ()
